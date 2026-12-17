{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | SIMD structural scan/SWAR boundary, escape-carry, alignment, and stateful workspace
-- isolation properties.
module Test.Properties.Scan
  ( scanPropertyTests
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (ord)
import Data.Talos
import Data.Talos.Internal.Scan (indexBuffer, readStructuralOffset, StructuralIndex(..))
import Data.Talos.OnDemand (runDecoder)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hedgehog (Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Generators
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | 64-byte SIMD lane-alignment invariance: shifting any JSON document by
-- 0..130 leading/trailing spaces moves every byte across every lane mod 64
-- without changing the decoded result.
prop_padding_alignment_invariance :: Property
prop_padding_alignment_invariance = withTests 200 $ property $ do
  val    <- forAll genJsonValue
  leadN  <- forAll (Gen.int (Range.linear 0 130))
  trailN <- forAll (Gen.int (Range.linear 0 130))
  let pad n = BS.replicate n 0x20
      bs    = pad leadN <> encodeValue val <> pad trailN
  decode @JsonValue bs === Right val

-- | Bit-for-bit structural offset array + decode result equivalence between the
-- 128-bit NEON SIMD backend and the portable 64-bit SWAR backend on arbitrary
-- mutated and random byte strings.
prop_simd_swar_equivalence :: Property
prop_simd_swar_equivalence = withTests 300 $ property $ do
  bs <- forAll genAdversarialBytes
  let pb     = fromByteString bs
      s1Simd = indexBuffer SimdBackend pb
      s1Swar = indexBuffer SwarBackend pb
  scanSummary s1Simd === scanSummary s1Swar
  let rSimd = case s1Simd of
                Left e   -> Left (ScanFailure e)
                Right ix -> runDecoder pb ix decodeValue
      rSwar = case s1Swar of
                Left e   -> Left (ScanFailure e)
                Right ix -> runDecoder pb ix decodeValue
  rSimd === rSwar
  where
    scanSummary (Left e) = Left e
    scanSummary (Right ix@(StructuralIndex _ n)) =
      Right [readStructuralOffset ix i | i <- [0 .. n - 1]]

-- | Escape-run & backslash-parity torture across 64-byte block boundaries:
-- Places runs of 0..130 consecutive backslashes so they straddle offsets
-- 63->64 and 127->128 immediately before a quote, testing both even runs
-- (quote closes the string) and odd runs (quote is escaped inside the string).
prop_escape_run_block_boundary_parity :: Property
prop_escape_run_block_boundary_parity = withTests 300 $ property $ do
  -- Leading padding puts the opening quote + prefix right before a 64-byte boundary
  leadSpaces <- forAll (Gen.int (Range.linear 0 130))
  prefixLen  <- forAll (Gen.int (Range.linear 0 70))
  nSlashes   <- forAll (Gen.int (Range.linear 0 130))
  tailChars  <- forAll (Gen.list (Range.linear 0 30) (Gen.element ("abc{}[],:012" :: String)))

  let prefix   = replicate prefixLen 'a'
      slashes  = replicate nSlashes '\\'
      pad      = BS.replicate leadSpaces 0x20
      -- Even number of backslashes: the quote after `slashes` closes the string!
      -- Odd number of backslashes: the quote after `slashes` is escaped, so we
      -- add `tailChars` + a real closing quote inside an array element.
      (rawJson, expectedText)
        | even nSlashes =
            let bs = pad <> "[\"" <> BS8.pack prefix <> BS8.pack slashes <> "\",\"" <> BS8.pack tailChars <> "\"]"
                decodedStr = T.pack (prefix ++ replicate (nSlashes `div` 2) '\\')
            in (bs, JValArray [JValString decodedStr, JValString (T.pack tailChars)])
        | otherwise =
            let bs = pad <> "[\"" <> BS8.pack prefix <> BS8.pack slashes <> "\"" <> BS8.pack tailChars <> "\"]"
                decodedStr = T.pack (prefix ++ replicate (nSlashes `div` 2) '\\' ++ "\"" ++ tailChars)
            in (bs, JValArray [JValString decodedStr])

  let pb = fromByteString rawJson
  -- Verify both SIMD and SWAR agree and decode the exact expected value
  let rSimd = case indexBuffer SimdBackend pb of
                Left e   -> Left (ScanFailure e)
                Right ix -> runDecoder pb ix decodeValue
      rSwar = case indexBuffer SwarBackend pb of
                Left e   -> Left (ScanFailure e)
                Right ix -> runDecoder pb ix decodeValue
  rSimd === Right expectedText
  rSwar === Right expectedText

-- | Stateful test for reusable 'Parser' workspace isolation:
-- Feeds a random sequence of 5..20 documents (varying wildly in size from 0 bytes
-- to multi-KB to force workspace growth, alternating valid/invalid structural scan errors,
-- non-ASCII UTF-8, and escaped strings) through a SINGLE reused 'Parser' handle,
-- asserting every result is identical to a fresh one-shot 'decode'.
prop_reusable_parser_state_isolation :: Property
prop_reusable_parser_state_isolation = withTests 150 $ property $ do
  docs <- forAll $ Gen.list (Range.linear 5 20) $ Gen.frequency
    [ (35, genJsonValue >>= genMinefieldEncoded)
    , (25, genAdversarialBytes)
    , (20, do
        -- Large document (> 4 KB) to force workspace growth, followed by tiny docs
        xs <- Gen.list (Range.linear 80 180) genMinefieldText
        pure (encodeValue (JValArray (map JValString xs))))
    , (20, Gen.element
        [ "{}"
        , "[]"
        , "0"
        , "\"unclosed"
        , "\"\x00\""
        , "\"\xC0\xAF\""
        , "[\"\xE6\x97\xA5\xE6\x9C\xAC\"]"
        ])
    ]

  -- Start with a tiny initial workspace (64 bytes) so growth paths are exercised!
  parserSimd <- H.evalIO (newParserWithBackend SimdBackend 64)
  parserSwar <- H.evalIO (newParserWithBackend SwarBackend 64)

  mapM_ (\bs -> do
    let expected = decode @JsonValue bs
        pb       = fromByteString bs
    rSimd <- H.evalIO (decodeWith @JsonValue parserSimd pb)
    rSwar <- H.evalIO (decodeWith @JsonValue parserSwar pb)
    rSimd === expected
    rSwar === expected) docs

-- | Targeted RFC 3629 UTF-8 boundary property across 16-byte and 64-byte SIMD
-- chunk boundaries (including ASCII blocks following non-ASCII blocks, and
-- truncated sequences right at EOF / byte 63-64). Stress-tests pure-Haskell
-- DFA carry, SWAR, and C NEON/AVX2 lookup4 @prev_input@/@prev_incomplete@.
prop_utf8_simd_chunk_boundaries :: Property
prop_utf8_simd_chunk_boundaries = withTests 400 $ property $ do
  leadLen <- forAll $ Gen.frequency
    [ (50, Gen.element [0, 1, 12, 13, 14, 15, 16, 17, 60, 61, 62, 63, 64, 65, 124, 125, 126, 127, 128])
    , (50, Gen.int (Range.linear 0 135))
    ]
  midAsciiLen <- forAll $ Gen.element [0, 1, 16, 64, 65, 128]
  -- Part A: Valid multi-byte RFC 3629 cliff chars straddling chunk boundaries
  let genPrintableCliff = Gen.filter (\c -> ord c >= 0x20 && c /= '"' && c /= '\\') genValidUtf8CliffChar
  c1 <- forAll genPrintableCliff
  c2 <- forAll genPrintableCliff
  let validText =
        T.replicate leadLen "a"
          <> T.singleton c1
          <> T.replicate midAsciiLen "b"
          <> T.singleton c2
      validJson = "\"" <> TE.encodeUtf8 validText <> "\""
      pbValid   = fromByteString validJson
      rValidSimd = case indexBuffer SimdBackend pbValid of
                     Left e   -> Left (ScanFailure e)
                     Right ix -> runDecoder pbValid ix decodeText
      rValidSwar = case indexBuffer SwarBackend pbValid of
                     Left e   -> Left (ScanFailure e)
                     Right ix -> runDecoder pbValid ix decodeText
  rValidSimd === Right validText
  rValidSwar === Right validText

  -- Part B: Near-miss invalid UTF-8 sequences placed at arbitrary chunk offsets
  badSeq  <- forAll genInvalidUtf8Seq
  atEof   <- forAll Gen.bool
  let badJson
        | atEof =
            -- Place invalid sequence right before EOF (no trailing padding inside string)
            "\"" <> BS.replicate leadLen 0x61 <> badSeq
        | otherwise =
            "\"" <> BS.replicate leadLen 0x61 <> badSeq <> BS.replicate midAsciiLen 0x62 <> "\""
      pbBad = fromByteString badJson
      sSimd = indexBuffer SimdBackend pbBad
      sSwar = indexBuffer SwarBackend pbBad
  fmap siCount sSimd === fmap siCount sSwar
  case sSimd of
    Left InvalidUtf8    -> H.success
    Left UnclosedString -> H.assert atEof -- UnclosedString takes precedence at EOF
    other               -> H.annotate (show (fmap siCount other)) >> H.failure

scanPropertyTests :: TestTree
scanPropertyTests = testGroup "SIMD / SWAR Scan Boundaries & Workspace Isolation"
  [ testProperty "64-byte SIMD lane-alignment invariance"                prop_padding_alignment_invariance
  , testProperty "SIMD vs SWAR bit-for-bit equivalence on fuzzed bytes"  prop_simd_swar_equivalence
  , testProperty "escape-run backslash parity across 64-byte boundaries" prop_escape_run_block_boundary_parity
  , testProperty "RFC 3629 UTF-8 cliffs across 16/64-byte SIMD chunks"   prop_utf8_simd_chunk_boundaries
  , testProperty "reusable Parser state isolation across doc sequences"  prop_reusable_parser_state_isolation
  ]
