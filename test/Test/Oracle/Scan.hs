{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Readable byte-by-byte structural scanner reference oracle vs both the
-- 128-bit SIMD ('SimdBackend', including the opt-in C NEON/AVX2 backend under
-- @-f+c-simd@) and 64-bit SWAR ('SwarBackend') structural scanners.
--
-- This directly verifies that the vector byte classification (@eqByte16#@,
-- @matchOp16#@, @matchWs16#@, @matchCtrl16#@, @pairOr#@, @reduce4to16#@,
-- @hasZero8#@, @packMSB8#@), ASCII fast-path + UTF-8 DFA, 64-byte block
-- carries, and bit-index extraction match a simple single-byte loop on
-- arbitrary 'BS.ByteString' inputs.
module Test.Oracle.Scan
  ( oracleScan
  , scanOraclePropertyTests
  ) where

import qualified Data.ByteString as BS
import Data.Talos.Error (ScanError(..))
import Data.Talos.Internal.Buffer (fromByteString)
import Data.Talos.Internal.Scan
  ( ScanBackend(..)
  , StructuralIndex(..)
  , indexBuffer
  , readStructuralOffset
  )
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word8)
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Generators
  ( genAdversarialBytes
  , genInvalidUtf8Seq
  , genJsonValue
  , genMinefieldEncoded
  , genValidUtf8CliffChar
  )
import Test.Oracle.BitLogic (oracleValidateUtf8Bytes)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

--------------------------------------------------------------------------------
-- Readable byte-by-byte structural scanner oracle
--------------------------------------------------------------------------------

isJsonOperator :: Word8 -> Bool
isJsonOperator b =
  b == 0x7B || b == 0x7D || b == 0x5B || b == 0x5D || b == 0x3A || b == 0x2C
  -- '{', '}', '[', ']', ':', ','

isJsonWhitespace :: Word8 -> Bool
isJsonWhitespace b =
  b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D
  -- ' ', '\t', '\n', '\r'

isJsonControl :: Word8 -> Bool
isJsonControl b = b <= 0x1F

-- | Plain byte-by-byte reference specification of Talos's structural scanner.
--
-- Walks the exact input bytes one byte at a time (no 64-byte blocking, no
-- bitmasks, no SIMD/SWAR tricks) and returns either the exact 'ScanError' or
-- the ascending list of structural / pseudo-structural byte offsets.
--
-- Structural positions are every byte encountered while *outside* a string
-- (including an opening quote, excluding string contents and closing quotes)
-- that is either:
--
-- * A JSON operator (@{ } [ ] : ,@), or
-- * A non-whitespace byte immediately following an operator, whitespace,
--   quote, or start-of-input (the start of a scalar or opening quote).
--
-- Error precedence matches 'Data.Talos.Internal.Scan.BitLogic.finishScanError#':
-- 'UnclosedString' > 'UnescapedControlChar' > 'InvalidUtf8' > 'EmptyInput'.
oracleScan :: BS.ByteString -> Either ScanError [Word32]
oracleScan bs =
  let bytes   = BS.unpack bs
      utf8Ok  = oracleValidateUtf8Bytes bytes
      -- Walk bytes [0 .. len-1] tracking:
      --   inString:  currently inside a JSON string
      --   escaped:   this byte is escaped by an immediately preceding unescaped '\'
      --   prevEnd:   previous byte was an operator, whitespace, quote, or BOF
      --   unescCtrl: we saw a byte <= 0x1F inside a string
      go !_ !inStr !_ !unescCtrl !_ [] acc
        | inStr         = Left UnclosedString
        | unescCtrl     = Left UnescapedControlChar
        | not utf8Ok    = Left InvalidUtf8
        | null acc      = Left EmptyInput
        | otherwise     = Right (reverse acc)
      go !i !inStr !escaped !unescCtrl !prevEnd (b : rest) acc =
        let isBs       = b == 0x5C -- '\\'
            isQuote    = b == 0x22 && not escaped -- unescaped '"'
            isOp       = isJsonOperator b
            isWs       = isJsonWhitespace b
            isCtrl     = isJsonControl b

            -- Unescaped quote flips string state:
            --   * opening quote: inStr = False -> inStr' = True
            --   * closing quote: inStr = True  -> inStr' = False
            inStr'     = if isQuote then not inStr else inStr
            unescCtrl' = unescCtrl || (inStr' && isCtrl)

            -- Outside a string (before flipping on an opening quote), emit operators
            -- and non-whitespace bytes that follow a delimiter (scalar or opening quote).
            isStructural = not inStr && (isOp || (prevEnd && not isWs))

            acc'     = if isStructural then i : acc else acc
            escaped' = isBs && not escaped
            prevEnd' = isOp || isWs || isQuote
        in go (i + 1) inStr' escaped' unescCtrl' prevEnd' rest acc'
  in go 0 False False False True bytes []

--------------------------------------------------------------------------------
-- Fast backend helper
--------------------------------------------------------------------------------

runScan :: ScanBackend -> BS.ByteString -> Either ScanError [Word32]
runScan backend bs =
  case indexBuffer backend (fromByteString bs) of
    Left err -> Left err
    Right ix@(StructuralIndex _ n) ->
      Right [readStructuralOffset ix i | i <- [0 .. n - 1]]

--------------------------------------------------------------------------------
-- Targeted ByteString generators
--------------------------------------------------------------------------------

-- | Lengths biased around 16-byte and 64-byte SIMD block boundaries (0, 1,
-- 15..17, 31..33, 63..65, 127..129, 191..193) plus general lengths up to 260.
genBoundaryLength :: Gen Int
genBoundaryLength = Gen.frequency
  [ (50, Gen.element [0, 1, 2, 7, 8, 9, 15, 16, 17, 31, 32, 33, 62, 63, 64, 65, 66, 126, 127, 128, 129, 191, 192, 193])
  , (50, Gen.int (Range.linear 0 260))
  ]

-- | Completely arbitrary raw bytes (all 256 byte values 0x00..0xFF).
genRawBytes :: Gen BS.ByteString
genRawBytes = do
  n <- genBoundaryLength
  BS.pack <$> Gen.list (Range.singleton n) (Gen.word8 Range.constantBounded)

-- | Bytes heavily packed with JSON character-class edge cases and SWAR/SIMD
-- carry-hazard neighbors:
--   * control boundaries: 0x00, 0x01, 0x09, 0x0A, 0x0D, 0x1F, 0x20, 0x21
--   * quote / backslash neighbors: 0x22 ('"'), 0x23 ('#'), 0x5B ('['), 0x5C ('\\'), 0x5D (']')
--   * operator neighbors (especially 0x20-bit folding pairs): '{'/'[', '}'/']', ',', ':', ';', '`', '~'
--   * high-bit UTF-8 lead/continuation/invalid bytes: 0x7F, 0x80, 0xBF, 0xC2, 0xE0, 0xED, 0xF0, 0xF4, 0xFF
genEdgeClassBytes :: Gen BS.ByteString
genEdgeClassBytes = do
  n <- genBoundaryLength
  BS.pack <$> Gen.list (Range.singleton n) (Gen.frequency
    [ (35, Gen.element
        [ 0x00, 0x01, 0x08, 0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x1E, 0x1F
        , 0x20, 0x21, 0x22, 0x23, 0x2B, 0x2C, 0x2D, 0x39, 0x3A, 0x3B
        , 0x5A, 0x5B, 0x5C, 0x5D, 0x5E, 0x7A, 0x7B, 0x7C, 0x7D, 0x7E, 0x7F
        ])
    , (25, Gen.element [0x22, 0x5C, 0x7B, 0x7D, 0x5B, 0x5D, 0x3A, 0x2C, 0x20, 0x0A])
    , (20, Gen.word8 (Range.linear 0x30 0x7A)) -- ASCII alphanumerics
    , (20, Gen.element [0x80, 0x8F, 0x90, 0x9F, 0xA0, 0xBF, 0xC0, 0xC2, 0xDF, 0xE0, 0xED, 0xEE, 0xF0, 0xF4, 0xF5, 0xFF])
    ])

-- | Valid & invalid UTF-8 chunks mixed with JSON structural punctuation and
-- backslash/quote runs straddling 16- and 64-byte SIMD boundaries.
genUtf8MixedJsonBytes :: Gen BS.ByteString
genUtf8MixedJsonBytes = do
  chunks <- Gen.list (Range.linear 1 30) $ Gen.frequency
    [ (30, do
        c <- genValidUtf8CliffChar
        pure (TE.encodeUtf8 (T.singleton c)))
    , (20, genInvalidUtf8Seq)
    , (25, Gen.element
        [ "\"", "\\", "\\\\", "\\\"", "\\\\\"", "{", "}", "[", "]", ":", ","
        , " ", "\t", "\n", "\r", "true", "false", "null", "12345", "#hashtag"
        ])
    , (15, BS.replicate <$> Gen.int (Range.linear 1 20) <*> pure 0x61)
    , (10, BS.replicate <$> Gen.int (Range.linear 1 16) <*> pure 0x5C) -- dense backslash runs
    ]
  pure (BS.concat chunks)

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

prop_scan_arbitrary_bytes_vs_oracle :: Property
prop_scan_arbitrary_bytes_vs_oracle = withTests 500 $ property $ do
  bs <- forAll genRawBytes
  let expected = oracleScan bs
  runScan SimdBackend bs === expected
  runScan SwarBackend bs === expected

prop_scan_edge_classes_vs_oracle :: Property
prop_scan_edge_classes_vs_oracle = withTests 500 $ property $ do
  bs <- forAll genEdgeClassBytes
  let expected = oracleScan bs
  runScan SimdBackend bs === expected
  runScan SwarBackend bs === expected

prop_scan_utf8_and_escapes_vs_oracle :: Property
prop_scan_utf8_and_escapes_vs_oracle = withTests 500 $ property $ do
  bs <- forAll genUtf8MixedJsonBytes
  let expected = oracleScan bs
  runScan SimdBackend bs === expected
  runScan SwarBackend bs === expected

prop_scan_valid_and_adversarial_json_vs_oracle :: Property
prop_scan_valid_and_adversarial_json_vs_oracle = withTests 400 $ property $ do
  bs <- forAll $ Gen.frequency
    [ (50, genJsonValue >>= genMinefieldEncoded)
    , (50, genAdversarialBytes)
    ]
  lead <- forAll (Gen.int (Range.linear 0 65))
  let shifted  = BS.replicate lead 0x20 <> bs
      expected = oracleScan shifted
  runScan SimdBackend shifted === expected
  runScan SwarBackend shifted === expected

prop_scan_0xff_and_sparse_blocks_vs_oracle :: Property
prop_scan_0xff_and_sparse_blocks_vs_oracle = withTests 400 $ property $ do
  -- Stress 0xFF byte classification (catches SIMD table-lookup op_tbl[0]=0xFF
  -- false-positive bug) and sparse 0..3-token 64-byte blocks (catches ctz(0) UB).
  padL <- forAll (Gen.int (Range.linear 0 65))
  padR <- forAll (Gen.int (Range.linear 0 65))
  mid  <- forAll $ Gen.element
    [ BS.pack [0xFF]
    , BS.pack [0x22, 0xFF, 0x22]
    , BS.pack [0x7B, 0xFF, 0x7D]
    , BS.pack [0xFF, 0x2C, 0xFF, 0x3A, 0xFF]
    , BS.replicate 64 0xFF
    , BS.replicate 17 0x20 <> "1" <> BS.replicate 63 0x20
    , BS.replicate 63 0x20 <> "{" <> BS.replicate 63 0x20 <> "}"
    , BS.replicate 63 0x20 <> "[1]" <> BS.replicate 63 0x20
    ]
  let bs = BS.replicate padL 0x20 <> mid <> BS.replicate padR 0x20
      expected = oracleScan bs
  runScan SimdBackend bs === expected
  runScan SwarBackend bs === expected

scanOraclePropertyTests :: TestTree
scanOraclePropertyTests = testGroup "Structural Scan (SIMD & SWAR vs readable byte-by-byte oracle)"
  [ testProperty "arbitrary raw ByteStrings (all 256 byte values)"      prop_scan_arbitrary_bytes_vs_oracle
  , testProperty "character-class boundaries & SWAR/SIMD carry hazards" prop_scan_edge_classes_vs_oracle
  , testProperty "UTF-8 cliffs & dense backslash/quote runs"            prop_scan_utf8_and_escapes_vs_oracle
  , testProperty "valid & adversarial JSON across all 64 alignments"    prop_scan_valid_and_adversarial_json_vs_oracle
  , testProperty "0xFF byte classification & sparse (<4) blocks"        prop_scan_0xff_and_sparse_blocks_vs_oracle
  ]
