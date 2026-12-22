{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Comprehensive invariant & edge-case audit suite:
--
--   1. Reusable 'Parser' lazy-IO / workspace aliasing stress tests
--   2. SIMD / SWAR 'ToJson' string escaping across byte offsets 0..32 and >32 KB buffer boundaries
--   3. 'locateJsonError' / 'formatJsonErrorWith' totality & accuracy fuzzer (incl. invalid UTF-8 & 100 KB lines)
--   4. Differential 'atPointer' vs reference 'JsonValue' tree walker (with '/', '~', '~01', escaped keys)
--   5. Exact max-depth boundary (d succeeds, d+1 fails with MaxDepthExceeded) across ALL 6 combinators
--   6. Strict 'FromJsonKey' / 'ToJsonKey' boundary tests & Ryu 'Double' bit-exact round-trip property
module Test.Properties.Audit
  ( auditTests
  ) where

import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Bits ((.&.), shiftR)
import Data.Either (isLeft)
import Data.Functor.Identity (Identity(..))
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Talos
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Numeric.Natural (Natural)
import Test.Generators (genJsonValue, genMinefieldEncoded, genMinefieldText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

--------------------------------------------------------------------------------
-- Reusable Parser lazy-IO & workspace aliasing stress test
--------------------------------------------------------------------------------

prop_parser_reuse_no_aliasing :: Property
prop_parser_reuse_no_aliasing = withTests 200 $ property $ do
  -- Heterogeneous sequence mixing small valid JSON, large 20KB JSON (forcing
  -- workspace auto-grow), structural scan errors, On-Demand decode errors, and multi-doc NDJSON.
  payloads <- forAll $ Gen.list (Range.linear 10 25) $ Gen.choice
    [ encode <$> genJsonValue
    , pure (BS8.pack ("[" ++ concat (replicate 2500 "123456,") ++ "0]")) -- ~18 KB grow trigger
    , pure "\"unclosed string"
    , pure "   \n\t  "
    , pure "[1, 2, tru]"
    , pure (BS.pack [0x22, 0xFF, 0xFE, 0x22]) -- invalid UTF-8
    , pure "{\"a\":1}\n{\"b\":2}\n{\"c\":3}\n"
    ]
  let expectedSingle = map (decode @JsonValue) payloads
      expectedMany   = map (decodeMany @JsonValue) payloads

  -- Deliberately collect results with mapM WITHOUT forcing elements until the
  -- entire batch finishes, catching any lazy-IO workspace reuse aliasing bugs!
  (actualSingle, actualMany, actualFold) <- H.evalIO $ do
    p <- newParser 64 -- intentionally tiny initial workspace to force growth
    rs1 <- mapM (\bs -> decodeWith @JsonValue p (fromByteString bs)) payloads
    rs2 <- mapM (\bs -> decodeManyWith p (fromByteString bs) (decodeJson @JsonValue)) payloads
    rs3 <- mapM (\bs -> fmap reverse <$> foldManyWith p (fromByteString bs) (decodeJson @JsonValue) (\acc x -> pure (x : acc)) []) payloads
    pure (rs1, rs2, rs3)

  actualSingle === expectedSingle
  actualMany   === expectedMany
  actualFold   === expectedMany

--------------------------------------------------------------------------------
-- SIMD / SWAR ToJson string escaping offsets (0..32) & >32 KB boundaries
--------------------------------------------------------------------------------

prop_encode_text_offsets_and_alignments :: Property
prop_encode_text_offsets_and_alignments = withTests 400 $ property $ do
  off <- forAll $ Gen.int (Range.linear 0 32)
  prefix <- forAll $ Gen.text (Range.singleton off) Gen.alphaNum
  body <- forAll $ Gen.choice
    [ genMinefieldText
    , Gen.text (Range.linear 0 256) $ Gen.frequency
        [ (8, Gen.ascii)
        , (3, Gen.element ['"', '\\', '\n', '\r', '\t', '\b', '\f', '\0', '\x01', '\x1f'])
        , (3, Gen.element ['é', 'λ', '日', '本', '🚀', '😀'])
        ]
    ]
  -- Slicing via T.drop guarantees non-zero ByteArray# start offset inside Text!
  let !sliced = T.drop off (prefix <> body)
      !encoded = encode sliced
  Aeson.eitherDecodeStrict' @T.Text encoded === Right sliced
  decode @T.Text encoded === Right sliced

encodeBufferBoundaryUnitTests :: TestTree
encodeBufferBoundaryUnitTests = testGroup "SIMD/SWAR ToJson >32KB bufferFull & offset boundaries"
  [ testCase "40KB and 70KB strings with escapes right across 32KB/64KB chunk boundaries" $ do
      let makeHuge n =
            let chunk1 = T.replicate (n - 5) "a"
                escapes = "\"\\\n\r\t\b\f\0\x1f🚀日本語"
                chunk2 = T.replicate 200 "z"
            in chunk1 <> escapes <> chunk2
      mapM_ (\n -> do
        let !s = makeHuge n
            !enc = encode s
        assertEqual ("aeson decode at " ++ show n) (Right s) (Aeson.eitherDecodeStrict' @T.Text enc)
        assertEqual ("talos decode at " ++ show n) (Right s) (decode @T.Text enc)
        ) [32740, 32750, 32752, 32760, 32768, 32775, 65520, 65536, 65545]
  , testCase "escape byte at every lane index 0..31 in 16-byte SIMD vector" $ do
      mapM_ (\pos -> do
        let !s = T.replicate pos "x" <> "\"\\\x07\n🚀" <> T.replicate 33 "y"
            !enc = encode s
        assertEqual ("aeson lane " ++ show pos) (Right s) (Aeson.eitherDecodeStrict' @T.Text enc)
        assertEqual ("talos lane " ++ show pos) (Right s) (decode @T.Text enc)
        ) [0 .. 31]
  ]

--------------------------------------------------------------------------------
-- Diagnostics totality & accuracy fuzzer
--------------------------------------------------------------------------------

genAnyJsonError :: BS.ByteString -> Gen JsonError
genAnyJsonError bs = do
  let n = BS.length bs
  -- Include deliberately out-of-bounds and negative offsets to test totality!
  pos <- Gen.choice
    [ Gen.int (Range.linear (-10) (n + 50))
    , pure 0
    , pure n
    ]
  Gen.choice
    [ ScanFailure <$> Gen.element [EmptyInput, UnclosedString, UnescapedControlChar, InvalidUtf8]
    , pure UnexpectedEOF
    , ExpectedChar <$> Gen.element ['{', '}', '[', ']', ':', ',', '"'] <*> pure pos
    , ExpectedType <$> Gen.element ["number", "string", "object or array"] <*> pure pos
    , pure (InvalidNumber pos)
    , pure (InvalidBool pos)
    , pure (InvalidNull pos)
    , pure (InvalidString pos)
    , MissingField <$> genMinefieldText
    , UnknownField <$> genMinefieldText
    , DuplicateKey <$> genMinefieldText <*> pure pos
    , IndexOutOfBounds <$> Gen.int (Range.linear (-5) 50) <*> Gen.int (Range.linear 0 50)
    , InvalidPointer <$> genMinefieldText
    , pure (TrailingTokens pos)
    , MaxDepthExceeded <$> Gen.int (Range.linear 1 2048)
    , CustomError <$> genMinefieldText
    ]

prop_diagnostics_total_and_accurate :: Property
prop_diagnostics_total_and_accurate = withTests 400 $ property $ do
  raw <- forAll $ Gen.choice
    [ Gen.bytes (Range.linear 0 512)
    , pure BS.empty
    , pure "{\"a\":\"hello\nworld\"}"
    , pure (BS8.pack ("{\"a\":\"" ++ replicate 2000 'x' ++ "\",\"b\":invalid}"))
    ]
  err <- forAll (genAnyJsonError raw)
  let optsList =
        [ defaultFormatOptions
        , ansiFormatOptions
        , asciiFormatOptions
        , defaultFormatOptions { fmtContextWin = 0 }
        , defaultFormatOptions { fmtContextWin = 5 }
        ]
  res <- H.evalIO $ try @SomeException $ do
    let !loc = locateJsonError raw err
    _ <- evaluate (force (show loc))
    outs <- mapM (\o -> evaluate (force (formatJsonErrorWith o "fuzz.json" raw err))) optsList
    pure (loc, outs)
  case res of
    Left exc -> do
      H.annotate ("Diagnostic crashed with exception: " ++ show exc)
      H.failure
    Right (loc, outs) -> do
      H.assert (errSpanLength loc >= 1)
      case errLine loc of
        Just l  -> H.assert (l >= 1)
        Nothing -> pure ()
      case errColumn loc of
        Just c  -> H.assert (c >= 1)
        Nothing -> pure ()
      H.assert (all (not . T.null) outs)

diagnosticsAuditUnitTests :: TestTree
diagnosticsAuditUnitTests = testGroup "Diagnostics edge cases"
  [ testCase "pinpoints literal newline/tab/CR inside JSON string (JSON003)" $ do
      let payload = "{\"msg\": \"hello\nworld\"}"
      case decode @JsonValue payload of
        Left err@(ScanFailure UnescapedControlChar) -> do
          let loc = locateJsonError payload err
          assertEqual "byte offset of literal \\n" (Just 14) (errByteOffset loc)
          assertEqual "line" (Just 1) (errLine loc)
          assertEqual "col"  (Just 15) (errColumn loc)
        other -> assertFailure ("Expected UnescapedControlChar, got: " ++ show other)
  , testCase "100KB minified single-line JSON renders windowed output without blowup" $ do
      let huge = BS8.pack ("[" ++ concat (replicate 20000 "1234,") ++ "bad]")
      case decode @[Int64] huge of
        Left err -> do
          let rendered = formatJsonError huge err
          assertBool "windowed < 600 chars" (T.length rendered < 600)
          assertBool "contains ellipsis" ("…" `T.isInfixOf` rendered)
        Right _ -> assertFailure "Expected decode failure"
  ]

--------------------------------------------------------------------------------
-- Differential atPointer vs reference JsonValue tree walker
--------------------------------------------------------------------------------

evalPointerRef :: JsonPointer -> JsonValue -> Maybe JsonValue
evalPointerRef (JsonPointer segs) = go segs
  where
    go [] v = Just v
    go (s:ss) (JValObject kvs) =
      -- RFC 8259 / talos last-write-wins semantics for objects
      case reverse [v | (k, v) <- kvs, k == psKey s] of
        (v:_) -> go ss v
        []    -> Nothing
    go (s:ss) (JValArray xs) =
      case psIndex s of
        Just idx | idx >= 0 && idx < length xs -> go ss (xs !! idx)
        _ -> Nothing
    go (_:_) _ = Nothing

genTrickyPointerDoc :: Int -> Gen JsonValue
genTrickyPointerDoc depth
  | depth <= 0 = Gen.choice
      [ pure JValNull
      , JValBool <$> Gen.bool
      , JValNumber . fromIntegral <$> Gen.int (Range.linear (-100) 100)
      , JValString <$> genMinefieldText
      ]
  | otherwise = Gen.choice
      [ genTrickyPointerDoc 0
      , JValArray <$> Gen.list (Range.linear 0 4) (genTrickyPointerDoc (depth - 1))
      , do
          keys <- Gen.list (Range.linear 0 5) $ Gen.choice
            [ Gen.element ["a/b", "m~n", "~0", "~1", "~01", "", "0", "01", "a", "café", "x/y~z"]
            , genMinefieldText
            ]
          let uniqKeys = M.keys (M.fromList [(k, ()) | k <- keys])
          vals <- mapM (\k -> (k,) <$> genTrickyPointerDoc (depth - 1)) uniqKeys
          pure (JValObject vals)
      ]

collectPaths :: JsonValue -> [[T.Text]]
collectPaths v = [] : case v of
  JValObject kvs -> [ k : p | (k, val) <- kvs, p <- collectPaths val ]
  JValArray xs   -> [ T.pack (show i) : p | (i, val) <- zip [0 :: Int ..] xs, p <- collectPaths val ]
  _              -> []

escapeSeg :: T.Text -> T.Text
escapeSeg = T.replace "/" "~1" . T.replace "~" "~0"

segsToPointerText :: [T.Text] -> T.Text
segsToPointerText [] = ""
segsToPointerText ss = T.concat (map (\s -> "/" <> escapeSeg s) ss)

prop_pointer_differential_vs_tree :: Property
prop_pointer_differential_vs_tree = withTests 300 $ property $ do
  doc <- forAll (genTrickyPointerDoc 3)
  -- Render with minefield escaping so object keys also exercise \uXXXX escapes!
  rawJsonBytes <- forAll (genMinefieldEncoded doc)
  let validPaths = collectPaths doc
  chosenSegs <- forAll $ Gen.frequency
    [ (3, Gen.element validPaths)
    , (1, Gen.list (Range.linear 1 4) (Gen.element ["0", "01", "-1", "99", "missing", "a/b", "m~n", "~01", ""]))
    ]
  let ptrTxt = segsToPointerText chosenSegs
  case parsePointer ptrTxt of
    Left err -> do
      H.annotate ("parsePointer failed on canonical pointer: " ++ show err)
      H.failure
    Right ptr -> do
      let expected = evalPointerRef ptr doc
          actual   = decodeStream rawJsonBytes (atPointer ptr (decodeJson @JsonValue))
      case (expected, actual) of
        (Just ev, Right av) -> av === ev
        (Nothing, Left _)   -> pure ()
        (e, a) -> do
          H.annotate ("Pointer: " ++ T.unpack ptrTxt)
          H.annotate ("Expected: " ++ show e)
          H.annotate ("Actual:   " ++ show a)
          H.failure

pointerOffsetUnitTest :: TestTree
pointerOffsetUnitTest = testCase "atPointer reports actual non-zero byte offset when indexing scalar" $ do
  let bs = "{\"user\": {\"age\": 42}}"
  case decodeStream bs (atPointerText "/user/age/foo" decodeInt64) of
    Left err -> case unwrapErrorPath err of
      (segs, ExpectedType _ off) -> do
        assertEqual "path" [PathKey "user", PathKey "age"] segs
        assertBool ("expected offset > 0, got " ++ show off) (off > 0)
      other -> assertFailure ("Expected ExpectedType with offset > 0, got: " ++ show other)
    other -> assertFailure ("Expected Left, got: " ++ show other)

--------------------------------------------------------------------------------
-- Exact max-depth boundary across all 6 combinators
--------------------------------------------------------------------------------

mkNestedArrays :: Int -> BS.ByteString
mkNestedArrays d = BS8.pack (replicate d '[' ++ "1" ++ replicate d ']')

mkNestedSingleObjects :: Int -> BS.ByteString
mkNestedSingleObjects d =
  BS8.pack (concat (replicate d "{\"a\":") ++ "1" ++ replicate d '}')

decodeNestedSingleObj :: Int -> Decoder Int64
decodeNestedSingleObj 0 = decodeInt64
decodeNestedSingleObj k = withObjectSingle $ \rk ->
  if eqKey "a" rk
    then decodeNestedSingleObj (k - 1)
    else failDecoder (CustomError "bad key")

decodeNestedArraySeq :: Int -> Decoder Int64
decodeNestedArraySeq 0 = decodeInt64
decodeNestedArraySeq k = runArraySeq (arrayElem (decodeNestedArraySeq (k - 1)))

prop_max_depth_exact_boundary :: Property
prop_max_depth_exact_boundary = withTests 100 $ property $ do
  d <- forAll $ Gen.int (Range.linear 1 12)
  let arrOk   = mkNestedArrays d
      arrFail = mkNestedArrays (d + 1)
      objOk   = mkNestedSingleObjects d
      objFail = mkNestedSingleObjects (d + 1)

  -- 1. JsonValue (withArrayFold & withObject)
  H.assert (not (isLeft (decodeWithMaxDepth @JsonValue d arrOk)))
  case decodeWithMaxDepth @JsonValue d arrFail of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  H.assert (not (isLeft (decodeWithMaxDepth @JsonValue d objOk)))
  case decodeWithMaxDepth @JsonValue d objFail of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  -- 2. skipValue
  H.assert (not (isLeft (decodeStreamWithMaxDepth d arrOk skipValue)))
  case decodeStreamWithMaxDepth d arrFail skipValue of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  -- 3. decodeRawJson
  H.assert (not (isLeft (decodeStreamWithMaxDepth d arrOk decodeRawJson)))
  case decodeStreamWithMaxDepth d arrFail decodeRawJson of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  -- 4. withObjectSingle
  decodeStreamWithMaxDepth d objOk (decodeNestedSingleObj d) === Right 1
  case decodeStreamWithMaxDepth d objFail (decodeNestedSingleObj (d + 1)) of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  -- 5. runArraySeq
  decodeStreamWithMaxDepth d arrOk (decodeNestedArraySeq d) === Right 1
  case decodeStreamWithMaxDepth d arrFail (decodeNestedArraySeq (d + 1)) of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  -- 6. atPointer
  let ptrOkTxt   = T.replicate d "/a"
      ptrFailTxt = T.replicate (d + 1) "/a"
  decodeStreamWithMaxDepth d objOk (atPointerText ptrOkTxt decodeInt64) === Right 1
  case decodeStreamWithMaxDepth d objFail (atPointerText ptrFailTxt decodeInt64) of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  -- 7. withMaxDepth can ONLY tighten, NEVER relax an enclosing budget,
  --    and reports the exact effective tightened limit!
  case decodeStreamWithMaxDepth d arrFail (withMaxDepth (d + 100) (decodeJson @JsonValue)) of
    Left (MaxDepthExceeded lim) -> lim === d
    other -> H.annotate (show other) >> H.failure

  let tighter = max 1 (d - 1)
  case decodeStreamWithMaxDepth d (mkNestedArrays (tighter + 1)) (withMaxDepth tighter (decodeJson @JsonValue)) of
    Left (MaxDepthExceeded lim) -> lim === tighter
    other -> H.annotate (show other) >> H.failure

  -- 8. DecoderT reports exact effective limit too
  case decodeStreamWithMaxDepthT d arrFail (liftDecoder (decodeJson @JsonValue)) of
    Identity (Left (MaxDepthExceeded lim)) -> lim === d
    other -> H.annotate (show other) >> H.failure

--------------------------------------------------------------------------------
-- Strict FromJsonKey boundaries & Ryu Double bit-exact property
--------------------------------------------------------------------------------

fromJsonKeyStrictUnitTests :: TestTree
fromJsonKeyStrictUnitTests = testGroup "Strict FromJsonKey numeric key boundaries"
  [ testCase "rejects whitespace, leading '+', leading zeros, overflow & negative unsigned" $ do
      let badIntKeys = ["", " ", " 1", "1 ", "\t42", "+1", "+0", "01", "-01", "00", "1.0", "1e2", "abc", "-"]
      mapM_ (\k -> do
        assertBool ("Int rejects " ++ show k)     (isLeft (fromJsonKey @Int k))
        assertBool ("Int64 rejects " ++ show k)   (isLeft (fromJsonKey @Int64 k))
        assertBool ("Integer rejects " ++ show k) (isLeft (fromJsonKey @Integer k))
        assertBool ("Word64 rejects " ++ show k)  (isLeft (fromJsonKey @Word64 k))
        assertBool ("Natural rejects " ++ show k) (isLeft (fromJsonKey @Natural k))
        ) badIntKeys
      -- Range boundaries
      assertEqual "Int8 min"   (Right (minBound :: Int8))   (fromJsonKey "-128")
      assertEqual "Int8 max"   (Right (maxBound :: Int8))   (fromJsonKey "127")
      assertBool  "Int8 -129"  (isLeft (fromJsonKey @Int8 "-129"))
      assertBool  "Int8 128"   (isLeft (fromJsonKey @Int8 "128"))
      assertEqual "Word8 max"  (Right (maxBound :: Word8))  (fromJsonKey "255")
      assertBool  "Word8 -1"   (isLeft (fromJsonKey @Word8 "-1"))
      assertBool  "Word8 256"  (isLeft (fromJsonKey @Word8 "256"))
      assertEqual "Int64 min"  (Right (minBound :: Int64))  (fromJsonKey "-9223372036854775808")
      assertEqual "Int64 max"  (Right (maxBound :: Int64))  (fromJsonKey "9223372036854775807")
      assertBool  "Int64 ovf"  (isLeft (fromJsonKey @Int64 "9223372036854775808"))
      assertEqual "Word64 max" (Right (maxBound :: Word64)) (fromJsonKey "18446744073709551615")
      assertBool  "Word64 ovf" (isLeft (fromJsonKey @Word64 "18446744073709551616"))
      assertBool  "Word64 -0"  (isLeft (fromJsonKey @Word64 "-0"))
      assertBool  "Natural -1" (isLeft (fromJsonKey @Natural "-1"))
  ]

prop_from_json_key_roundtrip :: Property
prop_from_json_key_roundtrip = withTests 300 $ property $ do
  mInt8  <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.int8 Range.linearBounded <*> Gen.bool)
  mInt16 <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.int16 Range.linearBounded <*> Gen.bool)
  mInt32 <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.int32 Range.linearBounded <*> Gen.bool)
  mInt64 <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.int64 Range.linearBounded <*> Gen.bool)
  mW8    <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.word8 Range.linearBounded <*> Gen.bool)
  mW16   <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.word16 Range.linearBounded <*> Gen.bool)
  mW32   <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.word32 Range.linearBounded <*> Gen.bool)
  mW64   <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.word64 Range.linearBounded <*> Gen.bool)
  mBig   <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> Gen.integral (Range.linear (-(10 :: Integer)^(30::Int)) ((10 :: Integer)^(30::Int))) <*> Gen.bool)
  mNat   <- forAll $ Gen.map (Range.linear 0 10) ((,) <$> (fromIntegral <$> Gen.integral (Range.linear (0 :: Integer) (10^(30::Int)))) <*> Gen.bool)

  decode (encode mInt8)  === Right mInt8
  decode (encode mInt16) === Right mInt16
  decode (encode mInt32) === Right mInt32
  decode (encode mInt64) === Right mInt64
  decode (encode mW8)    === Right mW8
  decode (encode mW16)   === Right mW16
  decode (encode mW32)   === Right mW32
  decode (encode mW64)   === Right mW64
  decode (encode mBig)   === Right mBig
  decode (encode (mNat :: M.Map Natural Bool)) === Right mNat

prop_ryu_double_bit_exact :: Property
prop_ryu_double_bit_exact = withTests 2000 $ property $ do
  w <- forAll $ Gen.choice
    [ Gen.word64 Range.constantBounded
    , Gen.element
        [ 0x0000000000000000, 0x8000000000000000 -- +0.0, -0.0
        , 0x0000000000000001, 0x8000000000000001 -- min subnormal
        , 0x000FFFFFFFFFFFFF, 0x0010000000000000 -- max subnormal / min normal
        , 0x7FEFFFFFFFFFFFFF, 0xFFEFFFFFFFFFFFFF -- +/- max finite
        , 0x3FB999999999999A -- 0.1
        , 0x400921FB54442D18 -- pi
        ]
    ]
  let expBits = (w `shiftR` 52) .&. 0x7FF
      d = castWord64ToDouble w
  if expBits == 0x7FF
    then encode d === "null"
    else do
      let !enc = encode d
      case decode @Double enc of
        Left err -> H.annotate (show err ++ " for " ++ BS8.unpack enc) >> H.failure
        Right d2 -> castDoubleToWord64 d2 === w
      case Aeson.eitherDecodeStrict' @Double enc of
        Left err -> H.annotate ("aeson failed: " ++ err ++ " for " ++ BS8.unpack enc) >> H.failure
        Right dA ->
          if d == 0
            then dA === 0
            else castDoubleToWord64 dA === w

--------------------------------------------------------------------------------
-- Top-level audit test group
--------------------------------------------------------------------------------

auditTests :: TestTree
auditTests = testGroup "Edge-Case & Invariant Properties"
  [ testProperty "reusable Parser lazy-IO & workspace auto-grow aliasing" prop_parser_reuse_no_aliasing
  , testProperty "SIMD/SWAR ToJson escaping across offsets 0..32" prop_encode_text_offsets_and_alignments
  , encodeBufferBoundaryUnitTests
  , testProperty "diagnostics totality & bounds across arbitrary bytes" prop_diagnostics_total_and_accurate
  , diagnosticsAuditUnitTests
  , testProperty "differential atPointer vs JsonValue tree walker" prop_pointer_differential_vs_tree
  , pointerOffsetUnitTest
  , testProperty "exact max-depth boundary (d ok, d+1 fails) across all 6 combinators" prop_max_depth_exact_boundary
  , fromJsonKeyStrictUnitTests
  , testProperty "FromJsonKey / ToJsonKey round-trip across numeric types" prop_from_json_key_roundtrip
  , testProperty "Ryu pure-Haskell Double encoder bit-exact round-trip (2,000 cases)" prop_ryu_double_bit_exact
  ]
