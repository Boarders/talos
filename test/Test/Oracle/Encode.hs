{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Readable byte-by-byte encoding reference oracles vs Talos's SIMD/SWAR
-- string encoder ('encodeTextFast', 'encodeTextBuilder') and 2-digits-at-a-time
-- integer formatters ('encodeInt64Builder', 'encodeWord64Builder').
module Test.Oracle.Encode
  ( oracleEscapeByte
  , oracleEscapeBytes
  , oracleEncodeJsonStringBytes
  , encodeOracleTests
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import Data.ByteString.Builder.Extra
  ( toLazyByteStringWith
  , untrimmedStrategy
  )
import Data.ByteString.Builder.Internal
  ( BufferRange(..)
  , BuildStep
  , builder
  , bufferFull
  )
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.Char (chr)
import qualified Data.Fixed as Fixed
import Data.Int (Int64)
import Data.Talos.Decode (decode)
import Data.Talos.Encode (encode)
import Data.Talos.Internal.Buffer (PaddedBuffer(..), fromByteString)
import Data.Talos.Internal.Encode
  ( encodeDoubleBuilder
  , encodeFloatBuilder
  , encodeInt64Builder
  , encodeTextBuilder
  , encodeWord64Builder
  )
import Data.Talos.Internal.Encode.Fast (encodeTextFast)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as Time
import Data.Word (Word32, Word64, Word8)
import Foreign.Ptr (Ptr, minusPtr, plusPtr)
import Foreign.Storable (poke)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import GHC.Exts
  ( Int(..)
  , Int#
  , indexWord8Array#
  , isTrue#
  , word2Int#
  , word8ToWord#
  , (+#)
  , (<#)
  , (==#)
  , (>=#)
  )
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Numeric (showHex)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

--------------------------------------------------------------------------------
-- Readable byte-by-byte RFC 8259 string escaping oracle
--------------------------------------------------------------------------------

-- | Escape a single byte according to RFC 8259 Section 7.
-- Bytes @>= 0x20@ other than @\"@ and @\\@ (including all UTF-8 multi-byte
-- sequences @0x80..0xFF@) pass through unchanged.
oracleEscapeByte :: Word8 -> BS.ByteString
oracleEscapeByte 0x22 = "\\\""
oracleEscapeByte 0x5C = "\\\\"
oracleEscapeByte 0x0A = "\\n"
oracleEscapeByte 0x0D = "\\r"
oracleEscapeByte 0x09 = "\\t"
oracleEscapeByte 0x08 = "\\b"
oracleEscapeByte 0x0C = "\\f"
oracleEscapeByte b
  | b < 0x20  =
      let hex = showHex b ""
          padded = if length hex == 1 then '0' : hex else hex
      in BS8.pack ("\\u00" ++ padded)
  | otherwise = BS.singleton b

-- | Byte-by-byte escape transform (without surrounding quotes).
oracleEscapeBytes :: BS.ByteString -> BS.ByteString
oracleEscapeBytes = BS.concatMap oracleEscapeByte

-- | Byte-by-byte RFC 8259 JSON string encoding (with surrounding quotes).
oracleEncodeJsonStringBytes :: BS.ByteString -> BS.ByteString
oracleEncodeJsonStringBytes bs = "\"" <> oracleEscapeBytes bs <> "\""

--------------------------------------------------------------------------------
-- Direct harness for encodeTextFast on arbitrary ByteArray# slices
--------------------------------------------------------------------------------

-- | Run 'encodeTextFast' directly on the slice @[off .. off + len)@ of an
-- arbitrary raw 'BS.ByteString', using the specified Builder chunk size to
-- stress 'bufferFull' boundaries mid-SIMD-loop.
runEncodeTextFastSlice :: Int -> BS.ByteString -> Int -> Int -> BS.ByteString
runEncodeTextFastSlice chunkSize rawBs off len =
  let !(PaddedBuffer ba# _ _) = fromByteString rawBs
      !(I# off#) = off
      !(I# end#) = off + len
      bldr = builder $ \k ->
        encodeTextFast ba# end# writeEsc (goTail k) off#
      goTail :: BuildStep a -> Int# -> BuildStep a
      goTail k p (BufferRange op ope)
        | isTrue# (p >=# end#)  = k (BufferRange op ope)
        | ope `minusPtr` op < 6 = pure $ bufferFull 6 op (goTail k p)
        | otherwise =
            let !b = word2Int# (word8ToWord# (indexWord8Array# ba# p))
            in if isTrue# (b ==# 0x22#) || isTrue# (b ==# 0x5C#) || isTrue# (b <# 0x20#)
                 then do
                   op' <- writeEsc op b
                   goTail k (p +# 1#) (BufferRange op' ope)
                 else do
                   poke op (fromIntegral (I# b) :: Word8)
                   goTail k (p +# 1#) (BufferRange (op `plusPtr` 1) ope)
  in BSL.toStrict $
       toLazyByteStringWith (untrimmedStrategy chunkSize chunkSize) BSL.empty bldr
  where
    writeEsc :: Ptr Word8 -> Int# -> IO (Ptr Word8)
    writeEsc op b# = do
      let esc = oracleEscapeByte (fromIntegral (I# b#))
      mapM_ (\(i, w) -> poke (op `plusPtr` i) w) (zip [0 ..] (BS.unpack esc))
      pure (op `plusPtr` BS.length esc)

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genBoundaryLen :: Gen Int
genBoundaryLen = Gen.frequency
  [ (50, Gen.element [0, 1, 2, 7, 8, 9, 14, 15, 16, 17, 21, 22, 23, 31, 32, 33, 47, 48, 49, 63, 64, 65])
  , (50, Gen.int (Range.linear 0 200))
  ]

-- | Raw bytes packed with SIMD/SWAR escape-detection boundary values:
-- 0x00..0x23, 0x5B..0x5D, 0x7E..0x81, 0xFE..0xFF plus arbitrary bytes.
genEncodeStressBytes :: Gen BS.ByteString
genEncodeStressBytes = do
  n <- genBoundaryLen
  BS.pack <$> Gen.list (Range.singleton n) (Gen.frequency
    [ (45, Gen.word8 (Range.linear 0x23 0x7E)) -- clean runs (fast SIMD bulk-copy)
    , (25, Gen.element
        [ 0x00, 0x01, 0x07, 0x08, 0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x1E, 0x1F
        , 0x20, 0x21, 0x22, 0x23, 0x5B, 0x5C, 0x5D, 0x7F, 0x80, 0x81, 0xFE, 0xFF
        ])
    , (30, Gen.word8 Range.constantBounded)
    ])

-- | Valid Unicode 'T.Text' with control chars, quotes, backslashes, ASCII
-- boundaries, and multi-byte UTF-8 characters.
genEncodeStressText :: Gen T.Text
genEncodeStressText = do
  n <- genBoundaryLen
  T.pack <$> Gen.list (Range.singleton n) (Gen.frequency
    [ (40, Gen.element (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ " !#$%&'()*+,-./:;<=>?@[]^_`{|}~"))
    , (25, chr <$> Gen.int (Range.linear 0x00 0x23)) -- all control chars + space + ! + " + #
    , (15, Gen.element ['"', '\\', '[', ']', '\DEL'])
    , (20, Gen.element ['\x0080', '\x00E9', '\x07FF', '\x0800', '\x20AC', '\x65E5', '\xD7FF', '\xE000', '\xFFFF', '\x10000', '\x1F600', '\x10FFFF'])
    ])

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

-- | Direct SIMD/SWAR 'encodeTextFast' test on arbitrary raw byte slices
-- (including non-zero ByteArray# start offsets and tiny 22..64-byte Builder
-- chunks that force repeated 'bufferFull' flushes mid-chunk).
prop_encodeTextFast_raw_bytes_vs_oracle :: Property
prop_encodeTextFast_raw_bytes_vs_oracle = withTests 500 $ property $ do
  prefix    <- forAll (Gen.bytes (Range.linear 0 19))
  payload   <- forAll genEncodeStressBytes
  suffix    <- forAll (Gen.bytes (Range.linear 0 19))
  chunkSize <- forAll (Gen.element [1, 5, 6, 13, 14, 21, 22, 23, 24, 32, 48, 64, 4096])
  let full = prefix <> payload <> suffix
      off  = BS.length prefix
      len  = BS.length payload
  runEncodeTextFastSlice chunkSize full off len === oracleEscapeBytes payload

-- | 'encodeTextBuilder' (including sliced 'T.Text' with non-zero UTF-8 byte
-- offsets via 'T.drop'/'T.take') vs readable byte-by-byte RFC 8259 oracle.
prop_encodeTextBuilder_vs_oracle :: Property
prop_encodeTextBuilder_vs_oracle = withTests 500 $ property $ do
  t         <- forAll genEncodeStressText
  dropN     <- forAll (Gen.int (Range.linear 0 (T.length t)))
  takeN     <- forAll (Gen.int (Range.linear 0 (T.length t - dropN)))
  chunkSize <- forAll (Gen.element [1, 5, 6, 13, 14, 21, 22, 24, 32, 4096])
  let sliced = T.take takeN (T.drop dropN t)
      actual = BSL.toStrict $
        toLazyByteStringWith (untrimmedStrategy chunkSize chunkSize) BSL.empty
                             (encodeTextBuilder sliced)
      expected = oracleEncodeJsonStringBytes (TE.encodeUtf8 sliced)
  actual === expected

-- | Fast 2-digits-at-a-time 'encodeInt64Builder' vs 'show'.
prop_encodeInt64_vs_oracle :: Property
prop_encodeInt64_vs_oracle = withTests 500 $ property $ do
  n <- forAll $ Gen.frequency
    [ (40, Gen.int64 Range.constantBounded)
    , (30, Gen.int64 (Range.linear (-100000) 100000))
    , (30, Gen.element
        [ minBound, minBound + 1, -1000000000000000000, -100000000, -10000
        , -1000, -100, -99, -10, -9, -1, 0, 1, 9, 10, 99, 100, 999, 1000
        , 9999, 10000, 99999999, 100000000, 1000000000000000000
        , maxBound - 1, maxBound
        ])
    ]
  let actual = BSL.toStrict (BSB.toLazyByteString (encodeInt64Builder n))
  actual === BS8.pack (show n)

-- | Fast 2-digits-at-a-time 'encodeWord64Builder' vs 'show'.
prop_encodeWord64_vs_oracle :: Property
prop_encodeWord64_vs_oracle = withTests 500 $ property $ do
  w <- forAll $ Gen.frequency
    [ (40, Gen.word64 Range.constantBounded)
    , (30, Gen.word64 (Range.linear 0 100000))
    , (30, Gen.element
        [ 0, 1, 9, 10, 99, 100, 999, 1000, 9999, 10000
        , 99999999, 100000000, 9999999999999999, 10000000000000000
        , 9999999999999999999, 10000000000000000000, maxBound - 1, maxBound
        ])
    ]
  let actual = BSL.toStrict (BSB.toLazyByteString (encodeWord64Builder w))
  actual === BS8.pack (show w)

-- | Targeted Ryu 'encodeDoubleBuilder' & 'encodeFloatBuilder' property:
-- covers powers of 2/5, subnormals, sciExp boundaries (-5/-4/0/15/16),
-- non-finite values (NaN/Infinity/-Infinity -> "null"), and tiny Builder chunks.
prop_ryu_double_and_float_oracle :: Property
prop_ryu_double_and_float_oracle = withTests 600 $ property $ do
  chunkSize <- forAll (Gen.element [1, 5, 13, 21, 27, 28, 32, 4096])
  -- Double
  d <- forAll $ Gen.frequency
    [ (35, castWord64ToDouble <$> Gen.word64 Range.constantBounded)
    , (35, Gen.double (Range.linearFrac (-1e18) 1e18))
    , (30, Gen.element
        [ 0.0, -0.0, 1.0, -1.0, 0.1, 0.2, 0.3, 1e-5, 1e-4, 1e-3, 1e15, 1e16, 1e17
        , 5e-324, 2.2250738585072014e-308, 1.7976931348623157e308, -1.7976931348623157e308
        , 2.0 ** 53, 5.0 ** 22, 0.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0
        ])
    ]
  let dBs = BSL.toStrict $
        toLazyByteStringWith (untrimmedStrategy chunkSize chunkSize) BSL.empty
                             (encodeDoubleBuilder d)
  if isNaN d || isInfinite d
    then dBs === "null"
    else do
      -- Ryu bufferFull 28 invariant: formatted Double never exceeds 26 bytes
      H.assert (BS.length dBs <= 26)
      case decode @Double dBs of
        Right d' ->
          if d == 0
            then d' === 0
            else castDoubleToWord64 d' === castDoubleToWord64 d
        Left err -> H.annotate (show (d, dBs, err)) >> H.failure

  -- Float32
  f <- forAll $ Gen.frequency
    [ (35, castWord32ToFloat <$> Gen.word32 Range.constantBounded)
    , (35, Gen.float (Range.linearFrac (-1e8) 1e8))
    , (30, Gen.element
        [ 0.0, -0.0, 1.0, -1.0, 0.1, 1e-5, 1e-4, 1e7, 1e8
        , 1.4e-45, 1.17549435e-38, 3.4028235e38, -3.4028235e38
        , 0.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0
        ])
    ]
  let fBs = BSL.toStrict $
        toLazyByteStringWith (untrimmedStrategy chunkSize chunkSize) BSL.empty
                             (encodeFloatBuilder f)
  if isNaN f || isInfinite f
    then fBs === "null"
    else do
      H.assert (BS.length fBs <= 26)
      case decode @Float fBs of
        Right f' ->
          if f == 0
            then f' === 0
            else castFloatToWord32 f' === castFloatToWord32 f
        Left err -> H.annotate (show (f, fBs, err)) >> H.failure

-- | Exact decimal precision round-trip for Fixed, NominalDiffTime, and DiffTime
-- (catches any accidental precision loss / overflow via Double in ToJson).
prop_exact_fixed_and_difftime_roundtrip :: Property
prop_exact_fixed_and_difftime_roundtrip = withTests 400 $ property $ do
  -- Values with >16 significant digits (impossible to represent exactly in Double!)
  rawPico <- forAll $ Gen.frequency
    [ (50, Gen.integral (Range.linear (-10^(28 :: Int)) (10^(28 :: Int))))
    , (50, Gen.element
        [ 0, 1, -1, 123456789012345123456789012, -123456789012345123456789012
        , 999999999999999999999999999999, 10^(30 :: Int) + 1
        ])
    ]
  let p :: Fixed.Pico
      p = Fixed.MkFixed rawPico
      ndt :: Time.NominalDiffTime
      ndt = Time.secondsToNominalDiffTime p
      dt :: Time.DiffTime
      dt = Time.picosecondsToDiffTime rawPico
  decode @Fixed.Pico (encode p) === Right p
  decode @Time.NominalDiffTime (encode ndt) === Right ndt
  decode @Time.DiffTime (encode dt) === Right dt

encodeOracleTests :: TestTree
encodeOracleTests = testGroup "Encode Fast-Path (SIMD/SWAR vs readable byte-by-byte oracle)"
  [ testProperty "encodeTextFast on raw ByteArray# slices & tiny buffers" prop_encodeTextFast_raw_bytes_vs_oracle
  , testProperty "encodeTextBuilder on sliced Text & tiny buffers"        prop_encodeTextBuilder_vs_oracle
  , testProperty "encodeInt64Builder 2-digit table vs show"               prop_encodeInt64_vs_oracle
  , testProperty "encodeWord64Builder 2-digit table vs show"              prop_encodeWord64_vs_oracle
  , testProperty "Ryu encodeDoubleBuilder/encodeFloatBuilder vs decode"   prop_ryu_double_and_float_oracle
  , testProperty "Fixed.Pico / NominalDiffTime / DiffTime exact precision" prop_exact_fixed_and_difftime_roundtrip
  ]
