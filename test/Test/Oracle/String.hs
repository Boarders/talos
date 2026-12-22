{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Readable reference oracles for the low-level string scanner and RFC 8259
-- unescaper in "Data.Talos.Internal.String" ('scanStringEnd#',
-- 'decodeStringAt#', 'eqRawSliceByteArray#').
module Test.Oracle.String
  ( oracleScanStringEnd
  , oracleDecodeJsonString
  , stringOracleTests
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (chr, digitToInt, isHexDigit)
import Data.Talos.Error (JsonError)
import Data.Talos.Internal.Buffer (PaddedBuffer(..), fromByteString)
import Data.Talos.Internal.String
  ( decodeStringAt#
  , eqRawSliceByteArray#
  , scanStringEnd#
  )
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import GHC.Exts (Int(..))
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Numeric (showHex)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

--------------------------------------------------------------------------------
-- Readable reference oracles
--------------------------------------------------------------------------------

-- | Readable byte-by-byte scan from @start@ (byte immediately after opening
-- quote) to the closing unescaped quote. Returns @(closeQuoteOffset, sawBackslash)@.
oracleScanStringEnd :: BS.ByteString -> Int -> (Int, Bool)
oracleScanStringEnd bs start = go start False
  where
    go !p !hasEsc =
      case BS.index bs p of
        0x22 -> (p, hasEsc)
        0x5C -> go (p + 2) True
        _    -> go (p + 1) hasEsc

-- | Readable RFC 8259 JSON string decoder operating on raw bytes starting at
-- @quoteOff@ (assuming structural scanning already validated UTF-8 and closed
-- quotes). Returns @Nothing@ on invalid escape / surrogate sequence, or
-- @Just decodedText@ on success.
oracleDecodeJsonString :: BS.ByteString -> Int -> Maybe T.Text
oracleDecodeJsonString bs quoteOff
  | quoteOff >= BS.length bs || BS.index bs quoteOff /= 0x22 = Nothing
  | otherwise =
      let (endOff, _) = oracleScanStringEnd bs (quoteOff + 1)
          inner       = BS.unpack (BS.take (endOff - (quoteOff + 1)) (BS.drop (quoteOff + 1) bs))
      in unescapeBytes inner >>= either (const Nothing) Just . TE.decodeUtf8' . BS.pack
  where
    unescapeBytes :: [Word8] -> Maybe [Word8]
    unescapeBytes [] = Just []
    unescapeBytes (0x5C : rest) =
      case rest of
        []          -> Nothing
        (0x22 : r)  -> (0x22 :) <$> unescapeBytes r -- \"
        (0x5C : r)  -> (0x5C :) <$> unescapeBytes r -- \\
        (0x2F : r)  -> (0x2F :) <$> unescapeBytes r -- \/
        (0x62 : r)  -> (0x08 :) <$> unescapeBytes r -- \b
        (0x66 : r)  -> (0x0C :) <$> unescapeBytes r -- \f
        (0x6E : r)  -> (0x0A :) <$> unescapeBytes r -- \n
        (0x72 : r)  -> (0x0D :) <$> unescapeBytes r -- \r
        (0x74 : r)  -> (0x09 :) <$> unescapeBytes r -- \t
        (0x75 : r)  -> decodeUnicodeEscape r        -- \uXXXX
        _           -> Nothing
    unescapeBytes (b : rest) = (b :) <$> unescapeBytes rest

    parseHex4 :: [Word8] -> Maybe (Int, [Word8])
    parseHex4 (a : b : c : d : rest)
      | all (isHexDigit . toAsciiChar) [a, b, c, d] =
          let val = digitToInt (toAsciiChar a) * 4096
                  + digitToInt (toAsciiChar b) * 256
                  + digitToInt (toAsciiChar c) * 16
                  + digitToInt (toAsciiChar d)
          in Just (val, rest)
    parseHex4 _ = Nothing

    toAsciiChar :: Word8 -> Char
    toAsciiChar = chr . fromIntegral

    decodeUnicodeEscape :: [Word8] -> Maybe [Word8]
    decodeUnicodeEscape xs = do
      (cp1, rest1) <- parseHex4 xs
      if cp1 >= 0xD800 && cp1 <= 0xDBFF
        then case rest1 of
               (0x5C : 0x75 : rest2) -> do
                 (cp2, rest3) <- parseHex4 rest2
                 if cp2 >= 0xDC00 && cp2 <= 0xDFFF
                   then do
                     let fullCp = 0x10000 + (cp1 - 0xD800) * 1024 + (cp2 - 0xDC00)
                         utf8   = BS.unpack (TE.encodeUtf8 (T.singleton (chr fullCp)))
                     (utf8 ++) <$> unescapeBytes rest3
                   else Nothing
               _ -> Nothing
        else if cp1 >= 0xDC00 && cp1 <= 0xDFFF
          then Nothing
          else do
            let utf8 = BS.unpack (TE.encodeUtf8 (T.singleton (chr cp1)))
            (utf8 ++) <$> unescapeBytes rest1

--------------------------------------------------------------------------------
-- Fast wrappers
--------------------------------------------------------------------------------

runScanStringEnd :: BS.ByteString -> Int -> (Int, Bool)
runScanStringEnd bs (I# start#) =
  let !(PaddedBuffer ba# _ _) = fromByteString bs
      !(# end#, hasEsc# #) = scanStringEnd# ba# start#
  in (I# end#, I# hasEsc# /= 0)

runDecodeStringAt :: BS.ByteString -> Int -> Either JsonError T.Text
runDecodeStringAt bs (I# quoteOff#) =
  let !(PaddedBuffer ba# _ _) = fromByteString bs
  in case decodeStringAt# ba# quoteOff# of
       (# err | #) -> Left err
       (# | txt #) -> Right txt

runEqRawSlice :: BS.ByteString -> Int -> Int -> BS.ByteString -> Bool
runEqRawSlice haystack (I# off#) (I# len#) needle =
  let !(PaddedBuffer hBa# _ _) = fromByteString haystack
      !(PaddedBuffer nBa# (I# nLen#) _) = fromByteString needle
  in eqRawSliceByteArray# hBa# off# len# nBa# nLen#

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

padHex4 :: Int -> String
padHex4 n =
  let s = showHex n ""
  in replicate (4 - length s) '0' ++ s

genHexCase :: String -> Gen String
genHexCase = mapM (\c -> Gen.element [c, toUpperHex c])
  where
    toUpperHex ch
      | ch >= 'a' && ch <= 'f' = chr (fromEnum ch - 32)
      | otherwise              = ch

-- | Generate a valid JSON string body (raw bytes between quotes) with a mix of
-- zero-escape chunks, simple escapes, BMP \uXXXX, and surrogate pairs.
genValidEscapedBody :: Gen BS.ByteString
genValidEscapedBody = BS.concat <$> Gen.list (Range.linear 0 25) (Gen.frequency
  [ (35, BS8.pack <$> Gen.list (Range.linear 1 12) (Gen.element (['a'..'z'] ++ ['0'..'9'] ++ " !#$%&'()*+,-./:;<=>?@[]^_`{|}~")))
  , (15, TE.encodeUtf8 . T.singleton <$> Gen.element ['\x00E9', '\x20AC', '\x65E5', '\x1F600', '\x10FFFF'])
  , (20, Gen.element ["\\\"", "\\\\", "\\/", "\\b", "\\f", "\\n", "\\r", "\\t"])
  , (15, do
      -- Valid BMP codepoint (excluding surrogates 0xD800..0xDFFF)
      cp <- Gen.choice [Gen.int (Range.linear 0x0000 0xD7FF), Gen.int (Range.linear 0xE000 0xFFFF)]
      hex <- genHexCase (padHex4 cp)
      pure (BS8.pack ("\\u" ++ hex)))
  , (15, do
      -- Valid UTF-16 surrogate pair for supplementary plane U+10000..U+10FFFF
      cp <- Gen.int (Range.linear 0x10000 0x10FFFF)
      let cp' = cp - 0x10000
          hi  = 0xD800 + (cp' `div` 1024)
          lo  = 0xDC00 + (cp' `mod` 1024)
      hHi <- genHexCase (padHex4 hi)
      hLo <- genHexCase (padHex4 lo)
      pure (BS8.pack ("\\u" ++ hHi ++ "\\u" ++ hLo)))
  ])

-- | Generate a JSON string body containing a mix of valid fragments and
-- malformed escape sequences (invalid letters, truncated \u, lone surrogates).
genMaybeInvalidEscapedBody :: Gen BS.ByteString
genMaybeInvalidEscapedBody = do
  pre <- genValidEscapedBody
  mid <- Gen.element
    [ "\\x"
    , "\\a"
    , "\\0"
    , "\\u"
    , "\\u12"
    , "\\u123"
    , "\\u123G"
    , "\\uD800"
    , "\\uDBFF"
    , "\\uDC00"
    , "\\uDFFF"
    , "\\uD800\\u0041"
    , "\\uD800\\n"
    , "\\uD800\\uD800"
    , "\\uDC00\\uD800"
    , "\\u0041"
    , "\\\""
    , "\\\\"
    ]
  suf <- genValidEscapedBody
  pure (pre <> mid <> suf)

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

prop_scanStringEnd_vs_oracle :: Property
prop_scanStringEnd_vs_oracle = withTests 400 $ property $ do
  prefix <- forAll (BS8.pack <$> Gen.list (Range.linear 0 40) (Gen.element (" ,:[{abc123" :: String)))
  body   <- forAll genValidEscapedBody
  suffix <- forAll (BS8.pack <$> Gen.list (Range.linear 0 20) (Gen.element (" ,:]}\"\\abc" :: String)))
  let full     = prefix <> "\"" <> body <> "\"" <> suffix
      startOff = BS.length prefix + 1
  runScanStringEnd full startOff === oracleScanStringEnd full startOff

prop_decodeStringAt_valid_vs_oracle :: Property
prop_decodeStringAt_valid_vs_oracle = withTests 500 $ property $ do
  prefix <- forAll (BS8.pack <$> Gen.list (Range.linear 0 25) (Gen.element (" ,:[{" :: String)))
  body   <- forAll genValidEscapedBody
  suffix <- forAll (BS8.pack <$> Gen.list (Range.linear 0 15) (Gen.element (" ,:]}" :: String)))
  let full     = prefix <> "\"" <> body <> "\"" <> suffix
      quoteOff = BS.length prefix
  either (const Nothing) Just (runDecodeStringAt full quoteOff)
    === oracleDecodeJsonString full quoteOff

prop_decodeStringAt_invalid_vs_oracle :: Property
prop_decodeStringAt_invalid_vs_oracle = withTests 400 $ property $ do
  prefix <- forAll (BS8.pack <$> Gen.list (Range.linear 0 20) (Gen.element (" ,:[{" :: String)))
  body   <- forAll genMaybeInvalidEscapedBody
  let full     = prefix <> "\"" <> body <> "\""
      quoteOff = BS.length prefix
  either (const Nothing) Just (runDecodeStringAt full quoteOff)
    === oracleDecodeJsonString full quoteOff

prop_eqRawSliceByteArray_vs_oracle :: Property
prop_eqRawSliceByteArray_vs_oracle = withTests 400 $ property $ do
  haystack <- forAll (Gen.bytes (Range.linear 0 120))
  off      <- forAll (Gen.int (Range.linear 0 (BS.length haystack)))
  len      <- forAll (Gen.int (Range.linear 0 (BS.length haystack - off)))
  let slice = BS.take len (BS.drop off haystack)
  needle <- forAll $ Gen.frequency
    [ (45, pure slice)
    , (35, Gen.bytes (Range.linear 0 40))
    , (20, do
        -- Single-byte mutation of the exact slice
        if BS.null slice
          then Gen.bytes (Range.linear 1 4)
          else do
            idx <- Gen.int (Range.linear 0 (BS.length slice - 1))
            let (l, r) = BS.splitAt idx slice
            pure (l <> BS.singleton (BS.head r + 1) <> BS.tail r))
    ]
  runEqRawSlice haystack off len needle === (slice == needle)

stringOracleTests :: TestTree
stringOracleTests = testGroup "String Internals (fast unescaper/scanner vs readable oracle)"
  [ testProperty "scanStringEnd# vs byte-by-byte oracle"          prop_scanStringEnd_vs_oracle
  , testProperty "decodeStringAt# valid escapes vs oracle"        prop_decodeStringAt_valid_vs_oracle
  , testProperty "decodeStringAt# malformed escapes vs oracle"    prop_decodeStringAt_invalid_vs_oracle
  , testProperty "eqRawSliceByteArray# vs ByteString slice (==)"  prop_eqRawSliceByteArray_vs_oracle
  ]
