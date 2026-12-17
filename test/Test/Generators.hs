{-# LANGUAGE OverloadedStrings #-}

-- | Shared Hedgehog generators informed by Nicolas Seriot's
-- "Parsing JSON is a Minefield", RFC 8259, and RFC 3629.
module Test.Generators
  ( genMinefieldText
  , genSpecialChar
  , genMinefieldChar
  , genMinefieldDouble
  , genMinefieldScientific
  , genJsonValue
  , genUniqueKeyJsonValue
  , genWs
  , genMinefieldEncoded
  , genEncodedString
  , encodeAllUnicodeEscapes
  , genValidUtf8CliffChar
  , genInvalidUtf8Seq
  , genInvalidJson
  , genTrickyValidJson
  , genAdversarialBytes
  , mutateBytes
  ) where

import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (chr, ord)
import Data.List (nubBy)
import qualified Data.Scientific as Sci
import Data.Talos (JsonValue(..), encode)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Hedgehog (Gen)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

-- | Strings stressing SIMD lexers, escape parity, UTF-8 multi-byte sequences,
-- surrogate pairs, and 16-/64-byte block boundaries.
genMinefieldText :: Gen T.Text
genMinefieldText = Gen.choice
  [ T.pack <$> Gen.list (Range.linear 0 140) genMinefieldChar
  , T.pack <$> Gen.list (Range.linear 0 80) genSpecialChar
  , T.pack <$> Gen.list (Range.linear 60 68) genMinefieldChar
  ]

genSpecialChar :: Gen Char
genSpecialChar = Gen.element
  [ '"', '\\', '#', '{', '}', '[', ']', ':', ',', ' ', '\t', '\n', '\r'
  , '\b', '\f', '\x00', '\x01', '\x1F', '/', 'a', '0', 'é', '日', '😀'
  ]

-- | RFC 3629 UTF-8 byte-length & surrogate boundary cliff codepoints.
genValidUtf8CliffChar :: Gen Char
genValidUtf8CliffChar = Gen.element
  [ '\x00'     -- NUL (1-byte min)
  , '\x1F'     -- max JSON control char
  , '\x7F'     -- DEL (1-byte max)
  , '\x80'     -- 2-byte min (C2 80)
  , '\x07FF'   -- 2-byte max (DF BF)
  , '\x0800'   -- 3-byte min / E0 overlong boundary (E0 A0 80)
  , '\xD7FF'   -- max scalar before UTF-16 surrogates (ED 9F BF)
  , '\xE000'   -- min scalar after UTF-16 surrogates (EE 80 80)
  , '\xFEFF'   -- UTF-8 BOM (legal inside JSON strings)
  , '\xFFFD'   -- replacement character
  , '\xFFFF'   -- 3-byte max (EF BF BF)
  , '\x10000'  -- 4-byte min / F0 overlong boundary / min surrogate pair (F0 90 80 80)
  , '\x10FFFF' -- max Unicode scalar / F4 upper bound / max surrogate pair (F4 8F BF BF)
  ]

-- | Near-miss invalid RFC 3629 UTF-8 byte sequences covering every rejection class.
genInvalidUtf8Seq :: Gen BS.ByteString
genInvalidUtf8Seq = Gen.element
  [ -- Overlong 2-byte (C0/C1)
    BS.pack [0xC0, 0x80]
  , BS.pack [0xC0, 0xAF]
  , BS.pack [0xC1, 0xBF]
    -- Overlong 3-byte (E0 80..9F)
  , BS.pack [0xE0, 0x80, 0x80]
  , BS.pack [0xE0, 0x9F, 0xBF]
    -- UTF-16 surrogates encoded in UTF-8 (ED A0..BF)
  , BS.pack [0xED, 0xA0, 0x80] -- U+D800
  , BS.pack [0xED, 0xAD, 0xBF] -- U+DB7F
  , BS.pack [0xED, 0xB0, 0x80] -- U+DC00
  , BS.pack [0xED, 0xBF, 0xBF] -- U+DFFF
    -- Overlong 4-byte (F0 80..8F)
  , BS.pack [0xF0, 0x80, 0x80, 0x80]
  , BS.pack [0xF0, 0x8F, 0xBF, 0xBF]
    -- Above U+10FFFF (F4 90..BF, F5..FF)
  , BS.pack [0xF4, 0x90, 0x80, 0x80]
  , BS.pack [0xF4, 0xBF, 0xBF, 0xBF]
  , BS.pack [0xF5, 0x80, 0x80, 0x80]
  , BS.pack [0xF8, 0x88, 0x80, 0x80, 0x80]
  , BS.pack [0xFE]
  , BS.pack [0xFF]
    -- Lone continuation bytes
  , BS.pack [0x80]
  , BS.pack [0xBF]
  , BS.pack [0x80, 0x80]
    -- Truncated 2-, 3-, and 4-byte sequences (followed by ASCII / closing quote)
  , BS.pack [0xC2]
  , BS.pack [0xDF]
  , BS.pack [0xE0, 0xA0]
  , BS.pack [0xE2, 0x82]
  , BS.pack [0xF0, 0x90, 0x80]
  , BS.pack [0xF4, 0x8F, 0xBF]
    -- Valid lead byte followed by another lead byte instead of continuation
  , BS.pack [0xC2, 0xC2, 0x80]
  , BS.pack [0xE2, 0xC2, 0x80]
  , BS.pack [0xF0, 0x90, 0xC2, 0x80]
  ]

genMinefieldChar :: Gen Char
genMinefieldChar = Gen.frequency
  [ (35, Gen.ascii)
  , (20, genSpecialChar)
  , (15, genValidUtf8CliffChar)
  , (12, Gen.unicode)
  , (9,  chr <$> Gen.int (Range.linear 0x00 0x1F))
  , (9,  chr <$> Gen.int (Range.linear 0x10000 0x10FFFF))
  ]

-- | Finite IEEE-754 Doubles covering Minefield numeric edge cases:
-- zero, negative zero, integers, tiny subnormals, large powers, fractions.
genMinefieldDouble :: Gen Double
genMinefieldDouble = Gen.frequency
  [ (30, Gen.double (Range.linearFracFrom 0 (-1e9) 1e9))
  , (20, fromIntegral <$> Gen.int64 (Range.linearFrom 0 (-1000000000000) 1000000000000))
  , (15, Gen.element
      [ 0.0, -0.0, 1.0, -1.0, 0.5, -0.5, 1e20, -1e20, 1e-20, -1e-20
      , 1e22, -1e22, 1e23, -1e23, 1e-22, -1e-22, 1e-23, -1e-23
      , 1e-100, 1e100, 1e-308, 1e308, 5e-324, 3.141592653589793
      ])
  , (15, do
      m <- Gen.int64 (Range.linearFrom 0 (-99999999999999) 99999999999999)
      e <- Gen.int (Range.linear (-25) 25)
      pure (fromIntegral m * (10.0 ^^ e)))
  ]

-- | Arbitrary-precision RFC 8259 JSON numbers: mixes IEEE-754 Doubles with
-- exact integers beyond 2^53 / 2^64, arbitrary-precision decimals, and
-- exponents far beyond Double range (e.g. 1e500, 1e-500).
genMinefieldScientific :: Gen Sci.Scientific
genMinefieldScientific = Gen.frequency
  [ (45, Sci.fromFloatDigits <$> genMinefieldDouble)
  , (20, (\c -> Sci.scientific c 0)
          <$> Gen.integral (Range.exponentialFrom (0 :: Integer) (-(10 ^ (35 :: Int))) (10 ^ (35 :: Int))))
  , (20, Sci.scientific
          <$> Gen.integral (Range.exponentialFrom (0 :: Integer) (-(10 ^ (25 :: Int))) (10 ^ (25 :: Int)))
          <*> Gen.int (Range.linearFrom 0 (-500) 500))
  , (15, Gen.element
      [ 0
      , Sci.scientific 1 400
      , Sci.scientific (-1) 400
      , Sci.scientific 1 (-400)
      , Sci.scientific 9007199254740993 0         -- 2^53 + 1
      , Sci.scientific 9223372036854775807 0      -- Int64 maxBound
      , Sci.scientific (-9223372036854775808) 0   -- Int64 minBound
      , Sci.scientific 18446744073709551615 0     -- Word64 maxBound
      , Sci.scientific 123456789012345678901234567890 (-30)
      ])
  ]

-- | Recursive generator for arbitrary JSON ASTs (may contain duplicate object keys).
genJsonValue :: Gen JsonValue
genJsonValue = Gen.recursive Gen.choice
  [ pure JValNull
  , JValBool <$> Gen.bool
  , JValNumber <$> genMinefieldScientific
  , JValString <$> genMinefieldText
  ]
  [ JValArray <$> Gen.list (Range.linear 0 6) genJsonValue
  , JValObject <$> Gen.list (Range.linear 0 6) ((,) <$> genMinefieldText <*> genJsonValue)
  ]

-- | Recursive generator for JSON ASTs whose objects have unique keys
-- (for unambiguous comparison against map-backed parsers like aeson).
genUniqueKeyJsonValue :: Gen JsonValue
genUniqueKeyJsonValue = Gen.recursive Gen.choice
  [ pure JValNull
  , JValBool <$> Gen.bool
  , JValNumber <$> genMinefieldScientific
  , JValString <$> genMinefieldText
  ]
  [ JValArray <$> Gen.list (Range.linear 0 6) genUniqueKeyJsonValue
  , JValObject . nubBy (\(a, _) (b, _) -> a == b)
      <$> Gen.list (Range.linear 0 6) ((,) <$> genMinefieldText <*> genUniqueKeyJsonValue)
  ]

-- | Valid RFC 8259 whitespace (spaces, tabs, LF, CR).
genWs :: Gen BSB.Builder
genWs = do
  ws <- Gen.list (Range.linear 0 6) (Gen.element [0x20, 0x09, 0x0A, 0x0D :: Word8])
  pure (BSB.byteString (BS.pack ws))

-- | Format a 'Sci.Scientific' using randomized valid RFC 8259 number spellings
-- (including non-canonical @-0@, @0.000@, @1e+00@, @1E-005@, trailing fraction
-- zeros, and shifted decimal points) that denote the exact same value.
genEncodedScientific :: Sci.Scientific -> Gen BSB.Builder
genEncodedScientific s
  | s == 0 = Gen.element
      [ BSB.byteString "0"
      , BSB.byteString "-0"
      , BSB.byteString "0.0"
      , BSB.byteString "-0.0"
      , BSB.byteString "0.000"
      , BSB.byteString "0e0"
      , BSB.byteString "0E+00"
      , BSB.byteString "-0.00e-05"
      , BSB.byteString "0e999"
      ]
  | otherwise = Gen.frequency
      [ (45, pure (BSB.byteString (encode s)))
      , (55, do
          let c = Sci.coefficient s
              e = Sci.base10Exponent s
              neg = c < 0
              digits = show (abs c)
              n = length digits
          splitPos <- Gen.int (Range.linear 1 n)
          trailZeros <- Gen.int (Range.linear 0 4)
          expChar <- Gen.element ['e', 'E']
          usePlus <- Gen.bool
          expLeadZeros <- Gen.int (Range.linear 0 3)
          let intPart = take splitPos digits
              fracRaw = drop splitPos digits ++ replicate trailZeros '0'
              fracPart = if null fracRaw then "" else '.' : fracRaw
              adjExp = toInteger e + toInteger (n - splitPos)
              expStr
                | adjExp == 0 && trailZeros == 0 = ""
                | adjExp < 0 = [expChar, '-'] ++ replicate expLeadZeros '0' ++ show (negate adjExp)
                | usePlus    = [expChar, '+'] ++ replicate expLeadZeros '0' ++ show adjExp
                | otherwise  = expChar : replicate expLeadZeros '0' ++ show adjExp
              signStr = if neg then "-" else ""
          pure (BSB.byteString (BS8.pack (signStr ++ intPart ++ fracPart ++ expStr))))
      ]

-- | Encode a 'JsonValue' with randomized minefield-style formatting:
-- random RFC 8259 whitespace, random mixed-case @\\uXXXX@ escapes,
-- non-canonical number spellings, and UTF-16 surrogate pairs.
genMinefieldEncoded :: JsonValue -> Gen BS.ByteString
genMinefieldEncoded v = do
  pre  <- genWs
  body <- go v
  post <- genWs
  pure (LBS.toStrict (BSB.toLazyByteString (pre <> body <> post)))
  where
    go JValNull         = pure (BSB.byteString "null")
    go (JValBool True)  = pure (BSB.byteString "true")
    go (JValBool False) = pure (BSB.byteString "false")
    go (JValNumber s)   = genEncodedScientific s
    go (JValString t)   = genEncodedString t
    go (JValArray xs)   = do
      w0 <- genWs
      parts <- mapM go xs
      elems <- joinWithSep (BSB.char7 ',') parts
      w1 <- genWs
      pure (BSB.char7 '[' <> w0 <> elems <> w1 <> BSB.char7 ']')
    go (JValObject kvs) = do
      w0 <- genWs
      pairs <- mapM (\(k, val) -> do
        ek  <- genEncodedString k
        wc1 <- genWs
        wc2 <- genWs
        ev  <- go val
        pure (ek <> wc1 <> BSB.char7 ':' <> wc2 <> ev)) kvs
      elems <- joinWithSep (BSB.char7 ',') pairs
      w1 <- genWs
      pure (BSB.char7 '{' <> w0 <> elems <> w1 <> BSB.char7 '}')

    joinWithSep _   []     = pure mempty
    joinWithSep _   [x]    = pure x
    joinWithSep sep (x:xs) = do
      rest <- mapM (\y -> (\w1 w2 -> w1 <> sep <> w2 <> y) <$> genWs <*> genWs) xs
      pure (x <> mconcat rest)

-- | Encode a string, randomly escaping arbitrary characters as mixed-case
-- @\\uXXXX@ (including @\\u0022@ / @\\u005C@ for quotes and backslashes) or
-- UTF-16 surrogate pairs.
genEncodedString :: T.Text -> Gen BSB.Builder
genEncodedString t = do
  chunks <- mapM encodeChar (T.unpack t)
  pure (BSB.char7 '"' <> mconcat chunks <> BSB.char7 '"')
  where
    encodeChar '"'  = Gen.frequency [(3, pure (BSB.byteString "\\\"")), (1, genU16 0x0022)]
    encodeChar '\\' = Gen.frequency [(3, pure (BSB.byteString "\\\\")), (1, genU16 0x005C)]
    encodeChar '/'  = Gen.element [BSB.char7 '/', BSB.byteString "\\/"]
    encodeChar '\b' = Gen.choice [pure (BSB.byteString "\\b"), genU16 0x0008]
    encodeChar '\f' = Gen.choice [pure (BSB.byteString "\\f"), genU16 0x000C]
    encodeChar '\n' = Gen.choice [pure (BSB.byteString "\\n"), genU16 0x000A]
    encodeChar '\r' = Gen.choice [pure (BSB.byteString "\\r"), genU16 0x000D]
    encodeChar '\t' = Gen.choice [pure (BSB.byteString "\\t"), genU16 0x0009]
    encodeChar c
      | ord c < 0x20 = genU16 (ord c)
      | ord c <= 0xFFFF =
          Gen.frequency
            [ (7, pure (BSB.byteString (TE.encodeUtf8 (T.singleton c))))
            , (3, genU16 (ord c))
            ]
      | otherwise =
          let cp = ord c - 0x10000
              hi = 0xD800 + (cp `shiftR` 10)
              lo = 0xDC00 + (cp .&. 0x3FF)
          in Gen.frequency
               [ (5, pure (BSB.byteString (TE.encodeUtf8 (T.singleton c))))
               , (5, (<>) <$> genU16 hi <*> genU16 lo)
               ]

-- | Deterministically encode EVERY single character of a 'T.Text' as @\\uXXXX@
-- (alternating upper/lower hex) or a UTF-16 surrogate pair @\\uD800\\uDC00@,
-- forcing 100% of bytes through the unescaping path.
encodeAllUnicodeEscapes :: T.Text -> BS.ByteString
encodeAllUnicodeEscapes t =
  LBS.toStrict . BSB.toLazyByteString $
    BSB.char7 '"' <> mconcat (zipWith encodeCp [0 :: Int ..] (T.unpack t)) <> BSB.char7 '"'
  where
    encodeCp idx c
      | ord c <= 0xFFFF = emitU16 (even idx) (ord c)
      | otherwise =
          let cp = ord c - 0x10000
              hi = 0xD800 + (cp `shiftR` 10)
              lo = 0xDC00 + (cp .&. 0x3FF)
          in emitU16 (even idx) hi <> emitU16 (odd idx) lo

genU16 :: Int -> Gen BSB.Builder
genU16 n = do
  u0 <- Gen.bool
  u1 <- Gen.bool
  u2 <- Gen.bool
  u3 <- Gen.bool
  pure $
    BSB.byteString "\\u"
      <> hexNibbleCase u0 ((n `shiftR` 12) .&. 0xF)
      <> hexNibbleCase u1 ((n `shiftR` 8)  .&. 0xF)
      <> hexNibbleCase u2 ((n `shiftR` 4)  .&. 0xF)
      <> hexNibbleCase u3 (n               .&. 0xF)

emitU16 :: Bool -> Int -> BSB.Builder
emitU16 upper n =
  BSB.byteString "\\u"
    <> hexNibbleCase upper ((n `shiftR` 12) .&. 0xF)
    <> hexNibbleCase upper ((n `shiftR` 8)  .&. 0xF)
    <> hexNibbleCase upper ((n `shiftR` 4)  .&. 0xF)
    <> hexNibbleCase upper (n               .&. 0xF)

hexNibbleCase :: Bool -> Int -> BSB.Builder
hexNibbleCase upper d
  | d < 10    = BSB.word8 (fromIntegral (0x30 + d))
  | upper     = BSB.word8 (fromIntegral (0x41 + d - 10)) -- 'A'..'F'
  | otherwise = BSB.word8 (fromIntegral (0x61 + d - 10)) -- 'a'..'f'

-- | Grammar-directed RFC 8259 near-miss INVALID JSON generator.
-- Every output is guaranteed invalid by construction and wrapped in a random
-- valid container/alignment context so bugs deep inside string unescaping,
-- number parsing, and container delimiters are exercised across all 64-byte
-- SIMD lanes.
genInvalidJson :: Gen (String, BS.ByteString)
genInvalidJson = do
  leadSpaces <- Gen.frequency
    [ (40, pure 0)
    , (30, Gen.element [13, 14, 15, 16, 61, 62, 63, 64, 65])
    , (30, Gen.int (Range.linear 1 70))
    ]
  let pad = BS.replicate leadSpaces 0x20
  (tag, badFrag, canWrap) <- Gen.choice
    [ -- Category A: Broken UTF-16 surrogates & invalid string escapes
      do s <- Gen.element
                [ "\"\\uD800\""
                , "\"\\ud800\""
                , "\"\\uDBFF\""
                , "\"\\uDC00\""
                , "\"\\udfff\""
                , "\"\\uD800a\""
                , "\"\\uD800\\u0041\""
                , "\"\\uD800\\\"\""
                , "\"\\uD800\\\\uDC00\""       -- escaped backslash before uDC00
                , "\"\\uD800\\uD800\\uDC00\""  -- high-high-low
                , "\"\\uDC00\\uD800\""         -- reversed surrogate pair
                , "\"\\uD800\\uDC0\""          -- truncated low surrogate
                , "\"\\uD800\\uDC0G\""         -- invalid hex in low surrogate
                , "\"\\uD800\\n\""
                , "\"\\a\""
                , "\"\\v\""
                , "\"\\0\""
                , "\"\\'\""
                , "\"\\x41\""
                , "\"\\U00000041\""
                , "\"\\ \""
                , "\"\\1\""
                , "\"\\u\""
                , "\"\\u1\""
                , "\"\\u12\""
                , "\"\\u123\""
                , "\"\\u000G\""
                , "\"\\u00-1\""
                , "\"\\u+001\""
                , "\"\\u00 1\""
                , "\"hello\x00world\""
                , "\"hello\x0Aworld\""
                , "\"hello\x0Dworld\""
                , "\"hello\x09world\""
                , "\"hello\x1Fworld\""
                ]
         pure ("bad-string-escape", s, True)
    , -- Category B: RFC 8259 §6 number near-misses
      do s <- Gen.element
                [ "-", "-.5", ".5", ".0", "+0", "+1", "+0.5"
                , "00", "01", "-00", "-01", "01.5", "01e2", "-01e2"
                , "0.", "1.", "-1.", "1.e5", "1.E-2"
                , "1e", "1E", "1e+", "1e-", "0e+", "0E-"
                , "--1", "1..2", "1.2.3", "1e2e3", "1e2.5"
                , "0x10", "0b10", "1_000", "NaN", "Infinity", "-Infinity"
                , "1true", "0\"a\"", "123false", "0null"
                ]
         pure ("bad-number", s, True)
    , -- Category C: Container & delimiter near-misses
      do s <- Gen.element
                [ "[,1]", "[1,,2]", "[1,]", "[,]", "[1 2]", "[1:2]"
                , "{\"a\":1,}", "{,\"a\":1}", "{\"a\":1,,\"b\":2}", "{\"a\":1 \"b\":2}"
                , "{\"a\" 1}", "{\"a\"::1}", "{\"a\":}", "{:1}", "{\"a\"}"
                , "{1:2}", "{true:1}", "{null:1}", "{[]:1}", "{{}:1}"
                , "[}", "{]", "[[1,2}]", "{\"a\":[1,2}}"
                , "[1,2", "{\"a\":1", "[[["
                ]
         pure ("bad-container", s, True)
    , -- Category D: Top-level, literal & non-RFC whitespace near-misses
      do s <- Gen.element
                [ ""
                , "   \t\r\n  "
                , "tru", "truee", "True", "TRUE", "fals", "falsehood", "nul", "nullify", "undefined"
                , "true false", "1 2", "{} {}", "[] []", "\"a\"\"b\"", "null 0"
                , "[]]", "{}}", "1]", "1}"
                , "\x0B{}", "\x0C{}", "\xC2\xA0{}", "\xEF\xBB\xBF{}"
                , "\xE2\x80\xA8{}", "\xE2\x80\xA9{}"
                , "[\x0B 1]", "[\x0C 1]", "[\xC2\xA0 1]", "[\xE2\x80\xA8 1]"
                ]
         pure ("bad-toplevel-or-ws", s, False)
    ]
  wrapped <-
    if not canWrap
      then pure (pad <> badFrag)
      else Gen.choice
        [ pure (pad <> badFrag)
        , pure (pad <> "[1," <> badFrag <> ",2]")
        , pure (pad <> "{\"ok\":true,\"bad\":" <> badFrag <> "}")
        , pure (pad <> "{\"nested\":{\"arr\":[" <> badFrag <> "]}}")
        ]
  pure (tag, wrapped)

-- | Mirror positive generator: RFC 8259 valid-but-tricky JSON boundary cases
-- that look suspicious (e.g. escaped backslash before @uD800@, BOM/NBSP inside
-- strings, leading zeros in exponents, delimiter-like keys, duplicate keys,
-- top-level scalars) and MUST be accepted identically to @aeson@.
genTrickyValidJson :: Gen (String, BS.ByteString)
genTrickyValidJson = do
  leadN <- Gen.frequency
    [ (40, pure 0)
    , (30, Gen.element [13, 14, 15, 16, 61, 62, 63, 64, 65])
    , (30, Gen.int (Range.linear 1 70))
    ]
  leadWs <- BS.pack <$> Gen.list (Range.singleton leadN) (Gen.element [0x20, 0x09, 0x0A, 0x0D :: Word8])
  trailWs <- BS.pack <$> Gen.list (Range.linear 0 8) (Gen.element [0x20, 0x09, 0x0A, 0x0D :: Word8])
  (tag, goodFrag) <- Gen.choice
    [ -- Escaped backslash before surrogate text (MUST NOT trigger lone-surrogate error!)
      do s <- Gen.element
                [ "\"\\\\uD800\""
                , "\"\\\\uDC00\""
                , "\"\\\\\\\\uD800\""
                , "\"\\u005CuD800\""
                , "\"\\u005cuDC00\""
                , "\"\\u005C\\u0022\""
                , "\"\\uD7FF\""
                , "\"\\uE000\""
                , "\"\\uD800\\uDC00\""
                , "\"\\uDBFF\\uDFFF\""
                , "\"\\uD83D\\uDE00\\uD83d\\uDe00\""
                , "\"\\/\\u0000\\u0022\\u005C\\b\\f\\n\\r\\t\""
                ]
         pure ("tricky-valid-escape", s)
    , -- Non-RFC whitespace bytes INSIDE strings (illegal outside, 100% legal inside!)
      do s <- Gen.element
                [ "\"\xEF\xBB\xBF\""          -- UTF-8 BOM inside string
                , "\"\xC2\xA0\""              -- NBSP inside string
                , "\"\xE2\x80\xA8\""          -- U+2028 line separator inside string
                , "\"\xE2\x80\xA9\""          -- U+2029 paragraph separator inside string
                , "\"\\u2028\\u2029\\uFEFF\"" -- escaped variants
                , "\"\xEF\xBB\xBFhello\xC2\xA0world\""
                ]
         pure ("tricky-valid-utf8-in-string", s)
    , -- Valid tricky RFC 8259 numbers (leading zeros in exponent, -0, trailing frac zeros)
      do s <- Gen.element
                [ "0", "-0", "0.0", "-0.0", "0.0000", "0e0", "0e+00000", "-0E-00005"
                , "1e000001", "1E+00000", "1e-00001", "-1.000E+00", "123.456000e-002"
                ]
         pure ("tricky-valid-number", s)
    , -- Packed zero-whitespace containers, delimiter-looking keys, duplicate keys, top-level scalars
      do s <- Gen.element
                [ "{\"\":1,\"[}\":2,\"true\":3,\"null\":4,\"01\":5,\"a:b,c\":6}"
                , "{\"a\":[true,false,null,0,-1,\"\",{},[]]}"
                , "{\"a\":1,\"a\":2,\"b\":{\"x\":1},\"b\":{\"x\":2}}"
                , "[ \t\r\n ]"
                , "{ \t\r\n }"
                , "[[],[{}],{\"\":[]}]"
                , "true", "false", "null", "\"\""
                ]
         pure ("tricky-valid-container-or-scalar", s)
    ]
  wrapped <- Gen.choice
    [ pure (leadWs <> goodFrag <> trailWs)
    , pure (leadWs <> "[" <> goodFrag <> "," <> goodFrag <> "]" <> trailWs)
    , pure (leadWs <> "{\"\\u005CuD800\":" <> goodFrag <> ",\"\":" <> goodFrag <> "}" <> trailWs)
    ]
  pure (tag, wrapped)

-- | Adversarial fuzzer generating malformed, mutated, and random JSON byte strings.
genAdversarialBytes :: Gen BS.ByteString
genAdversarialBytes = Gen.frequency
  [ (30, do
      v <- genJsonValue
      bs <- genMinefieldEncoded v
      mutateBytes bs)
  , (25, Gen.bytes (Range.linear 0 200))
  , (25, BS.pack <$> Gen.list (Range.linear 0 160) (Gen.element minefieldSoup))
  , (20, Gen.element knownMinefieldTraps)
  ]
  where
    minefieldSoup :: [Word8]
    minefieldSoup =
      [ 0x00, 0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x1F, 0x20, 0x22, 0x23, 0x2B, 0x2C
      , 0x2D, 0x2E, 0x2F, 0x30, 0x31, 0x39, 0x3A, 0x45, 0x5B, 0x5C, 0x5D, 0x65
      , 0x66, 0x6E, 0x74, 0x75, 0x7B, 0x7D, 0x7F, 0x80, 0xBF, 0xC0, 0xC2, 0xE0
      , 0xED, 0xEF, 0xF0, 0xF4, 0xF5, 0xFF
      ]

    knownMinefieldTraps :: [BS.ByteString]
    knownMinefieldTraps =
      [ ""
      , "   "
      , "\xEF\xBB\xBF{}"
      , "[1,]"
      , "{\"a\":1,}"
      , "[01]"
      , "[+1]"
      , "[.5]"
      , "[1.]"
      , "[1e]"
      , "[NaN]"
      , "[Infinity]"
      , "[\"\\uD800\"]"
      , "[\"\\uDC00\"]"
      , "[\"\\uD800\\u0041\"]"
      , "[\"\\x41\"]"
      , "[\"\x00\"]"
      , "[\"\n\"]"
      , "[\"\xC0\xAF\"]"
      , "[\"\xED\xA0\x80\"]"
      , "[\"\xF4\x90\x80\x80\"]"
      , "[\"abc"
      , "[[["
      , "true false"
      , "{\"a\":1}{\"b\":2}"
      , "[\x0B 1]"
      , "[\x0C 1]"
      , "[\xC2\xA0 1]"
      ]

mutateBytes :: BS.ByteString -> Gen BS.ByteString
mutateBytes bs
  | BS.null bs = pure bs
  | otherwise = do
      let n = BS.length bs
      pos <- Gen.int (Range.linear 0 (n - 1))
      Gen.choice
        [ pure (BS.take pos bs)
        , pure (BS.take pos bs <> BS.drop (pos + 1) bs)
        , do b <- Gen.element [0x00, 0x0A, 0x22, 0x2C, 0x3A, 0x5B, 0x5C, 0x5D, 0x7B, 0x7D, 0x80, 0xC0, 0xED, 0xFF]
             pure (BS.take pos bs <> BS.singleton b <> BS.drop (pos + 1) bs)
        , do ins <- Gen.element
               [ BS.singleton 0x5C, BS.singleton 0x22, BS.singleton 0x2C
               , BS.singleton 0x00, BS.pack [0xED, 0xA0, 0x80], BS.pack [0xC0, 0xAF]
               , "\\uD800", "true", "01"
               ]
             pure (BS.take pos bs <> ins <> BS.drop pos bs)
        , do junk <- Gen.element [",", "]", "}", " 0", " null", "\""]
             pure (bs <> junk)
        ]
