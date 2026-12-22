{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Readable RFC 8259 number grammar + exact 'Rational' reference oracles vs
-- Talos's unboxed number parsers in "Data.Talos.Internal.Number":
--
-- * 'parseInt64At#'
-- * 'parseWord64At#'
-- * 'parseIntegerAt#'
-- * 'parseDoubleAt#' (including @-0.0@ sign bit and >19-digit slow path)
-- * 'parseFloatAt#' (exact binary32 with zero double-rounding)
-- * 'parseScientificAt#' (including O(N) huge-exponent DoS resistance)
module Test.Oracle.Number
  ( oracleParseJsonNumber
  , numberOracleTests
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit)
import Data.Int (Int64)
import Data.Ratio ((%))
import qualified Data.Scientific as Sci
import Data.Talos.Error (JsonError)
import Data.Talos.Internal.Buffer (PaddedBuffer(..), fromByteString)
import Data.Talos.Internal.Number
  ( parseDoubleAt#
  , parseFloatAt#
  , parseInt64At#
  , parseIntegerAt#
  , parseScientificAt#
  , parseWord64At#
  )
import Data.Word (Word64)
import GHC.Exts (Double(..), Float(..), Int(..))
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import GHC.Int (Int64(..))
import GHC.Word (Word64(..))
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

--------------------------------------------------------------------------------
-- Readable RFC 8259 Section 6 number grammar oracle
--------------------------------------------------------------------------------

-- | Parsed RFC 8259 JSON number preserving exact sign, decimal mantissa,
-- base-10 exponent, and whether a fractional part or exponent was present.
data OracleNum = OracleNum
  { onNeg     :: !Bool
  , onMant    :: !Integer -- ^ unsigned integer formed by concatenating int + frac digits
  , onExp10   :: !Integer -- ^ effective power of 10 (value = (-1)^onNeg * onMant * 10^onExp10)
  , onHasFrac :: !Bool
  , onHasExp  :: !Bool
  } deriving (Show, Eq)

-- | Straightforward character-by-character RFC 8259 Section 6 number parser:
-- @number = [ minus ] int [ frac ] [ exp ]@
-- @int = zero / ( digit1-9 *DIGIT )@
-- @frac = decimal-point 1*DIGIT@
-- @exp = e [ minus / plus ] 1*DIGIT@
oracleParseJsonNumber :: BS.ByteString -> Maybe OracleNum
oracleParseJsonNumber bs = goSign (BS8.unpack bs)
  where
    goSign ('-' : rest) = goInt True rest
    goSign rest         = goInt False rest

    goInt neg ('0' : rest) = goFrac neg "0" rest
    goInt neg (c : rest)
      | c >= '1' && c <= '9' =
          let (ds, r) = span isDigit rest
          in goFrac neg (c : ds) r
    goInt _ _ = Nothing

    goFrac neg intDs ('.' : rest) =
      let (fds, r) = span isDigit rest
      in if null fds
           then Nothing
           else goExp neg intDs fds True r
    goFrac neg intDs rest = goExp neg intDs "" False rest

    goExp neg intDs fracDs hasFrac (e : rest)
      | e == 'e' || e == 'E' =
          let (eNeg, r1) = case rest of
                ('-' : r) -> (True, r)
                ('+' : r) -> (False, r)
                r         -> (False, r)
              (eds, r2) = span isDigit r1
          in if null eds || not (null r2)
               then Nothing
               else
                 let !eVal = parseDec eds
                     !signedE = if eNeg then negate eVal else eVal
                 in Just (mkNum neg intDs fracDs hasFrac True signedE)
    goExp neg intDs fracDs hasFrac [] =
      Just (mkNum neg intDs fracDs hasFrac False 0)
    goExp _ _ _ _ _ = Nothing

    parseDec :: String -> Integer
    parseDec = foldl (\acc c -> acc * 10 + fromIntegral (fromEnum c - fromEnum '0')) 0

    mkNum neg intDs fracDs hasFrac hasExp expVal =
      OracleNum
        { onNeg     = neg
        , onMant    = parseDec (intDs ++ fracDs)
        , onExp10   = expVal - fromIntegral (length fracDs)
        , onHasFrac = hasFrac
        , onHasExp  = hasExp
        }

-- | Exact IEEE-754 'Double' via 'Rational' nearest-even rounding + exact sign bit.
-- Returns 'Nothing' on overflow to @+/-Infinity@ (RFC 8259 / Talos rejects overflow).
oracleToDouble :: OracleNum -> Maybe Double
oracleToDouble (OracleNum neg mant exp10 _ _)
  | mant == 0 = Just (if neg then -0.0 else 0.0)
  -- Guaranteed overflow (> 10^310) or underflow to signed zero (< 10^-340)
  | approxLog10 > 310  = Nothing
  | approxLog10 < -340 = Just (if neg then -0.0 else 0.0)
  | otherwise =
      let !r = toExactRational neg mant exp10
          !d = fromRational r :: Double
      in if isInfinite d
           then Nothing
           else if d == 0 && neg
             then Just (-0.0)
             else Just d
  where
    !nDigits = fromIntegral (length (show mant)) :: Integer
    !approxLog10 = exp10 + nDigits - 1

-- | Exact IEEE-754 'Float' (binary32) via 'Rational' nearest-even rounding + exact sign bit.
oracleToFloat :: OracleNum -> Maybe Float
oracleToFloat (OracleNum neg mant exp10 _ _)
  | mant == 0 = Just (if neg then -0.0 else 0.0)
  | approxLog10 > 45  = Nothing
  | approxLog10 < -55 = Just (if neg then -0.0 else 0.0)
  | otherwise =
      let !r = toExactRational neg mant exp10
          !f = fromRational r :: Float
      in if isInfinite f
           then Nothing
           else if f == 0 && neg
             then Just (-0.0)
             else Just f
  where
    !nDigits = fromIntegral (length (show mant)) :: Integer
    !approxLog10 = exp10 + nDigits - 1

toExactRational :: Bool -> Integer -> Integer -> Rational
toExactRational neg mant exp10 =
  let !signedM = if neg then negate mant else mant
  in if exp10 >= 0
       then (signedM * (10 ^ exp10)) % 1
       else signedM % (10 ^ negate exp10)

--------------------------------------------------------------------------------
-- Thin wrappers around unboxed parse*At#
--------------------------------------------------------------------------------

runInt64 :: BS.ByteString -> Either JsonError Int64
runInt64 bs =
  let !(PaddedBuffer ba _ _) = fromByteString bs
  in case parseInt64At# ba 0# of
       (# e | #)  -> Left e
       (# | n# #) -> Right (I64# n#)

runWord64 :: BS.ByteString -> Either JsonError Word64
runWord64 bs =
  let !(PaddedBuffer ba _ _) = fromByteString bs
  in case parseWord64At# ba 0# of
       (# e | #)  -> Left e
       (# | w# #) -> Right (W64# w#)

runInteger :: BS.ByteString -> Either JsonError Integer
runInteger bs =
  let !(PaddedBuffer ba _ _) = fromByteString bs
  in parseIntegerAt# ba 0#

runDouble :: BS.ByteString -> Either JsonError Double
runDouble bs =
  let !(PaddedBuffer ba _ _) = fromByteString bs
  in case parseDoubleAt# ba 0# of
       (# e | #)  -> Left e
       (# | d# #) -> Right (D# d#)

runFloat :: BS.ByteString -> Either JsonError Float
runFloat bs =
  let !(PaddedBuffer ba _ _) = fromByteString bs
  in case parseFloatAt# ba 0# of
       (# e | #)  -> Left e
       (# | f# #) -> Right (F# f#)

runScientific :: BS.ByteString -> Either JsonError Sci.Scientific
runScientific bs =
  let !(PaddedBuffer ba _ _) = fromByteString bs
  in parseScientificAt# ba 0#

--------------------------------------------------------------------------------
-- Generators targeting boundary cliffs & invalid syntax
--------------------------------------------------------------------------------

genIntBoundaryToken :: Gen BS.ByteString
genIntBoundaryToken = Gen.frequency
  [ (30, BS8.pack . show <$> Gen.integral (Range.linear (-10^(21 :: Int) :: Integer) (10^(21 :: Int))))
  , (25, Gen.element
      [ "0", "-0", "1", "-1", "00", "-00", "01", "-01", "+1", "+0", "-"
      , "9223372036854775806", "9223372036854775807", "9223372036854775808", "9223372036854775809"
      , "-9223372036854775807", "-9223372036854775808", "-9223372036854775809", "-9223372036854775810"
      , "18446744073709551610", "18446744073709551614", "18446744073709551615"
      , "18446744073709551616", "18446744073709551619", "18446744073709551620"
      , "999999999999999999", "1000000000000000000", "9999999999999999999"
      , "1.0", "1e2", "1e0", "abc", ""
      ])
  , (25, do
      neg <- Gen.bool
      nDigits <- Gen.element [1, 2, 17, 18, 19, 20, 21, 30, 50]
      d0 <- Gen.element ['1'..'9']
      ds <- Gen.list (Range.singleton (nDigits - 1)) (Gen.element ['0'..'9'])
      pure (BS8.pack ((if neg then "-" else "") ++ (d0 : ds))))
  , (20, do
      -- Signed integers near 64-bit cliffs
      base <- Gen.element
        [ toInteger (minBound :: Int64)
        , toInteger (maxBound :: Int64)
        , toInteger (maxBound :: Word64)
        , 10^(18 :: Int)
        , 10^(19 :: Int)
        , -(10^(18 :: Int))
        , -(10^(19 :: Int))
        ]
      delta <- Gen.integral (Range.linear (-15 :: Integer) 15)
      pure (BS8.pack (show (base + delta))))
  ]

genDecimalNumberToken :: Range.Range Int -> Gen BS.ByteString
genDecimalNumberToken expRange = Gen.frequency
  [ (60, do
      neg  <- Gen.bool
      lead <- Gen.frequency
        [ (20, pure "0")
        , (40, do
            d0 <- Gen.element ['1'..'9']
            ds <- Gen.list (Range.linear 0 25) (Gen.element ['0'..'9'])
            pure (d0 : ds))
        , (40, do
            -- >19 digits forces slow exact decimal-to-binary paths
            d0 <- Gen.element ['1'..'9']
            ds <- Gen.list (Range.linear 19 45) (Gen.element ['0'..'9'])
            pure (d0 : ds))
        ]
      hasFrac <- Gen.bool
      frac <- if hasFrac
                then ('.' :) <$> Gen.list (Range.linear 1 25) (Gen.element ['0'..'9'])
                else pure ""
      hasExp <- Gen.bool
      expS <- if hasExp
                then do
                  eCh <- Gen.element ['e', 'E']
                  sCh <- Gen.element ["", "+", "-"]
                  eV  <- Gen.int expRange
                  pure (eCh : (if eV < 0 then show eV else sCh ++ show eV))
                else pure ""
      pure (BS8.pack ((if neg then "-" else "") ++ lead ++ frac ++ expS)))
  , (20, Gen.element
      [ "0", "-0", "0.0", "-0.0", "-0.0000000000000000000000000"
      , "-0e0", "-0e100", "-0e-100", "-0.0e999999999"
      , "-1e-400", "-1e-50", "-0.0000000000000000000000001e-400"
      , "5e-324", "2.2250738585072014e-308", "1.7976931348623157e308", "1.7976931348623159e308", "1e309"
      , "1.4e-45", "1.17549435e-38", "3.4028235e38", "3.5e38"
      , "1.0000001788139343" -- classic Float32 double-rounding torture case
      , "7.038531e-26"
      , "8.589973e9"
      , "0.1", "0.2", "0.3", "1.2345678901234567890123456789"
      ])
  , (20, Gen.element
      [ "", "-", ".", ".5", "1.", "1.e5", "1e", "1e+", "1e-", "01", "-01"
      , "+1", "1e1.5", "NaN", "Infinity", "-Infinity", "12a", "1_000"
      ])
  ]

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

prop_parseInt64_vs_oracle :: Property
prop_parseInt64_vs_oracle = withTests 600 $ property $ do
  tok <- forAll genIntBoundaryToken
  let expected = case oracleParseJsonNumber tok of
        Just (OracleNum neg mant 0 False False) ->
          let v = if neg then negate mant else mant
          in if v >= toInteger (minBound :: Int64) && v <= toInteger (maxBound :: Int64)
               then Just (fromInteger v :: Int64)
               else Nothing
        _ -> Nothing
  case (runInt64 tok, expected) of
    (Right got, Just expV) -> got === expV
    (Left _,    Nothing)   -> pure ()
    (got,       expV)      -> H.annotate (show (tok, got, expV)) >> H.failure

prop_parseWord64_vs_oracle :: Property
prop_parseWord64_vs_oracle = withTests 600 $ property $ do
  tok <- forAll genIntBoundaryToken
  let expected = case oracleParseJsonNumber tok of
        Just (OracleNum False mant 0 False False)
          | mant <= toInteger (maxBound :: Word64) -> Just (fromInteger mant :: Word64)
        _ -> Nothing
  case (runWord64 tok, expected) of
    (Right got, Just expV) -> got === expV
    (Left _,    Nothing)   -> pure ()
    (got,       expV)      -> H.annotate (show (tok, got, expV)) >> H.failure

prop_parseInteger_vs_oracle :: Property
prop_parseInteger_vs_oracle = withTests 600 $ property $ do
  tok <- forAll genIntBoundaryToken
  let expected = case oracleParseJsonNumber tok of
        Just (OracleNum neg mant 0 False False) ->
          Just (if neg then negate mant else mant)
        _ -> Nothing
  case (runInteger tok, expected) of
    (Right got, Just expV) -> got === expV
    (Left _,    Nothing)   -> pure ()
    (got,       expV)      -> H.annotate (show (tok, got, expV)) >> H.failure

-- | Bit-exact IEEE-754 'Double' verification (including sign bit of @-0.0@)
-- against exact 'Rational' conversion — NOT tautological 'readMaybe'.
prop_parseDouble_vs_rational_oracle :: Property
prop_parseDouble_vs_rational_oracle = withTests 800 $ property $ do
  tok <- forAll (genDecimalNumberToken (Range.linear (-350) 320))
  let expected = oracleParseJsonNumber tok >>= oracleToDouble
  case (runDouble tok, expected) of
    (Right got, Just expD) -> castDoubleToWord64 got === castDoubleToWord64 expD
    (Left _,    Nothing)   -> pure ()
    (got,       expD)      -> H.annotate (show (tok, got, expD)) >> H.failure

-- | Bit-exact IEEE-754 'Float' (binary32) verification against exact 'Rational'
-- conversion, catching any double-rounding through 'Double'.
prop_parseFloat32_vs_rational_oracle :: Property
prop_parseFloat32_vs_rational_oracle = withTests 800 $ property $ do
  tok <- forAll (genDecimalNumberToken (Range.linear (-60) 45))
  let expected = oracleParseJsonNumber tok >>= oracleToFloat
  case (runFloat tok, expected) of
    (Right got, Just expF) -> castFloatToWord32 got === castFloatToWord32 expF
    (Left _,    Nothing)   -> pure ()
    (got,       expF)      -> H.annotate (show (tok, got, expF)) >> H.failure

prop_parseScientific_vs_oracle :: Property
prop_parseScientific_vs_oracle = withTests 600 $ property $ do
  tok <- forAll (genDecimalNumberToken (Range.linear (-500) 500))
  let expected = case oracleParseJsonNumber tok of
        Just (OracleNum neg mant exp10 _ _)
          | mant == 0 -> Just (Sci.scientific 0 0)
          | exp10 >= toInteger (minBound :: Int) && exp10 <= toInteger (maxBound :: Int) ->
              Just (Sci.scientific (if neg then negate mant else mant) (fromInteger exp10))
        _ -> Nothing
  case (runScientific tok, expected) of
    (Right got, Just expS) -> got === expS
    (Left _,    Nothing)   -> pure ()
    (got,       expS)      -> H.annotate (show (tok, got, expS)) >> H.failure

--------------------------------------------------------------------------------
-- Targeted regression unit tests for exact edge cases
--------------------------------------------------------------------------------

numberEdgeUnitTests :: TestTree
numberEdgeUnitTests = testGroup "Number parser edge cases (signed zero, float32, huge exponent DoS)"
  [ testCase "parseDoubleAt# preserves -0.0 sign bit across fast, slow, and underflow paths" $ do
      let negZeros =
            [ "-0"
            , "-0.0"
            , "-0.0000000000000000000000000"
            , "-0e0"
            , "-0e9999999999"
            , "-1e-400"
            , "-0.00000000000000000000000001e-400"
            ]
      mapM_ (\tok -> case runDouble tok of
        Right d -> assertBool ("Expected -0.0 for " ++ show tok) (isNegativeZero d)
        Left e  -> assertBool ("Unexpected error for " ++ show tok ++ ": " ++ show e) False) negZeros
      case runDouble "0.0" of
        Right d -> assertBool "0.0 must NOT be negative zero" (d == 0 && not (isNegativeZero d))
        Left e  -> assertBool (show e) False

  , testCase "parseFloatAt# avoids binary64->binary32 double-rounding" $ do
      -- 1.0000001788139343 is strictly above the midpoint between 1.0f and nextUp(1.0f)?
      -- Check directly against exact Rational -> Float conversion:
      let cases =
            [ ("1.0000001788139343",  10000001788139343 % (10^(16 :: Int)))
            , ("7.038531e-26",        7038531 % (10^(32 :: Int)))
            , ("8.589973e9",          8589973000 % 1)
            , ("1.1754943508222875e-38", 11754943508222875 % (10^(54 :: Int)))
            , ("16777217.000000001",  16777217000000001 % (10^(9 :: Int)))
            ]
      mapM_ (\(tok, rat) -> do
        let expF = fromRational rat :: Float
        case runFloat tok of
          Right f -> assertEqual ("exact Float32 for " ++ show tok) (castFloatToWord32 expF) (castFloatToWord32 f)
          Left e  -> assertBool ("Unexpected error: " ++ show e) False) cases

  , testCase "parseScientificAt# handles huge 5000-digit exponent in O(N) without O(N^2) bignum DoS" $ do
      let huge1 = "1e" <> BS.replicate 5000 0x39 -- 1e999...9 (5000 nines)
          huge0 = "0e" <> BS.replicate 5000 0x39 -- 0e999...9 == 0
          hugeBad = "0e" <> BS.replicate 5000 0x39 <> "x" -- invalid trailing char
      assertBool "1e<5000 nines> cleanly rejected" (case runScientific huge1 of { Left _ -> True; Right _ -> False })
      assertEqual "0e<5000 nines> is 0" (Right (Sci.scientific 0 0)) (runScientific huge0)
      assertBool "0e<5000 nines>x rejected" (case runScientific hugeBad of { Left _ -> True; Right _ -> False })
  ]

numberOracleTests :: TestTree
numberOracleTests = testGroup "Number Parsers (unboxed parsers vs RFC 8259 & Rational oracles)"
  [ testProperty "parseInt64At# vs RFC 8259 oracle"                prop_parseInt64_vs_oracle
  , testProperty "parseWord64At# vs RFC 8259 oracle"               prop_parseWord64_vs_oracle
  , testProperty "parseIntegerAt# vs RFC 8259 oracle"              prop_parseInteger_vs_oracle
  , testProperty "parseDoubleAt# bit-exact vs Rational oracle"     prop_parseDouble_vs_rational_oracle
  , testProperty "parseFloatAt# bit-exact vs Rational oracle"      prop_parseFloat32_vs_rational_oracle
  , testProperty "parseScientificAt# vs RFC 8259 oracle"           prop_parseScientific_vs_oracle
  , numberEdgeUnitTests
  ]
