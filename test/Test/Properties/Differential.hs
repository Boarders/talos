{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Differential oracle vs aeson, exact numeric boundary & rounding tests,
-- TH vs GHC.Generics vs hand-written deriver equivalence, adversarial fuzzing,
-- and error byte-offset bounds invariants.
module Test.Properties.Differential
  ( differentialTests
  ) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Bits (shiftL, (.|.))
import Data.Either (isLeft)
import qualified Data.Fixed as Fixed
import Data.Int (Int64)
import Data.List (dropWhileEnd, sortOn)
import qualified Data.Map.Strict as M
import Data.Ratio ((%))
import qualified Data.Scientific as Sci
import Data.Talos
import Data.Talos.Decode (FieldSlot(..), finishField)
import Data.Talos.Internal.Scan (indexBuffer)
import Data.Talos.OnDemand (runDecoder)
import qualified Data.Text as T
import qualified Data.Time as Time
import qualified Data.Vector as V
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)
import Hedgehog (Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Generators
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- Three implementations of the same record: TH, GHC.Generics, and Hand-written
--------------------------------------------------------------------------------

data EqRecTH = EqRecTH
  { thId   :: !Int64
  , thName :: !T.Text
  , thFlag :: !(Maybe Bool)
  } deriving (Show, Eq)

$(deriveFromJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''EqRecTH)

data EqRecGen = EqRecGen
  { id   :: !Int64
  , name :: !T.Text
  , flag :: !(Maybe Bool)
  } deriving (Show, Eq, Generic, FromJson)

data EqRecHand = EqRecHand
  { hId   :: !Int64
  , hName :: !T.Text
  , hFlag :: !(Maybe Bool)
  } deriving (Show, Eq)

instance FromJson EqRecHand where
  decodeJson =
    withObject (FieldMissing, FieldMissing, Nothing)
      (\k acc@(sId, sName, sFlag) ->
        if      eqKey "id"   k then (\ !v -> (FieldPresent v, sName, sFlag)) <$> decodeInt64
        else if eqKey "name" k then (\ !v -> (sId, FieldPresent v, sFlag))   <$> decodeText
        else if eqKey "flag" k then (\ !v -> (sId, sName, v))                <$> decodeNullable decodeBool
        else skipValue >> pure acc)
      (\(sId, sName, sFlag) -> do
        vid   <- finishField "id" sId
        vname <- finishField "name" sName
        Right (EqRecHand vid vname sFlag))

toTripleTH :: EqRecTH -> (Int64, T.Text, Maybe Bool)
toTripleTH (EqRecTH a b c) = (a, b, c)

toTripleGen :: EqRecGen -> (Int64, T.Text, Maybe Bool)
toTripleGen (EqRecGen a b c) = (a, b, c)

toTripleHand :: EqRecHand -> (Int64, T.Text, Maybe Bool)
toTripleHand (EqRecHand a b c) = (a, b, c)

--------------------------------------------------------------------------------
-- Semantic equivalence between JsonValue and Aeson.Value
--------------------------------------------------------------------------------

-- | Compare a 'JsonValue' (with unique object keys) against an 'Aeson.Value'.
-- Numbers are compared as IEEE-754 'Double' (with bit-for-bit equality for
-- non-zero values; @+0.0@ and @-0.0@ are treated equal because 'Sci.Scientific'
-- does not track negative zero).
equivAeson :: JsonValue -> Aeson.Value -> Bool
equivAeson JValNull         Aeson.Null       = True
equivAeson (JValBool a)     (Aeson.Bool b)   = a == b
equivAeson (JValString a)   (Aeson.String b) = a == b
equivAeson (JValNumber s1)  (Aeson.Number s2) = s1 == s2
equivAeson (JValArray xs)   (Aeson.Array v)  =
  length xs == V.length v && and (zipWith equivAeson xs (V.toList v))
equivAeson (JValObject kvs) (Aeson.Object m) =
  let s1 = sortOn fst kvs
      s2 = sortOn fst [(AesonKey.toText k, v) | (k, v) <- KM.toList m]
  in length s1 == length s2
     && and (zipWith (\(k1, v1) (k2, v2) -> k1 == k2 && equivAeson v1 v2) s1 s2)
equivAeson _ _ = False

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

-- | Bidirectional differential oracle against aeson on minefield-formatted
-- valid JSON documents (with unique object keys).
-- Verifies both accept AND produce semantically identical values (including
-- bit-for-bit IEEE-754 Double agreement on non-zero numbers).
prop_differential_vs_aeson :: Property
prop_differential_vs_aeson = withTests 250 $ property $ do
  val     <- forAll genUniqueKeyJsonValue
  encoded <- forAll (genMinefieldEncoded val)
  case (decode @JsonValue encoded, Aeson.eitherDecodeStrict' @Aeson.Value encoded) of
    (Right jv, Right av) -> do
      H.annotateShow jv
      H.annotateShow av
      H.assert (equivAeson jv av)
    (rSimd, rAeson) -> do
      H.footnote $ "talos: " ++ show rSimd
      H.footnote $ "aeson:     " ++ show rAeson
      H.failure

-- | Normalize duplicate keys in 'JsonValue' with @aeson@ 2.2's first-write-wins
-- @Aeson.Value@ semantics ('M.fromListWith (\_ old -> old)') so arbitrary
-- duplicate-key JSON documents (which @talos@ preserves losslessly as an
-- association list in 'JValObject') can be compared directly against 'Aeson.Value'.
dedupAesonOrder :: JsonValue -> JsonValue
dedupAesonOrder (JValArray xs)   = JValArray (map dedupAesonOrder xs)
dedupAesonOrder (JValObject kvs) =
  let m = M.fromListWith (\_ old -> old) [(k, dedupAesonOrder v) | (k, v) <- kvs]
  in JValObject (M.toList m)
dedupAesonOrder v = v

-- | Detect whether raw JSON bytes contain an unpaired UTF-16 surrogate escape
-- (@\\uD800@..@\\uDFFF@), which @aeson@ accepts (mapping to U+FFFD) while
-- @talos@ strictly rejects per RFC 8259 §8.1 / simdjson.
hasLoneSurrogateEscape :: BS.ByteString -> Bool
hasLoneSurrogateEscape bs = go False 0
  where
    n = BS.length bs
    hexVal b
      | b >= 0x30 && b <= 0x39 = Just (fromIntegral (b - 0x30) :: Int)
      | b >= 0x41 && b <= 0x46 = Just (fromIntegral (b - 0x41 + 10))
      | b >= 0x61 && b <= 0x66 = Just (fromIntegral (b - 0x61 + 10))
      | otherwise              = Nothing
    parseU4 idx
      | idx + 4 > n = Nothing
      | otherwise = do
          h0 <- hexVal (BS.index bs idx)
          h1 <- hexVal (BS.index bs (idx + 1))
          h2 <- hexVal (BS.index bs (idx + 2))
          h3 <- hexVal (BS.index bs (idx + 3))
          pure ((h0 `shiftL` 12) .|. (h1 `shiftL` 8) .|. (h2 `shiftL` 4) .|. h3)
    go inStr i
      | i >= n = False
      | not inStr =
          go (BS.index bs i == 0x22) (i + 1)
      | BS.index bs i == 0x22 =
          go False (i + 1)
      | BS.index bs i == 0x5C && i + 1 < n =
          if BS.index bs (i + 1) == 0x75 -- 'u'
            then case parseU4 (i + 2) of
              Just u
                | u >= 0xD800 && u <= 0xDBFF ->
                    if i + 12 <= n && BS.index bs (i + 6) == 0x5C && BS.index bs (i + 7) == 0x75
                      then case parseU4 (i + 8) of
                        Just lo | lo >= 0xDC00 && lo <= 0xDFFF -> go True (i + 12)
                        _ -> True
                      else True
                | u >= 0xDC00 && u <= 0xDFFF -> True
              _ -> go True (i + 2)
            else go True (i + 2)
      | otherwise = go True (i + 1)

isIntentionalStrictnessRejection :: BS.ByteString -> JsonError -> Bool
isIntentionalStrictnessRejection bs err = case snd (unwrapErrorPath err) of
  MaxDepthExceeded _ -> True
  InvalidString _    -> hasLoneSurrogateEscape bs
  _                  -> False

-- | Adversarial minefield fuzzer: totality (never throws) + BIDIRECTIONAL
-- soundness against aeson (catches both false accepts AND false rejects,
-- explicitly allowing only documented MaxDepthExceeded & lone-surrogate strictness).
prop_minefield_fuzzer_soundness :: Property
prop_minefield_fuzzer_soundness = withTests 500 $ property $ do
  bs <- forAll genAdversarialBytes
  res <- H.evalIO $ try @SomeException (evaluate (decode @JsonValue bs))
  case res of
    Left exc -> do
      H.footnote $ "Parser threw exception: " ++ show exc
      H.failure
    Right (Left talosErr) ->
      case Aeson.eitherDecodeStrict' @Aeson.Value bs of
        Left _ -> H.success
        Right av
          | isIntentionalStrictnessRejection bs talosErr -> H.success
          | otherwise -> do
              H.footnote $ "Possible FALSE REJECT: aeson accepted but talos rejected with: " ++ show talosErr
              H.footnote $ "aeson decoded: " ++ show av
              H.failure
    Right (Right val) ->
      case Aeson.eitherDecodeStrict' @Aeson.Value bs of
        Right av -> do
          H.assert (equivAeson (dedupAesonOrder val) av)
          decode @JsonValue (encodeValue val) === Right val
        Left aesonErr -> do
          H.footnote $ "talos accepted input that aeson rejected: " ++ aesonErr
          H.footnote $ "decoded val: " ++ show val
          H.failure

-- | Grammar-directed RFC 8259 near-miss INVALID JSON property:
-- Every generated input is invalid by construction and MUST be rejected by
-- both SIMD and SWAR backends with in-bounds error offsets and zero crashes.
prop_grammar_invalid_rejected :: Property
prop_grammar_invalid_rejected = withTests 500 $ property $ do
  (tag, bs) <- forAll genInvalidJson
  H.annotate ("category: " ++ tag)
  let pb = fromByteString bs
      runB b = case indexBuffer b pb of
        Left e   -> Left (ScanFailure e)
        Right ix -> runDecoder pb ix decodeValue
  res <- H.evalIO $ try @SomeException $ do
    rSimd <- evaluate (runB SimdBackend)
    rSwar <- evaluate (runB SwarBackend)
    pure (rSimd, rSwar)
  case res of
    Left exc -> H.footnote ("Threw exception: " ++ show exc) >> H.failure
    Right (rSimd, rSwar) -> do
      H.assert (isLeft rSimd)
      H.assert (isLeft rSwar)
      case rSimd of
        Left err -> case errorOffsetOf err of
          Nothing  -> H.success
          Just pos -> H.assert (pos >= 0 && pos <= BS.length bs)
        Right v -> H.footnote ("Unexpectedly accepted: " ++ show v) >> H.failure

-- | Mirror positive RFC 8259 boundary property:
-- Valid-but-tricky JSON (escaped backslash before @uD800@, BOM/NBSP inside
-- strings, leading zeros in exponents, delimiter-like keys, top-level scalars)
-- MUST be accepted identically by SIMD, SWAR, and aeson.
prop_tricky_valid_accepted_and_matches_aeson :: Property
prop_tricky_valid_accepted_and_matches_aeson = withTests 500 $ property $ do
  (tag, bs) <- forAll genTrickyValidJson
  H.annotate ("category: " ++ tag)
  let pb = fromByteString bs
      runB b = case indexBuffer b pb of
        Left e   -> Left (ScanFailure e)
        Right ix -> runDecoder pb ix decodeValue
      rSimd = runB SimdBackend
      rSwar = runB SwarBackend
  rSimd === rSwar
  case (rSimd, Aeson.eitherDecodeStrict' @Aeson.Value bs) of
    (Right jv, Right av) -> do
      H.annotateShow jv
      H.annotateShow av
      H.assert (equivAeson (dedupAesonOrder jv) av)
    (rT, rA) -> do
      H.footnote $ "talos: " ++ show rT
      H.footnote $ "aeson: " ++ show rA
      H.failure

-- | Equivalence of TH `deriveFromJson`, `GHC.Generics` `FromJson`, and
-- hand-written `OnDemand` `FromJson` on valid, duplicate-key, AND malformed inputs.
prop_deriver_equivalence :: Property
prop_deriver_equivalence = withTests 300 $ property $ do
  bs <- forAll $ Gen.frequency
    [ (45, genRecordJson)
    , (35, genRecordJson >>= mutateBytes)
    , (20, genAdversarialBytes)
    ]
  let rTH   = fmap toTripleTH   (decode @EqRecTH   bs)
      rGen  = fmap toTripleGen  (decode @EqRecGen  bs)
      rHand = fmap toTripleHand (decode @EqRecHand bs)
  -- Must agree on accept/reject AND exact decoded value (including duplicate-key semantics)
  toMaybe rTH === toMaybe rGen
  toMaybe rTH === toMaybe rHand
  where
    toMaybe (Right x) = Just x
    toMaybe (Left _)  = Nothing

    genRecordJson = do
      -- Randomly include 0..2 occurrences of each field (testing missing & duplicate keys!)
      -- plus wrong-typed values and unknown fields!
      let genField = Gen.choice
            [ (\n -> ("id",   BS8.pack (show n))) <$> Gen.int64 (Range.linearFrom 0 (-1000) 1000)
            , (\t -> ("name", encodeValue (JValString t))) <$> genMinefieldText
            , (\b -> ("flag", maybe "null" (\x -> if x then "true" else "false") b)) <$> Gen.maybe Gen.bool
            , (\v -> ("extra", encodeValue v)) <$> genJsonValue
            , pure ("id", "\"wrong_type\"")
            , pure ("name", "12345")
            , pure ("flag", "999")
            , pure ("id", "null")
            ]
      pairs <- Gen.list (Range.linear 0 8) genField
      let body = BS.intercalate "," [encodeValue (JValString k) <> ":" <> v | (k, v) <- pairs]
      pure ("{" <> body <> "}")

-- | Exact IEEE-754 Double rounding & Int64 boundary properties.
-- Targets the Clinger fast-path / slow-path cliffs (nSig = 14, 15, 16, 17;
-- exp10 = -23, -22, 0, 22, 23, -308, 308, -324), negative zero preservation,
-- and Int64 overflow boundaries.
prop_number_boundaries_and_rounding :: Property
prop_number_boundaries_and_rounding = withTests 400 $ property $ do
  -- Part A: Double rounding cliff (compare bit-for-bit with Haskell `read @Double`)
  neg      <- forAll Gen.bool
  nDigits  <- forAll (Gen.element [1, 2, 14, 15, 16, 17, 20])
  dFirst   <- forAll (Gen.element ['1'..'9'])
  dRest    <- forAll (Gen.list (Range.singleton (nDigits - 1)) (Gen.element ['0'..'9']))
  splitAtP <- forAll (Gen.int (Range.linear 0 nDigits))
  useExp   <- forAll Gen.bool
  expVal   <- forAll $ Gen.frequency
    [ (50, Gen.element [-324, -308, -24, -23, -22, -1, 0, 1, 22, 23, 24, 308])
    , (50, Gen.int (Range.linear (-30) 30))
    ]
  expChar  <- forAll (Gen.element ['e', 'E'])
  plusSign <- forAll Gen.bool

  let digits = dFirst : dRest
      mantStr
        | splitAtP == 0       = "0." ++ digits
        | splitAtP == nDigits = digits
        | otherwise           = take splitAtP digits ++ "." ++ drop splitAtP digits
      signStr = if neg then "-" else ""
      expStr
        | not useExp = ""
        | expVal >= 0 && plusSign = [expChar, '+'] ++ show expVal
        | otherwise               = expChar : show expVal
      numStr  = signStr ++ mantStr ++ expStr
      numBS   = BS8.pack numStr

  case (decode @Double numBS, readMaybe @Double numStr) of
    (Right got, Just expected)
      | not (isInfinite expected) && not (isNaN expected) -> do
          H.annotate numStr
          castDoubleToWord64 got === castDoubleToWord64 expected
      | otherwise -> H.failure
    (Left _, Just expected)
      | isInfinite expected -> H.success -- talos rejects binary64 overflow
      | otherwise -> do
          H.footnote $ "Unexpected rejection on valid finite double: " ++ numStr
          H.failure
    (Right got, Nothing) -> do
      H.footnote $ "Accepted something readMaybe rejected: " ++ numStr ++ " -> " ++ show got
      H.failure
    (Left _, Nothing) -> H.success

  -- Part B: Negative zero sign bit preservation
  case decode @Double "-0.0" of
    Right d -> H.assert (isNegativeZero d)
    Left e  -> H.footnote (show e) >> H.failure
  case decode @Double "-0" of
    Right d -> H.assert (isNegativeZero d)
    Left e  -> H.footnote (show e) >> H.failure

  -- Part C: Int64 exact boundary tests
  iVal <- forAll $ Gen.frequency
    [ (40, Gen.element [minBound, minBound + 1, -1, 0, 1, maxBound - 1, maxBound :: Int64])
    , (60, Gen.int64 (Range.linearFrom 0 minBound maxBound))
    ]
  decode @Int64 (BS8.pack (show iVal)) === Right iVal
  -- Out-of-range Int64 must be rejected
  bigOff <- forAll (Gen.integral (Range.linear (1 :: Integer) 1000))
  let tooBig = toInteger (maxBound :: Int64) + bigOff
      tooSmall = toInteger (minBound :: Int64) - bigOff
  H.assert (isLeft (decode @Int64 (BS8.pack (show tooBig))))
  H.assert (isLeft (decode @Int64 (BS8.pack (show tooSmall))))

-- | Compact parametric representation of pathological JSON numbers.
-- Keeping counts (rather than materialized 100 KB strings) inside the generated
-- value makes Hedgehog output readable and enables logarithmic shrinking.
data PathoNumber
  = PathoFracZeros !Bool !Int !String !Int !Integer
    -- ^ @[-]"0." ++ <k zeros> ++ <sig> ++ "e" ++ [+-] ++ <ez zeros> ++ <|exp|>@
  | PathoIntZeros !Bool !String !Int !Int !Integer
    -- ^ @[-]<sig> ++ <k zeros> ++ "e" ++ [+-] ++ <ez zeros> ++ <|exp|>@
  | PathoZeroMant !Bool !Int !Int !Integer
    -- ^ @[-]"0" [ "." <k zeros> ] "e" [+-] <ez zeros> <|exp|>@ (exact value is ±0.0)
  | PathoHalfwayTie !Bool !String !Int !Char !Int !Integer
    -- ^ Exact IEEE-754 halfway tie prefix + @<k zeros>@ + tail digit + exponent
  deriving (Show, Eq)

genPathoNumber :: H.Gen PathoNumber
genPathoNumber = Gen.frequency
  [ (30, do
      -- Exponent / leading-fractional-zero cancellation (including huge k around 100k!)
      neg      <- Gen.bool
      k        <- Gen.frequency
                    [ (50, Gen.int (Range.exponential 0 120000))
                    , (30, Gen.int (Range.linear 0 60))
                    , (20, Gen.element [20, 22, 23, 308, 324, 99998, 99999, 100000, 100001, 100020])
                    ]
      sig      <- genSigDigits
      ez       <- Gen.frequency [(70, pure 0), (30, Gen.int (Range.exponential 0 64))]
      expVal   <- genCorrelatedExp (toInteger k)
      pure (PathoFracZeros neg k sig ez expVal))
  , (25, do
      -- Trailing integer zeros cancelled by negative exponent
      neg      <- Gen.bool
      sig      <- genSigDigits
      k        <- Gen.frequency
                    [ (50, Gen.int (Range.exponential 0 120000))
                    , (30, Gen.int (Range.linear 0 60))
                    , (20, Gen.element [20, 22, 23, 308, 99999, 100000, 100001])
                    ]
      ez       <- Gen.frequency [(70, pure 0), (30, Gen.int (Range.exponential 0 64))]
      expVal   <- genCorrelatedExp (negate (toInteger k))
      pure (PathoIntZeros neg sig k ez expVal))
  , (20, do
      -- Zero mantissa with extreme positive/negative exponents
      neg      <- Gen.bool
      k        <- Gen.frequency [(40, pure 0), (60, Gen.int (Range.exponential 1 2000))]
      ez       <- Gen.frequency [(60, pure 0), (40, Gen.int (Range.exponential 0 64))]
      expVal   <- Gen.frequency
                    [ (40, Gen.integral (Range.exponentialFrom 0 (-1000000000) 1000000000))
                    , (30, Gen.element
                        [ -(10 ^ (50 :: Int)), -(10 ^ (20 :: Int)), -1000000000000, -1000000, -100000, -325
                        , 0, 309, 100000, 1000000, 1000000000000, 10 ^ (20 :: Int), 10 ^ (50 :: Int)
                        ])
                    , (30, Gen.integral (Range.linearFrom 0 (-400) 400))
                    ]
      pure (PathoZeroMant neg k ez expVal))
  , (25, do
      -- Classic IEEE-754 halfway ties & subnormal boundaries with long decimal tails
      neg      <- Gen.bool
      (baseStr, baseExp) <- Gen.element
        [ ("9007199254740993", 0)          -- 2^53 + 1 (exact ULP boundary)
        , ("90071992547409925", -1)        -- 2^53 + 0.5 (halfway tie to even)
        , ("90071992547409935", -1)        -- 2^53 + 1.5 (halfway tie to even)
        , ("18014398509481984", 0)         -- 2^54
        , ("22250738585072011", -324)      -- max subnormal / min normal midpoint
        , ("22250738585072014", -324)      -- min normal double
        , ("24703282292062327", -340)      -- 0.5 * min subnormal (5e-324 / 2)
        , ("17976931348623157", 292)       -- near maxFinite double
        , ("17976931348623158", 292)       -- just below maxFinite + 0.5 ULP
        , ("17976931348623159", 292)       -- just above overflow threshold
        , ("10000000000000005", 7)         -- 1e23 region tie
        , ("36028797018963968", -55)       -- 2^-1 exact
        ]
      k        <- Gen.frequency [(40, pure 0), (40, Gen.int (Range.linear 1 40)), (20, Gen.int (Range.exponential 41 1000))]
      tailCh   <- Gen.element ['0', '1', '4', '5', '9']
      ez       <- Gen.frequency [(80, pure 0), (20, Gen.int (Range.linear 1 30))]
      expOff   <- Gen.element [-2, -1, 0, 1, 2]
      pure (PathoHalfwayTie neg baseStr k tailCh ez (baseExp + expOff)))
  ]
  where
    genSigDigits = do
      n  <- Gen.element [1, 2, 14, 15, 16, 17, 25]
      d0 <- Gen.element ['1'..'9']
      ds <- Gen.list (Range.singleton (n - 1)) (Gen.element ['0'..'9'])
      pure (d0 : ds)

    -- Mix correlated exponents (that cancel k into [-25..25] or [-325..310])
    -- with completely independent extreme exponents.
    genCorrelatedExp target = Gen.frequency
      [ (40, (\delta -> target + toInteger delta) <$> Gen.int (Range.linearFrom 0 (-25) 25))
      , (25, (\delta -> target + toInteger delta) <$> Gen.int (Range.linearFrom 0 (-330) 315))
      , (20, Gen.integral (Range.exponentialFrom 0 (-10000000) 10000000))
      , (15, Gen.element
          [ -(10 ^ (50 :: Int)), -(10 ^ (20 :: Int)), -1000000000, -1000000, -100000
          , 0, 100000, 1000000, 1000000000, 10 ^ (20 :: Int), 10 ^ (50 :: Int)
          ])
      ]

renderPathoNumber :: PathoNumber -> BS.ByteString
renderPathoNumber pn = BS8.pack $ case pn of
  PathoFracZeros neg k sig ez e ->
    sign neg ++ "0." ++ replicate k '0' ++ sig ++ renderExp ez e
  PathoIntZeros neg sig k ez e ->
    sign neg ++ sig ++ replicate k '0' ++ renderExp ez e
  PathoZeroMant neg k ez e ->
    let body = if k <= 0 then "0" else "0." ++ replicate k '0'
    in sign neg ++ body ++ renderExp ez e
  PathoHalfwayTie neg baseStr k tailCh ez e ->
    sign neg ++ baseStr ++ replicate k '0' ++ [tailCh] ++ renderExp ez (e - toInteger (k + 1))
  where
    sign True  = "-"
    sign False = ""
    renderExp ez e
      | e < 0     = "e-" ++ replicate ez '0' ++ show (negate e)
      | otherwise = "e+" ++ replicate ez '0' ++ show e

-- | Independent exact IEEE-754 binary64 oracle computed via canonical decimal
-- normalization + exact 'Rational' -> 'Double' rounding ('fromRational').
-- Returns 'Nothing' when the true value overflows finite binary64.
expectedPathoDouble :: PathoNumber -> Maybe Double
expectedPathoDouble pn =
  let (neg, rawSig, rawExp) = case pn of
        PathoFracZeros s k sig _ e ->
          (s, sig, e - toInteger (k + length sig))
        PathoIntZeros s sig k _ e ->
          (s, sig, e + toInteger k)
        PathoZeroMant s _ _ _ ->
          (s, "", 0)
        PathoHalfwayTie s baseStr k tailCh _ e ->
          (s, baseStr ++ replicate k '0' ++ [tailCh], e - toInteger (k + 1))
      -- Normalize: strip leading and trailing zeros from significant digits
      noLead    = dropWhile (== '0') rawSig
      stripped  = dropWhileEnd (== '0') noLead
      trailCnt  = length noLead - length stripped
      trueExp10 = rawExp + toInteger trailCnt
      signedZero = if neg then negate (0.0 :: Double) else 0.0
  in case stripped of
       "" -> Just signedZero
       ds ->
         let msbExp10 = trueExp10 + toInteger (length ds - 1)
         in if msbExp10 > 308
              then Nothing -- guaranteed > 10^309 > maxFinite binary64
              else if msbExp10 < -325
                then Just signedZero -- guaranteed < 10^-324, rounds to ±0.0
                else
                  let mant :: Integer
                      mant = foldl (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 ds
                      rat :: Rational
                      rat
                        | trueExp10 >= 0 = (mant * (10 ^ trueExp10)) % 1
                        | otherwise      = mant % (10 ^ negate trueExp10)
                      mag :: Double
                      mag = fromRational rat
                  in if isInfinite mag
                       then Nothing
                       else Just (if neg then negate mag else mag)

-- | Pathological large-number & cancellation property:
-- Explicitly targets exponent/zero-run cancellation, huge exponents, leading
-- zeros in exponents, zero mantissas with extreme exponents, long IEEE-754
-- halfway ties, and oversized/malformed Int64 strings.
prop_pathological_numbers :: Property
prop_pathological_numbers = withTests 400 $ property $ do
  pn <- forAll genPathoNumber
  let bs  = renderPathoNumber pn
      expRes = expectedPathoDouble pn
  case (decode @Double bs, expRes) of
    (Right got, Just want) ->
      castDoubleToWord64 got === castDoubleToWord64 want
    (Left _, Nothing) ->
      H.success
    (Right got, Nothing) -> do
      H.footnote $ "Accepted binary64 overflow as " ++ show got ++ " for " ++ show pn
      H.failure
    (Left err, Just want) -> do
      H.footnote $ "Rejected valid finite Double (expected " ++ show want ++ "): " ++ show err ++ " for " ++ show pn
      H.failure

  -- Pathological Int64 strings: huge digit counts, 2^64 wrap-around, and trailing garbage
  negI   <- forAll Gen.bool
  intBad <- forAll $ Gen.choice
    [ pure "9223372036854775808"    -- maxBound + 1 (valid only if negated!)
    , pure "9223372036854775809"
    , pure "18446744073709551616"   -- 2^64 (would wrap to 0 in Word64)
    , pure "18446744073709551617"   -- 2^64 + 1 (would wrap to 1 in Word64)
    , (\k -> '1' : replicate k '0') <$> Gen.int (Range.exponential 19 200)
    , (\d -> "9223372036854775807" ++ [d]) <$> Gen.element ['0'..'9']
    , pure "00"
    , pure "01"
    , pure "1e0"
    , pure "0.0"
    ]
  let intBS = BS8.pack (if negI then '-' : intBad else intBad)
  if negI && intBad == "9223372036854775808"
    then decode @Int64 intBS === Right minBound
    else H.assert (isLeft (decode @Int64 intBS))

-- | Scientific notation compactness, Int-exponent boundary round-tripping
-- (including maxBound / minBound where scientific's formatScientific overflows),
-- trailing-zero parsing, and Fixed/NominalDiffTime DoS resistance.
prop_scientific_compact_and_safe :: Property
prop_scientific_compact_and_safe = withTests 400 $ property $ do
  c <- forAll $ Gen.frequency
    [ (30, Gen.integral (Range.exponentialFrom (0 :: Integer) (-1000000000000) 1000000000000))
    , (25, Gen.element [0, 1, -1, 10, -10, 123, -123, 1000000, 10 ^ (50 :: Int), -(10 ^ (50 :: Int))])
    , (25, (\m k -> m * (10 ^ (k :: Int)))
            <$> Gen.integral (Range.linearFrom (0 :: Integer) (-9999) 9999)
            <*> Gen.int (Range.linear 0 60))
    , (20, Gen.integral (Range.exponentialFrom (0 :: Integer) (-(10 ^ (30 :: Int))) (10 ^ (30 :: Int))))
    ]
  e <- forAll $ Gen.frequency
    [ (35, Gen.int (Range.exponentialFrom 0 (-10000000) 10000000))
    , (35, Gen.element
        [ minBound, minBound + 1, minBound + 5, -1000000, -1000, -5, -4, -3, -1
        , 0, 1, 3, 6, 7, 20, 100, 1000, 1000000, maxBound - 5, maxBound - 1, maxBound
        ])
    , (30, Gen.int (Range.linearFrom 0 (-25) 25))
    ]
  let s   = Sci.scientific c e
      enc = encode s
  H.annotate (BS8.unpack enc)

  -- Compactness: never emit redundant ".0e" and never expand huge exponents into zeros
  H.assert (not (".0e" `BS.isInfixOf` enc))
  let sigLen = length (dropWhileEnd (== '0') (show (abs c)))
  H.assert (BS.length enc <= sigLen + 26)

  -- Exact round-trip (except when canonicalizing trailing zeros would push e past Int maxBound)
  let dropCnt = length (show (abs c)) - sigLen
      canonExp = toInteger e + toInteger dropCnt
  if c == 0 || (canonExp >= toInteger (minBound :: Int) && canonExp <= toInteger (maxBound :: Int))
    then decode @Sci.Scientific enc === Right s
    else H.assert (isLeft (decode @Sci.Scientific enc))

  -- DoS resistance: huge exponents on Fixed / NominalDiffTime never hang or OOM
  H.assert (isLeft (decode @Fixed.Centi "1e100000000"))
  H.assert (isLeft (decode @Time.NominalDiffTime "1e100000000"))
  decode @Fixed.Centi "1e-100000000" === Right 0
  decode @Time.NominalDiffTime "1e-100000000" === Right 0

  -- O(n) trailing-zero deferral on huge zero-padded literals
  kZero <- forAll (Gen.element [1, 10, 1000, 20000])
  decode @Sci.Scientific (BS8.pack ("1" ++ replicate kZero '0')) === Right (Sci.scientific 1 kZero)
  decode @Sci.Scientific (BS8.pack ("1." ++ replicate kZero '0')) === Right (Sci.scientific 1 0)

-- | Error offset accuracy invariant:
-- Whenever decoding fails with an error carrying a byte position, that position
-- MUST lie within @[0 .. BS.length bs]@ — never pointing into the 64-byte padding.
prop_error_offset_in_bounds :: Property
prop_error_offset_in_bounds = withTests 400 $ property $ do
  bs <- forAll genAdversarialBytes
  let len = BS.length bs
  case decode @JsonValue bs of
    Right _  -> H.success
    Left err ->
      case errorOffsetOf err of
        Nothing  -> H.success
        Just pos -> do
          H.annotate ("input len = " ++ show len ++ ", err = " ++ show err)
          H.assert (pos >= 0 && pos <= len)

errorOffsetOf :: JsonError -> Maybe Int
errorOffsetOf err = case snd (unwrapErrorPath err) of
  ExpectedChar _ p -> Just p
  ExpectedType _ p -> Just p
  InvalidNumber p  -> Just p
  InvalidBool p    -> Just p
  InvalidNull p    -> Just p
  InvalidString p  -> Just p
  DuplicateKey _ p -> Just p
  TrailingTokens p -> Just p
  _                -> Nothing

differentialTests :: TestTree
differentialTests = testGroup "Differential Oracle, Numbers, Derivers & Error Invariants"
  [ testProperty "bidirectional differential oracle vs aeson"           prop_differential_vs_aeson
  , testProperty "adversarial fuzzer (totality + bidirectional aeson)"  prop_minefield_fuzzer_soundness
  , testProperty "RFC 8259 grammar near-miss invalid JSON rejected"     prop_grammar_invalid_rejected
  , testProperty "RFC 8259 tricky-valid mirror JSON matches aeson"      prop_tricky_valid_accepted_and_matches_aeson
  , testProperty "TH vs GHC.Generics vs hand-written equivalence"       prop_deriver_equivalence
  , testProperty "exact IEEE-754 Double rounding & Int64 boundaries"    prop_number_boundaries_and_rounding
  , testProperty "pathological large numbers, cancellations & ties"     prop_pathological_numbers
  , testProperty "Scientific compactness, bounds & DoS safety"          prop_scientific_compact_and_safe
  , testProperty "error byte-offset always within [0 .. input length]"  prop_error_offset_in_bounds
  ]
