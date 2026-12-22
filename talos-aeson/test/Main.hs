{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Encoding as AesonEnc
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import qualified Data.Scientific as Sci
import qualified Data.Talos as Talos
import Data.Talos.Aeson
import qualified Data.Text as T
import qualified Data.Vector as V
import GHC.Generics (Generic, Generically(..))
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

--------------------------------------------------------------------------------
-- Domain types exercising ViaAeson and ViaTalos
--------------------------------------------------------------------------------

-- | Simulated third-party type that ONLY implements aeson's FromJSON/ToJSON.
data LegacyAesonPayload = LegacyAesonPayload
  { legTag   :: !T.Text
  , legScore :: !Int
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (Aeson.FromJSON, Aeson.ToJSON)

-- | Talos record embedding a legacy aeson type via ViaAeson.
data MixedTalosRecord = MixedTalosRecord
  { mrId      :: !Int64
  , mrLegacy  :: !(ViaAeson LegacyAesonPayload)
  , mrComment :: !(Maybe T.Text)
  } deriving stock (Show, Eq, Generic)
    deriving (Talos.FromJson, Talos.ToJson) via (Generically MixedTalosRecord)

-- | Talos type exposing aeson instances via ViaTalos (routing toEncoding through SIMD/Ryu).
data AcceleratedEvent = AcceleratedEvent
  { aeId     :: !Int64
  , aeValue  :: !Double
  , aeLabels :: ![T.Text]
  } deriving stock (Show, Eq, Generic)
    deriving (Talos.FromJson, Talos.ToJson) via (Generically AcceleratedEvent)
    deriving (Aeson.FromJSON, Aeson.ToJSON) via (ViaTalos AcceleratedEvent)

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genText :: Gen T.Text
genText = Gen.text (Range.linear 0 64) $ Gen.frequency
  [ (8, Gen.ascii)
  , (2, Gen.element ['"', '\\', '\n', '\r', '\t', '\b', '\f', '\0', '\x1f'])
  , (3, Gen.element ['é', 'λ', '日', '本', '🚀', '😀'])
  ]

genSci :: Gen Sci.Scientific
genSci = do
  coeff <- Gen.integral (Range.linear (-10^(18 :: Int)) (10^(18 :: Int)))
  ex    <- Gen.int (Range.linear (-50) 50)
  pure (Sci.scientific coeff ex)

genAesonValue :: Int -> Gen Aeson.Value
genAesonValue depth
  | depth <= 0 = Gen.choice
      [ pure Aeson.Null
      , Aeson.Bool <$> Gen.bool
      , Aeson.Number <$> genSci
      , Aeson.String <$> genText
      ]
  | otherwise = Gen.choice
      [ genAesonValue 0
      , Aeson.Array . V.fromList <$> Gen.list (Range.linear 0 6) (genAesonValue (depth - 1))
      , do
          kvs <- Gen.list (Range.linear 0 6) ((,) <$> (AesonKey.fromText <$> genText) <*> genAesonValue (depth - 1))
          pure (Aeson.Object (KM.fromList kvs))
      ]

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

prop_aeson_value_simd_roundtrip :: Property
prop_aeson_value_simd_roundtrip = withTests 300 $ property $ do
  val <- forAll (genAesonValue 3)
  let !talosBytes = Talos.encode (encodeAesonValue val)
      !aesonBytes = LBS.toStrict (Aeson.encode val)
  Talos.decodeStream aesonBytes decodeAesonValue === Right val
  Aeson.eitherDecodeStrict' @Aeson.Value talosBytes === Right val
  Talos.decodeStream talosBytes decodeAesonValue === Right val

prop_jsonValue_aeson_conversion_roundtrip :: Property
prop_jsonValue_aeson_conversion_roundtrip = withTests 300 $ property $ do
  val <- forAll (genAesonValue 3)
  jsonValueToAeson (aesonToJsonValue val) === val

prop_via_talos_large_integer_roundtrip :: Property
prop_via_talos_large_integer_roundtrip = withTests 200 $ property $ do
  n <- forAll $ Gen.frequency
    [ (50, Gen.integral (Range.linear (-(10^(60 :: Int))) (10^(60 :: Int))))
    , (50, Gen.element [10^(20 :: Int), -(10^(20 :: Int)), 10^(30 :: Int), 10^(100 :: Int), 10^(200 :: Int) + 7])
    ]
  Aeson.fromJSON @(ViaTalos Integer) (Aeson.toJSON (ViaTalos n)) === Aeson.Success (ViaTalos n)
  Aeson.fromJSON @(ViaTalos [Integer]) (Aeson.toJSON (ViaTalos [n, negate n])) === Aeson.Success (ViaTalos [n, negate n])

prop_via_aeson_and_via_talos :: Property
prop_via_aeson_and_via_talos = withTests 1000 $ property $ do
  rid   <- forAll $ Gen.int64 Range.linearBounded
  tag   <- forAll genText
  score <- forAll $ Gen.int (Range.linear (-100000) 100000)
  comm  <- forAll $ Gen.maybe genText
  let mixed = MixedTalosRecord rid (ViaAeson (LegacyAesonPayload tag score)) comm
      !bs   = Talos.encode mixed
  Talos.decode @MixedTalosRecord bs === Right mixed

  val   <- forAll $ Gen.double (Range.linearFrac (-1e6) 1e6)
  lbls  <- forAll $ Gen.list (Range.linear 0 8) genText
  let ev = AcceleratedEvent rid val lbls
      !aeBytes = LBS.toStrict (Aeson.encode ev)
      !taBytes = Talos.encode ev
  aeBytes === taBytes
  Aeson.eitherDecodeStrict' @AcceleratedEvent aeBytes === Right ev
  Talos.decode @AcceleratedEvent aeBytes === Right ev
  Aeson.fromJSON @AcceleratedEvent (Aeson.toJSON ev) === Aeson.Success ev

prop_encoding_bridge_identity :: Property
prop_encoding_bridge_identity = withTests 200 $ property $ do
  val <- forAll (genAesonValue 3)
  let !b1 = LBS.toStrict (AesonEnc.encodingToLazyByteString (toAesonEncoding (encodeAesonValue val)))
      !b2 = Talos.encode (encodeAesonValue val)
      !b3 = Talos.encode (fromAesonEncoding (Aeson.toEncoding val))
      !b4 = LBS.toStrict (Aeson.encode val)
  b1 === b2
  b3 === b4

prop_reusable_parser_either_decode_aeson :: Property
prop_reusable_parser_either_decode_aeson = withTests 100 $ property $ do
  vals <- forAll $ Gen.list (Range.linear 5 15) (genAesonValue 2)
  let payloads = map (LBS.toStrict . Aeson.encode) vals
  decoded <- H.evalIO $ do
    p <- Talos.newParser 64
    mapM (eitherDecodeAesonWith @Aeson.Value p . Talos.fromByteString) payloads
  decoded === map Right vals

--------------------------------------------------------------------------------
-- Unit tests
--------------------------------------------------------------------------------

unitTests :: TestTree
unitTests = testGroup "Unit tests"
  [ testCase "eitherDecodeAeson / eitherDecodeAesonDetailed accept valid & reject malformed" $ do
      let leg = LegacyAesonPayload "hello 🚀" 42
          bs  = LBS.toStrict (Aeson.encode leg)
      assertEqual "eitherDecodeAeson" (Right leg) (eitherDecodeAeson bs)
      assertEqual "eitherDecodeAesonDetailed" (Right leg) (eitherDecodeAesonDetailed bs)
      case eitherDecodeAesonDetailed @LegacyAesonPayload "{\"legTag\":\"x\",\"legScore\":\"not_an_int\"}" of
        Left (Talos.CustomError msg) -> assertBool "non-empty msg" (not (T.null msg))
        other -> assertFailure ("Expected CustomError, got: " ++ show other)
      case eitherDecodeAeson @LegacyAesonPayload "{\"legTag\": invalid}" of
        Left rendered -> assertBool "contains diagnostic code" ("JSON" `T.isInfixOf` T.pack rendered)
        Right _ -> assertFailure "Expected syntax error"

  , testCase "decodeAesonValue enforces universal talos max-depth limit" $ do
      let deep = BS8.pack (replicate 2000 '[' ++ replicate 2000 ']')
      case Talos.decodeStream deep decodeAesonValue of
        Left (Talos.MaxDepthExceeded lim) -> assertEqual "default max depth" Talos.defaultMaxDepth lim
        other -> assertFailure ("Expected MaxDepthExceeded, got: " ++ show other)

  , testCase "ViaTalos toJSON handles deep values (> defaultMaxDepth) without silently returning Null" $ do
      let deepVal = iterate (\v -> Talos.JValArray [v]) (Talos.JValNumber 1) !! 1100
      case Aeson.toJSON (ViaTalos deepVal) of
        Aeson.Array _ -> pure ()
        other -> assertFailure ("Expected deep Array, got: " ++ show other)

  , testCase "jsonValueToAeson / aesonToJsonValue losslessly round-trip arbitrary precision Scientific" $ do
      let big = Sci.scientific 123456789012345678901234567890 500
          jv  = Talos.JValObject
                  [ ("a", Talos.JValArray [Talos.JValBool True, Talos.JValString "ok", Talos.JValNumber 3.5, Talos.JValNumber big]) ]
      assertEqual "round-trip" jv (aesonToJsonValue (jsonValueToAeson jv))

  , testCase "ViaTalos round-trips Int64 values with trailing zeros (e.g. -2857157520001430000, 1e18)" $ do
      mapM_ (\n -> do
        let ev = AcceleratedEvent n 0.5 ["ok"]
            bs = LBS.toStrict (Aeson.encode ev)
        assertEqual ("aeson decode " ++ show n) (Right ev) (Aeson.eitherDecodeStrict' @AcceleratedEvent bs)
        assertEqual ("talos decode " ++ show n) (Right ev) (Talos.decode @AcceleratedEvent bs)
        ) [-2857157520001430000, 1000000000000000000, -1000000000000000000, minBound, maxBound]
  ]

main :: IO ()
main = defaultMain $ testGroup "talos-aeson"
  [ unitTests
  , testProperty "SIMD decodeAesonValue / encodeAesonValue round-trip vs aeson" prop_aeson_value_simd_roundtrip
  , testProperty "jsonValueToAeson . aesonToJsonValue round-trip" prop_jsonValue_aeson_conversion_roundtrip
  , testProperty "ViaTalos large Integer (>= 10^20) round-trip" prop_via_talos_large_integer_roundtrip
  , testProperty "ViaAeson & ViaTalos DerivingVia round-trip & byte-identical encoding" prop_via_aeson_and_via_talos
  , testProperty "O(1) toAesonEncoding / fromAesonEncoding identity" prop_encoding_bridge_identity
  , testProperty "reusable Parser eitherDecodeAesonWith lazy-IO safety" prop_reusable_parser_either_decode_aeson
  ]
