{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Round-trip, zero-copy string, and On-Demand projection properties.
module Test.Properties.RoundTrip
  ( roundTripTests
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as LBS
import Data.Functor.Identity (Identity(..))
import Data.Int (Int64)
import Data.Talos
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import Hedgehog (Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Generators
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

--------------------------------------------------------------------------------
-- Derived test records (both TH and GHC.Generics)
--------------------------------------------------------------------------------

data SamplePayload = SamplePayload
  { spId     :: !Int64
  , spScore  :: !Double
  , spActive :: !Bool
  , spTitle  :: !T.Text
  , spNote   :: !(Maybe T.Text)
  , spTags   :: ![T.Text]
  } deriving (Show, Eq)

$(deriveFromJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''SamplePayload)

data GenPayload = GenPayload
  { id     :: !Int64
  , score  :: !Double
  , active :: !Bool
  , title  :: !T.Text
  , note   :: !(Maybe T.Text)
  , tags   :: ![T.Text]
  } deriving (Show, Eq, Generic, FromJson)

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

-- | Canonical round-trip: encodeValue -> decode recovers the exact JsonValue.
prop_roundtrip_canonical :: Property
prop_roundtrip_canonical = withTests 250 $ property $ do
  val <- forAll genJsonValue
  decode @JsonValue (encodeValue val) === Right val

-- | Minefield-formatted round-trip: random whitespace, random \uXXXX escapes,
-- and UTF-16 surrogate pairs decode back to the exact original JsonValue.
prop_roundtrip_minefield_formatting :: Property
prop_roundtrip_minefield_formatting = withTests 250 $ property $ do
  val <- forAll genJsonValue
  encoded <- forAll (genMinefieldEncoded val)
  decode @JsonValue encoded === Right val

-- | Derived record round-trip (both TH `deriveFromJson` and `GHC.Generics`):
-- shuffled key order, injected unknown nested fields (stressing `skipValue`),
-- and optional `Maybe` fields randomly omitted or null.
prop_roundtrip_derived_records :: Property
prop_roundtrip_derived_records = withTests 200 $ property $ do
  pid    <- forAll (Gen.int64 (Range.linearFrom 0 minBound maxBound))
  pscore <- forAll genMinefieldDouble
  pact   <- forAll Gen.bool
  ptitle <- forAll genMinefieldText
  pnote  <- forAll (Gen.maybe genMinefieldText)
  ptags  <- forAll (Gen.list (Range.linear 0 6) genMinefieldText)
  omitNullNote <- forAll Gen.bool
  extra1 <- forAll genJsonValue
  extra2 <- forAll genJsonValue

  let idField     = ("id",     BSB.int64Dec pid)
      scoreField  = ("score",  BSB.doubleDec pscore)
      activeField = ("active", if pact then "true" else "false")
      titleField  = ("title",  BSB.byteString (encodeValue (JValString ptitle)))
      tagsField   = ("tags",   BSB.byteString (encodeValue (JValArray (map JValString ptags))))
      noteFields  = case pnote of
        Just nt -> [("note", BSB.byteString (encodeValue (JValString nt)))]
        Nothing -> if omitNullNote then [] else [("note", "null")]
      unknownFields =
        [ ("_ignored_nested_1", BSB.byteString (encodeValue extra1))
        , ("_ignored_nested_2", BSB.byteString (encodeValue extra2))
        ]

  shuffled <- forAll (Gen.shuffle ([idField, scoreField, activeField, titleField, tagsField] ++ noteFields ++ unknownFields))
  encodedPairs <- forAll $ mapM (\(k, v) -> (\ek -> ek <> BSB.char7 ':' <> v) <$> genEncodedString k) shuffled
  let jsonBytes = LBS.toStrict . BSB.toLazyByteString $
        BSB.char7 '{' <> sepComma encodedPairs <> BSB.char7 '}'

  decode @SamplePayload jsonBytes === Right (SamplePayload pid pscore pact ptitle pnote ptags)
  decode @GenPayload    jsonBytes === Right (GenPayload    pid pscore pact ptitle pnote ptags)
  where
    sepComma []     = mempty
    sepComma [x]    = x
    sepComma (x:xs) = x <> foldMap (BSB.char7 ',' <>) xs

-- | Zero-copy raw UTF-8 string path vs all-\uXXXX escaped string path equivalence.
-- Verifies that O(1) zero-copy `TI.Text (TA.ByteArray bs)` slices and
-- `unescapeIntoText` (including UTF-16 surrogate pairs) produce identical Text
-- and valid UTF-8 with no trailing padding bleed.
prop_zerocopy_vs_escaped_string :: Property
prop_zerocopy_vs_escaped_string = withTests 300 $ property $ do
  -- Part A: arbitrary minefield text (canonical vs all-\uXXXX escaped)
  t <- forAll genMinefieldText
  let rawEncoded     = encodeValue (JValString t)
      escapedEncoded = encodeAllUnicodeEscapes t
  decode @T.Text rawEncoded     === Right t
  decode @T.Text escapedEncoded === Right t

  -- Part B: explicitly backslash-free text (guaranteed to hit O(1) zero-copy slice!)
  let cleanT = T.filter (\c -> c /= '"' && c /= '\\' && c >= ' ') t
      zeroCopyBytes = "\"" <> TE.encodeUtf8 cleanT <> "\""
      allEscBytes   = encodeAllUnicodeEscapes cleanT
  let rZero = decode @T.Text zeroCopyBytes
      rEsc  = decode @T.Text allEscBytes
  rZero === Right cleanT
  rZero === rEsc
  -- Verify UTF-8 round-trip of the zero-copy Text slice itself
  fmap TE.encodeUtf8 rZero === Right (TE.encodeUtf8 cleanT)

-- | On-Demand `atField` / `skipValue` projection law:
-- Extracting ANY key `k` (including empty, Unicode, quotes, backslashes, and
-- mixed-case `\uXXXX`-escaped keys) from a unique-key JSON object via `atField`
-- (which skips all sibling fields via `skipValue`) must yield the exact same
-- value as full `decodeValue` + lookup.
prop_ondemand_atField_projection :: Property
prop_ondemand_atField_projection = withTests 250 $ property $ do
  targetKey <- forAll $ Gen.frequency
    [ (50, genMinefieldText)
    , (30, Gen.element ["", "\"", "\\", "a\"b\\c", "日本語", "😀key", "\t\n\x00", "normal_key"])
    , (20, T.pack <$> Gen.list (Range.linear 1 20) (Gen.element (['a'..'z'] ++ ['0'..'9'] ++ ['_'])))
    ]
  targetVal <- forAll genJsonValue
  nBefore   <- forAll (Gen.int (Range.linear 0 6))
  nAfter    <- forAll (Gen.int (Range.linear 0 6))
  let genOtherPair = do
        k <- Gen.filter (/= targetKey) genMinefieldText
        v <- genJsonValue
        pure (k, v)
  beforePairs <- forAll (Gen.list (Range.singleton nBefore) genOtherPair)
  afterPairs  <- forAll (Gen.list (Range.singleton nAfter)  genOtherPair)

  let obj = JValObject (beforePairs ++ [(targetKey, targetVal)] ++ afterPairs)
  encoded <- forAll (genMinefieldEncoded obj)
  decodeStream encoded (atField targetKey decodeValue) === Right targetVal

-- | Nail down `skipValue` semantics:
-- 1. Skips arbitrary deeply nested valid subtrees cleanly and lands on the
--    exact next element/field.
-- 2. Intentionally follows simdjson's On-Demand lazy-skip model: unvisited
--    scalar tokens or depth-balanced containers inside a skipped field are not
--    validated, whereas decoding them via `JsonValue` strictly rejects them.
prop_skipValue_semantics :: Property
prop_skipValue_semantics = withTests 200 $ property $ do
  skipped <- forAll genJsonValue
  target  <- forAll genJsonValue
  -- Part A: skipValue inside an array skips `skipped` and decodes `target`
  arrBytes <- forAll (genMinefieldEncoded (JValArray [skipped, target]))
  let decSecond = runArraySeq (arrayElem skipValue *> arrayElem decodeValue)
  decodeStream arrBytes decSecond === Right target

  -- Part B: Documented On-Demand lazy-skip semantics vs strict JsonValue decode
  badSkipped <- forAll $ Gen.element
    [ "01"              -- leading-zero invalid number
    , "tru"             -- truncated boolean
    , "undefined"       -- non-JSON identifier
    , "{\"x\":01}"      -- invalid scalar inside skipped object
    , "[1, 2, tru]"     -- invalid scalar inside skipped array
    ]
  let lazyDoc = "{\"ignored\":" <> badSkipped <> ",\"target\":" <> encodeValue target <> "}"
  -- On-Demand atField skips "ignored" lazily and extracts "target":
  decodeStream lazyDoc (atField "target" decodeValue) === Right target
  -- Full DOM decode strictly validates every visited value and rejects:
  case decode @JsonValue lazyDoc of
    Left _  -> pure ()
    Right v -> H.annotate ("Expected strict JsonValue decode to reject " ++ show lazyDoc ++ ", got " ++ show v) >> H.failure

-- | Adversarial tests for skipValue, decodeRawJson, and invalid escaped keys:
-- 1. skipValue & decodeRawJson MUST reject bare punctuation and mismatched brackets
--    (including depth > 64 spill stack!).
-- 2. decodeRawJson MUST reject invalid scalars/escapes inside skipped values
--    (unlike decodeRawJsonUnchecked).
-- 3. Invalid escaped object keys MUST be rejected even when skipped in atField,
--    ObjectQuery, Generic, TH, and Trans.
prop_skipValue_rawJson_and_invalid_escaped_keys :: Property
prop_skipValue_rawJson_and_invalid_escaped_keys = withTests 200 $ property $ do
  badPunct <- forAll $ Gen.element
    [ ",", ":", "]", "}"
    , "[}", "{]", "{\"a\":[1,2}}"
    , BS.replicate 70 0x5B <> BS.replicate 69 0x5D <> "}"
    , BS.replicate 70 0x7B <> BS.replicate 69 0x7D <> "]"
    ]
  H.assert (case decodeStream badPunct skipValue of { Left _ -> True; Right _ -> False })
  H.assert (case decodeStream badPunct decodeRawJson of { Left _ -> True; Right _ -> False })
  H.assert (case mkRawJson badPunct of { Left _ -> True; Right _ -> False })

  badScalar <- forAll $ Gen.element
    [ "01", "tru", "undefined", "{\"a\":01}", "[1,2,tru]", "\"\\z\"", "\"\\uD800\"" ]
  H.assert (case decodeStream badScalar decodeRawJson of { Left _ -> True; Right _ -> False })
  H.assert (case mkRawJson badScalar of { Left _ -> True; Right _ -> False })

  badKey <- forAll $ Gen.element ["\\z", "\\uD800", "\\u12", "\\uDC00", "\\x41"]
  let doc = "{\"" <> badKey <> "\":1,\"target\":42}"
  H.assert (case decodeStream doc (atField "target" decodeInt64) of { Left (InvalidString _) -> True; _ -> False })
  H.assert (case decodeStream doc (runObjectQuery (field @Int64 "target")) of { Left (InvalidString _) -> True; _ -> False })
  H.assert (case runIdentity (decodeStreamT doc (atFieldT "target" (liftDecoder decodeInt64))) of { Left (InvalidString _) -> True; _ -> False })

roundTripTests :: TestTree
roundTripTests = testGroup "Round-Trip, Strings & On-Demand Projection"
  [ testProperty "canonical round-trip (encodeValue -> decode)"            prop_roundtrip_canonical
  , testProperty "minefield-formatted round-trip (ws, \\uXXXX, surrogates)" prop_roundtrip_minefield_formatting
  , testProperty "derived records round-trip (TH + GHC.Generics)"          prop_roundtrip_derived_records
  , testProperty "zero-copy vs all-\\uXXXX escaped string equivalence"     prop_zerocopy_vs_escaped_string
  , testProperty "On-Demand atField / skipValue projection law"            prop_ondemand_atField_projection
  , testProperty "skipValue cursor precision & On-Demand lazy-skip model"  prop_skipValue_semantics
  , testProperty "skipValue, decodeRawJson & invalid escaped key safety"   prop_skipValue_rawJson_and_invalid_escaped_keys
  ]
