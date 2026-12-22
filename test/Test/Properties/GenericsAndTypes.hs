{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- | Comprehensive property & unit tests for:
--   * Full GHC.Generics + @deriving (FromJson, ToJson) via (Generically a)@
--   * All 5 'SumEncoding' strategies (including out-of-order tag fields)
--   * TH 'deriveJson' vs GHC.Generics byte-for-byte parity (incl. wide >62-field records & UTF-8 keys)
--   * 2-level PATCH @Maybe (Maybe a)@ with @omitNothingFields = True@
--   * Arbitrary-depth nested 'TaggedMaybe' (@Just Nothing@, @Just (Just Nothing)@, ...)
--   * Every standard type instance (@base@, @text@, @containers@, @vector@,
--     @unordered-containers@, @time@, @scientific@)
module Test.Properties.GenericsAndTypes
  ( genericsAndTypesTests
  ) where

import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Fixed as Fixed
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Talos
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as M
import Data.Monoid (Dual(..), Product(..), Sum(..))
import Data.Ord (Down(..))
import Data.Proxy (Proxy(..))
import qualified Data.Scientific as Sci
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Time as Time
import qualified Data.Tree as Tree
import qualified Data.Vector as V
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Void (Void)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics (Generic, Generically(..))
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Numeric.Natural (Natural)
import Test.Generators (genMinefieldDouble, genMinefieldText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

--------------------------------------------------------------------------------
-- 1. All GHC.Generics shapes using `deriving via (Generically a)`
--------------------------------------------------------------------------------

data EmptyType
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically EmptyType)

data UnitType = UnitType
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically UnitType)

newtype UserId = UserId Int64
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically UserId)

data TextBox = TextBox !T.Text
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically TextBox)

data UnaryRec = UnaryRec { urVal :: !Int64 }
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically UnaryRec)

data PosTriple = PosTriple !Int64 !T.Text !Bool
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically PosTriple)

data Color = Red | Green | Blue
  deriving stock (Show, Eq, Enum, Bounded, Generic)
  deriving (FromJson, ToJson) via (Generically Color)

data Event
  = EvPing
  | EvWrap !Int64
  | EvPair !Int64 !T.Text
  | EvMove { evX :: !Int64, evY :: !Int64, evLabel :: !(Maybe T.Text) }
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically Event)

-- Distinguishable untagged union
data UntaggedUnion
  = UNull
  | UInt !Int64
  | UText !T.Text
  | UPair !Int64 !Bool
  | URec { uFlag :: !Bool }
  deriving stock (Show, Eq, Generic)

-- TH counterparts to test byte-for-byte TH vs Generics equivalence
data ThEvent
  = ThEvPing
  | ThEvWrap !Int64
  | ThEvPair !Int64 !T.Text
  | ThEvMove { thEvX :: !Int64, thEvY :: !Int64, thEvLabel :: !(Maybe T.Text) }
  deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions
    { constructorTagModifier = drop 2
    , fieldLabelModifier     = stripPrefixLower 2
    } ''ThEvent)

data ThColor = ThRed | ThGreen | ThBlue
  deriving stock (Show, Eq, Enum, Bounded)

$(deriveJson defaultOptions { constructorTagModifier = drop 2 } ''ThColor)

data ThPosTriple = ThPosTriple !Int64 !T.Text !Bool
  deriving stock (Show, Eq)

$(deriveJson defaultOptions ''ThPosTriple)

-- Non-ASCII UTF-8 record key test (both Generics and TH)
data CafeRec = CafeRec { café :: !T.Text, 日本 :: !Int64 }
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically CafeRec)

data ThCafeRec = ThCafeRec { th_café :: !T.Text, th_日本 :: !Int64 }
  deriving stock (Show, Eq)

$(deriveJson defaultOptions { fieldLabelModifier = drop 3 } ''ThCafeRec)

-- Wide record (>62 fields!) to verify TH balanced accumulator tree
data WideRec = WideRec
  { f01 :: !Int, f02 :: !Int, f03 :: !Int, f04 :: !Int, f05 :: !Int, f06 :: !Int, f07 :: !Int, f08 :: !Int
  , f09 :: !Int, f10 :: !Int, f11 :: !Int, f12 :: !Int, f13 :: !Int, f14 :: !Int, f15 :: !Int, f16 :: !Int
  , f17 :: !Int, f18 :: !Int, f19 :: !Int, f20 :: !Int, f21 :: !Int, f22 :: !Int, f23 :: !Int, f24 :: !Int
  , f25 :: !Int, f26 :: !Int, f27 :: !Int, f28 :: !Int, f29 :: !Int, f30 :: !Int, f31 :: !Int, f32 :: !Int
  , f33 :: !Int, f34 :: !Int, f35 :: !Int, f36 :: !Int, f37 :: !Int, f38 :: !Int, f39 :: !Int, f40 :: !Int
  , f41 :: !Int, f42 :: !Int, f43 :: !Int, f44 :: !Int, f45 :: !Int, f46 :: !Int, f47 :: !Int, f48 :: !Int
  , f49 :: !Int, f50 :: !Int, f51 :: !Int, f52 :: !Int, f53 :: !Int, f54 :: !Int, f55 :: !Int, f56 :: !Int
  , f57 :: !Int, f58 :: !Int, f59 :: !Int, f60 :: !Int, f61 :: !Int, f62 :: !Int, f63 :: !Int, f64 :: !Int
  , f65 :: !Int, f66 :: !Int, f67 :: !Int, f68 :: !Int, f69 :: !Int, f70 :: !Int
  } deriving stock (Show, Eq)

$(deriveJson defaultOptions ''WideRec)

-- 2-level PATCH record (`omitNothingFields = True`) — both Generics and TH
data PatchGen = PatchGen
  { pgName :: !(Maybe (Maybe T.Text))
  , pgAge  :: !(Maybe (Maybe Int64))
  , pgTag  :: !(Maybe Bool)
  } deriving stock (Show, Eq, Generic)

data PatchTh = PatchTh
  { ptName :: !(Maybe (Maybe T.Text))
  , ptAge  :: !(Maybe (Maybe Int64))
  , ptTag  :: !(Maybe Bool)
  } deriving stock (Show, Eq)

-- TH coverage across all remaining SumEncodings, rejectDuplicateKeys,
-- unwrapUnaryRecords, allNullaryToStringTag = False, newtype, empty data,
-- phantom type parameter, and higher-kinded type parameter.
data ThEventInternal
  = ThIntPing
  | ThIntWrap !Int64
  | ThIntMove { thIntX :: !Int64, thIntY :: !Int64 }
  deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions
    { constructorTagModifier = drop 5
    , fieldLabelModifier     = stripPrefixLower 5
    , sumEncoding            = InternallyTagged "type" "data"
    , rejectDuplicateKeys    = True
    } ''ThEventInternal)

data ThEventAdjacent
  = ThAdjPing
  | ThAdjWrap !Int64
  | ThAdjMove { thAdjX :: !Int64, thAdjY :: !Int64 }
  deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions
    { constructorTagModifier = drop 5
    , fieldLabelModifier     = stripPrefixLower 5
    , sumEncoding            = AdjacentlyTagged "t" "c"
    , rejectDuplicateKeys    = True
    } ''ThEventAdjacent)

data ThEventTwoElem
  = ThTwoPing
  | ThTwoWrap !Int64
  | ThTwoMove { thTwoX :: !Int64, thTwoY :: !Int64 }
  deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions
    { constructorTagModifier = drop 5
    , fieldLabelModifier     = stripPrefixLower 5
    , sumEncoding            = TwoElemArray
    } ''ThEventTwoElem)

data ThEventUntagged
  = ThUntNull
  | ThUntInt !Int64
  | ThUntText !T.Text
  deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions { sumEncoding = Untagged } ''ThEventUntagged)

data ThEnumWrapped = ThEwA | ThEwB
  deriving stock (Show, Eq, Enum, Bounded, Generic)

$(deriveJson defaultOptions
    { allNullaryToStringTag = False
    , sumEncoding           = InternallyTagged "kind" "val"
    } ''ThEnumWrapped)

data ThUnaryUnwrapped = ThUnaryUnwrapped { thUuVal :: !Int64 }
  deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions { unwrapUnaryRecords = True } ''ThUnaryUnwrapped)

newtype ThNewtype = ThNewtype Int64
  deriving stock (Show, Eq)

$(deriveJson defaultOptions ''ThNewtype)

-- Empty datatype derived via TH without requiring -XEmptyCase at the splice site
data ThEmpty
  deriving stock (Show, Eq)

$(deriveJson defaultOptions ''ThEmpty)

-- Phantom polymorphic type (no FromJson/ToJson constraint on phantom `a`!)
data ThPhantom a = ThPhantom { thPhId :: !Int64 }
  deriving stock (Show, Eq)

$(deriveJson defaultOptions ''ThPhantom)

-- Higher-kinded polymorphic type (`f :: Type -> Type`, must NOT emit `FromJson f`!)
data ThHkd f a = ThHkd { thHkdVal :: !(f a) }
  deriving stock (Show, Eq)

$(deriveJson defaultOptions ''ThHkd)

$(deriveJson defaultOptions
    { fieldLabelModifier = stripPrefixLower 2
    , omitNothingFields  = True
    } ''PatchTh)

-- Record containing arbitrary-depth TaggedMaybe
data DeepMaybeRec = DeepMaybeRec
  { dm1 :: !(TaggedMaybe Int64)
  , dm2 :: !(TaggedMaybe (TaggedMaybe T.Text))
  , dm3 :: !(TaggedMaybe (TaggedMaybe (TaggedMaybe Int64)))
  } deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically DeepMaybeRec)

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genEvent :: Gen Event
genEvent = Gen.choice
  [ pure EvPing
  , EvWrap <$> Gen.int64 (Range.linearFrom 0 minBound maxBound)
  , EvPair <$> Gen.int64 (Range.linearFrom 0 (-100000) 100000) <*> genMinefieldText
  , EvMove <$> Gen.int64 (Range.linearFrom 0 (-100000) 100000)
           <*> Gen.int64 (Range.linearFrom 0 (-100000) 100000)
           <*> Gen.maybe genMinefieldText
  ]

toThEvent :: Event -> ThEvent
toThEvent EvPing           = ThEvPing
toThEvent (EvWrap n)       = ThEvWrap n
toThEvent (EvPair n t)     = ThEvPair n t
toThEvent (EvMove x y lbl) = ThEvMove x y lbl

genUntaggedUnion :: Gen UntaggedUnion
genUntaggedUnion = Gen.choice
  [ pure UNull
  , UInt  <$> Gen.int64 (Range.linearFrom 0 (-10000) 10000)
  , UText <$> genMinefieldText
  , UPair <$> Gen.int64 (Range.linearFrom 0 (-1000) 1000) <*> Gen.bool
  , URec  <$> Gen.bool
  ]

genTaggedMaybe :: Gen a -> Gen (TaggedMaybe a)
genTaggedMaybe g = TaggedMaybe <$> Gen.maybe g

genDay :: Gen Time.Day
genDay = Time.fromGregorian
  <$> Gen.integral (Range.linear 1970 2100)
  <*> Gen.int (Range.linear 1 12)
  <*> Gen.int (Range.linear 1 28)

genUTCTime :: Gen Time.UTCTime
genUTCTime = Time.UTCTime
  <$> genDay
  <*> (Time.secondsToDiffTime <$> Gen.integral (Range.linear 0 86399))

genTree :: Gen a -> Gen (Tree.Tree a)
genTree g = Gen.recursive Gen.choice
  [ (`Tree.Node` []) <$> g ]
  [ Tree.Node <$> g <*> Gen.list (Range.linear 0 3) (genTree g) ]

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

-- | Round-trip every GHC.Generics shape via `Generically a` + verify TH byte-for-byte parity.
prop_generics_all_shapes :: Property
prop_generics_all_shapes = withTests 250 $ property $ do
  -- U1 -> null
  encode UnitType === "null"
  decode @UnitType (encode UnitType) === Right UnitType

  -- newtype / unary non-record -> unwrapped
  uid <- forAll (UserId <$> Gen.int64 (Range.linearFrom 0 minBound maxBound))
  decode @UserId (encode uid) === Right uid

  tb <- forAll (TextBox <$> genMinefieldText)
  decode @TextBox (encode tb) === Right tb

  -- unary record (wrapped by default, unwrapped with unwrapUnaryRecords = True)
  ur <- forAll (UnaryRec <$> Gen.int64 (Range.linearFrom 0 minBound maxBound))
  decode @UnaryRec (encode ur) === Right ur
  let unwrapOpts = defaultOptions { unwrapUnaryRecords = True }
      bsUnwrapped = LBS.toStrict (BSB.toLazyByteString (toBuilder (genericToEncodingWith unwrapOpts ur)))
  decodeStream bsUnwrapped (genericDecodeJsonWith unwrapOpts) === Right ur

  -- positional product (Generically vs TH parity)
  i <- forAll (Gen.int64 (Range.linearFrom 0 (-100000) 100000))
  t <- forAll genMinefieldText
  b <- forAll Gen.bool
  let posG  = PosTriple i t b
      posTH = ThPosTriple i t b
  encode posG === encode posTH
  decode @PosTriple   (encode posG)  === Right posG
  decode @ThPosTriple (encode posTH) === Right posTH

  -- pure enum (Generically vs TH parity)
  c <- forAll Gen.enumBounded
  let cTH = case c of { Red -> ThRed; Green -> ThGreen; Blue -> ThBlue }
  encode c === encode cTH
  decode @Color   (encode c)   === Right c
  decode @ThColor (encode cTH) === Right cTH

  -- mixed sum ExternallyTagged (Generically vs TH parity)
  ev <- forAll genEvent
  let evTH = toThEvent ev
  encode ev === encode evTH
  decode @Event   (encode ev)   === Right ev
  decode @ThEvent (encode evTH) === Right evTH

  -- Non-ASCII UTF-8 keys (Generically vs TH parity)
  cafeT <- forAll genMinefieldText
  cafeN <- forAll (Gen.int64 (Range.linearFrom 0 (-1000) 1000))
  let crG  = CafeRec cafeT cafeN
      crTH = ThCafeRec cafeT cafeN
  encode crG === encode crTH
  decode @CafeRec   (encode crG)  === Right crG
  decode @ThCafeRec (encode crTH) === Right crTH

-- | Round-trip all 5 SumEncoding strategies cleanly (including strict rejectUnknownFields).
prop_all_sum_encodings :: Property
prop_all_sum_encodings = withTests 250 $ property $ do
  ev <- forAll genEvent
  let checkOpts opts = do
        let bs = LBS.toStrict (BSB.toLazyByteString (toBuilder (genericToEncodingWith opts ev)))
        H.annotate (BS8.unpack bs)
        decodeStream bs (genericDecodeJsonWith opts) === Right ev

  checkOpts defaultOptions { sumEncoding = ExternallyTagged }
  checkOpts defaultOptions { sumEncoding = InternallyTagged "type" "data" }
  checkOpts defaultOptions { sumEncoding = InternallyTagged "type" "data", rejectUnknownFields = True }
  checkOpts defaultOptions { sumEncoding = AdjacentlyTagged "t" "c" }
  checkOpts defaultOptions { sumEncoding = AdjacentlyTagged "t" "c", rejectUnknownFields = True }
  checkOpts defaultOptions { sumEncoding = TwoElemArray }

  -- Untagged union
  u <- forAll genUntaggedUnion
  let untaggedOpts = defaultOptions { sumEncoding = Untagged }
      uBs = LBS.toStrict (BSB.toLazyByteString (toBuilder (genericToEncodingWith untaggedOpts u)))
  decodeStream uBs (genericDecodeJsonWith untaggedOpts) === Right u

-- | Nested Maybe property tests:
--   1. 2-level PATCH records (`Maybe (Maybe a)` with `omitNothingFields = True`)
--      across both GHC.Generics and TH, distinguishing absent vs null vs value.
--   2. Arbitrary-depth `TaggedMaybe` (`Nothing`, `Just Nothing`, `Just (Just Nothing)`, ...).
prop_nested_maybe :: Property
prop_nested_maybe = withTests 300 $ property $ do
  -- Part A: 2-level PATCH records with omitNothingFields = True
  mName <- forAll (Gen.maybe (Gen.maybe genMinefieldText))
  mAge  <- forAll (Gen.maybe (Gen.maybe (Gen.int64 (Range.linearFrom 0 (-1000) 1000))))
  mTag  <- forAll (Gen.maybe Gen.bool)

  let pGen = PatchGen mName mAge mTag
      pTh  = PatchTh  mName mAge mTag
      opts = defaultOptions { fieldLabelModifier = stripPrefixLower 2, omitNothingFields = True }
      bsGen = LBS.toStrict (BSB.toLazyByteString (toBuilder (genericToEncodingWith opts pGen)))
      bsTh  = encode pTh

  bsGen === bsTh
  decodeStream bsGen (genericDecodeJsonWith opts) === Right pGen
  decode @PatchTh bsTh === Right pTh

  -- Verify concrete 3-state encoding distinction for mName:
  -- Nothing -> key absent; Just Nothing -> `"name":null`; Just (Just v) -> `"name":<v>`
  case (mName, mAge, mTag) of
    (Nothing, Nothing, Nothing) -> bsTh === "{}"
    _                           -> pure ()

  -- Part B: Arbitrary-depth lossless TaggedMaybe (1, 2, and 3 levels deep!)
  tm1 <- forAll (genTaggedMaybe (Gen.int64 (Range.linearFrom 0 (-100) 100)))
  tm2 <- forAll (genTaggedMaybe (genTaggedMaybe genMinefieldText))
  tm3 <- forAll (genTaggedMaybe (genTaggedMaybe (genTaggedMaybe (Gen.int64 (Range.linearFrom 0 (-100) 100)))))

  decode (encode tm1) === Right tm1
  decode (encode tm2) === Right tm2
  decode (encode tm3) === Right tm3

  let rec = DeepMaybeRec tm1 tm2 tm3
  decode @DeepMaybeRec (encode rec) === Right rec

-- | Round-trip every standard Haskell type instance in `talos`.
prop_standard_types_roundtrip :: Property
prop_standard_types_roundtrip = withTests 200 $ property $ do
  -- Signed & unsigned integers
  i8  <- forAll (Gen.int8  Range.linearBounded)
  i16 <- forAll (Gen.int16 Range.linearBounded)
  i32 <- forAll (Gen.int32 Range.linearBounded)
  i64 <- forAll (Gen.int64 Range.linearBounded)
  w8  <- forAll (Gen.word8  Range.linearBounded)
  w16 <- forAll (Gen.word16 Range.linearBounded)
  w32 <- forAll (Gen.word32 Range.linearBounded)
  w64 <- forAll (Gen.word64 Range.linearBounded)
  w   <- forAll (Gen.word   Range.linearBounded)
  bigI <- forAll (Gen.integral (Range.exponentialFrom (0 :: Integer) (-(10 ^ (40 :: Int))) (10 ^ (40 :: Int))))
  nat  <- forAll (fromInteger <$> Gen.integral (Range.exponential (0 :: Integer) (10 ^ (40 :: Int)))) :: H.PropertyT IO Natural

  decode (encode i8)   === Right i8
  decode (encode i16)  === Right i16
  decode (encode i32)  === Right i32
  decode (encode i64)  === Right i64
  decode (encode w8)   === Right w8
  decode (encode w16)  === Right w16
  decode (encode w32)  === Right w32
  decode (encode w64)  === Right w64
  decode (encode w)    === Right w
  decode (encode bigI) === Right bigI
  decode (encode nat)  === Right nat

  -- Float, Double, Scientific, Fixed
  flt <- forAll (Gen.float (Range.linearFracFrom 0 (-1e6) 1e6))
  dbl <- forAll genMinefieldDouble
  sci <- forAll $ Sci.scientific
            <$> Gen.integral (Range.exponentialFrom 0 (-1000000000000) 1000000000000)
            <*> Gen.int (Range.linearFrom 0 (-200) 200)
  fixC <- forAll (Fixed.MkFixed <$> Gen.integral (Range.linearFrom 0 (-1000000) 1000000)) :: H.PropertyT IO Fixed.Centi

  decode (encode flt)  === Right flt
  decode (encode dbl)  === Right dbl
  decode (encode sci)  === Right sci
  decode (encode fixC) === Right fixC

  -- Char, String, Text, Lazy Text, (), Ordering, Either, NonEmpty, wrappers, tuples
  ch   <- forAll Gen.unicode
  str  <- forAll (T.unpack <$> genMinefieldText)
  ltxt <- forAll (TL.fromStrict <$> genMinefieldText)
  ordV <- forAll Gen.enumBounded :: H.PropertyT IO Ordering
  eith <- forAll (Gen.either (Gen.int64 (Range.linearFrom 0 (-100) 100)) genMinefieldText)
  ne   <- forAll (Gen.nonEmpty (Range.linear 1 5) (Gen.int64 (Range.linearFrom 0 (-100) 100)))
  tup2 <- forAll ((,) <$> Gen.int (Range.linear (-50) 50) <*> genMinefieldText)
  tup5 <- forAll ((,,,,) <$> Gen.bool <*> Gen.int8 Range.linearBounded <*> pure () <*> pure ordV <*> pure (Identity i16))

  decode (encode ch)           === Right ch
  decode (encode str)          === Right str
  decode (encode ltxt)         === Right ltxt
  decode (encode ())           === Right ()
  decode (encode ordV)         === Right ordV
  decode (encode eith)         === Right eith
  decode (encode ne)           === Right ne
  decode (encode (Const i32 :: Const Int32 Bool)) === Right (Const i32)
  decode (encode (Proxy :: Proxy Int))            === Right Proxy
  decode (encode (Down i64))   === Right (Down i64)
  decode (encode (Dual str))   === Right (Dual str)
  decode (encode (Sum i32))    === Right (Sum i32)
  decode (encode (Product w32)) === Right (Product w32)
  decode (encode tup2)         === Right tup2
  decode (encode tup5)         === Right tup5

  -- containers
  mpText <- forAll (Gen.map (Range.linear 0 6) ((,) <$> genMinefieldText <*> Gen.int64 (Range.linearFrom 0 (-100) 100)))
  mpInt  <- forAll (Gen.map (Range.linear 0 6) ((,) <$> Gen.int64 (Range.linearFrom 0 (-100) 100) <*> genMinefieldText))
  imap   <- forAll (IM.fromList <$> Gen.list (Range.linear 0 6) ((,) <$> Gen.int (Range.linear (-100) 100) <*> genMinefieldText))
  setV   <- forAll (Gen.set (Range.linear 0 8) (Gen.int64 (Range.linearFrom 0 (-100) 100)))
  isetV  <- forAll (IS.fromList <$> Gen.list (Range.linear 0 8) (Gen.int (Range.linear (-100) 100)))
  seqV   <- forAll (Seq.fromList <$> Gen.list (Range.linear 0 8) genMinefieldText)
  treeV  <- forAll (genTree (Gen.int64 (Range.linearFrom 0 (-50) 50)))

  decode (encode mpText) === Right mpText
  decode (encode mpInt)  === Right mpInt
  decode (encode imap)   === Right imap
  decode (encode setV)   === Right setV
  decode (encode isetV)  === Right isetV
  decode (encode seqV)   === Right seqV
  decode (encode treeV)  === Right treeV

  -- unordered-containers
  hm <- forAll (HM.fromList <$> Gen.list (Range.linear 0 6) ((,) <$> genMinefieldText <*> Gen.int64 (Range.linearFrom 0 (-100) 100)))
  hs <- forAll (HS.fromList <$> Gen.list (Range.linear 0 8) genMinefieldText)
  decode (encode hm) === Right hm
  decode (encode hs) === Right hs

  -- vector (boxed, unboxed, storable, primitive)
  vBox  <- forAll (V.fromList  <$> Gen.list (Range.linear 0 8) genMinefieldText)
  vUbx  <- forAll (VU.fromList <$> Gen.list (Range.linear 0 8) genMinefieldDouble)
  vSto  <- forAll (VS.fromList <$> Gen.list (Range.linear 0 8) (Gen.int64 (Range.linearFrom 0 (-1000) 1000)))
  vPrim <- forAll (VP.fromList <$> Gen.list (Range.linear 0 8) (Gen.word32 Range.linearBounded))
  decode (encode vBox)  === Right vBox
  decode (encode vUbx)  === Right vUbx
  decode (encode vSto)  === Right vSto
  decode (encode vPrim) === Right vPrim

  -- time (ISO-8601)
  dayV <- forAll genDay
  utcV <- forAll genUTCTime
  let locV = Time.utcToLocalTime Time.utc utcV
      ndtV = fromInteger (toInteger i32) :: Time.NominalDiffTime
  decode (encode dayV) === Right dayV
  decode (encode utcV) === Right utcV
  decode (encode locV) === Right locV
  decode (encode ndtV) === Right ndtV

  -- RawJson pass-through
  let raw = RawJson (encode mpText)
  decode @RawJson (encode raw) === Right raw

--------------------------------------------------------------------------------
-- Targeted unit tests (edge cases, out-of-order tags, wide record, bounds)
--------------------------------------------------------------------------------

unitEdgeCaseTests :: TestTree
unitEdgeCaseTests = testGroup "Generics, Nested Maybe & Bounds Unit Tests"
  [ testCase "EmptyType (V1) and Void always fail decoding" $ do
      assertBool "EmptyType" (isLeft (decode @EmptyType "null"))
      assertBool "Void"      (isLeft (decode @Void "null"))

  , testCase "Positional constructor enforces exact array arity" $ do
      assertEqual "exact"    (Right (PosTriple 1 "a" True)) (decode "[1,\"a\",true]")
      assertBool  "too few"  (isLeft (decode @PosTriple "[1,\"a\"]"))
      assertBool  "too many" (isLeft (decode @PosTriple "[1,\"a\",true,99]"))

  , testCase "InternallyTagged handles out-of-order tag field at end of object" $ do
      let opts = defaultOptions { sumEncoding = InternallyTagged "type" "data", rejectUnknownFields = True }
          raw  = "{\"evY\":20,\"evX\":10,\"type\":\"EvMove\"}"
      assertEqual "out-of-order record tag"
        (Right (EvMove 10 20 Nothing))
        (decodeStream raw (genericDecodeJsonWith opts))
      let rawWrap = "{\"data\":99,\"type\":\"EvWrap\"}"
      assertEqual "out-of-order contents tag"
        (Right (EvWrap 99))
        (decodeStream rawWrap (genericDecodeJsonWith opts))

  , testCase "AdjacentlyTagged handles out-of-order tag after contents" $ do
      let opts = defaultOptions { sumEncoding = AdjacentlyTagged "t" "c", rejectUnknownFields = True }
          raw  = "{\"c\":{\"evX\":5,\"evY\":6,\"evLabel\":\"ok\"},\"t\":\"EvMove\"}"
      assertEqual "adjacent out-of-order"
        (Right (EvMove 5 6 (Just "ok")))
        (decodeStream raw (genericDecodeJsonWith opts))

  , testCase "Nested TaggedMaybe explicit 3-level distinction" $ do
      let v0, v1, v2, v3 :: TaggedMaybe (TaggedMaybe (TaggedMaybe Int64))
          v0 = TaggedMaybe Nothing
          v1 = TaggedMaybe (Just (TaggedMaybe Nothing))
          v2 = TaggedMaybe (Just (TaggedMaybe (Just (TaggedMaybe Nothing))))
          v3 = TaggedMaybe (Just (TaggedMaybe (Just (TaggedMaybe (Just 42)))))
      assertEqual "v0 bytes" "\"Nothing\"" (encode v0)
      assertEqual "v1 bytes" "{\"Just\":\"Nothing\"}" (encode v1)
      assertEqual "v2 bytes" "{\"Just\":{\"Just\":\"Nothing\"}}" (encode v2)
      assertEqual "v3 bytes" "{\"Just\":{\"Just\":{\"Just\":42}}}" (encode v3)
      assertEqual "v0 rt" (Right v0) (decode (encode v0))
      assertEqual "v1 rt" (Right v1) (decode (encode v1))
      assertEqual "v2 rt" (Right v2) (decode (encode v2))
      assertEqual "v3 rt" (Right v3) (decode (encode v3))

  , testCase "2-level PATCH Maybe (Maybe a) explicit absent vs null vs value" $ do
      assertEqual "absent" (Right (PatchTh Nothing Nothing Nothing)) (decode "{}")
      assertEqual "null"   (Right (PatchTh (Just Nothing) (Just Nothing) Nothing))
                           (decode "{\"name\":null,\"age\":null}")
      assertEqual "value"  (Right (PatchTh (Just (Just "hi")) (Just (Just 7)) (Just True)))
                           (decode "{\"name\":\"hi\",\"age\":7,\"tag\":true}")

  , testCase "70-field wide TH record (>62 tuple limit) round-trips cleanly" $ do
      let w = WideRec
                1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
                21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40
                41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60
                61 62 63 64 65 66 67 68 69 70
      assertEqual "wide70" (Right w) (decode @WideRec (encode w))

  , testCase "Bounded integer & unsigned overflow rejection" $ do
      assertBool "Int8 > 127"     (isLeft (decode @Int8 "128"))
      assertBool "Int8 < -128"    (isLeft (decode @Int8 "-129"))
      assertBool "Word8 < 0"      (isLeft (decode @Word8 "-1"))
      assertBool "Word8 > 255"    (isLeft (decode @Word8 "256"))
      assertBool "Word64 > max"   (isLeft (decode @Word64 "18446744073709551616"))
      assertBool "Word64 < 0"     (isLeft (decode @Word64 "-1"))
      assertBool "Natural < 0"    (isLeft (decode @Natural "-1"))
      assertBool "Float overflow" (isLeft (decode @Float "1e39"))
      assertBool "Char len 2"     (isLeft (decode @Char "\"ab\""))
      assertBool "NonEmpty []"    (isLeft (decode @(NonEmpty Int) "[]"))

  , testCase "TH derives all SumEncodings, rejectDuplicateKeys on tagged sums, unwrapUnaryRecords, phantom & HKD" $ do
      -- InternallyTagged, AdjacentlyTagged, TwoElemArray, Untagged TH round-trips
      mapM_ (\v -> assertEqual (show v) (Right v) (decode @ThEventInternal (encode v)))
        [ThIntPing, ThIntWrap 42, ThIntMove 1 2]
      mapM_ (\v -> assertEqual (show v) (Right v) (decode @ThEventAdjacent (encode v)))
        [ThAdjPing, ThAdjWrap 42, ThAdjMove 1 2]
      mapM_ (\v -> assertEqual (show v) (Right v) (decode @ThEventTwoElem (encode v)))
        [ThTwoPing, ThTwoWrap 42, ThTwoMove 1 2]
      mapM_ (\v -> assertEqual (show v) (Right v) (decode @ThEventUntagged (encode v)))
        [ThUntNull, ThUntInt 7, ThUntText "hi"]

      -- rejectDuplicateKeys honored on tagged sums (nullary & contents!) in BOTH TH and Generics
      let dupNullary = "{\"type\":\"Ping\",\"type\":\"Ping\"}"
          dupWrap    = "{\"type\":\"Wrap\",\"data\":1,\"data\":2}"
          intOpts    = defaultOptions
                         { constructorTagModifier = drop 5
                         , fieldLabelModifier     = stripPrefixLower 5
                         , sumEncoding            = InternallyTagged "type" "data"
                         , rejectDuplicateKeys    = True
                         }
      assertBool "TH tagged nullary dup rejected"
        (case decode @ThEventInternal dupNullary of { Left (DuplicateKey "type" _) -> True; _ -> False })
      assertBool "TH tagged contents dup rejected"
        (case decode @ThEventInternal dupWrap of { Left (DuplicateKey "data" _) -> True; _ -> False })
      assertBool "Generic tagged nullary dup rejected"
        (case decodeStream dupNullary (genericDecodeJsonWith @ThEventInternal intOpts) of { Left (DuplicateKey "type" _) -> True; _ -> False })
      assertBool "Generic tagged contents dup rejected"
        (case decodeStream dupWrap (genericDecodeJsonWith @ThEventInternal intOpts) of { Left (DuplicateKey "data" _) -> True; _ -> False })

      -- allNullaryToStringTag = False, unwrapUnaryRecords, newtype, empty, phantom, HKD
      assertEqual "allNullaryToStringTag=False" "{\"kind\":\"ThEwA\"}" (encode ThEwA)
      assertEqual "allNullaryToStringTag=False rt" (Right ThEwB) (decode @ThEnumWrapped (encode ThEwB))
      assertEqual "unwrapUnaryRecords" "99" (encode (ThUnaryUnwrapped 99))
      assertEqual "unwrapUnaryRecords rt" (Right (ThUnaryUnwrapped 99)) (decode @ThUnaryUnwrapped "99")
      assertEqual "newtype rt" (Right (ThNewtype 7)) (decode @ThNewtype (encode (ThNewtype 7)))
      assertBool  "empty data decode fails" (isLeft (decode @ThEmpty "null"))
      -- Phantom `Void` requires NO FromJson/ToJson instance on `a`!
      assertEqual "phantom rt" (Right (ThPhantom @Void 123)) (decode @(ThPhantom Void) (encode (ThPhantom @Void 123)))
      -- HKD `f = Maybe` and `f = []`
      assertEqual "HKD Maybe" (Right (ThHkd (Just (5 :: Int64)))) (decode (encode (ThHkd (Just (5 :: Int64)))))
      assertEqual "HKD List"  (Right (ThHkd [1, 2 :: Int64]))      (decode (encode (ThHkd [1, 2 :: Int64])))

  , testCase "camelToSnake handles acronyms, digits, and existing underscores cleanly" $ do
      assertEqual "camel"       "retweet_count" (camelToSnake "retweetCount")
      assertEqual "acronym mid" "user_http_url" (camelToSnake "userHTTPUrl")
      assertEqual "acronym pre" "html_parser"   (camelToSnake "HTMLParser")
      assertEqual "acronym end" "get_id"        (camelToSnake "getID")
      assertEqual "all caps"    "id"            (camelToSnake "ID")
      assertEqual "digit trans" "v2_api"        (camelToSnake "v2Api")
      assertEqual "snake"       "already_snake" (camelToSnake "already_snake")
      assertEqual "no dup _"    "user_id"       (camelToSnake "user_Id")
  ]
  where
    isLeft Left{}  = True
    isLeft Right{} = False

genericsAndTypesTests :: TestTree
genericsAndTypesTests = testGroup "GHC.Generics, Generically, Nested Maybe & Standard Types"
  [ unitEdgeCaseTests
  , testProperty "all GHC.Generics shapes (Generically) + TH parity" prop_generics_all_shapes
  , testProperty "all 5 SumEncoding strategies round-trip"           prop_all_sum_encodings
  , testProperty "nested Maybe (2-level PATCH + arbitrary TaggedMaybe)" prop_nested_maybe
  , testProperty "all standard Haskell types round-trip"             prop_standard_types_roundtrip
  ]
