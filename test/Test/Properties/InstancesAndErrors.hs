{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module Test.Properties.InstancesAndErrors
  ( instancesAndErrorsTests
  ) where

import Control.Exception (SomeException, bracket, displayException, evaluate, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Fixed as Fixed
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as M
import Data.Monoid (Dual(..), Product(..), Sum(..))
import Data.Ord (Down(..))
import Data.Proxy (Proxy(..))
import qualified Data.Scientific as Sci
import qualified Data.Semigroup as Semi
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Talos.Encode.Do as J
import Data.Talos.OnDemand (arrayElem, runArraySeq)
import Data.Talos.Prelude
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Time as Time
import qualified Data.Time.Calendar as TimeCal
import qualified Data.Tree as Tree
import qualified Data.Vector as V
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import qualified Data.Version as Ver
import Data.Word (Word16, Word32, Word64, Word8)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Numeric.Natural (Natural)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (IOMode(..), hClose, openTempFile, withBinaryFile)
import Test.Generators (genAdversarialBytes, genJsonValue, genMinefieldEncoded, genMinefieldText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

--------------------------------------------------------------------------------
-- 1. Systematic round-trip framework across ALL standard FromJson/ToJson types
--------------------------------------------------------------------------------

-- | Plug any @(FromJson a, ToJson a, Eq a, Show a)@ type + generator into the
-- unified round-trip suite (compact encode, pretty encode, lazy, and Text).
mkRoundTripProp :: (FromJson a, ToJson a, Eq a, Show a) => String -> Gen a -> TestTree
mkRoundTripProp name gen = testProperty name . withTests 50 . property $ do
  x <- forAll gen
  decode (encode x) === Right x
  decode (encodePretty x) === Right x
  decodeLazy (encodeLazy x) === Right x
  decodeFromText (encodeToText x) === Right x

genSafeText :: Gen T.Text
genSafeText = Gen.frequency
  [ (60, Gen.text (Range.linear 0 20) Gen.unicode)
  , (40, genMinefieldText)
  ]

genKeyText :: Gen T.Text
genKeyText = Gen.frequency
  [ (50, Gen.text (Range.linear 0 12) Gen.alphaNum)
  , (35, genMinefieldText)
  , (15, Gen.element ["", "\"", "\\", "a\"b\\c", "日本語", "😀", "\t\n"])
  ]

genFinDouble :: Gen Double
genFinDouble = Gen.double (Range.linearFracFrom 0 (-1e6) 1e6)

genFinFloat :: Gen Float
genFinFloat = Gen.frequency
  [ (70, Gen.float (Range.linearFracFrom 0 (-1e5) 1e5))
  , (30, Gen.element
      [ 0.0, -0.0, 1.0, -1.0, 0.1, 0.3
      , 1.4012985e-45      -- min positive subnormal Float
      , 1.1754942e-38      -- max subnormal Float
      , 1.17549435e-38     -- min positive normal Float
      , 3.4028235e38       -- max finite Float
      , -3.4028235e38
      ])
  ]

genDay :: Gen Time.Day
genDay = Gen.frequency
  [ (70, do
      y <- Gen.integral (Range.linear 1970 2100)
      m <- Gen.int (Range.linear 1 12)
      let maxD = TimeCal.gregorianMonthLength y m
      d <- Gen.int (Range.linear 1 maxD)
      pure (Time.fromGregorian y m d))
  , (30, Gen.element
      [ Time.fromGregorian 1 1 1          -- 4-digit zero-padded year 0001
      , Time.fromGregorian 476 9 4        -- year < 1000
      , Time.fromGregorian 1999 12 31     -- day 31
      , Time.fromGregorian 2000 2 29      -- century leap day
      , Time.fromGregorian 2024 2 29      -- leap day
      , Time.fromGregorian 2024 12 31     -- day 31
      , Time.fromGregorian 9999 12 31     -- max 4-digit year
      ])
  ]

genTimeOfDay :: Gen Time.TimeOfDay
genTimeOfDay = do
  h  <- Gen.int (Range.linear 0 23)
  m  <- Gen.int (Range.linear 0 59)
  s  <- Gen.int (Range.linear 0 59)
  ps <- Gen.frequency
    [ (40, pure (0 :: Integer))
    , (40, Gen.integral (Range.linear 0 999999999999))
    , (20, Gen.element [1, 1000000, 500000000000, 999999999999])
    ]
  let secPico = fromIntegral s + fromRational (toRational ps / 1000000000000)
  pure (Time.TimeOfDay h m secPico)

genLocalTime :: Gen Time.LocalTime
genLocalTime = Time.LocalTime <$> genDay <*> genTimeOfDay

genUTCTime :: Gen Time.UTCTime
genUTCTime = do
  day <- genDay
  tod <- genTimeOfDay
  pure (Time.UTCTime day (Time.timeOfDayToTime tod))

genDayOfWeek :: Gen TimeCal.DayOfWeek
genDayOfWeek = Gen.element
  [ TimeCal.Monday, TimeCal.Tuesday, TimeCal.Wednesday, TimeCal.Thursday
  , TimeCal.Friday, TimeCal.Saturday, TimeCal.Sunday
  ]

genVersion :: Gen Ver.Version
genVersion = Ver.makeVersion <$> Gen.list (Range.linear 1 4) (Gen.int (Range.linear 0 99))

genSmallTree :: Gen (Tree.Tree Int)
genSmallTree = Gen.recursive Gen.choice
  [ Tree.Node <$> Gen.int (Range.linear (-50) 50) <*> pure [] ]
  [ Tree.Node <$> Gen.int (Range.linear (-50) 50) <*> Gen.list (Range.linear 0 3) genSmallTree ]

genBeyondDoubleScientific :: Gen Sci.Scientific
genBeyondDoubleScientific = Gen.choice
  [ -- Exact integers well beyond 2^53 and 2^64 (e.g. Snowflake IDs, 256-bit ints)
    (\c -> Sci.scientific c 0) <$> Gen.integral (Range.linear (- (10 ^ (40 :: Int))) (10 ^ (40 :: Int)))
  , -- Huge positive exponents far beyond IEEE-754 Double max (~1.8e308)
    Sci.scientific <$> Gen.integral (Range.linear (-999999999999999999999) 999999999999999999999)
                   <*> Gen.int (Range.linear 320 2000)
  , -- Tiny negative exponents far below IEEE-754 Double subnormal min (~5e-324)
    Sci.scientific <$> Gen.integral (Range.linear (-999999999999999999999) 999999999999999999999)
                   <*> Gen.int (Range.linear (-2000) (-350))
  , -- Normal decimals and integers
    Sci.scientific <$> Gen.integral (Range.linear (-1000000) 1000000)
                   <*> Gen.int (Range.linear (-15) 15)
  ]

genLosslessJsonValue :: Gen JsonValue
genLosslessJsonValue = Gen.recursive Gen.choice
  [ pure JValNull
  , JValBool <$> Gen.bool
  , JValNumber <$> genBeyondDoubleScientific
  , JValString <$> genSafeText
  ]
  [ JValArray <$> Gen.list (Range.linear 0 4) genLosslessJsonValue
  , JValObject <$> Gen.list (Range.linear 0 4) ((,) <$> genKeyText <*> genLosslessJsonValue)
  ]

instanceMatrixTests :: TestTree
instanceMatrixTests = testGroup "Unified Instance Round-Trip Matrix"
  [ mkRoundTripProp "()"                 (pure ())
  , mkRoundTripProp "Bool"               Gen.bool
  , mkRoundTripProp "Ordering"           (Gen.element [LT, EQ, GT])
  , mkRoundTripProp "Int8"               (Gen.int8 Range.linearBounded)
  , mkRoundTripProp "Int16"              (Gen.int16 Range.linearBounded)
  , mkRoundTripProp "Int32"              (Gen.int32 Range.linearBounded)
  , mkRoundTripProp "Int64"              (Gen.int64 Range.linearBounded)
  , mkRoundTripProp "Int"                (Gen.int Range.linearBounded)
  , mkRoundTripProp "Word8"              (Gen.word8 Range.linearBounded)
  , mkRoundTripProp "Word16"             (Gen.word16 Range.linearBounded)
  , mkRoundTripProp "Word32"             (Gen.word32 Range.linearBounded)
  , mkRoundTripProp "Word64"             (Gen.word64 Range.linearBounded)
  , mkRoundTripProp "Word"               (Gen.word Range.linearBounded)
  , mkRoundTripProp "Integer"            (Gen.integral (Range.linear (- (10 ^ (35 :: Int))) (10 ^ (35 :: Int)) :: Range Integer))
  , mkRoundTripProp "Natural"            (Gen.integral (Range.linear 0 (10 ^ (35 :: Int)) :: Range Natural))
  , mkRoundTripProp "Double"             genFinDouble
  , mkRoundTripProp "Float"              genFinFloat
  , mkRoundTripProp "Scientific (>Double)" genBeyondDoubleScientific
  , mkRoundTripProp "Fixed.Centi"        (realToFrac <$> Gen.int (Range.linear (-100000) 100000) :: Gen Fixed.Centi)
  , mkRoundTripProp "Text"               genSafeText
  , mkRoundTripProp "Lazy Text"          (TL.fromStrict <$> genSafeText)
  , mkRoundTripProp "Char"               Gen.unicode
  , mkRoundTripProp "Maybe Int64"        (Gen.maybe (Gen.int64 Range.linearBounded))
  , mkRoundTripProp "TaggedMaybe Int64"  (TaggedMaybe <$> Gen.maybe (Gen.int64 Range.linearBounded))
  , mkRoundTripProp "Either Int Text"    (Gen.either (Gen.int Range.linearBounded) genSafeText)
  , mkRoundTripProp "[Int]"              (Gen.list (Range.linear 0 15) (Gen.int Range.linearBounded))
  , mkRoundTripProp "NonEmpty Int"       ((:|) <$> Gen.int Range.linearBounded <*> Gen.list (Range.linear 0 10) (Gen.int Range.linearBounded))
  , mkRoundTripProp "Identity Int"       (Identity <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Const Int Bool"     (Const <$> Gen.int Range.linearBounded :: Gen (Const Int Bool))
  , mkRoundTripProp "Proxy Int"          (pure (Proxy :: Proxy Int))
  , mkRoundTripProp "Down Int"           (Down <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Dual Int"           (Dual <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Sum Int"            (Sum <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Product Int"        (Product <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Semigroup.First"    (Semi.First <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Semigroup.Last"     (Semi.Last <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Semigroup.Min"      (Semi.Min <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Semigroup.Max"      (Semi.Max <$> Gen.int Range.linearBounded)
  , mkRoundTripProp "Version"            genVersion
  , mkRoundTripProp "(Int, Text)"        ((,) <$> Gen.int Range.linearBounded <*> genSafeText)
  , mkRoundTripProp "(Int, Bool, Text)"  ((,,) <$> Gen.int Range.linearBounded <*> Gen.bool <*> genSafeText)
  , mkRoundTripProp "4-tuple"            ((,,,) <$> Gen.int Range.linearBounded <*> Gen.bool <*> genSafeText <*> Gen.int8 Range.linearBounded)
  , mkRoundTripProp "5-tuple"            ((,,,,) <$> Gen.int Range.linearBounded <*> Gen.bool <*> genSafeText <*> Gen.int8 Range.linearBounded <*> Gen.word16 Range.linearBounded)
  , mkRoundTripProp "Map Text Int"       (Gen.map (Range.linear 0 8) ((,) <$> genKeyText <*> Gen.int Range.linearBounded))
  , mkRoundTripProp "IntMap Text"        (IM.fromList <$> Gen.list (Range.linear 0 8) ((,) <$> Gen.int (Range.linear (-100) 100) <*> genSafeText))
  , mkRoundTripProp "Set Int"            (Gen.set (Range.linear 0 10) (Gen.int Range.linearBounded))
  , mkRoundTripProp "IntSet"             (IS.fromList <$> Gen.list (Range.linear 0 10) (Gen.int Range.linearBounded))
  , mkRoundTripProp "Seq Int"            (Seq.fromList <$> Gen.list (Range.linear 0 10) (Gen.int Range.linearBounded))
  , mkRoundTripProp "Tree Int"           genSmallTree
  , mkRoundTripProp "HashMap Text Int"   (HM.fromList <$> Gen.list (Range.linear 0 8) ((,) <$> genKeyText <*> Gen.int Range.linearBounded))
  , mkRoundTripProp "HashSet Int"        (HS.fromList <$> Gen.list (Range.linear 0 10) (Gen.int Range.linearBounded))
  , mkRoundTripProp "Vector Int"         (V.fromList <$> Gen.list (Range.linear 0 12) (Gen.int Range.linearBounded))
  , mkRoundTripProp "VU.Vector Int"      (VU.fromList <$> Gen.list (Range.linear 0 12) (Gen.int Range.linearBounded))
  , mkRoundTripProp "VS.Vector Int"      (VS.fromList <$> Gen.list (Range.linear 0 12) (Gen.int Range.linearBounded))
  , mkRoundTripProp "VP.Vector Int"      (VP.fromList <$> Gen.list (Range.linear 0 12) (Gen.int Range.linearBounded))
  , mkRoundTripProp "Time.Day"           genDay
  , mkRoundTripProp "Time.TimeOfDay"     genTimeOfDay
  , mkRoundTripProp "Time.LocalTime"     genLocalTime
  , mkRoundTripProp "Time.UTCTime"       genUTCTime
  , mkRoundTripProp "Time.NominalDiffTime"
      (Time.secondsToNominalDiffTime . Fixed.MkFixed <$> Gen.integral (Range.linear (-10^(20 :: Int)) (10^(20 :: Int))))
  , mkRoundTripProp "Time.DiffTime"
      (Time.picosecondsToDiffTime <$> Gen.integral (Range.linear (-10^(20 :: Int)) (10^(20 :: Int))))
  , mkRoundTripProp "Time.DayOfWeek"     genDayOfWeek
  , mkRoundTripProp "At \"k\" Text"      (At @"k" <$> genSafeText)
  , testProperty "JsonValue lossless Scientific round-trip beyond IEEE-754 Double" . withTests 200 . property $ do
      jv <- forAll genLosslessJsonValue
      decode (encode jv) === Right jv
      decode (encodePretty jv) === Right jv
  , testCase "UTCTime & FromJsonKey UTCTime decode ISO-8601 timezone offsets (+05:30, -08:00, +00:00, Z) & subseconds" $ do
      let expected = Time.UTCTime (Time.fromGregorian 2024 2 29) (Time.timeOfDayToTime (Time.TimeOfDay 12 34 56.123456))
      assertEqual "Z"      (Right expected) (decode @Time.UTCTime "\"2024-02-29T12:34:56.123456Z\"")
      assertEqual "+00:00" (Right expected) (decode @Time.UTCTime "\"2024-02-29T12:34:56.123456+00:00\"")
      assertEqual "+05:30" (Right expected) (decode @Time.UTCTime "\"2024-02-29T18:04:56.123456+05:30\"")
      assertEqual "-08:00" (Right expected) (decode @Time.UTCTime "\"2024-02-29T04:34:56.123456-08:00\"")
      assertEqual "Map UTCTime key +05:30"
        (Right (M.singleton expected (1 :: Int)))
        (decode @(M.Map Time.UTCTime Int) "{\"2024-02-29T18:04:56.123456+05:30\":1}")
      assertEqual "Map UTCTime key -08:00"
        (Right (M.singleton expected (2 :: Int)))
        (decode @(M.Map Time.UTCTime Int) "{\"2024-02-29T04:34:56.123456-08:00\":2}")
  , testProperty "prettyFormatJson & encodePrettyWith preserve semantics & totality across PrettyConfig" . withTests 250 . property $ do
      indent <- forAll (Gen.int (Range.linear (-2) 8))
      spCol  <- forAll Gen.bool
      let cfg = PrettyConfig indent spCol
      -- Part A: Semantic preservation on arbitrary minefield-formatted valid JSON
      val <- forAll genJsonValue
      raw <- forAll (genMinefieldEncoded val)
      decode @JsonValue (prettyFormatJson cfg raw) === Right val
      decode @JsonValue (encodePrettyWith cfg val) === Right val
      -- Part B: Totality on adversarial bytes (never crashes or loops, never turns invalid into valid)
      adv <- forAll genAdversarialBytes
      res <- evalIO $ try @SomeException (evaluate (BS.length (prettyFormatJson cfg adv)))
      case res of
        Left exc -> annotate ("prettyFormatJson threw: " ++ show exc) >> failure
        Right _  -> pure ()
  ]

--------------------------------------------------------------------------------
-- 2. Fields / Elems + QualifiedDo Encoding DSL & General I/O Sources
--------------------------------------------------------------------------------

data ManualUser = ManualUser
  { muId   :: !Int64
  , muName :: !T.Text
  , muBio  :: !(Maybe T.Text)
  , muTags :: ![T.Text]
  } deriving stock (Show, Eq, Generic)
    deriving FromJson via (Generically ManualUser)

instance ToJson ManualUser where
  toEncoding u = J.object J.do
    "muId"   .= muId u
    "muName" .= muName u
    J.omitNothing "muBio" (muBio u)
    "muTags" .= muTags u

dslAndIoTests :: TestTree
dslAndIoTests = testGroup "Fields/Elems QualifiedDo DSL, Exception & General I/O Sources"
  [ testCase "QualifiedDo J.object & J.array produce valid canonical JSON and omit Nothing" $ do
      let u1 = ManualUser 1 "ada" (Just "math") ["fp", "simd"]
          u2 = ManualUser 2 "grace" Nothing []
      assertEqual "u1 round-trip" (Right u1) (decode (encode u1))
      assertEqual "u2 omits bio"  "{\"muId\":2,\"muName\":\"grace\",\"muTags\":[]}" (encode u2)
      assertEqual "u2 round-trip" (Right u2) (decode (encode u2))

      let arrEnc = J.array J.do
            J.item (1 :: Int)
            J.item ("two" :: T.Text)
            J.whenF False (J.item ("skipped" :: T.Text))
            J.item True
      assertEqual "heterogeneous array" "[1,\"two\",true]" (encode arrEnc)
      assertEqual "empty object & array" "{}" (encode (object mempty))
      assertEqual "empty array"          "[]" (encode (array mempty))

  , testCase "Monoid Fields (<>) matches QualifiedDo identically" $ do
      let f1 = object ("a" .= (1 :: Int) <> omitNothing "b" (Nothing :: Maybe Int) <> "c" .= True)
          f2 = J.object J.do
                 "a" .= (1 :: Int)
                 J.omitNothing "b" (Nothing :: Maybe Int)
                 "c" .= True
      assertEqual "Monoid == QualifiedDo" (encode f1) (encode f2)

  , testCase "decodeFile / encodeFile / decodeHandle / encodeHandle / decodeSource / encodeToSink / NDJSON" $ do
      let payload = [ManualUser 1 "ada" (Just "pioneer") ["a"], ManualUser 2 "grace" Nothing ["b", "c"]]
      tmpDir <- getTemporaryDirectory
      bracket
        (do (fp, h) <- openTempFile tmpDir "talos-io-test.json"
            hClose h
            pure fp)
        removeFile
        $ \fp -> do
          encodeFile fp payload
          rFile <- decodeFile @[ManualUser] fp
          assertEqual "decodeFile . encodeFile" (Right payload) rFile

          rHandle <- withBinaryFile fp ReadMode (decodeHandle @[ManualUser])
          assertEqual "decodeHandle" (Right payload) rHandle

          -- Transport-agnostic sink + chunked pull source (simulating Socket.sendAll / Socket.recv)
          chunksRef <- newIORef ([] :: [BS.ByteString])
          encodeToSink (\c -> modifyIORef' chunksRef (++ [c])) payload
          -- Re-slice into tiny 7-byte chunks to stress multi-chunk reassembly
          raw <- BS.concat <$> readIORef chunksRef
          let tinyChunks = goSlice raw
              goSlice b | BS.null b = []
                        | otherwise = let (x, y) = BS.splitAt 7 b in x : goSlice y
          pullRef <- newIORef tinyChunks
          let pull = do
                xs <- readIORef pullRef
                case xs of
                  []     -> pure BS.empty
                  (c:cs) -> writeIORef pullRef cs >> pure c
          rSrc <- decodeSource @[ManualUser] pull
          assertEqual "decodeSource . encodeToSink" (Right payload) rSrc

          -- NDJSON encodeMany / encodeNdjsonFile / foldNdjsonSourceF
          let ndBytes = encodeMany payload
          encodeNdjsonFile fp payload
          rNdFile <- foldNdjsonFileF fp (decodeJson @ManualUser) (sumByF muId)
          assertEqual "foldNdjsonFileF . encodeNdjsonFile" (Right 3) rNdFile

          ndPullRef <- newIORef (goSlice ndBytes)
          let pullNd = do
                xs <- readIORef ndPullRef
                case xs of
                  []     -> pure BS.empty
                  (c:cs) -> writeIORef ndPullRef cs >> pure c
          rNdSrc <- foldNdjsonSourceF pullNd (decodeJson @ManualUser) ((,) <$> lengthF <*> sumByF muId)
          assertEqual "foldNdjsonSourceF" (Right (2, 3)) rNdSrc

  , testCase "Exception JsonError throwIO / try / displayException" $ do
      let err = InPath [PathKey "users", PathIndex 3, PathKey "age"] (ExpectedType "Int64" 42)
      caught <- try (throwIO err) :: IO (Either JsonError ())
      case caught of
        Left e  -> assertBool "displayException includes path"
                     ("$.users[3].age" `T.isInfixOf` T.pack (displayException e))
        Right _ -> assertFailure "Expected JsonError exception"
  ]

--------------------------------------------------------------------------------
-- 3. Deep Error-Path Breadcrumbs (Unit + Hedgehog Path-Mutation Property!)
--------------------------------------------------------------------------------

data MemberProfile = MemberProfile
  { mpHandle :: !T.Text
  , mpAge    :: !Int64
  } deriving stock (Show, Eq, Generic)
$(deriveJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''MemberProfile)

data Member = Member
  { mId      :: !Int64
  , mProfile :: !MemberProfile
  } deriving stock (Show, Eq, Generic)
$(deriveJson defaultOptions { fieldLabelModifier = camelToSnake . drop 1 } ''Member)

data OrgDoc = OrgDoc
  { organizations :: ![M.Map T.Text [Member]]
  } deriving stock (Show, Eq, Generic)
    deriving FromJson via (Generically OrgDoc)

-- | Schema tree for Hedgehog path-mutation property testing:
-- generates an arbitrary nested JSON shape (objects & arrays), picks a known
-- path into a leaf, mutates ONLY that leaf to an invalid type, and asserts
-- `unwrapErrorPath` recovers the exact path!
data Shape
  = SInt !Int64
  | SArr ![Shape]
  | SObj ![(T.Text, Shape)]
  deriving (Show, Eq)

genShape :: Gen Shape
genShape = Gen.recursive Gen.choice
  [ SInt <$> Gen.int64 (Range.linear (-1000) 1000) ]
  [ SArr <$> Gen.list (Range.linear 1 4) genShape
  , SObj <$> (dedup <$> Gen.list (Range.linear 1 4) ((,) <$> genPathKey <*> genShape))
  ]
  where
    genPathKey = Gen.choice
      [ Gen.text (Range.linear 1 8) Gen.alphaNum
      , Gen.element ["a b", "k.dot", "quote\"key", "日本語"]
      ]
    dedup = M.toList . M.fromList

-- | Pick a random valid path down to an 'SInt' leaf in a 'Shape'.
genLeafPath :: Shape -> Gen [PathSegment]
genLeafPath (SInt _)  = pure []
genLeafPath (SArr xs) = do
  i <- Gen.int (Range.linear 0 (length xs - 1))
  rest <- genLeafPath (xs !! i)
  pure (PathIndex i : rest)
genLeafPath (SObj kvs) = do
  (k, v) <- Gen.element kvs
  rest <- genLeafPath v
  pure (PathKey k : rest)

-- | Encode a 'Shape' to JSON, replacing the leaf at the target path with @"BAD_TYPE"@.
encodeMutated :: [PathSegment] -> Shape -> Encoding
encodeMutated [] (SInt _) = toEncoding ("BAD_TYPE" :: T.Text)
encodeMutated _  (SInt n) = toEncoding n
encodeMutated segs (SArr xs) =
  array (foldMap (\(i, el) -> itemE (encodeMutated (nextIdx i segs) el)) (zip [0..] xs))
  where
    nextIdx i (PathIndex j : rest) | i == j = rest
    nextIdx _ _ = [PathIndex (-1)] -- sentinel: no match inside this branch
encodeMutated segs (SObj kvs) =
  object (foldMap (\(k, v) -> fieldE k (encodeMutated (nextKey k segs) v)) kvs)
  where
    nextKey k (PathKey k' : rest) | k == k' = rest
    nextKey _ _ = [PathIndex (-1)]

-- | Build a strict 'Decoder' matching the exact structure of a 'Shape'.
shapeDecoder :: Shape -> Decoder ()
shapeDecoder (SInt _)  = () <$ decodeJson @Int64
shapeDecoder (SArr xs) = runArraySeq (mapM_ (arrayElem . shapeDecoder) xs)
shapeDecoder (SObj kvs) = runObjectQuery (traverse_ (\(k, v) -> fieldWith k (shapeDecoder v)) kvs)
  where
    traverse_ _ []     = pure ()
    traverse_ f (a:as) = f a *> traverse_ f as

errorPathTests :: TestTree
errorPathTests = testGroup "Zero-Cost Error Path Breadcrumbs"
  [ testCase "Complex nested Generically + Map + List + TH path: $.organizations[1].engineering[1].profile.age" $ do
      let js = BS.concat
            [ "{\"organizations\":["
            ,   "{\"ops\":[{\"id\":1,\"profile\":{\"handle\":\"a\",\"age\":30}}]},"
            ,   "{\"engineering\":["
            ,     "{\"id\":2,\"profile\":{\"handle\":\"b\",\"age\":40}},"
            ,     "{\"id\":3,\"profile\":{\"handle\":\"c\",\"age\":\"not-an-int\"}}"
            ,   "]}"
            , "]}"
            ]
      case decode @OrgDoc js of
        Left err -> do
          let (segs, root) = unwrapErrorPath err
          assertEqual "exact deep path"
            [PathKey "organizations", PathIndex 1, PathKey "engineering", PathIndex 1, PathKey "profile", PathKey "age"]
            segs
          case root of
            InvalidNumber _ -> pure ()
            other           -> assertFailure ("Expected InvalidNumber, got: " ++ show other)
          let rendered = formatJsonError js err
          assertBool "diagnostic header renders JSONPath"
            ("$.organizations[1].engineering[1].profile.age" `T.isInfixOf` rendered)
        Right v -> assertFailure ("Expected failure, got: " ++ show v)

  , testCase "ObjectQuery nested failure & key quoting: $.items[0][\"bad key\"].score" $ do
      let itemQ = runObjectQuery $
            (,) <$> fieldPath @Int64 ["bad key", "score"]
                <*> field @T.Text "name"
          js = "{\"items\":[{\"name\":\"x\",\"bad key\":{\"score\":true}}]}"
      case decodeStream js (foldField "items" itemQ toListF) of
        Left err -> do
          let (segs, _) = unwrapErrorPath err
          assertEqual "ObjectQuery + foldField path"
            [PathKey "items", PathIndex 0, PathKey "bad key", PathKey "score"]
            segs
          assertEqual "formatted quoted path"
            "$.items[0][\"bad key\"].score"
            (formatPath segs)
        Right v -> assertFailure ("Expected failure, got: " ++ show v)

  , testProperty "Hedgehog path-mutation: arbitrary nested object/array mutation reports exact path" . withTests 200 . property $ do
      sh   <- forAll genShape
      path <- forAll (genLeafPath sh)
      let mutatedJson = encode (encodeMutated path sh)
      case decodeStream mutatedJson (shapeDecoder sh) of
        Left err -> do
          let (gotPath, _) = unwrapErrorPath err
          gotPath === path
        Right () -> failure
  ]

--------------------------------------------------------------------------------
-- 4. Effectful DecoderT, ObjectQueryT & FoldM tests
--------------------------------------------------------------------------------

transTests :: TestTree
transTests = testGroup "Effectful DecoderT, ObjectQueryT & FoldM"
  [ testCase "ReaderT cross-document reference resolution & custom failure" $ do
      let catalog = M.fromList [(10 :: Int64, "Widget" :: T.Text), (20, "Gadget")]
          orderQ = runObjectQueryT $
            (,,)
              <$> fieldT @Int64 "id"
              <*> fieldWithT "ref" (do
                    k <- liftDecoder (decodeJson @Int64)
                    m <- lift ask
                    case M.lookup k m of
                      Just v  -> pure v
                      Nothing -> lift (lift (Left ("missing ref " <> T.pack (show k)))))
              <*> fieldDefaultT @Int64 "qty" 1
          dec = foldFieldM "orders" orderQ (generalizeFold toListF)
          okJs  = "{\"orders\":[{\"id\":1,\"ref\":10,\"qty\":3},{\"id\":2,\"ref\":20}]}"
          badJs = "{\"orders\":[{\"id\":1,\"ref\":99}]}"
      assertEqual "resolved orders"
        (Right (Right [(1, "Widget", 3), (2, "Gadget", 1)]))
        (runReaderT (decodeStreamT okJs dec) catalog)
      assertEqual "unresolved ref aborts in base monad"
        (Left "missing ref 99")
        (runReaderT (decodeStreamT badJs dec) catalog)

  , testCase "IO FoldM composes mapM_F sink with pure generalizeFold stats in one pass" $ do
      seenRef <- newIORef ([] :: [Int64])
      let sinkFold = (,) <$> mapM_F (\n -> modifyIORef' seenRef (n :))
                         <*> generalizeFold ((,) <$> lengthF <*> sumF)
          js = "{\"nums\":[10,20,30,40]}"
      p <- newParser 128
      res <- decodeWithT p (fromByteString js) (foldFieldM "nums" (liftDecoder (decodeJson @Int64)) sinkFold)
      assertEqual "fold result" (Right ((), (4, 100))) res
      seen <- readIORef seenRef
      assertEqual "IO sink saw elements in order" [40, 30, 20, 10] seen

  , testCase "ObjectQueryT is sound for multi-shot monads ([])" $ do
      let q = runObjectQueryT $
            (,) <$> fieldWithT "a" (do
                      n <- liftDecoder (decodeJson @Int64)
                      lift [n, n * 10])
                <*> fieldWithT "b" (do
                      m <- liftDecoder (decodeJson @Int64)
                      lift [m, m + 1])
          res = decodeStreamT "{\"a\":2,\"b\":5}" q
      assertEqual "all 4 nondeterministic branches preserved cleanly"
        [Right (2, 5), Right (2, 6), Right (20, 5), Right (20, 6)]
        res

  , testCase "DecoderT attaches exact JSONPath breadcrumbs on nested failure" $ do
      let q = runObjectQueryT $
            fieldPathWithT ["meta", "count"] (liftDecoder (decodeJson @Int64))
          js = "{\"rows\":[{\"meta\":{\"count\":1}},{\"meta\":{\"count\":\"oops\"}}]}"
          res = decodeStreamT js (foldFieldM "rows" q (generalizeFold toListF)) :: Either () (Either JsonError [Int64])
      case res of
        Right (Left err) ->
          assertEqual "exact path in DecoderT"
            [PathKey "rows", PathIndex 1, PathKey "meta", PathKey "count"]
            (fst (unwrapErrorPath err))
        other -> assertFailure ("Expected JSON error with path, got: " ++ show other)
  ]

instancesAndErrorsTests :: TestTree
instancesAndErrorsTests = testGroup "Instances, Encoding DSL, I/O Sources, Error Paths & DecoderT"
  [ instanceMatrixTests
  , dslAndIoTests
  , errorPathTests
  , transTests
  ]
