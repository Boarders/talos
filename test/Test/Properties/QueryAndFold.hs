{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Properties.QueryAndFold
  ( queryAndFoldTests
  ) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Data.Functor.Identity (Identity(..))
import Data.Int (Int64)
import Data.Monoid (Sum(..))
import Data.Talos
import qualified Data.Text as T
import GHC.Generics (Generic, Generically(..))
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Generators (genEncodedString, genMinefieldText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

--------------------------------------------------------------------------------
-- Test record schemas for type-level path projections
--------------------------------------------------------------------------------

data ProjectedTweet = ProjectedTweet
  { retweet_count :: !Int64
  , user          :: !(At "screen_name" T.Text)
  , meta          :: !(AtOpt "source" T.Text)
  , tags          :: !(AtIndex 1 T.Text)
  } deriving stock (Show, Eq, Generic)
    deriving FromJson via (Generically ProjectedTweet)

data DeepProfile = DeepProfile
  { deepName :: !(AtPath '["a", "b", "c"] T.Text)
  } deriving stock (Show, Eq, Generic)
    deriving FromJson via (Generically DeepProfile)

data FlatRecord = FlatRecord
  { frUid        :: !Int64
  , frScreenName :: !T.Text
  , frNickname   :: !(Maybe T.Text)
  , frRole       :: !T.Text
  , frCount      :: !Int64
  } deriving stock (Show, Eq)

data ItemRec = ItemRec
  { irId    :: !Int64
  , irScore :: !Double
  , irTag   :: !(Maybe T.Text)
  } deriving stock (Show, Eq, Generic)
    deriving (FromJson, ToJson) via (Generically ItemRec)

decBS :: BS.ByteString -> Decoder a -> Either JsonError a
decBS = decodeStream

--------------------------------------------------------------------------------
-- 1. Type-level path projections (At, AtOpt, AtPath, AtIndex)
--------------------------------------------------------------------------------

typeProjectionTests :: TestTree
typeProjectionTests = testGroup "Type-level Path Projections (At / AtOpt / AtPath / AtIndex)"
  [ testCase "At, AtOpt (present), AtIndex inside Generically record" $ do
      let js = "{\"extra\":[1,2,3],\"retweet_count\":42,\"user\":{\"id\":1,\"screen_name\":\"alice\",\"bio\":\"hi\"},\"meta\":{\"source\":\"web\",\"ver\":2},\"tags\":[\"first\",\"second\",\"third\"]}"
      assertEqual "decoded"
        (Right (ProjectedTweet 42 (At "alice") (AtOpt (Just "web")) (AtIndex "second")))
        (decode @ProjectedTweet js)

  , testCase "AtOpt handles absent key and explicit null" $ do
      let jsAbsent = "{\"retweet_count\":1,\"user\":{\"screen_name\":\"bob\"},\"meta\":{},\"tags\":[\"a\",\"b\"]}"
          jsNull   = "{\"retweet_count\":1,\"user\":{\"screen_name\":\"bob\"},\"meta\":{\"source\":null},\"tags\":[\"a\",\"b\"]}"
      assertEqual "absent"
        (Right (ProjectedTweet 1 (At "bob") (AtOpt Nothing) (AtIndex "b")))
        (decode @ProjectedTweet jsAbsent)
      assertEqual "null"
        (Right (ProjectedTweet 1 (At "bob") (AtOpt Nothing) (AtIndex "b")))
        (decode @ProjectedTweet jsNull)

  , testCase "At fails with MissingField when key absent; AtIndex fails with IndexOutOfBounds" $ do
      assertEqual "missing nested key"
        (Left (MissingField "screen_name"))
        (decode @(At "screen_name" T.Text) "{\"id\":1}")
      assertBool "index out of bounds"
        (isLeft (decode @(AtIndex 3 Int64) "[10,20,30]"))

  , testCase "AtPath descends arbitrary compile-time path & handles escaped keys" $ do
      let js = "{\"deepName\":{\"a\":{\"x\":1,\"b\":{\"c\":\"found\",\"y\":2}}}}"
      assertEqual "deep path"
        (Right (DeepProfile (AtPath "found")))
        (decode @DeepProfile js)
      assertEqual "escaped key"
        (Right (At "ok"))
        (decode @(At "a\"b" T.Text) "{\"a\\\"b\":\"ok\"}")
  ]

--------------------------------------------------------------------------------
-- 2. Applicative single-pass ObjectQuery
--------------------------------------------------------------------------------

objectQueryTests :: TestTree
objectQueryTests = testGroup "Applicative Single-Pass ObjectQuery"
  [ testCase "merges shared nested prefixes in one pass (user.id + user.screen_name + user.nick)" $ do
      let q = runObjectQuery $
            FlatRecord
              <$> fieldPath ["user", "id"]
              <*> fieldPath ["user", "screen_name"]
              <*> fieldOptPath ["user", "nick"]
              <*> fieldDefaultPath ["user", "role"] "member"
              <*> field "count"
          js = "{\"skip\":{\"big\":[1,2,3]},\"user\":{\"id\":99,\"extra\":true,\"screen_name\":\"ada\",\"nick\":\"lovelace\"},\"count\":7}"
      assertEqual "merged nested"
        (Right (FlatRecord 99 "ada" (Just "lovelace") "member" 7))
        (decBS js q)

  , testCase "nested combinator merges cleanly with sibling fieldPath" $ do
      let q = runObjectQuery $
            (,,)
              <$> nested "user" ((,) <$> field @Int64 "id" <*> field @T.Text "screen_name")
              <*> fieldPath @Int64 ["user", "followers"]
              <*> field @T.Text "text"
          js = "{\"user\":{\"id\":5,\"followers\":120,\"screen_name\":\"grace\"},\"text\":\"hello\"}"
      assertEqual "nested + fieldPath merged"
        (Right ((5, "grace"), 120, "hello"))
        (decBS js q)

  , testCase "optional nested paths survive missing or null enclosing object" $ do
      let q = runObjectQuery $
            (,)
              <$> fieldOptPath @T.Text ["retweeted", "user", "screen_name"]
              <*> fieldDefaultPath @Int64 ["retweeted", "count"] 0
      assertEqual "missing enclosing"
        (Right (Nothing, 0))
        (decBS "{}" q)
      assertEqual "null enclosing"
        (Right (Nothing, 0))
        (decBS "{\"retweeted\":null}" q)
      assertEqual "null mid enclosing"
        (Right (Nothing, 0))
        (decBS "{\"retweeted\":{\"user\":null}}" q)
      assertEqual "present"
        (Right (Just "neo", 12))
        (decBS "{\"retweeted\":{\"user\":{\"screen_name\":\"neo\"},\"count\":12}}" q)

  , testCase "required nested path rejects null enclosing object" $ do
      let q = runObjectQuery $ fieldPath @T.Text ["user", "screen_name"]
      assertBool "null required parent"
        (isLeft (decBS "{\"user\":null}" q))
      assertEqual "missing required leaf"
        (Left (MissingField "user.screen_name"))
        (decBS "{\"user\":{}}" q)

  , testCase "duplicate keys (last-write-wins), duplicate paths (QMulti), empty query, backtracking" $ do
      let qDup = runObjectQuery $ (,) <$> field @Int64 "a" <*> field @Int64 "a"
      assertEqual "QMulti same key twice"
        (Right (7, 7))
        (decBS "{\"a\":7}" qDup)
      assertEqual "duplicate JSON key last-write-wins"
        (Right (9, 9))
        (decBS "{\"a\":1,\"a\":9}" qDup)

      let qEmpty = runObjectQuery (pure ("ok" :: T.Text))
      assertEqual "empty query skips object"
        (Right "ok")
        (decBS "{\"x\":[1,2,3],\"y\":true}" qEmpty)

      -- Backtracking safety: tryOrElse retries fresh SmallMutableArray#
      let qA = runObjectQuery $ (,) <$> field @Int64 "a" <*> field @Int64 "b"
          qB = runObjectQuery $ (,) <$> field @Int64 "a" <*> field @Int64 "c"
      assertEqual "tryOrElse backtracking"
        (Right (1, 3))
        (decBS "{\"a\":1,\"c\":3}" (tryOrElse qA qB))

  , testCase "duplicate nested parent objects reset child slots (last-write-wins for ObjectQuery & ObjectQueryT)" $ do
      let qOpt = runObjectQuery $
            (,) <$> fieldOptPath @Int64 ["user", "id"]
                <*> fieldOptPath @T.Text ["user", "name"]
          qReq = runObjectQuery $
            (,) <$> fieldPath @Int64 ["user", "id"]
                <*> fieldPath @T.Text ["user", "name"]
          qOptT = runObjectQueryT $
            (,) <$> fieldOptPathT @Int64 ["user", "id"]
                <*> fieldOptPathT @T.Text ["user", "name"]
          qReqT = runObjectQueryT $
            (,) <$> fieldPathT @Int64 ["user", "id"]
                <*> fieldPathT @T.Text ["user", "name"]
          dupPartial = "{\"user\":{\"id\":1,\"name\":\"alice\"},\"user\":{\"id\":2}}"
          dupNull    = "{\"user\":{\"id\":1,\"name\":\"alice\"},\"user\":null}"
      -- Second "user" omits "name", so "name" MUST NOT leak from first "user"!
      assertEqual "ObjectQuery dup partial" (Right (Just 2, Nothing)) (decBS dupPartial qOpt)
      assertEqual "ObjectQuery dup null"    (Right (Nothing, Nothing)) (decBS dupNull qOpt)
      assertEqual "ObjectQuery dup missing" (Left (MissingField "user.name")) (decBS dupPartial qReq)
      assertEqual "ObjectQueryT dup partial"
        (Identity (Right (Just 2, Nothing)))
        (decodeStreamT dupPartial qOptT)
      assertEqual "ObjectQueryT dup null"
        (Identity (Right (Nothing, Nothing)))
        (decodeStreamT dupNull qOptT)
      assertEqual "ObjectQueryT dup missing"
        (Identity (Left (MissingField "user.name")))
        (decodeStreamT dupPartial qReqT)

  , testCase "ObjectQuery / ObjectQueryT / decodeNullableT reject malformed 'n*' literals (nope, nul, nan)" $ do
      let qOpt  = runObjectQuery  (fieldOptPath  @Int64 ["user", "id"])
          qOptT = runObjectQueryT (fieldOptPathT @Int64 ["user", "id"])
          badNulls = ["nope", "nul", "nullify", "nan", "n"]
      mapM_ (\tok -> do
        let objBs = "{\"user\":" <> tok <> "}"
        assertBool ("ObjectQuery rejects " ++ show tok) (isLeft (decBS objBs qOpt))
        assertBool ("ObjectQueryT rejects " ++ show tok) (isLeft (runIdentity (decodeStreamT objBs qOptT)))
        assertBool ("decodeNullableT rejects " ++ show tok) (isLeft (runIdentity (decodeStreamT tok (decodeNullableT (liftDecoder decodeInt64)))))
        ) badNulls

  , testCase "ObjectQuery & ObjectQueryT merge QMulti with nested QSubObject & reject empty paths" $ do
      let qMulti = runObjectQuery $
            (,,)
              <$> field @JsonValue "user"
              <*> fieldPath @Int64 ["user", "id"]
              <*> fieldPath @T.Text ["user", "name"]
          qMultiT = runObjectQueryT $
            (,,)
              <$> fieldT @JsonValue "user"
              <*> fieldPathT @Int64 ["user", "id"]
              <*> fieldPathT @T.Text ["user", "name"]
          js = "{\"user\":{\"id\":315,\"name\":\"Cooper\"}}"
          expVal = (JValObject [("id", JValNumber 315), ("name", JValString "Cooper")], 315, "Cooper")
      assertEqual "ObjectQuery QMulti + QSubObject" (Right expVal) (decBS js qMulti)
      assertEqual "ObjectQueryT QMultiT + QSubObjectT" (Identity (Right expVal)) (decodeStreamT js qMultiT)
      assertBool "empty fieldPath rejected" (isLeft (decBS js (runObjectQuery (fieldPath @Int64 []))))
      assertBool "empty fieldPathT rejected" (isLeft (runIdentity (decodeStreamT js (runObjectQueryT (fieldPathT @Int64 [])))))
  ]

--------------------------------------------------------------------------------
-- 3. Hedgehog properties for ObjectQuery and Fold
--------------------------------------------------------------------------------

genItem :: Gen ItemRec
genItem = ItemRec
  <$> Gen.int64 (Range.linear (-1000) 1000)
  <*> ((\n -> fromIntegral n / 4.0) <$> Gen.int (Range.linear (-4000) 4000))
  <*> Gen.maybe (Gen.text (Range.linear 0 12) Gen.alphaNum)

prop_foldMatchesFoldList :: Property
prop_foldMatchesFoldList = property $ do
  items <- forAll $ Gen.list (Range.linear 0 40) genItem
  let bs = encode items
      combinedFold :: Fold ItemRec (Int, Bool, Int64, Double, Maybe Double, Maybe Int64, Maybe ItemRec, Maybe ItemRec, Bool, Bool, Maybe ItemRec, Maybe ItemRec, [Int64], Sum Int64)
      combinedFold =
        (,,,,,,,,,,,,,)
          <$> lengthF
          <*> nullF
          <*> sumByF irId
          <*> sumByF irScore
          <*> meanByF irScore
          <*> premapF irId minimumF
          <*> maximumByF irId
          <*> minimumByF irScore
          <*> anyF (\i -> irId i > 500)
          <*> allF (\i -> irId i >= -1000)
          <*> headF
          <*> lastF
          <*> filterF (\i -> irId i > 0) (premapF irId toListF)
          <*> foldMapF (Sum . irId)

      expected = foldList combinedFold items
  decBS bs (foldArray (decodeJson @ItemRec) combinedFold) === Right expected

  -- Also test handlesF, elemF, findF, productF, mconcatF on a smaller fold
  let auxFold :: Fold ItemRec ([T.Text], Bool, Maybe ItemRec, T.Text)
      auxFold =
        (,,,)
          <$> handlesF irTag toListF
          <*> premapF irId (elemF 0)
          <*> findF (\i -> irScore i > 10.0)
          <*> premapF (\i -> maybe "" id (irTag i)) mconcatF
  decBS bs (foldArray (decodeJson @ItemRec) auxFold) === Right (foldList auxFold items)

prop_foldFieldAndPointer :: Property
prop_foldFieldAndPointer = property $ do
  nums <- forAll $ Gen.list (Range.linear 0 30) (Gen.int64 (Range.linear (-100) 100))
  let bs = "{\"meta\":{\"ignored\":true},\"data\":{\"vals\":" <> encode nums <> "}}"
      fld = (,,,) <$> lengthF <*> sumF <*> minimumF <*> maximumF
      expected = foldList fld nums
  decBS bs (foldPointer "/data/vals" (decodeJson @Int64) fld) === Right expected
  let bsTop = "{\"vals\":" <> encode nums <> "}"
  decBS bsTop (foldField "vals" (decodeJson @Int64) fld) === Right expected

prop_foldNdjsonAndMany :: Property
prop_foldNdjsonAndMany = property $ do
  items <- forAll $ Gen.list (Range.linear 0 35) genItem
  let ndjson = BS8.intercalate "\n" (map encode items)
      pb     = fromByteString ndjson
      fld    = (,,) <$> lengthF <*> sumByF irId <*> maximumByF irId
      expected = foldList fld items
  foldManyF ndjson (decodeJson @ItemRec) fld === Right expected
  resIO <- evalIO $ do
    p <- newParser (max 64 (BS.length ndjson))
    foldManyWithF p pb (decodeJson @ItemRec) fld
  resIO === Right expected

  -- File streaming fold via foldNdjsonFileF
  resFile <- evalIO $ do
    tmpDir <- getTemporaryDirectory
    bracket
      (do (fp, h) <- openTempFile tmpDir "talos-fold-ndjson.jsonl"
          BS.hPut h ndjson
          hClose h
          pure fp)
      removeFile
      (\fp -> foldNdjsonFileF fp (decodeJson @ItemRec) fld)
  resFile === Right expected

prop_objectQueryMatchesRecord :: Property
prop_objectQueryMatchesRecord = withTests 250 $ property $ do
  items <- forAll $ Gen.list (Range.linear 0 25) $
    ItemRec
      <$> Gen.int64 (Range.linear (-1000) 1000)
      <*> ((\n -> fromIntegral n / 4.0) <$> Gen.int (Range.linear (-4000) 4000))
      <*> Gen.maybe genMinefieldText

  -- Render each item with shuffled outer & inner keys, mixed-case \uXXXX escaped
  -- keys, optional explicit null for tag, and occasional earlier duplicate "nested"
  -- parent object that MUST be completely overwritten (last-write-wins).
  let renderPair (k, v) = (\ek -> ek <> BSB.char7 ':' <> v) <$> genEncodedString k
      joinPairs []     = mempty
      joinPairs [x]    = x
      joinPairs (x:xs) = x <> foldMap (BSB.char7 ',' <>) xs
      renderObj ps = do
        enc <- mapM renderPair ps
        pure (BSB.char7 '{' <> joinPairs enc <> BSB.char7 '}')

      genItemObj (ItemRec i s mt) = do
        explicitNullTag <- Gen.bool
        dupNested       <- Gen.bool
        let tagPairs = case mt of
              Just t  -> [("tag", BSB.byteString (encode t))]
              Nothing -> if explicitNullTag then [("tag", BSB.byteString "null")] else []
        innerPairs <- Gen.shuffle $
          [ ("id", BSB.byteString (encode i))
          , ("skip", BSB.byteString "\"ignored\"")
          , ("score", BSB.byteString (encode s))
          ] ++ tagPairs
        innerObj <- renderObj innerPairs
        -- Earlier duplicate "nested" has a stale "tag" that must NOT bleed through
        let staleNested = BSB.byteString "{\"id\":-999,\"score\":999.0,\"tag\":\"STALE_LEAK\"}"
            outerBase =
              [ ("junk", BSB.byteString "[1,2]")
              , ("flag", BSB.byteString "true")
              ]
        outerRest <- Gen.shuffle outerBase
        let outerPairs =
              if dupNested
                then ("nested", staleNested) : outerRest ++ [("nested", innerObj)]
                else outerRest ++ [("nested", innerObj)]
        renderObj outerPairs

  encodedObjs <- forAll (mapM genItemObj items)
  let bs = LBS.toStrict . BSB.toLazyByteString $
        BSB.char7 '[' <> joinPairs encodedObjs <> BSB.char7 ']'
      itemQ = runObjectQuery $
        ItemRec
          <$> fieldPath ["nested", "id"]
          <*> fieldPath ["nested", "score"]
          <*> fieldOptPath ["nested", "tag"]
      itemQT = runObjectQueryT $
        ItemRec
          <$> fieldPathT ["nested", "id"]
          <*> fieldPathT ["nested", "score"]
          <*> fieldOptPathT ["nested", "tag"]
  decBS bs (foldArray itemQ toListF) === Right items
  runIdentity (decodeStreamT bs (foldArrayM itemQT (generalizeFold toListF))) === Right items

queryAndFoldTests :: TestTree
queryAndFoldTests = testGroup "Data.Talos.Query & Data.Talos.Fold"
  [ typeProjectionTests
  , objectQueryTests
  , testProperty "Fold over foldArray matches foldList across all combinators" prop_foldMatchesFoldList
  , testProperty "foldField & foldPointer match foldList" prop_foldFieldAndPointer
  , testProperty "foldManyF, foldManyWithF & foldNdjsonFileF match foldList" prop_foldNdjsonAndMany
  , testProperty "ObjectQuery single-pass prefix trie matches expected records" prop_objectQueryMatchesRecord
  ]
