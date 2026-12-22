{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Main where

import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Talos
import Data.Talos.Internal.Scan (indexBuffer, readStructuralOffset, StructuralIndex(..))
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import Test.Minefield (minefieldTests)
import Test.Oracle (oracleTests)
import Test.Properties.Audit (auditTests)
import Test.Properties.Differential (differentialTests)
import Test.Properties.Ergonomics (ergonomicsTests)
import Test.Properties.GenericsAndTypes (genericsAndTypesTests)
import Test.Properties.InstancesAndErrors (instancesAndErrorsTests)
import Test.Properties.Ndjson (ndjsonTests)
import Test.Properties.QueryAndFold (queryAndFoldTests)
import Test.Properties.RoundTrip (roundTripTests)
import Test.Properties.Scan (scanPropertyTests)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

--------------------------------------------------------------------------------
-- Test types: GHC.Generics derived + Template Haskell derived
--------------------------------------------------------------------------------

data GenUser = GenUser
  { id          :: !Int64
  , screen_name :: !T.Text
  , verified    :: !(Maybe Bool)
  } deriving (Show, Eq, Generic, FromJson)

data GenPoint = GenPoint
  { x :: !Double
  , y :: !Double
  , z :: !Double
  } deriving (Show, Eq, Generic, FromJson)

data ThUser = ThUser
  { tuId         :: !Int64
  , tuScreenName :: !T.Text
  , tuVerified   :: !(Maybe Bool)
  } deriving (Show, Eq)

$(deriveFromJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''ThUser)

data ThTweet = ThTweet
  { ttId                :: !Int64
  , ttRetweetCount      :: !Int64
  , ttFavoriteCount     :: !Int64
  , ttInReplyToStatusId :: !(Maybe Int64)
  , ttCreatedAt         :: !T.Text
  , ttText              :: !T.Text
  , ttUser              :: !ThUser
  } deriving (Show, Eq)

$(deriveFromJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''ThTweet)

data StrictConfig = StrictConfig
  { scHost :: !T.Text
  , scPort :: !Int
  } deriving (Show, Eq)

$(deriveFromJson defaultOptions
    { fieldLabelModifier  = camelToSnake . drop 2
    , rejectUnknownFields = True
    } ''StrictConfig)

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

fnv1aIndex :: StructuralIndex -> Word64
fnv1aIndex idx@(StructuralIndex _ n) = go 0 14695981039346656037
  where
    go !i !h
      | i >= n    = h
      | otherwise =
          let !v = fromIntegral (readStructuralOffset idx i) :: Word64
          in go (i + 1) ((h `xor` v) * 1099511628211)

--------------------------------------------------------------------------------
-- Unit & Oracle tests (Tasty HUnit)
--------------------------------------------------------------------------------

scanOracleTests :: TestTree
scanOracleTests = testGroup "SIMD & SWAR Structural Scan Oracles (vs C++ simdjson)"
  [ mkOracle "twitter.json" "reference/simdjson/jsonexamples/twitter.json" 55263 0x7679fd3c3c8fe548
  , mkOracle "citm_catalog.json" "reference/simdjson/jsonexamples/citm_catalog.json" 135990 0x2d6600610e4dc864
  ]
  where
    mkOracle label path expCnt expHash = testCase label $ do
      exists <- doesFileExist path
      if not exists
        then pure ()
        else do
          pb <- readPaddedFile path
          case (indexBuffer SimdBackend pb, indexBuffer SwarBackend pb) of
            (Right simdIdx, Right swarIdx) -> do
              assertEqual "SIMD count" expCnt (siCount simdIdx)
              assertEqual "SIMD fnv1a" expHash (fnv1aIndex simdIdx)
              assertEqual "SWAR count" expCnt (siCount swarIdx)
              assertEqual "SWAR fnv1a" expHash (fnv1aIndex swarIdx)
            _ -> assertFailure ("structural scan failed on " ++ path)

primitiveTests :: TestTree
primitiveTests = testGroup "Primitives, Escapes, Surrogates & Numbers"
  [ testCase "plain string (#hashtag SWAR regression)" $
      assertEqual "" (Right ("#hashtag" :: T.Text)) (decode "\"#hashtag\"")
  , testCase "empty string" $
      assertEqual "" (Right ("" :: T.Text)) (decode "\"\"")
  , testCase "escaped quotes & control chars" $
      assertEqual "" (Right ("a\"b\\c/d\b\f\n\r\t" :: T.Text))
                     (decode "\"a\\\"b\\\\c\\/d\\b\\f\\n\\r\\t\"")
  , testCase "unicode BMP escape" $
      assertEqual "" (Right ("café 日本" :: T.Text)) (decode "\"caf\\u00e9 \\u65e5\\u672c\"")
  , testCase "UTF-16 surrogate pair (emoji)" $
      assertEqual "" (Right ("😀🚀" :: T.Text)) (decode "\"\\uD83D\\uDE00\\uD83D\\uDE80\"")
  , testCase "string spanning 64-byte boundary with escaped quote" $
      assertEqual "" (Right (T.replicate 70 "a" <> "\"" <> T.replicate 20 "b"))
                     (decode (BS8.pack ("\"" ++ replicate 70 'a' ++ "\\\"" ++ replicate 20 'b' ++ "\"")))
  , testCase "invalid strings & UTF-8 rejected" $ do
      assertBool "unclosed"       (isLeft (decode @T.Text "\"abc"))
      assertBool "control char"   (isLeft (decode @T.Text "\"a\nb\""))
      assertBool "bad escape"     (isLeft (decode @T.Text "\"\\x\""))
      assertBool "lone high surr" (isLeft (decode @T.Text "\"\\uD800\""))
      assertBool "lone low surr"  (isLeft (decode @T.Text "\"\\uDC00\""))
      assertBool "overlong UTF-8" (isLeft (decode @T.Text (BS.pack [0x22, 0xC0, 0xAF, 0x22])))
      assertBool "UTF-8 surr"     (isLeft (decode @T.Text (BS.pack [0x22, 0xED, 0xA0, 0x80, 0x22])))
      assertBool "trunc UTF-8"    (isLeft (decode @T.Text (BS.pack [0x22, 0xE2, 0x82, 0x22])))
  , testCase "Int64 bounds & syntax" $ do
      assertEqual "0"        (Right (0 :: Int64))        (decode "0")
      assertEqual "-0"       (Right (0 :: Int64))        (decode "-0")
      assertEqual "maxBound" (Right (maxBound :: Int64)) (decode "9223372036854775807")
      assertEqual "minBound" (Right (minBound :: Int64)) (decode "-9223372036854775808")
      assertBool "overflow"  (isLeft (decode @Int64 "9223372036854775808"))
      assertBool "leading 0" (isLeft (decode @Int64 "01"))
      assertBool "float"     (isLeft (decode @Int64 "1.5"))
  , testCase "Double fast-path, slow-path & rejection" $ do
      assertEqual "simple"   (Right (3.14159 :: Double))             (decode "3.14159")
      assertEqual "neg exp"  (Right (-1.25e-4 :: Double))            (decode "-1.25e-4")
      assertEqual "pos exp"  (Right (6.022e23 :: Double))            (decode "6.022e23")
      assertEqual "long"     (Right (0.12345678901234568 :: Double)) (decode "0.1234567890123456789")
      assertBool "1e309"     (isLeft (decode @Double "1e309"))
      assertBool "exp cap cancellation overflow"
                 (isLeft (decode @Double (BS8.pack ("0." ++ replicate 100000 '0' ++ "1e1000000"))))
      assertBool ".5"        (isLeft (decode @Double ".5"))
      assertBool "1."        (isLeft (decode @Double "1."))
  , testCase "Bool, Maybe & trailing tokens" $ do
      assertEqual "true"     (Right True)                  (decode "true")
      assertEqual "false"    (Right False)                 (decode "false")
      assertBool "typo"      (isLeft (decode @Bool "tru"))
      assertEqual "null"     (Right (Nothing :: Maybe Int64)) (decode "null")
      assertBool "trailing"  (isLeft (decode @Int64 "123 456"))
  ]

deriverTests :: TestTree
deriverTests = testGroup "GHC.Generics & Template Haskell Derivers"
  [ testCase "Generic record (absent Maybe + skipped nested)" $
      assertEqual "" (Right (GenUser 42 "alice" Nothing))
                     (decode "{\"extra\":{\"nested\":[1,2,{\"a\":\"b\"}]},\"screen_name\":\"alice\",\"id\":42}")
  , testCase "Generic record (present & null Maybe)" $ do
      assertEqual "present" (Right (GenUser 7 "bob" (Just True)))
                            (decode "{\"id\":7,\"verified\":true,\"screen_name\":\"bob\"}")
      assertEqual "null"    (Right (GenUser 7 "bob" Nothing))
                            (decode "{\"id\":7,\"verified\":null,\"screen_name\":\"bob\"}")
  , testCase "Generic missing required field" $
      assertEqual "" (Left (MissingField "screen_name")) (decode @GenUser "{\"id\":1}")
  , testCase "TH record (camelToSnake + drop 2)" $ do
      assertEqual "absent"  (Right (ThUser 42 "alice" Nothing))
                            (decode "{\"extra\":[1,2],\"screen_name\":\"alice\",\"id\":42}")
      assertEqual "present" (Right (ThUser 7 "bob" (Just True)))
                            (decode "{\"id\":7,\"verified\":true,\"screen_name\":\"bob\"}")
      assertEqual "missing" (Left (MissingField "screen_name"))
                            (decode @ThUser "{\"id\":1}")
  , testCase "TH rejectUnknownFields = True" $ do
      assertEqual "ok"      (Right (StrictConfig "localhost" 8080))
                            (decode "{\"host\":\"localhost\",\"port\":8080}")
      assertEqual "unknown" (Left (UnknownField "extra"))
                            (decode @StrictConfig "{\"host\":\"localhost\",\"port\":8080,\"extra\":1}")
  , testCase "Generic array of records" $
      assertEqual "" (Right [GenPoint 1.5 (-2.25) 0.0, GenPoint 10.0 20.0 30.0])
                     (decode "[{\"z\":0,\"x\":1.5,\"y\":-2.25},{\"x\":10,\"y\":20,\"z\":30}]")
  , testCase "End-to-end twitter.json (TH + reusable Parser + OnDemand)" $ do
      let path = "reference/simdjson/jsonexamples/twitter.json"
      exists <- doesFileExist path
      if not exists
        then pure ()
        else do
          pb <- readPaddedFile path
          parser <- newParser (bufferLength pb)
          eTweets <- decodeStreamWith parser pb (atField "statuses" (decodeJson @[ThTweet]))
          case eTweets of
            Left err -> assertFailure ("twitter.json failed: " ++ show err)
            Right tweets -> do
              assertEqual "count" 100 (length tweets)
              case tweets of
                (t0:_) -> do
                  assertEqual "first id"   505874924095815681 (ttId t0)
                  assertEqual "first user" "ayuu0123" (tuScreenName (ttUser t0))
                [] -> assertFailure "empty tweets"
              let top = foldl1 (\a b -> if ttRetweetCount b > ttRetweetCount a then b else a) tweets
              assertEqual "top user"     "nekonekomikan" (tuScreenName (ttUser top))
              assertEqual "top retweets" 3291 (ttRetweetCount top)
              assertEqual "top text len" 80 (T.length (ttText top))
  ]

main :: IO ()
main = do
  mf <- minefieldTests
  defaultMain $ testGroup "talos"
    [ scanOracleTests
    , primitiveTests
    , deriverTests
    , mf
    , testGroup "Hedgehog Properties & Minefield Fuzzer"
        [ oracleTests
        , roundTripTests
        , scanPropertyTests
        , differentialTests
        , genericsAndTypesTests
        , ergonomicsTests
        , auditTests
        , queryAndFoldTests
        , ndjsonTests
        , instancesAndErrorsTests
        ]
    ]
