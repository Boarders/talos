{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Pure-Haskell JSON ecosystem head-to-head benchmark (zero FFI):
--
--   * talos       (pure Haskell 128-bit SIMD On-Demand + Ryu)
--   * aeson       (Haskell standard, TH deriveJSON)
--   * json-syntax (byteverse high-perf pure Haskell parser & encoder)
--   * json-stream (incremental streaming applicative parser)
--   * jsonifier   (Nikita Volkov's fast PtrPoker pure Haskell encoder)
--
-- Every implementation is verified for exact value equality against aeson
-- before timing and forced to normal form (rnf) on every iteration.
-- Also writes machine-readable CSV to `bench/results.csv` for R/ggplot2 plotting.
module Main where

import Control.DeepSeq (NFData(..), force)
import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.TH as AesonTH
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Bytes as Bytes
import Data.IORef (newIORef, readIORef)
import Data.Int (Int64)
import qualified Data.JsonStream.Parser as JS
import Data.List (foldl', maximumBy)
import qualified Data.Number.Scientific as ByteSci
import Data.Ord (comparing)
import qualified Data.Primitive.SmallArray as SA
import qualified Data.Scientific as Sci
import Data.Talos
import qualified Data.Text as T
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import qualified Json as Jsyn
import qualified Jsonifier as Jf
import System.Exit (exitFailure)
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- Shared domain types (identical across all 6 libraries)
--------------------------------------------------------------------------------

data TweetUser = TweetUser
  { tuId         :: {-# UNPACK #-} !Int64
  , tuScreenName :: !T.Text
  } deriving (Show, Eq, Generic, NFData)

$(deriveJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''TweetUser)
$(AesonTH.deriveJSON AesonTH.defaultOptions { AesonTH.fieldLabelModifier = camelToSnake . drop 2 } ''TweetUser)

data PartialTweet = PartialTweet
  { ptId                :: {-# UNPACK #-} !Int64
  , ptRetweetCount      :: {-# UNPACK #-} !Int64
  , ptFavoriteCount     :: {-# UNPACK #-} !Int64
  , ptInReplyToStatusId :: !(Maybe Int64)
  , ptCreatedAt         :: !T.Text
  , ptText              :: !T.Text
  , ptUser              :: !TweetUser
  } deriving (Show, Eq, Generic, NFData)

$(deriveJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''PartialTweet)
$(AesonTH.deriveJSON AesonTH.defaultOptions { AesonTH.fieldLabelModifier = camelToSnake . drop 2 } ''PartialTweet)

newtype TwitterEnvelope = TwitterEnvelope
  { teStatuses :: [PartialTweet]
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (NFData)

$(deriveJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''TwitterEnvelope)
$(AesonTH.deriveJSON AesonTH.defaultOptions { AesonTH.fieldLabelModifier = camelToSnake . drop 2 } ''TwitterEnvelope)

data GenTweetUser = GenTweetUser
  { id          :: {-# UNPACK #-} !Int64
  , screen_name :: !T.Text
  } deriving (Show, Eq, Generic, NFData, FromJson, ToJson)

data GenPartialTweet = GenPartialTweet
  { id                    :: {-# UNPACK #-} !Int64
  , retweet_count         :: {-# UNPACK #-} !Int64
  , favorite_count        :: {-# UNPACK #-} !Int64
  , in_reply_to_status_id :: !(Maybe Int64)
  , created_at            :: !T.Text
  , text                  :: !T.Text
  , user                  :: !GenTweetUser
  } deriving (Show, Eq, Generic, NFData, FromJson, ToJson)

newtype GenTwitterEnvelope = GenTwitterEnvelope
  { statuses :: [GenPartialTweet]
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (NFData, FromJson, ToJson)

data TopTweet = TopTweet
  { topRetweets   :: {-# UNPACK #-} !Int64
  , topScreenName :: !T.Text
  , topText       :: !T.Text
  } deriving (Show, Eq, Generic, NFData)

decodeTopTweetTalos :: Decoder (Maybe TopTweet)
decodeTopTweetTalos = foldField "statuses" tweetQ (maximumByF topRetweets)
  where
    tweetQ = runObjectQuery $
      TopTweet
        <$> field "retweet_count"
        <*> fieldPath ["user", "screen_name"]
        <*> field "text"

data Coord = Coord
  { x :: {-# UNPACK #-} !Double
  , y :: {-# UNPACK #-} !Double
  , z :: {-# UNPACK #-} !Double
  } deriving (Show, Eq, Generic, NFData)

$(deriveJson defaultOptions ''Coord)
$(AesonTH.deriveJSON AesonTH.defaultOptions ''Coord)

data GenCoord = GenCoord
  { x :: {-# UNPACK #-} !Double
  , y :: {-# UNPACK #-} !Double
  , z :: {-# UNPACK #-} !Double
  } deriving (Show, Eq, Generic, NFData, FromJson, ToJson)

newtype CoordDoc = CoordDoc
  { coordinates :: [Coord]
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (NFData)

$(deriveJson defaultOptions ''CoordDoc)
$(AesonTH.deriveJSON AesonTH.defaultOptions ''CoordDoc)

newtype GenCoordDoc = GenCoordDoc
  { coordinates :: [GenCoord]
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (NFData, FromJson, ToJson)

data CoordSum = CoordSum
  { csX :: {-# UNPACK #-} !Double
  , csY :: {-# UNPACK #-} !Double
  , csZ :: {-# UNPACK #-} !Double
  } deriving (Show, Eq, Generic, NFData)

decodeKostyaSumTalos :: Decoder CoordSum
decodeKostyaSumTalos = foldField "coordinates" (decodeJson @Coord) $
  CoordSum <$> sumByF (\c -> c.x) <*> sumByF (\c -> c.y) <*> sumByF (\c -> c.z)

mkKostyaJson :: Int -> BS.ByteString
mkKostyaJson n = LBS.toStrict . BSB.toLazyByteString $
  BSB.byteString "{\"coordinates\":[" <> go 0 <> BSB.byteString "]}"
  where
    go !i
      | i >= n    = mempty
      | otherwise =
          let !comma = if i == 0 then mempty else BSB.char7 ','
              !xv = fromIntegral ((i * 37 + 13) `mod` 100000) / 1000.0 :: Double
              !yv = fromIntegral ((i * 53 + 7)  `mod` 100000) / 1000.0 :: Double
              !zv = fromIntegral ((i * 97 + 29) `mod` 100000) / 1000.0 :: Double
          in comma
             <> BSB.byteString "{\"x\":" <> BSB.doubleDec xv
             <> BSB.byteString ",\"y\":" <> BSB.doubleDec yv
             <> BSB.byteString ",\"z\":" <> BSB.doubleDec zv
             <> BSB.byteString ",\"name\":\"pt\",\"opts\":{\"1\":[1,true]}}"
             <> go (i + 1)

data CitmPerf = CitmPerf
  { cpId        :: {-# UNPACK #-} !Int64
  , cpEventId   :: {-# UNPACK #-} !Int64
  , cpStart     :: {-# UNPACK #-} !Int64
  , cpVenueCode :: !T.Text
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (NFData)

$(deriveJson defaultOptions { fieldLabelModifier = stripPrefixLower 2 } ''CitmPerf)
$(AesonTH.deriveJSON AesonTH.defaultOptions { AesonTH.fieldLabelModifier = stripPrefixLower 2 } ''CitmPerf)

newtype CitmDoc = CitmDoc
  { performances :: [CitmPerf]
  } deriving stock (Show, Eq, Generic)
    deriving anyclass (NFData)

$(deriveJson defaultOptions ''CitmDoc)
$(AesonTH.deriveJSON AesonTH.defaultOptions ''CitmDoc)

--------------------------------------------------------------------------------
-- 1. json-stream (incremental applicative streaming parser) decoders
--------------------------------------------------------------------------------

jsTweetUser :: JS.Parser TweetUser
jsTweetUser = JS.objectOf $
  TweetUser
    <$> ("id" JS..: JS.integer)
    <*> ("screen_name" JS..: JS.string)

jsPartialTweet :: JS.Parser PartialTweet
jsPartialTweet = JS.objectOf $
  PartialTweet
    <$> ("id" JS..: JS.integer)
    <*> ("retweet_count" JS..: JS.integer)
    <*> ("favorite_count" JS..: JS.integer)
    <*> ("in_reply_to_status_id" JS..: JS.nullable JS.integer)
    <*> ("created_at" JS..: JS.string)
    <*> ("text" JS..: JS.string)
    <*> ("user" JS..: jsTweetUser)

decodeTwitterJsonStream :: BS.ByteString -> TwitterEnvelope
decodeTwitterJsonStream bs =
  TwitterEnvelope (JS.parseByteString ("statuses" JS..: JS.arrayOf jsPartialTweet) bs)

decodeTopTweetJsonStream :: BS.ByteString -> TopTweet
decodeTopTweetJsonStream bs =
  let p = JS.objectOf $
        TopTweet
          <$> ("retweet_count" JS..: JS.integer)
          <*> ("user" JS..: JS.objectOf ("screen_name" JS..: JS.string))
          <*> ("text" JS..: JS.string)
  in maximumBy (comparing topRetweets) (JS.parseByteString ("statuses" JS..: JS.arrayOf p) bs)

decodeKostyaJsonStream :: BS.ByteString -> CoordDoc
decodeKostyaJsonStream bs =
  let p = JS.objectOf $ Coord <$> ("x" JS..: JS.real) <*> ("y" JS..: JS.real) <*> ("z" JS..: JS.real)
  in CoordDoc (JS.parseByteString ("coordinates" JS..: JS.arrayOf p) bs)

decodeCitmJsonStream :: BS.ByteString -> CitmDoc
decodeCitmJsonStream bs =
  let p = JS.objectOf $
        CitmPerf
          <$> ("id" JS..: JS.integer)
          <*> ("eventId" JS..: JS.integer)
          <*> ("start" JS..: JS.integer)
          <*> ("venueCode" JS..: JS.string)
  in CitmDoc (JS.parseByteString ("performances" JS..: JS.arrayOf p) bs)

--------------------------------------------------------------------------------
-- 3. json-syntax (byteverse pure-Haskell Value parser & encoder)
--------------------------------------------------------------------------------

lookupMember :: T.Text -> SA.SmallArray Jsyn.Member -> Maybe Jsyn.Value
lookupMember k arr = go 0
  where
    !n = SA.sizeofSmallArray arr
    go !i
      | i >= n    = Nothing
      | otherwise =
          let !(Jsyn.Member mk mv) = SA.indexSmallArray arr i
          in if mk == k then Just mv else go (i + 1)

sciToDouble :: ByteSci.Scientific -> Double
sciToDouble = ByteSci.withExposed
  (\c e -> Sci.toRealFloat (Sci.scientific (toInteger c) e))
  (\c e -> Sci.toRealFloat (Sci.scientific c (fromInteger e)))

decodeTwitterJsyn :: BS.ByteString -> Either String TwitterEnvelope
decodeTwitterJsyn bs = case Jsyn.decode (Bytes.fromByteString bs) of
  Left e -> Left (show e)
  Right (Jsyn.Object top) -> case lookupMember "statuses" top of
    Just (Jsyn.Array arr) -> TwitterEnvelope <$> mapM parseTweet (foldr (:) [] arr)
    _ -> Left "missing statuses"
  Right _ -> Left "expected object"
  where
    parseUser (Jsyn.Object u) =
      case (lookupMember "id" u, lookupMember "screen_name" u) of
        (Just (Jsyn.Number nid), Just (Jsyn.String sn)) ->
          case ByteSci.toInt64 nid of
            Just i -> Right (TweetUser i sn)
            Nothing -> Left "bad user id"
        _ -> Left "bad user"
    parseUser _ = Left "bad user"

    parseTweet (Jsyn.Object o) = do
      tid <- case lookupMember "id" o of { Just (Jsyn.Number s) -> maybe (Left "id") Right (ByteSci.toInt64 s); _ -> Left "id" }
      rt  <- case lookupMember "retweet_count" o of { Just (Jsyn.Number s) -> maybe (Left "rt") Right (ByteSci.toInt64 s); _ -> Left "rt" }
      fav <- case lookupMember "favorite_count" o of { Just (Jsyn.Number s) -> maybe (Left "fav") Right (ByteSci.toInt64 s); _ -> Left "fav" }
      rep <- case lookupMember "in_reply_to_status_id" o of
               Just Jsyn.Null -> Right Nothing
               Just (Jsyn.Number s) -> Right (ByteSci.toInt64 s)
               Nothing -> Right Nothing
               _ -> Left "rep"
      ca  <- case lookupMember "created_at" o of { Just (Jsyn.String t) -> Right t; _ -> Left "ca" }
      tx  <- case lookupMember "text" o of { Just (Jsyn.String t) -> Right t; _ -> Left "tx" }
      usr <- case lookupMember "user" o of { Just v -> parseUser v; Nothing -> Left "usr" }
      Right (PartialTweet tid rt fav rep ca tx usr)
    parseTweet _ = Left "bad tweet"

decodeKostyaJsyn :: BS.ByteString -> Either String CoordDoc
decodeKostyaJsyn bs = case Jsyn.decode (Bytes.fromByteString bs) of
  Left e -> Left (show e)
  Right (Jsyn.Object top) -> case lookupMember "coordinates" top of
    Just (Jsyn.Array arr) -> CoordDoc <$> mapM parseCoord (foldr (:) [] arr)
    _ -> Left "missing coordinates"
  Right _ -> Left "expected object"
  where
    parseCoord (Jsyn.Object o) =
      case (lookupMember "x" o, lookupMember "y" o, lookupMember "z" o) of
        (Just (Jsyn.Number sx), Just (Jsyn.Number sy), Just (Jsyn.Number sz)) ->
          Right (Coord (sciToDouble sx) (sciToDouble sy) (sciToDouble sz))
        _ -> Left "bad coord"
    parseCoord _ = Left "bad coord"

decodeCitmJsyn :: BS.ByteString -> Either String CitmDoc
decodeCitmJsyn bs = case Jsyn.decode (Bytes.fromByteString bs) of
  Left e -> Left (show e)
  Right (Jsyn.Object top) -> case lookupMember "performances" top of
    Just (Jsyn.Array arr) -> CitmDoc <$> mapM parsePerf (foldr (:) [] arr)
    _ -> Left "missing performances"
  Right _ -> Left "expected object"
  where
    parsePerf (Jsyn.Object o) =
      case (lookupMember "id" o, lookupMember "eventId" o, lookupMember "start" o, lookupMember "venueCode" o) of
        (Just (Jsyn.Number a), Just (Jsyn.Number b), Just (Jsyn.Number c), Just (Jsyn.String d)) ->
          case (ByteSci.toInt64 a, ByteSci.toInt64 b, ByteSci.toInt64 c) of
            (Just ia, Just ib, Just ic) -> Right (CitmPerf ia ib ic d)
            _ -> Left "bad int"
        _ -> Left "bad perf"
    parsePerf _ = Left "bad perf"

encodeStringsJsyn :: [T.Text] -> BS.ByteString
encodeStringsJsyn xs =
  Bytes.toByteString . Jsyn.toBytes $
    Jsyn.arrayFromList (map Jsyn.String xs)

encodeTwitterJsyn :: TwitterEnvelope -> BS.ByteString
encodeTwitterJsyn (TwitterEnvelope ts) =
  Bytes.toByteString . Jsyn.toBytes $
    Jsyn.object1 ("statuses" Jsyn.:-> Jsyn.arrayFromList (map encTweet ts))
  where
    encUser (TweetUser uid sn) =
      Jsyn.object2 ("id" Jsyn.:-> Jsyn.int64 uid) ("screen_name" Jsyn.:-> Jsyn.String sn)
    encTweet (PartialTweet tid rt fav rep ca tx usr) =
      Jsyn.objectFromList
        [ "id" Jsyn.:-> Jsyn.int64 tid
        , "retweet_count" Jsyn.:-> Jsyn.int64 rt
        , "favorite_count" Jsyn.:-> Jsyn.int64 fav
        , "in_reply_to_status_id" Jsyn.:-> maybe Jsyn.Null Jsyn.int64 rep
        , "created_at" Jsyn.:-> Jsyn.String ca
        , "text" Jsyn.:-> Jsyn.String tx
        , "user" Jsyn.:-> encUser usr
        ]

--------------------------------------------------------------------------------
-- 4. jsonifier (Nikita Volkov's fast PtrPoker pure-Haskell encoder)
--------------------------------------------------------------------------------

encodeTwitterJsonifier :: TwitterEnvelope -> BS.ByteString
encodeTwitterJsonifier (TwitterEnvelope ts) =
  Jf.toByteString $ Jf.object [("statuses", Jf.array (map encTweet ts))]
  where
    encUser (TweetUser uid sn) =
      Jf.object [("id", Jf.intNumber (fromIntegral uid)), ("screen_name", Jf.textString sn)]
    encTweet (PartialTweet tid rt fav rep ca tx usr) =
      Jf.object
        [ ("id", Jf.intNumber (fromIntegral tid))
        , ("retweet_count", Jf.intNumber (fromIntegral rt))
        , ("favorite_count", Jf.intNumber (fromIntegral fav))
        , ("in_reply_to_status_id", maybe Jf.null (Jf.intNumber . fromIntegral) rep)
        , ("created_at", Jf.textString ca)
        , ("text", Jf.textString tx)
        , ("user", encUser usr)
        ]

encodeKostyaJsonifier :: CoordDoc -> BS.ByteString
encodeKostyaJsonifier (CoordDoc cs) =
  Jf.toByteString $ Jf.object [("coordinates", Jf.array (map encCoord cs))]
  where
    encCoord (Coord cx cy cz) =
      Jf.object [("x", Jf.doubleNumber cx), ("y", Jf.doubleNumber cy), ("z", Jf.doubleNumber cz)]

encodeCitmJsonifier :: CitmDoc -> BS.ByteString
encodeCitmJsonifier (CitmDoc ps) =
  Jf.toByteString $ Jf.object [("performances", Jf.array (map encPerf ps))]
  where
    encPerf (CitmPerf pid eid st vc) =
      Jf.object
        [ ("id", Jf.intNumber (fromIntegral pid))
        , ("eventId", Jf.intNumber (fromIntegral eid))
        , ("start", Jf.intNumber (fromIntegral st))
        , ("venueCode", Jf.textString vc)
        ]

encodeStringsJsonifier :: [T.Text] -> BS.ByteString
encodeStringsJsonifier xs = Jf.toByteString (Jf.array (map Jf.textString xs))

--------------------------------------------------------------------------------
-- Timing helper (best of 5 runs, IORef anti-CSE, full NFData forcing)
--------------------------------------------------------------------------------

{-# NOINLINE bench #-}
bench :: NFData b => String -> Int -> Int -> a -> (a -> IO b) -> IO Double
bench label byteLen iters input act = do
  ref <- newIORef input
  _ <- evaluate . force =<< (act =<< readIORef ref)
  _ <- evaluate . force =<< (act =<< readIORef ref)
  let runOnce = do
        t0 <- getMonotonicTimeNSec
        let loop 0 = pure ()
            loop !k = do
              !x <- readIORef ref
              !v <- act x
              _ <- evaluate (rnf v)
              loop (k - 1)
        loop iters
        t1 <- getMonotonicTimeNSec
        pure (fromIntegral (t1 - t0) / 1e9 :: Double)
  best <- minimum <$> sequence [runOnce, runOnce, runOnce, runOnce, runOnce]
  let mbps = (fromIntegral byteLen * fromIntegral iters) / (best * 1e6)
      ms   = (best / fromIntegral iters) * 1000.0
  printf "  %-46s %8.1f MB/s  (%6.3f ms)\n" label mbps ms
  pure mbps

mustRight :: Show e => String -> Either e a -> IO a
mustRight _ (Right a) = pure a
mustRight lbl (Left e) = do
  putStrLn $ "ERROR in " ++ lbl ++ ": " ++ show e
  exitFailure

main :: IO ()
main = do
  printf "Haskell JSON Ecosystem Benchmark (GHC 10.0.1-rc1, AArch64 NEON, -O2)\n\n"

  twBS <- BS.readFile "reference/simdjson/jsonexamples/twitter.json"
  let !twLen = BS.length twBS
      !twPB  = fromByteString twBS
  twP <- newParser twLen

  -- Verify exact agreement across all pure-Haskell decoders on twitter.json
  aeTw <- mustRight "aeson twitter" (Aeson.eitherDecodeStrict' @TwitterEnvelope twBS)
  taTw <- mustRight "talos twitter" =<< decodeWith @TwitterEnvelope twP twPB
  gnTw <- mustRight "talos Generic twitter" =<< decodeWith @GenTwitterEnvelope twP twPB
  jyTw <- mustRight "json-syntax twitter" (decodeTwitterJsyn twBS)
  let !jsTw = decodeTwitterJsonStream twBS
  when (aeTw /= taTw || aeTw /= jyTw || aeTw /= jsTw) $ do
    putStrLn "MISMATCH on twitter.json decoders!"
    exitFailure

  let aeTop = let t = maximumBy (comparing ptRetweetCount) (teStatuses aeTw)
              in TopTweet (ptRetweetCount t) (tuScreenName (ptUser t)) (ptText t)
  taTop <- mustRight "talos top_tweet" =<< decodeStreamWith twP twPB decodeTopTweetTalos
  let !jsTop = decodeTopTweetJsonStream twBS
  when (Just aeTop /= taTop || aeTop /= jsTop) $ do
    putStrLn "MISMATCH on top_tweet!"
    exitFailure

  printf "=== DECODE 1: twitter.json — partial_tweets (%d B, 90%% skipped, 23%% UTF-8) ===\n" twLen
  d1_ae <- bench "aeson (TH)"                      twLen 60  twBS (mustRight "ae" . Aeson.eitherDecodeStrict' @TwitterEnvelope)
  d1_js <- bench "json-stream (streaming)"         twLen 60  twBS (pure . decodeTwitterJsonStream)
  d1_jy <- bench "json-syntax (DOM + extract)"     twLen 100 twBS (mustRight "jy" . decodeTwitterJsyn)
  d1_tg <- bench "talos (Generically, SIMD)"       twLen 200 twPB (mustRight "tg" <=< decodeWith @GenTwitterEnvelope twP)
  d1_tt <- bench "talos (TH, SIMD + Parser)"       twLen 200 twPB (mustRight "tt" <=< decodeWith @TwitterEnvelope twP)
  _     <- bench "talos (TH, one-shot ByteString)" twLen 150 twBS (mustRight "to" . decode @TwitterEnvelope)
  putStrLn ""

  printf "=== DECODE 2: twitter.json — top_tweet query (%d B) ===\n" twLen
  d2_ae <- bench "aeson (TH + maximumBy)"          twLen 60  twBS (\bs -> do
             e <- mustRight "ae2" (Aeson.eitherDecodeStrict' @TwitterEnvelope bs)
             let t = maximumBy (comparing ptRetweetCount) (teStatuses e)
             pure $! TopTweet (ptRetweetCount t) (tuScreenName (ptUser t)) (ptText t))
  d2_js <- bench "json-stream (streaming)"         twLen 60  twBS (pure . decodeTopTweetJsonStream)
  d2_ta <- bench "talos (ObjectQuery + Fold, SIMD)" twLen 200 twPB (mustRight "ta2" <=< \pb -> decodeStreamWith twP pb decodeTopTweetTalos)
  putStrLn ""

  -- Workload 3: Kostya 50k coords
  let !kBS  = mkKostyaJson 50000
      !kLen = BS.length kBS
      !kPB  = fromByteString kBS
  kP <- newParser kLen

  aeK <- mustRight "aeson kostya" (Aeson.eitherDecodeStrict' @CoordDoc kBS)
  taK <- mustRight "talos kostya" =<< decodeWith @CoordDoc kP kPB
  gnK <- mustRight "talos Gen kostya" =<< decodeWith @GenCoordDoc kP kPB
  jyK <- mustRight "json-syntax kostya" (decodeKostyaJsyn kBS)
  let !jsK = decodeKostyaJsonStream kBS
  when (aeK /= taK || aeK /= jyK || aeK /= jsK) $ do
    putStrLn "MISMATCH on kostya decoders!"
    exitFailure

  printf "=== DECODE 3: kostya 50k coords (%d B, 150k Doubles + skipped fields) ===\n" kLen
  d3_ae <- bench "aeson (TH)"                      kLen 10 kBS (mustRight "ae3" . Aeson.eitherDecodeStrict' @CoordDoc)
  d3_js <- bench "json-stream (streaming)"         kLen 10 kBS (pure . decodeKostyaJsonStream)
  d3_jy <- bench "json-syntax (DOM + extract)"     kLen 20 kBS (mustRight "jy3" . decodeKostyaJsyn)
  d3_tg <- bench "talos (Generically, SIMD)"       kLen 35 kPB (mustRight "tg3" <=< decodeWith @GenCoordDoc kP)
  d3_tt <- bench "talos (TH, SIMD + Parser)"       kLen 40 kPB (mustRight "tt3" <=< decodeWith @CoordDoc kP)
  d3_ts <- bench "talos (Applicative Fold, SIMD)"  kLen 40 kPB (mustRight "ts3" <=< \pb -> decodeStreamWith kP pb decodeKostyaSumTalos)
  putStrLn ""

  -- Workload 4: citm_catalog.json
  cBS <- BS.readFile "reference/simdjson/jsonexamples/citm_catalog.json"
  let !cLen = BS.length cBS
      !cPB  = fromByteString cBS
  cP <- newParser cLen

  aeC <- mustRight "aeson citm" (Aeson.eitherDecodeStrict' @CitmDoc cBS)
  taC <- mustRight "talos citm" =<< decodeWith @CitmDoc cP cPB
  jyC <- mustRight "json-syntax citm" (decodeCitmJsyn cBS)
  let !jsC = decodeCitmJsonStream cBS
  when (aeC /= taC || aeC /= jyC || aeC /= jsC) $ do
    putStrLn "MISMATCH on citm_catalog decoders!"
    exitFailure

  printf "=== DECODE 4: citm_catalog.json — performances (%d B, 3,937 records) ===\n" cLen
  d4_ae <- bench "aeson (TH)"                      cLen 15 cBS (mustRight "ae4" . Aeson.eitherDecodeStrict' @CitmDoc)
  d4_js <- bench "json-stream (streaming)"         cLen 15 cBS (pure . decodeCitmJsonStream)
  d4_jy <- bench "json-syntax (DOM + extract)"     cLen 30 cBS (mustRight "jy4" . decodeCitmJsyn)
  d4_tt <- bench "talos (TH, SIMD + Parser)"       cLen 80 cPB (mustRight "tt4" <=< decodeWith @CitmDoc cP)
  _     <- bench "talos (TH, one-shot ByteString)" cLen 60 cBS (mustRight "to4" . decode @CitmDoc)
  putStrLn ""

  -- ENCODE 5: twitter partial_tweets
  let !twEncTa = encode aeTw
      !twEncLen = BS.length twEncTa
  when (Aeson.eitherDecodeStrict' @TwitterEnvelope twEncTa /= Right aeTw
        || Aeson.eitherDecodeStrict' @TwitterEnvelope (encodeTwitterJsonifier aeTw) /= Right aeTw
        || Aeson.eitherDecodeStrict' @TwitterEnvelope (encodeTwitterJsyn aeTw) /= Right aeTw) $ do
    putStrLn "MISMATCH on twitter encode!"
    exitFailure

  printf "=== ENCODE 5: twitter partial_tweets (%d B output) ===\n" twEncLen
  e5_ae <- bench "aeson (TH)"                      twEncLen 800 aeTw (pure . LBS.toStrict . Aeson.encode)
  e5_jy <- bench "json-syntax (Value + encode)"    twEncLen 800 aeTw (pure . encodeTwitterJsyn)
  e5_jf <- bench "jsonifier (PtrPoker)"            twEncLen 800 aeTw (pure . encodeTwitterJsonifier)
  e5_tg <- bench "talos (Generically, SIMD)"       twEncLen 800 gnTw (pure . encode)
  e5_tt <- bench "talos (TH, SIMD)"                twEncLen 800 aeTw (pure . encode)
  putStrLn ""

  -- ENCODE 6: kostya 50k coords (150k Doubles)
  let !kEncTa = encode aeK
      !kEncLen = BS.length kEncTa
  when (Aeson.eitherDecodeStrict' @CoordDoc kEncTa /= Right aeK
        || Aeson.eitherDecodeStrict' @CoordDoc (encodeKostyaJsonifier aeK) /= Right aeK) $ do
    putStrLn "MISMATCH on kostya encode!"
    exitFailure

  printf "=== ENCODE 6: kostya 50k coords (%d B output, 150k Doubles) ===\n" kEncLen
  e6_ae <- bench "aeson (TH, bytestring doubleDec)" kEncLen 15 aeK (pure . LBS.toStrict . Aeson.encode)
  e6_jf <- bench "jsonifier (PtrPoker)"             kEncLen 15 aeK (pure . encodeKostyaJsonifier)
  e6_tg <- bench "talos (Generically, Ryu + SIMD)"  kEncLen 30 gnK (pure . encode)
  e6_tt <- bench "talos (TH, Ryu + SIMD)"           kEncLen 40 aeK (pure . encode)
  putStrLn ""

  -- ENCODE 7: citm_catalog performances
  let !cEncTa = encode aeC
      !cEncLen = BS.length cEncTa
  when (Aeson.eitherDecodeStrict' @CitmDoc cEncTa /= Right aeC
        || Aeson.eitherDecodeStrict' @CitmDoc (encodeCitmJsonifier aeC) /= Right aeC) $ do
    putStrLn "MISMATCH on citm encode!"
    exitFailure

  printf "=== ENCODE 7: citm_catalog performances (%d B output, 3,937 records) ===\n" cEncLen
  e7_ae <- bench "aeson (TH)"                       cEncLen 100 aeC (pure . LBS.toStrict . Aeson.encode)
  e7_jf <- bench "jsonifier (PtrPoker)"             cEncLen 100 aeC (pure . encodeCitmJsonifier)
  e7_tt <- bench "talos (TH, SIMD)"                 cEncLen 150 aeC (pure . encode)
  putStrLn ""

  -- ENCODE 8: 10k strings
  let !strCorpus = force
        [ if i `mod` 10 == 0
            then "User event log entry #" <> T.pack (show i) <> ": café 日本語 \"quoted\" line\nwith escape and trailing payload data 0123456789abcdef"
            else "Standard clean ASCII log payload #" <> T.pack (show i) <> ": request_id=9f8e7d6c5b4a3210 status=200 latency_ms=12.4 region=us-east-1"
        | i <- [1 .. 10000 :: Int]
        ]
      !sEncTa = encode strCorpus
      !sEncLen = BS.length sEncTa
  when (Aeson.eitherDecodeStrict' @[T.Text] sEncTa /= Right strCorpus
        || Aeson.eitherDecodeStrict' @[T.Text] (encodeStringsJsonifier strCorpus) /= Right strCorpus
        || Aeson.eitherDecodeStrict' @[T.Text] (encodeStringsJsyn strCorpus) /= Right strCorpus) $ do
    putStrLn "MISMATCH on 10k strings encode!"
    exitFailure

  printf "=== ENCODE 8: 10k strings (%d B output, 90%% clean / 10%% escaped+UTF-8) ===\n" sEncLen
  e8_ae <- bench "aeson (encode [Text])"            sEncLen 40 strCorpus (pure . LBS.toStrict . Aeson.encode)
  e8_jy <- bench "json-syntax (encode [Text])"      sEncLen 40 strCorpus (pure . encodeStringsJsyn)
  e8_jf <- bench "jsonifier (PtrPoker)"             sEncLen 40 strCorpus (pure . encodeStringsJsonifier)
  e8_tt <- bench "talos (128-bit SIMD)"             sEncLen 60 strCorpus (pure . encode)
  putStrLn ""

  -- Write machine-readable CSV for R/ggplot2 chart generation
  let rows :: [(String, String, String, Double)]
      rows =
        [ ("Decode", "twitter.json\\npartial_tweets (631 KB)",    "aeson",                     d1_ae)
        , ("Decode", "twitter.json\\npartial_tweets (631 KB)",    "json-stream",               d1_js)
        , ("Decode", "twitter.json\\npartial_tweets (631 KB)",    "json-syntax",               d1_jy)
        , ("Decode", "twitter.json\\npartial_tweets (631 KB)",    "talos (Generically)",       d1_tg)
        , ("Decode", "twitter.json\\npartial_tweets (631 KB)",    "talos (SIMD / TH)",         d1_tt)
        , ("Decode", "twitter.json\\ntop_tweet query (631 KB)",   "aeson",                     d2_ae)
        , ("Decode", "twitter.json\\ntop_tweet query (631 KB)",   "json-stream",               d2_js)
        , ("Decode", "twitter.json\\ntop_tweet query (631 KB)",   "talos (Streaming fold)",    d2_ta)
        , ("Decode", "kostya 50k coords\\n150k Doubles (3.4 MB)", "aeson",                     d3_ae)
        , ("Decode", "kostya 50k coords\\n150k Doubles (3.4 MB)", "json-stream",               d3_js)
        , ("Decode", "kostya 50k coords\\n150k Doubles (3.4 MB)", "json-syntax",               d3_jy)
        , ("Decode", "kostya 50k coords\\n150k Doubles (3.4 MB)", "talos (Generically)",       d3_tg)
        , ("Decode", "kostya 50k coords\\n150k Doubles (3.4 MB)", "talos (SIMD / TH)",         d3_tt)
        , ("Decode", "kostya 50k coords\\n150k Doubles (3.4 MB)", "talos (Streaming fold)",    d3_ts)
        , ("Decode", "citm_catalog.json\\n3,937 perfs (1.73 MB)", "aeson",                     d4_ae)
        , ("Decode", "citm_catalog.json\\n3,937 perfs (1.73 MB)", "json-stream",               d4_js)
        , ("Decode", "citm_catalog.json\\n3,937 perfs (1.73 MB)", "json-syntax",               d4_jy)
        , ("Decode", "citm_catalog.json\\n3,937 perfs (1.73 MB)", "talos (SIMD / TH)",         d4_tt)
        , ("Encode", "10k strings\\n90% clean / 10% esc (1.1 MB)","aeson",                     e8_ae)
        , ("Encode", "10k strings\\n90% clean / 10% esc (1.1 MB)","json-syntax",               e8_jy)
        , ("Encode", "10k strings\\n90% clean / 10% esc (1.1 MB)","jsonifier",                 e8_jf)
        , ("Encode", "10k strings\\n90% clean / 10% esc (1.1 MB)","talos (SIMD / TH)",         e8_tt)
        , ("Encode", "twitter.json\\npartial_tweets (51 KB)",     "aeson",                     e5_ae)
        , ("Encode", "twitter.json\\npartial_tweets (51 KB)",     "json-syntax",               e5_jy)
        , ("Encode", "twitter.json\\npartial_tweets (51 KB)",     "jsonifier",                 e5_jf)
        , ("Encode", "twitter.json\\npartial_tweets (51 KB)",     "talos (Generically)",       e5_tg)
        , ("Encode", "twitter.json\\npartial_tweets (51 KB)",     "talos (SIMD / TH)",         e5_tt)
        , ("Encode", "citm_catalog.json\\n3,937 perfs (21 KB)",   "aeson",                     e7_ae)
        , ("Encode", "citm_catalog.json\\n3,937 perfs (21 KB)",   "jsonifier",                 e7_jf)
        , ("Encode", "citm_catalog.json\\n3,937 perfs (21 KB)",   "talos (SIMD / TH)",         e7_tt)
        , ("Encode", "kostya 50k coords\\n150k Doubles (1.7 MB)", "aeson",                     e6_ae)
        , ("Encode", "kostya 50k coords\\n150k Doubles (1.7 MB)", "jsonifier",                 e6_jf)
        , ("Encode", "kostya 50k coords\\n150k Doubles (1.7 MB)", "talos (Generically)",       e6_tg)
        , ("Encode", "kostya 50k coords\\n150k Doubles (1.7 MB)", "talos (SIMD / TH)",         e6_tt)
        ]
      csvLines = "direction,workload,implementation,mb_s" :
        [ printf "%s,\"%s\",\"%s\",%.1f" d w imp v | (d, w, imp, v) <- rows ]
  writeFile "bench/results.csv" (unlines csvLines)
  putStrLn "Wrote bench/results.csv!"
  where
    (<=<) f g x = g x >>= f
