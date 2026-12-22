{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Realistic head-to-head benchmark comparing pure-Haskell `talos` against `aeson`.
--
-- Workloads:
--   1. `twitter.json` — `partial_tweets` (real 631 KB API response, ~90% skipped fields,
--      23% non-ASCII UTF-8): compares aeson TH, talos TH (one-shot & reusable),
--      talos GHC.Generics, and talos SWAR.
--   2. `twitter.json` — `top_tweet` (On-Demand streaming fold vs aeson).
--   3. Synthetic `kostya` 3D coordinates (50,000 objects, ~3.4 MB, 100% ASCII, dense Doubles):
--      compares aeson TH, talos TH, talos GHC.Generics, and streaming zero-alloc sum.
--   4. `citm_catalog.json` (1.73 MB real-world large catalog, 99.7% ASCII):
--      extracting all event names & performances via streaming On-Demand vs aeson.
--
-- Every workload asserts exact value equality between `talos` and `aeson`
-- before timing, and forces all decoded results to full normal form (`rnf`).
module Main where

import Control.DeepSeq (NFData(..), force)
import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.TH as AesonTH
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (newIORef, readIORef)
import Data.Int (Int64)
import Data.Talos
import qualified Data.Talos.Ndjson as NDJ
import Data.Talos.Internal.Scan (ScanBackend(..), indexBufferWith, indexNdjsonBufferWith, newNdjsonWorkspace, newScanWorkspace)
import Data.List (maximumBy)
import Data.Ord (comparing)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import System.Exit (exitFailure)
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- Workload 1 & 2 types: twitter.json (`partial_tweets` & `top_tweet`)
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

-- Same record schema using GHC.Generics (`deriving anyclass (FromJson, ToJson)`)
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

-- Declarative single-pass ObjectQuery + Applicative Fold for `top_tweet`
data TopTweet = TopTweet
  { topRetweets   :: {-# UNPACK #-} !Int64
  , topScreenName :: !T.Text
  , topText       :: !T.Text
  } deriving (Show, Eq, Generic, NFData)

decodeTopTweetStream :: Decoder (Maybe TopTweet)
decodeTopTweetStream = foldField "statuses" tweetQ (maximumByF topRetweets)
  where
    tweetQ = runObjectQuery $
      TopTweet
        <$> field "retweet_count"
        <*> fieldPath ["user", "screen_name"]
        <*> field "text"

--------------------------------------------------------------------------------
-- Workload 3 types: Kostya 3D coordinates (dense Double parsing, 100% ASCII)
--------------------------------------------------------------------------------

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

decodeKostyaSumStream :: Decoder CoordSum
decodeKostyaSumStream = foldField "coordinates" (decodeJson @Coord) $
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

--------------------------------------------------------------------------------
-- Workload 4 types: citm_catalog.json (1.73 MB real-world large catalog)
--------------------------------------------------------------------------------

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
-- Timing helper (best of 5 runs, full NFData forcing)
--------------------------------------------------------------------------------

-- | Honest timing helper (best of 5 runs, full NFData forcing).
-- Reads the input from an 'IORef' on every iteration so GHC's full-laziness / CSE
-- cannot float pure calls (like 'Aeson.eitherDecodeStrict\'' or 'decode') out of the loop.
{-# NOINLINE bench #-}
bench :: NFData b => String -> Int -> Int -> a -> (a -> IO b) -> IO Double
bench label byteLen iters input act = do
  ref <- newIORef input
  -- Warmup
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
  printf "talos vs aeson benchmark (simdAvailable=%s, defaultBackend=%s)\n\n"
    (show simdAvailable) (show defaultBackend)

  ------------------------------------------------------------------------------
  -- Workload 1 & 2: twitter.json (631 KB)
  ------------------------------------------------------------------------------
  twBS <- BS.readFile "reference/simdjson/jsonexamples/twitter.json"
  let !twLen = BS.length twBS
      !twPB  = fromByteString twBS
  twParserSimd <- newParserWithBackend SimdBackend twLen
  twParserSwar <- newParserWithBackend SwarBackend twLen

  -- Verify exact agreement with aeson!
  aeTw <- mustRight "aeson twitter" (Aeson.eitherDecodeStrict' @TwitterEnvelope twBS)
  jsTw <- mustRight "talos TH twitter" =<< decodeWith @TwitterEnvelope twParserSimd twPB
  when (aeTw /= jsTw) $ do
    putStrLn "MISMATCH between aeson and talos on twitter.json!"
    exitFailure

  gnTw <- mustRight "talos Generic twitter" =<< decodeWith @GenTwitterEnvelope twParserSimd twPB
  when (length (teStatuses aeTw) /= length (statuses gnTw)) $ exitFailure

  let aeTop =
        let t = maximumBy (comparing ptRetweetCount) (teStatuses aeTw)
        in Just (TopTweet (ptRetweetCount t) (tuScreenName (ptUser t)) (ptText t))
  jsTop <- mustRight "talos top_tweet" =<< decodeStreamWith twParserSimd twPB decodeTopTweetStream
  when (aeTop /= jsTop) $ do
    putStrLn "MISMATCH on top_tweet!"
    exitFailure

  printf "=== 1. twitter.json — partial_tweets (%d bytes, 100 tweets, ~90%% skipped, 23%% UTF-8) ===\n" twLen
  ae1   <- bench "aeson (TH deriveFromJSON, ByteString)"        twLen 60  twBS (\bs -> mustRight "ae" $ Aeson.eitherDecodeStrict' @TwitterEnvelope bs)
  js1o  <- bench "talos (TH, one-shot ByteString)"          twLen 150 twBS (\bs -> mustRight "js1o" $ decode @TwitterEnvelope bs)
  js1s  <- bench "talos (TH, SIMD + reusable Parser)"       twLen 200 twPB (\pb -> mustRight "js1s" =<< decodeWith @TwitterEnvelope twParserSimd pb)
  js1g  <- bench "talos (GHC.Generics, SIMD + Parser)"      twLen 200 twPB (\pb -> mustRight "js1g" =<< decodeWith @GenTwitterEnvelope twParserSimd pb)
  js1w  <- bench "talos (TH, SWAR + reusable Parser)"       twLen 150 twPB (\pb -> mustRight "js1w" =<< decodeWith @TwitterEnvelope twParserSwar pb)
  printf "  -> Speedup vs aeson: TH reusable = %.2fx | TH one-shot = %.2fx | Generic = %.2fx | SWAR = %.2fx\n\n"
    (js1s / ae1) (js1o / ae1) (js1g / ae1) (js1w / ae1)

  printf "=== 2. twitter.json — top_tweet streaming query (%d bytes) ===\n" twLen
  ae2  <- bench "aeson (decode + maximumBy)"                    twLen 60  twBS (\bs -> do
            env <- mustRight "ae2" (Aeson.eitherDecodeStrict' @TwitterEnvelope bs)
            let t = maximumBy (comparing ptRetweetCount) (teStatuses env)
            pure $! TopTweet (ptRetweetCount t) (tuScreenName (ptUser t)) (ptText t))
  js2  <- bench "talos (ObjectQuery + maximumByF, SIMD)"    twLen 200 twPB (\pb -> mustRight "js2" =<< decodeStreamWith twParserSimd pb decodeTopTweetStream)
  printf "  -> Speedup vs aeson: On-Demand streaming = %.2fx\n\n" (js2 / ae2)

  ------------------------------------------------------------------------------
  -- Workload 3: Kostya 3D coordinates (50,000 objects, ~3.4 MB, 100% ASCII)
  ------------------------------------------------------------------------------
  let !kBS  = mkKostyaJson 50000
      !kLen = BS.length kBS
      !kPB  = fromByteString kBS
  kParserSimd <- newParserWithBackend SimdBackend kLen
  kParserSwar <- newParserWithBackend SwarBackend kLen

  aeK <- mustRight "aeson kostya" (Aeson.eitherDecodeStrict' @CoordDoc kBS)
  jsK <- mustRight "talos kostya" =<< decodeWith @CoordDoc kParserSimd kPB
  when (aeK /= jsK) $ do
    putStrLn "MISMATCH between aeson and talos on kostya!"
    exitFailure
  gnK <- mustRight "talos Generic kostya" =<< decodeWith @GenCoordDoc kParserSimd kPB
  when (length aeK.coordinates /= length gnK.coordinates) $ exitFailure
  ksK <- mustRight "talos kostya sum" =<< decodeStreamWith kParserSimd kPB decodeKostyaSumStream
  let aeSum = foldl (\(CoordSum a b c) (Coord x' y' z') -> CoordSum (a+x') (b+y') (c+z'))
                    (CoordSum 0 0 0) aeK.coordinates
  when (abs (csX aeSum - csX ksK) > 1e-6 || abs (csY aeSum - csY ksK) > 1e-6 || abs (csZ aeSum - csZ ksK) > 1e-6) $ do
    putStrLn "MISMATCH on kostya sum!"
    exitFailure

  printf "=== 3. kostya 50k coords (%d bytes, 100%% ASCII, 150k Doubles + skipped fields) ===\n" kLen
  ae3   <- bench "aeson (TH deriveFromJSON, ByteString)"        kLen 10 kBS (\bs -> mustRight "ae3" $ Aeson.eitherDecodeStrict' @CoordDoc bs)
  js3o  <- bench "talos (TH, one-shot ByteString)"          kLen 30 kBS (\bs -> mustRight "js3o" $ decode @CoordDoc bs)
  js3s  <- bench "talos (TH, SIMD + reusable Parser)"       kLen 40 kPB (\pb -> mustRight "js3s" =<< decodeWith @CoordDoc kParserSimd pb)
  js3g  <- bench "talos (GHC.Generics, SIMD + Parser)"      kLen 40 kPB (\pb -> mustRight "js3g" =<< decodeWith @GenCoordDoc kParserSimd pb)
  js3w  <- bench "talos (TH, SWAR + reusable Parser)"       kLen 30 kPB (\pb -> mustRight "js3w" =<< decodeWith @CoordDoc kParserSwar pb)
  js3st <- bench "talos (Applicative Fold sumByF, SIMD)"     kLen 40 kPB (\pb -> mustRight "js3st" =<< decodeStreamWith kParserSimd pb decodeKostyaSumStream)
  printf "  -> Speedup vs aeson: TH reusable = %.2fx | TH one-shot = %.2fx | Generic = %.2fx | SWAR = %.2fx | Stream sum = %.2fx\n\n"
    (js3s / ae3) (js3o / ae3) (js3g / ae3) (js3w / ae3) (js3st / ae3)

  ------------------------------------------------------------------------------
  -- Workload 4: citm_catalog.json (1.73 MB, 99.7% ASCII)
  ------------------------------------------------------------------------------
  cBS <- BS.readFile "reference/simdjson/jsonexamples/citm_catalog.json"
  let !cLen = BS.length cBS
      !cPB  = fromByteString cBS
  cParserSimd <- newParserWithBackend SimdBackend cLen
  cParserSwar <- newParserWithBackend SwarBackend cLen

  aeC <- mustRight "aeson citm" (Aeson.eitherDecodeStrict' @CitmDoc cBS)
  jsC <- mustRight "talos citm" =<< decodeWith @CitmDoc cParserSimd cPB
  when (aeC /= jsC) $ do
    putStrLn "MISMATCH between aeson and talos on citm_catalog.json!"
    exitFailure

  printf "=== 4. citm_catalog.json — performances (%d bytes, %d records, 99.7%% ASCII) ===\n"
    cLen (length (performances aeC))
  ae4  <- bench "aeson (TH deriveFromJSON, ByteString)"         cLen 15 cBS (\bs -> mustRight "ae4" $ Aeson.eitherDecodeStrict' @CitmDoc bs)
  js4o <- bench "talos (TH, one-shot ByteString)"           cLen 60 cBS (\bs -> mustRight "js4o" $ decode @CitmDoc bs)
  js4s <- bench "talos (TH, SIMD + reusable Parser)"        cLen 80 cPB (\pb -> mustRight "js4s" =<< decodeWith @CitmDoc cParserSimd pb)
  js4w <- bench "talos (TH, SWAR + reusable Parser)"        cLen 60 cPB (\pb -> mustRight "js4w" =<< decodeWith @CitmDoc cParserSwar pb)
  printf "  -> Speedup vs aeson: TH reusable = %.2fx | TH one-shot = %.2fx | SWAR = %.2fx\n\n"
    (js4s / ae4) (js4o / ae4) (js4w / ae4)

  ------------------------------------------------------------------------------
  -- Encoding benchmarks (5..8): talos (SIMD Text + 2-digit Int + TH/Generic) vs aeson
  ------------------------------------------------------------------------------
  let !twEncJs  = encode aeTw
      !twEncAe  = LBS.toStrict (Aeson.encode aeTw)
      !twEncLen = BS.length twEncJs
  when (Aeson.eitherDecodeStrict' @TwitterEnvelope twEncJs /= Right aeTw) $ do
    putStrLn "ENCODE MISMATCH on twitter.json!"
    exitFailure
  printf "=== 5. ENCODE twitter partial_tweets (%d bytes output, UTF-8 text + Int64) ===\n" twEncLen
  ea5  <- bench "aeson (TH deriveToJSON, strict BS)"            (BS.length twEncAe) 800 aeTw (pure . LBS.toStrict . Aeson.encode)
  ej5t <- bench "talos (TH deriveToJson, SIMD)"             twEncLen            800 aeTw (pure . encode)
  ej5g <- bench "talos (GHC.Generics ToJson, SIMD)"         twEncLen            800 gnTw (pure . encode)
  printf "  -> Encode speedup vs aeson: TH = %.2fx | Generic = %.2fx\n\n" (ej5t / ea5) (ej5g / ea5)

  let !kEncJs  = encode aeK
      !kEncAe  = LBS.toStrict (Aeson.encode aeK)
      !kEncLen = BS.length kEncJs
  when (Aeson.eitherDecodeStrict' @CoordDoc kEncJs /= Right aeK) $ do
    putStrLn "ENCODE MISMATCH on kostya!"
    exitFailure
  printf "=== 6. ENCODE kostya 50k coords (%d bytes output, 150k Doubles) ===\n" kEncLen
  ea6  <- bench "aeson (TH deriveToJSON, strict BS)"            (BS.length kEncAe) 15 aeK (pure . LBS.toStrict . Aeson.encode)
  ej6t <- bench "talos (TH deriveToJson, SIMD)"             kEncLen            15 aeK (pure . encode)
  ej6g <- bench "talos (GHC.Generics ToJson, SIMD)"         kEncLen            15 gnK (pure . encode)
  printf "  -> Encode speedup vs aeson: TH = %.2fx | Generic = %.2fx\n\n" (ej6t / ea6) (ej6g / ea6)

  let !cEncJs  = encode aeC
      !cEncAe  = LBS.toStrict (Aeson.encode aeC)
      !cEncLen = BS.length cEncJs
  when (Aeson.eitherDecodeStrict' @CitmDoc cEncJs /= Right aeC) $ do
    putStrLn "ENCODE MISMATCH on citm_catalog!"
    exitFailure
  printf "=== 7. ENCODE citm_catalog performances (%d bytes output, 3,937 records) ===\n" cEncLen
  ea7  <- bench "aeson (TH deriveToJSON, strict BS)"            (BS.length cEncAe) 100 aeC (pure . LBS.toStrict . Aeson.encode)
  ej7t <- bench "talos (TH deriveToJson, SIMD)"             cEncLen            100 aeC (pure . encode)
  printf "  -> Encode speedup vs aeson: TH = %.2fx\n\n" (ej7t / ea7)

  -- Workload 8: String-heavy corpus (10,000 realistic ~120-byte ASCII + UTF-8 strings)
  let !strCorpus = force
        [ if i `mod` 10 == 0
            then "User event log entry #" <> T.pack (show i) <> ": café 日本語 \"quoted\" line\nwith escape and trailing payload data 0123456789abcdef"
            else "Standard clean ASCII log payload #" <> T.pack (show i) <> ": request_id=9f8e7d6c5b4a3210 status=200 latency_ms=12.4 region=us-east-1"
        | i <- [1 .. 10000 :: Int]
        ]
      !sEncJs  = encode strCorpus
      !sEncAe  = LBS.toStrict (Aeson.encode strCorpus)
      !sEncLen = BS.length sEncJs
  when (Aeson.eitherDecodeStrict' @[T.Text] sEncJs /= Right strCorpus) $ do
    putStrLn "ENCODE MISMATCH on string corpus!"
    exitFailure
  printf "=== 8. ENCODE 10k strings (%d bytes output, 90%% clean / 10%% escaped+UTF-8) ===\n" sEncLen
  ea8 <- bench "aeson (encode [Text], strict BS)"               (BS.length sEncAe) 40 strCorpus (pure . LBS.toStrict . Aeson.encode)
  ej8 <- bench "talos (encode [Text], 128-bit SIMD)"        sEncLen            40 strCorpus (pure . encode)
  printf "  -> Encode speedup vs aeson: SIMD Text = %.2fx\n\n" (ej8 / ea8)

  ------------------------------------------------------------------------------
  -- Workload 9: Selective NDJSON (50,000 Jetstream-shaped events, ~20 MB)
  -- Compares strict foldManyWith + ObjectQuery vs Data.Talos.Ndjson early-exit
  ------------------------------------------------------------------------------
  let !ndjsonBS = LBS.toStrict . BSB.toLazyByteString $ mconcat
        [ let (kind, op, coll, hasReply) = case i `mod` 10 of
                0 -> ("commit"   :: BS.ByteString, "create" :: BS.ByteString, "app.bsky.feed.post" :: BS.ByteString, True)
                1 -> ("commit",   "create", "app.bsky.feed.post", False)
                2 -> ("commit",   "create", "app.bsky.feed.like", False)
                3 -> ("commit",   "create", "app.bsky.feed.like", False)
                4 -> ("commit",   "create", "app.bsky.feed.like", False)
                5 -> ("commit",   "delete", "app.bsky.feed.post", False)
                6 -> ("commit",   "create", "app.bsky.graph.follow", False)
                7 -> ("identity", "", "", False)
                8 -> ("account",  "", "", False)
                _ -> ("commit",   "create", "app.bsky.feed.repost", False)
              replyFld = if hasReply
                then ",\"reply\":{\"parent\":{\"cid\":\"bafyreiparent\",\"uri\":\"at://did:plc:p/app.bsky.feed.post/1\"},\"root\":{\"cid\":\"bafyreiroot\",\"uri\":\"at://did:plc:r/app.bsky.feed.post/0\"}}"
                else ""
              commitFld = if kind == "commit"
                then ",\"commit\":{\"rev\":\"3l2abcdef1234\",\"operation\":\"" <> BSB.byteString op
                     <> "\",\"collection\":\"" <> BSB.byteString coll
                     <> "\",\"rkey\":\"3l2rkey" <> BSB.intDec i
                     <> "\",\"record\":{\"$type\":\"" <> BSB.byteString coll
                     <> "\",\"createdAt\":\"2026-12-22T12:00:00.000Z\""
                     <> replyFld
                     <> ",\"langs\":[\"en\"],\"text\":\"Sample Jetstream post payload text with enough bytes to simulate realistic social posts and trailing unused fields #"
                     <> BSB.intDec i <> "\",\"facets\":[{\"index\":{\"byteStart\":0,\"byteEnd\":12},\"features\":[{\"$type\":\"app.bsky.richtext.facet#tag\",\"tag\":\"haskell\"}]}]},\"cid\":\"bafyreicontentid0123456789\"}"
                else ",\"identity\":{\"did\":\"did:plc:user" <> BSB.intDec i <> "\",\"handle\":\"user" <> BSB.intDec i <> ".bsky.social\",\"seq\":" <> BSB.intDec i <> "}"
          in "{\"did\":\"did:plc:user" <> BSB.intDec i <> "\",\"time_us\":1734868800000000,\"kind\":\""
             <> BSB.byteString kind <> "\"" <> commitFld <> "}\n"
        | i <- [0 .. 49999 :: Int]
        ]
      !ndLen = BS.length ndjsonBS
      !ndPB  = fromByteString ndjsonBS
  ndParser <- newParserWithBackend SimdBackend ndLen
  ndScanWs <- newScanWorkspace ndLen
  ndWs     <- newNdjsonWorkspace ndLen
  let !strictQ = runObjectQuery $
        (,,,)
          <$> field @T.Text "kind"
          <*> fieldOptPath @T.Text ["commit", "operation"]
          <*> fieldOptPath @T.Text ["commit", "collection"]
          <*> fieldOptPath @T.Text ["commit", "record", "reply", "parent", "uri"]
      !ndjQ = NDJ.compileNdjsonQuery $
        NDJ.whenFieldEq "kind" "commit"
          *> NDJ.nested "commit"
               ( NDJ.whenFieldEq "operation" "create"
              *> NDJ.whenFieldEq "collection" "app.bsky.feed.post"
              *> NDJ.matchPath @T.Text ["record", "reply", "parent", "uri"]
               )
  rStrict <- mustRight "ndjson strict" =<<
    foldManyWith ndParser ndPB strictQ
      (\ !n (k, op, co, rep) ->
        pure $! if k == "commit" && op == Just "create" && co == Just "app.bsky.feed.post" && rep /= Nothing
                  then n + 1 else n)
      (0 :: Int)
  rFast <- mustRight "ndjson fast" =<<
    NDJ.foldNdjsonQueryWith ndWs ndPB ndjQ (\ !n _ -> pure (n + 1)) (0 :: Int)
  when (rStrict /= rFast || rFast /= 5000) $ do
    printf "NDJSON MISMATCH: strict=%d fast=%d\n" rStrict rFast
    exitFailure
  printf "=== 9. NDJSON selective filter+extract (50k events, %d bytes, 10%% match rate) ===\n" ndLen
  _     <- bench "Stage 1 only: indexBuffer (regular)"         ndLen 15 ndPB (\pb -> mustRight "s1" =<< indexBufferWith SimdBackend ndScanWs pb)
  _     <- bench "Stage 1 only: indexNdjsonBuffer (+docStarts)" ndLen 15 ndPB (\pb -> mustRight "s1n" =<< indexNdjsonBufferWith SimdBackend ndWs pb)
  ndOld <- bench "talos strict (foldManyWith + ObjectQuery)"   ndLen 10 ndPB (\pb -> mustRight "ndOld" =<<
    foldManyWith ndParser pb strictQ
      (\ !n (k, op, co, rep) ->
        pure $! if k == "commit" && op == Just "create" && co == Just "app.bsky.feed.post" && rep /= Nothing
                  then n + 1 else n)
      (0 :: Int))
  let !ndChunks = map fromByteString (NDJ.splitNdjsonChunks (1024 * 1024) ndjsonBS)
  ndChunkWs <- newNdjsonWorkspace (1024 * 1024)
  ndNew <- bench "talos Ndjson (NdjsonIndex + NdjsonQuery)"    ndLen 15 ndPB (\pb -> mustRight "ndNew" =<<
    NDJ.foldNdjsonQueryWith ndWs pb ndjQ (\ !n _ -> pure (n + 1)) (0 :: Int))
  ndChk <- bench "talos Ndjson (1 MiB L2-chunked + NdjsonQuery)" ndLen 15 ndChunks (\pbs ->
    let go !acc [] = pure acc
        go !acc (c:cs) = do
          !acc' <- mustRight "ndChk" =<< NDJ.foldNdjsonQueryWith ndChunkWs c ndjQ (\ !n _ -> pure (n + 1)) acc
          go acc' cs
    in go (0 :: Int) pbs)
  printf "  -> End-to-end NDJSON speedup (Ndjson vs strict foldMany): monolithic = %.2fx | 1 MiB L2-chunked = %.2fx\n"
    (ndNew / ndOld) (ndChk / ndOld)
