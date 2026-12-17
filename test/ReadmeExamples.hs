{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- | Executable verification suite for all code snippets in @README.md@.
--
-- Runs as @cabal test talos-readme-examples@ (and in CI) to guarantee BOTH:
--
-- 1. Every runnable README example compiles against the current API and
--    produces the documented output.
-- 2. Every fenced @\`\`\`haskell@ block in @README.md@ stays verbatim in sync
--    with these compiled test modules (so editing @README.md@ without updating
--    the test immediately fails CI).
module Main where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.Int (Int64)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as M
import Data.Talos (decodeText)
import qualified Data.Talos.Encode.Do as J
import Data.Talos.Prelude
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import ReadmeTweetSummary (TweetSummary(TweetSummary))
import System.Directory (doesFileExist)
import System.Exit (exitFailure)

--------------------------------------------------------------------------------
-- 1. QuickStart: Event ADT
--------------------------------------------------------------------------------

data Event
  = Ping
  | Move { x :: !Int64, y :: !Int64, label :: !(Maybe Text) }
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson) via (Generically Event)

--------------------------------------------------------------------------------
-- 2. Deriving: Custom Options, Template Haskell, Type-level Projections
--------------------------------------------------------------------------------

data MyType
  = MtPing
  | MtItem { mtUserId :: !Int64, mtNote :: !(Maybe Text) }
  deriving stock (Show, Eq, Generic)

opts :: Options
opts = defaultOptions
  { fieldLabelModifier  = camelToSnake . drop 2
  , omitNothingFields   = True
  , rejectUnknownFields = True
  , rejectDuplicateKeys = True
  , sumEncoding         = InternallyTagged "type" "data"
  }

instance FromJson MyType where
  decodeJson = genericDecodeJsonWith opts

instance ToJson MyType where
  toEncoding = genericToEncodingWith opts

data MyRecord = MyRecord
  { mrUserId :: !Int64
  , mrActive :: !Bool
  } deriving stock (Show, Eq, Generic)

$(deriveJson defaultOptions { fieldLabelModifier = camelToSnake . drop 2 } ''MyRecord)

--------------------------------------------------------------------------------
-- 3. Streaming Folds & Declarative Queries
--------------------------------------------------------------------------------

data Tweet = Tweet
  { retweet_count :: !Int64
  , user          :: !(At "screen_name" Text)
  , text          :: !Text
  } deriving stock (Show, Eq, Generic)
    deriving FromJson via (Generically Tweet)

-- Compute count, mean retweets, and the most-retweeted tweet in ONE pass:
decodeTweetStats :: Decoder (Int, Maybe Double, Maybe Tweet)
decodeTweetStats = foldField "statuses" decodeJson $
  (,,) <$> lengthF
       <*> meanByF (fromIntegral . retweet_count)
       <*> maximumByF retweet_count

data FlatTweet = FlatTweet
  { ftUserId     :: !Int64
  , ftScreenName :: !Text
  , ftNickname   :: !(Maybe Text)
  , ftRetweets   :: !Int64
  , ftText       :: !Text
  } deriving (Show, Eq)

flatTweetDecoder :: Decoder FlatTweet
flatTweetDecoder = runObjectQuery $
  FlatTweet
    <$> fieldPath ["user", "id"]
    <*> fieldPath ["user", "screen_name"]
    <*> fieldOptPath ["user", "nickname"]      -- Nothing if absent, or if "user" is absent/null
    <*> field "retweet_count"
    <*> field "text"

--------------------------------------------------------------------------------
-- 4. Effectful Decoding: DecoderT + ObjectQueryT + FoldM (ReaderT ref resolution)
--------------------------------------------------------------------------------

type Catalog = M.Map Int64 Text

data Order = Order
  { orderId      :: !Int64
  , orderProduct :: !Text   -- resolved directly from product_id against Catalog!
  , orderQty     :: !Int64
  } deriving (Show, Eq)

decodeOrders :: DecoderT (ReaderT Catalog (Either Text)) [Order]
decodeOrders = foldFieldM "orders" orderQ (generalizeFold toListF)
  where
    orderQ = runObjectQueryT $
      Order
        <$> fieldT "id"
        <*> fieldWithT "product_id" (do
              pid <- liftDecoder decodeJson
              cat <- lift ask
              case M.lookup pid cat of
                Just name -> pure name
                Nothing   -> lift (lift (Left ("Unknown product: " <> T.pack (show pid)))))
        <*> fieldT "qty"

--------------------------------------------------------------------------------
-- 5. Manual Encoding: Fields / Elems & QualifiedDo
--------------------------------------------------------------------------------

data User = User { userId :: !Int64, userName :: !Text, userBio :: !(Maybe Text) }

instance ToJson User where
  toEncoding u = J.object J.do
    "id"          .= userId u
    "screen_name" .= userName u
    J.omitNothing "bio" (userBio u)

-- Heterogeneous arrays use the same J.do syntax with J.item:
encodeRow :: Int64 -> Text -> Bool -> Encoding
encodeRow n label ok = J.array J.do
  J.item n
  J.item label
  J.item ok

--------------------------------------------------------------------------------
-- 6. Streaming Interop API typecheck (conduit / pipes sketches in README.md)
--------------------------------------------------------------------------------

-- Verify the exact incremental NDJSON combinators referenced in README.md's
-- conduit/pipes sketches still exist with the documented signatures.
checkStreamingInteropApi :: Parser -> Decoder a -> BS.ByteString -> IO ()
checkStreamingInteropApi parser dec chunk = do
  let c0 = emptyNdjsonCarry
  _ <- feedNdjsonChunk parser c0 chunk dec
  _ <- finishNdjson parser c0 dec
  _ <- feedNdjsonChunkLenient parser c0 chunk dec
  _ <- finishNdjsonLenient parser c0 dec
  pure ()

--------------------------------------------------------------------------------
-- 7. README.md fenced haskell block sync checker
--------------------------------------------------------------------------------

data CodeBlock = CodeBlock
  { cbIndex :: !Int
  , cbLine  :: !Int
  , cbLines :: ![String]
  }

-- | Extract every @\`\`\`haskell@ fenced code block from markdown text.
extractHaskellBlocks :: String -> [CodeBlock]
extractHaskellBlocks = go 1 1 Nothing . lines
  where
    go _ _ _ [] = []
    go lineNo idx Nothing (l:ls)
      | dropWhile isSpace l == "```haskell" =
          go (lineNo + 1) idx (Just (lineNo, [])) ls
      | otherwise =
          go (lineNo + 1) idx Nothing ls
    go lineNo idx (Just (startLine, acc)) (l:ls)
      | dropWhile isSpace l == "```" =
          CodeBlock idx startLine (reverse acc)
            : go (lineNo + 1) (idx + 1) Nothing ls
      | otherwise =
          go (lineNo + 1) idx (Just (startLine, l : acc)) ls

-- | Strip inline @-- ...@ comments (ignoring @--@ inside string literals).
stripInlineComment :: String -> String
stripInlineComment = go False
  where
    go _ [] = []
    go False ('-':'-':_) = []
    go False ('"':cs)    = '"' : go True cs
    go True ('\\':c:cs)  = '\\' : c : go True cs
    go True ('"':cs)     = '"' : go False cs
    go inStr (c:cs)      = c : go inStr cs

-- | Normalize a code line for comparison: drop inline comments and collapse runs
-- of whitespace so alignment padding never causes false positives while every
-- identifier, operator, type, and literal is checked verbatim.
normalizeLine :: String -> String
normalizeLine = unwords . words . stripInlineComment

isCodeLine :: String -> Bool
isCodeLine s =
  let n = normalizeLine s
  in not (null n)
     && not ("{-#" `isPrefixOf` n)
     && not ("import " `isPrefixOf` n)

-- | Check whether @needle@ appears as a contiguous subsequence of @haystack@.
isContiguousSubseq :: Eq a => [a] -> [a] -> Bool
isContiguousSubseq [] _ = True
isContiguousSubseq _ [] = False
isContiguousSubseq needle hs@(_:rest)
  | needle `isPrefixOf` hs = True
  | otherwise              = isContiguousSubseq needle rest

verifyReadmeSync :: IO ()
verifyReadmeSync = do
  hasReadme <- doesFileExist "README.md"
  hasMain   <- doesFileExist "test/ReadmeExamples.hs"
  hasTweet  <- doesFileExist "test/ReadmeTweetSummary.hs"
  if not (hasReadme && hasMain && hasTweet)
    then putStrLn "Skipping README.md markdown sync check (running from standalone sdist tarball)."
    else do
      readmeTxt <- readFile "README.md"
      mainTxt   <- readFile "test/ReadmeExamples.hs"
      tweetTxt  <- readFile "test/ReadmeTweetSummary.hs"
      let blocks = extractHaskellBlocks readmeTxt
          compiledSources =
            [ map normalizeLine (filter isCodeLine (lines mainTxt))
            , map normalizeLine (filter isCodeLine (lines tweetTxt))
            ]
          allCompiledText = unlines (map unlines compiledSources)
      when (null blocks) $ do
        putStrLn "README SYNC CHECK FAILED: found 0 ```haskell blocks in README.md."
        exitFailure
      forM_ blocks $ \blk -> do
        let isExternalSketch =
              any (\l -> "import Data.Conduit" `isInfixOf` l || "import Pipes" `isInfixOf` l) (cbLines blk)
            codeLines = map normalizeLine (filter isCodeLine (cbLines blk))
        if isExternalSketch
          then do
            -- External streaming library sketch (conduit / pipes): verify every
            -- talos NDJSON function referenced in the sketch is compiled & tested.
            let talosSyms =
                  filter (`isInfixOf` unlines (cbLines blk))
                    [ "emptyNdjsonCarry", "feedNdjsonChunk", "finishNdjson"
                    , "feedNdjsonChunkLenient", "finishNdjsonLenient"
                    ]
            forM_ talosSyms $ \sym ->
              unless (sym `isInfixOf` allCompiledText) $ do
                putStrLn $ "README SYNC FAILED (block #" ++ show (cbIndex blk)
                  ++ " at README.md:" ++ show (cbLine blk) ++ "): symbol '" ++ sym ++ "' not verified."
                exitFailure
          else do
            let matched = any (isContiguousSubseq codeLines) compiledSources
            unless matched $ do
              putStrLn $ "README SYNC FAILED (block #" ++ show (cbIndex blk)
                ++ " at README.md:" ++ show (cbLine blk) ++ "):"
              putStrLn "  Normalized code lines not found verbatim in test/ReadmeExamples.hs or test/ReadmeTweetSummary.hs:"
              mapM_ (\l -> putStrLn ("    " ++ l)) codeLines
              exitFailure
      putStrLn $ "Verified sync for all " ++ show (length blocks) ++ " fenced ```haskell blocks in README.md."

--------------------------------------------------------------------------------
-- Runner
--------------------------------------------------------------------------------

assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq msg expected actual =
  unless (expected == actual) $ do
    putStrLn $ "README EXAMPLE FAILED (" ++ msg ++ "):"
    putStrLn $ "  expected: " ++ show expected
    putStrLn $ "  actual:   " ++ show actual
    exitFailure

-- | Local helper mirroring the README QuickStart & error-formatting blocks
-- verbatim so every line is compiled and type-checked.
_readmeSnippetTypecheck :: (Event -> IO ()) -> IO ()
_readmeSnippetTypecheck handleEvent = do
  let ev = Move { x = 10, y = 25, label = Just "player-1" }
  let bytes = encode ev
  case decode @Event bytes of
    Right val -> print val
    Left err  -> putStrLn (show err)

  case decode @Event bytes of
    Right ev -> handleEvent ev
    Left err -> TIO.putStrLn (formatJsonErrorWith ansiFormatOptions "request.json" bytes err)

main :: IO ()
main = do
  -- 0. Verify every ```haskell block in README.md matches the compiled code here
  verifyReadmeSync

  -- 1. QuickStart
  let ev = Move { x = 10, y = 25, label = Just "player-1" }
      evBytes = encode ev
  assertEq "QuickStart encode" "{\"Move\":{\"x\":10,\"y\":25,\"label\":\"player-1\"}}" evBytes
  assertEq "QuickStart decode" (Right ev) (decode @Event evBytes)

  -- 2. Custom Options + Generics (InternallyTagged)
  let mt = MtItem 7 Nothing
  assertEq "Custom Options encode" "{\"type\":\"MtItem\",\"user_id\":7}" (encode mt)
  assertEq "Custom Options decode" (Right mt) (decode @MyType (encode mt))

  -- 3. Template Haskell deriveJson
  let mr = MyRecord 42 True
  assertEq "TH encode" "{\"user_id\":42,\"active\":true}" (encode mr)
  assertEq "TH decode" (Right mr) (decode @MyRecord (encode mr))

  -- 4. Type-level projections (TweetSummary)
  let summaryBytes = "{\"retweet_count\":12,\"user\":{\"screen_name\":\"ada\"},\"source\":{\"app\":\"web\"},\"primaryTag\":[\"haskell\",\"simd\"],\"region\":{\"geo\":{\"country\":\"UK\"}}}"
  assertEq "TweetSummary At/AtOpt/AtIndex/AtPath"
    (Right (TweetSummary 12 (At "ada") (AtOpt (Just "web")) (AtIndex "haskell") (AtPath "UK")))
    (decode @TweetSummary summaryBytes)

  -- 5. Streaming Folds & ObjectQuery over README JSON payload
  let bs :: BS.ByteString
      bs = TE.encodeUtf8 $ mconcat
        [ "{\"meta\":{\"api_version\":2,\"cursor\":\"eyJwYWdlIjoxfQ==\"},\"statuses\":["
        , "{\"id\":101,\"retweet_count\":14,\"lang\":\"en\",\"text\":\"where my analytic engine heads at?\",\"user\":{\"id\":7,\"screen_name\":\"ada\",\"followers\":1200}},"
        , "{\"id\":102,\"retweet_count\":82,\"lang\":\"en\",\"text\":\"you can just walk out\",\"user\":{\"id\":9,\"screen_name\":\"grace\",\"followers\":4500}},"
        , "{\"id\":103,\"retweet_count\":5,\"lang\":\"ja\",\"text\":\"速い JSON\",\"user\":{\"id\":7,\"screen_name\":\"ada\",\"followers\":1200}}"
        , "]}"
        ]

  let ptrRes =
        decodeStream (fromByteString bs) (atPointerText "/statuses/0/user/screen_name" decodeText)
  assertEq "JSON Pointer" (Right ("ada" :: Text)) ptrRes

  assertEq "Streaming Fold stats"
    (Right (3, Just (101.0 / 3.0), Just (Tweet 82 (At "grace") "you can just walk out")))
    (decodeStream (fromByteString bs) decodeTweetStats)

  assertEq "ObjectQuery + filterF"
    (Right [ FlatTweet 7 "ada" Nothing 14 "where my analytic engine heads at?"
           , FlatTweet 9 "grace" Nothing 82 "you can just walk out"
           ])
    (decodeStream (fromByteString bs)
      (foldField "statuses" flatTweetDecoder (filterF (\t -> ftRetweets t >= 10) toListF)))

  -- 6. Effectful DecoderT + ObjectQueryT + FoldM (cross-document ref resolution)
  let catalog = M.fromList [(42, "Mechanical Keyboard"), (99, "USB-C Hub")]
      ordersJson = "{\"meta\":{\"ignored\":true},\"orders\":[{\"id\":1,\"product_id\":42,\"qty\":2},{\"id\":2,\"product_id\":99,\"qty\":1}]}"
  assertEq "DecoderT ReaderT ref resolution"
    (Right (Right [Order 1 "Mechanical Keyboard" 2, Order 2 "USB-C Hub" 1]))
    (runReaderT (decodeStreamT (fromByteString ordersJson) decodeOrders) catalog)

  -- 7. QualifiedDo Fields / Elems encoding
  let u1 = User 7 "ada" (Just "compiler pioneer")
      u2 = User 9 "grace" Nothing
  assertEq "QualifiedDo object with Just"
    "{\"id\":7,\"screen_name\":\"ada\",\"bio\":\"compiler pioneer\"}"
    (encode u1)
  assertEq "QualifiedDo object with Nothing"
    "{\"id\":9,\"screen_name\":\"grace\"}"
    (encode u2)
  assertEq "QualifiedDo array"
    "[1,\"ok\",true]"
    (encode (encodeRow 1 "ok" True))
  assertEq "Monoid Fields equivalence"
    (encode u2)
    (encode (object ("id" .= userId u2 <> "screen_name" .= userName u2 <> omitNothing "bio" (userBio u2))))

  -- 8. Error formatting check (ANSI & plain)
  case decode @Event "{\"Move\":{\"x\":\"oops\",\"y\":1}}" of
    Left err -> do
      let rendered = formatJsonErrorWith defaultFormatOptions "request.json" "{\"Move\":{\"x\":\"oops\",\"y\":1}}" err
          renderedAnsi = formatJsonErrorWith ansiFormatOptions "request.json" "{\"Move\":{\"x\":\"oops\",\"y\":1}}" err
      unless ("$.Move.x" `T.isInfixOf` rendered && "$.Move.x" `T.isInfixOf` renderedAnsi) $ do
        putStrLn $ "Expected $.Move.x in rendered diagnostic:\n" ++ T.unpack rendered
        exitFailure
    Right _ -> exitFailure

  -- 9. Streaming interop API smoke check
  p <- newParser 4096
  checkStreamingInteropApi p (decodeJson @Int64) "1\n2\n"

  putStrLn "All README examples compiled, synced, and passed!"
