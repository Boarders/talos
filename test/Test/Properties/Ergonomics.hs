{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests for safety limits & On-Demand ergonomics:
--   * Universal max-depth protection (including inside 'skipValue' & 'decodeRawJson')
--   * RFC 6901 JSON Pointer ('parsePointer', 'formatPointer', 'atPointer', 'atIndex')
--   * Streaming-library-agnostic NDJSON chunk feeder (arbitrary chunking, 1-byte
--     chunks, split UTF-8, lenient fallback, 'foldNdjsonHandle')
--   * Cold 'ErrorLocation' & @diagnose@-style box-drawing formatter
--   * Configurable @rejectDuplicateKeys@ across GHC.Generics, TH, and 'withObjectUnique'
module Test.Properties.Ergonomics
  ( ergonomicsTests
  ) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isLeft, lefts, rights)
import Data.Int (Int64, Int8)
import Data.Talos
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic, Generically(..))
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import System.IO (IOMode(..), withBinaryFile)
import Test.Generators (genJsonValue, genMinefieldText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

--------------------------------------------------------------------------------
-- Test record types for duplicate-key & max-depth tests
--------------------------------------------------------------------------------

data DupRecGen = DupRecGen
  { drId   :: !Int64
  , drName :: !T.Text
  } deriving stock (Show, Eq, Generic)
    deriving (FromJson, ToJson) via (Generically DupRecGen)

data DupRecTH = DupRecTH
  { dtId   :: !Int64
  , dtName :: !T.Text
  } deriving stock (Show, Eq)

$(deriveFromJson defaultOptions
    { fieldLabelModifier  = stripPrefixLower 2
    , rejectDuplicateKeys = True
    } ''DupRecTH)

data DupRecStrictTH = DupRecStrictTH
  { dsId   :: !Int64
  , dsName :: !T.Text
  } deriving stock (Show, Eq)

$(deriveFromJson defaultOptions
    { fieldLabelModifier  = stripPrefixLower 2
    , rejectUnknownFields = True
    , rejectDuplicateKeys = True
    } ''DupRecStrictTH)

--------------------------------------------------------------------------------
-- 1. Universal Max-Depth Tests
--------------------------------------------------------------------------------

maxDepthTests :: TestTree
maxDepthTests = testGroup "Universal Max-Depth Protection"
  [ testCase "skipValue rejects 5,000 nested arrays inside ignored record field" $ do
      let deepArr = BS8.pack (replicate 5000 '[' ++ replicate 5000 ']')
          payload = "{\"ignored\":" <> deepArr <> ",\"drId\":1,\"drName\":\"ok\"}"
      case decode @DupRecGen payload of
        Left (MaxDepthExceeded _) -> pure ()
        other -> assertFailure ("Expected MaxDepthExceeded, got: " ++ show other)

  , testCase "decodeRawJson rejects 5,000 nested arrays" $ do
      let deepArr = BS8.pack (replicate 5000 '[' ++ replicate 5000 ']')
      case decode @RawJson deepArr of
        Left (MaxDepthExceeded _) -> pure ()
        other -> assertFailure ("Expected MaxDepthExceeded, got: " ++ show other)

  , testCase "decodeWithMaxDepth enforces exact custom depth limit" $ do
      assertEqual "depth 3 ok"   (Right (JValArray [JValArray [JValArray [JValNumber 1]]]))
                                 (decodeWithMaxDepth @JsonValue 3 "[[[1]]]")
      case decodeWithMaxDepth @JsonValue 3 "[[[[1]]]]" of
        Left (MaxDepthExceeded _) -> pure ()
        other -> assertFailure ("Expected MaxDepthExceeded at depth 4, got: " ++ show other)
  ]

--------------------------------------------------------------------------------
-- 2. RFC 6901 JSON Pointer Tests
--------------------------------------------------------------------------------

rfc6901Doc :: BS.ByteString
rfc6901Doc = mconcat
  [ "{"
  , "\"foo\":[\"bar\",\"baz\"],"
  , "\"\":0,"
  , "\"a/b\":1,"
  , "\"c%d\":2,"
  , "\"e^f\":3,"
  , "\"g|h\":4,"
  , "\"i\\\\j\":5,"
  , "\"k\\\"l\":6,"
  , "\" \":7,"
  , "\"m~n\":8,"
  , "\"~1\":9"
  , "}"
  ]

pointerTests :: TestTree
pointerTests = testGroup "RFC 6901 JSON Pointer Navigation"
  [ testCase "RFC 6901 section 5 standard examples" $ do
      let go :: FromJson a => T.Text -> Either JsonError a
          go ptr = decodeStream rfc6901Doc (atPointerText ptr decodeJson)
      assertEqual "/foo"    (Right (["bar", "baz"] :: [T.Text])) (go "/foo")
      assertEqual "/foo/0"  (Right ("bar" :: T.Text))            (go "/foo/0")
      assertEqual "/foo/1"  (Right ("baz" :: T.Text))            (go "/foo/1")
      assertEqual "/"       (Right (0 :: Int64))                 (go "/")
      assertEqual "/a~1b"   (Right (1 :: Int64))                 (go "/a~1b")
      assertEqual "/c%d"    (Right (2 :: Int64))                 (go "/c%d")
      assertEqual "/e^f"    (Right (3 :: Int64))                 (go "/e^f")
      assertEqual "/g|h"    (Right (4 :: Int64))                 (go "/g|h")
      assertEqual "/i\\j"   (Right (5 :: Int64))                 (go "/i\\j")
      assertEqual "/k\"l"   (Right (6 :: Int64))                 (go "/k\"l")
      assertEqual "/ "      (Right (7 :: Int64))                 (go "/ ")
      assertEqual "/m~0n"   (Right (8 :: Int64))                 (go "/m~0n")
      assertEqual "/~01"    (Right (9 :: Int64))                 (go "/~01")
      assertBool  "root \"\"" (case go @JsonValue "" of { Right JValObject{} -> True; _ -> False })

  , testCase "Invalid pointers & out-of-bounds indices rejected" $ do
      assertBool "missing slash"   (isLeft (parsePointer "foo/0"))
      assertBool "bad ~2 escape"   (isLeft (parsePointer "/a~2b"))
      assertBool "trailing ~"      (isLeft (parsePointer "/a~"))
      assertBool "leading 0 index" (isLeft (decodeStream rfc6901Doc (atPointerText "/foo/01" decodeText)))
      assertEqual "oob index"
        (Left (InPath [PathKey "foo"] (IndexOutOfBounds 5 2)))
        (decodeStream rfc6901Doc (atPointerText "/foo/5" decodeText))

  , testCase "twitter.json direct pointer extraction without DOM" $ do
      let path = "reference/simdjson/jsonexamples/twitter.json"
      exists <- doesFileExist path
      if not exists
        then pure ()
        else do
          pb <- readPaddedFile path
          assertEqual "first tweet author"
            (Right ("ayuu0123" :: T.Text))
            (decodeStreamPadded pb (atPointerText "/statuses/0/user/screen_name" decodeText))
          assertEqual "first tweet id"
            (Right (505874924095815681 :: Int64))
            (decodeStreamPadded pb (atPointerText "/statuses/0/id" decodeInt64))

  , testProperty "parsePointer . formatPointer round-trip" prop_pointer_roundtrip
  ]

prop_pointer_roundtrip :: Property
prop_pointer_roundtrip = withTests 200 $ property $ do
  rawSegs <- forAll $ Gen.list (Range.linear 0 6) $ Gen.choice
    [ genMinefieldText
    , Gen.element ["", "0", "12", "a/b", "m~n", "~01", "a~b/c~d"]
    ]
  let ptrTxt = T.concat [ "/" <> T.replace "/" "~1" (T.replace "~" "~0" s) | s <- rawSegs ]
  case parsePointer ptrTxt of
    Left err  -> H.footnote (show err) >> H.failure
    Right ptr -> do
      map psKey (unJsonPointer ptr) === rawSegs
      formatPointer ptr === ptrTxt
      parsePointer (formatPointer ptr) === Right ptr

--------------------------------------------------------------------------------
-- 3. Streaming-Agnostic NDJSON Tests
--------------------------------------------------------------------------------

ndjsonTests :: TestTree
ndjsonTests = testGroup "Streaming-Agnostic NDJSON & Incremental Chunks"
  [ testCase "decodeMany handles empty, blank lines & multiple types" $ do
      assertEqual "empty"  (Right ([] :: [Int64])) (decodeMany "")
      assertEqual "spaces" (Right ([] :: [Int64])) (decodeMany "  \n\r\n\t ")
      assertEqual "ints"   (Right ([1, 2, 3] :: [Int64])) (decodeMany "1\n\n2\r\n3")

  , testCase "feedNdjsonChunkLenient recovers valid lines around malformed line" $ do
      p <- newParser 4096
      let chunk = "{\"drId\":1,\"drName\":\"ok1\"}\n{BROKEN}\n{\"drId\":2,\"drName\":\"ok2\"}\n"
      (carry, res) <- feedNdjsonChunkLenient p emptyNdjsonCarry chunk (decodeJson @DupRecGen)
      assertEqual "carry empty" BS.empty (ndjsonCarryBytes carry)
      assertEqual "3 results" 3 (length res)
      case res of
        [Right a, Left _, Right b] -> do
          assertEqual "doc1" (DupRecGen 1 "ok1") a
          assertEqual "doc2" (DupRecGen 2 "ok2") b
        _ -> assertFailure ("Unexpected lenient results: " ++ show res)

  , testCase "CRLF split across chunks + empty mid-stream chunks + truncated EOF" $ do
      p <- newParser 256
      -- Split right between '\r' and '\n', with empty mid-stream chunks interleaved!
      let chunks =
            [ "{\"drId\":1,\"drName\":\"first\"}\r"
            , ""
            , "\n{\"drId\":2,"
            , ""
            , "\"drName\":\"second\"}\r\n"
            , "{\"drId\":3,\"drName\":\"third\"}"
            ]
          go carry acc [] = do
            eLast <- finishNdjson p carry (decodeJson @DupRecGen)
            pure (fmap (acc ++) eLast)
          go carry acc (c:cs) = do
            eStep <- feedNdjsonChunk p carry c (decodeJson @DupRecGen)
            case eStep of
              Left err       -> pure (Left err)
              Right (c', ds) -> go c' (acc ++ ds) cs
      res <- go emptyNdjsonCarry [] chunks
      assertEqual "split CRLF + empty chunks"
        (Right [DupRecGen 1 "first", DupRecGen 2 "second", DupRecGen 3 "third"])
        res
      -- Truncated final line at EOF (no trailing newline) MUST fail on finishNdjson
      eTrunc <- feedNdjsonChunk p emptyNdjsonCarry "{\"drId\":1,\"drName\":\"ok\"}\n{\"drId\":2" (decodeJson @DupRecGen)
      case eTrunc of
        Left err -> assertFailure ("Unexpected failure before EOF: " ++ show err)
        Right (carryTrunc, docs) -> do
          assertEqual "complete line emitted" [DupRecGen 1 "ok"] docs
          eEof <- finishNdjson p carryTrunc (decodeJson @DupRecGen)
          assertBool "truncated EOF must fail" (isLeft eEof)

  , testCase "foldNdjsonHandle streams 20KB line larger than 4KB batchSize (workspace auto-grow)" $ do
      tmpDir <- getTemporaryDirectory
      let path = tmpDir </> "talos_ndjson_oversized_test.ndjson"
          bigName = T.replicate 20000 "a"
          expected =
            [ DupRecGen 1 "small-before"
            , DupRecGen 2 bigName
            , DupRecGen 3 "small-after"
            ]
          payload = BS.intercalate "\n" (map encode expected) <> "\n"
      bracket (BS.writeFile path payload >> pure path) removeFile $ \fp -> do
        res <- withBinaryFile fp ReadMode $ \h ->
          foldNdjsonHandle 4096 h (decodeJson @DupRecGen) (\acc x -> pure (x : acc)) []
        assertEqual "oversized NDJSON line via Handle" (Right expected) (fmap reverse res)

  , testCase "decodeManyStream / foldMany reject zero-consuming decoders (no infinite loop)" $ do
      assertBool "pure () fails cleanly" (isLeft (decodeManyStream "1 2 3" (pure ())))
      assertBool "lookAhead fails cleanly" (isLeft (foldMany "1" (lookAhead peekType) (\n _ -> n + 1) (0 :: Int)))

  , testCase "feedNdjsonChunkBounded enforces max line size & finishNdjsonLenient flushes trailing line" $ do
      p <- newParser 256
      resOver <- feedNdjsonChunkBounded 16 p emptyNdjsonCarry (BS8.replicate 32 'a') decodeValue
      assertBool "exceeding maxLineBytes rejected" (isLeft resOver)
      -- Trailing non-empty line without final newline in lenient mode
      (c1, rs1) <- feedNdjsonChunkLenient p emptyNdjsonCarry "{\"drId\":1,\"drName\":\"a\"}\n{\"drId\":2,\"drName\":\"b\"}" (decodeJson @DupRecGen)
      rs2 <- finishNdjsonLenient p c1 (decodeJson @DupRecGen)
      assertEqual "lenient chunk + trailing EOF flush"
        [Right (DupRecGen 1 "a"), Right (DupRecGen 2 "b")]
        (rs1 ++ rs2)
      -- Trailing malformed line without newline in lenient mode
      (c2, _) <- feedNdjsonChunkLenient p emptyNdjsonCarry "{bad_trailing" (decodeJson @DupRecGen)
      rsBad <- finishNdjsonLenient p c2 (decodeJson @DupRecGen)
      assertBool "lenient trailing malformed yields Left" (length (lefts rsBad) == 1)

  , testProperty "incremental NDJSON invariant across arbitrary/1-byte chunks" prop_ndjson_chunk_invariance
  , testProperty "lenient NDJSON recovers all valid lines around corrupted lines" prop_ndjson_lenient_recovery
  ]

-- | Feed an NDJSON stream split at arbitrary random chunk boundaries (including
-- 1-byte chunks and mid-UTF-8 multi-byte character splits!) through BOTH the
-- reusable-Parser IO feeder and the pure feeder, verifying exact match.
prop_ndjson_chunk_invariance :: Property
prop_ndjson_chunk_invariance = withTests 200 $ property $ do
  docs <- forAll $ Gen.list (Range.linear 0 15) $
    Gen.choice
      [ encode <$> (DupRecGen <$> Gen.int64 (Range.linearFrom 0 (-1000) 1000) <*> genMinefieldText)
      , encodeValue <$> genJsonValue
      ]
  -- Re-decode each doc as JsonValue for uniform expected list
  let expected = case mapM (decode @JsonValue) docs of
        Right xs -> xs
        Left e   -> error ("impossible: " ++ show e)
  trailingNl <- forAll Gen.bool
  -- Mix LF, CRLF, blank lines, and horizontal leading/trailing whitespace
  seps <- forAll $ Gen.list (Range.singleton (max 0 (length docs - 1))) $
    Gen.element ["\n", "\r\n", "\n\n", "\r\n\r\n", " \t \n  "]
  leadWs <- forAll (Gen.element ["", "  ", "\t", "\n", "\r\n"])
  let joinDocs []     _      = BS.empty
      joinDocs [d]    _      = d
      joinDocs (d:ds) (s:ss) = d <> s <> joinDocs ds ss
      joinDocs (d:ds) []     = d <> "\n" <> joinDocs ds []
      ndjson = leadWs <> joinDocs docs seps <> (if trailingNl && not (null docs) then "\r\n" else "")
  chunks <- forAll (genRandomChunks ndjson)

  -- 1. One-shot decodeMany
  decodeMany @JsonValue ndjson === Right expected

  -- 2. Pure incremental feeder
  let pureStep (Right (carry, acc)) ch = do
        (c', ds) <- feedNdjsonChunkPure carry ch decodeValue
        Right (c', acc ++ ds)
      pureStep (Left e) _ = Left e
      pureRes = do
        (finalC, acc) <- foldl pureStep (Right (emptyNdjsonCarry, [])) chunks
        lastDs <- finishNdjsonPure finalC decodeValue
        Right (acc ++ lastDs)
  pureRes === Right expected

  -- 3. Reusable-Parser IO incremental feeder (as used by pipes / conduit)
  ioRes <- H.evalIO $ do
    parser <- newParser 256
    let go carry acc [] = do
          eLast <- finishNdjson parser carry decodeValue
          pure (fmap (acc ++) eLast)
        go carry acc (ch:chs) = do
          eStep <- feedNdjsonChunk parser carry ch decodeValue
          case eStep of
            Left err        -> pure (Left err)
            Right (c', ds)  -> go c' (acc ++ ds) chs
    go emptyNdjsonCarry [] chunks
  ioRes === Right expected

-- | Mix valid JSON records with randomly injected malformed lines (broken braces,
-- unclosed strings, invalid numbers, invalid UTF-8) and split across arbitrary
-- chunk boundaries (including empty chunks). Lenient mode must recover every
-- valid record in order and report a 'Left' for every malformed line.
prop_ndjson_lenient_recovery :: Property
prop_ndjson_lenient_recovery = withTests 200 $ property $ do
  entries <- forAll $ Gen.list (Range.linear 1 15) $ Gen.frequency
    [ (70, do
        r <- DupRecGen <$> Gen.int64 (Range.linearFrom 0 (-1000) 1000) <*> genMinefieldText
        pure (Right r, encode r))
    , (30, do
        bad <- Gen.element
          [ "{BROKEN}"
          , "{\"drId\":01,\"drName\":\"badnum\"}"
          , "{\"drId\":1,\"drName\":\"unclosed"
          , "{\"drId\":1,\"drName\":\"\xFF\xFE\"}"
          , "[1,2,3]"
          ]
        pure (Left (), bad))
    ]
  let expectedOk   = rights (map fst entries)
      expectedBadN = length (lefts (map fst entries))
      ndjson       = BS.intercalate "\n" (map snd entries) <> "\n"
  rawChunks <- forAll (genRandomChunks ndjson)
  -- Interleave an empty chunk occasionally to verify empty-chunk resilience
  let chunks = concatMap (\c -> [BS.empty, c]) rawChunks
  got <- H.evalIO $ do
    parser <- newParser 256
    let go carry acc [] = do
          lastR <- finishNdjsonLenient parser carry (decodeJson @DupRecGen)
          pure (acc ++ lastR)
        go carry acc (ch:chs) = do
          (c', rs) <- feedNdjsonChunkLenient parser carry ch (decodeJson @DupRecGen)
          go c' (acc ++ rs) chs
    go emptyNdjsonCarry [] chunks
  rights got === expectedOk
  length (lefts got) === expectedBadN

genRandomChunks :: BS.ByteString -> Gen [BS.ByteString]
genRandomChunks bs0 = Gen.choice
  [ splitRandom bs0
  , pure [BS.singleton b | b <- BS.unpack (BS.take 80 bs0)] >>= \prefix ->
      pure (prefix ++ [BS.drop 80 bs0 | BS.length bs0 > 80])
  ]
  where
    splitRandom bs
      | BS.null bs = pure []
      | otherwise = do
          k <- Gen.int (Range.linear 1 (min 40 (BS.length bs)))
          rest <- splitRandom (BS.drop k bs)
          pure (BS.take k bs : rest)

--------------------------------------------------------------------------------
-- 4. Cold Diagnostics & Box-Drawing Renderer Tests
--------------------------------------------------------------------------------

diagnosticTests :: TestTree
diagnosticTests = testGroup "Cold Diagnostics (ErrorLocation & Box-Drawing)"
  [ testCase "exact 1-based line & UTF-8 codepoint column on multiline input" $ do
      let src = TE.encodeUtf8 "{\n  \"emoji\": \"😀日本\",\n  \"bad\": 0123\n}"
      case decode @JsonValue src of
        Right v  -> assertFailure ("Expected error, got: " ++ show v)
        Left err -> do
          let loc = locateJsonError src err
          assertEqual "code"   "JSON008" (errCode loc)
          assertEqual "line"   (Just 3)  (errLine loc)
          assertEqual "column" (Just 10) (errColumn loc)
          assertEqual "span"   4         (errSpanLength loc)
          let rendered = formatJsonErrorWith defaultFormatOptions "payload.json" src err
          assertBool "contains header"  ("[error JSON008]" `T.isInfixOf` rendered)
          assertBool "contains file:3:10" ("payload.json:3:10" `T.isInfixOf` rendered)
          assertBool "contains carets"  ("^^^^" `T.isInfixOf` rendered)
          assertBool "contains hint"    ("hint:" `T.isInfixOf` rendered)
          let asciiR = formatJsonErrorWith asciiFormatOptions "payload.json" src err
          assertBool "ascii box"        ("+-->" `T.isInfixOf` asciiR)
          let ansiR  = formatJsonErrorWith ansiFormatOptions "payload.json" src err
          assertBool "ansi escape"      ("\ESC[" `T.isInfixOf` ansiR)

  , testCase "minified 5KB single-line JSON is windowed cleanly" $ do
      let bigLine = "{\"pad\":\"" <> BS8.replicate 2500 'a' <> "\",\"x\":0123,\"tail\":\"" <> BS8.replicate 2500 'b' <> "\"}"
      case decode @JsonValue bigLine of
        Right _  -> assertFailure "Expected InvalidNumber"
        Left err -> do
          let rendered = formatJsonError bigLine err
              maxLineLen = maximum (map T.length (T.lines rendered))
          assertBool ("expected windowed line < 140 chars, got " ++ show maxLineLen) (maxLineLen < 140)
          assertBool "contains ellipsis" ("…" `T.isInfixOf` rendered)
  , testCase "same-line multi-byte UTF-8 column, InvalidUtf8 byte offset, bounded int offset & escaped DuplicateKey span" $ do
      -- Same-line multi-byte UTF-8 column: {"😀日本": 0123}
      -- Codepoints before '0': { " 😀 日 本 " : ' ' => 8 codepoints => column 9!
      let sameLine = TE.encodeUtf8 "{\"😀日本\": 0123}"
      case decode @JsonValue sameLine of
        Left err -> do
          let loc = locateJsonError sameLine err
          assertEqual "same-line UTF-8 line" (Just 1) (errLine loc)
          assertEqual "same-line UTF-8 column" (Just 9) (errColumn loc)
          assertEqual "same-line span" 4 (errSpanLength loc)
        Right v -> assertFailure ("Expected error, got: " ++ show v)

      -- InvalidUtf8 reports exact byte offset of the first bad byte
      let badUtf8 = "{\"ok\":\"a\xFFz\"}"
      case decode @JsonValue badUtf8 of
        Left err -> do
          let loc = locateJsonError badUtf8 err
          assertEqual "JSON004" "JSON004" (errCode loc)
          assertEqual "InvalidUtf8 exact byte offset" (Just 8) (errByteOffset loc)
          assertEqual "InvalidUtf8 line" (Just 1) (errLine loc)
        Right v -> assertFailure ("Expected InvalidUtf8, got: " ++ show v)

      -- Bounded Int8 overflow reports InvalidNumber with non-zero byte offset
      let badInt8 = "[1, 999]"
      case decode @[Int8] badInt8 of
        Left err -> case unwrapErrorPath err of
          ([PathIndex 1], InvalidNumber off) -> assertEqual "offset of 999" 4 off
          other -> assertFailure ("Expected InvalidNumber 4, got: " ++ show other)
        Right v -> assertFailure ("Expected Int8 overflow, got: " ++ show v)

      -- Escaped DuplicateKey span uses raw token length ("\\u0064rId" = 10 bytes, not 6)
      let dupEsc = "{\"drId\":1,\"\\u0064rId\":2,\"drName\":\"a\"}"
          opts   = defaultOptions { rejectDuplicateKeys = True }
      case decodeStream dupEsc (genericDecodeJsonWith @DupRecGen opts) of
        Left err -> do
          let loc = locateJsonError dupEsc err
          assertEqual "JSON014" "JSON014" (errCode loc)
          assertEqual "escaped dup key span" 11 (errSpanLength loc)
        Right v -> assertFailure ("Expected DuplicateKey, got: " ++ show v)

      -- formatPath escapes ASCII control characters as \u00xx
      assertEqual "control char path escaping"
        "$[\"a\\u0000\\u001fb\"]"
        (formatPath [PathKey "a\x00\x1f\&b"])
  ]

--------------------------------------------------------------------------------
-- 5. Configurable Duplicate-Key Policy Tests
--------------------------------------------------------------------------------

duplicateKeyTests :: TestTree
duplicateKeyTests = testGroup "Configurable Duplicate-Key Policy"
  [ testCase "default rejectDuplicateKeys = False uses last-write-wins" $ do
      assertEqual "generic LWW"
        (Right (DupRecGen 2 "bob"))
        (decode @DupRecGen "{\"drId\":1,\"drName\":\"alice\",\"drId\":2,\"drName\":\"bob\"}")

  , testCase "GHC.Generics rejectDuplicateKeys = True catches known, escaped & unknown dups" $ do
      let opts = defaultOptions { rejectDuplicateKeys = True }
          runD bs = decodeStream bs (genericDecodeJsonWith @DupRecGen opts)
      assertEqual "unique ok" (Right (DupRecGen 1 "a")) (runD "{\"drId\":1,\"drName\":\"a\"}")
      assertBool "dup known"   (isDupKey "drId"  (runD "{\"drId\":1,\"drId\":2,\"drName\":\"a\"}"))
      assertBool "dup escaped" (isDupKey "drId"  (runD "{\"drId\":1,\"\\u0064rId\":2,\"drName\":\"a\"}"))
      assertBool "dup unknown" (isDupKey "extra" (runD "{\"extra\":1,\"extra\":2,\"drId\":1,\"drName\":\"a\"}"))

  , testCase "TH deriveFromJson rejectDuplicateKeys = True catches known, escaped & unknown dups" $ do
      assertEqual "unique ok" (Right (DupRecTH 1 "a")) (decode @DupRecTH "{\"id\":1,\"name\":\"a\"}")
      assertBool "dup known"   (isDupKey "id"    (decode @DupRecTH "{\"id\":1,\"id\":2,\"name\":\"a\"}"))
      assertBool "dup escaped" (isDupKey "id"    (decode @DupRecTH "{\"id\":1,\"\\u0069d\":2,\"name\":\"a\"}"))
      assertBool "dup unknown" (isDupKey "extra" (decode @DupRecTH "{\"extra\":1,\"extra\":2,\"id\":1,\"name\":\"a\"}"))
      assertBool "strict unknown"
        (case decode @DupRecStrictTH "{\"id\":1,\"name\":\"a\",\"extra\":1}" of
           Left (UnknownField "extra") -> True
           _                           -> False)

  , testCase "withObjectUnique rejects duplicate keys in custom Map decoders" $ do
      let strictMapDec :: Decoder (M.Map T.Text Int64)
          strictMapDec = withObjectUnique M.empty (\k m -> (\v -> M.insert k v m) <$> decodeInt64) Right
      assertEqual "unique map" (Right (M.fromList [("a", 1), ("b", 2)]))
                               (decodeStream "{\"a\":1,\"b\":2}" strictMapDec)
      assertBool  "dup map"    (isDupKey "a" (decodeStream "{\"a\":1,\"a\":2}" strictMapDec))
  ]
  where
    isDupKey k (Left (DuplicateKey k' _)) = k == k'
    isDupKey _ _                          = False

ergonomicsTests :: TestTree
ergonomicsTests = testGroup "Safety, Pointers, NDJSON, Diagnostics & Duplicate Keys"
  [ maxDepthTests
  , pointerTests
  , ndjsonTests
  , diagnosticTests
  , duplicateKeyTests
  ]
