{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.Properties.Ndjson
  ( ndjsonTests
  ) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Short as SBS
import Data.Either (isLeft)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (permutations)
import Data.Talos.Decode (decodeStream)
import Data.Talos.Encode (ToJson(..), encode)
import Data.Talos.Error (JsonError(..), ScanError(..))
import Data.Talos.Internal.Buffer (fromByteString)
import Data.Talos.Internal.Scan
  ( NdjsonIndex(..), ScanBackend(..), StructuralIndex(..)
  , docTokenRange, indexBuffer, indexNdjsonBuffer, indexNdjsonBufferWith
  , newNdjsonWorkspace, readDocStart, readStructuralOffset
  )
import qualified Data.Talos.Ndjson as NDJ
import Data.Talos.OnDemand
  ( Decoder, decodeInt64, decodeStringEq, decodeStringEqShort
  , decodeStringEqUtf8, decodeText, decodeTextCopy, withArrayFold
  )
import qualified Data.Talos.Query as Q
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Generators (genMinefieldText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

--------------------------------------------------------------------------------
-- Pure reference oracle for Stage-1 NdjsonIndex doc starts
--------------------------------------------------------------------------------

oracleDocRanges :: BS.ByteString -> StructuralIndex -> [(Int, Int)]
oracleDocRanges bs si@(StructuralIndex _ total)
  | total == 0 = []
  | otherwise  = go 0 []
  where
    -- First token is always doc 0; any subsequent token preceded by a 0x0A
    -- byte since the previous token's offset starts a new doc.
    go !tok !startsRev
      | tok >= total =
          let starts = reverse startsRev
          in zip starts (drop 1 starts ++ [total])
      | tok == 0 = go 1 [0]
      | otherwise =
          let !prevOff = fromIntegral (readStructuralOffset si (tok - 1))
              !curOff  = fromIntegral (readStructuralOffset si tok)
              !between = BS.take (curOff - prevOff) (BS.drop prevOff bs)
              -- Only count newlines outside strings: if prev token was '"',
              -- strings cannot contain unescaped 0x0A in valid JSON anyway.
          in if BS.elem 0x0A between
               then go (tok + 1) (tok : startsRev)
               else go (tok + 1) startsRev

extractSiOffsets :: StructuralIndex -> [Int]
extractSiOffsets si@(StructuralIndex _ n) =
  [fromIntegral (readStructuralOffset si i) | i <- [0 .. n - 1]]

extractDocRanges :: NdjsonIndex -> [(Int, Int)]
extractDocRanges ni@(NdjsonIndex _ _ cnt) =
  [docTokenRange ni k | k <- [0 .. cnt - 1]]

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genSmallJsonLine :: Gen BS.ByteString
genSmallJsonLine = Gen.choice
  [ pure "1"
  , pure "true"
  , pure "null"
  , pure "{}"
  , pure "[]"
  , encode <$> genMinefieldText
  , do
      k <- Gen.element ["commit", "identity", "account"] :: Gen T.Text
      op <- Gen.element ["create", "delete", "update"] :: Gen T.Text
      n <- Gen.int64 (Range.linear (-1000) 1000)
      txt <- genMinefieldText
      pure $ LBS.toStrict $ BSB.toLazyByteString $
        "{\"kind\":" <> BSB.byteString (encode k)
        <> ",\"op\":" <> BSB.byteString (encode op)
        <> ",\"n\":" <> BSB.int64Dec n
        <> ",\"txt\":" <> BSB.byteString (encode txt)
        <> "}"
  ]

genNdjsonBytes :: Gen BS.ByteString
genNdjsonBytes = do
  nLines <- Gen.int (Range.linear 1 40)
  linesBs <- Gen.list (Range.singleton nLines) $ do
    leadWs <- Gen.element ["", " ", "  ", "\t", "\n", "\r\n", "\n\n"]
    doc <- genSmallJsonLine
    sep <- Gen.element ["\n", "\r\n", " \n", "\n\n", "\n  \n"]
    pure (leadWs <> doc <> sep)
  dropLastNl <- Gen.bool
  let raw = BS.concat linesBs
  pure $ if dropLastNl then BS.dropWhileEnd (== 0x0A) raw else raw

--------------------------------------------------------------------------------
-- 1. Stage-1 NdjsonIndex properties & boundary unit tests
--------------------------------------------------------------------------------

prop_ndjsonIndex_oracle :: Property
prop_ndjsonIndex_oracle = withTests 200 $ property $ do
  bs <- forAll genNdjsonBytes
  let pb = fromByteString bs
  case (indexBuffer SimdBackend pb, indexNdjsonBuffer SimdBackend pb, indexNdjsonBuffer SwarBackend pb) of
    (Right si, Right niSimd, Right niSwar) -> do
      let expectedOffs   = extractSiOffsets si
          expectedRanges = oracleDocRanges bs si
      extractSiOffsets (niStructural niSimd) === expectedOffs
      extractSiOffsets (niStructural niSwar) === expectedOffs
      extractDocRanges niSimd === expectedRanges
      extractDocRanges niSwar === expectedRanges
      fromIntegral (readDocStart niSimd (niDocCount niSimd)) === siCount si
      fromIntegral (readDocStart niSwar (niDocCount niSwar)) === siCount si
    (Left e1, Left e2, Left e3) -> do
      e2 === e1
      e3 === e1
    (a, b, c) -> do
      annotateShow (fmap siCount a, fmap niDocCount b, fmap niDocCount c)
      failure

ndjsonIndexUnitTests :: TestTree
ndjsonIndexUnitTests = testGroup "Stage-1 NdjsonIndex boundaries & errors"
  [ testCase "64-byte boundary newlines (offsets 62, 63, 64, 65, 127, 128)" $ do
      -- Place 1-byte docs and padded lines so newlines hit every critical bit position
      let cases =
            [ BS8.replicate 62 ' ' <> "1\n2\n"
            , BS8.replicate 63 ' ' <> "1\n2\n"
            , BS8.replicate 64 ' ' <> "1\n2\n"
            , BS8.replicate 61 ' ' <> "12\n3\n"
            , BS8.replicate 62 ' ' <> "1\n" <> BS8.replicate 62 ' ' <> "2\n"
            , BS.intercalate "\n" (replicate 100 "1") -- 100 tiny docs (multiple per 64B block)
            , "\n\n\r\n  {\"a\":1}\r\n\n{\"b\":2}   \n\n"
            , "{\"x\":\"hello\"}" -- single doc, no newline
            ]
      mapM_ (\bs -> do
        let pb = fromByteString bs
        case (indexBuffer SimdBackend pb, indexNdjsonBuffer SimdBackend pb, indexNdjsonBuffer SwarBackend pb) of
          (Right si, Right niS, Right niW) -> do
            let expR = oracleDocRanges bs si
            assertEqual "SIMD ranges" expR (extractDocRanges niS)
            assertEqual "SWAR ranges" expR (extractDocRanges niW)
          r -> assertFailure ("Unexpected scan mismatch: " ++ show (fmap (const ()) <$> (\(a,b,c) -> [a, fmap niStructural b, fmap niStructural c]) r))
        ) cases

  , testCase "reusable NdjsonWorkspace grows and produces identical indexes" $ do
      ws <- newNdjsonWorkspace 64
      let small = "{\"a\":1}\n{\"a\":2}\n"
          big   = BS.concat (replicate 300 "{\"kind\":\"commit\",\"n\":42,\"payload\":\"0123456789abcdef\"}\n")
      forM_ [small, big, small] $ \bs -> do
        let pb = fromByteString bs
        e1 <- indexNdjsonBufferWith SimdBackend ws pb
        let e2 = indexNdjsonBuffer SwarBackend pb
        case (e1, e2) of
          (Right ni1, Right ni2) -> do
            assertEqual "doc count" (niDocCount ni2) (niDocCount ni1)
            assertEqual "ranges" (extractDocRanges ni2) (extractDocRanges ni1)
          _ -> assertFailure "workspace scan failed"

  , testCase "scan errors match indexBuffer (EmptyInput, UnclosedString, UnescapedControlChar, InvalidUtf8)" $ do
      let bads =
            [ ("", EmptyInput)
            , ("   \n\t\r\n  ", EmptyInput)
            , ("{\"a\":\"unclosed}\n", UnclosedString)
            , ("{\"a\":\"bad\nline\"}\n", UnescapedControlChar)
            , ("{\"a\":\"" <> BS.pack [0xC0, 0xAF] <> "\"}\n", InvalidUtf8)
            ]
      mapM_ (\(bs, expected) -> do
        let pb = fromByteString bs
        assertEqual "SIMD err" (Left expected) (fmap niDocCount (indexNdjsonBuffer SimdBackend pb))
        assertEqual "SWAR err" (Left expected) (fmap niDocCount (indexNdjsonBuffer SwarBackend pb))
        ) bads
  ]
  where
    forM_ = flip mapM_

--------------------------------------------------------------------------------
-- 2. Zero-alloc decodeStringEq properties
--------------------------------------------------------------------------------

prop_decodeStringEq_matches_text :: Property
prop_decodeStringEq_matches_text = withTests 200 $ property $ do
  s <- forAll genMinefieldText
  same <- forAll Gen.bool
  target <- if same then pure s else forAll genMinefieldText
  let enc = encode s
      sbs = SBS.toShort (TE.encodeUtf8 target)
  decodeStream enc (decodeStringEq target) === Right (s == target)
  decodeStream enc (decodeStringEqShort sbs) === Right (s == target)
  decodeStream enc (decodeStringEqUtf8 (TE.encodeUtf8 target)) === Right (s == target)

decodeStringEqUnitTests :: TestTree
decodeStringEqUnitTests = testGroup "decodeStringEq edge cases"
  [ testCase "escaped JSON string compares equal to unescaped target" $ do
      assertEqual "unicode escape" (Right True)  (decodeStream "\"c\\u006fmmit\"" (decodeStringEq "commit"))
      assertEqual "surrogate pair" (Right True)  (decodeStream "\"\\uD83D\\uDE80\"" (decodeStringEq "🚀"))
      assertEqual "mismatch esc"   (Right False) (decodeStream "\"c\\u006fmmit\"" (decodeStringEq "commix"))
      assertEqual "empty"          (Right True)  (decodeStream "\"\"" (decodeStringEq ""))
  , testCase "malformed escape and non-string fail cleanly" $ do
      assertBool "bad unicode" (isLeft (decodeStream "\"\\uZZZZ\"" (decodeStringEq "x")))
      assertBool "non-string"  (isLeft (decodeStream "123" (decodeStringEq "123")))
      assertBool "null"        (isLeft (decodeStream "null" (decodeStringEq "null")))
  ]

--------------------------------------------------------------------------------
-- 3. runObjectQueryEarly parity & cursor alignment
--------------------------------------------------------------------------------

prop_runObjectQueryEarly_parity :: Property
prop_runObjectQueryEarly_parity = withTests 200 $ property $ do
  -- Generate an array of 1..8 objects with shuffled keys and wide trailing noise
  nObjs <- forAll $ Gen.int (Range.linear 1 8)
  objs <- forAll $ Gen.list (Range.singleton nObjs) $ do
    a <- Gen.int64 (Range.linear (-1000) 1000)
    b <- genMinefieldText
    mOpt <- Gen.maybe (Gen.int64 (Range.linear 0 100))
    subX <- genMinefieldText
    subOpt <- Gen.maybe (Gen.int64 (Range.linear 0 50))
    noise <- genMinefieldText
    let subFields0 =
          [ ("\"x\":" <> encode subX)
          , ("\"skip_nested\":{\"deep\":[1,{\"braces\":\"{}\"},[2,3]],\"s\":" <> encode noise <> "}")
          ] ++ case subOpt of
                 Nothing -> []
                 Just v  -> ["\"y\":" <> encode v]
    subPerm <- Gen.shuffle subFields0
    let subObj = "{" <> BS.intercalate "," subPerm <> "}"
        topFields0 =
          [ "\"a\":" <> encode a
          , "\"b\":" <> encode b
          , "\"sub\":" <> subObj
          , "\"huge\":{\"arr\":[{\"k\":\"}\"},{\"k\":\"{\"}],\"txt\":" <> encode noise <> "}"
          , "\"tail\":999"
          ] ++ case mOpt of
                 Nothing -> []
                 Just v  -> ["\"opt\":" <> encode v]
    topPerm <- Gen.shuffle topFields0
    pure ("{" <> BS.intercalate "," topPerm <> "}")
  let arrJson = "[" <> BS.intercalate "," objs <> "]"
      q :: Q.ObjectQuery (Int64, T.Text, Maybe Int64, T.Text, Maybe Int64)
      q = (,,,,)
        <$> Q.field "a"
        <*> Q.field "b"
        <*> Q.fieldOpt "opt"
        <*> Q.fieldPath ["sub", "x"]
        <*> Q.fieldOptPath ["sub", "y"]
      arrDec :: Decoder a -> Decoder [a]
      arrDec elemD = reverse <$> withArrayFold (\acc -> (: acc) <$> elemD) []
  decodeStream arrJson (arrDec (Q.runObjectQueryEarly q))
    === decodeStream arrJson (arrDec (Q.runObjectQuery q))

objectQueryEarlyUnitTests :: TestTree
objectQueryEarlyUnitTests = testGroup "runObjectQueryEarly edge cases"
  [ testCase "empty ObjectQuery (pure) validates object and skips to closing brace" $ do
      assertEqual "in array"
        (Right ([42, 42] :: [Int]))
        (decodeStream "[{\"a\":{\"b\":1}},{}]"
          (reverse <$> withArrayFold (\acc -> (: acc) <$> Q.runObjectQueryEarly (pure 42)) []))
      assertBool "non-object fails"
        (isLeft (decodeStream "[123]" (Q.runObjectQueryEarly (pure (42 :: Int)))))

  , testCase "null all-optional sub-object clears subMask and exits early" $ do
      let js = "[{\"sub\":null,\"a\":7,\"huge\":{\"x\":[1,2,3]}},{\"a\":8,\"sub\":{\"x\":9},\"tail\":0}]"
          q  = (,) <$> Q.field @Int64 "a" <*> Q.fieldOptPath @Int64 ["sub", "x"]
          dec = reverse <$> withArrayFold (\acc -> (: acc) <$> Q.runObjectQueryEarly q) []
      assertEqual "both" (Right [(7, Nothing), (8, Just 9)]) (decodeStream js dec)

  , testCase "nested sub-object exits early while parent still collects later field" $ do
      let js = "{\"sub\":{\"x\":1,\"huge\":{\"nested\":[[1,2],{\"a\":\"}\"}]}},\"later\":2,\"after\":3}"
          q  = (,) <$> Q.fieldPath @Int64 ["sub", "x"] <*> Q.field @Int64 "later"
      assertEqual "nested + later" (Right (1, 2)) (decodeStream js (Q.runObjectQueryEarly q))

  , testCase "queries with > 64 slots fall back cleanly to full traversal" $ do
      let keys = [T.pack ("k" ++ show i) | i <- [0 .. 69 :: Int]]
          js   = "{" <> BS.intercalate ","
                   [encode k <> ":" <> encode (fromIntegral i :: Int64) | (i, k) <- zip [0 .. 69 :: Int] keys]
                 <> "}"
          q    = traverse (Q.field @Int64) keys
      assertEqual "70 slots" (Right [0 .. 69]) (decodeStream js (Q.runObjectQueryEarly q))
  ]

--------------------------------------------------------------------------------
-- 4. Data.Talos.Ndjson: NdjsonQuery, filters, chunking, streaming
--------------------------------------------------------------------------------

data FakeEvent = FakeEvent
  { feKind  :: !T.Text
  , feOp    :: !(Maybe T.Text)
  , feColl  :: !(Maybe T.Text)
  , feReply :: !(Maybe T.Text)
  , feScore :: !Int64
  } deriving (Show, Eq)

genFakeEvent :: Gen (FakeEvent, BS.ByteString)
genFakeEvent = do
  kind <- Gen.element ["commit", "identity", "account"]
  op   <- Gen.maybe (Gen.element ["create", "delete", "update"])
  coll <- Gen.maybe (Gen.element ["app.bsky.feed.post", "app.bsky.feed.like", "app.bsky.graph.follow"])
  rep  <- Gen.maybe genMinefieldText
  sc   <- Gen.int64 (Range.linear 0 100)
  txt  <- genMinefieldText
  -- Build commit object with shuffled keys (or omit/null it for non-commits)
  commitNull <- Gen.bool
  let recFields0 =
        [ "\"$type\":\"app.bsky.feed.post\""
        , "\"text\":" <> encode txt
        , "\"facets\":[{\"index\":{\"byteStart\":0,\"byteEnd\":5}}]"
        ] ++ case rep of
               Nothing -> []
               Just r  -> ["\"reply\":" <> encode r]
  recPerm <- Gen.shuffle recFields0
  let recObj = "{" <> BS.intercalate "," recPerm <> "}"
      commitFields0 =
        [ "\"record\":" <> recObj
        , "\"cid\":\"bafyreig\""
        ] ++ maybe [] (\o -> ["\"operation\":" <> encode o]) op
          ++ maybe [] (\c -> ["\"collection\":" <> encode c]) coll
  commitPerm <- Gen.shuffle commitFields0
  let commitPair =
        if kind /= "commit" && commitNull
          then ["\"commit\":null"]
          else if kind /= "commit"
                 then []
                 else ["\"commit\":{" <> BS.intercalate "," commitPerm <> "}"]
      topFields0 =
        [ "\"did\":\"did:plc:abc\""
        , "\"score\":" <> encode sc
        , "\"kind\":" <> encode kind
        , "\"extra\":{\"a\":[1,2,3],\"b\":\"}\"}"
        ] ++ commitPair
  topPerm <- Gen.shuffle topFields0
  let ev = FakeEvent
             { feKind  = kind
             , feOp    = if kind == "commit" then op else Nothing
             , feColl  = if kind == "commit" then coll else Nothing
             , feReply = if kind == "commit" then rep else Nothing
             , feScore = sc
             }
  pure (ev, "{" <> BS.intercalate "," topPerm <> "}")

prop_ndjsonQuery_matches_oracle :: Property
prop_ndjsonQuery_matches_oracle = withTests 200 $ property $ do
  evs <- forAll $ Gen.list (Range.linear 0 40) genFakeEvent
  let ndjson = BS.intercalate "\n" (map snd evs) <> "\n"
      q :: NDJ.NdjsonQuery (T.Text, Int64)
      q = (,)
        <$> ( NDJ.whenFieldEq "kind" "commit"
           *> NDJ.nested "commit"
                ( NDJ.whenFieldEq "operation" "create"
               *> NDJ.whenFieldEq "collection" "app.bsky.feed.post"
               *> NDJ.nested "record" (NDJ.matchField "reply")
                )
            )
        <*> ( NDJ.whenFieldWith "score" ((>= 20) <$> decodeInt64)
           *> NDJ.fromObjectQuery (Q.field "score")
            )
      expected =
        [ (r, feScore e)
        | (e, _) <- evs
        , feKind e == "commit"
        , feOp e == Just "create"
        , feColl e == Just "app.bsky.feed.post"
        , Just r <- [feReply e]
        , feScore e >= 20
        ]
  fmap reverse (NDJ.foldNdjsonQuery ndjson q (\acc x -> x : acc) [])
    === Right expected

prop_splitNdjsonChunks_lossless :: Property
prop_splitNdjsonChunks_lossless = withTests 200 $ property $ do
  bs <- forAll genNdjsonBytes
  target <- forAll $ Gen.int (Range.linear 1 128)
  let chunks = NDJ.splitNdjsonChunks target bs
  BS.concat chunks === bs
  -- Every non-final chunk must end on a newline boundary
  case reverse chunks of
    []       -> pure ()
    (_:prev) -> assert (all (\c -> not (BS.null c) && BS.last c == 0x0A) prev)

ndjsonQueryUnitTests :: TestTree
ndjsonQueryUnitTests = testGroup "NdjsonQuery & per-doc runner unit tests"
  [ testCase "all 24 key permutations of a Bluesky-like event yield identical MatchResult" $ do
      let pairs =
            [ "\"kind\":\"c\\u006fmmit\""
            , "\"score\":42"
            , "\"commit\":{\"operation\":\"create\",\"collection\":\"app.bsky.feed.post\",\"record\":{\"reply\":\"uri://parent\",\"text\":\"long text\"}}"
            , "\"unused\":{\"nested\":[1,2,3]}"
            ]
          q = NDJ.whenFieldEq "kind" "commit"
           *> NDJ.whenPathEq ["commit", "operation"] "create"
           *> NDJ.whenPathEq ["commit", "collection"] "app.bsky.feed.post"
           *> NDJ.whenPathPresent ["commit", "record", "reply"]
           *> ((,) <$> NDJ.matchPath @T.Text ["commit", "record", "reply"]
                   <*> NDJ.field @Int64 "score")
          cq = NDJ.compileNdjsonQuery q
      mapM_ (\perm -> do
        let bs = "{" <> BS.intercalate "," perm <> "}\n"
            pb = fromByteString bs
        case NDJ.indexNdjson pb of
          Left err -> assertFailure ("scan failed: " ++ show err)
          Right ni ->
            assertEqual "matched"
              (Right (NDJ.Matched ("uri://parent", 42)))
              (NDJ.runCompiledNdjsonDoc pb ni 0 cq)
        ) (permutations pairs)

  , testCase "whenFieldPresent exits without failing on complex value and filters out null/absent" $ do
      let bs = BS8.unlines
            [ "{\"a\":{\"deep\":[1,2,3]},\"id\":1}"
            , "{\"a\":null,\"id\":2}"
            , "{\"id\":3}"
            , "{\"id\":4,\"a\":false}"
            ]
          q = NDJ.whenFieldPresent "a" *> NDJ.field @Int64 "id"
      assertEqual "present ids"
        (Right [1, 4])
        (reverse <$> NDJ.foldNdjsonQuery bs q (\acc x -> x : acc) [])

  , testCase "non-string value on whenFieldEq and non-object sub-field return FilteredOut" $ do
      let bs = BS8.unlines
            [ "{\"kind\":123,\"commit\":{\"op\":\"create\"}}"
            , "{\"kind\":\"commit\",\"commit\":456}"
            , "{\"kind\":\"commit\",\"commit\":null}"
            , "{\"kind\":\"commit\",\"commit\":{\"op\":\"create\"}}"
            ]
          q = NDJ.whenFieldEq "kind" "commit" *> NDJ.whenPathEq ["commit", "op"] "create"
      assertEqual "count"
        (Right (1 :: Int))
        (NDJ.foldNdjsonQuery bs q (\n () -> n + 1) 0)

  , testCase "strict field missing inside matched doc reports MissingField (distinct from FilteredOut)" $ do
      let bs = "{\"kind\":\"commit\"}\n"
          q  = NDJ.whenFieldEq "kind" "commit" *> NDJ.field @Int64 "must_exist"
      assertEqual "missing"
        (Left (MissingField "must_exist"))
        (NDJ.foldNdjsonQuery bs q (\acc x -> x : acc) [])

  , testCase "runDocDecoder rejects trailing tokens on a line; runDocDecoderEarly accepts" $ do
      let bs = "{\"a\":1} {\"b\":2}\n{\"a\":3}\n"
          pb = fromByteString bs
      case NDJ.indexNdjson pb of
        Left err -> assertFailure ("scan failed: " ++ show err)
        Right ni -> do
          assertEqual "doc count" 2 (niDocCount ni)
          assertBool "strict rejects trailing"
            (isLeft (NDJ.runDocDecoder pb ni 0 (Q.runObjectQuery (Q.field @Int64 "a"))))
          assertEqual "early accepts first doc"
            (Right 1)
            (NDJ.runDocDecoderEarly pb ni 0 (Q.runObjectQueryEarly (Q.field @Int64 "a")))
          assertEqual "second doc strict ok"
            (Right 3)
            (NDJ.runDocDecoder pb ni 1 (Q.runObjectQuery (Q.field @Int64 "a")))

  , testCase "foldNdjsonQueryFile streams across tiny chunks & workspace reuse" $ do
      let ndjson = BS8.unlines
            [ "{\"kind\":\"commit\",\"name\":\"Cooper\"}"
            , "{\"kind\":\"other\",\"name\":\"Bob\"}"
            , "{\"kind\":\"commit\",\"name\":\"Cole\"}"
            , "{\"kind\":\"commit\",\"name\":\"Diane\"}"
            ]
          q = NDJ.whenFieldEq "kind" "commit" *> NDJ.fieldWith "name" decodeTextCopy
      tmpDir <- getTemporaryDirectory
      res <- bracket
        (openTempFile tmpDir "talos-ndjson-test.jsonl")
        (\(p, h) -> hClose h >> removeFile p)
        (\(p, h) -> do
          BS.hPut h ndjson
          hClose h
          NDJ.foldNdjsonQueryFile p q (\acc t -> pure (t : acc)) [])
      assertEqual "file fold" (Right ["Cooper", "Cole", "Diane"]) (fmap reverse res)

  , testCase "NdjsonQuery with > 64 slots still filters and extracts accurately" $ do
      let keys = [T.pack ("k" ++ show i) | i <- [0 .. 69 :: Int]]
          mkLine tag = "{" <> BS.intercalate ","
            (("\"tag\":" <> encode (tag :: T.Text)) :
             [encode k <> ":" <> encode (fromIntegral i :: Int64) | (i, k) <- zip [0 .. 69 :: Int] keys])
            <> "}"
          bs = BS8.unlines [mkLine "no", mkLine "yes"]
          q  = NDJ.whenFieldEq "tag" "yes" *> traverse (NDJ.field @Int64) keys
      assertEqual "70-slot NdjsonQuery"
        (Right [[0 .. 69]])
        (reverse <$> NDJ.foldNdjsonQuery bs q (\acc x -> x : acc) [])

  , testCase "workspace density swing triggers compact docCap auto-growth across backends" $ do
      -- 10,000 1-byte docs = 20,000 bytes -> compactDocCap is ~1,314 << 10,000,
      -- forcing growDocBuf# (Haskell SIMD/SWAR) and -6 retry growth (C-SIMD).
      ws <- newNdjsonWorkspace 1024
      let hugeLine  = "{\"blob\":\"" <> BS8.replicate 65536 'x' <> "\"}\n"
          denseTiny = BS.intercalate "\n" (replicate 10000 "1") <> "\n"
          emptyWs   = "   \n\t\r\n  "
          normalObj = "{\"a\":1}\n{\"a\":2}\n"
      e1 <- indexNdjsonBufferWith SimdBackend ws (fromByteString hugeLine)
      assertEqual "huge single line docCount" (Right 1) (fmap niDocCount e1)
      e2 <- indexNdjsonBufferWith SimdBackend ws (fromByteString denseTiny)
      case e2 of
        Left err -> assertFailure ("denseTiny SIMD failed: " ++ show err)
        Right ni -> do
          assertEqual "denseTiny docCount" 10000 (niDocCount ni)
          assertEqual "denseTiny first range" (0, 1) (docTokenRange ni 0)
          assertEqual "denseTiny last range" (9999, 10000) (docTokenRange ni 9999)
      -- Also verify one-shot indexNdjsonBuffer on both backends triggers growth cleanly
      case (indexNdjsonBuffer SimdBackend (fromByteString denseTiny), indexNdjsonBuffer SwarBackend (fromByteString denseTiny)) of
        (Right niS, Right niW) -> do
          assertEqual "one-shot SIMD denseTiny" 10000 (niDocCount niS)
          assertEqual "one-shot SWAR denseTiny" 10000 (niDocCount niW)
        _ -> assertFailure "one-shot denseTiny failed"
      e3 <- indexNdjsonBufferWith SimdBackend ws (fromByteString emptyWs)
      assertEqual "emptyWs" (Left EmptyInput) (fmap niDocCount e3)
      e4 <- indexNdjsonBufferWith SimdBackend ws (fromByteString normalObj)
      assertEqual "normalObj after growth" (Right 2) (fmap niDocCount e4)

  , testCase "multi-action same key (guard + extract), escaped keys, and duplicate sub-objects" $ do
      let bs = BS8.unlines
            [ -- Duplicate sub BEFORE final guard: visits second sub and resets first sub's slots
              "{\"sub\":{\"a\":1},\"sub\":{\"b\":2},\"\\u006bind\":\"c\\u006fmmit\"}"
              -- Duplicate sub AFTER all other keys: early-exit stops after first sub (first-match-wins)
            , "{\"\\u006bind\":\"c\\u006fmmit\",\"sub\":{\"a\":1},\"sub\":{\"b\":2}}"
            , "{\"kind\":\"other\",\"sub\":{\"b\":9}}"
            ]
          q = (,,)
            <$> (NDJ.whenFieldEq "kind" "commit" *> NDJ.field @T.Text "kind")
            <*> NDJ.fieldOptPath @Int64 ["sub", "a"]
            <*> NDJ.fieldOptPath @Int64 ["sub", "b"]
      assertEqual "multi-action + dup sub reset & early-exit"
        (Right [("commit", Nothing, Just 2), ("commit", Just 1, Nothing)])
        (reverse <$> NDJ.foldNdjsonQuery bs q (\acc x -> x : acc) [])
  ]

--------------------------------------------------------------------------------
-- 5. Adversarial NDJSON generators (64B boundaries, slot non-leakage, chunking)
--------------------------------------------------------------------------------

-- | Boundary-targeted NDJSON generator: deliberately places newlines, CRLF
-- splits, escaped quotes/backslashes/\\n, UTF-8 emoji, and dense 1-byte docs
-- across 64-byte SIMD block offsets {0, 1, 62, 63}.
genBoundaryNdjson :: Gen BS.ByteString
genBoundaryNdjson = do
  nBlocks <- Gen.int (Range.linear 1 8)
  parts <- Gen.list (Range.singleton nBlocks) $ Gen.choice
    [ do
        -- Align newline right at offset 62, 63, 64, or 65
        pad <- Gen.element [58, 59, 60, 61, 62, 63, 64]
        nl  <- Gen.element ["\n", "\r\n", "\n\n"]
        pure (BS8.replicate pad ' ' <> "1" <> nl)
    , do
        -- Escaped quote / backslash / literal \n straddling bit 63
        pad <- Gen.element [52, 53, 54, 55, 56, 57, 58]
        tok <- Gen.element ["\"a\\\"b\\\\c\\nd\"", "\"café🚀\""]
        nl  <- Gen.element ["\n", "\r\n"]
        pure ("{\"s\":\"" <> BS8.replicate pad 'a' <> "\"," <> "\"t\":" <> tok <> "}" <> nl)
    , do
        -- Dense burst of 1-byte docs (many newlines inside one 64-byte block)
        cnt <- Gen.int (Range.linear 8 40)
        pure (BS.intercalate "\n" (replicate cnt "0") <> "\n")
    , do
        -- CRLF straddling bit 63 (\r at 63, \n at 64)
        pure (BS8.replicate 62 ' ' <> "1\r\n2\n")
    ]
  dropFinal <- Gen.bool
  let raw = BS.concat parts
  pure $ if dropFinal then BS.dropWhileEnd (== 0x0A) raw else raw

prop_ndjsonIndex_64byte_boundaries :: Property
prop_ndjsonIndex_64byte_boundaries = withTests 200 $ property $ do
  bs <- forAll genBoundaryNdjson
  let pb = fromByteString bs
  case (indexBuffer SimdBackend pb, indexNdjsonBuffer SimdBackend pb, indexNdjsonBuffer SwarBackend pb) of
    (Right si, Right niS, Right niW) -> do
      let expR = oracleDocRanges bs si
      extractDocRanges niS === expR
      extractDocRanges niW === expR
      extractSiOffsets (niStructural niS) === extractSiOffsets si
      extractSiOffsets (niStructural niW) === extractSiOffsets si
    (Left e1, Left e2, Left e3) -> do
      e2 === e1
      e3 === e1
    (a, b, c) -> do
      annotateShow (fmap siCount a, fmap niDocCount b, fmap niDocCount c)
      failure

-- | Adversarial slot-reuse non-leakage property: interleaves lines that
-- populate optional fields & sub-objects before exiting via FilteredOut,
-- DoneEarly, or natural '}', immediately followed by lines omitting those
-- optional fields.
prop_ndjsonQuery_no_slot_leakage :: Property
prop_ndjsonQuery_no_slot_leakage = withTests 200 $ property $ do
  nLines <- forAll $ Gen.int (Range.linear 2 35)
  rows <- forAll $ Gen.list (Range.singleton nLines) $ do
    kind <- Gen.element ["commit", "other"] :: Gen T.Text
    op   <- Gen.maybe (Gen.element ["create", "delete"] :: Gen T.Text)
    mOpt <- Gen.maybe (Gen.element ["A", "B", "LEAKED"] :: Gen T.Text)
    mSubOpt <- Gen.maybe (Gen.int64 (Range.linear 1 999))
    reqId <- Gen.int64 (Range.linear 1 10000)
    -- Deliberately put opt fields BEFORE guards half the time so FilteredOut
    -- occurs AFTER writing to the reused mutable slot array!
    let optPair    = maybe [] (\o -> ["\"opt\":" <> encode o]) mOpt
        subOptPair = maybe [] (\v -> ["\"sopt\":" <> encode v]) mSubOpt
        opPair     = maybe [] (\o -> ["\"op\":" <> encode o]) op
    subPerm <- Gen.shuffle (subOptPair ++ opPair ++ ["\"pad\":0"])
    topPerm <- Gen.shuffle (optPair ++ ["\"kind\":" <> encode kind, "\"id\":" <> encode reqId, "\"sub\":{" <> BS.intercalate "," subPerm <> "}"])
    let line = "{" <> BS.intercalate "," topPerm <> "}"
        expected =
          if kind == "commit" && op == Just "create"
            then Just (reqId, mOpt, mSubOpt)
            else Nothing
    pure (line, expected)
  let ndjson = BS8.unlines (map fst rows)
      expectedRes = [r | (_, Just r) <- rows]
      q = (,,)
        <$> (NDJ.whenFieldEq "kind" "commit" *> NDJ.whenPathEq ["sub", "op"] "create" *> NDJ.field @Int64 "id")
        <*> NDJ.fieldOpt @T.Text "opt"
        <*> NDJ.fieldOptPath @Int64 ["sub", "sopt"]
  fmap reverse (NDJ.foldNdjsonQuery ndjson q (\acc x -> x : acc) [])
    === Right expectedRes

-- | Arbitrary chunk-split streaming equivalence: slicing an NDJSON stream at
-- 1-byte or random 1..17-byte boundaries (splitting mid-UTF-8 and mid-escape)
-- must yield the exact same fold result as single-shot foldNdjsonQuery.
prop_ndjsonQuerySource_arbitrary_chunks :: Property
prop_ndjsonQuerySource_arbitrary_chunks = withTests 150 $ property $ do
  evs <- forAll $ Gen.list (Range.linear 0 25) genFakeEvent
  dropNl <- forAll Gen.bool
  let raw0 = BS.intercalate "\n" (map snd evs) <> "\n"
      ndjson = if dropNl && not (BS.null raw0) then BS.init raw0 else raw0
  chunkSizes <- forAll $ Gen.choice
    [ pure (repeat 1) -- adversarial 1-byte chunks
    , Gen.list (Range.linear 1 50) (Gen.int (Range.linear 1 17))
    ]
  let chunks = sliceBy chunkSizes ndjson
      q :: NDJ.NdjsonQuery (T.Text, Int64)
      q = (,)
        <$> ( NDJ.whenFieldEq "kind" "commit"
           *> NDJ.nested "commit"
                ( NDJ.whenFieldEq "operation" "create"
               *> NDJ.whenFieldEq "collection" "app.bsky.feed.post"
               *> NDJ.nested "record" (NDJ.matchFieldWith "reply" decodeTextCopy)
                )
            )
        <*> NDJ.field @Int64 "score"
      expected = fmap reverse (NDJ.foldNdjsonQuery ndjson q (\acc x -> x : acc) [])
  actual <- evalIO $ do
    ref <- newIORef chunks
    let pull = do
          cs <- readIORef ref
          case cs of
            []     -> pure BS.empty
            (c:rs) -> writeIORef ref rs >> pure c
    fmap reverse <$> NDJ.foldNdjsonQuerySource pull q (\acc x -> pure (x : acc)) []
  actual === expected
  where
    sliceBy _ bs | BS.null bs = []
    sliceBy [] bs = [bs]
    sliceBy (k:ks) bs =
      let (h, t) = BS.splitAt k bs
      in h : sliceBy ks t

--------------------------------------------------------------------------------
-- Top-level test group
--------------------------------------------------------------------------------

ndjsonTests :: TestTree
ndjsonTests = testGroup "NDJSON Index, decodeStringEq & Early-Exit Queries"
  [ testProperty "Stage-1 NdjsonIndex (SIMD & SWAR) matches doc-start oracle"  prop_ndjsonIndex_oracle
  , testProperty "Stage-1 NdjsonIndex 64-byte boundary & dense-line stress"    prop_ndjsonIndex_64byte_boundaries
  , ndjsonIndexUnitTests
  , testProperty "decodeStringEq / Short / Utf8 matches Text equality"         prop_decodeStringEq_matches_text
  , decodeStringEqUnitTests
  , testProperty "runObjectQueryEarly matches strict runObjectQuery in arrays" prop_runObjectQueryEarly_parity
  , objectQueryEarlyUnitTests
  , testProperty "NdjsonQuery filter+projection matches reference oracle"      prop_ndjsonQuery_matches_oracle
  , testProperty "NdjsonQuery reusable slot array has zero cross-doc leakage"  prop_ndjsonQuery_no_slot_leakage
  , testProperty "foldNdjsonQuerySource matches single-shot on arbitrary cuts" prop_ndjsonQuerySource_arbitrary_chunks
  , testProperty "splitNdjsonChunks is lossless and newline-aligned"           prop_splitNdjsonChunks_lossless
  , ndjsonQueryUnitTests
  ]
