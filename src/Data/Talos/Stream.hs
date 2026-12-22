{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Streaming-library-agnostic NDJSON (JSON Lines) and multi-document decoder
-- modeled after @simdjson::ondemand::parser::iterate_many@.
--
-- Runs SIMD structural scan indexing **once per batch/chunk**, then walks the unboxed
-- 'Decoder' cursor from document to document without per-line structural scan overhead.
--
-- The incremental state machine ('NdjsonCarry', 'feedNdjsonChunk',
-- 'finishNdjson') has **zero streaming-library dependencies**, making it trivial
-- to wrap in @conduit@, @pipes@, @streaming@, @streamly@, sockets, or plain
-- 'Handle' loops:
--
-- @
-- -- conduit sketch (~6 lines):
-- ndjsonConduit :: Parser -> Decoder a -> ConduitT ByteString a IO ()
-- ndjsonConduit parser dec = go emptyNdjsonCarry
--   where
--     go carry = await >>= \\case
--       Nothing    -> liftIO (finishNdjson parser carry dec) >>= yieldOrThrow
--       Just chunk -> liftIO (feedNdjsonChunk parser carry chunk dec) >>= \\case
--         Left err         -> liftIO (throwIO err)
--         Right (c', docs) -> yieldMany docs >> go c'
-- @
--
-- === Sample NDJSON used in examples below
--
-- >>> let tapes = "{\"agent\":\"Cooper\",\"entry\":\"Diane\"}\n{\"agent\":\"Cole\",\"entry\":\"Blue Rose\"}\n{\"agent\":\"Jeffries\",\"entry\":\"Buenos Aires\"}\n" :: BS.ByteString
-- >>> let entryDec = atField "entry" decodeText
module Data.Talos.Stream
  ( -- * In-memory multi-document / NDJSON decoding
    decodeMany
  , decodeManyWithMaxDepth
  , decodeManyStream
  , decodeManyStreamPadded
  , decodeManyWith
  , foldMany
  , foldManyPadded
  , foldManyWith
    -- * Streaming-library-agnostic incremental chunk feeder
  , NdjsonCarry
  , emptyNdjsonCarry
  , ndjsonCarryBytes
  , ndjsonCarryLength
  , defaultMaxLineBytes
  , feedNdjsonChunk
  , feedNdjsonChunkBounded
  , finishNdjson
  , feedNdjsonChunkLenient
  , finishNdjsonLenient
  , feedNdjsonChunkPure
  , finishNdjsonPure
    -- * Bounded-memory Handle / File / Source streaming
  , defaultBatchSize
  , foldNdjsonSource
  , foldNdjsonHandle
  , foldNdjsonFile
  ) where

import qualified Data.ByteString as BS
import Data.Talos.Decode (FromJson(..), Parser, indexWithParser, newParser)
import Data.Talos.Error (JsonError(..), ScanError(..))
import Data.Talos.Internal.Buffer (PaddedBuffer, fromByteString)
import Data.Talos.Internal.Scan (StructuralIndex(..), defaultBackend, indexBuffer)
import Data.Talos.OnDemand (Decoder, defaultMaxDepth, runDecoderAt)
import qualified Data.Text as T
import Data.Word (Word8)
import System.IO (Handle, IOMode(..), withBinaryFile)

-- $setup
-- >>> :set -XOverloadedStrings -XTypeApplications
-- >>> import qualified Data.ByteString as BS
-- >>> import Data.Talos.Decode (newParser)
-- >>> import Data.Talos.OnDemand (atField, decodeText)
-- >>> import Data.Talos.Stream
-- >>> import Data.Text (Text)

--------------------------------------------------------------------------------
-- Core multi-document walker over a single StructuralIndex
--------------------------------------------------------------------------------

walkManyPure :: Int -> PaddedBuffer -> StructuralIndex -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
walkManyPure maxDepth pb idxs@(StructuralIndex _ total) dec step = go 0
  where
    go !tokIdx !acc
      | tokIdx >= total = Right acc
      | otherwise =
          case runDecoderAt maxDepth pb idxs tokIdx dec of
            Left err -> Left err
            Right (nextI, a)
              | nextI <= tokIdx ->
                  Left (CustomError "decodeMany/foldMany: decoder consumed zero tokens")
              | otherwise -> go nextI (step acc a)

walkManyIO :: Int -> PaddedBuffer -> StructuralIndex -> Decoder a -> (b -> a -> IO b) -> b -> IO (Either JsonError b)
walkManyIO maxDepth pb idxs@(StructuralIndex _ total) dec step = go 0
  where
    go !tokIdx !acc
      | tokIdx >= total = pure (Right acc)
      | otherwise =
          case runDecoderAt maxDepth pb idxs tokIdx dec of
            Left err -> pure (Left err)
            Right (nextI, a)
              | nextI <= tokIdx ->
                  pure (Left (CustomError "decodeMany/foldMany: decoder consumed zero tokens"))
              | otherwise -> do
                  !acc' <- step acc a
                  go nextI acc'

--------------------------------------------------------------------------------
-- In-memory multi-document API
--------------------------------------------------------------------------------

-- | Decode all whitespace/newline-delimited JSON documents in a strict
-- 'BS.ByteString' in a single SIMD structural scan pass. Returns @Right []@ for
-- empty or whitespace-only input.
--
-- >>> decodeMany @Text "\"Silencio\"\n\"Winkies\"\n\"Sycamore\"\n"
-- Right ["Silencio","Winkies","Sycamore"]
decodeMany :: FromJson a => BS.ByteString -> Either JsonError [a]
decodeMany bs = decodeManyStream bs decodeJson

-- | Decode all whitespace/newline-delimited JSON documents in a strict
-- 'BS.ByteString' with an explicit maximum nesting depth.
decodeManyWithMaxDepth :: FromJson a => Int -> BS.ByteString -> Either JsonError [a]
decodeManyWithMaxDepth maxDepth bs =
  let pb = fromByteString bs
  in case indexBuffer defaultBackend pb of
       Left EmptyInput -> Right []
       Left err        -> Left (ScanFailure err)
       Right idxs      -> reverse <$> walkManyPure maxDepth pb idxs decodeJson (\acc a -> a : acc) []

-- | Decode all documents in a strict 'BS.ByteString' using a custom 'Decoder'
-- in a single SIMD structural scan pass.
--
-- >>> decodeManyStream tapes entryDec
-- Right ["Diane","Blue Rose","Buenos Aires"]
decodeManyStream :: BS.ByteString -> Decoder a -> Either JsonError [a]
decodeManyStream bs dec = decodeManyStreamPadded (fromByteString bs) dec

-- | Decode all documents in a pre-padded 'PaddedBuffer' using a custom 'Decoder'
-- in a single SIMD structural scan pass.
decodeManyStreamPadded :: PaddedBuffer -> Decoder a -> Either JsonError [a]
decodeManyStreamPadded pb dec = reverse <$> foldManyPadded pb dec (\acc a -> a : acc) []

-- | Pure left fold over all whitespace/newline-delimited documents in a strict
-- 'BS.ByteString' using a single SIMD structural scan pass.
--
-- >>> foldMany tapes entryDec (\n _ -> n + 1) (0 :: Int)
-- Right 3
foldMany :: BS.ByteString -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
foldMany bs = foldManyPadded (fromByteString bs)

-- | Pure left fold over all whitespace/newline-delimited documents in a
-- pre-padded 'PaddedBuffer' using a single SIMD structural scan pass.
foldManyPadded :: PaddedBuffer -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
foldManyPadded pb dec step acc0 =
  case indexBuffer defaultBackend pb of
    Left EmptyInput -> Right acc0
    Left err        -> Left (ScanFailure err)
    Right idxs      -> walkManyPure defaultMaxDepth pb idxs dec step acc0

-- | Decode all documents in a 'PaddedBuffer' reusing a pre-allocated 'Parser'.
decodeManyWith :: Parser -> PaddedBuffer -> Decoder a -> IO (Either JsonError [a])
decodeManyWith parser pb dec = do
  eIdx <- indexWithParser parser pb
  case eIdx of
    Left EmptyInput -> pure (Right [])
    Left err        -> pure (Left (ScanFailure err))
    Right idxs      ->
      -- Strictly finish walking `idxs` before returning so the reusable
      -- structural scan workspace is safe for the next chunk/line immediately.
      case walkManyPure defaultMaxDepth pb idxs dec (\acc a -> a : acc) [] of
        Left err  -> pure (Left err)
        Right rev -> pure $! Right (reverse rev)

-- | IO left fold over all documents in a 'PaddedBuffer' reusing a 'Parser'.
foldManyWith :: Parser -> PaddedBuffer -> Decoder a -> (b -> a -> IO b) -> b -> IO (Either JsonError b)
foldManyWith parser pb dec step acc0 = do
  eIdx <- indexWithParser parser pb
  case eIdx of
    Left EmptyInput -> pure (Right acc0)
    Left err        -> pure (Left (ScanFailure err))
    Right idxs      -> walkManyIO defaultMaxDepth pb idxs dec step acc0

--------------------------------------------------------------------------------
-- Library-agnostic incremental NDJSON chunk state machine
--------------------------------------------------------------------------------

-- | Carry buffer holding bytes from an incomplete trailing line between
-- arbitrary 'BS.ByteString' chunks (safe across 1-byte chunks and split UTF-8).
-- Stores chunks in reverse order so accumulating a long line across many small
-- chunks is O(N) rather than O(N^2).
data NdjsonCarry = NdjsonCarry
  { carryChunksRev :: ![BS.ByteString]
  , carryLen       :: !Int
  } deriving (Show)

instance Eq NdjsonCarry where
  a == b = ndjsonCarryBytes a == ndjsonCarryBytes b

-- | Initial empty carry state for an incremental NDJSON stream.
emptyNdjsonCarry :: NdjsonCarry
emptyNdjsonCarry = NdjsonCarry [] 0

-- | Inspect buffered trailing bytes waiting for a newline or EOF.
ndjsonCarryBytes :: NdjsonCarry -> BS.ByteString
ndjsonCarryBytes (NdjsonCarry [] _)  = BS.empty
ndjsonCarryBytes (NdjsonCarry [c] _) = c
ndjsonCarryBytes (NdjsonCarry cs _)  = BS.concat (reverse cs)

-- | O(1) byte length of the currently buffered incomplete trailing line.
ndjsonCarryLength :: NdjsonCarry -> Int
ndjsonCarryLength = carryLen

-- | Default maximum single-line carry size (16 MiB) for 'feedNdjsonChunkBounded'.
defaultMaxLineBytes :: Int
defaultMaxLineBytes = 16 * 1024 * 1024

-- | Split @carry <> chunk@ at the last newline (0x0A) in O(|chunk|) time when
-- no newline is present, concatenating pending chunks only once a newline arrives.
-- RFC 8259 forbids unescaped newlines inside JSON strings, so every newline
-- byte is guaranteed to be a document/whitespace boundary in NDJSON.
splitAtLastNewline :: NdjsonCarry -> BS.ByteString -> (Maybe BS.ByteString, NdjsonCarry)
splitAtLastNewline carry@(NdjsonCarry rev len) chunk
  | BS.null chunk = (Nothing, carry)
  | otherwise =
      case BS.elemIndexEnd 0x0A chunk of
        Nothing ->
          (Nothing, NdjsonCarry (chunk : rev) (len + BS.length chunk))
        Just nl ->
          let !prefix = BS.take (nl + 1) chunk
              !rest   = BS.drop (nl + 1) chunk
              !ready  = if null rev then prefix else BS.concat (reverse (prefix : rev))
              !carry' = if BS.null rest
                          then emptyNdjsonCarry
                          else NdjsonCarry [rest] (BS.length rest)
          in (Just ready, carry')

-- | Feed an arbitrary 'BS.ByteString' chunk into an incremental NDJSON stream
-- reusing 'Parser'. Indexes all complete lines in this chunk in ONE SIMD pass.
-- Fail-fast: returns @Left err@ on the first malformed document in the chunk.
feedNdjsonChunk
  :: Parser
  -> NdjsonCarry
  -> BS.ByteString
  -> Decoder a
  -> IO (Either JsonError (NdjsonCarry, [a]))
feedNdjsonChunk parser carry chunk dec =
  case splitAtLastNewline carry chunk of
    (Nothing, carry')    -> pure (Right (carry', []))
    (Just ready, carry') -> do
      res <- decodeManyWith parser (fromByteString ready) dec
      pure $ case res of
        Left err   -> Left err
        Right docs -> Right (carry', docs)

-- | Like 'feedNdjsonChunk', but rejects any incomplete trailing line whose
-- buffered length exceeds @maxLineBytes@ (protecting network/untrusted streams
-- against unbounded memory growth from newline-less input).
feedNdjsonChunkBounded
  :: Int
  -> Parser
  -> NdjsonCarry
  -> BS.ByteString
  -> Decoder a
  -> IO (Either JsonError (NdjsonCarry, [a]))
feedNdjsonChunkBounded maxLineBytes parser carry chunk dec =
  case splitAtLastNewline carry chunk of
    (Nothing, carry')
      | carryLen carry' > maxLineBytes ->
          pure (Left (CustomError ("NDJSON line exceeded maximum byte limit of " <> T.pack (show maxLineBytes))))
      | otherwise ->
          pure (Right (carry', []))
    (Just ready, carry')
      | carryLen carry' > maxLineBytes ->
          pure (Left (CustomError ("NDJSON line exceeded maximum byte limit of " <> T.pack (show maxLineBytes))))
      | otherwise -> do
          res <- decodeManyWith parser (fromByteString ready) dec
          pure $ case res of
            Left err   -> Left err
            Right docs -> Right (carry', docs)

-- | Flush any remaining trailing document in 'NdjsonCarry' at EOF (reusing 'Parser').
finishNdjson
  :: Parser
  -> NdjsonCarry
  -> Decoder a
  -> IO (Either JsonError [a])
finishNdjson parser carry dec
  | carryLen carry == 0 = pure (Right [])
  | otherwise           = decodeManyWith parser (fromByteString (ndjsonCarryBytes carry)) dec

-- | Error-resilient variant of 'feedNdjsonChunk': runs the fast single-pass
-- SIMD batch decoder first, and only falls back to per-line decoding when the
-- batch contains an error — yielding @[Either JsonError a]@ without losing
-- valid documents in the same chunk.
--
-- >>> p <- newParser 256
-- >>> (c, res) <- feedNdjsonChunkLenient p emptyNdjsonCarry "\"Club Silencio\"\n{bad}\n\"Lost Highway\"\n" decodeText
-- >>> (length [x | Right x <- res], length [e | Left e <- res], ndjsonCarryBytes c)
-- (2,1,"")
feedNdjsonChunkLenient
  :: Parser
  -> NdjsonCarry
  -> BS.ByteString
  -> Decoder a
  -> IO (NdjsonCarry, [Either JsonError a])
feedNdjsonChunkLenient parser carry chunk dec =
  case splitAtLastNewline carry chunk of
    (Nothing, carry')    -> pure (carry', [])
    (Just ready, carry') -> do
      res <- decodeManyWith parser (fromByteString ready) dec
      case res of
        Right docs -> pure (carry', map Right docs)
        Left _     -> do
          -- Slow fallback: decode each non-whitespace line individually
          let ls = filter (not . isAllJsonWs) (BS.split 0x0A ready)
          results <- mapM (\line -> do
            r <- decodeManyWith parser (fromByteString line) dec
            pure $ case r of
              Left e     -> [Left e]
              Right docs -> map Right docs) ls
          pure (carry', concat results)

-- | Error-resilient EOF flush counterpart to 'feedNdjsonChunkLenient'.
finishNdjsonLenient
  :: Parser
  -> NdjsonCarry
  -> Decoder a
  -> IO [Either JsonError a]
finishNdjsonLenient parser carry dec
  | carryLen carry == 0 = pure []
  | otherwise =
      let !bs = ndjsonCarryBytes carry
      in if isAllJsonWs bs
           then pure []
           else do
             r <- decodeManyWith parser (fromByteString bs) dec
             pure $ case r of
               Left e     -> [Left e]
               Right docs -> map Right docs

-- | Pure (non-IO) incremental chunk feeder (allocates a structural index per chunk).
--
-- >>> Right (c1, d1) <- pure (feedNdjsonChunkPure emptyNdjsonCarry "{\"agent\":\"Cooper\",\"entry\":\"Di" entryDec)
-- >>> (ndjsonCarryBytes c1, d1)
-- ("{\"agent\":\"Cooper\",\"entry\":\"Di",[])
-- >>> Right (c2, d2) <- pure (feedNdjsonChunkPure c1 "ane\"}\n{\"agent\":\"Cole\",\"entry\":\"Blue Rose\"}" entryDec)
-- >>> (d2, finishNdjsonPure c2 entryDec)
-- (["Diane"],Right ["Blue Rose"])
feedNdjsonChunkPure
  :: NdjsonCarry
  -> BS.ByteString
  -> Decoder a
  -> Either JsonError (NdjsonCarry, [a])
feedNdjsonChunkPure carry chunk dec =
  case splitAtLastNewline carry chunk of
    (Nothing, carry')    -> Right (carry', [])
    (Just ready, carry') -> do
      docs <- decodeManyStream ready dec
      Right (carry', docs)

-- | Pure EOF flush counterpart to 'feedNdjsonChunkPure'.
finishNdjsonPure :: NdjsonCarry -> Decoder a -> Either JsonError [a]
finishNdjsonPure carry dec
  | carryLen carry == 0 = Right []
  | otherwise           = decodeManyStream (ndjsonCarryBytes carry) dec

isAllJsonWs :: BS.ByteString -> Bool
isAllJsonWs = BS.all isWsByte
  where
    isWsByte :: Word8 -> Bool
    isWsByte b = b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D

--------------------------------------------------------------------------------
-- Bounded-memory Handle / File streaming (direct foldManyWith, zero intermediate list)
--------------------------------------------------------------------------------

-- | Default batch size for 'foldNdjsonFile' (1 MiB, matching simdjson's @DEFAULT_BATCH_SIZE@).
defaultBatchSize :: Int
defaultBatchSize = 1024 * 1024

-- | Transport-agnostic bounded-memory NDJSON streamer consuming chunks from any
-- pull action returning 'BS.empty' on EOF (e.g. @Socket.recv sock 65536@, TLS
-- @recvData@, or @http-client@ @brRead@), reusing a single 'Parser' and folding
-- each batch directly without allocating intermediate document lists.
--
-- __Memory retention warning:__ Each ready batch is backed by a 'PaddedBuffer'
-- and 'Data.Talos.OnDemand.decodeText' (and the default 'FromJson' 'T.Text'
-- instance) slices unescaped strings zero-copy into that batch buffer. If your
-- fold accumulator retains decoded 'T.Text' values across batches (e.g.
-- interned symbols, maps, or AST literals), decode them with
-- 'Data.Talos.OnDemand.decodeTextCopy' or call 'T.copy' so old batch buffers
-- are immediately eligible for GC.
foldNdjsonSource
  :: IO BS.ByteString
  -> Decoder a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonSource pullChunk dec step acc0 = do
  parser <- newParser 65536
  loop parser emptyNdjsonCarry acc0
  where
    loop parser carry !acc = do
      chunk <- pullChunk
      if BS.null chunk
        then
          if carryLen carry == 0
            then pure (Right acc)
            else foldManyWith parser (fromByteString (ndjsonCarryBytes carry)) dec step acc
        else
          case splitAtLastNewline carry chunk of
            (Nothing, carry') -> loop parser carry' acc
            (Just ready, carry') -> do
              eAcc' <- foldManyWith parser (fromByteString ready) dec step acc
              case eAcc' of
                Left err   -> pure (Left err)
                Right !acc' -> loop parser carry' acc'

-- | Stream an NDJSON 'Handle' in bounded-memory chunks of @batchSize@ bytes,
-- reusing a single 'Parser' across the entire stream.
--
-- __Memory retention warning:__ If your accumulator retains decoded 'T.Text'
-- values across batches, use 'Data.Talos.OnDemand.decodeTextCopy' (or 'T.copy')
-- so retained slices do not pin each @batchSize@ 'PaddedBuffer' in memory.
foldNdjsonHandle
  :: Int
  -> Handle
  -> Decoder a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonHandle batchSize h =
  foldNdjsonSource (BS.hGet h (max 4096 batchSize))

-- | Stream an NDJSON file in bounded 1 MiB batches using a single reused 'Parser'.
--
-- __Memory retention warning:__ 'Data.Talos.OnDemand.decodeText' slices
-- unescaped strings zero-copy into each 1 MiB batch 'PaddedBuffer'. If your
-- accumulator retains decoded 'T.Text' values past the fold, retaining even one
-- string per batch will keep the entire file's batch buffers alive; use
-- 'Data.Talos.OnDemand.decodeTextCopy' (or 'T.copy') for retained strings.
foldNdjsonFile
  :: FilePath
  -> Decoder a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonFile path dec step acc0 =
  withBinaryFile path ReadMode $ \h ->
    foldNdjsonHandle defaultBatchSize h dec step acc0
