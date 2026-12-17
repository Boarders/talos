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
module Data.Talos.Stream
  ( -- * In-memory multi-document / NDJSON decoding
    decodeMany
  , decodeManyStream
  , decodeManyWith
  , foldMany
  , foldManyWith
    -- * Streaming-library-agnostic incremental chunk feeder
  , NdjsonCarry
  , emptyNdjsonCarry
  , ndjsonCarryBytes
  , feedNdjsonChunk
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
import Data.Word (Word8)
import System.IO (Handle, IOMode(..), withBinaryFile)

--------------------------------------------------------------------------------
-- Core multi-document walker over a single StructuralIndex
--------------------------------------------------------------------------------

walkManyPure :: PaddedBuffer -> StructuralIndex -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
walkManyPure pb idxs@(StructuralIndex _ total) dec step = go 0
  where
    go !tokIdx !acc
      | tokIdx >= total = Right acc
      | otherwise =
          case runDecoderAt defaultMaxDepth pb idxs tokIdx dec of
            Left err         -> Left err
            Right (nextI, a) -> go nextI (step acc a)

walkManyIO :: PaddedBuffer -> StructuralIndex -> Decoder a -> (b -> a -> IO b) -> b -> IO (Either JsonError b)
walkManyIO pb idxs@(StructuralIndex _ total) dec step = go 0
  where
    go !tokIdx !acc
      | tokIdx >= total = pure (Right acc)
      | otherwise =
          case runDecoderAt defaultMaxDepth pb idxs tokIdx dec of
            Left err         -> pure (Left err)
            Right (nextI, a) -> do
              !acc' <- step acc a
              go nextI acc'

--------------------------------------------------------------------------------
-- In-memory multi-document API
--------------------------------------------------------------------------------

-- | Decode all whitespace/newline-delimited JSON documents in a strict
-- 'BS.ByteString' in a single SIMD structural scan pass. Returns @Right []@ for
-- empty or whitespace-only input.
decodeMany :: FromJson a => BS.ByteString -> Either JsonError [a]
decodeMany bs = decodeManyStream (fromByteString bs) decodeJson

-- | Decode all documents in a 'PaddedBuffer' using a custom 'Decoder'
-- in a single SIMD structural scan pass.
decodeManyStream :: PaddedBuffer -> Decoder a -> Either JsonError [a]
decodeManyStream pb dec = reverse <$> foldMany pb dec (\acc a -> a : acc) []

-- | Pure left fold over all whitespace/newline-delimited documents in a
-- 'PaddedBuffer' using a single SIMD structural scan pass.
foldMany :: PaddedBuffer -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
foldMany pb dec step acc0 =
  case indexBuffer defaultBackend pb of
    Left EmptyInput -> Right acc0
    Left err        -> Left (ScanFailure err)
    Right idxs      -> walkManyPure pb idxs dec step acc0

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
      case walkManyPure pb idxs dec (\acc a -> a : acc) [] of
        Left err  -> pure (Left err)
        Right rev -> pure $! Right (reverse rev)

-- | IO left fold over all documents in a 'PaddedBuffer' reusing a 'Parser'.
foldManyWith :: Parser -> PaddedBuffer -> Decoder a -> (b -> a -> IO b) -> b -> IO (Either JsonError b)
foldManyWith parser pb dec step acc0 = do
  eIdx <- indexWithParser parser pb
  case eIdx of
    Left EmptyInput -> pure (Right acc0)
    Left err        -> pure (Left (ScanFailure err))
    Right idxs      -> walkManyIO pb idxs dec step acc0

--------------------------------------------------------------------------------
-- Library-agnostic incremental NDJSON chunk state machine
--------------------------------------------------------------------------------

-- | Carry buffer holding bytes from an incomplete trailing line between
-- arbitrary 'BS.ByteString' chunks (safe across 1-byte chunks and split UTF-8).
newtype NdjsonCarry = NdjsonCarry { unNdjsonCarry :: BS.ByteString }
  deriving (Show, Eq)

-- | Initial empty carry state for an incremental NDJSON stream.
emptyNdjsonCarry :: NdjsonCarry
emptyNdjsonCarry = NdjsonCarry BS.empty

-- | Inspect buffered trailing bytes waiting for a newline or EOF.
ndjsonCarryBytes :: NdjsonCarry -> BS.ByteString
ndjsonCarryBytes = unNdjsonCarry

-- | Split @carry <> chunk@ at the last newline (0x0A).
-- RFC 8259 forbids unescaped newlines inside JSON strings, so every newline
-- byte is guaranteed to be a document/whitespace boundary in NDJSON.
splitAtLastNewline :: NdjsonCarry -> BS.ByteString -> (Maybe BS.ByteString, NdjsonCarry)
splitAtLastNewline (NdjsonCarry carry) chunk =
  let !combined = if BS.null carry then chunk else carry <> chunk
  in case BS.elemIndexEnd 0x0A combined of
       Nothing -> (Nothing, NdjsonCarry combined)
       Just nl ->
         let !ready = BS.take (nl + 1) combined
             !rest  = BS.drop (nl + 1) combined
         in (Just ready, NdjsonCarry rest)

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

-- | Flush any remaining trailing document in 'NdjsonCarry' at EOF (reusing 'Parser').
finishNdjson
  :: Parser
  -> NdjsonCarry
  -> Decoder a
  -> IO (Either JsonError [a])
finishNdjson parser (NdjsonCarry carry) dec
  | BS.null carry = pure (Right [])
  | otherwise     = decodeManyWith parser (fromByteString carry) dec

-- | Error-resilient variant of 'feedNdjsonChunk': runs the fast single-pass
-- SIMD batch decoder first, and only falls back to per-line decoding when the
-- batch contains an error — yielding @[Either JsonError a]@ without losing
-- valid documents in the same chunk.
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
finishNdjsonLenient parser (NdjsonCarry carry) dec
  | isAllJsonWs carry = pure []
  | otherwise = do
      r <- decodeManyWith parser (fromByteString carry) dec
      pure $ case r of
        Left e     -> [Left e]
        Right docs -> map Right docs

-- | Pure (non-IO) incremental chunk feeder (allocates a structural index per chunk).
feedNdjsonChunkPure
  :: NdjsonCarry
  -> BS.ByteString
  -> Decoder a
  -> Either JsonError (NdjsonCarry, [a])
feedNdjsonChunkPure carry chunk dec =
  case splitAtLastNewline carry chunk of
    (Nothing, carry')    -> Right (carry', [])
    (Just ready, carry') -> do
      docs <- decodeManyStream (fromByteString ready) dec
      Right (carry', docs)

-- | Pure EOF flush counterpart to 'feedNdjsonChunkPure'.
finishNdjsonPure :: NdjsonCarry -> Decoder a -> Either JsonError [a]
finishNdjsonPure (NdjsonCarry carry) dec
  | BS.null carry = Right []
  | otherwise     = decodeManyStream (fromByteString carry) dec

isAllJsonWs :: BS.ByteString -> Bool
isAllJsonWs = BS.all isWsByte
  where
    isWsByte :: Word8 -> Bool
    isWsByte b = b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D

--------------------------------------------------------------------------------
-- Bounded-memory Handle / File streaming (built on feedNdjsonChunk)
--------------------------------------------------------------------------------

-- | Default batch size for 'foldNdjsonFile' (1 MiB, matching simdjson's @DEFAULT_BATCH_SIZE@).
defaultBatchSize :: Int
defaultBatchSize = 1024 * 1024

-- | Transport-agnostic bounded-memory NDJSON streamer consuming chunks from any
-- pull action returning 'BS.empty' on EOF (e.g. @Socket.recv sock 65536@, TLS
-- @recvData@, or @http-client@ @brRead@), reusing a single 'Parser'.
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
        then do
          eLast <- finishNdjson parser carry dec
          case eLast of
            Left err   -> pure (Left err)
            Right docs -> Right <$> foldM' step acc docs
        else do
          eRes <- feedNdjsonChunk parser carry chunk dec
          case eRes of
            Left err           -> pure (Left err)
            Right (carry', ds) -> do
              !acc' <- foldM' step acc ds
              loop parser carry' acc'

    foldM' _ !a []     = pure a
    foldM' f !a (x:xs) = f a x >>= \ !a' -> foldM' f a' xs

-- | Stream an NDJSON 'Handle' in bounded-memory chunks of @batchSize@ bytes,
-- reusing a single 'Parser' across the entire stream.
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
foldNdjsonFile
  :: FilePath
  -> Decoder a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonFile path dec step acc0 =
  withBinaryFile path ReadMode $ \h ->
    foldNdjsonHandle defaultBatchSize h dec step acc0
