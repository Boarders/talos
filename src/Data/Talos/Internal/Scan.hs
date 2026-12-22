{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Structural scan indexing facade and reusable workspace management.
--
-- Mirrors simdjson's separation between:
--   * A reusable 'ScanWorkspace' (holds the pre-allocated 'Word32' structural
--     index scratch buffer so repeated parses allocate zero index memory).
--   * One-shot pure indexing ('indexBuffer') for convenience.
--   * Explicit backend selection ('SimdBackend' vs 'SwarBackend') for testing
--     and benchmarking.
module Data.Talos.Internal.Scan
  ( StructuralIndex(..)
  , NdjsonIndex(..)
  , ScanBackend(..)
  , ScanWorkspace
  , NdjsonWorkspace
  , simdAvailable
  , defaultBackend
  , newScanWorkspace
  , indexBufferWith
  , indexBuffer
  , readStructuralOffset
  , newNdjsonWorkspace
  , indexNdjsonBufferWith
  , indexNdjsonBuffer
  , readDocStart
  , docTokenRange
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Talos.Error (ScanError(..))
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Scan.BitLogic (StructuralIndex(..), NdjsonIndex(..), DocBuf(..))
import Data.Talos.Internal.Scan.Simd (simdAvailable, scanSimdInto, scanNdjsonSimdInto)
import Data.Talos.Internal.Scan.Swar (scanSwarInto, scanNdjsonSwarInto)
import Data.Word (Word32)
import GHC.Exts
import GHC.IO (IO(..), unsafeDupablePerformIO)
import GHC.Word (Word32(..))

data ScanBackend
  = SimdBackend  -- ^ 128-bit NEON/SSE SIMD on GHC >= 10.0 (falls back to SWAR on older GHCs)
  | SwarBackend  -- ^ Portable 64-bit SWAR backend
  deriving (Show, Eq)

-- | Best structural scan backend supported by the current compiler.
defaultBackend :: ScanBackend
defaultBackend = if simdAvailable then SimdBackend else SwarBackend

data ScratchBuf = ScratchBuf !Int !(MutableByteArray# RealWorld)

sbCapacity :: ScratchBuf -> Int
sbCapacity (ScratchBuf c _) = c

-- | Reusable scratch buffer for structural scan indexing (analogous to
-- @simdjson::ondemand::parser@). Not thread-safe; allocate one per worker thread.
newtype ScanWorkspace = ScanWorkspace (IORef ScratchBuf)

allocScratch :: Int -> IO ScratchBuf
allocScratch cap = IO $ \s0 ->
  let !(I# bytes#) = cap * 4
  in case newByteArray# bytes# s0 of
       (# s1, mba #) -> (# s1, ScratchBuf cap mba #)

-- | Create a reusable structural scan workspace pre-sized for documents up to @initialBytes@ bytes.
newScanWorkspace :: Int -> IO ScanWorkspace
newScanWorkspace initialBytes = do
  let !cap = max 256 (initialBytes + 256)
  buf <- allocScratch cap
  ScanWorkspace <$> newIORef buf

-- | Maximum supported padded buffer length (fits safely in 32-bit structural offsets).
maxScanBufferBytes :: Int
maxScanBufferBytes = 0xFFFF0000

-- | Run structural scan indexing into a reusable 'ScanWorkspace' (grows automatically if needed).
--
-- Note: the returned 'StructuralIndex' shares the workspace's backing array, so
-- consume it (via On-Demand decoding) before reusing the workspace on the next document.
indexBufferWith
  :: ScanBackend
  -> ScanWorkspace
  -> PaddedBuffer
  -> IO (Either ScanError StructuralIndex)
indexBufferWith backend (ScanWorkspace ref) pb@(PaddedBuffer _ _ padded)
  | padded > maxScanBufferBytes = pure (Left InputTooLarge)
  | otherwise = do
      let !needed = padded + 256
      sb <- readIORef ref
      ScratchBuf _ mba <-
        if sbCapacity sb >= needed
          then pure sb
          else do
            let !newCap = max needed (sbCapacity sb * 2)
            sb' <- allocScratch newCap
            writeIORef ref sb'
            pure sb'
      case backend of
        SimdBackend -> scanSimdInto pb mba
        SwarBackend -> scanSwarInto pb mba

-- | Pure, self-contained structural scan indexing (allocates a fresh immutable 'StructuralIndex').
indexBuffer :: ScanBackend -> PaddedBuffer -> Either ScanError StructuralIndex
indexBuffer backend pb@(PaddedBuffer _ _ padded)
  | padded > maxScanBufferBytes = Left InputTooLarge
  | otherwise = unsafeDupablePerformIO $ do
      ScratchBuf _ mba <- allocScratch (padded + 256)
      case backend of
        SimdBackend -> scanSimdInto pb mba
        SwarBackend -> scanSwarInto pb mba

-- | Read the @i@-th structural byte offset from a 'StructuralIndex'.
{-# INLINE readStructuralOffset #-}
readStructuralOffset :: StructuralIndex -> Int -> Word32
readStructuralOffset (StructuralIndex ba _) (I# i#) = W32# (indexWord32Array# ba i#)

--------------------------------------------------------------------------------
-- Stage-1 NDJSON workspace & indexing (structural offsets + per-line doc starts)
--------------------------------------------------------------------------------

data NdjsonScratch = NdjsonScratch
  !Int !(MutableByteArray# RealWorld)  -- structural offsets Word32# buffer
  !DocBuf                              -- growable doc starts Word32# buffer

allocNdjsonScratch :: Int -> Int -> IO NdjsonScratch
allocNdjsonScratch tokCap docCap = IO $ \s0 ->
  let !(I# tokBytes#) = tokCap * 4
      !(I# docBytes#) = docCap * 4
  in case newByteArray# tokBytes# s0 of
       (# s1, tokMba #) ->
         case newByteArray# docBytes# s1 of
           (# s2, docMba #) -> (# s2, NdjsonScratch tokCap tokMba (DocBuf docCap docMba) #)

-- | Compact initial @docStarts@ capacity in 'Word32' entries (~1/16th of byte
-- length + 64, 8x smaller than worst-case @padded / 2@). Real-world NDJSON
-- (avg line >= 16 bytes) fits without ever growing; denser tiny-line inputs
-- grow automatically on demand.
compactDocCap :: Int -> Int
compactDocCap padded = max 256 ((padded `div` 16) + 64)

-- | Reusable scratch buffers for Stage-1 NDJSON structural + doc-start indexing.
-- Holds both the structural token offset array and the growable per-line
-- doc-start array so repeated chunks allocate zero index memory. Not
-- thread-safe; allocate one per worker thread.
newtype NdjsonWorkspace = NdjsonWorkspace (IORef NdjsonScratch)

-- | Create a reusable NDJSON scan workspace pre-sized for chunks up to
-- @initialBytes@ bytes.
newNdjsonWorkspace :: Int -> IO NdjsonWorkspace
newNdjsonWorkspace initialBytes = do
  let !tokCap = max 256 (initialBytes + 256)
      !docCap = compactDocCap initialBytes
  buf <- allocNdjsonScratch tokCap docCap
  NdjsonWorkspace <$> newIORef buf

-- | Run Stage-1 NDJSON structural + per-line doc-start indexing into a reusable
-- 'NdjsonWorkspace' (grows automatically if needed).
--
-- Note: the returned 'NdjsonIndex' shares the workspace's backing arrays, so
-- consume it before reusing the workspace on the next chunk.
indexNdjsonBufferWith
  :: ScanBackend
  -> NdjsonWorkspace
  -> PaddedBuffer
  -> IO (Either ScanError NdjsonIndex)
indexNdjsonBufferWith backend (NdjsonWorkspace ref) pb@(PaddedBuffer _ _ padded)
  | padded > maxScanBufferBytes = pure (Left InputTooLarge)
  | otherwise = do
      let !neededTok = padded + 256
          !neededDoc = compactDocCap padded
      sb@(NdjsonScratch tokCap _ (DocBuf docCap _)) <- readIORef ref
      NdjsonScratch curTokCap tokMba db0 <-
        if tokCap >= neededTok && docCap >= neededDoc
          then pure sb
          else do
            let !newTokCap = max neededTok (tokCap * 2)
                !newDocCap = max neededDoc (docCap * 2)
            sb' <- allocNdjsonScratch newTokCap newDocCap
            writeIORef ref sb'
            pure sb'
      eRes <- case backend of
        SimdBackend -> scanNdjsonSimdInto pb tokMba db0
        SwarBackend -> scanNdjsonSwarInto pb tokMba db0
      case eRes of
        Left err -> pure (Left err)
        Right (ni, db'@(DocBuf newCap _)) -> do
          let !(DocBuf oldCap _) = db0
          if newCap /= oldCap
            then writeIORef ref (NdjsonScratch curTokCap tokMba db')
            else pure ()
          pure (Right ni)

-- | Pure, self-contained Stage-1 NDJSON indexing (allocates fresh immutable
-- structural and per-line doc-start arrays).
indexNdjsonBuffer :: ScanBackend -> PaddedBuffer -> Either ScanError NdjsonIndex
indexNdjsonBuffer backend pb@(PaddedBuffer _ _ padded)
  | padded > maxScanBufferBytes = Left InputTooLarge
  | otherwise = unsafeDupablePerformIO $ do
      let !tokCap = padded + 256
          !docCap = compactDocCap padded
      NdjsonScratch _ tokMba db0 <- allocNdjsonScratch tokCap docCap
      eRes <- case backend of
        SimdBackend -> scanNdjsonSimdInto pb tokMba db0
        SwarBackend -> scanNdjsonSwarInto pb tokMba db0
      pure (fmap fst eRes)

-- | Read the starting structural token index of document @k@ (valid for
-- @0 <= k <= niDocCount@; @k == niDocCount@ yields the sentinel @siCount@).
{-# INLINE readDocStart #-}
readDocStart :: NdjsonIndex -> Int -> Word32
readDocStart (NdjsonIndex _ docBa _) (I# k#) = W32# (indexWord32Array# docBa k#)

-- | Half-open structural token index range @(startTok, endTok)@ owned by
-- document @k@ (for @0 <= k < niDocCount@).
{-# INLINE docTokenRange #-}
docTokenRange :: NdjsonIndex -> Int -> (Int, Int)
docTokenRange (NdjsonIndex _ docBa _) (I# k#) =
  let !s# = word2Int# (word32ToWord# (indexWord32Array# docBa k#))
      !e# = word2Int# (word32ToWord# (indexWord32Array# docBa (k# +# 1#)))
  in (I# s#, I# e#)
