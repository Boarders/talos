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
  , ScanBackend(..)
  , ScanWorkspace
  , simdAvailable
  , defaultBackend
  , newScanWorkspace
  , indexBufferWith
  , indexBuffer
  , readStructuralOffset
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Talos.Error (ScanError(..))
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Scan.BitLogic (StructuralIndex(..))
import Data.Talos.Internal.Scan.Simd (simdAvailable, scanSimdInto)
import Data.Talos.Internal.Scan.Swar (scanSwarInto)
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
