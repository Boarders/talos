{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Opt-in decode-only C intrinsics SIMD structural scan backend selected via
-- Cabal flag @-f+c-simd@ (disabled by default; default builds are 100% pure
-- Haskell, and encoding always stays pure Haskell SIMD).
--
-- Uses hardware SIMD instructions that GHC 10.0 does not yet expose as native
-- primops (@TBL@/@PSHUFB@, @CMEQ@/@PCMPEQB@, @ADDP@/@PMOVMSKB@, @UQSUB@ for
-- full-SIMD UTF-8 validation, hardware @POPCNT@/@PCLMULQDQ@). Zero CPP in
-- Haskell — Cabal swaps @backends/scan-c/@ in at this exact module boundary.
module Data.Talos.Internal.Scan.Simd
  ( simdAvailable
  , scanSimdInto
  , scanNdjsonSimdInto
  ) where

import Data.Int (Int64)
import Data.Talos.Error (ScanError(..))
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Scan.BitLogic (StructuralIndex(..), NdjsonIndex(..), DocBuf(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import GHC.Exts (ByteArray#, Int(..), MutableByteArray#, RealWorld, newByteArray#, unsafeFreezeByteArray#)
import GHC.IO (IO(..))

foreign import ccall unsafe "talos_scan_simd"
  c_talos_scan_simd :: ByteArray# -> Int64 -> MutableByteArray# RealWorld -> IO Int64

foreign import ccall unsafe "talos_scan_ndjson_simd"
  c_talos_scan_ndjson_simd
    :: ByteArray#
    -> Int64
    -> MutableByteArray# RealWorld
    -> MutableByteArray# RealWorld
    -> Int64
    -> Ptr Int64
    -> IO Int64

-- | Whether native hardware SIMD is enabled in this build (C intrinsics via @-f+c-simd@).
simdAvailable :: Bool
simdAvailable = True

-- | Run hardware C SIMD structural scan indexing into a pre-allocated
-- @MutableByteArray#@ of @Word32#@ via a single @unsafe@ FFI call.
scanSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> IO (Either ScanError StructuralIndex)
scanSimdInto (PaddedBuffer ba _ paddedLen) dst = do
  !res <- c_talos_scan_simd ba (fromIntegral paddedLen) dst
  case res of
    (-1) -> pure (Left UnclosedString)
    (-2) -> pure (Left UnescapedControlChar)
    (-3) -> pure (Left InvalidUtf8)
    (-4) -> pure (Left EmptyInput)
    (-5) -> pure (Left InputTooLarge)
    cnt  -> IO $ \s ->
      case unsafeFreezeByteArray# dst s of
        (# s', frozen #) -> (# s', Right (StructuralIndex frozen (fromIntegral cnt)) #)

-- | Run hardware C SIMD NDJSON structural scan indexing (recording both
-- structural byte offsets and per-line document start token indices in one pass).
-- Automatically retries with a worst-case @doc_starts@ buffer if a chunk has
-- denser lines than the initial compact capacity (< 16 bytes/line).
scanNdjsonSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> DocBuf
  -> IO (Either ScanError (NdjsonIndex, DocBuf))
scanNdjsonSimdInto (PaddedBuffer ba _ paddedLen) dst db0 =
  alloca $ \pDocCount -> runWith pDocCount db0
  where
    runWith pDocCount db@(DocBuf docCap docDst) = do
      !res <- c_talos_scan_ndjson_simd ba (fromIntegral paddedLen) dst docDst (fromIntegral docCap) pDocCount
      case res of
        (-1) -> pure (Left UnclosedString)
        (-2) -> pure (Left UnescapedControlChar)
        (-3) -> pure (Left InvalidUtf8)
        (-4) -> pure (Left EmptyInput)
        (-5) -> pure (Left InputTooLarge)
        (-6) -> do
          -- Dense tiny-line input exceeded compact docCap: grow to worst-case once
          let !worstCap = max (docCap * 2) ((paddedLen `div` 2) + 64)
          db' <- IO $ \s0 ->
            let !(I# bytes#) = worstCap * 4
            in case newByteArray# bytes# s0 of
                 (# s1, mba #) -> (# s1, DocBuf worstCap mba #)
          runWith pDocCount db'
        cnt  -> do
          !docCnt <- peek pDocCount
          IO $ \s ->
            case unsafeFreezeByteArray# dst s of
              (# s1, frozen #) ->
                case unsafeFreezeByteArray# docDst s1 of
                  (# s2, frozenDocs #) ->
                    (# s2, Right ( NdjsonIndex (StructuralIndex frozen (fromIntegral cnt))
                                               frozenDocs
                                               (fromIntegral docCnt)
                                 , db ) #)
