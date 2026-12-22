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
  ) where

import Data.Int (Int64)
import Data.Talos.Error (ScanError(..))
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Scan.BitLogic (StructuralIndex(..))
import GHC.Exts (ByteArray#, MutableByteArray#, RealWorld, unsafeFreezeByteArray#)
import GHC.IO (IO(..))

foreign import ccall unsafe "talos_scan_simd"
  c_talos_scan_simd :: ByteArray# -> Int64 -> MutableByteArray# RealWorld -> IO Int64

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
