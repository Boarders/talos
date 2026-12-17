{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Memory-layout boundary for the structural scan and On-Demand decode passes.
--
-- A 'PaddedBuffer' stores immutable UTF-8 JSON bytes in a 64-byte-aligned
-- 'ByteArray#' padded with ASCII spaces (0x20) up to a multiple of 64 bytes
-- plus 64 bytes of trailing slack. This upholds two safety invariants:
--
-- 1. The structural scan can load full 64-byte (4 x 128-bit) SIMD chunks without per-load
--    bounds checks or out-of-bounds reads.
-- 2. Scalar number/string scans can always read past the end of a scalar token
--    and hit a delimiter (0x20 space) without risking an out-of-bounds read.
module Data.Talos.Internal.Buffer
  ( PaddedBuffer(..)
  , fromByteString
  , readPaddedFile
  , bufferLength
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Foreign.ForeignPtr (withForeignPtr)
import GHC.Exts
import GHC.IO (IO(..), unsafeDupablePerformIO)

-- | Immutable, 64-byte-aligned, space-padded UTF-8 JSON buffer.
data PaddedBuffer = PaddedBuffer
  { pbBytes  :: !ByteArray#
  , pbLen    :: !Int  -- ^ Original JSON byte length (excluding padding).
  , pbPadded :: !Int  -- ^ Rounded up to a multiple of 64 (at least 64).
  }

-- | Original unpadded byte length of the JSON input.
{-# INLINE bufferLength #-}
bufferLength :: PaddedBuffer -> Int
bufferLength = pbLen

-- | Copy a strict 'BS.ByteString' into a 64-byte-aligned, space-padded 'PaddedBuffer'.
fromByteString :: BS.ByteString -> PaddedBuffer
fromByteString bs = unsafeDupablePerformIO (fromByteStringIO bs)

fromByteStringIO :: BS.ByteString -> IO PaddedBuffer
fromByteStringIO bs = do
  let !len    = BS.length bs
      !padded = max 64 (((len + 63) `div` 64) * 64)
      !alloc  = padded + 64
      !(BSI.BS fptr bsLen) = bs
  withForeignPtr fptr $ \ptr -> IO $ \s0 ->
    case newAlignedPinnedByteArray# (unI# alloc) 64# s0 of
      (# s1, mba #) ->
        let !(Ptr addr#) = ptr
            !s2 = copyAddrToByteArray# addr# mba 0# (unI# bsLen) s1
            -- Pad trailing slack bytes with 0x20# (ASCII space ' ') so they remain
            -- invisible JSON whitespace to the structural scanner and terminate trailing scalars.
            !s3 = setByteArray# mba (unI# bsLen) (unI# (alloc - bsLen)) 0x20# s2
        in case unsafeFreezeByteArray# mba s3 of
             (# s4, ba #) -> (# s4, PaddedBuffer ba len padded #)
  where
    unI# (I# x) = x

-- | Read a file directly into a 'PaddedBuffer'.
readPaddedFile :: FilePath -> IO PaddedBuffer
readPaddedFile path = fromByteStringIO =<< BS.readFile path
