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
  , bufferToByteString
  , readPaddedFile
  , bufferLength
  ) where

import Control.DeepSeq (NFData(..))
import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.String (IsString(..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Ptr (plusPtr)
import GHC.Exts
import GHC.IO (IO(..), unsafeDupablePerformIO)
import System.IO (IOMode(..), hFileSize, hGetBuf, withBinaryFile)

-- | Immutable, 64-byte-aligned, space-padded UTF-8 JSON buffer.
data PaddedBuffer = PaddedBuffer
  { pbBytes  :: !ByteArray#
  , pbLen    :: !Int  -- ^ Original JSON byte length (excluding padding).
  , pbPadded :: !Int  -- ^ Rounded up to a multiple of 64 (at least 64).
  }

instance NFData PaddedBuffer where
  rnf (PaddedBuffer !_ !_ !_) = ()

-- | Allows writing JSON literals directly as 'PaddedBuffer' values under
-- @OverloadedStrings@ (UTF-8 encoded via 'TE.encodeUtf8').
instance IsString PaddedBuffer where
  fromString = fromByteString . TE.encodeUtf8 . T.pack

-- | Original unpadded byte length of the JSON input.
{-# INLINE bufferLength #-}
bufferLength :: PaddedBuffer -> Int
bufferLength = pbLen

-- | Extract the original unpadded UTF-8 bytes of a 'PaddedBuffer' as a strict
-- 'BS.ByteString' (e.g. for passing to 'Data.Talos.Diagnostic.formatJsonError').
bufferToByteString :: PaddedBuffer -> BS.ByteString
bufferToByteString (PaddedBuffer ba (I# len#) _)
  | isTrue# (len# <=# 0#) = BS.empty
  | otherwise = unsafeDupablePerformIO $ BSI.create (I# len#) $ \(Ptr dst#) ->
      IO $ \s -> (# copyByteArrayToAddr# ba 0# dst# len# s, () #)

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

-- | Read a file directly into a 64-byte-aligned 'PaddedBuffer' with zero
-- intermediate 'BS.ByteString' copy for regular seekable files (falling back
-- to 'BS.hGetContents' for pipes/sockets/non-seekable streams).
readPaddedFile :: FilePath -> IO PaddedBuffer
readPaddedFile path = withBinaryFile path ReadMode $ \h -> do
  eSz <- try (hFileSize h) :: IO (Either SomeException Integer)
  case eSz of
    Right sz | sz >= 0 && sz <= toInteger ((maxBound :: Int) - 128) -> do
      let !len    = fromInteger sz :: Int
          !padded = max 64 (((len + 63) `div` 64) * 64)
          !alloc  = padded + 64
      readExactIntoPinned h len padded alloc
    _ -> fromByteStringIO =<< BS.hGetContents h
  where
    unI# (I# x) = x

    readExactIntoPinned h len padded alloc = do
      !(MutableBA mba) <- IO $ \s0 ->
        case newAlignedPinnedByteArray# (unI# alloc) 64# s0 of
          (# s1, m #) -> (# s1, MutableBA m #)
      let !basePtr = Ptr (mutableByteArrayContents# mba)
      actualLen <- fillLoop h basePtr 0 len
      -- If the file grew while reading, fall back to reading the remainder.
      extra <- BS.hGetContents h
      if BS.null extra
        then IO $ \s0 ->
          let !s1 = setByteArray# mba (unI# actualLen) (unI# (alloc - actualLen)) 0x20# s0
          in case unsafeFreezeByteArray# mba s1 of
               (# s2, ba #) -> (# s2, PaddedBuffer ba actualLen padded #)
        else do
          prefix <- IO $ \s0 ->
            case unsafeFreezeByteArray# mba s0 of
              (# s1, ba #) -> (# s1, bufferToByteString (PaddedBuffer ba actualLen padded) #)
          fromByteStringIO (prefix <> extra)

    fillLoop h ptr !got !want
      | got >= want = pure got
      | otherwise = do
          n <- hGetBuf h (ptr `plusPtr` got) (want - got)
          if n == 0 then pure got else fillLoop h ptr (got + n) want

data MutableBA = MutableBA !(MutableByteArray# RealWorld)
