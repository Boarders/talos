{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Portable 64-bit SWAR fast-path scanner/copier for UTF-8 JSON string encoding,
-- built on "Data.Talos.Simd.Swar". Selected by Cabal when @-f-simd@ is passed.
module Data.Talos.Internal.Encode.Fast
  ( encodeTextFast
  ) where

import Data.ByteString.Builder.Internal (BufferRange(..), BuildStep, bufferFull)
import Data.Talos.Simd.Swar
  ( eqByte8#, firstMatchIndex8#, matchCtrl8#, w64# )
import Data.Word (Word8)
import Foreign.Ptr (Ptr, minusPtr, plusPtr)
import GHC.Exts
import GHC.IO (IO(..))
import GHC.Ptr (Ptr(..))

-- | Scan and bulk-copy 8 UTF-8 bytes per iteration using 64-bit SWAR.
{-# INLINE encodeTextFast #-}
encodeTextFast
  :: ByteArray#
  -> Int#
  -> (Ptr Word8 -> Int# -> IO (Ptr Word8))
  -> (Int# -> BuildStep a)
  -> Int#
  -> BuildStep a
encodeTextFast ba# end# onEscape onTail = go
  where
    go p br@(BufferRange op@(Ptr op#) ope)
      | isTrue# (p +# 8# ># end#) = onTail p br
      | ope `minusPtr` op < 14    = pure $ bufferFull 14 op (go p)
      | otherwise =
          let !w      = indexWord8ArrayAsWord64# ba# p
              !mQuote = eqByte8# w (w64# 0x2222222222222222)
              !mSlash = eqByte8# w (w64# 0x5C5C5C5C5C5C5C5C)
              !mCtrl  = matchCtrl8# w
              !mask   = or64# (or64# mQuote mSlash) mCtrl
          in if isTrue# (eqWord64# mask (w64# 0))
               then do
                 IO $ \s -> (# writeWord64OffAddr# op# 0# w s, () #)
                 go (p +# 8#) (BufferRange (op `plusPtr` 8) ope)
               else do
                 let !badIdx# = firstMatchIndex8# mask
                 if isTrue# (badIdx# ># 0#)
                   then IO $ \s -> (# copyByteArrayToAddr# ba# p op# badIdx# s, () #)
                   else pure ()
                 let !b = word2Int# (word8ToWord# (indexWord8Array# ba# (p +# badIdx#)))
                 op' <- onEscape (op `plusPtr` I# badIdx#) b
                 go (p +# badIdx# +# 1#) (BufferRange op' ope)
