{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- 128-bit SIMD ('Word8X16#') fast-path scanner/copier for UTF-8 JSON string
-- encoding, built on "Data.Talos.Simd.Vec16". Selected by Cabal when @flag(simd)@
-- is enabled (default).
module Data.Talos.Internal.Encode.Fast
  ( encodeTextFast
  ) where

import Data.ByteString.Builder.Internal (BufferRange(..), BuildStep, bufferFull)
import Data.Talos.Simd.Vec16
  ( anyMatch16#, firstMatchIndex16#, splat16#, zeroToMask16# )
import Data.Word (Word8)
import Foreign.Ptr (Ptr, minusPtr, plusPtr)
import GHC.Exts
import GHC.IO (IO(..))
import GHC.Prim
import GHC.Ptr (Ptr(..))

-- | Scan and bulk-copy 16 UTF-8 bytes per iteration using 128-bit SIMD.
-- When no quote (@"@), backslash (@\\@), or control byte (@< 0x20@) appears in
-- the 16-byte lane, emits a single vector store; otherwise copies the clean
-- prefix, delegates the offending byte to @onEscape@, and resumes.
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
      | isTrue# (p +# 16# ># end#) = onTail p br
      | ope `minusPtr` op < 22     = pure $ bufferFull 22 op (go p)
      | otherwise =
          let !v      = indexWord8ArrayAsWord8X16# ba# p
              !dQuote = xorWord8X16# v (splat16# 0x22##)
              !dSlash = xorWord8X16# v (splat16# 0x5C##)
              !dCtrl  = andWord8X16# v (splat16# 0xE0##)
              !minAll = minWord8X16# (minWord8X16# dQuote dSlash) dCtrl
              !maskV  = zeroToMask16# (splat16# 1##) minAll
          in if not (anyMatch16# maskV)
               then do
                 IO $ \s -> (# writeWord8OffAddrAsWord8X16# op# 0# v s, () #)
                 go (p +# 16#) (BufferRange (op `plusPtr` 16) ope)
               else do
                 let !badIdx# = firstMatchIndex16# maskV
                 if isTrue# (badIdx# ># 0#)
                   then IO $ \s -> (# copyByteArrayToAddr# ba# p op# badIdx# s, () #)
                   else pure ()
                 let !b = word2Int# (word8ToWord# (indexWord8Array# ba# (p +# badIdx#)))
                 op' <- onEscape (op `plusPtr` I# badIdx#) b
                 go (p +# badIdx# +# 1#) (BufferRange op' ope)
