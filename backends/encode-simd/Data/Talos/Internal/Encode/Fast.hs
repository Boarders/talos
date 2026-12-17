{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- 128-bit SIMD ('Word8X16#') fast-path scanner/copier for UTF-8 JSON string
-- encoding. Selected by Cabal when @flag(simd)@ is enabled (default). Zero CPP.
--
-- Note on GHC 10 SIMD primops: vector byte equality (@CMEQ@/@PCMPEQB@) and
-- movemask (@PMOVMSKB@) are not yet GHC primops, so the match mask is formed
-- via @xorWord8X16#@ + @minWord8X16#@ + @minusWord8X16#@ and unpacked as
-- @Word64X2#@. Replacing those once GHC exposes @eqWord8X16#@/@ltWord8X16#@
-- is local to 'encodeTextFast'.
module Data.Talos.Internal.Encode.Fast
  ( encodeTextFast
  ) where

import Data.ByteString.Builder.Internal (BufferRange(..), BuildStep, bufferFull)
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
              !dQuote = xorWord8X16# v (broadcastWord8X16# (wordToWord8# 0x22##))
              !dSlash = xorWord8X16# v (broadcastWord8X16# (wordToWord8# 0x5C##))
              !dCtrl  = andWord8X16# v (broadcastWord8X16# (wordToWord8# 0xE0##))
              !minAll = minWord8X16# (minWord8X16# dQuote dSlash) dCtrl
              !ones   = broadcastWord8X16# (wordToWord8# 1##)
              !maskV  = minusWord8X16# (minWord8X16# minAll ones) ones
              !(# lo, hi #) = unpackWord64X2# (unsafeCoerce# maskV)
          in if isTrue# (eqWord64# (or64# lo hi) (wordToWord64# 0##))
               then do
                 IO $ \s -> (# writeWord8OffAddrAsWord8X16# op# 0# v s, () #)
                 go (p +# 16#) (BufferRange (op `plusPtr` 16) ope)
               else do
                 let !badIdx# =
                       if isTrue# (neWord64# lo (wordToWord64# 0##))
                         then word2Int# (ctz64# lo) `uncheckedIShiftRL#` 3#
                         else 8# +# (word2Int# (ctz64# hi) `uncheckedIShiftRL#` 3#)
                 if isTrue# (badIdx# ># 0#)
                   then IO $ \s -> (# copyByteArrayToAddr# ba# p op# badIdx# s, () #)
                   else pure ()
                 let !b = word2Int# (word8ToWord# (indexWord8Array# ba# (p +# badIdx#)))
                 op' <- onEscape (op `plusPtr` I# badIdx#) b
                 go (p +# badIdx# +# 1#) (BufferRange op' ope)
