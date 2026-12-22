{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
-- Work around GHC 10 DWARF debug info (-g1/-g2/-g3) inserting source-note ticks
-- around integer literals inside inlined shuffleWord8X16# calls from Vec16.
{-# OPTIONS_GHC -g0 #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- 128-bit SIMD ('Word8X16#') JSON structural scan backend built on
-- "Data.Talos.Simd.Vec16" for GHC >= 10.0.
module Data.Talos.Internal.Scan.Simd
  ( simdAvailable
  , scanSimdInto
  ) where

import Data.Talos.Error (ScanError)
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Scan.BitLogic
  ( StructuralIndex(..), w64#, structuralStep#, writeBitIndexes#
  , pattern Utf8Accept#, pattern Utf8Reject#, validateUtf8Block#, finishScanError#
  )
import Data.Talos.Simd.Vec16
  ( anyHighBit4x16#, bitMask16#, eqByte16#, finishPairMasks#
  , finishSingleMask#, matchCtrl16#, reduce4to16#, simdAvailable, splat16#
  , zeroToMask16#
  )
import GHC.Exts
  ( MutableByteArray#, RealWorld, Int(..), Int#, Word8X16#
  , isTrue#, (+#), (>=#), int2Word#
  )
import GHC.Prim
import GHC.IO (IO(..))

-- | Classify 16 bytes for the 6 JSON structural operators: , : [ ] { }
{-# INLINE matchOp16# #-}
matchOp16# :: Word8X16# -> Word8X16# -> Word8X16#
matchOp16# vOne v =
  let !curl   = orWord8X16# v (splat16# 0x20##)
      !dOpen  = xorWord8X16# curl (splat16# 0x7B##) -- '[' or '{'
      !dClose = xorWord8X16# curl (splat16# 0x7D##) -- ']' or '}'
      !dComma = xorWord8X16# v    (splat16# 0x2C##) -- ','
      !dColon = xorWord8X16# v    (splat16# 0x3A##) -- ':'
      !dOp    = minWord8X16# (minWord8X16# dOpen dClose)
                             (minWord8X16# dComma dColon)
  in zeroToMask16# vOne dOp

-- | Classify 16 bytes for the 4 JSON whitespace characters: ' ', '\t', '\n', '\r'.
{-# INLINE matchWs16# #-}
matchWs16# :: Word8X16# -> Word8X16# -> Word8X16#
matchWs16# vOne v =
  let !dSp = xorWord8X16# v (splat16# 0x20##)
      !dTb = xorWord8X16# v (splat16# 0x09##)
      !dNl = xorWord8X16# v (splat16# 0x0A##)
      !dCr = xorWord8X16# v (splat16# 0x0D##)
      !dWs = minWord8X16# (minWord8X16# dSp dTb)
                          (minWord8X16# dNl dCr)
  in zeroToMask16# vOne dWs

-- | Run 128-bit SIMD structural scan indexing into a pre-allocated MutableByteArray# of Word32#.
scanSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> IO (Either ScanError StructuralIndex)
scanSimdInto (PaddedBuffer ba _ (I# paddedLen#)) dst = IO $ \s0 ->
  let !vOne     = splat16# 1##
      !vBitMask = bitMask16# (# #)

      go byteOff outIdx nextIsEsc prevOutside prevScalarEnd unescErr utf8St s
        | isTrue# (byteOff >=# paddedLen#) =
            case finishScanError# outIdx prevOutside unescErr utf8St of
              Just err -> (# s, Left err #)
              Nothing  ->
                case unsafeFreezeByteArray# dst s of
                  (# s', frozen #) -> (# s', Right (StructuralIndex frozen (I# outIdx)) #)
        | otherwise =
            let !c0 = indexWord8ArrayAsWord8X16# ba byteOff
                !c1 = indexWord8ArrayAsWord8X16# ba (byteOff +# 16#)
                !c2 = indexWord8ArrayAsWord8X16# ba (byteOff +# 32#)
                !c3 = indexWord8ArrayAsWord8X16# ba (byteOff +# 48#)

                !hiBits = anyHighBit4x16# c0 c1 c2 c3

                !qBs = reduce4to16# vBitMask
                         (eqByte16# vOne 0x5C## c0) (eqByte16# vOne 0x5C## c1)
                         (eqByte16# vOne 0x5C## c2) (eqByte16# vOne 0x5C## c3)
                !qQt = reduce4to16# vBitMask
                         (eqByte16# vOne 0x22## c0) (eqByte16# vOne 0x22## c1)
                         (eqByte16# vOne 0x22## c2) (eqByte16# vOne 0x22## c3)
                !(# bsMask, qtRaw #) = finishPairMasks# qBs qQt

                !qOp = reduce4to16# vBitMask
                         (matchOp16# vOne c0) (matchOp16# vOne c1)
                         (matchOp16# vOne c2) (matchOp16# vOne c3)
                !qWs = reduce4to16# vBitMask
                         (matchWs16# vOne c0) (matchWs16# vOne c1)
                         (matchWs16# vOne c2) (matchWs16# vOne c3)
                !(# opMask, wsMask #) = finishPairMasks# qOp qWs

                !qCtrl = reduce4to16# vBitMask
                           (matchCtrl16# vOne c0) (matchCtrl16# vOne c1)
                           (matchCtrl16# vOne c2) (matchCtrl16# vOne c3)
                !ctrlMask = finishSingleMask# qCtrl

                !(# structurals, nextIsEsc', prevOutside', prevScalarEnd', unescErr' #) =
                  structuralStep# bsMask qtRaw opMask wsMask ctrlMask
                                  nextIsEsc prevOutside prevScalarEnd unescErr

                !utf8St' =
                  case eqWord64# hiBits (w64# 0) of
                    1# -> if isTrue# (utf8St ==# Utf8Accept#) then Utf8Accept# else Utf8Reject#
                    _  -> validateUtf8Block# ba byteOff utf8St
            in case writeBitIndexes# dst outIdx (wordToWord32# (int2Word# byteOff)) structurals s of
                 (# s', outIdx' #) ->
                   go (byteOff +# 64#) outIdx' nextIsEsc' prevOutside' prevScalarEnd' unescErr' utf8St' s'
  in go 0# 0# (w64# 0) (w64# 0xFFFFFFFFFFFFFFFF) (w64# 1) (w64# 0) Utf8Accept# s0
