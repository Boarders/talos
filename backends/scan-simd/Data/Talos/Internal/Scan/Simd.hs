{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
-- Work around GHC 10 DWARF debug info (-g1/-g2/-g3) inserting source-note ticks
-- around integer literals inside shuffleWord8X16#, which causes GHC's backend
-- to reject them ("Vector shuffle: shuffle indices must be literals, 0 <= i < 32").
{-# OPTIONS_GHC -g0 #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- 128-bit SIMD ('Word8X16#') structural scan backend for GHC >= 10.0.
-- Compiles directly to ARM64 NEON (or x86_64 SSE/AVX) via GHC's Native Code
-- Generator or LLVM backend, with zero FFI and zero CPP.
--
-- == Swap Boundary & Missing GHC 10 SIMD Primops
--
-- This module (paired with "Data.Talos.Internal.Encode.Fast") is the entire
-- SIMD backend seam selected via Cabal @hs-source-dirs@ (@backends/scan-simd/@
-- vs @backends/scan-swar/@ vs @backends/scan-c/@). A future pure-Haskell
-- GHC 10.x/11 upgrade or the opt-in C FFI backend only needs to implement
-- 'simdAvailable' and 'scanSimdInto'.
--
-- Hardware SIMD instructions used by @simdjson@ that GHC 10.0 does not yet
-- expose as native primops (and how this module currently emulates them):
--
-- 1. __Vector byte table-lookup (@TBL@ / @PSHUFB@)__: used by @simdjson@ for
--    2-instruction character classification and SIMD UTF-8 validation. Here
--    replaced by 'matchOp16#'/'matchWs16#'/'matchCtrl16#' (XOR+UMIN) and the
--    ASCII fast-path + scalar 'validateUtf8Block#' fallback.
-- 2. __Vector byte equality / comparison (@CMEQ@ / @PCMPEQB@)__: emulated in
--    'eqByte16#' via 3 instructions (@xorWord8X16#@ + @minWord8X16#@ +
--    @minusWord8X16#@).
-- 3. __Pairwise add / movemask (@ADDP@ / @PMOVMSKB@)__: emulated in 'pairOr#'
--    via two @shuffleWord8X16#@ (@UZP1@/@UZP2@) + @orWord8X16#@.
-- 4. __Vector saturating sub & lane shifts (@UQSUB@ / @PSUBUSB@, byte @LSR@)__:
--    needed for full-SIMD UTF-8 validation.
-- 5. __Inline scalar @POPCNT@ & x86_64 @PCLMULQDQ@__: worked around in
--    "Data.Talos.Internal.Scan.BitLogic" via inline SWAR 'fastPopCnt64#'
--    (avoiding AArch64 NCG's out-of-line @hs_popcnt64@ call) and 6-step
--    shift-XOR 'prefixXor#'.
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
import GHC.Exts
  ( MutableByteArray#, RealWorld, Int(..), Int#, Word64#
  , Word8X16#, Word64X2#, unsafeCoerce#, isTrue#, (+#), (>=#), int2Word#
  )
import GHC.Prim
import GHC.IO (IO(..))

-- | Whether native 128-bit bitwise SIMD primops are enabled in this build.
simdAvailable :: Bool
simdAvailable = True

{-# INLINE splat16# #-}
splat16# :: Word# -> Word8X16#
splat16# w = broadcastWord8X16# (wordToWord8# w)

-- | Exact 16-byte equality producing 0xFF for match, 0x00 for non-match.
-- Emits 3 NEON instructions (+ 1 movi): eor.16b, umin.16b, sub.16b.
{-# INLINE eqByte16# #-}
eqByte16# :: Word8X16# -> Word# -> Word8X16# -> Word8X16#
eqByte16# vOne target v =
  let !d = xorWord8X16# v (splat16# target)
      !m = minWord8X16# d vOne
  in minusWord8X16# m vOne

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
  in minusWord8X16# (minWord8X16# dOp vOne) vOne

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
  in minusWord8X16# (minWord8X16# dWs vOne) vOne

-- | Classify 16 bytes for ASCII control characters (<= 0x1F): (b & 0xE0) == 0.
{-# INLINE matchCtrl16# #-}
matchCtrl16# :: Word8X16# -> Word8X16# -> Word8X16#
matchCtrl16# vOne v =
  let !hi = andWord8X16# v (splat16# 0xE0##)
  in minusWord8X16# (minWord8X16# hi vOne) vOne

-- | Pairwise OR of adjacent bytes across (a, b): UZP1 + UZP2 + ORR.
{-# INLINE pairOr# #-}
pairOr# :: Word8X16# -> Word8X16# -> Word8X16#
pairOr# a b =
  orWord8X16#
    (shuffleWord8X16# a b (# 0#,2#,4#,6#,8#,10#,12#,14#, 16#,18#,20#,22#,24#,26#,28#,30# #))
    (shuffleWord8X16# a b (# 1#,3#,5#,7#,9#,11#,13#,15#, 17#,19#,21#,23#,25#,27#,29#,31# #))

{-# INLINE reduce4to16# #-}
reduce4to16# :: Word8X16# -> Word8X16# -> Word8X16# -> Word8X16# -> Word8X16# -> Word8X16#
reduce4to16# vBitMask m0 m1 m2 m3 =
  let !b0 = andWord8X16# m0 vBitMask
      !b1 = andWord8X16# m1 vBitMask
      !b2 = andWord8X16# m2 vBitMask
      !b3 = andWord8X16# m3 vBitMask
      !p0 = pairOr# b0 b1
      !p1 = pairOr# b2 b3
  in pairOr# p0 p1

{-# INLINE finishPairMasks# #-}
finishPairMasks# :: Word8X16# -> Word8X16# -> (# Word64#, Word64# #)
finishPairMasks# qA qB =
  let !combined = pairOr# qA qB
  in unpackWord64X2# (unsafeCoerce# combined :: Word64X2#)

{-# INLINE finishSingleMask# #-}
finishSingleMask# :: Word8X16# -> Word64#
finishSingleMask# q =
  let !combined = pairOr# q q
      !(# lo, _ #) = unpackWord64X2# (unsafeCoerce# combined :: Word64X2#)
  in lo

-- | Run 128-bit SIMD structural scan indexing into a pre-allocated MutableByteArray# of Word32#.
scanSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> IO (Either ScanError StructuralIndex)
scanSimdInto (PaddedBuffer ba _ (I# paddedLen#)) dst = IO $ \s0 ->
  let !vOne = splat16# 1##
      !vBitMask = packWord8X16#
        (# wordToWord8# 0x01##, wordToWord8# 0x02##, wordToWord8# 0x04##, wordToWord8# 0x08##
         , wordToWord8# 0x10##, wordToWord8# 0x20##, wordToWord8# 0x40##, wordToWord8# 0x80##
         , wordToWord8# 0x01##, wordToWord8# 0x02##, wordToWord8# 0x04##, wordToWord8# 0x08##
         , wordToWord8# 0x10##, wordToWord8# 0x20##, wordToWord8# 0x40##, wordToWord8# 0x80## #)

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

                !orAll = orWord8X16# (orWord8X16# c0 c1) (orWord8X16# c2 c3)
                !hiVec = andWord8X16# orAll (splat16# 0x80##)
                !(# hiLo, hiHi #) = unpackWord64X2# (unsafeCoerce# hiVec :: Word64X2#)
                !hiBits = or64# hiLo hiHi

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

                -- ASCII fast-path: if all 64 bytes have high bit 0 (pure ASCII),
                -- stay in utf8Accept# only if the previous block ended on a clean
                -- codepoint boundary; otherwise reject (truncated multi-byte UTF-8
                -- across the block boundary, or a sticky prior UTF-8 error).
                !utf8St' =
                  case eqWord64# hiBits (w64# 0) of
                    1# -> if isTrue# (utf8St ==# Utf8Accept#) then Utf8Accept# else Utf8Reject#
                    _  -> validateUtf8Block# ba byteOff utf8St
            in case writeBitIndexes# dst outIdx (wordToWord32# (int2Word# byteOff)) structurals s of
                 (# s', outIdx' #) ->
                   go (byteOff +# 64#) outIdx' nextIsEsc' prevOutside' prevScalarEnd' unescErr' utf8St' s'
  -- Initial carry registers across 64-byte blocks:
  --   nextIsEsc     = 0                 (previous block ended with odd backslash run)
  --   prevOutside   = 0xFFFF..FFFF      (all-1s = outside string; 0 = inside string)
  --   prevScalarEnd = 1                 (byte 0 may start a scalar token)
  --   unescErr      = 0                 (bitmask of unescaped control chars in strings)
  --   utf8St        = Utf8Accept# (0#)  (UTF-8 DFA state: 0 = ACCEPT, 1..7 = mid-char, 12 = REJECT)
  in go 0# 0# (w64# 0) (w64# 0xFFFFFFFFFFFFFFFF) (w64# 1) (w64# 0) Utf8Accept# s0
