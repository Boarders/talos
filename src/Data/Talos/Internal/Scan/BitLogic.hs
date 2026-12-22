{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Shared scalar bit-parallel structural scan state machine (used by both the 128-bit
-- SIMD backend and the portable 64-bit SWAR backend).
--
-- Everything in this module operates on 64-bit bitmasks representing one 64-byte
-- block of JSON input, matching simdjson's generic structural scan algorithms:
--   * Branchless backslash-run parity ('escapeStep#')
--   * 6-step shift-XOR cumulative string-span mask ('prefixXor#')
--   * Pseudo-structural token start detection ('structuralStep#')
--   * Unrolled RBIT + CLZ bit-to-index extraction ('writeBitIndexes#')
--   * Zero-CAF RFC 3629 UTF-8 state machine for non-ASCII blocks ('validateUtf8Block#')
module Data.Talos.Internal.Scan.BitLogic
  ( StructuralIndex(..)
  , w64#
  , prefixXor#
  , escapeStep#
  , structuralStep#
  , fastPopCnt64#
  , writeBitIndexes#
  , pattern Utf8Accept#
  , pattern Utf8Reject#
  , validateUtf8Block#
  , finishScanError#
  ) where

import Data.Talos.Error (ScanError(..))
import Data.Word (Word64)
import GHC.Exts
import GHC.Word (Word64(..))

-- | Immutable structural scan output: a flat array of 'Word32' byte offsets locating
-- every structural character and scalar start outside strings.
data StructuralIndex = StructuralIndex
  { siOffsets :: !ByteArray#
  , siCount   :: !Int
  }

{-# INLINE w64# #-}
w64# :: Word64 -> Word64#
w64# (W64# x) = x

-- | Cumulative prefix XOR over a 64-bit word.
-- Mirrors simdjson's ARM64 backend, which intentionally uses 6 GPR shift-XORs
-- instead of PMULL to avoid GPR<->FP cross-domain latency.
{-# INLINE prefixXor# #-}
prefixXor# :: Word64# -> Word64#
prefixXor# x0 =
  let !x1 = xor64# x0 (uncheckedShiftL64# x0 1#)
      !x2 = xor64# x1 (uncheckedShiftL64# x1 2#)
      !x3 = xor64# x2 (uncheckedShiftL64# x2 4#)
      !x4 = xor64# x3 (uncheckedShiftL64# x3 8#)
      !x5 = xor64# x4 (uncheckedShiftL64# x4 16#)
      !x6 = xor64# x5 (uncheckedShiftL64# x5 32#)
  in x6

-- | Branchless simdjson escape scanner (json_escape_scanner.h).
-- Given the backslash mask for the current 64-byte block and whether byte 0 is
-- escaped by a trailing backslash from the previous block, returns
-- @(# escapedMask, nextIsEscaped #)@.
{-# INLINE escapeStep# #-}
escapeStep# :: Word64# -> Word64# -> (# Word64#, Word64# #)
escapeStep# bsMask nextIsEsc =
  case eqWord64# bsMask (w64# 0) of
    1# -> (# nextIsEsc, w64# 0 #)
    _  ->
      let !oddBits    = w64# 0xAAAAAAAAAAAAAAAA
          !potEsc     = and64# bsMask (not64# nextIsEsc)
          !maybeEsc   = uncheckedShiftL64# potEsc 1#
          !escAndTerm = xor64# (subWord64# (or64# maybeEsc oddBits) potEsc) oddBits
          !escaped    = xor64# escAndTerm (or64# bsMask nextIsEsc)
          !escapeCh   = and64# escAndTerm bsMask
          !nextEsc'   = uncheckedShiftRL64# escapeCh 63#
      in (# escaped, nextEsc' #)

-- | Combine the 5 per-block character-class bitmasks with carried-over block
-- state into the 64-bit structural/pseudo-structural bitmask and updated carry state.
--
-- Returns @(# structurals, nextIsEsc', prevOutside', prevScalarEnd', unescErr' #)@.
{-# INLINE structuralStep# #-}
structuralStep#
  :: Word64# -- bsMask
  -> Word64# -- qtRaw
  -> Word64# -- opMask
  -> Word64# -- wsMask
  -> Word64# -- ctrlMask
  -> Word64# -- nextIsEsc
  -> Word64# -- prevOutside
  -> Word64# -- prevScalarEnd
  -> Word64# -- unescErr
  -> (# Word64#, Word64#, Word64#, Word64#, Word64# #)
structuralStep# bsMask qtRaw opMask wsMask ctrlMask nextIsEsc prevOutside prevScalarEnd unescErr =
  let !(# escaped, nextIsEsc' #) = escapeStep# bsMask nextIsEsc
      !quote            = and64# qtRaw (not64# escaped)
      !outsideString    = xor64# (prefixXor# quote) prevOutside
      !prevOutside'     = int64ToWord64# (uncheckedIShiftRA64# (word64ToInt64# outsideString) 63#)
      !notStringTail    = xor64# outsideString quote
      !unescErr'        = or64# unescErr (and64# ctrlMask (not64# outsideString))
      !scalarEnd        = or64# (or64# opMask wsMask) quote
      !followsScalarEnd = or64# (uncheckedShiftL64# scalarEnd 1#) prevScalarEnd
      !prevScalarEnd'   = uncheckedShiftRL64# scalarEnd 63#
      !potentialStruct  = or64# opMask (and64# followsScalarEnd (not64# wsMask))
      !structurals      = and64# potentialStruct notStringTail
  in (# structurals, nextIsEsc', prevOutside', prevScalarEnd', unescErr' #)

-- | Inline branchless SWAR popcount64.
-- Avoids GHC AArch64 NCG's out-of-line C call to hs_popcnt64, which would
-- clobber caller-saved NEON registers and cause dozens of stack spills per block.
{-# INLINE fastPopCnt64# #-}
fastPopCnt64# :: Word64# -> Int#
fastPopCnt64# x0 =
  let !m55 = w64# 0x5555555555555555
      !m33 = w64# 0x3333333333333333
      !m0f = w64# 0x0F0F0F0F0F0F0F0F
      !m01 = w64# 0x0101010101010101
      !x1  = subWord64# x0 (and64# (uncheckedShiftRL64# x0 1#) m55)
      !x2  = plusWord64# (and64# x1 m33) (and64# (uncheckedShiftRL64# x1 2#) m33)
      !x3  = and64# (plusWord64# x2 (uncheckedShiftRL64# x2 4#)) m0f
  in word2Int# (word64ToWord# (uncheckedShiftRL64# (timesWord64# x3 m01) 56#))

-- | Extract set bits of a 64-bit structural mask into a MutableByteArray# of Word32#.
-- Mirrors simdjson's ARM64 bit_indexer::write: one RBIT + unrolled CLZ loop
-- with zero C calls and zero vector register spills.
-- Caller must ensure at least 64 Word32 slots of slack in @dst@.
{-# INLINE writeBitIndexes# #-}
writeBitIndexes#
  :: MutableByteArray# s
  -> Int#       -- current output index (in Word32 units)
  -> Word32#    -- base byte offset of this 64-byte block
  -> Word64#    -- 64-bit structural bitmask
  -> State# s
  -> (# State# s, Int# #)
writeBitIndexes# dst outIdx base bits0 s0 =
  case eqWord64# bits0 (w64# 0) of
    1# -> (# s0, outIdx #)
    _  ->
      let !cnt# = fastPopCnt64# bits0
          !rev0 = bitReverse64# bits0
      in if isTrue# (cnt# >=# 4#)
           then case write4# dst outIdx base rev0 s0 of
                  (# s1, rev4 #) ->
                    let !s2 = writeLoop# dst (outIdx +# 4#) base rev4 s1
                    in (# s2, outIdx +# cnt# #)
           else
             let !s1 = writeLoop# dst outIdx base rev0 s0
             in (# s1, outIdx +# cnt# #)
  where
    {-# INLINE write1# #-}
    write1# :: MutableByteArray# s -> Int# -> Word32# -> Word64# -> State# s -> (# State# s, Word64# #)
    write1# arr i b rev s =
      let !lzW# = clz64# rev
          !lzI# = word2Int# lzW#
          !val# = plusWord32# b (wordToWord32# lzW#)
          !rev' = xor64# rev (uncheckedShiftRL64# (w64# 0x8000000000000000) lzI#)
          !s'   = writeWord32Array# arr i val# s
      in (# s', rev' #)

    {-# INLINE write4# #-}
    write4# :: MutableByteArray# s -> Int# -> Word32# -> Word64# -> State# s -> (# State# s, Word64# #)
    write4# arr i b r0 s =
      case write1# arr i b r0 s of
        (# s1, r1 #) -> case write1# arr (i +# 1#) b r1 s1 of
          (# s2, r2 #) -> case write1# arr (i +# 2#) b r2 s2 of
            (# s3, r3 #) -> write1# arr (i +# 3#) b r3 s3

    writeLoop# :: MutableByteArray# s -> Int# -> Word32# -> Word64# -> State# s -> State# s
    writeLoop# arr i b r s =
      case eqWord64# r (w64# 0) of
        1# -> s
        _  -> case write1# arr i b r s of
          (# s1, r1 #) -> writeLoop# arr (i +# 1#) b r1 s1

-- | UTF-8 validator state: clean codepoint boundary (ACCEPT).
pattern Utf8Accept# :: Int#
pattern Utf8Accept# = 0#

-- | UTF-8 validator state: absorbing error state (REJECT).
pattern Utf8Reject# :: Int#
pattern Utf8Reject# = 12#

-- | Pure zero-CAF RFC 3629 UTF-8 state machine for non-ASCII 64-byte blocks.
-- States: 'Utf8Accept#' (0) = ACCEPT, 1..7 = expecting 1..3 continuation bytes,
-- 'Utf8Reject#' (12) = REJECT (absorbing).
{-# INLINE validateUtf8Block# #-}
validateUtf8Block# :: ByteArray# -> Int# -> Int# -> Int#
validateUtf8Block# ba off st0 = go 0# st0
  where
    go i st
      | isTrue# (i >=# 64#)           = st
      | isTrue# (st ==# Utf8Reject#)  = Utf8Reject#
      | otherwise =
          let !b = word2Int# (word8ToWord# (indexWord8Array# ba (off +# i)))
              !st' = stepUtf8# st b
          in go (i +# 1#) st'

{-# INLINE stepUtf8# #-}
stepUtf8# :: Int# -> Int# -> Int#
stepUtf8# st b =
  case st of
    0# ->
      if isTrue# (b <=# 0x7F#) then 0#
      else if isTrue# (b >=# 0xC2#) && isTrue# (b <=# 0xDF#) then 1#
      else if isTrue# (b ==# 0xE0#) then 4#
      else if isTrue# (b >=# 0xE1#) && isTrue# (b <=# 0xEC#) then 2#
      else if isTrue# (b ==# 0xED#) then 5#
      else if isTrue# (b >=# 0xEE#) && isTrue# (b <=# 0xEF#) then 2#
      else if isTrue# (b ==# 0xF0#) then 6#
      else if isTrue# (b >=# 0xF1#) && isTrue# (b <=# 0xF3#) then 3#
      else if isTrue# (b ==# 0xF4#) then 7#
      else 12#
    1# -> if isTrue# (b >=# 0x80#) && isTrue# (b <=# 0xBF#) then 0# else 12#
    2# -> if isTrue# (b >=# 0x80#) && isTrue# (b <=# 0xBF#) then 1# else 12#
    3# -> if isTrue# (b >=# 0x80#) && isTrue# (b <=# 0xBF#) then 2# else 12#
    4# -> if isTrue# (b >=# 0xA0#) && isTrue# (b <=# 0xBF#) then 1# else 12#
    5# -> if isTrue# (b >=# 0x80#) && isTrue# (b <=# 0x9F#) then 1# else 12#
    6# -> if isTrue# (b >=# 0x90#) && isTrue# (b <=# 0xBF#) then 2# else 12#
    7# -> if isTrue# (b >=# 0x80#) && isTrue# (b <=# 0x8F#) then 2# else 12#
    _  -> 12#

-- | Translate final structural scan carry registers into an optional 'ScanError'.
{-# INLINE finishScanError# #-}
finishScanError# :: Int# -> Word64# -> Word64# -> Int# -> Maybe ScanError
finishScanError# count# prevOutside unescErr utf8St
  | isTrue# (neWord64# (not64# prevOutside) (w64# 0)) = Just UnclosedString
  | isTrue# (neWord64# unescErr (w64# 0))             = Just UnescapedControlChar
  | isTrue# (utf8St /=# 0#)                           = Just InvalidUtf8
  | isTrue# (count# ==# 0#)                           = Just EmptyInput
  | otherwise                                         = Nothing
