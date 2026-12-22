{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- JSON-specific bit-parallel structural scan state machine built on top of
-- "Data.Talos.Simd.BitLogic" and "Data.Talos.Simd.Utf8".
module Data.Talos.Internal.Scan.BitLogic
  ( StructuralIndex(..)
  , NdjsonIndex(..)
  , DocBuf(..)
  , growDocBuf#
  , w64#
  , prefixXor#
  , escapeStep#
  , structuralStep#
  , recordNdjsonStarts#
  , fastPopCnt64#
  , writeBitIndexes#
  , pattern Utf8Accept#
  , pattern Utf8Reject#
  , validateUtf8Block#
  , finishScanError#
  ) where

import Control.DeepSeq (NFData(..))
import Data.Talos.Error (ScanError(..))
import Data.Talos.Simd.BitLogic
  ( escapeStep#, fastPopCnt64#, prefixXor#, w64#, writeBitIndexes# )
import Data.Talos.Simd.Utf8
  ( pattern Utf8Accept#, pattern Utf8Reject#, validateUtf8Block64# )
import GHC.Exts

-- | Immutable structural scan output: a flat array of 'Data.Word.Word32' byte
-- offsets locating every structural character and scalar start outside strings.
data StructuralIndex = StructuralIndex
  { siOffsets :: !ByteArray#
  , siCount   :: !Int
  }

instance NFData StructuralIndex where
  rnf !_ = ()

-- | Immutable Stage-1 NDJSON structural scan output: combines the standard
-- 'StructuralIndex' with a pre-computed array of per-line document start token
-- indices recorded directly during Stage 1.
--
-- @niDocStarts@ stores @niDocCount + 1@ 'Data.Word.Word32' token indices into
-- @siOffsets niStructural@ with a trailing sentinel @niDocStarts[niDocCount] == siCount@,
-- so document @k@ owns the exact half-open token slice
-- @[niDocStarts[k], niDocStarts[k + 1])@.
data NdjsonIndex = NdjsonIndex
  { niStructural :: !StructuralIndex
  , niDocStarts  :: !ByteArray#
  , niDocCount   :: !Int
  }

instance NFData NdjsonIndex where
  rnf !_ = ()

-- | Mutable doc-start buffer paired with its capacity in 'Data.Word.Word32'
-- elements (internal helper returned by NDJSON scanners so 'NdjsonWorkspace'
-- can retain any buffer grown on dense tiny-line inputs).
data DocBuf = DocBuf !Int !(MutableByteArray# RealWorld)

-- | Cold-path growth helper for @docStarts@ when a chunk contains denser lines
-- than the initial @padded / 16 + 64@ estimate (average line length < 16 bytes).
{-# NOINLINE growDocBuf# #-}
growDocBuf#
  :: MutableByteArray# RealWorld
  -> Int#
  -> Int#
  -> State# RealWorld
  -> (# State# RealWorld, MutableByteArray# RealWorld, Int# #)
growDocBuf# oldBuf oldCap docIdx s0 =
  let !newCap   = oldCap *# 2#
      !newBytes = newCap *# 4#
      !cpyBytes = docIdx *# 4#
  in case newByteArray# newBytes s0 of
       (# s1, newBuf #) ->
         let !s2 = copyMutableByteArray# oldBuf 0# newBuf 0# cpyBytes s1
         in (# s2, newBuf, newCap #)

-- | Record NDJSON per-line document start token indices for a 64-byte block
-- directly from the block's @structurals@ and @0x0A@ (@nlMask@) bitmasks.
--
-- Fast path (mid-document, no newline in the 64-byte block): 2 comparisons,
-- zero writes. Returns @(# s', docIdx', waiting' #)@.
{-# INLINE recordNdjsonStarts# #-}
recordNdjsonStarts#
  :: MutableByteArray# RealWorld
  -> Int#
  -> Int#
  -> Word64#
  -> Word64#
  -> Int#
  -> State# RealWorld
  -> (# State# RealWorld, Int#, Int# #)
recordNdjsonStarts# docDst docIdx outIdx structurals nlMask waiting s0
  | isTrue# (waiting ==# 0#) && isTrue# (eqWord64# nlMask (w64# 0)) =
      (# s0, docIdx, 0# #)
  | isTrue# (waiting /=# 0#) && isTrue# (eqWord64# nlMask (w64# 0)) =
      case neWord64# structurals (w64# 0) of
        1# ->
          let !s1 = writeWord32Array# docDst docIdx (wordToWord32# (int2Word# outIdx)) s0
          in (# s1, docIdx +# 1#, 0# #)
        _  -> (# s0, docIdx, 1# #)
  | otherwise = go structurals nlMask outIdx docIdx waiting s0
  where
    go remS remNl tokCur dIdx w s
      | isTrue# (w /=# 0#) =
          case eqWord64# remS (w64# 0) of
            1# -> (# s, dIdx, 1# #)
            _  ->
              let !s1     = writeWord32Array# docDst dIdx (wordToWord32# (int2Word# tokCur)) s
                  !sBit   = and64# remS (subWord64# (w64# 0) remS)
                  !afterS = not64# (or64# sBit (subWord64# sBit (w64# 1)))
                  !remNl' = and64# remNl afterS
              in case eqWord64# remNl' (w64# 0) of
                   1# -> (# s1, dIdx +# 1#, 0# #)
                   _  -> go remS remNl' tokCur (dIdx +# 1#) 0# s1
      | otherwise =
          case eqWord64# remNl (w64# 0) of
            1# -> (# s, dIdx, 0# #)
            _  ->
              let !nBit    = and64# remNl (subWord64# (w64# 0) remNl)
                  !beforeN = subWord64# nBit (w64# 1)
                  !afterN  = not64# (or64# nBit beforeN)
                  !skipped = fastPopCnt64# (and64# remS beforeN)
              in go (and64# remS afterN) (and64# remNl afterN) (tokCur +# skipped) dIdx 1# s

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

-- | Fixed 64-byte RFC 3629 UTF-8 block validation delegating to
-- 'Data.Talos.Simd.Utf8.validateUtf8Block64#'.
{-# INLINE validateUtf8Block# #-}
validateUtf8Block# :: ByteArray# -> Int# -> Int# -> Int#
validateUtf8Block# = validateUtf8Block64#

-- | Translate final structural scan carry registers into an optional 'ScanError'.
{-# INLINE finishScanError# #-}
finishScanError# :: Int# -> Word64# -> Word64# -> Int# -> Maybe ScanError
finishScanError# count# prevOutside unescErr utf8St
  | isTrue# (neWord64# (not64# prevOutside) (w64# 0)) = Just UnclosedString
  | isTrue# (neWord64# unescErr (w64# 0))             = Just UnescapedControlChar
  | isTrue# (utf8St /=# 0#)                           = Just InvalidUtf8
  | isTrue# (count# ==# 0#)                           = Just EmptyInput
  | otherwise                                         = Nothing
