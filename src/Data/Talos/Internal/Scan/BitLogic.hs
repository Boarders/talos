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
