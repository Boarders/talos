{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Portable 64-bit SWAR (SIMD-Within-A-Register) structural scan backend.
-- Uses only scalar 'Word64#' primops, so it compiles and runs at 1.3-3.3 GB/s
-- on every GHC version (9.6 through 10.0) and every 64-bit little-endian CPU.
module Data.Talos.Internal.Scan.Swar
  ( scanSwarInto
  ) where

import Data.Talos.Error (ScanError)
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Scan.BitLogic
import GHC.Exts
import GHC.IO (IO(..))

-- | Borrow-free SWAR has-zero-byte: bit 7 of byte k is 1 iff byte k == 0.
-- Safe even when adjacent bytes are (0x00, 0x01) (e.g. `"#hashtag"`).
{-# INLINE hasZero8# #-}
hasZero8# :: Word64# -> Word64#
hasZero8# x =
  and64#
    (not64# (or64# (plusWord64# (and64# x (w64# 0x7F7F7F7F7F7F7F7F))
                                (w64# 0x7F7F7F7F7F7F7F7F))
                   x))
    (w64# 0x8080808080808080)

{-# INLINE eqByte8# #-}
eqByte8# :: Word64# -> Word64# -> Word64#
eqByte8# w cSplat = hasZero8# (xor64# w cSplat)

-- | Compress the 8 byte-MSBs of a Word64# into its lowest 8 bits.
-- Verified exact for all 256 masks on little-endian architectures.
{-# INLINE packMSB8# #-}
packMSB8# :: Word64# -> Word64#
packMSB8# m = uncheckedShiftRL64# (timesWord64# m (w64# 0x0002040810204081)) 56#

{-# INLINE classify8# #-}
classify8# :: Word64# -> (# Word64#, Word64#, Word64#, Word64#, Word64# #)
classify8# w =
  let !bs   = eqByte8# w (w64# 0x5C5C5C5C5C5C5C5C) -- '\\'
      !qt   = eqByte8# w (w64# 0x2222222222222222) -- '"'
      !curl = or64# w (w64# 0x2020202020202020)
      !op   = or64#
                (or64# (eqByte8# curl (w64# 0x7B7B7B7B7B7B7B7B))  -- '[' or '{'
                       (eqByte8# curl (w64# 0x7D7D7D7D7D7D7D7D))) -- ']' or '}'
                (or64# (eqByte8# w    (w64# 0x2C2C2C2C2C2C2C2C))  -- ','
                       (eqByte8# w    (w64# 0x3A3A3A3A3A3A3A3A))) -- ':'
      !ws   = or64#
                (or64# (eqByte8# w (w64# 0x2020202020202020))     -- ' '
                       (eqByte8# w (w64# 0x0909090909090909)))    -- '\t'
                (or64# (eqByte8# w (w64# 0x0A0A0A0A0A0A0A0A))     -- '\n'
                       (eqByte8# w (w64# 0x0D0D0D0D0D0D0D0D)))    -- '\r'
      !ctrl = hasZero8# (and64# w (w64# 0xE0E0E0E0E0E0E0E0))       -- <= 0x1F
  in (# bs, qt, op, ws, ctrl #)

{-# INLINE combine8# #-}
combine8#
  :: Word64# -> Word64# -> Word64# -> Word64#
  -> Word64# -> Word64# -> Word64# -> Word64# -> Word64#
combine8# m0 m1 m2 m3 m4 m5 m6 m7 =
  let !b0 = packMSB8# m0
      !b1 = uncheckedShiftL64# (packMSB8# m1) 8#
      !b2 = uncheckedShiftL64# (packMSB8# m2) 16#
      !b3 = uncheckedShiftL64# (packMSB8# m3) 24#
      !b4 = uncheckedShiftL64# (packMSB8# m4) 32#
      !b5 = uncheckedShiftL64# (packMSB8# m5) 40#
      !b6 = uncheckedShiftL64# (packMSB8# m6) 48#
      !b7 = uncheckedShiftL64# (packMSB8# m7) 56#
  in or64# (or64# (or64# b0 b1) (or64# b2 b3))
           (or64# (or64# b4 b5) (or64# b6 b7))

{-# INLINE classify64Swar# #-}
classify64Swar# :: ByteArray# -> Int# -> (# Word64#, Word64#, Word64#, Word64#, Word64#, Word64# #)
classify64Swar# ba wordOff =
  let !w0 = indexWord64Array# ba wordOff
      !w1 = indexWord64Array# ba (wordOff +# 1#)
      !w2 = indexWord64Array# ba (wordOff +# 2#)
      !w3 = indexWord64Array# ba (wordOff +# 3#)
      !w4 = indexWord64Array# ba (wordOff +# 4#)
      !w5 = indexWord64Array# ba (wordOff +# 5#)
      !w6 = indexWord64Array# ba (wordOff +# 6#)
      !w7 = indexWord64Array# ba (wordOff +# 7#)
      !orAll = or64# (or64# (or64# w0 w1) (or64# w2 w3))
                     (or64# (or64# w4 w5) (or64# w6 w7))
      !hiBits = and64# orAll (w64# 0x8080808080808080)
      !(# bs0, qt0, op0, ws0, ct0 #) = classify8# w0
      !(# bs1, qt1, op1, ws1, ct1 #) = classify8# w1
      !(# bs2, qt2, op2, ws2, ct2 #) = classify8# w2
      !(# bs3, qt3, op3, ws3, ct3 #) = classify8# w3
      !(# bs4, qt4, op4, ws4, ct4 #) = classify8# w4
      !(# bs5, qt5, op5, ws5, ct5 #) = classify8# w5
      !(# bs6, qt6, op6, ws6, ct6 #) = classify8# w6
      !(# bs7, qt7, op7, ws7, ct7 #) = classify8# w7
      !bs = combine8# bs0 bs1 bs2 bs3 bs4 bs5 bs6 bs7
      !qt = combine8# qt0 qt1 qt2 qt3 qt4 qt5 qt6 qt7
      !op = combine8# op0 op1 op2 op3 op4 op5 op6 op7
      !ws = combine8# ws0 ws1 ws2 ws3 ws4 ws5 ws6 ws7
      !ct = combine8# ct0 ct1 ct2 ct3 ct4 ct5 ct6 ct7
  in (# bs, qt, op, ws, ct, hiBits #)

-- | Run portable 64-bit SWAR structural scan indexing into a pre-allocated buffer.
scanSwarInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> IO (Either ScanError StructuralIndex)
scanSwarInto (PaddedBuffer ba _ (I# paddedLen#)) dst = IO $ \s0 ->
  -- Initial carry registers across 64-byte blocks:
  --   byteOff       = 0#                  (current byte offset in buffer)
  --   outIdx        = 0#                  (number of structural offsets written so far)
  --   nextIsEsc     = 0                   (1 iff previous block ended with an odd backslash run)
  --   prevOutside   = 0xFFFF..FFFF        (all-1s when currently outside a JSON string; 0 when inside)
  --   prevScalarEnd = 1                   (1 iff previous byte was whitespace/operator/quote, so byte 0 can start a scalar)
  --   unescErr      = 0                   (accumulated bitmask of any unescaped control char inside a string)
  --   utf8St        = Utf8Accept# (0#)    (UTF-8 DFA state: 0 = valid boundary, 1..7 = mid-codepoint, 12 = invalid)
  go 0# 0# (w64# 0) (w64# 0xFFFFFFFFFFFFFFFF) (w64# 1) (w64# 0) Utf8Accept# s0
  where
    go byteOff outIdx nextIsEsc prevOutside prevScalarEnd unescErr utf8St s
      | isTrue# (byteOff >=# paddedLen#) =
          case finishScanError# outIdx prevOutside unescErr utf8St of
            Just err -> (# s, Left err #)
            Nothing  ->
              case unsafeFreezeByteArray# dst s of
                (# s', frozen #) -> (# s', Right (StructuralIndex frozen (I# outIdx)) #)
      | otherwise =
          let !wordOff = uncheckedIShiftRL# byteOff 3#
              !(# bsMask, qtRaw, opMask, wsMask, ctrlMask, hiBits #) = classify64Swar# ba wordOff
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
