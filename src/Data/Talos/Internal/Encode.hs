{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Low-level, zero-FFI, zero-CPP high-throughput JSON byte writers built
-- directly on 'Data.ByteString.Builder.Internal.BufferRange'.
--
-- Delegates the hot UTF-8 chunk scan/copy loop to
-- 'Data.Talos.Internal.Encode.Fast' (128-bit SIMD by default, or 64-bit
-- SWAR under Cabal flag @-f-simd@).
module Data.Talos.Internal.Encode
  ( encodeTextBuilder
  , encodeInt64Builder
  , encodeWord64Builder
  , encodeDoubleBuilder
  , encodeFloatBuilder
  , encodeStaticAddr#
  ) where

import qualified Data.ByteString.Builder as BSB
import Data.ByteString.Builder.Internal
  ( BufferRange(..), BuildStep, builder, bufferFull )
import Data.Int (Int64)
import Data.Talos.Internal.Encode.Fast (encodeTextFast)
import Data.Talos.Internal.Ryu (writeDoubleRyu#)
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.Internal as TI
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr, minusPtr, plusPtr)
import Foreign.Storable (poke)
import GHC.Exts
import GHC.Int (Int64(..))
import GHC.IO (IO(..))
import GHC.Ptr (Ptr(..))
import GHC.Word (Word64(..), Word8(..))

--------------------------------------------------------------------------------
-- Static lookup tables (zero CAF, .rodata Addr# literals)
--------------------------------------------------------------------------------

-- | 200-byte pair table @"000102...99"@ for 2-digits-at-a-time integer formatting.
{-# INLINE digitPairByte# #-}
digitPairByte# :: Int# -> Word8#
digitPairByte# off# =
  indexWord8OffAddr#
    "0001020304050607080910111213141516171819\
    \2021222324252627282930313233343536373839\
    \4041424344454647484950515253545556575859\
    \6061626364656667686970717273747576777879\
    \8081828384858687888990919293949596979899"# off#

-- | Lowercase hexadecimal digits for @\\u00XX@ control-char escapes.
{-# INLINE hexDigitByte# #-}
hexDigitByte# :: Int# -> Word8#
hexDigitByte# off# = indexWord8OffAddr# "0123456789abcdef"# off#

--------------------------------------------------------------------------------
-- Raw byte / Addr# writer
--------------------------------------------------------------------------------

-- | Copy a compile-time static 'Addr#' literal of known length directly into the
-- builder buffer (used for pre-escaped JSON keys and structural literals).
{-# INLINE encodeStaticAddr# #-}
encodeStaticAddr# :: Addr# -> Int# -> BSB.Builder
encodeStaticAddr# src# len# = builder $ \k -> go k
  where
    go :: BuildStep a -> BuildStep a
    go k (BufferRange op@(Ptr op#) ope)
      | ope `minusPtr` op < I# len# =
          pure $ bufferFull (I# len#) op (go k)
      | otherwise = do
          IO $ \s -> (# copyAddrToAddr# src# op# len# s, () #)
          k (BufferRange (op `plusPtr` I# len#) ope)

--------------------------------------------------------------------------------
-- UTF-8 JSON string escaping
--------------------------------------------------------------------------------

-- | Encode a 'T.Text' as a quoted, RFC 8259-escaped JSON string directly into
-- a 'BSB.Builder' buffer.
--
-- Multi-byte UTF-8 bytes are always @>= 0x80@ and pass straight through the
-- fast SIMD/SWAR bulk copy with zero per-byte branching.
{-# INLINE encodeTextBuilder #-}
encodeTextBuilder :: T.Text -> BSB.Builder
encodeTextBuilder (TI.Text (TA.ByteArray ba#) (I# off0#) (I# len#)) =
  builder $ \k -> writeOpenQuote k
  where
    !end# = off0# +# len#

    writeOpenQuote :: BuildStep a -> BuildStep a
    writeOpenQuote k (BufferRange op ope)
      | ope `minusPtr` op < 1 = pure $ bufferFull 1 op (writeOpenQuote k)
      | otherwise = do
          poke op (0x22 :: Word8) -- '"'
          encodeTextFast ba# end# writeEscape (goTail k) off0# (BufferRange (op `plusPtr` 1) ope)

    goTail :: BuildStep a -> Int# -> BuildStep a
    goTail k p (BufferRange op ope)
      | isTrue# (p >=# end#) = writeCloseQuote k (BufferRange op ope)
      | ope `minusPtr` op < 6 = pure $ bufferFull 6 op (goTail k p)
      | otherwise =
          let !b = word2Int# (word8ToWord# (indexWord8Array# ba# p))
          in if isTrue# (b ==# 0x22#) || isTrue# (b ==# 0x5C#) || isTrue# (b <# 0x20#)
               then do
                 op' <- writeEscape op b
                 goTail k (p +# 1#) (BufferRange op' ope)
               else do
                 poke op (fromIntegral (I# b) :: Word8)
                 goTail k (p +# 1#) (BufferRange (op `plusPtr` 1) ope)

    writeCloseQuote :: BuildStep a -> BuildStep a
    writeCloseQuote k (BufferRange op ope)
      | ope `minusPtr` op < 1 = pure $ bufferFull 1 op (writeCloseQuote k)
      | otherwise = do
          poke op (0x22 :: Word8) -- '"'
          k (BufferRange (op `plusPtr` 1) ope)

-- | Emit an RFC 8259 escape sequence for byte @b@ (caller guarantees >= 6 bytes
-- free at @op@).
{-# INLINE writeEscape #-}
writeEscape :: Ptr Word8 -> Int# -> IO (Ptr Word8)
writeEscape op b = case b of
  0x22# -> write2 op 0x5C 0x22 -- \"
  0x5C# -> write2 op 0x5C 0x5C -- \\
  0x0A# -> write2 op 0x5C 0x6E -- \n
  0x0D# -> write2 op 0x5C 0x72 -- \r
  0x09# -> write2 op 0x5C 0x74 -- \t
  0x08# -> write2 op 0x5C 0x62 -- \b
  0x0C# -> write2 op 0x5C 0x66 -- \f
  _     -> do
    poke op                 (0x5C :: Word8) -- \
    poke (op `plusPtr` 1)   (0x75 :: Word8) -- u
    poke (op `plusPtr` 2)   (0x30 :: Word8) -- 0
    poke (op `plusPtr` 3)   (0x30 :: Word8) -- 0
    let !hiNib = b `uncheckedIShiftRL#` 4#
        !loNib = b `andI#` 0x0F#
    poke (op `plusPtr` 4)   (W8# (hexDigitByte# hiNib))
    poke (op `plusPtr` 5)   (W8# (hexDigitByte# loNib))
    pure (op `plusPtr` 6)
  where
    {-# INLINE write2 #-}
    write2 :: Ptr Word8 -> Word8 -> Word8 -> IO (Ptr Word8)
    write2 p c1 c2 = do
      poke p c1
      poke (p `plusPtr` 1) c2
      pure (p `plusPtr` 2)

--------------------------------------------------------------------------------
-- Fast 2-digits-at-a-time Int64 & Word64 decimal formatters
--------------------------------------------------------------------------------

-- | Count decimal digits of a 'Word64' using minimal branches biased toward
-- small integers (< 10^4).
{-# INLINE word64Digits #-}
word64Digits :: Word64 -> Int
word64Digits !w
  | w < 10000 =
      if w < 100
        then if w < 10 then 1 else 2
        else if w < 1000 then 3 else 4
  | w < 100000000 =
      if w < 1000000
        then if w < 100000 then 5 else 6
        else if w < 10000000 then 7 else 8
  | w < 1000000000000 =
      if w < 10000000000
        then if w < 1000000000 then 9 else 10
        else if w < 100000000000 then 11 else 12
  | w < 10000000000000000 =
      if w < 100000000000000
        then if w < 10000000000000 then 13 else 14
        else if w < 1000000000000000 then 15 else 16
  | otherwise =
      if w < 1000000000000000000
        then if w < 100000000000000000 then 17 else 18
        else if w < 10000000000000000000 then 19 else 20

-- | Write @w@ in decimal at @op@ given its exact digit count @len@ (caller
-- guarantees >= @len@ bytes available at @op@).
{-# INLINE writeWord64Digits #-}
writeWord64Digits :: Ptr Word8 -> Int -> Word64 -> IO (Ptr Word8)
writeWord64Digits op !len !w0 = do
  go (op `plusPtr` len) w0
  pure (op `plusPtr` len)
  where
    go !p !w
      | w >= 100 = do
          let !q = w `quot` 100
              !r = fromIntegral (w - q * 100) :: Int
              !(I# off#) = r * 2
              !p2 = p `plusPtr` (-2)
          poke p2                 (W8# (digitPairByte# off#))
          poke (p2 `plusPtr` 1)   (W8# (digitPairByte# (off# +# 1#)))
          go p2 q
      | w >= 10 = do
          let !(I# off#) = fromIntegral w * 2
              !p2 = p `plusPtr` (-2)
          poke p2                 (W8# (digitPairByte# off#))
          poke (p2 `plusPtr` 1)   (W8# (digitPairByte# (off# +# 1#)))
      | otherwise =
          poke (p `plusPtr` (-1)) (fromIntegral (0x30 + w) :: Word8)

-- | Write an unsigned 64-bit integer in decimal at @op@ (caller guarantees
-- >= 20 bytes available). Marked NOINLINE so GHC full-laziness never floats
-- digit-count comparisons as lazy Bool thunks into enclosing Builder closures,
-- while keeping 'encodeWord64Builder'/'encodeInt64Builder' inline for Builder fusion.
{-# NOINLINE writeWord64Auto #-}
writeWord64Auto :: Ptr Word8 -> Word64 -> IO (Ptr Word8)
writeWord64Auto op !w = writeWord64Digits op (word64Digits w) w

-- | Write a signed 64-bit integer in decimal at @op@ (caller guarantees >= 20 bytes).
{-# NOINLINE writeInt64Auto #-}
writeInt64Auto :: Ptr Word8 -> Int64 -> IO (Ptr Word8)
writeInt64Auto op !n
  | n >= 0 =
      let !w = fromIntegral n :: Word64
      in writeWord64Digits op (word64Digits w) w
  | otherwise = do
      poke op (0x2D :: Word8) -- '-'
      let !w = negate (fromIntegral n :: Word64)
      writeWord64Digits (op `plusPtr` 1) (word64Digits w) w

-- | Fast zero-allocation decimal encoder for 'Word64'.
{-# INLINE encodeWord64Builder #-}
encodeWord64Builder :: Word64 -> BSB.Builder
encodeWord64Builder !w = builder $ \k -> go k
  where
    go k (BufferRange op ope)
      | ope `minusPtr` op < 20 = pure $ bufferFull 20 op (go k)
      | otherwise = do
          op' <- writeWord64Auto op w
          k (BufferRange op' ope)

-- | Fast zero-allocation decimal encoder for 'Int64' (including @minBound@).
{-# INLINE encodeInt64Builder #-}
encodeInt64Builder :: Int64 -> BSB.Builder
encodeInt64Builder !n = builder $ \k -> go k
  where
    go k (BufferRange op ope)
      | ope `minusPtr` op < 20 = pure $ bufferFull 20 op (go k)
      | otherwise = do
          op' <- writeInt64Auto op n
          k (BufferRange op' ope)

-- | Branchless, zero-FFI check for IEEE-754 non-finite Double (NaN or +/-Infinity):
-- all 11 exponent bits (0x7FF0000000000000) are set.
{-# INLINE isNonFiniteDouble# #-}
isNonFiniteDouble# :: Double# -> Bool
isNonFiniteDouble# d# =
  let !bits = castDoubleToWord64# d#
      !(W64# expMask#) = 0x7FF0000000000000
  in isTrue# (eqWord64# (and64# bits expMask#) expMask#)

-- | Fast zero-allocation JSON encoder for IEEE-754 'Double' using pure-Haskell
-- Ryu (@d2s@); emits @null@ for @NaN@ / @Infinity@ as JSON has no non-finite numbers.
{-# INLINE encodeDoubleBuilder #-}
encodeDoubleBuilder :: Double -> BSB.Builder
encodeDoubleBuilder (D# d#)
  | isNonFiniteDouble# d# = encodeStaticAddr# "null"# 4#
  | otherwise = builder $ \k -> go k
      where
        go k (BufferRange op@(Ptr op#) ope)
          | ope `minusPtr` op < 28 = pure $ bufferFull 28 op (go k)
          | otherwise = do
              op' <- IO $ \s -> case writeDoubleRyu# op# d# s of
                                  (# s', op'# #) -> (# s', Ptr op'# #)
              k (BufferRange op' ope)

-- | Fast JSON encoder for IEEE-754 'Float' (emits @null@ for @NaN@ / @Infinity@).
{-# INLINE encodeFloatBuilder #-}
encodeFloatBuilder :: Float -> BSB.Builder
encodeFloatBuilder f@(F# f#)
  | isNonFiniteDouble# (float2Double# f#) = encodeStaticAddr# "null"# 4#
  | otherwise                             = BSB.floatDec f
