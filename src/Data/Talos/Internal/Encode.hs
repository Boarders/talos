{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Low-level JSON byte writers built on "Data.Talos.Simd.Number.Decimal" and
-- 'Data.Talos.Internal.Encode.Fast'.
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
import Data.Talos.Internal.Encode.Fast (encodeTextFast)
import Data.Talos.Simd.Number.Decimal
  ( encodeDoubleBuilderWith, encodeFloatBuilderWith, encodeInt64Builder
  , encodeStaticAddr#, encodeWord64Builder, hexDigitByte#
  )
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.Internal as TI
import Data.Word (Word8)
import Foreign.Ptr (Ptr, minusPtr, plusPtr)
import Foreign.Storable (poke)
import GHC.Exts
import GHC.Word (Word8(..))

-- | RFC 8259 'Double' builder: uses pure-Haskell Ryu (@d2s@) for finite values
-- and emits @null@ for @NaN@ / @+/-Infinity@.
{-# INLINE encodeDoubleBuilder #-}
encodeDoubleBuilder :: Double -> BSB.Builder
encodeDoubleBuilder = encodeDoubleBuilderWith nullB nullB nullB
  where
    !nullB = encodeStaticAddr# "null"# 4#

-- | RFC 8259 'Float' builder: emits @null@ for @NaN@ / @+/-Infinity@.
{-# INLINE encodeFloatBuilder #-}
encodeFloatBuilder :: Float -> BSB.Builder
encodeFloatBuilder = encodeFloatBuilderWith nullB nullB nullB
  where
    !nullB = encodeStaticAddr# "null"# 4#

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
