-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Re-exports 'PaddedBuffer' and buffer helpers from "Data.Talos.Simd.Buffer"
-- so @talos@ shares a single aligned buffer type across the Talos family.
module Data.Talos.Internal.Buffer
  ( PaddedBuffer(..)
  , fromByteString
  , bufferToByteString
  , readPaddedFile
  , bufferLength
  ) where

import qualified Data.ByteString as BS
import Data.Talos.Simd.Buffer
  ( PaddedBuffer(..), bufferLength, fromByteString, readPaddedFile, toByteString )

-- | Extract the original unpadded UTF-8 bytes of a 'PaddedBuffer' as a strict
-- 'BS.ByteString' (e.g. for passing to 'Data.Talos.Diagnostic.formatJsonError').
{-# INLINE bufferToByteString #-}
bufferToByteString :: PaddedBuffer -> BS.ByteString
bufferToByteString = toByteString
