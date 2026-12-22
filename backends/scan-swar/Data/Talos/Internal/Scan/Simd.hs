{-# LANGUAGE MagicHash #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- SWAR-only structural scan stub selected when Cabal flag @-f-simd@ is passed
-- (useful for GHCi bytecode execution or portable SWAR-only builds). Zero CPP.
module Data.Talos.Internal.Scan.Simd
  ( simdAvailable
  , scanSimdInto
  , scanNdjsonSimdInto
  ) where

import Data.Talos.Error (ScanError)
import Data.Talos.Internal.Buffer (PaddedBuffer)
import Data.Talos.Internal.Scan.BitLogic (StructuralIndex, NdjsonIndex, DocBuf)
import Data.Talos.Internal.Scan.Swar (scanSwarInto, scanNdjsonSwarInto)
import GHC.Exts (MutableByteArray#, RealWorld)

simdAvailable :: Bool
simdAvailable = False

scanSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> IO (Either ScanError StructuralIndex)
scanSimdInto = scanSwarInto

scanNdjsonSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> DocBuf
  -> IO (Either ScanError (NdjsonIndex, DocBuf))
scanNdjsonSimdInto = scanNdjsonSwarInto
