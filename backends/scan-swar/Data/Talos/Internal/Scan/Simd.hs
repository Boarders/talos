{-# LANGUAGE MagicHash #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- SWAR-only structural scan stub selected when Cabal flag @-f-simd@ is passed
-- (useful for GHCi bytecode execution, HLS on GHC 9.x, or SWAR-only testing). Zero CPP.
module Data.Talos.Internal.Scan.Simd
  ( simdAvailable
  , scanSimdInto
  ) where

import Data.Talos.Error (ScanError)
import Data.Talos.Internal.Buffer (PaddedBuffer)
import Data.Talos.Internal.Scan.BitLogic (StructuralIndex)
import Data.Talos.Internal.Scan.Swar (scanSwarInto)
import GHC.Exts (MutableByteArray#, RealWorld)

simdAvailable :: Bool
simdAvailable = False

scanSimdInto
  :: PaddedBuffer
  -> MutableByteArray# RealWorld
  -> IO (Either ScanError StructuralIndex)
scanSimdInto = scanSwarInto
