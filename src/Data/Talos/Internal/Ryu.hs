{-# LANGUAGE MagicHash #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Re-exports pure-Haskell Ryu (@d2s@) IEEE-754 'Double' formatting from
-- "Data.Talos.Simd.Number.Ryu".
module Data.Talos.Internal.Ryu
  ( writeDoubleRyu
  , writeDoubleRyu#
  , formatDoubleRyu
  ) where

import Data.Talos.Simd.Number.Ryu (formatDoubleRyu, writeDoubleRyu, writeDoubleRyu#)
