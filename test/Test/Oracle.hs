-- | Readable, intentionally straightforward reference oracles for Talos's
-- low-level SIMD, SWAR, bit-parallel, string, and encoding hot paths,
-- property-tested directly against the fast implementations.
module Test.Oracle
  ( oracleTests
  ) where

import Test.Oracle.BitLogic (bitLogicOracleTests)
import Test.Oracle.Encode (encodeOracleTests)
import Test.Oracle.Number (numberOracleTests)
import Test.Oracle.Scan (scanOraclePropertyTests)
import Test.Oracle.String (stringOracleTests)
import Test.Tasty (TestTree, testGroup)

oracleTests :: TestTree
oracleTests = testGroup "Low-Level Readable Oracles (SIMD / SWAR / Bit-Parallel)"
  [ bitLogicOracleTests
  , scanOraclePropertyTests
  , encodeOracleTests
  , stringOracleTests
  , numberOracleTests
  ]
