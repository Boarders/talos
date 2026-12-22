{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Readable bit-by-bit / byte-by-byte reference oracles for every primitive in
-- "Data.Talos.Internal.Scan.BitLogic", property-tested directly against the
-- branchless bit-parallel implementations.
--
-- Each oracle is intentionally written in the simplest possible style so its
-- correctness can be verified by inspection.
module Test.Oracle.BitLogic
  ( oraclePrefixXor
  , oracleEscapeStep
  , oracleStructuralStep
  , oraclePopCount
  , oracleBitIndexes
  , oracleValidateUtf8Bytes
  , bitLogicOracleTests
  ) where

import Data.Bits (bit, setBit, testBit, (.|.))
import qualified Data.ByteString as BS
import Data.Talos.Internal.Buffer (PaddedBuffer(..), fromByteString)
import Data.Talos.Internal.Scan.BitLogic
  ( escapeStep#
  , fastPopCnt64#
  , prefixXor#
  , structuralStep#
  , validateUtf8Block#
  , w64#
  , writeBitIndexes#
  )
import Data.Word (Word32, Word64, Word8)
import GHC.Exts
  ( Int(..)
  , newByteArray#
  , readWord32Array#
  )
import GHC.IO (IO(..), unsafePerformIO)
import GHC.Word (Word32(..), Word64(..))
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

--------------------------------------------------------------------------------
-- Readable reference oracles
--------------------------------------------------------------------------------

-- | Readable cumulative prefix XOR over a 64-bit word.
-- Bit @i@ of the result is the XOR of bits @0 .. i@ of @w@.
oraclePrefixXor :: Word64 -> Word64
oraclePrefixXor w = go 0 False 0
  where
    go !i !acc !out
      | i >= 64   = out
      | otherwise =
          let acc' = acc /= testBit w i
              out' = if acc' then setBit out i else out
          in go (i + 1) acc' out'

-- | Readable left-to-right backslash escape scanner for one 64-byte block.
--
-- Given a bitmask of backslash positions and whether byte 0 is already escaped
-- by an unescaped backslash at byte 63 of the previous block, returns
-- @(escapedMask, nextBlockByte0IsEscaped)@.
--
-- A byte at position @i@ is escaped iff the immediately preceding byte was an
-- /unescaped/ backslash.
oracleEscapeStep :: Word64 -> Bool -> (Word64, Bool)
oracleEscapeStep bsMask prevIsEscaped = go 0 prevIsEscaped 0
  where
    go !i !isEsc !out
      | i >= 64   = (out, isEsc)
      | otherwise =
          let out'         = if isEsc then setBit out i else out
              isBackslash  = testBit bsMask i
              -- An unescaped backslash escapes the next byte; an escaped
              -- backslash does NOT escape the next byte.
              nextIsEsc    = isBackslash && not isEsc
          in go (i + 1) nextIsEsc out'

-- | Readable per-bit structural scanner step for one 64-byte block.
--
-- Inputs are the five character-class bitmasks for bytes @0..63@ together with
-- the carried-over state from the previous block:
--
-- * @prevIsEscaped@: byte 0 is escaped by a trailing backslash in the prior block
-- * @prevOutside@: we start this block outside a JSON string
-- * @prevScalarEnd@: the previous byte ended a token (operator, whitespace, quote, or BOF)
-- * @prevUnescErr@: an unescaped control character inside a string was already seen
--
-- Returns @(structurals, nextIsEscaped, nextOutside, nextScalarEnd, nextUnescErr)@.
oracleStructuralStep
  :: Word64 -- ^ backslash mask
  -> Word64 -- ^ raw quote mask
  -> Word64 -- ^ operator mask (@, : [ ] { }@)
  -> Word64 -- ^ whitespace mask (@' ' '\\t' '\\n' '\\r'@)
  -> Word64 -- ^ control-char mask (@<= 0x1F@)
  -> Bool   -- ^ prevIsEscaped
  -> Bool   -- ^ prevOutside
  -> Bool   -- ^ prevScalarEnd
  -> Bool   -- ^ prevUnescErr
  -> (Word64, Bool, Bool, Bool, Bool)
oracleStructuralStep bsMask qtRaw opMask wsMask ctrlMask esc0 out0 end0 err0 =
  go 0 esc0 out0 end0 err0 0
  where
    go !i !isEsc !outside !prevEnd !hadErr !structOut
      | i >= 64   = (structOut, isEsc, outside, prevEnd, hadErr)
      | otherwise =
          let isBs    = testBit bsMask i
              isQt    = testBit qtRaw i && not isEsc
              isOp    = testBit opMask i
              isWs    = testBit wsMask i
              isCtrl  = testBit ctrlMask i

              -- Opening quote transitions outside -> inside; closing quote transitions inside -> outside.
              -- At the quote byte itself:
              --   * opening quote: outside = True, outside' = False -> quote IS a structural token
              --   * closing quote: outside = False, outside' = True -> quote is NOT a structural token
              outside'      = outside /= isQt
              notStringTail = outside' /= isQt -- True outside strings and on opening quotes
              hadErr'       = hadErr || (isCtrl && not outside')

              -- A byte is a potential structural token if it is an operator, OR a non-whitespace
              -- byte immediately following an operator/whitespace/quote (start of a scalar or quote).
              potentialStruct = isOp || (prevEnd && not isWs)
              isStructural    = potentialStruct && notStringTail

              structOut' = if isStructural then setBit structOut i else structOut
              nextEsc    = isBs && not isEsc
              nextEnd    = isOp || isWs || isQt
          in go (i + 1) nextEsc outside' nextEnd hadErr' structOut'

-- | Readable population count: count how many of bits @0..63@ are set.
oraclePopCount :: Word64 -> Int
oraclePopCount w = length [i | i <- [0 .. 63], testBit w i]

-- | Readable bit-to-index extraction: ascending list of @base + i@ for every set bit @i@.
oracleBitIndexes :: Word32 -> Word64 -> [Word32]
oracleBitIndexes base w = [base + fromIntegral i | i <- [0 .. 63], testBit w i]

-- | Readable RFC 3629 UTF-8 validator over a list of bytes (direct from RFC 3629 Section 4).
--
-- Valid byte sequences:
--
-- * 1 byte:  @00..7F@
-- * 2 bytes: @C2..DF@, @80..BF@
-- * 3 bytes: @E0@, @A0..BF@, @80..BF@
-- * 3 bytes: @E1..EC@, @80..BF@, @80..BF@
-- * 3 bytes: @ED@, @80..9F@, @80..BF@ (rejects UTF-16 surrogates U+D800..U+DFFF)
-- * 3 bytes: @EE..EF@, @80..BF@, @80..BF@
-- * 4 bytes: @F0@, @90..BF@, @80..BF@, @80..BF@
-- * 4 bytes: @F1..F3@, @80..BF@, @80..BF@, @80..BF@
-- * 4 bytes: @F4@, @80..8F@, @80..BF@, @80..BF@ (rejects > U+10FFFF)
oracleValidateUtf8Bytes :: [Word8] -> Bool
oracleValidateUtf8Bytes = go
  where
    isCont b = b >= 0x80 && b <= 0xBF

    go [] = True
    go (b0 : rest)
      | b0 <= 0x7F = go rest
      | b0 >= 0xC2 && b0 <= 0xDF =
          case rest of
            (b1 : r) | isCont b1 -> go r
            _                    -> False
      | b0 == 0xE0 =
          case rest of
            (b1 : b2 : r) | b1 >= 0xA0 && b1 <= 0xBF && isCont b2 -> go r
            _                                                     -> False
      | (b0 >= 0xE1 && b0 <= 0xEC) || (b0 >= 0xEE && b0 <= 0xEF) =
          case rest of
            (b1 : b2 : r) | isCont b1 && isCont b2 -> go r
            _                                      -> False
      | b0 == 0xED =
          case rest of
            (b1 : b2 : r) | b1 >= 0x80 && b1 <= 0x9F && isCont b2 -> go r
            _                                                     -> False
      | b0 == 0xF0 =
          case rest of
            (b1 : b2 : b3 : r) | b1 >= 0x90 && b1 <= 0xBF && isCont b2 && isCont b3 -> go r
            _                                                                       -> False
      | b0 >= 0xF1 && b0 <= 0xF3 =
          case rest of
            (b1 : b2 : b3 : r) | isCont b1 && isCont b2 && isCont b3 -> go r
            _                                                        -> False
      | b0 == 0xF4 =
          case rest of
            (b1 : b2 : b3 : r) | b1 >= 0x80 && b1 <= 0x8F && isCont b2 && isCont b3 -> go r
            _                                                                       -> False
      | otherwise = False

--------------------------------------------------------------------------------
-- Thin wrappers around the fast unboxed BitLogic primops
--------------------------------------------------------------------------------

runPrefixXor :: Word64 -> Word64
runPrefixXor w = W64# (prefixXor# (w64# w))

runEscapeStep :: Word64 -> Bool -> (Word64, Bool)
runEscapeStep bs prevEsc =
  let !prevW = if prevEsc then 1 else 0
      !(# esc#, next# #) = escapeStep# (w64# bs) (w64# prevW)
  in (W64# esc#, W64# next# /= 0)

runStructuralStep
  :: Word64 -> Word64 -> Word64 -> Word64 -> Word64
  -> Bool -> Bool -> Bool -> Bool
  -> (Word64, Bool, Bool, Bool, Bool)
runStructuralStep bs qt op ws ctrl prevEsc prevOut prevEnd prevErr =
  let !escW = if prevEsc then 1 else 0
      !outW = if prevOut then 0xFFFFFFFFFFFFFFFF else 0
      !endW = if prevEnd then 1 else 0
      !errW = if prevErr then 1 else 0
      !(# st#, esc'#, out'#, end'#, err'# #) =
        structuralStep# (w64# bs) (w64# qt) (w64# op) (w64# ws) (w64# ctrl)
                        (w64# escW) (w64# outW) (w64# endW) (w64# errW)
  in ( W64# st#
     , W64# esc'# /= 0
     , W64# out'# == 0xFFFFFFFFFFFFFFFF
     , W64# end'# /= 0
     , W64# err'# /= 0
     )

runPopCount :: Word64 -> Int
runPopCount w = I# (fastPopCnt64# (w64# w))

runWriteBitIndexesIO :: Word32 -> Word64 -> IO [Word32]
runWriteBitIndexesIO (W32# base#) w = IO $ \s0 ->
  case newByteArray# 512# s0 of
    (# s1, mba #) ->
      case writeBitIndexes# mba 0# base# (w64# w) s1 of
        (# s2, cnt# #) ->
          let readLoop i s
                | i < I# cnt# =
                    let !(I# i#) = i
                    in case readWord32Array# mba i# s of
                         (# s', v# #) ->
                           case readLoop (i + 1) s' of
                             (# s'', rest #) -> (# s'', W32# v# : rest #)
                | otherwise = (# s, [] #)
          in readLoop 0 s2

runValidateUtf8Blocks :: BS.ByteString -> Bool
runValidateUtf8Blocks bs =
  let !(PaddedBuffer ba _ padded) = fromByteString bs
      go off st
        | off >= padded = st == 0
        | otherwise =
            let !(I# off#) = off
                !(I# st#)  = st
                !st'#      = validateUtf8Block# ba off# st#
            in go (off + 64) (I# st'#)
  in go 0 0

--------------------------------------------------------------------------------
-- Targeted bitmask generators
--------------------------------------------------------------------------------

-- | Bitmasks biased toward edge cases (0, all-1s, single bits, dense runs,
-- alternating patterns, boundary bits 0 and 63) alongside uniform Word64s.
genInterestingMask :: Gen Word64
genInterestingMask = Gen.frequency
  [ (35, Gen.word64 Range.constantBounded)
  , (15, Gen.element
      [ 0
      , 0xFFFFFFFFFFFFFFFF
      , 1
      , bit 63
      , 1 .|. bit 63
      , 0x5555555555555555
      , 0xAAAAAAAAAAAAAAAA
      , 0x00000000FFFFFFFF
      , 0xFFFFFFFF00000000
      , 0x7FFFFFFFFFFFFFFF
      , 0xFFFFFFFFFFFFFFFE
      ])
  , (25, do
      -- Random contiguous run of 1-bits placed anywhere in 0..63
      start <- Gen.int (Range.linear 0 63)
      len   <- Gen.int (Range.linear 1 (64 - start))
      pure (foldl setBit 0 [start .. start + len - 1]))
  , (25, do
      -- Sparse mask with 1..6 bits set (exercises writeBitIndexes# <=4 and >4 paths)
      k    <- Gen.int (Range.linear 1 6)
      idxs <- Gen.list (Range.singleton k) (Gen.int (Range.linear 0 63))
      pure (foldl setBit 0 idxs))
  ]

-- | Generate mutually disjoint character-class bitmasks for a 64-byte block
-- (a real byte can only belong to at most one of backslash, quote, operator,
-- whitespace, or control — matching the invariant of 'structuralStep#').
genDisjointClassMasks :: Gen (Word64, Word64, Word64, Word64, Word64)
genDisjointClassMasks = do
  -- 0 = plain, 1 = backslash, 2 = quote, 3 = operator, 4 = whitespace, 5 = control
  classes <- Gen.list (Range.singleton 64) $ Gen.frequency
    [ (30, pure (0 :: Int))
    , (18, pure 1) -- dense backslashes
    , (18, pure 2) -- dense quotes
    , (14, pure 3) -- operators
    , (12, pure 4) -- whitespace
    , (8,  pure 5) -- control chars
    ]
  let mkMask target =
        foldl (\acc (i, c) -> if c == target then setBit acc i else acc)
              0
              (zip [0 :: Int ..] classes)
  pure (mkMask 1, mkMask 2, mkMask 3, mkMask 4, mkMask 5)

--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

prop_prefixXor_oracle :: Property
prop_prefixXor_oracle = withTests 500 $ property $ do
  w <- forAll genInterestingMask
  runPrefixXor w === oraclePrefixXor w

prop_escapeStep_oracle :: Property
prop_escapeStep_oracle = withTests 500 $ property $ do
  bs      <- forAll genInterestingMask
  prevEsc <- forAll Gen.bool
  runEscapeStep bs prevEsc === oracleEscapeStep bs prevEsc

-- | Chain escapeStep# across 1..8 consecutive 64-byte blocks and compare every
-- block's output mask and carry bit against the readable oracle.
prop_escapeStep_multiblock_oracle :: Property
prop_escapeStep_multiblock_oracle = withTests 300 $ property $ do
  blocks <- forAll (Gen.list (Range.linear 1 8) genInterestingMask)
  let stepFast (acc, prev) bs =
        let (esc, next) = runEscapeStep bs prev
        in (acc ++ [esc], next)
      stepRef (acc, prev) bs =
        let (esc, next) = oracleEscapeStep bs prev
        in (acc ++ [esc], next)
  foldl stepFast ([], False) blocks === foldl stepRef ([], False) blocks

prop_structuralStep_oracle :: Property
prop_structuralStep_oracle = withTests 500 $ property $ do
  (bs, qt, op, ws, ctrl) <- forAll genDisjointClassMasks
  prevEsc <- forAll Gen.bool
  prevOut <- forAll Gen.bool
  prevEnd <- forAll Gen.bool
  prevErr <- forAll Gen.bool
  runStructuralStep bs qt op ws ctrl prevEsc prevOut prevEnd prevErr
    === oracleStructuralStep bs qt op ws ctrl prevEsc prevOut prevEnd prevErr

prop_fastPopCnt64_oracle :: Property
prop_fastPopCnt64_oracle = withTests 500 $ property $ do
  w <- forAll genInterestingMask
  runPopCount w === oraclePopCount w

prop_writeBitIndexes_oracle :: Property
prop_writeBitIndexes_oracle = withTests 500 $ property $ do
  w    <- forAll genInterestingMask
  base <- forAll (Gen.word32 (Range.linear 0 1000000))
  let actual = unsafePerformIO (runWriteBitIndexesIO base w)
  actual === oracleBitIndexes base w

prop_validateUtf8Block_oracle :: Property
prop_validateUtf8Block_oracle = withTests 500 $ property $ do
  bytes <- forAll $ Gen.frequency
    [ (40, Gen.bytes (Range.linear 0 200))
    , (60, do
        -- Mix valid multi-byte codepoints with boundary/malformed bytes
        chunks <- Gen.list (Range.linear 1 40) $ Gen.frequency
          [ (35, BS.singleton <$> Gen.word8 (Range.linear 0x20 0x7E))
          , (15, BS.pack <$> sequence [Gen.word8 (Range.linear 0xC2 0xDF), Gen.word8 (Range.linear 0x80 0xBF)])
          , (15, Gen.element
              [ BS.pack [0xE0, 0xA0, 0x80]
              , BS.pack [0xED, 0x9F, 0xBF]
              , BS.pack [0xEE, 0x80, 0x80]
              , BS.pack [0xF0, 0x90, 0x80, 0x80]
              , BS.pack [0xF4, 0x8F, 0xBF, 0xBF]
              ])
          , (35, Gen.element
              [ BS.pack [0x80]
              , BS.pack [0xC0, 0xAF]
              , BS.pack [0xC1, 0xBF]
              , BS.pack [0xE0, 0x9F, 0xBF]
              , BS.pack [0xED, 0xA0, 0x80]
              , BS.pack [0xED, 0xBF, 0xBF]
              , BS.pack [0xF0, 0x8F, 0xBF, 0xBF]
              , BS.pack [0xF4, 0x90, 0x80, 0x80]
              , BS.pack [0xF5, 0x80, 0x80, 0x80]
              , BS.pack [0xFF]
              , BS.pack [0xE2, 0x82]
              , BS.pack [0xF0, 0x9F, 0x98]
              ])
          ]
        pure (BS.concat chunks))
    ]
  runValidateUtf8Blocks bytes === oracleValidateUtf8Bytes (BS.unpack bytes)

bitLogicOracleTests :: TestTree
bitLogicOracleTests = testGroup "BitLogic (fast bit-parallel vs readable bit-by-bit)"
  [ testProperty "prefixXor# vs bit-by-bit oracle"             prop_prefixXor_oracle
  , testProperty "escapeStep# vs left-to-right oracle"         prop_escapeStep_oracle
  , testProperty "escapeStep# multi-block carry vs oracle"     prop_escapeStep_multiblock_oracle
  , testProperty "structuralStep# vs per-bit state machine"    prop_structuralStep_oracle
  , testProperty "fastPopCnt64# vs bit-counting oracle"        prop_fastPopCnt64_oracle
  , testProperty "writeBitIndexes# vs ascending set-bit list"  prop_writeBitIndexes_oracle
  , testProperty "writeBitIndexes# sparse (<4) & dense counts" prop_writeBitIndexes_sparse_counts
  , testProperty "validateUtf8Block# vs RFC 3629 byte oracle"  prop_validateUtf8Block_oracle
  ]

-- | Explicitly stress 0, 1, 2, 3, 4, 5, 63, and 64 set bits (targeting the
-- unrolled 4-at-a-time vs <4 tail boundary where ctz(0)/shift-by-64 UB lived).
prop_writeBitIndexes_sparse_counts :: Property
prop_writeBitIndexes_sparse_counts = withTests 400 $ property $ do
  k    <- forAll (Gen.element [0, 1, 2, 3, 4, 5, 6, 7, 8, 63, 64])
  idxs <- forAll (Gen.list (Range.singleton k) (Gen.int (Range.linear 0 63)))
  let w = if k == 64 then 0xFFFFFFFFFFFFFFFF else foldl setBit 0 idxs
  base <- forAll (Gen.word32 (Range.linear 0 1000000))
  unsafePerformIO (runWriteBitIndexesIO base w) === oracleBitIndexes base w
