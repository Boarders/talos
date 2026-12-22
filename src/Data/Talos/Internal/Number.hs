{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Fast, zero-allocation RFC 8259 number parsers for 'Int64' and 'Double'.
--
-- Relies on the 'PaddedBuffer' invariant: every valid JSON buffer ends with
-- space padding (0x20), so scanning until a JSON delimiter is always in-bounds.
module Data.Talos.Internal.Number
  ( isJsonDelimiter#
  , parseInt64At#
  , parseWord64At#
  , parseIntegerAt#
  , parseDoubleAt#
  , parseFloatAt#
  , parseScientificAt#
  ) where

import Data.Int (Int64)
import Data.Talos.Error (JsonError(..))
import Data.Talos.Simd.Number.EiselLemire (computeDoubleEL#)
import qualified Data.Scientific as Sci
import Data.Word (Word64)
import GHC.Exts
import GHC.Int (Int64(..))
import GHC.Word (Word64(..))
import Text.Read (readMaybe)

-- | True if @b@ is a legal JSON structural delimiter or whitespace character
-- that may immediately follow a number or literal token.
{-# INLINE isJsonDelimiter# #-}
isJsonDelimiter# :: Int# -> Bool
isJsonDelimiter# b =
  isTrue# (b ==# 0x20#) || isTrue# (b ==# 0x2C#) || isTrue# (b ==# 0x5D#) ||
  isTrue# (b ==# 0x7D#) || isTrue# (b ==# 0x0A#) || isTrue# (b ==# 0x0D#) ||
  isTrue# (b ==# 0x09#) || isTrue# (b ==# 0x3A#)

-- | Parse an RFC 8259 signed 64-bit integer starting at byte offset @off@.
-- Rejects leading zeros (e.g. @01@), trailing non-delimiter bytes (e.g. @1.5@ or @1abc@),
-- and overflow outside @[-2^63, 2^63 - 1]@.
{-# INLINE parseInt64At# #-}
parseInt64At# :: ByteArray# -> Int# -> (# JsonError | Int64# #)
parseInt64At# bs off =
  let !b0 = word2Int# (word8ToWord# (indexWord8Array# bs off))
      !(# neg, p0 #) =
        if isTrue# (b0 ==# 0x2D#) then (# 1#, off +# 1# #) else (# 0#, off #)
      !c0 = word2Int# (word8ToWord# (indexWord8Array# bs p0))
      !d0 = c0 -# 0x30#
  in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
       then (# InvalidNumber (I# off) | #)
       else if isTrue# (d0 ==# 0#)
         then
           let !nextB = word2Int# (word8ToWord# (indexWord8Array# bs (p0 +# 1#)))
           in if isJsonDelimiter# nextB
                then (# | intToInt64# 0# #)
                else (# InvalidNumber (I# off) | #)
         else go (p0 +# 1#) (fromIntegral (I# d0) :: Word64) 1# neg
  where
    -- Max unsigned magnitude: 9223372036854775807 (pos) or 9223372036854775808 (neg).
    go p !acc !nDigits neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (nDigits >=# 19#)
               then (# InvalidNumber (I# off) | #)
               else
                 let !acc' = acc * 10 + fromIntegral (I# d)
                 in if isTrue# (nDigits ==# 18#) && acc > 922337203685477580
                      then (# InvalidNumber (I# off) | #)
                      else go (p +# 1#) acc' (nDigits +# 1#) neg
           else if not (isJsonDelimiter# b)
             then (# InvalidNumber (I# off) | #)
             else
               if isTrue# (neg /=# 0#)
                 then if acc <= 9223372036854775808
                        then let !(I64# r#) = negate (fromIntegral acc) in (# | r# #)
                        else (# InvalidNumber (I# off) | #)
                 else if acc <= 9223372036854775807
                        then let !(I64# r#) = fromIntegral acc in (# | r# #)
                        else (# InvalidNumber (I# off) | #)

-- | Exact powers of 10 representable with 0 ULP error in IEEE-754 binary64 (10^0 .. 10^22).
{-# INLINE pow10Exact #-}
pow10Exact :: Int# -> Double#
pow10Exact k = case k of
  0#  -> 1.0##
  1#  -> 1e1##
  2#  -> 1e2##
  3#  -> 1e3##
  4#  -> 1e4##
  5#  -> 1e5##
  6#  -> 1e6##
  7#  -> 1e7##
  8#  -> 1e8##
  9#  -> 1e9##
  10# -> 1e10##
  11# -> 1e11##
  12# -> 1e12##
  13# -> 1e13##
  14# -> 1e14##
  15# -> 1e15##
  16# -> 1e16##
  17# -> 1e17##
  18# -> 1e18##
  19# -> 1e19##
  20# -> 1e20##
  21# -> 1e21##
  _   -> 1e22##

-- | Fast, exact RFC 8259 IEEE-754 'Double' parser.
--
-- Uses Clinger's exact fast path (1 IEEE-754 mul/div) for @<= 15@ digits and
-- @-22 <= exp10 <= 22@, then Eisel-Lemire ('computeDoubleEL#') for up to 19
-- significant digits across @[-342, +308]@, falling back to exact decimal
-- parsing only for @> 19@ significant digits.
{-# INLINE parseDoubleAt# #-}
parseDoubleAt# :: ByteArray# -> Int# -> (# JsonError | Double# #)
parseDoubleAt# bs off =
  let !b0 = word2Int# (word8ToWord# (indexWord8Array# bs off))
      !(# neg, p0 #) =
        if isTrue# (b0 ==# 0x2D#) then (# 1#, off +# 1# #) else (# 0#, off #)
      !c0 = word2Int# (word8ToWord# (indexWord8Array# bs p0))
      !d0 = c0 -# 0x30#
  in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
       then (# InvalidNumber (I# off) | #)
       else if isTrue# (d0 ==# 0#)
         then
           let !p1 = p0 +# 1#
               !b1 = word2Int# (word8ToWord# (indexWord8Array# bs p1))
           in if isTrue# (b1 >=# 0x30#) && isTrue# (b1 <=# 0x39#)
                then (# InvalidNumber (I# off) | #) -- leading zero forbidden by RFC 8259
                else parseFracExp p1 (wordToWord64# 0##) 0# neg
         else parseIntLoop (p0 +# 1#) (wordToWord64# (int2Word# d0)) 1# neg
  where
    -- Scan integer digits, tracking mantissa (up to 19 digits in Word64#) and total sig digits.
    parseIntLoop p mant nSig neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (nSig <# 19#)
               then
                 let !mant' = plusWord64# (timesWord64# mant (wordToWord64# 10##))
                                          (wordToWord64# (int2Word# d))
                 in parseIntLoop (p +# 1#) mant' (nSig +# 1#) neg
               else parseIntLoop (p +# 1#) mant (nSig +# 1#) neg
           else parseFracExp p mant nSig neg

    -- Optional fractional part `.digits` and optional exponent `[eE][+-]?digits`.
    parseFracExp p mant nSig neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in if isTrue# (b ==# 0x2E#) -- '.'
           then
             let !p1 = p +# 1#
                 !d0 = word2Int# (word8ToWord# (indexWord8Array# bs p1)) -# 0x30#
             in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
                  then (# InvalidNumber (I# off) | #)
                  else parseFracLoop p1 mant nSig 0# neg
           else parseExp p mant nSig 0# neg

    parseFracLoop p mant nSig fracDigits neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (nSig ==# 0#) && isTrue# (d ==# 0#)
               -- leading zeros after decimal point don't consume significant digits
               then parseFracLoop (p +# 1#) mant 0# (fracDigits +# 1#) neg
               else if isTrue# (nSig <# 19#)
                 then
                   let !mant' = plusWord64# (timesWord64# mant (wordToWord64# 10##))
                                            (wordToWord64# (int2Word# d))
                   in parseFracLoop (p +# 1#) mant' (nSig +# 1#) (fracDigits +# 1#) neg
                 else parseFracLoop (p +# 1#) mant (nSig +# 1#) (fracDigits +# 1#) neg
           else parseExp p mant nSig (negateInt# fracDigits) neg

    parseExp p mant nSig expAdj neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in if isTrue# (b ==# 0x65#) || isTrue# (b ==# 0x45#) -- 'e' or 'E'
           then
             let !p1 = p +# 1#
                 !b1 = word2Int# (word8ToWord# (indexWord8Array# bs p1))
                 !(# expNeg, p2 #) =
                   if isTrue# (b1 ==# 0x2D#) then (# 1#, p1 +# 1# #)
                   else if isTrue# (b1 ==# 0x2B#) then (# 0#, p1 +# 1# #)
                   else (# 0#, p1 #)
                 !d0 = word2Int# (word8ToWord# (indexWord8Array# bs p2)) -# 0x30#
             in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
                  then (# InvalidNumber (I# off) | #)
                  else parseExpLoop (p2 +# 1#) d0 expNeg mant nSig expAdj neg
           else finishDouble p mant nSig expAdj neg

    parseExpLoop p eAcc expNeg mant nSig expAdj neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (eAcc <# 100000#)
               then parseExpLoop (p +# 1#) (eAcc *# 10# +# d) expNeg mant nSig expAdj neg
               else
                 let !nSig' = if isTrue# (nSig ==# 0#) then 0# else 99#
                 in parseExpLoop (p +# 1#) eAcc expNeg mant nSig' expAdj neg
           else
             let !signedExp = if isTrue# (expNeg /=# 0#) then negateInt# eAcc else eAcc
             in finishDouble p mant nSig (expAdj +# signedExp) neg

    finishDouble endP mant nSig exp10 neg
      | not (isJsonDelimiter# (word2Int# (word8ToWord# (indexWord8Array# bs endP)))) =
          (# InvalidNumber (I# off) | #)
      | isTrue# (nSig ==# 0#) =
          -- Exact zero (e.g. 0, -0, -0e999999, -0.00000000000000000000000):
          -- preserve IEEE-754 negative zero sign bit directly!
          let !zD = if isTrue# (neg /=# 0#) then negateDouble# 0.0## else 0.0##
          in (# | zD #)
      | isTrue# (nSig <=# 15#) && isTrue# (exp10 >=# -22#) && isTrue# (exp10 <=# 22#) =
          -- Clinger's exact IEEE-754 fast path: both mantissa (< 2^53) and 10^|exp10|
          -- are exact doubles, so a single mul/div yields the exact rounded binary64!
          let !mD = int2Double# (word2Int# (word64ToWord# mant))
              !vD = if isTrue# (exp10 ==# 0#) then mD
                    else if isTrue# (exp10 ># 0#) then mD *## pow10Exact exp10
                    else mD /## pow10Exact (negateInt# exp10)
              !rD = if isTrue# (neg /=# 0#) then negateDouble# vD else vD
          in (# | rD #)
      | isTrue# (nSig <=# 19#) =
          if isTrue# (exp10 >=# -342#) && isTrue# (exp10 <=# 308#)
            then case computeDoubleEL# mant exp10 neg of
                   (# _ | #)  -> (# InvalidNumber (I# off) | #)
                   (# | d# #) -> (# | d# #)
            else if isTrue# (exp10 <# -342#)
              then
                let !zD = if isTrue# (neg /=# 0#) then negateDouble# 0.0## else 0.0##
                in (# | zD #)
              else (# InvalidNumber (I# off) | #)
      | otherwise =
          -- Exact slow path for >19 significant digits or extreme exponents
          case parseDoubleSlow bs off endP (isTrue# (neg /=# 0#)) of
            Left e       -> (# e | #)
            Right (D# d) -> (# | d #)

{-# NOINLINE parseDoubleSlow #-}
parseDoubleSlow :: ByteArray# -> Int# -> Int# -> Bool -> Either JsonError Double
parseDoubleSlow bs start end isNeg =
  let !str = go start
  in case readMaybe str :: Maybe Double of
       Just d | not (isInfinite d) && not (isNaN d) ->
         -- Preserve IEEE-754 -0.0 when a negative number underflows to zero
         -- (readMaybe passes through Rational where negate 0 == 0).
         Right (if isNeg && d == 0 then -0.0 else d)
       _ -> Left (InvalidNumber (I# start))
  where
    go p
      | isTrue# (p >=# end) = []
      | otherwise =
          toEnum (I# (word2Int# (word8ToWord# (indexWord8Array# bs p)))) : go (p +# 1#)

-- | Parse an exact RFC 8259 IEEE-754 'Float' (binary32) without double-rounding
-- through 'Double', preserving @-0.0@ and rejecting overflow to @Infinity@.
{-# INLINE parseFloatAt# #-}
parseFloatAt# :: ByteArray# -> Int# -> (# JsonError | Float# #)
parseFloatAt# bs off =
  let !b0 = word2Int# (word8ToWord# (indexWord8Array# bs off))
      !isNeg = isTrue# (b0 ==# 0x2D#)
  in case parseScientificAt# bs off of
       Left e -> (# e | #)
       Right sci ->
         case Sci.toBoundedRealFloat sci :: Either Float Float of
           Right f
             | isInfinite f || isNaN f -> (# InvalidNumber (I# off) | #)
             | otherwise ->
                 let !(F# f#) = if isNeg && f == 0 then -0.0 else f
                 in (# | f# #)
           Left f
             | isInfinite f -> (# InvalidNumber (I# off) | #)
             | otherwise    ->
                 let !(F# f#) = if isNeg then -0.0 else 0.0
                 in (# | f# #)

-- | Parse an RFC 8259 unsigned 64-bit integer starting at byte offset @off@.
-- Rejects negative numbers, leading zeros, fractions/exponents, and overflow > @2^64 - 1@.
{-# INLINE parseWord64At# #-}
parseWord64At# :: ByteArray# -> Int# -> (# JsonError | Word64# #)
parseWord64At# bs off =
  let !c0 = word2Int# (word8ToWord# (indexWord8Array# bs off))
      !d0 = c0 -# 0x30#
  in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
       then (# InvalidNumber (I# off) | #)
       else if isTrue# (d0 ==# 0#)
         then
           let !nextB = word2Int# (word8ToWord# (indexWord8Array# bs (off +# 1#)))
           in if isJsonDelimiter# nextB
                then (# | wordToWord64# 0## #)
                else (# InvalidNumber (I# off) | #)
         else go (off +# 1#) (fromIntegral (I# d0) :: Word64) 1#
  where
    -- Max Word64: 18446744073709551615 (20 digits)
    go p !acc !nDigits =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (nDigits >=# 20#)
               then (# InvalidNumber (I# off) | #)
               else if isTrue# (nDigits ==# 19#)
                    && (acc > 1844674407370955161
                        || (acc == 1844674407370955161 && isTrue# (d ># 5#)))
                 then (# InvalidNumber (I# off) | #)
                 else go (p +# 1#) (acc * 10 + fromIntegral (I# d)) (nDigits +# 1#)
           else if isJsonDelimiter# b
             then let !(W64# r#) = acc in (# | r# #)
             else (# InvalidNumber (I# off) | #)

-- | Parse an RFC 8259 arbitrary-precision signed integer starting at byte offset @off@.
-- Uses an unboxed 'Word64' fast path for <= 18 digits and promotes to 'Integer' beyond.
{-# INLINE parseIntegerAt# #-}
parseIntegerAt# :: ByteArray# -> Int# -> Either JsonError Integer
parseIntegerAt# bs off =
  let !b0 = word2Int# (word8ToWord# (indexWord8Array# bs off))
      !(# neg, p0 #) =
        if isTrue# (b0 ==# 0x2D#) then (# 1#, off +# 1# #) else (# 0#, off #)
      !c0 = word2Int# (word8ToWord# (indexWord8Array# bs p0))
      !d0 = c0 -# 0x30#
  in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
       then Left (InvalidNumber (I# off))
       else if isTrue# (d0 ==# 0#)
         then
           let !nextB = word2Int# (word8ToWord# (indexWord8Array# bs (p0 +# 1#)))
           in if isJsonDelimiter# nextB
                then Right 0
                else Left (InvalidNumber (I# off))
         else goFast (p0 +# 1#) (fromIntegral (I# d0) :: Word64) 1# neg
  where
    goFast p !acc !nDigits neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (nDigits <# 18#)
               then goFast (p +# 1#) (acc * 10 + fromIntegral (I# d)) (nDigits +# 1#) neg
               else goBig (p +# 1#) (toInteger acc * 10 + toInteger (I# d)) neg
           else if isJsonDelimiter# b
             then
               let !v = toInteger acc
               in Right (if isTrue# (neg /=# 0#) then negate v else v)
             else Left (InvalidNumber (I# off))

    goBig p !acc neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then goBig (p +# 1#) (acc * 10 + toInteger (I# d)) neg
           else if isJsonDelimiter# b
             then Right (if isTrue# (neg /=# 0#) then negate acc else acc)
             else Left (InvalidNumber (I# off))

-- | Parse an exact RFC 8259 JSON number into 'Sci.Scientific'.
-- Defers trailing zeros into the base-10 exponent so inputs like
-- @1.0e-9223372036854775808@ or @100000...000@ parse in O(n) time without
-- unnecessary bignum allocation, and rejects net exponents outside 'Int'
-- (unless the mantissa is 0).
parseScientificAt# :: ByteArray# -> Int# -> Either JsonError Sci.Scientific
parseScientificAt# bs off =
  let !b0 = word2Int# (word8ToWord# (indexWord8Array# bs off))
      !(# neg, p0 #) =
        if isTrue# (b0 ==# 0x2D#) then (# 1#, off +# 1# #) else (# 0#, off #)
      !c0 = word2Int# (word8ToWord# (indexWord8Array# bs p0))
      !d0 = c0 -# 0x30#
  in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
       then Left (InvalidNumber (I# off))
       else if isTrue# (d0 ==# 0#)
         then
           let !p1 = p0 +# 1#
               !b1 = word2Int# (word8ToWord# (indexWord8Array# bs p1))
           in if isTrue# (b1 >=# 0x30#) && isTrue# (b1 <=# 0x39#)
                then Left (InvalidNumber (I# off))
                else parseFrac p1 0 0 0 neg
         else parseIntFast (p0 +# 1#) (fromIntegral (I# d0) :: Word64) 1# neg
  where
    {-# INLINE pushDigit #-}
    pushDigit :: Integer -> Integer -> Int# -> (# Integer, Integer #)
    pushDigit !mant !tz d
      | isTrue# (d ==# 0#) =
          if mant == 0 then (# 0, 0 #) else (# mant, tz + 1 #)
      | tz == 0 =
          (# mant * 10 + toInteger (I# d), 0 #)
      | otherwise =
          (# mant * (10 ^ (tz + 1)) + toInteger (I# d), 0 #)

    parseIntFast p !acc !nDigits neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if isTrue# (nDigits <# 18#)
               then parseIntFast (p +# 1#) (acc * 10 + fromIntegral (I# d)) (nDigits +# 1#) neg
               else
                 let !(# m', tz' #) = pushDigit (toInteger acc) 0 d
                 in parseIntBig (p +# 1#) m' tz' neg
           else parseFrac p (toInteger acc) 0 0 neg

    parseIntBig p !mant !tz neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             let !(# m', tz' #) = pushDigit mant tz d
             in parseIntBig (p +# 1#) m' tz' neg
           else parseFrac p mant tz 0 neg

    parseFrac p !mant !tz !fracCnt neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in if isTrue# (b ==# 0x2E#) -- '.'
           then
             let !p1 = p +# 1#
                 !d0 = word2Int# (word8ToWord# (indexWord8Array# bs p1)) -# 0x30#
             in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
                  then Left (InvalidNumber (I# off))
                  else
                    let !(# m', tz' #) = pushDigit mant tz d0
                    in parseFracLoop (p1 +# 1#) m' tz' (fracCnt + 1) neg
           else parseExp p mant tz fracCnt neg

    parseFracLoop p !mant !tz !fracCnt neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             let !(# m', tz' #) = pushDigit mant tz d
             in parseFracLoop (p +# 1#) m' tz' (fracCnt + 1) neg
           else parseExp p mant tz fracCnt neg

    -- Cap raw exponent accumulation so huge exponents like "1e999999..." parse in
    -- O(n) time without quadratic bignum multiplication while still validating
    -- all trailing digits and permitting mant == 0 (e.g. 0e999999...).
    expLimit :: Integer
    expLimit = toInteger (maxBound :: Int) + 1000000000

    parseExp p !mant !tz !fracCnt neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in if isTrue# (b ==# 0x65#) || isTrue# (b ==# 0x45#)
           then
             let !p1 = p +# 1#
                 !b1 = word2Int# (word8ToWord# (indexWord8Array# bs p1))
                 !(# expNeg, p2 #) =
                   if isTrue# (b1 ==# 0x2D#) then (# 1#, p1 +# 1# #)
                   else if isTrue# (b1 ==# 0x2B#) then (# 0#, p1 +# 1# #)
                   else (# 0#, p1 #)
                 !d0 = word2Int# (word8ToWord# (indexWord8Array# bs p2)) -# 0x30#
             in if isTrue# (d0 <# 0#) || isTrue# (d0 ># 9#)
                  then Left (InvalidNumber (I# off))
                  else parseExpLoop (p2 +# 1#) (toInteger (I# d0)) False expNeg mant tz fracCnt neg
           else finishSci p mant (tz - fracCnt) False neg

    parseExpLoop p !eAcc !eOver expNeg !mant !tz !fracCnt neg =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          !d = b -# 0x30#
      in if isTrue# (d >=# 0#) && isTrue# (d <=# 9#)
           then
             if eOver
               then parseExpLoop (p +# 1#) eAcc True expNeg mant tz fracCnt neg
               else
                 let !eAcc' = eAcc * 10 + toInteger (I# d)
                     !over' = eAcc' > expLimit + abs (tz - fracCnt)
                 in parseExpLoop (p +# 1#) eAcc' over' expNeg mant tz fracCnt neg
           else
             let !signedExp = if isTrue# (expNeg /=# 0#) then negate eAcc else eAcc
             in finishSci p mant (signedExp + tz - fracCnt) eOver neg

    finishSci endP !mant !netExp !eOver neg
      | not (isJsonDelimiter# (word2Int# (word8ToWord# (indexWord8Array# bs endP)))) =
          Left (InvalidNumber (I# off))
      | mant == 0 =
          Right (Sci.scientific 0 0)
      | eOver || netExp < toInteger (minBound :: Int) || netExp > toInteger (maxBound :: Int) =
          Left (InvalidNumber (I# off))
      | otherwise =
          let !signedMant = if isTrue# (neg /=# 0#) then negate mant else mant
          in Right (Sci.scientific signedMant (fromInteger netExp))
