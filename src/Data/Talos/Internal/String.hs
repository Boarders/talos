{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Zero-copy UTF-8 string slicing and RFC 8259 unescaping.
--
-- Because the structural scan has already validated UTF-8 and rejected unescaped control
-- characters (<= 0x1F) inside strings, and @text >= 2.0@ stores UTF-8 in a
-- 'ByteArray#', any JSON string without a backslash becomes a 'Data.Text.Text'
-- slice in O(1) with zero copying.
module Data.Talos.Internal.String
  ( scanStringEnd#
  , decodeStringAt#
  , eqRawSliceAddr#
  , eqRawSliceByteArray#
  ) where

import Data.Talos.Error (JsonError(..))
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.Internal as TI
import GHC.Exts
import GHC.IO (IO(..), unsafeDupablePerformIO)

-- | Scan from @start@ (byte immediately after the opening quote) to the closing quote.
-- Returns @(# closeQuoteOffset, hasBackslash #)@.
-- Safe because the structural scan already verified that every string is closed.
{-# INLINE scanStringEnd# #-}
scanStringEnd# :: ByteArray# -> Int# -> (# Int#, Int# #)
scanStringEnd# bs start = go start 0#
  where
    go p hasEsc =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in case b of
           0x22# -> (# p, hasEsc #)
           0x5C# -> go (p +# 2#) 1#
           _     -> go (p +# 1#) hasEsc

-- | Compare a slice @[off .. off + len - 1]@ of @ba@ against a static NUL-free
-- 'Addr#' literal of length @expLen@ with zero allocation.
{-# INLINE eqRawSliceAddr# #-}
eqRawSliceAddr# :: ByteArray# -> Int# -> Int# -> Addr# -> Int# -> Bool
eqRawSliceAddr# ba off len lit expLen
  | isTrue# (len /=# expLen) = False
  | otherwise = go 0#
  where
    go i
      | isTrue# (i >=# len) = True
      | otherwise =
          let !a = indexWord8Array# ba (off +# i)
              !b = indexWord8OffAddr# lit i
          in if isTrue# (eqWord8# a b)
               then go (i +# 1#)
               else False

-- | Compare a slice @[off .. off + len - 1]@ of @ba@ against an entire
-- 'ByteArray#' @expBa@ of length @expLen@ with zero allocation and zero 'ForeignPtr'.
{-# INLINE eqRawSliceByteArray# #-}
eqRawSliceByteArray# :: ByteArray# -> Int# -> Int# -> ByteArray# -> Int# -> Bool
eqRawSliceByteArray# ba off len expBa expLen
  | isTrue# (len /=# expLen) = False
  | otherwise                = isTrue# (compareByteArrays# ba off expBa 0# len ==# 0#)

-- | Decode a JSON string starting at byte offset @quoteOff@ (which must be '"').
-- Fast path (no escapes): O(1) zero-copy UTF-8 'T.Text' view into @bs@.
-- Slow path (contains '\\'): single-buffer unescaping directly into a UTF-8 'ByteArray#'.
{-# INLINE decodeStringAt# #-}
decodeStringAt# :: ByteArray# -> Int# -> (# JsonError | T.Text #)
decodeStringAt# bs quoteOff =
  let !b = word2Int# (word8ToWord# (indexWord8Array# bs quoteOff))
  in if isTrue# (b /=# 0x22#)
       then (# ExpectedChar '"' (I# quoteOff) | #)
       else
         let !start = quoteOff +# 1#
             !(# end, hasEsc #) = scanStringEnd# bs start
             !len = end -# start
         in if isTrue# (hasEsc ==# 0#)
              then (# | TI.Text (TA.ByteArray bs) (I# start) (I# len) #)
              else case unescapeIntoText bs start end of
                     Left e  -> (# e | #)
                     Right t -> (# | t #)

-- | Unescape RFC 8259 string contents @[start .. end)@ directly into a freshly
-- allocated UTF-8 'ByteArray#'. Unescaping can never expand UTF-8 byte length,
-- so @end - start@ is a tight upper bound on output bytes.
{-# NOINLINE unescapeIntoText #-}
unescapeIntoText :: ByteArray# -> Int# -> Int# -> Either JsonError T.Text
unescapeIntoText bs start end = unsafeDupablePerformIO $ IO $ \s0 ->
  let !maxLen = end -# start
  in case newByteArray# maxLen s0 of
       (# s1, dst #) -> go start 0# dst s1
  where
    go p out dst s
      | isTrue# (p >=# end) =
          case unsafeFreezeByteArray# dst s of
            (# s', frozen #) -> (# s', Right (TI.Text (TA.ByteArray frozen) 0 (I# out)) #)
      | otherwise =
          let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
          in if isTrue# (b /=# 0x5C#)
               then
                 let !s' = writeWord8Array# dst out (wordToWord8# (int2Word# b)) s
                 in go (p +# 1#) (out +# 1#) dst s'
               else
                 let !e = word2Int# (word8ToWord# (indexWord8Array# bs (p +# 1#)))
                 in case e of
                      0x22# -> emit1 0x22# (p +# 2#) out dst s -- \"
                      0x5C# -> emit1 0x5C# (p +# 2#) out dst s -- \\
                      0x2F# -> emit1 0x2F# (p +# 2#) out dst s -- \/
                      0x62# -> emit1 0x08# (p +# 2#) out dst s -- \b
                      0x66# -> emit1 0x0C# (p +# 2#) out dst s -- \f
                      0x6E# -> emit1 0x0A# (p +# 2#) out dst s -- \n
                      0x72# -> emit1 0x0D# (p +# 2#) out dst s -- \r
                      0x74# -> emit1 0x09# (p +# 2#) out dst s -- \t
                      0x75# -> handleUnicode (p +# 2#) out dst s -- \uXXXX
                      _     -> (# s, Left (InvalidString (I# p)) #)

    {-# INLINE emit1 #-}
    emit1 byteVal nextP out dst s =
      let !s' = writeWord8Array# dst out (wordToWord8# (int2Word# byteVal)) s
      in go nextP (out +# 1#) dst s'

    handleUnicode hexP out dst s
      | isTrue# (hexP +# 4# ># end) = (# s, Left (InvalidString (I# (hexP -# 2#))) #)
      | otherwise =
          let !cp1 = parseHex4# bs hexP
          in if isTrue# (cp1 <# 0#)
               then (# s, Left (InvalidString (I# hexP)) #)
               else if isTrue# (cp1 >=# 0xD800#) && isTrue# (cp1 <=# 0xDBFF#)
                 -- High surrogate: must be followed by \uXXXX low surrogate
                 then
                   let !p2 = hexP +# 4#
                   in if isTrue# (p2 +# 6# ># end)
                        then (# s, Left (InvalidString (I# hexP)) #)
                        else
                          let !b0 = word2Int# (word8ToWord# (indexWord8Array# bs p2))
                              !b1 = word2Int# (word8ToWord# (indexWord8Array# bs (p2 +# 1#)))
                          in if isTrue# (b0 /=# 0x5C#) || isTrue# (b1 /=# 0x75#)
                               then (# s, Left (InvalidString (I# p2)) #)
                               else
                                 let !cp2 = parseHex4# bs (p2 +# 2#)
                                 in if isTrue# (cp2 <# 0xDC00#) || isTrue# (cp2 ># 0xDFFF#)
                                      then (# s, Left (InvalidString (I# p2)) #)
                                      else
                                        let !fullCp = 0x10000#
                                                      +# ((cp1 -# 0xD800#) `uncheckedIShiftL#` 10#)
                                                      +# (cp2 -# 0xDC00#)
                                        in case writeUtf8# dst out fullCp s of
                                             (# s', out' #) -> go (p2 +# 6#) out' dst s'
                 else if isTrue# (cp1 >=# 0xDC00#) && isTrue# (cp1 <=# 0xDFFF#)
                   -- Lone low surrogate is invalid UTF-8 / JSON
                   then (# s, Left (InvalidString (I# hexP)) #)
                   else
                     case writeUtf8# dst out cp1 s of
                       (# s', out' #) -> go (hexP +# 4#) out' dst s'

{-# INLINE parseHexDigit# #-}
parseHexDigit# :: Int# -> Int#
parseHexDigit# c
  | isTrue# (c >=# 0x30#) && isTrue# (c <=# 0x39#) = c -# 0x30#
  | isTrue# (c >=# 0x61#) && isTrue# (c <=# 0x66#) = c -# 0x61# +# 10#
  | isTrue# (c >=# 0x41#) && isTrue# (c <=# 0x46#) = c -# 0x41# +# 10#
  | otherwise                                     = -1#

{-# INLINE parseHex4# #-}
parseHex4# :: ByteArray# -> Int# -> Int#
parseHex4# bs p =
  let !h0 = parseHexDigit# (word2Int# (word8ToWord# (indexWord8Array# bs p)))
      !h1 = parseHexDigit# (word2Int# (word8ToWord# (indexWord8Array# bs (p +# 1#))))
      !h2 = parseHexDigit# (word2Int# (word8ToWord# (indexWord8Array# bs (p +# 2#))))
      !h3 = parseHexDigit# (word2Int# (word8ToWord# (indexWord8Array# bs (p +# 3#))))
  in if isTrue# ((h0 `orI#` h1 `orI#` h2 `orI#` h3) <# 0#)
       then -1#
       else (h0 `uncheckedIShiftL#` 12#)
            +# (h1 `uncheckedIShiftL#` 8#)
            +# (h2 `uncheckedIShiftL#` 4#)
            +# h3

{-# INLINE writeUtf8# #-}
writeUtf8# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
writeUtf8# dst out cp s
  | isTrue# (cp <# 0x80#) =
      let !s1 = writeWord8Array# dst out (wordToWord8# (int2Word# cp)) s
      in (# s1, out +# 1# #)
  | isTrue# (cp <# 0x800#) =
      let !b0 = 0xC0# `orI#` (cp `uncheckedIShiftRL#` 6#)
          !b1 = 0x80# `orI#` (cp `andI#` 0x3F#)
          !s1 = writeWord8Array# dst out (wordToWord8# (int2Word# b0)) s
          !s2 = writeWord8Array# dst (out +# 1#) (wordToWord8# (int2Word# b1)) s1
      in (# s2, out +# 2# #)
  | isTrue# (cp <# 0x10000#) =
      let !b0 = 0xE0# `orI#` (cp `uncheckedIShiftRL#` 12#)
          !b1 = 0x80# `orI#` ((cp `uncheckedIShiftRL#` 6#) `andI#` 0x3F#)
          !b2 = 0x80# `orI#` (cp `andI#` 0x3F#)
          !s1 = writeWord8Array# dst out (wordToWord8# (int2Word# b0)) s
          !s2 = writeWord8Array# dst (out +# 1#) (wordToWord8# (int2Word# b1)) s1
          !s3 = writeWord8Array# dst (out +# 2#) (wordToWord8# (int2Word# b2)) s2
      in (# s3, out +# 3# #)
  | otherwise =
      let !b0 = 0xF0# `orI#` (cp `uncheckedIShiftRL#` 18#)
          !b1 = 0x80# `orI#` ((cp `uncheckedIShiftRL#` 12#) `andI#` 0x3F#)
          !b2 = 0x80# `orI#` ((cp `uncheckedIShiftRL#` 6#) `andI#` 0x3F#)
          !b3 = 0x80# `orI#` (cp `andI#` 0x3F#)
          !s1 = writeWord8Array# dst out (wordToWord8# (int2Word# b0)) s
          !s2 = writeWord8Array# dst (out +# 1#) (wordToWord8# (int2Word# b1)) s1
          !s3 = writeWord8Array# dst (out +# 2#) (wordToWord8# (int2Word# b2)) s2
          !s4 = writeWord8Array# dst (out +# 3#) (wordToWord8# (int2Word# b3)) s3
      in (# s4, out +# 4# #)
