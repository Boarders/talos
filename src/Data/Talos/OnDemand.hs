{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Layer 1: Low-level streaming / On-Demand JSON cursor.
--
-- Sits strictly above the structural scan ('PaddedBuffer' + 'StructuralIndex') and exposes
-- a zero-intermediate-AST cursor API ('Decoder') modeled after simdjson's
-- On-Demand front-end:
--
-- * Both the current token offset ('Int#') and the remaining container nesting
--   budget ('Int#') stay in CPU registers across calls (zero heap allocation).
-- * Every container entry ('withObject', 'withObjectSingle', 'withArrayFold',
--   'runArraySeq') AND 'skipValue' enforces the max-depth budget, preventing
--   deeply-nested DoS payloads (e.g. 100k opening brackets in ignored fields).
-- * 'RawKey' slices object keys directly inside the input 'ByteArray#' with
--   zero allocation.
-- * 'decodeText' returns an O(1) zero-copy UTF-8 'Data.Text.Text' slice whenever
--   the JSON string contains no escape sequences.
--
-- Higher-level layers ('Data.Talos.Decode', 'Data.Talos.Derive',
-- 'Data.Talos.Pointer', 'Data.Talos.Value') build exclusively on this
-- module.
--
-- === Sample JSON used in examples below
--
-- >>> let adjunction = "{\"left\":\"Free\",\"right\":\"Forgetful\",\"order\":2,\"faithful\":true,\"counit\":null,\"morphisms\":[1,2,3],\"lodge\":{\"curtains\":\"red\",\"floor\":\"chevron\"}}" :: BS.ByteString
module Data.Talos.OnDemand
  ( -- * Cursor monad, depth limits & backtracking
    Decoder(..)
  , defaultMaxDepth
  , runDecoder
  , runDecoderWithMaxDepth
  , runDecoderPartial
  , runDecoderAt
  , withMaxDepth
  , failDecoder
  , tryOrElse
  , lookAhead
    -- * Inspection & skipping
  , JsonType(..)
  , peekType
  , currentOffset
  , skipValue
  , decodeRawJson
  , decodeRawJsonUnchecked
    -- * Zero-copy keys
  , RawKey(..)
  , rawKeyLength
  , rawKeyOffset
  , rawKeyHasEscapes
  , eqKey
  , eqKeyShort
  , eqKeyAddr#
  , rawKeyToText
    -- * Primitive scalar decoders
  , decodeInt64
  , decodeInt
  , decodeWord64
  , decodeInteger
  , decodeDouble
  , decodeFloat32
  , decodeScientific
  , decodeBool
  , decodeNull
  , decodeText
  , decodeTextCopy
  , decodeStringEq
  , decodeStringEqUtf8
  , decodeStringEqShort
  , decodeNullable
    -- * Streaming container combinators
  , withArrayFold
  , atIndex
  , ArraySeq
  , arrayElem
  , runArraySeq
  , withObject
  , withObjectBoxed
  , withObjectScoped
  , withObjectFields
  , withObjectUnique
  , withObjectSingle
  , atField
  , atFieldUtf8
  , atFieldShort
  , atFieldOptShort
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Short.Internal as SBSI
import Data.Int (Int64)
import Data.Talos.Error (JsonError(..), PathSegment(..), prependPath)
import Data.Talos.Internal.Buffer (PaddedBuffer(..))
import Data.Talos.Internal.Number
  ( isJsonDelimiter#, parseDoubleAt#, parseFloatAt#, parseInt64At#, parseIntegerAt#
  , parseScientificAt#, parseWord64At#
  )
import Data.Talos.Internal.Scan (StructuralIndex(..))
import Data.Talos.Internal.String
  ( decodeStringAt#, decodeStringEq#, eqRawSliceAddr#, eqRawSliceByteArray#, scanStringEnd# )
import Data.Talos.Options (RawJson(..))
import qualified Data.Scientific as Sci
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Storable (peekByteOff)
import GHC.Exts
import GHC.Int (Int64(..))
import GHC.IO (IO(..), unsafeDupablePerformIO)
import GHC.Ptr (Ptr(..))
import GHC.Word (Word64(..), Word8(..))

-- $setup
-- >>> :set -XOverloadedStrings -XTypeApplications
-- >>> import qualified Data.ByteString as BS
-- >>> import Data.Talos.Decode (decodeStream)
-- >>> import Data.Talos.OnDemand
-- >>> import qualified Data.Text as T

-- | Default maximum container nesting depth (matching simdjson's @DEFAULT_MAX_DEPTH@).
defaultMaxDepth :: Int
defaultMaxDepth = 1024

-- | Logical JSON value kind, determined in O(1) from the current structural token's
-- first byte.
data JsonType
  = JObject
  | JArray
  | JString
  | JNumber
  | JBool
  | JNull
  deriving (Show, Eq)

-- | Zero-copy view of a JSON object key inside the original padded UTF-8 buffer.
-- Never allocates a 'T.Text' or 'BS.ByteString' on the fast (unescaped) path.
-- Fields: (jsonBytes#, openQuoteOffset#, contentOffset#, rawByteLength#, hasEscapes#).
data RawKey = RawKey !ByteArray# !Int# !Int# !Int# !Int#

-- | Raw byte length of a 'RawKey' (exact decoded UTF-8 byte length when
-- 'rawKeyHasEscapes' is 'False', used for O(1) length-bucketed dispatch).
{-# INLINE rawKeyLength #-}
rawKeyLength :: RawKey -> Int
rawKeyLength (RawKey _ _ _ l# _) = I# l#

-- | Byte offset of the opening quote of this 'RawKey' in the input buffer.
{-# INLINE rawKeyOffset #-}
rawKeyOffset :: RawKey -> Int
rawKeyOffset (RawKey _ q# _ _ _) = I# q#

-- | True if the raw JSON key contained at least one backslash escape sequence
-- (e.g. @"\\u0061"@).
{-# INLINE rawKeyHasEscapes #-}
rawKeyHasEscapes :: RawKey -> Bool
rawKeyHasEscapes (RawKey _ _ _ _ esc#) = isTrue# (esc# /=# 0#)

-- | Unboxed state-passing cursor over a 'StructuralIndex'.
-- The token index (@Int#@), effective max-depth limit (@Int#@), and remaining
-- container depth budget (@Int#@) stay in CPU registers; uses an unboxed sum
-- so monadic binds never allocate @Right@ closures on the heap.
newtype Decoder a = Decoder
  { runDecoder#
      :: ByteArray#   -- padded UTF-8 JSON bytes
      -> ByteArray#   -- Word32# structural byte offsets
      -> Int#         -- total structural index count
      -> Int#         -- effective max-depth limit (for accurate error reporting)
      -> Int#         -- remaining container nesting depth budget
      -> Int#         -- current structural token index
      -> (# JsonError | (# Int#, a #) #)
  }

instance Functor Decoder where
  {-# INLINE fmap #-}
  fmap f (Decoder g) = Decoder $ \bs idxs n maxD remD i ->
    case g bs idxs n maxD remD i of
      (# e | #)           -> (# e | #)
      (# | (# i', a #) #) -> (# | (# i', f a #) #)

instance Applicative Decoder where
  {-# INLINE pure #-}
  pure a = Decoder $ \_ _ _ _ _ i -> (# | (# i, a #) #)
  {-# INLINE (<*>) #-}
  Decoder mf <*> Decoder ma = Decoder $ \bs idxs n maxD remD i ->
    case mf bs idxs n maxD remD i of
      (# e | #)           -> (# e | #)
      (# | (# i1, f #) #) ->
        case ma bs idxs n maxD remD i1 of
          (# e | #)           -> (# e | #)
          (# | (# i2, a #) #) -> (# | (# i2, f a #) #)

instance Monad Decoder where
  {-# INLINE (>>=) #-}
  Decoder ma >>= k = Decoder $ \bs idxs n maxD remD i ->
    case ma bs idxs n maxD remD i of
      (# e | #)           -> (# e | #)
      (# | (# i1, a #) #) -> runDecoder# (k a) bs idxs n maxD remD i1

instance MonadFail Decoder where
  {-# INLINE fail #-}
  fail msg = failDecoder (CustomError (T.pack msg))

-- | Fail decoding immediately with a 'JsonError'.
{-# INLINE failDecoder #-}
failDecoder :: JsonError -> Decoder a
failDecoder e = Decoder $ \_ _ _ _ _ _ -> (# e | #)

-- | Tighten the maximum remaining nesting depth for a sub-decoder.
-- Never raises the depth above the enclosing decoder's remaining budget.
--
-- >>> decodeStream "[[[1]]]" (withMaxDepth 2 skipValue)
-- Left (MaxDepthExceeded 2)
{-# INLINE withMaxDepth #-}
withMaxDepth :: Int -> Decoder a -> Decoder a
withMaxDepth (I# lim#) (Decoder d) = Decoder $ \bs idxs n maxD remD i ->
  let !effMax# = if isTrue# (lim# <# maxD) then lim# else maxD
      !effRem# = if isTrue# (lim# <# remD) then lim# else remD
  in d bs idxs n effMax# effRem# i

-- | Try the first decoder; if it fails, rewind the unboxed token cursor back to
-- its original position (zero allocation) and run the second decoder.
--
-- >>> decodeStream "\"yoneda\"" (tryOrElse (show <$> decodeInt) (T.unpack <$> decodeText))
-- Right "yoneda"
{-# INLINE tryOrElse #-}
tryOrElse :: Decoder a -> Decoder a -> Decoder a
tryOrElse (Decoder d1) (Decoder d2) = Decoder $ \bs idxs n maxD remD i ->
  case d1 bs idxs n maxD remD i of
    r@(# | _ #) -> r
    (# _ | #)   -> d2 bs idxs n maxD remD i

-- | Run a decoder without advancing the cursor (useful for peeking a @"tag"@
-- field inside an internally-tagged object before streaming the full object).
--
-- >>> decodeStream adjunction (atField "order" ((,) <$> lookAhead peekType <*> decodeInt))
-- Right (JNumber,2)
{-# INLINE lookAhead #-}
lookAhead :: Decoder a -> Decoder a
lookAhead (Decoder d) = Decoder $ \bs idxs n maxD remD i ->
  case d bs idxs n maxD remD i of
    (# e | #)          -> (# e | #)
    (# | (# _, a #) #) -> (# | (# i, a #) #)

-- | Run a 'Decoder' over an indexed document with 'defaultMaxDepth' (1024),
-- verifying that the entire document was consumed (no trailing tokens).
{-# INLINE runDecoder #-}
runDecoder :: PaddedBuffer -> StructuralIndex -> Decoder a -> Either JsonError a
runDecoder = runDecoderWithMaxDepth defaultMaxDepth

-- | Run a 'Decoder' with an explicit maximum container nesting depth,
-- verifying that the entire document was consumed (no trailing tokens).
{-# INLINE runDecoderWithMaxDepth #-}
runDecoderWithMaxDepth
  :: Int -> PaddedBuffer -> StructuralIndex -> Decoder a -> Either JsonError a
runDecoderWithMaxDepth (I# maxD#) (PaddedBuffer ba _ _) (StructuralIndex idxs (I# n#)) (Decoder d) =
  case d ba idxs n# maxD# maxD# 0# of
    (# e | #) -> Left e
    (# | (# iEnd, a #) #)
      | isTrue# (iEnd ==# n#) -> Right a
      | otherwise             -> Left (TrailingTokens (I# (tokOff# idxs iEnd)))

-- | Run a 'Decoder' over an indexed document without checking for trailing tokens
-- (useful for partial prefix extraction).
{-# INLINE runDecoderPartial #-}
runDecoderPartial :: PaddedBuffer -> StructuralIndex -> Decoder a -> Either JsonError a
runDecoderPartial (PaddedBuffer ba _ _) (StructuralIndex idxs (I# n#)) (Decoder d) =
  let !(I# maxD#) = defaultMaxDepth
  in case d ba idxs n# maxD# maxD# 0# of
       (# e | #)          -> Left e
       (# | (# _, a #) #) -> Right a

-- | Run a 'Decoder' starting at a specific structural token index @startTok@
-- with explicit @maxDepth@, returning @(nextTokIdx, value)@.
-- Used to stream multiple concatenated / NDJSON documents from a single structural scan pass.
{-# INLINE runDecoderAt #-}
runDecoderAt
  :: Int
  -> PaddedBuffer
  -> StructuralIndex
  -> Int
  -> Decoder a
  -> Either JsonError (Int, a)
runDecoderAt (I# maxD#) (PaddedBuffer ba _ _) (StructuralIndex idxs (I# n#)) (I# start#) (Decoder d) =
  case d ba idxs n# maxD# maxD# start# of
    (# e | #)              -> Left e
    (# | (# iNext, a #) #) -> Right (I# iNext, a)

{-# INLINE tokOff# #-}
tokOff# :: ByteArray# -> Int# -> Int#
tokOff# idxs i = word2Int# (word32ToWord# (indexWord32Array# idxs i))

{-# INLINE tokByte# #-}
tokByte# :: ByteArray# -> ByteArray# -> Int# -> Int#
tokByte# bs idxs i = word2Int# (word8ToWord# (indexWord8Array# bs (tokOff# idxs i)))

-- | Inspect the 'JsonType' of the value at the current cursor without advancing.
--
-- >>> decodeStream adjunction (atField "lodge" (peekType <* skipValue))
-- Right JObject
{-# INLINE peekType #-}
peekType :: Decoder JsonType
peekType = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
          !b   = word2Int# (word8ToWord# (indexWord8Array# bs off))
      in case b of
           0x7B# -> (# | (# i, JObject #) #)
           0x5B# -> (# | (# i, JArray  #) #)
           0x22# -> (# | (# i, JString #) #)
           0x74# -> (# | (# i, JBool   #) #)
           0x66# -> (# | (# i, JBool   #) #)
           0x6E# -> (# | (# i, JNull   #) #)
           _ | isTrue# (b ==# 0x2D#) || (isTrue# (b >=# 0x30#) && isTrue# (b <=# 0x39#)) ->
               (# | (# i, JNumber #) #)
             | otherwise ->
               (# ExpectedType "JSON value" (I# off) | #)

-- | Byte offset of the current structural token (or @0@ at EOF).
{-# INLINE currentOffset #-}
currentOffset :: Decoder Int
currentOffset = Decoder $ \_ idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# | (# i, 0 #) #)
    else (# | (# i, I# (tokOff# idxs i) #) #)

-- | Skip any JSON value (scalar, string, array, or deeply nested object)
-- in O(structurals) by walking only the structural scan index array, enforcing
-- exact bracket matching (@{@ with @}@, @[@ with @]@) and the remaining
-- container nesting depth budget.
--
-- >>> decodeStream "[{\"minotaur\":[[1,2,3]]}, 430]" (runArraySeq (arrayElem skipValue *> arrayElem decodeInt))
-- Right 430
{-# INLINE skipValue #-}
skipValue :: Decoder ()
skipValue = Decoder $ \bs idxs n maxD remD i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !b = tokByte# bs idxs i
      in if isTrue# (b ==# 0x7B#) || isTrue# (b ==# 0x5B#) -- '{' or '['
           then if isTrue# (remD <=# 0#)
                  then (# MaxDepthExceeded (I# maxD) | #)
                  else
                    let !initBit = if isTrue# (b ==# 0x7B#) then wordToWord64# 1## else wordToWord64# 0##
                    in case skipContainer# bs idxs n maxD remD (i +# 1#) 1# initBit [] of
                         (# e | #)  -> (# e | #)
                         (# | i' #) -> (# | (# i', () #) #)
           else if isTrue# (b ==# 0x2C#) || isTrue# (b ==# 0x3A#)
                || isTrue# (b ==# 0x5D#) || isTrue# (b ==# 0x7D#)
             then (# ExpectedType "JSON value" (I# (tokOff# idxs i)) | #)
             else (# | (# i +# 1#, () #) #)

-- | Zero-allocation exact bracket-matching container skipper.
-- Uses a 64-bit register bitstack (@1@ = @{@, @0@ = @[@) for depths <= 64
-- and spills cleanly to a list only when nesting exceeds 64.
skipContainer#
  :: ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Int# -> Word64# -> [Int]
  -> (# JsonError | Int# #)
skipContainer# bs idxs n maxD remD = go
  where
    go i depth !bitStk !spill
      | isTrue# (depth ==# 0#)   = (# | i #)
      | isTrue# (depth ># remD)  = (# MaxDepthExceeded (I# maxD) | #)
      | isTrue# (i >=# n)        = (# UnexpectedEOF | #)
      | otherwise =
          let !b = tokByte# bs idxs i
          in case b of
               0x7B# -> -- '{' (push 1)
                 if isTrue# (depth <# 64#)
                   then go (i +# 1#) (depth +# 1#)
                           (or64# (uncheckedShiftL64# bitStk 1#) (wordToWord64# 1##)) spill
                   else go (i +# 1#) (depth +# 1#) bitStk (1 : spill)
               0x5B# -> -- '[' (push 0)
                 if isTrue# (depth <# 64#)
                   then go (i +# 1#) (depth +# 1#)
                           (uncheckedShiftL64# bitStk 1#) spill
                   else go (i +# 1#) (depth +# 1#) bitStk (0 : spill)
               0x7D# -> -- '}' (expect top == 1)
                 if isTrue# (depth <=# 64#)
                   then if isTrue# (eqWord64# (and64# bitStk (wordToWord64# 1##)) (wordToWord64# 1##))
                          then go (i +# 1#) (depth -# 1#) (uncheckedShiftRL64# bitStk 1#) spill
                          else (# ExpectedChar ']' (I# (tokOff# idxs i)) | #)
                   else case spill of
                          (1 : sp') -> go (i +# 1#) (depth -# 1#) bitStk sp'
                          _         -> (# ExpectedChar ']' (I# (tokOff# idxs i)) | #)
               0x5D# -> -- ']' (expect top == 0)
                 if isTrue# (depth <=# 64#)
                   then if isTrue# (eqWord64# (and64# bitStk (wordToWord64# 1##)) (wordToWord64# 0##))
                          then go (i +# 1#) (depth -# 1#) (uncheckedShiftRL64# bitStk 1#) spill
                          else (# ExpectedChar '}' (I# (tokOff# idxs i)) | #)
                   else case spill of
                          (0 : sp') -> go (i +# 1#) (depth -# 1#) bitStk sp'
                          _         -> (# ExpectedChar '}' (I# (tokOff# idxs i)) | #)
               _ -> go (i +# 1#) depth bitStk spill

-- | Zero-copy comparison of a 'RawKey' against a strict ASCII/UTF-8 'BS.ByteString'.
-- Fast path (no escapes): zero allocation. Slow path (escaped key like @"\\u0061"@):
-- unescapes the key and compares decoded UTF-8 bytes.
{-# INLINE eqKey #-}
eqKey :: BS.ByteString -> RawKey -> Bool
eqKey expected (RawKey ba quoteAt off# len# esc#)
  | isTrue# (esc# /=# 0#) = eqEscapedKey expected ba quoteAt
  | otherwise =
      let !(I# expLen#) = BS.length expected
      in if isTrue# (len# /=# expLen#)
           then False
           else unsafeDupablePerformIO $ do
             let BSI.BS fptr _ = expected
             withForeignPtr fptr $ \ptr ->
               let loop !k
                     | k >= BS.length expected = pure True
                     | otherwise = do
                         !eb <- peekByteOff ptr k :: IO Word8
                         let !(I# k#) = k
                             !ab = W8# (indexWord8Array# ba (off# +# k#))
                         if eb == ab then loop (k + 1) else pure False
               in loop 0

-- | Zero-allocation, zero-'ForeignPtr' comparison of a 'RawKey' against a
-- 'SBSI.ShortByteString' (backed directly by a 'ByteArray#', compared via
-- GHC's @compareByteArrays#@ primop).
{-# INLINE eqKeyShort #-}
eqKeyShort :: SBSI.ShortByteString -> RawKey -> Bool
eqKeyShort sbs@(SBSI.SBS expBa#) (RawKey ba quoteAt off# len# esc#)
  | isTrue# (esc# /=# 0#) = eqEscapedKey (SBSI.fromShort sbs) ba quoteAt
  | otherwise             = eqRawSliceByteArray# ba off# len# expBa# (sizeofByteArray# expBa#)

{-# NOINLINE eqEscapedKey #-}
eqEscapedKey :: BS.ByteString -> ByteArray# -> Int# -> Bool
eqEscapedKey expected ba quoteAt =
  case decodeStringAt# ba quoteAt of
    (# _ | #) -> False
    (# | t #) -> TE.encodeUtf8 t == expected

-- | Zero-allocation comparison of a 'RawKey' against a compile-time 'Addr#' literal
-- (used by the Template Haskell deriver for fastest-possible field dispatch).
{-# INLINE eqKeyAddr# #-}
eqKeyAddr# :: Addr# -> Int# -> RawKey -> Bool
eqKeyAddr# lit expLen (RawKey ba quoteAt off# len# esc#)
  | isTrue# (esc# /=# 0#) = eqEscapedKeyAddr# lit expLen ba quoteAt
  | otherwise             = eqRawSliceAddr# ba off# len# lit expLen

{-# NOINLINE eqEscapedKeyAddr# #-}
eqEscapedKeyAddr# :: Addr# -> Int# -> ByteArray# -> Int# -> Bool
eqEscapedKeyAddr# lit expLen ba quoteAt =
  case decodeStringAt# ba quoteAt of
    (# _ | #) -> False
    (# | t #) ->
      let !bs = TE.encodeUtf8 t
          !(I# bsLen#) = BS.length bs
      in if isTrue# (bsLen# /=# expLen)
           then False
           else unsafeDupablePerformIO $ do
             let BSI.BS fptr _ = bs
             withForeignPtr fptr $ \ptr ->
               let loop !k
                     | k >= BS.length bs = pure True
                     | otherwise = do
                         !ab <- peekByteOff ptr k :: IO Word8
                         let !(I# k#) = k
                             !eb = W8# (indexWord8OffAddr# lit k#)
                         if ab == eb then loop (k + 1) else pure False
               in loop 0

-- | Convert a 'RawKey' into a 'T.Text' (zero-copy when unescaped).
{-# INLINE rawKeyToText #-}
rawKeyToText :: RawKey -> Either JsonError T.Text
rawKeyToText (RawKey ba quoteAt _ _ _) =
  case decodeStringAt# ba quoteAt of
    (# e | #) -> Left e
    (# | t #) -> Right t

-- | Decode a JSON string into 'T.Text' (O(1) zero-copy when unescaped, full RFC 8259
-- unescaping including UTF-16 surrogate pairs when backslashes are present).
--
-- __Memory retention note:__ Unescaped strings borrow a slice of the backing
-- 'PaddedBuffer'. When streaming large files or NDJSON batches (e.g.
-- 'Data.Talos.Stream.foldNdjsonFile', which uses 1 MiB batch buffers), retaining
-- even a single unescaped 'T.Text' from each batch will pin the entire batch
-- buffer in memory. Use 'decodeTextCopy' (or call 'T.copy') for strings that
-- outlive the current document or batch.
--
-- >>> decodeStream adjunction (atField "left" decodeText)
-- Right "Free"
{-# INLINE decodeText #-}
decodeText :: Decoder T.Text
decodeText = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case decodeStringAt# bs off of
           (# e | #) -> (# e | #)
           (# | t #) -> (# | (# i +# 1#, t #) #)

-- | Like 'decodeText', but always copies unescaped strings into a fresh
-- right-sized 'T.Text' so long-lived values (such as interned identifiers or
-- AST literals retained past 'Data.Talos.Stream.foldNdjsonFile') never pin a
-- large 'PaddedBuffer' batch in memory.
{-# INLINE decodeTextCopy #-}
decodeTextCopy :: Decoder T.Text
decodeTextCopy = T.copy <$> decodeText

-- | Compare the current JSON string value against a pre-encoded UTF-8
-- 'SBSI.ShortByteString' without allocating a 'T.Text' on the unescaped fast
-- path. Falls back to RFC 8259 unescaping (and validates escapes) when the
-- JSON string contains a backslash.
{-# INLINE decodeStringEqShort #-}
decodeStringEqShort :: SBSI.ShortByteString -> Decoder Bool
decodeStringEqShort (SBSI.SBS patBa#) =
  let !patLen# = sizeofByteArray# patBa#
  in Decoder $ \bs idxs n _ _ i ->
       if isTrue# (i >=# n)
         then (# UnexpectedEOF | #)
         else
           let !off = tokOff# idxs i
           in case decodeStringEq# bs off patBa# patLen# of
                (# e | #) -> (# e | #)
                (# | eq #) -> (# | (# i +# 1#, eq #) #)

-- | Compare the current JSON string value against a 'T.Text' target without
-- allocating a 'T.Text' per call on the unescaped fast path. Bind
-- @let !isCommit = decodeStringEq "commit"@ outside loops so UTF-8 encoding
-- happens once.
--
-- >>> decodeStream adjunction (atField "lodge" (atField "curtains" (decodeStringEq "red")))
-- Right True
{-# INLINE decodeStringEq #-}
decodeStringEq :: T.Text -> Decoder Bool
decodeStringEq target =
  let !patSbs = SBSI.toShort (TE.encodeUtf8 target)
  in decodeStringEqShort patSbs

-- | Raw pre-encoded UTF-8 'BS.ByteString' variant of 'decodeStringEq'.
{-# INLINE decodeStringEqUtf8 #-}
decodeStringEqUtf8 :: BS.ByteString -> Decoder Bool
decodeStringEqUtf8 target =
  let !patSbs = SBSI.toShort target
  in decodeStringEqShort patSbs

-- | Decode an RFC 8259 signed 64-bit integer.
--
-- >>> decodeStream adjunction (atField "order" decodeInt64)
-- Right 2
{-# INLINE decodeInt64 #-}
decodeInt64 :: Decoder Int64
decodeInt64 = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case parseInt64At# bs off of
           (# e | #)  -> (# e | #)
           (# | v# #) -> (# | (# i +# 1#, I64# v# #) #)

-- | Decode a machine 'Int'.
--
-- >>> decodeStream adjunction (atField "order" decodeInt)
-- Right 2
{-# INLINE decodeInt #-}
decodeInt :: Decoder Int
decodeInt = fromIntegral <$> decodeInt64

-- | Decode an RFC 8259 unsigned 64-bit integer.
{-# INLINE decodeWord64 #-}
decodeWord64 :: Decoder Word64
decodeWord64 = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case parseWord64At# bs off of
           (# e | #)  -> (# e | #)
           (# | v# #) -> (# | (# i +# 1#, W64# v# #) #)

-- | Decode an RFC 8259 arbitrary-precision signed 'Integer'.
{-# INLINE decodeInteger #-}
decodeInteger :: Decoder Integer
decodeInteger = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case parseIntegerAt# bs off of
           Left e  -> (# e | #)
           Right v -> (# | (# i +# 1#, v #) #)

-- | Decode an RFC 8259 IEEE-754 'Double'.
--
-- >>> decodeStream "5.5" decodeDouble
-- Right 5.5
{-# INLINE decodeDouble #-}
decodeDouble :: Decoder Double
decodeDouble = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case parseDoubleAt# bs off of
           (# e | #)  -> (# e | #)
           (# | d# #) -> (# | (# i +# 1#, D# d# #) #)

-- | Decode an exact RFC 8259 IEEE-754 'Float' (binary32) with no double-rounding.
{-# INLINE decodeFloat32 #-}
decodeFloat32 :: Decoder Float
decodeFloat32 = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case parseFloatAt# bs off of
           (# e | #)  -> (# e | #)
           (# | f# #) -> (# | (# i +# 1#, F# f# #) #)

-- | Decode an exact RFC 8259 JSON number into 'Sci.Scientific'.
{-# INLINE decodeScientific #-}
decodeScientific :: Decoder Sci.Scientific
decodeScientific = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in case parseScientificAt# bs off of
           Left e  -> (# e | #)
           Right v -> (# | (# i +# 1#, v #) #)

-- | Validate any RFC 8259 JSON value at the cursor without building an AST.
validateJsonValue :: Decoder ()
validateJsonValue = do
  ty <- peekType
  case ty of
    JNull   -> decodeNull
    JBool   -> () <$ decodeBool
    JNumber -> () <$ decodeScientific
    JString -> () <$ decodeText
    JArray  -> withArrayFold (\() -> validateJsonValue) ()
    JObject -> withObjectFields () (\_ () -> validateJsonValue)

-- | Capture the raw UTF-8 JSON bytes of the current value (scalar, string, array,
-- or object), validating RFC 8259 syntax and enforcing the max-depth budget so
-- the resulting 'RawJson' is guaranteed valid JSON.
--
-- >>> decodeStream adjunction (atField "lodge" decodeRawJson)
-- Right (RawJson {unRawJson = "{\"curtains\":\"red\",\"floor\":\"chevron\"}"})
decodeRawJson :: Decoder RawJson
decodeRawJson = Decoder $ \bs idxs n maxD remD i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !startOff = tokOff# idxs i
          !b0       = word2Int# (word8ToWord# (indexWord8Array# bs startOff))
      in case runDecoder# validateJsonValue bs idxs n maxD remD i of
           (# e | #) -> (# e | #)
           (# | (# iEnd, () #) #) ->
             let !endOff
                   | isTrue# (b0 ==# 0x7B#) || isTrue# (b0 ==# 0x5B#) =
                       tokOff# idxs (iEnd -# 1#) +# 1#
                   | isTrue# (b0 ==# 0x22#) =
                       let !(# kEnd, _ #) = scanStringEnd# bs (startOff +# 1#)
                       in kEnd +# 1#
                   | otherwise =
                       scanScalarEnd# bs startOff
             in (# | (# iEnd, RawJson (sliceBytes# bs startOff (endOff -# startOff)) #) #)
  where
    scanScalarEnd# bs p =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in if isJsonDelimiter# b then p else scanScalarEnd# bs (p +# 1#)

    sliceBytes# :: ByteArray# -> Int# -> Int# -> BS.ByteString
    sliceBytes# bs off# len# =
      unsafeDupablePerformIO $ BSI.create (I# len#) $ \(Ptr dst#) ->
        IO $ \s -> (# copyByteArrayToAddr# bs off# dst# len# s, () #)

-- | Fast non-validating variant of 'decodeRawJson': captures the raw slice via
-- 'skipValue' (enforcing exact bracket matching and max depth, but skipping
-- internal scalar/escape validation). Only use on trusted input.
decodeRawJsonUnchecked :: Decoder RawJson
decodeRawJsonUnchecked = Decoder $ \bs idxs n maxD remD i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !startOff = tokOff# idxs i
          !b0       = word2Int# (word8ToWord# (indexWord8Array# bs startOff))
      in if isTrue# (b0 ==# 0x7B#) || isTrue# (b0 ==# 0x5B#) -- '{' or '['
           then if isTrue# (remD <=# 0#)
                  then (# MaxDepthExceeded (I# maxD) | #)
                  else
                    let !initBit = if isTrue# (b0 ==# 0x7B#) then wordToWord64# 1## else wordToWord64# 0##
                    in case skipContainer# bs idxs n maxD remD (i +# 1#) 1# initBit [] of
                         (# e | #) -> (# e | #)
                         (# | iEnd #) ->
                           let !endOff = tokOff# idxs (iEnd -# 1#) +# 1#
                           in (# | (# iEnd, RawJson (sliceBytes# bs startOff (endOff -# startOff)) #) #)
           else if isTrue# (b0 ==# 0x22#) -- '"'
             then
               let !(# kEnd, _ #) = scanStringEnd# bs (startOff +# 1#)
                   !endOff        = kEnd +# 1#
               in (# | (# i +# 1#, RawJson (sliceBytes# bs startOff (endOff -# startOff)) #) #)
             else if isTrue# (b0 ==# 0x2C#) || isTrue# (b0 ==# 0x3A#)
                  || isTrue# (b0 ==# 0x5D#) || isTrue# (b0 ==# 0x7D#)
               then (# ExpectedType "JSON value" (I# startOff) | #)
               else
                 let !endOff = scanScalarEnd# bs startOff
                 in (# | (# i +# 1#, RawJson (sliceBytes# bs startOff (endOff -# startOff)) #) #)
  where
    scanScalarEnd# bs p =
      let !b = word2Int# (word8ToWord# (indexWord8Array# bs p))
      in if isJsonDelimiter# b then p else scanScalarEnd# bs (p +# 1#)

    sliceBytes# :: ByteArray# -> Int# -> Int# -> BS.ByteString
    sliceBytes# bs off# len# =
      unsafeDupablePerformIO $ BSI.create (I# len#) $ \(Ptr dst#) ->
        IO $ \s -> (# copyByteArrayToAddr# bs off# dst# len# s, () #)

-- | Decode an exact JSON boolean (@true@ or @false@ followed by a legal delimiter).
--
-- >>> decodeStream adjunction (atField "faithful" decodeBool)
-- Right True
{-# INLINE decodeBool #-}
decodeBool :: Decoder Bool
decodeBool = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
          !b0  = word2Int# (word8ToWord# (indexWord8Array# bs off))
      in case b0 of
           0x74# -> -- "true"
             if eqRawSliceAddr# bs off 4# "true"# 4#
                && isJsonDelimiter# (word2Int# (word8ToWord# (indexWord8Array# bs (off +# 4#))))
               then (# | (# i +# 1#, True #) #)
               else (# InvalidBool (I# off) | #)
           0x66# -> -- "false"
             if eqRawSliceAddr# bs off 5# "false"# 5#
                && isJsonDelimiter# (word2Int# (word8ToWord# (indexWord8Array# bs (off +# 5#))))
               then (# | (# i +# 1#, False #) #)
               else (# InvalidBool (I# off) | #)
           _ -> (# InvalidBool (I# off) | #)

-- | Decode an exact JSON @null@ token.
--
-- >>> decodeStream adjunction (atField "counit" decodeNull)
-- Right ()
{-# INLINE decodeNull #-}
decodeNull :: Decoder ()
decodeNull = Decoder $ \bs idxs n _ _ i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
      in if eqRawSliceAddr# bs off 4# "null"# 4#
            && isJsonDelimiter# (word2Int# (word8ToWord# (indexWord8Array# bs (off +# 4#))))
           then (# | (# i +# 1#, () #) #)
           else (# InvalidNull (I# off) | #)

-- | Decode a nullable JSON value: @null@ becomes 'Nothing', any other token
-- is delegated to the inner 'Decoder'.
--
-- >>> decodeStream adjunction (atField "counit" (decodeNullable decodeText))
-- Right Nothing
{-# INLINE decodeNullable #-}
decodeNullable :: Decoder a -> Decoder (Maybe a)
decodeNullable (Decoder d) = Decoder $ \bs idxs n maxD remD i ->
  if isTrue# (i >=# n)
    then (# UnexpectedEOF | #)
    else
      let !off = tokOff# idxs i
          !b0  = word2Int# (word8ToWord# (indexWord8Array# bs off))
      in if isTrue# (b0 ==# 0x6E#) -- 'n'
           then
             if eqRawSliceAddr# bs off 4# "null"# 4#
                && isJsonDelimiter# (word2Int# (word8ToWord# (indexWord8Array# bs (off +# 4#))))
               then (# | (# i +# 1#, Nothing #) #)
               else (# InvalidNull (I# off) | #)
           else case d bs idxs n maxD remD i of
                  (# e | #)           -> (# e | #)
                  (# | (# i', a #) #) -> (# | (# i', Just a #) #)

-- | Streaming zero-allocation left fold over a JSON array (analogous to @serde::de::SeqAccess@).
-- Enforces the remaining container depth budget.
--
-- >>> decodeStream adjunction (atField "morphisms" (withArrayFold (\acc -> (+ acc) <$> decodeInt) 0))
-- Right 6
{-# INLINE withArrayFold #-}
withArrayFold :: (b -> Decoder b) -> b -> Decoder b
withArrayFold step acc0 = Decoder $ \bs idxs n maxD remD i0 ->
  if isTrue# (i0 >=# n)
    then (# UnexpectedEOF | #)
    else
      let !b0 = tokByte# bs idxs i0
      in if isTrue# (b0 /=# 0x5B#) -- '['
           then (# ExpectedChar '[' (I# (tokOff# idxs i0)) | #)
           else if isTrue# (remD <=# 0#)
             then (# MaxDepthExceeded (I# maxD) | #)
             else
               let !i1    = i0 +# 1#
                   !remD' = remD -# 1#
               in if isTrue# (i1 >=# n)
                    then (# UnexpectedEOF | #)
                    else if isTrue# (tokByte# bs idxs i1 ==# 0x5D#) -- ']'
                      then (# | (# i1 +# 1#, acc0 #) #)
                      else go bs idxs n maxD remD' i1 0# acc0
  where
    go bs idxs n maxD remD' i idx# !acc =
      case runDecoder# (step acc) bs idxs n maxD remD' i of
        (# e | #)              -> (# prependPath (PathIndex (I# idx#)) e | #)
        (# | (# i1, !acc' #) #) ->
          if isTrue# (i1 >=# n)
            then (# UnexpectedEOF | #)
            else case tokByte# bs idxs i1 of
              0x2C# -> go bs idxs n maxD remD' (i1 +# 1#) (idx# +# 1#) acc' -- ','
              0x5D# -> (# | (# i1 +# 1#, acc' #) #)                          -- ']'
              _     -> (# ExpectedChar ']' (I# (tokOff# idxs i1)) | #)

-- | Cold-branch-only helper: attaches the current object key to a failing
-- field decoder without doing any key decoding on the happy path.
-- Avoids double-naming 'UnknownField' and 'DuplicateKey' at the same object level.
{-# NOINLINE prependRawKey #-}
prependRawKey :: RawKey -> JsonError -> JsonError
prependRawKey _  e@(MaxDepthExceeded _) = e
prependRawKey _  e@(UnknownField _)     = e
prependRawKey _  e@(DuplicateKey _ _)   = e
prependRawKey rk e =
  case rawKeyToText rk of
    Right k -> prependPath (PathKey k) e
    Left _  -> e

-- | On-Demand single-element array extractor: skips elements @0 .. targetIdx - 1@
-- via 'skipValue', decodes element @targetIdx@, and skips all remaining elements
-- to the closing @]@. Fails with 'IndexOutOfBounds' if @targetIdx@ is negative
-- or exceeds the array length.
--
-- >>> decodeStream adjunction (atField "morphisms" (atIndex 2 decodeInt))
-- Right 3
{-# INLINE atIndex #-}
atIndex :: Int -> Decoder a -> Decoder a
atIndex targetIdx elemDec
  | targetIdx < 0 = failDecoder (IndexOutOfBounds targetIdx 0)
  | otherwise = do
      (!len, mRes) <- withArrayFold step (0 :: Int, Nothing)
      case mRes of
        Just a  -> pure a
        Nothing -> failDecoder (IndexOutOfBounds targetIdx len)
  where
    step (!idx, mAcc)
      | idx == targetIdx = (\ !a -> (idx + 1, Just a)) <$> elemDec
      | otherwise        = skipValue >> pure (idx + 1, mAcc)

-- | Validate an escaped object key string (cold path, only invoked when
-- @kHasEsc /= 0@) so malformed escapes or lone surrogates in skipped keys
-- always fail with 'InvalidString'.
{-# NOINLINE validateEscapedKey# #-}
validateEscapedKey# :: ByteArray# -> Int# -> Maybe JsonError
validateEscapedKey# bs kOff =
  case decodeStringAt# bs kOff of
    (# e | #) -> Just e
    (# | _ #) -> Nothing

-- | Streaming single-pass object visitor (analogous to @serde::de::MapAccess@).
-- Passes each key as a zero-copy 'RawKey' along with the current strict accumulator;
-- the callback either decodes the field value or calls 'skipValue'.
-- Enforces the remaining container depth budget and calls @finish@ at @}@.
{-# INLINE withObject #-}
withObject
  :: b
  -> (RawKey -> b -> Decoder b)
  -> (b -> Either JsonError a)
  -> Decoder a
withObject acc0 onField finish = Decoder $ \bs idxs n maxD remD i0 ->
  if isTrue# (i0 >=# n)
    then (# UnexpectedEOF | #)
    else
      let !b0 = tokByte# bs idxs i0
      in if isTrue# (b0 /=# 0x7B#) -- '{'
           then (# ExpectedChar '{' (I# (tokOff# idxs i0)) | #)
           else if isTrue# (remD <=# 0#)
             then (# MaxDepthExceeded (I# maxD) | #)
             else
               let !i1    = i0 +# 1#
                   !remD' = remD -# 1#
               in if isTrue# (i1 >=# n)
                    then (# UnexpectedEOF | #)
                    else if isTrue# (tokByte# bs idxs i1 ==# 0x7D#) -- '}'
                      then case finish acc0 of
                             Left e  -> (# e | #)
                             Right a -> (# | (# i1 +# 1#, a #) #)
                      else go bs idxs n maxD remD' i1 acc0
  where
    go bs idxs n maxD remD' i !acc =
      if isTrue# (i +# 1# >=# n)
        then (# UnexpectedEOF | #)
        else
          let !kOff = tokOff# idxs i
              !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
          in if isTrue# (kb /=# 0x22#) -- '"'
               then (# ExpectedChar '"' (I# kOff) | #)
               else
                 let !kStart = kOff +# 1#
                     !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                     !kLen = kEnd -# kStart
                     !colonIdx = i +# 1#
                 in if isTrue# (kHasEsc /=# 0#)
                      then case validateEscapedKey# bs kOff of
                             Just e  -> (# e | #)
                             Nothing -> contKey bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx acc
                      else contKey bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx acc

    {-# INLINE contKey #-}
    contKey bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx !acc =
      if isTrue# (tokByte# bs idxs colonIdx /=# 0x3A#) -- ':'
        then (# ExpectedChar ':' (I# (tokOff# idxs colonIdx)) | #)
        else
          let !rawKey = RawKey bs kOff kStart kLen kHasEsc
          in case runDecoder# (onField rawKey acc) bs idxs n maxD remD' (colonIdx +# 1#) of
               (# e | #)                 -> (# prependRawKey rawKey e | #)
               (# | (# iNext, !acc' #) #) ->
                 if isTrue# (iNext >=# n)
                   then (# UnexpectedEOF | #)
                   else case tokByte# bs idxs iNext of
                     0x2C# -> go bs idxs n maxD remD' (iNext +# 1#) acc' -- ','
                     0x7D# -> case finish acc' of                         -- '}'
                                Left e  -> (# e | #)
                                Right a -> (# | (# iNext +# 1#, a #) #)
                     _     -> (# ExpectedChar '}' (I# (tokOff# idxs iNext)) | #)

-- | Non-inlined 'withObject' for very wide records (>16 fields), preventing GHC's
-- @-O2@ worker-wrapper pass from exploding large nested tuple accumulators during compilation.
{-# NOINLINE withObjectBoxed #-}
withObjectBoxed
  :: b
  -> (RawKey -> b -> Decoder b)
  -> (b -> Either JsonError a)
  -> Decoder a
withObjectBoxed = withObject

-- | Sound, @State#@--threaded scoped variant of 'withObject' where a per-object
-- mutable handle @b@ (e.g. a fresh 'SmallMutableArray#' that never escapes) is
-- allocated once on @{@, mutated in-place along a single linear @State# RealWorld@
-- token, and finalized before returning.
{-# INLINE withObjectScoped #-}
withObjectScoped
  :: (State# RealWorld -> (# State# RealWorld, b #))
  -> (RawKey -> b -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, (# JsonError | Int# #) #))
  -> (b -> State# RealWorld -> (# State# RealWorld, (# JsonError | a #) #))
  -> Decoder a
withObjectScoped mkInit onField finish = Decoder $ \bs idxs n maxD remD i0 ->
  if isTrue# (i0 >=# n)
    then (# UnexpectedEOF | #)
    else
      let !b0 = tokByte# bs idxs i0
      in if isTrue# (b0 /=# 0x7B#) -- '{'
           then (# ExpectedChar '{' (I# (tokOff# idxs i0)) | #)
           else if isTrue# (remD <=# 0#)
             then (# MaxDepthExceeded (I# maxD) | #)
             else
               let !i1    = i0 +# 1#
                   !remD' = remD -# 1#
               in if isTrue# (i1 >=# n)
                    then (# UnexpectedEOF | #)
                    else runRW# $ \s0 ->
                      case mkInit s0 of
                        (# s1, !acc0 #) ->
                          if isTrue# (tokByte# bs idxs i1 ==# 0x7D#) -- '}'
                            then case finish acc0 s1 of
                                   (# _, (# e | #) #) -> (# e | #)
                                   (# _, (# | a #) #) -> (# | (# i1 +# 1#, a #) #)
                            else go bs idxs n maxD remD' i1 acc0 s1
  where
    go bs idxs n maxD remD' i !acc s =
      if isTrue# (i +# 1# >=# n)
        then (# UnexpectedEOF | #)
        else
          let !kOff = tokOff# idxs i
              !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
          in if isTrue# (kb /=# 0x22#) -- '"'
               then (# ExpectedChar '"' (I# kOff) | #)
               else
                 let !kStart = kOff +# 1#
                     !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                     !kLen = kEnd -# kStart
                     !colonIdx = i +# 1#
                 in if isTrue# (kHasEsc /=# 0#)
                      then case validateEscapedKey# bs kOff of
                             Just e  -> (# e | #)
                             Nothing -> contKey bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx acc s
                      else contKey bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx acc s

    {-# INLINE contKey #-}
    contKey bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx !acc s =
      if isTrue# (tokByte# bs idxs colonIdx /=# 0x3A#) -- ':'
        then (# ExpectedChar ':' (I# (tokOff# idxs colonIdx)) | #)
        else
          let !rawKey = RawKey bs kOff kStart kLen kHasEsc
          in case onField rawKey acc bs idxs n maxD remD' (colonIdx +# 1#) s of
               (# _, (# e | #) #) -> (# prependRawKey rawKey e | #)
               (# s', (# | iNext #) #) ->
                 if isTrue# (iNext >=# n)
                   then (# UnexpectedEOF | #)
                   else case tokByte# bs idxs iNext of
                     0x2C# -> go bs idxs n maxD remD' (iNext +# 1#) acc s' -- ','
                     0x7D# -> case finish acc s' of                         -- '}'
                                (# _, (# e | #) #) -> (# e | #)
                                (# _, (# | a #) #) -> (# | (# iNext +# 1#, a #) #)
                     _     -> (# ExpectedChar '}' (I# (tokOff# idxs iNext)) | #)

-- | Variant of 'withObject' when the accumulator is already the final result.
--
-- >>> decodeStream adjunction (atField "lodge" (withObjectFields [] (\k acc -> do v <- decodeText; pure ((rawKeyToText k, v) : acc))))
-- Right [(Right "floor","chevron"),(Right "curtains","red")]
{-# INLINE withObjectFields #-}
withObjectFields :: b -> (RawKey -> b -> Decoder b) -> Decoder b
withObjectFields acc0 onField = withObject acc0 onField Right

-- | Strict variant of 'withObject' that rejects any duplicate JSON object key
-- (decoded or skipped) with 'DuplicateKey'. Useful for custom 'Data.Map.Map' /
-- 'Data.HashMap.Strict.HashMap' or security-sensitive object decoders.
--
-- >>> decodeStream "{\"owls\":1,\"owls\":2}" (withObjectUnique () (\_ () -> skipValue) Right)
-- Left (DuplicateKey "owls" 10)
withObjectUnique
  :: b
  -> (T.Text -> b -> Decoder b)
  -> (b -> Either JsonError a)
  -> Decoder a
withObjectUnique acc0 onField finish =
  withObject (Set.empty, acc0)
    (\rk (!seen, !acc) ->
      case rawKeyToText rk of
        Left err -> failDecoder err
        Right kt
          | Set.member kt seen -> failDecoder (DuplicateKey kt (rawKeyOffset rk))
          | otherwise          -> (\ !acc' -> (Set.insert kt seen, acc')) <$> onField kt acc)
    (\(_, acc) -> finish acc)

-- | Decode a single-entry JSON object @{"key": value}@ in one pass with zero
-- cursor rewind (used for Serde externally-tagged sum types).
-- Rejects empty objects @{}@ and objects containing more than one key.
{-# INLINE withObjectSingle #-}
withObjectSingle :: (RawKey -> Decoder a) -> Decoder a
withObjectSingle onKey = Decoder $ \bs idxs n maxD remD i0 ->
  if isTrue# (i0 >=# n)
    then (# UnexpectedEOF | #)
    else
      let !b0 = tokByte# bs idxs i0
      in if isTrue# (b0 /=# 0x7B#) -- '{'
           then (# ExpectedChar '{' (I# (tokOff# idxs i0)) | #)
           else if isTrue# (remD <=# 0#)
             then (# MaxDepthExceeded (I# maxD) | #)
             else
               let !i1    = i0 +# 1#
                   !remD' = remD -# 1#
               in if isTrue# (i1 +# 1# >=# n)
                    then (# UnexpectedEOF | #)
                    else
                      let !kOff = tokOff# idxs i1
                          !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
                      in if isTrue# (kb /=# 0x22#) -- '"'
                           then (# ExpectedChar '"' (I# kOff) | #)
                           else
                             let !kStart = kOff +# 1#
                                 !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                                 !kLen = kEnd -# kStart
                                 !colonIdx = i1 +# 1#
                             in if isTrue# (kHasEsc /=# 0#)
                                  then case validateEscapedKey# bs kOff of
                                         Just e  -> (# e | #)
                                         Nothing -> contSingle bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx
                                  else contSingle bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx
  where
    {-# INLINE contSingle #-}
    contSingle bs idxs n maxD remD' kOff kStart kLen kHasEsc colonIdx =
      if isTrue# (tokByte# bs idxs colonIdx /=# 0x3A#) -- ':'
        then (# ExpectedChar ':' (I# (tokOff# idxs colonIdx)) | #)
        else
          let !rawKey = RawKey bs kOff kStart kLen kHasEsc
          in case runDecoder# (onKey rawKey) bs idxs n maxD remD' (colonIdx +# 1#) of
               (# e | #)              -> (# prependRawKey rawKey e | #)
               (# | (# iNext, a #) #) ->
                 if isTrue# (iNext >=# n)
                   then (# UnexpectedEOF | #)
                   else if isTrue# (tokByte# bs idxs iNext ==# 0x7D#) -- '}'
                     then (# | (# iNext +# 1#, a #) #)
                     else (# ExpectedChar '}' (I# (tokOff# idxs iNext)) | #)

-- | Sequential fixed-arity array decoder (for tuples, positional constructors,
-- and 'Data.Talos.Options.TwoElemArray' sum encodings).
-- Threads unboxed @maxDepth#@, @remDepth#@, and element index in registers.
newtype ArraySeq a = ArraySeq
  { runArraySeq#
      :: ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Int#
      -> (# JsonError | (# Int#, Int#, a #) #)
  }

instance Functor ArraySeq where
  {-# INLINE fmap #-}
  fmap f (ArraySeq g) = ArraySeq $ \bs idxs n maxD remD i first ->
    case g bs idxs n maxD remD i first of
      (# e | #)               -> (# e | #)
      (# | (# i', f', a #) #) -> (# | (# i', f', f a #) #)

instance Applicative ArraySeq where
  {-# INLINE pure #-}
  pure a = ArraySeq $ \_ _ _ _ _ i first -> (# | (# i, first, a #) #)
  {-# INLINE (<*>) #-}
  ArraySeq mf <*> ArraySeq ma = ArraySeq $ \bs idxs n maxD remD i first ->
    case mf bs idxs n maxD remD i first of
      (# e | #)               -> (# e | #)
      (# | (# i1, f1, f #) #) ->
        case ma bs idxs n maxD remD i1 f1 of
          (# e | #)               -> (# e | #)
          (# | (# i2, f2, a #) #) -> (# | (# i2, f2, f a #) #)

instance Monad ArraySeq where
  {-# INLINE (>>=) #-}
  ArraySeq ma >>= k = ArraySeq $ \bs idxs n maxD remD i first ->
    case ma bs idxs n maxD remD i first of
      (# e | #)               -> (# e | #)
      (# | (# i1, f1, a #) #) -> runArraySeq# (k a) bs idxs n maxD remD i1 f1

-- | Decode the next positional element inside a 'runArraySeq' block,
-- verifying the separating comma before every element after the first.
{-# INLINE arrayElem #-}
arrayElem :: Decoder a -> ArraySeq a
arrayElem (Decoder d) = ArraySeq $ \bs idxs n maxD remD i idx# ->
  if isTrue# (idx# ==# 0#)
    then
      case d bs idxs n maxD remD i of
        (# e | #)           -> (# prependPath (PathIndex 0) e | #)
        (# | (# i', a #) #) -> (# | (# i', 1#, a #) #)
    else
      if isTrue# (i >=# n)
        then (# UnexpectedEOF | #)
        else if isTrue# (tokByte# bs idxs i /=# 0x2C#) -- ','
          then (# ExpectedChar ',' (I# (tokOff# idxs i)) | #)
          else
            case d bs idxs n maxD remD (i +# 1#) of
              (# e | #)           -> (# prependPath (PathIndex (I# idx#)) e | #)
              (# | (# i', a #) #) -> (# | (# i', idx# +# 1#, a #) #)

-- | Run a sequential fixed-arity 'ArraySeq' over a JSON array @[e0, e1, ...]@,
-- verifying opening @[@, exact closing @]@, and remaining container depth.
--
-- >>> decodeStream "[\"Kan\", 1958, true]" (runArraySeq ((,,) <$> arrayElem decodeText <*> arrayElem decodeInt <*> arrayElem decodeBool))
-- Right ("Kan",1958,True)
{-# INLINE runArraySeq #-}
runArraySeq :: ArraySeq a -> Decoder a
runArraySeq (ArraySeq body) = Decoder $ \bs idxs n maxD remD i0 ->
  if isTrue# (i0 >=# n)
    then (# UnexpectedEOF | #)
    else if isTrue# (tokByte# bs idxs i0 /=# 0x5B#) -- '['
      then (# ExpectedChar '[' (I# (tokOff# idxs i0)) | #)
      else if isTrue# (remD <=# 0#)
        then (# MaxDepthExceeded (I# maxD) | #)
        else
          case body bs idxs n maxD (remD -# 1#) (i0 +# 1#) 0# of
            (# e | #)                 -> (# e | #)
            (# | (# iEnd, _, a #) #) ->
              if isTrue# (iEnd >=# n)
                then (# UnexpectedEOF | #)
                else if isTrue# (tokByte# bs idxs iEnd ==# 0x5D#) -- ']'
                  then (# | (# iEnd +# 1#, a #) #)
                  else (# ExpectedChar ']' (I# (tokOff# idxs iEnd)) | #)

-- | On-Demand single-field extractor using a 'SBSI.ShortByteString' key
-- (zero 'ForeignPtr' overhead, compared via @compareByteArrays#@).
{-# INLINE atFieldShort #-}
atFieldShort :: SBSI.ShortByteString -> Decoder a -> Decoder a
atFieldShort !keySbs valDec =
  withObject Nothing
    (\k acc ->
      if eqKeyShort keySbs k
        then (\ !a -> Just a) <$> valDec
        else skipValue >> pure acc)
    (\case
      Just a  -> Right a
      Nothing -> Left (MissingField (TE.decodeUtf8With (\_ _ -> Just '\xFFFD') (SBSI.fromShort keySbs))))

-- | Optional variant of 'atFieldShort': returns 'Nothing' when the key is
-- absent or has value @null@; otherwise decodes the value.
{-# INLINE atFieldOptShort #-}
atFieldOptShort :: SBSI.ShortByteString -> Decoder a -> Decoder (Maybe a)
atFieldOptShort !keySbs valDec =
  withObject Nothing
    (\k acc ->
      if eqKeyShort keySbs k
        then decodeNullable valDec
        else skipValue >> pure acc)
    Right

-- | On-Demand single-field extractor: decodes the named field from a JSON object
-- and skips all other fields without parsing them. Takes 'T.Text' so non-ASCII
-- keys (e.g. @"café"@) are always UTF-8 encoded safely under @OverloadedStrings@.
--
-- >>> decodeStream adjunction (atField "lodge" (atField "curtains" decodeText))
-- Right "red"
{-# INLINE atField #-}
atField :: T.Text -> Decoder a -> Decoder a
atField key valDec =
  let !keySbs = SBSI.toShort (TE.encodeUtf8 key)
  in atFieldShort keySbs valDec

-- | Raw pre-encoded UTF-8 'BS.ByteString' variant of 'atField'.
{-# INLINE atFieldUtf8 #-}
atFieldUtf8 :: BS.ByteString -> Decoder a -> Decoder a
atFieldUtf8 key valDec =
  let !keySbs = SBSI.toShort key
  in atFieldShort keySbs valDec
