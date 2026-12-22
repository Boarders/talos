{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | /Internal module — exported for power users (e.g. for @DerivingVia@), not covered by PVP stability guarantees./
--
-- Shared compiled-trie, unboxed slot-buffer, and fast brace-skipping internals
-- backing both "Data.Talos.Query" ('ObjectQuery') and "Data.Talos.Ndjson"
-- ('Data.Talos.Ndjson.NdjsonQuery').
module Data.Talos.Internal.Query
  ( MissingSentinel(..)
  , missingSentinel
  , isMissingSlot
  , SlotSpec(..)
  , ObjectQuery(..)
  , SlotBuf(..)
  , qTokOff#
  , qTokByte#
  , qPrependKey
  , bit64#
  , fullMask64#
  , skipObjectRest#
  ) where

import Data.Talos.Error (JsonError(..), PathSegment(..), prependPath)
import Data.Talos.Internal.String (decodeStringAt#)
import Data.Talos.OnDemand (Decoder(..), RawKey(..))
import qualified Data.Text as T
import GHC.Exts
  ( Any, ByteArray#, Int(..), Int#, RealWorld, SmallArray#, SmallMutableArray#
  , Word64#, indexWord32Array#, indexWord8Array#, isTrue#
  , reallyUnsafePtrEquality#, subWord64#, uncheckedShiftL64#, word2Int#
  , word32ToWord#, word8ToWord#, wordToWord64#, (+#), (-#), (==#), (>=#)
  )
import Unsafe.Coerce (unsafeCoerce)

data MissingSentinel = MissingSentinel

{-# NOINLINE missingSentinel #-}
missingSentinel :: Any
missingSentinel = unsafeCoerce MissingSentinel

{-# INLINE isMissingSlot #-}
isMissingSlot :: Any -> Bool
isMissingSlot x = isTrue# (reallyUnsafePtrEquality# x missingSentinel)

-- | Internal specification of one projected slot in an 'ObjectQuery'.
data SlotSpec = SlotSpec
  { ssPath     :: ![T.Text]
  , ssOptional :: !Bool
  , ssDecoder  :: !(Decoder Any)
  }

-- | An Applicative query describing a set of (possibly deeply nested) JSON
-- object fields to extract into a Haskell value @a@ in a single On-Demand pass.
--
-- Shared path prefixes (such as @["user", "id"]@ and @["user", "screen_name"]@)
-- are automatically merged into a single prefix trie when 'Data.Talos.Query.runObjectQuery'
-- or 'Data.Talos.Query.runObjectQueryEarly' is called, so each nested object is
-- visited only once and all unrequested subtrees are skipped.
data ObjectQuery a = ObjectQuery
  { oqSlotCount :: !Int
  , oqSlotSpecs :: !([SlotSpec] -> [SlotSpec])
  , oqReadSlots :: !(Int# -> SmallArray# Any -> (# JsonError | a #))
  }

instance Functor ObjectQuery where
  {-# INLINE fmap #-}
  fmap f (ObjectQuery n s r) =
    ObjectQuery n s $ \off# arr# ->
      case r off# arr# of
        (# e | #) -> (# e | #)
        (# | a #) -> (# | f a #)

instance Applicative ObjectQuery where
  {-# INLINE pure #-}
  pure a = ObjectQuery 0 id (\_ _ -> (# | a #))
  {-# INLINE (<*>) #-}
  ObjectQuery n1@(I# n1#) s1 r1 <*> ObjectQuery n2 s2 r2 =
    ObjectQuery (n1 + n2) (s1 . s2) $ \off# arr# ->
      case r1 off# arr# of
        (# e | #) -> (# e | #)
        (# | f #) -> case r2 (off# +# n1#) arr# of
          (# e | #) -> (# e | #)
          (# | a #) -> (# | f a #)

-- | Scoped per-object mutable slot buffer. Allocated fresh on entry, mutated
-- in-place along a single linear @State# RealWorld@ token, and frozen in-place
-- when the object finishes.
data SlotBuf = SlotBuf (SmallMutableArray# RealWorld Any)

{-# INLINE qTokOff# #-}
qTokOff# :: ByteArray# -> Int# -> Int#
qTokOff# idxs i = word2Int# (word32ToWord# (indexWord32Array# idxs i))

{-# INLINE qTokByte# #-}
qTokByte# :: ByteArray# -> ByteArray# -> Int# -> Int#
qTokByte# bs idxs i = word2Int# (word8ToWord# (indexWord8Array# bs (qTokOff# idxs i)))

{-# NOINLINE qPrependKey #-}
qPrependKey :: RawKey -> JsonError -> JsonError
qPrependKey _  e@(MaxDepthExceeded _) = e
qPrependKey _  e@(UnknownField _)     = e
qPrependKey _  e@(DuplicateKey _ _)   = e
qPrependKey (RawKey bs kOff _ _ _) e =
  case decodeStringAt# bs kOff of
    (# | k #) -> prependPath (PathKey k) e
    (# _ | #) -> e

-- | Single-bit 'Word64#' mask @1 << idx#@ (valid for @0 <= idx# < 64@).
{-# INLINE bit64# #-}
bit64# :: Int# -> Word64#
bit64# idx# = uncheckedShiftL64# (wordToWord64# 1##) idx#

-- | Bitmask with the lowest @n#@ bits set (valid for @1 <= n# <= 64@).
{-# INLINE fullMask64# #-}
fullMask64# :: Int# -> Word64#
fullMask64# n#
  | isTrue# (n# ==# 64#) = wordToWord64# 0xFFFFFFFFFFFFFFFF##
  | otherwise            = subWord64# (uncheckedShiftL64# (wordToWord64# 1##) n#) (wordToWord64# 1##)

-- | Tight unboxed brace-depth skip from the separator token immediately after a
-- matched value (@,@ or @}@) to the token immediately after the enclosing
-- object's closing @}@.
--
-- Used by opt-in early-exit object queries ('Data.Talos.Query.runObjectQueryEarly'
-- and nested objects in "Data.Talos.Ndjson") to skip remaining unvisited fields
-- without scanning string keys or parsing skipped values.
{-# INLINE skipObjectRest# #-}
skipObjectRest# :: ByteArray# -> ByteArray# -> Int# -> Int# -> (# JsonError | Int# #)
skipObjectRest# bs idxs n i0 =
  if isTrue# (i0 >=# n)
    then (# UnexpectedEOF | #)
    else case qTokByte# bs idxs i0 of
      0x7D# -> (# | i0 +# 1# #) -- '}'
      0x2C# -> go (i0 +# 1#) 1# -- ','
      _     -> (# ExpectedChar '}' (I# (qTokOff# idxs i0)) | #)
  where
    go i d
      | isTrue# (i >=# n) = (# UnexpectedEOF | #)
      | otherwise =
          case qTokByte# bs idxs i of
            0x7B# -> go (i +# 1#) (d +# 1#) -- '{'
            0x7D# ->
              if isTrue# (d ==# 1#)
                then (# | i +# 1# #)
                else go (i +# 1#) (d -# 1#)
            _ -> go (i +# 1#) d
