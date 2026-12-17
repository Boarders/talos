{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Declarative On-Demand field & path projection layer built strictly on top
-- of 'Data.Talos.OnDemand' (zero @Internal.*@ imports, zero intermediate DOM).
--
-- Provides two complementary ergonomics layers:
--
-- 1. **Type-level path newtypes** ('At', 'AtOpt', 'AtPath', 'AtIndex'):
--    zero-overhead compile-time projections that compose directly inside
--    @deriving FromJson via (Generically a)@ records without dummy wrapper types:
--
--    @
--    data TopTweet = TopTweet
--      { retweet_count :: !Int64
--      , user          :: !(At "screen_name" Text)
--      , text          :: !Text
--      } deriving stock (Generic)
--        deriving FromJson via (Generically TopTweet)
--    @
--
-- 2. **Applicative 'ObjectQuery'** ('runObjectQuery', 'field', 'fieldOpt',
--    'fieldDefault', 'nested', 'fieldPath', 'fieldOptPath'):
--    compiles all requested paths ONCE into a merged single-pass key trie so
--    even multiple fields under the same nested object (e.g. @user.id@ and
--    @user.screen_name@) are extracted into a flat Haskell record in ONE pass:
--
--    @
--    userTweetDecoder :: Decoder UserTweet
--    userTweetDecoder = runObjectQuery $
--      UserTweet
--        \<$\> fieldPath ["user", "id"]
--        \<*\> fieldPath ["user", "screen_name"]
--        \<*\> field "retweet_count"
--        \<*\> field "text"
--    @
module Data.Talos.Query
  ( -- * Type-level zero-overhead path projections
    At(..)
  , AtOpt(..)
  , AtPath(..)
  , FromJsonPath(..)
  , AtIndex(..)
    -- * Applicative single-pass multi-field ObjectQuery DSL
  , ObjectQuery
  , runObjectQuery
    -- ** Required & optional fields (using FromJson)
  , field
  , fieldOpt
  , fieldDefault
  , fieldPath
  , fieldOptPath
  , fieldDefaultPath
    -- ** Custom-decoder fields
  , fieldWith
  , fieldOptWith
  , fieldDefaultWith
  , fieldPathWith
  , fieldOptPathWith
  , fieldDefaultPathWith
    -- ** Nested object scoping
  , nested
  ) where

import qualified Data.ByteString.Short as SBS
import Data.List (foldl')
import Data.Proxy (Proxy(..))
import Data.Talos.Decode (FromJson(..))
import Data.Talos.Encode (ToJson(..), fieldPairEncoding, char7Encoding)
import Data.Talos.Error (JsonError(..))
import Data.Talos.OnDemand
  ( Decoder, JsonType(..), RawKey, atFieldOptShort, atFieldShort, atIndex, decodeNullable
  , eqKeyShort, lookAhead, peekType, skipValue, withObjectFields, withObjectScoped
  )
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Exts
  ( Any, Int(..), Int#, RealWorld, SmallArray#, SmallMutableArray#, State#
  , indexSmallArray#, isTrue#, newSmallArray#, reallyUnsafePtrEquality#, runRW#
  , unsafeFreezeSmallArray#, writeSmallArray#, (+#)
  )
import GHC.Generics (Generic)
import GHC.TypeLits (KnownNat, KnownSymbol, Nat, Symbol, natVal, symbolVal)
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Type-level zero-overhead path projections (At, AtOpt, AtPath, AtIndex)
--------------------------------------------------------------------------------

-- | Extract a required nested JSON object field named @key@ directly into @a@
-- with zero intermediate wrapper types and zero runtime overhead.
--
-- Inside a @Generically@ record, a field @user :: !(At "screen_name" Text)@
-- matches JSON key @"user"@, descends into it, extracts @"screen_name"@, and
-- skips every other field in @"user"@.
newtype At (key :: Symbol) a = At { unAt :: a }
  deriving stock (Show, Eq, Ord, Functor, Generic)

instance (KnownSymbol key, FromJson a) => FromJson (At key a) where
  {-# INLINE decodeJson #-}
  decodeJson =
    let !kSbs = SBS.toShort (TE.encodeUtf8 (T.pack (symbolVal (Proxy @key))))
    in At <$> atFieldShort kSbs decodeJson

instance (KnownSymbol key, ToJson a) => ToJson (At key a) where
  {-# INLINE toEncoding #-}
  toEncoding (At a) =
    let !kTxt = T.pack (symbolVal (Proxy @key))
    in char7Encoding '{' <> fieldPairEncoding kTxt (toEncoding a) <> char7Encoding '}'

-- | Extract an optional nested JSON object field named @key@: yields
-- @AtOpt Nothing@ if @key@ is absent or @null@ inside the object.
newtype AtOpt (key :: Symbol) a = AtOpt { unAtOpt :: Maybe a }
  deriving stock (Show, Eq, Ord, Functor, Generic)

instance (KnownSymbol key, FromJson a) => FromJson (AtOpt key a) where
  {-# INLINE decodeJson #-}
  decodeJson =
    let !kSbs = SBS.toShort (TE.encodeUtf8 (T.pack (symbolVal (Proxy @key))))
    in AtOpt <$> atFieldOptShort kSbs decodeJson

-- | Type-level witness for descending a static sequence of JSON object keys.
class FromJsonPath (path :: [Symbol]) where
  decodeAtPath :: Decoder a -> Decoder a

instance FromJsonPath '[] where
  {-# INLINE decodeAtPath #-}
  decodeAtPath = id

instance (KnownSymbol k, FromJsonPath ks) => FromJsonPath (k ': ks) where
  {-# INLINE decodeAtPath #-}
  decodeAtPath inner =
    let !kSbs = SBS.toShort (TE.encodeUtf8 (T.pack (symbolVal (Proxy @k))))
    in atFieldShort kSbs (decodeAtPath @ks inner)

-- | Extract a value from an arbitrary compile-time nested object key path, e.g.
-- @AtPath '["user", "profile", "screen_name"] Text@.
newtype AtPath (path :: [Symbol]) a = AtPath { unAtPath :: a }
  deriving stock (Show, Eq, Ord, Functor, Generic)

instance (FromJsonPath path, FromJson a) => FromJson (AtPath path a) where
  {-# INLINE decodeJson #-}
  decodeJson = AtPath <$> decodeAtPath @path decodeJson

-- | Extract a single element at compile-time array index @idx@, skipping all
-- other array elements without decoding them.
newtype AtIndex (idx :: Nat) a = AtIndex { unAtIndex :: a }
  deriving stock (Show, Eq, Ord, Functor, Generic)

instance (KnownNat idx, FromJson a) => FromJson (AtIndex idx a) where
  {-# INLINE decodeJson #-}
  decodeJson =
    let !ix = fromIntegral (natVal (Proxy @idx))
    in AtIndex <$> atIndex ix decodeJson

--------------------------------------------------------------------------------
-- 2. Applicative single-pass multi-field ObjectQuery DSL
--------------------------------------------------------------------------------

data MissingSentinel = MissingSentinel

{-# NOINLINE missingSentinel #-}
missingSentinel :: Any
missingSentinel = unsafeCoerce MissingSentinel

{-# INLINE isMissingSlot #-}
isMissingSlot :: Any -> Bool
isMissingSlot x = isTrue# (reallyUnsafePtrEquality# x missingSentinel)

data SlotSpec = SlotSpec ![T.Text] !Bool !(Decoder Any)

-- | An Applicative query describing a set of (possibly deeply nested) JSON
-- object fields to extract into a Haskell value @a@ in a single On-Demand pass.
--
-- Shared path prefixes (such as @["user", "id"]@ and @["user", "screen_name"]@)
-- are automatically merged into a single prefix trie when 'runObjectQuery' is
-- called, so each nested object is visited only once and all unrequested
-- subtrees are skipped via 'skipValue'.
data ObjectQuery a = ObjectQuery
  !Int
  !([SlotSpec] -> [SlotSpec])
  !(Int# -> SmallArray# Any -> (# JsonError | a #))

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

-- | Extract a required field using its 'FromJson' instance.
{-# INLINE field #-}
field :: FromJson a => T.Text -> ObjectQuery a
field k = fieldWith k decodeJson

-- | Extract an optional field (absent or @null@ -> 'Nothing') using 'FromJson'.
{-# INLINE fieldOpt #-}
fieldOpt :: FromJson a => T.Text -> ObjectQuery (Maybe a)
fieldOpt k = fieldOptWith k decodeJson

-- | Extract an optional field with a default value when absent or @null@.
{-# INLINE fieldDefault #-}
fieldDefault :: FromJson a => T.Text -> a -> ObjectQuery a
fieldDefault k def = fieldDefaultWith k def decodeJson

-- | Extract a required field at a nested key path (e.g. @["user", "screen_name"]@).
{-# INLINE fieldPath #-}
fieldPath :: FromJson a => [T.Text] -> ObjectQuery a
fieldPath ks = fieldPathWith ks decodeJson

-- | Extract an optional field at a nested key path.
{-# INLINE fieldOptPath #-}
fieldOptPath :: FromJson a => [T.Text] -> ObjectQuery (Maybe a)
fieldOptPath ks = fieldOptPathWith ks decodeJson

-- | Extract a nested field with a fallback default when absent or @null@.
{-# INLINE fieldDefaultPath #-}
fieldDefaultPath :: FromJson a => [T.Text] -> a -> ObjectQuery a
fieldDefaultPath ks def = fieldDefaultPathWith ks def decodeJson

-- | Extract a required field using a custom 'Decoder'.
{-# INLINE fieldWith #-}
fieldWith :: T.Text -> Decoder a -> ObjectQuery a
fieldWith k = fieldPathWith [k]

-- | Extract an optional field (absent or @null@ -> 'Nothing') using a custom 'Decoder'.
{-# INLINE fieldOptWith #-}
fieldOptWith :: T.Text -> Decoder a -> ObjectQuery (Maybe a)
fieldOptWith k = fieldOptPathWith [k]

-- | Extract an optional field with a fallback default using a custom 'Decoder'.
{-# INLINE fieldDefaultWith #-}
fieldDefaultWith :: T.Text -> a -> Decoder a -> ObjectQuery a
fieldDefaultWith k def = fieldDefaultPathWith [k] def

-- | Extract a required field at a nested key path using a custom 'Decoder'.
{-# INLINE fieldPathWith #-}
fieldPathWith :: [T.Text] -> Decoder a -> ObjectQuery a
fieldPathWith ks dec =
  let !label = T.intercalate "." ks
      !spec  = SlotSpec ks False (unsafeCoerce <$> dec)
  in ObjectQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) ->
           if isMissingSlot v
             then (# MissingField label | #)
             else (# | unsafeCoerce v #)

-- | Extract an optional field at a nested key path using a custom 'Decoder'.
-- Returns 'Nothing' if the field (or any enclosing object along the path) is
-- absent or @null@, or if the leaf value is @null@.
{-# INLINE fieldOptPathWith #-}
fieldOptPathWith :: [T.Text] -> Decoder a -> ObjectQuery (Maybe a)
fieldOptPathWith ks dec =
  let !spec = SlotSpec ks True (unsafeCoerce <$> decodeNullable dec)
  in ObjectQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) ->
           if isMissingSlot v
             then (# | Nothing #)
             else (# | unsafeCoerce v #)

-- | Extract an optional field at a nested key path with a default value.
{-# INLINE fieldDefaultPathWith #-}
fieldDefaultPathWith :: [T.Text] -> a -> Decoder a -> ObjectQuery a
fieldDefaultPathWith ks def dec =
  let !spec = SlotSpec ks True (unsafeCoerce <$> decodeNullable dec)
  in ObjectQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) ->
           if isMissingSlot v
             then (# | def #)
             else case unsafeCoerce v of
               Nothing -> (# | def #)
               Just a  -> (# | a #)

-- | Scope an entire sub-'ObjectQuery' inside a nested JSON object field.
-- Multiple 'nested' calls targeting the same key are automatically merged into
-- a single streaming pass over that nested object.
{-# INLINE nested #-}
nested :: T.Text -> ObjectQuery a -> ObjectQuery a
nested k (ObjectQuery n specsD readFn) =
  ObjectQuery n (map prependKey (specsD []) ++) readFn
  where
    prependKey (SlotSpec ps opt d) = SlotSpec (k : ps) opt d

--------------------------------------------------------------------------------
-- Single-pass compiled prefix trie execution
--------------------------------------------------------------------------------

data QueryAction
  = QLeafOne   Int# !(Decoder Any)
  | QSubObject !Bool ![Int] !QueryTrie
  | QMulti     ![QueryAction]

-- | Compiled prefix trie node: unboxed 'SBS.ShortByteString' keys paired
-- directly with actions (zero list/tuple boxing, zero 'Maybe' on lookup).
data QueryTrie
  = TrieNil
  | TrieCons {-# UNPACK #-} !SBS.ShortByteString !QueryAction !QueryTrie

{-# NOINLINE compileTrie #-}
compileTrie :: [SlotSpec] -> QueryTrie
compileTrie = annotateSlots . foldl' insertSlot TrieNil . zip [0..]
  where
    annotateSlots :: QueryTrie -> QueryTrie
    annotateSlots TrieNil = TrieNil
    annotateSlots (TrieCons k act rest) =
      TrieCons k (annotateAct act) (annotateSlots rest)

    annotateAct :: QueryAction -> QueryAction
    annotateAct a@(QLeafOne _ _) = a
    annotateAct (QSubObject allOpt _ sub) =
      let !sub' = annotateSlots sub
          !slots = collectTrieSlots sub'
      in QSubObject allOpt slots sub'
    annotateAct (QMulti acts) = QMulti (map annotateAct acts)

    collectTrieSlots :: QueryTrie -> [Int]
    collectTrieSlots TrieNil = []
    collectTrieSlots (TrieCons _ act rest) = collectActSlots act ++ collectTrieSlots rest

    collectActSlots :: QueryAction -> [Int]
    collectActSlots (QLeafOne i# _)         = [I# i#]
    collectActSlots (QSubObject _ slots _)  = slots
    collectActSlots (QMulti acts)           = concatMap collectActSlots acts

    insertSlot :: QueryTrie -> (Int, SlotSpec) -> QueryTrie
    insertSlot trie (I# slotIdx#, SlotSpec path opt dec) = insertPath path opt slotIdx# dec trie

    insertPath :: [T.Text] -> Bool -> Int# -> Decoder Any -> QueryTrie -> QueryTrie
    insertPath [] _ _ _ t = t
    insertPath [k] _ slotIdx# dec trie =
      let !kSbs = SBS.toShort (TE.encodeUtf8 k)
      in upsertEntry kSbs (QLeafOne slotIdx# dec) trie
    insertPath (k:ks) opt slotIdx# dec trie =
      let !kSbs = SBS.toShort (TE.encodeUtf8 k)
      in upsertNested kSbs ks opt slotIdx# dec trie

    upsertEntry :: SBS.ShortByteString -> QueryAction -> QueryTrie -> QueryTrie
    upsertEntry k act TrieNil = TrieCons k act TrieNil
    upsertEntry k act (TrieCons k' act' rest)
      | k == k'   = TrieCons k' (mergeAction act' act) rest
      | otherwise = TrieCons k' act' (upsertEntry k act rest)

    upsertNested :: SBS.ShortByteString -> [T.Text] -> Bool -> Int# -> Decoder Any -> QueryTrie -> QueryTrie
    upsertNested k ks opt slotIdx# dec TrieNil =
      TrieCons k (QSubObject opt [] (insertPath ks opt slotIdx# dec TrieNil)) TrieNil
    upsertNested k ks opt slotIdx# dec (TrieCons k' act' rest)
      | k == k'   = TrieCons k' (mergeNested act' ks opt slotIdx# dec) rest
      | otherwise = TrieCons k' act' (upsertNested k ks opt slotIdx# dec rest)

    mergeNested :: QueryAction -> [T.Text] -> Bool -> Int# -> Decoder Any -> QueryAction
    mergeNested (QSubObject allOpt _ sub) ks opt slotIdx# dec =
      QSubObject (allOpt && opt) [] (insertPath ks opt slotIdx# dec sub)
    mergeNested other ks opt slotIdx# dec =
      mergeAction other (QSubObject opt [] (insertPath ks opt slotIdx# dec TrieNil))

    mergeAction :: QueryAction -> QueryAction -> QueryAction
    mergeAction (QMulti as) (QMulti bs) = QMulti (as ++ bs)
    mergeAction (QMulti as) b           = QMulti (as ++ [b])
    mergeAction a           (QMulti bs) = QMulti (a : bs)
    mergeAction a           b           = QMulti [a, b]

-- | Scoped per-object mutable slot buffer. Allocated fresh on entry to
-- 'runObjectQuery', mutated in-place as matched fields stream past (zero
-- copying, zero @FieldPresent@ boxing), and frozen in-place when @}@ closes.
data SlotBuf = SlotBuf (SmallMutableArray# RealWorld Any)

-- | Compile an 'ObjectQuery' ONCE into a single-pass On-Demand 'Decoder'.
--
-- For best performance inside loops (such as 'Data.Talos.Fold.foldArray'),
-- bind @let dec = runObjectQuery myQuery@ outside the loop (or pass it
-- directly as the argument to 'Data.Talos.Fold.foldArray') so the prefix trie
-- is compiled once and reused across every object.
{-# INLINE runObjectQuery #-}
runObjectQuery :: ObjectQuery a -> Decoder a
runObjectQuery (ObjectQuery nSlots@(I# nSlots#) specsD readFn) =
  let !trie = compileTrie (specsD [])
  in if nSlots == 0
       then withObjectScoped
              (\s -> case newSmallArray# 0# missingSentinel s of
                       (# s', marr# #) -> (# s', SlotBuf marr# #))
              (\_ _ -> skipValue)
              (\(SlotBuf marr#) ->
                 runRW# (\s -> case unsafeFreezeSmallArray# marr# s of
                                 (# _, arr# #) -> readFn 0# arr#))
       else withObjectScoped
              (\s -> case newSmallArray# nSlots# missingSentinel s of
                       (# s', marr# #) -> (# s', SlotBuf marr# #))
              (\rk (SlotBuf marr#) -> matchTrie rk trie marr#)
              (\(SlotBuf marr#) ->
                 runRW# (\s -> case unsafeFreezeSmallArray# marr# s of
                                 (# _, arr# #) -> readFn 0# arr#))
  where
    matchTrie :: RawKey -> QueryTrie -> SmallMutableArray# RealWorld Any -> Decoder ()
    matchTrie !_  TrieNil _ = skipValue
    matchTrie !rk (TrieCons k act rest) marr#
      | eqKeyShort k rk = runAction act marr#
      | otherwise       = matchTrie rk rest marr#

    walkSubObject :: QueryTrie -> SmallMutableArray# RealWorld Any -> Decoder ()
    walkSubObject !subTrie marr# =
      withObjectFields () (\rk () -> matchTrie rk subTrie marr#)

    resetSlots :: [Int] -> SmallMutableArray# RealWorld Any -> ()
    resetSlots [] _ = ()
    resetSlots (I# idx# : rs) marr# =
      case runRW# (\s -> case writeSmallArray# marr# idx# missingSentinel s of _ -> ()) of
        () -> resetSlots rs marr#

    runAction :: QueryAction -> SmallMutableArray# RealWorld Any -> Decoder ()
    runAction (QLeafOne slotIdx# dec) marr# =
      dec >>= \ !v ->
        case runRW# (\s -> case writeSmallArray# marr# slotIdx# v s of _ -> ()) of
          () -> pure ()
    runAction (QSubObject allOpt childSlots subTrie) marr#
      | allOpt =
          case resetSlots childSlots marr# of
            () -> do
              ty <- peekType
              case ty of
                JNull -> skipValue
                _     -> walkSubObject subTrie marr#
      | otherwise =
          case resetSlots childSlots marr# of
            () -> walkSubObject subTrie marr#
    runAction (QMulti [])     _     = skipValue
    runAction (QMulti [a])    marr# = runAction a marr#
    runAction (QMulti (a:as)) marr# = do
      lookAhead (runAction a marr#)
      runAction (QMulti as) marr#
