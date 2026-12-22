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
--
-- === Sample JSON used in examples below
--
-- >>> let house = "{\"address\":\"Ash Tree Lane\",\"hallway\":{\"minutes\":5.5,\"corridors\":[\"north\",\"spiral\",\"minotaur\"],\"author\":{\"name\":\"Zampano\"}},\"notes\":[\"echo\",\"blue\"]}" :: BS.ByteString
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
  , runObjectQueryEarly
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
  ( Decoder(..), JsonType(..), RawKey(..), atFieldOptShort, atFieldShort, atIndex
  , decodeNull, decodeNullable, eqKeyShort, failDecoder, peekType, skipValue
  , withObjectScoped
  )
import Data.Talos.Internal.Query
  ( ObjectQuery(..), SlotBuf(..), SlotSpec(..), bit64#, fullMask64#
  , isMissingSlot, missingSentinel, qPrependKey, qTokByte#, qTokOff#
  , skipObjectRest#
  )
import Data.Talos.Internal.String (decodeStringAt#, scanStringEnd#)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Exts
  ( Any, ByteArray#, Int(..), Int#, RealWorld, SmallArray#, SmallMutableArray#
  , State#, Word64#, and64#, eqWord64#, indexSmallArray#, indexWord8Array#
  , isTrue#, newSmallArray#, not64#, or64#, runRW#, unsafeFreezeSmallArray#
  , word2Int#, word8ToWord#, wordToWord64#, writeSmallArray#, (+#), (-#)
  , (<=#), (==#), (/=#), (>=#)
  )
import GHC.Generics (Generic)
import GHC.TypeLits (KnownNat, KnownSymbol, Nat, Symbol, natVal, symbolVal)
import Unsafe.Coerce (unsafeCoerce)

-- $setup
-- >>> :set -XDataKinds -XOverloadedStrings -XTypeApplications
-- >>> import qualified Data.ByteString as BS
-- >>> import Data.Talos.Decode (decode, decodeStream)
-- >>> import Data.Talos.Fold (foldArray, lengthF)
-- >>> import Data.Talos.OnDemand (decodeText)
-- >>> import Data.Talos.Query
-- >>> import Data.Text (Text)

--------------------------------------------------------------------------------
-- 1. Type-level zero-overhead path projections (At, AtOpt, AtPath, AtIndex)
--------------------------------------------------------------------------------

-- | Extract a required nested JSON object field named @key@ directly into @a@
-- with zero intermediate wrapper types and zero runtime overhead.
--
-- Inside a @Generically@ record, a field @user :: !(At "screen_name" Text)@
-- matches JSON key @"user"@, descends into it, extracts @"screen_name"@, and
-- skips every other field in @"user"@.
--
-- >>> decode @(At "address" Text) "{\"address\":\"Ash Tree Lane\"}"
-- Right (At {unAt = "Ash Tree Lane"})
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
--
-- >>> decode @(AtOpt "minotaur" Text) "{\"address\":\"Ash Tree Lane\"}"
-- Right (AtOpt {unAtOpt = Nothing})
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
--
-- >>> decode @(AtPath '["hallway", "author", "name"] Text) house
-- Right (AtPath {unAtPath = "Zampano"})
newtype AtPath (path :: [Symbol]) a = AtPath { unAtPath :: a }
  deriving stock (Show, Eq, Ord, Functor, Generic)

instance (FromJsonPath path, FromJson a) => FromJson (AtPath path a) where
  {-# INLINE decodeJson #-}
  decodeJson = AtPath <$> decodeAtPath @path decodeJson

-- | Extract a single element at compile-time array index @idx@, skipping all
-- other array elements without decoding them.
--
-- >>> decode @(AtIndex 1 Text) "[\"yoneda\",\"kan\",\"adjunction\"]"
-- Right (AtIndex {unAtIndex = "kan"})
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

-- | Extract a required field using its 'FromJson' instance.
--
-- >>> decodeStream house (runObjectQuery (field @Text "address"))
-- Right "Ash Tree Lane"
{-# INLINE field #-}
field :: FromJson a => T.Text -> ObjectQuery a
field k = fieldWith k decodeJson

-- | Extract an optional field (absent or @null@ -> 'Nothing') using 'FromJson'.
--
-- >>> decodeStream house (runObjectQuery (fieldOpt @Int "pages"))
-- Right Nothing
{-# INLINE fieldOpt #-}
fieldOpt :: FromJson a => T.Text -> ObjectQuery (Maybe a)
fieldOpt k = fieldOptWith k decodeJson

-- | Extract an optional field with a default value when absent or @null@.
--
-- >>> decodeStream house (runObjectQuery (fieldDefault @Text "edition" "second"))
-- Right "second"
{-# INLINE fieldDefault #-}
fieldDefault :: FromJson a => T.Text -> a -> ObjectQuery a
fieldDefault k def = fieldDefaultWith k def decodeJson

-- | Extract a required field at a nested key path (e.g. @["user", "screen_name"]@).
--
-- >>> decodeStream house (runObjectQuery (fieldPath @Double ["hallway", "minutes"]))
-- Right 5.5
{-# INLINE fieldPath #-}
fieldPath :: FromJson a => [T.Text] -> ObjectQuery a
fieldPath ks = fieldPathWith ks decodeJson

-- | Extract an optional field at a nested key path.
--
-- >>> decodeStream house (runObjectQuery (fieldOptPath @Text ["hallway", "exit"]))
-- Right Nothing
{-# INLINE fieldOptPath #-}
fieldOptPath :: FromJson a => [T.Text] -> ObjectQuery (Maybe a)
fieldOptPath ks = fieldOptPathWith ks decodeJson

-- | Extract a nested field with a fallback default when absent or @null@.
--
-- >>> decodeStream house (runObjectQuery (fieldDefaultPath @Double ["hallway", "width"] 0.25))
-- Right 0.25
{-# INLINE fieldDefaultPath #-}
fieldDefaultPath :: FromJson a => [T.Text] -> a -> ObjectQuery a
fieldDefaultPath ks def = fieldDefaultPathWith ks def decodeJson

-- | Extract a required field using a custom 'Decoder'.
--
-- >>> decodeStream house (runObjectQuery (fieldWith "notes" (foldArray decodeText lengthF)))
-- Right 2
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
--
-- >>> decodeStream house (runObjectQuery (fieldPathWith ["hallway", "corridors"] (foldArray decodeText lengthF)))
-- Right 3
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
--
-- >>> decodeStream house (runObjectQuery (nested "hallway" ((,) <$> field @Double "minutes" <*> fieldPath @Text ["author", "name"])))
-- Right (5.5,"Zampano")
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
  | QSubObject !Bool ![Int] !Word64# !QueryTrie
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
    annotateAct (QSubObject allOpt _ _ sub) =
      let !sub'  = annotateSlots sub
          !slots = collectTrieSlots sub'
          !mask  = slotsMask# slots
      in QSubObject allOpt slots mask sub'
    annotateAct (QMulti acts) = QMulti (map annotateAct acts)

    slotsMask# :: [Int] -> Word64#
    slotsMask# [] = wordToWord64# 0##
    slotsMask# (I# i# : rs) =
      if isTrue# (i# >=# 0#) && isTrue# (i# <=# 63#)
        then or64# (bit64# i#) (slotsMask# rs)
        else slotsMask# rs

    collectTrieSlots :: QueryTrie -> [Int]
    collectTrieSlots TrieNil = []
    collectTrieSlots (TrieCons _ act rest) = collectActSlots act ++ collectTrieSlots rest

    collectActSlots :: QueryAction -> [Int]
    collectActSlots (QLeafOne i# _)            = [I# i#]
    collectActSlots (QSubObject _ slots _ _)   = slots
    collectActSlots (QMulti acts)              = concatMap collectActSlots acts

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
      TrieCons k (QSubObject opt [] (wordToWord64# 0##) (insertPath ks opt slotIdx# dec TrieNil)) TrieNil
    upsertNested k ks opt slotIdx# dec (TrieCons k' act' rest)
      | k == k'   = TrieCons k' (mergeNested act' ks opt slotIdx# dec) rest
      | otherwise = TrieCons k' act' (upsertNested k ks opt slotIdx# dec rest)

    mergeNested :: QueryAction -> [T.Text] -> Bool -> Int# -> Decoder Any -> QueryAction
    mergeNested (QSubObject allOpt _ _ sub) ks opt slotIdx# dec =
      QSubObject (allOpt && opt) [] (wordToWord64# 0##) (insertPath ks opt slotIdx# dec sub)
    mergeNested (QMulti acts) ks opt slotIdx# dec =
      case goActs acts of
        Just acts' -> QMulti acts'
        Nothing    -> QMulti (acts ++ [QSubObject opt [] (wordToWord64# 0##) (insertPath ks opt slotIdx# dec TrieNil)])
      where
        goActs [] = Nothing
        goActs (QSubObject allOpt _ _ sub : rest) =
          Just (QSubObject (allOpt && opt) [] (wordToWord64# 0##) (insertPath ks opt slotIdx# dec sub) : rest)
        goActs (a : rest) = (a :) <$> goActs rest
    mergeNested other ks opt slotIdx# dec =
      mergeAction other (QSubObject opt [] (wordToWord64# 0##) (insertPath ks opt slotIdx# dec TrieNil))

    mergeAction :: QueryAction -> QueryAction -> QueryAction
    mergeAction (QMulti as) (QMulti bs) = QMulti (as ++ bs)
    mergeAction (QMulti as) b           = QMulti (as ++ [b])
    mergeAction a           (QMulti bs) = QMulti (a : bs)
    mergeAction a           b           = QMulti [a, b]

-- | Compile an 'ObjectQuery' ONCE into a single-pass On-Demand 'Decoder'.
--
-- For best performance inside loops (such as 'Data.Talos.Fold.foldArray'),
-- bind @let dec = runObjectQuery myQuery@ outside the loop (or pass it
-- directly as the argument to 'Data.Talos.Fold.foldArray') so the prefix trie
-- is compiled once and reused across every object.
--
-- >>> decodeStream house (runObjectQuery ((,,) <$> field @Text "address" <*> fieldPath @Double ["hallway", "minutes"] <*> fieldPath @Text ["hallway", "author", "name"]))
-- Right ("Ash Tree Lane",5.5,"Zampano")
{-# INLINE runObjectQuery #-}
runObjectQuery :: ObjectQuery a -> Decoder a
runObjectQuery (ObjectQuery nSlots@(I# nSlots#) specsD readFn) =
  let !specs = specsD []
      !hasEmptyPath = any (\(SlotSpec ps _ _) -> null ps) specs
      !trie = compileTrie specs
  in if hasEmptyPath
       then failDecoder (CustomError "Empty key path in ObjectQuery")
       else if nSlots == 0
         then withObjectScoped
                (\s -> case newSmallArray# 0# missingSentinel s of
                         (# s', marr# #) -> (# s', SlotBuf marr# #))
                (\_ _ bs idxs n maxD remD i s ->
                  case runDecoder# skipValue bs idxs n maxD remD i of
                    (# e | #)           -> (# s, (# e | #) #)
                    (# | (# i', () #) #) -> (# s, (# | i' #) #))
                (\(SlotBuf marr#) s ->
                  case unsafeFreezeSmallArray# marr# s of
                    (# s', arr# #) -> (# s', readFn 0# arr# #))
         else withObjectScoped
                (\s -> case newSmallArray# nSlots# missingSentinel s of
                         (# s', marr# #) -> (# s', SlotBuf marr# #))
                (\rk (SlotBuf marr#) bs idxs n maxD remD i s ->
                  matchTrie rk trie marr# bs idxs n maxD remD i s)
                (\(SlotBuf marr#) s ->
                  case unsafeFreezeSmallArray# marr# s of
                    (# s', arr# #) -> (# s', readFn 0# arr# #))
  where
    matchTrie
      :: RawKey -> QueryTrie -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> State# RealWorld
      -> (# State# RealWorld, (# JsonError | Int# #) #)
    matchTrie !_  TrieNil _ bs idxs n maxD remD i s =
      case runDecoder# skipValue bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | #) #)
        (# | (# i', () #) #) -> (# s, (# | i' #) #)
    matchTrie !rk (TrieCons k act rest) marr# bs idxs n maxD remD i s
      | eqKeyShort k rk = runAction act marr# bs idxs n maxD remD i s
      | otherwise       = matchTrie rk rest marr# bs idxs n maxD remD i s

    walkSubObject
      :: QueryTrie -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> State# RealWorld
      -> (# State# RealWorld, (# JsonError | Int# #) #)
    walkSubObject !subTrie marr# bs idxs n maxD remD i0 s0 =
      if isTrue# (i0 >=# n)
        then (# s0, (# UnexpectedEOF | #) #)
        else
          let !b0 = qTokByte# bs idxs i0
          in if isTrue# (b0 /=# 0x7B#) -- '{'
               then (# s0, (# ExpectedChar '{' (I# (qTokOff# idxs i0)) | #) #)
               else if isTrue# (remD <=# 0#)
                 then (# s0, (# MaxDepthExceeded (I# maxD) | #) #)
                 else
                   let !i1    = i0 +# 1#
                       !remD' = remD -# 1#
                   in if isTrue# (i1 >=# n)
                        then (# s0, (# UnexpectedEOF | #) #)
                        else if isTrue# (qTokByte# bs idxs i1 ==# 0x7D#) -- '}'
                          then (# s0, (# | i1 +# 1# #) #)
                          else goSub i1 remD' s0
      where
        goSub i remD' s =
          if isTrue# (i +# 1# >=# n)
            then (# s, (# UnexpectedEOF | #) #)
            else
              let !kOff = qTokOff# idxs i
                  !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
              in if isTrue# (kb /=# 0x22#) -- '"'
                   then (# s, (# ExpectedChar '"' (I# kOff) | #) #)
                   else
                     let !kStart = kOff +# 1#
                         !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                         !kLen = kEnd -# kStart
                         !colonIdx = i +# 1#
                     in if isTrue# (kHasEsc /=# 0#)
                          then case decodeStringAt# bs kOff of
                                 (# e | #) -> (# s, (# e | #) #)
                                 (# | _ #) -> contSub kOff kStart kLen kHasEsc colonIdx remD' s
                          else contSub kOff kStart kLen kHasEsc colonIdx remD' s

        {-# INLINE contSub #-}
        contSub kOff kStart kLen kHasEsc colonIdx remD' s =
          if isTrue# (qTokByte# bs idxs colonIdx /=# 0x3A#) -- ':'
            then (# s, (# ExpectedChar ':' (I# (qTokOff# idxs colonIdx)) | #) #)
            else
              let !rawKey = RawKey bs kOff kStart kLen kHasEsc
              in case matchTrie rawKey subTrie marr# bs idxs n maxD remD' (colonIdx +# 1#) s of
                   (# s', (# e | #) #) -> (# s', (# qPrependKey rawKey e | #) #)
                   (# s', (# | iNext #) #) ->
                     if isTrue# (iNext >=# n)
                       then (# s', (# UnexpectedEOF | #) #)
                       else case qTokByte# bs idxs iNext of
                         0x2C# -> goSub (iNext +# 1#) remD' s' -- ','
                         0x7D# -> (# s', (# | iNext +# 1# #) #) -- '}'
                         _     -> (# s', (# ExpectedChar '}' (I# (qTokOff# idxs iNext)) | #) #)

    resetSlots :: [Int] -> SmallMutableArray# RealWorld Any -> State# RealWorld -> State# RealWorld
    resetSlots [] _ s = s
    resetSlots (I# idx# : rs) marr# s =
      let !s' = writeSmallArray# marr# idx# missingSentinel s
      in resetSlots rs marr# s'

    runAction
      :: QueryAction -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> State# RealWorld
      -> (# State# RealWorld, (# JsonError | Int# #) #)
    runAction (QLeafOne slotIdx# dec) marr# bs idxs n maxD remD i s =
      case runDecoder# dec bs idxs n maxD remD i of
        (# e | #)          -> (# s, (# e | #) #)
        (# | (# i', !v #) #) ->
          let !s' = writeSmallArray# marr# slotIdx# v s
          in (# s', (# | i' #) #)
    runAction (QSubObject allOpt childSlots _ subTrie) marr# bs idxs n maxD remD i s0 =
      let !s1 = resetSlots childSlots marr# s0
      in if allOpt
           then case runDecoder# peekType bs idxs n maxD remD i of
                  (# e | #) -> (# s1, (# e | #) #)
                  (# | (# _, JNull #) #) ->
                    -- Must validate exact "null" literal (reject "nope", "not_null", etc.)
                    case runDecoder# decodeNull bs idxs n maxD remD i of
                      (# e | #)            -> (# s1, (# e | #) #)
                      (# | (# i', () #) #) -> (# s1, (# | i' #) #)
                  (# | (# _, _ #) #) ->
                    walkSubObject subTrie marr# bs idxs n maxD remD i s1
           else walkSubObject subTrie marr# bs idxs n maxD remD i s1
    runAction (QMulti []) _ bs idxs n maxD remD i s =
      case runDecoder# skipValue bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | #) #)
        (# | (# i', () #) #) -> (# s, (# | i' #) #)
    runAction (QMulti [a]) marr# bs idxs n maxD remD i s =
      runAction a marr# bs idxs n maxD remD i s
    runAction (QMulti (a:as)) marr# bs idxs n maxD remD i s =
      case runAction a marr# bs idxs n maxD remD i s of
        (# s', (# e | #) #) -> (# s', (# e | #) #)
        (# s', (# | _ #) #) -> runAction (QMulti as) marr# bs idxs n maxD remD i s'

-- | Opt-in early-exit variant of 'runObjectQuery'.
--
-- Tracks remaining unfilled slots in an unboxed 64-bit bitmask (for queries
-- with up to 64 slots; larger queries fall back to 'runObjectQuery'). As soon
-- as all requested fields in the current object (or nested sub-object) have
-- been populated, stops scanning keys and advances directly to the closing @}@
-- via an unboxed brace-depth skip ('skipObjectRest#').
--
-- __Trade-offs compared to strict 'runObjectQuery':__
--
-- * Assumes unique keys per object (first-match-wins once all slots are filled).
-- * Does not validate trailing unvisited fields after early exit.
--
-- >>> decodeStream house (runObjectQueryEarly (field @Text "address"))
-- Right "Ash Tree Lane"
{-# INLINE runObjectQueryEarly #-}
runObjectQueryEarly :: ObjectQuery a -> Decoder a
runObjectQueryEarly q@(ObjectQuery nSlots@(I# nSlots#) specsD readFn)
  | nSlots > 64 = runObjectQuery q
  | otherwise =
      let !specs = specsD []
          !hasEmptyPath = any (\(SlotSpec ps _ _) -> null ps) specs
          !trie = compileTrie specs
      in if hasEmptyPath
           then failDecoder (CustomError "Empty key path in ObjectQuery")
           else if nSlots == 0
             then Decoder $ \bs idxs n maxD remD i0 ->
                    if isTrue# (i0 >=# n)
                      then (# UnexpectedEOF | #)
                      else if isTrue# (qTokByte# bs idxs i0 /=# 0x7B#)
                        then (# ExpectedChar '{' (I# (qTokOff# idxs i0)) | #)
                        else case runDecoder# skipValue bs idxs n maxD remD i0 of
                               (# e | #)            -> (# e | #)
                               (# | (# iE, () #) #) ->
                                 case runEmptyRead readFn of
                                   (# e | #) -> (# e | #)
                                   (# | a #) -> (# | (# iE, a #) #)
             else
               let !initMask = fullMask64# nSlots#
               in Decoder $ \bs idxs n maxD remD i0 ->
                    runEarlyRoot nSlots# initMask trie readFn bs idxs n maxD remD i0
  where
    runEmptyRead :: (Int# -> SmallArray# Any -> (# JsonError | a #)) -> (# JsonError | a #)
    runEmptyRead fn =
      runRW# $ \s0 ->
        case newSmallArray# 0# missingSentinel s0 of
          (# s1, marr# #) ->
            case unsafeFreezeSmallArray# marr# s1 of
              (# _, arr# #) -> fn 0# arr#

    resetSlotsEarly :: [Int] -> SmallMutableArray# RealWorld Any -> State# RealWorld -> State# RealWorld
    resetSlotsEarly [] _ s = s
    resetSlotsEarly (I# idx# : rs) marr# s =
      let !s' = writeSmallArray# marr# idx# missingSentinel s
      in resetSlotsEarly rs marr# s'

    runEarlyRoot
      :: Int# -> Word64# -> QueryTrie
      -> (Int# -> SmallArray# Any -> (# JsonError | a #))
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int#
      -> (# JsonError | (# Int#, a #) #)
    runEarlyRoot slots# initMask trie fn bs idxs n maxD remD i0 =
      runRW# $ \s0 ->
        case newSmallArray# slots# missingSentinel s0 of
          (# s1, marr# #) ->
            case walkObjEarly initMask trie marr# bs idxs n maxD remD i0 initMask s1 of
              (# _, (# e | #) #) -> (# e | #)
              (# s2, (# | (# iEnd, _ #) #) #) ->
                case unsafeFreezeSmallArray# marr# s2 of
                  (# _, arr# #) ->
                    case fn 0# arr# of
                      (# e | #) -> (# e | #)
                      (# | a #) -> (# | (# iEnd, a #) #)

    walkObjEarly
      :: Word64# -> QueryTrie -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word64#
      -> State# RealWorld
      -> (# State# RealWorld, (# JsonError | (# Int#, Word64# #) #) #)
    walkObjEarly !subMask !subTrie marr# bs idxs n maxD remD i0 remMask0 s0 =
      if isTrue# (i0 >=# n)
        then (# s0, (# UnexpectedEOF | #) #)
        else
          let !b0 = qTokByte# bs idxs i0
          in if isTrue# (b0 /=# 0x7B#) -- '{'
               then (# s0, (# ExpectedChar '{' (I# (qTokOff# idxs i0)) | #) #)
               else if isTrue# (remD <=# 0#)
                 then (# s0, (# MaxDepthExceeded (I# maxD) | #) #)
                 else
                   let !i1    = i0 +# 1#
                       !remD' = remD -# 1#
                   in if isTrue# (i1 >=# n)
                        then (# s0, (# UnexpectedEOF | #) #)
                        else if isTrue# (qTokByte# bs idxs i1 ==# 0x7D#) -- '}'
                          then (# s0, (# | (# i1 +# 1#, and64# remMask0 (not64# subMask) #) #) #)
                          else goObj i1 remD' remMask0 s0
      where
        goObj i remD' remMask s =
          if isTrue# (i +# 1# >=# n)
            then (# s, (# UnexpectedEOF | #) #)
            else
              let !kOff = qTokOff# idxs i
                  !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
              in if isTrue# (kb /=# 0x22#) -- '"'
                   then (# s, (# ExpectedChar '"' (I# kOff) | #) #)
                   else
                     let !kStart = kOff +# 1#
                         !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                         !kLen = kEnd -# kStart
                         !colonIdx = i +# 1#
                     in if isTrue# (kHasEsc /=# 0#)
                          then case decodeStringAt# bs kOff of
                                 (# e | #) -> (# s, (# e | #) #)
                                 (# | _ #) -> contObj kOff kStart kLen kHasEsc colonIdx remD' remMask s
                          else contObj kOff kStart kLen kHasEsc colonIdx remD' remMask s

        {-# INLINE contObj #-}
        contObj kOff kStart kLen kHasEsc colonIdx remD' remMask s =
          if isTrue# (qTokByte# bs idxs colonIdx /=# 0x3A#) -- ':'
            then (# s, (# ExpectedChar ':' (I# (qTokOff# idxs colonIdx)) | #) #)
            else
              let !rawKey = RawKey bs kOff kStart kLen kHasEsc
              in case matchTrieEarly rawKey subTrie marr# bs idxs n maxD remD' (colonIdx +# 1#) remMask s of
                   (# s', (# e | #) #) -> (# s', (# qPrependKey rawKey e | #) #)
                   (# s', (# | (# iNext, remMask' #) #) #) ->
                     case eqWord64# (and64# remMask' subMask) (wordToWord64# 0##) of
                       1# ->
                         case skipObjectRest# bs idxs n iNext of
                           (# e | #)  -> (# s', (# e | #) #)
                           (# | iE #) -> (# s', (# | (# iE, remMask' #) #) #)
                       _ ->
                         if isTrue# (iNext >=# n)
                           then (# s', (# UnexpectedEOF | #) #)
                           else case qTokByte# bs idxs iNext of
                             0x2C# -> goObj (iNext +# 1#) remD' remMask' s' -- ','
                             0x7D# -> (# s', (# | (# iNext +# 1#, and64# remMask' (not64# subMask) #) #) #)
                             _     -> (# s', (# ExpectedChar '}' (I# (qTokOff# idxs iNext)) | #) #)

    matchTrieEarly
      :: RawKey -> QueryTrie -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word64#
      -> State# RealWorld
      -> (# State# RealWorld, (# JsonError | (# Int#, Word64# #) #) #)
    matchTrieEarly !_ TrieNil _ bs idxs n maxD remD i remMask s =
      case runDecoder# skipValue bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | #) #)
        (# | (# i', () #) #) -> (# s, (# | (# i', remMask #) #) #)
    matchTrieEarly !rk (TrieCons k act rest) marr# bs idxs n maxD remD i remMask s
      | eqKeyShort k rk = runActionEarly act marr# bs idxs n maxD remD i remMask s
      | otherwise       = matchTrieEarly rk rest marr# bs idxs n maxD remD i remMask s

    runActionEarly
      :: QueryAction -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word64#
      -> State# RealWorld
      -> (# State# RealWorld, (# JsonError | (# Int#, Word64# #) #) #)
    runActionEarly (QLeafOne slotIdx# dec) marr# bs idxs n maxD remD i remMask s =
      case runDecoder# dec bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | #) #)
        (# | (# i', !v #) #) ->
          let !s'       = writeSmallArray# marr# slotIdx# v s
              !remMask' = and64# remMask (not64# (bit64# slotIdx#))
          in (# s', (# | (# i', remMask' #) #) #)
    runActionEarly (QSubObject allOpt childSlots subMask subTrie) marr# bs idxs n maxD remD i remMask s0 =
      let !s1 = resetSlotsEarly childSlots marr# s0
      in if allOpt
           then case runDecoder# peekType bs idxs n maxD remD i of
                  (# e | #) -> (# s1, (# e | #) #)
                  (# | (# _, JNull #) #) ->
                    case runDecoder# decodeNull bs idxs n maxD remD i of
                      (# e | #)            -> (# s1, (# e | #) #)
                      (# | (# i', () #) #) ->
                        (# s1, (# | (# i', and64# remMask (not64# subMask) #) #) #)
                  (# | (# _, _ #) #) ->
                    walkObjEarly subMask subTrie marr# bs idxs n maxD remD i remMask s1
           else walkObjEarly subMask subTrie marr# bs idxs n maxD remD i remMask s1
    runActionEarly (QMulti []) _ bs idxs n maxD remD i remMask s =
      case runDecoder# skipValue bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | #) #)
        (# | (# i', () #) #) -> (# s, (# | (# i', remMask #) #) #)
    runActionEarly (QMulti [a]) marr# bs idxs n maxD remD i remMask s =
      runActionEarly a marr# bs idxs n maxD remD i remMask s
    runActionEarly (QMulti (a:as)) marr# bs idxs n maxD remD i remMask s =
      case runActionEarly a marr# bs idxs n maxD remD i remMask s of
        (# s', (# e | #) #)             -> (# s', (# e | #) #)
        (# s', (# | (# _, remMask' #) #) #) ->
          runActionEarly (QMulti as) marr# bs idxs n maxD remD i remMask' s'
