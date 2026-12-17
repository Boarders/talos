{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Effectful On-Demand JSON decoding via a zero-overhead-to-pure CPS monad
-- transformer ('DecoderT'), effectful single-pass 'ObjectQueryT', and
-- effectful streaming folds ('FoldM').
--
-- Pure 'Decoder' stays completely untouched and lifts in O(1) via 'liftDecoder'.
-- Inside 'DecoderT', you can run arbitrary effects in any base monad @m@ —
-- such as resolving cross-document references in @ReaderT Catalog (Either Err)@,
-- querying a database in @IO@, or accumulating warnings in @StateT@ — while
-- unrequested JSON subtrees still skip via the SIMD structural index at full speed:
--
-- @
-- decodeOrder :: DecoderT (ReaderT Catalog (Either AppErr)) Order
-- decodeOrder = runObjectQueryT $
--   Order
--     \<$\> fieldT "id"
--     \<*\> fieldWithT "product_id" (do
--           pid \<- liftDecoder decodeInt64
--           cat \<- lift ask
--           lift (lookupProduct pid cat))
--     \<*\> fieldT "quantity"
-- @
module Data.Talos.Trans
  ( -- * CPS effectful cursor monad transformer
    DecoderT(..)
  , FromJsonM(..)
  , liftDecoder
  , failDecoderT
  , tryOrElseT
  , lookAheadT
  , withMaxDepthT
  , decodeNullableT
    -- * Running DecoderT
  , runDecoderT
  , runDecoderWithMaxDepthT
  , decodeStreamT
  , decodeStreamWithMaxDepthT
  , decodeT
  , decodeWithT
    -- * Effectful streaming container combinators
  , withArrayFoldT
  , withObjectT
  , withObjectFieldsT
  , atFieldT
  , atFieldShortT
  , atIndexT
    -- * Effectful single-pass ObjectQueryT (multi-shot monad safe)
  , ObjectQueryT
  , runObjectQueryT
  , fieldT
  , fieldOptT
  , fieldDefaultT
  , fieldPathT
  , fieldOptPathT
  , fieldDefaultPathT
  , fieldWithT
  , fieldOptWithT
  , fieldDefaultWithT
  , fieldPathWithT
  , fieldOptPathWithT
  , fieldDefaultPathWithT
  , nestedT
    -- * Effectful streaming FoldM (Gabriel Gonzalez's foldl FoldM pattern)
  , FoldM(..)
  , generalizeFold
  , foldListM
  , premapFM
  , filterFM
  , mapM_F
  , foldArrayM
  , foldFieldM
  ) where

import Control.Monad.IO.Class (MonadIO(..))
import Control.Monad.Trans.Class (MonadTrans(..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as SBS
import Data.List (foldl')
import qualified Data.Primitive.SmallArray as SA
import Data.Talos.Decode (FieldSlot(..), FromJson(..), Parser, indexWithParser)
import Data.Talos.Error (JsonError(..), PathSegment(..), prependPath)
import Data.Talos.Fold (Fold(..))
import Data.Talos.Internal.Buffer (PaddedBuffer(..), fromByteString)
import Data.Talos.Internal.Scan (StructuralIndex(..), defaultBackend, indexBuffer)
import Data.Talos.Internal.String (scanStringEnd#)
import Data.Talos.OnDemand
  ( Decoder(..), JsonType(..), RawKey(..), defaultMaxDepth, eqKeyShort, peekType
  , rawKeyToText, skipValue
  )
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Exts
  ( Any, ByteArray#, Int(..), Int#, indexWord32Array#, indexWord8Array#
  , isTrue#, word2Int#, word32ToWord#, word8ToWord#, (+#), (-#), (<#), (<=#), (==#)
  , (/=#), (>=#)
  )
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- Internal cursor helpers
--------------------------------------------------------------------------------

{-# INLINE tokOffT# #-}
tokOffT# :: ByteArray# -> Int# -> Int#
tokOffT# idxs i = word2Int# (word32ToWord# (indexWord32Array# idxs i))

{-# INLINE tokByteT# #-}
tokByteT# :: ByteArray# -> ByteArray# -> Int# -> Int#
tokByteT# bs idxs i = word2Int# (word8ToWord# (indexWord8Array# bs (tokOffT# idxs i)))

{-# NOINLINE prependRawKeyT #-}
prependRawKeyT :: RawKey -> JsonError -> JsonError
prependRawKeyT _  e@(MaxDepthExceeded _) = e
prependRawKeyT _  e@(UnknownField _)     = e
prependRawKeyT _  e@(DuplicateKey _ _)   = e
prependRawKeyT rk e =
  case rawKeyToText rk of
    Right k -> prependPath (PathKey k) e
    Left _  -> e

--------------------------------------------------------------------------------
-- 1. CPS DecoderT monad transformer
--------------------------------------------------------------------------------

-- | Effectful On-Demand JSON cursor monad transformer in 2-continuation CPS
-- form. Keeps the token offset and remaining nesting depth unboxed ('Int#')
-- across steps, avoiding 'Either' and tuple boxing between pure operations.
--
-- Pure 'Decoder' operations lift in O(1) via 'liftDecoder'.
newtype DecoderT m a = DecoderT
  { runDecoderT#
      :: forall r.
         ByteArray# -> ByteArray# -> Int# -> Int# -> Int#
      -> (JsonError -> m r)
      -> (Int# -> a -> m r)
      -> m r
  }

instance Functor (DecoderT m) where
  {-# INLINE fmap #-}
  fmap f (DecoderT g) = DecoderT $ \bs idxs n remD i kf ks ->
    g bs idxs n remD i kf (\i' a -> ks i' (f a))

instance Applicative (DecoderT m) where
  {-# INLINE pure #-}
  pure a = DecoderT $ \_ _ _ _ i _ ks -> ks i a
  {-# INLINE (<*>) #-}
  DecoderT mf <*> DecoderT ma = DecoderT $ \bs idxs n remD i kf ks ->
    mf bs idxs n remD i kf $ \i1 f ->
      ma bs idxs n remD i1 kf $ \i2 a ->
        ks i2 (f a)

instance Monad (DecoderT m) where
  {-# INLINE (>>=) #-}
  DecoderT ma >>= k = DecoderT $ \bs idxs n remD i kf ks ->
    ma bs idxs n remD i kf $ \i1 a ->
      runDecoderT# (k a) bs idxs n remD i1 kf ks

instance MonadTrans DecoderT where
  {-# INLINE lift #-}
  lift ma = DecoderT $ \_ _ _ _ i _ ks -> ma >>= \a -> ks i a

instance MonadIO m => MonadIO (DecoderT m) where
  {-# INLINE liftIO #-}
  liftIO io = DecoderT $ \_ _ _ _ i _ ks -> liftIO io >>= \a -> ks i a

-- | Effectful counterpart to 'FromJson'. Any pure 'FromJson' type gets a
-- default implementation automatically via 'liftDecoder'.
class Monad m => FromJsonM m a where
  decodeJsonM :: DecoderT m a
  default decodeJsonM :: FromJson a => DecoderT m a
  {-# INLINE decodeJsonM #-}
  decodeJsonM = liftDecoder decodeJson

-- | Lift any pure On-Demand 'Decoder' into 'DecoderT' with zero allocation.
{-# INLINE liftDecoder #-}
liftDecoder :: Decoder a -> DecoderT m a
liftDecoder (Decoder d) = DecoderT $ \bs idxs n remD i kf ks ->
  case d bs idxs n remD i of
    (# e | #)           -> kf e
    (# | (# i', a #) #) -> ks i' a

-- | Fail effectful decoding immediately with a 'JsonError'.
{-# INLINE failDecoderT #-}
failDecoderT :: JsonError -> DecoderT m a
failDecoderT e = DecoderT $ \_ _ _ _ _ kf _ -> kf e

-- | Tighten the maximum remaining nesting depth for a sub-decoder.
{-# INLINE withMaxDepthT #-}
withMaxDepthT :: Int -> DecoderT m a -> DecoderT m a
withMaxDepthT (I# lim#) (DecoderT d) = DecoderT $ \bs idxs n remD i kf ks ->
  let !eff# = if isTrue# (lim# <# remD) then lim# else remD
  in d bs idxs n eff# i kf ks

-- | Try the first effectful decoder; if it fails with a 'JsonError', rewind
-- the unboxed token cursor and run the second decoder.
{-# INLINE tryOrElseT #-}
tryOrElseT :: DecoderT m a -> DecoderT m a -> DecoderT m a
tryOrElseT (DecoderT d1) (DecoderT d2) = DecoderT $ \bs idxs n remD i kf ks ->
  d1 bs idxs n remD i (\_ -> d2 bs idxs n remD i kf ks) ks

-- | Run a 'DecoderT' without advancing the token cursor.
{-# INLINE lookAheadT #-}
lookAheadT :: DecoderT m a -> DecoderT m a
lookAheadT (DecoderT d) = DecoderT $ \bs idxs n remD i kf ks ->
  d bs idxs n remD i kf (\_ a -> ks i a)

-- | Decode @null@ as 'Nothing', or delegate any other token to the inner 'DecoderT'.
{-# INLINE decodeNullableT #-}
decodeNullableT :: Monad m => DecoderT m a -> DecoderT m (Maybe a)
decodeNullableT inner = do
  ty <- liftDecoder peekType
  case ty of
    JNull -> liftDecoder skipValue >> pure Nothing
    _     -> Just <$> inner

--------------------------------------------------------------------------------
-- 2. Running DecoderT
--------------------------------------------------------------------------------

-- | Run a 'DecoderT' over an indexed buffer with 'defaultMaxDepth' (1024),
-- verifying that the entire document was consumed (no trailing tokens).
{-# INLINE runDecoderT #-}
runDecoderT :: Applicative m => PaddedBuffer -> StructuralIndex -> DecoderT m a -> m (Either JsonError a)
runDecoderT = runDecoderWithMaxDepthT defaultMaxDepth

-- | Run a 'DecoderT' with an explicit maximum container nesting depth.
{-# INLINE runDecoderWithMaxDepthT #-}
runDecoderWithMaxDepthT
  :: Applicative m
  => Int
  -> PaddedBuffer
  -> StructuralIndex
  -> DecoderT m a
  -> m (Either JsonError a)
runDecoderWithMaxDepthT (I# maxD#) (PaddedBuffer bs _ _) (StructuralIndex idxs (I# n#)) (DecoderT d) =
  d bs idxs n# maxD# 0#
    (\e -> pure (Left e))
    (\iEnd a ->
      if isTrue# (iEnd ==# n#)
        then pure (Right a)
        else pure (Left (TrailingTokens (I# (tokOffT# idxs iEnd)))))

-- | Run a 'DecoderT' over a 'PaddedBuffer' using a fresh immutable structural
-- index (100% re-entrant: effects in @m@ may safely decode nested JSON documents).
{-# INLINE decodeStreamT #-}
decodeStreamT :: Applicative m => PaddedBuffer -> DecoderT m a -> m (Either JsonError a)
decodeStreamT = decodeStreamWithMaxDepthT defaultMaxDepth

-- | Like 'decodeStreamT' with an explicit maximum nesting depth.
{-# INLINE decodeStreamWithMaxDepthT #-}
decodeStreamWithMaxDepthT :: Applicative m => Int -> PaddedBuffer -> DecoderT m a -> m (Either JsonError a)
decodeStreamWithMaxDepthT maxD pb dec =
  case indexBuffer defaultBackend pb of
    Left e     -> pure (Left (ScanFailure e))
    Right idxs -> runDecoderWithMaxDepthT maxD pb idxs dec

-- | One-shot effectful decoding from a strict UTF-8 'BS.ByteString' via 'FromJsonM'.
{-# INLINE decodeT #-}
decodeT :: (Monad m, FromJsonM m a) => BS.ByteString -> m (Either JsonError a)
decodeT bs = decodeStreamT (fromByteString bs) decodeJsonM

-- | Run a 'DecoderT' reusing a pre-allocated 'Parser' scratch workspace.
-- Note: do not re-enter the same 'Parser' recursively from inside @m@ while
-- this call is active; use 'decodeStreamT' when effects may recursively parse
-- additional JSON documents.
decodeWithT :: MonadIO m => Parser -> PaddedBuffer -> DecoderT m a -> m (Either JsonError a)
decodeWithT parser pb dec = do
  eIdx <- liftIO (indexWithParser parser pb)
  case eIdx of
    Left e     -> pure (Left (ScanFailure e))
    Right idxs -> runDecoderT pb idxs dec

--------------------------------------------------------------------------------
-- 3. Effectful streaming container combinators
--------------------------------------------------------------------------------

-- | Effectful streaming left fold over a JSON array (attaches 'PathIndex' on error).
{-# INLINE withArrayFoldT #-}
withArrayFoldT :: Monad m => (b -> DecoderT m b) -> b -> DecoderT m b
withArrayFoldT step acc0 = DecoderT $ \bs idxs n remD i0 kf ks ->
  if isTrue# (i0 >=# n)
    then kf UnexpectedEOF
    else if isTrue# (tokByteT# bs idxs i0 /=# 0x5B#) -- '['
      then kf (ExpectedChar '[' (I# (tokOffT# idxs i0)))
      else if isTrue# (remD <=# 0#)
        then kf (MaxDepthExceeded defaultMaxDepth)
        else
          let !i1    = i0 +# 1#
              !remD' = remD -# 1#
          in if isTrue# (i1 >=# n)
               then kf UnexpectedEOF
               else if isTrue# (tokByteT# bs idxs i1 ==# 0x5D#) -- ']'
                 then ks (i1 +# 1#) acc0
                 else go bs idxs n remD' i1 0# acc0 kf ks
  where
    go bs idxs n remD' i idx# !acc kf ks =
      runDecoderT# (step acc) bs idxs n remD' i
        (\e -> kf (prependPath (PathIndex (I# idx#)) e))
        (\i1 !acc' ->
          if isTrue# (i1 >=# n)
            then kf UnexpectedEOF
            else case tokByteT# bs idxs i1 of
              0x2C# -> go bs idxs n remD' (i1 +# 1#) (idx# +# 1#) acc' kf ks -- ','
              0x5D# -> ks (i1 +# 1#) acc'                                    -- ']'
              _     -> kf (ExpectedChar ']' (I# (tokOffT# idxs i1))))

-- | Effectful single-pass streaming object visitor (attaches 'PathKey' on error).
{-# INLINE withObjectT #-}
withObjectT
  :: Monad m
  => b
  -> (RawKey -> b -> DecoderT m b)
  -> (b -> Either JsonError a)
  -> DecoderT m a
withObjectT acc0 onField finish = DecoderT $ \bs idxs n remD i0 kf ks ->
  if isTrue# (i0 >=# n)
    then kf UnexpectedEOF
    else if isTrue# (tokByteT# bs idxs i0 /=# 0x7B#) -- '{'
      then kf (ExpectedChar '{' (I# (tokOffT# idxs i0)))
      else if isTrue# (remD <=# 0#)
        then kf (MaxDepthExceeded defaultMaxDepth)
        else
          let !i1    = i0 +# 1#
              !remD' = remD -# 1#
          in if isTrue# (i1 >=# n)
               then kf UnexpectedEOF
               else if isTrue# (tokByteT# bs idxs i1 ==# 0x7D#) -- '}'
                 then case finish acc0 of
                        Left e  -> kf e
                        Right a -> ks (i1 +# 1#) a
                 else go bs idxs n remD' i1 acc0 kf ks
  where
    go bs idxs n remD' i !acc kf ks =
      if isTrue# (i +# 1# >=# n)
        then kf UnexpectedEOF
        else
          let !kOff = tokOffT# idxs i
              !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
          in if isTrue# (kb /=# 0x22#) -- '"'
               then kf (ExpectedChar '"' (I# kOff))
               else
                 let !kStart = kOff +# 1#
                     !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                     !kLen = kEnd -# kStart
                     !colonIdx = i +# 1#
                 in if isTrue# (tokByteT# bs idxs colonIdx /=# 0x3A#) -- ':'
                      then kf (ExpectedChar ':' (I# (tokOffT# idxs colonIdx)))
                      else
                        let !rawKey = RawKey bs kOff kStart kLen kHasEsc
                        in runDecoderT# (onField rawKey acc) bs idxs n remD' (colonIdx +# 1#)
                             (\e -> kf (prependRawKeyT rawKey e))
                             (\iNext !acc' ->
                               if isTrue# (iNext >=# n)
                                 then kf UnexpectedEOF
                                 else case tokByteT# bs idxs iNext of
                                   0x2C# -> go bs idxs n remD' (iNext +# 1#) acc' kf ks -- ','
                                   0x7D# -> case finish acc' of                          -- '}'
                                              Left e  -> kf e
                                              Right a -> ks (iNext +# 1#) a
                                   _     -> kf (ExpectedChar '}' (I# (tokOffT# idxs iNext))))

-- | Variant of 'withObjectT' when the accumulator is already the final result.
{-# INLINE withObjectFieldsT #-}
withObjectFieldsT :: Monad m => b -> (RawKey -> b -> DecoderT m b) -> DecoderT m b
withObjectFieldsT acc0 onField = withObjectT acc0 onField Right

-- | Effectful single-field extractor using a 'SBS.ShortByteString' key.
{-# INLINE atFieldShortT #-}
atFieldShortT :: Monad m => SBS.ShortByteString -> DecoderT m a -> DecoderT m a
atFieldShortT !keySbs valDec =
  withObjectT Nothing
    (\k acc ->
      if eqKeyShort keySbs k
        then Just <$> valDec
        else liftDecoder skipValue >> pure acc)
    (\case
      Just a  -> Right a
      Nothing -> Left (MissingField (TE.decodeUtf8With (\_ _ -> Just '\xFFFD') (SBS.fromShort keySbs))))

-- | Effectful single-field extractor skipping all sibling fields.
{-# INLINE atFieldT #-}
atFieldT :: Monad m => BS.ByteString -> DecoderT m a -> DecoderT m a
atFieldT key valDec = atFieldShortT (SBS.toShort key) valDec

-- | Effectful single-element array extractor skipping all other indices.
{-# INLINE atIndexT #-}
atIndexT :: Monad m => Int -> DecoderT m a -> DecoderT m a
atIndexT targetIdx elemDec
  | targetIdx < 0 = failDecoderT (IndexOutOfBounds targetIdx 0)
  | otherwise = do
      (!len, mRes) <- withArrayFoldT step (0 :: Int, Nothing)
      case mRes of
        Just a  -> pure a
        Nothing -> failDecoderT (IndexOutOfBounds targetIdx len)
  where
    step (!idx, mAcc)
      | idx == targetIdx = (\ !a -> (idx + 1, Just a)) <$> elemDec
      | otherwise        = liftDecoder skipValue >> pure (idx + 1, mAcc)

--------------------------------------------------------------------------------
-- 4. Effectful single-pass ObjectQueryT (pure SmallArray -> multi-shot safe!)
--------------------------------------------------------------------------------

data SlotSpecT m = SlotSpecT ![T.Text] !Bool !(DecoderT m Any)

-- | Effectful Applicative multi-field query compiling shared nested paths into
-- a single prefix trie. Uses a pure immutable 'SA.SmallArray' per object so it
-- remains sound even for multi-shot monads such as @[]@ or @LogicT@.
data ObjectQueryT m a = ObjectQueryT
  !Int
  !([SlotSpecT m] -> [SlotSpecT m])
  !(Int -> SA.SmallArray (FieldSlot Any) -> Either JsonError a)

instance Functor (ObjectQueryT m) where
  {-# INLINE fmap #-}
  fmap f (ObjectQueryT n s r) = ObjectQueryT n s (\off arr -> f <$> r off arr)

instance Applicative (ObjectQueryT m) where
  {-# INLINE pure #-}
  pure a = ObjectQueryT 0 id (\_ _ -> Right a)
  {-# INLINE (<*>) #-}
  ObjectQueryT n1 s1 r1 <*> ObjectQueryT n2 s2 r2 =
    ObjectQueryT (n1 + n2) (s1 . s2) $ \off arr ->
      case r1 off arr of
        Left e  -> Left e
        Right f -> case r2 (off + n1) arr of
          Left e  -> Left e
          Right a -> Right (f a)

{-# INLINE fieldT #-}
fieldT :: forall a m. FromJson a => T.Text -> ObjectQueryT m a
fieldT k = fieldWithT k (liftDecoder decodeJson)

{-# INLINE fieldOptT #-}
fieldOptT :: forall a m. (Monad m, FromJson a) => T.Text -> ObjectQueryT m (Maybe a)
fieldOptT k = fieldOptWithT k (liftDecoder decodeJson)

{-# INLINE fieldDefaultT #-}
fieldDefaultT :: forall a m. (Monad m, FromJson a) => T.Text -> a -> ObjectQueryT m a
fieldDefaultT k def = fieldDefaultWithT k def (liftDecoder decodeJson)

{-# INLINE fieldPathT #-}
fieldPathT :: forall a m. FromJson a => [T.Text] -> ObjectQueryT m a
fieldPathT ks = fieldPathWithT ks (liftDecoder decodeJson)

{-# INLINE fieldOptPathT #-}
fieldOptPathT :: forall a m. (Monad m, FromJson a) => [T.Text] -> ObjectQueryT m (Maybe a)
fieldOptPathT ks = fieldOptPathWithT ks (liftDecoder decodeJson)

{-# INLINE fieldDefaultPathT #-}
fieldDefaultPathT :: forall a m. (Monad m, FromJson a) => [T.Text] -> a -> ObjectQueryT m a
fieldDefaultPathT ks def = fieldDefaultPathWithT ks def (liftDecoder decodeJson)

{-# INLINE fieldWithT #-}
fieldWithT :: T.Text -> DecoderT m a -> ObjectQueryT m a
fieldWithT k = fieldPathWithT [k]

{-# INLINE fieldOptWithT #-}
fieldOptWithT :: Monad m => T.Text -> DecoderT m a -> ObjectQueryT m (Maybe a)
fieldOptWithT k = fieldOptPathWithT [k]

{-# INLINE fieldDefaultWithT #-}
fieldDefaultWithT :: Monad m => T.Text -> a -> DecoderT m a -> ObjectQueryT m a
fieldDefaultWithT k def = fieldDefaultPathWithT [k] def

fieldPathWithT :: [T.Text] -> DecoderT m a -> ObjectQueryT m a
fieldPathWithT ks dec =
  let !label = T.intercalate "." ks
      !spec  = SlotSpecT ks False (unsafeCoerce <$> dec)
  in ObjectQueryT 1 (spec :) $ \off arr ->
       case SA.indexSmallArray arr off of
         FieldMissing   -> Left (MissingField label)
         FieldPresent v -> Right (unsafeCoerce v)

fieldOptPathWithT :: Monad m => [T.Text] -> DecoderT m a -> ObjectQueryT m (Maybe a)
fieldOptPathWithT ks dec =
  let !spec = SlotSpecT ks True (unsafeCoerce <$> decodeNullableT dec)
  in ObjectQueryT 1 (spec :) $ \off arr ->
       case SA.indexSmallArray arr off of
         FieldMissing   -> Right Nothing
         FieldPresent v -> Right (unsafeCoerce v)

fieldDefaultPathWithT :: Monad m => [T.Text] -> a -> DecoderT m a -> ObjectQueryT m a
fieldDefaultPathWithT ks def dec =
  let !spec = SlotSpecT ks True (unsafeCoerce <$> decodeNullableT dec)
  in ObjectQueryT 1 (spec :) $ \off arr ->
       case SA.indexSmallArray arr off of
         FieldMissing   -> Right def
         FieldPresent v -> case unsafeCoerce v of
           Nothing -> Right def
           Just a  -> Right a

nestedT :: T.Text -> ObjectQueryT m a -> ObjectQueryT m a
nestedT k (ObjectQueryT n specsD readFn) =
  ObjectQueryT n (map (\(SlotSpecT ps opt d) -> SlotSpecT (k : ps) opt d) (specsD []) ++) readFn

data QueryActionT m
  = QLeafOneT   !Int !(DecoderT m Any)
  | QSubObjectT !Bool ![Int] !(QueryTrieT m)
  | QMultiT     ![QueryActionT m]

data QueryTrieT m
  = TrieNilT
  | TrieConsT {-# UNPACK #-} !SBS.ShortByteString !(QueryActionT m) !(QueryTrieT m)

compileTrieT :: [SlotSpecT m] -> QueryTrieT m
compileTrieT = annotateSlots . foldl' insertSlot TrieNilT . zip [0..]
  where
    annotateSlots TrieNilT = TrieNilT
    annotateSlots (TrieConsT k act rest) =
      TrieConsT k (annotateAct act) (annotateSlots rest)

    annotateAct a@(QLeafOneT _ _) = a
    annotateAct (QSubObjectT allOpt _ sub) =
      let !sub'  = annotateSlots sub
          !slots = collectTrieSlots sub'
      in QSubObjectT allOpt slots sub'
    annotateAct (QMultiT acts) = QMultiT (map annotateAct acts)

    collectTrieSlots TrieNilT = []
    collectTrieSlots (TrieConsT _ act rest) = collectActSlots act ++ collectTrieSlots rest

    collectActSlots (QLeafOneT i _)         = [i]
    collectActSlots (QSubObjectT _ slots _) = slots
    collectActSlots (QMultiT acts)          = concatMap collectActSlots acts

    insertSlot trie (idx, SlotSpecT path opt dec) = insertPath path opt idx dec trie

    insertPath [] _ _ _ t = t
    insertPath [k] _ idx dec trie =
      upsertEntry (SBS.toShort (TE.encodeUtf8 k)) (QLeafOneT idx dec) trie
    insertPath (k:ks) opt idx dec trie =
      upsertNested (SBS.toShort (TE.encodeUtf8 k)) ks opt idx dec trie

    upsertEntry k act TrieNilT = TrieConsT k act TrieNilT
    upsertEntry k act (TrieConsT k' act' rest)
      | k == k'   = TrieConsT k' (mergeAction act' act) rest
      | otherwise = TrieConsT k' act' (upsertEntry k act rest)

    upsertNested k ks opt idx dec TrieNilT =
      TrieConsT k (QSubObjectT opt [] (insertPath ks opt idx dec TrieNilT)) TrieNilT
    upsertNested k ks opt idx dec (TrieConsT k' act' rest)
      | k == k'   = TrieConsT k' (mergeNested act' ks opt idx dec) rest
      | otherwise = TrieConsT k' act' (upsertNested k ks opt idx dec rest)

    mergeNested (QSubObjectT allOpt _ sub) ks opt idx dec =
      QSubObjectT (allOpt && opt) [] (insertPath ks opt idx dec sub)
    mergeNested other ks opt idx dec =
      mergeAction other (QSubObjectT opt [] (insertPath ks opt idx dec TrieNilT))

    mergeAction (QMultiT as) (QMultiT bs) = QMultiT (as ++ bs)
    mergeAction (QMultiT as) b            = QMultiT (as ++ [b])
    mergeAction a            (QMultiT bs) = QMultiT (a : bs)
    mergeAction a            b            = QMultiT [a, b]

{-# INLINE setSlotPure #-}
setSlotPure :: Int -> FieldSlot Any -> SA.SmallArray (FieldSlot Any) -> SA.SmallArray (FieldSlot Any)
setSlotPure !idx !val !arr = SA.runSmallArray $ do
  marr <- SA.thawSmallArray arr 0 (SA.sizeofSmallArray arr)
  SA.writeSmallArray marr idx val
  pure marr

clearSlotsPure :: [Int] -> SA.SmallArray (FieldSlot Any) -> SA.SmallArray (FieldSlot Any)
clearSlotsPure [] !arr = arr
clearSlotsPure idxs !arr = SA.runSmallArray $ do
  marr <- SA.thawSmallArray arr 0 (SA.sizeofSmallArray arr)
  mapM_ (\idx -> SA.writeSmallArray marr idx FieldMissing) idxs
  pure marr

-- | Compile an 'ObjectQueryT' into a single-pass effectful 'DecoderT'.
runObjectQueryT :: forall m a. Monad m => ObjectQueryT m a -> DecoderT m a
runObjectQueryT (ObjectQueryT nSlots specsD readFn) =
  let !trie    = compileTrieT (specsD [])
      !initArr = SA.smallArrayFromListN nSlots (replicate nSlots FieldMissing)
  in if nSlots == 0
       then withObjectT () (\_ () -> liftDecoder skipValue) (\() -> readFn 0 initArr)
       else walkObject trie initArr (readFn 0)
  where
    walkObject
      :: QueryTrieT m
      -> SA.SmallArray (FieldSlot Any)
      -> (SA.SmallArray (FieldSlot Any) -> Either JsonError r)
      -> DecoderT m r
    walkObject !trie !arr0 finish =
      withObjectT arr0 (\rk !arr -> matchTrie rk trie arr) finish

    matchTrie !_  TrieNilT !arr = liftDecoder skipValue >> pure arr
    matchTrie !rk (TrieConsT k act rest) !arr
      | eqKeyShort k rk = runAction act arr
      | otherwise       = matchTrie rk rest arr

    runAction (QLeafOneT slotIdx dec) !arr =
      (\ !v -> setSlotPure slotIdx (FieldPresent v) arr) <$> dec
    runAction (QSubObjectT allOpt childSlots subTrie) !arr
      | allOpt =
          let !arrCleared = clearSlotsPure childSlots arr
          in do
            ty <- liftDecoder peekType
            case ty of
              JNull -> liftDecoder skipValue >> pure arrCleared
              _     -> walkObject subTrie arrCleared Right
      | otherwise =
          let !arrCleared = clearSlotsPure childSlots arr
          in walkObject subTrie arrCleared Right
    runAction (QMultiT [])     !arr = liftDecoder skipValue >> pure arr
    runAction (QMultiT [a])    !arr = runAction a arr
    runAction (QMultiT (a:as)) !arr = do
      !arr' <- lookAheadT (runAction a arr)
      runAction (QMultiT as) arr'

--------------------------------------------------------------------------------
-- 5. Effectful streaming FoldM (Control.Foldl.FoldM pattern, zero extra deps)
--------------------------------------------------------------------------------

data StrictPairM a b = StrictPairM !a !b

-- | An effectful composable single-pass left fold consuming @a@ in monad @m@
-- and producing @b@.
data FoldM m a b = forall s. FoldM !(s -> a -> m s) !(m s) !(s -> m b)

instance Monad m => Functor (FoldM m a) where
  {-# INLINE fmap #-}
  fmap f (FoldM step begin done) = FoldM step begin (\s -> f <$> done s)

instance Monad m => Applicative (FoldM m a) where
  {-# INLINE pure #-}
  pure b = FoldM (\() _ -> pure ()) (pure ()) (\() -> pure b)
  {-# INLINE (<*>) #-}
  FoldM stepL beginL doneL <*> FoldM stepR beginR doneR =
    FoldM
      (\(StrictPairM !xL !xR) !a -> do
          !xL' <- stepL xL a
          !xR' <- stepR xR a
          pure (StrictPairM xL' xR'))
      (StrictPairM <$> beginL <*> beginR)
      (\(StrictPairM !xL !xR) -> doneL xL <*> doneR xR)

instance (Monad m, Semigroup b) => Semigroup (FoldM m a b) where
  {-# INLINE (<>) #-}
  (<>) = liftA2 (<>)

instance (Monad m, Monoid b) => Monoid (FoldM m a b) where
  {-# INLINE mempty #-}
  mempty = pure mempty

-- | Lift any pure 'Fold' (e.g. 'Data.Talos.Fold.lengthF', 'Data.Talos.Fold.meanByF')
-- into an effectful 'FoldM'.
{-# INLINE generalizeFold #-}
generalizeFold :: Monad m => Fold a b -> FoldM m a b
generalizeFold (Fold step begin done) =
  FoldM (\ !s !a -> pure $! step s a) (pure begin) (pure . done)

-- | Execute a 'FoldM' over any pure list or 'Foldable'.
{-# INLINE foldListM #-}
foldListM :: (Monad m, Foldable t) => FoldM m a b -> t a -> m b
foldListM (FoldM step begin done) xs = do
  s0 <- begin
  sF <- go s0 (foldr (:) [] xs)
  done sF
  where
    go !s []     = pure s
    go !s (a:as) = step s a >>= \ !s' -> go s' as

-- | Contravariantly map the input of a 'FoldM'.
{-# INLINE premapFM #-}
premapFM :: (a -> b) -> FoldM m b c -> FoldM m a c
premapFM f (FoldM step begin done) =
  FoldM (\ !s !a -> step s (f a)) begin done

-- | Feed only elements matching a predicate into a 'FoldM'.
{-# INLINE filterFM #-}
filterFM :: Monad m => (a -> Bool) -> FoldM m a b -> FoldM m a b
filterFM p (FoldM step begin done) =
  FoldM (\ !s !a -> if p a then step s a else pure s) begin done

-- | Execute an effectful sink action on every streamed element (e.g. DB insert, logging).
{-# INLINE mapM_F #-}
mapM_F :: Monad m => (a -> m ()) -> FoldM m a ()
mapM_F f = FoldM (\() !a -> f a) (pure ()) (\() -> pure ())

-- | Stream a JSON array directly through an effectful 'FoldM' in one pass.
{-# INLINE foldArrayM #-}
foldArrayM :: Monad m => DecoderT m a -> FoldM m a b -> DecoderT m b
foldArrayM elemDec (FoldM step begin done) = do
  s0 <- lift begin
  sF <- withArrayFoldT (\ !s -> elemDec >>= \ !a -> lift (step s a)) s0
  lift (done sF)

-- | Navigate to object field @key@ (skipping siblings) and stream its array
-- through an effectful 'FoldM'.
{-# INLINE foldFieldM #-}
foldFieldM :: Monad m => BS.ByteString -> DecoderT m a -> FoldM m a b -> DecoderT m b
foldFieldM key elemDec fld = atFieldT key (foldArrayM elemDec fld)
