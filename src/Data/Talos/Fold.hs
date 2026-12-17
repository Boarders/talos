{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Composable, zero-dependency, single-pass streaming folds modeled on
-- Gabriel Gonzalez's @foldl@ pattern, fused directly into @talos@'s On-Demand
-- cursor ('withArrayFold') and NDJSON streaming engine ('Data.Talos.Stream').
--
-- Because 'Fold' is an 'Applicative' with strict internal accumulators and
-- @INLINE@ combinators, GHC fuses multiple aggregations into a single tight
-- pass over a JSON array or NDJSON stream without allocating intermediate lists:
--
-- @
-- -- Compute count, mean, and top tweet in ONE single streaming pass:
-- decodeTweetStats :: Decoder (Int, Double, Maybe TopTweet)
-- decodeTweetStats = foldField "statuses" decodeJson $
--   (,,) \<$\> lengthF
--        \<*\> meanByF (fromIntegral . retweet_count)
--        \<*\> maximumByF retweet_count
-- @
module Data.Talos.Fold
  ( -- * Core composable strict left fold
    Fold(..)
  , foldList
    -- * Fold combinators & transformers
  , premapF
  , filterF
  , handlesF
    -- * Built-in streaming aggregations
  , lengthF
  , nullF
  , sumF
  , sumByF
  , productF
  , meanF
  , meanByF
  , minimumF
  , maximumF
  , minimumByF
  , maximumByF
  , anyF
  , allF
  , elemF
  , headF
  , lastF
  , findF
  , toListF
  , mconcatF
  , foldMapF
    -- * Running Folds over JSON arrays, fields, pointers & NDJSON streams
  , foldArray
  , foldField
  , foldPointer
  , foldManyF
  , foldManyWithF
  , foldNdjsonSourceF
  , foldNdjsonHandleF
  , foldNdjsonFileF
  ) where

import qualified Data.ByteString as BS
import Data.Foldable (foldl')
import Data.Talos.Decode (PaddedBuffer, Parser)
import Data.Talos.Error (JsonError)
import Data.Talos.OnDemand (Decoder, atField, withArrayFold)
import Data.Talos.Pointer (atPointerText)
import Data.Talos.Stream
  ( foldMany, foldManyWith, foldNdjsonFile, foldNdjsonHandle, foldNdjsonSource )
import qualified Data.Text as T
import System.IO (Handle)

--------------------------------------------------------------------------------
-- Strict internal accumulator types (unbox cleanly under GHC -O2)
--------------------------------------------------------------------------------

data StrictPair a b = StrictPair !a !b

data StrictMaybe a = SNothing | SJust !a

--------------------------------------------------------------------------------
-- Core Fold type (Gabriel Gonzalez's foldl pattern, zero dependencies)
--------------------------------------------------------------------------------

-- | A strict, composable single-pass left fold consuming inputs of type @a@
-- and producing a final summary of type @b@.
--
-- The constructor is exported so external fold libraries (such as
-- @Control.Foldl@) can adapt in one line:
-- @fromControlFoldl (L.Fold step begin done) = Fold step begin done@.
data Fold a b = forall s. Fold !(s -> a -> s) !s !(s -> b)

instance Functor (Fold a) where
  {-# INLINE fmap #-}
  fmap f (Fold step begin done) = Fold step begin (f . done)

instance Applicative (Fold a) where
  {-# INLINE pure #-}
  pure b = Fold (\() _ -> ()) () (\() -> b)
  {-# INLINE (<*>) #-}
  Fold stepL beginL doneL <*> Fold stepR beginR doneR =
    Fold
      (\(StrictPair !xL !xR) !a -> StrictPair (stepL xL a) (stepR xR a))
      (StrictPair beginL beginR)
      (\(StrictPair !xL !xR) -> doneL xL (doneR xR))

instance Semigroup b => Semigroup (Fold a b) where
  {-# INLINE (<>) #-}
  (<>) = liftA2 (<>)

instance Monoid b => Monoid (Fold a b) where
  {-# INLINE mempty #-}
  mempty = pure mempty

-- | Execute a 'Fold' over any pure 'Foldable' container (useful for testing
-- streaming-vs-materialized equivalence).
{-# INLINE foldList #-}
foldList :: Foldable t => Fold a b -> t a -> b
foldList (Fold step begin done) xs = done (foldl' step begin xs)

--------------------------------------------------------------------------------
-- Fold transformers
--------------------------------------------------------------------------------

-- | Contravariantly map the input of a 'Fold' (equivalent to @Foldl.premap@).
{-# INLINE premapF #-}
premapF :: (a -> b) -> Fold b c -> Fold a c
premapF f (Fold step begin done) =
  Fold (\ !s !a -> step s (f a)) begin done

-- | Only feed elements satisfying a predicate into the inner 'Fold'.
{-# INLINE filterF #-}
filterF :: (a -> Bool) -> Fold a b -> Fold a b
filterF p (Fold step begin done) =
  Fold (\ !s !a -> if p a then step s a else s) begin done

-- | Feed only @Just@ values from a projection into the inner 'Fold'.
{-# INLINE handlesF #-}
handlesF :: (a -> Maybe b) -> Fold b c -> Fold a c
handlesF f (Fold step begin done) =
  Fold (\ !s !a -> case f a of { Nothing -> s; Just !b -> step s b }) begin done

--------------------------------------------------------------------------------
-- Built-in zero-allocation strict Folds
--------------------------------------------------------------------------------

-- | Count the number of elements.
{-# INLINE lengthF #-}
lengthF :: Fold a Int
lengthF = Fold (\ !n _ -> n + 1) (0 :: Int) id

-- | 'True' if zero elements were seen.
{-# INLINE nullF #-}
nullF :: Fold a Bool
nullF = Fold (\_ _ -> False) True id

-- | Strict sum of numeric elements.
{-# INLINE sumF #-}
sumF :: Num a => Fold a a
sumF = Fold (\ !acc !x -> acc + x) 0 id

-- | Strict sum of a projected numeric field (e.g. @sumByF x@).
{-# INLINE sumByF #-}
sumByF :: Num b => (a -> b) -> Fold a b
sumByF f = Fold (\ !acc !a -> acc + f a) 0 id

-- | Strict product of numeric elements.
{-# INLINE productF #-}
productF :: Num a => Fold a a
productF = Fold (\ !acc !x -> acc * x) 1 id

-- | Single-pass arithmetic mean of 'Double' elements (returns @Nothing@ when empty).
{-# INLINE meanF #-}
meanF :: Fold Double (Maybe Double)
meanF = Fold step (StrictPair (0.0 :: Double) (0 :: Int)) done
  where
    step (StrictPair !s !n) !x = StrictPair (s + x) (n + 1)
    done (StrictPair !s !n)
      | n == 0    = Nothing
      | otherwise = Just (s / fromIntegral n)

-- | Single-pass arithmetic mean of a projected 'Double' field.
{-# INLINE meanByF #-}
meanByF :: (a -> Double) -> Fold a (Maybe Double)
meanByF f = premapF f meanF

-- | Minimum element (returns @Nothing@ when empty).
{-# INLINE minimumF #-}
minimumF :: Ord a => Fold a (Maybe a)
minimumF = Fold step SNothing toMaybe
  where
    step SNothing   !a = SJust a
    step (SJust !b) !a = if a < b then SJust a else SJust b
    toMaybe SNothing  = Nothing
    toMaybe (SJust a) = Just a

-- | Maximum element (returns @Nothing@ when empty).
{-# INLINE maximumF #-}
maximumF :: Ord a => Fold a (Maybe a)
maximumF = Fold step SNothing toMaybe
  where
    step SNothing   !a = SJust a
    step (SJust !b) !a = if a > b then SJust a else SJust b
    toMaybe SNothing  = Nothing
    toMaybe (SJust a) = Just a

-- | Minimum element according to a key projection (e.g. @minimumByF latencyMs@).
{-# INLINE minimumByF #-}
minimumByF :: Ord k => (a -> k) -> Fold a (Maybe a)
minimumByF keyFn = Fold step SNothing done
  where
    step SNothing                  !a = let !k = keyFn a in SJust (StrictPair k a)
    step cur@(SJust (StrictPair !kb _)) !a =
      let !ka = keyFn a
      in if ka < kb then SJust (StrictPair ka a) else cur
    done SNothing                    = Nothing
    done (SJust (StrictPair _ a))    = Just a

-- | Maximum element according to a key projection (e.g. @maximumByF retweet_count@).
-- Caches the winning key strictly alongside the element so @keyFn@ is computed
-- once per element.
{-# INLINE maximumByF #-}
maximumByF :: Ord k => (a -> k) -> Fold a (Maybe a)
maximumByF keyFn = Fold step SNothing done
  where
    step SNothing                  !a = let !k = keyFn a in SJust (StrictPair k a)
    step cur@(SJust (StrictPair !kb _)) !a =
      let !ka = keyFn a
      in if ka > kb then SJust (StrictPair ka a) else cur
    done SNothing                    = Nothing
    done (SJust (StrictPair _ a))    = Just a

-- | 'True' if any element satisfies the predicate.
{-# INLINE anyF #-}
anyF :: (a -> Bool) -> Fold a Bool
anyF p = Fold (\ !acc !a -> acc || p a) False id

-- | 'True' if all elements satisfy the predicate.
{-# INLINE allF #-}
allF :: (a -> Bool) -> Fold a Bool
allF p = Fold (\ !acc !a -> acc && p a) True id

-- | 'True' if the target element appears in the stream.
{-# INLINE elemF #-}
elemF :: Eq a => a -> Fold a Bool
elemF target = anyF (== target)

-- | First element seen (returns @Nothing@ when empty).
{-# INLINE headF #-}
headF :: Fold a (Maybe a)
headF = Fold step SNothing toMaybe
  where
    step SNothing !a = SJust a
    step cur      _  = cur
    toMaybe SNothing  = Nothing
    toMaybe (SJust a) = Just a

-- | Last element seen (returns @Nothing@ when empty).
{-# INLINE lastF #-}
lastF :: Fold a (Maybe a)
lastF = Fold (\_ !a -> SJust a) SNothing toMaybe
  where
    toMaybe SNothing  = Nothing
    toMaybe (SJust a) = Just a

-- | First element matching a predicate.
{-# INLINE findF #-}
findF :: (a -> Bool) -> Fold a (Maybe a)
findF p = filterF p headF

-- | Materialize all streamed elements in order (useful when combined with 'filterF').
{-# INLINE toListF #-}
toListF :: Fold a [a]
toListF = Fold (\acc a -> a : acc) [] reverse

-- | Monoidal concatenation of streamed elements.
{-# INLINE mconcatF #-}
mconcatF :: Monoid a => Fold a a
mconcatF = Fold (\ !acc !a -> acc <> a) mempty id

-- | Map each element into a 'Monoid' and combine strictly.
{-# INLINE foldMapF #-}
foldMapF :: Monoid m => (a -> m) -> Fold a m
foldMapF f = Fold (\ !acc !a -> acc <> f a) mempty id

--------------------------------------------------------------------------------
-- Streaming JSON runners (fuse Fold directly into On-Demand & NDJSON)
--------------------------------------------------------------------------------

-- | Stream a JSON array directly through a 'Fold' in one pass without
-- allocating an intermediate list.
{-# INLINE foldArray #-}
foldArray :: Decoder a -> Fold a b -> Decoder b
foldArray elemDec (Fold step begin done) =
  done <$> withArrayFold (\ !s -> (\ !a -> step s a) <$> elemDec) begin

-- | Navigate to object field @key@ (skipping all siblings) and stream its JSON
-- array value directly through a 'Fold'.
{-# INLINE foldField #-}
foldField :: BS.ByteString -> Decoder a -> Fold a b -> Decoder b
foldField key elemDec fld = atField key (foldArray elemDec fld)

-- | Navigate to an RFC 6901 JSON Pointer and stream the target JSON array
-- directly through a 'Fold'.
{-# INLINE foldPointer #-}
foldPointer :: T.Text -> Decoder a -> Fold a b -> Decoder b
foldPointer ptr elemDec fld = atPointerText ptr (foldArray elemDec fld)

-- | Stream all whitespace/newline-delimited JSON documents in a 'PaddedBuffer'
-- through a 'Fold' in a single SIMD structural scan pass (pure).
{-# INLINE foldManyF #-}
foldManyF :: PaddedBuffer -> Decoder a -> Fold a b -> Either JsonError b
foldManyF pb dec (Fold step begin done) =
  done <$> foldMany pb dec step begin

-- | Stream all NDJSON documents in a 'PaddedBuffer' through a 'Fold', reusing
-- a pre-allocated 'Parser'.
{-# INLINE foldManyWithF #-}
foldManyWithF :: Parser -> PaddedBuffer -> Decoder a -> Fold a b -> IO (Either JsonError b)
foldManyWithF parser pb dec (Fold step begin done) =
  fmap done <$> foldManyWith parser pb dec (\ !s !a -> pure $! step s a) begin

-- | Transport-agnostic bounded-memory NDJSON 'Fold' over any pull source
-- returning 'BS.empty' on EOF (e.g. @Socket.recv sock 65536@ or HTTP body chunks).
{-# INLINE foldNdjsonSourceF #-}
foldNdjsonSourceF :: IO BS.ByteString -> Decoder a -> Fold a b -> IO (Either JsonError b)
foldNdjsonSourceF pull dec (Fold step begin done) =
  fmap done <$> foldNdjsonSource pull dec (\ !s !a -> pure $! step s a) begin

-- | Stream an NDJSON 'Handle' in bounded-memory batches through a 'Fold'.
{-# INLINE foldNdjsonHandleF #-}
foldNdjsonHandleF :: Int -> Handle -> Decoder a -> Fold a b -> IO (Either JsonError b)
foldNdjsonHandleF batchSz h dec (Fold step begin done) =
  fmap done <$> foldNdjsonHandle batchSz h dec (\ !s !a -> pure $! step s a) begin

-- | Stream an NDJSON file in bounded 1 MiB batches through a 'Fold' in O(1) memory.
{-# INLINE foldNdjsonFileF #-}
foldNdjsonFileF :: FilePath -> Decoder a -> Fold a b -> IO (Either JsonError b)
foldNdjsonFileF path dec (Fold step begin done) =
  fmap done <$> foldNdjsonFile path dec (\ !s !a -> pure $! step s a) begin
