{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Layer 2: Serde-like type-directed JSON decoding built strictly on top of
-- 'Data.Talos.OnDemand'.
--
-- Decouples data format traversal (structural scan + On-Demand cursor) from Haskell
-- target types via 'FromJson', avoiding any intermediate DOM / @Value@ AST.
--
-- Supports:
--   * Top-level entrypoints ('decode', 'decodePadded', reusable 'Parser' via 'decodeWith')
--   * Complete standard library instances (@base@, @text@, @containers@, @vector@,
--     @unordered-containers@, @time@, @scientific@) — no orphan instances needed
--   * Full 'GHC.Generics' derivation (@V1@, @U1@, unary, positional, records,
--     enums, and all 5 'SumEncoding' strategies) including @deriving via (Generically a)@
module Data.Talos.Decode
  ( -- * Reusable parser handle
    PaddedBuffer
  , Parser
  , newParser
  , newParserWithBackend
  , indexWithParser
    -- * Type-directed decoding
  , FromJson(..)
  , FromJsonKey(..)
  , decode
  , decodeLazy
  , decodeFromText
  , decodeFile
  , decodeHandle
  , decodeSource
  , decodeWithMaxDepth
  , decodePadded
  , decodeWith
  , decodeStream
  , decodeStreamWith
  , decodeStreamWithMaxDepth
  , decodeStreamPadded
  , decodeStreamPaddedWithMaxDepth
  , mkRawJson
    -- * Field-slot helpers (shared by Generic and TH derivers)
  , FieldSlot(..)
  , FromJsonField(..)
    -- * Generic deriving machinery
  , GFromJson(..)
  , genericDecodeJson
  , genericDecodeJsonWith
    -- * Helpers re-used by TH deriver
  , decodeBoundedInt
  , decodeBoundedWord
  , consumeTagOnlyObject
  , decodeTaggedContents
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Short as SBS
import qualified Data.Fixed as Fixed
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import Data.Hashable (Hashable)
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Talos.Error (JsonError(..), ScanError)
import Data.Talos.Internal.Buffer (PaddedBuffer, fromByteString, readPaddedFile)
import Data.Talos.Internal.Scan
  ( ScanBackend(..), ScanWorkspace, StructuralIndex, defaultBackend
  , indexBuffer, indexBufferWith, newScanWorkspace
  )
import Data.Talos.OnDemand
  ( ArraySeq, Decoder, JsonType(..), RawKey, arrayElem, atField, currentOffset
  , decodeBool, decodeDouble, decodeFloat32, decodeInt, decodeInt64, decodeInteger
  , decodeNull, decodeNullable, decodeRawJson, decodeScientific, decodeText
  , decodeWord64, eqKey, eqKeyShort, failDecoder, lookAhead, peekType
  , rawKeyOffset, rawKeyToText, runArraySeq, runDecoder, runDecoderWithMaxDepth
  , skipValue, tryOrElse, withArrayFold, withObject, withObjectSingle
  , withObjectUnique
  )
import Data.Talos.Options
  ( Options(..), RawJson(..), SumEncoding(..), TaggedMaybe(..), defaultOptions )
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as M
import Data.Monoid (Dual(..), Product(..), Sum(..))
import Data.Ord (Down(..))
import Data.Proxy (Proxy(..))
import qualified Data.Scientific as Sci
import qualified Data.Semigroup as Semi
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Time as Time
import qualified Data.Time.Calendar as TimeCal
import qualified Data.Time.Format.ISO8601 as ISO8601
import qualified Data.Tree as Tree
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import qualified Data.Version as Ver
import Data.Void (Void)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics
import GHC.TypeLits (KnownSymbol, symbolVal)
import Numeric.Natural (Natural)
import System.IO (Handle)
import qualified Text.ParserCombinators.ReadP as ReadP

--------------------------------------------------------------------------------
-- Reusable Parser handle & top-level entrypoints
--------------------------------------------------------------------------------

-- | Reusable parser owning a pre-allocated structural scan index workspace
-- (analogous to @simdjson::ondemand::parser@). Reuse across documents on a
-- single thread to avoid allocating structural scan scratch memory per parse.
data Parser = Parser !ScanBackend !ScanWorkspace

-- | Create a reusable 'Parser' using the fastest structural scan backend available
-- (128-bit SIMD on GHC >= 10.0, 64-bit SWAR on older GHCs).
newParser :: Int -> IO Parser
newParser = newParserWithBackend defaultBackend

-- | Create a reusable 'Parser' with an explicitly chosen structural scan backend.
newParserWithBackend :: ScanBackend -> Int -> IO Parser
newParserWithBackend backend initialBytes =
  Parser backend <$> newScanWorkspace initialBytes

-- | Run structural scan indexing reusing the 'Parser'\'s scratch workspace.
{-# INLINE indexWithParser #-}
indexWithParser :: Parser -> PaddedBuffer -> IO (Either ScanError StructuralIndex)
indexWithParser (Parser backend ws) = indexBufferWith backend ws

-- | One-shot pure decoding from a strict UTF-8 'BS.ByteString'.
{-# INLINE decode #-}
decode :: FromJson a => BS.ByteString -> Either JsonError a
decode = decodePadded . fromByteString

-- | One-shot pure decoding from a lazy UTF-8 'LBS.ByteString'.
{-# INLINE decodeLazy #-}
decodeLazy :: FromJson a => LBS.ByteString -> Either JsonError a
decodeLazy = decode . LBS.toStrict

-- | One-shot pure decoding from a UTF-8 'T.Text' value.
{-# INLINE decodeFromText #-}
decodeFromText :: FromJson a => T.Text -> Either JsonError a
decodeFromText = decode . TE.encodeUtf8

-- | Read and decode a JSON file directly into a 64-byte-aligned 'PaddedBuffer'
-- (zero intermediate 'BS.ByteString' copy).
decodeFile :: FromJson a => FilePath -> IO (Either JsonError a)
decodeFile path = decodePadded <$> readPaddedFile path

-- | Read all remaining bytes from an open 'Handle' (e.g. @stdin@, pipe, or
-- @socketToHandle@) and decode a single JSON document.
decodeHandle :: FromJson a => Handle -> IO (Either JsonError a)
decodeHandle h = decode <$> BS.hGetContents h

-- | Transport-agnostic single-document decoder consuming chunks from any pull
-- source returning 'BS.empty' on EOF (e.g. @Socket.recv sock 65536@, TLS
-- @recvData@, or @http-client@ @brRead@).
decodeSource :: FromJson a => IO BS.ByteString -> IO (Either JsonError a)
decodeSource pull = go []
  where
    go acc = do
      chunk <- pull
      if BS.null chunk
        then pure (decode (BS.concat (reverse acc)))
        else go (chunk : acc)

-- | One-shot pure decoding with an explicit maximum container nesting depth.
{-# INLINE decodeWithMaxDepth #-}
decodeWithMaxDepth :: FromJson a => Int -> BS.ByteString -> Either JsonError a
decodeWithMaxDepth maxD bs = decodeStreamWithMaxDepth maxD bs decodeJson

-- | One-shot pure decoding from an already-padded 'PaddedBuffer' (avoids input copy).
{-# INLINE decodePadded #-}
decodePadded :: FromJson a => PaddedBuffer -> Either JsonError a
decodePadded pb = decodeStreamPadded pb decodeJson

-- | Run any custom streaming 'Decoder' on a strict UTF-8 'BS.ByteString' (pure one-shot).
{-# INLINE decodeStream #-}
decodeStream :: BS.ByteString -> Decoder a -> Either JsonError a
decodeStream bs = decodeStreamPadded (fromByteString bs)

-- | Run any custom streaming 'Decoder' on a strict UTF-8 'BS.ByteString' with
-- an explicit maximum container nesting depth.
{-# INLINE decodeStreamWithMaxDepth #-}
decodeStreamWithMaxDepth :: Int -> BS.ByteString -> Decoder a -> Either JsonError a
decodeStreamWithMaxDepth maxD bs = decodeStreamPaddedWithMaxDepth maxD (fromByteString bs)

-- | Zero-copy pre-padded variant of 'decodeStream' operating on a 'PaddedBuffer'.
{-# INLINE decodeStreamPadded #-}
decodeStreamPadded :: PaddedBuffer -> Decoder a -> Either JsonError a
decodeStreamPadded pb dec =
  case indexBuffer defaultBackend pb of
    Left e     -> Left (ScanFailure e)
    Right idxs -> runDecoder pb idxs dec

-- | Zero-copy pre-padded variant of 'decodeStreamWithMaxDepth'.
{-# INLINE decodeStreamPaddedWithMaxDepth #-}
decodeStreamPaddedWithMaxDepth :: Int -> PaddedBuffer -> Decoder a -> Either JsonError a
decodeStreamPaddedWithMaxDepth maxD pb dec =
  case indexBuffer defaultBackend pb of
    Left e     -> Left (ScanFailure e)
    Right idxs -> runDecoderWithMaxDepth maxD pb idxs dec

-- | Validate that a strict 'BS.ByteString' is a single valid RFC 8259 UTF-8
-- JSON value and wrap it as 'RawJson'.
mkRawJson :: BS.ByteString -> Either JsonError RawJson
mkRawJson bs = decodeStream bs decodeRawJson

-- | Decode a 'FromJson' value reusing the structural scan scratch workspace inside 'Parser'.
{-# INLINE decodeWith #-}
decodeWith :: FromJson a => Parser -> PaddedBuffer -> IO (Either JsonError a)
decodeWith parser pb = decodeStreamWith parser pb decodeJson

-- | Run any custom streaming 'Decoder' (e.g. a zero-allocation fold query like
-- @top_tweet@) reusing the structural scan workspace inside 'Parser'.
{-# INLINE decodeStreamWith #-}
decodeStreamWith :: Parser -> PaddedBuffer -> Decoder a -> IO (Either JsonError a)
decodeStreamWith (Parser backend ws) pb dec = do
  eIdx <- indexBufferWith backend ws pb
  case eIdx of
    Left e     -> pure (Left (ScanFailure e))
    Right idxs -> do
      -- Strictly force runDecoder to WHNF so all reads from the reusable
      -- structural scan workspace complete before the caller can reuse `Parser`.
      let !res = runDecoder pb idxs dec
      pure res

--------------------------------------------------------------------------------
-- FromJson & FromJsonKey typeclasses
--------------------------------------------------------------------------------

-- | Serde-style typeclass for single-pass, zero-intermediate-AST JSON decoding.
--
-- Any algebraic data type deriving 'Generic' gets a streaming 'FromJson'
-- instance automatically via either @deriving anyclass FromJson@ or
-- @deriving FromJson via (Generically MyType)@.
class FromJson a where
  decodeJson :: Decoder a
  default decodeJson :: (Generic a, GFromJson (Rep a)) => Decoder a
  decodeJson = genericDecodeJson

  -- | Overridden for 'Char' so 'String' decodes from a JSON string rather than an array.
  decodeJsonList :: Decoder [a]
  {-# INLINE decodeJsonList #-}
  decodeJsonList = reverse <$> withArrayFold (\acc -> (: acc) <$> decodeJson) []

-- | Types that can be decoded from JSON object keys (used by 'M.Map' and 'HM.HashMap').
class FromJsonKey k where
  fromJsonKey :: T.Text -> Either JsonError k

instance FromJsonKey T.Text where
  {-# INLINE fromJsonKey #-}
  fromJsonKey = Right

instance FromJsonKey TL.Text where
  {-# INLINE fromJsonKey #-}
  fromJsonKey = Right . TL.fromStrict

instance FromJsonKey String where
  {-# INLINE fromJsonKey #-}
  fromJsonKey = Right . T.unpack

instance FromJsonKey Char where
  {-# INLINE fromJsonKey #-}
  fromJsonKey t = case T.uncons t of
    Just (c, rest) | T.null rest -> Right c
    _ -> Left (CustomError ("Expected single-character key, got: " <> t))

-- | Strict RFC 8259 integer key parser (no leading/trailing whitespace, no
-- leading @+@, no leading zeros like @01@ or @-01@).
parseStrictIntegerKey :: T.Text -> T.Text -> Either JsonError Integer
parseStrictIntegerKey label t =
  case T.unpack t of
    ""      -> invalid
    "0"     -> Right 0
    "-0"    -> Right 0
    ('-':d:ds)
      | d >= '1' && d <= '9' && all isAsciiDigit ds ->
          Right (negate (foldDigits (d : ds)))
      | otherwise -> invalid
    (d:ds)
      | d >= '1' && d <= '9' && all isAsciiDigit ds ->
          Right (foldDigits (d : ds))
      | otherwise -> invalid
  where
    invalid = Left (CustomError ("Invalid " <> label <> " object key: " <> t))
    isAsciiDigit c = c >= '0' && c <= '9'
    foldDigits = foldl (\ !acc c -> acc * 10 + toInteger (fromEnum c - 48)) 0

parseStrictBoundedIntKey :: forall a. (Integral a, Bounded a) => T.Text -> T.Text -> Either JsonError a
parseStrictBoundedIntKey label t =
  case parseStrictIntegerKey label t of
    Left e -> Left e
    Right n
      | n >= toInteger (minBound :: a) && n <= toInteger (maxBound :: a) ->
          Right (fromInteger n)
      | otherwise -> Left (CustomError ("Out-of-range " <> label <> " object key: " <> t))

parseStrictBoundedWordKey :: forall a. (Integral a, Bounded a) => T.Text -> T.Text -> Either JsonError a
parseStrictBoundedWordKey label t =
  case T.unpack t of
    "0" -> Right 0
    (d:ds)
      | d >= '1' && d <= '9' && all (\c -> c >= '0' && c <= '9') ds ->
          let !n = foldl (\ !acc c -> acc * 10 + toInteger (fromEnum c - 48)) 0 (d : ds)
          in if n <= toInteger (maxBound :: a)
               then Right (fromInteger n)
               else Left (CustomError ("Out-of-range " <> label <> " object key: " <> t))
    _ -> Left (CustomError ("Invalid " <> label <> " object key: " <> t))

instance FromJsonKey Int where
  fromJsonKey = parseStrictBoundedIntKey "Int"

instance FromJsonKey Int8 where
  fromJsonKey = parseStrictBoundedIntKey "Int8"

instance FromJsonKey Int16 where
  fromJsonKey = parseStrictBoundedIntKey "Int16"

instance FromJsonKey Int32 where
  fromJsonKey = parseStrictBoundedIntKey "Int32"

instance FromJsonKey Int64 where
  fromJsonKey = parseStrictBoundedIntKey "Int64"

instance FromJsonKey Word where
  fromJsonKey = parseStrictBoundedWordKey "Word"

instance FromJsonKey Word8 where
  fromJsonKey = parseStrictBoundedWordKey "Word8"

instance FromJsonKey Word16 where
  fromJsonKey = parseStrictBoundedWordKey "Word16"

instance FromJsonKey Word32 where
  fromJsonKey = parseStrictBoundedWordKey "Word32"

instance FromJsonKey Word64 where
  fromJsonKey = parseStrictBoundedWordKey "Word64"

instance FromJsonKey Integer where
  fromJsonKey = parseStrictIntegerKey "Integer"

instance FromJsonKey Natural where
  fromJsonKey t =
    case T.unpack t of
      "0" -> Right 0
      (d:ds)
        | d >= '1' && d <= '9' && all (\c -> c >= '0' && c <= '9') ds ->
            Right (fromInteger (foldl (\ !acc c -> acc * 10 + toInteger (fromEnum c - 48)) 0 (d : ds)))
      _ -> Left (CustomError ("Invalid Natural object key: " <> t))

instance FromJsonKey Time.Day where
  fromJsonKey t = case ISO8601.iso8601ParseM (T.unpack t) of
    Just d  -> Right d
    Nothing -> Left (CustomError ("Invalid ISO-8601 Day key: " <> t))

instance FromJsonKey Time.UTCTime where
  fromJsonKey t =
    let s = T.unpack t
    in case ISO8601.iso8601ParseM s of
         Just d  -> Right d
         Nothing -> case ISO8601.iso8601ParseM s of
           Just zt -> Right (Time.zonedTimeToUTC zt)
           Nothing -> Left (CustomError ("Invalid ISO-8601 UTCTime key: " <> t))

--------------------------------------------------------------------------------
-- Standard FromJson instances
--------------------------------------------------------------------------------

instance (Generic a, GFromJson (Rep a)) => FromJson (Generically a) where
  {-# INLINE decodeJson #-}
  decodeJson = Generically <$> genericDecodeJson

-- | Decode a bounded signed integer from an 'Int64' with strict range checking.
{-# INLINE decodeBoundedInt #-}
decodeBoundedInt :: forall a. (Integral a, Bounded a) => Decoder a
decodeBoundedInt = do
  off <- currentOffset
  n <- decodeInt64
  if n >= fromIntegral (minBound :: a) && n <= fromIntegral (maxBound :: a)
    then pure (fromIntegral n)
    else failDecoder (InvalidNumber off)

-- | Decode a bounded unsigned integer from a 'Word64' with strict range checking.
{-# INLINE decodeBoundedWord #-}
decodeBoundedWord :: forall a. (Integral a, Bounded a) => Decoder a
decodeBoundedWord = do
  off <- currentOffset
  w <- decodeWord64
  if w <= fromIntegral (maxBound :: a)
    then pure (fromIntegral w)
    else failDecoder (InvalidNumber off)

instance FromJson Void where
  decodeJson = failDecoder (CustomError "Cannot decode Void")

instance FromJson () where
  {-# INLINE decodeJson #-}
  decodeJson = decodeNull

instance FromJson Bool where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBool

instance FromJson Ordering where
  {-# INLINE decodeJson #-}
  decodeJson = decodeText >>= \case
    "LT" -> pure LT
    "EQ" -> pure EQ
    "GT" -> pure GT
    t    -> failDecoder (CustomError ("Expected Ordering (LT/EQ/GT), got: " <> t))

instance FromJson Int8 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedInt

instance FromJson Int16 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedInt

instance FromJson Int32 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedInt

instance FromJson Int64 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeInt64

instance FromJson Int where
  {-# INLINE decodeJson #-}
  decodeJson = decodeInt

instance FromJson Word8 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedWord

instance FromJson Word16 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedWord

instance FromJson Word32 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedWord

instance FromJson Word64 where
  {-# INLINE decodeJson #-}
  decodeJson = decodeWord64

instance FromJson Word where
  {-# INLINE decodeJson #-}
  decodeJson = decodeBoundedWord

instance FromJson Integer where
  {-# INLINE decodeJson #-}
  decodeJson = decodeInteger

instance FromJson Natural where
  {-# INLINE decodeJson #-}
  decodeJson = do
    n <- decodeInteger
    if n >= 0
      then pure (fromInteger n)
      else failDecoder (CustomError "Expected non-negative integer for Natural")

instance FromJson Double where
  {-# INLINE decodeJson #-}
  decodeJson = decodeDouble

instance FromJson Float where
  {-# INLINE decodeJson #-}
  decodeJson = decodeFloat32

instance FromJson Sci.Scientific where
  {-# INLINE decodeJson #-}
  decodeJson = decodeScientific

-- | DoS-safe conversion from 'Sci.Scientific' to exact fixed-point types
-- ('Fixed.Fixed' / 'Time.NominalDiffTime'): rejects huge exponents (> 1024)
-- before 'realToFrac' can allocate a giant 'Rational' denominator/numerator.
{-# INLINE decodeSafeFractional #-}
decodeSafeFractional :: Fractional a => Decoder a
decodeSafeFractional = do
  s <- decodeScientific
  let !e = Sci.base10Exponent s
  if Sci.coefficient s == 0
    then pure 0
    else if e >= (-1024) && e <= 1024
      then pure (realToFrac s)
      else case Sci.toBoundedRealFloat @Double s of
        Left d  | d == 0.0 -> pure 0 -- harmless extreme underflow (e.g. 1e-100000000)
        Right d | d == 0.0 -> pure 0
        _                  -> failDecoder (CustomError "Scientific exponent exceeds safe Fixed/NominalDiffTime limit")

instance Fixed.HasResolution a => FromJson (Fixed.Fixed a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeSafeFractional

instance FromJson T.Text where
  {-# INLINE decodeJson #-}
  decodeJson = decodeText

instance FromJson TL.Text where
  {-# INLINE decodeJson #-}
  decodeJson = TL.fromStrict <$> decodeText

instance FromJson Char where
  {-# INLINE decodeJson #-}
  decodeJson = do
    t <- decodeText
    case T.uncons t of
      Just (c, rest) | T.null rest -> pure c
      _ -> failDecoder (CustomError ("Expected single-character string, got: " <> t))
  {-# INLINE decodeJsonList #-}
  decodeJsonList = T.unpack <$> decodeText

instance FromJson RawJson where
  {-# INLINE decodeJson #-}
  decodeJson = decodeRawJson

instance FromJson a => FromJson (Maybe a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeNullable decodeJson

instance FromJson a => FromJson (TaggedMaybe a) where
  {-# INLINE decodeJson #-}
  decodeJson = peekType >>= \case
    JString -> decodeText >>= \case
      "Nothing" -> pure (TaggedMaybe Nothing)
      t         -> failDecoder (CustomError ("Expected \"Nothing\" for TaggedMaybe, got: " <> t))
    JObject -> withObjectSingle $ \k ->
      if eqKey "Just" k
        then TaggedMaybe . Just <$> decodeJson
        else failDecoder (CustomError "Expected \"Just\" key for TaggedMaybe")
    _ -> failDecoder (CustomError "Expected \"Nothing\" or {\"Just\": ...} for TaggedMaybe")

instance (FromJson a, FromJson b) => FromJson (Either a b) where
  {-# INLINE decodeJson #-}
  decodeJson = withObjectSingle $ \k ->
    if eqKey "Left" k
      then Left <$> decodeJson
      else if eqKey "Right" k
        then Right <$> decodeJson
        else failDecoder (CustomError "Expected \"Left\" or \"Right\" key for Either")

instance FromJson a => FromJson [a] where
  {-# INLINE decodeJson #-}
  decodeJson = decodeJsonList

instance FromJson a => FromJson (NonEmpty a) where
  {-# INLINE decodeJson #-}
  decodeJson = do
    xs <- decodeJson @[a]
    case xs of
      []     -> failDecoder (CustomError "Expected non-empty JSON array for NonEmpty")
      (y:ys) -> pure (y :| ys)

instance FromJson a => FromJson (Identity a) where
  {-# INLINE decodeJson #-}
  decodeJson = Identity <$> decodeJson

instance FromJson a => FromJson (Const a b) where
  {-# INLINE decodeJson #-}
  decodeJson = Const <$> decodeJson

instance FromJson (Proxy a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeNull *> pure Proxy

instance FromJson a => FromJson (Down a) where
  {-# INLINE decodeJson #-}
  decodeJson = Down <$> decodeJson

instance FromJson a => FromJson (Dual a) where
  {-# INLINE decodeJson #-}
  decodeJson = Dual <$> decodeJson

instance FromJson a => FromJson (Sum a) where
  {-# INLINE decodeJson #-}
  decodeJson = Sum <$> decodeJson

instance FromJson a => FromJson (Product a) where
  {-# INLINE decodeJson #-}
  decodeJson = Product <$> decodeJson

instance FromJson a => FromJson (Semi.First a) where
  {-# INLINE decodeJson #-}
  decodeJson = Semi.First <$> decodeJson

instance FromJson a => FromJson (Semi.Last a) where
  {-# INLINE decodeJson #-}
  decodeJson = Semi.Last <$> decodeJson

instance FromJson a => FromJson (Semi.Min a) where
  {-# INLINE decodeJson #-}
  decodeJson = Semi.Min <$> decodeJson

instance FromJson a => FromJson (Semi.Max a) where
  {-# INLINE decodeJson #-}
  decodeJson = Semi.Max <$> decodeJson

instance FromJson Ver.Version where
  decodeJson = do
    t <- decodeText
    case [v | (v, "") <- ReadP.readP_to_S Ver.parseVersion (T.unpack t)] of
      (v:_) -> pure v
      []    -> failDecoder (CustomError ("Invalid Version: " <> t))

-- Tuples (exact-arity JSON arrays)
instance (FromJson a, FromJson b) => FromJson (a, b) where
  {-# INLINE decodeJson #-}
  decodeJson = runArraySeq $ (,) <$> arrayElem decodeJson <*> arrayElem decodeJson

instance (FromJson a, FromJson b, FromJson c) => FromJson (a, b, c) where
  {-# INLINE decodeJson #-}
  decodeJson = runArraySeq $
    (,,) <$> arrayElem decodeJson <*> arrayElem decodeJson <*> arrayElem decodeJson

instance (FromJson a, FromJson b, FromJson c, FromJson d) => FromJson (a, b, c, d) where
  {-# INLINE decodeJson #-}
  decodeJson = runArraySeq $
    (,,,) <$> arrayElem decodeJson <*> arrayElem decodeJson
          <*> arrayElem decodeJson <*> arrayElem decodeJson

instance (FromJson a, FromJson b, FromJson c, FromJson d, FromJson e) => FromJson (a, b, c, d, e) where
  {-# INLINE decodeJson #-}
  decodeJson = runArraySeq $
    (,,,,) <$> arrayElem decodeJson <*> arrayElem decodeJson
           <*> arrayElem decodeJson <*> arrayElem decodeJson
           <*> arrayElem decodeJson

-- containers
instance (Ord k, FromJsonKey k, FromJson v) => FromJson (M.Map k v) where
  {-# INLINE decodeJson #-}
  decodeJson =
    withObject M.empty
      (\rk !m -> case rawKeyToText rk of
        Left e -> failDecoder e
        Right kt -> case fromJsonKey kt of
          Left e  -> failDecoder e
          Right k -> (\ !v -> M.insert k v m) <$> decodeJson)
      Right

instance FromJson v => FromJson (IM.IntMap v) where
  {-# INLINE decodeJson #-}
  decodeJson =
    withObject IM.empty
      (\rk !m -> case rawKeyToText rk of
        Left e -> failDecoder e
        Right kt -> case fromJsonKey @Int kt of
          Left e  -> failDecoder e
          Right k -> (\ !v -> IM.insert k v m) <$> decodeJson)
      Right

instance (Ord a, FromJson a) => FromJson (Set.Set a) where
  {-# INLINE decodeJson #-}
  decodeJson = withArrayFold (\ !s -> (\ !x -> Set.insert x s) <$> decodeJson) Set.empty

instance FromJson IS.IntSet where
  {-# INLINE decodeJson #-}
  decodeJson = withArrayFold (\ !s -> (\ !x -> IS.insert x s) <$> decodeInt) IS.empty

instance FromJson a => FromJson (Seq.Seq a) where
  {-# INLINE decodeJson #-}
  decodeJson = withArrayFold (\ !s -> (\ !x -> s Seq.|> x) <$> decodeJson) Seq.empty

instance FromJson a => FromJson (Tree.Tree a) where
  {-# INLINE decodeJson #-}
  decodeJson = uncurry Tree.Node <$> decodeJson @(a, [Tree.Tree a])

-- unordered-containers
instance (Eq k, Hashable k, FromJsonKey k, FromJson v) => FromJson (HM.HashMap k v) where
  {-# INLINE decodeJson #-}
  decodeJson =
    withObject HM.empty
      (\rk !m -> case rawKeyToText rk of
        Left e -> failDecoder e
        Right kt -> case fromJsonKey kt of
          Left e  -> failDecoder e
          Right k -> (\ !v -> HM.insert k v m) <$> decodeJson)
      Right

instance (Eq a, Hashable a, FromJson a) => FromJson (HS.HashSet a) where
  {-# INLINE decodeJson #-}
  decodeJson = withArrayFold (\ !s -> (\ !x -> HS.insert x s) <$> decodeJson) HS.empty

-- vector (boxed, unboxed, storable, primitive)
{-# INLINE decodeGenericVector #-}
decodeGenericVector :: (VG.Vector v a, FromJson a) => Decoder (v a)
decodeGenericVector = do
  (!n, !revXs) <- withArrayFold (\(!c, !acc) -> (\ !x -> (c + 1, x : acc)) <$> decodeJson) (0 :: Int, [])
  pure (VG.fromListN n (reverse revXs))

instance FromJson a => FromJson (V.Vector a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeGenericVector

instance (VU.Unbox a, FromJson a) => FromJson (VU.Vector a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeGenericVector

instance (VS.Storable a, FromJson a) => FromJson (VS.Vector a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeGenericVector

instance (VP.Prim a, FromJson a) => FromJson (VP.Vector a) where
  {-# INLINE decodeJson #-}
  decodeJson = decodeGenericVector

-- time (ISO-8601)
{-# INLINE decodeISO8601 #-}
decodeISO8601 :: ISO8601.ISO8601 a => T.Text -> Decoder a
decodeISO8601 label = do
  t <- decodeText
  case ISO8601.iso8601ParseM (T.unpack t) of
    Just v  -> pure v
    Nothing -> failDecoder (CustomError ("Invalid ISO-8601 " <> label <> ": " <> t))

instance FromJson Time.Day where
  {-# INLINE decodeJson #-}
  decodeJson = decodeISO8601 "Day"

instance FromJson Time.LocalTime where
  {-# INLINE decodeJson #-}
  decodeJson = decodeISO8601 "LocalTime"

instance FromJson Time.UTCTime where
  {-# INLINE decodeJson #-}
  decodeJson = do
    t <- decodeText
    let s = T.unpack t
    case ISO8601.iso8601ParseM s of
      Just v  -> pure v
      Nothing -> case ISO8601.iso8601ParseM s of
        Just zt -> pure (Time.zonedTimeToUTC zt)
        Nothing -> failDecoder (CustomError ("Invalid ISO-8601 UTCTime: " <> t))

instance FromJson Time.ZonedTime where
  {-# INLINE decodeJson #-}
  decodeJson = decodeISO8601 "ZonedTime"

instance FromJson Time.NominalDiffTime where
  {-# INLINE decodeJson #-}
  decodeJson = decodeSafeFractional

instance FromJson Time.TimeOfDay where
  {-# INLINE decodeJson #-}
  decodeJson = decodeISO8601 "TimeOfDay"

instance FromJson Time.DiffTime where
  {-# INLINE decodeJson #-}
  decodeJson = decodeSafeFractional

instance FromJson TimeCal.DayOfWeek where
  decodeJson = do
    t <- decodeText
    case T.toLower t of
      "monday"    -> pure TimeCal.Monday
      "tuesday"   -> pure TimeCal.Tuesday
      "wednesday" -> pure TimeCal.Wednesday
      "thursday"  -> pure TimeCal.Thursday
      "friday"    -> pure TimeCal.Friday
      "saturday"  -> pure TimeCal.Saturday
      "sunday"    -> pure TimeCal.Sunday
      _           -> failDecoder (CustomError ("Invalid DayOfWeek: " <> t))

--------------------------------------------------------------------------------
-- Field slot abstraction (shared by Generic and TH derivers)
--------------------------------------------------------------------------------

-- | Strict optional slot used while accumulating unordered JSON object fields.
data FieldSlot a
  = FieldMissing
  | FieldPresent !a

-- | Governs how a record field is decoded when present and finalized when absent:
--
-- * Required field @a@: decodes via 'decodeJson', fails with 'MissingField' if absent.
-- * Optional field @Maybe a@: absent or @null@ both yield 'Nothing'.
-- * 2-level PATCH field @Maybe (Maybe a)@: absent yields 'Nothing', present @null@
--   yields @Just Nothing@, and present @v@ yields @Just (Just v)@.
class FromJsonField a where
  decodeField :: Decoder a
  finishField :: T.Text -> FieldSlot a -> Either JsonError a

instance {-# OVERLAPPING #-} FromJson a => FromJsonField (Maybe (Maybe a)) where
  {-# INLINE decodeField #-}
  decodeField = Just <$> decodeJson
  {-# INLINE finishField #-}
  finishField _ FieldMissing     = Right Nothing
  finishField _ (FieldPresent x) = Right x

instance {-# OVERLAPPING #-} FromJson a => FromJsonField (Maybe a) where
  {-# INLINE decodeField #-}
  decodeField = decodeJson
  {-# INLINE finishField #-}
  finishField _ FieldMissing     = Right Nothing
  finishField _ (FieldPresent x) = Right x

instance {-# OVERLAPPABLE #-} FromJson a => FromJsonField a where
  {-# INLINE decodeField #-}
  decodeField = decodeJson
  {-# INLINE finishField #-}
  finishField name FieldMissing     = Left (MissingField name)
  finishField _    (FieldPresent x) = Right x

--------------------------------------------------------------------------------
-- Full GHC.Generics single-pass / zero-DOM streaming deriver
--------------------------------------------------------------------------------

-- | Generic decoding entrypoint using 'defaultOptions'.
{-# INLINE genericDecodeJson #-}
genericDecodeJson :: (Generic a, GFromJson (Rep a)) => Decoder a
genericDecodeJson = genericDecodeJsonWith defaultOptions

-- | Generic decoding entrypoint using custom 'Options'.
{-# INLINE genericDecodeJsonWith #-}
genericDecodeJsonWith :: (Generic a, GFromJson (Rep a)) => Options -> Decoder a
genericDecodeJsonWith opts = to <$> gDecodeJson opts

-- | Compile-time classification of a constructor body (mirrors 'Data.Talos.Encode').
data ConKind = KNullary | KUnaryRec | KUnaryPos | KRecord | KPositional

type family ConShape (f :: Type -> Type) :: ConKind where
  ConShape U1                                               = 'KNullary
  ConShape (M1 S ('MetaSel ('Just _) _ _ _) (K1 R _))       = 'KUnaryRec
  ConShape (M1 S ('MetaSel 'Nothing  _ _ _) (K1 R _))       = 'KUnaryPos
  ConShape (f :*: g)                                        = ProdShape f
  ConShape _                                                = 'KPositional

type family ProdShape (f :: Type -> Type) :: ConKind where
  ProdShape (M1 S ('MetaSel ('Just _) _ _ _) _) = 'KRecord
  ProdShape (f :*: _)                           = ProdShape f
  ProdShape _                                   = 'KPositional

type family AllNullary (f :: Type -> Type) :: Bool where
  AllNullary (M1 C _ U1) = 'True
  AllNullary (M1 C _ _)  = 'False
  AllNullary (a :+: b)   = AndBool (AllNullary a) (AllNullary b)
  AllNullary _           = 'False

type family AndBool (a :: Bool) (b :: Bool) :: Bool where
  AndBool 'True 'True = 'True
  AndBool _     _     = 'False

class GFromJson (f :: Type -> Type) where
  gDecodeJson :: Options -> Decoder (f p)

-- Empty datatype (V1)
instance GFromJson (M1 D md V1) where
  gDecodeJson _ = failDecoder (CustomError "Cannot decode empty datatype")

-- Single-constructor datatype
instance (GFromCon (ConShape f) f) => GFromJson (M1 D md (M1 C mc f)) where
  {-# INLINE gDecodeJson #-}
  gDecodeJson opts = M1 . M1 <$> gDecodeCon @(ConShape f) opts

-- Multi-constructor sum datatype
instance (GFromSum (AllNullary (a :+: b)) (a :+: b)) => GFromJson (M1 D md (a :+: b)) where
  {-# INLINE gDecodeJson #-}
  gDecodeJson opts = M1 <$> gDecodeSum @(AllNullary (a :+: b)) opts

--------------------------------------------------------------------------------
-- Single constructor decoding by shape
--------------------------------------------------------------------------------

class GFromCon (k :: ConKind) (f :: Type -> Type) where
  gDecodeCon :: Options -> Decoder (f p)

instance GFromCon 'KNullary U1 where
  {-# INLINE gDecodeCon #-}
  gDecodeCon _ = decodeNull *> pure U1

instance FromJson a => GFromCon 'KUnaryPos (M1 S ms (K1 R a)) where
  {-# INLINE gDecodeCon #-}
  gDecodeCon _ = M1 . K1 <$> decodeJson

instance (KnownSymbol name, FromJson a, FromJsonField a)
      => GFromCon 'KUnaryRec (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) where
  {-# INLINE gDecodeCon #-}
  gDecodeCon opts
    | unwrapUnaryRecords opts = M1 . K1 <$> decodeJson
    | otherwise               = decodeRecordObject opts Nothing

instance GFields f => GFromCon 'KRecord f where
  {-# INLINE gDecodeCon #-}
  gDecodeCon opts = decodeRecordObject opts Nothing

instance GPositional f => GFromCon 'KPositional f where
  {-# INLINE gDecodeCon #-}
  gDecodeCon _ = runArraySeq gDecodePos

-- | Shared single-pass object decoder for records.
-- @mIgnoreKey@ optionally names a tag field to silently skip even when
-- 'rejectUnknownFields' is 'True' (used by 'InternallyTagged' sums).
{-# INLINE decodeRecordObject #-}
decodeRecordObject :: forall f p. GFields f => Options -> Maybe BS.ByteString -> Decoder (f p)
decodeRecordObject opts mIgnoreKey
  | rejectDuplicateKeys opts = decodeRecordObjectUnique opts mIgnoreKey
  | otherwise =
      let !stepFn = gStepField @f opts
          !finFn  = gFinishAcc @f opts
          !mIgnSbs = SBS.toShort <$> mIgnoreKey
      in withObject (gInitAcc @f)
           (\k !acc ->
             case stepFn k acc of
               Just dec -> dec
               Nothing  -> case mIgnSbs of
                 Just tagSbs | eqKeyShort tagSbs k -> skipValue >> pure acc
                 _ ->
                   if rejectUnknownFields opts
                     then case rawKeyToText k of
                       Left err -> failDecoder err
                       Right kt -> failDecoder (UnknownField kt)
                     else skipValue >> pure acc)
           finFn

{-# NOINLINE decodeRecordObjectUnique #-}
decodeRecordObjectUnique :: forall f p. GFields f => Options -> Maybe BS.ByteString -> Decoder (f p)
decodeRecordObjectUnique opts mIgnoreKey =
  withObject (StrictPair Set.empty (gInitAcc @f))
    (\k (StrictPair !seen !acc) ->
      case gStepField @f opts k acc of
        Just dec -> (\ !acc' -> StrictPair seen acc') <$> dec
        Nothing  ->
          case rawKeyToText k of
            Left err -> failDecoder err
            Right kt
              | Set.member kt seen -> failDecoder (DuplicateKey kt (rawKeyOffset k))
              | otherwise -> case mIgnoreKey of
                  Just tagBs | eqKey tagBs k ->
                    skipValue >> pure (StrictPair (Set.insert kt seen) acc)
                  _ ->
                    if rejectUnknownFields opts
                      then failDecoder (UnknownField kt)
                      else skipValue >> pure (StrictPair (Set.insert kt seen) acc))
    (\(StrictPair _ acc) -> gFinishAcc @f opts acc)

--------------------------------------------------------------------------------
-- Record fields & positional products
--------------------------------------------------------------------------------

data StrictPair a b = StrictPair !a !b

class GFields (f :: Type -> Type) where
  type GAcc f :: Type
  gInitAcc   :: GAcc f
  gStepField :: Options -> RawKey -> GAcc f -> Maybe (Decoder (GAcc f))
  gFinishAcc :: Options -> GAcc f -> Either JsonError (f p)

instance (GFields f, GFields g) => GFields (f :*: g) where
  type GAcc (f :*: g) = StrictPair (GAcc f) (GAcc g)
  {-# INLINE gInitAcc #-}
  gInitAcc = StrictPair (gInitAcc @f) (gInitAcc @g)
  {-# INLINE gStepField #-}
  gStepField opts =
    let !stepF = gStepField @f opts
        !stepG = gStepField @g opts
    in \k (StrictPair !af !ag) ->
         case stepF k af of
           Just df -> Just ((\ !af' -> StrictPair af' ag) <$> df)
           Nothing ->
             case stepG k ag of
               Just dg -> Just ((\ !ag' -> StrictPair af ag') <$> dg)
               Nothing -> Nothing
  {-# INLINE gFinishAcc #-}
  gFinishAcc opts =
    let !finF = gFinishAcc @f opts
        !finG = gFinishAcc @g opts
    in \(StrictPair !af !ag) ->
         case finF af of
           Left e   -> Left e
           Right !x ->
             case finG ag of
               Left e   -> Left e
               Right !y -> Right (x :*: y)

instance (KnownSymbol name, FromJsonField a)
      => GFields (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) where
  type GAcc (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) = FieldSlot a
  {-# INLINE gInitAcc #-}
  gInitAcc = FieldMissing
  {-# INLINE gStepField #-}
  gStepField opts =
    let !fname    = T.pack (fieldLabelModifier opts (symbolVal (Proxy @name)))
        !expected = SBS.toShort (TE.encodeUtf8 fname)
        !rejDup   = rejectDuplicateKeys opts
    in \k slot ->
         if eqKeyShort expected k
           then
             if rejDup
               then case slot of
                 FieldPresent _ ->
                   Just (failDecoder (DuplicateKey fname (rawKeyOffset k)))
                 FieldMissing ->
                   Just (FieldPresent <$> decodeField @a)
               else Just (FieldPresent <$> decodeField @a)
           else Nothing
  {-# INLINE gFinishAcc #-}
  gFinishAcc opts =
    let !fname = T.pack (fieldLabelModifier opts (symbolVal (Proxy @name)))
    in \slot -> M1 . K1 <$> finishField fname slot

class GPositional (f :: Type -> Type) where
  gDecodePos :: ArraySeq (f p)

instance (GPositional f, GPositional g) => GPositional (f :*: g) where
  {-# INLINE gDecodePos #-}
  gDecodePos = (:*:) <$> gDecodePos <*> gDecodePos

instance FromJson a => GPositional (M1 S ms (K1 R a)) where
  {-# INLINE gDecodePos #-}
  gDecodePos = M1 . K1 <$> arrayElem decodeJson

--------------------------------------------------------------------------------
-- Multi-constructor sum decoding (all 5 SumEncoding strategies)
--------------------------------------------------------------------------------

class GFromSum (allNullary :: Bool) (f :: Type -> Type) where
  gDecodeSum :: Options -> Decoder (f p)

instance (GFromSumBranch f, GFromSumBranch g) => GFromSum 'True (f :+: g) where
  {-# INLINE gDecodeSum #-}
  gDecodeSum opts
    | allNullaryToStringTag opts = do
        tag <- decodeText
        case gMatchNullary @(f :+: g) opts tag of
          Just x  -> pure x
          Nothing -> failDecoder (CustomError ("Unknown enum tag: " <> tag))
    | otherwise = decodeSumStrategy @(f :+: g) opts

instance (GFromSumBranch f, GFromSumBranch g) => GFromSum 'False (f :+: g) where
  {-# INLINE gDecodeSum #-}
  gDecodeSum = decodeSumStrategy @(f :+: g)

{-# INLINE decodeSumStrategy #-}
decodeSumStrategy :: forall f p. GFromSumBranch f => Options -> Decoder (f p)
decodeSumStrategy opts = case sumEncoding opts of
  ExternallyTagged ->
    peekType >>= \case
      JString -> do
        tag <- decodeText
        case gMatchNullary @f opts tag of
          Just x  -> pure x
          Nothing -> failDecoder (CustomError ("Unknown nullary constructor tag: " <> tag))
      JObject ->
        withObjectSingle $ \rk ->
          case gDecodeExternalKey @f opts rk of
            Just dec -> dec
            Nothing  -> case rawKeyToText rk of
              Left err -> failDecoder err
              Right kt -> failDecoder (CustomError ("Unknown constructor key: " <> kt))
      _ -> failDecoder (CustomError "Expected string or single-key object for ExternallyTagged sum")

  InternallyTagged tagField contentsField -> do
    tag <- lookAhead (atField tagField decodeText)
    case gDecodeInternalByTag @f opts tagField contentsField tag of
      Just dec -> dec
      Nothing  -> failDecoder (CustomError ("Unknown constructor tag: " <> tag))

  AdjacentlyTagged tagField contentsField -> do
    tag <- lookAhead (atField tagField decodeText)
    case gDecodeAdjacentByTag @f opts tagField contentsField tag of
      Just dec -> dec
      Nothing  -> failDecoder (CustomError ("Unknown constructor tag: " <> tag))

  TwoElemArray ->
    runArraySeq $ do
      tag <- arrayElem decodeText
      case gDecodePayloadByTag @f opts tag of
        Just dec -> arrayElem dec
        Nothing  -> arrayElem (failDecoder (CustomError ("Unknown constructor tag: " <> tag)))

  Untagged ->
    gDecodeUntagged @f opts

class GFromSumBranch (f :: Type -> Type) where
  gMatchNullary        :: Options -> T.Text -> Maybe (f p)
  gDecodeExternalKey   :: Options -> RawKey -> Maybe (Decoder (f p))
  gDecodeInternalByTag :: Options -> T.Text -> T.Text -> T.Text -> Maybe (Decoder (f p))
  gDecodeAdjacentByTag :: Options -> T.Text -> T.Text -> T.Text -> Maybe (Decoder (f p))
  gDecodePayloadByTag  :: Options -> T.Text -> Maybe (Decoder (f p))
  gDecodeUntagged      :: Options -> Decoder (f p)

instance (GFromSumBranch f, GFromSumBranch g) => GFromSumBranch (f :+: g) where
  {-# INLINE gMatchNullary #-}
  gMatchNullary opts tag =
    case gMatchNullary @f opts tag of
      Just l  -> Just (L1 l)
      Nothing -> R1 <$> gMatchNullary @g opts tag

  {-# INLINE gDecodeExternalKey #-}
  gDecodeExternalKey opts rk =
    case gDecodeExternalKey @f opts rk of
      Just dl -> Just (L1 <$> dl)
      Nothing -> fmap (fmap R1) (gDecodeExternalKey @g opts rk)

  {-# INLINE gDecodeInternalByTag #-}
  gDecodeInternalByTag opts tf cf tag =
    case gDecodeInternalByTag @f opts tf cf tag of
      Just dl -> Just (L1 <$> dl)
      Nothing -> fmap (fmap R1) (gDecodeInternalByTag @g opts tf cf tag)

  {-# INLINE gDecodeAdjacentByTag #-}
  gDecodeAdjacentByTag opts tf cf tag =
    case gDecodeAdjacentByTag @f opts tf cf tag of
      Just dl -> Just (L1 <$> dl)
      Nothing -> fmap (fmap R1) (gDecodeAdjacentByTag @g opts tf cf tag)

  {-# INLINE gDecodePayloadByTag #-}
  gDecodePayloadByTag opts tag =
    case gDecodePayloadByTag @f opts tag of
      Just dl -> Just (L1 <$> dl)
      Nothing -> fmap (fmap R1) (gDecodePayloadByTag @g opts tag)

  {-# INLINE gDecodeUntagged #-}
  gDecodeUntagged opts =
    tryOrElse (L1 <$> gDecodeUntagged @f opts) (R1 <$> gDecodeUntagged @g opts)

instance (KnownSymbol conName, GFromTaggedCon (ConShape f) f)
      => GFromSumBranch (M1 C ('MetaCons conName fix isRec) f) where
  {-# INLINE gMatchNullary #-}
  gMatchNullary opts tag =
    let !expected = T.pack (constructorTagModifier opts (symbolVal (Proxy @conName)))
    in if tag == expected
         then M1 <$> gConNullary @(ConShape f) @f
         else Nothing

  {-# INLINE gDecodeExternalKey #-}
  gDecodeExternalKey opts rk =
    let !expected = TE.encodeUtf8 (T.pack (constructorTagModifier opts (symbolVal (Proxy @conName))))
    in if eqKey expected rk
         then Just (M1 <$> gDecodeExternalPayload @(ConShape f) opts)
         else Nothing

  {-# INLINE gDecodeInternalByTag #-}
  gDecodeInternalByTag opts tf cf tag =
    let !expected = T.pack (constructorTagModifier opts (symbolVal (Proxy @conName)))
    in if tag == expected
         then Just (M1 <$> gDecodeInternalBody @(ConShape f) opts tf cf)
         else Nothing

  {-# INLINE gDecodeAdjacentByTag #-}
  gDecodeAdjacentByTag opts tf cf tag =
    let !expected = T.pack (constructorTagModifier opts (symbolVal (Proxy @conName)))
    in if tag == expected
         then Just (M1 <$> gDecodeAdjacentBody @(ConShape f) opts tf cf)
         else Nothing

  {-# INLINE gDecodePayloadByTag #-}
  gDecodePayloadByTag opts tag =
    let !expected = T.pack (constructorTagModifier opts (symbolVal (Proxy @conName)))
    in if tag == expected
         then Just (M1 <$> gDecodeCon @(ConShape f) opts)
         else Nothing

  {-# INLINE gDecodeUntagged #-}
  gDecodeUntagged opts = M1 <$> gDecodeCon @(ConShape f) opts

class GFromCon k f => GFromTaggedCon (k :: ConKind) (f :: Type -> Type) where
  gConNullary            :: Maybe (f p)
  gDecodeExternalPayload :: Options -> Decoder (f p)
  gDecodeInternalBody    :: Options -> T.Text -> T.Text -> Decoder (f p)
  gDecodeAdjacentBody    :: Options -> T.Text -> T.Text -> Decoder (f p)

-- Helper: consume an object containing only the tag field (and optionally unknown fields if allowed)
{-# INLINE consumeTagOnlyObject #-}
consumeTagOnlyObject :: Options -> T.Text -> Decoder ()
consumeTagOnlyObject opts tagField
  | rejectDuplicateKeys opts =
      withObjectUnique ()
        (\kt () ->
          if kt == tagField
            then skipValue
            else if rejectUnknownFields opts
              then failDecoder (UnknownField kt)
              else skipValue)
        Right
  | otherwise =
      let !tagBs = TE.encodeUtf8 tagField
      in withObject ()
           (\k () ->
             if eqKey tagBs k
               then skipValue
               else if rejectUnknownFields opts
                 then case rawKeyToText k of
                   Left err -> failDecoder err
                   Right kt -> failDecoder (UnknownField kt)
                 else skipValue)
           Right

-- Helper: decode a tagged object's contents field (skipping the tag field cleanly)
{-# INLINE decodeTaggedContents #-}
decodeTaggedContents :: Options -> T.Text -> T.Text -> Decoder a -> Decoder a
decodeTaggedContents opts tagField contentsField valDec
  | rejectDuplicateKeys opts =
      withObjectUnique Nothing
        (\kt acc ->
          if kt == contentsField
            then Just <$> valDec
            else if kt == tagField
              then skipValue >> pure acc
              else if rejectUnknownFields opts
                then failDecoder (UnknownField kt)
                else skipValue >> pure acc)
        (\case
          Just a  -> Right a
          Nothing -> Left (MissingField contentsField))
  | otherwise =
      let !tagBs = TE.encodeUtf8 tagField
          !conBs = TE.encodeUtf8 contentsField
      in withObject Nothing
           (\k acc ->
             if eqKey conBs k
               then Just <$> valDec
               else if eqKey tagBs k
                 then skipValue >> pure acc
                 else if rejectUnknownFields opts
                   then case rawKeyToText k of
                     Left err -> failDecoder err
                     Right kt -> failDecoder (UnknownField kt)
                   else skipValue >> pure acc)
           (\case
             Just a  -> Right a
             Nothing -> Left (MissingField contentsField))

instance GFromTaggedCon 'KNullary U1 where
  {-# INLINE gConNullary #-}
  gConNullary = Just U1
  {-# INLINE gDecodeExternalPayload #-}
  gDecodeExternalPayload _ = decodeNull *> pure U1
  {-# INLINE gDecodeInternalBody #-}
  gDecodeInternalBody opts tf _ = consumeTagOnlyObject opts tf *> pure U1
  {-# INLINE gDecodeAdjacentBody #-}
  gDecodeAdjacentBody opts tf _ = consumeTagOnlyObject opts tf *> pure U1

instance GFields f => GFromTaggedCon 'KRecord f where
  {-# INLINE gConNullary #-}
  gConNullary = Nothing
  {-# INLINE gDecodeExternalPayload #-}
  gDecodeExternalPayload opts = decodeRecordObject opts Nothing
  {-# INLINE gDecodeInternalBody #-}
  gDecodeInternalBody opts tf _ = decodeRecordObject opts (Just (TE.encodeUtf8 tf))
  {-# INLINE gDecodeAdjacentBody #-}
  gDecodeAdjacentBody opts tf cf = decodeTaggedContents opts tf cf (decodeRecordObject opts Nothing)

instance (KnownSymbol name, FromJson a, FromJsonField a)
      => GFromTaggedCon 'KUnaryRec (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) where
  {-# INLINE gConNullary #-}
  gConNullary = Nothing
  {-# INLINE gDecodeExternalPayload #-}
  gDecodeExternalPayload opts = gDecodeCon @'KUnaryRec opts
  {-# INLINE gDecodeInternalBody #-}
  gDecodeInternalBody opts tf cf
    | unwrapUnaryRecords opts = decodeTaggedContents opts tf cf (M1 . K1 <$> decodeJson)
    | otherwise               = decodeRecordObject opts (Just (TE.encodeUtf8 tf))
  {-# INLINE gDecodeAdjacentBody #-}
  gDecodeAdjacentBody opts tf cf = decodeTaggedContents opts tf cf (gDecodeCon @'KUnaryRec opts)

instance FromJson a => GFromTaggedCon 'KUnaryPos (M1 S ms (K1 R a)) where
  {-# INLINE gConNullary #-}
  gConNullary = Nothing
  {-# INLINE gDecodeExternalPayload #-}
  gDecodeExternalPayload _ = M1 . K1 <$> decodeJson
  {-# INLINE gDecodeInternalBody #-}
  gDecodeInternalBody opts tf cf = decodeTaggedContents opts tf cf (M1 . K1 <$> decodeJson)
  {-# INLINE gDecodeAdjacentBody #-}
  gDecodeAdjacentBody opts tf cf = decodeTaggedContents opts tf cf (M1 . K1 <$> decodeJson)

instance GPositional f => GFromTaggedCon 'KPositional f where
  {-# INLINE gConNullary #-}
  gConNullary = Nothing
  {-# INLINE gDecodeExternalPayload #-}
  gDecodeExternalPayload _ = runArraySeq gDecodePos
  {-# INLINE gDecodeInternalBody #-}
  gDecodeInternalBody opts tf cf = decodeTaggedContents opts tf cf (runArraySeq gDecodePos)
  {-# INLINE gDecodeAdjacentBody #-}
  gDecodeAdjacentBody opts tf cf = decodeTaggedContents opts tf cf (runArraySeq gDecodePos)
