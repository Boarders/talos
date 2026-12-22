{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Zero-orphan interoperability bridge between @talos@ and @aeson@.
--
-- Supports four incremental adoption patterns without rewriting an existing
-- @aeson@ codebase all at once:
--
-- 1. Embed third-party @aeson@ types inside @talos@ records via
--    @deriving (FromJson, ToJson) via (ViaAeson MyType)@.
-- 2. Accelerate @aeson@ / @servant@ / @yesod@ JSON responses using @talos@'s
--    128-bit SIMD string escaper and zero-alloc Ryu @Double@ formatter via
--    'toAesonEncoding' or @deriving Aeson.ToJSON via (ViaTalos MyType)@.
-- 3. Decode directly into 'Aeson.Value' or any 'Aeson.FromJSON' type using
--    @talos@'s SIMD structural scan indexer + On-Demand cursor ('decodeAesonValue',
--    'eitherDecodeAeson', 'eitherDecodeAesonDetailed', 'eitherDecodeAesonWith').
-- 4. Convert between 'Talos.JsonValue' and 'Aeson.Value' ('jsonValueToAeson',
--    'aesonToJsonValue') or SIMD-encode an 'Aeson.Value' ('encodeAesonValue').
module Data.Talos.Aeson
  ( -- * DerivingVia adapters (zero orphan instances)
    ViaAeson(..)
  , ViaTalos(..)
    -- * O(1) zero-copy Encoding bridges
  , toAesonEncoding
  , fromAesonEncoding
    -- * Direct SIMD On-Demand Aeson.Value decoding & encoding
  , decodeAesonValue
  , encodeAesonValue
  , eitherDecodeAeson
  , eitherDecodeAesonDetailed
  , eitherDecodeAesonWith
    -- * JsonValue <-> Aeson.Value conversions
  , jsonValueToAeson
  , aesonToJsonValue
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Encoding as AesonEnc
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import Data.Functor (($>))
import qualified Data.Scientific as Sci
import qualified Data.Talos as Talos
import qualified Data.Talos.Encode as TalosEnc
import qualified Data.Text as T
import qualified Data.Vector as V

--------------------------------------------------------------------------------
-- O(1) zero-copy Encoding bridges
--------------------------------------------------------------------------------

-- | Convert a @talos@ 'Talos.Encoding' into an @aeson@ 'Aeson.Encoding' in O(1)
-- with zero copying (both wrap 'Data.ByteString.Builder.Builder').
--
-- Ideal for accelerating @ToJSON@ instances in @servant@ / @yesod@ / @aeson@ apps:
--
-- @
-- instance Aeson.ToJSON MyRecord where
--   toEncoding = toAesonEncoding . Talos.toEncoding
-- @
{-# INLINE toAesonEncoding #-}
toAesonEncoding :: Talos.Encoding -> Aeson.Encoding
toAesonEncoding = AesonEnc.unsafeToEncoding . Talos.toBuilder

-- | Convert an @aeson@ 'Aeson.Encoding' into a @talos@ 'Talos.Encoding' in O(1)
-- with zero copying.
{-# INLINE fromAesonEncoding #-}
fromAesonEncoding :: Aeson.Encoding -> Talos.Encoding
fromAesonEncoding = Talos.Encoding . AesonEnc.fromEncoding

--------------------------------------------------------------------------------
-- Direct SIMD On-Demand Aeson.Value decoding & encoding
--------------------------------------------------------------------------------

-- | Decode the JSON value at the current @talos@ On-Demand cursor directly into
-- an 'Aeson.Value' without building an intermediate 'Talos.JsonValue'.
--
-- Enforces @talos@'s universal register-threaded max-depth limit, preserves
-- exact arbitrary-precision 'Sci.Scientific' numbers, and uses zero-copy UTF-8
-- 'T.Text' slices for unescaped strings.
decodeAesonValue :: Talos.Decoder Aeson.Value
decodeAesonValue = Talos.peekType >>= \case
  Talos.JNull   -> Talos.decodeNull $> Aeson.Null
  Talos.JBool   -> Aeson.Bool <$> Talos.decodeBool
  Talos.JNumber -> Aeson.Number <$> Talos.decodeScientific
  Talos.JString -> Aeson.String <$> Talos.decodeText
  Talos.JArray  -> do
    (!n, !revXs) <- Talos.withArrayFold
      (\(!c, !acc) -> (\ !v -> (c + 1, v : acc)) <$> decodeAesonValue)
      (0 :: Int, [])
    pure (Aeson.Array (V.fromListN n (reverse revXs)))
  Talos.JObject ->
    Aeson.Object <$> Talos.withObject KM.empty
      (\rk !km -> case Talos.rawKeyToText rk of
        Left err -> Talos.failDecoder err
        Right kt -> (\ !v -> KM.insert (AesonKey.fromText kt) v km) <$> decodeAesonValue)
      Right

-- | Encode an 'Aeson.Value' using @talos@'s 128-bit SIMD string escaper and
-- compact overflow-safe 'Talos.scientificEncoding'.
encodeAesonValue :: Aeson.Value -> Talos.Encoding
encodeAesonValue = \case
  Aeson.Null     -> TalosEnc.nullEncoding
  Aeson.Bool b   -> TalosEnc.boolEncoding b
  Aeson.Number s -> TalosEnc.scientificEncoding s
  Aeson.String t -> TalosEnc.textEncoding t
  Aeson.Array v  -> TalosEnc.foldableEncoding encodeAesonValue v
  Aeson.Object m ->
    TalosEnc.objectPairsEncoding
      [(AesonKey.toText k, encodeAesonValue v) | (k, v) <- KM.toList m]

-- | Decode any 'Aeson.FromJSON' type from a strict UTF-8 'BS.ByteString' using
-- @talos@'s SIMD structural scan + On-Demand 'decodeAesonValue', returning a plain
-- 'String' error message matching 'Aeson.eitherDecodeStrict\''.
eitherDecodeAeson :: Aeson.FromJSON a => BS.ByteString -> Either String a
eitherDecodeAeson bs =
  case eitherDecodeAesonDetailed bs of
    Left err -> Left (T.unpack (Talos.formatJsonError bs err))
    Right a  -> Right a

-- | Like 'eitherDecodeAeson', but preserves the structured 'Talos.JsonError'
-- (for use with 'Talos.locateJsonError' / 'Talos.formatJsonErrorWith').
eitherDecodeAesonDetailed :: Aeson.FromJSON a => BS.ByteString -> Either Talos.JsonError a
eitherDecodeAesonDetailed bs =
  case Talos.decodeStream bs decodeAesonValue of
    Left err  -> Left err
    Right val -> case AesonTypes.parseEither Aeson.parseJSON val of
      Left msg -> Left (Talos.CustomError (T.pack msg))
      Right a  -> Right a

-- | Reusable-'Talos.Parser' variant of 'eitherDecodeAesonDetailed', avoiding
-- per-document structural scan scratch allocation when decoding many documents.
eitherDecodeAesonWith
  :: Aeson.FromJSON a
  => Talos.Parser
  -> Talos.PaddedBuffer
  -> IO (Either Talos.JsonError a)
eitherDecodeAesonWith parser pb = do
  eVal <- Talos.decodeStreamWith parser pb decodeAesonValue
  pure $ case eVal of
    Left err  -> Left err
    Right val -> case AesonTypes.parseEither Aeson.parseJSON val of
      Left msg -> Left (Talos.CustomError (T.pack msg))
      Right a  -> Right a

--------------------------------------------------------------------------------
-- DerivingVia adapters (zero orphan instances)
--------------------------------------------------------------------------------

-- | @DerivingVia@ adapter letting any existing @aeson@ ('Aeson.FromJSON' /
-- 'Aeson.ToJSON') type participate seamlessly in @talos@ ('Talos.FromJson' /
-- 'Talos.ToJson'):
--
-- @
-- newtype MyUuid = MyUuid UUID
--   deriving (Talos.FromJson, Talos.ToJson) via (ViaAeson UUID)
-- @
newtype ViaAeson a = ViaAeson { unViaAeson :: a }
  deriving stock (Show, Eq, Ord)

instance Aeson.FromJSON a => Talos.FromJson (ViaAeson a) where
  {-# INLINE decodeJson #-}
  decodeJson = do
    val <- decodeAesonValue
    case AesonTypes.parseEither Aeson.parseJSON val of
      Left msg -> Talos.failDecoder (Talos.CustomError (T.pack msg))
      Right a  -> pure (ViaAeson a)

instance Aeson.ToJSON a => Talos.ToJson (ViaAeson a) where
  {-# INLINE toEncoding #-}
  toEncoding = fromAesonEncoding . Aeson.toEncoding . unViaAeson

-- | @DerivingVia@ adapter letting any @talos@ ('Talos.FromJson' / 'Talos.ToJson')
-- type expose @aeson@ instances — routing 'Aeson.toEncoding' directly through
-- @talos@'s SIMD + Ryu encoder with zero copying:
--
-- @
-- data Event = Event { evId :: !Int64, evBody :: !Text }
--   deriving stock (Generic)
--   deriving (Talos.FromJson, Talos.ToJson) via (Generically Event)
--   deriving (Aeson.FromJSON, Aeson.ToJSON) via (ViaTalos Event)
-- @
newtype ViaTalos a = ViaTalos { unViaTalos :: a }
  deriving stock (Show, Eq, Ord)

instance Talos.ToJson a => Aeson.ToJSON (ViaTalos a) where
  {-# INLINE toEncoding #-}
  toEncoding = toAesonEncoding . Talos.toEncoding . unViaTalos
  toJSON (ViaTalos a) =
    case Talos.decodeStreamWithMaxDepth maxBound (Talos.encode a) decodeAesonValue of
      Right v  -> v
      Left err -> error ("ViaTalos.toJSON: internal decode error on encoded JSON: " ++ show err)

instance Talos.FromJson a => Aeson.FromJSON (ViaTalos a) where
  parseJSON v =
    case Talos.decode (Talos.encode (encodeAesonValueExactInts v)) of
      Right a  -> pure (ViaTalos a)
      Left err -> fail (show err)

-- | Like 'encodeAesonValue', but emits exact integer 'Sci.Scientific' values
-- with @0 <= base10Exponent <= 1000@ as plain decimal integers (rather than
-- scientific notation like @1e25@) so 'ViaTalos' 'Integer' / 'Numeric.Natural.Natural'
-- instances round-trip large integers (>= 10^20) seamlessly while remaining
-- bounded against hostile huge-exponent inputs.
encodeAesonValueExactInts :: Aeson.Value -> Talos.Encoding
encodeAesonValueExactInts = \case
  Aeson.Null     -> TalosEnc.nullEncoding
  Aeson.Bool b   -> TalosEnc.boolEncoding b
  Aeson.Number s
    | let !e = Sci.base10Exponent s
    , e >= 0 && e <= 1000 ->
        TalosEnc.integerEncoding (Sci.coefficient s * (10 ^ e))
    | otherwise -> TalosEnc.scientificEncoding s
  Aeson.String t -> TalosEnc.textEncoding t
  Aeson.Array v  -> TalosEnc.foldableEncoding encodeAesonValueExactInts v
  Aeson.Object m ->
    TalosEnc.objectPairsEncoding
      [(AesonKey.toText k, encodeAesonValueExactInts v) | (k, v) <- KM.toList m]

--------------------------------------------------------------------------------
-- JsonValue <-> Aeson.Value conversions
--------------------------------------------------------------------------------

-- | Convert a 'Talos.JsonValue' to an 'Aeson.Value' losslessly.
jsonValueToAeson :: Talos.JsonValue -> Aeson.Value
jsonValueToAeson = \case
  Talos.JValNull      -> Aeson.Null
  Talos.JValBool b    -> Aeson.Bool b
  Talos.JValNumber s  -> Aeson.Number s
  Talos.JValString t  -> Aeson.String t
  Talos.JValArray xs  -> Aeson.Array (V.fromList (map jsonValueToAeson xs))
  Talos.JValObject kv ->
    Aeson.Object (KM.fromList [(AesonKey.fromText k, jsonValueToAeson v) | (k, v) <- kv])

-- | Convert an 'Aeson.Value' to a 'Talos.JsonValue' losslessly.
aesonToJsonValue :: Aeson.Value -> Talos.JsonValue
aesonToJsonValue = \case
  Aeson.Null     -> Talos.JValNull
  Aeson.Bool b   -> Talos.JValBool b
  Aeson.Number s -> Talos.JValNumber s
  Aeson.String t -> Talos.JValString t
  Aeson.Array v  -> Talos.JValArray (map aesonToJsonValue (V.toList v))
  Aeson.Object m ->
    Talos.JValObject [(AesonKey.toText k, aesonToJsonValue v) | (k, v) <- KM.toList m]
