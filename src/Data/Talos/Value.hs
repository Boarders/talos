{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Optional dynamic JSON AST ('JsonValue') built strictly on top of Layer 1
-- ('Data.Talos.OnDemand') and 'Data.Talos.Encode'.
--
-- Most high-throughput callers should decode directly into domain types via
-- 'Data.Talos.Decode.FromJson' or 'Data.Talos.OnDemand'. This module
-- exists for dynamic inspection, RFC 8259 corpus validation, and round-trip testing.
--
-- === Sample JSON used in examples below
--
-- >>> let sheaf = "{\"topos\":\"Set\",\"stalks\":[1,null,true]}" :: BS.ByteString
module Data.Talos.Value
  ( JsonValue(..)
  , defaultMaxDepth
  , decodeValue
  , decodeValueWithMaxDepth
  , encodeValue
  ) where

import Control.DeepSeq (NFData)
import qualified Data.ByteString as BS
import qualified Data.Scientific as Sci
import Data.Talos.Decode (FromJson(..))
import Data.Talos.Encode
  ( ToJson(..), boolEncoding, encode, listEncoding, nullEncoding
  , objectPairsEncoding, scientificEncoding, textEncoding
  )
import Data.Talos.Error (JsonError(..))
import Data.Talos.OnDemand
  ( Decoder, JsonType(..), decodeBool, decodeNull, decodeScientific, decodeText
  , defaultMaxDepth, failDecoder, peekType, rawKeyToText, withArrayFold
  , withMaxDepth, withObjectFields
  )
import qualified Data.Text as T
import GHC.Generics (Generic)

-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import qualified Data.ByteString as BS
-- >>> import Data.Talos.Decode (decodeStream)
-- >>> import Data.Talos.Value

-- | Dynamic JSON value preserving object key order (including duplicate keys)
-- and lossless arbitrary-precision JSON numbers via 'Sci.Scientific'.
data JsonValue
  = JValNull
  | JValBool !Bool
  | JValNumber !Sci.Scientific
  | JValString !T.Text
  | JValArray ![JsonValue]
  | JValObject ![(T.Text, JsonValue)]
  deriving (Show, Eq, Ord, Generic)

instance NFData JsonValue

instance FromJson JsonValue where
  decodeJson = decodeValue

instance ToJson JsonValue where
  toEncoding JValNull         = nullEncoding
  toEncoding (JValBool b)     = boolEncoding b
  toEncoding (JValNumber n)   = scientificEncoding n
  toEncoding (JValString t)   = textEncoding t
  toEncoding (JValArray xs)   = listEncoding toEncoding xs
  toEncoding (JValObject kvs) = objectPairsEncoding [(k, toEncoding v) | (k, v) <- kvs]

-- | Decode an arbitrary JSON document into a 'JsonValue' (enforcing 'Decoder'\'s
-- universal max-depth budget, defaulting to 'defaultMaxDepth' = 1024).
--
-- >>> decodeStream sheaf decodeValue
-- Right (JValObject [("topos",JValString "Set"),("stalks",JValArray [JValNumber 1.0,JValNull,JValBool True])])
decodeValue :: Decoder JsonValue
decodeValue = do
  ty <- peekType
  case ty of
    JNull   -> JValNull <$ decodeNull
    JBool   -> JValBool <$> decodeBool
    JNumber -> JValNumber <$> decodeScientific
    JString -> JValString <$> decodeText
    JArray  -> JValArray . reverse <$> withArrayFold (\acc -> (: acc) <$> decodeValue) []
    JObject ->
      JValObject . reverse <$> withObjectFields [] (\rk acc ->
        case rawKeyToText rk of
          Left err -> failDecoder err
          Right k  -> do
            v <- decodeValue
            pure ((k, v) : acc))

-- | Decode a 'JsonValue' enforcing an explicit maximum nesting depth.
--
-- >>> decodeStream "[[[1]]]" (decodeValueWithMaxDepth 2)
-- Left (MaxDepthExceeded 2)
decodeValueWithMaxDepth :: Int -> Decoder JsonValue
decodeValueWithMaxDepth maxDepth = withMaxDepth maxDepth decodeValue

-- | Encode a 'JsonValue' to canonical RFC 8259 UTF-8 JSON bytes (SIMD-accelerated).
--
-- >>> encodeValue (JValObject [("hallway", JValNumber 5.5), ("blue", JValBool True)])
-- "{\"hallway\":5.5,\"blue\":true}"
encodeValue :: JsonValue -> BS.ByteString
encodeValue = encode
