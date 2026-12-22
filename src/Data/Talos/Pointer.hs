{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | RFC 6901 JSON Pointer navigation built strictly on top of
-- 'Data.Talos.OnDemand' ('atField', 'atIndex', 'peekType').
--
-- Supports pre-parsing a pointer once ('parsePointer') and executing it
-- repeatedly with zero intermediate DOM allocation and zero re-escaping.
--
-- === Sample JSON used in examples below
--
-- >>> let twinPeaks = "{\"agents\":[{\"name\":\"Dale Cooper\",\"room/key\":315,\"~judy\":false},{\"name\":\"Gordon Cole\",\"room/key\":253,\"~judy\":true}]}" :: BS.ByteString
module Data.Talos.Pointer
  ( JsonPointer(..)
  , PointerSegment(..)
  , parsePointer
  , formatPointer
  , atPointer
  , atPointerText
  ) where

import Control.DeepSeq (NFData)
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Talos.Error (JsonError(..))
import Data.Talos.OnDemand (Decoder, JsonType(..), atFieldUtf8, atIndex, currentOffset, failDecoder, peekType)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import Text.Read (readMaybe)

-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import qualified Data.ByteString as BS
-- >>> import Data.Talos.Decode (decodeStream)
-- >>> import Data.Talos.OnDemand (decodeBool, decodeInt, decodeText)
-- >>> import Data.Talos.Pointer

-- | A pre-decoded RFC 6901 reference token.
data PointerSegment = PointerSegment
  { psKey   :: !T.Text
    -- ^ Unescaped key text (e.g. @"a/b"@ from @~1@).
  , psBytes :: !BS.ByteString
    -- ^ Pre-encoded UTF-8 bytes of 'psKey' for zero-allocation 'atField' matching.
  , psIndex :: !(Maybe Int)
    -- ^ Strict RFC 6901 non-negative array index (@"0"@ or @[1-9][0-9]*@), if valid.
  } deriving (Show, Eq, Ord, Generic)

instance NFData PointerSegment

-- | A compiled RFC 6901 JSON Pointer (sequence of reference tokens).
newtype JsonPointer = JsonPointer { unJsonPointer :: [PointerSegment] }
  deriving (Show, Eq, Ord, Generic)

instance NFData JsonPointer

-- | Parse and validate an RFC 6901 JSON Pointer string.
--
-- * @""@ denotes the root document.
-- * Non-empty pointers must start with @\'/\'@.
-- * Reference tokens unescape @~1@ -> @\'/\'@ and @~0@ -> @\'~\'@ in a single pass
--   (so @~01@ decodes to @~1@, per RFC 6901 §4).
--
-- >>> fmap (map psKey . unJsonPointer) (parsePointer "/agents/0/room~1key")
-- Right ["agents","0","room/key"]
-- >>> parsePointer "agents/0"
-- Left (InvalidPointer "JSON Pointer must be empty or start with '/': agents/0")
parsePointer :: T.Text -> Either JsonError JsonPointer
parsePointer raw
  | T.null raw = Right (JsonPointer [])
  | T.head raw /= '/' = Left (InvalidPointer ("JSON Pointer must be empty or start with '/': " <> raw))
  | otherwise =
      let rawSegs = T.splitOn "/" (T.tail raw)
      in JsonPointer <$> mapM decodeSegment rawSegs
  where
    decodeSegment :: T.Text -> Either JsonError PointerSegment
    decodeSegment seg = do
      key <- unescapeToken seg
      pure PointerSegment
        { psKey   = key
        , psBytes = TE.encodeUtf8 key
        , psIndex = parseRfc6901Index key
        }

    -- Single-pass RFC 6901 unescaper: ~1 -> '/', ~0 -> '~', reject bare or unknown ~X.
    unescapeToken :: T.Text -> Either JsonError T.Text
    unescapeToken t
      | not (T.any (== '~') t) = Right t
      | otherwise = T.pack <$> go (T.unpack t)
      where
        go [] = Right []
        go ('~' : '1' : rest) = ('/' :) <$> go rest
        go ('~' : '0' : rest) = ('~' :) <$> go rest
        go ('~' : _) = Left (InvalidPointer ("Invalid '~' escape in JSON Pointer segment: " <> t))
        go (c : rest) = (c :) <$> go rest

    -- RFC 6901 §4: array-index = %x30 / ( %x31-39 *(%x30-39) )
    parseRfc6901Index :: T.Text -> Maybe Int
    parseRfc6901Index t = case T.unpack t of
      "0" -> Just 0
      (c:cs) | c >= '1' && c <= '9' && all isDigit cs ->
        case readMaybe (c:cs) :: Maybe Integer of
          Just n | n <= toInteger (maxBound :: Int) -> Just (fromInteger n)
          _                                         -> Nothing
      _ -> Nothing

-- | Format a 'JsonPointer' back into canonical RFC 6901 syntax.
--
-- >>> fmap formatPointer (parsePointer "/agents/0/room~1key/~0judy")
-- Right "/agents/0/room~1key/~0judy"
formatPointer :: JsonPointer -> T.Text
formatPointer (JsonPointer [])   = ""
formatPointer (JsonPointer segs) = T.concat (map (\s -> "/" <> escapeToken (psKey s)) segs)
  where
    escapeToken = T.replace "/" "~1" . T.replace "~" "~0"

-- | Navigate to the value selected by a compiled 'JsonPointer' and run the
-- inner 'Decoder' on it, skipping all sibling values without parsing them.
--
-- >>> Right ptr <- pure (parsePointer "/agents/0/name")
-- >>> decodeStream twinPeaks (atPointer ptr decodeText)
-- Right "Dale Cooper"
atPointer :: JsonPointer -> Decoder a -> Decoder a
atPointer (JsonPointer segs) inner = go segs
  where
    go []     = inner
    go (s:ss) = peekType >>= \case
      JObject -> atFieldUtf8 (psBytes s) (go ss)
      JArray  -> case psIndex s of
        Just idx -> atIndex idx (go ss)
        Nothing  -> failDecoder (InvalidPointer ("Invalid RFC 6901 array index: " <> psKey s))
      _ -> currentOffset >>= \off -> failDecoder (ExpectedType "object or array" off)

-- | Convenience one-shot wrapper combining 'parsePointer' and 'atPointer'.
--
-- >>> decodeStream twinPeaks (atPointerText "/agents/0/room~1key" decodeInt)
-- Right 315
-- >>> decodeStream twinPeaks (atPointerText "/agents/1/~0judy" decodeBool)
-- Right True
atPointerText :: T.Text -> Decoder a -> Decoder a
atPointerText raw inner = case parsePointer raw of
  Left err  -> failDecoder err
  Right ptr -> atPointer ptr inner
