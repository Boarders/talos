{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared configuration types and wrapper newtypes used across
-- 'Data.Talos.Decode', 'Data.Talos.Encode', and 'Data.Talos.Derive'.
--
-- Separating 'Options' into its own module keeps a clean acyclic dependency graph
-- between decoding, encoding, and Template Haskell derivation.
module Data.Talos.Options
  ( -- * Derivation options
    SumEncoding(..)
  , Options(..)
  , defaultOptions
  , camelToSnake
  , stripPrefixLower
    -- * Wrapper newtypes
  , TaggedMaybe(..)
  , RawJson(..)
  ) where

import Control.DeepSeq (NFData)
import qualified Data.ByteString as BS
import Data.Char (isLower, isUpper, toLower)
import qualified Data.Text as T
import GHC.Generics (Generic)

-- | Controls how multi-constructor sum types are represented in JSON.
--
-- All examples below refer to this Haskell datatype:
--
-- @
-- data Action
--   = Ping                          -- nullary constructor
--   | Wrap Int                      -- unary positional constructor
--   | Pair Int Text                 -- multi-field positional constructor
--   | Move { x :: Int, y :: Int }   -- record constructor
-- @
data SumEncoding
  = ExternallyTagged
    -- ^ Serde-style default:
    --
    -- * Nullary constructor @Ping@ -> @"Ping"@
    -- * Unary constructor @Wrap 42@ -> @{"Wrap": 42}@
    -- * Positional constructor @Pair 1 "a"@ -> @{"Pair": [1, "a"]}@
    -- * Record constructor @Move { x = 1, y = 2 }@ -> @{"Move": {"x": 1, "y": 2}}@
    --
    -- Single-pass streaming with zero cursor rewind and no field-name collisions.
  | InternallyTagged !T.Text !T.Text
    -- ^ Aeson / OpenAPI style: @InternallyTagged tagField contentsField@.
    --
    -- * Record constructors merge @tagField@ alongside their fields:
    --   @{"tag": "Move", "x": 1, "y": 2}@
    -- * Non-record payloads use @contentsField@:
    --   @{"tag": "Wrap", "contents": 42}@
    -- * Nullary constructors emit @{"tag": "Ping"}@ (or @"Ping"@ when
    --   'allNullaryToStringTag' is 'True' and every constructor is nullary).
  | AdjacentlyTagged !T.Text !T.Text
    -- ^ Always wraps payloads under @contentsField@ even for records:
    -- @{"tag": "Move", "contents": {"x": 1, "y": 2}}@.
  | TwoElemArray
    -- ^ Compact 2-element JSON array: @["Move", {"x": 1, "y": 2}]@
    -- (nullary constructors emit @["Ping", null]@ unless 'allNullaryToStringTag').
  | Untagged
    -- ^ No tag wrapper; decodes by trying constructors in declaration order
    -- using zero-allocation cursor rewind.
  deriving (Show, Eq, Ord, Generic)

instance NFData SumEncoding

-- | Configuration shared by 'Data.Talos.Decode.genericDecodeJsonWith',
-- 'Data.Talos.Encode.genericToEncodingWith', and the Template Haskell
-- derivers in 'Data.Talos.Derive'.
data Options = Options
  { fieldLabelModifier     :: String -> String
    -- ^ Transform Haskell record field names into JSON object keys.
  , constructorTagModifier :: String -> String
    -- ^ Transform Haskell constructor names into JSON sum tags.
  , rejectUnknownFields    :: Bool
    -- ^ If 'True', decoding fails with 'Data.Talos.Error.UnknownField'
    -- instead of skipping unknown object keys.
  , rejectDuplicateKeys    :: Bool
    -- ^ If 'True', decoding fails with 'Data.Talos.Error.DuplicateKey'
    -- whenever any key appears more than once in the same JSON object
    -- (default 'False': last-write-wins).
  , omitNothingFields      :: Bool
    -- ^ If 'True', record fields of type @Maybe a@ holding 'Nothing' are omitted
    -- during encoding, enabling 2-level JSON PATCH semantics for @Maybe (Maybe a)@
    -- (absent key = 'Nothing', @null@ = @Just Nothing@, value = @Just (Just v)@).
  , unwrapUnaryRecords     :: Bool
    -- ^ If 'True', single-field records encode/decode as their inner value
    -- instead of a single-key JSON object.
  , allNullaryToStringTag  :: Bool
    -- ^ If 'True', sum types whose constructors are all nullary (enums) encode
    -- and decode as bare JSON strings regardless of 'sumEncoding'.
  , sumEncoding            :: !SumEncoding
    -- ^ Wire representation for multi-constructor sum types.
  }

-- | Default options: Serde-style externally tagged sums, identity field/tag names,
-- skip unknown fields, emit @null@ for @Nothing@ fields, keep unary records wrapped,
-- and encode all-nullary enums as bare JSON strings.
{-# INLINE defaultOptions #-}
defaultOptions :: Options
defaultOptions = Options
  { fieldLabelModifier     = id
  , constructorTagModifier = id
  , rejectUnknownFields    = False
  , rejectDuplicateKeys    = False
  , omitNothingFields      = False
  , unwrapUnaryRecords     = False
  , allNullaryToStringTag  = True
  , sumEncoding            = ExternallyTagged
  }

-- | Convert a camelCase identifier (e.g. @"retweetCount"@, @"userHTTPUrl"@,
-- @"HTMLParser"@) to snake_case (@"retweet_count"@, @"user_http_url"@,
-- @"html_parser"@).
camelToSnake :: String -> String
camelToSnake = go Nothing
  where
    go _ [] = []
    go mPrev (c:cs)
      | isUpper c && needsSep mPrev cs = '_' : toLower c : go (Just c) cs
      | otherwise                      = toLower c : go (Just c) cs

    needsSep Nothing _ = False
    needsSep (Just p) rest
      | p == '_'        = False
      | not (isUpper p) = True
      | otherwise       = case rest of
          (n:_) -> isLower n
          []    -> False

-- | Strip @n@ prefix characters and lowercase the first remaining character
-- (e.g. @stripPrefixLower 2 "cpEventId" == "eventId"@).
stripPrefixLower :: Int -> String -> String
stripPrefixLower n s = case drop n s of
  []     -> []
  (c:cs) -> toLower c : cs

-- | Lossless, arbitrary-depth wrapper around 'Maybe' that encodes as
-- @"Nothing"@ / @{"Just": x}@ (standard Serde externally tagged sum).
--
-- Unlike bare 'Maybe' (which maps both @Nothing@ and @Just Nothing@ to JSON
-- @null@), 'TaggedMaybe' round-trips arbitrarily nested values such as
-- @TaggedMaybe (Just (TaggedMaybe Nothing))@ without loss.
newtype TaggedMaybe a = TaggedMaybe { unTaggedMaybe :: Maybe a }
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable, Generic)

instance NFData a => NFData (TaggedMaybe a)

-- | Raw, already-encoded valid UTF-8 JSON byte slice.
-- Useful for zero-copy pass-through or deferred decoding of arbitrary JSON subtrees.
newtype RawJson = RawJson { unRawJson :: BS.ByteString }
  deriving (Show, Eq, Ord, Generic)

instance NFData RawJson
