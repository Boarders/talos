{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Fast, zero-FFI JSON encoding built on 'Data.ByteString.Builder.Builder'
-- with GHC 10.0 SIMD-accelerated UTF-8 string escaping and full 'GHC.Generics'
-- support (including @deriving via (Generically a)@).
module Data.Talos.Encode
  ( -- * Encoding builder & top-level entrypoints
    Encoding(..)
  , encode
  , encodeLazy
  , encodeToText
  , encodeFile
  , encodeHandle
  , encodeToSink
  , encodeMany
  , encodeNdjsonFile
  , toBuilder
    -- * Pretty printing
  , PrettyConfig(..)
  , defaultPrettyConfig
  , encodePretty
  , encodePrettyWith
  , prettyFormatJson
    -- * Composable object & array builders (also used by Data.Talos.Encode.Do)
  , Fields(..)
  , Elems(..)
  , object
  , array
  , (.=)
  , fieldE
  , omitNothing
  , item
  , itemE
    -- * Typeclasses
  , ToJson(..)
  , ToJsonKey(..)
  , ToJsonField(..)
    -- * Low-level encoding primitives (also used by Template Haskell derivers)
  , nullEncoding
  , boolEncoding
  , int64Encoding
  , word64Encoding
  , doubleEncoding
  , floatEncoding
  , integerEncoding
  , scientificEncoding
  , textEncoding
  , rawJsonEncoding
  , staticAddrEncoding#
  , char7Encoding
  , byteStringEncoding
  , listEncoding
  , foldableEncoding
  , objectPairsEncoding
  , fieldPairEncoding
    -- * Generic encoding
  , GToJson(..)
  , genericToEncoding
  , genericToEncodingWith
    -- * Internal helpers exported for TH deriver
  , encodePreEscapedKey
  , escapeKeyBytes
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Internal as LBSI
import qualified Data.Fixed as Fixed
import Data.Foldable (toList)
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Talos.Internal.Encode
  ( encodeDoubleBuilder, encodeFloatBuilder, encodeInt64Builder
  , encodeStaticAddr#, encodeTextBuilder, encodeWord64Builder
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
import Data.Void (Void, absurd)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Exts (Addr#, Int#)
import GHC.Generics
import GHC.TypeLits (KnownSymbol, symbolVal)
import Numeric.Natural (Natural)
import System.IO (Handle, IOMode(..), withBinaryFile)

-- $setup
-- >>> :set -XOverloadedStrings -XTypeApplications
-- >>> import Data.Talos.Encode
-- >>> import Data.Text (Text)

--------------------------------------------------------------------------------
-- Encoding newtype & primitives
--------------------------------------------------------------------------------

-- | An already-serialized JSON fragment backed by a 'BSB.Builder'.
newtype Encoding = Encoding { unEncoding :: BSB.Builder }

instance Semigroup Encoding where
  {-# INLINE (<>) #-}
  Encoding a <> Encoding b = Encoding (a <> b)

instance Monoid Encoding where
  {-# INLINE mempty #-}
  mempty = Encoding mempty

-- | Extract the underlying 'BSB.Builder' for streaming to sockets or handles.
{-# INLINE toBuilder #-}
toBuilder :: Encoding -> BSB.Builder
toBuilder = unEncoding

-- | Encode any 'ToJson' value to a strict UTF-8 'BS.ByteString'.
--
-- >>> encode (315 :: Int, "Great Northern" :: Text)
-- "[315,\"Great Northern\"]"
{-# INLINE encode #-}
encode :: ToJson a => a -> BS.ByteString
encode = LBS.toStrict . encodeLazy

-- | Encode any 'ToJson' value to a lazy UTF-8 'LBS.ByteString'.
{-# INLINE encodeLazy #-}
encodeLazy :: ToJson a => a -> LBS.ByteString
encodeLazy = BSB.toLazyByteString . unEncoding . toEncoding

-- | Encode any 'ToJson' value directly to strict UTF-8 'T.Text'.
-- Uses lenient UTF-8 decoding so even an unchecked 'RawJson' payload cannot
-- throw a pure 'TE.UnicodeException'.
--
-- >>> encodeToText ["monad", "comonad" :: Text]
-- "[\"monad\",\"comonad\"]"
{-# INLINE encodeToText #-}
encodeToText :: ToJson a => a -> T.Text
encodeToText = TE.decodeUtf8With (\_ _ -> Just '\xFFFD') . encode

-- | Stream a JSON-encoded value directly to a file (zero intermediate strict 'BS.ByteString').
encodeFile :: ToJson a => FilePath -> a -> IO ()
encodeFile path a = withBinaryFile path WriteMode (`encodeHandle` a)

-- | Stream a JSON-encoded value directly into an open 'Handle' (e.g. @stdout@ or @socketToHandle@).
encodeHandle :: ToJson a => Handle -> a -> IO ()
encodeHandle h = BSB.hPutBuilder h . unEncoding . toEncoding

-- | Transport-agnostic encoder streaming chunked UTF-8 bytes into any sink callback
-- (e.g. @Socket.sendAll sock@ or TLS @sendData@).
encodeToSink :: ToJson a => (BS.ByteString -> IO ()) -> a -> IO ()
encodeToSink sink = go . encodeLazy
  where
    go LBSI.Empty        = pure ()
    go (LBSI.Chunk c cs) = sink c >> go cs

-- | Encode a list of values as newline-delimited JSON (NDJSON / JSON Lines),
-- one value per line terminated by @\'\\n\'@.
--
-- >>> encodeMany ["Silencio", "Sycamore" :: Text]
-- "\"Silencio\"\n\"Sycamore\"\n"
encodeMany :: ToJson a => [a] -> BS.ByteString
encodeMany xs =
  LBS.toStrict . BSB.toLazyByteString $
    foldMap (\x -> unEncoding (toEncoding x) <> BSB.char7 '\n') xs

-- | Stream a list of values as NDJSON directly to a file.
encodeNdjsonFile :: ToJson a => FilePath -> [a] -> IO ()
encodeNdjsonFile path xs =
  withBinaryFile path WriteMode $ \h ->
    BSB.hPutBuilder h (foldMap (\x -> unEncoding (toEncoding x) <> BSB.char7 '\n') xs)

--------------------------------------------------------------------------------
-- Pretty printing (single-pass formatting over canonical UTF-8 JSON bytes)
--------------------------------------------------------------------------------

-- | Configuration for 'encodePrettyWith' and 'prettyFormatJson'.
data PrettyConfig = PrettyConfig
  { prettyIndent           :: !Int  -- ^ Number of spaces per indentation level (default: 2)
  , prettySpacesAfterColon :: !Bool -- ^ Insert a space after @:@ in object entries (default: True)
  } deriving (Show, Eq)

-- | Default pretty-printing configuration: 2-space indent, space after colon.
defaultPrettyConfig :: PrettyConfig
defaultPrettyConfig = PrettyConfig
  { prettyIndent           = 2
  , prettySpacesAfterColon = True
  }

-- | Pretty-print any 'ToJson' value with 'defaultPrettyConfig' (2-space indentation).
--
-- >>> encodePretty (object ("lodge" .= ("white" :: Text) <> "empty" .= ([] :: [Int])))
-- "{\n  \"lodge\": \"white\",\n  \"empty\": []\n}"
encodePretty :: ToJson a => a -> BS.ByteString
encodePretty = encodePrettyWith defaultPrettyConfig

-- | Pretty-print any 'ToJson' value using a custom 'PrettyConfig'.
-- Preserves exact object key order and exact number formatting without building a DOM.
encodePrettyWith :: ToJson a => PrettyConfig -> a -> BS.ByteString
encodePrettyWith cfg = prettyFormatJson cfg . encode

-- | Format valid canonical UTF-8 JSON bytes with indentation and newlines.
-- Empty containers stay compact (@{}@ / @[]@), and string/scalar slices are
-- copied in bulk rather than byte-by-byte.
--
-- >>> prettyFormatJson defaultPrettyConfig "{\"lodge\":\"white\",\"empty\":[]}"
-- "{\n  \"lodge\": \"white\",\n  \"empty\": []\n}"
prettyFormatJson :: PrettyConfig -> BS.ByteString -> BS.ByteString
prettyFormatJson cfg bs =
  LBS.toStrict . BSB.toLazyByteString $ go 0 0
  where
    !len    = BS.length bs
    !step   = max 0 (prettyIndent cfg)
    !colonB = if prettySpacesAfterColon cfg then BSB.byteString ": " else BSB.char7 ':'

    -- Shared pre-allocated block of 256 ASCII spaces so indentation never allocates
    -- O(depth) fresh ByteStrings per newline.
    indentB :: Int -> BSB.Builder
    indentB !lvl = emitSpaces (lvl * step)
      where
        emitSpaces !n
          | n <= 0    = mempty
          | n <= 256  = BSB.byteString (BS.take n prettySpaces256)
          | otherwise = BSB.byteString prettySpaces256 <> emitSpaces (n - 256)

    nextNonWs !i
      | i >= len = Nothing
      | otherwise =
          let !b = BS.index bs i
          in if b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D
               then nextNonWs (i + 1)
               else Just (i, b)

    -- Advance past a JSON string starting at opening '"' (index `i`), returning
    -- the index immediately after the closing '"' (or `len` if unterminated).
    scanStringEnd !i = loop (i + 1) False
      where
        loop !j !esc
          | j >= len = len
          | esc      = loop (j + 1) False
          | otherwise =
              let !b = BS.index bs j
              in if b == 0x22
                   then j + 1
                   else if b == 0x5C
                     then loop (j + 1) True
                     else loop (j + 1) False

    -- Advance past an unquoted JSON scalar token (number / true / false / null).
    scanAtomEnd !i = loop (i + 1)
      where
        loop !j
          | j >= len = len
          | otherwise =
              let !b = BS.index bs j
              in if b == 0x20 || b == 0x09 || b == 0x0A || b == 0x0D
                    || b == 0x2C || b == 0x3A || b == 0x5B || b == 0x5D
                    || b == 0x7B || b == 0x7D || b == 0x22
                   then j
                   else loop (j + 1)

    go !i !lvl
      | i >= len = mempty
      | otherwise =
          let !b = BS.index bs i
          in case b of
               0x20 -> go (i + 1) lvl
               0x09 -> go (i + 1) lvl
               0x0A -> go (i + 1) lvl
               0x0D -> go (i + 1) lvl
               0x22 ->
                 let !end = scanStringEnd i
                     !slice = BS.take (end - i) (BS.drop i bs)
                 in BSB.byteString slice <> go end lvl
               0x3A -> colonB <> go (i + 1) lvl
               0x2C -> BSB.char7 ',' <> BSB.char7 '\n' <> indentB lvl <> go (i + 1) lvl
               0x7B -> -- '{'
                 case nextNonWs (i + 1) of
                   Just (j, 0x7D) -> BSB.byteString "{}" <> go (j + 1) lvl
                   _ -> let !lvl' = lvl + 1
                        in BSB.char7 '{' <> BSB.char7 '\n' <> indentB lvl' <> go (i + 1) lvl'
               0x5B -> -- '['
                 case nextNonWs (i + 1) of
                   Just (j, 0x5D) -> BSB.byteString "[]" <> go (j + 1) lvl
                   _ -> let !lvl' = lvl + 1
                        in BSB.char7 '[' <> BSB.char7 '\n' <> indentB lvl' <> go (i + 1) lvl'
               0x7D -> -- '}'
                 let !lvl' = max 0 (lvl - 1)
                 in BSB.char7 '\n' <> indentB lvl' <> BSB.char7 '}' <> go (i + 1) lvl'
               0x5D -> -- ']'
                 let !lvl' = max 0 (lvl - 1)
                 in BSB.char7 '\n' <> indentB lvl' <> BSB.char7 ']' <> go (i + 1) lvl'
               _ ->
                 let !end = scanAtomEnd i
                     !slice = BS.take (end - i) (BS.drop i bs)
                 in BSB.byteString slice <> go end lvl

{-# NOINLINE prettySpaces256 #-}
prettySpaces256 :: BS.ByteString
prettySpaces256 = BS.replicate 256 0x20

--------------------------------------------------------------------------------
-- Composable comma-interspersing Monoids (Fields for objects, Elems for arrays)
--------------------------------------------------------------------------------

-- | Comma-interspersing 'Monoid' of encoded JSON object key-value pairs.
-- Use '(.=)' and 'omitNothing' to build fields and wrap them with 'object'
-- (or use @QualifiedDo@ via "Data.Talos.Encode.Do").
data Fields
  = EmptyFields
  | SomeFields !Encoding

instance Semigroup Fields where
  {-# INLINE (<>) #-}
  EmptyFields  <> b            = b
  a            <> EmptyFields  = a
  SomeFields a <> SomeFields b = SomeFields (a <> char7Encoding ',' <> b)

instance Monoid Fields where
  {-# INLINE mempty #-}
  mempty = EmptyFields

-- | Comma-interspersing 'Monoid' of encoded JSON array elements.
-- Use 'item' / 'itemE' to build elements and wrap them with 'array'
-- (or use @QualifiedDo@ via "Data.Talos.Encode.Do").
data Elems
  = EmptyElems
  | SomeElems !Encoding

instance Semigroup Elems where
  {-# INLINE (<>) #-}
  EmptyElems  <> b           = b
  a           <> EmptyElems  = a
  SomeElems a <> SomeElems b = SomeElems (a <> char7Encoding ',' <> b)

instance Monoid Elems where
  {-# INLINE mempty #-}
  mempty = EmptyElems

-- | Wrap a 'Fields' sequence in @{...}@.
--
-- >>> encode (object ("agent" .= ("Dale Cooper" :: Text) <> "room" .= (315 :: Int) <> omitNothing "tulpa" (Nothing :: Maybe Text)))
-- "{\"agent\":\"Dale Cooper\",\"room\":315}"
{-# INLINE object #-}
object :: Fields -> Encoding
object EmptyFields    = Encoding (encodeStaticAddr# "{}"# 2#)
object (SomeFields e) = char7Encoding '{' <> e <> char7Encoding '}'

-- | Wrap an 'Elems' sequence in @[...]@.
--
-- >>> encode (array (item ("Kan" :: Text) <> item (1958 :: Int) <> item True))
-- "[\"Kan\",1958,true]"
{-# INLINE array #-}
array :: Elems -> Encoding
array EmptyElems    = Encoding (encodeStaticAddr# "[]"# 2#)
array (SomeElems e) = char7Encoding '[' <> e <> char7Encoding ']'

infixr 8 .=

-- | Encode a single JSON object field @"key": value@.
{-# INLINE (.=) #-}
(.=) :: ToJson v => T.Text -> v -> Fields
k .= v = SomeFields (fieldPairEncoding k (toEncoding v))

-- | Encode a single JSON object field from a pre-built 'Encoding'.
{-# INLINE fieldE #-}
fieldE :: T.Text -> Encoding -> Fields
fieldE k e = SomeFields (fieldPairEncoding k e)

-- | Emit a JSON object field only when 'Just'; emit nothing when 'Nothing'.
{-# INLINE omitNothing #-}
omitNothing :: ToJson v => T.Text -> Maybe v -> Fields
omitNothing _ Nothing  = EmptyFields
omitNothing k (Just v) = k .= v

-- | Encode a single JSON array element.
{-# INLINE item #-}
item :: ToJson v => v -> Elems
item v = SomeElems (toEncoding v)

-- | Encode a single JSON array element from a pre-built 'Encoding'.
{-# INLINE itemE #-}
itemE :: Encoding -> Elems
itemE = SomeElems

{-# INLINE nullEncoding #-}
nullEncoding :: Encoding
nullEncoding = Encoding (encodeStaticAddr# "null"# 4#)

{-# INLINE boolEncoding #-}
boolEncoding :: Bool -> Encoding
boolEncoding True  = Encoding (encodeStaticAddr# "true"# 4#)
boolEncoding False = Encoding (encodeStaticAddr# "false"# 5#)

{-# INLINE int64Encoding #-}
int64Encoding :: Int64 -> Encoding
int64Encoding = Encoding . encodeInt64Builder

{-# INLINE word64Encoding #-}
word64Encoding :: Word64 -> Encoding
word64Encoding = Encoding . encodeWord64Builder

{-# INLINE doubleEncoding #-}
doubleEncoding :: Double -> Encoding
doubleEncoding = Encoding . encodeDoubleBuilder

{-# INLINE floatEncoding #-}
floatEncoding :: Float -> Encoding
floatEncoding = Encoding . encodeFloatBuilder

{-# INLINE integerEncoding #-}
integerEncoding :: Integer -> Encoding
integerEncoding !n
  | n >= toInteger (minBound :: Int64) && n <= toInteger (maxBound :: Int64) =
      int64Encoding (fromInteger n)
  | otherwise = Encoding (BSB.integerDec n)

-- | Compact, overflow-safe JSON encoding for 'Sci.Scientific':
--
-- * Strips trailing zeros from the coefficient (using arbitrary-precision
--   'Integer' arithmetic for the adjusted exponent so even @scientific 123 maxBound@
--   never suffers 'Int' wraparound).
-- * Never expands large exponents into hundreds of zeros (unlike @aeson@, which
--   expands up to @e <= 1024@).
-- * Emits clean integers/decimals for small magnitudes and compact exponential
--   notation without redundant @.0@ (e.g. @1e1000@, @1.23e1002@, @1e-5@) outside.
scientificEncoding :: Sci.Scientific -> Encoding
scientificEncoding !s =
  let !c = Sci.coefficient s
      !e = Sci.base10Exponent s
  in if c == 0
       then Encoding (BSB.char7 '0')
       else
         let !neg = c < 0
             !rawDigits = show (abs c)
             !nRaw = length rawDigits
             !stripped = dropTrailingZeros rawDigits
             !nSig = length stripped
             !dropped = nRaw - nSig
             -- True value is (-1)^neg * (stripped :: Integer) * 10^eBig
             !eBig = toInteger e + toInteger dropped
             !signB = if neg then BSB.char7 '-' else mempty
         in Encoding (signB <> formatCompact stripped nSig eBig)
  where
    dropTrailingZeros :: String -> String
    dropTrailingZeros = reverse . dropWhile (== '0') . reverse

    formatCompact :: String -> Int -> Integer -> BSB.Builder
    formatCompact ds nSig eBig
      -- Exact integer with no trailing zeros: plain digits are always shortest
      | eBig == 0 =
          BSB.string7 ds
      -- Exact 64-bit-range integer (<= 20 digits, covering all Int64/Word64 values):
      -- emit plain integer digits so normalized Scientific integers (e.g. from
      -- Aeson.Value) stay exact integer JSON tokens without huge zero expansion.
      | eBig > 0 && toInteger nSig + eBig <= 20 =
          BSB.string7 ds <> BSB.string7 (replicate (fromInteger eBig) '0')
      -- Decimal with integer part (e.g. 123.45): always shorter than exponential form
      | eBig < 0 && toInteger nSig + eBig >= 1 =
          let !splitPos = nSig + fromInteger eBig
              (intPart, fracPart) = splitAt splitPos ds
          in BSB.string7 intPart <> BSB.char7 '.' <> BSB.string7 fracPart
      -- Small fractional value < 1 with up to 3 leading zeros (e.g. 0.1 .. 0.0001)
      | eBig < 0 && toInteger nSig + eBig >= (-3) =
          let !leadZeros = negate (nSig + fromInteger eBig)
          in BSB.byteString "0." <> BSB.string7 (replicate leadZeros '0') <> BSB.string7 ds
      -- Compact exponential form (never emits redundant ".0", never overflows Int!)
      | otherwise =
          let !sciExp = eBig + toInteger (nSig - 1)
          in case ds of
               [d0]     -> BSB.char7 d0 <> BSB.char7 'e' <> BSB.integerDec sciExp
               (d0:dr)  -> BSB.char7 d0 <> BSB.char7 '.' <> BSB.string7 dr
                             <> BSB.char7 'e' <> BSB.integerDec sciExp
               []       -> BSB.char7 '0'

{-# INLINE textEncoding #-}
textEncoding :: T.Text -> Encoding
textEncoding = Encoding . encodeTextBuilder

{-# INLINE rawJsonEncoding #-}
rawJsonEncoding :: RawJson -> Encoding
rawJsonEncoding (RawJson bs) = Encoding (BSB.byteString bs)

{-# INLINE staticAddrEncoding# #-}
staticAddrEncoding# :: Addr# -> Int# -> Encoding
staticAddrEncoding# a# l# = Encoding (encodeStaticAddr# a# l#)

{-# INLINE char7Encoding #-}
char7Encoding :: Char -> Encoding
char7Encoding = Encoding . BSB.char7

{-# INLINE byteStringEncoding #-}
byteStringEncoding :: BS.ByteString -> Encoding
byteStringEncoding = Encoding . BSB.byteString

-- | Pre-escape a JSON object key into its quoted UTF-8 bytes @"\"key\""@.
escapeKeyBytes :: T.Text -> BS.ByteString
escapeKeyBytes = LBS.toStrict . BSB.toLazyByteString . encodeTextBuilder

-- | Emit a pre-escaped @"\"key\":"@ byte string followed by a value encoding.
{-# INLINE encodePreEscapedKey #-}
encodePreEscapedKey :: BS.ByteString -> Encoding -> Encoding
encodePreEscapedKey !keyColonBs !val =
  Encoding (BSB.byteString keyColonBs <> unEncoding val)

-- | Emit a comma-separated JSON array from a list.
{-# INLINE listEncoding #-}
listEncoding :: (a -> Encoding) -> [a] -> Encoding
listEncoding f = \case
  []     -> Encoding (encodeStaticAddr# "[]"# 2#)
  (x:xs) -> Encoding (BSB.char7 '[' <> unEncoding (f x) <> go xs <> BSB.char7 ']')
  where
    go []     = mempty
    go (y:ys) = BSB.char7 ',' <> unEncoding (f y) <> go ys

-- | Emit a comma-separated JSON array from any 'Foldable'.
{-# INLINE foldableEncoding #-}
foldableEncoding :: Foldable t => (a -> Encoding) -> t a -> Encoding
foldableEncoding f = listEncoding f . toList

-- | Emit a JSON object from key-value pairs.
{-# INLINE objectPairsEncoding #-}
objectPairsEncoding :: [(T.Text, Encoding)] -> Encoding
objectPairsEncoding = \case
  []     -> Encoding (encodeStaticAddr# "{}"# 2#)
  (p:ps) -> Encoding (BSB.char7 '{' <> emitPair p <> go ps <> BSB.char7 '}')
  where
    emitPair (k, v) = encodeTextBuilder k <> BSB.char7 ':' <> unEncoding v
    go []     = mempty
    go (q:qs) = BSB.char7 ',' <> emitPair q <> go qs

-- | Emit a single @"key":value@ fragment (without braces).
{-# INLINE fieldPairEncoding #-}
fieldPairEncoding :: T.Text -> Encoding -> Encoding
fieldPairEncoding k v = Encoding (encodeTextBuilder k <> BSB.char7 ':' <> unEncoding v)

--------------------------------------------------------------------------------
-- ToJson & ToJsonKey typeclasses
--------------------------------------------------------------------------------

class ToJson a where
  toEncoding :: a -> Encoding
  default toEncoding :: (Generic a, GToJson (Rep a)) => a -> Encoding
  toEncoding = genericToEncoding

  -- | Overridden for 'Char' so 'String' encodes as a JSON string rather than an array.
  toEncodingList :: [a] -> Encoding
  {-# INLINE toEncodingList #-}
  toEncodingList = listEncoding toEncoding

-- | Types that can be encoded as JSON object keys (used by 'M.Map' and 'HM.HashMap').
class ToJsonKey k where
  toJsonKey :: k -> Encoding

instance ToJsonKey T.Text where
  {-# INLINE toJsonKey #-}
  toJsonKey = textEncoding

instance ToJsonKey TL.Text where
  {-# INLINE toJsonKey #-}
  toJsonKey = textEncoding . TL.toStrict

instance ToJsonKey String where
  {-# INLINE toJsonKey #-}
  toJsonKey = textEncoding . T.pack

instance ToJsonKey Char where
  {-# INLINE toJsonKey #-}
  toJsonKey = textEncoding . T.singleton

instance ToJsonKey Int where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> int64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Int8 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> int64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Int16 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> int64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Int32 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> int64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Int64 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> int64Encoding n <> char7Encoding '"'

instance ToJsonKey Word where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> word64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Word8 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> word64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Word16 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> word64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Word32 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> word64Encoding (fromIntegral n) <> char7Encoding '"'

instance ToJsonKey Word64 where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> word64Encoding n <> char7Encoding '"'

instance ToJsonKey Integer where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> integerEncoding n <> char7Encoding '"'

instance ToJsonKey Natural where
  {-# INLINE toJsonKey #-}
  toJsonKey n = char7Encoding '"' <> integerEncoding (toInteger n) <> char7Encoding '"'

instance ToJsonKey Time.Day where
  {-# INLINE toJsonKey #-}
  toJsonKey = textEncoding . T.pack . ISO8601.iso8601Show

instance ToJsonKey Time.UTCTime where
  {-# INLINE toJsonKey #-}
  toJsonKey = textEncoding . T.pack . ISO8601.iso8601Show

--------------------------------------------------------------------------------
-- Field omission helper (for Options.omitNothingFields)
--------------------------------------------------------------------------------

-- | Determines whether a record field value should be omitted when
-- 'omitNothingFields' is 'True'.
class ToJson a => ToJsonField a where
  omitFieldValue :: a -> Bool
  {-# INLINE omitFieldValue #-}
  omitFieldValue _ = False

instance {-# OVERLAPPING #-} ToJson a => ToJsonField (Maybe a) where
  {-# INLINE omitFieldValue #-}
  omitFieldValue Nothing  = True
  omitFieldValue (Just _) = False

instance {-# OVERLAPPABLE #-} ToJson a => ToJsonField a

--------------------------------------------------------------------------------
-- Standard ToJson instances
--------------------------------------------------------------------------------

instance (Generic a, GToJson (Rep a)) => ToJson (Generically a) where
  {-# INLINE toEncoding #-}
  toEncoding (Generically x) = genericToEncoding x

instance ToJson Void where
  toEncoding = absurd

instance ToJson () where
  {-# INLINE toEncoding #-}
  toEncoding () = nullEncoding

instance ToJson Bool where
  {-# INLINE toEncoding #-}
  toEncoding = boolEncoding

instance ToJson Ordering where
  {-# INLINE toEncoding #-}
  toEncoding LT = staticAddrEncoding# "\"LT\""# 4#
  toEncoding EQ = staticAddrEncoding# "\"EQ\""# 4#
  toEncoding GT = staticAddrEncoding# "\"GT\""# 4#

instance ToJson Int8 where
  {-# INLINE toEncoding #-}
  toEncoding = int64Encoding . fromIntegral

instance ToJson Int16 where
  {-# INLINE toEncoding #-}
  toEncoding = int64Encoding . fromIntegral

instance ToJson Int32 where
  {-# INLINE toEncoding #-}
  toEncoding = int64Encoding . fromIntegral

instance ToJson Int64 where
  {-# INLINE toEncoding #-}
  toEncoding = int64Encoding

instance ToJson Int where
  {-# INLINE toEncoding #-}
  toEncoding = int64Encoding . fromIntegral

instance ToJson Word8 where
  {-# INLINE toEncoding #-}
  toEncoding = word64Encoding . fromIntegral

instance ToJson Word16 where
  {-# INLINE toEncoding #-}
  toEncoding = word64Encoding . fromIntegral

instance ToJson Word32 where
  {-# INLINE toEncoding #-}
  toEncoding = word64Encoding . fromIntegral

instance ToJson Word64 where
  {-# INLINE toEncoding #-}
  toEncoding = word64Encoding

instance ToJson Word where
  {-# INLINE toEncoding #-}
  toEncoding = word64Encoding . fromIntegral

instance ToJson Integer where
  {-# INLINE toEncoding #-}
  toEncoding = integerEncoding

instance ToJson Natural where
  {-# INLINE toEncoding #-}
  toEncoding = integerEncoding . toInteger

instance ToJson Double where
  {-# INLINE toEncoding #-}
  toEncoding = doubleEncoding

instance ToJson Float where
  {-# INLINE toEncoding #-}
  toEncoding = floatEncoding

instance ToJson Sci.Scientific where
  {-# INLINE toEncoding #-}
  toEncoding = scientificEncoding

instance Fixed.HasResolution a => ToJson (Fixed.Fixed a) where
  {-# INLINE toEncoding #-}
  toEncoding f@(Fixed.MkFixed raw) =
    case exactPowerOf10 (Fixed.resolution f) of
      Just e  -> scientificEncoding (Sci.scientific raw (negate e))
      Nothing -> Encoding (BSB.string7 (Fixed.showFixed False f))
    where
      exactPowerOf10 :: Integer -> Maybe Int
      exactPowerOf10 n
        | n <= 0    = Nothing
        | otherwise = go 0 n
        where
          go !k 1 = Just k
          go !k m = case m `quotRem` 10 of
            (q, 0) -> go (k + 1) q
            _      -> Nothing

instance ToJson T.Text where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding

instance ToJson TL.Text where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . TL.toStrict

instance ToJson Char where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.singleton
  {-# INLINE toEncodingList #-}
  toEncodingList = textEncoding . T.pack

instance ToJson Encoding where
  {-# INLINE toEncoding #-}
  toEncoding = id

instance ToJson RawJson where
  {-# INLINE toEncoding #-}
  toEncoding = rawJsonEncoding

instance ToJson a => ToJson (Maybe a) where
  {-# INLINE toEncoding #-}
  toEncoding Nothing  = nullEncoding
  toEncoding (Just x) = toEncoding x

instance ToJson a => ToJson (TaggedMaybe a) where
  {-# INLINE toEncoding #-}
  toEncoding (TaggedMaybe Nothing)  = staticAddrEncoding# "\"Nothing\""# 9#
  toEncoding (TaggedMaybe (Just x)) =
    staticAddrEncoding# "{\"Just\":"# 8# <> toEncoding x <> char7Encoding '}'

instance (ToJson a, ToJson b) => ToJson (Either a b) where
  {-# INLINE toEncoding #-}
  toEncoding (Left a)  = staticAddrEncoding# "{\"Left\":"# 8# <> toEncoding a <> char7Encoding '}'
  toEncoding (Right b) = staticAddrEncoding# "{\"Right\":"# 9# <> toEncoding b <> char7Encoding '}'

instance ToJson a => ToJson [a] where
  {-# INLINE toEncoding #-}
  toEncoding = toEncodingList

instance ToJson a => ToJson (NonEmpty a) where
  {-# INLINE toEncoding #-}
  toEncoding (x :| xs) =
    Encoding (BSB.char7 '[' <> unEncoding (toEncoding x) <> go xs <> BSB.char7 ']')
    where
      go []     = mempty
      go (y:ys) = BSB.char7 ',' <> unEncoding (toEncoding y) <> go ys

instance ToJson a => ToJson (Identity a) where
  {-# INLINE toEncoding #-}
  toEncoding (Identity a) = toEncoding a

instance ToJson a => ToJson (Const a b) where
  {-# INLINE toEncoding #-}
  toEncoding (Const a) = toEncoding a

instance ToJson (Proxy a) where
  {-# INLINE toEncoding #-}
  toEncoding Proxy = nullEncoding

instance ToJson a => ToJson (Down a) where
  {-# INLINE toEncoding #-}
  toEncoding (Down a) = toEncoding a

instance ToJson a => ToJson (Dual a) where
  {-# INLINE toEncoding #-}
  toEncoding (Dual a) = toEncoding a

instance ToJson a => ToJson (Sum a) where
  {-# INLINE toEncoding #-}
  toEncoding (Sum a) = toEncoding a

instance ToJson a => ToJson (Product a) where
  {-# INLINE toEncoding #-}
  toEncoding (Product a) = toEncoding a

instance ToJson a => ToJson (Semi.First a) where
  {-# INLINE toEncoding #-}
  toEncoding (Semi.First a) = toEncoding a

instance ToJson a => ToJson (Semi.Last a) where
  {-# INLINE toEncoding #-}
  toEncoding (Semi.Last a) = toEncoding a

instance ToJson a => ToJson (Semi.Min a) where
  {-# INLINE toEncoding #-}
  toEncoding (Semi.Min a) = toEncoding a

instance ToJson a => ToJson (Semi.Max a) where
  {-# INLINE toEncoding #-}
  toEncoding (Semi.Max a) = toEncoding a

instance ToJson Ver.Version where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.pack . Ver.showVersion

-- Tuples (fixed-length JSON arrays)
instance (ToJson a, ToJson b) => ToJson (a, b) where
  {-# INLINE toEncoding #-}
  toEncoding (a, b) =
    char7Encoding '[' <> toEncoding a <> char7Encoding ',' <> toEncoding b <> char7Encoding ']'

instance (ToJson a, ToJson b, ToJson c) => ToJson (a, b, c) where
  {-# INLINE toEncoding #-}
  toEncoding (a, b, c) =
    char7Encoding '[' <> toEncoding a <> char7Encoding ',' <> toEncoding b
      <> char7Encoding ',' <> toEncoding c <> char7Encoding ']'

instance (ToJson a, ToJson b, ToJson c, ToJson d) => ToJson (a, b, c, d) where
  {-# INLINE toEncoding #-}
  toEncoding (a, b, c, d) =
    char7Encoding '[' <> toEncoding a <> char7Encoding ',' <> toEncoding b
      <> char7Encoding ',' <> toEncoding c <> char7Encoding ',' <> toEncoding d <> char7Encoding ']'

instance (ToJson a, ToJson b, ToJson c, ToJson d, ToJson e) => ToJson (a, b, c, d, e) where
  {-# INLINE toEncoding #-}
  toEncoding (a, b, c, d, e) =
    char7Encoding '[' <> toEncoding a <> char7Encoding ',' <> toEncoding b
      <> char7Encoding ',' <> toEncoding c <> char7Encoding ',' <> toEncoding d
      <> char7Encoding ',' <> toEncoding e <> char7Encoding ']'

-- containers
instance (ToJsonKey k, ToJson v) => ToJson (M.Map k v) where
  {-# INLINE toEncoding #-}
  toEncoding m = case M.toList m of
    []     -> staticAddrEncoding# "{}"# 2#
    (p:ps) -> char7Encoding '{' <> pair p <> go ps <> char7Encoding '}'
    where
      pair (k, v) = toJsonKey k <> char7Encoding ':' <> toEncoding v
      go []     = mempty
      go (q:qs) = char7Encoding ',' <> pair q <> go qs

instance ToJson v => ToJson (IM.IntMap v) where
  {-# INLINE toEncoding #-}
  toEncoding m = case IM.toList m of
    []     -> staticAddrEncoding# "{}"# 2#
    (p:ps) -> char7Encoding '{' <> pair p <> go ps <> char7Encoding '}'
    where
      pair (k, v) = toJsonKey k <> char7Encoding ':' <> toEncoding v
      go []     = mempty
      go (q:qs) = char7Encoding ',' <> pair q <> go qs

instance ToJson a => ToJson (Set.Set a) where
  {-# INLINE toEncoding #-}
  toEncoding = listEncoding toEncoding . Set.toList

instance ToJson IS.IntSet where
  {-# INLINE toEncoding #-}
  toEncoding = listEncoding toEncoding . IS.toList

instance ToJson a => ToJson (Seq.Seq a) where
  {-# INLINE toEncoding #-}
  toEncoding = foldableEncoding toEncoding

instance ToJson a => ToJson (Tree.Tree a) where
  {-# INLINE toEncoding #-}
  toEncoding (Tree.Node root forest) = toEncoding (root, forest)

-- unordered-containers
instance (ToJsonKey k, ToJson v) => ToJson (HM.HashMap k v) where
  {-# INLINE toEncoding #-}
  toEncoding m = case HM.toList m of
    []     -> staticAddrEncoding# "{}"# 2#
    (p:ps) -> char7Encoding '{' <> pair p <> go ps <> char7Encoding '}'
    where
      pair (k, v) = toJsonKey k <> char7Encoding ':' <> toEncoding v
      go []     = mempty
      go (q:qs) = char7Encoding ',' <> pair q <> go qs

instance ToJson a => ToJson (HS.HashSet a) where
  {-# INLINE toEncoding #-}
  toEncoding = listEncoding toEncoding . HS.toList

-- vector (boxed, unboxed, storable, primitive)
{-# INLINE encodeGenericVector #-}
encodeGenericVector :: (VG.Vector v a, ToJson a) => v a -> Encoding
encodeGenericVector v
  | n == 0    = staticAddrEncoding# "[]"# 2#
  | otherwise =
      Encoding (BSB.char7 '[' <> unEncoding (toEncoding (VG.unsafeIndex v 0)) <> go 1 <> BSB.char7 ']')
  where
    !n = VG.length v
    go !i
      | i >= n    = mempty
      | otherwise = BSB.char7 ',' <> unEncoding (toEncoding (VG.unsafeIndex v i)) <> go (i + 1)

instance ToJson a => ToJson (V.Vector a) where
  {-# INLINE toEncoding #-}
  toEncoding = encodeGenericVector

instance (VU.Unbox a, ToJson a) => ToJson (VU.Vector a) where
  {-# INLINE toEncoding #-}
  toEncoding = encodeGenericVector

instance (VS.Storable a, ToJson a) => ToJson (VS.Vector a) where
  {-# INLINE toEncoding #-}
  toEncoding = encodeGenericVector

instance (VP.Prim a, ToJson a) => ToJson (VP.Vector a) where
  {-# INLINE toEncoding #-}
  toEncoding = encodeGenericVector

-- time (ISO-8601)
instance ToJson Time.Day where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.pack . ISO8601.iso8601Show

instance ToJson Time.LocalTime where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.pack . ISO8601.iso8601Show

instance ToJson Time.UTCTime where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.pack . ISO8601.iso8601Show

instance ToJson Time.ZonedTime where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.pack . ISO8601.iso8601Show

instance ToJson Time.NominalDiffTime where
  {-# INLINE toEncoding #-}
  toEncoding = toEncoding . Time.nominalDiffTimeToSeconds

instance ToJson Time.TimeOfDay where
  {-# INLINE toEncoding #-}
  toEncoding = textEncoding . T.pack . ISO8601.iso8601Show

instance ToJson Time.DiffTime where
  {-# INLINE toEncoding #-}
  toEncoding dt = scientificEncoding (Sci.scientific (Time.diffTimeToPicoseconds dt) (-12))

instance ToJson TimeCal.DayOfWeek where
  {-# INLINE toEncoding #-}
  toEncoding TimeCal.Monday    = Encoding (encodeStaticAddr# "\"monday\""# 8#)
  toEncoding TimeCal.Tuesday   = Encoding (encodeStaticAddr# "\"tuesday\""# 9#)
  toEncoding TimeCal.Wednesday = Encoding (encodeStaticAddr# "\"wednesday\""# 11#)
  toEncoding TimeCal.Thursday  = Encoding (encodeStaticAddr# "\"thursday\""# 10#)
  toEncoding TimeCal.Friday    = Encoding (encodeStaticAddr# "\"friday\""# 8#)
  toEncoding TimeCal.Saturday  = Encoding (encodeStaticAddr# "\"saturday\""# 10#)
  toEncoding TimeCal.Sunday    = Encoding (encodeStaticAddr# "\"sunday\""# 8#)

--------------------------------------------------------------------------------
-- Full GHC.Generics ToJson deriver
--------------------------------------------------------------------------------

-- | Encode any 'Generic' value using 'defaultOptions'.
{-# INLINE genericToEncoding #-}
genericToEncoding :: (Generic a, GToJson (Rep a)) => a -> Encoding
genericToEncoding = genericToEncodingWith defaultOptions

-- | Encode any 'Generic' value using custom 'Options'.
{-# INLINE genericToEncodingWith #-}
genericToEncodingWith :: (Generic a, GToJson (Rep a)) => Options -> a -> Encoding
genericToEncodingWith opts = gToEncoding opts . from

-- | Compile-time classification of a constructor body.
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

class GToJson (f :: Type -> Type) where
  gToEncoding :: Options -> f p -> Encoding

-- Empty datatype (V1)
instance GToJson (M1 D md V1) where
  gToEncoding _ (M1 v) = case v of {}

-- Single-constructor datatype
instance (GToCon (ConShape f) f) => GToJson (M1 D md (M1 C mc f)) where
  {-# INLINE gToEncoding #-}
  gToEncoding opts (M1 (M1 x)) = gToCon @(ConShape f) opts x

-- Multi-constructor sum datatype
instance (GToSum (AllNullary (a :+: b)) (a :+: b)) => GToJson (M1 D md (a :+: b)) where
  {-# INLINE gToEncoding #-}
  gToEncoding opts (M1 x) = gToSum @(AllNullary (a :+: b)) opts x

--------------------------------------------------------------------------------
-- Single constructor encoding by shape
--------------------------------------------------------------------------------

class GToCon (k :: ConKind) (f :: Type -> Type) where
  gToCon :: Options -> f p -> Encoding

instance GToCon 'KNullary U1 where
  {-# INLINE gToCon #-}
  gToCon _ U1 = nullEncoding

instance ToJson a => GToCon 'KUnaryPos (M1 S ms (K1 R a)) where
  {-# INLINE gToCon #-}
  gToCon _ (M1 (K1 a)) = toEncoding a

instance (KnownSymbol name, ToJson a, ToJsonField a)
      => GToCon 'KUnaryRec (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) where
  {-# INLINE gToCon #-}
  gToCon opts (M1 (K1 a))
    | unwrapUnaryRecords opts = toEncoding a
    | omitNothingFields opts && omitFieldValue a = staticAddrEncoding# "{}"# 2#
    | otherwise =
        let !k = T.pack (fieldLabelModifier opts (symbolVal (Proxy @name)))
        in char7Encoding '{' <> fieldPairEncoding k (toEncoding a) <> char7Encoding '}'

instance GToRecordFields f => GToCon 'KRecord f where
  {-# INLINE gToCon #-}
  gToCon opts x
    | omitNothingFields opts =
        char7Encoding '{' <> emitFieldList (gToRecordFields opts x) <> char7Encoding '}'
    | otherwise =
        char7Encoding '{' <> gToRecordStatic opts True x <> char7Encoding '}'

instance GToPositional f => GToCon 'KPositional f where
  {-# INLINE gToCon #-}
  gToCon _ x =
    let !elems = gToPositional x
    in char7Encoding '[' <> emitCommaSep elems <> char7Encoding ']'

--------------------------------------------------------------------------------
-- Record fields & positional elements
--------------------------------------------------------------------------------

-- | Strict builder list for emitting comma-separated fields/elements with
-- zero extra intermediate strings (handles omitted 'Nothing' fields cleanly).
data EmitSeq = EmitEmpty | EmitOne !Encoding | EmitCat !EmitSeq !EmitSeq

{-# INLINE emitFieldList #-}
emitFieldList :: EmitSeq -> Encoding
emitFieldList seq0 = snd (go False seq0)
  where
    go !hasPrev EmitEmpty = (hasPrev, mempty)
    go !hasPrev (EmitOne e)
      | hasPrev   = (True, char7Encoding ',' <> e)
      | otherwise = (True, e)
    go !hasPrev (EmitCat a b) =
      let (!p1, !e1) = go hasPrev a
          (!p2, !e2) = go p1 b
      in (p2, e1 <> e2)

{-# INLINE emitCommaSep #-}
emitCommaSep :: EmitSeq -> Encoding
emitCommaSep = emitFieldList

class GToRecordFields (f :: Type -> Type) where
  gToRecordFields :: Options -> f p -> EmitSeq
  gToRecordStatic :: Options -> Bool -> f p -> Encoding

instance (GToRecordFields f, GToRecordFields g) => GToRecordFields (f :*: g) where
  {-# INLINE gToRecordFields #-}
  gToRecordFields opts (x :*: y) =
    EmitCat (gToRecordFields opts x) (gToRecordFields opts y)
  {-# INLINE gToRecordStatic #-}
  gToRecordStatic opts isFirst (x :*: y) =
    gToRecordStatic opts isFirst x <> gToRecordStatic opts False y

instance (KnownSymbol name, ToJson a, ToJsonField a)
      => GToRecordFields (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) where
  {-# INLINE gToRecordFields #-}
  gToRecordFields opts (M1 (K1 a))
    | omitNothingFields opts && omitFieldValue a = EmitEmpty
    | otherwise =
        let !kBs = escapeKeyBytes (T.pack (fieldLabelModifier opts (symbolVal (Proxy @name)))) <> ":"
        in EmitOne (encodePreEscapedKey kBs (toEncoding a))
  {-# INLINE gToRecordStatic #-}
  gToRecordStatic opts isFirst (M1 (K1 a)) =
    let !kBs = escapeKeyBytes (T.pack (fieldLabelModifier opts (symbolVal (Proxy @name)))) <> ":"
    in (if isFirst then mempty else char7Encoding ',') <> encodePreEscapedKey kBs (toEncoding a)

class GToPositional (f :: Type -> Type) where
  gToPositional :: f p -> EmitSeq

instance (GToPositional f, GToPositional g) => GToPositional (f :*: g) where
  {-# INLINE gToPositional #-}
  gToPositional (x :*: y) = EmitCat (gToPositional x) (gToPositional y)

instance ToJson a => GToPositional (M1 S ms (K1 R a)) where
  {-# INLINE gToPositional #-}
  gToPositional (M1 (K1 a)) = EmitOne (toEncoding a)

--------------------------------------------------------------------------------
-- Multi-constructor sum encoding (all 5 SumEncoding strategies)
--------------------------------------------------------------------------------

class GToSum (allNullary :: Bool) (f :: Type -> Type) where
  gToSum :: Options -> f p -> Encoding

instance (GToSumBranch f, GToSumBranch g) => GToSum 'True (f :+: g) where
  {-# INLINE gToSum #-}
  gToSum opts x
    | allNullaryToStringTag opts = gToNullaryTag opts x
    | otherwise                  = gToSumBranch opts x

instance (GToSumBranch f, GToSumBranch g) => GToSum 'False (f :+: g) where
  {-# INLINE gToSum #-}
  gToSum = gToSumBranch

class GToSumBranch (f :: Type -> Type) where
  gToNullaryTag :: Options -> f p -> Encoding
  gToSumBranch  :: Options -> f p -> Encoding

instance (GToSumBranch f, GToSumBranch g) => GToSumBranch (f :+: g) where
  {-# INLINE gToNullaryTag #-}
  gToNullaryTag opts (L1 l) = gToNullaryTag opts l
  gToNullaryTag opts (R1 r) = gToNullaryTag opts r
  {-# INLINE gToSumBranch #-}
  gToSumBranch opts (L1 l) = gToSumBranch opts l
  gToSumBranch opts (R1 r) = gToSumBranch opts r

instance (KnownSymbol conName, GToTaggedCon (ConShape f) f)
      => GToSumBranch (M1 C ('MetaCons conName fix isRec) f) where
  {-# INLINE gToNullaryTag #-}
  gToNullaryTag opts _ =
    textEncoding (T.pack (constructorTagModifier opts (symbolVal (Proxy @conName))))

  {-# INLINE gToSumBranch #-}
  gToSumBranch opts (M1 x) =
    let !tagText = T.pack (constructorTagModifier opts (symbolVal (Proxy @conName)))
    in gToTaggedCon @(ConShape f) opts tagText x

class GToTaggedCon (k :: ConKind) (f :: Type -> Type) where
  gToTaggedCon :: Options -> T.Text -> f p -> Encoding

-- Nullary branch inside a sum
instance GToTaggedCon 'KNullary U1 where
  {-# INLINE gToTaggedCon #-}
  gToTaggedCon opts tagText U1 = case sumEncoding opts of
    ExternallyTagged     -> textEncoding tagText
    InternallyTagged t _ -> char7Encoding '{' <> fieldPairEncoding t (textEncoding tagText) <> char7Encoding '}'
    AdjacentlyTagged t _ -> char7Encoding '{' <> fieldPairEncoding t (textEncoding tagText) <> char7Encoding '}'
    TwoElemArray         -> char7Encoding '[' <> textEncoding tagText <> staticAddrEncoding# ",null]"# 6#
    Untagged             -> nullEncoding

-- Record branch inside a sum (merges tag field under InternallyTagged!)
instance GToRecordFields f => GToTaggedCon 'KRecord f where
  {-# INLINE gToTaggedCon #-}
  gToTaggedCon opts tagText x =
    let !fieldsSeq = gToRecordFields opts x
        !objEnc    = char7Encoding '{' <> emitFieldList fieldsSeq <> char7Encoding '}'
    in case sumEncoding opts of
         ExternallyTagged ->
           char7Encoding '{' <> fieldPairEncoding tagText objEnc <> char7Encoding '}'
         InternallyTagged t _ ->
           let !tagSeq = EmitOne (fieldPairEncoding t (textEncoding tagText))
           in char7Encoding '{' <> emitFieldList (EmitCat tagSeq fieldsSeq) <> char7Encoding '}'
         AdjacentlyTagged t c ->
           char7Encoding '{' <> fieldPairEncoding t (textEncoding tagText)
             <> char7Encoding ',' <> fieldPairEncoding c objEnc <> char7Encoding '}'
         TwoElemArray ->
           char7Encoding '[' <> textEncoding tagText <> char7Encoding ',' <> objEnc <> char7Encoding ']'
         Untagged -> objEnc

-- Unary record branch inside a sum
instance (KnownSymbol name, ToJson a, ToJsonField a)
      => GToTaggedCon 'KUnaryRec (M1 S ('MetaSel ('Just name) su ss ds) (K1 R a)) where
  {-# INLINE gToTaggedCon #-}
  gToTaggedCon opts tagText x@(M1 (K1 a))
    | unwrapUnaryRecords opts = encodePayload opts tagText (toEncoding a)
    | otherwise =
        let !fieldsSeq = gToRecordFields opts x
            !objEnc    = char7Encoding '{' <> emitFieldList fieldsSeq <> char7Encoding '}'
        in case sumEncoding opts of
             ExternallyTagged ->
               char7Encoding '{' <> fieldPairEncoding tagText objEnc <> char7Encoding '}'
             InternallyTagged t _ ->
               let !tagSeq = EmitOne (fieldPairEncoding t (textEncoding tagText))
               in char7Encoding '{' <> emitFieldList (EmitCat tagSeq fieldsSeq) <> char7Encoding '}'
             AdjacentlyTagged t c ->
               char7Encoding '{' <> fieldPairEncoding t (textEncoding tagText)
                 <> char7Encoding ',' <> fieldPairEncoding c objEnc <> char7Encoding '}'
             TwoElemArray ->
               char7Encoding '[' <> textEncoding tagText <> char7Encoding ',' <> objEnc <> char7Encoding ']'
             Untagged -> objEnc

-- Unary non-record branch inside a sum
instance ToJson a => GToTaggedCon 'KUnaryPos (M1 S ms (K1 R a)) where
  {-# INLINE gToTaggedCon #-}
  gToTaggedCon opts tagText (M1 (K1 a)) = encodePayload opts tagText (toEncoding a)

-- Positional multi-field branch inside a sum
instance GToPositional f => GToTaggedCon 'KPositional f where
  {-# INLINE gToTaggedCon #-}
  gToTaggedCon opts tagText x =
    let !arrEnc = char7Encoding '[' <> emitCommaSep (gToPositional x) <> char7Encoding ']'
    in encodePayload opts tagText arrEnc

{-# INLINE encodePayload #-}
encodePayload :: Options -> T.Text -> Encoding -> Encoding
encodePayload opts tagText payload = case sumEncoding opts of
  ExternallyTagged ->
    char7Encoding '{' <> fieldPairEncoding tagText payload <> char7Encoding '}'
  InternallyTagged t c ->
    char7Encoding '{' <> fieldPairEncoding t (textEncoding tagText)
      <> char7Encoding ',' <> fieldPairEncoding c payload <> char7Encoding '}'
  AdjacentlyTagged t c ->
    char7Encoding '{' <> fieldPairEncoding t (textEncoding tagText)
      <> char7Encoding ',' <> fieldPairEncoding c payload <> char7Encoding '}'
  TwoElemArray ->
    char7Encoding '[' <> textEncoding tagText <> char7Encoding ',' <> payload <> char7Encoding ']'
  Untagged -> payload
