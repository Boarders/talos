-- | Curated, batteries-included single import for everyday @talos@ usage.
--
-- Re-exports decoding and encoding entrypoints (strict/lazy 'Data.ByteString.ByteString',
-- 'Data.Text.Text', 'FilePath', 'System.IO.Handle', and transport-agnostic pull/sink
-- callbacks for sockets/TLS/HTTP), composable 'Fold' streaming aggregations,
-- declarative 'ObjectQuery' and type-level path projections ('At', 'AtOpt',
-- 'AtPath', 'AtIndex'), 'Fields'/'Elems' encoding builders, 'GHC.Generics' /
-- Template Haskell derivers, RFC 6901 JSON Pointer navigation, 'JsonValue',
-- and rich cold error diagnostics.
--
-- For @QualifiedDo@ encoding blocks, additionally import @"Data.Talos.Encode.Do"@
-- qualified (e.g. @import qualified Data.Talos.Encode.Do as J@).
-- For low-level streaming cursor primitives ('RawKey', 'withObject', 'ArraySeq'),
-- import "Data.Talos.OnDemand" or "Data.Talos".
module Data.Talos.Prelude
  ( -- * Typeclasses & deriving
    FromJson(..)
  , FromJsonKey(..)
  , ToJson(..)
  , ToJsonKey(..)
  , Generic
  , Generically(..)
  , Options(..)
  , SumEncoding(..)
  , defaultOptions
  , camelToSnake
  , stripPrefixLower
  , TaggedMaybe(..)
  , RawJson(..)
  , genericDecodeJson
  , genericDecodeJsonWith
  , genericToEncoding
  , genericToEncodingWith
  , deriveFromJson
  , deriveToJson
  , deriveJson
    -- * Decoding (memory, files, handles, transport-agnostic sources)
  , PaddedBuffer
  , fromByteString
  , readPaddedFile
  , Parser
  , newParser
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
    -- * Encoding & pretty-printing (memory, files, handles, transport-agnostic sinks)
  , Encoding
  , encode
  , encodeLazy
  , encodeToText
  , encodeFile
  , encodeHandle
  , encodeToSink
  , encodeMany
  , encodeNdjsonFile
  , toBuilder
  , PrettyConfig(..)
  , defaultPrettyConfig
  , encodePretty
  , encodePrettyWith
  , prettyFormatJson
    -- * Composable object & array encoding builders
  , Fields(..)
  , Elems(..)
  , object
  , array
  , (.=)
  , fieldE
  , omitNothing
  , item
  , itemE
    -- * Declarative path projections & single-pass ObjectQuery
  , Decoder
  , At(..)
  , AtOpt(..)
  , AtPath(..)
  , FromJsonPath(..)
  , AtIndex(..)
  , ObjectQuery
  , runObjectQuery
  , field
  , fieldOpt
  , fieldDefault
  , fieldPath
  , fieldOptPath
  , fieldDefaultPath
  , fieldWith
  , fieldOptWith
  , fieldDefaultWith
  , fieldPathWith
  , fieldOptPathWith
  , fieldDefaultPathWith
  , nested
    -- * Composable single-pass streaming Folds
  , Fold(..)
  , foldList
  , premapF
  , filterF
  , handlesF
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
  , foldArray
  , foldField
  , foldPointer
  , foldManyF
  , foldManyWithF
  , foldNdjsonSourceF
  , foldNdjsonHandleF
  , foldNdjsonFileF
    -- * Effectful decoding (DecoderT, ObjectQueryT & FoldM)
  , DecoderT(..)
  , FromJsonM(..)
  , liftDecoder
  , failDecoderT
  , tryOrElseT
  , lookAheadT
  , decodeNullableT
  , decodeStreamT
  , decodeT
  , decodeWithT
  , withArrayFoldT
  , withObjectT
  , withObjectFieldsT
  , atFieldT
  , atIndexT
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
  , FoldM(..)
  , generalizeFold
  , premapFM
  , filterFM
  , mapM_F
  , foldArrayM
  , foldFieldM
    -- * NDJSON & incremental streaming
  , decodeMany
  , decodeManyStream
  , decodeManyWith
  , foldMany
  , foldManyWith
  , foldNdjsonSource
  , foldNdjsonHandle
  , foldNdjsonFile
  , NdjsonCarry
  , emptyNdjsonCarry
  , feedNdjsonChunk
  , finishNdjson
  , feedNdjsonChunkLenient
  , finishNdjsonLenient
    -- * RFC 6901 JSON Pointer & dynamic AST
  , JsonPointer(..)
  , PointerSegment(..)
  , parsePointer
  , formatPointer
  , atPointer
  , atPointerText
  , JsonValue(..)
  , decodeValue
  , decodeValueWithMaxDepth
  , encodeValue
    -- * Errors & cold diagnostics
  , ScanError(..)
  , PathSegment(..)
  , JsonError(..)
  , unwrapErrorPath
  , formatPath
  , ErrorLocation(..)
  , locateJsonError
  , FormatOptions(..)
  , defaultFormatOptions
  , ansiFormatOptions
  , asciiFormatOptions
  , formatJsonError
  , formatJsonErrorWith
  ) where

import Data.Talos
import GHC.Generics (Generic, Generically(..))
