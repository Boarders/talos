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
  ( -- * Common scalar types re-exported for ergonomics
    Int64
  , Text
    -- * Typeclasses & deriving
  , FromJson(..)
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
  , mkRawJson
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
  , bufferToByteString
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
  , decodeStreamPadded
  , decodeStreamWith
  , decodeStreamWithMaxDepth
  , decodeStreamPaddedWithMaxDepth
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
    -- * Core On-Demand Decoder combinators, path projections & ObjectQuery
  , Decoder
  , JsonType(..)
  , peekType
  , skipValue
  , failDecoder
  , tryOrElse
  , lookAhead
  , withMaxDepth
  , decodeInt64
  , decodeInt
  , decodeWord64
  , decodeInteger
  , decodeDouble
  , decodeFloat32
  , decodeScientific
  , decodeBool
  , decodeNull
  , decodeText
  , decodeTextCopy
  , decodeNullable
  , decodeRawJson
  , atField
  , atFieldUtf8
  , atIndex
  , withArrayFold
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
  , foldFieldUtf8
  , foldPointer
  , foldManyF
  , foldManyPaddedF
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
  , withMaxDepthT
  , decodeNullableT
  , decodeRawJsonT
  , decodeStreamT
  , decodeStreamPaddedT
  , decodeStreamWithMaxDepthT
  , decodeStreamPaddedWithMaxDepthT
  , decodeT
  , decodeLazyT
  , decodeFromTextT
  , decodeFileT
  , decodeWithT
  , withArrayFoldT
  , withObjectT
  , withObjectFieldsT
  , withObjectUniqueT
  , withObjectSingleT
  , atFieldT
  , atFieldUtf8T
  , atFieldOptT
  , atIndexT
  , atPointerT
  , atPointerTextT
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
  , foldListM
  , premapFM
  , filterFM
  , handlesFM
  , mapM_F
  , foldArrayM
  , foldFieldM
  , foldPointerM
    -- * NDJSON & incremental streaming
  , decodeMany
  , decodeManyWithMaxDepth
  , decodeManyStream
  , decodeManyStreamPadded
  , decodeManyWith
  , foldMany
  , foldManyPadded
  , foldManyWith
  , foldNdjsonSource
  , foldNdjsonHandle
  , foldNdjsonFile
  , NdjsonCarry
  , emptyNdjsonCarry
  , ndjsonCarryBytes
  , ndjsonCarryLength
  , defaultMaxLineBytes
  , feedNdjsonChunk
  , feedNdjsonChunkBounded
  , finishNdjson
  , feedNdjsonChunkLenient
  , finishNdjsonLenient
  , feedNdjsonChunkPure
  , finishNdjsonPure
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
  , locateJsonErrorPadded
  , FormatOptions(..)
  , defaultFormatOptions
  , ansiFormatOptions
  , asciiFormatOptions
  , formatJsonError
  , formatJsonErrorPadded
  , formatJsonErrorWith
  , formatJsonErrorWithPadded
  ) where

import Data.Int (Int64)
import Data.Talos
import Data.Text (Text)
import GHC.Generics (Generic, Generically(..))
