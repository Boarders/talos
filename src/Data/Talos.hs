-- | Public top-level facade for @talos@: a pure Haskell, zero-FFI
-- SIMD-accelerated On-Demand & Serde-style JSON parser and encoder.
--
-- Architecture overview (bottom to top):
--
-- 1. 'Data.Talos.Internal.Buffer' — 64-byte-aligned, space-padded UTF-8 'PaddedBuffer'.
-- 2. 'Data.Talos.Internal.Scan' — 128-bit NEON/SSE SIMD (GHC >= 10.0) or
--    portable 64-bit SWAR structural indexer + UTF-8 validator.
-- 3. 'Data.Talos.OnDemand' — Layer 1: unboxed streaming cursor ('Decoder',
--    'skipValue', 'RawKey', 'withObject', 'withArrayFold', 'runArraySeq', 'atField').
-- 4. 'Data.Talos.Decode' — Layer 2: serde-like 'FromJson' typeclass,
--    reusable 'Parser', standard instances, and full 'GHC.Generics' / @Generically@ support.
-- 5. 'Data.Talos.Encode' — SIMD-accelerated 'ToJson' / 'Encoding' writer
--    with symmetric 'GHC.Generics' / @Generically@ support.
-- 6. 'Data.Talos.Derive' — Template Haskell 'deriveFromJson', 'deriveToJson',
--    and 'deriveJson' with zero-allocation key dispatch and pre-escaped static keys.
module Data.Talos
  ( -- * Buffers
    PaddedBuffer
  , fromByteString
  , readPaddedFile
  , bufferLength
    -- * Structural scan backend inspection
  , ScanBackend(..)
  , simdAvailable
  , defaultBackend
    -- * Errors & cold diagnostics
  , ScanError(..)
  , PathSegment(..)
  , JsonError(..)
  , prependPath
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
    -- * Options & wrappers
  , Options(..)
  , SumEncoding(..)
  , defaultOptions
  , camelToSnake
  , stripPrefixLower
  , TaggedMaybe(..)
  , RawJson(..)
    -- * Reusable parser & top-level decoding
  , Parser
  , newParser
  , newParserWithBackend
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
    -- * NDJSON & multi-document streaming (library-agnostic)
  , decodeMany
  , decodeManyStream
  , decodeManyWith
  , foldMany
  , foldManyWith
  , NdjsonCarry
  , emptyNdjsonCarry
  , ndjsonCarryBytes
  , feedNdjsonChunk
  , finishNdjson
  , feedNdjsonChunkLenient
  , finishNdjsonLenient
  , feedNdjsonChunkPure
  , finishNdjsonPure
  , defaultBatchSize
  , foldNdjsonSource
  , foldNdjsonHandle
  , foldNdjsonFile
    -- * RFC 6901 JSON Pointer navigation
  , JsonPointer(..)
  , PointerSegment(..)
  , parsePointer
  , formatPointer
  , atPointer
  , atPointerText
    -- * Declarative path projections & single-pass ObjectQuery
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
  , withMaxDepthT
  , decodeNullableT
  , runDecoderT
  , runDecoderWithMaxDepthT
  , decodeStreamT
  , decodeStreamWithMaxDepthT
  , decodeT
  , decodeWithT
  , withArrayFoldT
  , withObjectT
  , withObjectFieldsT
  , atFieldT
  , atFieldShortT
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
  , foldListM
  , premapFM
  , filterFM
  , mapM_F
  , foldArrayM
  , foldFieldM
    -- * Encoding & pretty-printing
  , Encoding(..)
  , ToJson(..)
  , ToJsonKey(..)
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
  , Fields(..)
  , Elems(..)
  , object
  , array
  , (.=)
  , fieldE
  , omitNothing
  , item
  , itemE
    -- * Low-level On-Demand streaming combinators
  , Decoder
  , defaultMaxDepth
  , withMaxDepth
  , runDecoder
  , runDecoderWithMaxDepth
  , runDecoderAt
  , JsonType(..)
  , RawKey
  , rawKeyLength
  , rawKeyOffset
  , eqKey
  , rawKeyToText
  , peekType
  , skipValue
  , decodeRawJson
  , failDecoder
  , tryOrElse
  , lookAhead
  , decodeInt64
  , decodeInt
  , decodeWord64
  , decodeInteger
  , decodeDouble
  , decodeScientific
  , decodeBool
  , decodeNull
  , decodeText
  , decodeNullable
  , withArrayFold
  , atIndex
  , ArraySeq
  , arrayElem
  , runArraySeq
  , withObject
  , withObjectFields
  , withObjectUnique
  , withObjectSingle
  , atField
    -- * Optional dynamic AST
  , JsonValue(..)
  , decodeValue
  , decodeValueWithMaxDepth
  , encodeValue
    -- * Deriving (GHC.Generics & Template Haskell)
  , genericDecodeJson
  , genericDecodeJsonWith
  , genericToEncoding
  , genericToEncodingWith
  , deriveFromJson
  , deriveToJson
  , deriveJson
  ) where

import Data.Talos.Decode
import Data.Talos.Derive
import Data.Talos.Diagnostic
import Data.Talos.Encode
import Data.Talos.Error
import Data.Talos.Fold
import Data.Talos.Internal.Buffer
import Data.Talos.Internal.Scan (ScanBackend(..), defaultBackend, simdAvailable)
import Data.Talos.OnDemand
import Data.Talos.Options
import Data.Talos.Pointer
import Data.Talos.Query
import Data.Talos.Stream
import Data.Talos.Trans
import Data.Talos.Value