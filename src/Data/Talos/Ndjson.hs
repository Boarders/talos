{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Opt-in high-throughput NDJSON (JSON Lines) indexing, early-exit projection,
-- and predicate-short-circuiting folds.
--
-- Unlike "Data.Talos.Stream" (which accepts arbitrary whitespace-separated or
-- multi-line concatenated JSON and validates every trailing field on every
-- document), this module opts into NDJSON-specific contracts for
-- maximum throughput:
--
-- 1. **Line-delimited documents**: each non-empty @\\n@-delimited line holds
--    one JSON document. Stage 1 ('indexNdjson', 'indexNdjsonWith') records per-line
--    document start token indices directly inside the SIMD\/SWAR\/C-SIMD pass,
--    eliminating a second scan over the structural index.
-- 2. **Early-exit \/ first-match-wins queries** ('NdjsonQuery'): as soon as all
--    requested fields and filter predicates are satisfied (or any filter
--    predicate fails with 'FilteredOut'), decoding stops immediately and the
--    outer NDJSON loop jumps to the next document in **O(1)** via
--    'niDocStarts' without scanning unvisited trailing fields on that line.
--
-- === Sample NDJSON used in examples below
--
-- >>> let logLines = "{\"kind\":\"commit\",\"commit\":{\"operation\":\"create\",\"collection\":\"post\",\"record\":{\"reply\":\"r1\",\"text\":\"hello\"}}}\n{\"kind\":\"identity\",\"handle\":\"coop.bsky\"}\n{\"kind\":\"commit\",\"commit\":{\"operation\":\"create\",\"collection\":\"like\"}}\n" :: BS.ByteString
module Data.Talos.Ndjson
  ( -- * Stage-1 NDJSON index & reusable workspace
    NdjsonIndex(..)
  , NdjsonWorkspace
  , newNdjsonWorkspace
  , indexNdjson
  , indexNdjsonWith
  , indexNdjsonBuffer
  , indexNdjsonBufferWith
  , readDocStart
  , docTokenRange
  , splitNdjsonChunks
    -- * Per-document Decoder execution on NdjsonIndex
  , runDocDecoder
  , runDocDecoderWithMaxDepth
  , runDocDecoderEarly
  , runDocDecoderEarlyWithMaxDepth
  , foldNdjsonIndex
  , foldNdjsonIndexEarly
    -- * Early-exit filtering & projection DSL (NdjsonQuery)
  , NdjsonQuery
  , CompiledNdjsonQuery
  , MatchResult(..)
  , fromObjectQuery
  , compileNdjsonQuery
  , runCompiledNdjsonDoc
  , runCompiledNdjsonDocWithMaxDepth
    -- ** Filter predicates (short-circuit to FilteredOut)
  , whenFieldEq
  , whenFieldEqShort
  , whenPathEq
  , whenFieldWith
  , whenPathWith
  , whenFieldPresent
  , whenPathPresent
    -- ** Filter-extractors (FilteredOut if absent or null)
  , matchField
  , matchFieldWith
  , matchPath
  , matchPathWith
    -- ** Standard extractors (mirroring Data.Talos.Query)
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
    -- * High-level NDJSON query folds
  , foldNdjsonQuery
  , foldNdjsonQueryPadded
  , foldNdjsonQueryIndex
  , foldNdjsonQueryWith
  , foldNdjsonQuerySource
  , foldNdjsonQueryHandle
  , foldNdjsonQueryFile
  ) where

import Control.DeepSeq (NFData(..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Short as SBS
import qualified Data.ByteString.Short.Internal as SBSI
import Data.List (foldl')
import Data.Talos.Decode (FromJson(..))
import Data.Talos.Error (JsonError(..), ScanError(..))
import Data.Talos.Internal.Buffer (PaddedBuffer(..), fromByteString)
import Data.Talos.Internal.Query
  ( ObjectQuery(..), SlotSpec(..), bit64#, fullMask64#, isMissingSlot
  , missingSentinel, qPrependKey, qTokByte#, qTokOff#, skipObjectRest#
  )
import Data.Talos.Internal.Scan
  ( NdjsonIndex(..), NdjsonWorkspace, ScanBackend(..), StructuralIndex(..)
  , defaultBackend, docTokenRange, indexNdjsonBuffer, indexNdjsonBufferWith
  , newNdjsonWorkspace, readDocStart
  )
import Data.Talos.Internal.String (decodeStringAt#, decodeStringEq#, scanStringEnd#)
import Data.Talos.OnDemand
  ( Decoder(..), RawKey(..), decodeNull, decodeNullable, defaultMaxDepth
  , eqKeyShort, skipValue
  )
import Data.Talos.Stream (defaultBatchSize)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Exts
  ( Any, ByteArray#, Int(..), Int#, RealWorld, SmallArray#, SmallMutableArray#
  , State#, Word64#, and64#, ctz64#, eqWord64#, freezeSmallArray#
  , indexSmallArray#, indexWord32Array#, indexWord8Array#, isTrue#, neWord64#
  , newSmallArray#, not64#, or64#, readSmallArray#, runRW#, sizeofByteArray#
  , subWord64#, unsafeFreezeSmallArray#, word2Int#, word32ToWord#, word8ToWord#
  , word64ToWord#, wordToWord64#, writeSmallArray#, xor64#, (+#), (-#), (<=#)
  , (==#), (/=#), (>=#), (<#)
  )
import GHC.Generics (Generic)
import GHC.IO (IO(..))
import System.IO (Handle, IOMode(..), withBinaryFile)
import Unsafe.Coerce (unsafeCoerce)

-- $setup
-- >>> :set -XOverloadedStrings -XTypeApplications
-- >>> import qualified Data.ByteString as BS
-- >>> import Data.Talos.Ndjson
-- >>> import Data.Text (Text)

--------------------------------------------------------------------------------
-- Stage-1 NDJSON convenience wrappers & chunk splitting
--------------------------------------------------------------------------------

-- | Pure one-shot Stage-1 NDJSON indexing using 'defaultBackend'.
-- Records both structural byte offsets and per-line document start token
-- indices in a single pass.
indexNdjson :: PaddedBuffer -> Either ScanError NdjsonIndex
indexNdjson = indexNdjsonBuffer defaultBackend

-- | Reusable-workspace Stage-1 NDJSON indexing using 'defaultBackend'.
indexNdjsonWith :: NdjsonWorkspace -> PaddedBuffer -> IO (Either ScanError NdjsonIndex)
indexNdjsonWith = indexNdjsonBufferWith defaultBackend

-- | Split an NDJSON 'BS.ByteString' into zero-copy slices of at least
-- @targetChunkBytes@ bytes, always breaking on a @0x0A@ newline boundary so no
-- document or UTF-8 sequence is ever split mid-line.
--
-- Useful for feeding L2-resident (~1 MiB) chunks to parallel workers without
-- coupling @talos@ to a specific concurrency library.
--
-- >>> length (splitNdjsonChunks 20 "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\nl\n")
-- 2
splitNdjsonChunks :: Int -> BS.ByteString -> [BS.ByteString]
splitNdjsonChunks targetSize = go
  where
    !step = max 1 targetSize
    go !bs
      | BS.null bs         = []
      | BS.length bs <= step = [bs]
      | otherwise =
          case BS.elemIndex 0x0A (BS.drop step bs) of
            Nothing -> [bs]
            Just d  ->
              let !cut = step + d + 1
                  !chunk = BS.take cut bs
                  !rest  = BS.drop cut bs
              in chunk : go rest

--------------------------------------------------------------------------------
-- Per-document Decoder execution over NdjsonIndex
--------------------------------------------------------------------------------

-- | Run a strict 'Decoder' on document @docIdx@ of an 'NdjsonIndex' with
-- 'defaultMaxDepth', verifying that the decoder consumed the entire line
-- (rejecting trailing tokens on the same line with 'TrailingTokens').
{-# INLINE runDocDecoder #-}
runDocDecoder :: PaddedBuffer -> NdjsonIndex -> Int -> Decoder a -> Either JsonError a
runDocDecoder = runDocDecoderWithMaxDepth defaultMaxDepth

-- | Strict per-document decoder runner with an explicit maximum nesting depth.
{-# INLINE runDocDecoderWithMaxDepth #-}
runDocDecoderWithMaxDepth
  :: Int -> PaddedBuffer -> NdjsonIndex -> Int -> Decoder a -> Either JsonError a
runDocDecoderWithMaxDepth
  (I# maxD#)
  (PaddedBuffer ba _ _)
  (NdjsonIndex (StructuralIndex idxs _) docStarts (I# docCnt#))
  (I# docIdx#)
  (Decoder d)
  | isTrue# (docIdx# <# 0#) || isTrue# (docIdx# >=# docCnt#) = Left UnexpectedEOF
  | otherwise =
      let !start# = word2Int# (word32ToWord# (indexWord32Array# docStarts docIdx#))
          !end#   = word2Int# (word32ToWord# (indexWord32Array# docStarts (docIdx# +# 1#)))
      in case d ba idxs end# maxD# maxD# start# of
           (# e | #) -> Left e
           (# | (# iEnd, a #) #)
             | isTrue# (iEnd ==# end#) -> Right a
             | otherwise               -> Left (TrailingTokens (I# (qTokOff# idxs iEnd)))

-- | Run a 'Decoder' on document @docIdx@ of an 'NdjsonIndex' without checking
-- for trailing unvisited tokens on the line. Ideal when the decoder exits early
-- or extracts only a prefix of each line.
{-# INLINE runDocDecoderEarly #-}
runDocDecoderEarly :: PaddedBuffer -> NdjsonIndex -> Int -> Decoder a -> Either JsonError a
runDocDecoderEarly = runDocDecoderEarlyWithMaxDepth defaultMaxDepth

-- | Early-exit per-document decoder runner with an explicit maximum nesting depth.
{-# INLINE runDocDecoderEarlyWithMaxDepth #-}
runDocDecoderEarlyWithMaxDepth
  :: Int -> PaddedBuffer -> NdjsonIndex -> Int -> Decoder a -> Either JsonError a
runDocDecoderEarlyWithMaxDepth
  (I# maxD#)
  (PaddedBuffer ba _ _)
  (NdjsonIndex (StructuralIndex idxs _) docStarts (I# docCnt#))
  (I# docIdx#)
  (Decoder d)
  | isTrue# (docIdx# <# 0#) || isTrue# (docIdx# >=# docCnt#) = Left UnexpectedEOF
  | otherwise =
      let !start# = word2Int# (word32ToWord# (indexWord32Array# docStarts docIdx#))
          !end#   = word2Int# (word32ToWord# (indexWord32Array# docStarts (docIdx# +# 1#)))
      in case d ba idxs end# maxD# maxD# start# of
           (# e | #)        -> Left e
           (# | (# _, a #) #) -> Right a

-- | Strict pure left fold over every document in an 'NdjsonIndex', verifying
-- that each line is completely consumed.
foldNdjsonIndex
  :: PaddedBuffer -> NdjsonIndex -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
foldNdjsonIndex pb ni@(NdjsonIndex _ _ docCnt) dec step = go 0
  where
    go !k !acc
      | k >= docCnt = Right acc
      | otherwise =
          case runDocDecoder pb ni k dec of
            Left err -> Left err
            Right a  -> go (k + 1) (step acc a)

-- | Early-exit pure left fold over every document in an 'NdjsonIndex',
-- advancing between lines in O(1) via 'niDocStarts'.
foldNdjsonIndexEarly
  :: PaddedBuffer -> NdjsonIndex -> Decoder a -> (b -> a -> b) -> b -> Either JsonError b
foldNdjsonIndexEarly pb ni@(NdjsonIndex _ _ docCnt) dec step = go 0
  where
    go !k !acc
      | k >= docCnt = Right acc
      | otherwise =
          case runDocDecoderEarly pb ni k dec of
            Left err -> Left err
            Right a  -> go (k + 1) (step acc a)

--------------------------------------------------------------------------------
-- Early-exit filtering + projection DSL (NdjsonQuery)
--------------------------------------------------------------------------------

-- | Outcome of running a 'CompiledNdjsonQuery' against a single NDJSON object.
data MatchResult a
  = Matched !a
  | FilteredOut
  deriving stock (Show, Eq, Ord, Functor, Generic)

instance NFData a => NFData (MatchResult a) where
  rnf FilteredOut = ()
  rnf (Matched a) = rnf a

data PassedSentinel = PassedSentinel

{-# NOINLINE passedSentinel #-}
passedSentinel :: Any
passedSentinel = unsafeCoerce PassedSentinel

data NSlotKind
  = NReq          !(Decoder Any)
  | NOpt          !(Decoder Any)
  | NMatch        !(Decoder Any)
  | NGuardEq      {-# UNPACK #-} !SBS.ShortByteString
  | NGuardPred    !(Decoder Bool)
  | NGuardPresent

data NSlotSpec = NSlotSpec
  { nsPath :: ![T.Text]
  , nsKind :: !NSlotKind
  }

-- | An Applicative early-exit query for NDJSON objects combining zero-alloc
-- filter predicates ('whenFieldEq', 'whenPathEq', 'whenFieldWith',
-- 'whenFieldPresent'), filter-extractors ('matchField', 'matchPath'), and
-- standard field projections ('field', 'fieldOpt', 'nested', 'fromObjectQuery').
--
-- Compiled once into a single-pass prefix trie ('compileNdjsonQuery'):
--
-- * Any failing filter predicate immediately returns 'FilteredOut' without
--   visiting remaining fields on the line.
-- * As soon as all slots and predicates are satisfied (for queries with up to
--   64 slots), decoding exits immediately and skips the rest of the line in O(1).
-- * Remains 100% key-order independent (fields may appear in any order).
data NdjsonQuery a = NdjsonQuery
  { nqSlotCount :: !Int
  , nqSlotSpecs :: !([NSlotSpec] -> [NSlotSpec])
  , nqReadSlots :: !(Int# -> SmallArray# Any -> (# JsonError | a #))
  }

instance Functor NdjsonQuery where
  {-# INLINE fmap #-}
  fmap f NdjsonQuery{ nqSlotCount, nqSlotSpecs, nqReadSlots } =
    NdjsonQuery
      { nqSlotCount
      , nqSlotSpecs
      , nqReadSlots = \off# arr# ->
          case nqReadSlots off# arr# of
            (# e | #) -> (# e | #)
            (# | a #) -> (# | f a #)
      }

instance Applicative NdjsonQuery where
  {-# INLINE pure #-}
  pure a = NdjsonQuery 0 id (\_ _ -> (# | a #))
  {-# INLINE (<*>) #-}
  NdjsonQuery n1@(I# n1#) s1 r1 <*> NdjsonQuery n2 s2 r2 =
    NdjsonQuery (n1 + n2) (s1 . s2) $ \off# arr# ->
      case r1 off# arr# of
        (# e | #) -> (# e | #)
        (# | f #) -> case r2 (off# +# n1#) arr# of
          (# e | #) -> (# e | #)
          (# | a #) -> (# | f a #)

-- | Lift an existing 'ObjectQuery' into an 'NdjsonQuery' so its paths merge
-- directly into the same single-pass compiled prefix trie.
{-# INLINE fromObjectQuery #-}
fromObjectQuery :: ObjectQuery a -> NdjsonQuery a
fromObjectQuery (ObjectQuery n specsD readFn) =
  NdjsonQuery n (map convert (specsD []) ++) readFn
  where
    convert (SlotSpec ps True  dec) = NSlotSpec ps (NOpt dec)
    convert (SlotSpec ps False dec) = NSlotSpec ps (NReq dec)

--------------------------------------------------------------------------------
-- Filter predicates
--------------------------------------------------------------------------------

-- | Filter predicate requiring a JSON string field to equal the given 'T.Text'
-- value. Uses zero-allocation raw-byte comparison on unescaped strings and
-- short-circuits to 'FilteredOut' immediately on mismatch, non-string, or
-- absence.
{-# INLINE whenFieldEq #-}
whenFieldEq :: T.Text -> T.Text -> NdjsonQuery ()
whenFieldEq k val = whenPathEq [k] val

-- | Pre-encoded UTF-8 'SBS.ShortByteString' variant of 'whenFieldEq'.
{-# INLINE whenFieldEqShort #-}
whenFieldEqShort :: SBS.ShortByteString -> SBS.ShortByteString -> NdjsonQuery ()
whenFieldEqShort kSbs !valSbs =
  let !kTxt = TE.decodeUtf8With (\_ _ -> Just '\xFFFD') (SBS.fromShort kSbs)
      !spec = NSlotSpec [kTxt] (NGuardEq valSbs)
  in NdjsonQuery 1 (spec :) (\_ _ -> (# | () #))

-- | Nested path variant of 'whenFieldEq' (e.g.
-- @whenPathEq ["commit", "collection"] "app.bsky.feed.post"@).
{-# INLINE whenPathEq #-}
whenPathEq :: [T.Text] -> T.Text -> NdjsonQuery ()
whenPathEq ks val =
  let !valSbs = SBS.toShort (TE.encodeUtf8 val)
      !spec   = NSlotSpec ks (NGuardEq valSbs)
  in NdjsonQuery 1 (spec :) (\_ _ -> (# | () #))

-- | Filter predicate running a custom @Decoder Bool@ on a field; returns
-- 'FilteredOut' immediately if the predicate returns 'False' or the field is
-- absent.
{-# INLINE whenFieldWith #-}
whenFieldWith :: T.Text -> Decoder Bool -> NdjsonQuery ()
whenFieldWith k = whenPathWith [k]

-- | Nested path variant of 'whenFieldWith'.
{-# INLINE whenPathWith #-}
whenPathWith :: [T.Text] -> Decoder Bool -> NdjsonQuery ()
whenPathWith ks predDec =
  let !spec = NSlotSpec ks (NGuardPred predDec)
  in NdjsonQuery 1 (spec :) (\_ _ -> (# | () #))

-- | Filter predicate requiring a field to be present and non-@null@. When this
-- is the final unsatisfied slot, exits immediately without even skipping the
-- field's value.
{-# INLINE whenFieldPresent #-}
whenFieldPresent :: T.Text -> NdjsonQuery ()
whenFieldPresent k = whenPathPresent [k]

-- | Nested path variant of 'whenFieldPresent'.
{-# INLINE whenPathPresent #-}
whenPathPresent :: [T.Text] -> NdjsonQuery ()
whenPathPresent ks =
  let !spec = NSlotSpec ks NGuardPresent
  in NdjsonQuery 1 (spec :) (\_ _ -> (# | () #))

--------------------------------------------------------------------------------
-- Filter-extractors (absent or null -> FilteredOut)
--------------------------------------------------------------------------------

-- | Extract a field if present and non-@null@; otherwise filter the document
-- out ('FilteredOut') instead of failing with 'MissingField'.
{-# INLINE matchField #-}
matchField :: FromJson a => T.Text -> NdjsonQuery a
matchField k = matchFieldWith k decodeJson

-- | Custom-'Decoder' variant of 'matchField'.
{-# INLINE matchFieldWith #-}
matchFieldWith :: T.Text -> Decoder a -> NdjsonQuery a
matchFieldWith k = matchPathWith [k]

-- | Nested path variant of 'matchField'.
{-# INLINE matchPath #-}
matchPath :: FromJson a => [T.Text] -> NdjsonQuery a
matchPath ks = matchPathWith ks decodeJson

-- | Custom-'Decoder' nested path variant of 'matchField'.
{-# INLINE matchPathWith #-}
matchPathWith :: [T.Text] -> Decoder a -> NdjsonQuery a
matchPathWith ks dec =
  let !spec = NSlotSpec ks (NMatch (unsafeCoerce <$> dec))
  in NdjsonQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) -> (# | unsafeCoerce v #)

--------------------------------------------------------------------------------
-- Standard field extractors (mirroring Data.Talos.Query)
--------------------------------------------------------------------------------

-- | Extract a required field using 'FromJson' (missing -> 'MissingField').
{-# INLINE field #-}
field :: FromJson a => T.Text -> NdjsonQuery a
field k = fieldWith k decodeJson

-- | Extract an optional field (absent or @null@ -> 'Nothing').
{-# INLINE fieldOpt #-}
fieldOpt :: FromJson a => T.Text -> NdjsonQuery (Maybe a)
fieldOpt k = fieldOptWith k decodeJson

-- | Extract an optional field with a default value when absent or @null@.
{-# INLINE fieldDefault #-}
fieldDefault :: FromJson a => T.Text -> a -> NdjsonQuery a
fieldDefault k def = fieldDefaultWith k def decodeJson

-- | Extract a required field at a nested key path.
{-# INLINE fieldPath #-}
fieldPath :: FromJson a => [T.Text] -> NdjsonQuery a
fieldPath ks = fieldPathWith ks decodeJson

-- | Extract an optional field at a nested key path.
{-# INLINE fieldOptPath #-}
fieldOptPath :: FromJson a => [T.Text] -> NdjsonQuery (Maybe a)
fieldOptPath ks = fieldOptPathWith ks decodeJson

-- | Extract an optional nested field with a fallback default.
{-# INLINE fieldDefaultPath #-}
fieldDefaultPath :: FromJson a => [T.Text] -> a -> NdjsonQuery a
fieldDefaultPath ks def = fieldDefaultPathWith ks def decodeJson

-- | Extract a required field with a custom 'Decoder'.
{-# INLINE fieldWith #-}
fieldWith :: T.Text -> Decoder a -> NdjsonQuery a
fieldWith k = fieldPathWith [k]

-- | Extract an optional field with a custom 'Decoder'.
{-# INLINE fieldOptWith #-}
fieldOptWith :: T.Text -> Decoder a -> NdjsonQuery (Maybe a)
fieldOptWith k = fieldOptPathWith [k]

-- | Extract an optional field with a default and custom 'Decoder'.
{-# INLINE fieldDefaultWith #-}
fieldDefaultWith :: T.Text -> a -> Decoder a -> NdjsonQuery a
fieldDefaultWith k def = fieldDefaultPathWith [k] def

-- | Extract a required field at a nested key path with a custom 'Decoder'.
{-# INLINE fieldPathWith #-}
fieldPathWith :: [T.Text] -> Decoder a -> NdjsonQuery a
fieldPathWith ks dec =
  let !label = T.intercalate "." ks
      !spec  = NSlotSpec ks (NReq (unsafeCoerce <$> dec))
  in NdjsonQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) ->
           if isMissingSlot v
             then (# MissingField label | #)
             else (# | unsafeCoerce v #)

-- | Extract an optional field at a nested key path with a custom 'Decoder'.
{-# INLINE fieldOptPathWith #-}
fieldOptPathWith :: [T.Text] -> Decoder a -> NdjsonQuery (Maybe a)
fieldOptPathWith ks dec =
  let !spec = NSlotSpec ks (NOpt (unsafeCoerce <$> decodeNullable dec))
  in NdjsonQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) ->
           if isMissingSlot v
             then (# | Nothing #)
             else (# | unsafeCoerce v #)

-- | Extract an optional nested field with a fallback default and custom 'Decoder'.
{-# INLINE fieldDefaultPathWith #-}
fieldDefaultPathWith :: [T.Text] -> a -> Decoder a -> NdjsonQuery a
fieldDefaultPathWith ks def dec =
  let !spec = NSlotSpec ks (NOpt (unsafeCoerce <$> decodeNullable dec))
  in NdjsonQuery 1 (spec :) $ \off# arr# ->
       case indexSmallArray# arr# off# of
         (# v #) ->
           if isMissingSlot v
             then (# | def #)
             else case unsafeCoerce v of
               Nothing -> (# | def #)
               Just a  -> (# | a #)

-- | Scope an entire sub-'NdjsonQuery' inside a nested JSON object field.
-- Multiple 'nested' calls targeting the same key merge into a single pass.
{-# INLINE nested #-}
nested :: T.Text -> NdjsonQuery a -> NdjsonQuery a
nested k (NdjsonQuery n specsD readFn) =
  NdjsonQuery n (map prependKey (specsD []) ++) readFn
  where
    prependKey (NSlotSpec ps kind) = NSlotSpec (k : ps) kind

--------------------------------------------------------------------------------
-- Compiled NdjsonQuery prefix trie & zero-alloc execution engine
--------------------------------------------------------------------------------

data NAction
  = NActLeaf     Int# !(Decoder Any)
  | NActMatch    Int# !(Decoder Any)
  | NActGuardEq  Int# {-# UNPACK #-} !SBS.ShortByteString
  | NActGuardPr  Int# !(Decoder Bool)
  | NActGuardPre Int#
  | NActSub      !NSubObject
  | NActMulti    ![NAction]

data NSubObject = NSubObject
  { nsoAllOpt         :: !Bool
  , nsoHasFilterReq   :: !Bool
  , nsoChildSlots     :: ![Int]
  , nsoFilterReqSlots :: ![Int]
  , nsoMask           :: !Word64#
  , nsoTrie           :: !NTrie
  }

data NTrie
  = NTrieNil
  | NTrieCons {-# UNPACK #-} !SBS.ShortByteString !NAction !NTrie

-- | Pre-compiled 'NdjsonQuery' prefix trie. Compile once outside hot loops
-- with 'compileNdjsonQuery' and reuse across every document and chunk.
data CompiledNdjsonQuery a = CompiledNdjsonQuery
  { cnqSlotCount     :: !Int
  , cnqHasEmptyPath  :: !Bool
  , cnqEarlyEnabled  :: !Bool
  , cnqInitMask      :: !Word64#
  , cnqRootFilterReq :: ![Int]
  , cnqTrie          :: !NTrie
  , cnqReadSlots     :: !(Int# -> SmallArray# Any -> (# JsonError | a #))
  }

isFilterReqKind :: NSlotKind -> Bool
isFilterReqKind (NReq _)      = False
isFilterReqKind (NOpt _)      = False
isFilterReqKind (NMatch _)    = True
isFilterReqKind (NGuardEq _)  = True
isFilterReqKind (NGuardPred _) = True
isFilterReqKind NGuardPresent = True

isOptKind :: NSlotKind -> Bool
isOptKind (NOpt _) = True
isOptKind _        = False

-- | Compile an 'NdjsonQuery' once into a reusable 'CompiledNdjsonQuery'.
{-# NOINLINE compileNdjsonQuery #-}
compileNdjsonQuery :: NdjsonQuery a -> CompiledNdjsonQuery a
compileNdjsonQuery (NdjsonQuery nSlots@(I# nSlots#) specsD readFn) =
  let !specs = specsD []
      !hasEmpty = any (\(NSlotSpec ps _) -> null ps) specs
      !rawTrie = foldl' insertSlot NTrieNil (zip [0..] specs)
      !trie = annotateTrie rawTrie
      !rootFilterReq = [idx | (idx, NSlotSpec _ k) <- zip [0..] specs, isFilterReqKind k]
      !earlyOk = nSlots >= 1 && nSlots <= 64
      !initMask = if earlyOk then fullMask64# nSlots# else wordToWord64# 0##
  in CompiledNdjsonQuery
       { cnqSlotCount     = nSlots
       , cnqHasEmptyPath  = hasEmpty
       , cnqEarlyEnabled  = earlyOk
       , cnqInitMask      = initMask
       , cnqRootFilterReq = rootFilterReq
       , cnqTrie          = trie
       , cnqReadSlots     = readFn
       }
  where
    annotateTrie :: NTrie -> NTrie
    annotateTrie NTrieNil = NTrieNil
    annotateTrie (NTrieCons k act rest) =
      NTrieCons k (annotateAct act) (annotateTrie rest)

    annotateAct :: NAction -> NAction
    annotateAct (NActSub NSubObject{ nsoAllOpt, nsoHasFilterReq, nsoTrie }) =
      let !sub'     = annotateTrie nsoTrie
          !allSlots = collectAll sub'
          !fSlots   = collectFilterReq sub'
          !mask     = slotsMask# allSlots
      in NActSub NSubObject
           { nsoAllOpt         = nsoAllOpt
           , nsoHasFilterReq   = nsoHasFilterReq || not (null fSlots)
           , nsoChildSlots     = allSlots
           , nsoFilterReqSlots = fSlots
           , nsoMask           = mask
           , nsoTrie           = sub'
           }
    annotateAct (NActMulti acts) = NActMulti (map annotateAct acts)
    annotateAct other = other

    slotsMask# :: [Int] -> Word64#
    slotsMask# [] = wordToWord64# 0##
    slotsMask# (I# i# : rs) =
      if isTrue# (i# >=# 0#) && isTrue# (i# <=# 63#)
        then or64# (bit64# i#) (slotsMask# rs)
        else slotsMask# rs

    collectAll :: NTrie -> [Int]
    collectAll NTrieNil = []
    collectAll (NTrieCons _ act rest) = actAll act ++ collectAll rest

    actAll :: NAction -> [Int]
    actAll (NActLeaf i# _)          = [I# i#]
    actAll (NActMatch i# _)         = [I# i#]
    actAll (NActGuardEq i# _)       = [I# i#]
    actAll (NActGuardPr i# _)       = [I# i#]
    actAll (NActGuardPre i#)        = [I# i#]
    actAll (NActSub NSubObject{ nsoChildSlots }) = nsoChildSlots
    actAll (NActMulti acts)         = concatMap actAll acts

    collectFilterReq :: NTrie -> [Int]
    collectFilterReq NTrieNil = []
    collectFilterReq (NTrieCons _ act rest) = actFilterReq act ++ collectFilterReq rest

    actFilterReq :: NAction -> [Int]
    actFilterReq (NActLeaf _ _)            = []
    actFilterReq (NActMatch i# _)          = [I# i#]
    actFilterReq (NActGuardEq i# _)        = [I# i#]
    actFilterReq (NActGuardPr i# _)        = [I# i#]
    actFilterReq (NActGuardPre i#)         = [I# i#]
    actFilterReq (NActSub NSubObject{ nsoFilterReqSlots }) = nsoFilterReqSlots
    actFilterReq (NActMulti acts)          = concatMap actFilterReq acts

    insertSlot :: NTrie -> (Int, NSlotSpec) -> NTrie
    insertSlot trie (I# slotIdx#, NSlotSpec{ nsPath, nsKind }) =
      insertPath nsPath slotIdx# nsKind trie

    leafAction :: Int# -> NSlotKind -> NAction
    leafAction slotIdx# (NReq dec)      = NActLeaf slotIdx# dec
    leafAction slotIdx# (NOpt dec)      = NActLeaf slotIdx# dec
    leafAction slotIdx# (NMatch dec)    = NActMatch slotIdx# dec
    leafAction slotIdx# (NGuardEq pat)  = NActGuardEq slotIdx# pat
    leafAction slotIdx# (NGuardPred p)  = NActGuardPr slotIdx# p
    leafAction slotIdx# NGuardPresent   = NActGuardPre slotIdx#

    insertPath :: [T.Text] -> Int# -> NSlotKind -> NTrie -> NTrie
    insertPath [] _ _ t = t
    insertPath [k] slotIdx# kind trie =
      let !kSbs = SBS.toShort (TE.encodeUtf8 k)
      in upsertEntry kSbs (leafAction slotIdx# kind) trie
    insertPath (k:ks) slotIdx# kind trie =
      let !kSbs = SBS.toShort (TE.encodeUtf8 k)
      in upsertNested kSbs ks slotIdx# kind trie

    upsertEntry :: SBS.ShortByteString -> NAction -> NTrie -> NTrie
    upsertEntry k act NTrieNil = NTrieCons k act NTrieNil
    upsertEntry k act (NTrieCons k' act' rest)
      | k == k'   = NTrieCons k' (mergeAction act' act) rest
      | otherwise = NTrieCons k' act' (upsertEntry k act rest)

    mkEmptySub :: Bool -> Bool -> NTrie -> NAction
    mkEmptySub allOpt hasF sub =
      NActSub NSubObject
        { nsoAllOpt         = allOpt
        , nsoHasFilterReq   = hasF
        , nsoChildSlots     = []
        , nsoFilterReqSlots = []
        , nsoMask           = wordToWord64# 0##
        , nsoTrie           = sub
        }

    upsertNested :: SBS.ShortByteString -> [T.Text] -> Int# -> NSlotKind -> NTrie -> NTrie
    upsertNested k ks slotIdx# kind NTrieNil =
      NTrieCons k
        (mkEmptySub (isOptKind kind) (isFilterReqKind kind) (insertPath ks slotIdx# kind NTrieNil))
        NTrieNil
    upsertNested k ks slotIdx# kind (NTrieCons k' act' rest)
      | k == k'   = NTrieCons k' (mergeNested act' ks slotIdx# kind) rest
      | otherwise = NTrieCons k' act' (upsertNested k ks slotIdx# kind rest)

    mergeNested :: NAction -> [T.Text] -> Int# -> NSlotKind -> NAction
    mergeNested (NActSub NSubObject{ nsoAllOpt, nsoHasFilterReq, nsoTrie }) ks slotIdx# kind =
      mkEmptySub (nsoAllOpt && isOptKind kind)
                 (nsoHasFilterReq || isFilterReqKind kind)
                 (insertPath ks slotIdx# kind nsoTrie)
    mergeNested (NActMulti acts) ks slotIdx# kind =
      case goActs acts of
        Just acts' -> NActMulti acts'
        Nothing    ->
          NActMulti (acts ++ [mkEmptySub (isOptKind kind) (isFilterReqKind kind)
                                         (insertPath ks slotIdx# kind NTrieNil)])
      where
        goActs [] = Nothing
        goActs (NActSub NSubObject{ nsoAllOpt, nsoHasFilterReq, nsoTrie } : rest) =
          Just (mkEmptySub (nsoAllOpt && isOptKind kind)
                           (nsoHasFilterReq || isFilterReqKind kind)
                           (insertPath ks slotIdx# kind nsoTrie) : rest)
        goActs (a : rest) = (a :) <$> goActs rest
    mergeNested other ks slotIdx# kind =
      mergeAction other
        (mkEmptySub (isOptKind kind) (isFilterReqKind kind) (insertPath ks slotIdx# kind NTrieNil))

    mergeAction :: NAction -> NAction -> NAction
    mergeAction (NActMulti as) (NActMulti bs) = NActMulti (as ++ bs)
    mergeAction (NActMulti as) b              = NActMulti (as ++ [b])
    mergeAction a              (NActMulti bs) = NActMulti (a : bs)
    mergeAction a              b              = NActMulti [a, b]

-- | 4-way unboxed step result inside the single-pass NDJSON trie engine:
--   1. @JsonError@             — hard syntax / decode error
--   2. @(# #)@                 — 'FilteredOut' (abort doc immediately)
--   3. @(# #)@                 — DoneEarly (all slots satisfied, abort doc immediately)
--   4. @(# Int#, Word64# #)@   — Continue at @(nextTokIdx, updatedRemMask)@
type NStep = (# JsonError | (# #) | (# #) | (# Int#, Word64# #) #)

-- | Execute a 'CompiledNdjsonQuery' against document @docIdx@ of an
-- 'NdjsonIndex' with 'defaultMaxDepth'.
{-# INLINE runCompiledNdjsonDoc #-}
runCompiledNdjsonDoc
  :: PaddedBuffer -> NdjsonIndex -> Int -> CompiledNdjsonQuery a -> Either JsonError (MatchResult a)
runCompiledNdjsonDoc = runCompiledNdjsonDocWithMaxDepth defaultMaxDepth

-- | Execute a 'CompiledNdjsonQuery' against document @docIdx@ of an
-- 'NdjsonIndex' with an explicit maximum nesting depth.
runCompiledNdjsonDocWithMaxDepth
  :: Int -> PaddedBuffer -> NdjsonIndex -> Int -> CompiledNdjsonQuery a -> Either JsonError (MatchResult a)
runCompiledNdjsonDocWithMaxDepth
  (I# maxD#)
  (PaddedBuffer ba _ _)
  (NdjsonIndex (StructuralIndex siIdxs _) docStarts (I# docCnt#))
  (I# docIdx#)
  cq@(CompiledNdjsonQuery (I# nSlots#) hasEmpty _ _ _ _ _)
  | hasEmpty = Left (CustomError "Empty key path in NdjsonQuery")
  | isTrue# (docIdx# <# 0#) || isTrue# (docIdx# >=# docCnt#) = Left UnexpectedEOF
  | otherwise =
      runRW# $ \s0 ->
        case newSmallArray# nSlots# missingSentinel s0 of
          (# s1, marr# #) ->
            case evalNdjsonDoc# maxD# ba siIdxs docStarts docIdx# cq marr# s1 of
              (# _, (# e | | #) #)      -> Left e
              (# _, (# | (# #) | #) #)  -> Right FilteredOut
              (# _, (# | | a #) #)      -> Right (Matched a)

-- | Zero-allocation unboxed per-document evaluation reusing a caller-owned
-- 'SmallMutableArray#' across documents. On return, every slot mutated during
-- this document has been reset back to 'missingSentinel' so @marr#@ is clean
-- for the next document without re-allocating.
evalNdjsonDoc#
  :: Int#
  -> ByteArray#
  -> ByteArray#
  -> ByteArray#
  -> Int#
  -> CompiledNdjsonQuery a
  -> SmallMutableArray# RealWorld Any
  -> State# RealWorld
  -> (# State# RealWorld, (# JsonError | (# #) | a #) #)
evalNdjsonDoc#
  maxD# ba siIdxs docStarts docIdx#
  (CompiledNdjsonQuery nSlots@(I# nSlots#) _ earlyOk initMask rootFilterReq trie readFn)
  outerMarr# outerS0 =
  let !start# = word2Int# (word32ToWord# (indexWord32Array# docStarts docIdx#))
      !end#   = word2Int# (word32ToWord# (indexWord32Array# docStarts (docIdx# +# 1#)))
      !early# = if earlyOk then 1# else 0#
  in if nSlots == 0
       then
         if isTrue# (start# >=# end#)
           then (# outerS0, (# UnexpectedEOF | | #) #)
           else if isTrue# (qTokByte# ba siIdxs start# /=# 0x7B#)
             then (# outerS0, (# ExpectedChar '{' (I# (qTokOff# siIdxs start#)) | | #) #)
             else case freezeSmallArray# outerMarr# 0# 0# outerS0 of
                    (# s1, arr# #) ->
                      case readFn 0# arr# of
                        (# e | #) -> (# s1, (# e | | #) #)
                        (# | a #) -> (# s1, (# | | a #) #)
       else
         case walkObj True early# initMask rootFilterReq trie outerMarr# ba siIdxs end# maxD# maxD# start# initMask outerS0 of
           (# s1, (# e | | | #) #) ->
             let !s2 = resetAllSlots# 0# nSlots# outerMarr# s1
             in (# s2, (# e | | #) #)
           (# s1, (# | (# #) | | #) #) ->
             let !s2 = resetAllSlots# 0# nSlots# outerMarr# s1
             in (# s2, (# | (# #) | #) #)
           (# s1, (# | | (# #) | #) #) ->
             case freezeSmallArray# outerMarr# 0# nSlots# s1 of
               (# s2, arr# #) ->
                 let !s3 = resetAllSlots# 0# nSlots# outerMarr# s2
                 in case readFn 0# arr# of
                      (# e | #) -> (# s3, (# e | | #) #)
                      (# | a #) -> (# s3, (# | | a #) #)
           (# s1, (# | | | (# _, remEnd #) #) #) ->
             case anyMissingMut rootFilterReq outerMarr# s1 of
               (# s2, True #) ->
                 let !s3 = if isTrue# (early# /=# 0#)
                             then resetMaskSlots# (xor64# initMask remEnd) outerMarr# s2
                             else resetAllSlots# 0# nSlots# outerMarr# s2
                 in (# s3, (# | (# #) | #) #)
               (# s2, False #) ->
                 case freezeSmallArray# outerMarr# 0# nSlots# s2 of
                   (# s3, arr# #) ->
                     let !s4 = if isTrue# (early# /=# 0#)
                                 then resetMaskSlots# (xor64# initMask remEnd) outerMarr# s3
                                 else resetAllSlots# 0# nSlots# outerMarr# s3
                     in case readFn 0# arr# of
                          (# e | #) -> (# s4, (# e | | #) #)
                          (# | a #) -> (# s4, (# | | a #) #)
  where
    resetAllSlots# :: Int# -> Int# -> SmallMutableArray# RealWorld Any -> State# RealWorld -> State# RealWorld
    resetAllSlots# k# lim# ma s
      | isTrue# (k# >=# lim#) = s
      | otherwise =
          let !s' = writeSmallArray# ma k# missingSentinel s
          in resetAllSlots# (k# +# 1#) lim# ma s'

    resetMaskSlots# :: Word64# -> SmallMutableArray# RealWorld Any -> State# RealWorld -> State# RealWorld
    resetMaskSlots# m ma s =
      case eqWord64# m (wordToWord64# 0##) of
        1# -> s
        _  ->
          let !idx# = word2Int# (ctz64# m)
              !s'   = writeSmallArray# ma idx# missingSentinel s
              !m'   = and64# m (subWord64# m (wordToWord64# 1##))
          in resetMaskSlots# m' ma s'

    anyMissingMut :: [Int] -> SmallMutableArray# RealWorld Any -> State# RealWorld -> (# State# RealWorld, Bool #)
    anyMissingMut [] _ s = (# s, False #)
    anyMissingMut (I# k# : ks) ma st =
      case indexMissingMut# ma k# st of
        (# st', True #)  -> (# st', True #)
        (# st', False #) -> anyMissingMut ks ma st'

    resetSlots :: [Int] -> SmallMutableArray# RealWorld Any -> State# RealWorld -> State# RealWorld
    resetSlots [] _ s = s
    resetSlots (I# i# : rs) ma s =
      let !s' = writeSmallArray# ma i# missingSentinel s
      in resetSlots rs ma s'

    walkObj
      :: Bool -> Int# -> Word64# -> [Int] -> NTrie -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word64#
      -> State# RealWorld
      -> (# State# RealWorld, NStep #)
    walkObj !isRoot !early# !subMask !fReqSlots !subTrie marr# bs idxs n maxD remD i0 remMask0 s0 =
      if isTrue# (i0 >=# n)
        then (# s0, (# UnexpectedEOF | | | #) #)
        else
          let !b0 = qTokByte# bs idxs i0
          in if isTrue# (b0 /=# 0x7B#) -- '{'
               then (# s0, (# ExpectedChar '{' (I# (qTokOff# idxs i0)) | | | #) #)
               else if isTrue# (remD <=# 0#)
                 then (# s0, (# MaxDepthExceeded (I# maxD) | | | #) #)
                 else
                   let !i1    = i0 +# 1#
                       !remD' = remD -# 1#
                   in if isTrue# (i1 >=# n)
                        then (# s0, (# UnexpectedEOF | | | #) #)
                        else if isTrue# (qTokByte# bs idxs i1 ==# 0x7D#) -- '}'
                          then
                            if not (null fReqSlots)
                              then (# s0, (# | (# #) | | #) #)
                              else
                                let !remMask' = and64# remMask0 (not64# subMask)
                                in if isTrue# (early# /=# 0#) && isTrue# (eqWord64# remMask' (wordToWord64# 0##))
                                     then (# s0, (# | | (# #) | #) #)
                                     else (# s0, (# | | | (# i1 +# 1#, remMask' #) #) #)
                          else goObj i1 remD' remMask0 s0
      where
        goObj i remD' remMask s =
          if isTrue# (i +# 1# >=# n)
            then (# s, (# UnexpectedEOF | | | #) #)
            else
              let !kOff = qTokOff# idxs i
                  !kb   = word2Int# (word8ToWord# (indexWord8Array# bs kOff))
              in if isTrue# (kb /=# 0x22#) -- '"'
                   then (# s, (# ExpectedChar '"' (I# kOff) | | | #) #)
                   else
                     let !kStart = kOff +# 1#
                         !(# kEnd, kHasEsc #) = scanStringEnd# bs kStart
                         !kLen = kEnd -# kStart
                         !colonIdx = i +# 1#
                     in if isTrue# (kHasEsc /=# 0#)
                          then case decodeStringAt# bs kOff of
                                 (# e | #) -> (# s, (# e | | | #) #)
                                 (# | _ #) -> contObj kOff kStart kLen kHasEsc colonIdx remD' remMask s
                          else contObj kOff kStart kLen kHasEsc colonIdx remD' remMask s

        {-# INLINE contObj #-}
        contObj kOff kStart kLen kHasEsc colonIdx remD' remMask s =
          if isTrue# (qTokByte# bs idxs colonIdx /=# 0x3A#) -- ':'
            then (# s, (# ExpectedChar ':' (I# (qTokOff# idxs colonIdx)) | | | #) #)
            else
              let !rawKey = RawKey bs kOff kStart kLen kHasEsc
              in case matchNTrie early# rawKey subTrie marr# bs idxs n maxD remD' (colonIdx +# 1#) remMask s of
                   (# s', (# e | | | #) #)      -> (# s', (# qPrependKey rawKey e | | | #) #)
                   (# s', (# | (# #) | | #) #)  -> (# s', (# | (# #) | | #) #)
                   (# s', (# | | (# #) | #) #)  -> (# s', (# | | (# #) | #) #)
                   (# s', (# | | | (# iNext, remMask' #) #) #) ->
                     if isTrue# (early# /=# 0#)
                        && isTrue# (eqWord64# (and64# remMask' subMask) (wordToWord64# 0##))
                       then
                         if isRoot
                           then (# s', (# | | (# #) | #) #)
                           else case skipObjectRest# bs idxs n iNext of
                                  (# e | #)  -> (# s', (# e | | | #) #)
                                  (# | iE #) -> (# s', (# | | | (# iE, remMask' #) #) #)
                       else
                         if isTrue# (iNext >=# n)
                           then (# s', (# UnexpectedEOF | | | #) #)
                           else case qTokByte# bs idxs iNext of
                             0x2C# -> goObj (iNext +# 1#) remD' remMask' s' -- ','
                             0x7D# ->                                       -- '}'
                               case anyMissingMut fReqSlots marr# s' of
                                 (# s'', True #) -> (# s'', (# | (# #) | | #) #)
                                 (# s'', False #) ->
                                   let !remMask'' = and64# remMask' (not64# subMask)
                                   in if isTrue# (early# /=# 0#) && isTrue# (eqWord64# remMask'' (wordToWord64# 0##))
                                        then (# s'', (# | | (# #) | #) #)
                                        else (# s'', (# | | | (# iNext +# 1#, remMask'' #) #) #)
                             _ -> (# s', (# ExpectedChar '}' (I# (qTokOff# idxs iNext)) | | | #) #)

    matchNTrie
      :: Int# -> RawKey -> NTrie -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word64#
      -> State# RealWorld
      -> (# State# RealWorld, NStep #)
    matchNTrie !_ !_ NTrieNil _ bs idxs n maxD remD i remMask s =
      if isTrue# (i >=# n)
        then (# s, (# UnexpectedEOF | | | #) #)
        else
          let !vb = qTokByte# bs idxs i
          in if isTrue# (vb /=# 0x7B#) && isTrue# (vb /=# 0x5B#)
                && isTrue# (vb /=# 0x2C#) && isTrue# (vb /=# 0x3A#)
                && isTrue# (vb /=# 0x5D#) && isTrue# (vb /=# 0x7D#)
               then (# s, (# | | | (# i +# 1#, remMask #) #) #)
               else case runDecoder# skipValue bs idxs n maxD remD i of
                      (# e | #)            -> (# s, (# e | | | #) #)
                      (# | (# i', () #) #) -> (# s, (# | | | (# i', remMask #) #) #)
    matchNTrie !early# !rk (NTrieCons k act rest) marr# bs idxs n maxD remD i remMask s
      | eqKeyShort k rk = runNAction early# act marr# bs idxs n maxD remD i remMask s
      | otherwise       = matchNTrie early# rk rest marr# bs idxs n maxD remD i remMask s

    {-# INLINE finishSlot #-}
    finishSlot :: Int# -> Int# -> Int# -> Word64# -> State# RealWorld -> (# State# RealWorld, NStep #)
    finishSlot early# slotIdx# iNext remMask s =
      if isTrue# (early# /=# 0#)
        then
          let !remMask' = and64# remMask (not64# (bit64# slotIdx#))
          in case eqWord64# remMask' (wordToWord64# 0##) of
               1# -> (# s, (# | | (# #) | #) #)
               _  -> (# s, (# | | | (# iNext, remMask' #) #) #)
        else (# s, (# | | | (# iNext, remMask #) #) #)

    runNAction
      :: Int# -> NAction -> SmallMutableArray# RealWorld Any
      -> ByteArray# -> ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word64#
      -> State# RealWorld
      -> (# State# RealWorld, NStep #)
    runNAction !early# (NActLeaf slotIdx# dec) marr# bs idxs n maxD remD i remMask s =
      case runDecoder# dec bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | | | #) #)
        (# | (# i', !v #) #) ->
          let !s' = writeSmallArray# marr# slotIdx# v s
          in finishSlot early# slotIdx# i' remMask s'
    runNAction !early# (NActMatch slotIdx# dec) marr# bs idxs n maxD remD i remMask s =
      if isTrue# (i >=# n)
        then (# s, (# UnexpectedEOF | | | #) #)
        else if isTrue# (qTokByte# bs idxs i ==# 0x6E#) -- 'n' (null)
          then case runDecoder# decodeNull bs idxs n maxD remD i of
                 (# e | #)          -> (# s, (# e | | | #) #)
                 (# | (# _, () #) #) -> (# s, (# | (# #) | | #) #)
          else case runDecoder# dec bs idxs n maxD remD i of
                 (# e | #)            -> (# s, (# e | | | #) #)
                 (# | (# i', !v #) #) ->
                   let !s' = writeSmallArray# marr# slotIdx# v s
                   in finishSlot early# slotIdx# i' remMask s'
    runNAction !early# (NActGuardEq slotIdx# (SBSI.SBS patBa#)) marr# bs idxs n _ _ i remMask s =
      if isTrue# (i >=# n)
        then (# s, (# UnexpectedEOF | | | #) #)
        else
          let !off = qTokOff# idxs i
              !b   = word2Int# (word8ToWord# (indexWord8Array# bs off))
          in if isTrue# (b /=# 0x22#) -- non-string value -> FilteredOut
               then (# s, (# | (# #) | | #) #)
               else case decodeStringEq# bs off patBa# (sizeofByteArray# patBa#) of
                      (# e | #)      -> (# s, (# e | | | #) #)
                      (# | False #)  -> (# s, (# | (# #) | | #) #)
                      (# | True #)   ->
                        let !s' = writeSmallArray# marr# slotIdx# passedSentinel s
                        in finishSlot early# slotIdx# (i +# 1#) remMask s'
    runNAction !early# (NActGuardPr slotIdx# predDec) marr# bs idxs n maxD remD i remMask s =
      case runDecoder# predDec bs idxs n maxD remD i of
        (# e | #)             -> (# s, (# e | | | #) #)
        (# | (# _, False #) #) -> (# s, (# | (# #) | | #) #)
        (# | (# i', True #) #) ->
          let !s' = writeSmallArray# marr# slotIdx# passedSentinel s
          in finishSlot early# slotIdx# i' remMask s'
    runNAction !early# (NActGuardPre slotIdx#) marr# bs idxs n maxD remD i remMask s =
      if isTrue# (i >=# n)
        then (# s, (# UnexpectedEOF | | | #) #)
        else if isTrue# (qTokByte# bs idxs i ==# 0x6E#) -- 'n' (null)
          then case runDecoder# decodeNull bs idxs n maxD remD i of
                 (# e | #)          -> (# s, (# e | | | #) #)
                 (# | (# _, () #) #) -> (# s, (# | (# #) | | #) #)
          else
            let !s' = writeSmallArray# marr# slotIdx# passedSentinel s
                !remMask' = if isTrue# (early# /=# 0#)
                              then and64# remMask (not64# (bit64# slotIdx#))
                              else remMask
            in if isTrue# (early# /=# 0#) && isTrue# (eqWord64# remMask' (wordToWord64# 0##))
                 then (# s', (# | | (# #) | #) #)
                 else case runDecoder# skipValue bs idxs n maxD remD i of
                        (# e | #)            -> (# s', (# e | | | #) #)
                        (# | (# i', () #) #) -> (# s', (# | | | (# i', remMask' #) #) #)
    runNAction !early# (NActSub NSubObject{ nsoAllOpt = allOpt, nsoHasFilterReq = hasF, nsoChildSlots = childSlots, nsoFilterReqSlots = fReqSlots, nsoMask = subMask, nsoTrie = subTrie }) marr# bs idxs n maxD remD i remMask s0 =
      let !s1 = resetSlots childSlots marr# s0
      in if isTrue# (i >=# n)
           then (# s1, (# UnexpectedEOF | | | #) #)
           else
             let !b0 = qTokByte# bs idxs i
             in if isTrue# (b0 ==# 0x6E#) -- 'n' (null)
                  then
                    if hasF
                      then case runDecoder# decodeNull bs idxs n maxD remD i of
                             (# e | #)          -> (# s1, (# e | | | #) #)
                             (# | (# _, () #) #) -> (# s1, (# | (# #) | | #) #)
                      else if allOpt
                        then case runDecoder# decodeNull bs idxs n maxD remD i of
                               (# e | #)           -> (# s1, (# e | | | #) #)
                               (# | (# i', () #) #) ->
                                 let !remMask' = and64# remMask (not64# subMask)
                                 in if isTrue# (early# /=# 0#) && isTrue# (eqWord64# remMask' (wordToWord64# 0##))
                                      then (# s1, (# | | (# #) | #) #)
                                      else (# s1, (# | | | (# i', remMask' #) #) #)
                        else (# s1, (# ExpectedChar '{' (I# (qTokOff# idxs i)) | | | #) #)
                  else if isTrue# (b0 /=# 0x7B#) -- non-object
                    then if hasF
                           then (# s1, (# | (# #) | | #) #)
                           else (# s1, (# ExpectedChar '{' (I# (qTokOff# idxs i)) | | | #) #)
                    else walkObj False early# subMask fReqSlots subTrie marr# bs idxs n maxD remD i remMask s1
    runNAction !_ (NActMulti []) _ bs idxs n maxD remD i remMask s =
      case runDecoder# skipValue bs idxs n maxD remD i of
        (# e | #)            -> (# s, (# e | | | #) #)
        (# | (# i', () #) #) -> (# s, (# | | | (# i', remMask #) #) #)
    runNAction !early# (NActMulti [a]) marr# bs idxs n maxD remD i remMask s =
      runNAction early# a marr# bs idxs n maxD remD i remMask s
    runNAction !early# (NActMulti (a:as)) marr# bs idxs n maxD remD i remMask s =
      case runNAction early# a marr# bs idxs n maxD remD i remMask s of
        (# s', (# e | | | #) #)                    -> (# s', (# e | | | #) #)
        (# s', (# | (# #) | | #) #)                -> (# s', (# | (# #) | | #) #)
        (# s', (# | | (# #) | #) #)                -> (# s', (# | | (# #) | #) #)
        (# s', (# | | | (# _, remMask' #) #) #)    ->
          runNAction early# (NActMulti as) marr# bs idxs n maxD remD i remMask' s'

{-# INLINE indexMissingMut# #-}
indexMissingMut# :: SmallMutableArray# RealWorld Any -> Int# -> State# RealWorld -> (# State# RealWorld, Bool #)
indexMissingMut# marr# i# s =
  case readSmallArray# marr# i# s of
    (# s', v #) -> (# s', isMissingSlot v #)

--------------------------------------------------------------------------------
-- High-level NDJSON query folds (pure, workspace-reused, bounded-memory file)
--------------------------------------------------------------------------------

-- | Pure left fold over all matching documents in a pre-indexed 'NdjsonIndex'
-- using a pre-compiled 'CompiledNdjsonQuery'. Reuses a single slot array across
-- the entire chunk so rejected documents allocate zero heap memory.
foldNdjsonQueryIndex
  :: PaddedBuffer
  -> NdjsonIndex
  -> CompiledNdjsonQuery a
  -> (b -> a -> b)
  -> b
  -> Either JsonError b
foldNdjsonQueryIndex
  (PaddedBuffer ba _ _)
  (NdjsonIndex (StructuralIndex siIdxs _) docStarts (I# docCnt#))
  cq@(CompiledNdjsonQuery (I# nSlots#) hasEmpty _ _ _ _ _)
  step acc0
  | hasEmpty = Left (CustomError "Empty key path in NdjsonQuery")
  | otherwise =
      let !(I# maxD#) = defaultMaxDepth
      in runRW# $ \s0 ->
           case newSmallArray# nSlots# missingSentinel s0 of
             (# s1, marr# #) -> go maxD# marr# 0# acc0 s1
  where
    go maxD# marr# k# !acc s
      | isTrue# (k# >=# docCnt#) = Right acc
      | otherwise =
          case evalNdjsonDoc# maxD# ba siIdxs docStarts k# cq marr# s of
            (# _,  (# e | | #) #)     -> Left e
            (# s', (# | (# #) | #) #) -> go maxD# marr# (k# +# 1#) acc s'
            (# s', (# | | a #) #)     -> go maxD# marr# (k# +# 1#) (step acc a) s'

-- | Pure left fold over all matching documents in a strict NDJSON
-- 'BS.ByteString' using Stage-1 'NdjsonIndex' + early-exit 'NdjsonQuery'.
-- Returns @Right acc0@ on empty or whitespace-only input.
--
-- >>> let q = whenFieldEq "kind" "commit" *> whenPathEq ["commit", "operation"] "create" *> whenPathEq ["commit", "collection"] "post" *> matchPath @Text ["commit", "record", "reply"]
-- >>> foldNdjsonQuery logLines q (\acc r -> r : acc) []
-- Right ["r1"]
foldNdjsonQuery
  :: BS.ByteString
  -> NdjsonQuery a
  -> (b -> a -> b)
  -> b
  -> Either JsonError b
foldNdjsonQuery bs = foldNdjsonQueryPadded (fromByteString bs)

-- | Pre-padded 'PaddedBuffer' variant of 'foldNdjsonQuery'.
foldNdjsonQueryPadded
  :: PaddedBuffer
  -> NdjsonQuery a
  -> (b -> a -> b)
  -> b
  -> Either JsonError b
foldNdjsonQueryPadded pb q step acc0 =
  let !cq = compileNdjsonQuery q
  in case indexNdjson pb of
       Left EmptyInput -> Right acc0
       Left err        -> Left (ScanFailure err)
       Right ni        -> foldNdjsonQueryIndex pb ni cq step acc0

-- | IO left fold over all matching documents in a 'PaddedBuffer' reusing a
-- pre-allocated 'NdjsonWorkspace' and pre-compiled 'CompiledNdjsonQuery'.
foldNdjsonQueryWith
  :: NdjsonWorkspace
  -> PaddedBuffer
  -> CompiledNdjsonQuery a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonQueryWith ws pb@(PaddedBuffer ba _ _) cq@(CompiledNdjsonQuery (I# nSlots#) hasEmpty _ _ _ _ _) step acc0
  | hasEmpty = pure (Left (CustomError "Empty key path in NdjsonQuery"))
  | otherwise = do
      eNi <- indexNdjsonWith ws pb
      case eNi of
        Left EmptyInput -> pure (Right acc0)
        Left err        -> pure (Left (ScanFailure err))
        Right (NdjsonIndex (StructuralIndex siIdxs _) docStarts (I# docCnt#)) ->
          let !(I# maxD#) = defaultMaxDepth
          in IO $ \s0 ->
               case newSmallArray# nSlots# missingSentinel s0 of
                 (# s1, marr# #) -> go maxD# siIdxs docStarts docCnt# marr# 0# acc0 s1
  where
    go maxD# siIdxs docStarts docCnt# marr# k# !acc s
      | isTrue# (k# >=# docCnt#) = (# s, Right acc #)
      | otherwise =
          case evalNdjsonDoc# maxD# ba siIdxs docStarts k# cq marr# s of
            (# s', (# e | | #) #)     -> (# s', Left e #)
            (# s', (# | (# #) | #) #) -> go maxD# siIdxs docStarts docCnt# marr# (k# +# 1#) acc s'
            (# s', (# | | a #) #)     ->
              case unIO (step acc a) s' of
                (# s'', !acc' #) -> go maxD# siIdxs docStarts docCnt# marr# (k# +# 1#) acc' s''

    {-# INLINE unIO #-}
    unIO :: IO r -> State# RealWorld -> (# State# RealWorld, r #)
    unIO (IO f) = f

-- | Transport-agnostic bounded-memory NDJSON streamer running an early-exit
-- 'NdjsonQuery' with a single reused 'NdjsonWorkspace' and single compiled trie.
--
-- __Memory retention warning:__ Unescaped 'T.Text' values decoded with
-- 'Data.Talos.OnDemand.decodeText' (or the default 'FromJson' 'T.Text' instance)
-- slice zero-copy into each batch 'PaddedBuffer'. If your fold accumulator
-- retains decoded 'T.Text' values across batches, decode them with
-- 'Data.Talos.OnDemand.decodeTextCopy' or call 'T.copy'.
foldNdjsonQuerySource
  :: IO BS.ByteString
  -> NdjsonQuery a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonQuerySource pullChunk q step acc0 = do
  let !cq = compileNdjsonQuery q
  ws <- newNdjsonWorkspace defaultBatchSize
  loop ws cq [] 0 acc0
  where
    loop ws cq !revCarry !carryLen !acc = do
      chunk <- pullChunk
      if BS.null chunk
        then
          if carryLen == 0
            then pure (Right acc)
            else
              let !tailBs = case revCarry of
                    []  -> BS.empty
                    [c] -> c
                    cs  -> BS.concat (reverse cs)
              in foldNdjsonQueryWith ws (fromByteString tailBs) cq step acc
        else
          case BS.elemIndexEnd 0x0A chunk of
            Nothing ->
              loop ws cq (chunk : revCarry) (carryLen + BS.length chunk) acc
            Just nl -> do
              let !prefix = BS.take (nl + 1) chunk
                  !rest   = BS.drop (nl + 1) chunk
                  !ready  = if null revCarry then prefix else BS.concat (reverse (prefix : revCarry))
                  !rev'   = if BS.null rest then [] else [rest]
                  !len'   = BS.length rest
              eAcc' <- foldNdjsonQueryWith ws (fromByteString ready) cq step acc
              case eAcc' of
                Left err    -> pure (Left err)
                Right !acc' -> loop ws cq rev' len' acc'

-- | Stream an NDJSON 'Handle' in bounded-memory chunks of @batchSize@ bytes
-- using 'NdjsonIndex' and early-exit 'NdjsonQuery'.
foldNdjsonQueryHandle
  :: Int
  -> Handle
  -> NdjsonQuery a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonQueryHandle batchSize h =
  foldNdjsonQuerySource (BS.hGet h (max 4096 batchSize))

-- | Stream an NDJSON file in bounded 1 MiB batches using a single reused
-- 'NdjsonWorkspace' and compiled 'NdjsonQuery'.
--
-- __Memory retention warning:__ If your accumulator retains decoded 'T.Text'
-- values across batches, use 'Data.Talos.OnDemand.decodeTextCopy' (or 'T.copy')
-- so retained slices do not pin each 1 MiB batch buffer in memory.
foldNdjsonQueryFile
  :: FilePath
  -> NdjsonQuery a
  -> (b -> a -> IO b)
  -> b
  -> IO (Either JsonError b)
foldNdjsonQueryFile path q step acc0 =
  withBinaryFile path ReadMode $ \h ->
    foldNdjsonQueryHandle defaultBatchSize h q step acc0
