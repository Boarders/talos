{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Template Haskell derivers for 'FromJson' and 'ToJson':
--
-- * 'deriveFromJson': generates length-bucketed zero-allocation 'eqKeyAddr#'
--   dispatch for records, single-pass 'withObjectSingle' / 'runArraySeq'
--   dispatch for sums and positional constructors, UTF-8 key handling, and
--   unlimited record arity (automatically nesting accumulators beyond 16 fields).
-- * 'deriveToJson': pre-escapes all static record keys and constructor tags at
--   compile time into '.rodata' 'Addr#' literals for zero-overhead encoding.
-- * 'deriveJson': derives both 'FromJson' and 'ToJson' with shared 'Options'.
--
-- Abstraction boundary: generated code ONLY calls public functions from
-- 'Data.Talos.OnDemand', 'Data.Talos.Decode', 'Data.Talos.Encode',
-- 'Data.Talos.Options', and 'Data.Talos.Error'. It never imports any
-- @Internal.*@ module.
module Data.Talos.Derive
  ( Options(..)
  , SumEncoding(..)
  , defaultOptions
  , camelToSnake
  , stripPrefixLower
  , deriveFromJson
  , deriveToJson
  , deriveJson
  ) where

import qualified Data.ByteString as BS
import Data.Talos.Decode
  ( FieldSlot(..), FromJson(..), FromJsonField(..)
  , consumeTagOnlyObject, decodeTaggedContents
  )
import Data.Talos.Encode
  ( Encoding, ToJson(..), ToJsonField(..), char7Encoding, escapeKeyBytes
  , staticAddrEncoding#
  )
import Data.Talos.Error (JsonError(..))
import Data.Talos.OnDemand
  ( JsonType(..), arrayElem, atField, decodeNull, decodeText
  , eqKeyAddr#, failDecoder, lookAhead, peekType, rawKeyHasEscapes
  , rawKeyLength, rawKeyOffset, rawKeyToText, runArraySeq, skipValue, tryOrElse, withObject
  , withObjectBoxed, withObjectSingle
  )
import Data.Talos.Options
  ( Options(..), SumEncoding(..), camelToSnake, defaultOptions, stripPrefixLower )
import Data.List (groupBy, sortOn)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import GHC.Exts (Int(..))
import Language.Haskell.TH

--------------------------------------------------------------------------------
-- Normalized constructor metadata
--------------------------------------------------------------------------------

data ConModel
  = ConNullary !Name
  | ConUnaryPos !Name !Type
  | ConPositional !Name ![Type]
  | ConRecord !Name ![(String, Type)] -- (origFieldName, fieldType)

parseCon :: Con -> Q ConModel
parseCon = \case
  NormalC cn []     -> pure (ConNullary cn)
  NormalC cn [(_, t)] -> pure (ConUnaryPos cn t)
  NormalC cn bts    -> pure (ConPositional cn (map snd bts))
  RecC cn []        -> pure (ConNullary cn)
  RecC cn vbts      -> pure (ConRecord cn [(nameBase fn, ty) | (fn, _, ty) <- vbts])
  InfixC (_, t1) cn (_, t2) -> pure (ConPositional cn [t1, t2])
  c -> fail $ "talos TH deriver: unsupported constructor shape: " ++ show c

reifyDataType :: Name -> Q ([TyVarBndr BndrVis], [ConModel])
reifyDataType typeName = do
  info <- reify typeName
  case info of
    TyConI (DataD _ _ tvs _ cons _) -> do
      models <- mapM parseCon cons
      pure (tvs, models)
    TyConI (NewtypeD _ _ tvs _ con _) -> do
      m <- parseCon con
      pure (tvs, [m])
    _ -> fail $ "talos TH deriver: expected a data or newtype declaration, got " ++ show typeName

conNameOf :: ConModel -> Name
conNameOf = \case
  ConNullary cn      -> cn
  ConUnaryPos cn _   -> cn
  ConPositional cn _ -> cn
  ConRecord cn _     -> cn

isNullaryCon :: ConModel -> Bool
isNullaryCon ConNullary{} = True
isNullaryCon _            = False

utf8Bytes :: String -> [Word8]
utf8Bytes = BS.unpack . TE.encodeUtf8 . T.pack

-- | Compile-time static 'Addr#' byte literal + unboxed length.
staticBytesExp :: [Word8] -> (Exp, Exp)
staticBytesExp bs =
  ( LitE (StringPrimL bs)
  , LitE (IntPrimL (fromIntegral (length bs)))
  )

-- | Emit a compile-time static UTF-8 byte sequence into an 'Encoding'.
emitStaticBytes :: [Word8] -> Exp
emitStaticBytes bs =
  let (addrE, lenE) = staticBytesExp bs
  in AppE (AppE (VarE 'staticAddrEncoding#) addrE) lenE

-- | Emit a compile-time pre-escaped JSON string literal (with surrounding quotes).
emitStaticJsonString :: String -> Exp
emitStaticJsonString s =
  emitStaticBytes (BS.unpack (escapeKeyBytes (T.pack s)))

--------------------------------------------------------------------------------
-- Public entrypoints
--------------------------------------------------------------------------------

-- | Derive both 'FromJson' and 'ToJson' using the same 'Options'.
deriveJson :: Options -> Name -> Q [Dec]
deriveJson opts typeName = do
  dFrom <- deriveFromJson opts typeName
  dTo   <- deriveToJson opts typeName
  pure (dFrom ++ dTo)

--------------------------------------------------------------------------------
-- deriveFromJson
--------------------------------------------------------------------------------

-- | Derive a streaming 'FromJson' instance for any single- or multi-constructor
-- @data@ / @newtype@ declaration.
deriveFromJson :: Options -> Name -> Q [Dec]
deriveFromJson opts typeName = do
  (tyVars, cons) <- reifyDataType typeName
  checkInternalTagCollisions opts cons
  let tyVarNames = map tvName tyVars
      instHeadTy = foldl AppT (ConT typeName) (map VarT tyVarNames)
      ctx        = inferFromConstraints opts tyVarNames cons

  bodyExp <- case cons of
    []    -> [| failDecoder (CustomError "Cannot decode empty datatype") |]
    [con] -> genFromSingleCon opts Nothing con
    many  -> genFromSum opts many

  let totalFields = sum [case c of { ConRecord _ fs -> length fs; ConPositional _ ts -> length ts; _ -> 1 } | c <- cons]
      pragmas     = [PragmaD (InlineP 'decodeJson Inline FunLike AllPhases) | totalFields <= 16]
      dec =
        InstanceD Nothing ctx (AppT (ConT ''FromJson) instHeadTy)
          (FunD 'decodeJson [Clause [] (NormalB bodyExp) []] : pragmas)
  pure [dec]

genFromSingleCon :: Options -> Maybe BS.ByteString -> ConModel -> Q Exp
genFromSingleCon opts mIgnoreKey = \case
  ConNullary cn ->
    [| decodeNull *> pure $(conE cn) |]
  ConUnaryPos cn _ ->
    [| $(conE cn) <$> decodeJson |]
  ConPositional cn tys ->
    genFromPositional cn (length tys)
  ConRecord cn [(_, _)] | unwrapUnaryRecords opts ->
    [| $(conE cn) <$> decodeJson |]
  ConRecord cn fields ->
    genFromRecord opts mIgnoreKey cn fields

genFromPositional :: Name -> Int -> Q Exp
genFromPositional cn arity = do
  let elemExp = AppE (VarE 'arrayElem) (VarE 'decodeJson)
      seqExp  = case arity of
        0 -> AppE (VarE 'pure) (ConE cn)
        _ -> foldl (\acc e -> InfixE (Just acc) (VarE '(<*>)) (Just e))
                   (InfixE (Just (ConE cn)) (VarE '(<$>)) (Just elemExp))
                   (replicate (arity - 1) elemExp)
  pure (AppE (VarE 'runArraySeq) seqExp)

-- | Balanced accumulator tree supporting arbitrarily wide records (>62 fields!)
-- while keeping a single flat tuple for normal records (<= 16 fields).
data AccTree a = AccLeaf !a | AccGroup ![AccTree a]

chunkList :: Int -> [a] -> [[a]]
chunkList _ [] = []
chunkList k xs = let (h, t) = splitAt k xs in h : chunkList k t

buildAccTree :: [a] -> AccTree a
buildAccTree [x] = AccLeaf x
buildAccTree xs
  | length xs <= 16 = AccGroup (map AccLeaf xs)
  | otherwise       = buildAccTree' (map AccLeaf xs)
  where
    buildAccTree' [t] = t
    buildAccTree' ts
      | length ts <= 8 = AccGroup ts
      | otherwise      = buildAccTree' (map AccGroup (chunkList 8 ts))

accTreeExp :: (a -> Exp) -> AccTree a -> Exp
accTreeExp f (AccLeaf a)   = f a
accTreeExp f (AccGroup ts) = TupE (map (Just . accTreeExp f) ts)

accTreePat :: (a -> Pat) -> AccTree a -> Pat
accTreePat f (AccLeaf a)   = f a
accTreePat f (AccGroup ts) = TupP (map (accTreePat f) ts)

genFromRecord :: Options -> Maybe BS.ByteString -> Name -> [(String, Type)] -> Q Exp
genFromRecord opts mIgnoreKey conName fields = do
  let indexedFields :: [(Int, String, String, [Word8])]
      indexedFields =
        [ (idx, origName, jKey, utf8Bytes jKey)
        | (idx, (origName, _)) <- zip [0..] fields
        , let jKey = fieldLabelModifier opts origName
        ]
      nFields = length indexedFields

  slotVars <- mapM (\i -> newName ("s" ++ show i)) [0 .. nFields - 1]
  keyVar   <- newName "rawKey"
  valVar   <- newName "val"
  accVar   <- newName "acc"

  let slotTree   = buildAccTree (zip [0..] slotVars)
      initAccExp = accTreeExp (\_ -> ConE 'FieldMissing) slotTree
      -- For <= 16 fields, reconstruct the flat tuple from the unpacked slot variables
      -- on skip branches instead of binding an `AsP accVar` pattern; this lets GHC's
      -- demand analyzer see that all branches unpack the tuple and worker-wrapper
      -- unbox it completely into registers (zero tuple allocation per field).
      rebuiltAccExp =
        case slotVars of
          [sv] -> VarE sv
          _    -> accTreeExp (\(_, v) -> VarE v) slotTree
      skipAccExp = if nFields <= 16 then rebuiltAccExp else VarE accVar

  unknownExp <- do
    baseUnknown <-
      if rejectUnknownFields opts
        then [| case rawKeyToText $(varE keyVar) of
                  Left err -> failDecoder err
                  Right kt -> failDecoder (UnknownField kt)
              |]
        else [| skipValue >> pure $(pure skipAccExp) |]
    case mIgnoreKey of
      Nothing -> pure baseUnknown
      Just ignoreBs -> do
        let (addrE, lenE) = staticBytesExp (BS.unpack ignoreBs)
            cond = AppE (AppE (AppE (VarE 'eqKeyAddr#) addrE) lenE) (VarE keyVar)
        skipE <- [| skipValue >> pure $(pure skipAccExp) |]
        pure (CondE cond skipE baseUnknown)

  -- Phase 1: Pure key -> field-index matching (Int, -1 = unknown).
  -- Separating key matching from slot updates ensures decodeField + accumulator
  -- update code is emitted ONCE per field (never duplicated for escaped keys).
  let byLen :: [[(Int, String, String, [Word8])]]
      byLen = groupBy (\a b -> keyLen a == keyLen b) $ sortOn keyLen indexedFields
      keyLen (_, _, _, bs) = length bs

      buildIdxChain :: [(Int, String, String, [Word8])] -> Exp
      buildIdxChain [] = LitE (IntPrimL (-1))
      buildIdxChain ((idx, _, _, keyBs) : rest) =
        let (addrE, lenE) = staticBytesExp keyBs
            cond = AppE (AppE (AppE (VarE 'eqKeyAddr#) addrE) lenE) (VarE keyVar)
        in CondE cond (LitE (IntPrimL (fromIntegral idx))) (buildIdxChain rest)

      lenIdxMatches =
        [ Match (LitP (IntegerL (fromIntegral kLen))) (NormalB (buildIdxChain grp)) []
        | grp <- byLen
        , let kLen = case grp of { ((_, _, _, bs):_) -> length bs; [] -> 0 }
        ]
      fastIdxExp    = CaseE (AppE (VarE 'rawKeyLength) (VarE keyVar))
                            (lenIdxMatches ++ [Match WildP (NormalB (LitE (IntPrimL (-1)))) []])
      escapedIdxExp = buildIdxChain indexedFields
      matchedIdxExp = CondE (AppE (VarE 'rawKeyHasEscapes) (VarE keyVar)) escapedIdxExp fastIdxExp

  -- Phase 2: Single-copy slot update per field.
  -- For <= 16 fields: unpack all slots in a flat tuple (zero indirection).
  -- For > 16 fields: unpack only top-level chunks and locally update the one touched chunk!
  (onFieldPat, fieldMatches) <- case slotTree of
    AccGroup chunks | nFields > 16 -> do
      chunkVars <- mapM (\i -> newName ("g" ++ show i)) [0 .. length chunks - 1]
      let topPat = TupP (map (BangP . VarP) chunkVars)
          mkChunkUpdate :: Int -> AccTree (Int, Name) -> Int -> Q Exp
          mkChunkUpdate cIdx chunkTree targetIdx = do
            let subPat  = accTreePat (\(i, v) -> if i == targetIdx then WildP else BangP (VarP v)) chunkTree
                subBody = accTreeExp (\(i, v) ->
                  if i == targetIdx then AppE (ConE 'FieldPresent) (VarE valVar) else VarE v) chunkTree
                newChunk = CaseE (VarE (chunkVars !! cIdx)) [Match subPat (NormalB subBody) []]
                newTop   = TupE [ Just (if j == cIdx then newChunk else VarE gv)
                                | (j, gv) <- zip [0..] chunkVars
                                ]
            pure (LamE [BangP (VarP valVar)] newTop)
          chunkOf idx = goC 0 chunks
            where
              goC _ [] = error "chunkOf: out of bounds"
              goC ci (ct:cts)
                | treeContains idx ct = (ci, ct)
                | otherwise           = goC (ci + 1) cts
              treeContains i (AccLeaf (j, _)) = i == j
              treeContains i (AccGroup ts)    = any (treeContains i) ts
      ms <- mapM (\(idx, _, _, _) -> do
        let (ci, ct) = chunkOf idx
        upd <- mkChunkUpdate ci ct idx
        let rhs = InfixE (Just upd) (VarE '(<$>)) (Just (VarE 'decodeField))
        pure (Match (LitP (IntPrimL (fromIntegral idx))) (NormalB rhs) [])) indexedFields
      pure (topPat, ms)

    _ -> do
      let flatPat = case slotVars of
                      [sv] -> BangP (VarP sv)
                      _    -> accTreePat (\(_, v) -> BangP (VarP v)) slotTree
          updateFlat targetIdx =
            let body = accTreeExp (\(i, v) ->
                  if i == targetIdx
                    then AppE (ConE 'FieldPresent) (VarE valVar)
                    else VarE v) slotTree
            in LamE [BangP (VarP valVar)] body
          ms =
            [ Match (LitP (IntPrimL (fromIntegral idx)))
                    (NormalB (InfixE (Just (updateFlat idx)) (VarE '(<$>)) (Just (VarE 'decodeField))))
                    []
            | (idx, _, _, _) <- indexedFields
            ]
      pure (flatPat, ms)

  let dispatchCase = CaseE matchedIdxExp (fieldMatches ++ [Match WildP (NormalB unknownExp) []])
      accPat = if nFields <= 16
                  || (rejectUnknownFields opts && case mIgnoreKey of { Nothing -> True; Just _ -> False })
                 then onFieldPat
                 else AsP accVar onFieldPat
      onFieldLam = LamE [VarP keyVar, accPat] dispatchCase

  -- Finalizer: validate each FieldSlot via finishField and apply conName
  valVars <- mapM (\i -> newName ("v" ++ show i)) [0 .. nFields - 1]
  let baseTreePat = accTreePat (\(_, v) -> BangP (VarP v)) slotTree
      finishStmts =
        [ BindS (VarP vv)
            (AppE (AppE (VarE 'finishField)
                        (AppE (VarE 'T.pack) (LitE (StringL jKey))))
                  (VarE sv))
        | ((_, _, jKey, _), sv, vv) <- zip3 indexedFields slotVars valVars
        ]
      conApp    = foldl AppE (ConE conName) (map VarE valVars)
      finishLam = LamE [baseTreePat]
                    (DoE Nothing (finishStmts ++ [NoBindS (AppE (ConE 'Right) conApp)]))

  let withObjFn = if nFields > 16 then 'withObjectBoxed else 'withObject
  if not (rejectDuplicateKeys opts)
    then pure $ AppE (AppE (AppE (VarE withObjFn) initAccExp) onFieldLam) finishLam
    else do
      seenVar <- newName "seenKeys"
      resAccV <- newName "nextAcc"
      let dupInit = TupE [Just (VarE 'Set.empty), Just initAccExp]
          dupBody =
            CaseE (AppE (VarE 'rawKeyToText) (VarE keyVar))
              [ Match (ConP 'Left [] [VarP valVar])
                      (NormalB (AppE (VarE 'failDecoder) (VarE valVar))) []
              , Match (ConP 'Right [] [VarP valVar])
                      (NormalB $
                        CondE (AppE (AppE (VarE 'Set.member) (VarE valVar)) (VarE seenVar))
                              (AppE (VarE 'failDecoder)
                                (AppE (AppE (ConE 'DuplicateKey) (VarE valVar))
                                      (AppE (VarE 'rawKeyOffset) (VarE keyVar))))
                              (InfixE
                                (Just (LamE [BangP (VarP resAccV)]
                                  (TupE [ Just (AppE (AppE (VarE 'Set.insert) (VarE valVar)) (VarE seenVar))
                                        , Just (VarE resAccV)
                                        ])))
                                (VarE '(<$>))
                                (Just dispatchCase)))
                      []
              ]
          dupOnField = LamE [VarP keyVar, TupP [BangP (VarP seenVar), accPat]] dupBody
          dupFinish  = LamE [TupP [WildP, baseTreePat]]
                         (DoE Nothing (finishStmts ++ [NoBindS (AppE (ConE 'Right) conApp)]))
      pure $ AppE (AppE (AppE (VarE withObjFn) dupInit) dupOnField) dupFinish

--------------------------------------------------------------------------------
-- deriveFromJson for sum types (all 5 SumEncoding strategies)
--------------------------------------------------------------------------------

genFromSum :: Options -> [ConModel] -> Q Exp
genFromSum opts cons
  | all isNullaryCon cons && allNullaryToStringTag opts =
      genFromNullaryTag opts cons
  | otherwise = case sumEncoding opts of
      ExternallyTagged -> genFromSumExternal opts cons
      InternallyTagged tf cf -> genFromSumTagged opts True tf cf cons
      AdjacentlyTagged tf cf -> genFromSumTagged opts False tf cf cons
      TwoElemArray -> genFromSumTwoElem opts cons
      Untagged -> genFromSumUntagged opts cons

genFromNullaryTag :: Options -> [ConModel] -> Q Exp
genFromNullaryTag opts cons = do
  tagVar <- newName "tag"
  let matches =
        [ Match (LitP (StringL (constructorTagModifier opts (nameBase cn))))
                (NormalB (AppE (VarE 'pure) (ConE cn)))
                []
        | ConNullary cn <- cons
        ]
  errExp <- [| failDecoder (CustomError ("Unknown constructor tag: " <> $(varE tagVar))) |]
  let defaultM = Match WildP (NormalB errExp) []
      body     = CaseE (AppE (VarE 'T.unpack) (VarE tagVar)) (matches ++ [defaultM])
  pure $ InfixE (Just (VarE 'decodeText)) (VarE '(>>=)) (Just (LamE [VarP tagVar] body))

genFromSumExternal :: Options -> [ConModel] -> Q Exp
genFromSumExternal opts cons = do
  let nullaries = [c | c@ConNullary{} <- cons]
      payloads  = [c | c <- cons, not (isNullaryCon c)]
  strBranch <-
    if null nullaries
      then [| failDecoder (CustomError "Unexpected string tag for sum with no nullary constructors") |]
      else genFromNullaryTag opts nullaries
  keyVar <- newName "rk"
  objBody <- buildKeyChain keyVar payloads
  let objBranch = AppE (VarE 'withObjectSingle) (LamE [VarP keyVar] objBody)
  errBranch <- [| failDecoder (CustomError "Expected string or single-key object for ExternallyTagged sum") |]
  [| peekType >>= \case
       JString -> $(pure strBranch)
       JObject -> $(pure objBranch)
       _       -> $(pure errBranch)
   |]
  where
    buildKeyChain kv [] =
      [| case rawKeyToText $(varE kv) of
           Left err -> failDecoder err
           Right kt -> failDecoder (CustomError ("Unknown constructor key: " <> kt))
       |]
    buildKeyChain kv (c:cs) = do
      restE <- buildKeyChain kv cs
      let tagStr = constructorTagModifier opts (nameBase (conNameOf c))
          (addrE, lenE) = staticBytesExp (utf8Bytes tagStr)
          cond  = AppE (AppE (AppE (VarE 'eqKeyAddr#) addrE) lenE) (VarE kv)
      bodyE <- genFromSingleCon opts Nothing c
      pure (CondE cond bodyE restE)

genFromSumTagged :: Options -> Bool -> T.Text -> T.Text -> [ConModel] -> Q Exp
genFromSumTagged opts isInternal tagField contentsField cons = do
  tagVar <- newName "tag"
  let tagBs    = TE.encodeUtf8 tagField
      tagStrL  = LitE (StringL (T.unpack tagField))
      conStrL  = LitE (StringL (T.unpack contentsField))
      optsE    = [| defaultOptions
                      { rejectUnknownFields = $(if rejectUnknownFields opts then [| True |] else [| False |])
                      , rejectDuplicateKeys = $(if rejectDuplicateKeys opts then [| True |] else [| False |])
                      } |]
  matches <- mapM (\c -> do
    let tagStr = constructorTagModifier opts (nameBase (conNameOf c))
    rhs <- case c of
      ConNullary cn ->
        [| consumeTagOnlyObject $(optsE) (T.pack $(pure tagStrL)) *> pure $(conE cn) |]
      ConRecord _ [(_, _)] | unwrapUnaryRecords opts -> do
        innerE <- genFromSingleCon opts Nothing c
        [| decodeTaggedContents $(optsE) (T.pack $(pure tagStrL)) (T.pack $(pure conStrL)) $(pure innerE) |]
      ConRecord{} | isInternal ->
        genFromSingleCon opts (Just tagBs) c
      _ -> do
        innerE <- genFromSingleCon opts Nothing c
        [| decodeTaggedContents $(optsE) (T.pack $(pure tagStrL)) (T.pack $(pure conStrL)) $(pure innerE) |]
    pure (Match (LitP (StringL tagStr)) (NormalB rhs) [])) cons
  errExp <- [| failDecoder (CustomError ("Unknown constructor tag: " <> $(varE tagVar))) |]
  let tagCaseExp = CaseE (AppE (VarE 'T.unpack) (VarE tagVar)) (matches ++ [Match WildP (NormalB errExp) []])
  [| do
       $(varP tagVar) <- lookAhead (atField (T.pack $(pure tagStrL)) decodeText)
       $(pure tagCaseExp)
   |]

genFromSumTwoElem :: Options -> [ConModel] -> Q Exp
genFromSumTwoElem opts cons = do
  tagVar <- newName "tag"
  matches <- mapM (\c -> do
    let tagStr = constructorTagModifier opts (nameBase (conNameOf c))
    rhs <- genFromSingleCon opts Nothing c
    pure (Match (LitP (StringL tagStr)) (NormalB (AppE (VarE 'arrayElem) rhs)) [])) cons
  errExp <- [| arrayElem (failDecoder (CustomError ("Unknown constructor tag: " <> $(varE tagVar)))) |]
  let tagCaseExp = CaseE (AppE (VarE 'T.unpack) (VarE tagVar)) (matches ++ [Match WildP (NormalB errExp) []])
  [| runArraySeq $ do
       $(varP tagVar) <- arrayElem decodeText
       $(pure tagCaseExp)
   |]

genFromSumUntagged :: Options -> [ConModel] -> Q Exp
genFromSumUntagged opts cons = do
  decs <- mapM (genFromSingleCon opts Nothing) cons
  case decs of
    []     -> [| failDecoder (CustomError "Empty untagged sum") |]
    (d:ds) -> pure (foldl (\acc x -> AppE (AppE (VarE 'tryOrElse) acc) x) d ds)

--------------------------------------------------------------------------------
-- deriveToJson
--------------------------------------------------------------------------------

-- | Derive a fast 'ToJson' instance with compile-time pre-escaped static keys
-- and tags for any single- or multi-constructor @data@ / @newtype@ declaration.
deriveToJson :: Options -> Name -> Q [Dec]
deriveToJson opts typeName = do
  (tyVars, cons) <- reifyDataType typeName
  checkInternalTagCollisions opts cons
  let tyVarNames = map tvName tyVars
      instHeadTy = foldl AppT (ConT typeName) (map VarT tyVarNames)
      ctx        = inferToConstraints opts tyVarNames cons

  clauses <- case cons of
    [] -> do
      v <- newName "v"
      body <- [| seq $(varE v) (error "ToJson: cannot encode empty datatype") |]
      pure [Clause [VarP v] (NormalB body) []]
    [con] -> do
      c <- genToSingleClause opts con
      pure [c]
    many ->
      mapM (genToSumClause opts (all isNullaryCon many)) many

  let totalFields = sum [case c of { ConRecord _ fs -> length fs; ConPositional _ ts -> length ts; _ -> 1 } | c <- cons]
      pragmas     = [PragmaD (InlineP 'toEncoding Inline FunLike AllPhases) | totalFields <= 16]
      dec =
        InstanceD Nothing ctx (AppT (ConT ''ToJson) instHeadTy)
          (FunD 'toEncoding clauses : pragmas)
  pure [dec]

genToSingleClause :: Options -> ConModel -> Q Clause
genToSingleClause opts = \case
  ConNullary cn ->
    pure $ Clause [ConP cn [] []] (NormalB (emitStaticBytes (utf8Bytes "null"))) []
  ConUnaryPos cn _ -> do
    x <- newName "x"
    pure $ Clause [ConP cn [] [VarP x]] (NormalB (AppE (VarE 'toEncoding) (VarE x))) []
  ConPositional cn tys -> do
    xs <- mapM (\i -> newName ("x" ++ show i)) [0 .. length tys - 1]
    let body = genToArrayExp xs
    pure $ Clause [ConP cn [] (map VarP xs)] (NormalB body) []
  ConRecord cn [(_, _)] | unwrapUnaryRecords opts -> do
    x <- newName "x"
    pure $ Clause [ConP cn [] [VarP x]] (NormalB (AppE (VarE 'toEncoding) (VarE x))) []
  ConRecord cn fields -> do
    xs <- mapM (\i -> newName ("x" ++ show i)) [0 .. length fields - 1]
    body <- genToRecordObjectExp opts Nothing (zip (map fst fields) xs)
    pure $ Clause [ConP cn [] (map VarP xs)] (NormalB body) []

genToArrayExp :: [Name] -> Exp
genToArrayExp [] = emitStaticBytes (utf8Bytes "[]")
genToArrayExp (x:xs) =
  let openE = AppE (VarE 'char7Encoding) (LitE (CharL '['))
      firstE = AppE (VarE 'toEncoding) (VarE x)
      restEs = [catEnc (AppE (VarE 'char7Encoding) (LitE (CharL ',')))
                       (AppE (VarE 'toEncoding) (VarE y)) | y <- xs]
      closeE = AppE (VarE 'char7Encoding) (LitE (CharL ']'))
  in foldl catEnc (catEnc openE firstE) (restEs ++ [closeE])

catEnc :: Exp -> Exp -> Exp
catEnc a b = InfixE (Just a) (VarE '(<>)) (Just b)

-- | Generate zero-overhead record object encoding using pre-escaped compile-time
-- static byte literals (e.g. @"{\"id\":"# and @",\"screen_name\":"#).
genToRecordObjectExp :: Options -> Maybe (String, String) -> [(String, Name)] -> Q Exp
genToRecordObjectExp opts mTagPair fields
  | not (omitNothingFields opts) = do
      -- Static fast path: every field is always emitted, so opening '{', key, ':',
      -- and leading ',' collapse into a single static Addr# copy per field!
      let prefixParts = case mTagPair of
            Nothing -> []
            Just (tf, tv) ->
              let kBs = BS.unpack (escapeKeyBytes (T.pack tf))
                  vBs = BS.unpack (escapeKeyBytes (T.pack tv))
              in [(kBs ++ [0x3A] ++ vBs, Nothing)]
          fieldParts =
            [ (BS.unpack (escapeKeyBytes (T.pack (fieldLabelModifier opts orig))) ++ [0x3A], Just v)
            | (orig, v) <- fields
            ]
          allParts = prefixParts ++ fieldParts
      case allParts of
        [] -> pure (emitStaticBytes (utf8Bytes "{}"))
        ((firstPrefix, firstVal) : restParts) -> do
          let headE = case firstVal of
                Nothing -> emitStaticBytes (0x7B : firstPrefix)
                Just v  -> catEnc (emitStaticBytes (0x7B : firstPrefix)) (AppE (VarE 'toEncoding) (VarE v))
              restEs =
                [ case mv of
                    Nothing -> emitStaticBytes (0x2C : pfx)
                    Just v  -> catEnc (emitStaticBytes (0x2C : pfx)) (AppE (VarE 'toEncoding) (VarE v))
                | (pfx, mv) <- restParts
                ]
              closeE = AppE (VarE 'char7Encoding) (LitE (CharL '}'))
          pure (foldl catEnc headE (restEs ++ [closeE]))
  | otherwise = do
      -- Dynamic omitNothingFields path: linearly thread a strict (Bool, Encoding)
      -- state (O(N) AST size, zero duplication).
      let initSt = case mTagPair of
            Nothing -> TupE [Just (ConE 'False), Just (VarE 'mempty)]
            Just (tf, tv) ->
              let kBs = BS.unpack (escapeKeyBytes (T.pack tf))
                  vBs = BS.unpack (escapeKeyBytes (T.pack tv))
              in TupE [Just (ConE 'True), Just (emitStaticBytes (kBs ++ [0x3A] ++ vBs))]
      finalSt <- foldlM' (emitOptField opts) initSt fields
      [| char7Encoding '{' <> snd $(pure finalSt) <> char7Encoding '}' |]
  where
    foldlM' _ acc []     = pure acc
    foldlM' f acc (y:ys) = f acc y >>= \acc' -> foldlM' f acc' ys

    emitOptField :: Options -> Exp -> (String, Name) -> Q Exp
    emitOptField o prevSt (orig, v) = do
      let kBs   = BS.unpack (escapeKeyBytes (T.pack (fieldLabelModifier o orig))) ++ [0x3A]
          noCom = catEnc (emitStaticBytes kBs) (AppE (VarE 'toEncoding) (VarE v))
          wCom  = catEnc (emitStaticBytes (0x2C : kBs)) (AppE (VarE 'toEncoding) (VarE v))
      hpVar  <- newName "hp"
      accVar <- newName "eb"
      let body = CondE (AppE (VarE 'omitFieldValue) (VarE v))
                       (TupE [Just (VarE hpVar), Just (VarE accVar)])
                       (TupE [ Just (ConE 'True)
                             , Just (catEnc (VarE accVar) (CondE (VarE hpVar) wCom noCom))
                             ])
      pure (CaseE prevSt [Match (TupP [BangP (VarP hpVar), BangP (VarP accVar)]) (NormalB body) []])

genToSumClause :: Options -> Bool -> ConModel -> Q Clause
genToSumClause opts allNullary con = do
  let tagStr = constructorTagModifier opts (nameBase (conNameOf con))
  if allNullary && allNullaryToStringTag opts
    then pure $ Clause [ConP (conNameOf con) [] []] (NormalB (emitStaticJsonString tagStr)) []
    else case con of
      ConNullary cn ->
        let body = case sumEncoding opts of
              ExternallyTagged -> emitStaticJsonString tagStr
              InternallyTagged tf _ ->
                let kBs = BS.unpack (escapeKeyBytes tf)
                    vBs = BS.unpack (escapeKeyBytes (T.pack tagStr))
                in emitStaticBytes (0x7B : kBs ++ [0x3A] ++ vBs ++ [0x7D])
              AdjacentlyTagged tf _ ->
                let kBs = BS.unpack (escapeKeyBytes tf)
                    vBs = BS.unpack (escapeKeyBytes (T.pack tagStr))
                in emitStaticBytes (0x7B : kBs ++ [0x3A] ++ vBs ++ [0x7D])
              TwoElemArray ->
                let vBs = BS.unpack (escapeKeyBytes (T.pack tagStr))
                in emitStaticBytes (0x5B : vBs ++ utf8Bytes ",null]")
              Untagged -> emitStaticBytes (utf8Bytes "null")
        in pure $ Clause [ConP cn [] []] (NormalB body) []

      ConRecord cn [(_, _)] | unwrapUnaryRecords opts -> do
        x <- newName "x"
        let body = wrapPayload opts tagStr (AppE (VarE 'toEncoding) (VarE x))
        pure $ Clause [ConP cn [] [VarP x]] (NormalB body) []

      ConRecord cn fields -> do
        xs <- mapM (\i -> newName ("x" ++ show i)) [0 .. length fields - 1]
        let paired = zip (map fst fields) xs
        body <- case sumEncoding opts of
          InternallyTagged tf _ ->
            genToRecordObjectExp opts (Just (T.unpack tf, tagStr)) paired
          _ -> do
            objE <- genToRecordObjectExp opts Nothing paired
            pure (wrapPayload opts tagStr objE)
        pure $ Clause [ConP cn [] (map VarP xs)] (NormalB body) []

      ConUnaryPos cn _ -> do
        x <- newName "x"
        let body = wrapPayload opts tagStr (AppE (VarE 'toEncoding) (VarE x))
        pure $ Clause [ConP cn [] [VarP x]] (NormalB body) []

      ConPositional cn tys -> do
        xs <- mapM (\i -> newName ("x" ++ show i)) [0 .. length tys - 1]
        let arrE = genToArrayExp xs
            body = wrapPayload opts tagStr arrE
        pure $ Clause [ConP cn [] (map VarP xs)] (NormalB body) []

wrapPayload :: Options -> String -> Exp -> Exp
wrapPayload opts tagStr payloadE = case sumEncoding opts of
  ExternallyTagged ->
    let kBs = BS.unpack (escapeKeyBytes (T.pack tagStr))
    in catEnc (catEnc (emitStaticBytes (0x7B : kBs ++ [0x3A])) payloadE)
              (AppE (VarE 'char7Encoding) (LitE (CharL '}')))
  InternallyTagged tf cf -> wrapTaggedPair tf cf tagStr payloadE
  AdjacentlyTagged tf cf -> wrapTaggedPair tf cf tagStr payloadE
  TwoElemArray ->
    let vBs = BS.unpack (escapeKeyBytes (T.pack tagStr))
    in catEnc (catEnc (emitStaticBytes (0x5B : vBs ++ [0x2C])) payloadE)
              (AppE (VarE 'char7Encoding) (LitE (CharL ']')))
  Untagged -> payloadE
  where
    wrapTaggedPair tf cf tStr payE =
      let tkBs = BS.unpack (escapeKeyBytes tf)
          tvBs = BS.unpack (escapeKeyBytes (T.pack tStr))
          ckBs = BS.unpack (escapeKeyBytes cf)
          pfx  = 0x7B : tkBs ++ [0x3A] ++ tvBs ++ [0x2C] ++ ckBs ++ [0x3A]
      in catEnc (catEnc (emitStaticBytes pfx) payE)
                (AppE (VarE 'char7Encoding) (LitE (CharL '}')))

tvName :: TyVarBndr flag -> Name
tvName (PlainTV n _)    = n
tvName (KindedTV n _ _) = n

-- | Fail at compile time if an 'InternallyTagged' sum has a record constructor
-- whose JSON field name collides with the tag field.
checkInternalTagCollisions :: Options -> [ConModel] -> Q ()
checkInternalTagCollisions opts cons =
  case sumEncoding opts of
    InternallyTagged tf _
      | length cons > 1 && not (all isNullaryCon cons && allNullaryToStringTag opts) ->
          let tagStr = T.unpack tf
              checkCon = \case
                ConRecord _ [_] | unwrapUnaryRecords opts -> pure ()
                ConRecord cn fields ->
                  case [orig | (orig, _) <- fields, fieldLabelModifier opts orig == tagStr] of
                    [] -> pure ()
                    (orig:_) ->
                      fail $
                        "talos TH deriver: InternallyTagged tag field "
                          ++ show tagStr
                          ++ " collides with record field "
                          ++ show orig
                          ++ " in constructor "
                          ++ nameBase cn
                _ -> pure ()
          in mapM_ checkCon cons
    _ -> pure ()

-- | Collect `(isRecordField, fieldType)` pairs from all constructors.
collectFieldTypes :: Options -> [ConModel] -> [(Bool, Type)]
collectFieldTypes opts = concatMap $ \case
  ConNullary _             -> []
  ConUnaryPos _ t          -> [(False, t)]
  ConPositional _ ts       -> [(False, t) | t <- ts]
  ConRecord _ [(_, t)]
    | unwrapUnaryRecords opts -> [(False, t)]
  ConRecord _ fields       -> [(True, t) | (_, t) <- fields]

-- | Extract the head type and argument spine of nested 'AppT'.
splitAppT :: Type -> (Type, [Type])
splitAppT = go []
  where
    go acc (AppT f x) = go (x : acc) f
    go acc (SigT t _) = go acc t
    go acc (ParensT t) = go acc t
    go acc t          = (t, acc)

-- | Collect free type variables and higher-kinded applications (`f a ...`)
-- mentioning any of `tyVarNames`.
-- Returns `(directRecordTypeAtoms, generalTypeAtoms)`.
collectPolymorphicUses :: [Name] -> [(Bool, Type)] -> ([Type], [Type])
collectPolymorphicUses tyVarNames fields =
  let (recTs, genTs) = foldr step ([], []) fields
  in (nubEq recTs, nubEq genTs)
  where
    step (isRec, ty) (rs, gs) =
      case splitAppT ty of
        (VarT v, []) | v `elem` tyVarNames ->
          if isRec then (VarT v : rs, gs) else (rs, VarT v : gs)
        (VarT f, args) | f `elem` tyVarNames ->
          let appTy = foldl AppT (VarT f) args
          in if isRec then (appTy : rs, gs) else (rs, appTy : gs)
        (ConT c, [inner]) | c == ''Maybe && isRec ->
          (rs, collectGeneral inner ++ gs)
        _ ->
          (rs, collectGeneral ty ++ gs)

    collectGeneral :: Type -> [Type]
    collectGeneral ty = case splitAppT ty of
      (VarT v, [])   | v `elem` tyVarNames -> [VarT v]
      (VarT f, args) | f `elem` tyVarNames -> [foldl AppT (VarT f) args]
      (_, args)                            -> concatMap collectGeneral args

    nubEq :: Eq a => [a] -> [a]
    nubEq []     = []
    nubEq (x:xs) = x : nubEq (filter (/= x) xs)

inferFromConstraints :: Options -> [Name] -> [ConModel] -> Cxt
inferFromConstraints opts tyVarNames cons =
  let (recTs, genTs) = collectPolymorphicUses tyVarNames (collectFieldTypes opts cons)
  in [AppT (ConT ''FromJsonField) t | t <- recTs]
       ++ [AppT (ConT ''FromJson) t | t <- genTs]

inferToConstraints :: Options -> [Name] -> [ConModel] -> Cxt
inferToConstraints opts tyVarNames cons =
  let (recTs, genTs) = collectPolymorphicUses tyVarNames (collectFieldTypes opts cons)
      allTs          = nubEq (recTs ++ genTs)
      fieldCxt       = if omitNothingFields opts
                         then [AppT (ConT ''ToJsonField) t | t <- recTs]
                         else []
  in [AppT (ConT ''ToJson) t | t <- allTs] ++ fieldCxt
  where
    nubEq []     = []
    nubEq (x:xs) = x : nubEq (filter (/= x) xs)
