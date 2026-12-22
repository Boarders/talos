{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Pure error types for the structural scan pass and the On-Demand decode pass.
-- Intentionally free of GHC primops and internal representations.
module Data.Talos.Error
  ( ScanError(..)
  , PathSegment(..)
  , JsonError(..)
  , prependPath
  , unwrapErrorPath
  , formatPath
  ) where

import Control.DeepSeq (NFData)
import Control.Exception (Exception(..))
import Data.Char (ord)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Numeric (showHex)

-- | Errors detected during structural scan indexing and UTF-8 validation.
data ScanError
  = UnclosedString
  | UnescapedControlChar
  | InvalidUtf8
  | EmptyInput
  | InputTooLarge
  deriving (Show, Eq, Generic, NFData)

instance Exception ScanError

-- | One step in a JSON error path breadcrumb (e.g. @$.statuses[42].user.screen_name@).
data PathSegment
  = PathKey !T.Text
  | PathIndex !Int
  deriving (Show, Eq, Generic, NFData)

-- | Errors produced by structural scan indexing or On-Demand / type-directed decoding.
data JsonError
  = ScanFailure !ScanError
  | UnexpectedEOF
  | ExpectedChar !Char !Int
  | ExpectedType !T.Text !Int
  | InvalidNumber !Int
  | InvalidBool !Int
  | InvalidNull !Int
  | InvalidString !Int
  | MissingField !T.Text
  | UnknownField !T.Text
  | DuplicateKey !T.Text !Int
  | IndexOutOfBounds !Int !Int
  | InvalidPointer !T.Text
  | TrailingTokens !Int
  | MaxDepthExceeded !Int
  | CustomError !T.Text
  | InPath ![PathSegment] !JsonError
  deriving (Show, Eq, Generic, NFData)

instance Exception JsonError where
  displayException err =
    let (segs, inner) = unwrapErrorPath err
    in if null segs
         then show inner
         else T.unpack (formatPath segs) ++ ": " ++ show inner

-- | Prepend a JSON path breadcrumb onto a 'JsonError' (coalescing nested 'InPath'
-- wrappers). Intentionally does not wrap 'MaxDepthExceeded' so hostile deeply
-- nested payloads fail in O(1) memory without building a long path list.
{-# NOINLINE prependPath #-}
prependPath :: PathSegment -> JsonError -> JsonError
prependPath _   e@(MaxDepthExceeded _) = e
prependPath seg (InPath segs inner)    = InPath (seg : segs) inner
prependPath seg inner                  = InPath [seg] inner

-- | Split any leading 'InPath' breadcrumbs from the underlying root 'JsonError'.
unwrapErrorPath :: JsonError -> ([PathSegment], JsonError)
unwrapErrorPath (InPath segs inner) =
  let (more, root) = unwrapErrorPath inner
  in (segs ++ more, root)
unwrapErrorPath err = ([], err)

-- | Render a list of 'PathSegment's in standard JSONPath notation, e.g.
-- @$.statuses[42].user.screen_name@ (quoting keys with spaces or punctuation as
-- @[\"a b\"]@).
formatPath :: [PathSegment] -> T.Text
formatPath [] = "$"
formatPath segs = "$" <> mconcat (map renderSeg segs)
  where
    renderSeg (PathIndex i) = "[" <> T.pack (show i) <> "]"
    renderSeg (PathKey k)
      | isSimpleIdent k = "." <> k
      | otherwise       = "[\"" <> escapeKey k <> "\"]"

    isSimpleIdent t = case T.uncons t of
      Nothing     -> False
      Just (c, r) -> isIdentStart c && T.all isIdentCont r

    isIdentStart c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'
    isIdentCont c  = isIdentStart c || (c >= '0' && c <= '9')

    escapeKey = T.concatMap $ \c -> case c of
      '"'  -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ | ord c < 0x20 ->
          let h = showHex (ord c) ""
          in "\\u00" <> T.pack (if length h == 1 then '0' : h else h)
        | otherwise -> T.singleton c
