{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Cold, zero-hot-path-cost diagnostic formatting for 'JsonError' values,
-- inspired by @mesabloo/diagnose@.
--
-- On the hot decoding path, 'JsonError' carries only raw byte offsets (zero
-- line/column counting). When a parse fails, call 'locateJsonError' to compute
-- structured 1-based @(line, column, spanLength)@ metadata — which plugs directly
-- into external diagnostic libraries like @diagnose@ — or call 'formatJsonError'
-- / 'formatJsonErrorWith' for built-in Unicode/ASCII box-drawing output with
-- optional ANSI colors and automatic windowing of minified single-line JSON.
--
-- === Plugging into @mesabloo/diagnose@
--
-- @
-- import qualified Error.Diagnose as D
--
-- toDiagnose :: FilePath -> ByteString -> JsonError -> D.Diagnostic Text
-- toDiagnose path bs err =
--   let loc = locateJsonError bs err
--       src = decodeUtf8Lenient bs
--       pos = case (errLine loc, errColumn loc) of
--               (Just l, Just c) -> D.Position (l, c) (l, c + errSpanLength loc) path
--               _                -> D.Position (1, 1) (1, 1) path
--       hints = maybe [] (pure . D.Hint) (errHint loc)
--       rep = D.Err (Just (errCode loc)) (errTitle loc) [(pos, D.This (errLabel loc))] hints
--   in D.addReport (D.addFile D.def path (T.unpack src)) rep
-- @
--
-- === Sample JSON used in examples below
--
-- >>> let broken = "{\"lodge\":{\"owls\":what}}"
module Data.Talos.Diagnostic
  ( ErrorLocation(..)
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

import Control.DeepSeq (NFData)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Talos.Error
  ( JsonError(..), PathSegment(..), ScanError(..), formatPath, unwrapErrorPath )
import Data.Talos.Internal.Buffer (PaddedBuffer, bufferToByteString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import GHC.Generics (Generic)

-- $setup
-- >>> :set -XOverloadedStrings -XTypeApplications
-- >>> import Data.Talos.Decode (decode)
-- >>> import Data.Talos.Diagnostic
-- >>> import Data.Talos.Value (JsonValue)
-- >>> import qualified Data.Text as T

-- | Structured, cold-computed location & metadata for a 'JsonError'.
-- Suitable for JSON APIs, LSP diagnostics, or feeding directly into @diagnose@.
data ErrorLocation = ErrorLocation
  { errByteOffset :: !(Maybe Int)
  , errLine       :: !(Maybe Int)     -- ^ 1-based line number
  , errColumn     :: !(Maybe Int)     -- ^ 1-based UTF-8 codepoint column
  , errSpanLength :: !Int             -- ^ visual token span length (>= 1)
  , errPath       :: ![PathSegment]   -- ^ JSON path breadcrumbs (e.g. @$.statuses[42].user@)
  , errCode       :: !T.Text          -- ^ stable diagnostic code (e.g. @"JSON004"@)
  , errTitle      :: !T.Text          -- ^ concise top-level error title
  , errLabel      :: !T.Text          -- ^ inline caret label
  , errHint       :: !(Maybe T.Text)  -- ^ optional actionable hint
  } deriving (Show, Eq, Generic)

instance NFData ErrorLocation

-- | Rendering options for 'formatJsonErrorWith'.
data FormatOptions = FormatOptions
  { fmtUseUnicode :: !Bool -- ^ Use Unicode box-drawing (@╭─│╰@) vs ASCII (@+-|@)
  , fmtUseColor   :: !Bool -- ^ Emit ANSI SGR color escape codes
  , fmtContextWin :: !Int  -- ^ Max characters shown per line (windows huge minified lines)
  } deriving (Show, Eq, Generic)

instance NFData FormatOptions

-- | Default formatter: Unicode box-drawing, plain text (no ANSI escapes), 80-char window.
defaultFormatOptions :: FormatOptions
defaultFormatOptions = FormatOptions
  { fmtUseUnicode = True
  , fmtUseColor   = False
  , fmtContextWin = 80
  }

-- | Terminal formatter: Unicode box-drawing with ANSI colors.
ansiFormatOptions :: FormatOptions
ansiFormatOptions = defaultFormatOptions { fmtUseColor = True }

-- | Plain ASCII formatter for log files or non-UTF-8 terminals.
asciiFormatOptions :: FormatOptions
asciiFormatOptions = defaultFormatOptions { fmtUseUnicode = False }

-- | Compute 1-based @(line, col)@, span length, code, and hint from the raw
-- input bytes and a 'JsonError'. Safe on arbitrary/invalid UTF-8 bytes.
--
-- >>> let Left err = decode @JsonValue broken
-- >>> let loc = locateJsonError broken err
-- >>> (errLine loc, errColumn loc, errCode loc)
-- (Just 1,Just 18,"JSON007")
locateJsonError :: BS.ByteString -> JsonError -> ErrorLocation
locateJsonError bs rawErr =
  let (pathSegs, err) = unwrapErrorPath rawErr
      (mOff, spanLen, code, title, label, hint) = describe err
      (mLine, mCol) = case mOff of
        Nothing  -> (Nothing, Nothing)
        Just off -> let (!l, !c) = byteOffsetToLineCol bs off in (Just l, Just c)
  in ErrorLocation
       { errByteOffset = mOff
       , errLine       = mLine
       , errColumn     = mCol
       , errSpanLength = max 1 spanLen
       , errPath       = pathSegs
       , errCode       = code
       , errTitle      = title
       , errLabel      = label
       , errHint       = hint
       }
  where
    describe :: JsonError -> (Maybe Int, Int, T.Text, T.Text, T.Text, Maybe T.Text)
    describe (ScanFailure s1) = case s1 of
      EmptyInput ->
        ( Just 0, 1, "JSON001", "Empty JSON input"
        , "no JSON value found", Just "Provide a JSON value such as {}, [], null, true, false, a number, or a string." )
      UnclosedString ->
        ( Just (max 0 (BS.length bs - 1)), 1, "JSON002", "Unclosed JSON string"
        , "reached end of input before closing '\"'", Just "Add a matching closing double-quote '\"' to terminate the string." )
      UnescapedControlChar ->
        ( findControlByte bs, 1, "JSON003", "Unescaped control character in string"
        , "raw byte < 0x20 is forbidden inside JSON strings"
        , Just "Escape control characters as \\n, \\r, \\t, or \\u00XX per RFC 8259." )
      InvalidUtf8 ->
        ( findInvalidUtf8 bs, 1, "JSON004", "Invalid UTF-8 byte sequence"
        , "input is not valid UTF-8", Just "RFC 8259 requires JSON text to be encoded in valid UTF-8." )
      InputTooLarge ->
        ( Nothing, 1, "JSON020", "JSON input exceeds maximum buffer size"
        , "input exceeds the ~4 GiB structural index address limit"
        , Just "Split large datasets into NDJSON lines and stream them via Data.Talos.Stream." )

    describe UnexpectedEOF =
      ( Just (BS.length bs), 1, "JSON005", "Unexpected end of input"
      , "expected more JSON tokens here", Just "Check for a missing closing '}', ']', or value." )

    describe (ExpectedChar c pos) =
      ( Just pos, 1, "JSON006", "Expected character '" <> T.singleton c <> "'"
      , "expected '" <> T.singleton c <> "' here"
      , Nothing )

    describe (ExpectedType ty pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON007", "Unexpected JSON value type"
      , "expected " <> ty, Nothing )

    describe (InvalidNumber pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON008", "Invalid JSON number"
      , "malformed or out-of-range number"
      , Just "RFC 8259 forbids leading zeros (e.g. 01), leading '+', trailing dots (1.), and non-finite values." )

    describe (InvalidBool pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON009", "Invalid JSON boolean"
      , "expected 'true' or 'false'", Nothing )

    describe (InvalidNull pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON010", "Invalid JSON null literal"
      , "expected 'null'", Nothing )

    describe (InvalidString pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON011", "Invalid JSON string escape"
      , "invalid escape sequence or unpaired UTF-16 surrogate"
      , Just "Valid escapes are \\\", \\\\, \\/, \\b, \\f, \\n, \\r, \\t, and \\uXXXX (surrogates must be paired)." )

    describe (MissingField fname) =
      ( Nothing, 1, "JSON012", "Missing required object field"
      , "field \"" <> fname <> "\" was not present in the JSON object", Nothing )

    describe (UnknownField fname) =
      ( Nothing, 1, "JSON013", "Unknown object field"
      , "unexpected field \"" <> fname <> "\" (rejectUnknownFields is enabled)", Nothing )

    describe (DuplicateKey k pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON014", "Duplicate object key \"" <> k <> "\""
      , "key \"" <> k <> "\" was already defined earlier in this object"
      , Just "Remove the duplicate key or disable rejectDuplicateKeys in Options." )

    describe (IndexOutOfBounds idx len) =
      ( Nothing, 1, "JSON015", "Array index out of bounds"
      , "requested index " <> T.pack (show idx) <> " in array of length " <> T.pack (show len)
      , Nothing )

    describe (InvalidPointer ptr) =
      ( Nothing, 1, "JSON016", "Invalid RFC 6901 JSON Pointer"
      , ptr, Just "Pointers must be \"\" or start with '/'; escape '~' as '~0' and '/' as '~1'." )

    describe (TrailingTokens pos) =
      ( Just pos, tokenSpanAt bs pos, "JSON017", "Trailing tokens after root JSON value"
      , "unexpected extra token here"
      , Just "For newline-delimited JSON streams, use decodeMany or feedNdjsonChunk." )

    describe (MaxDepthExceeded lim) =
      ( Nothing, 1, "JSON018", "Maximum nesting depth exceeded"
      , "container nesting exceeded limit of " <> T.pack (show lim)
      , Just "Use decodeWithMaxDepth / runDecoderWithMaxDepth if deeper nesting is legitimately required." )

    describe (CustomError msg) =
      ( Nothing, 1, "JSON019", "JSON decoding error", msg, Nothing )

    describe (InPath _ inner) = describe inner

-- | Like 'locateJsonError', accepting a 'PaddedBuffer'.
locateJsonErrorPadded :: PaddedBuffer -> JsonError -> ErrorLocation
locateJsonErrorPadded pb = locateJsonError (bufferToByteString pb)

-- | Pretty-print a 'JsonError' with 'defaultFormatOptions' and label @"<input>"@.
--
-- >>> let Left err = decode @JsonValue broken
-- >>> T.isInfixOf "$.lodge.owls" (formatJsonError broken err)
-- True
formatJsonError :: BS.ByteString -> JsonError -> T.Text
formatJsonError = formatJsonErrorWith defaultFormatOptions "<input>"

-- | Like 'formatJsonError', accepting a 'PaddedBuffer'.
formatJsonErrorPadded :: PaddedBuffer -> JsonError -> T.Text
formatJsonErrorPadded pb = formatJsonError (bufferToByteString pb)

-- | Like 'formatJsonErrorWith', accepting a 'PaddedBuffer'.
formatJsonErrorWithPadded :: FormatOptions -> FilePath -> PaddedBuffer -> JsonError -> T.Text
formatJsonErrorWithPadded opts srcName pb =
  formatJsonErrorWith opts srcName (bufferToByteString pb)

-- | Render a @diagnose@-style multi-line error report with source line,
-- caret underline, and optional hint. Automatically windows long minified lines.
--
-- >>> let Left err = decode @JsonValue broken
-- >>> T.isInfixOf "critique.json:1:18" (formatJsonErrorWith asciiFormatOptions "critique.json" broken err)
-- True
formatJsonErrorWith :: FormatOptions -> FilePath -> BS.ByteString -> JsonError -> T.Text
formatJsonErrorWith opts srcName bs err =
  let loc = locateJsonError bs err
      cRed    t = if fmtUseColor opts then "\ESC[1;31m" <> t <> "\ESC[0m" else t
      cCyan   t = if fmtUseColor opts then "\ESC[36m"   <> t <> "\ESC[0m" else t
      cYellow t = if fmtUseColor opts then "\ESC[33m"   <> t <> "\ESC[0m" else t
      cBold   t = if fmtUseColor opts then "\ESC[1m"    <> t <> "\ESC[0m" else t

      (boxTop, boxPipe, boxBot, caretCh) =
        if fmtUseUnicode opts
          then ("╭──▶ ", "│", "╰── ", "▲")
          else ("+--> ", "|", "+-- ", "^")

      pathSuffix = if null (errPath loc) then "" else " at " <> cCyan (formatPath (errPath loc))
      header = cRed ("[error " <> errCode loc <> "]") <> ": " <> cBold (errTitle loc) <> pathSuffix
  in case (errByteOffset loc, errLine loc, errColumn loc) of
       (Just off, Just lineNo, Just colNo) ->
         let lineNumTxt = T.pack (show lineNo)
             gutterW    = max 2 (T.length lineNumTxt)
             padGutter  = T.replicate gutterW " "
             numGutter  = T.justifyRight gutterW ' ' lineNumTxt
             rawLine    = extractLine bs off
             (displayLine, caretCol) = windowLine (fmtContextWin opts) rawLine (colNo - 1)
             maxSpan    = max 1 (min (errSpanLength loc) (max 1 (T.length displayLine - caretCol)))
             carets     = if maxSpan <= 1
                            then caretCh
                            else T.replicate maxSpan "^"
             locHeader  = padGutter <> " " <> cCyan boxTop
                            <> T.pack srcName <> ":" <> lineNumTxt <> ":" <> T.pack (show colNo)
                            <> " (byte " <> T.pack (show off) <> ")"
             emptyBar   = padGutter <> " " <> cCyan boxPipe
             codeBar    = cCyan numGutter <> " " <> cCyan boxPipe <> " " <> displayLine
             caretBar   = padGutter <> " " <> cCyan boxPipe <> " "
                            <> T.replicate caretCol " " <> cRed carets <> " " <> cRed (errLabel loc)
             hintLines  = case errHint loc of
               Nothing -> []
               Just h  ->
                 [ emptyBar
                 , padGutter <> " " <> cCyan boxBot <> cYellow "hint: " <> h
                 ]
         in T.intercalate "\n" ([header, locHeader, emptyBar, codeBar, caretBar] ++ hintLines)

       _ ->
         let body = "  " <> errLabel loc
             hintLines = case errHint loc of
               Nothing -> []
               Just h  -> ["  " <> cYellow "hint: " <> h]
         in T.intercalate "\n" (header : body : hintLines)

--------------------------------------------------------------------------------
-- Cold byte-offset helpers
--------------------------------------------------------------------------------

decodeUtf8Lenient :: BS.ByteString -> T.Text
decodeUtf8Lenient = TE.decodeUtf8With (\_ _ -> Just '\xFFFD')

byteOffsetToLineCol :: BS.ByteString -> Int -> (Int, Int)
byteOffsetToLineCol bs rawOff =
  let !off    = max 0 (min (BS.length bs) rawOff)
      !prefix = BS.take off bs
      !nLines = BS.count 0x0A prefix + 1
      !lineStart = case BS.elemIndexEnd 0x0A prefix of
        Nothing -> 0
        Just nl -> nl + 1
      !colTxt = decodeUtf8Lenient (BS.drop lineStart prefix)
  in (nLines, T.length colTxt + 1)

extractLine :: BS.ByteString -> Int -> T.Text
extractLine bs rawOff =
  let !len = BS.length bs
      !off = max 0 (min len rawOff)
      !start = case BS.elemIndexEnd 0x0A (BS.take off bs) of
        Nothing -> 0
        Just nl -> nl + 1
      !afterStart = BS.drop start bs
      !endRel = case BS.elemIndex 0x0A afterStart of
        Nothing -> BS.length afterStart
        Just nl -> nl
      !rawLine = BS.take endRel afterStart
      !trimmedCR = if not (BS.null rawLine) && BS.last rawLine == 0x0D
                     then BS.init rawLine
                     else rawLine
  in decodeUtf8Lenient trimmedCR

-- | Clip very long lines (e.g. minified JSON) to a readable window around @col0@.
windowLine :: Int -> T.Text -> Int -> (T.Text, Int)
windowLine rawMaxW line col0
  | T.length line <= maxW = (line, max 0 col0)
  | otherwise =
      let !half   = max 4 (maxW `div` 2)
          !start  = max 0 (col0 - half)
          !hasL   = start > 0
          !avail  = maxW - (if hasL then 1 else 0)
          !slice  = T.take avail (T.drop start line)
          !hasR   = start + T.length slice < T.length line
          !finalS = (if hasL then "…" else "")
                    <> (if hasR && T.length slice > 1 then T.init slice <> "…" else slice)
          !newCol = (col0 - start) + (if hasL then 1 else 0)
      in (finalS, max 0 newCol)
  where
    !maxW = max 8 rawMaxW

tokenSpanAt :: BS.ByteString -> Int -> Int
tokenSpanAt bs rawOff
  | rawOff < 0 || rawOff >= BS.length bs = 1
  | otherwise =
      let !rest = BS.drop rawOff bs
          !tok  = BS.takeWhile (\b -> not (isDelim b)) rest
      in max 1 (min 32 (T.length (decodeUtf8Lenient tok)))
  where
    isDelim :: Word8 -> Bool
    isDelim b =
      b == 0x20     -- ' '  (ASCII space)
        || b == 0x09 -- '\t' (horizontal tab)
        || b == 0x0A -- '\n' (line feed)
        || b == 0x0D -- '\r' (carriage return)
        || b == 0x2C -- ','
        || b == 0x5D -- ']'
        || b == 0x7D -- '}'
        || b == 0x3A -- ':'

-- | Locate the first unescaped control byte (< 0x20, including literal \\n/\\r/\\t)
-- occurring inside a JSON string, falling back to any non-whitespace control byte.
findControlByte :: BS.ByteString -> Maybe Int
findControlByte bs = go 0 False False
  where
    !n = BS.length bs
    -- Outside JSON strings, '\t' (0x09), '\n' (0x0A), and '\r' (0x0D) are legal
    -- RFC 8259 whitespace; any other byte < 0x20 is always an illegal control char.
    isNonWsControl :: Word8 -> Bool
    isNonWsControl b =
      b < 0x20 && b /= 0x09 && b /= 0x0A && b /= 0x0D

    go !i !inStr !esc
      | i >= n    = BS.findIndex isNonWsControl bs
      | otherwise =
          let !b = BS.index bs i
          in if inStr
               then if esc
                 then go (i + 1) True False
                 else if b == 0x5C -- '\\' (backslash escape introducer)
                   then go (i + 1) True True
                   else if b == 0x22 -- '"' (closing string quote)
                     then go (i + 1) False False
                     else if b < 0x20 -- any unescaped ASCII control byte (0x00..0x1F)
                       then Just i
                       else go (i + 1) True False
               else if b == 0x22 -- '"' (opening string quote)
                 then go (i + 1) True False
                 else go (i + 1) False False

-- | Cold RFC 3629 UTF-8 byte validator returning the byte offset of the first
-- malformed byte sequence (used to pinpoint 'InvalidUtf8' errors).
findInvalidUtf8 :: BS.ByteString -> Maybe Int
findInvalidUtf8 bs = go 0
  where
    !n = BS.length bs
    isCont b = (b .&. 0xC0) == 0x80

    go !i
      | i >= n = Nothing
      | otherwise =
          let !b0 = BS.index bs i
          in if b0 < 0x80
               then go (i + 1)
               else if b0 >= 0xC2 && b0 <= 0xDF then
                 if i + 1 < n && isCont (BS.index bs (i + 1))
                   then go (i + 2)
                   else Just i
               else if b0 >= 0xE0 && b0 <= 0xEF then
                 if i + 2 < n then
                   let !b1 = BS.index bs (i + 1)
                       !b2 = BS.index bs (i + 2)
                       !ok1 = case b0 of
                         0xE0 -> b1 >= 0xA0 && b1 <= 0xBF
                         0xED -> b1 >= 0x80 && b1 <= 0x9F
                         _    -> isCont b1
                   in if ok1 && isCont b2 then go (i + 3) else Just i
                 else Just i
               else if b0 >= 0xF0 && b0 <= 0xF4 then
                 if i + 3 < n then
                   let !b1 = BS.index bs (i + 1)
                       !b2 = BS.index bs (i + 2)
                       !b3 = BS.index bs (i + 3)
                       !ok1 = case b0 of
                         0xF0 -> b1 >= 0x90 && b1 <= 0xBF
                         0xF4 -> b1 >= 0x80 && b1 <= 0x8F
                         _    -> isCont b1
                   in if ok1 && isCont b2 && isCont b3 then go (i + 4) else Just i
                 else Just i
               else Just i
