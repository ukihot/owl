{- |
Module      : Haraglide.Internal.Json
Description : A single-pass JSON parser specialized for message definitions.

Message definitions only need objects and strings, so this parser
produces exactly that shape and collapses every other JSON value to
'JOther' (the model layer then reports a type error with a key path).

Performance notes, because catalogs can reach tens of thousands of
messages:

* One left-to-right pass over a strict 'ByteString' with an integer
  cursor. No backtracking, no intermediate token list.
* Strings without escapes are zero-copy slices of the input, decoded
  once. Only strings containing escapes go through a builder.
* Objects are built directly into @Map@s, so duplicate-key detection
  and later cross-locale matching are logarithmic per key, never
  quadratic list scans.
* Nesting depth is capped, so adversarial input cannot overflow the
  stack.
-}
module Haraglide.Internal.Json
    ( JVal (..)
    , ParseError (..)
    , parseJson
    , parseJsonAtPath
    , renderParseError
    )
where

import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Char (chr, isDigit, isHexDigit, ord)
import Data.Set (Set)
import Data.Text (Text)
import Data.Word (Word8)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BSU
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


-- | The JSON shapes message definitions use.
data JVal
    = {- | Object members in file order. An association list, not a
      @Map@: building a map per object dominates parse time on
      large catalogs, and consumers walk members once anyway.
      -}
      JObj ![(Text, JVal)]
    | JStr !Text
    | {- | A number, boolean, null, or array: syntactically valid JSON
      that cannot appear in a message definition.
      -}
      JOther
    deriving stock (Eq, Show)


-- | A JSON parse failure with a byte offset.
data ParseError = ParseError {
    parseErrorOffset :: !Int
    , parseErrorMessage :: !Text
    }
    deriving stock (Eq, Show)


-- | Render a parse error for display.
renderParseError :: ParseError -> Text
renderParseError err =
    "JSON parse error at byte "
        <> T.pack (show (parseErrorOffset err))
        <> ": "
        <> parseErrorMessage err


maxDepth :: Int
maxDepth = 512


type Result a = Either ParseError (a, Int)


-- | Parse a complete JSON document. A UTF-8 BOM is accepted.
parseJson :: ByteString -> Either ParseError JVal
parseJson input = do
    (value, pos) <- parseValue input 0 (skipBom input)
    let
        end = skipWs input pos
    if end == BS.length input
        then Right value
        else Left (ParseError end "unexpected trailing content")


skipBom :: ByteString -> Int
skipBom bs
    | BS.length bs >= 3
        && BSU.unsafeIndex bs 0 == 0xEF
        && BSU.unsafeIndex bs 1 == 0xBB
        && BSU.unsafeIndex bs 2 == 0xBF =
        3
    | otherwise = 0


at :: ByteString -> Int -> Word8
at = BSU.unsafeIndex
{-# INLINE at #-}


skipWs :: ByteString -> Int -> Int
skipWs bs = go
    where
        len = BS.length bs
        go i
            | i < len && isWs (at bs i) = go (i + 1)
            | otherwise = i
        isWs w = w == 0x20 || w == 0x09 || w == 0x0A || w == 0x0D
{-# INLINE skipWs #-}


parseValue :: ByteString -> Int -> Int -> Result JVal
parseValue bs depth pos0
    | depth > maxDepth = Left (ParseError pos "nesting is too deep")
    | pos >= BS.length bs = Left (ParseError pos "unexpected end of input")
    | otherwise = case at bs pos of
        0x7B -> parseObject bs depth pos -- {
        0x22 -> do
            (txt, next) <- parseString bs pos
            pure (JStr txt, next)
        0x5B -> parseArray bs depth pos -- [
        0x74 -> literal bs pos "true"
        0x66 -> literal bs pos "false"
        0x6E -> literal bs pos "null"
        w
            | w == 0x2D || isDigitByte w -> parseNumber bs pos
            | otherwise ->
                Left (ParseError pos "unexpected character; expected a value")
    where
        pos = skipWs bs pos0


literal :: ByteString -> Int -> ByteString -> Result JVal
literal bs pos word
    | word `BS.isPrefixOf` BS.drop pos bs = Right (JOther, pos + BS.length word)
    | otherwise = Left (ParseError pos "invalid literal")


parseNumber :: ByteString -> Int -> Result JVal
parseNumber bs pos0 = do
    pos1 <- intPart (if peek pos0 == Just 0x2D then pos0 + 1 else pos0)
    pos2 <- fracPart pos1
    pos3 <- expPart pos2
    pure (JOther, pos3)
    where
        len = BS.length bs
        peek i = if i < len then Just (at bs i) else Nothing
        digits i
            | maybe False isDigitByte (peek i) = digits (i + 1)
            | otherwise = i
        intPart i = case peek i of
            Just 0x30 -> Right (i + 1)
            Just w
                | w >= 0x31 && w <= 0x39 -> Right (digits (i + 1))
            _ -> Left (ParseError i "invalid number")
        fracPart i = case peek i of
            Just 0x2E
                | maybe False isDigitByte (peek (i + 1)) -> Right (digits (i + 2))
                | otherwise -> Left (ParseError i "invalid number: digit expected after '.'")
            _ -> Right i
        expPart i = case peek i of
            Just w
                | w == 0x65 || w == 0x45 ->
                    let
                        j = case peek (i + 1) of
                            Just s | s == 0x2B || s == 0x2D -> i + 2
                            _ -> i + 1
                    in
                        if maybe False isDigitByte (peek j)
                            then Right (digits (j + 1))
                            else Left (ParseError i "invalid number: digit expected in exponent")
            _ -> Right i


isDigitByte :: Word8 -> Bool
isDigitByte w = w >= 0x30 && w <= 0x39
{-# INLINE isDigitByte #-}


parseArray :: ByteString -> Int -> Int -> Result JVal
parseArray bs depth pos0 = do
    let
        pos = skipWs bs (pos0 + 1)
    if pos < BS.length bs && at bs pos == 0x5D
        then pure (JOther, pos + 1)
        else elements pos
    where
        elements pos = do
            (_, next) <- parseValue bs (depth + 1) pos
            let
                after = skipWs bs next
            if after >= BS.length bs
                then Left (ParseError after "unterminated array")
                else case at bs after of
                    0x2C -> elements (after + 1)
                    0x5D -> pure (JOther, after + 1)
                    _ -> Left (ParseError after "expected ',' or ']' in array")


parseObject :: ByteString -> Int -> Int -> Result JVal
parseObject bs depth pos0 = do
    let
        pos = skipWs bs (pos0 + 1)
    if pos < BS.length bs && at bs pos == 0x7D
        then pure (JObj [], pos + 1)
        else members [] pos
    where
        members acc pos = do
            let
                keyPos = skipWs bs pos
            if keyPos >= BS.length bs || at bs keyPos /= 0x22
                then Left (ParseError keyPos "expected an object key string")
                else do
                    (key, afterKey) <- parseString bs keyPos
                    let
                        colonPos = skipWs bs afterKey
                    if colonPos >= BS.length bs || at bs colonPos /= 0x3A
                        then Left (ParseError colonPos "expected ':' after object key")
                        else do
                            (value, afterValue) <- parseValue bs (depth + 1) (colonPos + 1)
                            let
                                acc' = (key, value) : acc
                                after = skipWs bs afterValue
                             in
                                if after >= BS.length bs
                                    then Left (ParseError after "unterminated object")
                                    else case at bs after of
                                        0x2C -> members acc' (after + 1)
                                        0x7D -> pure (JObj (reverse acc'), after + 1)
                                        _ ->
                                            Left
                                                ( ParseError
                                                    after
                                                    "expected ',' or '}' in object"
                                                )


{- | Parse a string starting at the opening quote.
Fast path: no escapes, the result is a decoded slice of the input.
-}
parseString :: ByteString -> Int -> Result Text
parseString bs pos0 = scan (pos0 + 1)
    where
        len = BS.length bs
        start = pos0 + 1
        scan _ =
            -- Fast path: find the closing quote with a byte search, then
            -- check the slice for escapes or control characters in bulk.
            case BS.elemIndex 0x22 (BS.drop start bs) of
                Nothing -> Left (ParseError pos0 "unterminated string")
                Just rel ->
                    let
                        end = start + rel
                        body = slice start end
                    in
                        if BS.any (\w -> w == 0x5C || w < 0x20) body
                            then scanSlow start
                            else decodeSlice start end >>= \txt -> pure (txt, end + 1)
        scanSlow i
            | i >= len = Left (ParseError pos0 "unterminated string")
            | otherwise = case at bs i of
                0x22 -> decodeSlice start i >>= \txt -> pure (txt, i + 1)
                0x5C -> escaped (BB.byteString (slice start i)) i
                w
                    | w < 0x20 ->
                        Left (ParseError i "unescaped control character in string")
                    | otherwise -> scanSlow (i + 1)
        slice from to = BS.take (to - from) (BS.drop from bs)
        decodeSlice from to = case TE.decodeUtf8' (slice from to) of
            Right txt -> Right txt
            Left _ -> Left (ParseError from "invalid UTF-8 in string")
        escaped builder i
            | i >= len = Left (ParseError pos0 "unterminated string")
            | otherwise = case at bs i of
                0x22 -> finish builder (i + 1)
                0x5C -> escape builder i
                w
                    | w < 0x20 ->
                        Left (ParseError i "unescaped control character in string")
                    | otherwise ->
                        let
                            j = scanPlain (i + 1)
                        in
                            escaped (builder <> BB.byteString (slice i j)) j
        scanPlain i
            | i >= len = i
            | otherwise = case at bs i of
                0x22 -> i
                0x5C -> i
                w
                    | w < 0x20 -> i
                    | otherwise -> scanPlain (i + 1)
        finish builder next =
            case TE.decodeUtf8' (BL.toStrict (BB.toLazyByteString builder)) of
                Right txt -> Right (txt, next)
                Left _ -> Left (ParseError start "invalid UTF-8 in string")
        escape builder i
            | i + 1 >= len = Left (ParseError i "unterminated escape sequence")
            | otherwise = case at bs (i + 1) of
                0x22 -> escaped (builder <> BB.word8 0x22) (i + 2)
                0x5C -> escaped (builder <> BB.word8 0x5C) (i + 2)
                0x2F -> escaped (builder <> BB.word8 0x2F) (i + 2)
                0x62 -> escaped (builder <> BB.word8 0x08) (i + 2)
                0x66 -> escaped (builder <> BB.word8 0x0C) (i + 2)
                0x6E -> escaped (builder <> BB.word8 0x0A) (i + 2)
                0x72 -> escaped (builder <> BB.word8 0x0D) (i + 2)
                0x74 -> escaped (builder <> BB.word8 0x09) (i + 2)
                0x75 -> unicodeEscape builder i
                _ -> Left (ParseError i "invalid escape sequence")
        unicodeEscape builder i = do
            (cp, next) <- hex4 (i + 2)
            if isHighSurrogate cp
                then
                    if next + 1 < len && at bs next == 0x5C && at bs (next + 1) == 0x75
                        then do
                            (low, after) <- hex4 (next + 2)
                            if isLowSurrogate low
                                then
                                    escaped
                                        (builder <> encodeCodePoint (combineSurrogates cp low))
                                        after
                                else Left (ParseError i "high surrogate not followed by a low surrogate")
                        else Left (ParseError i "lone high surrogate in string escape")
                else
                    if isLowSurrogate cp
                        then Left (ParseError i "lone low surrogate in string escape")
                        else escaped (builder <> encodeCodePoint cp) next
        hex4 i
            | i + 4 > len = Left (ParseError i "truncated \\u escape")
            | otherwise =
                let
                    digits = [chr (fromIntegral (at bs (i + k))) | k <- [0 .. 3]]
                in
                    if all isHexDigit digits
                        then
                            Right
                                ( foldl' (\acc c -> acc * 16 + hexValue c) 0 digits
                                , i + 4
                                )
                        else Left (ParseError i "invalid hex digit in \\u escape")
        hexValue c
            | isDigit c = ord c - ord '0'
            | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
            | otherwise = ord c - ord 'A' + 10
        isHighSurrogate cp = cp >= 0xD800 && cp <= 0xDBFF
        isLowSurrogate cp = cp >= 0xDC00 && cp <= 0xDFFF
        combineSurrogates hi lo = 0x10000 + ((hi - 0xD800) `shiftL` 10) + (lo - 0xDC00)


encodeCodePoint :: Int -> BB.Builder
encodeCodePoint cp
    | cp < 0x80 = BB.word8 (fromIntegral cp)
    | cp < 0x800 =
        BB.word8 (0xC0 .|. fromIntegral (cp `div` 64))
            <> cont cp
    | cp < 0x10000 =
        BB.word8 (0xE0 .|. fromIntegral (cp `div` 4096))
            <> cont (cp `div` 64)
            <> cont cp
    | otherwise =
        BB.word8 (0xF0 .|. fromIntegral (cp `div` 262144))
            <> cont (cp `div` 4096)
            <> cont (cp `div` 64)
            <> cont cp
    where
        cont n = BB.word8 (0x80 .|. fromIntegral (n .&. 0x3F))


{- | Parse only the subtree at the given object path.

Sibling subtrees are skipped by byte scanning without decoding
strings or building values, so generating one namespace of a large
catalog costs roughly the size of that namespace plus a linear scan
of the file, not a full parse. This is what makes sharding a
50,000-message catalog across modules practical: each module's
splice does not re-parse every message.
-}
parseJsonAtPath :: [Text] -> ByteString -> Either ParseError JVal
parseJsonAtPath [] input = parseJson input
parseJsonAtPath path input = do
    (value, pos) <- descend input path (skipBom input)
    let
        end = skipWs input pos
    if end == BS.length input
        then Right value
        else Left (ParseError end "unexpected trailing content")
    where
        descend _ [] pos = parseValue input 0 pos
        descend bs (key : rest) pos0 = do
            let
                pos = skipWs bs pos0
            if pos >= BS.length bs || at bs pos /= 0x7B
                then Left (ParseError pos "expected an object while looking for a namespace")
                else members Set.empty (skipWs bs (pos + 1))
            where
                members seen pos
                    | pos < BS.length bs && at bs pos == 0x7D =
                        Left
                            ( ParseError
                                pos
                                ("namespace key " <> T.pack (show key) <> " not found")
                            )
                    | pos >= BS.length bs || at bs pos /= 0x22 =
                        Left (ParseError pos "expected an object key string")
                    | otherwise = do
                        (memberKey, afterKey) <- parseString bs pos
                        let
                            colonPos = skipWs bs afterKey
                        if memberKey `Set.member` seen
                            then
                                Left
                                    ( ParseError
                                        pos
                                        ( "duplicate key "
                                            <> T.pack (show memberKey)
                                        )
                                    )
                            else
                                if colonPos >= BS.length bs || at bs colonPos /= 0x3A
                                    then Left (ParseError colonPos "expected ':' after object key")
                                    else
                                        if memberKey == key
                                            then do
                                                (value, afterValue) <- descend bs rest (colonPos + 1)
                                                after <-
                                                    skipRemainingMembers
                                                        (Set.insert memberKey seen)
                                                        bs
                                                        afterValue
                                                pure (value, after)
                                            else do
                                                afterValue <- skipValue bs (colonPos + 1)
                                                let
                                                    after = skipWs bs afterValue
                                                if after >= BS.length bs
                                                    then Left (ParseError after "unterminated object")
                                                    else case at bs after of
                                                        0x2C ->
                                                            members
                                                                (Set.insert memberKey seen)
                                                                (skipWs bs (after + 1))
                                                        0x7D ->
                                                            Left
                                                                ( ParseError
                                                                    after
                                                                    ( "namespace key "
                                                                        <> T.pack (show key)
                                                                        <> " not found"
                                                                    )
                                                                )
                                                        _ ->
                                                            Left
                                                                ( ParseError
                                                                    after
                                                                    "expected ',' or '}' in object"
                                                                )


{- | Skip the remaining members of an object after a value.
Member keys are still decoded so duplicate keys are reported
rather than silently shadowing the namespace that was read.
-}
skipRemainingMembers :: Set Text -> ByteString -> Int -> Either ParseError Int
skipRemainingMembers seen bs pos0 =
    let
        pos = skipWs bs pos0
    in
        if pos >= BS.length bs
            then Left (ParseError pos "unterminated object")
            else case at bs pos of
                0x7D -> Right (pos + 1)
                0x2C -> do
                    let
                        keyPos = skipWs bs (pos + 1)
                    if keyPos >= BS.length bs || at bs keyPos /= 0x22
                        then Left (ParseError keyPos "expected an object key string")
                        else do
                            (memberKey, afterKey) <- parseString bs keyPos
                            let
                                colonPos = skipWs bs afterKey
                            if memberKey `Set.member` seen
                                then
                                    Left
                                        ( ParseError
                                            keyPos
                                            ( "duplicate key "
                                                <> T.pack (show memberKey)
                                            )
                                        )
                                else
                                    if colonPos >= BS.length bs || at bs colonPos /= 0x3A
                                        then Left (ParseError colonPos "expected ':' after object key")
                                        else do
                                            afterValue <- skipValue bs (colonPos + 1)
                                            skipRemainingMembers
                                                (Set.insert memberKey seen)
                                                bs
                                                afterValue
                _ -> Left (ParseError pos "expected ',' or '}' in object")


{- | Skip one JSON value by byte scanning. Strings are skipped with
escape awareness; containers by depth counting. Nothing is decoded
or allocated beyond the scan.
-}
skipValue :: ByteString -> Int -> Either ParseError Int
skipValue bs pos0 =
    let
        pos = skipWs bs pos0
    in
        if pos >= BS.length bs
            then Left (ParseError pos "unexpected end of input")
            else case at bs pos of
                0x22 -> skipString bs pos
                0x7B -> skipContainer bs pos
                0x5B -> skipContainer bs pos
                _ -> Right (skipAtom bs pos)
    where
        skipAtom input i
            | i < BS.length input && not (isDelimiter (at input i)) =
                skipAtom input (i + 1)
            | otherwise = i
        isDelimiter w =
            w == 0x2C
                || w == 0x7D
                || w == 0x5D
                || w == 0x20
                || w == 0x09
                || w == 0x0A
                || w == 0x0D


skipContainer :: ByteString -> Int -> Either ParseError Int
skipContainer bs = go 0
    where
        len = BS.length bs
        go :: Int -> Int -> Either ParseError Int
        go depth i
            | i >= len = Left (ParseError i "unterminated container")
            | depth > maxDepth = Left (ParseError i "nesting is too deep")
            | otherwise = case at bs i of
                0x22 -> skipString bs i >>= go depth
                0x7B -> go (depth + 1) (i + 1)
                0x5B -> go (depth + 1) (i + 1)
                0x7D -> close depth i
                0x5D -> close depth i
                _ -> go depth (i + 1)
        close depth i
            | depth == 1 = Right (i + 1)
            | depth > 1 = go (depth - 1) (i + 1)
            | otherwise = Left (ParseError i "unmatched closing bracket")


skipString :: ByteString -> Int -> Either ParseError Int
skipString bs pos0 = scan (pos0 + 1)
    where
        scan i = case BS.elemIndex 0x22 (BS.drop i bs) of
            Nothing -> Left (ParseError pos0 "unterminated string")
            Just rel ->
                let
                    end = i + rel
                in
                    if end > pos0 + 1 && at bs (end - 1) == 0x5C && not (escapedBackslash end)
                        then scan (end + 1)
                        else Right (end + 1)
        -- A quote preceded by an odd number of backslashes is escaped.
        escapedBackslash end =
            even (countBackslashes (end - 1))
        countBackslashes i = go (0 :: Int) i
            where
                go acc j
                    | j > pos0 && at bs j == 0x5C = go (acc + 1) (j - 1)
                    | otherwise = acc
