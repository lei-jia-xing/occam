-- | Pure byte-scanning primitives shared by the SQL lexer.
module Occam.Frontend.Lexer.Scan.Internal (
    blocksLeadingDot,
    decodeUtf8Char,
    isAsciiAlpha,
    isAsciiBinDigit,
    isAsciiDigit,
    isAsciiHexDigit,
    isAsciiIdentCont,
    isAsciiIdentContNoDollar,
    isAsciiIdentStart,
    isAsciiWhitespace,
    isDollarTagStart,
    isParamIdentCont,
    isSysVarCont,
    isUserVarCont,
    isUserVarStart,
    isUtf8IdentCont,
    isUtf8IdentStart,
    scanDelimited,
    scanDigits,
    scanDollarTagCont,
    scanLineComment,
    scanNestedBlockComment,
    scanNumber,
    scanNumberExponent,
    scanNumberFraction,
    scanSimpleBlockComment,
    scanWhile,
    scanWordCont,
    utf8CharLen,
) where

import Data.Bits (unsafeShiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BSU
import Data.Char (chr, isAlpha, isAlphaNum)
import Data.Word (Word8)
import Occam.Frontend.Lexer.Keyword (Keyword (..))
import Occam.Frontend.Lexer.Token (LiteralKind (..), Token (..), WordToken (..))
import Occam.Parser.Dialect (NumericLexing (..))
import Occam.Parser.Types (SQLDialect (..))

{-# INLINE isAsciiWhitespace #-}
isAsciiWhitespace :: Word8 -> Bool
isAsciiWhitespace b = b == 32 || b == 9 || b == 10 || b == 13 || b == 12

{-# INLINE isAsciiDigit #-}
isAsciiDigit :: Word8 -> Bool
isAsciiDigit b = b >= 48 && b <= 57

{-# INLINE isAsciiHexDigit #-}
isAsciiHexDigit :: Word8 -> Bool
isAsciiHexDigit b =
    (b >= 48 && b <= 57) || (b >= 65 && b <= 70) || (b >= 97 && b <= 102)

{-# INLINE isAsciiBinDigit #-}
isAsciiBinDigit :: Word8 -> Bool
isAsciiBinDigit b = b == 48 || b == 49

{-# INLINE isAsciiAlpha #-}
isAsciiAlpha :: Word8 -> Bool
isAsciiAlpha b = (b >= 65 && b <= 90) || (b >= 97 && b <= 122)

{-# INLINE isAsciiIdentStart #-}
isAsciiIdentStart :: Word8 -> Bool
isAsciiIdentStart b = isAsciiAlpha b || b == 95

{-# INLINE isAsciiIdentContNoDollar #-}
isAsciiIdentContNoDollar :: Word8 -> Bool
isAsciiIdentContNoDollar b = isAsciiIdentStart b || isAsciiDigit b

{-# INLINE isAsciiIdentCont #-}
isAsciiIdentCont :: Word8 -> Bool
isAsciiIdentCont b = isAsciiIdentContNoDollar b || b == 36

{-# INLINE isParamIdentCont #-}
isParamIdentCont :: Word8 -> Bool
isParamIdentCont = isAsciiIdentContNoDollar

{-# INLINE isUserVarStart #-}
isUserVarStart :: Word8 -> Bool
isUserVarStart b = isAsciiAlpha b || isAsciiDigit b || b == 95 || b == 36

{-# INLINE isUserVarCont #-}
isUserVarCont :: Word8 -> Bool
isUserVarCont b = isUserVarStart b || b == 46

{-# INLINE isSysVarCont #-}
isSysVarCont :: Word8 -> Bool
isSysVarCont b = isAsciiAlpha b || isAsciiDigit b || b == 95 || b == 46

{-# INLINE utf8CharLen #-}
utf8CharLen :: Word8 -> Int
utf8CharLen b
    | b < 0x80 = 1
    | b < 0xe0 = 2
    | b < 0xf0 = 3
    | otherwise = 4

-- | Decode a single UTF-8 codepoint at a validated UTF-8 boundary.
{-# INLINE decodeUtf8Char #-}
decodeUtf8Char :: ByteString -> Int -> (Char, Int)
decodeUtf8Char bs idx
    | b0 < 0x80 = (chr (fromIntegral b0), 1)
    | b0 < 0xe0 =
        let !cp = (fromIntegral (b0 .&. 0x1f) `unsafeShiftL` 6) .|. cont 1
         in (chr cp, 2)
    | b0 < 0xf0 =
        let !cp =
                (fromIntegral (b0 .&. 0x0f) `unsafeShiftL` 12)
                    .|. (cont 1 `unsafeShiftL` 6)
                    .|. cont 2
         in (chr cp, 3)
    | otherwise =
        let !cp =
                (fromIntegral (b0 .&. 0x07) `unsafeShiftL` 18)
                    .|. (cont 1 `unsafeShiftL` 12)
                    .|. (cont 2 `unsafeShiftL` 6)
                    .|. cont 3
         in (chr cp, 4)
    where
        !b0 = BSU.unsafeIndex bs idx
        {-# INLINE cont #-}
        cont !off = fromIntegral (BSU.unsafeIndex bs (idx + off) .&. 0x3f)

{-# INLINE isUtf8IdentStart #-}
isUtf8IdentStart :: ByteString -> Int -> Bool
isUtf8IdentStart bs idx =
    let !(ch, _) = decodeUtf8Char bs idx
     in isAlpha ch

{-# INLINE isUtf8IdentCont #-}
isUtf8IdentCont :: ByteString -> Int -> Bool
isUtf8IdentCont bs idx =
    let !(ch, _) = decodeUtf8Char bs idx
     in isAlphaNum ch || ch == '_'

{-# INLINE scanWhile #-}
scanWhile :: ByteString -> Int -> (Word8 -> Bool) -> Int -> Int
scanWhile bs !len p = go
    where
        go !idx
            | idx < len && p (BSU.unsafeIndex bs idx) = go (idx + 1)
            | otherwise = idx

{-# INLINE scanLineComment #-}
scanLineComment :: ByteString -> Int -> Int -> Int
scanLineComment bs !len = go
    where
        go !idx
            | idx >= len = len
            | BSU.unsafeIndex bs idx == 10 = idx
            | otherwise = go (idx + 1)

scanSimpleBlockComment :: ByteString -> Int -> Maybe Int
scanSimpleBlockComment bs !idx =
    let !rest = BSU.unsafeDrop idx bs
        !(before, match) = BS.breakSubstring "*/" rest
     in if BS.null match
            then Nothing
            else Just (idx + BS.length before + 2)

scanNestedBlockComment :: ByteString -> Int -> Int -> Int -> Maybe Int
scanNestedBlockComment bs !len = go
    where
        go !depth !idx
            | idx >= len = Nothing
            | at idx == 47 && hasByteAt (idx + 1) 42 = go (depth + 1) (idx + 2)
            | at idx == 42 && hasByteAt (idx + 1) 47 =
                if depth == 1
                    then Just (idx + 2)
                    else go (depth - 1) (idx + 2)
            | otherwise = go depth (idx + 1)

        at = BSU.unsafeIndex bs
        hasByteAt i b = i < len && at i == b

scanDelimited :: ByteString -> Int -> Word8 -> Bool -> Bool -> Int -> Maybe Int
scanDelimited bs !len !closeByte !allowDoubled !allowBackslash = go
    where
        go !idx
            | idx >= len = Nothing
            | b == closeByte =
                if allowDoubled && hasByteAt (idx + 1) closeByte
                    then go (idx + 2)
                    else Just (idx + 1)
            | allowBackslash && b == 92 =
                if idx + 1 >= len
                    then Nothing
                    else go (idx + 1 + utf8CharLen (at (idx + 1)))
            | otherwise = go (idx + utf8CharLen b)
            where
                b = at idx

        at = BSU.unsafeIndex bs
        hasByteAt i b = i < len && at i == b

{-# INLINE isDollarTagStart #-}
isDollarTagStart :: ByteString -> Int -> Bool
isDollarTagStart bs !idx =
    let !b = BSU.unsafeIndex bs idx
     in isAsciiIdentStart b || (b >= 0x80 && isUtf8IdentStart bs idx)

scanDollarTagCont :: ByteString -> Int -> Int
scanDollarTagCont bs = go
    where
        !len = BS.length bs
        go !idx
            | idx >= len = idx
            | isAsciiIdentContNoDollar (BSU.unsafeIndex bs idx) = go (idx + 1)
            | BSU.unsafeIndex bs idx >= 0x80 && isUtf8IdentCont bs idx =
                go (idx + utf8CharLen (BSU.unsafeIndex bs idx))
            | otherwise = idx

-- | Scan a numeric literal body starting at @i@.
scanNumber :: ByteString -> Int -> NumericLexing -> Int -> Int
scanNumber bs !len !numbers !i
    | numbers /= DuckDBNumbers
    , at i == 48
    , hasByteAt (i + 1) 120 || hasByteAt (i + 1) 88
    , Just b2 <- byteAt (i + 2)
    , isAsciiHexDigit b2 =
        scanDigits bs len separators isAsciiHexDigit (i + 2)
    | numbers == StandardNumbers
    , at i == 48
    , hasByteAt (i + 1) 98 || hasByteAt (i + 1) 66
    , Just b2 <- byteAt (i + 2)
    , isAsciiBinDigit b2 =
        scanWhile bs len isAsciiBinDigit (i + 2)
    | otherwise =
        let !intEnd = scanDigits bs len separators isAsciiDigit i
         in if hasByteAt intEnd 46 && not (hasByteAt (intEnd + 1) 46)
                then
                    scanNumberExponent bs len separators (scanDigits bs len separators isAsciiDigit (intEnd + 1))
                else scanNumberExponent bs len separators intEnd
    where
        separators = numbers /= StandardNumbers
        at = BSU.unsafeIndex bs
        hasByteAt idx b = idx < len && at idx == b
        byteAt idx = if idx < len then Just (at idx) else Nothing

-- | Scan the fraction after a leading dot.
scanNumberFraction :: ByteString -> Int -> Bool -> Int -> Int
scanNumberFraction bs len separators digitStart =
    scanNumberExponent bs len separators (scanDigits bs len separators isAsciiDigit digitStart)

-- | Extend a number across an exponent marker when one is present.
scanNumberExponent :: ByteString -> Int -> Bool -> Int -> Int
scanNumberExponent bs !len !separators !idx
    | hasByteAt idx 101 || hasByteAt idx 69 =
        let !afterExp =
                if hasByteAt (idx + 1) 43 || hasByteAt (idx + 1) 45
                    then idx + 2
                    else idx + 1
         in case byteAt afterExp of
                Just b | isAsciiDigit b -> scanDigits bs len separators isAsciiDigit afterExp
                _ -> idx
    | otherwise = idx
    where
        at = BSU.unsafeIndex bs
        hasByteAt pos b = pos < len && at pos == b
        byteAt pos = if pos < len then Just (at pos) else Nothing

{- | Scan digits, accepting single underscores between digits when
@separators@ is set.
-}
scanDigits :: ByteString -> Int -> Bool -> (Word8 -> Bool) -> Int -> Int
scanDigits bs !len !separators digit !start
    | not separators = scanWhile bs len digit start
    | Just b <- byteAt start, digit b = more (start + 1)
    | otherwise = start
    where
        more !idx = case byteAt idx of
            Just b | digit b -> more (idx + 1)
            Just 95 | Just next <- byteAt (idx + 1), digit next -> more (idx + 2)
            _ -> idx
        at = BSU.unsafeIndex bs
        byteAt i = if i < len then Just (at i) else Nothing

-- | Scan the continuation of an unquoted identifier.
scanWordCont :: ByteString -> Int -> Int -> Int
scanWordCont bs !len = go
    where
        go !idx
            | idx >= len = idx
            | isAsciiIdentCont (BSU.unsafeIndex bs idx) = go (idx + 1)
            | BSU.unsafeIndex bs idx >= 0x80 && isUtf8IdentCont bs idx =
                go (idx + utf8CharLen (BSU.unsafeIndex bs idx))
            | otherwise = idx

{- | Whether a preceding token makes a leading dot start a number instead of a
field access.
-}
blocksLeadingDot :: SQLDialect -> Token -> Bool
blocksLeadingDot dialect = \case
    TokWord WordToken {wordKeyword = Just kw} ->
        kw
            `notElem` [ KwSelect
                      , KwDefault
                      , KwDistinct
                      , KwAll
                      , KwWhere
                      , KwPrewhere
                      , KwHaving
                      , KwQualify
                      , KwWhen
                      , KwThen
                      , KwElse
                      , KwBy
                      , KwLimit
                      , KwOffset
                      , KwReturning
                      , KwOn
                      , KwAnd
                      , KwOr
                      , KwXor
                      , KwNot
                      , KwBetween
                      , KwLike
                      ]
    TokWord _ -> True
    TokLiteral LitNumber _ -> True
    TokRParen -> True
    TokRBracket -> True
    -- ClickHouse scans }.1 as a leading-dot number after a
    -- substitution; use (substitution).1 or substitution. 1.
    TokRBrace -> dialect /= ClickHouse
    TokDot -> True
    _ -> False
