{- | Top-level statement splitter; keeps compound routine/trigger/CASE blocks whole.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L6014,#L8360, src/backend/parser/scan.l#L285): https://www.postgresql.org/docs/18/sql-syntax-lexical.html#SQL-SYNTAX-DOLLAR-QUOTING
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L2403, client/mysql.cc delimiter): https://dev.mysql.com/doc/refman/8.4/en/stored-programs-defining.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L18347, client/mariadb.cc delimiter): https://mariadb.com/kb/en/delimiters/
- SQLite 3.53 (version-3.53.3, src/parse.y#L181): https://www.sqlite.org/lang_createtrigger.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221, third_party/libpg_query/grammar/grammar.y#L178): https://duckdb.org/docs/1.5/sql/statements/overview
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/Lexer.cpp#L127): https://clickhouse.com/docs/reference/syntax.md
-}
module Occam.Frontend.Splitter (
    SplitUnit (..),
    splitSQL,
    splitTokens,
    countSQLStatements,
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as V
import Occam.Frontend.Lexer (
    Keyword (..),
    LexError (..),
    LexErrorKind (..),
    LexResult (..),
    SpannedToken,
    Token (..),
    WordToken (..),
    asciiEqCI,
    asciiUpperBS,
    isExecutableCommentToken,
    isTriviaToken,
    lexSQL,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..), unsafeSliceSpan)
import Occam.Frontend.Splitter.Delimiter (
    attachedDelimiter,
    isDelimiterWord,
    matchCustomDelimiter,
    parseDelimiterDirective,
 )
import Occam.Parser.Dialect (DialectProfile (..), LexicalProfile (..))
import Occam.Parser.Grammar (
    GrammarProfile (..),
    ObjectDdlGrammar (objTriggerBody),
    SplitterGrammar (..),
    isSupported,
    mysqlFamilyTriggerHeader,
 )

isPrevKeyword :: Keyword -> Maybe Token -> Bool
isPrevKeyword expected = \case
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just kw}) -> kw == expected
    _ -> False

isBeginExcludedPrev :: Maybe Token -> Bool
isBeginExcludedPrev mPrev =
    isPrevKeyword KwAs mPrev || isPrevKeyword KwOn mPrev

isCompoundStmtStart :: Maybe Token -> Bool
isCompoundStmtStart = \case
    Just TokSemicolon -> True
    Just TokColon -> True
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just kw}) ->
        kw `elem` [KwBegin, KwThen, KwElse, KwDo, KwLoop, KwRepeat, KwAtomic]
    _ -> False

isTransactionBegin :: (Maybe Token, Maybe Token) -> Bool
isTransactionBegin (first, second) = case first of
    Nothing -> True
    Just TokSemicolon -> True
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just kw}) ->
        kw
            `elem` [ KwTransaction
                   , KwWork
                   , KwDeferred
                   , KwImmediate
                   , KwExclusive
                   , KwIsolation
                   , KwRead
                   , KwDeferrable
                   ]
            || (kw == KwNot && splitIsUnquotedKeyword KwDeferrable second)
    _ -> False

splitIsUnquotedKeyword :: Keyword -> Maybe Token -> Bool
splitIsUnquotedKeyword expected = \case
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just kw}) -> kw == expected
    _ -> False

isDdlOrFuncIf :: (Maybe Token, Maybe Token) -> Bool
isDdlOrFuncIf (first, second) = case first of
    Just TokLParen -> True
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just KwExists}) -> True
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just KwNot}) ->
        splitIsUnquotedKeyword KwExists second
    _ -> False

isClauseFor :: Maybe Token -> Bool
isClauseFor = \case
    Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just kw}) ->
        kw `elem` [KwEach, KwUpdate, KwShare, KwKey, KwNo, KwSystemTime]
    _ -> False

closesBlock :: SplitterGrammar -> Keyword -> BlockKind -> Bool
closesBlock sg kw block = case kw of
    KwIf -> block == BlockIf
    KwLoop -> block == BlockLoop || (splitEndLoopClosesWhileFor sg && block `elem` [BlockWhile, BlockFor])
    KwWhile -> block == BlockWhile
    KwRepeat -> block == BlockRepeat
    KwFor -> block == BlockFor
    KwCase -> block == BlockCase
    _ -> False

-- | A top-level statement slice produced prior to full grammar parsing.
data SplitUnit = SplitUnit
    { splitUnitSpan :: !ByteSpan
    , splitUnitDelimiterSpan :: !(Maybe ByteSpan)
    , splitUnitTokens :: !(Vector SpannedToken)
    , splitUnitLexError :: !(Maybe LexError)
    , splitUnitDelimiterDirective :: !(Maybe (Located ByteString))
    }
    deriving (Eq, Show)

data BlockKind
    = BlockBegin
    | BlockCase
    | BlockIf
    | BlockLoop
    | BlockWhile
    | BlockRepeat
    | BlockFor
    deriving (Eq, Show)

data HeaderKind
    = HeaderNone
    | HeaderCreate
    | HeaderAlter
    | HeaderAllowCompound
    | HeaderMySQLTrigger
    | HeaderMySQLTriggerBody !Int
    | HeaderDisallowCompound
    deriving (Eq, Show)

data SplitState a = SplitState
    { ssParenDepth :: !Int
    , ssBracketDepth :: !Int
    , ssBraceDepth :: !Int
    , ssBlockStack :: ![BlockKind]
    , ssHeaderKind :: !HeaderKind
    , ssStmtStartTok :: !Int
    -- ^ Negative when there is no current statement.
    , ssLastUnitTok :: !Int
    , ssPrevNonTrivia :: !(Maybe Token)
    , ssDelimiter :: !ByteString
    , ssLastTopLevelEndIdx :: !Int
    , ssAcc :: !a
    }

-- | Lex and split @sql@ into top-level statement units under @profile@.
splitSQL :: DialectProfile -> ByteString -> Either LexError [SplitUnit]
splitSQL profile sql = splitTokens profile sql (lexSQL profile sql)

-- | Split a pre-lexed 'LexResult' into top-level statement units.
splitTokens :: DialectProfile -> ByteString -> LexResult -> Either LexError [SplitUnit]
splitTokens profile sql (LexResult vec mErr) = case mErr of
    Just err@LexError {lexErrorKind = LexInvalidUtf8} -> Left err
    _ -> Right (reverse (runSplit profile sql vec mErr (flip (:)) (flip (:)) []))

-- | Count the same statement units as 'splitSQL', excluding client directives.
countSQLStatements :: DialectProfile -> ByteString -> Either LexError Int
countSQLStatements profile sql = case lexSQL profile sql of
    LexResult _ (Just err@LexError {lexErrorKind = LexInvalidUtf8}) -> Left err
    LexResult vec mErr ->
        Right $! runSplit profile sql vec mErr (\total _ -> total + 1) const 0

runSplit ::
    DialectProfile ->
    ByteString ->
    Vector SpannedToken ->
    Maybe LexError ->
    (a -> SplitUnit -> a) ->
    (a -> SplitUnit -> a) ->
    a ->
    a
runSplit profile sql vec mErr emitStatement emitDirective initial = go 0 initState
    where
        !n = V.length vec
        !sqlLen = BS.length sql
        !lp = dialectLexical profile
        !sg = gramSplitter (dialectGrammar profile)
        !supportsDelimiter = lexDelimiterDirective lp
        !compoundEnabled = lexCompoundBlocks lp

        initState =
            SplitState
                { ssParenDepth = 0
                , ssBracketDepth = 0
                , ssBraceDepth = 0
                , ssBlockStack = []
                , ssHeaderKind = HeaderNone
                , ssStmtStartTok = -1
                , ssLastUnitTok = -1
                , ssPrevNonTrivia = Nothing
                , ssDelimiter = ";"
                , ssLastTopLevelEndIdx = 0
                , ssAcc = initial
                }

        {-# INLINE tokAt #-}
        tokAt !i = vec V.! i

        nextNonTriviaFrom !k
            | k >= n = Nothing
            | isTriviaToken (locValue (tokAt k)) = nextNonTriviaFrom (k + 1)
            | otherwise = Just k

        nextNonTriviaTok !k = fmap (locValue . tokAt) (nextNonTriviaFrom k)

        nextTwoNonTriviaToks !k = case nextNonTriviaFrom k of
            Nothing -> (Nothing, Nothing)
            Just i1 -> (Just (locValue (tokAt i1)), nextNonTriviaTok (i1 + 1))

        {-# INLINE atTopLevel #-}
        atTopLevel st = outsideGrouping st && null (ssBlockStack st)

        {-# INLINE outsideGrouping #-}
        outsideGrouping st =
            ssParenDepth st == 0 && ssBracketDepth st == 0 && ssBraceDepth st == 0

        go !i !st
            | i >= n = finalizeSplit sqlLen vec tokAt nextNonTriviaFrom mErr emitStatement st
            -- Retain the payload in the unit span without feeding its contents
            -- or marker into delimiter and compound-block recognition.
            | isExecutableCommentToken tok =
                go
                    (i + 1)
                    st
                        { ssStmtStartTok = if ssStmtStartTok st < 0 then i else ssStmtStartTok st
                        , ssLastUnitTok = i
                        }
            | isTriviaToken tok = go (i + 1) st
            | ssStmtStartTok st < 0 = handleBetweenStatements i tok st
            | isNothing (ssPrevNonTrivia st) =
                handleInStatement True i tok (ssStmtStartTok st) st {ssHeaderKind = headerFor tok}
            | otherwise = handleInStatement False i tok (ssStmtStartTok st) st
            where
                tok = locValue (tokAt i)

        handleBetweenStatements !i !tok !st
            | ssDelimiter st == ";" && tok == TokSemicolon =
                go (i + 1) st {ssLastTopLevelEndIdx = i + 1}
            | ssDelimiter st /= ";"
            , Just (!nextIdx, _) <- matchCustomDelimiter sql sqlLen vec n i (ssDelimiter st) =
                go nextIdx st {ssLastTopLevelEndIdx = nextIdx}
            | supportsDelimiter
            , isDelimiterWord tok
            , Just (!delimEndByte, !newDelim, !afterArgIdx) <- parseDelimiterDirective sql sqlLen vec n i =
                let !startByte = spanStart (locSpan (tokAt i))
                    unit =
                        SplitUnit
                            { splitUnitSpan = ByteSpan startByte delimEndByte
                            , splitUnitDelimiterSpan = Nothing
                            , splitUnitTokens = V.slice i (afterArgIdx - i) vec
                            , splitUnitLexError = Nothing
                            , splitUnitDelimiterDirective =
                                Just (L (ByteSpan (delimEndByte - BS.length newDelim) delimEndByte) newDelim)
                            }
                 in go
                        afterArgIdx
                        st
                            { ssDelimiter = newDelim
                            , ssLastTopLevelEndIdx = afterArgIdx
                            , ssAcc = emitDirective (ssAcc st) unit
                            }
            | otherwise =
                let !stStarted =
                        st
                            { ssHeaderKind = headerFor tok
                            , ssStmtStartTok = i
                            , ssLastUnitTok = i
                            }
                 in handleInStatement True i tok i stStarted

        headerFor = \case
            TokWord WordToken {wordQuote = Nothing, wordKeyword = Just KwCreate} -> HeaderCreate
            TokWord WordToken {wordQuote = Nothing, wordKeyword = Just KwAlter} -> HeaderAlter
            _ -> HeaderDisallowCompound

        handleInStatement !isFirst !i !tok !sIdx !st
            | ssDelimiter st == ";"
            , tok == TokSemicolon
            , atTopLevel st =
                emitUnit sIdx (locSpan (tokAt i)) Nothing (i + 1) st
            | let delimiter = ssDelimiter st
            , delimiter /= ";"
            , outsideGrouping st =
                case matchCustomDelimiter sql sqlLen vec n i delimiter of
                    Just (nextIdx, delimSpan) -> emitUnit sIdx delimSpan Nothing nextIdx st
                    Nothing -> case attachedDelimiter tok (locSpan (tokAt i)) delimiter of
                        Just delimSpan -> emitUnit sIdx delimSpan (Just i) (i + 1) st
                        Nothing -> stepToken isFirst i tok st
            | otherwise = stepToken isFirst i tok st

        emitUnit !sIdx !delimSpan !clippedWord !nextIdx !st =
            let unit =
                    let !eIdx = max sIdx (ssLastUnitTok st)
                        !startByte = spanStart (locSpan (tokAt sIdx))
                        (!endByte, !tokens) = case clippedWord of
                            Nothing -> (spanEnd (locSpan (tokAt eIdx)), V.slice sIdx (eIdx - sIdx + 1) vec)
                            Just i ->
                                let !end = spanStart delimSpan
                                    !wordStart = spanStart (locSpan (tokAt i))
                                    prefix = unsafeSliceSpan (ByteSpan wordStart end) sql
                                    offset (L (ByteSpan lo hi) tok) = L (ByteSpan (wordStart + lo) (wordStart + hi)) tok
                                 in (end, V.slice sIdx (i - sIdx) vec V.++ V.map offset (lexTokens (lexSQL profile prefix)))
                     in SplitUnit
                            { splitUnitSpan = ByteSpan startByte endByte
                            , splitUnitDelimiterSpan = Just delimSpan
                            , splitUnitTokens = tokens
                            , splitUnitLexError = Nothing
                            , splitUnitDelimiterDirective = Nothing
                            }
             in go
                    nextIdx
                    st
                        { ssParenDepth = 0
                        , ssBracketDepth = 0
                        , ssBraceDepth = 0
                        , ssBlockStack = []
                        , ssHeaderKind = HeaderNone
                        , ssStmtStartTok = -1
                        , ssLastUnitTok = -1
                        , ssPrevNonTrivia = Nothing
                        , ssLastTopLevelEndIdx = nextIdx
                        , ssAcc = emitStatement (ssAcc st) unit
                        }

        stepToken !isFirst !i !tok !st = case tok of
            TokLParen -> advance (i + 1) tok st {ssParenDepth = ssParenDepth st + 1}
            TokRParen -> advance (i + 1) tok st {ssParenDepth = max 0 (ssParenDepth st - 1)}
            TokLBracket -> advance (i + 1) tok st {ssBracketDepth = ssBracketDepth st + 1}
            TokRBracket -> advance (i + 1) tok st {ssBracketDepth = max 0 (ssBracketDepth st - 1)}
            TokLBrace -> advance (i + 1) tok st {ssBraceDepth = ssBraceDepth st + 1}
            TokRBrace -> advance (i + 1) tok st {ssBraceDepth = max 0 (ssBraceDepth st - 1)}
            TokWord wt@WordToken {wordQuote = Nothing, wordKeyword = mKw}
                | compoundEnabled
                , ssParenDepth st == 0
                , ssBracketDepth st == 0
                , ssBraceDepth st == 0 ->
                    let !stHdr = updateHeaderState isFirst i wt mKw st
                     in case mKw of
                            Just kw
                                | ssPrevNonTrivia stHdr /= Just TokDot ->
                                    stepCompoundKeyword isFirst i tok kw stHdr
                            _ -> advance (i + 1) tok stHdr
            _ -> advance (i + 1) tok st

        updateHeaderState !isFirst !i wt mKw st
            | isFirst = st
            | not (null (ssBlockStack st)) = st
            | otherwise = case ssHeaderKind st of
                HeaderCreate -> case mKw of
                    Just KwTrigger
                        | mysqlFamilyTriggerHeader (objTriggerBody (gramObjects (dialectGrammar profile))) ->
                            st {ssHeaderKind = HeaderMySQLTrigger}
                        | otherwise -> st {ssHeaderKind = HeaderAllowCompound}
                    Just KwProcedure -> st {ssHeaderKind = HeaderAllowCompound}
                    Just KwFunction -> st {ssHeaderKind = HeaderAllowCompound}
                    Nothing | asciiEqCI (wordRaw wt) "EVENT" -> st {ssHeaderKind = HeaderAllowCompound}
                    _
                        | Set.member (asciiUpperBS (wordRaw wt)) (splitCreateNonCompoundWords sg) ->
                            st {ssHeaderKind = HeaderDisallowCompound}
                    _ -> st
                HeaderAlter -> case mKw of
                    Nothing | asciiEqCI (wordRaw wt) "EVENT" -> st {ssHeaderKind = HeaderAllowCompound}
                    Nothing | asciiEqCI (wordRaw wt) "DEFINER" -> st
                    _
                        | Set.member (asciiUpperBS (wordRaw wt)) (splitCreateNonCompoundWords sg) ->
                            st {ssHeaderKind = HeaderDisallowCompound}
                    _ -> st
                HeaderMySQLTrigger
                    | Just KwFor <- mKw
                    , Just body <- mysqlTriggerBodyStart (i + 1) ->
                        st {ssHeaderKind = HeaderMySQLTriggerBody body}
                _ -> st

        -- Locate the outer block opener after the fixed row marker. The
        -- parser validates the header; the splitter skips at most the order
        -- keyword and one name, which may itself be the nonreserved BEGIN.
        mysqlTriggerBodyStart k = do
            each <- nextNonTriviaFrom k
            guard (splitIsUnquotedKeyword KwEach (Just (locValue (tokAt each))))
            row <- nextNonTriviaFrom (each + 1)
            guard (splitIsUnquotedKeyword KwRow (Just (locValue (tokAt row))))
            firstTok <- nextNonTriviaFrom (row + 1)
            body <- case locValue (tokAt firstTok) of
                TokWord WordToken {wordQuote = Nothing, wordRaw}
                    | any (`asciiEqCI` wordRaw) ["FOLLOWS", "PRECEDES"] ->
                        nextNonTriviaFrom (firstTok + 1) >>= nextNonTriviaFrom . (+ 1)
                _ -> Just firstTok
            case (locValue (tokAt body), nextNonTriviaFrom (body + 1)) of
                (TokWord _, Just colon)
                    | locValue (tokAt colon) == TokColon ->
                        nextNonTriviaFrom (colon + 1)
                _ -> Just body

        {-# INLINE advance #-}
        advance !nextIdx !lastTok !st =
            go
                nextIdx
                st
                    { ssLastUnitTok = nextIdx - 1
                    , ssPrevNonTrivia = Just lastTok
                    }

        stepCompoundKeyword !isFirst !i !tok !kw !st
            | kw == KwEnd = handleEnd i tok st
            | otherwise =
                let !stack' = maybe (ssBlockStack st) (: ssBlockStack st) (compoundBlockToPush isFirst i kw st)
                 in advance (i + 1) tok st {ssBlockStack = stack'}

        compoundBlockToPush !isFirst !i !kw !st = case kw of
            KwBegin ->
                BlockBegin
                    <$ guard
                        ( if null stack
                            then
                                ( isFirst
                                    && splitAllowAnonymousBeginBlock sg
                                    && not (isTransactionBegin (nextTwoNonTriviaToks (i + 1)))
                                )
                                    || case ssHeaderKind st of
                                        HeaderAllowCompound ->
                                            not (isBeginExcludedPrev prev) || startsBodyAfterAs prev (i + 1)
                                        HeaderMySQLTriggerBody body -> i == body
                                        _ -> False
                                    || (isSupported (splitAllowBeginAtomic sg) && isBeginAtomic (i + 1))
                            else isCompoundStmtStart prev
                        )
            KwCase ->
                BlockCase
                    <$ guard ((isFirst || not (null stack)) && not (isPrevKeyword KwAs prev))
            KwIf -> BlockIf <$ guard (nestedStart && not (isDdlOrFuncIf (nextTwoNonTriviaToks (i + 1))))
            KwLoop -> BlockLoop <$ guard nestedStart
            KwWhile -> BlockWhile <$ guard nestedStart
            KwRepeat -> BlockRepeat <$ guard (nestedStart && nextNonTriviaTok (i + 1) /= Just TokLParen)
            KwFor -> BlockFor <$ guard (nestedStart && not (isClauseFor (nextNonTriviaTok (i + 1))))
            _ -> Nothing
            where
                stack = ssBlockStack st
                prev = ssPrevNonTrivia st
                nestedStart = not (null stack) && isCompoundStmtStart prev

        startsBodyAfterAs prev !afterIdx =
            isPrevKeyword KwAs prev && case nextNonTriviaTok afterIdx of
                Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just kw}) ->
                    kw
                        `elem` [KwBegin, KwEnd, KwFor, KwIf, KwInsert, KwLoop, KwReturn, KwSelect, KwUpdate, KwDelete, KwWhile]
                Just (TokWord WordToken {wordQuote = Nothing, wordRaw}) -> asciiEqCI "DECLARE" wordRaw
                _ -> False

        isBeginAtomic !afterIdx = case nextNonTriviaTok afterIdx of
            Just (TokWord WordToken {wordQuote = Nothing, wordKeyword = Just KwAtomic}) -> True
            _ -> False

        handleEnd !i !tok !st = case ssBlockStack st of
            top : rest
                | Just nextIdx <- nextNonTriviaFrom (i + 1)
                , TokWord WordToken {wordQuote = Nothing, wordKeyword = Just nextKw} <- locValue (tokAt nextIdx)
                , closesBlock sg nextKw top
                , startsClosure || top `elem` [BlockCase, BlockRepeat] ->
                    advance (nextIdx + 1) (locValue (tokAt nextIdx)) st {ssBlockStack = rest}
                | top == BlockCase || (top == BlockBegin && startsClosure) ->
                    advance (i + 1) tok st {ssBlockStack = rest}
            _ -> advance (i + 1) tok st
            where
                startsClosure = isCompoundStmtStart (ssPrevNonTrivia st)

finalizeSplit ::
    Int ->
    Vector SpannedToken ->
    (Int -> SpannedToken) ->
    (Int -> Maybe Int) ->
    Maybe LexError ->
    (a -> SplitUnit -> a) ->
    SplitState a ->
    a
finalizeSplit sqlLen vec tokAt nextNonTriviaFrom mErr emitStatement st = case mErr of
    Just err ->
        let !tailIdx = ssLastTopLevelEndIdx st
            !mFirstSubstantive
                | ssStmtStartTok st >= 0 = Just (ssStmtStartTok st)
                | otherwise = nextNonTriviaFrom tailIdx
            !errStart = case mFirstSubstantive of
                Just firstIdx -> spanStart (locSpan (tokAt firstIdx))
                Nothing -> lexErrorOffset err
            !errToks = case mFirstSubstantive of
                Just firstIdx -> V.drop firstIdx vec
                Nothing -> V.empty
            errUnit =
                SplitUnit
                    { splitUnitSpan = ByteSpan errStart sqlLen
                    , splitUnitDelimiterSpan = Nothing
                    , splitUnitTokens = errToks
                    , splitUnitLexError = Just err
                    , splitUnitDelimiterDirective = Nothing
                    }
         in emitStatement (ssAcc st) errUnit
    Nothing
        | let sIdx = ssStmtStartTok st
              eIdx = ssLastUnitTok st
        , sIdx >= 0
        , eIdx >= 0 ->
            let !startByte = spanStart (locSpan (tokAt sIdx))
                !endByte = spanEnd (locSpan (tokAt eIdx))
                unit =
                    SplitUnit
                        { splitUnitSpan = ByteSpan startByte endByte
                        , splitUnitDelimiterSpan = Nothing
                        , splitUnitTokens = V.slice sIdx (eIdx - sIdx + 1) vec
                        , splitUnitLexError = Nothing
                        , splitUnitDelimiterDirective = Nothing
                        }
             in emitStatement (ssAcc st) unit
        | otherwise -> ssAcc st
