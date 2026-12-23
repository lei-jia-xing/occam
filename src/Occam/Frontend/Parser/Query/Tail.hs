-- | Query-tail parsers: pagination, FETCH, FOR/lock clauses, and the tail dispatcher.
module Occam.Frontend.Parser.Query.Tail (
    QueryTailInfo (..),
    parseLimitClause,
    parseQueryTail,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (gets)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query.Select (parseSelectInto)
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (dialectCanonicalName)
import Occam.Parser.Grammar (
    CollationStyle (..),
    ExprGrammar (exprCollationStyle),
    FetchStyle (..),
    GrammarProfile (..),
    GroupByModifierStyle (..),
    QueryGrammar (..),
    QueryTailStyle (..),
    RowLockingGrammar (..),
    SelectIntoMode (..),
 )

data QueryTailInfo = QueryTailInfo
    { queryTailOrder :: !(Maybe (Located QueryOrdering))
    , queryTailLimit :: !(Maybe (Located LimitClause))
    , queryTailLimitBy :: !(Maybe (Located LimitByClause))
    , queryTailRowsExamined :: !(Maybe (Located Expr))
    , queryTailOffset :: !(Maybe (Located OffsetClause))
    , queryTailFetch :: !(Maybe (Located FetchClause))
    , queryTailFor :: ![Located ForClause]
    , queryTailSettings :: !(Maybe (Located [Located SettingItem]))
    , queryTailFormat :: !(Maybe (Located NamePart))
    , queryTailInto :: !(Maybe (Located SelectInto))
    }

parseQueryTail :: QueryBody -> P QueryTailInfo
parseQueryTail body = do
    style <- asksGrammar (qryTailStyle . gramQuery)
    when (style == TailSQLite && queryBodyEndsInValues body) $ do
        mw <- currentHeadWord
        when (maybe False (wordIn ["ORDER", "LIMIT"]) mw) $
            unexpectedHere "SQLite VALUES cannot be followed by ORDER BY or LIMIT"
    order <- whenWordTok "ORDER" \tok -> do
        _ <- expectWordCI "BY"
        groupStyle <- asksGrammar (qryGroupByModifierStyle . gramQuery)
        when (groupStyle == GroupByMariaDBRollup && selectHasSuffixRollup body) $
            throwParse
                ParseUnsupported
                (locSpan tok)
                "MariaDB does not support ORDER BY in the same SELECT as WITH ROLLUP"
        hasOrderByAll <- allowSupport (qryOrderByAll . gramQuery)
        startsAll <- wordIsCurrent "ALL"
        collation <- asksGrammar (exprCollationStyle . gramExpr)
        ordering <- case (style, hasOrderByAll, startsAll) of
            (TailClickHouse, _, True) -> parseClickHouseLeadingAll collation
            (_, True, True) -> do
                _ <- expectWordCI "ALL"
                OrderByAll <$> parseSortDirection <*> parseNullsOrder
            _ -> OrderByExpressions <$> parseCommaSeparated (parseQueryOrderItem collation hasOrderByAll)
        locatedSpanning (locSpan tok) ordering
    when (maybe False (orderingHasFill . locValue) order) $
        void $ whenWordTok "INTERPOLATE" \tok ->
            throwParse ParseUnsupported (locSpan tok) "ORDER BY WITH FILL INTERPOLATE is not modeled"
    earlyLocks <- if style == TailPostgreSQL then parseLocks style else pure []
    fetchStyle <- asksGrammar (qryFetchStyle . gramQuery)
    (limitClause, limitBy, offset, fetch, examined) <- parsePagination style fetchStyle
    forM_ limitClause \(L _ lim) -> case limitMode lim of
        LimitWithTies sp -> checkLimitWithTies body order sp
        _ -> pure ()
    when (style == TailClickHouse) do
        let explicitOffset = offset >>= \o -> o <$ offsetRowKeyword (locValue o)
            newPagination = fmap locSpan explicitOffset <|> fmap locSpan fetch
        forM_ newPagination $ checkClickHousePaginationScope body
    when (style == TailClickHouse || fetchStyle == FetchMariaDB) $
        forM_ (fetch >>= fetchWithTies . locValue) $
            requireTieOrder "FETCH" order
    intoBeforeLocks <- if style == TailMySQL then parseInto else pure Nothing
    locks <- if null earlyLocks then parseLocks style else pure earlyLocks
    into <- if isJust intoBeforeLocks then pure intoBeforeLocks else parseInto
    (settings, format) <- do
        firstSettings <- parseSettings
        fmt <- whenWordTok "FORMAT" \tok ->
            requireSupport (qryFormat . gramQuery) (locSpan tok) "FORMAT clause" *> parseNamePart
        settings <- if isJust fmt && isNothing firstSettings then parseSettings else pure firstSettings
        pure (settings, fmt)
    pure (QueryTailInfo order limitClause limitBy examined offset fetch locks settings format into)
    where
        selectHasSuffixRollup (QueryBodySelect core) =
            Just GroupByWithRollup == (locValue <$> (selectGrouping core >>= groupByExpansion . locValue))
        -- MariaDB binds the tail of bare parentheses back to their SELECT.
        -- A tail already written inside the parentheses makes an outer ORDER
        -- BY use a derived scope instead, as do compound queries.
        selectHasSuffixRollup (QueryBodyParen (L _ q)) =
            isNothing (queryOrderBy q)
                && isNothing (queryLimit q)
                && isNothing (queryRowsExamined q)
                && isNothing (queryOffset q)
                && isNothing (queryFetch q)
                && null (queryFor q)
                && selectHasSuffixRollup (locValue (queryBody q))
        selectHasSuffixRollup _ = False

        checkClickHousePaginationScope queryBody sp = do
            case queryBody of
                QueryBodySet {} ->
                    throwParse
                        ParseUnsupported
                        sp
                        "ClickHouse OFFSET ROW(S)/FETCH belongs inside an individual SELECT of a compound query"
                QueryBodyParen {} ->
                    throwParse
                        ParseUnexpectedToken
                        sp
                        "ClickHouse OFFSET ROW(S)/FETCH belongs inside the parenthesized SELECT"
                _ -> pure ()
            next <- currentHeadWord
            when (maybe False (wordIn ["UNION", "EXCEPT", "INTERSECT"]) next) $
                throwParse ParseUnsupported sp "parenthesize ClickHouse SELECT arms with OFFSET ROW(S)/FETCH"

        requireTieOrder clause ordering sp =
            when (isNothing ordering) $
                throwParse ParseUnexpectedToken sp (clause <> " WITH TIES requires ORDER BY in the same SELECT")

        checkLimitWithTies queryBody ordering sp = do
            -- ClickHouse ordinary UNION tails bind to an individual SELECT,
            -- not to the entire compound query as our outer tail does.
            case queryBody of
                QueryBodySet {} ->
                    throwParse ParseUnsupported sp "LIMIT WITH TIES on an unparenthesized compound query is not modeled"
                QueryBodyParen {} ->
                    throwParse ParseUnexpectedToken sp "LIMIT WITH TIES belongs inside the parenthesized SELECT"
                QueryBodySelect core -> rejectDistinctOn core
                QueryBodyFrom core -> rejectDistinctOn core
                _ -> pure ()
            requireTieOrder "LIMIT" ordering sp
            where
                rejectDistinctOn core = case selectQuantifier core of
                    SelectDistinctOn _ ->
                        throwParse ParseUnexpectedToken sp "LIMIT WITH TIES cannot be combined with DISTINCT ON"
                    _ -> pure ()

        -- A leading bare ALL followed by a comma is an ordinary column,
        -- including any direction/NULLS modifiers before the comma. Consume
        -- the shared prefix once rather than retrying the list grammar.
        parseClickHouseLeadingAll collation = do
            L sp raw <- parseNamePart
            let name = L sp raw
                expr = L sp (ExprColumn (L sp (Name [name])))
            key <- locatedSpanning sp =<< (OrderItem expr <$> parseClickHouseDirection <*> parseNullsOrder)
            comma <- matchTok TokComma
            case comma of
                Just _ -> do
                    rest <- parseCommaSeparated (parseQueryOrderItem collation False)
                    pure (OrderByExpressions (L (locSpan key) (QueryOrderItem key Nothing Nothing) : rest))
                Nothing ->
                    pure (OrderByClickHouseAll name (orderDirection (locValue key)) (orderNulls (locValue key)))

        parseQueryOrderItem collation allowsAll = withLocated do
            when allowsAll $ do
                startsAll <- wordIsCurrent "ALL"
                when startsAll (unexpectedHere "ORDER BY ALL cannot be combined with other sort items")
            (key, locale) <- case collation of
                CollationExpressionName -> (,Nothing) <$> parseOrderItem
                CollationClickHouseOrderLocale -> do
                    item <-
                        withLocated $
                            OrderItem <$> parseExpr <*> parseClickHouseDirection <*> parseNullsOrder
                    locale <-
                        whenWord "COLLATE" $
                            peekTok >>= \case
                                Just (L sp (TokLiteral kind raw))
                                    | kind == LitString || kind == LitDollarString ->
                                        advanceTok $> L sp (Literal kind raw)
                                    | kind == LitHexString || kind == LitBitString ->
                                        throwParse ParseUnsupported sp "prefixed byte strings as collation locales are not modeled"
                                _ -> unexpectedHere "expected a string literal after COLLATE"
                    pure (item, locale)
            fillEnabled <- allowSupport (qryOrderByWithFill . gramQuery)
            startsFill <-
                if fillEnabled then (&&) <$> wordIsCurrent "WITH" <*> wordIsAt 1 "FILL" else pure False
            fill <- if startsFill then Just <$> parseOrderFill else pure Nothing
            pure (QueryOrderItem key locale fill)

        parseClickHouseDirection =
            matchAnyWordCI ["ASC", "ASCENDING", "DESC", "DESCENDING"] >>= \case
                Just (_, raw)
                    | wordIn ["ASC", "ASCENDING"] raw -> pure (Just SortAscending)
                    | otherwise -> pure (Just SortDescending)
                Nothing -> pure Nothing

        parseOrderFill = withLocated do
            _ <- expectWordsCI ["WITH", "FILL"]
            from <- whenWord "FROM" parseExpr
            to <- whenWord "TO" parseExpr
            step <- whenWord "STEP" parseExpr
            void $ whenWordTok "STALENESS" \tok ->
                throwParse ParseUnsupported (locSpan tok) "ORDER BY WITH FILL STALENESS is not modeled"
            pure (OrderFill from to step)

        parseLocks TailPostgreSQL = manyWhile (wordIsCurrent "FOR") parseForClause
        parseLocks tailStyle = do
            startsFor <- wordIsCurrent "FOR"
            startsLegacy <- (tailStyle == TailMySQL &&) <$> wordIsCurrent "LOCK"
            if startsFor
                then pure <$> parseForClause
                else if startsLegacy then pure <$> parseShareModeClause else pure []

        parseInto = do
            enabled <- (== SelectIntoVariables) <$> asksGrammar (qrySelectIntoMode . gramQuery)
            if enabled then whenWordTok "INTO" parseSelectInto else pure Nothing

        parseSettings = whenWordTok "SETTINGS" \tok ->
            requireSupport (qrySettings . gramQuery) (locSpan tok) "SETTINGS"
                *> (parseCommaSeparated parseSettingItem >>= locatedSpanning (locSpan tok))

parsePagination ::
    QueryTailStyle ->
    FetchStyle ->
    P
        ( Maybe (Located LimitClause)
        , Maybe (Located LimitByClause)
        , Maybe (Located OffsetClause)
        , Maybe (Located FetchClause)
        , Maybe (Located Expr)
        )
parsePagination style fetchStyle
    | style == TailClickHouse = do
        first <- whenWordTok "LIMIT" parseClickHouseLimit
        case first of
            Just (Left limitBy) -> do
                fetch <- whenWordTok "FETCH" \tok -> do
                    when (isJust (limitByOffset (locValue limitBy))) $
                        throwParse ParseUnexpectedToken (locSpan tok) "FETCH cannot follow LIMIT BY with a keyword OFFSET"
                    parseClickHouseFetch tok
                globalLimit <- if isNothing fetch then whenWord "LIMIT" parseClickHouseGlobalLimit else pure Nothing
                unless (isNothing globalLimit && isNothing fetch) rejectFetchAfterLimit
                when (isJust fetch) rejectLimitAfterFetch
                pure (fst <$> globalLimit, Just limitBy, globalLimit >>= snd, fetch, Nothing)
            Just (Right (limitClause, offset)) -> do
                rejectFetchAfterLimit
                pure (Just limitClause, Nothing, offset, Nothing, Nothing)
            Nothing -> do
                offset <- parseOffset style
                fetch <- whenWordTok "FETCH" \tok -> do
                    when (any (isNothing . offsetRowKeyword . locValue) offset) $
                        throwParse ParseUnexpectedToken (locSpan tok) "OFFSET requires ROW or ROWS before FETCH"
                    parseClickHouseFetch tok
                when (isJust fetch || any (isJust . offsetRowKeyword . locValue) offset) rejectLimitAfterFetch
                pure (Nothing, Nothing, offset, fetch, Nothing)
    | fetchStyle == FetchMariaDB = do
        leadingOffset <-
            parseOffsetWith parseMariaDBPaginationCount (const (Just . locSpan . fst <$> requireRows))
        case leadingOffset of
            Just _ -> do
                fetch <- whenWordTok "FETCH" parseFetchClause
                pure (Nothing, Nothing, leadingOffset, fetch, Nothing)
            Nothing ->
                whenWord "LIMIT" (parseMariaDBLimit style) >>= \case
                    Just (limitClause, offset, examined) ->
                        pure (limitClause, Nothing, offset, Nothing, examined)
                    Nothing -> do
                        fetch <- whenWordTok "FETCH" parseFetchClause
                        pure (Nothing, Nothing, Nothing, fetch, Nothing)
    | otherwise = do
        let flexibleOffset = style `elem` [TailPostgreSQL, TailDuckDB]
        firstOffset <- if flexibleOffset then parseOffset style else pure Nothing
        limitClause <- whenWord "LIMIT" (if style == TailDuckDB then parseDuckDBLimit else parseLimitClause)
        fetch <- if isNothing limitClause then whenWordTok "FETCH" parseFetchClause else pure Nothing
        offset <- case firstOffset of
            Just _ -> pure firstOffset
            Nothing
                | flexibleOffset -> parseOffset style
                | otherwise -> parseOffsetAfterLimit style limitClause
        pure (limitClause, Nothing, offset, fetch, Nothing)
    where
        rejectFetchAfterLimit = void $ whenWordTok "FETCH" \tok ->
            throwParse ParseUnsupported (locSpan tok) "FETCH with a separate global LIMIT is not modeled"

        rejectLimitAfterFetch = void $ whenWordTok "LIMIT" \tok ->
            throwParse
                ParseUnexpectedToken
                (locSpan tok)
                "cannot use a global LIMIT after OFFSET ROW(S) or FETCH"

        parseClickHouseLimit tok = do
            limitClause <- parseLimitClause
            offset <- parseOffsetAfterLimit style (Just limitClause)
            by <- whenWord "BY" do
                _ <- requireSupport (qryLimitBy . gramQuery) (locSpan tok) "LIMIT ... BY"
                parseCommaSeparated parseExpr
            case by of
                Nothing -> Right <$> finishClickHouseLimit limitClause offset
                Just exprs -> Left <$> locatedSpanning (locSpan tok) (LimitByClause limitClause offset exprs)

        parseClickHouseGlobalLimit = do
            limit <- parseLimitClause
            offset <- parseOffsetAfterLimit style (Just limit)
            finishClickHouseLimit limit offset

        finishClickHouseLimit limit offset = do
            ties <- whenWordTok "WITH" \tok -> expectWordCI "TIES" $> locSpan tok
            finished <- case ties of
                Nothing -> pure limit
                Just sp ->
                    locatedSpanning (locSpan limit) ((locValue limit) {limitMode = LimitWithTies sp})
            pure (finished, offset)

parseOffsetAfterLimit ::
    QueryTailStyle -> Maybe (Located LimitClause) -> P (Maybe (Located OffsetClause))
parseOffsetAfterLimit style = \case
    Just (L _ lim)
        | not (limitCommaForm lim) ->
            if style == TailClickHouse
                then parseOffsetWith parseExpr (const (pure Nothing))
                else parseOffset style
    _ -> pure Nothing

parseOffset :: QueryTailStyle -> P (Maybe (Located OffsetClause))
parseOffset style = parseOffsetWith parseExpr \expr -> do
    let atom = style == TailPostgreSQL
    if atom || style `elem` [TailDuckDB, TailClickHouse]
        then do
            rows <- matchAnyWordCI ["ROW", "ROWS"]
            when atom $ traverse_ (const (requireRowCountAtom expr)) rows
            pure (locSpan . fst <$> rows)
        else pure Nothing

parseOffsetWith ::
    P (Located Expr) -> (Located Expr -> P (Maybe ByteSpan)) -> P (Maybe (Located OffsetClause))
parseOffsetWith parseCount parseRows = whenWordTok "OFFSET" \tok -> do
    expr <- parseCount
    rows <- parseRows expr
    locatedSpanning (locSpan tok) (OffsetClause expr rows)

-- MariaDB's examination budget is not a row count. Keep the optional
-- ordinary LIMIT separately and never manufacture one for a budget-only tail.
parseMariaDBLimit ::
    QueryTailStyle ->
    P (Maybe (Located LimitClause), Maybe (Located OffsetClause), Maybe (Located Expr))
parseMariaDBLimit style = do
    budgetOnly <- (&&) <$> wordIsCurrent "ROWS" <*> wordIsAt 1 "EXAMINED"
    ordinary <- if budgetOnly then pure Nothing else Just <$> parseLimitClause
    offset <- parseOffsetAfterLimit style ordinary
    examined <- whenWord "ROWS" (expectWordCI "EXAMINED" *> parseMariaDBPaginationCount)
    pure (ordinary, offset, examined)

-- | Parse LIMIT forms; comma form is gated to dialects that support offset,count.
parseLimitClause :: P (Located LimitClause)
parseLimitClause = withLocated do
    sqlite <- (== TailSQLite) <$> asksGrammar (qryTailStyle . gramQuery)
    when sqlite $ do
        allRows <- wordIsCurrent "ALL"
        when allRows (unexpectedHere "SQLite LIMIT requires an expression")
    first <- parseExpr
    mComma <- matchTok TokComma
    mSecond <- case mComma of
        Just commaTok -> do
            _ <- requireSupport (qryLimitComma . gramQuery) (locSpan commaTok) "LIMIT offset, count"
            Just <$> parseExpr
        Nothing -> pure Nothing
    pure (LimitClause first mSecond (isJust mSecond) LimitRows)

parseDuckDBLimit :: P (Located LimitClause)
parseDuckDBLimit = withLocated do
    -- The keyword form takes an unsigned numeric token. The symbol form
    -- takes an expression; an interior percent sign is still modulo.
    firstToken <- peekTok
    keywordPercent <- wordIsAt 1 "PERCENT"
    case firstToken of
        Just (L sp (TokLiteral LitNumber raw)) | keywordPercent -> do
            requireDecimal sp raw
            _ <- advanceTok
            _ <- expectWordCI "PERCENT"
            pure (LimitClause (L sp (ExprLiteral (Literal LitNumber raw))) Nothing False LimitPercent)
        _ -> do
            allRows <- wordIsCurrent "ALL"
            value <- parseExprUntil atPercentSuffix
            suffix <- if allRows then pure Nothing else matchTok (TokOperator "%")
            when (isJust suffix) $
                case value of
                    L sp (ExprLiteral (Literal LitNumber raw)) -> requireDecimal sp raw
                    _ -> pure ()
            pure (LimitClause value Nothing False (if isJust suffix then LimitPercent else LimitRows))
    where
        requireDecimal sp raw =
            when (any (`BS.isPrefixOf` raw) ["0x", "0X", "0b", "0B"]) $
                throwParse ParseUnexpectedToken sp "DuckDB percentage LIMIT requires a decimal numeric literal here"
        atPercentSuffix =
            peekToken >>= \case
                Just (TokOperator "%") -> do
                    next <- fmap locValue <$> peekTokAt 1
                    offsetOrReturning <- (||) <$> wordIsAt 1 "OFFSET" <*> wordIsAt 1 "RETURNING"
                    onConflict <- (&&) <$> wordIsAt 1 "ON" <*> wordIsAt 2 "CONFLICT"
                    withData <- (&&) <$> wordIsAt 1 "WITH" <*> ((||) <$> wordIsAt 2 "DATA" <*> wordIsAt 2 "NO")
                    pure
                        ( offsetOrReturning
                            || onConflict
                            || withData
                            || next `elem` [Nothing, Just TokRParen, Just TokSemicolon]
                        )
                _ -> pure False

parseFetchClause :: SpannedToken -> P (Located FetchClause)
parseFetchClause tok =
    asksGrammar (qryFetchStyle . gramQuery) >>= \case
        FetchNone -> do
            dialect <- gets (dialectCanonicalName . psProfile)
            throwParse ParseUnsupported (locSpan tok) ("FETCH clause is not supported by " <> dialect)
        FetchOnly -> parseFetchSyntax tok (parseOptionalCount parseExpr) (expectWordCI "ONLY" $> Nothing)
        FetchOnlyOrWithTies ->
            parseFetchSyntax
                tok
                (parseOptionalCount (parseExpr >>= \expr -> requireRowCountAtom expr $> expr))
                parseOnlyOrWithTies
        FetchMariaDB -> parseFetchSyntax tok (parseOptionalCount parseMariaDBPaginationCount) parseOnlyOrWithTies
    where
        parseOptionalCount parseCount _ = do
            rowKeyword <- maybe False (wordIn ["ROW", "ROWS"]) <$> currentHeadWord
            endKeyword <- (||) <$> wordIsAt 1 "ONLY" <*> wordIsAt 1 "WITH"
            if rowKeyword && endKeyword
                then pure Nothing
                else Just <$> parseCount

parseClickHouseFetch :: SpannedToken -> P (Located FetchClause)
parseClickHouseFetch tok = parseFetchSyntax tok parseCount parseOnlyOrWithTies
    where
        parseCount direction = do
            when (asciiEqCI "FIRST" direction) $
                void $ whenWordTok "NEXT" \next ->
                    throwParse ParseUnexpectedToken (locSpan next) "cannot use FIRST and NEXT together"
            Just <$> parseExpr

parseFetchSyntax ::
    SpannedToken ->
    (ByteString -> P (Maybe (Located Expr))) ->
    P (Maybe ByteSpan) ->
    P (Located FetchClause)
parseFetchSyntax tok parseCount ending = do
    firstOrNext <- matchAnyWordCI ["FIRST", "NEXT"]
    count <- maybe (unexpectedHere "expected FIRST or NEXT after FETCH") (parseCount . snd) firstOrNext
    _ <- requireRows
    ties <- ending
    locatedSpanning (locSpan tok) (FetchClause count ties)

requireRows :: P (SpannedToken, ByteString)
requireRows =
    matchAnyWordCI ["ROW", "ROWS"] >>= maybe (unexpectedHere "expected ROW or ROWS") pure

-- MariaDB's LIMIT, OFFSET and FETCH counts use limit_option rather than
-- a general SQL expression; routine name binding is not resolved here.
parseMariaDBPaginationCount :: P (Located Expr)
parseMariaDBPaginationCount = do
    expr@(L sp node) <- parseExpr
    unless (valid node) $
        throwParse
            ParseUnexpectedToken
            sp
            "expected an unsigned integer, parameter marker, or routine variable"
    pure expr
    where
        valid = \case
            ExprLiteral (Literal LitNumber raw) ->
                let digits = BS.dropWhile (== 48) raw
                 in BS.all (\b -> b >= 48 && b <= 57) raw
                        && (BS.length digits < 20 || (BS.length digits == 20 && digits <= "18446744073709551615"))
            ExprParam ParamPositional "?" -> True
            ExprColumn (L _ (Name parts)) -> length parts <= 2
            _ -> False

parseOnlyOrWithTies :: P (Maybe ByteSpan)
parseOnlyOrWithTies = evalContT do
    onWord "ONLY" (pure Nothing)
    lift do
        withTok <- expectWordCI "WITH"
        _ <- expectWordCI "TIES"
        pure (Just (locSpan withTok))

-- PostgreSQL's select_fetch_first_value accepts c_expr and signed numeric
-- literals. DuckDB also requires parentheses around compound expressions here.
requireRowCountAtom :: Located Expr -> P ()
requireRowCountAtom (L sp expr) =
    unless (isAtom expr) $
        throwParse ParseUnexpectedToken sp "expected an expression atom or signed number before ROW/ROWS"
    where
        isAtom = \case
            ExprLiteral {} -> True
            ExprNull -> True
            ExprBoolean {} -> True
            ExprColumn {} -> True
            ExprQualifiedStar {} -> True
            ExprParam {} -> True
            ExprUnary op (L _ (ExprLiteral (Literal LitNumber _))) -> op `elem` [UnaryNegate, UnaryPositive]
            ExprCast style _ _ -> style `elem` [CastFunction, CastTryFunction, CastTreat]
            ExprTypedString {} -> True
            ExprUnicodeEscape {} -> True
            ExprSubscript {} -> True
            ExprField {} -> True
            ExprFieldStar {} -> True
            ExprCall {} -> True
            ExprSpecialFunc {} -> True
            ExprCase {} -> True
            ExprExists {} -> True
            ExprArray {} -> True
            ExprArrayQuery {} -> True
            ExprKeyValues {} -> True
            ExprTuple {} -> True
            ExprSubquery {} -> True
            ExprParen {} -> True
            ExprInterval {} -> True
            _ -> False

-- | Parse a @FOR UPDATE/SHARE/...@ locking clause.
parseForClause :: P (Located ForClause)
parseForClause = withLocated do
    forTok <- expectWordCI "FOR"
    _ <-
        requireSupport (lockSupported . qryRowLocking . gramQuery) (locSpan forTok) "FOR locking clause"
    strength <- evalContT do
        onWord "UPDATE" (pure ForUpdate)
        onWordTok "SHARE" \tok ->
            requireSupport (lockForShare . qryRowLocking . gramQuery) (locSpan tok) "FOR SHARE" $> ForShare
        onWordTok "NO" \tok -> do
            _ <-
                requireSupport
                    (lockForNoKeyUpdate . qryRowLocking . gramQuery)
                    (locSpan tok)
                    "FOR NO KEY UPDATE"
            expectWordsCI ["KEY", "UPDATE"] $> ForNoKeyUpdate
        lift do
            tok <- expectWordCI "KEY"
            _ <-
                requireSupport
                    (lockForKeyShare . qryRowLocking . gramQuery)
                    (locSpan tok)
                    "FOR KEY SHARE"
            expectWordCI "SHARE" $> ForKeyShare
    tables <-
        fromMaybe []
            <$> whenWordTok "OF" \ofTok ->
                requireSupport (lockOfTables . qryRowLocking . gramQuery) (locSpan ofTok) "FOR UPDATE/SHARE OF"
                    *> parseCommaSeparated parseName
    ForClause strength tables <$> parseLockWait

parseShareModeClause :: P (Located ForClause)
parseShareModeClause = withLocated do
    tok <- expectWordCI "LOCK"
    _ <- requireSupport (lockInShareMode . qryRowLocking . gramQuery) (locSpan tok) "LOCK IN SHARE MODE"
    expectWordsCI ["IN", "SHARE", "MODE"]
    -- MySQL's legacy form has no modifiers. MariaDB's grammar uses the
    -- same wait suffixes here as for its FOR UPDATE clause.
    allowsWait <- allowSupport (lockNumericWait . qryRowLocking . gramQuery)
    ForClause LockInShareMode [] <$> if allowsWait then parseLockWait else pure Nothing

parseLockWait :: P (Maybe (Located LockWait))
parseLockWait = evalContT do
    onWordTok "NOWAIT" \tok -> pure (Just (L (locSpan tok) LockNoWait))
    onWordTok "SKIP" \tok -> do
        _ <- expectWordCI "LOCKED"
        Just <$> locatedSpanning (locSpan tok) LockSkipLocked
    onWordTok "WAIT" \tok -> do
        _ <- requireSupport (lockNumericWait . qryRowLocking . gramQuery) (locSpan tok) "WAIT seconds"
        seconds <-
            peekTok >>= \case
                Just (L sp (TokLiteral LitNumber raw))
                    | BS.all (\b -> b >= 48 && b <= 57) raw ->
                        advanceTok $> L sp raw
                _ -> unexpectedHere "expected an unsigned integer after WAIT"
        Just <$> locatedSpanning (locSpan tok) (LockWaitSeconds seconds)
    pure Nothing
