{- | Query, CTE, SELECT, FROM/JOIN, and query-tail parsers.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L12823,#L13011): https://www.postgresql.org/docs/18/sql-select.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L9672): https://dev.mysql.com/doc/refman/8.4/en/select.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L8657): https://mariadb.com/kb/en/select/
- SQLite 3.53 (version-3.53.3, src/parse.y#L609): https://www.sqlite.org/lang_select.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221): https://duckdb.org/docs/1.5/sql/query_syntax/select
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserSelectQuery.cpp#L249,#L536,#L653, src/Parsers/ParserQueryWithOutput.cpp#L183): https://clickhouse.com/docs/sql-reference/statements/select
-}
module Occam.Frontend.Parser.Query (
    parseQuery,
    parseQueryRest,
    parseOptionalWith,
    parseFromClause,
    parseTableRef,
    parseValuesRows,
    parseSelectItem,
    parseLimitClause,
    parseSqliteIndexHint,
    parseSystemTimePoint,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (gets)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isDigit)
import Data.Either (partitionEithers)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.HashSet qualified as HashSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.AST.Statement
import Occam.Frontend.Context (unquoteNamePart)
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.SpecialFuncs (tryParseSpecialTableFunc)
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan)
import Occam.Parser.Dialect (dialectCanonicalName)
import Occam.Parser.Grammar (
    CollationStyle (..),
    CteTraversalStyle (..),
    ExprGrammar (exprCollationStyle),
    FetchStyle (..),
    GrammarProfile (..),
    GroupByModifierStyle (..),
    LateralStyle (..),
    QueryGrammar (..),
    QueryTailStyle (..),
    RowLockingGrammar (..),
    SelectIntoMode (..),
    SelectTrailingCommaRule (..),
    SetOperationStyle (..),
    Support,
    TableSampleStyle (..),
    TableValuedFuncPolicy (..),
    ValuesRowStyle (..),
    isSupported,
 )

-- ---------------------------------------------------------------------------
-- WITH and queries
-- ---------------------------------------------------------------------------

-- | Parse an optional @WITH [RECURSIVE]@ clause.
parseOptionalWith :: P (Maybe (Located WithClause))
parseOptionalWith = whenWordTok "WITH" \tok -> do
    recursive <- isJust <$> matchWordCI "RECURSIVE"
    ctes <- parseCommaSeparated (parseCte recursive)
    locatedSpanning (locSpan tok) (WithClause recursive ctes)

parseCte :: Bool -> P (Located Cte)
parseCte recursive = withLocated do
    namePart <- parseNamePart
    cols <- parseOptionalColumnNames
    _ <- expectWordCI "AS"
    materialized <- parseMaterializedHint
    body <- inParens $ inSubqueryP $ withLocated do
        mHead <- currentHeadWord
        if maybe False (wordIn ["INSERT", "UPDATE", "DELETE", "MERGE"]) mHead
            then CteStatement <$> parseStatementHook
            else
                if maybe False (asciiEqCI "WITH") mHead
                    then do
                        stmt <- parseStatementHook
                        case locValue stmt of
                            StatementQuery q -> pure (CteQuery q)
                            _ -> pure (CteStatement stmt)
                    else CteQuery <$> parseQuery
    traversal <- asksGrammar (qryCteTraversal . gramQuery)
    search <- whenWordTok "SEARCH" \tok -> do
        unless (traversal == CteTraversalPostgreSQL) $
            throwParse ParseUnsupported (locSpan tok) "CTE SEARCH is not supported in this dialect"
        order <- evalContT do
            onWord "BREADTH" (pure CteSearchBreadthFirst)
            lift (expectWordCI "DEPTH" $> CteSearchDepthFirst)
        expectWordsCI ["FIRST", "BY"]
        by <- parseCommaSeparated parseNamePart
        column <- expectWordCI "SET" *> parseNamePart
        locatedSpanning (locSpan tok) (CteSearch order by column)
    cycleClause <- whenWordTok "CYCLE" \tok -> case traversal of
        CteTraversalNone ->
            throwParse ParseUnsupported (locSpan tok) "CTE CYCLE is not supported in this dialect"
        CteTraversalPostgreSQL -> do
            keys <- parseCommaSeparated parseNamePart
            mark <- expectWordCI "SET" *> parseNamePart
            values <- whenWord "TO" ((,) <$> parseCycleValue <*> (expectWordCI "DEFAULT" *> parseCycleValue))
            path <- expectWordCI "USING" *> parseNamePart
            locatedSpanning (locSpan tok) (PostgreSQLCteCycle keys mark values path)
        CteTraversalMariaDB -> do
            unless recursive $
                throwParse ParseUnexpectedToken (locSpan tok) "CYCLE ... RESTRICT requires WITH RECURSIVE"
            case locValue body of
                CteStatement _ ->
                    throwParse ParseUnexpectedToken (locSpan tok) "CYCLE ... RESTRICT requires a CTE query body"
                CteQuery _ -> pure ()
            keys <- nonEmptyList parseRestrictKey
            _ <- expectWordCI "RESTRICT"
            locatedSpanning (locSpan tok) (MariaDBCteCycleRestrict keys)
    pure (Cte namePart cols materialized body search cycleClause)
    where
        parseRestrictKey = do
            key <- parseNamePart
            case locValue key of
                NamePart raw False
                    | wordIn ["RESTRICT", "SELECT", "SET", "USING"] raw ->
                        throwParse ParseUnexpectedToken (locSpan key) "expected a CYCLE output column"
                _ -> pure key

        parseCycleValue = do
            value <- parseExpr
            case locValue value of
                ExprLiteral _ -> pure value
                ExprBoolean _ -> pure value
                ExprNull -> pure value
                ExprTypedString _ _ -> pure value
                _ -> throwParse ParseUnexpectedToken (locSpan value) "expected a constant in CTE CYCLE"

parseMaterializedHint :: P (Maybe MaterializedHint)
parseMaterializedHint = evalContT do
    onWordTok "MATERIALIZED" \tok ->
        requireSupport (qryCteMaterialized . gramQuery) (locSpan tok) "CTE AS MATERIALIZED"
            $> Just Materialized
    onWordTok "NOT" \notTok -> do
        materializedTok <- expectWordCI "MATERIALIZED"
        let span' = mergeSpan (locSpan notTok) (locSpan materializedTok)
        requireSupport (qryCteNotMaterialized . gramQuery) span' "CTE AS NOT MATERIALIZED"
            $> Just NotMaterialized
    pure Nothing

-- | Parse a complete query, including an optional WITH clause.
parseQuery :: P (Located Query)
parseQuery = do
    start <- currentSpan
    mWith <- parseOptionalWith
    parseQueryRest start mWith

-- | Parse a query body and tail after an already-parsed optional WITH clause.
parseQueryRest :: ByteSpan -> Maybe (Located WithClause) -> P (Located Query)
parseQueryRest start mWith = do
    body <- parseQueryBody
    tailInfo <- parseQueryTail (locValue body)
    bodyWithInto <- case queryTailInto tailInfo of
        Nothing -> pure body
        Just into -> case locValue body of
            QueryBodySelect core
                | isJust (selectInto core) ->
                    throwParse ParseUnexpectedToken (locSpan into) "duplicate SELECT INTO clause"
                | otherwise -> locatedSpanning (locSpan body) (QueryBodySelect core {selectInto = Just into})
            _ -> throwParse ParseUnsupported (locSpan into) "trailing INTO requires a SELECT query"
    locatedSpanning
        start
        Query
            { queryWith = mWith
            , queryBody = bodyWithInto
            , queryOrderBy = queryTailOrder tailInfo
            , queryLimit = queryTailLimit tailInfo
            , queryLimitBy = queryTailLimitBy tailInfo
            , queryOffset = queryTailOffset tailInfo
            , queryFetch = queryTailFetch tailInfo
            , queryFor = queryTailFor tailInfo
            , querySettings = queryTailSettings tailInfo
            , queryFormat = queryTailFormat tailInfo
            }

data QueryTailInfo = QueryTailInfo
    { queryTailOrder :: !(Maybe (Located QueryOrdering))
    , queryTailLimit :: !(Maybe (Located LimitClause))
    , queryTailLimitBy :: !(Maybe (Located LimitByClause))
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
    (limitClause, limitBy, offset, fetch) <- parsePagination style
    forM_ limitClause \(L _ lim) -> case limitMode lim of
        LimitWithTies sp -> checkLimitWithTies body order sp
        _ -> pure ()
    when (style == TailClickHouse) do
        let explicitOffset = offset >>= \o -> o <$ offsetRowKeyword (locValue o)
            newPagination = fmap locSpan explicitOffset <|> fmap locSpan fetch
        forM_ newPagination $ checkClickHousePaginationScope body
        forM_ (fetch >>= fetchWithTies . locValue) $ requireTieOrder "FETCH" order
    intoBeforeLocks <- if style == TailMySQL then parseInto else pure Nothing
    locks <- if null earlyLocks then parseLocks style else pure earlyLocks
    into <- if isJust intoBeforeLocks then pure intoBeforeLocks else parseInto
    (settings, format) <- do
        firstSettings <- parseSettings
        fmt <- whenWordTok "FORMAT" \tok ->
            requireSupport (qryFormat . gramQuery) (locSpan tok) "FORMAT clause" *> parseNamePart
        settings <- if isJust fmt && isNothing firstSettings then parseSettings else pure firstSettings
        pure (settings, fmt)
    pure (QueryTailInfo order limitClause limitBy offset fetch locks settings format into)
    where
        selectHasSuffixRollup (QueryBodySelect core) =
            Just GroupByWithRollup == (locValue <$> (selectGrouping core >>= groupByExpansion . locValue))
        -- MariaDB binds the tail of bare parentheses back to their SELECT.
        -- A tail already written inside the parentheses makes an outer ORDER
        -- BY use a derived scope instead, as do compound queries.
        selectHasSuffixRollup (QueryBodyParen (L _ q)) =
            isNothing (queryOrderBy q)
                && isNothing (queryLimit q)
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
    P
        ( Maybe (Located LimitClause)
        , Maybe (Located LimitByClause)
        , Maybe (Located OffsetClause)
        , Maybe (Located FetchClause)
        )
parsePagination style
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
                pure (fst <$> globalLimit, Just limitBy, globalLimit >>= snd, fetch)
            Just (Right (limitClause, offset)) -> do
                rejectFetchAfterLimit
                pure (Just limitClause, Nothing, offset, Nothing)
            Nothing -> do
                offset <- parseOffset style
                fetch <- whenWordTok "FETCH" \tok -> do
                    when (any (isNothing . offsetRowKeyword . locValue) offset) $
                        throwParse ParseUnexpectedToken (locSpan tok) "OFFSET requires ROW or ROWS before FETCH"
                    parseClickHouseFetch tok
                when (isJust fetch || any (isJust . offsetRowKeyword . locValue) offset) rejectLimitAfterFetch
                pure (Nothing, Nothing, offset, fetch)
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
        pure (limitClause, Nothing, offset, fetch)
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
            if style == TailClickHouse then parseOffsetWith (const (pure Nothing)) else parseOffset style
    _ -> pure Nothing

parseOffset :: QueryTailStyle -> P (Maybe (Located OffsetClause))
parseOffset style = parseOffsetWith \expr -> do
    let atom = style `elem` [TailPostgreSQL, TailDuckDB]
    if atom || style == TailClickHouse
        then do
            rows <- matchAnyWordCI ["ROW", "ROWS"]
            when atom $ traverse_ (const (requireRowCountAtom expr)) rows
            pure (locSpan . fst <$> rows)
        else pure Nothing

parseOffsetWith :: (Located Expr -> P (Maybe ByteSpan)) -> P (Maybe (Located OffsetClause))
parseOffsetWith parseRows = whenWordTok "OFFSET" \tok -> do
    expr <- parseExpr
    rows <- parseRows expr
    locatedSpanning (locSpan tok) (OffsetClause expr rows)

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
            (== Just (TokOperator "%")) <$> peekToken >>= \case
                False -> pure False
                True -> do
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

parseFetchClause :: SpannedToken -> P (Located FetchClause)
parseFetchClause tok =
    asksGrammar (qryFetchStyle . gramQuery) >>= \case
        FetchNone -> do
            dialect <- gets (dialectCanonicalName . psProfile)
            throwParse ParseUnsupported (locSpan tok) ("FETCH clause is not supported by " <> dialect)
        FetchOnly -> parseFetchSyntax tok parseAnsiCount (expectWordCI "ONLY" $> Nothing)
        FetchOnlyOrWithTies -> parseFetchSyntax tok parseAnsiCount parseOnlyOrWithTies
    where
        parseAnsiCount _ = do
            rowKeyword <- maybe False (wordIn ["ROW", "ROWS"]) <$> currentHeadWord
            endKeyword <- (||) <$> wordIsAt 1 "ONLY" <*> wordIsAt 1 "WITH"
            if rowKeyword && endKeyword
                then pure Nothing
                else do
                    expr <- parseExpr
                    requireRowCountAtom expr
                    pure (Just expr)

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
    rows <- matchAnyWordCI ["ROW", "ROWS"]
    when (isNothing rows) (unexpectedHere "expected ROW or ROWS in FETCH")
    ties <- ending
    locatedSpanning (locSpan tok) (FetchClause count ties)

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
            ExprStruct {} -> True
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

parseQueryBody :: P (Located QueryBody)
parseQueryBody = do
    style <- asksGrammar (qrySetOperationStyle . gramQuery)
    case style of
        SetOperationsSQLite -> parseOperations style ["UNION", "INTERSECT", "EXCEPT"] parseQueryPrimary
        _ ->
            parseOperations style ["UNION", "EXCEPT"] (parseOperations style ["INTERSECT"] parseQueryPrimary)
    where
        parseOperations style operators operand = operand >>= loop
            where
                loop lhs =
                    matchAnyWordCI operators >>= \case
                        Nothing -> pure lhs
                        Just (_, word) -> do
                            when (style == SetOperationsSQLite) $
                                case lhs of
                                    L (ByteSpan s _) (QueryBodyParen _) ->
                                        throwParse
                                            ParseUnexpectedToken
                                            (ByteSpan s (s + 1))
                                            "SQLite compound operands cannot be parenthesized"
                                    _ -> pure ()
                            let op = case asciiUpperBS word of
                                    "UNION" -> SetUnion
                                    "INTERSECT" -> SetIntersect
                                    _ -> SetExcept
                            quantifier <- parseSetQuantifier style op
                            byName <-
                                if style == SetOperationsDuckDB && op == SetUnion
                                    then isJust <$> whenWord "BY" (expectWordCI "NAME")
                                    else pure False
                            when (style == SetOperationsSQLite) $ do
                                startsParen <- (== Just TokLParen) <$> peekToken
                                when startsParen $
                                    unexpectedHere "SQLite compound operands cannot be parenthesized"
                            rhs <- operand
                            let operation = if byName then SetUnionByName else op
                            loop (L (mergeSpan (locSpan lhs) (locSpan rhs)) (QueryBodySet operation quantifier lhs rhs))

parseSetQuantifier :: SetOperationStyle -> SetOperator -> P SetQuantifier
parseSetQuantifier SetOperationsSQLite op
    | op == SetUnion = maybe SetDefault (const SetAll) <$> matchWordCI "ALL"
    | otherwise = pure SetDefault
parseSetQuantifier _ _ = evalContT do
    onWord "ALL" (pure SetAll)
    onWord "DISTINCT" (pure SetDistinct)
    pure SetDefault

parseQueryPrimary :: P (Located QueryBody)
parseQueryPrimary = evalContT do
    onWordTok "SELECT" \tok -> locatedSpanning (locSpan tok) . QueryBodySelect =<< parseSelectCore
    onWordTok "VALUES" \tok -> locatedSpanning (locSpan tok) . QueryBodyValues =<< parseValueRows
    onWordTok "TABLE" \tok -> do
        _ <- requireSupport (qryStandaloneTable . gramQuery) (locSpan tok) "standalone TABLE query"
        (name, onlyFlag) <-
            parseRelationExprIfSupported (qryFromOnly . gramQuery) (qryFromDescendantStar . gramQuery)
        locatedSpanning (locSpan tok) (QueryBodyTable name onlyFlag)
    onWordTok "FROM" \tok -> do
        _ <- requireSupport (qryFromFirst . gramQuery) (locSpan tok) "FROM-first query"
        fromClause <- parseFromClauseIn QueryTableRef
        (quantifier, modifiers, items) <-
            fromMaybe (SelectDefault, [], []) <$> whenWord "SELECT" parseProjection
        core <- parseSelectCoreTail quantifier modifiers items Nothing (Just fromClause)
        locatedSpanning (locSpan tok) (QueryBodyFrom core)
    lift do
        peekToken >>= \case
            Just TokLParen -> withLocated (QueryBodyParen <$> inParens parseQuery)
            _ -> unexpectedHere "expected SELECT, VALUES, TABLE, or a parenthesized query"

-- | Parse @VALUES@ rows; MySQL requires @ROW(...)@, other dialects use parentheses.
parseValuesRows :: P [[Located Expr]]
parseValuesRows = expectWordCI "VALUES" *> parseValueRows

parseValueRows :: P [[Located Expr]]
parseValueRows = do
    rowStyle <- asksGrammar (qryValuesStyle . gramQuery)
    case rowStyle of
        ValuesMySQLRowKeyword -> parseCommaSeparated parseMySQLRow
        ValuesParenRow -> parseCommaSeparated (parseParenList parseExpr)
    where
        parseMySQLRow = do
            _ <- expectWordCI "ROW"
            inParens (parseOptionalCommaList parseExpr)

parseGroupByClause :: P GroupByClause
parseGroupByClause = do
    grammar <- asksGrammar gramQuery
    let style = qryGroupByModifierStyle grammar
    prefixRollup <-
        if style == GroupByMySQLRollup then groupingKeywordBeforeParen "ROLLUP" else pure False
    if prefixRollup
        then do
            tok <- expectWordCI "ROLLUP"
            items <- parseParenList (parseGroupByItem style)
            hasSuffix <- isJust <$> peekGroupByModifier
            when hasSuffix $
                unexpectedHere "ROLLUP(...) is a complete GROUP BY clause without WITH modifiers"
            pure
                ( GroupByClause
                    (GroupByExpressions Nothing items)
                    (Just (L (locSpan tok) GroupByPrefixRollup))
                    Nothing
                )
        else do
            keys <- parseGroupByKeys style (qryGroupByQuantifier grammar)
            parseGroupByModifiers style (GroupByClause keys Nothing Nothing)

parseGroupByKeys :: GroupByModifierStyle -> Support -> P GroupByKeys
parseGroupByKeys style quantifierSupport =
    if isSupported quantifierSupport
        then do
            quantifier <- evalContT do
                onWordTok "ALL" (\tok -> pure (Just (L (locSpan tok) GroupByKeepDuplicates)))
                onWordTok "DISTINCT" (\tok -> pure (Just (L (locSpan tok) GroupByDropDuplicates)))
                pure Nothing
            when (isJust quantifier) do
                word <- currentHeadWord
                when (maybe False (\w -> isSelectClauseWord w || wordIn ["ALL", "DISTINCT"] w) word) $
                    unexpectedHere "expected a grouping expression after the quantifier"
            GroupByExpressions quantifier <$> parseCommaSeparated (parseGroupByItem style)
        else evalContT do
            onWordTok "ALL" \tok -> do
                _ <- requireSupport (qryGroupByAll . gramQuery) (locSpan tok) "standalone GROUP BY ALL"
                pure GroupByAllProjection
            lift (GroupByExpressions Nothing <$> parseCommaSeparated (parseGroupByItem style))

data GroupByModifier
    = ExpandGroups !GroupByExpansion
    | IncludeTotals
    deriving (Eq)

parseGroupByModifiers :: GroupByModifierStyle -> GroupByClause -> P GroupByClause
parseGroupByModifiers style = go
    where
        go clause =
            peekGroupByModifier >>= \case
                Nothing -> pure clause
                Just modifier -> do
                    withTok <- expectWordCI "WITH"
                    let start = locSpan withTok
                    unless (supportsModifier modifier) $
                        throwParse
                            ParseUnsupported
                            start
                            ( if style == GroupByNoModifiers
                                then "GROUP BY WITH ROLLUP, CUBE, or TOTALS is not supported in this dialect"
                                else "this GROUP BY WITH modifier is not supported in this dialect"
                            )
                    end <- locSpan <$> advanceTok
                    let suffixSpan = mergeSpan start end
                        keys = case groupByKeys clause of
                            GroupByAllProjection -> []
                            GroupByExpressions _ items -> items
                    next <- case modifier of
                        IncludeTotals -> do
                            when (isJust (groupByTotals clause)) $
                                throwParse ParseUnexpectedToken start "duplicate GROUP BY WITH TOTALS"
                            when (any isGroupingSets keys) $
                                throwParse ParseUnsupported start "WITH TOTALS cannot be combined with GROUPING SETS"
                            pure clause {groupByTotals = Just suffixSpan}
                        ExpandGroups expansion -> do
                            when ((locValue <$> groupByExpansion clause) == Just expansion) $
                                throwParse ParseUnexpectedToken start "duplicate GROUP BY expansion"
                            when (isJust (groupByExpansion clause) || any isGroupingConstruct keys) $
                                throwParse
                                    ParseUnsupported
                                    start
                                    "WITH ROLLUP or CUBE cannot be combined with another grouping expansion"
                            pure clause {groupByExpansion = Just (L suffixSpan expansion)}
                    go next

        supportsModifier modifier = case style of
            GroupByNoModifiers -> False
            GroupByMySQLRollup -> modifier == ExpandGroups GroupByWithRollup
            GroupByMariaDBRollup -> modifier == ExpandGroups GroupByWithRollup
            GroupByClickHouseModifiers -> True

        isGroupingSets (L _ (GroupByGroupingSets _)) = True
        isGroupingSets _ = False
        isGroupingConstruct (L _ item) = case item of
            GroupByGroupingSets _ -> True
            GroupByRollup _ -> True
            GroupByCube _ -> True
            _ -> False

-- Only these keyword pairs belong to grouping; leave other WITHs to their
-- enclosing grammar (e.g. CREATE TABLE ... AS SELECT ... WITH NO DATA).
peekGroupByModifier :: P (Maybe GroupByModifier)
peekGroupByModifier = do
    with <- wordIsCurrent "WITH"
    next <- peekTokAt 1
    pure $ case next >>= headWordOf . locValue of
        Just word
            | with && asciiEqCI word "ROLLUP" -> Just (ExpandGroups GroupByWithRollup)
            | with && asciiEqCI word "CUBE" -> Just (ExpandGroups GroupByWithCube)
            | with && asciiEqCI word "TOTALS" -> Just IncludeTotals
        _ -> Nothing

parseGroupByItem :: GroupByModifierStyle -> P (Located GroupByItem)
parseGroupByItem style = do
    isGroupingSets <- (&&) <$> wordIsCurrent "GROUPING" <*> wordIsAt 1 "SETS"
    isRollup <- groupingKeywordBeforeParen "ROLLUP"
    isCube <- groupingKeywordBeforeParen "CUBE"
    if isGroupingSets || isRollup || isCube
        then evalContT do
            onWordTok "GROUPING" \tok -> do
                _ <- expectWordCI "SETS"
                groupingConstruct tok "GROUPING SETS" GroupByGroupingSets
            onWordTok "ROLLUP" \tok -> groupingConstruct tok "ROLLUP" GroupByRollup
            onWordTok "CUBE" \tok -> groupingConstruct tok "CUBE" GroupByCube
            lift (unexpectedHere "expected GROUPING SETS, ROLLUP, or CUBE")
        else do
            expr <- parseExpr
            case style of
                GroupByMySQLRollup -> mysqlFamilyKey expr
                GroupByMariaDBRollup -> do
                    mk <- currentSpan
                    parseSortDirection >>= \case
                        Just dir -> do
                            _ <- mysqlFamilyKey expr
                            locatedSpanning (locSpan expr) (GroupByDirected expr (L mk dir))
                        Nothing -> mysqlFamilyKey expr
                _ -> pure (groupByItemFromExpr expr)
    where
        groupingConstruct tok what ctor = do
            _ <- requireSupport (qryGroupingSetsCubeRollup . gramQuery) (locSpan tok) what
            items <- parseParenList (parseGroupByItem style)
            locatedSpanning (locSpan tok) (ctor items)

        mysqlFamilyKey expr = case groupByItemFromExpr expr of
            L sp (GroupByParens []) -> throwParse ParseUnexpectedToken sp "expected a grouping expression"
            item -> pure item

groupingKeywordBeforeParen :: ByteString -> P Bool
groupingKeywordBeforeParen keyword = do
    current <- wordIsCurrent keyword
    mnext <- peekTokAt 1
    pure (current && maybe False ((== TokLParen) . locValue) mnext)

{- | Normalise parenthesised expressions into structural grouping sets so
@()@ and @(a, b)@ survive as grouping constructs rather than expression
wrappers.
-}
groupByItemFromExpr :: Located Expr -> Located GroupByItem
groupByItemFromExpr expr =
    case locValue expr of
        ExprParen inner -> L (locSpan expr) (GroupByParens [groupByItemFromExpr inner])
        ExprTuple items -> L (locSpan expr) (GroupByParens (map groupByItemFromExpr items))
        _ -> L (locSpan expr) (GroupByExpr expr)

parseSelectCore :: P SelectCore
parseSelectCore = do
    (quantifier, modifiers, items) <- parseProjection
    into <- whenWordTok "INTO" parseSelectInto
    fromClause <- whenWord "FROM" (parseFromClauseIn QueryTableRef)
    parseSelectCoreTail quantifier modifiers items into fromClause

parseProjection :: P (SelectQuantifier, [Located MySQLSelectModifier], [Located SelectItem])
parseProjection = do
    mysqlOptions <- allowSupport (qryMySQLSelectModifiers . gramQuery)
    (quantifier, modifiers) <-
        if mysqlOptions then parseMySQLSelectModifiers else (,[]) <$> parseSelectQuantifier
    items <- parseSelectItems quantifier
    pure (quantifier, modifiers, items)

-- Both servers parse an option list, not the display order in the manuals.
-- Same-policy repetitions are legal; only ALL versus DISTINCT conflicts.
parseMySQLSelectModifiers :: P (SelectQuantifier, [Located MySQLSelectModifier])
parseMySQLSelectModifiers = go SelectDefault []
    where
        go quantifier acc =
            peekTok >>= \case
                Just (L sp tok)
                    | Just name <- headWordOf tok
                    , Just (modifier, policy) <- option name -> do
                        _ <- advanceTok
                        let next = fromMaybe quantifier policy
                        when (quantifier /= SelectDefault && quantifier /= next) $
                            throwParse ParseUnexpectedToken sp "ALL and DISTINCT cannot be combined in SELECT"
                        go next (L sp modifier : acc)
                Just (L sp tok)
                    | quantifier == SelectDistinct
                    , Just name <- headWordOf tok
                    , asciiEqCI "ON" name ->
                        throwParse ParseUnsupported sp "DISTINCT ON is not supported in MySQL-family SELECT"
                _ -> pure (quantifier, reverse acc)
        option name
            | asciiEqCI "ALL" name = Just (MySQLSelectAll, Just SelectAll)
            | asciiEqCI "DISTINCT" name = Just (MySQLSelectDistinct, Just SelectDistinct)
            | asciiEqCI "DISTINCTROW" name = Just (MySQLSelectDistinctRow, Just SelectDistinct)
            | asciiEqCI "STRAIGHT_JOIN" name = Just (MySQLSelectStraightJoin, Nothing)
            | otherwise = Nothing

parseSelectCoreTail ::
    SelectQuantifier ->
    [Located MySQLSelectModifier] ->
    [Located SelectItem] ->
    Maybe (Located SelectInto) ->
    Maybe FromClause ->
    P SelectCore
parseSelectCoreTail quantifier modifiers items into fromClause = do
    prewhereExpr <- whenWordTok "PREWHERE" \tok ->
        requireSupport (qryPrewhere . gramQuery) (locSpan tok) "PREWHERE"
            *> (parseExpr >>= locatedSpanning (locSpan tok))
    whereExpr <- whenWord "WHERE" parseExpr
    groupBy <- whenWord "GROUP" (expectWordCI "BY" *> withLocated parseGroupByClause)
    havingExpr <- whenWord "HAVING" parseExpr
    windows <- fromMaybe [] <$> whenWord "WINDOW" (parseCommaSeparated parseWindowDef)
    qualifyExpr <- whenWordTok "QUALIFY" \tok ->
        requireSupport (qryQualify . gramQuery) (locSpan tok) "QUALIFY"
            *> (parseExpr >>= locatedSpanning (locSpan tok))
    sample <- parseUsingSample
    pure
        SelectCore
            { selectQuantifier = quantifier
            , selectMySQLModifiers = modifiers
            , selectItems = items
            , selectInto = into
            , selectFrom = fromClause
            , selectWhere = whereExpr
            , selectPrewhere = prewhereExpr
            , selectGrouping = groupBy
            , selectHaving = havingExpr
            , selectWindows = windows
            , selectQualify = qualifyExpr
            , selectSample = sample
            }

-- | A DuckDB SELECT suffix, distinct from a relation's TABLESAMPLE clause.
startsUsingSample :: P Bool
startsUsingSample = (&&) <$> wordIsCurrent "USING" <*> wordIsAt 1 "SAMPLE"

parseUsingSample :: P (Maybe (Located QuerySample))
parseUsingSample = do
    starts <- startsUsingSample
    if not starts
        then pure Nothing
        else whenWordTok "USING" \tok -> do
            _ <- expectWordCI "SAMPLE"
            _ <- requireSupport (qryUsingSample . gramQuery) (locSpan tok) "USING SAMPLE"
            parseDuckDBSampleSpec >>= locatedSpanning (locSpan tok)

-- | DuckDB uses the same tablesample_entry production in both sample clauses.
parseDuckDBSampleSpec :: P QuerySample
parseDuckDBSampleSpec =
    peekToken >>= \case
        Just (TokLiteral LitNumber _) -> do
            size <- withLocated parseSize
            options <- whenTok TokLParen do
                method <- parseMethod
                checkMethod size method
                seed <- whenTok TokComma parseSeed
                _ <- expectTok TokRParen
                pure (method, seed)
            pure (QuerySampleInline size options)
        Just TokLParen -> parseParenthesized Nothing
        _ -> parseMethod >>= parseParenthesized . Just
    where
        parseParenthesized method = do
            size <- inParens (withLocated parseSize)
            traverse_ (checkMethod size) method
            seed <- whenWord "REPEATABLE" (inParens parseSeed)
            pure (QuerySampleParenthesized method size seed)
        checkMethod (L _ (SampleSize _ unit)) (L sp method) =
            when (fmap locValue unit /= Just SamplePercent && method /= SampleReservoir) $
                throwParse ParseUnexpectedToken sp "only RESERVOIR sampling accepts a row count"
        parseSize = do
            amount <-
                parseNumber (\c -> isDigit c || c `elem` ("_.Ee+-" :: String)) "expected a decimal sample size"
            unit <- evalContT do
                onWordTok "PERCENT" (pure . Just . (\t -> L (locSpan t) SamplePercent))
                onWordTok "ROWS" (pure . Just . (\t -> L (locSpan t) SampleRows))
                exitIfJust (matchTok (TokOperator "%")) (pure . Just . (\t -> L (locSpan t) SamplePercent))
                pure Nothing
            pure (SampleSize amount unit)
        parseMethod = do
            L sp part <- parseNamePart
            let at = pure . L sp
            case T.toUpper (unquoteNamePart part) of
                "SYSTEM" -> at SampleSystem
                "BERNOULLI" -> at SampleBernoulli
                "RESERVOIR" -> at SampleReservoir
                _ -> throwParse ParseUnexpectedToken sp "expected SYSTEM, BERNOULLI, or RESERVOIR"
        parseSeed = parseNumber (\c -> isDigit c || c == '_') "expected an unsigned integer sample seed"
        parseNumber charOk msg =
            peekTok >>= \case
                Just (L sp (TokLiteral LitNumber raw))
                    | BSC.all charOk raw -> advanceTok $> L sp raw
                _ -> unexpectedHere msg

-- | Parse a PostgreSQL table destination or a MySQL/MariaDB variable list.
parseSelectInto :: SpannedToken -> P (Located SelectInto)
parseSelectInto tok = do
    subDepth <- gets psSubqueryDepth
    when (subDepth > 0) do
        _ <-
            requireSupport (qrySelectIntoInSubquery . gramQuery) (locSpan tok) "SELECT ... INTO in subqueries"
        pure ()
    mode <- asksGrammar (qrySelectIntoMode . gramQuery)
    destination <- case mode of
        SelectIntoNone ->
            throwParse ParseUnsupported (locSpan tok) "SELECT INTO is not supported"
        SelectIntoVariables -> do
            targets <- parseCommaSeparated parseIntoTarget
            pure $ case partitionEithers targets of
                (userVars, []) -> SelectIntoUserVars userVars
                (_, firstSpVar : _) ->
                    SelectInto (L (locSpan firstSpVar) (Name [firstSpVar])) SelectIntoPersistent False
        SelectIntoTable -> do
            scope <- evalContT do
                onWords ["TEMP", "TEMPORARY"] \_ _ -> pure SelectIntoTemporary
                onWord "UNLOGGED" (pure SelectIntoUnlogged)
                pure SelectIntoPersistent
            tableKeyword <- isJust <$> matchWordCI "TABLE"
            table <- parseName
            pure (SelectInto table scope tableKeyword)
    locatedSpanning (locSpan tok) destination
    where
        parseIntoTarget :: P (Either (Located ByteString) (Located NamePart))
        parseIntoTarget =
            peekTok >>= \case
                Just (L sp (TokUserVar raw)) -> advanceTok $> Left (L sp raw)
                Just mt@(L sp (TokWord wt)) -> do
                    bare <- tokenStartsBareAliasP (Just mt)
                    if isJust (wordQuote wt) || (bare && not (wordIn ["OUTFILE", "DUMPFILE"] (wordRaw wt)))
                        then advanceTok $> Right (L sp (NamePart (wordRaw wt) (isJust (wordQuote wt))))
                        else unexpectedHere "expected a variable in SELECT INTO"
                _ -> unexpectedHere "expected a variable in SELECT INTO"

parseSelectQuantifier :: P SelectQuantifier
parseSelectQuantifier = evalContT do
    onWord "ALL" (pure SelectAll)
    onWord "DISTINCT" $ evalContT do
        onWordTok "ON" \tok -> do
            _ <- requireSupport (qryDistinctOn . gramQuery) (locSpan tok) "DISTINCT ON"
            SelectDistinctOn <$> parseParenList parseExpr
        pure SelectDistinct
    pure SelectDefault

parseSelectItems :: SelectQuantifier -> P [Located SelectItem]
parseSelectItems quantifier = do
    allowEmpty <- allowSupport (qryEmptySelectList . gramQuery)
    mt <- peekTok
    atEnd <- maybe (pure True) isSelectListEnd mt
    atOuterTail <-
        if allowEmpty && not atEnd
            then startsEmptySelectOuterTail
            else pure False
    if atEnd || atOuterTail
        then
            -- PostgreSQL's opt_target_list is used for SELECT and SELECT ALL,
            -- but not after DISTINCT or DISTINCT ON. Never recover a bad item
            -- or a comma by taking the empty-list branch.
            if allowEmpty && (quantifier == SelectDefault || quantifier == SelectAll)
                then pure []
                else unexpectedHere "expected a projection expression"
        else do
            item <- parseSelectItem
            (item :) <$> go (isJust (selectItemAlias (locValue item)))
    where
        go lastHadAlias =
            matchTok TokComma >>= \case
                Nothing -> pure []
                Just _ -> do
                    trailingRule <- asksGrammar (qryTrailingComma . gramQuery)
                    let trailing = case trailingRule of
                            TrailingCommaNever -> False
                            TrailingCommaAlways -> True
                            TrailingCommaUnaliasedOnly -> not lastHadAlias
                    mt <- peekTok
                    listEnd <- maybe (pure False) isSelectListEnd mt
                    if listEnd
                        then
                            if trailing
                                then pure []
                                else unexpectedHere "expected a projection expression"
                        else do
                            item <- parseSelectItem
                            (item :) <$> go (isJust (selectItemAlias (locValue item)))
        isSelectListEnd (L _ TokRParen) = pure True
        isSelectListEnd (L _ tok) = maybe (pure False) isSelectClauseWordP (headWordOf tok)

{- | These PostgreSQL tokens can terminate the query inside an enclosing
CREATE ... AS or INSERT. The enclosing parser must consume and validate
the clause; a standalone SELECT followed by these tokens is still invalid.
-}
startsEmptySelectOuterTail :: P Bool
startsEmptySelectOuterTail = do
    withData <- (&&) <$> wordIsCurrent "WITH" <*> ((||) <$> wordIsAt 1 "DATA" <*> wordIsAt 1 "NO")
    onConflict <- (&&) <$> wordIsCurrent "ON" <*> wordIsAt 1 "CONFLICT"
    returning <- wordIsCurrent "RETURNING"
    pure (withData || onConflict || returning)

isSelectClauseWordP :: ByteString -> P Bool
isSelectClauseWordP w
    | isSelectClauseWord w = pure True
    | otherwise = do
        qry <- asksGrammar gramQuery
        pure $ case asciiUpperBS w of
            "PREWHERE" -> isSupported (qryPrewhere qry)
            "QUALIFY" -> isSupported (qryQualify qry)
            "SETTINGS" -> isSupported (qrySettings qry)
            _ -> False

isSelectClauseWord :: ByteString -> Bool
isSelectClauseWord =
    wordIn
        [ "FROM"
        , "WHERE"
        , "GROUP"
        , "HAVING"
        , "WINDOW"
        , "ORDER"
        , "LIMIT"
        , "OFFSET"
        , "FETCH"
        , "FOR"
        , "UNION"
        , "INTERSECT"
        , "EXCEPT"
        , "INTO"
        ]

-- | Commit only on an identifier followed by a single colon.
parsePrefixAlias :: P (Maybe (Located Alias))
parsePrefixAlias = do
    profile <- asksGrammar (qryPrefixAliasReserved . gramQuery)
    first <- peekToken
    next <- peekTokAt 1
    case (profile, first, locValue <$> next) of
        (Just denied, Just (TokWord wt), Just TokColon) ->
            Just <$> withLocated do
                name <- parseNamePart
                when
                    (wordRaw wt == "\"\"" || (isNothing (wordQuote wt) && Set.member (asciiUpperBS (wordRaw wt)) denied))
                    $ throwParse ParseUnexpectedToken (locSpan name) "invalid DuckDB prefix alias name"
                colon <- expectTok TokColon
                pure (Alias name [] (Just (locSpan colon)))
        _ -> pure Nothing

-- | Parse one projection item with a prefix, AS, or bare alias.
parseSelectItem :: P (Located SelectItem)
parseSelectItem = withLocated do
    prefix <- parsePrefixAlias
    case prefix of
        Just alias -> SelectItem <$> parseExpr <*> pure (Just alias) <*> pure False
        Nothing -> parsePostfixSelectItem

parsePostfixSelectItem :: P SelectItem
parsePostfixSelectItem = do
    expr <- parseExpr
    clickhouseFormat <- (&&) <$> allowSupport (qryFormat . gramQuery) <*> wordIsCurrent "FORMAT"
    if clickhouseFormat
        then pure (SelectItem expr Nothing False)
        else evalContT do
            onWord "AS" do
                alias <- parseAlias False
                pure (SelectItem expr (Just alias) True)
            lift do
                alias <- parseOptionalAlias False
                pure (SelectItem expr alias False)

parseWindowDef :: P (Located WindowDef)
parseWindowDef = withLocated (WindowDef <$> parseNamePart <*> (expectWordCI "AS" *> inParens parseWindowSpec))

-- ---------------------------------------------------------------------------
-- FROM and joins
-- ---------------------------------------------------------------------------

{- | Parse a comma-separated FROM list.
Legacy MySQL modifiers are introduced on SELECT inputs, not on the
shared DML target route (where a partition would restrict the write).
-}
data TableRefContext = QueryTableRef | OtherTableRef
    deriving (Eq)

parseFromClause :: P FromClause
parseFromClause = parseFromClauseIn OtherTableRef

parseFromClauseIn :: TableRefContext -> P FromClause
parseFromClauseIn context = FromClause <$> parseCommaSeparated (parseTableRefWithJoins context True)

-- | Parse one table source with ONLY/descendant markers, sample, alias, FINAL, and joins.
parseTableRef :: P (Located TableRef)
parseTableRef = parseTableRefWithJoins OtherTableRef True

-- A conditionless DuckDB join consumes one table factor, so the next
-- top-level join stays outside its right-hand input.
parseTableRefWithJoins :: TableRefContext -> Bool -> P (Located TableRef)
parseTableRefWithJoins context allowJoins = withLocated do
    prefixProfile <- asksGrammar (qryPrefixAliasReserved . gramQuery)
    first <- peekTok
    second <- peekTokAt 1
    case (prefixProfile, first, locValue <$> second) of
        (Just _, Just (L sp (TokLiteral kind _)), Just TokColon)
            | kind `elem` [LitString, LitEscapeString, LitDollarString] ->
                throwParse ParseUnsupported sp "DuckDB string-literal FROM aliases are not modeled"
        _ -> pure ()
    prefix <- parsePrefixAlias
    allowOnly <- allowSupport (qryFromOnly . gramQuery)
    mOnlyName <-
        if allowOnly
            then whenWordTok "ONLY" (const parseOnlyTarget)
            else pure Nothing
    (onlyFlag, source) <- case mOnlyName of
        Just name -> pure (True, L (locSpan name) (TableSourceName name))
        Nothing ->
            (False,) <$> case prefix of
                Nothing -> parseTableSource context
                Just _ -> do
                    lateral <- wordIsCurrent "LATERAL"
                    when lateral (unexpectedHere "LATERAL cannot follow a DuckDB prefix alias")
                    onlyPrefix <- wordIsCurrent "ONLY"
                    when onlyPrefix do
                        sp <- currentSpan
                        throwParse ParseUnsupported sp "DuckDB prefix alias with ONLY is not modeled"
                    source <- parseTableSourceBase context PrefixAliasSource
                    case locValue source of
                        TableSourceParens group
                            | containsJoin group ->
                                throwParse
                                    ParseUnsupported
                                    (locSpan source)
                                    "binding a prefix alias across joined relations is not modeled"
                            | otherwise ->
                                throwParse
                                    ParseUnexpectedToken
                                    (locSpan source)
                                    "expected a subquery or joined table in parentheses"
                        TableSourceName (L _ (Name (L sp (NamePart raw False) : _))) -> do
                            denied <- asksGrammar (qryPrefixAliasReserved . gramQuery)
                            when (maybe False (Set.member (asciiUpperBS raw)) denied) $
                                throwParse ParseUnexpectedToken sp "invalid unquoted relation name after prefix alias"
                            pure source
                        _ -> pure source
    includeDescendants <- case (onlyFlag, locValue source) of
        (False, TableSourceName _) ->
            matchTok TokStar >>= \case
                Just starTok -> do
                    _ <-
                        requireSupport (qryFromDescendantStar . gramQuery) (locSpan starTok) "table * descendant marker"
                    pure True
                Nothing -> pure False
        _ -> pure False
    mysqlModifiers <-
        (context == QueryTableRef &&) <$> allowSupport (qryMySQLTableModifiers . gramQuery)
    partitions <-
        if mysqlModifiers
            then whenWordTok "PARTITION" \tok -> do
                requireModifierName source tok
                parseParenList parseNamePart >>= locatedSpanning (locSpan tok)
            else pure Nothing
    systemTime <- if context == QueryTableRef then parseSystemTime source else pure Nothing
    ordinality <- parseTableOrdinality source
    sampleStyle <- asksGrammar (qryTableSampleStyle . gramQuery)
    let sampleParser = parseTableSample sampleStyle source
    sample1 <-
        if sampleStyle `elem` [TableSamplePostgreSQL, TableSampleDuckDB]
            then pure Nothing
            else sampleParser Nothing
    beginsHint <- if mysqlModifiers then startsMySQLIndexHint else pure False
    (alias, rowsFromDef) <- case rowsFromItems (locValue source) of
        Just items -> parseRowsFromAlias items ordinality
        Nothing -> do
            ordinary <- case prefix of
                Just _ -> pure prefix
                Nothing -> if beginsHint then pure Nothing else parseOptionalAlias True
            pure (ordinary, Nothing)
    case locValue source of
        TableSourceSubquery _
            | isJust systemTime && isNothing alias ->
                unexpectedHere "a derived FOR SYSTEM_TIME input requires an alias"
        _ -> pure ()
    mysqlHints <-
        if mysqlModifiers
            then manyWhile startsMySQLIndexHint (parseMySQLIndexHint source)
            else pure []
    when (isJust partitions || not (null mysqlHints)) $
        forM_ alias \(L _ a) ->
            case aliasColumns a of
                L sp _ : _ ->
                    throwParse
                        ParseUnexpectedToken
                        sp
                        "a MySQL named table modifier does not allow an alias column list"
                [] -> pure ()
    indexHint <- case locValue source of
        TableSourceName _ -> parseSqliteIndexHint
        _ -> pure Nothing
    sample2 <- case sample1 of
        Just _ -> pure Nothing
        Nothing -> sampleParser alias
    finalFlag <-
        isJust
            <$> whenWordTok "FINAL" \tok ->
                requireSupport (qryFromFinal . gramQuery) (locSpan tok) "FINAL modifier" $> ()
    sample3 <- if sampleStyle == TableSampleClickHouse then sampleParser alias else pure Nothing
    semiAnti <- allowSupport (qryJoinSemiAnti . gramQuery)
    when semiAnti $ forM_ alias \(L _ a) -> case locValue (aliasName a) of
        NamePart raw False
            | wordIn ["SEMI", "ANTI"] raw ->
                throwParse ParseUnexpectedToken (locSpan (aliasName a)) "quote SEMI/ANTI when used as a table alias"
        _ -> pure ()
    joins <- if allowJoins then manyWhile isJoinStart (parseJoinClause context) else pure []
    pure
        TableRef
            { tableRefOnly = onlyFlag
            , tableRefSource = source
            , tableRefIncludeDescendants = includeDescendants
            , tableRefOrdinality = ordinality
            , tableRefRowsFromDefinition = rowsFromDef
            , tableRefAlias = alias
            , tableRefFinal = finalFlag
            , tableRefSample = sample1 <|> sample2 <|> sample3
            , tableRefIndexHint = indexHint
            , tableRefSystemTime = systemTime
            , tableRefMySQLPartitions = partitions
            , tableRefMySQLIndexHints = mysqlHints
            , tableRefJoins = joins
            }
    where
        containsJoin (FromClause [L _ tr])
            | not (null (tableRefJoins tr)) = True
            | Nothing <- tableRefAlias tr
            , TableSourceParens inner <- locValue (tableRefSource tr) =
                containsJoin inner
        containsJoin _ = False
        isJoinStart = do
            qryGram <- asksGrammar gramQuery
            mw <- currentHeadWord
            case mw of
                Nothing -> pure False
                Just w
                    | isSupported (qryJoinClickHouseModifiers qryGram) && wordIn ["LOCAL", "ONLY"] w ->
                        clickHouseJoinFollows
                Just w ->
                    pure $
                        wordIn ["JOIN", "INNER", "LEFT", "RIGHT", "CROSS", "NATURAL", "ARRAY", "GLOBAL"] w
                            || (isSupported (qryJoinStraight qryGram) && asciiEqCI "STRAIGHT_JOIN" w)
                            || (isSupported (qryJoinFull qryGram) && asciiEqCI "FULL" w)
                            || (isSupported (qryJoinPositional qryGram) && asciiEqCI "POSITIONAL" w)
                            || (isSupported (qryJoinAsof qryGram) && asciiEqCI "ASOF" w)
                            || (isSupported (qryJoinSemiAnti qryGram) && wordIn ["SEMI", "ANTI"] w)
                            || (isSupported (qryJoinClickHouseModifiers qryGram) && wordIn ["ALL", "ANY", "SEMI", "ANTI", "PASTE"] w)

{- | Function suffix before its alias; unrelated WITH clauses stay with
the surrounding statement (for instance CREATE TABLE AS ... WITH DATA).
-}
parseTableOrdinality :: Located TableSource -> P (Maybe ByteSpan)
parseTableOrdinality source = do
    starts <- (&&) <$> wordIsCurrent "WITH" <*> wordIsAt 1 "ORDINALITY"
    if starts
        then do
            start <- expectWordCI "WITH"
            end <- expectWordCI "ORDINALITY"
            let sp = mergeSpan (locSpan start) (locSpan end)
            _ <- requireSupport (qryTableFunctionOrdinality . gramQuery) sp "WITH ORDINALITY"
            unless (isFunction (locValue source)) $
                throwParse ParseUnexpectedToken sp "WITH ORDINALITY requires a table function"
            pure (Just sp)
        else pure Nothing
    where
        isFunction = \case
            TableSourceFunction _ -> True
            TableSourceRowsFrom _ -> True
            TableSourceLateral inner -> isFunction (locValue inner)
            _ -> False

{- | MariaDB puts the temporal selector after PARTITION and before alias
or legacy index hints. A named view or a derived SELECT may expose history.
-}
parseSystemTime :: Located TableSource -> P (Maybe (Located MariaDBSystemTime))
parseSystemTime source = do
    temporal <- (&&) <$> wordIsCurrent "FOR" <*> wordIsAt 1 "SYSTEM_TIME"
    if not temporal
        then pure Nothing
        else do
            start <- expectWordCI "FOR"
            _ <- expectWordCI "SYSTEM_TIME"
            _ <- requireSupport (qryMariaDBSystemTime . gramQuery) (locSpan start) "FOR SYSTEM_TIME"
            case locValue source of
                TableSourceName _ -> pure ()
                TableSourceSubquery _ -> pure ()
                _ ->
                    throwParse
                        ParseUnexpectedToken
                        (locSpan start)
                        "FOR SYSTEM_TIME requires a named or derived query source"
            selector <- evalContT do
                onWord "AS" (expectWordCI "OF" *> (SystemTimeAsOf <$> parseSystemTimePoint))
                onWord "ALL" (pure SystemTimeAll)
                onWord
                    "FROM"
                    (SystemTimeFromTo <$> parseSystemTimePoint <*> (expectWordCI "TO" *> parseSystemTimePoint))
                onWord
                    "BETWEEN"
                    (SystemTimeBetween <$> parseSystemTimePoint <*> (expectWordCI "AND" *> parseSystemTimePoint))
                lift (unexpectedHere "expected AS OF, ALL, FROM or BETWEEN after FOR SYSTEM_TIME")
            Just <$> locatedSpanning (locSpan start) selector

parseSystemTimePoint :: P (Located SystemTimePoint)
parseSystemTimePoint = withLocated do
    unit <- evalContT do
        onWordTok "TIMESTAMP" (\tok -> pure (Just (L (locSpan tok) SystemTimeTimestamp)))
        onWordTok "TRANSACTION" (\tok -> pure (Just (L (locSpan tok) SystemTimeTransaction)))
        pure Nothing
    SystemTimePoint unit <$> parseBitExpr

requireModifierName :: Located TableSource -> SpannedToken -> P ()
requireModifierName source tok =
    case locValue source of
        TableSourceName _ -> pure ()
        _ ->
            throwParse ParseUnexpectedToken (locSpan tok) "MySQL table modifiers require a named table factor"

startsMySQLIndexHint :: P Bool
startsMySQLIndexHint = maybe False (wordIn ["USE", "FORCE", "IGNORE"]) <$> currentHeadWord

parseMySQLIndexHint :: Located TableSource -> P (Located MySQLIndexHint)
parseMySQLIndexHint source = withLocated do
    (tok, action) <- evalContT do
        onWordTok "USE" \tok -> pure (tok, MySQLUseIndex)
        onWordTok "FORCE" \tok -> pure (tok, MySQLForceIndex)
        onWordTok "IGNORE" \tok -> pure (tok, MySQLIgnoreIndex)
        lift (unexpectedHere "expected USE, FORCE, or IGNORE")
    requireModifierName source tok
    indexWord <- matchAnyWordCI ["INDEX", "KEY"]
    when (isNothing indexWord) (unexpectedHere "expected INDEX or KEY in index hint")
    scope <- whenWordTok "FOR" \start -> do
        kind <- evalContT do
            onWord "JOIN" (pure MySQLIndexJoin)
            onWord "ORDER" (expectWordCI "BY" $> MySQLIndexOrder)
            onWord "GROUP" (expectWordCI "BY" $> MySQLIndexGroup)
            lift (unexpectedHere "expected JOIN, ORDER BY, or GROUP BY in index hint")
        locatedSpanning (locSpan start) kind
    names <-
        if action == MySQLUseIndex
            then parseOptionalParenList parseNamePart
            else parseParenList parseNamePart
    pure (MySQLIndexHint action scope names)

-- | SQLite's required access path, following the table's optional alias.
parseSqliteIndexHint :: P (Maybe (Located SqliteIndexHint))
parseSqliteIndexHint = do
    enabled <- allowSupport (qryIndexedBy . gramQuery)
    if enabled
        then evalContT do
            onWordTok "INDEXED" \tok -> do
                name <- expectWordCI "BY" *> parseNamePart
                Just <$> locatedSpanning (locSpan tok) (IndexedBy name)
            onWordTok "NOT" \tok ->
                expectWordCI "INDEXED" *> (Just <$> locatedSpanning (locSpan tok) NotIndexed)
            pure Nothing
        else pure Nothing

parseTableSample ::
    TableSampleStyle -> Located TableSource -> Maybe (Located Alias) -> P (Maybe (Located TableSample))
parseTableSample style source alias = case style of
    TableSamplePostgreSQL -> whenWordTok "TABLESAMPLE" \tok -> do
        case locValue source of
            TableSourceName _ -> pure ()
            _ -> throwParse ParseUnexpectedToken (locSpan tok) "TABLESAMPLE requires a named relation"
        method <- parseName
        args <- parseParenList parseExpr
        seed <- whenWord "REPEATABLE" (inParens parseExpr)
        locatedSpanning (locSpan tok) (PostgreSQLTableSample method args seed)
    TableSampleDuckDB -> parseDuckDBSample
    TableSampleClickHouse -> parseClickHouseSample
    TableSampleNone -> whenWordTok "TABLESAMPLE" \tok ->
        throwParse ParseUnsupported (locSpan tok) "TABLESAMPLE is not supported in this dialect"
    where
        parseDuckDBSample = whenWordTok "TABLESAMPLE" \tok -> do
            case locValue source of
                TableSourceParens _ -> invalidSource tok
                TableSourceLateral _ -> invalidSource tok
                TableSourceValues _ | isNothing alias -> invalidSource tok
                _ -> pure ()
            sample <- parseDuckDBSampleSpec
            locatedSpanning (locSpan tok) (DuckDBTableSample sample)
        invalidSource tok =
            throwParse
                ParseUnexpectedToken
                (locSpan tok)
                "TABLESAMPLE is not allowed on this DuckDB table source"

        parseClickHouseSample = whenWordTok "SAMPLE" \tok -> do
            amount <- parseExpr
            offset <- whenWord "OFFSET" parseExpr
            locatedSpanning
                (locSpan tok)
                (ClickHouseSample amount offset)

parseJoinClause :: TableRefContext -> P (Located JoinClause)
parseJoinClause context = withLocated do
    clickHouse <- allowSupport (qryJoinClickHouseModifiers . gramQuery)
    leftAssociative <- asksGrammar (qryJoinLeftAssociative . gramQuery)
    semiAnti <- allowSupport (qryJoinSemiAnti . gramQuery)
    (natural, globalFlag, strictness, kind) <-
        if clickHouse
            then parseClickHouseJoinOperator
            else do
                natural <- isJust <$> matchWordCI "NATURAL"
                void $
                    whenWordTok "GLOBAL" \tok ->
                        requireSupport (qryJoinClickHouseModifiers . gramQuery) (locSpan tok) "GLOBAL JOIN"
                let strictnessWords = if semiAnti then ["ALL", "ANY"] else ["ALL", "ANY", "SEMI", "ANTI"]
                mStrict <- matchAnyWordCI strictnessWords
                forM_ mStrict \(tok, _) ->
                    void (requireSupport (qryJoinClickHouseModifiers . gramQuery) (locSpan tok) "join strictness")
                (natural,False,Nothing,) <$> parseJoinKind natural
    when (natural && kind == JoinPositional) $
        unexpectedHere "POSITIONAL JOIN does not accept NATURAL"
    target <- case kind of
        JoinArray bool -> JoinTargetArray <$> parseArrayJoinItems bool
        _ ->
            -- SQLite and ClickHouse bind each right factor before the next
            -- operator. Explicit parentheses still parse their own FROM.
            -- DuckDB reduces only its conditionless joins this way.
            JoinTargetTable
                <$> parseTableRefWithJoins
                    context
                    (not (leftAssociative || (semiAnti && (natural || kind `elem` [JoinCross, JoinPositional]))))
    constraint <- parseConstraint natural kind
    pure (JoinClause natural globalFlag strictness kind target constraint)
    where
        parseConstraint True kind = do
            when (kind == JoinCross) do
                sp <- currentSpan
                _ <- requireSupport (qryJoinNaturalCross . gramQuery) sp "NATURAL CROSS JOIN"
                pure ()
            rejectJoinConstraint
                ["ON", "USING"]
                "NATURAL JOIN does not accept ON/USING"
            pure Nothing
        parseConstraint False (JoinArray _) = pure Nothing
        parseConstraint False JoinPositional = do
            rejectJoinConstraint ["ON", "USING"] "POSITIONAL JOIN does not accept ON/USING"
            pure Nothing
        parseConstraint False JoinPaste = do
            rejectJoinConstraint ["ON", "USING"] "PASTE JOIN does not accept ON/USING"
            pure Nothing
        parseConstraint False JoinCross = do
            crossConstraint <- allowSupport (qryJoinCrossAllowsConstraint . gramQuery)
            if crossConstraint
                then parseJoinConstraint
                else do
                    rejectJoinConstraint
                        ["ON", "USING"]
                        "CROSS JOIN does not accept ON/USING"
                    pure Nothing
        parseConstraint False kind = do
            mConstraint <- parseJoinConstraint
            when (isNothing mConstraint) do
                qryGram <- asksGrammar gramQuery
                when (needsCondition qryGram kind) $
                    unexpectedHere "JOIN requires ON or USING"
            pure mConstraint

        rejectJoinConstraint forbidden message = do
            sample <- startsUsingSample
            unless sample $
                peekTok >>= traverse_ \(L sp tok) ->
                    when (maybe False (wordIn forbidden) (headWordOf tok)) $
                        throwParse ParseUnsupported sp message

        needsCondition qryGram = \case
            JoinInner -> qryJoinInnerNeedsCondition qryGram
            JoinStraight -> False
            JoinSemi -> True
            JoinAnti -> True
            JoinLeft -> qryJoinOuterNeedsCondition qryGram
            JoinRight -> qryJoinOuterNeedsCondition qryGram
            JoinFull -> qryJoinOuterNeedsCondition qryGram
            JoinAsof _ -> True
            JoinCross -> False
            JoinPositional -> False
            JoinPaste -> False
            JoinArray _ -> False

-- ClickHouse allows one explicit strictness before or after the direction,
-- followed by OUTER where applicable. Do not silently overwrite an earlier
-- strictness even though some native builds accept both positions at once.
parseClickHouseJoinOperator :: P (Bool, Bool, Maybe (Located JoinStrictness), JoinKind)
parseClickHouseJoinOperator = do
    void $ whenWordTok "LOCAL" \tok ->
        throwParse ParseUnsupported (locSpan tok) "ClickHouse explicit LOCAL JOIN is not modeled"
    global <- matchWordCI "GLOBAL"
    natural <- matchWordCI "NATURAL"
    before <- parseStrictness
    direction <- parseDirection
    array <- if direction `elem` [Nothing, Just JoinLeft] then matchWordCI "ARRAY" else pure Nothing
    let isNatural = isJust natural
        isGlobal = isJust global
    case array of
        Just tok -> do
            forM_ global \g -> throwParse ParseUnsupported (locSpan g) "GLOBAL ARRAY JOIN is not supported"
            forM_ natural \_ -> throwParse ParseUnexpectedToken (locSpan tok) "NATURAL ARRAY JOIN is not allowed"
            forM_ before \s ->
                throwParse ParseUnexpectedToken (locSpan s) "ARRAY JOIN does not support join strictness"
            _ <- expectWordCI "JOIN"
            pure (False, False, Nothing, JoinArray (direction == Just JoinLeft))
        Nothing -> do
            after <- if isJust direction then parseStrictness else pure Nothing
            when (isJust before) $ forM_ after \s ->
                throwParse ParseUnsupported (locSpan s) "specify ClickHouse JOIN strictness only once"
            let strictness = before <|> after
                kind = fromMaybe (implicitDirection (locValue <$> strictness)) direction
            when (kind == JoinPaste) $
                forM_ natural \tok ->
                    throwParse ParseUnexpectedToken (locSpan tok) "PASTE JOIN does not accept NATURAL"
            forM_ strictness \(L sp s) -> do
                when isNatural $
                    throwParse ParseUnexpectedToken sp "NATURAL JOIN does not support join strictness"
                when (kind == JoinCross) $
                    throwParse ParseUnexpectedToken sp "CROSS JOIN does not support join strictness"
                when (kind == JoinPaste) $
                    throwParse ParseUnexpectedToken sp "PASTE JOIN does not support join strictness"
                when (s `elem` [JoinStrictSemi, JoinStrictAnti] && kind `notElem` [JoinLeft, JoinRight]) $
                    throwParse ParseUnexpectedToken sp "ClickHouse SEMI/ANTI JOIN requires LEFT or RIGHT"
                when (s == JoinStrictAny && kind == JoinFull) $
                    throwParse ParseUnsupported sp "ClickHouse FULL ANY JOIN is not implemented"
                when (s == JoinStrictAsof && kind `notElem` [JoinInner, JoinLeft]) $
                    throwParse ParseUnsupported sp "ClickHouse ASOF JOIN supports only INNER or LEFT"
            when (direction `elem` map Just [JoinLeft, JoinRight, JoinFull]) (void (matchWordCI "OUTER"))
            _ <- expectWordCI "JOIN"
            pure (isNatural, isGlobal, strictness, kind)
    where
        implicitDirection = \case
            Just JoinStrictSemi -> JoinLeft
            Just JoinStrictAnti -> JoinLeft
            _ -> JoinInner
        parseStrictness = evalContT do
            forM_
                [ ("ALL", JoinStrictAll)
                , ("ANY", JoinStrictAny)
                , ("SEMI", JoinStrictSemi)
                , ("ANTI", JoinStrictAnti)
                , ("ASOF", JoinStrictAsof)
                ]
                \(keyword, strictness) ->
                    onWordTok keyword (\tok -> pure (Just (L (locSpan tok) strictness)))
            onWordTok "ONLY" \tok -> throwParse ParseUnsupported (locSpan tok) "ClickHouse ONLY JOIN is not modeled"
            pure Nothing
        parseDirection = evalContT do
            forM_
                [ ("INNER", JoinInner)
                , ("LEFT", JoinLeft)
                , ("RIGHT", JoinRight)
                , ("FULL", JoinFull)
                , ("CROSS", JoinCross)
                , ("PASTE", JoinPaste)
                ]
                \(keyword, kind) -> onWord keyword (pure (Just kind))
            pure Nothing

parseJoinKind :: Bool -> P JoinKind
parseJoinKind natural = evalContT do
    onWord "JOIN" (pure JoinInner)
    onWordTok "STRAIGHT_JOIN" \tok -> do
        _ <- requireSupport (qryJoinStraight . gramQuery) (locSpan tok) "STRAIGHT_JOIN"
        when natural $
            void (requireSupport (qryJoinNaturalStraight . gramQuery) (locSpan tok) "NATURAL STRAIGHT_JOIN")
        pure JoinStraight
    onWord "INNER" (expectWordCI "JOIN" $> JoinInner)
    forM_ [("SEMI", JoinSemi), ("ANTI", JoinAnti)] \(keyword, kind) ->
        onWordTok keyword \tok -> do
            _ <- requireSupport (qryJoinSemiAnti . gramQuery) (locSpan tok) "SEMI/ANTI JOIN"
            expectWordCI "JOIN" $> kind
    onWordTok "LEFT" \tok -> evalContT do
        leftRight <- lift (allowSupport (qryJoinLeftRight . gramQuery))
        when leftRight $
            onWord "RIGHT" do
                -- SQLite's documented spelling is FULL, with at most
                -- three modifiers (NATURAL and OUTER cannot both fit).
                unless natural (void (matchWordCI "OUTER"))
                expectWordCI "JOIN" $> JoinFull
        onWord "ARRAY" do
            _ <- requireSupport (qryJoinArray . gramQuery) (locSpan tok) "LEFT ARRAY JOIN"
            expectWordCI "JOIN" $> JoinArray True
        lift (matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinLeft)
    onWord "RIGHT" (matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinRight)
    onWordTok "FULL" \tok -> do
        _ <- requireSupport (qryJoinFull . gramQuery) (locSpan tok) "FULL JOIN"
        matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinFull
    onWord "CROSS" (expectWordCI "JOIN" $> JoinCross)
    onWordTok "POSITIONAL" \tok -> do
        _ <- requireSupport (qryJoinPositional . gramQuery) (locSpan tok) "POSITIONAL JOIN"
        expectWordCI "JOIN" $> JoinPositional
    onWordTok "ARRAY" \tok -> do
        _ <- requireSupport (qryJoinArray . gramQuery) (locSpan tok) "ARRAY JOIN"
        expectWordCI "JOIN" $> JoinArray False
    onWordTok "ASOF" \tok -> do
        _ <- requireSupport (qryJoinAsof . gramQuery) (locSpan tok) "ASOF JOIN"
        when natural $
            throwParse ParseUnexpectedToken (locSpan tok) "DuckDB ASOF JOIN does not accept NATURAL"
        parseDuckDBAsofKind
    lift (expectWordCI "JOIN" >>= (`unexpectedUnsupported` "expected JOIN"))

parseDuckDBAsofKind :: P JoinKind
parseDuckDBAsofKind = evalContT do
    onWord "JOIN" (pure (JoinAsof AsofInner))
    onWord "INNER" (expectWordCI "JOIN" $> JoinAsof AsofInner)
    forM_ [("LEFT", AsofLeft), ("RIGHT", AsofRight)] \(keyword, direction) ->
        onWord keyword (matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinAsof direction)
    forM_ ["FULL", "SEMI", "ANTI"] \keyword ->
        onWordTok keyword \tok ->
            throwParse ParseUnsupported (locSpan tok) "this DuckDB ASOF JOIN direction is not modeled"
    lift (unexpectedHere "expected ASOF JOIN direction or JOIN")

parseArrayJoinItems :: Bool -> P [Located ArrayJoinItem]
parseArrayJoinItems _ = parseCommaSeparated parseArrayJoinItem

parseArrayJoinItem :: P (Located ArrayJoinItem)
parseArrayJoinItem = withLocated do
    expr <- parseExpr
    alias <- evalContT do
        onWord "AS" (Just <$> parseNamePart)
        lift do
            mt <- peekTok
            startsBare <- tokenStartsBareAliasP mt
            if startsBare then Just <$> parseNamePart else pure Nothing
    pure (ArrayJoinItem expr alias)

parseJoinConstraint :: P (Maybe JoinConstraint)
parseJoinConstraint = evalContT do
    onWord "ON" (Just . JoinOn <$> parseExpr)
    sample <- lift startsUsingSample
    unless sample $
        onWord "USING" (Just . JoinUsing <$> parseParenList parseNamePart)
    pure Nothing

data TableSourceMode = OrdinaryTableSource | PrefixAliasSource | QueryOrFunctionSource
    deriving (Eq)

parseTableSource :: TableRefContext -> P (Located TableSource)
parseTableSource context = evalContT do
    onWordTok "LATERAL" \tok -> do
        mode <-
            asksGrammar (qryLateral . gramQuery) >>= \case
                LateralUnsupported -> do
                    dialect <- gets (dialectCanonicalName . psProfile)
                    throwParse ParseUnsupported (locSpan tok) ("LATERAL table source is not supported by " <> dialect)
                LateralQueryOrFunction -> pure QueryOrFunctionSource
                LateralOrdinarySource -> pure OrdinaryTableSource
        parseTableSourceBase context mode >>= locatedSpanning (locSpan tok) . TableSourceLateral
    lift (parseTableSourceBase context OrdinaryTableSource)

parseTableSourceBase :: TableRefContext -> TableSourceMode -> P (Located TableSource)
parseTableSourceBase context mode =
    peekTok >>= \case
        Just (L _ TokLParen) -> withLocated $ inParens do
            isQuery <- queryStartsAt 0
            if isQuery
                then TableSourceSubquery <$> inSubqueryP parseQuery
                else do
                    when requiresQueryOrFunction $
                        unexpectedHere "expected a query inside parentheses after LATERAL"
                    TableSourceParens <$> parseFromClauseIn context
        Just (L tokSp (TokWord wt)) -> parseWordTableSource tokSp wt
        _ -> rejectDynamicNameAt 0 *> unexpectedHere "expected a table name or subquery"
    where
        requiresQueryOrFunction = mode == QueryOrFunctionSource

        parseWordTableSource tokSp wt
            | Just uw <- unquotedWord wt
            , asciiEqCI "VALUES" (wordRaw uw) = case mode of
                QueryOrFunctionSource ->
                    throwParse ParseUnexpectedToken tokSp "LATERAL VALUES requires parentheses"
                OrdinaryTableSource -> do
                    _ <- requireSupport (qryFromValues . gramQuery) tokSp "FROM VALUES"
                    rows <- parseValuesRows
                    locatedSpanning tokSp (TableSourceValues rows)
                PrefixAliasSource -> do
                    name <- parseName
                    parens <- (== Just TokLParen) <$> peekToken
                    when (length (nameParts (locValue name)) == 1 && parens) $
                        unexpectedHere "VALUES after a DuckDB prefix alias requires a parenthesized subquery"
                    parseRelationOrTvf name
            | Just uw <- unquotedWord wt
            , asciiEqCI "ROWS" (wordRaw uw) = do
                from <- wordIsAt 1 "FROM"
                if from then parseRowsFrom else namedSource tokSp wt
            | otherwise = namedSource tokSp wt

        namedSource tokSp wt = do
            allowOnly <- allowSupport (qryFromOnly . gramQuery)
            when (allowOnly && maybe False (asciiEqCI "ONLY" . wordRaw) (unquotedWord wt)) $
                throwParse ParseUnexpectedToken tokSp "ONLY cannot be used as an unquoted relation name here"
            name <- parseName
            tryParseSpecialTableFunc exprCallbacks name >>= maybe (parseRelationOrTvf name) pure

        parseRelationOrTvf name =
            peekTok >>= \case
                Just (L _ TokLParen) -> do
                    tvfPolicy <- asksGrammar (qryTableFunctions . gramQuery)
                    case tvfPolicy of
                        TVFAny -> pure ()
                        TVFOnly allowed ->
                            unless (isAllowedTvf allowed (locValue name)) $
                                throwParse
                                    ParseUnsupported
                                    (locSpan name)
                                    "table-valued functions in FROM are not supported in this dialect"
                    rewrap TableSourceFunction <$> parseFunctionCallTail name
                _
                    | requiresQueryOrFunction ->
                        throwParse
                            ParseUnexpectedToken
                            (locSpan name)
                            "LATERAL requires a table function or a parenthesized query, not a named relation"
                    | otherwise -> pure (L (locSpan name) (TableSourceName name))

        isAllowedTvf allowed (Name [L _ (NamePart raw False)]) = Set.member (asciiUpperBS raw) allowed
        isAllowedTvf _ _ = False

-- | A ROWS FROM token pair selects this production, not a table named ROWS.
parseRowsFrom :: P (Located TableSource)
parseRowsFrom = withLocated do
    rows <- expectWordCI "ROWS"
    _ <- requireSupport (qryRowsFrom . gramQuery) (locSpan rows) "ROWS FROM table source"
    _ <- expectWordCI "FROM"
    TableSourceRowsFrom <$> inParens (nonEmptyList parseItem)
    where
        parseItem = withLocated do
            name <- parseName
            case nameParts (locValue name) of
                [L sp (NamePart raw False)]
                    | wordIn ["CAST", "COLLATION", "EXTRACT", "OVERLAY", "POSITION", "SUBSTRING", "TRIM", "TREAT"] raw ->
                        throwParse ParseUnsupported sp "SQL special expressions in ROWS FROM are not modeled"
                first : _ -> rejectReservedRowsFromName first
                [] -> pure ()
            call <- parseFunctionApplication name
            definition <- whenWordTok "AS" \tok ->
                locatedSpanning (locSpan tok) =<< inParens (nonEmptyList parseRecordColumn)
            pure (RowsFromItem call definition)

rowsFromItems :: TableSource -> Maybe (NonEmpty (Located RowsFromItem))
rowsFromItems = \case
    TableSourceRowsFrom items -> Just items
    TableSourceLateral (L _ inner) -> rowsFromItems inner
    _ -> Nothing

{- | A plain output-name list and a typed RECORD list have one name in
common. A comma/close selects the name list; a type selects RECORD.
This is a committed choice, not backtracking through either grammar.
-}
parseRowsFromAlias ::
    NonEmpty (Located RowsFromItem) ->
    Maybe ByteSpan ->
    P (Maybe (Located Alias), Maybe (Located (NonEmpty (Located FunctionRecordColumn))))
parseRowsFromAlias items ordinal = do
    unnamed <- (&&) <$> wordIsCurrent "AS" <*> ((== Just TokLParen) . fmap locValue <$> peekTokAt 1)
    if unnamed
        then do
            _ <- expectWordCI "AS"
            open <- expectTok TokLParen
            definitions <- nonEmptyList parseRecordColumn
            completeDefinition open Nothing definitions
        else
            parseOptionalAlias False >>= \case
                Nothing -> pure (Nothing, Nothing)
                alias@(Just a) -> do
                    rejectReservedRowsFromName (aliasName (locValue a))
                    matchTok TokLParen >>= \case
                        Nothing -> pure (alias, Nothing)
                        Just open -> do
                            first <- parseRowsFromNamePart
                            next <- peekToken
                            if elem next [Just TokComma, Just TokRParen]
                                then do
                                    rest <- manyWhile atComma (advanceTok *> parseRowsFromNamePart)
                                    _ <- expectTok TokRParen
                                    amended <- locatedSpanning (locSpan a) ((locValue a) {aliasColumns = first : rest})
                                    pure (Just amended, Nothing)
                                else do
                                    headDef <- locatedSpanning (locSpan first) =<< parseRecordColumnTail first
                                    tailDefs <- manyWhile atComma (advanceTok *> parseRecordColumn)
                                    completeDefinition open alias (headDef :| tailDefs)
    where
        completeDefinition open alias definitions = do
            _ <- expectTok TokRParen
            let firstSpan = case definitions of L sp _ :| _ -> sp
                incompatible msg = throwParse ParseUnexpectedToken firstSpan msg
            case items of
                L _ child :| [] -> do
                    when (isJust (rowsFromDefinition child)) $
                        incompatible "ROWS FROM function already has a RECORD column definition"
                    when (isJust ordinal) $
                        incompatible "WITH ORDINALITY requires RECORD definitions inside ROWS FROM"
                _ -> incompatible "put each RECORD definition inside the multi-function ROWS FROM list"
            typed <- locatedSpanning (locSpan open) definitions
            pure (alias, Just typed)

parseRecordColumn :: P (Located FunctionRecordColumn)
parseRecordColumn = withLocated (parseRowsFromNamePart >>= parseRecordColumnTail)

parseRecordColumnTail :: Located NamePart -> P FunctionRecordColumn
parseRecordColumnTail name =
    FunctionRecordColumn name <$> parseTypeNameBeforeCollation <*> whenWord "COLLATE" parseName

parseRowsFromNamePart :: P (Located NamePart)
parseRowsFromNamePart = do
    name <- parseNamePart
    rejectReservedRowsFromName name
    pure name

rejectReservedRowsFromName :: Located NamePart -> P ()
rejectReservedRowsFromName (L sp (NamePart raw quoted)) =
    when (not quoted && HashSet.member (asciiUpperBS raw) pgReservedKeywords) $
        throwParse ParseUnexpectedToken sp "reserved keyword is not a bare ROWS FROM identifier"

nonEmptyList :: P a -> P (NonEmpty a)
nonEmptyList item = (:|) <$> item <*> manyWhile atComma (advanceTok *> item)

atComma :: P Bool
atComma = (== Just TokComma) <$> peekToken
