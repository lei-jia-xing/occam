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
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (StateT, execStateT, gets, modify')
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.AST.Statement
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.SpecialFuncs (tryParseSpecialTableFunc)
import Occam.Frontend.Span (ByteSpan, Located (..), mergeSpan)
import Occam.Parser.Grammar (
    GrammarProfile (..),
    QueryGrammar (..),
    RowLockingGrammar (..),
    SelectIntoMode (..),
    SelectTrailingCommaRule (..),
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
    ctes <- parseCommaSeparated parseCte
    locatedSpanning (locSpan tok) (WithClause recursive ctes)

parseCte :: P (Located Cte)
parseCte = withLocated do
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
    pure (Cte namePart cols materialized body)

parseMaterializedHint :: P (Maybe MaterializedHint)
parseMaterializedHint = evalContT do
    onWord "MATERIALIZED" (pure (Just Materialized))
    onWord "NOT" (expectWordCI "MATERIALIZED" $> Just NotMaterialized)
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
    tailInfo <- parseQueryTail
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
    { queryTailOrder :: ![Located OrderItem]
    , queryTailLimit :: !(Maybe (Located LimitClause))
    , queryTailLimitBy :: !(Maybe (Located LimitByClause))
    , queryTailOffset :: !(Maybe (Located Expr))
    , queryTailFetch :: !(Maybe (Located FetchClause))
    , queryTailFor :: !(Maybe (Located ForClause))
    , queryTailSettings :: !(Maybe (Located [Located SettingItem]))
    , queryTailFormat :: !(Maybe (Located NamePart))
    , queryTailInto :: !(Maybe (Located SelectInto))
    }

parseQueryTail :: P QueryTailInfo
parseQueryTail = execStateT go (QueryTailInfo [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)
    where
        go :: StateT QueryTailInfo P ()
        go =
            lift currentHeadWord >>= \case
                Just w
                    | asciiEqCI "ORDER" w ->
                        setUniqueList
                            queryTailOrder
                            "ORDER BY"
                            (expectWordCI "BY" *> parseCommaSeparated parseOrderItem)
                            (\items acc -> acc {queryTailOrder = items})
                    | asciiEqCI "LIMIT" w -> do
                        tok <- lift advanceTok
                        lim <- lift parseLimitClause
                        allowLimitBy <- lift (allowSupport (qryLimitBy . gramQuery))
                        byImmediate <- lift (wordIsCurrent "BY")
                        when (byImmediate && not allowLimitBy) $
                            void (lift (requireSupport (qryLimitBy . gramQuery) (locSpan tok) "LIMIT ... BY"))
                        if allowLimitBy && byImmediate
                            then setLimitBy tok lim Nothing
                            else do
                                mOff <-
                                    if allowLimitBy
                                        then lift (whenWord "OFFSET" (parseExpr <* matchAnyWordCI ["ROW", "ROWS"]))
                                        else pure Nothing
                                case mOff of
                                    Just offExpr -> do
                                        byAfterOff <- lift (wordIsCurrent "BY")
                                        if byAfterOff
                                            then setLimitBy tok lim (Just offExpr)
                                            else do
                                                curLim <- gets queryTailLimit
                                                curOff <- gets queryTailOffset
                                                when (isJust curLim) $
                                                    lift (unexpectedUnsupported tok "duplicate LIMIT clause")
                                                when (isJust curOff) $
                                                    lift (unexpectedUnsupported tok "duplicate OFFSET clause")
                                                modify' (\acc -> acc {queryTailLimit = Just lim, queryTailOffset = Just offExpr})
                                                go
                                    Nothing -> do
                                        curLim <- gets queryTailLimit
                                        when (isJust curLim) $
                                            lift (unexpectedUnsupported tok "duplicate LIMIT clause")
                                        modify' (\acc -> acc {queryTailLimit = Just lim})
                                        go
                    | asciiEqCI "OFFSET" w ->
                        setUniqueMaybe
                            queryTailOffset
                            "OFFSET"
                            (parseExpr <* matchAnyWordCI ["ROW", "ROWS"])
                            (\e acc -> acc {queryTailOffset = Just e})
                    | asciiEqCI "FETCH" w ->
                        setUniqueMaybe queryTailFetch "FETCH" parseFetchClause (\c acc -> acc {queryTailFetch = Just c})
                    | asciiEqCI "SETTINGS" w ->
                        setUniqueMaybeWithTok
                            queryTailSettings
                            "SETTINGS"
                            ( \tok ->
                                requireSupport (qrySettings . gramQuery) (locSpan tok) "SETTINGS"
                                    *> (parseCommaSeparated parseSettingItem >>= locatedSpanning (locSpan tok))
                            )
                            (\items acc -> acc {queryTailSettings = Just items})
                    | asciiEqCI "FORMAT" w ->
                        setUniqueMaybeWithTok
                            queryTailFormat
                            "FORMAT"
                            (\tok -> requireSupport (qryFormat . gramQuery) (locSpan tok) "FORMAT clause" *> parseNamePart)
                            (\fmt acc -> acc {queryTailFormat = Just fmt})
                    | asciiEqCI "FOR" w ->
                        setUniqueMaybe queryTailFor "locking" parseForClause (\c acc -> acc {queryTailFor = Just c})
                    | asciiEqCI "INTO" w -> do
                        enabled <- (== SelectIntoVariables) <$> lift (asksGrammar (qrySelectIntoMode . gramQuery))
                        when enabled $
                            setUniqueMaybeWithTok
                                queryTailInto
                                "INTO"
                                parseSelectInto
                                (\into acc -> acc {queryTailInto = Just into})
                _ -> pure ()

        setLimitBy tok lim mOff = do
            cur <- gets queryTailLimitBy
            curLim <- gets queryTailLimit
            curOff <- gets queryTailOffset
            when (isJust cur) $ lift (unexpectedUnsupported tok "duplicate LIMIT BY clause")
            when (isJust curLim || isJust curOff) $
                lift (unexpectedUnsupported tok "LIMIT ... BY must precede LIMIT and OFFSET")
            _ <- lift (expectWordCI "BY")
            exprs <- lift (parseCommaSeparated parseExpr)
            lb <- lift (locatedSpanning (locSpan tok) (LimitByClause lim mOff exprs))
            modify' (\acc -> acc {queryTailLimitBy = Just lb})
            go

        setUniqueMaybe proj label p = setUniqueMaybeWithTok proj label (const p)
        setUniqueMaybeWithTok proj label p set = do
            cur <- gets proj
            tok <- lift advanceTok
            when (isJust cur) $ lift (unexpectedUnsupported tok ("duplicate " <> label <> " clause"))
            val <- lift (p tok)
            modify' (set val)
            go

        setUniqueList proj label p = setUniqueListWithTok proj label (const p)
        setUniqueListWithTok proj label p set = do
            cur <- gets proj
            tok <- lift advanceTok
            unless (null cur) $ lift (unexpectedUnsupported tok ("duplicate " <> label <> " clause"))
            val <- lift (p tok)
            modify' (set val)
            go

-- | Parse LIMIT forms; comma form is gated to dialects that support offset,count.
parseLimitClause :: P (Located LimitClause)
parseLimitClause = withLocated do
    first <- parseExpr
    mComma <- matchTok TokComma
    mSecond <- case mComma of
        Just commaTok -> do
            _ <- requireSupport (qryLimitComma . gramQuery) (locSpan commaTok) "LIMIT offset, count"
            Just <$> parseExpr
        Nothing -> pure Nothing
    pure (LimitClause first mSecond (isJust mSecond))

parseFetchClause :: P (Located FetchClause)
parseFetchClause = do
    start <- currentSpan
    _ <- requireSupport (qryFetch . gramQuery) start "FETCH clause"
    withLocated do
        _ <- matchAnyWordCI ["FIRST", "NEXT"]
        mw <- currentHeadWord
        count <-
            if maybe False (wordIn ["ROW", "ROWS"]) mw
                then pure Nothing
                else peekTok >>= traverse (const parseExpr)
        _ <- matchAnyWordCI ["ROW", "ROWS"]
        ties <- evalContT do
            onWord "ONLY" (pure False)
            lift (expectWordsCI ["WITH", "TIES"] $> True)
        pure (FetchClause count ties)

-- | Parse a @FOR UPDATE/SHARE/...@ locking clause.
parseForClause :: P (Located ForClause)
parseForClause = do
    start <- currentSpan
    _ <- requireSupport (lockSupported . qryRowLocking . gramQuery) start "FOR locking clause"
    withLocated do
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
        noWait <- isJust <$> matchWordCI "NOWAIT"
        skipLocked <- isJust <$> whenWord "SKIP" (expectWordCI "LOCKED")
        pure (ForClause strength tables skipLocked noWait)

parseQueryBody :: P (Located QueryBody)
parseQueryBody = parseIntersectBody >>= loopSet
    where
        loopSet lhs =
            matchAnyWordCI ["UNION", "EXCEPT"] >>= \case
                Nothing -> pure lhs
                Just (_, opWord) -> do
                    quantifier <- parseSetQuantifier
                    rhs <- parseIntersectBody
                    let op = if asciiEqCI "UNION" opWord then SetUnion else SetExcept
                    loopSet (L (mergeSpan (locSpan lhs) (locSpan rhs)) (QueryBodySet op quantifier lhs rhs))

parseIntersectBody :: P (Located QueryBody)
parseIntersectBody = parseQueryPrimary >>= loopIntersect
    where
        loopIntersect lhs =
            matchWordCI "INTERSECT" >>= \case
                Nothing -> pure lhs
                Just _ -> do
                    quantifier <- parseSetQuantifier
                    rhs <- parseQueryPrimary
                    loopIntersect
                        (L (mergeSpan (locSpan lhs) (locSpan rhs)) (QueryBodySet SetIntersect quantifier lhs rhs))

parseSetQuantifier :: P SetQuantifier
parseSetQuantifier = evalContT do
    onWord "ALL" (pure SetAll)
    onWord "DISTINCT" (pure SetDistinct)
    pure SetDefault

parseQueryPrimary :: P (Located QueryBody)
parseQueryPrimary = evalContT do
    onWordTok "SELECT" \tok -> locatedSpanning (locSpan tok) . QueryBodySelect =<< parseSelectCore
    onWordTok "VALUES" \tok -> locatedSpanning (locSpan tok) . QueryBodyValues =<< parseValueRows
    onWordTok "TABLE" \tok -> do
        _ <- requireSupport (qryStandaloneTable . gramQuery) (locSpan tok) "standalone TABLE query"
        locatedSpanning (locSpan tok) . QueryBodyTable =<< parseName
    onWordTok "FROM" \tok -> do
        _ <- requireSupport (qryFromFirst . gramQuery) (locSpan tok) "FROM-first query"
        fromClause <- parseFromClause
        (quantifier, items) <- fromMaybe (SelectDefault, []) <$> whenWord "SELECT" parseProjection
        core <- parseSelectCoreTail quantifier items Nothing (Just fromClause)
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

parseGroupByItem :: P (Located GroupByItem)
parseGroupByItem = do
    isGroupingSets <- (&&) <$> wordIsCurrent "GROUPING" <*> wordIsAt 1 "SETS"
    isRollup <- keywordBeforeParen "ROLLUP"
    isCube <- keywordBeforeParen "CUBE"
    if isGroupingSets || isRollup || isCube
        then evalContT do
            onWordTok "GROUPING" \tok -> do
                _ <- expectWordCI "SETS"
                groupingConstruct tok "GROUPING SETS" GroupByGroupingSets
            onWordTok "ROLLUP" \tok -> groupingConstruct tok "ROLLUP" GroupByRollup
            onWordTok "CUBE" \tok -> groupingConstruct tok "CUBE" GroupByCube
            lift (unexpectedHere "expected GROUPING SETS, ROLLUP, or CUBE")
        else groupByExprItem
    where
        keywordBeforeParen keyword = do
            current <- wordIsCurrent keyword
            mnext <- peekTokAt 1
            pure (current && maybe False ((== TokLParen) . locValue) mnext)

        groupingConstruct tok what ctor = do
            _ <- requireSupport (qryGroupingSetsCubeRollup . gramQuery) (locSpan tok) what
            items <- parseParenList parseGroupByItem
            locatedSpanning (locSpan tok) (ctor items)

groupByExprItem :: P (Located GroupByItem)
groupByExprItem = groupByItemFromExpr <$> parseExpr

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
    (quantifier, items) <- parseProjection
    into <- whenWordTok "INTO" parseSelectInto
    fromClause <- whenWord "FROM" parseFromClause
    parseSelectCoreTail quantifier items into fromClause

parseProjection :: P (SelectQuantifier, [Located SelectItem])
parseProjection = (,) <$> parseSelectQuantifier <*> parseSelectItems

parseSelectCoreTail ::
    SelectQuantifier ->
    [Located SelectItem] ->
    Maybe (Located SelectInto) ->
    Maybe FromClause ->
    P SelectCore
parseSelectCoreTail quantifier items into fromClause = do
    (whereExpr, prewhereExpr) <- parseWherePrewhere Nothing Nothing
    groupBy <-
        fromMaybe [] <$> whenWord "GROUP" (expectWordCI "BY" *> parseCommaSeparated parseGroupByItem)
    isWithTotals <- (&&) <$> wordIsCurrent "WITH" <*> wordIsAt 1 "TOTALS"
    withTotals <-
        if not (null groupBy) && isWithTotals
            then do
                tok <- expectWordCI "WITH"
                _ <- expectWordCI "TOTALS"
                _ <- requireSupport (qryWithTotals . gramQuery) (locSpan tok) "GROUP BY ... WITH TOTALS"
                pure True
            else pure False
    havingExpr <- whenWord "HAVING" parseExpr
    windows <- fromMaybe [] <$> whenWord "WINDOW" (parseCommaSeparated parseWindowDef)
    qualifyExpr <- whenWordTok "QUALIFY" \tok ->
        requireSupport (qryQualify . gramQuery) (locSpan tok) "QUALIFY"
            *> (parseExpr >>= locatedSpanning (locSpan tok))
    pure
        SelectCore
            { selectQuantifier = quantifier
            , selectItems = items
            , selectInto = into
            , selectFrom = fromClause
            , selectWhere = whereExpr
            , selectPrewhere = prewhereExpr
            , selectGroupBy = groupBy
            , selectGroupByTotals = withTotals
            , selectHaving = havingExpr
            , selectWindows = windows
            , selectQualify = qualifyExpr
            }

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

parseSelectItems :: P [Located SelectItem]
parseSelectItems = do
    mt <- peekTok
    startsClause <- case mt of
        Just (L _ tok)
            | Just w <- headWordOf tok -> isSelectClauseWordP w
        _ -> pure False
    if isNothing mt || startsClause
        then unexpectedHere "expected a projection expression"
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

-- | Parse one projection item with an optional @AS@ or bare alias.
parseSelectItem :: P (Located SelectItem)
parseSelectItem = withLocated do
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

parseWherePrewhere ::
    Maybe (Located Expr) ->
    Maybe (Located (Located Expr)) ->
    P (Maybe (Located Expr), Maybe (Located (Located Expr)))
parseWherePrewhere whereExpr prewhereExpr = evalContT do
    onWord "WHERE" do
        when (isJust whereExpr) (unexpectedHere "duplicate WHERE clause")
        expr <- parseExpr
        parseWherePrewhere (Just expr) prewhereExpr
    onWordTok "PREWHERE" \tok -> do
        _ <- requireSupport (qryPrewhere . gramQuery) (locSpan tok) "PREWHERE"
        when (isJust prewhereExpr) (unexpectedHere "duplicate PREWHERE clause")
        expr <- parseExpr >>= locatedSpanning (locSpan tok)
        parseWherePrewhere whereExpr (Just expr)
    pure (whereExpr, prewhereExpr)

parseWindowDef :: P (Located WindowDef)
parseWindowDef = withLocated (WindowDef <$> parseNamePart <*> (expectWordCI "AS" *> inParens parseWindowSpec))

-- ---------------------------------------------------------------------------
-- FROM and joins
-- ---------------------------------------------------------------------------

-- | Parse a comma-separated FROM list.
parseFromClause :: P FromClause
parseFromClause = FromClause <$> parseCommaSeparated parseTableRef

-- | Parse one table source with ONLY/descendant markers, sample, alias, FINAL, and joins.
parseTableRef :: P (Located TableRef)
parseTableRef = withLocated do
    allowOnly <- allowSupport (qryFromOnly . gramQuery)
    onlyFlag <-
        if allowOnly
            then do
                isOnly <- wordIsCurrent "ONLY"
                nextTok <- peekTokAt 1
                startsTarget <- case nextTok of
                    Just (L _ (TokWord wt))
                        | Just uw <- unquotedWord wt ->
                            if asciiEqCI "AS" (wordRaw uw)
                                then pure False
                                else tokenStartsBareAliasP nextTok
                        | otherwise -> pure True
                    _ -> pure False
                if isOnly && startsTarget
                    then expectWordCI "ONLY" $> True
                    else pure False
            else pure False
    source <- parseTableSource
    includeDescendants <- case locValue source of
        TableSourceName _ ->
            matchTok TokStar >>= \case
                Just starTok -> do
                    _ <-
                        requireSupport (qryFromDescendantStar . gramQuery) (locSpan starTok) "table * descendant marker"
                    pure True
                Nothing -> pure False
        _ -> pure False
    sample1 <- parseTableSample
    alias <- parseOptionalAlias True
    sample2 <- case sample1 of
        Just _ -> pure Nothing
        Nothing -> parseTableSample
    finalFlag <-
        isJust
            <$> whenWordTok "FINAL" \tok ->
                requireSupport (qryFromFinal . gramQuery) (locSpan tok) "FINAL modifier" $> ()
    chSample <- allowSupport (qryFromSampleClickHouse . gramQuery)
    sample3 <- if chSample then parseTableSample else pure Nothing
    joins <- manyWhile isJoinStart parseJoinClause
    pure
        (TableRef onlyFlag source includeDescendants alias finalFlag (sample1 <|> sample2 <|> sample3) joins)
    where
        isJoinStart = do
            qryGram <- asksGrammar gramQuery
            mw <- currentHeadWord
            pure $ case mw of
                Nothing -> False
                Just w ->
                    wordIn ["JOIN", "INNER", "LEFT", "RIGHT", "CROSS", "NATURAL", "ARRAY", "GLOBAL"] w
                        || (isSupported (qryJoinFull qryGram) && asciiEqCI "FULL" w)
                        || (isSupported (qryJoinAsof qryGram) && asciiEqCI "ASOF" w)
                        || (isSupported (qryJoinClickHouseModifiers qryGram) && wordIn ["ALL", "ANY", "SEMI", "ANTI"] w)

parseTableSample :: P (Maybe (Located TableSample))
parseTableSample = do
    chSample <- allowSupport (qryFromSampleClickHouse . gramQuery)
    if chSample then parseClickHouseSample else parseTablesample
    where
        parseTablesample = whenWordTok "TABLESAMPLE" \tok -> do
            _ <- requireSupport (qryFromTableSample . gramQuery) (locSpan tok) "TABLESAMPLE"
            mw <- currentWord
            method <- case mw of
                Just (mTok, w) -> advanceTok $> L (locSpan mTok) w
                Nothing -> pure (L (locSpan tok) "SYSTEM")
            (amount, percent) <- evalContT do
                onTok TokLParen do
                    result <- sampleAmount
                    _ <- expectTok TokRParen
                    pure result
                lift sampleAmount
            repeatable <- whenWord "REPEATABLE" (inParens parseExpr)
            locatedSpanning
                (locSpan tok)
                (TableSample method amount percent repeatable Nothing)

        parseClickHouseSample = whenWordTok "SAMPLE" \tok -> do
            amount <- parseExpr
            offset <- whenWord "OFFSET" parseExpr
            locatedSpanning
                (locSpan tok)
                (TableSample (L (locSpan tok) "SAMPLE") amount False Nothing offset)

{- | Parse a TABLESAMPLE amount.  The expression stops above modulo precedence
so a trailing @%@ stays the sample unit instead of starting a binary modulo,
and the suffix is reported separately instead of being dropped.
-}
sampleAmount :: P (Located Expr, Bool)
sampleAmount = do
    amount <- parseExprPrec (precMul + 1)
    percent <- isJust <$> matchTok (TokOperator "%")
    pure (amount, percent)

parseJoinClause :: P (Located JoinClause)
parseJoinClause = withLocated do
    natural <- isJust <$> matchWordCI "NATURAL"
    mGlobalSpan <-
        whenWordTok "GLOBAL" \tok ->
            requireSupport (qryJoinClickHouseModifiers . gramQuery) (locSpan tok) "GLOBAL JOIN" $> locSpan tok
    let globalFlag = isJust mGlobalSpan
    strictness <- fmap (\(L sp _, w) -> L sp w) <$> matchAnyWordCI ["ALL", "ANY", "SEMI", "ANTI"]
    traverse_
        (\(L sp _) -> requireSupport (qryJoinClickHouseModifiers . gramQuery) sp "join strictness")
        strictness
    ParsedJoinKind {pjkKind = kind, pjkExplicitInner = explicitInner, pjkAsofBeforeDir = asofBeforeDir} <-
        parseJoinKind
    let isJoinArray (JoinArray _) = True
        isJoinArray _ = False
    traverse_
        ( \gSp -> when (isJoinArray kind) (throwParse ParseUnsupported gSp "GLOBAL ARRAY JOIN is not supported")
        )
        mGlobalSpan
    case strictness of
        Nothing -> pure ()
        Just (L strictSp strictRaw) -> do
            when natural $
                throwParse ParseUnsupported strictSp "NATURAL JOIN does not support join strictness"
            when (kind == JoinCross || isJoinArray kind) $
                throwParse ParseUnsupported strictSp "CROSS/ARRAY JOIN does not support join strictness"
            when asofBeforeDir $
                throwParse
                    ParseUnsupported
                    strictSp
                    "ASOF must follow LEFT/RIGHT when combined with join strictness"
            when (wordIn ["SEMI", "ANTI"] strictRaw && (explicitInner || kind == JoinFull)) $
                throwParse ParseUnsupported strictSp "SEMI/ANTI JOIN only supports JOIN, LEFT, RIGHT, or ASOF"
    target <- case kind of
        JoinArray bool -> JoinTargetArray <$> parseArrayJoinItems bool
        _ -> JoinTargetTable <$> parseTableRef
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

        rejectJoinConstraint forbidden message =
            peekTok >>= traverse_ \(L sp tok) ->
                when (maybe False (wordIn forbidden) (headWordOf tok)) $
                    throwParse ParseUnsupported sp message

        needsCondition qryGram = \case
            JoinInner -> qryJoinInnerNeedsCondition qryGram
            JoinLeft -> qryJoinOuterNeedsCondition qryGram
            JoinRight -> qryJoinOuterNeedsCondition qryGram
            JoinFull -> qryJoinOuterNeedsCondition qryGram
            JoinAsof _ -> True
            JoinCross -> False
            JoinArray _ -> False

data ParsedJoinKind = ParsedJoinKind
    { pjkKind :: !JoinKind
    , pjkExplicitInner :: !Bool
    , pjkAsofBeforeDir :: !Bool
    }

parseJoinKind :: P ParsedJoinKind
parseJoinKind = evalContT do
    onWord "JOIN" (pure (ParsedJoinKind JoinInner False False))
    onWord "INNER" (expectWordCI "JOIN" $> ParsedJoinKind JoinInner True False)
    onWordTok "LEFT" \tok -> evalContT do
        onWord "ARRAY" do
            _ <- requireSupport (qryJoinArray . gramQuery) (locSpan tok) "LEFT ARRAY JOIN"
            expectWordCI "JOIN" $> ParsedJoinKind (JoinArray True) False False
        onWord "ASOF" do
            _ <- requireSupport (qryJoinClickHouseModifiers . gramQuery) (locSpan tok) "LEFT ASOF JOIN"
            expectWordCI "JOIN" $> ParsedJoinKind (JoinAsof False) False False
        lift (matchWordCI "OUTER" *> expectWordCI "JOIN" $> ParsedJoinKind JoinLeft False False)
    onWord "RIGHT" (matchWordCI "OUTER" *> expectWordCI "JOIN" $> ParsedJoinKind JoinRight False False)
    onWordTok "FULL" \tok -> do
        _ <- requireSupport (qryJoinFull . gramQuery) (locSpan tok) "FULL JOIN"
        matchWordCI "OUTER" *> expectWordCI "JOIN" $> ParsedJoinKind JoinFull False False
    onWord "CROSS" (expectWordCI "JOIN" $> ParsedJoinKind JoinCross False False)
    onWordTok "ARRAY" \tok -> do
        _ <- requireSupport (qryJoinArray . gramQuery) (locSpan tok) "ARRAY JOIN"
        expectWordCI "JOIN" $> ParsedJoinKind (JoinArray False) False False
    onWordTok "ASOF" \tok -> do
        _ <- requireSupport (qryJoinAsof . gramQuery) (locSpan tok) "ASOF JOIN"
        mRight <- matchWordCI "RIGHT"
        traverse_
            (\rTok -> requireSupport (qryJoinAsofRight . gramQuery) (locSpan rTok) "ASOF RIGHT JOIN")
            mRight
        mLeft <- if isJust mRight then pure Nothing else matchWordCI "LEFT"
        expectWordCI "JOIN"
            $> ParsedJoinKind (JoinAsof (isJust mRight)) False (isJust mRight || isJust mLeft)
    lift (expectWordCI "JOIN" >>= (`unexpectedUnsupported` "expected JOIN"))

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
    onWord "USING" (Just . JoinUsing <$> parseParenList parseNamePart)
    pure Nothing

parseTableSource :: P (Located TableSource)
parseTableSource = evalContT do
    onWordTok "LATERAL" \tok -> do
        _ <- requireSupport (qryLateral . gramQuery) (locSpan tok) "LATERAL table source"
        parseTableSourceBase >>= locatedSpanning (locSpan tok) . TableSourceLateral
    lift parseTableSourceBase

parseTableSourceBase :: P (Located TableSource)
parseTableSourceBase = do
    mt <- peekTok
    case mt of
        Just (L _ TokLParen) -> withLocated $ inParens do
            isQuery <- queryStartsAt 0
            if isQuery
                then TableSourceSubquery <$> inSubqueryP parseQuery
                else TableSourceParens <$> parseFromClause
        Just (L tokSp (TokWord wt))
            | Just uw <- unquotedWord wt
            , asciiEqCI "VALUES" (wordRaw uw) -> do
                _ <- requireSupport (qryFromValues . gramQuery) tokSp "FROM VALUES"
                rows <- parseValuesRows
                locatedSpanning tokSp (TableSourceValues rows)
            | otherwise -> do
                name <- parseName
                mSpecial <- tryParseSpecialTableFunc exprCallbacks name
                case mSpecial of
                    Just tbl -> pure tbl
                    Nothing -> do
                        next <- peekTok
                        case next of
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
                            _ -> pure (L (locSpan name) (TableSourceName name))
        _ -> unexpectedHere "expected a table name or subquery"
    where
        isAllowedTvf allowed (Name [L _ (NamePart raw False)]) = Set.member (asciiUpperBS raw) allowed
        isAllowedTvf _ _ = False
