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
    parseQueryIn,
    parsePivot,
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
import Occam.Frontend.Parser.Query.Output (closedTransformOutput, closedUnpivotOutput)
import Occam.Frontend.Parser.Query.Select (
    parsePrefixAlias,
    parseProjection,
    parseSelectCoreTail,
    parseSelectInto,
    parseSelectItem,
    startsUsingSample,
 )
import Occam.Frontend.Parser.Query.Table (
    TableSourceMode (..),
    nonEmptyList,
    parseArrayJoinItems,
    parseClickHouseJoinOperator,
    parseJoinConstraint,
    parseJoinKind,
    parseMySQLIndexHint,
    parseRowsFrom,
    parseRowsFromAlias,
    parseSqliteIndexHint,
    parseSystemTime,
    parseSystemTimePoint,
    parseTableOrdinality,
    parseTableSample,
    requireModifierName,
    rowsFromItems,
    startsMySQLIndexHint,
 )
import Occam.Frontend.Parser.Query.Tail (QueryTailInfo (..), parseLimitClause, parseQueryTail)
import Occam.Frontend.Parser.SpecialFuncs (tryParseSpecialTableFunc)
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan)
import Occam.Parser.Dialect (dialectCanonicalName)
import Occam.Parser.Grammar (
    CteTraversalStyle (..),
    GrammarProfile (..),
    LateralStyle (..),
    QueryGrammar (..),
    SetOperationStyle (..),
    TableSampleStyle (..),
    TableValuedFuncPolicy (..),
    UtilityGrammar (..),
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
    items <- parseCommaSeparated (parseWithItem recursive)
    locatedSpanning (locSpan tok) (WithClause recursive items)

parseWithItem :: Bool -> P (Located WithItem)
parseWithItem recursive = do
    allowScalar <- isSupported <$> asksGrammar (qryScalarWith . gramQuery)
    if not allowScalar
        then fmap (fmap WithCte) (parseCte recursive)
        else do
            isCte <- looksLikeRelationCte
            if isCte
                then fmap (fmap WithCte) (parseCte recursive)
                else withLocated do
                    expr <- parseExpr
                    _ <- expectWordCI "AS"
                    WithScalar expr <$> parseNamePart

{- | True when the upcoming @WITH@ item has the shape
@name [(col, ...)] AS [MATERIALIZED | NOT MATERIALIZED] (@.
-}
looksLikeRelationCte :: P Bool
looksLikeRelationCte =
    peekTokAt 0 >>= \case
        Just (L _ (TokWord _)) -> do
            isAs <- wordIsAt 1 "AS"
            if isAs
                then startsCteBody 2
                else
                    peekTokAt 1 >>= \case
                        Just (L _ TokLParen) -> skipIdentList 2 >>= maybe (pure False) startsCteBody
                        _ -> pure False
        _ -> pure False
    where
        startsCteBody offset = do
            isLParen <- (== Just TokLParen) . fmap locValue <$> peekTokAt offset
            if isLParen
                then pure True
                else do
                    isMat <- wordIsAt offset "MATERIALIZED"
                    if isMat
                        then (== Just TokLParen) . fmap locValue <$> peekTokAt (offset + 1)
                        else do
                            isNot <- wordIsAt offset "NOT"
                            isNotMat <- if isNot then wordIsAt (offset + 1) "MATERIALIZED" else pure False
                            if isNotMat
                                then (== Just TokLParen) . fmap locValue <$> peekTokAt (offset + 2)
                                else pure False
        skipIdentList offset =
            peekTokAt offset >>= \case
                Just (L _ (TokWord _)) ->
                    peekTokAt (offset + 1) >>= \case
                        Just (L _ TokComma) -> skipIdentList (offset + 2)
                        Just (L _ TokRParen) -> do
                            isAs <- wordIsAt (offset + 2) "AS"
                            pure (if isAs then Just (offset + 3) else Nothing)
                        _ -> pure Nothing
                _ -> pure Nothing

parseCte :: Bool -> P (Located Cte)
parseCte recursive = withLocated do
    namePart <- parseNamePart
    cols <- parseOptionalColumnNames
    _ <- expectWordCI "AS"
    materialized <- parseMaterializedHint
    body <- inParens $ inSubqueryP $ withLocated do
        stmt <- parseCteBodyHook
        case locValue stmt of
            StatementQuery q -> pure (CteQuery q)
            _ -> do
                when recursive $
                    void
                        (requireSupport (qryRecursiveCteDml . gramQuery) (locSpan stmt) "a modifying CTE in WITH RECURSIVE")
                pure (CteStatement stmt)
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
parseQuery = parseQueryIn RequiredQuery

-- | Parse a query in the position supplied by the enclosing production.
parseQueryIn :: QueryContext -> P (Located Query)
parseQueryIn context = do
    start <- currentSpan
    mWith <- parseOptionalWith
    parseQueryRest context start mWith

-- | Parse the body and tail after an already-parsed optional WITH clause.
parseQueryRest :: QueryContext -> ByteSpan -> Maybe (Located WithClause) -> P (Located Query)
parseQueryRest context start mWith = do
    peekTok >>= \case
        Just (L sp TokLParen)
            | isJust mWith ->
                void (requireSupport (qryGroupedAfterWith . gramQuery) sp "a parenthesized query after WITH")
            | context == RequiredQuery -> do
                style <- asksGrammar (qrySetOperationStyle . gramQuery)
                when (style == SetOperationsSQLite) $
                    unexpectedHere "SQLite requires SELECT or VALUES at the start of a query"
        _ -> pure ()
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
            , queryRowsExamined = queryTailRowsExamined tailInfo
            , queryOffset = queryTailOffset tailInfo
            , queryFetch = queryTailFetch tailInfo
            , queryFor = queryTailFor tailInfo
            , querySettings = queryTailSettings tailInfo
            , queryFormat = queryTailFormat tailInfo
            }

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
            Just TokLParen -> withLocated (QueryBodyParen <$> inParens (parseQueryIn WrappedOperand))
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

parseSelectCore :: P SelectCore
parseSelectCore = do
    (quantifier, modifiers, items) <- parseProjection
    into <- whenWordTok "INTO" parseSelectInto
    fromClause <- whenWord "FROM" (parseFromClauseIn QueryTableRef)
    parseSelectCoreTail quantifier modifiers items into fromClause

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
    unpivot <- allowSupport (qryFromUnpivot . gramQuery)
    transformed <-
        if unpivot && context == QueryTableRef
            then whenWordTok "UNPIVOT" \tok -> do
                let reject =
                        throwParse
                            ParseUnsupported
                            (locSpan tok)
                            "unsupported UNPIVOT input modifier"
                when
                    (onlyFlag || isJust prefix || isJust (sample1 <|> sample2 <|> sample3) || isJust ordinality)
                    reject
                include <- isJust <$> whenWordTok "INCLUDE" (const (expectWordCI "NULLS"))
                unless include $ void (whenWordTok "EXCLUDE" (const (expectWordCI "NULLS")))
                (value, label, sels) <- inParens do
                    value <- parseNamePart
                    _ <- expectWordCI "FOR"
                    label <- parseNamePart
                    _ <- expectWordCI "IN"
                    sels <- parseParenList do
                        name <- parseNamePart
                        labelAlias <- whenWordTok "AS" (const parseNamePart)
                        pure (name, labelAlias)
                    pure (value, label, sels)
                transformSpan <- locSpan <$> locatedSpanning (locSpan source) ()
                outer <- parseOptionalAlias True
                let output = fmap (map locValue) (closedUnpivotOutput source alias (map fst sels) label value outer)
                pure
                    ( L transformSpan (TableSourceUnpivot source alias (UnpivotSpec include value label sels output))
                    , outer
                    )
            else pure Nothing
    pivot <-
        if unpivot && context == QueryTableRef && isNothing transformed
            then whenWordTok "PIVOT" \tok -> do
                let reject :: P a
                    reject =
                        throwParse
                            ParseUnsupported
                            (locSpan tok)
                            "PIVOT needs a single SUM column and fixed literal keys"
                when
                    (onlyFlag || isJust prefix || isJust (sample1 <|> sample2 <|> sample3) || isJust ordinality)
                    reject
                (agg, aggAlias, col, key, entries) <- inParens do
                    aggregate <- parseExpr
                    input <- case locValue aggregate of
                        ExprCall (L _ fn)
                            | Name [L _ (NamePart raw False)] <- locValue (functionName fn)
                            , asciiEqCI "sum" raw
                            , [L _ (FunctionArgExpr (L _ (ExprColumn (L _ (Name [c])))))] <- functionArgs fn
                            , not (functionDistinct fn)
                            , null (functionParamArgs fn)
                            , null (functionOrderBy fn)
                            , null (functionWithinGroup fn)
                            , isNothing (functionOver fn)
                            , isNothing (functionFilter fn)
                            , isNothing (functionSeparator fn)
                            , isNothing (functionLimit fn)
                            , isNothing (functionNullTreatment fn) ->
                                pure c
                        _ -> reject
                    aggAlias <- whenWordTok "AS" (const parseNamePart)
                    _ <- expectWordCI "FOR"
                    key <- parseNamePart
                    _ <- expectWordCI "IN"
                    entries <- parseParenList do
                        value <- parseExpr
                        al <- whenWordTok "AS" (const parseNamePart)
                        case locValue value of
                            ExprLiteral {} -> pure (value, al)
                            _ -> reject
                    pure (aggregate, aggAlias, input, key, entries)
                sp <- locSpan <$> locatedSpanning (locSpan source) ()
                outer <- parseOptionalAlias True
                let output = do
                        -- DuckDB supplies unwritten labels; do not reconstruct value display names.
                        Nothing <- pure aggAlias
                        labels <- traverse snd entries
                        map locValue <$> closedTransformOutput source alias [col, key] labels outer
                pure
                    (L sp (TableSourceFixedPivot source alias (FixedPivotSpec agg aggAlias key entries output)), outer)
            else pure Nothing
    let (finalSource, finalAlias) = fromMaybe (source, alias) (transformed <|> pivot)
    joins <- if allowJoins then manyWhile isJoinStart (parseJoinClause context) else pure []
    pure
        TableRef
            { tableRefOnly = onlyFlag
            , tableRefSource = finalSource
            , tableRefIncludeDescendants = includeDescendants
            , tableRefOrdinality = ordinality
            , tableRefRowsFromDefinition = rowsFromDef
            , tableRefAlias = finalAlias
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

-- | Parse DuckDB @PIVOT@ or @UNPIVOT@ into its structural clause fields.
parsePivot :: P (Located PivotStmt)
parsePivot = withLocated do
    (headSpan, isUnpivot) <-
        matchAnyWordCI ["PIVOT", "UNPIVOT"]
            >>= maybe
                (unexpectedHere "expected PIVOT or UNPIVOT")
                (\(L sp _, word) -> pure (sp, asciiEqCI "UNPIVOT" word))
    _ <-
        requireSupport (utilPivotUnpivot . gramUtility) headSpan (if isUnpivot then "UNPIVOT" else "PIVOT")
    source <- parseTableRef
    _ <- expectWordCI "ON"
    onExprs <- parseCommaSeparated (parseExprPrec precOther)
    if isUnpivot
        then do
            expectWordsCI ["INTO", "NAME"]
            intoName <- parseNamePart
            _ <- expectWordCI "VALUE"
            PivotStmt True source onExprs [] [] [] (Just intoName) . Just <$> parseNamePart
        else do
            inValues <- fromMaybe [] <$> whenWord "IN" (parseParenList parseExpr)
            using <- fromMaybe [] <$> whenWord "USING" (parseCommaSeparated parseSelectItem)
            groupBy <- fromMaybe [] <$> whenWord "GROUP" (expectWordCI "BY" *> parseCommaSeparated parseExpr)
            pure (PivotStmt False source onExprs inValues using groupBy Nothing Nothing)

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
            pivot <- (||) <$> wordIsCurrent "PIVOT" <*> wordIsCurrent "UNPIVOT"
            supported <- allowSupport (utilPivotUnpivot . gramUtility)
            case () of
                _
                    | isQuery -> TableSourceSubquery <$> inSubqueryP (parseQueryIn WrappedOperand)
                    | pivot && supported && context == QueryTableRef ->
                        TableSourceSimplifiedPivot <$> inSubqueryP parsePivot
                    | otherwise -> do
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
