{- | CREATE TABLE, column, constraint, and table-option grammar.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L3612,#L3814): https://www.postgresql.org/docs/18/sql-createtable.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L3217): https://dev.mysql.com/doc/refman/8.4/en/create-table.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L2494,#L6101): https://mariadb.com/kb/en/create-table/
- SQLite 3.53 (version-3.53.3, src/parse.y#L208): https://www.sqlite.org/lang_createtable.html
- DuckDB 1.5 (v1.5.5, third_party/libpg_query/grammar/grammar.y#L178): https://duckdb.org/docs/1.5/sql/statements/create_table
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserCreateQuery.cpp#L599,#L750,#L1354): https://clickhouse.com/docs/sql-reference/statements/create/table
-}
module Occam.Frontend.Parser.DDL.CreateTable (
    ColumnDefOpts (..),
    parseCreateTable,
    parseIfNotExists,
    parseOptionalOnCluster,
    parseOptionalOnClusterName,
    parseColumnDef,
    parseColumnConflict,
    parseColumnDefWith,
    parseTableConstraint,
    parseAlterTableConstraint,
    parseTableOption,
    parseTableOptionList,
    parseOptionalWithData,
    parsePartitionBoundSpec,
    validatePgRelationName,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (StateT, execStateT, gets, modify')
import Data.ByteString (ByteString)
import Data.Foldable (find)
import Data.Functor (($>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Occam.Core.Schema (KeyColumns (..), temporalKey)
import Occam.Frontend.AST.DDL
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan, spanIsEmpty, spanStart)
import Occam.Parser.Grammar (
    AlterGrammar (..),
    DefaultExprPolicy (..),
    EngineClauseMode (..),
    GrammarProfile (..),
    TableGrammar (..),
    TableOptionGrammar (..),
    UtilityGrammar (..),
 )

-- | Consume @IF NOT EXISTS@ and report whether it was present.
parseIfNotExists :: P Bool
parseIfNotExists = isJust <$> whenWord "IF" (expectWordsCI ["NOT", "EXISTS"])

-- | Consume optional ClickHouse @ON CLUSTER name@ clause when supported.
parseOptionalOnCluster :: P ()
parseOptionalOnCluster = void parseOptionalOnClusterName

-- | Retain the cluster name for a caller that models locality.
parseOptionalOnClusterName :: P (Maybe (Located NamePart))
parseOptionalOnClusterName = do
    hasOnCluster <- (&&) <$> wordIsCurrent "ON" <*> wordIsAt 1 "CLUSTER"
    if hasOnCluster
        then do
            clTok <- expectWordCI "ON"
            _ <- requireSupport (utilClickHouseOnCluster . gramUtility) (locSpan clTok) "ON CLUSTER"
            _ <- expectWordCI "CLUSTER"
            Just <$> parseNamePart
        else pure Nothing

data CreateTableTail = CreateTableTail
    { cttOptions :: ![Located TableOption]
    , cttEngine :: !(Maybe TableEngineClause)
    , cttSettings :: ![Located SettingItem]
    , cttPartitionBy :: !(Maybe (Located PartitionBy))
    , cttPartitionSpec :: !(Maybe OpaqueBody)
    , cttPartitionInterval :: !(Maybe (Located Expr))
    , cttStructureSource :: !(Maybe (Located Name))
    , cttAs :: !(Maybe (Located Query))
    , cttWithData :: !(Maybe Bool)
    }

-- | Parse a CREATE TABLE body, including partition, option, and CTAS tails.
parseCreateTable :: P CreateTable
parseCreateTable = do
    ifNotExists <- parseIfNotExists
    name <- parseName
    parseOptionalOnCluster
    bareQuery <- startsBareCtas
    hasParens <- if bareQuery then pure False else (== Just TokLParen) <$> peekToken
    standaloneLike <- allowSupport (tblStandaloneLike . gramTable)
    bareLike <- (standaloneLike &&) <$> wordIsCurrent "LIKE"
    elements <-
        if bareLike
            then do
                tok <- expectWordCI "LIKE"
                source <- parseName
                let clause = L (mergeSpan (locSpan tok) (locSpan source)) (TableConstraintLike source [])
                pure [rewrap TableElementConstraint clause]
            else if bareQuery then pure [] else parseOptParenList parseTableElement
    -- In MySQL and MariaDB LIKE is the entire table body, with or
    -- without parentheses. Do not accept PostgreSQL's mixed elements.
    likeOnly <-
        if standaloneLike && any isLike elements
            then case elements of
                [L _ (TableElementConstraint (L _ (TableConstraintLike _ [])))] -> pure True
                _ -> unexpectedHere "LIKE must be the only table definition"
            else pure False
    when (hasParens && null elements) $
        void
            (requireSupport (tblEmptyColumnList . gramTable) (locSpan name) "empty column list in CREATE TABLE")
    partition <-
        if hasParens || likeOnly
            then pure Nothing
            else whenWordTok "PARTITION" \tok -> do
                _ <- requireSupport (tblPartitionOf . gramTable) (locSpan tok) "PARTITION OF"
                parsePartitionOf (locSpan tok)
    sqlite <- allowSupport (tblOptSqliteStrict . tblOptions . gramTable)
    let emptyTail = CreateTableTail [] Nothing [] Nothing Nothing Nothing Nothing Nothing Nothing
    tailInfo <- case (likeOnly, sqlite) of
        (True, _) -> pure emptyTail
        (_, True) -> do
            options <- whenTokenStartsTableOption
            case options of
                Just opts -> pure emptyTail {cttOptions = reverse opts}
                Nothing -> execStateT parseCreateTableTail emptyTail
        _ -> execStateT parseCreateTableTail emptyTail
    when (hasParens && isJust (cttAs tailInfo)) $
        void (requireSupport (tblCtasColumnList . gramTable) (locSpan name) "CTAS column list")
    when (isJust (cttStructureSource tailInfo)) $ do
        let directStorage engine =
                let part = tableEngineName engine
                 in namePartRaw (locValue part) `elem` ["Memory", "Null"]
                        && locSpan part == opaqueBodySpan (tableEngineExpression engine)
        unless (not hasParens && maybe True directStorage (cttEngine tailInfo)) $
            unexpectedHere "AS table permits only modeled explicit engine overrides"
    let hasBody =
            hasParens
                || not (null elements)
                || isJust (cttStructureSource tailInfo)
                || isJust (cttAs tailInfo)
                || isJust (cttEngine tailInfo)
                || isJust partition
    unless hasBody $
        unexpectedHere "CREATE TABLE requires a column list, PARTITION OF, ENGINE, or AS clause"
    pure
        CreateTable
            { createTableName = name
            , createTableIfNotExists = ifNotExists
            , createTableElements = maybe elements fst partition
            , createTableOptions = reverse (cttOptions tailInfo)
            , createTableEngine = cttEngine tailInfo
            , createTableSettings = reverse (cttSettings tailInfo)
            , createTablePartitionOf = snd <$> partition
            , createTablePartitionBy = cttPartitionBy tailInfo
            , createTablePartitionSpec = cttPartitionSpec tailInfo
            , createTablePartitionInterval = cttPartitionInterval tailInfo
            , createTableStructureSource = cttStructureSource tailInfo
            , createTableAs = cttAs tailInfo
            , createTableWithData = cttWithData tailInfo
            }
    where
        isLike (L _ (TableElementConstraint (L _ TableConstraintLike {}))) = True
        isLike _ = False
        whenTokenStartsTableOption = do
            startsOption <- maybe False (wordIn ["STRICT", "WITHOUT"]) <$> currentHeadWord
            if startsOption
                then Just <$> parseCommaSeparated parseTableOption
                else pure Nothing

parsePartitionOf :: ByteSpan -> P ([Located TableElement], Located TablePartition)
parsePartitionOf startSp = do
    _ <- expectWordCI "OF"
    parent <- parseName
    validatePgRelationName parent
    overrides <- parseOptParenNonEmptyList partitionElement
    bound <- evalContT do
        onWord "DEFAULT" (pure PartitionBoundDefault)
        lift do
            _ <- expectWordsCI ["FOR", "VALUES"]
            parsePartitionBoundSpec
    partition <- locatedSpanning startSp (TablePartition parent bound)
    pure (overrides, partition)
    where
        -- Partition columns can override a default but inherit their type.
        partitionElement =
            currentHeadWord >>= \case
                Just w
                    | wordIn ["CONSTRAINT", "PRIMARY", "UNIQUE", "FOREIGN", "CHECK"] w ->
                        rewrap TableElementConstraint <$> parseTableConstraint
                _ ->
                    rewrap TableElementColumn <$> withLocated do
                        name <- parseNamePart
                        _ <- whenWord "WITH" (expectWordCI "OPTIONS")
                        constraints <- parseColumnConstraints (ColumnDefOpts False True) []
                        pure (ColumnDef name Nothing constraints [])

-- | Parse PostgreSQL list, range, hash, or DEFAULT partition-bound syntax.
parsePartitionBoundSpec :: P PartitionBound
parsePartitionBoundSpec = evalContT do
    onWord "IN" (PartitionBoundIn <$> parseParenList parseExpr)
    onWord "FROM" do
        froms <- parseParenList parseExpr
        _ <- expectWordCI "TO"
        tos <- parseParenList parseExpr
        pure (PartitionBoundFromTo froms tos)
    onWord "WITH" (PartitionBoundWith <$> parseParenList ((,) <$> parseNamePart <*> parseExpr))
    lift (unexpectedHere "expected IN, FROM, or WITH after FOR VALUES")

parseCreateTableTail :: StateT CreateTableTail P ()
parseCreateTableTail = do
    bareQuery <- lift startsBareCtas
    if bareQuery then collectCreateTableQuery else parseCreateTableNonQueryTail

parseCreateTableNonQueryTail :: StateT CreateTableTail P ()
parseCreateTableNonQueryTail =
    lift currentHeadWord >>= \case
        Just w
            | asciiEqCI "AS" w -> lift (expectWordCI "AS") *> collectCreateTableAs
            | asciiEqCI "SETTINGS" w -> do
                items <- lift do
                    tok <- expectWordCI "SETTINGS"
                    _ <- requireSupport (tblOptSettings . tblOptions . gramTable) (locSpan tok) "SETTINGS"
                    parseCommaSeparated parseSettingItem
                modify' (\s -> s {cttSettings = reverse items ++ cttSettings s})
                parseCreateTableTail
            | asciiEqCI "PARTITION" w -> do
                pgPart <- lift (allowSupport (tblOptPgPartitionBy . tblOptions . gramTable))
                mysqlPart <- lift (allowSupport (tblPartitionSpecs . gramTable))
                isPartBy <- lift (wordIsAt 1 "BY")
                if pgPart
                    then do
                        partBy <- lift $ withLocated do
                            _ <- expectWordCI "PARTITION"
                            _ <- expectWordCI "BY"
                            (stratTok, stratRaw) <-
                                currentWord >>= maybe (unexpectedHere "expected partitioning strategy after PARTITION BY") pure
                            _ <- advanceTok
                            PartitionBy (L (locSpan stratTok) stratRaw) <$> parseParenList parseExpr
                        modify' (\s -> s {cttPartitionBy = Just partBy})
                        parseCreateTableTail
                    else
                        if mysqlPart && isPartBy
                            then do
                                (partBy, partSpec, interval) <- lift parseMySQLPartitionSpec
                                modify'
                                    (\s -> s {cttPartitionBy = Just partBy, cttPartitionSpec = partSpec, cttPartitionInterval = interval})
                                parseCreateTableTail
                            else do
                                option <- lift parseTableOption
                                modify' (\s -> s {cttOptions = option : cttOptions s})
                                parseCreateTableTail
            | asciiEqCI "ENGINE" w -> do
                mode <- lift (asksGrammar (tblOptEngineMode . tblOptions . gramTable))
                case mode of
                    EngineClickHouseExpr -> do
                        body <- lift do
                            _ <- expectWordCI "ENGINE"
                            _ <- matchTok TokEq
                            engineName <- parseNamePart
                            rest <- parseOpaqueUntil OpaqueEngineExpression ["AS", "SETTINGS", "TO", "POPULATE"]
                            let sp
                                    | spanIsEmpty (opaqueBodySpan rest) = locSpan engineName
                                    | otherwise = mergeSpan (locSpan engineName) (opaqueBodySpan rest)
                            pure (TableEngineClause engineName (OpaqueBody sp OpaqueEngineExpression))
                        modify' (\s -> s {cttEngine = Just body})
                    EngineTableOption -> do
                        option <- lift parseTableOption
                        modify' (\s -> s {cttOptions = option : cttOptions s})
                    EngineNone -> lift do
                        engTok <- expectWordCI "ENGINE"
                        unexpectedUnsupported engTok "ENGINE clause is not supported"
                -- A trailing ENGINE is the last modeled clause of AS table.
                copying <- gets (isJust . cttStructureSource)
                unless copying parseCreateTableTail
        Just _ -> collectOption
        Nothing -> do
            comma <- lift ((== Just TokComma) <$> peekToken)
            mysqlOptions <-
                lift ((== EngineTableOption) <$> asksGrammar (tblOptEngineMode . tblOptions . gramTable))
            when (comma && mysqlOptions) (lift advanceTok *> collectOption)
    where
        collectOption = do
            option <- lift parseTableOption
            modify' (\s -> s {cttOptions = option : cttOptions s})
            parseCreateTableTail

-- ClickHouse AS [db.]table copies a definition, not rows. Do not lower
-- it to SELECT *, nor accept table functions as named sources.
collectCreateTableAs :: StateT CreateTableTail P ()
collectCreateTableAs = do
    clickHouse <-
        lift ((== EngineClickHouseExpr) <$> asksGrammar (tblOptEngineMode . tblOptions . gramTable))
    query <- lift (queryStartsAt 0)
    if not clickHouse || query
        then collectCreateTableQuery
        else do
            source <- lift parseName
            when (length (nameParts (locValue source)) > 2) $
                lift (unexpectedHere "expected [db.]table after AS")
            modify' (\s -> s {cttStructureSource = Just source})
            hasEngine <- gets (isJust . cttEngine)
            engineAfter <- lift (wordIsCurrent "ENGINE")
            when (not hasEngine && engineAfter) parseCreateTableNonQueryTail

collectCreateTableQuery :: StateT CreateTableTail P ()
collectCreateTableQuery = do
    q <- lift parseQuery
    withData <- lift parseOptionalWithData
    modify' (\s -> s {cttAs = Just q, cttWithData = withData})

-- Restrict omitted AS to the SELECT and WITH forms verified on both engines.
startsBareCtas :: P Bool
startsBareCtas = do
    allowed <- allowSupport (tblCtasWithoutAs . gramTable)
    if allowed then go 0 else pure False
    where
        go offset =
            peekTokAt offset >>= \case
                Just (L _ TokLParen) -> go (offset + 1)
                _ -> do
                    select <- wordIsAt offset "SELECT"
                    withQuery <- wordIsAt offset "WITH"
                    versioning <- startsSystemVersioningAt (offset + 1)
                    if select || (withQuery && not versioning) then queryStartsAt 0 else pure False

-- WITH SYSTEM VERSIONING is a table option, not the start of a CTE.
startsSystemVersioningAt :: Int -> P Bool
startsSystemVersioningAt offset = (&&) <$> wordIsAt offset "SYSTEM" <*> wordIsAt (offset + 1) "VERSIONING"

parseTableElement :: P (Located TableElement)
parseTableElement = do
    mw <- currentHeadWord
    skippingIdx <- allowSupport (tblInlineSkippingIndex . gramTable)
    periodFor <- allowSupport (tblPeriodFor . gramTable)
    isPeriodFor <- (&&) <$> wordIsCurrent "PERIOD" <*> wordIsAt 1 "FOR"
    case mw of
        Just w
            | asciiEqCI "PROJECTION" w -> rewrap TableElementProjection <$> parseProjectionDef
            | skippingIdx && asciiEqCI "INDEX" w ->
                rewrap TableElementSkippingIndex <$> parseSkippingIndex
            | periodFor && isPeriodFor -> parsePeriodForElement
            | startsTableConstraint w -> rewrap TableElementConstraint <$> parseTableConstraint
        _ -> rewrap TableElementColumn <$> parseColumnDef

parsePeriodForElement :: P (Located TableElement)
parsePeriodForElement = withLocated do
    _ <- expectWordCI "PERIOD"
    _ <- expectWordCI "FOR"
    nextTok <- peekToken
    mName <- case nextTok of
        Just TokLParen -> pure Nothing
        _ -> Just <$> parseNamePart
    _ <- expectTok TokLParen
    col1 <- parseNamePart
    _ <- expectTok TokComma
    col2 <- parseNamePart
    _ <- expectTok TokRParen
    pure (TableElementPeriod mName col1 col2)

-- MariaDB 13.1.2 sql_yacc.yy opt_part_interval2: normalize the two
-- Oracle spellings to the same interval expression, retaining token spans.
parseRangePartitionInterval :: P (Located Expr)
parseRangePartitionInterval = do
    oracle <- (||) <$> wordIsAt 2 "NUMTODSINTERVAL" <*> wordIsAt 2 "NUMTOYMINTERVAL"
    if oracle
        then withLocated do
            _ <- expectWordCI "INTERVAL"
            _ <- expectTok TokLParen
            _ <-
                matchAnyWordCI ["NUMTODSINTERVAL", "NUMTOYMINTERVAL"]
                    >>= maybe (unexpectedHere "expected interval constructor") pure
            _ <- expectTok TokLParen
            quantity <-
                peekTok >>= \case
                    Just (L sp (TokLiteral LitNumber raw)) -> advanceTok $> L sp (ExprLiteral (Literal LitNumber raw))
                    _ -> unexpectedHere "expected numeric interval quantity"
            _ <- expectTok TokComma
            unit <-
                peekTok >>= \case
                    Just (L sp (TokLiteral LitString raw)) -> advanceTok $> L sp raw
                    _ -> unexpectedHere "expected string interval unit"
            _ <- expectTok TokRParen
            _ <- expectTok TokRParen
            pure (ExprInterval quantity (IntervalUnit unit))
        else do
            expr <- parseExpr
            case locValue expr of
                ExprInterval {} -> do
                    _ <- matchWordCI "AUTO"
                    pure expr
                _ -> unexpectedHere "expected time interval"

parseMySQLPartitionSpec :: P (Located PartitionBy, Maybe OpaqueBody, Maybe (Located Expr))
parseMySQLPartitionSpec = do
    L partSpan (partBy, rangeColumns) <- withLocated do
        _ <- expectWordCI "PARTITION"
        _ <- expectWordCI "BY"
        _ <- matchWordCI "LINEAR"
        (stratTok, stratRaw) <-
            matchAnyWordCI ["HASH", "KEY", "RANGE", "LIST"]
                >>= maybe (unexpectedHere "expected HASH, KEY, RANGE, or LIST after PARTITION BY") pure
        columns <- isJust <$> matchWordCI "COLUMNS"
        _ <- whenWord "ALGORITHM" (expectTok TokEq *> parseExpr)
        exprs <- parseOptParenList parseExpr
        pure (PartitionBy (L (locSpan stratTok) stratRaw) exprs, asciiEqCI "RANGE" stratRaw && columns)
    intervalStart <- wordIsCurrent "INTERVAL"
    interval <-
        if intervalStart
            then do
                unless rangeColumns (unexpectedHere "INTERVAL requires RANGE COLUMNS partitioning")
                sp <- currentSpan
                _ <- requireSupport (tblAutoRangePartitions . gramTable) sp "RANGE COLUMNS INTERVAL"
                Just <$> parseRangePartitionInterval
            else pure Nothing
    hasTail <-
        (||)
            <$> ((||) <$> wordIsCurrent "PARTITIONS" <*> wordIsCurrent "SUBPARTITION")
            <*> ((== Just TokLParen) <$> peekToken)
    mSpec <-
        if hasTail
            then do
                start <- currentSpan
                _ <- whenWord "PARTITIONS" parseExpr
                _ <- whenWord "SUBPARTITION" do
                    _ <- expectWordCI "BY"
                    _ <- matchWordCI "LINEAR"
                    _ <-
                        matchAnyWordCI ["HASH", "KEY"]
                            >>= maybe (unexpectedHere "expected HASH or KEY after SUBPARTITION BY") pure
                    _ <- whenWord "ALGORITHM" (expectTok TokEq *> parseExpr)
                    _ <- parseOptParenList parseExpr
                    void (whenWord "SUBPARTITIONS" parseExpr)
                _ <- whenTok TokLParen consumeBalancedAfterLParen
                end <- lastConsumedEnd
                let sp = ByteSpan (spanStart start) (max (spanStart start) end)
                pure (if spanIsEmpty sp then Nothing else Just (OpaqueBody sp OpaquePartitionSpec))
            else pure Nothing
    pure (L partSpan partBy, mSpec, interval)
    where
        consumeBalancedAfterLParen = go (1 :: Int)
            where
                go !depth
                    | depth <= 0 = pure ()
                    | otherwise =
                        peekTok >>= \case
                            Nothing -> unexpectedHere "unclosed '(' in partition specification"
                            Just (L _ TokLParen) -> advanceTok *> go (depth + 1)
                            Just (L _ TokRParen) -> advanceTok *> go (depth - 1)
                            Just _ -> advanceTok *> go depth

-- | ClickHouse inline @INDEX name expr TYPE type(...) [GRANULARITY n]@.
parseSkippingIndex :: P (Located SkippingIndex)
parseSkippingIndex = withLocated do
    tok <- expectWordCI "INDEX"
    _ <- requireSupport (tblInlineSkippingIndex . gramTable) (locSpan tok) "inline data-skipping index"
    namePart <- parseNamePart
    expr <- parseExpr
    _ <- expectWordCI "TYPE"
    typeName <- parseTypeName
    granularity <- whenWord "GRANULARITY" parseExpr
    pure (SkippingIndex namePart expr typeName granularity)

-- | ClickHouse @PROJECTION name (query)@ element.
parseProjectionDef :: P (Located ProjectionDef)
parseProjectionDef = withLocated do
    tok <- expectWordCI "PROJECTION"
    _ <- requireSupport (tblInlineProjection . gramTable) (locSpan tok) "PROJECTION"
    namePart <- parseNamePart
    ProjectionDef namePart <$> inParens parseQuery

startsTableConstraint :: ByteString -> Bool
startsTableConstraint =
    wordIn ["CONSTRAINT", "PRIMARY", "UNIQUE", "FOREIGN", "CHECK", "KEY", "INDEX", "FULLTEXT", "LIKE"]

parseColumnConflict :: P (Maybe (Located ColumnConflictAction))
parseColumnConflict = do
    starts <- (&&) <$> wordIsCurrent "ON" <*> wordIsAt 1 "CONFLICT"
    if starts
        then do
            expectWordsCI ["ON", "CONFLICT"]
            Just
                <$> withLocated
                    ( evalContT do
                        onWord "ROLLBACK" (pure ColumnConflictRollback)
                        onWord "ABORT" (pure ColumnConflictAbort)
                        onWord "FAIL" (pure ColumnConflictFail)
                        onWord "IGNORE" (pure ColumnConflictIgnore)
                        onWord "REPLACE" (pure ColumnConflictReplace)
                        lift (unexpectedHere "expected a conflict resolution action")
                    )
        else pure Nothing

-- | Parse PRIMARY KEY, UNIQUE, FOREIGN KEY, CHECK, KEY/INDEX, FULLTEXT, or LIKE.
parseTableConstraint :: P (Located TableConstraint)
parseTableConstraint = snd <$> parseTableConstraintWith False

-- | The ALTER-only guard is part of the located declaration, not CREATE syntax.
parseAlterTableConstraint :: P (Bool, Located TableConstraint)
parseAlterTableConstraint = parseTableConstraintWith True

parseTableConstraintWith :: Bool -> P (Bool, Located TableConstraint)
parseTableConstraintWith alter = do
    L sp (conditional, constraint) <- withLocated do
        introduced <- whenWord "CONSTRAINT" $ do
            conditional <-
                if alter
                    then and <$> sequence [wordIsCurrent "IF", wordIsAt 1 "NOT", wordIsAt 2 "EXISTS"]
                    else pure False
            when conditional $ do
                tok <- expectWordCI "IF"
                _ <-
                    requireSupport (alterTableCheckIfNotExists . gramAlter) (locSpan tok) "ADD CONSTRAINT IF NOT EXISTS"
                _ <- expectWordsCI ["NOT", "EXISTS"]
                pure ()
            mw <- currentWord
            name <-
                if maybe False (isTableConstraintKeyword . snd) mw
                    then pure Nothing
                    else Just <$> parseNamePart
            when (conditional && isNothing name) (unexpectedHere "expected constraint name after IF NOT EXISTS")
            pure (conditional, name)
        let (conditional, cName) = fromMaybe (False, Nothing) introduced
        constraint <- parseTableConstraintBody cName
        when conditional $ case constraint of
            TableConstraintCheck {} -> pure ()
            _ -> unexpectedHere "IF NOT EXISTS is modeled only for ADD CHECK"
        pure (conditional, constraint)
    pure (conditional, L sp constraint)

parseTableConstraintBody :: Maybe (Located NamePart) -> P TableConstraint
parseTableConstraintBody cName = do
    let parseIndexName = do
            using <- wordIsCurrent "USING"
            if using then pure Nothing else parseOptionalConstraintName
        parseMethod = whenWordTok "USING" \tok -> do
            _ <- requireSupport (tblInlineIndexMethod . gramTable) (locSpan tok) "index method"
            parseNamePart
        parseKey :: P a -> (ConstraintIndexOptions -> a -> TableConstraint) -> P TableConstraint
        parseKey parseKeys ctor = do
            indexName <- parseIndexName
            method <- parseMethod
            keys <- parseKeys
            trailingMethod <- parseMethod
            when (isJust method && isJust trailingMethod) (unexpectedHere "duplicate index method")
            pure (ctor (ConstraintIndexOptions cName indexName (method <|> trailingMethod)) keys)
        parseUsingIndex isPrimary = do
            usingTok <- expectWordCI "USING"
            _ <-
                requireSupport
                    (tblInlineConstraintUsingIndex . gramTable)
                    (locSpan usingTok)
                    "USING INDEX constraint"
            _ <- expectWordCI "INDEX"
            idxName <- parseNamePart
            _ <- whenWord "NOT" (expectWordCI "DEFERRABLE")
            _ <- matchWordCI "DEFERRABLE"
            _ <- whenWord "INITIALLY" (matchAnyWordCI ["DEFERRED", "IMMEDIATE"])
            pure (TableConstraintUsingIndex cName isPrimary idxName)
    evalContT do
        onWord "PRIMARY" do
            _ <- expectWordCI "KEY"
            isUsingIndex <- (&&) <$> wordIsCurrent "USING" <*> wordIsAt 1 "INDEX"
            if isUsingIndex
                then parseUsingIndex True
                else parseKey parseTableKeyColumns TableConstraintPrimaryKey
        onWord "UNIQUE" do
            isUsingIndex <- (&&) <$> wordIsCurrent "USING" <*> wordIsAt 1 "INDEX"
            if isUsingIndex
                then parseUsingIndex False
                else matchAnyWordCI ["KEY", "INDEX"] *> parseKey parseTableKeyColumns TableConstraintUnique
        onWord "FOREIGN" do
            _ <- expectWordCI "KEY"
            indexName <- parseIndexName
            cols <- parseForeignKeyColumns
            ref <- parseForeignKeyRef
            validateForeignKeyKind cols (locValue ref)
            pure (TableConstraintForeignKey (ConstraintIndexOptions cName indexName Nothing) cols ref)
        onWord "CHECK" do
            requiresParens <- asksGrammar (tblTableCheckRequiresParens . gramTable)
            TableConstraintCheck cName <$> if requiresParens then inParens parseExpr else parseExpr
        onWords ["KEY", "INDEX"] \_ _ -> parseKey parseConstraintKeyList TableConstraintIndex
        onWordTok "FULLTEXT" \tok -> do
            _ <- requireSupport (tblInlineFulltextIndex . gramTable) (locSpan tok) "FULLTEXT index"
            _ <- matchAnyWordCI ["KEY", "INDEX"]
            parseKey parseConstraintKeyList TableConstraintIndex
        onWord "LIKE" (TableConstraintLike <$> parseName <*> parseTableLikeOptions)
        lift (unexpectedHere "expected a table constraint")

isTableConstraintKeyword :: ByteString -> Bool
isTableConstraintKeyword =
    wordIn ["PRIMARY", "UNIQUE", "FOREIGN", "CHECK", "KEY", "INDEX", "FULLTEXT", "LIKE"]

parseTableLikeOptions :: P [Located TableLikeOption]
parseTableLikeOptions = go []
    where
        go acc =
            matchAnyWordCI ["INCLUDING", "EXCLUDING"] >>= \case
                Nothing -> pure (reverse acc)
                Just (_, directive) -> do
                    optionTok <- advanceTok
                    let optionName = L (locSpan optionTok) (asciiUpperBS (tokenRaw optionTok))
                    go (L (locSpan optionTok) (TableLikeOption (asciiEqCI "INCLUDING" directive) optionName) : acc)

{- | Context controls for optional clauses in a column definition.
'cdoAllowPosition' permits column placement syntax; 'cdoAllowReferences'
permits inline @REFERENCES@ clauses.
-}
data ColumnDefOpts = ColumnDefOpts
    { cdoAllowPosition :: !Bool
    , cdoAllowReferences :: !Bool
    }

-- | Parse one column definition in the default CREATE TABLE context.
parseColumnDef :: P (Located ColumnDef)
parseColumnDef = parseColumnDefWith (ColumnDefOpts False True)

-- | Parse a column definition with caller-selected clause permissions.
parseColumnDefWith :: ColumnDefOpts -> P (Located ColumnDef)
parseColumnDefWith opts = withLocated do
    namePart <- parseNamePart
    mt <- peekTok
    startsType <- tokenStartsTypeP mt
    mType <- if startsType then Just <$> parseTypeName else pure Nothing
    constraints <- parseColumnConstraints opts []
    allowColSettings <- allowSupport (tblColumnSettings . gramTable)
    settings <-
        if allowColSettings
            then fromMaybe [] <$> whenWord "SETTINGS" (parseCommaSeparated parseSettingItem)
            else pure []
    pure (ColumnDef namePart mType constraints settings)

tokenStartsTypeP :: Maybe SpannedToken -> P Bool
tokenStartsTypeP (Just (L _ (TokWord wt))) =
    case unquotedWord wt of
        Nothing -> pure True
        Just uw -> do
            let raw = wordRaw uw
            if wordIn columnConstraintStarters raw
                then pure False
                else do
                    allowCH <- allowSupport (tblClickHouseColumnClauses . gramTable)
                    pure (not (allowCH && wordIn ["MATERIALIZED", "ALIAS", "CODEC", "TTL"] raw))
tokenStartsTypeP _ = pure False

columnConstraintStarters :: [ByteString]
columnConstraintStarters =
    [ "CONSTRAINT"
    , "PRIMARY"
    , "NOT"
    , "NULL"
    , "UNIQUE"
    , "CHECK"
    , "DEFAULT"
    , "REFERENCES"
    , "COLLATE"
    , "GENERATED"
    , "AUTOINCREMENT"
    , "AUTO_INCREMENT"
    , "ON"
    , "COMMENT"
    , "AS"
    ]

parseColumnConstraints ::
    ColumnDefOpts -> [Located ColumnConstraint] -> P [Located ColumnConstraint]
parseColumnConstraints opts acc =
    peekTok >>= \case
        Nothing -> pure (reverse acc)
        Just (L _ TokComma) -> pure (reverse acc)
        Just (L _ TokRParen) -> pure (reverse acc)
        Just (L _ (TokWord wt))
            | cdoAllowPosition opts
            , Just uw <- unquotedWord wt
            , wordIn ["FIRST", "AFTER"] (wordRaw uw) ->
                pure (reverse acc)
            | Just uw <- unquotedWord wt
            , asciiEqCI "SETTINGS" (wordRaw uw) -> do
                allowColSettings <- allowSupport (tblColumnSettings . gramTable)
                if allowColSettings
                    then pure (reverse acc)
                    else unexpectedHere "expected a column constraint, ',' or ')'"
            | Just uw <- unquotedWord wt
            , asciiEqCI "EPHEMERAL" (wordRaw uw) -> do
                allowColEphemeral <- allowSupport (tblColumnEphemeral . gramTable)
                if allowColEphemeral
                    then do
                        constraint <- parseColumnConstraint (cdoAllowReferences opts)
                        parseColumnConstraints opts (constraint : acc)
                    else unexpectedHere "expected a column constraint, ',' or ')'"
            | Just uw <- unquotedWord wt
            , wordIn ["MATERIALIZED", "ALIAS", "CODEC", "TTL"] (wordRaw uw) -> do
                allowCH <- allowSupport (tblClickHouseColumnClauses . gramTable)
                if allowCH
                    then do
                        constraint <- parseColumnConstraint (cdoAllowReferences opts)
                        parseColumnConstraints opts (constraint : acc)
                    else unexpectedHere "expected a column constraint, ',' or ')'"
            | Just uw <- unquotedWord wt
            , wordIn (columnConstraintStarters ++ ["CHARACTER", "BINARY", "KEY"]) (wordRaw uw) -> do
                constraint <- parseColumnConstraint (cdoAllowReferences opts)
                parseColumnConstraints opts (constraint : acc)
        _ -> unexpectedHere "expected a column constraint, ',' or ')'"

parseColumnConstraint :: Bool -> P (Located ColumnConstraint)
parseColumnConstraint allowReferences = do
    start <- currentSpan
    locatedSpanning start =<< evalContT do
        onWordTok "CONSTRAINT" \tok -> do
            requireStandardColumnConstraint tok "named column constraint"
            namePart <- parseNamePart
            ColumnConstraintNamed namePart . locValue <$> parseColumnConstraint allowReferences
        onWord "NOT" do
            matchWordCI "NULL"
                >>= maybe
                    (throwParse ParseUnsupported start "only NOT NULL column constraints are supported")
                    (const (withConflict ColumnConstraintNotNull))
        onWord "NULL" (withConflict ColumnConstraintNull)
        onWordTok "DEFAULT" \tok -> do
            expr <- parseExpr
            defaultPolicy <- asksGrammar (tblColumnDefaultPolicy . gramTable)
            case defaultPolicy of
                DefaultExprAny -> pure ()
                DefaultExprMySQLValid ->
                    unless (isValidMySQLDefaultExpr (locValue expr)) $
                        throwParse
                            ParseUnsupported
                            (locSpan tok)
                            "MySQL DEFAULT requires a literal, CURRENT_TIMESTAMP, or parenthesized expression"
                DefaultExprSqliteLiteralOrParen ->
                    unless (isValidSqliteDefaultExpr (locValue expr)) $
                        throwParse
                            ParseUnsupported
                            (locSpan tok)
                            "SQLite DEFAULT requires a literal, signed number, bare identifier, or parenthesized expression"
            pure (ColumnConstraintDefault expr)
        onWord "PRIMARY" do
            _ <- expectWordCI "KEY"
            ac <- currentHeadWord
            when (maybe False (wordIn ["ASC", "DESC"]) ac) $ do
                sp <- currentSpan
                void (requireSupport (tblColumnSortedPrimaryKey . gramTable) sp "sorted column PRIMARY KEY")
            direction <- parseSortDirection
            withConflict (ColumnConstraintPrimaryKey direction)
        onWordTok "UNIQUE" \tok -> do
            requireStandardColumnConstraint tok "column UNIQUE constraint"
            matchWordCI "KEY" *> withConflict ColumnConstraintUnique
        onWordTok "CHECK" \tok -> do
            requireStandardColumnConstraint tok "column CHECK constraint"
            ColumnConstraintCheck <$> inParens parseExpr
        onWordTok "REFERENCES" \tok -> do
            requireStandardColumnConstraint tok "column REFERENCES constraint"
            unless allowReferences $
                throwParse
                    ParseUnsupported
                    (locSpan tok)
                    "ALTER TABLE MODIFY/CHANGE COLUMN does not support inline REFERENCES"
            ref <- parseForeignKeyRefAfter
            validateForeignKeyKind (EqualityColumns []) ref
            ColumnConstraintReferences <$> locatedSpanning (locSpan tok) ref
        onWord "COLLATE" (ColumnConstraintCollate <$> parseNameOrLiteralRaw)
        onWordTok "KEY" \tok ->
            requireSupport (tblColumnKeyAttr . gramTable) (locSpan tok) "column KEY attribute"
                $> ColumnConstraintKey
        onWord "BINARY" (pure ColumnConstraintBinary)
        onWords ["AUTO_INCREMENT", "AUTOINCREMENT"] \tok _ -> do
            requireStandardColumnConstraint tok "AUTO_INCREMENT"
            pure ColumnConstraintAutoIncrement
        onWordTok "GENERATED" \tok -> do
            requireStandardColumnConstraint tok "GENERATED column"
            isAlways <- evalContT do
                onWord "ALWAYS" (pure True)
                onWord "BY" (expectWordCI "DEFAULT" $> False)
                lift (unexpectedHere "expected ALWAYS or BY DEFAULT after GENERATED")
            _ <- expectWordCI "AS"
            evalContT do
                onWordTok "IDENTITY" \idTok -> do
                    _ <-
                        requireSupport (tblColumnGeneratedIdentity . gramTable) (locSpan idTok) "GENERATED ... AS IDENTITY"
                    opts <- whenTok TokLParen (parseTableOptionList [] <* expectTok TokRParen)
                    pure (ColumnConstraintIdentity isAlways (maybe [] reverse opts))
                onWordTok "ROW" \rowTok -> do
                    _ <-
                        requireSupport
                            (tblGeneratedRowStartEnd . gramTable)
                            (locSpan rowTok)
                            "GENERATED ALWAYS AS ROW START/END"
                    unless isAlways $
                        unexpectedHere "GENERATED BY DEFAULT does not support ROW START/END"
                    (_, kw) <-
                        matchAnyWordCI ["START", "END"]
                            >>= maybe (unexpectedHere "expected START or END after ROW") pure
                    pure (ColumnConstraintGeneratedRow (asciiEqCI "START" kw))
                lift do
                    unless isAlways $
                        unexpectedHere "GENERATED BY DEFAULT requires AS IDENTITY"
                    parseGeneratedBody
        onWord "AS" parseGeneratedBody
        onWordTok "ON" \tok -> do
            _ <- requireSupport (tblColumnOnUpdate . gramTable) (locSpan tok) "column ON UPDATE"
            expectWordCI "UPDATE" *> (ColumnConstraintOnUpdate <$> parseExpr)
        onWord "COMMENT" (ColumnConstraintComment <$> parseExpr)
        onWord "CHARACTER" (expectWordCI "SET" *> (ColumnConstraintCharacterSet <$> parseNameOrLiteralRaw))
        onWordTok "EPHEMERAL" \tok -> do
            _ <- requireSupport (tblColumnEphemeral . gramTable) (locSpan tok) "EPHEMERAL column"
            hasExpr <-
                peekTok >>= \case
                    Nothing -> pure False
                    Just (L _ TokComma) -> pure False
                    Just (L _ TokRParen) -> pure False
                    Just (L _ (TokWord wt))
                        | Just uw <- unquotedWord wt
                        , wordIn
                            ( columnConstraintStarters
                                ++ ["SETTINGS", "CODEC", "TTL", "EPHEMERAL", "MATERIALIZED", "ALIAS", "CHARACTER", "BINARY", "KEY"]
                            )
                            (wordRaw uw) ->
                            pure False
                    _ -> pure True
            ColumnConstraintEphemeral <$> if hasExpr then Just <$> parseExpr else pure Nothing
        onWordTok "MATERIALIZED" \tok -> do
            _ <- requireSupport (tblClickHouseColumnClauses . gramTable) (locSpan tok) "MATERIALIZED column"
            ColumnConstraintMaterialized <$> parseExpr
        onWordTok "ALIAS" \tok -> do
            _ <- requireSupport (tblClickHouseColumnClauses . gramTable) (locSpan tok) "ALIAS column"
            ColumnConstraintAlias <$> parseExpr
        onWordTok "CODEC" \tok -> do
            _ <- requireSupport (tblClickHouseColumnClauses . gramTable) (locSpan tok) "CODEC column clause"
            lp <- expectTok TokLParen
            mClose <- peekToken
            when (mClose == Just TokRParen) $
                unexpectedHere "expected codec specification inside CODEC(...)"
            consumeCodecParens 1
            end <- lastConsumedEnd
            pure (ColumnConstraintCodec (OpaqueBody (ByteSpan (spanStart (locSpan lp)) end) OpaqueCodecArgs))
        onWordTok "TTL" \tok -> do
            _ <- requireSupport (tblClickHouseColumnClauses . gramTable) (locSpan tok) "column TTL"
            ColumnConstraintTtl <$> parseExpr
        lift (unexpectedHere "expected a column constraint")
    where
        consumeCodecParens :: Int -> P ()
        consumeCodecParens !depth
            | depth <= 0 = pure ()
            | otherwise =
                peekTok >>= \case
                    Nothing -> unexpectedHere "unclosed '(' in CODEC(...)"
                    Just (L _ TokLParen) -> advanceTok *> consumeCodecParens (depth + 1)
                    Just (L _ TokRParen) -> advanceTok *> consumeCodecParens (depth - 1)
                    Just _ -> advanceTok *> consumeCodecParens depth
        requireStandardColumnConstraint tok what =
            void (requireSupport (tblColumnConstraintNamed . gramTable) (locSpan tok) what)
        withConflict constraint = do
            allowed <- allowSupport (tblColumnOnConflict . gramTable)
            policy <- if allowed then parseColumnConflict else pure Nothing
            pure (maybe constraint (ColumnConstraintOnConflict constraint) policy)
        parseGeneratedBody = flip ColumnConstraintGenerated <$> inParens parseExpr <*> parseGeneratedStorage
        isValidMySQLDefaultExpr = \case
            ExprLiteral _ -> True
            ExprNull -> True
            ExprBoolean _ -> True
            ExprParen _ -> True
            ExprTypedString {} -> True
            ExprInterval (L _ inner) _ -> isValidMySQLDefaultExpr inner
            ExprCharsetString {} -> True
            ExprUnary op (L _ inner)
                | op `elem` [UnaryPositive, UnaryNegate] ->
                    case inner of
                        ExprLiteral _ -> True
                        _ -> False
            ExprColumn (L _ (Name [L _ (NamePart raw False)])) ->
                wordIn
                    ["CURRENT_TIMESTAMP", "NOW", "LOCALTIME", "LOCALTIMESTAMP", "UTC_TIMESTAMP", "UTC_DATE", "UTC_TIME"]
                    raw
            ExprCall (L _ fn) -> case locValue (functionName fn) of
                Name [L _ (NamePart raw False)]
                    | wordIn
                        ["CURRENT_TIMESTAMP", "NOW", "LOCALTIME", "LOCALTIMESTAMP", "UTC_TIMESTAMP", "UTC_DATE", "UTC_TIME"]
                        raw ->
                        null (functionParamArgs fn)
                            && isNothing (functionSeparator fn)
                            && isNothing (functionLimit fn)
                            && null (functionWithinGroup fn)
                            && isNothing (functionFilter fn)
                            && isNothing (functionOver fn)
                            && length (functionArgs fn) <= 1
                _ -> False
            _ -> False
        isValidSqliteDefaultExpr = \case
            ExprLiteral _ -> True
            ExprNull -> True
            ExprBoolean _ -> True
            ExprParen _ -> True
            ExprUnary op (L _ inner)
                | op `elem` [UnaryPositive, UnaryNegate] ->
                    case inner of
                        ExprLiteral (Literal LitNumber _) -> True
                        _ -> False
            ExprColumn (L _ (Name [_])) -> True
            _ -> False

parseNameOrLiteralRaw :: P (Located ByteString)
parseNameOrLiteralRaw =
    peekTok >>= \case
        Just (L sp (TokWord wt)) -> advanceTok $> L sp (wordRaw wt)
        Just (L sp (TokLiteral _ raw)) -> advanceTok $> L sp raw
        _ -> unexpectedHere "expected a name or string value"

parseGeneratedStorage :: P GeneratedColumnStorage
parseGeneratedStorage = evalContT do
    onWord "STORED" (pure GeneratedStorageStored)
    onWord "VIRTUAL" (pure GeneratedStorageVirtual)
    pure GeneratedStorageOmitted

-- PERIOD is contextual: a column named PERIOD followed by comma/close
-- remains an ordinary identifier. A marker is only valid before the final
-- name of a key with at least one equality member.
parseForeignKeyColumns :: P (KeyColumns (Located NamePart))
parseForeignKeyColumns = do
    members <- parseParenList $ do
        following <- peekTokAt 1
        period <- case following of
            Just (L _ (TokWord _)) -> whenWordTok "PERIOD" $ \tok ->
                requireSupport (tblTemporalKeys . gramTable) (locSpan tok) "temporal foreign key"
            _ -> pure Nothing
        column <- parseNamePart
        pure (column, isJust period)
    case reverse members of
        (period, True) : prefix
            | not (null prefix)
            , not (any snd prefix) ->
                pure (TemporalColumns (map fst (reverse prefix)) period)
        _
            | any snd members ->
                unexpectedHere "PERIOD requires a final column after at least one equality column"
        _ -> pure (EqualityColumns (map fst members))

validateForeignKeyKind :: KeyColumns a -> ForeignKeyRef -> P ()
validateForeignKeyKind child ref = do
    when (any ((/= temporalKey child) . temporalKey) (foreignKeyRefKey ref)) $
        unexpectedHere "PERIOD must mark both sides of an explicit temporal foreign key"
    when (temporalKey child && any unsupported [foreignKeyOnDelete ref, foreignKeyOnUpdate ref]) $
        unexpectedHere "temporal foreign keys support only ON DELETE/UPDATE NO ACTION"
    where
        unsupported = maybe False ((/= ForeignKeyNoAction) . foreignKeyActionKind . locValue)

parseForeignKeyRef :: P (Located ForeignKeyRef)
parseForeignKeyRef = withLocated (expectWordCI "REFERENCES" *> parseForeignKeyRefAfter)

parseForeignKeyRefAfter :: P ForeignKeyRef
parseForeignKeyRefAfter = do
    table <- parseName
    when (length (nameParts (locValue table)) > 1) $
        void
            ( requireSupport
                (tblForeignKeyAllowSchemaQual . gramTable)
                (locSpan table)
                "schema-qualified REFERENCES table"
            )
    next <- peekToken
    columns <- if next == Just TokLParen then Just <$> parseForeignKeyColumns else pure Nothing
    go (ForeignKeyRef table columns Nothing Nothing Nothing Nothing Nothing)
    where
        go ref = evalContT do
            onWord "ON" $ evalContT do
                onWord "DELETE" do
                    action <- parseForeignKeyAction
                    go ref {foreignKeyOnDelete = Just action}
                lift do
                    _ <- expectWordCI "UPDATE"
                    action <- parseForeignKeyAction
                    go ref {foreignKeyOnUpdate = Just action}
            onWord "MATCH" do
                method <- parseNamePart
                go ref {foreignKeyMatch = Just method}
            onWordTok "DEFERRABLE" \tok -> parseDeferrability tok True ref
            nextNot <- lift (wordIsAt 1 "DEFERRABLE")
            when nextNot $
                onWordTok "NOT" \tok -> expectWordCI "DEFERRABLE" *> parseDeferrability tok False ref
            onWordTok "INITIALLY" \tok -> do
                _ <- requireSupport (tblForeignKeyTiming . gramTable) (locSpan tok) "foreign key timing"
                timing <- evalContT do
                    onWord "DEFERRED" (pure ForeignKeyInitiallyDeferred)
                    lift (expectWordCI "IMMEDIATE" $> ForeignKeyInitiallyImmediate)
                go ref {foreignKeyInitially = Just timing}
            pure ref

        parseDeferrability tok deferrable ref = do
            _ <- requireSupport (tblForeignKeyDeferrable . gramTable) (locSpan tok) "foreign key deferrability"
            go ref {foreignKeyDeferrable = Just deferrable}

parseForeignKeyAction :: P (Located ForeignKeyAction)
parseForeignKeyAction = withLocated $ evalContT do
    onWordTok "CASCADE" \tok -> rejectForbidden tok "CASCADE" $> ForeignKeyAction ForeignKeyCascade
    onWord "RESTRICT" (pure (ForeignKeyAction ForeignKeyRestrict))
    onWord "NO" (expectWordCI "ACTION" $> ForeignKeyAction ForeignKeyNoAction)
    onWordTok "SET" \tok -> do
        mNull <- matchWordCI "NULL"
        case mNull of
            Just _ -> rejectForbidden tok "SET NULL" $> ForeignKeyAction ForeignKeySetNull
            Nothing ->
                expectWordCI "DEFAULT" *> rejectForbidden tok "SET DEFAULT" $> ForeignKeyAction ForeignKeySetDefault
    lift (unexpectedHere "expected a foreign key action")
    where
        rejectForbidden tok action = do
            forbidden <- asksGrammar (tblForeignKeyForbiddenActions . gramTable)
            when
                (Set.member (asciiUpperBS action) forbidden)
                (unexpectedUnsupported tok ("FOREIGN KEY ... " <> decodeBS action <> " is not supported"))

-- | Parse PostgreSQL @WITH [NO] DATA@, returning 'Nothing' when absent.
parseOptionalWithData :: P (Maybe Bool)
parseOptionalWithData =
    whenWordTok "WITH" \tok -> do
        _ <- requireSupport (tblCtasWithData . gramTable) (locSpan tok) "WITH [NO] DATA"
        noData <- isJust <$> matchWordCI "NO"
        _ <- expectWordCI "DATA"
        pure (not noData)

-- | Parse further table options, extending the reverse-order accumulator.
parseTableOptionList :: [Located TableOption] -> P [Located TableOption]
parseTableOptionList acc =
    peekTok >>= \case
        Nothing -> pure acc
        Just (L _ TokComma) -> advanceTok *> parseTableOptionList acc
        Just (L _ (TokWord _)) -> do
            option <- parseTableOption
            parseTableOptionList (option : acc)
        _ -> pure acc

-- | Parse one @NAME [= value]@ table, sequence, or database option.
parseTableOption :: P (Located TableOption)
parseTableOption = withLocated do
    start <- currentSpan
    nameParts' <- parseTableOptionName
    validateTableOptionName start nameParts'
    value <- evalContT do
        onTok TokEq (Just <$> parseExpr)
        onTok TokLParen do
            parenStart <- currentSpan
            items <- parseOptionalCommaList parseExpr
            _ <- expectTok TokRParen
            Just <$> locatedSpanning parenStart (ExprTuple items)
        lift do
            let isNegated = case nameParts' of
                    (L _ (NamePart firstRaw _) : _) -> asciiEqCI "NO" firstRaw
                    [] -> False
                lastRaw = maybe "" (namePartRaw . locValue) (lastMaybe nameParts')
            if not isNegated && wordIn optionValueWords lastRaw
                then
                    peekTok >>= \case
                        Just (L _ (TokLiteral _ _)) -> Just <$> parseExpr
                        Just (L _ (TokWord _)) -> Just <$> parseExpr
                        Just (L _ TokMinus) -> Just <$> parseExpr
                        Just (L _ TokPlus) -> Just <$> parseExpr
                        _ -> pure Nothing
                else pure Nothing
    pure (TableOption nameParts' value)
    where
        optionValueWords =
            [ "ENGINE"
            , "INSERT_METHOD"
            , "CHARSET"
            , "COLLATE"
            , "AUTO_INCREMENT"
            , "COMMENT"
            , "ROW_FORMAT"
            , "KEY_BLOCK_SIZE"
            , "TABLESPACE"
            , "COMPRESSION"
            , "START"
            , "INCREMENT"
            , "MINVALUE"
            , "MAXVALUE"
            , "RESTART"
            , "CACHE"
            , "OWNED"
            , "DEFAULT"
            , "WITH"
            , "BY"
            , "SET"
            , "AS"
            ]

validateTableOptionName :: ByteSpan -> [Located NamePart] -> P ()
validateTableOptionName sp parts
    | anyWord "ENGINE" = do
        mode <- asksGrammar (tblOptEngineMode . tblOptions . gramTable)
        when (mode == EngineNone) $
            throwParse ParseUnsupported sp "ENGINE table option is not supported"
    | anyWord "CHARSET" || (anyWord "CHARACTER" && anyWord "SET") =
        void (requireSupport (tblOptCharset . tblOptions . gramTable) sp "CHARACTER SET table option")
    | anyWord "AUTO_INCREMENT" =
        void
            (requireSupport (tblOptAutoIncrement . tblOptions . gramTable) sp "AUTO_INCREMENT table option")
    | anyWord "SECONDARY_ENGINE" || anyWord "AUTOEXTEND_SIZE" =
        void (requireSupport (tblOptMySQLOnly . tblOptions . gramTable) sp "MySQL-only table option")
    | anyWord "ROW_FORMAT" || anyWord "KEY_BLOCK_SIZE" =
        void (requireSupport (tblOptMySQLCommon . tblOptions . gramTable) sp "MySQL table option")
    | anyWord "ORDER" || firstWord "BY" || anyWord "SAMPLE" || anyWord "TTL" =
        void
            (requireSupport (tblOptClickHouseClauses . tblOptions . gramTable) sp "ClickHouse table clause")
    | anyWord "STRICT" =
        void (requireSupport (tblOptSqliteStrict . tblOptions . gramTable) sp "STRICT table option")
    | anyWord "ROWID" =
        void (requireSupport (tblOptSqliteRowid . tblOptions . gramTable) sp "SQLite table option")
    | anyWord "INHERITS" =
        void (requireSupport (tblOptPgInherits . tblOptions . gramTable) sp "INHERITS table option")
    | map asciiUpperBS raws == ["WITH", "SYSTEM", "VERSIONING"] =
        void (requireSupport (tblPeriodFor . gramTable) sp "WITH SYSTEM VERSIONING")
    | otherwise = pure ()
    where
        raws = map (namePartRaw . locValue) parts
        anyWord = wordIn raws
        firstWord target = case raws of
            (first : _) -> asciiEqCI target first
            [] -> False

parseTableOptionName :: P [Located NamePart]
parseTableOptionName = do
    first <- parseNamePart
    let firstRaw = namePartRaw (locValue first)
    rest <-
        if asciiEqCI "DEFAULT" firstRaw
            then
                matchAnyWordCI ["CHARSET", "CHARACTER"] >>= \case
                    Just (tok, hit)
                        | asciiEqCI "CHARACTER" hit -> (toPart tok :) <$> optMatchedWord "SET"
                        | otherwise -> pure [toPart tok]
                    Nothing -> pure []
            else
                if asciiEqCI "WITH" firstRaw
                    then do
                        isSysVer <- startsSystemVersioningAt 0
                        if isSysVer
                            then do
                                sysTok <- expectWordCI "SYSTEM"
                                verTok <- expectWordCI "VERSIONING"
                                pure [toPart sysTok, toPart verTok]
                            else pure []
                    else
                        if asciiEqCI "NO" firstRaw
                            then currentWord >>= maybe (pure []) (const ((: []) <$> parseNamePart))
                            else case find (\(k, _) -> asciiEqCI k firstRaw) twoWordOptions of
                                Just (_, second) -> optMatchedWord second
                                Nothing -> pure []
    pure (first : rest)
    where
        toPart tok = L (locSpan tok) (NamePart (tokenRaw tok) False)
        optMatchedWord w = maybe [] (\tok -> [toPart tok]) <$> matchWordCI w
        twoWordOptions =
            [ ("CHARACTER", "SET")
            , ("WITHOUT", "ROWID")
            , ("START", "WITH")
            , ("INCREMENT", "BY")
            , ("OWNED", "BY")
            ]

-- | Reject PostgreSQL relation names with more than three identifier parts.
validatePgRelationName :: Located Name -> P ()
validatePgRelationName (L sp (Name parts)) = do
    mMaxParts <- asksGrammar (tblMaxRelationParts . gramTable)
    when (maybe False (length parts >) mMaxParts) $
        throwParse ParseUnsupported sp "improper qualified name (too many dotted names)"
