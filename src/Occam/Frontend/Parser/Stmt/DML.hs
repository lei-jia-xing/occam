{- | DML statement parsers (INSERT/REPLACE, UPDATE, DELETE, MERGE, USE).

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L12239,#L12427,#L12497,#L12573): https://www.postgresql.org/docs/18/dml.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L13064,#L13389,#L13445): https://dev.mysql.com/doc/refman/8.4/en/sql-data-manipulation-statements.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L13194): https://mariadb.com/kb/en/data-manipulation/
- SQLite 3.53 (version-3.53.3, src/parse.y#L1114): https://www.sqlite.org/lang_insert.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221): https://duckdb.org/docs/1.5/sql/statements/insert
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserInsertQuery.cpp#L48,#L181,#L203): https://clickhouse.com/docs/sql-reference/statements/insert-into
-}
module Occam.Frontend.Parser.Stmt.DML (
    parseInsertFrom,
    parseUpdateFrom,
    parseDeleteFrom,
    parseMergeFrom,
    parseAssignmentList,
    parseUse,
) where

import Control.Monad (forM_, guard, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isDigit)
import Data.Functor (void, ($>))
import Data.HashSet qualified as HashSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, maybeToList)
import Occam.Frontend.AST.DML
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.AST.Statement (Statement (..))
import Occam.Frontend.Context (unquoteNamePart)
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query
import Occam.Frontend.Span (ByteSpan, Located (..), spanIsEmpty)
import Occam.Parser.Dialect (CaseFolding (FoldAsciiLower), applyCaseFolding)
import Occam.Parser.Grammar (
    AssignmentTargetStyle (..),
    DmlGrammar (..),
    DmlLimitStyle (..),
    GrammarProfile (..),
    InsertModifierStyle (..),
    QueryGrammar (..),
    UpdateDeleteStyle (..),
    ValuesRowStyle (..),
 )

-- Parse before optional INTO, or INSERT IGNORE t would bind IGNORE
-- as the table and t as its alias. Keep DELAYED outside this synchronous path.
parseMySQLInsertModifiers ::
    Bool -> P (Maybe (Located InsertPriority), Maybe (Located InsertModifier))
parseMySQLInsertModifiers isReplace = do
    priority <- evalContT do
        onWordTok "LOW_PRIORITY" \tok -> pure (Just (L (locSpan tok) InsertLowPriority))
        unless isReplace $
            onWordTok "HIGH_PRIORITY" \tok -> pure (Just (L (locSpan tok) InsertHighPriority))
        onWordTok "DELAYED" \tok -> throwParse ParseUnsupported (locSpan tok) "DELAYED write"
        lift (pure Nothing)
    ignore <-
        if isReplace then pure Nothing else whenWordTok "IGNORE" \tok -> pure (L (locSpan tok) InsertIgnore)
    next <- currentHeadWord
    when (maybe False (wordIn ["LOW_PRIORITY", "HIGH_PRIORITY", "DELAYED", "IGNORE", "OR"]) next) $
        unexpectedHere "unexpected INSERT or REPLACE modifier"
    pure (priority, ignore)

parseInsertOr :: InsertModifierStyle -> P (Maybe (Located InsertModifier))
parseInsertOr style = whenWordTok "OR" \orTok -> do
    when (style == NoInsertModifier) $
        throwParse ParseUnsupported (locSpan orTok) "INSERT OR is not supported by this dialect"
    action <- evalContT do
        onWord "IGNORE" (pure InsertOrIgnore)
        onWord "REPLACE" (pure InsertOrReplace)
        when (style == DuckDBInsertOr) $
            lift (unexpectedHere "expected IGNORE or REPLACE after INSERT OR")
        onWord "ROLLBACK" (pure InsertOrRollback)
        onWord "ABORT" (pure InsertOrAbort)
        onWord "FAIL" (pure InsertOrFail)
        lift (unexpectedHere "expected ABORT, FAIL, IGNORE, REPLACE, or ROLLBACK after INSERT OR")
    locatedSpanning (locSpan orTok) action

-- | Parse INSERT or REPLACE after the optional WITH clause, using @start@ for its full span.
parseInsertFrom :: Bool -> ByteSpan -> Maybe (Located WithClause) -> P (Located InsertStmt)
parseInsertFrom isReplace start mWith = do
    style <- asksGrammar (dmlInsertModifierStyle . gramDml)
    _ <- expectWordCI (if isReplace then "REPLACE" else "INSERT")
    (priority, modifier) <- case style of
        MySQLInsertModifiers -> parseMySQLInsertModifiers isReplace
        _ | isReplace -> pure (Nothing, Nothing)
        _ -> (,) Nothing <$> parseInsertOr style
    requiresInto <- asksGrammar (dmlInsertRequireInto . gramDml)
    if requiresInto then void (expectWordCI "INTO") else void (matchWordCI "INTO")
    table <- parseName
    partitions <-
        fromMaybe [] <$> whenWordTok "PARTITION" \pTok -> do
            _ <- requireSupport (dmlInsertPartition . gramDml) (locSpan pTok) "INSERT ... PARTITION"
            parseParenList parseNamePart
    columnOrderEnabled <- allowSupport (dmlInsertColumnOrder . gramDml)
    overrideEnabled <- allowSupport (dmlInsertOverriding . gramDml)
    singularValueEnabled <- allowSupport (dmlInsertSingularValue . gramDml)
    nextWord <- fmap asciiUpperBS <$> currentHeadWord
    let startsOption = case nextWord of
            Just "BY" -> columnOrderEnabled
            Just "OVERRIDING" -> overrideEnabled
            Just "VALUE" -> singularValueEnabled
            _ -> False
    alias <- if startsOption then pure Nothing else parseOptionalAlias False
    columnOrder <-
        if columnOrderEnabled
            then whenWordTok "BY" \tok -> do
                order <- evalContT do
                    onWord "NAME" (pure InsertByName)
                    lift (expectWordCI "POSITION" $> InsertByPosition)
                locatedSpanning (locSpan tok) order
            else pure Nothing
    opening <- peekToken
    parenQuery <- if opening == Just TokLParen then queryStartsAt 1 else pure False
    emptyLists <- allowSupport (dmlInsertEmptyLists . gramDml)
    columns <-
        if parenQuery
            then pure []
            else
                if emptyLists
                    then parseOptParenList parseNamePart
                    else parseOptionalColumnNames
    overriding <- whenWordTok "OVERRIDING" \tok -> do
        _ <- requireSupport (dmlInsertOverriding . gramDml) (locSpan tok) "INSERT ... OVERRIDING"
        value <- evalContT do
            onWord "SYSTEM" (pure InsertOverrideSystem)
            lift (expectWordCI "USER" $> InsertOverrideUser)
        _ <- expectWordCI "VALUE"
        locatedSpanning (locSpan tok) value
    settings <-
        fromMaybe [] <$> whenWordTok "SETTINGS" \sTok -> do
            _ <- requireSupport (qrySettings . gramQuery) (locSpan sTok) "INSERT ... SETTINGS"
            parseCommaSeparated parseSettingItem
    source <- evalContT do
        onWordTok "DEFAULT" \tok ->
            requireSupport (dmlInsertDefaultValues . gramDml) (locSpan tok) "INSERT DEFAULT VALUES"
                *> (expectWordCI "VALUES" $> InsertDefaultValues)
        onWordTok "VALUES" \tok -> InsertValues (L (locSpan tok) InsertValuesPlural) <$> parseInsertValueRows InsertValuesPlural
        onWordTok "VALUE" \tok -> do
            _ <- requireSupport (dmlInsertSingularValue . gramDml) (locSpan tok) "INSERT ... VALUE"
            InsertValues (L (locSpan tok) InsertValueSingular) <$> parseInsertValueRows InsertValueSingular
        onWordTok "SET" \tok -> do
            _ <- requireSupport (dmlInsertSet . gramDml) (locSpan tok) "INSERT ... SET"
            when (opening == Just TokLParen && not parenQuery) $
                throwParse ParseUnexpectedToken (locSpan tok) "INSERT ... SET cannot follow a column list"
            InsertSet <$> parseAssignmentList
        onWordTok "FORMAT" \fmtTok -> do
            _ <- requireSupport (dmlInsertFormat . gramDml) (locSpan fmtTok) "INSERT ... FORMAT"
            fmtName <- parseNamePart
            body <- parseOpaqueToEnd OpaqueInsertData
            let mBody = if spanIsEmpty (opaqueBodySpan body) then Nothing else Just body
            pure (InsertFormat fmtName mBody)
        lift do
            next <- peekToken
            isQuery <- queryStartsAt 0
            if next == Just TokLParen || isQuery
                then InsertQuery <$> parseQuery
                else unexpectedHere "expected VALUES, DEFAULT VALUES, FORMAT, or a query in INSERT"
    valuesAlias <- case source of
        InsertValues {} -> parseInsertRowAlias
        InsertSet {} | not isReplace -> parseInsertRowAlias
        _ -> pure Nothing
    (onConflictClause, onDuplicateClause) <-
        fromMaybe ([], Nothing) <$> whenWordTok "ON" \tok -> evalContT do
            onWord "CONFLICT" do
                when (style == DuckDBInsertOr && isJust modifier) $
                    throwParse ParseUnexpectedToken (locSpan tok) "DuckDB INSERT OR cannot also specify ON CONFLICT"
                _ <- requireSupport (dmlOnConflict . gramDml) (locSpan tok) "ON CONFLICT"
                clause <- parseOnConflictClause (locSpan tok)
                clauses <- parseConflictTail clause
                pure (clause : clauses, Nothing)
            lift do
                _ <- expectWordCI "DUPLICATE"
                _ <- requireSupport (dmlOnDuplicateKey . gramDml) (locSpan tok) "ON DUPLICATE KEY UPDATE"
                expectWordsCI ["KEY", "UPDATE"]
                assignments <- parseAssignmentList
                pure ([], Just assignments)
    (returningAliases, returning) <- parseOptionalReturning
    locatedSpanning
        start
        InsertStmt
            { insertWith = mWith
            , insertPriority = priority
            , insertModifier = modifier
            , insertTable = table
            , insertPartitions = partitions
            , insertAlias = alias
            , insertColumns = columns
            , insertColumnOrder = columnOrder
            , insertOverride = overriding
            , insertSettings = settings
            , insertSource = source
            , insertValuesAlias = valuesAlias
            , insertOnConflict = onConflictClause
            , insertOnDuplicate = onDuplicateClause
            , insertReturningAliases = returningAliases
            , insertReturning = returning
            , insertReplace = isReplace
            }

parseInsertRowAlias :: P (Maybe (Located Alias))
parseInsertRowAlias = whenWordTok "AS" \tok -> do
    _ <- requireSupport (dmlInsertValuesRowAlias . gramDml) (locSpan tok) "INSERT ... AS row_alias"
    parseAlias True

{- | MySQL allows @VALUES ROW(...)@; MySQL-family parenthesized rows may also
be empty to request defaults without using the DEFAULT VALUES clause.
-}
parseInsertValueRows :: InsertValuesKeyword -> P [[Located Expr]]
parseInsertValueRows keyword = do
    rowStyle <- asksGrammar (dmlInsertRowStyle . gramDml)
    emptyLists <- allowSupport (dmlInsertEmptyLists . gramDml)
    parseCommaSeparated do
        isRow <- case rowStyle of
            ValuesMySQLRowKeyword | keyword == InsertValuesPlural -> wordIsCurrent "ROW"
            ValuesMySQLRowKeyword -> pure False
            ValuesParenRow -> pure False
        if isRow
            then expectWordCI "ROW" *> inParens (parseOptionalCommaList parseExpr)
            else
                if emptyLists
                    then parseOptionalParenList parseExpr
                    else parseParenList parseExpr

parseOnConflictClause :: ByteSpan -> P (Located OnConflictClause)
parseOnConflictClause start = do
    constraint <- whenWordTok "ON" \tok -> do
        _ <- requireSupport (dmlOnConflictOnConstraint . gramDml) (locSpan tok) "ON CONFLICT ON CONSTRAINT"
        expectWordCI "CONSTRAINT" *> parseNamePart
    keys <- parseOptParenNonEmptyList parseIndexKeyPart
    whereExpr <- whenWord "WHERE" parseExpr
    _ <- expectWordCI "DO"
    action <- evalContT do
        onWord "NOTHING" (pure OnConflictDoNothing)
        lift do
            expectWordsCI ["UPDATE", "SET"]
            OnConflictDoUpdate <$> parseAssignmentList <*> whenWord "WHERE" parseExpr
    locatedSpanning start (OnConflictClause constraint keys whereExpr action)

parseConflictTail :: Located OnConflictClause -> P [Located OnConflictClause]
parseConflictTail previous =
    fromMaybe [] <$> whenWordTok "ON" \tok -> do
        _ <- requireSupport (dmlMultipleOnConflict . gramDml) (locSpan tok) "multiple ON CONFLICT clauses"
        when (null (onConflictKeys (locValue previous))) $
            throwParse ParseUnexpectedToken (locSpan tok) "only the final ON CONFLICT may omit its target"
        _ <- expectWordCI "CONFLICT"
        clause <- parseOnConflictClause (locSpan tok)
        (clause :) <$> parseConflictTail clause

parseOptionalReturning :: P ([Located ReturningAlias], [Located SelectItem])
parseOptionalReturning = parseOptionalReturningFor False

parseOptionalReturningFor :: Bool -> P ([Located ReturningAlias], [Located SelectItem])
parseOptionalReturningFor isUpdate =
    fromMaybe ([], []) <$> whenWordTok "RETURNING" \tok -> do
        _ <-
            requireSupport
                ((if isUpdate then dmlUpdateReturning else dmlReturning) . gramDml)
                (locSpan tok)
                (if isUpdate then "UPDATE ... RETURNING" else "RETURNING")
        aliases <-
            fromMaybe [] <$> whenWordTok "WITH" \withTok -> do
                _ <- requireSupport (dmlReturningAliases . gramDml) (locSpan withTok) "RETURNING WITH"
                entries <- parseParenList parseReturningAlias
                when (length (filter isOld entries) > 1 || length (filter (not . isOld) entries) > 1) $
                    throwParse ParseUnexpectedToken (locSpan withTok) "duplicate OLD or NEW in RETURNING WITH"
                pure entries
        (aliases,) <$> parseCommaSeparated parseSelectItem
    where
        parseReturningAlias = withLocated do
            constructor <- evalContT do
                onWord "OLD" (pure ReturningOld)
                lift (expectWordCI "NEW" $> ReturningNew)
            constructor <$> (expectWordCI "AS" *> parseNamePart)
        isOld (L _ (ReturningOld _)) = True
        isOld _ = False

parseAssignmentList :: P [Located Assignment]
parseAssignmentList = parseCommaSeparated parseAssignment

parseAssignment :: P (Located Assignment)
parseAssignment = withLocated do
    style <- asksGrammar (dmlAssignmentTargetStyle . gramDml)
    let singleName = withLocated (Name . pure <$> parseNamePart)
        column plain = withLocated $ case style of
            AssignmentNamedColumn -> AssignName <$> plain
            AssignmentPostgreSQLPath -> parsePostgreSQLAssignmentColumn
    target <- withLocated do
        row <- (== Just TokLParen) <$> peekToken
        if row
            then do
                sp <- currentSpan
                _ <- requireSupport (dmlTupleAssignment . gramDml) sp "row assignment"
                AssignRow <$> parseParenList (column singleName)
            else AssignColumn <$> column parseName
    _ <- expectTok TokEq
    Assignment target <$> parseExpr

parsePostgreSQLAssignmentColumn :: P AssignmentColumn
parsePostgreSQLAssignmentColumn = do
    root <- parseNamePart
    let NamePart raw quoted = locValue root
    when (not quoted && HashSet.member (asciiUpperBS raw) nonColumnKeywords) $
        throwParse ParseUnexpectedToken (locSpan root) "expected a PostgreSQL target column identifier"
    path <-
        manyWhile
            (maybe False (`elem` [TokDot, TokLBracket]) <$> peekToken)
            (withLocated parseIndirection)
    pure $ case path of
        [] -> AssignName (L (locSpan root) (Name [root]))
        first : rest -> AssignPath root (first :| rest)
    where
        -- ColId excludes reserved and type/function-name keywords, unlike
        -- the ColLabel production used by field selectors after a dot.
        -- PostgreSQL REL_18_0 gram.y:16616,17083–17106.
        nonColumnKeywords =
            pgReservedKeywords
                <> HashSet.fromList
                    [ "AUTHORIZATION"
                    , "BINARY"
                    , "COLLATION"
                    , "CONCURRENTLY"
                    , "CROSS"
                    , "CURRENT_SCHEMA"
                    , "FREEZE"
                    , "FULL"
                    , "ILIKE"
                    , "INNER"
                    , "IS"
                    , "ISNULL"
                    , "JOIN"
                    , "LEFT"
                    , "LIKE"
                    , "NATURAL"
                    , "NOTNULL"
                    , "OUTER"
                    , "OVERLAPS"
                    , "RIGHT"
                    , "SIMILAR"
                    , "TABLESAMPLE"
                    , "VERBOSE"
                    ]
        parseIndirection = do
            dot <- matchTok TokDot
            case dot of
                Just _ -> AssignField <$> parseNamePart
                Nothing -> do
                    _ <- expectTok TokLBracket
                    lower <- optionalBound TokColon
                    indirection <- case lower of
                        Nothing -> expectTok TokColon *> (AssignSlice Nothing <$> optionalBound TokRBracket)
                        Just index -> do
                            slice <- whenTok TokColon (optionalBound TokRBracket)
                            pure $ maybe (AssignSubscript index) (AssignSlice (Just index)) slice
                    _ <- expectTok TokRBracket
                    pure indirection
        optionalBound delimiter = do
            next <- peekToken
            if next == Just delimiter then pure Nothing else Just <$> parseExpr

-- | Parse @UPDATE [OR IGNORE] [ONLY] ... SET ... [FROM ...] [WHERE ...] [ORDER BY ...] [LIMIT ...] [RETURNING ...]@.
parseUpdateFrom :: ByteSpan -> Maybe (Located WithClause) -> P (Located UpdateStmt)
parseUpdateFrom start mWith = do
    _ <- expectWordCI "UPDATE"
    asksGrammar (dmlUpdateDeleteStyle . gramDml) >>= \case
        UpdateDeleteGeneral -> parseGeneralUpdate start mWith
        UpdateDeleteClickHouseLightweight -> parseClickHouseUpdate start mWith

-- Without this prefix the modifier can become the table name and the
-- actual target its alias. UPDATE takes at most one of each, in order.
parseMySQLUpdateModifiers :: P [Located MutationModifier]
parseMySQLUpdateModifiers = do
    low <- whenWordTok "LOW_PRIORITY" \tok -> pure (L (locSpan tok) MutationLowPriority)
    ignore <- whenWordTok "IGNORE" \tok -> pure (L (locSpan tok) MutationIgnore)
    next <- currentHeadWord
    when (maybe False (wordIn ["LOW_PRIORITY", "IGNORE"]) next) $
        unexpectedHere "unexpected UPDATE modifier"
    pure (catMaybes [low, ignore])

-- Both MySQL and MariaDB accept repeated DELETE options in any order,
-- before either FROM or a multi-table target list.
parseMySQLDeleteModifiers :: P [Located MutationModifier]
parseMySQLDeleteModifiers = evalContT do
    onWordTok "LOW_PRIORITY" (cons MutationLowPriority)
    onWordTok "QUICK" (cons DeleteQuick)
    onWordTok "IGNORE" (cons MutationIgnore)
    lift (pure [])
    where
        cons flag tok = (L (locSpan tok) flag :) <$> parseMySQLDeleteModifiers

parseGeneralUpdate :: ByteSpan -> Maybe (Located WithClause) -> P (Located UpdateStmt)
parseGeneralUpdate start mWith = do
    orAction <- whenWordTok "OR" \orTok -> do
        _ <- requireSupport (dmlUpdateOrConflict . gramDml) (locSpan orTok) "UPDATE OR"
        evalContT do
            onWord "IGNORE" (locatedSpanning (locSpan orTok) UpdateOrIgnore)
            onWord "REPLACE" (locatedSpanning (locSpan orTok) UpdateOrReplace)
            forM_ [("ROLLBACK", SqliteRollback), ("ABORT", SqliteAbort), ("FAIL", SqliteFail)] \(word, policy) ->
                onWord word (locatedSpanning (locSpan orTok) (UpdateOrError policy))
            lift (unexpectedHere "expected a SQLite UPDATE conflict action")
    multiTableUpdate <- allowSupport (dmlMultiTableUpdate . gramDml)
    modifiers <- if multiTableUpdate then parseMySQLUpdateModifiers else pure []
    (only, targets) <-
        if multiTableUpdate
            then (False,) <$> parseFromClause
            else do
                tr <- withLocated singleUpdateTarget
                pure (tableRefOnly (locValue tr), FromClause [tr])
    let multiTargetSyntax = multiTableUpdate && hasMultipleUpdateTargets targets
        tailSupport = if multiTargetSyntax then dmlMultiTableUpdateOrderLimit else dmlUpdateOrderLimit
        tailName = if multiTargetSyntax then "multi-table UPDATE" else "UPDATE"
    _ <- expectWordCI "SET"
    assignments <- parseAssignmentList
    fromClause <- whenWordTok "FROM" \tok -> do
        _ <- requireSupport (dmlUpdateFrom . gramDml) (locSpan tok) "UPDATE ... FROM"
        parseFromClause
    whereExpr <- whenWord "WHERE" parseExpr
    orderBy <-
        fromMaybe [] <$> whenWordTok "ORDER" \tok -> do
            _ <- requireSupport (tailSupport . gramDml) (locSpan tok) (tailName <> " ... ORDER BY")
            expectWordCI "BY" *> parseCommaSeparated parseOrderItem
    limitClause <- whenWordTok "LIMIT" \tok -> do
        _ <- requireSupport (tailSupport . gramDml) (locSpan tok) (tailName <> " ... LIMIT")
        parseDmlLimit
    (returningAliases, returning) <- parseOptionalReturningFor True
    locatedSpanning
        start
        UpdateStmt
            { updateWith = mWith
            , updateModifiers = modifiers
            , updateOrAction = orAction
            , updateOnly = only
            , updateTargets = targets
            , updateAssignments = assignments
            , updateFrom = fromClause
            , updateFilter = DmlOptionalWhere whereExpr
            , updateOrderBy = orderBy
            , updateLimit = limitClause
            , updateReturningAliases = returningAliases
            , updateReturning = returning
            }
    where
        singleUpdateTarget = do
            (name, isOnly, includeDescendants) <-
                parseRelationExprWithStar
                    (dmlUpdateOnly . gramDml)
                    (dmlUpdateStar . gramDml)
                    "UPDATE ... ONLY"
                    "UPDATE table * descendant marker"
            alias <- parseOptionalAlias False
            indexHint <- parseSqliteIndexHint
            pure
                ( TableRef
                    isOnly
                    (L (locSpan name) (TableSourceName name))
                    includeDescendants
                    Nothing
                    Nothing
                    alias
                    False
                    Nothing
                    indexHint
                    Nothing
                    Nothing
                    []
                    []
                )

{- | Classify the target table references, not the SET assignments or
tables mentioned in a subquery. Parentheses may enclose one target or a join.
-}
hasMultipleUpdateTargets :: FromClause -> Bool
hasMultipleUpdateTargets (FromClause refs) = case refs of
    [L _ ref] -> not (null (tableRefJoins ref)) || nested (locValue (tableRefSource ref))
    _ : _ : _ -> True
    [] -> False
    where
        nested (TableSourceParens inner) = hasMultipleUpdateTargets inner
        nested (TableSourceLateral (L _ inner)) = nested inner
        nested _ = False

-- | Choose MariaDB history pruning before entering ordinary DELETE grammar.
parseDeleteFrom :: ByteSpan -> Maybe (Located WithClause) -> P (Located Statement)
parseDeleteFrom start mWith = do
    _ <- expectWordCI "DELETE"
    temporal <- allowSupport (dmlMariaDBDeleteHistory . gramDml)
    history <- if temporal then (&&) <$> wordIsCurrent "HISTORY" <*> wordIsAt 1 "FROM" else pure False
    if history
        then rewrap StatementDeleteHistory <$> parseDeleteHistory start mWith
        else do
            ordinary <-
                asksGrammar (dmlUpdateDeleteStyle . gramDml) >>= \case
                    UpdateDeleteGeneral -> parseGeneralDelete start mWith
                    UpdateDeleteClickHouseLightweight -> parseClickHouseDelete start mWith
            pure (rewrap StatementDelete ordinary)

parseDeleteHistory :: ByteSpan -> Maybe (Located WithClause) -> P (Located DeleteHistoryStmt)
parseDeleteHistory start mWith = do
    _ <- expectWordCI "HISTORY"
    _ <- expectWordCI "FROM"
    table <- parseName
    rejectUnmodeledModifier
    cutoffStarts <- wordIsCurrent "BEFORE"
    alias <- if cutoffStarts then pure Nothing else parseOptionalAlias False
    rejectUnmodeledModifier
    before <- whenWordTok "BEFORE" \tok -> do
        _ <- expectWordCI "SYSTEM_TIME"
        point <- parseSystemTimePoint
        locatedSpanning (locSpan tok) (locValue point)
    locatedSpanning start (DeleteHistoryStmt mWith table alias before)
    where
        rejectUnmodeledModifier = do
            word <- currentHeadWord
            when (maybe False (wordIn ["USE", "FORCE", "IGNORE", "PARTITION"]) word) do
                sp <- currentSpan
                throwParse
                    ParseUnsupported
                    sp
                    "index hints and explicit partition selection in DELETE HISTORY are not modeled"

parseGeneralDelete :: ByteSpan -> Maybe (Located WithClause) -> P (Located DeleteStmt)
parseGeneralDelete start mWith = do
    multiTableDelete <- allowSupport (dmlMultiTableDelete . gramDml)
    modifiers <- if multiTableDelete then parseMySQLDeleteModifiers else pure []
    (only, includeDescendants, table, alias, targets, fromTables, usingClause) <-
        matchWordCI "FROM" >>= \case
            Just _ ->
                if multiTableDelete
                    then do
                        table <- parseName
                        first <- parseDeleteTargetSuffix table
                        rest <- manyPrefix (matchTok TokComma) parseDeleteTarget
                        if deleteTargetHasStar (locValue first) || not (null rest)
                            then do
                                usingClause <- expectWordCI "USING" *> parseFromClause
                                pure (False, False, table, Nothing, first : rest, Nothing, Just usingClause)
                            else do
                                alias <- parseOptionalAlias False
                                usingClause <- whenWord "USING" parseFromClause
                                pure (False, False, table, alias, [first | isJust usingClause], Nothing, usingClause)
                    else do
                        (table, isOnly, desc) <-
                            parseRelationExprWithStar
                                (dmlDeleteOnly . gramDml)
                                (dmlDeleteStar . gramDml)
                                "DELETE FROM ONLY"
                                "DELETE FROM table * descendant marker"
                        alias <- parseOptionalAlias False
                        usingClause <- whenWordTok "USING" \tok -> do
                            _ <- requireSupport (dmlDeleteUsing . gramDml) (locSpan tok) "DELETE ... USING"
                            parseFromClause
                        pure (isOnly, desc, table, alias, [], Nothing, usingClause)
            Nothing -> do
                sp <- currentSpan
                _ <- requireSupport (dmlMultiTableDelete . gramDml) sp "multi-table DELETE"
                first <- parseDeleteTarget
                rest <- manyPrefix (matchTok TokComma) parseDeleteTarget
                fromClause <- expectWordCI "FROM" *> parseFromClause
                pure
                    (False, False, deleteTargetName (locValue first), Nothing, first : rest, Just fromClause, Nothing)
    indexHint <- parseSqliteIndexHint
    whereExpr <- whenWord "WHERE" parseExpr
    let isMysqlMultiTable = multiTableDelete && (isJust usingClause || isJust fromTables)
    orderBy <-
        fromMaybe [] <$> whenWordTok "ORDER" \tok -> do
            when isMysqlMultiTable $
                throwParse
                    ParseUnsupported
                    (locSpan tok)
                    "multi-table DELETE does not support ORDER BY in MySQL/MariaDB"
            _ <- requireSupport (dmlDeleteOrderLimit . gramDml) (locSpan tok) "DELETE ... ORDER BY"
            expectWordCI "BY" *> parseCommaSeparated parseOrderItem
    limitClause <- whenWordTok "LIMIT" \tok -> do
        when isMysqlMultiTable $
            throwParse
                ParseUnsupported
                (locSpan tok)
                "multi-table DELETE does not support LIMIT in MySQL/MariaDB"
        _ <- requireSupport (dmlDeleteOrderLimit . gramDml) (locSpan tok) "DELETE ... LIMIT"
        parseDmlLimit
    (returningAliases, returning) <- parseOptionalReturning
    when (isMysqlMultiTable && not (null returning)) $
        throwParse ParseUnsupported start "multi-table DELETE does not support RETURNING in MariaDB/MySQL"
    locatedSpanning
        start
        DeleteStmt
            { deleteWith = mWith
            , deleteModifiers = modifiers
            , deleteOnly = only
            , deleteIncludeDescendants = includeDescendants
            , deleteTargets = targets
            , deleteTable = table
            , deleteAlias = alias
            , deleteIndexHint = indexHint
            , deleteFromTables = fromTables
            , deleteUsing = usingClause
            , deleteFilter = DmlOptionalWhere whereExpr
            , deleteOrderBy = orderBy
            , deleteLimit = limitClause
            , deleteReturningAliases = returningAliases
            , deleteReturning = returning
            }
    where
        parseDeleteTarget = parseName >>= parseDeleteTargetSuffix
        parseDeleteTargetSuffix name = do
            star <- whenTok TokDot (expectTok TokStar)
            locatedSpanning (locSpan name) (DeleteTarget name (isJust star))

-- ClickHouse's local lightweight commands are not the general UPDATE/DELETE
-- productions and do not share syntax with the ALTER TABLE mutation commands.
parseClickHouseUpdate :: ByteSpan -> Maybe (Located WithClause) -> P (Located UpdateStmt)
parseClickHouseUpdate start mWith = do
    table <- parseLightweightTarget mWith
    _ <- expectWordCI "SET"
    assignments <- parseCommaSeparated $ withLocated do
        name <- withLocated (Name . pure <$> parseNamePart)
        let target = L (locSpan name) (AssignColumn (L (locSpan name) (AssignName name)))
        _ <- expectTok TokEq
        Assignment target <$> parseExprBeforeClause atInPartition
    rowFilter <- parseLightweightFilter
    let tr =
            TableRef
                False
                (L (locSpan table) (TableSourceName table))
                False
                Nothing
                Nothing
                Nothing
                False
                Nothing
                Nothing
                Nothing
                Nothing
                []
                []
    locatedSpanning start $
        UpdateStmt
            { updateWith = Nothing
            , updateModifiers = []
            , updateOrAction = Nothing
            , updateOnly = False
            , updateTargets = FromClause [L (locSpan table) tr]
            , updateAssignments = assignments
            , updateFrom = Nothing
            , updateFilter = rowFilter
            , updateOrderBy = []
            , updateLimit = Nothing
            , updateReturningAliases = []
            , updateReturning = []
            }

parseClickHouseDelete :: ByteSpan -> Maybe (Located WithClause) -> P (Located DeleteStmt)
parseClickHouseDelete start mWith = do
    _ <- expectWordCI "FROM"
    table <- parseLightweightTarget mWith
    rowFilter <- parseLightweightFilter
    locatedSpanning start $
        DeleteStmt
            { deleteWith = Nothing
            , deleteModifiers = []
            , deleteOnly = False
            , deleteIncludeDescendants = False
            , deleteTargets = []
            , deleteTable = table
            , deleteAlias = Nothing
            , deleteIndexHint = Nothing
            , deleteFromTables = Nothing
            , deleteUsing = Nothing
            , deleteFilter = rowFilter
            , deleteOrderBy = []
            , deleteLimit = Nothing
            , deleteReturningAliases = []
            , deleteReturning = []
            }

parseLightweightTarget :: Maybe (Located WithClause) -> P (Located Name)
parseLightweightTarget mWith = do
    forM_ mWith $ \clause ->
        throwParse
            ParseUnsupported
            (locSpan clause)
            "a leading WITH is not supported for ClickHouse lightweight UPDATE/DELETE"
    table <- withLocated do
        first <- parseNamePart
        second <- whenTok TokDot parseNamePart
        pure (Name (first : maybeToList second))
    on <- matchWordCI "ON"
    forM_ on $ \tok -> do
        _ <- expectWordCI "CLUSTER"
        throwParse
            ParseUnsupported
            (locSpan tok)
            "distributed lightweight UPDATE/DELETE (ON CLUSTER) is not modeled"
    pure table

atInPartition :: P Bool
atInPartition = (&&) <$> wordIsCurrent "IN" <*> wordIsAt 1 "PARTITION"

parseLightweightFilter :: P DmlFilter
parseLightweightFilter = do
    partitions <- whenWordTok "IN" \tok -> do
        _ <- expectWordCI "PARTITION"
        item <- parseClickHousePartition
        comma <- matchTok TokComma
        forM_ comma $ \separator ->
            throwParse
                ParseUnsupported
                (locSpan separator)
                "multiple IN PARTITION items are not supported by ClickHouse 26.8"
        locatedSpanning (locSpan tok) (locValue item)
    _ <- expectWordCI "WHERE"
    predicate <- parseExprBeforeClause atInPartition
    settings <- whenWordTok "SETTINGS" \tok ->
        parseCommaSeparated parseLightweightSetting >>= locatedSpanning (locSpan tok)
    pure (DmlLightweightFilter partitions predicate settings)

-- ParserSetQuery accepts a literal or DEFAULT here, not a general expression.
-- Leave structured settings and parameter substitution to their own grammar.
parseLightweightSetting :: P (Located SettingItem)
parseLightweightSetting = withLocated do
    name <- parseName
    case nameParts (locValue name) of
        L sp part : _
            | BSC.isPrefixOf "param_" (unquotePart part) ->
                throwParse ParseUnsupported sp "ClickHouse query parameter settings are not modeled"
        _ -> pure ()
    _ <- expectTok TokEq
    peekTok >>= \case
        Just (L sp TokLBrace) ->
            throwParse ParseUnsupported sp "ClickHouse map and query parameter settings are not modeled"
        _ -> pure ()
    SettingItem name <$> parseLiteralSettingValue "SETTINGS"
    where
        unquotePart (NamePart raw quoted) = if quoted then BSC.drop 1 raw else raw

{- | A MySQL-family UPDATE/DELETE takes one limit_option, not the SELECT
list of limit options. A name is parsed as a stored-routine variable spelling;
validation of its existence and type is not part of this frontend.
-}
parseDmlLimit :: P (Located LimitClause)
parseDmlLimit =
    asksGrammar (dmlLimitStyle . gramDml) >>= \case
        DmlLimitExpression -> parseLimitClause
        DmlLimitMySQLCount -> parseCount False
        DmlLimitMariaDBCount -> parseCount True
    where
        parseCount allowsRowField = withLocated do
            count <-
                peekTok >>= \case
                    Just (L sp (TokLiteral LitNumber raw))
                        | unsignedCount raw ->
                            advanceTok $> L sp (ExprLiteral (Literal LitNumber raw))
                    Just (L sp TokQuestion) ->
                        advanceTok $> L sp (ExprParam ParamPositional "?")
                    Just (L _ (TokWord word))
                        | not (isCountBoundary allowsRowField word) -> do
                            name <- withLocated do
                                first <- parseNamePart
                                field <- if allowsRowField then whenTok TokDot parseNamePart else pure Nothing
                                pure (Name (first : maybeToList field))
                            pure (L (locSpan name) (ExprColumn name))
                    _ -> unexpectedHere expected
            comma <- (== Just TokComma) <$> peekToken
            offset <- wordIsCurrent "OFFSET"
            when (comma || offset) $
                unexpectedHere "UPDATE/DELETE LIMIT takes a row count without an offset"
            pure (LimitClause count Nothing False LimitRows)
        expected =
            "expected an unsigned integer, parameter marker, or stored-routine variable in UPDATE/DELETE LIMIT"
        -- The common lexer also puts keywords in TokWord. Do not swallow
        -- a clause boundary or a non-name expression keyword as the count.
        -- OFFSET and RETURNING are nonreserved identifiers in MySQL.
        isCountBoundary maria token =
            maybe False (blocks . wordRaw) (unquotedWord token)
            where
                blocks name =
                    wordIn
                        [ "ALL"
                        , "ASC"
                        , "CASE"
                        , "DEFAULT"
                        , "DESC"
                        , "EXISTS"
                        , "FALSE"
                        , "FROM"
                        , "INTERVAL"
                        , "LIMIT"
                        , "NOT"
                        , "NULL"
                        , "ORDER"
                        , "SELECT"
                        , "SET"
                        , "TRUE"
                        , "USING"
                        , "WHERE"
                        , "WITH"
                        ]
                        name
                        || (maria && wordIn ["OFFSET", "RETURNING"] name)
        unsignedCount raw =
            let digits = BSC.dropWhile (== '0') raw
             in BSC.all isDigit raw
                    && (BSC.length digits < 20 || (BSC.length digits == 20 && digits <= "18446744073709551615"))

-- | Parse a feature-gated @MERGE INTO@ statement with its WHEN clauses.
parseMergeFrom :: ByteSpan -> Maybe (Located WithClause) -> P (Located MergeStmt)
parseMergeFrom start mWith = do
    mergeTok <- expectWordCI "MERGE"
    _ <- requireSupport (dmlMerge . gramDml) (locSpan mergeTok) "MERGE"
    _ <- expectWordCI "INTO"
    (target, targetOnly) <-
        parseRelationExprIfSupported (qryFromOnly . gramQuery) (qryFromDescendantStar . gramQuery)
    targetAlias <- parseOptionalAlias False
    _ <- expectWordCI "USING"
    source <- parseTableRef
    usingKeys <- asksGrammar (dmlMergeUsingKeys . gramDml)
    match <-
        if usingKeys
            then whenWord "USING" (MergeUsing <$> parseMergeKeys) >>= maybe parseOn pure
            else parseOn
    clauses <- parseMergeClauses (locValue source)
    (returningAliases, returning) <- parseOptionalReturning
    locatedSpanning
        start
        MergeStmt
            { mergeWith = mWith
            , mergeOnly = targetOnly
            , mergeTarget = target
            , mergeTargetAlias = targetAlias
            , mergeSource = source
            , mergeMatch = match
            , mergeClauses = clauses
            , mergeReturningAliases = returningAliases
            , mergeReturning = returning
            }
    where
        parseOn = expectWordCI "ON" *> (MergeOn <$> parseExpr)
        parseMergeKeys = inParens do
            first <- parseKey
            rest <- manyPrefix commaBeforeKey parseKey
            _ <- matchTok TokComma
            pure (first : rest)
        commaBeforeKey = do
            comma <- (== Just TokComma) <$> peekToken
            close <- (== Just TokRParen) . fmap locValue <$> peekTokAt 1
            if comma && not close then matchTok TokComma else pure Nothing
        parseKey =
            peekTok >>= \case
                Just (L sp (TokLiteral LitString raw)) ->
                    advanceTok $> L sp (NamePart raw True)
                _ -> parseNamePart

parseMergeClauses :: TableRef -> P [Located MergeClause]
parseMergeClauses source = (:) <$> clause <*> manyWhile (wordIsCurrent "WHEN") clause
    where
        clause = parseMergeClause source

-- A derived relation's column aliases replace a prefix of its output.
-- DuckDB uniquifies repeated names; defer those instead of naming the wrong target.
closedMergeOutput :: TableRef -> Maybe [Located NamePart]
closedMergeOutput source = do
    guard (null (tableRefJoins source) && isNothing (tableRefOrdinality source))
    TableSourceSubquery (L _ query) <- pure (locValue (tableRefSource source))
    QueryBodySelect core <- pure (locValue (queryBody query))
    names <- traverse (scalarName . locValue) (selectItems core)
    let aliases = maybe [] (aliasColumns . locValue) (tableRefAlias source)
        output = aliases ++ drop (length aliases) names
        keys = map (applyCaseFolding FoldAsciiLower . unquoteNamePart . locValue) output
    guard (length aliases <= length names && HashSet.size (HashSet.fromList keys) == length keys)
    pure output
    where
        scalarName item = do
            guard (knownScalarOutput (locValue (selectItemExpr item)))
            writtenOutputName item

parseMergeClause :: TableRef -> P (Located MergeClause)
parseMergeClause source = withLocated do
    _ <- expectWordCI "WHEN"
    restrictActions <- asksGrammar (dmlMergeRestrictActions . gramDml)
    matched <- isNothing <$> matchWordCI "NOT"
    _ <- expectWordCI "MATCHED"
    selector <-
        whenWordTok "BY" \tok -> do
            when (restrictActions && matched) $
                throwParse ParseUnexpectedToken (locSpan tok) "BY SOURCE/TARGET requires WHEN NOT MATCHED"
            evalContT do
                onWord "SOURCE" (pure True)
                lift (expectWordCI "TARGET" $> False)
    condition <- whenWord "AND" parseExpr
    _ <- expectWordCI "THEN"
    -- MATCHED and NOT MATCHED BY SOURCE have a target row; NOT MATCHED
    -- (with optional BY TARGET) has no target row. DO NOTHING fits either.
    let bySource = fromMaybe False selector
        hasTarget = matched || bySource
        implicitAction byNames byPosition bySourceColumn pos tok =
            case closedMergeOutput source of
                Just names -> pure (if pos then byPosition (length names) else byNames (map locValue names))
                Nothing
                    | isJust (mergeShapeSource source) ->
                        pure (bySourceColumn (if pos then InsertByPosition else InsertByName))
                _ ->
                    throwParse ParseUnsupported (locSpan tok) "MERGE needs a closed or catalog-bound source projection"
        barePosition byNames byPosition bySourceColumn allowed tok = do
            available <- asksGrammar (dmlMergeByName . gramDml)
            unless (available && allowed) $
                throwParse ParseUnexpectedToken (locSpan tok) "implicit MERGE action needs a visible source"
            implicitAction byNames byPosition bySourceColumn True tok
        checkAction allowed tok message =
            when (restrictActions && not allowed) $
                throwParse ParseUnexpectedToken (locSpan tok) message
    action <- evalContT do
        onWordTok "UPDATE" \tok -> do
            checkAction hasTarget tok "UPDATE requires MATCHED or NOT MATCHED BY SOURCE"
            byName <- asksGrammar (dmlMergeByName . gramDml)
            implicit <- if byName then matchWordCI "BY" else pure Nothing
            case implicit of
                Just by -> do
                    pos <- isJust <$> matchWordCI "POSITION"
                    unless pos (expectWordCI "NAME" $> ())
                    unless (matched && isNothing selector) $
                        throwParse ParseUnexpectedToken (locSpan by) "implicit UPDATE requires WHEN MATCHED"
                    implicitAction MergeUpdateByName MergeUpdateByPosition MergeUpdateFrom pos by
                Nothing -> do
                    set <- matchWordCI "SET"
                    if isJust set
                        then MergeUpdate <$> parseAssignmentList
                        else
                            barePosition
                                MergeUpdateByName
                                MergeUpdateByPosition
                                MergeUpdateFrom
                                (matched && isNothing selector)
                                tok
        onWordTok "INSERT" \tok -> do
            checkAction (not hasTarget) tok "INSERT requires NOT MATCHED BY TARGET"
            implicit <- asksGrammar (dmlMergeByName . gramDml)
            evalContT do
                when implicit $ onWordTok "BY" \by -> do
                    pos <- isJust <$> matchWordCI "POSITION"
                    unless pos (expectWordCI "NAME" $> ())
                    when (bySource || (matched && isJust selector)) $
                        throwParse ParseUnexpectedToken (locSpan by) "implicit INSERT needs a visible source"
                    implicitAction MergeInsertByName MergeInsertByPosition MergeInsertFrom pos by
                onWord "DEFAULT" (expectWordCI "VALUES" $> MergeInsertDefaultValues)
                lift do
                    next <- peekToken
                    word <- fmap asciiUpperBS <$> currentHeadWord
                    if next == Just TokLParen || word == Just "VALUES"
                        then do
                            columns <- parseOptionalColumnNames
                            _ <- expectWordCI "VALUES"
                            MergeInsert columns <$> parseParenList parseExpr
                        else
                            barePosition
                                MergeInsertByName
                                MergeInsertByPosition
                                MergeInsertFrom
                                (not bySource && (not matched || isNothing selector))
                                tok
        onWordTok "DELETE" \tok -> do
            checkAction hasTarget tok "DELETE requires MATCHED or NOT MATCHED BY SOURCE"
            pure MergeDelete
        lift (expectWordsCI ["DO", "NOTHING"] $> MergeDoNothing)
    pure (MergeClause matched bySource condition action)

-- | Parse a dialect-supported @USE@ namespace name.
parseUse :: P (Located Name)
parseUse = do
    tok <- expectWordCI "USE"
    _ <- requireSupport (dmlUseNamespace . gramDml) (locSpan tok) "USE"
    parseName
