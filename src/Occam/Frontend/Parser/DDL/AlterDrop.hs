{- | DROP and ALTER statement parsers.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L2094,#L3265,#L4775,#L6583,#L6916,#L10381,#L11630): https://www.postgresql.org/docs/18/sql-altertable.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L7947,#L12733): https://dev.mysql.com/doc/refman/8.4/en/alter-table.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L7200,#L13028): https://mariadb.com/kb/en/alter-table/
- SQLite 3.53 (version-3.53.3, src/parse.y#L1698): https://www.sqlite.org/lang_altertable.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221): https://duckdb.org/docs/1.5/sql/statements/alter_table
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserAlterQuery.cpp#L27, src/Parsers/ParserDropQuery.cpp#L188): https://clickhouse.com/docs/sql-reference/statements/alter
-}
module Occam.Frontend.Parser.DDL.AlterDrop (
    parseDrop,
    parseAlter,
    parseIfExists,
    parseDropBehavior,
) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.Foldable (traverse_)
import Data.Functor (void, ($>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Occam.Frontend.AST.DDL
import Occam.Frontend.AST.Expr
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.DDL.CreateTable (
    ColumnDefOpts (..),
    parseAlterTableConstraint,
    parseColumnConflict,
    parseColumnDef,
    parseColumnDefWith,
    parseIfNotExists,
    parseOptionalOnCluster,
    parseOptionalOnClusterName,
    parsePartitionBoundSpec,
    parseTableOption,
    parseTableOptionList,
    validatePgRelationName,
 )
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query (parseQuery)
import Occam.Frontend.Parser.Stmt.DML (parseAssignmentList)
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan, spanStart)
import Occam.Parser.Grammar (
    AlterGrammar (..),
    DropGrammar (dropSpecs),
    DropObjectSpec (..),
    GrammarProfile (..),
    ObjectTargetKind (..),
    OnTablePolicy (..),
    TableGrammar (..),
    TableOptionGrammar (..),
    dropSpecOf,
    isSupported,
 )
import Occam.Parser.Grammar qualified as Grammar

-- | Consume optional @IF EXISTS@ and report whether it occurred.
parseIfExists :: P Bool
parseIfExists = isJust <$> whenWord "IF" (expectWordCI "EXISTS")

-- ---------------------------------------------------------------------------
-- DROP
-- ---------------------------------------------------------------------------

dropTargetKind :: DropObject -> ObjectTargetKind
dropTargetKind = \case
    DropTable -> ObjTable
    DropIndex -> ObjIndex
    DropView -> ObjView
    DropMaterializedView -> ObjMaterializedView
    DropSequence -> ObjSequence
    DropSchema -> ObjSchema
    DropDatabase -> ObjDatabase
    DropTrigger -> ObjTrigger
    DropFunction -> ObjFunction
    DropProcedure -> ObjProcedure
    DropAggregate -> ObjAggregate
    DropStatistics -> ObjStatistics
    DropConversion -> ObjConversion
    DropPolicy -> ObjPolicy
    DropRule -> ObjRule
    DropMacro -> ObjMacro
    DropTableMacro -> ObjMacro
    DropDomain -> ObjDomain
    DropType -> ObjType
    DropDictionary -> ObjDictionary
    DropSecret -> ObjSecret

-- | Parse a DROP statement with IF EXISTS, name list, and behavior.
parseDrop :: P (Located DropStmt)
parseDrop = withLocated do
    _ <- expectWordCI "DROP"
    tempTokOpt <- matchWordCI "TEMPORARY"
    persistentTokOpt <- if isJust tempTokOpt then pure Nothing else matchWordCI "PERSISTENT"
    traverse_
        ( \tok -> do
            anyTemp <- asksGrammar (any (isSupported . dosTemporary) . dropSpecs . gramDrop)
            unless anyTemp $
                throwParse ParseUnsupported (locSpan tok) "DROP TEMPORARY is not supported"
        )
        tempTokOpt
    (objTok, objRaw) <-
        currentWord >>= maybe (unexpectedHere "expected an object type after DROP") pure
    let upper = asciiUpperBS objRaw
    (dropObj, objSpan) <-
        if upper == "MATERIALIZED"
            then do
                materializedTok <- expectWordCI "MATERIALIZED"
                _ <-
                    requireSupport
                        (dosDrop . flip dropSpecOf ObjMaterializedView)
                        (locSpan materializedTok)
                        "DROP MATERIALIZED VIEW"
                viewTok <- expectWordCI "VIEW"
                pure (DropMaterializedView, mergeSpan (locSpan materializedTok) (locSpan viewTok))
            else (,locSpan objTok) <$> parseDropObjectWord upper objTok
    let kind = dropTargetKind dropObj
    traverse_
        ( \tok ->
            requireSupport
                (dosTemporary . flip dropSpecOf kind)
                (locSpan tok)
                ("DROP TEMPORARY " <> decodeBS upper)
        )
        tempTokOpt
    traverse_
        ( \tok -> do
            when (dropObj /= DropSecret) $
                throwParse
                    ParseUnsupported
                    (locSpan tok)
                    ("DROP PERSISTENT " <> decodeBS upper <> " is not supported")
            void
                (requireSupport (dosTemporary . flip dropSpecOf ObjSecret) (locSpan tok) "DROP PERSISTENT SECRET")
        )
        persistentTokOpt
    concSupported <-
        if dropObj == DropIndex
            then allowSupport (Grammar.dropIndexConcurrently . gramDrop)
            else pure False
    concurrently <- if concSupported then isJust <$> matchWordCI "CONCURRENTLY" else pure False
    ifExists <- parseIfExists
    let parseDropTarget = do
            name <- parseName
            when (dropObj `elem` [DropFunction, DropProcedure, DropAggregate]) $
                peekTok >>= \case
                    Just (L lpSp TokLParen) -> do
                        _ <-
                            requireSupport
                                (Grammar.dropRoutineArgTypes . gramDrop)
                                lpSp
                                ("DROP " <> decodeBS upper <> " argument list")
                        _ <- advanceTok
                        parseDropRoutineArgList (dropObj == DropAggregate)
                    _ -> pure ()
            pure name
    names <- parseCommaSeparated parseDropTarget
    when (length names > 1) $
        void (requireSupport (Grammar.dropMultiTarget . gramDrop) objSpan "multi-target DROP")
    when (dropObj == DropSecret) $
        void (whenWord "FROM" parseNamePart)
    spec <- asksGrammar (`dropSpecOf` kind)
    isOnCluster <- (&&) <$> wordIsAt 0 "ON" <*> wordIsAt 1 "CLUSTER"
    onTable <-
        if dosOnTable spec == OnTableForbidden && isOnCluster
            then pure Nothing
            else whenWordTok "ON" \tok -> do
                when (dosOnTable spec == OnTableForbidden) $
                    unexpectedUnsupported tok "DROP ... ON table is not supported for this object type"
                parseName
    when
        (dosOnTable spec == OnTableRequired && isNothing onTable)
        (throwParse ParseUnsupported objSpan ("DROP " <> decodeBS upper <> " requires ON table"))
    parseOptionalOnCluster
    behavior <- parseDropBehavior
    when (isJust behavior) do
        void (requireSupport (Grammar.dropBehavior . gramDrop) objSpan "DROP ... CASCADE/RESTRICT")
    syncFlag <-
        isJust <$> whenWordTok "SYNC" \tok ->
            requireSupport (Grammar.dropSync . gramDrop) (locSpan tok) "DROP ... SYNC"
    pure
        ( DropStmt
            (isJust tempTokOpt)
            (L objSpan dropObj)
            concurrently
            ifExists
            names
            onTable
            behavior
            syncFlag
        )
    where
        parseDropRoutineArgList :: Bool -> P ()
        parseDropRoutineArgList allowStar = do
            mt <- peekToken
            isOrderBy <- (&&) <$> wordIsAt 0 "ORDER" <*> wordIsAt 1 "BY"
            case mt of
                Just TokRParen -> void advanceTok
                Just TokStar
                    | allowStar -> do
                        void advanceTok
                        void (expectTok TokRParen)
                _ -> do
                    unless isOrderBy $
                        void (parseCommaSeparated parseDropRoutineArg)
                    void $ whenWord "ORDER" do
                        _ <- expectWordCI "BY"
                        void (parseCommaSeparated parseDropRoutineArg)
                    void (expectTok TokRParen)

        parseDropRoutineArg :: P ()
        parseDropRoutineArg = do
            void (matchAnyWordCI ["IN", "OUT", "INOUT", "VARIADIC"])
            mw0 <- currentWord
            mw1 <- wordAt 1
            isBy2 <- wordIsAt 2 "BY"
            let isTypeFollow w0 w1 =
                    wordIn
                        [ "PRECISION"
                        , "VARYING"
                        , "UNSIGNED"
                        , "ZEROFILL"
                        , "SIGNED"
                        , "CHARACTER"
                        , "COLLATE"
                        , "WITH"
                        , "WITHOUT"
                        , "ARRAY"
                        ]
                        w1
                        || (asciiEqCI "ORDER" w1 && isBy2)
                        || ( asciiEqCI "INTERVAL" w0
                                && wordIn ["YEAR", "MONTH", "DAY", "HOUR", "MINUTE", "SECOND"] w1
                           )
            case (mw0, mw1) of
                (Just (_, w0), Just (_, w1))
                    | not (asciiEqCI "SETOF" w0)
                    , not (isTypeFollow w0 w1) ->
                        void parseNamePart *> void parseTypeName
                _ -> void parseTypeName

parseDropObjectWord :: ByteString -> SpannedToken -> P DropObject
parseDropObjectWord upper objTok =
    let sp = locSpan objTok
        step kind obj =
            advanceTok *> requireSupport (dosDrop . flip dropSpecOf kind) sp ("DROP " <> decodeBS upper) $> obj
     in case upper of
            "TABLE" -> step ObjTable DropTable
            "INDEX" -> step ObjIndex DropIndex
            "VIEW" -> step ObjView DropView
            "SEQUENCE" -> step ObjSequence DropSequence
            "SCHEMA" -> step ObjSchema DropSchema
            "DATABASE" -> step ObjDatabase DropDatabase
            "TRIGGER" -> step ObjTrigger DropTrigger
            "FUNCTION" -> step ObjFunction DropFunction
            "PROCEDURE" -> step ObjProcedure DropProcedure
            "AGGREGATE" -> step ObjAggregate DropAggregate
            "STATISTICS" -> step ObjStatistics DropStatistics
            "CONVERSION" -> step ObjConversion DropConversion
            "POLICY" -> step ObjPolicy DropPolicy
            "RULE" -> step ObjRule DropRule
            "MACRO" -> do
                _ <- step ObjMacro DropMacro
                table <- isJust <$> matchWordCI "TABLE"
                pure (if table then DropTableMacro else DropMacro)
            "DOMAIN" -> step ObjDomain DropDomain
            "TYPE" -> step ObjType DropType
            "DICTIONARY" -> step ObjDictionary DropDictionary
            "SECRET" -> step ObjSecret DropSecret
            _ ->
                unexpectedUnsupported
                    objTok
                    ("DROP " <> decodeBS upper <> " is not supported")

-- ---------------------------------------------------------------------------
-- ALTER
-- ---------------------------------------------------------------------------

-- | Parse ALTER TABLE, VIEW, TYPE, DOMAIN, or STATISTICS with actions.
parseAlter :: P (Located AlterStmt)
parseAlter = withLocated do
    _ <- expectWordCI "ALTER"
    sqliteSyntax <- asksGrammar (alterTableSqliteSyntax . gramAlter)
    if sqliteSyntax then parseSqliteAlterTable else parseOtherAlter

parseSqliteAlterTable :: P AlterStmt
parseSqliteAlterTable = do
    _ <- expectWordCI "TABLE"
    rejectIfExists "ALTER TABLE"
    table <- parseName
    action <- withLocated $ evalContT do
        onWord "ADD" $ evalContT do
            onWord "CONSTRAINT" do
                check <- wordIsCurrent "CHECK"
                when check (unexpectedHere "expected a constraint name before CHECK")
                name <- parseNamePart
                AlterAddConstraint False <$> withLocated (sqliteCheck (Just name))
            lift do
                check <- wordIsCurrent "CHECK"
                if check
                    then AlterAddConstraint False <$> withLocated (sqliteCheck Nothing)
                    else do
                        _ <- matchWordCI "COLUMN"
                        notExists <- and <$> sequence [wordIsCurrent "IF", wordIsAt 1 "NOT", wordIsAt 2 "EXISTS"]
                        when notExists (unexpectedHere "SQLite ADD COLUMN does not accept IF NOT EXISTS")
                        rejectConstraint ["CONSTRAINT", "CHECK", "FOREIGN", "UNIQUE", "PRIMARY"]
                        col <- parseColumnDef
                        pure (AlterAddColumn False [col] Nothing)
        onWord "DROP" $ evalContT do
            onWord "CONSTRAINT" do
                rejectIfExists "DROP CONSTRAINT"
                AlterDropConstraint False <$> parseNamePart <*> pure Nothing
            lift do
                _ <- matchWordCI "COLUMN"
                rejectIfExists "DROP COLUMN"
                rejectConstraint ["CONSTRAINT", "CHECK"]
                name <- parseNamePart
                pure (AlterDropColumn False name Nothing)
        onWord "RENAME" $ evalContT do
            onWord "TO" do
                part <- parseNamePart
                pure (AlterRenameTable (L (locSpan part) (Name [part])))
            lift do
                _ <- matchWordCI "COLUMN"
                AlterRenameColumn <$> parseNamePart <*> (expectWordCI "TO" *> parseNamePart)
        onWord "ALTER" do
            _ <- matchWordCI "COLUMN"
            name <- parseNamePart
            change <- evalContT do
                onWord "SET" do
                    expectWordsCI ["NOT", "NULL"]
                    maybe AlterSetNotNull AlterSetNotNullOnConflict <$> parseColumnConflict
                onWord "DROP" (expectWordsCI ["NOT", "NULL"] $> AlterDropNotNull)
                lift (unexpectedHere "expected SET NOT NULL or DROP NOT NULL")
            pure (AlterAlterColumn name change)
        lift (unexpectedHere "expected ADD, DROP, RENAME, or ALTER after SQLite ALTER TABLE")
    comma <- (== Just TokComma) <$> peekToken
    when comma (unexpectedHere "SQLite ALTER TABLE accepts one action")
    pure (AlterStmt AlterObjectTable False False table [action] [])
    where
        rejectIfExists form = do
            starts <- (&&) <$> wordIsCurrent "IF" <*> wordIsAt 1 "EXISTS"
            when starts (unexpectedHere (form <> " does not accept IF EXISTS in SQLite"))
        rejectConstraint keywords =
            currentWord >>= traverse_ \(_, word) ->
                when (wordIn keywords word) (unexpectedHere "expected a SQLite column name")
        sqliteCheck name = do
            _ <- expectWordCI "CHECK"
            expression <- inParens parseExpr
            -- SQLite accepts, but ignores, a table CHECK conflict clause.
            _ <- parseColumnConflict
            pure (TableConstraintCheck name expression)

parseOtherAlter :: P AlterStmt
parseOtherAlter = do
    objectKind <-
        matchAnyWordCI ["TABLE", "VIEW", "TYPE", "DOMAIN", "STATISTICS", "SEQUENCE"] >>= \case
            Just (tok, word)
                | asciiEqCI "VIEW" word -> do
                    _ <- requireSupport (alterView . gramAlter) (locSpan tok) "ALTER VIEW"
                    pure AlterObjectView
                | asciiEqCI "TYPE" word -> do
                    _ <- requireSupport (alterType . gramAlter) (locSpan tok) "ALTER TYPE"
                    pure AlterObjectType
                | asciiEqCI "DOMAIN" word -> do
                    _ <- requireSupport (alterDomain . gramAlter) (locSpan tok) "ALTER DOMAIN"
                    pure AlterObjectDomain
                | asciiEqCI "SEQUENCE" word -> do
                    _ <- requireSupport (alterSequenceRename . gramAlter) (locSpan tok) "ALTER SEQUENCE RENAME"
                    pure AlterObjectSequence
                | asciiEqCI "STATISTICS" word -> do
                    _ <- requireSupport (alterStatistics . gramAlter) (locSpan tok) "ALTER STATISTICS"
                    pure AlterObjectStatistics
                | otherwise -> pure AlterObjectTable
            Nothing ->
                peekTok
                    >>= maybe
                        (unexpectedHere "expected TABLE, VIEW, TYPE, DOMAIN, or STATISTICS after ALTER")
                        (`unexpectedUnsupported` "unsupported ALTER target")
    ifExists <- parseIfExists
    when (ifExists && objectKind `elem` [AlterObjectType, AlterObjectDomain]) $
        unexpectedHere "IF EXISTS is not supported on ALTER TYPE or ALTER DOMAIN"
    (table, only) <- case objectKind of
        AlterObjectTable ->
            parseRelationExprIfSupported (alterTableOnly . gramAlter) (alterTableStar . gramAlter)
        _ -> (,False) <$> parseName
    validatePgRelationName table
    cluster <- parseOptionalOnClusterName
    actions <- case objectKind of
        AlterObjectTable -> concat <$> parseCommaSeparated parseAlterGroup
        AlterObjectView -> (: []) <$> parseAlterViewAction
        AlterObjectType -> parseAlterTypeActions
        AlterObjectDomain -> (: []) <$> parseAlterDomainAction
        AlterObjectSequence -> do
            action <- withLocated do
                _ <- expectWordCI "RENAME"
                _ <- expectWordCI "TO"
                AlterRenameTable <$> withLocated (Name . (: []) <$> parseNamePart)
            pure [action]
        AlterObjectStatistics -> (: []) <$> parseAlterStatsAction ifExists
    settings <- case objectKind of
        AlterObjectTable ->
            fromMaybe [] <$> whenWordTok "SETTINGS" \tok -> do
                _ <-
                    requireSupport (tblOptSettings . tblOptions . gramTable) (locSpan tok) "ALTER TABLE ... SETTINGS"
                parseCommaSeparated parseSettingItem
        _ -> pure []
    when (isJust cluster && any storagePartitionAction actions) $
        unexpectedHere "distributed partition maintenance is not modeled"
    forbidMultiRename <- asksGrammar (alterForbidMultiWithRename . gramAlter)
    case actions of
        firstAct : _ : _
            | forbidMultiRename && any isPgStandaloneRename actions ->
                throwParse
                    ParseUnsupported
                    (locSpan firstAct)
                    "PostgreSQL ALTER TABLE RENAME cannot be combined with other actions"
        _ -> pure ()
    pure (AlterStmt objectKind ifExists only table actions settings)
    where
        storagePartitionAction (L _ AlterStoragePartition {}) = True
        storagePartitionAction _ = False
        -- MySQL-family table options form one ALTER action group, even
        -- without commas. ALGORITHM and LOCK are separate ALTER actions.
        parseAlterGroup = do
            action <- parseAlterAction
            case locValue action of
                AlterTableOption (L _ opt)
                    | L _ key : _ <- tableOptionName opt
                    , not (standaloneOption (namePartRaw key)) -> do
                        optionWords <- asksGrammar (alterTableOptionWords . gramAlter)
                        (action :) <$> moreTableOptions optionWords
                _ -> pure [action]
        moreTableOptions optionWords =
            currentHeadWord >>= \case
                Just key
                    | Set.member (asciiUpperBS key) optionWords
                    , not (standaloneOption key) -> do
                        option <- withLocated (AlterTableOption <$> parseTableOption)
                        (option :) <$> moreTableOptions optionWords
                _ -> pure []
        standaloneOption = wordIn ["ALGORITHM", "LOCK"]
        isPgStandaloneRename (L _ (AlterRenameTable _)) = True
        isPgStandaloneRename (L _ (AlterRenameColumn _ _)) = True
        isPgStandaloneRename (L _ (AlterRenameConstraint _ _)) = True
        isPgStandaloneRename (L _ AlterSetSchema {}) = True
        isPgStandaloneRename _ = False

parseAlterTypeActions :: P [Located AlterAction]
parseAlterTypeActions = do
    isSingle <-
        (||)
            <$> ((||) <$> wordIsCurrent "RENAME" <*> wordIsCurrent "OWNER")
            <*> ( (||)
                    <$> wordIsCurrent "SET"
                    <*> ( (||)
                            <$> ((&&) <$> wordIsCurrent "ADD" <*> wordIsAt 1 "VALUE")
                            <*> ((&&) <$> wordIsCurrent "DROP" <*> wordIsAt 1 "VALUE")
                        )
                )
    if isSingle
        then (: []) <$> withLocated parseSingleTypeAction
        else parseCommaSeparated (withLocated parseCompositeTypeCmd)
    where
        parseSingleTypeAction = evalContT do
            onWord "RENAME" $ evalContT do
                onWord "TO" (AlterRenameTable <$> parseName)
                onWord "VALUE" $
                    AlterTypeRenameValue <$> parseEnumString <*> (expectWordCI "TO" *> parseEnumString)
                onWord "ATTRIBUTE" $
                    AlterRenameColumn
                        <$> parseNamePart
                        <*> (expectWordCI "TO" *> parseNamePart)
                        <* parseDropBehavior
                lift (unexpectedHere "expected TO, VALUE, or ATTRIBUTE after ALTER TYPE ... RENAME")
            onWord "OWNER" (expectWordCI "TO" *> (AlterOwnerTo <$> parseName))
            onWord "SET" $ evalContT do
                onWord "SCHEMA" (AlterSetSchema <$> parseName)
                onTok TokLParen do
                    lpSp <- currentSpan
                    consumeBalanced 1
                    end <- lastConsumedEnd
                    pure (AlterTypeSetOptions (OpaqueBody (ByteSpan (spanStart lpSp) end) OpaqueTypeBody))
                lift (unexpectedHere "expected SCHEMA or '(' after ALTER TYPE ... SET")
            onWord "ADD" do
                _ <- expectWordCI "VALUE"
                _ <- whenWord "IF" (expectWordsCI ["NOT", "EXISTS"])
                val <- parseEnumString
                rel <- evalContT do
                    onWord "BEFORE" (Just <$> parseEnumString)
                    onWord "AFTER" (Just <$> parseEnumString)
                    pure Nothing
                pure (AlterTypeAddValue val rel)
            onWord "DROP" (expectWordCI "VALUE" *> (AlterTypeDropValue <$> parseEnumString))
            lift (unexpectedHere "expected an ALTER TYPE action")
        parseCompositeTypeCmd = evalContT do
            onWord "ADD" do
                _ <- expectWordCI "ATTRIBUTE"
                attr <- withLocated (TypeAttribute <$> parseNamePart <*> parseTypeName)
                AlterTypeAddAttribute attr <$> parseDropBehavior
            onWord "DROP" do
                _ <- expectWordCI "ATTRIBUTE"
                ifEx <- parseIfExists
                col <- parseNamePart
                AlterTypeDropAttribute ifEx col <$> parseDropBehavior
            onWord "ALTER" do
                _ <- expectWordCI "ATTRIBUTE"
                col <- parseNamePart
                _ <- whenWord "SET" (expectWordCI "DATA")
                _ <- expectWordCI "TYPE"
                ty <- parseTypeName
                AlterTypeAlterAttribute col ty <$> parseDropBehavior
            lift (unexpectedHere "expected ADD/DROP/ALTER ATTRIBUTE in ALTER TYPE")
        parseEnumString = do
            mt <- peekTok
            case mt of
                Just (L _ (TokLiteral litKind _))
                    | litKind `elem` [LitString, LitEscapeString, LitUnicodeString, LitDollarString] ->
                        parseExpr
                _ -> unexpectedHere "expected enum string literal in ALTER TYPE"
        consumeBalanced :: Int -> P ()
        consumeBalanced !depth
            | depth <= 0 = pure ()
            | otherwise =
                peekTok >>= \case
                    Nothing -> unexpectedHere "unclosed '(' in ALTER TYPE ... SET"
                    Just (L _ TokLParen) -> advanceTok *> consumeBalanced (depth + 1)
                    Just (L _ TokRParen) -> advanceTok *> consumeBalanced (depth - 1)
                    Just _ -> advanceTok *> consumeBalanced depth

parseAlterDomainAction :: P (Located AlterAction)
parseAlterDomainAction = withLocated $ evalContT do
    onWord "SET" $ evalContT do
        onWord "DEFAULT" (AlterDomainSetDefault <$> parseExpr)
        onWord "NOT" (expectWordCI "NULL" $> AlterDomainSetNotNull)
        onWord "SCHEMA" (AlterSetSchema <$> parseName)
        lift (unexpectedHere "expected DEFAULT, NOT NULL, or SCHEMA after ALTER DOMAIN ... SET")
    onWord "DROP" $ evalContT do
        onWord "DEFAULT" (pure AlterDomainDropDefault)
        onWord "NOT" (expectWordCI "NULL" $> AlterDomainDropNotNull)
        onWord "CONSTRAINT" do
            ifEx <- parseIfExists
            cName <- parseNamePart
            AlterDomainDropConstraint ifEx cName <$> parseDropBehavior
        lift (unexpectedHere "expected DEFAULT, NOT NULL, or CONSTRAINT after ALTER DOMAIN ... DROP")
    onWord "ADD" do
        mName <- whenWord "CONSTRAINT" parseNamePart
        evalContT do
            onWord "CHECK" do
                chk <- inParens parseExpr
                parseConstraintAttributes
                pure (AlterDomainAddConstraint mName (Just chk))
            onWord "NOT" do
                _ <- expectWordCI "NULL"
                parseConstraintAttributes
                pure (AlterDomainAddConstraint mName Nothing)
            lift (unexpectedHere "expected CHECK or NOT NULL in ALTER DOMAIN ... ADD")
    onWord "RENAME" $ evalContT do
        onWord "CONSTRAINT" $
            AlterDomainRenameConstraint <$> parseNamePart <*> (expectWordCI "TO" *> parseNamePart)
        onWord "TO" (AlterRenameTable <$> parseName)
        lift (unexpectedHere "expected CONSTRAINT or TO after ALTER DOMAIN ... RENAME")
    onWord "VALIDATE" (expectWordCI "CONSTRAINT" *> (AlterDomainValidateConstraint <$> parseNamePart))
    onWord "OWNER" (expectWordCI "TO" *> (AlterOwnerTo <$> parseName))
    lift (unexpectedHere "expected an ALTER DOMAIN action")
    where
        parseConstraintAttributes = go
            where
                go =
                    currentWord >>= \case
                        Just (_, raw)
                            | asciiEqCI "NOT" raw -> do
                                isAttr <- (||) <$> wordIsAt 1 "VALID" <*> wordIsAt 1 "DEFERRABLE"
                                when isAttr (advanceTok *> advanceTok *> go)
                            | wordIn ["VALID", "DEFERRABLE"] raw -> advanceTok *> go
                            | asciiEqCI "NO" raw -> do
                                isInh <- wordIsAt 1 "INHERIT"
                                when isInh (void (expectWordsCI ["NO", "INHERIT"]) *> go)
                            | asciiEqCI "INITIALLY" raw -> do
                                isMode <- (||) <$> wordIsAt 1 "DEFERRED" <*> wordIsAt 1 "IMMEDIATE"
                                when isMode (advanceTok *> advanceTok *> go)
                        _ -> pure ()

parseAlterStatsAction :: Bool -> P (Located AlterAction)
parseAlterStatsAction ifExists = withLocated $ evalContT do
    onWord "SET" $ evalContT do
        onWord "STATISTICS" $
            evalContT do
                onWord "DEFAULT" (pure (AlterStatsSetTarget Nothing))
                lift (AlterStatsSetTarget . Just <$> parseExpr)
        onWord "SCHEMA" do
            when ifExists $
                unexpectedHere "IF EXISTS is only supported with ALTER STATISTICS ... SET STATISTICS"
            AlterSetSchema <$> parseName
        lift (unexpectedHere "expected STATISTICS or SCHEMA after ALTER STATISTICS ... SET")
    onWord "OWNER" do
        when ifExists $
            unexpectedHere "IF EXISTS is only supported with ALTER STATISTICS ... SET STATISTICS"
        expectWordCI "TO" *> (AlterOwnerTo <$> parseName)
    onWord "RENAME" do
        when ifExists $
            unexpectedHere "IF EXISTS is only supported with ALTER STATISTICS ... SET STATISTICS"
        expectWordCI "TO" *> (AlterRenameTable <$> parseName)
    lift (unexpectedHere "expected SET STATISTICS, SET SCHEMA, OWNER TO, or RENAME TO")

parseAlterViewAction :: P (Located AlterAction)
parseAlterViewAction = withLocated $ evalContT do
    onWordTok "RENAME" \tok -> do
        _ <- requireSupport (alterViewRename . gramAlter) (locSpan tok) "ALTER VIEW ... RENAME"
        localOnly <- asksGrammar (alterViewRenameLocalOnly . gramAlter)
        if localOnly
            then expectWordCI "TO" *> (AlterRenameTable <$> withLocated (Name . (: []) <$> parseNamePart))
            else evalContT do
                onWord "COLUMN" (AlterRenameColumn <$> parseNamePart <*> (expectWordCI "TO" *> parseNamePart))
                lift (expectWordCI "TO" *> (AlterRenameTable <$> parseName))
    onWordTok "ALTER" \tok -> do
        _ <- requireSupport (alterViewAlterColumn . gramAlter) (locSpan tok) "ALTER VIEW ... ALTER COLUMN"
        _ <- matchWordCI "COLUMN"
        namePart <- parseNamePart
        evalContT do
            onWord "SET" (expectWordCI "DEFAULT" *> (AlterAlterColumn namePart . AlterSetDefault <$> parseExpr))
            lift (expectWordsCI ["DROP", "DEFAULT"] $> AlterAlterColumn namePart AlterDropDefault)
    onWordTok "SET" \tok -> do
        _ <- requireSupport (alterViewSet . gramAlter) (locSpan tok) "ALTER VIEW ... SET"
        AlterViewSetOptions <$> parseParenList parseSettingItem
    onWordTok "RESET" \tok -> do
        _ <- requireSupport (alterViewReset . gramAlter) (locSpan tok) "ALTER VIEW ... RESET"
        AlterViewResetOptions <$> parseParenList parseNamePart
    onWordTok "OWNER" \tok -> do
        _ <- requireSupport (alterViewOwnerTo . gramAlter) (locSpan tok) "ALTER VIEW ... OWNER TO"
        expectWordCI "TO" *> (AlterOwnerTo <$> parseName)
    onWordTok "AS" \tok -> do
        _ <- requireSupport (alterViewAsQuery . gramAlter) (locSpan tok) "ALTER VIEW ... AS query"
        AlterViewAsQuery <$> parseQuery
    lift (unexpectedHere "expected an ALTER VIEW action")

parseAlterAction :: P (Located AlterAction)
parseAlterAction = withLocated $ evalContT do
    onWord "ADD" parseAlterAdd
    onWordTok "VALIDATE" \tok -> do
        _ <- requireSupport (alterTableConstraintValidation . gramAlter) (locSpan tok) "VALIDATE CONSTRAINT"
        expectWordCI "CONSTRAINT" *> (AlterValidateConstraint <$> parseNamePart)
    onWord "DROP" parseAlterDrop
    onWord "RENAME" parseAlterRename
    onWord "ALTER" parseAlterColumn
    onWordTok "MODIFY" \tok -> evalContT do
        onWordTok "SETTING" \settingTok -> do
            _ <-
                requireSupport
                    (alterTableModifySetting . gramAlter)
                    (locSpan settingTok)
                    "ALTER TABLE ... MODIFY SETTING"
            AlterModifySetting <$> parseCommaSeparated parseSettingItem
        lift do
            _ <- requireSupport (alterTableModifyColumn . gramAlter) (locSpan tok) "ALTER TABLE ... MODIFY"
            _ <- matchWordCI "COLUMN"
            allowPos <- allowSupport (alterTableColumnPosition . gramAlter)
            isCH <- asksGrammar (alterTableColumnSyntaxCH . gramAlter)
            col <- parseColumnDefWith (ColumnDefOpts allowPos isCH)
            pos <- if allowPos then parseOptionalColumnPosition else pure Nothing
            pure (AlterModifyColumn [col] pos)
    onWordTok "CHANGE" \tok -> do
        _ <- requireSupport (alterTableChangeColumn . gramAlter) (locSpan tok) "ALTER TABLE ... CHANGE"
        _ <- matchWordCI "COLUMN"
        oldName <- parseNamePart
        col <- parseColumnDefWith (ColumnDefOpts True False)
        AlterChangeColumn oldName col <$> parseOptionalColumnPosition
    onWordTok "MATERIALIZE" \tok -> do
        _ <-
            requireSupport
                (alterTableMaterializeTtl . gramAlter)
                (locSpan tok)
                "ALTER TABLE ... MATERIALIZE TTL"
        expectWordCI "TTL" $> AlterMaterializeTtl
    onWordTok "ATTACH" \tok -> do
        localStorage <- allowSupport (alterTableStoragePartition . gramAlter)
        if localStorage
            then
                parseStoragePartition
                    (fromMaybe StoragePartitionAttach <$> whenWord "FROM" (StoragePartitionAttachFrom <$> parseName))
            else parsePgAttach tok
    onWordTok "REPLACE" \tok -> do
        _ <- requireSupport (alterTableStoragePartition . gramAlter) (locSpan tok) "REPLACE PARTITION"
        parseStoragePartition (expectWordCI "FROM" *> (StoragePartitionReplaceFrom <$> parseName))
    onWordTok "MOVE" \tok -> do
        _ <- requireSupport (alterTableStoragePartition . gramAlter) (locSpan tok) "MOVE PARTITION"
        parseStoragePartition (expectWordsCI ["TO", "TABLE"] *> (StoragePartitionMoveTo <$> parseName))
    onWordTok "DETACH" \tok -> do
        localStorage <- allowSupport (alterTableStoragePartition . gramAlter)
        if localStorage then parseStoragePartition (pure StoragePartitionDetach) else parsePgDetach tok
    onWordTok "INHERIT" \tok -> do
        _ <- requireSupport (alterTablePartitionInherit . gramAlter) (locSpan tok) "ALTER TABLE ... INHERIT"
        parent <- parseName
        validatePgRelationName parent
        pure (AlterInherit parent)
    onWordTok "OWNER" \tok -> do
        _ <- requireSupport (alterTableOwnerTo . gramAlter) (locSpan tok) "ALTER TABLE ... OWNER TO"
        expectWordCI "TO" *> (AlterOwnerTo <$> parseName)
    onWordTok "SET" \tok -> evalContT do
        onWord "SCHEMA" do
            _ <- requireSupport (alterTableSetSchema . gramAlter) (locSpan tok) "ALTER TABLE ... SET SCHEMA"
            AlterSetSchema <$> withLocated (Name . (: []) <$> parseNamePart)
        lift do
            _ <- requireSupport (alterTableSetLogged . gramAlter) (locSpan tok) "ALTER TABLE ... SET"
            evalContT do
                onWord "LOGGED" (pure (AlterSetLogged True))
                onWord "UNLOGGED" (pure (AlterSetLogged False))
                lift (unexpectedHere "expected SCHEMA, LOGGED or UNLOGGED after ALTER TABLE ... SET")
    onWordTok "UPDATE" \tok -> do
        _ <- requireSupport (alterTableUpdateDelete . gramAlter) (locSpan tok) "ALTER TABLE ... UPDATE"
        assignments <- parseAssignmentList
        partitions <-
            fromMaybe [] <$> whenWord "IN" (expectWordCI "PARTITION" *> parseCommaSeparated parseExpr)
        _ <- expectWordCI "WHERE"
        AlterUpdate assignments partitions <$> parseExpr
    onWordTok "DELETE" \tok -> do
        _ <- requireSupport (alterTableUpdateDelete . gramAlter) (locSpan tok) "ALTER TABLE ... DELETE"
        partitions <-
            fromMaybe [] <$> whenWord "IN" (expectWordCI "PARTITION" *> parseCommaSeparated parseExpr)
        _ <- expectWordCI "WHERE"
        AlterDelete partitions <$> parseExpr
    onWordTok "ENABLE" (`pgRls` RlsEnable)
    onWordTok "DISABLE" (`pgRls` RlsDisable)
    onWordTok "FORCE" (`pgRls` RlsForce)
    onWordTok "NO" \tok -> evalContT do
        onWord "INHERIT" do
            _ <-
                requireSupport (alterTablePartitionInherit . gramAlter) (locSpan tok) "ALTER TABLE ... NO INHERIT"
            parent <- parseName
            validatePgRelationName parent
            pure (AlterNoInherit parent)
        lift (expectWordCI "FORCE" *> pgRls tok RlsNoForce)
    lift $
        currentWord >>= \case
            Nothing -> unexpectedHere "expected an ALTER TABLE action"
            Just (tok, raw) -> do
                optWords <- asksGrammar (alterTableOptionWords . gramAlter)
                if Set.member (asciiUpperBS raw) optWords
                    then AlterTableOption <$> parseTableOption
                    else throwParse ParseUnsupported (locSpan tok) ("unsupported ALTER TABLE action " <> decodeBS raw)
    where
        pgRls tok act = do
            _ <- requireSupport (alterTableRls . gramAlter) (locSpan tok) "ROW LEVEL SECURITY"
            expectWordsCI ["ROW", "LEVEL", "SECURITY"] $> AlterRowLevelSecurity act

parseAlterAdd :: P AlterAction
parseAlterAdd = evalContT do
    onWord "COLUMN" parseAlterAddColumns
    lift do
        mt <- peekToken
        case mt of
            Just TokLParen -> parseAlterAddColumns
            Just (TokWord _) ->
                currentHeadWord >>= \case
                    Just w
                        | wordIn ["CONSTRAINT", "PRIMARY", "FOREIGN", "CHECK", "UNIQUE", "FULLTEXT", "LIKE"] w -> do
                            (conditional, constraint) <- parseAlterTableConstraint
                            deferred <- whenWordTok "NOT" \tok -> do
                                _ <- requireSupport (alterTableConstraintValidation . gramAlter) (locSpan tok) "NOT VALID"
                                _ <- expectWordCI "VALID"
                                case locValue constraint of
                                    TableConstraintCheck {} -> pure ()
                                    TableConstraintForeignKey {} -> pure ()
                                    _ -> unexpectedUnsupported tok "NOT VALID on this constraint"
                            when
                                (conditional && isJust deferred)
                                (unexpectedHere "IF NOT EXISTS cannot be combined with NOT VALID")
                            pure
                                (if isJust deferred then AlterAddNotValid constraint else AlterAddConstraint conditional constraint)
                        | wordIn ["INDEX", "KEY"] w -> do
                            sp <- currentSpan
                            _ <- requireSupport (alterTableAddIndex . gramAlter) sp "ALTER TABLE ... ADD INDEX"
                            uncurry AlterAddIndex <$> parseAlterAddIndexBody
                    _ -> parseAlterAddColumns
            _ -> parseAlterAddColumns

parseAlterAddColumns :: P AlterAction
parseAlterAddColumns = do
    _ <- matchWordCI "COLUMN"
    ifNotExists <- parseIfNotExists
    mt <- peekToken
    case mt of
        Just TokLParen -> do
            cols <- parseParenList parseColumnDef
            pure (AlterAddColumn ifNotExists cols Nothing)
        _ -> do
            allowPos <- allowSupport (alterTableColumnPosition . gramAlter)
            col <- parseColumnDefWith (ColumnDefOpts allowPos True)
            pos <- if allowPos then parseOptionalColumnPosition else pure Nothing
            pure (AlterAddColumn ifNotExists [col] pos)

parseOptionalColumnPosition :: P (Maybe (Located ColumnPosition))
parseOptionalColumnPosition = evalContT do
    onWordTok "FIRST" \tok -> pure (Just (L (locSpan tok) ColumnPositionFirst))
    onWordTok "AFTER" \tok -> do
        col <- parseNamePart
        Just <$> locatedSpanning (locSpan tok) (ColumnPositionAfter col)
    pure Nothing

parseAlterAddIndexBody :: P (Maybe (Located NamePart), [Located IndexKeyPart])
parseAlterAddIndexBody = do
    _ <- matchAnyWordCI ["INDEX", "KEY"] >>= maybe (unexpectedHere "expected INDEX or KEY") pure
    name <- parseOptionalConstraintName
    keys <- parseConstraintKeyList
    pure (name, keys)

parseStoragePartition :: P StoragePartitionAction -> P AlterAction
parseStoragePartition action = expectWordCI "PARTITION" *> (AlterStoragePartition <$> parseExpr <*> action)

parsePgAttach :: Located Token -> P AlterAction
parsePgAttach tok = do
    _ <-
        requireSupport
            (alterTablePartitionInherit . gramAlter)
            (locSpan tok)
            "ALTER TABLE ... ATTACH PARTITION"
    _ <- expectWordCI "PARTITION"
    part <- parseName
    bound <- evalContT do
        onWord "DEFAULT" (pure PartitionBoundDefault)
        lift do
            _ <- expectWordsCI ["FOR", "VALUES"]
            parsePartitionBoundSpec
    pure (AlterAttachPartition part bound)

parsePgDetach :: Located Token -> P AlterAction
parsePgDetach tok = do
    _ <-
        requireSupport
            (alterTablePartitionInherit . gramAlter)
            (locSpan tok)
            "ALTER TABLE ... DETACH PARTITION"
    _ <- expectWordCI "PARTITION"
    part <- parseName
    concurrently <- isJust <$> matchWordCI "CONCURRENTLY"
    finalize <- isJust <$> matchWordCI "FINALIZE"
    pure (AlterDetachPartition part concurrently finalize)

parseAlterDrop :: P AlterAction
parseAlterDrop = evalContT do
    storage <- lift (allowSupport (alterTableStoragePartition . gramAlter))
    when
        storage
        (onWord "PARTITION" (AlterStoragePartition <$> parseExpr <*> pure StoragePartitionDrop))
    onWord "COLUMN" (AlterDropColumn <$> parseIfExists <*> parseNamePart <*> parseDropBehavior)
    onWord "CONSTRAINT" $
        AlterDropConstraint <$> parseIfExists <*> parseNamePart <*> parseDropBehavior
    onWord "INDEX" $
        AlterDropIndex <$> parseIfExists <*> parseNamePart <*> parseDropBehavior
    onWord "KEY" $
        AlterDropIndex <$> parseIfExists <*> parseNamePart <*> parseDropBehavior
    onWord "PRIMARY" $
        expectWordCI "KEY" $> AlterDropPrimaryKey
    onWord "FOREIGN" $
        expectWordCI "KEY" *> (AlterDropConstraint False <$> parseNamePart <*> parseDropBehavior)
    lift (AlterDropColumn <$> parseIfExists <*> parseNamePart <*> parseDropBehavior)

parseAlterRename :: P AlterAction
parseAlterRename = evalContT do
    allowConstraint <- lift (allowSupport (alterTableRenameConstraint . gramAlter))
    when allowConstraint $
        onWord
            "CONSTRAINT"
            (AlterRenameConstraint <$> parseNamePart <*> (expectWordCI "TO" *> parseNamePart))
    onWord "COLUMN" renameCol
    onWord "TO" (AlterRenameTable <$> parseName)
    lift renameCol
    where
        renameCol = AlterRenameColumn <$> parseNamePart <*> (expectWordCI "TO" *> parseNamePart)

-- PostgreSQL expects a signed integer token, not an expression.
-- Leave non-decimal spellings and out-of-range tokens unmodeled.
parseColumnStatsTarget :: P (Maybe Int)
parseColumnStatsTarget = evalContT do
    onWord "DEFAULT" (pure Nothing)
    lift do
        negative <- isJust <$> matchTok TokMinus
        unless negative (void (matchTok TokPlus))
        peekTok >>= \case
            Just (L _ (TokLiteral LitNumber raw))
                | BSC.length raw <= 10
                , Just (magnitude, rest) <- BSC.readInteger raw
                , BSC.null rest
                , magnitude <= 2147483647 ->
                    advanceTok $> Just (fromInteger (if negative then negate magnitude else magnitude))
            _ -> unexpectedHere "expected a decimal integer or DEFAULT after SET STATISTICS"

parseAlterColumn :: P AlterAction
parseAlterColumn = do
    _ <- matchWordCI "COLUMN"
    namePart <- parseNamePart
    action <- evalContT do
        onWord "SET" $ evalContT do
            onWord "DEFAULT" (AlterSetDefault <$> parseExpr)
            onWordTok "STATISTICS" \tok -> do
                _ <-
                    requireSupport (alterColumnStatistics . gramAlter) (locSpan tok) "ALTER COLUMN ... SET STATISTICS"
                AlterSetStatistics <$> parseColumnStatsTarget
            onWord "NOT" (expectWordCI "NULL" $> AlterSetNotNull)
            onWord "DATA" (expectWordCI "TYPE" *> parseAlterType)
            lift (expectWordCI "TYPE" *> parseAlterType)
        onWord "DROP" $ evalContT do
            onWord "DEFAULT" (pure AlterDropDefault)
            lift (expectWordsCI ["NOT", "NULL"] $> AlterDropNotNull)
        onWord "TYPE" parseAlterType
        onWordTok "ADD" \tok -> do
            _ <-
                requireSupport
                    (alterColumnGeneratedIdentity . gramAlter)
                    (locSpan tok)
                    "ALTER COLUMN ... ADD GENERATED AS IDENTITY"
            _ <- expectWordCI "GENERATED"
            isAlways <- evalContT do
                onWord "ALWAYS" (pure True)
                onWord "BY" (expectWordCI "DEFAULT" $> False)
                lift (unexpectedHere "expected ALWAYS or BY DEFAULT after GENERATED")
            expectWordsCI ["AS", "IDENTITY"]
            opts <- whenTok TokLParen (parseTableOptionList [] <* expectTok TokRParen)
            pure (AlterAddIdentity isAlways (maybe [] reverse opts))
        onWordTok "OPTIONS" \tok -> do
            _ <- requireSupport (alterColumnOptions . gramAlter) (locSpan tok) "ALTER COLUMN ... OPTIONS"
            AlterColumnOptions <$> parseParenList parseGenericOption
        lift (unexpectedHere "expected SET, DROP, TYPE, ADD, or OPTIONS after ALTER COLUMN name")
    pure (AlterAlterColumn namePart action)
    where
        parseAlterType = do
            ty <- parseTypeName
            usingExpr <- whenWordTok "USING" \tok -> do
                _ <-
                    requireSupport (alterColumnTypeUsing . gramAlter) (locSpan tok) "ALTER COLUMN ... TYPE ... USING"
                parseExpr
            pure (AlterType ty usingExpr)

parseGenericOption :: P (Located GenericOption)
parseGenericOption = withLocated do
    action <- fmap (\(L sp _, w) -> L sp (asciiUpperBS w)) <$> matchAnyWordCI ["ADD", "SET", "DROP"]
    optName <- parseNamePart
    val <- case fmap locValue action of
        Just "DROP" -> pure Nothing
        _ -> Just <$> parseExpr
    pure (GenericOption action optName val)

-- | Parse an optional @CASCADE@ or @RESTRICT@.
parseDropBehavior :: P (Maybe DropBehavior)
parseDropBehavior = evalContT do
    onWord "CASCADE" (pure (Just DropCascade))
    onWord "RESTRICT" (pure (Just DropRestrict))
    pure Nothing
