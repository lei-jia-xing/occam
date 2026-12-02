{- | DROP and ALTER statement parsers.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L2094,#L6916): https://www.postgresql.org/docs/18/sql-altertable.html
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
import Data.Foldable (traverse_)
import Data.Functor (void, ($>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Occam.Frontend.AST.DDL
import Occam.Frontend.AST.DML (Assignment (..))
import Occam.Frontend.AST.Expr
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.DDL.CreateTable (
    ColumnDefOpts (..),
    parseColumnDef,
    parseColumnDefWith,
    parseIfNotExists,
    parseOptionalOnCluster,
    parsePartitionBoundSpec,
    parseTableConstraint,
    parseTableOption,
    parseTableOptionList,
    validatePgRelationName,
 )
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query (parseQuery)
import Occam.Frontend.Span (Located (..), mergeSpan)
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
    pure (DropStmt (isJust tempTokOpt) (L objSpan dropObj) ifExists names onTable behavior syncFlag)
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
            "MACRO" -> step ObjMacro DropMacro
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

-- | Parse ALTER TABLE or ALTER VIEW with one or more actions.
parseAlter :: P (Located AlterStmt)
parseAlter = withLocated do
    _ <- expectWordCI "ALTER"
    objectKind <-
        matchAnyWordCI ["TABLE", "VIEW"] >>= \case
            Just (_, word)
                | asciiEqCI "VIEW" word -> do
                    sp <- currentSpan
                    _ <- requireSupport (alterView . gramAlter) sp "ALTER VIEW"
                    pure AlterObjectView
                | otherwise -> pure AlterObjectTable
            Nothing ->
                peekTok
                    >>= maybe
                        (unexpectedHere "expected TABLE or VIEW after ALTER")
                        (`unexpectedUnsupported` "only ALTER TABLE and ALTER VIEW are supported")
    ifExists <- parseIfExists
    only <- case objectKind of
        AlterObjectTable -> isJust <$> matchWordCI "ONLY"
        AlterObjectView -> pure False
    table <- parseName
    validatePgRelationName table
    parseOptionalOnCluster
    actions <- case objectKind of
        AlterObjectTable -> parseCommaSeparated parseAlterAction
        AlterObjectView -> (: []) <$> parseAlterViewAction
    settings <- case objectKind of
        AlterObjectTable ->
            fromMaybe [] <$> whenWordTok "SETTINGS" \tok -> do
                _ <-
                    requireSupport (tblOptSettings . tblOptions . gramTable) (locSpan tok) "ALTER TABLE ... SETTINGS"
                parseCommaSeparated parseSettingItem
        AlterObjectView -> pure []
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
        isPgStandaloneRename (L _ (AlterRenameTable _)) = True
        isPgStandaloneRename (L _ (AlterRenameColumn _ _)) = True
        isPgStandaloneRename _ = False

parseAlterViewAction :: P (Located AlterAction)
parseAlterViewAction = withLocated $ evalContT do
    onWordTok "RENAME" \tok -> do
        _ <- requireSupport (alterViewRename . gramAlter) (locSpan tok) "ALTER VIEW ... RENAME"
        evalContT do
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
    onWordTok "DETACH" \tok -> do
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
    onWordTok "INHERIT" \tok -> do
        _ <- requireSupport (alterTablePartitionInherit . gramAlter) (locSpan tok) "ALTER TABLE ... INHERIT"
        parent <- parseName
        validatePgRelationName parent
        pure (AlterInherit parent)
    onWordTok "OWNER" \tok -> do
        _ <- requireSupport (alterTableOwnerTo . gramAlter) (locSpan tok) "ALTER TABLE ... OWNER TO"
        expectWordCI "TO" *> (AlterOwnerTo <$> parseName)
    onWordTok "SET" \tok -> do
        _ <- requireSupport (alterTableSetLogged . gramAlter) (locSpan tok) "ALTER TABLE ... SET"
        evalContT do
            onWord "LOGGED" (pure (AlterSetLogged True))
            onWord "UNLOGGED" (pure (AlterSetLogged False))
            lift (unexpectedHere "expected LOGGED or UNLOGGED after ALTER TABLE ... SET")
    onWordTok "UPDATE" \tok -> do
        _ <- requireSupport (alterTableUpdateDelete . gramAlter) (locSpan tok) "ALTER TABLE ... UPDATE"
        assignments <- parseAlterAssignmentList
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

parseAlterAssignmentList :: P [Located Assignment]
parseAlterAssignmentList = parseCommaSeparated parseAlterAssignment

parseAlterAssignment :: P (Located Assignment)
parseAlterAssignment = withLocated do
    target <- parseName
    _ <- expectTok TokEq
    Assignment target <$> parseExpr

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
                            rejectAddOnlyColumn
                            AlterAddConstraint <$> parseTableConstraint
                        | wordIn ["INDEX", "KEY"] w -> do
                            rejectAddOnlyColumn
                            sp <- currentSpan
                            _ <- requireSupport (alterTableAddIndex . gramAlter) sp "ALTER TABLE ... ADD INDEX"
                            uncurry AlterAddIndex <$> parseAlterAddIndexBody
                    _ -> parseAlterAddColumns
            _ -> parseAlterAddColumns
    where
        rejectAddOnlyColumn = do
            addOnlyCol <- asksGrammar (alterTableAddOnlyColumn . gramAlter)
            when addOnlyCol $ do
                sp <- currentSpan
                throwParse
                    ParseUnsupported
                    sp
                    "dialect supports only ALTER TABLE ... ADD COLUMN"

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
    keys <- parseIndexKeyList
    pure (name, keys)

parseAlterDrop :: P AlterAction
parseAlterDrop = evalContT do
    onWord "COLUMN" (AlterDropColumn <$> parseIfExists <*> parseNamePart <*> parseDropBehavior)
    onWordTok "CONSTRAINT" \tok -> do
        rejectDropOnlyColumn tok
        AlterDropConstraint <$> parseIfExists <*> parseNamePart <*> parseDropBehavior
    onWordTok "INDEX" \tok -> do
        rejectDropOnlyColumn tok
        AlterDropIndex <$> parseIfExists <*> parseNamePart <*> parseDropBehavior
    onWordTok "KEY" \tok -> do
        rejectDropOnlyColumn tok
        AlterDropIndex <$> parseIfExists <*> parseNamePart <*> parseDropBehavior
    onWordTok "PRIMARY" \tok -> do
        rejectDropOnlyColumn tok
        expectWordCI "KEY" $> AlterDropPrimaryKey
    onWordTok "FOREIGN" \tok -> do
        rejectDropOnlyColumn tok
        expectWordCI "KEY" *> (AlterDropConstraint False <$> parseNamePart <*> parseDropBehavior)
    lift (AlterDropColumn <$> parseIfExists <*> parseNamePart <*> parseDropBehavior)
    where
        rejectDropOnlyColumn tok = do
            dropOnlyCol <- asksGrammar (alterTableDropOnlyColumn . gramAlter)
            when dropOnlyCol $
                throwParse
                    ParseUnsupported
                    (locSpan tok)
                    "dialect supports only ALTER TABLE ... DROP [COLUMN]"

parseAlterRename :: P AlterAction
parseAlterRename = evalContT do
    onWord "COLUMN" renameCol
    onWord "TO" (AlterRenameTable <$> parseName)
    lift renameCol
    where
        renameCol = AlterRenameColumn <$> parseNamePart <*> (expectWordCI "TO" *> parseNamePart)

parseAlterColumn :: P AlterAction
parseAlterColumn = do
    _ <- matchWordCI "COLUMN"
    namePart <- parseNamePart
    action <- evalContT do
        onWord "SET" $ evalContT do
            onWord "DEFAULT" (AlterSetDefault <$> parseExpr)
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
