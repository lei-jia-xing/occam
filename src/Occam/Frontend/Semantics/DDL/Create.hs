-- | Semantic fact extraction for DDL creation statements and table/constraint metadata.
module Occam.Frontend.Semantics.DDL.Create (
    implicitCommit,
    indexSchemaPlacement,
    indexRef,
    triggerRef,
    qualifyRename,
    referentialAction,
    foreignKey,
    constraintFromTable,
    nonUniqueIndexConstraint,
    columnDefinition,
    columnDefinitionTypeRefs,
    sqliteNullPolicy,
    tableDefinition,
    mysqlEngineOption,
    mysqlMergeTableBarrier,
    createTableFacts,
    createViewFacts,
    createIndexFacts,
    createTriggerFacts,
    createSequenceFacts,
    createSchemaFacts,
    createDatabaseFacts,
    createMacroFacts,
    createVirtualTableFacts,
    createRuleFacts,
    createPolicyFacts,
    createStatisticsFacts,
    createTypeFacts,
    createDomainFacts,
) where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable qualified as Foldable
import Data.List (unsnoc, (\\))
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    definitionName,
    foldIdentText,
    indexOwnerRef,
    nameFromAST,
    relationFromParts,
    relationRef,
    sliceSource,
    unitSource,
    unquoteNamePart,
    unsafeSliceSource,
 )
import Occam.Frontend.Lexer (
    LexResult (..),
    LiteralKind (LitString),
    Token (..),
    WordToken (..),
    asciiEqCI,
    isTriviaToken,
    lexSQL,
 )
import Occam.Frontend.Parser (ParsedScript (parsedScriptStatements), parseScript)
import Occam.Frontend.Parser.Core (parseParenList, runParser)
import Occam.Frontend.Parser.Expr (parseExpr)
import Occam.Frontend.Parser.Query (parseQueryIn)
import Occam.Frontend.Parser.Stmt (parseStatement)
import Occam.Frontend.Semantics.Expr (
    collectExprColParts,
    exprColumns,
    exprTypeNames,
    hasSyntacticSubquery,
    indexExprColumns,
 )
import Occam.Frontend.Semantics.Facts (
    appendFactBarriers,
    appendFactOps,
    defineOrBarrier,
    replaceFactBarriers,
 )
import Occam.Frontend.Semantics.Nested (analyzeNested, mergeNested)
import Occam.Frontend.Semantics.Pure (
    createViewPopulation,
    declaredColumnStorageFeatures,
    decodeStringLiteral,
    dedupPreserve,
    explicitDuckPeerFeatures,
    indexColumnIdent,
    sqliteDeclaredTypeName,
    typeNameCoreRefs,
 )
import Occam.Frontend.Semantics.Query (
    VisitorState (..),
    addUnmodeledBarriers,
    classifyQueryReadMode,
    defaultMacroCalls,
    extractViewLineage,
    provesConstantRowProjection,
    queryOutputColumns,
    queryOutputTypeBindings,
    runAnalysisVisitor,
    storedColumnReads,
    visitorDuckSequenceReadEffects,
    visitorFieldCandidates,
    visitorReads,
    visitorTypeNames,
    visitorViewReadEffects,
    visitorViewSources,
 )
import Occam.Frontend.Semantics.Query.Columns (
    bareResultQueryTail,
    isBasePlainSelect,
    isPlainTableRef,
    materializedOutputPeerFeatures,
    queryInsertProjection,
 )
import Occam.Frontend.Semantics.Query.Relations (
    relationQualifierMatches,
    relationVisible,
    resolveAlias,
    visitorRelations,
 )
import Occam.Frontend.Semantics.Query.Types (
    AliasTarget (AliasLocal),
    RelationUse (relFactor, relScope),
 )
import Occam.Frontend.Semantics.Sequence (
    SequenceEffect (SeqMariaNext, SeqWrite),
    SequenceState (..),
    pgDefaultSequence,
    sequenceExprEffect,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..), spanEnd, spanStart)
import Occam.Parser.Dialect (
    DialectProfile (..),
    IndexScopeRule (..),
    NamespaceRule (..),
    SemanticsProfile (..),
    TriggerScopeRule (..),
 )
import Occam.Parser.Types (SQLDialect (..))

-- | True when @stmt@ forces an implicit commit in MySQL/MariaDB.
implicitCommit :: AnalysisContext -> AST.Statement -> Bool
implicitCommit ctx stmt
    | not (semImplicitDdlCommit (dialectSemantics (ctxProfile ctx))) = False
    | otherwise = case stmt of
        AST.StatementCreate (L _ cr) -> case locValue (AST.createObject cr) of
            AST.CreateTableObject _ -> not (AST.createTemp cr)
            _ -> True
        AST.StatementDrop (L _ dr) -> not (AST.dropTemp dr)
        AST.StatementAlter _ -> True
        AST.StatementRenameTable _ -> True
        AST.StatementTruncate _ -> True
        AST.StatementGrant _ -> True
        AST.StatementLockTables _ -> True
        AST.StatementUnlockTables -> True
        AST.StatementAnalyze _ -> True
        AST.StatementOptimize _ -> True
        _ -> False

-- | This implementation models created indexes in the owning table's schema.
indexSchemaPlacement :: AnalysisContext -> Core.IndexSchemaPlacement
indexSchemaPlacement _ = Core.IndexTableSchema

-- | Choose a table-scoped MySQL/MariaDB index reference or a named index reference.
indexRef :: AnalysisContext -> Core.Name -> Maybe Core.NameRef -> Core.IndexRef
indexRef ctx name mTable
    | semIndexScope (dialectSemantics (ctxProfile ctx)) == IndexTableOwned
    , Just table <- mTable
    , Just lastPart <- listToMaybe (reverse (Core.nameParts name)) =
        Core.TableIndex table lastPart
    | otherwise = Core.NamedIndex name

-- | Choose PostgreSQL's table-scoped trigger reference or a standalone name.
triggerRef :: AnalysisContext -> Core.Name -> Core.NameRef -> Core.TriggerRef
triggerRef ctx name table
    | semTriggerScope (dialectSemantics (ctxProfile ctx)) == TriggerTableScoped
    , Just lastPart <- listToMaybe (reverse (Core.nameParts name)) =
        Core.TableTrigger table lastPart
    | otherwise = Core.NamedTrigger name

-- | Preserve the old schema prefix when a rename supplies only a new final name.
qualifyRename :: Core.Name -> Core.Name -> Core.Name
qualifyRename old new
    | [_] <- Core.nameParts new
    , Just (schemaParts, _) <- unsnoc (Core.nameParts old)
    , not (null schemaParts) =
        Core.Name (schemaParts ++ Core.nameParts new)
    | otherwise = new

-- | Convert an optional parsed foreign-key action, defaulting absence to NO ACTION.
referentialAction :: Maybe (Located AST.ForeignKeyAction) -> Core.ReferentialAction
referentialAction Nothing = Core.NoAction
referentialAction (Just (L _ act)) = case AST.foreignKeyActionKind act of
    AST.ForeignKeyCascade -> Core.Cascade
    AST.ForeignKeySetNull -> Core.SetNull
    AST.ForeignKeySetDefault -> Core.SetDefault
    AST.ForeignKeyRestrict -> Core.Restrict
    AST.ForeignKeyNoAction -> Core.NoAction

-- | Convert a parsed foreign-key reference when its parent name resolves.
foreignKey ::
    AnalysisContext -> AST.ForeignKeyRef -> Core.KeyColumns Core.Ident -> Maybe Core.ForeignKey
foreignKey ctx fk childCols = do
    parent <- relationRef ctx (locValue (AST.foreignKeyTable fk))
    let parentCols = fmap (fmap (canonicalIdent ctx IdentColumn . locValue)) (AST.foreignKeyRefKey fk)
        -- PostgreSQL implies DEFERRABLE from INITIALLY DEFERRED.
        -- SQLite requires both, and DuckDB does not defer FK checks.
        deferred = AST.foreignKeyInitially fk == Just AST.ForeignKeyInitiallyDeferred
        deferrable = fromMaybe (ctxDialect ctx == PostgreSQL && deferred) (AST.foreignKeyDeferrable fk)
    pure
        Core.ForeignKey
            { Core.foreignKeyName = Nothing
            , Core.foreignKeyChildKey = childCols
            , Core.foreignKeyInline = False
            , Core.foreignKeyParent = parent
            , Core.foreignKeyParentBinding =
                if ctxDialect ctx `elem` [PostgreSQL, DuckDB, MySQL, MariaDB]
                    then Core.BindParentAtDefinition
                    else Core.ParentByName
            , Core.foreignKeyParentKey = parentCols
            , Core.foreignKeyOnDelete = referentialAction (AST.foreignKeyOnDelete fk)
            , Core.foreignKeyOnUpdate = referentialAction (AST.foreignKeyOnUpdate fk)
            , Core.foreignKeyNotValid = False
            , Core.foreignKeyDeferrable = deferrable
            , Core.foreignKeyInitiallyDeferred =
                deferred && deferrable && ctxDialect ctx `elem` [SQLite, PostgreSQL]
            }

sqliteNullPolicy :: AST.ColumnConflictAction -> Core.SqliteNullPolicy
sqliteNullPolicy = \case
    AST.ColumnConflictIgnore -> Core.SkipNull
    AST.ColumnConflictReplace -> Core.ReplaceNull
    AST.ColumnConflictRollback -> Core.RejectNull Core.SqliteRollback
    AST.ColumnConflictFail -> Core.RejectNull Core.SqliteFail
    AST.ColumnConflictAbort -> Core.RejectNull Core.SqliteAbort

-- Bind only complete declaration-local paths. DuckDB consumes a table
-- qualifier first, then the physical column, then any struct fields.
data CheckScope = CheckScope !Core.Ident !(Set.Set Core.Ident)

checkConstraint ::
    AnalysisContext ->
    Maybe CheckScope ->
    Maybe Core.Ident ->
    Maybe Core.Ident ->
    Located AST.Expr ->
    Core.Constraint
checkConstraint ctx scope owner name locatedExpr@(L _ expr) =
    Core.CheckConstraint name columns Core.ConstraintValid (storedColumnReads ctx locatedExpr) binding
    where
        (columns, binding)
            | Just (CheckScope table declared) <- scope
            , Just paths <- collectExprColParts ctx expr
            , Just roots <- traverse (physicalRoot table declared) paths =
                (dedupPreserve roots, Core.DuckDBBoundCheck)
            | ctxDialect ctx == SQLite
            , Just column <- owner =
                (exprColumns ctx expr, Core.SQLiteColumnCheck column)
            | otherwise = (exprColumns ctx expr, Core.TableCheck)
        physicalRoot table declared parts = do
            let path = map (canonicalIdent ctx IdentColumn) parts
            root <- case path of
                qualifier : column : _ | qualifier == table -> Just column
                _ -> listToMaybe path
            if Set.member root declared then Just root else Nothing

-- | Convert supported table constraints; unsupported/unresolved forms yield 'Nothing'.
constraintFromTable ::
    AnalysisContext -> Maybe CheckScope -> AST.TableConstraint -> Maybe Core.Constraint
constraintFromTable ctx scope = \case
    AST.TableConstraintPrimaryKey opts keys ->
        Core.PrimaryKeyConstraint (optName opts) <$> keyColumns keys
    AST.TableConstraintUnique opts keys
        -- MySQL allows functional parts in inline unique indexes. Their
        -- inputs arbitrate conflicts but are not themselves a UNIQUE tuple.
        | ctxDialect ctx == MySQL
        , any (isNothing . indexColumnIdent ctx . locValue) keys ->
            Just $
                Core.IndexConstraint
                    (optName opts)
                    (dedupPreserve (concatMap (keyInputs . locValue) keys))
                    Core.IndexUnique
        | otherwise ->
            Core.UniqueConstraint (optName opts) <$> keyColumns keys
    AST.TableConstraintForeignKey opts cols (L _ fkRef) -> do
        let childCols = fmap (canonicalIdent ctx IdentColumn . locValue) cols
        fk <- foreignKey ctx fkRef childCols
        let fk' = fk {Core.foreignKeyName = optName opts}
        Just (Core.ForeignKeyConstraint fk')
    AST.TableConstraintCheck mName e ->
        Just (checkConstraint ctx scope Nothing (fmap (canonicalIdent ctx IdentOther . locValue) mName) e)
    AST.TableConstraintIndex opts keys ->
        Just (nonUniqueIndexConstraint ctx (AST.constraintName opts <|> AST.constraintIndexName opts) keys)
    AST.TableConstraintUsingIndex mName isPrimary (L _ idxPart) ->
        Just $
            Core.UsingIndexConstraint
                (fmap (canonicalIdent ctx IdentOther . locValue) mName)
                (canonicalIdent ctx IdentOther idxPart)
                (if isPrimary then Core.PrimaryIndex else Core.SecondaryIndex)
                (indexSchemaPlacement ctx)
    AST.TableConstraintLike _ _ -> Nothing
    where
        keyColumns (Core.EqualityColumns keys) =
            Just (Core.EqualityColumns (mapMaybe (indexColumnIdent ctx . locValue) keys))
        keyColumns keys@Core.TemporalColumns {} = traverse (indexColumnIdent ctx . locValue) keys
        optName opts = fmap (canonicalIdent ctx IdentOther . locValue) (AST.constraintName opts)
        keyInputs part = case indexColumnIdent ctx part of
            Just col -> [col]
            Nothing -> exprColumns ctx (locValue (AST.indexKeyExpr part))

-- | Normalize a column and its inline constraints into catalog schema metadata.
columnDefinition ::
    AnalysisContext -> Maybe CheckScope -> AST.ColumnDef -> (Core.ColumnDef, [Core.Constraint])
columnDefinition ctx scope col =
    let colName = canonicalIdent ctx IdentColumn (locValue (AST.columnName col))
        (notNull, defaultKind, generated, cons) =
            Foldable.foldl'
                (step colName Nothing)
                (False, typeDefault, False, [])
                (AST.columnConstraints col)
     in ( Core.ColumnDef
            { Core.columnName = colName
            , Core.columnNotNull = notNull
            , Core.columnDefault = defaultKind
            , Core.columnGenerated = generated
            , Core.columnValueInputs = valueInputs
            , Core.columnStorageFeatures = storageFeatures ++ automaticUpdate
            }
        , reverse cons
        )
    where
        storageFeatures
            | ctxDialect ctx == DuckDB
            , Nothing <- AST.columnType col
            , [expr] <- mapMaybe (generatedExpression . locValue) (AST.columnConstraints col) =
                explicitDuckPeerFeatures ctx expr
            | otherwise = declaredColumnStorageFeatures ctx (locValue <$> AST.columnType col)
        automaticUpdate =
            [ Core.AutoUpdateOnRowChange
            | ctxDialect ctx `elem` [MySQL, MariaDB]
            , any (hasOnUpdate . locValue) (AST.columnConstraints col)
            ]
        hasOnUpdate = \case
            AST.ColumnConstraintNamed _ inner -> hasOnUpdate inner
            AST.ColumnConstraintOnConflict inner _ -> hasOnUpdate inner
            AST.ColumnConstraintOnUpdate _ -> True
            _ -> False
        generatedExpression = \case
            AST.ColumnConstraintNamed _ inner -> generatedExpression inner
            AST.ColumnConstraintOnConflict inner _ -> generatedExpression inner
            AST.ColumnConstraintGenerated _ (L _ expr) -> Just expr
            _ -> Nothing

        -- Only unqualified shorthands allocate. MySQL-family SERIAL
        -- owns a table counter, not a PostgreSQL sequence.
        typeDefault = case locValue <$> AST.columnType col of
            Just (AST.TypeName [L _ part] [] [] 0)
                | ctxDialect ctx == PostgreSQL
                , canonicalIdent ctx IdentOther part
                    `elem` map Core.Ident ["smallserial", "serial2", "serial", "serial4", "bigserial", "serial8"] ->
                    Core.OwnedSequenceDefault
                | ctxDialect ctx `elem` [MySQL, MariaDB]
                , asciiEqCI "SERIAL" (TE.encodeUtf8 (unquoteNamePart part)) ->
                    Core.AutoIncrementDefault
            _ -> Core.NoColumnDefault
        identityDefault
            | ctxDialect ctx == PostgreSQL = Core.OwnedSequenceDefault
            | otherwise = Core.ValueDefault
        -- Only expression-bearing GENERATED AS nodes and row-dependent
        -- defaults read local columns. Identity and row-period forms do not.
        valueInputs =
            dedupPreserve (concatMap (inputColumns . locValue) (AST.columnConstraints col))
        inputColumns = \case
            AST.ColumnConstraintNamed _ inner -> inputColumns inner
            AST.ColumnConstraintOnConflict inner _ -> inputColumns inner
            AST.ColumnConstraintGenerated _ (L _ expr) -> exprColumns ctx expr
            AST.ColumnConstraintDefault (L _ expr)
                | ctxDialect ctx `elem` [MySQL, MariaDB] -> exprColumns ctx expr
            _ -> []
        stored timing expr = case storedColumnReads ctx expr of
            effects | not (Set.null effects) -> Core.StoredReadDefault timing effects
            _ -> Core.ValueDefault
        step colName mConstraintName acc@(nn, hd, gen, cons) (L _ cc) = case cc of
            AST.ColumnConstraintNamed (L _ namePart) inner ->
                step colName (Just (canonicalIdent ctx IdentOther namePart)) acc (L (ByteSpan 0 0) inner)
            AST.ColumnConstraintOnConflict AST.ColumnConstraintNotNull (L _ action) ->
                ( True
                , hd
                , gen
                , Core.ColumnConflictConstraint mConstraintName colName (Core.OnNull (sqliteNullPolicy action)) : cons
                )
            AST.ColumnConstraintOnConflict inner (L _ action) ->
                let keyEffect = case action of
                        AST.ColumnConflictIgnore -> [Core.SkipDuplicate]
                        AST.ColumnConflictReplace -> [Core.ReplaceDuplicate]
                        _ -> []
                    effects = case inner of
                        AST.ColumnConstraintPrimaryKey {} -> keyEffect
                        AST.ColumnConstraintUnique -> keyEffect
                        _ -> []
                    rules = map (Core.ColumnConflictConstraint Nothing colName) effects
                 in step colName mConstraintName (nn, hd, gen, rules ++ cons) (L (ByteSpan 0 0) inner)
            AST.ColumnConstraintNotNull
                | ctxDialect ctx == SQLite ->
                    ( True
                    , hd
                    , gen
                    , Core.ColumnConflictConstraint
                        mConstraintName
                        colName
                        (Core.OnNull (Core.RejectNull Core.SqliteAbort))
                        : cons
                    )
                | otherwise -> (True, hd, gen, cons)
            AST.ColumnConstraintAutoIncrement
                | ctxDialect ctx `elem` [MySQL, MariaDB] -> (nn, Core.AutoIncrementDefault, gen, cons)
            AST.ColumnConstraintDefault arg@(L _ expr)
                | ctxDialect ctx == DuckDB
                , Just (SeqWrite ref) <- sequenceExprEffect ctx expr ->
                    (nn, Core.BoundSequenceDefault ref, gen, cons)
                | ctxDialect ctx == MariaDB
                , Just (SeqMariaNext ref) <- sequenceExprEffect ctx expr ->
                    (nn, Core.LateMariaSequenceDefault ref, gen, cons)
                | Just (timing, ref) <- pgDefaultSequence ctx expr ->
                    (nn, Core.PgSequenceDefault timing ref, gen, cons)
                | calls@(_ : _) <- defaultMacroCalls ctx arg -> (nn, Core.DuckMacroDefault calls, gen, cons)
                | let effects = storedColumnReads ctx arg
                , not (Set.null effects) ->
                    (nn, Core.StoredReadDefault Core.OnInsert effects, gen, namedColumn Core.DroppableColumnConstraint)
                | hd == Core.AutoIncrementDefault -> (nn, hd, gen, namedColumn Core.DroppableColumnConstraint)
                | otherwise -> (nn, Core.ValueDefault, gen, namedColumn Core.DroppableColumnConstraint)
            AST.ColumnConstraintGenerated _ expr
                | ctxDialect ctx == DuckDB -> (nn, stored Core.OnRead expr, True, cons)
                | otherwise -> (nn, Core.ValueDefault, True, namedColumn Core.DroppableColumnConstraint)
            AST.ColumnConstraintCollate _ ->
                (nn, hd, gen, namedColumn Core.DroppableColumnConstraint)
            AST.ColumnConstraintNull ->
                (nn, hd, gen, namedColumn Core.FixedColumnConstraint)
            AST.ColumnConstraintGeneratedRow _ -> (nn, Core.ValueDefault, True, cons)
            AST.ColumnConstraintIdentity _ _ -> (nn, identityDefault, True, cons)
            AST.ColumnConstraintEphemeral mDef -> (nn, if isJust mDef then Core.ValueDefault else hd, gen, cons)
            AST.ColumnConstraintMaterialized expr -> (nn, stored Core.OnInsert expr, True, cons)
            AST.ColumnConstraintAlias expr -> (nn, stored Core.OnRead expr, True, cons)
            AST.ColumnConstraintPrimaryKey _ ->
                ( nn || ctxDialect ctx /= SQLite
                , hd
                , gen
                , Core.PrimaryKeyConstraint mConstraintName (Core.EqualityColumns [colName]) : cons
                )
            AST.ColumnConstraintKey ->
                (True, hd, gen, Core.PrimaryKeyConstraint mConstraintName (Core.EqualityColumns [colName]) : cons)
            AST.ColumnConstraintUnique ->
                (nn, hd, gen, Core.UniqueConstraint mConstraintName (Core.EqualityColumns [colName]) : cons)
            AST.ColumnConstraintReferences (L _ fkRef) ->
                maybe
                    acc
                    ( \fk ->
                        ( nn
                        , hd
                        , gen
                        , Core.ForeignKeyConstraint fk {Core.foreignKeyName = mConstraintName, Core.foreignKeyInline = True}
                            : cons
                        )
                    )
                    (foreignKey ctx fkRef (Core.EqualityColumns [colName]))
            AST.ColumnConstraintCheck e ->
                (nn, hd, gen, checkConstraint ctx scope (Just colName) mConstraintName e : cons)
            _ -> acc
            where
                namedColumn retention =
                    [ Core.NamedColumnConstraint name colName retention
                    | ctxDialect ctx == SQLite
                    , Just name <- [mConstraintName]
                    ]
                        ++ cons

-- SQLite makes boolean-looking result names positional in a view or
-- CTAS. Normalize before the duplicate-name guard: a written column2
-- can collide with an implicit column2. Declared table columns are not
-- result names and keep their original spelling.
catalogResultNames :: AnalysisContext -> [Core.Ident] -> [Core.Ident]
catalogResultNames ctx
    | ctxDialect ctx == SQLite = zipWith positional [1 :: Int ..]
    | otherwise = id
    where
        positional n col
            | col `elem` [Core.Ident "true", Core.Ident "false"] = Core.Ident ("column" <> T.pack (show n))
            | otherwise = col

-- | Build a normalized table definition, returning 'Nothing' for an unresolvable name.
tableDefinition ::
    AnalysisContext ->
    AST.CreateStmt ->
    AST.CreateTable ->
    [Core.ReadFact] ->
    [Core.TableLike] ->
    Maybe Core.NameRef ->
    [Core.NameRef] ->
    Maybe Core.TableDef
tableDefinition ctx createStmt ct sources like partitionParent inheritParents = do
    (name, temporary) <-
        definitionName ctx (AST.createTemp createStmt) (locValue (AST.createTableName ct))
    let (revCols, revCons) = Foldable.foldl' stepElem ([], []) (AST.createTableElements ct)
        cons = reverse revCons
        (sqliteStorage, required) = sqliteTableStorage ctx ct cons
        cols0
            | ctxDialect ctx == SQLite = map (markNotNull required) (reverse revCols)
            | otherwise = reverse revCols
        cols =
            if null cols0
                then maybe [] (ctasColumns . locValue) (AST.createTableAs ct)
                else cols0
        rollbackPolicy = case mysqlEngineRollback ctx ct of
            Just NonTransactionalEngine
                | temporary -> Just Core.KeepDefinitionAndRows
                | otherwise -> Just Core.RollbackDefinitionKeepRows
            Just TransactionalEngine
                | temporary -> Just Core.KeepDefinitionRollbackRows
            Nothing | ctxDialect ctx `elem` [MySQL, MariaDB] -> Nothing
            _ -> Just (tableRollbackPolicyFor ctx temporary)
    pure
        Core.TableDef
            { Core.tableName = name
            , Core.tableTemporary = temporary
            , Core.tableRollbackPolicy = rollbackPolicy
            , Core.tableColumns = cols
            , Core.tableConstraints = cons
            , Core.tableSources = sources
            , Core.tableFromQuery = isJust (AST.createTableAs ct)
            , Core.tableQueryTypeReferences =
                maybe [] (queryOutputTypeBindings ctx (map Core.columnName cols) . locValue) (AST.createTableAs ct)
            , Core.tableLike = like
            , Core.tablePartitionParent = partitionParent
            , Core.tableInheritParents = inheritParents
            , Core.tableOnCommit = tableOnCommitClause createStmt ct
            , Core.tableIfNotExists = AST.createTableIfNotExists ct
            , Core.tableOrReplace = AST.createOrReplace createStmt
            , Core.tableSqliteStorage = if ctxDialect ctx == SQLite then Just sqliteStorage else Nothing
            , Core.tableStorageReadOrigin = tableStorageReadOrigin ctx ct
            , Core.tableCheckAlterPolicy = tableCheckAlterPolicy ctx ct
            , Core.tableWritesMayChangeLayout = isJust (AST.createTablePartitionInterval ct)
            , Core.tableKeyColumns = clickHouseKeyColumns ctx ct
            , Core.tableSqliteVirtualModule = Nothing
            }
    where
        ctasColumns query =
            let peerFeatures = materializedOutputPeerFeatures ctx query
                names = maybe [] (catalogResultNames ctx) (queryOutputColumns ctx query)
             in [ Core.ColumnDef name False Core.NoColumnDefault False [] (fromMaybe [] (lookup name peerFeatures))
                | name <- names
                ]
        markNotNull required col
            | Set.member (Core.columnName col) required = col {Core.columnNotNull = True}
            | otherwise = col
        checkScope
            | ctxDialect ctx == DuckDB
            , null like
            , isNothing (AST.createTableAs ct)
            , Just (_, L _ owner) <- unsnoc (AST.nameParts (locValue (AST.createTableName ct)))
            , let names = [canonicalIdent ctx IdentColumn (locValue (AST.columnName col)) | col <- physical]
            , let declared = Set.fromList names
            , Set.size declared == length names =
                Just (CheckScope (canonicalIdent ctx IdentRelation owner) declared)
            | otherwise = Nothing
        physical =
            [ col
            | L _ (AST.TableElementColumn (L _ col)) <- AST.createTableElements ct
            , not (any (generated . locValue) (AST.columnConstraints col))
            ]
        generated (AST.ColumnConstraintNamed _ inner) = generated inner
        generated AST.ColumnConstraintGenerated {} = True
        generated _ = False
        stepElem (colsAcc, consAcc) (L _ el) = case el of
            AST.TableElementColumn (L _ cdef) ->
                let (c, ccons) = columnDefinition ctx checkScope cdef
                 in (c : colsAcc, reverse ccons ++ consAcc)
            AST.TableElementConstraint (L _ tc) ->
                maybe (colsAcc, consAcc) (\c -> (colsAcc, c : consAcc)) (constraintFromTable ctx checkScope tc)
            _ -> (colsAcc, consAcc)

{- | SQLite permits NULL in an ordinary rowid table's primary key,
except when a single INTEGER key is an alias for the rowid.
https://www.sqlite.org/lang_createtable.html#rowid
-}
sqliteTableStorage ::
    AnalysisContext ->
    AST.CreateTable ->
    [Core.Constraint] ->
    (Core.SqliteTableStorage, Set.Set Core.Ident)
sqliteTableStorage ctx table constraints = (Core.SqliteTableStorage layout strict, required)
    where
        primaryKeys = [keys | Core.PrimaryKeyConstraint _ (Core.EqualityColumns keys) <- constraints]
        options = map (tableOptionWords . locValue) (AST.createTableOptions table)
        strict = ["STRICT"] `elem` options
        layout
            | ["WITHOUT", "ROWID"] `elem` options = Core.SqliteWithoutRowidTable
            | [[key]] <- primaryKeys
            , any (isRowidAlias key . locValue) (AST.createTableElements table) =
                Core.SqliteRowidAliasTable
            | otherwise = Core.SqliteRowidTable
        required = case primaryKeys of
            [keys]
                | strict || layout /= Core.SqliteRowidTable -> Set.fromList keys
            _ -> Set.empty
        isRowidAlias key (AST.TableElementColumn (L _ col)) =
            canonicalIdent ctx IdentColumn (locValue (AST.columnName col)) == key
                && isIntegerType (locValue <$> AST.columnType col)
                && not (any (inlinePrimaryKeyDesc . locValue) (AST.columnConstraints col))
        isRowidAlias _ _ = False
        isIntegerType (Just ty) =
            null (AST.typeNameArgs ty) && sqliteDeclaredTypeName ty == Just "integer"
        isIntegerType Nothing = False

        -- Inline PRIMARY KEY DESC is the exception; PRIMARY KEY (k DESC)
        -- as a table constraint still aliases the rowid.
        inlinePrimaryKeyDesc = \case
            AST.ColumnConstraintNamed _ inner -> inlinePrimaryKeyDesc inner
            AST.ColumnConstraintOnConflict inner _ -> inlinePrimaryKeyDesc inner
            AST.ColumnConstraintPrimaryKey (Just AST.SortDescending) -> True
            _ -> False

tableRollbackPolicyFor :: AnalysisContext -> Bool -> Core.TableRollbackPolicy
tableRollbackPolicyFor ctx temporary =
    Core.tableRollbackFromTransactional
        (semTableTransactional (dialectSemantics (ctxProfile ctx)) temporary)

data MySqlEngineRollback = TransactionalEngine | NonTransactionalEngine | UnknownEngine

-- Omission is distinct from an explicit but unmodeled engine.
mysqlEngineRollback :: AnalysisContext -> AST.CreateTable -> Maybe MySqlEngineRollback
mysqlEngineRollback ctx ct
    | ctxDialect ctx `notElem` [MySQL, MariaDB] = Nothing
    | otherwise = case engineOptions of
        [] -> Nothing
        [opt] -> Just (engineRollback opt)
        _ -> Just UnknownEngine
    where
        engineOptions = [opt | L _ opt <- AST.createTableOptions ct, tableOptionWords opt == ["ENGINE"]]

mysqlEngineOption :: AST.TableOption -> Bool
mysqlEngineOption opt =
    tableOptionWords opt == ["ENGINE"] && case engineRollback opt of
        UnknownEngine -> False
        _ -> True

engineRollback :: AST.TableOption -> MySqlEngineRollback
engineRollback opt = case tableEngineOptionName opt of
    Just "innodb" -> TransactionalEngine
    Just "myisam" -> NonTransactionalEngine
    Just "memory" -> NonTransactionalEngine
    _ -> UnknownEngine

tableEngineOptionName :: AST.TableOption -> Maybe Text
tableEngineOptionName opt = T.toCaseFold <$> (AST.tableOptionValue opt >>= engineName . locValue)
    where
        engineName (AST.ExprColumn (L _ (AST.Name [L _ part]))) = Just (unquoteNamePart part)
        engineName (AST.ExprLiteral literal) = decodeStringLiteral literal
        engineName _ = Nothing

-- MERGE routes both reads and writes through live MyISAM member names.
-- Preserve the history rather than assume that a storage table owns its rows.
mysqlMergeTableBarrier :: AnalysisContext -> [AST.TableOption] -> Maybe Core.ScopedBarrier
mysqlMergeTableBarrier ctx opts
    | ctxDialect ctx `elem` [MySQL, MariaDB]
    , mayRoute =
        Just
            ( Core.ScopedBarrier
                Core.GlobalScope
                Core.MySQLMergeTableBarrier
                (Just "unmodeled MERGE member routing")
            )
    | otherwise = Nothing
    where
        -- MyISAM also accepts UNION and INSERT_METHOD, but ignores them.
        -- Without an explicit engine the active default or ALTER target may route.
        memberOptions = any ((`elem` [["UNION"], ["INSERT_METHOD"]]) . tableOptionWords) opts
        mayRoute = case filter ((== ["ENGINE"]) . tableOptionWords) opts of
            [] -> memberOptions
            engines -> any mayMerge engines
        mayMerge opt =
            tableEngineOptionName opt `elem` [Just "merge", Just "mrg_myisam"]
                -- An unavailable engine can substitute the session default.
                || ( memberOptions && case engineRollback opt of
                        UnknownEngine -> True
                        _ -> False
                   )

tableOptionWords :: AST.TableOption -> [Text]
tableOptionWords = map (T.toUpper . unquoteNamePart . locValue) . AST.tableOptionName

tableOnCommitClause :: AST.CreateStmt -> AST.CreateTable -> Maybe Core.OnCommitClause
tableOnCommitClause createStmt table =
    go (concatMap (tableOptionWords . locValue) (AST.createTableOptions table))
    where
        -- A normal CREATE can become temporary in pg_temp; CTAS checks
        -- the written persistence, before creation can promote it.
        allowsTempOwner =
            not (AST.createUnlogged createStmt)
                && (AST.createTemp createStmt || isNothing (AST.createTableAs table))
        clause action = Just (Core.OnCommitClause action allowsTempOwner)
        go ("ON" : "COMMIT" : "DELETE" : "ROWS" : _) = clause (Just Core.OnCommitDeleteRows)
        go ("ON" : "COMMIT" : "DROP" : _) = clause (Just Core.OnCommitDrop)
        go ("ON" : "COMMIT" : "PRESERVE" : "ROWS" : _) = clause Nothing
        go (_ : rest) = go rest
        go [] = Nothing

-- | Extract CREATE TABLE facts, including schema reads and evaluated CTAS effects.
createTableFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.CreateStmt ->
    AST.CreateTable ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createTableFacts analyzeStmt ctx visitor createStmt ct baseFacts =
    let partParent =
            AST.createTablePartitionOf ct
                >>= relationRef ctx . locValue . AST.tablePartitionParent . locValue
        unmodeledPart = isJust (AST.createTablePartitionOf ct) && isNothing partParent
        (inheritParents, unmodeledInherit) = extractInheritParents (AST.createTableOptions ct)
        parentBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownDDLBarrier
                (Just "unmodeled inherited or partitioned table effects")
            | unmodeledPart || unmodeledInherit
            ]
        mergeEngineBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnmodeledMergeEngineSourcesBarrier
                (Just "ClickHouse Merge reads dynamically matched tables")
            | ctxDialect ctx == ClickHouse
            , Just engine <- [AST.createTableEngine ct]
            , unquoteNamePart (locValue (AST.tableEngineName engine)) == "Merge"
            ]
        mysqlMergeBarriers = maybeToList (mysqlMergeTableBarrier ctx (map locValue (AST.createTableOptions ct)))
        unknownEngineBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnmodeledStorageEngineRollbackBarrier
                (Just "unmodeled row rollback behavior for explicit storage engine")
            | Just UnknownEngine <- [mysqlEngineRollback ctx ct]
            ]
        populate = AST.createTableWithData ct /= Just False
        -- In DuckDB, WITH NO DATA suppresses the result rows, not the
        -- modifying CTEs. PostgreSQL skips both. Keep the outer projection
        -- unevaluated: only the writers contribute nested effects.
        nested
            | populate || ctxDialect ctx == DuckDB =
                maybe [] (analyzeNested analyzeStmt ctx False . AST.StatementQuery) (AST.createTableAs ct)
            | otherwise = []
        excluded = [locSpan (AST.createTableName ct)]
        -- A writer can consume an earlier CTE. Conservatively retain its
        -- input data as well as the writer's own direct relation reads.
        readsData = populate || vsCteCopyTo visitor || not (null nested)
        sourceMode = if readsData then Core.ReadData else Core.ReadSchema
        sources0 = visitorReads visitor excluded sourceMode
        likeClauses =
            [ (relationRef ctx likeName, likeOptions)
            | L _ (AST.TableElementConstraint (L _ (AST.TableConstraintLike (L _ likeName) likeOptions))) <-
                AST.createTableElements ct
            ]
        likes =
            [ Core.TableLike ref (tableLikePolicy ctx options)
            | (Just ref, options) <- likeClauses
            ]
                ++ [ Core.TableLike
                        ref
                        (if ctxDialect ctx == ClickHouse then Core.LikeStoredReadSnapshot else Core.LikeDependencyOnly)
                   | Just source <- [AST.createTableStructureSource ct]
                   , Just ref <- [relationRef ctx (locValue source)]
                   ]
        likeBarriers =
            [ Core.ScopedBarrier Core.GlobalScope Core.UnknownDDLBarrier (Just "unmodeled LIKE source")
            | any (isNothing . fst) likeClauses
            ]
        parentSources =
            [ Core.ReadFact ref Core.ReadSchema [] False
            | ref <- maybeToList partParent ++ inheritParents
            ]
        sources = sources0 ++ parentSources
        ctasTypeOps =
            [ Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False)
            | isJust (AST.createTableAs ct)
            , nm <- dedupPreserve (visitorTypeNames visitor)
            ]
        (ddlOps, ddlBarriers) =
            tableCatalogEffects ctx createStmt ct sources likes partParent inheritParents
        barriers' =
            addUnmodeledBarriers
                (visitor {vsDuckDBTableSample = readsData && vsDuckDBTableSample visitor})
                excluded
                ( Core.factBarriers baseFacts
                    ++ parentBarriers
                    ++ likeBarriers
                    ++ mergeEngineBarriers
                    ++ mysqlMergeBarriers
                    ++ unknownEngineBarriers
                    ++ ddlBarriers
                )
     in mergeNested (appendFactOps (ddlOps ++ ctasTypeOps) (replaceFactBarriers barriers' baseFacts)) nested
    where
        extractInheritParents opts =
            foldr
                step
                ([], False)
                [ e
                | L _ opt <- opts
                , map (T.toUpper . unquoteNamePart . locValue) (AST.tableOptionName opt) == ["INHERITS"]
                , Just (L _ val) <- [AST.tableOptionValue opt]
                , e <- unwrapExprList val
                ]
            where
                unwrapExprList (AST.ExprTuple es) = map locValue es
                unwrapExprList (AST.ExprParen (L _ e)) = [e]
                unwrapExprList e = [e]
                step (AST.ExprColumn (L _ name)) (acc, failed) =
                    maybe (acc, True) (\ref -> (ref : acc, failed)) (relationRef ctx name)
                step _ (acc, _) = (acc, True)

-- PostgreSQL snapshots names and type references even for bare LIKE.
-- Optional copied objects and executable expressions are not modeled here.
tableLikePolicy :: AnalysisContext -> [Located AST.TableLikeOption] -> Core.TableLikePolicy
tableLikePolicy ctx options
    | ctxDialect ctx == MySQL = Core.LikeKeySnapshot Core.CheckLikeSourceFirst
    | ctxDialect ctx == MariaDB = Core.LikeKeySnapshot Core.CheckLikeSourceOnCreate
    | ctxDialect ctx /= PostgreSQL = Core.LikeDependencyOnly
    | Set.null (Foldable.foldl' apply Set.empty options) = Core.LikeColumnSnapshot
    | otherwise = Core.LikeOpaqueSnapshot
    where
        apply enabled (L _ (AST.TableLikeOption include (L _ option)))
            | option == "ALL" = if include then allOptions else Set.empty
            | include = Set.insert option enabled
            | otherwise = Set.delete option enabled
        allOptions =
            Set.fromList
                [ "COMMENTS"
                , "COMPRESSION"
                , "CONSTRAINTS"
                , "DEFAULTS"
                , "GENERATED"
                , "IDENTITY"
                , "INDEXES"
                , "STATISTICS"
                , "STORAGE"
                ]

tableStorageReadOrigin :: AnalysisContext -> AST.CreateTable -> Maybe Core.StorageReadOrigin
tableStorageReadOrigin ctx ct
    | ctxDialect ctx /= ClickHouse = Nothing
    | Just engine <- AST.createTableEngine ct =
        let part = AST.tableEngineName engine
            spelling = AST.namePartRaw (locValue part)
         in -- MergeTree table layout clauses share the opaque engine span;
            -- the exact parsed engine name still establishes local storage.
            if spelling == "MergeTree"
                || ( spelling `elem` ["Memory", "Null"]
                        && locSpan part == AST.opaqueBodySpan (AST.tableEngineExpression engine)
                   )
                then Just Core.LocalStoredRows
                else if spelling == "Merge" then Just Core.CatalogStoredRows else Nothing
    | Just (L _ source) <- AST.createTableStructureSource ct =
        Core.InheritedStorage <$> relationRef ctx source
    | otherwise = Nothing

-- Only the tested engine families establish ALTER CHECK support. An
-- unproven engine cannot prove that dropping a check removed it.
tableCheckAlterPolicy :: AnalysisContext -> AST.CreateTable -> Maybe Core.CheckAlterPolicy
tableCheckAlterPolicy ctx ct
    | ctxDialect ctx /= ClickHouse = Nothing
    | otherwise =
        Just $ case AST.namePartRaw . locValue . AST.tableEngineName <$> AST.createTableEngine ct of
            Just "Memory" -> Core.CheckAlterForbidden
            Just "MergeTree" -> Core.CheckAlterAllowed
            _ -> Core.CheckAlterUnknown

clickHouseKeyColumns :: AnalysisContext -> AST.CreateTable -> Set.Set Core.Ident
clickHouseKeyColumns ctx ct
    | ctxDialect ctx /= ClickHouse = Set.empty
    | otherwise = Set.fromList (optionCols ++ partitionCols ++ skipIndexCols ++ engineCols)
    where
        optionCols =
            [ col
            | L _ opt <- AST.createTableOptions ct
            , tableOptionWords opt
                `elem` [["ORDER", "BY"], ["PRIMARY", "KEY"], ["SAMPLE", "BY"], ["ORDER"], ["PRIMARY"]]
            , Just (L _ expr) <- [AST.tableOptionValue opt]
            , col <- exprColumns ctx expr
            ]
        partitionCols =
            [ col
            | Just (L _ pb) <- [AST.createTablePartitionBy ct]
            , L _ expr <- AST.partitionByExprs pb
            , col <- exprColumns ctx expr
            ]
        skipIndexCols =
            [ col
            | L _ (AST.TableElementSkippingIndex (L _ si)) <- AST.createTableElements ct
            , col <- exprColumns ctx (locValue (AST.skippingIndexExpr si))
            ]
        -- ClickHouse MergeTree layout clauses (ORDER BY, PRIMARY KEY, PARTITION BY,
        -- SAMPLE BY, TTL) and MergeTree-family engine arguments live inside the
        -- opaque ENGINE expression span.
        engineCols =
            [ col
            | Just engine <- [AST.createTableEngine ct]
            , let AST.OpaqueBody (ByteSpan eStart eEnd) _ = AST.tableEngineExpression engine
                  sigToks =
                    V.filter
                        ( \t ->
                            not (isTriviaToken (locValue t)) && spanStart (locSpan t) >= eStart && spanEnd (locSpan t) <= eEnd
                        )
                        (ctxUnitTokens ctx)
                  engineName = unquoteNamePart (locValue (AST.tableEngineName engine))
            , expr <- engineArgExprs engineName sigToks ++ extractKeyExprs sigToks
            , col <- exprColumns ctx expr
            ]
        engineArgExprs engineName toks
            | "MergeTree" `T.isSuffixOf` engineName
            , V.length toks >= 2
            , TokLParen <- locValue (V.unsafeIndex toks 1)
            , Just (_, lastTok) <- V.unsnoc toks =
                let rest = V.drop 1 toks
                    !endOff = spanEnd (locSpan lastTok)
                 in either (const []) (map locValue) $
                        runParser (ctxProfile ctx) rest endOff parseQueryIn parseStatement (parseParenList parseExpr)
            | otherwise = []
        extractKeyExprs toks = case V.unsnoc toks of
            Nothing -> []
            Just (_, lastTok) -> go 0 (0 :: Int)
                where
                    !len = V.length toks
                    !endOff = spanEnd (locSpan lastTok)
                    isTokWordCI w idx =
                        idx < len && case locValue (V.unsafeIndex toks idx) of
                            TokWord wt -> isNothing (wordQuote wt) && asciiEqCI w (wordRaw wt)
                            _ -> False
                    clauseStep idx
                        | (isTokWordCI "ORDER" idx && isTokWordCI "BY" (idx + 1))
                            || (isTokWordCI "PRIMARY" idx && isTokWordCI "KEY" (idx + 1))
                            || (isTokWordCI "PARTITION" idx && isTokWordCI "BY" (idx + 1))
                            || (isTokWordCI "SAMPLE" idx && isTokWordCI "BY" (idx + 1)) =
                            Just 2
                        | isTokWordCI "TTL" idx = Just 1
                        | otherwise = Nothing
                    advancePast !i !targetEnd
                        | i >= len = i
                        | spanStart (locSpan (V.unsafeIndex toks i)) >= targetEnd = i
                        | otherwise = advancePast (i + 1) targetEnd
                    go !i !d
                        | i >= len = []
                        | otherwise = case locValue (V.unsafeIndex toks i) of
                            TokLParen -> go (i + 1) (d + 1)
                            TokRParen -> go (i + 1) (max 0 (d - 1))
                            _
                                | d == 0
                                , Just step <- clauseStep i ->
                                    let !start = i + step
                                        rest = V.drop start toks
                                     in if V.null rest
                                            then []
                                            else case runParser (ctxProfile ctx) rest endOff parseQueryIn parseStatement parseExpr of
                                                Right (L sp expr) ->
                                                    expr : go (max start (advancePast start (spanEnd sp))) 0
                                                Left _ -> go start 0
                                | otherwise -> go (i + 1) d

tableCatalogEffects ::
    AnalysisContext ->
    AST.CreateStmt ->
    AST.CreateTable ->
    [Core.ReadFact] ->
    [Core.TableLike] ->
    Maybe Core.NameRef ->
    [Core.NameRef] ->
    ([Core.CatalogOp], [Core.ScopedBarrier])
tableCatalogEffects ctx createStmt ct sources likes partParent inheritParents =
    case tableDefinition ctx createStmt ct sources likes partParent inheritParents of
        Just tbl
            | ctxDialect ctx == DuckDB
            , Just problem <- duckDBDeclaredTableProblem (AST.createTableElements ct) tbl ->
                ([], [Core.ScopedBarrier Core.GlobalScope Core.UnknownDDLBarrier (Just problem)])
        Just tbl ->
            ( [Core.ReadOp readFact | ctxDialect ctx /= DuckDB, readFact <- tableForeignKeyReads tbl]
                ++ [Core.DefineTableOp tbl]
                ++ tableTypeRefOps ctx ct
            , []
            )
        Nothing ->
            ( []
            ,
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownDDLBarrier
                    (Just (TE.decodeUtf8 (unsafeSliceSource ctx (locSpan (AST.createTableName ct)))))
                ]
            )

-- DuckDB binds an ordinary declaration before deciding whether an
-- existing destination makes IF NOT EXISTS a no-op. Check only the
-- table's own columns and keys; CTAS can disambiguate derived names.
duckDBDeclaredTableProblem :: [Located AST.TableElement] -> Core.TableDef -> Maybe Text
duckDBDeclaredTableProblem elements tbl
    | hasWrittenColumns && repeated columns = Just "DuckDB table declaration repeats a column"
    | Core.tableFromQuery tbl || not (null (Core.tableLike tbl)) = Nothing
    | any (any storedGenerated) written = Just "DuckDB does not support STORED generated columns"
    | not (null names) && all Core.columnGenerated names = Just "DuckDB table needs a physical column"
    | any (\column -> Core.columnGenerated column && Core.columnNotNull column) names =
        Just "DuckDB generated columns cannot be declared NOT NULL"
    | any (\clauses -> any isGenerated clauses && not (null (defaults clauses))) written =
        Just "DuckDB generated columns cannot have a written DEFAULT"
    | any ((> 1) . length . defaults) written = Just "DuckDB column declares DEFAULT more than once"
    | any (any hasSyntacticSubquery . defaults) written =
        Just "DuckDB column DEFAULT contains a subquery"
    | length primary > 1 = Just "DuckDB table declaration repeats the primary key"
    | any repeated keys = Just "DuckDB table key repeats a column"
    | any (any (`Set.notMember` declared)) keys = Just "DuckDB table key names a missing column"
    | any (any (`Set.member` generated)) keys = Just "DuckDB table key names a generated column"
    | otherwise = Nothing
    where
        hasWrittenColumns = not (null written)
        written =
            [ map (constraintLeaf . locValue) (AST.columnConstraints column)
            | L _ (AST.TableElementColumn (L _ column)) <- elements
            ]
        constraintLeaf = \case
            AST.ColumnConstraintNamed _ inner -> constraintLeaf inner
            AST.ColumnConstraintOnConflict inner _ -> constraintLeaf inner
            constraint -> constraint
        storedGenerated = \case
            AST.ColumnConstraintGenerated AST.GeneratedStorageStored _ -> True
            _ -> False
        isGenerated = \case
            AST.ColumnConstraintGenerated {} -> True
            _ -> False
        defaults clauses = [expr | AST.ColumnConstraintDefault (L _ expr) <- clauses]
        names = Core.tableColumns tbl
        columns = map Core.columnName names
        declared = Set.fromList columns
        generated = Set.fromList [Core.columnName col | col <- names, Core.columnGenerated col]
        constraints = Core.tableConstraints tbl
        primary = [members | Core.PrimaryKeyConstraint _ (Core.EqualityColumns members) <- constraints]
        keys = primary ++ [members | Core.UniqueConstraint _ (Core.EqualityColumns members) <- constraints]
        repeated cols = Set.size (Set.fromList cols) /= length cols

tableTypeRefOps :: AnalysisContext -> AST.CreateTable -> [Core.CatalogOp]
tableTypeRefOps ctx ct = case relationRef ctx (locValue (AST.createTableName ct)) of
    Nothing -> []
    Just tblRef -> concatMap (stepElem tblRef) (AST.createTableElements ct)
    where
        stepElem tblRef (L _ el) = case el of
            AST.TableElementColumn (L _ cdef) ->
                columnDefinitionTypeRefs ctx tblRef cdef
            AST.TableElementConstraint (L _ (AST.TableConstraintCheck _ (L _ expr))) ->
                [ Core.ReadTypeOp (Core.TypeRefOp nm (Just tblRef) Nothing False)
                | nm <- exprTypeNames ctx expr
                ]
            _ -> []

-- | Extract column-owned 'Core.ReadTypeOp' dependencies from a single column definition.
columnDefinitionTypeRefs :: AnalysisContext -> Core.NameRef -> AST.ColumnDef -> [Core.CatalogOp]
columnDefinitionTypeRefs ctx tableRef cdef =
    let colIdent = canonicalIdent ctx IdentColumn (locValue (AST.columnName cdef))
        tyNames = maybe [] (typeNameCoreRefs ctx . locValue) (AST.columnType cdef)
        declared = [(Just colIdent, nm) | nm <- tyNames]
        constraintRefs =
            [ (constraintOwner colIdent con, nm)
            | L _ con <- AST.columnConstraints cdef
            , nm <- columnConstraintTypes con
            ]
     in [ Core.ReadTypeOp (Core.TypeRefOp nm (Just tableRef) owner False)
        | (owner, nm) <- dedupPreserve (declared ++ constraintRefs)
        ]
    where
        -- PostgreSQL CASCADE drops a DEFAULT or CHECK, not the column.
        -- Use the same relation-level ownership as a table CHECK.
        -- A DuckDB expression is rebound on use. Keep it distinct
        -- from the fixed column type even for the same spelling.
        constraintOwner _ | ctxDialect ctx == DuckDB = const Nothing
        constraintOwner col = \case
            AST.ColumnConstraintNamed _ inner -> constraintOwner col inner
            AST.ColumnConstraintOnConflict inner _ -> constraintOwner col inner
            AST.ColumnConstraintDefault {} | ctxDialect ctx == PostgreSQL -> Nothing
            AST.ColumnConstraintCheck {} | ctxDialect ctx == PostgreSQL -> Nothing
            _ -> Just col
        columnConstraintTypes = \case
            AST.ColumnConstraintNamed _ inner -> columnConstraintTypes inner
            AST.ColumnConstraintOnConflict inner _ -> columnConstraintTypes inner
            AST.ColumnConstraintDefault (L _ e) -> exprTypeNames ctx e
            AST.ColumnConstraintCheck (L _ e) -> exprTypeNames ctx e
            AST.ColumnConstraintGenerated _ (L _ e) -> exprTypeNames ctx e
            AST.ColumnConstraintOnUpdate (L _ e) -> exprTypeNames ctx e
            AST.ColumnConstraintEphemeral (Just (L _ e)) -> exprTypeNames ctx e
            AST.ColumnConstraintMaterialized (L _ e) -> exprTypeNames ctx e
            AST.ColumnConstraintAlias (L _ e) -> exprTypeNames ctx e
            AST.ColumnConstraintTtl (L _ e) -> exprTypeNames ctx e
            _ -> []

tableForeignKeyReads :: Core.TableDef -> [Core.ReadFact]
tableForeignKeyReads tbl =
    [ Core.ReadFact (Core.foreignKeyParent fk) Core.ReadSchema (Core.foreignKeyParentColumns fk) False
    | Core.ForeignKeyConstraint fk <- Core.tableConstraints tbl
    ]

-- | Extract view definition/read facts, output lineage, and opaque-body barriers.
createViewFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.CreateStmt ->
    AST.CreateView ->
    Bool ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createViewFacts analyzeStmt ctx visitor createStmt cv deferredSequences baseFacts =
    let excluded = [locSpan (AST.createViewName cv)]
        materialized = AST.createViewMaterialized cv
        population = createViewPopulation ctx cv
        sourceMode
            | isJust (immediateInsertRoute ctx cv) = Core.ReadSchema
            | Just state <- population = Core.populationReadMode state
            | materialized = Core.ReadData
            | otherwise = Core.ReadSchema
        nested = case AST.createViewBody cv of
            AST.ViewBodyQuery q -> analyzeNested analyzeStmt ctx False (AST.StatementQuery q)
            AST.ViewBodyOpaque _ -> []
        nonMatCteBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownViewBarrier
                (Just "data-modifying CTE in a non-materialized view")
            | not materialized && not (null nested)
            ]
        sources
            | materialized = visitorReads visitor excluded sourceMode
            | otherwise = visitorViewSources visitor excluded
        (ops', defBarriers) = viewCatalogEffects ctx visitor excluded createStmt cv population deferredSequences sources
        barriers' =
            addUnmodeledBarriers
                (visitor {vsDuckDBTableSample = sourceMode == Core.ReadData && vsDuckDBTableSample visitor})
                excluded
                (Core.factBarriers baseFacts ++ nonMatCteBarriers ++ defBarriers)
        facts = appendFactOps ops' (replaceFactBarriers barriers' baseFacts)
     in if sourceMode == Core.ReadData then mergeNested facts nested else facts

viewCatalogEffects ::
    AnalysisContext ->
    VisitorState ->
    [ByteSpan] ->
    AST.CreateStmt ->
    AST.CreateView ->
    Maybe Core.MaterializedViewPopulation ->
    Bool ->
    [Core.ReadFact] ->
    ([Core.CatalogOp], [Core.ScopedBarrier])
viewCatalogEffects ctx visitor excluded createStmt cv population deferredSequences sources =
    case definitionName ctx (AST.createTemp createStmt) (locValue (AST.createViewName cv)) of
        Just (name, temporary) ->
            let explicitCols =
                    if null (AST.createViewColumns cv)
                        then Nothing
                        else Just (map (canonicalIdent ctx IdentColumn . locValue) (AST.createViewColumns cv))
                (cols, lineage, condCols, opaqueBarriers) =
                    viewColumnEffects ctx visitor excluded cv explicitCols
                viewDef =
                    Core.ViewDef
                        { Core.viewName = name
                        , Core.viewTemporary = temporary
                        , Core.viewMaterialized = AST.createViewMaterialized cv
                        , Core.viewPopulation = population
                        , Core.viewDeferredSequenceEffects = deferredSequences
                        , Core.viewTypeReferences =
                            if ctxDialect ctx `elem` [DuckDB, PostgreSQL] then visitorTypeNames visitor else []
                        , Core.viewOutputTypeReferences = case AST.createViewBody cv of
                            AST.ViewBodyQuery (L _ query) -> queryOutputTypeBindings ctx cols query
                            AST.ViewBodyOpaque _ -> []
                        , Core.viewReadEffects =
                            visitorViewReadEffects visitor sources
                                <> if AST.createViewMaterialized cv then Set.empty else visitorDuckSequenceReadEffects visitor
                        , Core.viewColumns = cols
                        , Core.viewSources = sources
                        , Core.viewFieldCandidates = visitorFieldCandidates visitor excluded
                        , Core.viewIfNotExists = AST.createViewIfNotExists cv
                        , Core.viewOrReplace = AST.createOrReplace createStmt
                        , Core.viewCountsRows = case AST.createViewBody cv of
                            AST.ViewBodyQuery (L _ q) -> classifyQueryReadMode ctx q visitor excluded == Core.ReadRowCount
                            AST.ViewBodyOpaque _ -> False
                        , Core.viewHasConstantRowProjection = case AST.createViewBody cv of
                            AST.ViewBodyQuery (L _ q) -> ctxDialect ctx == SQLite && provesConstantRowProjection ctx q visitor excluded
                            AST.ViewBodyOpaque _ -> False
                        , Core.viewColumnLineage = lineage
                        , Core.viewInsertProjection = case AST.createViewBody cv of
                            AST.ViewBodyQuery (L _ q) | not (AST.createViewMaterialized cv) -> queryInsertProjection ctx q
                            _ -> Nothing
                        , Core.viewConditionColumns = condCols
                        }
                route = immediateInsertRoute ctx cv
                routeOps =
                    [ Core.RegisterInsertRouteOp (Core.NameRef name temporary) source destination
                    | Just (source, destination) <- [route]
                    ]
                toBarrier =
                    [ Core.ScopedBarrier
                        Core.GlobalScope
                        Core.WriteThroughViewBarrier
                        (Just "unmodeled persistent CREATE VIEW ... TO routing")
                    | isJust (AST.createViewTo cv)
                    , isNothing route
                    ]
             in (Core.DefineViewOp viewDef : routeOps, opaqueBarriers ++ toBarrier)
        Nothing ->
            ( []
            ,
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownViewBarrier
                    (Just (TE.decodeUtf8 (unsafeSliceSource ctx (locSpan (AST.createViewName cv)))))
                ]
            )

-- Only a synchronous direct column projection installs this route. Unknown
-- sources, filters, POPULATE and refreshable forms keep their existing fence.
immediateInsertRoute :: AnalysisContext -> AST.CreateView -> Maybe (Core.NameRef, Core.NameRef)
immediateInsertRoute ctx cv
    | ctxDialect ctx == ClickHouse
    , AST.createViewMaterialized cv
    , not (AST.createViewPopulate cv || AST.createViewIfNotExists cv)
    , null (AST.createViewColumns cv)
    , null (AST.createViewSettings cv)
    , Just (L _ target) <- AST.createViewTo cv
    , AST.ViewBodyQuery (L _ query) <- AST.createViewBody cv
    , isNothing (AST.queryWith query)
    , bareResultQueryTail query
    , AST.QueryBodySelect sc <- locValue (AST.queryBody query)
    , isBasePlainSelect sc
    , all (directProjection . locValue) (AST.selectItems sc)
    , Just (AST.FromClause [L _ tr]) <- AST.selectFrom sc
    , isPlainTableRef tr && null (AST.tableRefJoins tr)
    , AST.TableSourceName (L _ source) <- locValue (AST.tableRefSource tr) =
        (,) <$> relationRef ctx source <*> relationRef ctx target
    | otherwise = Nothing
    where
        directProjection item =
            case locValue (AST.selectItemExpr item) of
                AST.ExprStar -> isNothing (AST.selectItemAlias item)
                AST.ExprColumn {} -> True
                _ -> False

viewColumnEffects ::
    AnalysisContext ->
    VisitorState ->
    [ByteSpan] ->
    AST.CreateView ->
    Maybe [Core.Ident] ->
    ([Core.Ident], [Core.ViewColumnLineage], [Core.SourceColumn], [Core.ScopedBarrier])
viewColumnEffects ctx visitor excluded cv explicitCols = case AST.createViewBody cv of
    AST.ViewBodyQuery (L _ q) ->
        let outputs = queryOutputColumns ctx q
            -- A PostgreSQL view column list renames just the leading outputs.
            cols = case (ctxDialect ctx, explicitCols, outputs) of
                (PostgreSQL, Just aliases, Just names) -> Just (aliases ++ drop (length aliases) names)
                _ -> catalogResultNames ctx <$> (explicitCols <|> outputs)
            (lineage, condCols) = extractViewLineage ctx q cols visitor excluded
         in (fromMaybe [] cols, lineage, condCols, [])
    AST.ViewBodyOpaque _ ->
        ( fromMaybe [] explicitCols
        , []
        , []
        ,
            [ Core.ScopedBarrier Core.GlobalScope Core.UnknownViewBarrier (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
        )

-- | Extract an index definition and key-column reads, fencing unknown targets.
createIndexFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreateStmt ->
    AST.CreateIndex ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createIndexFacts ctx visitor createStmt ci baseFacts =
    let mTable = indexOwnerRef ctx ci
        mIndexName = AST.createIndexName ci >>= nameFromAST ctx IdentOther . locValue
        (ops', idxBarriers) = indexCatalogEffects ctx createStmt ci mIndexName mTable
        barriers' =
            addUnmodeledBarriers
                visitor
                [locSpan (AST.createIndexTable ci)]
                (Core.factBarriers baseFacts ++ idxBarriers)
     in appendFactOps ops' (replaceFactBarriers barriers' baseFacts)

indexCatalogEffects ::
    AnalysisContext ->
    AST.CreateStmt ->
    AST.CreateIndex ->
    Maybe Core.Name ->
    Maybe Core.NameRef ->
    ([Core.CatalogOp], [Core.ScopedBarrier])
indexCatalogEffects ctx createStmt ci mIndexName mTable = case (mIndexName, mTable) of
    (Just idxName, Just tbl) ->
        ([Core.DefineIndexOp (indexDefinition ctx createStmt ci idxName tbl)], [])
    _ ->
        ( []
        ,
            [ Core.ScopedBarrier Core.GlobalScope Core.UnknownIndexBarrier (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
        )

indexDefinition ::
    AnalysisContext -> AST.CreateStmt -> AST.CreateIndex -> Core.Name -> Core.NameRef -> Core.IndexDef
indexDefinition ctx createStmt ci idxName tbl =
    Core.IndexDef
        { Core.indexRef = indexRef ctx idxName (Just tbl)
        , Core.indexTable = tbl
        , Core.indexColumns = columns
        , Core.indexUnique = AST.createUnique createStmt
        , Core.indexShape = shape
        , Core.indexIfNotExists = AST.createIndexIfNotExists ci
        , -- DuckDB 2.0.1 accepts OR REPLACE INDEX, but duplicate names still
          -- raise a catalog error. Keep the existing definition on that path.
          Core.indexPreserveOnDuplicate =
            dialectId (ctxProfile ctx) == DuckDB && AST.createOrReplace createStmt
        , Core.indexSchemaPlacement = indexSchemaPlacement ctx
        }
    where
        (shape, columns) = indexInputs ctx (AST.createIndexKeys ci) (AST.createIndexWhere ci)

{- | Inline KEY / INDEX and ALTER ADD INDEX use the same expression
inputs as a standalone CREATE INDEX.
-}
nonUniqueIndexConstraint ::
    AnalysisContext -> Maybe (Located AST.NamePart) -> [Located AST.IndexKeyPart] -> Core.Constraint
nonUniqueIndexConstraint ctx name keys =
    Core.IndexConstraint
        (fmap (canonicalIdent ctx IdentOther . locValue) name)
        columns
        (Core.IndexNonUnique shape)
    where
        (shape, columns) = indexInputs ctx keys Nothing

indexInputs ::
    AnalysisContext ->
    [Located AST.IndexKeyPart] ->
    Maybe (Located AST.Expr) ->
    (Core.IndexShape, [Core.Ident])
indexInputs ctx parts predicate
    | null expressions = (Core.PlainIndex, direct)
    | Just inputs <- traverse (indexExprColumns ctx . locValue) expressions =
        (Core.ComputedIndex, dedupPreserve (direct ++ concat inputs))
    | otherwise = (Core.OpaqueIndex, direct)
    where
        keys = map locValue parts
        direct = mapMaybe (indexColumnIdent ctx) keys
        expressions = [AST.indexKeyExpr k | k <- keys, isNothing (indexColumnIdent ctx k)] ++ maybeToList predicate

-- | Extract trigger definition dependencies from its table, condition, and body.
createTriggerFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    AST.CreateStmt ->
    AST.CreateTrigger ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createTriggerFacts analyzeStmt ctx createStmt tr =
    case triggerDefinition analyzeStmt ctx createStmt tr of
        Nothing ->
            appendFactBarriers
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownTriggerBarrier
                    (Just (TE.decodeUtf8 (unsafeSliceSource ctx (locSpan (AST.createTriggerName tr)))))
                ]
        Just definition ->
            appendFactOps [Core.DefineTriggerOp definition]
                . appendFactBarriers
                    [ Core.ScopedBarrier
                        (Core.RelationScope (Core.triggerTable definition))
                        Core.UnknownTriggerBarrier
                        (Just "trigger order depends on an existing trigger on this relation")
                    | hasTriggerOrder tr
                    ]

hasTriggerOrder :: AST.CreateTrigger -> Bool
hasTriggerOrder tr = isJust (AST.createTriggerMySQLOptions tr >>= AST.mysqlTriggerOrder)

triggerDefinition ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    AST.CreateStmt ->
    AST.CreateTrigger ->
    Maybe Core.TriggerDef
triggerDefinition analyzeStmt ctx createStmt tr = do
    trgName <- nameFromAST ctx IdentOther (locValue (AST.createTriggerName tr))
    tbl <- relationRef ctx (locValue (AST.createTriggerTable tr))
    pure
        Core.TriggerDef
            { Core.triggerRef = triggerRef ctx trgName tbl
            , Core.triggerTable = tbl
            , Core.triggerTiming = triggerTiming tr
            , Core.triggerEvents = map (triggerEvent ctx . locValue) (AST.createTriggerEvents tr)
            , Core.triggerForEachRow = triggerForEachRow ctx tr
            , Core.triggerWhenReads = triggerWhenReads ctx tr
            , Core.triggerBody = body
            , Core.triggerReferencedTable = Nothing
            , Core.triggerTemporary = AST.createTemp createStmt
            , Core.triggerCreateMode = mode
            , Core.triggerOwnerColumnRefs = ownerRefs
            }
    where
        (body, bodyOwnerRefs) = triggerBody analyzeStmt ctx tr
        ownerRefs =
            Set.union
                <$> bodyOwnerRefs
                <*> sqliteTriggerOwnerRefs ctx (maybe [] (pure . wrapCondQuery . locValue) (AST.createTriggerWhen tr))
        mode
            | AST.createOrReplace createStmt = Core.ReplaceTrigger
            | not (AST.createTriggerIfNotExists tr) = Core.NewTrigger
            | ctxDialect ctx == MySQL = Core.SkipTriggerOnSameTable
            | otherwise = Core.SkipNamedTrigger

{- | SQLite resolves OLD/NEW against visible query sources before the
trigger row. A physical source needs a catalog check at ALTER time.
An unbound expression with no visible source is uncertain.
-}
sqliteTriggerOwnerRefs ::
    AnalysisContext -> [AST.Statement] -> Maybe (Set.Set Core.TriggerColumnRef)
sqliteTriggerOwnerRefs ctx statements
    | ctxDialect ctx /= SQLite = Nothing
    | otherwise = Set.unions <$> traverse collect statements
    where
        collect stmt =
            let visitor = runAnalysisVisitor ctx {ctxSqliteValidationReads = True} True [] [] Nothing stmt
                -- A bare TRUE/FALSE can fall back to a literal without a source;
                -- retain any identical quoted occurrence as a separate read.
                columns = vsColumns visitor \\ vsSqliteBooleanColumns visitor
                relations = vsRelations visitor
                aliases = vsAliases visitor
                physical = visitorRelations visitor []
                alternative qualifier scope =
                    case [ref | (ref, use) <- physical, relationQualifierMatches ref use [qualifier] scope aliases] of
                        [ref] -> Just ref
                        _ -> Nothing
                derived qualifier scope column = case resolveAlias qualifier scope aliases of
                    Just (_, AliasLocal outputs) -> column `elem` outputs
                    _ -> False
                visible scope = any (\u -> relationVisible (relScope u) (relFactor u) scope aliases) relations
                unknown =
                    any
                        ( \(parts, scope) -> case parts of
                            [qualifier, _] | qualifier `elem` ["old", "new"] -> False
                            _ -> not (visible scope)
                        )
                        columns
             in if unknown
                    then Nothing
                    else
                        Just $
                            Set.fromList
                                [ Core.TriggerColumnRef column (alternative qualifier scope)
                                | ([qualifier, name], scope) <- columns
                                , qualifier `elem` ["old", "new"]
                                , let column = Core.Ident name
                                , not (derived qualifier scope column)
                                ]

triggerTiming :: AST.CreateTrigger -> Core.TriggerTiming
triggerTiming tr = case fmap (T.toUpper . TE.decodeUtf8 . locValue) (AST.createTriggerTiming tr) of
    Just "AFTER" -> Core.TriggerAfter
    Just "INSTEAD" -> Core.TriggerInsteadOf
    _ -> Core.TriggerBefore

triggerForEachRow :: AnalysisContext -> AST.CreateTrigger -> Bool
triggerForEachRow ctx tr = case fmap locValue (AST.createTriggerGranularity tr) of
    Just AST.TriggerForEachRow -> True
    Just AST.TriggerForEachStatement -> False
    Nothing -> semDefaultTriggerForEachRow (dialectSemantics (ctxProfile ctx))

triggerWhenReads :: AnalysisContext -> AST.CreateTrigger -> [Core.ReadFact]
triggerWhenReads ctx tr = case AST.createTriggerWhen tr of
    Nothing -> []
    Just (L _ cond) ->
        let visitor =
                runAnalysisVisitor
                    ctx {ctxSqliteValidationReads = ctxDialect ctx == SQLite}
                    True
                    []
                    []
                    Nothing
                    (wrapCondQuery cond)
         in visitorReads visitor [] Core.ReadData

triggerEvent :: AnalysisContext -> AST.CreateTriggerEvent -> Core.TriggerEvent
triggerEvent ctx = \case
    AST.CreateTriggerInsert -> Core.TriggerInsert
    AST.CreateTriggerUpdate -> Core.TriggerUpdate []
    AST.CreateTriggerUpdateOf columns ->
        Core.TriggerUpdate (map (canonicalIdent ctx IdentColumn . locValue) (Foldable.toList columns))
    AST.CreateTriggerDelete -> Core.TriggerDelete
    AST.CreateTriggerTruncate -> Core.TriggerTruncate

wrapCondQuery :: AST.Expr -> AST.Statement
wrapCondQuery cond = AST.StatementQuery (L emptySpan (conditionQuery cond))
    where
        emptySpan = ByteSpan 0 0

conditionQuery :: AST.Expr -> AST.Query
conditionQuery cond =
    AST.Query
        { AST.queryWith = Nothing
        , AST.queryBody = L emptySpan (AST.QueryBodySelect (conditionSelect cond))
        , AST.queryOrderBy = Nothing
        , AST.queryLimit = Nothing
        , AST.queryLimitBy = Nothing
        , AST.queryRowsExamined = Nothing
        , AST.queryOffset = Nothing
        , AST.queryFetch = Nothing
        , AST.queryFor = []
        , AST.querySettings = Nothing
        , AST.queryFormat = Nothing
        }
    where
        emptySpan = ByteSpan 0 0

conditionSelect :: AST.Expr -> AST.SelectCore
conditionSelect cond =
    AST.SelectCore
        { AST.selectQuantifier = AST.SelectDefault
        , AST.selectMySQLModifiers = []
        , AST.selectItems = []
        , AST.selectInto = Nothing
        , AST.selectFrom = Nothing
        , AST.selectWhere = Just (L emptySpan cond)
        , AST.selectPrewhere = Nothing
        , AST.selectGrouping = Nothing
        , AST.selectHaving = Nothing
        , AST.selectWindows = []
        , AST.selectQualify = Nothing
        , AST.selectSample = Nothing
        }
    where
        emptySpan = ByteSpan 0 0

triggerBody ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    AST.CreateTrigger ->
    (Core.TriggerBody, Maybe (Set.Set Core.TriggerColumnRef))
triggerBody _ _ tr
    | hasTriggerOrder tr =
        -- The body boundary is known; the evaluation order relative to other
        -- triggers is not. Keep the existing conservative firing behavior.
        (Core.TriggerOpaque, Nothing)
triggerBody analyzeStmt ctx tr = case AST.createTriggerAction tr of
    AST.TriggerInvoke (L _ fnName) args ->
        case nameFromAST ctx IdentOther fnName of
            Just fn -> (Core.TriggerFunction fn (map (TE.decodeUtf8 . unsafeSliceSource ctx . locSpan) args), Nothing)
            Nothing -> (Core.TriggerOpaque, Nothing)
    AST.TriggerRawBody body ->
        let bodySpan = AST.opaqueBodySpan body
            bodyBytes = fromMaybe BS.empty (sliceSource ctx bodySpan)
            interiorBytes = stripTriggerBlock (ctxProfile ctx) bodyBytes
            subCtx =
                ctx
                    { ctxSource = interiorBytes
                    , ctxUnitSpan = ByteSpan 0 (BS.length interiorBytes)
                    , ctxUnitOffset = 0
                    , ctxAstSpanShift = 0
                    , ctxUnitTokens = V.empty
                    , ctxColumnIR = False
                    , ctxSyntaxEdits = False
                    , ctxSqliteValidationReads = ctxDialect ctx == SQLite
                    }
         in either
                (const (Core.TriggerOpaque, Nothing))
                ( \parsed ->
                    let statements = map locValue (parsedScriptStatements parsed)
                     in ( Core.TriggerInline (concatMap (triggerEffectsFromFacts . analyzeStmt subCtx) statements)
                        , sqliteTriggerOwnerRefs subCtx statements
                        )
                )
                (parseScript (ctxProfile ctx) interiorBytes)

-- | Strip outer @BEGIN ... END@ block tokens if present in a trigger body slice.
stripTriggerBlock :: DialectProfile -> ByteString -> ByteString
stripTriggerBlock profile bytes =
    case lexError res of
        Just _ -> bytes
        Nothing -> stripBlockTokens bytes (V.toList (V.filter (not . isTriviaToken . locValue) (lexTokens res)))
    where
        res = lexSQL profile bytes

stripBlockTokens :: ByteString -> [Located Token] -> ByteString
stripBlockTokens bytes = \case
    [] -> bytes
    L startSpan first : rest
        | L endSpan lastToken : _ <- reverse rest
        , isWord "BEGIN" first
        , isWord "END" lastToken ->
            sliceBetween bytes (spanEnd startSpan) (spanStart endSpan)
    _ -> bytes
    where
        isWord kw (TokWord wt) = isNothing (wordQuote wt) && asciiEqCI kw (wordRaw wt)
        isWord _ _ = False

sliceBetween :: ByteString -> Int -> Int -> ByteString
sliceBetween bytes start end
    | start <= end = BS.take (end - start) (BS.drop start bytes)
    | otherwise = bytes

triggerEffectsFromFacts :: Core.SemanticFacts -> [Core.TriggerEffect]
triggerEffectsFromFacts facts =
    concatMap opEffects (Core.factOps facts)
        ++ map Core.TriggerSession (Core.factSession facts)
        ++ map Core.TriggerBarrier (Core.factBarriers facts)
        ++ [ Core.TriggerBarrier
                ( Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnsupportedTriggerBodyBarrier
                    (Just "transaction control in trigger body")
                )
           | not (null (Core.factPreTx facts)) || not (null (Core.factPostTx facts))
           ]
    where
        opEffects = \case
            Core.ReadOp r -> [Core.TriggerRead r]
            Core.WriteDataOp w ->
                map Core.TriggerRead (Core.dataWriteReads w)
                    ++ [Core.TriggerDml (dmlEventFromWrite w)]
                    ++ [ Core.TriggerBarrier
                            ( Core.ScopedBarrier
                                Core.GlobalScope
                                Core.UnsupportedTriggerBodyBarrier
                                (Just "SQLite UPDATE OR IGNORE in a trigger body")
                            )
                       | Core.dataWriteKind w == Core.UpdateWrite Core.UpdateSqliteIgnoreRows
                       ]
            Core.WriteSequenceOp sw -> [Core.TriggerWriteSequence sw]
            Core.MayAllocateMySQLLastInsertIdOp target -> [Core.TriggerMayAllocateMySQLLastInsertId target]
            Core.PurgeMariaDBHistoryOp _ _ ->
                [ Core.TriggerBarrier
                    ( Core.ScopedBarrier
                        Core.GlobalScope
                        Core.MariaDBDeleteHistoryBarrier
                        (Just "history purge in trigger body")
                    )
                ]
            _ ->
                [ Core.TriggerBarrier
                    ( Core.ScopedBarrier
                        Core.GlobalScope
                        Core.UnsupportedTriggerBodyBarrier
                        (Just "unmodeled operation in trigger body")
                    )
                ]

dmlEventFromWrite :: Core.DataWrite -> Core.DmlEvent
dmlEventFromWrite write = case Core.dataWriteKind write of
    Core.InsertWrite action -> Core.DmlInsert (Core.dataWriteTarget write) (Core.dataWriteColumns write) action
    Core.UpdateWrite scope ->
        -- Trigger execution is conditional, but UPSERT's UPDATE arm
        -- still forces ABORT in any trigger it in turn invokes.
        let conditional Core.UpdateAllRows = Core.UpdateFilteredRows
            conditional other = other
         in Core.DmlUpdate (Core.dataWriteTarget write) (Core.dataWriteColumns write) (conditional scope)
    Core.MergeWrite arms -> Core.DmlMerge (Core.dataWriteTarget write) arms
    Core.DeleteWrite scope -> Core.DmlDelete (Core.dataWriteTarget write) scope
    Core.TruncateWrite behavior _ -> Core.DmlTruncate (Core.dataWriteTarget write) behavior

-- | Record a sequence definition with dialect-specific transactional behavior.
createSequenceFacts ::
    AnalysisContext -> AST.CreateStmt -> AST.CreateSequence -> Core.SemanticFacts -> Core.SemanticFacts
createSequenceFacts ctx createStmt cs =
    defineOrBarrier
        ( Core.DefineSequenceOp . sequenceDefinition ctx createStmt cs
            <$> definitionName ctx (AST.createTemp createStmt) (locValue (AST.createSequenceName cs))
        )
        (unknownDDLBarrier ctx)

sequenceDefinition ::
    AnalysisContext -> AST.CreateStmt -> AST.CreateSequence -> (Core.Name, Bool) -> Core.SequenceDef
sequenceDefinition ctx createStmt cs (name, temporary) =
    Core.SequenceDef
        { Core.sequenceName = name
        , Core.sequenceTemporary = temporary
        , Core.sequenceTransactional = ctxDialect ctx `notElem` [MySQL, MariaDB, ClickHouse]
        , Core.sequenceIfNotExists = AST.createSequenceIfNotExists cs
        , Core.sequenceOrReplace = AST.createOrReplace createStmt
        , Core.sequenceOwner = extractSequenceOwner ctx (AST.createSequenceOptions cs)
        }

extractSequenceOwner :: AnalysisContext -> [Located AST.TableOption] -> Core.SequenceOwner
extractSequenceOwner ctx options
    | ctxDialect ctx /= PostgreSQL = Core.SequenceOwnerNone
    | otherwise = case [opt | L _ opt <- options, isOwnedOption opt] of
        [] -> Core.SequenceOwnerNone
        [opt]
            | tableOptionWords opt == ["OWNED", "BY"] -> case AST.tableOptionValue opt of
                Just (L _ (AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart raw False)]))))
                    | T.toUpper (TE.decodeUtf8 raw) == "NONE" -> Core.SequenceOwnerNone
                Just (L _ (AST.ExprColumn (L _ (AST.Name parts))))
                    | Just (tableParts, L _ colPart) <- unsnoc parts
                    , not (null tableParts)
                    , length tableParts <= 3
                    , Just ownerRef <- relationRef ctx (AST.Name tableParts) ->
                        Core.SequenceOwnerColumn ownerRef (canonicalIdent ctx IdentColumn colPart)
                _ -> Core.SequenceOwnerUnknown
        _ -> Core.SequenceOwnerUnknown
    where
        isOwnedOption opt = case tableOptionWords opt of
            ("OWNED" : _) -> True
            _ -> False

-- | Record a schema definition or a conservative barrier for an unknown name.
createSchemaFacts ::
    AnalysisContext -> AST.CreateStmt -> AST.CreateSchema -> Core.SemanticFacts -> Core.SemanticFacts
createSchemaFacts ctx createStmt cs =
    defineOrBarrier
        ( ( \name ->
                Core.DefineSchemaOp
                    (Core.SchemaDef name (AST.createSchemaIfNotExists cs) (AST.createOrReplace createStmt))
          )
            <$> (AST.createSchemaName cs >>= nameFromAST ctx IdentRelation . locValue)
        )
        (unknownDDLBarrier ctx)

-- | Model supported database creation as a schema definition; fence other forms.
createDatabaseFacts ::
    AnalysisContext -> AST.CreateStmt -> AST.CreateDatabase -> Core.SemanticFacts -> Core.SemanticFacts
createDatabaseFacts ctx createStmt db baseFacts
    | semNamespaceRule (dialectSemantics (ctxProfile ctx)) == NamespaceOneLevel
    , not (AST.createOrReplace createStmt)
    , null (AST.createDatabaseOptions db) =
        defineOrBarrier
            ( (\name -> Core.DefineSchemaOp (Core.SchemaDef name (AST.createDatabaseIfNotExists db) False))
                <$> nameFromAST ctx IdentRelation (locValue (AST.createDatabaseName db))
            )
            (unknownDDLBarrier ctx)
            baseFacts
    | otherwise = appendFactBarriers [unknownStatementBarrier ctx] baseFacts

unknownDDLBarrier :: AnalysisContext -> Core.ScopedBarrier
unknownDDLBarrier ctx =
    Core.ScopedBarrier Core.GlobalScope Core.UnknownDDLBarrier (Just (TE.decodeUtf8 (unitSource ctx)))

unknownStatementBarrier :: AnalysisContext -> Core.ScopedBarrier
unknownStatementBarrier ctx =
    Core.ScopedBarrier
        Core.GlobalScope
        Core.UnknownStatementBarrier
        (Just (TE.decodeUtf8 (unitSource ctx)))

-- The catalog checks the body at creation and expands it against live
-- rows and nested macros at each call.
createMacroFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreateStmt ->
    AST.CreateMacro ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createMacroFacts ctx visitor create cm baseFacts =
    let excluded = [locSpan (AST.createMacroName cm)]
        readFacts = visitorReads visitor excluded Core.ReadData
        schemaReads = [fact {Core.readMode = Core.ReadSchema} | fact <- readFacts]
        barriers' = addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts)
        kind = if AST.createMacroTable cm then Core.TableMacro else Core.ScalarMacro
        sequenceReads =
            [ Core.ReadDuckSequence ref
            | state <- maybeToList (vsSequences visitor)
            , ref <- seqReads state
            ]
        writes =
            [ Core.SequenceWrite ref (semSequenceTransactional (dialectSemantics (ctxProfile ctx)))
            | state <- maybeToList (vsSequences visitor)
            , ref <- seqWrites state
            ]
        definition =
            [ Core.DefineDuckMacroOp
                (Core.DuckMacroRef kind (Core.NameRef name temporary))
                readFacts
                (visitorViewReadEffects visitor readFacts <> Set.fromList sequenceReads)
                writes
            | ctxDialect ctx == DuckDB
            , Just (name, temporary) <-
                [definitionName ctx (AST.createTemp create) (locValue (AST.createMacroName cm))]
            ]
     in appendFactOps (map Core.ReadOp schemaReads ++ definition) (replaceFactBarriers barriers' baseFacts)

-- | Model a virtual table and known SQLite shadow tables, fencing its backing relation.
createVirtualTableFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreateVirtualTable ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createVirtualTableFacts ctx visitor cvt baseFacts =
    let excluded = [locSpan (AST.createVirtualTableName cvt)]
        (ops', trgBarriers) = virtualTableEffects ctx cvt
        barriers' = addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts ++ trgBarriers)
     in appendFactOps ops' (replaceFactBarriers barriers' baseFacts)

virtualTableEffects ::
    AnalysisContext -> AST.CreateVirtualTable -> ([Core.CatalogOp], [Core.ScopedBarrier])
virtualTableEffects ctx cvt =
    case ( definitionName ctx False (locValue (AST.createVirtualTableName cvt))
         , relationRef ctx (locValue (AST.createVirtualTableName cvt))
         ) of
        (Just (name, temporary), Just target) ->
            let tbl = virtualTableDefinition ctx cvt name temporary
                suffixes = virtualTableShadowSuffixes (locValue (AST.createVirtualTableModule cvt))
                shadows = mapMaybe (virtualShadowTable tbl target) suffixes
                barrier =
                    Core.ScopedBarrier
                        (Core.RelationScope target)
                        Core.UnknownStatementBarrier
                        (Just (TE.decodeUtf8 (unitSource ctx)))
             in (Core.DefineTableOp tbl : map Core.DefineTableOp shadows, [barrier])
        _ -> ([], [unknownStatementBarrier ctx])

virtualTableDefinition ::
    AnalysisContext -> AST.CreateVirtualTable -> Core.Name -> Bool -> Core.TableDef
virtualTableDefinition ctx cvt name temporary =
    Core.TableDef
        { Core.tableName = name
        , Core.tableTemporary = temporary
        , Core.tableRollbackPolicy = Just (tableRollbackPolicyFor ctx temporary)
        , Core.tableColumns = []
        , Core.tableConstraints = []
        , Core.tableSources = []
        , Core.tableFromQuery = False
        , Core.tableQueryTypeReferences = []
        , Core.tableLike = []
        , Core.tablePartitionParent = Nothing
        , Core.tableInheritParents = []
        , Core.tableOnCommit = Nothing
        , Core.tableSqliteStorage = Nothing
        , Core.tableStorageReadOrigin = case AST.nameParts (locValue (AST.createVirtualTableModule cvt)) of
            [L _ part]
                | ctxDialect ctx == SQLite && Core.sqliteStorageReader (canonicalIdent ctx IdentOther part) ->
                    Just Core.CatalogStoredRows
            _ -> Nothing
        , Core.tableCheckAlterPolicy = Nothing
        , Core.tableWritesMayChangeLayout = False
        , Core.tableKeyColumns = Set.empty
        , Core.tableSqliteVirtualModule = sqliteVirtualModule ctx cvt name temporary
        , Core.tableIfNotExists = AST.createVirtualTableIfNotExists cvt
        , Core.tableOrReplace = False
        }

-- SQLite passes module argv as text, not SQL relation references.
sqliteVirtualModule ::
    AnalysisContext -> AST.CreateVirtualTable -> Core.Name -> Bool -> Maybe Core.SqliteVirtualModule
sqliteVirtualModule ctx cvt (Core.Name ownerName) temporary
    | ctxDialect ctx /= SQLite = Nothing
    | otherwise = Just (maybe Core.SqliteVirtualModule Core.SqliteVirtualBacking backing)
    where
        ownerSchema
            | temporary = Core.Ident "temp"
            | [schema, _] <- ownerName = schema
            | otherwise = Core.Ident "main"
        args = AST.createVirtualTableArgs cvt
        backing = case AST.nameParts (locValue (AST.createVirtualTableModule cvt)) of
            [L _ part] -> case T.toLower (unquoteNamePart part) of
                "fts5" -> case [ name
                               | L _ (AST.VirtualTableExpression (L _ (AST.ExprBinary AST.OpEq lhs rhs))) <- args
                               , Just (Core.Ident "content") <- [argumentName lhs]
                               , Just name <- [argumentName rhs]
                               ] of
                    [name] -> Just (qualified ownerSchema name)
                    _ -> Nothing
                "fts5vocab" -> case args of
                    [target, _] -> qualified ownerSchema <$> argumentName target
                    [schema, target, _] | temporary -> qualified <$> argumentName schema <*> argumentName target
                    _ -> Nothing
                _ -> Nothing
            _ -> Nothing
        qualified schema target = relationFromParts SQLite [schema, target]
        argumentName :: Located a -> Maybe Core.Ident
        argumentName (L sp _) =
            let raw = unsafeSliceSource ctx sp
                firstToken = locValue . fst <$> V.uncons (lexTokens (lexSQL (ctxProfile ctx) raw))
                name = case firstToken of
                    Just (TokWord word) | isJust (wordQuote word) -> unquoteNamePart (AST.NamePart (wordRaw word) True)
                    Just (TokLiteral LitString value) -> unquoteNamePart (AST.NamePart value True)
                    _ -> TE.decodeUtf8 raw
             in if T.null name then Nothing else Just (foldIdentText (ctxIdentRules ctx) IdentRelation True name)

virtualShadowTable :: Core.TableDef -> Core.NameRef -> Text -> Maybe Core.TableDef
virtualShadowTable tbl target suffix = do
    shadowName <- appendShadowSuffix (Core.tableName tbl) suffix
    pure
        tbl
            { Core.tableName = shadowName
            , Core.tableSqliteVirtualModule = Nothing
            , Core.tableSources = [Core.ReadFact target Core.ReadSchema [] False]
            , Core.tablePartitionParent = Just target
            }

virtualTableShadowSuffixes :: AST.Name -> [Text]
virtualTableShadowSuffixes modName = case listToMaybe (reverse (AST.nameParts modName)) of
    Just (L _ part) -> case T.toLower (unquoteNamePart part) of
        "fts3" -> ["content", "segments", "segdir", "docsize", "stat"]
        "fts4" -> ["content", "segments", "segdir", "docsize", "stat"]
        "fts5" -> ["data", "idx", "content", "docsize", "config"]
        "rtree" -> ["rowid", "node", "parent"]
        "rtree_i32" -> ["rowid", "node", "parent"]
        "geopoly" -> ["rowid", "node", "parent"]
        _ -> []
    Nothing -> []

appendShadowSuffix :: Core.Name -> Text -> Maybe Core.Name
appendShadowSuffix (Core.Name parts) suffix = case reverse parts of
    Core.Ident lastTxt : revPrefix ->
        Just (Core.Name (reverse (Core.Ident (lastTxt <> "_" <> suffix) : revPrefix)))
    [] -> Nothing

-- | Extract scoped semantic facts for PostgreSQL @CREATE [OR REPLACE] RULE@.
createRuleFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.CreateRule ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createRuleFacts analyzeStmt ctx visitor crRule baseFacts =
    let L tblSpan tblName = AST.createRuleTable crRule
        rawTable = TE.decodeUtf8 (unsafeSliceSource ctx tblSpan)
        excluded = [tblSpan]
        whereCols = maybe [] (exprColumns ctx . locValue) (AST.createRuleWhere crRule)
     in case relationRef ctx tblName of
            Nothing -> appendFactBarriers [unknownStatementBarrier ctx] baseFacts
            Just target ->
                let targetRead = Core.ReadOp (Core.ReadFact target Core.ReadSchema whereCols False)
                    whereReads = visitorReads visitor excluded Core.ReadData
                    actionFacts = case AST.createRuleAction crRule of
                        Just (L _ AST.StatementNotify {}) -> Nothing
                        statement -> analyzeStmt ctx . locValue <$> statement
                    action = ruleAction ctx crRule whereReads actionFacts
                    predicateRead r = case action of
                        Core.RuleWrite {} -> Core.ReadOp r {Core.readMode = Core.ReadSchema}
                        _ -> Core.ReadOp r
                    (actionOps, actionBarriers) =
                        ruleActionEffects rawTable target actionFacts
                    barriers' =
                        addUnmodeledBarriers
                            visitor
                            excluded
                            (Core.factBarriers baseFacts ++ [ruleTargetBarrier rawTable target] ++ actionBarriers)
                    slot =
                        [ Core.ChangeRuleOp target (canonicalIdent ctx IdentOther name) (Core.SetRule action)
                        | [L _ name] <- [AST.nameParts (locValue (AST.createRuleName crRule))]
                        ]
                 in appendFactOps
                        ((targetRead : map predicateRead whereReads) ++ actionOps ++ slot)
                        (replaceFactBarriers barriers' baseFacts)

-- Bind the action's object names at definition. The WHERE predicate and
-- the action read live data only if the rule fires. Both ALSO and INSTEAD
-- can write the destination, even when their predicates are conditional.
ruleAction ::
    AnalysisContext -> AST.CreateRule -> [Core.ReadFact] -> Maybe Core.SemanticFacts -> Core.RuleAction
ruleAction ctx rule predicateReads actionFacts
    | Just _ <- event
    , isNothing (AST.createRuleWhere rule)
    , isNothing (AST.createRuleAction rule) =
        Core.RuleNoAction
    | Just tag <- event
    , Just (L _ statement) <- AST.createRuleAction rule
    , supported tag statement
    , Just facts <- actionFacts
    , [write] <- [w | Core.WriteDataOp w <- Core.factOps facts]
    , defaults <- [(dst, selection) | Core.EvaluateColumnDefaults dst selection <- Core.factOps facts]
    , all ((== Core.dataWriteTarget write) . fst) defaults =
        -- Keep each read's mode and columns: firing replays its history
        -- sensitivity, and the destination's defaults can advance sequences.
        let inputs = predicateReads ++ [r | Core.ReadOp r <- Core.factOps facts] ++ Core.dataWriteReads write
         in Core.RuleWrite tag write {Core.dataWriteReads = inputs} (rowColumns statement) (map snd defaults)
    | otherwise = Core.RuleUnmodeled
    where
        event
            | isEvent "INSERT" = Just Core.TriggerInsert
            | isEvent "DELETE" = Just Core.TriggerDelete
            | isEvent "UPDATE" = Just (Core.TriggerUpdate [])
            | otherwise = Nothing
        isEvent name = asciiEqCI name (locValue (AST.createRuleEvent rule))
        supported _ (AST.StatementInsert (L _ ins)) =
            isNothing (AST.insertWith ins) && null (AST.insertOnConflict ins) && null (AST.insertReturning ins)
        supported Core.TriggerInsert (AST.StatementUpdate (L _ upd)) =
            isNothing (AST.updateWith upd) && null (AST.updateReturning upd)
        supported Core.TriggerInsert (AST.StatementDelete (L _ del)) =
            isNothing (AST.deleteWith del) && null (AST.deleteReturning del)
        supported _ _ = False
        rowColumns (AST.StatementInsert (L _ ins))
            | AST.InsertValues _ rows <- AST.insertSource ins =
                [ canonicalIdent ctx IdentColumn col
                | row <- rows
                , L _ (AST.ExprColumn (L _ (AST.Name [L _ qualifier, L _ col]))) <- row
                , canonicalIdent ctx IdentOther qualifier `elem` [Core.Ident "old", Core.Ident "new"]
                ]
        rowColumns _ = []

ruleTargetBarrier :: Text -> Core.NameRef -> Core.ScopedBarrier
ruleTargetBarrier rawTable target =
    Core.ScopedBarrier
        (Core.RelationScope target)
        Core.UnknownDDLBarrier
        (Just ("CREATE RULE on " <> rawTable))

ruleActionEffects ::
    Text -> Core.NameRef -> Maybe Core.SemanticFacts -> ([Core.CatalogOp], [Core.ScopedBarrier])
ruleActionEffects rawTable target = \case
    Nothing -> ([], [])
    Just facts ->
        let otherRefs = dedupPreserve (concatMap (filter (/= target) . opRelationRefs) (Core.factOps facts))
            extraReadOps =
                [ Core.ReadOp (Core.ReadFact ref Core.ReadSchema [] False)
                | ref <- otherRefs
                ]
            extraRefBarriers =
                [ Core.ScopedBarrier
                    (Core.RelationScope ref)
                    Core.UnknownDDLBarrier
                    (Just ("CREATE RULE action on " <> rawTable))
                | ref <- otherRefs
                ]
            propagatedBarriers = filter (propagateRuleBarrier target) (Core.factBarriers facts)
            sideEffectBarrier =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownDDLBarrier
                    (Just ("CREATE RULE side-effect action on " <> rawTable))
                | hasRuleSideEffects facts
                ]
         in (extraReadOps, extraRefBarriers ++ propagatedBarriers ++ sideEffectBarrier)

propagateRuleBarrier :: Core.NameRef -> Core.ScopedBarrier -> Bool
propagateRuleBarrier target barrier = case Core.barrierScope barrier of
    Core.RelationScope ref -> ref /= target
    _ -> True

hasRuleSideEffects :: Core.SemanticFacts -> Bool
hasRuleSideEffects facts =
    not (null (Core.factSession facts))
        || not (null (Core.factPreTx facts))
        || not (null (Core.factPostTx facts))

opRelationRefs :: Core.CatalogOp -> [Core.NameRef]
opRelationRefs = \case
    Core.ReadOp readFact -> [Core.readSource readFact]
    Core.WriteDataOp write -> Core.dataWriteTarget write : map Core.readSource (Core.dataWriteReads write)
    _ -> []

-- | Extract relation reads, type dependencies, and catalog definition for @CREATE STATISTICS@.
createStatisticsFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreateStatistics ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createStatisticsFacts ctx visitor cs baseFacts =
    case AST.createStatisticsFrom cs of
        Nothing -> appendFactBarriers [unknownStatementBarrier ctx] baseFacts
        Just (L tblSpan tblName) ->
            case relationRef ctx tblName of
                Nothing -> appendFactBarriers [unknownStatementBarrier ctx] baseFacts
                Just target ->
                    let cols = dedupPreserve (concatMap (exprColumns ctx . locValue) (AST.createStatisticsColumns cs))
                        stName =
                            fromMaybe
                                (syntheticStatsName ctx cs target)
                                (AST.createStatisticsName cs >>= nameFromAST ctx IdentRelation . locValue)
                        excluded = tblSpan : maybeToList (locSpan <$> AST.createStatisticsName cs)
                        exprReads = map Core.ReadOp (visitorReads visitor excluded Core.ReadData)
                        typeOps =
                            [ Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False)
                            | nm <- visitorTypeNames visitor
                            ]
                        defOp =
                            Core.DefineStatisticsOp
                                Core.StatisticsDef
                                    { Core.statsName = stName
                                    , Core.statsTable = target
                                    , Core.statsColumns = cols
                                    , Core.statsIfNotExists = AST.createStatisticsIfNotExists cs
                                    }
                        barriers' = addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts)
                     in appendFactOps (exprReads ++ typeOps ++ [defOp]) (replaceFactBarriers barriers' baseFacts)

syntheticStatsName :: AnalysisContext -> AST.CreateStatistics -> Core.NameRef -> Core.Name
syntheticStatsName ctx cs target =
    let exprKey =
            T.intercalate
                ","
                [ T.unwords (T.words (TE.decodeUtf8 (unsafeSliceSource ctx sp)))
                | L sp _ <- AST.createStatisticsColumns cs
                ]
     in case reverse (Core.nameParts (Core.nameRefName target)) of
            Core.Ident relTxt : revQual ->
                Core.Name (reverse (Core.Ident ("__stats_" <> relTxt <> ":" <> exprKey) : revQual))
            [] ->
                Core.Name [Core.Ident ("__stats_:" <> exprKey)]

-- | Extract catalog definition, referenced types, and query reads for @CREATE TYPE@.
createTypeFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreateStmt ->
    AST.CreateType ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createTypeFacts ctx visitor cr ct baseFacts =
    case definitionName ctx (AST.createTemp cr) (locValue (AST.createTypeName ct)) of
        Nothing -> appendFactBarriers [unknownStatementBarrier ctx] baseFacts
        Just (name, temp) ->
            let excluded = [locSpan (AST.createTypeName ct)]
                kind = AST.createTypeKind ct
                refTypes = dedupPreserve $ case kind of
                    AST.CreateTypeComposite attrs ->
                        concatMap (typeNameCoreRefs ctx . locValue . AST.typeAttrType . locValue) attrs
                    AST.CreateTypeRange mSub _ ->
                        maybe [] (typeNameCoreRefs ctx . locValue) mSub
                    AST.CreateTypeAlias (L _ tn) ->
                        typeNameCoreRefs ctx tn
                    AST.CreateTypeEnum _ ->
                        visitorTypeNames visitor
                    AST.CreateTypeEnumQuery _ ->
                        visitorTypeNames visitor
                    AST.CreateTypeShell -> []
                    AST.CreateTypeOpaque _ -> []
                peerSource = case kind of
                    AST.CreateTypeAlias (L _ ty)
                        | ctxDialect ctx == DuckDB
                        , Core.SortPeersCanDifferInResult `elem` declaredColumnStorageFeatures ctx (Just ty) ->
                            Just Core.BuiltinAliasPeers
                        | ctxDialect ctx == DuckDB
                        , null (AST.typeNameArgs ty)
                        , null (AST.typeNameSuffix ty) ->
                            Just Core.BoundAliasPeers
                    _ -> Nothing
                sources = case kind of
                    AST.CreateTypeEnumQuery _ -> visitorReads visitor excluded Core.ReadData
                    _ -> []
                typeDef =
                    Core.TypeDef
                        { Core.typeName = name
                        , Core.typeTemporary = temp
                        , Core.typeOrReplace = AST.createOrReplace cr
                        , Core.typeIfNotExists = AST.createTypeIfNotExists ct
                        , Core.typeReferencedTypes = refTypes
                        , Core.typePeerSource = peerSource
                        , Core.typeSources = sources
                        }
                opaqueBarriers = case kind of
                    AST.CreateTypeOpaque _ ->
                        [ Core.ScopedBarrier
                            (Core.ObjectScope (Core.ObjectType name))
                            Core.UnknownDDLBarrier
                            (Just ("CREATE TYPE " <> Core.nameText name))
                        ]
                    _ -> []
                barriers' =
                    addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts ++ opaqueBarriers)
             in appendFactOps [Core.DefineTypeOp typeDef] (replaceFactBarriers barriers' baseFacts)

-- | Extract catalog definition, base/check type dependencies, and expr reads for @CREATE DOMAIN@.
createDomainFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreateDomain ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createDomainFacts ctx visitor cd baseFacts =
    case ( nameFromAST ctx IdentRelation (locValue (AST.createDomainName cd))
         , typeNameCoreRefs ctx (locValue (AST.createDomainType cd))
         ) of
        (Just name, baseTy : restBaseTys) ->
            let excluded = [locSpan (AST.createDomainName cd)]
                domDef =
                    Core.DomainDef
                        { Core.domainName = name
                        , Core.domainBaseType = baseTy
                        , Core.domainReferencedTypes = dedupPreserve (restBaseTys ++ visitorTypeNames visitor)
                        }
                exprReads = map Core.ReadOp (visitorReads visitor excluded Core.ReadData)
                barriers' = addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts)
             in appendFactOps (exprReads ++ [Core.DefineDomainOp domDef]) (replaceFactBarriers barriers' baseFacts)
        _ ->
            appendFactBarriers [unknownStatementBarrier ctx] baseFacts

-- | Extract scoped semantic facts for PostgreSQL @CREATE POLICY@.
createPolicyFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.CreatePolicy ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createPolicyFacts ctx visitor cp baseFacts =
    let L tblSpan tblName = AST.createPolicyTable cp
        rawTable = TE.decodeUtf8 (unsafeSliceSource ctx tblSpan)
        excluded = [tblSpan]
        predCols =
            dedupPreserve
                ( maybe [] (exprColumns ctx . locValue) (AST.createPolicyUsing cp)
                    ++ maybe [] (exprColumns ctx . locValue) (AST.createPolicyWithCheck cp)
                )
     in case relationRef ctx tblName of
            Nothing -> appendFactBarriers [unknownStatementBarrier ctx] baseFacts
            Just target ->
                let targetRead = Core.ReadOp (Core.ReadFact target Core.ReadSchema predCols False)
                    exprReads = map Core.ReadOp (visitorReads visitor excluded Core.ReadData)
                    policyBarrier =
                        Core.ScopedBarrier
                            (Core.RelationScope target)
                            Core.UnknownDDLBarrier
                            (Just ("CREATE POLICY on " <> rawTable))
                    barriers' =
                        addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts ++ [policyBarrier])
                 in appendFactOps (targetRead : exprReads) (replaceFactBarriers barriers' baseFacts)
