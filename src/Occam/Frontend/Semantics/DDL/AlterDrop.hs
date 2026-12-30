-- | Semantic fact extraction for DROP, ALTER, RENAME, and ANALYZE DDL statements.
module Occam.Frontend.Semantics.DDL.AlterDrop (
    dropFacts,
    alterFacts,
    renameTableFacts,
    analyzeFacts,
) where

import Data.Foldable qualified as Foldable
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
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
    nameFromAST,
    nameParts,
    relationRef,
    unitSource,
    unquoteNamePart,
    unsafeSliceSource,
 )
import Occam.Frontend.Lexer (asciiUpperBS)
import Occam.Frontend.Semantics.DDL.Create (
    columnDefinition,
    columnDefinitionTypeRefs,
    constraintFromTable,
    indexRef,
    indexSchemaPlacement,
    mysqlEngineOption,
    mysqlMergeTableBarrier,
    nonUniqueIndexConstraint,
    qualifyRename,
    sqliteNullPolicy,
    triggerRef,
 )
import Occam.Frontend.Semantics.Expr (exprColumns, exprTypeNames)
import Occam.Frontend.Semantics.Facts (
    appendFactBarriers,
    appendFactOps,
    defineOrBarrier,
    replaceFactBarriers,
 )
import Occam.Frontend.Semantics.Pure (
    declaredColumnStorageFeatures,
    dedupPreserve,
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
    visitorFieldCandidates,
    visitorReads,
    visitorTypeNames,
    visitorViewReadEffects,
    visitorViewSources,
 )
import Occam.Frontend.Semantics.Sequence (
    SequenceEffect (SeqMariaNext, SeqWrite),
    pgDefaultBindingOps,
    pgDefaultSequence,
    sequenceExprEffect,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..), spanEnd)
import Occam.Parser.Dialect (DialectProfile (..), NamespaceRule (..), SemanticsProfile (..))
import Occam.Parser.Grammar (
    GrammarProfile (..),
    TableGrammar (..),
    TableOptionGrammar (..),
    isSupported,
 )
import Occam.Parser.Types (SQLDialect (..))
import Text.Read (readMaybe)

-- | Extract catalog drop operations and dependency barriers from a @DROP@ statement.
dropFacts :: AnalysisContext -> AST.DropStmt -> Core.SemanticFacts -> Core.SemanticFacts
dropFacts ctx stmt baseFacts = case locValue (AST.dropObject stmt) of
    AST.DropTrigger ->
        recordDropOrBarrier ctx stmt Core.DropRestrict False (dropTriggerObjects ctx stmt) baseFacts
    objKind
        | ctxDialect ctx == DuckDB
        , objKind `elem` [AST.DropMacro, AST.DropTableMacro]
        , Just targets <- traverse (relationRef ctx . locValue) (AST.dropNames stmt) ->
            let kind = if objKind == AST.DropTableMacro then Core.TableMacro else Core.ScalarMacro
             in appendFactOps (map (Core.DropDuckMacroOp . Core.DuckMacroRef kind) targets) baseFacts
        | objKind `elem` [AST.DropPolicy, AST.DropRule] ->
            case AST.dropOnTable stmt >>= relationRef ctx . locValue of
                Just target ->
                    appendFactOps
                        ( Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)
                            : [ Core.ChangeRuleOp target (canonicalIdent ctx IdentOther name) Core.RemoveRule
                              | objKind == AST.DropRule
                              , [L _ (AST.Name [L _ name])] <- [AST.dropNames stmt]
                              ]
                        )
                        ( appendFactBarriers
                            [ Core.ScopedBarrier
                                (Core.RelationScope target)
                                Core.UnknownDropBarrier
                                (Just (TE.decodeUtf8 (unitSource ctx)))
                            ]
                            baseFacts
                        )
                Nothing ->
                    appendFactBarriers
                        [ Core.ScopedBarrier
                            Core.GlobalScope
                            Core.UnknownStatementBarrier
                            (Just (TE.decodeUtf8 (unitSource ctx)))
                        ]
                        baseFacts
        | objKind
            `elem` [ AST.DropFunction
                   , AST.DropProcedure
                   , AST.DropMacro
                   , AST.DropAggregate
                   , AST.DropConversion
                   , AST.DropDictionary
                   , AST.DropSecret
                   ] ->
            appendFactBarriers
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownStatementBarrier
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                ]
                baseFacts
        | otherwise ->
            recordDropOrBarrier
                ctx
                stmt
                (dropMode ctx stmt objKind)
                (ctxDialect ctx == SQLite && objKind == AST.DropTable)
                (dropObjects ctx stmt objKind)
                baseFacts

dropTriggerObjects :: AnalysisContext -> AST.DropStmt -> Maybe [Core.DropObject]
dropTriggerObjects ctx stmt = traverse resolve (AST.dropNames stmt)
    where
        mTable = AST.dropOnTable stmt >>= relationRef ctx . locValue
        resolve n = do
            tName <- nameFromAST ctx IdentOther (locValue n)
            case (AST.dropOnTable stmt, mTable) of
                (Just _, Nothing) -> Nothing
                (Just _, Just table) -> Just (Core.DropTrigger (triggerRef ctx tName table))
                (Nothing, _) -> Just (Core.DropTrigger (Core.NamedTrigger tName))

dropObjects :: AnalysisContext -> AST.DropStmt -> AST.DropObject -> Maybe [Core.DropObject]
dropObjects ctx stmt kind = traverse (dropObject ctx isTemp mTable kind . locValue) (AST.dropNames stmt)
    where
        isTemp = AST.dropTemp stmt
        mTable = AST.dropOnTable stmt >>= relationRef ctx . locValue

dropObject ::
    AnalysisContext ->
    Bool ->
    Maybe Core.NameRef ->
    AST.DropObject ->
    AST.Name ->
    Maybe Core.DropObject
dropObject ctx isTemp mTable kind name = case kind of
    AST.DropTable -> dropRelation Core.TableRelation
    AST.DropView -> dropRelation Core.ViewRelation
    AST.DropMaterializedView -> dropRelation Core.MaterializedViewRelation
    AST.DropIndex -> do
        idxName <- nameFromAST ctx IdentOther name
        pure (Core.DropIndex (indexRef ctx idxName mTable))
    AST.DropSequence -> Core.DropSequence . markTemp <$> relationRef ctx name
    AST.DropSchema -> Core.DropSchema <$> nameFromAST ctx IdentRelation name
    AST.DropDatabase ->
        let ctor
                | semNamespaceRule (dialectSemantics (ctxProfile ctx)) == NamespaceOneLevel = Core.DropSchema
                | otherwise = Core.DropDatabase
         in ctor <$> nameFromAST ctx IdentRelation name
    AST.DropType -> Core.DropType <$> nameFromAST ctx IdentRelation name
    AST.DropDomain -> Core.DropDomain <$> nameFromAST ctx IdentRelation name
    AST.DropStatistics -> Core.DropStatistics <$> nameFromAST ctx IdentRelation name
    _ -> Nothing
    where
        markTemp ref = ref {Core.nameRefTemp = Core.nameRefTemp ref || isTemp}
        dropRelation relationKind = do
            ref <- relationRef ctx name
            pure (Core.DropRelation (markTemp ref) relationKind)

dropMode :: AnalysisContext -> AST.DropStmt -> AST.DropObject -> Core.DropMode
dropMode ctx stmt objKind
    | AST.dropBehavior stmt == Just AST.DropCascade = Core.DropCascade
    | objKind `elem` [AST.DropSchema, AST.DropDatabase]
        && semNamespaceRule (dialectSemantics (ctxProfile ctx)) == NamespaceOneLevel =
        Core.DropCascade
    | otherwise = Core.DropRestrict

recordDropOrBarrier ::
    AnalysisContext ->
    AST.DropStmt ->
    Core.DropMode ->
    Bool ->
    Maybe [Core.DropObject] ->
    Core.SemanticFacts ->
    Core.SemanticFacts
recordDropOrBarrier ctx stmt mode implicitDelete mObjects baseFacts = case mObjects of
    Just objects
        | not (null objects) ->
            appendFactOps
                [ Core.DropCatalogOp
                    Core.DropOp
                        { Core.dropObjects = objects
                        , Core.dropMode = mode
                        , Core.dropImplicitDelete = implicitDelete
                        , Core.dropIfExists = AST.dropIfExists stmt
                        }
                ]
                baseFacts
    _ ->
        appendFactBarriers [unknownDropBarrier ctx] baseFacts

unknownDropBarrier :: AnalysisContext -> Core.ScopedBarrier
unknownDropBarrier ctx =
    Core.ScopedBarrier Core.GlobalScope Core.UnknownDropBarrier (Just (TE.decodeUtf8 (unitSource ctx)))

-- | Extract catalog alterations, FK/constraint updates, and barriers from an @ALTER@ statement.
alterFacts ::
    AnalysisContext -> VisitorState -> AST.AlterStmt -> Core.SemanticFacts -> Core.SemanticFacts
alterFacts ctx visitor stmt baseFacts = case AST.alterObject stmt of
    AST.AlterObjectView -> alterViewFacts ctx visitor stmt baseFacts
    AST.AlterObjectType -> alterTypeFacts ctx stmt baseFacts
    AST.AlterObjectDomain -> alterDomainFacts ctx visitor stmt baseFacts
    AST.AlterObjectSequence ->
        case (relationRef ctx (locValue (AST.alterTable stmt)), AST.alterActions stmt) of
            (Just source, [L _ (AST.AlterRenameTable (L _ destination))])
                | Just name <- nameFromAST ctx IdentRelation destination ->
                    appendFactOps [Core.RenamePgSequenceOp source name] baseFacts
            _ -> appendFactBarriers [unknownAlterBarrier ctx] baseFacts
    AST.AlterObjectStatistics -> alterStatsFacts ctx stmt baseFacts
    AST.AlterObjectTable -> alterRelationFacts ctx visitor stmt baseFacts

alterRelationFacts ::
    AnalysisContext -> VisitorState -> AST.AlterStmt -> Core.SemanticFacts -> Core.SemanticFacts
alterRelationFacts ctx visitor stmt baseFacts = case relationRef ctx (locValue (AST.alterTable stmt)) of
    Nothing ->
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownAlterBarrier
                (Just (TE.decodeUtf8 (unsafeSliceSource ctx (locSpan (AST.alterTable stmt)))))
            ]
            baseFacts
    Just table ->
        let options = [opt | L _ (AST.AlterTableOption (L _ opt)) <- AST.alterActions stmt]
            route = maybeToList (mysqlMergeTableBarrier ctx options)
            (changes, ops, barriers) = Foldable.foldl' (stepAction table) ([], [], route) (AST.alterActions stmt)
            alterOp =
                [ Core.AlterTableOp
                    (Core.AlterTable table requiredKind (AST.alterOnly stmt) (AST.alterIfExists stmt) changes columnPlan)
                | not (null changes)
                ]
            columnPlan
                | ctxDialect ctx `elem` [MySQL, MariaDB] =
                    concatMap (alterColumnSteps ctx . locValue) (AST.alterActions stmt)
                | otherwise = []
            hasMutation = any (isMutation . locValue) (AST.alterActions stmt)
            finalFacts
                | hasMutation =
                    baseFacts
                        { Core.factBarriers =
                            addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts ++ barriers)
                        }
                | otherwise = appendFactBarriers barriers baseFacts
         in if ctxDialect ctx == DuckDB && any unsupportedDuckAlterDeclaration changes
                then
                    appendFactBarriers
                        [ Core.ScopedBarrier
                            Core.GlobalScope
                            Core.UnknownAlterBarrier
                            (Just "DuckDB rejects this ALTER TABLE declaration before relation lookup")
                        ]
                        finalFacts
                else appendFactOps (alterOp ++ map applyTableScope ops) finalFacts
    where
        requiredKind = if AST.alterObject stmt == AST.AlterObjectView then Just Core.ViewRelation else Nothing
        applyTableScope (Core.ReadTypeOp ref)
            | ctxDialect ctx == PostgreSQL
            , not (AST.alterOnly stmt)
            , isJust (Core.typeRefColumn ref) =
                Core.ReadTypeOp ref {Core.typeRefIncludeInherited = True}
        applyTableScope (Core.RenameOp requirement (Core.RenameColumnOp ref old new _)) =
            Core.RenameOp requirement (Core.RenameColumnOp ref old new (AST.alterOnly stmt))
        applyTableScope op = op
        isMutation = \case
            AST.AlterUpdate {} -> True
            AST.AlterDelete {} -> True
            AST.AlterStoragePartition {} -> True
            _ -> False
        stepAction table (chAcc, opAcc, bAcc) (L sp action) =
            let (chs, ops, bs) = alterChange ctx visitor table sp stmt action
             in (chAcc ++ chs, opAcc ++ ops, bAcc ++ bs)

-- A stored expression still needs its named input schemas while ADD COLUMN
-- binds the definition. Do not consume the rows until it is evaluated.
addedColumnBindingOps :: Core.AlterChange -> [Core.CatalogOp]
addedColumnBindingOps (Core.AddColumn addition) =
    case Core.columnDefault (Core.columnAdditionDefinition addition) of
        Core.StoredReadDefault _ inputs ->
            [ op
            | Core.StoredObservation effect <- Set.toList inputs
            , op <- case effect of
                Core.ObserveStoredRelation fact -> [Core.ReadOp fact {Core.readMode = Core.ReadSchema}]
                Core.ObserveLiveCatalog -> [Core.ReadCatalogOp]
                _ -> []
            ]
        _ -> []
addedColumnBindingOps _ = []

-- DuckDB rejects these ALTER declarations even if ALTER TABLE IF EXISTS
-- would otherwise skip a missing table. Do not install catalog effects.
unsupportedDuckAlterDeclaration :: Core.AlterChange -> Bool
unsupportedDuckAlterDeclaration (Core.AddColumn addition) =
    Core.columnGenerated column
        || any unsupportedConstraint constraints
        || ( Core.columnAdditionIfNotExists addition
                && (Core.columnNotNull column || any uniqueConstraint constraints)
           )
    where
        column = Core.columnAdditionDefinition addition
        constraints = Core.columnAdditionConstraints addition
        unsupportedConstraint Core.ForeignKeyConstraint {} = True
        unsupportedConstraint Core.PrimaryKeyConstraint {} = True
        unsupportedConstraint Core.CheckConstraint {} = True
        unsupportedConstraint _ = False
        uniqueConstraint Core.UniqueConstraint {} = True
        uniqueConstraint _ = False
unsupportedDuckAlterDeclaration Core.DropConstraint {} = True
unsupportedDuckAlterDeclaration _ = False

renameSourceRequirement :: AST.AlterStmt -> Core.RenameSourceRequirement
renameSourceRequirement stmt
    | AST.alterIfExists stmt = Core.RenameSourceIfExists
    | otherwise = Core.RequireRenameSource

alterViewFacts ::
    AnalysisContext -> VisitorState -> AST.AlterStmt -> Core.SemanticFacts -> Core.SemanticFacts
alterViewFacts ctx visitor stmt baseFacts = case map locValue (AST.alterActions stmt) of
    [AST.AlterViewAsQuery (L _ query)] ->
        alterViewQueryFacts ctx visitor stmt query baseFacts
    [AST.AlterRenameTable (L _ newName)] ->
        alterViewRenameFacts ctx stmt newName baseFacts
    [AST.AlterRenameColumn (L _ oldPart) (L _ newPart)] ->
        alterViewRenameColumnFacts ctx stmt oldPart newPart baseFacts
    [AST.AlterAlterColumn _ action]
        | ctxDialect ctx == PostgreSQL
        , isColumnDefault action ->
            alterRelationFacts ctx visitor stmt baseFacts
    [action]
        | isViewScopedAction action
        , Just target <- relationRef ctx (locValue (AST.alterTable stmt)) ->
            appendFactBarriers
                [ Core.ScopedBarrier
                    (Core.RelationScope target)
                    Core.UnknownViewBarrier
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                ]
                baseFacts
    _ ->
        appendFactBarriers [unknownViewBarrier ctx] baseFacts
    where
        isColumnDefault = \case
            AST.AlterSetDefault _ -> True
            AST.AlterDropDefault -> True
            _ -> False
        isViewScopedAction = \case
            AST.AlterViewSetOptions _ -> True
            AST.AlterViewResetOptions _ -> True
            AST.AlterOwnerTo _ -> True
            _ -> False

alterViewQueryFacts ::
    AnalysisContext ->
    VisitorState ->
    AST.AlterStmt ->
    AST.Query ->
    Core.SemanticFacts ->
    Core.SemanticFacts
alterViewQueryFacts ctx visitor stmt query baseFacts =
    case definitionName ctx False (locValue (AST.alterTable stmt)) of
        Just (name, temp) ->
            let excluded = [locSpan (AST.alterTable stmt)]
                sources = visitorViewSources visitor excluded
                cols = fromMaybe [] (queryOutputColumns ctx query)
                (lineage, condCols) = extractViewLineage ctx query Nothing visitor excluded
                viewDef =
                    Core.ViewDef
                        { Core.viewName = name
                        , Core.viewTemporary = temp
                        , Core.viewMaterialized = False
                        , Core.viewPopulation = Nothing
                        , Core.viewDeferredSequenceEffects = False
                        , Core.viewTypeReferences =
                            if ctxDialect ctx `elem` [DuckDB, PostgreSQL] then visitorTypeNames visitor else []
                        , Core.viewOutputTypeReferences = queryOutputTypeBindings ctx cols query
                        , Core.viewReadEffects = visitorViewReadEffects visitor sources
                        , Core.viewColumns = cols
                        , Core.viewSources = sources
                        , Core.viewFieldCandidates = visitorFieldCandidates visitor excluded
                        , Core.viewIfNotExists = False
                        , Core.viewOrReplace = True
                        , Core.viewCountsRows = classifyQueryReadMode ctx query visitor excluded == Core.ReadRowCount
                        , Core.viewHasConstantRowProjection =
                            ctxDialect ctx == SQLite && provesConstantRowProjection ctx query visitor excluded
                        , Core.viewColumnLineage = lineage
                        , Core.viewInsertProjection = Nothing
                        , Core.viewConditionColumns = condCols
                        }
                facts =
                    baseFacts
                        { Core.factBarriers =
                            addUnmodeledBarriers (visitor {vsDuckDBTableSample = False}) excluded (Core.factBarriers baseFacts)
                        }
             in appendFactOps [Core.DefineViewOp viewDef] facts
        Nothing ->
            appendFactBarriers [unknownViewBarrier ctx] baseFacts

alterViewRenameFacts ::
    AnalysisContext ->
    AST.AlterStmt ->
    AST.Name ->
    Core.SemanticFacts ->
    Core.SemanticFacts
alterViewRenameFacts ctx stmt newName =
    defineOrBarrier renameOp (unknownViewBarrier ctx)
    where
        renameOp = do
            fromRef <- relationRef ctx (locValue (AST.alterTable stmt))
            toName <- nameFromAST ctx IdentRelation newName
            let requirement
                    | ctxDialect ctx == DuckDB = Core.RequireProvenRenameSource Core.ViewRelation
                    | otherwise = renameSourceRequirement stmt
            pure
                ( Core.RenameOp
                    requirement
                    (Core.RenameRelation fromRef toName (Core.RenameInSourceSchema (indexSchemaPlacement ctx)))
                )

alterViewRenameColumnFacts ::
    AnalysisContext ->
    AST.AlterStmt ->
    AST.NamePart ->
    AST.NamePart ->
    Core.SemanticFacts ->
    Core.SemanticFacts
alterViewRenameColumnFacts ctx stmt oldPart newPart =
    defineOrBarrier renameColumnOp (unknownViewBarrier ctx)
    where
        renameColumnOp = do
            table <- relationRef ctx (locValue (AST.alterTable stmt))
            pure
                ( Core.RenameOp
                    (renameSourceRequirement stmt)
                    ( Core.RenameColumnOp
                        table
                        (canonicalIdent ctx IdentColumn oldPart)
                        (canonicalIdent ctx IdentColumn newPart)
                        False
                    )
                )

unknownViewBarrier :: AnalysisContext -> Core.ScopedBarrier
unknownViewBarrier ctx =
    Core.ScopedBarrier Core.GlobalScope Core.UnknownViewBarrier (Just (TE.decodeUtf8 (unitSource ctx)))

alterChange ::
    AnalysisContext ->
    VisitorState ->
    Core.NameRef ->
    ByteSpan ->
    AST.AlterStmt ->
    AST.AlterAction ->
    ([Core.AlterChange], [Core.CatalogOp], [Core.ScopedBarrier])
alterChange ctx visitor table actionSpan stmt action =
    case action of
        AST.AlterAddColumn ifNotExists cols position ->
            let mPos = coreColumnPosition ctx . locValue <$> position
                chs =
                    [ let (col, cons) = columnDefinition ctx Nothing cdef
                          alias
                            | ifNotExists = Nothing
                            | otherwise = AST.columnType cdef >>= alterStoragePeerAlias ctx . locValue
                       in Core.AddColumn
                            Core.ColumnAddition
                                { Core.columnAdditionDefinition = col
                                , Core.columnAdditionConstraints = cons
                                , Core.columnAdditionAlias = alias
                                , Core.columnAdditionIfNotExists = ifNotExists
                                , Core.columnAdditionPosition = mPos
                                , Core.columnAdditionDuckSkipCheck =
                                    if ifNotExists && isNothing position then duckColumnAddTypeCheck ctx cdef else Nothing
                                }
                    | L _ cdef <- cols
                    ]
                ops =
                    concatMap (columnDefinitionTypeRefs ctx table . locValue) cols
                        ++ [op | ctxDialect ctx == ClickHouse, op <- concatMap addedColumnBindingOps chs]
             in (chs, ops, [])
        AST.AlterDropColumn ifExists (L _ part) mBehavior ->
            (
                [ Core.DropColumn
                    Core.ColumnDrop
                        { Core.columnDropName = canonicalIdent ctx IdentColumn part
                        , Core.columnDropMode = dropBeh mBehavior
                        , Core.columnDropIfExists = ifExists
                        }
                ]
            , []
            , []
            )
        AST.AlterRenameColumn (L _ oldPart) (L _ newPart) ->
            ( []
            ,
                [ Core.RenameOp
                    (renameSourceRequirement stmt)
                    ( Core.RenameColumnOp
                        table
                        (canonicalIdent ctx IdentColumn oldPart)
                        (canonicalIdent ctx IdentColumn newPart)
                        False
                    )
                ]
            , []
            )
        -- Both a rejected duplicate ClickHouse CHECK and a skipped conditional
        -- ADD keep the old constraint; the catalog transition is shared.
        AST.AlterAddConstraint _ (L _ tc) -> addConstraint tc (constraintFromTable ctx Nothing tc)
        AST.AlterAddNotValid (L _ tc) -> addConstraint tc (constraintFromTable ctx Nothing tc >>= notValid)
        AST.AlterRenameConstraint (L _ from) (L _ to) ->
            ( [Core.RenameConstraint (canonicalIdent ctx IdentOther from) (canonicalIdent ctx IdentOther to)]
            , []
            , []
            )
        AST.AlterValidateConstraint (L _ name) ->
            ([Core.ValidateConstraint (canonicalIdent ctx IdentOther name)], [], [])
        AST.AlterAddIndex mName keys ->
            ([Core.AddConstraint (nonUniqueIndexConstraint ctx mName keys)], [], [])
        AST.AlterDropConstraint ifExists (L _ part) mBehavior ->
            ( [Core.DropConstraint (canonicalIdent ctx IdentOther part) (dropBeh mBehavior) ifExists]
            , []
            , []
            )
        AST.AlterDropIndex _ (L _ part) _ ->
            ([Core.DropIndexChange (canonicalIdent ctx IdentOther part)], [], [])
        AST.AlterAlterColumn (L colSp colPart) colAct ->
            let col = canonicalIdent ctx IdentColumn colPart
                refs = alterOpColumns ctx colAct
                typeOps =
                    alterOpTypeOps ctx table col colAct
                        ++ concat [pgDefaultBindingOps ctx expr | AST.AlterSetDefault (L _ expr) <- [colAct]]
                        ++ [ Core.ReadOp (Core.ReadFact ref Core.ReadSchema [] False)
                           | AST.AlterSetDefault (L _ expr) <- [colAct]
                           , Just (SeqMariaNext ref) <- [sequenceExprEffect ctx expr]
                           ]
                defaultChange
                    | ctxDialect ctx == DuckDB = Core.ReplaceColumnDefault Core.UntrackedDefaultChange
                    | ctxDialect ctx `elem` [MySQL, MariaDB, PostgreSQL] =
                        Core.ReplaceColumnDefault Core.TrackDefaultChange
                    | otherwise = Core.OtherColumnAlteration
                effect = case colAct of
                    AST.AlterType (L _ ty) _ ->
                        Core.ReplaceColumnType (declaredColumnStorageFeatures ctx (Just ty)) (alterStoragePeerAlias ctx ty)
                    AST.AlterSetNotNull
                        | ctxDialect ctx == SQLite ->
                            Core.ChangeColumnNullability (Core.SetSqliteNotNull (Core.RejectNull Core.SqliteAbort))
                        | otherwise -> Core.ChangeColumnNullability Core.SetColumnNotNull
                    AST.AlterSetNotNullOnConflict (L _ policy) ->
                        Core.ChangeColumnNullability (Core.SetSqliteNotNull (sqliteNullPolicy policy))
                    AST.AlterDropNotNull -> Core.ChangeColumnNullability Core.DropColumnNotNull
                    AST.AlterSetStatistics target -> Core.SetColumnStatistics target
                    AST.AlterAddIdentity {} | ctxDialect ctx == PostgreSQL -> Core.AddColumnIdentity
                    AST.AlterSetDefault (L _ expr)
                        | ctxDialect ctx == DuckDB
                        , Just (SeqWrite ref) <- sequenceExprEffect ctx expr ->
                            Core.ReplaceColumnDefault (Core.BindSequenceDefault ref)
                        | ctxDialect ctx == MariaDB
                        , Just (SeqMariaNext ref) <- sequenceExprEffect ctx expr ->
                            Core.ReplaceColumnDefault (Core.BindLateMariaDefault ref)
                        | Just (timing, ref) <- pgDefaultSequence ctx expr ->
                            Core.ReplaceColumnDefault (Core.BindPgDefault timing ref)
                    AST.AlterSetDefault arg
                        | calls@(_ : _) <- defaultMacroCalls ctx arg ->
                            Core.ReplaceColumnDefault (Core.BindMacroDefault calls)
                    AST.AlterDropDefault
                        | ctxDialect ctx == PostgreSQL
                        , [_] <- AST.alterActions stmt ->
                            Core.ReplaceColumnDefault Core.DropPgDefault
                    AST.AlterDropDefault
                        | ctxDialect ctx == DuckDB
                        , [_] <- AST.alterActions stmt ->
                            Core.ReplaceColumnDefault Core.DropDuckDefault
                    AST.AlterDropDefault | ctxDialect ctx == PostgreSQL -> Core.ReplaceColumnDefault Core.PossiblePgDefaultChange
                    AST.AlterSetDefault {} | ctxDialect ctx == PostgreSQL -> Core.ReplaceColumnDefault Core.PossiblePgDefaultChange
                    AST.AlterSetDefault {} -> defaultChange
                    AST.AlterDropDefault -> defaultChange
                    _ -> Core.OtherColumnAlteration
                opDetail =
                    let sliced = T.strip (TE.decodeUtf8 (unsafeSliceSource ctx (ByteSpan (spanEnd colSp) (spanEnd actionSpan))))
                     in if T.null sliced then detail else sliced
             in ([Core.AlterColumn col opDetail refs Nothing effect], typeOps, [])
        AST.AlterChangeColumn (L _ oldPart) (L _ cdef) mPos ->
            let oldName = canonicalIdent ctx IdentColumn oldPart
                newName = canonicalIdent ctx IdentColumn (locValue (AST.columnName cdef))
                renameOps =
                    [ Core.RenameOp (renameSourceRequirement stmt) (Core.RenameColumnOp table oldName newName False)
                    | oldName /= newName
                    ]
                typeOps = columnDefinitionTypeRefs ctx table cdef
             in -- The definition changes before the separate rename operation.
                ([changeModifyChange ctx oldName cdef mPos detail table], renameOps ++ typeOps, [])
        AST.AlterModifyColumn cols mPos ->
            let chs =
                    [ let colName = canonicalIdent ctx IdentColumn (locValue (AST.columnName cdef))
                       in changeModifyChange ctx colName cdef mPos detail table
                    | L _ cdef <- cols
                    ]
                ops = concatMap (columnDefinitionTypeRefs ctx table . locValue) cols
             in (chs, ops, [])
        AST.AlterRenameTable (L _ newName) ->
            case nameFromAST ctx IdentRelation newName of
                Just n ->
                    let (target, placement) = tableRenameTarget ctx table n
                     in resolvedRelationOp
                            (Core.RenameOp (renameSourceRequirement stmt) (Core.RenameRelation table target placement))
                Nothing -> unknownAlter
        AST.AlterSetSchema (L _ schema) ->
            case (nameFromAST ctx IdentRelation schema, Core.nameParts (Core.nameRefName table)) of
                (Just (Core.Name [targetSchema]), [_, ident]) ->
                    resolvedRelationOp
                        ( Core.RenameOp
                            (renameSourceRequirement stmt)
                            ( Core.RenameRelation
                                table
                                (Core.Name [targetSchema, ident])
                                (Core.RenamePgOwnerSchema Core.IndexTableSchema)
                            )
                        )
                _ -> unknownAlter
        AST.AlterStoragePartition _ partitionAction ->
            let transfer source moving = do
                    peer <- relationRef ctx (locValue source)
                    pure ([table, peer], if moving then [table, peer] else [table])
                footprint = case partitionAction of
                    AST.StoragePartitionAttachFrom source -> transfer source False
                    AST.StoragePartitionReplaceFrom source -> transfer source False
                    AST.StoragePartitionMoveTo target -> transfer target True
                    AST.StoragePartitionDrop -> Just ([table], [table])
                    AST.StoragePartitionDetach -> Just ([table], [table])
                    AST.StoragePartitionAttach -> Just ([table], [table])
             in case footprint of
                    Nothing -> unknownAlter
                    Just (inputs, targets) ->
                        let inputReads =
                                [Core.ReadFact ref Core.ReadData [] False | ref <- inputs] ++ visitorReads visitor [] Core.ReadData
                            -- Like OPTIMIZE, storage maintenance rewrites row/cardinality
                            -- history without executing a SQL INSERT or its MV route.
                            rewrite target =
                                Core.WriteDataOp
                                    Core.DataWrite
                                        { Core.dataWriteTarget = target
                                        , Core.dataWriteKind = Core.DeleteWrite Core.DeleteFilteredRows
                                        , Core.dataWriteColumns = []
                                        , Core.dataWriteUnqualifiedColumns = []
                                        , Core.dataWriteExplicitTargetGroups = []
                                        , Core.dataWriteReads = inputReads
                                        , Core.dataWriteOnly = False
                                        , Core.dataWriteOutput = Core.NoDmlOutput
                                        }
                            barriers =
                                [ Core.ScopedBarrier (Core.RelationScope target) Core.StorageMaintenanceBarrier (Just detail)
                                | target <- targets
                                ]
                         in ([], map rewrite targets, barriers)
        AST.AlterAttachPartition (L _ partName) bound ->
            case relationRef ctx partName of
                Just child ->
                    let boundTypes =
                            [ Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False)
                            | nm <- partitionBoundTypeOps ctx bound
                            ]
                     in ( []
                        , Core.AttachPartitionOp (Core.PartitionLink table child (AST.alterIfExists stmt)) : boundTypes
                        , []
                        )
                Nothing -> unknownAlter
        AST.AlterDetachPartition (L _ partName) _ _ ->
            case relationRef ctx partName of
                Just child ->
                    resolvedRelationOp
                        (Core.DetachPartitionOp (Core.PartitionLink table child (AST.alterIfExists stmt)))
                Nothing -> unknownAlter
        AST.AlterInherit (L _ parentName) ->
            case relationRef ctx parentName of
                Just parent ->
                    resolvedRelationOp (Core.AttachInheritOp (Core.PartitionLink parent table (AST.alterIfExists stmt)))
                Nothing -> unknownAlter
        AST.AlterNoInherit (L _ parentName) ->
            case relationRef ctx parentName of
                Just parent ->
                    resolvedRelationOp (Core.DetachInheritOp (Core.PartitionLink parent table (AST.alterIfExists stmt)))
                Nothing -> unknownAlter
        AST.AlterTableOption (L _ opt)
            | ctxDialect ctx `elem` [MySQL, MariaDB]
            , mysqlEngineOption opt ->
                ([Core.AlterStorageEngine], [], [])
            -- The option observes and changes this table's allocator,
            -- but its numeric outcome is left to the engine.
            | ctxDialect ctx `elem` [MySQL, MariaDB]
            , [L _ part] <- AST.tableOptionName opt
            , not (AST.namePartQuoted part)
            , T.toUpper (unquoteNamePart part) == "AUTO_INCREMENT" ->
                unknownRelationAlter
            | isSupported (tblOptMySQLCommon (tblOptions (gramTable (dialectGrammar (ctxProfile ctx)))))
            , map (T.toUpper . unquoteNamePart . locValue) (AST.tableOptionName opt)
                `elem` [["ALGORITHM"], ["LOCK"]] ->
                unknownRelationAlter
        AST.AlterOwnerTo _ -> unknownRelationAlter
        AST.AlterMaterializeTtl -> unknownRelationAlter
        AST.AlterModifySetting _ -> unknownRelationAlter
        AST.AlterSetLogged _ -> unknownRelationAlter
        AST.AlterRowLevelSecurity _ -> unknownRelationAlter
        AST.AlterUpdate assigns _ _ ->
            let writtenCols =
                    dedupPreserve
                        [ col
                        | L _ asgn <- assigns
                        , targetName <- AST.assignmentTargetNames asgn
                        , Just name <- [nameFromAST ctx IdentColumn (locValue targetName)]
                        , Just col <- [listToMaybe (reverse (Core.nameParts name))]
                        ]
                readFacts = visitorReads visitor [] Core.ReadData
                typeOps = [Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False) | nm <- visitorTypeNames visitor]
                dw =
                    Core.DataWrite
                        { Core.dataWriteTarget = table
                        , Core.dataWriteKind = Core.UpdateWrite Core.UpdateFilteredRows
                        , Core.dataWriteColumns = []
                        , Core.dataWriteUnqualifiedColumns = writtenCols
                        , Core.dataWriteExplicitTargetGroups = []
                        , Core.dataWriteReads = readFacts
                        , Core.dataWriteOnly = False
                        , Core.dataWriteOutput = Core.NoDmlOutput
                        }
             in ([], Core.WriteDataOp dw : typeOps, [])
        AST.AlterDelete _ _ ->
            let readFacts = visitorReads visitor [] Core.ReadData
                typeOps = [Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False) | nm <- visitorTypeNames visitor]
                dw =
                    Core.DataWrite
                        { Core.dataWriteTarget = table
                        , Core.dataWriteKind = Core.DeleteWrite Core.DeleteFilteredRows
                        , Core.dataWriteColumns = []
                        , Core.dataWriteUnqualifiedColumns = []
                        , Core.dataWriteExplicitTargetGroups = []
                        , Core.dataWriteReads = readFacts
                        , Core.dataWriteOnly = False
                        , Core.dataWriteOutput = Core.NoDmlOutput
                        }
             in ([], Core.WriteDataOp dw : typeOps, [])
        _ -> unknownAlter
    where
        addConstraint tc value =
            let checkTypeOps = case tc of
                    AST.TableConstraintCheck _ (L _ expr) ->
                        [ Core.ReadTypeOp (Core.TypeRefOp nm (Just table) Nothing False)
                        | nm <- exprTypeNames ctx expr
                        ]
                    _ -> []
             in maybe
                    unknownAlter
                    (\constraint -> ([Core.AddConstraint constraint], checkTypeOps, []))
                    value
        notValid (Core.CheckConstraint name columns _ inputs owner) = Just (Core.CheckConstraint name columns Core.ConstraintNotValid inputs owner)
        notValid (Core.ForeignKeyConstraint fk) = Just (Core.ForeignKeyConstraint fk {Core.foreignKeyNotValid = True})
        notValid _ = Nothing
        detail = TE.decodeUtf8 (unsafeSliceSource ctx actionSpan)
        unknownAlter =
            ( []
            , []
            , [Core.ScopedBarrier Core.GlobalScope Core.UnknownAlterBarrier (Just detail)]
            )
        unknownRelationAlter =
            ( []
            , []
            , [Core.ScopedBarrier (Core.RelationScope table) Core.UnknownAlterBarrier (Just detail)]
            )
        resolvedRelationOp op = ([], [op], [])

alterOpColumns :: AnalysisContext -> AST.AlterColumnAction -> [Core.Ident]
alterOpColumns ctx = \case
    AST.AlterSetDefault (L _ e) -> exprColumns ctx e
    AST.AlterType _ (Just (L _ u)) -> exprColumns ctx u
    AST.AlterAddIdentity _ opts ->
        dedupPreserve
            [c | L _ opt <- opts, Just (L _ e) <- [AST.tableOptionValue opt], c <- exprColumns ctx e]
    _ -> []

-- Casts in a DEFAULT or USING can read arbitrarily many types. Only a
-- simple written column type can prove stored comparison peers.
alterStoragePeerAlias :: AnalysisContext -> AST.TypeName -> Maybe Core.Name
alterStoragePeerAlias ctx ty
    | ctxDialect ctx == DuckDB
    , null (AST.typeNameArgs ty)
    , null (AST.typeNameSuffix ty)
    , AST.typeNameArrayDims ty == 0
    , [name] <- typeNameCoreRefs ctx ty =
        Just name
    | otherwise = Nothing

-- Only prove simple ADD forms without constraints. DuckDB can reject
-- constraints or bind an invalid type before its name-collision check.
duckColumnAddTypeCheck :: AnalysisContext -> AST.ColumnDef -> Maybe Core.DuckColumnAddTypeCheck
duckColumnAddTypeCheck ctx column
    | null (AST.columnConstraints column)
    , Just (L _ ty) <- AST.columnType column
    , Just name <- alterStoragePeerAlias ctx ty =
        case AST.typeNameParts ty of
            [L _ (AST.NamePart raw False)]
                | asciiUpperBS raw
                    `elem` [ "BIGINT"
                           , "BOOL"
                           , "BOOLEAN"
                           , "DOUBLE"
                           , "FLOAT"
                           , "INT"
                           , "INTEGER"
                           , "INTERVAL"
                           , "REAL"
                           , "TEXT"
                           , "VARCHAR"
                           ] ->
                    Just Core.DuckAddBuiltinType
            _ -> Just (Core.DuckAddBoundType name)
    | otherwise = Nothing

alterOpTypeOps ::
    AnalysisContext -> Core.NameRef -> Core.Ident -> AST.AlterColumnAction -> [Core.CatalogOp]
alterOpTypeOps ctx table col act =
    case act of
        AST.AlterType (L _ tn) mUsing ->
            let declared = typeNameCoreRefs ctx tn
                inputs = maybe [] (exprTypeNames ctx . locValue) mUsing
             in if ctxDialect ctx == PostgreSQL
                    -- USING is evaluated once. Its casts do not become
                    -- part of the surviving column definition.
                    then column declared ++ refs Nothing Nothing inputs
                    else column (declared ++ inputs)
        AST.AlterSetDefault (L _ e)
            | ctxDialect ctx `elem` [PostgreSQL, DuckDB] -> refs (Just table) Nothing (exprTypeNames ctx e)
            | otherwise -> column (exprTypeNames ctx e)
        AST.AlterAddIdentity _ opts ->
            column [nm | L _ opt <- opts, Just (L _ e) <- [AST.tableOptionValue opt], nm <- exprTypeNames ctx e]
        _ -> []
    where
        column = refs (Just table) (Just col)
        refs owner attr names =
            [Core.ReadTypeOp (Core.TypeRefOp nm owner attr False) | nm <- dedupPreserve names]

partitionBoundTypeOps :: AnalysisContext -> AST.PartitionBound -> [Core.Name]
partitionBoundTypeOps ctx = \case
    AST.PartitionBoundDefault -> []
    AST.PartitionBoundIn es -> concatMap (exprTypeNames ctx . locValue) es
    AST.PartitionBoundFromTo es1 es2 -> concatMap (exprTypeNames ctx . locValue) (es1 ++ es2)
    AST.PartitionBoundWith kvs -> concatMap (exprTypeNames ctx . locValue . snd) kvs

coreColumnPosition :: AnalysisContext -> AST.ColumnPosition -> Core.ColumnPosition
coreColumnPosition _ AST.ColumnPositionFirst = Core.ColumnFirst
coreColumnPosition ctx (AST.ColumnPositionAfter (L _ part)) =
    Core.ColumnAfter (canonicalIdent ctx IdentColumn part)

alterColumnSteps :: AnalysisContext -> AST.AlterAction -> [Core.AlterColumnStep]
alterColumnSteps ctx = \case
    AST.AlterAddColumn ifNotExists cols mPos ->
        let pos = coreColumnPosition ctx . locValue <$> mPos
         in [ Core.AlterStepAdd
                (canonicalIdent ctx IdentColumn (locValue (AST.columnName cdef)))
                pos
                ifNotExists
            | L _ cdef <- cols
            ]
    AST.AlterDropColumn ifExists (L _ part) _ ->
        [Core.AlterStepDrop (canonicalIdent ctx IdentColumn part) ifExists]
    AST.AlterModifyColumn cols mPos ->
        let pos = coreColumnPosition ctx . locValue <$> mPos
         in [ Core.AlterStepModify
                (canonicalIdent ctx IdentColumn (locValue (AST.columnName cdef)))
                pos
            | L _ cdef <- cols
            ]
    AST.AlterChangeColumn (L _ oldPart) (L _ cdef) mPos ->
        let oldName = canonicalIdent ctx IdentColumn oldPart
            newName = canonicalIdent ctx IdentColumn (locValue (AST.columnName cdef))
            pos = coreColumnPosition ctx . locValue <$> mPos
         in [Core.AlterStepChange oldName newName pos]
    AST.AlterRenameColumn (L _ oldPart) (L _ newPart) ->
        [ Core.AlterStepRename
            (canonicalIdent ctx IdentColumn oldPart)
            (canonicalIdent ctx IdentColumn newPart)
        ]
    -- Other actions can independently reject the entire ALTER. The column
    -- phase planner cannot certify the outcome of such mixed statements.
    _ -> [Core.AlterStepOther]

changeModifyChange ::
    AnalysisContext ->
    Core.Ident ->
    AST.ColumnDef ->
    Maybe (Located AST.ColumnPosition) ->
    Text ->
    Core.NameRef ->
    Core.AlterChange
changeModifyChange ctx colName cdef mPos detail table =
    case changeModifyRefs ctx cdef table of
        Just refs ->
            Core.AlterColumn
                colName
                detail
                refs
                (coreColumnPosition ctx . locValue <$> mPos)
                (Core.ReplaceColumnDefinition ((fst (columnDefinition ctx Nothing cdef)) {Core.columnName = colName}))
        Nothing -> Core.OtherChange detail

changeModifyRefs :: AnalysisContext -> AST.ColumnDef -> Core.NameRef -> Maybe [Core.Ident]
changeModifyRefs ctx cdef table =
    fmap (reverse . fst) (Foldable.foldl' step (Just ([], Set.empty)) (AST.columnConstraints cdef))
    where
        pushList = Foldable.foldl' pushOne
        pushOne (acc, seen) c
            | Set.member c seen = (acc, seen)
            | otherwise = (c : acc, Set.insert c seen)
        step Nothing _ = Nothing
        step (Just st) (L _ cc) = case cc of
            AST.ColumnConstraintNamed _ inner -> step (Just st) (L (ByteSpan 0 0) inner)
            AST.ColumnConstraintOnConflict inner _ -> step (Just st) (L (ByteSpan 0 0) inner)
            AST.ColumnConstraintDefault (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintCheck (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintGenerated _ (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintOnUpdate (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintEphemeral (Just (L _ e)) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintMaterialized (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintAlias (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintTtl (L _ e) -> Just (pushList st (exprColumns ctx e))
            AST.ColumnConstraintIdentity _ opts ->
                Just
                    ( pushList
                        st
                        [c | L _ opt <- opts, Just (L _ e) <- [AST.tableOptionValue opt], c <- exprColumns ctx e]
                    )
            AST.ColumnConstraintAutoIncrement
                | ctxDialect ctx `elem` [MySQL, MariaDB] -> Just st
                | otherwise -> Nothing
            AST.ColumnConstraintReferences (L _ fk)
                | not (alterParentMayBeSelf ctx (locValue (AST.foreignKeyTable fk)) table) -> Just st
                | null (AST.foreignKeyColumns fk) -> Nothing
                | otherwise ->
                    Just (pushList st (map (canonicalIdent ctx IdentColumn . locValue) (AST.foreignKeyColumns fk)))
            _ -> Just st

alterParentMayBeSelf :: AnalysisContext -> AST.Name -> Core.NameRef -> Bool
alterParentMayBeSelf ctx parent table =
    case nameParts ctx IdentRelation parent of
        Just parts -> listToMaybe (reverse parts) == listToMaybe (reverse (Core.nameParts (Core.nameRefName table)))
        Nothing -> True

-- In the MySQL family the active database at execution, not the
-- source spelling, supplies a missing destination qualifier.
tableRenameTarget ::
    AnalysisContext -> Core.NameRef -> Core.Name -> (Core.Name, Core.RenamePlacement)
tableRenameTarget ctx source target
    | ctxDialect ctx `elem` [MySQL, MariaDB] = (target, Core.RenameInCurrentDatabase indexes)
    | otherwise = (qualifyRename (Core.nameRefName source) target, Core.RenameInSourceSchema indexes)
    where
        indexes = indexSchemaPlacement ctx

-- | Extract pairwise relation renames from MySQL\/ClickHouse @RENAME TABLE@ statements.
renameTableFacts ::
    AnalysisContext ->
    [(Located AST.Name, Located AST.Name)] ->
    Core.SemanticFacts ->
    Core.SemanticFacts
renameTableFacts ctx renames baseFacts = Foldable.foldl' step baseFacts renames
    where
        step acc (L spOld oldName, L spNew newName) =
            case (relationRef ctx oldName, nameFromAST ctx IdentRelation newName) of
                (Just fromRef, Just toName) ->
                    let mkRename =
                            if ctxDialect ctx == MySQL
                                then Core.RenamePermanentRelation
                                else Core.RenameRelation
                        (target, placement) = tableRenameTarget ctx fromRef toName
                     in appendFactOps [Core.RenameOp Core.RequireRenameSource (mkRename fromRef target placement)] acc
                _ ->
                    let detail =
                            TE.decodeUtf8 (unsafeSliceSource ctx spOld)
                                <> " TO "
                                <> TE.decodeUtf8 (unsafeSliceSource ctx spNew)
                     in appendFactBarriers
                            [Core.ScopedBarrier Core.GlobalScope Core.UnknownAlterBarrier (Just detail)]
                            acc

-- | Extract relation\/column read facts and conservative barriers from an @ANALYZE@ statement.
analyzeFacts :: AnalysisContext -> AST.AnalyzeStmt -> Core.SemanticFacts -> Core.SemanticFacts
analyzeFacts ctx stmt baseFacts
    | null (AST.analyzeTables stmt) =
        appendFactBarriers
            [Core.ScopedBarrier Core.GlobalScope Core.UnknownDDLBarrier (Just (TE.decodeUtf8 (unitSource ctx)))]
            baseFacts
    | otherwise = Foldable.foldl' step baseFacts (AST.analyzeTables stmt)
    where
        step acc (L _ (AST.AnalyzeTable (L sp name) cols)) =
            case relationRef ctx name of
                Just target ->
                    let colIdents = map (canonicalIdent ctx IdentColumn . locValue) cols
                     in appendFactOps
                            [Core.ReadOp (Core.ReadFact target Core.ReadData colIdents False)]
                            ( appendFactBarriers
                                [ Core.ScopedBarrier
                                    (Core.RelationScope target)
                                    Core.UnknownDDLBarrier
                                    (Just ("ANALYZE on relation " <> rawName))
                                ]
                                acc
                            )
                Nothing ->
                    appendFactBarriers
                        [Core.ScopedBarrier Core.GlobalScope Core.UnknownRelationBarrier (Just rawName)]
                        acc
            where
                rawName = TE.decodeUtf8 (unsafeSliceSource ctx sp)

-- | Extract catalog metadata mutations and referenced types for @ALTER TYPE@.
alterTypeFacts ::
    AnalysisContext -> AST.AlterStmt -> Core.SemanticFacts -> Core.SemanticFacts
alterTypeFacts ctx stmt baseFacts =
    case nameFromAST ctx IdentRelation (locValue (AST.alterTable stmt)) of
        Nothing -> appendFactBarriers [unknownAlterBarrier ctx] baseFacts
        Just target ->
            let (ops, barriers) = Foldable.foldl' (step target) ([], []) (AST.alterActions stmt)
             in appendFactOps ops (appendFactBarriers barriers baseFacts)
    where
        step target (opAcc, bAcc) (L sp act) =
            let detail = TE.decodeUtf8 (unsafeSliceSource ctx sp)
                objBarrier =
                    Core.ScopedBarrier
                        (Core.ObjectScope (Core.ObjectType target))
                        Core.UnknownDDLBarrier
                        (Just detail)
                mkDef a = Core.AlterTypeOp (Core.AlterTypeDef target a)
                unknown = (opAcc, bAcc ++ [objBarrier])
             in case act of
                    AST.AlterRenameTable (L _ newName) ->
                        maybe
                            unknown
                            (\i -> (opAcc ++ [mkDef (Core.AlterTypeRename i)], bAcc))
                            (lastAlterIdent ctx IdentRelation newName)
                    AST.AlterTypeRenameValue _ _ ->
                        (opAcc ++ [mkDef Core.AlterTypeRenameValue], bAcc)
                    AST.AlterRenameColumn (L _ oldP) (L _ newP) ->
                        ( opAcc
                            ++ [ mkDef
                                    ( Core.AlterTypeRenameAttribute
                                        (canonicalIdent ctx IdentColumn oldP)
                                        (canonicalIdent ctx IdentColumn newP)
                                    )
                               ]
                        , bAcc
                        )
                    AST.AlterOwnerTo _ ->
                        (opAcc ++ [mkDef Core.AlterTypeOwnerTo], bAcc)
                    AST.AlterSetSchema (L _ sch) ->
                        maybe
                            unknown
                            (\s -> (opAcc ++ [mkDef (Core.AlterTypeSetSchema s)], bAcc))
                            (nameFromAST ctx IdentRelation sch)
                    AST.AlterTypeSetOptions _ ->
                        (opAcc ++ [mkDef Core.AlterTypeSetProperty], bAcc)
                    AST.AlterTypeAddValue _ _ ->
                        (opAcc ++ [mkDef Core.AlterTypeAddValue], bAcc)
                    AST.AlterTypeDropValue _ ->
                        (opAcc ++ [mkDef Core.AlterTypeSetProperty], bAcc ++ [objBarrier])
                    AST.AlterTypeAddAttribute (L _ attr) _ ->
                        let col = canonicalIdent ctx IdentColumn (locValue (AST.typeAttrName attr))
                            tys = typeNameCoreRefs ctx (locValue (AST.typeAttrType attr))
                            extraRefs = [Core.ReadTypeOp (Core.TypeRefOp r Nothing Nothing False) | r <- drop 1 tys]
                         in (opAcc ++ [mkDef (Core.AlterTypeAddAttribute col (listToMaybe tys))] ++ extraRefs, bAcc)
                    AST.AlterTypeDropAttribute _ (L _ col) beh ->
                        ( opAcc ++ [mkDef (Core.AlterTypeDropAttribute (canonicalIdent ctx IdentColumn col) (dropBeh beh))]
                        , bAcc
                        )
                    AST.AlterTypeAlterAttribute (L _ col) (L _ tn) _ ->
                        let colId = canonicalIdent ctx IdentColumn col
                            tys = typeNameCoreRefs ctx tn
                            extraRefs = [Core.ReadTypeOp (Core.TypeRefOp r Nothing Nothing False) | r <- drop 1 tys]
                         in (opAcc ++ [mkDef (Core.AlterTypeAlterAttribute colId (listToMaybe tys))] ++ extraRefs, bAcc)
                    _ -> unknown

-- | Extract catalog metadata mutations, expression reads, and referenced types for @ALTER DOMAIN@.
alterDomainFacts ::
    AnalysisContext -> VisitorState -> AST.AlterStmt -> Core.SemanticFacts -> Core.SemanticFacts
alterDomainFacts ctx visitor stmt baseFacts =
    case nameFromAST ctx IdentRelation (locValue (AST.alterTable stmt)) of
        Nothing -> appendFactBarriers [unknownAlterBarrier ctx] baseFacts
        Just target ->
            let excluded = [locSpan (AST.alterTable stmt)]
                (ops, stepBarriers) = Foldable.foldl' (step target) ([], []) (AST.alterActions stmt)
                typeOps =
                    [ Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False)
                    | nm <- visitorTypeNames visitor
                    ]
                readOps = map Core.ReadOp (visitorReads visitor excluded Core.ReadData)
                barriers' =
                    addUnmodeledBarriers visitor excluded (Core.factBarriers baseFacts ++ stepBarriers)
             in appendFactOps (readOps ++ typeOps ++ ops) (replaceFactBarriers barriers' baseFacts)
    where
        step target (opAcc, bAcc) (L sp act) =
            let detail = TE.decodeUtf8 (unsafeSliceSource ctx sp)
                objBarrier =
                    Core.ScopedBarrier
                        (Core.ObjectScope (Core.ObjectDomain target))
                        Core.UnknownDDLBarrier
                        (Just detail)
                mkDef a = Core.AlterDomainOp (Core.AlterDomainDef target a)
                unknown = (opAcc, bAcc ++ [objBarrier])
             in case act of
                    AST.AlterDomainSetDefault _ -> (opAcc ++ [mkDef Core.AlterDomainSetDefault], bAcc)
                    AST.AlterDomainDropDefault -> (opAcc ++ [mkDef Core.AlterDomainDropDefault], bAcc)
                    AST.AlterDomainSetNotNull -> (opAcc ++ [mkDef Core.AlterDomainSetNotNull], bAcc)
                    AST.AlterDomainDropNotNull -> (opAcc ++ [mkDef Core.AlterDomainDropNotNull], bAcc)
                    AST.AlterDomainAddConstraint _ _ -> (opAcc ++ [mkDef Core.AlterDomainAddConstraint], bAcc)
                    AST.AlterDomainDropConstraint ifEx (L _ cName) beh ->
                        ( opAcc
                            ++ [ mkDef
                                    ( Core.AlterDomainDropConstraint
                                        (canonicalIdent ctx IdentOther cName)
                                        (dropBeh beh)
                                        ifEx
                                    )
                               ]
                        , bAcc
                        )
                    AST.AlterDomainRenameConstraint (L _ oldC) (L _ newC) ->
                        ( opAcc
                            ++ [ mkDef
                                    ( Core.AlterDomainRenameConstraint
                                        (canonicalIdent ctx IdentOther oldC)
                                        (canonicalIdent ctx IdentOther newC)
                                    )
                               ]
                        , bAcc
                        )
                    AST.AlterDomainValidateConstraint _ ->
                        (opAcc ++ [mkDef Core.AlterDomainValidateConstraint], bAcc)
                    AST.AlterRenameTable (L _ newName) ->
                        maybe
                            unknown
                            (\i -> (opAcc ++ [mkDef (Core.AlterDomainRename i)], bAcc))
                            (lastAlterIdent ctx IdentRelation newName)
                    AST.AlterSetSchema (L _ sch) ->
                        maybe
                            unknown
                            (\s -> (opAcc ++ [mkDef (Core.AlterDomainSetSchema s)], bAcc))
                            (nameFromAST ctx IdentRelation sch)
                    AST.AlterOwnerTo _ ->
                        (opAcc ++ [mkDef Core.AlterDomainOwnerTo], bAcc)
                    _ -> unknown

-- | Extract catalog metadata mutations for @ALTER STATISTICS@.
alterStatsFacts ::
    AnalysisContext -> AST.AlterStmt -> Core.SemanticFacts -> Core.SemanticFacts
alterStatsFacts ctx stmt baseFacts =
    case nameFromAST ctx IdentRelation (locValue (AST.alterTable stmt)) of
        Nothing -> appendFactBarriers [unknownAlterBarrier ctx] baseFacts
        Just target ->
            let (ops, barriers) = Foldable.foldl' (step target) ([], []) (AST.alterActions stmt)
             in appendFactOps ops (appendFactBarriers barriers baseFacts)
    where
        ifEx = AST.alterIfExists stmt
        step target (opAcc, bAcc) (L sp act) =
            let detail = TE.decodeUtf8 (unsafeSliceSource ctx sp)
                objBarrier =
                    Core.ScopedBarrier
                        (Core.ObjectScope (Core.ObjectStatistics target))
                        Core.UnknownDDLBarrier
                        (Just detail)
                mkDef a = Core.AlterStatisticsOp (Core.AlterStatisticsDef target ifEx a)
                unknown = (opAcc, bAcc ++ [objBarrier])
             in case act of
                    AST.AlterStatsSetTarget Nothing ->
                        (opAcc ++ [mkDef (Core.AlterStatisticsSetStatistics Nothing)], bAcc)
                    AST.AlterStatsSetTarget (Just (L _ e)) ->
                        maybe
                            unknown
                            (\mInt -> (opAcc ++ [mkDef (Core.AlterStatisticsSetStatistics mInt)], bAcc))
                            (parseStatsTarget e)
                    AST.AlterRenameTable (L _ newName) ->
                        maybe
                            unknown
                            (\i -> (opAcc ++ [mkDef (Core.AlterStatisticsRename i)], bAcc))
                            (lastAlterIdent ctx IdentRelation newName)
                    AST.AlterSetSchema (L _ sch) ->
                        maybe
                            unknown
                            (\s -> (opAcc ++ [mkDef (Core.AlterStatisticsSetSchema s)], bAcc))
                            (nameFromAST ctx IdentRelation sch)
                    AST.AlterOwnerTo _ ->
                        (opAcc ++ [mkDef Core.AlterStatisticsOwnerTo], bAcc)
                    _ -> unknown

parseStatsTarget :: AST.Expr -> Maybe (Maybe Int)
parseStatsTarget = \case
    AST.ExprLiteral (AST.Literal _ raw) -> Just <$> readMaybe (T.unpack (TE.decodeUtf8 raw))
    AST.ExprUnary AST.UnaryNegate (L _ (AST.ExprLiteral (AST.Literal _ raw))) ->
        Just . negate <$> readMaybe (T.unpack (TE.decodeUtf8 raw))
    AST.ExprUnary AST.UnaryPositive (L _ inner) -> parseStatsTarget inner
    AST.ExprParen (L _ inner) -> parseStatsTarget inner
    AST.ExprDefault -> Just Nothing
    _ -> Nothing

dropBeh :: Maybe AST.DropBehavior -> Core.DropMode
dropBeh (Just AST.DropCascade) = Core.DropCascade
dropBeh _ = Core.DropRestrict

lastAlterIdent :: AnalysisContext -> IdentifierClass -> AST.Name -> Maybe Core.Ident
lastAlterIdent ctx cls astName =
    nameFromAST ctx cls astName >>= listToMaybe . reverse . Core.nameParts

unknownAlterBarrier :: AnalysisContext -> Core.ScopedBarrier
unknownAlterBarrier ctx =
    Core.ScopedBarrier Core.GlobalScope Core.UnknownAlterBarrier (Just (TE.decodeUtf8 (unitSource ctx)))
