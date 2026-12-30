-- | ALTER TABLE: column, constraint, index, and partition/inheritance-routing changes.
module Occam.Dependency.Alter (
    constraintColumnsOf,
    introducedForeignKeysOf,
    dropColumnDependentViews,
    DropConstraintEffects (dceDependentConstraints),
    dropConstraintEffects,
    viewDependsOnColumn,
    processAlterTable,
    MySQLAlterPlan (..),
    PlannedMariaDBAlter (..),
    planMySQLFamilyAlter,
    applyPlannedAlterChanges,
    setPlannedColumnOrder,
    processAttachPartition,
    processDetachPartition,
    processAttachInherit,
    processDetachInherit,
    applyAlterChange,
    renameConstraintName,
    validateConstraintValue,
    indexKeyName,
    processAlterType,
    renameTypeReferences,
    processAlterDomain,
    processAlterStatistics,
) where

import Control.Monad (guard, when)
import Control.Monad.Trans.State.Strict (State, get, modify')
import Data.Foldable qualified as Foldable
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (
    AlterChange (..),
    AlterColumnStep (..),
    AlterDomainAction (..),
    AlterDomainDef (..),
    AlterStatisticsAction (..),
    AlterStatisticsDef (..),
    AlterTable (..),
    AlterTypeAction (..),
    AlterTypeDef (..),
    CheckAlterPolicy (..),
    CheckBinding (..),
    ColumnAddition (..),
    ColumnAlteration (..),
    ColumnConflictEffect (..),
    ColumnConstraintRetention (..),
    ColumnDef (..),
    ColumnDefault (StoredReadDefault),
    ColumnDefaultTracking (..),
    ColumnDrop (..),
    ColumnNullabilityChange (..),
    ColumnPosition (..),
    ColumnReadInput (..),
    ColumnReadTiming (..),
    ColumnStorageFeature (SortPeersCanDifferInResult),
    Constraint (..),
    ConstraintValidity (..),
    DropMode (..),
    DuckColumnAddTypeCheck (..),
    ForeignKey (..),
    Ident (..),
    IndexSchemaPlacement (IndexTableSchema),
    KeyColumns,
    Name (..),
    NameRef (..),
    PartitionLink (..),
    ReadMode (..),
    RelationKind (..),
    foreignKeyChildColumns,
    keyMembers,
    lowerIdent,
    sameKeyMembers,
    temporalConstraint,
    temporalKey,
    uncertainRowRollback,
 )
import Occam.Core.Semantics (
    AlterColumnPhasePolicy (..),
    BarrierReason (SQLiteAlterValidationBarrier, SQLiteRejectedAlterBarrier, UnknownAlterBarrier),
    BarrierScope (GlobalScope, SessionStateScope),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    ScopedBarrier (..),
    TriggerColumnRef (..),
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Barrier (
    domainTouchKeys,
    indexTouchKeys,
    relationTouchKeys,
    sequenceTouchKeys,
    statsTouchKeys,
    typeTouchKeys,
 )
import Occam.Dependency.Define (
    bindDefaultSequence,
    bindLateMariaDefault,
    bindMacroDefault,
    boundTypeHasResultPeers,
    clearDefaultReadEffects,
    installColumnInputs,
    installPgDefault,
    resolveTypeOrDomainDeps,
    retainBoundDefaultSchemaDeps,
 )
import Occam.Dependency.Drop (
    InsertBindingDrop (SourceColumns),
    detachRelationBindings,
    disputedViewInsertSource,
    recordDroppedForeignKeys,
    recordDroppedViewBindings,
    removeRelationCascade,
 )
import Occam.Dependency.Query (
    PgClassClaim (PgKeyConstraintClaim),
    allForeignKeys,
    childrenOf,
    constraintColumnsOf,
    constraintIndexDeps,
    constraintNameIdent,
    detachedKeyDeps,
    domainStateAllDeps,
    duckDBForeignKeyReleaseDeps,
    duckDBHasBoundForeignKeyChild,
    duckDBHasBoundStandaloneIndex,
    duckDBIndexReleaseDeps,
    duckDBRetainedIndexDrops,
    exactReleasedRelationStillVacant,
    foreignKeyParentKeys,
    hasUnprovenTemporalForeignKeyDefinition,
    hasUnresolvedForeignKeyDefinition,
    indexRelationKey,
    installConstraints,
    knownIndex,
    namedPgBackingIndex,
    ownedReleaseDeps,
    ownedSequencesForColumn,
    partitionChildrenOf,
    pgClassClaims,
    pgClassNamespaceKnown,
    reachableRelations,
    recordForeignKeyRemovals,
    referencedParentColumns,
    relationAllDeps,
    relationAndAncestors,
    relationConstraintDeps,
    relationDefinitionDeps,
    relationOwnedIndexes,
    relationReadDeps,
    relationSlotDeps,
    relationTargetDeps,
    releaseGeneratedObjects,
    releaseNamedObject,
    schemaPrefixDeps,
    sqliteDropColumnDanglingViewDeps,
    sqliteExactRelationSlotHasIndex,
    sqliteTriggerColumnTarget,
    sqliteTriggerColumnValidationDeps,
    sqliteTriggerValidationSources,
    sqliteValidationDepsAfterReleases,
    statsStateDeps,
    typeNameDeps,
    typeShadowDeps,
    typeStateAllDeps,
    viewSourceRequirements,
    viewSourcesBound,
 )
import Occam.Dependency.Resolve (
    postgresDomainTarget,
    resolveDomainKeys,
    resolveDuckAlterTypeKeys,
    resolveRelationKeys,
    resolveStatisticsKeys,
    resolveTypeKeys,
    tableSchemaIndexKey,
    uncertainTypeOwner,
 )
import Occam.Dependency.State (
    AllocationOwner (..),
    Catalog (..),
    ConstraintKey,
    ConstraintState (..),
    DefaultSequenceBinding (..),
    DomainState (..),
    Eval (..),
    IndexKey (..),
    IndexState (..),
    OwnedKey (..),
    PgConstraintBacking (..),
    RelationKey (..),
    RelationNameEvent (CoupledName),
    RelationState (..),
    RemovalInfo (..),
    RemovalKind (..),
    ScanState,
    SessionState (sessAlterColumnPhases, sessDefaultRelationSchema, sessSettingsSurviveRollback),
    StatisticsState (..),
    TriggerState (triggerStateOwnerColumnRefs, triggerStateTable),
    TypeState (..),
    addBarrier,
    addDeps,
    addTouches,
    ambiguousMutation,
    appendShapeColumn,
    clearRemovedColumn,
    declaredColumnOrder,
    declaredShape,
    definedRelationKind,
    deleteConstraint,
    deleteIndex,
    deleteSequence,
    deleteStatistics,
    duckDBDeclaredColumns,
    duckDBReadOnlyRelationBarrier,
    forgetShapeOrder,
    hasDeclaredColumn,
    insertRelation,
    lookupRelation,
    modifyCatalog,
    modifyRelation,
    nameLast,
    newRelation,
    recordExternalInputs,
    recordRelationNameEvent,
    recordRemovedColumn,
    recordRemovedRelation,
    relColumns,
    removeShapeColumns,
    setColumnStorageFeatures,
    sqliteDeclaredColumns,
 )

import Occam.Dependency.State.Catalog (putConstraintState, sequenceOrigins, storageProofCurrent)

-- Constraint columns

-- ALTER TABLE

-- | Find foreign keys introduced by ADD CONSTRAINT or ADD COLUMN changes.
introducedForeignKeysOf :: AlterChange -> [ForeignKey]
introducedForeignKeysOf change =
    case change of
        AddConstraint (ForeignKeyConstraint foreignKey) -> [foreignKey]
        AddColumn addition ->
            [fk | ForeignKeyConstraint fk <- columnAdditionConstraints addition]
        _ -> []

-- | Find views dependent on the dropped column via column lineage.
dropColumnDependentViews :: SessionState -> Catalog -> RelationKey -> Ident -> [RelationKey]
dropColumnDependentViews session catalog tableKey column =
    [ viewKey
    | viewKey <- Map.keys (catalogRelations catalog)
    , viewKey /= tableKey
    , viewDependsOnColumn session catalog Set.empty tableKey column viewKey
    ]

-- | Test transitive view lineage for dependence on one source column.
viewDependsOnColumn ::
    SessionState ->
    Catalog ->
    Set RelationKey ->
    RelationKey ->
    Ident ->
    RelationKey ->
    Bool
viewDependsOnColumn session catalog visited tableKey column viewKey =
    viewTransitiveDependsOn session catalog visited tableKey column viewKey Nothing

viewTransitiveDependsOn ::
    SessionState ->
    Catalog ->
    Set RelationKey ->
    RelationKey ->
    Ident ->
    RelationKey ->
    Maybe (Set Ident) ->
    Bool
viewTransitiveDependsOn session catalog visited tableKey column currentKey requestedCols
    | Set.member currentKey visited = False
    | otherwise =
        case Map.lookup currentKey (catalogRelations catalog) of
            Just relation
                | relKind relation `elem` [ViewRelation, MaterializedViewRelation] ->
                    let visited' = Set.insert currentKey visited
                        reqs = viewSourceRequirements session catalog currentKey relation requestedCols
                     in any (checkSource visited') (Map.toList reqs)
                | otherwise ->
                    currentKey == tableKey
                        && case requestedCols of
                            Nothing -> True
                            Just cols -> Set.member column cols
            Nothing -> False
    where
        checkSource visited' (sourceKey, neededCols)
            | sourceKey == tableKey =
                case neededCols of
                    Nothing -> True
                    Just cols -> Set.member column cols
            | otherwise =
                viewTransitiveDependsOn session catalog visited' tableKey column sourceKey neededCols

-- | Result of planning a MySQL-family @ALTER TABLE@ statement before mutating the catalog.
data PlannedMariaDBAlter = PlannedMariaDBAlter
    { plannedFinalOrder :: ![Ident]
    , plannedOriginalColumns :: !(Set Text)
    -- ^ Lowercased original column names for @IF NOT EXISTS@ evaluation.
    }
    deriving (Eq, Show)

data MySQLAlterPlan
    = MySQLAlterRejected !Text
    | MySQLAlterPlanned !PlannedMariaDBAlter
    | MySQLAlterUnplanned
    deriving (Eq, Show)

data FieldEntry = FieldEntry
    { feId :: !Int
    , feOrigName :: !(Maybe Ident)
    , feName :: !Ident
    , feAdded :: !Bool
    }
    deriving (Eq, Show)

{- | Plan a MySQL-family @ALTER TABLE@ on a single unambiguously resolved plain table.
MariaDB uses the verified @sql_table.cc@ phase ordering (DROP -> CHANGE\/RENAME -> ADD\/MODIFY).
MySQL uses conservative anchor checks only and does not assume MariaDB multi-action phase rules.
-}
planMySQLFamilyAlter :: SessionState -> Catalog -> AlterTable -> MySQLAlterPlan
planMySQLFamilyAlter session catalog alter =
    case sessAlterColumnPhases session of
        AlterColumnPhasesNone -> MySQLAlterUnplanned
        policy
            | isJust (alterTableRequiredKind alter) -> MySQLAlterUnplanned
            | null (alterTableColumnPlan alter) -> MySQLAlterUnplanned
            | AlterStepOther `elem` alterTableColumnPlan alter -> MySQLAlterUnplanned
            | any isOtherChange (alterTableChanges alter) -> MySQLAlterUnplanned
            | [key] <- resolveRelationKeys session catalog (alterTableTarget alter)
            , Just relation <- lookupRelation catalog key
            , Just _ <- relDefinition relation
            , relKind relation == TableRelation
            , not (relFromQuery relation)
            , not (relOpaqueLike relation)
            , Set.null (relCreationFallbacks relation)
            , Set.null (relPartitionParents relation)
            , Set.null (relInheritParents relation)
            , Just initialOrder <- declaredColumnOrder relation
            , uniqueLowerNames initialOrder ->
                case policy of
                    AlterColumnPhasesMariaDB ->
                        planMariaDBAlter session catalog key relation initialOrder (alterTableColumnPlan alter)
                    AlterColumnPhasesMySQLConservative ->
                        planMySQLConservative initialOrder (alterTableColumnPlan alter)
            | otherwise -> MySQLAlterUnplanned
    where
        isOtherChange OtherChange {} = True
        isOtherChange _ = False
        uniqueLowerNames names = Set.size (Set.fromList (map lowerIdent names)) == length names

-- MySQL 8.4 multi-action phase ordering is not natively verified here, so only
-- reject placement anchors that cannot exist under any phase ordering.
planMySQLConservative :: [Ident] -> [AlterColumnStep] -> MySQLAlterPlan
planMySQLConservative initialOrder steps =
    let origLower = Set.fromList (map lowerIdent initialOrder)
        introduced =
            Set.fromList
                [ lowerIdent nm
                | step <- steps
                , nm <- case step of
                    AlterStepAdd n _ _ -> [n]
                    AlterStepChange _ new _ -> [new]
                    AlterStepRename _ new -> [new]
                    _ -> []
                ]
        available = Set.union origLower introduced
        checkStep = \case
            AlterStepAdd name (Just (ColumnAfter anchor)) ifNotExists
                | not (ifNotExists && Set.member (lowerIdent name) origLower) ->
                    checkSelfOrMissing name [name] anchor available
            AlterStepModify name (Just (ColumnAfter anchor)) ->
                checkSelfOrMissing name [name] anchor available
            AlterStepChange oldName newName (Just (ColumnAfter anchor)) ->
                checkSelfOrMissing oldName [oldName, newName] anchor available
            _ -> Nothing
     in maybe MySQLAlterUnplanned MySQLAlterRejected (listToMaybe (mapMaybe checkStep steps))
    where
        checkSelfOrMissing label selfNames anchor available
            | lowerIdent anchor `elem` map lowerIdent selfNames =
                Just ("ER1054: column '" <> identText label <> "' cannot be positioned after itself")
            | Set.notMember (lowerIdent anchor) available =
                Just ("ER1054: unknown column '" <> identText anchor <> "' in position clause")
            | otherwise = Nothing

planMariaDBAlter ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationState ->
    [Ident] ->
    [AlterColumnStep] ->
    MySQLAlterPlan
planMariaDBAlter session catalog key relation initialOrder steps
    | any blockedDrop steps = MySQLAlterUnplanned
    | otherwise =
        case runMariaDBPhases initialOrder steps of
            Left detail -> MySQLAlterRejected detail
            Right Nothing -> MySQLAlterUnplanned
            Right (Just finalOrder)
                | hasOverlappingRenames steps -> MySQLAlterUnplanned
                | otherwise ->
                    MySQLAlterPlanned
                        PlannedMariaDBAlter
                            { plannedFinalOrder = finalOrder
                            , plannedOriginalColumns = origLower
                            }
    where
        origLower = Set.fromList (map lowerIdent initialOrder)
        blockedDrop (AlterStepDrop col _)
            | Set.member (lowerIdent col) origLower =
                dropBlockedForPlan session catalog key relation col
        blockedDrop _ = False
        hasOverlappingRenames stps =
            let pairs =
                    [ (lowerIdent old, lowerIdent new)
                    | s <- stps
                    , (old, new) <- case s of
                        AlterStepChange o n _ | lowerIdent o /= lowerIdent n -> [(o, n)]
                        AlterStepRename o n | lowerIdent o /= lowerIdent n -> [(o, n)]
                        _ -> []
                    ]
                srcs = Set.fromList (map fst pairs)
                dsts = Set.fromList (map snd pairs)
             in not (Set.disjoint srcs dsts)

dropBlockedForPlan :: SessionState -> Catalog -> RelationKey -> RelationState -> Ident -> Bool
dropBlockedForPlan session catalog key relation column =
    let effects = dropColumnEffects session catalog key relation column
        usedByExpression =
            any
                (any (Set.member column) . Map.delete column)
                [relGeneratedInputs relation, relDefaultInputs relation]
                || any (any ((== LocalColumn column) . snd)) (Map.delete column (relColumnReadEffects relation))
        usedByCheck =
            isJust (relCheckAlterPolicy relation)
                && tableOwnedConstraintUsesColumn isCheckConstraint catalog key relation column
        hasBlockingConstraint =
            any
                ( maybe
                    False
                    ( \st -> case constraintValue st of
                        ForeignKeyConstraint {} -> True
                        CheckConstraint {} -> True
                        _ -> False
                    )
                    . (`Map.lookup` catalogConstraints catalog)
                )
                (dceSameTableConstraints effects)
     in usedByExpression
            || usedByCheck
            || hasBlockingConstraint
            || dceHasExternalDependents effects

runMariaDBPhases :: [Ident] -> [AlterColumnStep] -> Either Text (Maybe [Ident])
runMariaDBPhases initialOrder steps = do
    let origLower = Set.fromList (map lowerIdent initialOrder)
        initFields =
            [ FieldEntry i (Just col) col False
            | (i, col) <- zip [0 ..] initialOrder
            ]
        nextId0 = length initialOrder
    -- Phase 1: DROP against original fields.
    fields1 <- Foldable.foldlM applyDrop initFields steps
    -- Phase 2a: CHANGE and RENAME name updates against surviving original fields.
    mPhase2a <- Foldable.foldlM applyRenameUpdate (Just (fields1, Set.empty, [])) steps
    case mPhase2a of
        Nothing -> Right Nothing
        Just (fields2a, changedIds, pendingMovesRev) -> do
            -- Phase 2b: CHANGE placement moves in statement order.
            mFields2b <- Foldable.foldlM applyChangeMove (Just fields2a) (reverse pendingMovesRev)
            case mFields2b of
                Nothing -> Right Nothing
                Just fields2b -> do
                    -- Phase 3: ADD and MODIFY in statement order.
                    mFields3 <- Foldable.foldlM (applyAddOrModify origLower changedIds) (Just (fields2b, nextId0)) steps
                    case mFields3 of
                        Nothing -> Right Nothing
                        Just (fields3, _)
                            | null fields3 ->
                                Left "ER1090: cannot delete all columns with ALTER TABLE"
                            | hasDuplicateNames fields3 ->
                                Left "ER1060: duplicate column name"
                            | otherwise ->
                                Right (Just (map feName fields3))
    where
        hasDuplicateNames fs =
            let names = map (lowerIdent . feName) fs
             in Set.size (Set.fromList names) /= length names
        findByOrig target = Foldable.find ((== Just (lowerIdent target)) . fmap lowerIdent . feOrigName)
        findByCurrent target = Foldable.find ((== lowerIdent target) . lowerIdent . feName)
        findForModify target =
            Foldable.find
                ( \e ->
                    fmap lowerIdent (feOrigName e) == Just (lowerIdent target)
                        || (feAdded e && lowerIdent (feName e) == lowerIdent target)
                )
        removeById fid = filter ((/= fid) . feId)
        insertAfterId fid entry anchor fields =
            case break ((== fid) . feId) fields of
                (_, []) -> Nothing
                _ ->
                    let rest = removeById fid fields
                     in insertAfterAnchor entry anchor rest
        insertAfterAnchor entry anchor fields =
            case break ((== lowerIdent anchor) . lowerIdent . feName) fields of
                (_, []) -> Nothing
                (before, matched : after) -> Just (before ++ [matched, entry] ++ after)
        updateEntryName fid newName =
            map (\e -> if feId e == fid then e {feName = newName} else e)
        applyDrop fields (AlterStepDrop col ifExists) =
            case findByOrig col fields of
                Nothing
                    | ifExists -> Right fields
                    | otherwise -> Left ("ER1091: cannot drop column '" <> identText col <> "'")
                Just entry -> Right (removeById (feId entry) fields)
        applyDrop fields _ = Right fields
        applyRenameUpdate Nothing _ = Right Nothing
        applyRenameUpdate (Just (fields, changedIds, moves)) step = case step of
            AlterStepChange oldName newName mPos ->
                case findByOrig oldName fields of
                    Nothing -> Left ("ER1054: unknown column '" <> identText oldName <> "'")
                    Just entry
                        | Set.member (feId entry) changedIds -> Right Nothing
                        | otherwise ->
                            let fields' = updateEntryName (feId entry) newName fields
                                moves' = case mPos of
                                    Just pos -> (feId entry, oldName, newName, pos) : moves
                                    Nothing -> moves
                             in Right (Just (fields', Set.insert (feId entry) changedIds, moves'))
            AlterStepRename oldName newName ->
                case findByOrig oldName fields of
                    Nothing -> Left ("ER1054: unknown column '" <> identText oldName <> "'")
                    Just entry
                        | Set.member (feId entry) changedIds -> Right Nothing
                        | otherwise ->
                            Right
                                (Just (updateEntryName (feId entry) newName fields, Set.insert (feId entry) changedIds, moves))
            _ -> Right (Just (fields, changedIds, moves))
        applyChangeMove Nothing _ = Right Nothing
        applyChangeMove (Just fields) (fid, oldName, newName, pos) =
            case Foldable.find ((== fid) . feId) fields of
                Nothing -> Left ("ER1054: unknown column '" <> identText oldName <> "'")
                Just entry -> case pos of
                    ColumnFirst -> Right (Just (entry : removeById fid fields))
                    ColumnAfter anchor
                        | lowerIdent anchor == lowerIdent oldName || lowerIdent anchor == lowerIdent newName ->
                            Left ("ER1054: column '" <> identText oldName <> "' cannot be positioned after itself")
                        | otherwise ->
                            case insertAfterId fid entry anchor fields of
                                Just fields' -> Right (Just fields')
                                Nothing
                                    -- Cross-rename CHANGE anchor (old vs new name) is left conservative.
                                    | any
                                        ( \e ->
                                            feId e /= fid
                                                && fmap lowerIdent (feOrigName e) == Just (lowerIdent anchor)
                                                && lowerIdent (feName e) /= lowerIdent anchor
                                        )
                                        fields ->
                                        Right Nothing
                                    | otherwise ->
                                        Left ("ER1054: unknown column '" <> identText anchor <> "' in position clause")
        applyAddOrModify _ _ Nothing _ = Right Nothing
        applyAddOrModify origLower changedIds (Just (fields, nextId)) step = case step of
            AlterStepAdd name mPos ifNotExists
                | ifNotExists && Set.member (lowerIdent name) origLower ->
                    Right (Just (fields, nextId))
                | isJust (findByCurrent name fields) ->
                    Left ("ER1060: duplicate column name '" <> identText name <> "'")
                | otherwise ->
                    let entry = FieldEntry nextId Nothing name True
                     in case mPos of
                            Nothing -> Right (Just (fields ++ [entry], nextId + 1))
                            Just ColumnFirst -> Right (Just (entry : fields, nextId + 1))
                            Just (ColumnAfter anchor)
                                | lowerIdent anchor == lowerIdent name ->
                                    Left ("ER1054: column '" <> identText name <> "' cannot be positioned after itself")
                                | Just fields' <- insertAfterAnchor entry anchor fields ->
                                    Right (Just (fields', nextId + 1))
                                | otherwise ->
                                    Left ("ER1054: unknown column '" <> identText anchor <> "' in position clause")
            AlterStepModify name mPos ->
                case findForModify name fields of
                    Nothing -> Left ("ER1054: unknown column '" <> identText name <> "'")
                    Just entry
                        | not (feAdded entry) && Set.member (feId entry) changedIds ->
                            Right Nothing
                        | otherwise -> case mPos of
                            Nothing -> Right (Just (fields, nextId))
                            Just ColumnFirst -> Right (Just (entry : removeById (feId entry) fields, nextId))
                            Just (ColumnAfter anchor)
                                | lowerIdent anchor == lowerIdent name
                                    || lowerIdent anchor == lowerIdent (feName entry) ->
                                    Left ("ER1054: column '" <> identText name <> "' cannot be positioned after itself")
                                | Just fields' <- insertAfterId (feId entry) entry anchor fields ->
                                    Right (Just (fields', nextId))
                                | otherwise ->
                                    Left ("ER1054: unknown column '" <> identText anchor <> "' in position clause")
            _ -> Right (Just (fields, nextId))

-- | Apply a subset of changes from a planned @ALTER TABLE@ statement in phase order.
applyPlannedAlterChanges :: ScanState -> StatementId -> AlterTable -> [AlterChange] -> State Eval ()
applyPlannedAlterChanges _ _ _ [] = pure ()
applyPlannedAlterChanges _ sid alter changes = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        introducedForeignKeys = concatMap introducedForeignKeysOf changes
        foreignKeyDeps child =
            Set.unions
                [ relationReadDeps
                    session
                    catalog
                    parentKey
                    (if foreignKeyNotValid foreignKey then ReadSchema else ReadData)
                    []
                    False
                | foreignKey <- introducedForeignKeys
                , parentKey <- foreignKeyParentKeys session catalog child foreignKey
                ]
    case resolveRelationKeys session catalog (alterTableTarget alter) of
        [key] -> do
            modify' (addDeps (relationTargetDeps session catalog key (alterTableTarget alter)))
            alterRelationKey session sid (alterTableOnly alter) changes (foreignKeyDeps key) key
            when (any isCascade changes) do
                modify' (recordDroppedForeignKeys sid catalog)
                modify' (recordDroppedViewBindings sid catalog)
        _ -> pure ()
    where
        isCascade (DropColumn dropRequest) = columnDropMode dropRequest == DropCascade
        isCascade (DropConstraint _ mode _) = mode == DropCascade
        isCascade _ = False

-- | Install the planned column order on a proven MariaDB plain table.
setPlannedColumnOrder :: SessionState -> AlterTable -> [Ident] -> State Eval ()
setPlannedColumnOrder session alter finalOrder =
    modify' $ \current ->
        case resolveRelationKeys session (evalCatalog current) (alterTableTarget alter) of
            [key] ->
                current
                    { evalCatalog =
                        modifyRelation
                            key
                            (\rel -> rel {relColumnShape = declaredShape finalOrder})
                            (evalCatalog current)
                    }
            _ -> current

-- | Apply ALTER TABLE changes to each unambiguous target and record dependencies.
processAlterTable :: ScanState -> StatementId -> AlterTable -> State Eval ()
processAlterTable _ sid alter
    | [RenameConstraint from to] <- alterTableChanges alter =
        modify' (renamePgTableConstraint sid (alterTableTarget alter) from to)
processAlterTable _ _ alter
    | any isRenameConstraint (alterTableChanges alter) =
        modify'
            ( addBarrier
                (ScopedBarrier GlobalScope UnknownAlterBarrier (Just "compound constraint rename is not modeled"))
            )
    where
        isRenameConstraint RenameConstraint {} = True
        isRenameConstraint _ = False
processAlterTable scan sid alter = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        keys = resolveRelationKeys session catalog (alterTableTarget alter)
        changes = alterTableChanges alter
        introducedForeignKeys = concatMap introducedForeignKeysOf changes
        foreignKeyDeps child =
            Set.unions
                [ relationReadDeps
                    session
                    catalog
                    parentKey
                    (if foreignKeyNotValid foreignKey then ReadSchema else ReadData)
                    []
                    False
                | foreignKey <- introducedForeignKeys
                , parentKey <- foreignKeyParentKeys session catalog child foreignKey
                ]
    case keys of
        _ : _ : _ -> modify' ambiguousMutation
        [] -> pure ()
        [key]
            | Just required <- alterTableRequiredKind alter
            , Just actual <- definedRelationKind catalog key
            , actual /= required ->
                modify'
                    ( addTouches (relationTouchKeys key)
                        . addDeps
                            ( relationDefinitionDeps catalog key
                                <> relationTargetDeps session catalog key (alterTableTarget alter)
                            )
                    )
            | Just PostgreSQLPublic <- sessDefaultRelationSchema session
            , any dropsColumn changes
            , let affected = Set.insert key (schemaChangeDescendants session catalog key (alterTableOnly alter) changes)
            , disputedViewInsertSource catalog SourceColumns affected ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just "possible PostgreSQL view binding before DROP COLUMN")
                        )
                    )
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , not (alterTableIfExists alter)
            , exactReleasedRelationStillVacant scan sid session catalog (alterTableTarget alter) ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownAlterBarrier (Just "DuckDB ALTER TABLE names a released relation"))
                    )
            | Just barrier <- duckDBReadOnlyRelationBarrier eval key
            , Just TableRelation <- definedRelationKind catalog key ->
                modify' (addBarrier barrier)
            | Just SQLiteMain <- sessDefaultRelationSchema session
            , exactReleasedRelationStillVacant scan sid session catalog (alterTableTarget alter)
                || sqliteExactRelationSlotHasIndex session catalog (alterTableTarget alter) ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just "SQLite ALTER TABLE names a known missing relation")
                        )
                    )
            | any changesColumnList changes
            , Just kind <- definedRelationKind catalog key
            , let dialect = sessDefaultRelationSchema session
            , (kind == ViewRelation && dialect `elem` [Just SQLiteMain, Just DuckDBMain, Just PostgreSQLPublic])
                || (kind == MaterializedViewRelation && dialect == Just PostgreSQLPublic) ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownAlterBarrier (Just "cannot add or drop columns on a view"))
                    )
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , Just ViewRelation <- definedRelationKind catalog key
            , any tableOnlyMetadata changes ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just "DuckDB cannot change column attributes or add constraints on a view")
                        )
                    )
            | Just SQLiteMain <- sessDefaultRelationSchema session
            , Just barrier <- sqliteConstraintBarrier session catalog key changes ->
                let retain current
                        | barrierReason barrier == SQLiteAlterValidationBarrier =
                            current {evalCatalog = modifyRelation key (\r -> r {relSqliteUnverifiedAlter = True}) catalog}
                        | otherwise = current
                 in modify' (addBarrier barrier . retain)
            | Just detail <- sqliteColumnAlterFailure session catalog key changes ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownAlterBarrier (Just detail))
                    )
            | [DropColumn {}] <- changes
            , Just TableRelation <- definedRelationKind catalog key
            , let deps = sqliteDropColumnDanglingViewDeps scan sid session catalog key
            , not (Set.null deps) ->
                -- Later statements require this observable error, but
                -- unrelated earlier data and DDL do not cause it.
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            SessionStateScope
                            UnknownAlterBarrier
                            (Just "SQLite DROP COLUMN validates a view with a released source")
                        )
                        . addDeps (Set.union deps (relationTargetDeps session catalog key (alterTableTarget alter)))
                    )
            | Just detail <- duckColumnAlterFailure eval key changes ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownAlterBarrier (Just detail))
                    )
            | Just col <- duplicateColumnAddition session catalog key changes ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just ("ADD COLUMN " <> identText col <> " already exists"))
                        )
                    )
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , Just addition <- existingColumnAddition catalog key changes
            , columnAdditionIfNotExists addition ->
                let keepOwner =
                        addTouches (relationTouchKeys key)
                            . addDeps
                                ( relationTargetDeps session catalog key (alterTableTarget alter)
                                    `Set.union` relationDefinitionDeps catalog key
                                )
                 in if duckConditionalAddValidated session catalog key addition
                        then modify' keepOwner
                        else
                            modify'
                                ( addBarrier
                                    ( ScopedBarrier
                                        GlobalScope
                                        UnknownAlterBarrier
                                        (Just "unproven validation before DuckDB conditional ADD COLUMN")
                                    )
                                    . keepOwner
                                )
            | otherwise -> do
                modify'
                    (addDeps (relationTargetDeps session catalog key (alterTableTarget alter)))
                alterRelationKey session sid (alterTableOnly alter) changes (foreignKeyDeps key) key
                when (any cascades changes) do
                    modify' (recordDroppedForeignKeys sid catalog)
                    modify' (recordDroppedViewBindings sid catalog)
    where
        dropsColumn DropColumn {} = True
        dropsColumn _ = False
        changesColumnList AddColumn {} = True
        changesColumnList DropColumn {} = True
        changesColumnList _ = False
        tableOnlyMetadata AlterColumn {} = True
        tableOnlyMetadata AddConstraint {} = True
        tableOnlyMetadata _ = False
        cascades (DropColumn dropRequest) = columnDropMode dropRequest == DropCascade
        cascades (DropConstraint _ mode _) = mode == DropCascade
        cascades _ = False

{- | Rename a directly named constraint without guessing generated names or
inherited constraints. A directly named key owns a pg_class slot under
its constraint name; keep the existing key identity and move that slot.
-}
renamePgTableConstraint :: StatementId -> NameRef -> Ident -> Ident -> Eval -> Eval
renamePgTableConstraint sid ref from to eval =
    case plan of
        Nothing ->
            addBarrier
                ( ScopedBarrier
                    GlobalScope
                    UnknownAlterBarrier
                    (Just "unresolved or blocked PostgreSQL constraint rename")
                )
                ( eval
                    { evalPgMayAbort = sessDefaultRelationSchema session == Just PostgreSQLPublic || evalPgMayAbort eval
                    }
                )
        Just (owner, relation, identity, state, backing) ->
            let renamedState = state {constraintValue = renameConstraintName to (constraintValue state)}
                updated =
                    insertRelation
                        owner
                        (relation {relSchemaWrites = Set.insert sid (relSchemaWrites relation)})
                        (putConstraintState identity renamedState catalog)
                dependencies =
                    relationAllDeps session catalog owner
                        <> relationConstraintDeps catalog relation
                        <> relationTargetDeps session catalog owner ref
                result =
                    (addTouches (relationTouchKeys owner) (addDeps dependencies eval))
                        { evalCatalog = updated
                        }
             in case backing of
                    Nothing -> result
                    Just (oldIndex, newIndex, newSlot) ->
                        let released = releaseNamedObject session sid (OwnedIndex oldIndex) updated
                            named = recordRelationNameEvent newSlot (CoupledName sid) released
                            prior =
                                ownedReleaseDeps session catalog (OwnedIndex newIndex)
                                    <> ownedReleaseDeps session catalog (OwnedIndex oldIndex)
                         in ( addTouches
                                (indexTouchKeys oldIndex (Just owner) ++ indexTouchKeys newIndex (Just owner))
                                (addDeps prior result)
                            )
                                { evalCatalog = named
                                }
    where
        session = evalSession eval
        catalog = evalCatalog eval
        plan = do
            guard (sessDefaultRelationSchema session == Just PostgreSQLPublic)
            guard (from /= to && isNothing (catalogOpaqueDdlHorizon catalog))
            [owner] <- pure (resolveRelationKeys session catalog ref)
            relation <- lookupRelation catalog owner
            guard (relKind relation == TableRelation && isJust (relDefinition relation))
            guard
                (isJust (declaredColumnOrder relation) && not (relOpaqueLike relation) && not (relFromQuery relation))
            guard
                ( Set.null (relCreationFallbacks relation)
                    && Set.null (relInheritParents relation)
                    && Set.null (relPartitionParents relation)
                    && null (childrenOf session catalog owner)
                )
            states <-
                traverse
                    (\ck -> (ck,) <$> Map.lookup ck (catalogConstraints catalog))
                    (Set.toList (relConstraints relation))
            -- A generated constraint name might collide with the destination.
            guard (all (isJust . constraintNameIdent . constraintValue . snd) states)
            [(identity, state)] <-
                pure (filter ((== Just from) . constraintNameIdent . constraintValue . snd) states)
            guard (constraintStateTable state == owner && isJust (constraintDefinition state))
            guard (all ((/= Just to) . constraintNameIdent . constraintValue . snd) states)
            backing <- case (constraintPgBacking state, constraintValue state) of
                (NoPgIndexBacking, CheckConstraint {}) -> Just Nothing
                (NoPgIndexBacking, ForeignKeyConstraint {}) -> Just Nothing
                (NamedPgIndexBacking, PrimaryKeyConstraint {}) -> Just <$> namedBacking owner identity state
                (NamedPgIndexBacking, UniqueConstraint {}) -> Just <$> namedBacking owner identity state
                _ -> Nothing
            pure (owner, relation, identity, state, backing)
        namedBacking owner identity state = do
            RelationKey False (Name [schema, _]) <- pure owner
            guard (Map.null (catalogSequenceFallbacks catalog) && pgClassNamespaceKnown catalog schema)
            oldIndex@(NamedIndexKey oldName) <- namedPgBackingIndex session state
            let newIndex = tableSchemaIndexKey session owner to
            NamedIndexKey newName <- pure newIndex
            let oldSlot = indexRelationKey session oldName
                newSlot = indexRelationKey session newName
            guard (map fst (pgClassClaims session catalog oldSlot) == [PgKeyConstraintClaim identity])
            guard (null (pgClassClaims session catalog newSlot))
            pure (oldIndex, newIndex, newSlot)

-- A constraint can reject the ALTER while scanning old rows, regardless
-- of the policy requested for future writes. Keep the last proven schema
-- and the validation history until the table is replaced or rolled back.
sqliteConstraintBarrier ::
    SessionState -> Catalog -> RelationKey -> [AlterChange] -> Maybe ScopedBarrier
sqliteConstraintBarrier session catalog key [change]
    | not relevant = Nothing
    | Just owner <- lookupRelation catalog key
    , relDefinition owner > catalogOpaqueDdlHorizon catalog
    , relKind owner == ViewRelation || isJust (relSqliteVirtualModule owner) =
        rejected "SQLite cannot alter constraints on a view or virtual table"
    | Just owner <- lookupRelation catalog key
    , Just columns <- sqliteDeclaredColumns owner
    , relDefinition owner > catalogOpaqueDdlHorizon catalog
    , not (relSqliteUnverifiedAlter owner) =
        let named name = constraintValue . snd <$> findConstraint session catalog owner name
            validate what
                | Set.null (relDataWrites owner) = Nothing
                | otherwise = uncertain ("SQLite " <> what <> " depends on validation of existing rows")
         in case change of
                AddConstraint (CheckConstraint name inputs _ _ _)
                    | isJust (name >>= named) -> rejected "SQLite ADD CHECK duplicates a constraint name"
                    | any (`Set.notMember` columns) inputs -> uncertain "SQLite ADD CHECK has an unresolved input"
                    | otherwise -> validate "ADD CHECK"
                DropConstraint name _ _ -> case named name of
                    Just CheckConstraint {} -> Nothing
                    Just ForeignKeyConstraint {} -> Nothing
                    Just (ColumnConflictConstraint _ _ (OnNull _)) -> Nothing
                    Just (NamedColumnConstraint _ _ DroppableColumnConstraint) -> Nothing
                    Just (NamedColumnConstraint _ _ FixedColumnConstraint) ->
                        rejected "SQLite cannot drop a NULL column constraint"
                    Just OtherConstraint {} -> uncertain "SQLite DROP CONSTRAINT has an unresolved declaration"
                    Just _ -> rejected "SQLite cannot drop a primary or unique key constraint"
                    Nothing -> rejected "SQLite DROP CONSTRAINT names no declared constraint"
                AlterColumn column _ _ _ (ChangeColumnNullability action)
                    | Set.notMember column columns -> rejected "SQLite ALTER COLUMN names no declared column"
                    | _ : _ : _ <- sqliteNullRules catalog owner column ->
                        uncertain "SQLite ALTER COLUMN has multiple NOT NULL declarations"
                    | SetSqliteNotNull _ <- action -> validate "SET NOT NULL"
                _ -> Nothing
    | otherwise = uncertain "SQLite ALTER depends on an unverified table definition"
    where
        relevant = case change of
            AddConstraint CheckConstraint {} -> True
            DropConstraint {} -> True
            AlterColumn _ _ _ _ (ChangeColumnNullability _) -> True
            DropColumn {} -> maybe False relSqliteUnverifiedAlter (lookupRelation catalog key)
            _ -> False
        uncertain = Just . ScopedBarrier GlobalScope SQLiteAlterValidationBarrier . Just
        rejected = Just . ScopedBarrier GlobalScope SQLiteRejectedAlterBarrier . Just
sqliteConstraintBarrier _ _ _ _ = Nothing

sqliteNullRules :: Catalog -> RelationState -> Ident -> [ConstraintKey]
sqliteNullRules catalog owner column =
    [ ck
    | ck <- Set.toList (relConstraints owner)
    , Just state <- [Map.lookup ck (catalogConstraints catalog)]
    , ColumnConflictConstraint _ source (OnNull _) <- [constraintValue state]
    , source == column
    ]

-- SQLite cannot append a primary/unique key column or drop a column still
-- used by a table-owned key, live index, or surviving generated column.
-- Column existence and the last ordinary column also require a complete
-- declared column list, not the possibly partial output of a CTAS.
sqliteColumnAlterFailure :: SessionState -> Catalog -> RelationKey -> [AlterChange] -> Maybe Text
sqliteColumnAlterFailure session catalog key changes
    | Just SQLiteMain <- sessDefaultRelationSchema session
    , Just owner <- lookupRelation catalog key
    , Just _ <- relDefinition owner
    , relKind owner == TableRelation =
        case changes of
            [AddColumn addition]
                | not (columnAdditionIfNotExists addition)
                , any tableKeyConstraint (columnAdditionConstraints addition) ->
                    Just "SQLite ADD COLUMN cannot introduce a primary or unique key"
            [DropColumn (ColumnDrop column _ _)]
                | Just columns <- sqliteDeclaredColumns owner
                , Set.notMember column columns ->
                    Just "SQLite DROP COLUMN names no declared column"
                | Just columns <- sqliteDeclaredColumns owner
                , lastOrdinaryColumn owner columns column ->
                    Just "SQLite DROP COLUMN cannot remove the last ordinary column"
                | hasDeclaredColumn owner column
                , tableOwnedConstraintUsesColumn tableKeyConstraint catalog key owner column ->
                    Just "SQLite DROP COLUMN cannot remove a table-owned key column"
                | hasDeclaredColumn owner column
                , any (knownIndex . snd) (dropColumnIndexes catalog key owner column) ->
                    Just "SQLite DROP COLUMN leaves a live index that reads the column"
                | hasDeclaredColumn owner column
                , survivingGeneratedReads owner column ->
                    Just "SQLite DROP COLUMN leaves a generated column that reads the column"
            _ -> Nothing
    | otherwise = Nothing

-- Test a live table-owned constraint, not a same-named relation's constraint.
-- For a foreign key, constraintColumnsOf returns only the owning child's columns.
tableOwnedConstraintUsesColumn ::
    (Constraint -> Bool) -> Catalog -> RelationKey -> RelationState -> Ident -> Bool
tableOwnedConstraintUsesColumn matches catalog key owner column =
    tableOwnedConstraintMatches usesColumn catalog key owner
    where
        usesColumn constraint = matches constraint && elem column (constraintColumnsOf constraint)

tableOwnedConstraintMatches ::
    (Constraint -> Bool) -> Catalog -> RelationKey -> RelationState -> Bool
tableOwnedConstraintMatches matches catalog key owner =
    any matchesKey (relConstraints owner)
    where
        matchesKey constraintKey =
            case Map.lookup constraintKey (catalogConstraints catalog) of
                Just state
                    | constraintStateTable state == key ->
                        matches (constraintValue state)
                _ -> False

tableKeyConstraint :: Constraint -> Bool
tableKeyConstraint PrimaryKeyConstraint {} = True
tableKeyConstraint UniqueConstraint {} = True
tableKeyConstraint _ = False

isCheckConstraint :: Constraint -> Bool
isCheckConstraint CheckConstraint {} = True
isCheckConstraint _ = False

-- Only use a complete column list. A generated constant has an empty
-- input set, but is still not an ordinary stored column.
lastOrdinaryColumn :: RelationState -> Set Ident -> Ident -> Bool
lastOrdinaryColumn owner columns column =
    Set.difference columns (Map.keysSet (relGeneratedInputs owner)) == Set.singleton column

-- A generated output still inhabits the current table generation.
survivingGeneratedReads :: RelationState -> Ident -> Bool
survivingGeneratedReads owner input =
    any readsInput (Map.toList (relGeneratedInputs owner))
    where
        readsInput (output, inputs) =
            output /= input
                && hasDeclaredColumn owner output
                && Set.member input inputs

-- Even an index on a different column depends on this table's catalog
-- entry. Table-owned keys and foreign keys can also reject specific
-- alterations of their local member columns.
duckColumnAlterFailure :: Eval -> RelationKey -> [AlterChange] -> Maybe Text
duckColumnAlterFailure eval key changes
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , Just owner <- lookupRelation catalog key
    , Just _ <- relDefinition owner
    , relKind owner == TableRelation =
        case changes of
            [change]
                | duckDBKnownCatalogReplacement owner change
                , duckDBHasBoundForeignKeyChild session catalog key ->
                    Just "DuckDB cannot replace a table with a live foreign-key child"
                | duckDBKnownCatalogReplacement owner change
                , duckDBHasBoundStandaloneIndex session catalog key ->
                    Just "DuckDB cannot replace a table while a defined index depends on it"
            [AddConstraint constraint]
                | CheckConstraint {} <- constraint ->
                    Just "DuckDB cannot add a CHECK constraint to a live table"
                | ForeignKeyConstraint {} <- constraint ->
                    Just "DuckDB cannot add a foreign-key constraint to a live table"
                | tableKeyConstraint constraint
                , not (Set.null (retainedIndexDrops owner)) ->
                    Just "DuckDB cannot add a key while a dropped index still affects the table"
                | tableKeyConstraint constraint ->
                    keyAddFailure owner constraint
            [DropColumn (ColumnDrop column _ ifExists)]
                | not ifExists
                , Just columns <- duckDBDeclaredColumns owner
                , Set.notMember column columns ->
                    Just "DuckDB DROP COLUMN names no declared column"
                | hasDeclaredColumn owner column
                , survivingGeneratedReads owner column ->
                    Just "DuckDB cannot drop a column still used by a generated column"
                | Just columns <- duckDBDeclaredColumns owner
                , lastOrdinaryColumn owner columns column ->
                    Just "DuckDB cannot drop the last non-generated column"
                | duckCheckPreventsDrop catalog key owner column ->
                    Just "DuckDB DROP COLUMN has a multi-column or unresolved CHECK dependency"
                | hasDeclaredColumn owner column
                , retainedIndexUses owner column ->
                    Just "DuckDB cannot drop a column still used by a dropped index"
                | hasDeclaredColumn owner column
                , keyUsesColumn owner column ->
                    Just "DuckDB cannot drop a column used by a primary or unique key"
                | hasDeclaredColumn owner column
                , foreignKeyUsesColumn owner column ->
                    Just "DuckDB cannot drop a foreign-key child column"
            -- Binding and validation precede catalog mutation, even
            -- for defaults whose DuckDB lineage is not yet modeled.
            [AlterColumn column _ _ _ alteration]
                | Just columns <- duckDBDeclaredColumns owner
                , Set.notMember column columns ->
                    Just "DuckDB ALTER COLUMN names no declared column"
                | ChangeColumnNullability SetColumnNotNull <- alteration
                , Map.member column (relGeneratedInputs owner) ->
                    Just "DuckDB cannot set NOT NULL on a generated column"
                | ChangeColumnNullability DropColumnNotNull <- alteration
                , tableOwnedConstraintUsesColumn isPrimaryKey catalog key owner column ->
                    Just "DuckDB cannot drop NOT NULL on a primary key column"
                | ReplaceColumnDefault {} <- alteration
                , Map.member column (relGeneratedInputs owner) ->
                    Just "DuckDB cannot change the default of a generated column"
                | ReplaceColumnType {} <- alteration
                , hasDeclaredColumn owner column ->
                    typeChangeFailure owner column
            _ -> Nothing
    | otherwise = Nothing
    where
        session = evalSession eval
        catalog = evalCatalog eval
        retainedIndexDrops = duckDBRetainedIndexDrops eval key
        -- A recorded input proves column membership; an opaque index or
        -- a release of a different kind does not prove it.
        retainedIndexUses owner column
            | let retained = retainedIndexDrops owner
            , not (Set.null retained) =
                any
                    ( \(inputs, releases) -> maybe False (Set.member column) inputs && not (Set.disjoint retained releases)
                    )
                    (Map.toList (relDetachedColumnDeps owner))
            | otherwise = False
        keyUsesColumn = tableOwnedConstraintUsesColumn tableKeyConstraint catalog key
        foreignKeyUsesColumn = tableOwnedConstraintUsesColumn isForeignKey catalog key
        isPrimaryKey PrimaryKeyConstraint {} = True
        isPrimaryKey _ = False
        isForeignKey (ForeignKeyConstraint _) = True
        isForeignKey _ = False
        keyAddFailure owner constraint
            | Just declared <- duckDBDeclaredColumns owner
            , any (`Set.notMember` declared) columns =
                Just "DuckDB cannot add a key with a missing column"
            | Set.size (Set.fromList columns) /= length columns =
                Just "DuckDB cannot add a key that repeats a column"
            | any (`Map.member` relGeneratedInputs owner) columns =
                Just "DuckDB cannot add a key on a generated column"
            | tableOwnedConstraintMatches (sameDuckKey constraint) catalog key owner =
                Just "DuckDB cannot add a duplicate table-owned key"
            | otherwise = Nothing
            where
                columns = constraintColumnsOf constraint

        -- A second primary key is invalid regardless of columns. UNIQUE
        -- duplicates compare the ordered tuple, not its set or its name.
        sameDuckKey PrimaryKeyConstraint {} PrimaryKeyConstraint {} = True
        sameDuckKey (UniqueConstraint _ columns) (UniqueConstraint _ existing) = columns == existing
        sameDuckKey _ _ = False
        usesCheckInput column (CheckConstraint _ columns _ _ DuckDBBoundCheck) = column `elem` columns
        usesCheckInput _ constraint = isCheckConstraint constraint
        typeChangeFailure owner column
            | Map.member column (relGeneratedInputs owner) =
                Just "DuckDB cannot change a generated column's type"
            | survivingGeneratedReads owner column =
                Just "DuckDB cannot change a column type while a generated column reads it"
            | tableOwnedConstraintMatches (usesCheckInput column) catalog key owner =
                Just "DuckDB cannot prove a type change independent of a CHECK input"
            | keyUsesColumn owner column =
                Just "DuckDB cannot change a column type while a primary or unique key uses it"
            | foreignKeyUsesColumn owner column =
                Just "DuckDB cannot change the type of a foreign-key child column"
            | retainedIndexUses owner column =
                Just "DuckDB cannot change the type of a column still used by a dropped index"
            | otherwise = Nothing

-- Only a singleton set of physical roots can disappear with its input.
-- Unknown bindings cannot justify deleting either the column or the check.
duckCheckPreventsDrop :: Catalog -> RelationKey -> RelationState -> Ident -> Bool
duckCheckPreventsDrop catalog key owner column =
    tableOwnedConstraintMatches blocks catalog key owner
    where
        blocks (CheckConstraint _ columns _ _ DuckDBBoundCheck) =
            column `elem` columns && any (/= column) columns
        blocks constraint = isCheckConstraint constraint

-- A known duplicate in a single unconditional ADD must not disappear
-- when slicing to an unrelated later result. Do not recreate its metadata.
-- Compound ALTER and IF NOT EXISTS have other ordering/validation rules.
duplicateColumnAddition :: SessionState -> Catalog -> RelationKey -> [AlterChange] -> Maybe Ident
duplicateColumnAddition session catalog key changes
    | sessDefaultRelationSchema session `elem` [Just SQLiteMain, Just DuckDBMain, Just PostgreSQLPublic]
    , Just addition <- existingColumnAddition catalog key changes
    , not (columnAdditionIfNotExists addition) =
        Just (columnName (columnAdditionDefinition addition))
    | otherwise = Nothing

existingColumnAddition :: Catalog -> RelationKey -> [AlterChange] -> Maybe ColumnAddition
existingColumnAddition catalog key [AddColumn addition]
    | Just relation <- lookupRelation catalog key
    , Just _ <- relDefinition relation
    , let col = columnName (columnAdditionDefinition addition)
    , hasDeclaredColumn relation col =
        Just addition
existingColumnAddition _ _ _ = Nothing

-- A checked duplicate is a no-op; otherwise it may raise an error before
-- the native skip. Neither outcome installs a new definition for the column.
duckConditionalAddValidated :: SessionState -> Catalog -> RelationKey -> ColumnAddition -> Bool
duckConditionalAddValidated session catalog key addition =
    case columnAdditionDuckSkipCheck addition of
        Just DuckAddBuiltinType -> True
        Just (DuckAddBoundType name) ->
            case resolveDuckAlterTypeKeys session catalog key name of
                [bound] -> Map.member bound (catalogTypes catalog)
                _ -> False
        Nothing -> False

-- Installing NOT VALID skips old rows, not type/operator checks or
-- enforcement on later writes. Only a standalone validation of a
-- known valid CHECK or foreign key is a proven no-op.
uncertainValidation :: SessionState -> Catalog -> RelationKey -> [AlterChange] -> Bool
uncertainValidation session catalog key [ValidateConstraint name] =
    case constraintValue
        <$> namedConstraint session catalog key name of
        Just (CheckConstraint _ _ validity _ _) -> validity == ConstraintNotValid
        Just (ForeignKeyConstraint fk) -> foreignKeyNotValid fk
        _ -> True
uncertainValidation _ _ _ changes = any pending changes
    where
        pending (ValidateConstraint _) = True
        pending (AddConstraint (CheckConstraint _ _ ConstraintNotValid _ _)) = True
        pending (AddConstraint (ForeignKeyConstraint fk)) = foreignKeyNotValid fk
        pending _ = False

-- Statistics are column metadata, not an expression or a new definition.
-- An unresolved target, a bad value or a change to the same schema in
-- another subcommand can make the ALTER fail even when no rows are read.
uncertainStatistics :: RelationState -> [AlterChange] -> Bool
uncertainStatistics relation changes =
    case [(col, target) | AlterColumn col _ _ _ (SetColumnStatistics target) <- changes] of
        [] -> False
        targets ->
            relKind relation /= TableRelation
                || length targets /= length changes
                || any unresolved targets
    where
        unresolved (col, target) =
            not (hasDeclaredColumn relation col)
                || relOpaqueLike relation
                -- PG18 rejects virtual columns. The catalog does not
                -- distinguish their storage from stored generated ones.
                || Map.member col (relGeneratedInputs relation)
                || maybe False (< -1) target

alterRelationKey ::
    SessionState ->
    StatementId ->
    Bool ->
    [AlterChange] ->
    Set StatementId ->
    RelationKey ->
    State Eval ()
alterRelationKey session sid only changes foreignKeyDeps key =
    modify' $ \current ->
        let currentCatalog = evalCatalog current
            relation = fromMaybe (newRelation TableRelation) (lookupRelation currentCatalog key)
            validationDeps =
                Set.unions
                    [ relationReadDeps session currentCatalog parentKey ReadData [] False
                    | ValidateConstraint name <- changes
                    , Just state <- [namedConstraint session currentCatalog key name]
                    , ForeignKeyConstraint foreignKey <- [constraintValue state]
                    , parentKey <- foreignKeyParentKeys session currentCatalog key foreignKey
                    ]
            droppedColumns = [columnDropName dropRequest | DropColumn dropRequest <- changes]
            columnReleases = columnReleasePrerequisites session relation changes
            dropColumnViewDeps =
                Set.unions
                    [ relationAllDeps session currentCatalog viewKey
                        `Set.union` relationConstraintDeps currentCatalog viewRelation
                    | column <- droppedColumns
                    , viewKey <- dropColumnDependentViews session currentCatalog key column
                    , Just viewRelation <- [lookupRelation currentCatalog viewKey]
                    ]
            deps =
                relationAllDeps session currentCatalog key
                    `Set.union` relationConstraintDeps currentCatalog relation
                    `Set.union` keyReleaseDeps session currentCatalog key relation changes
                    `Set.union` foreignKeyDeps
                    `Set.union` validationDeps
                    `Set.union` dropColumnViewDeps
                    `Set.union` sqliteTriggerColumnValidationDeps session currentCatalog key (Set.fromList droppedColumns)
                    `Set.union` sqliteValidationDepsAfterReleases session currentCatalog columnReleases
                    `Set.union` columnReleases
                    `Set.union` (if any needsIndexRelease changes then duckDBIndexReleaseDeps session relation else Set.empty)
                    `Set.union` constraintIndexDeps session currentCatalog key newConstraints
                    `Set.union` foldMap attachmentDeps possibleAttachments
            -- A named USING INDEX attachment can release its original name
            -- and reserve the constraint's name in pg_class. Eligibility
            -- and index ownership transfer are not modeled; couple the two
            -- possible name events without asserting a catalog mutation.
            possibleAttachments
                | sessDefaultRelationSchema session == Just PostgreSQLPublic =
                    [ (tableSchemaIndexKey session key index, tableSchemaIndexKey session key constraint)
                    | AddConstraint (UsingIndexConstraint (Just constraint) index _ IndexTableSchema) <- changes
                    , constraint /= index
                    ]
                | otherwise = []
            attachmentDeps (old, new) = endpointDeps old `Set.union` endpointDeps new
            endpointDeps index =
                ownedReleaseDeps session currentCatalog (OwnedIndex index)
                    `Set.union` case index of
                        NamedIndexKey name -> relationSlotDeps session currentCatalog (indexRelationKey session name)
                        _ -> Set.empty
            attachmentDestination cat (_, NamedIndexKey name) =
                recordRelationNameEvent (indexRelationKey session name) (CoupledName sid) cat
            attachmentDestination cat _ = cat
            newConstraints =
                [ constraintValue state
                | ck <- Set.toList (relConstraints relation1 `Set.difference` relConstraints relation)
                , Just state <- [Map.lookup ck (catalogConstraints catalog1)]
                ]
            descendants = schemaChangeDescendants session currentCatalog key only changes
            current1 = addTouches (foldMap relationTouchKeys (Set.insert key descendants)) (addDeps deps current)
            (catalog1, relation1) = Foldable.foldl' (applyAlterChange session sid key) (currentCatalog, relation) changes
            relation2 = relation1 {relSchemaWrites = Set.insert sid (relSchemaWrites relation1)}
            -- ALTER can also free a name by dropping an indexed column.
            released =
                (relIndexes relation `Set.difference` relIndexes relation1)
                    `Set.union` Set.fromList (map fst possibleAttachments)
            catalog2 =
                Foldable.foldl'
                    attachmentDestination
                    (Foldable.foldl' (\cat idx -> releaseNamedObject session sid (OwnedIndex idx) cat) catalog1 released)
                    possibleAttachments
            catalog3 = detachRelationBindings session sid relation (Just relation2) catalog2
            mark rel = rel {relSchemaWrites = Set.insert sid (relSchemaWrites rel)}
            withDescendantWrites = Set.foldl' (\cat child -> modifyRelation child mark cat) catalog3 descendants
            updated =
                recordForeignKeyRemovals
                    session
                    sid
                    key
                    currentCatalog
                    (insertRelation key relation2 withDescendantWrites)
            (releasedCatalog, prior) = releaseGeneratedObjects session sid key currentCatalog updated
            -- An ALTER that adds a reference can retain the old parent
            -- through the child even after the constraint is removed.
            releasedState =
                let droppedOwnedSeqs =
                        Map.difference (catalogSequences currentCatalog) (catalogSequences catalog1)
                    ownedSeqDeps = foldMap sequenceOrigins droppedOwnedSeqs
                    ownedSeqTouches = concatMap sequenceTouchKeys (Map.keys droppedOwnedSeqs)
                 in retainNewDefaultBindings $
                        recordExternalInputs key (foreignKeyDeps `Set.union` validationDeps) $
                            addTouches
                                ownedSeqTouches
                                (addDeps (prior `Set.union` ownedSeqDeps) current1)
                                    { evalCatalog = releasedCatalog
                                    }
            retainNewDefaultBindings
                | relBoundDefaultSequences relation2 /= relBoundDefaultSequences relation =
                    retainBoundDefaultSchemaDeps key
                | otherwise = id
            -- A generated constraint name can depend on an otherwise
            -- unrelated relation claiming its first spelling. The name
            -- in DROP alone cannot identify or reconstruct that history.
            installed
                | uncertainStatistics relation changes =
                    addBarrier
                        (ScopedBarrier GlobalScope UnknownAlterBarrier (Just "unresolved column statistics change"))
                        releasedState
                | uncertainValidation session currentCatalog key changes =
                    addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just "unresolved constraint validation or deferred checks")
                        )
                        releasedState
                | sessDefaultRelationSchema session == Just PostgreSQLPublic
                , any (uncertainInheritedColumnChange session currentCatalog key relation only descendants) changes =
                    addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just "unresolved or blocked PostgreSQL inherited column change")
                        )
                        releasedState
                | sessDefaultRelationSchema session == Just PostgreSQLPublic
                , any (uncertainConstraintDrop session currentCatalog key relation) changes
                    || (only && any (uncertainOnlyConstraintAdd session currentCatalog key) changes) =
                    addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownAlterBarrier
                            (Just "unresolved or blocked PostgreSQL constraint change")
                        )
                        releasedState
                | otherwise = releasedState
            temporalChange = \case
                AddConstraint constraint -> temporalConstraint constraint
                AddColumn addition -> any temporalConstraint (columnAdditionConstraints addition)
                DropConstraint name _ _ -> temporalNamed name
                ValidateConstraint name -> temporalNamed name
                _ -> False
            temporalNamed name = any (temporalConstraint . constraintValue) (namedConstraint session currentCatalog key name)
            checked
                | any temporalChange changes
                    || hasUnprovenTemporalForeignKeyDefinition sid key (evalCatalog installed) =
                    installed {evalPgMayAbort = True}
                | otherwise = installed
         in if hasUnresolvedForeignKeyDefinition sid key (evalCatalog checked)
                then
                    addBarrier
                        (ScopedBarrier GlobalScope UnknownAlterBarrier (Just "unresolved PostgreSQL foreign-key parent key"))
                        checked
                else checked

data HierarchyPropagation = LocalChange | PartitionChange | InheritedChange
    deriving (Eq, Ord)

{- | Keep recursive schema changes with the descendants they affect.
This is an ordering dependency; it does not invent inherited catalog objects
or conflate a local column with a merged inherited copy.
-}
schemaChangeDescendants ::
    SessionState -> Catalog -> RelationKey -> Bool -> [AlterChange] -> Set RelationKey
schemaChangeDescendants session catalog key only changes
    | sessDefaultRelationSchema session /= Just PostgreSQLPublic = Set.empty
    | otherwise = case foldr (max . propagation) LocalChange changes of
        InheritedChange -> descendants (childrenOf session catalog)
        PartitionChange -> descendants (partitionChildrenOf session catalog)
        LocalChange -> Set.empty
    where
        descendants next = Set.delete key (reachableRelations next [key])
        -- Dropping an owning key or FK can remove partition clones even
        -- under ONLY. CHECK and nullability recursion still honors ONLY.
        propagation (DropConstraint name _ _)
            | Just st <- namedConstraint session catalog key name =
                case scope (constraintValue st) of
                    PartitionChange -> PartitionChange
                    effect -> if only then LocalChange else effect
            | only = PartitionChange
            | otherwise = InheritedChange
        propagation _ | only = LocalChange
        propagation (AddConstraint constraint) = scope constraint
        propagation AddColumn {} = InheritedChange
        propagation DropColumn {} = InheritedChange
        propagation (AlterColumn _ _ _ _ effect) = case effect of
            ChangeColumnNullability _ -> InheritedChange
            ReplaceColumnType _ _ -> InheritedChange
            ReplaceColumnDefault TrackDefaultChange -> InheritedChange
            ReplaceColumnDefault PossiblePgDefaultChange -> InheritedChange
            ReplaceColumnDefault DropPgDefault -> InheritedChange
            _ -> LocalChange
        propagation _ = LocalChange
        scope CheckConstraint {} = InheritedChange
        scope PrimaryKeyConstraint {} = PartitionChange
        scope UniqueConstraint {} = PartitionChange
        scope ForeignKeyConstraint {} = PartitionChange
        scope UsingIndexConstraint {} = PartitionChange
        scope _ = LocalChange

-- Recursive ALTER may eliminate descendant dependents or fail because
-- they exist. The catalog does not model the ownership of each local
-- and inherited column copy, so do not infer those effects here.
uncertainInheritedColumnChange ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationState ->
    Bool ->
    Set RelationKey ->
    AlterChange ->
    Bool
uncertainInheritedColumnChange session catalog key relation only descendants = \case
    AddColumn addition
        | only ->
            not (hasDeclaredColumn relation (columnName (columnAdditionDefinition addition))) && hasChildren
    DropColumn (ColumnDrop col _ _)
        | only -> hasPartitions
        | otherwise ->
            any (childEffects col) descendants
                || (hasPartitions && ownsClonedObjects (effects key relation col))
    AlterColumn col _ _ _ (ReplaceColumnType _ _)
        | only -> hasChildren
        | otherwise ->
            any (\child -> hasBoundViews col child || childUsesGenerated col child) descendants
    _ -> False
    where
        hasChildren = not (null (childrenOf session catalog key))
        hasPartitions = not (null (partitionChildrenOf session catalog key))
        effects = dropColumnEffects session catalog
        ownsClonedObjects delta =
            not (null (dceSameTableIndexes delta))
                || not (null (dceSameTableConstraints delta))
        childEffects col child
            | Just rel <- lookupRelation catalog child =
                let delta = effects child rel col
                 in ownsClonedObjects delta
                        || not (null (dceSameTableStatistics delta))
                        || dceHasExternalDependents delta
                        || usesGenerated col rel
            | otherwise = False
        hasBoundViews col child = not (null (dropColumnDependentViews session catalog child col))
        childUsesGenerated col child = maybe False (usesGenerated col) (lookupRelation catalog child)
        usesGenerated col rel = any (Set.member col) (relGeneratedInputs rel)

-- SQLite resolves the first surviving declaration. DuckDB assigns its
-- own names. Look only at the current owner's ordered occurrences.
findConstraint ::
    SessionState -> Catalog -> RelationState -> Ident -> Maybe (ConstraintKey, ConstraintState)
findConstraint session catalog relation name
    | sessDefaultRelationSchema session == Just DuckDBMain = Nothing
    | otherwise =
        listToMaybe
            [ (ck, st)
            | ck <- Set.toAscList (relConstraints relation)
            , Just st <- [Map.lookup ck (catalogConstraints catalog)]
            , constraintNameIdent (constraintValue st) == Just name
            ]

namedConstraint :: SessionState -> Catalog -> RelationKey -> Ident -> Maybe ConstraintState
namedConstraint session catalog key name = do
    owner <- lookupRelation catalog key
    snd <$> findConstraint session catalog owner name

-- An unresolved mandatory drop may reject or name an unmodeled
-- constraint. IF EXISTS can still find an inherited or generated one.
uncertainConstraintDrop ::
    SessionState -> Catalog -> RelationKey -> RelationState -> AlterChange -> Bool
uncertainConstraintDrop session catalog key relation (DropConstraint name mode ifExists) =
    case namedConstraint session catalog key name of
        Just st ->
            inheritedCheck (constraintValue st)
                || ( mode == DropRestrict
                        && not (null (dceDependentConstraints (dropConstraintEffects session catalog key relation name)))
                   )
        Nothing ->
            not ifExists
                || not (Set.null (relPartitionParents relation) && Set.null (relInheritParents relation))
                || any anonymousKey (relConstraints relation)
    where
        inheritedCheck CheckConstraint {} =
            any (maybe False isCheck . (\owner -> namedConstraint session catalog owner name)) ancestors
        inheritedCheck _ = False
        ancestors = Set.delete key (relationAndAncestors session catalog bothParents key)
        bothParents rel = Set.union (relPartitionParents rel) (relInheritParents rel)
        isCheck st = case constraintValue st of
            CheckConstraint {} -> True
            _ -> False
        anonymousKey ck
            | Just st <- Map.lookup ck (catalogConstraints catalog)
            , Nothing <- constraintNameIdent (constraintValue st)
            , Just _ <- constraintDropTarget st =
                True
            | otherwise = False
uncertainConstraintDrop _ _ _ _ _ = False

-- PostgreSQL can reject adding a CHECK only on a parent with children,
-- or an ONLY foreign key when the table owns partitions.
uncertainOnlyConstraintAdd :: SessionState -> Catalog -> RelationKey -> AlterChange -> Bool
uncertainOnlyConstraintAdd session catalog key = \case
    AddConstraint CheckConstraint {} -> not (null (childrenOf session catalog key))
    AddConstraint ForeignKeyConstraint {} -> not (null (partitionChildrenOf session catalog key))
    _ -> False

{- | PostgreSQL can require removal of bound views before a restrictive
column drop or a type change. CASCADE removes those views itself.
SQLite can require removal of an index or a view's named column
reference before validating a column drop.
-}
columnReleasePrerequisites :: SessionState -> RelationState -> [AlterChange] -> Set StatementId
columnReleasePrerequisites session relation changes
    | Set.null columns = Set.empty
    | otherwise =
        Set.unions
            [ releases
            | (inputs, releases) <- Map.toList (relDetachedColumnDeps relation)
            , maybe True (not . Set.disjoint columns) inputs
            ]
    where
        columns = Set.fromList $ case sessDefaultRelationSchema session of
            Just SQLiteMain -> [columnDropName dropRequest | DropColumn dropRequest <- changes]
            Just PostgreSQLPublic -> concatMap postgresColumns changes
            _ -> []
        postgresColumns = \case
            DropColumn (ColumnDrop column DropRestrict _) -> [column]
            AlterColumn column _ _ _ (ReplaceColumnType _ _) -> [column]
            _ -> []

{- | Alterations for which DuckDB may replace the table's catalog entry.
Such a replacement can require a prior index or foreign-key release.
Plain column additions and default changes do not replace the entry.
-}
duckDBCatalogReplacingAlter :: (Ident -> Bool) -> AlterChange -> Bool
duckDBCatalogReplacingAlter columnExists = \case
    DropColumn dropRequest -> columnExists (columnDropName dropRequest)
    AlterColumn column _ _ _ (ReplaceColumnType _ _) -> columnExists column
    AlterColumn column _ _ _ (ChangeColumnNullability _) -> columnExists column
    AddConstraint (PrimaryKeyConstraint {}) -> True
    AddConstraint (UniqueConstraint {}) -> True
    AddColumn addition -> columnNotNull (columnAdditionDefinition addition)
    _ -> False

needsIndexRelease :: AlterChange -> Bool
needsIndexRelease = duckDBCatalogReplacingAlter (const True)

-- A conditional NOT NULL addition is rejected before replacement.
duckDBKnownCatalogReplacement :: RelationState -> AlterChange -> Bool
duckDBKnownCatalogReplacement _ (AddColumn addition)
    | columnAdditionIfNotExists addition = False
duckDBKnownCatalogReplacement relation change =
    duckDBCatalogReplacingAlter (hasDeclaredColumn relation) change

-- | Process @ALTER TABLE ... ATTACH PARTITION@.
processAttachPartition :: StatementId -> PartitionLink -> State Eval ()
processAttachPartition sid link = attachDetachPartition sid link True

-- | Process @ALTER TABLE ... DETACH PARTITION@.
processDetachPartition :: StatementId -> PartitionLink -> State Eval ()
processDetachPartition sid link = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        -- The detached table can retain its own copies of the ancestor's
        -- foreign keys. These are no longer just an attached owner's checks.
        owners =
            foldMap
                (relationAndAncestors session catalog relPartitionParents)
                (resolveRelationKeys session catalog (linkParent link))
    when
        ( sessDefaultRelationSchema session == Just PostgreSQLPublic
            && any (\(_, st, _) -> Set.member (constraintStateTable st) owners) (allForeignKeys catalog)
        )
        ( modify'
            ( addBarrier
                ( ScopedBarrier
                    GlobalScope
                    UnknownAlterBarrier
                    (Just "detached PostgreSQL partition may retain foreign keys")
                )
            )
        )
    attachDetachPartition sid link False

attachDetachPartition :: StatementId -> PartitionLink -> Bool -> State Eval ()
attachDetachPartition =
    attachDetachLink relPartitionParents (\relation links -> relation {relPartitionParents = links})

-- | Process @ALTER TABLE ... INHERIT@.
processAttachInherit :: StatementId -> PartitionLink -> State Eval ()
processAttachInherit sid link = attachDetachInherit sid link True

-- | Process @ALTER TABLE ... NO INHERIT@.
processDetachInherit :: StatementId -> PartitionLink -> State Eval ()
processDetachInherit sid link = attachDetachInherit sid link False

attachDetachInherit :: StatementId -> PartitionLink -> Bool -> State Eval ()
attachDetachInherit =
    attachDetachLink relInheritParents (\relation links -> relation {relInheritParents = links})

-- | Attach or detach a parent-child routing link.
attachDetachLink ::
    (RelationState -> Set NameRef) ->
    (RelationState -> Set NameRef -> RelationState) ->
    StatementId ->
    PartitionLink ->
    Bool ->
    State Eval ()
attachDetachLink getLinks setLinks sid link isAttach = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        existing reference =
            filter (`Map.member` catalogRelations catalog) (resolveRelationKeys session catalog reference)
        pairs =
            [ (parentKey, childKey)
            | parentKey <- existing (linkParent link)
            , childKey <- existing (linkChild link)
            ]
        step (parentKey, childKey) =
            modify' $ \current ->
                let currentCatalog = evalCatalog current
                    child = fromMaybe (newRelation TableRelation) (lookupRelation currentCatalog childKey)
                    parent = fromMaybe (newRelation TableRelation) (lookupRelation currentCatalog parentKey)
                    deps =
                        relationDefinitionDeps currentCatalog parentKey
                            `Set.union` relationDefinitionDeps currentCatalog childKey
                    current1 =
                        addTouches
                            (relationTouchKeys parentKey ++ relationTouchKeys childKey)
                            (addDeps deps current)
                    parentRef = NameRef (relationKeyName parentKey) (relationKeyTemp parentKey)
                    updatedLinks
                        | isAttach = Set.insert parentRef (getLinks child)
                        | otherwise =
                            Set.filter
                                (\reference -> parentKey `notElem` resolveRelationKeys session currentCatalog reference)
                                (getLinks child)
                    parent1 = parent {relSchemaWrites = Set.insert sid (relSchemaWrites parent)}
                    catalog1 =
                        insertRelation
                            childKey
                            (setLinks child updatedLinks)
                            (insertRelation parentKey parent1 currentCatalog)
                 in current1 {evalCatalog = catalog1}
    case pairs of
        []
            | Just PostgreSQLPublic <- sessDefaultRelationSchema session -> modify' ambiguousMutation
        _ : _ : _ -> modify' ambiguousMutation
        _ -> Foldable.traverse_ step pairs

-- | Apply one normalized alteration to a relation and its catalog objects.
applyAlterChange ::
    SessionState ->
    StatementId ->
    RelationKey ->
    (Catalog, RelationState) ->
    AlterChange ->
    (Catalog, RelationState)
applyAlterChange session sid key current change =
    case change of
        AddColumn addition ->
            applyAddColumn session sid key current addition
        DropColumn (ColumnDrop column mode _) ->
            applyDropColumn session sid key current column (mode == DropCascade)
        AddConstraint constraint ->
            applyAddConstraint session sid key current constraint
        DropConstraint name mode _ ->
            applyDropConstraint session key current name (mode == DropCascade)
        -- A PostgreSQL constraint rename is a standalone statement. Its
        -- backing slot and identity must be validated before any mutation.
        RenameConstraint {} -> current
        ValidateConstraint name ->
            updateNamedConstraint session current name validateConstraintValue
        DropIndexChange name ->
            applyDropIndexChange current name
        AlterColumn column _ _ _ (ChangeColumnNullability action)
            | sessDefaultRelationSchema session == Just SQLiteMain ->
                let (catalog, relation) = current
                    previous = sqliteNullRules catalog relation column
                    without =
                        ( Foldable.foldl' (flip deleteConstraint) catalog previous
                        , relation {relConstraints = Foldable.foldl' (flip Set.delete) (relConstraints relation) previous}
                        )
                 in case action of
                        SetSqliteNotNull policy ->
                            applyAddConstraint session sid key without (ColumnConflictConstraint Nothing column (OnNull policy))
                        DropColumnNotNull -> without
                        _ -> current
        AlterColumn column _ refs _ effect ->
            applyAlterColumn session key sid current column refs effect
        AlterStorageEngine ->
            let (catalog, relation) = current
             in (catalog, relation {relRollbackPolicy = uncertainRowRollback (relationKeyTemp key)})
        OtherChange _ -> current

applyAddColumn ::
    SessionState ->
    StatementId ->
    RelationKey ->
    (Catalog, RelationState) ->
    ColumnAddition ->
    (Catalog, RelationState)
applyAddColumn session sid key (catalog, relation) addition =
    let column = columnAdditionDefinition addition
        constraints = columnAdditionConstraints addition
        alias = columnAdditionAlias addition
        (catalog1, keys) = installConstraints session sid key constraints catalog
        stored
            | hasDeclaredColumn relation (columnName column) = column
            | otherwise =
                column
                    { columnStorageFeatures =
                        columnStorageFeatures column ++ alterAliasPeerFeatures session catalog key alias
                    }
        installed = installColumnInputs session catalog key sid relation stored
        withOldParts
            | sessDefaultRelationSchema session /= Just DuckDBMain
            , StoredReadDefault OnInsert inputs <- columnDefault stored
            , not freshWithoutWrites =
                -- An ADD can leave pre-existing parts without a stored value.
                -- Keep the same expression's possible read-time inputs.
                installed
                    { relColumnReadEffects =
                        Map.insertWith
                            Set.union
                            (columnName stored)
                            (Set.map (OnRead,) inputs)
                            (relColumnReadEffects installed)
                    }
            | otherwise = installed
        freshWithoutWrites =
            storageProofCurrent catalog relation
                && Set.null (relDataWrites relation)
                && not (relFromQuery relation)
     in ( clearRemovedColumn key (columnName column) catalog1
        , withOldParts
            { relColumnShape = appendShapeColumn (columnName column) (relColumnShape relation)
            , relConstraints = Set.union keys (relConstraints relation)
            }
        )

-- | Catalog objects affected by dropping one relation column.
data DropColumnEffects = DropColumnEffects
    { dceSameTableConstraints :: ![ConstraintKey]
    , dceSameTableIndexes :: ![IndexKey]
    , dceSameTableStatistics :: ![Name]
    , dceCrossTableConstraints :: ![ConstraintKey]
    , dceSelfParentConstraints :: ![ConstraintKey]
    , dceDependentViews :: ![RelationKey]
    , dceHasExternalDependents :: !Bool
    }

dropColumnIndexes :: Catalog -> RelationKey -> RelationState -> Ident -> [(IndexKey, IndexState)]
dropColumnIndexes catalog key relation column =
    filter (elem column . indexStateColumns . snd) (relationOwnedIndexes catalog key relation)

-- | Collect constraints, indexes, and views affected by a column drop.
dropColumnEffects ::
    SessionState -> Catalog -> RelationKey -> RelationState -> Ident -> DropColumnEffects
dropColumnEffects session catalog key relation column =
    let isParentColumn child foreignKey =
            key `elem` foreignKeyParentKeys session catalog child foreignKey
                && column `elem` referencedParentColumns catalog key foreignKey
        sameTableKeys =
            [ constraintKey
            | constraintKey <- Set.toList (relConstraints relation)
            , Just state <- [Map.lookup constraintKey (catalogConstraints catalog)]
            , let constraint = constraintValue state
            , column `elem` constraintColumnsOf constraint
                || case constraint of
                    ForeignKeyConstraint foreignKey -> isParentColumn (constraintStateTable state) foreignKey
                    CheckConstraint _ _ _ _ owner -> owner == SQLiteColumnCheck column
                    _ -> False
            ]
        sameTableStatistics =
            [ statsName
            | statsName <- Set.toList (relStatistics relation)
            , Just state <- [Map.lookup statsName (catalogStatistics catalog)]
            , any (\col -> lowerIdent col == lowerIdent column) (statsStateColumns state)
            ]
        sameTableIndexes = map fst (dropColumnIndexes catalog key relation column)
        crossTableKeys =
            [ constraintKey
            | (constraintKey, state, foreignKey) <- allForeignKeys catalog
            , constraintStateTable state /= key
            , isParentColumn (constraintStateTable state) foreignKey
            ]
        selfParentKeys =
            [ constraintKey
            | (constraintKey, state, foreignKey) <- allForeignKeys catalog
            , constraintStateTable state == key
            , isParentColumn (constraintStateTable state) foreignKey
            ]
        dependentViews = dropColumnDependentViews session catalog key column
        hasExternalDependents =
            not (null crossTableKeys)
                || not (null selfParentKeys)
                || not (null dependentViews)
     in DropColumnEffects
            { dceSameTableConstraints = sameTableKeys
            , dceSameTableIndexes = sameTableIndexes
            , dceSameTableStatistics = sameTableStatistics
            , dceCrossTableConstraints = crossTableKeys
            , dceSelfParentConstraints = selfParentKeys
            , dceDependentViews = dependentViews
            , dceHasExternalDependents = hasExternalDependents
            }

applyDropColumn ::
    SessionState ->
    StatementId ->
    RelationKey ->
    (Catalog, RelationState) ->
    Ident ->
    Bool ->
    (Catalog, RelationState)
applyDropColumn session sid key (catalog, relation) column cascade =
    let effects = dropColumnEffects session catalog key relation column
        removedConstraints =
            dceSameTableConstraints effects
                ++ if cascade
                    then dceCrossTableConstraints effects ++ dceSelfParentConstraints effects
                    else []
        removedIndexes = dceSameTableIndexes effects
        removedStats = dceSameTableStatistics effects
        -- Like DROP TABLE, only remove views bound to the dropped
        -- object. Name-based views can bind a replacement column.
        catalog1 =
            if cascade && viewSourcesBound session ViewRelation
                then
                    let afterCascade =
                            Foldable.foldl'
                                (flip (removeRelationCascade session DropCascade))
                                catalog
                                (dceDependentViews effects)
                        removedViews = Map.keys (Map.difference (catalogRelations catalog) (catalogRelations afterCascade))
                     in Foldable.foldl'
                            (\cat vk -> recordRemovedRelation vk (RemovalInfo RemovedByDrop sid Nothing) cat)
                            afterCascade
                            removedViews
                else catalog
        catalog2 =
            Foldable.foldl'
                (flip deleteStatistics)
                ( Foldable.foldl'
                    (flip deleteIndex)
                    (Foldable.foldl' (flip deleteConstraint) catalog1 removedConstraints)
                    removedIndexes
                )
                removedStats
        colLower = lowerIdent column
        withoutCol = Map.filterWithKey (\k _ -> lowerIdent k /= colLower)
        relation1 =
            relation
                { relColumnShape = removeShapeColumns (Set.singleton column) (relColumnShape relation)
                , relColumnStorageFeatures = Map.delete column (relColumnStorageFeatures relation)
                , relColumnWrites = Map.delete column (relColumnWrites relation)
                , relGeneratedInputs = Map.delete column (relGeneratedInputs relation)
                , relDefaultInputs = Map.delete column (relDefaultInputs relation)
                , relColumnReadEffects = Map.delete column (relColumnReadEffects relation)
                , relOwnedSequenceColumns = Set.delete column (relOwnedSequenceColumns relation)
                , relPossibleDefaultSequences = Map.delete column (relPossibleDefaultSequences relation)
                , relBoundDefaultSequences = Map.delete column (relBoundDefaultSequences relation)
                , relSequenceDefaults = Map.delete column (relSequenceDefaults relation)
                , relConstraints = relConstraints relation `Set.difference` Set.fromList removedConstraints
                , relIndexes = relIndexes relation `Set.difference` Set.fromList removedIndexes
                , relStatistics = relStatistics relation `Set.difference` Set.fromList removedStats
                , relColumnTypes = withoutCol (relColumnTypes relation)
                , relColumnDomains = withoutCol (relColumnDomains relation)
                }
        usedByExpression =
            any
                (any (Set.member column) . Map.delete column)
                [relGeneratedInputs relation, relDefaultInputs relation]
                || any (any ((== LocalColumn column) . snd)) (Map.delete column (relColumnReadEffects relation))
        usedByCheck =
            isJust (relCheckAlterPolicy relation)
                && tableOwnedConstraintUsesColumn isCheckConstraint catalog key relation column
        isOnlyDeclaredCol =
            Set.size (relColumns relation) == 1 && hasDeclaredColumn relation column
        hasBlockingConstraint kinds =
            any
                (maybe False (kinds . constraintValue) . (`Map.lookup` catalogConstraints catalog))
                (dceSameTableConstraints effects)
        -- MySQL/MariaDB reject DROP COLUMN for same-table FK, CHECK, or the last remaining column.
        mysqlDropBlocked =
            isNothing (sessDefaultRelationSchema session)
                && sessSettingsSurviveRollback session
                && ( isOnlyDeclaredCol
                        || hasBlockingConstraint \case
                            ForeignKeyConstraint {} -> True
                            CheckConstraint {} -> True
                            _ -> False
                   )
        -- ClickHouse rejects DROP COLUMN for ORDER BY / PRIMARY KEY / PARTITION BY / SAMPLE BY or the last column.
        clickHouseDropBlocked =
            isNothing (sessDefaultRelationSchema session)
                && not (sessSettingsSurviveRollback session)
                && (isOnlyDeclaredCol || Set.member column (relKeyColumns relation))
        duckCheckBlocked =
            sessDefaultRelationSchema session == Just DuckDBMain
                && duckCheckPreventsDrop catalog key relation column
        -- PostgreSQL rejects DROP COLUMN on a child table for inherited/partition columns.
        pgInheritedColBlocked =
            sessDefaultRelationSchema session == Just PostgreSQLPublic
                && any
                    (maybe False (`hasDeclaredColumn` column) . lookupRelation catalog)
                    ( Set.delete
                        key
                        ( relationAndAncestors
                            session
                            catalog
                            (\r -> Set.union (relInheritParents r) (relPartitionParents r))
                            key
                        )
                    )
        -- If a local binding disappeared and even the row image lacks the
        -- name, the stored query cannot validate either.
        readsOwnerColumn tr ref@(TriggerColumnRef name source) =
            (name == column || (isJust source && not (hasDeclaredColumn relation name)))
                && sqliteTriggerColumnTarget session catalog tr ref == Just key
        -- SQLite rejects DROP COLUMN on PRIMARY KEY, UNIQUE, indexed,
        -- table-level FOREIGN KEY, CHECK, or trigger-referenced columns.
        sqliteDropBlocked =
            sessDefaultRelationSchema session == Just SQLiteMain
                && ( not (null (dceSameTableIndexes effects))
                        || hasBlockingConstraint \case
                            PrimaryKeyConstraint {} -> True
                            UniqueConstraint {} -> True
                            ForeignKeyConstraint fk -> not (foreignKeyInline fk) || column `notElem` foreignKeyChildColumns fk
                            CheckConstraint _ _ _ _ owner -> owner /= SQLiteColumnCheck column
                            _ -> False
                        || any
                            ( \tr ->
                                triggerStateTable tr == Just key
                                    && maybe True (any (readsOwnerColumn tr)) (triggerStateOwnerColumnRefs tr)
                            )
                            (Map.elems (catalogTriggers catalog))
                        || any
                            ( maybe False (Set.member column)
                                . Map.lookup key
                                . sqliteTriggerValidationSources session catalog
                            )
                            (Map.elems (catalogTriggers catalog))
                   )
     in if usedByExpression
            || usedByCheck
            || duckCheckBlocked
            || sqliteDropBlocked
            || (not cascade && dceHasExternalDependents effects)
            then (catalog, relation)
            else
                ( if pgInheritedColBlocked
                    || mysqlDropBlocked
                    || clickHouseDropBlocked
                    then catalog2
                    else
                        let releaseOwnedSeq cat (seqKey, _) =
                                deleteSequence seqKey (releaseNamedObject session sid (OwnedSequence seqKey) cat)
                            withoutOwnedSeqs
                                | sessDefaultRelationSchema session == Just PostgreSQLPublic =
                                    Foldable.foldl' releaseOwnedSeq catalog2 (ownedSequencesForColumn key column catalog2)
                                | otherwise = catalog2
                         in recordRemovedColumn key column (RemovalInfo RemovedByDrop sid Nothing) withoutOwnedSeqs
                , relation1
                )

applyAddConstraint ::
    SessionState ->
    StatementId ->
    RelationKey ->
    (Catalog, RelationState) ->
    Constraint ->
    (Catalog, RelationState)
applyAddConstraint session sid key (catalog, relation) constraint
    | Just CheckAlterForbidden <- relCheckAlterPolicy relation
    , isCheckConstraint constraint =
        (catalog, relation)
    | Just CheckAlterAllowed <- relCheckAlterPolicy relation
    , CheckConstraint (Just ident) _ _ _ _ <- constraint
    , Just (_, state) <- findConstraint session catalog relation ident
    , CheckConstraint {} <- constraintValue state =
        (catalog, relation)
    -- On an unproven engine either CHECK may survive. Keep both inputs.
    | otherwise = install constraint
    where
        install value =
            let (catalog1, keys) = installConstraints session sid key [value] catalog
             in (catalog1, relation {relConstraints = Set.union keys (relConstraints relation)})

-- | Constraints removed directly or by dependency when dropping a table constraint.
data DropConstraintEffects = DropConstraintEffects
    { dceMatchingConstraints :: ![ConstraintKey]
    , dceDependentConstraints :: ![ConstraintKey]
    }

-- | Target columns and kind for a primary-key or unique constraint.
constraintDropTarget :: ConstraintState -> Maybe (Bool, KeyColumns Ident)
constraintDropTarget state =
    case constraintValue state of
        PrimaryKeyConstraint _ columns -> Just (True, columns)
        UniqueConstraint _ columns -> Just (False, columns)
        _ -> Nothing

-- A retained child declaration can prevent changing a parent key,
-- even when both tables and all unrelated columns survive the ALTER.
keyReleaseDeps ::
    SessionState -> Catalog -> RelationKey -> RelationState -> [AlterChange] -> Set StatementId
keyReleaseDeps session catalog key relation changes
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , any (duckDBKnownCatalogReplacement relation) changes =
        duckDBForeignKeyReleaseDeps session relation
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session
    , not (Map.null (relDetachedForeignKeys relation)) =
        foldMap affected changes
    | otherwise = Set.empty
    where
        columnDeps column = detachedKeyDeps relation (Set.member column)
        affected (DropColumn (ColumnDrop column DropRestrict _)) = columnDeps column
        affected (AlterColumn column _ _ _ (ReplaceColumnType _ _)) = columnDeps column
        affected (DropConstraint name DropRestrict _)
            | Just state <- namedConstraint session catalog key name
            , Just (_, columns) <- constraintDropTarget state =
                detachedKeyDeps relation (== Set.fromList (keyMembers columns))
        affected _ = Set.empty

-- | Test whether a foreign key depends on the dropped unique or primary key.
foreignKeyDependsOnDrop ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationKey ->
    (Bool, KeyColumns Ident) ->
    ForeignKey ->
    Bool
foreignKeyDependsOnDrop session catalog key child (primary, targetColumns) foreignKey =
    key `elem` foreignKeyParentKeys session catalog child foreignKey
        && temporalKey targetColumns == temporalKey (foreignKeyChildKey foreignKey)
        && case foreignKeyParentKey foreignKey of
            Nothing -> primary
            Just parentColumns -> sameKeyMembers parentColumns targetColumns

-- | Collect foreign keys that depend on a named constraint being dropped.
dropConstraintEffects ::
    SessionState -> Catalog -> RelationKey -> RelationState -> Ident -> DropConstraintEffects
dropConstraintEffects session catalog key relation name =
    let matching = maybeToList (fst <$> findConstraint session catalog relation name)
        dependent =
            Set.toList . Set.fromList $
                [ foreignKey
                | droppedKey <- matching
                , Just droppedState <- [Map.lookup droppedKey (catalogConstraints catalog)]
                , Just target <- [constraintDropTarget droppedState]
                , not (null (keyMembers (snd target)))
                , (foreignKey, childState, keyValue) <- allForeignKeys catalog
                , foreignKey `notElem` matching
                , foreignKeyDependsOnDrop session catalog key (constraintStateTable childState) target keyValue
                ]
     in DropConstraintEffects
            { dceMatchingConstraints = matching
            , dceDependentConstraints = dependent
            }

applyDropConstraint ::
    SessionState ->
    RelationKey ->
    (Catalog, RelationState) ->
    Ident ->
    Bool ->
    (Catalog, RelationState)
applyDropConstraint session key (catalog, relation) name cascade =
    let effects = dropConstraintEffects session catalog key relation name
        removedKeys = dceMatchingConstraints effects ++ dceDependentConstraints effects
        catalog1 = Foldable.foldl' (flip deleteConstraint) catalog removedKeys
        relation1 =
            relation
                { relConstraints =
                    Set.difference (relConstraints relation) (Set.fromList removedKeys)
                }
        possibleOldCheck =
            relCheckAlterPolicy relation `elem` [Just CheckAlterForbidden, Just CheckAlterUnknown]
                && any
                    (maybe False (isCheckConstraint . constraintValue) . (`Map.lookup` catalogConstraints catalog))
                    (dceMatchingConstraints effects)
     in if possibleOldCheck || (not cascade && not (null (dceDependentConstraints effects)))
            then (catalog, relation)
            else (catalog1, relation1)

updateNamedConstraint ::
    SessionState ->
    (Catalog, RelationState) ->
    Ident ->
    (Constraint -> Constraint) ->
    (Catalog, RelationState)
updateNamedConstraint session current@(catalog, relation) name change =
    case findConstraint session catalog relation name of
        Nothing -> current
        Just (key, state) ->
            let updated = state {constraintValue = change (constraintValue state)}
             in (putConstraintState key updated catalog, relation)

applyDropIndexChange ::
    (Catalog, RelationState) ->
    Ident ->
    (Catalog, RelationState)
applyDropIndexChange (catalog, relation) name =
    let indexKeys =
            [ indexKey
            | indexKey <- Set.toList (relIndexes relation)
            , indexKeyName indexKey == Just name
            ]
        catalog1 = Foldable.foldl' (flip deleteIndex) catalog indexKeys
     in ( catalog1
        , relation
            { relIndexes =
                Set.difference (relIndexes relation) (Set.fromList indexKeys)
            }
        )

alterAliasPeerFeatures ::
    SessionState -> Catalog -> RelationKey -> Maybe Name -> [ColumnStorageFeature]
alterAliasPeerFeatures session catalog key alias =
    [ SortPeersCanDifferInResult
    | Just name <- [alias]
    , let types = resolveDuckAlterTypeKeys session catalog key name
    , boundTypeHasResultPeers catalog (Set.fromList types)
    ]

applyAlterColumn ::
    SessionState ->
    RelationKey ->
    StatementId ->
    (Catalog, RelationState) ->
    Ident ->
    [Ident] ->
    ColumnAlteration ->
    (Catalog, RelationState)
applyAlterColumn _ _ _ current _ _ (SetColumnStatistics _) = current
applyAlterColumn session key sid (catalog, relation) column refs effect =
    (catalog, updated {relColumnShape = forgetShapeOrder column (relColumnShape relation)})
    where
        updated = case effect of
            ReplaceColumnType storage alias ->
                setColumnStorageFeatures
                    column
                    (storage ++ alterAliasPeerFeatures session catalog key alias)
                    withoutType
            ReplaceColumnDefinition definition -> installColumnInputs session catalog key sid withoutType definition
            AddColumnIdentity ->
                relation
                    { relOwnedSequenceColumns = Set.insert column (relOwnedSequenceColumns relation)
                    , relSequenceDefaults = Map.insert column (ColumnSequence sid column) (relSequenceDefaults relation)
                    }
            ReplaceColumnDefault TrackDefaultChange ->
                relation
                    { relSequenceDefaults =
                        Map.update keepCounter column (relSequenceDefaults relation)
                    , relBoundDefaultSequences =
                        Map.update retainPossiblyActive column (relBoundDefaultSequences relation)
                    , relDefaultInputs =
                        if null refs
                            then Map.delete column (relDefaultInputs relation)
                            else Map.insert column (Set.fromList refs) (relDefaultInputs relation)
                    }
            ReplaceColumnDefault PossiblePgDefaultChange -> preservePossibleDefault
            ReplaceColumnDefault DropPgDefault
                | relKind relation `elem` [TableRelation, ViewRelation]
                , hasDeclaredColumn relation column
                , Map.notMember column (relGeneratedInputs relation)
                , Set.notMember column (relOwnedSequenceColumns relation) ->
                    relation
                        { relSequenceDefaults = Map.update keepCounter column (relSequenceDefaults relation)
                        , relDefaultInputs = Map.delete column (relDefaultInputs relation)
                        , relBoundDefaultSequences = Map.delete column (relBoundDefaultSequences relation)
                        , relPossibleDefaultSequences = Map.delete column (relPossibleDefaultSequences relation)
                        }
                | otherwise -> preservePossibleDefault
            ReplaceColumnDefault DropDuckDefault
                | relKind relation == TableRelation
                , hasDeclaredColumn relation column
                , Map.notMember column (relGeneratedInputs relation) ->
                    relation
                        { relBoundDefaultSequences = Map.delete column (relBoundDefaultSequences relation)
                        , relPossibleDefaultSequences = Map.delete column (relPossibleDefaultSequences relation)
                        , relColumnReadEffects = clearDefaultReadEffects column relation
                        }
                | otherwise -> preservePossibleDefault
            ReplaceColumnDefault (BindMacroDefault calls) ->
                mergePossibleReplacement $
                    relation
                        { relBoundDefaultSequences = Map.delete column (relBoundDefaultSequences relation)
                        , relPossibleDefaultSequences = bindMacroDefault session catalog column calls relation
                        }
            ReplaceColumnDefault (BindSequenceDefault ref) ->
                let proposed = bindDefaultSequence session catalog key column ref relation
                 in if hasPriorDefaultEffects then mergePossibleReplacement proposed else proposed
            ReplaceColumnDefault (BindPgDefault timing ref) ->
                mergePossibleReplacement (installPgDefault session catalog column timing ref relation)
            ReplaceColumnDefault (BindLateMariaDefault ref) ->
                relation {relBoundDefaultSequences = bindLateMariaDefault session catalog column ref relation}
            ReplaceColumnDefault UntrackedDefaultChange -> preservePossibleDefault
            ChangeColumnNullability _ -> relation
            OtherColumnAlteration -> relation
        hasPriorDefaultEffects =
            not
                ( all
                    Set.null
                    [ at relBoundDefaultSequences relation
                    , at relPossibleDefaultSequences relation
                    ]
                )
                || Map.member column (relColumnReadEffects relation)
        at field rel = Map.findWithDefault Set.empty column (field rel)
        mergePossibleReplacement proposed =
            let previous = at relBoundDefaultSequences relation
                next = at relBoundDefaultSequences proposed
                certain = Set.intersection previous next
                alternatives =
                    Set.unions
                        [previous, next, at relPossibleDefaultSequences relation, at relPossibleDefaultSequences proposed]
             in proposed
                    { relBoundDefaultSequences = Map.insert column certain (relBoundDefaultSequences proposed)
                    , relPossibleDefaultSequences =
                        Map.insert column (Set.difference alternatives certain) (relPossibleDefaultSequences proposed)
                    }
        -- The binder or another action in the same statement can reject
        -- a replacement. Preserve the old lineage as possible, not certain.
        preservePossibleDefault =
            relation
                { relBoundDefaultSequences = Map.delete column (relBoundDefaultSequences relation)
                , relPossibleDefaultSequences =
                    Map.unionWith
                        Set.union
                        (Map.restrictKeys (relBoundDefaultSequences relation) (Set.singleton column))
                        (relPossibleDefaultSequences relation)
                , relDefaultInputs = Map.insertWith Set.union column (Set.fromList refs) (relDefaultInputs relation)
                }
        -- A replacement with no sequence can still fail, including a
        -- literal outside the target's range. With no success witness a
        -- later omitted-column INSERT may use the old MariaDB default.
        -- This is possible provenance, not a predicted sequence advance.
        retainPossiblyActive bindings =
            let remaining = Set.filter isLateMaria bindings
             in if Set.null remaining then Nothing else Just remaining
        isLateMaria LateMariaSequenceName {} = True
        isLateMaria _ = False
        keepCounter owner@TableCounter {} = Just owner
        keepCounter ColumnSequence {} = Nothing
        withoutType =
            relation
                { relColumnTypes = removeCol (relColumnTypes relation)
                , relColumnDomains = removeCol (relColumnDomains relation)
                }
        removeCol :: Map.Map Ident a -> Map.Map Ident a
        removeCol = Map.filterWithKey (\k _ -> lowerIdent k /= lowerIdent column)

-- | Replace a constraint's name while preserving its normalized definition.
renameConstraintName :: Ident -> Constraint -> Constraint
renameConstraintName name constraint =
    case constraint of
        PrimaryKeyConstraint _ columns -> PrimaryKeyConstraint (Just name) columns
        UniqueConstraint _ columns -> UniqueConstraint (Just name) columns
        ForeignKeyConstraint foreignKey ->
            ForeignKeyConstraint foreignKey {foreignKeyName = Just name}
        CheckConstraint _ columns notValid inputs owner ->
            CheckConstraint (Just name) columns notValid inputs owner
        IndexConstraint _ columns unique ->
            IndexConstraint (Just name) columns unique
        UsingIndexConstraint _ index primary placement ->
            UsingIndexConstraint (Just name) index primary placement
        ColumnConflictConstraint {} -> constraint
        NamedColumnConstraint _ column retention -> NamedColumnConstraint name column retention
        OtherConstraint _ -> OtherConstraint (Just name)

-- | Mark a validated foreign key or check constraint valid.
validateConstraintValue :: Constraint -> Constraint
validateConstraintValue constraint =
    case constraint of
        ForeignKeyConstraint foreignKey ->
            ForeignKeyConstraint foreignKey {foreignKeyNotValid = False}
        CheckConstraint name columns _ inputs owner ->
            CheckConstraint name columns ConstraintValid inputs owner
        other -> other

-- | Return the explicit name carried by either index-key representation.
indexKeyName :: IndexKey -> Maybe Ident
indexKeyName indexKey =
    case indexKey of
        NamedIndexKey name -> nameLast name
        TableIndexKey _ name -> Just name

renameObjectBase :: Name -> Ident -> Name
renameObjectBase (Name parts) newIdent = case reverse parts of
    _ : revPrefix -> Name (reverse (newIdent : revPrefix))
    [] -> Name [newIdent]

moveObjectSchema :: Name -> Name -> Name
moveObjectSchema (Name parts) (Name schemaParts) = case reverse parts of
    base : _ -> Name (schemaParts ++ [base])
    [] -> Name schemaParts

replaceNameInSet :: Name -> Name -> Set Name -> Set Name
replaceNameInSet oldKey newKey s
    | Set.member oldKey s = Set.insert newKey (Set.delete oldKey s)
    | otherwise = s

renameTypeKeyInCatalog :: SessionState -> Name -> Name -> TypeState -> Catalog -> Catalog
renameTypeKeyInCatalog session oldKey newKey newState catalog =
    let renamed = renameTypeReferences session oldKey newKey catalog
     in renamed {catalogTypes = Map.insert newKey newState (Map.delete oldKey (catalogTypes renamed))}

-- Relations and explicit types both own names in PostgreSQL's type
-- namespace. Stored column and nested-type references follow renames.
renameTypeReferences :: SessionState -> Name -> Name -> Catalog -> Catalog
renameTypeReferences session oldKey newKey catalog =
    catalog
        { catalogTypes = Map.map fixType (catalogTypes catalog)
        , catalogDomains = Map.map fixDomain (catalogDomains catalog)
        , catalogRelations = Map.map fixRel (catalogRelations catalog)
        }
    where
        fixType st = st {typeStateDepTypes = replaceNameInSet oldKey newKey (typeStateDepTypes st)}
        fixDomain st = st {domainStateDepTypes = replaceNameInSet oldKey newKey (domainStateDepTypes st)}
        fixRel rel =
            rel
                { relTableTypes = replaceNameInSet oldKey newKey (relTableTypes rel)
                , relColumnTypes = Map.map (replaceNameInSet oldKey newKey) (relColumnTypes rel)
                , relPossibleTypes = renamePostgresTypeCandidates session oldKey newKey rel
                }

renamePostgresTypeCandidates :: SessionState -> Name -> Name -> RelationState -> Set Name
renamePostgresTypeCandidates session oldKey newKey rel
    | sessDefaultRelationSchema session == Just PostgreSQLPublic =
        replaceNameInSet oldKey newKey (relPossibleTypes rel)
    | otherwise = relPossibleTypes rel

renameDomainKeyInCatalog :: SessionState -> Name -> Name -> DomainState -> Catalog -> Catalog
renameDomainKeyInCatalog session oldKey newKey newState catalog =
    catalog
        { catalogTypes = Map.map fixType (catalogTypes catalog)
        , catalogDomains =
            Map.insert
                newKey
                newState
                (Map.map fixDomain (Map.delete oldKey (catalogDomains catalog)))
        , catalogRelations = Map.map fixRel (catalogRelations catalog)
        }
    where
        fixType st = st {typeStateDepDomains = replaceNameInSet oldKey newKey (typeStateDepDomains st)}
        fixDomain st = st {domainStateDepDomains = replaceNameInSet oldKey newKey (domainStateDepDomains st)}
        fixRel rel =
            rel
                { relTableDomains = replaceNameInSet oldKey newKey (relTableDomains rel)
                , relColumnDomains = Map.map (replaceNameInSet oldKey newKey) (relColumnDomains rel)
                , relPossibleTypes = renamePostgresTypeCandidates session oldKey newKey rel
                }

-- | Apply metadata updates and dependency tracking for @ALTER TYPE@.
processAlterType :: StatementId -> AlterTypeDef -> State Eval ()
processAlterType sid op = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        candidateKeys = resolveTypeKeys session catalog (alterTypeTarget op)
        matched =
            [ (key, st)
            | key <- candidateKeys
            , Just st <- [Map.lookup key (catalogTypes catalog)]
            ]
        refTypeNames = case alterTypeAction op of
            AlterTypeAddAttribute _ (Just ty) -> [ty]
            AlterTypeAlterAttribute _ (Just ty) -> [ty]
            _ -> []
        (refDeps, depTypes, depDomains) = resolveTypeOrDomainDeps session catalog refTypeNames
        targetDeps =
            Set.unions
                [ Set.union
                    (typeStateAllDeps session catalog k)
                    (typeShadowDeps session catalog (alterTypeTarget op) k)
                | (k, _) <- matched
                ]
        targetTouches =
            concatMap typeTouchKeys candidateKeys
                ++ concatMap typeTouchKeys (Set.toList depTypes)
                ++ concatMap domainTouchKeys (Set.toList depDomains)
    case matched of
        _ | any (uncertainTypeOwner catalog) candidateKeys -> modify' ambiguousMutation
        _ : _ : _ -> modify' ambiguousMutation
        []
            | postgresDomainTarget session catalog (alterTypeTarget op)
            , Just change <- domainNameChange (alterTypeAction op) ->
                processAlterDomain sid (AlterDomainDef (alterTypeTarget op) change)
        [] -> modify' (addTouches targetTouches . addDeps (targetDeps `Set.union` refDeps))
        [(oldKey, st)] -> do
            let (mNewKey, extraDeps, extraTouches) = case alterTypeAction op of
                    AlterTypeRename newIdent ->
                        let newKey = renameObjectBase oldKey newIdent
                         in (Just newKey, typeNameDeps session catalog newKey, typeTouchKeys newKey)
                    AlterTypeSetSchema newSchema ->
                        let newKey = moveObjectSchema oldKey newSchema
                         in ( Just newKey
                            , Set.union (typeNameDeps session catalog newKey) (schemaPrefixDeps catalog newKey)
                            , typeTouchKeys newKey
                            )
                    _ -> (Nothing, Set.empty, [])
                updatedState =
                    st
                        { typeStateMutations = Set.insert sid (typeStateMutations st)
                        , typeStateDepTypes = Set.union depTypes (typeStateDepTypes st)
                        , typeStateDepDomains = Set.union depDomains (typeStateDepDomains st)
                        }
                updateCatalog cat = case mNewKey of
                    Just newKey ->
                        releaseNamedObject
                            session
                            sid
                            (OwnedType oldKey)
                            (renameTypeKeyInCatalog session oldKey newKey updatedState cat)
                    Nothing -> cat {catalogTypes = Map.insert oldKey updatedState (catalogTypes cat)}
            modify' $
                addTouches (targetTouches ++ extraTouches)
                    . addDeps (targetDeps `Set.union` refDeps `Set.union` extraDeps)
                    . modifyCatalog updateCatalog

domainNameChange :: AlterTypeAction -> Maybe AlterDomainAction
domainNameChange (AlterTypeRename ident) = Just (AlterDomainRename ident)
domainNameChange (AlterTypeSetSchema name) = Just (AlterDomainSetSchema name)
domainNameChange _ = Nothing

-- | Apply metadata updates and dependency tracking for @ALTER DOMAIN@.
processAlterDomain :: StatementId -> AlterDomainDef -> State Eval ()
processAlterDomain sid op = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        candidateKeys = resolveDomainKeys session catalog (alterDomainTarget op)
        matched =
            [ (key, st)
            | key <- candidateKeys
            , Just st <- [Map.lookup key (catalogDomains catalog)]
            ]
        targetDeps =
            Set.unions
                [ Set.union
                    (domainStateAllDeps session catalog k)
                    (typeShadowDeps session catalog (alterDomainTarget op) k)
                | (k, _) <- matched
                ]
        targetTouches = concatMap domainTouchKeys candidateKeys
    case matched of
        _ | any (uncertainTypeOwner catalog) candidateKeys -> modify' ambiguousMutation
        _ : _ : _ -> modify' ambiguousMutation
        [] -> modify' (addTouches targetTouches . addDeps targetDeps)
        [(oldKey, st)] -> do
            let (mNewKey, extraDeps, extraTouches) = case alterDomainAction op of
                    AlterDomainRename newIdent ->
                        let newKey = renameObjectBase oldKey newIdent
                         in (Just newKey, typeNameDeps session catalog newKey, domainTouchKeys newKey)
                    AlterDomainSetSchema newSchema ->
                        let newKey = moveObjectSchema oldKey newSchema
                         in ( Just newKey
                            , Set.union (typeNameDeps session catalog newKey) (schemaPrefixDeps catalog newKey)
                            , domainTouchKeys newKey
                            )
                    _ -> (Nothing, Set.empty, [])
                updatedState = st {domainStateMutations = Set.insert sid (domainStateMutations st)}
                updateCatalog cat = case mNewKey of
                    Just newKey ->
                        releaseNamedObject
                            session
                            sid
                            (OwnedType oldKey)
                            (renameDomainKeyInCatalog session oldKey newKey updatedState cat)
                    Nothing -> cat {catalogDomains = Map.insert oldKey updatedState (catalogDomains cat)}
            modify' $
                addTouches (targetTouches ++ extraTouches)
                    . addDeps (targetDeps `Set.union` extraDeps)
                    . modifyCatalog updateCatalog

-- | Apply metadata updates and dependency tracking for @ALTER STATISTICS@.
processAlterStatistics :: StatementId -> AlterStatisticsDef -> State Eval ()
processAlterStatistics sid op = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        candidateKeys = resolveStatisticsKeys session catalog (alterStatsTarget op)
        matched =
            [ (key, st)
            | key <- candidateKeys
            , Just st <- [Map.lookup key (catalogStatistics catalog)]
            ]
        targetDeps = Set.unions [statsStateDeps st | (_, st) <- matched]
        targetTouches =
            [ tk
            | key <- candidateKeys
            , let mTbl = statsStateTable <$> Map.lookup key (catalogStatistics catalog)
            , tk <- statsTouchKeys key mTbl
            ]
    case matched of
        _ : _ : _ -> modify' ambiguousMutation
        [] -> modify' (addTouches targetTouches . addDeps targetDeps)
        [(oldKey, st)] -> do
            let tableKey = statsStateTable st
                (mNewKey, extraDeps, extraTouches) = case alterStatsAction op of
                    AlterStatisticsRename newIdent ->
                        let newKey = renameObjectBase oldKey newIdent
                         in (Just newKey, Set.empty, statsTouchKeys newKey (Just tableKey))
                    AlterStatisticsSetSchema newSchema ->
                        let newKey = moveObjectSchema oldKey newSchema
                         in (Just newKey, schemaPrefixDeps catalog newKey, statsTouchKeys newKey (Just tableKey))
                    _ -> (Nothing, Set.empty, [])
                updatedState = st {statsStateMutations = Set.insert sid (statsStateMutations st)}
                updateCatalog cat = case mNewKey of
                    Just newKey ->
                        modifyRelation
                            tableKey
                            (\rel -> rel {relStatistics = Set.insert newKey (Set.delete oldKey (relStatistics rel))})
                            ( cat
                                { catalogStatistics =
                                    Map.insert newKey updatedState (Map.delete oldKey (catalogStatistics cat))
                                }
                            )
                    Nothing ->
                        cat {catalogStatistics = Map.insert oldKey updatedState (catalogStatistics cat)}
            modify' $
                addTouches (targetTouches ++ extraTouches)
                    . addDeps (targetDeps `Set.union` extraDeps)
                    . modifyCatalog updateCatalog
