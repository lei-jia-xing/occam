{-# LANGUAGE OverloadedLabels #-}

-- | Catalog definitions: tables, views, indexes, triggers, sequences, types, schemas.
module Occam.Dependency.Define (
    installColumnInputs,
    retainBoundDefaultSchemaDeps,
    bindDefaultSequence,
    clearDefaultReadEffects,
    bindMacroDefault,
    bindLateMariaDefault,
    installPgDefault,
    installInFreeSqliteSlot,
    processDefineTable,
    sqliteTableDeclarationProblem,
    definedTableKey,
    processDefineView,
    processDefineIndex,
    definedIndexKeys,
    triggerBodyDeps,
    sequenceWriteDeps,
    processDefineTrigger,
    scopeTrigger,
    processDefineSequence,
    processDefineType,
    processDefineDomain,
    processDefineStatistics,
    processDefineSchema,
    processReadType,
    resolveTypeOrDomainDeps,
    boundTypeHasResultPeers,
) where

import Control.Monad (unless)
import Control.Monad.Trans.State.Strict (State, get, modify')
import Data.Foldable (for_)
import Data.Foldable qualified as Foldable
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core.Schema (
    CheckAlterPolicy (..),
    ColumnDef (..),
    ColumnDefault (..),
    ColumnReadInput (StoredObservation),
    ColumnReadTiming (OnInsert),
    ColumnStorageFeature (..),
    Constraint (..),
    DomainDef (..),
    DuckMacroCall,
    ForeignKey (..),
    Ident (..),
    IndexDef (..),
    IndexRef (..),
    IndexSchemaPlacement (..),
    IndexShape (..),
    KeyColumns (..),
    LikeSourceCheck (..),
    Name (..),
    NameRef (..),
    OnCommitAction (..),
    OnCommitClause (..),
    PgSequenceReference (..),
    QueryOutputTypeBinding (..),
    QueryOutputTypeRef (..),
    ReadFact (..),
    ReadMode (..),
    RelationKind (..),
    SchemaDef (..),
    SequenceDef (..),
    SequenceOwner (..),
    SequenceWrite (..),
    SourceColumn (..),
    SqliteRowLayout (SqliteWithoutRowidTable),
    SqliteTableStorage (sqliteStorageRowLayout),
    StatisticsDef (..),
    StorageReadOrigin (..),
    TableDef (..),
    TableLike (..),
    TableLikePolicy (..),
    TableRollbackPolicy (..),
    TriggerRef (..),
    TypeDef (..),
    TypePeerSource (..),
    TypeRefOp (..),
    ViewColumnLineage (..),
    ViewDef (..),
    ViewInsertProjection (..),
    ViewReadEffect (ObserveLiveCatalog, ReadDuckSequence, WriteStoredSequence),
    foreignKeyChildColumns,
    foreignKeyParentColumns,
    mysqlDefaultEngineSetting,
    nameText,
    scanOrderReadCandidate,
    tableLikeReads,
    temporalConstraint,
    uncertainRowRollback,
 )
import Occam.Core.Semantics (
    BarrierReason (..),
    BarrierScope (..),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    ObjectRef (ObjectSequence),
    ScopedBarrier (..),
    SearchPathEntry (SearchPathCurrentUser),
    TriggerBody (..),
    TriggerCreateMode (..),
    TriggerDef (..),
    TriggerEffect (..),
    dmlEventTarget,
    mapDmlTarget,
    mapTriggerBody,
    mapTriggerColumnSource,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Barrier (
    domainTouchKeys,
    indexTouchKeys,
    relationTouchKeys,
    schemaTouchKeys,
    sequenceTouchKeys,
    statsTouchKeys,
    triggerTouchKeys,
    typeTouchKeys,
 )
import Occam.Dependency.Drop (
    detachRelationBindings,
    duckDBHasProvenTypeDependents,
    duckDBSchemaHasKnownMembers,
    possibleDuckSchemaChange,
    recordViewTypeReleases,
 )
import Occam.Dependency.DuckMacro (defaultSequenceCandidates)
import Occam.Dependency.Query (
    PgClassClaim (..),
    childrenOf,
    classNamespace,
    constraintIndexDeps,
    createReleaseDeps,
    detachedRelationDeps,
    domainStateDeps,
    duckDBHasBoundForeignKeyChild,
    duckDBReleaseSurvivesCatalogChanges,
    duckDBSequenceDefaultOwners,
    exactReleasedRelationStillVacant,
    foreignKeyParentKeys,
    hasUnprovenTemporalForeignKeyDefinition,
    hasUnresolvedForeignKeyDefinition,
    indexCreationDeps,
    indexRelationKey,
    installConstraints,
    namespaceDeps,
    ownedReleaseDeps,
    pgClassClaimCertain,
    pgClassClaims,
    postgresBoundTypeCandidates,
    reachableRelations,
    recordForeignKeyRemovals,
    recordViewBindingReleases,
    relationAllDeps,
    relationAndAncestors,
    relationDefinitionDeps,
    relationObjectDeps,
    relationReadDeps,
    relationSlotDeps,
    relationTargetDeps,
    releaseRelationObjectNames,
    schemaPrefixDeps,
    sequenceAccessDeps,
    sqliteExactRelationSlotHasIndex,
    statsStateDeps,
    typeDomainDeps,
    typeNameDeps,
    typeShadowDeps,
    typeStateDeps,
    viewSourceRequirements,
    viewSourcesBound,
    viewTypeDeps,
 )
import Occam.Dependency.Resolve (
    CreationObject (..),
    boundDuckDBDefaultSequence,
    boundDuckDBSequence,
    boundPgSequence,
    canonicalSchemaName,
    creationCollision,
    creationFallbacks,
    duckDBTemporarySchemaKey,
    duckDBTemporaryTypeKey,
    indexOwnerFallbacks,
    postgresRowOwner,
    postgresRowTypeName,
    qualifyObjectName,
    qualifyTypeName,
    relationFallbackKey,
    resolveDomainKeys,
    resolveIndexKeys,
    resolvePostgresRelationAtDefinition,
    resolveRelationKeys,
    resolveSequenceKeys,
    resolveTriggerKeys,
    resolveTypeKeys,
    resolveViewSourceKeys,
    sequenceFallbackKey,
    tableSchemaIndexKey,
    tableSequenceOwner,
    tableTypePath,
    vacantRelationRelease,
 )
import Occam.Dependency.Schema (schemaContents)
import Occam.Dependency.State (
    AllocationOwner (..),
    BarrierKey (SchemaBarrierKey),
    Catalog (..),
    ColumnShape (..),
    ConstraintState (..),
    DefaultSequenceAccess (..),
    DefaultSequenceBinding (..),
    DefinitionState (..),
    DependencyWitness (..),
    DomainState (..),
    Eval (..),
    IndexKey (..),
    IndexState (..),
    OwnedKey (..),
    RelationKey (..),
    RelationState (..),
    ScanState,
    SequenceKey (..),
    SequenceState (..),
    SessionState (sessDefaultRelationSchema, sessSequenceTables, sessVariables),
    StatisticsState (..),
    TriggerKey (..),
    TriggerState (..),
    TypeState (..),
    addBarrier,
    addDeps,
    addTouch,
    addTouches,
    addWitnessedDeps,
    ambiguousMutation,
    clearRelationObjects,
    configuredSearchPath,
    declaredColumnOrder,
    declaredShape,
    definedRelationKind,
    duckDBReadOnlyCatalogBarrier,
    duckDBReadOnlyRelationBarrier,
    effectiveCurrentUser,
    hasDeclaredColumn,
    hasDeclaredColumns,
    insertRelation,
    lookupRelation,
    modifyCatalog,
    modifyRelation,
    nameLast,
    newRelation,
    recordCopiedInputs,
    recordExternalInputs,
    relColumns,
    setColumnStorageFeatures,
    viewInsertRoutes,
 )
import Occam.Dependency.State.Catalog (
    definitionStateDeps,
    indexOrigins,
    sequenceOrigins,
    startTrackingStorage,
    storageProofCurrent,
    triggerOrigins,
 )
import Occam.Dependency.Write (processRead, processReadWith)
import Optics.Core ((%~), (&))

-- Shared definition helpers

{- | A source with candidate names but no live relation is still unresolved.
Tables and views select different lookup scopes, but share this decision.
-}
classifySources ::
    (NameRef -> [RelationKey]) ->
    Catalog ->
    [ReadFact] ->
    (Set RelationKey, Set NameRef)
classifySources resolve catalog = foldMap classify
    where
        classify fact =
            let ref = readSource fact
             in case filter (`Map.member` catalogRelations catalog) (resolve ref) of
                    [] -> (Set.empty, Set.singleton ref)
                    keys -> (Set.fromList keys, Set.empty)

-- Tables, views, indexes

-- A bare definition under an unresolved $user path can depend on any live
-- schema. Check at definition time: the schema may postdate SET search_path.
objectSchemaDeps :: SessionState -> Catalog -> Name -> Set StatementId
objectSchemaDeps session catalog name
    | Name [_] <- name
    , isNothing (effectiveCurrentUser session)
    , SearchPathCurrentUser `elem` configuredSearchPath session =
        foldMap
            definitionStateDeps
            (catalogSchemas catalog)
            `Set.union` Set.fromList [sid | (OwnedSchema _, sid) <- Map.toList (catalogOwnedReleases catalog)]
    | otherwise = schemaPrefixDeps catalog name

creationSchemaDeps :: SessionState -> Catalog -> RelationKey -> NameRef -> Set StatementId
creationSchemaDeps session catalog key ref =
    objectSchemaDeps session catalog (relationKeyName key)
        `Set.union` fallbackSchemaDeps catalog (creationFallbacks session catalog ref)

fallbackSchemaDeps :: Catalog -> Set Name -> Set StatementId
fallbackSchemaDeps catalog = foldMap (\(Name parts) -> namespaceDeps catalog parts)

-- | Canonical relation key for a table definition.
definedTableKey :: SessionState -> TableDef -> RelationKey
definedTableKey session definition =
    relationFallbackKey session (NameRef (tableName definition) (tableTemporary definition))

-- | Dependencies required before replacing a table definition.
tableDefinitionDeps ::
    SessionState ->
    Catalog ->
    RelationKey ->
    TableDef ->
    Maybe RelationState ->
    (Set StatementId, Set StatementId)
tableDefinitionDeps session catalog key definition existing =
    ( existingDeps
        `Set.union` createReleaseDeps catalog key
        `Set.union` constraintIndexDeps session catalog key (tableConstraints definition)
        `Set.union` relationObjectDeps session catalog key
        `Set.union` schemaDeps
    , schemaDeps
    )
    where
        schemaDeps =
            creationSchemaDeps session catalog key (NameRef (tableName definition) (tableTemporary definition))
        existingDeps = case existing of
            Nothing -> Set.empty
            Just old
                | tableOrReplace definition ->
                    relationAllDeps session catalog key `Set.union` detachedRelationDeps old
                | otherwise -> relationAllDeps session catalog key

{- | A generated column follows its inputs on every change. A DEFAULT
expression reads them only when the assignment asks for the default.
-}
installColumnInputs ::
    SessionState -> Catalog -> RelationKey -> StatementId -> RelationState -> ColumnDef -> RelationState
installColumnInputs session catalog owner sid relation column =
    installPg $
        (setColumnStorageFeatures (columnName column) (columnStorageFeatures column) relation)
            { relGeneratedInputs = install (columnGenerated column) (relGeneratedInputs relation)
            , relDefaultInputs = install (not (columnGenerated column)) (relDefaultInputs relation)
            , relOwnedSequenceColumns =
                case columnDefault column of
                    OwnedSequenceDefault -> Set.insert (columnName column) (relOwnedSequenceColumns relation)
                    _ -> relOwnedSequenceColumns relation
            , relColumnReadEffects = case columnDefault column of
                StoredReadDefault timing effects -> storedEffects timing effects
                BoundSequenceDefault ref -> storedEffects OnInsert (Set.singleton (sequenceWriteInput ref))
                -- A MODIFY can fail or retain the old default; these are possible reads.
                _ -> relColumnReadEffects relation
            , relBoundDefaultSequences = case columnDefault column of
                LateMariaSequenceDefault ref -> bindLateMariaDefault session catalog (columnName column) ref relation
                _
                    | not (null boundSequences) ->
                        bindDefaultSequences session catalog owner (columnName column) boundSequences relation
                    | otherwise -> Map.delete (columnName column) (relBoundDefaultSequences relation)
            , relPossibleDefaultSequences = case columnDefault column of
                DuckMacroDefault calls -> bindMacroDefault session catalog (columnName column) calls relation
                _ -> Map.delete (columnName column) (relPossibleDefaultSequences relation)
            , relSequenceDefaults =
                case columnDefault column of
                    OwnedSequenceDefault -> assignOwner (ColumnSequence sid (columnName column))
                    -- MODIFY/CHANGE can keep the same table counter.
                    AutoIncrementDefault ->
                        Map.insertWith (\_ old -> old) (columnName column) (TableCounter sid) (relSequenceDefaults relation)
                    _ -> Map.delete (columnName column) (relSequenceDefaults relation)
            }
    where
        -- DuckDB registers DEFAULT dependencies at definition, while a
        -- later evaluation can choose a new name binding (e.g. temp shadow).
        storedEffects timing effects =
            Map.insertWith
                Set.union
                (columnName column)
                (Set.map (timing,) effects)
                (relColumnReadEffects relation)
        boundSequences = case columnDefault column of
            BoundSequenceDefault ref -> [(AdvanceDefaultSequence, ref)]
            StoredReadDefault OnInsert effects
                | sessDefaultRelationSchema session == Just DuckDBMain ->
                    mapMaybe sequenceEffect (Set.toList effects)
            _ -> []
        sequenceEffect (StoredObservation (WriteStoredSequence write)) = Just (AdvanceDefaultSequence, sequenceWriteTarget write)
        sequenceEffect (StoredObservation (ReadDuckSequence ref)) = Just (ReadDefaultSequence, ref)
        sequenceEffect _ = Nothing
        installPg = case columnDefault column of
            PgSequenceDefault timing ref -> installPgDefault session catalog (columnName column) timing ref
            _ -> id
        assignOwner sequenceOwner = Map.insert (columnName column) sequenceOwner (relSequenceDefaults relation)
        inputs = columnValueInputs column
        -- A generated constant is still a generated column. Keep its
        -- empty input set so metadata operations can tell the difference.
        install active
            | active && (columnGenerated column || not (null inputs)) =
                Map.insert (columnName column) (Set.fromList inputs)
            | otherwise = Map.delete (columnName column)

-- Possible macro writes use the same generations as direct defaults,
-- but do not assert that a failed replacement supplied a CASCADE owner.
bindMacroDefault ::
    SessionState ->
    Catalog ->
    Ident ->
    [DuckMacroCall] ->
    RelationState ->
    Map.Map Ident (Set DefaultSequenceBinding)
bindMacroDefault session catalog column calls relation =
    Map.insert column owners (relPossibleDefaultSequences relation)
    where
        owners =
            Set.fromList
                ( mapMaybe
                    (fmap (uncurry (BoundSequenceSlot AdvanceDefaultSequence)) . boundDuckDBSequence session catalog)
                    (defaultSequenceCandidates session catalog calls)
                )

-- An inferred (overloadable) call may allocate, but does not prove that
-- DROP must fail. Explicit regclass references own the originating object.
installPgDefault ::
    SessionState -> Catalog -> Ident -> PgSequenceReference -> NameRef -> RelationState -> RelationState
installPgDefault session catalog column timing target rel =
    let bindings = case timing of
            PgTextReference -> Set.singleton (LatePgSequenceName target)
            _ -> foldMap (Set.singleton . uncurry EarlyPgSequenceOrigin) (boundPgSequence session catalog target)
        owned = if timing == PgRegclassReference then bindings else Set.empty
        possible = if timing == PgRegclassReference then Set.empty else bindings
     in rel
            { relBoundDefaultSequences = Map.insert column owned (relBoundDefaultSequences rel)
            , relPossibleDefaultSequences = Map.insert column possible (relPossibleDefaultSequences rel)
            }

-- Bind at definition time. An equally named sequence created later is a
-- different object, and a later USE must not redirect the default.
bindDefaultSequence ::
    SessionState ->
    Catalog ->
    RelationKey ->
    Ident ->
    NameRef ->
    RelationState ->
    RelationState
bindDefaultSequence session catalog owner column target relation =
    relation
        { relBoundDefaultSequences =
            bindDefaultSequences session catalog owner column [(AdvanceDefaultSequence, target)] relation
        , relPossibleDefaultSequences = Map.delete column (relPossibleDefaultSequences relation)
        , relColumnReadEffects =
            Map.insertWith
                Set.union
                column
                (Set.singleton (OnInsert, sequenceWriteInput target))
                (relColumnReadEffects relation)
        }

sequenceWriteInput :: NameRef -> ColumnReadInput
sequenceWriteInput ref = StoredObservation (WriteStoredSequence (SequenceWrite ref False))

-- A proven DEFAULT replacement changes only its insert-time observations.
clearDefaultReadEffects ::
    Ident -> RelationState -> Map.Map Ident (Set (ColumnReadTiming, ColumnReadInput))
clearDefaultReadEffects column relation =
    Map.update keepReads column (relColumnReadEffects relation)
    where
        keepReads effects =
            let retained = Set.filter ((/= OnInsert) . fst) effects
             in if Set.null retained then Nothing else Just retained

bindDefaultSequences ::
    SessionState ->
    Catalog ->
    RelationKey ->
    Ident ->
    [(DefaultSequenceAccess, NameRef)] ->
    RelationState ->
    Map.Map Ident (Set DefaultSequenceBinding)
bindDefaultSequences session catalog owner column targets relation =
    Map.insert column owners (relBoundDefaultSequences relation)
    where
        owners =
            Set.fromList
                [ BoundSequenceSlot access key origin
                | (access, target) <- targets
                , (key, origin) <- maybeToList (boundDuckDBDefaultSequence session catalog owner target)
                ]

-- Retain schema inputs when a definition itself is the slice target,
-- not just when a later row evaluates the DEFAULT.
retainBoundDefaultSchemaDeps :: RelationKey -> Eval -> Eval
retainBoundDefaultSchemaDeps owner current =
    addTouches (concatMap sequenceTouchKeys (Set.toList keys)) $
        addDeps (foldMap schemaDeps keys) current
    where
        catalog = evalCatalog current
        session = evalSession current
        keys =
            Set.fromList
                [ key
                | Just relation <- [lookupRelation catalog owner]
                , bindings <- Map.elems (relBoundDefaultSequences relation)
                , BoundSequenceSlot _ key generation <- Set.toList bindings
                , (Map.lookup key (catalogSequences catalog) >>= sequenceDefinition) == Just generation
                ]
        schemaDeps key =
            sequenceAccessDeps
                session
                catalog
                (NameRef (sequenceKeyName key) (sequenceKeyTemp key))
                key
                ReadSchema

-- MariaDB validates the sequence during definition, then stores the name
-- in that definition's current database. A later execution rebinds that
-- spelling, including a possible TEMP shadow and a new live generation.
bindLateMariaDefault ::
    SessionState ->
    Catalog ->
    Ident ->
    NameRef ->
    RelationState ->
    Map.Map Ident (Set DefaultSequenceBinding)
bindLateMariaDefault session catalog column target relation =
    case tableSequenceOwner session catalog target of
        Nothing -> existing
        Just key ->
            Map.insertWith
                Set.union
                column
                (Set.singleton (LateMariaSequenceName (NameRef (sequenceKeyName key) False)))
                existing
    where
        -- Even a bindable ALTER can fail for other reasons. Its possible
        -- new target cannot prove that an existing default stopped firing.
        existing = relBoundDefaultSequences relation

-- | Build relation metadata before attaching normalized constraint keys.
definedTableRelation ::
    StatementId ->
    Maybe Int ->
    SessionState ->
    Catalog ->
    RelationKey ->
    TableDef ->
    Set NameRef ->
    [RelationState] ->
    Bool ->
    RelationState
definedTableRelation sid frameId session catalog key definition unresolved copies opaqueLike =
    ( foldl'
        (installColumnInputs session catalog key sid)
        (newRelation TableRelation) {relColumnReadEffects = copiedDefaultReads}
        (tableColumns definition)
    )
        { relDefinition = Just sid
        , relCreationFallbacks =
            creationFallbacks session catalog (NameRef (tableName definition) (tableTemporary definition))
        , relColumnShape =
            let names = map columnName (tableColumns definition)
             in if completeOrder
                    then declaredShape names
                    else UnorderedColumns (Set.fromList names `Set.union` foldMap relColumns copies)
        , relColumnTypes = Map.unionsWith Set.union (map relColumnTypes copies)
        , relColumnDomains = Map.unionsWith Set.union (map relColumnDomains copies)
        , relPossibleTypes = inheritedTypes
        , relOpaqueLike = opaqueLike
        , relProvenLocalStorage = localStorage
        , relCheckAlterPolicy = checkAlterPolicy
        , relKeyColumns = tableKeyColumns definition
        , relWritesMayChangeLayout =
            tableWritesMayChangeLayout definition || any relWritesMayChangeLayout copies
        , relDeferredReadEffects = if observesCatalog then Set.singleton ObserveLiveCatalog else Set.empty
        , relSqliteStorage = tableSqliteStorage definition
        , relSqliteVirtualModule = tableSqliteVirtualModule definition
        , relSources =
            fst (classifySources (resolveRelationKeys session catalog) catalog (tableSources definition))
        , relUnresolvedSources = unresolved
        , relSourceReads = tableSources definition
        , relFromQuery = tableFromQuery definition
        , relPartitionParents = Set.fromList (map bindParent (maybeToList (tablePartitionParent definition)))
        , relInheritParents = Set.fromList (map bindParent (tableInheritParents definition))
        , relOnCommit = tableOnCommit definition >>= onCommitAction
        , relOnCommitFrameId = case tableOnCommit definition >>= onCommitAction of
            Just OnCommitDrop -> frameId
            _ -> Nothing
        , relRollbackPolicy = fromMaybe sessionEnginePolicy (tableRollbackPolicy definition)
        }
    where
        declaredTemporary = tableTemporary definition
        sessionEnginePolicy
            | Map.member (mysqlDefaultEngineSetting declaredTemporary) (sessVariables session) =
                uncertainRowRollback declaredTemporary
            | declaredTemporary = KeepDefinitionMaybeRows
            | otherwise = RollbackDefinitionAndRows
        -- Parent columns are stored separately. A local column's ordinal
        -- remains unknown even if the child is subsequently detached.
        completeOrder =
            null (tableLike definition)
                && not (tableFromQuery definition)
                && null copies
                && null (tableInheritParents definition)
                && isNothing (tablePartitionParent definition)
        copiedDefaultReads =
            Map.unionsWith
                Set.union
                [ relColumnReadEffects source
                | TableLike ref LikeStoredReadSnapshot <- tableLike definition
                , sourceKey <- resolveRelationKeys session catalog ref
                , Just source <- [lookupRelation catalog sourceKey]
                ]
        -- Resolve against the pre-creation catalog. A renamed storage
        -- moves with its relation state; a replacement gets fresh evidence.
        (localStorage, observesCatalog) = case tableStorageReadOrigin definition of
            Just LocalStoredRows -> (True, False)
            Just CatalogStoredRows -> (False, True)
            Just (InheritedStorage ref)
                | [owner] <- resolveRelationKeys session catalog ref
                , owner == relationFallbackKey session ref
                , Just source <- lookupRelation catalog owner
                , relKind source == TableRelation && storageProofCurrent catalog source ->
                    (True, False)
                | otherwise -> (False, True)
            Nothing -> (False, False)
        -- The storage-origin clause also identifies an inherited engine.
        -- Explicit engine overrides do not inherit the source's alter policy.
        checkAlterPolicy = case (tableCheckAlterPolicy definition, tableStorageReadOrigin definition) of
            (Just CheckAlterUnknown, Just (InheritedStorage ref))
                | [owner] <- resolveRelationKeys session catalog ref
                , Just source <- lookupRelation catalog owner ->
                    Just (fromMaybe CheckAlterUnknown (relCheckAlterPolicy source))
            (policy, _) -> policy
        inheritedTypes
            | sessDefaultRelationSchema session == Just PostgreSQLPublic =
                foldMap
                    storedCandidates
                    [ rel
                    | ref <- maybeToList (tablePartitionParent definition) ++ tableInheritParents definition
                    , [parent] <- [resolvePostgresRelationAtDefinition session catalog ref]
                    , Just rel <- [lookupRelation catalog parent]
                    ]
            | otherwise = Set.empty
        -- Only column types are copied here, not one-time expressions or
        -- relation-scoped defaults and checks.
        storedCandidates rel =
            Set.unions
                [ relPossibleTypes rel
                , Foldable.fold (relColumnTypes rel)
                , Foldable.fold (relColumnDomains rel)
                ]

        -- PostgreSQL binds these parent links at creation, not at a later read.
        bindParent ref
            | Just PostgreSQLPublic <- sessDefaultRelationSchema session
            , [RelationKey temporary name] <- resolvePostgresRelationAtDefinition session catalog ref =
                NameRef name temporary
            | otherwise = ref

-- | Replace a table and install its normalized constraints in the catalog.
installDefinedTable ::
    StatementId ->
    Maybe Int ->
    SessionState ->
    RelationKey ->
    TableDef ->
    Set NameRef ->
    [RelationState] ->
    Bool ->
    (Set Name, Map.Map Ident (Set Name), Map.Map Ident (Set Name)) ->
    Catalog ->
    Catalog
installDefinedTable sid frameId session key definition unresolved copies opaqueLike (outputTypes, columnTypes, columnDomains) catalog =
    let copiedOutputTypes
            | sessDefaultRelationSchema session == Just PostgreSQLPublic = foldMap relPossibleTypes copies
            | otherwise = Set.empty
        released
            | tableOrReplace definition =
                let objectsFreed = releaseRelationObjectNames session sid key catalog
                 in case lookupRelation catalog key of
                        Just old
                            | not (Map.null (relBoundDefaultSequences old)) ->
                                detachRelationBindings session sid old Nothing objectsFreed
                        _ -> objectsFreed
            | otherwise = catalog
        catalog1 = insertRelation key (newRelation TableRelation) (clearRelationObjects key released)
        declared = definedTableRelation sid frameId session catalog key definition unresolved copies opaqueLike
        initial =
            declared
                { relPossibleTypes = Set.unions [relPossibleTypes declared, outputTypes, copiedOutputTypes]
                , relColumnTypes = Map.unionWith Set.union columnTypes (relColumnTypes declared)
                , relColumnDomains = Map.unionWith Set.union columnDomains (relColumnDomains declared)
                }
        (base, extraConstraints, indexes) = case (tableLike definition, copies) of
            ([TableLike _ (LikeKeySnapshot _)], [source])
                | not opaqueLike ->
                    mysqlLikeSnapshot sid key catalog source initial
            _ -> (initial, [], Map.empty)
        copiedChecks =
            [ value
            | TableLike ref LikeStoredReadSnapshot <- tableLike definition
            , sourceKey <- resolveRelationKeys session catalog ref
            , Just source <- [lookupRelation catalog sourceKey]
            , constraintKey <- Set.toList (relConstraints source)
            , Just state <- [Map.lookup constraintKey (catalogConstraints catalog)]
            , value@CheckConstraint {} <- [constraintValue state]
            ]
        (catalog2, constraintKeys) =
            installConstraints
                session
                sid
                key
                (tableConstraints definition ++ extraConstraints ++ copiedChecks)
                catalog1
        relation = base {relConstraints = constraintKeys, relIndexes = Map.keysSet indexes}
        installed =
            let withIndexes = catalog2 {catalogIndexes = Map.union indexes (catalogIndexes catalog2)}
                tracked
                    | relProvenLocalStorage relation = startTrackingStorage withIndexes
                    | otherwise = withIndexes
             in insertRelation key relation tracked
     in if tableOrReplace definition
            then recordForeignKeyRemovals session sid key catalog installed
            else installed

-- MySQL-family LIKE copies indexes, generated expressions and defaults
-- at creation, not rows, foreign keys, triggers, or future source DDL.
mysqlLikeSnapshot ::
    StatementId ->
    RelationKey ->
    Catalog ->
    RelationState ->
    RelationState ->
    (RelationState, [Constraint], Map.Map IndexKey IndexState)
mysqlLikeSnapshot sid target catalog source initial =
    ( initial
        { relGeneratedInputs = relGeneratedInputs source
        , relDefaultInputs = relDefaultInputs source
        , relColumnStorageFeatures = relColumnStorageFeatures source
        , relBoundDefaultSequences = relBoundDefaultSequences source
        , relSequenceDefaults = TableCounter sid <$ relSequenceDefaults source
        , relRollbackPolicy = policy
        }
    , [ value
      | key <- Set.toList (relConstraints source)
      , Just state <- [Map.lookup key (catalogConstraints catalog)]
      , let value = constraintValue state
      , isKey value
      ]
    , Map.fromList
        [ ( TableIndexKey target name
          , state {indexDefinition = Just sid, indexStateTable = Just target, indexRestoredBy = Nothing}
          )
        | key@(TableIndexKey _ name) <- Set.toList (relIndexes source)
        , Just state <- [Map.lookup key (catalogIndexes catalog)]
        ]
    )
    where
        isKey PrimaryKeyConstraint {} = True
        isKey UniqueConstraint {} = True
        isKey IndexConstraint {} = True
        isKey _ = False
        -- The destination selects the lifetime of the definition, while
        -- the storage engine of the source determines row rollback.
        policy
            | relRollbackPolicy source `elem` [RollbackDefinitionMaybeRows, KeepDefinitionMaybeRows] =
                uncertainRowRollback (relationKeyTemp target)
            | relRollbackPolicy source == RollbackDefinitionKeepRows =
                if relationKeyTemp target then KeepDefinitionAndRows else RollbackDefinitionKeepRows
            | relationKeyTemp target = KeepDefinitionRollbackRows
            | otherwise = RollbackDefinitionAndRows

-- A resolved relation is not necessarily a complete column snapshot.
-- Inheritance and partition links are kept separately from local columns,
-- and cloning an earlier opaque snapshot does not make it complete.
incompleteLikeSnapshot :: (TableLikePolicy, [RelationState]) -> Bool
incompleteLikeSnapshot (LikeKeySnapshot _, [source]) =
    relKind source /= TableRelation
        -- An implicit temporary engine and an explicit nontransactional
        -- one can share this policy. Do not infer an engine for the copy.
        || relRollbackPolicy source == KeepDefinitionAndRows
        || incompleteLikeSnapshot (LikeColumnSnapshot, [source])
incompleteLikeSnapshot (LikeColumnSnapshot, [source]) =
    isNothing (relDefinition source)
        || relOpaqueLike source
        || not (Set.null (relInheritParents source))
        || not (Set.null (relPartitionParents source))
        || ( not (hasDeclaredColumns source)
                && (relKind source /= TableRelation || not (null (relSourceReads source)))
           )
incompleteLikeSnapshot _ = True

{- | SQLite checks a database-local slot shared by tables, views and
indexes. Call this after handling legal IF NOT EXISTS skips, and
check the pre-DDL catalog: a rejected install cannot replace its owner.
-}
installInFreeSqliteSlot :: RelationKey -> Eval -> Eval -> Eval
installInFreeSqliteSlot key before installed
    | sessDefaultRelationSchema session == Just SQLiteMain
    , Just part <- nameLast (relationKeyName key)
    , let index = tableSchemaIndexKey session key part
    , isJust (lookupRelation catalog key >>= relDefinition)
        || isJust (Map.lookup index (catalogIndexes catalog) >>= indexDefinition) =
        addBarrier
            (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "occupied SQLite table, view or index name"))
            before
    | otherwise = installed
    where
        session = evalSession before
        catalog = evalCatalog before

{- | A copy may keep the old definition at this slot even after a replacement.
Carry the release requirement forward, since a slice can omit the replacement.
-}
carryCopiedRelationName ::
    StatementId -> Bool -> RelationKind -> Maybe RelationState -> Catalog -> Catalog
carryCopiedRelationName sid replacing kind existing catalog
    | replacing
    , Just old <- existing
    , relKind old == kind
    , Just original <- relDefinition old
    , Set.member original (catalogCopiedDeps catalog) =
        catalog {catalogCopiedDeps = Set.insert sid (catalogCopiedDeps catalog)}
    | otherwise = catalog

-- A direct output reuses its declared column type, not the current
-- values from that column and not arbitrary types read while binding
-- the source. Table-wide candidates only transfer on a complete
-- projection of the recorded CTAS outputs.
resolveOutputTypeDeps ::
    SessionState -> Catalog -> [QueryOutputTypeRef] -> (Set StatementId, Set Name, Set Name)
resolveOutputTypeDeps session catalog refs =
    let (castDeps, castTypes, castDomains) =
            resolveTypeOrDomainDeps session catalog [name | QueryCastType name <- refs]
        (projectedTypes, projectedDomains) = foldMap project refs
     in ( Set.union castDeps (typeDomainDeps session catalog projectedTypes projectedDomains)
        , Set.union castTypes projectedTypes
        , Set.union castDomains projectedDomains
        )
    where
        project (QueryColumnType source) = knownColumn False source
        project (QueryRowOrColumnType source) = knownColumn True source
        project (QueryWholeColumnTypes ref)
            | [key] <- resolvePostgresRelationAtDefinition session catalog ref
            , Just relation <- lookupRelation catalog key =
                let (types, domains) = foldMap allColumnTypes (outputColumnOwners session catalog key)
                    (storedTypes, storedDomains)
                        | relKind relation == TableRelation = postgresBoundTypeCandidates session catalog relation
                        | otherwise = (Set.empty, Set.empty)
                 in (Set.union types storedTypes, Set.union domains storedDomains)
            | otherwise = (Set.empty, Set.empty)
        project QueryCastType {} = (Set.empty, Set.empty)

        knownColumn alsoRow source
            | [key] <- resolvePostgresRelationAtDefinition session catalog (sourceColumnRelation source)
            , Just relation <- lookupRelation catalog key =
                let owners = outputColumnOwners session catalog key
                    col = sourceColumnName source
                    (types, domains) = foldMap (columnTypes col) owners
                    (storedTypes, storedDomains) = copiedOutputs relation (sourceColumnRelation source)
                    rowTypes
                        | alsoRow
                        , not (any (knownOutputColumn col) owners) =
                            foldMap Set.singleton (postgresRowTypeName session key)
                        | otherwise = Set.empty
                 in (Set.unions [types, storedTypes, rowTypes], Set.union domains storedDomains)
            | otherwise = (Set.empty, Set.empty)
        allColumnTypes rel =
            ( Foldable.fold (relColumnTypes rel)
            , Foldable.fold (relColumnDomains rel)
            )
        columnTypes col rel =
            ( Map.findWithDefault Set.empty col (relColumnTypes rel)
            , Map.findWithDefault Set.empty col (relColumnDomains rel)
            )
        copiedOutputs rel ref
            | relKind rel == TableRelation
            , relFromQuery rel
            , hasDeclaredColumns rel
            , relColumns rel `Set.isSubsetOf` Map.findWithDefault Set.empty ref selected =
                postgresBoundTypeCandidates session catalog rel
            | otherwise = (Set.empty, Set.empty)
        selected =
            Map.fromListWith
                Set.union
                [ (sourceColumnRelation source, Set.singleton (sourceColumnName source))
                | source <- mapMaybe projected refs
                ]
        projected (QueryColumnType source) = Just source
        projected (QueryRowOrColumnType source) = Just source
        projected _ = Nothing

outputColumnOwners :: SessionState -> Catalog -> RelationKey -> [RelationState]
outputColumnOwners session catalog key =
    mapMaybe
        (lookupRelation catalog)
        (Set.toList (relationAndAncestors session catalog parentLinks key))
    where
        parentLinks rel = Set.union (relInheritParents rel) (relPartitionParents rel)

knownOutputColumn :: Ident -> RelationState -> Bool
knownOutputColumn col rel =
    hasDeclaredColumn rel col
        || Map.member col (relColumnTypes rel)
        || Map.member col (relColumnDomains rel)

outputBindingReferences :: QueryOutputTypeBinding -> [QueryOutputTypeRef]
outputBindingReferences = \case
    NamedQueryOutput _ refs -> refs
    CopyQueryColumnNames source -> [QueryWholeColumnTypes source]
    UnnamedQueryOutputs refs -> refs

resolveNamedOutputTypes ::
    SessionState ->
    Catalog ->
    [QueryOutputTypeBinding] ->
    (Set StatementId, Map.Map Ident (Set Name), Map.Map Ident (Set Name))
resolveNamedOutputTypes session catalog bindings =
    ( foldMap (\(_, (deps, _, _)) -> deps) resolved
    , Map.unionsWith Set.union (namedTypes : map relColumnTypes copied)
    , Map.unionsWith Set.union (namedDomains : map relColumnDomains copied)
    )
    where
        resolved = [(col, resolveOutputTypeDeps session catalog inputs) | NamedQueryOutput col inputs <- bindings]
        namedTypes = Map.fromList [(col, types) | (col, (_, types, _)) <- resolved, not (Set.null types)]
        namedDomains = Map.fromList [(col, domains) | (col, (_, _, domains)) <- resolved, not (Set.null domains)]
        copied =
            [ owner
            | CopyQueryColumnNames source <- bindings
            , [key] <- [resolvePostgresRelationAtDefinition session catalog source]
            , owner <- outputColumnOwners session catalog key
            ]

-- | Install a table definition, its constraints, source links, and dependencies.
processDefineTable :: ScanState -> StatementId -> TableDef -> State Eval ()
processDefineTable scan sid definition =
    modify' $ \eval ->
        let session = evalSession eval
            catalog = evalCatalog eval
            key = definedTableKey session definition
            existing = lookupRelation catalog key
            likeReads = tableLikeReads definition
            sourceReads
                | Just DuckDBMain <- sessDefaultRelationSchema session
                , tableIfNotExists definition
                , tableFromQuery definition
                , Just old <- existing
                , isJust (relDefinition old) =
                    -- DuckDB binds the source of a skipped CTAS, but
                    -- does not materialize its rows. Keep its usual
                    -- dependencies without requiring their scan order.
                    map withoutScanOrder (tableSources definition)
                | otherwise = tableSources definition
            withoutScanOrder readFact
                | scanOrderReadCandidate (readMode readFact) = readFact {readMode = ReadData}
                | otherwise = readFact
            evalReads = foldl' processRead incoming (duckParentFallbackReads ++ sourceReads ++ likeReads)
            unknownParent ref = case resolvePostgresRelationAtDefinition session catalog ref of
                [_] -> False
                _ -> True
            incoming
                | Just PostgreSQLPublic <- sessDefaultRelationSchema session
                , any unknownParent (maybeToList (tablePartitionParent definition) ++ tableInheritParents definition) =
                    ambiguousMutation eval
                | creationCollision
                    RelationObject
                    session
                    catalog
                    (NameRef (tableName definition) (tableTemporary definition))
                    (tableIfNotExists definition || tableOrReplace definition) =
                    ambiguousMutation eval
                | otherwise = eval
            knownSnapshot clause =
                [ rel
                | sourceKey <- resolveRelationKeys session catalog (likeSource clause)
                , Just rel <- [lookupRelation catalog sourceKey]
                ]
            snapshots =
                [ (likePolicy clause, knownSnapshot clause)
                | clause <- tableLike definition
                , likePolicy clause `notElem` [LikeDependencyOnly, LikeStoredReadSnapshot]
                ]
            copies = concatMap snd snapshots
            opaqueLike = any incompleteLikeSnapshot snapshots
            -- Even a nonunique index would occupy its name on the copy
            -- if an earlier read kept its CREATE but not its DROP.
            droppedKeys =
                Set.unions
                    [ relDroppedCheckingIndexes source `Set.union` relDroppedOtherIndexes source
                    | (LikeKeySnapshot _, [source]) <- snapshots
                    ]
            -- REFERENCES can keep an old parent generation alive even
            -- without a data read, just as ALTER TABLE ADD FOREIGN KEY can.
            parents =
                [ (foreignKey, foreignKeyParentKeys session catalog key foreignKey)
                | ForeignKeyConstraint foreignKey <- tableConstraints definition
                ]
            parentDeps =
                foldMap
                    (foldMap (\parent -> relationReadDeps session catalog parent ReadSchema [] False) . snd)
                    parents
            duckParents
                | Just DuckDBMain <- sessDefaultRelationSchema session =
                    [(foreignKey, keys, knownDuckDBForeignKeyParent catalog keys) | (foreignKey, keys) <- parents]
                | otherwise = []
            -- Do not perform a second, session-relative lookup of a bound
            -- parent. Keep the former read for cases we cannot prove.
            duckParentFallbackReads =
                [ ReadFact (foreignKeyParent foreignKey) ReadSchema (foreignKeyParentColumns foreignKey) False
                | (foreignKey, _, Nothing) <- duckParents
                ]
            boundDuckParents = [parent | (_, _, Just (parent, _)) <- duckParents]
            rejectedForeignKey =
                listToMaybe $
                    [ detail
                    | (foreignKey, _, Just parent) <- duckParents
                    , Just detail <- [duckDBForeignKeyProblem catalog key parent foreignKey]
                    ]
                        ++ [ "DuckDB foreign key names a released parent"
                           | (_, [parent@(RelationKey _ (Name [_, _]))], Nothing) <- duckParents
                           , parent /= key
                           , duckDBReleasedParentStillAbsent scan catalog parent
                           ]
            (definitionDeps, schemaDeps) = tableDefinitionDeps session catalog key definition existing
            deps =
                definitionDeps
                    `Set.union` droppedKeys
                    `Set.union` parentDeps
            eval1 =
                addTouches
                    (concatMap relationTouchKeys (key : boundDuckParents))
                    (addWitnessedDeps deps [(SchemaBindingWitness, schemaDeps)] evalReads)
            missingSources = snd . classifySources (resolveRelationKeys session catalog) catalog
            unresolved = missingSources (tableSources definition)
            missingLikeSources = missingSources likeReads
            eval2 =
                addUnresolvedSourceBarriers
                    "table"
                    (tableName definition)
                    (unresolved `Set.union` missingLikeSources)
                    eval1
            eval3
                | opaqueLike =
                    addBarrier
                        (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "unmodeled CREATE TABLE LIKE metadata"))
                        eval2
                | otherwise = eval2
            checkBeforeSkip = any ((== LikeKeySnapshot CheckLikeSourceFirst) . likePolicy) (tableLike definition)
            occupant =
                relationSlotDeps session catalog key
                    <> foldMap snd (filter (pgClassClaimCertain . fst) pgIndexClaims)
            pgIndexClaims
                | Just PostgreSQLPublic <- sessDefaultRelationSchema session =
                    [(claim, origins) | (claim, origins) <- pgClassClaims session catalog key, indexClaim claim]
                | otherwise = []
            indexClaim (PgIndexClaim _) = True
            indexClaim (PgPossibleIndexClaim _) = True
            indexClaim (PgKeyConstraintClaim _) = True
            indexClaim (PgPossibleKeyConstraintClaim _) = True
            indexClaim _ = False
            uncertainPgNamespace =
                not
                    ( Set.null
                        (creationFallbacks session catalog (NameRef (tableName definition) (tableTemporary definition)))
                    )
            certainPgClaims = filter (pgClassClaimCertain . fst) pgIndexClaims
            relevantPgClaims
                | null certainPgClaims = pgIndexClaims
                | otherwise = certainPgClaims
            uncertainPgSlot = uncertainPgNamespace || null certainPgClaims
            occupiedPgIndex = not (null pgIndexClaims)
            rejectPgIndexSlot =
                addBarrier
                    ( ScopedBarrier
                        scope
                        UnknownDDLBarrier
                        (Just "PostgreSQL table creation names an occupied or uncertain index slot")
                    )
                    ((addDeps (foldMap snd relevantPgClaims) eval3) {evalPgMayAbort = True})
                where
                    scope
                        | uncertainPgNamespace = GlobalScope
                        | otherwise = RelationScope (NameRef (relationKeyName key) (relationKeyTemp key))
            outputRefs = tableQueryTypeReferences definition
            (outputTypeDeps, outputTypes, outputDomains) =
                resolveOutputTypeDeps session catalog (concatMap outputBindingReferences outputRefs)
            (_, outputColumnTypes, outputColumnDomains) =
                resolveNamedOutputTypes session catalog outputRefs
            installTable =
                let installed =
                        retainBoundDefaultSchemaDeps key $
                            modifyCatalog
                                ( carryCopiedRelationName sid (tableOrReplace definition) TableRelation existing
                                    . installDefinedTable
                                        sid
                                        (evalFrameId eval)
                                        session
                                        key
                                        definition
                                        unresolved
                                        copies
                                        opaqueLike
                                        (Set.union outputTypes outputDomains, outputColumnTypes, outputColumnDomains)
                                )
                                (addDeps outputTypeDeps (recordExternalInputs key parentDeps (recordCopiedInputs key eval3)))
                    checked
                        | any temporalConstraint (tableConstraints definition)
                            || hasUnprovenTemporalForeignKeyDefinition sid key (evalCatalog installed) =
                            installed {evalPgMayAbort = True}
                        | otherwise = installed
                 in if hasUnresolvedForeignKeyDefinition sid key (evalCatalog checked)
                        then
                            addBarrier
                                (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "unresolved PostgreSQL foreign-key parent key"))
                                checked
                        else installInFreeSqliteSlot key eval (protectSequenceSlot key checked)
            checkOnCommit =
                addBarrier
                    ( ScopedBarrier
                        GlobalScope
                        UnknownDDLBarrier
                        (Just "ON COMMIT without a proven temporary PostgreSQL table")
                    )
                    eval3
         in case (duckDBReadOnlyRelationBarrier eval key, postgresOnCommitProblem session key definition) of
                (Just barrier, _) -> addBarrier barrier eval3
                (_, Just OnCommitNamespaceMismatch) -> checkOnCommit
                (_, problem)
                    | Just detail <- rejectedForeignKey ->
                        addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail)) eval3
                    | occupiedPgIndex && (not (tableIfNotExists definition) || uncertainPgSlot) -> rejectPgIndexSlot
                    | tableIfNotExists definition && (isJust existing || not (Set.null occupant)) ->
                        let skipped = addDeps occupant (if checkBeforeSkip then eval3 else eval2)
                         in if any relImplicitRollback existing
                                then
                                    addBarrier
                                        ( ScopedBarrier
                                            GlobalScope
                                            PostgreSQLTransactionBoundaryBarrier
                                            (Just "IF NOT EXISTS after an implicit rollback")
                                        )
                                        skipped
                                else skipped
                    | Just SQLiteMain <- sessDefaultRelationSchema session
                    , Just detail <- sqliteTableDeclarationProblem definition ->
                        addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail)) eval3
                    | Just barrier <-
                        duckDBRelationCreationConflict session TableRelation (tableOrReplace definition) existing ->
                        addBarrier barrier eval3
                    | tableOrReplace definition
                    , duckDBHasBoundForeignKeyChild session catalog key ->
                        addBarrier
                            ( ScopedBarrier
                                GlobalScope
                                UnknownDDLBarrier
                                (Just "DuckDB cannot replace a table with a live foreign-key child")
                            )
                            eval3
                    | isJust problem -> checkOnCommit
                    | otherwise -> installTable

-- SQLite skips a same-slot conditional table declaration before binding
-- its columns and keys. Derived CTAS names are not written declarations.
sqliteTableDeclarationProblem :: TableDef -> Maybe Text
sqliteTableDeclarationProblem definition
    | tableFromQuery definition || isNothing (tableSqliteStorage definition) = Nothing
    | Set.size declared /= length columns = Just "SQLite table declaration repeats a column"
    | length primary > 1 = Just "SQLite table declaration repeats the primary key"
    | Just storage <- tableSqliteStorage definition
    , sqliteStorageRowLayout storage == SqliteWithoutRowidTable
    , null primary =
        Just "SQLite WITHOUT ROWID table needs a primary key"
    | any (any (`Set.notMember` declared)) keys = Just "SQLite table key names a missing column"
    | any (any (`Set.member` generated)) primary = Just "SQLite primary key names a generated column"
    | not (null columns) && all columnGenerated columns = Just "SQLite table needs a physical column"
    | otherwise = Nothing
    where
        columns = tableColumns definition
        declared = Set.fromList (map columnName columns)
        generated = Set.fromList [columnName col | col <- columns, columnGenerated col]
        constraints = tableConstraints definition
        primary = [members | PrimaryKeyConstraint _ (EqualityColumns members) <- constraints]
        keys = primary ++ [members | UniqueConstraint _ (EqualityColumns members) <- constraints]

-- Only definite occupants of the actual CREATE slot count. Ordinary
-- CREATE rejects either kind; OR REPLACE can replace only its own kind.
-- Both callers handle IF NOT EXISTS before checking the conflict.
duckDBRelationCreationConflict ::
    SessionState -> RelationKind -> Bool -> Maybe RelationState -> Maybe ScopedBarrier
duckDBRelationCreationConflict session requested replace existing
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , Just old <- existing
    , isJust (relDefinition old)
    , Set.null (relCreationFallbacks old)
    , relKind old `elem` [TableRelation, ViewRelation]
    , not replace || relKind old /= requested =
        Just (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail))
    | otherwise = Nothing
    where
        detail
            | replace = "DuckDB cannot replace a relation with another kind"
            | otherwise = "DuckDB CREATE relation name is already occupied"

-- An absent slot alone may belong to an untracked catalog.
duckDBReleasedParentStillAbsent :: ScanState -> Catalog -> RelationKey -> Bool
duckDBReleasedParentStillAbsent scan catalog parent
    | Just released <- vacantRelationRelease catalog parent =
        duckDBReleaseSurvivesCatalogChanges scan released
    | otherwise = False

-- Use the same resolved parent as dependency collection and installation.
knownDuckDBForeignKeyParent :: Catalog -> [RelationKey] -> Maybe (RelationKey, RelationState)
knownDuckDBForeignKeyParent catalog [parent@(RelationKey _ (Name [_, _]))]
    | Just relation <- lookupRelation catalog parent
    , isJust (relDefinition relation)
    , relKind relation `elem` [TableRelation, ViewRelation]
    , Set.null (relCreationFallbacks relation) =
        Just (parent, relation)
knownDuckDBForeignKeyParent _ _ = Nothing

duckDBForeignKeyProblem ::
    Catalog -> RelationKey -> (RelationKey, RelationState) -> ForeignKey -> Maybe Text
duckDBForeignKeyProblem catalog child (parent, relation) foreignKey
    | child /= parent
    , relKind relation == ViewRelation =
        Just "DuckDB foreign key references a view, not a table"
    | duckDBForeignKeyCrossesNamespace child parent =
        Just "DuckDB foreign key crosses table namespaces"
    -- A self-reference binds the incoming declaration, not the old
    -- generation that happens to occupy this name before CREATE.
    | child /= parent
    , not (relOpaqueLike relation)
    , not (any requiredKey constraints) =
        Just "DuckDB foreign key has no matching declared parent key"
    | otherwise = Nothing
    where
        constraints =
            [ constraintValue state
            | key <- Set.toList (relConstraints relation)
            , Just state <- [Map.lookup key (catalogConstraints catalog)]
            ]
        columns = foreignKeyParentColumns foreignKey
        arity = length (foreignKeyChildColumns foreignKey)
        -- Without an explicit column list DuckDB uses only the primary
        -- key. Explicit lists match a declared key in order. A standalone
        -- unique index enforces local writes but is not a referenced key.
        requiredKey (PrimaryKeyConstraint _ (EqualityColumns keyColumns))
            | null columns = length keyColumns == arity
            | otherwise = explicitKey keyColumns
        requiredKey (UniqueConstraint _ (EqualityColumns keyColumns)) = explicitKey keyColumns
        requiredKey _ = False
        explicitKey keyColumns = not (null columns) && length columns == arity && columns == keyColumns

-- The native binder rejects a live parent table outside the child's
-- namespace even when CREATE TABLE IF NOT EXISTS would skip the child.
duckDBForeignKeyCrossesNamespace :: RelationKey -> RelationKey -> Bool
duckDBForeignKeyCrossesNamespace (RelationKey childTemp (Name [childSchema, _])) (RelationKey parentTemp (Name [parentSchema, _])) =
    (childTemp, childSchema) /= (parentTemp, parentSchema)
duckDBForeignKeyCrossesNamespace _ _ = False

data OnCommitProblem = OnCommitNamespaceMismatch | OnCommitOwnerUnproven

-- An ordinary CREATE checks namespace/persistence compatibility before
-- IF NOT EXISTS. The clause itself is checked only when CREATE runs.
postgresOnCommitProblem :: SessionState -> RelationKey -> TableDef -> Maybe OnCommitProblem
postgresOnCommitProblem session key definition
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just clause <- tableOnCommit definition =
        case key of
            RelationKey True (Name [_])
                | onCommitAllowsTempOwner clause -> Nothing
            RelationKey True _
                | not (tableFromQuery definition) -> Just OnCommitNamespaceMismatch
            _ -> Just OnCommitOwnerUnproven
    | otherwise = Nothing

-- PostgreSQL fixes the projection at definition time. A later ADD COLUMN
-- on the source cannot make an INSERT through a star supply that column.
bindInsertProjection ::
    Catalog -> Set RelationKey -> ViewDef -> Maybe (Maybe [Ident], [(Ident, Ident)])
bindInsertProjection catalog sources definition = do
    projection <- viewInsertProjection definition
    [key] <- pure (Set.toList sources)
    source <- lookupRelation catalog key
    let aliases = viewColumns definition
        expand ProjectStar = map (\col -> (Just col, Just col)) <$> declaredColumnOrder source
        expand (ProjectColumn output column) = Just [(output, column)]
    pure $ case concat <$> traverse expand projection of
        Nothing -> (Nothing, [])
        Just slots ->
            let outputs = take (length slots) (map Just aliases ++ drop (length aliases) (map fst slots))
                pairs = [(out, col) | (Just out, Just col) <- zip outputs (map snd slots)]
             in (sequence outputs, pairs)

-- Binding a DuckDB view can fail without replacing the old body. Reads
-- must then observe either body's live inputs, not their values at CREATE.
possibleDuckView :: RelationState -> RelationState -> RelationState
possibleDuckView old new =
    new
        { relCreationFallbacks = relCreationFallbacks old <> relCreationFallbacks new
        , relSources = relSources old <> relSources new
        , relUnresolvedSources = relUnresolvedSources old <> relUnresolvedSources new
        , relSourceReads = both relSourceReads
        , relFieldCandidates = both relFieldCandidates
        , relViewTypeNames = both relViewTypeNames
        , relViewBindDeps = relViewBindDeps old <> relViewBindDeps new
        , relDeferredReadEffects = relDeferredReadEffects old <> relDeferredReadEffects new
        , relDeferredSequenceEffects = relDeferredSequenceEffects old || relDeferredSequenceEffects new
        , relColumnShape = agreed relColumnShape (UnorderedColumns Set.empty)
        , relInsertProjection = agreed relInsertProjection Nothing
        , relViewCountsRows = relViewCountsRows old && relViewCountsRows new
        , relViewHasConstantRowProjection =
            relViewHasConstantRowProjection old && relViewHasConstantRowProjection new
        , relColumnLineage = agreed relColumnLineage []
        , relConditionColumns = both relConditionColumns
        }
    where
        both :: (Ord a) => (RelationState -> [a]) -> [a]
        both field = Set.toList (Set.fromList (field old ++ field new))

        agreed :: (Eq a) => (RelationState -> a) -> a -> a
        agreed field unknown
            | field old == field new = field new
            | otherwise = unknown

-- | Install a view definition and its source/lineage metadata.
processDefineView :: StatementId -> ViewDef -> State Eval ()
processDefineView sid definition =
    modify' $ \eval ->
        let session = evalSession eval
            catalog = evalCatalog eval
            viewRef = NameRef (viewName definition) (viewTemporary definition)
            key = relationFallbackKey session viewRef
            bindSources = viewSourcesBound session kind
            typeNames = viewTypeReferences definition
            (typeDeps, typeCandidates)
                | bindSources =
                    let (deps, types, domains) = resolveTypeOrDomainDeps session catalog typeNames
                     in (deps, Set.union types domains)
                | otherwise = (viewTypeDeps session catalog Nothing key typeNames, Set.empty)
            (outputDeps, outputTypesMap, outputDomainsMap)
                | bindSources = resolveNamedOutputTypes session catalog (viewOutputTypeReferences definition)
                | otherwise = (Set.empty, Map.empty, Map.empty)
            outputTypeBindings rel = Foldable.fold (relColumnTypes rel) <> Foldable.fold (relColumnDomains rel)
            resolveSource
                | bindSources = resolvePostgresRelationAtDefinition
                | otherwise = resolveViewSourceKeys key
            refs =
                Map.fromList
                    [ (reference, NameRef name temporary)
                    | readFact <- viewSources definition
                    , let reference = readSource readFact
                    , [RelationKey temporary name] <- [resolveSource session catalog reference]
                    ]
            bindRead readFact =
                (\ref -> readFact {readSource = ref}) <$> Map.lookup (readSource readFact) refs
            bindColumn column =
                (\ref -> column {sourceColumnRelation = ref}) <$> Map.lookup (sourceColumnRelation column) refs
            bindLineage lineage =
                lineage {lineageSources = lineageSources lineage >>= traverse bindColumn}
            boundConditions = traverse bindColumn (viewConditionColumns definition)
            sourceReads
                | bindSources = mapMaybe bindRead (viewSources definition)
                | otherwise = viewSources definition
            columnLineage
                | not bindSources = viewColumnLineage definition
                | isJust boundConditions = map bindLineage (viewColumnLineage definition)
                | otherwise = [] -- Use the complete read facts if a condition could not be attributed.
            conditionColumns
                | bindSources = fromMaybe [] boundConditions
                | otherwise = viewConditionColumns definition
            existing = lookupRelation catalog key
            fallbacks = creationFallbacks session catalog viewRef
            freshSlot = isNothing existing && Set.null occupant
            provedVacant =
                freshSlot
                    && Set.null fallbacks
                    && Map.member key (catalogRemovedRelations catalog)
                    && not (creationCollision RelationObject session catalog viewRef True)
            evalReads =
                foldl'
                    (processReadWith (Just key) resolveSource)
                    incoming
                    (map definingRead (viewSources definition))
            -- A stored reference must not be rebound to a different search path on use.
            ambiguousBinding readFact = case resolveSource session catalog (readSource readFact) of
                _ : _ : _ -> True
                _ -> False
            incoming
                | bindSources && any ambiguousBinding (viewSources definition) =
                    addBarrier
                        (ScopedBarrier GlobalScope UnknownViewBarrier (Just "ambiguous PostgreSQL view binding"))
                        eval
                | creationCollision
                    RelationObject
                    session
                    catalog
                    viewRef
                    (viewIfNotExists definition || viewOrReplace definition) =
                    ambiguousMutation eval
                | otherwise = eval
            -- Binding an ordinary view does not evaluate these sources.
            -- Keep the original markers for reads of the view.
            definingRead readFact
                | kind == ViewRelation
                , scanOrderReadCandidate (readMode readFact)
                    || readMode readFact `elem` [ReadPositionalInput, ReadMariaDBSystemTime] =
                    readFact {readMode = ReadSchema}
                | otherwise = readFact
            existingDeps = maybe Set.empty (const (relationAllDeps session catalog key)) existing
            schemaDeps = creationSchemaDeps session catalog key viewRef
            eval1 =
                addTouches
                    (relationTouchKeys key)
                    ( addWitnessedDeps
                        ( existingDeps
                            `Set.union` createReleaseDeps catalog key
                            `Set.union` relationObjectDeps session catalog key
                            `Set.union` schemaDeps
                            `Set.union` typeDeps
                            `Set.union` outputDeps
                        )
                        [(SchemaBindingWitness, schemaDeps)]
                        evalReads
                    )
            (sources, unresolved) = classifySources (resolveSource session catalog) catalog (viewSources definition)
            eval2 = addUnresolvedSourceBarriers "view" (viewName definition) unresolved eval1
            kind
                | viewMaterialized definition = MaterializedViewRelation
                | otherwise = ViewRelation
            projection = bindInsertProjection catalog sources definition
            relation =
                (newRelation kind)
                    { relDefinition = Just sid
                    , relCreationFallbacks = fallbacks
                    , relViewPopulation = viewPopulation definition
                    , relViewPopulationUncertain =
                        viewIfNotExists definition && isJust (viewPopulation definition) && not provedVacant
                    , relViewIndexInventoryKnown =
                        kind == MaterializedViewRelation
                            && freshSlot
                            && (not (viewIfNotExists definition) || provedVacant)
                    , relDeferredSequenceEffects = viewDeferredSequenceEffects definition
                    , relViewTypeNames = if bindSources then [] else typeNames
                    , relColumnTypes = outputTypesMap
                    , relColumnDomains = outputDomainsMap
                    , relPossibleTypes = typeCandidates <> Foldable.fold outputTypesMap <> Foldable.fold outputDomainsMap
                    , relViewBindDeps = bindings
                    , relDeferredReadEffects = viewReadEffects definition
                    , relColumnShape = case projection of
                        Just (Just names@(_ : _), _) -> declaredShape names
                        _ -> UnorderedColumns (Set.fromList (viewColumns definition))
                    , relSources = sources
                    , relInsertProjection = snd <$> projection
                    , relUnresolvedSources = unresolved
                    , relSourceReads = sourceReads
                    , relFieldCandidates = viewFieldCandidates definition
                    , relViewCountsRows = viewCountsRows definition
                    , relViewHasConstantRowProjection = viewHasConstantRowProjection definition
                    , relColumnLineage = columnLineage
                    , relConditionColumns = conditionColumns
                    }
            bindings
                | Just DuckDBMain <- sessDefaultRelationSchema session = evalDeps evalReads
                | otherwise = Set.empty
            occupant = relationSlotDeps session catalog key
            install rel =
                carryCopiedRelationName
                    sid
                    (viewOrReplace definition)
                    kind
                    existing
                    (insertRelation key rel (clearRelationObjects key catalog))
            possibleView
                | Just DuckDBMain <- sessDefaultRelationSchema session
                , Just old <- existing
                , kind == ViewRelation
                , relKind old == ViewRelation =
                    Just (install (possibleDuckView old relation))
                | otherwise = Nothing
            afterReplacement
                | Just possible <- possibleView = possible
                | viewOrReplace definition
                , bindSources
                , Just old <- existing
                , viewSourcesBound session (relKind old) =
                    let
                        prior = viewInsertRoutes old
                        -- Replacement changes the definition, not the view's identity.
                        replacement =
                            relation
                                { relDetachedDependents = relDetachedDependents old
                                , relDetachedColumnDeps = relDetachedColumnDeps old
                                , relColumnTypes = Map.union outputTypesMap (relColumnTypes old)
                                , relColumnDomains = Map.union outputDomainsMap (relColumnDomains old)
                                , relPriorInsertRoutes = prior
                                , relColumnShape =
                                    if Map.null prior || relColumnShape old == relColumnShape relation
                                        then relColumnShape relation
                                        else UnorderedColumns (relColumns old <> relColumns relation)
                                , relDefaultInputs = relDefaultInputs old
                                , relBoundDefaultSequences = relBoundDefaultSequences old
                                , relPossibleDefaultSequences = relPossibleDefaultSequences old
                                , relPossibleTypes = relPossibleTypes relation <> outputTypeBindings old
                                }
                        replaced = install replacement
                     in
                        recordViewBindingReleases
                            sid
                            (viewSourceRequirements session catalog key old Nothing)
                            (viewSourceRequirements session replaced key replacement Nothing)
                            (recordViewTypeReleases sid session old replaced)
                | otherwise = install relation
         in case duckDBReadOnlyRelationBarrier eval key of
                Just barrier -> addBarrier barrier eval2
                Nothing
                    | viewIfNotExists definition && (isJust existing || not (Set.null occupant)) ->
                        addDeps occupant (eval2 {evalCatalog = fromMaybe catalog possibleView})
                    | Just barrier <- duckDBRelationCreationConflict session kind (viewOrReplace definition) existing ->
                        addBarrier barrier (eval2 {evalCatalog = fromMaybe catalog possibleView})
                    | otherwise ->
                        installInFreeSqliteSlot key eval $
                            protectSequenceSlot
                                key
                                (eval2 {evalCatalog = afterReplacement})

-- | Collect view-source barriers after the definition's read dependencies.
addUnresolvedSourceBarriers :: Text -> Name -> Set NameRef -> Eval -> Eval
addUnresolvedSourceBarriers kindLabel objName unresolved eval0 =
    foldl'
        (flip addBarrier)
        eval0
        [ ScopedBarrier
            (RelationScope reference)
            UnresolvedViewSourceBarrier
            (Just ("unresolved source of " <> kindLabel <> " " <> nameText objName))
        | reference <- Set.toList unresolved
        ]

-- A computed key may reference a PostgreSQL whole row, not a column.
resolveIndexInputs :: Catalog -> [RelationKey] -> IndexDef -> IndexDef
resolveIndexInputs catalog keys def
    | indexShape def /= ComputedIndex = def
    | [key] <- keys
    , Just owner <- Map.lookup key (catalogRelations catalog)
    , all (hasDeclaredColumn owner) (indexColumns def) =
        def
    | otherwise = def {indexShape = OpaqueIndex}

definedIndexKeys :: SessionState -> Catalog -> [RelationKey] -> IndexDef -> [IndexKey]
definedIndexKeys session catalog tableKeys definition =
    case (indexRef definition, indexSchemaPlacement definition, tableKeys) of
        (NamedIndex (Name [part]), IndexTableSchema, [tableKey]) ->
            [tableSchemaIndexKey session tableKey part]
        _ -> resolveIndexKeys session catalog (indexRef definition)

-- | Install an index and associate it with its resolved table.
processDefineIndex :: ScanState -> StatementId -> IndexDef -> State Eval ()
processDefineIndex scan sid raw = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        tableKeys = resolveRelationKeys session catalog (indexTable raw)
        definition = resolveIndexInputs catalog tableKeys raw
        inputs = if indexShape definition == OpaqueIndex then [] else indexColumns definition
        indexKeys = definedIndexKeys session catalog tableKeys definition
        tableDeps =
            Set.unions
                [ relationReadDeps session catalog tableKey ReadData inputs False
                    `Set.union` relationTargetDeps session catalog tableKey (indexTable definition)
                | tableKey <- tableKeys
                ]
    case tableKeys of
        _ : _ : _ -> modify' ambiguousMutation
        [key]
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , exactReleasedRelationStillVacant scan sid session catalog (indexTable raw) ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownIndexBarrier (Just "DuckDB CREATE INDEX names a released relation"))
                    )
            | Just barrier <- duckDBReadOnlyRelationBarrier eval key
            , Just TableRelation <- definedRelationKind catalog key ->
                modify' (addBarrier barrier)
            | sessDefaultRelationSchema session `elem` [Just SQLiteMain, Just DuckDBMain, Just PostgreSQLPublic]
            , Just ViewRelation <- definedRelationKind catalog key ->
                modify'
                    (addBarrier (ScopedBarrier GlobalScope UnknownIndexBarrier (Just "index owner is an ordinary view")))
        _
            | NamedIndex (Name [_, _]) <- indexRef definition
            , unresolvedSqliteOwner session catalog tableKeys ->
                modify'
                    (addBarrier (ScopedBarrier GlobalScope UnknownIndexBarrier (Just "unresolved SQLite index owner")))
        _ -> case indexKeys of
            [] -> pure ()
            [indexKey]
                -- A later CREATE SCHEMA may make two different physical
                -- indexes share the same provisional key. Never detach
                -- the first table's unique key in that case.
                | Just existing <- Map.lookup indexKey (catalogIndexes catalog)
                , indexStateTable existing /= listToMaybe tableKeys
                , let prior = indexOwnerFallbacks catalog existing
                , let incoming = foldMap (maybe Set.empty relCreationFallbacks . lookupRelation catalog) tableKeys
                , not (Set.null prior && Set.null incoming) ->
                    modify' ambiguousMutation
                -- DuckDB names the index in the actual table's namespace,
                -- even if a same-name index in that schema belongs to a
                -- different table. OR REPLACE still rejects a duplicate.
                | Just DuckDBMain <- sessDefaultRelationSchema session
                , NamedIndex (Name [_]) <- indexRef definition
                , indexSchemaPlacement definition == IndexTableSchema
                , [owner] <- tableKeys
                , Just TableRelation <- definedRelationKind catalog owner
                , not (indexIfNotExists definition)
                , Just existing <- Map.lookup indexKey (catalogIndexes catalog)
                , isJust (indexDefinition existing)
                , Just indexed <- indexStateTable existing
                , Just TableRelation <- definedRelationKind catalog indexed ->
                    modify'
                        ( addBarrier
                            (ScopedBarrier GlobalScope UnknownIndexBarrier (Just "DuckDB CREATE INDEX name is already occupied"))
                        )
                | sessDefaultRelationSchema session == Just SQLiteMain
                , indexIfNotExists definition
                , not (knownConditionalIndex session catalog definition tableKeys indexKey) ->
                    modify'
                        ( addBarrier
                            (ScopedBarrier GlobalScope UnknownIndexBarrier (Just "uncertain SQLite conditional index"))
                        )
                | otherwise -> installDefinedIndex sid definition catalog tableKeys tableDeps indexKey
            _ -> modify' ambiguousMutation

-- SQLite resolves the owner before testing the name, but a known
-- duplicate need not bind replacement columns. SQLite still parses
-- the entire declaration before skipping: only direct keys have had
-- their syntax checked. A fresh unique build can fail on existing rows.
knownConditionalIndex :: SessionState -> Catalog -> IndexDef -> [RelationKey] -> IndexKey -> Bool
knownConditionalIndex session catalog def [table] key@(NamedIndexKey name@(Name [db, part]))
    | db `elem` [Ident "main", Ident "temp"]
    , not ("sqlite_" `T.isPrefixOf` identText part)
    , Just owner <- lookupRelation catalog table
    , isJust (relDefinition owner)
    , relKind owner == TableRelation
    , hasDeclaredColumns owner
    , indexShape def == PlainIndex
    , not (null (indexColumns def))
    , Map.notMember (indexRelationKey session name) (catalogRelations catalog) =
        isJust (Map.lookup key (catalogIndexes catalog) >>= indexDefinition)
            || ( all (hasDeclaredColumn owner) (indexColumns def)
                    && not (relFromQuery owner)
                    && (not (indexUnique def) || Set.null (relDataWrites owner))
               )
knownConditionalIndex _ _ _ _ _ = False

-- A fallback name is not evidence that SQLite can resolve the owner.
unresolvedSqliteOwner :: SessionState -> Catalog -> [RelationKey] -> Bool
unresolvedSqliteOwner session catalog keys =
    sessDefaultRelationSchema session == Just SQLiteMain
        && all (`Map.notMember` catalogRelations catalog) keys

installDefinedIndex ::
    StatementId -> IndexDef -> Catalog -> [RelationKey] -> Set StatementId -> IndexKey -> State Eval ()
installDefinedIndex sid definition catalog tableKeys tableDeps indexKey =
    modify' $ \current ->
        let existing = Map.lookup indexKey (catalogIndexes (evalCatalog current))
            existingDeps =
                foldMap indexOrigins existing
            ownerName = case indexKey of
                NamedIndexKey name -> name
                TableIndexKey table _ -> relationKeyName table
            current1 =
                addTouches
                    (indexTouchKeys indexKey (listToMaybe tableKeys))
                    ( addDeps
                        ( Set.unions
                            [ tableDeps
                            , existingDeps
                            , indexCreationDeps (evalSession current) catalog indexKey
                            , objectSchemaDeps (evalSession current) catalog ownerName
                            ]
                        )
                        current
                    )
            catalog0 =
                maybe
                    (evalCatalog current1)
                    ( \oldKey ->
                        modifyRelation
                            oldKey
                            ( \relation ->
                                relation
                                    { relIndexes = Set.delete indexKey (relIndexes relation)
                                    , relViewIndexInventoryKnown = False
                                    }
                            )
                            (evalCatalog current1)
                    )
                    (existing >>= indexStateTable)
            newState =
                IndexState
                    { indexDefinition = Just sid
                    , indexStateTable = listToMaybe tableKeys
                    , indexStateColumns = indexColumns definition
                    , indexStateUnique = indexUnique definition
                    , indexStateShape = indexShape definition
                    , indexRestoredBy = Nothing
                    }
            catalog1 = catalog0 {catalogIndexes = Map.insert indexKey newState (catalogIndexes catalog0)}
            catalog2 =
                foldl'
                    ( \cat' tableKey ->
                        modifyRelation
                            tableKey
                            ( \relation ->
                                relation
                                    { relIndexes = Set.insert indexKey (relIndexes relation)
                                    , relViewIndexInventoryKnown = relViewIndexInventoryKnown relation && isNothing existing
                                    }
                            )
                            cat'
                    )
                    catalog1
                    tableKeys
         in if (indexIfNotExists definition || indexPreserveOnDuplicate definition) && isJust existing
                then current1
                else case indexKey of
                    NamedIndexKey name ->
                        installInFreeSqliteSlot
                            (indexRelationKey (evalSession current) name)
                            current
                            (current1 {evalCatalog = catalog2})
                    TableIndexKey {} -> current1 {evalCatalog = catalog2}

-- Trigger body dependencies

-- | Collect dependencies referenced by inline trigger effects.
triggerBodyDeps :: SessionState -> Catalog -> TriggerBody -> Set StatementId
triggerBodyDeps session catalog = \case
    TriggerInline effects -> Set.unions (map effectDeps effects)
    TriggerFunction _ _ -> Set.empty
    TriggerOpaque -> Set.empty
    where
        effectDeps = \case
            TriggerDml event ->
                Set.unions
                    [ relationAllDeps session catalog key
                    | key <- resolveRelationKeys session catalog (dmlEventTarget event)
                    ]
            TriggerRead readFact ->
                Set.unions
                    [ relationReadDeps session catalog key (readMode readFact) (readColumns readFact) (readOnly readFact)
                    | key <- resolveRelationKeys session catalog (readSource readFact)
                    ]
            TriggerWriteSequence write ->
                sequenceWriteDeps session catalog (sequenceWriteTarget write)
            TriggerMayAllocateMySQLLastInsertId _ -> Set.empty
            TriggerSession _ -> Set.empty
            TriggerBarrier _ -> Set.empty

-- | Collect sequence-definition and prior-write dependencies for a sequence target.
sequenceWriteDeps :: SessionState -> Catalog -> NameRef -> Set StatementId
sequenceWriteDeps session catalog target =
    Set.unions
        [ sequenceAccessDeps session catalog target key ReadData
        | key <- resolveSequenceKeys session catalog target
        ]

-- Triggers, sequences, types, schemas

{- | A non-TEMP SQLite trigger can access only its own database.
Bind the stored references once, so definition, rename and firing all
see the same owner even if a temporary shadow appears later.
https://www.sqlite.org/lang_createtrigger.html#syntax_restrictions_on_update_delete_and_insert_statements_within_triggers
-}
scopeTrigger :: SessionState -> Catalog -> TriggerDef -> TriggerDef
scopeTrigger session catalog def
    | sessDefaultRelationSchema session /= Just SQLiteMain = def
    | NamedTrigger (Name [schema, _]) <- triggerRef def =
        if schema == temp then def else bind schema def {triggerTable = qualify schema (triggerTable def)}
    | NamedTrigger (Name [name]) <- triggerRef def =
        let named schema = def {triggerRef = NamedTrigger (Name [schema, name])}
         in if triggerTemporary def
                then named temp
                else case resolveRelationKeys session catalog (triggerTable def) of
                    [RelationKey True _] -> named temp
                    [RelationKey False (Name [schema, _])] -> bind schema (named schema)
                    _ -> def
    | otherwise = def
    where
        temp = Ident "temp"
        qualify schema (NameRef (Name [part]) False) = NameRef (Name [schema, part]) False
        qualify _ ref = ref
        bind schema trigger =
            let onRead fact = fact {readSource = qualify schema (readSource fact)}
             in trigger
                    { triggerWhenReads = map onRead (triggerWhenReads trigger)
                    , triggerOwnerColumnRefs =
                        Set.map (mapTriggerColumnSource (qualify schema)) <$> triggerOwnerColumnRefs trigger
                    , triggerBody =
                        mapTriggerBody onRead (mapDmlTarget (qualify schema)) (qualify schema) (triggerBody trigger)
                    }

-- | Install a trigger and record dependencies from its target, conditions, and body.
processDefineTrigger :: ScanState -> StatementId -> TriggerDef -> State Eval ()
processDefineTrigger scan sid rawDefinition = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        definition = scopeTrigger session catalog rawDefinition
        triggerKeys = resolveTriggerKeys session catalog (triggerRef definition)
        tableKeys = resolveRelationKeys session catalog (triggerTable definition)
        -- Use the written owner for this proof. The stored binding may
        -- otherwise have qualified a bare name that could find a namesake.
        writtenOwner = triggerTable rawDefinition
        tableDeps =
            Set.unions
                [ relationAllDeps session catalog tableKey
                    `Set.union` relationTargetDeps session catalog tableKey (triggerTable definition)
                | tableKey <- tableKeys
                ]
        referencedDeps =
            maybe
                Set.empty
                ( \reference ->
                    Set.unions
                        [ relationAllDeps session catalog tableKey
                        | tableKey <- resolveRelationKeys session catalog reference
                        ]
                )
                (triggerReferencedTable definition)
        bodyDeps = triggerBodyDeps session catalog (triggerBody definition)
        inputs = Set.unions [referencedDeps, bodyDeps, whenDeps]
        whenDeps =
            Set.unions
                [ relationReadDeps session catalog key (readMode readFact) (readColumns readFact) (readOnly readFact)
                | readFact <- triggerWhenReads definition
                , key <- resolveRelationKeys session catalog (readSource readFact)
                ]
    case tableKeys of
        _ : _ : _ -> modify' ambiguousMutation
        -- SQLite resolves the ON relation before testing whether the
        -- trigger name already exists. A fallback key is not an owner.
        _
            | sessDefaultRelationSchema session == Just SQLiteMain
            , exactReleasedRelationStillVacant scan sid session catalog writtenOwner
                || sqliteExactRelationSlotHasIndex session catalog writtenOwner ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownTriggerBarrier
                            (Just "SQLite CREATE TRIGGER has a known missing owner")
                        )
                    )
            | triggerCreateMode definition == SkipNamedTrigger
            , unresolvedSqliteOwner session catalog tableKeys ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownTriggerBarrier (Just "unresolved SQLite trigger owner"))
                    )
            | sessDefaultRelationSchema session == Just SQLiteMain
            , triggerCreateMode definition == NewTrigger
            , [owner] <- tableKeys
            , isJust (lookupRelation catalog owner >>= relDefinition)
            , [key@(NamedTriggerKey (Name [_, _]))] <- triggerKeys
            , isJust (Map.lookup key (catalogTriggers catalog) >>= triggerDefinition) ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownTriggerBarrier
                            (Just "SQLite CREATE TRIGGER name is already occupied")
                        )
                    )
        _ -> do
            modify' $ \eval ->
                let eval0 = case triggerBody definition of
                        TriggerFunction name _ ->
                            -- Opaque function trigger bodies require a barrier.
                            addBarrier
                                ( ScopedBarrier
                                    GlobalScope
                                    UnsupportedTriggerBodyBarrier
                                    (Just ("trigger function " <> nameText name))
                                )
                                eval
                        _ -> eval
                 in addTouches
                        (concatMap (`triggerTouchKeys` listToMaybe tableKeys) triggerKeys)
                        (addDeps (tableDeps `Set.union` inputs) eval0)
            -- An owner write can retain the declaration even if the
            -- trigger never fires or has been removed before that write.
            for_ tableKeys $ \owner -> modify' (recordExternalInputs owner inputs)
            case triggerKeys of
                [] -> pure ()
                [triggerKey] -> installDefinedTrigger sid definition catalog tableKeys triggerKey
                _ -> modify' ambiguousMutation

installDefinedTrigger ::
    StatementId -> TriggerDef -> Catalog -> [RelationKey] -> TriggerKey -> State Eval ()
installDefinedTrigger sid definition catalog tableKeys triggerKey =
    modify' $ \current ->
        let existing = Map.lookup triggerKey (catalogTriggers (evalCatalog current))
            existingDeps =
                foldMap triggerOrigins existing
            ownerName = case triggerKey of
                NamedTriggerKey name -> name
                TableTriggerKey table _ -> relationKeyName table
            release = ownedReleaseDeps (evalSession current) catalog (OwnedTrigger triggerKey)
            current1 =
                addDeps
                    (Set.unions [existingDeps, release, objectSchemaDeps (evalSession current) catalog ownerName])
                    current
            catalog0 =
                maybe
                    (evalCatalog current1)
                    ( \oldKey ->
                        modifyRelation
                            oldKey
                            (\relation -> relation {relTriggers = Set.delete triggerKey (relTriggers relation)})
                            (evalCatalog current1)
                    )
                    (existing >>= triggerStateTable)
            newState =
                TriggerState
                    { triggerDefinition = Just sid
                    , triggerStateTable = listToMaybe tableKeys
                    , triggerStateTiming = triggerTiming definition
                    , triggerStateEvents = triggerEvents definition
                    , triggerStateWhenReads = triggerWhenReads definition
                    , triggerStateBody = triggerBody definition
                    , triggerRewrites = Set.empty
                    , triggerViewSourceReleases = Set.empty
                    , triggerRestoredBy = Nothing
                    , triggerStateOwnerColumnRefs = triggerOwnerColumnRefs definition
                    }
            catalog1 = catalog0 {catalogTriggers = Map.insert triggerKey newState (catalogTriggers catalog0)}
            catalog2 =
                foldl'
                    ( \cat' tableKey ->
                        modifyRelation
                            tableKey
                            (\relation -> relation {relTriggers = Set.insert triggerKey (relTriggers relation)})
                            cat'
                    )
                    catalog1
                    tableKeys
         in case (triggerCreateMode definition, existing) of
                (SkipNamedTrigger, Just _) -> current1
                (SkipTriggerOnSameTable, Just old)
                    | Just owner <- triggerStateTable old
                    , [owner] == tableKeys ->
                        current1
                    | otherwise ->
                        addBarrier
                            ( ScopedBarrier
                                GlobalScope
                                UnknownTriggerBarrier
                                (Just "IF NOT EXISTS trigger belongs to another table")
                            )
                            current1
                _ -> current1 {evalCatalog = catalog2}

-- | Install sequence state and dependencies for a sequence definition.
processDefineSequence :: StatementId -> SequenceDef -> State Eval ()
processDefineSequence sid definition =
    modify' $ \eval ->
        let session = evalSession eval
            catalog = evalCatalog eval
            ref = NameRef (sequenceName definition) (sequenceTemporary definition)
            key = sequenceFallbackKey session ref
            fallbacks = creationFallbacks session catalog ref
            existing = Map.lookup key (catalogSequences catalog)
            existingDeps =
                foldMap sequenceOrigins existing
            -- A skipped definition does not restart the sequence. Unbound
            -- calls can also create a placeholder, not proof of existence.
            slot = RelationKey (sequenceKeyTemp key) (sequenceKeyName key)
            occupant = relationSlotDeps session catalog slot
            (ownerResult, ownerDeps, ownerTouches) = resolveSequenceOwner session catalog key slot (sequenceOwner definition)
            makeState owner =
                SequenceState
                    { sequenceDefinition = Just sid
                    , sequenceOrigin = Just sid
                    , sequenceStateOwner = owner
                    , sequenceWrites = Set.empty
                    , sequenceNonTxWrites = Set.empty
                    , sequenceRestoredBy = Nothing
                    , sequenceStateTransactional = sequenceTransactional definition
                    }
            replacementGeneration
                | sequenceOrReplace definition = existing >>= sequenceDefinition
                | otherwise = Nothing
            replacementReleases =
                foldMap
                    (\gen -> Map.findWithDefault Set.empty (key, gen) (catalogSequenceDefaultReleases catalog))
                    replacementGeneration
            replacementOwners = foldMap (duckDBSequenceDefaultOwners session catalog key) replacementGeneration
            install
                | Just barrier <- duckDBReadOnlyCatalogBarrier eval (sequenceKeyTemp key) = addBarrier barrier
                | creationCollision SequenceObject session catalog ref (sequenceIfNotExists definition) =
                    ambiguousMutation
                | sequenceIfNotExists definition
                , isJust (existing >>= sequenceDefinition) || not (Set.null occupant) =
                    addDeps occupant
                | Left ownerFailure <- ownerResult = ownerFailure
                | Right resolvedOwner <- ownerResult =
                    let installValid
                            | not (null replacementOwners) =
                                addBarrier
                                    ( ScopedBarrier
                                        (ObjectScope (ObjectSequence ref))
                                        UnknownDDLBarrier
                                        (Just "DuckDB cannot replace a sequence with a bound column default")
                                    )
                                    . addDeps (foldMap (relationDefinitionDeps catalog) replacementOwners)
                            | sessSequenceTables session
                            , not (sequenceOrReplace definition)
                            , isJust (existing >>= sequenceDefinition) =
                                addBarrier
                                    ( ScopedBarrier
                                        GlobalScope
                                        UnknownDDLBarrier
                                        (Just "MariaDB CREATE SEQUENCE name is already occupied")
                                    )
                            | Just DuckDBMain <- sessDefaultRelationSchema session
                            , not (sequenceOrReplace definition)
                            , isJust (existing >>= sequenceDefinition)
                            , Map.notMember key (catalogSequenceFallbacks catalog) =
                                addBarrier
                                    (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "DuckDB CREATE SEQUENCE name is already occupied"))
                            | otherwise = protectSequenceSlot slot . modifyCatalog (remember (makeState resolvedOwner))
                     in installValid
            remember state cat =
                cat
                    { catalogSequences = Map.insert key state (catalogSequences cat)
                    , catalogSequenceDefaultReleases = case replacementGeneration of
                        Just gen -> Map.delete (key, gen) (catalogSequenceDefaultReleases cat)
                        Nothing -> catalogSequenceDefaultReleases cat
                    , catalogSequenceFallbacks =
                        if Set.null fallbacks
                            then catalogSequenceFallbacks cat
                            else Map.insert key fallbacks (catalogSequenceFallbacks cat)
                    }
            -- Avoid passing the updated eval twice into ownerFailure.
            base =
                eval
                    & addTouches (sequenceTouchKeys key ++ ownerTouches)
                    & addDeps
                        ( Set.unions
                            [ existingDeps
                            , replacementReleases
                            , objectSchemaDeps session catalog (sequenceKeyName key)
                            , fallbackSchemaDeps catalog fallbacks
                            , ownedReleaseDeps session catalog (OwnedSequence key)
                            , ownerDeps
                            ]
                        )
         in install base

resolveSequenceOwner ::
    SessionState ->
    Catalog ->
    SequenceKey ->
    RelationKey ->
    SequenceOwner ->
    (Either (Eval -> Eval) (Maybe (RelationKey, Ident)), Set StatementId, [BarrierKey])
resolveSequenceOwner _ _ _ _ SequenceOwnerNone = (Right Nothing, Set.empty, [])
resolveSequenceOwner _ _ _ _ SequenceOwnerUnknown =
    ( Left
        (addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "unknown sequence OWNED BY target")))
    , Set.empty
    , []
    )
resolveSequenceOwner session catalog seqKey slot (SequenceOwnerColumn ownerRef ownerCol)
    | sessDefaultRelationSchema session /= Just PostgreSQLPublic =
        ( Left
            ( addBarrier
                ( ScopedBarrier
                    GlobalScope
                    UnknownDDLBarrier
                    (Just "sequence OWNED BY is only modeled for PostgreSQL")
                )
            )
        , Set.empty
        , []
        )
    | otherwise = case resolveRelationKeys session catalog ownerRef of
        [] ->
            ( Left
                (addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "unresolved sequence OWNED BY table")))
            , createReleaseDeps catalog (relationFallbackKey session ownerRef)
            , relationTouchKeys (relationFallbackKey session ownerRef)
            )
        _ : _ : _ ->
            ( Left (\ev -> ambiguousMutation (addDeps (evalPriorCatalogChanges ev) ev))
            , Set.empty
            , []
            )
        [ownerKey] ->
            let deps =
                    relationReadDeps session catalog ownerKey ReadSchema [ownerCol] False
                        `Set.union` relationTargetDeps session catalog ownerKey ownerRef
                touches = relationTouchKeys ownerKey
                fence reason = (Left (addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just reason))), deps, touches)
             in case lookupRelation catalog ownerKey of
                    Nothing ->
                        ( Left
                            (addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "unresolved sequence OWNED BY table")))
                        , deps `Set.union` createReleaseDeps catalog ownerKey
                        , touches
                        )
                    Just ownerRel
                        | isNothing (relDefinition ownerRel) ->
                            fence "unresolved sequence OWNED BY table"
                        | not (Set.null (relCreationFallbacks ownerRel)) ->
                            (Left ambiguousMutation, deps, touches)
                        | relKind ownerRel == MaterializedViewRelation ->
                            fence "sequence OWNED BY target is a materialized view"
                        | sequenceKeyTemp seqKey /= relationKeyTemp ownerKey
                            || classNamespace slot /= classNamespace ownerKey ->
                            fence "sequence OWNED BY table is in a different schema"
                        -- A partial column inventory cannot prove that a missing name
                        -- is invalid, but neither can it establish an ownership edge.
                        | not (hasDeclaredColumn ownerRel ownerCol) ->
                            fence "unresolved sequence OWNED BY column"
                        | otherwise ->
                            (Right (Just (ownerKey, ownerCol)), deps, touches)

-- A MariaDB table and a sequence cannot both own this exact slot.
-- IF NOT EXISTS has already skipped the install. A remaining collision
-- is either a duplicate error or a cross-kind OR REPLACE, whose implicit
-- removal of the previous object is not modeled by either definition.
protectSequenceSlot :: RelationKey -> Eval -> Eval
protectSequenceSlot key@(RelationKey temporary name) eval
    | sessSequenceTables (evalSession eval)
    , Just _ <- lookupRelation catalog key >>= relDefinition
    , Just _ <- Map.lookup (SequenceKey temporary name) (catalogSequences catalog) >>= sequenceDefinition =
        addBarrier
            (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "MariaDB table/sequence replacement"))
            eval
    | otherwise = eval
    where
        catalog = evalCatalog eval

resolveTypeOrDomainDeps ::
    SessionState -> Catalog -> [Name] -> (Set StatementId, Set Name, Set Name)
resolveTypeOrDomainDeps session catalog names =
    (Set.union released (typeDomainDeps session catalog types domains), types, domains)
    where
        matched resolve present =
            [ (name, key)
            | name <- names
            , key <- resolve session catalog name
            , present key
            ]
        matchedTypes =
            matched
                resolveTypeKeys
                (\key -> Map.member key (catalogTypes catalog) || isJust (postgresRowOwner session catalog key))
        matchedDomains = matched resolveDomainKeys (\key -> Map.member key (catalogDomains catalog))
        types = Set.fromList (map snd matchedTypes)
        domains = Set.fromList (map snd matchedDomains)
        released = foldMap (uncurry (typeShadowDeps session catalog)) (matchedTypes ++ matchedDomains)

{- | Exactly one bound storage type can prove an observable difference
between comparison peers. Merely reading possible types proves nothing.
-}
boundTypeHasResultPeers :: Catalog -> Set Name -> Bool
boundTypeHasResultPeers catalog candidates =
    case Set.toList candidates of
        [bound] -> maybe False typeStatePeerValues (Map.lookup bound (catalogTypes catalog))
        _ -> False

-- | Install a type definition into the catalog with dependency and touch tracking.
processDefineType :: StatementId -> TypeDef -> State Eval ()
processDefineType sid definition = do
    unless (null (typeSources definition)) $
        modify' (\eval -> foldl' processRead eval (typeSources definition))
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        name = qualifyTypeName session (typeName definition) (typeTemporary definition)
        existing = Map.lookup name (catalogTypes catalog)
        fallbacks = creationFallbacks session catalog (NameRef (typeName definition) (typeTemporary definition))
        (refDeps, depTypes, depDomains) =
            resolveTypeOrDomainDeps session catalog (typeReferencedTypes definition)
        peerValues
            -- An untracked IF NOT EXISTS name can still be a built-in.
            | typeIfNotExists definition = False
            | otherwise = case typePeerSource definition of
                Just BuiltinAliasPeers -> True
                Just BoundAliasPeers -> boundTypeHasResultPeers catalog depTypes
                _ -> False
        creationRejection
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , Just old <- existing
            , isJust (typeStateDef old)
            , Set.null (typeStateFallbacks old) =
                case typeOrReplace definition of
                    False -> Just "DuckDB CREATE TYPE name is already occupied"
                    True
                        | duckDBHasProvenTypeDependents name catalog ->
                            Just "DuckDB CREATE OR REPLACE TYPE has a bound dependent"
                    _ -> Nothing
            | otherwise = Nothing
        depTouches =
            concatMap typeTouchKeys (Set.toList depTypes)
                ++ concatMap domainTouchKeys (Set.toList depDomains)
        deps =
            maybe Set.empty typeStateDeps existing
                `Set.union` typeNameDeps session catalog name
                `Set.union` fallbackSchemaDeps catalog fallbacks
                `Set.union` refDeps
                `Set.union` objectSchemaDeps session catalog name
    modify' $ \eval ->
        let incoming =
                if creationCollision TypeObject session catalog (NameRef name False) False
                    then ambiguousMutation eval
                    else eval
            eval1 = addTouches (typeTouchKeys name ++ depTouches) (addDeps deps incoming)
         in case duckDBReadOnlyCatalogBarrier eval (duckDBTemporaryTypeKey name) of
                Just barrier -> addBarrier barrier eval1
                Nothing
                    | typeIfNotExists definition && isJust existing -> eval1
                    | Just detail <- creationRejection ->
                        addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail)) eval1
                    | otherwise ->
                        modifyCatalog
                            ( #catalogTypes
                                %~ Map.insert
                                    name
                                    (TypeState (Just sid) Set.empty Nothing depTypes depDomains fallbacks peerValues Set.empty)
                            )
                            eval1

-- | Install a domain definition into the catalog with base-type and dependency tracking.
processDefineDomain :: StatementId -> DomainDef -> State Eval ()
processDefineDomain sid definition =
    modify' $ \eval ->
        let session = evalSession eval
            catalog = evalCatalog eval
            name = qualifyObjectName session (domainName definition)
            existing = Map.lookup name (catalogDomains catalog)
            fallbacks = creationFallbacks session catalog (NameRef (domainName definition) False)
            (refDeps, depTypes, depDomains) =
                resolveTypeOrDomainDeps
                    session
                    catalog
                    (domainBaseType definition : domainReferencedTypes definition)
            depTouches =
                concatMap typeTouchKeys (Set.toList depTypes)
                    ++ concatMap domainTouchKeys (Set.toList depDomains)
            deps =
                maybe Set.empty domainStateDeps existing
                    `Set.union` typeNameDeps session catalog name
                    `Set.union` fallbackSchemaDeps catalog fallbacks
                    `Set.union` refDeps
                    `Set.union` objectSchemaDeps session catalog name
         in ( if creationCollision TypeObject session catalog (NameRef name False) False
                then ambiguousMutation eval
                else eval
            )
                & addDeps deps
                & addTouches (domainTouchKeys name ++ depTouches)
                & modifyCatalog
                    ( #catalogDomains
                        %~ Map.insert name (DomainState (Just sid) Set.empty Nothing depTypes depDomains fallbacks Set.empty)
                    )

-- | Install an extended statistics object attached to its target relation.
processDefineStatistics :: StatementId -> StatisticsDef -> State Eval ()
processDefineStatistics sid definition = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        name = qualifyObjectName session (statsName definition)
        existing = Map.lookup name (catalogStatistics catalog)
        tableKeys = resolveRelationKeys session catalog (statsTable definition)
    case tableKeys of
        _ : _ : _ -> modify' ambiguousMutation
        _ -> do
            let tableDeps =
                    Set.unions
                        [ relationReadDeps session catalog tableKey ReadSchema (statsColumns definition) False
                        | tableKey <- tableKeys
                        ]
                existingDeps = maybe Set.empty statsStateDeps existing
                deps = tableDeps `Set.union` existingDeps `Set.union` objectSchemaDeps session catalog name
                touches = statsTouchKeys name (listToMaybe tableKeys)
            modify' (addTouches touches . addDeps deps)
            unless (statsIfNotExists definition && isJust existing) $
                for_
                    (listToMaybe tableKeys)
                    (modify' . modifyCatalog . installStatisticsCatalog sid definition name existing)

installStatisticsCatalog ::
    StatementId ->
    StatisticsDef ->
    Name ->
    Maybe StatisticsState ->
    RelationKey ->
    Catalog ->
    Catalog
installStatisticsCatalog sid definition name existing tableKey catalog =
    let detached =
            maybe
                catalog
                (\old -> modifyRelation (statsStateTable old) (updateStats Set.delete) catalog)
                existing
        newState = StatisticsState (Just sid) tableKey (statsColumns definition) Set.empty Nothing
     in modifyRelation
            tableKey
            (updateStats Set.insert)
            (detached & #catalogStatistics %~ Map.insert name newState)
    where
        updateStats f rel = rel {relStatistics = f name (relStatistics rel)}

-- Retain table-local alternatives and the ordinary expression
-- path. A candidate is a catalog key, not a new input spelling.
tableTypeAlternatives :: SessionState -> Catalog -> TypeRefOp -> [Name]
tableTypeAlternatives session catalog op
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , Just owner <- typeRefOwner op =
        concatMap
            (\key -> tableTypePath session catalog key (typeRefName op))
            (resolveRelationKeys session catalog owner)
    | otherwise = []

-- | Record dependencies and attach type\/domain usages from a column or expression.
processReadType :: StatementId -> TypeRefOp -> State Eval ()
processReadType sid op =
    modify' $ \eval ->
        let session = evalSession eval
            catalog = evalCatalog eval
            alternatives = tableTypeAlternatives session catalog op
            (deps, direct, matchedDomains) =
                resolveTypeOrDomainDeps session catalog [typeRefName op]
            local = Set.fromList (filter (`Map.member` catalogTypes catalog) alternatives)
            matchedTypes = Set.union direct local
            exposed =
                foldMap (typeNameDeps session catalog) alternatives
                    `Set.union` typeDomainDeps session catalog local Set.empty
            touches =
                concatMap typeTouchKeys (Set.toList matchedTypes)
                    ++ concatMap domainTouchKeys (Set.toList matchedDomains)
            -- An external DuckDB type can exist in a mounted namespace
            -- even when this script has no matching in-memory definition.
            -- Observe the qualifier, not a type definition or ownership.
            unresolved = case (sessDefaultRelationSchema session, nameParts (typeRefName op)) of
                (Just DuckDBMain, qualifier : _ : _) -> addTouch (SchemaBarrierKey (Name [qualifier])) eval
                _ -> eval
         in if Set.null matchedTypes && Set.null matchedDomains
                then unresolved
                else
                    eval
                        & addDeps (Set.union deps exposed)
                        & addTouches touches
                        & modifyCatalog (attachTypeRefOwner sid session op matchedTypes matchedDomains)

attachTypeRefOwner ::
    StatementId -> SessionState -> TypeRefOp -> Set Name -> Set Name -> Catalog -> Catalog
attachTypeRefOwner sid session op matchedTypes matchedDomains catalog0 =
    case typeRefOwner op of
        Nothing -> catalog0
        Just ownerRef ->
            foldl' attachOwner catalog0 (resolveRelationKeys session catalog0 ownerRef)
    where
        attachOwner cat key
            | typeRefIncludeInherited op
            , Just PostgreSQLPublic <- sessDefaultRelationSchema session =
                let inherited =
                        Set.delete key (reachableRelations (childrenOf session catalog0) [key])
                    remember rel = rel {relPossibleTypes = Set.union candidates (relPossibleTypes rel)}
                    candidates = Set.union matchedTypes matchedDomains
                 in Set.foldl' (\c child -> modifyRelation child remember c) owned inherited
            | otherwise = owned
            where
                owned = modifyRelation key attach cat

        -- Reading all viable names does not make every one a column
        -- owner. ADD COLUMN can also use a type without blocking DROP.
        attach rel
            | sessDefaultRelationSchema session == Just DuckDBMain
            , Nothing <- typeRefColumn op =
                rel
                    { relExpressionTypes = Set.insert (typeRefName op) (relExpressionTypes rel)
                    , relPossibleTypes = Set.union matchedTypes (relPossibleTypes rel)
                    }
            | sessDefaultRelationSchema session == Just DuckDBMain
            , Set.size matchedTypes > 1 || relDefinition rel /= Just sid =
                rel {relPossibleTypes = Set.union matchedTypes (relPossibleTypes rel)}
            | otherwise =
                let typed = attachToRelation op matchedTypes matchedDomains rel
                 in case (sessDefaultRelationSchema session, typeRefColumn op) of
                        (Just DuckDBMain, Just col)
                            | boundTypeHasResultPeers catalog0 matchedTypes ->
                                -- Freeze the fact on the bound column generation.
                                let old = Map.findWithDefault Set.empty col (relColumnStorageFeatures rel)
                                 in setColumnStorageFeatures col (SortPeersCanDifferInResult : Set.toList old) typed
                        _ -> typed

attachToRelation :: TypeRefOp -> Set Name -> Set Name -> RelationState -> RelationState
attachToRelation op matchedTypes matchedDomains rel =
    case typeRefColumn op of
        Just col ->
            rel
                { relColumnTypes = unionColumnMap matchedTypes col (relColumnTypes rel)
                , relColumnDomains = unionColumnMap matchedDomains col (relColumnDomains rel)
                }
        Nothing ->
            rel
                { relTableTypes = Set.union matchedTypes (relTableTypes rel)
                , relTableDomains = Set.union matchedDomains (relTableDomains rel)
                }
    where
        unionColumnMap values col existingMap
            | Set.null values = existingMap
            | otherwise = Map.insertWith Set.union col values existingMap

-- | Install a schema definition and depend on its previous state.
processDefineSchema :: StatementId -> SchemaDef -> State Eval ()
processDefineSchema sid definition =
    modify' $ \eval ->
        let catalog = evalCatalog eval
            session = evalSession eval
            name = canonicalSchemaName session (schemaName definition)
            existing = Map.lookup name (catalogSchemas catalog)
            duckDB = sessDefaultRelationSchema session == Just DuckDBMain
            internalMain =
                name == Name [Ident "main"]
                    || elem name [Name [Ident "memory", Ident "main"], Name [Ident "temp", Ident "main"]]
            occupied = internalMain || isJust (existing >>= definitionStatement)
            creationError detail = addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail))
            existingDeps =
                foldMap definitionStateDeps existing
            installSchema
                | Just barrier <- duckDBReadOnlyCatalogBarrier eval (duckDBTemporarySchemaKey name) =
                    addBarrier barrier
                | duckDB
                , schemaIfNotExists definition
                , occupied =
                    id
                | duckDB
                , not (schemaOrReplace definition)
                , occupied =
                    creationError "DuckDB CREATE SCHEMA name is already occupied"
                | duckDB
                , schemaOrReplace definition
                , internalMain || duckDBSchemaHasKnownMembers catalog name (schemaContents catalog name) =
                    creationError "DuckDB CREATE OR REPLACE SCHEMA cannot drop its existing schema"
                | isJust existing = id
                | otherwise =
                    modifyCatalog
                        (#catalogSchemas %~ Map.insert name (DefinitionState (Just sid) Nothing))
         in case possibleDuckSchemaChange sid (schemaName definition) eval of
                Just possible -> possible
                Nothing ->
                    eval
                        & addTouches (schemaTouchKeys name)
                        & addDeps
                            ( Set.unions
                                [ existingDeps
                                , schemaPrefixDeps catalog name
                                , ownedReleaseDeps (evalSession eval) catalog (OwnedSchema name)
                                ]
                            )
                        & installSchema
