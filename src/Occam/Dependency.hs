-- | Dependency graph analysis for SQL statements.
module Occam.Dependency (
    DependencyGraph (..),
    DependentKind (..),
    LiveDependent (..),
    RemovalKind (..),
    RemovalInfo (..),
    TxForbiddenHit (..),
    InvalidConcurrentRefreshReason (..),
    InvalidConcurrentRefresh (..),
    DroppedObjectRef (..),
    LintDetails (..),
    emptyLintDetails,
    emptyGraph,
    buildGraph,
    buildRelaxedGraph,
    buildRelaxedGraphWithTargets,
    relaxableGlobalBarrier,
    analyzeStatements,
    analyzeStatementsWithBarriers,
    analyzeStatementsWithWitnesses,
    captureRelaxedWitnesses,
    DependencyWitness (..),
    analyzeStatementsForLint,
    analyzeStatementsForLintDetailed,
    BreakingAlter (..),
    breakingAlterChange,
    cascadeWrites,
    planMySQLAlterColumns,
) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, unless, (>=>))
import Control.Monad.Trans.State.Strict (State, execState, modify', state)
import Data.IntMap.Lazy (IntMap)
import Data.IntMap.Lazy qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (
    AlterChange (..),
    AlterColumnStep (..),
    AlterTable (..),
    ColumnAddition (..),
    ColumnAlteration (..),
    ColumnDef (columnName, columnValueInputs),
    ColumnDrop (..),
    ColumnNullabilityChange (SetColumnNotNull, SetSqliteNotNull),
    ColumnPosition (ColumnAfter),
    ConflictAction (ConflictExplicitRollback),
    Constraint (ForeignKeyConstraint),
    DataWrite (dataWriteColumns, dataWriteKind, dataWriteOnly, dataWriteReads, dataWriteTarget),
    DropObject (DropDomain, DropIndex, DropRelation, DropSchema, DropSequence, DropType),
    DropOp (dropIfExists, dropObjects),
    ForeignKey (..),
    Ident (..),
    IndexDef (indexColumns, indexTable),
    MaterializedViewPopulation (ViewUnpopulated),
    Name (..),
    NameRef (..),
    PartitionLink (linkChild, linkIfExists, linkParent),
    ReadFact (ReadFact, readColumns, readSource),
    ReadMode (ReadData, ReadSchema),
    RefreshOp (refreshConcurrently, refreshPopulation, refreshTarget),
    RelationKind (MaterializedViewRelation, TableRelation, ViewRelation),
    RenameOp (..),
    RenameSourceRequirement (RenameSourceIfExists),
    SourceColumn (sourceColumnName, sourceColumnRelation),
    SqliteErrorPolicy (SqliteRollback),
    SqliteRowLayout (SqliteRowidTable),
    SqliteTableStorage (sqliteStorageRowLayout),
    StatisticsDef (statsColumns, statsTable),
    TableDef (
        tableConstraints,
        tableInheritParents,
        tableLike,
        tableName,
        tablePartitionParent,
        tableSources,
        tableTemporary
    ),
    TableLike (likeSource),
    TruncateBehavior (TruncateCascade, TruncateRestrict),
    UpdateScope (UpdateSqliteErrorRows, UpdateSqliteIgnoreRows, UpdateSqliteReplaceRows),
    ViewDef (viewSources),
    WriteKind (DeleteWrite, InsertWrite, TruncateWrite, UpdateWrite),
    foreignKeyChildColumns,
    foreignKeyParentColumns,
    lowerIdent,
 )
import Occam.Core.Schema qualified as Schema
import Occam.Core.Semantics (
    AlterColumnPhasePolicy (AlterColumnPhasesNone),
    BarrierReason (..),
    BarrierScope (..),
    CatalogOp (..),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    RuleAction (..),
    RuleMutation (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    SessionInit,
    SqliteHeaderDatabase (..),
    SqliteHeaderField,
    StatementResult (..),
    TriggerDef (triggerRef, triggerTable),
    TxEffect (TxCommit),
    emptySemanticFacts,
    possibleSqliteRollbackBarrier,
    postgresHistoryColumns,
    routineEffectsBarrier,
 )
import Occam.Core.Types (Statement (..), StatementId (..))
import Occam.Dependency.Alter (
    DropConstraintEffects (dceDependentConstraints),
    MySQLAlterPlan (..),
    PlannedMariaDBAlter (..),
    applyPlannedAlterChanges,
    dropConstraintEffects,
    planMySQLFamilyAlter,
    processAlterDomain,
    processAlterStatistics,
    processAlterTable,
    processAlterType,
    processAttachInherit,
    processAttachPartition,
    processDetachInherit,
    processDetachPartition,
    setPlannedColumnOrder,
 )
import Occam.Dependency.Barrier (
    addDeclaredBarrier,
    barrierKeysForScope,
    lastBarrierDeps,
    possibleCatalogQualifier,
    preserveCatalogWriteAccess,
    touchersForBarrier,
 )
import Occam.Dependency.Define (
    definedIndexKeys,
    definedTableKey,
    processDefineDomain,
    processDefineIndex,
    processDefineSchema,
    processDefineSequence,
    processDefineStatistics,
    processDefineTable,
    processDefineTrigger,
    processDefineType,
    processDefineView,
    processReadType,
    scopeTrigger,
 )
import Occam.Dependency.Drop (processDrop)
import Occam.Dependency.DuckMacro (defineMacro, dropMacro)
import Occam.Dependency.Enforcement (
    allForeignKeys,
    foreignKeyParentKeys,
    lookupForeignKey,
    referencedParentColumns,
 )
import Occam.Dependency.Query (
    childrenOf,
    constraintColumnsOf,
    duckCatalogAliasDeps,
    duckDBSequenceDefaultOwners,
    fieldReadDeps,
    missingConcurrentRefreshIndex,
    partitionChildrenOf,
    reachableRelations,
    relationIndexDeps,
    schemaAttachmentDeps,
    sqliteHeaderDeps,
    sqlitePhysicalKeyColumns,
    sqliteTriggerValidationSources,
    storedViewSourceKeys,
 )
import Occam.Dependency.Rename (processPgSequenceRename, processRename, relationRenameDestination)
import Occam.Dependency.Resolve (
    canonicalSchemaName,
    postgresDomainTarget,
    qualifyRelationDefinitionName,
    resolveDomainKeys,
    resolvePermanentRelationKeys,
    resolvePostgresRelationAtDefinition,
    resolveRelationKeys,
    resolveSequenceKeys,
    resolveTypeKeys,
    unambiguousExternalRelation,
 )
import Occam.Dependency.Resolve qualified as Resolve
import Occam.Dependency.Schema (SchemaContents (..), schemaContents)
import Occam.Dependency.Session (applySessionEffects, ignoresSqliteForeignKeys)
import Occam.Dependency.State (
    BarrierKey (..),
    Catalog (..),
    ColumnShape (UnorderedColumns),
    ConstraintState (constraintStateTable),
    DefaultSequenceBinding (EarlyPgSequenceOrigin),
    DefinitionState (..),
    DependencyWitness (..),
    DomainState (..),
    Eval (..),
    IndexKey (..),
    IndexState (..),
    RelationKey (..),
    RelationNameEvent (DropOnly),
    RelationState (..),
    RemovalInfo (..),
    RemovalKind (..),
    RuleEffect (..),
    RuleRead (..),
    RuleRoute (..),
    ScanState (..),
    SequenceKey (..),
    SequenceState (sequenceDefinition, sequenceOrigin),
    SessionState (..),
    TriggerKey (..),
    TxFrame (frameExplicit),
    TypeState (..),
    WitnessCapture (..),
    addBarrier,
    addDeps,
    addTouch,
    addWitnessedDeps,
    captureWitnesses,
    clearAllRemovedObjects,
    clearRelationObjects,
    clearRemovedForKeys,
    declaredShape,
    emptyCatalog,
    evalToState,
    hasDeclaredColumn,
    initialEval,
    initialScanState,
    insertRelation,
    isTableCounter,
    lookupRelation,
    modifyRelation,
    nameLast,
    newRelation,
    recordExternalInputs,
    recordRelationNameEvent,
    recordWriteInputs,
    relColumns,
    rememberInputs,
    ruleBindings,
    sessionFromInit,
    transactionActive,
    transactionOpener,
 )
import Occam.Dependency.State.Catalog (expireStorageProofs)
import Occam.Dependency.State.DuckStoredHistory (advanceDuckStoredHistory)
import Occam.Dependency.State.EventHistory (eventBodies, eventInputs, recordEvent)
import Occam.Dependency.Transaction (
    applyTxEffects,
    ensureFrame,
    ensureFrameForOps,
    finishStatement,
    preserveDeferredChecks,
    preserveSetConstraints,
    preserveTransactionBoundaries,
    setConstraintsMayAbort,
    settleAutocommit,
 )
import Occam.Dependency.Write (
    mayAllocateMySQLLastInsertId,
    processColumnDefaults,
    processDataWrite,
    processHistoryPurge,
    processMacroCall,
    processMariaSequenceUse,
    processPossiblePgAdvance,
    processRead,
    processRefresh,
    processSequenceWrite,
    registerInsertRoute,
 )
import Occam.Facts (StatementFacts (..), StatementUnit (..))

-- | Directed acyclic dependency graph across SQL statements.
data DependencyGraph = DependencyGraph
    { graphStmts :: !(Set StatementId)
    , graphFacts :: !(Map StatementId SemanticFacts)
    , graphEdges :: !(Map StatementId (Set StatementId))
    , graphFastEdges :: !(IntMap IntSet)
    , graphHasGlobalBarrier :: !Bool
    , graphBarrierActions :: !Int
    , graphBarrierStatements :: !Int
    , graphBarrierEdges :: !Int
    , graphEdgeCount :: !Int
    }
    deriving (Eq, Show)

-- | Empty dependency graph.
emptyGraph :: DependencyGraph
emptyGraph =
    DependencyGraph
        { graphStmts = Set.empty
        , graphFacts = Map.empty
        , graphEdges = Map.empty
        , graphFastEdges = IntMap.empty
        , graphHasGlobalBarrier = False
        , graphBarrierActions = 0
        , graphBarrierStatements = 0
        , graphBarrierEdges = 0
        , graphEdgeCount = 0
        }

extractFacts :: StatementUnit -> SemanticFacts
extractFacts unit =
    maybe
        emptySemanticFacts
            { factReadsSessionConfig = True
            , factBarriers =
                [ ScopedBarrier
                    GlobalScope
                    (if isJust (unitParseError unit) then SyntaxErrorBarrier else UnknownStatementBarrier)
                    Nothing
                ]
            }
        factSemantics
        (unitFacts unit)

{- | Build the conservative static graph from statement units in script
order. Pass the initial session from the same parse. Edges point from
dependent statements to their prerequisites; barriers can retain more
than execution requires. This does not run SQL or an oracle.
-}
analyzeStatements :: SessionInit -> [StatementUnit] -> DependencyGraph
analyzeStatements initialSession = buildGraph initialSession . statementFacts

{- | Analyze the same graph, with the barrier actions emitted by each
statement (including dynamic barriers from triggers, views, and cascades).
The optional diagnostics do not attribute individual edges to reasons.
-}
analyzeStatementsWithBarriers ::
    SessionInit -> [StatementUnit] -> (DependencyGraph, Map StatementId [ScopedBarrier])
analyzeStatementsWithBarriers initialSession units =
    let (graph, details) = buildGraphWithDetails StrictPolicy CaptureBarriers initialSession (statementFacts units)
     in (graph, detailedBarriers details)

{- | Replay the same strict graph, collecting distinct observed contributions
for requested edges only. A missing contribution does not remove an edge.
-}
analyzeStatementsWithWitnesses ::
    SessionInit ->
    [StatementUnit] ->
    Map StatementId (Set StatementId) ->
    (DependencyGraph, Map StatementId (Map StatementId [DependencyWitness]))
analyzeStatementsWithWitnesses initialSession units requests =
    let (graph, details) =
            buildGraphWithDetails StrictPolicy (CaptureWitnesses requests) initialSession (statementFacts units)
     in (graph, detailedWitnesses details)

{- | Replay only the prefix needed to observe contributions to the requested
edges of an already built relaxed graph. No second graph is retained, and the
same scan must emit the graph's exact dependencies throughout this prefix.
-}
captureRelaxedWitnesses ::
    SessionInit ->
    DependencyGraph ->
    Map StatementId (Set StatementId) ->
    Either Text (Map StatementId (Map StatementId [DependencyWitness]))
captureRelaxedWitnesses initialSession graph requests =
    case Map.lookupMax nonemptyRequests of
        Nothing -> Right Map.empty
        Just (lastDependent, _) ->
            detailedWitnesses . snd
                <$> foldM
                    replay
                    (initialScanState initialSession, emptyDetails)
                    (takeWhile ((<= lastDependent) . fst) (Map.toAscList (graphFacts graph)))
    where
        nonemptyRequests = Map.filter (not . Set.null) requests
        replay (prior, details) input@(sid, _) =
            let (!next, deps, _, _, _, !captured) =
                    scanStatement RelaxedPolicy (CaptureWitnesses nonemptyRequests) prior details input
                expected = Map.findWithDefault Set.empty sid (graphEdges graph)
             in if deps == expected
                    then Right (next, captured)
                    else
                        Left "Observed edge contributions unavailable: replay does not agree with the selected slice graph."

-- | Kind of live catalog object referencing a target of @DROP@, @ALTER@, @RENAME@, or @TRUNCATE@.
data DependentKind
    = DepTable
    | DepView
    | DepMaterializedView
    | DepForeignKey
    | DepIndex
    | DepTrigger
    | DepPartition
    | DepInheritance
    | DepSequence
    | DepType
    | DepDomain
    | DepMacro
    deriving (Eq, Ord, Show)

-- | Live catalog object that references a relation, column, schema, sequence, type, or domain.
data LiveDependent = LiveDependent
    { depKind :: !DependentKind
    , depName :: !Name
    }
    deriving (Eq, Ord, Show)

-- | Statement that cannot execute inside an active transaction block.
data TxForbiddenHit = TxForbiddenHit
    { txForbiddenCommand :: !Text
    , txForbiddenOpener :: !(Maybe StatementId)
    }
    deriving (Eq, Show)

-- | Reason why a @REFRESH MATERIALIZED VIEW CONCURRENTLY@ statement fails at runtime.
data InvalidConcurrentRefreshReason
    = RefreshConcurrentlyWithNoData
    | RefreshConcurrentlyUnpopulated !(Maybe StatementId)
    | RefreshConcurrentlyMissingUniqueIndex
    deriving (Eq, Ord, Show)

-- | Invalid concurrent materialized view refresh detected during catalog replay.
data InvalidConcurrentRefresh = InvalidConcurrentRefresh
    { icrTarget :: !Name
    , icrReason :: !InvalidConcurrentRefreshReason
    }
    deriving (Eq, Ord, Show)

-- | Reference to a relation or column already dropped or renamed earlier in the replayed sequence.
data DroppedObjectRef = DroppedObjectRef
    { dorTarget :: !Name
    , dorColumn :: !(Maybe Ident)
    , dorRemoval :: !RemovalInfo
    }
    deriving (Eq, Ord, Show)

-- | Complete static lint diagnostics collected during a single dependency replay.
data LintDetails = LintDetails
    { lintImplicitCommits :: !(Map StatementId (Maybe StatementId))
    , lintLiveDependents :: !(Map StatementId [LiveDependent])
    , lintTxForbidden :: !(Map StatementId TxForbiddenHit)
    , lintIgnoredForeignKeyPragmas :: !(Map StatementId StatementId)
    , lintInvalidConcurrentRefreshes :: !(Map StatementId [InvalidConcurrentRefresh])
    , lintDroppedObjectRefs :: !(Map StatementId [DroppedObjectRef])
    , lintUnverifiedAlters :: !(Map StatementId Text)
    }
    deriving (Eq, Show)

-- | Empty 'LintDetails' with no recorded findings.
emptyLintDetails :: LintDetails
emptyLintDetails =
    LintDetails
        { lintImplicitCommits = Map.empty
        , lintLiveDependents = Map.empty
        , lintTxForbidden = Map.empty
        , lintIgnoredForeignKeyPragmas = Map.empty
        , lintInvalidConcurrentRefreshes = Map.empty
        , lintDroppedObjectRefs = Map.empty
        , lintUnverifiedAlters = Map.empty
        }

{- | Analyze the graph together with emitted barrier actions, DDL implicit
commits executed while a transaction or autocommit-off session is active, and
live catalog objects affected by @DROP@/@ALTER@/@RENAME@/@TRUNCATE@.
-}
analyzeStatementsForLint ::
    SessionInit ->
    [StatementUnit] ->
    ( DependencyGraph
    , Map StatementId [ScopedBarrier]
    , Map StatementId (Maybe StatementId)
    , Map StatementId [LiveDependent]
    )
analyzeStatementsForLint initialSession units =
    let (graph, barriers, details) = analyzeStatementsForLintDetailed initialSession units
     in ( graph
        , barriers
        , lintImplicitCommits details
        , lintLiveDependents details
        )

-- | Analyze the graph together with all static lint diagnostics collected in one replay.
analyzeStatementsForLintDetailed ::
    SessionInit ->
    [StatementUnit] ->
    (DependencyGraph, Map StatementId [ScopedBarrier], LintDetails)
analyzeStatementsForLintDetailed initialSession units =
    let (graph, details) = buildGraphWithDetails StrictPolicy CaptureLint initialSession (statementFacts units)
     in ( graph
        , detailedBarriers details
        , detailedLint details
        )

statementFacts :: [StatementUnit] -> [(StatementId, SemanticFacts)]
statementFacts units =
    [ (stmtId (unitStatement unit), extractFacts unit)
    | unit <- units
    ]

-- | Construct a dependency graph from extracted statement facts.
buildGraph :: SessionInit -> [(StatementId, SemanticFacts)] -> DependencyGraph
buildGraph initialSession stmtFacts = fst (buildGraphWithDetails StrictPolicy CaptureNone initialSession stmtFacts)

{- | Opaque blocks, unmodeled storage routes and execution modes can
change the outcome of other statements. Keep their replay chains in static slices.
-}
relaxableGlobalBarrier :: ScopedBarrier -> Bool
relaxableGlobalBarrier b =
    barrierScope b == GlobalScope
        && barrierReason b
            `notElem` [ MariaDBAnonymousBlockBarrier
                      , MySQLMergeTableBarrier
                      , SQLiteExecutionModeBarrier
                      , SQLiteSequenceAccessBarrier
                      , UnknownIndexBarrier
                      ]

-- | Relax global barriers for static slicing and oracle-gated proposals.
buildRelaxedGraph :: SessionInit -> [Statement] -> DependencyGraph -> DependencyGraph
buildRelaxedGraph initialSession statements graph =
    fst $
        buildGraphWithDetails
            RelaxedPolicy
            CaptureNone
            initialSession
            [ (stmtId stmt, facts)
            | stmt <- statements
            , Just facts <- [Map.lookup (stmtId stmt) (graphFacts graph)]
            ]

{- | Resolve direct targets at their statement's position in the same catalog
replay as the slice. Other graph users do not need to retain this index.
-}
buildRelaxedGraphWithTargets ::
    SessionInit -> DependencyGraph -> (DependencyGraph, Map StatementId (Set Name))
buildRelaxedGraphWithTargets initialSession graph =
    let (relaxed, details) =
            buildGraphWithDetails RelaxedPolicy CaptureTargets initialSession (Map.toAscList (graphFacts graph))
     in (relaxed, detailedTargets details)

-- Only name the operation's direct targets. A read, trigger or cascade can
-- touch a different object with the same basename in the very same statement.
qualifiedTargets :: SessionState -> Catalog -> [CatalogOp] -> Set Name
qualifiedTargets session catalog = Set.fromList . concatMap targets
    where
        scoped True name
            | Just schema <- sessTempSchema session
            , Just part <- nameLast name =
                Name [schema, part]
        scoped _ name = name
        relation (RelationKey temporary name) = scoped temporary name
        sequenceName (SequenceKey temporary name) = scoped temporary name
        relations = map relation . resolveRelationKeys session catalog
        sequences = map sequenceName . resolveSequenceKeys session catalog
        member owner part = Name (nameParts (relation owner) ++ [part])
        index (NamedIndexKey name) = name
        index (TableIndexKey owner part) = member owner part
        trigger (NamedTriggerKey name) = name
        trigger (TableTriggerKey owner part) = member owner part
        linkTargets link = relations (linkParent link) ++ relations (linkChild link)
        renamed keys dst placement =
            [ name
            | key@(RelationKey temporary old) <- keys
            , name <-
                [relation key, scoped temporary (relationRenameDestination session placement temporary old dst)]
            ]
        dropped = \case
            DropRelation ref _ -> relations ref
            DropIndex ref -> map index (Resolve.resolveIndexKeys session catalog ref)
            Schema.DropTrigger ref -> map trigger (Resolve.resolveTriggerKeys session catalog ref)
            DropSequence ref -> sequences ref
            DropType name -> resolveTypeKeys session catalog name
            DropDomain name -> resolveDomainKeys session catalog name
            Schema.DropStatistics name -> Resolve.resolveStatisticsKeys session catalog name
            DropSchema name -> [canonicalSchemaName session name]
            Schema.DropDatabase _ -> []
        targets = \case
            DefineTableOp td -> [relation (definedTableKey session td)]
            DefineViewOp vd ->
                [ relation
                    (Resolve.relationFallbackKey session (NameRef (Schema.viewName vd) (Schema.viewTemporary vd)))
                ]
            DefineIndexOp def ->
                let owners = resolveRelationKeys session catalog (indexTable def)
                 in map relation owners ++ map index (definedIndexKeys session catalog owners def)
            DefineTriggerOp def ->
                let tr = scopeTrigger session catalog def
                 in relations (triggerTable tr)
                        ++ map trigger (Resolve.resolveTriggerKeys session catalog (triggerRef tr))
            DefineSequenceOp sd ->
                [ sequenceName
                    (Resolve.sequenceFallbackKey session (NameRef (Schema.sequenceName sd) (Schema.sequenceTemporary sd)))
                ]
            DefineTypeOp td -> [Resolve.qualifyTypeName session (Schema.typeName td) (Schema.typeTemporary td)]
            DefineDomainOp dd -> [Resolve.qualifyObjectName session (Schema.domainName dd)]
            DefineStatisticsOp sd -> Resolve.qualifyObjectName session (Schema.statsName sd) : relations (statsTable sd)
            DefineSchemaOp sd -> [canonicalSchemaName session (Schema.schemaName sd)]
            DefineDuckMacroOp (Schema.DuckMacroRef _ ref) _ _ _ -> [relation (Resolve.relationFallbackKey session ref)]
            DropDuckMacroOp ref -> map relation (Resolve.resolveDuckMacroKeys session catalog ref)
            ChangeRuleOp ref _ _ -> relations ref
            ReadTableCounterOp ref -> relations ref
            MayAllocateMySQLLastInsertIdOp ref -> relations ref
            WriteDataOp dw -> relations (dataWriteTarget dw)
            PurgeMariaDBHistoryOp ref _ -> relations ref
            WriteSequenceOp sw -> sequences (Schema.sequenceWriteTarget sw)
            MayAdvancePgSequenceOp ref -> sequences ref
            AdvanceMariaSequenceOp ref -> sequences ref
            ReadMariaSequencePreviousOp ref -> sequences ref
            AlterTableOp alter -> relations (alterTableTarget alter)
            AlterTypeOp alter -> resolveTypeKeys session catalog (Schema.alterTypeTarget alter)
            AlterDomainOp alter -> resolveDomainKeys session catalog (Schema.alterDomainTarget alter)
            AlterStatisticsOp alter -> Resolve.resolveStatisticsKeys session catalog (Schema.alterStatsTarget alter)
            AttachPartitionOp link -> linkTargets link
            DetachPartitionOp link -> linkTargets link
            AttachInheritOp link -> linkTargets link
            DetachInheritOp link -> linkTargets link
            DropCatalogOp op -> concatMap dropped (dropObjects op)
            RenamePgSequenceOp ref dst -> concatMap (\old -> [old, Resolve.qualifyRenameName old dst]) (sequences ref)
            RenameOp _ (RenameRelation ref dst placement) -> renamed (resolveRelationKeys session catalog ref) dst placement
            RenameOp _ (RenamePermanentRelation ref dst placement) -> renamed (resolvePermanentRelationKeys session catalog ref) dst placement
            RenameOp _ (RenameColumnOp ref _ _ _) -> relations ref
            RefreshCatalogOp rf -> relations (refreshTarget rf)
            _ -> []

{- | Collect diagnostics during the same catalog scan that records
dependencies. Only the facts dump asks the scan to capture these writes.
-}
cascadeWrites :: SessionInit -> [StatementUnit] -> Map StatementId [DataWrite]
cascadeWrites initialSession units =
    detailedCascades
        (snd (foldl' capture (initialScanState initialSession, emptyDetails) (statementFacts units)))
    where
        -- Facts need the catalog, not a retained graph or per-statement
        -- IntSets. Keep only the scan state and emitted diagnostics.
        capture (prior, details) input =
            let (!next, _, _, _, _, !captured) = scanStatement StrictPolicy CaptureCascades prior details input
             in (next, captured)

data GraphPolicy = StrictPolicy | RelaxedPolicy
    deriving (Eq)

data CaptureMode
    = CaptureNone
    | CaptureTargets
    | CaptureCascades
    | CaptureBarriers
    | CaptureLint
    | CaptureWitnesses !(Map StatementId (Set StatementId))
    deriving (Eq)

data CapturedDetails = CapturedDetails
    { detailedCascades :: !(Map StatementId [DataWrite])
    , detailedBarriers :: !(Map StatementId [ScopedBarrier])
    , detailedLint :: !LintDetails
    , detailedWitnesses :: !(Map StatementId (Map StatementId [DependencyWitness]))
    , detailedTargets :: !(Map StatementId (Set Name))
    }

emptyDetails :: CapturedDetails
emptyDetails = CapturedDetails Map.empty Map.empty emptyLintDetails Map.empty Map.empty

buildGraphWithDetails ::
    GraphPolicy ->
    CaptureMode ->
    SessionInit ->
    [(StatementId, SemanticFacts)] ->
    (DependencyGraph, CapturedDetails)
buildGraphWithDetails policy capture initialSession stmtFacts =
    let (finalState, fastEdges, barrierEdgeCount, barrierStmtCount, barrierActionCount, details) =
            foldl'
                (step policy capture)
                (initialScanState initialSession, IntMap.empty, 0, 0, 0, emptyDetails)
                stmtFacts
        !edgeCount = sum (map IntSet.size (IntMap.elems fastEdges))
        -- Derive public Map/Set views on demand
        edges =
            Map.fromDistinctAscList
                [ (StatementId sid, Set.fromDistinctAscList (map StatementId (IntSet.toAscList preds)))
                | (sid, preds) <- IntMap.toAscList fastEdges
                ]
     in ( DependencyGraph
            { graphStmts = Set.fromList (map fst stmtFacts)
            , graphFacts = Map.fromList stmtFacts
            , graphEdges = edges
            , graphFastEdges = fastEdges
            , graphHasGlobalBarrier = Map.member GlobalBarrierKey (scanLastBarriers finalState)
            , graphBarrierActions = barrierActionCount
            , graphBarrierStatements = barrierStmtCount
            , graphBarrierEdges = barrierEdgeCount
            , graphEdgeCount = edgeCount
            }
        , details
        )

step ::
    GraphPolicy ->
    CaptureMode ->
    (ScanState, IntMap IntSet, Int, Int, Int, CapturedDetails) ->
    (StatementId, SemanticFacts) ->
    (ScanState, IntMap IntSet, Int, Int, Int, CapturedDetails)
step policy capture (priorState, edges, barrierEdgeCount, barrierStmtCount, barrierActionCount, details) input@(sid, _) =
    let (state8, deps, newBarrierEdges, hasBarrier, barrierActions, details') = scanStatement policy capture priorState details input
        !fastDeps = IntSet.fromDistinctAscList (map unStatementId (Set.toAscList deps))
        edges' = IntMap.insert (unStatementId sid) fastDeps edges
     in ( state8
        , edges'
        , barrierEdgeCount + newBarrierEdges
        , barrierStmtCount + if hasBarrier then 1 else 0
        , barrierActionCount + barrierActions
        , details'
        )

scanStatement ::
    GraphPolicy ->
    CaptureMode ->
    ScanState ->
    CapturedDetails ->
    (StatementId, SemanticFacts) ->
    (ScanState, Set StatementId, Int, Bool, Int, CapturedDetails)
scanStatement policy capture priorState details (sid, facts) =
    let
        (state1, _) = ensureFrame priorState
        (state2, preTxDeps) = applyTxEffects sid (factPreTx facts) state1
        state3 = ensureFrameForOps state2
        eval0
            | capture == CaptureCascades = (initialEval sid state3) {evalCapturedCascades = Just []}
            | CaptureWitnesses requests <- capture
            , Just targets <- Map.lookup sid requests =
                (initialEval sid state3) {evalWitnessCapture = Just (WitnessCapture targets Map.empty)}
            | otherwise = initialEval sid state3
        (effectiveOps, resolvedAttachedMeta) =
            resolveAttachedMetadataOps (scanSession state3) (factOps facts)
        effectiveBarriers
            | resolvedAttachedMeta = filter (not . isFallbackSessionBarrier) (factBarriers facts)
            | otherwise = factBarriers facts
        -- Only suppress declared fence edges. Catalog observations and
        -- proof invalidation still see opaque changes, and replay can
        -- discover additional (non-relaxable) barriers of its own.
        (suppressed, emitted)
            | policy == RelaxedPolicy =
                partition relaxableGlobalBarrier effectiveBarriers
            | otherwise = ([], effectiveBarriers)
        eval1 =
            preserveTransactionBoundaries
                state1
                state3
                (factPreTx facts)
                (factPostTx facts)
                (recordWriteInputs (execState (processOps state3 sid effectiveOps) eval0))
        eval1' =
            foldl'
                (flip addDeclaredBarrier)
                eval1
                ( emitted
                    ++ [possibleSqliteRollbackBarrier | sqliteUncertainNow, isNothing uncertainBefore]
                    ++ [ ScopedBarrier
                            GlobalScope
                            PostgreSQLTransactionBoundaryBarrier
                            (Just "transaction-forbidden index DDL may abort the transaction")
                       | pgForbiddenIndexMutation
                       , isNothing uncertainBefore
                       ]
                )
        (eval2, sessionTouched) = applySessionEffects sid (factSession facts) eval1'
        state4 = evalToState (expireStorageEvidence eval2) state3
        -- A scoped EXCHANGE is currently an unknown DDL effect. So are
        -- opaque table alterations. Do not retain affirmative engine
        -- evidence or removed-object certainty across a possible rebind.
        opaqueRelationBarriers =
            [UnknownDDLBarrier, UnknownAlterBarrier, UnknownDropBarrier, UnknownStatementBarrier]
        opaqueGlobalBarriers =
            opaqueRelationBarriers
                ++ [SyntaxErrorBarrier, ExecutableCommentBarrier, MariaDBAnonymousBlockBarrier]
        expireStorageEvidence current =
            let barriers = suppressed ++ evalBarriers current
                -- Deferred function calls do not rebind ClickHouse engines.
                changesStorage b = b /= routineEffectsBarrier && barrierReason b `elem` opaqueRelationBarriers
                cat0 =
                    if any changesStorage barriers
                        then expireStorageProofs sid (evalCatalog current)
                        else evalCatalog current
                hasGlobalOpaque =
                    any (\b -> barrierScope b == GlobalScope && barrierReason b `elem` opaqueGlobalBarriers) barriers
                scopedTargets =
                    [ key
                    | b <- barriers
                    , barrierReason b `elem` opaqueRelationBarriers
                    , RelationScope ref <- [barrierScope b]
                    , key <- resolveRelationKeys (evalSession current) cat0 ref
                    ]
                cat1
                    | hasGlobalOpaque = clearAllRemovedObjects sid cat0
                    | not (null scopedTargets) =
                        foldl'
                            (\cat key -> modifyRelation key (\rel -> rel {relViewIndexInventoryKnown = False}) cat)
                            (clearRemovedForKeys scopedTargets cat0)
                            scopedTargets
                    | otherwise = cat0
                cat2
                    | any ((== UnknownIndexBarrier) . barrierReason) barriers || pgForbiddenIndexMutation =
                        cat1
                            { catalogRelations =
                                Map.map (\rel -> rel {relViewIndexInventoryKnown = False}) (catalogRelations cat1)
                            }
                    | otherwise = cat1
             in current {evalCatalog = cat2}
        pgForbiddenIndexMutation =
            sessDefaultRelationSchema (scanSession priorState) == Just PostgreSQLPublic
                && txActiveForForbidden
                && isJust (factTxForbidden facts)
                && any indexMutation effectiveOps
        indexMutation (DefineIndexOp _) = True
        indexMutation (DropCatalogOp op) = any isIndexDrop (dropObjects op)
        indexMutation _ = False
        isIndexDrop (DropIndex _) = True
        isIndexDrop _ = False
        state5 = settleAutocommit sid state3 state4
        (state6, postTxDeps) = applyTxEffects sid (factPostTx facts) state5
        eval3 =
            preserveSetConstraints sid state5 state6 (factPostTx facts) $
                preserveDeferredChecks state5 state6 $
                    (addWitnessedDeps txDeps [(TransactionWitness, txDeps)] eval2)
                        { evalCatalog = scanCatalog state6
                        , evalSession = scanSession state6
                        }
        txDeps = Set.union preTxDeps postTxDeps
        -- ROLLBACK TO can undo a SET and COMMIT can remove a SET LOCAL.
        -- A later lookup needs this restoring statement, not only the SET.
        restoredSettings = not (null (factPostTx facts)) && scanSession state5 /= scanSession state6
        (ordinaryDeps, state7, newBarrierEdges, hasBarrier, barrierActions, ordinaryWitnesses) =
            finalizeStatement
                sid
                eval3
                (sessionTouched || restoredSettings)
                (factReadsSessionConfig facts)
                priorState
                state6
        -- A failed SQLite OR ROLLBACK can leave autocommit; a PostgreSQL
        -- transaction-forbidden index mutation or SET CONSTRAINTS failure
        -- may abort instead of completing. These error histories are not
        -- modeled exactly. Keep the replay prefix and
        -- tail with one edge per subsequent statement, not a copied catalog.
        uncertainBefore = scanUncertainRollbackTail priorState
        uncertainNow =
            sqliteUncertainNow
                || pgForbiddenIndexMutation
                || (transactionActive state3 && evalPgMayAbort eval1)
                || setConstraintsMayAbort state5 (factPostTx facts)
        sqliteUncertainNow = transactionActive state3 && (evalSqliteMayRollback eval1 || any mayRollback effectiveOps)
        mayRollback (WriteDataOp w) = case dataWriteKind w of
            InsertWrite ConflictExplicitRollback -> True
            UpdateWrite (UpdateSqliteErrorRows SqliteRollback) -> True
            -- A fired trigger can explicitly RAISE(ROLLBACK) regardless of
            -- the outer policy. Do not interpret WHEN/row values to rule it out.
            UpdateWrite scope
                | not (Set.null (evalVisitedTriggers eval1)) -> case scope of
                    UpdateSqliteErrorRows _ -> True
                    UpdateSqliteIgnoreRows -> True
                    UpdateSqliteReplaceRows -> True
                    _ -> False
            _ -> False
        mayRollback _ = False
        (storedHistory, storedDeps) =
            advanceDuckStoredHistory
                sid
                [(kind, alias) | ObserveDuckCatalogAlias kind alias <- effectiveOps]
                [alias | key <- Set.toList (evalTouches eval3), Just alias <- [possibleCatalogQualifier key]]
                (not (null (factPreTx facts) && null (factPostTx facts)))
                (scanDuckStoredHistory priorState)
        deps = Set.union storedDeps $ case uncertainBefore of
            Just previous -> Set.insert previous replayDeps
            Nothing | uncertainNow -> Set.union replayDeps (scanPriorStatements priorState)
            _ -> replayDeps
        -- A diagnostic SHOW observes the previous status without changing
        -- it. A SELECT reads the old status before publishing its own rows.
        (status, foundRows) = case factResult facts of
            DiagnosticShow -> (scanLastStatus priorState, scanFoundRowsProducer priorState)
            StatementStatus -> (Just sid, scanFoundRowsProducer priorState)
            SelectResult -> (Just sid, Just sid)
            DmlWithQuery -> (Just sid, Nothing)
            UnknownResult -> (Nothing, Nothing)
        -- An unknown writer needs its full prefix. Each checkpoint links
        -- its predecessor plus intervening statements once.
        needsPrefix = evalNeedsReplayPrefix eval3
        replayInputs = case scanReplayCheckpoint priorState of
            Nothing -> scanPriorStatements priorState
            Just prev -> Set.insert prev (snd (Set.split prev (scanPriorStatements priorState)))
        replayDeps
            | needsPrefix = Set.union ordinaryDeps replayInputs
            | otherwise = ordinaryDeps
        uncertainInputs = case uncertainBefore of
            Just previous -> Set.singleton previous
            Nothing | uncertainNow -> scanPriorStatements priorState
            _ -> Set.empty
        finalWitnesses =
            captureWitnesses
                [ (ReplayHistoryWitness, if needsPrefix then replayInputs else Set.empty)
                , (ConservativeTransactionWitness, uncertainInputs)
                ]
                ordinaryWitnesses
        state8 =
            finishStatement
                sid
                state7
                    { scanDuckStoredHistory = storedHistory
                    , scanCatalogChanges = changes
                    , scanUncertainRollbackTail = if isJust uncertainBefore || uncertainNow then Just sid else Nothing
                    , scanReplayCheckpoint = if needsPrefix then Just sid else scanReplayCheckpoint state7
                    , scanLastStatus = status
                    , scanFoundRowsProducer = foundRows
                    , scanLastCursorEvent =
                        if CursorHistoryOp `elem` effectiveOps then Just sid else scanLastCursorEvent state7
                    }
        -- Catalogs can expose data (row counts, sequence state), not
        -- just definitions. Include rollback and session visibility
        -- changes, but do not chain ordinary reads to one another.
        changes
            | hasBarrier
                || not (null suppressed)
                || evalWroteSequence eval3
                || any mutates (factOps facts)
                || not (null (factPreTx facts) && null (factPostTx facts) && null (factSession facts)) =
                Set.insert sid (scanCatalogChanges priorState)
            | otherwise = scanCatalogChanges priorState
        mutates = \case
            ReadOp _ -> False
            CallDuckMacroOp _ _ -> False
            ReadAttachedMetadataOp _ -> False
            ReadTableCounterOp _ -> False
            ReadMySQLLastInsertIdOp -> False
            ReadMySQLWarningsOp -> False
            ReadMariaDBRowCountOp -> False
            ReadMariaDBFoundRowsOp -> False
            MaySetMySQLLastInsertIdOp -> False
            MayAllocateMySQLLastInsertIdOp _ -> False
            ReadMariaSequencePreviousOp _ -> False
            ReadTypeOp _ -> False
            ReadCatalogOp -> False
            ReadPgRoutineBindingOp -> False
            ReadRoutineNamesOp -> False
            ReadSqliteHeaderOp _ _ -> False
            ReadSqliteTempStoreOp -> False
            ReadPossibleCursorSequenceEffectsOp -> False
            ReadFieldOp _ -> False
            _ -> True
        isPreTxCommit = \case
            TxCommit _ -> True
            _ -> False
        implicitCommitHere =
            capture == CaptureLint
                && transactionActive priorState
                && any isPreTxCommit (factPreTx facts)
        implicitOpener = transactionOpener priorState
        txActiveForForbidden
            | sessDefaultRelationSchema (scanSession priorState) == Just PostgreSQLPublic =
                any frameExplicit (scanTransactions priorState)
                    || not (sessAutocommit (scanSession priorState))
            | otherwise = transactionActive priorState
        txForbiddenHere =
            if capture == CaptureLint && txActiveForForbidden
                then (`TxForbiddenHit` implicitOpener) <$> factTxForbidden facts
                else Nothing
        -- Abstain if rollback or opaque effects may invalidate the modeled transaction.
        ignoredForeignKeyPragmaHere
            | capture == CaptureLint
            , isNothing uncertainBefore
            , any (ignoresSqliteForeignKeys eval1') (factSession facts)
            , Just opener <- evalTransactionBoundary eval1'
            , catalogOpaqueDdlHorizon (evalCatalog eval1') < Just opener =
                Just opener
            | otherwise = Nothing
        liveDepsHere =
            if capture == CaptureLint
                then collectLiveDependents (scanSession state3) (scanCatalog state3) (factOps facts)
                else []
        invalidRefreshesHere =
            if capture == CaptureLint
                then collectInvalidConcurrentRefreshes (scanSession state3) (scanCatalog state3) (factOps facts)
                else []
        droppedRefsHere =
            if capture == CaptureLint
                then collectDroppedObjectRefs (scanSession state3) (scanCatalog state3) facts
                else []
        !details'
            | capture == CaptureTargets
            , let targets = qualifiedTargets (scanSession state3) (scanCatalog state3) (factOps facts)
            , not (Set.null targets) =
                details {detailedTargets = Map.insert sid targets (detailedTargets details)}
            | capture == CaptureBarriers || capture == CaptureLint =
                let withBarriers = case evalBarriers eval3 of
                        barriers@(_ : _) ->
                            details {detailedBarriers = Map.insert sid (reverse barriers) (detailedBarriers details)}
                        [] -> details
                    lint0 = detailedLint withBarriers
                    lint1 =
                        if implicitCommitHere
                            then lint0 {lintImplicitCommits = Map.insert sid implicitOpener (lintImplicitCommits lint0)}
                            else lint0
                    lint2 =
                        if null liveDepsHere
                            then lint1
                            else lint1 {lintLiveDependents = Map.insert sid liveDepsHere (lintLiveDependents lint1)}
                    lint3 = case txForbiddenHere of
                        Just hit -> lint2 {lintTxForbidden = Map.insert sid hit (lintTxForbidden lint2)}
                        Nothing -> lint2
                    lint4 =
                        if null invalidRefreshesHere
                            then lint3
                            else
                                lint3
                                    { lintInvalidConcurrentRefreshes =
                                        Map.insert sid invalidRefreshesHere (lintInvalidConcurrentRefreshes lint3)
                                    }
                    lint5 =
                        if null droppedRefsHere
                            then lint4
                            else lint4 {lintDroppedObjectRefs = Map.insert sid droppedRefsHere (lintDroppedObjectRefs lint4)}
                    lint6 = case [msg | ScopedBarrier _ SQLiteAlterValidationBarrier (Just msg) <- evalBarriers eval3] of
                        msg : _ -> lint5 {lintUnverifiedAlters = Map.insert sid msg (lintUnverifiedAlters lint5)}
                        [] -> lint5
                    lint7 = case ignoredForeignKeyPragmaHere of
                        Just opener ->
                            lint6 {lintIgnoredForeignKeyPragmas = Map.insert sid opener (lintIgnoredForeignKeyPragmas lint6)}
                        Nothing -> lint6
                 in withBarriers {detailedLint = lint7}
            | CaptureWitnesses _ <- capture
            , Just witnessed <- finalWitnesses =
                let reasons = Map.restrictKeys (capturedWitnesses witnessed) deps
                 in details {detailedWitnesses = Map.insert sid reasons (detailedWitnesses details)}
            | Just writes@(_ : _) <- evalCapturedCascades eval3 =
                details {detailedCascades = Map.insert sid (reverse writes) (detailedCascades details)}
            | otherwise = details
     in
        (state8, deps, newBarrierEdges, hasBarrier, barrierActions, details')

-- ----------------------------------------------------------------------------
-- Catalog operation dispatch
-- ----------------------------------------------------------------------------

{- | Plan a MySQL-family @ALTER TABLE@ against an explicitly ordered plain table.
Returns @Left reason@ on proven rejection, @Right (Just cols)@ on proven MariaDB
final column order, or @Right Nothing@ when left conservative.
-}
planMySQLAlterColumns :: SessionInit -> [Ident] -> AlterTable -> Either Text (Maybe [Ident])
planMySQLAlterColumns initSess initCols alter =
    let session = sessionFromInit initSess
        rel =
            (newRelation TableRelation)
                { relDefinition = Just (StatementId 1)
                , relColumnShape = declaredShape initCols
                }
        cat = insertRelation (RelationKey False (nameRefName (alterTableTarget alter))) rel emptyCatalog
     in case planMySQLFamilyAlter session cat alter of
            MySQLAlterRejected detail -> Left detail
            MySQLAlterPlanned plan -> Right (Just (plannedFinalOrder plan))
            MySQLAlterUnplanned -> Right Nothing

processOps :: ScanState -> StatementId -> [CatalogOp] -> State Eval ()
processOps scan sid ops =
    state $ \eval ->
        let !eval' = case [a | AlterTableOp a <- ops] of
                [alter]
                    | sessAlterColumnPhases (evalSession eval) /= AlterColumnPhasesNone ->
                        case planMySQLFamilyAlter (evalSession eval) (evalCatalog eval) alter of
                            MySQLAlterRejected detail ->
                                let target = alterTableTarget alter
                                    remaining = filter (not . isTargetedAlterOrColumnRename target) ops
                                    rejected =
                                        addBarrier
                                            (ScopedBarrier GlobalScope MySQLFamilyRejectedAlterBarrier (Just detail))
                                            eval
                                 in runOps scan sid remaining rejected
                            MySQLAlterPlanned plan ->
                                let target = alterTableTarget alter
                                    origLower = plannedOriginalColumns plan
                                    isSkippedAdd (AddColumn add) =
                                        columnAdditionIfNotExists add
                                            && Set.member (lowerIdent (columnName (columnAdditionDefinition add))) origLower
                                    isSkippedAdd _ = False
                                    kept = filter (not . isSkippedAdd) (alterTableChanges alter)
                                    dropChanges = [c | c@DropColumn {} <- kept]
                                    origAlterChanges =
                                        [c | c@(AlterColumn col _ _ _ _) <- kept, Set.member (lowerIdent col) origLower]
                                    addChanges = [c | c@AddColumn {} <- kept]
                                    addedAlterChanges =
                                        [c | c@(AlterColumn col _ _ _ _) <- kept, Set.notMember (lowerIdent col) origLower]
                                    miscChanges =
                                        [ c
                                        | c <- kept
                                        , case c of
                                            DropColumn {} -> False
                                            AddColumn {} -> False
                                            AlterColumn {} -> False
                                            _ -> True
                                        ]
                                    renameOps = [r | r@(RenameOp _ (RenameColumnOp tbl _ _ _)) <- ops, tbl == target]
                                    otherOps = filter (not . isTargetedAlterOrColumnRename target) ops
                                    action = do
                                        applyPlannedAlterChanges scan sid alter dropChanges
                                        applyPlannedAlterChanges scan sid alter origAlterChanges
                                        mapM_ (processOp scan sid) renameOps
                                        applyPlannedAlterChanges scan sid alter addChanges
                                        applyPlannedAlterChanges scan sid alter addedAlterChanges
                                        applyPlannedAlterChanges scan sid alter miscChanges
                                        setPlannedColumnOrder (evalSession eval) alter (plannedFinalOrder plan)
                                        mapM_ (processOp scan sid) otherOps
                                 in execState action eval
                            MySQLAlterUnplanned ->
                                runOps scan sid ops (forgetMixedAlterOrder alter eval)
                _ -> runOps scan sid ops eval
         in ((), eval')
    where
        -- Generic catalog processing can still record possible column names,
        -- but a mixed ALTER may fail atomically. Do not let its inferred
        -- membership become a proven placement input for another ALTER.
        forgetMixedAlterOrder alter ev
            | AlterStepOther `elem` steps
            , any (/= AlterStepOther) steps =
                ev
                    { evalCatalog =
                        foldl'
                            ( \cat key -> modifyRelation key (\rel -> rel {relColumnShape = UnorderedColumns (relColumns rel)}) cat
                            )
                            (evalCatalog ev)
                            (resolveRelationKeys (evalSession ev) (evalCatalog ev) (alterTableTarget alter))
                    }
            | otherwise = ev
            where
                steps = alterTableColumnPlan alter
        isTargetedAlterOrColumnRename target = \case
            AlterTableOp a -> alterTableTarget a == target
            RenameOp _ (RenameColumnOp tbl _ _ _) -> tbl == target
            _ -> False
        runOps sc stmtId catalogOps ev =
            foldl' (\current op -> execState (processOp sc stmtId op) current) ev catalogOps

{- | The possible firing history is monotone across unknown replacements.
Do not use that history as proof that a restricted DROP cannot execute.
-}
changeRule :: StatementId -> NameRef -> Ident -> RuleMutation -> Eval -> Eval
changeRule sid owner name mutation eval
    | Just (key, _) <- boundRelation owner
    , Just relation <- lookupRelation catalog key
    , relKind relation `elem` [TableRelation, ViewRelation] =
        let routes = relRuleRoutes relation
            (changed, remembered) = case mutation of
                RemoveRule -> (Map.delete name routes, eval)
                SetRule action -> case bindAction relation action of
                    Nothing -> (routes, eval)
                    Just route ->
                        ( Map.insertWith Set.union name (Set.singleton route) routes
                        , recordExternalInputs key (Set.map snd (ruleBindings route)) eval
                        )
            update rel = rel {relRuleRoutes = changed, relSchemaWrites = Set.insert sid (relSchemaWrites rel)}
         in remembered {evalCatalog = modifyRelation key update (evalCatalog remembered)}
    | otherwise = eval
    where
        catalog = evalCatalog eval
        boundRelation ref = case resolvePostgresRelationAtDefinition (evalSession eval) catalog ref of
            [key] -> (key,) <$> (lookupRelation catalog key >>= relDefinition)
            _ -> Nothing
        bindAction relation (RuleWrite event write inputs defaults) = do
            destination@(key, _) <- boundRelation (dataWriteTarget write)
            target <- lookupRelation catalog key
            effect <- case dataWriteKind write of
                InsertWrite {} -> Just RuleInsert
                UpdateWrite {} -> Just RuleUpdate
                DeleteWrite {} -> Just RuleDelete
                _ -> Nothing
            let inputReads = [RuleRead (boundRelation (readSource r)) r | r <- dataWriteReads write]
                columns = filter (`notElem` (Ident "ctid" : postgresHistoryColumns)) inputs
            if invalidColumns relation columns || invalidColumns target (dataWriteColumns write)
                then Nothing
                else Just (RuleRoute event effect destination inputReads defaults)
        bindAction _ _ = Nothing
        invalidColumns rel cols =
            relKind rel == TableRelation
                && not (relFromQuery rel || relOpaqueLike rel)
                && Set.null (relCreationFallbacks rel)
                && Set.null (relInheritParents rel)
                && Set.null (relPartitionParents rel)
                && any (`Set.notMember` relColumns rel) cols

cursorHistoryDeps :: ScanState -> Set StatementId
cursorHistoryDeps scan = case scanLastCursorEvent scan of
    Nothing -> scanCatalogChanges scan
    Just prev -> Set.insert prev (snd (Set.split prev (scanCatalogChanges scan)))

observeResult :: Maybe StatementId -> State Eval ()
observeResult (Just writer) = modify' (addDeps (Set.singleton writer))
observeResult Nothing = modify' (\e -> e {evalNeedsReplayPrefix = True})

processOp :: ScanState -> StatementId -> CatalogOp -> State Eval ()
processOp scan sid op =
    case op of
        DefineTableOp definition -> processDefineTable scan sid definition
        DefineViewOp definition -> processDefineView sid definition
        RegisterInsertRouteOp view source dest -> modify' (registerInsertRoute sid view source dest)
        DefineIndexOp definition -> processDefineIndex scan sid definition
        DefineTriggerOp definition -> processDefineTrigger scan sid definition
        ChangeRuleOp owner name mutation -> modify' (changeRule sid owner name mutation)
        DefineSequenceOp definition -> processDefineSequence sid definition
        RenamePgSequenceOp source destination -> modify' (processPgSequenceRename sid source destination)
        DefineTypeOp definition -> processDefineType sid definition
        DefineDomainOp definition -> processDefineDomain sid definition
        DefineStatisticsOp definition -> processDefineStatistics sid definition
        DefineSchemaOp definition -> processDefineSchema sid definition
        DefineDuckMacroOp ref inputs effects writes -> modify' (defineMacro sid ref inputs effects writes)
        DropDuckMacroOp ref -> modify' (dropMacro sid ref)
        CallDuckMacroOp mode call -> modify' (processMacroCall mode call)
        ObserveOpaqueAttachOp schema -> modify' $ withSqliteAttachmentEvent sid $ \current ->
            let session = evalSession current
                marked =
                    current
                        { evalSession = session {sessOpaqueAttachBy = Map.insert schema sid (sessOpaqueAttachBy session)}
                        }
             in addDeps (schemaAttachmentDeps session schema) marked
        AttachSchemaOp schema -> modify' (withSqliteAttachmentEvent sid (processAttachSchema sid schema))
        DetachSchemaOp schema -> modify' (withSqliteAttachmentEvent sid (processDetachSchema sid schema))
        ReadOp readFact -> modify' (`processRead` readFact)
        ReadAttachedMetadataOp _ -> pure ()
        -- SHOW CREATE includes the next AUTO_INCREMENT value. Reuse
        -- the allocator frontier; this is not a read of the table rows.
        ReadTableCounterOp target -> modify' \eval ->
            let catalog = evalCatalog eval
                deps =
                    Set.fromList
                        [ writer
                        | key <- resolveRelationKeys (evalSession eval) catalog target
                        , Just relation <- [Map.lookup key (catalogRelations catalog)]
                        , owner <- Map.elems (relSequenceDefaults relation)
                        , isTableCounter owner
                        , Just writer <- [Map.lookup owner (catalogOwnedSequenceWrites catalog)]
                        ]
             in addDeps deps eval
        ReadMySQLWarningsOp -> observeResult (scanLastStatus scan)
        ReadMariaDBRowCountOp -> observeResult (scanLastStatus scan)
        ReadMariaDBFoundRowsOp -> observeResult (scanFoundRowsProducer scan)
        -- Keep all potential producers: an INSERT may generate no ID,
        -- and a setter expression may never execute.
        ReadMySQLLastInsertIdOp ->
            modify' (addDeps (touchersForBarrier scan LastInsertIdHistoryKey))
        MaySetMySQLLastInsertIdOp ->
            modify' (addTouch LastInsertIdHistoryKey)
        MayAllocateMySQLLastInsertIdOp target -> modify' \eval ->
            if mayAllocateMySQLLastInsertId eval target then addTouch LastInsertIdHistoryKey eval else eval
        ReadFieldOp field -> modify' \eval -> addDeps (fieldReadDeps (evalSession eval) (evalCatalog eval) field) eval
        ReadCatalogOp -> modify' (addDeps (scanCatalogChanges scan))
        RecordSqliteStorageMutationOp -> pure ()
        RecordSqliteVacuumOp schema -> modify' \eval ->
            let catalog = evalCatalog eval
                inSchema (RelationKey temporary (Name parts))
                    | temporary = False
                    | otherwise = case parts of
                        [_] -> schema == Ident "main"
                        [owner, _] -> schema == owner
                        _ -> False
                rewrite key rel
                    | inSchema key
                    , Just storage <- relSqliteStorage rel
                    , sqliteStorageRowLayout storage == SqliteRowidTable =
                        let
                            -- Keep the index configuration at VACUUM time, even
                            -- if its indexes are subsequently removed.
                            evidence =
                                Set.insert
                                    sid
                                    ( Set.unions
                                        [ relationIndexDeps catalog rel
                                        , relDroppedCheckingIndexes rel
                                        , relDroppedOtherIndexes rel
                                        ]
                                    )
                            writes = Map.fromSet (const evidence) (sqlitePhysicalKeyColumns catalog rel)
                         in
                            rel {relColumnWrites = Map.unionWith Set.union writes (relColumnWrites rel)}
                    | otherwise = rel
                boundary = foldMap Set.singleton (evalTransactionBoundary eval)
                observed = if evalTransactionActive eval then addTouch SqliteFailedVacuumKey eval else eval
             in addDeps (boundary <> schemaAttachmentDeps (evalSession eval) schema) $
                    observed
                        { evalCatalog = catalog {catalogRelations = Map.mapWithKey rewrite (catalogRelations catalog)}
                        }
        CursorHistoryOp -> modify' (addDeps (cursorHistoryDeps scan))
        -- A view or function can hide a sequence write in the portal query.
        -- No previously observed cursor makes this a no-op. Do not claim to
        -- know which portal is live or that its query necessarily ran.
        ReadPossibleCursorSequenceEffectsOp
            | isJust (scanLastCursorEvent scan) -> modify' (addDeps (cursorHistoryDeps scan))
            | otherwise -> pure ()
        RecordRoutineDDLOp -> modify' (addTouch RoutineDDLKey)
        -- A failed lookup can list similar UDF names. Each ClickHouse
        -- CREATE/DROP links the previous routine event, not all data writes.
        ReadRoutineNamesOp ->
            mapM_ (modify' . addDeps . Set.singleton) (Set.lookupMax (touchersForBarrier scan RoutineDDLKey))
        -- A bare overload only needs prior catalog history when the script
        -- could have changed its routine mapping. Keep transaction and
        -- search_path changes in that exceptional case, not every NEXTVAL.
        ReadPgRoutineBindingOp ->
            unless (Set.null (touchersForBarrier scan RoutineDDLKey)) $
                modify' (addDeps (scanCatalogChanges scan))
        RecordDuckPreparedOp name plan -> modify' \current ->
            let session = evalSession current
                old = Map.lookup name (sessDuckPrepared session)
                entries = Map.insert name (recordEvent sid plan old) (sessDuckPrepared session)
                boundary = [previous | evalTransactionActive current, Just previous <- [evalTransactionBoundary current]]
                -- Recreating a live input with the same spelling must retain
                -- its intervening DROP if PREPARE keeps the old definition.
                bound = maybe current (const (rememberInputs (evalDeps current) current)) plan
             in (addDeps (Set.fromList boundary <> foldMap eventInputs old) bound)
                    { evalSession = session {sessDuckPrepared = entries}
                    }
        ExecuteDuckPreparedOp name -> modify' \current ->
            case Map.lookup name (sessDuckPrepared (evalSession current)) of
                Nothing -> current
                Just history ->
                    -- Binding or an argument can fail, so the pre-execution
                    -- rows are also a possible outcome of an attempted write.
                    -- Preserve their lineage before ordinary DML processing
                    -- can replace it. Nothing here evaluates SQL parameters.
                    let plans = eventBodies history
                        targets = Set.fromList [dataWriteTarget w | plan <- plans, WriteDataOp w <- factOps plan]
                        start =
                            foldl'
                                (\acc ref -> processRead acc (ReadFact ref ReadData [] False))
                                (addDeps (eventInputs history) current)
                                targets
                        replay acc plan =
                            foldl' (flip addBarrier) (execState (processOps scan sid (factOps plan)) acc) (factBarriers plan)
                     in foldl' replay start plans
        ObserveDuckCatalogChoice -> modify' \eval ->
            let session = evalSession eval
             in (addDeps (Set.fromList (catMaybes [sessDuckCatalogChoice session])) eval)
                    { evalSession = session {sessDuckCatalogChoice = Just sid}
                    }
        ReadDuckCatalogChoice -> modify' \eval ->
            addDeps (Set.fromList (catMaybes [sessDuckCatalogChoice (evalSession eval)])) eval
        ObserveDuckCatalogAlias _ Nothing -> pure ()
        ObserveDuckCatalogAlias _ (Just alias) -> modify' \eval ->
            let catalog = evalCatalog eval
                history = catalogDuckAliases catalog
                boundary = [sid' | evalTransactionActive eval, Just sid' <- [evalTransactionBoundary eval]]
                deps = maybe [] (\(event, exit) -> event : catMaybes [exit]) (Map.lookup alias history)
             in (addDeps (Set.fromList (boundary ++ deps)) eval)
                    { evalCatalog = catalog {catalogDuckAliases = Map.insert alias (sid, Nothing) history}
                    }
        ReadSqliteHeaderOp database field -> modify' (processSqliteHeader sid False database field)
        WriteSqliteHeaderOp database field -> modify' (processSqliteHeader sid True database field)
        ReadSqliteTempStoreOp -> modify' \eval ->
            addDeps (maybe Set.empty Set.singleton (sessSqliteTempStoreChange (evalSession eval))) eval
        ObserveSqliteTempStoreChangeOp -> modify' \eval ->
            let session = evalSession eval
             in eval
                    { evalNeedsReplayPrefix = True
                    , evalSession = session {sessSqliteTempStoreChange = Just sid}
                    }
        ReadTypeOp typeRef -> processReadType sid typeRef
        CheckCatalogWriteOp target -> modify' (preserveCatalogWriteAccess scan sid target)
        WriteDataOp write -> processDataWrite scan sid write
        PurgeMariaDBHistoryOp target cutoffReads -> modify' (processHistoryPurge scan target cutoffReads)
        EvaluateColumnDefaults target selection -> processColumnDefaults scan sid target selection
        WriteSequenceOp write -> processSequenceWrite sid write
        MayAdvancePgSequenceOp target -> processPossiblePgAdvance sid target
        AdvanceMariaSequenceOp target -> processMariaSequenceUse scan sid True target
        ReadMariaSequencePreviousOp target -> processMariaSequenceUse scan sid False target
        AlterTableOp alter -> processAlterTable scan sid alter
        AlterTypeOp alter -> processAlterType sid alter
        AlterDomainOp alter -> processAlterDomain sid alter
        AlterStatisticsOp alter -> processAlterStatistics sid alter
        AttachPartitionOp link -> processAttachPartition sid link
        DetachPartitionOp link -> processDetachPartition sid link
        AttachInheritOp link -> processAttachInherit sid link
        DetachInheritOp link -> processDetachInherit sid link
        DropCatalogOp dropOp -> processDrop scan sid dropOp
        RenameOp requirement renameOp -> modify' (\eval -> processRename scan sid eval requirement renameOp)
        RefreshCatalogOp refresh -> processRefresh sid refresh

-- ----------------------------------------------------------------------------
-- Statement barrier finalization
-- ----------------------------------------------------------------------------

finalizeStatement ::
    StatementId ->
    Eval ->
    Bool ->
    Bool ->
    ScanState ->
    ScanState ->
    (Set StatementId, ScanState, Int, Bool, Int, Maybe WitnessCapture)
finalizeStatement sid eval sessionTouched readsSessionConfig priorState resolutionState =
    let declared = evalBarriers eval
        resolutionSession = scanSession resolutionState
        resolutionCatalog = scanCatalog resolutionState
        barrierKeys =
            concatMap
                (barrierKeysForScope resolutionSession resolutionCatalog . barrierScope)
                declared
        lastBarriersMap = scanLastBarriers priorState
        hasAnyBarrier = not (Map.null lastBarriersMap)
        touchedKeys = Set.toList (evalTouches eval)
        baseDeps
            | hasAnyBarrier =
                lastBarrierDeps
                    priorState
                    [GlobalBarrierKey, SessionBarrierKey, TransactionBarrierKey]
            | otherwise = Set.empty
        touchDeps
            | hasAnyBarrier = lastBarrierDeps priorState touchedKeys
            | otherwise = Set.empty
        configDeps
            | readsSessionConfig = Map.foldlWithKey' addConfigDep Set.empty lastBarriersMap
            | otherwise = Set.empty
        addConfigDep acc (SessionConfigBarrierKey _) setter = Set.insert setter acc
        addConfigDep acc _ _ = acc
        hasGlobalFence = hasAnyBarrier && Map.member GlobalBarrierKey lastBarriersMap
        declaredDeps
            | null declared = Set.empty
            | otherwise =
                Set.unions
                    [ if key == GlobalBarrierKey
                        then if hasGlobalFence then Set.empty else scanPriorStatements priorState
                        else touchersForBarrier priorState key
                    | key <- barrierKeys
                    ]
        barrierDeps =
            Set.unions [baseDeps, touchDeps, configDeps, declaredDeps]
        objectDeps = evalDeps eval
        attachedSchemaDeps =
            Set.unions
                [schemaAttachmentDeps resolutionSession schema | SchemaBarrierKey (Name [schema]) <- touchedKeys]
        duckAliasDeps
            | Map.null (catalogDuckAliases resolutionCatalog) = Set.empty
            | otherwise =
                foldMap (duckCatalogAliasDeps resolutionCatalog) (mapMaybe possibleCatalogQualifier touchedKeys)
        detachedShadowDeps =
            Set.fromList
                [ detachSid
                | Just SQLiteMain <- [sessDefaultRelationSchema resolutionSession]
                , RelationBarrierKey (RelationKey False (Name [curSchema, part])) <- touchedKeys
                , curSchema /= Ident "main"
                , Just candidates <- [Map.lookup part (catalogNameHistory resolutionCatalog)]
                , (RelationKey False (Name [oldSchema, _]), DropOnly detachSid) <- Map.toList candidates
                , oldSchema /= curSchema
                , Map.lookup oldSchema (sessDetachedBy resolutionSession) == Just detachSid
                ]
        allDeps =
            Set.delete sid $
                Set.unions [objectDeps, barrierDeps, attachedSchemaDeps, duckAliasDeps, detachedShadowDeps]
        barrierEdges =
            Set.size (Set.delete sid (Set.difference barrierDeps objectDeps))
        sessionKeys = [SessionBarrierKey | sessionTouched]
        -- Unknown effects serialize subsequent statements.
        inheritedGlobal = [GlobalBarrierKey | hasGlobalFence]
        registrationKeys = barrierKeys ++ sessionKeys ++ inheritedGlobal
        lastBarriers =
            foldl'
                (\current key -> Map.insert key sid current)
                (scanLastBarriers priorState)
                registrationKeys
        !sidSet = Set.singleton sid
        addToucher !acc key = Map.insertWith (\_ old -> Set.insert sid old) key sidSet acc
        touchers1 = Set.foldl' addToucher (scanTouchers priorState) (evalTouches eval)
        touchers = foldl' addToucher touchers1 registrationKeys
        addSchemaToucher (!byLast, !emptySet) = \case
            SchemaBarrierKey name -> case nameLast name of
                Nothing -> (byLast, Set.insert sid emptySet)
                Just ident ->
                    let !m = Map.findWithDefault Map.empty ident byLast
                        !m' = Map.insertWith (\_ old -> Set.insert sid old) name sidSet m
                     in (Map.insert ident m' byLast, emptySet)
            _ -> (byLast, emptySet)
        (!schemaTouchers1, !schemaEmpty1) =
            Set.foldl'
                addSchemaToucher
                (scanSchemaTouchersByLast priorState, scanSchemaTouchersEmpty priorState)
                (evalTouches eval)
        (!schemaTouchers, !schemaEmpty) =
            foldl' addSchemaToucher (schemaTouchers1, schemaEmpty1) registrationKeys
        state' =
            resolutionState
                { scanLastBarriers = lastBarriers
                , scanTouchers = touchers
                , scanSchemaTouchersByLast = schemaTouchers
                , scanSchemaTouchersEmpty = schemaEmpty
                , scanPriorStatements = Set.insert sid (scanPriorStatements priorState)
                }
        hasBarrier = not (null declared) || sessionTouched
        barrierActions = length declared + if sessionTouched then 1 else 0
        witnesses =
            captureWitnesses
                [ (BarrierHistoryWitness, barrierDeps)
                ,
                    ( AttachmentHistoryWitness
                    , attachedSchemaDeps `Set.union` duckAliasDeps `Set.union` detachedShadowDeps
                    )
                ]
                (evalWitnessCapture eval)
     in (allDeps, state', barrierEdges, hasBarrier, barrierActions, witnesses)

resolveAttachedMetadataOps :: SessionState -> [CatalogOp] -> ([CatalogOp], Bool)
resolveAttachedMetadataOps session = foldr resolve ([], False)
    where
        resolve op (acc, resolved) = case op of
            ReadAttachedMetadataOp target@(NameRef (Name [schema, _]) False)
                | schema `elem` sessAttachedSchemas session
                    || Map.member schema (sessDetachedBy session) ->
                    (ReadOp (ReadFact target ReadSchema [] False) : acc, True)
            _ -> (op : acc, resolved)

isFallbackSessionBarrier :: ScopedBarrier -> Bool
isFallbackSessionBarrier (ScopedBarrier GlobalScope UnknownSessionEffectBarrier _) = True
isFallbackSessionBarrier _ = False

-- Private-memory and empty-name attached databases are separate lifetimes.
-- A path is not a database identity: it may fail to open, be another alias
-- of an existing file, or survive DETACH and reattach under a different name.
processSqliteHeader ::
    StatementId -> Bool -> SqliteHeaderDatabase Ident -> SqliteHeaderField -> Eval -> Eval
processSqliteHeader sid writing database field eval =
    let session = evalSession eval
        catalog = evalCatalog eval
        bound = case database of
            SqliteMainHeader -> Just SqliteMainHeader
            SqliteTempHeader -> Just SqliteTempHeader
            SqliteAttachedHeader alias
                | Map.notMember alias (sessOpaqueAttachBy session) ->
                    SqliteAttachedHeader <$> Map.lookup alias (sessAttachedBy session)
                | otherwise -> Nothing
        lifecycle = case database of
            SqliteTempHeader -> maybe Set.empty Set.singleton (sessSqliteTempStoreChange session)
            SqliteMainHeader -> Set.empty
            SqliteAttachedHeader alias -> schemaAttachmentDeps session alias
        updated = case bound of
            Nothing ->
                eval
                    { evalNeedsReplayPrefix = True
                    , evalSession =
                        if writing
                            then
                                session
                                    { sessSqlitePossibleAliasedHeaders = Set.insert field (sessSqlitePossibleAliasedHeaders session)
                                    }
                            else session
                    }
            Just owner
                | writing ->
                    eval
                        { evalCatalog =
                            catalog
                                { catalogSqliteHeaders =
                                    Map.insert (owner, field) (DefinitionState (Just sid) Nothing) (catalogSqliteHeaders catalog)
                                }
                        }
                | otherwise ->
                    let marked
                            | owner == SqliteMainHeader && Set.member field (sessSqlitePossibleAliasedHeaders session) =
                                eval {evalNeedsReplayPrefix = True}
                            | otherwise = eval
                     in addDeps (sqliteHeaderDeps catalog owner field) marked
     in addDeps lifecycle updated

-- SQLite's attachment limit is connection-wide, including failed and opaque
-- attempts. Retain a chain of only lifecycle events, not unrelated SQL.
withSqliteAttachmentEvent :: StatementId -> (Eval -> Eval) -> Eval -> Eval
withSqliteAttachmentEvent sid operation before
    | sessDefaultRelationSchema previous == Just SQLiteMain =
        let marked = after {evalSession = (evalSession after) {sessSqliteAttachmentEvent = Just sid}}
         in maybe marked (\old -> addDeps (Set.singleton old) marked) (sessSqliteAttachmentEvent previous)
    | otherwise = after
    where
        previous = evalSession before
        after = operation before

processAttachSchema :: StatementId -> Ident -> Eval -> Eval
processAttachSchema sid schema eval =
    let session = evalSession eval
        withTx =
            if evalTransactionActive eval
                then maybe id (addDeps . Set.singleton) (evalTransactionBoundary eval)
                else id
        touched = addTouch (SchemaBarrierKey (Name [schema])) (withTx eval)
     in if schema `elem` sessAttachedSchemas session
            then
                let withPrev = maybe id (addDeps . Set.singleton) (Map.lookup schema (sessAttachedBy session))
                 in addBarrier
                        (ScopedBarrier (SchemaScope (Name [schema])) UnknownStatementBarrier (Just "duplicate ATTACH schema"))
                        (withPrev touched)
            else
                let withPrevDetach = maybe id (addDeps . Set.singleton) (Map.lookup schema (sessDetachedBy session))
                    session' =
                        session
                            { sessAttachedSchemas = sessAttachedSchemas session ++ [schema]
                            , sessAttachedBy = Map.insert schema sid (sessAttachedBy session)
                            , sessDetachedBy = Map.delete schema (sessDetachedBy session)
                            }
                 in (withPrevDetach touched) {evalSession = session'}

processDetachSchema :: StatementId -> Ident -> Eval -> Eval
processDetachSchema sid schema original =
    let previous = evalSession original
        -- DETACH inside a transaction can fail merely because the alias was
        -- read. Preserve this uncertain lifetime rather than assigning its
        -- former header to a supposedly fresh in-memory attachment.
        eval
            | evalTransactionActive original =
                original
                    { evalSession = previous {sessOpaqueAttachBy = Map.insert schema sid (sessOpaqueAttachBy previous)}
                    , evalNeedsReplayPrefix = True
                    }
            | otherwise = original
        session = evalSession eval
        withTx =
            if evalTransactionActive eval
                then maybe id (addDeps . Set.singleton) (evalTransactionBoundary eval)
                else id
        touched = addTouch (SchemaBarrierKey (Name [schema])) (withTx eval)
     in if schema `notElem` sessAttachedSchemas session
            then case Map.lookup schema (sessDetachedBy session) of
                Just prevDetach -> addDeps (Set.singleton prevDetach) touched
                Nothing ->
                    addBarrier
                        (ScopedBarrier GlobalScope UnknownStatementBarrier (Just "DETACH unmodeled or external database"))
                        touched
            else
                let withAttach = maybe id (addDeps . Set.singleton) (Map.lookup schema (sessAttachedBy session))
                    catalog0 = evalCatalog eval
                    removedKeys =
                        [ key
                        | key <- Map.keys (catalogRelations catalog0)
                        , not (relationKeyTemp key)
                        , s : _ <- [nameParts (relationKeyName key)]
                        , s == schema
                        ]
                    detachOne cat key = clearRelationObjects key (recordRelationNameEvent key (DropOnly sid) cat)
                    catalog' = foldl' detachOne catalog0 removedKeys
                    session' =
                        session
                            { sessAttachedSchemas = filter (/= schema) (sessAttachedSchemas session)
                            , sessAttachedBy = Map.delete schema (sessAttachedBy session)
                            , sessDetachedBy = Map.insert schema sid (sessDetachedBy session)
                            }
                 in (withAttach touched) {evalCatalog = catalog', evalSession = session'}

-- | An ALTER action that can break existing queries, views, or constraints.
data BreakingAlter
    = DropColumnRisk !Ident
    | DropConstraintRisk !Ident
    | DropIndexRisk !Ident
    | ChangeColumnTypeRisk !Ident
    | SetColumnNotNullRisk !Ident
    | ReplaceColumnRisk !Ident
    | UnknownColumnAlterRisk !Ident

breakingAlterChange :: AlterChange -> Maybe BreakingAlter
breakingAlterChange = \case
    DropColumn cd -> Just (DropColumnRisk (columnDropName cd))
    DropConstraint constraint _ _ -> Just (DropConstraintRisk constraint)
    DropIndexChange index -> Just (DropIndexRisk index)
    AlterColumn column _ _ _ alteration -> case alteration of
        ReplaceColumnType {} -> Just (ChangeColumnTypeRisk column)
        ChangeColumnNullability SetColumnNotNull -> Just (SetColumnNotNullRisk column)
        ChangeColumnNullability (SetSqliteNotNull _) -> Just (SetColumnNotNullRisk column)
        ReplaceColumnDefinition {} -> Just (ReplaceColumnRisk column)
        OtherColumnAlteration -> Just (UnknownColumnAlterRisk column)
        ReplaceColumnDefault {} -> Nothing
        ChangeColumnNullability _ -> Nothing
        AddColumnIdentity -> Nothing
        SetColumnStatistics _ -> Nothing
    AddColumn {} -> Nothing
    AddConstraint {} -> Nothing
    RenameConstraint {} -> Nothing
    ValidateConstraint {} -> Nothing
    AlterStorageEngine -> Nothing
    OtherChange _ -> Nothing

breakingAlterColumn :: BreakingAlter -> Maybe Ident
breakingAlterColumn = \case
    DropColumnRisk column -> Just column
    ChangeColumnTypeRisk column -> Just column
    SetColumnNotNullRisk column -> Just column
    ReplaceColumnRisk column -> Just column
    UnknownColumnAlterRisk column -> Just column
    DropConstraintRisk _ -> Nothing
    DropIndexRisk _ -> Nothing

collectInvalidConcurrentRefreshes ::
    SessionState -> Catalog -> [CatalogOp] -> [InvalidConcurrentRefresh]
collectInvalidConcurrentRefreshes session catalog ops =
    Set.toAscList (Set.fromList (concatMap checkOp ops))
    where
        checkOp (RefreshCatalogOp refresh)
            | refreshConcurrently refresh =
                if refreshPopulation refresh == ViewUnpopulated
                    then [InvalidConcurrentRefresh (nameRefName (refreshTarget refresh)) RefreshConcurrentlyWithNoData]
                    else case [ (key, rel)
                              | key <- resolveRelationKeys session catalog (refreshTarget refresh)
                              , Just rel <- [lookupRelation catalog key]
                              ] of
                        [(key, rel)]
                            | relKind rel == MaterializedViewRelation
                            , relViewPopulation rel == Just ViewUnpopulated
                            , not (relViewPopulationUncertain rel) ->
                                let origin = Set.lookupMax (relDataWrites rel) <|> relDefinition rel
                                    invalidated = case catalogOpaqueDdlHorizon catalog of
                                        Just horizon -> maybe True (<= horizon) origin
                                        Nothing -> False
                                 in [ InvalidConcurrentRefresh (relationKeyName key) (RefreshConcurrentlyUnpopulated origin)
                                    | not invalidated
                                    ]
                            | relKind rel == MaterializedViewRelation
                            , missingConcurrentRefreshIndex catalog rel ->
                                [InvalidConcurrentRefresh (relationKeyName key) RefreshConcurrentlyMissingUniqueIndex]
                        _ -> []
        checkOp _ = []

collectDroppedObjectRefs ::
    SessionState -> Catalog -> SemanticFacts -> [DroppedObjectRef]
collectDroppedObjectRefs session catalog facts
    | Map.null (catalogRemovedRelations catalog) && Map.null (catalogRemovedColumns catalog) = []
    | otherwise =
        Set.toAscList
            ( Set.unions
                [checkExactCol ref col fieldCandidates | (ref, col, fieldCandidates) <- factExactColumnRefs facts]
                `Set.union` fst (foldl' checkOp (Set.empty, Set.empty) ops)
            )
    where
        ops = factOps facts
        attachTableTargets =
            Set.fromList
                [ ref
                | ScopedBarrier (RelationScope ref) UnknownStatementBarrier (Just "ClickHouse ATTACH TABLE") <-
                    factBarriers facts
                ]
        stmtAddedCols =
            Map.fromListWith
                Set.union
                [ (key, Set.singleton (columnName (columnAdditionDefinition add)))
                | AlterTableOp at <- ops
                , key <- resolveRelationKeys session catalog (alterTableTarget at)
                , AddColumn add <- alterTableChanges at
                ]
        selfForeignKeyReads =
            Set.fromList
                [ ReadFact (foreignKeyParent fk) ReadSchema (foreignKeyParentColumns fk) False
                | DefineTableOp td <- ops
                , let selfKey =
                        RelationKey
                            (tableTemporary td)
                            (qualifyRelationDefinitionName session (tableName td) (tableTemporary td))
                , ForeignKeyConstraint fk <- tableConstraints td
                , resolveRelationKeys session catalog (foreignKeyParent fk) == [selfKey]
                ]
        stmtRenamedCols =
            Map.fromListWith
                Set.union
                [ (key, Set.singleton dst)
                | RenameOp _ (RenameColumnOp src _ dst _) <- ops
                , key <- resolveRelationKeys session catalog src
                ]

        sqliteRowidAliases = Set.fromList [Ident "rowid", Ident "_rowid_", Ident "oid"]
        isSqliteRowidAlias key col =
            sessDefaultRelationSchema session == Just SQLiteMain
                && Set.member col sqliteRowidAliases
                && maybe
                    True
                    ((== SqliteRowidTable) . sqliteStorageRowLayout)
                    (lookupRelation catalog key >>= relSqliteStorage)

        checkRel ref
            | not (unambiguousExternalRelation session ref) = Set.empty
            | otherwise = case resolveRelationKeys session catalog ref of
                [key]
                    | Just info <- Map.lookup key (catalogRemovedRelations catalog)
                    , isNothing (lookupRelation catalog key >>= relDefinition) ->
                        Set.singleton (DroppedObjectRef (nameRefName ref) Nothing info)
                _ -> Set.empty

        checkRelCols ref cols =
            let relHits = checkRel ref
             in if not (Set.null relHits)
                    then relHits
                    else case resolveRelationKeys session catalog ref of
                        [key]
                            | isJust (lookupRelation catalog key) || unambiguousExternalRelation session ref
                            , Just removedCols <- Map.lookup key (catalogRemovedColumns catalog) ->
                                let liveCols = maybe Set.empty relColumns (lookupRelation catalog key)
                                 in Set.fromList
                                        [ DroppedObjectRef (nameRefName ref) (Just col) info
                                        | col <- cols
                                        , Set.notMember col liveCols
                                        , not (isSqliteRowidAlias key col)
                                        , Just info <- [Map.lookup col removedCols]
                                        ]
                        _ -> Set.empty

        checkExactCol ref col fieldCandidates
            | any possibleField fieldCandidates = Set.empty
            | otherwise = checkRelCols ref [col]

        possibleField candidate =
            any
                (maybe False (`hasDeclaredColumn` sourceColumnName candidate) . lookupRelation catalog)
                (resolveRelationKeys session catalog (sourceColumnRelation candidate))

        checkForeignKey fk = checkRelCols (foreignKeyParent fk) (foreignKeyParentColumns fk)

        resolveRenameStep resolveFn renamedTargets req src dst placement
            | req == RenameSourceIfExists = (Set.empty, renamedTargets)
            | otherwise = case resolveFn session catalog src of
                [oldKey] ->
                    let target =
                            relationRenameDestination session placement (relationKeyTemp oldKey) (relationKeyName oldKey) dst
                        newKey = RelationKey (relationKeyTemp oldKey) target
                        hits = if Set.member oldKey renamedTargets then Set.empty else checkRel src
                     in (hits, Set.insert newKey renamedTargets)
                _ -> (checkRel src, renamedTargets)

        checkOp (acc, renamedTargets) op = case op of
            ReadOp rf
                | Set.member (readSource rf) attachTableTargets -> (acc, renamedTargets)
                | Set.member rf selfForeignKeyReads -> (acc, renamedTargets)
                | otherwise -> (acc `Set.union` checkRel (readSource rf), renamedTargets)
            WriteDataOp dw ->
                let hits =
                        checkRelCols (dataWriteTarget dw) (dataWriteColumns dw)
                            `Set.union` foldMap (checkRel . readSource) (dataWriteReads dw)
                 in (acc `Set.union` hits, renamedTargets)
            DefineTableOp td ->
                let selfKey =
                        RelationKey
                            (tableTemporary td)
                            (qualifyRelationDefinitionName session (tableName td) (tableTemporary td))
                    isSelfForeignKey fk =
                        resolveRelationKeys session catalog (foreignKeyParent fk) == [selfKey]
                    fks =
                        [fk | ForeignKeyConstraint fk <- tableConstraints td, not (isSelfForeignKey fk)]
                    hits =
                        foldMap (checkRel . readSource) (tableSources td)
                            `Set.union` maybe Set.empty checkRel (tablePartitionParent td)
                            `Set.union` foldMap checkRel (tableInheritParents td)
                            `Set.union` foldMap (checkRel . likeSource) (tableLike td)
                            `Set.union` foldMap checkForeignKey fks
                 in (acc `Set.union` hits, renamedTargets)
            DefineViewOp vd ->
                (acc `Set.union` foldMap (checkRel . readSource) (viewSources vd), renamedTargets)
            DefineIndexOp idx ->
                (acc `Set.union` checkRelCols (indexTable idx) (indexColumns idx), renamedTargets)
            DefineTriggerOp tr ->
                (acc `Set.union` checkRel (triggerTable tr), renamedTargets)
            DefineStatisticsOp st ->
                (acc `Set.union` checkRelCols (statsTable st) (statsColumns st), renamedTargets)
            ChangeRuleOp owner _ _ ->
                (acc `Set.union` checkRel owner, renamedTargets)
            AlterTableOp at ->
                let target = alterTableTarget at
                    relHits = checkRel target
                    renamedHere =
                        Set.unions
                            [ Map.findWithDefault Set.empty key stmtRenamedCols
                            | key <- resolveRelationKeys session catalog target
                            ]
                    hits
                        | alterTableIfExists at && not (Set.null relHits) = Set.empty
                        | not (Set.null relHits) = relHits
                        | otherwise = fst (foldl' (checkAlterChange target) (Set.empty, renamedHere) (alterTableChanges at))
                 in (acc `Set.union` hits, renamedTargets)
            RenameOp req renameOp -> case renameOp of
                RenameRelation src dst placement ->
                    let (hits, renamedTargets') = resolveRenameStep resolveRelationKeys renamedTargets req src dst placement
                     in (acc `Set.union` hits, renamedTargets')
                RenamePermanentRelation src dst placement ->
                    let (hits, renamedTargets') = resolveRenameStep resolvePermanentRelationKeys renamedTargets req src dst placement
                     in (acc `Set.union` hits, renamedTargets')
                RenameColumnOp src oldCol _ _
                    | req == RenameSourceIfExists && not (Set.null (checkRel src)) -> (acc, renamedTargets)
                    | otherwise ->
                        let addedHere =
                                Set.unions
                                    [ Map.findWithDefault Set.empty key stmtAddedCols
                                    | key <- resolveRelationKeys session catalog src
                                    ]
                            hits =
                                if Set.member oldCol addedHere
                                    then checkRel src
                                    else checkRelCols src [oldCol]
                         in (acc `Set.union` hits, renamedTargets)
            AttachPartitionOp link
                | linkIfExists link && not (Set.null (checkRel (linkParent link))) -> (acc, renamedTargets)
                | otherwise ->
                    (acc `Set.union` checkRel (linkParent link) `Set.union` checkRel (linkChild link), renamedTargets)
            DetachPartitionOp link
                | linkIfExists link && not (Set.null (checkRel (linkParent link))) -> (acc, renamedTargets)
                | otherwise ->
                    (acc `Set.union` checkRel (linkParent link) `Set.union` checkRel (linkChild link), renamedTargets)
            AttachInheritOp link
                | linkIfExists link && not (Set.null (checkRel (linkChild link))) -> (acc, renamedTargets)
                | otherwise ->
                    (acc `Set.union` checkRel (linkParent link) `Set.union` checkRel (linkChild link), renamedTargets)
            DetachInheritOp link
                | linkIfExists link && not (Set.null (checkRel (linkChild link))) -> (acc, renamedTargets)
                | otherwise ->
                    (acc `Set.union` checkRel (linkParent link) `Set.union` checkRel (linkChild link), renamedTargets)
            DropCatalogOp dropOp
                | dropIfExists dropOp -> (acc, renamedTargets)
                | otherwise ->
                    let hits =
                            foldMap
                                (\case DropRelation nr _ -> checkRel nr; _ -> Set.empty)
                                (dropObjects dropOp)
                     in (acc `Set.union` hits, renamedTargets)
            RefreshCatalogOp rf ->
                (acc `Set.union` checkRel (refreshTarget rf), renamedTargets)
            PurgeMariaDBHistoryOp target cutoffReads ->
                ( acc `Set.union` checkRel target `Set.union` foldMap (checkRel . readSource) cutoffReads
                , renamedTargets
                )
            ReadTableCounterOp target ->
                (acc `Set.union` checkRel target, renamedTargets)
            _ -> (acc, renamedTargets)

        checkAlterChange target (hitsAcc, addedCols) = \case
            AddColumn addition ->
                let colDef = columnAdditionDefinition addition
                    colNm = columnName colDef
                    liveCol =
                        any
                            (maybe False (`hasDeclaredColumn` colNm) . lookupRelation catalog)
                            (resolveRelationKeys session catalog target)
                    skipAnchor = columnAdditionIfNotExists addition && liveCol
                    anchor =
                        [ a
                        | not skipAnchor
                        , Just (ColumnAfter a) <- [columnAdditionPosition addition]
                        , Set.notMember a addedCols
                        ]
                    inputs = filter (`Set.notMember` addedCols) (columnValueInputs colDef) ++ anchor
                    fks = [fk | ForeignKeyConstraint fk <- columnAdditionConstraints addition]
                    hits = checkRelCols target inputs `Set.union` foldMap checkForeignKey fks
                 in (hitsAcc `Set.union` hits, Set.insert colNm addedCols)
            DropColumn cd
                | columnDropIfExists cd -> (hitsAcc, addedCols)
                | Set.member (columnDropName cd) addedCols -> (hitsAcc, addedCols)
                | otherwise -> (hitsAcc `Set.union` checkRelCols target [columnDropName cd], addedCols)
            AlterColumn col _ _ mPos _ ->
                let anchor = [a | Just (ColumnAfter a) <- [mPos], Set.notMember a addedCols]
                    cols = [col | Set.notMember col addedCols] ++ anchor
                 in (hitsAcc `Set.union` checkRelCols target cols, addedCols)
            AddConstraint con ->
                let ownCols = filter (`Set.notMember` addedCols) (constraintColumnsOf con)
                    fkHits = case con of
                        ForeignKeyConstraint fk -> checkForeignKey fk
                        _ -> Set.empty
                 in (hitsAcc `Set.union` checkRelCols target ownCols `Set.union` fkHits, addedCols)
            _ -> (hitsAcc, addedCols)

collectLiveDependents :: SessionState -> Catalog -> [CatalogOp] -> [LiveDependent]
collectLiveDependents session catalog ops =
    Set.toAscList (Set.unions (map forOp ops))
    where
        truncatedTargets =
            Set.unions
                [ Set.fromList (resolveRelationKeys session catalog (dataWriteTarget write))
                | WriteDataOp write <- ops
                , TruncateWrite {} <- [dataWriteKind write]
                ]

        expandTruncateTargets onlyFlag targets
            | onlyFlag = targets
            | otherwise =
                targets
                    `Set.union` reachableRelations (partitionChildrenOf session catalog) (Set.toList targets)
                    `Set.union` reachableRelations (childrenOf session catalog) (Set.toList targets)

        allTruncatedWithChildren =
            Set.unions
                [ expandTruncateTargets
                    (dataWriteOnly write)
                    (Set.fromList (resolveRelationKeys session catalog (dataWriteTarget write)))
                | WriteDataOp write <- ops
                , TruncateWrite {} <- [dataWriteKind write]
                ]

        relationDepKind key = case relKind <$> lookupRelation catalog key of
            Just ViewRelation -> DepView
            Just MaterializedViewRelation -> DepMaterializedView
            _ -> DepTable

        fkChildTables key =
            [ owner
            | (_, fkState, fk) <- allForeignKeys catalog
            , let owner = constraintStateTable fkState
            , owner /= key
            , key `elem` foreignKeyParentKeys session catalog owner fk
            ]

        nonOnlyTruncTargets =
            Set.unions
                [ Set.fromList (resolveRelationKeys session catalog (dataWriteTarget write))
                | WriteDataOp write <- ops
                , not (dataWriteOnly write)
                , TruncateWrite {} <- [dataWriteKind write]
                ]

        onlyTruncRoots =
            Set.unions
                [ Set.fromList (resolveRelationKeys session catalog (dataWriteTarget write))
                | WriteDataOp write <- ops
                , dataWriteOnly write
                , TruncateWrite TruncateCascade _ <- [dataWriteKind write]
                ]
                `Set.difference` nonOnlyTruncTargets

        cascadeNeighbors k
            | Set.member k onlyTruncRoots = fkChildTables k
            | otherwise =
                fkChildTables k
                    ++ partitionChildrenOf session catalog k
                    ++ childrenOf session catalog k

        forOp = \case
            WriteDataOp write
                | TruncateWrite behavior _ <- dataWriteKind write ->
                    let targets = Set.fromList (resolveRelationKeys session catalog (dataWriteTarget write))
                        directChildren
                            | dataWriteOnly write = Set.empty
                            | otherwise = childDepsExcluding True targets truncatedTargets True
                        effectiveTargets = expandTruncateTargets (dataWriteOnly write) targets
                        fkImpact
                            | not (sessForeignKeyChecks session) = Set.empty
                            | behavior == TruncateRestrict =
                                Set.fromList
                                    [ LiveDependent DepForeignKey (fkDisplayName fkState fk)
                                    | (_, fkState, fk) <- allForeignKeys catalog
                                    , let owner = constraintStateTable fkState
                                    , Set.notMember owner allTruncatedWithChildren
                                    , let parentKeys = Set.fromList (foreignKeyParentKeys session catalog owner fk)
                                    , not (Set.disjoint parentKeys effectiveTargets)
                                    ]
                            | behavior == TruncateCascade =
                                let cascaded =
                                        reachableRelations
                                            cascadeNeighbors
                                            (Set.toList effectiveTargets)
                                            `Set.difference` allTruncatedWithChildren
                                 in Set.map (\k -> LiveDependent (relationDepKind k) (relationKeyName k)) cascaded
                            | otherwise = Set.empty
                     in directChildren `Set.union` fkImpact
            DropCatalogOp dropOp ->
                let objs = dropObjects dropOp
                    schemaSnapshots = [schemaContents catalog (canonicalSchemaName session n) | DropSchema n <- objs]
                    allSchemaRels =
                        Set.fromList
                            [ k
                            | sc <- schemaSnapshots
                            , k <- contentsRelations sc
                            , Just rel <- [lookupRelation catalog k]
                            , isJust (relDefinition rel)
                            ]
                    allSchemaTypes =
                        Set.fromList
                            [ t
                            | sc <- schemaSnapshots
                            , t <- contentsTypes sc
                            , Just st <- [Map.lookup t (catalogTypes catalog)]
                            , isJust (typeStateDef st)
                            ]
                    allSchemaDomains =
                        Set.fromList
                            [ d
                            | sc <- schemaSnapshots
                            , d <- contentsDomains sc
                            , Just st <- [Map.lookup d (catalogDomains catalog)]
                            , isJust (domainStateDef st)
                            ]
                    droppedRelKeys =
                        allSchemaRels
                            `Set.union` Set.unions
                                [ Set.fromList (resolveRelationKeys session catalog nr)
                                | DropRelation nr _ <- objs
                                ]
                    droppedTypeKeys =
                        allSchemaTypes
                            `Set.union` Set.unions
                                [ Set.fromList (resolveTypeKeys session catalog n)
                                | DropType n <- objs
                                , not (postgresDomainTarget session catalog n)
                                ]
                    droppedDomainKeys =
                        allSchemaDomains
                            `Set.union` Set.unions
                                [ Set.fromList (resolveDomainKeys session catalog n)
                                | obj <- objs
                                , n <- case obj of
                                    DropDomain nm -> [nm]
                                    DropType nm | postgresDomainTarget session catalog nm -> [nm]
                                    _ -> []
                                ]
                    relDeps = depsForTargetKeys True (droppedRelKeys `Set.difference` allSchemaRels) Nothing Set.empty
                    extraDropDeps = Set.unions (map (dropObjectExtraDeps droppedRelKeys droppedTypeKeys droppedDomainKeys) objs)
                 in relDeps `Set.union` extraDropDeps
            RenameOp _ (RenameRelation src _ _) ->
                depsForTarget True src Nothing
            RenameOp _ (RenamePermanentRelation src _ _) ->
                depsForTarget True src Nothing
            RenameOp _ (RenameColumnOp src oldCol _ _) ->
                depsForTarget True src (Just (Set.singleton oldCol))
            AlterTableOp at ->
                let changes = alterTableChanges at
                    targets = Set.fromList (resolveRelationKeys session catalog (alterTableTarget at))
                    affectedCols = Set.fromList (mapMaybe (breakingAlterChange >=> breakingAlterColumn) changes)
                    partitionCols =
                        Set.fromList
                            [ col
                            | Just risk <- map breakingAlterChange changes
                            , col <- case risk of
                                DropColumnRisk c -> [c]
                                ChangeColumnTypeRisk c -> [c]
                                _ -> []
                            ]
                    dropped = Set.fromList [columnDropName c | DropColumn c <- changes]
                    columnDeps
                        | Set.null affectedCols = Set.empty
                        | otherwise =
                            depsForTargetKeys
                                (not (alterTableOnly at))
                                targets
                                (Just affectedCols)
                                (if alterTableOnly at then partitionCols else affectedCols)
                                `Set.union` sqliteDropColumnTriggerDeps targets dropped
                    constraintDeps
                        | sessDefaultRelationSchema session == Just PostgreSQLPublic =
                            let fkDeps' =
                                    Set.fromList
                                        [ LiveDependent DepForeignKey (fkDisplayName fkState fk)
                                        | key <- Set.toList targets
                                        , Just relation <- [lookupRelation catalog key]
                                        , DropConstraint name _ _ <- changes
                                        , ck <- dceDependentConstraints (dropConstraintEffects session catalog key relation name)
                                        , Just (fkState, fk) <- [lookupForeignKey catalog ck]
                                        ]
                                partConstraintDeps =
                                    if any isDropConstraint changes
                                        then Set.map (LiveDependent DepPartition . relationKeyName) (partitionChildKeys targets)
                                        else Set.empty
                             in fkDeps' `Set.union` partConstraintDeps
                        | otherwise = Set.empty
                 in columnDeps `Set.union` constraintDeps
            _ -> Set.empty

        isDropConstraint DropConstraint {} = True
        isDropConstraint _ = False

        depsForTarget :: Bool -> NameRef -> Maybe (Set Ident) -> Set LiveDependent
        depsForTarget includeInherit target mCols =
            depsForTargetKeys
                includeInherit
                (Set.fromList (resolveRelationKeys session catalog target))
                mCols
                (fromMaybe Set.empty mCols)

        depsForTargetKeys :: Bool -> Set RelationKey -> Maybe (Set Ident) -> Set Ident -> Set LiveDependent
        depsForTargetKeys includeInherit targetKeys mCols partCols
            | Set.null targetKeys = Set.empty
            | otherwise =
                Set.unions
                    [ viewDeps targetKeys mCols
                    , fkDeps targetKeys mCols
                    , indexDeps targetKeys mCols
                    , triggerDeps targetKeys mCols
                    , childDeps includeInherit targetKeys (maybe True (const (not (Set.null partCols))) mCols)
                    ]

        partitionChildKeys targetKeys =
            reachableRelations (partitionChildrenOf session catalog) (Set.toList targetKeys)
                `Set.difference` targetKeys

        childDeps includeInherit targetKeys =
            childDepsExcluding includeInherit targetKeys targetKeys

        childDepsExcluding includeInherit targetKeys excluded includePartition =
            let partKeys
                    | includePartition =
                        reachableRelations (partitionChildrenOf session catalog) (Set.toList targetKeys)
                            `Set.difference` excluded
                    | otherwise = Set.empty
                inheritKeys
                    | includeInherit =
                        reachableRelations (childrenOf session catalog) (Set.toList targetKeys)
                            `Set.difference` excluded
                            `Set.difference` partKeys
                    | otherwise = Set.empty
             in Set.map (LiveDependent DepPartition . relationKeyName) partKeys
                    `Set.union` Set.map (LiveDependent DepInheritance . relationKeyName) inheritKeys

        viewDeps targetKeys = viewDepsExcluding targetKeys targetKeys

        viewDepsExcluding targetKeys excluded mCols =
            Set.fromList
                [ LiveDependent kind (relationKeyName relKey)
                | (relKey, rel) <- Map.toAscList (catalogRelations catalog)
                , not (Set.member relKey excluded)
                , viewUsesTarget relKey rel targetKeys mCols
                , Just kind <- [viewKind (relKind rel)]
                ]

        viewKind = \case
            ViewRelation -> Just DepView
            MaterializedViewRelation -> Just DepMaterializedView
            _ -> Nothing

        viewUsesTarget viewKey rel targetKeys mCols
            | sessDefaultRelationSchema session == Just SQLiteMain
            , Just cols <- mCols =
                -- Empty readColumns also represents wildcard or unknown reads;
                -- only the stored row-count proof makes this column-independent.
                not (relKind rel == ViewRelation && (relViewCountsRows rel || relViewHasConstantRowProjection rel))
                    && any
                        (viewReadMatches (storedViewSourceKeys session catalog viewKey rel) targetKeys cols)
                        (relSourceReads rel)
            | otherwise =
                not (Set.disjoint (relSources rel) targetKeys)
                    && maybe
                        True
                        ( \cols -> any (viewReadMatches (resolveRelationKeys session catalog) targetKeys cols) (relSourceReads rel)
                        )
                        mCols

        viewReadMatches resolve targetKeys cols rf =
            let readTargets = Set.fromList (resolve (readSource rf))
                rCols = readColumns rf
             in not (Set.disjoint readTargets targetKeys)
                    && (null rCols || any (`Set.member` cols) rCols)

        fkDeps targetKeys = fkDepsExcluding targetKeys targetKeys

        fkDepsExcluding targetKeys excluded mCols =
            Set.fromList
                [ LiveDependent DepForeignKey (fkDisplayName fkState fk)
                | (_, fkState, fk) <- allForeignKeys catalog
                , let owner = constraintStateTable fkState
                , let parentKeys = Set.fromList (foreignKeyParentKeys session catalog owner fk)
                , let ownerAffected = Set.member owner excluded
                      affectedParents = Set.intersection parentKeys targetKeys
                , case mCols of
                    Nothing -> not (Set.null affectedParents) && not ownerAffected
                    Just cols ->
                        any (\parent -> matchesColumns cols (referencedParentColumns catalog parent fk)) affectedParents
                            || (ownerAffected && matchesColumns cols (foreignKeyChildColumns fk))
                ]

        matchesColumns cols fkCols = null fkCols || any (`Set.member` cols) fkCols

        fkDisplayName fkState fk =
            let owner = relationKeyName (constraintStateTable fkState)
             in case foreignKeyName fk of
                    Just fkIdent -> Name (nameParts owner ++ [fkIdent])
                    Nothing -> owner

        indexDeps targetKeys mCols =
            Set.fromList
                [ LiveDependent DepIndex (indexDisplayName idxKey)
                | targetKey <- Set.toAscList targetKeys
                , Just rel <- [Map.lookup targetKey (catalogRelations catalog)]
                , idxKey <- Set.toAscList (relIndexes rel)
                , Just idx <- [Map.lookup idxKey (catalogIndexes catalog)]
                , indexUsesCols (indexStateColumns idx) mCols
                ]

        indexUsesCols _ Nothing = True
        indexUsesCols idxCols (Just cols) =
            null idxCols || any (`Set.member` cols) idxCols

        indexDisplayName = \case
            NamedIndexKey n -> n
            TableIndexKey rk ident -> Name (nameParts (relationKeyName rk) ++ [ident])

        triggerDeps targetKeys _ =
            Set.fromList
                [ LiveDependent DepTrigger (triggerDisplayName trigKey)
                | targetKey <- Set.toAscList targetKeys
                , Just rel <- [Map.lookup targetKey (catalogRelations catalog)]
                , trigKey <- Set.toAscList (relTriggers rel)
                ]

        sqliteDropColumnTriggerDeps targets columns
            | sessDefaultRelationSchema session /= Just SQLiteMain || Set.null targets || Set.null columns =
                Set.empty
            | otherwise =
                Set.fromList
                    [ LiveDependent DepTrigger (triggerDisplayName trigKey)
                    | (trigKey, trigger) <- Map.toAscList (catalogTriggers catalog)
                    , let sourceReads = Map.restrictKeys (sqliteTriggerValidationSources session catalog trigger) targets
                    , not (all (Set.disjoint columns) sourceReads)
                    ]

        triggerDisplayName = \case
            NamedTriggerKey n -> n
            TableTriggerKey rk ident -> Name (nameParts (relationKeyName rk) ++ [ident])

        dropObjectExtraDeps droppedRels droppedTypes droppedDomains = \case
            DropSchema name -> schemaDependents droppedRels droppedTypes droppedDomains name
            DropSequence nr ->
                Set.unions
                    [ sequenceDependents seqKey droppedRels
                    | seqKey <- resolveSequenceKeys session catalog nr
                    ]
            DropType name
                | postgresDomainTarget session catalog name ->
                    Set.unions
                        [ domainDependents dKey droppedRels droppedTypes droppedDomains
                        | dKey <- resolveDomainKeys session catalog name
                        , Map.member dKey (catalogDomains catalog)
                        ]
                | otherwise ->
                    Set.unions
                        [ typeDependents tKey droppedRels droppedTypes droppedDomains
                        | tKey <- resolveTypeKeys session catalog name
                        , Map.member tKey (catalogTypes catalog)
                        ]
            DropDomain name ->
                Set.unions
                    [ domainDependents dKey droppedRels droppedTypes droppedDomains
                    | dKey <- resolveDomainKeys session catalog name
                    , Map.member dKey (catalogDomains catalog)
                    ]
            _ -> Set.empty

        schemaDependents droppedRels droppedTypes droppedDomains name =
            let sKey = canonicalSchemaName session name
                contents = schemaContents catalog sKey
                liveRels =
                    [ k
                    | k <- contentsRelations contents
                    , Just rel <- [lookupRelation catalog k]
                    , isJust (relDefinition rel)
                    ]
                liveRelSet = Set.fromList liveRels
                liveSeqs =
                    [ k
                    | k <- contentsSequences contents
                    , Just st <- [Map.lookup k (catalogSequences catalog)]
                    , isJust (sequenceDefinition st)
                    ]
                liveTypes =
                    [ t
                    | t <- contentsTypes contents
                    , Just st <- [Map.lookup t (catalogTypes catalog)]
                    , isJust (typeStateDef st)
                    ]
                liveDomains =
                    [ d
                    | d <- contentsDomains contents
                    , Just st <- [Map.lookup d (catalogDomains catalog)]
                    , isJust (domainStateDef st)
                    ]
                memberDeps =
                    Set.fromList
                        ( [LiveDependent (relationDepKind k) (relationKeyName k) | k <- liveRels]
                            ++ [LiveDependent DepSequence (sequenceKeyName k) | k <- liveSeqs]
                            ++ [LiveDependent DepType t | t <- liveTypes]
                            ++ [LiveDependent DepDomain d | d <- liveDomains]
                            ++ [LiveDependent DepMacro (relationKeyName k) | (_, k) <- contentsMacros contents]
                        )
                excludedRels = liveRelSet `Set.union` droppedRels
                excludedTypes = Set.fromList liveTypes `Set.union` droppedTypes
                excludedDomains = Set.fromList liveDomains `Set.union` droppedDomains
                externalRelDeps =
                    Set.unions
                        [ viewDepsExcluding liveRelSet excludedRels Nothing
                        , fkDepsExcluding liveRelSet excludedRels Nothing
                        , childDepsExcluding True liveRelSet excludedRels True
                        ]
                externalTypeDeps =
                    Set.unions
                        [ typeDependents t excludedRels excludedTypes excludedDomains
                        | t <- liveTypes
                        ]
                externalDomainDeps =
                    Set.unions
                        [ domainDependents d excludedRels excludedTypes excludedDomains
                        | d <- liveDomains
                        ]
                externalSeqDeps =
                    Set.unions
                        [ sequenceDependents k excludedRels
                        | k <- liveSeqs
                        ]
             in Set.unions [memberDeps, externalRelDeps, externalTypeDeps, externalDomainDeps, externalSeqDeps]

        sequenceDependents seqKey excludedRels =
            case Map.lookup seqKey (catalogSequences catalog) of
                Nothing -> Set.empty
                Just seqState ->
                    let owners
                            | sessDefaultRelationSchema session == Just PostgreSQLPublic
                            , Just origin <- sequenceOrigin seqState =
                                let matches (EarlyPgSequenceOrigin _ old) = old == origin
                                    matches _ = False
                                    usesSeq rel =
                                        any (any matches) (relBoundDefaultSequences rel)
                                            || (Set.null (relSchemaWrites rel) && any (any matches) (relPossibleDefaultSequences rel))
                                 in [ rk
                                    | (rk, rel) <- Map.toAscList (catalogRelations catalog)
                                    , Set.notMember rk excludedRels
                                    , usesSeq rel
                                    ]
                            | sessDefaultRelationSchema session == Just DuckDBMain
                            , Just gen <- sequenceDefinition seqState =
                                filter (`Set.notMember` excludedRels) (duckDBSequenceDefaultOwners session catalog seqKey gen)
                            | otherwise = []
                     in Set.fromList [LiveDependent (relationDepKind rk) (relationKeyName rk) | rk <- owners]

        typeDependents tKey excludedRels excludedTypes excludedDomains =
            let depTypes =
                    [ LiveDependent DepType t
                    | (t, st) <- Map.toAscList (catalogTypes catalog)
                    , t /= tKey
                    , Set.notMember t excludedTypes
                    , Set.member tKey (typeStateDepTypes st)
                    ]
                depDomains =
                    [ LiveDependent DepDomain d
                    | (d, st) <- Map.toAscList (catalogDomains catalog)
                    , Set.notMember d excludedDomains
                    , Set.member tKey (domainStateDepTypes st)
                    ]
                depRels =
                    [ LiveDependent (relationDepKind rk) (relationKeyName rk)
                    | (rk, rel) <- Map.toAscList (catalogRelations catalog)
                    , Set.notMember rk excludedRels
                    , sessDefaultRelationSchema session /= Just DuckDBMain || Set.null (relSchemaWrites rel)
                    , Set.member tKey (relTableTypes rel)
                        || any (Set.member tKey) (Map.elems (relColumnTypes rel))
                    ]
             in Set.fromList (depTypes ++ depDomains ++ depRels)

        domainDependents dKey excludedRels excludedTypes excludedDomains =
            let depTypes =
                    [ LiveDependent DepType t
                    | (t, st) <- Map.toAscList (catalogTypes catalog)
                    , Set.notMember t excludedTypes
                    , Set.member dKey (typeStateDepDomains st)
                    ]
                depDomains =
                    [ LiveDependent DepDomain d
                    | (d, st) <- Map.toAscList (catalogDomains catalog)
                    , d /= dKey
                    , Set.notMember d excludedDomains
                    , Set.member dKey (domainStateDepDomains st)
                    ]
                depRels =
                    [ LiveDependent (relationDepKind rk) (relationKeyName rk)
                    | (rk, rel) <- Map.toAscList (catalogRelations catalog)
                    , Set.notMember rk excludedRels
                    , Set.member dKey (relTableDomains rel)
                        || any (Set.member dKey) (Map.elems (relColumnDomains rel))
                    ]
             in Set.fromList (depTypes ++ depDomains ++ depRels)
