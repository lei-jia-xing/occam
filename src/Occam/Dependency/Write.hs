{-# LANGUAGE OverloadedLabels #-}

-- | Reads, data writes, triggers, sequences, foreign-key cascades, refresh.
module Occam.Dependency.Write (
    processRead,
    processReadWith,
    processMacroCall,
    DmlTag (..),
    dmlTagFor,
    eventMatches,
    matchingTriggers,
    processDataWrite,
    registerInsertRoute,
    processHistoryPurge,
    writeRelation,
    addViewWriteBarriers,
    transitiveSources,
    expandTrigger,
    processTriggerEffect,
    mayAllocateMySQLLastInsertId,
    processDmlEvent,
    processSequenceWrite,
    processMariaSequenceUse,
    processPossiblePgAdvance,
    processColumnDefaults,
    applyForeignKeys,
    applyChildChecks,
    applyParentActions,
    applyWriteState,
    processRefresh,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.State.Strict (State, execState, get, modify')
import Data.Foldable qualified as Foldable
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (
    ColumnConflictEffect (..),
    ColumnReadInput (..),
    ColumnReadTiming (..),
    ColumnStorageFeature (AutoUpdateOnRowChange),
    ConflictAction (..),
    Constraint (CheckConstraint, ColumnConflictConstraint),
    DataWrite (..),
    DeleteScope (..),
    DmlEvent (..),
    DmlOutput (..),
    DuckMacroCall,
    ExplicitWriteTargetGroup (..),
    ForeignKey (..),
    Ident (..),
    InsertColumnOrder (..),
    MaterializedViewPopulation (..),
    MergeArm (..),
    Name (..),
    NameRef (..),
    ReadFact (..),
    ReadMode (..),
    ReferentialAction (..),
    RefreshOp (..),
    RelationKind (..),
    SequenceWrite (..),
    SqliteErrorPolicy (..),
    SqliteNullPolicy (..),
    SqliteVirtualModule (..),
    TruncateBehavior (..),
    TruncateIdentity (..),
    UpdateScope (..),
    ViewReadEffect (..),
    WriteKind (..),
    foreignKeyChildColumns,
    mergeArmColumns,
    nameParts,
    nameText,
    populationReadMode,
    scanOrderReadCandidate,
    sqliteLiveDatabaseSource,
    temporalConstraint,
    temporalKey,
    usesDeclaredConflicts,
 )
import Occam.Core.Semantics (
    BarrierReason (..),
    BarrierScope (..),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    DefaultSelection (..),
    ScopedBarrier (..),
    SuppliedColumns (..),
    TriggerBody (..),
    TriggerEffect (..),
    TriggerEvent (..),
    TriggerTiming (..),
    ViewSourceBinding (BindViewRelations),
    userVariableReadBarrier,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Barrier (
    historySensitiveInputBarriers,
    relationSchemaBarrierKeys,
    relationTouchKeys,
    sequenceTouchKeys,
    touchersForBarrier,
    triggerTouchKeys,
 )
import Occam.Dependency.DuckMacro (callMacro)
import Occam.Dependency.Query (
    allForeignKeys,
    childrenOf,
    coupledWriteColumns,
    detachedKeyDeps,
    duckDBUpdateOrderImpact,
    exactReleasedRelationStillVacant,
    foreignKeyParentKeys,
    missingConcurrentRefreshIndex,
    partitionChildrenOf,
    possibleRowidAliases,
    referencedParentColumns,
    relationAndAncestors,
    relationColumnWriteDeps,
    relationDefinitionDeps,
    relationNameDeps,
    relationReadDeps,
    relationReadDepsIn,
    relationTargetDeps,
    relationWriteDeps,
    sequenceAccessDeps,
    sequenceAccessDepsWith,
    sqliteEponymousHeaderDeps,
    sqliteEponymousHeaderField,
    sqliteExactRelationSlotHasIndex,
    sqliteExplicitSlot,
    sqlitePhysicalKeyColumns,
    storedViewSourceKeys,
    storedViewSourceKeysIn,
    storedWriteColumns,
    viewSourceRequirementsIn,
    viewSourcesBound,
 )
import Occam.Dependency.Resolve (
    boundDuckDBDefaultSequence,
    duckViewOwnerNames,
    possibleDuckRelationOwner,
    relationFallbackKey,
    resolveRelationKeys,
    resolveSequenceKeys,
    resolveViewSourceKeys,
    sequenceFallbackKey,
    tableSequenceOwner,
    viewScope,
 )
import Occam.Dependency.Session (applySessionEffects)
import Occam.Dependency.State (
    BarrierKey (..),
    Catalog (..),
    ConstraintKey,
    ConstraintState (..),
    ConstraintTimingOverrides (..),
    DefaultSequenceAccess (..),
    DefaultSequenceBinding (..),
    DependencyWitness (..),
    Eval (..),
    OwnedKey (OwnedSequence),
    RelationKey (..),
    RelationState (..),
    RuleEffect (..),
    RuleRead (..),
    RuleRoute (..),
    ScanState (scanCatalogChanges, scanTransactions),
    SequenceKey (..),
    SequenceState (..),
    SessionState (..),
    TriggerKey,
    TriggerState (..),
    TxFrame (frameCatalog),
    addBarrier,
    addDeps,
    addTouches,
    addWitnessedDeps,
    ambiguousMutation,
    columnsWithStorageFeature,
    declaredColumnOrder,
    definedRelationKind,
    duckDBDeclaredColumns,
    duckDBOutputOrder,
    duckDBReadOnlyCatalogBarrier,
    duckDBReadOnlyRelationBarrier,
    duckDBWritableOrder,
    effectiveNamespacePrefix,
    insertRelation,
    isTableCounter,
    lookupRelation,
    modifyCatalog,
    nameLast,
    newRelation,
    relColumns,
    sqliteDeclaredColumns,
    viewInsertRoutes,
    writeSignature,
 )
import Occam.Dependency.State.Catalog (storageProofCurrent, triggerOrigins)
import Optics.Core ((%~), (&))

-- Write-state application.
-- Online transitive reduction: before 'writeRelation' applies 'applyWriteState',
-- 'relationWriteDeps' emits direct edges from @sid@ to all prior
-- @relCardinalityWrites@ (for INSERT, MERGE via @relDataWrites@ superset, and
-- filtered DELETE) and to all prior @relColumnWrites@ of each written column
-- (for filtered UPDATE). Replacing those frontier sets with @Set.singleton sid@
-- therefore preserves exact transitive reachability ('backwardSlice',
-- 'closeSet', 'isValidClosure') while reducing O(N^2) write cliques to O(N)
-- chains. @relDataWrites@ is intentionally preserved untouched so direct-edge
-- queries on @ReadData@ retain every contributing write.
applyWriteState :: StatementId -> WriteKind -> [Ident] -> RelationState -> RelationState
applyWriteState sid (InsertWrite _) _ relation =
    relation
        { relDataWrites = Set.insert sid (relDataWrites relation)
        , relCardinalityWrites = Set.singleton sid
        }
applyWriteState sid MergeWrite {} _ relation =
    relation
        { relDataWrites = Set.insert sid (relDataWrites relation)
        , relCardinalityWrites = Set.singleton sid
        }
applyWriteState sid (DeleteWrite DeleteAllRows) _ relation =
    relation
        { relDataWrites = Set.singleton sid
        , relCardinalityWrites = Set.singleton sid
        , relScanOrderWrites = Set.empty
        , relColumnWrites = Map.empty
        }
applyWriteState sid (DeleteWrite _) _ relation =
    relation
        { relDataWrites = Set.insert sid (relDataWrites relation)
        , relCardinalityWrites = Set.singleton sid
        }
applyWriteState sid (UpdateWrite _) [] relation =
    relation {relDataWrites = Set.insert sid (relDataWrites relation)}
applyWriteState sid (UpdateWrite _) columns relation =
    relation {relColumnWrites = insertColumnWrites sid changed (relColumnWrites relation)}
    where
        changed = columns ++ Set.toList (columnsWithStorageFeature relation AutoUpdateOnRowChange)
applyWriteState sid TruncateWrite {} _ relation =
    relation
        { relDataWrites = Set.singleton sid
        , relCardinalityWrites = Set.singleton sid
        , relScanOrderWrites = Set.empty
        , relColumnWrites = Map.empty
        }

insertColumnWrites ::
    StatementId -> [Ident] -> Map.Map Ident (Set StatementId) -> Map.Map Ident (Set StatementId)
insertColumnWrites sid columns current =
    Foldable.foldl' (\m column -> Map.insert column (Set.singleton sid) m) current columns

-- Reads

-- | Record dependency edges and touch keys generated by a 'ReadFact'.
processRead :: Eval -> ReadFact -> Eval
processRead = processReadWith Nothing resolveRelationKeys

-- A macro expansion mutates sequence provenance at the invoking statement,
-- never at CREATE. Stored views and direct calls share this execution path.
processMacroCall :: ReadMode -> DuckMacroCall -> Eval -> Eval
processMacroCall = processMacroCallIn Nothing

processMacroCallIn :: Maybe RelationKey -> ReadMode -> DuckMacroCall -> Eval -> Eval
processMacroCallIn scope = callMacro readInput write replay scope
    where
        readInput = case scope of
            Nothing -> processRead
            Just owner -> processReadWith (Just owner) (scopedInputs owner)
        -- Use the established relation resolver, plus known owner candidates
        -- for attached catalogs. Scope never changes the live session.
        scopedInputs owner session catalog ref =
            Set.toList $
                Set.fromList
                    ( resolveViewSourceKeys owner session catalog ref
                        ++ [ key
                           | name <- duckViewOwnerNames (Just owner) ref
                           , let key = RelationKey False name
                           , Map.member key (catalogRelations catalog)
                           ]
                    )
        write current effect = case scope of
            Nothing -> execState (processSequenceWrite (evalCurrentStatement current) effect) current
            Just _ -> replayViewSequence scope ReadData (sequenceWriteTarget effect) (Just effect) current
        replay mode current effect = replayViewReadEffect Set.empty mode current (scope, effect)

-- Binding a DuckDB view can re-infer its output type from a live variable.
-- Do not execute a deferred sequence write merely to describe that type.
replayStoredReadEffect :: ReadMode -> Eval -> ViewReadEffect -> Eval
replayStoredReadEffect = replayReadEffect Set.empty

replayReadEffect :: Set ReadFact -> ReadMode -> Eval -> ViewReadEffect -> Eval
replayReadEffect seen mode current effect = replayViewReadEffect seen mode current (Nothing, effect)

replayViewReadEffect ::
    Set ReadFact -> ReadMode -> Eval -> (Maybe RelationKey, ViewReadEffect) -> Eval
replayViewReadEffect seen mode current (scope, effect) = case effect of
    ReadDuckVariable name -> addBarrier (userVariableReadBarrier name) current
    ExpandDuckMacro call -> processMacroCallIn scope mode call current
    ReadDuckSequence ref -> replayViewSequence scope mode ref Nothing current
    WriteStoredSequence write ->
        replayViewSequence scope mode (sequenceWriteTarget write) (Just write) current
    ObserveStoredRelation fact
        | Set.member fact seen -> current
        | otherwise -> processReadFrom (Set.insert fact seen) Nothing resolveRelationKeys current fact
    ObserveLiveCatalog
        | mode == ReadSchema -> current
        | otherwise -> addDeps (evalPriorCatalogChanges current) current
    SamplePhysicalOrder
        | mode == ReadSchema -> current
        | otherwise -> addBarrier (ScopedBarrier GlobalScope DuckDBSampleOrderBarrier Nothing) current

-- A permanent DuckDB view first tries its own schema (and main) before
-- the reader's search path; temporary views inherit their enclosing view.
-- Keep all known candidates rather than assert an exact binding through
-- possible catalog or session failures. Sequence lookup is separate from
-- relation lookup: a view and a sequence can share a name.
replayViewSequence ::
    Maybe RelationKey -> ReadMode -> NameRef -> Maybe SequenceWrite -> Eval -> Eval
replayViewSequence scope mode ref write current =
    case bindings of
        [] ->
            addBarrier
                (ScopedBarrier GlobalScope UnsupportedExpressionBarrier (Just "unresolved stored DuckDB sequence"))
                withReleases
        _ -> Foldable.foldl' apply withReleases bindings
    where
        session = evalSession current
        catalog = evalCatalog current
        -- Use the stored owner's canonical schema/catalog key directly;
        -- passing a local-schema spelling back through the reader's binder
        -- can reinterpret it in the wrong attached catalog.
        scopedCandidates =
            [(NameRef name False, SequenceKey False name) | name <- duckViewOwnerNames scope ref]
        candidates = scopedCandidates ++ [(ref, key) | key <- resolveSequenceKeys session catalog ref]
        bindings =
            [ (candidate, key)
            | (candidate, key) <- candidates
            , isJust (Map.lookup key (catalogSequences catalog) >>= sequenceDefinition)
            ]
        releaseKeys =
            map snd candidates
                ++ [sequenceFallbackKey session ref {nameRefTemp = temporary} | temporary <- [nameRefTemp ref, True]]
        withReleases =
            addDeps
                ( Set.fromList
                    [ sid
                    | key <- releaseKeys
                    , Just sid <- [Map.lookup (OwnedSequence key) (catalogOwnedReleases catalog)]
                    ]
                )
                current
        apply eval (candidate, key)
            | mode /= ReadSchema
            , Just effect <- write =
                execState
                    (writeResolvedSequence (evalCurrentStatement eval) effect {sequenceWriteTarget = candidate} key)
                    eval
            | otherwise =
                let fact = ReadFact candidate (if mode == ReadSchema then ReadSchema else ReadData) [] False
                 in applySequenceReads catalog fact [key] eval

{- | Pruning changes history, not the live row frontier. Its target touch
lets later temporal scans retain it. No ordinary DELETE event is emitted.
For a cutoff that may see the target (including through an unresolved or
view source), MariaDB can take a different path and fire DELETE triggers.
Temporal touches do not themselves roll back, so retain in-transaction
purges together with transaction controls conservatively.
-}
processHistoryPurge :: ScanState -> NameRef -> [ReadFact] -> Eval -> Eval
processHistoryPurge scan target cutoffReads eval
    | evalTransactionActive eval = fence "history purge inside a transaction"
    | [key] <- resolveRelationKeys session catalog target
    , Just rel <- lookupRelation catalog key
    , relKind rel == TableRelation
    , Set.null (relSchemaWrites rel) =
        if all (distinctPhysicalRead key) cutoffReads
            then addDeps (touchersForBarrier scan (RelationBarrierKey key)) withTarget
            else fence "cutoff may read the purge target and activate ordinary delete triggers"
    | otherwise = fence "unresolved physical target or schema changes in history purge"
    where
        session = evalSession eval
        catalog = evalCatalog eval
        withTarget =
            processRead
                (Foldable.foldl' processRead eval cutoffReads)
                (ReadFact target ReadSchema [] False)
        distinctPhysicalRead key readFact =
            case resolveRelationKeys session catalog (readSource readFact) of
                [source]
                    | source /= key
                    , Just rel <- lookupRelation catalog source ->
                        relKind rel == TableRelation
                _ -> False
        fence detail =
            addBarrier (ScopedBarrier GlobalScope MariaDBDeleteHistoryBarrier (Just detail)) withTarget

-- | Apply relation read dependencies in resolver order.
applyRelationReads ::
    Maybe RelationKey ->
    (Catalog -> NameRef -> [RelationKey]) ->
    SessionState ->
    Catalog ->
    ReadFact ->
    [RelationKey] ->
    Eval ->
    Eval
applyRelationReads enclosing resolve session catalog readFact relationKeys eval =
    Foldable.foldl'
        ( \current key ->
            let inputs =
                    relationReadDepsIn
                        enclosing
                        session
                        catalog
                        key
                        (readMode readFact)
                        (readColumns readFact)
                        (readOnly readFact)
                names = relationNameDeps resolve catalog key (readSource readFact)
                bound = NameRef (relationKeyName key) (relationKeyTemp key)
             in addTouches
                    (relationTouchKeys key)
                    ( addWitnessedDeps
                        (inputs `Set.union` names)
                        [ (RelationNameWitness bound, names)
                        , (RelationReadWitness bound (readMode readFact) (readColumns readFact), inputs)
                        ]
                        current
                    )
        )
        eval
        relationKeys

sqliteLiveSource :: SessionState -> NameRef -> Bool
sqliteLiveSource session ref =
    sessDefaultRelationSchema session == Just SQLiteMain
        && maybe False sqliteLiveDatabaseSource (nameLast (nameRefName ref))

-- Ordinary views sample physical order or observe the live catalog at the
-- point of use. Materialized views are snapshots; do not follow them.
liveRelationReadEffects ::
    Maybe RelationKey ->
    SessionState ->
    Catalog ->
    ReadFact ->
    [RelationKey] ->
    Set (Maybe RelationKey, ViewReadEffect)
liveRelationReadEffects _ session _ ReadFact {readMode = ReadSchema} _ | sessDefaultRelationSchema session /= Just DuckDBMain = Set.empty
liveRelationReadEffects parent session catalog fact keys = go Set.empty [(parent, key, requested) | key <- keys]
    where
        requested
            | readMode fact `elem` [ReadSchema, ReadRowCount, ReadRowExistence] = Just Set.empty
            | null (readColumns fact) = Nothing
            | otherwise = Just (Set.fromList (readColumns fact))
        go _ [] = Set.empty
        go seen (entry@(enclosing, key, columns) : rest)
            | Set.notMember entry seen
            , Just rel <- lookupRelation catalog key = case relKind rel of
                ViewRelation ->
                    let sources = viewSourceRequirementsIn enclosing session catalog key rel columns
                        next = [(viewScope enclosing key, source, needed) | (source, needed) <- Map.toList sources]
                        mayObserveDatabase source =
                            let ref = readSource source
                                bound = storedViewSourceKeysIn enclosing session catalog key rel ref
                             in maybe False sqliteLiveDatabaseSource (nameLast (nameRefName ref)) && not (any liveShadow bound)
                        liveShadow k = case lookupRelation catalog k of
                            Nothing -> False
                            Just bound
                                | relationKeyTemp k
                                , Just change <- sessSqliteTempStoreChange session ->
                                    maybe False (> change) (relDefinition bound)
                                | otherwise -> True
                        effects
                            | sessDefaultRelationSchema session == Just SQLiteMain
                            , any mayObserveDatabase (relSourceReads rel) =
                                Set.insert ObserveLiveCatalog (relDeferredReadEffects rel)
                            | otherwise = relDeferredReadEffects rel
                        scopeEffect effect = case effect of
                            ExpandDuckMacro {} -> (viewScope enclosing key, effect)
                            ReadDuckSequence {} -> (viewScope enclosing key, effect)
                            WriteStoredSequence {} -> (viewScope enclosing key, effect)
                            _ -> (Nothing, effect)
                     in Set.union (Set.map scopeEffect effects) (go (Set.insert entry seen) (next ++ rest))
                TableRelation ->
                    let effects
                            | relProvenLocalStorage rel && not (storageProofCurrent catalog rel) =
                                Set.singleton ObserveLiveCatalog
                            | otherwise = relDeferredReadEffects rel
                        selected = fromMaybe (Map.keysSet (relColumnReadEffects rel)) columns
                        virtual
                            | Map.null (relColumnReadEffects rel) = Set.empty
                            | otherwise = columnEffects rel OnRead selected
                        scoped effect
                            | sessDefaultRelationSchema session == Just DuckDBMain = (Just key, effect)
                            | otherwise = (Nothing, effect)
                     in Set.unions [Set.map (Nothing,) effects, Set.map scoped virtual, go seen rest]
                _ -> go seen rest
            | otherwise = go seen rest

-- | Apply sequence read dependencies after relation reads.
applySequenceReads :: Catalog -> ReadFact -> [SequenceKey] -> Eval -> Eval
applySequenceReads catalog readFact sequenceKeys eval =
    Foldable.foldl'
        ( \current key ->
            addTouches
                (sequenceTouchKeys key)
                ( addDeps
                    (sequenceAccessDeps (evalSession eval) catalog (readSource readFact) key (readMode readFact))
                    current
                )
        )
        eval
        sequenceKeys

-- | Barriers inherited from unresolved sources of directly read views.
unresolvedReadBarriers :: SessionState -> Catalog -> ReadFact -> [RelationKey] -> [ScopedBarrier]
unresolvedReadBarriers session catalog readFact relationKeys =
    [ ScopedBarrier
        (RelationScope reference)
        UnresolvedViewSourceBarrier
        (Just ("unresolved source of " <> nameText (nameRefName (readSource readFact))))
    | key <- relationKeys
    , Just relation <- [Map.lookup key (catalogRelations catalog)]
    , relKind relation == ViewRelation
    , reference <- Set.toList (relUnresolvedSources relation)
    , viewSourcesBound session (relKind relation)
        || null
            [ sourceKey
            | sourceKey <- resolveViewSourceKeys key session catalog reference
            , Map.member sourceKey (catalogRelations catalog)
            ]
    ]

{- | Scans of ordinary views also scan their live sources. A materialized
view is a snapshot: a scan never reaches through it to its definition.
-}
unpopulatedReadSources :: Catalog -> ReadMode -> [RelationKey] -> Set RelationKey
unpopulatedReadSources _ ReadSchema _ = Set.empty
unpopulatedReadSources catalog _ keys = go Set.empty keys
    where
        go _ [] = Set.empty
        go seen (key : rest)
            | Set.member key seen = go seen rest
            | otherwise =
                let seen' = Set.insert key seen
                 in case lookupRelation catalog key of
                        Just relation
                            | relViewPopulation relation == Just ViewUnpopulated ->
                                Set.insert key (go seen' rest)
                            | relKind relation == ViewRelation ->
                                go seen' (Set.toList (relSources relation) ++ rest)
                        _ -> go seen' rest

populationBarrier :: RelationKey -> Text -> ScopedBarrier
populationBarrier key detail =
    ScopedBarrier
        (RelationScope (NameRef (relationKeyName key) (relationKeyTemp key)))
        MaterializedViewPopulationBarrier
        (Just detail)

-- | Append inherited barriers in their existing extraction order.
addReadBarriers :: [ScopedBarrier] -> Eval -> Eval
addReadBarriers barriers eval = Foldable.foldl' (flip addBarrier) eval barriers

-- An unbound name can be a generated sequence, or an unbound write
-- can allocate through an owner we failed to resolve. Never synthesize
-- a sequence name from table/column spellings: PostgreSQL may truncate,
-- disambiguate or explicitly override it.
protectUnboundOwner :: Eval -> Eval
protectUnboundOwner eval
    | not (all isTableCounter (Map.keys (catalogOwnedSequenceWrites catalog))) =
        addBarrier
            ( ScopedBarrier
                GlobalScope
                UnmodeledSequenceOwnershipBarrier
                (Just "unresolved access may observe a PostgreSQL owned sequence")
            )
            eval
    | otherwise = eval
    where
        catalog = evalCatalog eval

-- | Fence a read whose relation and sequence references resolve to nothing.
finishRead :: SessionState -> [RelationKey] -> [SequenceKey] -> ReadFact -> Eval -> Eval
finishRead session relationKeys sequenceKeys readFact eval
    | null relationKeys && null sequenceKeys =
        let fallbackKey = relationFallbackKey session (readSource readFact)
         in addTouches
                (RelationBarrierKey fallbackKey : relationSchemaBarrierKeys fallbackKey)
                (protectUnboundOwner (addDeps headerDeps observed))
    | otherwise = eval
    where
        observed
            | readMode readFact /= ReadSchema
            , sqliteLiveSource session (readSource readFact) =
                addDeps (evalPriorCatalogChanges eval) eval
            | readMode readFact /= ReadSchema
            , Just (_, field) <- sqliteEponymousHeaderField session (readSource readFact)
            , Set.member field (sessSqlitePossibleAliasedHeaders session) =
                eval {evalNeedsReplayPrefix = True}
            | otherwise = eval
        headerDeps
            | readMode readFact == ReadSchema = Set.empty
            | otherwise = sqliteEponymousHeaderDeps session (evalCatalog eval) (readSource readFact)

-- | Variant of 'processRead' parameterized by custom relation-key resolution (used by views).
processReadWith ::
    Maybe RelationKey ->
    (SessionState -> Catalog -> NameRef -> [RelationKey]) ->
    Eval ->
    ReadFact ->
    Eval
processReadWith = processReadFrom Set.empty

processReadFrom ::
    Set ReadFact ->
    Maybe RelationKey ->
    (SessionState -> Catalog -> NameRef -> [RelationKey]) ->
    Eval ->
    ReadFact ->
    Eval
processReadFrom seen enclosing resolveRelKeys eval readFact =
    let session = evalSession eval
        catalog = evalCatalog eval
        relationKeys =
            filter
                (`Map.member` catalogRelations catalog)
                (resolveRelKeys session catalog (readSource readFact))
        sequenceKeys =
            filter
                (`Map.member` catalogSequences catalog)
                (resolveSequenceKeys session catalog (readSource readFact))
        viewEffects = liveRelationReadEffects enclosing session catalog readFact relationKeys
        ref = readSource readFact
        mayVisitTemp = case nameRefName ref of
            Name [_] -> True
            Name [Ident "temp", _] -> True
            _ -> nameRefTemp ref
        -- A storage change can destroy a shadowing TEMP table. A repeated or
        -- failed change can leave it alive. Neither binding is certain here.
        observed
            | mayVisitTemp
            , isJust (sessSqliteTempStoreChange session)
            , isJust (sqliteEponymousHeaderField session ref)
                || sqliteLiveSource session ref =
                eval {evalNeedsReplayPrefix = True}
            | otherwise = eval
     in Foldable.foldl' (replayViewReadEffect seen (readMode readFact)) observed viewEffects
            & applyRelationReads enclosing (resolveRelKeys session) session catalog readFact relationKeys
            & applySequenceReads catalog readFact sequenceKeys
            & addReadBarriers (historySensitiveInputBarriers enclosing session catalog readFact relationKeys)
            & addReadBarriers (unresolvedReadBarriers session catalog readFact relationKeys)
            & addReadBarriers
                [ populationBarrier key "scan of an unpopulated materialized view"
                | sessViewSourceBinding session == BindViewRelations
                , key <- Set.toList (unpopulatedReadSources catalog (readMode readFact) relationKeys)
                ]
            & finishRead session relationKeys sequenceKeys readFact

{- | Replay a read whose relation was bound earlier, as by CREATE RULE.
Use the bound key, never the current spelling, but otherwise apply the
effects of 'processRead', including its history-sensitive barriers.
-}
processBoundRead :: RelationKey -> ReadFact -> Eval -> Eval
processBoundRead key readFact eval =
    let session = evalSession eval
        catalog = evalCatalog eval
        keys = [key | Map.member key (catalogRelations catalog)]
        viewEffects = liveRelationReadEffects Nothing session catalog readFact keys
     in Foldable.foldl' (replayViewReadEffect Set.empty (readMode readFact)) eval viewEffects
            & applyRelationReads Nothing (\_ _ -> keys) session catalog readFact keys
            & addReadBarriers (historySensitiveInputBarriers Nothing session catalog readFact keys)
            & addReadBarriers (unresolvedReadBarriers session catalog readFact keys)
            & addReadBarriers
                [ populationBarrier k "scan of an unpopulated materialized view"
                | sessViewSourceBinding session == BindViewRelations
                , k <- Set.toList (unpopulatedReadSources catalog (readMode readFact) keys)
                ]

-- Trigger matching

-- | Normalized DML operation discriminant used for trigger firing lookup.
data DmlTag
    = TagInsert
    | TagUpdate ![Ident]
    | TagDelete
    | TagMerge
    | TagTruncate
    deriving (Eq, Show)

-- | Derive the 'DmlTag' corresponding to a 'WriteKind' and written column list.
dmlTagFor :: WriteKind -> [Ident] -> DmlTag
dmlTagFor kind columns =
    case kind of
        InsertWrite _ -> TagInsert
        UpdateWrite _ -> TagUpdate columns
        DeleteWrite _ -> TagDelete
        MergeWrite {} -> TagMerge
        TruncateWrite {} -> TagTruncate

-- | Determine whether a DML operation tag can fire a trigger event specification.
eventMatches :: DmlTag -> TriggerEvent -> Bool
eventMatches tag event =
    case (tag, event) of
        (TagInsert, TriggerInsert) -> True
        -- Match the written SET names; different names for the same
        -- SQLite rowid do not make these filters equivalent.
        (TagUpdate columns, TriggerUpdate triggerColumns) ->
            null columns
                || null triggerColumns
                || not (Set.null (Set.intersection (Set.fromList columns) (Set.fromList triggerColumns)))
        (TagDelete, TriggerDelete) -> True
        -- A MERGE may execute INSERT, UPDATE, and DELETE actions, so it may
        -- fire any of those trigger events.
        (TagMerge, TriggerInsert) -> True
        (TagMerge, TriggerUpdate _) -> True
        (TagMerge, TriggerDelete) -> True
        (TagTruncate, TriggerTruncate) -> True
        _ -> False

-- | Return all triggers attached to @key@ that may fire on the given 'DmlTag'.
matchingTriggers :: Catalog -> RelationKey -> DmlTag -> [(TriggerKey, TriggerState)]
matchingTriggers catalog key tag =
    case lookupRelation catalog key of
        Nothing -> []
        Just relation ->
            [ (triggerKey, trigger)
            | triggerKey <- Set.toList (relTriggers relation)
            , Just trigger <- [Map.lookup triggerKey (catalogTriggers catalog)]
            , any (eventMatches tag) (triggerStateEvents trigger)
            , triggerStateTiming trigger /= TriggerInsteadOf
                || relKind relation `elem` [ViewRelation, MaterializedViewRelation]
            ]

processDataWrite :: ScanState -> StatementId -> DataWrite -> State Eval ()
processDataWrite scan sid write
    | MergeWrite arms <- dataWriteKind write
    , any deferred arms = do
        initial <- get
        let catalog = evalCatalog initial
            session = evalSession initial
            target = dataWriteTarget write
            keys = resolveRelationKeys session catalog target
            liveShape shape ref = case resolveRelationKeys session catalog ref of
                [key] -> lookupRelation catalog key >>= shape
                _ -> Nothing
            bindFrom order mode input = do
                names <- input >>= liveShape duckDBOutputOrder
                case mode of
                    InsertByName | all (`elem` order) names -> Just names
                    InsertByPosition | length order == length names -> Just order
                    _ -> Nothing
            resolve order arm = case arm of
                MergeSetsPosition n | length order == n -> Just (MergeSets order)
                MergeAddsPosition n | length order == n -> Just (MergeAdds order)
                MergeSetsFrom mode input -> MergeSets <$> bindFrom order mode input
                MergeAddsFrom mode input -> MergeAdds <$> bindFrom order mode input
                _
                    | deferred arm -> Nothing
                    | otherwise -> Just arm
            resolved = liveShape duckDBWritableOrder target >>= \order -> traverse (resolve order) arms
            process bound =
                processBoundDataWrite
                    scan
                    sid
                    write {dataWriteKind = MergeWrite bound, dataWriteColumns = mergeArmColumns bound}
            defaults bound =
                forM_ (zip arms bound) \case
                    (MergeAddsFrom {}, MergeAdds names) -> processColumnDefaults scan sid target (DefaultsExcept (SuppliedNames names))
                    _ -> pure ()
        case resolved of
            Just bound -> process bound >> defaults bound
            Nothing -> do
                -- Failure to prove the source generation is not proof the
                -- mutation never ran (e.g. a lexical CTE or a CTAS source).
                when (any catalogArm arms) do
                    let possible = map possibleArm arms
                    process possible
                    defaults possible
                let scope = case keys of
                        [key] | any catalogArm arms, Just _ <- lookupRelation catalog key -> RelationScope target
                        _ -> GlobalScope
                modify' $ \ev ->
                    addBarrier
                        ( ScopedBarrier
                            scope
                            UnknownDMLBarrier
                            (Just "MERGE has unknown or mismatched source/target shape")
                        )
                        $ addDeps (foldMap (\key -> relationTargetDeps session catalog key target) keys)
                        $ Foldable.foldl' processRead ev (dataWriteReads write)
    | otherwise = processBoundDataWrite scan sid write
    where
        deferred MergeSetsPosition {} = True
        deferred MergeAddsPosition {} = True
        deferred arm = catalogArm arm
        catalogArm MergeAddsFrom {} = True
        catalogArm MergeSetsFrom {} = True
        catalogArm _ = False
        possibleArm MergeAddsFrom {} = MergeAdds []
        possibleArm MergeSetsFrom {} = MergeSets []
        possibleArm arm = arm

processBoundDataWrite :: ScanState -> StatementId -> DataWrite -> State Eval ()
processBoundDataWrite scan sid write = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        target = dataWriteTarget write
        targetKeys = resolveRelationKeys session catalog target
        releasedTarget = exactReleasedRelationStillVacant scan sid session catalog target
        missingTarget = case sessDefaultRelationSchema session of
            Just DuckDBMain
                | releasedTarget -> Just "DuckDB write names a released relation"
            Just SQLiteMain
                | releasedTarget || sqliteExactRelationSlotHasIndex session catalog target ->
                    Just "SQLite write names a known missing relation"
            _ -> Nothing
        -- For INSERT ... SELECT the order of the source can decide
        -- which row receives each allocated value. Reuse the positional
        -- read path so this also follows an ordinary view to its inputs.
        orderedSource = case dataWriteKind write of
            InsertWrite _ -> any hasOwner targetKeys
            MergeWrite arms -> any (\key -> hasOwner key || usesBoundDefault key arms) targetKeys
            _ -> False
        hasOwner key = maybe False (not . Map.null . relSequenceDefaults) (lookupRelation catalog key)
        -- Physical source order determines which allocated value each row
        -- receives when an INSERT arm omits a sequence-backed column.
        usesBoundDefault key arms = case lookupRelation catalog key of
            Just rel ->
                or
                    [ not (Set.null generations) && column `notElem` supplied
                    | MergeAdds supplied <- arms
                    , defaults <- [relBoundDefaultSequences rel, relPossibleDefaultSequences rel]
                    , (column, generations) <- Map.toList defaults
                    ]
            Nothing -> False
        readInput current input
            | orderedSource && (readMode input == ReadData || scanOrderReadCandidate (readMode input)) =
                processRead current input {readMode = ReadPositionalInput}
            | otherwise = processRead current input
        unqualified = dataWriteUnqualifiedColumns write
        writeColumns key =
            let relation = lookupRelation catalog key
                knownColumns = maybe Set.empty relColumns relation
                possibleRowidNames = maybe Set.empty (possibleRowidAliases session catalog) relation
                resolved
                    | Set.null knownColumns || maybe False relOpaqueLike relation = unqualified
                    | otherwise =
                        filter (\col -> Set.member col knownColumns || Set.member col possibleRowidNames) unqualified
             in dataWriteColumns write ++ resolved
        -- Updatable PostgreSQL views still reject TRUNCATE. DuckDB
        -- views have no ordinary row-write interface; SQLite views can
        -- use an INSTEAD OF trigger but do not normally store rows.
        targetBarrier key =
            case (sessDefaultRelationSchema session, definedRelationKind catalog key, dataWriteKind write) of
                (_, Just TableRelation, _) ->
                    duckDBReadOnlyRelationBarrier initial key <|> targetColumnBarrier key
                (Just DuckDBMain, Just ViewRelation, _) -> viewBarrier
                (Just SQLiteMain, Just ViewRelation, _)
                    | any conflictBinding (dataWriteExplicitTargetGroups write) ->
                        Just (ScopedBarrier GlobalScope UnknownDMLBarrier (Just "SQLite UPSERT cannot target a view"))
                    | sqliteFreshReadOnlyView key -> viewBarrier
                (Just PostgreSQLPublic, Just MaterializedViewRelation, _) -> viewBarrier
                (Just PostgreSQLPublic, Just ViewRelation, TruncateWrite {}) -> viewBarrier
                _ -> Nothing
        viewBarrier = Just (ScopedBarrier GlobalScope UnknownDMLBarrier (Just "write is rejected for this view kind"))
        sqliteFreshReadOnlyView key
            | relationKeyTemp key || sqliteExplicitSlot (relationKeyName key)
            , Just relation <- lookupRelation catalog key
            , Just created <- relDefinition relation
            , Just attached <-
                traverse (`Map.lookup` catalogTriggers catalog) (Set.toList (relTriggers relation))
            , let triggerDefinitions = Set.fromList (mapMaybe triggerDefinition attached)
            , -- Only definitions of still-attached triggers explain any
              -- intervening changes. Never infer across an unmodeled change.
              snd (Set.split created (scanCatalogChanges scan)) `Set.isSubsetOf` triggerDefinitions =
                let kind = dataWriteKind write
                 in if kind == DeleteWrite DeleteReplaceConflictRows
                        -- A synthetic delete in REPLACE does not bind a
                        -- separate DELETE on a view accepting the INSERT.
                        then null attached
                        else
                            not $
                                any
                                    ((== TriggerInsteadOf) . triggerStateTiming . snd)
                                    (matchingTriggers catalog key (dmlTagFor kind (writeColumns key)))
            | otherwise = False
        targetColumnBarrier key = do
            owner <- lookupRelation catalog key
            detail <- case sessDefaultRelationSchema session of
                Just DuckDBMain
                    | any (invalidDuckTargetColumns owner) bindingColumnGroups ->
                        Just "DuckDB writes a repeated, missing or generated target column"
                Just SQLiteMain
                    | any (generatedTargetColumns owner) bindingColumnGroups ->
                        Just "SQLite writes a generated target column"
                    | Just declared <- sqliteDeclaredColumns owner
                    , let writableNames = Set.union declared (sqlitePhysicalKeyColumns catalog owner)
                    , any (any (`Set.notMember` writableNames)) bindingColumnGroups ->
                        Just "SQLite writes a missing target column"
                    | Just declared <- sqliteDeclaredColumns owner
                    , let names = Set.union declared (sqlitePhysicalKeyColumns catalog owner)
                    , any (`Set.notMember` names) conflictArbiters ->
                        Just "SQLite UPSERT names a missing target column"
                _ -> Nothing
            pure (ScopedBarrier GlobalScope UnknownDMLBarrier (Just detail))
        -- MERGE binds each arm, even an arm whose condition is false.
        -- The same target column in different arms is not a duplicate.
        bindingColumnGroups = case dataWriteKind write of
            MergeWrite arms -> map Foldable.toList arms
            _ -> map bindingColumns (dataWriteExplicitTargetGroups write)
        bindingColumns = \case
            ExplicitTargetColumns columns -> columns
            ConflictColumns assignments _ -> assignments
        conflictArbiters =
            concat
                [arbiters | ConflictColumns _ arbiters <- dataWriteExplicitTargetGroups write]
        conflictBinding = \case
            ConflictColumns {} -> True
            _ -> False
        generatedTargetColumns owner = any (`Map.member` relGeneratedInputs owner)
        invalidDuckTargetColumns owner explicit =
            Set.size (Set.fromList explicit) /= length explicit
                || generatedTargetColumns owner explicit
                || maybe False (\declared -> any (`Set.notMember` declared) explicit) (duckDBDeclaredColumns owner)
        applyTarget key =
            let columns = writeColumns key
             in -- An unqualified assignment that names none of this target's
                -- columns belongs to a different table in a multi-table update.
                if null columns && not (null unqualified)
                    then pure ()
                    else do
                        modify'
                            ( addDeps
                                ( relationTargetDeps session catalog key (dataWriteTarget write)
                                    `Set.union` duckDBParentForeignKeyDeps
                                        scan
                                        initial
                                        key
                                        (dataWriteKind write)
                                        columns
                                        (dataWriteOutput write)
                                )
                            )
                        case targetBarrier key of
                            Just barrier -> modify' (addBarrier barrier)
                            Nothing ->
                                writeRelationWithOutput
                                    (dataWriteOutput write)
                                    sid
                                    key
                                    (dataWriteKind write)
                                    columns
                                    (dataWriteOnly write)
    modify' $ \eval -> Foldable.foldl' readInput eval (dataWriteReads write)
    -- MariaDB permits an INSERT or REPLACE of the sequence's entire
    -- state row. The write survives ROLLBACK and follows the sequence
    -- through RENAME; do not create a separate table placeholder.
    case tableSequenceOwner session catalog target of
        Just _ -> processSequenceWrite sid (SequenceWrite (dataWriteTarget write) False)
        Nothing -> case targetKeys of
            [_]
                | Just detail <- missingTarget ->
                    modify' (addBarrier (ScopedBarrier GlobalScope UnknownDMLBarrier (Just detail)))
            _ : _
                | possibleDuckRelationOwner session target ->
                    -- The update may hit one of these owners. Keep its
                    -- provenance on each live candidate, without performing
                    -- a definite overwrite or clearing anybody's old rows.
                    let keep current key = case lookupRelation (evalCatalog current) key of
                            Nothing -> current
                            Just rel ->
                                let mayRows =
                                        rel
                                            { relDataWrites = Set.insert sid (relDataWrites rel)
                                            , relCardinalityWrites = Set.insert sid (relCardinalityWrites rel)
                                            , relScanOrderWrites = Set.insert sid (relScanOrderWrites rel)
                                            }
                                    inputs = relationReadDeps session catalog key ReadData [] False
                                 in (addDeps inputs current) {evalCatalog = insertRelation key mayRows (evalCatalog current)}
                     in modify' (ambiguousMutation . (\current -> Foldable.foldl' keep current targetKeys))
            _ : _ : _ -> modify' ambiguousMutation
            _ -> Foldable.traverse_ applyTarget targetKeys

writeRelation :: StatementId -> RelationKey -> WriteKind -> [Ident] -> Bool -> State Eval ()
writeRelation = writeRelationWithOutput NoDmlOutput

writeRelationWithOutput ::
    DmlOutput -> StatementId -> RelationKey -> WriteKind -> [Ident] -> Bool -> State Eval ()
writeRelationWithOutput output sid key kind columns only = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
    -- Resolve rules on the live target, including for trigger writes. An
    -- assignment to a generated key's input or a rowid alias can hit it.
    when (sessDefaultRelationSchema session == Just SQLiteMain && usesDeclaredConflicts kind) $
        forM_ (lookupRelation catalog key) $ \relation -> do
            let affected column effect = case kind of
                    InsertWrite action
                        | action `elem` [ConflictTargetlessIgnore, ConflictExplicitUpdate] -> case effect of
                            OnNull policy -> policy /= SkipNull
                            _ -> False
                    InsertWrite _ -> effect /= OnNull SkipNull
                    UpdateWrite _ ->
                        null columns || not (Set.disjoint written (coupledWriteColumns session catalog key [column]))
                    _ -> False
                written = Set.fromList columns
                rules =
                    [ (column, effect)
                    | constraint <- Set.toList (relConstraints relation)
                    , Just state <- [Map.lookup constraint (catalogConstraints catalog)]
                    , ColumnConflictConstraint _ column effect <- [constraintValue state]
                    , affected column effect
                    ]
                -- A skipped UPDATE can expose the pre-assignment values
                -- even with no WHERE clause. INSERT probes only the keys.
                needsHistory (OnNull (RejectNull _)) = False
                needsHistory _ = True
                sensitive = filter (needsHistory . snd) rules
                isUpdate = case kind of
                    UpdateWrite _ -> True
                    _ -> False
                inputs =
                    map fst sensitive ++ [c | isUpdate, c <- columns]
            when
                (relSqliteUnverifiedAlter relation || any ((== OnNull (RejectNull SqliteRollback)) . snd) rules)
                $ modify' (\current -> current {evalSqliteMayRollback = True})
            when (not (null sensitive) || (relSqliteUnverifiedAlter relation && isUpdate)) $
                modify' (addDeps (relationColumnWriteDeps session catalog key relation inputs))
            when (any ((== ReplaceDuplicate) . snd) rules) $
                writeRelationFrom (SqlWrite NoDmlOutput) sid key (DeleteWrite DeleteReplaceConflictRows) [] only
    writeRelationFrom (SqlWrite output) sid key kind columns only
    case (sessDefaultRelationSchema session, lookupRelation catalog key, dmlTagFor kind columns) of
        (Just PostgreSQLPublic, Just owner, tag) | tag /= TagMerge ->
            forM_ (Set.unions (Map.elems (relRuleRoutes owner))) $ \route ->
                when (eventMatches tag (ruleEvent route)) $ do
                    current <- get
                    let live (k, gen) = (lookupRelation catalog k >>= relDefinition) == Just gen
                        target = fst (ruleDestination route)
                        -- A rule predicate can skip the action. Even an
                        -- unqualified DELETE cannot kill the old frontier.
                        action = case ruleEffect route of
                            RuleInsert -> InsertWrite ConflictError
                            RuleUpdate -> UpdateWrite UpdateFilteredRows
                            RuleDelete -> DeleteWrite DeleteFilteredRows
                        readRows source = relationReadDeps session catalog source ReadData [] False
                        -- Replay each read with its mode and columns, so a
                        -- locator or positional input keeps its history
                        -- barriers. Read the bound relation, not the name.
                        -- An unbound or stale source can observe anything.
                        replay eval' (RuleRead binding fact) = case binding of
                            Just bound@(k, _) | live bound -> processBoundRead k fact eval'
                            _ -> addDeps (evalPriorCatalogChanges eval') (processRead eval' fact)
                        beforeWrite f eval' = (f eval' {evalCatalog = catalog}) {evalCatalog = evalCatalog eval'}
                    when (live (ruleDestination route)) $ do
                        -- Two actions may reach the same destination with
                        -- different sources. Always record both sets of reads.
                        modify' (beforeWrite (\eval' -> Foldable.foldl' replay eval' (ruleReads route)))
                        when (tag /= TagInsert) (modify' (addDeps (relationReadDeps session catalog key ReadData [] only)))
                        when (ruleEffect route /= RuleInsert) (modify' (addDeps (readRows target)))
                        -- Firing evaluates the destination's defaults, which
                        -- can advance a sequence even if the row write is a
                        -- revisit of the same destination.
                        forM_
                            (ruleDefaults route)
                            (evaluateColumnDefaults (unboundMariaDefault "MariaDB default in a rewrite rule") sid [target])
                        unless (Set.member (target, writeSignature action []) (evalVisitedWrites current)) $
                            writeRelation sid target action [] False
        _ -> pure ()

-- Indirect writes here lack the scan context used for MariaDB sequence
-- evaluation. Valid rewrite rules and SET DEFAULT referential actions do
-- not use MariaDB defaults.
unboundMariaDefault :: Text -> NameRef -> State Eval ()
unboundMariaDefault reason _ =
    modify'
        (addBarrier (ScopedBarrier GlobalScope UnsupportedExpressionBarrier (Just reason)))

-- | Referential actions write rows transitively, but need not fire SQL triggers.
data WriteOrigin = SqlWrite !DmlOutput | ForeignKeyAction deriving (Eq)

writeRelationFrom ::
    WriteOrigin -> StatementId -> RelationKey -> WriteKind -> [Ident] -> Bool -> State Eval ()
writeRelationFrom origin sid key kind columns only
    | kind == DeleteWrite DeleteReplaceConflictRows = do
        eval <- get
        let isView =
                maybe False ((`elem` [ViewRelation, MaterializedViewRelation]) . relKind) $
                    lookupRelation (evalCatalog eval) key
        -- A view has no stored rows of its own. Its INSERT will handle
        -- INSTEAD OF triggers or fence writes through the view.
        unless isView $
            applyRelationWrite origin sid key kind columns only
    | otherwise = applyRelationWrite origin sid key kind columns only

applyRelationWrite ::
    WriteOrigin -> StatementId -> RelationKey -> WriteKind -> [Ident] -> Bool -> State Eval ()
applyRelationWrite origin sid key kind columns only = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        relation = fromMaybe (newRelation TableRelation) (lookupRelation catalog key)
        tag = dmlTagFor kind columns
        matching
            | origin == ForeignKeyAction
            , not (sessForeignKeyActionsFireTriggers session) =
                []
            | kind == DeleteWrite DeleteReplaceConflictRows
            , sessSqliteRecursiveTriggers session == Just False =
                []
            | otherwise = matchingTriggers catalog key tag
        insteadOf = [triggerKey | (triggerKey, trigger) <- matching, triggerStateTiming trigger == TriggerInsteadOf]
        isView = relKind relation `elem` [ViewRelation, MaterializedViewRelation]
        suppressOriginal = isView && not (null insteadOf)
        -- The inline model does not bind OLD columns. A matching trigger
        -- can observe values outside either SET or DELETE RETURNING.
        -- Filtered deletes already read all prior column writes.
        triggerInputDeps = case kind of
            UpdateWrite _ -> oldRowDeps
            DeleteWrite DeleteAllRows -> oldRowDeps
            _ -> Set.empty
        oldRowDeps
            | null matching = Set.empty
            | otherwise = relationReadDeps session catalog key ReadData [] only
        -- FTS5 control writes such as rebuild can consume the current backing rows.
        backingDeps = case relSqliteVirtualModule relation of
            Just (SqliteVirtualBacking _) -> relationReadDeps session catalog key ReadData [] only
            _ -> Set.empty
        -- Temporal exclusion/coverage is a relation-history constraint,
        -- not a comparison with one matching row. Capture the complete
        -- prior input before a write replaces its frontier. In explicit
        -- transactions the native check may abort the subsequent tail.
        temporalChecks
            | sessDefaultRelationSchema session == Just PostgreSQLPublic =
                any hasTemporal (relationAndAncestors session catalog relPartitionParents key)
            | otherwise = False
        hasTemporal owner =
            any
                ( maybe False (temporalConstraint . constraintValue)
                    . (\ck -> Map.lookup ck (catalogConstraints catalog))
                )
                (maybe Set.empty relConstraints (lookupRelation catalog owner))
        temporalInputs
            | temporalChecks = relationReadDeps session catalog key ReadData [] only
            | otherwise = Set.empty
        signature = writeSignature kind columns
        output = case origin of
            SqlWrite dmlOutput -> dmlOutput
            ForeignKeyAction -> NoDmlOutput
        (orderReleaseDeps, movesRows) = duckDBUpdateOrderImpact eval key relation kind columns output
        written =
            let rowResult = applyWriteState sid kind columns relation
                result
                    | relWritesMayChangeLayout relation =
                        rowResult {relPhysicalSchemaWrite = Just sid}
                    | otherwise = rowResult
             in if movesRows
                    then result {relScanOrderWrites = Set.insert sid (relScanOrderWrites result)}
                    else result
        policy
            | sessDefaultRelationSchema session /= Just SQLiteMain = Nothing
            | otherwise = case kind of
                UpdateWrite UpdateSqliteReplaceRows -> Just ConflictReplace
                UpdateWrite UpdateSqliteIgnoreRows -> Just ConflictExplicitIgnore
                UpdateWrite (UpdateSqliteErrorRows action) -> Just $ case action of
                    SqliteAbort -> ConflictExplicitError
                    SqliteFail -> ConflictExplicitFail
                    SqliteRollback -> ConflictExplicitRollback
                UpdateWrite UpdateSqliteUpsertRows -> Just ConflictExplicitError
                InsertWrite action
                    | action
                        `elem` [ ConflictReplace
                               , ConflictExplicitIgnore
                               , ConflictExplicitError
                               , ConflictExplicitFail
                               , ConflictExplicitRollback
                               ] ->
                        Just action
                _ -> Nothing
    when (Map.notMember key (catalogRelations catalog)) $ modify' protectUnboundOwner
    when (relOpaqueLike relation) $
        modify'
            ( addBarrier
                (ScopedBarrier GlobalScope UnknownDMLBarrier (Just "write to table with unmodeled LIKE metadata"))
            )
    modify' $ \current ->
        let evalMarked =
                current
                    { evalVisitedWrites =
                        Set.insert (key, signature) (evalVisitedWrites current)
                    , evalPgMayAbort = evalPgMayAbort current || temporalChecks
                    }
            writeInputs = relationWriteDeps session catalog key kind columns
            evalDeps =
                addTouches
                    (relationTouchKeys key)
                    ( addWitnessedDeps
                        ( Set.unions
                            [ writeInputs
                            , triggerInputDeps
                            , orderReleaseDeps
                            , backingDeps
                            , temporalInputs
                            ]
                        )
                        [
                            ( RelationWriteWitness (NameRef (relationKeyName key) (relationKeyTemp key)) kind columns
                            , writeInputs
                            )
                        ]
                        evalMarked
                    )
         in if suppressOriginal
                then evalDeps
                else
                    advanceOwnedSequences sid key kind columns relation $
                        evalDeps
                            { evalCatalog =
                                insertRelation
                                    key
                                    written
                                    (evalCatalog evalDeps)
                            }
    -- DuckDB evaluates virtual generated columns and CHECK expressions on
    -- row writes, even when every physical input was explicitly supplied.
    when (sessDefaultRelationSchema session == Just DuckDBMain && duckStoredWrite kind) $
        modify' (readDuckStoredWrite key relation)
    case kind of
        InsertWrite _ -> modify' (recordPossibleRoutedInsert sid key)
        _ -> pure ()
    Foldable.traverse_ (\(triggerKey, _) -> expandTrigger sid policy triggerKey) matching
    applyForeignKeys sid key kind columns
    -- Fan out parent write to partition/inheritance children unless ONLY is specified.
    if only
        then pure ()
        else
            Foldable.traverse_
                (writePartitionChild origin sid kind columns)
                ( case kind of
                    InsertWrite _ -> partitionChildrenOf session catalog key
                    _ -> childrenOf session catalog key
                )
    when (isView && null insteadOf) $
        modify' (`addViewWriteBarriers` key)

-- Keep evidence of possible insert producers, not a second MV lifecycle.
-- A later DROP/RENAME may suppress native delivery. Retaining those events
-- is sound; assuming every candidate delivered a row is not.
registerInsertRoute :: StatementId -> NameRef -> NameRef -> NameRef -> Eval -> Eval
registerInsertRoute sid view source target eval =
    let key = relationFallbackKey (evalSession eval)
        event = Set.singleton (key view, key target, sid)
        stored = modifyCatalog (#catalogInsertRoutes %~ Map.insertWith Set.union (key source) event) eval
     in addDeps (relationDefinitionDeps (evalCatalog eval) (key target)) stored

recordPossibleRoutedInsert :: StatementId -> RelationKey -> Eval -> Eval
recordPossibleRoutedInsert sid source eval
    | Map.notMember source (catalogInsertRoutes initial) = eval
    | otherwise = visit Set.empty [source] eval
    where
        initial = evalCatalog eval
        visit _ [] result = result
        visit seen (key : rest) result
            | Set.member key seen = visit seen rest result
            | otherwise =
                let events = Map.findWithDefault Set.empty key (catalogInsertRoutes initial)
                    destinations = [target | (_, target, _) <- Set.toList events]
                 in visit (Set.insert key seen) (destinations ++ rest) (Foldable.foldl' (mark key) result events)
        mark key result (view, target, declaration) =
            let slots = [key, view, target]
                -- A moved/released slot or an absent/younger object cannot
                -- prove which route is live. Preserve its catalog history.
                stable slot = case lookupRelation initial slot >>= relDefinition of
                    Just def | def <= declaration -> not (moved slot)
                    _ -> False
                moved slot = case nameLast (relationKeyName slot) >>= (`Map.lookup` catalogNameHistory initial) of
                    Just releases -> Map.member slot releases
                    Nothing -> False
                anchored
                    | all stable slots =
                        addDeps (Set.insert declaration (foldMap (relationDefinitionDeps initial) slots)) result
                    | otherwise = addDeps (Set.singleton declaration) (anchorPrefix result)
                stamp rel =
                    rel
                        { relDataWrites = Set.insert sid (relDataWrites rel)
                        , relCardinalityWrites = Set.insert sid (relCardinalityWrites rel)
                        }
                -- A route carries neither source column demand nor a target non-null proof.
                sourceEffects =
                    maybe
                        Set.empty
                        (\rel -> columnEffects rel OnRead (Map.keysSet (relColumnReadEffects rel)))
                        (lookupRelation initial key)
                projected = Foldable.foldl' (replayStoredReadEffect ReadData) anchored sourceEffects
                observed =
                    maybe
                        projected
                        (\rel -> readInsertExpressions Nothing rel Set.empty projected)
                        (lookupRelation initial target)
             in modifyCatalog (#catalogRelations %~ Map.adjust stamp target) observed
        -- One anchor spans all routes. Each new anchor needs only its
        -- predecessor plus the interval since that predecessor, not a
        -- quadratic collection of edges to the whole mutation history.
        anchorPrefix result = case catalogRoutePrefixThrough (evalCatalog result) of
            Just lastAnchor | lastAnchor == sid -> result
            previous ->
                let earlier = evalPriorCatalogChanges eval
                    interval = case previous of
                        Nothing -> earlier
                        Just lastAnchor -> Set.insert lastAnchor (snd (Set.split lastAnchor earlier))
                 in modifyCatalog (\catalog -> catalog {catalogRoutePrefixThrough = Just sid}) (addDeps interval result)

{- | A default can allocate before conflict handling, even for a row that
is subsequently skipped. Chain potential allocations by owner, not by row
lifetime: DELETE and rollback do not rewind them. TRUNCATE resets
a MySQL-family counter but leaves a PostgreSQL sequence alone by default.
-}
advanceOwnedSequences ::
    StatementId -> RelationKey -> WriteKind -> [Ident] -> RelationState -> Eval -> Eval
advanceOwnedSequences sid key kind columns relation eval
    | Map.null owners = eval
    | otherwise = Foldable.foldl' advance ordered allocations
    where
        owners = relSequenceDefaults relation
        allocations = case kind of
            InsertWrite _ -> owners
            MergeWrite arms | any inserts arms -> owners
            TruncateWrite {} -> Map.filter isTableCounter owners
            _ -> reassigned
        inserts MergeAdds {} = True
        inserts _ = False
        reassigned = case kind of
            UpdateWrite _ -> targets columns
            MergeWrite arms -> Map.unions [targets names | MergeSets names <- arms]
            _ -> Map.empty
        targets [] = owners
        targets names = Map.restrictKeys owners (Set.fromList names)
        -- An UPDATE of any column can move a heap tuple and change
        -- which row receives which value on the next default assignment.
        ordered
            | all isTableCounter reassigned = eval
            | otherwise =
                addBarrier
                    ( ScopedBarrier
                        (RelationScope (NameRef (relationKeyName key) (relationKeyTemp key)))
                        PositionalInputOrderBarrier
                        (Just "PostgreSQL owned default assignment follows scan order")
                    )
                    eval
        advance current owner =
            let history = catalogOwnedSequenceWrites (evalCatalog current)
                previous = case kind of
                    TruncateWrite {} -> Set.empty
                    _ -> maybe Set.empty Set.singleton (Map.lookup owner history)
             in current
                    & addDeps (Set.delete sid previous)
                    & modifyCatalog (#catalogOwnedSequenceWrites %~ Map.insert owner sid)

writePartitionChild ::
    WriteOrigin -> StatementId -> WriteKind -> [Ident] -> RelationKey -> State Eval ()
writePartitionChild origin sid kind columns childKey = do
    current <- get
    let signature = writeSignature kind columns
    if Set.member (childKey, signature) (evalVisitedWrites current)
        then pure ()
        else writeRelationFrom origin sid childKey kind columns False

addViewWriteBarriers :: Eval -> RelationKey -> Eval
addViewWriteBarriers eval key =
    Foldable.foldl'
        (flip addBarrier)
        eval
        [ ScopedBarrier
            (RelationScope (NameRef (relationKeyName source) (relationKeyTemp source)))
            WriteThroughViewBarrier
            (Just "write through view")
        | source <- Set.toList (transitiveSources (evalCatalog eval) key)
        ]

transitiveSources :: Catalog -> RelationKey -> Set RelationKey
transitiveSources catalog = go Set.empty
    where
        go seen current
            | Set.member current seen = Set.empty
            | Just relation <- lookupRelation catalog current =
                Set.insert current $
                    Set.unions [go (Set.insert current seen) source | source <- Set.toList (relSources relation)]
            | otherwise = Set.singleton current

-- Triggers and sequences
-- The same trigger can be reached with different inherited policies in
-- one statement. Close recursion on the invocation, not just the name.
expandTrigger :: StatementId -> Maybe ConflictAction -> TriggerKey -> State Eval ()
expandTrigger sid policy triggerKey = do
    eval <- get
    case Map.lookup triggerKey (catalogTriggers (evalCatalog eval)) of
        Just trigger
            | not (Set.member (triggerKey, policy) (evalVisitedTriggers eval)) -> do
                let tableKey = triggerStateTable trigger
                modify' $ \current ->
                    let eval1 =
                            current
                                { evalVisitedTriggers =
                                    Set.insert (triggerKey, policy) (evalVisitedTriggers current)
                                }
                     in addTouches
                            (triggerTouchKeys triggerKey tableKey)
                            (addDeps (triggerOrigins trigger) eval1)
                modify' $ \current -> Foldable.foldl' processRead current (triggerStateWhenReads trigger)
                applyTriggerBody sid policy (triggerStateBody trigger)
        _ -> pure ()

-- SQLite's outer OR action overrides the trigger program's own policy.
-- Reuse the possible delete + insert model for inherited REPLACE. An
-- explicit inner REPLACE already carries the delete. Other inherited
-- policies can skip or abort writes and are not modeled row by row.
inheritConflict :: Eval -> Maybe ConflictAction -> TriggerEffect -> [TriggerEffect]
-- A plain logging insert need not fence an UPSERT just because it
-- fires an UPDATE trigger. Carry ABORT into any deeper calls, but
-- keep protection if a key, index or declared policy can intervene.
inheritConflict eval (Just ConflictExplicitError) (TriggerDml (DmlInsert target columns ConflictError))
    | let session = evalSession eval
          catalog = evalCatalog eval
    , [key] <- resolveRelationKeys session catalog target
    , Just relation <- lookupRelation catalog key
    , Just _ <- relDefinition relation
    , relKind relation == TableRelation
    , not (relOpaqueLike relation)
    , Set.null (relConstraints relation)
    , Set.null (relIndexes relation)
    , Set.disjoint (Set.fromList columns) (possibleRowidAliases session catalog relation) =
        [TriggerDml (DmlInsert target columns ConflictExplicitError)]
inheritConflict _ (Just ConflictReplace) (TriggerDml (DmlInsert target columns action)) =
    [TriggerDml (DmlDelete target DeleteReplaceConflictRows) | action /= ConflictReplace]
        ++ [TriggerDml (DmlInsert target columns ConflictReplace)]
inheritConflict _ (Just ConflictReplace) (TriggerDml (DmlUpdate target columns scope)) =
    [ TriggerRead (ReadFact target ReadScanOrder [] False)
    , TriggerRead (ReadFact target ReadColumnDefaults [] False)
    ]
        ++ [TriggerDml (DmlDelete target DeleteReplaceConflictRows) | scope /= UpdateSqliteReplaceRows]
        ++ [TriggerDml (DmlUpdate target columns UpdateSqliteReplaceRows)]
inheritConflict _ (Just ConflictReplace) effect@(TriggerDml (DmlDelete _ DeleteReplaceConflictRows)) = [effect]
inheritConflict _ (Just _) effect@TriggerDml {} =
    [ TriggerBarrier
        (ScopedBarrier GlobalScope UnsupportedTriggerBodyBarrier (Just "SQLite inherited conflict policy"))
    , effect
    ]
inheritConflict _ _ effect = [effect]

applyTriggerBody :: StatementId -> Maybe ConflictAction -> TriggerBody -> State Eval ()
applyTriggerBody sid policy = \case
    TriggerInline effects -> do
        eval <- get
        Foldable.traverse_ (processTriggerEffect sid) (concatMap (inheritConflict eval policy) effects)
    TriggerFunction name _ ->
        modify'
            ( addBarrier
                ( ScopedBarrier
                    GlobalScope
                    UnsupportedTriggerBodyBarrier
                    (Just ("trigger function " <> nameText name))
                )
            )
    TriggerOpaque ->
        modify' (addBarrier (ScopedBarrier GlobalScope OpaqueTriggerBodyBarrier Nothing))

-- | An unknown target cannot prove that its INSERT allocates no counter.
mayAllocateMySQLLastInsertId :: Eval -> NameRef -> Bool
mayAllocateMySQLLastInsertId eval target =
    null keys || any mayAllocate keys
    where
        catalog = evalCatalog eval
        keys = resolveRelationKeys (evalSession eval) catalog target
        mayAllocate key = case Map.lookup key (catalogRelations catalog) of
            Nothing -> True
            Just rel ->
                isNothing (relDefinition rel)
                    || relKind rel /= TableRelation
                    || relOpaqueLike rel
                    || any isTableCounter (Map.elems (relSequenceDefaults rel))

processTriggerEffect :: StatementId -> TriggerEffect -> State Eval ()
processTriggerEffect sid effect =
    case effect of
        TriggerDml event -> processDmlEvent sid event
        TriggerRead readFact -> modify' (`processRead` readFact)
        TriggerWriteSequence write -> processSequenceWrite sid write
        TriggerMayAllocateMySQLLastInsertId target ->
            -- The connection restores LAST_INSERT_ID on leaving a trigger.
            -- A possible allocation can affect other statements in its body.
            modify' $ \eval ->
                if mayAllocateMySQLLastInsertId eval target
                    then
                        addBarrier
                            ( ScopedBarrier
                                GlobalScope
                                UnsupportedTriggerBodyBarrier
                                (Just "trigger-local LAST_INSERT_ID allocation")
                            )
                            eval
                    else eval
        TriggerSession sessionEffect ->
            modify' $ \eval ->
                let (eval', _) = applySessionEffects sid [sessionEffect] eval
                 in eval' {evalSessionTouched = True}
        TriggerBarrier scoped -> modify' (addBarrier scoped)

processDmlEvent :: StatementId -> DmlEvent -> State Eval ()
processDmlEvent sid event = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        (target, kind, columns) =
            case event of
                DmlInsert target' columns' action ->
                    (target', InsertWrite action, columns')
                DmlUpdate target' columns' scope ->
                    (target', UpdateWrite scope, columns')
                DmlMerge target' arms ->
                    (target', MergeWrite arms, mergeArmColumns arms)
                DmlDelete target' scope ->
                    (target', DeleteWrite scope, [])
                DmlTruncate target' behavior ->
                    (target', TruncateWrite behavior ContinueIdentity, [])
        keys = resolveRelationKeys session catalog target
    case keys of
        _ : _ : _ -> modify' ambiguousMutation
        _ -> forM_ keys $ \key -> do
            modify' (addDeps (relationTargetDeps session catalog key target))
            writeRelation sid key kind columns False

-- ----------------------------------------------------------------------------
-- Sequences
-- ----------------------------------------------------------------------------

-- An expression reads a virtual input even if the expression itself is materialized.
-- A stored input already has a value; there is no read-time computation to follow.
columnEffects :: RelationState -> ColumnReadTiming -> Set Ident -> Set ViewReadEffect
columnEffects relation phase selected = go Set.empty [(phase, col) | col <- Set.toList selected]
    where
        go _ [] = Set.empty
        go seen (key@(whenRead, col) : rest)
            | Set.member key seen = go seen rest
            | otherwise =
                let inputs =
                        [ input
                        | (timing, input) <- Set.toList (Map.findWithDefault Set.empty col (relColumnReadEffects relation))
                        , timing == whenRead
                        ]
                    next = [(OnRead, name) | LocalColumn name <- inputs]
                    external = Set.fromList [effect | StoredObservation effect <- inputs]
                 in external `Set.union` go (Set.insert key seen) (next ++ rest)

readInsertExpressions :: Maybe RelationKey -> RelationState -> Set Ident -> Eval -> Eval
readInsertExpressions owner relation supplied ev =
    Foldable.foldl' replay ev (defaults `Set.union` checks)
    where
        replay
            | Just key <- owner
            , sessDefaultRelationSchema (evalSession ev) == Just DuckDBMain =
                replayDuckDefaultSequence key
            | otherwise = replayStoredReadEffect ReadData
        checks
            | sessDefaultRelationSchema (evalSession ev) == Just DuckDBMain = Set.empty
            | otherwise = checkExpressionEffects relation (evalCatalog ev)
        defaults =
            columnEffects
                relation
                OnInsert
                (Map.keysSet (relColumnReadEffects relation) `Set.difference` supplied)

-- Use exactly the same owner/path search as definition binding, but on the
-- current catalog. The bound slots retain the DDL dependency separately.
replayDuckDefaultSequence :: RelationKey -> Eval -> ViewReadEffect -> Eval
replayDuckDefaultSequence owner current effect =
    case effect of
        ReadDuckSequence ref -> observe ref Nothing
        WriteStoredSequence write -> observe (sequenceWriteTarget write) (Just write)
        _ -> replayStoredReadEffect ReadData current effect
    where
        catalog = evalCatalog current
        session = evalSession current
        resolve restored ref = maybe [] (pure . fst) (boundDuckDBDefaultSequence session restored owner ref)
        observe ref write =
            case boundDuckDBDefaultSequence session catalog owner ref of
                Just (key, _) ->
                    let target = NameRef (sequenceKeyName key) (sequenceKeyTemp key)
                        anchored = addDeps (sequenceAccessDepsWith resolve session catalog ref key ReadData) current
                     in case write of
                            Just operation ->
                                execState
                                    (writeResolvedSequence (evalCurrentStatement current) operation {sequenceWriteTarget = target} key)
                                    anchored
                            Nothing -> applySequenceReads catalog (ReadFact target ReadData [] False) [key] anchored
                Nothing -> replayViewReadEffect Set.empty ReadData current (Just owner, effect)

-- CHECK reads are not defaults: even an explicitly supplied value may
-- cause the engine to evaluate a stored observation.
checkExpressionEffects :: RelationState -> Catalog -> Set ViewReadEffect
checkExpressionEffects relation catalog =
    Set.fromList [effect | StoredObservation effect <- Set.toList inputs]
        `Set.union` columnEffects relation OnRead (Set.fromList [column | LocalColumn column <- Set.toList inputs])
    where
        inputs =
            Set.unions
                [ effects
                | key <- Set.toList (relConstraints relation)
                , Just state <- [Map.lookup key (catalogConstraints catalog)]
                , CheckConstraint _ _ _ effects _ <- [constraintValue state]
                ]

duckStoredWrite :: WriteKind -> Bool
duckStoredWrite = \case
    InsertWrite _ -> True
    UpdateWrite _ -> True
    MergeWrite arms -> any (/= MergeRemoves) arms
    _ -> False

readDuckStoredWrite :: RelationKey -> RelationState -> Eval -> Eval
readDuckStoredWrite key relation ev =
    Foldable.foldl' (replayViewReadEffect Set.empty ReadData) ev (Set.map (Just key,) effects)
    where
        effects =
            columnEffects relation OnRead (Map.keysSet (relGeneratedInputs relation))
                `Set.union` checkExpressionEffects relation (evalCatalog ev)

-- Resolve the table at execution; the default binding describes how its
-- dialect finds the sequence. For MariaDB this is a may-write dependency:
-- a previous default may survive a failed ALTER; the graph does not assert
-- that the INSERT actually advanced it.
processColumnDefaults ::
    ScanState -> StatementId -> NameRef -> DefaultSelection -> State Eval ()
processColumnDefaults scan sid target selection = do
    eval <- get
    evaluateColumnDefaults
        (processMariaSequenceUse scan sid True)
        sid
        (resolveRelationKeys (evalSession eval) (evalCatalog eval) target)
        selection

{- | Evaluate omitted/defaulted inserts or explicit DEFAULT assignments
on already resolved relations. The callback handles a late-bound MariaDB sequence.
-}
evaluateColumnDefaults ::
    (NameRef -> State Eval ()) -> StatementId -> [RelationKey] -> DefaultSelection -> State Eval ()
evaluateColumnDefaults lateMaria sid targets selection = do
    eval <- get
    let catalog = evalCatalog eval
        inputs = case selection of
            DefaultsExcept supplied -> defaultInputs catalog supplied targets
            DefaultsAssigned columns ->
                [ (key, relation, defaultColumns relation `Set.difference` Set.fromList columns)
                | key <- targets
                , Just relation <- [lookupRelation catalog key]
                ]
        defaultColumns relation =
            Map.keysSet (relBoundDefaultSequences relation)
                <> Map.keysSet (relPossibleDefaultSequences relation)
                <> Map.keysSet (relColumnReadEffects relation)
        keys =
            [ binding
            | (_, relation, provided) <- inputs
            , defaults <- [relBoundDefaultSequences relation, relPossibleDefaultSequences relation]
            , (column, bindings) <- Map.toList defaults
            , Set.notMember column provided
            , binding <- Set.toList bindings
            ]
    forM_ inputs $ \(key, relation, provided) -> modify' (readInsertExpressions (Just key) relation provided)
    -- The view binds the source, but its current default may have been
    -- installed or renamed after CREATE VIEW.
    unless (null keys) $
        modify' (addDeps (foldMap (\(key, _, _) -> relationDefinitionDeps catalog key) inputs))
    forM_ (Set.fromList keys) \case
        BoundSequenceSlot access key generation ->
            when ((Map.lookup key (catalogSequences catalog) >>= sequenceDefinition) == Just generation) $
                let target = NameRef (sequenceKeyName key) (sequenceKeyTemp key)
                 in case access of
                        AdvanceDefaultSequence -> writeResolvedSequence sid (SequenceWrite target False) key
                        ReadDefaultSequence -> modify' (applySequenceReads catalog (ReadFact target ReadData [] False) [key])
        LatePgSequenceName name -> processPossiblePgAdvance sid name
        EarlyPgSequenceOrigin hint origin ->
            let matches state = sequenceOrigin state == Just origin
                -- After a rename or slot recreation, the DEFAULT still
                -- belongs to the original OID, not a new occupant.
                live = case Map.lookup hint (catalogSequences catalog) of
                    Just state | matches state -> [hint]
                    _ -> Map.keys (Map.filter matches (catalogSequences catalog))
             in forM_ live \key ->
                    writeResolvedSequence
                        sid
                        (SequenceWrite (NameRef (sequenceKeyName key) (sequenceKeyTemp key)) False)
                        key
        LateMariaSequenceName name
            | [_] <- nameParts (nameRefName name)
            , not (null (effectiveNamespacePrefix (evalSession eval))) ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnsupportedExpressionBarrier
                            (Just "MariaDB default's original database is unknown")
                        )
                    )
            | otherwise ->
                lateMaria name

-- A rejected view replacement can leave several possible routes to the same
-- source. Intersect supplied names at a join; a default is excluded only
-- when every incoming route supplies that column.
defaultInputs ::
    Catalog -> SuppliedColumns -> [RelationKey] -> [(RelationKey, RelationState, Set Ident)]
defaultInputs catalog inputs roots =
    [ (key, relation, provided)
    | (key, provided) <- Map.toList reached
    , Just relation <- [lookupRelation catalog key]
    ]
    where
        reached =
            visit
                Map.empty
                [(key, supplied relation) | key <- roots, Just relation <- [lookupRelation catalog key]]
        supplied relation = case inputs of
            AllOrdinaryColumns
                | Just _ <- declaredColumnOrder relation ->
                    Map.keysSet (Map.difference (relColumnReadEffects relation) (relGeneratedInputs relation))
                | otherwise -> Set.empty
            SuppliedNames names -> Set.fromList names
            SuppliedPositions indices ->
                let positions = Set.fromList indices
                 in Set.fromList
                        [col | (i, col) <- zip [0 ..] (fromMaybe [] (declaredColumnOrder relation)), Set.member i positions]
        visit seen [] = seen
        visit seen ((key, suppliedHere) : more)
            | Just known <- prior, known `Set.isSubsetOf` suppliedHere = visit seen more
            | Just relation <- lookupRelation catalog key =
                let provided = maybe suppliedHere (Set.intersection suppliedHere) prior
                    next =
                        [ (source, Set.fromList [col | (out, col) <- Set.toList mapping, Set.member out provided])
                        | (source, mapping) <- Map.toList (viewInsertRoutes relation)
                        ]
                 in visit (Map.insert key provided seen) (next ++ more)
            | otherwise = visit seen more
            where
                prior = Map.lookup key seen

-- | Record one sequence write and whether it survives transaction rollback.
recordSequenceWrite :: StatementId -> Bool -> SequenceState -> SequenceState
recordSequenceWrite sid transactional state =
    state
        & #sequenceWrites
        %~ Set.insert sid
        & #sequenceNonTxWrites
        %~ if transactional then id else Set.insert sid

processSequenceWrite :: StatementId -> SequenceWrite -> State Eval ()
processSequenceWrite sid write = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        target = sequenceWriteTarget write
        keys =
            if sessSequenceTables session
                then maybeToList (tableSequenceOwner session catalog target)
                else resolveSequenceKeys session catalog target
        transactional = sequenceWriteTransactional write
    when
        (all (\key -> isNothing (Map.lookup key (catalogSequences catalog) >>= sequenceDefinition)) keys)
        $ modify' protectUnboundOwner
    case keys of
        _ : _ : _ -> modify' ambiguousMutation
        _ -> Foldable.traverse_ (writeResolvedSequence sid write) keys
    when (not transactional && evalTransactionActive eval && null keys) $
        modify'
            ( addBarrier
                ( ScopedBarrier
                    GlobalScope
                    UnsupportedTransactionBarrier
                    (Just "nontransactional sequence values in a transaction")
                )
            )

{- | A bare call can bind a user function. Retain potential input/allocator
lineage only for already known sequence objects, never create a phantom
sequence or claim the call definitely executed.
-}
processPossiblePgAdvance :: StatementId -> NameRef -> State Eval ()
processPossiblePgAdvance sid target = do
    current <- get
    let session = evalSession current
        catalog = evalCatalog current
    forM_ (resolveSequenceKeys session catalog target) \key ->
        when (isJust (Map.lookup key (catalogSequences catalog) >>= sequenceDefinition)) $
            writeResolvedSequence sid (SequenceWrite target False) key

-- An advance may publish a previous value, whereas SETVAL and direct writes
-- to the backing sequence never use this connection-history slot.
processMariaSequenceUse :: ScanState -> StatementId -> Bool -> NameRef -> State Eval ()
processMariaSequenceUse scan sid advance target = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        binding = do
            key <- tableSequenceOwner session catalog target
            origin <- Map.lookup key (catalogSequences catalog) >>= sequenceOrigin
            pure (key, MariaSequencePreviousKey key origin)
    modify' (`processRead` ReadFact target ReadSchema [] False)
    case binding of
        Just (key, history)
            | advance -> do
                writeResolvedSequence sid (SequenceWrite target False) key
                modify' (addTouches [history])
            | otherwise -> modify' (addDeps (touchersForBarrier scan history))
        Nothing ->
            modify'
                ( addBarrier
                    (ScopedBarrier GlobalScope UnsupportedExpressionBarrier (Just "unbound MariaDB sequence value"))
                )

-- Shared write after either immediate lookup or definition-time binding.
writeResolvedSequence :: StatementId -> SequenceWrite -> SequenceKey -> State Eval ()
writeResolvedSequence sid write key = modify' $ \current ->
    let catalog = evalCatalog current
        transactional = sequenceWriteTransactional write
        existing = Map.lookup key (catalogSequences catalog)
        state =
            fromMaybe (SequenceState Nothing Nothing Nothing Set.empty Set.empty Nothing transactional) existing
        nextState = recordSequenceWrite sid transactional state
        rememberAllocation ev
            | sessDefaultRelationSchema (evalSession ev) == Just PostgreSQLPublic
            , evalTransactionActive ev
            , not transactional
            , Just origin <- sequenceOrigin state =
                ev {evalPgSequenceOrigins = Set.insert origin (evalPgSequenceOrigins ev)}
            | otherwise = ev
        deps = sequenceAccessDeps (evalSession current) catalog (sequenceWriteTarget write) key ReadData
     in case existing >>= sequenceDefinition of
            Just _
                | Just barrier <- duckDBReadOnlyCatalogBarrier current (sequenceKeyTemp key) ->
                    addBarrier barrier (addDeps deps current)
            _ ->
                current {evalWroteSequence = True}
                    & addTouches (sequenceTouchKeys key)
                    & addDeps deps
                    & rememberAllocation
                    & modifyCatalog (#catalogSequences %~ Map.insert key nextState)

-- Foreign keys
referencingForeignKeys ::
    SessionState -> Catalog -> RelationKey -> [(ConstraintKey, ConstraintState, ForeignKey)]
referencingForeignKeys session catalog parent =
    [ (ckey, state, foreignKey)
    | (ckey, state, foreignKey) <- allForeignKeys catalog
    , parent `elem` foreignKeyParentKeys session catalog (constraintStateTable state) foreignKey
    ]

changedParentColumns :: SessionState -> Catalog -> RelationKey -> [Ident] -> Set Ident
changedParentColumns session catalog parent columns =
    case lookupRelation catalog parent of
        Nothing -> Set.fromList columns
        Just relation -> storedWriteColumns session catalog relation columns

affectsParentKey :: Set Ident -> Set Ident -> Bool
affectsParentKey changed relevant =
    Set.null changed || Set.null relevant || not (Set.disjoint changed relevant)

parentForeignKeyEventMatches ::
    Catalog -> RelationKey -> Set Ident -> WriteKind -> ForeignKey -> Bool
parentForeignKeyEventMatches _ _ _ (DeleteWrite _) _ = True
parentForeignKeyEventMatches catalog parent changed (UpdateWrite _) foreignKey =
    affectsParentKey changed (Set.fromList (referencedParentColumns catalog parent foreignKey))
parentForeignKeyEventMatches _ _ _ _ _ = False

-- Only the updating and deleting MERGE arms act on existing parent keys.
-- In particular INSERT values are not assignments to an existing key.
mergeParentWrites :: [MergeArm Ident] -> [(WriteKind, [Ident])]
mergeParentWrites = mapMaybe $ \case
    MergeAdds _ -> Nothing
    MergeAddsPosition _ -> Nothing
    MergeSetsPosition _ -> Nothing
    MergeAddsFrom {} -> Nothing
    MergeSetsFrom {} -> Nothing
    MergeSets columns -> Just (UpdateWrite UpdateFilteredRows, columns)
    MergeRemoves -> Just (DeleteWrite DeleteFilteredRows, [])

-- DuckDB checks incoming FK entries for DELETE, TRUNCATE and UPDATE
-- (including MERGE arms), even without a key assignment when replacing a
-- row. Read the child before replacing the parent frontier (they may be
-- the same table). A pending child change can leave committed entries
-- visible; use the opening snapshot of the same child generation.
duckDBParentForeignKeyDeps ::
    ScanState -> Eval -> RelationKey -> WriteKind -> [Ident] -> DmlOutput -> Set StatementId
duckDBParentForeignKeyDeps scan eval parent kind columns output
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , sessForeignKeyChecks session =
        replacementReleases `Set.union` rowChecks
    | otherwise = Set.empty
    where
        session = evalSession eval
        catalog = evalCatalog eval
        incoming = referencingForeignKeys session catalog parent
        parentRelation = lookupRelation catalog parent
        events = case kind of
            MergeWrite arms -> mergeParentWrites arms
            _ -> [(kind, columns)]
        reinsertsRows
            | Just relation <- parentRelation
            , not (null incoming) || not (Map.null (relDetachedForeignKeys relation)) =
                any (reinserts relation) events
            | otherwise = False
        reinserts relation (event, inputs) =
            snd (duckDBUpdateOrderImpact eval parent relation event inputs output)
        replacementReleases
            | reinsertsRows =
                foldMap (`detachedKeyDeps` const True) parentRelation
            | otherwise = Set.empty
        rowChecks
            | checks@(_ : _) <- filter matching incoming =
                -- In autocommit, the preceding close keeps child changes
                -- out of an independently retained earlier transaction.
                Set.fromList (maybeToList (evalTransactionBoundary eval))
                    `Set.union` foldMap readChild checks
            | otherwise = Set.empty
        truncateRows = case kind of
            TruncateWrite TruncateRestrict _ -> True
            _ -> False
        changedEvents =
            [ (event, changedParentColumns session catalog parent inputs)
            | (event, inputs) <- events
            ]
        matching (_, _, foreignKey) =
            truncateRows || reinsertsRows || any (checksKey foreignKey) changedEvents
        checksKey foreignKey (event, changed) =
            parentForeignKeyEventMatches catalog parent changed event foreignKey
        snapshot
            | evalTransactionActive eval = frameCatalog <$> listToMaybe (scanTransactions scan)
            | otherwise = Nothing

        readChild (_, state, foreignKey) =
            readKeys catalog child childColumns `Set.union` fromMaybe Set.empty oldValues
            where
                child = constraintStateTable state
                childColumns = foreignKeyChildColumns foreignKey
                oldValues = do
                    old <- snapshot
                    generation <- lookupRelation catalog child >>= relDefinition
                    previous <- findGeneration old child generation
                    pure (readKeys old previous childColumns)

        readKeys source child inputs = relationReadDeps session source child ReadData inputs False

        -- A rename keeps the generation, while a fresh same-name table
        -- has no committed entries in this transaction's opening catalog.
        findGeneration old child generation
            | Just relation <- lookupRelation old child
            , relDefinition relation == Just generation =
                Just child
            | [previous] <-
                [ key
                | (key, relation) <- Map.toList (catalogRelations old)
                , relDefinition relation == Just generation
                ] =
                Just previous
            | otherwise = Nothing

foreignKeyConstraintDeps :: ConstraintState -> Set StatementId
foreignKeyConstraintDeps state =
    Set.fromList (catMaybes [constraintDefinition state, constraintRestoredBy state])

applyForeignKeys :: StatementId -> RelationKey -> WriteKind -> [Ident] -> State Eval ()
applyForeignKeys sid key kind columns = do
    eval <- get
    let catalog = evalCatalog eval
        noReferences =
            Set.null (catalogForeignKeyIds catalog)
                && maybe True (Map.null . relDetachedForeignKeys) (lookupRelation catalog key)
    if not (sessForeignKeyChecks (evalSession eval)) || noReferences
        then pure ()
        else do
            modify' (\current -> applyChildChecks current key kind columns)
            applyParentActions sid key kind columns

-- A read inside the transaction may need the opener even before
-- COMMIT is scanned. A PostgreSQL simple-query batch can be atomic
-- without any explicit opener, so its boundaries cannot be inferred.
deferCheck :: ConstraintKey -> ForeignKey -> Eval -> Eval
deferCheck ckey fk eval
    | not effectiveDeferred = addSetBy eval
    | evalTransactionActive eval
    , Just opener <- evalTransactionBoundary eval =
        addDeps (Set.singleton opener) (addSetBy eval {evalDeferredCheck = True})
    | evalTransactionActive eval || sessDefaultRelationSchema (evalSession eval) == Just PostgreSQLPublic =
        addBarrier
            (ScopedBarrier GlobalScope DeferredForeignKeyBarrier (Just "implicit deferred check boundary"))
            (addSetBy eval)
    | otherwise = addSetBy eval
    where
        session = evalSession eval
        overrides = sessTxConstraintModes session
        activeOverride
            | sessDefaultRelationSchema session == Just PostgreSQLPublic
            , foreignKeyDeferrable fk =
                Map.lookup ckey (ctoNamedOverrides overrides) <|> ctoDefaultDeferred overrides
            | otherwise = Nothing
        effectiveDeferred = maybe (foreignKeyInitiallyDeferred fk) fst activeOverride
        addSetBy e = markTemporal $ case activeOverride of
            Just (_, setter) -> addDeps (Set.singleton setter) e
            Nothing -> e
        markTemporal e
            | temporalKey (foreignKeyChildKey fk) = e {evalPgMayAbort = True}
            | otherwise = e

applyChildChecks :: Eval -> RelationKey -> WriteKind -> [Ident] -> Eval
applyChildChecks eval key kind _columns = case kind of
    InsertWrite _ -> Foldable.foldl' checkParent eval (allForeignKeys catalog)
    UpdateWrite _ -> Foldable.foldl' checkParent eval (allForeignKeys catalog)
    MergeWrite {} -> Foldable.foldl' checkParent eval (allForeignKeys catalog)
    _ -> eval
    where
        catalog = evalCatalog eval
        session = evalSession eval
        -- PostgreSQL clones a partition parent's FK checks on the leaf.
        -- Keep the original owner and binding instead of inventing cloned
        -- catalog entries. Ordinary INHERITS does not copy these checks.
        owners
            | sessDefaultRelationSchema session == Just PostgreSQLPublic =
                relationAndAncestors session catalog relPartitionParents key
            | otherwise = Set.singleton key
        checkParent current (ckey, state, foreignKey)
            | Set.notMember owner owners = current
            | otherwise = deferCheck ckey foreignKey (addDeps (Set.union ownerDeps parentDeps) current)
            where
                owner = constraintStateTable state
                ownerDeps
                    | owner == key = Set.empty
                    | otherwise = relationDefinitionDeps catalog owner
                parentDeps =
                    Set.unions
                        [ relationReadDeps session catalog parentKey ReadData [] False
                        | parentKey <- foreignKeyParentKeys session catalog owner foreignKey
                        ]

applyParentActions :: StatementId -> RelationKey -> WriteKind -> [Ident] -> State Eval ()
applyParentActions sid key (MergeWrite arms) _ =
    forM_ (mergeParentWrites arms) (uncurry (applyParentActions sid key))
applyParentActions sid key kind columns = do
    initial <- get
    let catalog = evalCatalog initial
        session = evalSession initial
        fks = referencingForeignKeys session catalog key
        parent = lookupRelation catalog key
        changed = changedParentColumns session catalog key columns
        -- The snapshot that retained a former child can also keep its
        -- FK checks alive. Keep the release, not a cascade into that child.
        release matches = forM_ parent $ \relation ->
            modify' (addDeps (detachedKeyDeps relation matches))
        referentialAction (DeleteWrite _) = foreignKeyOnDelete
        referentialAction (UpdateWrite _) = foreignKeyOnUpdate
        referentialAction _ = const NoAction
        writeChild childKey childKind childColumns = do
            current <- get
            let signature = writeSignature childKind childColumns
            if Set.member (childKey, signature) (evalVisitedWrites current)
                then pure ()
                else do
                    case evalCapturedCascades current of
                        Nothing -> pure ()
                        Just captured ->
                            let
                                -- SQLite temp keys have no schema component in the
                                -- graph; the JSON write target has no separate temp bit.
                                name
                                    | Just SQLiteMain <- sessDefaultRelationSchema session
                                    , relationKeyTemp childKey
                                    , Name [part] <- relationKeyName childKey =
                                        Name [Ident "temp", part]
                                    | otherwise = relationKeyName childKey
                                target = NameRef name (relationKeyTemp childKey)
                                effect =
                                    DataWrite
                                        { dataWriteTarget = target
                                        , dataWriteKind = childKind
                                        , dataWriteColumns = childColumns
                                        , dataWriteUnqualifiedColumns = []
                                        , dataWriteExplicitTargetGroups = []
                                        , dataWriteReads = []
                                        , dataWriteOnly = False
                                        , dataWriteOutput = NoDmlOutput
                                        }
                             in
                                modify' (\eval -> eval {evalCapturedCascades = Just (effect : captured)})
                    writeRelationFrom ForeignKeyAction sid childKey childKind childColumns False
        applyReferentialAction action ckey childKey foreignKey =
            case (referentialAction action foreignKey, action) of
                (Cascade, DeleteWrite _) ->
                    -- Only matching children are deleted, even when the parent
                    -- delete is unfiltered (nullable foreign keys can survive).
                    writeChild childKey (DeleteWrite DeleteFilteredRows) []
                (Cascade, UpdateWrite _) ->
                    writeChild childKey (UpdateWrite UpdateFilteredRows) (foreignKeyChildColumns foreignKey)
                (SetNull, _) ->
                    writeChild childKey (UpdateWrite UpdateFilteredRows) (foreignKeyChildColumns foreignKey)
                (SetDefault, _) -> do
                    let childColumns = foreignKeyChildColumns foreignKey
                    -- A referential action can assign a sequence-backed
                    -- default on the child, including a revisited target.
                    evaluateColumnDefaults
                        (unboundMariaDefault "MariaDB default in a referential action")
                        sid
                        [childKey]
                        (DefaultsAssigned childColumns)
                    writeChild childKey (UpdateWrite UpdateFilteredRows) childColumns
                (Restrict, _) -> recordRowDependentCheck childKey
                (NoAction, _) -> modify' (deferCheck ckey foreignKey) >> recordRowDependentCheck childKey
                _ -> pure ()
        recordRowDependentCheck childKey =
            modify' $ \current ->
                addDeps (relationReadDeps session catalog childKey ReadData [] False) $
                    current {evalDropForeignKeyCheck = True <$ evalDropForeignKeyCheck current}
        parentAction (ckey, state, foreignKey)
            | not (parentForeignKeyEventMatches catalog key changed kind foreignKey) = pure ()
            | otherwise = applyReferentialAction kind ckey (constraintStateTable state) foreignKey
        cascadeTruncate (_, state, _) =
            writeChild (constraintStateTable state) (TruncateWrite TruncateCascade ContinueIdentity) []
        addForeignKeyDep (_, state, _) =
            let childDeps = relationReadDeps session catalog (constraintStateTable state) ReadSchema [] False
             in modify' (addDeps (childDeps `Set.union` foreignKeyConstraintDeps state))
        foldActions = Foldable.traverse_ parentAction fks
        foldForeignKeyDeps = Foldable.traverse_ addForeignKeyDep fks
    case kind of
        DeleteWrite _ -> release (const True) >> foldActions
        UpdateWrite _ -> release (affectsParentKey changed) >> foldActions
        TruncateWrite TruncateCascade _ -> Foldable.traverse_ cascadeTruncate fks
        TruncateWrite {} -> release (const True) >> foldForeignKeyDeps
        _ -> pure ()

-- Refresh
processRefresh :: StatementId -> RefreshOp -> State Eval ()
processRefresh sid refresh =
    modify' $ \eval ->
        let session = evalSession eval
            catalog = evalCatalog eval
            keys =
                [ (key, relation)
                | key <- resolveRelationKeys session catalog (refreshTarget refresh)
                , Just relation <- [lookupRelation catalog key]
                ]
         in if concurrently && population == ViewUnpopulated
                then addBarrier (invalidPopulation "CONCURRENTLY cannot be used with WITH NO DATA") eval
                else case keys of
                    _ : _ : _ -> ambiguousMutation eval
                    [] -> eval
                    [(key, relation)] -> refreshRelation session catalog key relation eval
    where
        population = refreshPopulation refresh
        mode = populationReadMode population
        concurrently = refreshConcurrently refresh

        invalidPopulation detail =
            ScopedBarrier GlobalScope MaterializedViewPopulationBarrier (Just detail)

        refreshRelation session catalog key relation eval
            | relKind relation /= MaterializedViewRelation =
                addBarrier
                    ( ScopedBarrier
                        ( if isJust (definedRelationKind catalog key)
                            then GlobalScope
                            else RelationScope (refreshTarget refresh)
                        )
                        UnknownViewBarrier
                        (Just "refresh target is not a materialized view")
                    )
                    withTarget
            | concurrently && relViewPopulation relation == Just ViewUnpopulated =
                addBarrier
                    (invalidPopulation "CONCURRENTLY requires a populated materialized view")
                    withTarget
            | concurrently && missingConcurrentRefreshIndex catalog relation =
                addBarrier
                    (invalidPopulation "CONCURRENTLY requires a unique non-partial column index")
                    withTarget
            | otherwise =
                if Set.null unpopulated
                    then fenceDeferredSequences (withSources {evalCatalog = insertRelation key refreshed catalog})
                    else withSources
            where
                targetDeps =
                    relationReadDeps session catalog key ReadSchema [] False
                        `Set.union` ( if concurrently
                                        then relDataWrites relation `Set.union` relDroppedCheckingIndexes relation
                                        else Set.empty
                                    )
                withTarget = addTouches (relationTouchKeys key) (addDeps targetDeps eval)
                bound = viewSourcesBound session (relKind relation)
                resolveSource
                    | bound = \s c -> storedViewSourceKeys s c key relation
                    | otherwise = resolveRelationKeys
                sourceReads = [readFact {readMode = mode} | readFact <- relSourceReads relation]
                unpopulated =
                    unpopulatedReadSources
                        catalog
                        mode
                        [ sourceKey
                        | readFact <- sourceReads
                        , sourceKey <- resolveSource session catalog (readSource readFact)
                        ]
                unresolved =
                    [ ScopedBarrier
                        (RelationScope reference)
                        UnresolvedViewSourceBarrier
                        (Just "unresolved materialized view refresh source")
                    | bound && mode == ReadData
                    , reference <- Set.toList (relUnresolvedSources relation)
                    ]
                withSources =
                    addReadBarriers
                        unresolved
                        (Foldable.foldl' (processReadWith (Just key) resolveSource) withTarget sourceReads)
                -- Stored sequence expressions are not replayed as exact catalog
                -- effects yet. Only a data refresh can evaluate them.
                fenceDeferredSequences
                    | mode == ReadData && relDeferredSequenceEffects relation =
                        addBarrier
                            (ScopedBarrier GlobalScope UnknownStatementBarrier (Just "unmodeled refresh-time sequence effects"))
                    | otherwise = id
                refreshed =
                    relation
                        { relViewPopulation = population <$ relViewPopulation relation
                        , relViewPopulationUncertain = False
                        , relDataWrites = Set.singleton sid
                        , relCardinalityWrites = Set.singleton sid
                        , relScanOrderWrites = Set.empty
                        , relColumnWrites = Map.empty
                        }
