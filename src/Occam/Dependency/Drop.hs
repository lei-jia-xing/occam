{-# LANGUAGE OverloadedLabels #-}

-- | DROP: objects, relation cascades, and schema contents.
module Occam.Dependency.Drop (
    processDrop,
    InsertBindingDrop (..),
    disputedViewInsertSource,
    markResolutionChange,
    markViewSourceRelease,
    dropOne,
    recordDroppedForeignKeys,
    recordDroppedViewBindings,
    recordViewTypeReleases,
    removeRelationCascade,
    detachRelationBindings,
    duckDBSchemaHasKnownMembers,
    possibleDuckSchemaChange,
    duckDBHasProvenTypeDependents,
) where

import Control.Monad.Trans.State.Strict (State, get, modify')
import Data.Foldable qualified as Foldable
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (
    Constraint (..),
    DeleteScope (..),
    DropMode (..),
    DropObject (..),
    DropOp (..),
    ForeignKey (..),
    Ident (..),
    IndexRef (..),
    IndexShape (..),
    InlineIndexKind (..),
    KeyColumns (..),
    Name (..),
    NameRef (..),
    ReadFact (readSource),
    ReadMode (ReadData),
    RelationKind (..),
    TriggerRef,
    WriteKind (..),
    lowerIdent,
    sameKeyMembers,
    temporalKey,
 )
import Occam.Core.Semantics (
    BarrierReason (UnknownDropBarrier),
    BarrierScope (GlobalScope, ObjectScope),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    ObjectRef (..),
    ScopedBarrier (..),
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
import Occam.Dependency.Query (
    allForeignKeys,
    childrenOf,
    detachedKeyDeps,
    detachedRelationDeps,
    domainStateAllDeps,
    domainStateDeps,
    duckDBBoundForeignKeyChildren,
    duckDBHasBoundForeignKeyChild,
    duckDBPossibleSequenceDefaultOwners,
    duckDBSequenceDefaultOwners,
    exactReleasedObjectStillVacant,
    exactReleasedRelationStillVacant,
    foreignKeyParentKeys,
    indexRelationKey,
    lookupForeignKey,
    mayDisambiguateGeneratedName,
    namespaceDeps,
    ownedReleaseDeps,
    ownedSequencesForRelation,
    partitionChildrenOf,
    postgresBoundTypeCandidates,
    reachableRelations,
    recordForeignKeyRemovals,
    recordViewBindingReleases,
    relationAllDeps,
    relationConstraintDeps,
    relationDefinitionDeps,
    relationTargetDeps,
    releaseGeneratedObjects,
    releaseNamedObject,
    releaseRelationObjectNames,
    releaseRowType,
    sequenceAccessDeps,
    sqliteExactRelationSlotHasIndex,
    sqliteExplicitSlot,
    sqliteTriggerValidationSources,
    statsStateDeps,
    typeDomainNames,
    typeShadowDeps,
    typeStateAllDeps,
    typeStateDeps,
    viewSourceRequirements,
    viewSourcesBound,
    viewValidationRequirements,
 )
import Occam.Dependency.Resolve (
    canonicalSchemaName,
    duckDBTemporarySchemaKey,
    duckDBTemporaryTypeKey,
    indexLookupPath,
    possibleDuckRelationOwner,
    possibleDuckSchemaKeys,
    postgresDomainTarget,
    postgresRowOwner,
    postgresRowTypeName,
    relationFallbackKey,
    relationSlotJustDropped,
    resolveDomainKeys,
    resolveIndexKeys,
    resolveRelationKeys,
    resolveSequenceKeys,
    resolveStatisticsKeys,
    resolveTriggerKeys,
    resolveTypeKeys,
    resolveViewSourceKeys,
    tableSequenceOwner,
    unambiguousExternalRelation,
    uncertainIndexDrop,
    uncertainTypeOwner,
 )
import Occam.Dependency.Schema (
    SchemaContents (..),
    indexKeyInSchema,
    relationInSchema,
    schemaContains,
    schemaContents,
    schemaContentsEmpty,
    sequenceInSchema,
    triggerKeyInSchema,
 )
import Occam.Dependency.State (
    BarrierKey (..),
    Catalog (..),
    ConstraintKey,
    ConstraintState (..),
    DefaultSequenceBinding (..),
    DefinitionState (..),
    DomainState (..),
    DuckMacroState (..),
    Eval (..),
    IndexKey (..),
    IndexState (..),
    OwnedKey (..),
    RelationKey (..),
    RelationNameEvent (..),
    RelationState (..),
    RemovalInfo (..),
    RemovalKind (..),
    ScanState,
    SequenceKey (..),
    SequenceState (..),
    SessionState (sessDefaultRelationSchema, sessForeignKeyChecks, sessSettingsSurviveRollback),
    StatisticsState (..),
    TriggerState (..),
    TypeState (..),
    addBarrier,
    addDeps,
    addTouch,
    addTouches,
    ambiguousMutation,
    clearRelationObjects,
    clearRemovedRelationTarget,
    definedRelationKind,
    deleteConstraint,
    deleteDomain,
    deleteIndex,
    deleteSequence,
    deleteStatistics,
    deleteTrigger,
    deleteType,
    duckDBReadOnlyCatalogBarrier,
    duckDBReadOnlyRelationBarrier,
    lookupRelation,
    modifyCatalog,
    modifyRelation,
    nameLast,
    nameSuffix,
    newRelation,
    recordOwnedRelease,
    recordRelationNameEvent,
    recordRemovedColumn,
    recordRemovedRelation,
    removeShapeColumns,
    ruleBindings,
 )
import Occam.Dependency.State.Catalog (
    definitionOrigins,
    definitionStateDeps,
    indexOrigins,
    recordDetachedColumnDeps,
    sequenceOrigins,
    triggerOrigins,
 )
import Occam.Dependency.Write (applyParentActions)
import Optics.Core ((%~), (&))

{- | Apply a DROP operation to each object in source order. PostgreSQL
checks a multi-target hierarchy drop atomically, not one subtree at a time.
-}
processDrop :: ScanState -> StatementId -> DropOp -> State Eval ()
processDrop scan sid dropOp = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        objects = dropObjects dropOp
        roots =
            [ key
            | DropRelation ref _ <- objects
            , key <- resolveRelationKeys session catalog ref
            ]
    case () of
        _
            -- IF EXISTS does not hide a wrong-kind occupant on these engines.
            -- Check all targets before applying any catalog changes.
            | sessDefaultRelationSchema session `elem` [Just SQLiteMain, Just DuckDBMain, Just PostgreSQLPublic]
            , any (wrongRelationKind session catalog) objects ->
                modify'
                    (addBarrier (ScopedBarrier GlobalScope UnknownDropBarrier (Just "DROP relation target kind")))
            | sessDefaultRelationSchema session == Just PostgreSQLPublic
            , not (null roots)
            , let affected = relationDropGroup session (dropMode dropOp) catalog roots
            , disputedViewInsertSource catalog (WholeRelations (Set.fromList roots)) affected ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownDropBarrier (Just "possible PostgreSQL view binding before DROP"))
                    )
            | sessDefaultRelationSchema session == Just PostgreSQLPublic
            , dropMode dropOp == DropRestrict
            , let group = Set.fromList roots
            , any (uncertainRuleDependency group) (Map.toList (catalogRelations catalog)) ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownDropBarrier
                            (Just "possible PostgreSQL rewrite dependency before restricted DROP")
                        )
                    )
            | [DropRelation _ TableRelation] <- objects
            , [key] <- filter (`Map.member` catalogRelations catalog) roots
            , duckDBHasBoundForeignKeyChild session catalog key ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownDropBarrier
                            (Just "DuckDB cannot drop a table with a live foreign-key child")
                        )
                    )
            | not (dropIfExists dropOp)
            , any (sqliteDropSlotHasOtherClass session catalog) objects ->
                modify'
                    ( addBarrier
                        ( ScopedBarrier
                            GlobalScope
                            UnknownDropBarrier
                            (Just "SQLite DROP target's shared slot holds another object class")
                        )
                    )
            | not (dropIfExists dropOp)
            , any (alreadyReleasedRelation scan sid session catalog) objects ->
                modify'
                    (addBarrier (ScopedBarrier GlobalScope UnknownDropBarrier (Just "DROP previously released relation")))
            | not (dropIfExists dropOp)
            , any (alreadyReleasedOwnedObject scan sid session catalog) objects ->
                modify'
                    ( addBarrier
                        (ScopedBarrier GlobalScope UnknownDropBarrier (Just "DROP previously released catalog object"))
                    )
            | viewSourcesBound session ViewRelation
            , length objects > 1
            , not (all (null . childrenOf session catalog) roots) ->
                modify' ambiguousMutation
            | otherwise -> do
                Foldable.traverse_ dropTarget objects
                modify' (recordDroppedSqliteTriggerBindings sid catalog)
    where
        uncertainRuleDependency targets (owner, relation) =
            Set.notMember owner targets
                && any
                    (any (any ((`Set.member` targets) . fst) . ruleBindings))
                    (relRuleRoutes relation)
        dropTarget (DropRelation reference TableRelation)
            | dropImplicitDelete dropOp = dropSqliteTable sid reference
        dropTarget object = dropOne sid (dropMode dropOp) object

data InsertBindingDrop = WholeRelations (Set RelationKey) | SourceColumns

-- A replacement can fail without releasing the old binding. Even on the
-- same source a different WHERE may change whether DROP COLUMN succeeds.
disputedViewInsertSource :: Catalog -> InsertBindingDrop -> Set RelationKey -> Bool
disputedViewInsertSource catalog scope affected = any disputed (Map.toList (catalogRelations catalog))
    where
        disputed (owner, relation) =
            let prior = Map.keysSet (relPriorInsertRoutes relation)
                current = relSources relation
                canDiffer = case scope of
                    WholeRelations explicit -> Set.notMember owner explicit && prior /= current
                    SourceColumns -> True
             in not (Set.null prior) && canDiffer && not (Set.disjoint affected (prior <> current))

-- A placeholder for an external relation is not proof of its kind.
wrongRelationKind :: SessionState -> Catalog -> DropObject -> Bool
wrongRelationKind session catalog (DropRelation reference expected)
    | [key] <-
        filter (`Map.member` catalogRelations catalog) (resolveRelationKeys session catalog reference)
    , Just actual <- definedRelationKind catalog key =
        actual /= expected
wrongRelationKind _ _ _ = False

-- SQLite's table/view and index names share a creation slot. A known
-- occupant in the other class proves the requested object absent only
-- in that exact database. Unlike a table/view kind mismatch, this
-- absence is suppressed by IF EXISTS. Trigger names are separate.
sqliteDropSlotHasOtherClass :: SessionState -> Catalog -> DropObject -> Bool
sqliteDropSlotHasOtherClass session catalog object
    | sessDefaultRelationSchema session /= Just SQLiteMain = False
    | otherwise = case object of
        DropRelation ref expected
            | expected `elem` [TableRelation, ViewRelation] ->
                sqliteExactRelationSlotHasIndex session catalog ref
        DropIndex ref@(NamedIndex name)
            | sqliteExplicitSlot name
            , [key] <- resolveIndexKeys session catalog ref
            , not (knownIndexSlot key)
            , Just occupant <- definedRelationKind catalog (indexRelationKey session name) ->
                occupant `elem` [TableRelation, ViewRelation]
        _ -> False
    where
        knownIndexSlot key = isJust (Map.lookup key (catalogIndexes catalog) >>= indexDefinition)

alreadyReleasedRelation :: ScanState -> StatementId -> SessionState -> Catalog -> DropObject -> Bool
alreadyReleasedRelation scan sid session catalog (DropRelation ref _)
    | sessDefaultRelationSchema session `elem` [Just DuckDBMain, Just SQLiteMain] =
        exactReleasedRelationStillVacant scan sid session catalog ref
    | otherwise = relationSlotJustDropped sid session catalog ref
alreadyReleasedRelation _ _ _ _ _ = False

alreadyReleasedOwnedObject ::
    ScanState -> StatementId -> SessionState -> Catalog -> DropObject -> Bool
alreadyReleasedOwnedObject scan sid session catalog object = case object of
    DropType name -> vacant (ObjectType name)
    DropSequence ref -> vacant (ObjectSequence ref)
    DropIndex ref -> vacant (ObjectIndex ref)
    DropTrigger ref -> vacant (ObjectTrigger ref)
    DropSchema name -> vacant (ObjectSchema name)
    _ -> False
    where
        vacant = exactReleasedObjectStillVacant scan sid session catalog

-- | Delete named type or schema definitions from a catalog map.
deleteDefinitions :: [Name] -> Map.Map Name a -> Map.Map Name a
deleteDefinitions names definitions = Foldable.foldl' (flip Map.delete) definitions names

{- | A surviving view can keep both the original source DDL and a later
replacement. The old name must be freed between those definitions.
-}
markViewSourceRelease ::
    StatementId ->
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationKey ->
    RelationState ->
    RelationState
markViewSourceRelease sid session before source viewKey relation
    | relKind relation == ViewRelation
    , not (viewSourcesBound session ViewRelation)
    , Set.member source (relSources relation) || captured || boundHere =
        relation
            { relSchemaWrites = Set.insert sid (relSchemaWrites relation)
            , relViewSourceReleases =
                if sessDefaultRelationSchema session == Just SQLiteMain && boundHere
                    then Set.insert sid (relViewSourceReleases relation)
                    else relViewSourceReleases relation
            }
    | otherwise = relation
    where
        -- A DuckDB view can capture a different generation through
        -- a nested temporary view. Attach the release to that reader,
        -- not every later reuse of the name by an unrelated statement.
        captured = case lookupRelation before source >>= relDefinition of
            Just generation -> Set.member generation (relViewBindDeps relation)
            Nothing -> False
        -- A nested reader may have retained a temporary shadow that
        -- was not present when this view was created.
        boundHere = any readsSource (relSourceReads relation)
        readsSource fact = source `elem` resolveViewSourceKeys viewKey session before (readSource fact)

-- | Record a schema write on relations whose resolution might be affected by the drop.
markResolutionChange :: SessionState -> StatementId -> RelationKey -> Catalog -> Catalog
markResolutionChange session sid dropped catalog =
    recordRelationNameEvent
        dropped
        release
        released
            { catalogRelations = Map.mapWithKey adjust (catalogRelations catalog)
            , catalogTriggers = triggers
            }
    where
        released = releaseRelationObjectNames session sid dropped catalog
        droppedName = relationKeyName dropped
        release = relationReleaseEvent session sid catalog dropped
        triggers
            | sessDefaultRelationSchema session == Just SQLiteMain
            , Just ViewRelation <- definedRelationKind catalog dropped =
                Map.map markTrigger (catalogTriggers released)
            | otherwise = catalogTriggers released
        markTrigger trigger
            | Map.member dropped (sqliteTriggerValidationSources session catalog trigger) =
                trigger {triggerViewSourceReleases = Set.insert sid (triggerViewSourceReleases trigger)}
            | otherwise = trigger
        adjust key relation
            | key /= dropped
            , nameLast droppedName == nameLast (relationKeyName key)
                || nameSuffix droppedName (relationKeyName key)
                || nameSuffix (relationKeyName key) droppedName =
                marked {relSchemaWrites = Set.insert sid (relSchemaWrites marked)}
            | otherwise = marked
            where
                releasedRules = Map.mapMaybe releaseRoute (relRuleRoutes relation)
                releaseRoute routes
                    | Set.null remaining = Nothing
                    | otherwise = Just remaining
                    where
                        remaining = Set.filter (all ((/= dropped) . fst) . ruleBindings) routes
                beforeViews
                    | releasedRules /= relRuleRoutes relation =
                        relation
                            { relRuleRoutes = releasedRules
                            , relSchemaWrites = Set.insert sid (relSchemaWrites relation)
                            }
                    | otherwise = relation
                marked = markViewSourceRelease sid session catalog dropped key beforeViews

relationReleaseEvent :: SessionState -> StatementId -> Catalog -> RelationKey -> RelationNameEvent
relationReleaseEvent session sid catalog key
    | Just generation <- lookupRelation catalog key >>= relDefinition
    , Set.member generation (catalogCopiedDeps catalog)
        || mayDisambiguateGeneratedName session catalog key generation =
        CoupledName sid
    | otherwise = DropOnly sid

-- | Apply one resolved DROP object, respecting its dependency mode.
dropOne :: StatementId -> DropMode -> DropObject -> State Eval ()
dropOne sid mode object = do
    before <- get
    case object of
        DropRelation reference TableRelation
            | Just _ <- tableSequenceOwner (evalSession before) (evalCatalog before) reference ->
                dropSequence sid mode reference
        DropRelation reference _kind -> dropRelation sid mode reference
        DropIndex reference -> do
            dropIndex sid reference
            modify' (detachIndexForeignKeys mode (evalCatalog before))
        DropTrigger reference -> dropTrigger sid reference
        DropSequence reference -> dropSequence sid mode reference
        DropType name -> dropType sid mode name
        DropDomain name -> dropDomain sid mode name
        DropStatistics name -> dropStatistics name
        DropSchema name -> dropSchema sid mode name
        DropDatabase _ -> pure ()
    modify' (finishRemovedRelations sid mode (evalCatalog before))
    case object of
        DropRelation ref expected
            | Nothing <- sessDefaultRelationSchema (evalSession before)
            , [key] <-
                filter
                    (`Map.member` catalogRelations (evalCatalog before))
                    (resolveRelationKeys (evalSession before) (evalCatalog before) ref)
            , Just actual <- definedRelationKind (evalCatalog before) key
            , (expected == ViewRelation && actual == TableRelation)
                || ( expected == TableRelation
                        && actual == ViewRelation
                        && sessSettingsSurviveRollback (evalSession before)
                   ) ->
                modify' (modifyCatalog (clearRemovedRelationTarget key))
        _ -> pure ()
    modify' (recordDroppedViewBindings sid (evalCatalog before))
    case mode of
        DropCascade -> modify' (recordDroppedForeignKeys sid (evalCatalog before))
        DropRestrict -> pure ()

-- A PostgreSQL CASCADE on a parent table, column, key or schema can
-- remove a constraint on a surviving child. That is a schema write to
-- the child just like an explicit ALTER TABLE child DROP CONSTRAINT.
-- Compare resolved keys, not the spelling of the dropped parent.
recordDroppedForeignKeys :: StatementId -> Catalog -> Eval -> Eval
recordDroppedForeignKeys sid before eval
    | Just PostgreSQLPublic <- sessDefaultRelationSchema (evalSession eval)
    , not (Set.null previous) =
        if any disputed removed
            then unknownKeyDrop eval
            else eval {evalCatalog = Foldable.foldl' mark current removed}
    | otherwise = eval
    where
        previous = catalogForeignKeyIds before
        current = evalCatalog eval
        removed =
            mapMaybe
                (lookupForeignKey before)
                (Set.toList (previous `Set.difference` catalogForeignKeyIds current))
        -- If another unique key could still satisfy the same explicit
        -- reference, matching column sets cannot establish which physical
        -- object PostgreSQL bound. Do not erase a potentially live FK.
        -- An explicit ALTER on the child already wrote its schema.
        disputed (state, fk)
            | Just child <- lookupRelation current (constraintStateTable state)
            , Set.notMember sid (relSchemaWrites child)
            , Just columns <- foreignKeyParentKey fk =
                any (hasSupport current columns) $
                    foreignKeyParentKeys (evalSession eval) before (constraintStateTable state) fk
            | otherwise = False
        mark catalog (state, _) =
            modifyRelation
                (constraintStateTable state)
                (\relation -> relation {relSchemaWrites = Set.insert sid (relSchemaWrites relation)})
                catalog

-- PostgreSQL allows an explicit column list to reference a standalone
-- unique index. An omitted column list always targets the primary key.
-- Work from the resolved index that was actually removed, not its name.
detachIndexForeignKeys :: DropMode -> Catalog -> Eval -> Eval
detachIndexForeignKeys mode before eval
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session
    , [index] <- Map.elems (Map.difference (catalogIndexes before) (catalogIndexes current))
    , indexStateUnique index
    , Just owner <- indexStateTable index =
        let matches columns = indexStateShape index == OpaqueIndex || Set.fromList (indexStateColumns index) == columns
            affected =
                [ key
                | (key, state, fk) <- allForeignKeys before
                , owner `elem` foreignKeyParentKeys session before (constraintStateTable state) fk
                , not (temporalKey (foreignKeyChildKey fk))
                , Just (EqualityColumns columns) <- [foreignKeyParentKey fk]
                , matches (Set.fromList columns)
                ]
         in case affected of
                []
                    | mode == DropRestrict
                    , Just relation <- lookupRelation before owner ->
                        addDeps (detachedKeyDeps relation matches) eval
                    | otherwise -> eval
                _
                    | mode == DropRestrict || indexStateShape index /= PlainIndex -> unknownKeyDrop eval
                    | otherwise -> eval {evalCatalog = Foldable.foldl' (flip deleteConstraint) current affected}
    | otherwise = eval
    where
        current = evalCatalog eval
        session = evalSession eval

unknownKeyDrop :: Eval -> Eval
unknownKeyDrop =
    addBarrier
        (ScopedBarrier GlobalScope UnknownDropBarrier (Just "unresolved PostgreSQL foreign-key support"))

hasSupport :: Catalog -> KeyColumns Ident -> RelationKey -> Bool
hasSupport catalog columns owner
    | Just relation <- lookupRelation catalog owner =
        any keyMatches (relConstraints relation) || any indexMatches (relIndexes relation)
    | otherwise = False
    where
        keyMatches key = case constraintValue <$> Map.lookup key (catalogConstraints catalog) of
            Just (PrimaryKeyConstraint _ xs) -> sameKeyMembers xs columns
            Just (UniqueConstraint _ xs) -> sameKeyMembers xs columns
            _ -> False
        indexMatches key
            | EqualityColumns members <- columns
            , Just index <- Map.lookup key (catalogIndexes catalog)
            , indexStateUnique index =
                indexStateShape index == OpaqueIndex
                    || Set.fromList (indexStateColumns index) == Set.fromList members
            | otherwise = False

{- | Record releases made by removing a view. Resolve its old
definition in the pre-change catalog, but annotate only surviving
sources. SQLite revalidates each view and its sources on a column drop;
it does not need a whole-relation binding release.
-}
recordDroppedViewBindings :: StatementId -> Catalog -> Eval -> Eval
recordDroppedViewBindings sid before eval
    | not (sqliteColumns || viewSourcesBound session ViewRelation)
        || Map.size previous <= Map.size remaining =
        eval
    | otherwise =
        eval {evalCatalog = Map.foldlWithKey' remember current (Map.difference previous remaining)}
    where
        current = evalCatalog eval
        previous = catalogRelations before
        remaining = catalogRelations current
        session = evalSession eval
        sqliteColumns = sessDefaultRelationSchema session == Just SQLiteMain
        remember catalog key relation
            | viewSourcesBound session (relKind relation) =
                recordViewBindingReleases
                    sid
                    requirements
                    Map.empty
                    (recordViewTypeReleases sid session relation catalog)
            | sqliteColumns
            , relKind relation == ViewRelation =
                let (columns, priorReleases) = viewValidationRequirements session before [key]
                 in recordSqliteValidationRelease sid columns priorReleases catalog
            | otherwise = catalog
            where
                requirements = viewSourceRequirements session before key relation Nothing

{- | A removed trigger, including one dropped with its owner, can
free columns named by its WHEN condition or inline reads. Its DML
target lists and a whole-row read are not bound expression inputs.
-}
recordDroppedSqliteTriggerBindings :: StatementId -> Catalog -> Eval -> Eval
recordDroppedSqliteTriggerBindings sid before eval
    | sessDefaultRelationSchema session == Just SQLiteMain
    , Map.size previous > Map.size remaining =
        eval {evalCatalog = Map.foldl' remember current (Map.difference previous remaining)}
    | otherwise = eval
    where
        session = evalSession eval
        current = evalCatalog eval
        previous = catalogTriggers before
        remaining = catalogTriggers current
        remember catalog trigger =
            let direct = sqliteTriggerValidationSources session before trigger
                (nested, prior) = viewValidationRequirements session before (Map.keys direct)
                columns = Map.unionWith Set.union direct nested
                releases = Set.union prior (triggerViewSourceReleases trigger)
             in recordSqliteValidationRelease sid columns releases catalog

-- A removed source already published the columns it released. Reuse
-- that proof for its removed reader without reconstructing the source.
recordSqliteValidationRelease ::
    StatementId -> Map.Map RelationKey (Set Ident) -> Set StatementId -> Catalog -> Catalog
recordSqliteValidationRelease sid columns prior catalog
    | Set.null prior = marked
    | otherwise = marked {catalogRelations = Map.map inherit (catalogRelations marked)}
    where
        marked = Map.foldlWithKey' record catalog columns
        record cat owner names
            | Set.null names = cat
            | otherwise =
                modifyRelation
                    owner
                    ( \relation ->
                        if relKind relation == TableRelation
                            then recordDetachedColumnDeps sid (Just names) relation
                            else relation
                    )
                    cat
        inherit relation
            | relKind relation == TableRelation =
                Map.foldlWithKey' carry relation (relDetachedColumnDeps relation)
            | otherwise = relation
        carry relation (Just names) releases
            | not (Set.disjoint prior releases) = recordDetachedColumnDeps sid (Just names) relation
        carry relation _ _ = relation

-- A DROP can remove more than the named owner (bound views or schema
-- members). Process only actual disappearances, after the ordinary DROP.
finishRemovedRelations :: StatementId -> DropMode -> Catalog -> Eval -> Eval
finishRemovedRelations sid mode before after
    | Map.size previous <= Map.size remaining = after
    | otherwise = Map.foldlWithKey' finish after (Map.difference previous remaining)
    where
        previous = catalogRelations before
        remaining = catalogRelations (evalCatalog after)
        session = evalSession after
        finish current key relation =
            let parents = relPartitionParents relation `Set.union` relInheritParents relation
                affected = foldMap (Set.fromList . resolveRelationKeys session before) parents
                -- Losing a child changes the surviving parent's routing and reads.
                mark rel = rel {relSchemaWrites = Set.insert sid (relSchemaWrites rel)}
                surviving = Foldable.foldl' (\cat parent -> modifyRelation parent mark cat) (evalCatalog current) affected
                detached = detachRelationBindings session sid relation Nothing surviving
                released = recordForeignKeyRemovals session sid key before detached
                rowReleased = releaseRowType session sid key released
                -- A snapshot can keep an index of an indirectly removed table.
                capturedIndexes =
                    [ OwnedIndex index
                    | index <- Set.toList (relIndexes relation)
                    , Just definition <- [Map.lookup index (catalogIndexes before) >>= indexDefinition]
                    , Set.member definition (catalogCopiedDeps before)
                    ]
                -- An implicitly removed table or view also frees its named slot.
                named
                    | Just PostgreSQLPublic <- sessDefaultRelationSchema session =
                        Foldable.foldl'
                            (flip (releaseNamedObject session sid))
                            (recordRelationNameEvent key (relationReleaseEvent session sid before key) rowReleased)
                            capturedIndexes
                    | otherwise = rowReleased
                (catalog0, prior) = releaseGeneratedObjects session sid key before named
                ownedSeqs =
                    if sessDefaultRelationSchema session == Just PostgreSQLPublic
                        then ownedSequencesForRelation key before
                        else []
                ownedSeqDeps = foldMap (sequenceOrigins . snd) ownedSeqs
                ownedSeqTouches = concatMap (sequenceTouchKeys . fst) ownedSeqs
                releaseOwnedSeq cat (seqKey, _)
                    | Map.member seqKey (catalogSequences cat) =
                        deleteSequence seqKey (releaseNamedObject session sid (OwnedSequence seqKey) cat)
                    | otherwise = cat
                withoutOwnedSeqs = Foldable.foldl' releaseOwnedSeq catalog0 ownedSeqs
                catalog = recordRemovedRelation key (RemovalInfo RemovedByDrop sid Nothing) withoutOwnedSeqs
                done =
                    addTouches
                        ownedSeqTouches
                        (addDeps (prior `Set.union` ownedSeqDeps) (current {evalCatalog = catalog}))
             in case postgresRowTypeName session key of
                    Just name
                        | hasTypeDependents name catalog ->
                            cascadeRowType name catalog done
                    _ -> done

        -- A composite type can lose just one attribute, not its whole
        -- definition. The catalog does not track attribute ownership.
        cascadeRowType name catalog current
            | mode == DropRestrict = unknown "dependent PostgreSQL row type" current
            | Map.size (catalogTypes stripped) < Map.size (catalogTypes catalog) =
                unknown "PostgreSQL row type cascade into a composite type" current
            | otherwise = (addTouches touches (addDeps deps current)) {evalCatalog = stripped}
            where
                (stripped, touches, deps) = cascadeDropItemWithTouches session (Just sid) (Left name) catalog
        unknown reason = addBarrier (ScopedBarrier GlobalScope UnknownDropBarrier (Just reason))

dropRelation :: StatementId -> DropMode -> NameRef -> State Eval ()
dropRelation sid mode reference = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        keys = resolveRelationKeys session catalog reference
        existing = filter (`Map.member` catalogRelations catalog) keys
    case existing of
        [] ->
            let recordExternal = case keys of
                    [key]
                        | unambiguousExternalRelation session reference ->
                            modifyCatalog (recordRemovedRelation key (RemovalInfo RemovedByDrop sid Nothing))
                    _ -> id
             in modify' (recordExternal . addTouch (RelationBarrierKey (relationFallbackKey session reference)))
        _
            | possibleDuckRelationOwner session reference ->
                -- The mutation may be a no-op on a different owner.
                let mark relation = relation {relSchemaWrites = Set.insert sid (relSchemaWrites relation)}
                    held = Foldable.foldl' (\cat key -> modifyRelation key mark cat) catalog existing
                    deps = foldMap (relationAllDeps session catalog) existing
                 in modify' (\current -> (ambiguousMutation (addDeps deps current)) {evalCatalog = held})
        _ : _ : _ -> modify' ambiguousMutation
        [key]
            | Just barrier <- duckDBReadOnlyRelationBarrier eval key
            , Just kind <- definedRelationKind catalog key
            , kind `elem` [TableRelation, ViewRelation] ->
                modify' (addBarrier barrier)
            | Just rel <- lookupRelation catalog key
            , not (Set.null (relCreationFallbacks rel)) ->
                modify' ambiguousMutation
        [key] ->
            let group = relationDropGroup session mode catalog [key]
                rowTypes = mapMaybe (postgresRowTypeName session) (Set.toList group)
                allowed = relationDropAllowed session mode group catalog
                blockedHierarchy =
                    not allowed && viewSourcesBound session ViewRelation && not (null (childrenOf session catalog key))
             in if possibleTypeDrop session catalog group rowTypes || blockedHierarchy
                    then modify' ambiguousMutation
                    else modify' $ \current ->
                        let currentCatalog = evalCatalog current
                            relation = fromMaybe (newRelation TableRelation) (lookupRelation currentCatalog key)
                            -- PostgreSQL CASCADE removes incoming keys itself;
                            -- DuckDB and InnoDB still require the detach.
                            releases
                                | mode == DropCascade, Just PostgreSQLPublic <- sessDefaultRelationSchema session = Set.empty
                                | otherwise = detachedRelationDeps relation
                            deps =
                                relationAllDeps session currentCatalog key
                                    `Set.union` relationTargetDeps session currentCatalog key reference
                                    `Set.union` relationConstraintDeps currentCatalog relation
                                    `Set.union` releases
                            dropped
                                | allowed =
                                    removeRelationGroup session mode group (markResolutionChange session sid key currentCatalog)
                                | otherwise = currentCatalog
                         in (addTouches (relationTouchKeys key) (addDeps deps current))
                                { evalCatalog = dropped
                                }

-- SQLite performs an implicit delete with FK checks enabled. The dropped
-- table's own triggers are removed first; triggers on cascaded children can
-- still run. SQLite does not remove incoming FK definitions from those children.
-- https://www.sqlite.org/foreignkeys.html#fk_schemacommands
dropSqliteTable :: StatementId -> NameRef -> State Eval ()
dropSqliteTable sid reference = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
        keys = resolveRelationKeys session catalog reference
        existing = filter (`Map.member` catalogRelations catalog) keys
    case existing of
        [] ->
            let recordExternal = case keys of
                    [key]
                        | unambiguousExternalRelation session reference ->
                            modifyCatalog (recordRemovedRelation key (RemovalInfo RemovedByDrop sid Nothing))
                    _ -> id
             in modify' (recordExternal . addTouch (RelationBarrierKey (relationFallbackKey session reference)))
        _ : _ : _ -> modify' ambiguousMutation
        [key]
            | Just relation <- lookupRelation catalog key
            , relKind relation == TableRelation -> do
                let deps =
                        relationAllDeps session catalog key
                            `Set.union` relationTargetDeps session catalog key reference
                            `Set.union` relationConstraintDeps catalog relation
                    finishDrop =
                        modifyCatalog
                            ( recordRemovedRelation key (RemovalInfo RemovedByDrop sid Nothing)
                                . recordForeignKeyRemovals session sid key catalog
                                . clearRelationObjects key
                                . markResolutionChange session sid key
                            )
                modify' (addTouches (relationTouchKeys key) . addDeps deps)
                if not (sessForeignKeyChecks session)
                    then modify' finishDrop
                    else do
                        modify' $ \current ->
                            current
                                { evalCatalog = Foldable.foldl' (flip deleteTrigger) catalog (relTriggers relation)
                                , evalDropForeignKeyCheck = Just False
                                }
                        applyParentActions sid key (DeleteWrite DeleteAllRows) []
                        modify' $ \current ->
                            let restored = current {evalDropForeignKeyCheck = evalDropForeignKeyCheck eval}
                             in case evalDropForeignKeyCheck current of
                                    Just True ->
                                        -- Success depends on live rows and deferred checks.
                                        addBarrier
                                            (ScopedBarrier GlobalScope UnknownDropBarrier (Just "SQLite DROP TABLE foreign-key check"))
                                            restored
                                                { evalCatalog = catalog
                                                , evalVisitedTriggers = evalVisitedTriggers eval
                                                , evalVisitedWrites = evalVisitedWrites eval
                                                }
                                    _ -> finishDrop restored
            | otherwise ->
                modify'
                    (addBarrier (ScopedBarrier GlobalScope UnknownDropBarrier (Just "SQLite DROP TABLE target kind")))

rememberIndexDrop :: StatementId -> Bool -> RelationState -> RelationState
rememberIndexDrop sid checksRows rel
    | checksRows = rel {relDroppedCheckingIndexes = Set.insert sid (relDroppedCheckingIndexes rel)}
    | otherwise = rel {relDroppedOtherIndexes = Set.insert sid (relDroppedOtherIndexes rel)}

rememberReleasedIndexColumns ::
    SessionState -> StatementId -> IndexState -> RelationState -> RelationState
rememberReleasedIndexColumns session sid index relation
    | sessDefaultRelationSchema session `elem` [Just SQLiteMain, Just DuckDBMain] =
        recordDetachedColumnDeps sid inputs relation
    | otherwise = relation
    where
        inputs
            | indexStateShape index == OpaqueIndex = Nothing
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , null (indexStateColumns index) =
                Nothing
            | otherwise = Just (Set.fromList (indexStateColumns index))

dropIndex :: StatementId -> IndexRef -> State Eval ()
dropIndex sid reference = do
    eval <- get
    let session = evalSession eval
        catalog = evalCatalog eval
    case () of
        _
            | uncertainIndexDrop session catalog reference -> modify' ambiguousMutation
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , [key] <- resolveIndexKeys session catalog reference
            , Just index <- Map.lookup key (catalogIndexes catalog)
            , Just _ <- indexDefinition index
            , Just owner <- indexStateTable index
            , Just barrier <- duckDBReadOnlyRelationBarrier eval owner ->
                modify' (addBarrier barrier)
            | otherwise -> dropKnownIndex sid reference eval

dropKnownIndex :: StatementId -> IndexRef -> Eval -> State Eval ()
dropKnownIndex sid reference eval = do
    -- A prior release can be what exposed this index to DROP. The
    -- earlier namesake may still be needed by a write before that release.
    let prior = evalCatalog eval
        path = indexLookupPath (evalSession eval) reference
        releases =
            foldMap
                (ownedReleaseDeps (evalSession eval) prior . OwnedIndex)
                (takeWhile (`Map.notMember` catalogIndexes prior) path)
    modify' (addDeps releases)
    -- Inline MySQL/MariaDB keys live in the table constraints, not in
    -- catalogIndexes. Their generated index names need not be the constraint
    -- names. Record a possible release without guessing which key to erase.
    case reference of
        TableIndex table _
            | [key@(TableIndexKey owner _)] <- resolveIndexKeys (evalSession eval) prior reference
            , Map.notMember key (catalogIndexes prior)
            , Just relation <- lookupRelation prior owner -> do
                let session = evalSession eval
                    deps = relationTargetDeps session prior owner table `Set.union` relationAllDeps session prior owner
                    inlineChecksRows constraint = case constraintValue <$> Map.lookup constraint (catalogConstraints prior) of
                        Just UniqueConstraint {} -> True
                        Just (IndexConstraint _ _ IndexUnique) -> True
                        Just (IndexConstraint _ _ (IndexNonUnique shape)) -> shape /= PlainIndex
                        _ -> False
                    detach =
                        rememberIndexDrop
                            sid
                            (any inlineChecksRows (relConstraints relation))
                modify' $ \current ->
                    current
                        & addTouches (indexTouchKeys key (Just owner))
                        & addDeps deps
                        & modifyCatalog (recordOwnedRelease sid (OwnedIndex key) . modifyRelation owner detach)
        _ -> pure ()
    dropTableOwned
        TableOwnedDropSpec
            { ownedResolve = \session catalog -> resolveIndexKeys session catalog reference
            , ownedLookup = \key -> Map.lookup key . catalogIndexes
            , ownedDelete = \key -> releaseNamedObject (evalSession eval) sid (OwnedIndex key) . deleteIndex key
            , ownedTouches = indexTouchKeys
            , ownedTable = indexStateTable
            , ownedDeps = indexOrigins
            , ownedDetach = \key state rel ->
                rememberReleasedIndexColumns (evalSession eval) sid state $
                    rememberIndexDrop
                        sid
                        (indexStateUnique state || indexStateShape state /= PlainIndex)
                        rel {relIndexes = Set.delete key (relIndexes rel)}
            }

dropTrigger :: StatementId -> TriggerRef -> State Eval ()
dropTrigger sid reference =
    dropTableOwned
        TableOwnedDropSpec
            { ownedResolve = \session catalog -> resolveTriggerKeys session catalog reference
            , ownedLookup = \key -> Map.lookup key . catalogTriggers
            , ownedDelete = \key -> recordOwnedRelease sid (OwnedTrigger key) . deleteTrigger key
            , ownedTouches = triggerTouchKeys
            , ownedTable = triggerStateTable
            , ownedDeps = triggerOrigins
            , ownedDetach = \key _ rel ->
                rel
                    { relTriggers = Set.delete key (relTriggers rel)
                    , relLastTriggerDrop = Just sid
                    }
            }

data TableOwnedDropSpec key st = TableOwnedDropSpec
    { ownedResolve :: SessionState -> Catalog -> [key]
    , ownedLookup :: key -> Catalog -> Maybe st
    , ownedDelete :: key -> Catalog -> Catalog
    , ownedTouches :: key -> Maybe RelationKey -> [BarrierKey]
    , ownedTable :: st -> Maybe RelationKey
    , ownedDeps :: st -> Set StatementId
    , ownedDetach :: key -> st -> RelationState -> RelationState
    }

dropTableOwned :: TableOwnedDropSpec key st -> State Eval ()
dropTableOwned spec = do
    eval <- get
    let keys = ownedResolve spec (evalSession eval) (evalCatalog eval)
    case keys of
        _ : _ : _ -> modify' ambiguousMutation
        [key] -> modify' (applyDrop key)
        [] -> pure ()
    where
        applyDrop key current =
            let catalog = evalCatalog current
                session = evalSession current
             in case ownedLookup spec key catalog of
                    Nothing -> current
                    Just state ->
                        let mTable = ownedTable spec state
                            tableDeps = maybe Set.empty (relationAllDeps session catalog) mTable
                            deps = ownedDeps spec state `Set.union` tableDeps
                            detach = maybe id (\tk -> modifyRelation tk (ownedDetach spec key state)) mTable
                         in current
                                & addTouches (ownedTouches spec key mTable)
                                & addDeps deps
                                & modifyCatalog (detach . ownedDelete spec key)

dropSequence :: StatementId -> DropMode -> NameRef -> State Eval ()
dropSequence sid mode reference =
    modify' $ \eval ->
        let catalog = evalCatalog eval
            keys = resolveSequenceKeys (evalSession eval) catalog reference
         in case keys of
                _ : _ : _ -> ambiguousMutation eval
                [key]
                    | Map.member key (catalogSequenceFallbacks catalog) -> ambiguousMutation eval
                    | Just _ <- Map.lookup key (catalogSequences catalog) >>= sequenceDefinition
                    , Just barrier <- duckDBReadOnlyCatalogBarrier eval (sequenceKeyTemp key) ->
                        addBarrier barrier eval
                    | Just state <- Map.lookup key (catalogSequences catalog) ->
                        let session = evalSession eval
                            generation = sequenceDefinition state
                            boundOwners = foldMap (duckDBSequenceDefaultOwners session catalog key) generation
                            possibleOwners =
                                filter
                                    (`notElem` boundOwners)
                                    (foldMap (duckDBPossibleSequenceDefaultOwners session catalog key) generation)
                            releaseDeps = generation >>= \gen -> Map.lookup (key, gen) (catalogSequenceDefaultReleases catalog)
                            base =
                                eval
                                    & addDeps (fromMaybe Set.empty releaseDeps)
                                    & addTouches (sequenceTouchKeys key)
                                    & addDeps (sequenceAccessDeps session catalog reference key ReadData)
                            dropIt = modifyCatalog (releaseNamedObject session sid (OwnedSequence key) . deleteSequence key)
                            notePossible current
                                | null possibleOwners = current
                                | otherwise =
                                    current
                                        & addDeps (foldMap (relationDefinitionDeps catalog) possibleOwners)
                                        & addTouches (concatMap relationTouchKeys possibleOwners)
                                        & addBarrier
                                            ( ScopedBarrier
                                                (ObjectScope (ObjectSequence reference))
                                                UnknownDropBarrier
                                                (Just "DuckDB DROP SEQUENCE may have a bound column default")
                                            )
                                        & modifyCatalog
                                            (\cat -> foldl' (\acc owner -> modifyRelation owner markSchema acc) cat possibleOwners)
                            markSchema rel = rel {relSchemaWrites = Set.insert sid (relSchemaWrites rel)}
                            attempted =
                                modifyCatalog $ \cat ->
                                    cat
                                        { catalogSequences = Map.adjust (\st -> st {sequenceRestoredBy = Just sid}) key (catalogSequences cat)
                                        }
                         in case (mode, boundOwners) of
                                (_, _)
                                    | Just PostgreSQLPublic <- sessDefaultRelationSchema session
                                    , Just origin <- sequenceOrigin state ->
                                        pgDropSequence sid mode key origin base dropIt
                                (_, [])
                                    | not (null possibleOwners) -> attempted (notePossible base)
                                (_, []) -> dropIt base
                                (DropRestrict, _) ->
                                    base
                                        & addDeps (foldMap (relationDefinitionDeps catalog) boundOwners)
                                        & addBarrier
                                            ( ScopedBarrier
                                                (ObjectScope (ObjectSequence reference))
                                                UnknownDropBarrier
                                                (Just "DuckDB DROP SEQUENCE has a bound column default")
                                            )
                                (DropCascade, _) ->
                                    -- DuckDB removes the bound table and its foreign-key descendants,
                                    -- but not ordinary views, which resolve their sources on use.
                                    let group = reachableRelations (duckDBBoundForeignKeyChildren session catalog) boundOwners
                                        mark cat owner = markResolutionChange session sid owner cat
                                        remove cat = removeRelationGroup session DropCascade group (Set.foldl' mark cat group)
                                     in notePossible base
                                            & addDeps (foldMap (relationDefinitionDeps catalog) group)
                                            & addTouches (concatMap relationTouchKeys (Set.toList group))
                                            & modifyCatalog remove
                                            & dropIt
                _ -> eval

{- | A PostgreSQL sequence is owned by no referencing table: CASCADE
removes the dependent DEFAULT expression only. Possible overload effects
are useful for replay, but are not evidence that RESTRICT must error.
-}
pgDropSequence ::
    StatementId -> DropMode -> SequenceKey -> StatementId -> Eval -> (Eval -> Eval) -> Eval
pgDropSequence sid mode key origin base dropIt =
    let catalog = evalCatalog base
        matches (EarlyPgSequenceOrigin _ old) = old == origin
        matches _ = False
        owns rel = any (any matches) (relBoundDefaultSequences rel)
        possible rel = any (any matches) (relPossibleDefaultSequences rel)
        involved = Map.keys (Map.filter (\rel -> owns rel || possible rel) (catalogRelations catalog))
        deps = foldMap (relationDefinitionDeps catalog) involved
        noted = addTouches (concatMap relationTouchKeys involved) (addDeps deps base)
        clear = Map.mapMaybe $ \refs ->
            let rest = Set.filter (not . matches) refs
             in if Set.null rest then Nothing else Just rest
        detach rel =
            rel
                { relBoundDefaultSequences = clear (relBoundDefaultSequences rel)
                , relPossibleDefaultSequences = clear (relPossibleDefaultSequences rel)
                , relSchemaWrites = Set.insert sid (relSchemaWrites rel)
                }
        -- Keep the attempted DROP reachable whether a shadowed overload
        -- made its dependency real or not. This records provenance rather
        -- than asserting that the DROP succeeded.
        attempted = modifyCatalog $ \cat ->
            cat
                { catalogSequences = Map.adjust (\st -> st {sequenceRestoredBy = Just sid}) key (catalogSequences cat)
                }
     in case (mode, involved) of
            (_, []) -> dropIt base
            (DropRestrict, _) -> attempted noted
            (DropCascade, _) ->
                dropIt
                    (modifyCatalog (\cat -> foldl' (\acc owner -> modifyRelation owner detach acc) cat involved) noted)

-- Only a real detachment frees an object for DROP RESTRICT.
-- A table drop removes all references; an ALTER may leave others.
detachRelationBindings ::
    SessionState -> StatementId -> RelationState -> Maybe RelationState -> Catalog -> Catalog
detachRelationBindings session sid before after catalog =
    let removed :: (Ord a) => (RelationState -> Set a) -> Set a
        removed refs = Set.difference (refs before) (foldMap refs after)
        types rel = Set.unions [relTableTypes rel, possibleTypes rel, Foldable.fold (relColumnTypes rel)]
        domains rel = Set.unions [relTableDomains rel, possibleDomains rel, Foldable.fold (relColumnDomains rel)]
        -- Bound views have their own replacement path. A materialized query
        -- output is detached only by changes to the resulting table.
        possibleTypes rel
            | viewSourcesBound session (relKind rel) = Set.empty
            | sessDefaultRelationSchema session == Just PostgreSQLPublic = fst (bound rel)
            | otherwise = relPossibleTypes rel
        possibleDomains rel
            | viewSourcesBound session (relKind rel) = Set.empty
            | otherwise = snd (bound rel)
        bound = postgresBoundTypeCandidates session catalog
        -- A later DROP SEQUENCE RESTRICT must retain each column release,
        -- even when several DEFAULT expressions bound the same sequence.
        columnBindings rel =
            Set.fromList
                [ (col, binding)
                | (col, refs) <-
                    Map.toList
                        (Map.unionWith Set.union (relBoundDefaultSequences rel) (relPossibleDefaultSequences rel))
                , BoundSequenceSlot _ key gen <- Set.toList refs
                , let binding = (key, gen)
                ]
        releases = Foldable.foldl' mark (catalogSequenceDefaultReleases catalog) (removed columnBindings)
        mark acc (_, binding@(key, gen))
            | (Map.lookup key (catalogSequences catalog) >>= sequenceDefinition) == Just gen =
                Map.insertWith Set.union binding (Set.singleton sid) acc
            | otherwise = acc
     in detachTypeRefs
            session
            sid
            (removed types)
            (removed domains)
            catalog {catalogSequenceDefaultReleases = releases}

{- | A removed or replaced bound view may have freed a type, a domain, or
a relation's row type. A candidate appearing in the new query is not proof
that the previous binding survived the replacement.
-}
recordViewTypeReleases :: StatementId -> SessionState -> RelationState -> Catalog -> Catalog
recordViewTypeReleases sid session relation catalog
    | viewSourcesBound session (relKind relation) =
        let (types, domains) = postgresBoundTypeCandidates session catalog relation
         in detachTypeRefs session sid types domains catalog
    | otherwise = catalog

-- A table outside the schema may have used one of its types. Its
-- removal makes the later DROP TYPE (and then DROP SCHEMA) legal.
detachTypeRefs :: SessionState -> StatementId -> Set Name -> Set Name -> Catalog -> Catalog
detachTypeRefs session sid types domains catalog =
    let markType t = t {typeStateDetached = Set.insert sid (typeStateDetached t)}
        markDomain d = d {domainStateDetached = Set.insert sid (domainStateDetached d)}
        markOwner rel = rel {relDetachedDependents = Set.insert sid (relDetachedDependents rel)}
        owners =
            Set.fromList [key | name <- Set.toList types, Just key <- [postgresRowOwner session catalog name]]
        mark :: (Ord k) => (a -> a) -> Map.Map k a -> Set k -> Map.Map k a
        mark f = Foldable.foldl' (flip (Map.adjust f))
     in catalog
            { catalogRelations = mark markOwner (catalogRelations catalog) owners
            , catalogTypes = mark markType (catalogTypes catalog) types
            , catalogDomains = mark markDomain (catalogDomains catalog) domains
            }

dropType :: StatementId -> DropMode -> Name -> State Eval ()
dropType sid mode name = do
    initial <- get
    if postgresDomainTarget (evalSession initial) (evalCatalog initial) name
        then dropDomain sid mode name
        else dropNamedType sid mode name

dropNamedType :: StatementId -> DropMode -> Name -> State Eval ()
dropNamedType sid mode name =
    dropTypeLike
        sid
        mode
        TypeLikeDropSpec
            { typeLikeResolve = \session catalog -> resolveTypeKeys session catalog name
            , typeLikeMember = \key -> Map.member key . catalogTypes
            , typeLikeDeps = \session catalog key -> Set.union (typeStateAllDeps session catalog key) (typeShadowDeps session catalog name key)
            , typeLikeBlocked = hasTypeDependents
            , typeLikeTouches = typeTouchKeys
            , typeLikeTag = Left
            }

dropDomain :: StatementId -> DropMode -> Name -> State Eval ()
dropDomain sid mode name =
    dropTypeLike
        sid
        mode
        TypeLikeDropSpec
            { typeLikeResolve = \session catalog -> resolveDomainKeys session catalog name
            , typeLikeMember = \key -> Map.member key . catalogDomains
            , typeLikeDeps = \session catalog key -> Set.union (domainStateAllDeps session catalog key) (typeShadowDeps session catalog name key)
            , typeLikeBlocked = hasDomainDependents
            , typeLikeTouches = domainTouchKeys
            , typeLikeTag = Right
            }

data TypeLikeDropSpec = TypeLikeDropSpec
    { typeLikeResolve :: SessionState -> Catalog -> [Name]
    , typeLikeMember :: Name -> Catalog -> Bool
    , typeLikeDeps :: SessionState -> Catalog -> Name -> Set StatementId
    , typeLikeBlocked :: Name -> Catalog -> Bool
    , typeLikeTouches :: Name -> [BarrierKey]
    , typeLikeTag :: Name -> Either Name Name
    }

-- A possible dependency neither proves RESTRICT must fail nor tells
-- us which table CASCADE would affect. Only guard a matching mutation.
possibleTypeDrop :: SessionState -> Catalog -> Set RelationKey -> [Name] -> Bool
possibleTypeDrop session catalog removed names
    | null names = False
    | sessDefaultRelationSchema session == Just PostgreSQLPublic =
        let (types, domains) = foldMap (postgresBoundTypeCandidates session catalog) survivors
         in not (Set.disjoint keys (typeDomainNames session catalog types domains))
    | sessDefaultRelationSchema session == Just DuckDBMain =
        not (all (Set.disjoint keys . relPossibleTypes) survivors)
    | otherwise = False
    where
        keys = Set.fromList names
        survivors = Map.withoutKeys (catalogRelations catalog) removed

dropTypeLike :: StatementId -> DropMode -> TypeLikeDropSpec -> State Eval ()
dropTypeLike sid mode spec = do
    initial <- get
    let keys = typeLikeResolve spec (evalSession initial) (evalCatalog initial)
    case keys of
        _ | any (uncertainTypeOwner (evalCatalog initial)) keys -> modify' ambiguousMutation
        _
            | possibleTypeDrop (evalSession initial) (evalCatalog initial) Set.empty keys ->
                modify' ambiguousMutation
        _ : _ : _ -> modify' ambiguousMutation
        _ -> Foldable.traverse_ (modify' . dropEntry) keys
    where
        dropEntry key eval
            | Left _ <- typeLikeTag spec key
            , Just barrier <- duckDBReadOnlyCatalogBarrier eval (duckDBTemporaryTypeKey key)
            , typeLikeMember spec key (evalCatalog eval) =
                addBarrier barrier eval
        dropEntry key eval =
            let catalog = evalCatalog eval
                deps0 =
                    if typeLikeMember spec key catalog
                        then typeLikeDeps spec (evalSession eval) catalog key
                        else Set.empty
                blocked = typeLikeBlocked spec key catalog
                detached = case (mode, typeLikeTag spec key) of
                    (DropRestrict, Left k) -> maybe Set.empty typeStateDetached (Map.lookup k (catalogTypes catalog))
                    (DropRestrict, Right k) -> maybe Set.empty domainStateDetached (Map.lookup k (catalogDomains catalog))
                    _ -> Set.empty
                eval1 = addTouches (typeLikeTouches spec key) (addDeps (Set.union deps0 detached) eval)
             in if mode == DropRestrict && blocked
                    then case typeLikeTag spec key of
                        Left k
                            | sessDefaultRelationSchema (evalSession eval) == Just DuckDBMain
                            , isJust (Map.lookup k (catalogTypes catalog) >>= typeStateDef)
                            , duckDBHasProvenTypeDependents k catalog ->
                                addBarrier
                                    (ScopedBarrier GlobalScope UnknownDropBarrier (Just "DuckDB DROP TYPE has a bound dependent"))
                                    eval1
                        _ -> eval1
                    else
                        let (catalog1, extraTouches, extraDeps) =
                                cascadeDropItemWithTouches (evalSession eval) (Just sid) (typeLikeTag spec key) catalog
                         in (addTouches extraTouches (addDeps extraDeps eval1)) {evalCatalog = catalog1}

dropStatistics :: Name -> State Eval ()
dropStatistics name = do
    initial <- get
    let session = evalSession initial
        catalog = evalCatalog initial
        keys = resolveStatisticsKeys session catalog name
    case keys of
        _ : _ : _ -> modify' ambiguousMutation
        _ -> Foldable.traverse_ dropOneStats keys
    where
        dropOneStats key =
            modify' $ \eval ->
                let catalog = evalCatalog eval
                    mState = Map.lookup key (catalogStatistics catalog)
                    deps = maybe Set.empty statsStateDeps mState
                    touches = statsTouchKeys key (statsStateTable <$> mState)
                 in eval
                        & addTouches touches
                        & addDeps deps
                        & modifyCatalog (deleteStatistics key)

hasTypeDependents :: Name -> Catalog -> Bool
hasTypeDependents = hasTypeDependentsWhere (const True)

{- | DuckDB can rebuild a table on a column alteration, releasing even
untouched columns' catalog type dependencies. Use the initial bound
ownership as proof of rejection only before a tracked schema write.
A separate type alias remains a bound dependent.
-}
duckDBHasProvenTypeDependents :: Name -> Catalog -> Bool
duckDBHasProvenTypeDependents = hasTypeDependentsWhere (Set.null . relSchemaWrites)

hasTypeDependentsWhere :: (RelationState -> Bool) -> Name -> Catalog -> Bool
hasTypeDependentsWhere attached key catalog =
    any (Set.member key . typeStateDepTypes) (Map.elems (Map.delete key (catalogTypes catalog)))
        || any (Set.member key . domainStateDepTypes) (Map.elems (catalogDomains catalog))
        || any relUsesType (Map.elems (catalogRelations catalog))
    where
        relUsesType rel =
            attached rel
                && ( Set.member key (relTableTypes rel)
                        || any (Set.member key) (Map.elems (relColumnTypes rel))
                   )

hasDomainDependents :: Name -> Catalog -> Bool
hasDomainDependents key catalog =
    any (Set.member key . typeStateDepDomains) (Map.elems (catalogTypes catalog))
        || any (Set.member key . domainStateDepDomains) (Map.elems (Map.delete key (catalogDomains catalog)))
        || any relUsesDomain (Map.elems (catalogRelations catalog))
    where
        relUsesDomain rel =
            Set.member key (relTableDomains rel)
                || any (Set.member key) (Map.elems (relColumnDomains rel))

cascadeDropItem :: SessionState -> Maybe StatementId -> Either Name Name -> Catalog -> Catalog
cascadeDropItem session mSid root cat = let (c1, _, _) = cascadeDropItemWithTouches session mSid root cat in c1

cascadeDropItemWithTouches ::
    SessionState ->
    Maybe StatementId ->
    Either Name Name ->
    Catalog ->
    (Catalog, [BarrierKey], Set StatementId)
cascadeDropItemWithTouches session mSid root initialCatalog = go Set.empty root (initialCatalog, [], Set.empty)
    where
        released key members catalog
            | Just sid <- mSid
            , Just (types, domains) <- members =
                detachTypeRefs session sid types domains (recordOwnedRelease sid (OwnedType key) catalog)
            | otherwise = catalog

        go seen item (catalog, touches, depsAcc)
            | Set.member item seen = (catalog, touches, depsAcc)
            | otherwise =
                let seen' = Set.insert item seen
                    (catalog1, itemTouches, itemDeps, depItems) = case item of
                        Left typeKey ->
                            let depTypes =
                                    [ Left tKey
                                    | (tKey, st) <- Map.toList (catalogTypes catalog)
                                    , tKey /= typeKey
                                    , Set.member typeKey (typeStateDepTypes st)
                                    ]
                                depDomains =
                                    [ Right dKey
                                    | (dKey, st) <- Map.toList (catalogDomains catalog)
                                    , Set.member typeKey (domainStateDepTypes st)
                                    ]
                                selfDeps = typeStateAllDeps session catalog typeKey
                                refs =
                                    (\st -> (typeStateDepTypes st, typeStateDepDomains st))
                                        <$> Map.lookup typeKey (catalogTypes catalog)
                                c0 = released typeKey refs (deleteType typeKey catalog)
                                (c1, relTouches, relDeps) = stripTypeFromRelations mSid typeKey c0
                             in (c1, typeTouchKeys typeKey ++ relTouches, selfDeps `Set.union` relDeps, depTypes ++ depDomains)
                        Right domainKey ->
                            let depTypes =
                                    [ Left tKey
                                    | (tKey, st) <- Map.toList (catalogTypes catalog)
                                    , Set.member domainKey (typeStateDepDomains st)
                                    ]
                                depDomains =
                                    [ Right dKey
                                    | (dKey, st) <- Map.toList (catalogDomains catalog)
                                    , dKey /= domainKey
                                    , Set.member domainKey (domainStateDepDomains st)
                                    ]
                                selfDeps = domainStateAllDeps session catalog domainKey
                                refs =
                                    (\st -> (domainStateDepTypes st, domainStateDepDomains st))
                                        <$> Map.lookup domainKey (catalogDomains catalog)
                                c0 = released domainKey refs (deleteDomain domainKey catalog)
                                (c1, relTouches, relDeps) = stripDomainFromRelations mSid domainKey c0
                             in (c1, domainTouchKeys domainKey ++ relTouches, selfDeps `Set.union` relDeps, depTypes ++ depDomains)
                 in Foldable.foldl'
                        (flip (go seen'))
                        (catalog1, touches ++ itemTouches, depsAcc `Set.union` itemDeps)
                        depItems

stripTypeFromRelations ::
    Maybe StatementId -> Name -> Catalog -> (Catalog, [BarrierKey], Set StatementId)
stripTypeFromRelations =
    stripRefFromRelations
        relColumnTypes
        relTableTypes
        (\typeKey rel -> rel {relTableTypes = Set.delete typeKey (relTableTypes rel)})

stripDomainFromRelations ::
    Maybe StatementId -> Name -> Catalog -> (Catalog, [BarrierKey], Set StatementId)
stripDomainFromRelations =
    stripRefFromRelations
        relColumnDomains
        relTableDomains
        (\domainKey rel -> rel {relTableDomains = Set.delete domainKey (relTableDomains rel)})

stripRefFromRelations ::
    (RelationState -> Map.Map Ident (Set Name)) ->
    (RelationState -> Set Name) ->
    (Name -> RelationState -> RelationState) ->
    Maybe StatementId ->
    Name ->
    Catalog ->
    (Catalog, [BarrierKey], Set StatementId)
stripRefFromRelations colRefs tableRefs deleteTableRef mSid key catalog =
    Foldable.foldl' step (catalog, [], Set.empty) (Map.toList (catalogRelations catalog))
    where
        step (cat, touches, depsAcc) (relKey, rel)
            | Set.null droppedCols && not hadTableRef = (cat, touches, depsAcc)
            | otherwise =
                let (cat', newTouches, newDeps) =
                        removeDroppedColsStats mSid droppedCols hadTableRef relKey (deleteTableRef key rel) cat
                 in (cat', touches ++ newTouches, depsAcc `Set.union` newDeps)
            where
                droppedCols = Map.keysSet (Map.filter (Set.member key) (colRefs rel))
                hadTableRef = Set.member key (tableRefs rel)

removeDroppedColsStats ::
    Maybe StatementId ->
    Set Ident ->
    Bool ->
    RelationKey ->
    RelationState ->
    Catalog ->
    (Catalog, [BarrierKey], Set StatementId)
removeDroppedColsStats mSid droppedCols hadTableRef relKey rel catalog =
    let droppedLowers = Set.map lowerIdent droppedCols
        dropStats =
            [ sName
            | sName <- Set.toList (relStatistics rel)
            , Just st <- [Map.lookup sName (catalogStatistics catalog)]
            , any ((`Set.member` droppedLowers) . lowerIdent) (statsStateColumns st)
            ]
        dropIndexes =
            [ idxKey
            | idxKey <- Set.toList (relIndexes rel)
            , Just st <- [Map.lookup idxKey (catalogIndexes catalog)]
            , indexStateTable st == Just relKey
            , any ((`Set.member` droppedLowers) . lowerIdent) (indexStateColumns st)
            ]
        rel1 =
            rel
                { relColumnShape = removeShapeColumns droppedCols (relColumnShape rel)
                , relColumnStorageFeatures = Map.withoutKeys (relColumnStorageFeatures rel) droppedCols
                , relColumnReadEffects = Map.withoutKeys (relColumnReadEffects rel) droppedCols
                , relColumnWrites = Map.withoutKeys (relColumnWrites rel) droppedCols
                , relColumnTypes = Map.withoutKeys (relColumnTypes rel) droppedCols
                , relColumnDomains = Map.withoutKeys (relColumnDomains rel) droppedCols
                , relStatistics = relStatistics rel `Set.difference` Set.fromList dropStats
                , relIndexes = relIndexes rel `Set.difference` Set.fromList dropIndexes
                , relSchemaWrites = maybe id Set.insert mSid (relSchemaWrites rel)
                }
        c1 = Foldable.foldl' (flip deleteStatistics) catalog dropStats
        c2 = Foldable.foldl' (flip deleteIndex) c1 dropIndexes
        touches =
            relationTouchKeys relKey
                ++ concatMap (\sName -> statsTouchKeys sName (Just relKey)) dropStats
                ++ concatMap (\idxKey -> indexTouchKeys idxKey (Just relKey)) dropIndexes
        relDeps =
            definitionOrigins (relDefinition rel) (relRestoredBy rel)
                `Set.union` (if hadTableRef then relationConstraintDeps catalog rel else Set.empty)
                `Set.union` Set.unions
                    [ Map.findWithDefault Set.empty col (relColumnWrites rel)
                    | col <- Set.toList droppedCols
                    ]
                `Set.union` Set.unions
                    [ statsStateDeps st
                    | sName <- dropStats
                    , Just st <- [Map.lookup sName (catalogStatistics catalog)]
                    ]
                `Set.union` Set.unions
                    [ indexOrigins st
                    | idxKey <- dropIndexes
                    , Just st <- [Map.lookup idxKey (catalogIndexes catalog)]
                    ]
        c3 = case mSid of
            Nothing -> c2
            Just sid ->
                Set.foldl'
                    (\acc col -> recordRemovedColumn relKey col (RemovalInfo RemovedByDrop sid Nothing) acc)
                    c2
                    droppedCols
     in (c3 {catalogRelations = Map.insert relKey rel1 (catalogRelations c3)}, touches, relDeps)

-- A possible owner must neither replace a known definition nor prove that
-- any individual candidate exists. Chain events per candidate and reuse
-- transactional restoration and normal schema/member dependencies.
possibleDuckSchemaChange :: StatementId -> Name -> Eval -> Maybe Eval
possibleDuckSchemaChange sid target eval
    | Set.null keys = Nothing
    | otherwise =
        let deps =
                foldMap
                    ( \key ->
                        namespaceDeps catalog (nameParts key)
                            <> schemaContentsDeps session catalog (schemaContents catalog key)
                    )
                    keys
            add events key = Map.insert key (DefinitionState (Just sid) Nothing) events
            updated = Foldable.foldl' add (catalogDuckSchemaEvents catalog) keys
            observed = addTouches (concatMap schemaTouchKeys (Set.toList keys)) (addDeps deps eval)
         in Just $ case duckDBReadOnlyCatalogBarrier eval (any duckDBTemporarySchemaKey keys) of
                Just barrier -> addBarrier barrier observed
                Nothing -> observed {evalCatalog = catalog {catalogDuckSchemaEvents = updated}}
    where
        session = evalSession eval
        catalog = evalCatalog eval
        keys = possibleDuckSchemaKeys session target

dropSchema :: StatementId -> DropMode -> Name -> State Eval ()
dropSchema sid mode name =
    modify' $ \eval ->
        let catalog = evalCatalog eval
            session = evalSession eval
            -- Schema names are not resolved through search_path.
            key = canonicalSchemaName session name
            contents = schemaContents catalog key
            -- A second conditional DROP must retain the earlier release that
            -- made it harmless (notably RESTRICT following CASCADE).
            schemaDeps =
                maybe
                    (ownedReleaseDeps session catalog (OwnedSchema key))
                    definitionStateDeps
                    (Map.lookup key (catalogSchemas catalog))
            -- The snapshot also lists the schema itself so a cascade can
            -- release it. Only strict descendants count against RESTRICT.
            emptySchema = schemaContentsEmpty (contents {contentsSchemas = filter (/= key) (contentsSchemas contents)})
            deps = schemaDeps `Set.union` schemaContentsDeps session catalog contents
            catalog1 = case mode of
                DropCascade ->
                    let removed = removeSchemaCascadeWith (Just sid) session contents catalog
                        released =
                            Foldable.foldl'
                                (flip (releaseNamedObject session sid))
                                removed
                                ( map OwnedSequence (contentsSequences contents)
                                    ++ map (uncurry OwnedDuckMacro) (contentsMacros contents)
                                    ++ map OwnedIndex (contentsIndexes contents)
                                    ++ map OwnedTrigger (contentsTriggers contents)
                                    ++ map OwnedSchema (contentsSchemas contents)
                                )
                     in Foldable.foldl' (flip (markResolutionChange session sid)) released (contentsRelations contents)
                DropRestrict
                    -- A non-empty schema makes the server reject the drop, so the catalog must stay unchanged.
                    | emptySchema ->
                        recordOwnedRelease
                            sid
                            (OwnedSchema key)
                            catalog {catalogSchemas = Map.delete key (catalogSchemas catalog)}
                    | otherwise -> catalog
            prerequisites
                | mode == DropRestrict, emptySchema = schemaVacancyDeps catalog key
                | otherwise = Set.empty
            eval1 = addTouches (schemaTouchKeys key) (addDeps (deps `Set.union` prerequisites) eval)
            dropping
                | viewSourcesBound session ViewRelation =
                    relationDropGroup session DropCascade catalog (contentsRelations contents)
                | otherwise = Set.empty
            typeCandidates =
                contentsTypes contents
                    ++ contentsDomains contents
                    ++ mapMaybe (postgresRowTypeName session) (Set.toList dropping)
            uncertain
                | mode == DropCascade
                , possibleTypeDrop session catalog dropping typeCandidates
                    || disputedViewInsertSource
                        catalog
                        (WholeRelations (Set.fromList (contentsRelations contents)))
                        dropping =
                    True
                | otherwise =
                    sessDefaultRelationSchema session == Just PostgreSQLPublic && provisionalSchema catalog key contents
         in case possibleDuckSchemaChange sid name eval of
                Just possible -> possible
                Nothing -> case duckDBReadOnlyCatalogBarrier eval (duckDBTemporarySchemaKey key) of
                    -- Unlike a missing DROP TABLE/TYPE, DuckDB marks a schema
                    -- drop as a catalog write before testing IF EXISTS.
                    Just barrier -> addBarrier barrier eval1
                    Nothing
                        | Just DuckDBMain <- sessDefaultRelationSchema session
                        , Just detail <- duckDBSchemaDropFailure catalog key contents mode ->
                            addBarrier (ScopedBarrier GlobalScope UnknownDropBarrier (Just detail)) eval1
                        | uncertain -> ambiguousMutation eval1
                        | otherwise -> eval1 {evalCatalog = catalog1}

-- DuckDB refuses to drop built-in schemas or a nonempty schema under
-- RESTRICT.
duckDBSchemaDropFailure :: Catalog -> Name -> SchemaContents -> DropMode -> Maybe Text
duckDBSchemaDropFailure catalog schema contents mode
    | schema == Name [Ident "main"]
        || elem schema [Name [Ident "temp", Ident "main"], Name [Ident "system", Ident "main"]] =
        Just "DuckDB cannot drop an internal schema"
    | mode == DropRestrict
    , duckDBSchemaHasKnownMembers catalog schema contents =
        Just "DuckDB cannot drop a nonempty schema with RESTRICT"
    | otherwise = Nothing

-- A potential owner or a placeholder from a prior write is not evidence
-- of a surviving schema member. CREATE OR REPLACE checks the same members.
duckDBSchemaHasKnownMembers :: Catalog -> Name -> SchemaContents -> Bool
duckDBSchemaHasKnownMembers catalog schema contents =
    any knownRelation (contentsRelations contents)
        || any knownSequence (contentsSequences contents)
        || any (exactOwner . relationKeyName . snd) (contentsMacros contents)
        || any knownType (contentsTypes contents)
    where
        -- A prefix match also includes objects from a different catalog
        -- of the same name. Compare the canonical owner, not that prefix.
        exactOwner (Name parts) = (Name . fst <$> unsnoc parts) == Just schema
        knownRelation key =
            exactOwner (relationKeyName key)
                && maybe
                    False
                    (\rel -> isJust (relDefinition rel) && Set.null (relCreationFallbacks rel))
                    (lookupRelation catalog key)
        knownSequence key =
            exactOwner (sequenceKeyName key)
                && isJust (Map.lookup key (catalogSequences catalog) >>= sequenceDefinition)
                && Map.notMember key (catalogSequenceFallbacks catalog)
        knownType key =
            exactOwner key
                && maybe
                    False
                    (\ty -> isJust (typeStateDef ty) && Set.null (typeStateFallbacks ty))
                    (Map.lookup key (catalogTypes catalog))

-- A name under the dropped schema might actually live in a later
-- schema, or a dropped fallback might be the true owner. Neither
-- releasing the provisional key nor assuming it survives is sound.
provisionalSchema :: Catalog -> Name -> SchemaContents -> Bool
provisionalSchema catalog schema contents =
    affected (catalogRelations catalog) relCreationFallbacks (contentsRelations contents)
        || affected (catalogSequenceFallbacks catalog) id (contentsSequences contents)
        || affected (catalogTypes catalog) typeStateFallbacks (contentsTypes contents)
        || affected (catalogDomains catalog) domainStateFallbacks (contentsDomains contents)
    where
        affected :: (Ord k) => Map.Map k a -> (a -> Set Name) -> [k] -> Bool
        affected entries fallbacks included =
            any (Set.member schema . fallbacks) entries
                || any (\key -> maybe False (not . Set.null . fallbacks) (Map.lookup key entries)) included

-- Keeping an empty-schema DROP must also keep the member releases
-- that made it legal. An earlier INSERT can still require the old table.
schemaVacancyDeps :: Catalog -> Name -> Set StatementId
schemaVacancyDeps catalog schema =
    Set.fromList
        ( [ case event of
                DropOnly sid -> sid
                CoupledName sid -> sid
          | releases <- Map.elems (catalogNameHistory catalog)
          , (key, event) <- Map.toList releases
          , relationInSchema schema key
          ]
            ++ [ sid
               | (owner, sid) <- Map.toList (catalogOwnedReleases catalog)
               , case owner of
                    OwnedSequence key -> sequenceInSchema schema key
                    OwnedType key -> schemaContains schema key
                    OwnedRowType key -> schemaContains schema key
                    OwnedSchema key -> schemaContains schema key
                    OwnedDuckMacro _ key -> relationInSchema schema key
                    OwnedIndex key -> indexKeyInSchema schema key
                    OwnedTrigger key -> triggerKeyInSchema schema key
               ]
        )

{- | PostgreSQL partitions are owned by the parent. Inheritance links
and bound views only follow the parent under CASCADE.
-}
relationDropGroup :: SessionState -> DropMode -> Catalog -> [RelationKey] -> Set RelationKey
relationDropGroup session mode catalog roots =
    reachableRelations destinations (filter (`Map.member` catalogRelations catalog) roots)
    where
        destinations key
            | not (viewSourcesBound session ViewRelation) = []
            | mode == DropRestrict = partitionChildrenOf session catalog key
            | otherwise = childrenOf session catalog key ++ dependentViewKeys session catalog key

relationDropAllowed :: SessionState -> DropMode -> Set RelationKey -> Catalog -> Bool
relationDropAllowed session mode group catalog =
    mode == DropCascade || not (any blocked group)
    where
        blocked key =
            ( viewSourcesBound session ViewRelation
                && any outside (childrenOf session catalog key ++ dependentViewKeys session catalog key)
            )
                || any outsideConstraint (enabledForeignKeyDependents session catalog key)
        outside = (`Set.notMember` group)
        outsideConstraint key = maybe True (outside . constraintStateTable) (Map.lookup key (catalogConstraints catalog))

-- | Remove a relation and dependent objects atomically within its known drop group.
removeRelationCascade :: SessionState -> DropMode -> RelationKey -> Catalog -> Catalog
removeRelationCascade session mode key catalog
    | relationDropAllowed session mode group catalog = removeRelationGroup session mode group catalog
    | otherwise = catalog
    where
        group = relationDropGroup session mode catalog [key]

removeRelationGroup :: SessionState -> DropMode -> Set RelationKey -> Catalog -> Catalog
removeRelationGroup session mode group catalog =
    Set.foldl' (flip clearRelationObjects) withoutKeys group
    where
        withoutKeys
            | mode == DropCascade =
                Foldable.foldl'
                    (flip deleteConstraint)
                    catalog
                    (foldMap (enabledForeignKeyDependents session catalog) group)
            | otherwise = catalog

-- With FOREIGN_KEY_CHECKS=0 InnoDB permits dropping the parent, but a
-- surviving child still owns the key and can check the replacement later.
enabledForeignKeyDependents :: SessionState -> Catalog -> RelationKey -> [ConstraintKey]
enabledForeignKeyDependents session catalog key
    | sessForeignKeyChecks session = dependentForeignKeys session catalog key
    | otherwise = []

dependentViewKeys :: SessionState -> Catalog -> RelationKey -> [RelationKey]
dependentViewKeys session catalog currentKey =
    [ viewKey
    | (viewKey, relation) <- Map.toList (catalogRelations catalog)
    , viewKey /= currentKey
    , relKind relation `elem` [ViewRelation, MaterializedViewRelation]
    , currentKey `Set.member` relSources relation
        || ( not (viewSourcesBound session (relKind relation))
                && any
                    (elem currentKey . resolveRelationKeys session catalog)
                    (Set.toList (relUnresolvedSources relation))
           )
    ]

dependentForeignKeys :: SessionState -> Catalog -> RelationKey -> [ConstraintKey]
dependentForeignKeys session catalog currentKey =
    [ constraintKey
    | (constraintKey, state, foreignKey) <- allForeignKeys catalog
    , constraintStateTable state /= currentKey
    , currentKey `elem` foreignKeyParentKeys session catalog (constraintStateTable state) foreignKey
    ]

-- | Collect definition, write, and relation dependencies of schema contents.
schemaContentsDeps :: SessionState -> Catalog -> SchemaContents -> Set StatementId
schemaContentsDeps session catalog contents =
    Set.unions
        [ relationAllDeps session catalog relationKey
            `Set.union` relationConstraintDeps catalog relation
        | relationKey <- contentsRelations contents
        , Just relation <- [lookupRelation catalog relationKey]
        ]
        `Set.union` Set.unions
            [ definitionOrigins (Just (macroDefinition state)) (macroRestoredBy state)
            | (kind, key) <- contentsMacros contents
            , Just state <- [Map.lookup kind (catalogDuckMacros catalog) >>= Map.lookup key]
            ]
        `Set.union` Set.unions
            [ sequenceOrigins state
                `Set.union` sequenceWrites state
            | sequenceKey <- contentsSequences contents
            , Just state <- [Map.lookup sequenceKey (catalogSequences catalog)]
            ]
        `Set.union` Set.unions
            [ indexOrigins state
                `Set.union` maybe
                    Set.empty
                    (relationAllDeps session catalog)
                    (indexStateTable state)
            | indexKey <- contentsIndexes contents
            , Just state <- [Map.lookup indexKey (catalogIndexes catalog)]
            ]
        `Set.union` Set.unions
            [ triggerOrigins state
                `Set.union` maybe
                    Set.empty
                    (relationAllDeps session catalog)
                    (triggerStateTable state)
            | triggerKey <- contentsTriggers contents
            , Just state <- [Map.lookup triggerKey (catalogTriggers catalog)]
            ]
        `Set.union` Set.unions
            [ typeStateDeps state
            | typeName <- contentsTypes contents
            , Just state <- [Map.lookup typeName (catalogTypes catalog)]
            ]
        `Set.union` Set.unions
            [ domainStateDeps state
            | domainName <- contentsDomains contents
            , Just state <- [Map.lookup domainName (catalogDomains catalog)]
            ]
        `Set.union` Set.unions
            [ statsStateDeps state
            | statsName <- contentsStatistics contents
            , Just state <- [Map.lookup statsName (catalogStatistics catalog)]
            ]
        `Set.union` Set.unions
            [ definitionStateDeps state
            | schemaName <- contentsSchemas contents
            , Just state <- [Map.lookup schemaName (catalogSchemas catalog)]
            ]

-- | Remove all tracked objects under a schema, including dependent relations.
removeSchemaCascadeWith :: Maybe StatementId -> SessionState -> SchemaContents -> Catalog -> Catalog
removeSchemaCascadeWith mSid session contents catalog =
    let catalog1 =
            Foldable.foldl'
                (flip (removeRelationCascade session DropCascade))
                catalog
                (contentsRelations contents)
        catalog2 = Foldable.foldl' (flip deleteSequence) catalog1 (contentsSequences contents)
        catalog3 = Foldable.foldl' (flip deleteIndex) catalog2 (contentsIndexes contents)
        catalog4 = Foldable.foldl' (flip deleteTrigger) catalog3 (contentsTriggers contents)
        catalog5 = Foldable.foldl' (flip deleteStatistics) catalog4 (contentsStatistics contents)
        catalog6 =
            Foldable.foldl'
                (\cat typeName -> cascadeDropItem session mSid (Left typeName) cat)
                catalog5
                (contentsTypes contents)
        catalog7 =
            Foldable.foldl'
                (\cat domainName -> cascadeDropItem session mSid (Right domainName) cat)
                catalog6
                (contentsDomains contents)
        removeMacro entries (kind, key) = Map.adjust (Map.delete key) kind entries
     in catalog7
            & #catalogDuckMacros
            %~ (\macros -> Foldable.foldl' removeMacro macros (contentsMacros contents))
            & #catalogTypes
            %~ deleteDefinitions (contentsTypes contents)
            & #catalogDomains
            %~ deleteDefinitions (contentsDomains contents)
            & #catalogSchemas
            %~ deleteDefinitions (contentsSchemas contents)
