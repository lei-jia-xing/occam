{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedLabels #-}

-- | Catalog keys, relation/object state records, pure catalog operations, and write signatures.
module Occam.Dependency.State.Catalog (
    -- Canonical catalog keys
    RelationKey (..),
    RelationNameEvent (..),
    recordRelationNameEvent,
    RemovalKind (..),
    RemovalInfo (..),
    recordRemovedRelation,
    clearRemovedRelationTarget,
    recordRemovedColumn,
    clearRemovedColumn,
    moveRemovedColumns,
    clearAllRemovedObjects,
    clearRemovedForKeys,
    IndexKey (..),
    TriggerKey (..),
    OwnedKey (..),
    recordOwnedRelease,
    recordDetachedColumnDeps,
    setColumnStorageFeatures,
    columnsWithStorageFeature,
    sqliteDeclaredColumns,
    duckDBDeclaredColumns,
    SequenceKey (..),
    AllocationOwner (..),
    isTableCounter,
    ConstraintKey (..),
    ObjectKey (..),
    BarrierKey (..),
    -- Catalog state
    ColumnShape (..),
    relColumns,
    hasDeclaredColumn,
    hasDeclaredColumns,
    declaredShape,
    declaredColumnOrder,
    appendShapeColumn,
    forgetShapeOrder,
    removeShapeColumns,
    renameShapeColumns,
    duckDBWritableOrder,
    duckDBOutputOrder,
    RelationState (..),
    viewInsertRoutes,
    RuleRoute (..),
    RuleRead (..),
    ruleSources,
    RuleEffect (..),
    ruleBindings,
    DuckMacroState (..),
    DefaultSequenceAccess (..),
    DefaultSequenceBinding (..),
    IndexState (..),
    TriggerState (..),
    SequenceState (..),
    ConstraintState (..),
    PgConstraintBacking (..),
    constraintNameIdent,
    putConstraintState,
    rebuildPgBackingNames,
    DefinitionState (..),
    definitionOrigins,
    indexOrigins,
    triggerOrigins,
    sequenceOrigins,
    definitionStateDeps,
    TypeState (..),
    DomainState (..),
    StatisticsState (..),
    Catalog (..),
    emptyCatalog,
    storageProofCurrent,
    startTrackingStorage,
    expireStorageProofs,
    newRelation,
    -- Pure catalog operations
    lookupRelation,
    definedRelationKind,
    insertRelation,
    deleteRelation,
    deleteIndex,
    deleteTrigger,
    deleteSequence,
    deleteConstraint,
    deleteType,
    deleteDomain,
    deleteStatistics,
    clearRelationObjects,
    rebuildForeignKeys,
    rebuildChildRelations,
    rebuildRelationsByLast,
    -- Write signatures and name utilities
    WriteSignature (..),
    writeSignature,
    nameSuffix,
    nameLast,
) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic)
import Occam.Core.Schema (
    CheckAlterPolicy,
    ColumnReadInput,
    ColumnReadTiming,
    ColumnStorageFeature,
    Constraint (..),
    DeleteScope,
    DuckMacroKind,
    ForeignKey (foreignKeyName),
    Ident,
    IndexShape,
    MaterializedViewPopulation,
    Name (..),
    NameRef,
    OnCommitAction,
    ReadFact,
    RelationKind (TableRelation),
    SequenceWrite,
    SourceColumn (..),
    SqliteTableStorage,
    SqliteVirtualModule,
    TableRollbackPolicy (..),
    ViewColumnLineage (..),
    ViewReadEffect,
    WriteKind (..),
    nameLast,
 )
import Occam.Core.Semantics (
    DefaultSelection,
    SqliteHeaderDatabase,
    SqliteHeaderField,
    TriggerBody,
    TriggerColumnRef,
    TriggerEvent,
    TriggerTiming,
 )
import Occam.Core.Types (StatementId)
import Optics.Core ((%~), (&))

data DuckMacroState = DuckMacroState
    { macroDefinition :: !StatementId
    , macroInputs :: ![ReadFact]
    , macroReadEffects :: !(Set ViewReadEffect)
    , macroSequenceWrites :: ![SequenceWrite]
    , macroRestoredBy :: !(Maybe StatementId)
    }
    deriving (Eq, Show)

-- | Canonical key identifying a relation alongside whether it lives in a temporary namespace.
data RelationKey = RelationKey
    { relationKeyTemp :: !Bool
    , relationKeyName :: !Name
    }
    deriving (Eq, Ord, Show)

-- | Canonical key for a standalone named index or an index scoped to a table.
data IndexKey
    = NamedIndexKey !Name
    | TableIndexKey !RelationKey !Ident
    deriving (Eq, Ord, Show)

-- | Canonical key for a standalone named trigger or a trigger attached to a table.
data TriggerKey
    = NamedTriggerKey !Name
    | TableTriggerKey !RelationKey !Ident
    deriving (Eq, Ord, Show)

{- | Indexes, triggers, sequences, types and schemas can share a spelling but have different
lookup rules. Use their resolved keys, not the unqualified name.
-}
data OwnedKey
    = OwnedIndex !IndexKey
    | OwnedTrigger !TriggerKey
    | OwnedSequence !SequenceKey
    | OwnedSchema !Name
    | OwnedDuckMacro !DuckMacroKind !RelationKey
    | OwnedType !Name
    | OwnedRowType !Name
    deriving (Eq, Ord, Show)

-- | Replace storage facts on the actual current column generation.
setColumnStorageFeatures :: Ident -> [ColumnStorageFeature] -> RelationState -> RelationState
setColumnStorageFeatures column features relation =
    relation {relColumnStorageFeatures = change (relColumnStorageFeatures relation)}
    where
        change = case features of
            [] -> Map.delete column
            _ -> Map.insert column (Set.fromList features)

columnsWithStorageFeature :: RelationState -> ColumnStorageFeature -> Set Ident
columnsWithStorageFeature relation feature =
    Map.keysSet (Map.filter (Set.member feature) (relColumnStorageFeatures relation))

{- | A live, ordinary SQLite table with an explicit declaration has a
complete modeled column list. CTAS output can be partial or unnamed.
-}
sqliteDeclaredColumns :: RelationState -> Maybe (Set Ident)
sqliteDeclaredColumns relation
    | Just _ <- relSqliteStorage relation = ordinaryDeclaredColumns relation
    | otherwise = Nothing

-- Only a definitely bound, explicitly declared table gives a complete
-- DuckDB column list. CTAS, opaque copies and possible schema bindings
-- are not evidence that a source column is missing.
duckDBDeclaredColumns :: RelationState -> Maybe (Set Ident)
duckDBDeclaredColumns relation
    | Set.null (relCreationFallbacks relation)
    , Set.null (relPartitionParents relation)
    , Set.null (relInheritParents relation)
    , not (relOpaqueLike relation) =
        ordinaryDeclaredColumns relation
    | otherwise = Nothing

-- | One source of truth for both known membership and, when proven, ordinal position.
data ColumnShape = OrderedColumns !(Map Ident Int) | UnorderedColumns !(Set Ident)
    deriving (Eq, Show, Generic)

relColumns :: RelationState -> Set Ident
relColumns = shapeMembers . relColumnShape

-- Avoid reconstructing a Set of all keys for the common membership read.
hasDeclaredColumn :: RelationState -> Ident -> Bool
hasDeclaredColumn relation column = case relColumnShape relation of
    OrderedColumns slots -> Map.member column slots
    UnorderedColumns names -> Set.member column names

hasDeclaredColumns :: RelationState -> Bool
hasDeclaredColumns relation = case relColumnShape relation of
    OrderedColumns slots -> not (Map.null slots)
    UnorderedColumns names -> not (Set.null names)

shapeMembers :: ColumnShape -> Set Ident
shapeMembers (OrderedColumns slots) = Map.keysSet slots
shapeMembers (UnorderedColumns names) = names

declaredShape :: [Ident] -> ColumnShape
declaredShape names
    | Map.size slots == length names = OrderedColumns slots
    | otherwise = UnorderedColumns (Map.keysSet slots)
    where
        slots = Map.fromList (zip names [0 ..])

appendShapeColumn :: Ident -> ColumnShape -> ColumnShape
appendShapeColumn name (OrderedColumns slots)
    | Map.member name slots = OrderedColumns slots
    | otherwise = OrderedColumns (Map.insert name (1 + foldr max (-1) slots) slots)
appendShapeColumn name (UnorderedColumns names) = UnorderedColumns (Set.insert name names)

forgetShapeOrder :: Ident -> ColumnShape -> ColumnShape
forgetShapeOrder name shape
    | Set.member name (shapeMembers shape) = shape
    | otherwise = UnorderedColumns (Set.insert name (shapeMembers shape))

removeShapeColumns :: Set Ident -> ColumnShape -> ColumnShape
removeShapeColumns removed (OrderedColumns slots) = OrderedColumns (Map.withoutKeys slots removed)
removeShapeColumns removed (UnorderedColumns names) = UnorderedColumns (Set.difference names removed)

renameShapeColumns :: (Ident -> Ident) -> ColumnShape -> ColumnShape
renameShapeColumns f (OrderedColumns slots)
    | Map.size renamed == Map.size slots = OrderedColumns renamed
    | otherwise = UnorderedColumns (Map.keysSet renamed)
    where
        renamed = Map.mapKeys f slots
renameShapeColumns f (UnorderedColumns names) = UnorderedColumns (Set.map f names)

duckDBWritableOrder :: RelationState -> Maybe [Ident]
duckDBWritableOrder relation =
    filter (`Map.notMember` relGeneratedInputs relation) <$> duckDBOutputOrder relation

-- The SELECT input includes generated columns; position-based writes do not.
duckDBOutputOrder :: RelationState -> Maybe [Ident]
duckDBOutputOrder relation = do
    _ <- duckDBDeclaredColumns relation
    declaredColumnOrder relation

declaredColumnOrder :: RelationState -> Maybe [Ident]
declaredColumnOrder relation =
    case relColumnShape relation of
        OrderedColumns slots -> Just (map fst (sortOn snd (Map.toList slots)))
        UnorderedColumns _ -> Nothing

ordinaryDeclaredColumns :: RelationState -> Maybe (Set Ident)
ordinaryDeclaredColumns relation
    | Just _ <- relDefinition relation
    , TableRelation <- relKind relation
    , not (relFromQuery relation) =
        Just (relColumns relation)
    | otherwise = Nothing

recordDetachedColumnDeps :: StatementId -> Maybe (Set Ident) -> RelationState -> RelationState
recordDetachedColumnDeps sid inputs relation
    | Just cols <- inputs
    , Set.null cols =
        relation
    | otherwise =
        relation
            { relDetachedColumnDeps =
                Map.insertWith Set.union inputs (Set.singleton sid) (relDetachedColumnDeps relation)
            }

recordOwnedRelease :: StatementId -> OwnedKey -> Catalog -> Catalog
recordOwnedRelease sid key catalog =
    catalog {catalogOwnedReleases = Map.insert key sid (catalogOwnedReleases catalog)}

{- | PostgreSQL can declare several owned sequences on one table.
MySQL-family tables have one counter, reset by TRUNCATE and not by
ordinary transaction rollback.
-}
data AllocationOwner = ColumnSequence !StatementId !Ident | TableCounter !StatementId
    deriving (Eq, Ord, Show)

isTableCounter :: AllocationOwner -> Bool
isTableCounter TableCounter {} = True
isTableCounter ColumnSequence {} = False

-- | Canonical key identifying a sequence and whether it is session-temporary.
data SequenceKey = SequenceKey
    { sequenceKeyTemp :: !Bool
    , sequenceKeyName :: !Name
    }
    deriving (Eq, Ord, Show)

-- | A declaration occurrence survives changes to its name and owner.
newtype ConstraintKey = ConstraintKey Int
    deriving (Eq, Ord, Show)

-- | Sum of catalog object keys tracked by statement dependency edges.
data ObjectKey
    = BarrierRelationKey !RelationKey
    | BarrierIndexKey !IndexKey
    | BarrierTriggerKey !TriggerKey
    | BarrierSequenceKey !SequenceKey
    | BarrierTypeKey !Name
    | BarrierDomainKey !Name
    | BarrierStatisticsKey !Name
    | BarrierSchemaKey !Name
    | BarrierConstraintKey !RelationKey !Ident
    deriving (Eq, Ord, Show)

-- | Barrier scope keys enforcing ordering across global, session, transaction, relation, schema, or variable mutations.
data BarrierKey
    = GlobalBarrierKey
    | SessionBarrierKey
    | SessionConfigBarrierKey !Text
    | TransactionBarrierKey
    | RelationBarrierKey !RelationKey
    | SchemaBarrierKey !Name
    | ObjectBarrierKey !ObjectKey
    | UserVariableBarrierKey !Ident
    | AnyUserVariableBarrierKey
    | RoutineDDLKey
    | LastInsertIdHistoryKey
    | SqliteFailedVacuumKey
    | MariaSequencePreviousKey !SequenceKey !StatementId
    deriving (Eq, Ord, Show)

-- | A conditional action can affect rows without replacing all of them.
data RuleEffect = RuleInsert | RuleUpdate | RuleDelete
    deriving (Eq, Ord, Show)

-- | Relations bind at CREATE RULE, but their data is read at firing.
data RuleRoute = RuleRoute
    { ruleEvent :: !TriggerEvent
    , ruleEffect :: !RuleEffect
    , ruleDestination :: !(RelationKey, StatementId)
    , ruleReads :: ![RuleRead]
    , ruleDefaults :: ![DefaultSelection]
    -- ^ Column selection of each default evaluation on the destination.
    }
    deriving (Eq, Ord, Show)

{- | A read of a rule action or predicate, with its definition-time binding.
'Nothing' means the source did not bind to a tracked relation. The fact
keeps the mode and columns, so firing can replay history-sensitive reads.
-}
data RuleRead = RuleRead
    { ruleReadBinding :: !(Maybe (RelationKey, StatementId))
    , ruleReadFact :: !ReadFact
    }
    deriving (Eq, Ord, Show)

ruleSources :: RuleRoute -> Set (RelationKey, StatementId)
ruleSources route = Set.fromList (mapMaybe ruleReadBinding (ruleReads route))

ruleBindings :: RuleRoute -> Set (RelationKey, StatementId)
ruleBindings route = Set.insert (ruleDestination route) (ruleSources route)

-- | Tracked catalog metadata and defining statement IDs for a relation.
data RelationState = RelationState
    { relKind :: !RelationKind
    , relDefinition :: !(Maybe StatementId)
    , relCreationFallbacks :: !(Set Name)
    -- ^ Other schemas that could have received an unqualified declaration.
    , relViewPopulation :: !(Maybe MaterializedViewPopulation)
    , relViewPopulationUncertain :: !Bool
    -- ^ True when created with @IF NOT EXISTS@ against an unknown prior catalog.
    , relViewIndexInventoryKnown :: !Bool
    -- ^ A fresh materialized view starts with no indexes; opaque DDL expires this evidence.
    , relDeferredSequenceEffects :: !Bool
    , relViewTypeNames :: ![Name]
    , relViewBindDeps :: !(Set StatementId)
    -- ^ Dependencies of binding the stored DuckDB query, including nested sources.
    , relViewSourceReleases :: !(Set StatementId)
    -- ^ Releases of actual SQLite view sources, even after the name is reused.
    , relProvenLocalStorage :: !Bool
    , relCheckAlterPolicy :: !(Maybe CheckAlterPolicy)
    , relKeyColumns :: !(Set Ident)
    -- ^ ClickHouse key columns that cannot be dropped via @ALTER TABLE DROP COLUMN@.
    , relDeferredReadEffects :: !(Set ViewReadEffect)
    , relColumnShape :: !ColumnShape
    , relColumnStorageFeatures :: !(Map Ident (Set ColumnStorageFeature))
    , relSqliteStorage :: !(Maybe SqliteTableStorage)
    , relSqliteUnverifiedAlter :: !Bool
    {- ^ Existing rows may have prevented a constraint change. Do not use
    the last proven definition to justify another destructive change.
    -}
    , relSqliteVirtualModule :: !(Maybe SqliteVirtualModule)
    , relOpaqueLike :: !Bool
    -- ^ LIKE copied metadata not represented by the catalog model.
    , relGeneratedInputs :: !(Map Ident (Set Ident))
    , relDefaultInputs :: !(Map Ident (Set Ident))
    , relColumnReadEffects :: !(Map Ident (Set (ColumnReadTiming, ColumnReadInput)))
    , relBoundDefaultSequences :: !(Map Ident (Set DefaultSequenceBinding))
    , relPossibleDefaultSequences :: !(Map Ident (Set DefaultSequenceBinding))
    -- ^ Candidate macro effects at INSERT; not proof for DROP CASCADE.
    , relOwnedSequenceColumns :: !(Set Ident)
    -- ^ PostgreSQL ownership survives changing a column's default.
    , relSequenceDefaults :: !(Map Ident AllocationOwner)
    -- ^ Current column to stable origin, independent of later renames.
    , relRuleRoutes :: !(Map Ident (Set RuleRoute))
    , relDataWrites :: !(Set StatementId)
    , relCardinalityWrites :: !(Set StatementId)
    , relScanOrderWrites :: !(Set StatementId)
    -- ^ In-place-looking writes that can physically move rows.
    , relColumnWrites :: !(Map Ident (Set StatementId))
    , relSchemaWrites :: !(Set StatementId)
    , relWritesMayChangeLayout :: !Bool
    , relPhysicalSchemaWrite :: !(Maybe StatementId)
    {- ^ Frontier of potential physical layout changes that survive row rollback.
    Each writer already depends on the previous definition frontier.
    -}
    , relRestoredBy :: !(Maybe StatementId)
    , relImplicitRollback :: !Bool
    -- ^ PostgreSQL: the creating statement may belong to an aborted batch.
    , relCreationRowsRestoredBy :: !(Maybe StatementId)
    -- ^ Rollback that cleared rows written by a surviving CREATE TEMPORARY TABLE.
    , relSources :: !(Set RelationKey)
    , relUnresolvedSources :: !(Set NameRef)
    , -- The reads that defined a view or table source, retaining the columns
      -- used so column drops can distinguish dependent from unaffected views.
      relSourceReads :: ![ReadFact]
    , relFromQuery :: !Bool
    , relPartitionParents :: !(Set NameRef)
    -- ^ Partition parent references (`PARTITION OF`, `ATTACH PARTITION`).
    , relInheritParents :: !(Set NameRef)
    , relOnCommit :: !(Maybe OnCommitAction)
    , relOnCommitFrameId :: !(Maybe Int)
    , relRollbackPolicy :: !TableRollbackPolicy
    , relIndexes :: !(Set IndexKey)
    , relDetachedDependents :: !(Set StatementId)
    -- ^ Restrictive drops can need the removal of bound views and row-type users.
    , relDetachedForeignKeys :: !(Map (Set Ident) (Set StatementId))
    -- ^ Releases by referenced parent columns; an empty key means unknown support.
    , relDetachedColumnDeps :: !(Map (Maybe (Set Ident)) (Set StatementId))
    -- ^ Earlier releases of objects that could block a column change. Nothing means opaque inputs.
    , relDroppedCheckingIndexes :: !(Set StatementId)
    -- ^ A surviving index can reject duplicates or fail computing a key or predicate.
    , relDroppedOtherIndexes :: !(Set StatementId)
    -- ^ LIKE copies plain nonunique names, but ordinary writes do not consult them.
    , relTriggers :: !(Set TriggerKey)
    , relLastTriggerDrop :: !(Maybe StatementId)
    {- ^ Each DROP depends on prior owner writes and the previous DROP.
    Keeping the latest one protects later writes from a surviving CREATE.
    -}
    , relConstraints :: !(Set ConstraintKey)
    , relStatistics :: !(Set Name)
    , relColumnTypes :: !(Map Ident (Set Name))
    , relColumnDomains :: !(Map Ident (Set Name))
    , relExpressionTypes :: !(Set Name)
    -- ^ Stored DuckDB table expressions, not declared column types.
    , relPossibleTypes :: !(Set Name)
    -- ^ Candidate type dependencies. PostgreSQL stored-query casts and DuckDB table reads may not prove a binding.
    , relTableTypes :: !(Set Name)
    , relTableDomains :: !(Set Name)
    , relViewCountsRows :: !Bool
    , relViewHasConstantRowProjection :: !Bool
    , relColumnLineage :: ![ViewColumnLineage]
    , relInsertProjection :: !(Maybe [(Ident, Ident)])
    , relPriorInsertRoutes :: !(Map RelationKey (Set (Ident, Ident)))
    -- ^ Earlier INSERT bindings only: a failed replacement can leave them live.
    , relConditionColumns :: ![SourceColumn]
    , relFieldCandidates :: ![SourceColumn]
    }
    deriving (Eq, Show)

-- Keep only assignments guaranteed across all projections of the same source.
viewInsertRoutes :: RelationState -> Map RelationKey (Set (Ident, Ident))
viewInsertRoutes relation = case (relInsertProjection relation, Set.toList (relSources relation)) of
    (Just mapping, [source]) -> Map.insertWith Set.intersection source (Set.fromList mapping) prior
    _ -> prior
    where
        prior = relPriorInsertRoutes relation

data IndexState = IndexState
    { indexDefinition :: !(Maybe StatementId)
    , indexStateTable :: !(Maybe RelationKey)
    , indexStateColumns :: ![Ident]
    , indexStateUnique :: !Bool
    , indexStateShape :: !IndexShape
    , indexRestoredBy :: !(Maybe StatementId)
    }
    deriving (Eq, Show)

data TriggerState = TriggerState
    { triggerDefinition :: !(Maybe StatementId)
    , triggerStateTable :: !(Maybe RelationKey)
    , triggerStateTiming :: !TriggerTiming
    , triggerStateEvents :: ![TriggerEvent]
    , triggerStateWhenReads :: ![ReadFact]
    , triggerStateBody :: !TriggerBody
    , triggerRewrites :: !(Set StatementId)
    -- ^ Renames can redirect bare references independently of the final target.
    , triggerViewSourceReleases :: !(Set StatementId)
    -- ^ Releases of SQLite views bound by this trigger's stored reads.
    , triggerRestoredBy :: !(Maybe StatementId)
    , triggerStateOwnerColumnRefs :: !(Maybe (Set TriggerColumnRef))
    }
    deriving (Eq, Show)

-- | A bound DEFAULT may observe or advance the same sequence generation.
data DefaultSequenceAccess = ReadDefaultSequence | AdvanceDefaultSequence
    deriving (Eq, Ord, Show, Generic)

-- | Default target lifetime differs between the supported engines.
data DefaultSequenceBinding
    = BoundSequenceSlot !DefaultSequenceAccess !SequenceKey !StatementId
    | LateMariaSequenceName !NameRef
    | EarlyPgSequenceOrigin !SequenceKey !StatementId
    | LatePgSequenceName !NameRef
    deriving (Eq, Ord, Show, Generic)

data SequenceState = SequenceState
    { sequenceDefinition :: !(Maybe StatementId)
    , sequenceOrigin :: !(Maybe StatementId)
    -- ^ The creating statement, not the latest rename or DDL frontier.
    , sequenceStateOwner :: !(Maybe (RelationKey, Ident))
    -- ^ Explicit PostgreSQL OWNED BY table.column owner for this generation.
    , sequenceWrites :: !(Set StatementId)
    , sequenceNonTxWrites :: !(Set StatementId)
    , sequenceRestoredBy :: !(Maybe StatementId)
    , sequenceStateTransactional :: !Bool
    }
    deriving (Eq, Show, Generic)

-- A direct explicitly named PostgreSQL key has a stable backing slot.
-- USING INDEX and generated names do not yet establish that identity.
data PgConstraintBacking = NoPgIndexBacking | NamedPgIndexBacking | UnprovenPgIndexBacking
    deriving (Eq, Show)

data ConstraintState = ConstraintState
    { constraintStateTable :: !RelationKey
    , constraintDefinition :: !(Maybe StatementId)
    , constraintValue :: !Constraint
    , constraintPgBacking :: !PgConstraintBacking
    , constraintRestoredBy :: !(Maybe StatementId)
    }
    deriving (Eq, Show)

constraintNameIdent :: Constraint -> Maybe Ident
constraintNameIdent constraint =
    case constraint of
        PrimaryKeyConstraint name _ -> name
        UniqueConstraint name _ -> name
        ForeignKeyConstraint foreignKey -> foreignKeyName foreignKey
        CheckConstraint name _ _ _ _ -> name
        IndexConstraint name _ _ -> name
        UsingIndexConstraint name _ _ _ -> name
        ColumnConflictConstraint name _ _ -> name
        NamedColumnConstraint name _ _ -> Just name
        OtherConstraint name -> name

data DefinitionState = DefinitionState
    { definitionStatement :: !(Maybe StatementId)
    , definitionRestoredBy :: !(Maybe StatementId)
    }
    deriving (Eq, Show)

-- | The declaration and the rollback that restored it, not subsequent writes.
definitionOrigins :: Maybe StatementId -> Maybe StatementId -> Set StatementId
definitionOrigins definition restoredBy = Set.fromList (catMaybes [definition, restoredBy])

definitionStateDeps :: DefinitionState -> Set StatementId
definitionStateDeps st = definitionOrigins (definitionStatement st) (definitionRestoredBy st)

indexOrigins :: IndexState -> Set StatementId
indexOrigins st = definitionOrigins (indexDefinition st) (indexRestoredBy st)

triggerOrigins :: TriggerState -> Set StatementId
triggerOrigins st = definitionOrigins (triggerDefinition st) (triggerRestoredBy st)

sequenceOrigins :: SequenceState -> Set StatementId
sequenceOrigins st = definitionOrigins (sequenceDefinition st) (sequenceRestoredBy st)

-- | Tracked catalog metadata for a named user-defined type.
data TypeState = TypeState
    { typeStateDef :: !(Maybe StatementId)
    , typeStateMutations :: !(Set StatementId)
    , typeStateRestoredBy :: !(Maybe StatementId)
    , typeStateDepTypes :: !(Set Name)
    , typeStateDepDomains :: !(Set Name)
    , typeStateFallbacks :: !(Set Name)
    , typeStatePeerValues :: !Bool
    , typeStateDetached :: !(Set StatementId)
    -- ^ Releases required by DROP RESTRICT, not by ordinary type reads.
    }
    deriving (Eq, Show)

-- | Tracked catalog metadata for a named domain.
data DomainState = DomainState
    { domainStateDef :: !(Maybe StatementId)
    , domainStateMutations :: !(Set StatementId)
    , domainStateRestoredBy :: !(Maybe StatementId)
    , domainStateDepTypes :: !(Set Name)
    , domainStateDepDomains :: !(Set Name)
    , domainStateFallbacks :: !(Set Name)
    , domainStateDetached :: !(Set StatementId)
    -- ^ Releases required by DROP RESTRICT, not by ordinary type reads.
    }
    deriving (Eq, Show)

-- | Tracked catalog metadata for an extended statistics object.
data StatisticsState = StatisticsState
    { statsStateDef :: !(Maybe StatementId)
    , statsStateTable :: !RelationKey
    , statsStateColumns :: ![Ident]
    , statsStateMutations :: !(Set StatementId)
    , statsStateRestoredBy :: !(Maybe StatementId)
    }
    deriving (Eq, Show)

{- | A fresh generation needs the release if a rename or a snapshot
in another relation can keep the previous definition alive.
-}
data RelationNameEvent = DropOnly !StatementId | CoupledName !StatementId
    deriving (Eq, Show)

-- | How a previously tracked relation or column left the active catalog.
data RemovalKind = RemovedByDrop | RemovedByRename
    deriving (Eq, Ord, Show, Generic)

-- | Provenance of a dropped or renamed relation/column for static lint checks.
data RemovalInfo = RemovalInfo
    { removalKind :: !RemovalKind
    , removalStatement :: !StatementId
    , removalRenamedTo :: !(Maybe Name)
    }
    deriving (Eq, Ord, Show, Generic)

data StorageProofHorizon = NoTrackedStorage | TrackedStorage | OpaqueStorageChange !StatementId
    deriving (Eq, Show)

data Catalog = Catalog
    { catalogRelations :: !(Map RelationKey RelationState)
    , -- True if this catalog or a restored snapshot may contain ON COMMIT actions.
      catalogMayHaveOnCommit :: !Bool
    , catalogRelationsByLast :: !(Map Ident (Set RelationKey))
    , catalogStorageProofHorizon :: !StorageProofHorizon
    -- ^ Once tracked storage exists, the latest possible unmodeled rebind.
    , catalogCopiedDeps :: !(Set StatementId)
    -- ^ Source definitions retained by copies, carried forward to replacements in the same slot.
    , catalogNameHistory :: !(Map Ident (Map RelationKey RelationNameEvent))
    -- ^ Latest move or release of either endpoint, indexed by final identifier.
    , catalogRemovedRelations :: !(Map RelationKey RemovalInfo)
    -- ^ Relations explicitly dropped or renamed in this replay, cleared on recreation.
    , catalogRemovedColumns :: !(Map RelationKey (Map Ident RemovalInfo))
    -- ^ Columns explicitly dropped or renamed per relation, cleared on re-add or recreation.
    , catalogOpaqueDdlHorizon :: !(Maybe StatementId)
    -- ^ Latest statement with a global opaque DDL barrier (e.g. DO/CALL/parse error).
    , catalogInsertRoutes :: !(Map RelationKey (Set (RelationKey, RelationKey, StatementId)))
    -- ^ Potential view and destination slots for an INSERT into the indexed source.
    , catalogRoutePrefixThrough :: !(Maybe StatementId)
    -- ^ Last routed writer already supporting the entire earlier catalog prefix.
    , catalogIndexes :: !(Map IndexKey IndexState)
    , catalogTriggers :: !(Map TriggerKey TriggerState)
    , catalogGeneratedReleases :: !(Map (Bool, [Ident]) StatementId)
    -- ^ Possible pg_class releases by temporary flag and schema prefix.
    , catalogOwnedReleases :: !(Map OwnedKey StatementId)
    -- ^ A name can be reused on a different owner after a drop.
    , catalogSequences :: !(Map SequenceKey SequenceState)
    , catalogSequenceFallbacks :: !(Map SequenceKey (Set Name))
    {- ^ Only provisional PostgreSQL sequences. Ordinary relation reads also
    check for sequences; they must not scan all exact owners.
    -}
    , catalogOwnedSequenceWrites :: !(Map AllocationOwner StatementId)
    -- ^ Declaration or most recent possible allocation for each implicit sequence.
    , catalogConstraints :: !(Map ConstraintKey ConstraintState)
    , catalogPgBackingNames :: !(Map Ident (Set ConstraintKey))
    -- ^ Candidate name index only; live state determines actual backing and owner.
    , catalogForeignKeyIds :: !(Set ConstraintKey)
    -- ^ Index only. Constraint values and provenance live in catalogConstraints.
    , catalogChildRelations :: !(Set RelationKey)
    , catalogTypes :: !(Map Name TypeState)
    , catalogDomains :: !(Map Name DomainState)
    , catalogStatistics :: !(Map Name StatisticsState)
    , catalogSchemas :: !(Map Name DefinitionState)
    , -- Possible DDL events are provenance, never proof of occupancy.
      catalogDuckSchemaEvents :: !(Map Name DefinitionState)
    , catalogDuckMacros :: !(Map DuckMacroKind (Map RelationKey DuckMacroState))
    , catalogDuckAliases :: !(Map Ident (StatementId, Maybe StatementId))
    {- ^ Latest observed alias operation and explicit transaction close,
    deliberately distinct from the presence or identity of an attachment.
    -}
    , catalogSequenceDefaultReleases :: !(Map (SequenceKey, StatementId) (Set StatementId))
    , catalogSqliteHeaders :: !(Map (SqliteHeaderDatabase StatementId, SqliteHeaderField) DefinitionState)
    , catalogNextConstraint :: !Int
    -- ^ Monotone across rollback so a new declaration cannot reuse an old key.
    }
    deriving (Eq, Show, Generic)

emptyCatalog :: Catalog
emptyCatalog =
    Catalog
        { catalogRelations = Map.empty
        , catalogMayHaveOnCommit = False
        , catalogRelationsByLast = Map.empty
        , catalogStorageProofHorizon = NoTrackedStorage
        , catalogCopiedDeps = Set.empty
        , catalogNameHistory = Map.empty
        , catalogRemovedRelations = Map.empty
        , catalogRemovedColumns = Map.empty
        , catalogOpaqueDdlHorizon = Nothing
        , catalogInsertRoutes = Map.empty
        , catalogRoutePrefixThrough = Nothing
        , catalogIndexes = Map.empty
        , catalogTriggers = Map.empty
        , catalogGeneratedReleases = Map.empty
        , catalogOwnedReleases = Map.empty
        , catalogSequences = Map.empty
        , catalogSequenceFallbacks = Map.empty
        , catalogOwnedSequenceWrites = Map.empty
        , catalogConstraints = Map.empty
        , catalogPgBackingNames = Map.empty
        , catalogForeignKeyIds = Set.empty
        , catalogChildRelations = Set.empty
        , catalogTypes = Map.empty
        , catalogDomains = Map.empty
        , catalogStatistics = Map.empty
        , catalogSchemas = Map.empty
        , catalogDuckSchemaEvents = Map.empty
        , catalogDuckMacros = Map.empty
        , catalogDuckAliases = Map.empty
        , catalogSequenceDefaultReleases = Map.empty
        , catalogSqliteHeaders = Map.empty
        , catalogNextConstraint = 0
        }

storageProofCurrent :: Catalog -> RelationState -> Bool
storageProofCurrent cat rel =
    relProvenLocalStorage rel && case catalogStorageProofHorizon cat of
        OpaqueStorageChange lastChange -> relDefinition rel > Just lastChange
        _ -> isJust (relDefinition rel)

startTrackingStorage :: Catalog -> Catalog
startTrackingStorage cat = case catalogStorageProofHorizon cat of
    NoTrackedStorage -> cat {catalogStorageProofHorizon = TrackedStorage}
    _ -> cat

expireStorageProofs :: StatementId -> Catalog -> Catalog
expireStorageProofs sid cat = case catalogStorageProofHorizon cat of
    NoTrackedStorage -> cat
    _ -> cat {catalogStorageProofHorizon = OpaqueStorageChange sid}

newRelation :: RelationKind -> RelationState
newRelation kind =
    RelationState
        { relKind = kind
        , relDefinition = Nothing
        , relCreationFallbacks = Set.empty
        , relViewPopulation = Nothing
        , relViewPopulationUncertain = False
        , relViewIndexInventoryKnown = False
        , relDeferredSequenceEffects = False
        , relViewTypeNames = []
        , relViewBindDeps = Set.empty
        , relViewSourceReleases = Set.empty
        , relProvenLocalStorage = False
        , relCheckAlterPolicy = Nothing
        , relKeyColumns = Set.empty
        , relDeferredReadEffects = Set.empty
        , relColumnShape = UnorderedColumns Set.empty
        , relColumnStorageFeatures = Map.empty
        , relSqliteStorage = Nothing
        , relSqliteUnverifiedAlter = False
        , relSqliteVirtualModule = Nothing
        , relOpaqueLike = False
        , relGeneratedInputs = Map.empty
        , relDefaultInputs = Map.empty
        , relPossibleDefaultSequences = Map.empty
        , relColumnReadEffects = Map.empty
        , relBoundDefaultSequences = Map.empty
        , relOwnedSequenceColumns = Set.empty
        , relSequenceDefaults = Map.empty
        , relRuleRoutes = Map.empty
        , relDataWrites = Set.empty
        , relCardinalityWrites = Set.empty
        , relScanOrderWrites = Set.empty
        , relColumnWrites = Map.empty
        , relSchemaWrites = Set.empty
        , relWritesMayChangeLayout = False
        , relPhysicalSchemaWrite = Nothing
        , relRestoredBy = Nothing
        , relImplicitRollback = False
        , relCreationRowsRestoredBy = Nothing
        , relSources = Set.empty
        , relUnresolvedSources = Set.empty
        , relSourceReads = []
        , relFromQuery = False
        , relPartitionParents = Set.empty
        , relInheritParents = Set.empty
        , relOnCommit = Nothing
        , relOnCommitFrameId = Nothing
        , relRollbackPolicy = RollbackDefinitionAndRows
        , relIndexes = Set.empty
        , relDetachedDependents = Set.empty
        , relDetachedForeignKeys = Map.empty
        , relDetachedColumnDeps = Map.empty
        , relDroppedCheckingIndexes = Set.empty
        , relDroppedOtherIndexes = Set.empty
        , relTriggers = Set.empty
        , relLastTriggerDrop = Nothing
        , relConstraints = Set.empty
        , relStatistics = Set.empty
        , relColumnTypes = Map.empty
        , relColumnDomains = Map.empty
        , relExpressionTypes = Set.empty
        , relPossibleTypes = Set.empty
        , relTableTypes = Set.empty
        , relTableDomains = Set.empty
        , relViewCountsRows = False
        , relViewHasConstantRowProjection = False
        , relColumnLineage = []
        , relInsertProjection = Nothing
        , relPriorInsertRoutes = Map.empty
        , relConditionColumns = []
        , relFieldCandidates = []
        }

-- Pure catalog operations
recordRelationNameEvent :: RelationKey -> RelationNameEvent -> Catalog -> Catalog
recordRelationNameEvent key event catalog
    | Just ident <- nameLast (relationKeyName key) =
        let entry = Map.singleton key event
         in catalog
                { catalogNameHistory = Map.insertWith (Map.unionWith latest) ident entry (catalogNameHistory catalog)
                }
    | otherwise = catalog
    where
        latest (DropOnly sid) (CoupledName _) = CoupledName sid
        latest new _ = new

recordRemovedRelation :: RelationKey -> RemovalInfo -> Catalog -> Catalog
recordRemovedRelation key info catalog =
    catalog
        { catalogRemovedRelations = Map.insert key info (catalogRemovedRelations catalog)
        , catalogRemovedColumns = Map.delete key (catalogRemovedColumns catalog)
        }

clearRemovedRelationTarget :: RelationKey -> Catalog -> Catalog
clearRemovedRelationTarget key catalog =
    catalog {catalogRemovedRelations = Map.delete key (catalogRemovedRelations catalog)}

recordRemovedColumn :: RelationKey -> Ident -> RemovalInfo -> Catalog -> Catalog
recordRemovedColumn key col info catalog =
    catalog
        { catalogRemovedColumns =
            Map.insertWith Map.union key (Map.singleton col info) (catalogRemovedColumns catalog)
        }

clearRemovedColumn :: RelationKey -> Ident -> Catalog -> Catalog
clearRemovedColumn key col catalog =
    catalog {catalogRemovedColumns = Map.update removeOne key (catalogRemovedColumns catalog)}
    where
        removeOne cols =
            let cols' = Map.delete col cols
             in if Map.null cols' then Nothing else Just cols'

moveRemovedColumns :: RelationKey -> RelationKey -> Catalog -> Catalog
moveRemovedColumns oldKey newKey catalog
    | oldKey == newKey = catalog
    | otherwise = case Map.lookup oldKey (catalogRemovedColumns catalog) of
        Nothing -> catalog {catalogRemovedColumns = Map.delete newKey (catalogRemovedColumns catalog)}
        Just cols ->
            catalog
                { catalogRemovedColumns =
                    Map.insert newKey cols (Map.delete oldKey (catalogRemovedColumns catalog))
                }

clearAllRemovedObjects :: StatementId -> Catalog -> Catalog
clearAllRemovedObjects sid catalog =
    catalog
        { catalogRemovedRelations = Map.empty
        , catalogRemovedColumns = Map.empty
        , catalogOpaqueDdlHorizon = Just sid
        }

clearRemovedForKeys :: [RelationKey] -> Catalog -> Catalog
clearRemovedForKeys keys catalog =
    catalog
        { catalogRemovedRelations = foldl' (flip Map.delete) (catalogRemovedRelations catalog) keys
        , catalogRemovedColumns = foldl' (flip Map.delete) (catalogRemovedColumns catalog) keys
        }

lookupRelation :: Catalog -> RelationKey -> Maybe RelationState
lookupRelation catalog key = Map.lookup key (catalogRelations catalog)

-- | The kind of a relation with a known definition, not an external placeholder.
definedRelationKind :: Catalog -> RelationKey -> Maybe RelationKind
definedRelationKind catalog key = do
    relation <- lookupRelation catalog key
    _ <- relDefinition relation
    pure (relKind relation)

insertRelation :: RelationKey -> RelationState -> Catalog -> Catalog
insertRelation key relation catalog =
    let isChild = not (Set.null (relPartitionParents relation) && Set.null (relInheritParents relation))
        children = catalogChildRelations catalog
        children'
            | isChild = Set.insert key children
            | Set.null children = children
            | otherwise = Set.delete key children
        ownerStatement (ColumnSequence sid _) = sid
        ownerStatement (TableCounter sid) = sid
        (mbExisting, rels') =
            Map.insertLookupWithKey (\_ new _ -> new) key relation (catalogRelations catalog)
        byLast'
            | Nothing <- mbExisting
            , not (relationKeyTemp key)
            , Just ident <- nameLast (relationKeyName key) =
                Map.insertWith Set.union ident (Set.singleton key) (catalogRelationsByLast catalog)
            | otherwise = catalogRelationsByLast catalog
        removedRels'
            | isJust (relDefinition relation) = Map.delete key (catalogRemovedRelations catalog)
            | otherwise = catalogRemovedRelations catalog
        removedCols'
            | Just newDef <- relDefinition relation
            , (mbExisting >>= relDefinition) /= Just newDef =
                Map.delete key (catalogRemovedColumns catalog)
            | otherwise =
                Map.update
                    ( \removed ->
                        let remaining = Map.withoutKeys removed (relColumns relation)
                         in if Map.null remaining then Nothing else Just remaining
                    )
                    key
                    (catalogRemovedColumns catalog)
     in catalog
            { catalogRelations = rels'
            , catalogMayHaveOnCommit = catalogMayHaveOnCommit catalog || isJust (relOnCommit relation)
            , catalogRelationsByLast = byLast'
            , catalogChildRelations = children'
            , catalogRemovedRelations = removedRels'
            , catalogRemovedColumns = removedCols'
            , catalogOwnedSequenceWrites =
                Map.foldl'
                    (\history owner -> Map.insertWith (\_ old -> old) owner (ownerStatement owner) history)
                    (catalogOwnedSequenceWrites catalog)
                    (relSequenceDefaults relation)
            }

deleteRelation :: RelationKey -> Catalog -> Catalog
deleteRelation key catalog =
    let children = catalogChildRelations catalog
        children' = if Set.null children then children else Set.delete key children
        byLast = catalogRelationsByLast catalog
        byLast'
            | not (relationKeyTemp key)
            , not (Map.null byLast)
            , Just ident <- nameLast (relationKeyName key) =
                Map.update removeKey ident byLast
            | otherwise = byLast
        removeKey keys =
            let keys' = Set.delete key keys
             in if Set.null keys' then Nothing else Just keys'
     in catalog
            { catalogRelations = Map.delete key (catalogRelations catalog)
            , catalogRelationsByLast = byLast'
            , catalogChildRelations = children'
            }

deleteIndex :: IndexKey -> Catalog -> Catalog
deleteIndex key = #catalogIndexes %~ Map.delete key

deleteTrigger :: TriggerKey -> Catalog -> Catalog
deleteTrigger key = #catalogTriggers %~ Map.delete key

deleteSequence :: SequenceKey -> Catalog -> Catalog
deleteSequence key catalog =
    catalog
        { catalogSequences = Map.delete key (catalogSequences catalog)
        , catalogSequenceFallbacks = Map.delete key (catalogSequenceFallbacks catalog)
        , catalogSequenceDefaultReleases = case Map.lookup key (catalogSequences catalog) >>= sequenceDefinition of
            Just gen -> Map.delete (key, gen) (catalogSequenceDefaultReleases catalog)
            Nothing -> catalogSequenceDefaultReleases catalog
        }

deleteType :: Name -> Catalog -> Catalog
deleteType key = #catalogTypes %~ Map.delete key

deleteDomain :: Name -> Catalog -> Catalog
deleteDomain key = #catalogDomains %~ Map.delete key

deleteStatistics :: Name -> Catalog -> Catalog
deleteStatistics key catalog =
    let withoutOwner = case Map.lookup key (catalogStatistics catalog) of
            Nothing -> catalog
            Just st ->
                #catalogRelations
                    %~ Map.adjust (\rel -> rel {relStatistics = Set.delete key (relStatistics rel)}) (statsStateTable st)
                    $ catalog
     in withoutOwner & #catalogStatistics %~ Map.delete key

pgBackingName :: ConstraintState -> Maybe Ident
pgBackingName state
    | constraintPgBacking state == NoPgIndexBacking = Nothing
    | otherwise = constraintNameIdent (constraintValue state)

removePgBackingName ::
    ConstraintKey -> ConstraintState -> Map Ident (Set ConstraintKey) -> Map Ident (Set ConstraintKey)
removePgBackingName key state names = case pgBackingName state of
    Nothing -> names
    Just name -> Map.update remove name names
    where
        remove keys = let rest = Set.delete key keys in if Set.null rest then Nothing else Just rest

addPgBackingName ::
    ConstraintKey -> ConstraintState -> Map Ident (Set ConstraintKey) -> Map Ident (Set ConstraintKey)
addPgBackingName key state names = case pgBackingName state of
    Nothing -> names
    Just name -> Map.insertWith Set.union name (Set.singleton key) names

-- Name changes and new declarations share the single candidate index maintenance path.
putConstraintState :: ConstraintKey -> ConstraintState -> Catalog -> Catalog
putConstraintState key state catalog =
    catalog
        { catalogConstraints = Map.insert key state (catalogConstraints catalog)
        , catalogPgBackingNames = addPgBackingName key state withoutOld
        }
    where
        withoutOld =
            maybe
                (catalogPgBackingNames catalog)
                (\old -> removePgBackingName key old (catalogPgBackingNames catalog))
                (Map.lookup key (catalogConstraints catalog))

rebuildPgBackingNames :: Map ConstraintKey ConstraintState -> Map Ident (Set ConstraintKey)
rebuildPgBackingNames = Map.foldlWithKey' (\names key state -> addPgBackingName key state names) Map.empty

deleteConstraint :: ConstraintKey -> Catalog -> Catalog
deleteConstraint key catalog = case Map.lookup key (catalogConstraints catalog) of
    Nothing -> catalog
    Just state ->
        catalog
            { catalogConstraints = Map.delete key (catalogConstraints catalog)
            , catalogPgBackingNames = removePgBackingName key state (catalogPgBackingNames catalog)
            , catalogForeignKeyIds = Set.delete key (catalogForeignKeyIds catalog)
            , catalogRelations =
                Map.adjust
                    (\relation -> relation {relConstraints = Set.delete key (relConstraints relation)})
                    (constraintStateTable state)
                    (catalogRelations catalog)
            }

rebuildForeignKeys :: Map ConstraintKey ConstraintState -> Set ConstraintKey
rebuildForeignKeys = Map.keysSet . Map.filter (isForeignKey . constraintValue)
    where
        isForeignKey ForeignKeyConstraint {} = True
        isForeignKey _ = False

rebuildChildRelations :: Map RelationKey RelationState -> Set RelationKey
rebuildChildRelations =
    Map.foldlWithKey'
        ( \acc key relation ->
            if Set.null (relPartitionParents relation) && Set.null (relInheritParents relation)
                then acc
                else Set.insert key acc
        )
        Set.empty

rebuildRelationsByLast :: Map RelationKey RelationState -> Map Ident (Set RelationKey)
rebuildRelationsByLast =
    Map.foldlWithKey'
        ( \acc key _ ->
            if relationKeyTemp key
                then acc
                else case nameLast (relationKeyName key) of
                    Nothing -> acc
                    Just ident -> Map.insertWith Set.union ident (Set.singleton key) acc
        )
        Map.empty

clearRelationObjects :: RelationKey -> Catalog -> Catalog
clearRelationObjects key catalog =
    case lookupRelation catalog key of
        Nothing -> catalog
        Just relation ->
            let withoutIndexes =
                    foldl' (flip deleteIndex) catalog (Set.toList (relIndexes relation))
                withoutTriggers =
                    foldl' (flip deleteTrigger) withoutIndexes (Set.toList (relTriggers relation))
                withoutConstraints =
                    foldl' (flip deleteConstraint) withoutTriggers (Set.toList (relConstraints relation))
                withoutStats =
                    foldl' (flip deleteStatistics) withoutConstraints (Set.toList (relStatistics relation))
             in deleteRelation key withoutStats

-- Write signatures
data WriteSignature
    = InsertSignature
    | UpdateSignature !(Set Ident)
    | DeleteSignature !DeleteScope
    | MergeSignature
    | TruncateSignature
    deriving (Eq, Ord, Show)

writeSignature :: WriteKind -> [Ident] -> WriteSignature
writeSignature kind columns =
    case kind of
        InsertWrite _ -> InsertSignature
        UpdateWrite _ -> UpdateSignature (Set.fromList columns)
        DeleteWrite scope -> DeleteSignature scope
        MergeWrite {} -> MergeSignature
        TruncateWrite {} -> TruncateSignature

-- Name utilities
nameSuffix :: Name -> Name -> Bool
nameSuffix (Name requested) (Name stored) =
    length requested <= length stored
        && drop (length stored - length requested) stored == requested
