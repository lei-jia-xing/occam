-- | Pure catalog dependency queries shared by catalog-operation handlers.
module Occam.Dependency.Query (
    relationDefinitionDeps,
    relationNameDeps,
    relationTargetDeps,
    schemaAttachmentDeps,
    duckCatalogAliasDeps,
    sqliteHeaderDeps,
    sqliteEponymousHeaderDeps,
    sqliteEponymousHeaderField,
    sequenceAccessDeps,
    sequenceAccessDepsWith,
    createReleaseDeps,
    renameReleaseDeps,
    ownedReleaseDeps,
    duckDBReleaseSurvivesCatalogChanges,
    exactReleasedRelationStillVacant,
    exactReleasedObjectStillVacant,
    sqliteExplicitSlot,
    sqliteExactRelationSlotHasIndex,
    indexCreationDeps,
    indexRelationKey,
    relationSlotDeps,
    PgClassClaim (..),
    pgClassClaims,
    pgClassNamespaceKnown,
    pgClassClaimCertain,
    constraintIndexDeps,
    releaseGeneratedObjects,
    classNamespace,
    ownedSequencesForRelation,
    ownedSequencesForColumn,
    mayDisambiguateGeneratedName,
    releaseNamedObject,
    releaseRelationObjectNames,
    releaseRowType,
    relationObjectDeps,
    typeNameDeps,
    typeShadowDeps,
    relationColumnWriteDeps,
    coupledWriteColumns,
    storedWriteColumns,
    possibleRowidAliases,
    sqlitePhysicalKeyColumns,
    constraintColumnsOf,
    referencedParentColumns,
    relationIndexDeps,
    missingConcurrentRefreshIndex,
    relationOwnedIndexes,
    knownIndex,
    duckDBHasBoundStandaloneIndex,
    duckDBIndexReleaseDeps,
    duckDBRetainedIndexDrops,
    duckDBForeignKeyReleaseDeps,
    duckDBHasBoundForeignKeyChild,
    duckDBBoundForeignKeyChildren,
    duckDBSequenceDefaultOwners,
    duckDBPossibleSequenceDefaultOwners,
    duckDBHasOwnedForeignKeyColumn,
    duckDBUpdateOrderImpact,
    relationStatisticsDeps,
    relationTypeDomainDeps,
    postgresBoundTypeCandidates,
    typeStateDeps,
    domainStateDeps,
    statsStateDeps,
    typeDomainDeps,
    typeDomainNames,
    typeStateAllDeps,
    domainStateAllDeps,
    relationTriggerDeps,
    sqliteTriggerValidationSources,
    sqliteTriggerColumnTarget,
    sqliteTriggerColumnValidationDeps,
    sqliteValidationDepsAfterReleases,
    sqliteDropColumnDanglingViewDeps,
    childrenOf,
    partitionChildrenOf,
    reachableRelations,
    relationAndAncestors,
    viewSourceRequirements,
    viewSourceRequirementsIn,
    viewValidationRequirements,
    recordViewBindingReleases,
    fieldReadDeps,
    viewSourcesBound,
    viewTypeDeps,
    storedViewSourceKeys,
    storedViewSourceKeysIn,
    relationReadDeps,
    relationReadDepsIn,
    relationWriteDeps,
    relationAllDeps,
    allForeignKeys,
    lookupForeignKey,
    foreignKeyParentKeys,
    detachedKeyDeps,
    detachedRelationDeps,
    recordForeignKeyRemovals,
    hasUnresolvedForeignKeyDefinition,
    hasUnprovenTemporalForeignKeyDefinition,
    constraintNameIdent,
    namedPgBackingIndex,
    installConstraints,
    resolveUsingIndex,
    namespaceDeps,
    schemaPrefixDeps,
    relationConstraintDeps,
) where

import Data.List (find, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Occam.Core.Schema (
    ColumnStorageFeature (..),
    Constraint (..),
    DeleteScope (..),
    DmlOutput (..),
    ForeignKey (..),
    ForeignKeyParentBinding (..),
    Ident (..),
    IndexRef (..),
    IndexRole (..),
    IndexSchemaPlacement (..),
    IndexShape (..),
    InlineIndexKind (..),
    KeyColumns (..),
    MergeArm (..),
    Name (..),
    NameRef (..),
    PredicateAliasBinding (..),
    PredicateOrderWitness (..),
    ReadFact (..),
    ReadMode (..),
    RelationKind (..),
    SourceColumn (..),
    SqliteRowLayout (..),
    SqliteTableStorage (..),
    SqliteVirtualModule (..),
    TriggerRef (..),
    UpdateScope (..),
    ViewColumnLineage (..),
    WriteKind (..),
    foreignKeyChildColumns,
    keyMembers,
    scanOrderReadCandidate,
 )
import Occam.Core.Semantics (
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    ObjectRef (..),
    SqliteHeaderDatabase (..),
    SqliteHeaderField,
    TriggerBody (TriggerInline),
    TriggerColumnRef (..),
    TriggerEffect (TriggerRead),
    ViewSourceBinding (BindViewRelations),
    sqliteHeaderField,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Enforcement (
    allForeignKeys,
    detachedKeyDeps,
    detachedRelationDeps,
    foreignKeyParentKeys,
    hasUnprovenTemporalForeignKeyDefinition,
    hasUnresolvedForeignKeyDefinition,
    lookupForeignKey,
    recordForeignKeyRemovals,
    referencedParentColumns,
 )
import Occam.Dependency.Resolve (
    canonicalSchemaName,
    exactReleasedRelationStatement,
    postgresRowOwner,
    postgresRowTypeName,
    releasedRelationName,
    resolveIndexKeys,
    resolveRelationKeys,
    resolveSequenceKeys,
    resolveTriggerKeys,
    resolveTypeKeys,
    resolveViewSourceKeysIn,
    tableSchemaIndexKey,
    tableTypePath,
    typeLookupPath,
    vacantRelationRelease,
    viewScope,
    viewTypeLookupPath,
 )
import Occam.Dependency.State (
    Catalog (..),
    ConstraintKey (..),
    ConstraintState (..),
    DefaultSequenceBinding (..),
    DomainState (..),
    Eval (
        evalCatalog,
        evalDuckDBClosedTransactions,
        evalSession,
        evalTransactionActive,
        evalTransactionBoundary
    ),
    IndexKey (..),
    IndexState (..),
    OwnedKey (..),
    PgConstraintBacking (..),
    RelationKey (..),
    RelationNameEvent (..),
    RelationState (..),
    ScanState (scanCatalogChanges, scanDuckDBClosedTransactions),
    SequenceKey (..),
    SequenceState (..),
    SessionState (
        sessAttachedBy,
        sessDefaultRelationSchema,
        sessDetachedBy,
        sessForeignKeyChecks,
        sessOpaqueAttachBy,
        sessSequenceTables,
        sessTempSchema,
        sessViewSourceBinding
    ),
    StatisticsState (..),
    TriggerState (..),
    TypeState (..),
    columnsWithStorageFeature,
    hasDeclaredColumn,
    hasDeclaredColumns,
    insertRelation,
    lookupRelation,
    modifyRelation,
    nameLast,
    newRelation,
    recordOwnedRelease,
    recordRelationNameEvent,
    relColumns,
    sqliteDeclaredColumns,
 )
import Occam.Dependency.State.Catalog (
    constraintNameIdent,
    definitionStateDeps,
    indexOrigins,
    putConstraintState,
    recordDetachedColumnDeps,
    sequenceOrigins,
    triggerOrigins,
 )

-- Relation dependency queries

{- | A snapshot can keep the original shadow alive. Test the reference
in the reader's current namespace, not the namespace at RENAME time.
The last identifier only narrows the candidates; the original resolver
decides whether restoring the old key would change this binding.
-}
relationNameDeps ::
    (Catalog -> NameRef -> [RelationKey]) -> Catalog -> RelationKey -> NameRef -> Set StatementId
relationNameDeps resolve catalog key ref
    | Just ident <- nameLast (nameRefName ref)
    , Just candidates <- Map.lookup ident (catalogNameHistory catalog) =
        Set.fromList
            [ nameEventStatement release
            | (old, release) <- Map.toList candidates
            , old /= key
            , Map.notMember old (catalogRelations catalog)
            , resolve (insertRelation old (newRelation TableRelation) catalog) ref == [old]
            ]
    | otherwise = Set.empty

{- | A retained allocation can keep a dropped shadow alive. As for
relationNameDeps, test whether the original reference would bind to
that key if restored. Resolution only inspects membership, not values.
-}
sequenceAccessDeps ::
    SessionState -> Catalog -> NameRef -> SequenceKey -> ReadMode -> Set StatementId
sequenceAccessDeps session = sequenceAccessDepsWith (resolveSequenceKeys session) session

-- The restored-shadow proof must use the lookup that bound the expression,
-- not a newly qualified spelling of the resulting slot.
sequenceAccessDepsWith ::
    (Catalog -> NameRef -> [SequenceKey]) ->
    SessionState ->
    Catalog ->
    NameRef ->
    SequenceKey ->
    ReadMode ->
    Set StatementId
sequenceAccessDepsWith resolve session catalog ref key mode = case Map.lookup key entries of
    Nothing -> Set.empty
    Just state ->
        Set.unions
            [ sequenceOrigins state
            , if mode == ReadSchema then Set.empty else sequenceWrites state
            , Set.fromList
                [ sid
                | (old, sid) <- releases
                , Map.notMember old entries
                , let restored = catalog {catalogSequences = Map.insert old state entries}
                , resolve restored ref == [old]
                ]
            ]
    where
        entries = catalogSequences catalog
        ident = nameLast (nameRefName ref)
        releases
            | sharesSequenceNames session =
                [ (SequenceKey temporary name, nameEventStatement event)
                | Just part <- [ident]
                , (RelationKey temporary name, event) <-
                    Map.toList (Map.findWithDefault Map.empty part (catalogNameHistory catalog))
                ]
            | otherwise =
                [ (old, sid)
                | (OwnedSequence old, sid) <- Map.toList (catalogOwnedReleases catalog)
                , nameLast (sequenceKeyName old) == ident
                ]

-- | DML and DDL targets use ordinary relation resolution.
sqliteHeaderDeps ::
    Catalog -> SqliteHeaderDatabase StatementId -> SqliteHeaderField -> Set StatementId
sqliteHeaderDeps catalog database field =
    foldMap definitionStateDeps (Map.lookup (database, field) (catalogSqliteHeaders catalog))

-- After normal binding found no relation, these two eponymous SQLite
-- tables observe main, even with an explicit schema qualifier. A dropped
-- namesake remains relevant: keeping its creation without the release
-- would hide the eponymous table again.
sqliteEponymousHeaderField :: SessionState -> NameRef -> Maybe (Ident, SqliteHeaderField)
sqliteEponymousHeaderField session ref
    | Just SQLiteMain <- sessDefaultRelationSchema session
    , Just part@(Ident spelling) <- nameLast (nameRefName ref)
    , Just field <- T.stripPrefix "pragma_" spelling >>= sqliteHeaderField =
        Just (part, field)
    | otherwise = Nothing

sqliteEponymousHeaderDeps :: SessionState -> Catalog -> NameRef -> Set StatementId
sqliteEponymousHeaderDeps session catalog ref
    | Just (part, field) <- sqliteEponymousHeaderField session ref =
        let oldSlots = Map.keys (Map.findWithDefault Map.empty part (catalogNameHistory catalog))
            relevant key
                | nameRefTemp ref = relationKeyTemp key
                | Name [_] <- nameRefName ref = True
                | otherwise = not (relationKeyTemp key) && relationKeyName key == nameRefName ref
         in sqliteHeaderDeps catalog SqliteMainHeader field
                `Set.union` Set.fromList (mapMaybe (vacantRelationRelease catalog) (filter relevant oldSlots))
    | otherwise = Set.empty

{- | An observed alias event and its transaction exit are evidence, not
proof that an attachment succeeded or that a child object is still live.
-}
duckCatalogAliasDeps :: Catalog -> Ident -> Set StatementId
duckCatalogAliasDeps catalog alias =
    maybe Set.empty (\(event, exit) -> Set.fromList (event : catMaybes [exit])) $
        Map.lookup alias (catalogDuckAliases catalog)

schemaAttachmentDeps :: SessionState -> Ident -> Set StatementId
schemaAttachmentDeps session schema =
    Set.fromList
        ( catMaybes
            [ Map.lookup schema (sessOpaqueAttachBy session)
            , Map.lookup schema (sessAttachedBy session)
            , Map.lookup schema (sessDetachedBy session)
            ]
        )

relationTargetDeps :: SessionState -> Catalog -> RelationKey -> NameRef -> Set StatementId
relationTargetDeps session = relationNameDeps (resolveRelationKeys session)

nameEventStatement :: RelationNameEvent -> StatementId
nameEventStatement (DropOnly sid) = sid
nameEventStatement (CoupledName sid) = sid

{- | Reuse must keep an earlier release if another relation can retain
the old generation, even when the release itself was an ordinary DROP.
-}
createReleaseDeps :: Catalog -> RelationKey -> Set StatementId
createReleaseDeps catalog key =
    generatedReleaseDeps catalog key `Set.union` case releasedRelationName catalog key of
        Just (CoupledName sid) -> Set.singleton sid
        _ -> Set.empty

renameReleaseDeps :: Catalog -> RelationKey -> Set StatementId
renameReleaseDeps catalog key =
    generatedReleaseDeps catalog key
        `Set.union` maybe Set.empty (Set.singleton . nameEventStatement) (releasedRelationName catalog key)

classNamespace :: RelationKey -> (Bool, [Ident])
classNamespace (RelationKey temporary (Name parts)) = (temporary, maybe [] fst (unsnoc parts))

generatedReleaseDeps :: Catalog -> RelationKey -> Set StatementId
generatedReleaseDeps catalog key =
    maybe Set.empty Set.singleton (Map.lookup (classNamespace key) (catalogGeneratedReleases catalog))

-- A surviving snapshot can retain an owner after a table/column drop.
-- PostgreSQL chooses names for serial/identity sequences and unnamed
-- key indexes, including truncation and disambiguation. Do not guess:
-- a later pg_class name in this namespace may need the release.
-- Explicitly named key indexes have an exact slot instead. Chain each
-- uncertain release to the previous one, so consumers need one edge.
releaseGeneratedObjects ::
    SessionState -> StatementId -> RelationKey -> Catalog -> Catalog -> (Catalog, Set StatementId)
releaseGeneratedObjects session sid key before after
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just old <- lookupRelation before key
    , Just generation <- relDefinition old =
        let current = lookupRelation after key
            removed :: (Ord a) => (RelationState -> Set a) -> Set a
            removed field = field old `Set.difference` maybe Set.empty field current
            removedConstraints =
                [ state
                | ck <- Set.toList (removed relConstraints)
                , Just state <- [Map.lookup ck (catalogConstraints before)]
                ]
            exact =
                foldl'
                    (\cat idx -> releaseNamedObject session sid (OwnedIndex idx) cat)
                    after
                    (mapMaybe (namedPgBackingIndex session) removedConstraints)
            names =
                constraintIndexNames
                    [ constraintValue state
                    | state <- removedConstraints
                    , constraintPgBacking state /= NamedPgIndexBacking
                    ]
            release catalog name =
                releaseNamedObject session sid (OwnedIndex (tableSchemaIndexKey session key name)) catalog
            named = foldl' release exact (catMaybes names)
         in if Set.notMember generation (catalogCopiedDeps before)
                then (exact, Set.empty)
                else
                    if Set.null (removed relOwnedSequenceColumns) && Nothing `notElem` names
                        then (named, Set.empty)
                        else
                            ( named
                                { catalogGeneratedReleases = Map.insert (classNamespace key) sid (catalogGeneratedReleases named)
                                }
                            , generatedReleaseDeps before key
                            )
    | otherwise = (after, Set.empty)

-- The reverse dependency matters too: dropping an earlier table/view
-- can leave behind an owner which chose a different generated name
-- because that slot was occupied. Reusing the slot then needs both
-- the original reservation and its release.
mayDisambiguateGeneratedName :: SessionState -> Catalog -> RelationKey -> StatementId -> Bool
mayDisambiguateGeneratedName session catalog reserved generation =
    sessDefaultRelationSchema session == Just PostgreSQLPublic
        && any laterOwner (Map.toList (catalogRelations catalog))
    where
        laterOwner (key, relation) =
            key /= reserved
                && classNamespace key == classNamespace reserved
                && ( relDefinition relation > Just generation
                        || Set.lookupMax (relSchemaWrites relation) > Just generation
                   )
                && ( not (Set.null (relOwnedSequenceColumns relation))
                        || Nothing `elem` constraintIndexNames (constraints relation)
                   )
        constraints relation =
            [ constraintValue state
            | ck <- Set.toList (relConstraints relation)
            , Just state <- [Map.lookup ck (catalogConstraints catalog)]
            ]

constraintIndexNames :: [Constraint] -> [Maybe Ident]
constraintIndexNames constraints =
    [constraintNameIdent constraint | constraint <- constraints, isKey constraint]
    where
        isKey PrimaryKeyConstraint {} = True
        isKey UniqueConstraint {} = True
        isKey UsingIndexConstraint {} = True
        isKey _ = False

-- A named key on a different table can claim the same slot as an
-- explicit CREATE INDEX. An unnamed key lets PostgreSQL choose a name.
constraintIndexDeps :: SessionState -> Catalog -> RelationKey -> [Constraint] -> Set StatementId
constraintIndexDeps session catalog key constraints
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session =
        Set.unions
            [ ownedReleaseDeps session catalog (OwnedIndex (tableSchemaIndexKey session key name))
            | Just name <- constraintIndexNames constraints
            ]
    | otherwise = Set.empty

-- PostgreSQL objects share pg_class. MariaDB sequences are special
-- tables, but an index name does not occupy a table slot there.
sharesSequenceNames :: SessionState -> Bool
sharesSequenceNames session =
    sessDefaultRelationSchema session == Just PostgreSQLPublic || sessSequenceTables session

sharedRelationKey :: SessionState -> OwnedKey -> Maybe RelationKey
sharedRelationKey session (OwnedSequence (SequenceKey temporary name))
    | sharesSequenceNames session = Just (RelationKey temporary name)
sharedRelationKey session owner
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session = case owner of
        OwnedIndex (NamedIndexKey name) -> Just (indexRelationKey session name)
        _ -> Nothing
    | otherwise = Nothing

indexRelationKey :: SessionState -> Name -> RelationKey
indexRelationKey session (Name [schema, part])
    | Just schema == sessTempSchema session = RelationKey True (Name [part])
indexRelationKey _ name = RelationKey False name

-- SQLite shares DDL slots, not lookup paths. A temporary index can
-- block CREATE TEMP TABLE but cannot shadow a SELECT from main.
-- Keep the two release histories separate and consult both at creation.
indexCreationDeps :: SessionState -> Catalog -> IndexKey -> Set StatementId
indexCreationDeps session catalog key =
    ownedReleaseDeps session catalog (OwnedIndex key) `Set.union` case key of
        NamedIndexKey name
            | sessDefaultRelationSchema session == Just SQLiteMain ->
                createReleaseDeps catalog (indexRelationKey session name)
        _ -> Set.empty

-- Name occupancy is distinct from release provenance. The candidate index
-- narrows the authoritative states to this final identifier.
data PgClassClaim
    = PgRelationClaim !RelationKey
    | PgIndexClaim !IndexKey
    | PgPossibleIndexClaim !IndexKey
    | PgSequenceClaim !SequenceKey
    | PgKeyConstraintClaim !ConstraintKey
    | PgPossibleKeyConstraintClaim !ConstraintKey
    deriving (Eq)

pgClassClaimCertain :: PgClassClaim -> Bool
pgClassClaimCertain (PgPossibleIndexClaim _) = False
pgClassClaimCertain (PgPossibleKeyConstraintClaim _) = False
pgClassClaimCertain _ = True

{- | A namespace with no unresolved relation-created pg_class names.
Shared by exact slot-moving operations; unknown generated names cannot
prove a destination free.
-}
pgClassNamespaceKnown :: Catalog -> Ident -> Bool
pgClassNamespaceKnown catalog schema =
    not (any unresolvedNamespace (Map.toList (catalogRelations catalog)))
    where
        unresolvedNamespace (RelationKey temporary (Name parts), rel) =
            not temporary
                && ( Set.member (Name [schema]) (relCreationFallbacks rel)
                        || case parts of
                            [actual, _]
                                | actual == schema ->
                                    relOpaqueLike rel
                                        || not (Set.null (relCreationFallbacks rel))
                                        || not (Set.null (relOwnedSequenceColumns rel))
                                        || any unknownKey (Set.toList (relConstraints rel))
                            _ -> False
                   )
        unknownKey key = case Map.lookup key (catalogConstraints catalog) of
            Just st
                | constraintPgBacking st == UnprovenPgIndexBacking -> True
                | OtherConstraint {} <- constraintValue st -> True
                | otherwise -> False
            Nothing -> True

pgClassClaims :: SessionState -> Catalog -> RelationKey -> [(PgClassClaim, Set StatementId)]
pgClassClaims session catalog slot@(RelationKey temporary name) =
    [ (PgRelationClaim slot, relationDefinitionDeps catalog slot)
    | Just rel <- [lookupRelation catalog slot]
    , isJust (relDefinition rel)
    ]
        ++ [ ( indexClaim key st
             , origins (indexDefinition st) (indexRestoredBy st)
             )
           | Just part <- [nameLast name]
           , let key = tableSchemaIndexKey session slot part
           , Just st <- [Map.lookup key (catalogIndexes catalog)]
           , isJust (indexDefinition st)
           ]
        ++ [ (PgSequenceClaim key, origins (sequenceDefinition st) (sequenceRestoredBy st))
           | let key = SequenceKey temporary name
           , Just st <- [Map.lookup key (catalogSequences catalog)]
           , isJust (sequenceDefinition st)
           ]
        ++ [ ( claim
             , origins (constraintDefinition st) (constraintRestoredBy st)
                <> Set.fromList [sid | Just (CoupledName sid) <- [releasedRelationName catalog slot]]
             )
           | Just part <- [nameLast name]
           , key <- Set.toList (Map.findWithDefault Set.empty part (catalogPgBackingNames catalog))
           , Just st <- [Map.lookup key (catalogConstraints catalog)]
           , Just (claim, NamedIndexKey indexName) <- [keyClaim key st]
           , indexRelationKey session indexName == slot
           , isJust (constraintDefinition st)
           ]
    where
        origins definition restored = Set.fromList (catMaybes [definition, restored])
        exactOwner owner =
            any
                (\rel -> isJust (relDefinition rel) && Set.null (relCreationFallbacks rel))
                (lookupRelation catalog owner)
        indexClaim key st
            | any exactOwner (indexStateTable st) = PgIndexClaim key
            | otherwise = PgPossibleIndexClaim key
        keyClaim key st
            | Just index <- namedPgBackingIndex session st =
                Just
                    ( if exactOwner (constraintStateTable st)
                        then PgKeyConstraintClaim key
                        else PgPossibleKeyConstraintClaim key
                    , index
                    )
            | constraintPgBacking st == UnprovenPgIndexBacking
            , Just cname <- constraintNameIdent (constraintValue st) =
                Just (PgPossibleKeyConstraintClaim key, tableSchemaIndexKey session (constraintStateTable st) cname)
            | otherwise = Nothing

-- IF NOT EXISTS also skips installation when another kind of object
-- occupies the slot. Placeholder states do not prove existence.
relationSlotDeps :: SessionState -> Catalog -> RelationKey -> Set StatementId
relationSlotDeps session catalog key@(RelationKey temporary name)
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session =
        foldMap snd (find (legacyClaim . fst) (pgClassClaims session catalog key))
    | sharesSequenceNames session =
        case lookupRelation catalog key of
            Just relation | Just _ <- relDefinition relation -> relationDefinitionDeps catalog key
            _
                | Just sequenceState <- Map.lookup (SequenceKey temporary name) (catalogSequences catalog)
                , Just sid <- sequenceDefinition sequenceState ->
                    Set.insert sid (foldMap Set.singleton (sequenceRestoredBy sequenceState))
                | otherwise -> Set.empty
    | otherwise = Set.empty
    where
        -- Existing conditional-creation and attachment callers use this
        -- provenance query, not the stronger occupancy proof used by CREATE TABLE.
        legacyClaim (PgKeyConstraintClaim _) = False
        legacyClaim (PgPossibleKeyConstraintClaim _) = False
        legacyClaim _ = True

{- | DROP and CREATE OR REPLACE both remove the old owner's indexes
and triggers. Record these names before clearing the catalog objects:
a snapshot or a trigger write can keep the old definition in a slice.
-}
releaseRelationObjectNames :: SessionState -> StatementId -> RelationKey -> Catalog -> Catalog
releaseRelationObjectNames session sid key catalog =
    case lookupRelation catalog key of
        Just relation ->
            foldl'
                (flip (releaseNamedObject session sid))
                catalog
                ( map OwnedTrigger (Set.toList (relTriggers relation))
                    ++ map OwnedIndex (Set.toList (relIndexes relation))
                )
        Nothing -> catalog

-- Index and sequence releases can expose a previously shadowed name,
-- even when the subsequent use refers to a different kind of object.
releaseNamedObject :: SessionState -> StatementId -> OwnedKey -> Catalog -> Catalog
releaseNamedObject session sid owner =
    case sharedRelationKey session owner of
        Just key -> recordRelationNameEvent key (CoupledName sid) . release
        Nothing -> release
    where
        release = recordOwnedRelease sid owner

ownedReleaseDeps :: SessionState -> Catalog -> OwnedKey -> Set StatementId
ownedReleaseDeps session catalog owner = case sharedRelationKey session owner of
    Just key -> renameReleaseDeps catalog key
    Nothing -> maybe Set.empty Set.singleton (Map.lookup owner (catalogOwnedReleases catalog))

{- | Check whether a recorded DuckDB release still proves vacancy, after
the caller confirms the slot is absent. Catalog-transparent reads
and the actual close of the release's own transaction are allowed.
Rollback that restored the object also restores its release record.
-}
duckDBReleaseSurvivesCatalogChanges :: ScanState -> StatementId -> Bool
duckDBReleaseSurvivesCatalogChanges = releaseSurvivesCatalogChanges True

releaseSurvivesCatalogChanges :: Bool -> ScanState -> StatementId -> Bool
releaseSurvivesCatalogChanges allowOwnClose scan released =
    case Set.lookupMax changes of
        Nothing -> True
        Just latest
            | latest <= released -> True
            | allowOwnClose
            , Just (_, close) <- Map.lookupLT released (scanDuckDBClosedTransactions scan)
            , latest == close ->
                maybe True (<= released) (Set.lookupLT close changes)
            | otherwise -> False
    where
        changes = scanCatalogChanges scan

{- | A recorded release of this exact relation still proves vacancy
through catalog-transparent reads. Only DuckDB currently tracks the
close of the release's own transaction for this proof.
-}
exactReleasedRelationStillVacant ::
    ScanState -> StatementId -> SessionState -> Catalog -> NameRef -> Bool
exactReleasedRelationStillVacant scan sid session catalog ref
    | Just released <- exactReleasedRelationStatement session catalog ref
    , released < sid =
        case sessDefaultRelationSchema session of
            Just DuckDBMain -> duckDBReleaseSurvivesCatalogChanges scan released
            Just SQLiteMain -> releaseSurvivesCatalogChanges False scan released
            _ -> False
    | otherwise = False

{- | Check a catalog-writing statement's exact object, without treating
a bare spelling as proof that another namespace has no namesake.
-}
exactReleasedObjectStillVacant ::
    ScanState -> StatementId -> SessionState -> Catalog -> ObjectRef -> Bool
exactReleasedObjectStillVacant scan sid session catalog object =
    case sessDefaultRelationSchema session of
        Just DuckDBMain -> duckDBTarget object
        Just SQLiteMain -> sqliteTarget object
        _ -> False
    where
        duckDBTarget = \case
            ObjectRelation ref -> exactReleasedRelationStillVacant scan sid session catalog ref
            ObjectType name
                | explicitEmbeddedSlot name
                , [key] <- resolveTypeKeys session catalog name ->
                    vacant (Map.member key (catalogTypes catalog)) (OwnedType key)
            ObjectSequence ref
                | nameRefTemp ref || explicitEmbeddedSlot (nameRefName ref)
                , [key] <- resolveSequenceKeys session catalog ref ->
                    vacant (Map.member key (catalogSequences catalog)) (OwnedSequence key)
            ObjectIndex ref@(NamedIndex name)
                | explicitEmbeddedSlot name
                , [key] <- resolveIndexKeys session catalog ref ->
                    vacant (Map.member key (catalogIndexes catalog)) (OwnedIndex key)
            ObjectSchema name@(Name [Ident "memory", _]) ->
                let key = canonicalSchemaName session name
                 in vacant (Map.member key (catalogSchemas catalog)) (OwnedSchema key)
            _ -> False
        sqliteTarget = \case
            ObjectIndex ref@(NamedIndex name)
                | sqliteExplicitSlot name
                , [key] <- resolveIndexKeys session catalog ref ->
                    vacant (Map.member key (catalogIndexes catalog)) (OwnedIndex key)
            ObjectTrigger ref@(NamedTrigger name)
                | sqliteExplicitSlot name
                , [key] <- resolveTriggerKeys session catalog ref ->
                    vacant (Map.member key (catalogTriggers catalog)) (OwnedTrigger key)
            _ -> False
        vacant occupied owner =
            not occupied
                && any
                    (\released -> released < sid && releaseSurvivesCatalogChanges allowOwnClose scan released)
                    (ownedReleaseDeps session catalog owner)
        allowOwnClose = sessDefaultRelationSchema session == Just DuckDBMain
        explicitEmbeddedSlot (Name parts) = case parts of
            [Ident "memory", _, _] -> True
            [Ident "temp", Ident "main", _] -> True
            _ -> False

-- | An explicitly named slot in a known embedded SQLite catalog.
sqliteExplicitSlot :: Name -> Bool
sqliteExplicitSlot (Name [schema, _]) = schema == Ident "main" || schema == Ident "temp"
sqliteExplicitSlot _ = False

{- | A live SQLite index excludes a table or view in the same exact
embedded slot. It does not prove that a bare lookup has no namesake.
-}
sqliteExactRelationSlotHasIndex :: SessionState -> Catalog -> NameRef -> Bool
sqliteExactRelationSlotHasIndex session catalog ref
    | sessDefaultRelationSchema session == Just SQLiteMain
    , nameRefTemp ref || sqliteExplicitSlot (nameRefName ref)
    , [key] <- resolveRelationKeys session catalog ref
    , isNothing (lookupRelation catalog key >>= relDefinition)
    , Just part <- nameLast (relationKeyName key) =
        isJust
            (Map.lookup (tableSchemaIndexKey session key part) (catalogIndexes catalog) >>= indexDefinition)
    | otherwise = False

-- PostgreSQL tables and views own a row type. Their names can
-- conflict with explicit types and domains, but an index or sequence
-- in pg_class is not a row type. Keep the two release histories
-- distinct: ordinary relation reuse still uses createReleaseDeps.
releaseRowType :: SessionState -> StatementId -> RelationKey -> Catalog -> Catalog
releaseRowType session sid key = case postgresRowTypeName session key of
    Just name -> recordOwnedRelease sid (OwnedRowType name)
    Nothing -> id

relationObjectDeps :: SessionState -> Catalog -> RelationKey -> Set StatementId
relationObjectDeps session catalog key
    | Just name <- postgresRowTypeName session key = ownedReleaseDeps session catalog (OwnedType name)
    | Just SQLiteMain <- sessDefaultRelationSchema session
    , Just part <- nameLast (relationKeyName key) =
        ownedReleaseDeps session catalog (OwnedIndex (tableSchemaIndexKey session key part))
    | otherwise = Set.empty

typeNameDeps :: SessionState -> Catalog -> Name -> Set StatementId
typeNameDeps session catalog name =
    Set.union
        (ownedReleaseDeps session catalog (OwnedType name))
        (ownedReleaseDeps session catalog (OwnedRowType name))

-- A retained use of a previously shadowed type can keep a higher
-- priority definition alive. Keep the release that exposed the key.
typeShadowDeps :: SessionState -> Catalog -> Name -> Name -> Set StatementId
typeShadowDeps session catalog spelling key =
    foldMap (typeNameDeps session catalog) (takeWhile (/= key) (typeLookupPath session spelling))

-- A recreated enum may have the same labels but a different ordering.
-- Retain both the current definition and releases exposing that name.
viewTypeDeps ::
    SessionState -> Catalog -> Maybe RelationKey -> RelationKey -> [Name] -> Set StatementId
viewTypeDeps session catalog enclosing owner =
    foldMap (typePathDeps session catalog . viewTypeLookupPath session enclosing owner)

typePathDeps :: SessionState -> Catalog -> [Name] -> Set StatementId
typePathDeps session catalog path =
    let (prior, matches) = break (`Map.member` catalogTypes catalog) path
        selected = case matches of
            key : _ -> typeDomainDeps session catalog (Set.singleton key) Set.empty
            [] -> Set.empty
     in foldMap (typeNameDeps session catalog) prior `Set.union` selected

-- Defaults can use the owner path, whereas CHECK and virtual
-- generated expressions use the current session. Only generated
-- values can observe a new type during a later table scan.
expressionTypeDeps ::
    SessionState -> Catalog -> Maybe RelationKey -> RelationState -> Set StatementId
expressionTypeDeps session catalog enclosing =
    foldMap (typePathDeps session catalog . lookupPath) . relExpressionTypes
    where
        -- A view supplies its schema for bare generated casts. A
        -- qualified type still belongs to the table expression.
        lookupPath name@(Name [_])
            | Just view <- enclosing = viewTypeLookupPath session Nothing view name
        lookupPath name = typeLookupPath session name

tableWriteTypeDeps :: SessionState -> Catalog -> RelationKey -> RelationState -> Set StatementId
tableWriteTypeDeps session catalog owner relation =
    expressionTypeDeps session catalog Nothing relation
        `Set.union` foldMap
            (typePathDeps session catalog . tableTypePath session catalog owner)
            (relExpressionTypes relation)

-- | Statement IDs that defined, schema-wrote, or restored @key@.
relationDefinitionDeps :: Catalog -> RelationKey -> Set StatementId
relationDefinitionDeps catalog key =
    case lookupRelation catalog key of
        Nothing -> Set.empty
        Just relation ->
            Set.fromList
                ( catMaybes
                    [ relDefinition relation
                    , relRestoredBy relation
                    , relCreationRowsRestoredBy relation
                    ]
                )
                `Set.union` relSchemaWrites relation
                `Set.union` maybe Set.empty Set.singleton (relPhysicalSchemaWrite relation)

-- | Dependency edges from writes touching any column in @columns@ (transitive over composite constraints\/FKs).
relationColumnWriteDeps ::
    SessionState -> Catalog -> RelationKey -> RelationState -> [Ident] -> Set StatementId
relationColumnWriteDeps session catalog key relation columns
    | null columns = Set.unions (Map.elems (relColumnWrites relation))
    | otherwise = columnWritesFor relation (coupledWriteColumns session catalog key columns)

columnWritesFor :: RelationState -> Set Ident -> Set StatementId
columnWritesFor relation = foldMap (\column -> Map.findWithDefault Set.empty column (relColumnWrites relation))

-- | Expand column dependencies through constraints and directed generated inputs.
coupledWriteColumns :: SessionState -> Catalog -> RelationKey -> [Ident] -> Set Ident
coupledWriteColumns _ _ _ [] = Set.empty
coupledWriteColumns session catalog key columns = expand (Set.fromList columns)
    where
        relation = fromMaybe (newRelation TableRelation) (lookupRelation catalog key)
        localSets =
            [ constraintColumnsOf constraint
            | constraintKey <- Set.toList (relConstraints relation)
            , Just state <- [Map.lookup constraintKey (catalogConstraints catalog)]
            , let constraint = constraintValue state
            , -- Computing an index entry on a write does not couple
            -- those columns on an unrelated SELECT.
            case constraint of
                IndexConstraint _ _ (IndexNonUnique ComputedIndex) -> False
                _ -> True
            ]
        candidates =
            [aliases | not (Set.null aliases)]
                ++ map Set.fromList (localSets ++ coupledForeignKeyColumnSets session catalog key)
        aliases = possibleRowidAliases session catalog relation
        inputs = relGeneratedInputs relation
        expand current
            | expanded == current = current
            | otherwise = expand expanded
            where
                next =
                    Set.unions
                        [ candidate
                        | candidate <- candidates
                        , not (Set.null (Set.intersection current candidate))
                        ]
                generatedSources
                    | Map.null inputs = Set.empty
                    | otherwise = foldMap (\col -> Map.findWithDefault Set.empty col inputs) current
                expanded = Set.unions [current, next, generatedSources]

{- | Stored values affected by an assignment. Unlike a read dependency,
this goes from inputs to generated columns, never across independent
values merely sharing a constraint. Keep the original SET list for
syntactic tests such as SQLite UPDATE OF triggers.
-}
storedWriteColumns :: SessionState -> Catalog -> RelationState -> [Ident] -> Set Ident
storedWriteColumns session catalog relation columns = expand initial
    where
        initial
            | null columns = Set.empty
            | otherwise =
                Set.union (Set.fromList columns) (columnsWithStorageFeature relation AutoUpdateOnRowChange)
        aliases = possibleRowidAliases session catalog relation
        expand current
            | next == current = current
            | otherwise = expand next
            where
                withAliases
                    | Set.disjoint aliases current = current
                    | otherwise = Set.union aliases current
                generated = Map.keysSet (Map.filter (not . Set.disjoint withAliases) (relGeneratedInputs relation))
                next = Set.union withAliases generated

{- | Unshadowed SQLite rowid names denote the same storage, with or without
generated columns. The catalog does not retain the declared type, so keep a
single-column primary key as a possible INTEGER alias. This is a dependency
group, not a rewrite of the SET names seen by UPDATE OF triggers.
-}
possibleRowidAliases :: SessionState -> Catalog -> RelationState -> Set Ident
possibleRowidAliases session catalog relation
    | Just SQLiteMain <- sessDefaultRelationSchema session =
        sqliteRowidNames relation `Set.union` Set.fromList [col | [col] <- primaryKeys catalog relation]
    | otherwise = Set.empty

{- | Updates of a known SQLite storage key can move a row even when its
other values and the row count are unchanged.
-}
sqlitePhysicalKeyColumns :: Catalog -> RelationState -> Set Ident
sqlitePhysicalKeyColumns catalog relation = case sqliteStorageRowLayout <$> relSqliteStorage relation of
    Just SqliteRowidTable -> sqliteRowidNames relation
    Just SqliteRowidAliasTable -> sqliteRowidNames relation `Set.union` keyColumns
    Just SqliteWithoutRowidTable -> keyColumns
    Nothing -> Set.empty
    where
        keyColumns = Set.fromList (concat (primaryKeys catalog relation))

primaryKeys :: Catalog -> RelationState -> [[Ident]]
primaryKeys catalog relation =
    [ keys
    | constraintKey <- Set.toList (relConstraints relation)
    , Just state <- [Map.lookup constraintKey (catalogConstraints catalog)]
    , PrimaryKeyConstraint _ (EqualityColumns keys) <- [constraintValue state]
    ]

-- Declared columns hide the corresponding implicit SQLite rowid names.
sqliteRowidNames :: RelationState -> Set Ident
sqliteRowidNames relation =
    Set.fromList (map Ident ["rowid", "_rowid_", "oid"]) `Set.difference` relColumns relation

coupledForeignKeyColumnSets :: SessionState -> Catalog -> RelationKey -> [[Ident]]
coupledForeignKeyColumnSets session catalog key =
    [ fkCols state foreignKey
    | (_, state, foreignKey) <- allForeignKeys catalog
    , key `elem` foreignKeyParentKeys session catalog (constraintStateTable state) foreignKey
    ]
    where
        fkCols state foreignKey
            | constraintStateTable state == key =
                foreignKeyChildColumns foreignKey ++ referencedParentColumns catalog key foreignKey
            | otherwise = referencedParentColumns catalog key foreignKey

-- | All local column names explicitly referenced by a 'Constraint'.
constraintColumnsOf :: Constraint -> [Ident]
constraintColumnsOf constraint =
    case constraint of
        PrimaryKeyConstraint _ columns -> keyMembers columns
        UniqueConstraint _ columns -> keyMembers columns
        ForeignKeyConstraint foreignKey -> foreignKeyChildColumns foreignKey
        CheckConstraint _ columns _ _ _ -> columns
        IndexConstraint _ columns _ -> columns
        UsingIndexConstraint {} -> []
        ColumnConflictConstraint _ column _ -> [column]
        NamedColumnConstraint _ column _ -> [column]
        OtherConstraint _ -> []

-- | Dependency edges for all indexes currently attached to @relation@.
relationIndexDeps :: Catalog -> RelationState -> Set StatementId
relationIndexDeps catalog relation =
    Set.unions
        [ indexOrigins index
        | key <- Set.toList (relIndexes relation)
        , Just index <- [Map.lookup key (catalogIndexes catalog)]
        ]

{- | A DuckDB column rename cannot change a declared child key or an
owning table's self-referenced parent key. Unrelated keys and columns
are not members of that constraint.
-}
duckDBHasOwnedForeignKeyColumn :: SessionState -> Catalog -> RelationKey -> Ident -> Bool
duckDBHasOwnedForeignKeyColumn session catalog key column
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , Just owner <- lookupRelation catalog key
    , Just _ <- relDefinition owner
    , relKind owner == TableRelation
    , hasDeclaredColumn owner column =
        any usesColumn (relConstraints owner)
    | otherwise = False
    where
        self = BoundParent (NameRef (relationKeyName key) (relationKeyTemp key))
        usesColumn constraintKey
            | Just (state, fk) <- lookupForeignKey catalog constraintKey
            , constraintStateTable state == key
            , Just _ <- constraintDefinition state =
                column `elem` foreignKeyChildColumns fk
                    || (foreignKeyParentBinding fk == self && column `elem` referencedParentColumns catalog key fk)
            | otherwise = False

-- PostgreSQL concurrent refresh needs a unique column-only index over all rows.
-- This proves absence only: PostgreSQL can simplify an expression key into a column.
missingConcurrentRefreshIndex :: Catalog -> RelationState -> Bool
missingConcurrentRefreshIndex catalog relation
    | relViewIndexInventoryKnown relation
    , Just origin <- relDefinition relation
    , maybe True (< origin) (catalogOpaqueDdlHorizon catalog) =
        not $
            any
                indexStateUnique
                [ index
                | key <- Set.toList (relIndexes relation)
                , Just index <- [Map.lookup key (catalogIndexes catalog)]
                ]
    | otherwise = False

-- | Sequences explicitly owned by a PostgreSQL relation (@OWNED BY@).
ownedSequencesForRelation :: RelationKey -> Catalog -> [(SequenceKey, SequenceState)]
ownedSequencesForRelation key catalog =
    [ entry
    | entry@(_, state) <- Map.toList (catalogSequences catalog)
    , fmap fst (sequenceStateOwner state) == Just key
    ]

-- | Sequences explicitly owned by a PostgreSQL relation column (@OWNED BY@).
ownedSequencesForColumn :: RelationKey -> Ident -> Catalog -> [(SequenceKey, SequenceState)]
ownedSequencesForColumn key column catalog =
    [ entry
    | entry@(_, state) <- Map.toList (catalogSequences catalog)
    , sequenceStateOwner state == Just (key, column)
    ]

-- The index must still be linked to this physical table generation.
relationOwnedIndexes :: Catalog -> RelationKey -> RelationState -> [(IndexKey, IndexState)]
relationOwnedIndexes catalog key relation =
    [ (indexKey, index)
    | indexKey <- Set.toList (relIndexes relation)
    , Just index <- [Map.lookup indexKey (catalogIndexes catalog)]
    , indexStateTable index == Just key
    ]

knownIndex :: IndexState -> Bool
knownIndex index
    | Just _ <- indexDefinition index = indexStateShape index /= OpaqueIndex
    | otherwise = False

{- | Replacement of a DuckDB table's catalog entry can be blocked by
a live standalone index on that table. Declaration keys and detached
indexes are not evidence of this catalog dependency.
-}
duckDBHasBoundStandaloneIndex :: SessionState -> Catalog -> RelationKey -> Bool
duckDBHasBoundStandaloneIndex session catalog key
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , Just owner <- lookupRelation catalog key
    , Just _ <- relDefinition owner
    , relKind owner == TableRelation =
        any (knownIndex . snd) (relationOwnedIndexes catalog key owner)
    | otherwise = False

{- | Some DuckDB schema changes need an earlier index release even
when the index was on a different column. The engine decides whether
the release fully detached the index.
-}
duckDBIndexReleaseDeps :: SessionState -> RelationState -> Set StatementId
duckDBIndexReleaseDeps session relation
    | Just DuckDBMain <- sessDefaultRelationSchema session =
        relDroppedCheckingIndexes relation `Set.union` relDroppedOtherIndexes relation
    | otherwise = Set.empty

{- | TEMP can keep detached indexes of this generation across commit.
A persistent table needs a drop in the current transaction, not one
committed before it opened.
-}
duckDBRetainedIndexDrops :: Eval -> RelationKey -> RelationState -> Set StatementId
duckDBRetainedIndexDrops eval key relation
    | relationKeyTemp key = drops
    | evalTransactionActive eval
    , Just opener <- evalTransactionBoundary eval =
        Set.dropWhileAntitone (<= opener) drops
    | otherwise = Set.empty
    where
        drops = duckDBIndexReleaseDeps (evalSession eval) relation

{- | A DuckDB alteration can be blocked by any remaining foreign-key child,
even when the altered parent column is not a referenced key member. Reuse
the releases already recorded when a snapshot can retain the old child.
-}
duckDBForeignKeyReleaseDeps :: SessionState -> RelationState -> Set StatementId
duckDBForeignKeyReleaseDeps session relation
    | Just DuckDBMain <- sessDefaultRelationSchema session =
        detachedKeyDeps relation (const True)
    | otherwise = Set.empty

{- | DDL can drop live owner tables only for a proven binding to this
sequence generation, not a conservative spelling-based read candidate.
-}
duckDBSequenceDefaultOwners ::
    SessionState -> Catalog -> SequenceKey -> StatementId -> [RelationKey]
duckDBSequenceDefaultOwners = duckDBSequenceDefaultOwnersBy relBoundDefaultSequences

-- A possibly surviving default is evidence for retaining an attempted
-- mutation, not proof that DuckDB rejects it.
duckDBPossibleSequenceDefaultOwners ::
    SessionState -> Catalog -> SequenceKey -> StatementId -> [RelationKey]
duckDBPossibleSequenceDefaultOwners = duckDBSequenceDefaultOwnersBy relPossibleDefaultSequences

duckDBSequenceDefaultOwnersBy ::
    (RelationState -> Map.Map Ident (Set DefaultSequenceBinding)) ->
    SessionState ->
    Catalog ->
    SequenceKey ->
    StatementId ->
    [RelationKey]
duckDBSequenceDefaultOwnersBy bindings session catalog key generation
    | sessDefaultRelationSchema session == Just DuckDBMain =
        [ owner
        | (owner, rel) <- Map.toList (catalogRelations catalog)
        , any (any ownsGeneration) (bindings rel)
        ]
    | otherwise = []
    where
        ownsGeneration (BoundSequenceSlot _ boundKey boundGeneration) = boundKey == key && boundGeneration == generation
        ownsGeneration _ = False

{- | Only a live external child with a fixed parent binding proves an
obstructed DuckDB catalog replacement. Do not re-resolve a spelling
under the current search path or treat a self-reference as an external edge.
-}
duckDBHasBoundForeignKeyChild :: SessionState -> Catalog -> RelationKey -> Bool
duckDBHasBoundForeignKeyChild session catalog = not . null . duckDBBoundForeignKeyChildren session catalog

-- | External child tables with a proven live DuckDB foreign key to this generation.
duckDBBoundForeignKeyChildren :: SessionState -> Catalog -> RelationKey -> [RelationKey]
duckDBBoundForeignKeyChildren session catalog parent
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , Just relation <- lookupRelation catalog parent
    , Just _ <- relDefinition relation
    , relKind relation == TableRelation =
        [constraintStateTable state | entry@(_, state, _) <- allForeignKeys catalog, bindsParent entry]
    | otherwise = []
    where
        target = BoundParent (NameRef (relationKeyName parent) (relationKeyTemp parent))
        bindsParent (constraintKey, state, fk)
            | foreignKeyParentBinding fk == target
            , Just _ <- constraintDefinition state
            , let child = constraintStateTable state
            , child /= parent
            , Just owner <- lookupRelation catalog child
            , Just _ <- relDefinition owner
            , relKind owner == TableRelation =
                Set.member constraintKey (relConstraints owner)
            | otherwise = False

{- | DuckDB can replace a row when an UPDATE writes an index input. Look at
the indexes at the write, not at a later reader. A relevant DROP can be
what made an UPDATE in-place. A dropped index can still cause a row
move on TEMP, or on a persistent table before that DROP commits.
-}
duckDBUpdateOrderImpact ::
    Eval ->
    RelationKey ->
    RelationState ->
    WriteKind ->
    [Ident] ->
    DmlOutput ->
    (Set StatementId, Bool)
duckDBUpdateOrderImpact eval key relation kind columns output
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , not (null writes) =
        ( releases `Set.union` releaseBoundaries
        , isUpdate && (any affected liveInputs || retainedIndex || typeReinsertsRows)
        )
    | otherwise = (Set.empty, False)
    where
        session = evalSession eval
        catalog = evalCatalog eval
        writes = case kind of
            UpdateWrite _ -> [columns]
            MergeWrite arms -> [cs | MergeSets cs <- arms]
            _ -> []
        constraints =
            [ constraintValue st
            | keyConstraint <- Set.toList (relConstraints relation)
            , Just st <- [Map.lookup keyConstraint (catalogConstraints catalog)]
            ]
        -- DuckDB projects the other fields of every multi-column CHECK
        -- as self-assignments before deciding whether this UPDATE moves rows.
        checkedInputs =
            Set.unions
                [ group
                | CheckConstraint _ cs _ _ _ <- constraints
                , let group = Set.fromList cs
                , Set.size group > 1
                ]
        -- RETURNING adds every column to the bound statement, even when
        -- its expression is a literal. An empty set matches any index input.
        boundWrites _ | output == DmlReturning = Set.empty
        boundWrites [] = Set.empty
        boundWrites cs =
            storedWriteColumns session catalog relation (Set.toList (Set.fromList cs `Set.union` checkedInputs))
        changed = map boundWrites writes
        affected inputs =
            any (\cs -> Set.null cs || maybe True (not . Set.disjoint cs) inputs) changed
        isUpdate = case kind of
            UpdateWrite _ -> True
            _ -> False
        releases =
            Set.intersection
                (duckDBIndexReleaseDeps session relation)
                ( Map.foldMapWithKey
                    (\inputs ids -> if affected inputs then ids else Set.empty)
                    (relDetachedColumnDeps relation)
                )
        retainedIndex = not (Set.disjoint releases (duckDBRetainedIndexDrops eval key relation))
        releaseBoundaries
            | relationKeyTemp key = Set.empty
            | retainedIndex
            , Just opener <- evalTransactionBoundary eval =
                Set.singleton opener
            | Just latest <- latestRelevantBlock =
                closeAtOrBefore latest
            | otherwise = Set.empty
        -- An earlier BEGIN can already be required by another input to the
        -- slice. Select the relevant close; the previous-close chain keeps
        -- earlier controls, not the bodies of those transactions.
        closedTransactions = evalDuckDBClosedTransactions eval
        latestRelevantBlock =
            max
                (foldr (max . precedingBlock) Nothing releases)
                (foldr (max . restoredBlock) Nothing liveIndexes)
        precedingBlock release = fst <$> Map.lookupLT release closedTransactions
        -- A rollback that restored a live index is already needed for that
        -- definition. Keep the preceding closes before replaying its opener.
        restoredBlock index
            | affected (standaloneInputs index)
            , Just rollback <- indexRestoredBy index
            , Just (opener, close) <- Map.lookupLT rollback closedTransactions
            , close == rollback =
                Just opener
            | otherwise = Nothing
        closeAtOrBefore begin =
            foldMap (Set.singleton . snd) (Map.lookupLE begin closedTransactions)
        typeReinsertsRows = not (Set.null reinserted) && affected (Just reinserted)
        reinserted = columnsWithStorageFeature relation ReinsertOnColumnUpdate
        liveInputs = mapMaybe constraintInputs constraints ++ map standaloneInputs liveIndexes
        liveIndexes =
            [ index
            | indexKey <- Set.toList (relIndexes relation)
            , Just index <- [Map.lookup indexKey (catalogIndexes catalog)]
            ]
        standaloneInputs index = indexInputs (indexStateShape index) (indexStateColumns index)
        constraintInputs = \case
            PrimaryKeyConstraint _ cs -> Just (knownInputs (keyMembers cs))
            UniqueConstraint _ cs -> Just (knownInputs (keyMembers cs))
            ForeignKeyConstraint foreignKey -> Just (knownInputs (foreignKeyChildColumns foreignKey))
            IndexConstraint _ cs IndexUnique -> Just (knownInputs cs)
            IndexConstraint _ cs (IndexNonUnique shape) -> Just (indexInputs shape cs)
            _ -> Nothing
        indexInputs OpaqueIndex _ = Nothing
        indexInputs _ cs = knownInputs cs
        knownInputs [] = Nothing
        knownInputs cs = Just (Set.fromList cs)

-- | Definition, restoration and mutation edges for one type, excluding referenced objects.
typeStateDeps :: TypeState -> Set StatementId
typeStateDeps st =
    Set.fromList (catMaybes [typeStateDef st, typeStateRestoredBy st])
        `Set.union` typeStateMutations st

domainStateDeps :: DomainState -> Set StatementId
domainStateDeps st =
    Set.fromList (catMaybes [domainStateDef st, domainStateRestoredBy st])
        `Set.union` domainStateMutations st

statsStateDeps :: StatisticsState -> Set StatementId
statsStateDeps st =
    Set.fromList (catMaybes [statsStateDef st, statsStateRestoredBy st])
        `Set.union` statsStateMutations st

data TypeNode = CatalogType !Name | CatalogDomain !Name
    deriving (Eq, Ord)

{- | Walk all roots against this catalog snapshot. A shared ancestor contributes
the same statement IDs on every path, so expand each tagged name only once.
-}
typeDomainDeps :: SessionState -> Catalog -> Set Name -> Set Name -> Set StatementId
typeDomainDeps session catalog types domains = foldTypeDomains session catalog types domains (const id)

-- | Names reachable from a stored candidate, for guarding a matching DROP.
typeDomainNames :: SessionState -> Catalog -> Set Name -> Set Name -> Set Name
typeDomainNames session catalog types domains = foldTypeDomains session catalog types domains (\node _ -> Set.singleton (nodeName node))
    where
        nodeName (CatalogType name) = name
        nodeName (CatalogDomain name) = name

foldTypeDomains ::
    (Ord a) =>
    SessionState -> Catalog -> Set Name -> Set Name -> (TypeNode -> Set StatementId -> Set a) -> Set a
foldTypeDomains session catalog types domains emit = go Set.empty Set.empty (nodes types domains)
    where
        nodes ts ds = map CatalogType (Set.toList ts) ++ map CatalogDomain (Set.toList ds)

        go _ deps [] = deps
        go seen !deps (node : pending)
            | Set.member node seen = go seen deps pending
            | otherwise =
                let seen' = Set.insert node seen
                 in case lookupNode node of
                        Nothing -> go seen' deps pending
                        Just (direct, children) -> go seen' (Set.union deps (emit node direct)) (children ++ pending)

        lookupNode (CatalogType name) = case Map.lookup name (catalogTypes catalog) of
            Just st -> Just (typeStateDeps st, nodes (typeStateDepTypes st) (typeStateDepDomains st))
            Nothing -> do
                -- A row type reads the live shape and nested column
                -- types, not the owner's rows or indexes.
                key <- postgresRowOwner session catalog name
                relation <- lookupRelation catalog key
                pure
                    (relationDefinitionDeps catalog key, uncurry nodes (relationTypeNames session catalog relation))
        lookupNode (CatalogDomain name) = do
            st <- Map.lookup name (catalogDomains catalog)
            pure (domainStateDeps st, nodes (domainStateDepTypes st) (domainStateDepDomains st))

typeStateAllDeps :: SessionState -> Catalog -> Name -> Set StatementId
typeStateAllDeps session catalog name = typeDomainDeps session catalog (Set.singleton name) Set.empty

domainStateAllDeps :: SessionState -> Catalog -> Name -> Set StatementId
domainStateAllDeps session catalog name = typeDomainDeps session catalog Set.empty (Set.singleton name)

relationStatisticsDeps :: Catalog -> RelationState -> Set StatementId
relationStatisticsDeps catalog relation =
    Set.unions
        [ statsStateDeps st
        | name <- Set.toList (relStatistics relation)
        , Just st <- [Map.lookup name (catalogStatistics catalog)]
        ]

relationTypeDomainDeps :: SessionState -> Catalog -> RelationState -> Set StatementId
relationTypeDomainDeps session catalog relation =
    uncurry (typeDomainDeps session catalog) (relationTypeNames session catalog relation)

-- | PostgreSQL binds these candidate names on definition, unlike DuckDB.
postgresBoundTypeCandidates :: SessionState -> Catalog -> RelationState -> (Set Name, Set Name)
postgresBoundTypeCandidates session catalog relation
    | sessDefaultRelationSchema session == Just PostgreSQLPublic =
        let (domains, types) = Set.partition (`Map.member` catalogDomains catalog) (relPossibleTypes relation)
         in (types, domains)
    | otherwise = (Set.empty, Set.empty)

relationTypeNames :: SessionState -> Catalog -> RelationState -> (Set Name, Set Name)
relationTypeNames session catalog relation = (typeNames, domainNames)
    where
        (possibleTypes, possibleDomains) = postgresBoundTypeCandidates session catalog relation
        typeNames =
            Set.unions [relTableTypes relation, Set.unions (Map.elems (relColumnTypes relation)), possibleTypes]
        domainNames =
            Set.unions
                [relTableDomains relation, Set.unions (Map.elems (relColumnDomains relation)), possibleDomains]

-- | Keep both the triggers attached at this write and earlier detachments.
relationTriggerDeps :: Catalog -> RelationState -> Set StatementId
relationTriggerDeps catalog relation =
    maybe Set.empty Set.singleton (relLastTriggerDrop relation)
        `Set.union` Set.unions
            [ triggerStateDeps trigger
            | key <- Set.toList (relTriggers relation)
            , Just trigger <- [Map.lookup key (catalogTriggers catalog)]
            ]

triggerStateDeps :: TriggerState -> Set StatementId
triggerStateDeps trigger =
    triggerRewrites trigger
        `Set.union` triggerOrigins trigger

{- | Resolve again after schema changes. A visible alias alone cannot
displace OLD/NEW when its source lacks the requested column.
-}
sqliteTriggerColumnTarget ::
    SessionState -> Catalog -> TriggerState -> TriggerColumnRef -> Maybe RelationKey
sqliteTriggerColumnTarget session catalog trigger (TriggerColumnRef column source)
    | Just ref <- source
    , [key] <- resolveRelationKeys session catalog ref
    , Just relation <- lookupRelation catalog key
    , relDefinition relation > catalogOpaqueDdlHorizon catalog
    , not (relSqliteUnverifiedAlter relation)
    , Just columns <- sqliteDeclaredColumns relation
    , Set.member column columns =
        Just key
    | otherwise = triggerStateTable trigger

{- | Sources that SQLite validates when altering a table. A DML target
list is not a read, and a star names no particular source column.
-}
sqliteTriggerValidationSources ::
    SessionState -> Catalog -> TriggerState -> Map.Map RelationKey (Set Ident)
sqliteTriggerValidationSources session catalog trigger =
    validationSourceColumns
        (resolveRelationKeys session catalog)
        (triggerStateWhenReads trigger ++ bodyReads (triggerStateBody trigger))
    where
        bodyReads (TriggerInline effects) = [fact | TriggerRead fact <- effects]
        bodyReads _ = []

-- | An otherwise idle trigger can reject a column drop on another table.
sqliteTriggerColumnValidationDeps ::
    SessionState -> Catalog -> RelationKey -> Set Ident -> Set StatementId
sqliteTriggerColumnValidationDeps session catalog target columns
    | sessDefaultRelationSchema session /= Just SQLiteMain || Set.null columns = Set.empty
    | otherwise = foldMap validationDeps (catalogTriggers catalog)
    where
        validationDeps trigger =
            let direct = Map.findWithDefault Set.empty target (sqliteTriggerValidationSources session catalog trigger)
                -- The declaration that masks an owner column can have
                -- been added after CREATE TRIGGER.
                alternatives =
                    [ relationDefinitionDeps catalog key
                    | triggerStateTable trigger == Just target
                    , Just refs <- [triggerStateOwnerColumnRefs trigger]
                    , TriggerColumnRef column (Just source) <- Set.toList refs
                    , Set.member column columns
                    , key <- resolveRelationKeys session catalog source
                    ]
             in if Set.disjoint columns direct && null alternatives
                    then Set.empty
                    else Set.unions (triggerStateDeps trigger : alternatives)

-- | Partition and inheritance children of a parent relation.
childrenOf :: SessionState -> Catalog -> RelationKey -> [RelationKey]
childrenOf session catalog key =
    childrenWith
        session
        catalog
        key
        (\relation -> relPartitionParents relation `Set.union` relInheritParents relation)

-- | Partition children only (@PARTITION OF@, @ATTACH PARTITION@).
partitionChildrenOf :: SessionState -> Catalog -> RelationKey -> [RelationKey]
partitionChildrenOf session catalog key =
    childrenWith session catalog key relPartitionParents

childrenWith ::
    SessionState -> Catalog -> RelationKey -> (RelationState -> Set.Set NameRef) -> [RelationKey]
childrenWith session catalog key parents
    | Set.null (catalogChildRelations catalog) = []
    | otherwise =
        [ childKey
        | childKey <- Set.toList (catalogChildRelations catalog)
        , childKey /= key
        , Just relation <- [Map.lookup childKey (catalogRelations catalog)]
        , not (Set.null (parents relation))
        , key
            `elem` concatMap
                (resolveRelationKeys session catalog)
                (Set.toList (parents relation))
        ]

-- | Follow a relation graph without revisiting shared descendants.
reachableRelations :: (RelationKey -> [RelationKey]) -> [RelationKey] -> Set RelationKey
reachableRelations next = visit Set.empty
    where
        visit seen [] = seen
        visit seen (key : rest)
            | Set.member key seen = visit seen rest
            | otherwise = visit (Set.insert key seen) (next key ++ rest)

-- | Follow the catalog bindings of selected parent links, including the root.
relationAndAncestors ::
    SessionState -> Catalog -> (RelationState -> Set NameRef) -> RelationKey -> Set RelationKey
relationAndAncestors session catalog links key = reachableRelations parents [key]
    where
        parents owner =
            maybe [] (foldMap (resolveRelationKeys session catalog) . links) (lookupRelation catalog owner)

-- | PostgreSQL stores the definition of both ordinary and materialized views.
viewSourcesBound :: SessionState -> RelationKind -> Bool
viewSourcesBound session kind =
    sessViewSourceBinding session == BindViewRelations
        && kind `elem` [ViewRelation, MaterializedViewRelation]

{- | Stored references of bound views are canonical relation keys, not names
to look up again under the querying statement's search path.
-}
storedViewSourceKeys ::
    SessionState -> Catalog -> RelationKey -> RelationState -> NameRef -> [RelationKey]
storedViewSourceKeys = storedViewSourceKeysIn Nothing

storedViewSourceKeysIn ::
    Maybe RelationKey ->
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationState ->
    NameRef ->
    [RelationKey]
storedViewSourceKeysIn enclosing session catalog viewKey relation ref@(NameRef name temporary)
    | viewSourcesBound session (relKind relation) = [RelationKey temporary name]
    | otherwise = resolveViewSourceKeysIn enclosing viewKey session catalog ref

viewSourceRequirements ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationState ->
    Maybe (Set Ident) ->
    Map.Map RelationKey (Maybe (Set Ident))
viewSourceRequirements = viewSourceRequirementsIn Nothing

{- | SQLite validates the complete definition of each stored source
view, not just the outputs consumed by its caller. Follow only views
resolved in the supplied catalog. A source without a written column
(e.g. COUNT(*)) is still a link, not evidence of a specific column.
-}
viewValidationRequirements ::
    SessionState -> Catalog -> [RelationKey] -> (Map.Map RelationKey (Set Ident), Set StatementId)
viewValidationRequirements session catalog roots =
    (Map.unionsWith Set.union (map sources reachable), foldMap removedSources reachable)
    where
        reachable = Set.toList (reachableRelations (Map.keys . sources) roots)
        sources key
            | Just view <- lookupRelation catalog key
            , relKind view == ViewRelation =
                validationSourceColumns (storedViewSourceKeys session catalog key view) (relSourceReads view)
            | otherwise = Map.empty
        -- A same-named replacement can itself disappear from a slice.
        -- Consume the exact source releases observed by this live view,
        -- not a generic schema write or the latest owner of that name.
        removedSources key =
            maybe Set.empty relViewSourceReleases (lookupRelation catalog key)

{- | A stored reader may still be present after one of its view sources
was released. Keep it and its live bindings when this column drop needs
that release; SQLite validates the reader even if nothing ever runs it.
-}
sqliteValidationDepsAfterReleases :: SessionState -> Catalog -> Set StatementId -> Set StatementId
sqliteValidationDepsAfterReleases session catalog releases
    | sessDefaultRelationSchema session /= Just SQLiteMain || Set.null releases = Set.empty
    | otherwise =
        Set.unions
            ( [ definitionDeps (Set.insert key (Map.keysSet sources))
              | (key, view) <- Map.toList (catalogRelations catalog)
              , relKind view == ViewRelation
              , let (sources, prior) = viewValidationRequirements session catalog [key]
              , not (Set.disjoint releases prior)
              ]
                ++ [ triggerStateDeps trigger
                        `Set.union` definitionDeps (Map.keysSet direct `Set.union` Map.keysSet sources)
                   | trigger <- Map.elems (catalogTriggers catalog)
                   , let direct = sqliteTriggerValidationSources session catalog trigger
                         (sources, prior) = viewValidationRequirements session catalog (Map.keys direct)
                   , not (Set.disjoint releases (triggerViewSourceReleases trigger `Set.union` prior))
                   ]
            )
    where
        definitionDeps = foldMap (relationDefinitionDeps catalog)

{- | SQLite reparses stored views in the altered table's database and
in TEMP. A live reader with a definitively released source prevents a
column drop even when the altered table does not feed the reader.
-}
sqliteDropColumnDanglingViewDeps ::
    ScanState -> StatementId -> SessionState -> Catalog -> RelationKey -> Set StatementId
sqliteDropColumnDanglingViewDeps scan sid session catalog target
    | sessDefaultRelationSchema session == Just SQLiteMain
    , knownSqliteSlot target
    , -- Trigger validation can report a competing error. This view-only
      -- proof does not claim to model that ordering.
      Map.null (catalogTriggers catalog)
    , any dangling readers =
        let (sources, releases) = viewValidationRequirements session catalog (map fst readers)
         in Set.union
                releases
                (foldMap (relationDefinitionDeps catalog) (target : map fst readers ++ Map.keys sources))
    | otherwise = Set.empty
    where
        readers =
            [ (key, view)
            | (key, view) <- Map.toList (catalogRelations catalog)
            , relKind view == ViewRelation
            , knownSqliteSlot key
            , relationKeyTemp key || not (relationKeyTemp target)
            ]
        -- Even if the most recent release proves failure, another live
        -- view can be the first error. Keep its real bindings as well.
        dangling (key, view) =
            not (Set.null (relViewSourceReleases view))
                && any
                    (missingSource view)
                    (Map.keys (validationSourceColumns (resolveExact key view) (relSourceReads view)))
        knownSqliteSlot key = relationKeyTemp key || sqliteExplicitSlot (relationKeyName key)
        -- A permanent main view cannot fall through to TEMP; a bare
        -- reference in a TEMP view can change databases when dropped.
        resolveExact key view ref
            | not (relationKeyTemp key) || nameRefTemp ref || sqliteExplicitSlot (nameRefName ref)
            , [source] <- storedViewSourceKeys session catalog key view ref
            , knownSqliteSlot source =
                [source]
            | otherwise = []
        missingSource view source
            | Just event <- releasedRelationName catalog source
            , let release = nameEventStatement event
            , release < sid
            , Set.member release (relViewSourceReleases view) =
                releaseSurvivesCatalogChanges False scan release
            | otherwise = False

-- Keep the source key even when the read names no specific column.
validationSourceColumns ::
    (NameRef -> [RelationKey]) -> [ReadFact] -> Map.Map RelationKey (Set Ident)
validationSourceColumns resolve facts =
    Map.fromListWith
        Set.union
        [ (source, Set.fromList (readColumns fact))
        | fact <- facts
        , source <- resolve (readSource fact)
        ]

{- | Record the old bindings that a view removal or replacement may have
released. A whole relation is released only when the new definition no
longer names it, including views that read rows but not columns.
-}
recordViewBindingReleases ::
    StatementId ->
    Map.Map RelationKey (Maybe (Set Ident)) ->
    Map.Map RelationKey (Maybe (Set Ident)) ->
    Catalog ->
    Catalog
recordViewBindingReleases sid previous current catalog =
    Map.foldlWithKey' remember catalog previous
    where
        remember cat owner old = modifyRelation owner (detach (Map.lookup owner current) old) cat
        detach Nothing old relation =
            (recordDetachedColumnDeps sid old relation)
                { relDetachedDependents = Set.insert sid (relDetachedDependents relation)
                }
        detach (Just new) old relation =
            let
                -- Only subtract column bindings known to survive.
                released = case (old, new) of
                    (Just before, Just after) -> Just (Set.difference before after)
                    _ -> old
             in
                recordDetachedColumnDeps sid released relation

viewSourceRequirementsIn ::
    Maybe RelationKey ->
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationState ->
    Maybe (Set Ident) ->
    Map.Map RelationKey (Maybe (Set Ident))
viewSourceRequirementsIn enclosing session catalog viewKey relation requestedCols
    -- COUNT(*) does not expand the input row like SELECT *. This proof
    -- does not require output names, even for an unnamed count.
    | relViewCountsRows relation = fromLineage []
    | null (relColumnLineage relation) = conservative
    | otherwise = maybe conservative (fromLineage . concat) (traverse lookupSources cols)
    where
        resolve = storedViewSourceKeysIn enclosing session catalog viewKey relation
        -- Even a constant projection or a COUNT needs the rows of
        -- the current source, not the relation at CREATE VIEW time.
        sources
            | Just DuckDBMain <- sessDefaultRelationSchema session =
                Set.fromList (concatMap (resolve . readSource) (relSourceReads relation))
            | viewSourcesBound session (relKind relation) = relSources relation
            | otherwise =
                relSources relation
                    `Set.union` Set.fromList
                        [ sourceKey
                        | reference <- Set.toList (relUnresolvedSources relation)
                        , sourceKey <- resolve reference
                        , Map.member sourceKey (catalogRelations catalog)
                        ]
        conservative =
            addViewColumns catalog resolve wholeReads (relFieldCandidates relation)
        wholeReads =
            Map.union
                ( Map.fromListWith
                    combineViewReq
                    [ (sourceKey, colsOf readFact)
                    | readFact <- relSourceReads relation
                    , sourceKey <- resolve (readSource readFact)
                    ]
                )
                (Map.fromSet (const Nothing) sources)
        colsOf readFact
            | null (readColumns readFact) = Nothing
            | otherwise = Just (Set.fromList (readColumns readFact))
        fromLineage columns =
            addViewColumns
                catalog
                resolve
                (Map.fromSet (const (Just Set.empty)) sources)
                (columns ++ relConditionColumns relation)
        lineageMap = Map.fromList [(lineageColumn l, l) | l <- relColumnLineage relation]
        cols = maybe (map lineageColumn (relColumnLineage relation)) Set.toList requestedCols
        lookupSources col = case Map.lookup col lineageMap of
            Just lineage -> lineageSources lineage
            -- Bare SQLite booleans are possible reads, not missing
            -- outputs that should widen an otherwise precise view.
            Nothing
                | Just SQLiteMain <- sessDefaultRelationSchema session
                , col `elem` [Ident "true", Ident "false"] ->
                    Just []
            Nothing -> Nothing

combineViewReq :: Maybe (Set Ident) -> Maybe (Set Ident) -> Maybe (Set Ident)
combineViewReq (Just a) (Just b) = Just (a `Set.union` b)
combineViewReq _ _ = Nothing

fieldReadDeps :: SessionState -> Catalog -> SourceColumn -> Set StatementId
fieldReadDeps session catalog field =
    Set.unions
        [ relationReadDeps session catalog key ReadData [sourceColumnName field] False
        | key <- resolveRelationKeys session catalog (sourceColumnRelation field)
        , sourceColumnAvailable catalog key field
        ]

-- A possible STRUCT name must not widen a fully known view to all
-- columns just because the qualifier is absent from that view.
sourceColumnAvailable :: Catalog -> RelationKey -> SourceColumn -> Bool
sourceColumnAvailable catalog key (FieldCandidate _ column)
    | Just rel <- lookupRelation catalog key
    , not (relOpaqueLike rel)
    , hasDeclaredColumns rel =
        hasDeclaredColumn rel column
sourceColumnAvailable _ _ _ = True

addViewColumns ::
    Catalog ->
    (NameRef -> [RelationKey]) ->
    Map.Map RelationKey (Maybe (Set Ident)) ->
    [SourceColumn] ->
    Map.Map RelationKey (Maybe (Set Ident))
addViewColumns catalog resolve = foldl' addSourceCol
    where
        addSourceCol m sc =
            let keys =
                    filter
                        (\k -> sourceColumnAvailable catalog k sc)
                        (resolve (sourceColumnRelation sc))
                col = sourceColumnName sc
             in foldl' (\acc k -> Map.insertWith combineViewReq k (Just (Set.singleton col)) acc) m keys

-- | Transitive dependency edges for reading @key@ (including views and child partitions unless @only@).
relationReadDeps ::
    SessionState -> Catalog -> RelationKey -> ReadMode -> [Ident] -> Bool -> Set StatementId
relationReadDeps = relationReadDepsIn Nothing

-- Pass the enclosing view separately from the recursion guard. Its
-- schema can affect a nested cast even while the view is being created.
relationReadDepsIn ::
    Maybe RelationKey ->
    SessionState ->
    Catalog ->
    RelationKey ->
    ReadMode ->
    [Ident] ->
    Bool ->
    Set StatementId
relationReadDepsIn parent session catalog key mode columns only =
    go parent Set.empty key mode initialCols
    where
        initialCols
            | null columns = Nothing
            | otherwise = Just (Set.fromList columns)
        go enclosing seen current requestedMode currentCols
            | Set.member current seen = Set.empty
            | Just relation <- lookupRelation catalog current =
                let seen' = Set.insert current seen
                    currentMode = readModeForBoundStorage relation requestedMode
                    statsDeps =
                        if currentMode == ReadSchema
                            then Set.empty
                            else relationStatisticsDeps catalog relation
                    generatedTypes
                        | Map.null (relGeneratedInputs relation) = Set.empty
                        | otherwise = expressionTypeDeps session catalog enclosing relation
                    base =
                        generatedTypes
                            `Set.union` relationDefinitionDeps catalog current
                            `Set.union` relationIndexDeps catalog relation
                            `Set.union` statsDeps
                            `Set.union` relationTypeDomainDeps session catalog relation
                    dataDeps = readModeDataDeps session catalog current relation currentMode currentCols
                    sourceDeps =
                        viewTypeDeps session catalog enclosing current (relViewTypeNames relation)
                            `Set.union` nestedNameDeps enclosing current relation
                            `Set.union` viewReadDeps enclosing seen' current relation currentMode currentCols
                    backingDeps = case relSqliteVirtualModule relation of
                        Just (SqliteVirtualBacking ref)
                            | currentMode /= ReadSchema ->
                                Set.unions
                                    ( backingAttachment ref
                                        : [ Set.unions
                                                [ relationTargetDeps session catalog target ref
                                                , maybe Set.empty Set.singleton (vacantRelationRelease catalog target)
                                                , go Nothing seen' target ReadData Nothing
                                                ]
                                          | target <- resolveRelationKeys session catalog ref
                                          ]
                                    )
                        _ -> Set.empty
                    childDeps = childReadDeps seen' current currentMode currentCols
                 in Set.unions [base, dataDeps, sourceDeps, childDeps, backingDeps]
            | otherwise = Set.empty
        backingAttachment (NameRef (Name [schema, _]) False) = schemaAttachmentDeps session schema
        backingAttachment _ = Set.empty
        -- A rename or drop in the outer view's schema can expose a
        -- fallback even though a direct read of the temp view is unchanged.
        nestedNameDeps enclosing current relation
            | Just DuckDBMain <- sessDefaultRelationSchema session
            , relationKeyTemp current
            , Just _ <- enclosing
            , relKind relation == ViewRelation =
                let resolve = resolveViewSourceKeysIn enclosing current session
                 in Set.unions
                        [ relationNameDeps resolve catalog source ref
                        | fact <- relSourceReads relation
                        , let ref = readSource fact
                        , source <- resolve catalog ref
                        ]
            | otherwise = Set.empty
        -- PostgreSQL schema binding does not evaluate an ordinary view.
        viewReadDeps enclosing seen' viewKey relation currentMode currentCols
            | relKind relation /= ViewRelation = Set.empty
            | otherwise =
                Set.unions
                    [ go scope seen' sourceKey (sourceMode sourceKey) neededCols
                    | (sourceKey, neededCols) <-
                        Map.toList (viewSourceRequirementsIn enclosing session catalog viewKey relation viewCols)
                    , Map.member sourceKey (catalogRelations catalog)
                    ]
            where
                scope = viewScope enclosing viewKey
                sourceMode sourceKey
                    | currentMode == ReadSchema && viewSourcesBound session (relKind relation) = ReadSchema
                    | currentMode == ReadPositionalInput = ReadPositionalInput
                    | currentMode == ReadScanOrder = ReadScanOrder
                    | currentMode == ReadData
                    , maybe True (Set.member sourceKey) orderedSources =
                        ReadScanOrder
                    | currentMode `elem` [ReadRowCount, ReadRowExistence]
                    , maybe False (Set.member sourceKey) orderedSources =
                        ReadScanOrder
                    | otherwise = ReadData
                -- Keep a view's internal order demand on the sources
                -- marked by its own row consumers. A different source
                -- can be read by a scalar or membership subquery.
                -- If a marked binding cannot be attributed, fall back
                -- to the existing all-source order dependency.
                orderedSources =
                    Set.fromList . concat
                        <$> traverse
                            resolveOrderedSource
                            (filter observesStoredOrder (relSourceReads relation))
                -- With no requested output, a predicate can still
                -- choose different rows, or eager evaluation can fail.
                observesStoredOrder fact = case currentMode of
                    ReadData -> scanOrderReadCandidate (readMode fact)
                    ReadRowCount -> observedWithoutProjection
                    ReadRowExistence -> observedWithoutProjection
                    _ -> False
                    where
                        observedWithoutProjection = case readMode fact of
                            ReadScanOrderForEvaluation -> True
                            ReadScanOrderForPredicate -> True
                            ReadScanOrderIfPredicateWitnesses _ -> True
                            _ -> False
                resolveOrderedSource fact =
                    let keys = storedViewSourceKeysIn enclosing session catalog viewKey relation (readSource fact)
                     in case readMode fact of
                            ReadScanOrderIfStoragePeers _ -> typedSources keys
                            ReadScanOrderIfPredicateWitnesses _ -> typedSources keys
                            _ -> if null keys then Nothing else Just keys
                    where
                        typedSources keys =
                            Just
                                [ sourceKey
                                | sourceKey <- keys
                                , Just bound <- [lookupRelation catalog sourceKey]
                                , readModeForBoundStorage bound (readMode fact) == ReadScanOrder
                                ]
                viewCols
                    | currentMode == ReadPositionalInput = Nothing
                    | otherwise = currentCols
        -- Child relations contribute rows to parent reads unless ONLY is set.
        childReadDeps seen' current currentMode currentCols
            | only = Set.empty
            | otherwise =
                Set.unions
                    [go Nothing seen' child currentMode currentCols | child <- childrenOf session catalog current]

{- | Evaluate conditional order evidence only after resolving the actual
source generation. Do not borrow storage or name facts from a different table.
-}
readModeForBoundStorage :: RelationState -> ReadMode -> ReadMode
readModeForBoundStorage relation = \case
    ReadScanOrderForPredicate -> ReadScanOrder
    ReadScanOrderForEvaluation -> ReadScanOrder
    ReadScanOrderIfStoragePeers columns -> resolvePeers columns
    ReadScanOrderIfPredicateWitnesses witnesses
        | any observesOrder witnesses -> ReadScanOrder
        | otherwise -> ReadData
    mode -> mode
    where
        observesOrder (StoredPredicateColumn column) = Set.member column comparisonPeers
        observesOrder (StoredPredicateAlias alias column binding) =
            aliasBinds alias binding && Set.member column comparisonPeers
        observesOrder (PredicateOrderAlias alias binding) = aliasBinds alias binding
        -- DuckDB can bind a HAVING alias when no grouping key has that
        -- name. Otherwise keep source collisions, unknown definitions
        -- and the implicit row locators outside the alias proof.
        aliasBinds alias binding =
            relKind relation == TableRelation
                && isJust (relDefinition relation)
                && (binding == AliasOfDuckHavingOutsideGrouping || not (hasDeclaredColumn relation alias))
                && identText alias `notElem` ["rowid", "_rowid_", "oid"]
        comparisonPeers =
            columnsWithStorageFeature relation SortPeersCanDifferInResult `Set.union` strictPeers
        strictPeers
            | Just storage <- relSqliteStorage relation
            , sqliteStorageStrict storage =
                columnsWithStorageFeature relation SortPeersCanDifferInSqliteStrictTable
            | otherwise = Set.empty
        resolvePeers columns
            | not (Set.disjoint (Set.fromList columns) comparisonPeers) = ReadScanOrder
            | otherwise = ReadData

readModeDataDeps ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationState ->
    ReadMode ->
    Maybe (Set.Set Ident) ->
    Set.Set StatementId
readModeDataDeps session catalog current relation mode cols = case mode of
    ReadSchema -> Set.empty
    ReadRowCount -> relCardinalityWrites relation
    ReadRowExistence -> relCardinalityWrites relation
    ReadPositionalInput -> allData
    ReadSqliteTableCall
        | Just _ <- relSqliteVirtualModule relation -> allData
        | otherwise -> Set.empty
    ReadMySQLTableAccess -> allData
    ReadMariaDBSystemTime -> allData
    ReadUniqueConflictKeys -> conflictKeyWriteDeps session catalog current relation Set.empty
    ReadSQLiteConflictKeys -> conflictKeyWriteDeps session catalog current relation (sqliteRowidNames relation)
    ReadColumnDefaults ->
        let inputs = maybe (relDefaultInputs relation) (Map.restrictKeys (relDefaultInputs relation)) cols
         in columnWritesFor
                relation
                (coupledWriteColumns session catalog current (Set.toList (Set.unions (Map.elems inputs))))
    ReadScanOrder -> scanData
    ReadScanOrderForPredicate -> scanData
    ReadScanOrderForEvaluation -> scanData
    ReadData -> projectedData
    ReadScanOrderIfStoragePeers _ -> projectedData
    ReadScanOrderIfPredicateWitnesses _ -> projectedData
    where
        scanData =
            Set.unions
                [ projectedData
                , relScanOrderWrites relation
                , columnWritesFor relation (sqlitePhysicalKeyColumns catalog relation)
                ]
        projectedData = case cols of
            Nothing -> allData
            Just cs
                | Set.null cs -> relDataWrites relation
                | otherwise ->
                    relDataWrites relation
                        `Set.union` relationColumnWriteDeps session catalog current relation (Set.toList cs)
        allData = relDataWrites relation `Set.union` Set.unions (Map.elems (relColumnWrites relation))

{- | An implicit conflict arbiter can observe any existing unique entry,
including a key omitted from the list of inserted columns.
An unmodeled uniqueness expression or membership predicate requires all
target-row writes. For named keys, reuse generated-column dependency closure.
-}
conflictKeyWriteDeps ::
    SessionState -> Catalog -> RelationKey -> RelationState -> Set Ident -> Set StatementId
conflictKeyWriteDeps session catalog key relation implicitKeys =
    relDroppedCheckingIndexes relation
        `Set.union` relDataWrites relation
        `Set.union` constraintInputWriteDeps session catalog key relation (CheckAllKeys implicitKeys)

data ConstraintProbe = CheckAllKeys !(Set Ident) | CheckUpdatedRow ![Ident]

-- Even a targeted ON CONFLICT can insert a row and must satisfy
-- uniqueness outside its arbiter. INSERT already reaches prior rows via
-- the cardinality chain. UPDATE can additionally reuse unchanged values
-- for the constraints on its resulting row.
constraintInputWriteDeps ::
    SessionState -> Catalog -> RelationKey -> RelationState -> ConstraintProbe -> Set StatementId
constraintInputWriteDeps session catalog key relation probe
    | Map.null (relColumnWrites relation) = Set.empty
    | any opaqueUnique indexes || opaqueComputation =
        Set.unions (Map.elems (relColumnWrites relation))
    | otherwise = columnWritesFor relation inputs
    where
        indexes =
            [ st
            | idx <- Set.toList (relIndexes relation)
            , Just st <- [Map.lookup idx (catalogIndexes catalog)]
            ]
        constraints =
            [ constraintValue st
            | constraint <- Set.toList (relConstraints relation)
            , Just st <- [Map.lookup constraint (catalogConstraints catalog)]
            ]
        constraintKeys = [cols | c <- constraints, Just cols <- [conflictColumns c]]
        nonUnique =
            [(indexStateShape st, indexStateColumns st) | st <- indexes, not (indexStateUnique st)]
                ++ [(shape, cols) | IndexConstraint _ cols (IndexNonUnique shape) <- constraints]
        opaqueUnique st = indexStateUnique st && indexStateShape st == OpaqueIndex
        opaqueComputation = case probe of
            CheckAllKeys _ -> False
            CheckUpdatedRow _ -> any ((== OpaqueIndex) . fst) nonUnique
        -- Recomputing a generated column, index expression or predicate
        -- can itself fail, even with no UNIQUE or CHECK on the result.
        -- Retain unchanged inputs only for outputs an update can affect.
        rowChecks =
            map (: []) (Map.keys (relGeneratedInputs relation))
                ++ [cols | (ComputedIndex, cols) <- nonUnique]
                ++ [cols | CheckConstraint _ cols _ _ _ <- constraints]
                ++ [ foreignKeyChildColumns fk
                   | sessForeignKeyChecks session
                   , ForeignKeyConstraint fk <- constraints
                   ]
        -- Both ordinary uniqueness and temporal exclusion inspect previous keys.
        conflictColumns = \case
            PrimaryKeyConstraint _ cols -> Just (keyMembers cols)
            UniqueConstraint _ cols -> Just (keyMembers cols)
            IndexConstraint _ cols IndexUnique -> Just cols
            _ -> Nothing
        indexKeys = [indexStateColumns st | st <- indexes, indexStateUnique st]
        groups = constraintKeys ++ indexKeys
        expand = coupledWriteColumns session catalog key
        inputs = case probe of
            CheckAllKeys implicitKeys -> expand (Set.toList implicitKeys ++ concat groups)
            -- A change to one input can collide with an old entry built
            -- from the other inputs, including generated keys and partial
            -- index membership. Do not couple independent keys on reads.
            CheckUpdatedRow columns ->
                let aliases = possibleRowidAliases session catalog relation
                    changed = storedWriteColumns session catalog relation columns
                    affected cols = null columns || any (`Set.member` changed) cols
                    uniqueInputs = expand (concat (filter affected (Set.toList aliases : groups)))
                    -- Row expressions inspect the result, not the previous
                    -- values of overwritten inputs. Expand
                    -- generated columns before subtracting the written set.
                    existingInputs = expand (concat (filter affected rowChecks)) `Set.difference` changed
                 in Set.union uniqueInputs existingInputs

-- | Transitive dependency edges required to perform a DML write on @key@.
relationWriteDeps ::
    SessionState -> Catalog -> RelationKey -> WriteKind -> [Ident] -> Set StatementId
relationWriteDeps session catalog key kind columns
    | Just relation <- lookupRelation catalog key =
        let base =
                relationDefinitionDeps catalog key
                    `Set.union` relationIndexDeps catalog relation
                    `Set.union` relationStatisticsDeps catalog relation
                    `Set.union` relationTypeDomainDeps session catalog relation
                    `Set.union` tableWriteTypeDeps session catalog key relation
                    `Set.union` relationTriggerDeps catalog relation
            -- An index kept by an earlier write may reject a duplicate or
            -- fail while evaluating even a nonunique expression or predicate.
            releasedKeys = case kind of
                DeleteWrite _ -> Set.empty
                TruncateWrite {} -> Set.empty
                -- DuckDB 2.0.1 can remove the catalog entry yet still
                -- enforce the unique key on a temporary table. Its key
                -- expression is no longer in the live catalog; preserve
                -- previous column writes on this owner, not just the DROP.
                _
                    | Just DuckDBMain <- sessDefaultRelationSchema session
                    , relationKeyTemp key
                    , not (Set.null (relDroppedCheckingIndexes relation)) ->
                        relDroppedCheckingIndexes relation `Set.union` Set.unions (Map.elems (relColumnWrites relation))
                    | otherwise -> relDroppedCheckingIndexes relation
            writes = writeKindDataDeps session catalog key relation kind columns
            sourceDeps = viewWriteSourceDeps session catalog relation
         in Set.unions [base, releasedKeys, writes, sourceDeps]
    | otherwise = Set.empty

writeKindDataDeps ::
    SessionState -> Catalog -> RelationKey -> RelationState -> WriteKind -> [Ident] -> Set StatementId
writeKindDataDeps session catalog key relation kind columns = case kind of
    TruncateWrite {} -> Set.empty
    -- SQLite can allocate the next rowid from the existing maximum,
    -- including when the input supplies NULL. RETURNING, later inserts
    -- and triggers can observe it before any SELECT reads the table.
    InsertWrite _ ->
        relCardinalityWrites relation
            `Set.union` constraintInputWriteDeps
                session
                catalog
                key
                relation
                (CheckAllKeys (possibleRowidAliases session catalog relation))
    DeleteWrite DeleteAllRows -> relCardinalityWrites relation
    DeleteWrite _ ->
        relCardinalityWrites relation
            `Set.union` relationColumnWriteDeps session catalog key relation columns
    -- Even a full overwrite can encounter a not-yet-updated row.
    UpdateWrite scope ->
        let previous = case scope of
                UpdateAllRows
                    | null columns -> relDataWrites relation
                    | otherwise -> relCardinalityWrites relation
                _ ->
                    relCardinalityWrites relation
                        `Set.union` relationColumnWriteDeps session catalog key relation columns
         in Set.unions [previous, updatedRowDeps, automaticUpdateDeps]
    MergeWrite {} ->
        relDataWrites relation
            `Set.union` relationColumnWriteDeps session catalog key relation columns
            `Set.union` updatedRowDeps
    where
        updatedRowDeps = constraintInputWriteDeps session catalog key relation (CheckUpdatedRow columns)
        -- A full UPDATE can still leave an automatic timestamp unchanged.
        -- Preserve both the overwritten inputs and the previous timestamp.
        automaticUpdateDeps
            | Set.null automatic = Set.empty
            | otherwise = relationColumnWriteDeps session catalog key relation inputs
            where
                inputs
                    | null columns = []
                    | otherwise = columns ++ Set.toList automatic
                automatic = columnsWithStorageFeature relation AutoUpdateOnRowChange

viewWriteSourceDeps :: SessionState -> Catalog -> RelationState -> Set StatementId
viewWriteSourceDeps session catalog relation
    | relKind relation /= ViewRelation = Set.empty
    | otherwise = Set.unions (resolvedDeps ++ unresolvedDeps)
    where
        resolvedDeps =
            [ relationReadDeps session catalog source ReadData [] False
            | source <- Set.toList (relSources relation)
            ]
        unresolvedDeps =
            [ relationReadDeps session catalog sourceKey ReadData [] False
            | not (viewSourcesBound session (relKind relation))
            , reference <- Set.toList (relUnresolvedSources relation)
            , sourceKey <- resolveRelationKeys session catalog reference
            , Map.member sourceKey (catalogRelations catalog)
            ]

relationAllDeps :: SessionState -> Catalog -> RelationKey -> Set StatementId
relationAllDeps session catalog key =
    relationReadDeps session catalog key ReadData [] False
        `Set.union` relationWriteDeps session catalog key (DeleteWrite DeleteFilteredRows) []

-- Constraint names and installation
-- A directly declared named key is its backing index's authoritative
-- identity. Normalized USING INDEX constraints have only possible names.
namedPgBackingIndex :: SessionState -> ConstraintState -> Maybe IndexKey
namedPgBackingIndex session state
    | constraintPgBacking state == NamedPgIndexBacking =
        tableSchemaIndexKey session (constraintStateTable state)
            <$> constraintNameIdent (constraintValue state)
    | otherwise = Nothing

-- Constraint installation
installConstraints ::
    SessionState ->
    StatementId ->
    RelationKey ->
    [Constraint] ->
    Catalog ->
    (Catalog, Set ConstraintKey)
installConstraints session sid key constraints catalog =
    foldl' install (catalog, Set.empty) constraints
    where
        install (current, keys) constraint =
            let resolved = bindParent current (resolveUsingIndex session current key constraint)
                serial = catalogNextConstraint current
                constraintKey = ConstraintKey serial
                state = ConstraintState key (Just sid) resolved (pgBacking constraint) Nothing
                fks = case resolved of
                    ForeignKeyConstraint {} -> Set.insert constraintKey (catalogForeignKeyIds current)
                    _ -> catalogForeignKeyIds current
             in ( (putConstraintState constraintKey state current)
                    { catalogForeignKeyIds = fks
                    , catalogNextConstraint = serial + 1
                    }
                , Set.insert constraintKey keys
                )

        pgBacking constraint
            | sessDefaultRelationSchema session /= Just PostgreSQLPublic = NoPgIndexBacking
            | otherwise = case constraint of
                PrimaryKeyConstraint (Just _) _ -> NamedPgIndexBacking
                UniqueConstraint (Just _) _ -> NamedPgIndexBacking
                PrimaryKeyConstraint Nothing _ -> UnprovenPgIndexBacking
                UniqueConstraint Nothing _ -> UnprovenPgIndexBacking
                UsingIndexConstraint {} -> UnprovenPgIndexBacking
                _ -> NoPgIndexBacking

        bindParent current (ForeignKeyConstraint fk)
            | foreignKeyParentBinding fk == BindParentAtDefinition =
                ForeignKeyConstraint fk {foreignKeyParentBinding = parentBinding}
            where
                parentBinding =
                    case foreignKeyParentKeys session current key fk of
                        [RelationKey temporary name] -> BoundParent (NameRef name temporary)
                        _ -> UnresolvedBoundParent
        bindParent _ constraint = constraint

-- | Resolve @PRIMARY KEY / UNIQUE USING INDEX@ constraints using the index's columns.
resolveUsingIndex :: SessionState -> Catalog -> RelationKey -> Constraint -> Constraint
resolveUsingIndex session catalog tableKey (UsingIndexConstraint name index role placement)
    | null columns = OtherConstraint name
    | role == PrimaryIndex = PrimaryKeyConstraint name (EqualityColumns columns)
    | otherwise = UniqueConstraint name (EqualityColumns columns)
    where
        indexKeys = case placement of
            IndexTableSchema -> [tableSchemaIndexKey session tableKey index]
            IndexCurrentSchema -> resolveIndexKeys session catalog (NamedIndex (Name [index]))
        columns =
            concat
                [ indexStateColumns state
                | indexKey <- indexKeys
                , Just state <- [Map.lookup indexKey (catalogIndexes catalog)]
                ]
resolveUsingIndex _ _ _ other = other

-- | Resolve namespace prefix dependencies from catalog schemas.
namespaceDeps :: Catalog -> [Ident] -> Set StatementId
namespaceDeps catalog parts =
    foldMap (\key -> owner key <> possible key) [Name (take count parts) | count <- [1 .. length parts]]
    where
        possible name = foldMap definitionStateDeps (Map.lookup name (catalogDuckSchemaEvents catalog))
        -- A missing search-path entry can be the result of a DROP.
        owner name = case Map.lookup name (catalogSchemas catalog) of
            Just state -> definitionStateDeps state
            Nothing -> maybe Set.empty Set.singleton (Map.lookup (OwnedSchema name) (catalogOwnedReleases catalog))

schemaPrefixDeps :: Catalog -> Name -> Set StatementId
schemaPrefixDeps catalog (Name parts) =
    namespaceDeps catalog (take (length parts - 1) parts)

-- Constraint dependencies
relationConstraintDeps :: Catalog -> RelationState -> Set StatementId
relationConstraintDeps catalog relation =
    Set.unions
        [ Set.fromList
            ( catMaybes
                [ constraintDefinition state
                , constraintRestoredBy state
                ]
            )
        | key <- Set.toList (relConstraints relation)
        , Just state <- [Map.lookup key (catalogConstraints catalog)]
        ]
