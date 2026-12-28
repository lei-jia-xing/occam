-- | RENAME: relations and columns plus view, trigger, and key fixups.
module Occam.Dependency.Rename (
    renameConstraintChildColumns,
    relationRenameDestination,
    processRename,
    processPgSequenceRename,
    moveRelationObjects,
    updateViewSources,
    updateForeignKeyParents,
    updatePartitionParents,
    renameSourceReadColumns,
    renameTriggerColumns,
    renameTriggerRelations,
    updateTriggerRelations,
    renameForeignKeyParentColumn,
) where

import Control.Monad (guard)
import Data.Bifunctor (first, second)
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (
    CheckBinding (..),
    ColumnReadInput (..),
    Constraint (..),
    DmlEvent (..),
    ForeignKey (..),
    ForeignKeyParentBinding (..),
    Ident (..),
    IndexSchemaPlacement (..),
    Name (..),
    NameRef (..),
    ReadFact (..),
    ReadMode (ReadData),
    RelationKind (..),
    RenameOp (..),
    RenamePlacement (..),
    RenameSourceRequirement (..),
    SourceColumn (..),
    ViewColumnLineage (..),
 )
import Occam.Core.Semantics (
    BarrierReason (UnknownDDLBarrier),
    BarrierScope (GlobalScope),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    ScopedBarrier (..),
    TriggerBody (..),
    TriggerColumnRef (..),
    TriggerEffect (..),
    TriggerEvent (..),
    ViewSourceBinding (KeepViewNames),
    dmlEventTarget,
    mapDmlTarget,
    mapTriggerBody,
    mapTriggerColumnSource,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Alter (renameTypeReferences)
import Occam.Dependency.Barrier (indexTouchKeys, relationTouchKeys, sequenceTouchKeys)
import Occam.Dependency.Define (installInFreeSqliteSlot)
import Occam.Dependency.Drop (markViewSourceRelease)
import Occam.Dependency.Query (
    allForeignKeys,
    childrenOf,
    constraintNameIdent,
    duckDBForeignKeyReleaseDeps,
    duckDBHasBoundForeignKeyChild,
    duckDBHasBoundStandaloneIndex,
    duckDBHasOwnedForeignKeyColumn,
    duckDBIndexReleaseDeps,
    exactReleasedRelationStillVacant,
    foreignKeyParentKeys,
    indexRelationKey,
    namedPgBackingIndex,
    ownedSequencesForRelation,
    reachableRelations,
    relationAllDeps,
    relationAndAncestors,
    relationConstraintDeps,
    relationDefinitionDeps,
    relationNameDeps,
    relationObjectDeps,
    relationOwnedIndexes,
    relationTargetDeps,
    releaseNamedObject,
    releaseRowType,
    renameReleaseDeps,
    schemaPrefixDeps,
    sequenceAccessDeps,
    sqliteExactRelationSlotHasIndex,
    sqliteTriggerColumnTarget,
    storedViewSourceKeys,
    viewSourcesBound,
 )
import Occam.Dependency.Resolve (
    postgresRowTypeName,
    qualifyRelationDefinitionName,
    qualifyRenameName,
    resolvePermanentRelationKeys,
    resolveRelationKeys,
    resolveSequenceKeys,
    sequenceFallbackKey,
    tableSchemaIndexKey,
    tableSequenceOwner,
    unambiguousExternalRelation,
 )
import Occam.Dependency.State (
    Catalog (..),
    ConstraintKey,
    ConstraintState (..),
    DefinitionState (definitionStatement),
    DomainState (domainStateFallbacks),
    Eval (..),
    IndexKey (..),
    IndexState (..),
    OwnedKey (..),
    PgConstraintBacking (..),
    RelationKey (..),
    RelationNameEvent (..),
    RelationState (..),
    RemovalInfo (..),
    RemovalKind (..),
    RuleRead (..),
    RuleRoute (..),
    ScanState,
    SequenceKey (..),
    SequenceState (sequenceDefinition, sequenceOrigin, sequenceRestoredBy, sequenceStateOwner),
    SessionState (sessDefaultRelationSchema, sessSettingsSurviveRollback, sessViewSourceBinding),
    StatisticsState (..),
    TriggerKey (..),
    TriggerState (..),
    TypeState (typeStateFallbacks),
    addBarrier,
    addDeps,
    addTouches,
    ambiguousMutation,
    clearRemovedColumn,
    clearRemovedRelationTarget,
    declaredColumnOrder,
    definedRelationKind,
    deleteRelation,
    duckDBDeclaredColumns,
    duckDBReadOnlyRelationBarrier,
    hasDeclaredColumn,
    insertRelation,
    lookupRelation,
    moveRemovedColumns,
    mutateResolved,
    nameLast,
    newRelation,
    recordRelationNameEvent,
    recordRemovedColumn,
    recordRemovedRelation,
    relColumns,
    relKeyColumns,
    renameShapeColumns,
    sqliteDeclaredColumns,
 )
import Optics.Core ((&))

renameReadInput :: (Ident -> Ident) -> ColumnReadInput -> ColumnReadInput
renameReadInput rename (LocalColumn name) = LocalColumn (rename name)
renameReadInput _ observation = observation

-- Constraint column renames

-- | Rename child columns within a table's constraint definition.
renameConstraintChildColumns :: (Ident -> Ident) -> Constraint -> Constraint
renameConstraintChildColumns rename constraint =
    case constraint of
        PrimaryKeyConstraint name columns ->
            PrimaryKeyConstraint name (map rename columns)
        UniqueConstraint name columns ->
            UniqueConstraint name (map rename columns)
        ForeignKeyConstraint foreignKey ->
            ForeignKeyConstraint
                foreignKey
                    { foreignKeyChildColumns = map rename (foreignKeyChildColumns foreignKey)
                    }
        CheckConstraint name columns notValid inputs owner ->
            CheckConstraint
                name
                (map rename columns)
                notValid
                (Set.map (renameReadInput rename) inputs)
                ( case owner of
                    SQLiteColumnCheck column -> SQLiteColumnCheck (rename column)
                    _ -> owner
                )
        IndexConstraint name columns unique ->
            IndexConstraint name (map rename columns) unique
        UsingIndexConstraint name index primary placement ->
            UsingIndexConstraint name index primary placement
        ColumnConflictConstraint name column effect -> ColumnConflictConstraint name (rename column) effect
        NamedColumnConstraint name column retention -> NamedColumnConstraint name (rename column) retention
        OtherConstraint name -> OtherConstraint name

-- RENAME

{- | PostgreSQL shares relation, index and sequence names. Never turn a
same-suffix fallback into proven ownership. Only an exact live slot can
move; its creation origin survives even though its last DDL changes.
-}
processPgSequenceRename :: StatementId -> NameRef -> Name -> Eval -> Eval
processPgSequenceRename sid source destination eval
    | [old] <- resolveSequenceKeys session catalog source
    , old == sequenceFallbackKey session source
    , Map.notMember old (catalogSequenceFallbacks catalog)
    , Just state <- Map.lookup old (catalogSequences catalog)
    , Just _ <- sequenceDefinition state =
        let name = qualifyRenameName (sequenceKeyName old) destination
            new = SequenceKey (sequenceKeyTemp old) name
            slot = RelationKey (sequenceKeyTemp old) name
            occupied = foldMap snd (pgClassClaims session catalog slot)
         in if Set.null occupied
                then moveSequenceSlot sid source old new state eval
                else
                    let attempted = Map.insert old (state {sequenceRestoredBy = Just sid}) (catalogSequences catalog)
                     in addDeps
                            (occupied <> sequenceAccessDeps session catalog source old ReadData)
                            eval {evalCatalog = catalog {catalogSequences = attempted}}
    | otherwise = ambiguousMutation (addDeps (evalPriorCatalogChanges eval) eval)
    where
        catalog = evalCatalog eval
        session = evalSession eval

-- Name occupancy is distinct from release provenance. Inspect rare
-- PostgreSQL namespace transitions directly from the authoritative catalog,
-- rather than maintaining another inventory of implicit key names.
data PgClassClaim
    = PgRelationClaim !RelationKey
    | PgIndexClaim !IndexKey
    | PgSequenceClaim !SequenceKey
    | PgKeyConstraintClaim !ConstraintKey
    | PgPossibleKeyConstraintClaim !ConstraintKey
    deriving (Eq)

pgClassClaims :: SessionState -> Catalog -> RelationKey -> [(PgClassClaim, Set.Set StatementId)]
pgClassClaims session catalog slot@(RelationKey temporary name) =
    [ (PgRelationClaim slot, relationDefinitionDeps catalog slot)
    | Just rel <- [lookupRelation catalog slot]
    , isJust (relDefinition rel)
    ]
        ++ [ (PgIndexClaim key, origins (indexDefinition st) (indexRestoredBy st))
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
                <> relationDefinitionDeps catalog (constraintStateTable st)
             )
           | (key, st) <- Map.toList (catalogConstraints catalog)
           , Just (claim, NamedIndexKey indexName) <- [keyClaim key st]
           , indexRelationKey session indexName == slot
           , isJust (constraintDefinition st)
           ]
    where
        origins definition restored = Set.fromList (catMaybes [definition, restored])
        keyClaim key st
            | Just index <- namedPgBackingIndex session st = Just (PgKeyConstraintClaim key, index)
            | constraintPgBacking st == UnprovenPgIndexBacking
            , Just cname <- constraintNameIdent (constraintValue st) =
                Just (PgPossibleKeyConstraintClaim key, tableSchemaIndexKey session (constraintStateTable st) cname)
            | otherwise = Nothing

-- A group move is installed only after every member's exact source
-- and destination slot is checked. Ordinary explicit indexes and sequences
-- and direct named backing keys can move together; generated names or uncertain owners fence.
processPgOwnerSchemaMove :: StatementId -> Eval -> NameRef -> Name -> Eval
processPgOwnerSchemaMove sid eval ref destination =
    case plan of
        Nothing -> ambiguousMutation (addDeps (evalPriorCatalogChanges eval) eval)
        Just (old, new, indexes, sequences, keys, slots)
            | old == new -> addDeps (relationDefinitionDeps catalog old) eval
            | otherwise ->
                let initial =
                        addDeps
                            ( relationAllDeps session catalog old
                                <> foldMap (foldMap snd . pgClassClaims session catalog . fst) slots
                                <> foldMap (renameReleaseDeps catalog . snd) slots
                                <> schemaPrefixDeps catalog destination
                            )
                            eval
                    indexed = foldl' (moveIndex old new) initial indexes
                    sequenced = foldl' moveSequence indexed sequences
                    keyed = foldl' (moveKey old new) sequenced keys
                 in renameRelationWith
                        sid
                        resolveRelationKeys
                        (Just TableRelation)
                        False
                        keyed
                        ref
                        destination
                        (RenameInSourceSchema IndexTableSchema)
    where
        session = evalSession eval
        catalog = evalCatalog eval
        plan = do
            guard (sessDefaultRelationSchema session == Just PostgreSQLPublic)
            guard (isNothing (catalogOpaqueDdlHorizon catalog))
            Name [sourceSchema, _] <- pure (nameRefName ref)
            Name [targetSchema, _] <- pure destination
            [old] <- pure (resolveRelationKeys session catalog ref)
            guard (old == RelationKey False (nameRefName ref))
            let new = RelationKey False destination
            relation <- lookupRelation catalog old
            guard (relKind relation == TableRelation && isJust (relDefinition relation))
            guard
                (isJust (declaredColumnOrder relation) && not (relFromQuery relation) && not (relOpaqueLike relation))
            guard
                ( Set.null (relCreationFallbacks relation)
                    && Set.null (relPartitionParents relation)
                    && Set.null (relInheritParents relation)
                )
            guard (null (childrenOf session catalog old))
            guard (Set.null (relOwnedSequenceColumns relation))
            guard (Set.null (relTriggers relation) && Set.null (relStatistics relation))
            guard (isJust (Map.lookup (Name [targetSchema]) (catalogSchemas catalog) >>= definitionStatement))
            guard (Map.null (catalogSequenceFallbacks catalog))
            guard
                ( old == new
                    || ( Map.notMember destination (catalogTypes catalog)
                            && Map.notMember destination (catalogDomains catalog)
                       )
                )
            guard (not (any (unresolvedNamespace targetSchema) (Map.toList (catalogRelations catalog))))
            guard (not (any (Set.member (Name [targetSchema]) . typeStateFallbacks) (catalogTypes catalog)))
            guard (not (any (Set.member (Name [targetSchema]) . domainStateFallbacks) (catalogDomains catalog)))
            let ownedIndexes = relationOwnedIndexes catalog old relation
            guard (length ownedIndexes == Set.size (relIndexes relation))
            indexes <- traverse (indexMove sourceSchema targetSchema) ownedIndexes
            sequences <-
                traverse (sequenceMove sourceSchema targetSchema relation) (ownedSequencesForRelation old catalog)
            keys <- traverse (keyMove old new) (Set.toList (relConstraints relation))
            let relationSlot = (old, new, PgRelationClaim old)
                indexSlot (key, next, _) = (indexSlotKey key, indexSlotKey next, PgIndexClaim key)
                sequenceSlot (key, next, _) = (sequenceSlotKey key, sequenceSlotKey next, PgSequenceClaim key)
                keySlot (key, from, next) = (indexSlotKey from, indexSlotKey next, PgKeyConstraintClaim key)
                members = relationSlot : map indexSlot indexes ++ map sequenceSlot sequences ++ map keySlot keys
                slots = [(from, to) | (from, to, _) <- members]
                exact (from, to, claim) =
                    map fst (pgClassClaims session catalog from) == [claim]
                        && (from == to || null (pgClassClaims session catalog to))
            guard (all exact members && Set.size (Set.fromList (map snd slots)) == length slots)
            pure (old, new, indexes, sequences, keys, slots)

        unresolvedNamespace schema (RelationKey temporary (Name parts), rel) =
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

        keyMove from to key = do
            st <- Map.lookup key (catalogConstraints catalog)
            guard (constraintStateTable st == from && isJust (constraintDefinition st))
            old <- namedPgBackingIndex session st
            name <- constraintNameIdent (constraintValue st)
            pure (key, old, tableSchemaIndexKey session to name)

        moveKey old new current (_, key, next) =
            let released = releaseNamedObject session sid (OwnedIndex key) (evalCatalog current)
                named = recordRelationNameEvent (indexSlotKey next) (CoupledName sid) released
             in (addTouches (indexTouchKeys key (Just old) ++ indexTouchKeys next (Just new)) current)
                    { evalCatalog = named
                    }

        indexMove sourceSchema targetSchema (key@(NamedIndexKey (Name [schema, ident])), st)
            | schema == sourceSchema
            , isJust (indexDefinition st) =
                Just (key, NamedIndexKey (Name [targetSchema, ident]), st)
        indexMove _ _ _ = Nothing
        sequenceMove sourceSchema targetSchema relation (key@(SequenceKey False (Name [schema, ident])), st)
            | schema == sourceSchema
            , Just (_, col) <- sequenceStateOwner st
            , hasDeclaredColumn relation col
            , isJust (sequenceDefinition st)
            , isJust (sequenceOrigin st) =
                Just (key, SequenceKey False (Name [targetSchema, ident]), st)
        sequenceMove _ _ _ _ = Nothing
        indexSlotKey (NamedIndexKey name) = indexRelationKey session name
        indexSlotKey (TableIndexKey key _) = key
        sequenceSlotKey (SequenceKey temporary name) = RelationKey temporary name

        moveIndex old new current (key, next, st) =
            let before = evalCatalog current
                moved =
                    before
                        { catalogIndexes =
                            Map.insert next (st {indexDefinition = Just sid}) (Map.delete key (catalogIndexes before))
                        }
                released = releaseNamedObject session sid (OwnedIndex key) moved
                adjust rel = rel {relIndexes = Set.insert next (Set.delete key (relIndexes rel))}
                withOwner = maybe released (\rel -> insertRelation old (adjust rel) released) (lookupRelation released old)
                named = recordRelationNameEvent (indexSlotKey next) (CoupledName sid) withOwner
             in (addTouches (indexTouchKeys key (Just old) ++ indexTouchKeys next (Just new)) current)
                    { evalCatalog = named
                    }
        moveSequence current (key, next, st) =
            let moved = moveSequenceSlot sid (NameRef (sequenceKeyName key) False) key next st current
             in moved
                    { evalCatalog = recordRelationNameEvent (sequenceSlotKey next) (CoupledName sid) (evalCatalog moved)
                    }

-- Shared object move after each dialect has resolved the source and
-- checked its own destination policy. Creation origin does not change.
moveSequenceSlot ::
    StatementId -> NameRef -> SequenceKey -> SequenceKey -> SequenceState -> Eval -> Eval
moveSequenceSlot sid source old new state eval =
    let session = evalSession eval
        catalog = evalCatalog eval
        name = sequenceKeyName new
        slot = RelationKey (sequenceKeyTemp new) name
        deps =
            sequenceAccessDeps session catalog source old ReadData
                <> renameReleaseDeps catalog slot
                <> schemaPrefixDeps catalog name
        moved =
            Map.insert new (state {sequenceDefinition = Just sid}) (Map.delete old (catalogSequences catalog))
        released = releaseNamedObject session sid (OwnedSequence old) (catalog {catalogSequences = moved})
     in (addTouches (sequenceTouchKeys old ++ sequenceTouchKeys new) (addDeps deps eval))
            { evalCatalog = released
            }

-- | Apply a 'RenameOp' (@RENAME TABLE@, @RENAME PERMANENT TABLE@, or @RENAME COLUMN@) to the catalog and graph.
processRename :: ScanState -> StatementId -> Eval -> RenameSourceRequirement -> RenameOp -> Eval
processRename scan sid eval RequireRenameSource operation
    | Just DuckDBMain <- sessDefaultRelationSchema session
    , released =
        missingSource "DuckDB ALTER TABLE names a released relation"
    | Just SQLiteMain <- sessDefaultRelationSchema session
    , released || sqliteExactRelationSlotHasIndex session (evalCatalog eval) source =
        missingSource "SQLite ALTER TABLE names a known missing relation"
    where
        session = evalSession eval
        released = exactReleasedRelationStillVacant scan sid session (evalCatalog eval) source
        missingSource message =
            addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just message)) eval
        source = case operation of
            RenameRelation from _ _ -> from
            RenamePermanentRelation from _ _ -> from
            RenameColumnOp from _ _ _ -> from
processRename _ sid eval _ (RenameRelation from to RenamePgOwnerSchema {}) =
    processPgOwnerSchemaMove sid eval from to
processRename _ sid eval (RequireProvenRenameSource kind) (RenameRelation from to placement) =
    renameRelationWith sid resolveRelationKeys (Just kind) False eval from to placement
processRename _ sid eval req (RenameRelation from to placement)
    | Just old <- tableSequenceOwner session catalog from
    , Just state <- Map.lookup old (catalogSequences catalog) =
        let name = relationRenameDestination session placement (sequenceKeyTemp old) (sequenceKeyName old) to
            new = SequenceKey (sequenceKeyTemp old) name
         in moveSequenceSlot sid from old new state eval
    | otherwise =
        renameRelationWith
            sid
            resolveRelationKeys
            Nothing
            (req == RenameSourceIfExists)
            eval
            from
            to
            placement
    where
        session = evalSession eval
        catalog = evalCatalog eval
processRename _ sid eval req (RenamePermanentRelation from to placement) =
    renameRelationWith
        sid
        resolvePermanentRelationKeys
        Nothing
        (req == RenameSourceIfExists)
        eval
        from
        to
        placement
processRename _ sid eval _ (RenameColumnOp table from to only) =
    case keys of
        []
            | from /= to
            , [key] <- resolved
            , unambiguousExternalRelation session table ->
                eval
                    { evalCatalog =
                        recordRemovedColumn key from (RemovalInfo RemovedByRename sid (Just (Name [to]))) $
                            clearRemovedColumn key to catalog
                    }
        _ -> mutateResolved stepKey eval keys
    where
        session = evalSession eval
        catalog = evalCatalog eval
        resolved = resolveRelationKeys session catalog table
        keys = filter (`Map.member` catalogRelations catalog) resolved
        renameColumn column
            | column == from = to
            | otherwise = column
        stepKey current key
            | Just barrier <- duckDBReadOnlyRelationBarrier current key
            , Just TableRelation <- definedRelationKind (evalCatalog current) key =
                addBarrier barrier current
        stepKey current key =
            let currentCatalog = evalCatalog current
                relation = fromMaybe (newRelation TableRelation) (lookupRelation currentCatalog key)
                (group, uncertain) = columnRenameGroup session currentCatalog key from to only
                deps =
                    relationAllDeps session currentCatalog key
                        `Set.union` duckDBIndexReleaseDeps session relation
                        `Set.union` foreignKeyRelease
                        `Set.union` relationTargetDeps session currentCatalog key table
                        `Set.union` foldMap (foldMap (relationConstraintDeps currentCatalog) . lookupRelation currentCatalog) group
                foreignKeyRelease
                    | hasDeclaredColumn relation from =
                        duckDBForeignKeyReleaseDeps session relation
                    | otherwise = Set.empty
                current1 = addTouches (foldMap relationTouchKeys group) (addDeps deps current)
                renameOwn cat member =
                    maybe
                        cat
                        (\rel -> insertRelation member (renameRelationColumns from to sid rel) cat)
                        (lookupRelation cat member)
                renamed0 =
                    Set.foldl' renameOwn (renameCatalogColumns sid session currentCatalog group renameColumn) group
                        & markSqliteForeignKeyRewrites sid session currentCatalog group (Just from)
                isClickHouse =
                    isNothing (sessDefaultRelationSchema session)
                        && not (sessSettingsSurviveRollback session)
                clickHouseKeyBlocked member =
                    isClickHouse
                        && maybe False (Set.member from . relKeyColumns) (lookupRelation currentCatalog member)
                renamed
                    | from == to || hasDeclaredColumn relation to = renamed0
                    | otherwise =
                        Set.foldl'
                            ( \cat member ->
                                let cat' = clearRemovedColumn member to cat
                                 in if clickHouseKeyBlocked member
                                        then cat'
                                        else
                                            recordRemovedColumn
                                                member
                                                from
                                                (RemovalInfo RemovedByRename sid (Just (Name [to])))
                                                cat'
                            )
                            renamed0
                            group
                problem
                    | Just SQLiteMain <- sessDefaultRelationSchema session =
                        sqliteColumnRenameFailure relation from to
                    | Just DuckDBMain <- sessDefaultRelationSchema session
                    , Just ViewRelation <- definedRelationKind currentCatalog key =
                        Just "DuckDB cannot rename columns of a view"
                    | Just DuckDBMain <- sessDefaultRelationSchema session
                    , Just detail <- declaredColumnRenameFailure (duckDBDeclaredColumns relation) from to =
                        Just ("DuckDB " <> detail)
                    | hasDeclaredColumn relation from
                    , duckDBHasBoundForeignKeyChild session currentCatalog key =
                        Just "DuckDB cannot rename a column while the table has a live foreign-key child"
                    | duckDBHasOwnedForeignKeyColumn session currentCatalog key from =
                        Just "DuckDB cannot rename a column used by a table-owned foreign key"
                    | hasDeclaredColumn relation from
                    , duckDBHasBoundStandaloneIndex session currentCatalog key =
                        Just "DuckDB cannot rename a column while a defined index depends on the table"
                    | uncertain = Just "blocked or unresolved PostgreSQL inherited column rename"
                    | otherwise = Nothing
             in case problem of
                    Just detail ->
                        addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail)) current1
                    Nothing ->
                        current1 {evalCatalog = renamed}

-- SQLite cannot rename a view's columns with ALTER TABLE or move a
-- declared column onto a different one. A case-only rename is allowed.
sqliteColumnRenameFailure :: RelationState -> Ident -> Ident -> Maybe Text
sqliteColumnRenameFailure relation from to
    | Just _ <- relDefinition relation
    , ViewRelation <- relKind relation =
        Just "SQLite cannot rename columns of a view"
    | otherwise =
        ("SQLite " <>) <$> declaredColumnRenameFailure (sqliteDeclaredColumns relation) from to

-- Compare canonical identifiers in the actual owner's complete list.
-- A case-only or identity rename is not a destination collision.
declaredColumnRenameFailure :: Maybe (Set.Set Ident) -> Ident -> Ident -> Maybe Text
declaredColumnRenameFailure (Just columns) from to
    | Set.notMember from columns = Just "RENAME COLUMN names no declared column"
    | from /= to
    , Set.member to columns =
        Just "RENAME COLUMN names an existing destination column"
declaredColumnRenameFailure _ _ _ = Nothing

-- PostgreSQL renames an inherited column with its descendants, not
-- with unrelated parents of a multiply inherited child. A blocked
-- hierarchy mutation cannot be partially applied to our catalog.
columnRenameGroup ::
    SessionState -> Catalog -> RelationKey -> Ident -> Ident -> Bool -> (Set.Set RelationKey, Bool)
columnRenameGroup session catalog root from to only
    | Just PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just rootRelation <- lookupRelation catalog root
    , relKind rootRelation == TableRelation =
        let group = reachableRelations (childrenOf session catalog) [root]
            ancestors = relationAndAncestors session catalog parentLinks
            effective member = foldMap declaredColumns (ancestors member)
            outsideColumn member =
                Set.member from (foldMap declaredColumns (ancestors member `Set.difference` group))
            hierarchical = Set.size group > 1 || Set.size (ancestors root) > 1
            badName member = Set.member to (effective member)
         in ( group
            , hierarchical
                && ((only && Set.size group > 1) || any outsideColumn group || any badName group)
            )
    | otherwise = (Set.singleton root, False)
    where
        parentLinks rel = Set.union (relPartitionParents rel) (relInheritParents rel)
        declaredColumns member = foldMap relColumns (lookupRelation catalog member)

-- Qualified destinations still need catalog normalization (e.g.
-- DuckDB memory.main.u). Only a bare, source-relative rename inherits.
relationRenameDestination :: SessionState -> RenamePlacement -> Bool -> Name -> Name -> Name
relationRenameDestination session placement temporary old to = case (placement, to) of
    (RenameInSourceSchema {}, Name [_]) -> qualifyRenameName old to
    _ -> qualifyRelationDefinitionName session to temporary

renameRelationWith ::
    StatementId ->
    (SessionState -> Catalog -> NameRef -> [RelationKey]) ->
    Maybe RelationKind ->
    Bool ->
    Eval ->
    NameRef ->
    Name ->
    RenamePlacement ->
    Eval
renameRelationWith sid resolveFn requiredKind ignoreMissing eval from to placement =
    case requiredKind of
        Just kind
            | not (provenSourceKind kind) ->
                addBarrier
                    (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "rename source kind is not proven"))
                    eval
        _ -> case keys of
            []
                | [oldKey] <- resolved
                , unambiguousExternalRelation session from ->
                    if ignoreMissing && Map.member oldKey (catalogRemovedRelations catalog)
                        then eval
                        else
                            let target = relationRenameDestination session placement (relationKeyTemp oldKey) (relationKeyName oldKey) to
                                newKey = RelationKey (relationKeyTemp oldKey) target
                             in if oldKey == newKey
                                    then eval
                                    else
                                        eval
                                            { evalCatalog =
                                                recordRemovedRelation oldKey (RemovalInfo RemovedByRename sid (Just target)) $
                                                    clearRemovedRelationTarget newKey $
                                                        moveRemovedColumns oldKey newKey catalog
                                            }
            _ -> mutateResolved stepKey eval keys
    where
        session = evalSession eval
        catalog = evalCatalog eval
        resolved = resolveFn session catalog from
        keys = filter (`Map.member` catalogRelations catalog) resolved
        provenSourceKind kind
            | [key] <- resolved
            , Just relation <- lookupRelation catalog key
            , Just _ <- relDefinition relation
            , Set.null (relCreationFallbacks relation) =
                relKind relation == kind
            | otherwise = False
        -- Both MySQL-family engines reject a cross-database view (1450)
        -- or a table that still owns triggers (1435). A qualified name
        -- can cross databases too. Do not install a fictitious move.
        blocked relation old new =
            case placement of
                RenameInSourceSchema {} -> False
                RenamePgOwnerSchema {} -> False
                RenameInCurrentDatabase {} ->
                    database old /= database new
                        && (relKind relation == ViewRelation || not (Set.null (relTriggers relation)))
        database = fmap fst . unsnoc . nameParts . relationKeyName
        stepKey current oldKey
            | Just barrier <- duckDBReadOnlyRelationBarrier current oldKey
            , Just kind <- definedRelationKind (evalCatalog current) oldKey
            , kind == TableRelation || kind == ViewRelation =
                addBarrier barrier current
        stepKey current oldKey =
            let currentCatalog = evalCatalog current
                relation = fromMaybe (newRelation TableRelation) (lookupRelation currentCatalog oldKey)
                target = relationRenameDestination session placement (relationKeyTemp oldKey) (relationKeyName oldKey) to
                newKey = RelationKey (relationKeyTemp oldKey) target
                deps =
                    relationAllDeps session currentCatalog oldKey
                        `Set.union` duckDBIndexReleaseDeps session relation
                        `Set.union` duckDBForeignKeyReleaseDeps session relation
                        `Set.union` relationNameDeps (resolveFn session) currentCatalog oldKey from
                        `Set.union` relationConstraintDeps currentCatalog relation
                        `Set.union` renameReleaseDeps currentCatalog newKey
                        `Set.union` relationObjectDeps session currentCatalog newKey
                        `Set.union` schemaPrefixDeps currentCatalog (relationKeyName newKey)
                (catalog1, relation1) =
                    moveRelationObjects (renameIndexPlacement placement) sid oldKey newKey relation currentCatalog
                relation2 = relation1 {relSchemaWrites = Set.insert sid (relSchemaWrites relation1)}
                moveRowType = case (postgresRowTypeName session oldKey, postgresRowTypeName session newKey) of
                    (Just oldName, Just newName) -> renameTypeReferences session oldName newName
                    _ -> id
                catalog2 =
                    insertRelation newKey relation2 (deleteRelation oldKey catalog1)
                        & ( if oldKey == newKey || isJust (definedRelationKind currentCatalog newKey)
                                then id
                                else
                                    recordRemovedRelation oldKey (RemovalInfo RemovedByRename sid (Just target))
                                        . clearRemovedRelationTarget newKey
                                        . moveRemovedColumns oldKey newKey
                          )
                        & updateTriggerRelations sid session currentCatalog oldKey newKey
                        & updateViewSources sid session currentCatalog oldKey newKey
                        & updateForeignKeyParents session currentCatalog oldKey newKey
                        & markSqliteForeignKeyRewrites sid session currentCatalog (Set.singleton oldKey) Nothing
                        & updatePartitionParents session currentCatalog oldKey newKey
                        & recordRelationNameEvent oldKey (CoupledName sid)
                        & releaseRowType session sid oldKey
                        & moveRowType
                        & recordRelationNameEvent newKey (CoupledName sid)
                result =
                    (addTouches (relationTouchKeys newKey ++ relationTouchKeys oldKey) (addDeps deps current))
                        { evalCatalog = catalog2
                        }
                failure
                    | Just SQLiteMain <- sessDefaultRelationSchema session
                    , Just ViewRelation <- definedRelationKind currentCatalog oldKey =
                        Just "SQLite cannot rename a view with ALTER TABLE"
                    | Just DuckDBMain <- sessDefaultRelationSchema session
                    , oldKey /= newKey
                    , Just _ <- definedRelationKind currentCatalog oldKey
                    , Just _ <- definedRelationKind currentCatalog newKey =
                        Just "DuckDB cannot rename a relation onto an occupied table or view"
                    | duckDBHasBoundForeignKeyChild session currentCatalog oldKey =
                        Just "DuckDB cannot rename a table with a live foreign-key child"
                    | duckDBHasBoundStandaloneIndex session currentCatalog oldKey =
                        Just "DuckDB cannot rename a table while a defined index depends on it"
                    | blocked relation oldKey newKey =
                        Just "cross-database move of a view or table with triggers"
                    | otherwise = Nothing
             in case failure of
                    Just detail ->
                        addBarrier (ScopedBarrier GlobalScope UnknownDDLBarrier (Just detail)) current
                    Nothing ->
                        installInFreeSqliteSlot newKey current $
                            if not (Set.null (relCreationFallbacks relation)) || shadowsTriggerOwner session currentCatalog oldKey
                                then ambiguousMutation result
                                else result

-- SQLite can rewrite the ON clause of a TEMP trigger installed on
-- main.x when a later temp.x is renamed. We cannot assume that the
-- trigger is still attached to the original table after that DDL.
shadowsTriggerOwner :: SessionState -> Catalog -> RelationKey -> Bool
shadowsTriggerOwner session catalog oldKey =
    sessDefaultRelationSchema session == Just SQLiteMain
        && relationKeyTemp oldKey
        && any shadows (Map.toList (catalogTriggers catalog))
    where
        shadows (NamedTriggerKey (Name [Ident "temp", _]), state)
            | Just (RelationKey False owner) <- triggerStateTable state =
                nameLast owner == nameLast (relationKeyName oldKey)
        shadows _ = False

renameRelationColumns :: Ident -> Ident -> StatementId -> RelationState -> RelationState
renameRelationColumns from to sid relation =
    relation
        { -- An inherited or query-defined column may be absent from this
          -- collection. A rename must not make a partial shape look complete.
          relColumnShape = renameShapeColumns renameIdent (relColumnShape relation)
        , relColumnStorageFeatures = renameColMap Set.union (relColumnStorageFeatures relation)
        , relColumnWrites = renameColMap Set.union (relColumnWrites relation)
        , relOwnedSequenceColumns = Set.map renameIdent (relOwnedSequenceColumns relation)
        , relPossibleDefaultSequences = renameColMap Set.union (relPossibleDefaultSequences relation)
        , relColumnReadEffects =
            renameColMap
                Set.union
                (Map.map (Set.map (second (renameReadInput renameIdent))) (relColumnReadEffects relation))
        , relBoundDefaultSequences = renameColMap Set.union (relBoundDefaultSequences relation)
        , relSequenceDefaults = renameColMap const (relSequenceDefaults relation)
        , relGeneratedInputs =
            renameColMap Set.union (Map.map (Set.map renameIdent) (relGeneratedInputs relation))
        , relDefaultInputs =
            renameColMap Set.union (Map.map (Set.map renameIdent) (relDefaultInputs relation))
        , relDetachedForeignKeys =
            Map.mapKeysWith Set.union (Set.map renameIdent) (relDetachedForeignKeys relation)
        , relDetachedColumnDeps =
            Map.mapKeysWith Set.union (fmap (Set.map renameIdent)) (relDetachedColumnDeps relation)
        , relColumnTypes = renameColMap Set.union (relColumnTypes relation)
        , relColumnDomains = renameColMap Set.union (relColumnDomains relation)
        , relSchemaWrites = Set.insert sid (relSchemaWrites relation)
        , relColumnLineage = map renameLineage (relColumnLineage relation)
        , relInsertProjection = map (first renameIdent) <$> relInsertProjection relation
        , relPriorInsertRoutes = Map.map (Set.map (first renameIdent)) (relPriorInsertRoutes relation)
        }
    where
        renameIdent name
            | name == from = to
            | otherwise = name
        renameColMap :: forall a. (a -> a -> a) -> Map.Map Ident a -> Map.Map Ident a
        renameColMap mergeFn m =
            maybe
                m
                (\val -> Map.insertWith mergeFn to val (Map.delete from m))
                (Map.lookup from m)
        renameLineage lineage
            | lineageColumn lineage == from = lineage {lineageColumn = to}
            | otherwise = lineage

renameCatalogColumns ::
    StatementId -> SessionState -> Catalog -> Set.Set RelationKey -> (Ident -> Ident) -> Catalog
renameCatalogColumns sid session currentCatalog group renameColumn =
    currentCatalog
        { catalogConstraints = Map.map renameConstraint (catalogConstraints currentCatalog)
        , catalogIndexes = Map.map renameIndex (catalogIndexes currentCatalog)
        , catalogStatistics = Map.map renameStatistics (catalogStatistics currentCatalog)
        , catalogSequences = Map.map renameSequenceOwner (catalogSequences currentCatalog)
        , catalogTriggers =
            rewriteTriggers sid (renameTriggerColumns session currentCatalog group renameColumn) currentCatalog
        , catalogRelations =
            Map.mapWithKey
                (renameSourceReadColumns session currentCatalog group renameColumn)
                (catalogRelations currentCatalog)
        }
    where
        renameConstraint state =
            renameForeignKeyParentColumn session currentCatalog group renameColumn childRenamed
            where
                childRenamed
                    | Set.member (constraintStateTable state) group =
                        state {constraintValue = renameConstraintChildColumns renameColumn (constraintValue state)}
                    | otherwise = state
        renameIndex state
            | maybe False (`Set.member` group) (indexStateTable state) =
                state {indexStateColumns = map renameColumn (indexStateColumns state)}
            | otherwise = state
        renameStatistics state
            | Set.member (statsStateTable state) group =
                state {statsStateColumns = map renameColumn (statsStateColumns state)}
            | otherwise = state
        renameSequenceOwner state = case sequenceStateOwner state of
            Just (owner, col)
                | Set.member owner group ->
                    state {sequenceStateOwner = Just (owner, renameColumn col)}
            _ -> state

-- | Re-key attached indexes, triggers, constraints, and statistics when renaming a relation to @newKey@.
moveRelationObjects ::
    IndexSchemaPlacement ->
    StatementId ->
    RelationKey ->
    RelationKey ->
    RelationState ->
    Catalog ->
    (Catalog, RelationState)
moveRelationObjects placement _sid oldKey newKey relation catalog =
    (catalog5, relation1)
    where
        (catalog1, newIndexes) =
            foldl'
                (moveRelationIndex placement newKey)
                (catalog, Set.empty)
                (Set.toList (relIndexes relation))
        (catalog2, newTriggers) =
            foldl'
                (moveRelationTrigger newKey)
                (catalog1, Set.empty)
                (Set.toList (relTriggers relation))
        catalog3 =
            catalog2
                { catalogConstraints = Set.foldl' moveOwner (catalogConstraints catalog2) (relConstraints relation)
                }
        moveOwner constraints key =
            Map.adjust (\state -> state {constraintStateTable = newKey}) key constraints
        catalog4 =
            foldl'
                (moveRelationStatistics newKey)
                catalog3
                (Set.toList (relStatistics relation))
        catalog5 =
            catalog4
                { catalogSequences =
                    Map.map (retargetSequenceOwner oldKey newKey) (catalogSequences catalog4)
                }
        retargetSequenceOwner from to state = case sequenceStateOwner state of
            Just (owner, col) | owner == from -> state {sequenceStateOwner = Just (to, col)}
            _ -> state
        relation1 =
            relation
                { relIndexes = newIndexes
                , relTriggers = newTriggers
                }

moveRelationStatistics :: RelationKey -> Catalog -> Name -> Catalog
moveRelationStatistics newKey catalog statsName =
    catalog
        { catalogStatistics =
            Map.adjust (\st -> st {statsStateTable = newKey}) statsName (catalogStatistics catalog)
        }

moveRelationIndex ::
    IndexSchemaPlacement ->
    RelationKey ->
    (Catalog, Set.Set IndexKey) ->
    IndexKey ->
    (Catalog, Set.Set IndexKey)
moveRelationIndex schemaPlacement new (current, keys) indexKey
    | Just state <- Map.lookup indexKey (catalogIndexes current) =
        ( current
            { catalogIndexes =
                Map.insert
                    newIndexKey
                    (state {indexStateTable = Just new})
                    (Map.delete indexKey (catalogIndexes current))
            }
        , Set.insert newIndexKey keys
        )
    | otherwise = (current, keys)
    where
        newIndexKey = renameIndexKey schemaPlacement new indexKey

renameIndexKey :: IndexSchemaPlacement -> RelationKey -> IndexKey -> IndexKey
renameIndexKey _ new (TableIndexKey _ ident) = TableIndexKey new ident
renameIndexKey IndexTableSchema new (NamedIndexKey name)
    | [_] <- nameParts name
    , Just (prefixParts@(_ : _), _) <- unsnoc (nameParts (relationKeyName new)) =
        NamedIndexKey (Name (prefixParts ++ nameParts name))
renameIndexKey _ _ key = key

moveRelationTrigger ::
    RelationKey ->
    (Catalog, Set.Set TriggerKey) ->
    TriggerKey ->
    (Catalog, Set.Set TriggerKey)
moveRelationTrigger new (current, keys) triggerKey
    | Just state <- Map.lookup triggerKey (catalogTriggers current) =
        ( current
            { catalogTriggers =
                Map.insert
                    newTriggerKey
                    (state {triggerStateTable = Just new})
                    (Map.delete triggerKey (catalogTriggers current))
            }
        , Set.insert newTriggerKey keys
        )
    | otherwise = (current, keys)
    where
        newTriggerKey = case triggerKey of
            NamedTriggerKey name -> NamedTriggerKey name
            TableTriggerKey _ ident -> TableTriggerKey new ident

keepsViewNames :: SessionState -> RelationState -> Bool
keepsViewNames session relation =
    sessViewSourceBinding session == KeepViewNames && relKind relation == ViewRelation

-- Tables may also carry CREATE TABLE AS source metadata, but those
-- references do not use the namespace rules of stored views.
renameSourceKeys ::
    SessionState -> Catalog -> RelationKey -> RelationState -> NameRef -> [RelationKey]
renameSourceKeys session catalog viewKey relation
    | relKind relation == TableRelation = resolveRelationKeys session catalog
    | otherwise = storedViewSourceKeys session catalog viewKey relation

updateViewSources ::
    StatementId -> SessionState -> Catalog -> RelationKey -> RelationKey -> Catalog -> Catalog
updateViewSources sid session resolutionCatalog oldKey newKey catalog =
    catalog {catalogRelations = Map.mapWithKey updateRelation (catalogRelations catalog)}
    where
        newReference = NameRef (relationKeyName newKey) (relationKeyTemp newKey)
        moveTarget (k, gen) = (if k == oldKey then newKey else k, gen)
        moveRule route =
            route
                { ruleDestination = moveTarget (ruleDestination route)
                , ruleReads = [r {ruleReadBinding = moveTarget <$> ruleReadBinding r} | r <- ruleReads route]
                }
        updateSources srcs
            | Set.member oldKey srcs = Set.insert newKey (Set.delete oldKey srcs)
            | otherwise = srcs
        updateRelation viewKey relation
            | keepsViewNames session relation =
                markViewSourceRelease sid session resolutionCatalog oldKey viewKey relation
            | otherwise =
                relation
                    { relRuleRoutes = fmap (Set.map moveRule) (relRuleRoutes relation)
                    , relSources = updateSources (relSources relation)
                    , relPriorInsertRoutes = case Map.lookup oldKey (relPriorInsertRoutes relation) of
                        Just pairs -> Map.insertWith Set.intersection newKey pairs (Map.delete oldKey (relPriorInsertRoutes relation))
                        Nothing -> relPriorInsertRoutes relation
                    , relUnresolvedSources = Set.map updateUnresolved (relUnresolvedSources relation)
                    , relSourceReads = map updateRead (relSourceReads relation)
                    , relColumnLineage = map updateLineage (relColumnLineage relation)
                    , relConditionColumns = map updateSourceCol (relConditionColumns relation)
                    , relFieldCandidates = map updateSourceCol (relFieldCandidates relation)
                    }
            where
                -- Use the same namespace as a read of this view, before
                -- moving the source. A TEMP shadow can hide it from ALTER
                -- without hiding it from a permanent SQLite view.
                sourceKeys = renameSourceKeys session resolutionCatalog viewKey relation
                updateSourceCol sc
                    | oldKey `elem` sourceKeys (sourceColumnRelation sc) = sc {sourceColumnRelation = newReference}
                    | otherwise = sc
                updateLineage lineage =
                    lineage {lineageSources = fmap (map updateSourceCol) (lineageSources lineage)}
                updateUnresolved reference
                    | viewSourcesBound session (relKind relation) = reference
                    | sourceKeys reference == [oldKey] = newReference
                    | otherwise = reference
                updateRead readFact
                    | oldKey `elem` sourceKeys (readSource readFact) = readFact {readSource = newReference}
                    | otherwise = readFact

-- SQLite rewrites the child's stored REFERENCES text when the parent is
-- renamed (table or column). A case-only rename leaves canonical identifiers
-- equal but its stored spelling is observable. Mark the existing typed
-- foreign-key owners, rather than comparing canonical constraint values.
-- A renamed child itself is already recorded by the ordinary relation rename.
markSqliteForeignKeyRewrites ::
    StatementId -> SessionState -> Catalog -> Set.Set RelationKey -> Maybe Ident -> Catalog -> Catalog
markSqliteForeignKeyRewrites sid session before parents column after
    | sessDefaultRelationSchema session /= Just SQLiteMain = after
    | otherwise = after {catalogRelations = Set.foldl' mark (catalogRelations after) children}
    where
        children =
            Set.fromList
                [ child
                | (_, state, foreignKey) <- allForeignKeys before
                , let child = constraintStateTable state
                , any (`Set.member` parents) (foreignKeyParentKeys session before child foreignKey)
                , maybe True (`elem` foreignKeyParentColumns foreignKey) column
                ]
        mark relations key =
            Map.adjust
                (\relation -> relation {relSchemaWrites = Set.insert sid (relSchemaWrites relation)})
                key
                relations

updateForeignKeyParents ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationKey ->
    Catalog ->
    Catalog
updateForeignKeyParents session resolutionCatalog oldKey newKey catalog
    | Set.null (catalogForeignKeyIds catalog) = catalog
    | otherwise = catalog {catalogConstraints = Map.map adjust (catalogConstraints catalog)}
    where
        newRef = NameRef (relationKeyName newKey) (relationKeyTemp newKey)
        adjust state
            | ForeignKeyConstraint foreignKey <- constraintValue state
            , foreignKeyParentKeys session resolutionCatalog (constraintStateTable state) foreignKey == [oldKey] =
                let binding = case foreignKeyParentBinding foreignKey of
                        BoundParent _ -> BoundParent newRef
                        other -> other
                 in state
                        { constraintValue =
                            ForeignKeyConstraint
                                foreignKey
                                    { foreignKeyParent = newRef
                                    , foreignKeyParentBinding = binding
                                    }
                        }
            | otherwise = state

updatePartitionParents ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationKey ->
    Catalog ->
    Catalog
updatePartitionParents session resolutionCatalog oldKey newKey catalog =
    catalog {catalogRelations = Map.map adjust (catalogRelations catalog)}
    where
        newReference = NameRef (relationKeyName newKey) (relationKeyTemp newKey)
        adjust relation =
            relation
                { relPartitionParents = rewrite (relPartitionParents relation)
                , relInheritParents = rewrite (relInheritParents relation)
                }
        rewrite =
            Set.map
                ( \reference ->
                    if resolveRelationKeys session resolutionCatalog reference == [oldKey]
                        then newReference
                        else reference
                )

renameSourceReadColumns ::
    SessionState ->
    Catalog ->
    Set.Set RelationKey ->
    (Ident -> Ident) ->
    RelationKey ->
    RelationState ->
    RelationState
renameSourceReadColumns session _ _ _ _ relation
    | keepsViewNames session relation = relation
renameSourceReadColumns session catalog group rename viewKey relation =
    relation
        { relSourceReads = map renameRead (relSourceReads relation)
        , relColumnLineage = map renameLineage (relColumnLineage relation)
        , relInsertProjection =
            if Set.disjoint group (relSources relation)
                then relInsertProjection relation
                else map (second rename) <$> relInsertProjection relation
        , relPriorInsertRoutes = Map.mapWithKey renameRoute (relPriorInsertRoutes relation)
        , relConditionColumns = map renameSourceCol (relConditionColumns relation)
        , relFieldCandidates = map renameSourceCol (relFieldCandidates relation)
        }
    where
        renameRoute key pairs
            | Set.member key group = Set.map (second rename) pairs
            | otherwise = pairs
        resolvesToKey = any (`Set.member` group) . renameSourceKeys session catalog viewKey relation
        renameSourceCol sc
            | resolvesToKey (sourceColumnRelation sc) =
                sc {sourceColumnName = rename (sourceColumnName sc)}
            | otherwise = sc
        renameLineage lineage =
            lineage
                { lineageSources = fmap (map renameSourceCol) (lineageSources lineage)
                }
        renameRead readFact
            | resolvesToKey (readSource readFact) =
                readFact {readColumns = map rename (readColumns readFact)}
            | otherwise = readFact

-- | Rewrite read facts and inline DML events carried by a trigger.
renameTriggerReadsAndBody ::
    (ReadFact -> ReadFact) ->
    (DmlEvent -> DmlEvent) ->
    (NameRef -> NameRef) ->
    TriggerState ->
    TriggerState
renameTriggerReadsAndBody renameRead renameEvent renameName state =
    state
        { triggerStateWhenReads = map renameRead (triggerStateWhenReads state)
        , triggerStateBody = mapTriggerBody renameRead renameEvent renameName (triggerStateBody state)
        }

renameTriggerColumns ::
    SessionState ->
    Catalog ->
    Set.Set RelationKey ->
    (Ident -> Ident) ->
    TriggerState ->
    TriggerState
renameTriggerColumns session catalog group rename state =
    renameTriggerReadsAndBody renameRead renameEvent id stateWithEvents
    where
        stateWithEvents =
            state
                { triggerStateEvents = map renameHeader (triggerStateEvents state)
                , triggerStateOwnerColumnRefs = Set.map renameRef <$> triggerStateOwnerColumnRefs state
                }
        renameRef ref@(TriggerColumnRef column source)
            | maybe False (`Set.member` group) (sqliteTriggerColumnTarget session catalog state ref) =
                TriggerColumnRef (rename column) source
            | otherwise = ref
        renameHeader (TriggerUpdate columns)
            | maybe False (`Set.member` group) (triggerStateTable state) = TriggerUpdate (map rename columns)
        renameHeader other = other
        resolvesToKey reference = case resolveRelationKeys session catalog reference of
            [key] -> Set.member key group
            _ -> False
        renameRead readFact
            | resolvesToKey (readSource readFact) =
                readFact {readColumns = map rename (readColumns readFact)}
            | otherwise = readFact
        renameEvent event =
            case event of
                DmlInsert target columns action
                    | resolvesToKey target -> DmlInsert target (map rename columns) action
                DmlUpdate target columns scope
                    | resolvesToKey target -> DmlUpdate target (map rename columns) scope
                DmlMerge target arms
                    | resolvesToKey target -> DmlMerge target (map (fmap rename) arms)
                other -> other

renameTriggerRelations ::
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationKey ->
    TriggerState ->
    TriggerState
renameTriggerRelations session resolutionCatalog oldKey newKey state
    -- A TEMP trigger can read a shadow while SQLite rewrites its bare
    -- DML target by spelling. The flattened read facts cannot distinguish
    -- target columns from a separate subquery. Fence only if it fires.
    | sqlite
    , TriggerInline effects <- triggerStateBody state
    , any shadowedTarget effects =
        state {triggerStateBody = TriggerOpaque}
    | otherwise =
        renameTriggerReadsAndBody
            renameRead
            (mapDmlTarget renameTarget)
            renameTarget
            state
                { triggerStateOwnerColumnRefs =
                    Set.map (mapTriggerColumnSource renameTarget) <$> triggerStateOwnerColumnRefs state
                }
    where
        sqlite = sessDefaultRelationSchema session == Just SQLiteMain
        resolvesToOld ref = resolveRelationKeys session resolutionCatalog ref == [oldKey]
        shadowedTarget (TriggerDml event)
            | ref@(NameRef (Name [part]) False) <- dmlEventTarget event
            , Just part == nameLast (relationKeyName oldKey) =
                not (resolvesToOld ref)
        shadowedTarget _ = False
        renameTarget reference
            | not (resolvesToOld reference) = reference
            -- Keep a TEMP trigger's unqualified spelling dynamic.
            | sqlite
            , NameRef (Name [_]) False <- reference
            , Just part <- nameLast (relationKeyName newKey) =
                NameRef (Name [part]) False
            | otherwise = NameRef (relationKeyName newKey) (relationKeyTemp newKey)
        renameRead readFact = readFact {readSource = renameTarget (readSource readFact)}

updateTriggerRelations ::
    StatementId ->
    SessionState ->
    Catalog ->
    RelationKey ->
    RelationKey ->
    Catalog ->
    Catalog
updateTriggerRelations sid session resolutionCatalog oldKey newKey catalog =
    catalog
        { catalogTriggers =
            rewriteTriggers sid (renameTriggerRelations session resolutionCatalog oldKey newKey) catalog
        }

-- A later TEMP shadow can supply the actual table, leaving no edge from
-- that table back to the rename that changed the stored SQL. Track both
-- table and column rewrites on the changed trigger itself.
rewriteTriggers ::
    StatementId -> (TriggerState -> TriggerState) -> Catalog -> Map.Map TriggerKey TriggerState
rewriteTriggers sid apply catalog =
    Map.map rewrite (catalogTriggers catalog)
    where
        rewrite state =
            let updated = apply state
             in if updated == state
                    then state
                    else updated {triggerRewrites = Set.insert sid (triggerRewrites state)}

renameForeignKeyParentColumn ::
    SessionState ->
    Catalog ->
    Set.Set RelationKey ->
    (Ident -> Ident) ->
    ConstraintState ->
    ConstraintState
renameForeignKeyParentColumn session catalog group rename state
    | ForeignKeyConstraint foreignKey <- constraintValue state
    , any
        (`Set.member` group)
        (foreignKeyParentKeys session catalog (constraintStateTable state) foreignKey) =
        let fk' = foreignKey {foreignKeyParentColumns = map rename (foreignKeyParentColumns foreignKey)}
         in state {constraintValue = ForeignKeyConstraint fk'}
    | otherwise = state
