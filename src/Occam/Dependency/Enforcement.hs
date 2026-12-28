-- | Foreign-key bindings and releases shared by the dependency scan and diagnostics.
module Occam.Dependency.Enforcement (
    allForeignKeys,
    lookupForeignKey,
    referencedParentColumns,
    foreignKeyParentKeys,
    recordForeignKeyRemovals,
    detachedKeyDeps,
    detachedRelationDeps,
    hasUnresolvedForeignKeyDefinition,
    hasUnprovenTemporalForeignKeyDefinition,
) where

import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Schema (
    Constraint (..),
    ForeignKey (..),
    ForeignKeyParentBinding (..),
    Ident,
    IndexShape (OpaqueIndex),
    KeyColumns,
    NameRef (..),
    keyMembers,
    sameKeyMembers,
    temporalKey,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Resolve (
    childSchemaParent,
    resolvePostgresRelationAtDefinition,
    resolveRelationKeys,
 )
import Occam.Dependency.State (
    Catalog (..),
    ConstraintKey,
    ConstraintState (..),
    IndexState (..),
    RelationKey (..),
    RelationState (..),
    SessionState,
    lookupRelation,
    modifyRelation,
 )

-- | Columns referenced in the parent table of a foreign key.
referencedParentColumns :: Catalog -> RelationKey -> ForeignKey -> [Ident]
referencedParentColumns catalog key foreignKey
    | Just columns <- foreignKeyParentKey foreignKey = keyMembers columns
    | otherwise = concatMap keyMembers (referencedKeys catalog key foreignKey)

-- Explicit lists must use the same comparison kind/final range member.
-- An omitted parent key selects only a compatible primary constraint.
referencedKeys :: Catalog -> RelationKey -> ForeignKey -> [KeyColumns Ident]
referencedKeys catalog key foreignKey =
    [ columns
    | (primary, columns) <- declaredParentKeys catalog key
    , temporalKey columns == temporalKey (foreignKeyChildKey foreignKey)
    , case foreignKeyParentKey foreignKey of
        Nothing -> primary
        Just explicit -> sameKeyMembers explicit columns
    ]

declaredParentKeys :: Catalog -> RelationKey -> [(Bool, KeyColumns Ident)]
declaredParentKeys catalog key =
    [ (primary, columns)
    | relation <- maybeToList (lookupRelation catalog key)
    , ck <- Set.toList (relConstraints relation)
    , Just st <- [Map.lookup ck (catalogConstraints catalog)]
    , (primary, columns) <- case constraintValue st of
        PrimaryKeyConstraint _ cs -> [(True, cs)]
        UniqueConstraint _ cs -> [(False, cs)]
        _ -> []
    ]

lookupForeignKey :: Catalog -> ConstraintKey -> Maybe (ConstraintState, ForeignKey)
lookupForeignKey catalog key = do
    state <- Map.lookup key (catalogConstraints catalog)
    ForeignKeyConstraint fk <- pure (constraintValue state)
    pure (state, fk)

allForeignKeys :: Catalog -> [(ConstraintKey, ConstraintState, ForeignKey)]
allForeignKeys catalog =
    [ (key, state, foreignKey)
    | key <- Set.toAscList (catalogForeignKeyIds catalog)
    , Just (state, foreignKey) <- [lookupForeignKey catalog key]
    ]

-- Resolve the same parent for DDL inputs, installation and subsequent
-- writes. Owner-relative names can be fixed even before a row exists.
foreignKeyParentKeys :: SessionState -> Catalog -> RelationKey -> ForeignKey -> [RelationKey]
foreignKeyParentKeys session catalog (RelationKey temporary name) fk
    | Just (NameRef parent temp) <- childSchemaParent session (NameRef name temporary) fk =
        [RelationKey temp parent]
    | otherwise = case foreignKeyParentBinding fk of
        BoundParent (NameRef parent temp) -> [RelationKey temp parent]
        UnresolvedBoundParent -> []
        BindParentAtDefinition -> resolvePostgresRelationAtDefinition session catalog (foreignKeyParent fk)
        ParentByName -> resolveRelationKeys session catalog (foreignKeyParent fk)

-- Another owner (e.g. a CTAS snapshot) can keep a child declaration
-- alive. Removing that child or one of its keys can then be needed to
-- drop the parent, even though the snapshot predates the removal.
-- The same release can be needed before a later key update or delete,
-- even on SQLite where the parent table itself can be dropped.
recordForeignKeyRemovals ::
    SessionState -> StatementId -> RelationKey -> Catalog -> Catalog -> Catalog
recordForeignKeyRemovals session sid child before after
    | Just old <- lookupRelation before child
    , Just generation <- relDefinition old
    , Set.member generation (catalogCopiedDeps before) =
        foldl' mark after (parents before old `Set.difference` remaining)
    | otherwise = after
    where
        -- Different keys on the same parent can be released separately.
        -- Keep the resolved columns even when REFERENCES omitted them.
        remaining = maybe Set.empty (parents after) (lookupRelation after child)
        parents catalog relation =
            Set.fromList
                [ (parent, Set.fromList (referencedParentColumns catalog parent fk))
                | key <- Set.toList (relConstraints relation)
                , Just (_, fk) <- [lookupForeignKey catalog key]
                , parent <- foreignKeyParentKeys session catalog child fk
                , parent /= child
                ]
        mark catalog (parent, columns) = modifyRelation parent detach catalog
            where
                detach relation =
                    relation
                        { relDetachedForeignKeys =
                            Map.insertWith Set.union columns (Set.singleton sid) (relDetachedForeignKeys relation)
                        }

{- | A column change can affect several keys. A key or unique index
drop instead needs the matching column set, independent of ordering.
-}
detachedKeyDeps :: RelationState -> (Set Ident -> Bool) -> Set StatementId
detachedKeyDeps relation matches =
    Set.unions
        [ deps
        | (columns, deps) <- Map.toList (relDetachedForeignKeys relation)
        , Set.null columns || matches columns
        ]

detachedRelationDeps :: RelationState -> Set StatementId
detachedRelationDeps relation = relDetachedDependents relation `Set.union` detachedKeyDeps relation (const True)

-- An unbound PostgreSQL constraint must not attach to whatever table a
-- later search_path happens to find. Fence the defining statement instead.
hasUnresolvedForeignKeyDefinition :: StatementId -> RelationKey -> Catalog -> Bool
hasUnresolvedForeignKeyDefinition sid child catalog =
    any ((== UnresolvedBoundParent) . foreignKeyParentBinding) (definedForeignKeys sid child catalog)
        || hasUnprovenTemporalForeignKeyDefinition sid child catalog

-- Keep old equality FK behavior except when a declared temporal key is
-- the only known candidate for its selector. A temporal FK never gains
-- support from an ordinary equality/standalone unique key.
hasUnprovenTemporalForeignKeyDefinition :: StatementId -> RelationKey -> Catalog -> Bool
hasUnprovenTemporalForeignKeyDefinition sid child catalog = any unproven (definedForeignKeys sid child catalog)
    where
        unproven fk = case foreignKeyParentBinding fk of
            BoundParent (NameRef parent temporary) ->
                let key = RelationKey temporary parent
                    compatible = referencedKeys catalog key fk
                    selectedTemporal (primary, columns) =
                        temporalKey columns && case foreignKeyParentKey fk of
                            Nothing -> primary
                            Just explicit -> Set.fromList (keyMembers explicit) == Set.fromList (keyMembers columns)
                 in if temporalKey (foreignKeyChildKey fk)
                        then not (any ((== length (foreignKeyChildKey fk)) . length) compatible)
                        else
                            null compatible
                                && any selectedTemporal (declaredParentKeys catalog key)
                                && not (possibleEqualityIndex key fk)
            _ -> temporalKey (foreignKeyChildKey fk)
        possibleEqualityIndex key fk
            | Just explicit <- foreignKeyParentKey fk
            , Just relation <- lookupRelation catalog key =
                any (supports (Set.fromList (keyMembers explicit))) (relIndexes relation)
            | otherwise = False
        supports columns indexKey = case Map.lookup indexKey (catalogIndexes catalog) of
            Just index ->
                indexStateUnique index
                    && (indexStateShape index == OpaqueIndex || Set.fromList (indexStateColumns index) == columns)
            Nothing -> False

definedForeignKeys :: StatementId -> RelationKey -> Catalog -> [ForeignKey]
definedForeignKeys sid child catalog =
    [ fk
    | relation <- maybeToList (lookupRelation catalog child)
    , key <- Set.toList (relConstraints relation)
    , Just (state, fk) <- [lookupForeignKey catalog key]
    , constraintDefinition state == Just sid
    ]
