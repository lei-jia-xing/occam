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
) where

import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Schema (
    Constraint (..),
    ForeignKey (..),
    ForeignKeyParentBinding (..),
    Ident,
    NameRef (..),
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
    RelationKey (..),
    RelationState (..),
    SessionState,
    lookupRelation,
    modifyRelation,
 )

-- | Columns referenced in the parent table of a foreign key.
referencedParentColumns :: Catalog -> RelationKey -> ForeignKey -> [Ident]
referencedParentColumns catalog key foreignKey
    | not (null (foreignKeyParentColumns foreignKey)) = foreignKeyParentColumns foreignKey
    | otherwise =
        concat
            [ keyColumns
            | (_, state) <- Map.toList (catalogConstraints catalog)
            , constraintStateTable state == key
            , PrimaryKeyConstraint _ keyColumns <- [constraintValue state]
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
    case lookupRelation catalog child of
        Nothing -> False
        Just relation -> any unresolved (relConstraints relation)
    where
        unresolved key =
            case lookupForeignKey catalog key of
                Just (state, fk) ->
                    constraintDefinition state == Just sid
                        && foreignKeyParentBinding fk == UnresolvedBoundParent
                Nothing -> False
