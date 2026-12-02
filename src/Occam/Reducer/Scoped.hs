-- | Exact edit selection from local acceptance tables arranged in a join forest.
module Occam.Reducer.Scoped (
    ScopedTable (..),
    ScopedSolution (..),
    ScopedSolveError (..),
    solveScopedForest,
) where

import Control.Monad (foldM, foldM_, unless)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Tree (Forest, Tree (Node))
import Numeric.Natural (Natural)

{- | The complete local predicate, represented by its accepting keep masks.
Local edit constraints can be included in the predicate.
-}
data ScopedTable = ScopedTable
    { tableScope :: !IntSet
    , tableAccepted :: !(Set IntSet)
    }
    deriving (Eq, Show)

data ScopedSolution = ScopedSolution
    { scopedKept :: !IntSet
    , scopedCost :: !Natural
    }
    deriving (Eq, Show)

data ScopedSolveError
    = UnknownScopedEdits !IntSet
    | MaskOutsideScope !IntSet
    | DisconnectedScopedEdits !IntSet
    deriving (Eq, Show)

data Choice = Choice !Natural !IntSet
    deriving (Eq, Ord)

data Plan = Plan
    { planShared :: !IntSet
    , planOwned :: !IntSet
    , planChoices :: !(Map IntSet Choice)
    , planChildren :: ![Plan]
    }

{- | Minimize the additive retained weight over the conjunction of the tables.
For each edit, the scopes containing it must form one connected subtree.
The caller supplies the forest and the local predicates. An edit outside all
scopes can be deleted, and a well-formed infeasible forest returns 'Nothing'.

Each node evaluates its accepted rows once. It keeps the cheapest feasible row
and child costs per assignment to the edits shared with its parent. An edit is
charged only at its highest occurrence. A final traversal reconstructs the
answer without storing whole subtree masks in the tables.
-}
solveScopedForest ::
    IntMap Natural -> Forest ScopedTable -> Either ScopedSolveError (Maybe ScopedSolution)
solveScopedForest weights forest = do
    foldM_ (validateTree IntSet.empty) IntSet.empty forest
    pure (foldM addRoot (ScopedSolution IntSet.empty 0) plans)
    where
        domain = IntMap.keysSet weights
        plans = map (solveTree weights IntSet.empty) forest

        validateTree parent seen (Node ScopedTable {..} children) = do
            let unknown = tableScope `IntSet.difference` domain
                owned = tableScope `IntSet.difference` parent
                duplicated = IntSet.intersection owned seen
            unless (IntSet.null unknown) (Left (UnknownScopedEdits unknown))
            unless (IntSet.null duplicated) (Left (DisconnectedScopedEdits duplicated))
            mapM_ (validateMask tableScope) tableAccepted
            foldM (validateTree tableScope) (IntSet.union owned seen) children

        validateMask scope mask =
            unless (mask `IntSet.isSubsetOf` scope) (Left (MaskOutsideScope (mask `IntSet.difference` scope)))

        addRoot solution plan = do
            Choice cost mask <- choiceFor IntSet.empty plan
            kept <- restoreMask (scopedKept solution) plan mask
            pure (ScopedSolution kept (scopedCost solution + cost))

solveTree :: IntMap Natural -> IntSet -> Tree ScopedTable -> Plan
solveTree weights parent (Node ScopedTable {..} children) =
    Plan shared owned choices childPlans
    where
        shared = IntSet.intersection parent tableScope
        owned = tableScope `IntSet.difference` parent
        ownedWeights = IntMap.restrictKeys weights owned
        childPlans = map (solveTree weights tableScope) children
        choices = Set.foldl' insertChoice Map.empty tableAccepted

        insertChoice best mask = case foldM (addChildCost mask) (sum (IntMap.restrictKeys ownedWeights mask)) childPlans of
            Nothing -> best
            Just cost -> Map.insertWith min (IntSet.intersection shared mask) (Choice cost mask) best

        addChildCost mask !cost child = do
            Choice subtreeCost _ <- choiceFor mask child
            pure (cost + subtreeCost)

choiceFor :: IntSet -> Plan -> Maybe Choice
choiceFor parentMask plan = Map.lookup (IntSet.intersection (planShared plan) parentMask) (planChoices plan)

restoreMask :: IntSet -> Plan -> IntSet -> Maybe IntSet
restoreMask kept plan mask = foldM restoreChild accumulated (planChildren plan)
    where
        accumulated = IntSet.union kept (IntSet.intersection (planOwned plan) mask)
        restoreChild keptSoFar child = do
            Choice _ childMask <- choiceFor mask child
            restoreMask keptSoFar child childMask
