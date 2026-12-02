-- | Exact edit selection with independently observable local predicates.
module Occam.Reducer.Scoped (
    ScopedTable (..),
    ScopedSolution (..),
    ScopedSolveError (..),
    solveScopedForest,
    ScopedBlock (..),
    ScopedSearchError (..),
    searchScopedBlocksFromAccepted,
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

-- | A disjoint set of edits with an optional local admissibility predicate.
data ScopedBlock = ScopedBlock
    { blockScope :: !IntSet
    , blockAdmissible :: !(IntSet -> Bool)
    }

data ScopedSearchError
    = UnknownBlockEdits !IntSet
    | OverlappingBlockEdits !IntSet
    | InconclusiveBlockProbe
    | WrongBlockVerdictCount !Int !Int
    | RejectedSolvedBlock !Int
    deriving (Eq, Show)

data BlockCursor
    = SolvedBlock !IntSet
    | PendingBlock !IntSet [IntSet] !(Maybe IntSet)

{- | Find the minimum retained weight for disjoint blocks. The all-kept edit
mask must already have received an accepting oracle verdict for every block.
The observer returns one verdict per block in input order, including when any
component rejects. A verdict depends only on that block's projected mask, and
edits outside every block may be deleted. Local admissibility is independent
of the oracle and may exclude the all-kept mask.

Each round advances one candidate per unsolved block in increasing cost order.
An accepted mask is retained in subsequent probes. If the all-kept local mask
is admissible, only strictly cheaper choices need testing. Exhausting all
admissible choices for a block without a solution returns 'Nothing'.
-}
searchScopedBlocksFromAccepted ::
    (Monad m) =>
    IntMap Natural ->
    [ScopedBlock] ->
    (IntSet -> m (Maybe [Bool])) ->
    m (Either ScopedSearchError (Maybe ScopedSolution))
searchScopedBlocksFromAccepted weights blocks observe =
    case foldM validateBlock IntSet.empty blocks of
        Left err -> pure (Left err)
        Right _ -> case traverse startBlock blocks of
            Nothing -> pure (Right Nothing)
            Just cursors -> search cursors
    where
        domain = IntMap.keysSet weights
        blockCount = length blocks
        cost = sum . IntMap.restrictKeys weights

        validateBlock seen ScopedBlock {..} = do
            let unknown = blockScope `IntSet.difference` domain
                overlap = IntSet.intersection blockScope seen
            unless (IntSet.null unknown) (Left (UnknownBlockEdits unknown))
            unless (IntSet.null overlap) (Left (OverlappingBlockEdits overlap))
            pure (IntSet.union seen blockScope)

        startBlock ScopedBlock {..} = nextBlock incumbent candidates
            where
                localWeights = IntMap.restrictKeys weights blockScope
                fullCost = sum localWeights
                ordered = masksByCost localWeights
                (incumbent, cheaper) =
                    if blockAdmissible blockScope
                        then (Just blockScope, takeWhile ((< fullCost) . fst) ordered)
                        else (Nothing, ordered)
                candidates = filter blockAdmissible (map snd cheaper)

        search cursors = case traverse solvedMask cursors of
            Just masks -> do
                let kept = IntSet.unions masks
                pure (Right (Just (ScopedSolution kept (cost kept))))
            Nothing -> do
                observation <- observe (IntSet.unions (map cursorMask cursors))
                case observation of
                    Nothing -> pure (Left InconclusiveBlockProbe)
                    Just verdicts
                        | length verdicts /= blockCount ->
                            pure (Left (WrongBlockVerdictCount blockCount (length verdicts)))
                        | otherwise -> case sequence (zipWith3 retire [0 ..] cursors verdicts) of
                            Left err -> pure (Left err)
                            Right next -> maybe (pure (Right Nothing)) search (sequence next)

        retire _ cursor True = Right (Just (SolvedBlock (cursorMask cursor)))
        retire i (SolvedBlock _) False = Left (RejectedSolvedBlock i)
        retire _ (PendingBlock _ remaining incumbent) False = Right (nextBlock incumbent remaining)

        nextBlock incumbent [] = SolvedBlock <$> incumbent
        nextBlock incumbent (candidate : remaining) = Just (PendingBlock candidate remaining incumbent)

        cursorMask (SolvedBlock kept) = kept
        cursorMask (PendingBlock candidate _ _) = candidate

        solvedMask (SolvedBlock kept) = Just kept
        solvedMask PendingBlock {} = Nothing

-- Partition the masks by whether they retain the next edit. Merge the two
-- cost-ordered streams lazily so early acceptance avoids generating later rows.
masksByCost :: IntMap Natural -> [(Natural, IntSet)]
masksByCost = IntMap.foldrWithKey addEdit [(0, IntSet.empty)]
    where
        addEdit edit weight rest = merge rest [(cost + weight, IntSet.insert edit kept) | (cost, kept) <- rest]
        merge [] right = right
        merge left [] = left
        merge left@(x : xs) right@(y : ys)
            | fst x <= fst y = x : merge xs right
            | otherwise = y : merge left ys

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
