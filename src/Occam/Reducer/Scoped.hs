-- | Exact edit selection with independently observable local predicates.
module Occam.Reducer.Scoped (
    ScopedTable (..),
    scopedCoveringMasks,
    ScopedSolution (..),
    ScopedSolveError (..),
    solveScopedForest,
    ScopedBlock (..),
    ScopedSearchError (..),
    ScopedSearchStatus (..),
    ScopedSearchResult (..),
    searchScopedBlocksFromAccepted,
    searchScopedBlocksFromAcceptedWithBudget,
    ScopedObservation (..),
    ScopedForestSearchError (..),
    searchScopedForestFromAcceptedWithBudget,
) where

import Control.Monad (foldM, foldM_, unless)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, subsequences)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Traversable (mapAccumL)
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

{- | Deterministically cover every assignment of each requested scope. Every
returned mask is on the union of the scopes. The first is the all-kept mask so
its verdicts can come from preflight. The caller must be able to probe any mask
and receive all local verdicts even on rejection.

For each subsequent probe, fix one edit at a time by conditional expectation.
The live rows track assignments still compatible with the partial probe. For
an edit mentioned by a live row, choosing its required bit doubles the row's
conditional probability and choosing the other bit eliminates it. The chosen
bit is the one with greater total weight among the affected rows. If the
largest scope has w edits, a complete probe covers at least a 1/2^w fraction
of the remaining rows.
-}
scopedCoveringMasks :: [IntSet] -> [IntSet]
scopedCoveringMasks [] = []
scopedCoveringMasks requested = IntSet.unions scopes : cover rows
    where
        scopes = Set.toAscList (Set.fromList requested)
        width = foldl' max 0 (map IntSet.size scopes)
        rows =
            IntMap.fromDistinctAscList $
                zip
                    [0 ..]
                    [ (scope, IntSet.fromDistinctAscList kept)
                    | scope <- scopes
                    , let edits = IntSet.toAscList scope
                    , kept <- subsequences edits
                    , kept /= edits
                    ]

        cover uncovered
            | IntMap.null uncovered = []
            | otherwise =
                let incidence =
                        IntMap.fromListWith
                            (++)
                            [ (edit, [(row, IntSet.member edit mask)])
                            | (row, (scope, mask)) <- IntMap.toAscList uncovered
                            , edit <- IntSet.toAscList scope
                            ]
                    weights = IntMap.map (\(scope, _) -> (2 :: Natural) ^ (width - IntSet.size scope)) uncovered
                    (kept, covered) = IntMap.foldlWithKey' choose (IntSet.empty, weights) incidence
                 in kept : cover (IntMap.difference uncovered covered)

        choose (kept, live) edit incidents =
            let addWeight (!zero, !one) (row, bit) = case IntMap.lookup row live of
                    Nothing -> (zero, one)
                    Just weight
                        | bit -> (zero, one + weight)
                        | otherwise -> (zero + weight, one)
                (dropWeight, keepWeight) = foldl' addWeight (0, 0) incidents
                retain = keepWeight > dropWeight
                update rows' (row, bit)
                    | bit == retain = IntMap.adjust (* 2) row rows'
                    | otherwise = IntMap.delete row rows'
                kept' = if retain then IntSet.insert edit kept else kept
             in (kept', foldl' update live incidents)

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

data ScopedSearchStatus
    = ScopedSearchOptimal
    | ScopedSearchInfeasible
    | ScopedSearchBudgetReached
    | ScopedSearchInconclusive
    deriving (Eq, Show)

{- | An incumbent is a confirmed admissible solution and its cost is an upper
bound. A lower bound can be known before an incumbent is available. An
infeasible result has neither bound.
-}
data ScopedSearchResult = ScopedSearchResult
    { scopedSearchStatus :: !ScopedSearchStatus
    , scopedSearchIncumbent :: !(Maybe ScopedSolution)
    , scopedSearchLowerBound :: !(Maybe Natural)
    , scopedSearchProbes :: !Natural
    }
    deriving (Eq, Show)

{- | A rejected probe carries the verdicts of the reported scopes, indexed in
forest preorder from zero. It must include at least one false verdict.
-}
data ScopedObservation
    = ScopedAccepted
    | ScopedRejected !(IntMap Bool)
    | ScopedInconclusive
    deriving (Eq, Show)

data ScopedForestSearchError
    = InvalidScopedForest !ScopedSolveError
    | UnknownScopedVerdict !Int
    | MissingScopedRejection
    | ConflictingScopedVerdict !Int !IntSet
    deriving (Eq, Show)

data ScopedRows = ScopedRows
    { rowScopeIndex :: !Int
    , admissibleTable :: !ScopedTable
    , confirmedRows :: !(Set IntSet)
    , rejectedRows :: !(Set IntSet)
    }

{- | Minimize retained weight over a join forest with partially observed
predicates. The input tables enumerate known admissible rows. The oracle's
local verdicts are fixed functions of the projected mask, and the whole mask
is accepted exactly when all local verdicts are true. The all-kept mask must
have passed that oracle before the search, even if it is inadmissible. The
caller is responsible for preflight and final validation.

The optimistic solve allows unobserved rows and gives the lower bound. The
pessimistic solve uses only confirmed rows and gives a feasible incumbent
when one exists. Each probe tests an optimistic minimum. A rejection rules
out at least one new row. A budget stop or an inconclusive probe returns the
bounds from the last conclusive state.
-}
searchScopedForestFromAcceptedWithBudget ::
    (Monad m) =>
    Maybe Natural ->
    IntMap Natural ->
    Forest ScopedTable ->
    (IntSet -> m ScopedObservation) ->
    m (Either ScopedForestSearchError ScopedSearchResult)
searchScopedForestFromAcceptedWithBudget limit weights forest observe =
    case validateScopedForest weights forest of
        Left err -> pure (Left (InvalidScopedForest err))
        Right () -> search 0 initial (solveConfirmed initial)
    where
        (scopeCount, initial) = mapAccumL (mapAccumL initialize) 0 forest
        initialize index table@ScopedTable {..} =
            let confirmed = Set.intersection (Set.singleton tableScope) tableAccepted
             in (index + 1, ScopedRows index table confirmed Set.empty)

        solveWith allowed = solveValidatedForest weights . map (fmap allowed)
        solveConfirmed = solveWith $ \ScopedRows {..} -> admissibleTable {tableAccepted = confirmedRows}
        solvePossible = solveWith $ \ScopedRows {..} ->
            admissibleTable {tableAccepted = tableAccepted admissibleTable `Set.difference` rejectedRows}

        search !probes evidence incumbent = case solvePossible evidence of
            Nothing -> pure (Right (ScopedSearchResult ScopedSearchInfeasible Nothing Nothing probes))
            Just candidate
                | Just accepted <- incumbent
                , scopedCost accepted == scopedCost candidate ->
                    pure (optimal probes accepted)
                | maybe False (probes >=) limit -> pure (interrupted ScopedSearchBudgetReached probes)
                | otherwise -> do
                    observation <- observe (scopedKept candidate)
                    let attempted = probes + 1
                    case observation of
                        ScopedAccepted -> pure (optimal attempted candidate)
                        ScopedInconclusive -> pure (interrupted ScopedSearchInconclusive attempted)
                        ScopedRejected verdicts -> case learn (scopedKept candidate) verdicts evidence of
                            Left err -> pure (Left err)
                            Right learned ->
                                let nextIncumbent = if or verdicts then solveConfirmed learned else incumbent
                                 in search attempted learned nextIncumbent
                where
                    interrupted status attempts =
                        Right (ScopedSearchResult status incumbent (Just (scopedCost candidate)) attempts)

        optimal probes solution =
            Right (ScopedSearchResult ScopedSearchOptimal (Just solution) (Just (scopedCost solution)) probes)

        learn kept verdicts evidence
            | Just index <- find (\i -> i < 0 || i >= scopeCount) (IntMap.keys verdicts) =
                Left (UnknownScopedVerdict index)
            | and verdicts = Left MissingScopedRejection
            | otherwise = traverse (traverse record) evidence
            where
                record local@ScopedRows {..} =
                    let row = IntSet.intersection kept (tableScope admissibleTable)
                        conflict = Left (ConflictingScopedVerdict rowScopeIndex row)
                     in case IntMap.lookup rowScopeIndex verdicts of
                            Nothing -> Right local
                            Just True
                                | Set.member row rejectedRows -> conflict
                                | otherwise -> Right local {confirmedRows = Set.insert row confirmedRows}
                            Just False
                                | Set.member row confirmedRows -> conflict
                                | otherwise -> Right local {rejectedRows = Set.insert row rejectedRows}

data BlockCursor
    = SolvedBlock !Choice
    | PendingBlock !Choice [Choice] !(Maybe Choice)

{- | Run without a probe limit and return the optimal solution or infeasibility.
An inconclusive observation is reported as 'InconclusiveBlockProbe'.
-}
searchScopedBlocksFromAccepted ::
    (Monad m) =>
    IntMap Natural ->
    [ScopedBlock] ->
    (IntSet -> m (Maybe [Bool])) ->
    m (Either ScopedSearchError (Maybe ScopedSolution))
searchScopedBlocksFromAccepted weights blocks observe = do
    result <- searchScopedBlocksFromAcceptedWithBudget Nothing weights blocks observe
    pure $ do
        outcome <- result
        case scopedSearchStatus outcome of
            ScopedSearchInconclusive -> Left InconclusiveBlockProbe
            _ -> Right (scopedSearchIncumbent outcome)

{- | Find the minimum retained weight for disjoint blocks. The all-kept edit
mask must already have received an accepting oracle verdict for every block.
The observer returns one verdict per block in input order, including when any
component rejects. A verdict depends only on that block's projected mask, and
edits outside every block may be deleted. Local admissibility is independent
of the oracle and may exclude the all-kept mask.

Each round advances one candidate per unsolved block in increasing cost order.
An accepted mask is retained in subsequent probes. If the all-kept local mask
is admissible, only strictly cheaper choices need testing. Each invocation of
the observer consumes one probe from the optional limit, including inconclusive
observations. Preflight and final validation are the caller's responsibility.

On interruption, sum the pending costs of unsolved blocks and the optimal
costs of solved blocks for the lower bound. When each block has an accepted
admissible mask, their union supplies a feasible incumbent. An inconclusive
observation leaves both bounds at the last conclusive state.
-}
searchScopedBlocksFromAcceptedWithBudget ::
    (Monad m) =>
    Maybe Natural ->
    IntMap Natural ->
    [ScopedBlock] ->
    (IntSet -> m (Maybe [Bool])) ->
    m (Either ScopedSearchError ScopedSearchResult)
searchScopedBlocksFromAcceptedWithBudget limit weights blocks observe =
    case foldM validateBlock IntSet.empty blocks of
        Left err -> pure (Left err)
        Right _ -> case traverse startBlock blocks of
            Nothing -> pure (infeasible 0)
            Just cursors -> search 0 cursors
    where
        domain = IntMap.keysSet weights
        blockCount = length blocks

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
                        then (Just (Choice fullCost blockScope), takeWhile ((< fullCost) . choiceCost) ordered)
                        else (Nothing, ordered)
                candidates = filter (blockAdmissible . choiceMask) cheaper

        search !probes cursors = case traverse solvedChoice cursors of
            Just choices ->
                let optimum = combine choices
                 in pure
                        (Right (ScopedSearchResult ScopedSearchOptimal (Just optimum) (Just (scopedCost optimum)) probes))
            Nothing
                | maybe False (probes >=) limit -> pure (interrupted ScopedSearchBudgetReached probes cursors)
                | otherwise -> do
                    observation <- observe (IntSet.unions [choiceMask (currentChoice c) | c <- cursors])
                    let attempted = probes + 1
                    case observation of
                        Nothing -> pure (interrupted ScopedSearchInconclusive attempted cursors)
                        Just verdicts
                            | length verdicts /= blockCount ->
                                pure (Left (WrongBlockVerdictCount blockCount (length verdicts)))
                            | otherwise -> case sequence (zipWith3 retire [0 ..] cursors verdicts) of
                                Left err -> pure (Left err)
                                Right next -> maybe (pure (infeasible attempted)) (search attempted) (sequence next)

        interrupted status probes cursors =
            let incumbent = combine <$> traverse acceptedChoice cursors
                lower = sum [choiceCost (currentChoice cursor) | cursor <- cursors]
             in Right (ScopedSearchResult status incumbent (Just lower) probes)

        infeasible = Right . ScopedSearchResult ScopedSearchInfeasible Nothing Nothing
        combine choices = ScopedSolution (IntSet.unions (map choiceMask choices)) (sum (map choiceCost choices))

        retire _ cursor True = Right (Just (SolvedBlock (currentChoice cursor)))
        retire i (SolvedBlock _) False = Left (RejectedSolvedBlock i)
        retire _ (PendingBlock _ remaining incumbent) False = Right (nextBlock incumbent remaining)

        nextBlock incumbent [] = SolvedBlock <$> incumbent
        nextBlock incumbent (candidate : remaining) = Just (PendingBlock candidate remaining incumbent)

        currentChoice (SolvedBlock choice) = choice
        currentChoice (PendingBlock candidate _ _) = candidate

        solvedChoice (SolvedBlock choice) = Just choice
        solvedChoice PendingBlock {} = Nothing

        acceptedChoice (SolvedBlock choice) = Just choice
        acceptedChoice (PendingBlock _ _ incumbent) = incumbent

-- Partition the masks by whether they retain the next edit. Merge the two
-- cost-ordered streams lazily so early acceptance avoids generating later rows.
masksByCost :: IntMap Natural -> [Choice]
masksByCost = IntMap.foldrWithKey addEdit [Choice 0 IntSet.empty]
    where
        addEdit edit weight rest = merge rest [Choice (cost + weight) (IntSet.insert edit kept) | Choice cost kept <- rest]
        merge [] right = right
        merge left [] = left
        merge left@(x : xs) right@(y : ys)
            | choiceCost x <= choiceCost y = x : merge xs right
            | otherwise = y : merge left ys

data Choice = Choice {choiceCost :: !Natural, choiceMask :: !IntSet}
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
    validateScopedForest weights forest
    pure (solveValidatedForest weights forest)

validateScopedForest :: IntMap Natural -> Forest ScopedTable -> Either ScopedSolveError ()
validateScopedForest weights = foldM_ (validateTree IntSet.empty) IntSet.empty
    where
        domain = IntMap.keysSet weights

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

solveValidatedForest :: IntMap Natural -> Forest ScopedTable -> Maybe ScopedSolution
solveValidatedForest weights = foldM addRoot (ScopedSolution IntSet.empty 0) . map (solveTree weights IntSet.empty)
    where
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
