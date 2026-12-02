module ReductionChecks.ScopedSearchChecks (checks) where

import Control.Monad (forM, forM_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (findIndex, sortOn, subsequences)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Tree (Forest, Tree (Node), flatten)
import Numeric.Natural (Natural)
import Occam.Reducer.Scoped (
    ScopedBlock (..),
    ScopedSearchError (..),
    ScopedSearchResult (..),
    ScopedSearchStatus (..),
    ScopedSolution (..),
    ScopedSolveError (..),
    ScopedTable (..),
    searchScopedBlocksFromAccepted,
    searchScopedBlocksFromAcceptedWithBudget,
    solveScopedForest,
 )
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

checks :: [TestTree]
checks =
    [ testCase
        "Scoped joins agree with exhaustion for every Boolean table on the edges of a path and a star"
        $ do
            let weights = IntMap.fromList [(2, 0), (5, 7), (9, 3), (12, 4)]
                tables ids = [table ids accepted | accepted <- subsequences (subsequences ids)]
                first = tables [2, 5]
                second = tables [5, 9]
            forM_ [(a, b, c) | a <- first, b <- second, c <- tables [9, 12]] $ \(a, b, c) ->
                compareWithExhaustion weights [Node a [Node b [leaf c]]]
            forM_ [(a, b, c) | a <- first, b <- second, c <- tables [5, 12]] $ \(a, b, c) ->
                compareWithExhaustion weights [Node a [leaf b, leaf c]]
    , testCase "Scoped forests solve independent blocks and treat uncovered edits as optional" $ do
        let weights = IntMap.fromList [(2, 3), (5, 2), (9, 4), (12, 6), (15, 1)]
            forest = [leaf (table [2, 5] [[2], [5], [2, 5]]), leaf (table [9, 12] [[9], [12]])]
        assertEqual
            "combine the cheapest row of each root"
            (Right (Just (ScopedSolution (IntSet.fromList [5, 9]) 6)))
            (solveScopedForest weights forest)
        assertEqual
            "the empty forest accepts the empty assignment"
            (Right (Just (ScopedSolution IntSet.empty 0)))
            (solveScopedForest weights [])
    , testCase "A join preserves all shared edits and charges their cost once" $ do
        let weights = IntMap.fromList [(0, 8), (1, 5), (2, 6), (3, 5)]
            forest =
                [ Node
                    (table [0, 1, 2] [[0], [1], [2], [0, 1, 2]])
                    [leaf (table [0, 1, 3] [[0], [1, 3], [3], [0, 1, 3]])]
                ]
        compareWithExhaustion weights forest
        assertEqual
            "retaining the same shared edit is cheaper than private edits"
            (Right (Just (ScopedSolution (IntSet.singleton 0) 8)))
            (solveScopedForest weights forest)
    , testCase "Scoped solver checks running intersection and local mask domains" $ do
        let weights = IntMap.fromList [(1, 2), (2, 3)]
            child = leaf (table [1] [[1]])
            middle = Node (table [2] [[2]]) [child]
            root = Node (table [1] [[1]]) [middle]
        assertEqual
            "an edit disappears and reappears along a path"
            (Left (DisconnectedScopedEdits (IntSet.singleton 1)))
            (solveScopedForest weights [root])
        assertEqual
            "the roots of a forest cannot share an edit"
            (Left (DisconnectedScopedEdits (IntSet.singleton 1)))
            (solveScopedForest weights [child, child])
        assertEqual
            "scope outside edit domain"
            (Left (UnknownScopedEdits (IntSet.singleton 3)))
            (solveScopedForest weights [leaf (table [3] [[]])])
        assertEqual
            "accepting row outside scope"
            (Left (MaskOutsideScope (IntSet.singleton 2)))
            (solveScopedForest weights [leaf (table [1] [[2]])])
        assertEqual
            "empty-scope contradiction"
            (Right Nothing)
            (solveScopedForest weights [leaf (table [] [])])
    , testCase "Synchronized scoped search matches exhaustive minima and the slowest local search" $ do
        let weights = IntMap.fromList [(2, 1), (5, 2), (9, 1), (12, 2), (17, 10)]
            domains = map IntSet.fromList [[2, 5], [9, 12]]
            blocks = [ScopedBlock domain (const True) | domain <- domains]
            cost = sum . IntMap.restrictKeys weights
            masks = map IntSet.fromDistinctAscList . subsequences . IntSet.toAscList
            tables domain =
                [Set.insert domain (Set.fromList other) | other <- subsequences (filter (/= domain) (masks domain))]
        forM_ (traverse tables domains) $ \accepting -> do
            queries <- newIORef []
            let verdicts kept = zipWith (\domain table' -> Set.member (IntSet.intersection domain kept) table') domains accepting
                observe kept = modifyIORef' queries (kept :) >> pure (Just (verdicts kept))
                localRounds domain table' =
                    let cheaper = sortOn cost (filter (/= domain) (masks domain))
                     in maybe (length cheaper) (+ 1) (findIndex (`Set.member` table') cheaper)
                expectedRounds = foldl' max 0 (zipWith localRounds domains accepting)
            expectedCost <-
                case [cost kept | kept <- masks (IntMap.keysSet weights), and (verdicts kept)] of
                    [] -> assertFailure "expected at least one globally acceptable subset" >> pure 0
                    (c : cs) -> pure (foldl' min c cs)
            result <- searchScopedBlocksFromAccepted weights blocks observe
            observed <- readIORef queries
            case result of
                Right (Just solution) -> do
                    assertEqual "globally minimum retained cost" expectedCost (scopedCost solution)
                    assertBool "globally acceptable" (and (verdicts (scopedKept solution)))
                    assertBool "unconstrained edit removed" (IntSet.notMember 17 (scopedKept solution))
                _ -> assertFailure (show result)
            assertEqual "one round per trial of the slowest block" expectedRounds (length observed)
            bounds <- forM [0 .. expectedRounds] $ \budget -> do
                writeBudgetQueries <- newIORef (0 :: Int)
                let cappedObserve kept = modifyIORef' writeBudgetQueries (+ 1) >> pure (Just (verdicts kept))
                    expectedStatus = if budget == expectedRounds then ScopedSearchOptimal else ScopedSearchBudgetReached
                limited <-
                    searchScopedBlocksFromAcceptedWithBudget (Just (fromIntegral budget)) weights blocks cappedObserve
                calls <- readIORef writeBudgetQueries
                case limited of
                    Right (ScopedSearchResult status (Just solution) (Just lower) probes) -> do
                        assertEqual "stop at the cap unless proven optimal" expectedStatus status
                        assertEqual "attempt count" budget calls
                        assertEqual "reported probe count" (fromIntegral calls) probes
                        assertBool "known admissible incumbent" (and (verdicts (scopedKept solution)))
                        assertEqual "incumbent cost" (cost (scopedKept solution)) (scopedCost solution)
                        assertBool
                            "the bounds contain the true optimum"
                            (lower <= expectedCost && expectedCost <= scopedCost solution)
                        case status of
                            ScopedSearchOptimal ->
                                assertEqual "exact result closes the gap" (expectedCost, expectedCost) (lower, scopedCost solution)
                            _ -> pure ()
                        pure (lower, scopedCost solution)
                    _ -> assertFailure (show limited)
            forM_ (zip bounds (drop 1 bounds)) $ \((lo, hi), (nextLo, nextHi)) ->
                assertBool "the certified interval can only narrow" (lo <= nextLo && nextHi <= hi)
    , testCase "Synchronized scoped search lazily reaches cheap masks in a wide block" $ do
        let weights = IntMap.fromDistinctAscList [(i, fromIntegral i) | i <- [1 .. 80]]
            blocks = [ScopedBlock (IntMap.keysSet weights) (const True)]
        queries <- newIORef []
        result <- searchScopedBlocksFromAccepted weights blocks $ \kept -> do
            modifyIORef' queries (kept :)
            pure (Just [not (IntSet.null kept)])
        assertEqual "cheapest nonempty mask" (Right (Just (ScopedSolution (IntSet.singleton 1) 1))) result
        readIORef queries
            >>= assertEqual "exactly the two cheapest masks" [IntSet.singleton 1, IntSet.empty]
    , testCase "Synchronized scoped search respects local constraints and the known full mask" $ do
        let weights = IntMap.fromList [(1, 0), (2, 4)]
            zero = ScopedBlock (IntSet.singleton 1) (const True)
            emptyOnly = ScopedBlock (IntSet.singleton 2) IntSet.null
        queries <- newIORef []
        let observe kept = modifyIORef' queries (kept :) >> pure (Just [True, False])
        result <- searchScopedBlocksFromAccepted weights [zero, emptyOnly] observe
        assertEqual "an inadmissible full mask cannot rescue an exhausted block" (Right Nothing) result
        readIORef queries
            >>= assertEqual "a known tied minimum is fixed from the start" [IntSet.singleton 1]
        solved <- searchScopedBlocksFromAccepted weights [zero] (const (assertFailure "already optimal"))
        assertEqual
            "zero-cost known solution needs no probe"
            (Right (Just (ScopedSolution (IntSet.singleton 1) 0)))
            solved
    , testCase "Synchronized scoped search detects invalid blocks and observations" $ do
        let weights = IntMap.fromList [(1, 0), (2, 1)]
            block edit = ScopedBlock (IntSet.singleton edit) (const True)
            search = searchScopedBlocksFromAccepted weights
            unexpected = const (assertFailure "invalid blocks should be rejected before probing")
        search [block 1, block 1] unexpected
            >>= assertEqual "overlapping blocks" (Left (OverlappingBlockEdits (IntSet.singleton 1)))
        search [block 3] unexpected
            >>= assertEqual "unknown edit" (Left (UnknownBlockEdits (IntSet.singleton 3)))
        search [block 2] (const (pure Nothing))
            >>= assertEqual "inconclusive probe" (Left InconclusiveBlockProbe)
        search [block 2] (const (pure (Just [True, False])))
            >>= assertEqual "invalid verdict count" (Left (WrongBlockVerdictCount 1 2))
        search [block 1, block 2] (const (pure (Just [False, True])))
            >>= assertEqual "a solved block's projection is pinned" (Left (RejectedSolvedBlock 0))
    , testCase "Interrupted scoped search combines local acceptances from a globally rejected round" $ do
        let weights = IntMap.fromDistinctAscList (zip [0 ..] [1 .. 9])
            third = ScopedBlock (IntSet.fromList [6, 7, 8]) (IntSet.member 7)
            blocks = [ScopedBlock (IntSet.fromList ids) (const True) | ids <- [[0, 1, 2], [3, 4, 5]]] ++ [third]
            firstRound = IntSet.singleton 7
            result =
                ScopedSearchResult
                    ScopedSearchBudgetReached
                    (Just (ScopedSolution (IntSet.fromList [3, 4, 5, 7]) 23))
                    (Just 12)
                    1
            observe kept = pure (if kept == firstRound then Just [True, False, True] else Nothing)
        limited <- searchScopedBlocksFromAcceptedWithBudget (Just 1) weights blocks observe
        assertEqual "sum of confirmed masks and next possible costs" (Right result) limited
        unknown <- searchScopedBlocksFromAcceptedWithBudget Nothing weights blocks observe
        assertEqual
            "an inconclusive round preserves both bounds and counts as a probe"
            (Right result {scopedSearchStatus = ScopedSearchInconclusive, scopedSearchProbes = 2})
            unknown
    , testCase "Interrupted scoped search can certify just a lower bound" $ do
        let weights = IntMap.singleton 1 4
            blocks = [ScopedBlock (IntSet.singleton 1) IntSet.null]
            search budget = searchScopedBlocksFromAcceptedWithBudget (Just budget) weights blocks
        zero <- search 0 (const (assertFailure "a zero cap must not invoke the oracle"))
        assertEqual
            "an inadmissible full mask cannot serve as the incumbent"
            (Right (ScopedSearchResult ScopedSearchBudgetReached Nothing (Just 0) 0))
            zero
        exhausted <- search 1 (const (pure (Just [False])))
        assertEqual
            "infeasibility at the cap has no cost bounds"
            (Right (ScopedSearchResult ScopedSearchInfeasible Nothing Nothing 1))
            exhausted
        exact <- search 1 (const (pure (Just [True])))
        assertEqual
            "optimality established at the cap takes precedence"
            (Right (ScopedSearchResult ScopedSearchOptimal (Just (ScopedSolution IntSet.empty 0)) (Just 0) 1))
            exact
    ]

compareWithExhaustion :: IntMap Natural -> Forest ScopedTable -> IO ()
compareWithExhaustion weights forest = do
    let localTables = concatMap flatten forest
        feasible kept =
            all
                (\local -> Set.member (IntSet.intersection kept (tableScope local)) (tableAccepted local))
                localTables
        cost = sum . IntMap.restrictKeys weights
        masks = map IntSet.fromDistinctAscList (subsequences (IntMap.keys weights))
        bestCost = listToMaybe (sortOn id (map cost (filter feasible masks)))
    actual <- either (assertFailure . show) pure (solveScopedForest weights forest)
    assertEqual "minimum feasible cost" bestCost (scopedCost <$> actual)
    forM_ actual $ \solution -> do
        assertBool "reconstructed mask is feasible" (feasible (scopedKept solution))
        assertEqual
            "reconstructed mask has the returned cost"
            (scopedCost solution)
            (cost (scopedKept solution))

table :: [Int] -> [[Int]] -> ScopedTable
table ids accepted = ScopedTable (IntSet.fromList ids) (Set.fromList (map IntSet.fromList accepted))

leaf :: ScopedTable -> Tree ScopedTable
leaf local = Node local []
