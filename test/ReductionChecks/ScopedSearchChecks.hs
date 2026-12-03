module ReductionChecks.ScopedSearchChecks (checks) where

import Control.Monad (forM, forM_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (findIndex, sortOn, subsequences)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Tree (Forest, Tree (Node), flatten)
import Numeric.Natural (Natural)
import Occam.Reducer.Scoped (
    ScopedBlock (..),
    ScopedForestSearchError (..),
    ScopedObservation (..),
    ScopedSearchError (..),
    ScopedSearchResult (..),
    ScopedSearchStatus (..),
    ScopedSolution (..),
    ScopedSolveError (..),
    ScopedTable (..),
    scopedCoveringMasks,
    searchScopedBlocksFromAccepted,
    searchScopedBlocksFromAcceptedWithBudget,
    searchScopedForestFromAcceptedWithBudget,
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
    , testCase "Overlapping search matches exhaustive optima and tight bounds at every cap" $ do
        let weights = IntMap.fromList [(2, 2), (5, 0), (9, 3), (12, 4), (17, 8)]
            allRows ids = table ids (subsequences ids)
            first = allRows [2, 5]
            second = allRows [5, 9]
            path = [Node first [Node second [leaf (allRows [9, 12])]]]
            star = [Node first [leaf second, leaf (allRows [5, 12])]]
        forM_ [path, star] $ \forest ->
            forM_ [False, True] $ \complete -> compareForestSearch weights forest complete
    , testCase "Overlapping search combines local acceptances and keeps bounds on an inconclusive probe" $ do
        let weights = IntMap.fromList [(1, 5), (2, 2), (3, 3), (4, 1)]
            forest =
                [ Node
                    (table [1, 2] [[2], [1, 2]])
                    [leaf (table [2, 3, 4] [[2], [2, 3], [2, 4], [2, 3, 4]])]
                ]
            observe kept
                | kept == IntSet.singleton 2 = pure (ScopedRejected (IntMap.fromList [(0, True), (1, False)]))
                | otherwise = pure ScopedInconclusive
            expected =
                ScopedSearchResult
                    ScopedSearchBudgetReached
                    (Just (ScopedSolution (IntSet.fromList [2, 3, 4]) 6))
                    (Just 3)
                    1
        searchScopedForestFromAcceptedWithBudget (Just 1) weights forest observe
            >>= assertEqual "confirmed rows join to give a better incumbent" (Right expected)
        searchScopedForestFromAcceptedWithBudget Nothing weights forest observe
            >>= assertEqual
                "the next attempted probe leaves the interval unchanged"
                (Right expected {scopedSearchStatus = ScopedSearchInconclusive, scopedSearchProbes = 2})
    , testCase "Overlapping search validates its forest and sparse rejection reports" $ do
        let weights = IntMap.singleton 1 4
            search = searchScopedForestFromAcceptedWithBudget Nothing weights
            invalid = [Node (table [1] [[]]) [Node (table [] [[]]) [leaf (table [1] [[]])]]]
            forest = [Node (table [] [[]]) [leaf (table [1] [[], [1]])]]
        search invalid (const (assertFailure "invalid join forest should be rejected before probing"))
            >>= assertEqual
                "running intersection"
                (Left (InvalidScopedForest (DisconnectedScopedEdits (IntSet.singleton 1))))
        search forest (const (pure (ScopedRejected (IntMap.singleton 2 False))))
            >>= assertEqual "out-of-range scope ID" (Left (UnknownScopedVerdict 2))
        search forest (const (pure (ScopedRejected IntMap.empty)))
            >>= assertEqual "a nonempty set of witnesses is required" (Left MissingScopedRejection)
        search forest (const (pure (ScopedRejected (IntMap.singleton 1 True))))
            >>= assertEqual "at least one witness must reject" (Left MissingScopedRejection)
        search forest (const (pure (ScopedRejected (IntMap.singleton 0 False))))
            >>= assertEqual
                "the preflight already accepted the empty-scope row"
                (Left (ConflictingScopedVerdict 0 IntSet.empty))
    , testCase "Overlapping search handles inadmissible preflight and empty forests" $ do
        let weights = IntMap.singleton 1 4
            forest = [leaf (table [1] [[]])]
            search budget = searchScopedForestFromAcceptedWithBudget (Just budget) weights
            unexpected = const (assertFailure "the oracle should not be invoked")
        search 0 forest unexpected
            >>= assertEqual
                "initial lower bound without a feasible incumbent"
                (Right (ScopedSearchResult ScopedSearchBudgetReached Nothing (Just 0) 0))
        search 1 forest (const (pure (ScopedRejected (IntMap.singleton 0 False))))
            >>= assertEqual
                "all admissible candidates are excluded"
                (Right (ScopedSearchResult ScopedSearchInfeasible Nothing Nothing 1))
        search 0 [] unexpected
            >>= assertEqual
                "empty forest is vacuously accepted"
                (Right (ScopedSearchResult ScopedSearchOptimal (Just (ScopedSolution IntSet.empty 0)) (Just 0) 0))
    , testCase "Scoped covering masks recover every local row for mixed-width scopes" $ do
        let scopes = map IntSet.fromList [[], [2, 5, 9], [5, 12], [23], [5, 12], [9, 23]]
            probes = scopedCoveringMasks scopes
        assertEqual "reuse the all-kept preflight" (Just (IntSet.unions scopes)) (listToMaybe probes)
        assertEqual
            "duplicate scopes do not affect scheduling"
            probes
            (scopedCoveringMasks (Set.toList (Set.fromList scopes)))
        assertEqual "no scopes need no probes" [] (scopedCoveringMasks [])
        checkCoverage scopes probes
    , testCase "Scoped covering masks avoid enumerating colors on dense pairs" $ do
        let edits = [0 .. 63]
            scopes = [IntSet.fromDistinctAscList [i, j] | i <- edits, j <- edits, i < j]
            probes = scopedCoveringMasks scopes
        assertBool "far fewer probes than assignments to 64 colors" (length probes < length edits)
        checkCoverage scopes probes
    ]

checkCoverage :: [IntSet.IntSet] -> [IntSet.IntSet] -> IO ()
checkCoverage scopes probes = do
    assertEqual "no repeated probes" (length probes) (Set.size (Set.fromList probes))
    forM_ scopes $ \scope ->
        assertEqual
            "all projected rows occur"
            (Set.fromList (map IntSet.fromDistinctAscList (subsequences (IntSet.toAscList scope))))
            (Set.fromList (map (IntSet.intersection scope) probes))

compareForestSearch :: IntMap Natural -> Forest ScopedTable -> Bool -> IO ()
compareForestSearch weights forest complete = forM_ (traverse possibleTables locals) $ \truth -> do
    let verdicts kept = zipWith (Set.member . project kept) locals truth
        rejectionCount = sum (zipWith (\local rows -> Set.size (tableAccepted local) - Set.size rows) locals truth)
        lookUp kept localChoices unknown =
            and
                [Map.findWithDefault unknown (index, project kept local) localChoices | (index, local) <- indexed]
        bestCost allows = listToMaybe (sortOn id [cost kept | kept <- masks, allows kept])
        expectedBound localChoices unknown = bestCost (\kept -> lookUp kept localChoices unknown)
        run budget = do
            probes <- newIORef []
            let observe kept = do
                    let vector = IntMap.fromDistinctAscList (zip [0 ..] (verdicts kept))
                        witnesses = IntMap.filter not vector
                        observation
                            | IntMap.null witnesses = ScopedAccepted
                            | complete = ScopedRejected vector
                            | otherwise =
                                ScopedRejected (maybe IntMap.empty (uncurry IntMap.singleton) (IntMap.lookupMin witnesses))
                    modifyIORef' probes ((kept, observation) :)
                    pure observation
            result <- searchScopedForestFromAcceptedWithBudget budget weights forest observe
            attempts <- reverse <$> readIORef probes
            pure (result, attempts)
    optimum <-
        maybe (assertFailure "the accepted all-kept mask is missing") pure (bestCost (and . verdicts))
    (full, attempts) <- run Nothing
    let total = length attempts
    assertBool "one fresh rejecting row per rejecting call" (total <= rejectionCount + 1)
    assertEqual
        "no global assignment is probed twice"
        total
        (Set.size (Set.fromList (map fst attempts)))
    case full of
        Right (ScopedSearchResult ScopedSearchOptimal (Just solution) (Just lower) _) -> do
            assertEqual "unlimited optimum" (optimum, optimum) (lower, scopedCost solution)
            assertBool "unlimited solution is feasible" (and (verdicts (scopedKept solution)))
        _ -> assertFailure (show full)
    forM_ [0 .. total] $ \budget -> do
        (result, observed) <- run (Just (fromIntegral budget))
        let record prior (kept, observation) =
                case observation of
                    ScopedAccepted -> recordVector prior kept (IntMap.fromDistinctAscList [(i, True) | (i, _) <- indexed])
                    ScopedRejected reported -> recordVector prior kept reported
                    ScopedInconclusive -> prior
            recordVector prior kept reported =
                Map.union
                    ( Map.fromList
                        [ ((i, project kept local), answer) | (i, local) <- indexed, Just answer <- [IntMap.lookup i reported]
                        ]
                    )
                    prior
            known = foldl' record (record Map.empty (IntMap.keysSet weights, ScopedAccepted)) observed
        assertEqual "deterministic cap and probe order" (take budget attempts) observed
        case result of
            Right (ScopedSearchResult status (Just solution) lower probes) -> do
                assertEqual
                    "budget or proven optimum"
                    (if budget == total then ScopedSearchOptimal else ScopedSearchBudgetReached)
                    status
                assertEqual "probe count" (fromIntegral budget) probes
                assertEqual "tight optimistic bound" (expectedBound known True) lower
                assertEqual "tight pessimistic bound" (expectedBound known False) (Just (scopedCost solution))
                assertBool "returned incumbent is feasible" (and (verdicts (scopedKept solution)))
                assertEqual "returned incumbent cost" (cost (scopedKept solution)) (scopedCost solution)
            _ -> assertFailure (show result)
    where
        locals = concatMap flatten forest
        indexed = zip [0 ..] locals
        masks = map IntSet.fromDistinctAscList (subsequences (IntMap.keys weights))
        cost = sum . IntMap.restrictKeys weights
        project kept local = IntSet.intersection kept (tableScope local)
        possibleTables ScopedTable {..} =
            [ Set.insert tableScope (Set.fromList rows)
            | rows <- subsequences (Set.toList (Set.delete tableScope tableAccepted))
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
