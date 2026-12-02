module ReductionChecks.ScopedSearchChecks (checks) where

import Control.Monad (forM_)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (sortOn, subsequences)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Tree (Forest, Tree (Node), flatten)
import Numeric.Natural (Natural)
import Occam.Reducer.Scoped (
    ScopedSolution (..),
    ScopedSolveError (..),
    ScopedTable (..),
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
