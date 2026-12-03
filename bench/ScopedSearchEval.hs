-- | Compare scalar, partial, and complete scoped observations from an external process.
module ScopedSearchEval (runScopedSearchEval, runScopedProbe) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, unless)
import Control.Monad.Trans.State.Strict (StateT (..))
import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, findIndex, sortOn, subsequences, transpose, uncons)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Tree (Forest, Tree (Node), flatten)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric.Natural (Natural)
import Occam.Reducer.Scoped (
    ScopedBlock (..),
    ScopedObservation (..),
    ScopedSearchResult (..),
    ScopedSearchStatus (..),
    ScopedSolution (..),
    ScopedTable (..),
    scopedCoveringMasks,
    searchScopedBlocksFromAcceptedWithBudget,
    searchScopedForestFromAcceptedWithBudget,
    solveScopedForest,
 )
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), die, exitWith)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data Scope = Scope
    { scopeEdits :: !IntSet
    , scopeOracle :: !(IntSet -> Bool)
    , scopeAdmissible :: !(IntSet -> Bool)
    }

data Fixture = Fixture
    { name :: !String
    , colors :: !(IntMap Int)
    , weights :: !(IntMap Natural)
    , scopes :: !(Forest Scope)
    , scalarSearch :: !(Maybe Search)
    , expectedCost :: !Natural
    }

fixtures :: [Fixture]
fixtures =
    [ Fixture
        "disjoint"
        (indexed (concat (replicate 3 [0, 1, 2])))
        (indexed [1 .. 9])
        [ leaf (scope [0, 1, 2] (\kept -> IntSet.null kept || IntSet.size kept == 3))
        , leaf (scope [3, 4, 5] (not . IntSet.null))
        , leaf
            ( (scope [6, 7, 8] (\kept -> IntSet.size kept == 3 || kept == IntSet.singleton 7))
                { scopeAdmissible = IntSet.member 7
                }
            )
        ]
        (Just searchDisjoint)
        12
    , Fixture
        "star"
        (indexed (0 : replicate 6 1))
        (indexed (replicate 7 1))
        [Node (edge 1) [leaf (edge i) | i <- [2 .. 6]]]
        (Just searchScalar)
        5
    , Fixture
        "disjoint-300"
        (indexed (concat (replicate 100 [0, 1, 2])))
        (indexed (replicate 300 1))
        [leaf (scope [i, i + 1, i + 2] (not . IntSet.null)) | i <- [0, 3 .. 297]]
        (Just searchDisjoint)
        100
    , Fixture
        "path-1000"
        (indexed (concat (replicate 500 [0, 1])))
        (indexed (replicate 1000 1))
        (foldr (\i children -> [Node (scope [i, i + 1] (not . IntSet.null)) children]) [] [0 .. 998])
        Nothing
        -- The 500 disjoint edges (0,1), (2,3), ... each require one endpoint.
        -- Keeping all odd IDs attains that bound.
        500
    ]
    where
        indexed = IntMap.fromDistinctAscList . zip [0 ..]
        leaf local = Node local []
        scope ids oracle = Scope (IntSet.fromDistinctAscList ids) oracle (const True)
        edge i = scope [0, i] $ \kept ->
            let leafKept = IntSet.member i kept
             in if IntSet.member 0 kept then leafKept else leafKept == (i /= 2)

runScopedProbe :: String -> String -> String -> IO ()
runScopedProbe fixtureName protocol bits = do
    fixture <- maybe (die "Unknown scoped fixture") pure (find ((== fixtureName) . name) fixtures)
    let domain = IntMap.keys (weights fixture)
    unless (length bits == length domain && all (`elem` ("01" :: String)) bits) $
        die "Invalid edit mask"
    let kept = IntSet.fromDistinctAscList [i | (i, '1') <- zip domain bits]
        verdicts = [scopeOracle local (project local kept) | local <- allScopes fixture]
    case protocol of
        "vector" -> putStrLn (encodeBits verdicts)
        "witness" -> mapM_ print (findIndex not verdicts)
        "scalar" -> pure ()
        _ -> die "Unknown observation protocol"
    exitWith (if and verdicts then ExitSuccess else ExitFailure 1)

runScopedSearchEval :: FilePath -> IO ()
runScopedSearchEval output = do
    exe <- getExecutablePath
    reports <- forM fixtures $ \fixture -> do
        let locals = allScopes fixture
        forM_ locals $ \local -> do
            let ids = scopeEdits local
                localColors = IntMap.restrictKeys (colors fixture) ids
            unless
                ( IntMap.keysSet localColors == ids
                    && IntSet.size (IntSet.fromList (IntMap.elems localColors)) == IntSet.size ids
                )
                $ die "Invalid scoped coloring"
        vector <- observeRun exe fixture "vector" (recoverVector coloringMasks)
        covering <- observeRun exe fixture "vector" (recoverVector coveringMasks)
        scalar <- traverse (observeRun exe fixture "scalar") (scalarSearch fixture)
        forestWitness <- observeRun exe fixture "witness" (searchForest Nothing)
        forestVector <- observeRun exe fixture "vector" (searchForest Nothing)
        forestWitnessBudgeted <- observeRun exe fixture "witness" (searchForest (Just 1))
        forestVectorBudgeted <- observeRun exe fixture "vector" (searchForest (Just 1))
        (blockVector, budgeted) <-
            if disjointScopes locals
                then do
                    complete <- observeRun exe fixture "vector" (searchBlockVector Nothing)
                    limited <- observeRun exe fixture "vector" (searchBlockVector (Just 1))
                    pure (Just complete, Just limited)
                else pure (Nothing, Nothing)
        unless (cost fixture (fst vector) == expectedCost fixture) $
            die ("Vector cost disagrees with the known optimum for " ++ name fixture)
        forM_ scalar $ \(kept, _) ->
            unless (cost fixture kept == cost fixture (fst vector)) $
                die "Scalar and vector costs disagree"
        forM_ blockVector $ \(kept, _) ->
            unless (cost fixture kept == cost fixture (fst vector)) $
                die "Synchronized block search and complete tables disagree"
        unless (cost fixture (fst covering) == cost fixture (fst vector)) $
            die "Covering-array recovery and coloring recovery disagree"
        forM_ [forestWitness, forestVector] $ \(kept, _) ->
            unless (cost fixture kept == cost fixture (fst vector)) $
                die "On-demand forest search and complete tables disagree"
        pure $
            object
                [ "fixture" .= name fixture
                , "edit_count" .= IntMap.size (weights fixture)
                , "scope_count" .= length locals
                , "scalar" .= fmap snd scalar
                , "vector" .= snd vector
                , "covering_vector" .= snd covering
                , "block_vector" .= fmap snd blockVector
                , "block_vector_budget_1" .= fmap snd budgeted
                , "forest_witness" .= snd forestWitness
                , "forest_vector" .= snd forestVector
                , "forest_witness_budget_1" .= snd forestWitnessBudgeted
                , "forest_vector_budget_1" .= snd forestVectorBudgeted
                ]
    LBS.writeFile output (encode reports)

type Observe = IntSet -> IO (Bool, IntMap Bool)
type Search = Fixture -> Observe -> IntMap Bool -> IO (IntSet, Double, [Pair])

observeRun :: FilePath -> Fixture -> String -> Search -> IO (IntSet, Value)
observeRun exe fixture protocol search = do
    runStart <- getMonotonicTimeNSec
    metrics <- newIORef (0 :: Int, 0 :: Int, 0 :: Int, 0 :: Double)
    let domain = IntMap.keysSet (weights fixture)
        scopeCount = length (allScopes fixture)
        observe kept = do
            start <- getMonotonicTimeNSec
            (exit, out, err) <-
                readProcessWithExitCode
                    exe
                    [ "--scoped-probe"
                    , name fixture
                    , protocol
                    , encodeBits [IntSet.member i kept | i <- IntSet.toAscList domain]
                    ]
                    ""
            end <- getMonotonicTimeNSec
            accepted <- case exit of
                ExitSuccess -> pure True
                ExitFailure 1 | null err -> pure False
                _ -> die ("Scoped oracle failed: " ++ err)
            verdicts <- case protocol of
                "scalar" | null out -> pure IntMap.empty
                "witness"
                    | accepted && null out -> pure IntMap.empty
                    | not accepted
                    , [line] <- lines out
                    , Just index <- readMaybe line
                    , index >= 0 && index < scopeCount ->
                        pure (IntMap.singleton index False)
                "vector"
                    | [line] <- lines out
                    , length line == scopeCount
                    , all (`elem` ("01" :: String)) line
                    , let results = map (== '1') line
                    , and results == accepted ->
                        pure (IntMap.fromDistinctAscList (zip [0 ..] results))
                _ -> die "Incomplete or inconsistent scoped observation"
            modifyIORef' metrics $ \(calls, bytes, rejected, elapsed) ->
                (calls + 1, bytes + length out, rejected + fromEnum (not accepted), elapsed + seconds start end)
            pure (accepted, verdicts)
    (initialAccepted, initialVector) <- observe domain
    unless initialAccepted (die "Scoped preflight failed")
    (kept, localSeconds, searchEvidence) <- search fixture observe initialVector
    (validated, _) <- observe kept
    unless (validated && admissible fixture kept) (die "Scoped result failed validation")
    (calls, bytes, rejected, elapsed) <- readIORef metrics
    runEnd <- getMonotonicTimeNSec
    pure
        ( kept
        , object $
            [ "physical_calls" .= calls
            , "rejections" .= rejected
            , "response_bytes" .= bytes
            , "oracle_seconds" .= elapsed
            , "total_seconds" .= seconds runStart runEnd
            , "local_solve_seconds" .= localSeconds
            , "retained_ids" .= IntSet.toAscList kept
            , "cost" .= cost fixture kept
            ]
                ++ searchEvidence
        )

coloringMasks :: Fixture -> [IntSet]
coloringMasks fixture = map toMask (subsets colorIds)
    where
        colorIds = IntSet.fromList (IntMap.elems (colors fixture))
        toMask enabled = IntMap.keysSet (IntMap.filter (`IntSet.member` enabled) (colors fixture))

coveringMasks :: Fixture -> [IntSet]
coveringMasks fixture = map (IntSet.union outside) (scopedCoveringMasks localScopes)
    where
        localScopes = map scopeEdits (allScopes fixture)
        outside = IntMap.keysSet (weights fixture) `IntSet.difference` IntSet.unions localScopes

recoverVector :: (Fixture -> [IntSet]) -> Search
recoverVector plan fixture observe initial = do
    planStart <- getMonotonicTimeNSec
    let probes = plan fixture
        domain = IntMap.keysSet (weights fixture)
    _ <- evaluate (sum (map IntSet.size probes))
    planEnd <- getMonotonicTimeNSec
    observations <- forM probes $ \kept ->
        if kept == domain then pure initial else snd <$> observe kept
    let attach local = StateT $ \columns -> do
            (verdicts, rest) <- uncons columns
            pure ((local, verdicts), rest)
    case runStateT (traverse (traverse attach) (scopes fixture)) (transpose (map IntMap.elems observations)) of
        Just (observed, []) -> do
            tables <- traverse (traverse (recoverTable probes)) observed
            (kept, solveSeconds, evidence) <- solve fixture tables
            pure (kept, solveSeconds, ("plan_seconds" .= seconds planStart planEnd) : evidence)
        _ -> die "Scoped observations do not match the declared forest"

recoverTable :: [IntSet] -> (Scope, [Bool]) -> IO ScopedTable
recoverTable probes (local, verdicts) = do
    let rows =
            Map.fromListWith
                Set.union
                [(project local kept, Set.singleton verdict) | (kept, verdict) <- zip probes verdicts]
    unless (toInteger (Map.size rows) == 2 ^ IntSet.size (scopeEdits local)) $
        die "Scoped probes did not cover every local assignment"
    unless (all ((== 1) . Set.size) rows) $
        die "A scoped check changed verdict with its local assignment fixed"
    pure (ScopedTable (scopeEdits local) (Map.keysSet (Map.filterWithKey accepted rows)))
    where
        accepted kept verdictsForMask = scopeAdmissible local kept && Set.member True verdictsForMask

searchDisjoint :: Search
searchDisjoint fixture observe _ = do
    let locals = allScopes fixture
        domain = IntMap.keysSet (weights fixture)
    unless (disjointScopes locals) $
        die "Blockwise scalar search requires disjoint scopes"
    results <- forM locals $ \local -> do
        let localDomain = scopeEdits local
            outside = domain `IntSet.difference` localDomain
        searchCheapest fixture observe localDomain outside (scopeAdmissible local)
    pure (IntSet.unions (map fst results), sum (map snd results), [])

searchBlockVector :: Maybe Natural -> Search
searchBlockVector budget fixture observe _ =
    measureScopedSearch budget fixture observe $ \tracked ->
        searchScopedBlocksFromAcceptedWithBudget
            budget
            (weights fixture)
            blocks
            (fmap (Just . IntMap.elems . snd) . tracked)
    where
        blocks = [ScopedBlock (scopeEdits local) (scopeAdmissible local) | local <- allScopes fixture]

searchForest :: Maybe Natural -> Search
searchForest budget fixture observe _ =
    measureScopedSearch budget fixture observe $ \tracked ->
        searchScopedForestFromAcceptedWithBudget budget (weights fixture) tables (fmap verdict . tracked)
    where
        tables = map (fmap admissibleTable) (scopes fixture)
        admissibleTable local =
            ScopedTable
                (scopeEdits local)
                (Set.fromList (filter (scopeAdmissible local) (subsets (scopeEdits local))))
        verdict (True, _) = ScopedAccepted
        verdict (False, reported) = ScopedRejected reported

measureScopedSearch ::
    (Show e) =>
    Maybe Natural ->
    Fixture ->
    Observe ->
    (Observe -> IO (Either e ScopedSearchResult)) ->
    IO (IntSet, Double, [Pair])
measureScopedSearch budget fixture observe run = do
    start <- getMonotonicTimeNSec
    observationTime <- newIORef 0
    let tracked mask = do
            before <- getMonotonicTimeNSec
            verdicts <- observe mask
            after <- getMonotonicTimeNSec
            modifyIORef' observationTime (+ (after - before))
            pure verdicts
    result <- run tracked
    evidence <- either (die . show) evaluate result
    solution <-
        maybe (die "Budgeted scoped search has no incumbent") evaluate (scopedSearchIncumbent evidence)
    end <- getMonotonicTimeNSec
    observed <- readIORef observationTime
    let optimum = expectedCost fixture
        lower = scopedSearchLowerBound evidence
        probes = scopedSearchProbes evidence
        status = scopedSearchStatus evidence
        budgetReached = status == ScopedSearchBudgetReached && budget == Just probes
    unless (maybe False (<= optimum) lower && optimum <= scopedCost solution) $
        die "Scoped search bounds do not contain the known optimum"
    unless (status == ScopedSearchOptimal || budgetReached) $
        die ("Unexpected scoped search status: " ++ show status)
    pure
        ( scopedKept solution
        , seconds start (end - observed)
        ,
            [ "search_status" .= show status
            , "search_probes" .= probes
            , "lower_bound" .= lower
            ]
        )

solve :: Fixture -> Forest ScopedTable -> IO (IntSet, Double, [Pair])
solve fixture tables = do
    start <- getMonotonicTimeNSec
    solution <- requireSolution (solveScopedForest (weights fixture) tables)
    end <- getMonotonicTimeNSec
    unless (scopedCost solution == cost fixture (scopedKept solution)) $
        die "Scoped solution cost disagrees with its retained edits"
    pure (scopedKept solution, seconds start end, [])

requireSolution :: (Show e) => Either e (Maybe ScopedSolution) -> IO ScopedSolution
requireSolution = \case
    Left err -> die ("Invalid scoped search: " ++ show err)
    Right Nothing -> die "No admissible accepted mask in scoped search"
    Right (Just solution) -> evaluate solution

searchScalar :: Search
searchScalar fixture observe _ = do
    (kept, elapsed) <-
        searchCheapest fixture observe (IntMap.keysSet (weights fixture)) IntSet.empty (admissible fixture)
    pure (kept, elapsed, [])

-- The first accepted candidate is optimal within the declared domain.
searchCheapest :: Fixture -> Observe -> IntSet -> IntSet -> (IntSet -> Bool) -> IO (IntSet, Double)
searchCheapest fixture observe domain outside allowed = do
    start <- getMonotonicTimeNSec
    let candidates = sortOn (cost fixture) (filter allowed (subsets domain))
        firstAccepted [] = die "No admissible accepted mask in scalar search"
        firstAccepted (kept : rest)
            | kept == domain = pure domain
            | otherwise = do
                accepted <- fst <$> observe (IntSet.union outside kept)
                if accepted then pure kept else firstAccepted rest
    _ <- evaluate (length candidates)
    end <- getMonotonicTimeNSec
    kept <- firstAccepted candidates
    pure (kept, seconds start end)

allScopes :: Fixture -> [Scope]
allScopes = concatMap flatten . scopes

disjointScopes :: [Scope] -> Bool
disjointScopes locals = sum (map IntSet.size domains) == IntSet.size (IntSet.unions domains)
    where
        domains = map scopeEdits locals

admissible :: Fixture -> IntSet -> Bool
admissible fixture kept = all (\local -> scopeAdmissible local (project local kept)) (allScopes fixture)

project :: Scope -> IntSet -> IntSet
project local = IntSet.intersection (scopeEdits local)

cost :: Fixture -> IntSet -> Natural
cost fixture = sum . IntMap.restrictKeys (weights fixture)

subsets :: IntSet -> [IntSet]
subsets = map IntSet.fromDistinctAscList . subsequences . IntSet.toAscList

encodeBits :: [Bool] -> String
encodeBits = map (\b -> if b then '1' else '0')

seconds :: (Integral a) => a -> a -> Double
seconds start end = fromIntegral (end - start) / 1.0e9
