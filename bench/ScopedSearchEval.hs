-- | Compare scalar and complete scoped observations from an external process.
module ScopedSearchEval (runScopedSearchEval, runScopedProbe) where

import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, minimumBy, nub, sortOn, subsequences, transpose)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), die, exitWith)
import System.Process (readProcessWithExitCode)

data Fixture = Fixture
    { name :: !String
    , colors :: ![Int]
    , weights :: ![Int]
    , scopes :: ![([Int], [Bool] -> Bool)]
    , admissible :: !(IntSet -> Bool)
    }

fixtures :: [Fixture]
fixtures =
    [ Fixture
        "disjoint"
        (concat (replicate 3 [0, 1, 2]))
        [1 .. 9]
        [ ([0, 1, 2], \m -> m == [True, True, True] || m == [False, False, False])
        , ([3, 4, 5], or)
        , ([6, 7, 8], \m -> m == [True, True, True] || m == [False, True, False])
        ]
        (IntSet.member 7)
    , Fixture
        "star"
        (0 : replicate 6 1)
        (replicate 7 1)
        [([0, i], \m -> m == [True, True] || m == [False, i /= 2]) | i <- [1 .. 6]]
        (const True)
    ]

runScopedProbe :: String -> String -> String -> IO ()
runScopedProbe fixtureName protocol bits = do
    fixture <- maybe (die "Unknown scoped fixture") pure (find ((== fixtureName) . name) fixtures)
    unless (length bits == length (weights fixture) && all (`elem` ("01" :: String)) bits) $
        die "Invalid edit mask"
    let kept = IntSet.fromDistinctAscList [i | (i, '1') <- zip [0 ..] bits]
        verdicts = [check (project kept scope) | (scope, check) <- scopes fixture]
    case protocol of
        "vector" -> putStrLn (encodeBits verdicts)
        "scalar" -> pure ()
        _ -> die "Unknown observation protocol"
    exitWith (if and verdicts then ExitSuccess else ExitFailure 1)

runScopedSearchEval :: FilePath -> IO ()
runScopedSearchEval output = do
    exe <- getExecutablePath
    reports <- forM fixtures $ \fixture -> do
        let scopeColors = map (colors fixture !!)
        unless (all (\(scope, _) -> let c = scopeColors scope in c == nub c) (scopes fixture)) $
            die "Invalid scoped coloring"
        vector <- observeRun exe fixture "vector" recoverVector
        let scalarSearch = if name fixture == "disjoint" then recoverDisjoint else searchScalar
        scalar <- observeRun exe fixture "scalar" scalarSearch
        unless (cost fixture (fst vector) == cost fixture (fst scalar)) $
            die "Scalar and vector costs disagree"
        pure (object ["fixture" .= name fixture, "scalar" .= snd scalar, "vector" .= snd vector])
    LBS.writeFile output (encode reports)

type Observe = IntSet -> IO (Bool, [Bool])
type Search = Fixture -> Observe -> [Bool] -> IO (IntSet, Double)

observeRun :: FilePath -> Fixture -> String -> Search -> IO (IntSet, Value)
observeRun exe fixture protocol search = do
    runStart <- getMonotonicTimeNSec
    metrics <- newIORef (0 :: Int, 0 :: Int, 0 :: Int, 0 :: Double)
    let domain = IntSet.fromDistinctAscList [0 .. length (weights fixture) - 1]
        observe kept = do
            start <- getMonotonicTimeNSec
            (exit, out, err) <-
                readProcessWithExitCode
                    exe
                    ["--scoped-probe", name fixture, protocol, encodeBits (project kept (IntSet.toAscList domain))]
                    ""
            end <- getMonotonicTimeNSec
            accepted <- case exit of
                ExitSuccess -> pure True
                ExitFailure 1 | null err -> pure False
                _ -> die ("Scoped oracle failed: " ++ err)
            verdicts <- case protocol of
                "scalar" | null out -> pure []
                "vector"
                    | [line] <- lines out
                    , length line == length (scopes fixture)
                    , all (`elem` ("01" :: String)) line
                    , let results = map (== '1') line
                    , and results == accepted ->
                        pure results
                _ -> die "Incomplete or inconsistent scoped observation"
            modifyIORef' metrics $ \(calls, bytes, rejected, elapsed) ->
                (calls + 1, bytes + length out, rejected + fromEnum (not accepted), elapsed + seconds start end)
            pure (accepted, verdicts)
    (initialAccepted, initialVector) <- observe domain
    unless initialAccepted (die "Scoped preflight failed")
    (kept, localSeconds) <- search fixture observe initialVector
    (validated, _) <- observe kept
    unless (validated && admissible fixture kept) (die "Scoped result failed validation")
    (calls, bytes, rejected, elapsed) <- readIORef metrics
    runEnd <- getMonotonicTimeNSec
    pure
        ( kept
        , object
            [ "physical_calls" .= calls
            , "rejections" .= rejected
            , "response_bytes" .= bytes
            , "oracle_seconds" .= elapsed
            , "total_seconds" .= seconds runStart runEnd
            , "local_solve_seconds" .= localSeconds
            , "retained_ids" .= IntSet.toAscList kept
            , "cost" .= cost fixture kept
            ]
        )

recoverVector :: Search
recoverVector fixture observe initial = do
    let colorIds = nub (colors fixture)
        toMask enabled = IntSet.fromDistinctAscList [i | (i, c) <- zip [0 ..] (colors fixture), IntSet.member c enabled]
        probes = map toMask (subsets colorIds)
    observations <- forM probes $ \kept ->
        if kept == domainOf fixture then pure initial else snd <$> observe kept
    let table scope = (scope,) . Map.fromList . zip (map (`project` scope) probes)
        tables = zipWith table (map fst (scopes fixture)) (transpose observations)
    unless (all (\(scope, entries) -> Map.size entries == 2 ^ length scope) tables) $
        die "Color probes did not cover every local assignment"
    solve fixture tables

recoverDisjoint :: Search
recoverDisjoint fixture observe _ = do
    let domain = domainOf fixture
    tables <- forM (scopes fixture) $ \(scope, _) -> do
        let allLocal = IntSet.fromList scope
            outside = domain `IntSet.difference` allLocal
        entries <- forM (subsets scope) $ \kept -> do
            accepted <- if kept == allLocal then pure True else fst <$> observe (IntSet.union outside kept)
            pure (project kept scope, accepted)
        pure (scope, Map.fromList entries)
    solve fixture tables

solve :: Fixture -> [([Int], Map.Map [Bool] Bool)] -> IO (IntSet, Double)
solve fixture tables = do
    start <- getMonotonicTimeNSec
    let feasible kept =
            admissible fixture kept
                && all (\(scope, table) -> Map.lookup (project kept scope) table == Just True) tables
    kept <-
        evaluate
            ( minimumBy
                (comparing (cost fixture))
                (filter feasible (subsets (IntSet.toAscList (domainOf fixture))))
            )
    end <- getMonotonicTimeNSec
    pure (kept, seconds start end)

searchScalar :: Search
searchScalar fixture observe _ = do
    start <- getMonotonicTimeNSec
    let domain = domainOf fixture
        candidates = sortOn (cost fixture) (filter (admissible fixture) (subsets (IntSet.toAscList domain)))
        firstAccepted [] = pure domain
        firstAccepted (kept : rest)
            | kept == domain = pure domain
            | otherwise = do
                (accepted, _) <- observe kept
                if accepted then pure kept else firstAccepted rest
    _ <- evaluate (length candidates)
    end <- getMonotonicTimeNSec
    kept <- firstAccepted candidates
    pure (kept, seconds start end)

domainOf :: Fixture -> IntSet
domainOf = IntSet.fromDistinctAscList . zipWith const [0 ..] . weights

cost :: Fixture -> IntSet -> Int
cost fixture kept = sum [w | (i, w) <- zip [0 ..] (weights fixture), IntSet.member i kept]

subsets :: [Int] -> [IntSet]
subsets = map IntSet.fromList . subsequences

project :: IntSet -> [Int] -> [Bool]
project kept = map (`IntSet.member` kept)

encodeBits :: [Bool] -> String
encodeBits = map (\b -> if b then '1' else '0')

seconds :: (Integral a) => a -> a -> Double
seconds start end = fromIntegral (end - start) / 1.0e9
