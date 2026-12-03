module ReductionChecks.ExactSearchChecks (checks) where

import Control.Monad (forM, forM_, when)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find, sort, sortOn, subsequences)
import Data.Set qualified as Set
import Data.Text.Encoding (encodeUtf8)
import Occam.Certificate (missingDefinitionCertificate)
import Occam.Core (OracleOutcome (..))
import Occam.Oracle.Sqlite (generateSqliteContractTimeout, sqliteContractOracle)
import Occam.Parser (
    ParsedSQL (..),
    SQLDialect (SQLite),
    StatementUnit (..),
    defaultParseOptions,
    parseSQL,
 )
import Occam.Pool (closeOraclePool)
import Occam.Reducer (
    ReductionEvidence (..),
    cutRemovedStatementInts,
    parseStatementsFast,
    statementIdsInt,
 )
import Occam.Reducer.Exact (
    ExactSearchResult (..),
    ExactSearchStatus (..),
    RejectionCertificate (..),
    exactStatementAuditEvidence,
    matchesCertificate,
    searchExactAcceptedStatements,
    searchExactFromAccepted,
    searchExactFromIncumbent,
 )
import ReductionChecks.Support (outcomePool)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

checks :: [TestTree]
checks =
    [ testCase "Exact search agrees with exhaustion for every three-edit Boolean oracle" $ do
        let weights = IntMap.fromList [(2, 3), (7, 1), (11, 2)]
            domain = IntMap.keysSet weights
            masks = subsets domain
            patterns =
                sortOn (\c -> IntSet.size (certificateKeep c) + IntSet.size (certificateDelete c)) $
                    [ RejectionCertificate keep deleted
                    | keep <- masks
                    , deleted <- subsets (domain `IntSet.difference` keep)
                    ]
            cost kept = sum (IntMap.restrictKeys weights kept)
        forM_ (subsequences (filter (/= domain) masks)) $ \accepted -> do
            let isAccepted mask = mask == domain || mask `elem` accepted
                certificate rejected = find (provesRejection rejected) patterns
                provesRejection rejected candidate =
                    matchesCertificate candidate rejected
                        && not (any isAccepted (filter (matchesCertificate candidate) masks))
            expected <-
                requireMinimum "expected at least one accepted mask" [cost mask | mask <- masks, isAccepted mask]
            forM_ [certificate, const Nothing] $ \explain -> do
                calls <- newIORef []
                let oracle mask = do
                        modifyIORef' calls (mask :)
                        pure (if isAccepted mask then OracleAccepted else OracleRejected)
                result <- searchExactFromAccepted Nothing weights oracle explain
                observed <- readIORef calls
                assertEqual "conclusive search" ExactOptimal (exactStatus result)
                assertBool "result accepted" (isAccepted (exactKept result))
                assertEqual "same weight as exhaustive optimum" expected (cost (exactKept result))
                assertEqual "no repeated probes" (length observed) (Set.size (Set.fromList observed))
    , testCase "Exact search can cross a single-deletion fixed point" $ do
        let weights = IntMap.fromList [(1, 1), (2, 2), (3, 5)]
            domain = IntMap.keysSet weights
            anchor = IntSet.singleton 3
            oracle kept = pure (if kept == domain || kept == anchor then OracleAccepted else OracleRejected)
            explain _ = Just (RejectionCertificate IntSet.empty anchor)
        certified <- searchExactFromAccepted Nothing weights oracle explain
        exactVerdicts <- searchExactFromAccepted Nothing weights oracle (const Nothing)
        assertEqual "joint deletion reaches the optimum" anchor (exactKept certified)
        assertEqual
            "both methods establish optimality"
            (ExactOptimal, ExactOptimal)
            (exactStatus certified, exactStatus exactVerdicts)
        assertEqual "one width-one certificate learned" [1] (exactCertificateWidths certified)
        assertBool
            "certificate reduces the proof search"
            (exactSolverNodes certified < exactSolverNodes exactVerdicts)
        assertBool
            "certificate also saves oracle probes"
            (exactProbes certified < exactProbes exactVerdicts)
    , testCase "Exact search preserves a smaller incumbent and can reintroduce an original edit" $ do
        let weights = IntMap.fromList [(1, 9), (2, 4), (3, 1)]
            incumbent = IntSet.singleton 1
            better = IntSet.singleton 3
            oracle kept = pure (if kept == better || kept == incumbent then OracleAccepted else OracleRejected)
        limited <- searchExactFromIncumbent (Just 1) weights incumbent oracle (const Nothing)
        assertEqual
            "interruption returns the accepted seed"
            (ExactNodeBudgetReached, incumbent)
            (exactStatus limited, exactKept limited)
        result <- searchExactFromIncumbent Nothing weights incumbent oracle (const Nothing)
        assertEqual
            "an edit outside the seed remains available"
            (ExactOptimal, better)
            (exactStatus result, exactKept result)
    , testCase "Exact search falls back on unusable certificates" $ do
        let weights = IntMap.fromList [(10, 1), (20, 2)]
            onlyAccepted = IntSet.singleton 10
            oracle kept = pure (if IntSet.isSubsetOf onlyAccepted kept then OracleAccepted else OracleRejected)
            unusable =
                [ RejectionCertificate IntSet.empty IntSet.empty
                , RejectionCertificate onlyAccepted onlyAccepted
                , RejectionCertificate IntSet.empty (IntSet.singleton 999)
                ]
        forM_ unusable $ \certificate -> do
            result <- searchExactFromAccepted Nothing weights oracle (const (Just certificate))
            assertEqual
                "unusable evidence retained only as an exact rejection"
                1
                (exactFallbackRejections result)
            assertEqual "optimal candidate still found" onlyAccepted (exactKept result)
    , testCase "Exact search preserves the incumbent on budget and inconclusive outcomes" $ do
        let weights = IntMap.fromList [(1, 1), (2, 1)]
            domain = IntMap.keysSet weights
        budget <- searchExactFromAccepted (Just 2) weights (const (pure OracleRejected)) (const Nothing)
        assertEqual
            "budget counts work across oracle probes"
            (ExactNodeBudgetReached, domain, 2, 1)
            (exactStatus budget, exactKept budget, exactSolverNodes budget, exactProbes budget)
        unknown <-
            searchExactFromAccepted
                Nothing
                weights
                (const (pure OracleInconclusive))
                (const (error "inconclusive probe cannot produce a certificate"))
        assertEqual
            "inconclusive probe preserves the accepted input"
            (ExactOracleInconclusive, domain, 0)
            (exactStatus unknown, exactKept unknown, exactFallbackRejections unknown)
    , testCase "Indexed exact rendering matches source surgery on every proper subset" $ do
        let sql = encodeUtf8 "-- 前言\r\nSELECT 'α'; SELECT 22; -- second\r\nSELECT 333;\nSELECT 'ω'; -- end"
        (_, units) <- parseStatementsFast Nothing SQLite sql
        let statements = map unitStatement units
            domain = statementIdsInt statements
            expected = [cutRemovedStatementInts sql statements kept | kept <- subsets domain, kept /= domain]
        assertEqual "all four statements parsed" 4 (length statements)
        observed <- newIORef []
        pool <- outcomePool $ \bytes -> do
            modifyIORef' observed (bytes :)
            pure OracleRejected
        (candidate, result) <- searchExactAcceptedStatements Nothing pool sql statements (const Nothing)
        closeOraclePool pool
        assertEqual
            "exhaustion preserves every original byte"
            (sql, ExactOptimal)
            (candidate, exactStatus result)
        assertEqual "each retained subset preserves its source bytes" (sort expected) . sort
            =<< readIORef observed
    , testCase "Exact statement search probes each retained-count combination for identical extents" $ do
        let copies = 6
            annotatedCopies = 7
            sql =
                "-- preamble\n"
                    <> BS.concat (replicate copies "SELECT 1;\n")
                    <> BS.concat (replicate annotatedCopies "SELECT 1; -- annotated\n")
            oracle bytes = pure (if bytes == sql then OracleAccepted else OracleRejected)
        (_, units) <- parseStatementsFast Nothing SQLite sql
        pool <- outcomePool oracle
        (candidate, result) <-
            searchExactAcceptedStatements Nothing pool sql (map unitStatement units) (const Nothing)
        closeOraclePool pool
        assertEqual
            "irreducible source is still optimal"
            (sql, ExactOptimal)
            (candidate, exactStatus result)
        assertEqual
            "only the distinct smaller outputs were probed"
            (fromIntegral ((copies + 1) * (annotatedCopies + 1) - 1))
            (exactProbes result)
    , testCase "A certificate that requires a later copy also keeps earlier identical extents" $ do
        let extent = "SELECT 1;\n"
            sql = extent <> extent <> extent <> extent
            wanted = extent <> extent <> extent
            oracle bytes = pure (if BS.length bytes >= BS.length wanted then OracleAccepted else OracleRejected)
        (_, units) <- parseStatementsFast Nothing SQLite sql
        let statements = map unitStatement units
            domain = statementIdsInt statements
            explain kept =
                Just . RejectionCertificate IntSet.empty . IntSet.fromList . take 2 . IntSet.toDescList $
                    domain `IntSet.difference` kept
        pool <- outcomePool oracle
        (candidate, result) <- searchExactAcceptedStatements Nothing pool sql statements explain
        closeOraclePool pool
        assertEqual
            "the byte minimum needs three copies"
            (wanted, ExactOptimal, 2)
            (candidate, exactStatus result, exactProbes result)
    , testCase "A deferred branch waits for its full cost when a pin forces extra copies" $ do
        let extent = "SELECT 1;\n"
            alternative = "SELECT 9999 AS answer;\n"
            sql = BS.concat (replicate 4 extent) <> alternative
            oracle bytes =
                pure $
                    if alternative `BS.isInfixOf` bytes || BS.length bytes >= 3 * BS.length extent
                        then OracleAccepted
                        else OracleRejected
            explain _ = Just (RejectionCertificate IntSet.empty (IntSet.fromList [3, 4, 5]))
        (_, units) <- parseStatementsFast Nothing SQLite sql
        pool <- outcomePool oracle
        (candidate, result) <-
            searchExactAcceptedStatements Nothing pool sql (map unitStatement units) explain
        closeOraclePool pool
        assertEqual
            "the alternative is cheaper than three copies even though its pin is heavier"
            (alternative, ExactOptimal, 2)
            (candidate, exactStatus result, exactProbes result)
    , testCase "Exact native SQLite search uses a sound missing-definition certificate" $ do
        let sql =
                "-- preamble\nCREATE TABLE t(v INT);\nINSERT INTO t VALUES (1);\n"
                    <> "INSERT INTO t VALUES (2);\nSELECT sum(v) AS total FROM t;\nCREATE TABLE unused(v INT);\n"
        parsed <- parseSQL (defaultParseOptions SQLite) sql >>= either (assertFailure . show) pure
        contract <- generateSqliteContractTimeout 2000000 sql >>= either (assertFailure . show) pure
        let units = parsedUnits parsed
            statements = map unitStatement units
            domain = statementIdsInt statements
            render = cutRemovedStatementInts sql statements
            oracle = sqliteContractOracle contract
            explain = missingDefinitionCertificate units
        outcomes <- forM (subsets domain) $ \kept -> do
            outcome <- oracle (render kept)
            pure (kept, outcome)
        let certificates = [certificate | (kept, _) <- outcomes, Just certificate <- [explain kept]]
        assertBool "native certifier issued missing-definition evidence" (not (null certificates))
        forM_ certificates $ \certificate ->
            forM_ outcomes $ \(kept, outcome) ->
                when
                    (matchesCertificate certificate kept)
                    (assertEqual "every matching native completion rejects" OracleRejected outcome)
        expected <-
            requireMinimum
                "expected at least one accepted subset"
                [BS.length (render kept) | (kept, OracleAccepted) <- outcomes]
        pool <- outcomePool oracle
        (candidate, result) <- searchExactAcceptedStatements Nothing pool sql statements explain
        closeOraclePool pool
        assertEqual "native search establishes optimality" ExactOptimal (exactStatus result)
        assertEqual "weighted search matches exhaustive byte minimum" expected (BS.length candidate)
        assertBool "search used native certificates" (2 `elem` exactCertificateWidths result)
        (_, reparsed) <- parseStatementsFast Nothing SQLite candidate
        let auditEvidence = exactStatementAuditEvidence sql statements candidate (map unitStatement reparsed) result
        assertEqual
            "unchanged deletion boundaries permit audit reuse"
            (Just (ReductionEvidence candidate True))
            auditEvidence
        assertEqual
            "incompatible boundaries require an audit"
            Nothing
            (exactStatementAuditEvidence sql statements candidate (map unitStatement (drop 1 reparsed)) result)
    ]

subsets :: IntSet -> [IntSet]
subsets = map IntSet.fromList . subsequences . IntSet.toAscList

requireMinimum :: (Ord a, Num a) => String -> [a] -> IO a
requireMinimum label = \case
    [] -> assertFailure label >> pure 0
    (x : xs) -> pure (foldl' min x xs)
