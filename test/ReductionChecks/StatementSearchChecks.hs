module ReductionChecks.StatementSearchChecks (checks) where

import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar)
import Data.Aeson (Value (Number))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (elemIndex, tails)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Core (
    BarrierScope (GlobalScope),
    OracleOutcome (..),
    ResultStatement (..),
    ScopedBarrier (barrierScope),
    SemanticFacts (factBarriers),
    Statement (stmtId),
    StatementId (..),
 )
import Occam.Dependency (DependencyGraph (..), analyzeStatements)
import Occam.Facts (StatementUnit (..))
import Occam.Logger (
    LogConfig (logMinLevel),
    LogLevel (LevelDebug),
    Logger (..),
    defaultLogConfig,
    nullLogger,
 )
import Occam.Oracle (OracleObservationDetails (..), observationOutcome)
import Occam.Oracle.Inline (newResultTraceTracker, prepareResultOracleWithTrace)
import Occam.Oracle.Sqlite (generateSqliteContract, sqliteContractOracle)
import Occam.Parser (ParsedSQL (..), SQLDialect (..), defaultParseOptions, parseSQL)
import Occam.Pool (withPredicatePool)
import Occam.Proposals (
    DeletionProposalGroup (..),
    GroupProposalPlan (..),
    extractDeletionProposalPlan,
    isNoncontiguousIn,
 )
import Occam.Reducer (
    ReductionConfig (..),
    ReductionResult (..),
    ReductionStage (..),
    StageEvent (..),
    StatementSearchPolicy (..),
    closureDdmin,
    defaultReductionConfigFor,
    evidenceAuditMinimal,
    reduceSQLWithConfig,
    reduceSQLWithEvidence,
    reduceSQLWithResultSlicing,
    reduceSQLWithResultTrace,
    statementDdminWithOrder,
    statementRanked,
 )
import ReductionChecks.Support (outcomePool, predicatePool)
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

checks :: [TestTree]
checks =
    [ testCase "Disabling candidate caching also disables DDMin's prior verdict reuse" $ do
        let repeated = "SELECT 1;"
            sql = BS.concat (replicate 4 repeated)
            runs enableCache = do
                seen <- newIORef []
                withPredicatePool
                    1
                    enableCache
                    (\candidate -> modifyIORef' seen (candidate :) >> pure (candidate == sql))
                    $ \pool -> do
                        reduced <- statementDdminWithOrder StatementRanked SQLite pool sql
                        assertEqual "no proper subset passes" sql reduced
                length . filter (== repeated) <$> readIORef seen
        cached <- runs True
        uncached <- runs False
        assertEqual "the exact singleton is evaluated once with caching" 1 cached
        assertBool "the same singleton may be evaluated again without caching" (uncached > cached)
    , testCase "Bisect leaves singleton deletions to the statement audit after a failed split" $ do
        let sql = BSC.unlines ["SELECT 1;", "SELECT 2;", "SELECT 3;", "SELECT 4;"]
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionGroupProposals = False
                    , reductionClosure = False
                    }
            accepts candidate = all (`BSC.isInfixOf` candidate) ["SELECT 1;", "SELECT 4;"]
        searchPool <- predicatePool accepts
        coarse <- statementDdminWithOrder StatementBisect SQLite searchPool sql
        assertEqual "both coarse complements rejected" sql coarse
        pipelinePool <- predicatePool accepts
        reduced <- reduceSQLWithConfig config nullLogger pipelinePool sql
        assertEqual "audit removes the two middle statements" "SELECT 1;\nSELECT 4;\n" reduced
    , testCase "Same-named unused table is not a false dependency" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE needed (id INT);"
                    , "CREATE TABLE unrelated (id INT);"
                    , "SELECT needed.id FROM needed;"
                    ]
        result <- parseSQL (defaultParseOptions SQLite) sql
        case result of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right parsed -> do
                let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                    dependencies = Map.findWithDefault Set.empty (StatementId 3) (graphEdges graph)
                assertBool "query should depend on its referenced table" (Set.member (StatementId 1) dependencies)
                assertBool
                    "query must not depend on an unrelated table with the same column name"
                    (Set.notMember (StatementId 2) dependencies)
    , testCase "Configured SQL dialect changes dependency closure" $ do
        pool <- predicatePool (BSC.isInfixOf "SELECT id")
        let sql = BSC.pack "CREATE TABLE \"MiXeD\" (id INT);\nSELECT id FROM \"mixed\";\n"
            config dialect =
                (defaultReductionConfigFor dialect)
                    { reductionSlicing = False
                    , reductionClosure = True
                    , reductionIntraStatement = False
                    , reductionUnrestricted = False
                    , reductionAudit = False
                    }
        postgres <- reduceSQLWithConfig (config PostgreSQL) nullLogger pool sql
        sqlite <- reduceSQLWithConfig (config SQLite) nullLogger pool sql
        assertEqual
            "PostgreSQL quoted identifiers retain case"
            (BSC.pack "SELECT id FROM \"mixed\";\n")
            postgres
        assertEqual "SQLite folds quoted identifiers for closure" sql sqlite
    , testCase "An edgeless closure replays unrestricted search only after a shrink" $ do
        let sql = "SELECT 1;\nSELECT 2;\nSELECT 3;\nSELECT 4;\n"
            smaller = "SELECT 3;\nSELECT 4;\n"
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionGroupProposals = False
                    , reductionUnrestricted = True
                    }
            run accepts expected expectedFallbacks = do
                pool <- predicatePool accepts
                stages <- newIORef []
                let report (StageStarted stage) = modifyIORef' stages (stage :)
                    report _ = pure ()
                ReductionResult reduced evidence <- reduceSQLWithEvidence report config nullLogger pool sql
                started <- readIORef stages
                assertEqual "reduced bytes" expected reduced
                assertBool "statement audit still runs" (StageStatementAudit `elem` started)
                assertEqual "unrestricted search stage count" expectedFallbacks $
                    length (filter (== StageUnrestrictedFallback) started)
                assertBool "audit evidence remains available" (maybe False evidenceAuditMinimal evidence)
        run (== sql) sql 0
        run (\candidate -> candidate == sql || candidate == smaller) smaller 1
    , testCase "Disabling unrestricted search does not disable the statement audit" $ do
        let sql = "SELECT 1;\nSELECT 2;\nSELECT 3;\nSELECT 4;\n"
            smaller = "SELECT 3;\nSELECT 4;\n"
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionGroupProposals = False
                    , reductionUnrestricted = False
                    }
        pool <- predicatePool (\candidate -> candidate == sql || candidate == smaller)
        stages <- newIORef []
        let report (StageStarted stage) = modifyIORef' stages (stage :)
            report _ = pure ()
        ReductionResult reduced evidence <- reduceSQLWithEvidence report config nullLogger pool sql
        started <- readIORef stages
        assertEqual "reduced bytes" smaller reduced
        assertBool
            "statement audit still runs without unrestricted search"
            (StageStatementAudit `elem` started)
        assertBool "no unrestricted fallback stage runs" (StageUnrestrictedFallback `notElem` started)
        assertBool "audit evidence remains available" (maybe False evidenceAuditMinimal evidence)
    , testCase "An unchanged globally fenced slice tries unrestricted deletion before closure" $ do
        let sql = "CREATE TABLE noise (id INT); SELECT frobnicate(1);"
            config = (defaultReductionConfigFor SQLite) {reductionUnrestricted = True}
        pool <- predicatePool (BSC.isInfixOf "SELECT frobnicate(1)")
        stages <- newIORef []
        let report (StageStarted stage) = modifyIORef' stages (stage :)
            report _ = pure ()
        _ <- reduceSQLWithEvidence report config nullLogger pool sql
        started <- reverse <$> readIORef stages
        assertEqual
            "ordinary deletion should get the first search window after slicing"
            [StageSlicing, StageUnrestrictedFallback, StageClosureSearch]
            (take 3 started)
    , testCase "Result slicing tries the observed statement before other candidates" $ do
        let sql = "CREATE TABLE noise (x INT);SELECT 42 AS answer;CREATE TABLE tail (x INT);"
            expected = "SELECT 42 AS answer;"
            config = defaultReductionConfigFor SQLite
            locate bytes = pure (if bytes == sql then Just (ResultStatement 3 1) else Nothing)
        candidates <- newIORef []
        pool <- outcomePool $ \candidate -> do
            modifyIORef' candidates (candidate :)
            pure (if expected `BSC.isInfixOf` candidate then OracleAccepted else OracleRejected)
        _ <- reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool sql
        attempted <- reverse <$> readIORef candidates
        assertEqual
            "the first candidate is the backward slice of the result statement"
            [sql, expected]
            (take 2 attempted)
    , testCase "Group proposals reuse result evidence only for the same SQL" $ do
        let original = "CREATE TABLE noise (x INT);SELECT 42;"
            sliced = "SELECT 42;"
            run slicing expected lookups = do
                observed <- newIORef []
                let locate bytes = do
                        modifyIORef' observed (bytes :)
                        pure (Just (if bytes == original then ResultStatement 2 1 else ResultStatement 1 0))
                    config =
                        (defaultReductionConfigFor SQLite)
                            { reductionSlicing = slicing
                            , reductionEarlyReject = False
                            , reductionAudit = False
                            }
                pool <- predicatePool (\bytes -> bytes == original || bytes == expected)
                ReductionResult reduced _ <-
                    reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool original
                assertEqual "reduced SQL" expected reduced
                assertEqual "result lookups in order" lookups . reverse =<< readIORef observed
        run False original [original]
        run True original [original]
        -- Reobserve the accepted slice for groups, then start a fresh iteration.
        run True sliced [original, sliced, sliced]
    , testCase "A relaxed global slice requires oracle acceptance" $ do
        let sql = "CREATE TABLE noise (x INT);SELECT frobnicate(1);"
            proposal = "SELECT frobnicate(1);"
            config = (defaultReductionConfigFor SQLite) {reductionUnrestricted = True}
            locate bytes = pure (if bytes == sql then Just (ResultStatement 2 1) else Nothing)
            run acceptsProposal = do
                candidates <- newIORef []
                pool <- outcomePool $ \candidate -> do
                    modifyIORef' candidates (candidate :)
                    pure $
                        if candidate == sql || (acceptsProposal && candidate == proposal)
                            then OracleAccepted
                            else OracleRejected
                ReductionResult result _ <-
                    reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool sql
                attempted <- reverse <$> readIORef candidates
                assertEqual "relaxed slice is the first proposal" [sql, proposal] (take 2 attempted)
                pure result
        assertEqual "accepted proposal is used" proposal =<< run True
        assertEqual "rejected proposal is discarded" sql =<< run False
    , testCase "Rejected relaxed slice retries with opaque roots" $ do
        let primary = "SELECT frobnicate(1);"
            retry = "SELECT frobnicate(2);" <> primary
            sql = "CREATE TABLE noise (x INT);" <> retry
            config = (defaultReductionConfigFor SQLite) {reductionUnrestricted = True}
            locate bytes = pure (if bytes == sql then Just (ResultStatement 3 2) else Nothing)
        attempts <- newIORef []
        pool <- outcomePool $ \candidate -> do
            modifyIORef' attempts (candidate :)
            pure (if candidate == sql || candidate == retry then OracleAccepted else OracleRejected)
        ReductionResult reduced _ <-
            reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool sql
        tested <- reverse <$> readIORef attempts
        assertEqual "the retry retains the opaque producer" retry reduced
        assertEqual "both proposals are independently checked" [sql, primary, retry] (take 3 tested)
    , testCase "Stable config does not relax global barriers during slicing" $ do
        let sql = "CREATE TABLE noise (x INT);SELECT frobnicate(1);"
            proposal = "SELECT frobnicate(1);"
            locate bytes = pure (if bytes == sql then Just (ResultStatement 2 1) else Nothing)
            -- Isolate slicing: no group proposals, no audit, closure on the
            -- fenced graph cannot shrink either, so only relaxed slicing
            -- (unrestricted=True) can accept the cross-barrier proposal.
            baseConfig =
                (defaultReductionConfigFor SQLite)
                    { reductionGroupProposals = False
                    , reductionAudit = False
                    }
            run cfg = do
                pool <- predicatePool (\candidate -> candidate == sql || candidate == proposal)
                ReductionResult reduced _ <-
                    reduceSQLWithResultSlicing locate (const (pure ())) cfg nullLogger pool sql
                pure reduced
        stable <- run baseConfig {reductionUnrestricted = False}
        assertEqual "stable config keeps the fenced slice intact" sql stable
        balanced <- run baseConfig {reductionUnrestricted = True}
        assertEqual "unrestricted config accepts the relaxed slice" proposal balanced
    , testCase "Prefix slice cannot displace a smaller accepted seed" $ do
        let create = "CREATE TABLE t(x INT);"
            noise = "CREATE TABLE noise(x INT);"
            earlier = "SELECT x FROM t;"
            seed = "SELECT 1000;"
            prefix = "SELECT 0;" <> create <> noise <> earlier
            sql = prefix <> seed
            config = defaultReductionConfigFor SQLite
            locate bytes = pure (if bytes == sql then Just (ResultStatement 5 4) else Nothing)
        attempts <- newIORef []
        pool <- outcomePool $ \candidate -> do
            modifyIORef' attempts (candidate :)
            pure
                (if candidate `elem` [sql, seed, prefix, create <> earlier] then OracleAccepted else OracleRejected)
        ReductionResult result _ <-
            reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool sql
        tested <- readIORef attempts
        assertEqual "the smaller accepted seed survives" seed result
        assertBool "the prefix is observed" (prefix `elem` tested)
        assertBool
            "the larger slice is skipped even if it would accept"
            ((create <> earlier) `notElem` tested)
    , testCase "Accepted seed can dominate the entire prefix search" $ do
        let earlier = "CREATE TABLE noise(x INT);"
            seed = "SELECT 1;"
            sql = earlier <> seed
            config = defaultReductionConfigFor SQLite
            locate bytes = pure (if bytes == sql then Just (ResultStatement 2 1) else Nothing)
        attempts <- newIORef []
        pool <- outcomePool $ \candidate -> do
            modifyIORef' attempts (candidate :)
            pure (if candidate `elem` [sql, seed, earlier] then OracleAccepted else OracleRejected)
        ReductionResult result _ <-
            reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool sql
        tested <- readIORef attempts
        assertEqual "the accepted seed survives" seed result
        assertBool "the prefix cannot improve it" (earlier `notElem` tested)
    , testCase "Unaligned result statement metadata follows the last-statement search" $ do
        let sql = "CREATE TABLE noise (x INT);SELECT 42 AS answer;CREATE TABLE tail (x INT);"
            expected = "SELECT 42 AS answer;"
            config = defaultReductionConfigFor SQLite
            run location = do
                candidates <- newIORef []
                pool <- outcomePool $ \candidate -> do
                    modifyIORef' candidates (candidate :)
                    pure (if expected `BSC.isInfixOf` candidate then OracleAccepted else OracleRejected)
                let locate bytes = pure (if bytes == sql then location else Nothing)
                ReductionResult reduced _ <-
                    reduceSQLWithResultSlicing locate (const (pure ())) config nullLogger pool sql
                trace <- reverse <$> readIORef candidates
                pure (reduced, trace)
        baseline@(reduced, trace) <- run Nothing
        assertEqual "the expected query survives" expected reduced
        assertEqual "the last statement is tested first" [sql, "CREATE TABLE tail (x INT);"] (take 2 trace)
        wrongCount <- run (Just (ResultStatement 4 1))
        assertEqual "an in-range ordinal with a mismatched count is ignored" baseline wrongCount
        wrongOrdinal <- run (Just (ResultStatement 3 3))
        assertEqual "an out-of-range ordinal is ignored" baseline wrongOrdinal
        negativeOrdinal <- run (Just (ResultStatement 3 (-1)))
        assertEqual "a negative ordinal is ignored" baseline negativeOrdinal
    , testCase "A global barrier discovered during graph construction prioritizes unrestricted search" $ do
        let sql =
                BSC.unlines
                    [ "CREATE SCHEMA a;"
                    , "CREATE SCHEMA b;"
                    , "CREATE TABLE a.t (x INT);"
                    , "CREATE TABLE b.t (x INT);"
                    , "DROP TABLE t;"
                    , "SELECT x FROM b.t;"
                    ]
            config =
                (defaultReductionConfigFor PostgreSQL)
                    { reductionSlicing = False
                    , reductionUnrestricted = True
                    }
        parsed <- parseSQL (defaultParseOptions PostgreSQL) sql
        case parsed of
            Left err -> assertFailure (show err)
            Right result -> do
                let graph = analyzeStatements (parsedInitialSession result) (parsedUnits result)
                assertBool
                    "the parser emitted no global barrier"
                    (all (all ((/= GlobalScope) . barrierScope) . factBarriers) (graphFacts graph))
                assertBool "graph construction discovered a global barrier" (graphHasGlobalBarrier graph)
        pool <- predicatePool (BSC.isInfixOf "DROP TABLE t;")
        stages <- newIORef []
        let report (StageStarted stage) = modifyIORef' stages (stage :)
            report _ = pure ()
        _ <- reduceSQLWithEvidence report config nullLogger pool sql
        started <- reverse <$> readIORef stages
        assertEqual
            "unrestricted search precedes closure"
            [StageUnrestrictedFallback, StageClosureSearch]
            (take 2 started)
    , testCase "Closure search prunes unneeded independent subgraphs" $ do
        pool <-
            predicatePool (\candidate -> BSC.isInfixOf "crash_tbl" candidate && BSC.isInfixOf "42" candidate)
        let sql =
                BSC.unlines
                    [ "CREATE TABLE unneeded_tbl (id INT);"
                    , "INSERT INTO unneeded_tbl VALUES (1);"
                    , "SELECT * FROM unneeded_tbl;"
                    , "CREATE TABLE crash_tbl (id INT);"
                    , "INSERT INTO crash_tbl VALUES (42);"
                    , "SELECT * FROM crash_tbl WHERE id = 42;"
                    ]
            config =
                (defaultReductionConfigFor PostgreSQL)
                    { reductionIntraStatement = False
                    , reductionUnrestricted = False
                    }
        reduced <- reduceSQLWithConfig config nullLogger pool sql
        assertBool "keeps crash table" (BSC.isInfixOf "crash_tbl" reduced)
        assertBool "keeps crash value" (BSC.isInfixOf "42" reduced)
        assertBool "eliminates unneeded subgraph" (not (BSC.isInfixOf "unneeded_tbl" reduced))
    , testCase "SQLite virtual table lowering enables reduction of unrelated tables" $ do
        pool <- predicatePool (BSC.isInfixOf "DROP TABLE vt1")
        let sql =
                BSC.unlines
                    [ "CREATE VIRTUAL TABLE vt0 USING fts5(c0);"
                    , "CREATE VIRTUAL TABLE vt1 USING fts4(c0);"
                    , "INSERT INTO vt1(c0) VALUES(0);"
                    , "BEGIN;"
                    , "UPDATE vt1 SET c0 = 0;"
                    , "INSERT INTO vt1(c0) VALUES (0), (0);"
                    , "UPDATE vt0 SET c0 = 0;"
                    , "INSERT INTO vt1(c0) VALUES (0);"
                    , "UPDATE vt1 SET c0 = 0;"
                    , "INSERT INTO vt1(vt1) VALUES('automerge=1');"
                    , "UPDATE vt1 SET c0 = 0;"
                    , "DROP TABLE vt1;"
                    ]
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionIntraStatement = False
                    , reductionUnrestricted = False
                    , reductionAudit = False
                    }
        reduced <- reduceSQLWithConfig config nullLogger pool sql
        assertBool "keeps target vt1 drop" (BSC.isInfixOf "DROP TABLE vt1" reduced)
        assertBool "keeps vt1 definition" (BSC.isInfixOf "CREATE VIRTUAL TABLE vt1" reduced)
        assertBool "prunes unrelated vt0 virtual table completely" (not (BSC.isInfixOf "vt0" reduced))

        pool0 <- predicatePool (BSC.isInfixOf "UPDATE vt0")
        reduced0 <- reduceSQLWithConfig config nullLogger pool0 sql
        assertBool "keeps target vt0 update" (BSC.isInfixOf "UPDATE vt0" reduced0)
        assertBool "keeps vt0 definition" (BSC.isInfixOf "CREATE VIRTUAL TABLE vt0" reduced0)
        assertBool "prunes unrelated vt1 virtual table completely" (not (BSC.isInfixOf "vt1" reduced0))
    , testCase "Constraint stripping and deeper branch pruning simplify table definitions and expressions" $ do
        pool <-
            predicatePool
                (\candidate -> BSC.isInfixOf "42" candidate && BSC.isInfixOf "CREATE TABLE t" candidate)
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t (id INT NOT NULL, name TEXT DEFAULT 'abc', PRIMARY KEY (id), FOREIGN KEY (id) REFERENCES p(id));"
                    , "SELECT CASE WHEN id = 1 THEN 42 ELSE 0 END, COALESCE(id, 0), id IS NOT NULL FROM t;"
                    ]
            config = (defaultReductionConfigFor SQLite) {reductionIntraStatement = True}
        reduced <- reduceSQLWithConfig config nullLogger pool sql
        assertBool "strips table constraint" (not (BSC.isInfixOf "PRIMARY KEY" reduced))
        assertBool "strips foreign key constraint" (not (BSC.isInfixOf "FOREIGN KEY" reduced))
        assertBool "strips column constraint" (not (BSC.isInfixOf "NOT NULL" reduced))
        assertBool "simplifies case to branch" (BSC.isInfixOf "42" reduced)
    , testCase "Complement-first statement search still tries useful subsets" $ do
        let original = "SELECT 10;SELECT 20;SELECT 30;SELECT 40;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            complement = "SELECT 30;SELECT 40;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            expected = "SELECT 30;SELECT 40;"
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionClosure = False
                    , reductionStatementSearch = StatementComplementFirst
                    }
        attempts <- newIORef []
        pool <- outcomePool $ \sql -> do
            modifyIORef' attempts (sql :)
            pure (if sql == original || sql == expected then OracleAccepted else OracleRejected)
        reduced <- reduceSQLWithConfig config nullLogger pool original
        assertEqual "a subset is still selected" expected reduced
        tested <- reverse <$> readIORef attempts
        assertBool "the complement is tested before the successful subset" $
            case (elemIndex complement tested, elemIndex expected tested) of
                (Just complementOrdinal, Just subsetOrdinal) -> complementOrdinal < subsetOrdinal
                _ -> False
    , testCase "Closure search validates candidates from a nonclosed input set" $ do
        let prefix = "CREATE TABLE t(x INT);"
            dependent = "SELECT x FROM t;"
            independent = "SELECT 1;"
            sql = prefix <> dependent <> independent
        parsed <- parseSQL (defaultParseOptions SQLite) sql
        case parsed of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right input -> do
                let units = parsedUnits input
                    graph = analyzeStatements (parsedInitialSession input) units
                    supplied = map unitStatement (drop 1 units)
                attempts <- newIORef []
                pool <- outcomePool $ \candidate -> do
                    modifyIORef' attempts (candidate :)
                    pure OracleAccepted
                _ <- closureDdmin pool sql supplied graph
                tested <- readIORef attempts
                assertBool
                    "a candidate with no missing predecessors is tried"
                    ((prefix <> independent) `elem` tested)
                assertBool
                    "a candidate with a missing predecessor is skipped"
                    ((prefix <> dependent) `notElem` tested)
    , testCase "Closure search skips a seed that preserves every sink" $ do
        let sql =
                "CREATE TABLE a(x INT); CREATE TABLE b(x INT); "
                    <> "SELECT x FROM a; SELECT x FROM b;"
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionUnrestricted = False
                    , reductionStatementSearch = StatementComplementFirst
                    }
        hits <- newIORef []
        let logger =
                Logger
                    defaultLogConfig {logMinLevel = LevelDebug}
                    ( \_ _ _ fields -> case lookup "closure_unchanged_hits" fields of
                        Just (Number n) -> modifyIORef' hits (n :)
                        _ -> pure ()
                    )
                    (pure ())
        pool <- predicatePool (== sql)
        reduced <- reduceSQLWithConfig config logger pool sql
        assertEqual "selected SQL" sql reduced
        assertBool "the closure shortcut is used for two independent sinks" . any (> 0) =<< readIORef hits
    , testCase "Closure search falls back for a cyclic component with no sinks" $ do
        let sql = "SELECT 1; SELECT 2; SELECT 3;"
        parsed <- parseSQL (defaultParseOptions SQLite) sql >>= either (assertFailure . show) pure
        let units = parsedUnits parsed
            graph =
                (analyzeStatements (parsedInitialSession parsed) units)
                    { graphFastEdges = IntMap.fromList [(1, IntSet.singleton 2), (2, IntSet.singleton 1)]
                    , graphEdges =
                        Map.fromList
                            [ (StatementId 1, Set.singleton (StatementId 2))
                            , (StatementId 2, Set.singleton (StatementId 1))
                            ]
                    , graphEdgeCount = 2
                    }
        pool <- predicatePool (BSC.isInfixOf "SELECT 3")
        kept <- closureDdmin pool sql (map unitStatement units) graph
        assertEqual "deleting the entire cycle is allowed" [StatementId 3] (map stmtId kept)
    , testCase "Byte-weighted singleton deletion resumes and wraps around" $ do
        let original = "SELECT 10;SELECT 20;SELECT 30;SELECT 40;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            firstAccepted = "SELECT 10;SELECT 20;SELECT 30;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            nextDeletion = "SELECT 10;SELECT 20;SELECT 30;SELECT 60;SELECT 70;SELECT 80;"
            afterWrap = "SELECT 20;SELECT 30;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
        attempts <- newIORef []
        pool <- outcomePool $ \sql -> do
            modifyIORef' attempts (sql :)
            pure (if sql `elem` [original, firstAccepted, afterWrap] then OracleAccepted else OracleRejected)
        reduced <- statementDdminWithOrder StatementByteWeighted SQLite pool original
        assertEqual "the earlier deletion is retried on the smaller script" afterWrap reduced
        tested <- reverse <$> readIORef attempts
        let afterFirst = drop 1 (dropWhile (/= firstAccepted) tested)
        assertEqual "search resumes after the removed statement" [nextDeletion] (take 1 afterFirst)
        assertBool "search wraps back to the first statement" (afterWrap `elem` afterFirst)
    , testCase "Ranked scheduling keeps a subset that complements and single deletions miss" $ do
        let original = "SELECT 10;SELECT 20;SELECT 30;SELECT 40;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            suffix = "SELECT 70;SELECT 80;"
        pool <- predicatePool (\candidate -> candidate == original || candidate == suffix)
        reduced <- statementDdminWithOrder statementRanked SQLite pool original
        assertEqual "the ranked subset lane is still searched" suffix reduced
    , testCase "Ranked search refills a retired slot without waiting for the whole batch" $ do
        let original = "SELECT 10;SELECT 20;SELECT 30;SELECT 40;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            reduce pool = statementDdminWithOrder StatementRanked SQLite pool original
        attempts <- newIORef []
        _ <-
            withPredicatePool 1 True (\sql -> modifyIORef' attempts (sql :) >> pure (sql == original)) reduce
        probes <- reverse . filter (/= original) <$> readIORef attempts
        case probes of
            _ : second : third : _ -> do
                thirdStarted <- newEmptyMVar
                let accepts sql
                        | sql == second = readMVar thirdStarted >> pure True
                        | sql == third = tryPutMVar thirdStarted () >> pure False
                        | otherwise = pure (sql == original)
                -- A fixed batch deadlocks: the second probe cannot finish until
                -- the slot retired by the first probe is used to start the third.
                result <- timeout 5_000_000 (withPredicatePool 2 True accepts reduce)
                assertEqual "refill unblocks the earlier winner" (Just second) result
            _ -> assertFailure "expected at least three distinct ranked probes"
    , testCase "Bounded lane preference preserves subset lane opportunities" $ do
        let original = "SELECT 10;SELECT 20;SELECT 30;SELECT 40;SELECT 50;SELECT 60;SELECT 70;SELECT 80;"
            suffix = "SELECT 70;SELECT 80;"
        pool <- predicatePool (\candidate -> candidate == original || candidate == suffix)
        reduced <- statementDdminWithOrder StatementRanked SQLite pool original
        assertEqual "bounded lane preference still finds subset-only reductions" suffix reduced
    , testCase "Weight-monotonic singleton resumption avoids re-testing heavier required statements" $ do
        let req :: Int -> BS.ByteString
            req i = BSC.pack ("SELECT 'required-payload-statement-" ++ show i ++ "';")
            noise :: Int -> BS.ByteString
            noise i = BSC.pack ("SELECT " ++ show i ++ ";")
            stmts = concat [[req i, noise i] | i <- [1 :: Int .. 6]]
            original = BSC.concat stmts
            required = [req i | i <- [1 :: Int .. 6]]
            expected = BSC.concat required
            firstAccepted = BSC.concat (filter (/= noise 1) stmts)
            nextDeletion = BSC.concat (filter (`notElem` [noise 1, noise 2]) stmts)
            accepts candidate = all (`BSC.isInfixOf` candidate) required
        attempts <- newIORef []
        pool <- outcomePool $ \candidate -> do
            modifyIORef' attempts (candidate :)
            pure (if accepts candidate then OracleAccepted else OracleRejected)
        reduced <- statementDdminWithOrder StatementRanked SQLite pool original
        assertEqual "weight-monotonic reaches expected SQL" expected reduced
        tested <- reverse <$> readIORef attempts
        let afterFirst = drop 1 (dropWhile (/= firstAccepted) tested)
        assertEqual
            "the next lightweight singleton is tried before heavier required statements"
            [nextDeletion]
            (take 1 afterFirst)
    , testCase "Unwindowed ranked closure search preserves complement-before-subset slot order" $ do
        let original =
                BSC.concat
                    [ "CREATE TABLE a(x INT);"
                    , "CREATE TABLE b(x INT);"
                    , "CREATE TABLE c(x INT);"
                    , "SELECT x FROM a;"
                    , "SELECT x FROM b;"
                    , "SELECT x FROM c;"
                    ]
        parsed <- parseSQL (defaultParseOptions SQLite) original
        case parsed of
            Left err -> assertFailure ("SQL parser transport error: " ++ show err)
            Right input -> do
                let units = parsedUnits input
                testedRef <- newIORef []
                pool <- outcomePool $ \candidate -> do
                    modifyIORef' testedRef (candidate :)
                    pure (if candidate == original then OracleAccepted else OracleRejected)
                let config =
                        (defaultReductionConfigFor SQLite)
                            { reductionSlicing = False
                            , reductionUnrestricted = False
                            , reductionStatementSearch = StatementRanked
                            }
                _ <- reduceSQLWithConfig config nullLogger pool original
                tested <- drop 1 . reverse <$> readIORef testedRef
                assertEqual "expected six statements" 6 (length units)
                case tested of
                    [] -> assertFailure "closure search should probe at least one candidate"
                    firstProbe : _ ->
                        -- First probe should be a multi-statement complement, not a tiny 1-statement subset.
                        assertBool
                            ("expected complement before tiny subset, got: " ++ BSC.unpack firstProbe)
                            (BS.length firstProbe > BS.length "CREATE TABLE a(x INT);")
    , testCase "Dependency group proposals extract noncontiguous scattered tables and tx wrappers" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t(x INT);"
                    , "CREATE TABLE noise_a(k INT);"
                    , "BEGIN;"
                    , "INSERT INTO t VALUES (42);"
                    , "INSERT INTO noise_a VALUES (1);"
                    , "COMMIT;"
                    , "CREATE INDEX idx_noise_a ON noise_a(k);"
                    , "SELECT sum(x) AS answer FROM t;"
                    ]
        parsed <- parseSQL (defaultParseOptions SQLite) sql
        case parsed of
            Left err -> assertFailure ("parse failed: " ++ show err)
            Right input -> do
                let units = parsedUnits input
                    stmts = map unitStatement units
                    graph = analyzeStatements (parsedInitialSession input) units
                    plan =
                        extractDeletionProposalPlan
                            (parsedInitialSession input)
                            stmts
                            graph
                            (Just (ResultStatement 8 7))
                    weakSets = map proposalStatements (planWeakGroups plan)
                    allWrapperCandidates =
                        map proposalStatements (planWeakGroups plan ++ planTxWrappers plan)
                assertBool
                    "identifies noncontiguous set {2,5,7}"
                    (isNoncontiguousIn stmts (IntSet.fromList [2, 5, 7]))
                assertBool
                    "identifies contiguous set {3,4,5}"
                    (not (isNoncontiguousIn stmts (IntSet.fromList [3, 4, 5])))
                assertBool
                    ("expected scattered noise_a group {2,5,7} in weak groups: " ++ show weakSets)
                    (IntSet.fromList [2, 5, 7] `elem` weakSets)
                assertBool
                    ("expected noncontiguous BEGIN/COMMIT wrapper {3,6}: " ++ show allWrapperCandidates)
                    (IntSet.fromList [3, 6] `elem` allWrapperCandidates)
    , testCase "Noncontiguous tx-wrapper proposal removes BEGIN/COMMIT unreachable by contiguous ddmin" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE p(id INT PRIMARY KEY);"
                    , "CREATE TABLE c(pid INT REFERENCES p(id) ON DELETE CASCADE);"
                    , "BEGIN;"
                    , "INSERT INTO p VALUES (1), (2);"
                    , "INSERT INTO c VALUES (1), (2);"
                    , "COMMIT;"
                    , "PRAGMA foreign_keys = ON;"
                    , "DELETE FROM p WHERE id = 1;"
                    , "SELECT count(*) AS answer FROM c;"
                    ]
        contractRes <- generateSqliteContract sql
        case contractRes of
            Left err -> assertFailure ("contract failed: " ++ show err)
            Right contract -> do
                let runWith useGroups = do
                        pool <- outcomePool (sqliteContractOracle contract)
                        let cfg =
                                (defaultReductionConfigFor SQLite)
                                    { reductionGroupProposals = useGroups
                                    }
                        reduceSQLWithConfig cfg nullLogger pool sql
                withoutGroups <- runWith False
                withGroups <- runWith True
                assertBool "baseline contiguous search retains BEGIN" ("BEGIN;" `BSC.isInfixOf` withoutGroups)
                assertBool "group proposals remove BEGIN" (not ("BEGIN;" `BSC.isInfixOf` withGroups))
                assertBool "group proposals remove COMMIT" (not ("COMMIT;" `BSC.isInfixOf` withGroups))
                assertBool
                    "group proposals reach strictly smaller SQL"
                    (BS.length withGroups < BS.length withoutGroups)
                verdict <- sqliteContractOracle contract withGroups
                assertEqual "reduced SQL preserves native SQLite contract" OracleAccepted verdict
    , testCase "Rejected dependency group leaves its members eligible for contiguous search" $ do
        let sql =
                BSC.unlines
                    [ "CREATE TABLE t(x INT);"
                    , "CREATE TABLE aux(y INT);"
                    , "INSERT INTO t VALUES (40);"
                    , "INSERT INTO aux VALUES (2);"
                    , "CREATE INDEX idx_aux ON aux(y);"
                    , "SELECT sum(x) + (SELECT sum(y) FROM aux) AS answer FROM t;"
                    ]
        contractRes <- generateSqliteContract sql
        case contractRes of
            Left err -> assertFailure ("contract failed: " ++ show err)
            Right contract -> do
                pool <- outcomePool (sqliteContractOracle contract)
                let cfg =
                        (defaultReductionConfigFor SQLite)
                            { reductionGroupProposals = True
                            }
                reduced <- reduceSQLWithConfig cfg nullLogger pool sql
                assertBool
                    "dead index on required aux table is still deleted"
                    (not ("CREATE INDEX" `BSC.isInfixOf` reduced))
                verdict <- sqliteContractOracle contract reduced
                assertEqual "reduced SQL preserves native SQLite contract" OracleAccepted verdict
    , testCase "Relaxed slicing preserves pre-slice transaction block bodies for group proposals" $ do
        let txBlock =
                [ "BEGIN;"
                , "UPDATE t SET x = x + 1;"
                , "UPDATE t SET x = x - 1;"
                , "COMMIT;"
                ]
            sql =
                BSC.unlines
                    ( "CREATE TABLE t(x INT);"
                        : "INSERT INTO t VALUES (42);"
                        : "ANALYZE;"
                        : concat (replicate 16 txBlock)
                        ++ ["SELECT x AS answer FROM t;"]
                    )
        (remember, lookupTrace) <- newResultTraceTracker True
        prepared <- prepareResultOracleWithTrace remember SQLite 500000 sql
        (_, observer) <- either (assertFailure . show) pure prepared
        callsRef <- newIORef (0 :: Int)
        let decide cand = do
                modifyIORef' callsRef (+ 1)
                details <- observer (pure ()) cand
                pure (observationOutcome (detailedObservation details))
        pool <- outcomePool decide
        let cfg =
                (defaultReductionConfigFor SQLite)
                    { reductionGroupProposals = True
                    , reductionUnrestricted = True
                    }
        ReductionResult out _ <-
            reduceSQLWithResultTrace lookupTrace (const (pure ())) cfg nullLogger pool sql
        calls <- readIORef callsRef
        assertBool "removes coupled no-op UPDATE pairs" (not ("UPDATE" `BSC.isInfixOf` out))
        assertBool "removes ANALYZE fence" (not ("ANALYZE" `BSC.isInfixOf` out))
        assertBool ("expected <= 12 oracle calls, got " ++ show calls) (calls <= 12)
    , testCase "Single-statement audit can miss a nonadjacent pair" $ do
        let statements = ["SELECT 10;", "SELECT 20;", "SELECT 30;", "SELECT 40;"]
            original = BSC.concat statements
            pairReduction = "SELECT 20;SELECT 40;"
            predicate sql = sql == original || sql == pairReduction
            config =
                (defaultReductionConfigFor SQLite)
                    { reductionSlicing = False
                    , reductionClosure = False
                    }
        pool <- predicatePool predicate
        reduced <- reduceSQLWithConfig config nullLogger pool original
        assertEqual "current partitions and single audit stop at the original" original reduced
        let acceptedPairs = [left <> right | left : rest <- tails statements, right <- rest, predicate (left <> right)]
        assertEqual
            "only the nonadjacent pair passes an exhaustive pair check"
            [pairReduction]
            acceptedPairs
    ]
