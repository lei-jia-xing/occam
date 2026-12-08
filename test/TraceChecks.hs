{-# LANGUAGE OverloadedRecordDot #-}

module TraceChecks (tests, checkTrace) where

import Control.Concurrent (newEmptyMVar, putMVar, readMVar)
import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as BL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Occam.Core (
    BarrierReason (..),
    BarrierScope (..),
    ScopedBarrier (..),
    Span (..),
    StatementId (..),
 )
import Occam.Evaluation (
    EvaluationConfig (..),
    EvaluationMetrics (..),
    EvaluationRequest (..),
    EvaluationResult (..),
    ReductionActionResult (..),
    runEvaluationRequestWithTrace,
 )
import Occam.Logger (nullLogger)
import Occam.Oracle (OracleObservation (..))
import Occam.Parser (SQLDialect (SQLite))
import Occam.Pool (observationDetails, poolOracle, testOrdered)
import Occam.Reducer (ReductionEvidence (..))
import Occam.Trace
import System.Exit (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    testGroup
        "Structured trace"
        [ testCase "codec and patches retain trivia, UTF-8 and arbitrary bytes" $ do
            let source = "\226\152\131\nSELECT 11; -- trailing trivia\nSELECT 22;"
                second = BS.length ("\226\152\131\nSELECT 11; -- trailing trivia\n" :: ByteString)
                original =
                    TraceSnapshot
                        0
                        (TraceBytes source)
                        [(StatementId 1, Span 4 14), (StatementId 2, Span second (BS.length source))]
                        [(StatementId 2, [StatementId 1])]
                        [
                            ( StatementId 1
                            , [ScopedBarrier (SessionConfigKeyScope "key") UnknownSessionEffectBarrier (Just "detail")]
                            )
                        ]
                        Nothing
                        False
                record = TraceRecord 42 (TraceAnalysisSnapshot original)
                rewrite = PatchSpanEdits [TraceEdit (Span 11 13) (TraceBytes (BS.pack [0xff, 10]))]
                replacement = PatchFullSQL (TraceBytes (BS.pack [0xff, 0, 10]))
            assertEqual "round trip" (Right record) (decodeTraceLine (BL.toStrict (encodeTraceLine record)))
            let raw =
                    TraceRecord 43 (TraceAnalysisSnapshot original {snapshotSQL = TraceBytes (BS.pack [0xff, 0, 10])})
            assertEqual
                "non-UTF-8 JSONL round trip"
                (Right raw)
                (decodeTraceLine (BL.toStrict (encodeTraceLine raw)))
            assertEqual "remove extent including trailing trivia" (Right "\226\152\131\nSELECT 22;") $
                applyTracePatch original (PatchStatementDeletions [StatementId 1])
            assertEqual
                "retain all bytes outside the rewrite"
                (Right (BS.take 11 source <> BS.pack [0xff, 10] <> BS.drop 13 source))
                $ applyTracePatch original rewrite
            assertEqual
                "full replacement includes non-UTF-8 bytes"
                (Right (BS.pack [0xff, 0, 10]))
                (applyTracePatch original replacement)
            assertBool "negative offsets fail" $
                case applyTracePatch original (PatchSpanEdits [TraceEdit (Span (-1) 4) (TraceBytes BS.empty)]) of
                    Left _ -> True
                    Right _ -> False
        , testCase "order, cache join and physical cancellation agree with the pool" concurrentTrace
        ]

concurrentTrace :: Assertion
concurrentTrace = do
    recorded <- newIORef []
    startedTail <- newEmptyMVar
    joined <- newEmptyMVar
    keepTailRunning <- newEmptyMVar
    let initial = "SELECT 'initial';"
        first = "SELECT 1;"
        good = "SELECT 2;"
        tailSQL = "SELECT 3;"
        sink = TraceSink $ \record -> do
            modifyIORef' recorded (record :)
            case traceEvent record of
                TraceCandidateQueued c
                    | Just position <- candidatePosition c, windowOrdinal position == 1 -> putMVar joined ()
                _ -> pure ()
        accepted = OracleFinished ExitSuccess
        rejected = OracleFinished (ExitFailure 1)
        observe started bytes = do
            started
            observation <- case bytes of
                _ | bytes == first -> readMVar joined >> readMVar startedTail >> pure rejected
                _ | bytes == good -> readMVar startedTail >> pure accepted
                _ | bytes == tailSQL -> putMVar startedTail () >> readMVar keepTailRunning >> pure rejected
                _ -> pure accepted
            pure (observationDetails observation)
        request =
            EvaluationRequest
                { onProgress = const (pure ())
                , metricsPolicy = Nothing
                , config = EvaluationConfig True 4 (Just 5000000) Nothing 0 0 Nothing Nothing (Just 1)
                , dialect = SQLite
                , oracleConfig = ()
                , preflightObservation = Just accepted
                , logger = nullLogger
                , initialSQL = initial
                , checkpoint = ""
                , collectCurve = False
                , action = \_ _ pool -> do
                    _ <- poolOracle pool initial
                    _ <- testOrdered pool [first, first, good, tailSQL]
                    pure (ReductionActionResult good (Just (ReductionEvidence good True)))
                }
    result <-
        runEvaluationRequestWithTrace
            sink
            (TraceRun "sqlite" "test" "ordered" 4 (BS.length initial) 1)
            100000
            observe
            Nothing
            request
    entries <- reverse <$> readIORef recorded
    checkTrace good entries
    let events = map traceEvent entries
        queued = [candidateId c | TraceCandidateQueued c <- events]
        retired = [(ident, e) | TraceCandidateRetired ident e <- events]
        settled = [(ident, why, e) | TraceSpeculationSettled ident why e <- events]
        executions = map snd retired ++ [e | (_, _, e) <- settled]
    assertEqual
        "all launched candidates retire or settle"
        (sort queued)
        (sort (map fst retired ++ [ident | (ident, _, _) <- settled]))
    assertEqual "ordered retirement" (take 4 queued) (map fst retired)
    assertEqual
        "one in-flight join"
        1
        (length (filter ((== TraceCacheJoin) . executionCache) executions))
    assertEqual
        "one accepted seed cache hit"
        1
        (length (filter ((== TraceCacheHit) . executionCache) executions))
    assertEqual "one canceled worker" [Canceled] [why | (_, why, _) <- settled]
    assertEqual
        "physical attempts including cancellation"
        result.metrics.oracleAttempts
        (length (filter executionPhysical executions))

-- | Cross-check the wire, references and exact byte patches from a real trace.
checkTrace :: ByteString -> [TraceRecord] -> Assertion
checkTrace expected entries = do
    assertBool "starts with run metadata" $ case entries of
        TraceRecord _ (TraceRunStarted _) : _ -> True
        _ -> False
    assertBool "nondecreasing monotonic timestamps" (and (zipWith (<=) times (drop 1 times)))
    (snapshots, _, selected) <- foldM checkEvent (IntMap.empty, Map.empty, Nothing) entries
    assertEqual "final incumbent matches CLI SQL exactly" (Just expected) $
        unTraceBytes . snapshotSQL <$> (selected >>= (`IntMap.lookup` snapshots))
    case reverse entries of
        TraceRecord _ (TraceRunFinished summary) : _ -> do
            assertEqual "final byte count" (BS.length expected) (resultBytes summary)
            assertBool "validated" (resultValidationPassed summary)
        _ -> assertFailure "missing terminal event"
    where
        times = map traceMicros entries
        checkEvent state@(snapshots, knownBytes, selected) record = do
            assertEqual
                "JSONL round trip"
                (Right record)
                (decodeTraceLine (BL.toStrict (encodeTraceLine record)))
            assertEqual "one JSON record per line" 1 (length (BSC.lines (BL.toStrict (encodeTraceLine record))))
            case traceEvent record of
                TraceAnalysisSnapshot snapshot -> do
                    let ident = snapshotId snapshot
                        bytes = unTraceBytes (snapshotSQL snapshot)
                    assertEqual "same bytes reuse the snapshot ID" ident (Map.findWithDefault ident bytes knownBytes)
                    assertEqual "snapshot IDs name immutable bytes" bytes $
                        maybe bytes (unTraceBytes . snapshotSQL) (IntMap.lookup ident snapshots)
                    pure (IntMap.insert ident snapshot snapshots, Map.insert bytes ident knownBytes, selected)
                TraceCandidateQueued candidate -> checkCandidate snapshots candidate >> pure state
                TraceCandidateEarlyRejected candidate _ _ -> checkCandidate snapshots candidate >> pure state
                TraceIncumbentChanged ident -> do
                    assertBool "incumbent is a published snapshot" (IntMap.member ident snapshots)
                    pure (snapshots, knownBytes, Just ident)
                _ -> pure state

        checkCandidate snapshots candidate =
            case IntMap.lookup (candidateSnapshotId candidate) snapshots of
                Nothing -> assertFailure "candidate has no previously published source snapshot"
                Just snapshot -> case applyTracePatch snapshot (candidatePatch candidate) of
                    Left err -> assertFailure err
                    Right bytes -> assertEqual "reconstructed byte count" (candidateBytes candidate) (BS.length bytes)
