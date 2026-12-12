-- | Interesting-prefix binary search and dependency-guided backward slicing.
module Occam.Reducer.Slice (
    findInterestingPrefix,
    findInterestingPrefixThrough,
    findInterestingPrefixThroughWithCert,
    SliceResult (..),
    sliceWithAnalysis,
) where

import Control.Applicative (empty)
import Control.Monad (guard, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (runMaybeT)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text qualified as T
import Occam.Certificate (
    EarlyRejectCertifier (certBaseSQL, certFirstMatchingPrefixLength),
    EarlyRejectTracker,
    checkEarlyRejectionBytesTracked,
    checkEarlyRejectionIdsTracked,
    emptyEarlyRejectCertifier,
    newEarlyRejectTracker,
 )
import Occam.Core.Oracle (oracleAccepts)
import Occam.Core.Semantics (
    BarrierScope (GlobalScope),
    ScopedBarrier (barrierScope),
    SemanticFacts (factBarriers),
 )
import Occam.Core.Types (ResultStatement (..), Span (..), Statement (..), StatementId (..))
import Occam.Dependency (DependencyGraph (..))
import Occam.Logger (Logger, logDebug', logInfo')
import Occam.Metrics (FamilyTag (TagUnknown), recordGeneratedSkipped)
import Occam.Pool (OraclePool, poolMetricsStore, poolOracle, poolTrace, reportCandidateCount)
import Occam.Proposals (buildRelaxedGraph)
import Occam.Reducer.Statement (
    cutRemovedStatementInts,
    statementIdsInt,
    statementSQL,
 )
import Occam.Reducer.Support (
    SQLAnalysis (..),
    hoistMaybe,
    lastMay,
    rejectTraced,
    timeStatementBuild,
 )
import Occam.Slicer (backwardSliceFast, backwardSliceManyFast)
import Occam.Trace.Runtime (deletionDraft, noteTraceCandidate, traceSliceRetention)

{- | Propose an interesting prefix by bisection. Monotone verdicts make the
selected prefix the shortest one.
-}
findInterestingPrefix ::
    OraclePool -> ByteString -> [Statement] -> IO (Maybe (Statement, ByteString, Int), Int)
findInterestingPrefix pool baseSQL statements =
    findInterestingPrefixThrough pool baseSQL statements (length statements)

-- | Limit prefix bisection to the first @limit@ statements.
findInterestingPrefixThrough ::
    OraclePool -> ByteString -> [Statement] -> Int -> IO (Maybe (Statement, ByteString, Int), Int)
findInterestingPrefixThrough pool baseSQL statements limit = do
    tracker <- newEarlyRejectTracker
    findInterestingPrefixThroughWithCert tracker emptyEarlyRejectCertifier pool baseSQL statements limit

{- | Use the shortest prefix from an aligned native trace when available.
Confirm it with the oracle before using it as the slicing seed.
-}
findInterestingPrefixThroughWithCert ::
    EarlyRejectTracker ->
    EarlyRejectCertifier ->
    OraclePool ->
    ByteString ->
    [Statement] ->
    Int ->
    IO (Maybe (Statement, ByteString, Int), Int)
findInterestingPrefixThroughWithCert tracker cert pool baseSQL statements limit
    | Just shortest <- certFirstMatchingPrefixLength cert
    , certBaseSQL cert == baseSQL =
        tracedPrefix shortest
    | otherwise = go 1 limit Nothing 0
    where
        tracedPrefix shortest
            | shortest > limit = pure (Nothing, 0)
            -- The full input was accepted when the trace was recorded.
            | shortest == length statements = pure ((,baseSQL,shortest) <$> lastMay statements, 0)
            | otherwise = do
                let prefix = take shortest statements
                result <- probeInterestingPrefix tracker cert pool baseSQL statements prefix
                case result of
                    Just (True, candidate) -> pure ((,candidate,shortest) <$> lastMay prefix, 1)
                    _ -> go 1 limit Nothing (maybe 0 (const 1) result)

        go !low !high best !tests
            | low > high = pure (best, tests)
            | otherwise = do
                let mid = low + (high - low) `div` 2
                    prefix = take mid statements
                probeInterestingPrefix tracker cert pool baseSQL statements prefix >>= \case
                    Nothing -> go (mid + 1) high best tests
                    Just (True, candidate) ->
                        let nextBest = maybe best (\stmt -> Just (stmt, candidate, mid)) (lastMay prefix)
                         in go low (mid - 1) nextBest (tests + 1)
                    Just (False, _) -> go (mid + 1) high best (tests + 1)

probeInterestingPrefix ::
    EarlyRejectTracker ->
    EarlyRejectCertifier ->
    OraclePool ->
    ByteString ->
    [Statement] ->
    [Statement] ->
    IO (Maybe (Bool, ByteString))
probeInterestingPrefix tracker cert pool baseSQL statements prefix = runMaybeT do
    let store = poolMetricsStore pool
        kept = statementIdsInt prefix
        draft = deletionDraft "slice-prefix" baseSQL statements kept
        reject = rejectTraced (poolTrace pool) TagUnknown draft store
    reject (checkEarlyRejectionIdsTracked tracker cert kept)
    candidate <- liftIO $ timeStatementBuild store (statementSQL baseSQL statements prefix)
    reject (checkEarlyRejectionBytesTracked tracker cert False candidate)
    liftIO do
        reportCandidateCount pool candidate (length prefix)
        noteTraceCandidate (poolTrace pool) candidate draft
        ok <- oracleAccepts (poolOracle pool) candidate
        pure (ok, candidate)

data SliceEnv = SliceEnv
    { seTracker :: !EarlyRejectTracker
    , seCert :: !EarlyRejectCertifier
    , seLogger :: !Logger
    , sePool :: !OraclePool
    , seAnalysis :: !SQLAnalysis
    , seSQL :: !ByteString
    }

{- | A successful slice keeps the original statement IDs for transaction projection.
Only an unchanged slice can reuse the input analysis and certificate.
-}
data SliceResult = SliceUnchanged | SliceReduced !ByteString ![Statement]

{- | Slice SQL statements using a precomputed dependency analysis. The
relaxed graph (global barriers removed) is used only when
@allowRelaxedBarriers@ holds; the caller ties it to the unrestricted
fallback so disabling unrestricted also disables bulk barrier crossings.
-}
sliceWithAnalysis ::
    Bool ->
    EarlyRejectTracker ->
    EarlyRejectCertifier ->
    Logger ->
    OraclePool ->
    SQLAnalysis ->
    Maybe ResultStatement ->
    ByteString ->
    IO SliceResult
sliceWithAnalysis allowRelaxedBarriers tracker cert logger pool analysis observedResult sql =
    case seedTarget of
        Nothing -> pure SliceUnchanged
        Just seedStatement -> do
            let (conservativeRetained, conservativeBytes) = sliceFor graph seedStatement
                useRelaxed =
                    allowRelaxedBarriers
                        && BS.length conservativeBytes >= BS.length sql
                        && graphHasGlobalBarrier graph
                        && isJust resultTarget
                primary
                    | useRelaxed = sliceFor proposalGraph seedStatement
                    | otherwise = (conservativeRetained, conservativeBytes)
                primaryStrategy
                    | useRelaxed = "result-statement-without-global-barriers"
                    | otherwise = seedStrategy
            primaryAccepted <- trySliceSeed env (T.pack primaryStrategy) seedStatement primary
            (seedAccepted, (seedRetained, seedCandidate), strategy) <-
                if useRelaxed && not primaryAccepted
                    then tryRelaxedOpaqueSeed env proposalGraph seedStatement primary
                    else pure (primaryAccepted, primary, primaryStrategy)
            let prefixLimit = case (seedAccepted, resultTarget) of
                    (True, Just (index, _)) -> index
                    _ -> length statements
                incumbent = if seedAccepted then Just seedCandidate else Nothing
            tryPrefixSlice env prefixLimit incumbent >>= \case
                SliceUnchanged
                    | seedAccepted ->
                        acceptBackwardSlice env strategy seedStatement seedRetained seedCandidate
                result -> pure result
    where
        env = SliceEnv tracker cert logger pool analysis sql
        statements = analyzedStatements analysis
        graph = analyzedGraph analysis
        resultTarget = do
            ResultStatement count index <- observedResult
            -- The engine and frontend can recognize different statement boundaries.
            guard (count == length statements && index >= 0)
            (index,) <$> listToMaybe (drop index statements)
        (seedTarget, seedStrategy) = case resultTarget of
            Just (_, stmt) -> (Just stmt, "result-statement")
            Nothing -> (lastMay statements, "last-statement")
        -- Use the relaxed graph only to propose candidate bytes. A global
        -- barrier can carry real effects, so the oracle still decides.
        proposalGraph = buildRelaxedGraph (analyzedSession analysis) statements graph
        sliceFor dependencyGraph target =
            renderSliceUnits sql statements (backwardSliceFast (unStatementId (stmtId target)) dependencyGraph)

renderSliceUnits :: ByteString -> [Statement] -> IntSet.IntSet -> ([Statement], ByteString)
renderSliceUnits sql statements sliceInts =
    ( filter (\s -> IntSet.member (unStatementId (stmtId s)) sliceInts) statements
    , cutRemovedStatementInts sql statements sliceInts
    )

trySliceSeed :: SliceEnv -> T.Text -> Statement -> ([Statement], ByteString) -> IO Bool
trySliceSeed env origin root (retained, candidateRaw) = fmap (fromMaybe False) . runMaybeT $ do
    let pool = sePool env
        store = poolMetricsStore pool
        keptInts = statementIdsInt retained
        draft = deletionDraft origin (seSQL env) (analyzedStatements (seAnalysis env)) keptInts
        reject = rejectTraced (poolTrace pool) TagUnknown draft store
    liftIO $ traceSliceRetention (poolTrace pool) (seSQL env) (stmtId root) origin retained
    reject (checkEarlyRejectionIdsTracked (seTracker env) (seCert env) keptInts)
    candidate <- liftIO $ timeStatementBuild store candidateRaw
    guard (BS.length candidate < BS.length (seSQL env))
    reject (checkEarlyRejectionBytesTracked (seTracker env) (seCert env) False candidate)
    liftIO do
        reportCandidateCount pool candidate (length retained)
        noteTraceCandidate (poolTrace pool) candidate draft
        oracleAccepts (poolOracle pool) candidate

tryRelaxedOpaqueSeed ::
    SliceEnv ->
    DependencyGraph ->
    Statement ->
    ([Statement], ByteString) ->
    IO (Bool, ([Statement], ByteString), String)
tryRelaxedOpaqueSeed env proposalGraph seedStatement primary = do
    let statements = analyzedStatements (seAnalysis env)
        graph = analyzedGraph (seAnalysis env)
        opaqueRoots =
            IntSet.fromList
                [ unStatementId (stmtId stmt)
                | stmt <- statements
                , Just facts <- [Map.lookup (stmtId stmt) (graphFacts graph)]
                , any ((== GlobalScope) . barrierScope) (factBarriers facts)
                ]
        roots = IntSet.insert (unStatementId (stmtId seedStatement)) opaqueRoots
        retainingOpaque =
            renderSliceUnits (seSQL env) statements (backwardSliceManyFast roots proposalGraph)
    accepted <-
        if snd retainingOpaque == snd primary
            then pure False
            else trySliceSeed env "result-statement-with-opaque-roots" seedStatement retainingOpaque
    pure (accepted, retainingOpaque, "result-statement-with-opaque-roots")

-- A prefix must strictly beat any accepted seed; the caller retains the seed otherwise.
tryPrefixSlice :: SliceEnv -> Int -> Maybe ByteString -> IO SliceResult
tryPrefixSlice env prefixLimit incumbent
    | Just best <- incumbent
    , prefixSlicesCannotImprove (seSQL env) statements prefixLimit (BS.length best) = do
        recordGeneratedSkipped (poolMetricsStore pool) "prefix-search-cannot-improve"
        pure SliceUnchanged
    | otherwise = fmap (fromMaybe SliceUnchanged) . runMaybeT $ do
        (maybeTarget, prefixTests) <-
            liftIO $
                findInterestingPrefixThroughWithCert
                    (seTracker env)
                    (seCert env)
                    pool
                    (seSQL env)
                    statements
                    prefixLimit
        (targetStatement, prefixSQL, prefixLength) <- hoistMaybe maybeTarget
        let (retained, candidateRaw) =
                renderSliceUnits
                    (seSQL env)
                    statements
                    (backwardSliceFast (unStatementId (stmtId targetStatement)) (analyzedGraph (seAnalysis env)))
        candidate <- liftIO $ timeStatementBuild (poolMetricsStore pool) candidateRaw
        let bestLen = BS.length (fromMaybe (seSQL env) incumbent)
        when (BS.length candidate >= bestLen) do
            liftIO $ recordGeneratedSkipped (poolMetricsStore pool) "prefix-slice-cannot-improve"
            empty
        let reusedPrefixResult = candidate == prefixSQL
            origin = "first-interesting-prefix"
        liftIO $ traceSliceRetention (poolTrace pool) (seSQL env) (stmtId targetStatement) origin retained
        ok <-
            liftIO $
                if reusedPrefixResult
                    then pure True
                    else do
                        reportCandidateCount pool candidate (length retained)
                        noteTraceCandidate
                            (poolTrace pool)
                            candidate
                            (deletionDraft origin (seSQL env) statements (statementIdsInt retained))
                        oracleAccepts (poolOracle pool) candidate
        liftIO $
            logDebug'
                (seLogger env)
                "reducer"
                "Prefix oracle result considered for backward slice"
                [ ("prefix_tests", toJSON prefixTests)
                , ("prefix_length", toJSON prefixLength)
                , ("prefix_result_reused", toJSON reusedPrefixResult)
                ]
        guard ok
        liftIO $ acceptBackwardSlice env "first-interesting-prefix" targetStatement retained candidate
    where
        pool = sePool env
        statements = analyzedStatements (seAnalysis env)

-- Every backward slice retains its root and therefore its source bytes through
-- the next statement start. If no root can beat the incumbent, the prefix
-- search cannot contribute an improvement.
prefixSlicesCannotImprove :: ByteString -> [Statement] -> Int -> Int -> Bool
prefixSlicesCannotImprove sql statements limit incumbent =
    and (zipWith (<=) (0 : starts) (starts ++ [BS.length sql]))
        && all (>= incumbent) (take limit (zipWith (-) ends starts))
    where
        starts = map (spanStartByte . stmtSpan) statements
        ends = drop 1 starts ++ [BS.length sql]

acceptBackwardSlice ::
    SliceEnv -> String -> Statement -> [Statement] -> ByteString -> IO SliceResult
acceptBackwardSlice env strategy target retained candidate = do
    let StatementId targetId = stmtId target
    logInfo'
        (seLogger env)
        "reducer"
        "Backward slicing accepted"
        [ ("seed_strategy", toJSON strategy)
        , ("target_statement_id", toJSON targetId)
        , ("statements_before", toJSON (length (analyzedStatements (seAnalysis env))))
        , ("statements_after", toJSON (length retained))
        , ("bytes_before", toJSON (BS.length (seSQL env)))
        , ("bytes_after", toJSON (BS.length candidate))
        ]
    pure (SliceReduced candidate retained)
