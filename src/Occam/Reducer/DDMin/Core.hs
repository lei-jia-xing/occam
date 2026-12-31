-- | Shared DDMin environment, memoized verdicts, lane state, and seed classification.
module Occam.Reducer.DDMin.Core (
    CandidateBuilder,
    CandidateVerdict (..),
    DDMinEnv (..),
    DDMinOutcome,
    Feedback (..),
    LaneState (..),
    dedupIntSets,
    emptyLaneState,
    newFeedback,
    plainCandidate,
    runSeedStream,
) where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as HashSet
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IntSet
import Data.Text (Text)
import Occam.Cache (CacheMode (..))
import Occam.Certificate (
    EarlyRejectCertifier,
    EarlyRejectTracker,
    checkEarlyRejectionBytesTracked,
    checkEarlyRejectionIdsTracked,
    traceCertificateDecision,
 )
import Occam.Core.Oracle (OracleOutcome (..))
import Occam.Core.Types (Statement (..), StatementId (..))
import Occam.Metrics (
    FamilyTag (..),
    recordAcceptedBytesSaved,
    recordGeneratedSkipped,
 )
import Occam.Pool (
    OraclePool,
    poolMetricsStore,
    poolTrace,
    reportCandidateCount,
    testOrderedGenerated,
 )
import Occam.Reducer.Config (
    StatementLane (..),
    StatementSearchPolicy (..),
 )
import Occam.Reducer.Statement (cutRemovedStatementInts)
import Occam.Reducer.Support (
    earlyExit,
    recordEarlyRejectSkip,
    timeTaggedStatementBuild,
 )

import Occam.Trace.Runtime (TraceDraft, deletionDraft, noteTraceCandidate)

data CandidateVerdict
    = CandidateAccepted
    | CandidateRejected
    deriving (Eq, Show)

-- | Verdict memo keyed by exact candidate bytes.
newtype Feedback = Feedback (Maybe (IORef (HashMap ByteString CandidateVerdict)))

newFeedback :: CacheMode -> IO Feedback
newFeedback CacheDisabled = pure (Feedback Nothing)
newFeedback CacheEnabled = Feedback . Just <$> newIORef HashMap.empty

lookupFeedback :: Feedback -> ByteString -> IO (Maybe CandidateVerdict)
lookupFeedback (Feedback store) sql =
    maybe (pure Nothing) (fmap (HashMap.lookup sql) . readIORef) store

rememberFeedback :: Feedback -> ByteString -> CandidateVerdict -> IO ()
rememberFeedback (Feedback store) sql verdict =
    for_ store (\ref -> modifyIORef' ref (HashMap.insert sql verdict))

type CandidateBuilder = IntSet.IntSet -> IntSet.IntSet -> IO (Maybe IntSet.IntSet)

plainCandidate :: CandidateBuilder
plainCandidate _ keptInts = pure (Just keptInts)

-- | Classified seeds: previously accepted seeds commit; fresh seeds test in order.
data SeedToken
    = SeedAccepted ![Statement] !Int
    | SeedFresh [Statement] !Int !ByteString TraceDraft

-- | Per-pass adaptive scheduling state carried across accepted reductions.
data LaneState = LaneState
    { lsLastAcceptedLane :: !(Maybe StatementLane)
    , lsLaneStreak :: !Int
    , lsResumeAnchor :: !(Maybe (StatementId, Int))
    }

emptyLaneState :: LaneState
emptyLaneState = LaneState Nothing 0 Nothing

data DDMinEnv = DDMinEnv
    { ddOrigin :: !Text
    , ddTracker :: !EarlyRejectTracker
    , ddCert :: !EarlyRejectCertifier
    , ddPolicy :: !StatementSearchPolicy
    , ddFeedback :: !Feedback
    , ddBuildCandidate :: !CandidateBuilder
    , ddPool :: !OraclePool
    , ddBaseSQL :: !ByteString
    , ddAllStatements :: ![Statement]
    }

-- | Result yielded by a DDMin scheduling pass: winning lane, surviving statements, and bytes saved.
type DDMinOutcome = Maybe (StatementLane, [Statement], Int)

-- | Deduplicate a list of 'IntSet's while preserving first-seen order.
dedupIntSets :: [IntSet.IntSet] -> [IntSet.IntSet]
dedupIntSets = go HashSet.empty
    where
        go _ [] = []
        go seen (s : rest)
            | HashSet.member s seen = go seen rest
            | otherwise = s : go (HashSet.insert s seen) rest

-- | Record saved-byte telemetry when accepting an already-validated seed candidate.
commitSeedAcceptance ::
    OraclePool ->
    StatementLane ->
    FamilyTag ->
    ([Statement], Int) ->
    IO (StatementLane, [Statement], Int)
commitSeedAcceptance pool lane tag (kept, saved) = do
    recordAcceptedBytesSaved (poolMetricsStore pool) tag saved
    pure (lane, kept, saved)

-- | Memoize a conclusive oracle outcome for @sql@ in the DDMin run's feedback table.
recordDDMinVerdict :: DDMinEnv -> ByteString -> OracleOutcome -> IO ()
recordDDMinVerdict env sql = \case
    OracleAccepted -> remember CandidateAccepted
    OracleRejected -> remember CandidateRejected
    OracleInconclusive -> pure ()
    where
        remember = rememberFeedback (ddFeedback env) sql

{- | Feed the same bounded, ordered oracle window for fixed-lane and ranked searches.
A memoized acceptance stops generation, but cannot beat an earlier in-flight seed.
-}
runSeedStream ::
    DDMinEnv ->
    Maybe (IORef (HashSet.HashSet IntSet.IntSet)) ->
    [Statement] ->
    IntSet.IntSet ->
    Int ->
    [(StatementLane, FamilyTag, IntSet.IntSet)] ->
    IO DDMinOutcome
runSeedStream env seenProjections current currentInts currentLen seeds = do
    pendingBytes <- newIORef HashSet.empty
    cachedAcceptance <- newIORef Nothing
    let pool = ddPool env
        next [] = pure Nothing
        next ((lane, tag, seed) : rest) = do
            token <- classifyDDMinSeed env seenProjections lane tag current currentInts currentLen seed
            case token of
                Nothing -> next rest
                Just (SeedAccepted kept saved) ->
                    writeIORef cachedAcceptance (Just (lane, tag, kept, saved)) >> pure Nothing
                Just (SeedFresh kept count bytes draft) -> do
                    pending <- readIORef pendingBytes
                    if HashSet.member bytes pending
                        then next rest
                        else do
                            writeIORef pendingBytes (HashSet.insert bytes pending)
                            noteTraceCandidate (poolTrace pool) bytes draft
                            reportCandidateCount pool bytes count
                            pure (Just ((tag, bytes, (lane, tag, kept)), rest))
        retire _ (lane, tag, kept) bytes (outcome, _) = do
            modifyIORef' pendingBytes (HashSet.delete bytes)
            recordDDMinVerdict env bytes outcome
            pure
                (if outcome == OracleAccepted then Just (lane, tag, kept, currentLen - BS.length bytes) else Nothing)
    tested <- testOrderedGenerated pool next retire Nothing seeds
    accepted <- maybe (readIORef cachedAcceptance) (pure . Just) tested
    traverse (\(lane, tag, kept, saved) -> commitSeedAcceptance pool lane tag (kept, saved)) accepted

-- | Project, early-reject, deduplicate, and classify one candidate seed before oracle testing.
classifyDDMinSeed ::
    DDMinEnv ->
    Maybe (IORef (HashSet.HashSet IntSet.IntSet)) ->
    StatementLane ->
    FamilyTag ->
    [Statement] ->
    IntSet.IntSet ->
    Int ->
    IntSet.IntSet ->
    IO (Maybe SeedToken)
classifyDDMinSeed env maybeSeen lane tag current currentInts currentLen seedInts
    | seedInts == currentInts = pure Nothing
    | otherwise = evalContT do
        let pool = ddPool env
            store = poolMetricsStore pool
            feedback = ddFeedback env
        projection <- liftIO $ ddBuildCandidate env currentInts seedInts
        projected <- case projection of
            Nothing -> earlyExit Nothing
            Just p
                | p == currentInts -> do
                    liftIO $ recordGeneratedSkipped store "closure-projection-no-shrink"
                    earlyExit Nothing
                | otherwise -> pure p
        dupInWindow <- liftIO $ checkAndInsertSeenProjection maybeSeen projected
        when dupInWindow do
            liftIO do
                recordGeneratedSkipped store "projected-window-duplicate"
                when (projected /= seedInts) $
                    recordGeneratedSkipped store "closure-projection-duplicate"
            earlyExit Nothing

        let origin =
                ddOrigin env <> case lane of
                    LaneSubset -> "-subset"
                    LaneComplement -> "-complement"
                    LaneSingleton -> "-singleton"
            draft = deletionDraft origin (ddBaseSQL env) (ddAllStatements env) projected
            check = traceCertificateDecision (poolTrace pool) tag draft
        earlyId <- liftIO $ check (checkEarlyRejectionIdsTracked (ddTracker env) (ddCert env) projected)
        for_ earlyId \reason -> do
            liftIO $ recordEarlyRejectSkip store reason
            earlyExit Nothing

        let kept = filter (\s -> IntSet.member (unStatementId (stmtId s)) projected) current
        candidateSQL <-
            liftIO $
                timeTaggedStatementBuild
                    store
                    tag
                    (cutRemovedStatementInts (ddBaseSQL env) (ddAllStatements env) projected)
        let saved = currentLen - BS.length candidateSQL
        when (saved <= 0) do
            liftIO $
                when (projected /= seedInts) $
                    recordGeneratedSkipped store "closure-projection-no-shrink"
            earlyExit Nothing

        verdict <- liftIO $ lookupFeedback feedback candidateSQL
        case verdict of
            Just CandidateAccepted -> earlyExit (Just (SeedAccepted kept saved))
            Just CandidateRejected -> do
                liftIO do
                    recordGeneratedSkipped store "duplicate-bytes"
                    when (projected /= seedInts) $
                        recordGeneratedSkipped store "closure-projection-duplicate"
                earlyExit Nothing
            Nothing -> pure ()

        earlyBytes <-
            liftIO $ check (checkEarlyRejectionBytesTracked (ddTracker env) (ddCert env) False candidateSQL)
        for_ earlyBytes \reason -> do
            liftIO do
                recordEarlyRejectSkip store reason
                rememberFeedback feedback candidateSQL CandidateRejected
            earlyExit Nothing

        let count = IntSet.size (IntSet.intersection currentInts projected)
        pure (Just (SeedFresh kept count candidateSQL draft))

-- | Atomically check and record @projected@ in a per-window seen set to avoid duplicate projection tests.
checkAndInsertSeenProjection ::
    Maybe (IORef (HashSet.HashSet IntSet.IntSet)) -> IntSet.IntSet -> IO Bool
checkAndInsertSeenProjection Nothing _ = pure False
checkAndInsertSeenProjection (Just seenRef) projected = do
    seen <- readIORef seenRef
    if HashSet.member projected seen
        then pure True
        else writeIORef seenRef (HashSet.insert projected seen) >> pure False
