-- | Oracle-gated tiered noncontiguous deletion group proposals.
module Occam.Reducer.Groups (
    proposeGroupDeletionsWithAnalysis,
) where

import Control.Applicative (empty)
import Control.Monad (guard, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (runMaybeT)
import Data.Aeson (toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.HashSet qualified as HashSet
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IntSet
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Occam.Certificate (
    EarlyRejectCertifier,
    EarlyRejectTracker,
    checkEarlyRejectionBytesTracked,
    checkEarlyRejectionIdsTracked,
    traceCertificateDecision,
 )
import Occam.Core.Oracle (OracleOutcome (..))
import Occam.Core.Types (ResultStatement, Statement (..), StatementId (..))
import Occam.Logger (Logger, logInfo')
import Occam.Metrics (FamilyTag (..), recordAcceptedBytesSaved)
import Occam.Pool (
    OraclePool,
    poolMetricsStore,
    poolTrace,
    reportCandidateCount,
    testOrderedTagged,
 )
import Occam.Proposals (
    DeletionProposalGroup (..),
    GroupProposalPlan (..),
    extractDeletionProposalPlanWithExtraTx,
    isNoncontiguousIn,
 )
import Occam.Reducer.Statement (cutRemovedStatementInts, statementIdsInt)
import Occam.Reducer.Support (
    SQLAnalysis (..),
    recordEarlyRejectSkip,
    rejectTraced,
    timeTaggedStatementBuild,
 )

import Occam.Trace.Runtime (deletionDraft, noteTraceCandidate, traceStage)

data GroupProposalEnv = GroupProposalEnv
    { gpTracker :: !EarlyRejectTracker
    , gpCert :: !EarlyRejectCertifier
    , gpLogger :: !Logger
    , gpPool :: !OraclePool
    , gpBaseSQL :: !ByteString
    , gpStatements :: ![Statement]
    , gpCurrentInts :: !(IORef IntSet.IntSet)
    , gpCurrentSQL :: !(IORef ByteString)
    , gpSeen :: !(IORef (HashSet.HashSet ByteString))
    }

{- | Probe tiered noncontiguous deletion proposals derived from dependency
components, relation lifecycles, and transaction/savepoint boundaries.
Rejected groups leave their members eligible for contiguous search and audit.
-}
proposeGroupDeletionsWithAnalysis ::
    EarlyRejectTracker ->
    EarlyRejectCertifier ->
    Logger ->
    OraclePool ->
    SQLAnalysis ->
    Maybe ResultStatement ->
    [(T.Text, IntSet.IntSet)] ->
    ByteString ->
    IO ByteString
proposeGroupDeletionsWithAnalysis tracker cert logger pool analysis observedResult extraTxBlocks sql
    | length statements < 2 = pure sql
    | otherwise = traceStage (poolTrace pool) "semantic-groups" sql do
        currentIntsRef <- newIORef (statementIdsInt statements)
        currentSQLRef <- newIORef sql
        seenRef <- newIORef (HashSet.singleton sql)
        let env = GroupProposalEnv tracker cert logger pool sql statements currentIntsRef currentSQLRef seenRef
            plan =
                extractDeletionProposalPlanWithExtraTx
                    (analyzedSession analysis)
                    statements
                    (analyzedGraph analysis)
                    observedResult
                    extraTxBlocks
        probeProposalTier env "weak-group" (planWeakGroups plan)
        probeProposalTier env "weak-tx-block" (planWeakTxBlocks plan)
        probeProposalTier env "strong-tx-block" (planStrongTxBlocks plan)
        probeProposalTier env "tx-wrapper" (planTxWrappers plan)
        probeProposalTier env "indirect-relation" (planIndirectRelations plan)
        readIORef currentSQLRef
    where
        statements = analyzedStatements analysis

tryDeleteProposalGroup :: GroupProposalEnv -> T.Text -> T.Text -> IntSet.IntSet -> IO Bool
tryDeleteProposalGroup env kind label removed = fmap (fromMaybe False) . runMaybeT $ do
    let pool = gpPool env
        store = poolMetricsStore pool
    currentInts <- liftIO $ readIORef (gpCurrentInts env)
    currentSQL <- liftIO $ readIORef (gpCurrentSQL env)
    let effectiveRemoved = removed `IntSet.intersection` currentInts
        keptInts = currentInts `IntSet.difference` effectiveRemoved
        draft = deletionDraft ("group " <> kind <> " / " <> label) (gpBaseSQL env) (gpStatements env) keptInts
    guard (not (IntSet.null effectiveRemoved) && not (IntSet.null keptInts))
    rejectTraced
        (poolTrace pool)
        TagStatementComplement
        draft
        store
        (checkEarlyRejectionIdsTracked (gpTracker env) (gpCert env) keptInts)
    candidateSQL <-
        liftIO $
            timeTaggedStatementBuild
                store
                TagStatementComplement
                (cutRemovedStatementInts (gpBaseSQL env) (gpStatements env) keptInts)
    seen <- liftIO $ readIORef (gpSeen env)
    guard (BS.length candidateSQL < BS.length currentSQL && not (HashSet.member candidateSQL seen))
    earlyBytes <-
        liftIO $
            traceCertificateDecision (poolTrace pool) TagStatementComplement draft $
                checkEarlyRejectionBytesTracked (gpTracker env) (gpCert env) False candidateSQL
    for_ earlyBytes \reason -> do
        liftIO do
            recordEarlyRejectSkip store reason
            modifyIORef' (gpSeen env) (HashSet.insert candidateSQL)
        empty
    liftIO do
        noteTraceCandidate (poolTrace pool) candidateSQL draft
        testProposalGroupCandidate
            env
            kind
            label
            currentInts
            currentSQL
            effectiveRemoved
            keptInts
            candidateSQL

testProposalGroupCandidate ::
    GroupProposalEnv ->
    T.Text ->
    T.Text ->
    IntSet.IntSet ->
    ByteString ->
    IntSet.IntSet ->
    IntSet.IntSet ->
    ByteString ->
    IO Bool
testProposalGroupCandidate env kind label currentInts currentSQL effectiveRemoved keptInts candidateSQL = do
    let pool = gpPool env
    reportCandidateCount pool candidateSQL (IntSet.size keptInts)
    outcomes <- testOrderedTagged pool [(TagStatementComplement, candidateSQL)]
    case outcomes of
        (OracleAccepted, _) : _ -> do
            let currentStmts =
                    filter (\s -> IntSet.member (unStatementId (stmtId s)) currentInts) (gpStatements env)
                noncontig = isNoncontiguousIn currentStmts effectiveRemoved
                saved = BS.length currentSQL - BS.length candidateSQL
            recordAcceptedBytesSaved (poolMetricsStore pool) TagStatementComplement saved
            writeIORef (gpCurrentInts env) keptInts
            writeIORef (gpCurrentSQL env) candidateSQL
            modifyIORef' (gpSeen env) (HashSet.insert candidateSQL)
            logInfo'
                (gpLogger env)
                "reducer"
                "Dependency group deletion accepted"
                [ ("group_kind", toJSON kind)
                , ("group_label", toJSON label)
                , ("noncontiguous", toJSON noncontig)
                , ("statements_removed", toJSON (IntSet.size effectiveRemoved))
                , ("bytes_saved", toJSON saved)
                ]
            pure True
        _ -> do
            modifyIORef' (gpSeen env) (HashSet.insert candidateSQL)
            pure False

splitGroupsByBytes :: [DeletionProposalGroup] -> ([DeletionProposalGroup], [DeletionProposalGroup])
splitGroupsByBytes [] = ([], [])
splitGroupsByBytes [x] = ([x], [])
splitGroupsByBytes gs =
    let (l, r) = go 0 [] gs
     in if null r then splitAt (length gs `div` 2) gs else (l, r)
    where
        target = max 1 (sum (map proposalBytes gs) `div` 2)
        go _ accGroups [] = (reverse accGroups, [])
        go _ accGroups [x] = (reverse (x : accGroups), [])
        go !acc accGroups (x : xs)
            | acc + proposalBytes x >= target && not (null accGroups) = (reverse accGroups, x : xs)
            | otherwise = go (acc + proposalBytes x) (x : accGroups) xs

-- | Probe the whole tier and each subtree whose union could not be removed.
probeProposalTier :: GroupProposalEnv -> T.Text -> [DeletionProposalGroup] -> IO ()
probeProposalTier env tierKind = probe (tierKind <> "-union") "union"
    where
        probe kind label groups = do
            current <- readIORef (gpCurrentInts env)
            let active = filter (not . IntSet.disjoint current . proposalStatements) groups
            case active of
                [] -> pure ()
                [single] -> do
                    _ <- tryDeleteProposalGroup env tierKind (proposalLabel single) (proposalStatements single)
                    pure ()
                _ -> do
                    accepted <- tryDeleteProposalGroup env kind label (IntSet.unions (map proposalStatements active))
                    unless accepted $ do
                        let (left, right) = splitGroupsByBytes active
                        probe (tierKind <> "-bisect") "left-half" left
                        probe (tierKind <> "-bisect") "right-half" right
