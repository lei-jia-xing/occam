-- | Per-run trace state. The reducer and ordered scheduler publish on their coordinator thread.
module Occam.Trace.Runtime (
    TraceRuntime,
    TraceDraft (..),
    TraceTicket,
    TraceAnalysis (..),
    newTraceRuntime,
    emitTrace,
    recordAnalysis,
    recordResultEvidence,
    traceStage,
    recordIncumbent,
    recordIncumbentIfChanged,
    traceSnapshotFor,
    noteTraceCandidate,
    clearTraceCandidates,
    traceReject,
    traceWindow,
    traceQueued,
    traceRetired,
    traceSettled,
    deletionDraft,
    editDraft,
    bundleDraft,
    traceSliceRetention,
    traceExactCertificate,
) where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Core.Semantics (factBarriers)
import Occam.Core.Types (
    EarlyRejectReason,
    ResultStatement,
    Span (..),
    Statement (..),
    StatementId (..),
 )
import Occam.Dependency (DependencyGraph (..), analyzeStatements, emptyGraph)
import Occam.Facts (ColumnSite (..), ColumnTarget (..), ParserEdit (..), unitStatement)
import Occam.Metrics (FamilyTag)
import Occam.Parser (ParsedSQL (..), SQLDialect, defaultParseOptions, parseSQL)
import Occam.Reducer.Statement (cutRemovedStatementInts)
import Occam.Trace

data TraceRuntime = TraceRuntime
    { sink :: !(TraceRecord -> IO ())
    , runStart :: !Word64
    , dialect :: !SQLDialect
    , nextId :: !(IORef Int)
    , snapshots :: !(IORef (Map.Map ByteString TraceSnapshot))
    , incumbent :: !(IORef ByteString)
    , drafts :: !(IORef (Map.Map ByteString TraceDraft))
    }

data TraceDraft = TraceDraft
    { draftSource :: !ByteString
    , draftOrigin :: !Text
    , draftPatch :: !TracePatch
    , draftFallback :: Maybe ByteString
    }

data TraceTicket = TraceTicket !Int !Word64

data TraceAnalysis = TraceAnalysis ![Statement] !DependencyGraph !(Maybe ResultStatement) !Bool

newTraceRuntime :: TraceSink -> TraceRun -> SQLDialect -> ByteString -> IO (Maybe TraceRuntime)
newTraceRuntime TraceDisabled _ _ _ = pure Nothing
newTraceRuntime (TraceSink callback) run sqlDialect sql = do
    start <- getMonotonicTimeNSec
    runtime <-
        TraceRuntime callback start sqlDialect
            <$> newIORef 0
            <*> newIORef Map.empty
            <*> newIORef sql
            <*> newIORef Map.empty
    emitTrace (Just runtime) (TraceRunStarted run)
    recordIncumbent (Just runtime) sql
    pure (Just runtime)

emitTrace :: Maybe TraceRuntime -> TraceEvent -> IO ()
emitTrace Nothing _ = pure ()
emitTrace (Just runtime) event = do
    now <- getMonotonicTimeNSec
    sink runtime (TraceRecord (microsBetween (runStart runtime) now) event)

microsBetween :: Word64 -> Word64 -> Int
microsBetween before after = fromIntegral ((after - before) `div` 1000)

freshId :: TraceRuntime -> IO Int
freshId runtime = atomicModifyIORef' (nextId runtime) (\n -> (n + 1, n))

recordAnalysis :: Maybe TraceRuntime -> ByteString -> TraceAnalysis -> IO ()
recordAnalysis Nothing _ _ = pure ()
recordAnalysis (Just runtime) sql (TraceAnalysis statements graph result refined) = do
    known <- Map.lookup sql <$> readIORef (snapshots runtime)
    sid <- maybe (freshId runtime) (pure . snapshotId) known
    let snapshot = makeSnapshot sid sql statements graph (result <|> (known >>= snapshotResult)) refined
    when (Just snapshot /= known) $ publishSnapshot runtime sql snapshot

recordIncumbent :: Maybe TraceRuntime -> ByteString -> IO ()
recordIncumbent Nothing _ = pure ()
recordIncumbent (Just runtime) sql = do
    snapshot <- traceSnapshotFor runtime sql
    writeIORef (incumbent runtime) sql
    emitTrace (Just runtime) (TraceIncumbentChanged (snapshotId snapshot))

-- | Publish a new incumbent snapshot only when @sql@ differs from the last recorded incumbent.
recordIncumbentIfChanged :: Maybe TraceRuntime -> ByteString -> IO ()
recordIncumbentIfChanged Nothing _ = pure ()
recordIncumbentIfChanged active@(Just runtime) sql = do
    current <- readIORef (incumbent runtime)
    when (sql /= current) $ recordIncumbent active sql

traceSnapshotFor :: TraceRuntime -> ByteString -> IO TraceSnapshot
traceSnapshotFor runtime sql = do
    known <- Map.lookup sql <$> readIORef (snapshots runtime)
    case known of
        Just snapshot -> pure snapshot
        Nothing -> do
            sid <- freshId runtime
            parsed <- parseSQL (defaultParseOptions (dialect runtime)) sql
            let (statements, graph) = case parsed of
                    Left _ -> ([], emptyGraph)
                    Right result ->
                        let units = parsedUnits result
                         in (map unitStatement units, analyzeStatements (parsedInitialSession result) units)
                snapshot = makeSnapshot sid sql statements graph Nothing False
            publishSnapshot runtime sql snapshot
            pure snapshot

makeSnapshot ::
    Int ->
    ByteString ->
    [Statement] ->
    DependencyGraph ->
    Maybe ResultStatement ->
    Bool ->
    TraceSnapshot
makeSnapshot ident sql statements graph result refined =
    TraceSnapshot
        { snapshotId = ident
        , snapshotSQL = TraceBytes sql
        , snapshotStatements = [(stmtId stmt, stmtSpan stmt) | stmt <- statements]
        , snapshotEdges =
            [(dependent, Set.toAscList deps) | (dependent, deps) <- Map.toAscList (graphEdges graph)]
        , snapshotBarriers =
            [ (stmt, barriers)
            | (stmt, facts) <- Map.toAscList (graphFacts graph)
            , let barriers = factBarriers facts
            , not (null barriers)
            ]
        , snapshotResult = result
        , snapshotRuntimeRefined = refined
        }

publishSnapshot :: TraceRuntime -> ByteString -> TraceSnapshot -> IO ()
publishSnapshot runtime sql snapshot = do
    emitTrace (Just runtime) (TraceAnalysisSnapshot snapshot)
    modifyIORef' (snapshots runtime) (Map.insert sql snapshot)

-- | Attach the producing snapshot and exact patch before a candidate is pulled by the scheduler.
noteTraceCandidate :: Maybe TraceRuntime -> ByteString -> TraceDraft -> IO ()
noteTraceCandidate Nothing _ _ = pure ()
noteTraceCandidate (Just runtime) bytes draft =
    modifyIORef' (drafts runtime) (Map.insert bytes draft)

clearTraceCandidates :: Maybe TraceRuntime -> IO ()
clearTraceCandidates Nothing = pure ()
clearTraceCandidates (Just runtime) = writeIORef (drafts runtime) Map.empty

traceReject :: Maybe TraceRuntime -> FamilyTag -> TraceDraft -> EarlyRejectReason -> Int -> IO ()
traceReject Nothing _ _ _ _ = pure ()
traceReject (Just runtime) tag draft reason elapsed = do
    snapshot <- traceSnapshotFor runtime (draftSource draft)
    let rebuilt = applyTracePatch snapshot (draftPatch draft)
        exact = draftFallback draft <|> either (const Nothing) Just rebuilt
    for_ exact $ \bytes -> do
        ident <- freshId runtime
        emitTrace (Just runtime) $
            TraceCandidateEarlyRejected
                (candidate ident snapshot tag (verifiedDraft snapshot draft bytes) bytes Nothing)
                reason
                elapsed

traceWindow :: Maybe TraceRuntime -> IO (Maybe Int)
traceWindow = traverse freshId

traceQueued ::
    Maybe TraceRuntime -> Maybe Int -> Int -> Int -> FamilyTag -> ByteString -> IO (Maybe TraceTicket)
traceQueued Nothing _ _ _ _ _ = pure Nothing
traceQueued (Just runtime) window width ordinal tag bytes = do
    registered <-
        atomicModifyIORef'
            (drafts runtime)
            (\pending -> (Map.delete bytes pending, Map.lookup bytes pending))
    draft <- case registered of
        Just noted -> pure noted
        Nothing -> do
            source <- readIORef (incumbent runtime)
            let patch = if source == bytes then PatchSpanEdits [] else PatchFullSQL (TraceBytes bytes)
            pure (TraceDraft source "oracle-check" patch Nothing)
    snapshot <- traceSnapshotFor runtime (draftSource draft)
    ident <- freshId runtime
    let position = (\wid -> TracePosition wid ordinal (ordinal `mod` width)) <$> window
    emitTrace
        (Just runtime)
        ( TraceCandidateQueued
            (candidate ident snapshot tag (verifiedDraft snapshot draft bytes) bytes position)
        )
    Just . TraceTicket ident <$> getMonotonicTimeNSec

verifiedDraft :: TraceSnapshot -> TraceDraft -> ByteString -> TraceDraft
verifiedDraft snapshot draft bytes
    | applyTracePatch snapshot (draftPatch draft) == Right bytes = draft
    | otherwise = draft {draftPatch = PatchFullSQL (TraceBytes bytes)}

candidate ::
    Int ->
    TraceSnapshot ->
    FamilyTag ->
    TraceDraft ->
    ByteString ->
    Maybe TracePosition ->
    TraceCandidate
candidate ident snapshot tag draft bytes =
    TraceCandidate
        ident
        (snapshotId snapshot)
        tag
        (draftOrigin draft)
        (draftPatch draft)
        (BS.length bytes)

traceRetired :: Maybe TraceRuntime -> Maybe TraceTicket -> TraceExecution -> IO ()
traceRetired runtime ticket = finishTrace runtime ticket TraceCandidateRetired

traceSettled ::
    Maybe TraceRuntime -> Maybe TraceTicket -> TraceSettlement -> TraceExecution -> IO ()
traceSettled runtime ticket settlement = finishTrace runtime ticket (`TraceSpeculationSettled` settlement)

finishTrace ::
    Maybe TraceRuntime ->
    Maybe TraceTicket ->
    (Int -> TraceExecution -> TraceEvent) ->
    TraceExecution ->
    IO ()
finishTrace runtime (Just (TraceTicket ident queued)) event execution = do
    now <- getMonotonicTimeNSec
    emitTrace runtime (event ident execution {executionElapsedMicros = microsBetween queued now})
finishTrace _ Nothing _ _ = pure ()

deletionDraft :: Text -> ByteString -> [Statement] -> IntSet -> TraceDraft
deletionDraft origin source statements kept =
    let patch =
            PatchStatementDeletions
                [sid | stmt <- statements, let sid = stmtId stmt, not (IntSet.member (unStatementId sid) kept)]
     in TraceDraft source origin patch (Just (cutRemovedStatementInts source statements kept))

editDraft :: Text -> ByteString -> [ParserEdit] -> TraceDraft
editDraft origin source edits =
    let patch =
            PatchSpanEdits
                [ TraceEdit
                    (Span (parserEditStart edit) (parserEditEnd edit))
                    (TraceBytes (parserEditReplacement edit))
                | edit <- edits
                ]
     in TraceDraft source origin patch Nothing

bundleDraft :: Text -> ByteString -> ColumnTarget -> TraceDraft
bundleDraft origin source target =
    let patch =
            PatchSpanEdits
                [ TraceEdit (Span (siteStart site) (siteEnd site)) (TraceBytes BS.empty)
                | site <- targetSites target
                ]
     in TraceDraft source origin patch Nothing

traceSliceRetention ::
    Maybe TraceRuntime -> ByteString -> StatementId -> Text -> [Statement] -> IO ()
traceSliceRetention Nothing _ _ _ _ = pure ()
traceSliceRetention active@(Just runtime) sql root origin retained = do
    snapshot <- traceSnapshotFor runtime sql
    emitTrace active (TraceSliceRetention (snapshotId snapshot) root origin (map stmtId retained))

traceExactCertificate :: Maybe TraceRuntime -> ByteString -> Text -> IntSet -> IntSet -> IO ()
traceExactCertificate Nothing _ _ _ _ = pure ()
traceExactCertificate active@(Just runtime) sql origin kept deleted = do
    snapshot <- traceSnapshotFor runtime sql
    emitTrace active (TraceExactCertificate (snapshotId snapshot) origin (ids kept) (ids deleted))
    where
        ids = map StatementId . IntSet.toAscList

recordResultEvidence :: Maybe TraceRuntime -> ByteString -> Maybe ResultStatement -> IO ()
recordResultEvidence _ _ Nothing = pure ()
recordResultEvidence Nothing _ _ = pure ()
recordResultEvidence (Just runtime) sql result = do
    snapshot <- traceSnapshotFor runtime sql
    when (result /= snapshotResult snapshot) $
        publishSnapshot runtime sql snapshot {snapshotResult = result}

traceStage :: Maybe TraceRuntime -> Text -> ByteString -> IO ByteString -> IO ByteString
traceStage Nothing _ _ action = action
traceStage runtime stage source action = do
    emitTrace runtime (TraceStageStarted stage)
    started <- getMonotonicTimeNSec
    result <- action
    ended <- getMonotonicTimeNSec
    emitTrace
        runtime
        (TraceStageFinished stage (microsBetween started ended) (BS.length source) (BS.length result))
    pure result
