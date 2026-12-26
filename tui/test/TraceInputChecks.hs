module Main (main) where

import Brick.BChan (BChan, newBChan, readBChan, writeBChan)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (for_, toList)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Occam.Core (
    EarlyRejectReason (EarlyRejectExactPrefix),
    OracleOutcome (OracleAccepted, OracleRejected),
    ResultStatement (..),
    Span (..),
    StatementId (..),
 )
import Occam.Metrics (FamilyTag (TagUnknown))
import Occam.Trace (
    TraceBytes (..),
    TraceCache (TraceCacheHit, TraceCacheMiss, TraceCacheUnused),
    TraceCandidate (..),
    TraceEdit (..),
    TraceEvent (..),
    TraceExactDomain (..),
    TraceExecution (..),
    TracePatch (..),
    TraceRecord (..),
    TraceRun (..),
    TraceRunResult (..),
    TraceSettlement (Canceled, CompletedUnselected),
    TraceSnapshot (..),
    encodeTraceLine,
 )
import SourceLines (SourceLine (..), SourceView (..), sliceColumns)
import SqlDiffChecks (checkSqlDiff)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import TraceInput (streamLines)
import ViewState

main :: IO ()
main =
    getArgs >>= \case
        [] -> do
            mapM_ checkExitDrain [0, 23]
            checkTimelineChanges
            checkSliceTimeline
            checkRewritePreview
            checkSourceWindow
            checkSqlDiff
            checkSummaryAndSparkline
        ["append", tracePath, suffix] -> BL.readFile suffix >>= BL.appendFile tracePath
        _ -> die "Unexpected trace-input-test arguments"

checkExitDrain :: Int64 -> IO ()
checkExitDrain prefixLength = withSystemTempDirectory "occam-tui-drain" $ \work -> do
    let tracePath = work </> "trace.jsonl"
        suffixPath = work </> "suffix.jsonl"
        sql = BS.replicate 40000 32 <> "SELECT 1;"
        bytes = BS.length sql
        started = TraceRecord 0 (TraceRunStarted (TraceRun "sqlite" "full" "default" 1 bytes 1))
        finished =
            [ TraceRecord
                1
                ( TraceAnalysisSnapshot
                    (TraceSnapshot 1 (TraceBytes sql) [(StatementId 1, Span 40000 bytes)] [] [] Nothing False)
                )
            , TraceRecord 2 (TraceIncumbentChanged 1)
            , TraceRecord 3 (TraceRunFinished (TraceRunResult "completed" "none" True bytes 1 2 0 0 0))
            ]
        (prefix, suffix) = BL.splitAt prefixLength (foldMap encodeTraceLine finished)
    BL.writeFile tracePath (encodeTraceLine started <> prefix)
    BL.writeFile suffixPath suffix
    testBinary <- getExecutablePath
    observedExit <- newIORef False
    channel <- newBChan 8
    let writerStopped = do
            seen <- atomicModifyIORef' observedExit (True,)
            when seen $ die "Writer status was polled after exit"
            -- The reader has just reached EOF. Let the child append its last records before reporting exit.
            callProcess testBinary ["append", tracePath, suffixPath]
            pure False
    problem <- withBinaryFile tracePath ReadMode (streamLines channel (Just writerStopped))
    for_ problem (die . T.unpack)
    writeBChan channel (InputEnded Nothing Nothing)
    received <- collectRecords channel
    unless (received == started : finished) $
        die ("Lost final trace records after writer exit, with prefix length " ++ show prefixLength)

checkTimelineChanges :: IO ()
checkTimelineChanges = do
    let snapshot ident sql = TraceAnalysisSnapshot (TraceSnapshot ident (TraceBytes sql) [] [] [] Nothing False)
        start =
            [ TraceRecord 0 (TraceRunStarted (TraceRun "sqlite" "full" "default" 1 18 2))
            , TraceRecord 1 (snapshot 0 "SELECT 1;SELECT 2;")
            , TraceRecord 2 (TraceIncumbentChanged 0)
            , TraceRecord 3 (TraceStageStarted "slicing")
            ]
        finish =
            [ TraceRecord 4 (snapshot 1 "SELECT 2;")
            , TraceRecord 5 (TraceIncumbentChanged 1)
            , TraceRecord 6 (TraceStageFinished "slicing" 3 18 9)
            , TraceRecord 7 (TraceStageStarted "statement-audit")
            , TraceRecord 8 (TraceStageFinished "statement-audit" 1 9 9)
            , TraceRecord 9 (TraceExactBound ExactStatementDeletions 9 9)
            , TraceRecord 10 (TraceRunFinished (TraceRunResult "completed" "none" True 9 1 2 0 0 0))
            ]
        liveStart = appendUpdate (TraceBatch start) (initialState True)
        liveSetup = appendUpdate (TraceBatch (take 1 start)) (initialState True)
        liveFinish = appendUpdate (TraceBatch finish) liveStart
        replay = appendUpdate (TraceBatch (start ++ finish)) (initialState False)
    unless (null (historyRows 24 liveSetup) && null (historyRows 24 (pausePlayback liveSetup))) $
        die "Changes should skip the setup record before the first incumbent"
    unless (cursor liveStart == 2) $
        die "Live Changes should hold the latest milestone across hidden records"
    unless (cursor liveFinish == 10) $ die "Live Changes should follow through the final status"
    unless (map fst (historyRows 24 replay) == [2, 5, 9, 10]) $
        die "Changes should show SQL updates, exact bounds, and final status"
    unless (cursor (moveFrame 1 replay) == 5) $ die "Changes should step over hidden records"
    unless (cursor (moveToEdge (-1) replay) == 2 && cursor (moveToEdge 1 replay) == 10) $
        die "Changes should navigate from the initial SQL to the final status"
    unless (cursor (searchFrames 1 replay {query = "9 B"}) == 5) $
        die "Search should find the displayed change label"
    unless (cursor (moveFrame 1 (applyFilter All replay)) == 3) $
        die "All events should restore raw trace navigation"
    unless (cursor (moveStage 1 replay) == 3) $
        die "Stage navigation should remain available from Changes"
    let held = appendUpdate (TraceBatch finish) (moveToEdge 1 liveStart)
    unless (cursor held == 2 && not (following held)) $
        die "Timeline G should hold the visible event during live updates"

checkSliceTimeline :: IO ()
checkSliceTimeline = do
    let first = StatementId 1
        second = StatementId 2
        result = StatementId 3
        source =
            TraceSnapshot
                0
                (TraceBytes "SELECT 1;SELECT 2;SELECT 3;")
                [(first, Span 0 9), (second, Span 9 18), (result, Span 18 27)]
                [(first, []), (second, []), (result, [second])]
                []
                Nothing
                False
        events =
            [ TraceAnalysisSnapshot source
            , TraceIncumbentChanged 0
            , TraceStageStarted "slicing"
            , TraceSliceRetention 0 result "result-statement" [second, result]
            , TraceCandidateQueued
                (TraceCandidate 1 0 TagUnknown "result-statement" (PatchStatementDeletions [first]) 18 Nothing)
            , TraceSliceRetention 0 first "first-interesting-prefix" [first]
            , TraceAnalysisSnapshot
                source
                    { snapshotId = 1
                    , snapshotSQL = TraceBytes "SELECT 2;SELECT 3;"
                    , snapshotStatements = [(second, Span 0 9), (result, Span 9 18)]
                    }
            , TraceIncumbentChanged 1
            , TraceAnalysisSnapshot
                source
                    { snapshotId = 2
                    , snapshotSQL = TraceBytes "SELECT 1;SELECT 3;"
                    , snapshotStatements = [(first, Span 0 9), (result, Span 9 18)]
                    }
            , TraceIncumbentChanged 2
            ]
        state = appendUpdate (TraceBatch (zipWith TraceRecord [0 ..] events)) (initialState False)
        frameAt index = currentFrame state {cursor = index}
        rootAt index = sliceRoot . snd <$> (frameAt index >>= frameSlice)
    unless (rootAt 5 == Just first && rootAt 7 == Just result) $
        die
            "A slice candidate should keep its own retention evidence after a later slice of the same source"
    unless (maybe False (T.isInfixOf "Slice #3 2/3" . timelineLabel Changes) (frameAt 7)) $
        die "Timeline should summarize the accepted slice on its shrink row"
    unless (isNothing (rootAt 9)) $
        die "An incumbent with different SQL bytes should not inherit the last candidate's slice"
    let opened = openRelationPreview state {cursor = 7, diffView = False}
        removed = moveRelation 1 opened
        preview = moveRelation 2 opened
        centered = followRelation preview
        describes f view = f <$> statementRelations view
        group label = maybe [] (map fst) . lookup label . relationGroups
    unless
        ( describes (snapshotId . relationSource) opened == Just 0
            && describes relationCenter opened == Just (Just result)
            && describes (group "Deletion targets") opened == Just [first]
            && describes (group "Requires") opened == Just [second]
            && describes (fst . relationSelected) removed == Just first
        )
        $ die "Slice preview should start at the root and expose removals from its actual source"
    unless
        ( describes relationCenter preview == Just (Just result)
            && describes (fst . relationSelected) preview == Just second
            && describes relationCenter centered == Just (Just second)
            && describes (group "Used by") centered == Just [result]
            && cursor centered == cursor opened
        )
        $ die "Previewing a dependency should hold the center until it is followed"
    unless
        (describes (snapshotId . relationSource) (openRelationPreview state {cursor = 9}) == Just 2)
        $ die "A stale proposal should fall back to the actual incumbent in the relationship preview"
    unless
        ( describes relationContext opened == Just "before candidate #1 · accepted"
            && describes relationContext (openRelationPreview state {cursor = 9}) == Just "best SQL"
        )
        $ die "A preview must distinguish pre-edit SQL from the current best, even in best view"
    let firstHop = followRelation preview {relationScroll = (5, 12)}
        secondHop = followRelation (moveRelation (-1) firstHop)
        returned = backRelation (backRelation secondHop)
    unless
        ( describes relationCenter returned == Just (Just result)
            && describes (fst . relationSelected) returned == Just second
            && relationScroll returned == (5, 12)
            && isNothing (relationPreview (backRelation returned))
            && isNothing (relationPreview (backRelation (followRelation opened)))
        )
        $ die "Back must retrace edges and SQL offsets without pushing no-op hops"
    unless (isNothing (relationPreview (moveFrame 1 centered))) $
        die "The relationship preview should close at the next trace step"

checkRewritePreview :: IO ()
checkRewritePreview = do
    let first = StatementId 1
        middle = StatementId 2
        lastId = StatementId 3
        source =
            TraceSnapshot
                0
                (TraceBytes "SELECT 1;\nSELECT 2;\nSELECT 3;")
                [(first, Span 0 8), (middle, Span 10 18), (lastId, Span 20 28)]
                [(middle, [first]), (lastId, [middle])]
                []
                Nothing
                False
        edit start = TraceEdit (Span start (start + 1)) (TraceBytes "0")
        candidate ident bytes patch = TraceCandidateQueued (TraceCandidate ident 0 TagUnknown "rewrite" patch bytes Nothing)
        events =
            [ TraceAnalysisSnapshot source
            , candidate 1 29 (PatchSpanEdits [edit 17])
            , candidate 2 29 (PatchSpanEdits [edit 27, edit 7])
            , candidate 3 9 (PatchFullSQL (TraceBytes "SELECT 0;"))
            , TraceCandidateRetired 2 (TraceExecution (Just OracleRejected) TraceCacheMiss True 1 Nothing Nothing)
            ]
        state = appendUpdate (TraceBatch (zipWith TraceRecord [0 ..] events)) (initialState False)
        previewAt index = openRelationPreview state {cursor = index}
        single = statementRelations (previewAt 1)
        multiple = statementRelations (previewAt 2)
        followed = statementRelations (followRelation (moveRelation 1 (previewAt 2)))
        replacement = statementRelations (previewAt 3)
        group label = maybe [] (map fst) . lookup label . relationGroups
    unless
        ( (relationCenter <$> single) == Just (Just middle)
            && (group "Requires" <$> single) == Just [first]
        )
        $ die "A rewrite affecting one statement should open its direct relations"
    unless
        ( (relationCenter <$> multiple) == Just Nothing
            && (group "Edit targets" <$> multiple) == Just [first, lastId]
            && (relationCenter <$> followed) == Just (Just lastId)
        )
        $ die "A rewrite affecting several statements should offer the affected statements in source order"
    unless
        ((relationContext <$> statementRelations (previewAt 4)) == Just "before candidate #2 · rejected")
        $ die "A rejected proposal should never look like an applied change"
    let fromList = moveRelation 1 (previewAt 2)
        returned = statementRelations (backRelation (followRelation fromList))
    unless
        ( (relationCenter <$> returned) == Just Nothing
            && (fst . relationSelected <$> returned) == Just lastId
            && (relationContext <$> returned) == Just "before candidate #2 · queued"
        )
        $ die "Back should restore the highlighted row of an uncentered list"
    unless ((group "Statements" <$> replacement) == Just [first, middle, lastId]) $
        die "A full replacement should let the user choose a statement from the source"

checkSourceWindow :: IO ()
checkSourceWindow = do
    unless (sliceColumns 3 2 "ab界c" == " c" && T.null (sliceColumns 0 1 "界c")) $
        die "Windowed SQL should preserve column positions when clipping a wide character"
    unless (sliceColumns 1 1 "a\x0301\&b" == "b" && sliceColumns 0 1 "a\x0301\&b" == "a\x0301") $
        die "Windowed SQL should keep combining marks with visible characters"
    let original =
            TraceSnapshot 0 (TraceBytes "SELECT 1;") [(StatementId 1, Span 0 8)] [] [] Nothing False
        refined = original {snapshotResult = Just (ResultStatement 1 0)}
        events = [TraceAnalysisSnapshot original, TraceIncumbentChanged 0, TraceAnalysisSnapshot refined]
        initial =
            refreshSource (appendUpdate (TraceBatch (zipWith TraceRecord [0 ..] events)) (initialState False))
        after = refreshSource initial {cursor = 2}
        before = refreshSource after {cursor = 1}
        badges = map lineBadges . toList . sourceLines . sqlSource
    unless (badges initial == [""] && badges after == ["  #1 result"] && badges before == [""]) $
        die "Full SQL should refresh cached badges when the trace republishes the same snapshot"

checkSummaryAndSparkline :: IO ()
checkSummaryAndSparkline = do
    unless (T.null (renderSparkline 10 []) && T.null (renderSparkline 0 [1, 2])) $
        die "renderSparkline should return empty text for empty input or zero width"
    unless (renderSparkline 8 [50, 50, 50] == "▄▄▄") $
        die "renderSparkline should render flat series at mid height"
    let curve = renderSparkline 4 [100, 90, 50, 10]
    unless (T.length curve == 4 && T.head curve == '█' && T.last curve == '▁') $
        die ("renderSparkline should descend from full to lowest block, got: " <> T.unpack curve)
    let snap0 =
            TraceSnapshot
                0
                (TraceBytes "SELECT 1; SELECT 2; SELECT 3;")
                [(StatementId 1, Span 0 8)]
                []
                []
                Nothing
                False
        snap1 = TraceSnapshot 1 (TraceBytes "SELECT 1;") [(StatementId 1, Span 0 8)] [] [] Nothing False
        cand = TraceCandidate 1 0 TagUnknown "drop" (PatchStatementDeletions [StatementId 2]) 9 Nothing
        events =
            [ TraceRunStarted (TraceRun "sqlite" "default" "fast" 4 29 3)
            , TraceAnalysisSnapshot snap0
            , TraceIncumbentChanged 0
            , TraceStageStarted "slicing"
            , TraceCandidateEarlyRejected cand EarlyRejectExactPrefix 100
            , TraceCandidateQueued cand
            , TraceCandidateQueued (cand {candidateId = 2})
            , TraceCandidateQueued (cand {candidateId = 3})
            , TraceCandidateQueued (cand {candidateId = 4})
            , TraceCandidateRetired
                1
                (TraceExecution (Just OracleAccepted) TraceCacheMiss True 5000 Nothing Nothing)
            , TraceSpeculationSettled
                2
                CompletedUnselected
                (TraceExecution (Just OracleRejected) TraceCacheMiss True 3000 Nothing Nothing)
            , TraceSpeculationSettled
                3
                CompletedUnselected
                (TraceExecution (Just OracleAccepted) TraceCacheHit False 1000 Nothing Nothing)
            , TraceSpeculationSettled
                4
                Canceled
                (TraceExecution Nothing TraceCacheUnused False 500 Nothing Nothing)
            , TraceAnalysisSnapshot snap1
            , TraceIncumbentChanged 1
            , TraceStageFinished "slicing" 12000 29 9
            ]
        st = appendUpdate (TraceBatch (zipWith TraceRecord [0 ..] events)) (initialState False)
        summary = buildTraceSummary st
    unless (tsInitialBytes summary == 29 && tsCurrentBytes summary == 9) $
        die ("Unexpected summary bytes: " <> show summary)
    unless
        ( tsAccepted summary == 2
            && tsRejected summary == 1
            && tsCertSkips summary == 1
            && tsPhysicalCalls summary == 2
            && tsCacheHits summary == 1
        )
        $ die ("Unexpected summary counts: " <> show summary)
    unless
        ( any
            ( \ss ->
                ssName ss == "slicing"
                    && ssBytesSaved ss == 20
                    && ssBytesAdded ss == 0
                    && ssShrinks ss == 1
                    && ssReplacements ss == 0
                    && ssMicros ss == 12000
            )
            (tsStages summary)
        )
        $ die ("Unexpected stage summary: " <> show (tsStages summary))
    unless (all (\ss -> ssName ss /= "setup" || ssMicros ss == 0) (tsStages summary)) $
        die ("Finished stage time leaked into setup: " <> show (tsStages summary))
    -- Growing anonymization (48 B -> 51 B) attributes elapsed time to anonymize and reports growth, not a shrink.
    let grow0 =
            TraceSnapshot
                0
                (TraceBytes "CREATE TABLE x(y); SELECT count(*) AS n FROM x;\n")
                [(StatementId 1, Span 0 17), (StatementId 2, Span 19 46)]
                []
                []
                Nothing
                False
        grow1 =
            TraceSnapshot
                1
                (TraceBytes "CREATE TABLE t0(c0); SELECT count(*) AS n FROM t0;\n")
                [(StatementId 1, Span 0 19), (StatementId 2, Span 21 49)]
                []
                []
                Nothing
                False
        growEvents =
            [ TraceRunStarted (TraceRun "sqlite" "default" "fast" 1 48 2)
            , TraceAnalysisSnapshot grow0
            , TraceIncumbentChanged 0
            , TraceStageStarted "anonymize"
            , TraceAnalysisSnapshot grow1
            , TraceIncumbentChanged 1
            , TraceStageFinished "anonymize" 2354 48 51
            , TraceRunFinished (TraceRunResult "completed" "not-established" True 51 2 2 0 0 0)
            ]
        growSummary =
            buildTraceSummary
                (appendUpdate (TraceBatch (zipWith TraceRecord [0 ..] growEvents)) (initialState False))
        growSizeLine = formatSummarySizeLine growSummary
    unless
        ( any
            ( \ss ->
                ssName ss == "anonymize"
                    && ssMicros ss == 2354
                    && ssShrinks ss == 0
                    && ssReplacements ss == 1
                    && ssBytesSaved ss == 0
                    && ssBytesAdded ss == 3
                    && formatStageDelta ss == "+3 B"
            )
            (tsStages growSummary)
        )
        $ die ("Unexpected anonymize growth stage summary: " <> show (tsStages growSummary))
    unless (all (\ss -> ssName ss /= "setup" || ssMicros ss == 0) (tsStages growSummary)) $
        die ("Anonymize stage time leaked into setup: " <> show (tsStages growSummary))
    unless (tsChanged growSummary && growSizeLine == "48 B → 51 B (+3 B, +6.2%) · 2 stmts") $
        die ("Unexpected growth size line: " <> T.unpack growSizeLine)
    -- Equal-size replacement (55 B -> 55 B) reports replaced, not unchanged or a shrink.
    let same0 =
            TraceSnapshot
                0
                (TraceBytes "CREATE TABLE hr(id INT); SELECT count(*) AS n FROM hr;\n")
                [(StatementId 1, Span 0 23), (StatementId 2, Span 25 53)]
                []
                []
                Nothing
                False
        same1 =
            TraceSnapshot
                1
                (TraceBytes "CREATE TABLE t0(c0 INT); SELECT count(*) AS n FROM t0;\n")
                [(StatementId 1, Span 0 23), (StatementId 2, Span 25 53)]
                []
                []
                Nothing
                False
        sameEvents =
            [ TraceRunStarted (TraceRun "sqlite" "default" "fast" 1 55 2)
            , TraceAnalysisSnapshot same0
            , TraceIncumbentChanged 0
            , TraceStageStarted "anonymize"
            , TraceAnalysisSnapshot same1
            , TraceIncumbentChanged 1
            , TraceStageFinished "anonymize" 1500 55 55
            ]
        sameSummary =
            buildTraceSummary
                (appendUpdate (TraceBatch (zipWith TraceRecord [0 ..] sameEvents)) (initialState False))
        sameSizeLine = formatSummarySizeLine sameSummary
    unless (tsChanged sameSummary && sameSizeLine == "55 B → 55 B (replaced) · 2 stmts") $
        die ("Unexpected equal-size replacement size line: " <> T.unpack sameSizeLine)

collectRecords :: BChan Update -> IO [TraceRecord]
collectRecords channel =
    readBChan channel >>= \case
        TraceBatch records -> (records ++) <$> collectRecords channel
        InputEnded _ _ -> pure []
