-- | Shared playback state for file and live traces.
module ViewState (
    Update (..),
    Focus (..),
    Filter (..),
    InputMode (..),
    IncumbentChange (..),
    StageSummary (..),
    TraceSummary (..),
    CandidateState (..),
    SliceRetention (..),
    StatementRelations (..),
    World (..),
    Frame (..),
    ViewState (..),
    initialState,
    appendUpdate,
    currentFrame,
    currentWorld,
    lookupSnapshot,
    currentSource,
    historyRows,
    moveFrame,
    moveToEdge,
    moveAccepted,
    moveStage,
    openRelationPreview,
    moveRelation,
    followRelation,
    backRelation,
    statementRelations,
    followEnd,
    pausePlayback,
    searchFrames,
    applyFilter,
    candidateFor,
    frameSlice,
    sliceRatio,
    resultStatementId,
    statementLabel,
    eventLabel,
    eventSearchText,
    timelineLabel,
    changeReason,
    stageName,
    showText,
    refreshSource,
    sqlSource,
    relationSourceView,
    statementBytes,
    sliceSummary,
    buildTraceSummary,
    formatSummarySizeLine,
    formatStageDelta,
    formatStageMicros,
    renderSparkline,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (elemIndex, find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core (
    BarrierScope (..),
    OracleOutcome (..),
    ResultStatement (..),
    ScopedBarrier (..),
    Span (..),
    StatementId (..),
 )
import Occam.Facts (editCategoryName)
import Occam.Metrics (FamilyTag (..))
import Occam.Trace
import SourceLines
import SqlDiff (unifiedDiff)
import System.Exit (ExitCode)

data Update = TraceBatch ![TraceRecord] | InputEnded !(Maybe ExitCode) !(Maybe Text)
data Focus = SqlFocus | TimelineFocus deriving (Eq, Show)
data Filter = Changes | All | Accepted | CertSkips | Window | Stage
    deriving (Eq, Show, Enum, Bounded)
data InputMode = Browse | PendingG | SearchInput !Text | FilterMenu !Filter | HelpView | SummaryView

data CandidateState = CandidateState
    { proposal :: !TraceCandidate
    , decision :: !Text
    , elapsed :: !(Maybe Int)
    , candidateSlice :: !(Maybe SliceRetention)
    }

data SliceRetention = SliceRetention
    { sliceRoot :: !StatementId
    , sliceOrigin :: !Text
    , sliceKept :: !IntSet
    }

type StatementRef = (StatementId, Span)

data RelationPreview = RelationPreview
    { previewSource :: !TraceSnapshot
    , previewSlice :: !(Maybe SliceRetention)
    , previewChanges :: !(Text, [StatementRef])
    , previewCenter :: !(Maybe StatementId)
    , previewSelection :: !StatementId
    , previewContext :: !Text
    , previewTrail :: ![(Maybe StatementId, StatementId, (Int, Int))]
    -- ^ Previous center, highlighted statement and SQL scroll.
    }

data StatementRelations = StatementRelations
    { relationSource :: !TraceSnapshot
    , relationSlice :: !(Maybe SliceRetention)
    , relationContext :: !Text
    , relationCenter :: !(Maybe StatementId)
    , relationSelected :: !StatementRef
    , relationGroups :: ![(Text, [StatementRef])]
    }

data World = World
    { run :: !(Maybe TraceRun)
    , stages :: ![Text]
    , snapshots :: !(IntMap (Int, TraceSnapshot))
    , incumbent :: !(Maybe Int)
    , proposals :: !(IntMap CandidateState)
    , lastProposal :: !(Maybe Int)
    , physicalCalls :: !Int
    , retention :: !(IntMap SliceRetention)
    , finalResult :: !(Maybe TraceRunResult)
    }

data IncumbentChange
    = IncumbentShrunk !Int
    | IncumbentReplaced
    | IncumbentGrew !Int
    deriving (Eq, Show)

data Frame = Frame
    { record :: !TraceRecord
    , world :: !World
    , acceptedShrink :: !Bool
    , frameChange :: !(Maybe IncumbentChange)
    }

data ViewState = ViewState
    { frames :: !(Seq Frame)
    , milestones :: !IntSet
    , tailWorld :: !World
    , cursor :: !Int
    , relationPreview :: !(Maybe RelationPreview)
    , live :: !Bool
    , following :: !Bool
    , parkOnInitial :: !Bool
    , ended :: !Bool
    , exitCode :: !(Maybe ExitCode)
    , problem :: !(Maybe Text)
    , focus :: !Focus
    , diffView :: !Bool
    , filterMode :: !Filter
    , filterStage :: !(Maybe Text)
    , query :: !Text
    , searchHighlighted :: !Bool
    , inputMode :: !InputMode
    , keyMessage :: !(Maybe Text)
    , sourceCache :: !(SourceKey, SourceView)
    -- ^ SQL pane lines for the selected source snapshot and candidate.
    , relationCache :: !(Maybe ((Int, StatementId), SourceView))
    , sqlScroll :: !(Int, Int)
    -- ^ First visible row and column of the SQL pane.
    , relationScroll :: !(Int, Int)
    -- ^ First visible row and column of the Relations SQL preview.
    }

data SourceKey = WaitingForSQL | SnapshotSource !Int !(Maybe Int) | CandidateSource !Int !Int
    deriving (Eq)

emptyWorld :: World
emptyWorld =
    World
        { run = Nothing
        , stages = []
        , snapshots = IntMap.empty
        , incumbent = Nothing
        , proposals = IntMap.empty
        , lastProposal = Nothing
        , physicalCalls = 0
        , retention = IntMap.empty
        , finalResult = Nothing
        }

initialState :: Bool -> ViewState
initialState isLive =
    ViewState
        { frames = Seq.empty
        , milestones = IntSet.empty
        , tailWorld = emptyWorld
        , cursor = 0
        , relationPreview = Nothing
        , live = isLive
        , following = isLive
        , parkOnInitial = not isLive
        , ended = False
        , exitCode = Nothing
        , problem = Nothing
        , focus = TimelineFocus
        , diffView = True
        , filterMode = Changes
        , filterStage = Nothing
        , query = ""
        , searchHighlighted = False
        , inputMode = Browse
        , keyMessage = Nothing
        , sourceCache = (WaitingForSQL, buildSqlSource (Nothing, Nothing))
        , relationCache = Nothing
        , sqlScroll = (0, 0)
        , relationScroll = (0, 0)
        }

-- | Rebuild the cached lines when the selected content changes.
refreshSource :: ViewState -> ViewState
refreshSource state = state {sourceCache = sql, relationCache = relations}
    where
        source = currentSource state
        key = case source of
            (Just snapshot, Just candidate) -> CandidateSource (snapshotId snapshot) (candidateId candidate)
            (Just snapshot, Nothing) ->
                -- The same bytes can acquire new result and barrier annotations during replay.
                let ident = snapshotId snapshot
                 in SnapshotSource ident (fst <$> IntMap.lookup ident (snapshots (currentWorld state)))
            _ -> WaitingForSQL
        sql
            | key == fst (sourceCache state) = sourceCache state
            | otherwise = (key, buildSqlSource source)
        relationKey = (cursor state,) . previewSelection <$> relationPreview state
        relations
            | relationKey == (fst <$> relationCache state) = relationCache state
            | Just selected <- relationKey = (selected,) . buildRelationSource <$> statementRelations state
            | otherwise = Nothing

sqlSource :: ViewState -> SourceView
sqlSource = snd . sourceCache

relationSourceView :: ViewState -> Maybe SourceView
relationSourceView = fmap snd . relationCache

buildSqlSource :: (Maybe TraceSnapshot, Maybe TraceCandidate) -> SourceView
buildSqlSource = \case
    (Nothing, _) -> sourceView [plainLine PlainLine "Waiting for SQL"]
    (Just snapshot, Nothing) -> sourceView (codeLines 0 (statementMarkers snapshot) (unTraceBytes (snapshotSQL snapshot)))
    (Just snapshot, Just candidate) -> sourceView $ case unifiedDiff snapshot (candidatePatch candidate) of
        Right hunks -> diffLines hunks
        Left err -> map (plainLine ErrorLine . safeText) (T.lines (T.pack err))

statementMarkers :: TraceSnapshot -> IntMap [Text]
statementMarkers snapshot = go 0 (BS.elemIndices 10 source) (snapshotStatements snapshot)
    where
        source = unTraceBytes (snapshotSQL snapshot)
        barriers = Map.fromList (snapshotBarriers snapshot)
        target = resultStatementId snapshot
        go _ _ [] = IntMap.empty
        go !line remaining ((sid, Span start _) : more) =
            let (newlines, rest) = span (< start) remaining
                currentLine = line + length newlines
                badges = case Map.findWithDefault [] sid barriers of
                    [] -> ""
                    scopes | any ((== GlobalScope) . barrierScope) scopes -> " global"
                    _ -> " scoped"
                label = statementLabel sid <> (if target == Just sid then " result" else "") <> badges
                remainingMarkers = go currentLine rest more
             in if target == Just sid || not (T.null badges)
                    then IntMap.insertWith (++) currentLine [label] remainingMarkers
                    else remainingMarkers

-- | Explanation, SQL, and barriers for the statement selected in Relations.
buildRelationSource :: StatementRelations -> SourceView
buildRelationSource relations = sourceView (explanation ++ sql ++ details)
    where
        snapshot = relationSource relations
        (sid, spanValue@(Span start _)) = relationSelected relations
        line = BS.count 10 (BS.take start (unTraceBytes (snapshotSQL snapshot)))
        sql = codeLines line IntMap.empty (statementBytes snapshot spanValue)
        barriers = fromMaybe [] (lookup sid (snapshotBarriers snapshot))
        explanation =
            [ plainLine NoteLine (sliceExplanation snapshot slice sid)
            | Just slice <- [relationSlice relations]
            ]
        details =
            [entry | not (null barriers), entry <- [plainLine PlainLine "", plainLine NoteLine "Barriers"]]
                ++ concatMap barrierLines barriers
        barrierLines (ScopedBarrier scope reason note) =
            map
                (plainLine PlainLine)
                (T.splitOn "\n" (safeText (showText reason <> " · " <> showText scope <> maybe "" (" · " <>) note)))

statementBytes :: TraceSnapshot -> Span -> ByteString
statementBytes snapshot (Span start end) =
    BS.take (end - start) (BS.drop start (unTraceBytes (snapshotSQL snapshot)))

sliceExplanation :: TraceSnapshot -> SliceRetention -> StatementId -> Text
sliceExplanation snapshot slice sid
    | sid == root = sliceSummary snapshot slice
    | IntSet.notMember (unStatementId sid) (sliceKept slice) =
        "Outside slice rooted at " <> statementLabel root
    | sliceOrigin slice `elem` ["result-statement", "last-statement", "first-interesting-prefix"]
    , Just path <- retentionPath snapshot slice sid =
        "Kept via " <> T.intercalate " → " (map statementLabel path)
    | otherwise = "Kept in slice rooted at " <> statementLabel root
    where
        root = sliceRoot slice

retentionPath :: TraceSnapshot -> SliceRetention -> StatementId -> Maybe [StatementId]
retentionPath snapshot slice target = walk (Set.singleton root) (Seq.singleton (root, [root]))
    where
        root = sliceRoot slice
        edges = Map.fromList (snapshotEdges snapshot)
        walk seen queue = case Seq.viewl queue of
            Seq.EmptyL -> Nothing
            (sid, path) Seq.:< rest
                | sid == target -> Just (reverse path)
                | otherwise ->
                    let next = [(parent, parent : path) | parent <- Map.findWithDefault [] sid edges, remaining parent]
                        remaining parent = Set.notMember parent seen && IntSet.member (unStatementId parent) (sliceKept slice)
                        visited = foldl' (\known (parent, _) -> Set.insert parent known) seen next
                     in walk visited (rest <> Seq.fromList next)

sliceSummary :: TraceSnapshot -> SliceRetention -> Text
sliceSummary snapshot slice =
    rootLabel <> statementLabel root <> " · " <> sliceRatio snapshot slice <> " kept"
    where
        root = sliceRoot slice
        rootLabel = if resultStatementId snapshot == Just root then "Result " else "Root "

appendUpdate :: Update -> ViewState -> ViewState
appendUpdate (InputEnded code message) state =
    state
        { ended = True
        , exitCode = code
        , problem = message
        }
appendUpdate (TraceBatch batch) state
    | following state = followEnd (foldl' append state batch)
    | otherwise = foldl' append state batch
    where
        append current entry =
            let previous = tailWorld current
                next = applyEvent index previous (traceEvent entry)
                change = case (incumbent previous >>= lookupSnapshot previous, incumbent next >>= lookupSnapshot next) of
                    (Just prevSnap, Just nextSnap)
                        | incumbent previous /= incumbent next ->
                            let prevBytes = BS.length (unTraceBytes (snapshotSQL prevSnap))
                                nextBytes = BS.length (unTraceBytes (snapshotSQL nextSnap))
                             in Just $ case compare nextBytes prevBytes of
                                    LT -> IncumbentShrunk (prevBytes - nextBytes)
                                    EQ -> IncumbentReplaced
                                    GT -> IncumbentGrew (nextBytes - prevBytes)
                    _ -> Nothing
                shrink = isJust change
                firstIncumbent = isNothing (incumbent previous) && isJust (incumbent next)
                index = Seq.length (frames current)
                history = frames current Seq.|> Frame entry next shrink change
                parked = if firstIncumbent && parkOnInitial current then index else cursor current
             in current
                    { frames = history
                    , milestones =
                        if isMilestone (traceEvent entry)
                            then IntSet.insert index (milestones current)
                            else milestones current
                    , tailWorld = next
                    , cursor = parked
                    , parkOnInitial = parkOnInitial current && not firstIncumbent
                    }

applyEvent :: Int -> World -> TraceEvent -> World
applyEvent index before = \case
    TraceRunStarted info -> before {run = Just info}
    TraceAnalysisSnapshot snapshot ->
        before {snapshots = IntMap.insert (snapshotId snapshot) (index, snapshot) (snapshots before)}
    TraceIncumbentChanged ident -> before {incumbent = Just ident}
    TraceStageStarted name -> before {stages = name : stages before}
    TraceStageFinished name _ _ _ ->
        before
            { stages = case dropWhile (/= name) (stages before) of
                _ : rest -> rest
                [] -> []
            }
    TraceExactBound {} -> before
    TraceCandidateQueued candidate -> insertCandidate before candidate "queued" Nothing
    TraceCandidateEarlyRejected candidate reason us ->
        insertCandidate before candidate ("certificate " <> showText reason) (Just us)
    TraceCandidateRetired ident execution ->
        finishCandidate
            before
            ident
            (maybe "no verdict" verdictLabel (executionOutcome execution))
            execution
    TraceSpeculationSettled ident settlement execution ->
        let detail = case executionOutcome execution of
                Just verdict -> " / " <> verdictLabel verdict
                Nothing -> ""
         in finishCandidate before ident (settlementLabel settlement <> detail) execution
    TraceExactCertificate {} -> before
    TraceSliceRetention ident root origin retained ->
        before
            { retention =
                IntMap.insert ident (SliceRetention root origin (statementIds retained)) (retention before)
            }
    TraceRunFinished summary ->
        before
            { finalResult = Just summary
            , stages = []
            , physicalCalls = resultPhysicalCalls summary
            }

insertCandidate :: World -> TraceCandidate -> Text -> Maybe Int -> World
insertCandidate before candidate label elapsedMicros =
    before
        { proposals =
            IntMap.insert ident (CandidateState candidate label elapsedMicros slice) (proposals before)
        , lastProposal = Just ident
        }
    where
        ident = candidateId candidate
        -- Capture the slice when the proposal arrives. A later slice can reuse this snapshot.
        slice = do
            PatchStatementDeletions removed <- Just (candidatePatch candidate)
            let sourceId = candidateSnapshotId candidate
            evidence <- IntMap.lookup sourceId (retention before)
            guard (candidateOrigin candidate == sliceOrigin evidence)
            source <- lookupSnapshot before sourceId
            let kept = statementIds (map fst (snapshotStatements source)) `IntSet.difference` statementIds removed
            guard (kept == sliceKept evidence)
            pure evidence

statementIds :: [StatementId] -> IntSet
statementIds = IntSet.fromList . map unStatementId

finishCandidate :: World -> Int -> Text -> TraceExecution -> World
finishCandidate before ident label execution =
    case IntMap.lookup ident (proposals before) of
        Nothing -> before
        Just previous ->
            before
                { proposals =
                    IntMap.insert
                        ident
                        (previous {decision = label <> cacheLabel, elapsed = Just (executionElapsedMicros execution)})
                        (proposals before)
                , lastProposal = Just ident
                , physicalCalls = physicalCalls before + fromEnum (executionPhysical execution)
                }
    where
        cacheLabel = case executionCache execution of
            TraceCacheHit -> " · hit"
            TraceCacheJoin -> " · join"
            _ -> ""

currentFrame :: ViewState -> Maybe Frame
currentFrame state = Seq.lookup (cursor state) (frames state)

currentWorld :: ViewState -> World
currentWorld state = maybe emptyWorld world (currentFrame state)

incumbentSnapshot :: World -> Maybe TraceSnapshot
incumbentSnapshot before = incumbent before >>= lookupSnapshot before

lookupSnapshot :: World -> Int -> Maybe TraceSnapshot
lookupSnapshot at ident = snd <$> IntMap.lookup ident (snapshots at)

currentSource :: ViewState -> (Maybe TraceSnapshot, Maybe TraceCandidate)
currentSource state
    | diffView state
    , Just item <- currentFrame state >>= candidateFor =
        let candidate = proposal item
         in (lookupSnapshot selected (candidateSnapshotId candidate), Just candidate)
    | diffView state
    , Just sourceId <- currentFrame state >>= eventSource =
        (lookupSnapshot selected sourceId, Nothing)
    | otherwise = (incumbentSnapshot selected, Nothing)
    where
        selected = currentWorld state
        eventSource frame = case traceEvent (record frame) of
            TraceAnalysisSnapshot snapshot -> Just (snapshotId snapshot)
            TraceSliceRetention sourceId _ _ _ -> Just sourceId
            TraceExactCertificate sourceId _ _ _ -> Just sourceId
            _ -> Nothing

candidateFor :: Frame -> Maybe CandidateState
candidateFor frame = do
    ident <- case traceEvent (record frame) of
        TraceCandidateQueued candidate -> Just (candidateId candidate)
        TraceCandidateEarlyRejected candidate _ _ -> Just (candidateId candidate)
        TraceCandidateRetired cid _ -> Just cid
        TraceSpeculationSettled cid _ _ -> Just cid
        TraceIncumbentChanged _ -> lastProposal (world frame)
        _ -> Nothing
    IntMap.lookup ident (proposals (world frame))

frameSlice :: Frame -> Maybe (TraceSnapshot, SliceRetention)
frameSlice frame = case traceEvent (record frame) of
    TraceSliceRetention ident _ _ _ ->
        (,) <$> source ident <*> IntMap.lookup ident (retention (world frame))
    _ -> do
        item <- candidateFor frame
        evidence <- candidateSlice item
        let candidate = proposal item
        snapshot <- source (candidateSnapshotId candidate)
        guard (candidateMatchesFrame frame snapshot candidate)
        pure (snapshot, evidence)
    where
        source = lookupSnapshot (world frame)

-- An incumbent update does not carry a candidate ID.
candidateMatchesFrame :: Frame -> TraceSnapshot -> TraceCandidate -> Bool
candidateMatchesFrame frame snapshot candidate = case traceEvent (record frame) of
    TraceIncumbentChanged ident ->
        case lookupSnapshot (world frame) ident of
            Just accepted ->
                applyTracePatch snapshot (candidatePatch candidate) == Right (unTraceBytes (snapshotSQL accepted))
            Nothing -> False
    _ -> True

sliceRatio :: TraceSnapshot -> SliceRetention -> Text
sliceRatio snapshot evidence =
    showText (IntSet.size (sliceKept evidence))
        <> "/"
        <> showText (length (snapshotStatements snapshot))

resultStatementId :: TraceSnapshot -> Maybe StatementId
resultStatementId snapshot = do
    ResultStatement count index <- snapshotResult snapshot
    let statements = snapshotStatements snapshot
    guard (count == length statements && index >= 0)
    fst <$> listToMaybe (drop index statements)

statementLabel :: StatementId -> Text
statementLabel sid = "#" <> showText (unStatementId sid)

stageName :: Frame -> Text
stageName frame = case traceEvent (record frame) of
    TraceStageFinished name _ _ _ -> name
    _ -> fromMaybe "setup" (listToMaybe (stages (world frame)))

matchesFilter :: ViewState -> Frame -> Bool
matchesFilter state frame = case filterMode state of
    Changes -> isMilestone (traceEvent (record frame))
    All -> True
    Accepted -> acceptedShrink frame
    CertSkips -> case traceEvent (record frame) of
        TraceCandidateEarlyRejected {} -> True
        TraceExactCertificate {} -> True
        _ -> False
    Window ->
        maybe False ((> 1) . runJobs) (run (world frame))
            && maybe False (isJust . candidatePosition . proposal) (candidateFor frame)
    Stage -> Just (stageName frame) == filterStage state

isMilestone :: TraceEvent -> Bool
isMilestone = \case
    TraceIncumbentChanged {} -> True
    TraceExactBound {} -> True
    TraceRunFinished {} -> True
    _ -> False

historyRows :: Int -> ViewState -> [(Int, Frame)]
historyRows height state = mapMaybe withFrame (before ++ selected ++ after)
    where
        index = cursor state
        before = reverse (take (max 1 (height `div` 3)) (timelinePositions (-1) (Just index) state))
        after = take height (timelinePositions 1 (Just index) state)
        selected
            | filterMode state /= Changes || IntSet.member index (milestones state) = [index]
            | not (following state || parkOnInitial state)
            , Just frame <- currentFrame state
            , TraceStageStarted {} <- traceEvent (record frame) =
                [index]
            | otherwise = []
        withFrame position = (position,) <$> Seq.lookup position (frames state)

-- | Visit visible positions in the requested direction, optionally starting past a cursor.
timelinePositions :: Int -> Maybe Int -> ViewState -> [Int]
timelinePositions direction from state
    | filterMode state == Changes = ordered (maybe (milestones state) beyond from)
    | otherwise = filter (frameMatches state (matchesFilter state)) rawPositions
    where
        ordered = if direction < 0 then IntSet.toDescList else IntSet.toAscList
        beyond index = (if direction < 0 then fst else snd) (IntSet.split index (milestones state))
        lastIndex = Seq.length (frames state) - 1
        rawPositions
            | direction < 0 = let start = maybe lastIndex (subtract 1) from in [start, start - 1 .. 0]
            | otherwise = [maybe 0 (+ 1) from .. lastIndex]

moveFrame, moveAccepted, moveStage :: Int -> ViewState -> ViewState
moveFrame count state =
    selectFrame target state
    where
        eligible = timelinePositions count (Just (cursor state)) state
        target = listToMaybe (reverse (take (abs count) eligible))
moveAccepted direction = jump direction acceptedShrink
moveStage direction = jump direction $ \frame -> case traceEvent (record frame) of
    TraceStageStarted {} -> True
    _ -> False

jump :: Int -> (Frame -> Bool) -> ViewState -> ViewState
jump direction predicate state = selectFrame (find (frameMatches state predicate) (positionsFromCursor direction state)) state

moveToEdge :: Int -> ViewState -> ViewState
moveToEdge direction state = selectFrame (listToMaybe (timelinePositions (-direction) Nothing state)) state

positionsFromCursor :: Int -> ViewState -> [Int]
positionsFromCursor direction state
    | direction < 0 = [current - 1, current - 2 .. 0]
    | otherwise = [current + 1 .. Seq.length (frames state) - 1]
    where
        current = cursor state

wrappedPositions :: Int -> ViewState -> [Int]
wrappedPositions direction state = timelinePositions direction (Just index) state ++ wrapped
    where
        index = cursor state
        pastCursor = if direction < 0 then (>= index) else (<= index)
        wrapped = takeWhile pastCursor (timelinePositions direction Nothing state)

frameMatches :: ViewState -> (Frame -> Bool) -> Int -> Bool
frameMatches state predicate index = maybe False predicate (Seq.lookup index (frames state))

selectFrame :: Maybe Int -> ViewState -> ViewState
selectFrame target state = case target of
    Just index | index /= cursor state -> paused {cursor = index, relationPreview = Nothing}
    _ -> paused
    where
        paused = pausePlayback state

searchFrames :: Int -> ViewState -> ViewState
searchFrames direction state
    | T.null needle = state {keyMessage = Just "Use / to search events"}
    | Just index <- find (frameMatches state matches) (wrappedPositions direction state) =
        selectFrame (Just index) highlighted
    | otherwise = highlighted {keyMessage = Just "No matching event"}
    where
        needle = T.toCaseFold (query state)
        matches frame = needle `T.isInfixOf` T.toCaseFold (eventSearchText (filterMode state) frame)
        highlighted = state {searchHighlighted = True}

eventSearchText :: Filter -> Frame -> Text
eventSearchText mode frame = timelineLabel mode frame <> " " <> stageName frame

applyFilter :: Filter -> ViewState -> ViewState
applyFilter choice state
    | frameMatches filtered matches (cursor filtered) = filtered
    | Just index <- listToMaybe nearby =
        selectFrame (Just index) filtered
    | otherwise = filtered {keyMessage = Just "No events in this filter"}
    where
        filtered = (pausePlayback state) {filterMode = choice, filterStage = stageName <$> currentFrame state}
        matches = matchesFilter filtered
        position = Just (cursor filtered)
        nearby = timelinePositions 1 position filtered ++ timelinePositions (-1) position filtered

openRelationPreview :: ViewState -> ViewState
openRelationPreview state = case prepared of
    Nothing -> state {keyMessage = Just "No statements at this step"}
    Just preview -> (pausePlayback state) {relationPreview = Just preview}
    where
        prepared = do
            frame <- currentFrame state
            -- Use the recorded derivation even when the main pane is showing the best SQL.
            let source = case currentSource state {diffView = True} of
                    (Just snapshot, Just candidate)
                        | candidateMatchesFrame frame snapshot candidate ->
                            (Just snapshot, Just candidate)
                    (snapshot, Nothing) -> (snapshot, Nothing)
                    _ -> (incumbentSnapshot (world frame), Nothing)
            snapshot <- fst source
            let statements = snapshotStatements snapshot
                slice = do
                    (base, evidence) <- frameSlice frame
                    guard (snapshotId base == snapshotId snapshot)
                    pure evidence
                changes@(_, affected) = case (candidatePatch <$> snd source, slice) of
                    (Just (PatchStatementDeletions ids), _) ->
                        ("Deletion targets", selectStatementIds (statementIds ids) statements)
                    (Just patch@PatchSpanEdits {}, _) ->
                        ("Edit targets", either (const []) (affectedStatements statements) (tracePatchEdits snapshot patch))
                    (_, Just evidence) ->
                        ( "Outside slice"
                        , filter (\(sid, _) -> IntSet.notMember (unStatementId sid) (sliceKept evidence)) statements
                        )
                    _ -> ("", [])
                root = slice >>= \evidence -> find ((== sliceRoot evidence) . fst) statements
                center =
                    root <|> case affected of
                        [only] -> Just only
                        _ -> Nothing
            selected <- center <|> listToMaybe (affected ++ statements)
            let context = case snd source of
                    Just candidate ->
                        let status = case traceEvent (record frame) of
                                TraceIncumbentChanged {} -> "accepted"
                                _ -> maybe "" decision (candidateFor frame)
                         in "before candidate #" <> showText (candidateId candidate) <> " · " <> status
                    Nothing
                        | Just (snapshotId snapshot) == incumbent (world frame) -> "best SQL"
                        | otherwise -> "snapshot #" <> showText (snapshotId snapshot)
            pure (RelationPreview snapshot slice changes (fst <$> center) (fst selected) context [])

-- Both spans and validated edits are ordered by source offset.
affectedStatements :: [StatementRef] -> [TraceEdit] -> [StatementRef]
affectedStatements [] _ = []
affectedStatements _ [] = []
affectedStatements (statement@(_, Span start end) : rest) edits =
    case dropWhile precedes edits of
        remaining@(TraceEdit (Span from to) _ : _)
            | from < end || (from == end && from == to) ->
                statement : affectedStatements rest remaining
        remaining -> affectedStatements rest remaining
    where
        precedes (TraceEdit (Span from to) _) = to < start || (to == start && from < to)

selectStatementIds :: IntSet -> [StatementRef] -> [StatementRef]
selectStatementIds ids = filter (\(sid, _) -> IntSet.member (unStatementId sid) ids)

statementRelations :: ViewState -> Maybe StatementRelations
statementRelations state = do
    preview <- relationPreview state
    let snapshot = previewSource preview
        slice = previewSlice preview
        statements = snapshotStatements snapshot
        (changeLabel, affected) = previewChanges preview
        group label = \case
            [] -> []
            entries -> [(label, entries)]
        groups = case previewCenter preview >>= \sid -> find ((== sid) . fst) statements of
            Nothing
                | null affected -> group "Statements" statements
                | otherwise -> group changeLabel affected
            Just center@(sid, _) ->
                let edges = snapshotEdges snapshot
                    directUsers = [dependent | (dependent, deps) <- edges, sid `elem` deps]
                    directRequirements = fromMaybe [] (lookup sid edges)
                    changes = [entry | (sliceRoot <$> slice) == Just sid, entry <- affected, fst entry /= sid]
                    hidden = statementIds (sid : map fst changes)
                    adjacent ids = selectStatementIds (statementIds ids `IntSet.difference` hidden) statements
                 in group "Used by" (adjacent directUsers)
                        ++ [("Focus", [center])]
                        ++ group changeLabel changes
                        ++ group "Requires" (adjacent directRequirements)
        visible = concatMap snd groups
    selected <- find ((== previewSelection preview) . fst) visible <|> listToMaybe visible
    pure
        (StatementRelations snapshot slice (previewContext preview) (previewCenter preview) selected groups)

moveRelation :: Int -> ViewState -> ViewState
moveRelation amount state = fromMaybe state $ do
    preview <- relationPreview state
    relations <- statementRelations state
    let visible = concatMap snd (relationGroups relations)
        next = shiftStatement amount visible (fst (relationSelected relations))
    pure state {relationPreview = Just preview {previewSelection = next}}

followRelation :: ViewState -> ViewState
followRelation state = case relationPreview state of
    Just preview
        | let selected = previewSelection preview
        , previewCenter preview /= Just selected ->
            let entry = (previewCenter preview, selected, relationScroll state)
                next = preview {previewCenter = Just selected, previewTrail = entry : previewTrail preview}
             in state {relationPreview = Just next, relationScroll = (0, 0)}
    _ -> state

-- | Retrace one edge, including a jump from a multi-statement list. At the root, exit.
backRelation :: ViewState -> ViewState
backRelation state = case relationPreview state of
    Just preview
        | (center, selected, offset) : rest <- previewTrail preview ->
            let previous = preview {previewCenter = center, previewSelection = selected, previewTrail = rest}
             in state {relationPreview = Just previous, relationScroll = offset}
    _ -> state {relationPreview = Nothing}

shiftStatement :: Int -> [StatementRef] -> StatementId -> StatementId
shiftStatement amount statements selected = fromMaybe selected $ do
    index <- elemIndex selected (map fst statements)
    let step = max (-index) (min (length statements - index - 1) amount)
    fst <$> listToMaybe (drop (index + step) statements)

followEnd :: ViewState -> ViewState
followEnd state =
    state
        { following = True
        , parkOnInitial = False
        , cursor = latest
        , relationPreview = Nothing
        }
    where
        lastIndex = max 0 (Seq.length (frames state) - 1)
        latest
            | filterMode state == Changes = fromMaybe lastIndex (IntSet.lookupLE lastIndex (milestones state))
            | otherwise = lastIndex

pausePlayback :: ViewState -> ViewState
pausePlayback state = state {following = False, parkOnInitial = False}

timelineLabel :: Filter -> Frame -> Text
timelineLabel Changes frame = case traceEvent (record frame) of
    TraceIncumbentChanged ident ->
        let bytes =
                maybe
                    "—"
                    ((<> " B") . showText . BS.length . unTraceBytes . snapshotSQL)
                    (lookupSnapshot (world frame) ident)
         in T.justifyRight 6 ' ' bytes
                <> "  "
                <> if acceptedShrink frame then changeSummary else "Initial SQL"
    TraceExactBound domain low high ->
        let label = case domain of
                ExactStatementDeletions -> "Statements"
                ExactReachableRewrites -> "Rewrites"
         in showText low <> "–" <> showText high <> " B  " <> label
    TraceRunFinished result ->
        if resultStatus result == "completed" && resultValidationPassed result
            then "Validated"
            else
                readableName (resultStatus result)
                    <> if resultValidationPassed result then " · validated" else " · unvalidated"
    _ -> eventLabel frame
    where
        changeSummary = case frameSlice frame of
            Just (snapshot, slice) -> "Slice " <> statementLabel (sliceRoot slice) <> " " <> sliceRatio snapshot slice
            Nothing -> changeReason frame
timelineLabel _ frame = eventLabel frame

changeReason :: Frame -> Text
changeReason frame = case candidateFamily . proposal <$> candidateFor frame of
    Just family | family /= TagUnknown -> compactFamilyLabel family
    _ ->
        if stageName frame == "setup"
            then defaultChangeLabel (frameChange frame)
            else compactStage (stageName frame)

defaultChangeLabel :: Maybe IncumbentChange -> Text
defaultChangeLabel = \case
    Just (IncumbentShrunk _) -> "Accepted shrink"
    Just IncumbentReplaced -> "Accepted replacement"
    Just (IncumbentGrew _) -> "Accepted replacement"
    Nothing -> "Accepted shrink"

eventLabel :: Frame -> Text
eventLabel frame = case traceEvent (record frame) of
    TraceRunStarted info -> "Started " <> runStrategy info
    TraceAnalysisSnapshot snapshot -> "Analysis #" <> showText (snapshotId snapshot)
    TraceIncumbentChanged _
        | acceptedShrink frame ->
            let label = defaultChangeLabel (frameChange frame)
             in maybe label (((label <> "  ") <>) . renderCandidate) (candidateFor frame)
        | otherwise -> "Initial incumbent"
    TraceStageStarted name -> "Enter " <> name
    TraceStageFinished name us before after ->
        "Leave "
            <> name
            <> "  "
            <> showText before
            <> " → "
            <> showText after
            <> " B  "
            <> showText us
            <> " µs"
    TraceExactBound domain low high -> exactLabel domain <> "  [" <> showText low <> ", " <> showText high <> "] B"
    TraceExactCertificate _ origin kept deleted -> origin <> "  keep " <> showText (length kept) <> " / delete " <> showText (length deleted)
    TraceSliceRetention _ _ origin retained -> "Slice " <> origin <> "  keeps " <> showText (length retained)
    TraceRunFinished result -> resultStatus result <> "  " <> resultMinimality result
    _ -> maybe "Candidate event" renderCandidate (candidateFor frame)
    where
        renderCandidate item =
            let candidate = proposal item
                delta = case lookupSnapshot (world frame) (candidateSnapshotId candidate) of
                    Nothing -> ""
                    Just source ->
                        "  Δ" <> showText (candidateBytes candidate - BS.length (unTraceBytes (snapshotSQL source))) <> " B"
                timing = maybe "" (\us -> "  " <> showText us <> " µs") (elapsed item)
             in candidateOrigin candidate
                    <> "  "
                    <> candidateLabel (candidateFamily candidate)
                    <> delta
                    <> "  "
                    <> decision item
                    <> timing

candidateLabel :: FamilyTag -> Text
candidateLabel = \case
    TagUnknown -> "oracle"
    TagStatement -> "statement"
    TagStatementSubset -> "subset"
    TagStatementComplement -> "complement"
    TagSyntax category label -> editCategoryName category <> "/" <> label
    TagBundle label -> "bundle/" <> label

compactFamilyLabel :: FamilyTag -> Text
compactFamilyLabel = readableName . snd . T.breakOnEnd "/" . candidateLabel

compactStage :: Text -> Text
compactStage "slicing" = "Slice"
compactStage "intra-statement-rewrites" = "Rewrites"
compactStage "anonymize" = "Anonymize"
compactStage name = readableName name

readableName :: Text -> Text
readableName = T.replace "_" " " . T.replace "-" " "

exactLabel :: TraceExactDomain -> Text
exactLabel ExactStatementDeletions = "Exact statement deletions"
exactLabel ExactReachableRewrites = "Exact reachable rewrites"

verdictLabel :: OracleOutcome -> Text
verdictLabel OracleAccepted = "accepted"
verdictLabel OracleRejected = "rejected"
verdictLabel OracleInconclusive = "inconclusive"

settlementLabel :: TraceSettlement -> Text
settlementLabel Canceled = "canceled"
settlementLabel CompletedUnselected = "completed unselected"
settlementLabel NotStarted = "not started"
settlementLabel ExecutionFailed = "execution failed"

showText :: (Show a) => a -> Text
showText = T.pack . show

-- ---------------------------------------------------------------------------
-- Run summary & shrink sparkline
-- ---------------------------------------------------------------------------

data StageSummary = StageSummary
    { ssName :: !Text
    , ssEvents :: !Int
    , ssShrinks :: !Int
    , ssReplacements :: !Int
    , ssBytesSaved :: !Int
    , ssBytesAdded :: !Int
    , ssMicros :: !Int
    }
    deriving (Eq, Show)

data TraceSummary = TraceSummary
    { tsInitialBytes :: !Int
    , tsCurrentBytes :: !Int
    , tsChanged :: !Bool
    , tsCurrentStmts :: !(Maybe Int)
    , tsTotalEvents :: !Int
    , tsAccepted :: !Int
    , tsRejected :: !Int
    , tsCertSkips :: !Int
    , tsCacheHits :: !Int
    , tsPhysicalCalls :: !Int
    , tsStages :: ![StageSummary]
    , tsSeries :: ![Int]
    }
    deriving (Eq, Show)

-- | Compute aggregate size curve, outcome counts, and per-stage breakdown for a trace.
buildTraceSummary :: ViewState -> TraceSummary
buildTraceSummary state =
    TraceSummary
        { tsInitialBytes = initialBytes
        , tsCurrentBytes = currentBytes
        , tsChanged = changed
        , tsCurrentStmts = currentStmts
        , tsTotalEvents = Seq.length allFrames
        , tsAccepted = accAccepted
        , tsRejected = accRejected
        , tsCertSkips = accCertSkips
        , tsCacheHits = accCacheHits
        , tsPhysicalCalls = physicalCalls endWorld
        , tsStages = reverse revStages
        , tsSeries = reverse revSeries
        }
    where
        allFrames = frames state
        endWorld = tailWorld state
        incumbentSnap = incumbent endWorld >>= lookupSnapshot endWorld
        currentBytes = maybe initialBytes (BS.length . unTraceBytes . snapshotSQL) incumbentSnap
        currentStmts = length . snapshotStatements <$> incumbentSnap
        initialBytes = maybe 0 runInitialBytes (run endWorld)
        changed = case (firstIncumbentSQL, snapshotSQL <$> incumbentSnap) of
            (Just initialSQL, Just finalSQL) -> initialSQL /= finalSQL
            _ -> currentBytes /= initialBytes

        frameIncumbentSnap frame =
            let w = world frame
             in incumbent w >>= lookupSnapshot w

        (accAccepted, accRejected, accCertSkips, accCacheHits, firstIncumbentSQL, revStages, revSeries) =
            foldl' step (0, 0, 0, 0, Nothing, [], [initialBytes | initialBytes > 0]) allFrames

        step (!accepted, !rejected, !skips, !hits, !firstSQL, !stagesAcc, !seriesAcc) frame =
            let sName = stageName frame
                mCurSnap = frameIncumbentSnap frame
                mCurBytes = BS.length . unTraceBytes . snapshotSQL <$> mCurSnap
                firstSQL' = firstSQL <|> (snapshotSQL <$> mCurSnap)
                ev = traceEvent (record frame)
                (accepted', rejected', skips', hits') = case ev of
                    TraceCandidateEarlyRejected {} -> (accepted, rejected, skips + 1, hits)
                    TraceCandidateRetired _ exec -> countExecution exec
                    TraceSpeculationSettled _ _ exec -> countExecution exec
                    _ -> (accepted, rejected, skips, hits)
                countExecution exec =
                    ( accepted + fromEnum (executionOutcome exec == Just OracleAccepted)
                    , rejected + fromEnum (executionOutcome exec == Just OracleRejected)
                    , skips
                    , hits + fromEnum (executionCache exec == TraceCacheHit)
                    )
                stages' = case ev of
                    TraceRunFinished {} -> stagesAcc
                    _ -> updateStage sName (frameChange frame) ev stagesAcc
                series' = case mCurBytes of
                    Just b -> b : seriesAcc
                    Nothing -> seriesAcc
             in (accepted', rejected', skips', hits', firstSQL', stages', series')

        updateStage name change ev = \case
            (cur : rest)
                | ssName cur == name ->
                    let elapsed = case ev of
                            TraceStageFinished _ us _ _ -> ssMicros cur + us
                            _ -> ssMicros cur
                     in cur
                            { ssEvents = ssEvents cur + 1
                            , ssShrinks = ssShrinks cur + shrinkDelta
                            , ssReplacements = ssReplacements cur + replaceDelta
                            , ssBytesSaved = ssBytesSaved cur + savedDelta
                            , ssBytesAdded = ssBytesAdded cur + addedDelta
                            , ssMicros = elapsed
                            }
                            : rest
            acc ->
                let elapsed = case ev of
                        TraceStageFinished _ us _ _ -> us
                        _ -> 0
                 in StageSummary name 1 shrinkDelta replaceDelta savedDelta addedDelta elapsed : acc
            where
                (shrinkDelta, replaceDelta, savedDelta, addedDelta) = case change of
                    Just (IncumbentShrunk saved) -> (1, 0, saved, 0)
                    Just IncumbentReplaced -> (0, 1, 0, 0)
                    Just (IncumbentGrew added) -> (0, 1, 0, added)
                    Nothing -> (0, 0, 0, 0)

-- | Format the top-level run summary size change without mislabeling growth or equal-size renames.
formatSummarySizeLine :: TraceSummary -> Text
formatSummarySizeLine summary =
    bytesPart <> maybe "" (\n -> " · " <> showText n <> " stmts") (tsCurrentStmts summary)
    where
        initial = tsInitialBytes summary
        current = tsCurrentBytes summary
        delta = current - initial
        pct amount
            | initial <= 0 = "0.0%"
            | otherwise =
                let tenths = (amount * 1000) `div` initial
                 in showText (tenths `div` 10) <> "." <> showText (tenths `mod` 10) <> "%"
        bytesPart
            | delta < 0 =
                showText initial
                    <> " B → "
                    <> showText current
                    <> " B (-"
                    <> pct (negate delta)
                    <> ")"
            | delta > 0 =
                showText initial
                    <> " B → "
                    <> showText current
                    <> " B (+"
                    <> showText delta
                    <> " B, +"
                    <> pct delta
                    <> ")"
            | tsChanged summary =
                showText initial <> " B → " <> showText current <> " B (replaced)"
            | otherwise =
                showText initial <> " B (unchanged)"

-- | Format a stage's net byte delta, distinguishing reductions from growth.
formatStageDelta :: StageSummary -> Text
formatStageDelta StageSummary {..} =
    case compare ssBytesAdded ssBytesSaved of
        LT -> "-" <> showText (ssBytesSaved - ssBytesAdded) <> " B"
        GT -> "+" <> showText (ssBytesAdded - ssBytesSaved) <> " B"
        EQ -> "0 B"

-- | Format a stage's elapsed time in ms or µs.
formatStageMicros :: Int -> Text
formatStageMicros us
    | us >= 1000 = showText (us `div` 1000) <> " ms"
    | us > 0 = showText us <> " µs"
    | otherwise = "—"

-- | Render a compact Unicode sparkline (@▁▂▃▄▅▆▇█@) resampled to at most @maxWidth@ columns.
renderSparkline :: Int -> [Int] -> Text
renderSparkline maxWidth rawValues
    | maxWidth <= 0 || null rawValues = ""
    | hi == lo = T.replicate (length sampled) "▄"
    | otherwise = T.pack (map toBlock sampled)
    where
        sampled = resample maxWidth rawValues
        lo = minimum sampled
        hi = maximum sampled
        spanVal = hi - lo
        blocks = "▁▂▃▄▅▆▇█" :: String
        maxIdx = length blocks - 1
        toBlock v =
            let idx = ((v - lo) * maxIdx + (spanVal `div` 2)) `div` spanVal
             in blocks !! max 0 (min maxIdx idx)
        resample width xs
            | len <= width = xs
            | otherwise =
                [ let start = (i * len) `div` width
                      end = max (start + 1) (((i + 1) * len) `div` width)
                   in minimum (take (end - start) (drop start xs))
                | i <- [0 .. width - 1]
                ]
            where
                len = length xs
