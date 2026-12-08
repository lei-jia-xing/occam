-- | Shared playback state for file and live traces.
module ViewState (
    Update (..),
    Focus (..),
    Filter (..),
    InputMode (..),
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
    currentSource,
    historyRows,
    moveFrame,
    moveToEdge,
    moveAccepted,
    moveStage,
    openRelationPreview,
    moveRelation,
    followRelation,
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
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.ByteString qualified as BS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (elemIndex, find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core (OracleOutcome (..), ResultStatement (..), Span (..), StatementId (..))
import Occam.Facts (editCategoryName)
import Occam.Metrics (FamilyTag (..))
import Occam.Trace
import System.Exit (ExitCode)

data Update = TraceBatch ![TraceRecord] | InputEnded !(Maybe ExitCode) !(Maybe Text)
data Focus = SqlFocus | TimelineFocus deriving (Eq, Show)
data Filter = Changes | All | Accepted | CertSkips | Window | Stage
    deriving (Eq, Show, Enum, Bounded)
data InputMode = Browse | PendingG | SearchInput !Text | FilterMenu !Filter | HelpView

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
    }

data StatementRelations = StatementRelations
    { relationSource :: !TraceSnapshot
    , relationSlice :: !(Maybe SliceRetention)
    , relationCenter :: !(Maybe StatementId)
    , relationSelected :: !StatementRef
    , relationGroups :: ![(Text, [StatementRef])]
    }

data World = World
    { run :: !(Maybe TraceRun)
    , stages :: ![Text]
    , snapshots :: !(IntMap TraceSnapshot)
    , incumbent :: !(Maybe Int)
    , proposals :: !(IntMap CandidateState)
    , lastProposal :: !(Maybe Int)
    , physicalCalls :: !Int
    , retention :: !(IntMap SliceRetention)
    , finalResult :: !(Maybe TraceRunResult)
    }

data Frame = Frame
    { record :: !TraceRecord
    , world :: !World
    , acceptedShrink :: !Bool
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
    }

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
        }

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
                next = applyEvent previous (traceEvent entry)
                shrink = isJust (incumbent previous) && incumbent next /= incumbent previous
                firstIncumbent = isNothing (incumbent previous) && isJust (incumbent next)
                index = Seq.length (frames current)
                history = frames current Seq.|> Frame entry next shrink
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

applyEvent :: World -> TraceEvent -> World
applyEvent before = \case
    TraceRunStarted info -> before {run = Just info}
    TraceAnalysisSnapshot snapshot -> before {snapshots = IntMap.insert (snapshotId snapshot) snapshot (snapshots before)}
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
            source <- IntMap.lookup sourceId (snapshots before)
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
incumbentSnapshot before = incumbent before >>= (\ident -> IntMap.lookup ident (snapshots before))

currentSource :: ViewState -> (Maybe TraceSnapshot, Maybe TraceCandidate)
currentSource state
    | diffView state
    , Just item <- currentFrame state >>= candidateFor =
        let candidate = proposal item
         in (IntMap.lookup (candidateSnapshotId candidate) (snapshots selected), Just candidate)
    | diffView state
    , Just sourceId <- currentFrame state >>= eventSource =
        (IntMap.lookup sourceId (snapshots selected), Nothing)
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
        source ident = IntMap.lookup ident (snapshots (world frame))

-- An incumbent update does not carry a candidate ID.
candidateMatchesFrame :: Frame -> TraceSnapshot -> TraceCandidate -> Bool
candidateMatchesFrame frame snapshot candidate = case traceEvent (record frame) of
    TraceIncumbentChanged ident ->
        case IntMap.lookup ident (snapshots (world frame)) of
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
                        ("Removed", selectStatementIds (statementIds ids) statements)
                    (Just patch@PatchSpanEdits {}, _) ->
                        ("Changed", either (const []) (affectedStatements statements) (tracePatchEdits snapshot patch))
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
            pure (RelationPreview snapshot slice changes (fst <$> center) (fst selected))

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
                        ++ [("", [center])]
                        ++ group changeLabel changes
                        ++ group "Requires" (adjacent directRequirements)
        visible = concatMap snd groups
    selected <- find ((== previewSelection preview) . fst) visible <|> listToMaybe visible
    pure (StatementRelations snapshot slice (previewCenter preview) selected groups)

moveRelation :: Int -> ViewState -> ViewState
moveRelation amount state = fromMaybe state $ do
    preview <- relationPreview state
    relations <- statementRelations state
    let visible = concatMap snd (relationGroups relations)
        next = shiftStatement amount visible (fst (relationSelected relations))
    pure state {relationPreview = Just preview {previewSelection = next}}

followRelation :: ViewState -> ViewState
followRelation state =
    state {relationPreview = activate <$> relationPreview state}
    where
        activate preview = preview {previewCenter = Just (previewSelection preview)}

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
                    (IntMap.lookup ident (snapshots (world frame)))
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
    _ -> if stageName frame == "setup" then "Accepted shrink" else compactStage (stageName frame)

eventLabel :: Frame -> Text
eventLabel frame = case traceEvent (record frame) of
    TraceRunStarted info -> "Started " <> runStrategy info
    TraceAnalysisSnapshot snapshot -> "Analysis #" <> showText (snapshotId snapshot)
    TraceIncumbentChanged _
        | acceptedShrink frame ->
            maybe "Accepted shrink" (("Accepted shrink  " <>) . renderCandidate) (candidateFor frame)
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
                delta = case IntMap.lookup (candidateSnapshotId candidate) (snapshots (world frame)) of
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
