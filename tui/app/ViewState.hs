-- | Shared playback state for file and live traces.
module ViewState (
    Update (..),
    Inspector (..),
    Focus (..),
    Filter (..),
    InputMode (..),
    Totals (..),
    FamilyCost (..),
    CandidateState (..),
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
    moveStatement,
    followEnd,
    pausePlayback,
    searchFrames,
    applyFilter,
    candidateFor,
    eventLabel,
    eventSearchText,
    timelineLabel,
    stageName,
    candidateLabel,
    compactFamilyLabel,
    showText,
) where

import Data.ByteString qualified as BS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core (OracleOutcome (..), StatementId)
import Occam.Facts (editCategoryName)
import Occam.Metrics (FamilyTag (..))
import Occam.Trace
import System.Exit (ExitCode)

data Update = TraceBatch ![TraceRecord] | InputEnded !(Maybe ExitCode) !(Maybe Text)
data Inspector = Timeline | Dependencies | Metrics deriving (Eq, Show)
data Focus = SqlFocus | InspectorFocus deriving (Eq, Show)
data Filter = Changes | All | Accepted | CertSkips | Window | Stage
    deriving (Eq, Show, Enum, Bounded)
data InputMode = Browse | PendingG | SearchInput !Text | FilterMenu !Filter | HelpView

data Totals = Totals
    { physicalCalls :: !Int
    , cacheHits :: !Int
    , cacheJoins :: !Int
    , certificateSkips :: !Int
    , cancellations :: !Int
    }
    deriving (Eq, Show)

data FamilyCost = FamilyCost
    { familyTotals :: !Totals
    , familyOracleTime :: !Int
    , familyResetTime :: !Int
    , familyTests :: !Int
    , familyWins :: !Int
    , familyBytes :: !Int
    }
    deriving (Eq, Show)

data CandidateState = CandidateState
    { proposal :: !TraceCandidate
    , decision :: !Text
    , elapsed :: !(Maybe Int)
    }

data World = World
    { run :: !(Maybe TraceRun)
    , stages :: ![Text]
    , snapshots :: !(IntMap TraceSnapshot)
    , incumbent :: !(Maybe Int)
    , proposals :: !(IntMap CandidateState)
    , lastProposal :: !(Maybe Int)
    , totals :: !Totals
    , costs :: !(Map FamilyTag FamilyCost)
    , window :: !(Maybe (Int, IntMap (Seq Int)))
    , bounds :: !(Maybe (TraceExactDomain, Int, Int))
    , curve :: !(Seq (Int, Int))
    , retention :: !(IntMap (StatementId, Text, [StatementId]))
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
    , statementCursor :: !Int
    , live :: !Bool
    , following :: !Bool
    , parkOnInitial :: !Bool
    , ended :: !Bool
    , exitCode :: !(Maybe ExitCode)
    , problem :: !(Maybe Text)
    , inspector :: !Inspector
    , inspectorDetails :: !Bool
    , focus :: !Focus
    , diffView :: !Bool
    , filterMode :: !Filter
    , filterStage :: !(Maybe Text)
    , query :: !Text
    , inputMode :: !InputMode
    , keyMessage :: !(Maybe Text)
    }

zeroTotals :: Totals
zeroTotals = Totals 0 0 0 0 0

emptyWorld :: World
emptyWorld =
    World
        Nothing
        []
        IntMap.empty
        Nothing
        IntMap.empty
        Nothing
        zeroTotals
        Map.empty
        Nothing
        Nothing
        Seq.empty
        IntMap.empty
        Nothing

initialState :: Bool -> ViewState
initialState isLive =
    ViewState
        { frames = Seq.empty
        , milestones = IntSet.empty
        , tailWorld = emptyWorld
        , cursor = 0
        , statementCursor = 0
        , live = isLive
        , following = isLive
        , parkOnInitial = not isLive
        , ended = False
        , exitCode = Nothing
        , problem = Nothing
        , inspector = Timeline
        , inspectorDetails = False
        , focus = InspectorFocus
        , diffView = True
        , filterMode = Changes
        , filterStage = Nothing
        , query = ""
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
    TraceRunStarted info -> before {run = Just info, curve = Seq.singleton (0, runInitialBytes info)}
    TraceAnalysisSnapshot snapshot -> before {snapshots = IntMap.insert (snapshotId snapshot) snapshot (snapshots before)}
    TraceIncumbentChanged ident ->
        let existing = incumbentSnapshot before
            selected = IntMap.lookup ident (snapshots before)
            next = before {incumbent = Just ident}
            sized snapshot = BS.length (unTraceBytes (snapshotSQL snapshot))
            saved = maybe 0 sized existing - maybe 0 sized selected
         in case (existing, selected, lastProposal before >>= (\cid -> IntMap.lookup cid (proposals before))) of
                (Just _, Just source, Just item)
                    | saved > 0 ->
                        let update cost = cost {familyWins = familyWins cost + 1, familyBytes = familyBytes cost + saved}
                         in addCurve (sized source) (updateCost (candidateFamily (proposal item)) update next)
                _ -> next
    TraceStageStarted name -> before {stages = name : stages before}
    TraceStageFinished name _ _ _ ->
        before
            { stages = case dropWhile (/= name) (stages before) of
                _ : rest -> rest
                [] -> []
            }
    TraceExactBound domain lower upper -> before {bounds = Just (domain, lower, upper)}
    TraceCandidateQueued candidate -> insertCandidate before candidate "queued"
    TraceCandidateEarlyRejected candidate reason us ->
        let next = insertCandidate before candidate ("certificate " <> showText reason)
            timed =
                next
                    { proposals =
                        IntMap.adjust (\item -> item {elapsed = Just us}) (candidateId candidate) (proposals next)
                    }
            bump counts = counts {certificateSkips = certificateSkips counts + 1}
         in updateCost
                (candidateFamily candidate)
                (\cost -> cost {familyTotals = bump (familyTotals cost)})
                timed {totals = bump (totals timed)}
    TraceCandidateRetired ident execution ->
        finishCandidate
            before
            ident
            (maybe "no verdict" verdictLabel (executionOutcome execution))
            Nothing
            execution
    TraceSpeculationSettled ident settlement execution ->
        let detail = case executionOutcome execution of
                Just verdict -> " / " <> verdictLabel verdict
                Nothing -> ""
         in finishCandidate before ident (settlementLabel settlement <> detail) (Just settlement) execution
    TraceExactCertificate {} -> before
    TraceSliceRetention ident root origin retained ->
        before {retention = IntMap.insert ident (root, origin, retained) (retention before)}
    TraceRunFinished summary ->
        before
            { finalResult = Just summary
            , stages = []
            , totals =
                (totals before)
                    { physicalCalls = resultPhysicalCalls summary
                    , cacheHits = resultCacheHits summary
                    , cacheJoins = resultCacheJoins summary
                    , cancellations = resultSpeculativeCancels summary
                    }
            }

insertCandidate :: World -> TraceCandidate -> Text -> World
insertCandidate before candidate label =
    before
        { proposals = IntMap.insert ident (CandidateState candidate label Nothing) (proposals before)
        , lastProposal = Just ident
        , window = case candidatePosition candidate of
            Nothing -> window before
            Just (TracePosition group _ slot) ->
                let slots = case window before of
                        Just (oldGroup, oldSlots) | group == oldGroup -> oldSlots
                        _ -> IntMap.empty
                    append prior =
                        let values = fromMaybe Seq.empty prior Seq.|> ident
                         in Just (Seq.drop (max 0 (Seq.length values - 8)) values)
                 in Just (group, IntMap.alter append slot slots)
        }
    where
        ident = candidateId candidate

finishCandidate :: World -> Int -> Text -> Maybe TraceSettlement -> TraceExecution -> World
finishCandidate before ident label settlement execution =
    case IntMap.lookup ident (proposals before) of
        Nothing -> before
        Just previous ->
            let next =
                    before
                        { proposals =
                            IntMap.insert
                                ident
                                (previous {decision = label <> cacheLabel, elapsed = Just (executionElapsedMicros execution)})
                                (proposals before)
                        , lastProposal = Just ident
                        , totals = bump (totals before)
                        }
                counted = updateCost (candidateFamily (proposal previous)) addExecution next
             in if executionPhysical execution
                    then
                        maybe
                            counted
                            (\snapshot -> addCurve (BS.length (unTraceBytes (snapshotSQL snapshot))) counted)
                            (incumbentSnapshot counted)
                    else counted
    where
        cacheLabel = case executionCache execution of
            TraceCacheHit -> " · hit"
            TraceCacheJoin -> " · join"
            _ -> ""
        executionCost time
            | executionPhysical execution = fromMaybe 0 (time execution)
            | otherwise = 0
        bump counts =
            Totals
                (physicalCalls counts + fromEnum (executionPhysical execution))
                (cacheHits counts + fromEnum (executionCache execution == TraceCacheHit))
                (cacheJoins counts + fromEnum (executionCache execution == TraceCacheJoin))
                (certificateSkips counts)
                ( cancellations counts
                    + fromEnum (settlement == Just Canceled && executionCache execution == TraceCacheMiss)
                )
        addExecution cost =
            cost
                { familyTotals = bump (familyTotals cost)
                , familyOracleTime = familyOracleTime cost + executionCost executionOracleMicros
                , familyResetTime = familyResetTime cost + executionCost executionResetMicros
                , familyTests =
                    familyTests cost + fromEnum (isJust (executionOutcome execution) && isNothing settlement)
                }

updateCost :: FamilyTag -> (FamilyCost -> FamilyCost) -> World -> World
updateCost family update before =
    before
        { costs =
            Map.alter (Just . update . fromMaybe (FamilyCost zeroTotals 0 0 0 0 0)) family (costs before)
        }

addCurve :: Int -> World -> World
addCurve bytes before =
    before {curve = curve before Seq.|> (physicalCalls (totals before), bytes)}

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
    TraceRunStarted {} -> True
    TraceIncumbentChanged {} -> True
    TraceStageFinished _ _ before after -> after < before
    TraceExactBound {} -> True
    TraceRunFinished {} -> True
    _ -> False

historyRows :: Int -> ViewState -> [(Int, Frame)]
historyRows height state = mapMaybe withFrame (before ++ [index] ++ after)
    where
        index = cursor state
        before = reverse (take (max 1 (height `div` 3)) (timelinePositions (-1) (Just index) state))
        after = take height (timelinePositions 1 (Just index) state)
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
    Just index | index /= cursor state -> paused {cursor = index, statementCursor = 0}
    _ -> paused
    where
        paused = pausePlayback state

searchFrames :: Int -> ViewState -> ViewState
searchFrames direction state
    | T.null needle = state {keyMessage = Just "Use / to search events"}
    | Just index <- find (frameMatches state matches) (wrappedPositions direction state) =
        selectFrame (Just index) state
    | otherwise = state {keyMessage = Just "No matching event"}
    where
        needle = T.toCaseFold (query state)
        matches frame = needle `T.isInfixOf` T.toCaseFold (eventSearchText (filterMode state) frame)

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

moveStatement :: Int -> ViewState -> ViewState
moveStatement direction state =
    (pausePlayback state)
        { statementCursor = max 0 (min lastStatement (statementCursor state + direction))
        }
    where
        lastStatement = maybe 0 (subtract 1 . length . snapshotStatements) (fst (currentSource state))

followEnd :: ViewState -> ViewState
followEnd state =
    state
        { following = True
        , parkOnInitial = False
        , cursor = latest
        , statementCursor = if latest == cursor state then statementCursor state else 0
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
    TraceRunStarted {} -> "Run started"
    TraceIncumbentChanged ident ->
        let bytes =
                maybe
                    "—"
                    ((<> " B") . showText . BS.length . unTraceBytes . snapshotSQL)
                    (IntMap.lookup ident (snapshots (world frame)))
            reason = case candidateFamily . proposal <$> candidateFor frame of
                Just family | family /= TagUnknown -> compactFamilyLabel family
                _ -> if stageName frame == "setup" then "Accepted shrink" else compactStage (stageName frame)
         in T.justifyRight 7 ' ' bytes <> "  " <> if acceptedShrink frame then reason else "Initial SQL"
    TraceStageFinished name _ before after ->
        compactStage name <> "  ·  " <> showText before <> " → " <> showText after <> " B"
    TraceRunFinished result ->
        readableName (resultStatus result)
            <> if resultValidationPassed result then "  ·  validated" else "  ·  unvalidated"
    _ -> eventLabel frame
timelineLabel _ frame = eventLabel frame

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
