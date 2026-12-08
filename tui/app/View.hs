-- | Brick renderer and keyboard controls.
module View (app) where

import Brick
import Brick.Widgets.Border (borderAttr, hBorder, vBorder)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isControl)
import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IntMap
import Data.List (intersperse, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Ord qualified as Ord
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Graphics.Vty qualified as V
import Occam.Core (
    BarrierScope (..),
    ResultStatement (..),
    ScopedBarrier (..),
    Span (..),
    StatementId (..),
 )
import Occam.Trace
import ViewState

data Panel = SQL | RightPane | SelectedStatement | SelectedEvent deriving (Eq, Ord, Show)

app :: App ViewState Update Panel
app =
    App
        { appDraw = pure . draw
        , appChooseCursor = neverShowCursor
        , appHandleEvent = handleEvent
        , appStartEvent = pure ()
        , appAttrMap = const palette
        }

handleEvent :: BrickEvent Panel Update -> EventM Panel ViewState ()
handleEvent (AppEvent update) = do
    modify (appendUpdate update)
    state <- get
    when (following state) revealSelection
handleEvent (VtyEvent (V.EvKey key modifiers)) = do
    state <- get
    if editing state
        then editFilter key modifiers
        else case (key, modifiers) of
            (V.KChar 'q', []) -> halt
            (V.KChar 'c', [V.MCtrl]) -> halt
            (V.KRight, []) -> navigate (moveFrame 1)
            (V.KLeft, []) -> navigate (moveFrame (-1))
            (V.KChar 'n', []) -> navigate (moveFrame 1)
            (V.KChar 'p', []) -> navigate (moveFrame (-1))
            (V.KChar 'J', []) -> navigate (moveAccepted 1)
            (V.KChar 'K', []) -> navigate (moveAccepted (-1))
            (V.KEnter, []) -> navigate (moveAccepted 1)
            (V.KChar '[', []) -> navigate (moveStage (-1))
            (V.KChar ']', []) -> navigate (moveStage 1)
            (V.KUp, []) -> selectStatement (-1)
            (V.KDown, []) -> selectStatement 1
            (V.KChar ' ', []) ->
                if following state then modify (\s -> s {following = False}) else navigate followEnd
            (V.KChar 'f', []) -> navigate followEnd
            (V.KChar '/', []) -> modify (\s -> s {editing = True, following = False})
            (V.KChar 'v', []) -> navigate (\s -> s {diffView = not (diffView s), statementCursor = 0})
            (V.KChar '1', []) -> selectInspector Timeline
            (V.KChar '2', []) -> selectInspector Dependencies
            (V.KChar '3', []) -> selectInspector Metrics
            (V.KPageDown, []) -> vScrollPage (viewportScroll SQL) Down
            (V.KPageUp, []) -> vScrollPage (viewportScroll SQL) Up
            (V.KChar 'h', []) -> hScrollBy (viewportScroll SQL) (-12)
            (V.KChar 'l', []) -> hScrollBy (viewportScroll SQL) 12
            (V.KChar 'g', []) -> vScrollBy (viewportScroll RightPane) (-5)
            (V.KChar 'G', []) -> vScrollBy (viewportScroll RightPane) 5
            _ -> pure ()
handleEvent (VtyEvent (V.EvResize _ _)) = revealSelection
handleEvent _ = pure ()

navigate :: (ViewState -> ViewState) -> EventM Panel ViewState ()
navigate update = do
    modify update
    vScrollToBeginning (viewportScroll SQL)
    vScrollToBeginning (viewportScroll RightPane)
    revealSelection

revealSelection :: EventM Panel ViewState ()
revealSelection = do
    makeVisible SelectedStatement
    makeVisible SelectedEvent

selectStatement :: Int -> EventM Panel ViewState ()
selectStatement direction = do
    modify (moveStatement direction)
    makeVisible SelectedStatement

selectInspector :: Inspector -> EventM Panel ViewState ()
selectInspector tab = do
    modify (\state -> state {inspector = tab})
    vScrollToBeginning (viewportScroll RightPane)
    makeVisible SelectedEvent

editFilter :: V.Key -> [V.Modifier] -> EventM Panel ViewState ()
editFilter key modifiers = case (key, modifiers) of
    (V.KEsc, []) -> modify (\state -> state {editing = False})
    (V.KEnter, []) -> modify (\state -> state {editing = False})
    (V.KBS, []) -> modify (\state -> state {query = T.dropEnd 1 (query state)})
    (V.KChar 'u', [V.MCtrl]) -> modify (\state -> state {query = ""})
    (V.KChar '\t', []) -> modify cycleFilter
    (V.KBackTab, []) -> modify cycleFilter
    (V.KChar character, [])
        | not (isControl character) ->
            modify (\state -> state {query = T.snoc (query state) character})
    _ -> pure ()
    where
        cycleFilter state =
            state
                { filterMode = if filterMode state == maxBound then minBound else succ (filterMode state)
                , filterStage = stageName <$> currentFrame state
                }

draw :: ViewState -> Widget Panel
draw state =
    vBox
        [ header state
        , hBorder
        , Widget Greedy Greedy $ do
            size <- getContext
            let sql = sourcePane state
                right = inspectorPane state
                available = availWidth size
            render $
                if available < 90
                    then vBox [vLimit ((availHeight size - 1) `div` 2) sql, hBorder, right]
                    else hBox [hLimit (available * 56 `div` 100) sql, vBorder, right]
        , hBorder
        , footer state
        ]

header :: ViewState -> Widget Panel
header state =
    padLeftRight 1 $
        vBox
            [ withAttr headingAttr (txt "Occam") <+> padLeft (Pad 2) (txtWrap (safeText info))
            , txtWrap progress
            , txtWrap (safeText (status <> exact))
            , notice
            ]
    where
        selected = currentWorld state
        info = T.intercalate "  ·  " (mode : maybe [] setupDetails (run selected))
        setupDetails setup = [runDialect setup, runStrategy setup, countLabel (runJobs setup) "job"]
        status = case finalResult selected of
            Just final ->
                T.intercalate
                    "  ·  "
                    [ resultStatus final
                    , resultMinimality final
                    , if resultValidationPassed final then "validated" else "unvalidated"
                    ]
            Nothing -> maybe "Waiting for trace" stageName (currentFrame state)
        mode
            | not (live state) = "Replay"
            | ended state = "Live ended"
            | following state = "Live"
            | otherwise = "Live paused"
        progress = case incumbent selected >>= (\ident -> IntMap.lookup ident (snapshots selected)) of
            Nothing -> ""
            Just snapshot ->
                let bytes = BS.length (unTraceBytes (snapshotSQL snapshot))
                    original = maybe bytes runInitialBytes (run selected)
                    initial = if original == bytes then "" else showText original <> " → "
                 in T.intercalate
                        "  ·  "
                        [ initial <> showText bytes <> " B"
                        , countLabel (length (snapshotStatements snapshot)) "statement"
                        , countLabel (physicalCalls (totals selected)) "oracle call"
                        ]
        exact = case bounds selected of
            Nothing -> ""
            Just (domain, low, high) -> "  ·  " <> domainLabel domain <> " [" <> showText low <> ", " <> showText high <> "] B"
        notice = case problem state of
            Just message -> withAttr removedAttr (txtWrap (safeText message))
            Nothing
                | ended state
                , isNothing (finalResult (tailWorld state)) ->
                    withAttr removedAttr (txtWrap "Trace ended before a final status.")
                | otherwise -> emptyWidget
        countLabel count label = showText count <> " " <> label <> if count == 1 then "" else "s"

domainLabel :: TraceExactDomain -> Text
domainLabel ExactStatementDeletions = "statement bound"
domainLabel ExactReachableRewrites = "rewrite bound"

footer :: ViewState -> Widget Panel
footer state =
    padLeftRight 1 $
        if editing state
            then
                vBox
                    [ withAttr headingAttr (txt "/ ") <+> txtWrap (safeText (query state) <> "▏")
                    , withAttr dimAttr (txtWrap ("Tab  " <> filterLabel state <> "   Enter apply   Esc close"))
                    ]
            else
                withAttr
                    dimAttr
                    (txtWrap ("←/→ step  J/K shrink  ↑/↓ stmt  " <> followKey <> "  / filter  v view  q quit"))
    where
        followKey
            | live state && following state && not (ended state) = "Space pause"
            | otherwise = "f latest"

filterLabel :: ViewState -> Text
filterLabel state = case filterMode state of
    All -> "All events"
    Accepted -> "Accepted"
    CertSkips -> "Certificate skips"
    Window -> "Speculation"
    Stage -> maybe "Stage" ("Stage · " <>) (filterStage state)

sourcePane :: ViewState -> Widget Panel
sourcePane state =
    padLeftRight 1 $
        vBox
            [ withAttr headingAttr (txt "SQL") <+> withAttr dimAttr (txt title)
            , viewport SQL Both content
            ]
    where
        (current, candidate) = currentSource state
        title
            | Just _ <- candidate = "  Candidate diff"
            | Just snapshot <- current =
                if Just (snapshotId snapshot) == incumbent (currentWorld state)
                    then "  Incumbent"
                    else "  Snapshot #" <> showText (snapshotId snapshot)
            | otherwise = ""
        content = case current of
            Nothing -> txt "Waiting for SQL"
            Just snapshot ->
                let source = unTraceBytes (snapshotSQL snapshot)
                    attrs = statementMarkers snapshot (statementCursor state)
                 in case candidate of
                        Nothing -> drawSql attrs [(retainedAttr, source)]
                        Just meta -> case (tracePatchEdits snapshot (candidatePatch meta), applyTracePatch snapshot (candidatePatch meta)) of
                            (Right edits, Right bytes) ->
                                let (originalParts, candidateParts) = diffParts source edits
                                 in vBox
                                        [ diffHeading removedAttr "− Source" source
                                        , drawSql attrs originalParts
                                        , padTop (Pad 1) (diffHeading insertedAttr "+ Candidate" bytes)
                                        , drawSql IntMap.empty candidateParts
                                        ]
                            (Left err, _) -> txt (T.pack err)
                            (_, Left err) -> txt (T.pack err)
        diffHeading attribute label bytes =
            withAttr attribute (txt label)
                <+> withAttr dimAttr (txt ("  " <> showText (BS.length bytes) <> " B"))

-- | Highlight source and candidate without changing byte coordinates in either buffer.
diffParts :: ByteString -> [TraceEdit] -> ([(AttrName, ByteString)], [(AttrName, ByteString)])
diffParts source = go 0
    where
        go offset [] =
            let suffix = [(retainedAttr, BS.drop offset source)]
             in (suffix, suffix)
        go offset (TraceEdit (Span start end) (TraceBytes replacement) : rest) =
            let retained = (retainedAttr, BS.take (start - offset) (BS.drop offset source))
                removed = (removedAttr, BS.take (end - start) (BS.drop start source))
                inserted = (insertedAttr, replacement)
                (before, after) = go end rest
             in (retained : removed : before, retained : inserted : after)

statementMarkers :: TraceSnapshot -> Int -> IntMap.IntMap (Bool, [Text])
statementMarkers snapshot selected = go 0 0 (BS.elemIndices 10 source) (snapshotStatements snapshot)
    where
        source = unTraceBytes (snapshotSQL snapshot)
        barriers = Map.fromList (snapshotBarriers snapshot)
        target = case snapshotResult snapshot of
            Just (ResultStatement count index) | count == length (snapshotStatements snapshot) -> Just index
            _ -> Nothing
        go _ _ _ [] = IntMap.empty
        go index !line remaining ((sid, Span start _) : more) =
            let (newlines, rest) = span (< start) remaining
                currentLine = line + length newlines
                selectedHere = index == selected
                badges = case Map.findWithDefault [] sid barriers of
                    [] -> ""
                    scopes | any ((== GlobalScope) . barrierScope) scopes -> " global"
                    _ -> " scoped"
                label =
                    (if selectedHere then "›" else "")
                        <> "#"
                        <> showText (unStatementId sid)
                        <> (if target == Just index then " result" else "")
                        <> badges
                merge (a, labels) (b, others) = (a || b, labels ++ others)
             in IntMap.insertWith merge currentLine (selectedHere, [label]) (go (index + 1) currentLine rest more)

drawSql :: IntMap.IntMap (Bool, [Text]) -> [(AttrName, ByteString)] -> Widget Panel
drawSql badges parts =
    vBox
        [ let (selected, markers) = IntMap.findWithDefault (False, []) line badges
              marker = if selected then "›" else " "
              number = txt (marker <> T.justifyRight 3 ' ' (showText (line + 1)) <> "  ")
              numbered =
                if selected
                    then reportExtent SelectedStatement (withAttr headingAttr number)
                    else withAttr dimAttr number
              gutter =
                if null markers then emptyWidget else withAttr dimAttr (txt ("  " <> T.intercalate " " markers))
              contents = hBox (map (\(attribute, value) -> withAttr attribute (txt (safeText value))) chunks)
           in numbered <+> contents <+> gutter
        | (line, chunks) <- zip [0 ..] (splitSqlRows parts)
        ]

splitSqlRows :: [(AttrName, ByteString)] -> [[(AttrName, Text)]]
splitSqlRows = go []
    where
        go stack [] = [reverse stack]
        go stack ((attribute, bytes) : rest) =
            case T.splitOn "\n" (decodeUtf8With lenientDecode bytes) of
                [] -> go stack rest
                first : more -> addLines ((attribute, first) : stack) more
            where
                addLines current [] = go current rest
                addLines current (line : remaining) = reverse current : addLines [(attribute, line)] remaining

inspectorPane :: ViewState -> Widget Panel
inspectorPane state =
    padLeftRight 1 $
        vBox
            [ tabs
            , case inspector state of
                Timeline -> timelinePane state
                Dependencies -> viewport RightPane Vertical (dependenciesPane state)
                Metrics -> viewport RightPane Vertical (metricsPane state)
            ]
    where
        tabs =
            hBox
                ( intersperse
                    (txt "  ")
                    [tab Timeline "1 Timeline", tab Dependencies "2 Deps", tab Metrics "3 Metrics"]
                )
        tab view label = withAttr (if inspector state == view then activeTabAttr else dimAttr) (txt label)

timelinePane :: ViewState -> Widget Panel
timelinePane state =
    vBox
        [ withAttr dimAttr (txtWrap (safeText position))
        , viewport RightPane Vertical (vBox (map row (historyRows 8 state)))
        ]
    where
        position
            | Seq.null (frames state) = "Waiting for events"
            | otherwise =
                showText (cursor state + 1)
                    <> " / "
                    <> showText (Seq.length (frames state))
                    <> "  ·  "
                    <> filterLabel state
                    <> if T.null (query state) then "" else "  /" <> query state
        row (index, frame) =
            let active = index == cursor state
                marker = withAttr headingAttr (txt (if active then "› " else "  "))
                elapsedText = showText (traceMicros (record frame) `div` 1000) <> " ms"
                timestamp = withAttr dimAttr (txt (T.justifyRight 6 ' ' elapsedText <> "  "))
                label = txtWrap (safeText (eventLabel frame))
                entry = marker <+> timestamp <+> if active then withAttr headingAttr label else label
             in if active
                    then reportExtent SelectedEvent entry
                    else entry

dependenciesPane :: ViewState -> Widget Panel
dependenciesPane state =
    case selectedStatement (currentSource state) of
        Nothing -> txt "No statement at this step."
        Just (snapshot, sid, Span start end) ->
            let incoming = fromMaybe [] (lookup sid (snapshotEdges snapshot))
                outgoing = [dependent | (dependent, deps) <- snapshotEdges snapshot, sid `elem` deps]
                barriers = fromMaybe [] (lookup sid (snapshotBarriers snapshot))
                explanation = case IntMap.lookup (snapshotId snapshot) (retention (currentWorld state)) of
                    Nothing -> "No slice recorded for this snapshot"
                    Just (root, origin, kept) ->
                        origin
                            <> " from "
                            <> statementLabel root
                            <> "\n"
                            <> if sid == root
                                then "Selected slice root"
                                else
                                    if sid `elem` kept
                                        then case retentionPath snapshot root sid of
                                            Just path -> "Dependency path  " <> T.intercalate " → " (map statementLabel path)
                                            Nothing -> "Retained by the slice's additional roots or relaxed dependency policy"
                                        else "Outside the recorded slice"
                refinement =
                    if snapshotRuntimeRefined snapshot
                        then "Runtime-refined dependency analysis"
                        else "Static dependency analysis"
             in vBox $
                    [ withAttr
                        headingAttr
                        (txt (statementLabel sid <> "  [" <> showText start <> "," <> showText end <> ")"))
                    , txtWrap refinement
                    , txtWrap ("Predecessors  " <> ids incoming)
                    , txtWrap ("Successors    " <> ids outgoing)
                    , padTop (Pad 1) (withAttr dimAttr (txt "Barriers"))
                    ]
                        ++ (if null barriers then [txt "None"] else map barrierWidget barriers)
                        ++ [padTop (Pad 1) (withAttr dimAttr (txt "Slice retention")), txtWrap explanation]
    where
        selectedStatement (Just snapshot, _) = do
            (sid, spanValue) <- case drop (statementCursor state) (snapshotStatements snapshot) of
                item : _ -> Just item
                [] -> Nothing
            pure (snapshot, sid, spanValue)
        selectedStatement _ = Nothing
        ids [] = "—"
        ids values = T.intercalate ", " (map statementLabel values)
        barrierWidget (ScopedBarrier scope reason details) =
            txtWrap (safeText (showText reason <> " · " <> showText scope <> maybe "" (" · " <>) details))

retentionPath :: TraceSnapshot -> StatementId -> StatementId -> Maybe [StatementId]
retentionPath snapshot root target = walk Set.empty (Seq.singleton (root, [root]))
    where
        edges = Map.fromList (snapshotEdges snapshot)
        walk seen queue = case Seq.viewl queue of
            Seq.EmptyL -> Nothing
            (sid, path) Seq.:< rest
                | sid == target -> Just (reverse path)
                | Set.member sid seen -> walk seen rest
                | otherwise ->
                    let next = [(parent, parent : path) | parent <- Map.findWithDefault [] sid edges, Set.notMember parent seen]
                     in walk (Set.insert sid seen) (rest <> Seq.fromList next)

statementLabel :: StatementId -> Text
statementLabel sid = "#" <> showText (unStatementId sid)

metricsPane :: ViewState -> Widget Panel
metricsPane state =
    vBox $
        [ withAttr dimAttr (txt "Incumbent bytes / physical oracle calls")
        , txtWrap (sparkline selected)
        , txtWrap oracleTotals
        , padTop (Pad 1) (withAttr dimAttr (txt "Per family  ·  calls / wins / bytes saved"))
        ]
            ++ map costRow (sortOn (Ord.Down . physicalCalls . familyTotals . snd) (Map.toList (costs selected)))
            ++ [padTop (Pad 1) (withAttr dimAttr (txt "Speculative window"))]
            ++ windowRows
            ++ maybe [] policyRows (run selected)
    where
        selected = currentWorld state
        oracleTotals =
            let Totals {..} = totals selected
             in T.intercalate
                    "  ·  "
                    [ showText cacheHits <> " cache hits"
                    , showText cacheJoins <> " joins"
                    , showText certificateSkips <> " cert skips"
                    , showText cancellations <> " cancels"
                    ]
        policyRows setup =
            [ padTop (Pad 1) (withAttr dimAttr (txt "Search policy"))
            , txtWrap (safeText (runSearchPolicy setup))
            ]
        costRow (family, FamilyCost {..}) =
            let Totals {..} = familyTotals
             in txtWrap
                    ( safeText
                        ( candidateLabel family
                            <> "  "
                            <> showText physicalCalls
                            <> " / "
                            <> showText familyWins
                            <> " / "
                            <> showText familyBytes
                            <> " B   "
                            <> showText familyOracleTime
                            <> " µs oracle / "
                            <> showText familyResetTime
                            <> " µs reset  ·  "
                            <> showText familyTests
                            <> " verdicts  ·  "
                            <> showText cacheHits
                            <> " hit / "
                            <> showText cacheJoins
                            <> " join / "
                            <> showText certificateSkips
                            <> " cert / "
                            <> showText cancellations
                            <> " cancel"
                        )
                    )
        windowRows
            | maybe True ((<= 1) . runJobs) (run selected) = [txt "Set --jobs > 1 to see speculation."]
            | Just (group, slots) <- window selected =
                withAttr headingAttr (txt ("Window " <> showText group)) : map slotRow (IntMap.toAscList slots)
            | otherwise = [txt "Waiting for a window."]
        slotRow (slot, entries) =
            txtWrap
                ("slot " <> showText (slot + 1) <> "  ├─ " <> T.intercalate " ─ " (map segment (toList entries)))
        segment ident = case IntMap.lookup ident (proposals selected) of
            Nothing -> "—"
            Just item ->
                let ordinal = maybe "—" (showText . windowOrdinal) (candidatePosition (proposal item))
                 in ordinal <> " " <> decision item <> maybe "" (\us -> " " <> showText us <> " µs") (elapsed item)

sparkline :: World -> Text
sparkline selected = case toList (curve selected) of
    [] -> "—"
    points@((_, initial) : _) ->
        let values = reverse (take 30 (reverse points))
            scale bytes = max 0 (min 7 (7 * bytes `div` max 1 initial))
            glyph bytes = T.take 1 (T.drop (scale bytes) "▁▂▃▄▅▆▇█")
            drawn = T.concat (map (glyph . snd) values)
            summary = case Seq.viewr (curve selected) of
                _ Seq.:> (calls, bytes) -> showText calls <> " calls / " <> showText bytes <> " B"
                Seq.EmptyR -> ""
         in drawn <> "  " <> summary

palette :: AttrMap
palette =
    -- Use terminal defaults for all backgrounds, including padding and borders.
    attrMap
        V.defAttr
        [ (borderAttr, muted)
        , (dimAttr, muted)
        , (headingAttr, heading)
        , (activeTabAttr, heading `V.withStyle` V.underline)
        , (retainedAttr, V.defAttr)
        , (removedAttr, V.defAttr `V.withForeColor` V.red)
        , (insertedAttr, V.defAttr `V.withForeColor` V.green)
        ]
    where
        heading = V.defAttr `V.withStyle` V.bold
        muted = V.defAttr `V.withStyle` V.dim

headingAttr
    , dimAttr
    , activeTabAttr
    , retainedAttr
    , removedAttr
    , insertedAttr ::
        AttrName
headingAttr = attrName "heading"
dimAttr = attrName "dim"
activeTabAttr = attrName "activeTab"
retainedAttr = attrName "retained"
removedAttr = attrName "removed"
insertedAttr = attrName "inserted"

safeText :: Text -> Text
safeText = T.concatMap $ \c -> case c of
    '\t' -> "    "
    '\n' -> "\n"
    _
        | isControl c -> "�"
        | otherwise -> T.singleton c
