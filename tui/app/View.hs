-- | Brick renderer and keyboard controls.
module View (app) where

import Brick
import Brick.Widgets.Border (borderWithLabel)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isControl)
import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortOn)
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

data Panel = SQL | RightPane deriving (Eq, Ord, Show)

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
handleEvent (AppEvent update) = modify (appendUpdate update)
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
            (V.KUp, []) -> modify (moveStatement (-1))
            (V.KDown, []) -> modify (moveStatement 1)
            (V.KChar ' ', []) ->
                if following state then modify (\s -> s {following = False}) else navigate followEnd
            (V.KChar 'f', []) -> navigate followEnd
            (V.KChar '/', []) -> modify (\s -> s {editing = True, following = False})
            (V.KChar 'v', []) -> navigate (\s -> s {diffView = not (diffView s), statementCursor = 0})
            (V.KChar '1', []) -> selectInspector Timeline
            (V.KChar '2', []) -> selectInspector Dependencies
            (V.KChar '3', []) -> selectInspector Metrics
            (V.KPageDown, []) -> vScrollBy (viewportScroll SQL) 8
            (V.KPageUp, []) -> vScrollBy (viewportScroll SQL) (-8)
            (V.KChar 'h', []) -> hScrollBy (viewportScroll SQL) (-12)
            (V.KChar 'l', []) -> hScrollBy (viewportScroll SQL) 12
            (V.KChar 'g', []) -> vScrollBy (viewportScroll RightPane) (-5)
            (V.KChar 'G', []) -> vScrollBy (viewportScroll RightPane) 5
            _ -> pure ()
handleEvent _ = pure ()

navigate :: (ViewState -> ViewState) -> EventM Panel ViewState ()
navigate update = do
    modify update
    vScrollToBeginning (viewportScroll SQL)
    vScrollToBeginning (viewportScroll RightPane)

selectInspector :: Inspector -> EventM Panel ViewState ()
selectInspector tab = do
    modify (\state -> state {inspector = tab})
    vScrollToBeginning (viewportScroll RightPane)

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
        , Widget Greedy Greedy $ do
            size <- getContext
            let sql = sourcePane state
                right = inspectorPane state
                available = availWidth size
            render $
                if available < 78
                    then vBox [vLimit (max 5 (availHeight size `div` 2)) sql, right]
                    else hBox [hLimit (available * 56 `div` 100) sql, right]
        , footer state
        ]

header :: ViewState -> Widget Panel
header state =
    withAttr headerAttr $
        vBox
            [ txtWrap (" OCCAM  " <> info <> "  │  " <> stage <> "  │  " <> mode)
            , txtWrap (" " <> size <> "  │  " <> count <> exact)
            , notice
            ]
    where
        selected = currentWorld state
        info = case run selected of
            Nothing -> "Waiting for trace"
            Just setup ->
                T.intercalate " / " [runDialect setup, runStrategy setup, runSearchPolicy setup]
                    <> "  j"
                    <> showText (runJobs setup)
        stage
            | Just final <- finalResult selected =
                resultStatus final
                    <> "  "
                    <> resultMinimality final
                    <> if resultValidationPassed final then "  validated" else "  unvalidated"
            | otherwise = maybe "setup" stageName (currentFrame state)
        mode
            | live state && following state && not (ended state) = "LIVE FOLLOW"
            | live state && not (following state) = "PAUSED"
            | live state = "LIVE ENDED"
            | otherwise = "REPLAY"
        size = case incumbent selected >>= (\ident -> IntMap.lookup ident (snapshots selected)) of
            Nothing -> "—"
            Just snapshot ->
                let bytes = BS.length (unTraceBytes (snapshotSQL snapshot))
                    original = maybe bytes runInitialBytes (run selected)
                    ratio = if original == 0 then 100 else 100 * bytes `div` original
                 in showText bytes
                        <> " B / "
                        <> showText (length (snapshotStatements snapshot))
                        <> " stmts  ("
                        <> showText ratio
                        <> "% of input)"
        Totals {..} = totals selected
        count =
            "calls "
                <> showText physicalCalls
                <> "  hits/joins "
                <> showText cacheHits
                <> "/"
                <> showText cacheJoins
                <> "  cert "
                <> showText certificateSkips
                <> "  cancels "
                <> showText cancellations
        exact = case bounds selected of
            Nothing -> ""
            Just (domain, low, high) -> "  │  " <> domainLabel domain <> " [" <> showText low <> ", " <> showText high <> "] B"
        notice = case problem state of
            Just message -> withAttr removedAttr (txtWrap (safeText message))
            Nothing
                | ended state
                , isNothing (finalResult (tailWorld state)) ->
                    txtWrap " Trace ended before a final status."
                | otherwise -> emptyWidget

domainLabel :: TraceExactDomain -> Text
domainLabel ExactStatementDeletions = "statement bound"
domainLabel ExactReachableRewrites = "rewrite bound"

footer :: ViewState -> Widget Panel
footer state =
    withAttr headerAttr $
        txtWrap $
            if editing state
                then " / " <> query state <> "▏   Tab filter " <> filterLabel state <> "   Enter apply   Esc close"
                else
                    " ←/→ n/p step  J/K/Enter shrink  [/] stage  ↑/↓ stmt  Space/f follow  / filter  v view  1–3 tabs  q quit"

filterLabel :: ViewState -> Text
filterLabel state =
    showText (filterMode state) <> case filterMode state of
        Stage -> maybe "" (" " <>) (filterStage state)
        _ -> ""

sourcePane :: ViewState -> Widget Panel
sourcePane state =
    borderWithLabel (txt title) $
        viewport SQL Both $
            case currentSource state of
                (Nothing, _) -> txt " Waiting for SQL"
                (Just snapshot, candidate) ->
                    let source = unTraceBytes (snapshotSQL snapshot)
                        attrs = statementMarkers snapshot (statementCursor state)
                     in case candidate of
                            Nothing -> drawSql attrs [(retainedAttr, source)]
                            Just meta -> case (tracePatchEdits snapshot (candidatePatch meta), applyTracePatch snapshot (candidatePatch meta)) of
                                (Right edits, Right bytes) ->
                                    let (originalParts, candidateParts) = diffParts source edits
                                     in vBox
                                            [ drawSql attrs originalParts
                                            , withAttr headerAttr (txt (" Candidate  " <> showText (BS.length bytes) <> " B"))
                                            , drawSql IntMap.empty candidateParts
                                            ]
                                (Left err, _) -> txt (T.pack err)
                                (_, Left err) -> txt (T.pack err)
    where
        title = if diffView state then " SQL · Candidate diff " else " SQL · Incumbent "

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
        [ let numbered = withAttr dimAttr (padRight (Pad 1) (txt (T.justifyRight 4 ' ' (showText (line + 1)))))
              (selected, markers) = IntMap.findWithDefault (False, []) line badges
              gutter =
                if null markers then emptyWidget else withAttr accentAttr (txt ("  " <> T.intercalate " " markers))
              contents = hBox (map (\(attribute, value) -> withAttr attribute (txt (safeText value))) chunks)
              row = numbered <+> contents <+> gutter
           in if selected then visible row else row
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
    borderWithLabel (txt title) $
        viewport RightPane Vertical $
            padLeftRight 1 $ case inspector state of
                Timeline -> timelinePane state
                Dependencies -> dependenciesPane state
                Metrics -> metricsPane state
    where
        title = case inspector state of
            Timeline -> " 1 Timeline "
            Dependencies -> " 2 Deps & Barriers "
            Metrics -> " 3 Metrics & Window "

timelinePane :: ViewState -> Widget Panel
timelinePane state =
    vBox $
        withAttr
            dimAttr
            ( txtWrap
                ( filterLabel state
                    <> "   "
                    <> showText (cursor state + 1)
                    <> " / "
                    <> showText (Seq.length (frames state))
                )
            )
            : map row (historyRows 8 state)
    where
        row (index, frame) =
            let active = index == cursor state
                elapsedText = showText (traceMicros (record frame) `div` 1000) <> "ms"
                label = (if active then "› " else "  ") <> elapsedText <> "  " <> eventLabel frame
                entry = txtWrap (safeText label)
             in if active
                    then visible (withAttr accentAttr entry)
                    else if acceptedShrink frame then withAttr insertedAttr entry else entry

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
                        accentAttr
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
        , txt (sparkline selected)
        , padTop (Pad 1) (withAttr dimAttr (txt "Per family  ·  calls / wins / bytes saved"))
        ]
            ++ map costRow (sortOn (Ord.Down . physicalCalls . familyTotals . snd) (Map.toList (costs selected)))
            ++ [padTop (Pad 1) (withAttr dimAttr (txt "Speculative window"))]
            ++ windowRows
    where
        selected = currentWorld state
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
                withAttr accentAttr (txt ("Window " <> showText group)) : map slotRow (IntMap.toAscList slots)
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
    attrMap
        V.defAttr
        [ (headerAttr, V.defAttr `V.withBackColor` V.blue `V.withForeColor` V.white)
        , (dimAttr, V.defAttr `V.withStyle` V.dim)
        , (accentAttr, V.defAttr `V.withForeColor` V.brightCyan `V.withStyle` V.bold)
        , (retainedAttr, V.defAttr)
        , (removedAttr, V.defAttr `V.withForeColor` V.brightRed)
        , (insertedAttr, V.defAttr `V.withForeColor` V.brightGreen)
        ]

headerAttr, dimAttr, accentAttr, retainedAttr, removedAttr, insertedAttr :: AttrName
headerAttr = attrName "header"
dimAttr = attrName "dim"
accentAttr = attrName "accent"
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
