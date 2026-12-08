-- | Brick renderer for the trace visualizer.
module View (app) where

import Brick hiding (on)
import Brick.Widgets.Border (borderAttr, hBorder, vBorder)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isControl, isSpace)
import Data.Function (on)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (groupBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Graphics.Vty qualified as V
import Keymap (Panel (..), handleEvent, shortcutHelp)
import Occam.Core (
    BarrierScope (..),
    ScopedBarrier (..),
    Span (..),
    StatementId (..),
 )
import Occam.Trace
import SqlDiff (DiffHunk (..), DiffKind (..), DiffRow (..), unifiedDiff)
import Text.Wrap (defaultWrapSettings, wrapTextToLines)
import ViewState

app :: App ViewState Update Panel
app =
    App
        { appDraw = pure . draw
        , appChooseCursor = neverShowCursor
        , appHandleEvent = handleEvent
        , appStartEvent = pure ()
        , appAttrMap = const palette
        }

draw :: ViewState -> Widget Panel
draw state =
    vBox
        [ header state
        , hBorder
        , case inputMode state of
            HelpView -> keyboardHelp
            _ -> panels
        , hBorder
        , footer state
        ]
    where
        panels = Widget Greedy Greedy $ do
            size <- getContext
            let sql = sourcePane state
                sidebar = inspectorPane state
                available = availWidth size
            render $
                if available < 76
                    then vBox [vLimit (min 8 (max 3 (availHeight size `div` 3))) sidebar, hBorder, sql]
                    else hBox [hLimit (min 38 (max 24 (available * 28 `div` 100))) sidebar, vBorder, sql]

keyboardHelp :: Widget Panel
keyboardHelp =
    padLeftRight 1 $
        vBox
            [ withAttr headingAttr (txt "Keyboard shortcuts")
            , viewport HelpPane Vertical (vBox (map row shortcutHelp))
            ]
    where
        row (keys, description) = Widget Greedy Fixed $ do
            width <- availWidth <$> getContext
            render $
                if width < 40
                    then txtWrap (keys <> "  ·  " <> description)
                    else withAttr headingAttr (txt (T.justifyLeft 20 ' ' keys)) <+> txtWrap description

header :: ViewState -> Widget Panel
header state = padLeftRight 1 (statusLine <=> notice)
    where
        selected = displayWorld state
        info = safeText (T.intercalate " · " (mode : maybe [] setupDetails (run selected)))
        setupDetails setup =
            [runDialect setup, runStrategy setup] ++ [countLabel (runJobs setup) "job" | runJobs setup > 1]
        title write = withAttr headingAttr (txt "Occam") <+> withAttr dimAttr (write ("  " <> info))
        counts write = withAttr dimAttr (write progress)
        statusLine = Widget Greedy Fixed $ do
            width <- availWidth <$> getContext
            render $
                if T.null progress
                    then title txtWrap
                    else
                        if V.safeWcswidth (T.unpack (info <> progress)) + 9 <= width
                            then title txt <+> padLeft Max (counts txt)
                            else title txtWrap <=> counts txtWrap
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
                        " · "
                        [ initial <> showText bytes <> " B"
                        , countLabel (length (snapshotStatements snapshot)) "stmt"
                        , countLabel (physicalCalls selected) "oracle call"
                        ]
        notice = case problem state of
            Just message -> withAttr removedAttr (txtWrap (safeText message))
            Nothing
                | ended state
                , isNothing (finalResult (tailWorld state)) ->
                    withAttr removedAttr (txtWrap "Trace ended before a final status.")
                | otherwise -> emptyWidget
        countLabel count label = showText count <> " " <> label <> if count == 1 then "" else "s"

displayWorld :: ViewState -> World
displayWorld state
    | following state = tailWorld state
    | otherwise = currentWorld state

footer :: ViewState -> Widget Panel
footer state =
    padLeftRight 1 $ case inputMode state of
        Browse -> hints (maybe browseHints (<> "  ·  ? keys") (keyMessage state))
        PendingG -> hints "g  ·  g first  Esc cancel"
        SearchInput draft ->
            vBox
                [ withAttr headingAttr (txt "/ ") <+> txtWrap (safeText draft <> "▏")
                , hints "Enter find  Esc cancel  Ctrl-u clear"
                ]
        FilterMenu _ -> hints "j/k select  Enter apply  Esc cancel"
        HelpView -> hints "j/k scroll  Ctrl-d/u half page  Esc back"
    where
        hints = withAttr dimAttr . txtWrap
        browseHints =
            T.intercalate
                "  "
                (paneHints ++ followHint ++ ["? keys", "q quit"])
        paneHints = case (focus state, inspector state) of
            (SqlFocus, tab) ->
                [ if tab == Dependencies then "j/k stmt" else "j/k scroll"
                , "h/l pan"
                , if diffView state then "v best SQL" else "v diff"
                , "Esc back"
                ]
            (InspectorFocus, Timeline) -> ["j/k select", "J/K shrink", "Enter SQL", "f filter"]
            (InspectorFocus, Dependencies) ->
                ["j/k scroll", if inspectorDetails state then "Enter summary" else "Enter details", "Tab SQL"]
        followHint
            | live state && not (ended state) = [if following state then "Space pause" else "Space follow"]
            | otherwise = []

filterLabel :: Filter -> Text
filterLabel = \case
    Changes -> "Changes"
    All -> "All events"
    Accepted -> "Accepted"
    CertSkips -> "Certificate skips"
    Window -> "Speculation"
    Stage -> "Current stage"

filterPane :: Filter -> ViewState -> Widget Panel
filterPane selected state =
    vBox
        [ withAttr headingAttr (txt "Filter events")
        , viewport FilterPane Vertical (vBox (map option [minBound .. maxBound]))
        ]
    where
        stage = maybe "" ((" · " <>) . stageName) (currentFrame state)
        option choice =
            let label = safeText (filterLabel choice <> if choice == Stage then stage else "")
             in if choice == selected
                    then reportExtent SelectedFilter (withAttr headingAttr (txtWrap ("› " <> label)))
                    else txtWrap ("  " <> label)

sourcePane :: ViewState -> Widget Panel
sourcePane state =
    padLeftRight 1 $
        vBox
            [ withAttr titleAttr (txt title) <+> withAttr dimAttr (oneLine detail)
            , viewport SQL Both content
            ]
    where
        titleAttr
            | FilterMenu _ <- inputMode state = headingAttr
            | focus state == SqlFocus = focusAttr
            | otherwise = headingAttr
        (current, candidate) = currentSource state
        title
            | isJust candidate = "SQL diff"
            | Just snapshot <- current =
                if Just (snapshotId snapshot) == incumbent (currentWorld state)
                    then if isJust (finalResult (currentWorld state)) then "Final SQL" else "Best SQL"
                    else "Snapshot #" <> showText (snapshotId snapshot)
            | otherwise = "SQL"
        detail
            | Just frame <- currentFrame state
            , Just (snapshot, slice) <- frameSlice frame
            , Just (snapshotId snapshot) == (snapshotId <$> current) =
                "  ·  " <> sliceSummary snapshot slice
            | isJust candidate, Just frame <- currentFrame state = "  ·  " <> safeText (changeReason frame)
            | Just frame <- currentFrame state
            , TraceExactBound {} <- traceEvent (record frame) =
                "  ·  " <> eventLabel frame
            | Just result <- finalResult (currentWorld state) = "  ·  " <> safeText (resultMinimality result)
            | otherwise = ""
        content = case current of
            Nothing -> txt "Waiting for SQL"
            Just snapshot ->
                let source = unTraceBytes (snapshotSQL snapshot)
                    selected = if inspector state == Dependencies then Just (statementCursor state) else Nothing
                    attrs = statementMarkers snapshot selected
                 in case candidate of
                        Nothing -> drawSql attrs source
                        Just meta -> case unifiedDiff snapshot (candidatePatch meta) of
                            Right hunks -> drawDiff (if inspector state == Dependencies then attrs else IntMap.empty) hunks
                            Left err -> withAttr removedAttr (txtWrap (safeText (T.pack err)))

statementMarkers :: TraceSnapshot -> Maybe Int -> IntMap.IntMap (Bool, [Text])
statementMarkers snapshot selected = go 0 0 (BS.elemIndices 10 source) (snapshotStatements snapshot)
    where
        source = unTraceBytes (snapshotSQL snapshot)
        barriers = Map.fromList (snapshotBarriers snapshot)
        target = resultStatementId snapshot
        go _ _ _ [] = IntMap.empty
        go index !line remaining ((sid, Span start _) : more) =
            let (newlines, rest) = span (< start) remaining
                currentLine = line + length newlines
                selectedHere = Just index == selected
                badges = case Map.findWithDefault [] sid barriers of
                    [] -> ""
                    scopes | any ((== GlobalScope) . barrierScope) scopes -> " global"
                    _ -> " scoped"
                label =
                    (if selectedHere then "›" else "")
                        <> "#"
                        <> showText (unStatementId sid)
                        <> (if target == Just sid then " result" else "")
                        <> badges
                merge (a, labels) (b, others) = (a || b, labels ++ others)
                remainingMarkers = go (index + 1) currentLine rest more
             in if isJust selected || target == Just sid || not (T.null badges)
                    then IntMap.insertWith merge currentLine (selectedHere, [label]) remainingMarkers
                    else remainingMarkers

drawSql :: IntMap.IntMap (Bool, [Text]) -> ByteString -> Widget Panel
drawSql badges source =
    vBox
        [ drawStatementLine
            badges
            (Just index)
            (T.justifyRight 3 ' ' (showText (index + 1)) <> "  ")
            (txt (safeText line))
        | (index, line) <- zip [0 ..] (T.splitOn "\n" (decodeUtf8With lenientDecode source))
        ]

drawDiff :: IntMap.IntMap (Bool, [Text]) -> [DiffHunk] -> Widget Panel
drawDiff _ [] = txt "No SQL changes"
drawDiff badges hunks = vBox (map drawHunk hunks)
    where
        width =
            maximum
                ( 3
                    : [ T.length (showText (first + count))
                      | hunk <- hunks
                      , (first, count) <- [oldRange hunk, newRange hunk]
                      ]
                )
        drawHunk hunk =
            vBox $
                withAttr
                    hunkAttr
                    (txt ("@@ -" <> rangeLabel (oldRange hunk) <> " +" <> rangeLabel (newRange hunk) <> " @@"))
                    : map drawRow (hunkRows hunk)
        rangeLabel (first, count)
            | count == 0 = showText first <> ",0"
            | count == 1 = showText (first + 1)
            | otherwise = showText (first + 1) <> "," <> showText count
        drawRow row =
            let kind = diffKind row
                old = if kind == Inserted then Nothing else Just (oldLineIndex row)
                lineNumber = if kind == Removed then oldLineIndex row else newLineIndex row
                gutter = T.justifyRight width ' ' (showText (lineNumber + 1)) <> " "
                (sign, highlight) = case kind of
                    Context -> ("  ", id)
                    Removed -> ("- ", withAttr removedAttr)
                    Inserted -> ("+ ", withAttr insertedAttr)
                contents = highlight (txt (sign <> safeText (decodeUtf8With lenientDecode (lineBytes row))))
                line = drawStatementLine badges old gutter contents
             in if hasNewline row
                    then line
                    else line <=> padLeft (Pad (width + 4)) (withAttr dimAttr (txt "\\ No newline at end of file"))

drawStatementLine ::
    IntMap.IntMap (Bool, [Text]) -> Maybe Int -> Text -> Widget Panel -> Widget Panel
drawStatementLine badges index numbers contents = numbered <+> contents <+> gutter
    where
        (selected, markers) = maybe (False, []) (\line -> IntMap.findWithDefault (False, []) line badges) index
        marker = if selected then "›" else " "
        label = txt (marker <> numbers)
        numbered =
            if selected
                then reportExtent SelectedStatement (withAttr headingAttr label)
                else withAttr dimAttr label
        gutter = if null markers then emptyWidget else withAttr dimAttr (txt ("  " <> T.intercalate " " markers))

inspectorPane :: ViewState -> Widget Panel
inspectorPane state =
    padLeftRight 1 $ case inputMode state of
        FilterMenu choice -> filterPane choice state
        _ ->
            vBox
                [ tabs
                , case inspector state of
                    Timeline -> timelinePane state
                    Dependencies -> viewport InspectorPane Vertical (dependenciesPane state)
                ]
    where
        tabs = tab Timeline "1 Timeline" <+> txt "  " <+> tab Dependencies "2 Deps"
        tab view label = withAttr attribute (txt label)
            where
                attribute
                    | inspector state /= view = dimAttr
                    | focus state == InspectorFocus = focusedTabAttr
                    | otherwise = activeTabAttr

timelinePane :: ViewState -> Widget Panel
timelinePane state =
    vBox
        [ withAttr dimAttr (oneLine (safeText position))
        , Widget Greedy Greedy $ do
            height <- availHeight <$> getContext
            render $ case historyRows height state of
                [] -> withAttr dimAttr (txt "Waiting for events")
                rows -> viewport InspectorPane Vertical (vBox (map row rows))
        ]
    where
        position = positionLabel <> searchLabel
        searchLabel
            | T.null highlighted = ""
            | T.null positionLabel = "/" <> highlighted
            | otherwise = "  /" <> highlighted
        positionLabel
            | filterMode state == Changes = ""
            | otherwise =
                showText (cursor state + 1)
                    <> " / "
                    <> showText (Seq.length (frames state))
                    <> "  ·  "
                    <> activeFilter
        activeFilter = case filterMode state of
            Stage -> maybe (filterLabel Stage) ("Stage · " <>) (filterStage state)
            mode -> filterLabel mode
        highlighted = if searchHighlighted state then query state else ""
        needle = T.toCaseFold highlighted
        row (index, frame) =
            let active = index == cursor state
                markerAttr = if focus state == InspectorFocus then focusAttr else headingAttr
                marker = withAttr markerAttr (txt (if active then "› " else "  "))
                elapsedText = showText (traceMicros (record frame) `div` 1000) <> " ms"
                timestamp =
                    if filterMode state == Changes
                        then emptyWidget
                        else withAttr dimAttr (txt (T.justifyRight 6 ' ' elapsedText <> "  "))
                labelText = safeText (matchingLabel frame)
                label =
                    if filterMode state == Changes && T.null needle
                        then oneLine labelText
                        else highlightSearch needle labelText
                entry = marker <+> timestamp <+> if active then withAttr headingAttr label else label
             in if active
                    then reportExtent SelectedEvent entry
                    else entry
        matchingLabel frame
            | needle `T.isInfixOf` T.toCaseFold label = label
            | needle `T.isInfixOf` T.toCaseFold searchText = searchText
            | otherwise = label
            where
                label = timelineLabel (filterMode state) frame
                searchText = eventSearchText (filterMode state) frame

oneLine :: Text -> Widget Panel
oneLine value
    | T.null value = emptyWidget
    | otherwise = Widget Greedy Fixed $ do
        width <- availWidth <$> getContext
        render $
            if V.safeWcswidth (T.unpack value) > width
                then hLimit (max 0 (width - 1)) (txt value) <+> txt "…"
                else txt value

highlightSearch :: Text -> Text -> Widget Panel
highlightSearch needle content
    | T.null needle || not (needle `T.isInfixOf` T.toCaseFold content) = txtWrap content
    | otherwise = Widget Greedy Fixed $ do
        width <- availWidth <$> getContext
        render $ vBox $ concatMap (wrapped width) (T.lines content)
    where
        wrapped _ "" = [txt " "]
        wrapped width line = drawRows (markMatches needle line) (wrapTextToLines defaultWrapSettings width line)
        drawRows _ [] = []
        drawRows marks (line : rest) =
            let (lineMarks, remaining) = splitAt (T.length line) marks
                spans = groupBy ((==) `on` fst) lineMarks
                row = hBox [drawSpan matched (character : map snd more) | (matched, character) : more <- spans]
             in (if T.null line then txt " " else row) : drawRows (dropWhile (isSpace . snd) remaining) rest
        drawSpan matched chars =
            let segment = txt (T.pack chars)
             in if matched then withAttr searchMatchAttr segment else segment

-- | Map the case-folded matches back to the original characters before wrapping.
markMatches :: Text -> Text -> [(Bool, Char)]
markMatches needle line = mark 0 (ranges 0 (T.toCaseFold line)) (T.unpack line)
    where
        size = T.length needle
        ranges offset remaining =
            let (before, fromMatch) = T.breakOn needle remaining
                start = offset + T.length before
                end = start + size
             in if T.null fromMatch then [] else (start, end) : ranges end (T.drop size fromMatch)
        mark _ _ [] = []
        mark _ [] chars = map (False,) chars
        mark offset found@((start, end) : later) chars@(character : rest)
            | offset >= end = mark offset later chars
            | otherwise = (next > start, character) : mark next found rest
            where
                next = offset + T.length (T.toCaseFold (T.singleton character))

dependenciesPane :: ViewState -> Widget Panel
dependenciesPane state =
    case selectedStatement (currentSource state) of
        Nothing -> txt "No statement at this step."
        Just (snapshot, sid, Span start end) ->
            let incoming = fromMaybe [] (lookup sid (snapshotEdges snapshot))
                outgoing = [dependent | (dependent, deps) <- snapshotEdges snapshot, sid `elem` deps]
                barriers = fromMaybe [] (lookup sid (snapshotBarriers snapshot))
                slice = do
                    (source, evidence) <- currentFrame state >>= frameSlice
                    let root = sliceRoot evidence
                    let reason
                            | sid == root = "Slice root"
                            | IntSet.notMember (unStatementId sid) (sliceKept evidence) = "Outside the recorded slice"
                            | Just path <- retentionPath snapshot root sid =
                                "Kept via " <> T.intercalate " → " (map statementLabel path)
                            | otherwise = "Kept by additional roots or relaxed dependency policy"
                    if snapshotId source == snapshotId snapshot
                        then Just (sliceOrigin evidence <> " from " <> statementLabel root, reason)
                        else Nothing
                refinement =
                    if snapshotRuntimeRefined snapshot
                        then "Runtime-refined dependency analysis"
                        else "Static dependency analysis"
                summary =
                    maybe [] (\(_, reason) -> [txtWrap reason]) slice
                        ++ [txtWrap ("Requires  " <> briefIds incoming) | not (null incoming)]
                        ++ [txtWrap ("Used by   " <> briefIds outgoing) | not (null outgoing)]
                        ++ map briefBarrier (take 2 barriers)
                        ++ [txt ("+" <> showText (length barriers - 2) <> " more barriers") | length barriers > 2]
                detail =
                    [ withAttr
                        headingAttr
                        (txt (statementLabel sid <> "  [" <> showText start <> "," <> showText end <> ")"))
                    , txtWrap refinement
                    , txtWrap ("Predecessors  " <> ids incoming)
                    , txtWrap ("Successors    " <> ids outgoing)
                    , padTop (Pad 1) (withAttr dimAttr (txt "Barriers"))
                    ]
                        ++ (if null barriers then [txt "None"] else map barrierWidget barriers)
                        ++ [ padTop (Pad 1) (withAttr dimAttr (txt "Slice retention"))
                           , txtWrap
                                ( safeText
                                    (maybe "No slice recorded for this snapshot" (\(origin, reason) -> origin <> "\n" <> reason) slice)
                                )
                           ]
             in vBox $
                    if inspectorDetails state
                        then detail
                        else
                            withAttr headingAttr (txt (statementLabel sid))
                                : if null summary then [txt "No dependencies or barriers recorded"] else summary
    where
        selectedStatement (Just snapshot, _) = do
            (sid, spanValue) <- case drop (statementCursor state) (snapshotStatements snapshot) of
                item : _ -> Just item
                [] -> Nothing
            pure (snapshot, sid, spanValue)
        selectedStatement _ = Nothing
        ids [] = "—"
        ids values = T.intercalate ", " (map statementLabel values)
        briefIds values = ids (take 6 values) <> if length values > 6 then "  +" <> showText (length values - 6) else ""
        briefBarrier (ScopedBarrier scope reason _) = txtWrap ("Barrier  " <> showText reason <> " · " <> showText scope)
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

sliceSummary :: TraceSnapshot -> SliceRetention -> Text
sliceSummary snapshot slice =
    rootLabel <> statementLabel root <> " · " <> sliceRatio snapshot slice <> " kept"
    where
        root = sliceRoot slice
        rootLabel = if resultStatementId snapshot == Just root then "Result " else "Root "

palette :: AttrMap
palette =
    -- Use terminal defaults for all backgrounds, including padding and borders.
    attrMap
        V.defAttr
        [ (borderAttr, muted)
        , (dimAttr, muted)
        , (headingAttr, heading)
        , (focusAttr, focused)
        , (hunkAttr, V.defAttr `V.withForeColor` V.cyan)
        , (activeTabAttr, V.defAttr `V.withStyle` V.underline)
        , (focusedTabAttr, focused `V.withStyle` V.underline)
        , (searchMatchAttr, V.defAttr `V.withStyle` V.reverseVideo)
        , (removedAttr, V.defAttr `V.withForeColor` V.red)
        , (insertedAttr, V.defAttr `V.withForeColor` V.green)
        ]
    where
        heading = V.defAttr `V.withStyle` V.bold
        focused = heading `V.withForeColor` V.cyan
        muted = V.defAttr `V.withStyle` V.dim

headingAttr
    , dimAttr
    , focusAttr
    , hunkAttr
    , activeTabAttr
    , focusedTabAttr
    , searchMatchAttr
    , removedAttr
    , insertedAttr ::
        AttrName
headingAttr = attrName "heading"
dimAttr = attrName "dim"
focusAttr = attrName "focus"
hunkAttr = attrName "hunk"
activeTabAttr = attrName "activeTab"
focusedTabAttr = attrName "focusedTab"
searchMatchAttr = attrName "searchMatch"
removedAttr = attrName "removed"
insertedAttr = attrName "inserted"

safeText :: Text -> Text
safeText = T.concatMap $ \c -> case c of
    '\t' -> "    "
    '\n' -> "\n"
    _
        | isControl c -> "�"
        | otherwise -> T.singleton c
