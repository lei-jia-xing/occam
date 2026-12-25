-- | Brick renderer for the trace visualizer.
module View (app) where

import Brick hiding (on)
import Brick.Widgets.Border (borderAttr, hBorder, vBorder)
import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.Function (on)
import Data.List (groupBy)
import Data.Maybe (isJust, isNothing)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Graphics.Vty qualified as V
import Keymap (Panel (..), handleEvent, shortcutHelp)
import Occam.Trace
import SourceLines (LineKind (..), SourceLine (..), SourceView (..), safeText, sliceColumns)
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
            SummaryView -> summaryView state
            _ -> panels
        , hBorder
        , footer state
        ]
    where
        panels = Widget Greedy Greedy $ do
            size <- getContext
            let sql = maybe (sourcePane state) (relationsPreview state) (statementRelations state)
                sidebar = timelineSidebar state
                available = availWidth size
                stackedHeight
                    | availHeight size < 10 = 2
                    | otherwise = min 8 (availHeight size `div` 3)
            render $
                if available < 76
                    then vBox [vLimit stackedHeight sidebar, hBorder, sql]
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

summaryView :: ViewState -> Widget Panel
summaryView state =
    padLeftRight 1 $
        vBox
            [ withAttr headingAttr (txt "Run summary")
            , viewport SummaryPane Vertical $
                Widget Greedy Fixed $ do
                    width <- availWidth <$> getContext
                    let barWidth = max 12 (min 64 (width - 2))
                        curve = renderSparkline barWidth (tsSeries summary)
                    render $
                        vBox
                            ( [ txt " "
                              , withAttr headingAttr (txt "Shrink curve")
                              , withAttr dimAttr (txt sizeLine)
                              ]
                                ++ [withAttr focusAttr (txt curve) | not (T.null curve)]
                                ++ [ txt " "
                                   , withAttr headingAttr (txt "Totals")
                                   , txtWrap totalsLine
                                   ]
                                ++ [ withAttr dimAttr (txtWrap ("Minimality: " <> resultMinimality res))
                                   | Just res <- [finalResult (tailWorld state)]
                                   ]
                                ++ [ txt " "
                                   , withAttr headingAttr (txt "Stages")
                                   , withAttr dimAttr (txt stageHeader)
                                   ]
                                ++ map stageRow (tsStages summary)
                            )
            ]
    where
        summary = buildTraceSummary state
        pctText
            | tsInitialBytes summary <= 0 = "0.0%"
            | otherwise =
                let saved = max 0 (tsInitialBytes summary - tsCurrentBytes summary)
                    tenths = (saved * 1000) `div` tsInitialBytes summary
                 in showText (tenths `div` 10) <> "." <> showText (tenths `mod` 10) <> "%"
        sizeLine =
            showText (tsInitialBytes summary)
                <> " B → "
                <> showText (tsCurrentBytes summary)
                <> " B (-"
                <> pctText
                <> ")"
                <> maybe "" (\n -> " · " <> showText n <> " stmts") (tsCurrentStmts summary)
        totalsLine =
            T.intercalate
                "  ·  "
                [ showText (tsTotalEvents summary) <> " events"
                , showText (tsPhysicalCalls summary) <> " oracle calls"
                , showText (tsAccepted summary) <> " accepted"
                , showText (tsRejected summary) <> " rejected"
                , showText (tsCertSkips summary) <> " cert skips"
                , showText (tsCacheHits summary) <> " cache hits"
                ]
        stageHeader =
            T.justifyLeft 26 ' ' "Stage"
                <> T.justifyRight 8 ' ' "Events"
                <> T.justifyRight 9 ' ' "Shrinks"
                <> T.justifyRight 10 ' ' "Saved"
                <> T.justifyRight 10 ' ' "Time"
        stageRow StageSummary {..} =
            let label = safeText (T.take 25 ssName)
                savedText = if ssBytesSaved > 0 then "-" <> showText ssBytesSaved <> " B" else "0 B"
                timeText = if ssMicros > 0 then showText (ssMicros `div` 1000) <> " ms" else "—"
                rowText =
                    T.justifyLeft 26 ' ' label
                        <> T.justifyRight 8 ' ' (showText ssEvents)
                        <> T.justifyRight 9 ' ' (showText ssShrinks)
                        <> T.justifyRight 10 ' ' savedText
                        <> T.justifyRight 10 ' ' timeText
             in if ssShrinks > 0 then txt rowText else withAttr dimAttr (txt rowText)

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
        progress = case incumbent selected >>= lookupSnapshot selected of
            Nothing -> ""
            Just snapshot ->
                let bytes = BS.length (unTraceBytes (snapshotSQL snapshot))
                    original = maybe bytes runInitialBytes (run selected)
                    initial = if original == bytes then "" else showText original <> " → "
                    miniSeries = tsSeries (buildTraceSummary state)
                    spark =
                        [ renderSparkline 10 miniSeries
                        | length miniSeries >= 2 && minimum miniSeries /= maximum miniSeries
                        ]
                 in T.intercalate
                        " · "
                        ( spark
                            ++ [ initial <> showText bytes <> " B"
                               , countLabel (length (snapshotStatements snapshot)) "stmt"
                               , countLabel (physicalCalls selected) "oracle call"
                               ]
                        )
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
        Browse -> Widget Greedy Fixed $ do
            width <- availWidth <$> getContext
            let keys = if width < 58 then compactHints else browseHints
            render (hints (maybe keys (<> "  ·  ? keys") (keyMessage state)))
        PendingG -> hints "g  ·  g first  Esc cancel"
        SearchInput draft ->
            vBox
                [ withAttr headingAttr (txt "/ ") <+> txtWrap (safeText draft <> "▏")
                , hints "Enter find  Esc cancel  Ctrl-u clear"
                ]
        FilterMenu _ -> hints "j/k select  Enter apply  Esc cancel"
        HelpView -> hints "j/k scroll  Ctrl-d/u half page  Esc back"
        SummaryView -> hints "j/k scroll  Ctrl-d/u half page  s/Esc back"
    where
        hints = withAttr dimAttr . txtWrap
        browseHints =
            T.intercalate
                "  "
                (paneHints ++ searchHint ++ followHint ++ ["s summary", "? keys", "q quit"])
        compactHints
            | isJust (relationPreview state) = "j/k pick  Enter follow  Esc back"
            | focus state == SqlFocus = "j/k scroll  p relations  Esc back"
            | searchHighlighted state = "p relations  Esc clear  ? keys"
            | otherwise = "j/k select  p relations  ? keys"
        paneHints
            | isJust (relationPreview state) = ["j/k preview", "Enter follow", "Esc back", "p close"]
            | focus state == SqlFocus =
                [ "j/k scroll"
                , "h/l pan"
                , if diffView state then "v best SQL" else "v diff"
                , "p relations"
                ]
            | otherwise = ["j/k select", "J/K shrink", "p relations", "f filter"]
        searchHint = ["Esc clear" | timelineFocused state && searchHighlighted state]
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
            [ sqlHeading state title <+> withAttr dimAttr (oneLine detail)
            , content
            ]
    where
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
        content = lineView SQL (sqlScroll state) (sqlSource state)

sqlHeading :: ViewState -> Text -> Widget Panel
sqlHeading state = withAttr titleAttr . txt
    where
        titleAttr
            | FilterMenu _ <- inputMode state = headingAttr
            | focus state == SqlFocus = focusAttr
            | otherwise = headingAttr

{- | Draw only the rows that fit and pan text past a fixed gutter, so a
multi-megabyte source costs the same per frame as a screenful.
-}
lineView :: Panel -> (Int, Int) -> SourceView -> Widget Panel
lineView name (top, left) view =
    reportExtent name $ Widget Greedy Greedy $ do
        context <- getContext
        let height = availHeight context
            width = availWidth context
            rows = sourceLines view
            firstRow = max 0 (min (Seq.length rows - height) top)
            -- Skip measuring every row while the view is not panned.
            firstColumn = if left <= 0 then 0 else max 0 (min (sourceWidth view - width) left)
            onScreen = toList (Seq.take height (Seq.drop firstRow rows))
        render (padRight Max (padBottom Max (vBox (map (sourceRow width firstColumn) onScreen))))

sourceRow :: Int -> Int -> SourceLine -> Widget Panel
sourceRow width left line
    | T.null (lineGutter line) && T.null shown && T.null badges = txt " "
    | otherwise =
        withAttr dimAttr (txt (lineGutter line))
            <+> withAttr' (txt shown)
            <+> withAttr dimAttr (txt badges)
    where
        columns = width - textWidth (lineGutter line)
        shown = sliceColumns left columns (lineText line)
        badges
            | T.null (lineBadges line) = ""
            | otherwise =
                let remaining = lineTextWidth line - left
                 in sliceColumns (max 0 (-remaining)) (columns - max 0 remaining) (lineBadges line)
        withAttr' = case lineKind line of
            PlainLine -> id
            NoteLine -> withAttr dimAttr
            HunkLine -> withAttr hunkAttr
            RemovedLine -> withAttr removedAttr
            InsertedLine -> withAttr insertedAttr
            ErrorLine -> withAttr removedAttr

timelineSidebar :: ViewState -> Widget Panel
timelineSidebar state =
    padLeftRight 1 $ case inputMode state of
        FilterMenu choice -> filterPane choice state
        _ -> withAttr titleAttr (txt "Timeline") <=> timelinePane state
    where
        titleAttr = if timelineFocused state then focusAttr else headingAttr

timelineFocused :: ViewState -> Bool
timelineFocused state = focus state == TimelineFocus && isNothing (relationPreview state)

timelinePane :: ViewState -> Widget Panel
timelinePane state =
    vBox
        [ withAttr dimAttr (oneLine (safeText position))
        , Widget Greedy Greedy $ do
            height <- availHeight <$> getContext
            render $ case historyRows height state of
                [] -> withAttr dimAttr (txt "Waiting for events")
                rows -> viewport TimelinePane Vertical (vBox (map row rows))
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
                markerAttr = if timelineFocused state then focusAttr else headingAttr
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

relationsPreview :: ViewState -> StatementRelations -> Widget Panel
relationsPreview state relations = Widget Greedy Greedy $ do
    height <- availHeight <$> getContext
    -- Keep the current diff or best SQL in sight without starving the preview on short terminals.
    let pinned = [vLimit (min 8 (height `div` 3)) (sourcePane state) <=> hBorder | height >= 15]
    render $ vBox (pinned ++ [padLeftRight 1 (heading <=> browser)])
    where
        heading = withAttr focusAttr (oneLine ("Relations · " <> safeText (relationContext relations)))
        rows = relationRows relations
        browser = Widget Greedy Greedy $ do
            height <- availHeight <$> getContext
            let compact = height < 6
                listHeight = if compact then 1 else min (length rows) (min 9 (height `div` 2))
            render $
                vBox
                    ( [vLimit listHeight (viewport RelationsPane Vertical (vBox rows))]
                        ++ [hBorder | not compact]
                        ++ [statementPreview (not compact) state relations]
                    )

relationRows :: StatementRelations -> [Widget Panel]
relationRows relations = concatMap section groups ++ [withAttr dimAttr (txt "No direct relations") | isolated]
    where
        groups = relationGroups relations
        isolated = isJust (relationCenter relations) && length groups == 1
        snapshot = relationSource relations
        result = resultStatementId snapshot
        section (title, entries) = [withAttr dimAttr (txt title) | not (T.null title)] ++ map row entries
        row (sid, spanValue) =
            let selected = sid == fst (relationSelected relations)
                center = Just sid == relationCenter relations
                marker
                    | selected = "› "
                    | center = "• "
                    | otherwise = "  "
                snippet =
                    T.unwords (T.words (decodeUtf8With lenientDecode (BS.take 160 (statementBytes snapshot spanValue))))
                label = statementLabel sid <> (if result == Just sid then " result  " else "  ") <> safeText snippet
                entry = oneLine (marker <> label)
             in if selected
                    then reportExtent SelectedRelation (withAttr focusAttr entry)
                    else if center then withAttr headingAttr entry else entry

statementPreview :: Bool -> ViewState -> StatementRelations -> Widget Panel
statementPreview showHeading state relations =
    vBox $
        [withAttr headingAttr (oneLine ("SQL · " <> description)) | showHeading]
            ++ [maybe emptyWidget (lineView RelationSQL (relationScroll state)) (relationSourceView state)]
    where
        selected = fst (relationSelected relations)
        description = case relationCenter relations of
            Just center
                | center /= selected
                , requires center selected ->
                    statementLabel selected <> " · required by " <> statementLabel center
                | center /= selected
                , requires selected center ->
                    statementLabel selected <> " · requires " <> statementLabel center
            _ -> statementLabel selected
        requires sid dep = maybe False (elem dep) (lookup sid (snapshotEdges (relationSource relations)))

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
    , searchMatchAttr
    , removedAttr
    , insertedAttr ::
        AttrName
headingAttr = attrName "heading"
dimAttr = attrName "dim"
focusAttr = attrName "focus"
hunkAttr = attrName "hunk"
searchMatchAttr = attrName "searchMatch"
removedAttr = attrName "removed"
insertedAttr = attrName "inserted"
