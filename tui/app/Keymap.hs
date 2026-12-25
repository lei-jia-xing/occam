-- | Keyboard navigation and input for the trace visualizer.
module Keymap (Panel (..), handleEvent, shortcutHelp) where

import Brick
import Control.Monad (unless, when)
import Data.Char (isControl)
import Data.Maybe (fromMaybe, isJust)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Vty qualified as V
import SourceLines (SourceView (..))
import ViewState

data Panel
    = SQL
    | TimelinePane
    | RelationsPane
    | RelationSQL
    | HelpPane
    | SummaryPane
    | FilterPane
    | SelectedRelation
    | SelectedEvent
    | SelectedFilter
    deriving (Eq, Ord, Show)

type KeyPress = (V.Key, [V.Modifier])
type Action = EventM Panel ViewState ()

data Shortcut = Shortcut !Text !Text ![(KeyPress, Action)]

shortcutHelp :: [(Text, Text)]
shortcutHelp = [(keys, description) | Shortcut keys description _ <- shortcuts]

handleEvent :: BrickEvent Panel Update -> EventM Panel ViewState ()
handleEvent event = dispatch event >> modify refreshSource

dispatch :: BrickEvent Panel Update -> EventM Panel ViewState ()
dispatch (AppEvent update) = do
    previous <- get
    let state = appendUpdate update previous
    put state
    when (following state && cursor state /= cursor previous) revealSelection
dispatch (VtyEvent (V.EvKey key modifiers)) = do
    state <- get
    let pressed = (key, modifiers)
    case inputMode state of
        Browse -> do
            modify (\s -> s {keyMessage = Nothing})
            fromMaybe (pure ()) (lookup pressed keymap)
        PendingG -> do
            setInputMode Browse
            when (pressed == (V.KChar 'g', [])) (focusEdge Up)
        SearchInput draft -> editSearch draft pressed
        FilterMenu choice -> chooseFilter choice pressed
        HelpView -> helpKey pressed
        SummaryView -> summaryKey pressed
dispatch (VtyEvent (V.EvResize _ _)) = do
    revealSelection
    makeVisible SelectedFilter
dispatch _ = pure ()

keymap :: [(KeyPress, Action)]
keymap = concat [bindings | Shortcut _ _ bindings <- shortcuts]

shortcuts :: [Shortcut]
shortcuts =
    [ Shortcut
        "j / k, ↓ / ↑"
        "Select events, scroll SQL, or preview a statement in Relations."
        (bind [V.KChar 'j', V.KDown] (moveFocused 1) ++ bind [V.KChar 'k', V.KUp] (moveFocused (-1)))
    , Shortcut
        "h / l, ← / →"
        "Pan the focused SQL view left or right."
        (bind [V.KChar 'h', V.KLeft] (panSQL (-12)) ++ bind [V.KChar 'l', V.KRight] (panSQL 12))
    , Shortcut
        "Ctrl-d / Ctrl-u"
        "Move down or up half a page in the focused pane."
        (ctrl 'd' (pageFocused Down 2) ++ ctrl 'u' (pageFocused Up 2))
    , Shortcut
        "PageDown / PageUp"
        "Move down or up a full page in the focused pane."
        (bind [V.KPageDown] (pageFocused Down 1) ++ bind [V.KPageUp] (pageFocused Up 1))
    , Shortcut
        "gg / G"
        "Go to the first or last item or scroll to the ends of SQL."
        (bind [V.KChar 'g'] (setInputMode PendingG) ++ bind [V.KChar 'G'] (focusEdge Down))
    , Shortcut
        "J / K"
        "Jump to the next or previous accepted shrink from either pane."
        (bind [V.KChar 'J'] (navigate (moveAccepted 1)) ++ bind [V.KChar 'K'] (navigate (moveAccepted (-1))))
    , Shortcut
        "] / ["
        "Jump to the next or previous stage from either pane."
        (bind [V.KChar ']'] (navigate (moveStage 1)) ++ bind [V.KChar '['] (navigate (moveStage (-1))))
    , Shortcut
        "Tab"
        "Switch focus between Timeline and SQL."
        ( bind
            [V.KChar '\t', V.KBackTab]
            ( modify
                (\s -> s {relationPreview = Nothing, focus = if focus s == SqlFocus then TimelineFocus else SqlFocus})
            )
        )
    , Shortcut
        "p"
        "Open or close the current step's relationship preview."
        (bind [V.KChar 'p'] toggleRelations)
    , Shortcut
        "/"
        "Search the filtered events. Enter submits and Esc cancels."
        (bind [V.KChar '/'] (setInputMode (SearchInput "")))
    , Shortcut
        "n / N"
        "Jump to the next or previous search match and highlight it."
        (bind [V.KChar 'n'] (repeatSearch 1) ++ bind [V.KChar 'N'] (repeatSearch (-1)))
    , Shortcut
        "f"
        "Choose a timeline filter. All events shows the full trace."
        (bind [V.KChar 'f'] openFilter)
    , Shortcut
        "Enter / Esc"
        "Enter focuses SQL or follows a relation. Esc steps back, closes Relations or clears search highlights."
        (bind [V.KEnter] enterFocused ++ bind [V.KEsc] leavePane)
    , Shortcut
        "Space"
        "Pause live following or resume at the latest change or event."
        (bind [V.KChar ' '] toggleFollow)
    , Shortcut
        "v"
        "Switch between the candidate diff and the full best SQL."
        (bind [V.KChar 'v'] (navigate (\s -> s {diffView = not (diffView s)})))
    , Shortcut
        "s"
        "Show or close the run summary and shrink curve."
        (bind [V.KChar 's'] (setInputMode SummaryView >> vScrollToBeginning (viewportScroll SummaryPane)))
    , Shortcut
        "? / F1"
        "Show or close this help."
        (bind [V.KChar '?', V.KFun 1] (setInputMode HelpView >> vScrollToBeginning (viewportScroll HelpPane)))
    , Shortcut
        "q / Ctrl-c"
        "Exit the visualizer."
        (bind [V.KChar 'q'] halt ++ ctrl 'c' halt)
    ]
    where
        bind keys action = [((key, []), action) | key <- keys]
        ctrl key action = [((V.KChar key, [V.MCtrl]), action)]

setInputMode :: InputMode -> Action
setInputMode mode = modify (\state -> state {inputMode = mode})

navigate :: (ViewState -> ViewState) -> Action
navigate update = do
    modify (\state -> (update state) {relationPreview = Nothing, sqlScroll = (0, 0)})
    vScrollToBeginning (viewportScroll TimelinePane)
    makeVisible SelectedEvent

revealSelection :: Action
revealSelection = do
    makeVisible SelectedRelation
    makeVisible SelectedEvent

previewStatement :: (ViewState -> ViewState) -> Action
previewStatement update = do
    modify (\state -> (update state) {relationScroll = (0, 0)})
    makeVisible SelectedRelation

toggleRelations :: Action
toggleRelations = do
    state <- get
    case relationPreview state of
        Just _ -> put state {relationPreview = Nothing}
        Nothing -> do
            vScrollToBeginning (viewportScroll RelationsPane)
            previewStatement openRelationPreview

enterFocused :: Action
enterFocused = do
    state <- get
    if isJust (relationPreview state)
        then do
            modify followRelation
            makeVisible SelectedRelation
        else when (focus state == TimelineFocus) (put (pausePlayback state) {focus = SqlFocus})

leavePane :: Action
leavePane = do
    state <- get
    case relationPreview state of
        Just _ -> modify backRelation >> makeVisible SelectedRelation
        Nothing -> put state {focus = TimelineFocus, searchHighlighted = False}

focusedViewport :: ViewState -> Panel
focusedViewport state
    | isJust (relationPreview state) = RelationSQL
    | focus state == SqlFocus = SQL
    | otherwise = TimelinePane

moveFocused :: Int -> Action
moveFocused amount = do
    state <- get
    case focusedViewport state of
        RelationSQL -> previewStatement (moveRelation amount)
        TimelinePane -> navigate (moveFrame amount)
        panel -> modify pausePlayback >> scrollPane panel amount 0

panSQL :: Int -> Action
panSQL amount = do
    state <- get
    let panel = focusedViewport state
    when (panel /= TimelinePane) $ do
        modify pausePlayback
        scrollPane panel 0 amount

focusEdge :: Direction -> Action
focusEdge direction = do
    state <- get
    case focusedViewport state of
        TimelinePane -> navigate (moveToEdge (if direction == Up then -1 else 1))
        RelationSQL -> previewStatement (moveRelation (if direction == Up then minBound else maxBound))
        panel -> do
            modify pausePlayback
            rows <- gets (maybe 0 (Seq.length . sourceLines) . paneSource panel)
            scrollPane panel (if direction == Up then negate rows else rows) 0

pageLines :: Panel -> Direction -> Int -> EventM Panel ViewState Int
pageLines panel direction divisor = do
    height <- snd <$> paneSize panel
    let linesPerPage = max 1 (height `div` divisor)
    pure (if direction == Up then negate linesPerPage else linesPerPage)

pageFocused :: Direction -> Int -> Action
pageFocused direction divisor = do
    state <- get
    let panel = focusedViewport state
    amount <- pageLines panel direction divisor
    case panel of
        TimelinePane -> navigate (moveFrame amount)
        _ -> modify pausePlayback >> scrollPane panel amount 0

toggleFollow :: Action
toggleFollow = do
    state <- get
    when (live state && not (ended state)) $
        if following state then modify pausePlayback else navigate followEnd

repeatSearch :: Int -> Action
repeatSearch direction = do
    modify $ \state ->
        if isJust (relationPreview state) && not (T.null (query state))
            then state {relationPreview = Nothing, focus = TimelineFocus}
            else state
    state <- get
    let searched = searchFrames direction state
    if cursor searched == cursor state then put searched else navigate (const searched)

editSearch :: Text -> KeyPress -> Action
editSearch draft = \case
    (V.KEsc, []) -> modify (\state -> state {inputMode = Browse, searchHighlighted = False})
    (V.KEnter, []) -> do
        modify (\state -> state {query = draft, inputMode = Browse, searchHighlighted = False})
        unless (T.null draft) $ do
            modify (\state -> state {relationPreview = Nothing, focus = TimelineFocus})
            repeatSearch 1
    (V.KBS, []) -> setInputMode (SearchInput (T.dropEnd 1 draft))
    (V.KChar 'u', [V.MCtrl]) -> setInputMode (SearchInput "")
    (V.KChar character, [])
        | not (isControl character) -> setInputMode (SearchInput (T.snoc draft character))
    _ -> pure ()

openFilter :: Action
openFilter = do
    state <- get
    setInputMode (FilterMenu (filterMode state))
    makeVisible SelectedFilter

chooseFilter :: Filter -> KeyPress -> Action
chooseFilter choice = \case
    (V.KChar 'j', []) -> adjust 1
    (V.KDown, []) -> adjust 1
    (V.KChar 'k', []) -> adjust (-1)
    (V.KUp, []) -> adjust (-1)
    (V.KEsc, []) -> setInputMode Browse
    (V.KEnter, []) -> do
        setInputMode Browse
        navigate (\state -> applyFilter choice state {focus = TimelineFocus})
    _ -> pure ()
    where
        adjust amount = do
            let index =
                    max (fromEnum (minBound :: Filter)) (min (fromEnum (maxBound :: Filter)) (fromEnum choice + amount))
            setInputMode (FilterMenu (toEnum index))
            makeVisible SelectedFilter

helpKey :: KeyPress -> Action
helpKey = overlayKey HelpPane [V.KChar '?', V.KFun 1]

summaryKey :: KeyPress -> Action
summaryKey = overlayKey SummaryPane [V.KChar 's']

overlayKey :: Panel -> [V.Key] -> KeyPress -> Action
overlayKey pane toggleKeys = \case
    (V.KEsc, []) -> closeOverlay
    (key, []) | key `elem` toggleKeys -> closeOverlay
    (V.KChar 'j', []) -> vScrollBy scroll 1
    (V.KDown, []) -> vScrollBy scroll 1
    (V.KChar 'k', []) -> vScrollBy scroll (-1)
    (V.KUp, []) -> vScrollBy scroll (-1)
    (V.KPageDown, []) -> vScrollPage scroll Down
    (V.KPageUp, []) -> vScrollPage scroll Up
    (V.KChar 'd', [V.MCtrl]) -> pageLines pane Down 2 >>= vScrollBy scroll
    (V.KChar 'u', [V.MCtrl]) -> pageLines pane Up 2 >>= vScrollBy scroll
    _ -> pure ()
    where
        scroll = viewportScroll pane
        closeOverlay = do
            setInputMode Browse
            state <- get
            when (following state) revealSelection

-- | SQL panes draw a window of rows themselves, so their scroll offsets live in 'ViewState'.
windowed :: Panel -> Bool
windowed panel = panel == SQL || panel == RelationSQL

paneSource :: Panel -> ViewState -> Maybe SourceView
paneSource SQL state = Just (sqlSource state)
paneSource RelationSQL state = relationSourceView state
paneSource _ _ = Nothing

paneSize :: Panel -> EventM Panel ViewState (Int, Int)
paneSize panel
    | windowed panel = maybe (1, 1) extentSize <$> lookupExtent panel
    | otherwise = maybe (1, 1) _vpSize <$> lookupViewport panel

-- | Scroll by rows and columns, keeping the last row and widest line reachable.
scrollPane :: Panel -> Int -> Int -> Action
scrollPane panel rows columns
    | windowed panel = do
        (width, height) <- paneSize panel
        modify $ \state -> fromMaybe state $ do
            source <- paneSource panel state
            let (top, left) = if panel == SQL then sqlScroll state else relationScroll state
                lastRow = max 0 (Seq.length (sourceLines source) - height)
                lastColumn = max 0 (sourceWidth source - width)
                adjust limit offset delta = clamp 0 limit (clamp 0 limit offset + delta)
                moved =
                    ( if rows == 0 then top else adjust lastRow top rows
                    , if columns == 0 then left else adjust lastColumn left columns
                    )
            pure $ if panel == SQL then state {sqlScroll = moved} else state {relationScroll = moved}
    | otherwise = do
        vScrollBy (viewportScroll panel) rows
        hScrollBy (viewportScroll panel) columns
