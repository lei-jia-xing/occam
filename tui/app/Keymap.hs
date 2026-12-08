-- | Keyboard navigation and input for the trace visualizer.
module Keymap (Panel (..), handleEvent, shortcutHelp) where

import Brick
import Control.Monad (unless, when)
import Data.Char (isControl)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Vty qualified as V
import ViewState

data Panel
    = SQL
    | InspectorPane
    | HelpPane
    | FilterPane
    | SelectedStatement
    | SelectedEvent
    | SelectedFilter
    deriving (Eq, Ord, Show)

type KeyPress = (V.Key, [V.Modifier])
type Action = EventM Panel ViewState ()

data Shortcut = Shortcut !Text !Text ![(KeyPress, Action)]

shortcutHelp :: [(Text, Text)]
shortcutHelp = [(keys, description) | Shortcut keys description _ <- shortcuts]

handleEvent :: BrickEvent Panel Update -> EventM Panel ViewState ()
handleEvent (AppEvent update) = do
    previous <- get
    let state = appendUpdate update previous
    put state
    when (following state && cursor state /= cursor previous) revealSelection
handleEvent (VtyEvent (V.EvKey key modifiers)) = do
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
handleEvent (VtyEvent (V.EvResize _ _)) = do
    revealSelection
    makeVisible SelectedFilter
handleEvent _ = pure ()

keymap :: [(KeyPress, Action)]
keymap = concat [bindings | Shortcut _ _ bindings <- shortcuts]

shortcuts :: [Shortcut]
shortcuts =
    [ Shortcut
        "j / k, ↓ / ↑"
        "Select events or scroll the preview. With Deps open, moving in SQL selects statements."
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
        "Go to the first or last item in the focused pane. In Timeline, hold that event in place."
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
        "Switch focus between SQL and the inspector."
        ( bind
            [V.KChar '\t', V.KBackTab]
            (modify (\s -> s {focus = if focus s == SqlFocus then InspectorFocus else SqlFocus}))
        )
    , Shortcut
        "1 / 2"
        "Focus Timeline or Deps."
        ( bind [V.KChar '1'] (selectInspector Timeline)
            ++ bind [V.KChar '2'] (selectInspector Dependencies)
        )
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
        "Focus SQL from Timeline or return to the sidebar. Esc clears search highlights. Enter in Deps toggles details."
        (bind [V.KEnter] enterFocused ++ bind [V.KEsc] leaveSql)
    , Shortcut
        "Space"
        "Pause live following or resume at the latest change or event."
        (bind [V.KChar ' '] toggleFollow)
    , Shortcut
        "v"
        "Switch between the candidate diff and the full best SQL."
        (bind [V.KChar 'v'] (navigate (\s -> s {diffView = not (diffView s), statementCursor = 0})))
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
    modify update
    hScrollToBeginning (viewportScroll SQL)
    vScrollToBeginning (viewportScroll SQL)
    vScrollToBeginning (viewportScroll InspectorPane)
    revealSelection

revealSelection :: Action
revealSelection = do
    makeVisible SelectedStatement
    makeVisible SelectedEvent

selectStatement :: Int -> Action
selectStatement direction = do
    modify (moveStatement direction)
    vScrollToBeginning (viewportScroll InspectorPane)
    makeVisible SelectedStatement

selectInspector :: Inspector -> Action
selectInspector tab = do
    modify (\state -> state {inspector = tab, inspectorDetails = False, focus = InspectorFocus})
    vScrollToBeginning (viewportScroll InspectorPane)
    if tab == Timeline then makeVisible SelectedEvent else makeVisible SelectedStatement

enterFocused :: Action
enterFocused = do
    state <- get
    when (focus state == InspectorFocus) $
        case inspector state of
            Timeline -> put (pausePlayback state) {focus = SqlFocus}
            Dependencies -> do
                put state {inspectorDetails = not (inspectorDetails state)}
                vScrollToBeginning (viewportScroll InspectorPane)

leaveSql :: Action
leaveSql = do
    modify (\state -> state {focus = InspectorFocus, searchHighlighted = False})
    makeVisible SelectedEvent

focusedViewport :: ViewState -> Panel
focusedViewport state = if focus state == SqlFocus then SQL else InspectorPane

moveFocused :: Int -> Action
moveFocused amount = do
    state <- get
    case (focus state, inspector state) of
        (SqlFocus, Dependencies) -> selectStatement amount
        (InspectorFocus, Timeline) -> navigate (moveFrame amount)
        _ -> modify pausePlayback >> vScrollBy (viewportScroll (focusedViewport state)) amount

panSQL :: Int -> Action
panSQL amount = do
    state <- get
    when (focus state == SqlFocus) $ do
        modify pausePlayback
        hScrollBy (viewportScroll SQL) amount

focusEdge :: Direction -> Action
focusEdge direction = do
    state <- get
    case (focus state, inspector state) of
        (InspectorFocus, Timeline) -> navigate (moveToEdge (if direction == Up then -1 else 1))
        _ -> do
            modify pausePlayback
            let scroll = viewportScroll (focusedViewport state)
            if direction == Up then vScrollToBeginning scroll else vScrollToEnd scroll

pageLines :: Panel -> Direction -> Int -> EventM Panel ViewState Int
pageLines panel direction divisor = do
    height <- maybe 1 (snd . _vpSize) <$> lookupViewport panel
    let linesPerPage = max 1 (height `div` divisor)
    pure (if direction == Up then negate linesPerPage else linesPerPage)

pageFocused :: Direction -> Int -> Action
pageFocused direction divisor = do
    state <- get
    let panel = focusedViewport state
    amount <- pageLines panel direction divisor
    case (focus state, inspector state) of
        (InspectorFocus, Timeline) -> navigate (moveFrame amount)
        _ -> modify pausePlayback >> vScrollBy (viewportScroll panel) amount

toggleFollow :: Action
toggleFollow = do
    state <- get
    when (live state && not (ended state)) $
        if following state then modify pausePlayback else navigate followEnd

repeatSearch :: Int -> Action
repeatSearch direction = do
    state <- get
    let searched = searchFrames direction state
    if cursor searched == cursor state then put searched else navigate (const searched)

editSearch :: Text -> KeyPress -> Action
editSearch draft = \case
    (V.KEsc, []) -> modify (\state -> state {inputMode = Browse, searchHighlighted = False})
    (V.KEnter, []) -> do
        modify (\state -> state {query = draft, inputMode = Browse, searchHighlighted = False})
        unless (T.null draft) $ do
            selectInspector Timeline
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
        selectInspector Timeline
        navigate (applyFilter choice)
    _ -> pure ()
    where
        adjust amount = do
            let index =
                    max (fromEnum (minBound :: Filter)) (min (fromEnum (maxBound :: Filter)) (fromEnum choice + amount))
            setInputMode (FilterMenu (toEnum index))
            makeVisible SelectedFilter

helpKey :: KeyPress -> Action
helpKey = \case
    (V.KEsc, []) -> closeHelp
    (V.KChar '?', []) -> closeHelp
    (V.KFun 1, []) -> closeHelp
    (V.KChar 'j', []) -> vScrollBy scroll 1
    (V.KDown, []) -> vScrollBy scroll 1
    (V.KChar 'k', []) -> vScrollBy scroll (-1)
    (V.KUp, []) -> vScrollBy scroll (-1)
    (V.KPageDown, []) -> vScrollPage scroll Down
    (V.KPageUp, []) -> vScrollPage scroll Up
    (V.KChar 'd', [V.MCtrl]) -> pageLines HelpPane Down 2 >>= vScrollBy scroll
    (V.KChar 'u', [V.MCtrl]) -> pageLines HelpPane Up 2 >>= vScrollBy scroll
    _ -> pure ()
    where
        scroll = viewportScroll HelpPane
        closeHelp = do
            setInputMode Browse
            state <- get
            when (following state) revealSelection
