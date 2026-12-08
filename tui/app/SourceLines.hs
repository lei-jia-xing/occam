-- | Pre-split SQL pane content so the view can draw one screenful at a time.
module SourceLines (
    LineKind (..),
    SourceLine (..),
    SourceView (..),
    sourceView,
    plainLine,
    codeLines,
    diffLines,
    sliceColumns,
    safeText,
) where

import Brick (textWidth)
import Data.ByteString (ByteString)
import Data.Char (isControl)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Graphics.Vty (safeWcwidth)
import SqlDiff (DiffHunk (..), DiffKind (..), DiffRow (..))

data LineKind = PlainLine | NoteLine | HunkLine | RemovedLine | InsertedLine | ErrorLine
    deriving (Eq, Show)

-- | One row: a fixed gutter, text that pans horizontally, and trailing badges.
data SourceLine = SourceLine
    { lineGutter :: !Text
    , lineKind :: !LineKind
    , lineText :: !Text
    , lineTextWidth :: Int
    , lineBadges :: !Text
    }
    deriving (Eq, Show)

{- | Fields stay lazy: a cached view splits and measures its source at most
once, and only when it is drawn or scrolled.
-}
data SourceView = SourceView
    { sourceLines :: Seq SourceLine
    , sourceWidth :: Int
    -- ^ Widest row in terminal columns, including gutter and badges.
    }

sourceView :: [SourceLine] -> SourceView
sourceView rows = SourceView indexed (foldl' (\width line -> max width (lineWidth line)) 0 indexed)
    where
        indexed = Seq.fromList rows
        lineWidth line =
            textWidth (lineGutter line)
                + lineTextWidth line
                + textWidth (lineBadges line)

plainLine :: LineKind -> Text -> SourceLine
plainLine kind content = sourceLine "" kind content ""

sourceLine :: Text -> LineKind -> Text -> Text -> SourceLine
sourceLine gutter kind content = SourceLine gutter kind content (textWidth content)

-- | Number SQL lines from @firstLine@ (zero-based) and attach badges by line index.
codeLines :: Int -> IntMap [Text] -> ByteString -> [SourceLine]
codeLines firstLine badges source =
    [ sourceLine
        (" " <> T.justifyRight digits ' ' (T.pack (show (index + 1))) <> "  ")
        PlainLine
        (safeText line)
        (maybe "" (("  " <>) . T.unwords) (IntMap.lookup index badges))
    | (index, line) <- zip [firstLine ..] sourceRows
    ]
    where
        sourceRows = T.splitOn "\n" (decodeUtf8With lenientDecode source)
        digits = max 3 (length (show (firstLine + length sourceRows)))

diffLines :: [DiffHunk] -> [SourceLine]
diffLines [] = [plainLine PlainLine "No SQL changes"]
diffLines hunks = concatMap hunkLines hunks
    where
        width =
            maximum
                ( 3
                    : [ length (show (first + count))
                      | hunk <- hunks
                      , (first, count) <- [oldRange hunk, newRange hunk]
                      ]
                )
        hunkLines hunk =
            plainLine
                HunkLine
                ("@@ -" <> rangeLabel (oldRange hunk) <> " +" <> rangeLabel (newRange hunk) <> " @@")
                : concatMap rowLines (hunkRows hunk)
        rangeLabel (first, count)
            | count == 0 = showText first <> ",0"
            | count == 1 = showText (first + 1)
            | otherwise = showText (first + 1) <> "," <> showText count
        rowLines row =
            let kind = diffKind row
                lineNumber = if kind == Removed then oldLineIndex row else newLineIndex row
                gutter = " " <> T.justifyRight width ' ' (showText (lineNumber + 1)) <> " "
                (sign, style) = case kind of
                    Context -> ("  ", PlainLine)
                    Removed -> ("- ", RemovedLine)
                    Inserted -> ("+ ", InsertedLine)
                line = sourceLine gutter style (sign <> safeText (decodeUtf8With lenientDecode (lineBytes row))) ""
             in if hasNewline row
                    then [line]
                    else [line, sourceLine (T.replicate (width + 4) " ") NoteLine "\\ No newline at end of file" ""]
        showText :: Int -> Text
        showText = T.pack . show

-- | Clip to a window of terminal columns before passing text to Vty.
sliceColumns :: Int -> Int -> Text -> Text
sliceColumns left width content
    | width <= 0 = T.empty
    | otherwise = T.replicate padding " " <> T.take (fit (width - padding) 0 rest) rest
    where
        (gap, rest) = if left <= 0 then (0, content) else skip left content
        padding = min width gap
        skip remaining text
            | remaining <= 0 = (negate remaining, T.dropWhile ((== 0) . safeWcwidth) text)
            | otherwise = case T.uncons text of
                Nothing -> (0, T.empty)
                Just (character, more) -> skip (remaining - safeWcwidth character) more
        fit !remaining !count text = case T.uncons text of
            Just (character, more)
                | let columns = safeWcwidth character
                , columns <= remaining ->
                    fit (remaining - columns) (count + 1) more
            _ -> count

safeText :: Text -> Text
safeText = T.concatMap $ \c -> case c of
    '\t' -> "    "
    '\n' -> "\n"
    _
        | isControl c -> "�"
        | otherwise -> T.singleton c
