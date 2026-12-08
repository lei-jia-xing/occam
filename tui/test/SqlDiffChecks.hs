module SqlDiffChecks (checkSqlDiff) where

import Control.Monad (forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Text.Encoding (encodeUtf8)
import Occam.Core (Span (..))
import Occam.Trace
import SqlDiff
import System.Exit (die)
import Text.Printf (printf)

checkSqlDiff :: IO ()
checkSqlDiff = do
    let source = BS.concat [BSC.pack (printf "L%02d\n" n) | n <- [1 .. 30 :: Int]]
        replaceLine n = edit (4 * (n - 1) + 1) (4 * (n - 1) + 3) "xx"
    single <- checkedDiff source (PatchSpanEdits [replaceLine 7])
    check
        (map oldRange single == [(3, 7)] && map newRange single == [(3, 7)])
        "single edit has three lines of context in both directions"
    check
        ( map diffKind (concatMap hunkRows single)
            == replicate 3 Context ++ [Removed, Inserted] ++ replicate 3 Context
        )
        "a changed line places its removal next to its insertion"
    merged <- checkedDiff source (PatchSpanEdits [replaceLine 7, replaceLine 14])
    check (length merged == 1) "changes sharing surrounding context merge into one hunk"
    let separate = PatchSpanEdits [replaceLine 7, replaceLine 15]
    distant <- checkedDiff source separate
    check (map oldRange distant == [(3, 7), (11, 7)]) "distant changes use separate hunks"
    fallback <- either die pure (applyTracePatch (snapshot source) separate)
    coarse <- checkedDiff source (PatchFullSQL (TraceBytes fallback))
    check
        (map oldRange coarse == map oldRange distant)
        "full replacements retain context between changes"
    shifted <-
        checkedDiff source (PatchFullSQL (TraceBytes (BS.take 8 source <> BS.drop 12 source <> "last\n")))
    check
        (map oldRange shifted == [(0, 6), (27, 3)] && map newRange shifted == [(0, 5), (26, 4)])
        "a full replacement aligns common lines across an inserted or deleted line"

    added <- checkedDiff "" (PatchSpanEdits [edit 0 0 "new\n"])
    check
        (map oldRange added == [(0, 0)] && map newRange added == [(0, 1)])
        "inserting into empty SQL has a zero-length source range"
    deleted <- checkedDiff "old\n" (PatchSpanEdits [edit 0 4 ""])
    check
        (map oldRange deleted == [(0, 1)] && map newRange deleted == [(0, 0)])
        "deleting all SQL has a zero-length candidate range"
    newline <- checkedDiff "last" (PatchSpanEdits [edit 4 4 "\n"])
    check
        (map hasNewline (concatMap hunkRows newline) == [False, True])
        "a final newline is tracked separately for each side"

    unicode <- checkedDiff (encodeUtf8 "é\n") (PatchSpanEdits [edit 0 2 (encodeUtf8 "ê")])
    check
        (map lineBytes (concatMap hunkRows unicode) == map encodeUtf8 ["é", "ê"])
        "changed lines retain their original UTF-8 bytes"

    -- Exercise boundaries inside a line, across newlines, and at either end.
    forM_ ["", "abc", "ab\ncd", "\nabc\n\n", "ab\r\ncd\r\n"] $ \input ->
        forM_ [(start, end) | start <- [0 .. BS.length input], end <- [start .. BS.length input]] $ \(start, end) ->
            forM_ ["", "x", "\n", "x\n", "\nx"] $ \replacement -> do
                _ <- checkedDiff input (PatchSpanEdits [edit start end replacement])
                pure ()

edit :: Int -> Int -> ByteString -> TraceEdit
edit start end bytes = TraceEdit (Span start end) (TraceBytes bytes)

snapshot :: ByteString -> TraceSnapshot
snapshot source = TraceSnapshot 0 (TraceBytes source) [] [] [] Nothing False

checkedDiff :: ByteString -> TracePatch -> IO [DiffHunk]
checkedDiff source patch = do
    candidate <- either die pure (applyTracePatch (snapshot source) patch)
    hunks <- either die pure (unifiedDiff (snapshot source) patch)
    let old = sqlLines source
        new = sqlLines candidate
    forM_ hunks $ \hunk -> do
        let (oldStart, oldCount) = oldRange hunk
            (newStart, newCount) = newRange hunk
        check
            (take oldCount (drop oldStart old) == sideRows Inserted hunk)
            ("source line ranges for " ++ show patch)
        check
            (take newCount (drop newStart new) == sideRows Removed hunk)
            ("candidate line ranges for " ++ show patch)
    check (applyHunks 0 old hunks == new) ("applying hunks for " ++ show patch)
    pure hunks

sqlLines :: ByteString -> [ByteString]
sqlLines bytes
    | BS.null bytes = []
    | otherwise =
        let (line, rest) = BS.break (== 10) bytes
         in if BS.null rest then [line] else BS.snoc line 10 : sqlLines (BS.tail rest)

sideRows :: DiffKind -> DiffHunk -> [ByteString]
sideRows excluded hunk =
    [ let bytes = lineBytes row
       in if hasNewline row then BS.snoc bytes 10 else bytes
    | row <- hunkRows hunk
    , diffKind row /= excluded
    ]

applyHunks :: Int -> [ByteString] -> [DiffHunk] -> [ByteString]
applyHunks _ remaining [] = remaining
applyHunks offset remaining (hunk : rest) =
    let (start, count) = oldRange hunk
        (context, replaced) = splitAt (start - offset) remaining
     in context ++ sideRows Removed hunk ++ applyHunks (start + count) (drop count replaced) rest

check :: Bool -> String -> IO ()
check condition description = unless condition (die ("Unified diff: " ++ description))
