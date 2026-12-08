-- | Build a unified line diff against the candidate's recorded source.
module SqlDiff (DiffKind (..), DiffRow (..), DiffHunk (..), unifiedDiff) where

import Data.Algorithm.Diff (PolyDiff (..), getDiff)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (partition)
import Data.Maybe (mapMaybe)
import Occam.Trace (TraceBytes (..), TracePatch, TraceSnapshot (..), applyTracePatch)

data DiffKind = Context | Removed | Inserted deriving (Eq, Show)

data DiffRow = DiffRow
    { diffKind :: !DiffKind
    , oldLineIndex :: !Int
    , newLineIndex :: !Int
    , lineBytes :: !ByteString
    , hasNewline :: !Bool
    }
    deriving (Eq, Show)

data DiffHunk = DiffHunk
    { oldRange :: !(Int, Int)
    , newRange :: !(Int, Int)
    , hunkRows :: ![DiffRow]
    }
    deriving (Eq, Show)

-- | Ranges use zero-based starts and counts, including empty sides of a hunk.
unifiedDiff :: TraceSnapshot -> TracePatch -> Either String [DiffHunk]
unifiedDiff snapshot patch = do
    candidate <- applyTracePatch snapshot patch
    let source = unTraceBytes (snapshotSQL snapshot)
    pure (collectHunks (numberRows (compareLines (sqlLines source) (sqlLines candidate))))

type Line = (ByteString, Bool)

sqlLines :: ByteString -> [Line]
sqlLines bytes
    | BS.null bytes = []
    | otherwise =
        let (line, rest) = BS.break (== 10) bytes
         in if BS.null rest then [(line, False)] else (line, True) : sqlLines (BS.drop 1 rest)

compareLines :: [Line] -> [Line] -> [(DiffKind, Line)]
compareLines (old : before) (new : after)
    | old == new = (Context, old) : compareLines before after
compareLines before after = changes old new ++ map (Context,) suffix
    where
        shared = length (takeWhile (uncurry (==)) (zip (reverse before) (reverse after)))
        (old, suffix) = splitAt (length before - shared) before
        new = take (length after - shared) after
        changes [] inserted = map (Inserted,) inserted
        changes removed [] = map (Removed,) removed
        changes original candidate = removalsFirst (map classify (getDiff original candidate))
        classify = \case
            First line -> (Removed, line)
            Second line -> (Inserted, line)
            Both line _ -> (Context, line)
        removalsFirst [] = []
        removalsFirst ((Context, line) : rest) = (Context, line) : removalsFirst rest
        removalsFirst rows =
            let (edits, rest) = break ((== Context) . fst) rows
                (removed, inserted) = partition ((== Removed) . fst) edits
             in removed ++ inserted ++ removalsFirst rest

numberRows :: [(DiffKind, Line)] -> [DiffRow]
numberRows = go 0 0
    where
        go _ _ [] = []
        go old new ((kind, (line, newline)) : rest) =
            DiffRow kind old new line newline
                : go (old + fromEnum (kind /= Inserted)) (new + fromEnum (kind /= Removed)) rest

collectHunks :: [DiffRow] -> [DiffHunk]
collectHunks rows = mapMaybe makeHunk (uncurry start (span isContext rows))
    where
        context = 3
        isContext = (== Context) . diffKind
        start _ [] = []
        start leading rest = gather (reverse (take context (reverse leading)) ++) rest
        gather prepend rest =
            let (changes, remaining) = break isContext rest
                (gap, next) = span isContext remaining
                through = prepend . (changes ++)
             in case next of
                    _ : _ | length (take (2 * context + 1) gap) <= 2 * context -> gather (through . (gap ++)) next
                    _ -> through (take context gap) : start gap next
        makeHunk [] = Nothing
        makeHunk hunk@(first : _) =
            Just $
                DiffHunk
                    (oldLineIndex first, length (filter ((/= Inserted) . diffKind) hunk))
                    (newLineIndex first, length (filter ((/= Removed) . diffKind) hunk))
                    hunk
