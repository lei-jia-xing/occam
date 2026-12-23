{- | DuckDB storage may be reopened under a different alias and spelling.
Track possible earlier inputs, not paths, physical identities or live owners.
-}
module Occam.Dependency.State.DuckStoredHistory (
    DuckStoredHistory,
    advanceDuckStoredHistory,
) where

import Data.Maybe (catMaybes, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Schema (Ident)
import Occam.Core.Semantics (DuckAttachmentEvent (..))
import Occam.Core.Types (StatementId)

-- The implicit-name producer is kept separately: deriving a default name
-- from an OS path would make the graph depend on the scanner's filesystem.
data DuckStoredHistory
    = DuckStoredHistory !(Set Ident) !(Maybe StatementId) !StatementId !(Set StatementId)

-- A file-capable mount takes the previous checkpoint and affected child,
-- alias and transaction events since it. Each pending event is consumed
-- once. A failed attach/detach may leave the previous owner live.
advanceDuckStoredHistory ::
    StatementId ->
    [(DuckAttachmentEvent, Maybe Ident)] ->
    [Ident] ->
    Bool ->
    Maybe DuckStoredHistory ->
    (Maybe DuckStoredHistory, Set StatementId)
advanceDuckStoredHistory sid events touched tx history =
    case [alias | (PossibleStoredMount, alias) <- events] of
        new@(_ : _) ->
            let (aliases, implicit, deps) = case history of
                    Nothing -> (Set.empty, Nothing, Set.empty)
                    Just (DuckStoredHistory prior unknown checkpoint pending) -> (prior, unknown, Set.insert checkpoint pending)
                nextImplicit = if Nothing `elem` new then Just sid else implicit
             in ( Just
                    (DuckStoredHistory (Set.union (Set.fromList (catMaybes new)) aliases) nextImplicit sid Set.empty)
                , deps
                )
        [] -> case history of
            Just (DuckStoredHistory aliases implicit checkpoint pending) ->
                let targets = mapMaybe snd events ++ touched
                    -- ROLLBACK can remove an unnamed attachment; subsequent
                    -- qualified observations must see that closing boundary.
                    unknownDeps = Set.fromList [mount | tx || not (null targets), Just mount <- [implicit]]
                    nextImplicit = if tx then sid <$ implicit else implicit
                    changed = tx || not (Set.null unknownDeps) || any (`Set.member` aliases) targets
                 in if changed
                        then
                            (Just (DuckStoredHistory aliases nextImplicit checkpoint (Set.insert sid pending)), unknownDeps)
                        else (history, Set.empty)
            Nothing -> (Nothing, Set.empty)
