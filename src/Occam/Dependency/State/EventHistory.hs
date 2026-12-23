{- | Per-session candidate plans. Each event depends on the preceding
event, so an observer does not need a direct edge to every replacement.
-}
module Occam.Dependency.State.EventHistory (
    EventHistory,
    recordEvent,
    eventInputs,
    eventBodies,
) where

import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Types (StatementId)

data EventHistory a = EventHistory
    { eventSource :: !StatementId
    , eventBodies :: ![a]
    }
    deriving (Eq, Show)

-- Identical plans at different source locations share one expansion. An
-- unsuccessful PREPARE can leave any earlier candidate live. DEALLOCATE
-- clears the session handle even if a transaction is subsequently rolled back.
recordEvent :: (Eq a) => StatementId -> Maybe a -> Maybe (EventHistory a) -> EventHistory a
recordEvent sid plan old = EventHistory sid $ case plan of
    Nothing -> []
    Just body | body `elem` previous -> previous
    Just body -> body : previous
    where
        previous = maybe [] eventBodies old

eventInputs :: EventHistory a -> Set StatementId
eventInputs = Set.singleton . eventSource
