{- | Pure-Haskell intra-statement 'ParserEdit' generation from the frontend AST.

Emits exact-span clause, list, constraint, type, expression, and literal edits,
including ClickHouse @PREWHERE@ / @SETTINGS@ and DuckDB @QUALIFY@ removals.
-}
module Occam.Frontend.Edits (
    statementEditPlan,
    StatementEditPlan (..),
) where

import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (AnalysisContext)
import Occam.Frontend.Edits.Core (StatementEditPlan (..), runEditM)
import Occam.Frontend.Edits.Stmt (visitStatement)

{- | Generate intra-statement edits and record whether a positional join was
visited. With syntax edits off the traversal only reports the marker.
-}
statementEditPlan :: AnalysisContext -> AST.Statement -> StatementEditPlan
statementEditPlan ctx stmt = runEditM ctx (visitStatement stmt)
