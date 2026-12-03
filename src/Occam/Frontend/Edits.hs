{- | Pure-Haskell intra-statement 'ParserEdit' generation from the frontend AST.

Emits exact-span clause, list, constraint, type, expression, and literal edits,
including ClickHouse @PREWHERE@ / @SETTINGS@ and DuckDB @QUALIFY@ removals.
-}
module Occam.Frontend.Edits (
    statementEdits,
    escapeEdits,
) where

import Data.ByteString (ByteString)
import Occam.Facts (ParserEdit)
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (AnalysisContext (..), makeAnalysisContext)
import Occam.Frontend.Edits.Core (runEditM, runEscapeEditM)
import Occam.Frontend.Edits.Stmt (visitStatement)
import Occam.Frontend.Parser (parseScriptUnits)
import Occam.Frontend.Span (ByteSpan, Located (..))
import Occam.Frontend.Splitter (SplitUnit (..))
import Occam.Parser.Dialect (dialectProfile)
import Occam.Parser.Types (ParseOptions (..), SQLDialect, defaultParseOptions)

{- | Generate intra-statement 'ParserEdit' candidates for one parsed statement.

Returns @[]@ when 'ctxSyntaxEdits' is 'False'. Respects 'ctxChunkEdits' for
coarse-to-fine list-chunk edits.
-}
statementEdits :: AnalysisContext -> AST.Statement -> [ParserEdit]
statementEdits ctx stmt
    | not (ctxSyntaxEdits ctx) = []
    | otherwise = runEditM ctx (visitStatement stmt)

-- | Generate canonicalization edits only when the reducer's ordinary passes stall.
escapeEdits :: SQLDialect -> ByteString -> [(ByteSpan, ParserEdit)]
escapeEdits dialect source = case parseScriptUnits (dialectProfile dialect) source of
    Left _ -> []
    Right units ->
        [ (span', edit)
        | (unit, Right (L _ stmt)) <- units
        , let span' = splitUnitSpan unit
              ctx = makeAnalysisContext options source span' (splitUnitTokens unit) False
        , edit <- runEscapeEditM ctx (visitStatement stmt)
        ]
    where
        options = (defaultParseOptions dialect) {parseSyntaxEdits = True, parseChunkEdits = False}
