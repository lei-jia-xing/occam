-- | Closed DuckDB source shapes for operators which consume slots by name.
module Occam.Frontend.Parser.Query.Output (
    closedMergeOutput,
    closedUnpivotOutput,
    closedTransformOutput,
) where

import Control.Monad (guard)
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Context (unquoteNamePart)
import Occam.Frontend.Span (Located (..))
import Occam.Parser.Dialect (CaseFolding (FoldAsciiLower), applyCaseFolding)

closedMergeOutput :: TableRef -> Maybe [Located NamePart]
closedMergeOutput source = do
    guard (null (tableRefJoins source) && isNothing (tableRefOrdinality source))
    TableSourceSubquery (L _ q) <- pure (locValue (tableRefSource source))
    QueryBodySelect core <- pure (locValue (queryBody q))
    names <- traverse (scalarName . locValue) (selectItems core)
    namedOutput names (tableRefAlias source)

scalarName :: SelectItem -> Maybe (Located NamePart)
scalarName item = do
    guard (knownScalarOutput (locValue (selectItemExpr item)))
    writtenOutputName item

-- Reject rather than guess DuckDB's rename of colliding output names.
namedOutput :: [Located NamePart] -> Maybe (Located Alias) -> Maybe [Located NamePart]
namedOutput names alias = do
    let aliases = maybe [] (aliasColumns . locValue) alias
        result = aliases ++ drop (length aliases) names
    guard (length aliases <= length names && distinct result)
    pure result

distinct :: [Located NamePart] -> Bool
distinct names = Set.size (Set.fromList (map key names)) == length names

key :: Located NamePart -> Text
key = applyCaseFolding FoldAsciiLower . unquoteNamePart . locValue

closedUnpivotOutput ::
    Located TableSource ->
    Maybe (Located Alias) ->
    [Located NamePart] ->
    Located NamePart ->
    Located NamePart ->
    Maybe (Located Alias) ->
    Maybe [Located NamePart]
closedUnpivotOutput src inputAlias selections label value outputAlias = do
    output <- closedTransformOutput src inputAlias selections [label, value] outputAlias
    -- DuckDB also applies a partial output alias inside its UNPIVOT rewrite:
    -- (id,k,v) AS u(i) yields (i,k,i_1), not (i,k,v).
    let aliases = maybe [] (aliasColumns . locValue) outputAlias
    guard (null aliases || length aliases == length output)
    pure output

closedTransformOutput ::
    Located TableSource ->
    Maybe (Located Alias) ->
    [Located NamePart] ->
    [Located NamePart] ->
    Maybe (Located Alias) ->
    Maybe [Located NamePart]
closedTransformOutput src inputAlias selections generated outputAlias = do
    let values rows = do
            -- The written aliases must cover the entire width: do not invent
            -- col0/... for an anonymous VALUES source or expanding expressions.
            first : rest <- pure rows
            let cols = maybe [] (aliasColumns . locValue) inputAlias
            guard (not (null first) && length first == length cols && all ((== length first) . length) rest)
            guard (all (all (knownScalarOutput . locValue)) rows && distinct cols)
            pure cols
    input <- case locValue src of
        TableSourceValues rows -> values rows
        TableSourceSubquery (L _ q) -> case locValue (queryBody q) of
            QueryBodySelect core -> traverse (scalarName . locValue) (selectItems core) >>= flip namedOutput inputAlias
            QueryBodyValues rows -> values rows
            _ -> Nothing
        _ -> Nothing
    let consumed = Set.fromList (map key selections)
    guard (not (null selections) && consumed `Set.isSubsetOf` Set.fromList (map key input))
    let names = filter (not . (`Set.member` consumed) . key) input ++ generated
    guard (distinct names)
    namedOutput names outputAlias
