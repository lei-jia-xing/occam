-- | View lineage extraction and FROM-source helpers for query analysis.
module Occam.Frontend.Semantics.Query.Lineage (
    extractViewLineage,
    findSource,
    fromSources,
    sourceFromName,
    tableFactorSource,
    tableWithJoinsSources,
) where

import Control.Monad (
    guard,
 )

import Data.Foldable as Foldable (
    find,
 )

import Data.Maybe (
    fromMaybe,
    isJust,
    isNothing,
    listToMaybe,
    maybeToList,
 )

import Data.Set qualified as Set

import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    canonicalIdentText,
    nameParts,
 )

import Occam.Frontend.Semantics.Expr (collectExprColParts, queryHasColumnsSelector)

import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
 )

import Occam.Frontend.Span (ByteSpan (..), Located (..))

import Occam.Parser.Types (SQLDialect (..))

import Occam.Frontend.Semantics.Query.Columns
import Occam.Frontend.Semantics.Query.Relations
import Occam.Frontend.Semantics.Query.Types

-- | Extract output column lineage and condition columns for @CREATE VIEW ... AS SELECT@.
extractViewLineage ::
    AnalysisContext ->
    AST.Query ->
    Maybe [Core.Ident] ->
    VisitorState ->
    [ByteSpan] ->
    ([Core.ViewColumnLineage], [Core.SourceColumn])
extractViewLineage ctx query mExplicitCols visitor excluded
    -- FILL can synthesize values, and collated sorts or tied limits can
    -- depend on aliases for expressions not read by a view consumer.
    -- ANSI-style ClickHouse pagination also selects rows by these keys.
    -- Do not replace the complete reads with plain output-column lineage.
    | isJust (AST.queryWith query)
        || AST.queryHasOrderFill query
        || AST.queryHasOrderLocale query
        || AST.queryHasLimitWithTies query
        || (ctxDialect ctx == ClickHouse && AST.queryHasFetchOrRowOffset query)
        -- Even an explicit view column list can label just a prefix of a
        -- COLUMNS expansion. Zipping it to syntactic items is not sound.
        || (ctxDialect ctx == DuckDB && queryHasColumnsSelector query)
        || not (null (vsPositionalInputs visitor))
        || not (null (vsMySQLTableAccess visitor))
        || not (null (vsMariaDBSystemTime visitor)) =
        ([], [])
    | AST.QueryBodySelect sc <- locValue (AST.queryBody query)
    , -- DISTINCT uses even unrequested outputs to decide multiplicity.
      -- DISTINCT ON can also use keys absent from the projection.
      AST.selectQuantifier sc `elem` [AST.SelectDefault, AST.SelectAll]
    , Just (AST.FromClause fromRefs) <- AST.selectFrom sc
    , not (null fromRefs)
    , all isPlainFromItem fromRefs
    , isNothing (AST.selectSample sc)
    , -- These row filters are not part of the plain condition extractor.
      isNothing (AST.selectPrewhere sc)
    , isNothing (AST.selectQualify sc)
    , isNothing (AST.queryLimitBy query)
    , not (maybe False (AST.groupByHasModifiers . locValue) (AST.selectGrouping sc))
    , null (compositeValueRows visitor)
    , not (null (AST.selectItems sc))
    , all (isJust . selectItemNonStarExpr ctx . locValue) (AST.selectItems sc) =
        let outputNames = case mExplicitCols of
                Just cols | not (null cols) -> cols
                _ -> fromMaybe [] (selectOutputColumns ctx sc)
            relations = visitorRelations visitor excluded
         in fromMaybe ([], []) do
                (_, firstRel) <- listToMaybe relations
                guard (length outputNames == length (AST.selectItems sc))
                -- SQLite and DuckDB uniquify duplicate names. Even an
                -- apparently unique alias can be claimed by an earlier
                -- generated suffix. Do not key lineage by the written names.
                guard (Set.size (Set.fromList outputNames) == length outputNames)
                let aliases =
                        Set.fromList
                            [ canonicalIdent ctx IdentColumn (locValue (AST.aliasName alias))
                            | L _ item <- AST.selectItems sc
                            , Just (L _ alias) <- [AST.selectItemAlias item]
                            ]
                    resolve = resolvePartList relations (relScope firstRel) aliases
                    lineage = zipWith (itemLineage resolve) outputNames (AST.selectItems sc)
                condParts <- collectCondParts sc
                resolvedLists <- traverse resolve condParts
                let implicitKeys =
                        [ Core.SourceColumn ref key
                        | ordinaryJoinDialect (ctxDialect ctx)
                        , (ref, usage) <- relations
                        , key <- relJoinKeys usage
                        ]
                pure (lineage, dedupPreserve (concat resolvedLists ++ implicitKeys))
    | otherwise = ([], [])
    where
        isPlainFromItem (L _ tr) =
            isPlainTableRef tr
                && not
                    (ctxDialect ctx /= ClickHouse && hasColumnAliases tr)
                && all isPlainJoin (AST.tableRefJoins tr)
        -- Keep predicate-only or representative-row reads even when an
        -- outer query consumes only one output column of the view.
        isPlainJoin (L _ j) =
            not (AST.joinUsesSpecialMatching j) && case AST.joinRightInput j of
                AST.JoinOutputTable tr -> isPlainFromItem tr
                _ -> False

        itemLineage resolve outCol (L _ item) =
            Core.ViewColumnLineage outCol $ do
                parts <- selectItemNonStarExpr ctx item >>= collectExprColParts ctx
                resolved <- traverse resolve parts
                pure (dedupPreserve (concat resolved))

        -- A bare name can bind an output alias rather than a column in
        -- each FROM input. Leave precedence to the engine and retain the
        -- recorded reads instead of attributing it to a guessed column.
        resolvePartList relations colScope aliases parts = case reverse parts of
            colPart : revQual ->
                let qual = map (canonicalIdentText ctx IdentRelation) (reverse revQual)
                    colIdent = canonicalIdent ctx IdentColumn colPart
                    matches =
                        [ Core.SourceColumn ref colIdent
                        | (ref, usage) <- relations
                        , relationQualifierMatches ref usage qual colScope (vsAliases visitor)
                        ]
                    fields
                        | ctxDialect ctx == DuckDB = duckFieldCandidates visitor relations colScope qual
                        | otherwise = []
                 in if (null qual && Set.member colIdent aliases) || null matches
                        then Nothing
                        else Just (matches ++ fields)
            [] -> Nothing

        collectCondParts sc = do
            p1 <- maybe (Just []) (collectExprColParts ctx . locValue) (AST.selectWhere sc)
            p2 <- case AST.selectFrom sc of
                Nothing -> Just []
                Just (AST.FromClause refs) -> concat <$> traverse collectFromJoinParts refs
            let projectionParts =
                    concat
                        <$> traverse (collectExprColParts ctx . locValue . AST.selectItemExpr . locValue) (AST.selectItems sc)
            p3 <- case AST.selectGrouping sc of
                Just (L _ AST.GroupByClause {AST.groupByKeys = AST.GroupByAllProjection}) -> projectionParts
                _ -> concat <$> traverse (collectGroupPart . locValue) (AST.selectGroupBy sc)
            p4 <- maybe (Just []) (collectExprColParts ctx . locValue) (AST.selectHaving sc)
            p5 <- case AST.queryOrderBy query of
                Just (L _ AST.OrderByAll {}) -> projectionParts
                Just (L _ AST.OrderByClickHouseAll {}) ->
                    ([clickHouseAllColumn] :) <$> projectionParts
                _ ->
                    concat
                        <$> traverse (collectKeyParts . locValue) (AST.queryOrderExpressions query)
            -- A scalar subquery can choose the page without contributing
            -- any projected columns. Keep its recorded reads if unbound.
            bounds <- concat <$> traverse (collectExprColParts ctx . locValue) (AST.queryLimitExpressions query)
            pure (p1 ++ p2 ++ p3 ++ p4 ++ p5 ++ bounds)

        collectFromJoinParts (L _ tr) = concat <$> traverse (collectJoinParts . locValue) (AST.tableRefJoins tr)
        collectJoinParts j = do
            -- Do not narrow implicit matching-column reads to view value lineage.
            guard (not (AST.joinNatural j))
            own <- case AST.joinConstraint j of
                Just (AST.JoinOn (L _ e)) -> collectExprColParts ctx e
                Just (AST.JoinUsing cols)
                    -- Use the same scoped binding as the direct query; a
                    -- bare USING name is not a read of unrelated FROM items.
                    | ordinaryScopedJoinKeys (ctxDialect ctx) j -> Just []
                    | otherwise -> Just [[locValue c] | c <- cols]
                Nothing -> Just []
            inner <- case AST.joinTarget j of
                AST.JoinTargetTable tr -> collectFromJoinParts tr
                AST.JoinTargetArray _ -> Nothing
            pure (own ++ inner)

        -- A key with no direct column reads may name an output by
        -- position. It is not necessarily a constant for this dialect.
        collectKeyParts e = do
            parts <- collectExprColParts ctx e
            guard (not (null parts))
            pure parts

        collectGroupPart = \case
            AST.GroupByExpr (L _ e) -> collectKeyParts e
            AST.GroupByDirected (L _ e) _ -> collectKeyParts e
            _ -> Nothing

-- ---------------------------------------------------------------------------
-- DML Target Source Helpers
-- ---------------------------------------------------------------------------

-- | Extract a 'TableSource' from a 'AST.TableRef' when it names a physical table.
tableFactorSource :: AnalysisContext -> AST.TableRef -> Maybe TableSource
tableFactorSource ctx tr = case locValue (AST.tableRefSource tr) of
    AST.TableSourceName (L sp name) -> do
        parts <- nameParts ctx IdentRelation name
        let aliasTxt =
                canonicalIdentText ctx IdentRelation . locValue . AST.aliasName . locValue <$> AST.tableRefAlias tr
        pure
            TableSource
                { tsName = name
                , tsSpan = sp
                , tsAlias = aliasTxt
                , tsParts = map Core.identText parts
                , tsOnly = AST.tableRefOnly tr
                }
    _ -> Nothing

-- | Collect all 'TableSource's across a 'AST.TableRef' and its join chain.
tableWithJoinsSources :: AnalysisContext -> AST.TableRef -> [TableSource]
tableWithJoinsSources ctx tr =
    maybeToList (tableFactorSource ctx tr)
        ++ concatMap joinSource (AST.tableRefJoins tr)
    where
        joinSource (L _ j) = case AST.joinTarget j of
            AST.JoinTargetTable (L _ jtr) -> tableWithJoinsSources ctx jtr
            AST.JoinTargetArray _ -> []

-- | Collect all 'TableSource's in a 'AST.FromClause'.
fromSources :: AnalysisContext -> AST.FromClause -> [TableSource]
fromSources ctx (AST.FromClause refs) = concatMap (tableWithJoinsSources ctx . locValue) refs

-- | Build an unaliased 'TableSource' directly from an 'AST.Name'.
sourceFromName :: AnalysisContext -> ByteSpan -> AST.Name -> Maybe TableSource
sourceFromName ctx sp name = do
    parts <- nameParts ctx IdentRelation name
    pure (TableSource name sp Nothing (map Core.identText parts) False)

-- | Resolve a target name against a list of 'TableSource's (by alias first, then table name).
findSource :: AnalysisContext -> AST.Name -> [TableSource] -> Maybe TableSource
findSource ctx name sources = do
    parts <- map Core.identText <$> nameParts ctx IdentRelation name
    case parts of
        [single] ->
            find (\s -> tsAlias s == Just single) sources
                `orElse` find (\s -> isNothing (tsAlias s) && listToMaybe (reverse (tsParts s)) == Just single) sources
                `orElse` find (\s -> isNothing (tsAlias s) && tsParts s == parts) sources
        _ ->
            find (\s -> isNothing (tsAlias s) && tsParts s == parts) sources
    where
        orElse (Just x) _ = Just x
        orElse Nothing y = y
