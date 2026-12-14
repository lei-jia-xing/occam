-- | Output-column and read-mode classification for query analysis.
module Occam.Frontend.Semantics.Query.Columns (
    classifyQueryReadMode,
    clickHouseAllColumn,
    isMySqlUserVarSelectInto,
    isPlainTableRef,
    queryBodyOutputColumns,
    queryHasPositiveLimit,
    queryOutputColumns,
    queryOutputTypeRefs,
    selectIntoDefinition,
    selectItemNonStarExpr,
    selectOutputColumns,
    updateVisitorReads,
) where

import Control.Monad (
    guard,
 )

import Data.Maybe (
    fromMaybe,
    isJust,
    isNothing,
    listToMaybe,
    mapMaybe,
 )

import Data.Set qualified as Set

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    definitionName,
 )

import Occam.Frontend.Semantics.Expr (isExpandingProjection)
import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
    isNonNullScalarLiteral,
    isUnconditionalCountExpr,
    typeNameCoreRefs,
 )

import Occam.Frontend.Semantics.Query.Relations
import Occam.Frontend.Semantics.Query.Types
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (DialectProfile (..), SemanticsProfile (..))
import Occam.Parser.Types (SQLDialect (..))
import Text.Read (readMaybe)

-- | Convert visited physical relations into 'Core.ReadFact's for @UPDATE@ (skipping unreferenced unconditional targets).
updateVisitorReads ::
    VisitorState -> [ByteSpan] -> [ByteSpan] -> Bool -> Core.ReadMode -> [Core.ReadFact]
updateVisitorReads st excluded targetSpans isAll mode =
    mapMaybe build (visitorRelations st excluded)
    where
        wholeRows = visitorWholeRows st
        columns = visitorColumnReads st
        readModeFor = inputReadMode st mode
        build (ref, usage) =
            let readMode = readModeFor usage
                isWholeRow = readsWholeHistory readMode || relationWholeRow ref usage wholeRows (vsAliases st)
                cols = if isWholeRow then [] else relationColumns ref usage columns wholeRows (vsAliases st)
             in if isAll && relSpan usage `elem` targetSpans && null cols && not isWholeRow
                    then Nothing
                    else Just (Core.ReadFact ref readMode cols (relOnly usage))

-- ---------------------------------------------------------------------------
-- Query Output Columns, Read Modes, and SELECT INTO
-- ---------------------------------------------------------------------------

-- | Closed-world output columns of a single @SELECT@ projection, or 'Nothing' on wildcards/expressions without alias.
selectOutputColumns :: AnalysisContext -> AST.SelectCore -> Maybe [Core.Ident]
selectOutputColumns ctx sc = do
    cols <- traverse itemIdent items
    -- DuckDB may uniquify repeated names in a catalog definition.
    guard (not (any hasPrefix items) || Set.size (Set.fromList cols) == length cols)
    pure cols
    where
        items = AST.selectItems sc
        hasPrefix = maybe False (isJust . AST.aliasPrefixColon . locValue) . AST.selectItemAlias . locValue
        itemIdent (L _ si) = case AST.selectItemAlias si of
            Just (L _ al)
                | ctxDialect ctx == DuckDB
                , isExpandingProjection DuckDB (locValue (AST.selectItemExpr si)) ->
                    Nothing
                | isJust (AST.aliasPrefixColon al), not (knownScalar (locValue (AST.selectItemExpr si))) -> Nothing
                | otherwise -> Just (canonicalIdent ctx IdentColumn (locValue (AST.aliasName al)))
            Nothing -> case locValue (AST.selectItemExpr si) of
                AST.ExprColumn (L _ (AST.Name parts)) ->
                    canonicalIdent ctx IdentColumn . locValue <$> listToMaybe (reverse parts)
                _ -> Nothing

        -- COLUMNS, UNNEST, and expressions containing them can produce more
        -- than one output, even though the prefix spells only one name.
        knownScalar = \case
            AST.ExprColumn _ -> True
            AST.ExprLiteral _ -> True
            AST.ExprNull -> True
            AST.ExprBoolean _ -> True
            AST.ExprParam _ _ -> True
            AST.ExprTypedQueryParam {} -> True
            AST.ExprUnary _ e -> knownScalar (locValue e)
            AST.ExprBinary _ a b -> knownScalar (locValue a) && knownScalar (locValue b)
            AST.ExprCast _ e _ -> knownScalar (locValue e)
            AST.ExprParen e -> knownScalar (locValue e)
            _ -> False

-- | Closed-world output columns of a 'AST.QueryBody'.
queryBodyOutputColumns :: AnalysisContext -> AST.QueryBody -> Maybe [Core.Ident]
queryBodyOutputColumns ctx = \case
    AST.QueryBodySelect sc -> selectOutputColumns ctx sc
    AST.QueryBodyParen (L _ q) -> queryOutputColumns ctx q
    AST.QueryBodySet AST.SetUnionByName _ (L _ left) (L _ right) ->
        dedupPreserve <$> ((++) <$> queryBodyOutputColumns ctx left <*> queryBodyOutputColumns ctx right)
    AST.QueryBodySet _ _ (L _ left) (L _ right) -> do
        cols <- queryBodyOutputColumns ctx left
        case queryBodyOutputColumns ctx right of
            Just rCols | length rCols /= length cols -> Nothing
            _ -> Just cols
    _ -> Nothing

-- | Closed-world output columns of a 'AST.Query'.
queryOutputColumns :: AnalysisContext -> AST.Query -> Maybe [Core.Ident]
queryOutputColumns ctx = queryBodyOutputColumns ctx . locValue . AST.queryBody

{- | An outer cast can determine a stored PostgreSQL output type. A cast
inside an expression is a query-time read only, and a set operation can
choose a different common type. Do not infer either as a stored type.
-}
queryOutputTypeRefs :: AnalysisContext -> AST.Query -> [Core.Name]
queryOutputTypeRefs ctx = body . locValue . AST.queryBody
    where
        body (AST.QueryBodySelect sc) = selectOutputTypeRefs ctx sc
        body (AST.QueryBodyParen (L _ q)) = queryOutputTypeRefs ctx q
        body _ = []

selectOutputTypeRefs :: AnalysisContext -> AST.SelectCore -> [Core.Name]
selectOutputTypeRefs ctx sc
    | ctxDialect ctx == PostgreSQL =
        dedupPreserve
            [nm | L _ si <- AST.selectItems sc, nm <- outputCast (locValue (AST.selectItemExpr si))]
    | otherwise = []
    where
        outputCast (AST.ExprParen (L _ expr)) = outputCast expr
        outputCast (AST.ExprCast _ _ (L _ ty)) = typeNameCoreRefs ctx ty
        outputCast _ = []

isPlainTableRef :: AST.TableRef -> Bool
isPlainTableRef tr =
    isNothing (AST.tableRefSample tr)
        && not (AST.tableRefFinal tr)
        && isNothing (AST.tableRefSystemTime tr)
        && not (AST.tableRefHasMySQLModifiers tr)
        && case locValue (AST.tableRefSource tr) of
            AST.TableSourceName _ -> True
            _ -> False

selectItemNonStarExpr :: AnalysisContext -> AST.SelectItem -> Maybe AST.Expr
selectItemNonStarExpr ctx si = do
    let e = locValue (AST.selectItemExpr si)
    guard (not (isExpandingProjection (ctxDialect ctx) e))
    pure e

-- | Classify query inputs, excluding a view definition's target if present.
classifyQueryReadMode :: AnalysisContext -> AST.Query -> VisitorState -> [ByteSpan] -> Core.ReadMode
classifyQueryReadMode ctx query st excluded
    | isJust (AST.queryWith query)
        || isJust (AST.queryOrderBy query)
        || isJust (AST.queryLimitBy query)
        || isJust (AST.queryFetch query)
        || not (null (AST.queryFor query))
        || isJust (AST.querySettings query)
        || isJust (AST.queryFormat query)
        || vsUnmodeledTableSource st
        || not (null (vsUnmodeledRelationSpans st))
        || not (null (vsMySQLTableAccess st))
        || not (null (vsMariaDBSystemTime st))
        || length (filter ((`notElem` excluded) . relSpan) (vsRelations st)) /= 1 =
        Core.ReadData
    | AST.QueryBodySelect sc <- locValue (AST.queryBody query) =
        if isNothing (AST.queryLimit query)
            && isNothing (AST.queryOffset query)
            && isUnconditionalRowCountSelect sc
            then Core.ReadRowCount
            else
                if isPureExistenceSelectWithLimit sc || isPureExistenceExistsQuery sc
                    then Core.ReadRowExistence
                    else Core.ReadData
    | otherwise = Core.ReadData
    where
        isPlainSingleFrom sc = case AST.selectFrom sc of
            Just (AST.FromClause [L _ tr]) -> null (AST.tableRefJoins tr) && isPlainTableRef tr
            _ -> False

        isBasePlainSelect sc =
            isNothing (AST.selectInto sc)
                && isNothing (AST.selectWhere sc)
                && isNothing (AST.selectHaving sc)
                && isNothing (AST.selectQualify sc)
                && isNothing (AST.selectSample sc)
                && AST.selectQuantifier sc == AST.SelectDefault
                && isNothing (AST.selectPrewhere sc)
                && null (AST.selectWindows sc)
                && isNothing (AST.selectGrouping sc)

        -- A syntactic literal can still have a column binding (e.g.
        -- SQLite TRUE). Never discard a read recorded by the visitor.
        plainRowProjection sc =
            null (vsColumns st)
                && isBasePlainSelect sc
                && isPlainSingleFrom sc
                && not (null (AST.selectItems sc))

        isUnconditionalRowCountSelect sc =
            plainRowProjection sc && checkItems False (AST.selectItems sc)
            where
                checkItems hasCount [] = hasCount
                checkItems hasCount (L _ item : rest) = case selectItemNonStarExpr ctx item of
                    Nothing -> False
                    Just expr
                        | isUnconditionalCountExpr ctx expr (ctxPureTableEnabled ctx) -> checkItems True rest
                        | isNonNullScalarLiteral expr -> checkItems hasCount rest
                        | otherwise -> False

        isPureExistenceSelectWithLimit sc =
            queryHasPositiveLimit query
                && plainRowProjection sc
                && all (maybe False isNonNullScalarLiteral . selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)

        isPureExistenceExistsQuery sc =
            isNothing (AST.queryLimit query)
                && isNothing (AST.queryOffset query)
                && isNothing (AST.selectFrom sc)
                && isBasePlainSelect sc
                && case AST.selectItems sc of
                    [L _ item]
                        | Just (AST.ExprExists (L _ subq)) <- selectItemNonStarExpr ctx item
                        , isNothing (AST.queryWith subq)
                        , isNothing (AST.queryOrderBy subq)
                        , isNothing (AST.queryLimit subq)
                        , isNothing (AST.queryOffset subq)
                        , isNothing (AST.queryFetch subq)
                        , null (AST.queryFor subq)
                        , isNothing (AST.querySettings subq)
                        , isNothing (AST.queryFormat subq)
                        , AST.QueryBodySelect inner <- locValue (AST.queryBody subq) ->
                            isBasePlainSelect inner && isPlainSingleFrom inner
                    _ -> False

queryHasPositiveLimit :: AST.Query -> Bool
queryHasPositiveLimit query =
    isNothing (AST.queryOffset query)
        && case AST.queryLimit query of
            Just (L _ (AST.LimitClause (L _ (AST.ExprLiteral (AST.Literal _ raw))) Nothing False AST.LimitRows)) ->
                maybe False (> (0 :: Integer)) (readMaybe (T.unpack (TE.decodeUtf8 raw)))
            _ -> False

-- | Extract 'Core.TableDef' for PostgreSQL @SELECT ... INTO [TEMP] table@.
selectIntoDefinition :: AnalysisContext -> AST.SelectCore -> Maybe Core.TableDef
selectIntoDefinition ctx sc
    | ctxDialect ctx /= PostgreSQL = Nothing
    | Just (L _ (AST.SelectInto (L _ targetName) scope _)) <- AST.selectInto sc = do
        let declaredTemp = scope == AST.SelectIntoTemporary
        (name, temporary) <- definitionName ctx declaredTemp targetName
        let cols = fromMaybe [] (selectOutputColumns ctx sc)
            colDefs = [Core.ColumnDef col False Core.NoColumnDefault False [] [] | col <- cols]
            transactional = semTableTransactional (dialectSemantics (ctxProfile ctx)) temporary
        pure
            Core.TableDef
                { Core.tableName = name
                , Core.tableTemporary = temporary
                , Core.tableRollbackPolicy = Core.tableRollbackFromTransactional transactional
                , Core.tableColumns = colDefs
                , Core.tableConstraints = []
                , Core.tableSources = []
                , Core.tableFromQuery = True
                , Core.tableQueryTypeReferences = selectOutputTypeRefs ctx sc
                , Core.tableLike = []
                , Core.tablePartitionParent = Nothing
                , Core.tableInheritParents = []
                , Core.tableOnCommit = Nothing
                , Core.tableIfNotExists = False
                , Core.tableOrReplace = False
                }
    | otherwise = Nothing

-- | True when @query@ is a MySQL/MariaDB @SELECT ... INTO \@user_var@.
isMySqlUserVarSelectInto :: AnalysisContext -> AST.Query -> Bool
isMySqlUserVarSelectInto ctx query =
    ctxDialect ctx `elem` [MySQL, MariaDB]
        && case locValue (AST.queryBody query) of
            AST.QueryBodySelect sc
                | Just (L _ (AST.SelectIntoUserVars vars)) <- AST.selectInto sc -> not (null vars)
            _ -> False

clickHouseAllColumn :: AST.NamePart
clickHouseAllColumn = AST.NamePart "all" False
