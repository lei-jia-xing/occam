-- | Output-column and read-mode classification for query analysis.
module Occam.Frontend.Semantics.Query.Columns (
    classifyQueryReadMode,
    clickHouseAllColumn,
    isMySqlUserVarSelectInto,
    isPlainTableRef,
    queryBodyOutputColumns,
    queryHasPositiveLimit,
    queryOutputColumns,
    queryOutputTypeBindings,
    selectIntoDefinition,
    selectItemNonStarExpr,
    selectOutputColumns,
    simpleOrderLeavesPayload,
    simpleProjectionOrdinal,
    updateVisitorReads,
) where

import Control.Monad (
    guard,
 )

import Data.ByteString.Char8 qualified as BSC
import Data.List (unsnoc)
import Data.Maybe (
    fromMaybe,
    isJust,
    isNothing,
    listToMaybe,
    mapMaybe,
    maybeToList,
 )

import Data.Set qualified as Set

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Numeric (readHex)
import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    definitionName,
    nameParts,
    relationRef,
 )

import Occam.Frontend.Lexer (LiteralKind (LitNumber))
import Occam.Frontend.Semantics.Expr (
    collectExprColParts,
    hasLocalAggregateExpr,
    isBinaryTextCollation,
    isExpandingProjection,
    outerCollation,
    rawValueCollation,
    rawValueColumnName,
    sqliteBooleanInput,
 )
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
            let isTarget = relSpan usage `elem` targetSpans
                readMode = case readModeFor usage of
                    -- A participating CTE can conservatively mark inputs
                    -- outside its own span. Keep a target order dependency
                    -- only when explicitly marked, not just through the CTE.
                    Core.ReadScanOrder
                        | isTarget
                        , relSpan usage `notElem` vsScanOrderInputs st ->
                            mode
                    picked -> picked
                isWholeRow = readsWholeHistory readMode || relationWholeRow ref usage wholeRows (vsAliases st)
                cols = if isWholeRow then [] else relationColumns ref usage columns wholeRows (vsAliases st)
             in if isAll && isTarget && null cols && not isWholeRow
                    then Nothing
                    else Just (Core.ReadFact ref readMode cols (relOnly usage))

-- ---------------------------------------------------------------------------
-- Query Output Columns, Read Modes, and SELECT INTO
-- ---------------------------------------------------------------------------

data SortProjection
    = FixedProjection
    | ColumnProjection !Core.Ident !Bool
    | ComputedProjection

{- | A simple sort can leave ties that differ in a projected value.
Use the existing output names for aliases, and handle bare source keys
and ordinals in a single-input SELECT. Keep literal slots when numbering
outputs, and do not infer a comparison for a computed value from a
column it happens to read.
-}
simpleOrderLeavesPayload :: AnalysisContext -> AST.SelectCore -> [Located AST.Expr] -> Bool
simpleOrderLeavesPayload ctx sc keys = fromMaybe False $ do
    AST.FromClause [L _ source] <- AST.selectFrom sc
    guard (null (AST.tableRefJoins source) && isNothing (AST.selectGrouping sc) && not (null keys))
    exprs <- traverse (selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)
    let sourceColumn columnName expr = case tableFactorSource ctx source of
            Just table -> columnName expr >>= sourceColumnIdentifier ctx table
            Nothing -> columnName expr >>= bareName
        projectedSource = sourceColumn (rawValueColumnName (ctxDialect ctx))
        comparisonValue expr = case rawValueCollation (ctxDialect ctx) expr of
            Just (L _ value, collation) -> (value, isBinaryTextCollation ctx collation)
            Nothing -> (expr, True)
        projection expr
            | literalSlot value = Just FixedProjection
            | Just name <- projectedSource value = Just (ColumnProjection name binary)
            | Just (_ : _) <- collectExprColParts ctx value = Just ComputedProjection
            | otherwise = Nothing
            where
                (value, binary) = comparisonValue expr
    -- A plain aggregate without grouping is not a page of input rows.
    -- Its order-sensitive calls/bare representative are analyzed separately.
    guard (not (any (hasLocalAggregateExpr ctx) (exprs ++ map locValue keys)))
    inputs <- traverse projection exprs
    let outputs = selectOutputColumns ctx sc
    guard (maybe True (\names -> Set.size (Set.fromList names) == length names) outputs)
    let slots = zip [1 ..] inputs
        outSlots = maybe [] (`zip` [1 ..]) outputs
        cover (L _ expr)
            | Just (L _ key, collation) <- outerCollation expr =
                if isBinaryTextCollation ctx collation then coverKey True key else []
            | otherwise = coverKey False expr
        coverSlot explicitBinary pos
            | Just (ColumnProjection _ projectedBinary) <- lookup pos slots
            , explicitBinary || projectedBinary =
                [pos]
            | otherwise = []
        coverKey explicitBinary (AST.ExprParen (L _ inner)) = coverKey explicitBinary inner
        coverKey explicitBinary expr
            | Just pos <- simpleProjectionOrdinal (ctxDialect ctx) expr =
                coverSlot explicitBinary pos
            | Just alias <- bareColumn expr
            , Just pos <- lookup alias outSlots =
                coverSlot explicitBinary pos
            -- A bare key can bind to the output. When an output
            -- name is not known, do not guess that it is a source key.
            | isNothing outputs, isJust (bareColumn expr) = []
            | Just name <- sourceColumn rawColumn expr =
                [pos | (pos, ColumnProjection input _) <- slots, input == name]
            | otherwise = []
        used = Set.fromList (concatMap cover keys)
        uncovered (_, FixedProjection) = False
        uncovered (pos, _) = Set.notMember pos used
    pure (any uncovered slots)
    where
        literalSlot expr
            | isJust (sqliteBooleanInput ctx expr) = False
        literalSlot AST.ExprNull = True
        literalSlot (AST.ExprParen (L _ inner)) = literalSlot inner
        literalSlot (AST.ExprUnary op (L _ inner))
            | op `elem` [AST.UnaryNegate, AST.UnaryPositive] = literalSlot inner
        literalSlot expr = isNonNullScalarLiteral expr
        bareColumn expr = rawColumn expr >>= bareName
        bareName (AST.Name [L _ name]) = Just (canonicalIdent ctx IdentColumn name)
        bareName _ = Nothing
        rawColumn (AST.ExprColumn (L _ name)) = Just name
        rawColumn (AST.ExprParen (L _ inner)) = rawColumn inner
        rawColumn _ = Nothing

{- | A written positive projection position, not a folded constant.
SQLite binds unary plus and positive hexadecimal integer spellings as
positions; DuckDB does not treat a unary-plus expression as a position.
-}
simpleProjectionOrdinal :: SQLDialect -> AST.Expr -> Maybe Integer
simpleProjectionOrdinal dialect (AST.ExprParen (L _ inner)) =
    simpleProjectionOrdinal dialect inner
simpleProjectionOrdinal SQLite (AST.ExprUnary AST.UnaryPositive (L _ inner)) =
    simpleProjectionOrdinal SQLite inner
simpleProjectionOrdinal dialect (AST.ExprLiteral (AST.Literal LitNumber raw))
    | Just pos <- readPosition token
    , 1 <= pos =
        Just pos
    where
        token
            | dialect == SQLite = BSC.filter (/= '_') raw
            | otherwise = raw
        readPosition bytes
            | dialect == SQLite
            , BSC.take 2 bytes `elem` ["0x", "0X"] =
                -- SQLite counts significant digits for its 64-bit limit.
                let digits = BSC.dropWhile (== '0') (BSC.drop 2 bytes)
                 in do
                        guard (BSC.length digits <= 16)
                        case readHex (BSC.unpack digits) of
                            [(pos, "")] | pos <= 0x7fffffffffffffff -> Just pos
                            _ -> Nothing
            | Just (pos, rest) <- BSC.readInteger bytes
            , BSC.null rest =
                Just pos
            | otherwise = Nothing
simpleProjectionOrdinal _ _ = Nothing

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

{- | Preserve storage type candidates from explicit outer casts and
direct projections of physical inputs. With several inputs, only a unique
qualified source supplies a column type. An inner expression or a set
operation can choose a different type; a CTE name is not a catalog source.
-}
queryOutputTypeBindings ::
    AnalysisContext -> [Core.Ident] -> AST.Query -> [Core.QueryOutputTypeBinding]
queryOutputTypeBindings ctx cols query
    | null cols
    , [(True, [Core.QueryWholeColumnTypes ref])] <- slots =
        [Core.CopyQueryColumnNames ref]
    -- A scalar output list lines up with known names. Other expansions
    -- can still contribute storage type candidates, but not by position.
    | length cols == length slots
    , not (any fst slots) =
        [ Core.NamedQueryOutput col (dedupPreserve refs) | (col, (_, refs)) <- zip cols slots, not (null refs)
        ]
    | otherwise =
        [Core.UnnamedQueryOutputs refs | let refs = dedupPreserve (concatMap snd slots), not (null refs)]
    where
        slots = queryTypeProjection ctx query

queryTypeProjection :: AnalysisContext -> AST.Query -> [(Bool, [Core.QueryOutputTypeRef])]
queryTypeProjection ctx
    | ctxDialect ctx == PostgreSQL = go True
    | otherwise = const []
    where
        go allowColumns query =
            let direct = allowColumns && isNothing (AST.queryWith query)
             in case locValue (AST.queryBody query) of
                    AST.QueryBodySelect sc ->
                        let outputExprs = [locValue (AST.selectItemExpr si) | L _ si <- AST.selectItems sc]
                            projectColumn = if direct then outputColumns sc else const Nothing
                         in [ (isExpandingProjection PostgreSQL expr, outputCast expr ++ maybeToList (projectColumn expr))
                            | expr <- outputExprs
                            ]
                    AST.QueryBodyParen (L _ q) -> go direct q
                    AST.QueryBodyTable (L _ name) _
                        | direct -> [(True, map Core.QueryWholeColumnTypes (maybeToList (relationRef ctx name)))]
                    _ -> []
        outputCast (AST.ExprParen (L _ expr)) = outputCast expr
        outputCast (AST.ExprCast _ _ (L _ ty)) = map Core.QueryCastType (typeNameCoreRefs ctx ty)
        outputCast _ = []
        outputColumns sc =
            fromMaybe (qualifiedOutput sc) $ do
                AST.FromClause [L _ tr] <- AST.selectFrom sc
                guard (isPlainTableRef tr && null (AST.tableRefJoins tr))
                AST.TableSourceName (L _ named) <- pure (locValue (AST.tableRefSource tr))
                ref <- relationRef ctx named
                parts <- nameParts ctx IdentRelation named
                case AST.tableRefAlias tr of
                    Just (L _ a) -> do
                        guard (null (AST.aliasColumns a))
                        let alias = canonicalIdent ctx IdentRelation (locValue (AST.aliasName a))
                        pure (project ref [[alias]] alias)
                    Nothing -> do
                        (_, base) <- unsnoc parts
                        pure (project ref [parts, [base]] base)
        qualifiedOutput sc =
            let directSource tr = isPlainTableRef tr && not (hasColumnAliases tr)
                sources = maybe [] (fromSourcesMatching directSource ctx) (AST.selectFrom sc)
             in projectQualified sources
        projectQualified sources (AST.ExprParen (L _ expr)) = projectQualified sources expr
        projectQualified sources (AST.ExprColumn (L _ (AST.Name parts))) = do
            (prefix, L _ col) <- unsnoc parts
            guard (not (null prefix))
            source <- findUniqueSource ctx (AST.Name prefix) sources
            ref <- relationRef ctx (tsName source)
            pure (Core.QueryColumnType (Core.SourceColumn ref (canonicalIdent ctx IdentColumn col)))
        projectQualified _ _ = Nothing
        project ref qualifiers alias (AST.ExprParen (L _ expr)) = project ref qualifiers alias expr
        project ref _ _ AST.ExprStar = Just (Core.QueryWholeColumnTypes ref)
        project ref qualifiers _ (AST.ExprQualifiedStar (L _ named)) = do
            qualifier <- nameParts ctx IdentRelation named
            guard (qualifier `elem` qualifiers)
            pure (Core.QueryWholeColumnTypes ref)
        project ref qualifiers alias (AST.ExprColumn (L _ named)) = do
            parts <- nameParts ctx IdentColumn named
            (prefix, col) <- unsnoc parts
            guard (null prefix || prefix `elem` qualifiers)
            let source = Core.SourceColumn ref col
            pure
                ( if null prefix && col == alias
                    then Core.QueryRowOrColumnType source
                    else Core.QueryColumnType source
                )
        project _ _ _ _ = Nothing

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
selectIntoDefinition :: AnalysisContext -> AST.Query -> AST.SelectCore -> Maybe Core.TableDef
selectIntoDefinition ctx query sc
    | ctxDialect ctx /= PostgreSQL = Nothing
    | Just (L _ (AST.SelectInto (L _ targetName) scope _)) <- AST.selectInto sc = do
        let declaredTemp = scope == AST.SelectIntoTemporary
        (name, temporary) <- definitionName ctx declaredTemp targetName
        let cols = fromMaybe [] (selectOutputColumns ctx sc)
            colDefs =
                [ Core.ColumnDef col False Core.NoColumnDefault False [] [] Core.UnspecifiedColumnStorageUpdate
                | col <- cols
                ]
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
                , Core.tableQueryTypeReferences = queryOutputTypeBindings ctx cols query
                , Core.tableLike = []
                , Core.tablePartitionParent = Nothing
                , Core.tableInheritParents = []
                , Core.tableOnCommit = Nothing
                , Core.tableSqliteRowLayout = Nothing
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
