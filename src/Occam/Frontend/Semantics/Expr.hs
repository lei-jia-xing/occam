-- | Column-reference extraction helpers for expressions, upserts, and view lineage.
module Occam.Frontend.Semantics.Expr (
    exprColumns,
    sqliteBooleanInput,
    hasSQLiteRepresentativeExtremum,
    hasSQLiteBareAggregateRow,
    hasSQLiteBareGroupedRow,
    hasLocalAggregateExpr,
    hasSyntacticSubquery,
    exprWindowRefs,
    hasInputOrderObservingCall,
    hasSQLiteEagerSumOrder,
    localRepresentativeArguments,
    localBareColumnNames,
    hasUnknownSQLiteKeyCollation,
    outerCollation,
    rawValueCollation,
    rawValueColumnName,
    isBinaryTextCollation,
    exprTypeNames,
    conflictExprColumns,
    duplicateExprColumns,
    collectExprColParts,
    isRowInvariantScalar,
    indexExprColumns,
    queryHasNestedQualifiedStar,
    ProjectionStar (..),
    projectionStar,
    selectStars,
    columnSelector,
    orderStars,
    isExpandingProjection,
    queryHasColumnsSelector,
) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core.Schema qualified as Core
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    clickHouseColumnMatcher,
    isColumnsSelectorName,
    isVariableIdent,
    unquoteNamePart,
 )
import Occam.Frontend.Semantics.Builtin (
    isPureDeterministicCallInCtx,
    isSpecialFuncPureDeterministic,
    isUnmodifiedCall,
    isUnshadowableNiladic,
 )
import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
    isNonNullScalarLiteral,
    isValuesMarker,
    typeNameCoreRefs,
 )
import Occam.Frontend.Span (Located (..))
import Occam.Parser.Builtins (isAggregateBuiltin, isWindowBuiltin)
import Occam.Parser.Types (SQLDialect (..))

{- | SQLite resolves these tokens as column names first, even on the
right of IS. Keep the parser's boolean nodes, including for dialects
where no such lookup is possible.
-}
sqliteBooleanInput :: AnalysisContext -> AST.Expr -> Maybe AST.NamePart
sqliteBooleanInput ctx expr
    | ctxDialect ctx == SQLite = case expr of
        AST.ExprBoolean value -> column value
        AST.ExprIsTrue {} -> column True
        AST.ExprIsFalse {} -> column False
        _ -> Nothing
    | otherwise = Nothing
    where
        column value = Just (AST.NamePart (if value then "true" else "false") False)

{- | SQLite's one-argument aggregate MIN/MAX can choose the source
row of a bare output. Scalar and window calls do not do that.
-}
hasSQLiteRepresentativeExtremum :: AnalysisContext -> AST.Expr -> Bool
hasSQLiteRepresentativeExtremum ctx = go
    where
        go e = selectsRow e || foldExprChildren (\child found -> found || go child) e False
        selectsRow (AST.ExprCall (L _ call)) = isSQLiteAggregateExtremum ctx call
        selectsRow _ = False

isSQLiteAggregateExtremum :: AnalysisContext -> AST.FunctionCall -> Bool
isSQLiteAggregateExtremum ctx call
    | L _ (AST.Name [L _ name]) <- AST.functionName call
    , Just _ <- singleExpressionArgument call
    , Nothing <- AST.functionOver call =
        isSQLiteExtremumName ctx name
    | otherwise = False

singleExpressionArgument :: AST.FunctionCall -> Maybe AST.Expr
singleExpressionArgument call = case (AST.functionParamArgs call, AST.functionArgs call) of
    ([], [L _ (AST.FunctionArgExpr (L _ value))]) -> Just value
    _ -> Nothing

firstOfTwoExpressionArguments :: AST.FunctionCall -> Maybe AST.Expr
firstOfTwoExpressionArguments call = case (AST.functionParamArgs call, AST.functionArgs call) of
    ([], [L _ (AST.FunctionArgExpr (L _ value)), L _ (AST.FunctionArgExpr _)]) -> Just value
    _ -> Nothing

-- DuckDB's two-argument MIN/MAX still compares the first argument and
-- returns its actual values. SQLite's multiargument form is scalar.
extremumValueArgument :: SQLDialect -> AST.FunctionCall -> Maybe AST.Expr
extremumValueArgument dialect call
    | Just value <- singleExpressionArgument call = Just value
    | dialect == DuckDB = firstOfTwoExpressionArguments call
    | otherwise = Nothing

{- | The written outer comparator and the value it compares. Parentheses
and inner COLLATE annotations do not change that raw value.
-}
outerCollation :: AST.Expr -> Maybe (Located AST.Expr, AST.Name)
outerCollation (AST.ExprCollate value (L _ collation)) = Just (rawValue value, collation)
    where
        rawValue (L _ (AST.ExprCollate inner _)) = rawValue inner
        rawValue (L _ (AST.ExprParen inner)) = rawValue inner
        rawValue inner = inner
outerCollation (AST.ExprParen (L _ inner)) = outerCollation inner
outerCollation _ = Nothing

{- | A written comparator on a projected value remains visible through
SQLite's value-preserving unary plus. This is not a binding or affinity rule.
-}
rawValueCollation :: SQLDialect -> AST.Expr -> Maybe (Located AST.Expr, AST.Name)
rawValueCollation SQLite (AST.ExprUnary AST.UnaryPositive (L _ inner)) = rawValueCollation SQLite inner
rawValueCollation dialect (AST.ExprParen (L _ inner)) = rawValueCollation dialect inner
rawValueCollation _ expr = outerCollation expr

{- | Find the column supplying an unchanged projected value. SQLite
unary plus leaves the value intact, but can change expression affinity.
This does not prove a binding or comparison for the wrapped expression.
-}
rawValueColumnName :: SQLDialect -> AST.Expr -> Maybe AST.Name
rawValueColumnName _ (AST.ExprColumn (L _ name)) = Just name
rawValueColumnName dialect (AST.ExprParen (L _ inner)) = rawValueColumnName dialect inner
rawValueColumnName dialect (AST.ExprCollate (L _ inner) _) = rawValueColumnName dialect inner
rawValueColumnName SQLite (AST.ExprUnary AST.UnaryPositive (L _ inner)) = rawValueColumnName SQLite inner
rawValueColumnName _ _ = Nothing

{- | The written binary comparisons preserve distinctions between text
values. Do not infer this for other collation names.
-}
isBinaryTextCollation :: AnalysisContext -> AST.Name -> Bool
isBinaryTextCollation ctx (AST.Name [L _ name]) =
    let ident = Core.identText (canonicalIdent ctx IdentOther name)
     in ident == "binary" || (ctxDialect ctx == DuckDB && ident `elem` ["c", "posix"])
isBinaryTextCollation _ _ = False

isSQLiteExtremumName :: AnalysisContext -> AST.NamePart -> Bool
isSQLiteExtremumName ctx name =
    canonicalIdent ctx IdentOther name `elem` [Core.Ident "min", Core.Ident "max"]

{- | A single aggregate group may evaluate bare expressions on one source
row. Find a known local aggregate and a separate column read: an
aggregate's arguments are not bare, and a subquery opens its own group.
-}
hasSQLiteBareAggregateRow :: AnalysisContext -> [AST.Expr] -> Maybe AST.Expr -> Bool
hasSQLiteBareAggregateRow ctx =
    hasSQLiteBareRepresentative ctx False (const True) True

{- | An explicit group may choose a row even when no aggregate is called.
Only reads of named, non-key columns are modeled here.
-}
hasSQLiteBareGroupedRow ::
    AnalysisContext -> (AST.Name -> Bool) -> [AST.Expr] -> Maybe AST.Expr -> Bool
hasSQLiteBareGroupedRow ctx observes =
    hasSQLiteBareRepresentative ctx True observes False

hasSQLiteBareRepresentative ::
    AnalysisContext -> Bool -> (AST.Name -> Bool) -> Bool -> [AST.Expr] -> Maybe AST.Expr -> Bool
hasSQLiteBareRepresentative ctx grouped observes observeStars exprs having =
    let (aggregate, bare) = foldr visit (grouped, False) exprs
     in aggregate && (bare || maybe False (snd . flip visit (False, False)) having)
    where
        visit _ flags@(True, True) = flags
        visit (AST.ExprCall (L _ call)) (_, bare)
            | isLocalAggregateCall ctx call = (True, bare)
        visit (AST.ExprColumn (L _ name)) (aggregate, bare) = (aggregate, bare || observes name)
        visit AST.ExprStar (aggregate, bare) = (aggregate, bare || observeStars)
        visit AST.ExprQualifiedStar {} (aggregate, bare) = (aggregate, bare || observeStars)
        visit expr flags = foldLocalExprChildren visit expr flags

-- | An unwindowed aggregate can collapse the local input to one row.
hasLocalAggregateExpr :: AnalysisContext -> AST.Expr -> Bool
hasLocalAggregateExpr ctx = go
    where
        go (AST.ExprCall (L _ call)) | isLocalAggregateCall ctx call = True
        go expr = foldLocalExprChildren (\child found -> found || go child) expr False

isLocalAggregateCall :: AnalysisContext -> AST.FunctionCall -> Bool
isLocalAggregateCall ctx call
    | Nothing <- AST.functionOver call
    , L _ (AST.Name [L _ name]) <- AST.functionName call
    , ctxPureTableEnabled ctx
    , isAggregateBuiltin dialect Nothing (AST.namePartQuoted name, unquoteNamePart name) =
        dialect /= SQLite || not (isSQLiteExtremumName ctx name) || isSQLiteAggregateExtremum ctx call
    | otherwise = False
    where
        dialect = ctxDialect ctx

{- | Inputs whose comparison peers may have distinct representations
in an aggregate or window result. This does not imply that an aggregate
chooses the source row of a separate bare output.
-}
localRepresentativeArguments :: AnalysisContext -> AST.Expr -> [AST.Expr]
localRepresentativeArguments ctx expr = go expr []
    where
        dialect = ctxDialect ctx
        go e acc = foldLocalExprChildren go e (maybe acc (: acc) (argument e))
        argument (AST.ExprCall (L _ call))
            | L _ (AST.Name [L _ name]) <- AST.functionName call
            , ctxPureTableEnabled ctx
            , isAggregateBuiltin dialect Nothing (AST.namePartQuoted name, unquoteNamePart name) =
                case Core.identText (canonicalIdent ctx IdentOther name) of
                    "min" -> extremumValueArgument dialect call
                    "max" -> extremumValueArgument dialect call
                    f
                        | dialect == DuckDB
                        , f `elem` ["median", "histogram"] ->
                            singleExpressionArgument call
                        | dialect == DuckDB
                        , f `elem` ["quantile", "quantile_disc", "quantile_cont"] ->
                            firstOfTwoExpressionArguments call
                    _ -> Nothing
        argument _ = Nothing

{- | Predicate references that aren't arguments of an aggregate or
window. The latter can bind input columns even when a bare sibling
reference uses an output alias.
-}
localBareColumnNames :: AnalysisContext -> AST.Expr -> [AST.Name]
localBareColumnNames ctx expr = go expr []
    where
        go (AST.ExprCall (L _ call)) acc
            | isLocalAggregateCall ctx call || isJust (AST.functionOver call) = acc
        go (AST.ExprColumn (L _ name)) acc = name : acc
        go e acc = foldLocalExprChildren go e acc

-- | Windows evaluated in this expression's SELECT, not subqueries.
exprWindowRefs :: AST.Expr -> [AST.WindowRef]
exprWindowRefs expr = visit expr []
    where
        visit e acc = foldLocalExprChildren visit e (maybe acc (: acc) (attached e))

        attached (AST.ExprCall (L _ fn)) = AST.functionOver fn
        attached (AST.ExprSpecialFunc fn) = AST.specialFuncOver fn
        attached _ = Nothing

{- | SQLite can evaluate a projected SUM even when the caller asks
only for the rows of a stored view. A varying raw input may lead to
intermediate integer overflow in one scan order but not another.
-}
hasSQLiteEagerSumOrder :: AnalysisContext -> [Located AST.WindowDef] -> AST.Expr -> Bool
hasSQLiteEagerSumOrder ctx windows expr =
    ctxDialect ctx == SQLite && ctxPureTableEnabled ctx && go expr
    where
        go e = risky e || foldLocalExprChildren (\child found -> found || go child) e False
        risky (AST.ExprCall (L _ call))
            | L _ (AST.Name [L _ name]) <- AST.functionName call
            , canonicalIdent ctx IdentOther name == Core.Ident "sum"
            , isAggregateBuiltin SQLite Nothing (AST.namePartQuoted name, unquoteNamePart name)
            , Just arg <- singleExpressionArgument call
            , isJust (rawValueColumnName SQLite arg) =
                maybe True multipleRows (AST.functionOver call)
        risky _ = False

        multipleRows = maybe False (not . singleRowFrame) . localWindowSpec ctx windows

-- | Use only a written local specification or a unique local name.
localWindowSpec ::
    AnalysisContext -> [Located AST.WindowDef] -> AST.WindowRef -> Maybe AST.WindowSpec
localWindowSpec _ _ (AST.WindowRefSpec spec) = Just spec
localWindowSpec ctx windows (AST.WindowRefName (L _ name)) =
    case [ AST.windowDefSpec def
         | L _ def <- windows
         , windowName (locValue (AST.windowDefName def)) == windowName name
         ] of
        [spec] -> Just spec
        _ -> Nothing
    where
        windowName = canonicalIdent ctx IdentOther

{- | The same ROWS position at both endpoints has at most one value.
An offset to another row can nevertheless observe position.
-}
singleRowFrame :: AST.WindowSpec -> Bool
singleRowFrame spec
    | Just frame <- AST.windowFrame spec
    , AST.windowFrameUnit frame == AST.FrameRows =
        samePosition (AST.windowFrameStart frame) (fromMaybe AST.BoundCurrentRow (AST.windowFrameEnd frame))
    where
        samePosition AST.BoundCurrentRow AST.BoundCurrentRow = True
        samePosition (AST.BoundPreceding a) (AST.BoundPreceding b) = sameLiteral a b
        samePosition (AST.BoundFollowing a) (AST.BoundFollowing b) = sameLiteral a b
        samePosition _ _ = False
        sameLiteral (L _ (AST.ExprLiteral a)) (L _ (AST.ExprLiteral b)) = a == b
        sameLiteral _ _ = False
singleRowFrame _ = False

{- | A position-based window or aggregate can distinguish tied rows.
Some aggregates expose input order directly, and a moving ROWS frame
can expose it even for ordinary aggregates. Named windows can write
their own frame; the modeled engines do not copy a base frame.
-}
hasInputOrderObservingCall :: AnalysisContext -> [Located AST.WindowDef] -> AST.Expr -> Bool
hasInputOrderObservingCall ctx windows = go
    where
        dialect = ctxDialect ctx
        go e = observesPosition e || foldLocalExprChildren (\child found -> found || go child) e False
        observesPosition (AST.ExprCall (L _ call))
            | L _ (AST.Name [L _ name]) <- AST.functionName call
            , ctxPureTableEnabled ctx =
                let part = (AST.namePartQuoted name, unquoteNamePart name)
                    fn = Core.identText (canonicalIdent ctx IdentOther name)
                    window = AST.functionOver call
                    over = isJust window
                    varyingArguments = not (all constantArg (AST.functionArgs call))
                    -- Even compensated accumulation can hit an
                    -- intermediate overflow or round differently.
                    arithmetic = varyingArguments && fn `elem` arithmeticAggregates
                    firstInputVaries = case AST.functionArgs call of
                        value@(L _ (AST.FunctionArgExpr {})) : _ -> not (constantArg value)
                        _ -> False
                    distributionInputVaries = case fn of
                        "mode" -> varyingArguments
                        "approx_quantile" -> firstInputVaries
                        _ -> False
                    -- FILL can use a neighbour outside even a current-row
                    -- frame. A tied interpolation key need not choose the
                    -- same neighbour after the input is reordered.
                    interpolatesByPosition = dialect == DuckDB && fn == "fill" && firstInputVaries
                    selectsInOrder =
                        dialect == DuckDB
                            && ( (varyingArguments && fn `elem` duckOrderedSelections)
                                    || (distributionInputVaries && windowCanAccumulate window)
                               )
                    readsSequence = (fn `elem` sequenceAggregates && (over || varyingArguments)) || selectsInOrder || arithmetic
                    collatedExtremum =
                        fn `elem` ["min", "max"] && maybe False observesCollatedValue (extremumValueArgument dialect call)
                 in ( over
                        && (fn `elem` positionalWindows || interpolatesByPosition)
                        && isWindowBuiltin dialect Nothing part
                    )
                        || ( isAggregateBuiltin dialect Nothing part
                                && (readsSequence || collatedExtremum || maybe False readsFramePosition window)
                           )
        observesPosition _ = False

        arithmeticAggregates = case dialect of
            SQLite -> ["sum", "total", "avg"]
            DuckDB ->
                [ "sum"
                , "avg"
                , "fsum"
                , "favg"
                , "kahan_sum"
                , "sumkahan"
                , "product"
                , "geomean"
                , "geometric_mean"
                , "weighted_avg"
                , "wavg"
                , "var_pop"
                , "var_samp"
                , "variance"
                , "stddev"
                , "stddev_pop"
                , "stddev_samp"
                , "sem"
                , "covar_pop"
                , "covar_samp"
                , "corr"
                , "kurtosis"
                , "kurtosis_pop"
                , "skewness"
                , "regr_avgx"
                , "regr_avgy"
                , "regr_intercept"
                , "regr_r2"
                , "regr_slope"
                , "regr_sxx"
                , "regr_sxy"
                , "regr_syy"
                ]
            _ -> []
        positionalWindows = ["first_value", "lag", "last_value", "lead", "nth_value", "ntile", "row_number"]
        duckOrderedSelections =
            ["approx_top_k", "arg_max_nulls_last", "arg_min_nulls_last", "reservoir_quantile"]
        -- MODE needs multiple values for a frequency tie; an approximate
        -- quantile needs multiple values for order-sensitive accumulation.
        -- A displaced single-row frame is still covered by the position check.
        windowCanAccumulate window = case window >>= localWindowSpec ctx windows of
            Just spec -> not (singleRowFrame spec)
            Nothing -> True
        sequenceAggregates =
            [ "any_value"
            , "arbitrary"
            , "arg_max"
            , "arg_max_null"
            , "arg_min"
            , "arg_min_null"
            , "argmax"
            , "argmin"
            , "array_agg"
            , "first"
            , "group_concat"
            , "json_group_array"
            , "json_group_object"
            , "jsonb_group_array"
            , "jsonb_group_object"
            , "last"
            , "list"
            , "listagg"
            , "max_by"
            , "min_by"
            , "string_agg"
            ]

        -- The chosen extremal value can have a different spelling even
        -- if its comparison key ties and there is no separate bare output.
        observesCollatedValue e
            | Just (L _ value, collation) <- outerCollation e =
                not (isBinaryTextCollation ctx collation) && not (constantExpr value)
        observesCollatedValue _ = False

        readsFramePosition (AST.WindowRefSpec spec) = partialRowsFrame spec
        readsFramePosition (AST.WindowRefName (L _ name)) = Set.member (windowIdent name) namedPartialRows
        windowIdent = canonicalIdent ctx IdentOther
        namedPartialRows =
            Set.fromList
                [ windowIdent (locValue (AST.windowDefName def))
                | L _ def <- windows
                , partialRowsFrame (AST.windowDefSpec def)
                ]

        -- Unlike RANGE/GROUPS, a moving ROWS frame can cut through
        -- peers. The entire partition and the current row do not.
        partialRowsFrame spec
            | Just frame <- AST.windowFrame spec
            , AST.windowFrameUnit frame == AST.FrameRows =
                let bounds = (AST.windowFrameStart frame, fromMaybe AST.BoundCurrentRow (AST.windowFrameEnd frame))
                 in bounds
                        `notElem` [ (AST.BoundUnboundedPreceding, AST.BoundUnboundedFollowing)
                                  , (AST.BoundCurrentRow, AST.BoundCurrentRow)
                                  ]
            | otherwise = False

        -- Identical argument tuples make the plain aggregate insensitive
        -- to row order. Window frames can still differ. SQLite's boolean
        -- spellings can bind a column instead of a literal.
        constantArg (L _ (AST.FunctionArgExpr (L _ e))) = constantExpr e
        constantArg _ = False
        constantExpr AST.ExprNull = True
        constantExpr (AST.ExprUnary op (L _ e))
            | op `elem` [AST.UnaryNegate, AST.UnaryPositive] = constantExpr e
        constantExpr e = isNothing (sqliteBooleanInput ctx e) && isNonNullScalarLiteral e

-- | Extract distinct column identifiers referenced in expression positions within @expr@.
exprColumns :: AnalysisContext -> AST.Expr -> [Core.Ident]
exprColumns ctx root = reverse (fst (go root ([], Set.empty)))
    where
        addCol part (acc, seen) =
            let ident = canonicalIdent ctx IdentColumn part
             in if Set.member ident seen then (acc, seen) else (ident : acc, Set.insert ident seen)
        go expr st = case expr of
            AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
                [L _ part] | isUnshadowableNiladic ctx part -> st
                L _ first : _ | isVariableIdent first -> st
                _ -> case reverse parts of
                    L _ lastPart : _ -> addCol lastPart st
                    [] -> st
            _ -> foldExprChildren go expr (maybe st (`addCol` st) (sqliteBooleanInput ctx expr))

-- | Extract distinct user type\/domain names referenced anywhere inside @expr@.
exprTypeNames :: AnalysisContext -> AST.Expr -> [Core.Name]
exprTypeNames ctx root = dedupPreserve (reverse (go root []))
    where
        go expr st0 =
            let st1 = case expr of
                    AST.ExprCast _ _ (L _ ty) -> reverse (typeNameCoreRefs ctx ty) ++ st0
                    AST.ExprSpecialFunc sc ->
                        reverse (concatMap (typeNameCoreRefs ctx . locValue) (AST.specialFuncTypes sc)) ++ st0
                    _ -> st0
             in foldExprChildren go expr st1

-- | Extract column references in an @ON CONFLICT@ expression that read stored target rows (excluding @EXCLUDED.*@).
conflictExprColumns :: AnalysisContext -> AST.Expr -> [Core.Ident]
conflictExprColumns ctx root =
    [col | col <- reverse order, Map.findWithDefault False col stored]
    where
        (order, stored) = go root ([], Map.empty)
        record part isExcluded (ord, m) =
            let col = canonicalIdent ctx IdentColumn part
             in case Map.lookup col m of
                    Just _ -> (ord, Map.adjust (|| not isExcluded) col m)
                    Nothing -> (col : ord, Map.insert col (not isExcluded) m)
        go expr st = case expr of
            AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
                [L _ part] | isUnshadowableNiladic ctx part -> st
                L _ first : _ | isVariableIdent first -> st
                [L _ single] -> record single False st
                L _ first : _ ->
                    let excluded =
                            not (AST.namePartQuoted first)
                                && T.toLower (unquoteNamePart first) == "excluded"
                     in case reverse parts of
                            L _ lastPart : _ -> record lastPart excluded st
                            [] -> st
                [] -> st
            _ ->
                foldExprChildren go expr (maybe st (\part -> record part False st) (sqliteBooleanInput ctx expr))

-- | Extract column references in a MySQL @ON DUPLICATE KEY UPDATE@ expression that read stored target rows.
duplicateExprColumns :: AnalysisContext -> AST.Expr -> Maybe Text -> [Core.Ident]
duplicateExprColumns ctx root mRowAlias =
    [col | col <- reverse order, Map.findWithDefault False col stored]
    where
        (order, stored) = go (0 :: Int) root ([], Map.empty)
        record part isProposed (ord, m) =
            let col = canonicalIdent ctx IdentColumn part
             in case Map.lookup col m of
                    Just _ -> (ord, Map.adjust (|| not isProposed) col m)
                    Nothing -> (col : ord, Map.insert col (not isProposed) m)
        go !valuesDepth expr st = case expr of
            AST.ExprCall (L _ fn) ->
                let depth' = if isValuesMarker fn then valuesDepth + 1 else valuesDepth
                 in foldFunctionCall (go depth') fn st
            AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
                [L _ part] | isUnshadowableNiladic ctx part -> st
                L _ first : _ | isVariableIdent first -> st
                [L _ single] -> record single (valuesDepth > 0) st
                L _ first : _ ->
                    let aliasMatch =
                            maybe
                                False
                                (\al -> T.toLower (unquoteNamePart first) == T.toLower al)
                                mRowAlias
                        proposed = valuesDepth > 0 || aliasMatch
                     in case reverse parts of
                            L _ lastPart : _ -> record lastPart proposed st
                            [] -> st
                [] -> st
            _ -> foldExprChildren (go valuesDepth) expr st

-- | Extract column name-part paths for view column lineage; returns 'Nothing' on unmodeled expressions.
collectExprColParts :: AnalysisContext -> AST.Expr -> Maybe [[AST.NamePart]]
collectExprColParts ctx = fmap reverse . go []
    where
        go previous expr = case expr of
            AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
                [L _ part] | isUnshadowableNiladic ctx part -> Just acc
                L _ first : _ | isVariableIdent first -> Nothing
                [] -> Nothing
                _ -> Just (map locValue parts : acc)
            AST.ExprLiteral _ -> Just acc
            AST.ExprTypedString {} -> Just acc
            AST.ExprUnicodeEscape {} -> Just acc
            AST.ExprCharsetString {} -> Just acc
            AST.ExprNull -> Just acc
            AST.ExprBoolean _ -> Just acc
            AST.ExprUnary {} -> descend
            AST.ExprBinary {} -> descend
            AST.ExprParen {} -> descend
            AST.ExprCast style _ _
                | style `elem` [AST.CastFunction, AST.CastDoubleColon, AST.CastTryFunction, AST.CastTreat] ->
                    descend
            AST.ExprCollate {} -> descend
            AST.ExprInterval {} -> descend
            AST.ExprIsNormalized {} -> descend
            AST.ExprIsNull {} -> descend
            AST.ExprIsTrue {} -> descend
            AST.ExprIsFalse {} -> descend
            AST.ExprIsUnknown {} -> descend
            AST.ExprBetween {} -> descend
            AST.ExprInList {} -> descend
            AST.ExprCase {} -> descend
            AST.ExprCall (L _ fn)
                | Nothing <- AST.functionOver fn
                , Nothing <- AST.functionFilter fn
                , all ((/= AST.FunctionArgStar) . locValue) (AST.functionParamArgs fn ++ AST.functionArgs fn) ->
                    descend
            AST.ExprSpecialFunc sc
                | Nothing <- AST.specialFuncOver sc
                , Nothing <- AST.specialFuncFilter sc ->
                    descend
            AST.ExprLike _ likeOp _ _ _
                | likeOp `elem` [AST.LikeLike, AST.LikeILike] -> descend
            _ -> Nothing
            where
                acc = maybe previous (\part -> [part] : previous) (sqliteBooleanInput ctx expr)
                -- Share the operand walk, including aggregate ORDER BY,
                -- WITHIN GROUP and LIKE ESCAPE. Only descend through the
                -- supported shapes above, never through another query scope.
                descend = foldExprChildren (\child cols -> cols >>= (`go` child)) expr (Just acc)

{- | Prove that a scalar expression's value cannot distinguish two input
rows. Reuse the local column collector (including SQLite TRUE/FALSE);
an empty set of column inputs alone does not make a call deterministic.
-}
isRowInvariantScalar :: AnalysisContext -> AST.Expr -> Bool
isRowInvariantScalar ctx expr =
    ctxDialect ctx `elem` [SQLite, DuckDB]
        && ctxPureTableEnabled ctx
        && collectExprColParts ctx expr == Just []
        && deterministic expr
    where
        deterministic value =
            locallyPure value && foldLocalExprChildren (\child ok -> ok && deterministic child) value True

        locallyPure AST.ExprColumn {} = False
        locallyPure (AST.ExprBinary (AST.OpCustom _) _ _) = False
        -- A plain target name is bound once, not computed from a row.
        -- Leave parameterized or qualified casts outside this proof.
        locallyPure (AST.ExprCast _ _ (L _ ty)) =
            null (AST.typeNameArgs ty) && length (AST.typeNameParts ty) == 1
        locallyPure (AST.ExprCall (L _ fn))
            | L _ (AST.Name [_]) <- AST.functionName fn =
                isUnmodifiedCall fn && not (isLocalAggregateCall ctx fn) && isPureDeterministicCallInCtx ctx fn
            | otherwise = False
        locallyPure (AST.ExprSpecialFunc fn) = isSpecialFuncPureDeterministic ctx fn
        locallyPure _ = True

{- | Only accept unqualified inputs from a single expression scope.
SQLite can rebind TRUE/FALSE to columns added or renamed *after*
index creation, including in IS TRUE and IS FALSE. The boolean AST
nodes do not carry a stable column binding, so keep these opaque.
-}
indexExprColumns :: AnalysisContext -> AST.Expr -> Maybe [Core.Ident]
indexExprColumns ctx root
    | ctxDialect ctx == SQLite && booleanName root = Nothing
    | otherwise = collectExprColParts ctx root >>= traverse localColumn
    where
        localColumn [part] = Just (canonicalIdent ctx IdentColumn part)
        localColumn _ = Nothing
        booleanName expr =
            isJust (sqliteBooleanInput ctx expr)
                || foldExprChildren (\child found -> found || booleanName child) expr False

-- | The source of a projection star, not an arbitrary star inside a call.
data ProjectionStar = StarAll | StarQualified AST.Name | StarComposite

{- | Peel wrappers that preserve the projection source. Continue walking
the original expression for replacements and other operands.
-}
projectionStar :: SQLDialect -> AST.Expr -> Maybe ProjectionStar
projectionStar dialect = go
    where
        go = \case
            AST.ExprStar -> Just StarAll
            AST.ExprQualifiedStar (L _ name) -> Just (StarQualified name)
            AST.ExprFieldStar _ -> Just StarComposite
            e@AST.ExprCall {} | dialect == ClickHouse -> columnSelector ClickHouse e
            AST.ExprWildcardModifier (L _ inner) _ _ _ -> go inner
            AST.ExprWildcardApply (L _ inner) _ _ -> go inner
            AST.ExprParen (L _ inner) | dialect == DuckDB -> go inner
            _ -> Nothing

-- | A bare star is a projection here, not inside a call like COUNT(*).
selectStars :: SQLDialect -> AST.SelectCore -> [ProjectionStar]
selectStars dialect = mapMaybe (projectionStar dialect . locValue . AST.selectItemExpr . locValue) . AST.selectItems

orderStars :: SQLDialect -> AST.Query -> [ProjectionStar]
orderStars DuckDB q = mapMaybe (projectionStar DuckDB . locValue) (AST.queryOrderExpressions q)
orderStars _ _ = []

isExpandingProjection :: SQLDialect -> AST.Expr -> Bool
isExpandingProjection dialect e =
    isJust (projectionStar dialect e)
        || (dialect `elem` [DuckDB, ClickHouse] && exprHasColumnsSelector dialect e)

{- | DuckDB turns a pattern on a star into a column selector. Such a
selector can occur below the clause root, e.g. either side of AND.
Ordinary scalar LIKE has no star source.
-}
columnSelector :: SQLDialect -> AST.Expr -> Maybe ProjectionStar
columnSelector DuckDB (AST.ExprCall (L _ fn))
    | isColumnsSelectorName (locValue (AST.functionName fn)) = Just StarAll
columnSelector DuckDB (AST.ExprLike _ _ (L _ lhs) _ _) = projectionStar DuckDB lhs
columnSelector ClickHouse (AST.ExprCall (L _ fn)) =
    fmap (maybe StarAll StarQualified) (clickHouseColumnMatcher (locValue (AST.functionName fn)))
columnSelector _ _ = Nothing

{- | A SQLite key can require an application-provided collation even
inside a grouped term. Do not assume one is registered.
-}
hasUnknownSQLiteKeyCollation :: AST.Expr -> Bool
hasUnknownSQLiteKeyCollation expr =
    unknown expr
        || foldExprChildren (\child found -> found || hasUnknownSQLiteKeyCollation child) expr False
    where
        unknown (AST.ExprCollate _ (L _ (AST.Name [L _ part]))) =
            T.toLower (unquoteNamePart part) `notElem` ["binary", "nocase", "rtrim"]
        unknown AST.ExprCollate {} = True
        unknown _ = False

exprHasColumnsSelector :: SQLDialect -> AST.Expr -> Bool
exprHasColumnsSelector dialect e =
    isJust (columnSelector dialect e)
        || foldExprChildren (\child found -> found || exprHasColumnsSelector dialect child) e False

queryHasColumnsSelector :: SQLDialect -> AST.Query -> Bool
queryHasColumnsSelector dialect q =
    dialect `elem` [DuckDB, ClickHouse]
        && foldQueryExprs (\e found -> found || exprHasColumnsSelector dialect e) q False

{- | Does a query use @t.*@ as part of a value expression, not merely as the
root of a projection item? Such uses are not ordinary projection stars.
-}
queryHasNestedQualifiedStar :: AST.Query -> Bool
queryHasNestedQualifiedStar query = foldQueryExprs visitRoot query False
    where
        visitRoot e found = found || foldExprChildren visitNested e False
        visitNested AST.ExprQualifiedStar {} _ = True
        visitNested e found = found || foldExprChildren visitNested e False

-- Do not attribute expressions evaluated by another SELECT to this group.

{- | Recognize a written query node without binding names or examining
a query's internals. An enclosing call, CASE arm or cast still counts.
-}
hasSyntacticSubquery :: AST.Expr -> Bool
hasSyntacticSubquery = go
    where
        go AST.ExprExists {} = True
        go AST.ExprSubquery {} = True
        go AST.ExprArrayQuery {} = True
        go AST.ExprInSubquery {} = True
        go expr = foldLocalExprChildren (\child found -> found || go child) expr False

foldLocalExprChildren :: (AST.Expr -> s -> s) -> AST.Expr -> s -> s
foldLocalExprChildren step expr acc = case expr of
    AST.ExprExists {} -> acc
    AST.ExprSubquery {} -> acc
    AST.ExprArrayQuery {} -> acc
    AST.ExprInSubquery _ _ (L _ lhs) _ -> step lhs acc
    _ -> foldExprChildren step expr acc

foldExprChildren :: (AST.Expr -> s -> s) -> AST.Expr -> s -> s
foldExprChildren step expr st = case expr of
    AST.ExprUnary _ (L _ e) -> step e st
    AST.ExprBinary _ (L _ l) (L _ r) -> step r (step l st)
    AST.ExprCast _ (L _ e) _ -> step e st
    AST.ExprCastExpr (L _ e1) (L _ e2) -> step e2 (step e1 st)
    AST.ExprLambda _ (L _ e) -> step e st
    AST.ExprSubscript base lo hi stride ->
        foldl (\acc child -> step (locValue child) acc) st (AST.subscriptExprs base lo hi stride)
    AST.ExprField (L _ e) _ -> step e st
    AST.ExprFieldIndex (L _ e) _ -> step e st
    AST.ExprFieldStar (L _ e) -> step e st
    AST.ExprCall (L _ fn) -> foldFunctionCall step fn st
    AST.ExprIsNormalized _ _ (L _ e) -> step e st
    AST.ExprSpecialFunc sc ->
        let s1 = foldl' (\a (L _ e) -> step e a) st (AST.specialFuncExprs sc)
            s2 =
                foldl' (\a (L _ oi) -> step (locValue (AST.orderExpr oi)) a) s1 (AST.specialFuncOrderBy sc)
            s3 = maybe s2 (flip step s2 . locValue) (AST.specialFuncFilter sc)
         in case AST.specialFuncOver sc of
                Just (AST.WindowRefSpec spec) -> foldWindowSpec step spec s3
                _ -> s3
    AST.ExprCase (AST.CaseExpr mOp whens mElse) ->
        let s1 = maybe st (flip step st . locValue) mOp
            s2 = foldl' (\a (L _ c, L _ r) -> step r (step c a)) s1 whens
         in maybe s2 (flip step s2 . locValue) mElse
    AST.ExprExists (L _ q) -> foldQueryExprs step q st
    AST.ExprIsNull _ (L _ e) -> step e st
    AST.ExprIsTrue _ (L _ e) -> step e st
    AST.ExprIsFalse _ (L _ e) -> step e st
    AST.ExprIsUnknown _ (L _ e) -> step e st
    AST.ExprIsDistinct _ (L _ l) (L _ r) -> step r (step l st)
    AST.ExprBetween _ (L _ e) (L _ l) (L _ h) -> step h (step l (step e st))
    AST.ExprInList _ (L _ e) xs -> foldl' (\a (L _ x) -> step x a) (step e st) xs
    AST.ExprInSubquery _ _ (L _ e) (L _ q) -> foldQueryExprs step q (step e st)
    AST.ExprLike _ _ (L _ e) (L _ pat) mEsc ->
        let s1 = step pat (step e st)
         in maybe s1 (flip step s1 . locValue) mEsc
    AST.ExprQuantified _ _ (L _ l) (L _ r) -> step r (step l st)
    AST.ExprArray xs -> foldl' (\a (L _ x) -> step x a) st xs
    AST.ExprKeyValues _ pairs -> foldl' (\a (L _ k, L _ v) -> step v (step k a)) st pairs
    AST.ExprTuple xs -> foldl' (\a (L _ x) -> step x a) st xs
    AST.ExprSubquery (L _ q) -> foldQueryExprs step q st
    AST.ExprArrayQuery (L _ q) -> foldQueryExprs step q st
    AST.ExprParen (L _ e) -> step e st
    AST.ExprCollate (L _ e) _ -> step e st
    AST.ExprInterval (L _ e) _ -> step e st
    AST.ExprWildcardApply (L _ base) (L _ fn) _ -> step fn (step base st)
    AST.ExprWildcardModifier (L _ base) _ repls _ ->
        foldl' (\a (L _ e, _) -> step e a) (step base st) repls
    AST.ExprListComprehension (L _ body) _ (L _ listExpr) mCond ->
        let s1 = step listExpr (step body st)
         in maybe s1 (flip step s1 . locValue) mCond
    _ -> st

foldFunctionCall :: (AST.Expr -> s -> s) -> AST.FunctionCall -> s -> s
foldFunctionCall step fn st0 =
    let s1 = foldl' foldArg st0 (AST.functionParamArgs fn ++ AST.functionArgs fn)
        s2 = foldl' (\a (L _ oi) -> step (locValue (AST.orderExpr oi)) a) s1 (AST.functionOrderBy fn)
        s2a = maybe s2 (flip step s2 . locValue) (AST.functionSeparator fn)
        s2b = case AST.functionLimit fn of
            Nothing -> s2a
            Just (L _ lim) ->
                let s' = step (locValue (AST.funcLimitFirst lim)) s2a
                 in maybe s' (flip step s' . locValue) (AST.funcLimitSecond lim)
        s3 =
            foldl'
                (\a (L _ oi) -> step (locValue (AST.orderExpr oi)) a)
                s2b
                (AST.functionWithinGroup fn)
        s4 = maybe s3 (flip step s3 . locValue) (AST.functionFilter fn)
     in case AST.functionOver fn of
            Just (AST.WindowRefSpec spec) -> foldWindowSpec step spec s4
            _ -> s4
    where
        foldArg a (L _ arg) = case arg of
            AST.FunctionArgExpr (L _ e) -> step e a
            AST.FunctionArgNamed _ (L _ e) -> step e a
            AST.FunctionArgVariadic (L _ e) -> step e a
            AST.FunctionArgNulls (L _ e) _ -> step e a
            AST.FunctionArgStar -> a

foldWindowSpec :: (AST.Expr -> s -> s) -> AST.WindowSpec -> s -> s
foldWindowSpec step spec st0 =
    let s1 = foldl' (\a (L _ e) -> step e a) st0 (AST.windowPartitionBy spec)
        s2 = foldl' (\a (L _ oi) -> step (locValue (AST.orderExpr oi)) a) s1 (AST.windowOrderBy spec)
     in case AST.windowFrame spec of
            Nothing -> s2
            Just frame ->
                let s3 = foldBound (AST.windowFrameStart frame) s2
                 in maybe s3 (`foldBound` s3) (AST.windowFrameEnd frame)
    where
        foldBound (AST.BoundPreceding (L _ e)) a = step e a
        foldBound (AST.BoundFollowing (L _ e)) a = step e a
        foldBound _ a = a

foldQueryExprs :: (AST.Expr -> s -> s) -> AST.Query -> s -> s
foldQueryExprs step q st0 =
    let s1 = maybe st0 (flip foldWith st0 . locValue) (AST.queryWith q)
        s2 = foldQueryBody (locValue (AST.queryBody q)) s1
        s3 = foldl' (\a (L _ e) -> step e a) s2 (AST.queryOrderExpressions q)
        s4 = foldl' (\a (L _ e) -> step e a) s3 (AST.queryLimitExpressions q)
     in maybe
            s4
            (foldl' (\a (L _ si) -> step (locValue (AST.settingValue si)) a) s4 . locValue)
            (AST.querySettings q)
    where
        foldWith w a =
            foldl' (\acc (L _ item) -> foldWithItem item acc) a (AST.withItems w)
        foldWithItem (AST.WithCte cte) a = foldCteBody (locValue (AST.cteBody cte)) a
        foldWithItem (AST.WithScalar (L _ e) _) a = step e a
        foldCteBody (AST.CteQuery (L _ iq)) a = foldQueryExprs step iq a
        foldCteBody (AST.CteStatement _) a = a
        foldQueryBody body a = case body of
            AST.QueryBodySelect sc -> foldSelectCore sc a
            AST.QueryBodyFrom sc -> foldSelectCore sc a
            AST.QueryBodySet _ _ (L _ l) (L _ r) -> foldQueryBody r (foldQueryBody l a)
            AST.QueryBodyValues rows -> foldl' (foldl' (\acc (L _ e) -> step e acc)) a rows
            AST.QueryBodyTable _ _ -> a
            AST.QueryBodyParen (L _ iq) -> foldQueryExprs step iq a
        foldSelectCore sc a =
            let a1 = case AST.selectQuantifier sc of
                    AST.SelectDistinctOn exprs -> foldl' (\acc (L _ e) -> step e acc) a exprs
                    _ -> a
                a2 =
                    foldl'
                        (\acc (L _ si) -> step (locValue (AST.selectItemExpr si)) acc)
                        a1
                        (AST.selectItems sc)
                a3 = maybe a2 (foldFrom a2) (AST.selectFrom sc)
                a4 = maybe a3 (flip step a3 . locValue) (AST.selectWhere sc)
                a5 = maybe a4 (flip step a4 . locValue . locValue) (AST.selectPrewhere sc)
                a6 = foldl' foldGroupBy a5 (AST.selectGroupBy sc)
                a7 = maybe a6 (flip step a6 . locValue) (AST.selectHaving sc)
                a8 =
                    foldl'
                        (\acc (L _ wd) -> foldWindowSpec step (AST.windowDefSpec wd) acc)
                        a7
                        (AST.selectWindows sc)
             in maybe a8 (flip step a8 . locValue . locValue) (AST.selectQualify sc)
        foldGroupBy a (L _ item) = case item of
            AST.GroupByExpr (L _ e) -> step e a
            AST.GroupByDirected (L _ e) _ -> step e a
            AST.GroupByParens xs -> foldl' foldGroupBy a xs
            AST.GroupByGroupingSets xs -> foldl' foldGroupBy a xs
            AST.GroupByRollup xs -> foldl' foldGroupBy a xs
            AST.GroupByCube xs -> foldl' foldGroupBy a xs
        foldFrom a (AST.FromClause refs) = foldl' (\acc (L _ r) -> foldTableRef acc r) a refs
        foldTableRef a r =
            let a1 = foldTableSource a (locValue (AST.tableRefSource r))
                a2 = maybe a1 (foldSample a1 . locValue) (AST.tableRefSample r)
                a3 = foldl' (flip (step . locValue)) a2 (AST.tableRefSystemTimeExpressions r)
             in foldl' foldJoin a3 (AST.tableRefJoins r)
        foldTableSource a = \case
            AST.TableSourceName _ -> a
            AST.TableSourceSubquery (L _ iq) -> foldQueryExprs step iq a
            AST.TableSourceValues rows -> foldl' (foldl' (\acc (L _ e) -> step e acc)) a rows
            AST.TableSourceFunction (L _ fn) -> foldFunctionCall step fn a
            AST.TableSourceRowsFrom items ->
                foldl'
                    (flip (foldFunctionCall step . locValue . AST.rowsFromCall . locValue))
                    a
                    items
            AST.TableSourceSpecialFunc _ exprs -> foldl' (\acc (L _ e) -> step e acc) a exprs
            AST.TableSourceParens fc -> foldFrom a fc
            AST.TableSourceLateral (L _ inner) -> foldTableSource a inner
            AST.TableSourceSimplifiedPivot (L _ p) ->
                foldl'
                    (flip (step . locValue))
                    (foldTableRef a (locValue (AST.pivotSource p)))
                    (AST.pivotExpressions p)
            AST.TableSourceFixedPivot (L _ inner) _ spec -> step (locValue (AST.fixedPivotAggregate spec)) (foldTableSource a inner)
            AST.TableSourceUnpivot (L _ inner) _ _ -> foldTableSource a inner
        foldSample a smp =
            foldl' (\acc (L _ expr) -> step expr acc) a (AST.tableSampleExpressions smp)
        foldJoin a (L _ j) =
            let a1 = case AST.joinTarget j of
                    AST.JoinTargetTable (L _ tr) -> foldTableRef a tr
                    AST.JoinTargetArray items ->
                        foldl' (\acc (L _ it) -> step (locValue (AST.arrayJoinExpr it)) acc) a items
             in case AST.joinConstraint j of
                    Just (AST.JoinOn (L _ e)) -> step e a1
                    _ -> a1
