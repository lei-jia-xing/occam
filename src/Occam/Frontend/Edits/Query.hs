-- | Query, CTE, SELECT, FROM/JOIN, and query-tail edit generation.
module Occam.Frontend.Edits.Query (
    visitQuery,
    selectItemSpan,
    tableFactorSpan,
    tableRefSpan,
    joinEnd,
    orderByExprsSpan,
    isTopLevelSelectableQuery,
    visitTableRef,
    withClauseEdits,
    visitWithClause,
) where

import Control.Monad (foldM, forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Occam.Facts (ClauseTier (..), ExprTier (..), ParserEditCategory (..))
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdentText,
    unquoteNamePart,
 )
import Occam.Frontend.Edits.Core (
    EditM,
    absTuple,
    addClauseEdit,
    addEditBytes,
    addExprEdit,
    addRecursivePredicateSpans,
    askCtx,
    askSource,
    askTokens,
    clauseEditComplete,
    clauseEditRange,
    listEdits,
    mapEmittedEdits,
    markEditsTopProjection,
    markLastEditRecursiveIf,
    markPositionalJoin,
    plainSelect,
    protectIfPositionalJoin,
    separateDeletionTokens,
    sliceAbs,
    suppressStatementEdits,
 )
import Occam.Frontend.Edits.Expr (exprSpan, visitExpr, visitWindowSpec)
import Occam.Frontend.Edits.Label (EditLabel)
import Occam.Frontend.Edits.Label qualified as L
import Occam.Frontend.Edits.Tokens (
    TokenIndex,
    findKeywordBetween,
    isWordCI,
    keywordBefore,
    matchingParentheses,
    nextSignificant,
    parenPairAt,
    partitionPoint,
    precedingSpace,
    querySourceScope,
    selectScope,
    tiTokens,
    tokenIndexAt,
    valuesRowSpans,
 )
import Occam.Frontend.Lexer (Token (..))
import Occam.Frontend.Semantics.Expr (isExpandingProjection)
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (DialectProfile (dialectEdit), EditProfile (..))

-- | True when a top-level @StatementQuery@ qualifies for @parserEditTopProjection@ marking.
isTopLevelSelectableQuery :: AnalysisContext -> AST.Query -> Bool
isTopLevelSelectableQuery ctx q = case locValue (AST.queryBody q) of
    AST.QueryBodySelect core -> checkCore core
    AST.QueryBodyFrom core -> checkCore core
    _ -> False
    where
        checkCore core =
            isNothing (AST.selectInto core)
                && length (AST.selectItems core) >= 2
                && not (any isWildcardItem (AST.selectItems core))
        isWildcardItem (L _ item) = isExpandingProjection (ctxDialect ctx) (locValue (AST.selectItemExpr item))

-- | Query-shape decisions shared by the clause emitters below.
data QueryEditPolicy = QueryEditPolicy
    { qpKeepOrdering :: !Bool
    , qpHasLocalBindings :: !Bool
    , qpProtectAuxiliary :: !Bool
    , qpPromoteAll :: !Bool
    , qpRequiresSelectTail :: !Bool
    }

queryEditPolicy :: AnalysisContext -> TokenIndex -> AST.Query -> QueryEditPolicy
queryEditPolicy ctx ti q =
    QueryEditPolicy
        { qpKeepOrdering =
            AST.queryHasOrderFill q
                || AST.queryHasLimitWithTies q
                || (editFetchIsBarrier edits && AST.queryHasFetchOrRowOffset q)
        , qpHasLocalBindings =
            editSettingsBindParameters edits
                && any (any (bindsQueryParameter . locValue) . locValue) (AST.querySettings q)
        , qpProtectAuxiliary = editPositionalJoinProtectsAuxiliary edits
        , qpPromoteAll =
            editOrderAllBlocksListEdits edits
                && any (startsBareAll ti . absTuple ctx . locSpan) (AST.queryOrderingItems q)
        , qpRequiresSelectTail =
            editCompoundTailNeedsSelect edits
                && (isJust (AST.queryOrderBy q) || isJust (AST.queryLimit q))
        }
    where
        edits = dialectEdit (ctxProfile ctx)

        bindsQueryParameter item = case AST.nameParts (locValue (AST.settingName item)) of
            [L _ name] -> T.isPrefixOf "param_" (unquoteNamePart name)
            _ -> False

-- | Traverse an 'AST.Query', flagging direct 'AST.SelectCore' projections when @isTopProj@ is 'True'.
visitQuery :: (Located AST.Statement -> EditM ()) -> Bool -> Located AST.Query -> EditM ()
visitQuery visitStmt isTopProj (L qSp q) = do
    when (isJust (AST.queryRowsExamined q)) suppressStatementEdits
    ctx <- askCtx
    ti <- askTokens
    let ByteSpan unitStart unitEnd = ctxUnitSpan ctx
        qAbs = absTuple ctx qSp
        mQueryScope = querySourceScope unitStart unitEnd ti qAbs
        policy = queryEditPolicy ctx ti q
    emitCtePromotions ctx qAbs policy q
    emitWithEdits ctx policy q
    emitOrderByEdits ctx ti unitEnd policy mQueryScope q
    emitLimitOffsetFetchEdits mQueryScope q
    emitValuesEdits ctx ti q
    setOperationEdits ctx ti (qpRequiresSelectTail policy) (AST.queryBody q)
    -- Visit children in Rust sqlparser Visit order.
    visitQueryChildren visitStmt isTopProj q
    emitSettingsEdits visitStmt ctx policy q

{- | Promote single-CTE queries and unwrap derived queries when no clause
depends on the wrapper.
-}
emitCtePromotions :: AnalysisContext -> (Int, Int) -> QueryEditPolicy -> AST.Query -> EditM ()
emitCtePromotions ctx qAbs policy q = do
    unless (qpKeepOrdering policy || qpHasLocalBindings policy) $
        forM_ (singleCteQuery q) (liftInnerQuery ctx qAbs L.promoteCteBody)
    forM_ (plainDerivedQuery q) (liftInnerQuery ctx qAbs L.unwrapDerivedQuery)

-- | Emit WITH-clause edits and protect them from positional-join rewrites.
emitWithEdits :: AnalysisContext -> QueryEditPolicy -> AST.Query -> EditM ()
emitWithEdits ctx policy q =
    forM_ (AST.queryWith q) \clause -> do
        when (qpProtectAuxiliary policy) $
            protectIfPositionalJoin (absTuple ctx (locSpan clause))
        withClauseEdits clause

-- | Emit ORDER BY clause and list-item removals unless ordering is significant.
emitOrderByEdits ::
    AnalysisContext ->
    TokenIndex ->
    Int ->
    QueryEditPolicy ->
    Maybe (Int, Int) ->
    AST.Query ->
    EditM ()
emitOrderByEdits ctx ti unitEnd policy mQueryScope q =
    unless (qpKeepOrdering policy) do
        forM_ (AST.queryOrderBy q) \case
            L orderSpan AST.OrderByAll {} -> removeWholeOrder orderSpan
            L orderSpan AST.OrderByClickHouseAll {} ->
                mapEmittedEdits (separateDeletionTokens ti unitEnd) (removeWholeOrder orderSpan)
            _ -> pure ()
        let orderBy = AST.queryOrderingItems q
            hasLocale = AST.queryHasOrderLocale q
            itemSpan item = do
                expression <- exprSpan ctx ti (AST.orderExpr (locValue (AST.queryOrderKey (locValue item))))
                -- A collated list is edited as whole sort terms. In particular,
                -- removing a term to the right must leave the survivor's locale.
                pure (if hasLocale then absTuple ctx (locSpan item) else expression)
            keepWordBoundary = if hasLocale then mapEmittedEdits (separateDeletionTokens ti unitEnd) else id
        unless (null orderBy) $ keepWordBoundary do
            forM_ ((,) <$> itemsSpan itemSpan orderBy <*> mQueryScope) \(body, scope) ->
                clauseEditComplete
                    SafeClause
                    "ORDER"
                    body
                    scope
                    ["LIMIT", "OFFSET", "FETCH", "FOR", "LOCK", "SETTINGS", "FORMAT"]
                    L.removeOrderBy
            -- Removing a prefix could turn a later bare ALL column into the
            -- special leading ORDER BY ALL production. Keep this list intact.
            unless (qpPromoteAll policy) $
                listEdits L.removeOrderByExpression orderBy (pure . itemSpan)
    where
        removeWholeOrder orderSpan =
            let (s, e) = absTuple ctx orderSpan
             in addClauseEdit SafeClause s e "" L.removeOrderBy

-- | Emit LIMIT, OFFSET, and FETCH removals.
emitLimitOffsetFetchEdits :: Maybe (Int, Int) -> AST.Query -> EditM ()
emitLimitOffsetFetchEdits mQueryScope q = do
    limitAndOffsetEdits mQueryScope (AST.queryLimit q) (AST.queryOffset q)
    forM_ (AST.queryFetch q) \fetch ->
        removePaginationClause (locSpan fetch) L.removeFetch

-- | Emit row removals for a multi-row VALUES body.
emitValuesEdits :: AnalysisContext -> TokenIndex -> AST.Query -> EditM ()
emitValuesEdits ctx ti q =
    case AST.queryBody q of
        L bodySp (AST.QueryBodyValues rows)
            | length rows > 1 ->
                let (bStart, bEnd) = absTuple ctx bodySp
                 in forM_ (findKeywordBetween ti "VALUES" bStart bEnd) \(_, valTok) ->
                        forM_ (valuesRowSpans ti (spanEnd (locSpan valTok)) bEnd (length rows)) \spans ->
                            listEdits L.removeValuesRow (zip rows spans) (pure . Just . snd)
        _ -> pure ()

-- | Visit query children in Rust sqlparser Visit order.
visitQueryChildren :: (Located AST.Statement -> EditM ()) -> Bool -> AST.Query -> EditM ()
visitQueryChildren visitStmt isTopProj q = do
    forM_ (AST.queryWith q) (visitWithClause visitStmt)
    visitQueryBody visitStmt isTopProj (AST.queryBody q)
    forM_ (AST.queryOrderExpressions q) (visitExpr (visitQuery visitStmt False))
    forM_ (AST.queryLimitExpressions q) (visitExpr (visitQuery visitStmt False))

-- | Visit SETTINGS values and emit the clause removal when bindings allow it.
emitSettingsEdits ::
    (Located AST.Statement -> EditM ()) ->
    AnalysisContext ->
    QueryEditPolicy ->
    AST.Query ->
    EditM ()
emitSettingsEdits visitStmt ctx policy q =
    forM_ (AST.querySettings q) \(L setSp items) -> do
        let (s, e) = absTuple ctx setSp
        when (qpProtectAuxiliary policy) (protectIfPositionalJoin (s, e))
        forM_ items (visitExpr (visitQuery visitStmt False) . AST.settingValue . locValue)
        -- A ClickHouse SETTINGS clause can supply bindings needed by the
        -- query and its descendants, not just tune the engine.
        unless (qpHasLocalBindings policy) $
            addClauseEdit SafeClause s e "" L.removeSettings

singleCteQuery :: AST.Query -> Maybe (Located AST.Query)
singleCteQuery q
    | Just (L _ AST.WithClause {withRecursive = False, withItems = [L _ (AST.WithCte cte)]}) <-
        AST.queryWith q
    , isNothing (AST.cteSearch cte)
    , isNothing (AST.cteCycle cte)
    , AST.CteQuery inner <- locValue (AST.cteBody cte) =
        Just inner
    | otherwise = Nothing

plainDerivedQuery :: AST.Query -> Maybe (Located AST.Query)
plainDerivedQuery q
    | Just core <- plainSelect q
    , [L _ AST.SelectItem {selectItemExpr = L _ AST.ExprStar, selectItemAlias = Nothing}] <-
        AST.selectItems core
    , Just (AST.FromClause [L _ table]) <- AST.selectFrom core
    , AST.TableSourceSubquery inner <- locValue (AST.tableRefSource table)
    , not (AST.tableRefOnly table || AST.tableRefIncludeDescendants table || AST.tableRefFinal table)
    , isNothing (AST.tableRefSample table)
    , null (AST.tableRefJoins table)
    , all (null . AST.aliasColumns . locValue) (AST.tableRefAlias table) =
        Just inner
    | otherwise = Nothing

liftInnerQuery :: AnalysisContext -> (Int, Int) -> EditLabel -> Located AST.Query -> EditM ()
liftInnerQuery ctx (start, end) label inner = do
    let absolute@(innerStart, innerEnd) = absTuple ctx (locSpan inner)
    when (start <= innerStart && innerEnd <= end) $
        forM_ (sliceAbs (ctxSource ctx) absolute) \bytes ->
            when (BS.length bytes < end - start) $
                addExprEdit UnwrapExpr start end bytes label

-- | Emit @remove-cte@, @remove-with@, and register recursive CTE predicates for a WITH clause.
withClauseEdits :: Located AST.WithClause -> EditM ()
withClauseEdits (L withSp withClause) = do
    ctx <- askCtx
    ti <- askTokens
    let !srcLen = BS.length (ctxSource ctx)
        items = AST.withItems withClause
        ctes = AST.withCtes withClause
    when (AST.withRecursive withClause) $
        addRecursivePredicateSpans (collectRecursivePredicateSpans ctx ti ctes)
    listEdits L.removeCte items (pure . Just . absTuple ctx . locSpan)
    case reverse items of
        lastItem : _ ->
            let (_, lastEnd) = absTuple ctx (locSpan lastItem)
                !afterIdx = partitionPoint (\t -> spanEnd (locSpan t) <= lastEnd) (tiTokens ti)
                (withStart, _) = absTuple ctx withSp
             in forM_ (nextSignificant ti afterIdx srcLen) \(_, nextTok) ->
                    addEditBytes withStart (spanStart (locSpan nextTok)) "" EditList L.removeWith
        [] -> pure ()

-- | Traverse CTE bodies and scalar expressions inside a WITH clause.
visitWithClause :: (Located AST.Statement -> EditM ()) -> Located AST.WithClause -> EditM ()
visitWithClause visitStmt (L _ withClause) =
    forM_ (AST.withItems withClause) \(L _ item) -> case item of
        AST.WithCte cte -> case AST.cteCycle cte of
            -- The declared key names refer to positions shared by the anchor
            -- and recursive arms. Do not offer independent edits inside that
            -- body; whole-CTE removal still owns the complete clause span.
            Just (L _ AST.MariaDBCteCycleRestrict {}) -> pure ()
            _ -> case locValue (AST.cteBody cte) of
                AST.CteQuery inner -> visitQuery visitStmt False inner
                AST.CteStatement stmt -> visitStmt stmt
        AST.WithScalar expr _ -> visitExpr (visitQuery visitStmt False) expr

limitAndOffsetEdits ::
    Maybe (Int, Int) ->
    Maybe (Located AST.LimitClause) ->
    Maybe (Located AST.OffsetClause) ->
    EditM ()
limitAndOffsetEdits Nothing _ _ = pure ()
limitAndOffsetEdits (Just (scopeStart, scopeEnd)) mLimit mOffset = do
    ctx <- askCtx
    src <- askSource
    ti <- askTokens
    case mLimit of
        Just (L clauseSpan lim) | AST.LimitWithTies _ <- AST.limitMode lim ->
            forM_ (exprSpan ctx ti (AST.limitFirst lim)) \(countStart, _) ->
                forM_ (keywordBefore ti "LIMIT" scopeStart countStart) \kwTok ->
                    -- The full clause span includes any keyword OFFSET and
                    -- ends at TIES. Never leave a dangling suffix.
                    addClauseEdit
                        SafeClause
                        (precedingSpace src (spanStart (locSpan kwTok)))
                        (snd (absTuple ctx clauseSpan))
                        ""
                        L.removeLimit
        Just (L _ (AST.LimitClause firstExpr (Just secondExpr) True _)) ->
            forM_ ((,) <$> exprSpan ctx ti firstExpr <*> exprSpan ctx ti secondExpr) \((offStart, offEnd), (_, limEnd)) ->
                forM_ (keywordBefore ti "LIMIT" scopeStart offStart) \kwTok ->
                    addClauseEdit
                        SafeClause
                        (precedingSpace src (spanStart (locSpan kwTok)))
                        (max offEnd limEnd)
                        ""
                        L.removeLimit
        _ -> do
            let isPercent = maybe False ((== AST.LimitPercent) . AST.limitMode . locValue) mLimit
                limitRange =
                    mLimit >>= \(L clauseSpan lim) -> do
                        (start, end) <- exprSpan ctx ti (AST.limitFirst lim)
                        pure (start, if isPercent then snd (absTuple ctx clauseSpan) else end)
                limitTok = limitRange >>= \(s, _) -> keywordBefore ti "LIMIT" scopeStart s
                offsetStart = fst . absTuple ctx . locSpan <$> mOffset
                tokenAfter end =
                    let !afterIdx = partitionPoint (\t -> spanStart (locSpan t) < end) (tiTokens ti)
                     in snd <$> nextSignificant ti afterIdx (BS.length src)
                deletionStart tok end
                    | isPercent
                    , Just (L following (TokWord _)) <- tokenAfter end
                    , spanStart following == end =
                        spanStart (locSpan tok)
                    | otherwise = precedingSpace src (spanStart (locSpan tok))
            forM_ limitTok \tok -> do
                let end0 = maybe scopeEnd snd limitRange
                    endPos = case offsetStart of
                        Just off | not isPercent, off > spanStart (locSpan tok) -> precedingSpace src off
                        _ -> end0
                addClauseEdit SafeClause (deletionStart tok endPos) endPos "" L.removeLimit
            forM_ mOffset \off -> removePaginationClause (locSpan off) L.removeOffset

{- | Whole OFFSET/FETCH productions own their suffixes. Use their source
spans rather than looking past a count for optional keywords.
-}
removePaginationClause :: ByteSpan -> EditLabel -> EditM ()
removePaginationClause sp label = do
    ctx <- askCtx
    ti <- askTokens
    let (s, e) = absTuple ctx sp
        unitEnd = spanEnd (ctxUnitSpan ctx)
        start = precedingSpace (ctxSource ctx) s
    mapEmittedEdits (separateDeletionTokens ti unitEnd) $
        addClauseEdit SafeClause start e "" label

setExprSourceSpan :: AnalysisContext -> TokenIndex -> Located AST.QueryBody -> Maybe (Int, Int)
setExprSourceSpan ctx ti (L bodySp body)
    | start < unitStart || end > unitEnd = Nothing
    | otherwise = Just (scanEnclosing (before - 1))
    where
        ByteSpan unitStart unitEnd = ctxUnitSpan ctx
        (start, end) = case body of
            AST.QueryBodyParen (L innerSp _) -> absTuple ctx innerSp
            _ -> absTuple ctx bodySp
        toks = tiTokens ti
        !before = partitionPoint (\t -> spanStart (locSpan t) < start) toks

        scanEnclosing !idx
            | idx < 0 = (start, end)
            | otherwise = case (locValue tok, parenPairAt ti idx) of
                (TokLParen, Just pair) | spanEnd pair >= end -> (spanStart pair, spanEnd pair)
                _ -> scanEnclosing (idx - 1)
            where
                tok = V.unsafeIndex toks idx

setOperationEdits :: AnalysisContext -> TokenIndex -> Bool -> Located AST.QueryBody -> EditM ()
setOperationEdits ctx ti requiresSelectTail (L _ (AST.QueryBodySet _ _ left right)) = do
    let canKeep operand = not (requiresSelectTail && AST.queryBodyEndsInValues (locValue operand))
    forM_ ((,) <$> setExprSourceSpan ctx ti left <*> setExprSourceSpan ctx ti right) \((lStart, lEnd), (rStart, rEnd)) -> do
        when (lEnd < rEnd && canKeep left) $
            addClauseEdit StructuralClause lEnd rEnd "" L.simplifySetOperationLeft
        when (lStart < rStart && canKeep right) $
            addClauseEdit StructuralClause lStart rStart "" L.simplifySetOperationRight
    setOperationEdits ctx ti False left
    setOperationEdits ctx ti requiresSelectTail right
setOperationEdits _ _ _ _ = pure ()

visitQueryBody :: (Located AST.Statement -> EditM ()) -> Bool -> Located AST.QueryBody -> EditM ()
visitQueryBody visitStmt isTopProj (L bodySp body) = case body of
    AST.QueryBodySelect core -> visitSelectCore visitStmt isTopProj bodySp core
    AST.QueryBodyFrom core -> visitSelectCore visitStmt isTopProj bodySp core
    AST.QueryBodySet _ _ left right -> do
        visitQueryBody visitStmt False left
        visitQueryBody visitStmt False right
    AST.QueryBodyParen inner -> visitQuery visitStmt False inner
    AST.QueryBodyValues rows -> mapM_ (mapM_ (visitExpr (visitQuery visitStmt False))) rows
    AST.QueryBodyTable _ _ -> pure ()

visitSelectCore ::
    (Located AST.Statement -> EditM ()) -> Bool -> ByteSpan -> AST.SelectCore -> EditM ()
visitSelectCore visitStmt isTopProj bodySp core = do
    ctx <- askCtx
    ti <- askTokens
    let ByteSpan _ unitEnd = ctxUnitSpan ctx
        (bodyStart, _) = absTuple ctx bodySp
        visitQ = visitQuery visitStmt False
        fromItems = maybe [] AST.fromItems (AST.selectFrom core)
        positionalInputs = maybe False AST.fromUsesPositionalJoin (AST.selectFrom core)
    when positionalInputs markPositionalJoin
    if isTopProj
        then
            markEditsTopProjection
                (listEdits L.removeSelectExpression (AST.selectItems core) (pure . selectItemSpan ctx ti))
        else listEdits L.removeSelectExpression (AST.selectItems core) (pure . selectItemSpan ctx ti)
    case AST.selectMySQLModifiers core of
        [] -> distinctEdits bodyStart core
        modifiers ->
            -- Never erase an interleaved execution option or comment. Removing
            -- one of several duplicate-policy keywords would be a no-op.
            case filter
                ((`elem` [AST.MySQLSelectAll, AST.MySQLSelectDistinct, AST.MySQLSelectDistinctRow]) . locValue)
                modifiers of
                [L sp _] ->
                    let (s, e) = absTuple ctx sp
                     in addClauseEdit SafeClause s e "" L.removeDistinct
                _ -> pure ()
    unless positionalInputs do
        listEdits L.removeFromRelation fromItems (pure . tableRefSpan ctx ti)
        forM_ fromItems \(L _ tr) -> do
            let goJoins _ [] = pure ()
                goJoins prevEnd (j : js) = case (prevEnd, joinEnd ctx ti j) of
                    (Just s, Just e) | s < e -> do
                        unless (AST.joinContainsSpecialMatch (locValue j)) $
                            addEditBytes s e "" EditList L.removeJoin
                        goJoins (Just e) js
                    _ -> pure ()
            goJoins (snd <$> tableFactorSpan ctx ti tr) (AST.tableRefJoins tr)
    forM_ (AST.selectWhere core) \sel ->
        markLastEditRecursiveIf
            (\preds -> maybe False (`elem` preds) (exprSpan ctx ti sel))
            ( forM_ (exprSpan ctx ti sel) \rng -> clauseEditRange FragileClause "WHERE" rng bodyStart L.removeWhere
            )
    forM_ (AST.selectHaving core) \hav ->
        forM_ (exprSpan ctx ti hav) \rng ->
            clauseEditRange StructuralClause "HAVING" rng bodyStart L.removeHaving
    groupByEdits bodyStart unitEnd (AST.selectGrouping core)
    -- Visit children in Rust sqlparser Visit order.
    case AST.selectQuantifier core of
        AST.SelectDistinctOn exprs -> mapM_ (visitExpr visitQ) exprs
        _ -> pure ()
    forM_ (AST.selectItems core) (visitExpr visitQ . AST.selectItemExpr . locValue)
    -- Editing an input (including its ORDER BY, LIMIT, or settings) can
    -- change how its rows align, even if its edited columns are not projected.
    unless positionalInputs (mapM_ (visitTableRef visitQ) fromItems)
    forM_ (AST.selectPrewhere core) (visitExpr visitQ . locValue)
    traverse_ (visitExpr visitQ) (AST.selectWhere core)
    mapM_ (visitGroupByItem (visitExpr visitQ)) (AST.selectGroupBy core)
    traverse_ (visitExpr visitQ) (AST.selectHaving core)
    forM_ (AST.selectWindows core) (visitWindowSpec visitQ . AST.windowDefSpec . locValue)
    forM_ (AST.selectQualify core) (visitExpr visitQ . locValue)
    forM_ (AST.selectPrewhere core) \(L preSp _) ->
        let (s, e) = absTuple ctx preSp
         in addClauseEdit FragileClause s e "" L.removePrewhere
    forM_ (AST.selectQualify core) \(L qSp _) ->
        let (s, e) = absTuple ctx qSp
         in addClauseEdit FragileClause s e "" L.removeQualify

distinctEdits :: Int -> AST.SelectCore -> EditM ()
distinctEdits bodyStart core = do
    ctx <- askCtx
    ti <- askTokens
    let ByteSpan _ unitEnd = ctxUnitSpan ctx
        limitPos = case AST.selectItems core of
            firstItem : _ -> maybe unitEnd fst (selectItemSpan ctx ti firstItem)
            [] -> unitEnd

        addDistinctEdit tok nextTok =
            addClauseEdit
                SafeClause
                (spanStart (locSpan tok))
                (spanStart (locSpan nextTok))
                ""
                L.removeDistinct

        removeKeyword keyword from nextEnd =
            forM_ (findKeywordBetween ti keyword from limitPos) \(idx, tok) ->
                forM_ (nextSignificant ti (idx + 1) nextEnd) \(_, nextTok) ->
                    addDistinctEdit tok nextTok

        removeDistinctOn dIdx dTok =
            forM_ (nextSignificant ti (dIdx + 1) limitPos) \(onIdx, onTok) ->
                when (isWordCI "ON" onTok) $
                    removeDistinctOnBody (onIdx + 1) dTok

        removeDistinctOnBody afterOn dTok =
            forM_ (nextSignificant ti afterOn limitPos) \(pIdx, pTok) ->
                case (locValue pTok, parenPairAt ti pIdx) of
                    (TokLParen, Just pair) ->
                        let !afterIdx = partitionPoint (\t -> spanStart (locSpan t) < spanEnd pair) (tiTokens ti)
                         in forM_ (nextSignificant ti afterIdx unitEnd) \(_, nextTok) ->
                                addDistinctEdit dTok nextTok
                    _ -> pure ()
     in forM_ (findKeywordBetween ti "SELECT" bodyStart unitEnd) \(_, selTok) ->
            let !selEnd = spanEnd (locSpan selTok)
             in case AST.selectQuantifier core of
                    AST.SelectDefault -> pure ()
                    AST.SelectDistinct -> removeKeyword "DISTINCT" selEnd unitEnd
                    AST.SelectAll -> removeKeyword "ALL" selEnd unitEnd
                    AST.SelectDistinctOn exprs -> do
                        forM_ (findKeywordBetween ti "DISTINCT" selEnd limitPos) (uncurry removeDistinctOn)
                        when (length exprs > 1) $
                            listEdits L.removeDistinctOnExpression exprs (pure . exprSpan ctx ti)

groupByEdits :: Int -> Int -> Maybe (Located AST.GroupByClause) -> EditM ()
groupByEdits _ _ Nothing = pure ()
groupByEdits bodyStart unitEnd (Just (L groupSpan groupClause)) = do
    ctx <- askCtx
    ti <- askTokens
    let removeGroup body =
            forM_ (selectScope unitEnd ti bodyStart) \scope ->
                clauseEditComplete StructuralClause "GROUP" body scope followingGroupByClauses L.removeGroupBy
    case AST.groupByKeys groupClause of
        _ | AST.groupByHasModifiers groupClause -> removeGroup (absTuple ctx groupSpan)
        AST.GroupByAllProjection -> removeGroup (absTuple ctx groupSpan)
        AST.GroupByExpressions _ items -> do
            when (length items > 1) $
                listEdits L.removeGroupByExpression items (pure . groupByItemSpan ctx ti)
            forM_ (groupBySpan ctx ti items) removeGroup
    where
        followingGroupByClauses :: [ByteString]
        followingGroupByClauses =
            [ "HAVING"
            , "WINDOW"
            , "QUALIFY"
            , "SORT"
            , "ORDER"
            , "LIMIT"
            , "OFFSET"
            , "FETCH"
            , "FOR"
            , "LOCK"
            , "CONNECT"
            , "CLUSTER"
            , "DISTRIBUTE"
            , "SETTINGS"
            , "FORMAT"
            ]

groupBySpan :: AnalysisContext -> TokenIndex -> [Located AST.GroupByItem] -> Maybe (Int, Int)
groupBySpan ctx ti items = case (items, reverse items) of
    (firstItem : _, lastItem : _) -> do
        (s, _) <- groupByItemSpan ctx ti firstItem
        (_, e) <- groupByItemSpan ctx ti lastItem
        pure (s, e)
    _ -> Nothing

groupByItemSpan :: AnalysisContext -> TokenIndex -> Located AST.GroupByItem -> Maybe (Int, Int)
groupByItemSpan ctx ti (L sp item) = case item of
    AST.GroupByExpr e -> exprSpan ctx ti e
    AST.GroupByDirected _ _ -> Just (absTuple ctx sp)
    AST.GroupByParens inner -> case (inner, reverse inner) of
        (firstItem : _, lastItem : _) -> do
            _ <- groupByItemSpan ctx ti firstItem
            _ <- groupByItemSpan ctx ti lastItem
            Just (absTuple ctx sp)
        _ -> Nothing
    AST.GroupByGroupingSets _ -> Nothing
    AST.GroupByRollup _ -> Nothing
    AST.GroupByCube _ -> Nothing

visitGroupByItem :: (Located AST.Expr -> EditM ()) -> Located AST.GroupByItem -> EditM ()
visitGroupByItem visitE (L _ item) = case item of
    AST.GroupByExpr e -> visitE e
    AST.GroupByDirected e _ -> visitE e
    AST.GroupByParens inner -> mapM_ (visitGroupByItem visitE) inner
    AST.GroupByGroupingSets inner -> mapM_ (visitGroupingSetItem visitE) inner
    AST.GroupByRollup inner -> mapM_ (visitGroupByItem visitE) inner
    AST.GroupByCube inner -> mapM_ (visitGroupByItem visitE) inner

visitGroupingSetItem :: (Located AST.Expr -> EditM ()) -> Located AST.GroupByItem -> EditM ()
visitGroupingSetItem visitE (L sp item) = case item of
    AST.GroupByRollup inner -> emitGroupingFunc sp inner
    AST.GroupByCube inner -> emitGroupingFunc sp inner
    AST.GroupByGroupingSets inner -> mapM_ (visitGroupingSetItem visitE) inner
    AST.GroupByParens inner -> mapM_ (visitGroupingSetItem visitE) inner
    AST.GroupByExpr e -> visitE e
    AST.GroupByDirected e _ -> visitE e
    where
        emitGroupingFunc callSp items = do
            ctx <- askCtx
            ti <- askTokens
            let src = ctxSource ctx
                (start, end) = absTuple ctx callSp
            listEdits L.removeFunctionArgument items (pure . groupByItemSpan ctx ti)
            when (start < end) do
                forM_ items \arg ->
                    forM_ (groupByItemSpan ctx ti arg) \aSpan ->
                        forM_ (sliceAbs src aSpan) \repl ->
                            addExprEdit UnwrapExpr start end repl L.simplifyFunctionToArgument
                forM_ ["0", "1"] \repl ->
                    addExprEdit AggressiveExpr start end repl L.simplifyFunctionLiteral
            forM_ items \sub -> case sub of
                L pSp (AST.GroupByParens [L _ (AST.GroupByExpr e)]) -> do
                    let (ps, pe) = absTuple ctx pSp
                    forM_ (exprSpan ctx ti e >>= sliceAbs src) \repl ->
                        addExprEdit UnwrapExpr ps pe repl L.simplifyParenthesizedExpression
                    visitE e
                _ -> visitGroupingSetItem visitE sub

-- | Source span for a 'AST.SelectItem' (including optional alias).
selectItemSpan :: AnalysisContext -> TokenIndex -> Located AST.SelectItem -> Maybe (Int, Int)
selectItemSpan ctx ti (L itemSp item) = case AST.selectItemAlias item of
    Nothing -> case AST.selectItemExpr item of
        L _ AST.ExprStar -> Just (absTuple ctx itemSp)
        L _ (AST.ExprQualifiedStar _) -> Just (absTuple ctx itemSp)
        L _ (AST.ExprFieldStar base) -> exprSpan ctx ti base >> Just (absTuple ctx itemSp)
        L _ (AST.ExprWildcardModifier {}) -> Just (absTuple ctx itemSp)
        L _ (AST.ExprWildcardApply {}) -> Just (absTuple ctx itemSp)
        e -> exprSpan ctx ti e
    Just alias
        | isJust (AST.aliasPrefixColon (locValue alias)) -> Just (absTuple ctx itemSp)
        | otherwise -> do
            (s, _) <- exprSpan ctx ti (AST.selectItemExpr item)
            let (_, aEnd) = absTuple ctx (locSpan alias)
            pure (s, aEnd)

-- | Source span for a single table factor (without joins), matching Rust @table_factor_source_span@.
tableFactorSpan :: AnalysisContext -> TokenIndex -> AST.TableRef -> Maybe (Int, Int)
tableFactorSpan ctx ti tr
    | AST.tableRefOnly tr
        || AST.tableRefIncludeDescendants tr
        || AST.tableRefFinal tr
        || isJust (AST.tableRefOrdinality tr)
        || isJust (AST.tableRefSample tr)
        || isJust (AST.tableRefSystemTime tr)
        || AST.tableRefHasMySQLModifiers tr =
        Nothing
    | otherwise = do
        (s, e0) <- sourceSpan (AST.tableRefSource tr)
        pure $ case AST.tableRefAlias tr of
            Nothing -> (s, e0)
            Just a
                | isJust (AST.aliasPrefixColon (locValue a)) -> (fst (absTuple ctx (locSpan a)), e0)
                | otherwise -> (s, snd (absTuple ctx (locSpan a)))
    where
        sourceSpan (L srcSp src) = case src of
            AST.TableSourceName _ -> Just (absTuple ctx srcSp)
            AST.TableSourceSubquery _ -> Just (absTuple ctx srcSp)
            AST.TableSourceSpecialFunc _ _ -> Just (absTuple ctx srcSp)
            AST.TableSourceParens (AST.FromClause items) -> do
                traverse_ (tableRefSpan ctx ti) items
                Just (absTuple ctx srcSp)
            AST.TableSourceLateral (L _ (AST.TableSourceSubquery _)) -> Just (absTuple ctx srcSp)
            _ -> Nothing

-- | Source span for a 'AST.TableRef' including all its chained joins.
tableRefSpan :: AnalysisContext -> TokenIndex -> Located AST.TableRef -> Maybe (Int, Int)
tableRefSpan ctx ti (L _ tr) = do
    (s, end0) <- tableFactorSpan ctx ti tr
    endFinal <- foldM (\_ j -> joinEnd ctx ti j) end0 (AST.tableRefJoins tr)
    pure (s, endFinal)

-- | End byte offset of a 'AST.JoinClause' (relation + ON/USING constraint).
joinEnd :: AnalysisContext -> TokenIndex -> Located AST.JoinClause -> Maybe Int
joinEnd ctx ti (L _ jc) = case AST.joinTarget jc of
    AST.JoinTargetArray arrItems -> case reverse arrItems of
        lastItem@(L _ item) : _ -> do
            traverse_ (exprSpan ctx ti . AST.arrayJoinExpr . locValue) arrItems
            let itemEnd = case AST.arrayJoinAlias item of
                    Just aliasPart -> snd (absTuple ctx (locSpan aliasPart))
                    Nothing -> snd (absTuple ctx (locSpan lastItem))
            Just itemEnd
        [] -> Nothing
    AST.JoinTargetTable tRef -> do
        (_, relEnd) <- tableRefSpan ctx ti tRef
        cEnd <- case AST.joinConstraint jc of
            Nothing -> Just relEnd
            Just (AST.JoinOn e) -> snd <$> exprSpan ctx ti e
            Just (AST.JoinUsing cols) -> case (cols, reverse cols) of
                (c0 : _, cN : _) ->
                    let (s0, _) = absTuple ctx (locSpan c0)
                        (_, eN) = absTuple ctx (locSpan cN)
                     in spanEnd <$> matchingParentheses ti s0 eN relEnd
                _ -> Nothing
        pure (max relEnd cEnd)

startsBareAll :: TokenIndex -> (Int, Int) -> Bool
startsBareAll ti (s, e) =
    case nextSignificant ti (tokenIndexAt ti s) e of
        Just (_, tok) -> spanStart (locSpan tok) == s && isWordCI "ALL" tok
        Nothing -> False

-- | Span from first ORDER BY expression start to last ORDER BY expression end.
orderByExprsSpan :: AnalysisContext -> TokenIndex -> [Located AST.OrderItem] -> Maybe (Int, Int)
orderByExprsSpan ctx ti = itemsSpan (exprSpan ctx ti . AST.orderExpr . locValue)

itemsSpan :: (a -> Maybe (Int, Int)) -> [a] -> Maybe (Int, Int)
itemsSpan itemSpan items = case (items, reverse items) of
    (firstItem : _, lastItem : _) ->
        ((,) . fst <$> itemSpan firstItem) <*> (snd <$> itemSpan lastItem)
    _ -> Nothing

visitTableRef :: (Located AST.Query -> EditM ()) -> Located AST.TableRef -> EditM ()
visitTableRef visitQ (L _ tr) = do
    visitTableSource (AST.tableRefSource tr)
    traverse_ (visitExpr visitQ) (AST.tableRefSystemTimeExpressions tr)
    forM_ (AST.tableRefSample tr) \(L _ sample) -> do
        traverse_ (visitExpr visitQ) (AST.tableSampleExpressions sample)
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable targetRef -> visitTableRef visitQ targetRef
            AST.JoinTargetArray arrItems ->
                forM_ arrItems (visitExpr visitQ . AST.arrayJoinExpr . locValue)
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) -> visitExpr visitQ e
            _ -> pure ()
    where
        visitTableSource (L _ src) = case src of
            AST.TableSourceName _ -> pure ()
            AST.TableSourceSubquery q -> visitQ q
            AST.TableSourceValues rows -> mapM_ (mapM_ (visitExpr visitQ)) rows
            AST.TableSourceFunction (L _ fc) -> visitTableFunction fc
            AST.TableSourceRowsFrom items ->
                traverse_ (visitTableFunction . locValue . AST.rowsFromCall . locValue) items
            AST.TableSourceSpecialFunc _ exprs -> mapM_ (visitExpr visitQ) exprs
            AST.TableSourceParens (AST.FromClause items) -> mapM_ (visitTableRef visitQ) items
            AST.TableSourceLateral inner -> visitTableSource inner
            -- The named UNPIVOT slots consume the original projection.
            AST.TableSourceUnpivot {} -> pure ()
            AST.TableSourceSimplifiedPivot {} -> pure ()
            AST.TableSourceFixedPivot {} -> pure ()

        -- Visit arguments but never offer a list edit that deletes a function
        -- from the positional ROWS FROM group or reassigns its output columns.
        visitTableFunction fc = do
            ctx <- askCtx
            let edits = dialectEdit (ctxProfile ctx)
            forM_ (AST.functionParamArgs fc ++ AST.functionArgs fc) \(L _ arg) -> case arg of
                AST.FunctionArgExpr
                    (L _ (AST.ExprBinary AST.OpEq (L _ (AST.ExprColumn (L _ (AST.Name [_])))) rhs))
                        | editTableFunctionEqArgIsNamed edits ->
                            visitExpr visitQ rhs
                AST.FunctionArgExpr e -> visitExpr visitQ e
                AST.FunctionArgNamed _ e -> visitExpr visitQ e
                AST.FunctionArgVariadic e -> visitExpr visitQ e
                AST.FunctionArgNulls e _ -> visitExpr visitQ e
                AST.FunctionArgStar -> pure ()
            forM_ (AST.functionOrderBy fc) (visitExpr visitQ . AST.orderExpr . locValue)
            forM_ (AST.functionLimit fc) \(L _ lim) -> do
                visitExpr visitQ (AST.funcLimitFirst lim)
                traverse_ (visitExpr visitQ) (AST.funcLimitSecond lim)
            forM_ (AST.functionWithinGroup fc) (visitExpr visitQ . AST.orderExpr . locValue)
            traverse_ (visitExpr visitQ) (AST.functionFilter fc)
            forM_ (AST.functionOver fc) \case
                AST.WindowRefSpec spec -> visitWindowSpec visitQ spec
                AST.WindowRefName _ -> pure ()

-- ---------------------------------------------------------------------------
-- Recursive CTE predicate collection
-- ---------------------------------------------------------------------------

collectRecursivePredicateSpans :: AnalysisContext -> TokenIndex -> [Located AST.Cte] -> [(Int, Int)]
collectRecursivePredicateSpans ctx ti ctes =
    concat
        [ case locValue (AST.cteBody cte) of
            AST.CteQuery q -> collectQueryPredicates q (drop idx names)
            AST.CteStatement _ -> []
        | (idx, L _ cte) <- zip [0 ..] ctes
        ]
    where
        names :: [Text]
        names = [canonicalIdentText ctx IdentRelation (locValue (AST.cteName cte)) | L _ cte <- ctes]

        collectQueryPredicates :: Located AST.Query -> [Text] -> [(Int, Int)]
        collectQueryPredicates (L _ q) targets
            | null targets = []
            | null active = []
            | otherwise = collectBodyPredicates (AST.queryBody q) active
            where
                shadowed =
                    [ canonicalIdentText ctx IdentRelation (locValue (AST.cteName cte))
                    | L _ w <- maybeToList (AST.queryWith q)
                    , L _ cte <- AST.withCtes w
                    ]
                active = filter (`notElem` shadowed) targets

        collectBodyPredicates :: Located AST.QueryBody -> [Text] -> [(Int, Int)]
        collectBodyPredicates (L _ body) targets = case body of
            AST.QueryBodySelect core -> collectSelectPredicates core targets
            AST.QueryBodyFrom core -> collectSelectPredicates core targets
            AST.QueryBodyParen inner -> collectQueryPredicates inner targets
            AST.QueryBodySet _ _ left right ->
                collectBodyPredicates left targets ++ collectBodyPredicates right targets
            _ -> []

        collectSelectPredicates :: AST.SelectCore -> [Text] -> [(Int, Int)]
        collectSelectPredicates core targets
            | not (any (`tableRefRefsAny` targets) fromItems) = []
            | otherwise =
                concatMap (`collectTableRefPredicates` targets) fromItems
                    ++ maybeToList (AST.selectWhere core >>= exprSpan ctx ti)
            where
                fromItems = maybe [] AST.fromItems (AST.selectFrom core)

        collectTableRefPredicates :: Located AST.TableRef -> [Text] -> [(Int, Int)]
        collectTableRefPredicates (L _ tr) targets =
            collectTableSourcePredicates (AST.tableRefSource tr) targets
                ++ concatMap (`collectJoinPredicates` targets) (AST.tableRefJoins tr)

        collectJoinPredicates :: Located AST.JoinClause -> [Text] -> [(Int, Int)]
        collectJoinPredicates (L _ jc) targets =
            let constraintPreds = case AST.joinConstraint jc of
                    Just (AST.JoinOn e) -> maybeToList (exprSpan ctx ti e)
                    _ -> []
                targetPreds = case AST.joinTarget jc of
                    AST.JoinTargetTable tRef -> collectTableRefPredicates tRef targets
                    AST.JoinTargetArray _ -> []
             in constraintPreds ++ targetPreds

        collectTableSourcePredicates :: Located AST.TableSource -> [Text] -> [(Int, Int)]
        collectTableSourcePredicates (L _ src) targets = case src of
            AST.TableSourceParens (AST.FromClause items) ->
                concatMap (`collectTableRefPredicates` targets) items
            AST.TableSourceSubquery q -> collectQueryPredicates q targets
            AST.TableSourceLateral inner -> collectTableSourcePredicates inner targets
            AST.TableSourceSpecialFunc {} -> []
            _ -> []

        tableRefRefsAny :: Located AST.TableRef -> [Text] -> Bool
        tableRefRefsAny (L _ tr) targets =
            tableSourceRefsAny (AST.tableRefSource tr) targets
                || any
                    ( \case
                        L _ (AST.JoinClause {AST.joinTarget = AST.JoinTargetTable tRef}) ->
                            tableRefRefsAny tRef targets
                        _ -> False
                    )
                    (AST.tableRefJoins tr)

        tableSourceRefsAny :: Located AST.TableSource -> [Text] -> Bool
        tableSourceRefsAny (L _ src) targets = case src of
            AST.TableSourceName (L _ (AST.Name [L _ part])) ->
                canonicalIdentText ctx IdentRelation part `elem` targets
            AST.TableSourceParens (AST.FromClause items) ->
                any (`tableRefRefsAny` targets) items
            AST.TableSourceSubquery q -> queryRefsAny q targets
            AST.TableSourceLateral inner -> tableSourceRefsAny inner targets
            AST.TableSourceUnpivot inner _ _ -> tableSourceRefsAny inner targets
            AST.TableSourceSimplifiedPivot (L _ p) ->
                tableRefRefsAny (AST.pivotSource p) targets
                    || any (exprRefsAny targets . locValue) (AST.pivotExpressions p)
            AST.TableSourceFixedPivot inner _ _ -> tableSourceRefsAny inner targets
            AST.TableSourceSpecialFunc _ exprs -> any (exprRefsAny targets . locValue) exprs
            _ -> False
        exprRefsAny targets = \case
            AST.ExprSubquery q -> queryRefsAny q targets
            AST.ExprArrayQuery q -> queryRefsAny q targets
            AST.ExprExists q -> queryRefsAny q targets
            AST.ExprInSubquery _ _ _ q -> queryRefsAny q targets
            AST.ExprParen (L _ inner) -> exprRefsAny targets inner
            _ -> False

        queryRefsAny :: Located AST.Query -> [Text] -> Bool
        queryRefsAny (L _ q) targets
            | null targets = False
            | otherwise =
                let active = case AST.queryWith q of
                        Nothing -> targets
                        Just (L _ w) ->
                            let shadowed =
                                    [ canonicalIdentText ctx IdentRelation (locValue (AST.cteName cte))
                                    | L _ cte <- AST.withCtes w
                                    ]
                             in filter (`notElem` shadowed) targets
                 in not (null active) && bodyRefsAny (AST.queryBody q) active

        bodyRefsAny :: Located AST.QueryBody -> [Text] -> Bool
        bodyRefsAny (L _ body) targets = case body of
            AST.QueryBodySelect core ->
                any (`tableRefRefsAny` targets) (maybe [] AST.fromItems (AST.selectFrom core))
            AST.QueryBodyFrom core ->
                any (`tableRefRefsAny` targets) (maybe [] AST.fromItems (AST.selectFrom core))
            AST.QueryBodyParen inner -> queryRefsAny inner targets
            AST.QueryBodySet _ _ left right ->
                bodyRefsAny left targets || bodyRefsAny right targets
            _ -> False
