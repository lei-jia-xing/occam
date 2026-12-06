-- | Traversal of nested statements and ordered merging of their facts.
module Occam.Frontend.Semantics.Nested (
    analyzeNested,
    mergeNested,
    isDmlStatement,
) where

import Data.Foldable qualified as Foldable
import Data.Function ((&))
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (AnalysisContext (..))
import Occam.Frontend.Semantics.Facts (
    appendFactBarriers,
    appendFactOps,
    appendFactPostTx,
    appendFactPreTx,
    appendFactSession,
 )
import Occam.Frontend.Span (Located (..))

-- | True for DML statements (@INSERT@, @UPDATE@, @DELETE@, @MERGE@).
isDmlStatement :: AST.Statement -> Bool
isDmlStatement = \case
    AST.StatementInsert _ -> True
    AST.StatementUpdate _ -> True
    AST.StatementDelete _ -> True
    AST.StatementDeleteHistory _ -> True
    AST.StatementMerge _ -> True
    _ -> False

-- | Analyze outermost nested DML statements inside an AST subtree.
analyzeNested ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    Bool ->
    AST.Statement ->
    [Core.SemanticFacts]
analyzeNested analyzeStmt ctx skipRoot rootStmt =
    collectStmt skipRoot (0 :: Int) [] rootStmt
        & reverse
    where
        childCtx = ctx {ctxColumnIR = False, ctxSyntaxEdits = False}

        collectInsert :: Int -> [Core.SemanticFacts] -> AST.InsertStmt -> [Core.SemanticFacts]
        collectUpdate :: Int -> [Core.SemanticFacts] -> AST.UpdateStmt -> [Core.SemanticFacts]
        collectDelete :: Int -> [Core.SemanticFacts] -> AST.DeleteStmt -> [Core.SemanticFacts]
        collectMerge :: Int -> [Core.SemanticFacts] -> AST.MergeStmt -> [Core.SemanticFacts]
        collectQuery :: Int -> AST.Query -> [Core.SemanticFacts] -> [Core.SemanticFacts]
        collectFetch ::
            Int -> Maybe (Located AST.FetchClause) -> [Core.SemanticFacts] -> [Core.SemanticFacts]
        collectFrom :: Int -> AST.FromClause -> [Core.SemanticFacts] -> [Core.SemanticFacts]
        collectExpr :: Int -> AST.Expr -> [Core.SemanticFacts] -> [Core.SemanticFacts]

        collectStmt skip depth acc stmt
            | not skip && isDmlStatement stmt =
                collectStmtBody
                    (depth + 1)
                    (if depth == 0 then analyzeStmt childCtx stmt : acc else acc)
                    stmt
            | otherwise = collectStmtBody depth acc stmt

        collectStmtBody depth acc = \case
            AST.StatementQuery (L _ q) -> collectQuery depth q acc
            AST.StatementInsert (L _ ins) -> collectInsert depth acc ins
            AST.StatementUpdate (L _ upd) -> collectUpdate depth acc upd
            AST.StatementDelete (L _ del) -> collectDelete depth acc del
            AST.StatementDeleteHistory (L _ del) ->
                collectOptionalWith depth acc (AST.deleteHistoryWith del)
                    & maybe id (collectLocatedExpr depth) (AST.deleteHistoryCutoffExpr del)
            AST.StatementMerge (L _ m) -> collectMerge depth acc m
            AST.StatementCreate (L _ cr) -> collectCreate depth acc cr
            AST.StatementCopy (L _ cp) -> collectCopy depth acc cp
            AST.StatementSet (L _ st) -> collectSet depth acc st
            AST.StatementDo (L _ (AST.DoExprs es)) -> collectLocatedExprs depth es acc
            AST.StatementCall (L _ call) ->
                Foldable.foldl' (collectFunctionArg depth) acc (AST.callArgs call)
            AST.StatementDescribe (L _ desc) -> case AST.describeTarget desc of
                Just (AST.DescribeQuery (L _ q)) -> collectQuery depth q acc
                Just (AST.DescribeTableFunction (L _ fn)) -> collectFn depth fn acc
                _ -> acc
            AST.StatementVacuum (L _ vac) ->
                maybe acc (\e -> collectLocatedExpr depth e acc) (AST.vacuumInto vac)
            _ -> acc

        collectInsert depth acc ins =
            collectOptionalWith depth acc (AST.insertWith ins)
                & collectSettings depth (AST.insertSettings ins)
                & collectInsertSource depth ins
                & collectOnConflicts depth (AST.insertOnConflict ins)
                & maybe id (collectAssignments depth) (AST.insertOnDuplicate ins)
                & collectReturning depth (AST.insertReturning ins)

        collectInsertSource depth ins acc = case AST.insertSource ins of
            AST.InsertValues _ rows -> collectValueRows depth rows acc
            AST.InsertSet assigns -> collectAssignments depth assigns acc
            AST.InsertQuery (L _ q) -> collectQuery depth q acc
            AST.InsertDefaultValues -> acc
            AST.InsertFormat _ _ -> acc

        collectUpdate depth acc upd =
            collectOptionalWith depth acc (AST.updateWith upd)
                & collectFrom depth (AST.updateTargets upd)
                & collectAssignments depth (AST.updateAssignments upd)
                & maybe id (collectFrom depth) (AST.updateFrom upd)
                & collectLocatedExprs depth (AST.dmlFilterExpressions (AST.updateFilter upd))
                & collectOrderItems depth (AST.updateOrderBy upd)
                & maybe id (collectLimit depth . locValue) (AST.updateLimit upd)
                & collectReturning depth (AST.updateReturning upd)

        collectDelete depth acc del =
            collectOptionalWith depth acc (AST.deleteWith del)
                & maybe id (collectFrom depth) (AST.deleteFromTables del)
                & maybe id (collectFrom depth) (AST.deleteUsing del)
                & collectLocatedExprs depth (AST.dmlFilterExpressions (AST.deleteFilter del))
                & collectOrderItems depth (AST.deleteOrderBy del)
                & maybe id (collectLimit depth . locValue) (AST.deleteLimit del)
                & collectReturning depth (AST.deleteReturning del)

        collectMerge depth acc m =
            collectOptionalWith depth acc (AST.mergeWith m)
                & collectTableRef depth (locValue (AST.mergeSource m))
                & collectLocatedExpr depth (AST.mergeOn m)
                & collectMergeClauses depth (AST.mergeClauses m)
                & collectReturning depth (AST.mergeReturning m)

        collectCreate depth acc cr = case locValue (AST.createObject cr) of
            AST.CreateTableObject ct ->
                maybe acc (\query -> collectQuery depth (locValue query) acc) (AST.createTableAs ct)
            AST.CreateViewObject cv ->
                case AST.createViewBody cv of
                    AST.ViewBodyQuery (L _ q) -> collectQuery depth q acc
                    AST.ViewBodyOpaque _ -> acc
            AST.CreatePolicyObject cp ->
                acc
                    & maybe id (collectLocatedExpr depth) (AST.createPolicyUsing cp)
                    & maybe id (collectLocatedExpr depth) (AST.createPolicyWithCheck cp)
            _ -> acc

        collectCopy depth acc cp = case AST.copySource cp of
            AST.CopySourceQuery (L _ q) -> collectQuery depth q acc
            _ -> acc

        collectSet depth acc st =
            Foldable.foldl' (collectSetItem depth) acc (AST.setItems st)

        collectSetItem depth acc (L _ it) =
            collectLocatedExprs depth (AST.setItemValue it) acc

        collectOnConflicts depth clauses acc =
            Foldable.foldl' (\state (L _ clause) -> collectOnConflict depth clause state) acc clauses

        collectOnConflict depth occ acc =
            collectIndexKeyExprs depth (AST.onConflictKeys occ) acc
                & maybe id (collectLocatedExpr depth) (AST.onConflictWhere occ)
                & collectOnConflictAction depth (AST.onConflictAction occ)

        collectIndexKeyExprs depth keys acc =
            Foldable.foldl'
                (\state (L _ kp) -> collectExpr depth (locValue (AST.indexKeyExpr kp)) state)
                acc
                keys

        collectOnConflictAction depth action acc = case action of
            AST.OnConflictDoNothing -> acc
            AST.OnConflictDoUpdate assigns mWhere ->
                collectAssignments depth assigns acc
                    & maybe id (collectLocatedExpr depth) mWhere

        collectMergeClauses depth clauses acc =
            Foldable.foldl' (collectMergeClause depth) acc clauses

        collectMergeClause depth acc (L _ cl) =
            maybe acc (\expr -> collectLocatedExpr depth expr acc) (AST.mergeClauseCondition cl)
                & collectMergeAction depth (AST.mergeClauseAction cl)

        collectMergeAction depth action acc = case action of
            AST.MergeUpdate assigns -> collectAssignments depth assigns acc
            AST.MergeInsert _ exprs -> collectLocatedExprs depth exprs acc
            _ -> acc

        collectOptionalWith depth acc =
            maybe acc (\withClause -> collectWith depth (locValue withClause) acc)

        collectWith depth withClause acc =
            Foldable.foldl'
                (\state (L _ cte) -> collectCteBody depth state (locValue (AST.cteBody cte)))
                acc
                (AST.withCtes withClause)

        collectCteBody depth acc = \case
            AST.CteQuery (L _ q) -> collectQuery depth q acc
            AST.CteStatement (L _ s) -> collectStmt False depth acc s

        collectQuery depth q acc =
            collectOptionalWith depth acc (AST.queryWith q)
                & collectQueryBody depth (locValue (AST.queryBody q))
                & collectLocatedExprs depth (AST.queryOrderExpressions q)
                & maybe id (collectLimit depth . locValue) (AST.queryLimit q)
                & maybe id (collectLimitBy depth . locValue) (AST.queryLimitBy q)
                & maybe id (collectLocatedExpr depth . AST.offsetCount . locValue) (AST.queryOffset q)
                & collectFetch depth (AST.queryFetch q)
                & maybe id (collectSettings depth . locValue) (AST.querySettings q)

        collectLimitBy depth lb acc =
            collectLimit depth (locValue (AST.limitByLimit lb)) acc
                & maybe id (collectLocatedExpr depth . AST.offsetCount . locValue) (AST.limitByOffset lb)
                & collectLocatedExprs depth (AST.limitByExprs lb)

        collectFetch depth mFetch acc = case mFetch of
            Nothing -> acc
            Just (L _ fetch) -> maybe acc (\expr -> collectLocatedExpr depth expr acc) (AST.fetchCount fetch)

        collectSettings depth settings acc =
            Foldable.foldl'
                (\state (L _ si) -> collectExpr depth (locValue (AST.settingValue si)) state)
                acc
                settings

        collectLimit depth lim acc =
            collectLocatedExpr depth (AST.limitFirst lim) acc
                & maybe id (collectLocatedExpr depth) (AST.limitSecond lim)

        collectQueryBody depth body acc = case body of
            AST.QueryBodySelect sc -> collectSelect depth sc acc
            AST.QueryBodyFrom sc -> collectSelect depth sc acc
            AST.QueryBodySet _ _ (L _ l) (L _ r) ->
                collectQueryBody depth l acc
                    & collectQueryBody depth r
            AST.QueryBodyValues rows -> collectValueRows depth rows acc
            AST.QueryBodyTable _ _ -> acc
            AST.QueryBodyParen (L _ iq) -> collectQuery depth iq acc

        collectSelect depth sc acc =
            collectDistinctOn depth acc (AST.selectQuantifier sc)
                & collectSelectItemExprs depth (AST.selectItems sc)
                & maybe id (collectFrom depth) (AST.selectFrom sc)
                & maybe id (collectNestedLocatedExpr depth) (AST.selectPrewhere sc)
                & maybe id (collectLocatedExpr depth) (AST.selectWhere sc)
                & collectGroupBys depth (AST.selectGroupBy sc)
                & maybe id (collectLocatedExpr depth) (AST.selectHaving sc)
                & collectWindowDefs depth (AST.selectWindows sc)
                & maybe id (collectNestedLocatedExpr depth) (AST.selectQualify sc)

        collectDistinctOn depth acc = \case
            AST.SelectDistinctOn exprs -> collectLocatedExprs depth exprs acc
            _ -> acc

        collectSelectItemExprs depth items acc =
            Foldable.foldl'
                (\state (L _ si) -> collectExpr depth (locValue (AST.selectItemExpr si)) state)
                acc
                items

        collectReturning = collectSelectItemExprs

        collectWindowDefs depth windows acc =
            Foldable.foldl'
                (\state (L _ wd) -> collectWindow depth (AST.windowDefSpec wd) state)
                acc
                windows

        collectGroupBy depth acc (L _ item) = case item of
            AST.GroupByExpr (L _ e) -> collectExpr depth e acc
            AST.GroupByDirected (L _ e) _ -> collectExpr depth e acc
            AST.GroupByParens xs -> Foldable.foldl' (collectGroupBy depth) acc xs
            AST.GroupByGroupingSets xs -> Foldable.foldl' (collectGroupBy depth) acc xs
            AST.GroupByRollup xs -> Foldable.foldl' (collectGroupBy depth) acc xs
            AST.GroupByCube xs -> Foldable.foldl' (collectGroupBy depth) acc xs

        collectGroupBys depth items acc =
            Foldable.foldl' (collectGroupBy depth) acc items

        collectFrom depth (AST.FromClause refs) acc =
            Foldable.foldl' (\acc' (L _ tr) -> collectTableRef depth tr acc') acc refs

        collectTableRef depth tr acc =
            collectTableSource depth acc (locValue (AST.tableRefSource tr))
                & maybe id (collectSample depth . locValue) (AST.tableRefSample tr)
                & collectLocatedExprs depth (AST.tableRefSystemTimeExpressions tr)
                & collectJoins depth (AST.tableRefJoins tr)

        collectTableSource depth acc = \case
            AST.TableSourceName _ -> acc
            AST.TableSourceSubquery (L _ q) -> collectQuery depth q acc
            AST.TableSourceValues rows -> collectValueRows depth rows acc
            AST.TableSourceFunction (L _ fn) -> collectFn depth fn acc
            AST.TableSourceRowsFrom items ->
                Foldable.foldl' (\a -> flip (collectFn depth . locValue . AST.rowsFromCall . locValue) a) acc items
            AST.TableSourceSpecialFunc _ exprs -> collectLocatedExprs depth exprs acc
            AST.TableSourceParens fc -> collectFrom depth fc acc
            AST.TableSourceLateral (L _ inner) -> collectTableSource depth acc inner

        collectSample depth smp acc =
            collectLocatedExprs depth (AST.tableSampleExpressions smp) acc

        collectJoin depth acc (L _ j) =
            collectJoinTarget depth acc (AST.joinTarget j)
                & collectJoinConstraint depth (AST.joinConstraint j)

        collectJoins depth joins acc =
            Foldable.foldl' (collectJoin depth) acc joins

        collectJoinTarget depth acc = \case
            AST.JoinTargetTable (L _ tr) -> collectTableRef depth tr acc
            AST.JoinTargetArray items ->
                Foldable.foldl'
                    (\acc' (L _ it) -> collectExpr depth (locValue (AST.arrayJoinExpr it)) acc')
                    acc
                    items

        collectJoinConstraint depth constraint acc = case constraint of
            Just (AST.JoinOn (L _ e)) -> collectExpr depth e acc
            _ -> acc

        collectFn depth fn acc =
            Foldable.foldl' (collectFunctionArg depth) acc (AST.functionParamArgs fn ++ AST.functionArgs fn)
                & collectOrderItems depth (AST.functionOrderBy fn)
                & collectOrderItems depth (AST.functionWithinGroup fn)
                & maybe id (collectLocatedExpr depth) (AST.functionFilter fn)
                & collectWindowRef depth (AST.functionOver fn)

        collectFunctionArg depth acc (L _ arg) = case arg of
            AST.FunctionArgExpr (L _ e) -> collectExpr depth e acc
            AST.FunctionArgNamed _ (L _ e) -> collectExpr depth e acc
            AST.FunctionArgVariadic (L _ e) -> collectExpr depth e acc
            AST.FunctionArgNulls (L _ e) _ -> collectExpr depth e acc
            AST.FunctionArgStar -> acc

        collectWindowRef depth ref acc = case ref of
            Just (AST.WindowRefSpec spec) -> collectWindow depth spec acc
            _ -> acc

        collectWindow depth spec acc =
            collectLocatedExprs depth (AST.windowPartitionBy spec) acc
                & collectOrderItems depth (AST.windowOrderBy spec)
                & collectWindowFrame depth (AST.windowFrame spec)

        collectWindowFrame depth mFrame acc = case mFrame of
            Nothing -> acc
            Just frame ->
                collectBound depth (AST.windowFrameStart frame) acc
                    & maybe id (collectBound depth) (AST.windowFrameEnd frame)

        collectBound depth bound acc = case bound of
            AST.BoundPreceding (L _ e) -> collectExpr depth e acc
            AST.BoundFollowing (L _ e) -> collectExpr depth e acc
            _ -> acc

        collectLocatedExpr depth = collectExpr depth . locValue
        collectNestedLocatedExpr depth = collectExpr depth . locValue . locValue
        collectLocatedExprs depth exprs acc =
            Foldable.foldl' (\state (L _ e) -> collectExpr depth e state) acc exprs
        collectValueRows depth rows acc =
            Foldable.foldl' (flip (collectLocatedExprs depth)) acc rows
        collectAssignments depth assignments acc =
            Foldable.foldl'
                (\state (L _ asgn) -> collectLocatedExprs depth (AST.assignmentExpressions asgn) state)
                acc
                assignments
        collectOrderItems depth items acc =
            Foldable.foldl'
                (\state (L _ oi) -> collectExpr depth (locValue (AST.orderExpr oi)) state)
                acc
                items

        collectExpr depth expr acc = case expr of
            AST.ExprUnary _ (L _ e) -> collectExpr depth e acc
            AST.ExprBinary _ (L _ l) (L _ r) ->
                collectExpr depth l acc
                    & collectExpr depth r
            AST.ExprCast _ (L _ e) _ -> collectExpr depth e acc
            AST.ExprCastExpr (L _ e1) (L _ e2) ->
                collectExpr depth e1 acc
                    & collectExpr depth e2
            AST.ExprLambda _ (L _ e) -> collectExpr depth e acc
            AST.ExprSubscript (L _ e) m1 m2 ->
                collectExpr depth e acc
                    & maybe id (collectLocatedExpr depth) m1
                    & maybe id (collectLocatedExpr depth) m2
            AST.ExprField (L _ e) _ -> collectExpr depth e acc
            AST.ExprFieldIndex (L _ e) _ -> collectExpr depth e acc
            AST.ExprFieldStar (L _ e) -> collectExpr depth e acc
            AST.ExprCall (L _ fn) -> collectFn depth fn acc
            AST.ExprIsNormalized _ _ (L _ e) -> collectExpr depth e acc
            AST.ExprSpecialFunc sc ->
                collectLocatedExprs depth (AST.specialFuncExprs sc) acc
                    & collectOrderItems depth (AST.specialFuncOrderBy sc)
                    & maybe id (collectLocatedExpr depth) (AST.specialFuncFilter sc)
                    & collectWindowRef depth (AST.specialFuncOver sc)
            AST.ExprCase caseExpr -> collectCase depth caseExpr acc
            AST.ExprExists (L _ q) -> collectQuery depth q acc
            AST.ExprIsNull _ (L _ e) -> collectExpr depth e acc
            AST.ExprIsTrue _ (L _ e) -> collectExpr depth e acc
            AST.ExprIsFalse _ (L _ e) -> collectExpr depth e acc
            AST.ExprIsUnknown _ (L _ e) -> collectExpr depth e acc
            AST.ExprIsDistinct _ (L _ l) (L _ r) ->
                collectExpr depth l acc
                    & collectExpr depth r
            AST.ExprBetween _ (L _ e) (L _ l) (L _ h) ->
                collectExpr depth e acc
                    & collectExpr depth l
                    & collectExpr depth h
            AST.ExprInList _ (L _ e) xs ->
                collectExpr depth e acc
                    & collectLocatedExprs depth xs
            AST.ExprInSubquery _ (L _ e) (L _ q) ->
                collectExpr depth e acc
                    & collectQuery depth q
            AST.ExprLike _ _ (L _ e) (L _ pat) mEsc ->
                collectExpr depth e acc
                    & collectExpr depth pat
                    & maybe id (collectLocatedExpr depth) mEsc
            AST.ExprQuantified _ _ (L _ l) (L _ r) ->
                collectExpr depth l acc
                    & collectExpr depth r
            AST.ExprArray xs -> collectLocatedExprs depth xs acc
            AST.ExprStruct pairs ->
                Foldable.foldl'
                    (\acc' (L _ k, L _ v) -> collectExpr depth v (collectExpr depth k acc'))
                    acc
                    pairs
            AST.ExprTuple xs -> collectLocatedExprs depth xs acc
            AST.ExprSubquery (L _ q) -> collectQuery depth q acc
            AST.ExprParen (L _ e) -> collectExpr depth e acc
            AST.ExprCollate (L _ e) _ -> collectExpr depth e acc
            AST.ExprInterval (L _ e) _ -> collectExpr depth e acc
            AST.ExprWildcardModifier base _ repls ->
                foldr
                    (\(e, _) a -> collectLocatedExpr depth e a)
                    (collectLocatedExpr depth base acc)
                    repls
            AST.ExprWildcardApply base fn _ ->
                collectLocatedExpr depth fn (collectLocatedExpr depth base acc)
            AST.ExprListComprehension body _ listExpr mCond ->
                collectLocatedExpr
                    depth
                    body
                    (collectLocatedExpr depth listExpr (maybe acc (\c -> collectLocatedExpr depth c acc) mCond))
            _ -> acc

        collectCase depth (AST.CaseExpr mOp whens mElse) acc =
            maybe acc (\expr -> collectLocatedExpr depth expr acc) mOp
                & collectCaseWhens depth whens
                & maybe id (collectLocatedExpr depth) mElse

        collectCaseWhens depth whens acc =
            Foldable.foldl'
                ( \state (L _ condition, L _ result) ->
                    collectExpr depth result (collectExpr depth condition state)
                )
                acc
                whens

-- | Merge nested DML facts into the enclosing statement's facts in source order.
mergeNested :: Core.SemanticFacts -> [Core.SemanticFacts] -> Core.SemanticFacts
mergeNested = Foldable.foldl' step
    where
        step acc nested =
            acc
                { Core.factReadsSessionConfig = Core.factReadsSessionConfig acc || Core.factReadsSessionConfig nested
                }
                & appendFactOps (Core.factOps nested)
                & appendFactSession (Core.factSession nested)
                & appendFactPreTx (Core.factPreTx nested)
                & appendFactPostTx (Core.factPostTx nested)
                & appendFactBarriers
                    (filter (not . isDupUserVar (Core.factBarriers acc)) (Core.factBarriers nested))
        isDupUserVar existing b = case Core.barrierScope b of
            Core.UserVariableScope name ->
                any (\ex -> Core.barrierScope ex == Core.UserVariableScope name) existing
            _ -> False
