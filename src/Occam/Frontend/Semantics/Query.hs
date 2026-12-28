-- | Scoped query traversal, alias/CTE resolution, read modes, and view lineage.
module Occam.Frontend.Semantics.Query (
    CteScope (..),
    AliasScope (..),
    RelationUse (..),
    relIsCte,
    WholeRowUse (..),
    VisitorState (..),
    TableSource (..),
    runAnalysisVisitor,
    visitorViewReadEffects,
    visitorDuckSequenceReadEffects,
    visitorReadsCatalog,
    defaultMacroCalls,
    storedColumnReads,
    visitorRelations,
    visitorFieldCandidates,
    visitorExactColumnRefs,
    visitorReads,
    visitorViewSources,
    visitorTypeNames,
    updateVisitorReads,
    hasUnmodeledRelation,
    addUnmodeledBarriers,
    relationVisible,
    relationQualifierMatches,
    relationWholeRow,
    relationColumns,
    selectOutputColumns,
    queryBodyOutputColumns,
    queryOutputColumns,
    queryOutputTypeBindings,
    classifyQueryReadMode,
    provesConstantRowProjection,
    selectIntoDefinition,
    isMySqlUserVarSelectInto,
    extractViewLineage,
    tableFactorSource,
    tableWithJoinsSources,
    updateTargetItems,
    fromSources,
    findSource,
    sourceFromName,
) where

import Control.Monad (
    filterM,
    foldM_,
    forM_,
    guard,
    unless,
    when,
 )
import Control.Monad.Trans.State.Strict (
    execState,
    gets,
    modify',
 )
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum)
import Data.Foldable as Foldable (
    traverse_,
 )
import Data.Functor (($>))

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (
    catMaybes,
    fromMaybe,
    isJust,
    isNothing,
    listToMaybe,
    mapMaybe,
    maybeToList,
 )

import Data.Sequence qualified as Seq
import Data.Set qualified as Set

import Data.Text (Text)
import Data.Text qualified as T

import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    canonicalIdentText,
    clickHouseFunctionName,
    foldIdentText,
    indexOwnerRef,
    isVariableIdent,
    literalRelationName,
    nameParts,
    relationFromParts,
    relationRef,
    splitIdentifierList,
    unquoteNamePart,
 )
import Occam.Frontend.Lexer (LiteralKind (LitNumber, LitString), asciiEqCI)
import Occam.Frontend.Semantics.Builtin (
    catalogSource,
    isExternalIOTableFuncInCtx,
    isNiladicBuiltinName,
    isPureDeterministicCallInCtx,
    isSpecialFuncPureDeterministic,
    isTableGeneratorNameInCtx,
    isUnmodifiedCall,
    readsStorageInCtx,
 )

import Occam.Frontend.Semantics.Expr (
    ProjectionStar (..),
    collectExprColParts,
    columnSelector,
    exprColumns,
    hasInputOrderObservingCall,
    hasSQLiteBareAggregateRow,
    hasSQLiteBareGroupedRow,
    hasSQLiteEagerSumOrder,
    hasUnknownSQLiteKeyCollation,
    isBinaryTextCollation,
    isExpandingProjection,
    isRowInvariantScalar,
    localBareColumnNames,
    localRepresentativeArguments,
    orderStars,
    outerCollation,
    projectionStar,
    rawValueCollation,
    rawValueColumnName,
    selectStars,
    sqliteBooleanInput,
 )
import Occam.Frontend.Semantics.Nested (isDmlStatement)
import Occam.Frontend.Semantics.Pure (
    decodeStringLiteral,
    extractPathsFromFunctionArgs,
    hasPostgreSQLPartialConflict,
    isEmptyClickHouseTuple,
    isNonNullScalarLiteral,
    isOrderInsensitiveCountExpr,
    mysqlLastInsertIdVariable,
    mysqlSessionVariable,
    parseSysVarName,
    typeNameCoreRefs,
 )
import Occam.Frontend.Semantics.Sequence (
    SequenceState (seqIgnoredRoots, seqReads, seqWrites),
    inIgnoredFunctionRoot,
    initialSequenceState,
    isPostgresObjectCast,
    recordSequenceExpr,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))

import Occam.Parser.Dialect (
    DialectProfile (dialectSemantics),
    SemanticsProfile (semSequenceTransactional),
 )
import Occam.Parser.Types (SQLDialect (..))

import Occam.Frontend.Semantics.Query.Columns
import Occam.Frontend.Semantics.Query.Lineage
import Occam.Frontend.Semantics.Query.Relations
import Occam.Frontend.Semantics.Query.State
import Occam.Frontend.Semantics.Query.Types

-- Reuse the normal expression visitor: calls inside casts, operators, and
-- arguments are still part of the default bound for this one column.
defaultMacroCalls :: AnalysisContext -> Located AST.Expr -> [Core.DuckMacroCall]
defaultMacroCalls ctx expr
    | ctxDialect ctx == DuckDB && not (Set.null (ctxDuckMacroNames ctx)) =
        vsDuckMacroCalls (execState (visitLocatedExpr expr) (initialVisitorState ctx False [] [] Nothing))
    | otherwise = []

-- Stored expressions bind during DDL but observe their inputs when evaluated.
storedColumnReads :: AnalysisContext -> Located AST.Expr -> Set.Set Core.ColumnReadInput
storedColumnReads ctx expr
    | ctxDialect ctx `elem` [ClickHouse, DuckDB] =
        let sequences = if ctxDialect ctx == DuckDB then Just (initialSequenceState []) else Nothing
            visitor = execState (visitLocatedExpr expr) (initialVisitorState ctx False [] [] sequences)
            stored =
                visitorViewReadEffects visitor []
                    `Set.union` Set.fromList (map Core.ObserveStoredRelation (vsImplicitRelationReads visitor))
                    `Set.union` visitorDuckSequenceReadEffects visitor
         in Set.map Core.StoredObservation stored
                `Set.union` Set.fromList (map Core.LocalColumn (exprColumns ctx (locValue expr)))
    | otherwise = Set.empty

-- | Run the scoped AST visitor over a top-level statement.
runAnalysisVisitor ::
    AnalysisContext ->
    Bool ->
    [ByteSpan] ->
    [ByteSpan] ->
    Maybe SequenceState ->
    AST.Statement ->
    VisitorState
runAnalysisVisitor ctx gateNestedDml ignoredFnRoots ignoredVarSpans mSeq stmt =
    let st =
            execState
                visitOutputStatement
                (initialVisitorState ctx gateNestedDml ignoredFnRoots ignoredVarSpans mSeq)
     in st
            { vsRelations = reverse (vsRelations st)
            , vsColumns = reverse (vsColumns st)
            , vsExactColumns = reverse (vsExactColumns st)
            , vsNiladicColumns = reverse (vsNiladicColumns st)
            , vsWholeRows = reverse (vsWholeRows st)
            , vsUserVars = reverse (vsUserVars st)
            , vsTypeNames = reverse (vsTypeNames st)
            , vsUnmodeledRelationSpans = reverse (vsUnmodeledRelationSpans st)
            }
    where
        visitOutputStatement = do
            visitStatement stmt
            -- The standalone result exposes the sequence of sorted
            -- peers even without a page. An internal sort is observed
            -- only by its own page or an existing ordered consumer.
            case stmt of
                AST.StatementQuery (L _ q) -> observeVisibleOrder q
                _ -> pure ()
        observeVisibleOrder q
            | isJust (AST.queryOrderBy q)
            , null (AST.queryLimitExpressions q) =
                recordRowOrderInputs ResultSequence ctx q
            | ctxDialect ctx == DuckDB
            , bareResultQueryTail q
            , AST.QueryBodyParen (L _ inner) <- locValue (AST.queryBody q) =
                observeVisibleOrder inner
            | otherwise = pure ()

visitStatement :: AST.Statement -> VisitM ()
visitStatement stmt = do
    depth <- gets vsStatementDepth
    gate <- gets vsGateNestedDml
    let nestedDml = depth > 0 && isDmlStatement stmt
    modify' \s ->
        s
            { vsStatementDepth = depth + 1
            , vsNestedDmlDepth = if nestedDml && gate then vsNestedDmlDepth s + 1 else vsNestedDmlDepth s
            }
    visitStatementBody stmt
    modify' \s ->
        s
            { vsNestedDmlDepth =
                if gate && depth > 0 && isDmlStatement stmt
                    then max 0 (vsNestedDmlDepth s - 1)
                    else vsNestedDmlDepth s
            , vsStatementDepth = max 0 (vsStatementDepth s - 1)
            }

visitStatementBody :: AST.Statement -> VisitM ()
visitStatementBody = \case
    AST.StatementQuery (L _ q) -> visitQuery q
    AST.StatementExecute (L _ ex) -> do
        dialect <- gets (ctxDialect . vsContext)
        when (dialect == DuckDB) (traverse_ visitLocatedExpr (AST.executeArgs ex))
    AST.StatementPivot (L _ piv) -> visitPivot piv
    AST.StatementInsert (L _ ins) -> visitInsert ins
    AST.StatementUpdate (L _ upd) -> visitUpdate upd
    AST.StatementDelete (L _ del) -> visitDelete del
    AST.StatementDeleteHistory (L _ del) -> visitDeleteHistory del
    AST.StatementMerge (L _ m) -> visitMerge m
    AST.StatementCreate (L _ cr) -> visitCreate cr
    AST.StatementAlter (L _ alt) -> visitAlter alt
    AST.StatementSet (L _ setStmt) -> visitSet setStmt
    AST.StatementCopy (L _ cp) -> case AST.copySource cp of
        AST.CopySourceQuery (L _ q) -> visitQuery q
        AST.CopySourceTable _ _ -> pure ()
    AST.StatementExplain (L _ ex) -> visitStatement (locValue (AST.explainStatement ex))
    AST.StatementVacuum (L _ vac) -> traverse_ visitLocatedExpr (AST.vacuumInto vac)
    AST.StatementOptimize (L _ opt) -> traverse_ visitLocatedExpr (AST.optimizePartitionExpr opt)
    AST.StatementDo (L _ (AST.DoExprs es)) -> traverse_ visitLocatedExpr es
    AST.StatementCall (L _ call) -> traverse_ visitFunctionArg (AST.callArgs call)
    AST.StatementDescribe (L _ desc) -> forM_ (AST.describeTarget desc) \case
        AST.DescribeQuery (L _ q) -> visitQuery q
        AST.DescribeRelation (L sp name) -> do
            ctx <- gets vsContext
            recordRelationWith (relationRef ctx name) sp 0 Nothing False
        AST.DescribeTableFunction fn@(L sp _) ->
            visitLocatedExpr (L sp (AST.ExprCall fn))
    _ -> pure ()

visitInsert :: AST.InsertStmt -> VisitM ()
visitInsert ins = withDmlWithClause (AST.insertWith ins) do
    ctx <- gets vsContext
    let target@(L tblSpan tblName) = AST.insertTable ins
        partialConflict = hasPostgreSQLPartialConflict ctx (AST.insertConflictAssignments ins)
        bindTarget = partialConflict || (ctxDialect ctx == PostgreSQL && not (null (AST.insertReturning ins)))
    unless bindTarget $
        recordRelationWith (relationRef ctx tblName) tblSpan 0 Nothing False
    traverse_ (visitLocatedExpr . AST.settingValue . locValue) (AST.insertSettings ins)
    case AST.insertSource ins of
        AST.InsertValues _ rows -> traverse_ (traverse_ visitLocatedExpr) rows
        AST.InsertSet assigns -> traverse_ visitAssignment assigns
        AST.InsertQuery (L _ q)
            | ctxDialect ctx `elem` [SQLite, DuckDB] -> visitOrderObservingQuery ctx q
            | otherwise -> visitQuery q
        AST.InsertDefaultValues -> pure ()
        AST.InsertFormat _ _ -> pure ()
    -- Keep the target alias in a sibling scope, not the parent of
    -- the source query. Alias lookup happens after the entire visit:
    -- INSERT INTO t AS q SELECT k,q.v FROM q RETURNING q.y must bind
    -- the first q to the source and the second to the inserted row.
    let withTarget body
            | not bindTarget = body
            | otherwise = do
                parent <- currentAliasScope
                withLocalBindings parent \_ -> do
                    nested <- gets vsNestedDmlDepth
                    when (nested == 0) $
                        recordNamedRelation PostgreSQLWriteTarget 0 False (AST.insertAlias ins) target
                    body
    withTarget do
        forM_ (AST.insertOnConflict ins) \(L _ occ) -> do
            traverse_ visitIndexKey (AST.onConflictKeys occ)
            traverse_ visitIndexExpr (AST.onConflictWhere occ)
            case AST.onConflictAction occ of
                AST.OnConflictDoNothing -> pure ()
                AST.OnConflictDoUpdate assigns mWhere -> do
                    traverse_ visitAssignment assigns
                    traverse_ visitLocatedExpr mWhere
        forM_ (AST.insertOnDuplicate ins) $
            traverse_ visitAssignment
        visitReturning (Just target) (AST.insertReturningAliases ins) (AST.insertReturning ins)

-- The old-row interpretation discussed in visitLocatedExpr applies only
-- to executable expressions within the assignment target, not its RHS.
visitAssignment :: Located AST.Assignment -> VisitM ()
visitAssignment (L _ assignment) = do
    case AST.assignmentTargetExpressions assignment of
        [] -> pure ()
        bounds -> do
            outer <- gets vsInsideAssignmentTarget
            modify' (\s -> s {vsInsideAssignmentTarget = True})
            traverse_ visitLocatedExpr bounds
            modify' (\s -> s {vsInsideAssignmentTarget = outer})
    visitLocatedExpr (AST.assignValue assignment)

visitUpdate :: AST.UpdateStmt -> VisitM ()
visitUpdate upd = withDmlWithClause (AST.updateWith upd) do
    dialect <- gets (ctxDialect . vsContext)
    if dialect == PostgreSQL
        then traverse_ (visitPostgreSQLUpdateTarget . locValue) (AST.fromItems (AST.updateTargets upd))
        else visitFromClause (AST.updateTargets upd)
    traverse_
        visitAssignment
        (AST.updateAssignments upd)
    forM_ (AST.updateFrom upd) \from -> do
        visitFromClause from
        -- SQLite and DuckDB choose one source row if a target
        -- matches more than one. The direct target is not that source.
        when (dialect `elem` [SQLite, DuckDB]) $
            recordScanOrderInputs (map locSpan (AST.fromItems from))
    traverse_ visitLocatedExpr (AST.dmlFilterExpressions (AST.updateFilter upd))
    traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.updateOrderBy upd)
    forM_ (AST.updateLimit upd) \(L _ lim) -> do
        visitLocatedExpr (AST.limitFirst lim)
        traverse_ visitLocatedExpr (AST.limitSecond lim)
    let target = do
            L _ table <- listToMaybe (updateTargetItems (AST.updateTargets upd))
            case locValue (AST.tableRefSource table) of
                AST.TableSourceName name -> Just name
                _ -> Nothing
    -- RETURNING can expose DuckDB's target traversal as well as
    -- the chosen source value. Mark the actual target name, not the FROM span.
    when (dialect == DuckDB && isJust (AST.updateFrom upd) && not (null (AST.updateReturning upd))) $
        forM_ target (recordScanOrderInputs . pure . locSpan)
    visitReturning target (AST.updateReturningAliases upd) (AST.updateReturning upd)

visitPostgreSQLUpdateTarget :: AST.TableRef -> VisitM ()
visitPostgreSQLUpdateTarget target =
    case locValue (AST.tableRefSource target) of
        AST.TableSourceName name -> do
            nested <- gets vsNestedDmlDepth
            when (nested == 0) do
                factor <- nextFactor
                recordNamedRelation
                    PostgreSQLWriteTarget
                    factor
                    (AST.tableRefOnly target)
                    (AST.tableRefAlias target)
                    name
        _ -> visitTableRef target

visitDeleteHistory :: AST.DeleteHistoryStmt -> VisitM ()
visitDeleteHistory del = withDmlWithClause (AST.deleteHistoryWith del) do
    factor <- nextFactor
    recordNamedRelation
        LookupRelation
        factor
        False
        (AST.deleteHistoryAlias del)
        (AST.deleteHistoryTable del)
    traverse_ visitLocatedExpr (AST.deleteHistoryCutoffExpr del)

visitDelete :: AST.DeleteStmt -> VisitM ()
visitDelete del = withDmlWithClause (AST.deleteWith del) do
    ctx <- gets vsContext
    if null (AST.deleteTargets del)
        then do
            nested <- gets vsNestedDmlDepth
            when (nested == 0) do
                factorIdx <- nextFactor
                let L tblSpan tblName = AST.deleteTable del
                    mRef = relationRef ctx tblName
                    aliasTxt =
                        canonicalIdentText ctx IdentRelation . locValue . AST.aliasName . locValue <$> AST.deleteAlias del
                    targetParts = map Core.identText . Core.nameParts . Core.nameRefName <$> mRef
                    binding = if ctxDialect ctx == PostgreSQL then PostgreSQLWriteTarget else LookupRelation
                recordRelationUse binding mRef tblSpan factorIdx aliasTxt (AST.deleteOnly del)
                recordAliasOpt (AST.deleteAlias del) targetParts
        else forM_ (AST.deleteTargets del) \(L _ dt) -> do
            let L sp name = AST.deleteTargetName dt
            recordRelationWith (relationRef ctx name) sp 0 Nothing False
    recordIndexHint (locValue (AST.deleteTable del)) (AST.deleteIndexHint del)
    traverse_ visitFromClause (AST.deleteFromTables del)
    traverse_ visitFromClause (AST.deleteUsing del)
    traverse_ visitLocatedExpr (AST.dmlFilterExpressions (AST.deleteFilter del))
    traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.deleteOrderBy del)
    forM_ (AST.deleteLimit del) \(L _ lim) -> do
        visitLocatedExpr (AST.limitFirst lim)
        traverse_ visitLocatedExpr (AST.limitSecond lim)
    visitReturning
        (Just (AST.deleteTable del))
        (AST.deleteReturningAliases del)
        (AST.deleteReturning del)

visitMerge :: AST.MergeStmt -> VisitM ()
visitMerge m = withDmlWithClause (AST.mergeWith m) do
    ctx <- gets vsContext
    nested <- gets vsNestedDmlDepth
    when (nested == 0) do
        factorIdx <- nextFactor
        let binding = if ctxDialect ctx == PostgreSQL then PostgreSQLWriteTarget else LookupRelation
        recordNamedRelation binding factorIdx (AST.mergeOnly m) (AST.mergeTargetAlias m) (AST.mergeTarget m)
    visitTableRef (locValue (AST.mergeSource m))
    -- DuckDB 2.0.1 can use one source row for a repeated matched
    -- UPDATE. RETURNING can independently expose target traversal.
    let clauses = map locValue (AST.mergeClauses m)
        implicitInsert cl = case AST.mergeClauseAction cl of
            AST.MergeInsertByName _ -> True
            AST.MergeInsertByPosition _ -> True
            AST.MergeInsertFrom {} -> True
            _ -> False
        observesTarget =
            not (null (AST.mergeReturning m))
                || any (\cl -> implicitInsert cl && AST.mergeClauseMatched cl) clauses
    -- Input order assigns sequence defaults to specific inserted rows.
    when (ctxDialect ctx == DuckDB && any (\cl -> matchedUpdate cl || implicitInsert cl) clauses) $
        recordScanOrderInputs
            (locSpan (AST.mergeSource m) : [locSpan (AST.mergeTarget m) | observesTarget])
    case AST.mergeMatch m of
        AST.MergeOn predicate -> visitLocatedExpr predicate
        AST.MergeUsing cols -> when (nested == 0) (recordUnqualifiedMatchKeys cols)
    forM_ (AST.mergeClauses m) \(L _ cl) -> do
        traverse_ visitLocatedExpr (AST.mergeClauseCondition cl)
        case AST.mergeClauseAction cl of
            AST.MergeUpdate assigns -> traverse_ visitAssignment assigns
            AST.MergeUpdateByName _ -> pure ()
            AST.MergeInsertByName _ -> pure ()
            AST.MergeUpdateByPosition _ -> pure ()
            AST.MergeUpdateFrom {} -> pure ()
            AST.MergeInsertByPosition _ -> pure ()
            AST.MergeInsertFrom {} -> pure ()
            AST.MergeInsert _ exprs -> traverse_ visitLocatedExpr exprs
            AST.MergeInsertDefaultValues -> pure ()
            AST.MergeDelete -> pure ()
            AST.MergeDoNothing -> pure ()
    visitReturning
        (Just (AST.mergeTarget m))
        (AST.mergeReturningAliases m)
        (AST.mergeReturning m)
    where
        matchedUpdate cl
            | AST.MergeUpdate _ <- AST.mergeClauseAction cl = AST.mergeClauseMatched cl
            | AST.MergeUpdateByName _ <- AST.mergeClauseAction cl = AST.mergeClauseMatched cl
            | AST.MergeUpdateByPosition _ <- AST.mergeClauseAction cl = AST.mergeClauseMatched cl
            | AST.MergeUpdateFrom {} <- AST.mergeClauseAction cl = AST.mergeClauseMatched cl
            | otherwise = False

visitReturning ::
    Maybe (Located AST.Name) -> [Located AST.ReturningAlias] -> [Located AST.SelectItem] -> VisitM ()
visitReturning _ _ [] = pure ()
visitReturning target aliases items = do
    ctx <- gets vsContext
    nested <- gets vsNestedDmlDepth
    -- PostgreSQL's bare star includes FROM/USING rows. Record it in
    -- the statement scope, before entering a RETURNING WITH alias scope.
    -- DuckDB and SQLite project only the target, even on joined writes.
    when (nested == 0) $ forM_ items \(L _ item) ->
        case projectionStar (ctxDialect ctx) (locValue (AST.selectItemExpr item)) of
            Just StarAll | ctxDialect ctx == PostgreSQL -> recordStars ctx [StarAll]
            Just StarAll -> recordTarget
            Just (StarQualified _) | ctxDialect ctx == DuckDB -> recordTarget
            -- PostgreSQL's recordStar is a no-op for qualified stars;
            -- its general expression visitor records composite rows below.
            Just star@(StarQualified _) -> recordStars ctx [star]
            _ -> pure ()
    case (ctxDialect ctx, target) of
        (PostgreSQL, Just (L sp _))
            | nested == 0 ->
                withReturningImages ctx sp aliases visitItems
        _ -> visitItems
    where
        recordTarget = forM_ target \(L sp _) ->
            modify' (\s -> s {vsWholeRows = WholeRowSource sp : vsWholeRows s})
        visitItems = traverse_ (visitLocatedExpr . AST.selectItemExpr . locValue) items

-- PostgreSQL only exposes row images within RETURNING. Explicit names
-- replace the corresponding default. Existing bindings hide defaults.
withReturningImages ::
    AnalysisContext -> ByteSpan -> [Located AST.ReturningAlias] -> VisitM () -> VisitM ()
withReturningImages ctx sp aliases action = do
    parent <- currentAliasScope
    existing <- gets vsAliases
    relations <- gets vsRelations
    let bound name =
            isJust (resolveAlias name parent existing)
                || or
                    [ relationQualifierMatches ref u [name] parent existing
                    | u <- relations
                    , relScope u == parent
                    , Just ref <- [relName u]
                    ]
        image name [] = [name | not (bound name)]
        image _ (n : _) = [canonicalIdentText ctx IdentRelation (locValue n)]
        old = image "old" [n | L _ (AST.ReturningOld n) <- aliases]
        new = image "new" [n | L _ (AST.ReturningNew n) <- aliases]
        scope = Seq.length existing
        bindings = [(name, AliasReturning sp) | name <- old ++ new]
        entry = AliasScope (Just parent) bindings Nothing Nothing 0
    modify'
        (\s -> s {vsAliases = existing Seq.|> entry, vsAliasScopeStack = scope : vsAliasScopeStack s})
    action
    modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})

visitCreate :: AST.CreateStmt -> VisitM ()
visitCreate cr = case locValue (AST.createObject cr) of
    AST.CreateTableObject ct -> do
        ctx <- gets vsContext
        let L tblSpan tblName = AST.createTableName ct
        recordRelationWith (relationRef ctx tblName) tblSpan 0 Nothing False
        forM_ (AST.createTablePartitionBy ct) \(L pbSpan _) ->
            modify' (\s -> s {vsIgnoredFunctionRoots = pbSpan : vsIgnoredFunctionRoots s})
        when (ctxDialect ctx == ClickHouse) $
            forM_ (AST.createTableOptions ct) \(L _ opt) ->
                case map (T.toUpper . unquoteNamePart . locValue) (AST.tableOptionName opt) of
                    ws | ws `elem` [["ORDER", "BY"], ["PRIMARY", "KEY"], ["ORDER"], ["PRIMARY"]] ->
                        case AST.tableOptionValue opt of
                            Just (L sp e)
                                | isEmptyClickHouseTuple e ->
                                    modify' (\s -> s {vsIgnoredFunctionRoots = sp : vsIgnoredFunctionRoots s})
                            _ -> pure ()
                    _ -> pure ()
        forM_ (AST.createTablePartitionOf ct) \(L _ tp) -> do
            let L pSpan pName = AST.tablePartitionParent tp
            recordRelationWith (relationRef ctx pName) pSpan 0 Nothing False
        traverse_ visitTableValue (AST.createTableValues ct)
    AST.CreateViewObject cv -> do
        ctx <- gets vsContext
        let L vSpan vName = AST.createViewName cv
        recordRelationWith (relationRef ctx vName) vSpan 0 Nothing False
        forM_ (AST.createViewSettings cv) \(L _ si) -> visitLocatedExpr (AST.settingValue si)
        case AST.createViewBody cv of
            AST.ViewBodyQuery (L _ q) -> visitQuery q
            AST.ViewBodyOpaque _ -> pure ()
    AST.CreateIndexObject ci -> do
        ctx <- gets vsContext
        recordRelationWith (indexOwnerRef ctx ci) (locSpan (AST.createIndexTable ci)) 0 Nothing False
        traverse_ visitIndexKey (AST.createIndexKeys ci)
        traverse_ visitIndexExpr (AST.createIndexWhere ci)
    AST.CreateVirtualTableObject cvt -> do
        ctx <- gets vsContext
        let L tSpan tName = AST.createVirtualTableName cvt
        recordRelationWith (relationRef ctx tName) tSpan 0 Nothing False
        forM_ (AST.createVirtualTableArgs cvt) \(L _ arg) -> case arg of
            AST.VirtualTableColumn (L _ col) -> visitColumnDef col
            AST.VirtualTableExpression e -> visitLocatedExpr e
    AST.CreateMacroObject cm -> do
        ctx <- gets vsContext
        let L mSpan mName = AST.createMacroName cm
        recordRelationWith (relationRef ctx mName) mSpan 0 Nothing False
        traverse_ (traverse_ visitLocatedExpr . AST.macroParamDefault . locValue) (AST.createMacroParams cm)
        case AST.createMacroBody cm of
            Left (L _ q) -> visitQuery q
            Right e -> visitLocatedExpr e
    AST.CreateRuleObject crRule -> do
        ctx <- gets vsContext
        let L tSpan tName = AST.createRuleTable crRule
        recordRelationWith (relationRef ctx tName) tSpan 0 Nothing False
        traverse_ visitLocatedExpr (AST.createRuleWhere crRule)
    AST.CreatePolicyObject cp -> do
        ctx <- gets vsContext
        let L tSpan tName = AST.createPolicyTable cp
        recordRelationWith (relationRef ctx tName) tSpan 0 Nothing False
        traverse_ visitLocatedExpr (AST.createPolicyUsing cp)
        traverse_ visitLocatedExpr (AST.createPolicyWithCheck cp)
    AST.CreateDomainObject cd -> do
        traverse_ visitLocatedExpr (AST.createDomainDefault cd)
        traverse_ visitLocatedExpr (AST.createDomainChecks cd)
    AST.CreateTypeObject ct -> case AST.createTypeKind ct of
        AST.CreateTypeEnumQuery (L _ q) -> visitQuery q
        _ -> pure ()
    AST.CreateStatisticsObject cs ->
        traverse_ visitLocatedExpr (AST.createStatisticsColumns cs)
    _ -> pure ()

visitTableValue :: AST.TableValue -> VisitM ()
visitTableValue = \case
    AST.TableExpression AST.MetadataExpr _ -> pure ()
    AST.TableExpression AST.IndexKeyExpr e -> visitIndexExpr e
    AST.TableExpression _ e -> visitLocatedExpr e
    AST.TableProjectionQuery q -> visitQuery (locValue q)
    -- The new table's rowids can expose delivered order in SQLite and DuckDB.
    AST.TableAsQuery q -> gets vsContext >>= \ctx -> visitOrderObservingQuery ctx (locValue q)

visitColumnDef :: AST.ColumnDef -> VisitM ()
visitColumnDef = traverse_ visitTableValue . AST.columnValues

visitIndexKey :: Located AST.IndexKeyPart -> VisitM ()
visitIndexKey = visitIndexExpr . AST.indexKeyExpr . locValue

-- Partial index predicates can require the same collation lookup.
visitIndexExpr :: Located AST.Expr -> VisitM ()
visitIndexExpr expr = do
    dialect <- gets (ctxDialect . vsContext)
    when (dialect == SQLite && hasUnknownSQLiteKeyCollation (locValue expr)) $
        modify' (\s -> s {vsUnknownIndexCollation = True})
    visitLocatedExpr expr

visitTableConstraint :: AST.TableConstraint -> VisitM ()
visitTableConstraint = traverse_ visitTableValue . AST.tableConstraintValues

visitAlter :: AST.AlterStmt -> VisitM ()
visitAlter alt = case AST.alterObject alt of
    AST.AlterObjectType -> pure ()
    AST.AlterObjectSequence -> pure ()
    AST.AlterObjectStatistics -> pure ()
    AST.AlterObjectDomain ->
        forM_ (AST.alterActions alt) \(L _ action) -> case action of
            AST.AlterDomainSetDefault e -> visitLocatedExpr e
            AST.AlterDomainAddConstraint _ mChk -> traverse_ visitLocatedExpr mChk
            _ -> pure ()
    AST.AlterObjectView -> do
        ctx <- gets vsContext
        let L vSpan vName = AST.alterTable alt
        recordRelationWith (relationRef ctx vName) vSpan 0 Nothing False
        forM_ (AST.alterActions alt) \(L _ action) -> case action of
            AST.AlterViewAsQuery (L _ q) -> visitQuery q
            _ -> pure ()
    AST.AlterObjectTable -> do
        ctx <- gets vsContext
        nested <- gets vsNestedDmlDepth
        let isMutationAction = \case
                AST.AlterUpdate {} -> True
                AST.AlterDelete {} -> True
                _ -> False
        when (nested == 0 && any (isMutationAction . locValue) (AST.alterActions alt)) do
            let L tSpan tName = AST.alterTable alt
                mRef = relationRef ctx tName
                targetParts = map Core.identText . Core.nameParts . Core.nameRefName <$> mRef
            factorIdx <- nextFactor
            recordRelationWith mRef tSpan factorIdx Nothing False
            recordAliasOpt Nothing targetParts
        forM_ (AST.alterActions alt) \(L _ action) -> case action of
            AST.AlterAddColumn _ cols _ -> traverse_ (visitColumnDef . locValue) cols
            AST.AlterAddConstraint _ (L _ tc) -> visitTableConstraint tc
            AST.AlterAddNotValid (L _ tc) -> visitTableConstraint tc
            AST.AlterAddIndex _ keys -> traverse_ visitIndexKey keys
            AST.AlterModifyColumn cols _ -> traverse_ (visitColumnDef . locValue) cols
            AST.AlterChangeColumn _ (L _ col) _ -> visitColumnDef col
            AST.AlterAlterColumn _ colAct -> case colAct of
                AST.AlterSetDefault e -> visitLocatedExpr e
                AST.AlterType _ mUsing -> traverse_ visitLocatedExpr mUsing
                _ -> pure ()
            AST.AlterUpdate assigns parts whereExpr -> do
                traverse_ visitAssignment assigns
                traverse_ visitLocatedExpr parts
                visitLocatedExpr whereExpr
            AST.AlterStoragePartition expr _ -> visitLocatedExpr expr
            AST.AlterDelete parts whereExpr -> do
                traverse_ visitLocatedExpr parts
                visitLocatedExpr whereExpr
            _ -> pure ()
        forM_ (AST.alterSettings alt) \(L _ si) ->
            visitLocatedExpr (AST.settingValue si)

visitPivot :: AST.PivotStmt -> VisitM ()
visitPivot piv = do
    ctx <- gets vsContext
    let source = AST.pivotSource piv
        usingExprs = map (AST.selectItemExpr . locValue) (AST.pivotUsing piv)
    visitTableRef (locValue source)
    -- Columns not mentioned by the pivot clauses can still be
    -- implicit grouping keys or unpivot passthrough outputs.
    when (ctxDialect ctx == DuckDB && (AST.pivotIsUnpivot piv || null (AST.pivotGroupBy piv))) $
        recordStars ctx [StarAll]
    when (ctxDialect ctx == DuckDB && not (AST.pivotIsUnpivot piv)) $ do
        when (any (hasInputOrderObservingCall ctx [] . locValue) usingExprs) $
            recordScanOrderInputs [locSpan source]
        -- Explicit PIVOT grouping keys are outputs as well. Like SELECT,
        -- their chosen representation and raw aggregate results can
        -- distinguish peers that compare equal.
        let projectedPeers =
                map locValue (AST.pivotGroupBy piv)
                    ++ concatMap (localRepresentativeArguments ctx . locValue) usingExprs
        traverse_ recordPeerSourceRead $
            boundTableOrderRead ObserveStoredPeers ctx (locValue source) $
                \table -> mapMaybe (boundRawSourceColumn ctx table) projectedPeers
    traverse_ visitLocatedExpr (AST.pivotOn piv)
    traverse_ visitLocatedExpr (AST.pivotIn piv)
    traverse_ visitLocatedExpr usingExprs
    traverse_ visitLocatedExpr (AST.pivotGroupBy piv)

visitSet :: AST.SetStmt -> VisitM ()
visitSet stmt =
    forM_ (AST.setItems stmt) \(L _ item) ->
        traverse_ visitLocatedExpr (AST.setItemValue item)

withDmlWithClause :: Maybe (Located AST.WithClause) -> VisitM a -> VisitM a
withDmlWithClause Nothing act = act
withDmlWithClause mWith act = do
    parentPending <- gets vsPendingScalars
    modify' (\s -> s {vsPendingScalars = []})
    pushCteScope mWith
    visitWithItems mWith
    result <- act
    drainPendingScalars False
    modify' (\s -> s {vsPendingScalars = parentPending})
    popCteScope
    pure result

visitWithItems :: Maybe (Located AST.WithClause) -> VisitM ()
visitWithItems = traverse_ (traverse_ (visitWithItem . locValue) . AST.withItems . locValue)

visitWithItem :: AST.WithItem -> VisitM ()
visitWithItem = \case
    AST.WithCte cte -> visitWithCteBody cte
    AST.WithScalar expr _ -> visitLocatedExpr expr

drainPendingScalars :: Bool -> VisitM ()
drainPendingScalars suppressExact = do
    prevSuppress <- gets vsExactSuppress
    prevAllowAliases <- gets vsExactAllowSelectAliases
    modify'
        (\s -> s {vsExactSuppress = suppressExact || prevSuppress, vsExactAllowSelectAliases = False})
    go
    modify' (\s -> s {vsExactSuppress = prevSuppress, vsExactAllowSelectAliases = prevAllowAliases})
    where
        go = do
            pending <- gets vsPendingScalars
            unless (null pending) do
                modify' (\s -> s {vsPendingScalars = []})
                forM_ (reverse pending) visitLocatedExpr
                go

visitWithCteBody :: AST.Cte -> VisitM ()
visitWithCteBody cte = case locValue (AST.cteBody cte) of
    -- Visit every output position of every arm: CYCLE keys can affect
    -- the result even when the CTE's consumer does not project them.
    AST.CteQuery (L _ q) -> do
        nested <- gets vsNestedDmlDepth
        when (nested == 0) $
            modify' (\s -> s {vsVisitedCteBodies = locSpan (AST.cteBody cte) : vsVisitedCteBodies s})
        visitQuery q
    AST.CteStatement (L _ (AST.StatementCopy (L _ cp))) -> do
        modify' (\s -> s {vsCteCopyTo = True})
        case AST.copySource cp of
            AST.CopySourceQuery (L _ q) -> visitQuery q
            AST.CopySourceTable (L sp name) cols -> do
                -- COPY sees preceding CTEs but shares no columns with the
                -- consuming SELECT (whose star projects COPY's result).
                ctx <- gets vsContext
                aliases <- gets vsAliases
                let scope = Seq.length aliases
                    names = [([canonicalIdentText ctx IdentColumn c], scope) | L _ c <- cols]
                modify' \s ->
                    s
                        { vsAliases = aliases Seq.|> AliasScope Nothing [] Nothing Nothing 0
                        , vsAliasScopeStack = scope : vsAliasScopeStack s
                        , vsColumns = reverse names ++ vsColumns s
                        }
                recordRelationWith (relationRef ctx name) sp 0 Nothing False
                modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})
    AST.CteStatement (L _ s) -> visitStatement s

visitQuery :: AST.Query -> VisitM ()
visitQuery q = do
    when (isJust (AST.queryRowsExamined q)) $
        modify' (\st -> st {vsMariaDBRowsExamined = True})
    parent <- currentAliasScope
    pending <- gets vsPendingDerivedLimits
    let (pAliasLim, pFactorLim, newPending) = case pending of
            Just (sp, aLim, fLim) | sp == locSpan (AST.queryBody q) -> (Just aLim, Just fLim, Nothing)
            _ -> (Nothing, Nothing, pending)
    aliases <- gets vsAliases
    let newScope = Seq.length aliases
        newEntry = AliasScope (Just parent) [] pAliasLim pFactorLim 0
    modify' \s ->
        s
            { vsAliases = aliases Seq.|> newEntry
            , vsAliasScopeStack = newScope : vsAliasScopeStack s
            , vsHasQuery = True
            , vsSelectScopes = Nothing : vsSelectScopes s
            , vsPendingDerivedLimits = newPending
            }
    let isSetOp = case locValue (AST.queryBody q) of
            AST.QueryBodySet {} -> True
            _ -> False
        withItemList = maybe [] (AST.withItems . locValue) (AST.queryWith q)
    parentPending <- gets vsPendingScalars
    modify' (\s -> s {vsPendingScalars = []})
    pushCteScope (AST.queryWith q)
    nested <- gets vsNestedDmlDepth
    when (nested == 0) (recordTableCommands (locSpan (AST.queryBody q)) (locValue (AST.queryBody q)))
    forM_ withItemList \(L _ item) -> case item of
        AST.WithCte cte -> visitWithCteBody cte
        AST.WithScalar expr _ | isSetOp -> visitLocatedExpr expr
        AST.WithScalar _ _ -> pure ()
    prevSuppress <- gets vsExactSuppress
    prevAllowAliases <- gets vsExactAllowSelectAliases
    modify' (\s -> s {vsExactSuppress = False, vsExactAllowSelectAliases = False})
    visitQueryBody (locValue (AST.queryBody q))
    ctx <- gets vsContext
    when (nested == 0) $
        recordStars ctx (orderStars (ctxDialect ctx) q)
    unless (null (AST.queryLimitExpressions q)) $
        recordRowChoiceInputs ctx q
    when (ctxDialect ctx `elem` [SQLite, DuckDB]) $
        traverse_ recordPeerSourceRead (selectScanOrderInputs ctx q)
    modify'
        ( \s ->
            s
                { vsExactSuppress = isSetOp
                , vsExactAllowSelectAliases = not isSetOp
                }
        )
    traverse_ visitOutputAliasExpr (AST.queryOrderExpressions q)
    modify' (\s -> s {vsExactSuppress = prevSuppress, vsExactAllowSelectAliases = prevAllowAliases})
    -- The native parser normalizes the disabled-mode sort key to lowercase.
    -- No session value is assumed: keep this read as well as the projection.
    forM_ (AST.queryOrderBy q) \case
        L _ (AST.OrderByClickHouseAll (L sp _) _ _) ->
            visitLocatedExpr (L sp (AST.ExprColumn (L sp (AST.Name [L sp clickHouseAllColumn]))))
        _ -> pure ()
    traverse_ visitLocatedExpr (AST.queryLimitExpressions q)
    forM_ (AST.querySettings q) \(L _ items) ->
        traverse_ (visitLocatedExpr . AST.settingValue . locValue) items
    unless isSetOp $
        forM_ withItemList \(L itemSp item) -> case item of
            AST.WithScalar expr _ -> queueScalarExpansion itemSp expr
            AST.WithCte _ -> pure ()
    drainPendingScalars isSetOp
    modify' (\s -> s {vsPendingScalars = parentPending})
    popCteScope
    selScopes <- gets vsSelectScopes
    case selScopes of
        (mSelScope : restSel) -> do
            modify' (\s -> s {vsSelectScopes = restSel})
            case mSelScope of
                Just selScope -> do
                    stk <- gets vsAliasScopeStack
                    when (listToMaybe stk == Just selScope) $
                        modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})
                Nothing -> pure ()
        [] -> pure ()
    modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})

-- Both first-row expressions and table materialization can expose scan order.
-- An explicit page is already marked by visitQuery.
visitOrderObservingQuery :: AnalysisContext -> AST.Query -> VisitM ()
visitOrderObservingQuery ctx q = do
    visitQuery q
    when
        ( ctxDialect ctx `elem` [SQLite, DuckDB]
            && null (AST.queryLimitExpressions q)
            && not (singleCountProjection ctx q)
        )
        $ recordRowChoiceInputs ctx q

recordRowChoiceInputs :: AnalysisContext -> AST.Query -> VisitM ()
recordRowChoiceInputs = recordRowOrderInputs RowSelection

recordRowOrderInputs :: SortObservation -> AnalysisContext -> AST.Query -> VisitM ()
recordRowOrderInputs observation ctx q =
    when observesOrder $
        if isNothing (AST.queryOrderBy q)
            then recordScanOrderInputs [locSpan (AST.queryBody q)]
            else case locValue observedBody of
                AST.QueryBodySelect sc -> markPeers sc
                AST.QueryBodyFrom sc -> markPeers sc
                _ -> traverse_ recordPeerSourceRead (orderedSetInputs ctx observation observedBody orderKeys)
    where
        observesOrder = case ctxDialect ctx of
            SQLite -> True
            DuckDB -> not (plainLiteralRows q)
            _ -> False
        -- The sort chooses from its FROM input. A projected EXISTS/IN
        -- subquery may only test membership, not its own scan order.
        markPeers sc = traverse_ recordPeerSourceRead (simpleOrderPeerRead ctx observation sc orderKeys)
        (observedBody, orderKeys)
            | ctxDialect ctx == DuckDB = unwrapResultPeerOrder ctx (queryPeerSortKeys q) (AST.queryBody q)
            | otherwise = (AST.queryBody q, queryPeerSortKeys q)

-- A page of identical literal rows observes cardinality, not row identity.
-- QUALIFY, grouped output and predicates can also affect the row selection.
plainLiteralRows :: AST.Query -> Bool
plainLiteralRows q = case locValue (AST.queryBody q) of
    AST.QueryBodySelect sc -> plainLiteralSelect sc
    AST.QueryBodyFrom sc -> plainLiteralSelect sc
    _ -> False

plainLiteralSelect :: AST.SelectCore -> Bool
plainLiteralSelect sc =
    isNothing (AST.selectWhere sc)
        && isNothing (AST.selectGrouping sc)
        && isNothing (AST.selectHaving sc)
        && isNothing (AST.selectQualify sc)
        && not (null items)
        && all (isNonNullScalarLiteral . locValue . AST.selectItemExpr . locValue) items
    where
        items = AST.selectItems sc

-- Result ordering belongs to this SELECT, not to a compound arm.
-- In particular, it cannot order the input to a bare aggregate or window.
selectScanOrderInputs :: AnalysisContext -> AST.Query -> [PeerSourceRead]
selectScanOrderInputs ctx query =
    go (isJust (AST.queryOrderBy query)) (queryPeerSortKeys query) (AST.queryBody query)
    where
        dialect = ctxDialect ctx
        go ordered orderKeys (L sp body) = case body of
            AST.QueryBodySet op quantifier left right ->
                setRepresentatives op quantifier left right
                    ++ go False (ExplicitPeerSortKeys []) left
                    ++ go False (ExplicitPeerSortKeys []) right
            AST.QueryBodySelect sc -> mark sc
            AST.QueryBodyFrom sc -> mark sc
            _ -> []
            where
                mark sc = valueReads ++ predicateReads ++ evaluationReads
                    where
                        outputs = map (locValue . AST.selectItemExpr . locValue) (AST.selectItems sc)
                        valueReads
                            | collatedDistinct sc outputs
                                || collatedGrouping sc outputs
                                || sqliteBareGrouping sc outputs
                                || bareAggregate sc outputs
                                || orderObservingCall sc (localOutputExpressions outputs ++ predicateExpressions sc) =
                                [ObserveSourceOrder ScanOrderValue sp]
                            | dialect == DuckDB
                            , AST.SelectDistinctOn _ <- AST.selectQuantifier sc
                            , not (plainLiteralSelect sc) =
                                if ordered
                                    then maybeToList (simpleOrderPeerRead ctx RowSelection sc orderKeys)
                                    else [ObserveSourceOrder ScanOrderValue sp]
                            | dialect `elem` [SQLite, DuckDB] =
                                maybeToList (boundSourceOrderRead ObserveStoredPeers ctx sc (storedRepresentatives sc outputs))
                            | otherwise = []
                        predicateReads
                            | dialect `elem` [SQLite, DuckDB] =
                                predicateOrderReads
                                    ++ maybeToList (boundSourceOrderRead ObservePredicateOrderWitnesss ctx sc predicateColumns)
                            | otherwise = []
                        -- Even a caller that reads no output columns can
                        -- observe a predicate selecting different rows.
                        -- Mark its FROM inputs, not sibling subqueries.
                        predicateOrderReads
                            | orderObservingCall sc (predicateExpressions sc) = observeFrom ScanOrderPredicate
                            | otherwise = []
                        evaluationReads
                            | any (hasSQLiteEagerSumOrder ctx (AST.selectWindows sc)) outputs =
                                observeFrom ScanOrderEvaluation
                            | otherwise = []
                        observeFrom use =
                            [ ObserveSourceOrder use sp' | from <- maybeToList (AST.selectFrom sc), L sp' _ <- AST.fromItems from
                            ]
                        predicateColumns source =
                            map Core.StoredPredicateColumn (representativeColumns (predicateExpressions sc))
                                ++ concat
                                    [ aliasOrderWitnesses alias (predicateAliasBinding isHaving alias) value
                                    | (isHaving, expr) <- aliasPredicates
                                    , isJust (collectExprColParts ctx expr)
                                    , AST.Name [L _ part] <- localBareColumnNames ctx expr
                                    , let alias = canonicalIdent ctx IdentColumn part
                                    , Just [value] <- [Map.lookup alias aliases]
                                    ]
                            where
                                aliasOrderWitnesses alias binding value =
                                    [Core.PredicateOrderAlias alias binding | orderObservingCall sc [value]]
                                        ++ map (\column -> Core.StoredPredicateAlias alias column binding) (representativeColumns [value])
                                representativeColumns = concatMap (mapMaybe (rawStoredColumn source) . localRepresentativeArguments ctx)
                                aliases = Map.fromListWith (++) [(name, [value]) | (name, value) <- namedOutputs sc]
                                aliasPredicates =
                                    [(True, locValue e) | e <- maybeToList (AST.selectHaving sc)]
                                        ++ [(False, locValue (locValue e)) | e <- maybeToList (AST.selectQualify sc)]
                                predicateAliasBinding isHaving alias
                                    | dialect == DuckDB
                                    , isHaving
                                    , Just keys <- duckGroupingKeys
                                    , Set.notMember alias keys =
                                        Core.AliasOfDuckHavingOutsideGrouping
                                    | otherwise = Core.AliasRequiresNoSourceColumn
                                duckGroupingKeys = case AST.selectGrouping sc of
                                    Nothing -> Just Set.empty
                                    Just (L _ grouping) -> do
                                        guard (not (AST.groupByHasModifiers grouping))
                                        AST.GroupByExpressions _ items <- pure (AST.groupByKeys grouping)
                                        columns <- groupingColumnWitnesses id sc outputs source items >>= sequence
                                        pure (Set.fromList columns)
                storedRepresentatives sc outputs source =
                    distinctProjected ++ groupedProjected ++ aggregateRepresentatives
                    where
                        rawSourceColumn = rawStoredColumn source
                        raw = mapMaybe rawSourceColumn outputs
                        rawOrFixed expr =
                            isJust (rawSourceColumn expr)
                                || (not (isExpandingProjection dialect expr) && isRowInvariantScalar ctx expr)
                        distinctProjected
                            | AST.SelectDistinct <- AST.selectQuantifier sc
                            , all rawOrFixed outputs =
                                raw
                            | otherwise = []
                        groupedProjected = case locValue <$> AST.selectGrouping sc of
                            Just grouping
                                | not (AST.groupByHasModifiers grouping) -> case AST.groupByKeys grouping of
                                    AST.GroupByAllProjection | dialect == DuckDB -> raw
                                    AST.GroupByExpressions _ items ->
                                        let keys = fromMaybe Set.empty (resolvedGroupingColumns rawComparedValue sc outputs source items)
                                         in filter (`Set.member` keys) raw
                                    _ -> []
                            _ -> []
                        aggregateRepresentatives =
                            concatMap
                                (mapMaybe rawSourceColumn . localRepresentativeArguments ctx)
                                (localOutputExpressions outputs)
                -- A collation can collapse distinct raw values while retaining
                -- one of their spellings. ORDER BY here sorts the result; it
                -- does not choose which spelling survives deduplication.
                collatedDistinct sc outputs
                    | dialect `elem` [SQLite, DuckDB]
                    , AST.SelectDistinct <- AST.selectQuantifier sc =
                        collatedProjectionCanChooseSpelling outputs
                    | otherwise = False
                collatedGrouping sc outputs
                    | dialect `elem` [SQLite, DuckDB]
                    , Just (L _ grouping) <- AST.selectGrouping sc
                    , not (AST.groupByHasModifiers grouping) =
                        case AST.groupByKeys grouping of
                            AST.GroupByAllProjection ->
                                dialect == DuckDB && collatedProjectionCanChooseSpelling outputs
                            AST.GroupByExpressions _ items ->
                                let keys = mapMaybe (\(L _ item) -> singleGroupExpr item >>= collatedGroupKey outputs) items
                                 in case dialect of
                                        -- Binary text comparison does not split SQLite's
                                        -- equal integer and real values (e.g. 1 and 1.0).
                                        SQLite -> not (all snd keys)
                                        _ -> collatedKeysCanChooseSpelling keys
                    | otherwise = False
                -- Projection ordinals and a written column expression have
                -- direct evidence. A bare name may bind to an input instead
                -- of an output alias; do not resolve that choice here.
                collatedGroupKey outputs key
                    | Just pos <- simpleProjectionOrdinal dialect key =
                        projectionAt outputs pos >>= collatedColumn
                    | Just pair@(name, binary) <- collatedColumn key
                    , binary || any ((== Just name) . projectedColumn) outputs =
                        Just pair
                    | otherwise = Nothing
                projectedColumn expr
                    | Just (L _ value, _) <- rawValueCollation dialect expr = columnName value
                    | dialect == SQLite = columnName expr
                    | otherwise = Nothing
                singleGroupExpr (AST.GroupByExpr (L _ expr)) = Just expr
                singleGroupExpr (AST.GroupByParens [L _ item]) = singleGroupExpr item
                singleGroupExpr _ = Nothing
                collatedProjectionCanChooseSpelling outputs =
                    collatedKeysCanChooseSpelling (mapMaybe collatedColumn outputs)
                        || (dialect == SQLite && any wrappedNonBinary outputs)
                -- Do not prove equal raw values from a binary sibling of
                -- a newly recognized SQLite wrapper. BINARY can still
                -- tie distinct stored representations such as 1 and 1.0.
                wrappedNonBinary expr = case collatedColumn expr of
                    Just (_, False) -> isNothing (writtenDirectColumn expr)
                    _ -> False
                writtenDirectColumn expr =
                    (outerCollation expr >>= rawColumnName . locValue . fst) >>= nameParts ctx IdentColumn
                collatedKeysCanChooseSpelling keys =
                    let binaryKeys = Set.fromList [name | (name, True) <- keys]
                     in any (\(name, binary) -> not binary && Set.notMember name binaryKeys) keys
                collatedColumn expr = do
                    (L _ value, collation) <- rawValueCollation dialect expr
                    let binary = isBinaryTextCollation ctx collation
                    name <- if binary then writtenDirectColumn expr else columnName value
                    pure (name, binary)
                projectionAt outputs pos
                    | pos <= toInteger (length outputs)
                    , (earlier, projected : _) <- splitAt (fromInteger pos - 1) outputs
                    , not (any (isExpandingProjection dialect) earlier) =
                        Just projected
                    | otherwise = Nothing
                columnName expr = rawValueColumnName dialect expr >>= nameParts ctx IdentColumn
                -- A simple SQLite group can return a non-key value from a
                -- selected row, even without an aggregate call. Limit key
                -- comparison to one named source and keys bound by syntax.
                sqliteBareGrouping sc outputs
                    | dialect /= SQLite = False
                    | otherwise = fromMaybe False $ do
                        L _ grouping <- AST.selectGrouping sc
                        AST.GroupByExpressions _ items <- pure (AST.groupByKeys grouping)
                        guard (not (null items) && not (AST.groupByHasModifiers grouping))
                        AST.FromClause [L _ tr] <- AST.selectFrom sc
                        guard (null (AST.tableRefJoins tr) && isPlainTableRef tr)
                        source <- tableFactorSource ctx tr
                        keys <- resolvedGroupingColumns id sc outputs source items
                        -- An output alias can be shadowed by an input
                        -- column. It does not make HAVING row-invariant.
                        let having = locValue <$> AST.selectHaving sc
                            observes name = maybe False (`Set.notMember` keys) (sourceColumnIdentifier ctx source name)
                        pure (hasSQLiteBareGroupedRow ctx observes outputs having)
                resolvedGroupingColumns normalize sc outputs source items =
                    Set.fromList . catMaybes <$> groupingColumnWitnesses normalize sc outputs source items
                groupingColumnWitnesses normalize sc outputs source =
                    traverse
                        (\item -> singleGroupExpr (locValue item) >>= groupKey source aliases normalized . normalize)
                    where
                        normalized = map normalize outputs
                        aliases =
                            Map.fromListWith
                                (++)
                                [ (alias, [rawValueColumnName dialect (normalize value) >>= sourceColumnIdentifier ctx source])
                                | (alias, value) <- namedOutputs sc
                                ]
                namedOutputs sc =
                    [ (alias, locValue (AST.selectItemExpr (locValue located)))
                    | located <- AST.selectItems sc
                    , Just alias <- [writtenAlias located]
                    ]
                writtenAlias item =
                    canonicalIdent ctx IdentColumn . locValue . AST.aliasName . locValue
                        <$> AST.selectItemAlias (locValue item)
                groupKey source aliases outputs key
                    | Just pos <- simpleProjectionOrdinal dialect key =
                        Just <$> (projectionAt outputs pos >>= rawColumnName >>= sourceColumnIdentifier ctx source)
                    | otherwise = do
                        raw@(AST.Name parts) <- rawColumnName key
                        column <- sourceColumnIdentifier ctx source raw
                        -- A bare key can name either the input or an
                        -- output alias. It proves no raw column unless
                        -- those interpretations read the same column.
                        pure $ case parts of
                            [L _ part]
                                | Just projections <- Map.lookup (canonicalIdent ctx IdentColumn part) aliases
                                , any (/= Just column) projections ->
                                    Nothing
                            _ -> Just column
                bareAggregate sc outputs =
                    dialect == SQLite
                        && isNothing (AST.selectGrouping sc)
                        && hasSQLiteBareAggregateRow ctx outputs (locValue <$> AST.selectHaving sc)
                -- An aggregate or window sort can still leave peers.
                -- No uniqueness of its ordering keys is assumed here.
                orderObservingCall sc = any (hasInputOrderObservingCall ctx (AST.selectWindows sc))
                localOutputExpressions outputs = outputs ++ map locValue (explicitPeerSortKeys orderKeys)
                predicateExpressions sc =
                    maybeToList (locValue <$> AST.selectHaving sc)
                        ++ maybeToList (locValue . locValue <$> AST.selectQualify sc)

        -- UNION can return a spelling from either input, but UNION ALL
        -- keeps them all. INTERSECT and EXCEPT return left values; DuckDB
        -- ALL can still choose which left spellings survive multiplicity.
        setRepresentatives op quantifier left right
            | quantifier /= AST.SetAll
                || (dialect == DuckDB && op `elem` [AST.SetIntersect, AST.SetExcept])
            , Just (leftSpan, leftStored, leftOutput) <- setProjection left
            , Just (rightSpan, rightStored, rightOutput) <- setProjection right
            , -- Without a physical supplier, two multi-row VALUES
              -- arms need not be cross-checked.
              any isJust [leftSpan, rightSpan] || any isJust [leftStored, rightStored]
            , Just pairs <- pairedSetValues op leftOutput rightOutput =
                let deduplicatesUnmatched = quantifier /= AST.SetAll && op /= AST.SetIntersect
                    tied =
                        [ (leftExpr, rightExpr)
                        | (leftCandidates, rightCandidates) <- pairs
                        , leftExpr <- leftCandidates
                        , rightExpr <- rightCandidates
                        , Just collation <- [setComparisonCandidate deduplicatesUnmatched (locValue left) leftExpr rightExpr]
                        , not (isBinaryTextCollation ctx collation)
                        ]
                    leftInputs =
                        map (ObserveSourceOrder ScanOrderValue) (rawSetInput leftSpan (map fst tied))
                            ++ maybeToList leftStored
                    unionInputs =
                        leftInputs
                            ++ map (ObserveSourceOrder ScanOrderValue) (rawSetInput rightSpan (map snd tied))
                            ++ maybeToList rightStored
                 in case op of
                        AST.SetUnion -> unionInputs
                        AST.SetIntersect -> leftInputs
                        AST.SetExcept -> leftInputs
                        AST.SetUnionByName -> unionInputs
            | otherwise = []
        pairedSetValues op (leftExprs, leftNames) (rightExprs, rightNames) =
            case op of
                AST.SetUnionByName -> do
                    guard (dialect == DuckDB)
                    leftValues <- namedSetValues leftExprs leftNames
                    rightValues <- namedSetValues rightExprs rightNames
                    -- With complete name lists, an absent slot is
                    -- padded with NULL, not an unknown source value.
                    let leftPadded = Map.map (,[AST.ExprNull]) leftValues
                        rightPadded = Map.map ([AST.ExprNull],) rightValues
                        combine (l, _) (_, r) = (l, r)
                    pure (Map.elems (Map.unionWith combine leftPadded rightPadded))
                _ -> do
                    guard (length leftExprs == length rightExprs)
                    pure (zip leftExprs rightExprs)
        namedSetValues exprs maybeNames = do
            names <- maybeNames
            guard (all (all fixedSetSlot) exprs)
            let values = Map.fromList (zip names exprs)
            guard (Map.size values == length exprs)
            pure values
        setComparisonCandidate deduplicatesUnmatched leftArm left right = case dialect of
            SQLite -> case rawValueCollation SQLite left of
                Just (_, collation) -> Just collation
                Nothing
                    | sqliteLiteralCanUseRight leftArm left ->
                        snd <$> rawValueCollation SQLite right
                _ -> Nothing
            DuckDB ->
                case outerCollation right of
                    Just (_, collation) -> Just collation
                    Nothing -> do
                        (_, collation) <- outerCollation left
                        -- A bare right column can inherit the left annotation.
                        -- It can also carry its own bound collation. Keep the
                        -- written candidate, without claiming which one bound.
                        guard
                            ( plainSetLiteral right
                                || (deduplicatesUnmatched && plainNullLiteral right)
                                || isJust (rawValueColumnName DuckDB right)
                            )
                        pure collation
            _ -> Nothing
        -- A direct string literal, including a single VALUES tuple,
        -- has no column collation of its own. A multi-tuple VALUES
        -- arm supplies its first tuple's comparison instead.
        sqliteLiteralCanUseRight (AST.QueryBodyValues (_ : _ : _)) _ = False
        sqliteLiteralCanUseRight _ expr = plainTextLiteral expr
        plainTextLiteral (AST.ExprLiteral (AST.Literal LitString _)) = True
        plainTextLiteral (AST.ExprParen (L _ inner)) = plainTextLiteral inner
        plainTextLiteral _ = False
        plainSetLiteral (AST.ExprLiteral (AST.Literal LitString _)) = True
        plainSetLiteral (AST.ExprLiteral (AST.Literal LitNumber _)) = True
        plainSetLiteral AST.ExprBoolean {} = True
        plainSetLiteral (AST.ExprParen (L _ inner)) = plainSetLiteral inner
        plainSetLiteral _ = False
        plainNullLiteral AST.ExprNull = True
        plainNullLiteral (AST.ExprParen (L _ inner)) = plainNullLiteral inner
        plainNullLiteral _ = False
        setProjection (L bodySpan body) = case body of
            AST.QueryBodyValues rows -> do
                columns <- scalarValuesColumns ctx rows
                guard (all (all fixedSetSlot) columns)
                -- SQLite takes the comparison from the first tuple.
                -- DuckDB can pick up an annotation from a later tuple.
                -- Neither VALUES arm supplies a physical scan input.
                let compared = if dialect == SQLite then map (take 1) columns else columns
                pure (Nothing, Nothing, (compared, Nothing))
            AST.QueryBodySelect sc -> fixedOutputs sc
            AST.QueryBodyFrom sc
                | dialect == DuckDB -> fixedOutputs sc
            -- A query-local ORDER or page does not change the arm's
            -- projection comparator. Only mark the producing body, not
            -- the surrounding WITH declarations or sort expressions.
            AST.QueryBodyParen (L _ inner)
                | dialect == DuckDB
                , ordinaryResultQueryTail inner -> do
                    (producer, stored, projection) <- setProjection (AST.queryBody inner)
                    -- A binary order can distinguish text spellings
                    -- without distinguishing stored numeric peers.
                    pure (if explicitlyOrdered inner then Nothing else producer, stored, projection)
            _ -> Nothing
            where
                explicitlyOrdered inner = case locValue (AST.queryBody inner) of
                    AST.QueryBodySelect sc -> complete sc
                    AST.QueryBodyFrom sc -> complete sc
                    _ -> False
                    where
                        complete sc = completeExplicitBinaryOrder ctx sc (AST.queryOrderExpressions inner)
                fixedOutputs sc = do
                    let items = AST.selectItems sc
                    values <- traverse (selectItemNonStarExpr ctx . locValue) items
                    let stored
                            | dialect `elem` [SQLite, DuckDB] =
                                boundSourceOrderRead
                                    ObserveStoredPeers
                                    ctx
                                    sc
                                    (\source -> mapMaybe (rawStoredColumn source) values)
                            | otherwise = Nothing
                        projection = (Just bodySpan, stored, (map (: []) values, selectOutputColumns ctx sc))
                    case values of
                        [_] -> Just projection
                        _ | not (null values) && all fixedSetSlot values -> Just projection
                        _ -> Nothing
        -- Pair only positions whose shape cannot expand. In particular, a
        -- function such as DuckDB's struct UNNEST may contribute extra slots.
        fixedSetSlot expr
            | Just (L _ value, _) <- rawValueCollation dialect expr = fixedSetSlot value
        fixedSetSlot (AST.ExprParen (L _ value)) = fixedSetSlot value
        fixedSetSlot AST.ExprNull = True
        fixedSetSlot expr = isJust (rawValueColumnName dialect expr) || isNonNullScalarLiteral expr
        rawSetInput producer exprs
            | any (isJust . rawValueColumnName dialect . rawComparedValue) exprs = maybeToList producer
            | otherwise = []
        rawComparedValue expr = maybe expr (locValue . fst) (rawValueCollation dialect expr)
        rawStoredColumn = boundRawSourceColumn ctx
        rawColumnName (AST.ExprColumn (L _ name)) = Just name
        rawColumnName (AST.ExprParen (L _ inner)) = rawColumnName inner
        rawColumnName _ = Nothing

recordPeerSourceRead :: PeerSourceRead -> VisitM ()
recordPeerSourceRead = \case
    ObserveSourceOrder use span' -> recordScanOrderInputsFor use [span']
    ObserveStoredPeers span' cols -> recordStoredPeer span' (StoredPeerValue cols)
    ObservePredicateOrderWitnesss span' cols -> recordStoredPeer span' (BoundPredicateOrder cols)
    where
        recordStoredPeer span' use =
            modify' (\s -> s {vsStoredPeerInputs = (span', use) : vsStoredPeerInputs s})

recordScanOrderInputs :: [ByteSpan] -> VisitM ()
recordScanOrderInputs = recordScanOrderInputsFor ScanOrderValue

recordScanOrderInputsFor :: ScanOrderUse -> [ByteSpan] -> VisitM ()
recordScanOrderInputsFor _ [] = pure ()
recordScanOrderInputsFor use spans =
    modify' (\s -> s {vsScanOrderInputs = [(sp, use) | sp <- spans] ++ vsScanOrderInputs s})

-- A single plain aggregate count observes nullness, not the first input row.
singleCountProjection :: AnalysisContext -> AST.Query -> Bool
singleCountProjection ctx q = case locValue (AST.queryBody q) of
    AST.QueryBodySelect sc
        | isNothing (AST.selectGrouping sc)
        , isNothing (AST.selectHaving sc)
        , isNothing (AST.selectQualify sc)
        , [L _ item] <- AST.selectItems sc ->
            isOrderInsensitiveCountExpr ctx (locValue (AST.selectItemExpr item))
    _ -> False

recordTableCommands :: ByteSpan -> AST.QueryBody -> VisitM ()
recordTableCommands sp = \case
    AST.QueryBodyTable (L tblSp name) onlyFlag -> do
        ctx <- gets vsContext
        recordRelationWith (relationRef ctx name) tblSp 0 Nothing onlyFlag
        modify' (\s -> s {vsWholeRows = WholeRowSource tblSp : vsWholeRows s})
    AST.QueryBodySet _ _ (L spL l) (L spR r) -> do
        recordTableCommands spL l
        recordTableCommands spR r
    _ -> pure ()
    where
        _unusedSp = sp

visitQueryBody :: AST.QueryBody -> VisitM ()
visitQueryBody = \case
    AST.QueryBodySelect sc -> visitSelectCore sc
    AST.QueryBodyFrom sc -> visitSelectCore sc
    AST.QueryBodySet _ _ (L _ l) (L _ r) -> visitQueryBody l >> visitQueryBody r
    AST.QueryBodyValues rows -> traverse_ (traverse_ visitLocatedExpr) rows
    AST.QueryBodyTable _ _ -> pure ()
    AST.QueryBodyParen (L _ iq) -> visitQuery iq

visitSelectCore :: AST.SelectCore -> VisitM ()
visitSelectCore sc = do
    ctx <- gets vsContext
    selScopes <- gets vsSelectScopes
    case selScopes of
        (Just prev : _) -> do
            stk <- gets vsAliasScopeStack
            when (listToMaybe stk == Just prev) $
                modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})
        _ -> pure ()
    parent <- currentAliasScope
    unless (null selScopes) do
        aliases <- gets vsAliases
        let scope = Seq.length aliases
            entry = AliasScope (Just parent) [] Nothing Nothing 0
        modify' \s ->
            s
                { vsAliases = aliases Seq.|> entry
                , vsAliasScopeStack = scope : vsAliasScopeStack s
                , vsSelectScopes = Just scope : drop 1 (vsSelectScopes s)
                }
    nested <- gets vsNestedDmlDepth
    when (nested == 0) do
        when (isJust (AST.selectInto sc)) $
            modify' (\s -> s {vsSelectIntoCount = vsSelectIntoCount s + 1})
        recordStars ctx (selectStars (ctxDialect ctx) sc)
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs -> traverse_ visitLocatedExpr exprs
        _ -> pure ()
    let dialect = ctxDialect ctx
        lateralAliases = dialect `elem` [DuckDB, ClickHouse]
        allowWhere = dialect `elem` [SQLite, DuckDB, ClickHouse]
        allowHaving = dialect `elem` [SQLite, MySQL, MariaDB, DuckDB, ClickHouse]
        withAllowAliases flag act = do
            prev <- gets vsExactAllowSelectAliases
            modify' (\s -> s {vsExactAllowSelectAliases = flag})
            _ <- act
            modify' (\s -> s {vsExactAllowSelectAliases = prev})
    selectScopeIdx <- currentAliasScope
    forM_ (AST.selectItems sc) \(L _ item) -> do
        withAllowAliases lateralAliases (visitLocatedExpr (AST.selectItemExpr item))
        forM_ (AST.selectItemAlias item) \(L _ alias) ->
            let ident = canonicalIdent ctx IdentColumn (locValue (AST.aliasName alias))
             in modify' (\s -> s {vsSelectAliases = Set.insert (selectScopeIdx, ident) (vsSelectAliases s)})
    case AST.selectInto sc of
        Just (L _ (AST.SelectIntoUserVars vars)) ->
            forM_ vars \(L _ raw) ->
                recordUserVar (canonicalIdent ctx IdentOther (AST.NamePart raw False))
        _ -> pure ()
    withAllowAliases False (traverse_ visitFromClause (AST.selectFrom sc))
    withAllowAliases
        (dialect == ClickHouse)
        (traverse_ (visitLocatedExpr . locValue) (AST.selectPrewhere sc))
    withAllowAliases allowWhere (traverse_ visitLocatedExpr (AST.selectWhere sc))
    withAllowAliases True (traverse_ (visitGroupByItem . locValue) (AST.selectGroupBy sc))
    withAllowAliases allowHaving (traverse_ visitLocatedExpr (AST.selectHaving sc))
    withAllowAliases
        False
        (forM_ (AST.selectWindows sc) \(L _ wd) -> visitWindowSpec (AST.windowDefSpec wd))
    withAllowAliases lateralAliases (traverse_ (visitLocatedExpr . locValue) (AST.selectQualify sc))
    drainPendingScalars False

recordStars :: AnalysisContext -> [ProjectionStar] -> VisitM ()
recordStars _ [] = pure ()
recordStars ctx stars = do
    scopeIdx <- currentAliasScope
    traverse_ (recordStar ctx scopeIdx) stars

recordStar :: AnalysisContext -> Int -> ProjectionStar -> VisitM ()
recordStar ctx scopeIdx = \case
    StarAll -> modify' (\s -> s {vsWholeRows = WholeRowProjection [] scopeIdx : vsWholeRows s})
    StarQualified name -> case ctxDialect ctx of
        -- PostgreSQL also admits composite values inside expressions,
        -- so its general expression visitor records these.
        PostgreSQL -> pure ()
        -- A qualifier with no matching relation can name a STRUCT
        -- column. Retain the visible sources until it can be bound.
        DuckDB -> recordQualifiedWholeRow WholeRowComposite ctx scopeIdx name
        _ -> recordQualifiedWholeRow WholeRowProjection ctx scopeIdx name
    StarComposite -> modify' (\s -> s {vsUnmodeledTableSource = True})

recordQualifiedWholeRow ::
    ([Text] -> Int -> WholeRowUse) -> AnalysisContext -> Int -> AST.Name -> VisitM ()
recordQualifiedWholeRow use ctx scope name = case nameParts ctx IdentRelation name of
    Just parts -> modify' (\s -> s {vsWholeRows = use (map Core.identText parts) scope : vsWholeRows s})
    Nothing -> modify' (\s -> s {vsUnmodeledTableSource = True})

-- PostgreSQL resolves output aliases only as standalone names in ORDER/GROUP BY,
-- not as input names inside scalar expressions. Parentheses preserve a bare name.
visitOutputAliasExpr :: Located AST.Expr -> VisitM ()
visitOutputAliasExpr expr = do
    dialect <- gets (ctxDialect . vsContext)
    previous <- gets vsExactAllowSelectAliases
    if dialect == PostgreSQL && not (bareName (locValue expr))
        then do
            modify' (\s -> s {vsExactAllowSelectAliases = False})
            visitLocatedExpr expr
            modify' (\s -> s {vsExactAllowSelectAliases = previous})
        else visitLocatedExpr expr
    where
        bareName (AST.ExprColumn (L _ (AST.Name [_]))) = True
        bareName (AST.ExprParen inner) = bareName (locValue inner)
        bareName _ = False

visitGroupByItem :: AST.GroupByItem -> VisitM ()
visitGroupByItem = \case
    AST.GroupByExpr e -> visitOutputAliasExpr e
    AST.GroupByDirected e _ -> visitOutputAliasExpr e
    AST.GroupByParens xs -> traverse_ (visitGroupByItem . locValue) xs
    AST.GroupByGroupingSets xs -> traverse_ (visitGroupByItem . locValue) xs
    AST.GroupByRollup xs -> traverse_ (visitGroupByItem . locValue) xs
    AST.GroupByCube xs -> traverse_ (visitGroupByItem . locValue) xs

visitFromClause :: AST.FromClause -> VisitM ()
visitFromClause (AST.FromClause refs) = do
    dialect <- gets (ctxDialect . vsContext)
    -- SQLite groups comma and explicit joins left to right. ClickHouse
    -- rewrites commas to CROSS JOINs. An implicit key can therefore bind to
    -- a preceding comma input, but not to an enclosing or following input.
    let leftStart =
            if dialect `elem` [SQLite, ClickHouse]
                then spanStart . locSpan . AST.tableRefSource . locValue <$> listToMaybe refs
                else Nothing
    traverse_ (visitTableRefFrom leftStart . locValue) refs

visitTableRef :: AST.TableRef -> VisitM ()
visitTableRef = visitTableRefFrom Nothing

visitTableRefFrom :: Maybe Int -> AST.TableRef -> VisitM ()
visitTableRefFrom mLeftStart ref = do
    dialect <- gets (ctxDialect . vsContext)
    let duckdb = dialect == DuckDB
    nested <- gets vsNestedDmlDepth
    when (nested == 0) do
        factorIdx <- nextFactor
        visitTableSource
            False
            factorIdx
            (AST.tableRefOnly ref)
            (AST.tableRefAlias ref)
            (AST.tableRefSource ref)
        when (hasColumnAliases ref) do
            scopeIdx <- currentAliasScope
            ctx <- gets vsContext
            let unwrapLat (L _ (AST.TableSourceLateral inner)) = unwrapLat inner
                unwrapLat (L sp _) = sp
                srcSp = unwrapLat (AST.tableRefSource ref)
                mAliasName =
                    canonicalIdentText ctx IdentRelation . locValue . AST.aliasName . locValue <$> AST.tableRefAlias ref
            modify' \s ->
                s
                    { vsColumnAliasedSpans = Set.insert srcSp (vsColumnAliasedSpans s)
                    , vsColumnAliasedNames =
                        maybe id (Set.insert . (scopeIdx,)) mAliasName (vsColumnAliasedNames s)
                    }
        when (ordinaryJoinDialect dialect && hasColumnAliases ref) $
            modify'
                (\s -> s {vsJoinInputColumnAliases = locSpan (AST.tableRefSource ref) : vsJoinInputColumnAliases s})
    traverse_ visitRecordDefinition (AST.tableRefRowsFromDefinition ref)
    case locValue (AST.tableRefSource ref) of
        AST.TableSourceName (L nameSp name) -> do
            recordIndexHint name (AST.tableRefIndexHint ref)
            when (nested == 0 && AST.tableRefHasMySQLModifiers ref) $
                modify' (\s -> s {vsMySQLTableAccess = nameSp : vsMySQLTableAccess s})
            -- A DuckDB positional alias list changes the names used in the match.
            -- Until bound to catalog columns, those names must not narrow reads.
            when
                (duckdb && hasColumnAliases ref)
                $ modify' (\s -> s {vsWholeRows = WholeRowSource nameSp : vsWholeRows s})
        AST.TableSourceParens _ | duckdb && isJust (AST.tableRefAlias ref) -> do
            -- A group alias can name any of the group's output columns. Their
            -- mapping back to particular tables is not represented.
            let ByteSpan start end = locSpan (AST.tableRefSource ref)
            modify' \s ->
                let groupReads =
                        [ WholeRowSource sp | u <- vsRelations s, let sp = relSpan u, spanStart sp >= start, spanEnd sp <= end
                        ]
                 in s {vsWholeRows = groupReads ++ vsWholeRows s}
        _ -> pure ()
    when (nested == 0 && isJust (AST.tableRefSystemTime ref)) $
        modify' (\s -> s {vsMariaDBSystemTime = locSpan (AST.tableRefSource ref) : vsMariaDBSystemTime s})
    traverse_ visitLocatedExpr (AST.tableRefSystemTimeExpressions ref)
    forM_ (AST.tableRefSample ref) \(L _ sample) -> case sample of
        AST.DuckDBTableSample _ -> modify' (\s -> s {vsDuckDBTableSample = True})
        _ -> traverse_ visitLocatedExpr (AST.tableSampleExpressions sample)
    ctx <- gets vsContext
    let leftStart = fromMaybe (spanStart (locSpan (AST.tableRefSource ref))) mLeftStart
        bareLeft
            | isNothing mLeftStart
            , not (hasColumnAliases ref)
            , AST.TableSourceName (L nameSp tblName) <- locValue (AST.tableRefSource ref)
            , Just target <- relationRef ctx tblName =
                Just (nameSp, target)
            | otherwise = Nothing
    foldM_
        (visitJoin dialect nested leftStart)
        (AST.tableSourceCarriesRowsFrom (locValue (AST.tableRefSource ref)), bareLeft)
        (AST.tableRefJoins ref)

visitJoin ::
    SQLDialect ->
    Int ->
    Int ->
    (Bool, Maybe (ByteSpan, Core.NameRef)) ->
    Located AST.JoinClause ->
    VisitM (Bool, Maybe (ByteSpan, Core.NameRef))
visitJoin dialect nested leftStart (leftRowsFrom, mBareLeft) (L sp j) = do
    scope <- currentAliasScope
    when (nested == 0 && AST.joinPairsByPosition j) $
        modify' (\s -> s {vsPositionalInputs = ByteSpan leftStart (spanEnd sp) : vsPositionalInputs s})
    case AST.joinRightInput j of
        AST.JoinOutputTable (L rhsSpan rhs) -> do
            -- ASOF chooses a right-side candidate; equal match keys
            -- can leave that choice dependent on the right input order.
            when (nested == 0) $ case (dialect, AST.joinKind j) of
                (DuckDB, AST.JoinAsof _) -> recordScanOrderInputs [rhsSpan]
                _ -> pure ()
            visitTableRef rhs
            visitConstraint [scope]
        AST.JoinMatchOnlyTable (L _ rhs) ->
            withLocalBindings scope \rightScope ->
                visitTableRef rhs >> visitConstraint [scope, rightScope]
        AST.JoinArrayExpressions items -> do
            ctx <- gets vsContext
            forM_ items \(L _ item) -> do
                visitLocatedExpr (AST.arrayJoinExpr item)
                forM_ (AST.arrayJoinAlias item) \(L _ aliasPart) ->
                    let ident = canonicalIdent ctx IdentColumn aliasPart
                     in modify' (\s -> s {vsArrayJoinAliases = Set.insert (scope, ident) (vsArrayJoinAliases s)})
            visitConstraint [scope]
    pure (joinedRowsFrom, Nothing)
    where
        joinedRowsFrom = leftRowsFrom || AST.joinRightCarriesRowsFrom j
        -- Keep the established DuckDB and STRAIGHT_JOIN policies unless the
        -- existing ROWS FROM path requires scoped inputs.
        scopedKeys =
            dialect == ClickHouse
                || joinedRowsFrom
                || ordinaryScopedJoinKeys dialect j
        recordExactUsing cols = do
            ctx <- gets vsContext
            uses <- gets vsRelations
            let isCteSpan targetSp = any (\u -> relSpan u == targetSp && relIsCte u) uses
                colIdents = map (canonicalIdent ctx IdentColumn . locValue) cols
                bareRight = case AST.joinRightInput j of
                    AST.JoinOutputTable (L _ rhs)
                        | null (AST.tableRefJoins rhs)
                        , not (hasColumnAliases rhs)
                        , AST.TableSourceName (L rhsSp rhsName) <- locValue (AST.tableRefSource rhs)
                        , Just rhsTarget <- relationRef ctx rhsName ->
                            Just (rhsSp, rhsTarget)
                    _ -> Nothing
                exactTargets =
                    [ (tSp, tRef)
                    | Just (tSp, tRef) <- [mBareLeft, bareRight]
                    , not (isCteSpan tSp)
                    ]
                entries = [(tSp, tRef, col) | (tSp, tRef) <- exactTargets, col <- colIdents]
            unless (null entries) $
                modify' (\s -> s {vsExactUsingCols = entries ++ vsExactUsingCols s})
        visitConstraint inputScopes = case AST.joinConstraint j of
            Just (AST.JoinOn e) -> visitLocatedExpr e
            Just (AST.JoinUsing cols) | nested == 0 && scopedKeys -> do
                ctx <- gets vsContext
                recordExactUsing cols
                markJoinInputs (map (canonicalIdent ctx IdentColumn . locValue) cols)
            Just (AST.JoinUsing cols) | nested == 0 -> do
                recordExactUsing cols
                recordUnqualifiedMatchKeys cols
            Nothing | AST.joinNatural j && nested == 0 && scopedKeys -> markJoinInputs []
            Nothing | AST.joinNatural j && nested == 0 -> do
                -- Without catalog column binding the NATURAL match can use any column.
                let wholeRows = map (WholeRowProjection []) inputScopes
                modify' (\s -> s {vsWholeRows = wholeRows ++ vsWholeRows s})
            _ -> pure ()
        -- Record the key on every possible input of this join tree, not
        -- siblings or correlated outer relations. A derived query already
        -- visits its projection in its own scope. Without a catalog neither
        -- NATURAL's intersection nor positional alias mappings are known.
        markJoinInputs keys = do
            scope <- currentAliasScope
            modify' \s ->
                let belongs u =
                        relScope u == scope && containsSpan (ByteSpan leftStart (spanEnd sp)) (relSpan u)
                    whole u =
                        null keys || any (`containsSpan` relSpan u) (vsJoinInputColumnAliases s)
                    addKeys u
                        | belongs u && not (whole u) = u {relJoinKeys = relJoinKeys u ++ keys}
                        | otherwise = u
                    uses = vsRelations s
                 in s
                        { vsRelations = map addKeys uses
                        , vsWholeRows = [WholeRowSource (relSpan u) | u <- uses, belongs u, whole u] ++ vsWholeRows s
                        }
        containsSpan (ByteSpan a b) (ByteSpan start end) = a <= start && end <= b

-- | Match keys are read from both sides even when neither is projected.
recordUnqualifiedMatchKeys :: [Located AST.NamePart] -> VisitM ()
recordUnqualifiedMatchKeys cols = do
    ctx <- gets vsContext
    scope <- currentAliasScope
    let keys = [([canonicalIdentText ctx IdentColumn p], scope) | L _ p <- cols]
    modify' (\s -> s {vsColumns = keys ++ vsColumns s})

{- | Capture only existing parent bindings; do not leak the child's aliases.
Used by join predicates and the write side of a PostgreSQL INSERT.
-}
withLocalBindings :: Int -> (Int -> VisitM ()) -> VisitM ()
withLocalBindings parent action = do
    aliases <- gets vsAliases
    let scope = Seq.length aliases
        parentState = Seq.lookup parent aliases
        entry = AliasScope (Just parent) [] (length . asAliases <$> parentState) (asFactors <$> parentState) 0
    modify'
        (\s -> s {vsAliases = aliases Seq.|> entry, vsAliasScopeStack = scope : vsAliasScopeStack s})
    action scope
    modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})

recordIndexHint :: AST.Name -> Maybe (Located AST.SqliteIndexHint) -> VisitM ()
recordIndexHint table hint = forM_ hint \case
    L _ (AST.IndexedBy _) -> do
        ctx <- gets vsContext
        forM_ (relationRef ctx table) \ref ->
            modify' (\s -> s {vsIndexHints = ref : vsIndexHints s})
    L _ AST.NotIndexed -> pure ()

visitTableSource ::
    Bool -> Int -> Bool -> Maybe (Located AST.Alias) -> Located AST.TableSource -> VisitM ()
visitTableSource lateral factorIdx onlyFlag mAlias (L srcSpan src) = do
    ctx <- gets vsContext
    let markUnnamedOpaque =
            when (isNothing mAlias) do
                sc <- currentAliasScope
                modify' (\s -> s {vsOpaqueScopes = Set.insert sc (vsOpaqueScopes s)})
    case src of
        AST.TableSourceLateral (L _ inner) ->
            visitTableSource True factorIdx onlyFlag mAlias (L srcSpan inner)
        AST.TableSourceSimplifiedPivot (L _ p) -> do
            parent <- currentAliasScope
            withLocalBindings parent $ \_ -> visitPivot p
            markUnnamedOpaque
            recordAliasOpt mAlias Nothing
        AST.TableSourceFixedPivot inner inputAlias spec -> do
            parent <- currentAliasScope
            withLocalBindings parent $ \_ -> do
                visitTableSource lateral factorIdx onlyFlag inputAlias inner
                recordStars ctx [StarAll]
                visitLocatedExpr (AST.fixedPivotAggregate spec)
            case mAlias of
                Nothing -> recordOpaqueNamedAlias "__unnamed_pivot"
                Just (L _ written) -> recordAlias written Nothing
        AST.TableSourceUnpivot inner inputAlias _ -> do
            parent <- currentAliasScope
            withLocalBindings parent $ \_ -> do
                visitTableSource lateral factorIdx onlyFlag inputAlias inner
                recordStars ctx [StarAll]
            -- The transform hides its input alias even without an explicit alias.
            case mAlias of
                Nothing -> recordOpaqueNamedAlias "__unnamed_pivot"
                Just (L _ written) -> recordAlias written Nothing
        AST.TableSourceName name -> recordNamedRelation LookupRelation factorIdx onlyFlag mAlias name
        AST.TableSourceFunction (L _ fn) -> do
            markUnnamedOpaque
            visitTableFunction ctx fn >>= recordAliasOpt mAlias
            visitFunctionCallArgs fn
        AST.TableSourceRowsFrom items -> do
            forM_ items \(L _ child) -> do
                let call@(L sp fn) = AST.rowsFromCall child
                mSeq <- gets vsSequences
                forM_ mSeq \seqSt ->
                    modify' (\s -> s {vsSequences = Just (recordSequenceExpr ctx sp (AST.ExprCall call) seqSt)})
                _ <- visitTableFunction ctx fn
                visitFunctionCallArgs fn
                traverse_ visitRecordDefinition (AST.rowsFromDefinition child)
            -- A zipped result has one alias, not one binding per child.
            markUnnamedOpaque
            recordAliasOpt mAlias Nothing
        AST.TableSourceSpecialFunc (L fnSpan _) exprs -> do
            modify' (\s -> s {vsIgnoredRelationSpans = fnSpan : vsIgnoredRelationSpans s})
            markUnnamedOpaque
            recordAliasOpt mAlias Nothing
            traverse_ visitLocatedExpr exprs
        AST.TableSourceSubquery (L _ q) -> do
            scopeIdx <- currentAliasScope
            aliases <- gets vsAliases
            let aliasLimit
                    | ctxDialect ctx == SQLite = 0
                    | otherwise = maybe 0 (length . asAliases) (Seq.lookup scopeIdx aliases)
                -- DuckDB permits correlation to preceding FROM items without LATERAL.
                factorLimit = if lateral || ctxDialect ctx == DuckDB then factorIdx else 0
                bodySpan = locSpan (AST.queryBody q)
                -- An implicit result name can change when SQLite rewrites
                -- the input column of a stored query during a rename.
                outputs
                    | ctxSqliteValidationReads ctx
                    , AST.QueryBodySelect sc <- locValue (AST.queryBody q) =
                        [ canonicalIdent ctx IdentColumn (locValue (AST.aliasName name))
                        | L _ item <- AST.selectItems sc
                        , Just (L _ name) <- [AST.selectItemAlias item]
                        ]
                    | otherwise = []
            modify' (\s -> s {vsPendingDerivedLimits = Just (bodySpan, aliasLimit, factorLimit)})
            markUnnamedOpaque
            forM_ mAlias (\(L _ alias) -> recordAliasTarget alias (AliasLocal outputs))
            visitQuery q
            modify' (\s -> s {vsPendingDerivedLimits = Nothing})
        AST.TableSourceValues rows -> do
            markUnnamedOpaque
            recordAliasOpt mAlias Nothing
            traverse_ (traverse_ visitLocatedExpr) rows
        AST.TableSourceParens fc -> do
            let target =
                    if ordinaryJoinDialect (ctxDialect ctx)
                        then AliasGroup srcSpan
                        else AliasLocal []
            forM_ mAlias (\(L _ alias) -> recordAliasTarget alias target)
            visitFromClause fc

-- Stored ordinary views execute these observations at read time rather than
-- freezing the catalog or physical order when the definition is bound.
visitorViewReadEffects :: VisitorState -> [Core.ReadFact] -> Set.Set Core.ViewReadEffect
visitorViewReadEffects visitor sources =
    Set.fromList
        ( [Core.SamplePhysicalOrder | vsDuckDBTableSample visitor]
            ++ [ Core.ObserveLiveCatalog
               | vsReadsLiveStorageCatalog visitor
                    || ( ctxDialect (vsContext visitor) `elem` [DuckDB, ClickHouse, MySQL, MariaDB]
                            && visitorReadsCatalog visitor sources
                       )
               ]
            -- SQLite metadata calls contain catalog-name literals, not
            -- identifiers rewritten by ALTER TABLE RENAME. Reobserve those
            -- names at execution time, including a recreated old name.
            ++ [ Core.ObserveStoredRelation fact
               | ctxDialect (vsContext visitor) == SQLite
               , fact <- vsImplicitRelationReads visitor
               , Core.readMode fact == Core.ReadSchema
               ]
            ++ map Core.ExpandDuckMacro (vsDuckMacroCalls visitor)
            ++ [ Core.ReadDuckVariable name
               | ctxDialect (vsContext visitor) == DuckDB
               , name <- map Just (vsUserVars visitor) ++ [Nothing | vsUnknownUserVarRead visitor]
               ]
        )

-- The same sequence effects can be delayed by either a stored query or a
-- stored column. Binding-only observations do not execute these writes.
visitorDuckSequenceReadEffects :: VisitorState -> Set.Set Core.ViewReadEffect
visitorDuckSequenceReadEffects visitor =
    Set.fromList
        [ effect
        | ctxDialect ctx == DuckDB
        , state <- maybeToList (vsSequences visitor)
        , effect <-
            map Core.ReadDuckSequence (seqReads state)
                ++ [ Core.WriteStoredSequence
                        (Core.SequenceWrite ref (semSequenceTransactional (dialectSemantics (ctxProfile ctx))))
                   | ref <- seqWrites state
                   ]
        ]
    where
        ctx = vsContext visitor

-- The caller has excluded the definition target and lexical names from these inputs.
visitorReadsCatalog :: VisitorState -> [Core.ReadFact] -> Bool
visitorReadsCatalog visitor sources =
    vsReadsCatalogExpression visitor
        || any (catalogSource (ctxDialect (vsContext visitor)) . Core.readSource) sources

-- Keep the same conservative catalog-read dependency as information_schema
-- without reclassifying unrelated table functions or matching aliases.
duckCatalogFunction :: AnalysisContext -> AST.FunctionCall -> Maybe Bool
duckCatalogFunction ctx fn
    | ctxDialect ctx == DuckDB
    , null (AST.functionParamArgs fn)
    , null (AST.functionArgs fn)
    , fnName : qualifiers <-
        reverse
            (map (canonicalIdentText ctx IdentOther . locValue) (AST.nameParts (locValue (AST.functionName fn))))
    , fnName
        `elem` [ "duckdb_tables"
               , "duckdb_columns"
               , "duckdb_views"
               , "duckdb_types"
               , "duckdb_sequences"
               , "duckdb_schemas"
               , "duckdb_indexes"
               , "duckdb_constraints"
               , "duckdb_functions"
               ] =
        case qualifiers of
            [] -> Just False
            ["main"] -> Just False
            ["system"] -> Just False
            ["main", "system"] -> Just True
            _ -> Nothing
    | otherwise = Nothing

-- ClickHouse function identifiers are case-sensitive. Do not recognize
-- qualified names or similarly named functions from other dialects.
clickHouseFunctionNamed :: AnalysisContext -> [Text] -> AST.FunctionCall -> Bool
clickHouseFunctionNamed ctx names fn =
    ctxDialect ctx == ClickHouse
        && case AST.nameParts (locValue (AST.functionName fn)) of
            [L _ part] -> unquoteNamePart part `elem` names
            _ -> False

-- joinGet names a physical Join table, not a FROM alias or CTE. For
-- expressions or unusual spellings keep the catalog history rather than
-- trying to interpret ClickHouse constant expressions or escape syntax.
clickHouseJoinTarget :: AnalysisContext -> AST.FunctionCall -> Maybe Core.NameRef
clickHouseJoinTarget ctx fn = do
    first : _ <- pure (AST.functionArgs fn)
    raw <- clickHouseStringArg first
    clickHousePhysicalTarget ctx (T.splitOn "." raw)

-- hasColumnInTable takes separate database and table arguments, not one
-- dotted name. Only its three-argument form unambiguously names local storage.
clickHouseColumnTarget :: AnalysisContext -> AST.FunctionCall -> Maybe Core.NameRef
clickHouseColumnTarget ctx fn = do
    [db, table, _] <- pure (AST.functionArgs fn)
    parts <- traverse clickHouseStringArg [db, table]
    clickHousePhysicalTarget ctx parts

clickHouseStringArg :: Located AST.FunctionArg -> Maybe Text
clickHouseStringArg (L _ (AST.FunctionArgExpr (L _ (AST.ExprLiteral lit@(AST.Literal LitString _))))) =
    decodeStringLiteral lit
clickHouseStringArg _ = Nothing

clickHousePhysicalTarget :: AnalysisContext -> [Text] -> Maybe Core.NameRef
clickHousePhysicalTarget ctx parts = do
    guard
        (length parts <= 2 && all (\p -> not (T.null p) && T.all (\c -> isAlphaNum c || c == '_') p) parts)
    pure
        (relationFromParts ClickHouse (map (foldIdentText (ctxIdentRules ctx) IdentRelation False) parts))

recordClickHouseLookup :: Core.ReadMode -> Maybe Core.NameRef -> VisitM ()
recordClickHouseLookup mode = \case
    Just ref ->
        modify'
            (\s -> s {vsImplicitRelationReads = Core.ReadFact ref mode [] False : vsImplicitRelationReads s})
    Nothing -> modify' (\s -> s {vsReadsLiveStorageCatalog = True})

duckMacroCall ::
    AnalysisContext -> Core.DuckMacroKind -> AST.FunctionCall -> Maybe Core.DuckMacroRef
duckMacroCall ctx kind fn = do
    guard (not (Set.null (ctxDuckMacroNames ctx)) && isUnmodifiedCall fn)
    ref <- relationRef ctx (locValue (AST.functionName fn))
    let name = Core.nameRefName ref
    part <- Core.nameLast name
    guard (Core.nameParts name /= [Core.Ident "system", Core.Ident "main", part])
    guard ((kind, part) `Set.member` ctxDuckMacroNames ctx)
    pure (Core.DuckMacroRef kind ref)

recordMacroCall :: Core.DuckMacroCall -> VisitM ()
recordMacroCall ref = modify' (\s -> s {vsDuckMacroCalls = ref : vsDuckMacroCalls s})

-- query_table accepts a literal name or a list of names. Never evaluate
-- SQL to manufacture a name. Whitespace outside quotes is significant
-- here, unlike search_path entries parsed by literalRelationName.
duckQueryTable :: AnalysisContext -> AST.FunctionCall -> Maybe (Bool, [Core.NameRef])
duckQueryTable ctx fn = do
    guard (ctxDialect ctx == DuckDB && isUnmodifiedCall fn)
    let name =
            map (canonicalIdentText ctx IdentOther . locValue) (AST.nameParts (locValue (AST.functionName fn)))
    guard
        ( name
            `elem` [ ["query_table"]
                   , ["main", "query_table"]
                   , ["system", "query_table"]
                   , ["system", "main", "query_table"]
                   ]
        )
    targets <- case map locValue (AST.functionArgs fn) of
        [AST.FunctionArgExpr (L _ (AST.ExprArray xs))] -> names xs
        [AST.FunctionArgExpr (L _ (AST.ExprArray xs)), AST.FunctionArgExpr (L _ (AST.ExprBoolean _))] -> names xs
        [AST.FunctionArgExpr arg] -> pure <$> duckLiteralTable ctx arg
        _ -> Nothing
    pure (name == ["system", "query_table"], targets)
    where
        names xs = guard (not (null xs)) >> traverse (duckLiteralTable ctx) xs

duckLiteralTable :: AnalysisContext -> Located AST.Expr -> Maybe Core.NameRef
duckLiteralTable ctx (L _ (AST.ExprLiteral lit@(AST.Literal LitString _))) = do
    txt <- decodeStringLiteral lit
    parts <- splitIdentifierList '.' txt
    guard (length parts <= 3 && all (\p -> T.strip p == p && not (T.any (== '\0') p)) parts)
    Core.Name identifiers <- literalRelationName (ctxIdentRules ctx) txt
    pure (relationFromParts DuckDB identifiers)
duckLiteralTable _ _ = Nothing

duckTableInfo :: AnalysisContext -> AST.FunctionCall -> Maybe (Bool, Core.NameRef)
duckTableInfo ctx fn = do
    guard (ctxDialect ctx == DuckDB && isUnmodifiedCall fn)
    let parts =
            map (canonicalIdentText ctx IdentOther . locValue) (AST.nameParts (locValue (AST.functionName fn)))
    guard
        ( parts
            `elem` [ ["pragma_table_info"]
                   , ["main", "pragma_table_info"]
                   , ["system", "pragma_table_info"]
                   , ["system", "main", "pragma_table_info"]
                   ]
        )
    [L _ (AST.FunctionArgExpr arg)] <- pure (AST.functionArgs fn)
    target <- duckLiteralTable ctx arg
    pure (parts == ["system", "pragma_table_info"], target)

visitTableFunction :: AnalysisContext -> AST.FunctionCall -> VisitM (Maybe [Text])
visitTableFunction ctx fn = do
    let fnName = locValue (AST.functionName fn)
        fnNameSpan = locSpan (AST.functionName fn)
        macro = duckMacroCall ctx Core.TableMacro fn
        fnArgs = map locValue (AST.functionParamArgs fn ++ AST.functionArgs fn)
        paths = extractPathsFromFunctionArgs fnArgs
        ignored = modify' (\s -> s {vsIgnoredRelationSpans = fnNameSpan : vsIgnoredRelationSpans s})
        -- A macro can shadow an unqualified catalog function.
        unmodeled = modify' (\s -> s {vsUnmodeledRelationSpans = fnNameSpan : vsUnmodeledRelationSpans s})
    -- A named virtual table can hide even an eponymous built-in such as
    -- json_each. Resolve the relation name before deciding which writes its
    -- call needs; do not treat the function name as a physical table if a
    -- lexical CTE hides it.
    when (ctxDialect ctx == SQLite) $
        forM_ (relationRef ctx fnName) \ref -> do
            binding <-
                if Core.nameRefTemp ref
                    then pure LookupRelation
                    else cteBindingAt (Core.nameParts (Core.nameRefName ref)) (spanStart fnNameSpan)
            case binding of
                LookupRelation ->
                    modify'
                        ( \s ->
                            s
                                { vsImplicitRelationReads =
                                    Core.ReadFact ref Core.ReadSqliteTableCall [] False : vsImplicitRelationReads s
                                }
                        )
                _ -> pure ()
    case () of
        _
            | Just (needsNamespaceLookup, targets) <- duckQueryTable ctx fn -> do
                -- system can name both the built-in catalog and a user schema.
                -- A stored view must repeat this lookup at read time too.
                when needsNamespaceLookup $ modify' (\s -> s {vsReadsLiveStorageCatalog = True})
                let physical ref
                        | Core.nameRefTemp ref = pure True
                        | otherwise = do
                            let lexical = case Core.nameParts (Core.nameRefName ref) of
                                    [Core.Ident "main", table] -> [table]
                                    parts -> parts
                            (== LookupRelation) <$> cteBindingAt lexical (spanStart fnNameSpan)
                inputs <- filterM physical targets
                case macro of
                    Just ref -> recordMacroCall (Core.DuckMacroCall ref (Just inputs)) >> ignored
                    Nothing -> do
                        if ctxPureTableEnabled ctx then ignored else unmodeled
                        let facts = [Core.ReadFact ref Core.ReadData [] False | ref <- inputs]
                        modify' (\s -> s {vsImplicitRelationReads = facts ++ vsImplicitRelationReads s})
                pure Nothing
            | Just ref <- macro ->
                recordMacroCall (Core.DuckMacroCall ref Nothing) >> ignored $> Nothing
            | Just (needsNamespaceLookup, target) <- duckTableInfo ctx fn -> do
                ignored
                modify'
                    ( \s ->
                        s
                            { vsImplicitRelationReads = Core.ReadFact target Core.ReadSchema [] False : vsImplicitRelationReads s
                            , vsReadsLiveStorageCatalog = vsReadsLiveStorageCatalog s || needsNamespaceLookup
                            }
                    )
                pure Nothing
            | Just (target, knownSchema) <- sqliteMetadataFunctionTarget ctx fn -> do
                if knownSchema then ignored else unmodeled
                modify'
                    ( \s ->
                        s
                            { vsImplicitRelationReads = Core.ReadFact target Core.ReadSchema [] False : vsImplicitRelationReads s
                            }
                    )
                pure Nothing
            | clickHouseFunctionNamed ctx ["merge"] fn -> do
                -- A Merge table function can select any matching storage,
                -- including tables created after a stored query was defined.
                ignored
                modify' (\s -> s {vsReadsLiveStorageCatalog = True})
                pure Nothing
            | Just explicitSystemCatalog <- duckCatalogFunction ctx fn -> do
                if explicitSystemCatalog then ignored else unmodeled
                modify' (\s -> s {vsReadsCatalogExpression = True})
                pure Nothing
            | isTableGeneratorNameInCtx ctx fnName -> ignored $> Nothing
            | isExternalIOTableFuncInCtx ctx fnName
            , not (null paths) -> do
                ignored
                forM_ paths \path -> do
                    let parts = [Core.Ident path]
                    recordRelationWith (Just (relationFromParts (ctxDialect ctx) parts)) (ByteSpan 0 0) 0 Nothing False
                pure (fmap (: []) (listToMaybe paths))
            | otherwise -> unmodeled $> Nothing

-- The eponymous SQLite metadata tables accept a literal relation name and
-- optional schema. These are catalog names, not SQL references or CTEs.
sqliteMetadataFunctionTarget :: AnalysisContext -> AST.FunctionCall -> Maybe (Core.NameRef, Bool)
sqliteMetadataFunctionTarget ctx fn
    | ctxDialect ctx == SQLite
    , isUnmodifiedCall fn
    , L _ name : reversedQualifiers <- reverse (AST.nameParts (locValue (AST.functionName fn)))
    , length reversedQualifiers <= 1
    , T.toLower (unquoteNamePart name)
        `elem` ["pragma_table_info", "pragma_table_xinfo", "pragma_index_list", "pragma_foreign_key_list"] =
        case map locValue (AST.functionArgs fn) of
            [arg] -> do
                nameRef <- relationFromParts SQLite . pure <$> metadataName arg
                pure (nameRef, knownModuleScope)
            [arg, schemaArg] -> do
                schema@(Core.Ident schemaName) <- metadataName schemaArg
                nameRef <- relationFromParts SQLite . (schema :) . pure <$> metadataName arg
                -- Keep the existing fallback for potentially external schemas.
                pure (nameRef, knownModuleScope && schemaName `elem` ["main", "temp"])
            _ -> Nothing
    | otherwise = Nothing
    where
        -- The function qualifier chooses the module lookup, not the schema
        -- of the table named in its argument; only the second argument does.
        knownModuleScope = case AST.nameParts (locValue (AST.functionName fn)) of
            [_] -> True
            [L _ qualifier, _] -> T.toLower (unquoteNamePart qualifier) `elem` ["main", "temp"]
            _ -> False
        metadataName (AST.FunctionArgExpr (L _ (AST.ExprLiteral lit@(AST.Literal LitString _)))) = do
            name <- decodeStringLiteral lit
            if T.null name || T.any (== '\0') name || "sqlite_" `T.isPrefixOf` T.toLower name
                then Nothing
                else Just (foldIdentText (ctxIdentRules ctx) IdentRelation True name)
        metadataName _ = Nothing

visitRecordDefinition :: Located (NonEmpty (Located AST.FunctionRecordColumn)) -> VisitM ()
visitRecordDefinition =
    traverse_ (recordTypeName . locValue . AST.functionRecordColumnType . locValue) . locValue

-- The lambda body is opaque: it can call a later-defined UDF or read
-- rows that changed after a view expanded the lambda at bind time.
observeClickHouseFunction :: AnalysisContext -> AST.Name -> VisitM ()
observeClickHouseFunction ctx name
    | Set.null names = pure ()
    | Set.member Nothing names || maybe True ((`Set.member` names) . Just) (clickHouseFunctionName name) =
        modify' (\s -> s {vsReadsLiveStorageCatalog = True})
    | otherwise = pure ()
    where
        names = ctxClickHouseFunctionNames ctx

visitFunctionArg :: Located AST.FunctionArg -> VisitM ()
visitFunctionArg (L _ arg) = case arg of
    AST.FunctionArgExpr e -> do
        ctx <- gets vsContext
        unless (Set.null (ctxClickHouseFunctionNames ctx)) $
            forM_ (callbackName (locValue e)) (observeClickHouseFunction ctx)
        visitLocatedExpr e
    AST.FunctionArgNamed _ e -> visitLocatedExpr e
    AST.FunctionArgVariadic e -> visitLocatedExpr e
    AST.FunctionArgNulls e _ -> visitLocatedExpr e
    AST.FunctionArgStar -> pure ()
    where
        -- Higher-order functions take a bare lambda name, e.g. arrayMap(f, xs).
        callbackName (AST.ExprColumn name) = Just (locValue name)
        callbackName (AST.ExprParen e) = callbackName (locValue e)
        callbackName _ = Nothing

visitFunctionCallArgs :: AST.FunctionCall -> VisitM ()
visitFunctionCallArgs fn = do
    traverse_ visitFunctionArg (AST.functionParamArgs fn ++ AST.functionArgs fn)
    traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.functionOrderBy fn)
    traverse_ visitLocatedExpr (AST.functionSeparator fn)
    forM_ (AST.functionLimit fn) \(L _ lim) -> do
        visitLocatedExpr (AST.funcLimitFirst lim)
        traverse_ visitLocatedExpr (AST.funcLimitSecond lim)
    traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.functionWithinGroup fn)
    traverse_ visitLocatedExpr (AST.functionFilter fn)
    case AST.functionOver fn of
        Just (AST.WindowRefSpec spec) -> visitWindowSpec spec
        _ -> pure ()

recordTypeName :: AST.TypeName -> VisitM ()
recordTypeName ty = do
    ctx <- gets vsContext
    modify' \s -> s {vsTypeNames = reverse (typeNameCoreRefs ctx ty) ++ vsTypeNames s}

visitWindowSpec :: AST.WindowSpec -> VisitM ()
visitWindowSpec spec = do
    traverse_ visitLocatedExpr (AST.windowPartitionBy spec)
    traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.windowOrderBy spec)
    forM_ (AST.windowFrame spec) \frame -> do
        visitBound (AST.windowFrameStart frame)
        traverse_ visitBound (AST.windowFrameEnd frame)
    where
        visitBound (AST.BoundPreceding e) = visitLocatedExpr e
        visitBound (AST.BoundFollowing e) = visitLocatedExpr e
        visitBound _ = pure ()

{- | Extract one bare name through parentheses, not an arbitrary expression
or qualified column. A field on such a name can be a relation's field.
-}
parenthesizedName :: Located AST.Expr -> Maybe AST.NamePart
parenthesizedName (L _ (AST.ExprParen inner)) = bareName inner
    where
        bareName (L _ (AST.ExprColumn (L _ (AST.Name [L _ part])))) = Just part
        bareName (L _ (AST.ExprParen expr)) = bareName expr
        bareName _ = Nothing
parenthesizedName _ = Nothing

duckVariableLookupArg :: AnalysisContext -> AST.FunctionCall -> Maybe AST.Expr
duckVariableLookupArg ctx fn
    | ctxDialect ctx == DuckDB
    , map (canonicalIdentText ctx IdentOther . locValue) (AST.nameParts (locValue (AST.functionName fn)))
        `elem` [ ["getvariable"]
               , ["main", "getvariable"]
               , ["system", "getvariable"]
               , ["system", "main", "getvariable"]
               ]
    , null (AST.functionParamArgs fn) =
        case AST.functionArgs fn of
            [L _ (AST.FunctionArgExpr arg)] -> Just (locValue arg)
            [L _ (AST.FunctionArgNamed (L _ name) arg)]
                | canonicalIdentText ctx IdentOther name == "variable_name" -> Just (locValue arg)
            _ -> Nothing
    | otherwise = Nothing

-- This is a possible catalog observation, not proof that the builtin won
-- overload resolution. Keep ordinary function/type effects for shadowing.
postgresLiteralRegclassLookup :: AnalysisContext -> AST.Expr -> Bool
postgresLiteralRegclassLookup ctx expr =
    ctxDialect ctx == PostgreSQL && case expr of
        AST.ExprCall (L _ fn)
            | isUnmodifiedCall fn
            , [L _ (AST.FunctionArgExpr arg)] <- AST.functionArgs fn ->
                catalogName "to_regclass" (AST.nameParts (locValue (AST.functionName fn))) && literal arg
        AST.ExprCast _ arg (L _ ty)
            | null (AST.typeNameArgs ty)
            , null (AST.typeNameSuffix ty)
            , AST.typeNameArrayDims ty == 0 ->
                catalogName "regclass" (AST.typeNameParts ty) && literal arg
        _ -> False
    where
        catalogName name parts =
            map (canonicalIdentText ctx IdentOther . locValue) parts `elem` [[name], ["pg_catalog", name]]
        literal (L _ (AST.ExprLiteral (AST.Literal LitString _))) = True
        literal _ = False

-- A lexical CTE hides a physical table. Ordinary columns or scalar aliases
-- can also win; retain their normal expression reads and the possible table
-- rather than pretending the parser settled ambiguous name binding.
visitNamedInSource :: AnalysisContext -> Located AST.Expr -> VisitM ()
visitNamedInSource ctx (L sp (AST.ExprColumn (L _ name))) =
    forM_ (relationRef ctx name) \ref -> do
        binding <- cteBindingAt (Core.nameParts (Core.nameRefName ref)) (spanStart sp)
        case binding of
            LookupRelation ->
                modify'
                    ( \s ->
                        s {vsImplicitRelationReads = Core.ReadFact ref Core.ReadData [] False : vsImplicitRelationReads s}
                    )
            _ -> pure ()
visitNamedInSource ctx (L _ (AST.ExprParen inner)) = visitNamedInSource ctx inner
visitNamedInSource _ _ = pure ()

visitLocatedExpr :: Located AST.Expr -> VisitM ()
visitLocatedExpr (L sp expr) = do
    ctx <- gets vsContext
    mSeq <- gets vsSequences
    let macro = case expr of
            AST.ExprCall (L _ fn) -> (`Core.DuckMacroCall` Nothing) <$> duckMacroCall ctx Core.ScalarMacro fn
            -- DuckDB binds container membership via contains(rhs,lhs).
            -- Written tuple/subquery IN does not call this overload.
            AST.ExprBinary (AST.OpInExpression _) _ _
                | ctxDialect ctx == DuckDB
                , (Core.ScalarMacro, Core.Ident "contains") `Set.member` ctxDuckMacroNames ctx ->
                    let ref = Core.NameRef (Core.Name [Core.Ident "contains"]) False
                     in Just (Core.DuckMacroCall (Core.DuckMacroRef Core.ScalarMacro ref) (Just []))
            _ -> Nothing
    case macro of
        Just ref -> recordMacroCall ref
        Nothing -> forM_ mSeq \seqSt ->
            modify' (\s -> s {vsSequences = Just (recordSequenceExpr ctx sp expr seqSt)})
    roots <- gets vsIgnoredFunctionRoots
    let ignoredFn = inIgnoredFunctionRoot roots sp
    case expr of
        AST.ExprCall (L _ fn) -> observeClickHouseFunction ctx (locValue (AST.functionName fn))
        _ -> pure ()
    when
        ( postgresLiteralRegclassLookup ctx expr
            && not (maybe False (\st -> inIgnoredFunctionRoot (seqIgnoredRoots st) sp) mSeq)
        )
        (modify' (\s -> s {vsReadsCatalogExpression = True}))
    case expr of
        AST.ExprCall (L _ fn)
            | not ignoredFn
            , readsStorageInCtx ctx fn ->
                modify' (\s -> s {vsReadsLiveStorageCatalog = True})
        AST.ExprCall (L _ fn)
            | not ignoredFn
            , clickHouseFunctionNamed ctx ["joinGet", "joinGetOrNull"] fn ->
                recordClickHouseLookup Core.ReadData (clickHouseJoinTarget ctx fn)
        AST.ExprCall (L _ fn)
            | not ignoredFn
            , clickHouseFunctionNamed ctx ["hasColumnInTable"] fn ->
                recordClickHouseLookup Core.ReadSchema (clickHouseColumnTarget ctx fn)
        AST.ExprCall (L _ fn)
            | not ignoredFn
            , isUnmodifiedCall fn
            , clickHouseFunctionNamed
                ctx
                ["in", "notIn", "globalIn", "globalNotIn", "nullIn", "notNullIn", "globalNullIn", "globalNotNullIn"]
                fn
            , [_, L _ (AST.FunctionArgExpr rhs)] <- AST.functionArgs fn ->
                visitNamedInSource ctx rhs
        AST.ExprCall (L _ fn)
            | not ignoredFn
            , Just arg <- duckVariableLookupArg ctx fn ->
                case arg of
                    AST.ExprLiteral lit
                        | Just name <- decodeStringLiteral lit ->
                            recordUserVar (foldIdentText (ctxIdentRules ctx) IdentOther True name)
                    _ -> modify' (\s -> s {vsUnknownUserVarRead = True})
        _ -> pure ()
    case expr of
        AST.ExprCall (L _ fn)
            | not ignoredFn && isNothing macro && not (isPureDeterministicCallInCtx ctx fn) ->
                modify' (\s -> s {vsHasFunction = True})
        AST.ExprSpecialFunc sc
            | not ignoredFn && not (isSpecialFuncPureDeterministic ctx sc) ->
                modify' (\s -> s {vsHasFunction = True})
        AST.ExprColumn (L _ (AST.Name [L _ part]))
            | not ignoredFn && isNiladicBuiltinName ctx part ->
                modify' (\s -> s {vsHasFunction = True})
        AST.ExprCast _ _ (L _ ty)
            | isPostgresObjectCast ctx ty
            , not (maybe False (\st -> inIgnoredFunctionRoot (seqIgnoredRoots st) sp) mSeq) ->
                -- Even plain EXPLAIN can resolve a literal during binding.
                modify' (\s -> s {vsObjectAliasCast = True})
        AST.ExprLike _ AST.LikeMatch _ _ _
            | not ignoredFn ->
                -- SQLite lowers MATCH to the application-overridable match() function.
                modify' (\s -> s {vsHasFunction = True})
        _ -> pure ()
    when (ctxDialect ctx == SQLite) $
        case expr of
            AST.ExprLike _ AST.LikeLike _ _ _ ->
                modify' (\s -> s {vsSqliteLike = True})
            AST.ExprCall (L _ fn)
                | [L _ part] <- AST.nameParts (locValue (AST.functionName fn))
                , canonicalIdentText ctx IdentOther part == "like"
                , length (AST.functionArgs fn) `elem` [2, 3] ->
                    modify' (\s -> s {vsSqliteLike = True})
            _ -> pure ()
    let mariaBuiltin part = ctxDialect ctx == MariaDB && not (AST.namePartQuoted part)
    when (ctxDialect ctx `elem` [MySQL, MariaDB] && not ignoredFn) $
        case expr of
            AST.ExprCall (L _ fn)
                | isUnmodifiedCall fn
                , [L _ part] <- AST.nameParts (locValue (AST.functionName fn)) ->
                    case (canonicalIdentText ctx IdentOther part, AST.functionArgs fn) of
                        ("last_insert_id", []) -> modify' (\s -> s {vsReadsLastInsertId = True})
                        ("last_insert_id", [_]) -> modify' (\s -> s {vsMaySetLastInsertId = True})
                        ("row_count", []) | mariaBuiltin part -> modify' (\s -> s {vsMariaDBRowCount = True})
                        ("found_rows", []) | mariaBuiltin part -> modify' (\s -> s {vsMariaDBFoundRows = True})
                        _ -> pure ()
            AST.ExprParam AST.ParamSystem raw
                | Just name <- parseSysVarName ctx raw ->
                    if mysqlLastInsertIdVariable name
                        then modify' (\s -> s {vsReadsLastInsertId = True})
                        else
                            when (ctxDialect ctx == MySQL && mysqlSessionVariable name == Just "warning_count") $
                                modify' (\s -> s {vsMySQLWarningCount = True})
            _ -> pure ()
    ignoredVar <- gets (elem sp . vsIgnoredUserVarSpans)
    unless ignoredVar $
        case expr of
            AST.ExprParam AST.ParamUser raw ->
                recordUserVar (canonicalIdent ctx IdentOther (AST.NamePart raw False))
            AST.ExprColumn (L _ (AST.Name (L _ first : _)))
                | isVariableIdent first && not (T.isPrefixOf "@@" (unquoteNamePart first)) ->
                    recordUserVar (canonicalIdent ctx IdentOther first)
            _ -> pure ()
    nested <- gets vsNestedDmlDepth
    when (nested == 0) do
        scopeIdx <- currentAliasScope
        case expr of
            AST.ExprCall (L _ fn)
                | ctxDialect ctx == ClickHouse
                , [L _ part] <- AST.nameParts (locValue (AST.functionName fn)) -> do
                    -- A scalar WITH lambda may be called by name. Retain the
                    -- candidates lexical to this use, just as for column reads.
                    -- This is not proof that the alias wins function resolution.
                    let name = canonicalIdentText ctx IdentColumn part
                    shadowed <- gets vsExactShadowed
                    unless (Set.member name shadowed) $ do
                        mScalar <- lookupScalarWithAliasAt name (spanStart sp)
                        forM_ mScalar (uncurry queueScalarExpansion)
            _ -> pure ()
        case expr of
            AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
                [L _ part] | isNiladicBuiltinName ctx part ->
                    when (ctxDialect ctx == DuckDB) do
                        let column = canonicalIdentText ctx IdentColumn part
                        modify' (\s -> s {vsNiladicColumns = (column, scopeIdx) : vsNiladicColumns s})
                L _ first : _ | isVariableIdent first -> pure ()
                [] -> pure ()
                _ -> do
                    let n = length parts
                        foldPart idx (L _ p) =
                            canonicalIdentText ctx (if idx + 1 < n then IdentRelation else IdentColumn) p
                        folded = zipWith foldPart [0 ..] parts
                        isNiladicUser = case parts of
                            [L _ p] ->
                                ctxDialect ctx `elem` [PostgreSQL, DuckDB]
                                    && not (AST.namePartQuoted p)
                                    && asciiEqCI "USER" (AST.namePartRaw p)
                            _ -> False
                        isSqliteDoubleQuoted = case parts of
                            [L _ p] ->
                                ctxDialect ctx == SQLite
                                    && AST.namePartQuoted p
                                    && BS.isPrefixOf "\"" (AST.namePartRaw p)
                            _ -> False
                    mScalar <- case folded of
                        [name] -> lookupScalarWithAliasAt name (spanStart sp)
                        _ -> pure Nothing
                    forM_ mScalar (uncurry queueScalarExpansion)
                    modify' \s ->
                        s
                            { vsColumns = (folded, scopeIdx) : vsColumns s
                            , vsExactColumns =
                                if isNiladicUser || isSqliteDoubleQuoted || isJust mScalar
                                    then vsExactColumns s
                                    else recordExactCol s folded scopeIdx
                            }
            _ | Just part <- sqliteBooleanInput ctx expr -> do
                let column = canonicalIdentText ctx IdentColumn part
                -- SQLite falls back to boolean literals when no column matches,
                -- so keep this as a possible dependency read only.
                modify' \s ->
                    s
                        { vsColumns = ([column], scopeIdx) : vsColumns s
                        , vsSqliteBooleanColumns = ([column], scopeIdx) : vsSqliteBooleanColumns s
                        }
            -- Selectors can read more than the adjacent explicit columns.
            -- Record the expansion here, then visit all operands below.
            _
                | Just star <- columnSelector (ctxDialect ctx) expr ->
                    recordStar ctx scopeIdx star
            AST.ExprQualifiedStar (L _ name)
                | ctxDialect ctx == PostgreSQL ->
                    recordQualifiedWholeRow WholeRowComposite ctx scopeIdx name
            AST.ExprField base (L _ field)
                | ctxDialect ctx == PostgreSQL
                , Just relation <- parenthesizedName base -> do
                    inTarget <- gets vsInsideAssignmentTarget
                    when inTarget do
                        -- PostgreSQL can bind (r).field to the row named r.
                        -- Keep this possible scoped read as well as visiting
                        -- the base, which may be a real composite column r.
                        let parts =
                                [ canonicalIdentText ctx IdentRelation relation
                                , canonicalIdentText ctx IdentColumn field
                                ]
                        modify' (\s -> s {vsColumns = (parts, scopeIdx) : vsColumns s})
            _ -> pure ()
    case expr of
        AST.ExprUnary _ e -> visitLocatedExpr e
        AST.ExprBinary (AST.OpNamedIn _ _) l r -> do
            visitNamedInSource ctx r
            visitLocatedExpr l
            visitLocatedExpr r
        AST.ExprBinary AST.OpJsonGet l r
            | ctxDialect ctx == DuckDB
            , Just params <- extractDuckLambdaParams (locValue l) ->
                withExactShadowed (concatMap (paramNames ctx) params) (visitLocatedExpr l >> visitLocatedExpr r)
        AST.ExprBinary _ l r -> visitLocatedExpr l >> visitLocatedExpr r
        AST.ExprCast _ e (L _ ty) -> recordTypeName ty >> visitLocatedExpr e
        AST.ExprCastExpr e1 e2 -> visitLocatedExpr e1 >> visitLocatedExpr e2
        AST.ExprLambda params e ->
            withExactShadowed (concatMap (paramNames ctx . locValue) params) (visitLocatedExpr e)
        AST.ExprSubscript base lo hi step ->
            traverse_ visitLocatedExpr (AST.subscriptExprs base lo hi step)
        AST.ExprField e _ -> visitLocatedExpr e
        AST.ExprFieldIndex e _ -> visitLocatedExpr e
        AST.ExprFieldStar e -> visitLocatedExpr e
        AST.ExprCall (L _ fn) -> visitFunctionCallArgs fn
        AST.ExprSpecialFunc sc -> do
            traverse_ (recordTypeName . locValue) (AST.specialFuncTypes sc)
            traverse_ visitLocatedExpr (AST.specialFuncExprs sc)
            traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.specialFuncOrderBy sc)
            traverse_ visitLocatedExpr (AST.specialFuncFilter sc)
            case AST.specialFuncOver sc of
                Just (AST.WindowRefSpec spec) -> visitWindowSpec spec
                _ -> pure ()
        AST.ExprCase (AST.CaseExpr mOp whens mElse) -> do
            traverse_ visitLocatedExpr mOp
            forM_ whens \(c, r) -> visitLocatedExpr c >> visitLocatedExpr r
            traverse_ visitLocatedExpr mElse
        AST.ExprExists (L _ q) -> visitQuery q
        AST.ExprIsNull _ e -> visitLocatedExpr e
        AST.ExprIsTrue _ e -> visitLocatedExpr e
        AST.ExprIsFalse _ e -> visitLocatedExpr e
        AST.ExprIsUnknown _ e -> visitLocatedExpr e
        AST.ExprIsNormalized _ _ e -> visitLocatedExpr e
        AST.ExprIsDistinct _ l r -> visitLocatedExpr l >> visitLocatedExpr r
        AST.ExprBetween _ e l h -> visitLocatedExpr e >> visitLocatedExpr l >> visitLocatedExpr h
        AST.ExprInList _ e xs -> visitLocatedExpr e >> traverse_ visitLocatedExpr xs
        AST.ExprInSubquery _ _ e (L _ q) -> visitLocatedExpr e >> visitQuery q
        AST.ExprLike _ _ e pat mEsc -> visitLocatedExpr e >> visitLocatedExpr pat >> traverse_ visitLocatedExpr mEsc
        AST.ExprQuantified _ _ l r -> visitLocatedExpr l >> visitLocatedExpr r
        AST.ExprArray xs -> traverse_ visitLocatedExpr xs
        AST.ExprArrayQuery (L _ q) -> visitOrderObservingQuery ctx q
        AST.ExprKeyValues kind pairs ->
            forM_ pairs \(k, v) -> when (kind == AST.MapLiteral) (visitLocatedExpr k) >> visitLocatedExpr v
        AST.ExprTuple xs -> traverse_ visitLocatedExpr xs
        -- SQLite scalar and row-value expressions use the first row,
        -- unlike the distinct EXISTS and IN constructors.
        AST.ExprSubquery (L _ q)
            | ctxDialect ctx == SQLite -> visitOrderObservingQuery ctx q
            | otherwise -> visitQuery q
        AST.ExprParen e -> visitLocatedExpr e
        AST.ExprCollate e _ -> visitLocatedExpr e
        AST.ExprInterval e _ -> visitLocatedExpr e
        AST.ExprWildcardModifier base _ repls _ ->
            visitLocatedExpr base >> traverse_ (visitLocatedExpr . fst) repls
        AST.ExprWildcardApply base fn _ -> visitLocatedExpr base >> visitLocatedExpr fn
        AST.ExprListComprehension body var listExpr mCond -> do
            withExactShadowed (paramNames ctx (locValue var)) (visitLocatedExpr body)
            visitLocatedExpr listExpr
            withExactShadowed (paramNames ctx (locValue var)) (traverse_ visitLocatedExpr mCond)
        _ -> pure ()
    where
        paramNames ctx part =
            [ canonicalIdentText ctx IdentColumn part
            , canonicalIdentText ctx IdentRelation part
            ]
        extractDuckLambdaParams = \case
            AST.ExprColumn (L _ (AST.Name [L _ param])) -> Just [param]
            AST.ExprParen (L _ inner) -> extractDuckLambdaParams inner
            AST.ExprTuple items ->
                let unwrapParam (L _ (AST.ExprColumn (L _ (AST.Name [L _ p])))) = Just p
                    unwrapParam (L _ (AST.ExprParen (L _ inner))) = unwrapParam (L (ByteSpan 0 0) inner)
                    unwrapParam _ = Nothing
                 in traverse unwrapParam items
            _ -> Nothing
        withExactShadowed names act = do
            prev <- gets vsExactShadowed
            modify' (\s -> s {vsExactShadowed = foldr Set.insert prev names})
            _ <- act
            modify' (\s -> s {vsExactShadowed = prev})
        recordExactCol s parts scopeIdx = case parts of
            hd : _
                | not (vsExactSuppress s)
                , Set.notMember hd (vsExactShadowed s) ->
                    (parts, scopeIdx, vsExactAllowSelectAliases s) : vsExactColumns s
            _ -> vsExactColumns s
