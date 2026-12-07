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
    visitorRelations,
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
    classifyQueryReadMode,
    selectIntoDefinition,
    isMySqlUserVarSelectInto,
    extractViewLineage,
    tableFactorSource,
    tableWithJoinsSources,
    fromSources,
    findSource,
    sourceFromName,
) where

import Control.Monad (foldM_, forM_, guard, unless, when)
import Control.Monad.Trans.State.Strict (State, execState, gets, modify')
import Data.Foldable as Foldable (find, foldl', traverse_)
import Data.Functor (($>))
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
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
    definitionName,
    isVariableIdent,
    nameParts,
    relationFromParts,
    relationRef,
    unquoteNamePart,
 )
import Occam.Frontend.Semantics.Builtin (
    isExternalIOTableFuncInCtx,
    isNiladicBuiltinName,
    isPureDeterministicCallInCtx,
    isSpecialFuncPureDeterministic,
    isTableGeneratorNameInCtx,
 )
import Occam.Frontend.Semantics.Expr (collectExprColParts)
import Occam.Frontend.Semantics.Nested (isDmlStatement)
import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
    extractPathsFromFunctionArgs,
    isEmptyClickHouseTuple,
    isNonNullScalarLiteral,
    isUnconditionalCountExpr,
    typeNameCoreRefs,
 )
import Occam.Frontend.Semantics.Sequence (
    SequenceState,
    inIgnoredFunctionRoot,
    recordSequenceExpr,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (DialectProfile (..), SemanticsProfile (..))
import Occam.Parser.Types (SQLDialect (..))
import Text.Read (readMaybe)

-- | Lexical CTE scope introduced by a @WITH@ clause.
data CteScope = CteScope
    { cteScopeRecursive :: !Bool
    , cteScopeNames :: ![Text]
    , cteScopeBodySpans :: ![Maybe ByteSpan]
    }
    deriving (Eq, Show)

{- | A named relation, the output of a grouped FROM item, or an alias whose
source is visited independently (for example, a derived query).
-}
data AliasTarget
    = AliasRelation ![Text]
    | AliasGroup !ByteSpan
    | AliasOpaque
    deriving (Eq, Show)

-- | One lexical query scope for table aliases and @LATERAL@ sibling limits.
data AliasScope = AliasScope
    { asParent :: !(Maybe Int)
    , asAliases :: ![(Text, AliasTarget)]
    , asParentAliasLimit :: !(Maybe Int)
    , asParentFactorLimit :: !(Maybe Int)
    , asFactors :: !Int
    }
    deriving (Eq, Show)

{- | PostgreSQL DML targets name physical relations even when an equally
named CTE is visible to ordinary query sources.
-}
data RelationBinding = LookupRelation | CteRelation | PostgreSQLWriteTarget
    deriving (Eq, Show)

-- | A relation reference recorded during statement traversal.
data RelationUse = RelationUse
    { relName :: !(Maybe Core.NameRef)
    , relSpan :: !ByteSpan
    , relBinding :: !RelationBinding
    , relScope :: !Int
    , relAlias :: !(Maybe Text)
    , relFactor :: !Int
    , relOnly :: !Bool
    , relJoinKeys :: ![Core.Ident]
    }
    deriving (Eq, Show)

-- | A whole-row read from a source, projection, or PostgreSQL composite value.
data WholeRowUse
    = WholeRowSource !ByteSpan
    | WholeRowProjection ![Text] !Int
    | WholeRowComposite ![Text] !Int
    deriving (Eq, Show)

-- | One physical table factor named by a DML statement.
data TableSource = TableSource
    { tsName :: !AST.Name
    , tsSpan :: !ByteSpan
    , tsAlias :: !(Maybe Text)
    , tsParts :: ![Text]
    , tsOnly :: !Bool
    }
    deriving (Eq, Show)

-- | Accumulated traversal state mirroring Rust @AnalysisVisitor@.
data VisitorState = VisitorState
    { vsContext :: !AnalysisContext
    , vsGateNestedDml :: !Bool
    , vsStatementDepth :: !Int
    , vsNestedDmlDepth :: !Int
    , vsCteScopes :: ![CteScope]
    , vsRelations :: ![RelationUse]
    , vsUnmodeledRelationSpans :: ![ByteSpan]
    , vsUnmodeledTableSource :: !Bool
    , vsDuckDBTableSample :: !Bool
    , vsPositionalInputs :: ![ByteSpan]
    , vsMySQLTableAccess :: ![ByteSpan]
    , vsMariaDBSystemTime :: ![ByteSpan]
    , vsHasFunction :: !Bool
    , vsMariaDBRowCount :: !Bool
    , vsIgnoredFunctionRoots :: ![ByteSpan]
    , vsIgnoredRelationSpans :: ![ByteSpan]
    , vsIgnoredUserVarSpans :: ![ByteSpan]
    , vsSelectIntoCount :: !Int
    , vsColumns :: ![([Text], Int)]
    , vsJoinInputColumnAliases :: ![ByteSpan]
    , vsInsideAssignmentTarget :: !Bool
    , vsWholeRows :: ![WholeRowUse]
    , vsAliases :: !(Seq AliasScope)
    , vsAliasScopeStack :: ![Int]
    , vsSelectScopes :: ![Maybe Int]
    , vsPendingDerivedLimits :: !(Maybe (ByteSpan, Int, Int))
    , vsSequences :: !(Maybe SequenceState)
    , vsUserVars :: ![Core.Ident]
    , vsTypeNames :: ![Core.Name]
    , vsIndexHints :: ![Core.NameRef]
    }

type VisitM = State VisitorState

initialVisitorState ::
    AnalysisContext ->
    Bool ->
    [ByteSpan] ->
    [ByteSpan] ->
    Maybe SequenceState ->
    VisitorState
initialVisitorState ctx gateNestedDml ignoredFnRoots ignoredVarSpans mSeq =
    VisitorState
        { vsContext = ctx
        , vsGateNestedDml = gateNestedDml
        , vsStatementDepth = 0
        , vsNestedDmlDepth = 0
        , vsCteScopes = []
        , vsRelations = []
        , vsUnmodeledRelationSpans = []
        , vsUnmodeledTableSource = False
        , vsDuckDBTableSample = False
        , vsPositionalInputs = []
        , vsMySQLTableAccess = []
        , vsMariaDBSystemTime = []
        , vsHasFunction = False
        , vsMariaDBRowCount = False
        , vsIgnoredFunctionRoots = ignoredFnRoots
        , vsIgnoredRelationSpans = []
        , vsIgnoredUserVarSpans = ignoredVarSpans
        , vsSelectIntoCount = 0
        , vsColumns = []
        , vsJoinInputColumnAliases = []
        , vsInsideAssignmentTarget = False
        , vsWholeRows = []
        , vsAliases = Seq.singleton (AliasScope Nothing [] Nothing Nothing 0)
        , vsAliasScopeStack = [0]
        , vsSelectScopes = []
        , vsPendingDerivedLimits = Nothing
        , vsSequences = mSeq
        , vsUserVars = []
        , vsTypeNames = []
        , vsIndexHints = []
        }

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
                (visitStatement stmt)
                (initialVisitorState ctx gateNestedDml ignoredFnRoots ignoredVarSpans mSeq)
     in st
            { vsRelations = reverse (vsRelations st)
            , vsColumns = reverse (vsColumns st)
            , vsWholeRows = reverse (vsWholeRows st)
            , vsUserVars = reverse (vsUserVars st)
            , vsTypeNames = reverse (vsTypeNames st)
            , vsUnmodeledRelationSpans = reverse (vsUnmodeledRelationSpans st)
            }

currentAliasScope :: VisitM Int
currentAliasScope = gets (fromMaybe 0 . listToMaybe . vsAliasScopeStack)

nextFactor :: VisitM Int
nextFactor = do
    scopeIdx <- currentAliasScope
    aliases <- gets vsAliases
    case Seq.lookup scopeIdx aliases of
        Nothing -> pure 0
        Just entry -> do
            let factor = asFactors entry
            modify' (\s -> s {vsAliases = Seq.update scopeIdx (entry {asFactors = factor + 1}) (vsAliases s)})
            pure factor

recordAlias :: AST.Alias -> Maybe [Text] -> VisitM ()
recordAlias alias = recordAliasTarget alias . maybe AliasOpaque AliasRelation

recordAliasTarget :: AST.Alias -> AliasTarget -> VisitM ()
recordAliasTarget alias target = do
    ctx <- gets vsContext
    let name = canonicalIdentText ctx IdentRelation (locValue (AST.aliasName alias))
    scopeIdx <- currentAliasScope
    modify' \s ->
        case Seq.lookup scopeIdx (vsAliases s) of
            Nothing -> s
            Just entry ->
                s
                    { vsAliases =
                        Seq.update scopeIdx (entry {asAliases = asAliases entry ++ [(name, target)]}) (vsAliases s)
                    }

recordAliasOpt :: Maybe (Located AST.Alias) -> Maybe [Text] -> VisitM ()
recordAliasOpt mAlias target = traverse_ (\(L _ al) -> recordAlias al target) mAlias

isCteReference :: [Core.Ident] -> Int -> VisitM Bool
isCteReference parts start = case parts of
    [Core.Ident name] -> do
        scopes <- gets vsCteScopes
        pure (any (matchesScope name) scopes)
    _ -> pure False
    where
        matchesScope name scope =
            let visibleCount =
                    if cteScopeRecursive scope
                        then length (cteScopeNames scope)
                        else
                            fromMaybe
                                (length (cteScopeNames scope))
                                (findIndexIn (cteScopeBodySpans scope))
             in name `elem` take visibleCount (cteScopeNames scope)
        findIndexIn [] = Nothing
        findIndexIn spans =
            let matches (Just (ByteSpan a b)) = a <= start && start < b
                matches Nothing = False
             in fmap fst (find (matches . snd) (zip [0 ..] spans))

recordRelationWith :: Maybe Core.NameRef -> ByteSpan -> Int -> Maybe Text -> Bool -> VisitM ()
recordRelationWith = recordRelationUse LookupRelation

recordRelationUse ::
    RelationBinding -> Maybe Core.NameRef -> ByteSpan -> Int -> Maybe Text -> Bool -> VisitM ()
recordRelationUse role mRef sp factor mAlias only = do
    ignored <- gets (elem sp . vsIgnoredRelationSpans)
    nested <- gets vsNestedDmlDepth
    when (nested == 0 && not ignored) do
        isCte <- case mRef of
            Just ref
                | role == LookupRelation
                , not (Core.nameRefTemp ref) ->
                    isCteReference (Core.nameParts (Core.nameRefName ref)) (spanStart sp)
            _ -> pure False
        scopeIdx <- currentAliasScope
        let use =
                RelationUse
                    { relName = mRef
                    , relSpan = sp
                    , relBinding = if isCte then CteRelation else role
                    , relScope = scopeIdx
                    , relAlias = mAlias
                    , relFactor = factor
                    , relOnly = only
                    , relJoinKeys = []
                    }
        modify' (\s -> s {vsRelations = use : vsRelations s})

relIsCte :: RelationUse -> Bool
relIsCte usage = relBinding usage == CteRelation

recordNamedRelation ::
    RelationBinding -> Int -> Bool -> Maybe (Located AST.Alias) -> Located AST.Name -> VisitM ()
recordNamedRelation role factorIdx onlyFlag mAlias (L sp name) = do
    ctx <- gets vsContext
    let mRef = relationRef ctx name
        aliasTxt = canonicalIdentText ctx IdentRelation . locValue . AST.aliasName . locValue <$> mAlias
        targetParts = map Core.identText . Core.nameParts . Core.nameRefName <$> mRef
    recordRelationUse role mRef sp factorIdx aliasTxt onlyFlag
    recordAliasOpt mAlias targetParts

recordUserVar :: Core.Ident -> VisitM ()
recordUserVar var =
    modify' \s ->
        if var `elem` vsUserVars s
            then s
            else s {vsUserVars = var : vsUserVars s}

pushCteScope :: Maybe (Located AST.WithClause) -> VisitM ()
pushCteScope Nothing =
    modify' (\s -> s {vsCteScopes = CteScope False [] [] : vsCteScopes s})
pushCteScope (Just (L _ withClause)) = do
    ctx <- gets vsContext
    let names =
            map
                (canonicalIdentText ctx IdentRelation . locValue . AST.cteName . locValue)
                (AST.withCtes withClause)
        spans = map (Just . locSpan . AST.cteBody . locValue) (AST.withCtes withClause)
    modify'
        (\s -> s {vsCteScopes = CteScope (AST.withRecursive withClause) names spans : vsCteScopes s})

popCteScope :: VisitM ()
popCteScope = modify' (\s -> s {vsCteScopes = drop 1 (vsCteScopes s)})

-- ---------------------------------------------------------------------------
-- Statement / Query / Expression Visitors
-- ---------------------------------------------------------------------------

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
visitInsert ins = do
    ctx <- gets vsContext
    when (isJust (AST.insertWith ins)) (pushCteScope (AST.insertWith ins))
    traverse_ (visitWithCteBody . locValue) (maybe [] (AST.withCtes . locValue) (AST.insertWith ins))
    let target@(L tblSpan tblName) = AST.insertTable ins
        partialConflict =
            ctxDialect ctx == PostgreSQL
                && any (not . null . AST.assignmentPartialRoots . locValue) (AST.insertConflictAssignments ins)
    unless partialConflict $
        recordRelationWith (relationRef ctx tblName) tblSpan 0 Nothing False
    traverse_ (visitLocatedExpr . AST.settingValue . locValue) (AST.insertSettings ins)
    case AST.insertSource ins of
        AST.InsertValues _ rows -> traverse_ (traverse_ visitLocatedExpr) rows
        AST.InsertSet assigns -> traverse_ visitAssignment assigns
        AST.InsertQuery (L _ q) -> visitQuery q
        AST.InsertDefaultValues -> pure ()
        AST.InsertFormat _ _ -> pure ()
    -- In a partial conflict update the old target row is available to
    -- the SET bounds, but not to the INSERT's source query.
    when partialConflict $ do
        nested <- gets vsNestedDmlDepth
        when (nested == 0) $
            recordNamedRelation PostgreSQLWriteTarget 0 False (AST.insertAlias ins) target
    forM_ (AST.insertOnConflict ins) \(L _ occ) -> do
        traverse_ (visitLocatedExpr . AST.indexKeyExpr . locValue) (AST.onConflictKeys occ)
        traverse_ visitLocatedExpr (AST.onConflictWhere occ)
        case AST.onConflictAction occ of
            AST.OnConflictDoNothing -> pure ()
            AST.OnConflictDoUpdate assigns mWhere -> do
                traverse_ visitAssignment assigns
                traverse_ visitLocatedExpr mWhere
    forM_ (AST.insertOnDuplicate ins) $
        traverse_ visitAssignment
    visitReturning (Just tblName) (AST.insertReturningAliases ins) (AST.insertReturning ins)
    when (isJust (AST.insertWith ins)) popCteScope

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
visitUpdate upd = do
    when (isJust (AST.updateWith upd)) (pushCteScope (AST.updateWith upd))
    traverse_ (visitWithCteBody . locValue) (maybe [] (AST.withCtes . locValue) (AST.updateWith upd))
    dialect <- gets (ctxDialect . vsContext)
    if dialect == PostgreSQL
        then traverse_ (visitPostgreSQLUpdateTarget . locValue) (AST.fromItems (AST.updateTargets upd))
        else visitFromClause (AST.updateTargets upd)
    traverse_
        visitAssignment
        (AST.updateAssignments upd)
    traverse_ visitFromClause (AST.updateFrom upd)
    traverse_ visitLocatedExpr (AST.dmlFilterExpressions (AST.updateFilter upd))
    traverse_ (visitLocatedExpr . AST.orderExpr . locValue) (AST.updateOrderBy upd)
    forM_ (AST.updateLimit upd) \(L _ lim) -> do
        visitLocatedExpr (AST.limitFirst lim)
        traverse_ visitLocatedExpr (AST.limitSecond lim)
    let target = do
            L _ table <- listToMaybe (AST.fromItems (AST.updateTargets upd))
            case locValue (AST.tableRefSource table) of
                AST.TableSourceName name -> Just (locValue name)
                _ -> Nothing
    visitReturning target (AST.updateReturningAliases upd) (AST.updateReturning upd)
    when (isJust (AST.updateWith upd)) popCteScope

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
visitDeleteHistory del = do
    let mWith = AST.deleteHistoryWith del
    when (isJust mWith) (pushCteScope mWith)
    traverse_ (visitWithCteBody . locValue) (maybe [] (AST.withCtes . locValue) mWith)
    factor <- nextFactor
    recordNamedRelation
        LookupRelation
        factor
        False
        (AST.deleteHistoryAlias del)
        (AST.deleteHistoryTable del)
    traverse_ visitLocatedExpr (AST.deleteHistoryCutoffExpr del)
    when (isJust mWith) popCteScope

visitDelete :: AST.DeleteStmt -> VisitM ()
visitDelete del = do
    ctx <- gets vsContext
    when (isJust (AST.deleteWith del)) (pushCteScope (AST.deleteWith del))
    traverse_ (visitWithCteBody . locValue) (maybe [] (AST.withCtes . locValue) (AST.deleteWith del))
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
                recordRelationWith mRef tblSpan factorIdx aliasTxt (AST.deleteOnly del)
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
        (Just (locValue (AST.deleteTable del)))
        (AST.deleteReturningAliases del)
        (AST.deleteReturning del)
    when (isJust (AST.deleteWith del)) popCteScope

visitMerge :: AST.MergeStmt -> VisitM ()
visitMerge m = do
    ctx <- gets vsContext
    when (isJust (AST.mergeWith m)) (pushCteScope (AST.mergeWith m))
    traverse_ (visitWithCteBody . locValue) (maybe [] (AST.withCtes . locValue) (AST.mergeWith m))
    nested <- gets vsNestedDmlDepth
    when (nested == 0) do
        factorIdx <- nextFactor
        let binding = if ctxDialect ctx == PostgreSQL then PostgreSQLWriteTarget else LookupRelation
        recordNamedRelation binding factorIdx (AST.mergeOnly m) (AST.mergeTargetAlias m) (AST.mergeTarget m)
    visitTableRef (locValue (AST.mergeSource m))
    visitLocatedExpr (AST.mergeOn m)
    forM_ (AST.mergeClauses m) \(L _ cl) -> do
        traverse_ visitLocatedExpr (AST.mergeClauseCondition cl)
        case AST.mergeClauseAction cl of
            AST.MergeUpdate assigns -> traverse_ visitAssignment assigns
            AST.MergeInsert _ exprs -> traverse_ visitLocatedExpr exprs
            AST.MergeInsertDefaultValues -> pure ()
            AST.MergeDelete -> pure ()
            AST.MergeDoNothing -> pure ()
    visitReturning
        (Just (locValue (AST.mergeTarget m)))
        (AST.mergeReturningAliases m)
        (AST.mergeReturning m)
    when (isJust (AST.mergeWith m)) popCteScope

visitReturning ::
    Maybe AST.Name -> [Located AST.ReturningAlias] -> [Located AST.SelectItem] -> VisitM ()
visitReturning target aliases items
    | null aliases = visitItems
    | otherwise = do
        ctx <- gets vsContext
        parent <- currentAliasScope
        existing <- gets vsAliases
        let scope = Seq.length existing
            entry = AliasScope (Just parent) [] Nothing Nothing 0
            targetParts = nameParts ctx IdentRelation =<< target
        modify'
            (\s -> s {vsAliases = existing Seq.|> entry, vsAliasScopeStack = scope : vsAliasScopeStack s})
        forM_ aliases \(L _ alias) -> do
            let name = case alias of
                    AST.ReturningOld n -> n
                    AST.ReturningNew n -> n
            recordAlias (AST.Alias name [] Nothing) (map Core.identText <$> targetParts)
        visitItems
        modify' (\s -> s {vsAliasScopeStack = drop 1 (vsAliasScopeStack s)})
    where
        visitItems = traverse_ (visitLocatedExpr . AST.selectItemExpr . locValue) items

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
        forM_ (AST.createTableElements ct) \(L _ el) -> case el of
            AST.TableElementColumn (L _ col) -> visitColumnDef col
            AST.TableElementConstraint (L _ tc) -> visitTableConstraint tc
            AST.TableElementProjection (L _ proj) -> visitQuery (locValue (AST.projectionQuery proj))
            AST.TableElementSkippingIndex (L _ si) -> visitLocatedExpr (AST.skippingIndexExpr si)
            AST.TableElementPeriod {} -> pure ()
        forM_ (AST.createTableOptions ct) \(L _ opt) ->
            traverse_ visitLocatedExpr (AST.tableOptionValue opt)
        forM_ (AST.createTableSettings ct) \(L _ si) ->
            visitLocatedExpr (AST.settingValue si)
        forM_ (AST.createTablePartitionBy ct) \(L _ pb) ->
            traverse_ visitLocatedExpr (AST.partitionByExprs pb)
        forM_ (AST.createTablePartitionOf ct) \(L _ tp) -> do
            let L pSpan pName = AST.tablePartitionParent tp
            recordRelationWith (relationRef ctx pName) pSpan 0 Nothing False
            case AST.tablePartitionBound tp of
                AST.PartitionBoundDefault -> pure ()
                AST.PartitionBoundIn es -> traverse_ visitLocatedExpr es
                AST.PartitionBoundFromTo es1 es2 -> traverse_ visitLocatedExpr es1 >> traverse_ visitLocatedExpr es2
                AST.PartitionBoundWith ps -> traverse_ (visitLocatedExpr . snd) ps
        forM_ (AST.createTableAs ct) \(L _ q) -> visitQuery q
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
        let L tSpan tName = AST.createIndexTable ci
        recordRelationWith (relationRef ctx tName) tSpan 0 Nothing False
        traverse_ (visitLocatedExpr . AST.indexKeyExpr . locValue) (AST.createIndexKeys ci)
        traverse_ visitLocatedExpr (AST.createIndexWhere ci)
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

visitColumnDef :: AST.ColumnDef -> VisitM ()
visitColumnDef col = do
    forM_ (AST.columnConstraints col) \(L _ cc) -> visitColConstraint cc
    forM_ (AST.columnSettings col) \(L _ si) -> visitLocatedExpr (AST.settingValue si)
    where
        visitColConstraint = \case
            AST.ColumnConstraintNamed _ inner -> visitColConstraint inner
            AST.ColumnConstraintOnConflict inner _ -> visitColConstraint inner
            AST.ColumnConstraintDefault e -> visitLocatedExpr e
            AST.ColumnConstraintCheck e -> visitLocatedExpr e
            AST.ColumnConstraintGenerated _ e -> visitLocatedExpr e
            AST.ColumnConstraintOnUpdate e -> visitLocatedExpr e
            AST.ColumnConstraintEphemeral mE -> traverse_ visitLocatedExpr mE
            AST.ColumnConstraintMaterialized e -> visitLocatedExpr e
            AST.ColumnConstraintAlias e -> visitLocatedExpr e
            AST.ColumnConstraintTtl e -> visitLocatedExpr e
            AST.ColumnConstraintCodec _ -> pure ()
            _ -> pure ()

visitTableConstraint :: AST.TableConstraint -> VisitM ()
visitTableConstraint = \case
    AST.TableConstraintCheck _ e -> visitLocatedExpr e
    AST.TableConstraintPrimaryKey _ keys -> traverse_ (visitLocatedExpr . AST.indexKeyExpr . locValue) keys
    AST.TableConstraintUnique _ keys -> traverse_ (visitLocatedExpr . AST.indexKeyExpr . locValue) keys
    AST.TableConstraintIndex _ keys -> traverse_ (visitLocatedExpr . AST.indexKeyExpr . locValue) keys
    _ -> pure ()

visitAlter :: AST.AlterStmt -> VisitM ()
visitAlter alt = case AST.alterObject alt of
    AST.AlterObjectType -> pure ()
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
            AST.AlterAddConstraint (L _ tc) -> visitTableConstraint tc
            AST.AlterAddIndex _ keys -> traverse_ (visitLocatedExpr . AST.indexKeyExpr . locValue) keys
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
            AST.AlterDelete parts whereExpr -> do
                traverse_ visitLocatedExpr parts
                visitLocatedExpr whereExpr
            _ -> pure ()
        forM_ (AST.alterSettings alt) \(L _ si) ->
            visitLocatedExpr (AST.settingValue si)

visitPivot :: AST.PivotStmt -> VisitM ()
visitPivot piv = do
    visitTableRef (locValue (AST.pivotSource piv))
    traverse_ visitLocatedExpr (AST.pivotOn piv)
    traverse_ visitLocatedExpr (AST.pivotIn piv)
    traverse_ (visitLocatedExpr . AST.selectItemExpr . locValue) (AST.pivotUsing piv)
    traverse_ visitLocatedExpr (AST.pivotGroupBy piv)

visitSet :: AST.SetStmt -> VisitM ()
visitSet stmt =
    forM_ (AST.setItems stmt) \(L _ item) ->
        traverse_ visitLocatedExpr (AST.setItemValue item)

visitWithCteBody :: AST.Cte -> VisitM ()
visitWithCteBody cte = case locValue (AST.cteBody cte) of
    -- Visit every output position of every arm: CYCLE keys can affect
    -- the result even when the CTE's consumer does not project them.
    AST.CteQuery (L _ q) -> visitQuery q
    AST.CteStatement (L _ s) -> visitStatement s

visitQuery :: AST.Query -> VisitM ()
visitQuery q = do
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
            , vsSelectScopes = Nothing : vsSelectScopes s
            , vsPendingDerivedLimits = newPending
            }
    pushCteScope (AST.queryWith q)
    nested <- gets vsNestedDmlDepth
    when (nested == 0) (recordTableCommands (locSpan (AST.queryBody q)) (locValue (AST.queryBody q)))
    traverse_ (visitWithCteBody . locValue) (maybe [] (AST.withCtes . locValue) (AST.queryWith q))
    visitQueryBody (locValue (AST.queryBody q))
    traverse_ visitLocatedExpr (AST.queryOrderExpressions q)
    -- The native parser normalizes the disabled-mode sort key to lowercase.
    -- No session value is assumed: keep this read as well as the projection.
    forM_ (AST.queryOrderBy q) \case
        L _ (AST.OrderByClickHouseAll (L sp _) _ _) ->
            visitLocatedExpr (L sp (AST.ExprColumn (L sp (AST.Name [L sp clickHouseAllColumn]))))
        _ -> pure ()
    forM_ (AST.queryLimit q) \(L _ lim) -> do
        visitLocatedExpr (AST.limitFirst lim)
        traverse_ visitLocatedExpr (AST.limitSecond lim)
    forM_ (AST.queryLimitBy q) \(L _ lb) -> do
        let L _ lim = AST.limitByLimit lb
        visitLocatedExpr (AST.limitFirst lim)
        traverse_ visitLocatedExpr (AST.limitSecond lim)
        traverse_ (visitLocatedExpr . AST.offsetCount . locValue) (AST.limitByOffset lb)
        traverse_ visitLocatedExpr (AST.limitByExprs lb)
    traverse_ (visitLocatedExpr . AST.offsetCount . locValue) (AST.queryOffset q)
    forM_ (AST.queryFetch q) \(L _ f) -> traverse_ visitLocatedExpr (AST.fetchCount f)
    forM_ (AST.querySettings q) \(L _ items) ->
        traverse_ (visitLocatedExpr . AST.settingValue . locValue) items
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
        scopeIdx <- currentAliasScope
        forM_ (AST.selectItems sc) \(L _ si) ->
            let recordWholeRow = \case
                    AST.ExprStar ->
                        modify' (\s -> s {vsWholeRows = WholeRowProjection [] scopeIdx : vsWholeRows s})
                    AST.ExprQualifiedStar (L _ name)
                        | ctxDialect ctx /= PostgreSQL ->
                            recordQualifiedWholeRow WholeRowProjection ctx scopeIdx name
                    AST.ExprFieldStar _ ->
                        modify' (\s -> s {vsUnmodeledTableSource = True})
                    AST.ExprWildcardModifier (L _ inner) _ _ ->
                        recordWholeRow inner
                    AST.ExprWildcardApply (L _ inner) _ _ -> recordWholeRow inner
                    _ -> pure ()
             in recordWholeRow (locValue (AST.selectItemExpr si))
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs -> traverse_ visitLocatedExpr exprs
        _ -> pure ()
    traverse_ (visitLocatedExpr . AST.selectItemExpr . locValue) (AST.selectItems sc)
    case AST.selectInto sc of
        Just (L _ (AST.SelectIntoUserVars vars)) ->
            forM_ vars \(L _ raw) ->
                recordUserVar (canonicalIdent ctx IdentOther (AST.NamePart raw False))
        _ -> pure ()
    traverse_ visitFromClause (AST.selectFrom sc)
    traverse_ (visitLocatedExpr . locValue) (AST.selectPrewhere sc)
    traverse_ visitLocatedExpr (AST.selectWhere sc)
    traverse_ (visitGroupByItem . locValue) (AST.selectGroupBy sc)
    traverse_ visitLocatedExpr (AST.selectHaving sc)
    forM_ (AST.selectWindows sc) \(L _ wd) -> visitWindowSpec (AST.windowDefSpec wd)
    traverse_ (visitLocatedExpr . locValue) (AST.selectQualify sc)

recordQualifiedWholeRow ::
    ([Text] -> Int -> WholeRowUse) -> AnalysisContext -> Int -> AST.Name -> VisitM ()
recordQualifiedWholeRow use ctx scope name = case nameParts ctx IdentRelation name of
    Just parts -> modify' (\s -> s {vsWholeRows = use (map Core.identText parts) scope : vsWholeRows s})
    Nothing -> modify' (\s -> s {vsUnmodeledTableSource = True})

visitGroupByItem :: AST.GroupByItem -> VisitM ()
visitGroupByItem = \case
    AST.GroupByExpr e -> visitLocatedExpr e
    AST.GroupByDirected e _ -> visitLocatedExpr e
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
    let leftStart = fromMaybe (spanStart (locSpan (AST.tableRefSource ref))) mLeftStart
    foldM_
        (visitJoin dialect nested leftStart)
        (AST.tableSourceCarriesRowsFrom (locValue (AST.tableRefSource ref)))
        (AST.tableRefJoins ref)

ordinaryJoinDialect :: SQLDialect -> Bool
ordinaryJoinDialect dialect = dialect `elem` [PostgreSQL, SQLite, MySQL, MariaDB]

ordinaryScopedJoinKeys :: SQLDialect -> AST.JoinClause -> Bool
ordinaryScopedJoinKeys dialect j = ordinaryJoinDialect dialect && AST.joinKind j /= AST.JoinStraight

hasColumnAliases :: AST.TableRef -> Bool
hasColumnAliases = maybe False (not . null . AST.aliasColumns . locValue) . AST.tableRefAlias

visitJoin :: SQLDialect -> Int -> Int -> Bool -> Located AST.JoinClause -> VisitM Bool
visitJoin dialect nested leftStart leftRowsFrom (L sp j) = do
    scope <- currentAliasScope
    when (nested == 0 && AST.joinKind j == AST.JoinPaste) $
        modify' (\s -> s {vsPositionalInputs = ByteSpan leftStart (spanEnd sp) : vsPositionalInputs s})
    case AST.joinRightInput j of
        AST.JoinOutputTable (L _ rhs) ->
            visitTableRef rhs >> visitConstraint [scope]
        AST.JoinMatchOnlyTable (L _ rhs) ->
            withJoinMatchScope scope \rightScope ->
                visitTableRef rhs >> visitConstraint [scope, rightScope]
        AST.JoinArrayExpressions items ->
            traverse_ (visitLocatedExpr . AST.arrayJoinExpr . locValue) items >> visitConstraint [scope]
    pure joinedRowsFrom
    where
        joinedRowsFrom = leftRowsFrom || AST.joinRightCarriesRowsFrom j
        -- Keep the established DuckDB and STRAIGHT_JOIN policies unless the
        -- existing ROWS FROM path requires scoped inputs.
        scopedKeys =
            dialect == ClickHouse
                || joinedRowsFrom
                || ordinaryScopedJoinKeys dialect j
        visitConstraint inputScopes = case AST.joinConstraint j of
            Just (AST.JoinOn e) -> visitLocatedExpr e
            Just (AST.JoinUsing cols) | nested == 0 && scopedKeys -> do
                ctx <- gets vsContext
                markJoinInputs (map (canonicalIdent ctx IdentColumn . locValue) cols)
            Just (AST.JoinUsing cols) | nested == 0 -> do
                ctx <- gets vsContext
                scope <- currentAliasScope
                -- A USING key is read on both sides, even if neither is projected.
                let keys = [([canonicalIdentText ctx IdentColumn p], scope) | L _ p <- cols]
                modify' (\s -> s {vsColumns = keys ++ vsColumns s})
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

{- | Bind the right input and predicate without leaking right-side aliases into
the surrounding query. Capture only the left-side bindings already in scope.
-}
withJoinMatchScope :: Int -> (Int -> VisitM ()) -> VisitM ()
withJoinMatchScope parent action = do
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
    case src of
        AST.TableSourceLateral (L _ inner) ->
            visitTableSource True factorIdx onlyFlag mAlias (L srcSpan inner)
        AST.TableSourceName name -> recordNamedRelation LookupRelation factorIdx onlyFlag mAlias name
        AST.TableSourceFunction (L _ fn) -> do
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
            recordAliasOpt mAlias Nothing
        AST.TableSourceSpecialFunc (L fnSpan _) exprs -> do
            modify' (\s -> s {vsIgnoredRelationSpans = fnSpan : vsIgnoredRelationSpans s})
            recordAliasOpt mAlias Nothing
            traverse_ visitLocatedExpr exprs
        AST.TableSourceSubquery (L _ q) -> do
            scopeIdx <- currentAliasScope
            aliases <- gets vsAliases
            let aliasLimit = maybe 0 (length . asAliases) (Seq.lookup scopeIdx aliases)
                -- DuckDB permits correlation to preceding FROM items without LATERAL.
                factorLimit = if lateral || ctxDialect ctx == DuckDB then factorIdx else 0
                bodySpan = locSpan (AST.queryBody q)
            modify' (\s -> s {vsPendingDerivedLimits = Just (bodySpan, aliasLimit, factorLimit)})
            recordAliasOpt mAlias Nothing
            visitQuery q
            modify' (\s -> s {vsPendingDerivedLimits = Nothing})
        AST.TableSourceValues rows -> do
            recordAliasOpt mAlias Nothing
            traverse_ (traverse_ visitLocatedExpr) rows
        AST.TableSourceParens fc -> do
            let target =
                    if ordinaryJoinDialect (ctxDialect ctx)
                        then AliasGroup srcSpan
                        else AliasOpaque
            forM_ mAlias (\(L _ alias) -> recordAliasTarget alias target)
            visitFromClause fc

visitTableFunction :: AnalysisContext -> AST.FunctionCall -> VisitM (Maybe [Text])
visitTableFunction ctx fn = do
    let fnName = locValue (AST.functionName fn)
        fnNameSpan = locSpan (AST.functionName fn)
        fnArgs = map locValue (AST.functionParamArgs fn ++ AST.functionArgs fn)
        paths = extractPathsFromFunctionArgs fnArgs
        ignored = modify' (\s -> s {vsIgnoredRelationSpans = fnNameSpan : vsIgnoredRelationSpans s})
    target <- case () of
        _
            | isTableGeneratorNameInCtx ctx fnName -> ignored $> Nothing
            | isExternalIOTableFuncInCtx ctx fnName
            , not (null paths) -> do
                ignored
                forM_ paths \path -> do
                    let parts = [Core.Ident path]
                    recordRelationWith (Just (relationFromParts (ctxDialect ctx) parts)) (ByteSpan 0 0) 0 Nothing False
                pure (fmap (: []) (listToMaybe paths))
            | otherwise -> do
                modify' (\s -> s {vsUnmodeledRelationSpans = fnNameSpan : vsUnmodeledRelationSpans s})
                pure Nothing
    pure target

visitRecordDefinition :: Located (NonEmpty (Located AST.FunctionRecordColumn)) -> VisitM ()
visitRecordDefinition =
    traverse_ (recordTypeName . locValue . AST.functionRecordColumnType . locValue) . locValue

visitFunctionArg :: Located AST.FunctionArg -> VisitM ()
visitFunctionArg (L _ arg) = case arg of
    AST.FunctionArgExpr e -> visitLocatedExpr e
    AST.FunctionArgNamed _ e -> visitLocatedExpr e
    AST.FunctionArgVariadic e -> visitLocatedExpr e
    AST.FunctionArgNulls e _ -> visitLocatedExpr e
    AST.FunctionArgStar -> pure ()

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

visitLocatedExpr :: Located AST.Expr -> VisitM ()
visitLocatedExpr (L sp expr) = do
    ctx <- gets vsContext
    mSeq <- gets vsSequences
    forM_ mSeq \seqSt ->
        modify' (\s -> s {vsSequences = Just (recordSequenceExpr ctx sp expr seqSt)})
    roots <- gets vsIgnoredFunctionRoots
    let ignoredFn = inIgnoredFunctionRoot roots sp
    case expr of
        AST.ExprCall (L _ fn)
            | ctxDialect ctx == MariaDB
            , [L _ part] <- AST.nameParts (locValue (AST.functionName fn))
            , T.toLower (unquoteNamePart part) == "row_count"
            , null (AST.functionArgs fn) ->
                modify' (\s -> s {vsMariaDBRowCount = True})
        _ -> pure ()
    case expr of
        AST.ExprCall (L _ fn)
            | not ignoredFn && not (isPureDeterministicCallInCtx ctx fn) ->
                modify' (\s -> s {vsHasFunction = True})
        AST.ExprSpecialFunc sc
            | not ignoredFn && not (isSpecialFuncPureDeterministic ctx sc) ->
                modify' (\s -> s {vsHasFunction = True})
        AST.ExprColumn (L _ (AST.Name [L _ part]))
            | not ignoredFn && isNiladicBuiltinName ctx part ->
                modify' (\s -> s {vsHasFunction = True})
        AST.ExprLike _ AST.LikeMatch _ _ _
            | not ignoredFn ->
                -- SQLite lowers MATCH to the application-overridable match() function.
                modify' (\s -> s {vsHasFunction = True})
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
            AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
                [L _ part] | isNiladicBuiltinName ctx part -> pure ()
                L _ first : _ | isVariableIdent first -> pure ()
                [] -> pure ()
                _ -> do
                    let n = length parts
                        foldPart idx (L _ p) =
                            canonicalIdentText ctx (if idx + 1 < n then IdentRelation else IdentColumn) p
                        folded = zipWith foldPart [0 ..] parts
                    modify' (\s -> s {vsColumns = (folded, scopeIdx) : vsColumns s})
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
        AST.ExprBinary _ l r -> visitLocatedExpr l >> visitLocatedExpr r
        AST.ExprCast _ e (L _ ty) -> recordTypeName ty >> visitLocatedExpr e
        AST.ExprCastExpr e1 e2 -> visitLocatedExpr e1 >> visitLocatedExpr e2
        AST.ExprLambda _ e -> visitLocatedExpr e
        AST.ExprSubscript e m1 m2 -> visitLocatedExpr e >> traverse_ visitLocatedExpr m1 >> traverse_ visitLocatedExpr m2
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
        AST.ExprInSubquery _ e (L _ q) -> visitLocatedExpr e >> visitQuery q
        AST.ExprLike _ _ e pat mEsc -> visitLocatedExpr e >> visitLocatedExpr pat >> traverse_ visitLocatedExpr mEsc
        AST.ExprQuantified _ _ l r -> visitLocatedExpr l >> visitLocatedExpr r
        AST.ExprArray xs -> traverse_ visitLocatedExpr xs
        AST.ExprStruct pairs -> forM_ pairs \(k, v) -> visitLocatedExpr k >> visitLocatedExpr v
        AST.ExprTuple xs -> traverse_ visitLocatedExpr xs
        AST.ExprSubquery (L _ q) -> visitQuery q
        AST.ExprParen e -> visitLocatedExpr e
        AST.ExprCollate e _ -> visitLocatedExpr e
        AST.ExprInterval e _ -> visitLocatedExpr e
        AST.ExprWildcardModifier base _ repls ->
            visitLocatedExpr base >> traverse_ (visitLocatedExpr . fst) repls
        AST.ExprWildcardApply base fn _ -> visitLocatedExpr base >> visitLocatedExpr fn
        AST.ExprListComprehension body _ listExpr mCond ->
            visitLocatedExpr body >> visitLocatedExpr listExpr >> traverse_ visitLocatedExpr mCond
        _ -> pure ()

-- ---------------------------------------------------------------------------
-- Visibility, Alias Resolution & Read Fact Construction
-- ---------------------------------------------------------------------------

-- | True when a relation declared in @relationScope@ at @relationFactor@ is visible from @columnScope@.
relationVisible :: Int -> Int -> Int -> Seq AliasScope -> Bool
relationVisible relScopeIdx relFactorIdx colScopeIdx aliases = go (Just colScopeIdx) Nothing
    where
        go Nothing _ = False
        go (Just scope) incomingLimit
            | scope == relScopeIdx = case incomingLimit of
                Just limit -> relFactorIdx < limit
                Nothing -> True
            | otherwise = case Seq.lookup scope aliases of
                Nothing -> False
                Just entry -> go (asParent entry) (asParentFactorLimit entry)

-- | Resolve a single-part qualifier through lexical alias scopes.
resolveAlias :: Text -> Int -> Seq AliasScope -> Maybe (Int, AliasTarget)
resolveAlias qualifier fromScope aliases = go (Just fromScope) Nothing
    where
        go Nothing _ = Nothing
        go (Just scope) incomingLimit = case Seq.lookup scope aliases of
            Nothing -> Nothing
            Just entry ->
                let visibleCount = maybe (length (asAliases entry)) (min (length (asAliases entry))) incomingLimit
                    visible = take visibleCount (asAliases entry)
                 in case find (\(name, _) -> name == qualifier) (reverse visible) of
                        Just (_, target) -> Just (scope, target)
                        Nothing -> go (asParent entry) (asParentAliasLimit entry)

-- | True when a column qualifier matches @relation@ / @usage@ from @columnScope@.
relationQualifierMatches :: Core.NameRef -> RelationUse -> [Text] -> Int -> Seq AliasScope -> Bool
relationQualifierMatches relation usage qualifier colScope aliases = case qualifier of
    [] -> relationVisible (relScope usage) (relFactor usage) colScope aliases
    [single] -> case resolveAlias single colScope aliases of
        Just (aliasScope, AliasRelation target) ->
            aliasScope == relScope usage
                && target == map Core.identText (Core.nameParts (Core.nameRefName relation))
        Just (aliasScope, AliasGroup groupSpan) -> relationInGroup aliasScope groupSpan usage
        Just (_, AliasOpaque) -> False
        Nothing ->
            isNothing (relAlias usage)
                && relationVisible (relScope usage) (relFactor usage) colScope aliases
                && (Core.identText <$> listToMaybe (reverse (Core.nameParts (Core.nameRefName relation))))
                    == Just single
    _ ->
        isNothing (relAlias usage)
            && relationVisible (relScope usage) (relFactor usage) colScope aliases
            && (qualifier == parts || writeTargetMayMatch)
    where
        parts = map Core.identText (Core.nameParts (Core.nameRefName relation))
        -- A qualified column can name the physical target reached through
        -- search_path. Keep that possible read without retargeting the write.
        writeTargetMayMatch = relBinding usage == PostgreSQLWriteTarget && parts `isSuffixOf` qualifier

relationInGroup :: Int -> ByteSpan -> RelationUse -> Bool
relationInGroup scope (ByteSpan start end) usage =
    relScope usage == scope && start <= spanStart (relSpan usage) && spanEnd (relSpan usage) <= end

-- | True when @usage@ has a whole-row (@*@ or @TABLE@) read.
relationWholeRow :: Core.NameRef -> RelationUse -> [WholeRowUse] -> Seq AliasScope -> Bool
relationWholeRow relation usage wholeRows aliases = any matches wholeRows
    where
        matches = \case
            WholeRowSource sp -> sp == relSpan usage
            WholeRowProjection qualifier scope ->
                if null qualifier
                    then relScope usage == scope
                    else relationQualifierMatches relation usage qualifier scope aliases
            WholeRowComposite qualifier scope ->
                relationQualifierMatches relation usage qualifier scope aliases
                    || case qualifier of
                        [q] -> case resolveAlias q scope aliases of
                            -- Without a bound source, keep the existing
                            -- conservative composite read of this scope.
                            Just (aliasScope, AliasOpaque) -> relScope usage == aliasScope
                            -- RETURNING aliases name a target in a parent scope.
                            Just (_, AliasRelation target) ->
                                target == map Core.identText (Core.nameParts (Core.nameRefName relation))
                                    && relationVisible (relScope usage) (relFactor usage) scope aliases
                            _ -> False
                        _ ->
                            -- Search-path binding can resolve FROM t to
                            -- public.t, also when the reference spells public.t.*.
                            let parts = map Core.identText (Core.nameParts (Core.nameRefName relation))
                             in isNothing (relAlias usage)
                                    && relationVisible (relScope usage) (relFactor usage) scope aliases
                                    && (qualifier `isSuffixOf` parts || parts `isSuffixOf` qualifier)

-- | Unshadowed column references attributed to @relation@ at @usage@.
relationColumns ::
    Core.NameRef -> RelationUse -> [([Text], Int)] -> [WholeRowUse] -> Seq AliasScope -> [Core.Ident]
relationColumns relation usage columns wholeRows aliases
    | relationWholeRow relation usage wholeRows aliases = []
    | otherwise = reverse (fst (Foldable.foldl' step initial columns))
    where
        keys = dedupPreserve (relJoinKeys usage)
        initial = (reverse keys, Set.fromList keys)
        step (acc, seen) (parts, colScope) = case reverse parts of
            col : revQual
                | relationQualifierMatches relation usage (reverse revQual) colScope aliases ->
                    let ident = Core.Ident col
                     in if Set.member ident seen then (acc, seen) else (ident : acc, Set.insert ident seen)
            _ -> (acc, seen)

-- | Deduplicated non-CTE physical relation uses from @visitor@, excluding @excluded@ spans.
visitorRelations :: VisitorState -> [ByteSpan] -> [(Core.NameRef, RelationUse)]
visitorRelations st excluded = reverse (fst (Foldable.foldl' step ([], Set.empty) (vsRelations st)))
    where
        step (acc, seen) rel
            | relIsCte rel
                || relSpan rel `elem` excluded
                || relSpan rel `elem` vsUnmodeledRelationSpans st =
                (acc, seen)
            | Just ref <- relName rel =
                let key = (ref, relScope rel, relAlias rel, relFactor rel)
                 in if Set.member key seen then (acc, seen) else ((ref, rel) : acc, Set.insert key seen)
            | otherwise = (acc, seen)

-- | True when any unmodeled table source or unmodeled relation span remains unexcluded.
hasUnmodeledRelation :: VisitorState -> [ByteSpan] -> Bool
hasUnmodeledRelation st excluded =
    vsUnmodeledTableSource st
        || any (`notElem` excluded) (vsUnmodeledRelationSpans st)
        || any
            (\rel -> not (relIsCte rel) && relSpan rel `notElem` excluded && isNothing (relName rel))
            (vsRelations st)

-- | Append 'Core.UnmodeledRelationSourceBarrier' when 'hasUnmodeledRelation' holds.
addUnmodeledBarriers :: VisitorState -> [ByteSpan] -> [Core.ScopedBarrier] -> [Core.ScopedBarrier]
addUnmodeledBarriers st excluded barriers =
    barriers
        ++ [ Core.ScopedBarrier Core.GlobalScope Core.UnmodeledRelationSourceBarrier Nothing
           | hasUnmodeledRelation st excluded
           ]
        ++ [Core.ScopedBarrier Core.GlobalScope Core.DuckDBSampleOrderBarrier Nothing | vsDuckDBTableSample st]

{- | DuckDB can project a whole-row struct using a relation name or alias.
Keep the potential whole-row read as well as any same-named column read.
-}
duckdbStructRows :: VisitorState -> [WholeRowUse]
duckdbStructRows st
    | ctxDialect (vsContext st) /= DuckDB = []
    | otherwise = aliasRows ++ relationRows
    where
        aliasRows =
            [ WholeRowProjection [name] scope
            | ([name], scope) <- vsColumns st
            , Just (_, AliasRelation _) <- [resolveAlias name scope (vsAliases st)]
            ]
        relationRows =
            [ WholeRowSource (relSpan usage)
            | (ref, usage) <- visitorRelations st []
            , isNothing (relAlias usage)
            , (parts, scope) <- vsColumns st
            , let tableName = map Core.identText (Core.nameParts (Core.nameRefName ref))
            , lastPart parts == lastPart tableName
            , relationVisible (relScope usage) (relFactor usage) scope (vsAliases st)
            ]
        lastPart = listToMaybe . reverse

visitorWholeRows :: VisitorState -> [WholeRowUse]
visitorWholeRows st = recorded ++ duckdbStructRows st ++ grouped ++ unresolved
    where
        recorded = vsWholeRows st
        relations = visitorRelations st []
        aliases = vsAliases st
        -- No output-to-input column mapping is known for a grouped join,
        -- including USING's coalesced columns or positional alias lists.
        -- Preserve that row only when its alias is read. PostgreSQL also
        -- permits a bare alias as a composite value; keep the normal column
        -- read too, since a same-named visible column can shadow the alias.
        grouped =
            [ WholeRowSource (relSpan usage)
            | (parts, scope) <- vsColumns st
            , alias <- maybeToList (groupAlias parts)
            , Just (aliasScope, AliasGroup groupSpan) <- [resolveAlias alias scope aliases]
            , (_, usage) <- relations
            , relationInGroup aliasScope groupSpan usage
            ]
        groupAlias [alias, _] = Just alias
        groupAlias [alias] | ctxDialect (vsContext st) == PostgreSQL = Just alias
        groupAlias _ = Nothing
        unresolved =
            [ WholeRowSource (relSpan usage)
            | whole@(WholeRowComposite _ scope) <- recorded
            , not (any (\(ref, u) -> relationWholeRow ref u [whole] aliases) relations)
            , -- An unresolved composite could still read any visible source;
            -- its input must not be narrowed to other projected columns.
            (_, usage) <- relations
            , relationVisible (relScope usage) (relFactor usage) scope aliases
            ]

-- | Convert visited physical relations into 'Core.ReadFact's.
visitorReads :: VisitorState -> [ByteSpan] -> Core.ReadMode -> [Core.ReadFact]
visitorReads st excluded mode =
    [ let cols =
            if mode `elem` [Core.ReadRowCount, Core.ReadRowExistence] || readsWholeHistory readMode
                then []
                else relationColumns ref usage (vsColumns st) wholeRows (vsAliases st)
          readMode = readModeFor usage
       in Core.ReadFact ref readMode cols (relOnly usage)
    | (ref, usage) <- visitorRelations st excluded
    ]
    where
        wholeRows = visitorWholeRows st
        readModeFor = inputReadMode st mode

{- | Keep history-sensitive source reads for evaluation of ordinary views.
MySQL table modifiers can also bind a partition or index during definition.
-}
visitorViewSources :: VisitorState -> [ByteSpan] -> [Core.ReadFact]
visitorViewSources st excluded =
    [ if Core.readMode r
        `elem` [Core.ReadPositionalInput, Core.ReadMySQLTableAccess, Core.ReadMariaDBSystemTime]
        then r
        else r {Core.readMode = Core.ReadSchema}
    | r <- visitorReads st excluded Core.ReadData
    ]

{- | A marked input includes reads inside its derived query. A participating
CTE can depend on other CTEs outside those spans; preserve the statement's
physical reads without guessing transitive CTE binding.
-}
withinHistoryInputs :: [ByteSpan] -> VisitorState -> RelationUse -> Bool
withinHistoryInputs spans st
    | null spans = const False
    | any (\u -> relIsCte u && inside u) (vsRelations st) = const True
    | otherwise = inside
    where
        inside usage =
            let ByteSpan start end = relSpan usage
             in relSpan usage == ByteSpan 0 0
                    || any (\(ByteSpan a b) -> a <= start && end <= b) spans

inputReadMode :: VisitorState -> Core.ReadMode -> RelationUse -> Core.ReadMode
inputReadMode st mode = pick
    where
        temporal = withinHistoryInputs (vsMariaDBSystemTime st) st
        positional = withinHistoryInputs (vsPositionalInputs st) st
        pick usage
            | mode == Core.ReadSchema = mode
            | temporal usage = Core.ReadMariaDBSystemTime
            | relSpan usage `elem` vsMySQLTableAccess st = Core.ReadMySQLTableAccess
            | positional usage = Core.ReadPositionalInput
            | otherwise = mode

readsWholeHistory :: Core.ReadMode -> Bool
readsWholeHistory mode = elem mode [Core.ReadMySQLTableAccess, Core.ReadMariaDBSystemTime]

-- | Deduplicated user type\/domain names collected from casts and special built-in types.
visitorTypeNames :: VisitorState -> [Core.Name]
visitorTypeNames = dedupPreserve . vsTypeNames

-- | Convert visited physical relations into 'Core.ReadFact's for @UPDATE@ (skipping unreferenced unconditional targets).
updateVisitorReads ::
    VisitorState -> [ByteSpan] -> [ByteSpan] -> Bool -> Core.ReadMode -> [Core.ReadFact]
updateVisitorReads st excluded targetSpans isAll mode =
    mapMaybe build (visitorRelations st excluded)
    where
        wholeRows = visitorWholeRows st
        readModeFor = inputReadMode st mode
        build (ref, usage) =
            let readMode = readModeFor usage
                isWholeRow = readsWholeHistory readMode || relationWholeRow ref usage wholeRows (vsAliases st)
                cols = if isWholeRow then [] else relationColumns ref usage (vsColumns st) wholeRows (vsAliases st)
             in if isAll && relSpan usage `elem` targetSpans && null cols && not isWholeRow
                    then Nothing
                    else Just (Core.ReadFact ref readMode cols (relOnly usage))

-- ---------------------------------------------------------------------------
-- Query Output Columns, Read Modes, SELECT INTO, and View Lineage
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

isPlainTableRef :: AST.TableRef -> Bool
isPlainTableRef tr =
    isNothing (AST.tableRefSample tr)
        && not (AST.tableRefFinal tr)
        && isNothing (AST.tableRefSystemTime tr)
        && not (AST.tableRefHasMySQLModifiers tr)
        && case locValue (AST.tableRefSource tr) of
            AST.TableSourceName _ -> True
            _ -> False

selectItemNonStarExpr :: AST.SelectItem -> Maybe AST.Expr
selectItemNonStarExpr si = case locValue (AST.selectItemExpr si) of
    AST.ExprStar -> Nothing
    AST.ExprQualifiedStar _ -> Nothing
    AST.ExprFieldStar _ -> Nothing
    AST.ExprWildcardModifier {} -> Nothing
    AST.ExprWildcardApply {} -> Nothing
    e -> Just e

-- | Classify a standalone query's 'Core.ReadMode' ('ReadRowCount', 'ReadRowExistence', or 'ReadData').
classifyQueryReadMode :: AnalysisContext -> AST.Query -> VisitorState -> Core.ReadMode
classifyQueryReadMode ctx query st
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
        || length (vsRelations st) /= 1 =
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

        isUnconditionalRowCountSelect sc =
            isBasePlainSelect sc
                && isPlainSingleFrom sc
                && not (null (AST.selectItems sc))
                && checkItems False (AST.selectItems sc)
            where
                checkItems hasCount [] = hasCount
                checkItems hasCount (L _ item : rest) = case selectItemNonStarExpr item of
                    Nothing -> False
                    Just expr
                        | isUnconditionalCountExpr ctx expr (ctxPureTableEnabled ctx) -> checkItems True rest
                        | isNonNullScalarLiteral expr -> checkItems hasCount rest
                        | otherwise -> False

        isPureExistenceSelectWithLimit sc =
            queryHasPositiveLimit query
                && isBasePlainSelect sc
                && isPlainSingleFrom sc
                && not (null (AST.selectItems sc))
                && all (maybe False isNonNullScalarLiteral . selectItemNonStarExpr . locValue) (AST.selectItems sc)

        isPureExistenceExistsQuery sc =
            isNothing (AST.queryLimit query)
                && isNothing (AST.queryOffset query)
                && isNothing (AST.selectFrom sc)
                && isBasePlainSelect sc
                && case AST.selectItems sc of
                    [L _ item]
                        | Just (AST.ExprExists (L _ subq)) <- selectItemNonStarExpr item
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
            colDefs = [Core.ColumnDef col False False False [] [] | col <- cols]
            transactional = semTableTransactional (dialectSemantics (ctxProfile ctx)) temporary
        pure
            Core.TableDef
                { Core.tableName = name
                , Core.tableTemporary = temporary
                , Core.tableRollbackPolicy = Core.tableRollbackFromTransactional transactional
                , Core.tableColumns = colDefs
                , Core.tableConstraints = []
                , Core.tableSources = []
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
        || not (null (vsPositionalInputs visitor))
        || not (null (vsMySQLTableAccess visitor))
        || not (null (vsMariaDBSystemTime visitor)) =
        ([], [])
    | AST.QueryBodySelect sc <- locValue (AST.queryBody query)
    , Just (AST.FromClause fromRefs) <- AST.selectFrom sc
    , not (null fromRefs)
    , all isPlainFromItem fromRefs
    , isNothing (AST.selectSample sc)
    , -- Subtotals can synthesize keys. Aliases and ordinal keys can also hide
      -- reads from the plain view-lineage extractor; keep all recorded reads.
      not (maybe False (AST.groupByHasModifiers . locValue) (AST.selectGrouping sc))
    , null (duckdbStructRows visitor)
    , not (null (AST.selectItems sc))
    , all (isJust . selectItemNonStarExpr . locValue) (AST.selectItems sc) =
        let outputNames = case mExplicitCols of
                Just cols | not (null cols) -> cols
                _ -> fromMaybe [] (selectOutputColumns ctx sc)
            relations = visitorRelations visitor excluded
         in fromMaybe ([], []) do
                (_, firstRel) <- listToMaybe relations
                guard (length outputNames == length (AST.selectItems sc))
                let colScope = relScope firstRel
                    lineage = zipWith (itemLineage relations colScope) outputNames (AST.selectItems sc)
                condParts <- collectCondParts sc
                resolvedLists <- traverse (resolvePartList relations colScope) condParts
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

        itemLineage relations colScope outCol (L _ item) =
            Core.ViewColumnLineage outCol $ do
                parts <- selectItemNonStarExpr item >>= collectExprColParts ctx
                resolved <- traverse (resolvePartList relations colScope) parts
                pure (dedupPreserve (concat resolved))

        resolvePartList relations colScope parts = case reverse parts of
            colPart : revQual ->
                let qual = map (canonicalIdentText ctx IdentRelation) (reverse revQual)
                    colIdent = canonicalIdent ctx IdentColumn colPart
                    matches =
                        [ Core.SourceColumn ref colIdent
                        | (ref, usage) <- relations
                        , relationQualifierMatches ref usage qual colScope (vsAliases visitor)
                        ]
                 in if null matches then Nothing else Just matches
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
                        <$> traverse (collectExprColParts ctx . locValue) (AST.queryOrderExpressions query)
            pure (p1 ++ p2 ++ p3 ++ p4 ++ p5)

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

        collectGroupPart = \case
            AST.GroupByExpr (L _ e) -> collectExprColParts ctx e
            AST.GroupByDirected (L _ e) _ -> collectExprColParts ctx e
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
