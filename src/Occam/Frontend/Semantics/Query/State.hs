-- | Visitor-state constructors and recording helpers for query analysis.
module Occam.Frontend.Semantics.Query.State (
    currentAliasScope,
    cteBindingAt,
    initialVisitorState,
    nextFactor,
    popCteScope,
    pushCteScope,
    recordAlias,
    recordAliasOpt,
    recordAliasTarget,
    recordOpaqueNamedAlias,
    recordNamedRelation,
    recordRelationUse,
    recordRelationWith,
    recordUserVar,
    relIsCte,
) where

import Control.Monad (
    when,
 )
import Control.Monad.Trans.State.Strict (
    gets,
    modify',
 )
import Data.Foldable as Foldable (traverse_)
import Data.List (findIndex)

import Data.Maybe (
    fromMaybe,
    listToMaybe,
 )

import Data.Sequence qualified as Seq
import Data.Set qualified as Set

import Data.Text (Text)

import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdentText,
    relationRef,
 )

import Occam.Frontend.Semantics.Sequence (
    SequenceState,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))

import Occam.Frontend.Semantics.Query.Types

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
        , vsCteScopes = map (cteScope ctx) (ctxEnclosingWith ctx)
        , vsVisitedCteBodies = []
        , vsRelations = []
        , vsUnmodeledRelationSpans = []
        , vsReadsCatalogExpression = False
        , vsReadsLiveStorageCatalog = False
        , vsUnmodeledTableSource = False
        , vsDuckDBTableSample = False
        , vsCteCopyTo = False
        , vsPositionalInputs = []
        , vsScanOrderInputs = []
        , vsStoredPeerInputs = []
        , vsMySQLTableAccess = []
        , vsMariaDBSystemTime = []
        , vsDuckMacroCalls = []
        , vsHasFunction = False
        , vsSqliteLike = False
        , vsObjectAliasCast = False
        , vsMariaDBRowCount = False
        , vsMariaDBFoundRows = False
        , vsMySQLWarningCount = False
        , vsMariaDBRowsExamined = False
        , vsReadsLastInsertId = False
        , vsMaySetLastInsertId = False
        , vsIgnoredFunctionRoots = ignoredFnRoots
        , vsIgnoredRelationSpans = []
        , vsIgnoredUserVarSpans = ignoredVarSpans
        , vsHasQuery = False
        , vsSelectIntoCount = 0
        , vsColumns = []
        , vsSqliteBooleanColumns = []
        , vsExactColumns = []
        , vsExactSuppress = False
        , vsExactAllowSelectAliases = False
        , vsExactShadowed = Set.empty
        , vsSelectAliases = Set.empty
        , vsArrayJoinAliases = Set.empty
        , vsOpaqueScopes = Set.empty
        , vsColumnAliasedSpans = Set.empty
        , vsColumnAliasedNames = Set.empty
        , vsExactUsingCols = []
        , vsNiladicColumns = []
        , vsJoinInputColumnAliases = []
        , vsInsideAssignmentTarget = False
        , vsWholeRows = []
        , vsAliases = Seq.singleton (AliasScope Nothing [] Nothing Nothing 0)
        , vsAliasScopeStack = [0]
        , vsSelectScopes = []
        , vsPendingDerivedLimits = Nothing
        , vsSequences = mSeq
        , vsUserVars = []
        , vsUnknownUserVarRead = False
        , vsImplicitRelationReads = []
        , vsTypeNames = []
        , vsIndexHints = []
        , vsUnknownIndexCollation = False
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
recordAlias alias = recordAliasTarget alias . maybe (AliasLocal []) AliasRelation

recordAliasTarget :: AST.Alias -> AliasTarget -> VisitM ()
recordAliasTarget alias target = do
    ctx <- gets vsContext
    installAliasName (canonicalIdentText ctx IdentRelation (locValue (AST.aliasName alias))) target

recordOpaqueNamedAlias :: Text -> VisitM ()
recordOpaqueNamedAlias name = installAliasName name (AliasLocal [])

installAliasName :: Text -> AliasTarget -> VisitM ()
installAliasName name target = do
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

-- Keep the lexical binding used to recognize the CTE. A history
-- consumer can then follow the definition without resolving names again.
cteBindingAt :: [Core.Ident] -> Int -> VisitM RelationBinding
cteBindingAt parts start = case parts of
    [Core.Ident name] -> do
        scopes <- gets vsCteScopes
        pure $
            fromMaybe LookupRelation $
                listToMaybe [CteRelation body | scope <- scopes, Just body <- [matchScope name scope]]
    _ -> pure LookupRelation
    where
        matchScope name scope =
            let bindings = cteScopeBindings scope
                containsStart (_, ByteSpan a b) = a <= start && start < b
                visible
                    | cteScopeRecursive scope = bindings
                    | otherwise = maybe bindings (`take` bindings) (findIndex containsStart bindings)
             in case [body | (candidate, body) <- visible, candidate == name] of
                    [] -> Nothing
                    [body] -> Just (Just body)
                    _ -> Just Nothing

recordRelationWith :: Maybe Core.NameRef -> ByteSpan -> Int -> Maybe Text -> Bool -> VisitM ()
recordRelationWith = recordRelationUse LookupRelation

recordRelationUse ::
    RelationBinding -> Maybe Core.NameRef -> ByteSpan -> Int -> Maybe Text -> Bool -> VisitM ()
recordRelationUse role mRef sp factor mAlias only = do
    ignored <- gets (elem sp . vsIgnoredRelationSpans)
    nested <- gets vsNestedDmlDepth
    when (nested == 0 && not ignored) do
        binding <- case mRef of
            Just ref
                | role == LookupRelation
                , not (Core.nameRefTemp ref) ->
                    cteBindingAt (Core.nameParts (Core.nameRefName ref)) (spanStart sp)
            _ -> pure role
        scopeIdx <- currentAliasScope
        let use =
                RelationUse
                    { relName = mRef
                    , relSpan = sp
                    , relBinding = binding
                    , relScope = scopeIdx
                    , relAlias = mAlias
                    , relFactor = factor
                    , relOnly = only
                    , relJoinKeys = []
                    }
        modify' (\s -> s {vsRelations = use : vsRelations s})

relIsCte :: RelationUse -> Bool
relIsCte usage = case relBinding usage of
    CteRelation _ -> True
    _ -> False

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
    modify' (\s -> s {vsCteScopes = CteScope False [] : vsCteScopes s})
pushCteScope (Just (L _ withClause)) = do
    ctx <- gets vsContext
    modify' (\s -> s {vsCteScopes = cteScope ctx withClause : vsCteScopes s})

-- Both the outer traversal and a CTE writer's separate visitor must resolve
-- names using the same folding, recursive flag and body positions.
cteScope :: AnalysisContext -> AST.WithClause -> CteScope
cteScope ctx withClause =
    CteScope
        (AST.withRecursive withClause)
        [ (canonicalIdentText ctx IdentRelation (locValue (AST.cteName cte)), locSpan (AST.cteBody cte))
        | L _ cte <- AST.withCtes withClause
        ]

popCteScope :: VisitM ()
popCteScope = modify' (\s -> s {vsCteScopes = drop 1 (vsCteScopes s)})
