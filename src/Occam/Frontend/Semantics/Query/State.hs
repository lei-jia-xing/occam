-- | Visitor-state constructors and recording helpers for query analysis.
module Occam.Frontend.Semantics.Query.State (
    currentAliasScope,
    initialVisitorState,
    isCteReference,
    nextFactor,
    popCteScope,
    pushCteScope,
    recordAlias,
    recordAliasOpt,
    recordAliasTarget,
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
import Data.Foldable as Foldable (
    find,
    traverse_,
 )

import Data.Maybe (
    fromMaybe,
    listToMaybe,
 )

import Data.Sequence qualified as Seq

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
        , vsRelations = []
        , vsUnmodeledRelationSpans = []
        , vsUnmodeledTableSource = False
        , vsDuckDBTableSample = False
        , vsCteCopyTo = False
        , vsPositionalInputs = []
        , vsSQLiteLimitedInputs = []
        , vsMySQLTableAccess = []
        , vsMariaDBSystemTime = []
        , vsHasFunction = False
        , vsObjectAliasCast = False
        , vsMariaDBRowCount = False
        , vsIgnoredFunctionRoots = ignoredFnRoots
        , vsIgnoredRelationSpans = []
        , vsIgnoredUserVarSpans = ignoredVarSpans
        , vsSelectIntoCount = 0
        , vsColumns = []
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
    modify' (\s -> s {vsCteScopes = cteScope ctx withClause : vsCteScopes s})

-- Both the outer traversal and a CTE writer's separate visitor must resolve
-- names using the same folding, recursive flag and body positions.
cteScope :: AnalysisContext -> AST.WithClause -> CteScope
cteScope ctx withClause =
    let names =
            map
                (canonicalIdentText ctx IdentRelation . locValue . AST.cteName . locValue)
                (AST.withCtes withClause)
        spans = map (Just . locSpan . AST.cteBody . locValue) (AST.withCtes withClause)
     in CteScope (AST.withRecursive withClause) names spans

popCteScope :: VisitM ()
popCteScope = modify' (\s -> s {vsCteScopes = drop 1 (vsCteScopes s)})
