-- | DuckDB binds macro bodies at CREATE and expands them again at use.
module Occam.Dependency.DuckMacro (defineMacro, dropMacro, callMacro, defaultSequenceCandidates) where

import Data.List (union)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Core.Schema (
    DuckMacroCall (..),
    DuckMacroRef (..),
    Ident (..),
    NameRef (..),
    ReadFact (..),
    ReadMode (ReadData, ReadSchema),
    SequenceWrite (..),
    ViewReadEffect (..),
 )
import Occam.Core.Semantics (
    BarrierReason (UnknownStatementBarrier),
    BarrierScope (GlobalScope),
    ScopedBarrier (..),
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Barrier (relationSchemaBarrierKeys)
import Occam.Dependency.Query (
    ownedReleaseDeps,
    relationReadDeps,
    schemaPrefixDeps,
    sequenceAccessDeps,
 )
import Occam.Dependency.Resolve (
    duckOwnerNamespaceNames,
    duckViewOwnerNames,
    relationFallbackKey,
    resolveDuckMacroKeys,
 )
import Occam.Dependency.State (
    Catalog (..),
    DuckMacroState (..),
    Eval (..),
    OwnedKey (..),
    RelationKey (..),
    SequenceKey (..),
    SessionState,
    addBarrier,
    addDeps,
    addTouches,
    effectiveNamespacePrefix,
    recordOwnedRelease,
    rememberInputs,
 )

-- Collect possible deferred writes, not proven ownership: OR REPLACE may
-- have failed and the catalog can contain alternative macro bodies.
defaultSequenceCandidates :: SessionState -> Catalog -> [DuckMacroCall] -> [NameRef]
defaultSequenceCandidates session catalog = go Set.empty
    where
        go _ [] = []
        go seen (ref : rest)
            | Set.member ref seen = go seen rest
            | DuckMacroCall target@(DuckMacroRef kind _) _ <- ref =
                let matches =
                        [ candidate
                        | key <- resolveDuckMacroKeys session catalog target
                        , Just candidate <- [Map.lookup kind (catalogDuckMacros catalog) >>= Map.lookup key]
                        ]
                 in map sequenceWriteTarget (concatMap macroSequenceWrites matches)
                        ++ go
                            (Set.insert ref seen)
                            ([nested | m <- matches, ExpandDuckMacro nested <- Set.toList (macroReadEffects m)] ++ rest)

defineMacro ::
    StatementId ->
    DuckMacroRef ->
    [ReadFact] ->
    Set.Set ViewReadEffect ->
    [SequenceWrite] ->
    Eval ->
    Eval
defineMacro sid (DuckMacroRef kind ref) inputs effects writes eval =
    let catalog = evalCatalog eval
        key = relationFallbackKey (evalSession eval) ref
        macros = catalogDuckMacros catalog
        entries = Map.findWithDefault Map.empty kind macros
        previous = Map.lookup key entries
        deps =
            schemaPrefixDeps catalog (relationKeyName key)
                <> ownedReleaseDeps (evalSession eval) catalog (OwnedDuckMacro kind key)
                <> definitionScopeDeps (evalSession eval) catalog inputs effects writes
        touched = addTouches (relationSchemaBarrierKeys key) (addDeps deps eval)
        -- A definition may fail to bind. For plain CREATE either the slot
        -- was occupied, or the previous attempt failed. OR REPLACE likewise
        -- may leave the old body in place. Without a success witness both
        -- possibilities have the same conservative dependency summary.
        candidates = case previous of
            Just old ->
                DuckMacroState
                    sid
                    (inputs `union` macroInputs old)
                    (effects <> macroReadEffects old)
                    (writes `union` macroSequenceWrites old)
                    Nothing
            Nothing -> DuckMacroState sid inputs effects writes Nothing
        updated = Map.insert key candidates entries
     in rememberInputs (evalDeps touched) $
            addDeps (foldMap macroDeps previous) $
                touched {evalCatalog = catalog {catalogDuckMacros = Map.insert kind updated macros}}

-- Macro definitions bind in the active namespace, even if the macro's
-- qualified name names another schema. A two-part input can identify a
-- schema in an attached catalog. Keep that schema's definition evidence
-- in addition to the existing statement's normal binding reads.
definitionScopeDeps ::
    SessionState ->
    Catalog ->
    [ReadFact] ->
    Set.Set ViewReadEffect ->
    [SequenceWrite] ->
    Set.Set StatementId
definitionScopeDeps session catalog inputs effects writes =
    foldMap relationDeps inputs
        <> foldMap effectDeps effects
        <> foldMap (sequenceDeps . sequenceWriteTarget) writes
    where
        namespace = case effectiveNamespacePrefix session of
            [Ident "memory", schema] -> [schema]
            path@[_, _] -> path
            _ -> []
        names = duckOwnerNamespaceNames namespace
        relationDeps fact =
            foldMap
                ( \name ->
                    relationReadDeps
                        session
                        catalog
                        (RelationKey False name)
                        ReadSchema
                        (readColumns fact)
                        (readOnly fact)
                )
                (names (readSource fact))
        sequenceDeps ref =
            foldMap
                ( \name ->
                    let key = SequenceKey False name
                     in sequenceAccessDeps session catalog (NameRef name False) key ReadSchema
                            <> ownedReleaseDeps session catalog (OwnedSequence key)
                )
                (names ref)
        effectDeps = \case
            ReadDuckSequence ref -> sequenceDeps ref
            ExpandDuckMacro (DuckMacroCall (DuckMacroRef kind ref) _) ->
                let entries = Map.findWithDefault Map.empty kind (catalogDuckMacros catalog)
                    deps name =
                        let key = RelationKey False name
                         in foldMap macroDeps (Map.lookup key entries)
                                <> ownedReleaseDeps session catalog (OwnedDuckMacro kind key)
                 in foldMap deps (names ref)
            _ -> Set.empty

dropMacro :: StatementId -> DuckMacroRef -> Eval -> Eval
dropMacro sid ref@(DuckMacroRef kind _) eval
    | [key] <- resolveDuckMacroKeys (evalSession eval) catalog ref
    , Just old <- Map.lookup kind (catalogDuckMacros catalog) >>= Map.lookup key =
        let released = recordOwnedRelease sid (OwnedDuckMacro kind key) catalog
            entries = Map.adjust (Map.delete key) kind (catalogDuckMacros catalog)
         in addDeps
                (macroDeps old)
                eval {evalCatalog = released {catalogDuckMacros = entries}}
    | otherwise = eval
    where
        catalog = evalCatalog eval

macroDeps :: DuckMacroState -> Set.Set StatementId
macroDeps macro = Set.insert (macroDefinition macro) (foldMap Set.singleton (macroRestoredBy macro))

-- Expand against the live catalog. Share the recursion guard with stored
-- views, which can themselves call a macro from its own input graph.
callMacro ::
    (Eval -> ReadFact -> Eval) ->
    (Eval -> SequenceWrite -> Eval) ->
    (ReadMode -> Eval -> ViewReadEffect -> Eval) ->
    Maybe RelationKey ->
    ReadMode ->
    DuckMacroCall ->
    Eval ->
    Eval
callMacro readInput writeSequence replay scope mode call@(DuckMacroCall ref@(DuckMacroRef kind name) fallback) eval
    | Set.member visit (evalVisitedDuckMacros eval) = eval
    | Nothing <- scope, length ordinary /= 1 = unresolved visited
    | null matches = case fallback of
        Just sources -> foldl' readInput base [ReadFact source mode [] False | source <- sources]
        Nothing -> unresolved base
    | otherwise = foldl' expand scopedBase matches
    where
        catalog = evalCatalog eval
        session = evalSession eval
        ordinary = resolveDuckMacroKeys session catalog ref
        scoped = map (RelationKey False) (duckViewOwnerNames scope name)
        keys = Set.toList (Set.fromList (ordinary ++ scoped))
        matches =
            [ macro | key <- keys, Just macro <- [Map.lookup kind (catalogDuckMacros catalog) >>= Map.lookup key]
            ]
        temporary = relationFallbackKey session name {nameRefTemp = True}
        releases = foldMap (ownedReleaseDeps session catalog . OwnedDuckMacro kind) (temporary : keys)
        base = addDeps releases visited
        -- A scoped candidate definition may never have bound. When the
        -- frontend supplied a builtin fallback, keep its inputs as well.
        scopedBase = case (scope, fallback) of
            (Just _, Just sources) -> foldl' readInput base [ReadFact source mode [] False | source <- sources]
            _ -> base
        expand current macro =
            let bound = addDeps (macroDeps macro) current
                readBody st fact = readInput st (if mode == ReadSchema then fact {readMode = ReadSchema} else fact)
                inputs = foldl' readBody bound (macroInputs macro)
                effects = if mode == ReadSchema then inputs else foldl' writeSequence inputs (macroSequenceWrites macro)
             in foldl' (replay mode) effects (macroReadEffects macro)
        -- A bind-only or differently scoped visit cannot suppress this expansion.
        visit = (scope, if mode == ReadSchema then ReadSchema else ReadData, call)
        visited = eval {evalVisitedDuckMacros = Set.insert visit (evalVisitedDuckMacros eval)}
        unresolved = addBarrier (ScopedBarrier GlobalScope UnknownStatementBarrier (Just "unresolved DuckDB macro"))
