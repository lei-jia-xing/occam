-- | DuckDB binds macro bodies at CREATE and expands them again at use.
module Occam.Dependency.DuckMacro (defineMacro, dropMacro, callMacro, defaultSequenceCandidates) where

import Data.List (union)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Core.Schema (
    DuckMacroCall (..),
    DuckMacroRef (..),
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
import Occam.Dependency.Query (ownedReleaseDeps, schemaPrefixDeps)
import Occam.Dependency.Resolve (relationFallbackKey, resolveDuckMacroKeys)
import Occam.Dependency.State (
    Catalog (..),
    DuckMacroState (..),
    Eval (..),
    OwnedKey (..),
    RelationKey (..),
    SessionState,
    addBarrier,
    addDeps,
    addTouches,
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
    ReadMode ->
    DuckMacroCall ->
    Eval ->
    Eval
callMacro readInput writeSequence replay mode call@(DuckMacroCall ref@(DuckMacroRef kind name) fallback) eval
    | Set.member visit (evalVisitedDuckMacros eval) = eval
    | [key] <- resolveDuckMacroKeys session catalog ref =
        let temporary = relationFallbackKey session name {nameRefTemp = True}
            releases = foldMap (ownedReleaseDeps session catalog . OwnedDuckMacro kind) [key, temporary]
            base = addDeps releases visited
         in case Map.lookup kind (catalogDuckMacros catalog) >>= Map.lookup key of
                Just macro ->
                    let bound = addDeps (macroDeps macro) base
                        readBody current fact = readInput current (if mode == ReadSchema then fact {readMode = ReadSchema} else fact)
                        inputs = foldl' readBody bound (macroInputs macro)
                        effects = if mode == ReadSchema then inputs else foldl' writeSequence inputs (macroSequenceWrites macro)
                     in foldl' (replay mode) effects (macroReadEffects macro)
                Nothing -> case fallback of
                    Just sources -> foldl' readInput base [ReadFact source mode [] False | source <- sources]
                    Nothing -> unresolved base
    | otherwise = unresolved visited
    where
        catalog = evalCatalog eval
        session = evalSession eval
        -- A bind-only visit must not suppress a later evaluation in the same statement.
        visit = (if mode == ReadSchema then ReadSchema else ReadData, call)
        visited = eval {evalVisitedDuckMacros = Set.insert visit (evalVisitedDuckMacros eval)}
        unresolved = addBarrier (ScopedBarrier GlobalScope UnknownStatementBarrier (Just "unresolved DuckDB macro"))
