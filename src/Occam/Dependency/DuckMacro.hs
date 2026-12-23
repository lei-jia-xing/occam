-- | DuckDB binds macro bodies at CREATE and expands them again at use.
module Occam.Dependency.DuckMacro (defineMacro, dropMacro, callMacro) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Core.Schema (
    DuckMacroCall (..),
    DuckMacroRef (..),
    NameRef (..),
    ReadFact (..),
    ReadMode (ReadData),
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
    addBarrier,
    addDeps,
    addTouches,
    recordOwnedRelease,
    rememberInputs,
 )

defineMacro :: StatementId -> DuckMacroRef -> Bool -> [ReadFact] -> [DuckMacroCall] -> Eval -> Eval
defineMacro sid (DuckMacroRef kind ref) replace inputs calls eval =
    let catalog = evalCatalog eval
        key = relationFallbackKey (evalSession eval) ref
        macros = catalogDuckMacros catalog
        entries = Map.findWithDefault Map.empty kind macros
        previous = Map.lookup key entries
        deps =
            schemaPrefixDeps catalog (relationKeyName key)
                <> ownedReleaseDeps (evalSession eval) catalog (OwnedDuckMacro kind key)
        touched = addTouches (relationSchemaBarrierKeys key) (addDeps deps eval)
        updated = Map.insert key (DuckMacroState sid inputs calls Nothing) entries
     in case previous of
            Just old | not replace -> addDeps (macroDeps old) touched
            _ ->
                -- A macro retains its bound table names across DROP/CREATE, so
                -- recreating a referenced table must keep the intervening DROP.
                rememberInputs (evalDeps touched) $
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
callMacro :: (Eval -> ReadFact -> Eval) -> DuckMacroCall -> Eval -> Eval
callMacro readInput call@(DuckMacroCall ref@(DuckMacroRef kind name) fallback) eval
    | Set.member call (evalVisitedDuckMacros eval) = eval
    | [key] <- resolveDuckMacroKeys session catalog ref =
        let temporary = relationFallbackKey session name {nameRefTemp = True}
            releases = foldMap (ownedReleaseDeps session catalog . OwnedDuckMacro kind) [key, temporary]
            base = addDeps releases visited
         in case Map.lookup kind (catalogDuckMacros catalog) >>= Map.lookup key of
                Just macro ->
                    let bound = addDeps (macroDeps macro) base
                        inputs = foldl' readInput bound (macroInputs macro)
                     in foldl' (flip (callMacro readInput)) inputs (macroCalls macro)
                Nothing -> case fallback of
                    Just sources -> foldl' readInput base [ReadFact source ReadData [] False | source <- sources]
                    Nothing -> unresolved base
    | otherwise = unresolved visited
    where
        catalog = evalCatalog eval
        session = evalSession eval
        visited = eval {evalVisitedDuckMacros = Set.insert call (evalVisitedDuckMacros eval)}
        unresolved = addBarrier (ScopedBarrier GlobalScope UnknownStatementBarrier (Just "unresolved DuckDB macro"))
