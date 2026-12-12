{- | Script-wide column co-reduction bundle assembly.

Tracks table generation chains across renames, sibling-spelling ambiguity,
schema/relation/dependent fences, transaction opacity, constraint and reference
fences, positional @INSERT@/@VALUES@ binding, and site validation.
-}
module Occam.Frontend.Columns.Assemble (
    ColumnInput (..),
    assembleColumnsWith,
    blockConstraint,
    blockRead,
    blockStar,
    blockAmbiguous,
    blockUnknown,
    blockGeneration,
    blockShape,
    blockDependent,
    blockSpan,
) where

import Data.ByteString (ByteString)
import Data.Maybe (catMaybes)
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Core.Types qualified as Core
import Occam.Facts (ColumnTarget (..))
import Occam.Frontend.Columns.Analysis (
    PreParsedUnit,
    analyzeColumnUnit,
    createColumns,
    emptyColumnUnit,
 )
import Occam.Frontend.Columns.Assemble.Build (buildAssembly)
import Occam.Frontend.Columns.Assemble.Scope (
    buildScope,
    hasDuplicateNames,
    planTables,
 )
import Occam.Frontend.Columns.Assemble.Target (
    blockedTarget,
    columnTarget,
    createSites,
    projectionTargets,
 )
import Occam.Frontend.Columns.Assemble.Types (
    Assembly (..),
    TablePlan (..),
    UnitView (..),
    blockAmbiguous,
    blockConstraint,
    blockDependent,
    blockGeneration,
    blockRead,
    blockShape,
    blockSpan,
    blockStar,
    blockUnknown,
 )

{- | One entry per statement in source order. Opaque entries retain their
position and fence table edits; a semantic analysis always requires its AST.
-}
data ColumnInput
    = OpaqueUnit !Core.Statement
    | AnalyzedUnit !Core.Statement !Core.SemanticFacts !PreParsedUnit

{- | Assemble bundles from a single script. Supply the original parse and
semantic facts together, or mark the entire unit opaque. Never omit a unit.
-}
assembleColumnsWith :: ByteString -> [ColumnInput] -> [ColumnTarget]
assembleColumnsWith source inputs =
    concatMap planTargets (planTables (asmViews assembly))
        ++ concatMap (projectionTargets views source) views
    where
        views = zipWith toView [0 ..] inputs
        toView idx input = case input of
            OpaqueUnit stmt -> view stmt Nothing emptyColumnUnit
            AnalyzedUnit stmt sem parsed ->
                view stmt (Just sem) (analyzeColumnUnit source (Core.stmtRaw stmt) sem parsed)
            where
                view stmt = case Core.stmtSpan stmt of
                    Core.Span start end -> UnitView idx start end
        assembly = buildAssembly views

        defineTargets plan mScope (unitIdx, tblDef, mGeom) =
            let cols = Core.tableColumns tblDef
                dupNames = hasDuplicateNames cols
                arity = length cols
                geometries = maybe [] createColumns mGeom
                resolveGeometry defined = \case
                    Just (name, spanForColumn) | name == Core.columnName defined -> spanForColumn
                    _ -> Nothing
                buildTarget ordinal defined geometry =
                    let createSpan = resolveGeometry defined geometry
                     in case mScope of
                            Nothing ->
                                let sites = createSites unitIdx createSpan
                                 in Just (blockedTarget (tpName plan) (Core.columnName defined) ordinal sites blockGeneration)
                            Just scope ->
                                columnTarget
                                    assembly
                                    source
                                    (tpName plan)
                                    (unitIdx, tblDef)
                                    arity
                                    dupNames
                                    scope
                                    (ordinal, defined, createSpan)
             in catMaybes (zipWith3 buildTarget [0 ..] cols (map Just geometries ++ repeat Nothing))

        planTargets plan =
            let unique = length (tpDefines plan) == 1
                mScope = case tpDefines plan of
                    [(defUnit, _, _)] | unique -> Just (buildScope assembly (tpName plan) defUnit)
                    _ -> Nothing
             in concatMap (defineTargets plan mScope) (tpDefines plan)
