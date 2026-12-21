-- | Backward graph slicing and dependency-closure routines over statement IDs.
module Occam.Slicer (
    backwardSlice,
    backwardSliceMany,
    backwardSliceFast,
    backwardSliceManyFast,
    closeFromBoundary,
    successorIndex,
    forwardSliceMany,
    reduceStatementDependencies,
) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Types (StatementId (..))
import Occam.Dependency (DependencyGraph (..))

-- | Computes the backward slice reachable from a target statement.
backwardSlice :: StatementId -> DependencyGraph -> Set StatementId
backwardSlice target = backwardSliceMany (Set.singleton target)

-- | Computes the backward slice reachable from a target statement ID directly as an 'IntSet'.
backwardSliceFast :: Int -> DependencyGraph -> IntSet
backwardSliceFast target = backwardSliceManyFast (IntSet.singleton target)

-- | Computes the union of backward slices for multiple targets.
backwardSliceMany :: Set StatementId -> DependencyGraph -> Set StatementId
backwardSliceMany roots graph@DependencyGraph {..}
    | IntMap.null graphFastEdges = go roots (Set.toList roots)
    | otherwise =
        let !rootInts = IntSet.fromList (map unStatementId (Set.toList roots))
            !visitedInts = backwardSliceManyFast rootInts graph
         in Set.fromList (map StatementId (IntSet.toList visitedInts))
    where
        go !visited [] = visited
        go visited (curr : rest) =
            let deps = Map.findWithDefault Set.empty curr graphEdges
                newNodes = deps `Set.difference` visited
             in if Set.null newNodes
                    then go visited rest
                    else go (visited `Set.union` newNodes) (Set.foldl' (flip (:)) rest newNodes)

-- | Fast backward slice union using 'IntSet' representation.
backwardSliceManyFast :: IntSet -> DependencyGraph -> IntSet
backwardSliceManyFast roots DependencyGraph {..}
    | IntMap.null graphFastEdges =
        let legacyRoots = Set.fromList (map StatementId (IntSet.toList roots))
            goLegacy !visited [] = visited
            goLegacy visited (curr : rest) =
                let deps = Map.findWithDefault Set.empty curr graphEdges
                    newNodes = deps `Set.difference` visited
                 in if Set.null newNodes
                        then goLegacy visited rest
                        else goLegacy (visited `Set.union` newNodes) (Set.foldl' (flip (:)) rest newNodes)
            legacyVisited = goLegacy legacyRoots (Set.toList legacyRoots)
         in IntSet.fromList (map unStatementId (Set.toList legacyVisited))
    | otherwise = visitReachable graphFastEdges roots roots

-- | Reverse an adjacency map so each node points to the statements that depend on it.
successorIndex :: IntMap IntSet -> IntMap IntSet
successorIndex = IntMap.foldlWithKey' addEdges IntMap.empty
    where
        addEdges index dependent =
            IntSet.foldl'
                (\acc predecessor -> IntMap.insertWith IntSet.union predecessor (IntSet.singleton dependent) acc)
                index

-- | Roots and the transitive set of statements that depend on them.
forwardSliceMany :: IntSet -> DependencyGraph -> IntSet
forwardSliceMany roots graph = visitReachable (successorIndex (graphFastEdges graph)) roots roots

{- | Transitive reduction of the statement DAG: every edge points to a smaller
statement ID. Stop each search at the target and never traverse past it.
-}
reduceStatementDependencies :: IntMap IntSet -> IntMap IntSet
reduceStatementDependencies edges = IntMap.map keepDirect edges
    where
        keepDirect predecessors =
            IntSet.filter
                (\target -> not (reachable target IntSet.empty (above target predecessors)))
                predecessors

        above target = IntSet.toDescList . snd . IntSet.split target

        reachable _ _ [] = False
        reachable target seen (node : pending)
            | IntSet.member node seen = reachable target seen pending
            | otherwise =
                let earlier = IntMap.findWithDefault IntSet.empty node edges
                 in IntSet.member target earlier
                        || reachable target (IntSet.insert node seen) (above target earlier ++ pending)

-- | Close a subset of an already closed set by scanning its deleted vertices.
closeFromBoundary :: IntMap IntSet -> IntMap IntSet -> IntSet -> IntSet -> IntSet
closeFromBoundary predecessors successors kept deleted =
    visitReachable predecessors (IntSet.union kept boundary) boundary
    where
        boundary = IntSet.filter touchesKept deleted
        touchesKept sid =
            not (IntSet.disjoint kept (IntMap.findWithDefault IntSet.empty sid successors))

-- Vertices already in the visited set need no further visit. For deletion
-- closure, all missing direct predecessors of the retained set are roots.
visitReachable :: IntMap IntSet -> IntSet -> IntSet -> IntSet
visitReachable edges initialVisited roots = go initialVisited (IntSet.toList roots)
    where
        go !visited [] = visited
        go visited (curr : rest) =
            let deps = IntMap.findWithDefault IntSet.empty curr edges
                newNodes = deps `IntSet.difference` visited
             in if IntSet.null newNodes
                    then go visited rest
                    else go (visited `IntSet.union` newNodes) (IntSet.foldl' (flip (:)) rest newNodes)
