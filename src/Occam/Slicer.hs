-- | Backward graph slicing and dependency-closure routines over statement IDs.
module Occam.Slicer (
    backwardSlice,
    backwardSliceMany,
    backwardSliceFast,
    backwardSliceManyFast,
    closeFromBoundary,
    successorIndex,
    shortestDependencyPath,
    forwardSliceMany,
    forwardSliceIndexed,
    reduceStatementDependencies,
) where

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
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
forwardSliceMany roots graph = forwardSliceIndexed (successorIndex (graphFastEdges graph)) roots

-- | Reuse a successor index for multiple forward slices of the same graph.
forwardSliceIndexed :: IntMap IntSet -> IntSet -> IntSet
forwardSliceIndexed successors roots = visitReachable successors roots roots

{- | Transitive reduction of the statement DAG: each edge points to a smaller
statement ID. Sweep direct predecessors and the reachable frontier together
in descending order. A direct predecessor already reached from a larger one
is redundant. Because every edge points backwards, processed vertices cannot
re-enter the frontier. The frontier is local to one node and stops at its
earliest direct predecessor.
-}
reduceStatementDependencies :: IntMap IntSet -> IntMap IntSet
reduceStatementDependencies edges = IntMap.map keepDirect edges
    where
        keepDirect predecessors
            | IntSet.size predecessors <= 1 = predecessors
            | otherwise = select IntSet.empty predecessors IntSet.empty
            where
                earliest = IntSet.findMin predecessors

                select !kept candidates frontier = case IntSet.maxView candidates of
                    Nothing -> kept
                    Just (target, remaining)
                        -- The last target needs no further traversal if
                        -- it was already discovered.
                        | IntSet.null remaining && IntSet.member target frontier -> kept
                        | otherwise -> case IntSet.maxView frontier of
                            Just (reached, pending)
                                | reached > target -> select kept candidates (advance reached pending)
                                | reached == target -> select kept remaining (advance reached pending)
                            _ -> select (IntSet.insert target kept) remaining (advance target frontier)

                advance node pending =
                    let earlier = IntMap.findWithDefault IntSet.empty node edges
                        (_, atEarliest, later) = IntSet.splitMember earliest earlier
                        relevant = if atEarliest then IntSet.insert earliest later else later
                     in IntSet.union pending relevant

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

{- | Breadth-first search; increasing statement IDs break ties within each
adjacency list. Predecessors stored in @parents@ form a genuine witness.
-}
shortestDependencyPath :: IntMap IntSet -> IntSet -> Int -> Maybe [Int]
shortestDependencyPath edges roots target = walk (Seq.fromList (IntSet.toAscList roots)) (IntMap.fromSet id roots)
    where
        walk !pending !parents = case Seq.viewl pending of
            Seq.EmptyL -> Nothing
            node Seq.:< remaining
                | node == target -> reconstruct parents target []
                | otherwise ->
                    let (more, nextParents) =
                            IntSet.foldl'
                                (add node)
                                (remaining, parents)
                                (IntMap.findWithDefault IntSet.empty node edges)
                     in walk more nextParents
        add parent (pending, parents) node
            | IntMap.member node parents = (pending, parents)
            | otherwise = (pending Seq.|> node, IntMap.insert node parent parents)
        reconstruct parents node later
            | IntSet.member node roots = Just (node : later)
            | otherwise = do
                parent <- IntMap.lookup node parents
                reconstruct parents parent (node : later)
