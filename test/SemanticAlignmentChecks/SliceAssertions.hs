{-# LANGUAGE OverloadedStrings #-}

-- | Shared helpers for slicing SQL and checking statement-level semantic facts.
module SemanticAlignmentChecks.SliceAssertions (parseAndSlice, singleUnitFacts) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.IntSet qualified as IntSet
import Occam.Core (SemanticFacts, Statement (stmtRaw))
import Occam.Dependency (DependencyGraph, analyzeStatements)
import Occam.Facts (StatementFacts (factSemantics), StatementUnit (unitFacts, unitStatement))
import Occam.Frontend.Pipeline (parseFrontend)
import Occam.Parser (ParsedSQL (parsedInitialSession, parsedUnits), SQLDialect, defaultParseOptions)
import Occam.Slicer (backwardSliceFast)
import Test.Tasty.HUnit (assertFailure)

parseAndSlice ::
    SQLDialect ->
    ByteString ->
    Int ->
    IO (ParsedSQL, DependencyGraph, IntSet.IntSet, ByteString)
parseAndSlice dialect sql rootIdx =
    case parseFrontend (defaultParseOptions dialect) sql of
        Left err -> assertFailure ("parseFrontend failed: " <> show err)
        Right parsed ->
            let units = parsedUnits parsed
                graph = analyzeStatements (parsedInitialSession parsed) units
                deps = backwardSliceFast rootIdx graph
                kept =
                    [ stmtRaw (unitStatement u)
                    | (idx, u) <- zip [1 ..] units
                    , IntSet.member idx deps
                    ]
                sliceSql = BSC.unlines (map (<> ";") kept)
             in pure (parsed, graph, deps, sliceSql)

singleUnitFacts :: ParsedSQL -> Int -> IO SemanticFacts
singleUnitFacts parsed idx =
    case drop (idx - 1) (parsedUnits parsed) of
        u : _ -> case unitFacts u of
            Just sf -> pure (factSemantics sf)
            Nothing -> assertFailure ("unit #" <> show idx <> " had no SemanticFacts")
        [] -> assertFailure ("missing unit #" <> show idx)
