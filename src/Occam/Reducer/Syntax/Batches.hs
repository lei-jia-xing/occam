-- | Distributed-literal and independent-AST edit batching strategies.
module Occam.Reducer.Syntax.Batches (
    runCategoryBatches,
    runDeferredLiteralBatches,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable as Foldable (foldl', for_)
import Data.HashSet qualified as HashSet
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Certificate (checkEarlyRejectionBytesTracked, traceCertificateDecision)
import Occam.Core.Schema (DataWrite (dataWriteTarget), NameRef)
import Occam.Core.Semantics (CatalogOp (WriteDataOp), SemanticFacts (factOps))
import Occam.Metrics (FamilyTag (..), recordCandidateBuildTiming)
import Occam.Parser (
    ColumnTarget,
    ParserEdit (..),
    ParserEditCategory (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Pool (poolTrace)
import Occam.Reducer.Config (LiteralDeferralMode (..))
import Occam.Reducer.Support (earlyExit, recordEarlyRejectSkip)
import Occam.Reducer.Syntax.Execute (
    logAcceptedSyntaxEdit,
    recordSyntaxTest,
    syntaxDraft,
    testSyntaxWindow,
 )
import Occam.Reducer.Syntax.Index (
    SyntaxCandidate (..),
    SyntaxContext (..),
    SyntaxIndex,
    SyntaxStats,
    isPrimaryLiteralEdit,
    literalSavings,
    phaseCandidates,
 )
import Occam.Reducer.Syntax.Snapshot (
    applyParserEdits,
    independentEditBatches,
    updateSyntaxBatchSnapshot,
 )

-- | Execute batch rewrite sweeps (independent AST batches or distributed literal batches) for one edit category.
runCategoryBatches ::
    SyntaxContext ->
    IORef SyntaxStats ->
    ByteString ->
    [StatementUnit] ->
    SyntaxIndex ->
    [ColumnTarget] ->
    ParserEditCategory ->
    IO (ByteString, [StatementUnit], SyntaxIndex, [ColumnTarget])
runCategoryBatches context stats currentSQL currentUnits phases bundles category
    | syntaxAstBatching context
    , category `elem` [EditClause, EditConstraint, EditType, EditExpression, EditLiteral] =
        run "independent-ast-batch" \units index ->
            independentEditBatches category $
                if category == EditLiteral
                    then allNonRecursiveLiterals context units
                    else phaseCandidates category index
    | category == EditLiteral && syntaxDistributedLiteralBatches context =
        run "distributed-literal-batch" (\units _ -> distributedLiteralGroups SameTarget context units)
    | otherwise = pure (currentSQL, currentUnits, phases, bundles)
    where
        run label groups = exhaustEditBatches context stats category label groups currentSQL currentUnits phases bundles

-- | Try mixed-target literal edits after the ordinary syntax passes stall.
runDeferredLiteralBatches ::
    SyntaxContext ->
    IORef SyntaxStats ->
    ByteString ->
    [StatementUnit] ->
    SyntaxIndex ->
    [ColumnTarget] ->
    IO ByteString
runDeferredLiteralBatches context stats sql units index bundles
    | syntaxDistributedLiteralBatches context && not (syntaxAstBatching context) = do
        let groups snapshot _ = distributedLiteralGroups MixedTargets context snapshot
        (result, _, _, _) <-
            exhaustEditBatches
                context
                stats
                EditLiteral
                "distributed-literal-batch"
                groups
                sql
                units
                index
                bundles
        pure result
    | otherwise = pure sql

unitNonRecursiveLiterals :: SyntaxContext -> StatementUnit -> [ParserEdit]
unitNonRecursiveLiterals context unit =
    [ edit
    | facts <- maybe [] pure (unitFacts unit)
    , edit <- factEdits facts
    , parserEditCategory edit == EditLiteral
    , not (syntaxDeferRecursivePredicates context && parserEditRecursivePredicate edit)
    , syntaxShouldRun context edit
    ]

allNonRecursiveLiterals :: SyntaxContext -> [StatementUnit] -> [ParserEdit]
allNonRecursiveLiterals context = concatMap (unitNonRecursiveLiterals context)

primaryUnitLiterals :: SyntaxContext -> StatementUnit -> [ParserEdit]
primaryUnitLiterals context unit
    | deferLiterals == DeferLiteralsOff = eligible
    | otherwise = reverse (fst (Foldable.foldl' step ([], Set.empty) eligible))
    where
        deferLiterals = syntaxDeferLiteralVariants context
        eligible = unitNonRecursiveLiterals context unit
        step (!acc, !seenLitSpans) edit
            | isPrimaryLiteralEdit deferLiterals seenLitSpans edit =
                (edit : acc, Set.insert (parserEditStart edit, parserEditEnd edit) seenLitSpans)
            | otherwise = (acc, seenLitSpans)

unitEligibleLiterals :: SyntaxContext -> StatementUnit -> [ParserEdit]
unitEligibleLiterals context unit =
    [ edit
    | edit <- primaryUnitLiterals context unit
    , parserEditLabel edit == "simplify-literal"
    , literalSavings edit > 0
    ]

data LiteralBatchScope = SameTarget | MixedTargets

-- | Select the largest saving per statement for each shared replacement.
distributedLiteralGroups :: LiteralBatchScope -> SyntaxContext -> [StatementUnit] -> [[ParserEdit]]
distributedLiteralGroups scope context units =
    [ sortOn parserEditStart edits
    | (_, edits) <- sortOn groupOrder batches
    ]
    where
        batches =
            [ (replacement, edits)
            | (replacement, entries) <- Map.toList byRepl
            , edits@(_ : _ : _) <- splitTargets entries
            ]
        splitTargets entries = case scope of
            SameTarget -> Map.elems (Map.fromListWith (++) [(target, [edit]) | (target, edit) <- entries])
            MixedTargets -> case entries of
                (target, _) : rest | any ((/= target) . fst) rest -> [map snd entries]
                _ -> []

        byRepl = Foldable.foldl' addUnit Map.empty units
        addUnit groups unit =
            let target = uniqueWriteTarget unit
                bestPerRepl =
                    Map.fromListWith
                        (\new old -> if literalSavings new > literalSavings old then new else old)
                        [ ((parserEditReplacement e, parserEditStringLiteral e), e)
                        | e <- unitEligibleLiterals context unit
                        ]
                addEntry acc key edit = Map.insertWith (++) key [(target, edit)] acc
             in Map.foldlWithKey' addEntry groups bestPerRepl

        groupOrder ((repl, isStr), edits) =
            ( deferLowYield && any parserEditLowYield edits
            , Down (sum (map literalSavings edits))
            , BS.length repl
            , isStr
            , repl
            )
        deferLowYield = syntaxDeferLiteralVariants context /= DeferLiteralsOff

uniqueWriteTarget :: StatementUnit -> Maybe NameRef
uniqueWriteTarget unit = do
    facts <- factSemantics <$> unitFacts unit
    case Set.toList (Set.fromList [dataWriteTarget write | WriteDataOp write <- factOps facts]) of
        [target] -> Just target
        _ -> Nothing

-- | Build, early-reject check, and test a single syntax batch candidate.
probeSyntaxBatch ::
    SyntaxContext ->
    IORef SyntaxStats ->
    Int ->
    ByteString ->
    ParserEditCategory ->
    Text ->
    [ParserEdit] ->
    IO (Maybe ByteString)
probeSyntaxBatch context stats unitCount sql category label batch = evalContT do
    let candidate = BatchCandidate category label batch
    let rejected = syntaxRejectedBatches context
    seenRejected <- liftIO (readIORef rejected)
    candidateBytes <- case applyParserEdits sql batch of
        Just b
            | BS.length b < BS.length sql && not (HashSet.member b seenRejected) -> pure b
        _ -> earlyExit Nothing
    liftIO $ recordCandidateBuildTiming (syntaxStore context) (TagSyntax category label) 0
    earlyBytes <-
        liftIO
            $ traceCertificateDecision
                (poolTrace (syntaxPool context))
                (TagSyntax category label)
                (syntaxDraft sql candidate)
            $ checkEarlyRejectionBytesTracked (syntaxTracker context) (syntaxCert context) True candidateBytes
    for_ earlyBytes \reason -> do
        liftIO $ recordEarlyRejectSkip (syntaxStore context) reason
        liftIO $ modifyIORef' rejected (HashSet.insert candidateBytes)
        earlyExit Nothing
    liftIO do
        (tested, elapsed, accepted) <-
            testSyntaxWindow context sql unitCount [(0, candidate, candidateBytes)]
        modifyIORef' stats (recordSyntaxTest tested elapsed accepted)
        case accepted of
            Just (_, _, bytes) -> do
                logAcceptedSyntaxEdit context candidate sql bytes
                pure (Just bytes)
            Nothing -> modifyIORef' rejected (HashSet.insert candidateBytes) >> pure Nothing

-- | Subdivide failed batches until their remaining edits can be tested individually.
exhaustEditBatches ::
    SyntaxContext ->
    IORef SyntaxStats ->
    ParserEditCategory ->
    Text ->
    ([StatementUnit] -> SyntaxIndex -> [[ParserEdit]]) ->
    ByteString ->
    [StatementUnit] ->
    SyntaxIndex ->
    [ColumnTarget] ->
    IO (ByteString, [StatementUnit], SyntaxIndex, [ColumnTarget])
exhaustEditBatches context stats category label batches = go
    where
        go sql units phases bundles = search (Seq.fromList (batches units phases))
            where
                search pending = case Seq.viewl pending of
                    Seq.EmptyL -> pure (sql, units, phases, bundles)
                    batch Seq.:< rest ->
                        probeSyntaxBatch context stats (length units) sql category label batch >>= \case
                            Nothing ->
                                let (left, right) = splitAt (length batch `div` 2) batch
                                    subdivisions = [sub | sub@(_ : _ : _) <- [left, right]]
                                 in search (Foldable.foldl' (Seq.|>) rest subdivisions)
                            Just bytes -> do
                                (nextUnits, nextPhases, nextBundles) <-
                                    updateSyntaxBatchSnapshot context category units phases bundles batch bytes
                                go bytes nextUnits nextPhases nextBundles
