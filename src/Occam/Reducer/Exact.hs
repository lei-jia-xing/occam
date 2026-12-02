-- | Exact statement-deletion search using verified rejection certificates.
module Occam.Reducer.Exact (
    RejectionCertificate (..),
    matchesCertificate,
    ExactSearchResult (..),
    ExactSearchStatus (..),
    searchExactFromAccepted,
    searchExactFromIncumbent,
    searchExactAcceptedStatements,
    exactStatementAuditEvidence,
) where

import Control.Exception (evaluate)
import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (State, get, put, runState)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find)
import Data.Maybe (listToMaybe)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric.Natural (Natural)
import Occam.Certificate.Signed (RejectionCertificate (..), matchesCertificate)
import Occam.Core.Oracle (OracleOutcome (..))
import Occam.Core.Types (Span (spanStartByte), Statement (..), StatementId (..))
import Occam.Pool (OraclePool, poolOracle, reportCandidateCount)
import Occam.Reducer.Config (ReductionEvidence (..))
import Occam.Reducer.Statement (cutRemovedStatementInts, statementDeletionExtents)

data ExactSearchStatus
    = ExactOptimal
    | ExactNodeBudgetReached
    | ExactOracleInconclusive
    deriving (Eq, Show)

data ExactSearchResult = ExactSearchResult
    { exactKept :: !IntSet
    , exactStatus :: !ExactSearchStatus
    , exactProbes :: !Natural
    , exactSolverNodes :: !Natural
    , exactSolverNanos :: !Word64
    , exactCertificateWidths :: ![Int]
    , exactFallbackRejections :: !Natural
    }
    deriving (Eq, Show)

{- | Minimize the sum of retained weights in the full binary deletion domain.
The keys are stable edit IDs and the all-kept assignment must have been accepted
by this deterministic oracle. The optional node budget is cumulative across all
optimizer invocations. Limits and inconclusive verdicts return the accepted input
with an interrupted status.

The certificate provider is scoped to this domain and oracle context. It may
return evidence only when every matching completion rejects. It receives only
definitely rejected masks. Malformed certificates fall back to exact verdicts.
-}
searchExactFromAccepted ::
    Maybe Natural ->
    IntMap Natural ->
    (IntSet -> IO OracleOutcome) ->
    (IntSet -> Maybe RejectionCertificate) ->
    IO ExactSearchResult
searchExactFromAccepted limit weights = searchExactFromIncumbent limit weights (IntMap.keysSet weights)

{- | Improve an accepted incumbent in a fixed domain. The incumbent may be a
strict subset of the domain. All probes can still use the entire domain.
-}
searchExactFromIncumbent ::
    Maybe Natural ->
    IntMap Natural ->
    IntSet ->
    (IntSet -> IO OracleOutcome) ->
    (IntSet -> Maybe RejectionCertificate) ->
    IO ExactSearchResult
searchExactFromIncumbent limit weights incumbent oracle explain
    | incumbent `IntSet.isSubsetOf` domain = search [] initial
    | otherwise = ioError (userError "Exact search incumbent lies outside the edit domain")
    where
        domain = IntMap.keysSet weights
        incumbentCost = sum (IntMap.restrictKeys weights incumbent)
        initial = ExactSearchResult incumbent ExactOptimal 0 0 0 [] 0

        search exclusions stats = do
            start <- getMonotonicTimeNSec
            (!candidate, !nodes) <-
                evaluate $
                    runState
                        (runExceptT (cheapestImprovement limit weights exclusions incumbentCost))
                        (exactSolverNodes stats)
            end <- getMonotonicTimeNSec
            let counted = stats {exactSolverNodes = nodes, exactSolverNanos = exactSolverNanos stats + (end - start)}
            case candidate of
                Left () -> pure (finish ExactNodeBudgetReached incumbent counted)
                Right Nothing -> pure (finish ExactOptimal incumbent counted)
                Right (Just (_, kept)) -> do
                    outcome <- oracle kept
                    let tested = counted {exactProbes = exactProbes counted + 1}
                    case outcome of
                        OracleAccepted -> pure (finish ExactOptimal kept tested)
                        OracleInconclusive -> pure (finish ExactOracleInconclusive incumbent tested)
                        OracleRejected -> do
                            let (certificate, learned) = learn kept tested
                            search (certificate : exclusions) learned

        finish status kept stats =
            stats
                { exactStatus = status
                , exactKept = kept
                , exactCertificateWidths = reverse (exactCertificateWidths stats)
                }

        learn kept stats = case explain kept of
            Just certificate
                | validFor kept certificate ->
                    let width = IntSet.size (certificateKeep certificate) + IntSet.size (certificateDelete certificate)
                     in (certificate, stats {exactCertificateWidths = width : exactCertificateWidths stats})
            _ ->
                ( RejectionCertificate kept (domain `IntSet.difference` kept)
                , stats {exactFallbackRejections = exactFallbackRejections stats + 1}
                )

        validFor kept certificate =
            certificateDelete certificate `IntSet.isSubsetOf` domain
                && matchesCertificate certificate kept
                && not (matchesCertificate certificate incumbent)

{- | Search exact source-byte deletions after a successful preflight. Statement
IDs and extents come from a single parse of the accepted source snapshot.
-}
searchExactAcceptedStatements ::
    Maybe Natural ->
    OraclePool ->
    ByteString ->
    [Statement] ->
    (IntSet -> Maybe RejectionCertificate) ->
    IO (ByteString, ExactSearchResult)
searchExactAcceptedStatements limit pool sql statements explain = do
    when (IntMap.size extents /= length statements || any invalid weighted) $
        ioError (userError "Exact search requires unique statement IDs and positive source extents")
    result <- searchExactFromAccepted limit (fmap fromIntegral extents) probe explain
    pure (render (exactKept result), result)
    where
        weighted = statementDeletionExtents sql statements
        extents = IntMap.fromList [(unStatementId (stmtId stmt), bytes) | (stmt, bytes) <- weighted]
        invalid (stmt, bytes) = bytes <= 0 || spanStartByte (stmtSpan stmt) < 0
        render = cutRemovedStatementInts sql statements
        probe kept = do
            let candidate = render kept
            reportCandidateCount pool candidate (IntSet.size kept)
            poolOracle pool candidate

{- | Reuse the fixed-domain proof when the normal audit's reparse has exactly
the retained deletion boundaries. Every singleton deletion then lies in the
proven domain and strictly improves the byte cost.
-}
exactStatementAuditEvidence ::
    ByteString ->
    [Statement] ->
    ByteString ->
    [Statement] ->
    ExactSearchResult ->
    Maybe ReductionEvidence
exactStatementAuditEvidence base original sql reparsed result
    | exactStatus result == ExactOptimal
    , all (> 0) retainedLengths
    , scanl (+) preamble retainedLengths == map start reparsed ++ [BS.length sql]
    , sql == cutRemovedStatementInts base original (exactKept result) =
        Just (ReductionEvidence sql True)
    | otherwise = Nothing
    where
        start = spanStartByte . stmtSpan
        preamble = maybe (BS.length base) start (listToMaybe original)
        retainedLengths =
            [ bytes
            | (stmt, bytes) <- statementDeletionExtents base original
            , IntSet.member (unStatementId (stmtId stmt)) (exactKept result)
            ]

type SearchBudget = ExceptT () (State Natural)

{- | Minimize within the remaining assignments. With nonnegative weights, the
cheapest completion keeps only the forced units. If a certificate excludes
that completion, any feasible completion must keep one of its deleted pins.
Partition the remaining assignments by the first such pin they keep.
-}
cheapestImprovement ::
    Maybe Natural ->
    IntMap Natural ->
    [RejectionCertificate] ->
    Natural ->
    SearchBudget (Maybe (Natural, IntSet))
cheapestImprovement limit weights exclusions incumbentCost =
    visit incumbentCost IntSet.empty IntSet.empty 0
    where
        visit bound kept deleted cost = do
            nodes <- lift get
            when (maybe False (nodes >=) limit) (throwE ())
            lift (put $! nodes + 1)
            if cost >= bound
                then pure Nothing
                else case find (`matchesCertificate` kept) exclusions of
                    Nothing -> pure (Just (cost, kept))
                    Just violated ->
                        choices bound kept deleted cost Nothing (certificateDelete violated `IntSet.difference` deleted)

        choices bound kept deleted cost best remaining =
            case IntSet.minView remaining of
                Nothing -> pure best
                Just (sid, rest) -> do
                    let nextCost = cost + (weights IntMap.! sid)
                    branch <- visit bound (IntSet.insert sid kept) deleted nextCost
                    let (nextBound, nextBest) = case branch of
                            Nothing -> (bound, best)
                            Just (branchCost, _) -> (branchCost, branch)
                    choices nextBound kept (IntSet.insert sid deleted) cost nextBest rest
