-- | Unified in-process result-oracle facade dispatching SQLite and DuckDB contract evaluators.
module Occam.Oracle.Inline (
    newResultTraceTracker,
    prepareResultOracleWithTrace,
    prepareResultOracleWithTraceAndFailures,
    prepareResultOracleWithValidation,
) where

import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.Functor ((<&>))
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Certificate (FailingPrefixCache, recordNativeFailingPrefix)
import Occam.Core (ResultTrace)
import Occam.Evaluation (EvaluationObserver)
import Occam.Oracle (OracleObservation (OracleFinished), OracleObservationDetails (..))
import Occam.Oracle.DuckDB (
    generateDuckDBContractWithFootprintTrace,
    generateDuckDBContractWithTrace,
    prepareDuckDBContractObserver,
    prepareDuckDBContractObserverWithEvidence,
 )
import Occam.Oracle.Sqlite (
    generateSqliteContractWithFootprintTrace,
    generateSqliteContractWithTrace,
    prepareFreshSqliteContractObserver,
    prepareSqliteContractObserverWithEvidence,
 )
import Occam.Parser (SQLDialect (..))
import System.Exit (ExitCode (ExitSuccess))

-- | Allocate a size-indexed tracker storing full 'ResultTrace' evidence for current candidates.
newResultTraceTracker ::
    Bool ->
    IO (BS.ByteString -> ResultTrace -> IO (), BS.ByteString -> IO (Maybe ResultTrace))
newResultTraceTracker False = pure (\_ _ -> pure (), const (pure Nothing))
newResultTraceTracker True = do
    tracesRef <- newIORef Map.empty
    let rememberTrace sql trace =
            atomicModifyIORef' tracesRef (\traces -> (Map.insert (BS.length sql, sql) trace traces, ()))
        -- Keep the current SQL trace across stages within the same iteration while
        -- pruning strictly larger superseded candidates. Length comes first
        -- in the key so a single tree boundary separates the two groups.
        lookupTrace sql =
            let size = BS.length sql
             in atomicModifyIORef' tracesRef $ \traces ->
                    ( Map.takeWhileAntitone ((<= size) . fst) traces
                    , Map.lookup (size, sql) traces
                    )
    pure (rememberTrace, lookupTrace)

-- | Prepare an in-process result oracle emitting full 'ResultTrace' evidence on every evaluation.
prepareResultOracleWithTrace ::
    (BS.ByteString -> ResultTrace -> IO ()) ->
    SQLDialect ->
    Int ->
    BS.ByteString ->
    IO (Either Text (OracleObservationDetails, EvaluationObserver))
prepareResultOracleWithTrace = prepareResultOracleWithTraceAndFailures True Nothing

-- | Variant of 'prepareResultOracleWithTrace' allowing trace opt-out and failing-prefix tracking.
prepareResultOracleWithTraceAndFailures ::
    Bool ->
    Maybe FailingPrefixCache ->
    (BS.ByteString -> ResultTrace -> IO ()) ->
    SQLDialect ->
    Int ->
    BS.ByteString ->
    IO (Either Text (OracleObservationDetails, EvaluationObserver))
prepareResultOracleWithTraceAndFailures needTrace mFailCache rememberTrace dialect micros sql =
    fmap (\(details, observe, _) -> (details, observe))
        <$> prepareResultOracleWithValidation needTrace mFailCache rememberTrace dialect micros sql

-- | Prepare both the search-time observer and a clean validation-time observer along with initial details.
prepareResultOracleWithValidation ::
    Bool ->
    Maybe FailingPrefixCache ->
    (BS.ByteString -> ResultTrace -> IO ()) ->
    SQLDialect ->
    Int ->
    BS.ByteString ->
    IO (Either Text (OracleObservationDetails, EvaluationObserver, EvaluationObserver))
prepareResultOracleWithValidation needTrace mFailCache rememberTrace dialect micros sql = do
    start <- getMonotonicTimeNSec
    let onFail = maybe (\_ _ -> pure ()) recordNativeFailingPrefix mFailCache
    prepared <- case dialect of
        SQLite -> do
            let generate = if needTrace then generateSqliteContractWithFootprintTrace else generateSqliteContractWithTrace
            result <- generate micros sql
            pure $
                result <&> \(contract, trace) ->
                    ( prepareSqliteContractObserverWithEvidence needTrace micros contract onFail
                    , fmap (,Nothing) . prepareFreshSqliteContractObserver micros contract
                    , trace
                    )
        DuckDB -> do
            let generate = if needTrace then generateDuckDBContractWithFootprintTrace else generateDuckDBContractWithTrace
            result <- generate micros sql
            traverse
                ( \(contract, trace) -> do
                    observe <- prepareDuckDBContractObserverWithEvidence micros contract sql onFail
                    pure (observe, prepareDuckDBContractObserver micros contract, trace)
                )
                result
        _ -> pure (Left "Result oracle requires SQLite or DuckDB")
    end <- getMonotonicTimeNSec
    case prepared of
        Left err -> pure (Left err)
        Right (observe, validate, trace) -> do
            rememberTrace sql trace
            let details =
                    OracleObservationDetails
                        (OracleFinished ExitSuccess)
                        (elapsed start end)
                        0
                        (Just (elapsed start end))
            pure (Right (details, timeObservation needTrace observe, timeObservation False validate))
    where
        elapsed start end = fromIntegral ((end - start) `div` 1000)
        timeObservation track observe started candidate = do
            start <- getMonotonicTimeNSec
            _ <- started
            (observation, trace) <- observe candidate
            when track (mapM_ (rememberTrace candidate) trace)
            end <- getMonotonicTimeNSec
            pure (OracleObservationDetails observation (elapsed start end) 0 (Just (elapsed start end)))
