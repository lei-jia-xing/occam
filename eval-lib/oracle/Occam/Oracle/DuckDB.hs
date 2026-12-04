{-# LANGUAGE OverloadedStrings #-}

-- | In-process DuckDB result oracle: contract serialization, trace generation, and replay observers.
module Occam.Oracle.DuckDB (
    DuckDBContract (..),
    DuckDBError (..),
    generateDuckDBContract,
    generateDuckDBContractTimeout,
    generateDuckDBContractWithResultStatement,
    generateDuckDBContractWithTrace,
    generateDuckDBContractWithFootprintTrace,
    executeDuckDBCandidate,
    executeDuckDBCandidateTimeout,
    executeDuckDBCandidateDetailedTimeout,
    duckdbContractOracle,
    duckdbContractOracleTimeout,
    duckdbContractObservationTimeout,
    duckdbContractObservationWithTrace,
    prepareDuckDBContractObserver,
    prepareDuckDBContractObserverWithReplay,
    prepareDuckDBContractObserverWithEvidence,
    isDuckDBAvailable,
    defaultDuckDBCandidateTimeoutMicros,
) where

import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    Value (..),
    object,
    withObject,
    (.:),
    (.=),
 )
import Data.Bifunctor (second)
import Data.ByteString (ByteString)
import Data.Text (Text)
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Certificate (NativeFailure)
import Occam.Core (Oracle, ResultStatement (..), ResultTrace (..), traceResultStatement)
import Occam.Oracle (OracleObservation (..), observationOutcome)
import Occam.Oracle.DuckDB.Execution (
    ExecutionResult,
    ObserveResult,
    executeDuckDBResult,
    executeDuckDBResultWith,
    executeDuckDBResultWithFootprints,
 )
import Occam.Oracle.DuckDB.FFI (
    DuckDBError (..),
    isDuckDBAvailable,
    unsupportedResultTypes,
 )
import Occam.Oracle.DuckDB.Replay (prepareDuckDBReplayRunner)
import Occam.Oracle.DuckDB.Result (encodeExpectedRows, matchResult, observeRows)
import Occam.Oracle.Result (ResultSet (..))
import System.Exit (ExitCode (..))

-- | Serializable oracle contract capturing expected DuckDB result rows, columns, and types.
data DuckDBContract = DuckDBContract
    { contractExpectedRows :: ![[Value]]
    , contractExpectedColumns :: ![Text]
    , contractExpectedTypes :: ![Int]
    }
    deriving (Eq, Show)

instance FromJSON DuckDBContract where
    parseJSON = withObject "DuckDBContract" $ \o ->
        DuckDBContract
            <$> o .: "expected_rows"
            <*> o .: "expected_columns"
            <*> o .: "expected_types"

instance ToJSON DuckDBContract where
    toJSON :: DuckDBContract -> Value
    toJSON contract =
        object
            [ "expected_rows" .= contractExpectedRows contract
            , "expected_columns" .= contractExpectedColumns contract
            , "expected_types" .= contractExpectedTypes contract
            ]

-- | Default per-candidate timeout in microseconds (100ms) for in-memory DuckDB execution.
defaultDuckDBCandidateTimeoutMicros :: Int
defaultDuckDBCandidateTimeoutMicros = 100000

-- | Execute DuckDB SQL with an explicit timeout and return rows or a typed 'DuckDBError'.
executeDuckDBCandidateDetailedTimeout :: Int -> ByteString -> IO (Either DuckDBError [[Value]])
executeDuckDBCandidateDetailedTimeout micros sql =
    fmap (maybe [] (resultRows . fst)) <$> executeDuckDBResult micros sql

-- | Execute DuckDB SQL with an explicit timeout and render any failure as 'Text'.
executeDuckDBCandidateTimeout :: Int -> ByteString -> IO (Either Text [[Value]])
executeDuckDBCandidateTimeout micros sql = do
    res <- executeDuckDBCandidateDetailedTimeout micros sql
    pure $ case res of
        Left DuckDBTimeout -> Left "timeout"
        Left (DuckDBExecutionError err) -> Left err
        Left (DuckDBUnsupportedResultTypes types) -> Left (unsupportedResultTypes types)
        Left (DuckDBInfrastructureError err) -> Left ("infrastructure error: " <> err)
        Right rows -> Right rows

-- | Execute DuckDB SQL using 'defaultDuckDBCandidateTimeoutMicros'.
executeDuckDBCandidate :: ByteString -> IO (Either Text [[Value]])
executeDuckDBCandidate = executeDuckDBCandidateTimeout defaultDuckDBCandidateTimeoutMicros

-- | Generate a DuckDB contract using 'defaultDuckDBCandidateTimeoutMicros'.
generateDuckDBContract :: ByteString -> IO (Either Text DuckDBContract)
generateDuckDBContract = generateDuckDBContractTimeout defaultDuckDBCandidateTimeoutMicros

-- | Generate a DuckDB contract under an explicit microsecond timeout.
generateDuckDBContractTimeout :: Int -> ByteString -> IO (Either Text DuckDBContract)
generateDuckDBContractTimeout micros sql =
    fmap fst <$> generateDuckDBContractWithTrace micros sql

-- | Generate a DuckDB contract together with a 'ResultStatement' summary.
generateDuckDBContractWithResultStatement ::
    Int -> ByteString -> IO (Either Text (DuckDBContract, ResultStatement))
generateDuckDBContractWithResultStatement micros sql =
    fmap (second traceResultStatement) <$> generateDuckDBContractWithTrace micros sql

-- | Generate a DuckDB contract together with its full execution 'ResultTrace'.
generateDuckDBContractWithTrace ::
    Int -> ByteString -> IO (Either Text (DuckDBContract, ResultTrace))
generateDuckDBContractWithTrace = generateDuckDBContractWith executeDuckDBResult

generateDuckDBContractWithFootprintTrace ::
    Int -> ByteString -> IO (Either Text (DuckDBContract, ResultTrace))
generateDuckDBContractWithFootprintTrace micros sql = do
    started <- getMonotonicTimeNSec
    baseline <- generateDuckDBContractWithTrace micros sql
    case baseline of
        Left _ -> pure baseline
        Right (expected, trace) -> do
            now <- getMonotonicTimeNSec
            let remaining = micros - fromIntegral ((now - started) `div` 1000)
            if remaining <= 0
                then pure baseline
                else do
                    -- EXPLAIN can bind functions. Observe plans on a separate
                    -- connection and keep the uninstrumented run as the contract.
                    let execute = executeDuckDBResultWithFootprints (observeExpectedResult expected)
                    diagnostic <- generateDuckDBContractWith execute remaining sql
                    pure $ case diagnostic of
                        Right (result, observed)
                            | result == expected
                            , traceStatementCount observed == traceStatementCount trace
                            , traceResultIndices observed == traceResultIndices trace ->
                                Right
                                    ( expected
                                    , trace
                                        { traceEndByteOffsets = traceEndByteOffsets observed
                                        , traceRelationFootprints = traceRelationFootprints observed
                                        , traceDeterministic = traceDeterministic observed
                                        , tracePrefixMatchIndices = tracePrefixMatchIndices observed
                                        }
                                    )
                        _ -> baseline

generateDuckDBContractWith ::
    (Int -> ByteString -> IO (ExecutionResult ResultSet)) ->
    Int ->
    ByteString ->
    IO (Either Text (DuckDBContract, ResultTrace))
generateDuckDBContractWith execute micros sql = do
    res <- execute micros sql
    pure $ case res of
        Left DuckDBTimeout -> Left "timeout"
        Left (DuckDBExecutionError err) -> Left err
        Left (DuckDBUnsupportedResultTypes types) -> Left (unsupportedResultTypes types)
        Left (DuckDBInfrastructureError err) -> Left err
        Right Nothing -> Left "Input must produce a result set"
        Right (Just (result, trace)) ->
            Right
                ( DuckDBContract
                    { contractExpectedRows = resultRows result
                    , contractExpectedColumns = resultColumns result
                    , contractExpectedTypes = resultColumnTypes result
                    }
                , trace
                )

-- | Convert a 'DuckDBContract' into a primitive 'Oracle' with an explicit timeout.
duckdbContractOracleTimeout :: Int -> DuckDBContract -> Oracle
duckdbContractOracleTimeout micros contract candidate =
    observationOutcome <$> duckdbContractObservationTimeout micros contract candidate

-- | Convert a 'DuckDBContract' into a primitive 'Oracle' using 'defaultDuckDBCandidateTimeoutMicros'.
duckdbContractOracle :: DuckDBContract -> Oracle
duckdbContractOracle = duckdbContractOracleTimeout defaultDuckDBCandidateTimeoutMicros

-- | Observe a candidate against a 'DuckDBContract' under an explicit timeout.
duckdbContractObservationTimeout :: Int -> DuckDBContract -> ByteString -> IO OracleObservation
duckdbContractObservationTimeout micros contract candidate =
    fst <$> duckdbContractObservationWithTrace micros contract candidate

-- | Observe a candidate against a 'DuckDBContract' and optionally capture its full 'ResultTrace'.
duckdbContractObservationWithTrace ::
    Int -> DuckDBContract -> ByteString -> IO (OracleObservation, Maybe ResultTrace)
duckdbContractObservationWithTrace = prepareDuckDBContractObserver

{- | Encode the expected values once. Candidates compare directly against DuckDB
chunk vectors, including full strings, BLOBs, and exact floating-point bits.
-}
prepareDuckDBContractObserver ::
    Int -> DuckDBContract -> ByteString -> IO (OracleObservation, Maybe ResultTrace)
prepareDuckDBContractObserver micros contract =
    preparedObserver contract (`executeDuckDBResultWith` micros)

{- | The replay checkpoint owns an immutable, configured database. Every
candidate still gets its own connection, and only statically read-only
queries over the checkpoint's tables can use that database.
-}
prepareDuckDBContractObserverWithReplay ::
    Int ->
    DuckDBContract ->
    ByteString ->
    (ByteString -> IO ()) ->
    IO (ByteString -> IO (OracleObservation, Maybe ResultTrace))
prepareDuckDBContractObserverWithReplay micros contract baseline reportFailure =
    prepareDuckDBContractObserverWithEvidence micros contract baseline (\bytes _ -> reportFailure bytes)

-- | Replay observer retaining deterministic failure ordinals and symbols.
prepareDuckDBContractObserverWithEvidence ::
    Int ->
    DuckDBContract ->
    ByteString ->
    (ByteString -> NativeFailure -> IO ()) ->
    IO (ByteString -> IO (OracleObservation, Maybe ResultTrace))
prepareDuckDBContractObserverWithEvidence micros contract baseline reportFailure = do
    run <- prepareDuckDBReplayRunner micros baseline reportFailure
    pure (preparedObserver contract run)

preparedObserver ::
    DuckDBContract ->
    (ObserveResult Bool -> ByteString -> IO (ExecutionResult Bool)) ->
    ByteString ->
    IO (OracleObservation, Maybe ResultTrace)
preparedObserver contract run = observe
    where
        readMatch = observeExpectedResult contract
        types = contractExpectedTypes contract
        observe candidate = do
            res <- run readMatch candidate
            pure $ case res of
                Left DuckDBTimeout -> (OracleTimedOut, Nothing)
                Left (DuckDBExecutionError _) -> (OracleFinished (ExitFailure 1), Nothing)
                Left (DuckDBUnsupportedResultTypes actualTypes)
                    | actualTypes /= types -> (OracleFinished (ExitFailure 1), Nothing)
                    | otherwise -> (OracleIOFailed (unsupportedResultTypes actualTypes), Nothing)
                Left (DuckDBInfrastructureError err) -> (OracleIOFailed err, Nothing)
                Right (Just (True, trace)) -> (OracleFinished ExitSuccess, Just trace)
                Right _ -> (OracleFinished (ExitFailure 1), Nothing)

observeExpectedResult :: DuckDBContract -> ObserveResult Bool
observeExpectedResult contract = case encodeExpectedRows expected of
    Just bytes -> matchResult (map fromIntegral types) columns bytes
    Nothing -> \api ptr -> fmap (== expected) <$> observeRows api ptr
    where
        expected = ResultSet columns types (contractExpectedRows contract)
        columns = contractExpectedColumns contract
        types = contractExpectedTypes contract
