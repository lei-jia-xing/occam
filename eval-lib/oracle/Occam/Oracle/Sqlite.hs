{-# LANGUAGE OverloadedStrings #-}

-- | In-process SQLite result oracle: contract serialization, trace construction, and fast matching.
module Occam.Oracle.Sqlite (
    SqliteContract (..),
    SqliteError (..),
    generateSqliteContract,
    generateSqliteContractTimeout,
    generateSqliteContractWithResultStatement,
    generateSqliteContractWithTrace,
    generateSqliteContractWithFootprintTrace,
    executeSqliteCandidate,
    executeSqliteCandidateTimeout,
    executeSqliteCandidateDetailedTimeout,
    sqliteContractOracle,
    sqliteContractOracleTimeout,
    sqliteContractObservation,
    sqliteContractObservationTimeout,
    prepareSqliteContractObserver,
    prepareSqliteContractObserverWithTrace,
    prepareSqliteContractObserverWithEvidence,
    prepareFreshSqliteContractObserver,
    splitStatements,
) where

import Control.Monad (when)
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
import Data.Foldable (for_)
import Data.Text (Text)
import Occam.Certificate (NativeFailure)
import Occam.Core (Oracle, ResultStatement (..), ResultTrace (..), traceResultStatement)
import Occam.Oracle (OracleObservation (..), observationOutcome)
import Occam.Oracle.Result (ResultSet (..))
import Occam.Oracle.Sqlite.FFI (
    getSqliteAPI,
    splitStatements,
    withPooledSqliteConn,
    withSqliteDeadline,
 )
import Occam.Oracle.Sqlite.Match (
    buildSqliteCheckpoints,
    prepareSqliteResultObserver,
 )
import Occam.Oracle.Sqlite.Result (
    SqliteError (..),
    SqliteRun (..),
    buildSqliteTrace,
    encodeSqliteExpected,
    executeSqliteFootprintRunWithin,
    executeSqliteRun,
    executeSqliteRunWithin,
 )

-- | Serializable oracle contract capturing expected SQLite result rows and columns.
data SqliteContract = SqliteContract
    { contractExpectedRows :: ![[Value]]
    , contractExpectedColumns :: ![Text]
    }
    deriving (Eq, Show)

instance FromJSON SqliteContract where
    parseJSON = withObject "SqliteContract" $ \o ->
        SqliteContract
            <$> o .: "expected_rows"
            <*> o .: "expected_columns"

instance ToJSON SqliteContract where
    toJSON :: SqliteContract -> Value
    toJSON contract =
        object
            [ "expected_rows" .= contractExpectedRows contract
            , "expected_columns" .= contractExpectedColumns contract
            ]

-- | Default per-candidate execution timeout (100ms for in-memory SQLite).
defaultCandidateTimeoutMicros :: Int
defaultCandidateTimeoutMicros = 100000

-- | Execute candidate SQL against an in-memory SQLite database with timeout.
executeSqliteCandidateDetailedTimeout :: Int -> ByteString -> IO (Either SqliteError [[Value]])
executeSqliteCandidateDetailedTimeout micros sql =
    fmap (maybe [] (resultRows . srLastResult)) <$> executeSqliteRun micros sql

-- | Execute SQLite SQL with an explicit timeout and return the final result rows or an error message.
executeSqliteCandidateTimeout :: Int -> ByteString -> IO (Either Text [[Value]])
executeSqliteCandidateTimeout micros sql = do
    res <- executeSqliteCandidateDetailedTimeout micros sql
    pure $ case res of
        Left SqliteTimeout -> Left "timeout"
        Left (SqliteExecutionError err) -> Left err
        Left (SqliteInfrastructureError err) -> Left ("infrastructure error: " <> err)
        Right rows -> Right rows

-- | Execute SQLite SQL using 'defaultCandidateTimeoutMicros'.
executeSqliteCandidate :: ByteString -> IO (Either Text [[Value]])
executeSqliteCandidate = executeSqliteCandidateTimeout defaultCandidateTimeoutMicros

-- | Generate a contract by executing an authoritative SQL script.
generateSqliteContract :: ByteString -> IO (Either Text SqliteContract)
generateSqliteContract = generateSqliteContractTimeout defaultCandidateTimeoutMicros

-- | Generate a SQLite contract under an explicit microsecond timeout.
generateSqliteContractTimeout :: Int -> ByteString -> IO (Either Text SqliteContract)
generateSqliteContractTimeout micros sql =
    fmap fst <$> generateSqliteContractWithTrace micros sql

-- | Generate a SQLite contract together with a 'ResultStatement' summary.
generateSqliteContractWithResultStatement ::
    Int -> ByteString -> IO (Either Text (SqliteContract, ResultStatement))
generateSqliteContractWithResultStatement micros sql =
    fmap (second traceResultStatement) <$> generateSqliteContractWithTrace micros sql

-- | Generate a SQLite contract together with a full execution 'ResultTrace' and checkpoints.
generateSqliteContractWithTrace ::
    Int -> ByteString -> IO (Either Text (SqliteContract, ResultTrace))
generateSqliteContractWithTrace = generateContractWithRun (executeSqliteRunWithin False)

generateSqliteContractWithFootprintTrace ::
    Int -> ByteString -> IO (Either Text (SqliteContract, ResultTrace))
generateSqliteContractWithFootprintTrace = generateContractWithRun executeSqliteFootprintRunWithin

generateContractWithRun ::
    (IO Int -> ByteString -> IO (Either SqliteError (Maybe SqliteRun))) ->
    Int ->
    ByteString ->
    IO (Either Text (SqliteContract, ResultTrace))
generateContractWithRun runWithin micros sql =
    getSqliteAPI >>= \case
        Left err -> pure (Left err)
        Right _ ->
            withSqliteDeadline micros (Left "timeout") $ \remaining -> do
                res <- runWithin remaining sql
                case res of
                    Left SqliteTimeout -> pure (Left "timeout")
                    Left (SqliteExecutionError err) -> pure (Left err)
                    Left (SqliteInfrastructureError err) -> pure (Left err)
                    Right Nothing -> pure (Left "Input must produce a result set")
                    Right (Just run) -> do
                        let result = srLastResult run
                        trace <- buildSqliteTrace sql result run
                        when (traceDeterministic trace && traceStatementCount trace >= 8) $
                            for_ (encodeSqliteExpected result) \expBytes ->
                                withPooledSqliteConn $ \conn -> do
                                    ok <- buildSqliteCheckpoints remaining expBytes sql (traceStatementCount trace) conn
                                    pure (ok, ())
                        pure $
                            Right
                                ( SqliteContract
                                    { contractExpectedRows = resultRows result
                                    , contractExpectedColumns = resultColumns result
                                    }
                                , trace
                                )

{- | Prepare a reusable fast SQLite contract observer that pre-encodes expected
results once into binary form for zero-allocation C-side matching and
optionally reports deterministic semicolon-terminated failing prefixes.
-}
prepareSqliteContractObserver ::
    Int ->
    SqliteContract ->
    (ByteString -> IO ()) ->
    (ByteString -> IO (OracleObservation, Maybe ResultTrace))
prepareSqliteContractObserver = prepareSqliteContractObserverWithTrace True

-- | Prepare an observer yielding 'OracleObservation' and optionally a 'ResultTrace', defaulting to tracing enabled.
prepareSqliteContractObserverWithTrace ::
    Bool ->
    Int ->
    SqliteContract ->
    (ByteString -> IO ()) ->
    (ByteString -> IO (OracleObservation, Maybe ResultTrace))
prepareSqliteContractObserverWithTrace needTrace micros contract record =
    prepareSqliteContractObserverWithEvidence needTrace micros contract (\bytes _ -> record bytes)

-- | Include deterministic failure ordinals and missing-symbol diagnostics.
prepareSqliteContractObserverWithEvidence ::
    Bool ->
    Int ->
    SqliteContract ->
    (ByteString -> NativeFailure -> IO ()) ->
    ByteString ->
    IO (OracleObservation, Maybe ResultTrace)
prepareSqliteContractObserverWithEvidence = prepareSqliteObserver False

-- | Prepare a stateless observer creating a fresh database per invocation (used for validation).
prepareFreshSqliteContractObserver :: Int -> SqliteContract -> ByteString -> IO OracleObservation
prepareFreshSqliteContractObserver micros contract =
    fmap fst . prepareSqliteObserver True False micros contract (\_ _ -> pure ())

prepareSqliteObserver ::
    Bool ->
    Bool ->
    Int ->
    SqliteContract ->
    (ByteString -> NativeFailure -> IO ()) ->
    ByteString ->
    IO (OracleObservation, Maybe ResultTrace)
prepareSqliteObserver fresh needTrace micros contract =
    prepareSqliteResultObserver fresh needTrace micros expected
    where
        expected = ResultSet (contractExpectedColumns contract) [] (contractExpectedRows contract)

-- | Convert a 'SqliteContract' into a primitive 'Oracle' under an explicit timeout.
sqliteContractOracleTimeout :: Int -> SqliteContract -> Oracle
sqliteContractOracleTimeout micros contract candidate =
    observationOutcome <$> sqliteContractObservationTimeout micros contract candidate

-- | Convert a 'SqliteContract' into a primitive 'Oracle' using 'defaultCandidateTimeoutMicros'.
sqliteContractOracle :: SqliteContract -> Oracle
sqliteContractOracle = sqliteContractOracleTimeout defaultCandidateTimeoutMicros

-- | Observe a candidate against a 'SqliteContract' using 'defaultCandidateTimeoutMicros'.
sqliteContractObservation :: SqliteContract -> ByteString -> IO OracleObservation
sqliteContractObservation = sqliteContractObservationTimeout defaultCandidateTimeoutMicros

-- | Observe a candidate against a 'SqliteContract' under an explicit timeout.
sqliteContractObservationTimeout :: Int -> SqliteContract -> ByteString -> IO OracleObservation
sqliteContractObservationTimeout micros contract candidate =
    fst <$> prepareSqliteContractObserverWithTrace False micros contract (const (pure ())) candidate
