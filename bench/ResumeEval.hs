{-# LANGUAGE OverloadedRecordDot #-}

-- | Compare fresh and resumed fixed-domain searches over deterministic oracles.
module ResumeEval (runResumeEval) where

import Control.Exception (try)
import Control.Monad (forM, unless, when)
import Data.Aeson (eitherDecodeFileStrict', encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Occam.AtomicFile (writeAtomicLazyBytes)
import Occam.Core (Oracle, OracleOutcome (..))
import Occam.Logger (nullLogger)
import Occam.Oracle (OracleObservation (..))
import Occam.Oracle.Sqlite (generateSqliteContract, sqliteContractOracle)
import Occam.Parser (SQLDialect (SQLite))
import Occam.Pool (
    ExecutionBudgetReached (..),
    PoolConfig (..),
    observationDetails,
    poolAttempts,
    withOraclePool,
 )
import Occam.Reducer (ReductionResult (..), StageEvent (..))
import Occam.Reducer.Exact (reduceExactStatementDomain)
import System.Exit (ExitCode (..), die)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

type Verdicts = Map ByteString Bool

data Fixture = Fixture
    { oracleAndResetId :: !Text
    , input :: !ByteString
    , oracle :: !Oracle
    , interruptAfter :: !Int
    }

data SearchRun = SearchRun
    { checkpoint :: !ByteString
    , provenLowerBound :: !Int
    , optimal :: !Bool
    , searchCalls :: !Int
    , verdicts :: !Verdicts
    }

runResumeEval :: FilePath -> IO ()
runResumeEval output = withSystemTempDirectory "occam-resume-eval" \dir -> do
    contract <- generateSqliteContract nativeSQL >>= either (die . T.unpack) pure
    let irreducible bytes = pure (if bytes == booleanSQL then OracleAccepted else OracleRejected)
        cases =
            [ Fixture "require-original-bytes/reset-none" booleanSQL irreducible 25
            , Fixture "sqlite-aggregate/reset-in-memory" nativeSQL (sqliteContractOracle contract) 8
            ]
    rows <- forM cases \fixture -> do
        let path = dir </> "verdicts.json"
        prefix <- runSearch fixture (Just fixture.interruptAfter) Map.empty
        writeAtomicLazyBytes
            path
            ( encode
                (1 :: Int, fixture.oracleAndResetId, BS.unpack fixture.input, map pack (Map.toList prefix.verdicts))
            )
        saved <- eitherDecodeFileStrict' path >>= either die pure
        seed <- case saved of
            (1 :: Int, scope, original, entries)
                | scope == fixture.oracleAndResetId
                , BS.pack original == fixture.input ->
                    pure (Map.fromList (map unpack entries))
            _ -> die "Verdict snapshot belongs to a different oracle or input"
        unless (seed == prefix.verdicts) (die "Verdict snapshot changed during serialization")
        resumed <- runSearch fixture Nothing seed
        fresh <- runSearch fixture Nothing Map.empty
        let size = BS.length . checkpoint
        unless
            ( not prefix.optimal
                && prefix.searchCalls == fixture.interruptAfter
                && resumed.optimal
                && fresh.optimal
                && resumed.checkpoint == fresh.checkpoint
                && resumed.provenLowerBound == fresh.provenLowerBound
                && fresh.provenLowerBound == size fresh
                && prefix.provenLowerBound <= size fresh
                && size fresh <= size prefix
                && prefix.searchCalls + resumed.searchCalls == fresh.searchCalls
            )
            (die ("Resume comparison failed for " ++ T.unpack fixture.oracleAndResetId))
        ledgerBytes <- BS.length <$> BS.readFile path
        pure $
            object
                [ "scope" .= fixture.oracleAndResetId
                , "settled_entries" .= Map.size seed
                , "snapshot_bytes" .= ledgerBytes
                , "interrupted" .= summary prefix
                , "resumed" .= summary resumed
                , "uninterrupted" .= summary fresh
                ]
    writeAtomicLazyBytes output (encode rows)
    where
        pack (sql, accepted) = (BS.unpack sql, accepted)
        unpack (bytes, accepted) = (BS.pack bytes, accepted)
        summary run =
            object
                [ "search_calls" .= run.searchCalls
                , "calls_with_preflight_and_validation" .= (run.searchCalls + 3)
                , "validated_bytes" .= BS.length run.checkpoint
                , "lower_bound_bytes" .= run.provenLowerBound
                , "optimal" .= run.optimal
                ]
        booleanSQL =
            encodeUtf8
                "-- é\r\nSELECT 11;\nSELECT 22;\nSELECT 33;\nSELECT 44;\nSELECT 55;\nSELECT 66;\nSELECT 77;\nSELECT 88;\n"
        nativeSQL =
            "CREATE TABLE t(v INT);\nINSERT INTO t VALUES (1);\nINSERT INTO t VALUES (2);\n"
                <> "SELECT sum(v) AS total FROM t;\nCREATE TABLE unused(v INT);\n"

runSearch :: Fixture -> Maybe Int -> Verdicts -> IO SearchRun
runSearch fixture limit seed = do
    validate fixture.input
    best <- newIORef fixture.input
    lower <- newIORef 0
    saved <- newIORef Map.empty
    let config =
            PoolConfig
                { poolJobs = 1
                , poolCacheEnabled = True
                , poolPermits = limit
                , poolPrecomputed = Map.map verdictObservation seed
                , poolMetrics = Nothing
                , poolExecute = fmap (observationDetails . observation) . fixture.oracle
                , poolBill = const (pure ())
                , poolRetire = \_ sql outcome hit -> do
                    case outcome of
                        OracleAccepted -> modifyIORef' best (\prior -> if BS.length sql < BS.length prior then sql else prior)
                        _ -> pure ()
                    unless (hit || outcome == OracleInconclusive) $
                        modifyIORef' saved (Map.insert sql (outcome == OracleAccepted))
                , poolReportCount = Nothing
                }
        report (StatementDeletionLowerBound bound) = writeIORef lower bound
        report _ = pure ()
    withOraclePool config \pool -> do
        result <-
            try
                ( reduceExactStatementDomain
                    Nothing
                    Nothing
                    (const (pure Nothing))
                    report
                    SQLite
                    nullLogger
                    pool
                    fixture.input
                )
        (out, optimal) <- case result of
            Left (ExecutionBudgetReached ()) -> (,False) <$> readIORef best
            Right (ReductionResult sql evidence) -> pure (sql, isJust evidence)
        validate out
        validate out
        SearchRun out <$> readIORef lower <*> pure optimal <*> poolAttempts pool <*> readIORef saved
    where
        -- Search starts from the complete original domain with a fresh preflight.
        validate bytes = do
            outcome <- fixture.oracle bytes
            when (outcome /= OracleAccepted) (die "Resume benchmark candidate failed fresh validation")
        verdictObservation True = OracleFinished ExitSuccess
        verdictObservation False = OracleFinished (ExitFailure 1)
        observation OracleAccepted = verdictObservation True
        observation OracleRejected = verdictObservation False
        observation OracleInconclusive = OracleTimedOut
