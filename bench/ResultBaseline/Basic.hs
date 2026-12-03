-- | Baseline runners for result selection, syntax policy, and worker count.
module ResultBaseline.Basic (
    runResultBaseline,
    runSearchBaseline,
    runAstBatchingBaseline,
    runColumnModeBaseline,
    runWorkerBaseline,
) where

import Occam.Parser (SQLDialect (..))
import Occam.Reducer (ColumnMode (..), ReductionConfig (..))
import ResultBaseline.Fixtures (Fixture (..), columnModeCohort, fixtures, searchFixtures)
import ResultBaseline.Runner (Arm (..), runComparison, searchCensoredStatuses, serialArm)

runResultBaseline :: Int -> FilePath -> IO ()
runResultBaseline pairs out =
    runComparison
        pairs
        out
        (Just 60000000)
        (Just 256)
        []
        (serialArm "last-statement" id False, serialArm "observed-result" id True)
        fixtures

runSearchBaseline :: Int -> Maybe Int -> Maybe Int -> FilePath -> IO ()
runSearchBaseline pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        ( serialArm "statement-only" id True
        , serialArm "intra-statement" (\config -> config {reductionIntraStatement = True}) True
        )
        (searchFixtures ++ fixtures)

runAstBatchingBaseline :: Int -> Maybe Int -> Maybe Int -> FilePath -> IO ()
runAstBatchingBaseline pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        ( serialArm
            "ast-singles"
            (\config -> config {reductionIntraStatement = True, reductionAstBatching = False})
            True
        , serialArm
            "ast-batches"
            (\config -> config {reductionIntraStatement = True, reductionAstBatching = True})
            True
        )
        (searchFixtures ++ fixtures)

runColumnModeBaseline :: Int -> Maybe Int -> Maybe Int -> FilePath -> IO ()
runColumnModeBaseline pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        (columnArm "column-off" ColumnOff, columnArm "column-atomic" ColumnAtomic)
        columnModeCohort
    where
        columnArm name mode =
            serialArm
                name
                (\config -> config {reductionIntraStatement = True, reductionColumnMode = mode})
                True

optimizedSyntax :: ReductionConfig -> ReductionConfig
optimizedSyntax config =
    config
        { reductionIntraStatement = True
        }

runWorkerBaseline :: Int -> Maybe Int -> Maybe Int -> FilePath -> IO ()
runWorkerBaseline pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        ( serialArm "one-oracle-worker" optimizedSyntax True
        , Arm "four-oracle-workers" optimizedSyntax True 4
        )
        (searchFixtures ++ filter ((== SQLite) . fixtureDialect) fixtures)
