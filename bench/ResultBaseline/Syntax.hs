-- | Syntax, distributed literal-batch, and deferred-literal baseline runners.
module ResultBaseline.Syntax (
    runDistributedLiteralBatchBaseline,
    runDeferLiteralVariants01Baseline,
    runDeferRecursiveBaseline,
) where

import Data.ByteString (ByteString)

import Occam.Reducer (
    LiteralDeferralMode (..),
    ReductionConfig (..),
 )
import ResultBaseline.Runner (runComparison, searchCensoredStatuses, serialArm)
import ResultBaseline.SyntaxFixtures

plainSyntax :: ReductionConfig -> ReductionConfig
plainSyntax config =
    config
        { reductionIntraStatement = True
        , reductionDistributedLiteralBatches = False
        , reductionDeferLiteralVariants = DeferLiteralsOff
        , reductionDeferRecursivePredicates = False
        , reductionAstBatching = False
        }

runDistributedLiteralBatchBaseline :: Int -> Maybe Int -> Maybe Int -> FilePath -> IO ()
runDistributedLiteralBatchBaseline pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        ( serialArm "distributed-off" plainSyntax True
        , serialArm
            "distributed-on"
            (\c -> (plainSyntax c) {reductionDistributedLiteralBatches = True})
            True
        )
        distributedBatchFixtures

runDeferLiteralVariants01Baseline ::
    (ByteString, ByteString, ByteString, ByteString, ByteString, ByteString) ->
    Int ->
    Maybe Int ->
    Maybe Int ->
    FilePath ->
    IO ()
runDeferLiteralVariants01Baseline corpus pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        ( serialArm "defer-literals-off" plainSyntax True
        , serialArm
            "defer-literals-zero-one"
            (\c -> (plainSyntax c) {reductionDeferLiteralVariants = DeferLiteralsZeroOne})
            True
        )
        (deferLiteralFixtures corpus)

runDeferRecursiveBaseline :: Int -> Maybe Int -> Maybe Int -> FilePath -> IO ()
runDeferRecursiveBaseline pairs wallLimit callLimit out =
    runComparison
        pairs
        out
        wallLimit
        callLimit
        (searchCensoredStatuses wallLimit callLimit)
        ( serialArm "defer-recursive-off" plainSyntax True
        , serialArm
            "defer-recursive-on"
            (\c -> (plainSyntax c) {reductionDeferRecursivePredicates = True})
            True
        )
        recursiveTerminatingFixtures
