module ResultBaseline (
    runResultBaseline,
    runSearchBaseline,
    runAstBatchingBaseline,
    runColumnModeBaseline,
    runStatementYieldBaseline,
    runStatementOrderBaseline,
    runStatementBisectBaseline,
    runStatementWeightBaseline,
    runStatementRankedBaseline,
    runStatementRankedGraphFreeBaseline,
    runStatementBoundedPrefClosureBaseline,
    runGroupProposalsBaseline,
    runGroupProposalsNoLocBaseline,
    runEarlyRejectBaseline,
    runWorkerBaseline,
    runDistributedLiteralBatchBaseline,
    runDeferLiteralVariants01Baseline,
    runDeferRecursiveBaseline,
) where

import ResultBaseline.Basic (
    runAstBatchingBaseline,
    runColumnModeBaseline,
    runResultBaseline,
    runSearchBaseline,
    runWorkerBaseline,
 )
import ResultBaseline.Statement (
    runEarlyRejectBaseline,
    runGroupProposalsBaseline,
    runGroupProposalsNoLocBaseline,
    runStatementBisectBaseline,
    runStatementBoundedPrefClosureBaseline,
    runStatementOrderBaseline,
    runStatementRankedBaseline,
    runStatementRankedGraphFreeBaseline,
    runStatementWeightBaseline,
    runStatementYieldBaseline,
 )
import ResultBaseline.Syntax (
    runDeferLiteralVariants01Baseline,
    runDeferRecursiveBaseline,
    runDistributedLiteralBatchBaseline,
 )
