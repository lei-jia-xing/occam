-- | Existing corpus and differential checks for the strict multi-engine suite.
module SyntaxAlignmentChecks (tests, modelTests) where

import ExtraEngineOracles (ExtraOracles)
import SyntaxAlignmentChecks.Corpus (realFuzzCorpusAlignment, regressionCorpusAlignment)
import SyntaxAlignmentChecks.Differential (differentialFuzzTests, grammarRegressionTests)
import Test.Tasty (TestTree, testGroup)

tests :: ExtraOracles -> TestTree
tests oracles =
    testGroup
        "Additional multi-engine syntax alignment"
        [ realFuzzCorpusAlignment True oracles
        , regressionCorpusAlignment True oracles
        , grammarRegressionTests (Just oracles)
        , differentialFuzzTests True oracles
        ]

modelTests :: TestTree
modelTests = grammarRegressionTests Nothing
