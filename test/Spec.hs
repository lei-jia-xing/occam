module Main (main) where

import BatchReportChecks qualified
import BatchRunnerChecks qualified
import BenchmarkMetricsChecks qualified
import BuiltinMetadataChecks qualified
import CacheChecks qualified
import CliChecks qualified
import ColumnChecks qualified
import CrashEvidenceChecks qualified
import DependencyChecks qualified
import DialectAndControlChecks qualified
import DialectFuzz qualified
import EvaluationChecks qualified
import FrontendChecks qualified
import FrontendColumnsChecks qualified
import FrontendCorpusChecks qualified
import FrontendEditsChecks qualified
import FrontendFacadeChecks qualified
import FrontendPipelineChecks qualified
import FrontendSeedChecks qualified
import FrontendSemanticsChecks qualified
import Fuzz (generativeFuzzTests)
import FuzzerDriverChecks qualified
import MutationalFuzz (mutationalFuzzTests)
import NativeEngineChecks qualified
import OracleAndResetChecks qualified
import OracleChecks qualified
import ParserChecks qualified
import PoolChecks qualified
import PoolMetricsChecks qualified
import PropertyChecks qualified
import ReductionChecks qualified
import SemanticAlignmentChecks qualified
import SqliteOracleChecks qualified
import StaticAnalysisChecks qualified
import SyntaxAlignmentChecks qualified
import System.Environment (getArgs)
import System.Exit (die)
import Test.Tasty (TestTree, defaultMain, testGroup)
import TraceChecks qualified

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["--builtin-metadata", engine] -> BuiltinMetadataChecks.run engine
        _ -> do
            native <- either die pure (NativeEngineChecks.selectNative args)
            if native
                then NativeEngineChecks.run
                else defaultMain . tests . FrontendSeedChecks.tests =<< FrontendSeedChecks.loadCorpus

tests :: TestTree -> TestTree
tests frontendSeedTests =
    testGroup
        "Occam Test Suite"
        [ DialectAndControlChecks.hierarchicalReducerTests
        , frontendChecks frontendSeedTests
        , SemanticAlignmentChecks.tests
        , NativeEngineChecks.contractTests
        , BuiltinMetadataChecks.tests
        , CliChecks.tests
        , CacheChecks.tests
        , DialectAndControlChecks.dialectProfileTests
        , DialectAndControlChecks.statementControlTests
        , DependencyChecks.tests
        , EvaluationChecks.tests
        , OracleChecks.tests
        , PoolChecks.tests
        , PoolMetricsChecks.tests
        , TraceChecks.tests
        , ReductionChecks.tests
        , ColumnChecks.tests
        , StaticAnalysisChecks.tests
        , SqliteOracleChecks.tests
        , BenchmarkMetricsChecks.tests
        , BatchReportChecks.tests
        , BatchRunnerChecks.tests
        , FuzzerDriverChecks.tests
        , CrashEvidenceChecks.tests
        , OracleAndResetChecks.tests
        , PropertyChecks.tests
        , generativeFuzzTests
        , mutationalFuzzTests
        , DialectFuzz.tests
        ]

frontendChecks :: TestTree -> TestTree
frontendChecks frontendSeedTests =
    testGroup
        "Engine-free frontend"
        [ FrontendChecks.tests
        , FrontendColumnsChecks.tests
        , FrontendCorpusChecks.tests
        , FrontendEditsChecks.tests
        , FrontendFacadeChecks.tests
        , FrontendPipelineChecks.tests
        , FrontendSemanticsChecks.tests
        , ParserChecks.tests
        , frontendSeedTests
        , SyntaxAlignmentChecks.modelTests
        ]
