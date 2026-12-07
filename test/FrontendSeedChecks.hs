-- | Six-dialect frontend conformance and seed-derived mutation checks.
module FrontendSeedChecks (tests, loadCorpus, engineTests) where

import ExtraEngineOracles (ExtraOracles (..))
import FrontendSeedChecks.Corpus (
    chCrossRejectTest,
    chInvalidTest,
    chPositiveTest,
    duckdbCrossRejectTest,
    duckdbInvalidTest,
    duckdbTest,
    invalidTest,
    mysqlFamilyCrossRejectTest,
    mysqlFamilyInvalidTest,
    mysqlFamilyPositiveTest,
    pgCrossRejectTest,
    pgInvalidTest,
    pgPositiveTest,
    positiveTest,
    sqliteCrossRejectTest,
    sqliteInvalidTest,
    sqliteTest,
 )
import FrontendSeedChecks.Mutation (
    focusedWalkerTests,
    propLexicalCorruption,
    propMiddleCorruption,
    propTailTruncation,
 )
import FrontendSeedLoader (SeedCase (..), activeDelimiterAfter, loadSeedCorpus, seedCorpusPath)
import Occam.Parser (SQLDialect (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

loadCorpus :: IO [SeedCase]
loadCorpus = loadSeedCorpus >>= either (ioError . userError . ("seed corpus: " <>)) pure

tests :: [SeedCase] -> TestTree
tests corpus =
    testGroup
        "Pure-Haskell Frontend seed conformance"
        [ testGroup "positive six-dialect matrix" (map positiveTest positive)
        , testGroup "invalid reject matrix" (map invalidTest invalid)
        , testGroup
            "seed-derived QuickCheck mutation"
            [ testProperty "tail truncation keeps the independently closed prefix" (propTailTruncation multiUnit)
            , testProperty "boundary-preserving corruption keeps the intact suffix" (propMiddleCorruption middle)
            , testProperty
                "quoted/bracket/comment/paren corruption attaches lex errors locally"
                (propLexicalCorruption multiUnit)
            ]
        , focusedWalkerTests
        ]
    where
        positive = filter (not . isInvalidCase) corpus
        invalid = filter isInvalidCase corpus
        multiUnit = filter ((>= 2) . length . seedCaseUnits) positive
        middle = filter (all (== ";") . activeDelimiterAfter) multiUnit

engineTests :: [SeedCase] -> ExtraOracles -> SQLDialect -> Maybe TestTree
engineTests corpus oracles dialect = case dialect of
    PostgreSQL -> Just (alignment pgPositiveTest pgInvalidTest pgCrossRejectTest)
    SQLite -> Just (alignment sqliteTest sqliteInvalidTest sqliteCrossRejectTest)
    DuckDB -> Just (alignment duckdbTest duckdbInvalidTest duckdbCrossRejectTest)
    ClickHouse
        | oracleClickHouse oracles -> Just (alignment chPositiveTest chInvalidTest chCrossRejectTest)
        | otherwise -> Nothing
    MySQL -> mysqlFamily "MySQL" <$> oracleMySQL oracles
    MariaDB -> mysqlFamily "MariaDB" <$> oracleMariaDB oracles
    where
        alignment accept reject crossReject =
            testGroup
                "seed alignment"
                [ testGroup "positive seeds" (map accept positive)
                , testGroup "invalid seeds" (map reject invalid)
                , testGroup "cross-dialect seeds" (map crossReject cross)
                ]
        mysqlFamily label server =
            alignment
                (mysqlFamilyPositiveTest label server)
                (mysqlFamilyInvalidTest label server)
                (mysqlFamilyCrossRejectTest label server)
        targeted = elem dialect . seedCaseDialects
        positive = filter (\c -> targeted c && not (isInvalidCase c)) corpus
        invalid = filter (\c -> targeted c && isInvalidCase c) corpus
        cross = filter (\c -> not (targeted c) && not (isInvalidCase c)) corpus

isInvalidCase :: SeedCase -> Bool
isInvalidCase seedCase = seedCaseFile seedCase == seedCorpusPath "invalid.sql"
