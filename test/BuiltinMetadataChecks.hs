-- | Opt-in, human-reviewed drift report. Metadata never changes runtime semantics.
module BuiltinMetadataChecks (run, tests) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Char (isAsciiUpper, toLower)
import Data.List (intercalate)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding qualified as TE
import Occam.Parser (SQLDialect (..))
import Occam.Parser.Builtins (
    BuiltinCatalog (..),
    BuiltinSemanticClass (..),
    dialectBuiltinCatalog,
    lookupBuiltinClass,
 )
import System.Exit (die)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

data Kind
    = Scalar
    | OrdinaryAggregate
    | OrderedAggregate
    | Window
    | Table
    | Procedure
    | Macro
    | TableMacro
    | Pragma
    deriving (Eq, Ord, Show)

data Stability = Immutable | Statement | Volatile | Unknown
    deriving (Eq, Ord, Show)

type Observations = Map ByteString (Set (Kind, Stability))

run :: String -> IO ()
run engine = do
    dialect <- case engine of
        "postgresql" -> pure PostgreSQL
        "duckdb" -> pure DuckDB
        _ -> die "Expected postgresql or duckdb"
    observations <- B.getContents >>= either die pure . parse dialect
    putStrLn
        ("Builtin metadata drift: " ++ engine ++ " (" ++ show (Map.size observations) ++ " observed names)")
    putStrLn
        "Review candidates only; catalog absence, kind, and stability do not establish effects or SQL syntax."
    mapM_ putStrLn (report dialect observations)

parse :: SQLDialect -> ByteString -> Either String Observations
parse dialect input = case B.lines input of
    header : rows
        | header == expectedHeader && not (null rows) ->
            Map.fromListWith Set.union <$> traverse parseRow rows
    _ -> Left ("Expected version header " ++ show expectedHeader ++ " and at least one metadata row")
    where
        expectedHeader = if dialect == PostgreSQL then "postgresql\t180000" else "duckdb\tv2.0.1"
        parseRow row = case B.split '\t' row of
            [name, kind, stable] | not (B.null name) -> do
                k <- decode "kind" kinds kind
                s <- decode "stability" stabilities stable
                pure (normalize name, Set.singleton (k, s))
            _ -> Left ("Invalid metadata row: " ++ show row)
        normalize
            | dialect == DuckDB = B.map (\c -> if isAsciiUpper c then toLower c else c)
            | otherwise = id
        decode label entries value = maybe (Left ("Unknown " ++ label ++ ": " ++ show value)) Right (lookup value entries)
        kinds =
            [ ("scalar", Scalar)
            , ("ordinary-aggregate", OrdinaryAggregate)
            , ("ordered-aggregate", OrderedAggregate)
            , ("window", Window)
            , ("table", Table)
            , ("procedure", Procedure)
            , ("macro", Macro)
            , ("table-macro", TableMacro)
            , ("pragma", Pragma)
            ]
        stabilities =
            [("immutable", Immutable), ("statement", Statement), ("volatile", Volatile), ("unknown", Unknown)]

report :: SQLDialect -> Observations -> [String]
report dialect observations =
    concat
        [ compareKind
            "aggregate"
            (\k -> k == OrdinaryAggregate || k == OrderedAggregate)
            (catAggregateFuncs catalog)
        , compareKind "window" (== Window) (catWindowFuncs catalog)
        , section "model table-generator, no native table kind" missingTables
        , section "model pure, native non-immutable overload (review)" varying
        , section "native ordered/hypothetical aggregate overload (review OVER separately)" ordered
        ]
    where
        catalog = dialectBuiltinCatalog dialect
        namesWith predicate = Map.keysSet (Map.filter (any predicate) observations)
        compareKind label matches modeled =
            let native = namesWith (matches . fst)
             in section ("native " ++ label ++ ", absent in model kind") (native Set.\\ modeled)
                    ++ section ("model " ++ label ++ ", absent in native kind") (modeled Set.\\ native)
        missingTables = catTableGenerator catalog Set.\\ namesWith ((== Table) . fst)
        varying = Set.filter effectivePure (namesWith (\(_, s) -> s == Statement || s == Volatile))
        effectivePure name = case TE.decodeUtf8' name of
            Left _ -> False
            Right txt -> lookupBuiltinClass dialect Nothing (True, txt) == Just FnPureDeterministic
        ordered = Set.intersection (catAggregateFuncs catalog) (namesWith ((== OrderedAggregate) . fst))
        section label names =
            (label ++ " (" ++ show (Set.size names) ++ "):") : map describe (Set.toAscList names)
        describe name =
            B.unpack name ++ ": " ++ case Map.lookup name observations of
                Nothing -> "not listed (may be syntax or unavailable)"
                Just facts -> intercalate ", " [show k ++ "/" ++ show s | (k, s) <- Set.toAscList facts]

tests :: TestTree
tests =
    testGroup
        "builtin metadata drift contract"
        [ testCase "version and shape mandatory" do
            assertBool "wrong engine" (isRejected (parse PostgreSQL "duckdb\tv2.0.1\nx\tscalar\timmutable\n"))
            assertBool "wrong version" (isRejected (parse DuckDB "duckdb\tv2.0.0\nx\tscalar\timmutable\n"))
            assertBool "empty metadata" (isRejected (parse DuckDB "duckdb\tv2.0.1\n"))
            assertBool "unknown kind" (isRejected (parse DuckDB "duckdb\tv2.0.1\nx\tother\timmutable\n"))
            assertBool "unknown stability" (isRejected (parse DuckDB "duckdb\tv2.0.1\nx\tscalar\tother\n"))
        , testCase "multiple overload observations preserved" do
            let input =
                    "postgresql\t180000\nrank\twindow\timmutable\nrank\tordered-aggregate\timmutable\nrank\twindow\timmutable\n"
                expected = Map.singleton "rank" (Set.fromList [(Window, Immutable), (OrderedAggregate, Immutable)])
            assertEqual "group exact observations" (Right expected) (parse PostgreSQL input)
        , testCase "DuckDB folds ASCII case, PostgreSQL keeps exact spelling" do
            let row = "UPPER\tscalar\timmutable\n"
            assertEqual
                "DuckDB"
                (Right (Map.singleton "upper" (Set.singleton (Scalar, Immutable))))
                (parse DuckDB ("duckdb\tv2.0.1\n" <> row))
            assertEqual
                "PostgreSQL"
                (Right (Map.singleton "UPPER" (Set.singleton (Scalar, Immutable))))
                (parse PostgreSQL ("postgresql\t180000\n" <> row))
        , testCase "PostgreSQL aggregate membership excludes non-native shared names" do
            let names = catAggregateFuncs (dialectBuiltinCatalog PostgreSQL)
            assertBool
                "vendor aliases are not PostgreSQL aggregates"
                (all (`Set.notMember` names) ["group_concat", "median", "std"])
            assertBool
                "native aggregate names retained"
                (all (`Set.member` names) ["stddev", "percentile_cont", "string_agg"])
        , testCase "table generator absence is a review candidate, not a purity inference" do
            let observations = Map.singleton "pg_get_keywords" (Set.singleton (Table, Statement))
                lines' = report PostgreSQL observations
            assertBool
                "model name is unlisted"
                ("pg_keywords: not listed (may be syntax or unavailable)" `elem` lines')
            assertBool
                "unmodeled native table is not inferred"
                ("pg_get_keywords: Table/Statement" `notElem` lines')
        , testCase "report distinguishes absent, other kind, mixed stability" do
            let observations =
                    Map.fromList
                        [ ("mean", Set.singleton (OrdinaryAggregate, Immutable))
                        , ("json_group_array", Set.singleton (Macro, Unknown))
                        , ("current_setting", Set.fromList [(Scalar, Immutable), (Scalar, Statement)])
                        ]
                lines' = report DuckDB observations
            assertBool "native-only aggregate" ("mean: OrdinaryAggregate/Immutable" `elem` lines')
            assertBool "macro alias" ("json_group_array: Macro/Unknown" `elem` lines')
            assertBool
                "absent name not assumed unsupported"
                ("every: not listed (may be syntax or unavailable)" `elem` lines')
            assertBool "mixed stability" ("current_setting: Scalar/Immutable, Scalar/Statement" `elem` lines')
        ]
    where
        isRejected = either (const True) (const False)
