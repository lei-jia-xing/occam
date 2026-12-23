{- | Declarative per-DBMS built-in function semantic registry.

Upstream sources/docs:
- PostgreSQL 18 (REL_18_0, src/include/catalog/pg_proc.dat#L2758,#L3411,#L8577): https://www.postgresql.org/docs/18/functions.html
- MySQL 8.4 (mysql-8.4.11, sql/item_create.cc): https://dev.mysql.com/doc/refman/8.4/en/functions.html
- MariaDB 11.4 (mariadb-11.4.13, sql/item_create.cc): https://mariadb.com/kb/en/built-in-functions/
- SQLite 3.53 (version-3.53.3, pragma_function_list): https://www.sqlite.org/lang_corefunc.html
- DuckDB 2.0.1 (duckdb_functions(), including macro_definition)
- ClickHouse 26.8 (v26.8.7.19-lts, system.functions / system.aggregate_function_combinators): https://clickhouse.com/docs/sql-reference/functions
-}
module Occam.Parser.Builtins (
    BuiltinSemanticClass (..),
    BuiltinCatalog (..),
    dialectBuiltinCatalog,
    lookupBuiltinClass,
    isAggregateBuiltin,
    isWindowBuiltin,
    isClickHouseAggregateCombinatorName,
    isDialectSystemSchema,
    isDialectNiladicBuiltin,
    isPureTableGeneratorNameIn,
    isExternalIOTableFunctionIn,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Occam.Parser.Builtins.ClickHouse (clickhouseBuiltins)
import Occam.Parser.Builtins.Core (
    BuiltinCatalog (..),
    BuiltinSemanticClass (..),
    asciiLowerBS,
    asciiLowerText,
    asciiUpperBS,
 )
import Occam.Parser.Builtins.DuckDB (duckdbBuiltins)
import Occam.Parser.Builtins.MySQL (mariadbBuiltins, mysqlBuiltins)
import Occam.Parser.Builtins.PostgreSQL (postgresqlBuiltins)
import Occam.Parser.Builtins.SQLite (sqliteBuiltins)
import Occam.Parser.Grammar (BuiltinGrammar (..), GrammarProfile (..))
import Occam.Parser.Types (SQLDialect (..))

-- | True when a schema qualifier designates the dialect's built-in system namespace.
isDialectSystemSchema :: SQLDialect -> Bool -> Text -> Bool
isDialectSystemSchema dialect quoted schemaTxt = case dialect of
    PostgreSQL ->
        if quoted then schemaTxt == "pg_catalog" else asciiLowerText schemaTxt == "pg_catalog"
    DuckDB -> asciiLowerText schemaTxt `elem` ["main", "system"]
    ClickHouse -> asciiLowerText schemaTxt == "system"
    MySQL -> False
    MariaDB -> False
    SQLite -> False

-- | True for dialect-scoped niladic SQL built-in keywords parsed without parentheses.
isDialectNiladicBuiltin :: GrammarProfile -> ByteString -> Bool
isDialectNiladicBuiltin gram raw =
    Set.member (asciiUpperBS raw) (builtinNiladicFuncs (gramBuiltins gram))

-- | True for a pure table generator name in the given dialect.
isPureTableGeneratorNameIn :: SQLDialect -> Text -> Bool
isPureTableGeneratorNameIn dialect name =
    Set.member (TE.encodeUtf8 (asciiLowerText name)) (catTableGenerator (dialectBuiltinCatalog dialect))

-- | True for an external file/IO table function name in the given dialect.
isExternalIOTableFunctionIn :: SQLDialect -> Text -> Bool
isExternalIOTableFunctionIn dialect name =
    let key = TE.encodeUtf8 (asciiLowerText name)
        cat = dialectBuiltinCatalog dialect
     in Set.member key (catExternalIO cat) || any (`BSC.isPrefixOf` key) (catExternalIOPrefixes cat)

resolveBuiltinLookupBs ::
    BuiltinCatalog ->
    Maybe (Bool, Text) ->
    (Bool, Text) ->
    SQLDialect ->
    Maybe ByteString
resolveBuiltinLookupBs cat mSchema (fnQuoted, fnText) dialect = case mSchema of
    Just (sQuoted, sText)
        | isDialectSystemSchema dialect sQuoted sText -> checkCase
        | otherwise -> Nothing
    Nothing -> checkCase
    where
        rawBs = TE.encodeUtf8 fnText
        lookupBs
            | catCaseSensitiveQuotedBuiltin cat && fnQuoted = rawBs
            | otherwise = asciiLowerBS rawBs
        checkCase
            | catCaseSensitiveQuotedBuiltin cat && fnQuoted && asciiLowerBS rawBs /= rawBs = Nothing
            | otherwise = Just lookupBs

-- | Look up semantic class for a possibly schema-qualified built-in function call.
lookupBuiltinClass ::
    SQLDialect ->
    -- | Optional schema part @(wasQuoted, decodedText)@
    Maybe (Bool, Text) ->
    -- | Function name part @(wasQuoted, decodedText)@
    (Bool, Text) ->
    Maybe BuiltinSemanticClass
lookupBuiltinClass dialect mSchema fnPart = do
    lookupBs <- resolveBuiltinLookupBs cat mSchema fnPart dialect
    let res
            | dialect == SQLite && lookupBs == "rtreecheck" = Just FnReadsStorage
            | Set.member lookupBs (catSessionEffect cat) = Just FnSessionEffect
            | Set.member lookupBs (catExternalIO cat)
                || any (`BSC.isPrefixOf` lookupBs) (catExternalIOPrefixes cat) =
                Just FnExternalIO
            | Set.member lookupBs (catSequence cat) = Just FnSequence
            | Set.member lookupBs (catTableGenerator cat) = Just FnTableGenerator
            | Set.member lookupBs (catPureDeterministic cat) = Just FnPureDeterministic
            | catSupportsAggregateCombinators cat
                && isClickHouseAggregateCombinatorName (catAggregateCombinatorBases cat) lookupBs =
                Just FnPureDeterministic
            | Set.member lookupBs (catVolatileReadOnly cat)
                || any (`BSC.isPrefixOf` lookupBs) (catVolatileReadOnlyPrefixes cat) =
                Just FnVolatileReadOnly
            | otherwise = Nothing
    case (mSchema, res) of
        (Nothing, Just FnSequence) | catSequenceRequiresSystemSchema cat -> Nothing
        _ -> res
    where
        cat = dialectBuiltinCatalog dialect

-- | True when a built-in function name identifies an aggregate function in @dialect@.
isAggregateBuiltin :: SQLDialect -> Maybe (Bool, Text) -> (Bool, Text) -> Bool
isAggregateBuiltin dialect mSchema fnPart = case resolveBuiltinLookupBs cat mSchema fnPart dialect of
    Just lookupBs ->
        Set.member lookupBs (catAggregateFuncs cat)
            || ( catSupportsAggregateCombinators cat
                    && isClickHouseAggregateCombinatorName (catAggregateCombinatorBases cat) lookupBs
               )
    Nothing -> False
    where
        cat = dialectBuiltinCatalog dialect

-- | True when a built-in function name identifies an aggregate or window function valid with @OVER@.
isWindowBuiltin :: SQLDialect -> Maybe (Bool, Text) -> (Bool, Text) -> Bool
isWindowBuiltin dialect mSchema fnPart =
    isAggregateBuiltin dialect mSchema fnPart
        || case resolveBuiltinLookupBs cat mSchema fnPart dialect of
            Just lookupBs -> Set.member lookupBs (catWindowFuncs cat)
            Nothing -> False
    where
        cat = dialectBuiltinCatalog dialect

{- | True if @nameLower@ is a ClickHouse base aggregate followed by one or more
official ClickHouse aggregate combinator suffixes (@-If@, @-State@, @-Merge@, etc.).
-}
isClickHouseAggregateCombinatorName :: Set ByteString -> ByteString -> Bool
isClickHouseAggregateCombinatorName bases nameLower
    | Set.member nameLower bases = True
    | otherwise = go nameLower
    where
        go cur =
            any
                ( \suf ->
                    case BSC.stripSuffix suf cur of
                        Just stem
                            | not (BSC.null stem) -> Set.member stem bases || go stem
                        _ -> False
                )
                clickhouseCombinatorSuffixes

-- | Official ClickHouse aggregate function combinators from @system.aggregate_function_combinators@.
clickhouseCombinatorSuffixes :: [ByteString]
clickhouseCombinatorSuffixes =
    [ "argmax"
    , "argmin"
    , "array"
    , "distinct"
    , "foreach"
    , "if"
    , "map"
    , "merge"
    , "null"
    , "ordefault"
    , "ornull"
    , "resample"
    , "simplestate"
    , "state"
    , "tuple"
    ]

-- | Retrieve the declarative built-in function catalog for one dialect.
dialectBuiltinCatalog :: SQLDialect -> BuiltinCatalog
dialectBuiltinCatalog = \case
    PostgreSQL -> postgresqlBuiltins
    MySQL -> mysqlBuiltins
    MariaDB -> mariadbBuiltins
    SQLite -> sqliteBuiltins
    DuckDB -> duckdbBuiltins
    ClickHouse -> clickhouseBuiltins
