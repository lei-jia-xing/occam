{- | Declarative per-DBMS built-in function semantic registry.

Upstream sources/docs:
- PostgreSQL 18 (REL_18_0, src/include/catalog/pg_proc.dat#L2758,#L3411,#L8577): https://www.postgresql.org/docs/18/functions.html
- MySQL 8.4 (mysql-8.4.11, sql/item_create.cc): https://dev.mysql.com/doc/refman/8.4/en/functions.html
- MariaDB 11.4 (mariadb-11.4.13, sql/item_create.cc): https://mariadb.com/kb/en/built-in-functions/
- SQLite 3.53 (version-3.53.3, pragma_function_list): https://www.sqlite.org/lang_corefunc.html
- DuckDB 1.5 (v1.5.5, duckdb_functions()): https://duckdb.org/docs/1.5/sql/functions/overview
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
import Data.Char (isAsciiLower, isAsciiUpper, toLower, toUpper)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Parser.Grammar (BuiltinGrammar (..), GrammarProfile (..))
import Occam.Parser.Types (SQLDialect (..))

-- | Semantic effect category for a built-in SQL scalar, aggregate, window, or table function.
data BuiltinSemanticClass
    = -- | Referentially transparent function whose output depends only on explicit inputs.
      FnPureDeterministic
    | -- | Non-mutating read of runtime/clock/session/RNG state (safe from cross-statement barriers in queries).
      FnVolatileReadOnly
    | -- | Explicit sequence state operation (@nextval@, @currval@, @setval@, @lastval@).
      FnSequence
    | -- | Pure row-generating table function (@generate_series@, @range@, @unnest@, @numbers@, etc.).
      FnTableGenerator
    | -- | External file, network, dictionary, or dynamic-eval reader/writer.
      FnExternalIO
    | -- | Server, session, lock, or side-effecting sleep/log primitive that remains conservatively fenced.
      FnSessionEffect
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Declarative per-DBMS sets of built-in functions indexed by lowercase ASCII spelling.
data BuiltinCatalog = BuiltinCatalog
    { catPureDeterministic :: !(Set ByteString)
    , catVolatileReadOnly :: !(Set ByteString)
    , catSequence :: !(Set ByteString)
    , catSequenceRequiresSystemSchema :: !Bool
    , catTableGenerator :: !(Set ByteString)
    , catExternalIO :: !(Set ByteString)
    , catExternalIOPrefixes :: ![ByteString]
    , catVolatileReadOnlyPrefixes :: ![ByteString]
    , catSessionEffect :: !(Set ByteString)
    , catAggregateFuncs :: !(Set ByteString)
    , catWindowFuncs :: !(Set ByteString)
    , catAggregateCombinatorBases :: !(Set ByteString)
    , catSupportsAggregateCombinators :: !Bool
    , catCaseSensitiveQuotedBuiltin :: !Bool
    }
    deriving (Eq, Show)

asciiLowerBS :: ByteString -> ByteString
asciiLowerBS = BSC.map (\c -> if isAsciiUpper c then toLower c else c)

asciiUpperBS :: ByteString -> ByteString
asciiUpperBS = BSC.map (\c -> if isAsciiLower c then toUpper c else c)

asciiLowerText :: Text -> Text
asciiLowerText = T.map (\c -> if isAsciiUpper c then toLower c else c)

wordsSet :: ByteString -> Set ByteString
wordsSet = Set.fromList . BSC.words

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

-- ---------------------------------------------------------------------------
-- Shared & PostgreSQL 18 Built-ins
-- ---------------------------------------------------------------------------

sharedAnsiPureFuncs :: Set ByteString
sharedAnsiPureFuncs =
    wordsSet
        "abs acos acosh ascii asin asinh atan atan2 atanh avg bit_and bit_length bit_or bit_xor \
        \bool_and bool_or btrim cbrt ceil ceiling char_length character_length chr coalesce \
        \concat concat_ws corr cos cosh cot count covar_pop covar_samp cume_dist dense_rank \
        \degrees div every exp extract factorial first_value floor greatest json_array \
        \json_exists json_object json_query json_value lag last_value lcm gcd lead least left \
        \length ln log log10 log2 lower lpad ltrim max median min mod nth_value ntile nullif \
        \octet_length overlay percent_rank percentile_cont percentile_disc pi position pow \
        \power radians rank regr_avgx regr_avgy regr_count regr_intercept regr_r2 regr_slope \
        \regr_sxx regr_sxy regr_syy repeat replace reverse right round row_number rpad rtrim \
        \sign sin sinh sqrt std stddev stddev_pop stddev_samp substr substring sum tan tanh \
        \translate trim trunc upper var_pop var_samp variance width_bucket"

sharedAnsiAggFuncs :: Set ByteString
sharedAnsiAggFuncs =
    wordsSet
        "any_value avg bit_and bit_or bit_xor bool_and bool_or corr count covar_pop covar_samp \
        \every group_concat json_arrayagg json_objectagg max median min percentile_cont \
        \percentile_disc regr_avgx regr_avgy regr_count regr_intercept regr_r2 regr_slope \
        \regr_sxx regr_sxy regr_syy std stddev stddev_pop stddev_samp string_agg sum var_pop \
        \var_samp variance"

sharedAnsiWindowFuncs :: Set ByteString
sharedAnsiWindowFuncs =
    wordsSet
        "cume_dist dense_rank first_value lag last_value lead nth_value ntile percent_rank rank \
        \row_number"

postgresqlBuiltins :: BuiltinCatalog
postgresqlBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            sharedAnsiPureFuncs
                <> wordsSet
                    "abbrev age any_value area array_agg array_append array_cat array_dims \
                    \array_fill array_length array_lower array_ndims array_position \
                    \array_positions array_prepend array_remove array_replace array_sample \
                    \array_shuffle array_to_json array_to_string array_upper bit_count \
                    \bound_box box broadcast cardinality center circle col_description \
                    \convert convert_from convert_to crc32 crc32c date_add date_bin \
                    \date_part date_subtract date_trunc decode diameter encode enum_first \
                    \enum_last enum_range erf erfc family format format_type generate_series \
                    \generate_subscripts get_bit get_byte get_current_ts_config grouping \
                    \height host hostmask icu_unicode_version inet_merge \
                    \inet_same_family initcap isempty isfinite isinf isnan json_agg \
                    \json_array_length json_arrayagg json_build_array json_build_object \
                    \json_object_agg json_objectagg json_populate_record json_scalar \
                    \json_serialize json_strip_nulls json_to_record json_typeof \
                    \jsonb_agg jsonb_array_length jsonb_build_array jsonb_build_object \
                    \jsonb_insert jsonb_object jsonb_object_agg jsonb_path_exists \
                    \jsonb_path_match jsonb_path_query jsonb_path_query_array \
                    \jsonb_path_query_first jsonb_populate_record jsonb_pretty jsonb_set \
                    \jsonb_set_lax jsonb_strip_nulls jsonb_to_record jsonb_typeof justify_days \
                    \justify_hours justify_interval line lower_inc lower_inf lseg macaddr8_set7bit \
                    \make_date make_interval make_time make_timestamp make_timestamptz \
                    \masklen md5 merge_action min_scale mode multirange netmask network \
                    \normalize npoints num_nonnulls num_nulls numnode obj_description \
                    \parse_ident path pclose pg_collation_actual_version \
                    \pg_column_compression pg_column_size pg_column_toast_chunk_id \
                    \pg_encoding_to_char pg_get_constraintdef pg_get_expr \
                    \pg_get_functiondef pg_get_indexdef pg_get_ruledef \
                    \pg_get_serial_sequence pg_get_triggerdef pg_get_userbyid \
                    \pg_get_viewdef pg_input_error_info pg_input_is_valid \
                    \pg_size_bytes pg_size_pretty pg_typeof phraseto_tsquery \
                    \plainto_tsquery point polygon popen quote_ident quote_literal \
                    \quote_nullable radius range_agg range_intersect_agg range_merge \
                    \regexp_count regexp_instr regexp_like regexp_match regexp_replace \
                    \regexp_split_to_array regexp_substr row row_to_json scale set_bit \
                    \set_byte setweight sha224 sha256 sha384 sha512 shobj_description \
                    \split_part starts_with string_agg string_to_array strip strpos \
                    \substr_count substring_index text_to_tsvector timestamp_cmp to_ascii \
                    \to_char to_date to_hex to_json to_jsonb to_number to_regclass \
                    \to_regcollation to_regnamespace to_regoper to_regoperator to_regproc \
                    \to_regprocedure to_regrole to_regtype to_timestamp to_tsquery \
                    \to_tsvector trim_array trim_scale ts_headline ts_rank ts_rank_cd \
                    \ts_rewrite tsquery_phrase tsvector_to_array unicode_assigned \
                    \unicode_version unnest upper_inc upper_inf uuid_extract_timestamp \
                    \uuid_extract_version websearch_to_tsquery width xmlagg xmlcomment \
                    \xmlconcat xmlelement xmlforest xmlparse xmlpi xmlroot xmlserialize \
                    \xml_is_well_formed xml_is_well_formed_content \
                    \xml_is_well_formed_document xpath xpath_exists"
        , catVolatileReadOnly =
            wordsSet
                "clock_timestamp current_catalog current_database current_date current_query \
                \current_role current_schema current_schemas current_time current_timestamp \
                \current_user gen_random_uuid inet_client_addr inet_client_port \
                \inet_server_addr inet_server_port localtime localtimestamp now \
                \pg_backend_pid pg_conf_load_time pg_current_logfile pg_current_snapshot \
                \pg_current_xact_id pg_current_xact_id_if_assigned pg_database_size \
                \pg_function_is_visible pg_indexes_size pg_is_in_recovery \
                \pg_is_other_temp_schema pg_my_temp_schema pg_postmaster_start_time \
                \pg_relation_size pg_snapshot_xmin pg_snapshot_xmax \
                \pg_table_is_visible pg_table_size pg_total_relation_size pg_trigger_depth \
                \pg_type_is_visible random random_normal session_user statement_timestamp \
                \timeofday transaction_timestamp txid_current txid_current_if_assigned user \
                \uuidv4 uuidv7 version"
        , catSequence = wordsSet "currval lastval nextval setval"
        , catSequenceRequiresSystemSchema = True
        , catTableGenerator =
            wordsSet
                "aclexplode generate_series generate_subscripts json_array_elements \
                \json_array_elements_text json_each json_each_text json_object_keys \
                \json_populate_recordset json_to_recordset jsonb_array_elements \
                \jsonb_array_elements_text jsonb_each jsonb_each_text jsonb_object_keys \
                \jsonb_populate_recordset jsonb_to_recordset pg_keywords pg_options_to_table \
                \regexp_matches regexp_split_to_table string_to_table ts_debug ts_parse \
                \ts_stat ts_token_type unnest"
        , catExternalIO =
            wordsSet
                "dblink dblink_connect dblink_disconnect dblink_exec pg_ls_archive_statusdir \
                \pg_ls_dir pg_ls_logdir pg_ls_logicalmapdir pg_ls_logicalsnapdir \
                \pg_ls_replslotdir pg_ls_tmpdir pg_ls_waldir pg_read_binary_file pg_read_file \
                \pg_stat_file"
        , catExternalIOPrefixes = []
        , catVolatileReadOnlyPrefixes = ["pg_stat_get_"]
        , catSessionEffect =
            wordsSet
                "lo_close lo_create lo_export lo_from_bytea lo_import lo_open lo_put lo_read \
                \lo_unlink lo_write loread lowrite pg_advisory_lock pg_advisory_lock_shared \
                \pg_advisory_unlock pg_advisory_unlock_all pg_advisory_unlock_shared \
                \pg_advisory_xact_lock pg_advisory_xact_lock_shared pg_cancel_backend \
                \pg_create_restore_point pg_notify pg_reload_conf pg_rotate_logfile pg_sleep \
                \pg_sleep_for pg_sleep_until pg_switch_wal pg_terminate_backend \
                \pg_try_advisory_lock pg_try_advisory_lock_shared \
                \pg_try_advisory_xact_lock pg_try_advisory_xact_lock_shared set_config setseed"
        , catAggregateFuncs =
            sharedAnsiAggFuncs
                <> wordsSet
                    "array_agg json_agg json_agg_strict json_object_agg json_object_agg_strict \
                    \json_object_agg_unique json_object_agg_unique_strict jsonb_agg \
                    \jsonb_agg_strict jsonb_object_agg jsonb_object_agg_strict \
                    \jsonb_object_agg_unique jsonb_object_agg_unique_strict mode range_agg \
                    \range_intersect_agg xmlagg"
        , catWindowFuncs = sharedAnsiWindowFuncs
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = True
        }

-- ---------------------------------------------------------------------------
-- MySQL 8.4 & MariaDB 11.4 Built-ins
-- ---------------------------------------------------------------------------

mysqlSharedPureFuncs :: Set ByteString
mysqlSharedPureFuncs =
    sharedAnsiPureFuncs
        <> wordsSet
            "adddate addtime aes_decrypt aes_encrypt astext bin bit_count coercibility \
            \compress conv convert convert_tz crc32 date date_add date_format date_sub \
            \datediff day dayname dayofmonth dayofweek dayofyear elt export_set extractvalue \
            \field find_in_set format format_pico_time from_base64 from_days from_unixtime \
            \geomfromtext get_format group_concat hash hex hour if ifnull inet6_aton \
            \inet6_ntoa inet_aton inet_ntoa instr is_ipv4 is_ipv4_compat is_ipv4_mapped \
            \is_ipv6 isnull json_array_append json_array_insert json_arrayagg json_contains \
            \json_contains_path json_depth json_extract json_insert json_keys json_length \
            \json_merge json_merge_patch json_merge_preserve json_objectagg json_overlaps \
            \json_pretty json_quote json_remove json_replace json_schema_valid json_search \
            \json_set json_storage_free json_storage_size json_type json_unquote json_valid \
            \last_day locate make_set makedate maketime md5 microsecond mid minute month \
            \monthname name_const nullif oct ord period_add period_diff point polygon quarter \
            \quote regexp_instr regexp_like regexp_replace regexp_substr reverse right row rpad \
            \rtrim sec_to_time second sha sha1 sha2 soundex space sqrt srid st_asbinary \
            \st_astext st_buffer st_contains st_convexhull st_crosses st_difference \
            \st_disjoint st_distance st_envelope st_equals st_geomfromtext st_geomfromwkb \
            \st_intersection st_intersects st_isclosed st_isempty st_issimple st_isvalid \
            \st_length st_numgeometries st_numinteriorrings st_overlaps st_relate st_srid \
            \st_symdifference st_touches st_union st_within str_to_date strcmp subdate \
            \substring_index subtime time time_format time_to_sec timediff timestamp \
            \timestampadd timestampdiff to_base64 to_days to_seconds ucase uncompress \
            \uncompressed_length unhex updatexml vector week weekday weekofyear weight_string \
            \year yearweek"

mysqlSharedVolatileFuncs :: Set ByteString
mysqlSharedVolatileFuncs =
    wordsSet
        "connection_id curdate current_date current_role current_time current_timestamp \
        \current_user curtime database found_rows icu_version last_insert_id localtime \
        \localtimestamp now rand random_bytes row_count schema session_user sysdate \
        \system_user unix_timestamp user utc_date utc_time utc_timestamp uuid uuid_short \
        \version"

mysqlBuiltins :: BuiltinCatalog
mysqlBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            mysqlSharedPureFuncs
                <> wordsSet
                    "any_value bin_to_uuid format_bytes grouping gtid_subset gtid_subtract \
                    \is_uuid json_schema_validation_report roles_graphml \
                    \st_latfromgeohash st_longfromgeohash st_pointfromgeohash statement_digest \
                    \statement_digest_text uuid_to_bin"
        , catVolatileReadOnly = mysqlSharedVolatileFuncs
        , catSequence = Set.empty
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator = wordsSet "json_table"
        , catExternalIO = wordsSet "load_file"
        , catExternalIOPrefixes = ["asymmetric_"]
        , catVolatileReadOnlyPrefixes = []
        , catSessionEffect =
            wordsSet
                "benchmark get_lock is_free_lock is_used_lock master_pos_wait \
                \release_all_locks release_lock sleep source_pos_wait \
                \wait_for_executed_gtid_set wait_until_sql_thread_after_gtids"
        , catAggregateFuncs = sharedAnsiAggFuncs
        , catWindowFuncs = sharedAnsiWindowFuncs
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = False
        }

mariadbBuiltins :: BuiltinCatalog
mariadbBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            mysqlSharedPureFuncs
                <> wordsSet
                    "add_months column_add column_check column_create column_delete \
                    \column_get column_json crc32c decode_oracle encode format_pico_time \
                    \json_array_intersect json_compact json_detailed json_equals \
                    \json_exists json_loose json_normalize json_object_filter_keys \
                    \json_object_to_array json_value lengthb lpad_oracle ltrim_oracle \
                    \natural_sort_key nvl nvl2 rpad_oracle rtrim_oracle sformat to_char \
                    \trim_oracle"
        , catVolatileReadOnly = mysqlSharedVolatileFuncs <> wordsSet "password sys_guid"
        , catSequence = wordsSet "nextval lastval setval"
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator = wordsSet "json_table"
        , catExternalIO = wordsSet "load_file"
        , catExternalIOPrefixes = ["spider_"]
        , catVolatileReadOnlyPrefixes = []
        , catSessionEffect =
            wordsSet
                "benchmark get_lock is_free_lock is_used_lock master_gtid_wait \
                \master_pos_wait release_all_locks release_lock sleep"
        , catAggregateFuncs = sharedAnsiAggFuncs
        , catWindowFuncs = sharedAnsiWindowFuncs
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = False
        }

-- ---------------------------------------------------------------------------
-- SQLite 3.53.3 Built-ins (pragma_function_list)
-- ---------------------------------------------------------------------------

sqliteBuiltins :: BuiltinCatalog
sqliteBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            wordsSet
                "abs acos acosh asin asinh atan atan2 atanh avg base64 base85 bm25 ceil ceiling \
                \char coalesce concat concat_ws cos cosh count cume_dist date datetime decimal \
                \decimal_add decimal_cmp decimal_exp decimal_mul decimal_pow2 decimal_sub \
                \decimal_sum degrees dense_rank dtostr exp first_value floor format fts5 \
                \fts5_get_locale fts5_insttoken fts5_locale fts5_source_id glob group_concat \
                \hex highlight ieee754 ieee754_exponent ieee754_from_blob ieee754_from_int \
                \ieee754_inc ieee754_mantissa ieee754_to_blob ieee754_to_int if ifnull iif \
                \instr is_base85 json json_array json_array_insert json_array_length \
                \json_error_position json_extract json_group_array json_group_object \
                \json_insert json_object json_patch json_pretty json_quote json_remove \
                \json_replace json_set json_type json_valid jsonb jsonb_array \
                \jsonb_array_insert jsonb_extract jsonb_group_array jsonb_group_object \
                \jsonb_insert jsonb_object jsonb_patch jsonb_remove jsonb_replace jsonb_set \
                \julianday lag last_value lead length like likelihood likely ln log log10 log2 \
                \lower ltrim match matchinfo max median min mod nth_value ntile nullif \
                \octet_length offsets percent_rank percentile percentile_cont percentile_disc \
                \pi pow power printf quote radians rank regexp regexpi replace round row_number \
                \rtreecheck rtreedepth rtreenode rtrim sha1 sha1b sha3 sha3_agg sign sin sinh \
                \snippet sqrt strdup strftime string_agg strtod substr substring subtype sum tan \
                \tanh time timediff total trim trunc typeof unhex unicode unistr unistr_quote \
                \unixepoch unknown unlikely upper zeroblob"
        , catVolatileReadOnly =
            wordsSet
                "current_date current_time current_timestamp diskused random randomblob \
                \sqlite_compileoption_get sqlite_compileoption_used sqlite_offset sqlite_source_id \
                \sqlite_version stmtrand"
        , catSequence = Set.empty
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator = wordsSet "generate_series json_each json_tree"
        , catExternalIO = wordsSet "edit load_extension readfile writefile"
        , catExternalIOPrefixes = ["shell_"]
        , catVolatileReadOnlyPrefixes = []
        , -- These counters observe preceding DML, not just this expression's inputs.
          -- https://www.sqlite.org/lang_corefunc.html
          catSessionEffect =
            wordsSet
                "changes fts3_tokenizer last_insert_rowid optimize sha1_query sha3_query \
                \sqlite_log total_changes usleep"
        , catAggregateFuncs =
            wordsSet
                "avg count decimal_sum group_concat json_group_array json_group_object \
                \jsonb_group_array jsonb_group_object max median min percentile percentile_cont \
                \percentile_disc sha3_agg string_agg sum total"
        , catWindowFuncs = sharedAnsiWindowFuncs
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = False
        }

-- ---------------------------------------------------------------------------
-- DuckDB 1.5.5 Built-ins (duckdb_functions())
-- ---------------------------------------------------------------------------

duckdbBuiltins :: BuiltinCatalog
duckdbBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            wordsSet
                "coalesce columns extract overlay position substring trim \
                \abs acos acosh add age aggregate ago alias any_value apply approx_count_distinct \
                \approx_quantile approx_top_k arbitrary arg_max arg_max_null arg_max_nulls_last \
                \arg_min arg_min_null arg_min_nulls_last argmax argmin array_agg array_aggr \
                \array_aggregate array_append array_apply array_cat array_concat array_contains \
                \array_cosine_distance array_cosine_similarity array_cross_product array_distance \
                \array_distinct array_dot_product array_extract array_filter array_grade_up \
                \array_has array_has_all array_has_any array_indexof array_inner_product \
                \array_intersect array_length array_negative_dot_product \
                \array_negative_inner_product array_pop_back array_pop_front array_position \
                \array_prepend array_push_back array_push_front array_reduce array_resize \
                \array_reverse array_reverse_sort array_select array_slice array_sort \
                \array_to_json array_to_string array_to_string_comma_default array_transform \
                \array_unique array_value array_where array_zip ascii asin asinh atan atan2 \
                \atanh avg bar base64 bin bit_and bit_count bit_length bit_or bit_position \
                \bit_xor bitstring bitstring_agg bool_and bool_or can_cast_implicitly \
                \cardinality cast_to_type cbrt ceil ceiling century char_length character_length \
                \chr col_description combine concat concat_ws constant_or_null contains corr cos \
                \cosh cot count count_if count_star countif covar_pop covar_samp create_sort_key \
                \cume_dist current_localtime current_localtimestamp current_setting \
                \damerau_levenshtein date_add date_diff date_part date_sub date_trunc datediff \
                \datepart datesub datetrunc day dayname dayofmonth dayofweek dayofyear \
                \days_in_month decade decode degrees dense_rank divide editdist3 element_at \
                \encode ends_with entropy enum_code enum_first enum_last enum_range \
                \enum_range_boundary epoch epoch_ms epoch_ns epoch_us equi_width_bins era even \
                \exp factorial favg fdiv fill filter finalize first first_value flatten floor \
                \fmod format format_bytes format_pg_type format_type formatreadabledecimalsize \
                \formatreadablesize from_base64 from_binary from_hex from_json from_json_strict \
                \fsum gamma gcd generate_series generate_subscripts geomean geometric_mean \
                \get_bit get_block_size get_type getvariable grade_up greatest \
                \greatest_common_divisor group_concat hamming hash hex histogram histogram_exact \
                \hour icu_sort_key ilike_escape instr is_histogram_other_bin isfinite isinf \
                \isnan isodow isoyear jaccard jaro_similarity jaro_winkler_similarity json \
                \json_array json_array_length json_contains json_exists json_extract \
                \json_extract_path json_extract_path_text json_extract_string json_group_array \
                \json_group_object json_group_structure json_keys json_merge_patch json_object \
                \json_pretty json_quote json_serialize_sql json_structure json_transform \
                \json_transform_strict json_type json_valid json_value julian kahan_sum kurtosis \
                \kurtosis_pop lag last last_day last_value lcase lcm lead least \
                \least_common_multiple left left_grapheme len length length_grapheme levenshtein \
                \lgamma like_escape list list_aggr list_aggregate list_any_value list_append \
                \list_apply list_approx_count_distinct list_avg list_bit_and list_bit_or \
                \list_bit_xor list_bool_and list_bool_or list_cat list_concat list_contains \
                \list_cosine_distance list_cosine_similarity list_count list_distance \
                \list_distinct list_dot_product list_element list_entropy list_extract \
                \list_filter list_first list_grade_up list_has list_has_all list_has_any \
                \list_histogram list_indexof list_inner_product list_intersect list_kurtosis \
                \list_kurtosis_pop list_last list_mad list_max list_median list_min list_mode \
                \list_negative_dot_product list_negative_inner_product list_pack list_position \
                \list_prepend list_product list_reduce list_resize list_reverse \
                \list_reverse_sort list_select list_sem list_skewness list_slice list_sort \
                \list_stddev_pop list_stddev_samp list_string_agg list_sum list_transform \
                \list_unique list_value list_var_pop list_var_samp list_where list_zip listagg \
                \ln log log10 log2 lower lpad ltrim mad make_date make_time make_timestamp \
                \make_timestamp_ms make_timestamp_ns make_timestamptz make_type map map_concat \
                \map_contains map_contains_entry map_contains_value map_entries map_extract \
                \map_extract_value map_from_entries map_keys map_to_pg_oid map_values max \
                \max_by md5 md5_number md5_number_lower md5_number_upper mean median microsecond \
                \millennium millisecond min min_by minute mismatches mod mode month monthname \
                \multiply nanosecond nextafter nfc_normalize normalized_interval not_ilike_escape \
                \not_like_escape nth_value ntile nullif obj_description octet_length ord \
                \parse_dirname parse_dirpath parse_duckdb_log_message parse_filename \
                \parse_formatted_bytes parse_path percent_rank pg_get_constraintdef pg_get_expr \
                \pg_get_viewdef pg_size_pretty pg_typeof pi position pow power prefix printf \
                \product quantile quantile_cont quantile_disc quarter radians range rank \
                \rank_dense reduce regexp_escape regexp_extract regexp_extract_all \
                \regexp_full_match regexp_matches regexp_replace regexp_split_to_array \
                \regr_avgx regr_avgy regr_count regr_intercept regr_r2 regr_slope regr_sxx \
                \regr_sxy regr_syy remap_struct repeat replace replace_type reservoir_quantile \
                \reverse right right_grapheme round round_even roundbankers row row_number \
                \row_to_json rpad rtrim second sem set_bit sha1 sha256 shobj_description sign \
                \signbit sin sinh skewness split split_part sqrt st_asbinary st_astext st_aswkb \
                \st_aswkt st_crs st_geomfromwkb st_intersects_extent st_setcrs starts_with stddev \
                \stddev_pop stddev_samp str_split str_split_regex strftime string_agg \
                \string_split string_split_regex string_to_array strip_accents strlen strpos \
                \strptime struct_concat struct_contains struct_extract struct_extract_at \
                \struct_has struct_indexof struct_insert struct_keys struct_pack struct_position \
                \struct_update struct_values substr substring substring_grapheme subtract suffix \
                \sum sum_no_overflow sumkahan switch tan tanh time_bucket timetz_byte_comparable \
                \timezone timezone_hour timezone_minute to_base to_base64 to_binary \
                \to_centuries to_days to_decades to_hex to_hours to_json to_microseconds \
                \to_millennia to_milliseconds to_minutes to_months to_quarters to_seconds \
                \to_timestamp to_weeks to_years translate trim trunc try_strptime typeof ucase \
                \unbin unhex unicode union_extract union_tag union_value unpivot_list upper \
                \url_decode url_encode uuid_extract_timestamp uuid_extract_version var_pop \
                \var_samp variance variant_bytes_to_variant variant_extract variant_normalize \
                \variant_to_parquet_variant variant_typeof vector_type week weekday weekofyear \
                \weighted_avg wavg xor year yearweek"
        , catVolatileReadOnly =
            wordsSet
                "current_catalog current_connection_id current_database current_date \
                \current_query current_query_id current_role current_schema current_schemas \
                \current_time current_timestamp current_transaction_id current_user \
                \gen_random_uuid get_current_time get_current_timestamp has_any_column_privilege \
                \has_column_privilege has_database_privilege has_foreign_data_wrapper_privilege \
                \has_function_privilege has_language_privilege has_schema_privilege \
                \has_sequence_privilege has_server_privilege has_table_privilege \
                \has_tablespace_privilege in_search_path inet_client_addr inet_client_port \
                \inet_server_addr inet_server_port localtime localtimestamp now \
                \pg_collation_is_visible pg_conf_load_time pg_conversion_is_visible \
                \pg_function_is_visible pg_has_role pg_is_other_temp_schema pg_my_temp_schema \
                \pg_opclass_is_visible pg_operator_is_visible pg_opfamily_is_visible \
                \pg_postmaster_start_time pg_table_is_visible pg_ts_config_is_visible \
                \pg_ts_dict_is_visible pg_ts_parser_is_visible pg_ts_template_is_visible \
                \pg_type_is_visible platform random session_user today transaction_timestamp \
                \txid_current user user_agent uuid uuidv4 uuidv7 version"
        , catSequence = wordsSet "currval nextval"
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator =
            wordsSet
                "generate_series generate_subscripts json_each json_tree range \
                \regexp_split_to_table repeat repeat_row summary unnest"
        , catExternalIO =
            wordsSet
                "arrow_scan arrow_scan_dumb getenv glob parquet_bloom_probe \
                \parquet_file_metadata parquet_full_metadata parquet_kv_metadata \
                \parquet_metadata parquet_scan parquet_schema read_blob read_csv read_csv_auto \
                \read_duckdb read_json read_json_auto read_json_objects read_json_objects_auto \
                \read_ndjson read_ndjson_auto read_ndjson_objects read_parquet read_text \
                \scan_parquet seq_scan sniff_csv which_secret"
        , catExternalIOPrefixes = ["icu_collate_"]
        , catVolatileReadOnlyPrefixes = []
        , catSessionEffect =
            wordsSet
                "checkpoint disable_logging disable_profiling enable_logging enable_profiling \
                \error force_checkpoint json_deserialize_sql json_execute_serialized_sql \
                \json_serialize_plan pg_sleep query query_table setseed sleep_ms stats \
                \truncate_duckdb_logs write_log"
        , catAggregateFuncs =
            sharedAnsiAggFuncs
                <> wordsSet
                    "approx_count_distinct approx_quantile approx_top_k arbitrary arg_max \
                    \arg_max_null arg_max_nulls_last arg_min arg_min_null arg_min_nulls_last \
                    \argmax argmin array_agg bitstring_agg count_if count_star countif entropy \
                    \favg first fsum geomean geometric_mean histogram histogram_exact \
                    \json_group_array json_group_object kahan_sum kurtosis kurtosis_pop last \
                    \list listagg mad max_by min_by mode product quantile quantile_cont \
                    \quantile_disc reservoir_quantile sem skewness sum_no_overflow sumkahan \
                    \weighted_avg wavg"
        , catWindowFuncs = sharedAnsiWindowFuncs <> wordsSet "fill rank_dense"
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = False
        }

-- ---------------------------------------------------------------------------
-- ClickHouse 26.8 LTS Built-ins (system.functions & system.aggregate_function_combinators)
-- ---------------------------------------------------------------------------

clickhouseBuiltins :: BuiltinCatalog
clickhouseBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            wordsSet
                "and coalesce equals greater if in less multiif not notequals nullif or transform \
                \abs accuratecast accuratecastordefault accuratecastornull acos acosh adddate \
                \adddays addhours addinterval addmicroseconds addmilliseconds addminutes \
                \addmonths addnanoseconds addquarters addresstoline addresstolinewithinlines \
                \addresstosymbol addseconds addtupleofintervals addweeks addyears \
                \aes_decrypt_mysql aes_encrypt_mysql age alphatokens \
                \appendtrailingcharifabsent areacartesian areaspherical array array_remove \
                \array_to_string arrayall arrayauc arrayaucpr arrayautocorrelation arrayavg \
                \arraybottomk arraycompact arrayconcat arraycount arraycumsum \
                \arraycumsumnonnegative arraydifference arraydistinct arraydotproduct \
                \arrayelement arrayelementornull arrayenumerate arrayenumeratedense \
                \arrayenumeratedenseranked arrayenumerateuniq arrayenumerateuniqranked \
                \arrayexcept arrayexists arrayfill arrayfilter arrayfirst arrayfirstindex \
                \arrayfirstornull arrayflatten arrayfold arrayintersect arrayjaccardindex \
                \arraylast arraylastindex arraylastornull arraylevenshteindistance \
                \arraylevenshteindistanceweighted arraymap arraymax arraymin \
                \arraynormalizedgini arraypopback arraypopfront arrayprauc arrayproduct \
                \arraypushback arraypushfront arrayreduce arrayreduceinranges arrayremove \
                \arrayresize arrayreverse arrayreversefill arrayreversesort arrayreversesplit \
                \arrayrocauc arrayrotateleft arrayrotateright arrayshiftleft arrayshiftright \
                \arrayshingles arraysimilarity arrayslice arraysort arraysplit \
                \arraystringconcat arraysum arraysymmetricdifference arraytopk arraytranspose \
                \arrayunion arrayuniq arraywithconstant arrayzip arrayzipunaligned ascii asin \
                \asinh assumenotnull atan atan2 atanh avg2 bar base32decode base32encode \
                \base58decode base58encode base64decode base64encode base64urldecode \
                \base64urlencode basename bech32decode bech32encode bin bitand bitcount \
                \bithammingdistance bitmapand bitmapandcardinality bitmapandnot \
                \bitmapandnotcardinality bitmapbuild bitmapcardinality bitmapcontains \
                \bitmaphasall bitmaphasany bitmapmax bitmapmin bitmapor bitmaporcardinality \
                \bitmapsubsetinrange bitmapsubsetlimit bitmaptoarray bitmaptransform bitmapxor \
                \bitmapxorcardinality bitmasktoarray bitmasktolist bitnot bitor \
                \bitpositionstoarray bitrotateleft bitrotateright bitshiftleft bitshiftright \
                \bitslice bittest bittestall bittestany bitxor blake3 bytehammingdistance \
                \bytesize byteslice byteswap cardinality casefoldutf8 casewithexpr \
                \casewithoutexpr casewithoutexpression cast cbrt ceil ceiling changeday \
                \changehour changeminute changemonth changesecond changeyear char char_length \
                \character_length cityhash64 clamp coalesce coloroklabtosrgb coloroklchtosrgb \
                \colorsrgbtooklab colorsrgbtooklch comparesubstrings concat concat_ws \
                \concatassumeinjective concatwithseparator concatwithseparatorassumeinjective \
                \conv convertcharset cos cosh cosinedistance cosinedistancetransposed \
                \cosinedistancetransposedquantized countdigits countequal countmatches \
                \countmatchescaseinsensitive countsubstrings countsubstringscaseinsensitive \
                \countsubstringscaseinsensitiveutf8 crc32 crc32ieee crc64 cutfragment cutipv6 \
                \cutquerystring cutquerystringandfragment cuttofirstsignificantsubdomain \
                \cuttofirstsignificantsubdomaincustom cuttofirstsignificantsubdomaincustomrfc \
                \cuttofirstsignificantsubdomaincustomwithwww \
                \cuttofirstsignificantsubdomaincustomwithwwwrfc cuttofirstsignificantsubdomainrfc \
                \cuttofirstsignificantsubdomainwithwww \
                \cuttofirstsignificantsubdomainwithwwwrfc cuturlparameter cutwww \
                \dameraulevenshteindistance date date_bin date_diff date_format date_trunc \
                \datediff datename datetime64tosnowflakeid datetimetosnowflakeid datetrunc day \
                \dayofmonth dayofweek dayofyear decodehtmlcomponent decodeurlcomponent \
                \decodeurlformcomponent decodexmlcomponent decrypt defaultvalueofargumenttype \
                \defaultvalueoftypename degrees demangle dequantizeint8tobfloat16 digits \
                \distancecosine distancecosinetransposed distancel1 distancel2 distancel2squared \
                \distancel2transposed distancelinf distancelp divide dividedecimal divideornull \
                \domain domainrfc domainwithoutwww domainwithoutwwwrfc dotproduct \
                \dotproducttransposed dotproducttransposedquantized dynamicelement dynamictype \
                \e editdistance editdistanceutf8 empty emptyarraydate emptyarraydatetime \
                \emptyarrayfloat32 emptyarrayfloat64 emptyarrayint16 emptyarrayint32 \
                \emptyarrayint64 emptyarrayint8 emptyarraystring emptyarraytosingle \
                \emptyarrayuint16 emptyarrayuint32 emptyarrayuint64 emptyarrayuint8 \
                \encodeurlcomponent encodeurlformcomponent encodexmlcomponent encrypt endswith \
                \endswithcaseinsensitive endswithcaseinsensitiveutf8 endswithutf8 equals erf erfc \
                \errorcodetoname evalmlmethod exp exp10 exp2 extract extractall \
                \extractallgroups extractallgroupshorizontal extractallgroupsvertical \
                \extractgroups extractkeyvaluepairs extractkeyvaluepairswithescaping \
                \extracttextfromhtml extracturlparameter extracturlparameternames \
                \extracturlparameters factorial farmfingerprint64 farmhash64 \
                \finalizeaggregation financialinternalrateofreturn \
                \financialinternalrateofreturnextended financialnetpresentvalue firstline \
                \firstnondefault firstsignificantsubdomain firstsignificantsubdomaincustom \
                \firstsignificantsubdomaincustomrfc firstsignificantsubdomainrfc flatten \
                \flattentuple flipcoordinates floor format format_bytes formatdatetime \
                \formatdatetimeinjodasyntax formatquery formatqueryfromjson formatqueryornull \
                \formatquerysingleline formatquerysinglelineornull formatreadabledecimalsize \
                \formatreadablequantity formatreadablesize formatreadabletimedelta formatrow \
                \formatrownonewline fragment from_base64 from_days from_unixtime \
                \from_utc_timestamp fromdayssinceyearzero fromdayssinceyearzero32 \
                \frommodifiedjulianday frommodifiedjuliandayornull fromunixtimestamp \
                \fromunixtimestamp64micro fromunixtimestamp64milli fromunixtimestamp64nano \
                \fromunixtimestamp64second fromunixtimestampinjodasyntax fromutctimestamp \
                \gccmurmurhash gcd geodistance geohashdecode geohashencode geohashesinbox \
                \geometryintersectcartesian geometryintersectspherical geotoh3 geotomgrs geotos2 \
                \geotoutm getmaxtablenamelengthfordatabase getsizeofenumtype getsubcolumn \
                \gettypeserializationstreams greatcircleangle greatcircledistance greater \
                \greaterorequals greatest h3cellaream2 h3cellarearads2 h3distance h3edgeangle \
                \h3edgelengthkm h3edgelengthm h3exactedgelengthkm h3exactedgelengthm \
                \h3exactedgelengthrads h3getbasecell h3getdestinationindexfromunidirectionaledge \
                \h3getfaces h3getindexesfromunidirectionaledge \
                \h3getoriginindexfromunidirectionaledge h3getpentagonindexes h3getres0indexes \
                \h3getresolution h3getunidirectionaledge h3getunidirectionaledgeboundary \
                \h3getunidirectionaledgesfromhexagon h3hexareakm2 h3hexaream2 h3hexring \
                \h3indexesareneighbors h3ispentagon h3isresclassiii h3isvalid h3kring h3line \
                \h3numhexagons h3pointdistkm h3pointdistm h3pointdistrads h3polygontocells \
                \h3polygontocellswithcontainment h3tocenterchild h3tochildren h3togeo \
                \h3togeoboundary h3toparent h3tostring h3unidirectionaledgeisvalid halfmd5 has \
                \hasall hasalltoken hasalltokens hasany hasanytoken hasanytokens hasphrase \
                \hassubsequence hassubsequencecaseinsensitive hassubsequencecaseinsensitiveutf8 \
                \hassubsequenceutf8 hassubstr hasthreadfuzzer hastoken hastokencaseinsensitive \
                \hastokencaseinsensitiveornull hastokenornull hex highlight highlightquery \
                \hilbertdecode hilbertencode hivehash hmac hop hopend hopstart hour hypot \
                \icebergbucket iceberghash icebergtruncate identity idnadecode idnaencode if \
                \ifnotfinite ifnull ignore indexhint indexof indexofassumesorted inet6_aton \
                \inet6_ntoa inet_aton inet_ntoa initcap initcaputf8 initializeaggregation instr \
                \intdiv intdivornull intdivorzero intexp10 intexp2 inthash32 inthash64 \
                \ipv4cidrtorange ipv4numtostring ipv4numtostringclassc ipv4stringtonum \
                \ipv4stringtonumordefault ipv4stringtonumornull ipv4toipv6 ipv6cidrtorange \
                \ipv6numtostring ipv6stringtonum ipv6stringtonumordefault \
                \ipv6stringtonumornull isascii isdecimaloverflow isdistinctfrom \
                \isdynamicelementinshareddata isfinite isinfinite isipaddressinrange \
                \isipv4string isipv6string ismergetreepartcoveredby isnan isnotdistinctfrom \
                \isnotnull isnull isnullable isprime isprobableprime isvalidascii isvalidjson \
                \isvalidutf8 iszeroornull jarosimilarity jarowinklersimilarity javahash \
                \javahashutf16le json_array_length json_exists json_query json_value \
                \jsonallpaths jsonallpathswithtypes jsonallvalues jsonarraylength \
                \jsondynamicpaths jsondynamicpathswithtypes jsonextract jsonextractarrayraw \
                \jsonextractarrayrawcaseinsensitive jsonextractbool \
                \jsonextractboolcaseinsensitive jsonextractcaseinsensitive jsonextractfloat \
                \jsonextractfloatcaseinsensitive jsonextractint jsonextractintcaseinsensitive \
                \jsonextractkeys jsonextractkeysandvalues \
                \jsonextractkeysandvaluescaseinsensitive jsonextractkeysandvaluesraw \
                \jsonextractkeysandvaluesrawcaseinsensitive jsonextractkeyscaseinsensitive \
                \jsonextractraw jsonextractrawcaseinsensitive jsonextractstring \
                \jsonextractstringcaseinsensitive jsonextractuint \
                \jsonextractuintcaseinsensitive jsonhas jsonkey jsonlength jsonmergepatch \
                \jsonshareddatapaths jsonshareddatapathswithtypes jsontype jumpconsistenthash \
                \kafkamurmurhash keccak256 kostikconsistenthash l1distance l1norm l1normalize \
                \l2distance l2distancetransposed l2distancetransposedquantized l2norm \
                \l2normalize l2squareddistance l2squarednorm last_day lcase lcm least left \
                \leftpad leftpadutf8 leftutf8 length lengthutf8 less lessorequals \
                \levenshteindistance levenshteindistanceutf8 lgamma linfdistance linfnorm \
                \linfnormalize ln locate log log10 log1p log2 logtrace lower lowerutf8 lpad \
                \lpdistance lpnorm lpnormalize ltrim macnumtostring macstringtonum \
                \macstringtooui makedate makedate32 makedatetime makedatetime64 map \
                \map_from_arrays mapadd mapall mapapply mapconcat mapcontains mapcontainskey \
                \mapcontainskeylike mapcontainsvalue mapcontainsvaluelike mapexists \
                \mapextractkeylike mapextractvaluelike mapfilter mapfromarrays mapfromstring \
                \mapkeys mappartialreversesort mappartialsort mappopulateseries mapreversesort \
                \mapsort mapsubtract mapupdate mapvalues match matchcaseinsensitive matchphrase \
                \materialize max2 md4 md5 mergetreepartinfo metrohash64 mgrstogeo microsecond \
                \mid midpoint millisecond min2 minsamplesizecontinous minsamplesizecontinuous \
                \minsamplesizeconversion minus minute mismatches mod modornull modulo \
                \modulolegacy moduloornull moduloorzero month monthname mortondecode \
                \mortonencode multifuzzymatchallindices multifuzzymatchany \
                \multifuzzymatchanyindex multiif multimatchallindices multimatchany \
                \multimatchanyindex multiply multiplydecimal multisearchallpositions \
                \multisearchallpositionscaseinsensitive multisearchallpositionscaseinsensitiveutf8 \
                \multisearchallpositionsutf8 multisearchany multisearchanycaseinsensitive \
                \multisearchanycaseinsensitiveutf8 multisearchanyutf8 multisearchfirstindex \
                \multisearchfirstindexcaseinsensitive multisearchfirstindexcaseinsensitiveutf8 \
                \multisearchfirstindexutf8 multisearchfirstposition \
                \multisearchfirstpositioncaseinsensitive \
                \multisearchfirstpositioncaseinsensitiveutf8 multisearchfirstpositionutf8 \
                \murmurhash2_32 murmurhash2_64 murmurhash3_128 murmurhash3_32 murmurhash3_64 \
                \mvtboundingbox mvtboundingboxmercator mvtencodegeom naivebayesngrams \
                \nanosecond natural_sort_key naturalsortkey negate netloc ngramdistance \
                \ngramdistancecaseinsensitive ngramdistancecaseinsensitiveutf8 ngramdistanceutf8 \
                \ngramminhash ngramminhasharg ngramminhashargcaseinsensitive \
                \ngramminhashargcaseinsensitiveutf8 ngramminhashargutf8 \
                \ngramminhashcaseinsensitive ngramminhashcaseinsensitiveutf8 ngramminhashutf8 \
                \ngrams ngramsearch ngramsearchcaseinsensitive ngramsearchcaseinsensitiveutf8 \
                \ngramsearchutf8 ngramsimhash ngramsimhashcaseinsensitive \
                \ngramsimhashcaseinsensitiveutf8 ngramsimhashutf8 normalizedqueryhash \
                \normalizedqueryhashkeepnames normalizel1 normalizel2 normalizelinf \
                \normalizelp normalizequery normalizequerykeepnames normalizeutf8nfc \
                \normalizeutf8nfd normalizeutf8nfkc normalizeutf8nfkccasefold normalizeutf8nfkd \
                \norml1 norml2 norml2squared normlinf normlp notempty notequals nothas \
                \numericindexedvectorallvaluesum numericindexedvectorbuild \
                \numericindexedvectorcardinality numericindexedvectorgetvalue \
                \numericindexedvectorpointwiseadd numericindexedvectorpointwisedivide \
                \numericindexedvectorpointwiseequal numericindexedvectorpointwisegreater \
                \numericindexedvectorpointwisegreaterequal numericindexedvectorpointwiseless \
                \numericindexedvectorpointwiselessequal numericindexedvectorpointwisemultiply \
                \numericindexedvectorpointwisenotequal numericindexedvectorpointwisesubtract \
                \numericindexedvectorshortdebugstring numericindexedvectortomap \
                \obfuscatequerywithseed octet_length overlay overlayutf8 parsedatetime \
                \parsedatetime32besteffort parsedatetime32besteffortornull \
                \parsedatetime32besteffortorzero parsedatetime64 parsedatetime64besteffort \
                \parsedatetime64besteffortornull parsedatetime64besteffortorzero \
                \parsedatetime64besteffortus parsedatetime64besteffortusornull \
                \parsedatetime64besteffortusorzero parsedatetime64injodasyntax \
                \parsedatetime64injodasyntaxornull parsedatetime64injodasyntaxorzero \
                \parsedatetime64ornull parsedatetime64orzero parsedatetimebesteffort \
                \parsedatetimebesteffortornull parsedatetimebesteffortorzero \
                \parsedatetimebesteffortus parsedatetimebesteffortusornull \
                \parsedatetimebesteffortusorzero parsedatetimeinjodasyntax \
                \parsedatetimeinjodasyntaxornull parsedatetimeinjodasyntaxorzero \
                \parsedatetimeornull parsedatetimeorzero parsequerytojson parsereadablesize \
                \parsereadablesizeornull parsereadablesizeorzero parsetimedelta partitionid path \
                \pathfull perimetercartesian perimeterspherical pg_table_is_visible \
                \pgtableisvisible pi plus pmod pmodornull pointinellipses pointinpolygon \
                \polygonareacartesian polygonareaspherical polygonconvexhullcartesian \
                \polygonperimetercartesian polygonperimeterspherical polygonsdistancecartesian \
                \polygonsdistancespherical polygonsequalscartesian polygonsintersectcartesian \
                \polygonsintersectioncartesian polygonsintersectionspherical \
                \polygonsintersectspherical polygonssymdifferencecartesian \
                \polygonssymdifferencespherical polygonsunioncartesian polygonsunionspherical \
                \polygonswithincartesian polygonswithinspherical port portrfc position \
                \positioncaseinsensitive positioncaseinsensitiveutf8 positionutf8 \
                \positive_modulo positive_modulo_or_null positivemodulo positivemoduloornull \
                \pow power prettyprintjson printf proportionsztest protocol punycodedecode \
                \punycodeencode quantizebfloat16toint8 quarter querystring \
                \querystringandfragment radians randomhadamardtransform range readwkb \
                \readwkblinestring readwkbmultilinestring readwkbmultipoint readwkbmultipolygon \
                \readwkbpoint readwkbpolygon readwkt readwktlinestring readwktmultilinestring \
                \readwktmultipoint readwktmultipolygon readwktpoint readwktpolygon readwktring \
                \regexp_extract regexp_instr regexp_matches regexp_replace regexp_substr \
                \regexpextract regexpinstr regexpposition regexpquotemeta reinterpret \
                \reinterpretasdate reinterpretasdatetime reinterpretasfixedstring \
                \reinterpretasfloat32 reinterpretasfloat64 reinterpretasint128 \
                \reinterpretasint16 reinterpretasint256 reinterpretasint32 \
                \reinterpretasint64 reinterpretasint8 reinterpretasstring reinterpretasuint128 \
                \reinterpretasuint16 reinterpretasuint256 reinterpretasuint32 \
                \reinterpretasuint64 reinterpretasuint8 reinterpretasuuid removeaccentsutf8 \
                \removediacriticsutf8 repeat replace replaceall replaceone replaceregexpall \
                \replaceregexpone replicate reverse reversebyseparator reverseutf8 right \
                \rightpad rightpadutf8 rightutf8 ripemd160 round roundage roundbankers \
                \rounddown roundduration roundtoexp2 rpad rtrim runningconcurrency s2capcontains \
                \s2capunion s2cellsintersect s2getneighbors s2rectadd s2rectcontains \
                \s2rectintersection s2rectunion s2togeo scalarproduct scalarproducttransposed \
                \second seriesdecomposestl seriesoutliersdetecttukey seriesperioddetectfft sha1 \
                \sha224 sha256 sha384 sha512 sha512_256 sigmoid sign simplejsonextractbool \
                \simplejsonextractfloat simplejsonextractint simplejsonextractraw \
                \simplejsonextractstring simplejsonextractuint simplejsonhas sin sinh siphash128 \
                \siphash128keyed siphash128reference siphash128referencekeyed siphash64 \
                \siphash64keyed snowflakeidtodatetime snowflakeidtodatetime64 soundex space \
                \sparsegrams sparsegramshashes sparsegramshashesutf8 sparsegramsutf8 \
                \splitbyalpha splitbychar splitbynonalpha splitbyregexp splitbystring \
                \splitbywhitespace sqid sqiddecode sqidencode sqr sqrt st_asmvtgeom \
                \st_linefromwkb st_mlinefromwkb st_mpointfromwkb st_mpolyfromwkb st_pointfromwkb \
                \st_polyfromwkb startswith startswithcaseinsensitive \
                \startswithcaseinsensitiveutf8 startswithutf8 stem str_to_date str_to_map \
                \stringbytesentropy stringbytesuniq stringjaccardindex stringjaccardindexutf8 \
                \stringtoh3 structuretocapnprotoschema structuretoprotobufschema subbitmap \
                \subdate substr substring substring_index substringindex substringindexutf8 \
                \substringutf8 subtractdays subtracthours subtractinterval subtractmicroseconds \
                \subtractmilliseconds subtractminutes subtractmonths subtractnanoseconds \
                \subtractquarters subtractseconds subtracttupleofintervals subtractweeks \
                \subtractyears svg tan tanh tgamma tid time_bucket timediff timeseriesfromgrid \
                \timeseriesrange timeseriesstoretags timeslot timeslots timestamp timestamp_diff \
                \timestampdiff timezoneof timezoneoffset to_base64 to_days to_unixtime \
                \to_utc_timestamp tobfloat16 tobfloat16ornull tobfloat16orzero tobool todate \
                \todate32 todate32ordefault todate32ornull todate32orzero todateordefault \
                \todateornull todateorzero todatetime todatetime32 todatetime64 \
                \todatetime64ordefault todatetime64ornull todatetime64orzero todatetimeordefault \
                \todatetimeornull todatetimeorzero todayofmonth todayofweek todayofyear \
                \todaysinmonth todayssinceyearzero todecimal128 todecimal128ordefault \
                \todecimal128ornull todecimal128orzero todecimal256 todecimal256ordefault \
                \todecimal256ornull todecimal256orzero todecimal32 todecimal32ordefault \
                \todecimal32ornull todecimal32orzero todecimal64 todecimal64ordefault \
                \todecimal64ornull todecimal64orzero todecimalstring tofixedstring tofloat32 \
                \tofloat32ordefault tofloat32ornull tofloat32orzero tofloat64 tofloat64ordefault \
                \tofloat64ornull tofloat64orzero tohour toint128 toint128ordefault toint128ornull \
                \toint128orzero toint16 toint16ordefault toint16ornull toint16orzero toint256 \
                \toint256ordefault toint256ornull toint256orzero toint32 toint32ordefault \
                \toint32ornull toint32orzero toint64 toint64ordefault toint64ornull \
                \toint64orzero toint8 toint8ordefault toint8ornull toint8orzero tointerval \
                \tointervalday tointervalhour tointervalmicrosecond tointervalmillisecond \
                \tointervalminute tointervalmonth tointervalnanosecond tointervalquarter \
                \tointervalsecond tointervalweek tointervalyear toipv4 toipv4ordefault \
                \toipv4ornull toipv4orzero toipv6 toipv6ordefault toipv6ornull toipv6orzero \
                \toisoweek toisoyear tojsonstring tokenizequery tokens tokensforlikepattern \
                \tolastdayofmonth tolastdayofweek tolowcardinality tomicrosecond tomillisecond \
                \tominute tomodifiedjulianday tomodifiedjuliandayornull tomonday tomonth \
                \tomonthnumsinceepoch tonanosecond tonullable topleveldomain topleveldomainrfc \
                \toquarter torelativedaynum torelativehournum torelativeminutenum \
                \torelativemonthnum torelativequarternum torelativesecondnum torelativeweeknum \
                \torelativeyearnum tosecond tostartofday tostartoffifteenminutes \
                \tostartoffiveminute tostartoffiveminutes tostartofhour tostartofinterval \
                \tostartofisoyear tostartofmicrosecond tostartofmillisecond tostartofminute \
                \tostartofmonth tostartofnanosecond tostartofquarter tostartofsecond \
                \tostartoftenminutes tostartofweek tostartofyear tostring tostringcuttozero \
                \totime totime64 totime64ornull totime64orzero totimeornull totimeorzero \
                \totimewithfixeddate totimezone totypename touint128 touint128ordefault \
                \touint128ornull touint128orzero touint16 touint16ordefault touint16ornull \
                \touint16orzero touint256 touint256ordefault touint256ornull touint256orzero \
                \touint32 touint32ordefault touint32ornull touint32orzero touint64 \
                \touint64ordefault touint64ornull touint64orzero touint8 touint8ordefault \
                \touint8ornull touint8orzero tounixtimestamp tounixtimestamp64micro \
                \tounixtimestamp64milli tounixtimestamp64nano tounixtimestamp64second \
                \toutctimestamp touuid touuidordefault touuidornull touuidorzero tovalidutf8 \
                \toweek toyear toyearnumsinceepoch toyearweek toyyyymm toyyyymmdd \
                \toyyyymmddhhmmss transform translate translateutf8 trim trimboth trimleft \
                \trimright trunc truncate trybase32decode trybase58decode trybase64decode \
                \trybase64urldecode trydecrypt tryidnaencode trypunycodedecode tumble tumbleend \
                \tumblestart tuple tupleconcat tupledivide tupledividebynumber tupleelement \
                \tuplehammingdistance tupleintdiv tupleintdivbynumber tupleintdivorzero \
                \tupleintdivorzerobynumber tupleminus tuplemodulo tuplemodulobynumber \
                \tuplemultiply tuplemultiplybynumber tuplenames tuplenegate tupleplus \
                \tuplepositivemodulobynumber tupletonamevaluepairs ucase ulidstringtodatetime \
                \unbin unhex uniqthetaintersect uniqthetanot uniqthetaunion upper upperutf8 \
                \urlhash urlhierarchy urlpathhierarchy utmtogeo uuidnumtostring uuidstringtonum \
                \uuidtonum uuidv7todatetime variantelement varianttype vectordifference \
                \vectorsum visiblewidth visitparamextractbool visitparamextractfloat \
                \visitparamextractint visitparamextractraw visitparamextractstring \
                \visitparamextractuint visitparamhas week width_bucket widthbucket windowid wkb \
                \wkt wordshingleminhash wordshingleminhasharg \
                \wordshingleminhashargcaseinsensitive wordshingleminhashargcaseinsensitiveutf8 \
                \wordshingleminhashargutf8 wordshingleminhashcaseinsensitive \
                \wordshingleminhashcaseinsensitiveutf8 wordshingleminhashutf8 wordshinglesimhash \
                \wordshinglesimhashcaseinsensitive wordshinglesimhashcaseinsensitiveutf8 \
                \wordshinglesimhashutf8 wyhash64 xor xxh3 xxh3_128 xxhash32 xxhash64 \
                \xxhash64spark yandexconsistenthash year yearweek yyyymmddhhmmsstodatetime \
                \yyyymmddhhmmsstodatetime64 yyyymmddtodate yyyymmddtodate32"
        , catVolatileReadOnly =
            wordsSet
                "authenticateduser authuser blocknumber blockserializedsize blocksize buildid \
                \connection_id connectionid curdate current_database current_date \
                \current_query_id current_schemas current_timestamp current_user currentdatabase \
                \currenthandler currentprofiles currentqueryid currentrequesturl currentroles \
                \currentschemas currentuser database datetimetouuidv7 defaultprofiles \
                \defaultroles displayname dumpcolumnstructure enabledprofiles enabledroles \
                \filesystemavailable filesystemcapacity filesystemunreserved fqdn fullhostname \
                \fuzzbits generaterandomstructure generateserialid generatesnowflakeid \
                \generateulid generateuuidv4 generateuuidv7 getclienthttpheader getmacro \
                \getmergetreesetting getoskernelversion getserverport getserversetting \
                \getsetting getsettingordefault hostname initial_query_id \
                \initial_query_start_time initialqueryid initialquerystarttime isconstant \
                \localtime localtimestamp lowcardinalityindices lowcardinalitykeys now now64 \
                \nowinblock nowinblock64 obfuscatequery pg_get_userbyid pggetuserbyid query_id \
                \queryid rand rand32 rand64 randbernoulli randbinomial randcanonical \
                \randchisquared randconstant randexponential randfisherf randlognormal \
                \randnegativebinomial randnormal randpoisson randstudentt randuniform \
                \randomfixedstring randomprintableascii randomstring randomstringutf8 \
                \revision rownumberinallblocks rownumberinblock schema servertimezone serveruuid \
                \session_user shardcount shardnum showcertificate tcpport timezone \
                \tocolumntypename today transactionid uptime user utc_timestamp utctimestamp \
                \version yesterday zookeepersessionuptime"
        , catSequence = Set.empty
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator =
            wordsSet
                "dictionary generaterandom generateseries generate_series input loop merge null \
                \numbers numbers_mt primes sqlstandardvalues unnest values view viewifpermitted \
                \zeros zeros_mt"
        , catExternalIO =
            wordsSet
                "arrowflight azureblobstorage azureblobstoragecluster bigquery \
                \catboostevaluate cluster clusterallreplicas cosn dicthas dictisin \
                \executable file filecluster filesystem format fuzzjson fuzzquery gcs \
                \hascolumnintable hdfs hdfscluster hive hudi hudicluster iceberg \
                \icebergazure icebergazurecluster icebergcluster iceberghdfs \
                \iceberghdfscluster iceberglocal iceberglocalcluster icebergs3 icebergs3cluster \
                \jdbc mongodb mysql odbc oss paimon paimonazure paimonazurecluster paimoncluster \
                \paimonhdfs paimonhdfscluster paimonlocal paimons3 paimons3cluster postgresql \
                \prometheusquery prometheusqueryrange redis remote remotesecure s3 s3cluster \
                \sqlite url urlcluster ytsaurus"
        , catExternalIOPrefixes = ["ai", "dictget", "joinget"]
        , catVolatileReadOnlyPrefixes = []
        , catSessionEffect = wordsSet "arrayjoin sleep sleepeachrow throwif aggthrow"
        , catAggregateFuncs = sharedAnsiAggFuncs
        , catWindowFuncs = sharedAnsiWindowFuncs <> wordsSet "denserank laginframe leadinframe percentrank"
        , catAggregateCombinatorBases =
            wordsSet
                "analysisofvariance anova any any_respect_nulls any_value \
                \any_value_respect_nulls anyheavy anylast anylast_respect_nulls \
                \anylastrespectnulls anyrespectnulls anyvaluerespectnulls approx_top_count \
                \approx_top_k approx_top_sum argandmax argandmin argmax argmin array_agg \
                \array_concat_agg avg avgweighted bit_and bit_or bit_xor boundingratio \
                \categoricalinformationvalue contingency corr corrmatrix corrstable count \
                \covar_pop covar_samp covarpop covarpopmatrix covarpopstable covarsamp \
                \covarsampmatrix covarsampstable cramersv cramersvbiascorrected cume_dist \
                \deltasum deltasumtimestamp dense_rank denserank distinctdynamictypes \
                \distinctjsonpaths distinctjsonpathsandtypes entropy estimatecompressionratio \
                \exponentialmovingaverage exponentialtimedecayedavg exponentialtimedecayedcount \
                \exponentialtimedecayedmax exponentialtimedecayedsum first_value \
                \first_value_respect_nulls firstvaluerespectnulls flamegraph gini group_concat \
                \grouparray grouparrayinsertat grouparrayintersect grouparraylast \
                \grouparraymovingavg grouparraymovingsum grouparraysample grouparraysorted \
                \groupbitand groupbitmap groupbitmapand groupbitmapor groupbitmapxor \
                \groupbitor groupbitxor groupconcat groupformat groupnumericindexedvector \
                \groupuniqarray histogram intervallengthsum kolmogorovsmirnovtest kurtpop \
                \kurtsamp lag laginframe largesttrianglethreebuckets last_value \
                \last_value_respect_nulls lastvaluerespectnulls lead leadinframe lttb \
                \mannwhitneyutest max max_by maxintersections maxintersectionsposition \
                \maxmappedarrays meanztest median medianbfloat16 medianbfloat16weighted \
                \mediandd mediandeterministic medianexact medianexacthigh medianexactlow \
                \medianexactweighted medianexactweightedinterpolated mediangk \
                \medianinterpolatedweighted mediantdigest mediantdigestweighted mediantiming \
                \mediantimingweighted mergedjsonpatch min min_by minmappedarrays mvtencode \
                \nonnegativederivative nothing nothingnull nothinguint64 nth_value ntile \
                \percent_rank percentrank quantile quantilebfloat16 quantilebfloat16weighted \
                \quantiledd quantiledeterministic quantileexact quantileexactexclusive \
                \quantileexacthigh quantileexactinclusive quantileexactlow quantileexactweighted \
                \quantileexactweightedinterpolated quantilegk quantileinterpolatedweighted \
                \quantileprometheushistogram quantiles quantilesbfloat16 \
                \quantilesbfloat16weighted quantiletdigest quantiletdigestweighted \
                \quantiletiming quantiletimingweighted rank rankcorr retention row_number \
                \sequencecount sequencematch sequencematchevents sequencenextnode \
                \simplelinearregression singlevalueornull skewpop skewsamp sparkbar st_asmvt \
                \std stddev stddev_pop stddev_samp stddevpop stddevpopstable stddevsamp \
                \stddevsampstable stochasticlinearregression stochasticlogisticregression \
                \string_agg studentttest studentttestonesample sum sumcount sumkahan \
                \summapfiltered summapfilteredwithoverflow summappedarrays summapwithoverflow \
                \sumwithoverflow theilsu topk topkweighted uniq uniqcombined uniqcombined64 \
                \uniqexact uniqhll12 uniqtheta uniqupto var_pop var_samp varpop varpopstable \
                \varsamp varsampstable welchttest windowfunnel"
        , catSupportsAggregateCombinators = True
        , catCaseSensitiveQuotedBuiltin = False
        }
