-- | MySQL 8.4 and MariaDB 11.4 builtin catalogs.
module Occam.Parser.Builtins.MySQL (
    mariadbBuiltins,
    mysqlBuiltins,
) where

import Data.ByteString (ByteString)
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Parser.Builtins.Core (BuiltinCatalog (..), wordsSet)
import Occam.Parser.Builtins.Shared (
    sharedAnsiAggFuncs,
    sharedAnsiPureFuncs,
    sharedAnsiWindowFuncs,
 )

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
            \last_day locate log2 make_set makedate maketime md5 median microsecond mid minute month \
            \monthname name_const nullif oct ord period_add period_diff point polygon quarter \
            \quote regexp_instr regexp_like regexp_replace regexp_substr reverse right row rpad \
            \rtrim sec_to_time second sha sha1 sha2 soundex space sqrt srid st_asbinary \
            \st_astext st_buffer st_contains st_convexhull st_crosses st_difference \
            \st_disjoint st_distance st_envelope st_equals st_geomfromtext st_geomfromwkb \
            \st_intersection st_intersects st_isclosed st_isempty st_issimple st_isvalid \
            \st_length st_numgeometries st_numinteriorrings st_overlaps st_relate st_srid \
            \st_symdifference st_touches st_union st_within std str_to_date strcmp subdate \
            \substring_index subtime time time_format time_to_sec timediff timestamp \
            \timestampadd timestampdiff to_base64 to_days to_seconds ucase uncompress \
            \uncompressed_length unhex updatexml vector week weekday weekofyear weight_string \
            \year yearweek"

mysqlSharedAggFuncs :: Set ByteString
mysqlSharedAggFuncs =
    sharedAnsiAggFuncs <> wordsSet "group_concat median std"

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
        , catAggregateFuncs = mysqlSharedAggFuncs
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
        , catAggregateFuncs = mysqlSharedAggFuncs
        , catWindowFuncs = sharedAnsiWindowFuncs
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = False
        }
