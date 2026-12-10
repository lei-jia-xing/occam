-- | PostgreSQL 18 builtin catalog.
module Occam.Parser.Builtins.PostgreSQL (postgresqlBuiltins) where

import Data.Set qualified as Set
import Occam.Parser.Builtins.Core (BuiltinCatalog (..), wordsSet)
import Occam.Parser.Builtins.Shared (
    sharedAnsiAggFuncs,
    sharedAnsiPureFuncs,
    sharedAnsiWindowFuncs,
 )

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
