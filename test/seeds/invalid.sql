-- Client directive negatives
-- @case: invalid_mysql_delimiter_no_space
-- @dialects: mysql,mariadb
-- @units: sql=;
DELIMITER;

-- DDL negatives
-- @case: invalid_mysql_alter_drop_key_primary_key
-- @dialects: mysql,mariadb
-- @units: sql=;
ALTER TABLE seed_invalid_t DROP KEY PRIMARY KEY;

-- @case: invalid_mysql_trigger_event_select
-- @dialects: mysql,mariadb
-- @units: sql=;
CREATE TRIGGER seed_invalid_tr
BEFORE SELECT ON seed_invalid_t
FOR EACH ROW SET @x = 1;

-- @case: invalid_postgresql_routine_missing_body
-- @dialects: postgresql
-- @units: sql=;
CREATE FUNCTION seed_invalid_fn() RETURNS int AS;

-- @case: invalid_clickhouse_drop_materialized_view
-- @dialects: clickhouse
-- @units: sql=;
DROP MATERIALIZED VIEW seed_invalid_mv;

-- DML negatives
-- @case: invalid_sqlite_delete_using
-- @dialects: sqlite
-- @units: sql=;
DELETE FROM seed_invalid_a
USING seed_invalid_b
WHERE seed_invalid_a.id = seed_invalid_b.id;

-- @case: invalid_mysql_insert_returning
-- @dialects: mysql
-- @units: sql=;
INSERT INTO seed_invalid_ret (id) VALUES (1) RETURNING id;

-- Transaction negatives
-- @case: invalid_postgresql_begin_foobar
-- @dialects: postgresql
-- @units: sql=;
BEGIN FOOBAR;

-- @case: invalid_duckdb_savepoint
-- @dialects: duckdb
-- @units: sql=;
SAVEPOINT seed_invalid_sp;

-- Join, locking, and DDL negative cases
-- @case: invalid_natural_join_on
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT t.a FROM (SELECT 1 AS a) AS t NATURAL JOIN (SELECT 1 AS a) AS u ON t.a = u.a;

-- @case: invalid_natural_join_using
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT t.a FROM (SELECT 1 AS a) AS t NATURAL LEFT JOIN (SELECT 1 AS a) AS u USING (a);

-- @case: invalid_for_update_non_locking
-- @dialects: sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT 1 FOR UPDATE;

-- @case: invalid_postgresql_temp_policy
-- @dialects: postgresql
-- @units: sql=;
CREATE TEMP POLICY seed_invalid_pol ON seed_invalid_t;

-- @case: invalid_postgresql_alter_rename_multi
-- @dialects: postgresql
-- @units: sql=;
ALTER TABLE seed_invalid_t RENAME TO seed_invalid_u, ADD COLUMN c INT;

-- @case: invalid_sqlite_within_group
-- @dialects: sqlite,mysql,mariadb
-- @units: sql=;
SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY a) FROM seed_invalid_t;

-- @case: invalid_cross_join_on
-- @dialects: postgresql,duckdb,clickhouse
-- @units: sql=;
SELECT t.a FROM t CROSS JOIN u ON t.a = u.a;

-- Phase 4 dialect isolation negatives
-- @case: invalid_star_exclude_non_duckdb
-- @dialects: postgresql,mysql,mariadb,sqlite,clickhouse
-- @units: sql=;
SELECT * EXCLUDE (a) FROM t;

-- @case: invalid_star_except_non_clickhouse
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb
-- @units: sql=;
SELECT * EXCEPT (a) FROM t;

-- @case: invalid_limit_by_after_limit
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT a FROM t LIMIT 5 LIMIT 2 BY a;

-- @case: invalid_with_totals_non_clickhouse
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb
-- @units: sql=;
SELECT count(*) FROM t GROUP BY a WITH TOTALS;

-- @case: invalid_generated_row_start_non_mariadb
-- @dialects: postgresql,mysql,sqlite,duckdb,clickhouse
-- @units: sql=;
CREATE TABLE t_bad_row (id INT, s TIMESTAMP(6) GENERATED ALWAYS AS ROW START);

-- @case: invalid_interval_unit_pg_sqlite
-- @dialects: postgresql,sqlite
-- @units: sql=;
SELECT INTERVAL 1 DAY;

-- @case: invalid_vacuum_empty_parens
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
VACUUM () t;

-- @case: invalid_list_comp_non_duckdb
-- @dialects: postgresql,mysql,mariadb,clickhouse
-- @units: sql=;
SELECT [x + 1 FOR x IN xs];

-- Phase 3 special built-in & transaction negatives
-- @case: invalid_normalize_bad_form
-- @dialects: postgresql
-- @units: sql=;
SELECT NORMALIZE(s, BAD_FORM) FROM t;

-- @case: invalid_treat_comma_pg_duckdb
-- @dialects: postgresql,duckdb
-- @units: sql=;
SELECT TREAT(x, INT) FROM t;

-- @case: invalid_extract_numeric_field
-- @dialects: postgresql,mysql,mariadb,duckdb,clickhouse
-- @units: sql=;
SELECT EXTRACT(123 FROM d) FROM t;

-- @case: invalid_extract_string_field_mysql_ch
-- @dialects: mysql,mariadb,clickhouse
-- @units: sql=;
SELECT EXTRACT('YEAR' FROM d) FROM t;

-- @case: invalid_substring_similar_no_escape
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT SUBSTRING(s SIMILAR 'a%') FROM t;

-- @case: invalid_substring_for_only_mysql_ch_sq
-- @dialects: mysql,mariadb,sqlite,clickhouse
-- @units: sql=;
SELECT SUBSTRING(s FOR 2) FROM t;

-- @case: invalid_trim_empty_pg_dk_my_ma_ch
-- @dialects: postgresql,mysql,mariadb,duckdb,clickhouse
-- @units: sql=;
SELECT TRIM() FROM t;

-- @case: invalid_trim_comma_from_mysql_ch
-- @dialects: mysql,mariadb,sqlite,clickhouse
-- @units: sql=;
SELECT TRIM(LEADING FROM s, 'x') FROM t;

-- @case: invalid_overlay_no_placing_duckdb
-- @dialects: duckdb
-- @units: sql=;
SELECT OVERLAY(s, 'y', 2) FROM t;

-- @case: invalid_position_comma_pg_dk_my_ma
-- @dialects: postgresql,mysql,mariadb,duckdb
-- @units: sql=;
SELECT POSITION('a', s) FROM t;

-- @case: invalid_xmlserialize_dangling_no
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT XMLSERIALIZE(DOCUMENT s AS text NO) FROM t;

-- @case: invalid_xmltable_not_null_null
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT PATH 'c' NOT NULL NULL) AS xt;

-- @case: invalid_json_object_empty_on_null
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT JSON_OBJECT(NULL ON NULL) FROM t;

-- @case: invalid_json_object_mixed_value_bare
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT JSON_OBJECT('k' VALUE v, 'x') FROM t;

-- @case: invalid_json_exists_wrapper
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT JSON_EXISTS(doc, '$.a' WITH WRAPPER) FROM t;

-- @case: invalid_json_exists_returning
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT JSON_EXISTS(doc, '$.a' RETURNING INT) FROM t;

-- @case: invalid_json_value_extra_comma_pg_mysql
-- @dialects: postgresql,mysql
-- @units: sql=;
SELECT JSON_VALUE(doc, '$.a', 1) FROM t;

-- @case: invalid_json_value_empty_behavior_mysql
-- @dialects: mysql
-- @units: sql=;
SELECT JSON_VALUE(doc, '$.a' EMPTY ON ERROR) FROM t;

-- @case: invalid_json_objectagg_comma_pg
-- @dialects: postgresql
-- @units: sql=;
SELECT JSON_OBJECTAGG(k, v) FROM t;

-- @case: invalid_json_arrayagg_order_by_mysql_ch
-- @dialects: mysql,clickhouse
-- @units: sql=;
SELECT JSON_ARRAYAGG(v ORDER BY v) FROM t;

-- @case: invalid_json_arrayagg_empty_pg_my_ma
-- @dialects: postgresql,mysql,mariadb
-- @units: sql=;
SELECT JSON_ARRAYAGG() FROM t;

-- @case: invalid_json_scalar_returning
-- @dialects: postgresql,mysql,mariadb,sqlite,duckdb,clickhouse
-- @units: sql=;
SELECT JSON_SCALAR(1 RETURNING INT) FROM t;

-- @case: invalid_tx_start_sqlite
-- @dialects: sqlite
-- @units: sql=;
START TRANSACTION;

-- @case: invalid_tx_chain_duckdb_sqlite_ch
-- @dialects: duckdb,sqlite,clickhouse
-- @units: sql=;
COMMIT AND CHAIN;


-- @case: invalid_pg_duck_extract_reserved_time
-- @dialects: postgresql,duckdb,mysql,mariadb,clickhouse
-- @units: sql=;
SELECT EXTRACT(TIME FROM d) FROM t;

-- @case: invalid_my_ma_ch_extract_foo
-- @dialects: mysql,mariadb,clickhouse
-- @units: sql=;
SELECT EXTRACT(FOO FROM d) FROM t;

-- @case: invalid_substring_for_from_my_ma_ch
-- @dialects: mysql,mariadb,clickhouse
-- @units: sql=;
SELECT SUBSTRING(s FOR 2 FROM 1) FROM t;

-- @case: invalid_substring_comma_distinct_non_ch
-- @dialects: postgresql,duckdb,mysql,mariadb
-- @units: sql=;
SELECT SUBSTRING(DISTINCT s, 1) FROM t;

-- @case: invalid_trim_comma_distinct_non_ch
-- @dialects: postgresql,duckdb,mysql,mariadb
-- @units: sql=;
SELECT TRIM(DISTINCT s) FROM t;

-- @case: invalid_trim_multi_after_from_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
SELECT TRIM(LEADING 'x' FROM s, 'y') FROM t;

-- @case: invalid_overlay_order_by_non_sqlite
-- @dialects: postgresql,duckdb,mysql,mariadb,clickhouse
-- @units: sql=;
SELECT OVERLAY(s, 'y', 2 ORDER BY s) FROM t;

-- @case: invalid_position_compare_in_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
SELECT POSITION(a = 1 IN s) FROM t;

-- @case: invalid_call_distinct_abs_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
SELECT ABS(DISTINCT a) FROM t;

-- @case: invalid_call_all_lower_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
SELECT LOWER(ALL s) FROM t;

-- @case: invalid_xmltable_missing_columns_pg
-- @dialects: postgresql
-- @units: sql=;
SELECT * FROM XMLTABLE('//a' PASSING doc) AS xt;

-- @case: invalid_xmltable_conflicting_null_pg
-- @dialects: postgresql
-- @units: sql=;
SELECT * FROM XMLTABLE('//a' PASSING doc COLUMNS c INT NOT NULL NULL) AS xt;

-- @case: invalid_json_value_returning_int_mysql
-- @dialects: mysql
-- @units: sql=;
SELECT JSON_VALUE(doc, '$.a' RETURNING INT) FROM t;

-- @case: invalid_json_value_behavior_order_pg_mysql
-- @dialects: postgresql,mysql
-- @units: sql=;
SELECT JSON_VALUE(doc, '$.a' ERROR ON ERROR NULL ON EMPTY) FROM t;

-- @case: invalid_json_value_duplicate_empty_pg_mysql
-- @dialects: postgresql,mysql
-- @units: sql=;
SELECT JSON_VALUE(doc, '$.a' NULL ON EMPTY DEFAULT 0 ON EMPTY) FROM t;

-- @case: invalid_json_arrayagg_all_mariadb
-- @dialects: mariadb
-- @units: sql=;
SELECT JSON_ARRAYAGG(ALL v) FROM t;

-- @case: invalid_json_arrayagg_distinct_mysql
-- @dialects: mysql
-- @units: sql=;
SELECT JSON_ARRAYAGG(DISTINCT v) FROM t;

-- @case: invalid_json_table_bare_path_pg_my_ma
-- @dialects: postgresql,mysql,mariadb
-- @units: sql=;
SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT '$.a')) AS jt;

-- @case: invalid_json_table_exists_empty_pg_ma
-- @dialects: postgresql,mariadb
-- @units: sql=;
SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT EXISTS PATH '$.a' NULL ON EMPTY)) AS jt;

-- @case: invalid_json_table_top_level_error_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
SELECT * FROM JSON_TABLE(doc, '$' COLUMNS (a INT PATH '$.a') ERROR ON ERROR) AS jt;

-- @case: invalid_release_without_savepoint_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
RELEASE sp;

-- @case: invalid_start_tx_conflicting_modes_my_ma
-- @dialects: mysql,mariadb
-- @units: sql=;
START TRANSACTION READ ONLY, READ WRITE;

-- @case: invalid_set_global_transaction_pg
-- @dialects: postgresql
-- @units: sql=;
SET GLOBAL TRANSACTION READ ONLY;

-- @case: invalid_pg_create_type_ine
-- @dialects: postgresql
-- @units: sql=;
CREATE TYPE IF NOT EXISTS t1 AS ENUM ('a');

-- @case: invalid_pg_alter_type_if_exists
-- @dialects: postgresql
-- @units: sql=;
ALTER TYPE IF EXISTS mood ADD VALUE 'c';

-- @case: invalid_pg_create_domain_not_valid
-- @dialects: postgresql
-- @units: sql=;
CREATE DOMAIN d1 AS INT CHECK (VALUE > 0) NOT VALID;

-- @case: invalid_pg_alter_stats_if_exists_rename
-- @dialects: postgresql
-- @units: sql=;
ALTER STATISTICS IF EXISTS s1 RENAME TO s2;

-- @case: invalid_pg_set_global
-- @dialects: postgresql
-- @units: sql=;
SET GLOBAL x = 1;

-- @case: invalid_duckdb_set_on
-- @dialects: duckdb
-- @units: sql=;
SET x = ON;

-- @case: invalid_mysql_group_concat_limit
-- @dialects: mysql
-- @units: sql=;
SELECT GROUP_CONCAT(a ORDER BY a LIMIT 2) FROM t;

-- @case: invalid_mysql_family_group_concat_sep_null
-- @dialects: mysql,mariadb
-- @units: sql=;
SELECT GROUP_CONCAT(a SEPARATOR NULL) FROM t;

-- @case: invalid_mariadb_group_concat_limit_before_sep
-- @dialects: mariadb
-- @units: sql=;
SELECT GROUP_CONCAT(a LIMIT 2 SEPARATOR ',') FROM t;

-- @case: invalid_clickhouse_set_session
-- @dialects: clickhouse
-- @units: sql=;
SET SESSION x = 1;

-- @case: invalid_clickhouse_duckdb_extract_over
-- @dialects: clickhouse,duckdb
-- @units: sql=;
SELECT EXTRACT(DAY FROM d) OVER () FROM t;

-- @case: invalid_duckdb_create_type_replace_if_not_exists
-- @dialects: duckdb
-- @units: sql=;
CREATE OR REPLACE TYPE IF NOT EXISTS t1 AS ENUM ('a');

-- @case: invalid_pg_set_null
-- @dialects: postgresql
-- @units: sql=;
SET x = NULL;

-- @case: invalid_clickhouse_set_ident
-- @dialects: clickhouse
-- @units: sql=;
SET x = foo;
