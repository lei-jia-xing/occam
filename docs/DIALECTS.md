# Dialect Semantic Coverage

Occam supports six explicit DBMS dialects (`occam --list-dialects`): `postgresql`, `mysql`, `mariadb`, `sqlite`, `duckdb`, and `clickhouse`. All lexing, statement splitting, parsing, semantic fact extraction, exact-span edit generation, and column IR assembly run natively in the pure-Haskell frontend (`Occam.Frontend.*`). See [Frontend Grammar](FRONTEND_GRAMMAR.md).

**Syntax accepted**, **modeled dependency effects**, and **opaque effects** are distinct outcomes: parser acceptance does not prove that a target DBMS accepts the SQL or that every semantic effect is modeled. Statement-local syntax errors retain their source units and emit `SyntaxErrorBarrier`; invalid UTF-8 and range invariant failures are reported separately as typed `ParserError` values.

---

## 1. Supported Dialects

Recognized AST paths share named table/view/index/trigger/sequence/type/schema definitions, drops, selected column/constraint alterations and renames, DML targets, query sources, lexical CTE/alias scopes, and transaction/session facts. These form a conservative dependency model, not a SQL interpreter.

| Dialects | Shared paths & dialect specializations |
| :--- | :--- |
| `postgresql` | Quoted/unquoted identifier rules, search paths, table-target `SELECT INTO`, transaction/savepoint snapshots, inheritance/partitions, `TABLE t`, `CREATE STATISTICS`, policy/rule DDL, `COMMENT ON` (relation/schema scoped), `VACUUM` options, `REINDEX`, and provable `pg_catalog` sequence calls. |
| `mysql`, `mariadb` | Configurable `lower_case_table_names` for relation/namespace parts; multi-table `UPDATE`/`DELETE` targets; `DO` statements & `INTERVAL <expr> <unit>`; implicit DDL commits (`DROP TEMPORARY TABLE/SEQUENCE` do not commit whereas `CREATE TEMPORARY SEQUENCE` does); `USE`-scoped `TEMPORARY` namespaces (`d.t` shadows perm `d.t`); divergent `RENAME TABLE` vs `ALTER TABLE RENAME` temporary-shadow resolution (`MySQL` vs `MariaDB`); optionless `CREATE DATABASE` and one-level `USE`; distinct `mysql` vs `mariadb` capabilities (`RETURNING`, `CREATE SEQUENCE`, `LATERAL`, `PREPARE ... FROM`, MariaDB `GENERATED ALWAYS AS ROW START/END`). |
| `sqlite`, `duckdb` | ASCII-only/insensitive identifier matching and CTAS snapshots; SQLite permanent views ignoring `TEMP` shadows, `PRAGMA foreign_keys` (no-op in active transactions) / inert storage pragmas, `REINDEX`, and virtual-table shadow edges (`_segdir`, `_content`); DuckDB two-part `USE catalog.schema`, `PIVOT`, `QUALIFY`, `CREATE MACRO`, `* EXCLUDE`/`* REPLACE`, list comprehensions, `SUMMARIZE`/`DESCRIBE`, `VACUUM` options, `BeginError` nested transactions, non-transactional `nextval`/`currval`, and dynamic view resolution across `DROP TABLE`. |
| `clickhouse` | Shared named DDL/DML/query extraction with case-preserving identifiers and one-level database namespaces, `PREWHERE`/`ARRAY JOIN`/`SETTINGS`/`WITH TOTALS`/`LIMIT BY`/`FORMAT`/`OPTIMIZE TABLE`, `* EXCEPT`/`* REPLACE`, `MATERIALIZED`/`ALIAS` generated columns, `TTL ... INTERVAL`, `EXCHANGE TABLES`, `EXISTS`, `DROP DICTIONARY ... ON CLUSTER`, relation-scoped `ALTER TABLE ... UPDATE/DELETE` (including trailing `SETTINGS`), relation-scoped `DETACH`/`ATTACH TABLE`, `DROP TEMPORARY TABLE/VIEW`, `CREATE DATABASE`, and `ENGINE` support. Persistent `CREATE VIEW ... TO` routing and partition/overwrite effects remain fenced (`WriteThroughViewBarrier` / relation barriers). |

---

## 2. Modeled Dependency Semantics

- **Whole-row & `TABLE` queries**: `TABLE t`, `(TABLE t)`, nested/CTE/set-operation `TABLE` bodies, `CREATE TABLE copied AS TABLE t`, and `SELECT *` / `t.*` retain whole-row dependencies even alongside explicit predicates or ordering, without over-expanding unrelated qualified sources.
- **SQLite generated columns**: reads follow generated-expression inputs transitively, so updates to a source column stay in a slice even when only a generated column is selected. Column add, drop, and rename maintain the lineage. This is read dependency tracking, not a model of every constraint or trigger effect of a generated value.
- **Snapshots & materialized views**:
  - Direct standalone `SELECT a INTO copied FROM src` creates a snapshot on PostgreSQL (procedural variables, nested/set-operation `INTO`, and other dialects remain opaque).
  - `CREATE TABLE ... AS ... WITH NO DATA` binds source schema without consuming source rows.
  - CTAS and materialized-view reads/writes do not follow later base-table mutations; ordinary views remain live. `REFRESH MATERIALIZED VIEW` explicitly reads recorded sources, distinguishing `WITH DATA` from `WITH NO DATA`.
- **SQLite UPSERT**: an INSERT with `ON CONFLICT ... DO UPDATE` records both a possible insert and a possible filtered update under the same statement. Only assignment targets from update arms are update columns; inserted columns and a lone `DO NOTHING` arm do not imply an update. The possible update uses the ordinary UPDATE trigger and foreign-key action analysis; the analyzer does not predict row conflicts.
- **SQLite REPLACE**: explicit `REPLACE` and `INSERT OR REPLACE` record a possible conflict delete before the insert, including foreign-key actions when enabled. The replaced table's DELETE triggers are possible unless `recursive_triggers` is known to be off; child cascade triggers are independent of that switch. Assignments to `recursive_triggers` retain their existing fence. This does not infer conflict policies from constraint declarations or model `UPDATE OR REPLACE`.
- **SQLite DROP TABLE**: with foreign keys enabled, the implicit delete records child writes for supported referential actions. The dropped table's SQL triggers are removed before those actions; cascaded child triggers can still run. Reachable `RESTRICT` and `NO ACTION` checks remain fenced because success depends on live rows and deferral. With enforcement disabled, no child writes are inferred.
- **Schema & namespace moves**: `ALTER VIEW s.v SET SCHEMA dest` preserves lineage at the new name; unqualified renames retain the resolved source schema. Schema-owned definitions, namespace switches, and moves retain schema-generation dependencies. Ambiguous mutation targets are fenced rather than mutating every possible match.
- **Partitioning & inheritance**: `PARTITION OF` / `INHERITS` parents, `ATTACH` / `DETACH PARTITION`, and `ONLY`-aware parent/child reads and writes are modeled.
- **Session & storage settings**:
  - Scoped `foreign_key_checks` assignments (`bare` / `SESSION` / `GLOBAL` / `@@`; `@user` variables and foreign qualifiers still fence).
  - SQLite `PRAGMA foreign_keys` and inert storage pragmas (`journal_mode`, `synchronous`, `cache_size`, `page_size`); assignments to `recursive_triggers` and `temp_store` fence. An unrecognized schema qualifier on `foreign_keys` is fenced rather than interpreted as a session change.
  - **Views & temporary shadowing**: `postgresql` models OID-bound views (`semViewsBoundToRelations = True`, so `RESTRICT` rejects drops and `CASCADE` drops dependent views), whereas `sqlite`, `duckdb`, `mysql`, `mariadb`, and `clickhouse` model name-bound views (`semViewsBoundToRelations = False`, allowing `DROP TABLE` unshadowing and late binding). `sqlite` permanent views ignore `TEMP` shadows (`semPermViewIgnoresTemp = True`); `mysql`/`mariadb` scope `TEMPORARY` tables by active database (`semTempInNamespace = True`) while `mysql` `RENAME TABLE` skips shadowing `TEMPORARY` tables (`RenamePermanentRelation`) and `mariadb` `RENAME TABLE` renames them (`RenameRelation`).
- **Routines & sequences**:
  - Unproved scalar routines and deferred stored expressions (including sequence defaults) fence conservatively across all dialects while preserving argument column reads. SQLite connection-state functions (`changes()`, `total_changes()`, `last_insert_rowid()`) and direct references to its implicitly maintained `sqlite_sequence` table also fence.
  - MySQL/MariaDB index length prefixes (`b(1)`) are recognized structurally in key position as first-class AST nodes.
  - Non-transactional sequence advances (`PostgreSQL` `pg_catalog.nextval`/`setval`/`currval`, `DuckDB` `nextval`/`currval`, `MariaDB` `NEXTVAL`/`NEXT VALUE FOR`) preserve `sequenceNonTxWrites` across `ROLLBACK` / `ROLLBACK TO SAVEPOINT` without globally fencing unrelated tables when the sequence exists in the catalog; unresolved sequence targets inside active transactions, unqualified/custom calls, dynamic targets, and `lastval` still fence conservatively.
  - Declarative built-in function modeling (`Occam.Parser.Builtins`) classifies built-ins per dialect (`FnPureDeterministic`, `FnVolatileReadOnly`, `FnSequence`, `FnTableGenerator`, `FnExternalIO`, `FnSessionEffect`), eliminating spurious `UnknownStatementBarrier` fences for modeled built-ins while conservatively fencing external I/O, session mutators, and user-defined routines.
  - **Semantic invariant & scoped barriers**: `Native` constructs emit exact catalog/relation/schema effects with zero global fence; modeled `ParseOnly` / metadata statements (`CREATE`/`DROP POLICY`, `DROP RULE`, `COMMENT ON` table/view/column/trigger/policy/rule/constraint/schema, table `VACUUM` without `INTO`, `REINDEX TABLE`, `EXCHANGE TABLES`, `DESCRIBE`/`SUMMARIZE`, `EXISTS`, `DO expr`) emit `ReadSchema`/relation ops and the narrowest sound barrier scope (`RelationScope` or `SchemaScope`), while `Unsupported` constructs reject at parse time and unmodeled `SET`/`RESET` retain `UnknownSessionEffectBarrier`.
  - Any script containing routine DDL or a parse error stays fenced.
- **Live multi-engine verification**: [SemanticAlignmentChecks.hs](../test/SemanticAlignmentChecks.hs) verifies dependency-slicing and semantic facts against in-process SQLite 3 and DuckDB 1.5.5, PostgreSQL 18 policy checks, live `mysqld` 8.4.11, live `mariadbd` 11.4.13, and live `clickhouse local` 26.8.7.19-lts inside `nix develop .#syntax`.

---

## 3. Explicit Opaque & Parser Boundaries

Unknown global effects establish a persistent fence (see [Architecture](ARCHITECTURE.md#1-system-pipeline)); merely recording an unmodeled identifier is never substituted for modeling its semantics.

- **Global / opaque fences**: privileges/roles, routine DDL/`CALL`/procedural `DO` blocks, unsupported session/transaction settings and unmodeled `SET`/`RESET`, partial/default namespace changes, `COPY`/bulk/external-I/O forms (including `VACUUM INTO`), partitioned/multi-table `INSERT` forms, persistent `CREATE VIEW ... TO` routing, unproved table functions/computed row expansion, database/type-level metadata (`COMMENT ON DATABASE`/`TYPE`, `REINDEX DATABASE`/`SYSTEM`), and option-bearing `CREATE DATABASE`.
- **Scoped parse-only fences**: `CREATE POLICY`, `DROP POLICY`/`RULE`, relation/schema `COMMENT ON`, table `VACUUM`, `REINDEX TABLE`, `EXCHANGE TABLES`, `ALTER`, and `DROP` metadata statements emit `ReadSchema` and narrow `RelationScope`/`SchemaScope` barriers when targets resolve, isolating unrelated tables during backward slicing.
- Strict dialect grammar validation ensures constructs invalid for the active dialect emit `SyntaxErrorBarrier` on that statement unit without corrupting neighboring unit boundaries.
