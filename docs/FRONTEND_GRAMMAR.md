# Frontend Grammar Contract

## Scope

`Occam.Frontend.*` is a pure-Haskell, dialect-dispatched SQL frontend over
UTF-8 `ByteString` input. It lexes, splits top-level statements, and builds a
span-annotated AST.

- **Latest-stable target:** each dialect tracks the engine's latest stable
  grammar with no runtime version flag or version-profile axis.
- **Explicit dialect dispatch:** a `DialectProfile` selects lexical rules,
  keywords, identifier folding, and a declarative `GrammarProfile`
  (`Occam.Parser.Grammar`). Constructs marked `Unsupported` or outside the
  active dialect fail with `ParseUnsupported` or `ParseUnexpectedToken`, with
  no cross-dialect fallback grammar.
- **Committed expression dispatch:** dialect-specific forms select their
  production from their distinguishing prefix without backtracking to an
  identifier on failure. For `INTERVAL`:
  - PostgreSQL selects an interval literal on a following string, or on
    unquoted `INTERVAL(<int>) <string>` precision syntax.
  - MySQL and MariaDB treat `INTERVAL(a, b, ...)` (comma at top parenthesis
    level outside a scalar query) as the lookup function.
  - DuckDB parses `INTERVAL (<expr>) <unit>` (a scalar subquery requires its
    own inner parentheses).
  - ClickHouse recognizes `INTERVAL` on a numeric/`CASE` prefix, a string, or a
    recognized unit following an ambiguous primary and any `::` casts.
  - SQLite treats `INTERVAL` as an ordinary identifier.
  - PostgreSQL and DuckDB interval ranges store the first unit in the AST and
    span the full range; PostgreSQL stores prefix precision separately.
    PostgreSQL integer tokens support decimal, hexadecimal, and binary forms.
- **Error reporting and opaque nodes:** `parseScript` returns the first error
  and omits client `DELIMITER` directives. `parseScriptUnits` returns every
  split unit with its own parse result and span (including `DELIMITER`
  directives). Invalid UTF-8 fails the whole script; an unterminated lexical
  construct reports on the trailing unit. In `--dump-facts`, `parse_error` is
  `null` or `{kind, start, end, message}` with half-open UTF-8 byte offsets.
  Opaque nodes (`OpaqueBody`, `OpaqueTriggerBody`) represent recognized outer
  productions whose enclosed bodies are preserved unparsed in `opaque_regions`.
- **Cross-dialect syntax highlights:**
  - **Grouped queries after `WITH`:** PostgreSQL, DuckDB, MySQL, and MariaDB
    accept `WITH q AS (SELECT 1) (SELECT * FROM q) UNION ALL SELECT 2`, scoping
    the CTE across the compound query. SQLite rejects bare `(SELECT 1)` or
    `AS ((SELECT 1))` in a CTE, while accepting outer parentheses in
    `SELECT ((SELECT 1))` and `FROM ((SELECT 1))`.
  - **CTE hints:** `AS MATERIALIZED` and `AS NOT MATERIALIZED` are accepted in
    PostgreSQL, SQLite, and DuckDB; ClickHouse accepts `AS MATERIALIZED`; MySQL
    and MariaDB accept neither.
  - **Modifying CTEs:** PostgreSQL and DuckDB accept `INSERT`, `UPDATE`, and
    `DELETE` inside `WITH`; PostgreSQL also accepts `MERGE`, and DuckDB accepts
    `COPY TO`. The other four dialects require query bodies in CTEs.
  - **Window frames:** `GROUPS` is supported in PostgreSQL, SQLite, DuckDB, and
    ClickHouse (rejected in MySQL and MariaDB). Frame `EXCLUDE CURRENT ROW |
    GROUP | TIES | NO OTHERS` is supported in PostgreSQL, SQLite, and DuckDB
    (retaining explicit `NO OTHERS` vs. omission) and rejected in MySQL,
    MariaDB, and ClickHouse.
  - **`INSERT ... DEFAULT VALUES`:** supported in PostgreSQL, SQLite, and
    DuckDB (MySQL/MariaDB use `INSERT INTO t () VALUES ()`; unsupported in
    ClickHouse).
  - **`CREATE TRIGGER`:** PostgreSQL parses its `EXECUTE` invocation, while
    MySQL, MariaDB, and SQLite preserve the trigger body as an
    `OpaqueTriggerBody` span (excluding the statement delimiter).

## Grammar references

Canonical latest-stable reference points per dialect:

| Dialect | Reference release / tag | Official grammar index |
| --- | --- | --- |
| PostgreSQL 18 | `REL_18_0` | <https://www.postgresql.org/docs/18/sql-commands.html> |
| MySQL 8.4 | `mysql-8.4.11` | <https://dev.mysql.com/doc/refman/8.4/en/sql-statements.html> |
| MariaDB 13.1 GA | `mariadb-13.1.2` | <https://mariadb.com/kb/en/sql-statements/> |
| SQLite 3.53 | `version-3.53.3` | <https://www.sqlite.org/lang.html> |
| DuckDB 2.0 | `v2.0.1` | <https://duckdb.org/docs/2.0/sql/statements/overview> |
| ClickHouse 26.8 LTS | `v26.8.7.19-lts` | <https://clickhouse.com/docs/reference/syntax.md> |

## Module map

| Module | Role |
| --- | --- |
| `Occam.Frontend.Span` | Half-open UTF-8 `ByteSpan`, `Located`, merge/slice, UTF-8 boundary validation. |
| `Occam.Frontend.Lexer` | Single-pass tokenizer preserving whitespace/comments as trivia and exact source spans. |
| `Occam.Frontend.Splitter` | Splits top-level statements on the active delimiter at nesting depth zero, keeping compound routine/trigger/`CASE` blocks intact. |
| `Occam.Frontend.AST` | Public re-export facade for the AST modules below; names retain raw spelling and spans. |
| `Occam.Frontend.AST.Expr` | Names, literals, expressions, type names, ordering, and index-key nodes. |
| `Occam.Frontend.AST.Query` | Query, CTE, `SELECT`, `FROM`/`JOIN`, and query-tail nodes. |
| `Occam.Frontend.AST.DML` | `INSERT`, `UPDATE`, `DELETE`, and `MERGE` nodes. |
| `Occam.Frontend.AST.DDL` | `CREATE`, `DROP`, `ALTER`, and schema-object nodes. |
| `Occam.Frontend.AST.Statement` | Top-level statement sum type and session/utility nodes. |
| `Occam.Frontend.Parser` | Entry points `parseUnit`/`parseScript`; trivia stripping, delimiter directives, statement-end checks. |
| `Occam.Frontend.Parser.Core` | `P` monad, token/name primitives, list combinators, dialect gates, opaque-body scanners. |
| `Occam.Parser.Grammar` | Declarative `GrammarProfile` (`Support = Native \| ParseOnly \| Unsupported`). |
| `Occam.Parser.Builtins` | Declarative per-DBMS built-in function registry (`FnPureDeterministic`, `FnVolatileReadOnly`, `FnSequence`, `FnTableGenerator`, `FnExternalIO`, `FnSessionEffect`). |
| `Occam.Frontend.Parser.Expr` | Pratt expressions, `INTERVAL` modes, type names, windows, ordering, index keys. |
| `Occam.Frontend.Parser.SpecialFuncs` | Keyword-argument built-ins (`EXTRACT`, `SUBSTRING`, `TRIM`, `OVERLAY`, `XML*`, `JSON_*`, `JSON_TABLE`), curried calls, `VARIADIC`, named args. |
| `Occam.Frontend.Parser.Query` | `WITH`/CTE, `SELECT` (incl. `* EXCLUDE`/`EXCEPT`/`REPLACE`), `VALUES`/`TABLE`/`FROM`-first bodies, `FROM`/`JOIN`, query tails (`WITH TOTALS`, `LIMIT BY`, `FORMAT`). |
| `Occam.Frontend.Parser.Stmt` | Statement dispatch, DML, and session/utility statements (`COMMENT`, `VACUUM`, `REINDEX`, `DO`, `CALL`, `DESCRIBE`/`SUMMARIZE`, `EXISTS`, `EXCHANGE`). |
| `Occam.Frontend.Parser.DDL` | `CREATE`/`DROP`/`ALTER`, column/table definitions (incl. MariaDB `ROW START`/`END`, ClickHouse `MATERIALIZED`/`ALIAS`). |
| `Occam.Frontend.Context` | Per-statement analysis context, identifier normalization, source slicing. |
| `Occam.Frontend.Semantics.*` | Semantic fact extraction (catalog ops, session/tx effects, barriers). |
| `Occam.Frontend.Edits.*` | Exact-span intra-statement edit generation with typed priority tiers (`EditTier`). |
| `Occam.Frontend.Columns.Analysis` | Per-unit column geometry, star projection, unknown-source recovery. |
| `Occam.Frontend.Columns.Edits` | Single-point `EditColumn` extraction and list-item span geometry. |
| `Occam.Frontend.Columns.Assemble` | Facade for script-wide atomic `ColumnTarget` assembly. |
| `Occam.Frontend.Columns.Assemble.Build` | Forward pass collecting references and safety fences. |
| `Occam.Frontend.Columns.Assemble.Scope` | Relation generations, table scopes, definition planning. |
| `Occam.Frontend.Columns.Assemble.Target` | Validates candidate sites and constructs atomic column bundles. |
| `Occam.Frontend.Columns.Assemble.Types` | Shared assembly records and block reasons. |
| `Occam.Frontend.Pipeline` | Top-level pure-Haskell `parseFrontend` pipeline called by `Occam.Parser`. |

## Span and trivia contract

- Offsets are zero-based UTF-8 byte offsets; spans are half-open `[start, end)`.
  Span validation rejects out-of-range and mid-codepoint boundaries.
- The lexer keeps whitespace and comments as `TokTrivia`; the splitter slices
  the token vector preserving byte offsets; parsers consume only substantive
  tokens.
- Statement spans run from the first to the last substantive token, excluding
  leading/trailing trivia and the delimiter while keeping internal comments.
- Expression and node spans include internal comments (for example, `a /* c */ + b`).
- Missing tokens at end of input produce a zero-width span at the unit end.
- `OpaqueBody` records the consumed byte range without parsing its contents.
- Identifiers preserve `namePartRaw` (including quotes) and `namePartQuoted`;
  case folding is left to consumers.

## Column assembly (Haskell API)

Enable `parseColumnBundles = True` in `parseFrontend` or `parseSQL` and read
`parsedColumns`. Tokens, ASTs, identifier rules, and semantic facts come from
the same parse pass. Column edit sites use absolute byte offsets; declarations
without explicit source spans (such as inferred CTAS columns) are skipped.

Low-level callers invoke `assembleColumnsWith sql` with `[ColumnInput]`:
`AnalyzedUnit stmt semantics parsed` for parsed units and `OpaqueUnit stmt` for
unparsed units, in script order so opaque statements keep their fence position.

## Dialect dispatch

`Occam.Parser.Dialect` bundles each dialect's `LexicalProfile`,
`IdentifierProfile`, keyword table, `GrammarProfile`, `BuiltinCatalog`, and
`SemanticsProfile`. Parser productions check `GrammarProfile` and
`BuiltinCatalog` via `requireSupport`, `allowSupport`, `asksGrammar`, and
`requireBuiltinP`.

| Feature | PostgreSQL | MySQL | MariaDB | SQLite | DuckDB | ClickHouse |
| --- | :-: | :-: | :-: | :-: | :-: | :-: |
| `ON CONFLICT` / upsert | yes | no | no | yes | yes | no |
| `ON DUPLICATE KEY UPDATE` | no | yes | yes | no | no | no |
| `RETURNING` | yes | no | yes | yes | yes | no |
| `MERGE` | yes | no | no | no | yes | no |
| `COPY` | yes | no | no | no | yes | no |
| `PRAGMA` | no | no | no | yes | yes | no |
| `ATTACH`/`DETACH` | no | no | no | yes | yes | yes |
| prepared statements | yes | yes | yes | no | yes | no |
| sequence DDL | yes | no | yes | no | yes | no |
| `CREATE MATERIALIZED VIEW` | yes | no | no | no | no | yes |
| `DROP MATERIALIZED VIEW` | no | no | no | no | no | no |
| virtual tables | no | no | no | yes | no | no |
| `CREATE MACRO` | no | no | no | no | yes | no |
| `PIVOT`/`UNPIVOT` | no | no | no | no | yes | no |
| `ENGINE` / `SETTINGS` / `PREWHERE` | no | no | no | no | no | yes |
| `QUALIFY` | no | no | no | no | yes | yes |
| full-text index / index prefix | no | yes | yes | no | no | no |
| `::` cast | yes | no | no | no | yes | yes |
| `.:` typed path cast | no | no | no | no | no | yes |

## Per-dialect coverage

### PostgreSQL

- **Queries:** `WITH`/CTE (query or `INSERT`/`UPDATE`/`DELETE`/`MERGE` body;
  owner checking flags modifying CTEs attached to a sub-`SELECT` rather than
  the top-level statement), `SELECT` (including empty target lists for `SELECT`
  and `SELECT ALL`, but not `DISTINCT`/`DISTINCT ON`), `SELECT INTO` (table
  form), `DISTINCT ON`, `FROM`/joins (`LATERAL` on subqueries, table functions,
  `ROWS FROM`, `JSON_TABLE`, and `XMLTABLE`), `ROWS FROM` (per-function
  `AS (col type [COLLATE ...], ...)`, `WITH ORDINALITY`, single-function outer
  typed `RECORD` lists), `TABLESAMPLE`, `GROUP BY ALL`/`DISTINCT` quantifiers
  and `GROUPING SETS`/`ROLLUP`/`CUBE`, `FOR UPDATE`/`SHARE`/`NO KEY UPDATE`/
  `KEY SHARE`, `LIMIT`/`OFFSET`/`FETCH`, set operations.
- **Operators and expressions:** infix `jsonb ? text` alongside `?|` and `?&`
  (other multi-character operators containing `?` such as `@?` are rejected;
  parameters use `$n`). Qualified `t.*` is accepted as a composite operand and
  reads the full row.
- **DML:** `INSERT ... ON CONFLICT`, `UPDATE ... FROM`, `DELETE ... USING`,
  `MERGE`, `RETURNING`. Assignment targets in `UPDATE`, conflict updates, and
  `MERGE` support field paths, subscripts, and slices (including in tuple
  targets), starting at a target column name.
- **DDL:** `CREATE`/`DROP`/`ALTER` for `TABLE`, `INDEX` (optional name,
  `INCLUDE`, partial `WHERE`, collation suffixes on standalone index keys and
  `ON CONFLICT` inference keys), `VIEW`, `SEQUENCE`, `SCHEMA`, `DATABASE`,
  `TYPE` (composite, enum, range, shell), `DOMAIN`, `STATISTICS` (optional
  name, kinds, `FROM ONLY` vs. `*`), `FUNCTION`/`PROCEDURE`, `TRIGGER` (parsed
  `EXECUTE` invocation), `RULE`, `POLICY`, partitions, RLS, and PostgreSQL 18
  temporal `PRIMARY KEY`/`UNIQUE` (`WITHOUT OVERLAPS`) and `PERIOD` foreign
  keys (`NO ACTION`).
- **Utility:** `COPY`, `ANALYZE`, `VACUUM`, `SET` (`SESSION`/`LOCAL`, `TO`,
  `ON`/`OFF`/`NONE`, unreserved names/literals), transactions/savepoints,
  `SET CONSTRAINTS { ALL | name [, ...] } { DEFERRED | IMMEDIATE }`,
  `PREPARE`/`EXECUTE`/`DEALLOCATE`, `NOTIFY`, `TRUNCATE`, `EXPLAIN`. See
  [dialect semantics](DIALECTS.md) for constraint-timing rules.

### MySQL

- **Queries:** statement-leading `WITH` on `SELECT`, `UPDATE`, and `DELETE`
  (for `INSERT`/`REPLACE`, `WITH` begins the source query after the target),
  `SELECT` (including `INTO @user_var`), `TABLE t`, `VALUES ROW(...)`, joins,
  `LATERAL`, `PARTITION (p0, ...)` and legacy `USE`/`FORCE`/`IGNORE`
  `INDEX`/`KEY` hints (scoped by `FOR JOIN`/`ORDER BY`/`GROUP BY`; only `USE`
  allows an empty list), `LIMIT offset, count`, `DISTINCT`, `GROUP BY ... WITH
  ROLLUP` and `GROUP BY ROLLUP(keys)`, `HAVING`, windows/`OVER` (explicit or
  omitted `RESPECT NULLS`; `IGNORE NULLS` is rejected), `GROUP_CONCAT` with
  `ORDER BY` and `SEPARATOR` (without `LIMIT`), `LOCK IN SHARE MODE` (no `OF`
  or wait suffix) and `FOR SHARE`. `QUALIFY` is rejected.
- **DML:** `INSERT [LOW_PRIORITY | HIGH_PRIORITY] [IGNORE]` and
  `REPLACE [LOW_PRIORITY]` with `VALUES`/`VALUE`, `VALUES ROW(...)`, `SET`, and
  `ON DUPLICATE KEY UPDATE`; multi-table `UPDATE`/`DELETE` (count-only `LIMIT`
  on single-table `UPDATE`/`DELETE`, using unsigned integer, `?`, or routine
  variable). `RETURNING` and `DELAYED` are rejected.
- **DDL:** `CREATE`/`DROP`/`ALTER TABLE` (`DROP TEMPORARY TABLE`), `INDEX`
  (`FULLTEXT`, prefix lengths, double-parenthesized functional key parts),
  `VIEW` (`ALGORITHM`), `DATABASE`, `TRIGGER` (header with `IF NOT EXISTS`,
  `DEFINER = CURRENT_USER[()]`, `BEFORE`/`AFTER`, single event, `FOR EACH ROW`,
  `FOLLOWS`/`PRECEDES`, plus opaque body), `FUNCTION`/`PROCEDURE`, table
  options (`ENGINE`, `CHARSET`, `COLLATE`, `AUTO_INCREMENT`, etc.).
- **Lexing and session modes:** executable-comment tokens keep their bytes and
  mark the containing statement opaque with a global barrier. `&&` is logical
  AND; `||` is logical OR by default and concatenation under `PIPES_AS_CONCAT`
  (initialized from `serverVariables["sql_mode"]` and tracked across literal
  `SET` statements; statements using `||` under an unknown mode stay opaque).
- **Utility:** `SET` (`SET NAMES`, `CHARACTER SET`, scoped values),
  transactions including `COMMIT`/`ROLLBACK [WORK] [AND [NO] CHAIN] [[NO]
  RELEASE]` (the two positive modifiers cannot combine), `PREPARE`/`EXECUTE`/
  `DEALLOCATE`, `ANALYZE`, `OPTIMIZE`, `RENAME TABLE`, `SHOW`, `TRUNCATE`,
  `EXPLAIN`. `RESET` is rejected.

### MariaDB

- **Queries:** statement-leading `WITH` on `SELECT`, `UPDATE`, and `DELETE`
  (MariaDB 12.3+); `WITH RECURSIVE` CTE `CYCLE key [, ...] RESTRICT` (MariaDB
  13.1); `TABLE t`; `FOR SYSTEM_TIME` selectors (`AS OF`, `ALL`, `FROM ... TO`,
  `BETWEEN ... AND` with optional `TIMESTAMP`/`TRANSACTION` units);
  `PARTITION (...)` and legacy index hints; `GROUP BY keys [ASC|DESC] WITH
  ROLLUP` (without query-level `ORDER BY` on the same `SELECT`); `GROUP_CONCAT`
  with `SEPARATOR` and `LIMIT`; `PASSWORD()`; `WITHIN GROUP (ORDER BY ...) OVER
  (...)`; `LOCK IN SHARE MODE [WAIT n | NOWAIT | SKIP LOCKED]`. `LATERAL` is
  rejected.
- **DML:** `INSERT`/`REPLACE` (`VALUE`/`VALUES`/`SET`, priority, `ON DUPLICATE
  KEY UPDATE`), `RETURNING` on `INSERT`/`REPLACE` and single-table `UPDATE`/
  `DELETE` (single-table `DELETE` places `LIMIT` before `RETURNING`; joined
  `UPDATE` allows count-only `LIMIT`), `DELETE HISTORY FROM name [alias]
  [BEFORE SYSTEM_TIME ...]`.
- **DDL and utility:** MySQL table/index/trigger/transaction/executable-comment
  support plus `CREATE [OR REPLACE] SEQUENCE`/`INDEX`/`DATABASE`/`SCHEMA`,
  `DROP TEMPORARY TABLE`/`SEQUENCE`, `PREPARE ... FROM` expressions, `USING
  HASH`, expression index keys `(f(col))`, `ALTER TABLE ... ALGORITHM=...`, and
  `GENERATED ALWAYS AS ROW START`/`END`.

### SQLite

- **Queries:** `WITH`/CTE (`MATERIALIZED`/`NOT MATERIALIZED`), `SELECT`,
  `VALUES`, joins (including `RIGHT`/`FULL` and `LEFT RIGHT`), `LIMIT
  offset, count`, window functions, aggregate `ORDER BY` and `FILTER`, empty
  `IN ()`.
- **DML:** `INSERT`/`REPLACE`, `ON CONFLICT` upsert, `UPDATE ... FROM`,
  `DELETE`, `RETURNING`.
- **DDL:** `CREATE`/`DROP TABLE` (`STRICT`, `WITHOUT ROWID`), partial `INDEX`
  with identifier or single-quoted collations, `VIEW`, `VIRTUAL TABLE`,
  `TRIGGER` (opaque body), `ALTER TABLE` (`ADD`/`DROP`/`RENAME COLUMN`,
  `RENAME TO`, `ALTER COLUMN SET/DROP NOT NULL`, and SQLite 3.54 `ADD
  [CONSTRAINT name] CHECK (...)`, `DROP CONSTRAINT name`, `SET NOT NULL ON
  CONFLICT action`).
- **Utility:** `PRAGMA` (`table_info` and `table_xinfo` emit schema reads for
  ordinary/temp tables and views; `sqlite_*` and attached-schema queries fence),
  `ATTACH`/`DETACH`, `VACUUM [INTO ...]`, `ANALYZE`, transactions/savepoints,
  `EXPLAIN`.

### DuckDB

- **Queries:** `WITH`/CTE (including modifying DML and nonrecursive `COPY TO`
  in top-level `WITH`), `SELECT`, `TABLE`, `VALUES`, `FROM`-first queries,
  `LATERAL`, `ASOF [INNER | LEFT [OUTER] | RIGHT [OUTER]] JOIN` (`ON`/`USING`),
  `SEMI`/`ANTI JOIN`, `TABLESAMPLE`, `DISTINCT ON`, `QUALIFY`, `GROUP BY ALL`,
  windows, set operations, `PIVOT`/`UNPIVOT`, `GROUP_CONCAT`, trailing commas
  in delimited lists, empty `IN ()`.
- **DML:** `INSERT` (`OR IGNORE` / `OR REPLACE`, mutually exclusive with
  `ON CONFLICT`), `UPDATE ... FROM`, `DELETE ... USING`, `MERGE`, `RETURNING`.
- **DDL:** `CREATE`/`DROP`/`ALTER TABLE`, `INDEX`, `VIEW`, `SEQUENCE`,
  `SCHEMA`, `MACRO` (`AS TABLE`), `TYPE` (`ENUM`, `STRUCT`, `UNION`, aliases;
  `OR REPLACE` and `IF NOT EXISTS` are mutually exclusive), `CREATE OR REPLACE`
  for tables, views, macros, and types.
- **Utility:** `ATTACH`/`DETACH`, `COPY`, `ANALYZE`, `VACUUM`, `SET`
  (`SESSION`/`GLOBAL`, `TO`, `OFF`/`YES`/`NO`/`MEMORY`/`NONE`; rejects `LOCAL`,
  `ON`, `ALL`), `PRAGMA`, `PREPARE`/`EXECUTE`/`DEALLOCATE`, `EXPLAIN`.

### ClickHouse

- **Queries:** `SELECT` with `PREWHERE`, `QUALIFY`, `SETTINGS`, `FORMAT`,
  `FINAL`, `SAMPLE ... [OFFSET ...]`, `FROM`-first queries, `ARRAY JOIN`/
  `LEFT ARRAY JOIN`, `GLOBAL` and strictness join modifiers (`ALL`/`ANY`/`SEMI`/
  `ANTI` with direction, excluding `ANY FULL`/`FULL ANY` and duplicate
  strictnesses), `ASOF [LEFT]` / `LEFT ASOF` (`ASOF RIGHT` rejected),
  `[GLOBAL] PASTE JOIN`, `DISTINCT ON`, `GROUP BY ... WITH ROLLUP`/`WITH CUBE`/
  `WITH TOTALS` and `GROUPING SETS`/`ROLLUP`/`CUBE`/`GROUP BY ALL`, `ORDER BY
  ALL` and per-term `COLLATE 'locale'`, `OFFSET expr [ROW|ROWS]` and
  `FETCH {FIRST|NEXT} expr {ROW|ROWS} {ONLY|WITH TIES}`, trailing `SELECT`-list
  commas, windows, `FILTER (WHERE ...)`, lambdas, `.:` typed path casts, array
  subscripts, `INTERVAL` with expression operands and unit aliases (compound
  operands parenthesized), and `{name:Type}` typed query parameters
  (`{name:Identifier}` rejected). `LATERAL` is rejected.
- **DML:** `INSERT`, lightweight `UPDATE table SET ... [IN PARTITION ...] WHERE
  ...` and `DELETE FROM table [IN PARTITION ...] WHERE ...` (single partition
  selector and optional `SETTINGS`), and `ALTER TABLE ... UPDATE/DELETE`
  mutations. `RETURNING` is rejected.
- **DDL:** `CREATE`/`DROP`/`ALTER TABLE` (`ENGINE`, `SETTINGS`, projections,
  skipping indexes, partitions, trailing `SETTINGS`), `DROP TEMPORARY TABLE`/
  `VIEW`, `CREATE [TEMP | OR REPLACE] VIEW`, `CREATE [OR REPLACE] MATERIALIZED
  VIEW` (`TO`, `ENGINE`, `SETTINGS`, `POPULATE`; `CREATE TEMPORARY MATERIALIZED
  VIEW` and `DROP MATERIALIZED VIEW` rejected), `CREATE [OR REPLACE] FUNCTION`,
  `DATABASE`, `RENAME TABLE`. Sequences are unsupported.
- **Utility:** `ATTACH`/`DETACH`, `OPTIMIZE TABLE` (including `DEDUPLICATE BY`
  with columns, `*`, `COLUMNS`, and `EXCEPT [STRICT]`), `SHOW`, `TRUNCATE`,
  `USE`, `SET` (literal/boolean/`NULL`/`DEFAULT` values), `EXPLAIN`, `SYNC`
  drop/detach modifiers.

## Unsupported and broader productions

Unsupported constructs fail with `ParseUnsupported` or `ParseUnexpectedToken`
unless explicitly modeled as opaque.

- **Cross-dialect unsupported:** `CREATE`/`DROP` for `OPERATOR`, `COLLATION`,
  `ROLE`, `USER`, `TABLESPACE`, `PUBLICATION`, `SUBSCRIPTION`, `SERVER`,
  `FOREIGN TABLE`, and `EVENT`, plus `ALTER` actions outside `AlterAction`.
  (`TYPE`, `DOMAIN`, and `STATISTICS` are `Native` in PostgreSQL/DuckDB;
  `CREATE`/`DROP AGGREGATE`/`CONVERSION`/`EXTENSION`, `GRANT`/`REVOKE`,
  `COMMENT ON`, `CALL`/`DO`, `REFRESH MATERIALIZED VIEW`, `CREATE INDEX
  CONCURRENTLY`/`IF NOT EXISTS`, and `DROP FUNCTION`/`PROCEDURE`/`AGGREGATE`
  signatures parse with `ParseOnly` scoped barriers where unmodeled.)
- **PostgreSQL:** `SELECT INTO` forms other than table creation, `ALTER TABLE
  ... SET (...)`, `ALTER TABLE ... ENABLE/DISABLE TRIGGER`, `CREATE TABLE ...
  LIKE` outside the column list, and `DROP TABLE`/`INDEX` option combinations
  outside the AST. (`VACUUM (...)`, `OWNER TO`, `SET LOGGED`, RLS, `SET
  STATISTICS`, and `VALIDATE CONSTRAINT` are parsed.)
- **MySQL/MariaDB:** `LOAD DATA`, `HANDLER`, `CREATE`/`DROP EVENT`,
  `CREATE`/`DROP SPATIAL`, `CHECK TABLE`, and multi-option `SHOW` forms beyond
  `ShowStmt`.
- **SQLite:** single action per `ALTER TABLE`; complex `CREATE VIRTUAL TABLE`
  module arguments may parse as generic expression/column nodes; no
  `DELETE ... USING`.
- **DuckDB:** external-resource DDL outside `INSTALL`/`LOAD`/`CREATE SECRET`/
  `CREATE TYPE`; `ASOF FULL`/`SEMI`/`ANTI` joins.
- **ClickHouse:** `KILL`, `WATCH`, `ALTER TABLE ... FREEZE/UNFREEZE`,
  `ON CLUSTER` on lightweight DML/`DEDUPLICATE BY`, and `LOCAL`/`ONLY` join
  modifiers.
- **Broader productions:** `NULLS FIRST`/`LAST`, `OVER`, and bracket array
  literals parse broadly in expression position (while `FILTER`/`OVER`/
  `WITHIN GROUP` are rejected on PostgreSQL/DuckDB special value expressions
  such as `COALESCE` and `NULLIF`). Minor obscure `ALTER TABLE` combinations
  and utility suboptions also parse permissively.
- **Lexical isolation:** MySQL/MariaDB `--` requires trailing whitespace or a
  control byte (`lexDashDashRequiresSpace = True`); prefixed `B'`/`X'`/`N'`/
  `E'` and `U&` literals, ClickHouse `.:`, PostgreSQL/DuckDB `=>`, and SQLite
  `[...]` are dialect-gated.

## Seed conformance corpus

`test/seeds/` is a plain UTF-8 SQL conformance corpus usable both by Occam's
test suite and directly against the six engine CLIs.

| File | Cases | Units | Notes |
| --- | ---: | ---: | --- |
| `test/seeds/postgresql.sql` | 20 | 59 | representative branches + shared cases |
| `test/seeds/mysql.sql` | 11 | 23 | representative branches + shared cases |
| `test/seeds/mariadb.sql` | 12 | 24 | representative branches + shared cases |
| `test/seeds/sqlite.sql` | 14 | 35 | representative branches + shared cases |
| `test/seeds/duckdb.sql` | 15 | 38 | representative branches + shared cases |
| `test/seeds/clickhouse.sql` | 15 | 33 | representative branches + shared cases |
| `test/seeds/invalid.sql` | 85 | 85 | curated parser rejects |
| **Total** | **172** | **297** | **validated against all six engines** |

### Block format

- Each block starts at column zero with `-- @case: <unique-id>`, followed by
  `-- @dialects:` and `-- @units:`.
- `@dialects` lists every dialect whose canonical engine accepts the block (in
  `invalid.sql`, the dialects expected to reject it).
- `@units` lists expected split units in order: `sql=<delimiter>`, bare `sql`
  for a final unterminated unit, or `directive=<arg>` for `DELIMITER`.
- `N - 1` literal `-- @unit` comments mark unit boundaries inside the SQL body.
- Cases are self-contained with unique object names and no external IO. Engine
  oracles receive the raw SQL bytes after the three header lines without
  splitting or rewriting.

### Coverage ledger

Run `make parser-check` for engine-free frontend checks, or
`nix develop .#syntax --command make syntax-check` (equivalently
`cabal test occam-test --test-options=--native --test-show-details=direct`) for
the strict six-dialect conformance suite. Strict mode probes every engine
oracle, reports observed versions, and fails if any required oracle or case
group is missing. PostgreSQL syntax checks use `libpg_query` and PostgreSQL
semantic checks exercise Occam's model; the other five dialects execute
natively.

Override local binary or library paths via `OCCAM_SQLITE_LIB`,
`OCCAM_PG_QUERY_LIB`, `OCCAM_DUCKDB_LIB`, `OCCAM_CLICKHOUSE_BIN`,
`OCCAM_MYSQLD_BIN`, `OCCAM_MYSQL_CLIENT_BIN`, `OCCAM_MARIADBD_BIN`,
`OCCAM_MARIADB_CLIENT_BIN`, and `OCCAM_MARIADB_INSTALL_DB_BIN`.

| Dialect | Covered branches | Remaining gaps |
| --- | --- | --- |
| PostgreSQL | identity/generated/`UNLOGGED` tables; `INCLUDE` + partial indexes; `TYPE`/`DOMAIN`/`STATISTICS`; materialized views + `REFRESH`; range partitions; RLS/`POLICY`/`RULE`; `COMMENT ON`; `VACUUM` options; `REINDEX`; `ON CONFLICT`; `MERGE`; `COPY`; `PREPARE`/`EXECUTE`/`DEALLOCATE`; `SET` rules; transactions/savepoints; `FILTER`, `WITHIN GROUP`, `FOR NO KEY UPDATE SKIP LOCKED`, `DISTINCT ON`; dollar/`E`/`U&`/UTF-8 lexing; temporal `PRIMARY KEY`/`UNIQUE` (`WITHOUT OVERLAPS`) and `PERIOD` FKs | broader `ALTER TABLE` combinations; `OPERATOR`/`CONVERSION` edge options |
| MySQL | table options, prefix/fulltext/hash keys, `ALTER ... ALGORITHM`; `GROUP_CONCAT` (`ORDER BY`, `SEPARATOR`); trigger; `ON DUPLICATE KEY UPDATE`; multi-table `UPDATE`; `VALUES ROW`; `DO` & `INTERVAL`; `DELIMITER` routines and glued tails; UTF-8 introducer/cast; views, renames, recursive CTEs, limits | view algorithms, standalone `ALTER`, multi-table `DELETE`, utility `PREPARE`/`SET`/`EXPLAIN`/`ANALYZE`/`OPTIMIZE`/`SHOW`, JSON queries, window aggregates |
| MariaDB | sequences, fulltext/hash indexes, `ALTER ... ALGORITHM`; `GROUP_CONCAT` (`LIMIT`), `PASSWORD()`; `ROW START`/`END` + `PERIOD FOR SYSTEM_TIME` + `WITH SYSTEM VERSIONING`; `INSERT`/single-table `UPDATE ... RETURNING`; `WITHIN GROUP ... OVER ()`; `PREPARE ... FROM`; `DO` & `INTERVAL`; `DELIMITER` routines; views, renames, recursive CTEs | `DELETE ... RETURNING`, `TABLE` query, virtual-column `ALTER`, utility `SET`/`ANALYZE`/`OPTIMIZE`, JSON/fulltext queries |
| SQLite | `STRICT` tables, partial indexes, `ALTER ADD`/`DROP`/`RENAME COLUMN`, upsert + `RETURNING`, opaque trigger body, `PRAGMA`/`ATTACH`/`DETACH`/`VACUUM`/`REINDEX`, `BEGIN IMMEDIATE` + savepoints, windows + `FILTER`, recursive CTEs, limits, bracket/quote/UTF-8/blob lexing, views | virtual tables/FTS (optional build features); `RIGHT`/`FULL` joins |
| DuckDB | `CREATE MACRO`, `CREATE OR REPLACE` (`TABLE`/`MACRO`/`TYPE`), `SET`, views, DML + `RETURNING`, `FROM`-first, `PIVOT`, `QUALIFY`, `ASOF RIGHT JOIN`, `* EXCLUDE`/`REPLACE`, list comprehensions, `SUMMARIZE`/`DESCRIBE`, `VACUUM (ANALYZE)`, `ATTACH`/`DETACH`/`PRAGMA`/`PREPARE`/`EXECUTE`/`DEALLOCATE`, `COPY`, `GROUPING SETS`, `GROUP_CONCAT`, nested block comments | temporal/ASOF edge variants |
| ClickHouse | `MergeTree` projections/TTL/settings, `MATERIALIZED`/`ALIAS` columns, `CREATE FUNCTION` lambdas, materialized view `TO`, `INSERT ... SELECT`/`FORMAT`/`SETTINGS`, `ALTER ... UPDATE`/`DELETE`, `OPTIMIZE ... FINAL`, `EXCHANGE TABLES`, `EXISTS`, `DROP DICTIONARY ... ON CLUSTER`, `FROM`-first, `PREWHERE`/`ARRAY JOIN`/`SETTINGS`/`WITH TOTALS`/`LIMIT BY`/`FORMAT`, `* EXCEPT`/`REPLACE`, `FILTER`, `.:` path cast, `arrayMap`, `GLOBAL`/`ANY`/`ANTI`/`SEMI`/`ASOF` joins, `GROUPING SETS`, trailing commas, `DETACH`/`ATTACH`, `DISTINCT ON`, `QUALIFY` | JSON/Dynamic options |
| Curated rejects | `DELIMITER;`, malformed `ALTER`, invalid trigger events/missing bodies, invalid `BEGIN`, dialect-mismatched DDL/DML/query clauses, `NATURAL`/`CROSS JOIN ... ON`, non-locking `FOR UPDATE`, multi-action PG `ALTER RENAME`, invalid keyword-argument built-ins (`NORMALIZE`, `TREAT`, `EXTRACT`, `SUBSTRING`, `TRIM`, `OVERLAY`, `POSITION`, `XML*`, `JSON_*`), invalid transaction clauses | validated by strict syntax stage |

## Verification

- `test/PgQueryOracle.hs` + `test/cbits/pg_query_shim.c`: test-only `dlopen`
  wrapper for `libpg_query` (PostgreSQL 18.0.0); `lib:occam` and `exe:occam`
  have no C parser linkage.
- `test/ExtraEngineOracles.hs`: test-only syntax oracles for ClickHouse
  `26.8.7.19-lts` (`clickhouse format --multiquery`), MySQL `8.4.11`, and
  MariaDB `11.4.13` (socket-only `mysqld`/`mariadbd` via `dlopen
  libmariadb.so.3` plus CLI for `DELIMITER` scripts). MariaDB 11.4 predates
  leading `WITH UPDATE/DELETE`; test those against MariaDB 13.1.2.
- `test/FrontendChecks.hs`: span/UTF-8 boundaries, lexer dialect isolation,
  splitter/DELIMITER handling, and oracle parity.
- `test/FrontendSeedChecks.hs`: 6-dialect seed matrix (172 cases / 297 units)
  and bidirectional alignment against all six syntax oracles.
- `test/SyntaxAlignmentChecks.hs`: 71 real-fuzz cases,
  `test/seeds/regression_cases.sql`, and 49 QuickCheck differential syntax
  fuzzing properties (100 tests each across all six engines).
- `test/ParserChecks.hs`: spans, precedence, error spans, dialect accept/reject,
  AST shapes, scripts, and all 71 real-fuzz cases.
- `test/FrontendFacadeChecks.hs` & `test/FrontendCorpusChecks.hs`: semantic
  facts, slices, edit ranges, `benchmarks/corpus/*.sql`, all 71 real-fuzz
  cases, and 528 regression cases in `test/seeds/regression_cases.sql`.
- `make census-check` (`occam-harness barrier-census benchmarks/real_fuzz_corpus
  --check`): checks semantic barrier thresholds across the 71-case /
  383-statement real-fuzz corpus (`syntax_errors: 0`,
  `cases_with_global_fences: 20`, `cases_without_barrier_statements: 41`,
  `barrier_actions: 67`, `UnknownDDLBarrier: 11`, `UnknownStatementBarrier: 13`).
- `cabal test occam-test --test-options='-p "Fuzz"'`: generated reduction
  properties across all six dialects (statement counts, syntax, predicate
  preservation, monotonicity, distractor removal, fixed points).
