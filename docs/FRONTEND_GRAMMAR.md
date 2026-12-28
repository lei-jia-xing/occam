# Frontend Grammar Contract

## Scope

`Occam.Frontend.*` is a self-contained, dialect-dispatched SQL frontend over
UTF-8 `ByteString` input. It lexes, splits top-level statements, and builds a
span-annotated AST; it does not execute SQL or model catalog state.

- The grammar target is each engine's **latest stable** documentation at review
  time. There is no version field, flag, or profile: a dialect means the
  current grammar, not a pinned release.
- A `DialectProfile` decides lexical rules, keywords, identifier folding, and
  its declarative `GrammarProfile` (`Occam.Parser.Grammar`). There is no generic
  fallback grammar; a construct marked `Unsupported` (or outside the active
  dialect) fails with `ParseUnsupported` / `ParseUnexpectedToken`.
- Expression dispatch selects the dialect's production before consuming its
  distinguishing prefix. A failed committed production is not retried as
  an identifier. In PostgreSQL a following string selects an interval literal,
  and unquoted `INTERVAL(` commits to a single integer precision followed by
  a string (not an unqualified function call). MySQL/MariaDB distinguish the lookup function by a comma at the first
  parenthesis level outside a scalar query. DuckDB's parentheses enclose
  an expression, so a scalar query needs its own parentheses. ClickHouse
  distinguishes a temporal value from an ordinary name or call with a
  numeric or `CASE` prefix, a string, or a recognized unit following an
  ambiguous primary form and any `::` casts.
  SQLite treats the word as an ordinary name. This dispatch contract does
  not extend the modeled unit vocabulary or validate every native qualifier:
  PostgreSQL and DuckDB interval ranges still store the first unit in the
  AST and cover the complete range in the expression span. PostgreSQL's
  prefix precision is stored separately from unit/range forms. Its parser
  handles decimal, hexadecimal and binary integer tokens; octal and
  digit separators are not currently tokenized as PostgreSQL numbers.
  Payload interpretation, rounding, and precision-clamping warnings remain
  engine behavior.
- Strict script parsing returns the first classified failure. The product
  parser retains failed units and their original typed diagnostics while
  recovering other statements. `--dump-facts` reports `parse_error: null`
  or a diagnostic object (`kind`, `start`, `end`, `message`); offsets
  are half-open UTF-8 byte offsets in the input. An unsupported production,
  an invalid or incomplete token stream, and a lexical failure remain
  distinct. Opaque nodes remain successful parses of a named outer
  production, not validated enclosed syntax or failed units.
- The `CREATE TRIGGER` pilot separates PostgreSQL's parsed `EXECUTE`
  invocation from the raw trigger bodies of MySQL, MariaDB and SQLite.
  MySQL/MariaDB require BEFORE or AFTER, one event, FOR EACH ROW, and a
  nonempty body. FOLLOWS/PRECEDES and their unqualified names belong to the
  header, so the raw span starts at the first body token. The header supports
  IF NOT EXISTS and DEFINER = CURRENT_USER[()]. Other definers and MariaDB's
  UPDATE OF and multi-event triggers are not yet modeled. A raw body is not
  a claim that the stored program passed native syntax or binding checks.
  `--dump-facts` reports the latter in `opaque_regions` as
  `{kind: "OpaqueTriggerBody", start, end}`. The UTF-8 byte range covers
  the preserved source body, not the statement delimiter. An empty list
  means no pilot region was reported, not that every part of the SQL was
  validated. This is separate from semantic analysis: an inline body can
  still yield known effects, SQLite can still offer edits for recognized
  body statements, and a procedural body with unknown effects still fences
  dependency analysis when it fires.
- MySQL/MariaDB executable-comment tokens keep their source bytes and statement
  boundaries. A statement containing one is explicitly opaque, with a global
  dependency barrier and no partial-AST edits. The frontend does not evaluate
  version guards. MariaDB-specific markers stay ordinary comments elsewhere.
- In MySQL/MariaDB, `&&` is logical AND; `||` is logical OR by default
  and high-precedence concatenation with `PIPES_AS_CONCAT`. Set the initial
  session mode list via `serverVariables["sql_mode"]`. The script parser
  tracks simple single-quoted session assignments, never executes a SET
  expression, and preserves a unit containing `||` as opaque if its mode is
  unknown (for example, after a dynamic SET or executable comment). This
  does not change lexing or model other mode-dependent grammar.
- PostgreSQL, DuckDB, MySQL and MariaDB allow a grouped first query after
  `WITH`: `WITH q AS (SELECT 1) (SELECT * FROM q) UNION ALL SELECT 2`.
  The CTE belongs to the whole query, not just the first arm.
  SQLite rejects a bare `(SELECT 1)` or `AS ((SELECT 1))` in a CTE, but
  accepts outer parentheses in `SELECT ((SELECT 1))` and `FROM ((SELECT 1))`.
- A write **inside** a CTE is distinct from one **after** the WITH list.
  [PostgreSQL](https://www.postgresql.org/docs/18/queries-with.html#QUERIES-WITH-MODIFYING)
  and [DuckDB 2.0](https://duckdb.org/docs/2.0/sql/query_syntax/with) accept
  INSERT, UPDATE and DELETE inside a CTE; only PostgreSQL accepts MERGE
  there. The other four profiles require a query, even after an inner
  WITH. For example,
  SQLite permits `WITH c AS (SELECT 1) INSERT INTO t SELECT * FROM c`, not
  [an INSERT with RETURNING as the body](https://www.sqlite.org/lang_returning.html#limitations_and_caveats).
  In PostgreSQL, semantic analysis also checks which statement owns the WITH.
  `WITH d AS (DELETE FROM t RETURNING id) INSERT INTO u SELECT * FROM d`
  is valid. Moving WITH after `INSERT INTO u` attaches it to the source
  SELECT, so the unit is opaque with an `unsupported` diagnostic at `d`.
  Extra parentheses around a whole query do not create a new owner; a
  set-operation arm or subquery does. The raw grammar remains syntax-only.
- An INSERT, UPDATE or DELETE inside a CTE sees preceding CTEs in the same
  WITH. For example, in `WITH q AS (SELECT 7 AS x), i AS (INSERT INTO u
  SELECT x FROM q RETURNING x) SELECT * FROM i`, the writer reads the CTE,
  not a physical table named `q`. A schema-qualified source remains a
  physical read. PostgreSQL WITH RECURSIVE also permits forward references;
  DuckDB 2.0.1 rejects modifying CTEs in WITH RECURSIVE. For UPDATE and
  DELETE, PostgreSQL targets the physical table even under an identically
  named CTE; DuckDB rejects that CTE as a target, so Occam fences it.
- In `CREATE TABLE y AS WITH … SELECT … WITH NO DATA`, neither DuckDB nor
  PostgreSQL populates `y`. DuckDB still executes top-level INSERT, UPDATE
  and DELETE CTEs, even if unused. PostgreSQL skips them. A read-only
  source binds schema without a data dependency in both cases.
- DuckDB 2.0 also accepts [COPY TO](https://duckdb.org/docs/2.0/sql/statements/copy)
  in a nonrecursive top-level WITH. Occam models table and query sources,
  literal file destinations and optional parenthesized options. Even an
  unused export can write a file: `WITH e AS (COPY t TO 'out.csv') SELECT 1`
  reads `t` and sets a global `ExternalCopyToBarrier`, not a table write.
  Plain EXPLAIN does not run the export; EXPLAIN ANALYZE and even
  CREATE TABLE AS ... WITH NO DATA can. A COPY CTE source can own a
  read-only WITH, not another write. COPY FROM bodies, dynamic paths,
  streams and COPY alongside a DML CTE stay opaque. `--dump-facts` does
  not execute SQL; the DuckDB result oracle disables external access
  and cannot verify files.
- CTE `AS MATERIALIZED` and `AS NOT MATERIALIZED` are explicit dialect
  features. PostgreSQL, SQLite and DuckDB allow both. ClickHouse allows only
  `AS MATERIALIZED` in its grammar; whether the engine materializes the
  CTE depends on `enable_materialized_cte`. MySQL and MariaDB allow neither hint. Plain
  `AS (…)` is unchanged.
- The `GROUPS` window frame is supported by PostgreSQL, SQLite, DuckDB, and
  the ClickHouse 26.8+ profile. MySQL and MariaDB reject it at the frame
  keyword in both inline and named windows. `ROWS` and `RANGE` are unchanged.
- PostgreSQL, SQLite and DuckDB accept window frame `EXCLUDE CURRENT ROW`,
  `GROUP`, `TIES`, and `NO OTHERS`. The AST retains the explicit rule and
  its source span, including explicit `NO OTHERS` versus omission.
  MySQL, MariaDB and ClickHouse reject the clause at `EXCLUDE`.
- PostgreSQL 18 allows a name or schema-qualified collation suffix on a
  standalone index key or ON CONFLICT inference key, before sorting/null
  modifiers. A table-level PRIMARY KEY or UNIQUE key does not accept
  that suffix. SQLite retains its identifier or single-quoted collation
  names. The AST records the written collation expression; actual index
  eligibility and collation semantics remain engine behavior.
- DuckDB 2.0 accepts trailing commas in ordinary explicitly delimited
  lists (tuples, list and struct literals, function arguments, column
  declarations, and similar lists). The closing delimiter still belongs
  to the surrounding grammar; a missing first item or repeated commas
  is not permitted. Empty `IN ()` is independently supported. Fixed-arity
  special syntax is unchanged. Open lists ending at a subsequent query
  clause remain separately modeled.
- PostgreSQL permits an empty target list after `SELECT` and `SELECT ALL`.
  A zero-column result can still have rows; its `FROM`, filters and ordering
  retain their dependencies. `DISTINCT` and `DISTINCT ON` still require a
  target list; commas are not recovered as empty projections.
- PostgreSQL `GROUP BY ALL` / `GROUP BY DISTINCT` are quantifiers on an
  explicit grouping list. `DISTINCT` deduplicates grouping sets, not the
  final result rows. DuckDB and ClickHouse's standalone `GROUP BY ALL`
  instead use projection grouping keys, with its own AST case.
- `INSERT ... DEFAULT VALUES` is a separate source form in PostgreSQL,
  SQLite, and DuckDB. MySQL/MariaDB use empty rows such as
  `INSERT INTO t () VALUES ()` instead. ClickHouse does not support the
  `DEFAULT VALUES` source form.
- MySQL/MariaDB accept `INSERT` and `REPLACE` with `SET` assignments or
  singular `VALUE`. The AST preserves SET assignment order and the written
  VALUE/VALUES keyword. SET is not rewritten to a positional row; its
  expressions are visited, but positional column edits do not apply.
- MySQL permits `ORDER BY` and `LIMIT` on single-table UPDATE only. Joined
  or comma-separated targets are multi-table syntax even when SET writes to
  just one table, including if the targets are parenthesized. The current
  MariaDB profile continues to allow these clauses on multi-table UPDATE.
- MariaDB 13.1 accepts single-table UPDATE ... RETURNING; MySQL does not.
  MariaDB rejects RETURNING on joined or comma-separated UPDATE targets.
  The returning expressions share ordinary DML output dependency analysis;
  calls to unmodeled functions such as OLD_VALUE retain a conservative fence.
- PostgreSQL [19.0's ROWS FROM production](https://www.postgresql.org/docs/19/sql-select.html)
  is one FROM item, optionally `LATERAL`. Its nonempty list of named function
  applications accepts a per-function `AS (name type [COLLATE name], ...)`,
  optional group-wide `WITH ORDINALITY`, and ordinary result-column aliases.
  An outer typed RECORD list is allowed only for one function without a
  child definition or ordinality. SQL special expressions such as `CAST`
  inside the group are not modeled as named function applications.
- MariaDB 13.1 uses [its own CTE CYCLE production](https://mariadb.com/docs/server/reference/sql-statements/data-manipulation/selecting-data/common-table-expressions/with):
  `CYCLE key [, key ...] RESTRICT` after each CTE's closing parenthesis
  within `WITH RECURSIVE`. A CTE in that list need not reference itself.
  There is no `SEARCH` or PostgreSQL-style `SET ... USING` in this form.
  Keys are output column names; existence and uniqueness are checked by
  the engine.
- MariaDB [system-time selectors](https://mariadb.com/docs/server/reference/sql-structure/temporal-tables/system-versioned-tables)
  belong to a named or derived query input, after `PARTITION` and before its
  alias and index hints. `AS OF`, `ALL`, `FROM ... TO`, and `BETWEEN ... AND`
  are distinct; temporal points accept optional `TIMESTAMP` or
  `TRANSACTION` units. MariaDB's separate `DELETE HISTORY FROM name [alias]`
  accepts an optional `BEFORE SYSTEM_TIME` point with the same expression and
  units, and can use a leading `WITH`. It has no ordinary DELETE tail.
  Legacy index hints and explicit partition selection on the purge target
  are recognized as unsupported; they do not fall back to ordinary DELETE.
- MySQL/MariaDB named query factors accept `PARTITION (p0, ...)`
  before their optional alias, and legacy `USE`, `FORCE`, or `IGNORE`
  `INDEX`/`KEY` hints after the alias, optionally scoped by
  `FOR JOIN`, `FOR ORDER BY`, or `FOR GROUP BY`. Only `USE` allows
  an empty list. These are separate AST nodes with source spans, not
  generic expressions or hints attached to derived factors. DML-target
  modifiers, modern optimizer hints, and MariaDB temporal clauses are
  separate grammar.
- MySQL and MariaDB recognize `LOCK IN SHARE MODE` as a distinct query-tail
  form. MySQL's legacy spelling takes no `OF` list or wait suffix; these are
  available with `FOR SHARE`. MariaDB's legacy spelling allows `WAIT n`,
  `NOWAIT`, or `SKIP LOCKED`, but no `OF` list.
- `parseScript` returns the first error and omits client delimiter directives.
  `parseScriptUnits` returns each split unit with its own parse result and span,
  including recognized delimiter directives. Invalid UTF-8 fails the whole
  script. An unterminated lexical construct is reported on the trailing unit.

## Grammar references

One canonical latest-stable entry point per dialect (provenance only; zero
runtime version axis); topic pages and pinned grammar sources are referenced
from these releases:

| Dialect | Pinned release / tag | Official grammar index |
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
| `Occam.Frontend.Lexer` | Single-pass tokenizer; preserves whitespace/comments as trivia and exact source spans. |
| `Occam.Frontend.Splitter` | Splits top-level statements on the active delimiter at nesting depth zero; keeps compound routine/trigger/CASE blocks whole. |
| `Occam.Frontend.AST` | Public re-export facade for the syntax-tree domain modules below; names retain raw spelling and exact spans. |
| `Occam.Frontend.AST.Expr` | Names, literals, expressions, type names, ordering, and index-key nodes. |
| `Occam.Frontend.AST.Query` | Query, CTE, SELECT, FROM/JOIN, and query-tail nodes. |
| `Occam.Frontend.AST.DML` | INSERT, UPDATE, DELETE, and MERGE nodes. |
| `Occam.Frontend.AST.DDL` | CREATE, DROP, ALTER, and schema-object nodes. |
| `Occam.Frontend.AST.Statement` | Statement sum type and session/utility statement nodes. |
| `Occam.Frontend.Parser` | Entry points `parseUnit`/`parseScript`; handles trivia stripping, delimiter directives, and statement-end checks. |
| `Occam.Frontend.Parser.Core` | `P` monad, token/name primitives, list combinators, dialect gates, opaque-body scanners. |
| `Occam.Parser.Grammar` | Declarative `GrammarProfile` (`Support` = `Native \| ParseOnly \| Unsupported`) across tables, queries, expressions, DDL, DML, utilities, and built-ins. |
| `Occam.Parser.Builtins` | Declarative per-DBMS built-in function registry (`FnPureDeterministic`, `FnVolatileReadOnly`, `FnSequence`, `FnTableGenerator`, `FnExternalIO`, `FnSessionEffect`). |
| `Occam.Frontend.Parser.Expr` | Pratt expressions, `INTERVAL` syntax modes, type names, windows, ordering, index keys. |
| `Occam.Frontend.Parser.SpecialFuncs` | SQL keyword-argument built-in functions (`EXTRACT`, `SUBSTRING`, `TRIM`, `OVERLAY`, `XML*`, `JSON_*`, `JSON_TABLE`), curried calls, `VARIADIC`, named args. |
| `Occam.Frontend.Parser.Query` | WITH/CTE, SELECT (incl. `* EXCLUDE/EXCEPT/REPLACE`), VALUES/TABLE/FROM-first bodies, FROM/JOIN, query tail (`WITH TOTALS`, `LIMIT BY`, `FORMAT`). |
| `Occam.Frontend.Parser.Stmt` | Statement dispatch, INSERT/UPDATE/DELETE/MERGE, session/utility statements (`COMMENT`, `VACUUM`, `REINDEX`, `DO`, `CALL`, `DESCRIBE`/`SUMMARIZE`, `EXISTS`, `EXCHANGE`). |
| `Occam.Frontend.Parser.DDL` | CREATE/DROP/ALTER, column/table definitions (incl. MariaDB `ROW START/END`, CH `MATERIALIZED`/`ALIAS`). |
| `Occam.Frontend.Context` | Per-statement analysis context, identifier normalization, and source slicing. |
| `Occam.Frontend.Semantics.*` | Pure-Haskell semantic fact extraction (catalog ops, session/tx effects, barriers). |
| `Occam.Frontend.Edits.*` | Exact-span intra-statement edit generation with typed priority tiers (`EditTier`). |
| `Occam.Frontend.Columns.Analysis` | Per-unit column geometry, star projection, and unknown-source recovery. |
| `Occam.Frontend.Columns.Edits` | Single-point `EditColumn` extraction and exact list-item span geometry. |
| `Occam.Frontend.Columns.Assemble` | Stable facade for script-wide atomic `ColumnTarget` assembly. |
| `Occam.Frontend.Columns.Assemble.Build` | Single forward pass collecting references and safety fences. |
| `Occam.Frontend.Columns.Assemble.Scope` | Relation generations, table scopes, and definition planning. |
| `Occam.Frontend.Columns.Assemble.Target` | Validates candidate sites and constructs atomic column bundles. |
| `Occam.Frontend.Columns.Assemble.Types` | Shared assembly records and block reasons. |
| `Occam.Frontend.Pipeline` | Top-level pure-Haskell `parseFrontend` pipeline invoked directly by `Occam.Parser`. |

## Span and trivia contract

- Offsets are 0-based byte offsets into the original UTF-8 input; spans are
  half-open `[start, end)`. `Span` validation rejects out-of-range and
  mid-codepoint boundaries.
- The lexer keeps whitespace and comments as `TokTrivia`; the splitter slices
  the token vector without dropping span positions; parsers receive only
  substantive tokens.
- A statement span starts at its first substantive token and ends at its last
  substantive token. Leading/trailing trivia and the delimiter are excluded.
  Comments **between** statement tokens are inside the span.
- Expression/node spans cover the full node text, so comments between operands
  are included (for example `a /* c */ + b`).
- At end of input, a missing token produces a zero-width span at the unit end.
- Opaque bodies (`OpaqueBody`) record the consumed byte range; their internals
  are not parsed.
- Names keep `namePartRaw` (quotes included when quoted) and
  `namePartQuoted`; case folding is a consumer decision.

## Column assembly (Haskell API)

Use `parseFrontend` or `parseSQL` with `parseColumnBundles = True` and read
`parsedColumns`. The parser supplies the original tokens, AST, identifier
rules and semantic facts from one analysis. Column sites use absolute byte
offsets; missing declaration spans (e.g. inferred CTAS names) are not edits.

For low-level callers, `assembleColumnsWith sql` now takes `[ColumnInput]`
instead of `[(StatementUnit, Maybe PreParsedUnit)]`. Pass `AnalyzedUnit stmt
semantics parsed` for a matched parse, or `OpaqueUnit stmt` when unavailable.
Keep every statement in script order: opaque units retain their position
and fence table-column edits. Assembly no longer guesses a dialect, reparses
a fragment, or reconstructs geometry from edit labels.

## Dialect dispatch

`Occam.Parser.Dialect` supplies each dialect's `LexicalProfile`,
`IdentifierProfile`, keyword table, declarative `GrammarProfile`
(`Occam.Parser.Grammar`, with tri-state `Support = Native | ParseOnly | Unsupported`),
declarative built-in catalog (`Occam.Parser.Builtins`), and `SemanticsProfile`.
Parser productions query `GrammarProfile` / `BuiltinCatalog` via
`requireSupport`, `allowSupport`, `asksGrammar`, and `requireBuiltinP`,
reporting `ParseUnsupported` with the offending construct and dialect name.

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
| `DROP MATERIALIZED VIEW` | yes | no | no | no | no | no |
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

- Queries: WITH/CTE (query or DML body), SELECT list, `SELECT INTO` table form,
  `DISTINCT ON`, FROM/joins (including LATERAL on a parenthesized query, table
  function, `ROWS FROM`, `JSON_TABLE` or `XMLTABLE`, not on a named table or
  a parenthesized join), `TABLESAMPLE`,
  GROUPING SETS/ROLLUP/CUBE, `FOR UPDATE/SHARE/NO KEY UPDATE/KEY SHARE`,
  `LIMIT/OFFSET/FETCH`, set operations.
- Infix `jsonb ? text` is modeled as a binary existence operator, with
  PostgreSQL's left-associative precedence for ordinary symbolic operators.
  The AST identifies the spelling, not the operator overload PostgreSQL resolves.
  A bare prefix `?` is not a PostgreSQL parameter; use `$n`. The existing
  handling of `?|` and `?&` is unchanged. Other multi-character symbolic
  operators containing `?` (including `@?`) stay intact and are unsupported.
  Wildcard expansions `*` and `(expr).*` are not operands; a qualified
  `t.*` can denote a composite value. Such an operand reads the entire
  bound row, even alongside explicit column references; column reduction
  does not try to decompose it. This does not change tokenization of other
  PostgreSQL operators or add qualified `OPERATOR(...)` syntax.
- DML: INSERT with `ON CONFLICT`, UPDATE ... FROM, DELETE ... USING, MERGE,
  RETURNING. In PostgreSQL assignment targets, a field or subscript path
  begins with a target column, not a table or alias. UPDATE, conflict
  updates, and MERGE update actions accept field paths, subscripts and
  slices, including inside tuple targets. The parser does not resolve
  column existence, field types, or type-specific subscripting rules.
- DDL: CREATE/DROP/ALTER TABLE, INDEX (name optional, `INCLUDE`, partial
  `WHERE`), VIEW, SEQUENCE, SCHEMA, DATABASE, TYPE (composite, enum, range,
  shell), DOMAIN, STATISTICS (optional name, stats kinds, `FROM ONLY` vs `*`),
  FUNCTION/PROCEDURE, TRIGGER, RULE, POLICY, partitions, RLS.
- Utility: COPY, ANALYZE, VACUUM, SET (`SESSION`/`LOCAL`, `TO`, `ON`/`OFF`..`NONE`,
  unreserved names/literals; rejects reserved words and compound expressions),
  transactions/savepoints, `SET CONSTRAINTS { ALL | name [, ...] }
  { DEFERRED | IMMEDIATE }` (without a `SESSION` or `LOCAL` prefix),
  PREPARE, EXECUTE, DEALLOCATE, NOTIFY, TRUNCATE, EXPLAIN. See the
  [constraint timing model](DIALECTS.md) for its semantic boundaries.

### MySQL

- In MySQL 8.4 a statement-leading `WITH` can prefix `SELECT`, `UPDATE`,
  or `DELETE`. For `INSERT` and `REPLACE`, put it after the target (and
  optional target columns), at the start of the source query. A
  statement-leading `WITH` before either write is rejected at its verb.
- Queries: WITH/CTE, SELECT (including `INTO @user_var`), `TABLE t`, `VALUES ROW(...)`, joins, LATERAL,
  `LIMIT offset,count`, DISTINCT, GROUP BY/HAVING, window/OVER; `GROUP_CONCAT`
  with `ORDER BY` and string/hex/bit `SEPARATOR` literals (`LIMIT` in `GROUP_CONCAT`
  and `QUALIFY` are rejected, as MySQL 8.4 only enables `QUALIFY` with the experimental
  `hypergraph_optimizer`).
- Window calls retain omitted or explicit `RESPECT NULLS`. An after-call
  `IGNORE NULLS` is reported as unsupported at `IGNORE`, since MySQL 8.4
  recognizes but does not implement it. This does not change DuckDB's
  argument form or ClickHouse's suffix form.
- MySQL 8.4 accepts both `GROUP BY keys WITH ROLLUP` and the distinct
  whole-clause form `GROUP BY ROLLUP(keys)`, with a non-empty key list.
  The forms cannot be combined or extended by a trailing key after the
  prefix call. Query-level `ORDER BY` (including grouping indicators) and
  `LIMIT` remain available. This does not enable `CUBE` or `WITH TOTALS`.
- DML: INSERT with optional `IGNORE` and `ON DUPLICATE KEY UPDATE` (including
  `INSERT ... VALUES ROW(...)`), multi-table UPDATE/DELETE (`ORDER BY` /
  `LIMIT` / `RETURNING` rejected on multi-table `DELETE`), `RETURNING` is
  rejected.
- MySQL and MariaDB accept `INSERT [LOW_PRIORITY | HIGH_PRIORITY] [IGNORE] [INTO]`
  and `REPLACE [LOW_PRIORITY] [INTO]`. Priority affects scheduling, not
  single-session dependencies. `DELAYED` remains unsupported.
- MySQL-family UPDATE/DELETE take a count-only `LIMIT` where the clause is
  allowed. The count can be an unsigned integer, prepared-statement `?`, or
  a stored-routine variable (also a local row-variable field in MariaDB).
  Unlike SELECT pagination, neither `LIMIT offset,count` nor
  `LIMIT count OFFSET offset` is a DML clause.
- DDL: CREATE/DROP/ALTER TABLE (`DROP TEMPORARY TABLE`), INDEX (including FULLTEXT, prefix lengths, and
  double-parenthesized functional key parts `((expr))`), VIEW (`ALGORITHM`),
  DATABASE, TRIGGER, FUNCTION/PROCEDURE, table options (`ENGINE`, `DEFAULT
  CHARSET`, `COLLATE`, `AUTO_INCREMENT`, ...).
- Utility: SET (including `SET NAMES`, `CHARACTER SET`, scoped values),
  transaction control, PREPARE/EXECUTE/DEALLOCATE, ANALYZE, OPTIMIZE, RENAME
  TABLE, SHOW, TRUNCATE, EXPLAIN; `RESET` is rejected.
- MySQL and MariaDB share `COMMIT`/`ROLLBACK [WORK] [AND [NO] CHAIN]
  [[NO] RELEASE]` (confirmed in MySQL 26.10 and MariaDB 13.1). The two
  positive modifiers cannot be combined; rollback to a savepoint is separate.
  Explicit `AND CHAIN` or `AND NO CHAIN` with `NO RELEASE` has the
  corresponding transaction effect. Positive `RELEASE` and `NO RELEASE`
  with omitted `CHAIN` retain an AST and a conservative barrier: the former
  closes the connection and the latter still depends on `completion_type`.

### MariaDB

- MariaDB's current GA profile allows a statement-leading `WITH` before
  `SELECT`, `UPDATE`, and `DELETE`; the two DML forms were introduced in
  MariaDB 12.3. Like MySQL, MariaDB places a `WITH` for `INSERT` or
  `REPLACE` at the beginning of the source query after the target and
  rejects a statement-leading `WITH` before those verbs.
- Same statement families as MySQL, with MariaDB extensions: `TABLE t`
  queries, `RETURNING` after INSERT/REPLACE and single-table DELETE,
  `GROUP_CONCAT(... SEPARATOR ... [LIMIT ...])`, `PASSWORD()`,
  `CREATE [OR REPLACE] SEQUENCE`/`INDEX`/`DATABASE`/`SCHEMA`, `DROP TEMPORARY TABLE/SEQUENCE`,
  `PREPARE ... FROM` expressions, `USING HASH` index methods, expression index keys `(f(col))`,
  and `ALTER TABLE ... ALGORITHM=...`. `LATERAL` is not accepted; `WITHIN GROUP
  (ORDER BY ...)` requires an `OVER (...)` window specification.
- `ON DUPLICATE KEY UPDATE`, `FULLTEXT`, and index prefix lengths apply as in
  MySQL.
- Joined UPDATE may use count-only `LIMIT`. A single-table DELETE places
  `LIMIT` before `RETURNING`.
- The MariaDB profile accepts `GROUP BY keys WITH ROLLUP`, not
  MySQL's prefix `ROLLUP(keys)`. Individual grouping keys may use `ASC`
  or `DESC`; the same SELECT cannot use query-level `ORDER BY` with
  `WITH ROLLUP`. Bare parentheses do not create a separate sort scope.
  An outer derived query or compound result may order the rows.

### SQLite

- Queries: WITH/CTE (`MATERIALIZED`/`NOT MATERIALIZED`), SELECT, `VALUES`,
  joins (including RIGHT/FULL), LIMIT `offset,count`, window functions,
  aggregate `ORDER BY` and `FILTER`, `IN ()`.
- DML: INSERT/REPLACE, UPSERT (`ON CONFLICT`), UPDATE ... FROM, DELETE,
  RETURNING.
- DDL: CREATE/DROP TABLE (`STRICT`, `WITHOUT ROWID`), INDEX (partial),
  VIEW, VIRTUAL TABLE, TRIGGER (body opaque), ALTER TABLE ADD/DROP/RENAME
  COLUMN and RENAME TO, plus ALTER COLUMN SET/DROP NOT NULL (SQLite 3.53).
  SQLite 3.54 also accepts `ADD [CONSTRAINT name] CHECK (expr)`,
  `DROP CONSTRAINT name` and `SET NOT NULL ON CONFLICT action`.
  An ALTER that must validate existing rows can parse successfully and
  still appear as `unverified-alter` in lint output.
- Utility: PRAGMA, ATTACH/DETACH, VACUUM (including `INTO`), ANALYZE,
  transactions/savepoints, EXPLAIN.
- `PRAGMA table_info` and `table_xinfo` emit schema reads for one ordinary
  table or view name, including explicit `main` and `temp` qualifiers.
  Unqualified definitions and explicit `main` names share a catalog entry.
  Internal `sqlite_` names and explicit attached-schema metadata queries
  use conservative barriers. See the [SQLite PRAGMA documentation](https://www.sqlite.org/pragma.html#pragma_table_info)
  and [object name resolution](https://www.sqlite.org/lang_naming.html).

### DuckDB

- Queries: WITH/CTE, SELECT, `TABLE`, `VALUES`, `FROM`-first queries with optional
  projection, filtering, grouping, and window clauses, LATERAL,
  `ASOF [INNER | LEFT [OUTER] | RIGHT [OUTER]] JOIN` with ON or USING,
  `SEMI JOIN` / `ANTI JOIN` (ON, USING, NATURAL), `TABLESAMPLE`, `DISTINCT ON`, `QUALIFY`, window
  functions, set operations, PIVOT/UNPIVOT, `GROUP_CONCAT`. DuckDB also accepts ASOF
  FULL, SEMI, and ANTI joins, which Occam does not model.
- DML: INSERT including `OR IGNORE` or `OR REPLACE` (neither combines with
  `ON CONFLICT`), UPDATE ... FROM, DELETE ... USING, MERGE, RETURNING.
- DDL: CREATE/DROP/ALTER TABLE, INDEX, VIEW, SEQUENCE, SCHEMA, MACRO
  (`CREATE MACRO ... AS TABLE`), TYPE (`ENUM`, `STRUCT(...)`, `UNION(...)`,
  type aliases; rejecting combined `OR REPLACE` + `IF NOT EXISTS`), `CREATE OR REPLACE`
  table/view/macro/type.
- Utility: ATTACH/DETACH (including `IF NOT EXISTS`), COPY, ANALYZE, VACUUM,
  SET (`SESSION`/`GLOBAL`, `TO`, `OFF`/`YES`/`NO`/`MEMORY`/`NONE`; rejects `LOCAL`, `ON`, `ALL`),
  PRAGMA, PREPARE/EXECUTE/DEALLOCATE, EXPLAIN.

### ClickHouse

- Queries: SELECT with `PREWHERE`, `QUALIFY`, `SETTINGS`, `FORMAT`, `FINAL`,
  `SAMPLE ... [OFFSET ...]`, `FROM`-first queries (`FROM t SELECT ...`),
  `ARRAY JOIN`/`LEFT ARRAY JOIN`, `GLOBAL` and strictness join modifiers,
  ASOF joins (`ASOF LEFT JOIN` and `LEFT ASOF JOIN`; `ASOF RIGHT JOIN` is
  rejected to match ClickHouse execution), `DISTINCT ON`,
  `GROUPING SETS`/`ROLLUP`/`CUBE`, trailing SELECT-list commas, window
  functions, `FILTER (WHERE ...)`, lambda expressions, `.:` typed path casts,
  array subscripts (`LATERAL` subqueries are rejected).
- `ALL` and `ANY` may precede or follow the join direction; `ANY FULL` and
  `FULL ANY` are not implemented by ClickHouse. `SEMI` and `ANTI` allow
  `LEFT` and `RIGHT` in either order and default to `LEFT` without an
  explicit direction. `OUTER`, if written, follows the direction and
  strictness. Occam rejects two explicit strictnesses rather than silently
  overwriting the first. Explicit `LOCAL` and `ONLY` forms are not modeled.
- A single leading bare `ORDER BY ALL` is distinct from a quoted name or
  an ordinary key in a comma-separated list. Occam keeps both the projection
  keys (the native default) and a possible lowercase `all` column read when
  `enable_order_by_all = 0`, without guessing the session's setting.
- Each explicit query `ORDER BY` term can use `COLLATE 'locale'` (or a
  dollar-quoted locale) after its optional sort direction and `NULLS` clause,
  before any `WITH FILL`. The locale is not a SQL expression. This does not
  add collation to `ORDER BY ALL`, window/aggregate ordering, table keys, or
  ordinary ClickHouse expressions. Native window-order collation and prefixed
  byte-string locale literals are outside this profile's supported syntax.
  Opaque engine tails keep their original text without validating storage keys.
  ClickHouse validates the locale and key type.
- `[GLOBAL] PASTE JOIN` pairs the left and right inputs by their row
  positions and exposes both sets of columns. It does not accept
  `ON`, `USING`, `NATURAL`, or join strictness. Write a quoted or
  explicit `AS paste` alias when the name would otherwise start the operator.
- An explicit `GROUP BY` key list (or `GROUP BY ALL`) accepts one
  `WITH ROLLUP` or `WITH CUBE`; `WITH TOTALS` may appear on either side of
  that modifier. Each suffix keeps its own source span and belongs to the
  grouping clause, before `HAVING`. Duplicate modifiers and combinations
  with another expansion are rejected. Prefix `ROLLUP(...)` and `CUBE(...)`
  still accept `WITH TOTALS`; `GROUPING SETS` does not. This does not add
  suffixes to implicit global aggregation (no written `GROUP BY`) or change
  the existing grammar for mixed prefix constructs. Other dialect profiles
  reject these suffixes explicitly; their accepted forms are unchanged.
- ClickHouse `INTERVAL` supports expression operands such as `n + 1` and
  `a[idx]` with an explicit unit, including ClickHouse aliases like `DD` and
  `SQL_TSI_DAY`. Larger fields such as `DECADE` belong to `EXTRACT`, not
  this unit list. Contextual `INTERVAL` columns and calls remain ordinary
  expressions. A leading sign or parenthesized operand that also forms an
  ordinary expression retains the existing bounded dispatch: place compound
  operands inside parentheses (for example `INTERVAL (1 + 2) DAY`).
  Full dispatch for native forms such as `INTERVAL +1 * 2 DAY` and
  `INTERVAL (1)::Int32 + 2 DAY`, plus compound string ranges, is not modeled.
- DML: INSERT, local lightweight `UPDATE table SET ... [IN PARTITION ...] WHERE ...`
  and `DELETE FROM table [IN PARTITION ...] WHERE ...`, and separate heavyweight
  `ALTER TABLE ... UPDATE/DELETE` mutations. Lightweight statements require a
  predicate, may append literal or `DEFAULT` settings, and accept a single
  partition selector (a literal, tuple, direct cast of one, or `ID '...'`).
  The pinned 26.8 parser does not accept comma-separated partition selectors
  (newer releases do). Distributed `ON CLUSTER`, `PARTITION ALL`, structured
  settings, and query parameter substitution are not modeled. No `RETURNING`.
- DDL: CREATE/DROP/ALTER TABLE (including `ENGINE`, `SETTINGS`, projections,
  skipping indexes, partitions, trailing `ALTER TABLE ... SETTINGS`),
  DROP `TEMPORARY TABLE`/`VIEW`, CREATE `[TEMP|OR REPLACE]` VIEW, CREATE
  `[OR REPLACE]` MATERIALIZED VIEW (`TO`, `ENGINE`, `SETTINGS`, `POPULATE`;
  `CREATE TEMPORARY MATERIALIZED VIEW` and `DROP MATERIALIZED VIEW` are
  rejected), CREATE `[OR REPLACE]` FUNCTION, DATABASE, sequences are not
  supported, RENAME TABLE.
- Utility: ATTACH/DETACH objects, OPTIMIZE TABLE, SHOW, TRUNCATE, USE, SET
  (literal/boolean/`NULL`/`DEFAULT` values only; rejects scopes, `TO`, bare keywords, and compound expressions),
  EXPLAIN, `SYNC` drop/detach modifiers.

- `OPTIMIZE TABLE ... DEDUPLICATE BY` accepts a nonempty list of column
  names, `*`, and `COLUMNS` with names or a regex. Star and COLUMNS support
  repeated `EXCEPT [STRICT]` name or regex exclusions. BY does not accept
  arbitrary SQL expressions or APPLY/REPLACE. ClickHouse OPTIMIZE shares
  the literal/tuple/cast and `PARTITION ID '...'` syntax of lightweight DML.
  BY with ON CLUSTER, star LIKE/ILIKE, prefixed byte-string regexes, query
  parameters, and additional utility tails such as CLEANUP or SETTINGS/FORMAT
  are not modeled here. ClickHouse checks the expanded set, including its
  required sorting and partition keys.

- ClickHouse scalar expressions accept `{name:Type}` as a typed value atom,
  with a bare ASCII identifier (letter or underscore first) and a located data type (simple names, including
  quoted spellings, and nested/literal arguments such as
  `Map(String, Array(Nullable(UInt8)))` and named `Tuple` fields).
  The engine resolves the type, binding and decoding. A parameter is not a
  relation, column, or numeric ORDER BY/GROUP BY ordinal. Exact unquoted
  `{name:Identifier}` dynamically supplies a name and is unsupported in
  modeled expression, relation and alias positions. Specialized type
  arguments (such as enum definitions and JSON paths), trailing type-argument
  commas, multi-word type names, dedicated partition/utility selector forms and
  lightweight-DML parameter settings are outside this production. Query-local
  `SETTINGS param_name='...'` bindings outlive generic SETTINGS clause edits.
  See ClickHouse stable 26.11.11.13
  [substitution and identifier parsers](https://github.com/ClickHouse/ClickHouse/blob/v26.11.11.13-stable/src/Parsers/ExpressionElementParsers.cpp#L2480-L2522)
  and [data type parser](https://github.com/ClickHouse/ClickHouse/blob/v26.11.11.13-stable/src/Parsers/ParserDataType.cpp#L247).
  A compact numeric tuple selector uses `({name:Tuple(UInt8)}).1`; bare `}.1`
  lexes as a leading-dot number in ClickHouse.

- ClickHouse accepts `OFFSET expr [ROW | ROWS]` without a global LIMIT, and
  `FETCH {FIRST | NEXT} expr {ROW | ROWS} {ONLY | WITH TIES}`. FETCH needs an
  explicit count; when preceded by OFFSET it also needs the OFFSET row suffix.
  WITH TIES requires ORDER BY in that SELECT; ONLY does not. These are distinct
  from ordinary `LIMIT ... OFFSET expr` and per-group `LIMIT ... BY`. A
  `LIMIT ... BY ... FETCH` may cap the combined groups, but a global LIMIT
  plus FETCH is not modeled: ClickHouse can overwrite one count with the other.
  Parenthesize individual SELECT arms that paginate in a compound query. Other
  standalone parenthesized tails are not accepted. The analyzer does not evaluate
  numeric bounds (ClickHouse also has engine-specific signed and fractional
  limits). See the [OFFSET/FETCH reference](https://clickhouse.com/docs/reference/statements/select/offset)
  and [ClickHouse stable 26.11.11.13 query parser](https://github.com/ClickHouse/ClickHouse/blob/v26.11.11.13-stable/src/Parsers/ParserSelectQuery.cpp#L701-L801).

## Known unsupported and over-accepted forms

Unsupported forms fail with `ParseUnsupported` or `ParseUnexpectedToken`; they
are not silently re-emitted as opaque bodies unless listed as opaque.

- Cross-dialect: `CREATE/DROP` for `OPERATOR`/`COLLATION`/
  `ROLE`/`USER`/`TABLESPACE`/`PUBLICATION`/`SUBSCRIPTION`/`SERVER`/`FOREIGN
  TABLE`/`EVENT`, and `ALTER` forms outside `AlterAction`
  (`TYPE`, `DOMAIN`, and `STATISTICS` are `Native` in PostgreSQL/DuckDB with full
  `CREATE`/`ALTER`/`DROP` and `COMMENT ON` metadata tracking; `CREATE/DROP
  AGGREGATE/CONVERSION/EXTENSION`, `GRANT`/`REVOKE`, `COMMENT ON`, `CALL`/`DO`,
  `REFRESH MATERIALIZED VIEW`, `CREATE INDEX CONCURRENTLY`/`IF NOT EXISTS`, and
  `DROP FUNCTION`/`PROCEDURE`/`AGGREGATE` argument signatures are parsed, with
  unmodeled objects fenced via `ParseOnly` scoped barriers).
- PostgreSQL: `SELECT INTO` variants other than the table form, `ALTER TABLE
  ... SET (...)`, `ALTER TABLE ... ENABLE/DISABLE TRIGGER`, `CREATE TABLE ...
  LIKE` outside the parenthesized element list, and `DROP TABLE`/`DROP INDEX`
  option combinations outside the AST fields (`VACUUM (...)` options,
  `ALTER TABLE/VIEW ... OWNER TO` / `SET LOGGED` / row-level security,
  `ALTER TABLE ... ALTER [COLUMN] ... SET STATISTICS`, and
  `ALTER TABLE ... VALIDATE CONSTRAINT` are parsed).
- MySQL/MariaDB: `LOAD DATA`, `HANDLER`, `CREATE/DROP EVENT`,
  `CREATE/DROP SPATIAL`, `CHECK TABLE`, and multi-option `SHOW` forms beyond
  `ShowStmt`. `RETURNING` is rejected for MySQL and supported for MariaDB.
- SQLite: trigger bodies are parsed as statements only inside `BEGIN ... END`;
  `ALTER TABLE` allows one action. Column constraint changes beyond plain
  SET/DROP NOT NULL (including ADD/DROP CHECK constraints) are unmodeled; complex
  `CREATE VIRTUAL TABLE` module arguments may degrade to expression/column
  nodes; there is no `DELETE ... USING`.
- DuckDB: external-resource DDL outside `INSTALL`/`LOAD`/`CREATE SECRET`/
  `CREATE TYPE` (`ATTACH`/`DETACH ... IF EXISTS`, `SUMMARIZE`/`DESCRIBE`,
  `PIVOT`/`UNPIVOT`, and `CREATE SECRET`/`TYPE` are parsed).
- ClickHouse: `KILL`, `WATCH`, `ALTER TABLE ... FREEZE/UNFREEZE` and other
  actions outside `AlterAction` (`CREATE DICTIONARY`, `SYSTEM`, `EXISTS`,
  `EXCHANGE TABLES`/`DICTIONARIES`, `ON CLUSTER`, and `CREATE TABLE ... AS
  table_function` are parsed).
- Over-accepted in the current grammar:
  - `NULLS FIRST`/`LAST`, `OVER`, and bracket array literals still parse broadly
    in expression position (though `FILTER`/`OVER`/`WITHIN GROUP` are now rejected on
    PostgreSQL/DuckDB special value expressions such as `COALESCE` and `NULLIF`).
  - `NATURAL JOIN ... ON/USING` is now rejected across all dialects, `CROSS JOIN ...
    ON/USING` is rejected in PostgreSQL/DuckDB/ClickHouse, `FOR UPDATE`/`FOR SHARE`/
    `FOR NO KEY UPDATE`/`FOR KEY SHARE` are dialect-gated, `WITHIN GROUP` is gated to
    PostgreSQL, DuckDB, and (with `OVER`) MariaDB, `FILTER` is gated to PostgreSQL/SQLite/DuckDB/ClickHouse,
    `CREATE [TEMP|TEMPORARY|UNLOGGED]` is validated per object type and dialect, and
    PostgreSQL `ALTER TABLE RENAME` and `SET SCHEMA` are rejected when combined
    with other actions. Schema relocation models explicitly resolved ordinary
    permanent tables with explicitly named standalone indexes, directly named
    PRIMARY KEY/UNIQUE backing indexes, and column-owned sequences. Generated
    names, unproven USING INDEX attachments, uncertain owners and name conflicts
    remain conservatively fenced. PostgreSQL 18 temporal keys and PERIOD foreign
    keys keep their final range member distinct from equality members in the
    catalog. Dependencies retain the relevant relation histories and possible
    failed transaction tails; Occam does not evaluate overlaps, range coverage,
    eligibility of GiST operator classes, or exact deferred temporal-key checks.
    Temporal foreign keys require at least one ordinary equality member and
    PERIOD on both explicitly listed sides (or omit the parent list); only
    NO ACTION referential actions are supported.
    Ordinary `CREATE TABLE` also consults known
    explicitly named indexes and direct named key backing slots in the shared
    namespace, rather than assuming a table can replace them. Unknown generated
    names and additional uncertain namespace alternatives remain unmodeled.
  - Dialect-gated structures: multi-name `DROP TABLE` (`dropMultiTarget = Unsupported` on
    SQLite/DuckDB), SQLite `REFERENCES schema.t` (`tblForeignKeyAllowSchemaQual = Unsupported`),
    SQLite `CREATE TABLE (cols) AS SELECT` (`tblCtasColumnList = Unsupported`), transaction
    verbs/clauses (`TransactionGrammar`), and keyword built-ins (`SpecialFuncs.hs`) are now
    gated per engine; remaining broader productions are primarily obscure `ALTER TABLE` action
    combinations and minor utility suboptions.
- Lexical isolation (`LexicalProfile`): MySQL/MariaDB `--` requires a following
  whitespace/control byte (`lexDashDashRequiresSpace = True`), prefixed
  `B'`/`X'`/`N'`/`E'` and `U&'...'`/`U&"..."` literals are dialect-gated, and
  ClickHouse `.:`, PG/DuckDB `=>`, and SQLite `[...]` are gated per dialect.

## Seed conformance corpus

`test/seeds/` is the shared, reviewable conformance corpus for the six target
engines. It is independent of the Haskell test loader: each file is plain UTF-8
SQL whose blocks can also be fed directly to the real engine CLIs.

| File | Cases | Units | Status |
| --- | ---: | ---: | --- |
| `test/seeds/postgresql.sql` | 20 | 59 | representative branches + shared cases |
| `test/seeds/mysql.sql` | 11 | 23 | representative branches + shared cases |
| `test/seeds/mariadb.sql` | 12 | 24 | representative branches + shared cases |
| `test/seeds/sqlite.sql` | 14 | 35 | representative branches + shared cases |
| `test/seeds/duckdb.sql` | 15 | 38 | representative branches + shared cases |
| `test/seeds/clickhouse.sql` | 15 | 33 | representative branches + shared cases |
| `test/seeds/invalid.sql` | 85 | 85 | curated parser rejects |
| **Total** | **172** | **297** | **FULL — validated live against all six engines** |

### Block format

- A block starts at column zero with `-- @case: <globally unique id>`,
  immediately followed by `-- @dialects:` and `-- @units:`.
- `@dialects` is an exhaustive *accept* set: the same bytes must be accepted by
  every listed canonical engine. It is not a file-owner annotation. `invalid.sql`
  is the exception: its `@dialects` is the set expected to reject, while other
  profiles must not be assumed to reject.
- `@units` lists the splitter's expected units in order. Entries are
  `sql=<delimiter>` (for example `sql=;`, `sql=$$`, `sql=//`), bare `sql` for a
  final unit with no terminator, or `directive=<argument>` for a client
  `DELIMITER` directive (including `directive=;`).
- Exactly `N - 1` literal `-- @unit` lines mark inter-unit boundaries. They stay
  in the SQL body as ordinary comments; only `-- @case` starts a new block.
- Cases are self-contained and use unique object names. Setup statements are
  included only when the probed production needs them. Cross-block dependencies,
  external IO, network access, and databases outside the fixture are forbidden.
- Ordinary engine commands receive the original SQL bytes after the three
  metadata header lines, including `-- @unit` comments. They never receive a
  split or rewritten script.

### Coverage ledger

`make parser-check` runs the engine-free frontend/AST/corpus checks.
`nix develop .#syntax --command make syntax-check` runs the required
six-dialect conformance suite. `make syntax-check` inside an already
configured shell runs the same strict checks; it does not choose a fallback
environment. Without Make, use
`cabal test occam-test --test-options=--native --test-show-details=direct`.

Strict mode probes each oracle and reports the versions actually observed,
then runs unfiltered syntax and semantic stages with required case counts.
A missing or unusable oracle, failed startup or probe, unknown version, or
empty required group fails the run. PostgreSQL syntax uses real
`libpg_query` parser output; PostgreSQL semantic cases check Occam's model
and graph, not execution against a PostgreSQL server. The semantic cases for
SQLite, DuckDB, ClickHouse, MySQL, and MariaDB execute natively. No engine
version override or version-switching grammar is implied by this test entry
point.

The preflight uses in-process `libsqlite3`, `libduckdb`, `libpg_query`,
`clickhouse format` and `clickhouse local`, and isolated socket-only
MySQL/MariaDB servers and clients. The existing `.#syntax` shell provides
those tools on Linux. For local binaries use the usual overrides:
`OCCAM_SQLITE_LIB`, `OCCAM_PG_QUERY_LIB`, `OCCAM_DUCKDB_LIB`, `OCCAM_CLICKHOUSE_BIN`,
`OCCAM_MYSQLD_BIN`, `OCCAM_MYSQL_CLIENT_BIN`, `OCCAM_MARIADBD_BIN`,
`OCCAM_MARIADB_CLIENT_BIN`, and `OCCAM_MARIADB_INSTALL_DB_BIN` as needed.
The general `make test` target still includes existing product tests that
use SQLite and DuckDB, separate from the engine-free parser target.

| Dialect | Representative branches covered | Explicitly not yet covered |
| --- | --- | --- |
| PostgreSQL | identity/generated/`UNLOGGED` table DDL; `INCLUDE` + partial index; `CREATE`/`ALTER`/`DROP TYPE`/`DOMAIN`/`STATISTICS`; materialized views + `REFRESH`; range partitions; RLS/`POLICY`/`RULE`; `COMMENT ON` (table/view/column/type/domain/statistics/policy/schema); `VACUUM` options; `REINDEX`; `ON CONFLICT (key)` & `ON CONSTRAINT`; shared `MERGE`; `COPY`; `PREPARE`/`EXECUTE`/`DEALLOCATE`; `SET` var rules; transaction modes/savepoints; `FILTER`, `WITHIN GROUP`, `FOR NO KEY UPDATE SKIP LOCKED`, `DISTINCT ON`; dollar/E/U&/UTF-8 lexical; sequence/view/rename/CTE/`RETURNING`/`LIMIT`; temporal `PRIMARY KEY`/`UNIQUE` with `WITHOUT OVERLAPS` and `PERIOD` foreign keys (typed dependencies) | broader `ALTER TABLE` action combinations; `OPERATOR`/`CONVERSION` edge options |
| MySQL | table options, prefix/fulltext keys, MySQL 8.0/8.4 collation; shared fulltext/hash index and `ALTER ... ALGORITHM`; `GROUP_CONCAT(... [ORDER BY ...] [SEPARATOR ...])`; before-insert trigger; `ON DUPLICATE KEY UPDATE`; multi-table `UPDATE`; `VALUES ROW`; `DO` & `INTERVAL <expr> <unit>`; `DELIMITER $$` procedure, `//` function, and glued `AS a$$` tail; UTF-8 introducer/cast; shared view, rename, recursive CTE, comma/offset limits | view algorithms and standalone `ALTER` DDL; multi-table `DELETE`; utility `PREPARE`/`SET`/`EXPLAIN`/`ANALYZE`/`OPTIMIZE`/`SHOW`; JSON query forms; window aggregates; `INSERT ... RETURNING` is a curated reject only |
| MariaDB | shared sequence with PostgreSQL/DuckDB; shared fulltext/hash index with MySQL; shared `ALTER ... ALGORITHM`; `GROUP_CONCAT(... SEPARATOR ... [LIMIT ...])` & `PASSWORD()`; `GENERATED ALWAYS AS ROW START/END` + `PERIOD FOR SYSTEM_TIME` + `WITH SYSTEM VERSIONING`; `INSERT`/single-table `UPDATE ... RETURNING` shared with PostgreSQL/SQLite/DuckDB; `WITHIN GROUP (ORDER BY ...) OVER ()`; `PREPARE ... FROM` expression; `DO` & `INTERVAL <expr> <unit>`; `//` routine and glued `$$` tail; UTF-8 introducer/cast; shared view/rename/recursive CTE/limits | `DELETE ... RETURNING`; `TABLE` query; virtual-column `ALTER`; utility `SET`/`ANALYZE`/`OPTIMIZE`; JSON/fulltext query forms |
| SQLite | `STRICT` table; shared partial index; `ALTER ADD`/`DROP`/`RENAME COLUMN`; upsert + `RETURNING`; opaque trigger body; `PRAGMA`/`ATTACH`/`DETACH`/`VACUUM`/`REINDEX`; `BEGIN IMMEDIATE` + savepoints; window aggregates + `FILTER`; recursive CTE; comma vs `OFFSET` limits; bracket vs double-quote + UTF-8/blob lexical; shared view | virtual tables/FTS (deliberately excluded until optional build features are verified); `RIGHT`/`FULL` joins |
| DuckDB | `CREATE MACRO`, `CREATE OR REPLACE` table/macro/type (`ENUM`, `STRUCT`, `UNION`, alias); `SET` (`SESSION`/`GLOBAL`/`TO`/bare keywords); shared view; `INSERT`/`DELETE`/`UPDATE ... FROM ... RETURNING`; `FROM`-first query; `PIVOT`; `QUALIFY`; `ASOF RIGHT JOIN`; `* EXCLUDE`/`* REPLACE`; list comprehensions (`[x FOR x IN xs IF ...]`); `SUMMARIZE`/`DESCRIBE`; `VACUUM (ANALYZE)`; `ATTACH`/`DETACH`/`PRAGMA`/`PREPARE`/`EXECUTE`/`DEALLOCATE`; `COPY`; `GROUPING SETS`; `GROUP_CONCAT`; nested block comments, dollar/E lexical, sequence/merge/upsert/rename/CTE/limits | temporal/ASOF edge variants |
| ClickHouse | MergeTree with projection/TTL (`TTL d + INTERVAL ...`)/settings; `MATERIALIZED`/`ALIAS` generated columns; `CREATE [OR REPLACE] FUNCTION` lambda; materialized view `TO`; `INSERT ... SELECT` & `INSERT ... FORMAT`/`SETTINGS`; `ALTER ... UPDATE`/`DELETE`; `OPTIMIZE ... FINAL`; `EXCHANGE TABLES`; `EXISTS`; `DROP DICTIONARY ... ON CLUSTER`; `FROM`-first query; `PREWHERE`/`ARRAY JOIN`/`SETTINGS`/`WITH TOTALS`/`LIMIT BY`/`FORMAT`; `* EXCEPT`/`* REPLACE`; `FILTER`; `.:` typed path cast; `arrayMap` lambda; `GLOBAL`/`ANY`/`ANTI`/`SEMI`/`ASOF` joins; `GROUPING SETS` and trailing select-list comma; `DETACH`/`ATTACH`; UTF-8/cast/bare select; `DISTINCT ON`, `QUALIFY`, view | JSON/Dynamic options |
| Curated rejects | `DELIMITER;`; malformed `ALTER ... DROP KEY`; `BEFORE SELECT` trigger; missing routine body; `BEGIN FOOBAR`; ClickHouse `DROP MATERIALIZED VIEW`; SQLite `DELETE ... USING`; MySQL `INSERT ... RETURNING`; DuckDB `SAVEPOINT`, `SET LOCAL`, and `CREATE OR REPLACE TYPE IF NOT EXISTS`; PG `SET x = ALL/NULL`, `CREATE STATISTICS ... FROM ONLY t *`; MySQL `GROUP_CONCAT(... LIMIT ...)` and `PASSWORD()`; ClickHouse non-literal `SET` values; `NATURAL JOIN ... ON/USING`; non-locking `FOR UPDATE`; `CREATE TEMP POLICY`; PG multi-action `ALTER RENAME`; SQLite/MySQL and bare MariaDB `WITHIN GROUP`; `CROSS JOIN ... ON`; cross-dialect `* EXCLUDE`/`* EXCEPT`, `LIMIT ... LIMIT BY`, non-ClickHouse `WITH TOTALS`, non-MariaDB `ROW START`, PG/SQLite `INTERVAL <n> DAY`, empty `VACUUM ()`, non-DuckDB/SQLite list comprehension; Phase 3 special built-ins & transactions (invalid `NORMALIZE` forms, non-`AS` `TREAT`, numeric/quoted `EXTRACT` fields, un-escaped `SUBSTRING ... SIMILAR`, `SUBSTRING(s FOR ...)`, empty/multi-arg `TRIM`, empty `OVERLAY`, comma `POSITION`, dangling `XMLSERIALIZE ... NO`, `XMLTABLE ... NOT NULL NULL`, empty/mixed `JSON_OBJECT`, `JSON_EXISTS` `WRAPPER`/`RETURNING`, extra-arg/`EMPTY` `JSON_VALUE`, comma `JSON_OBJECTAGG`, unsupported `JSON_ARRAYAGG`, `JSON_SCALAR ... RETURNING`, SQLite `START TRANSACTION`, unchained `COMMIT AND CHAIN`) | Validated by the strict syntax stage |

## Verification

- `test/PgQueryOracle.hs` + `test/cbits/pg_query_shim.c` provide a test-only
  `dlopen` wrapper around `libpg_query` (PostgreSQL 18.0.0) without linking
  any C parser into `lib:occam` or `exe:occam`.
- `test/ExtraEngineOracles.hs` provides test-only syntax oracles for
  ClickHouse `26.8.7.19-lts` (`clickhouse format --multiquery`), MySQL
  `8.4.11`, and MariaDB `11.4.13` (unix-socket `mysqld`/`mariadbd` daemons
  queried via `dlopen libmariadb.so.3` plus client CLI for `DELIMITER` scripts),
  without Dockerfiles or C oracle linkage in production binaries. The
  bundled MariaDB 11.4 engine predates leading `WITH UPDATE/DELETE`;
  use MariaDB 13.1.2 to check those forms against a server.
- `test/FrontendChecks.hs` covers span/UTF-8 boundaries, lexer dialect
  isolation, splitter boundaries/DELIMITER, and oracle-proof parity.
- `test/FrontendSeedChecks.hs` runs the 6-dialect seed matrix (`172` cases /
  `297` units) plus bidirectional positive/invalid/cross-dialect alignment across
  all six required native syntax oracles in strict mode.
- `test/SyntaxAlignmentChecks.hs` checks `benchmarks/real_fuzz_corpus/*.sql`
  across all six dialects (`71` cases total), `test/seeds/regression_cases.sql`
  (`PostgreSQL`, `DuckDB`, `SQLite`, `ClickHouse`, `MySQL`, `MariaDB`), and 49
  QuickCheck differential syntax fuzzing properties across all six engines
  (100 tests each across all six engines).
- `test/ParserChecks.hs` covers exact spans, precedence, error spans, dialect
  accept/reject, representative AST shapes, scripts, and all 71
  `benchmarks/real_fuzz_corpus/*.sql` files.
- `test/FrontendFacadeChecks.hs` checks the product parser's Haskell facts,
  dependency slices, and absolute clause edit ranges.
- `test/FrontendCorpusChecks.hs` runs pure-Haskell corpus regression checks
  across all 71 `benchmarks/real_fuzz_corpus/*.sql` cases, `benchmarks/corpus/*.sql`,
  and the 528 regression SQL cases in `test/seeds/regression_cases.sql`.
- `cabal run exe:occam-harness -- barrier-census benchmarks/real_fuzz_corpus --check`
  (wired into `make census-check` and CI) verifies semantic barrier discipline on
  the 71-case / 383-statement real-fuzz corpus: `syntax_errors: 0`,
  `cases_with_global_fences: 20` (down from 40),
  `cases_without_barrier_statements: 41`, `barrier_actions: 67` (down from 97,
  including two intentional PostgreSQL LIKE metadata fences),
  `UnknownDDLBarrier: 11`, and `UnknownStatementBarrier: 13` (down from 53),
  with zero circular `splitSQL` pre-splitting in MySQL/MariaDB/ClickHouse oracle
  harnesses.
- `cabal test occam-test --test-options='-p "Fuzz"'` runs generated reduction properties for all six
  dialects. The properties check statement counts, syntax, predicate
  preservation, size monotonicity, distractor removal, and fixed points.
- Run `cabal build all --enable-tests` and
  `nix develop .#syntax --command make syntax-check` for the strict
  conformance check used in CI.
