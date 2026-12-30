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

- **PostgreSQL UTF-8 names**: unquoted identifiers lowercase ASCII letters
  and preserve non-ASCII letters. Quoted identifiers preserve both.
  For example, Ä and ä are distinct columns, but ÄDoc and "Ädoc" bind
  to the same name. The standard build also clips quoted and unquoted
  identifiers to 63 bytes without splitting a UTF-8 code point; explicit
  references and parsed textual names (such as sequence names and
  search-path entries) use that same boundary. A string in PostgreSQL's
  SET search_path is one schema name, retaining case, spaces and commas.
  A U& identifier containing an undecoded escape gets a global barrier
  rather than a guessed binding. Ordinary quoted names, Unicode strings,
  and U& names without escapes are not fenced by this rule. Custom build
  limits are not modeled. See
  [PostgreSQL's identifier lexer](https://github.com/postgres/postgres/blob/REL_18_STABLE/src/backend/parser/scansup.c).
- **SQLite bare values in aggregate queries**: a one-argument aggregate
  MIN or MAX can choose the source row for a bare output in the same view.
  Retain the extremum's input even if the caller never reads its output.
  An aggregate without GROUP BY also retains storage-key writes when it
  reads bare columns, which can come from a different representative row
  after those writes. Sorting the finished result does not choose that row.
  This is not the scalar multi-argument or window form. See
  [SQLite's bare-column rules](https://www.sqlite.org/lang_select.html#bareagg).
- **SQLite window order through views**: SQLite can expose a window's
  partition or ordering keys to a later unordered LIMIT even when its
  result column is unused. Keep inline and named layout keys without
  retaining an unrequested aggregate's value arguments. See
  [SQLite's window rewrite](https://sqlite.org/src/doc/trunk/src/window.c).
- **Positional windows in SQLite and DuckDB**: ROW_NUMBER, NTILE, LAG,
  LEAD, FIRST_VALUE, LAST_VALUE and NTH_VALUE can distinguish the sequence
  of rows within a window, including peers tied on all window sort keys.
  Retain source-order dependencies even if the outer result is sorted.
  DuckDB FILL can also choose a different interpolation neighbour when
  its ordering key ties. A current-row frame does not prevent this use
  of neighbours. This is not the peer-ranking rule for RANK or DENSE_RANK. See
  [SQLite](https://www.sqlite.org/windowfunctions.html) and
  [DuckDB](https://duckdb.org/docs/stable/sql/functions/window_functions)
  window function references.
- **Comparison peers and exact result representation**: SQLite can
  compare an integer and its real counterpart as equal in an untyped
  column or in a column with BLOB affinity, not just the exact spelling
  BLOB. For recognized declared type spellings, apply SQLite's
  [affinity precedence](https://sqlite.org/datatype3.html#determination_of_column_affinity):
  INTEGER and TEXT names take priority. The same result distinction can
  occur in an ANY column in a STRICT table. Ordinary
  non-STRICT ANY instead applies numeric affinity. DuckDB can compare
  signed zeros as equal in a
  floating-point field, including inside a declared list, array, struct,
  map or tagged UNION. A VARIANT can hold such a value without declaring
  a floating-point child. DuckDB can also compare differently stored
  intervals (such as one month and 30 days) as equal, including inside
  these containers. Later scalar results can distinguish such values.
  A complete sort, DISTINCT, a projected grouping key, or single-argument
  MIN/MAX can still observe which source row supplied the value. This
  includes MIN/MAX windows, not SQLite's separate bare-column rule. DuckDB's
  bounded MIN/MAX(value, n), exact quantiles, MEDIAN, and one-argument
  HISTOGRAM can likewise expose a raw field's selected representation.
  SQLite's multiargument MIN/MAX remains scalar. Explicitly binned histogram
  keys are not inferred from the observed field. Set operations can
  do the same: deduplicating UNION can return either arm's value, while
  INTERSECT and EXCEPT return left-side values, including their DuckDB ALL forms.
  A sorted UNION ALL can still expose peers through its sequence or page
  even though no row is deduplicated. Resolve that dependency from the
  stored column declaration. A closed DuckDB CTAS projection or a
  generator for a DuckDB column without a declared type can also prove
  this feature with an explicit outer cast. Do not infer types of other
  computed outputs, set-operation results, or expansions. A known DuckDB
  type alias can transfer this feature when its definition and the column
  declaration each resolve to one bound type at creation time. Unknown
  IF NOT EXISTS definitions, ambiguous bindings, and ALTER are unchanged.
  A view predicate can directly test a selected representative and change
  whether the view returns a row. COUNT and EXISTS preserve that predicate's
  order dependency, but not a value-only order dependency. A bare reference
  to a unique output alias can provide the same evidence when the bound
  source has no matching column, or a proved grouping list lets DuckDB
  HAVING use the aggregate alias instead. Inside aggregate arguments and
  for unproved or duplicate bindings, do not infer this alias dependency.
- **Sequence-sensitive aggregates in SQLite and DuckDB**: string/list/JSON
  collectors and supported DuckDB first/last or arg-min/arg-max selectors
  can expose the input sequence. DuckDB's NULLS LAST arg selectors,
  approximate top-k and reservoir quantile can do so as well, including
  single-threaded execution. APPROX_QUANTILE can also accumulate a
  different summary in a different order, even for distinct inputs.
  DuckDB MODE can select between values tied
  in frequency, except when a window frame proves there is at most one
  candidate. A sort inside the aggregate can leave
  peers, and a sort on the result does not order the aggregate input.
  DuckDB's top-level PIVOT USING applies the same rule to its aggregates.
  With a single named source, a written PIVOT grouping column or
  aggregate with a raw representative input can also expose the stored comparison peers
  described above. Without a written GROUP BY, PIVOT can group by other source columns;
  UNPIVOT can pass them through. Preserve those source reads, without
  broadening explicit GROUP BY. Plain collectors of identical scalar
  arguments do not need the scan order. See [SQLite's aggregate functions](https://sqlite.org/lang_aggfunc.html)
  and [DuckDB's aggregate functions](https://duckdb.org/docs/stable/sql/functions/aggregates).
  Arithmetic accumulation over varying arguments can also observe
  input order: SQLite SUM, TOTAL and AVG, and DuckDB SUM, AVG, FSUM, FAVG
  and the Kahan SUM aliases. Intermediate overflow or floating-point
  rounding can change the result even when the mathematical total is
  unchanged. DuckDB products, geometric and weighted means, and the
  modeled running dispersion, covariance, moment and regression
  aggregates have the same order dependency. Identical literal
  arguments do not add a scan-order read. An order-sensitive call in
  HAVING or QUALIFY can retain different rows or fail, so preserve its
  order dependency through a view's COUNT or EXISTS. This also applies
  when the predicate uses a unique output alias under the same binding
  rules as stored comparison peers. Do not infer an ambiguous alias
  or treat every unused output as a predicate. SQLite can nevertheless
  evaluate a projected SUM when the caller reads only COUNT or EXISTS.
  A raw input of SUM, including a window that can accumulate multiple
  rows, retains scan-order reads to avoid changing intermediate integer
  overflow. This does not infer the types of computed SUM arguments.
- **DuckDB storing a column with a type alias**: an explicit ALTER COLUMN
  TYPE or unconditional ADD COLUMN to a single bound type can keep
  observable comparison peers, like a FLOAT alias's signed zeros.
  A type change replaces, rather than inherits, old comparison evidence. For a bare alias, DuckDB checks temporary types
  and the target table's schema before the session path; an explicit
  memory catalog bypasses temporary types. From a temporary table, it
  uses the ordinary catalog-only default (main unless the active path
  names another memory schema explicitly). Casts used only by USING do
  not establish the new stored type.
- **Tied simple sorts in SQLite and DuckDB**: an explicit sort can still
  leave different projected values tied. For single-input queries with
  simple projected columns and sort keys, retain scan order when the
  keys leave a projected column uncovered by a name, alias, or ordinal.
  This matters for pagination, first-row and materialization consumers,
  and DuckDB DISTINCT ON. A qualified name matching the single named
  source refers to that source, not an output alias. Parentheses do
  not change simple key coverage, and constant keys (including casts
  of NULL) do not separate rows. SQLite treats positive integer
  positions written with unary plus or hexadecimal digits as positions;
  the corresponding DuckDB unary-plus sort expression is constant.
  An unrecognized sort expression does not prove any raw projection
  covered; another written key can still cover it. This rule is limited
  to simple single-input projections, not a general total-order proof.
  See [SQLite SELECT](https://www.sqlite.org/lang_select.html#orderby)
  and [DuckDB order preservation](https://duckdb.org/docs/stable/sql/dialect/order_preservation).
- **Explicit text collations and representative values**: a non-binary
  comparison can tie raw values that differ in the result. Such a simple
  collated sort key does not by itself cover the projected value, and an
  explicitly collated MIN/MAX can expose the chosen raw representative:
  one argument in SQLite, or one or two in DuckDB. A sort alias or
  position inherits the written projection collation unless the sort
  key overrides it. A bare key
  is not assumed to name the source when the output name is unknown.
  Ordinary DISTINCT can also expose one raw spelling of
  an explicitly collated column, even when ORDER BY sorts the result.
  An explicit binary projection of the same column still separates its
  spellings. Binary comparisons include DuckDB C/POSIX. Nested COLLATE
  annotations do not change the raw value: use the written outer
  comparator. SQLite unary plus preserves the projected value and
  its written COLLATE even when the plus is outside the annotation.
  This does not prove affinity, name binding, or that a binary sibling
  separates dynamically typed values. The analysis does not infer
  column or session collations. A
  GROUP BY key with an explicit non-binary collation can expose a chosen
  raw value. The key can be written directly or specified by a positive
  projection ordinal. DuckDB's projection-based GROUP BY ALL uses the
  same comparison rule. In SQLite explicit groups, a binary key does not
  always separate raw values; for example, integer 1 and real 1.0 still
  compare equal. Bare grouping names are not assumed to resolve to aliases.
- **SQLite bare values in a group**: with one named input and simple
  written grouping columns or projection positions, a bare non-key value
  in a projection or a HAVING clause may observe which source row was
  chosen, including queries without an aggregate call. An output alias
  does not prove that a bare HAVING name is not an input column. This
  rule does not add a scan-order read for references to the modeled keys
  or for aggregate arguments. When a bare grouping key can name a
  different projection, it does not prove that a raw column is a key;
  other written keys and aliases of the same raw column still count.
- **Collated compound representatives**: examine a written non-binary
  collation across corresponding positions in two fixed SELECT
  projections of a set operation. SQLite takes the written left
  collation. DuckDB takes the written right collation; a plain right
  string, number, or Boolean literal has no bound collation and can
  use the written left comparison. A cast or other expression is
  not assumed to be such a literal.
  UNION may emit a raw value from either arm, while INTERSECT and
  EXCEPT emit left values. DuckDB INTERSECT ALL and EXCEPT ALL can
  choose which left values survive even though they track multiplicity.
  UNION ALL keeps every value. Multiple positions are paired only
  for direct columns and scalar literals, not expanding projections.
  DuckDB UNION BY NAME pairs known, unique output names and pads a
  missing position with NULL. A bare right NULL can use the written
  left collation when unmatched values are deduplicated (distinct
  UNION or EXCEPT), not when INTERSECT only matches NULL or ALL keeps
  unmatched copies. DuckDB FROM-first SELECT and parentheses without
  CTEs, ordering or paging are included.
- **Input history through CTEs**: when a read requires input history,
  follow the actual lexical CTE bindings to the query bodies visited in
  the same analysis. Preserve the conservative all-input fallback when a
  bound body is unavailable, for example in a separate CTE writer visit.
- **DuckDB macro and table function calls** keep the visible scalar or
  table macro definition and follow its input relations when the call
  runs, including through an ordinary view. Because a replacement can
  fail to bind, a slice may retain an earlier definition and its live
  inputs. Binding a macro does not itself advance a sequence; calls
  track literal sequence effects at the invoking statement.
  A container expression on
  the right of `IN` or `NOT IN` can invoke a user-defined `contains`.
  Parenthesized lists retain their own NULL and binding rules.
  For `query_table`, a literal table name or a list of literal names
  selects live inputs, subject to CTE and macro shadowing. Computed
  names and unresolved calls remain conservative. The slicer does
  not evaluate SQL to obtain a table name.
- **Matching source order in DuckDB 2.0.1**: a tie in ASOF can change
  which right-hand row is returned. UPDATE FROM and repeated matched
  MERGE UPDATE can likewise expose which source row supplies a value.
  Retain scan-order writes on the matching source. RETURNING in those
  updates can independently observe target traversal. See
  [ASOF joins](https://duckdb.org/docs/sql/query_syntax/from#as-of-joins)
  and [UPDATE FROM](https://duckdb.org/docs/2.0/sql/statements/update).
- **Moving ROWS frames in SQLite and DuckDB**: even COUNT or SUM can
  observe the position of tied input rows when a ROWS frame chooses
  only part of the partition. This also applies to a named window's
  written frame. A whole-partition or exact current-row frame does not
  introduce this dependency by itself, nor do RANGE and GROUPS frames.
- **SQLite storage key writes**: a write to a table's rowid, its INTEGER
  PRIMARY KEY alias, or a WITHOUT ROWID primary-key input can move an
  otherwise unchanged row. Unordered LIMIT and OFFSET reads retain
  earlier key writes. Plain data scans, explicitly ordered pages and
  direct row counts keep their existing precision. This uses the
  declaration's known storage layout, not a
  guess that every primary key or a column spelled rowid is the rowid.
  See [SQLite's rowid rules](https://www.sqlite.org/lang_createtable.html#rowid).
  An unordered scalar or row-value subquery also consumes its first row
  without an explicit LIMIT, unlike EXISTS or IN. A plain one-row COUNT
  still does not observe that row's position. See
  [SQLite subquery expressions](https://www.sqlite.org/lang_expr.html#subquery_expressions).
  SQLite UPDATE FROM also chooses one matching input per target row.
  Its source reads retain the key writes that can change the choice; the
  direct UPDATE target is not one of those inputs. See
  [SQLite UPDATE FROM](https://www.sqlite.org/lang_update.html#update_from).
  CREATE TABLE AS SELECT assigns the new table's rowids in source result
  order. An unordered source retains the earlier storage-key writes even
  without LIMIT. INSERT SELECT can likewise allocate rowids in delivered
  order, or decide which rows survive an IGNORE, REPLACE or UPSERT
  conflict. See [SQLite CTAS](https://www.sqlite.org/lang_createtable.html#createtabas)
  and [SQLite INSERT](https://www.sqlite.org/lang_insert.html).
- **DuckDB indexed updates**: DuckDB can rewrite an UPDATE of an indexed
  input as a row deletion and insertion, even if the assigned value is
  unchanged. Unordered LIMIT/OFFSET reads keep those writes, using the
  indexes at the time of the UPDATE. DuckDB binds multi-column CHECK
  inputs as implicit self-assignments, which can touch an indexed column
  even when the written SET list does not. RETURNING adds the entire
  row to the same binding, even when returning a literal. A relevant earlier DROP can
  change that behavior; temporary tables can also keep a dropped index's
  update behavior. Directly declared list, array, map, union and variant
  columns also reinsert rows on update, including when one of those types
  is nested in a STRUCT. A scalar-only STRUCT does not. This does not
  infer storage behavior from type aliases or inferred CTAS columns.
  See [DuckDB index constraints](https://duckdb.org/docs/sql/indexes)
  and [the UPDATE binder](https://github.com/duckdb/duckdb/blob/v2.0.1/src/catalog/catalog_entry/table_catalog_entry.cpp#L277-L316).
  Unordered inputs to CREATE TABLE AS and INSERT SELECT also use this
  read mode: insertion order is preserved by default and destination
  rowids can reveal it. Sequence allocation still keeps its broader
  positional read. See
  [DuckDB insertion order](https://duckdb.org/docs/current/sql/dialect/order_preservation#insertion-order).
  DISTINCT ON without a sort can observe scan order when it chooses one
  representative per key. Sorting a surrounding view or set result does
  not sort the inputs to the representative selection. See
  [DuckDB DISTINCT ON](https://duckdb.org/docs/sql/query_syntax/select#distinct-on-clause).
- **SQLite LEFT RIGHT JOIN**: this compatibility spelling has the same model
  as FULL JOIN. Unparenthesized SQLite JOIN chains bind left to right, including
  when an earlier join omits ON or USING; explicit grouping still applies.
  Other nonstandard modifier permutations are not added by this rule.
- **PostgreSQL temporary tables**: an explicit ON COMMIT clause, including
  PRESERVE ROWS, requires a temporary table when the statement actually
  creates it. Ordinary CREATE can acquire a temporary owner in pg_temp;
  CTAS must say TEMP. Keep possible creation errors and do not install
  the rejected definition. A known IF NOT EXISTS skip does not validate
  the clause, but the ordinary CREATE namespace check still runs first.
  A CTAS declaring TEMP in a non-temporary schema stays conservative:
  even an existing object would not hide source-query analysis errors.
  ON COMMIT DROP and DELETE ROWS
  preserve the explicit opener and commit boundary without retaining
  discarded rows by default. Outside explicit transactions, keep possible
  row inputs for clients that submit a single batch. An implicit DROP
  lifetime has ambiguous name resolution and keeps a global fence.
  A full ROLLBACK also keeps the preceding transaction boundary so that
  an earlier committed definition cannot be rolled back in a batch.
  If a definition could disappear under batch rollback, a later
  CREATE TABLE IF NOT EXISTS cannot be assumed to skip and is fenced.
- **PostgreSQL system columns**: explicit reads of `xmin`, `xmax`,
  `cmin`, `cmax` or `tableoid` can observe prior commands, row locks,
  aborted updates and allocations on other tables. Use a global fence,
  including for RETURNING. A plain `*` does not request hidden attributes.
- **Physical row locators**: a PostgreSQL `ctid` or unshadowed DuckDB
  `rowid` can change even if no requested value changed. Keep the table's
  history, including updates hidden by later writes or rollback, rather
  than predicting tuple movement. Views defer this check until read.
  Ambiguous identity or schema changes use a conservative global fence.
- **SQLite rowid**: unshadowed `rowid`, `oid` and `_rowid_` share storage. Reads and foreign-key actions conservatively include a single-column primary key as a possible INTEGER alias because the dependency catalog does not retain declared type spelling. An INSERT can allocate its key from the existing maximum rowid. Trigger filters still compare written names.
- **Table name reuse**: a statement that writes multiple relations can
  survive through any of them. This includes writes from inline triggers
  and cascades. Keep relevant name releases before recreation, even if
  a trigger logged a constant rather than copying a column. A retained
  trigger declaration can also keep a referenced relation without firing.
- **SQLite UPDATE OF triggers**: the event list matches the written SET names,
  even for `SET x=x`. SQLite accepts unknown event names without rejecting the
  trigger; they are not treated as a wildcard. Different names for rowid are
  not interchangeable in a filter. A subject-column rename updates the event
  list. Potentially firing filtered triggers conservatively retain the prior
  target row for OLD/NEW, and the existing trigger-owner column-edit fence
  remains in effect.
- **SQLite trigger conflict policies**: An explicit `INSERT OR ...` or
  `REPLACE` can override the conflict policy inside a matching trigger.
  In particular, an ordinary insert there may delete a conflicting row and
  cascade into another table. Propagate this possible delete through nested
  inserts. Plain log inserts carry ABORT through nested calls; inherited
  policies that could change how a key conflict is handled fence conservatively.
  UPSERT's `ON CONFLICT DO NOTHING` is
  not an inherited `OR IGNORE`, even without a conflict target. The
  `DO UPDATE` arm does force `ABORT` in an UPDATE trigger.
- **SQLite INSERT/UPDATE OR ROLLBACK**: inside an explicit transaction or savepoint,
  a conflict can roll back unrelated writes and leave later statements running
  in autocommit. Occam does not evaluate row constraints to guess the outcome.
  The first such statement records a transaction barrier; subsequent backward
  slices retain the exact prefix through their observation, even if the write
  actually succeeds. A later COMMIT does not prove that data histories agree.
  In autocommit this fallback is unnecessary. Inside a transaction an explicit
  UPDATE policy whose trigger can fire is also treated as uncertain: the trigger
  may explicitly raise ROLLBACK. This is not an interpreter for table constraints.
- **SQLite UPDATE OR IGNORE**: a constraint violation may skip one row without
  skipping the remaining updates. The graph keeps prior values of skipped rows,
  complete current target-row inputs (including inputs to CHECKs and generated
  values), and relevant unique-index history. It does not infer which individual
  rows succeed. Trigger-body conflict-policy inheritance is fenced conservatively
  when the trigger can fire. ABORT and FAIL keep previous row inputs even
  without WHERE: FAIL can retain successful updates before the error, while
  ABORT undoes the statement. FAIL therefore also observes the scan order.
- **DuckDB ASOF joins**: bare ASOF and ASOF INNER use inner matching; ASOF
  LEFT and ASOF RIGHT retain their respective outer direction. Both inputs
  and the ON or USING keys remain visible to dependency analysis. Views keep
  recorded reads, and generic join-removal edits do not drop these operators.
  Occam does not infer the chosen match, output row count, or nullability.
  See [DuckDB's ASOF join guide](https://duckdb.org/docs/2.0/guides/sql_features/asof_join).
- **DuckDB MERGE matching keys**: a second `USING (key, ...)` after the
  source is an alternative to `ON`. Match keys are reads on both inputs.
  Positional source aliases keep conservative whole-row reads; Occam does
  not resolve individual matches or predict affected rows.
- **DuckDB star renaming**: `* RENAME` and `relation.* RENAME` parse after optional `EXCLUDE` and `REPLACE`. Occam retains the wildcard source columns and does not infer output-column lineage from the rename list.
- **DuckDB and SQLite `main`**: with the default namespace, `CREATE TABLE t` and `CREATE TABLE main.t` name the same permanent relation. In DuckDB a temporary table shadows it for both `t` and `main.t`, and `temp.t` and `temp.main.t` name that temporary table. In SQLite an explicit `main.t` bypasses the temporary table. On the embedded DuckDB baseline an explicit `memory.main.t` selects the permanent relation. After `USE memory.s`, `memory.t` selects `s.t`, while a bare `t` can still fall back to `main.t`. A permanent view stores same-catalog names without the catalog qualifier and searches its own schema after temporary tables but before the caller’s schema. A temporary view drops its own `temp` catalog qualifier but keeps `memory`: after a shadow is removed, `temp.t` in that view can read the current schema while `temp.main.t` can read `main.t`. A direct read of `temp.t` still requires a temporary table. This does not model attached catalogs or rewrite a different configured catalog.
- **DuckDB niladic names**: a bare `CURRENT_DATE`, `CURRENT_USER` or
  similar name can resolve to a column before the built-in. Track the
  possible column read separately from the fallback function's effects.
- **DuckDB dotted fields**: keep possible source columns of a `STRUCT` dereference (for example, `s` in `q.s.x` from `t AS q`) in direct reads and view lineage. A visible relation alias is not proof that it supplies a field: `s.x` can still dereference a column named `s` in another input. Check possible field roots against known input columns during dependency analysis, keeping the ordinary read intact. If both are possible, retain both.
- **DuckDB star patterns**: parentheses and `LIKE`, `ILIKE`, `GLOB` or `SIMILAR TO` on a star preserve its input shape. Occam retains the source columns rather than evaluating the pattern, including in filters and sorting. A star qualifier that does not resolve to a relation may name a `STRUCT` column. Unlike PostgreSQL, DuckDB rejects `ESCAPE` with `SIMILAR TO`.
- **DuckDB `COLUMNS`**: stars (including modifiers), regexes, and lists can expand inside larger expressions. Occam keeps whole-row reads in that scope and does not infer a fixed output width, per-column view lineage, or safe column deletions from the selector.
- **DuckDB ORDER BY ALL**: this orders by the projected values (using the optional direction and null placement), not by a source column named `all`. Quoted or qualified `all` remains an ordinary column reference. View dependencies retain the projection inputs needed for sorting, including a key not requested by an outer query.
- **MySQL/MariaDB `UPDATE IGNORE` and `DELETE IGNORE`**: a conflicting update or a delete restricted by a foreign key can skip rows. Keep prior values even without a WHERE clause. A joined DELETE can also leave unmatched rows. `LOW_PRIORITY` and `QUICK` do not change the bound target. DELETE accepts repeated options in arbitrary order; UPDATE accepts `LOW_PRIORITY` before `IGNORE`.
- **MySQL/MariaDB `INSERT IGNORE`**: preserve unique-key probes, even for defaulted and generated keys. An explicit `ON DUPLICATE KEY UPDATE` still has a possible update. This does not predict which rows are skipped or which errors become warnings.
- **MySQL/MariaDB `ON DUPLICATE KEY UPDATE`**: any declared unique key may choose the update arm, including a defaulted or generated column missing from the insert list. Track the possible update separately so only its assignments drive ON UPDATE actions. Matching update triggers can observe prior values outside those assignments.
- **MySQL/MariaDB `REPLACE`**: before the insert, model a possible deletion of conflicting rows. Keep prior target writes that can affect the conflict or supply `OLD` values, direct DELETE triggers and foreign-key actions. Cascaded deletes do not fire child triggers. This does not predict which key conflicts or how many rows are deleted.
- **MySQL/MariaDB trigger order**: an explicit FOLLOWS/PRECEDES keeps the
  prerequisite trigger definition through a subject-relation barrier.
  Firing an ordered trigger retains an opaque global barrier rather than
  inferring execution order. IF NOT EXISTS keeps the first definition;
  explicit CURRENT_USER uses the same body treatment as the implicit definer.
- **MySQL/MariaDB rollup**: Grouping keys and aggregate inputs remain data dependencies even when a consumer selects only the aggregate output of a rollup view. The analyzer does not infer the output row count or nullability of subtotal keys.
  Each native rollup slice case requires its corresponding server. To run both, enter `nix develop .#syntax`, verify that `$OCCAM_MYSQLD_BIN` and `$OCCAM_MARIADBD_BIN` are executable, then run:
  `cabal test occam-test --test-option=-p --test-option='/rollup view retains both/'`.
  The parser, edit, and dependency regressions do not require those servers.
- **ClickHouse grouping modifiers**: `GROUP BY ... WITH ROLLUP`, `WITH CUBE`, and `WITH TOTALS` retain grouping and aggregate inputs. A view keeps its full recorded source reads even if an outer query does not project the grouping keys. The analyzer does not infer an output row count, nonemptiness, or the values of subtotal keys (which ClickHouse can fill with type defaults or NULL, depending on settings).
- **ClickHouse join strictness**: `SEMI` and `ANTI` preserve rows according to the join direction but, unlike DuckDB, both sides remain available for projection. `USING` retains matching keys in the participating join inputs; views with explicit `ANY`/`SEMI`/`ANTI`/`ASOF` keep recorded reads rather than narrowing to requested output columns. Occam does not predict which matching row is chosen or whether an unmatched value is NULL or a type default.
- **ClickHouse OPTIMIZE DEDUPLICATE BY**: Occam records the comparison-column selectors without interpreting regex expansion or predicting which rows survive. A deduplicating operation is a filtered removal, including when the target is subsequently read through an existing view. It retains the whole input (including survivor payloads), reads expressions inside a partition selector, and keeps its existing relation-level storage fence. An existing distributed command without BY is not treated as a local write. ClickHouse checks the required sorting and partition keys.
- **ClickHouse typed query parameters**: scalar `{name:Type}` values are externally bound by the engine, not column or relation reads. Ordinary expression inputs remain dependencies. Session `SET param_name` keeps its existing conservative session effect, and query-local bindings are not dropped by the generic SETTINGS removal edit. Name substitutions (`{name:Identifier}`) require dynamic binding and are unsupported in modeled positions.
- **ClickHouse OFFSET/FETCH**: written row offsets and FETCH counts are separate expression reads, including nested queries. Views with these pagination forms keep complete order-key and bound reads rather than narrowing to the consumer's projection. No output count or nonemptiness is inferred. Whole-clause edits use the written OFFSET/FETCH spans; sorting and scalar row-cap wrappers remain protected.
- **ClickHouse ORDER BY COLLATE**: a query sort term retains its written locale as a string modifier, not a dependency. Locale-specific comparison is left to ClickHouse. Views keep complete sort-key reads, including aliased keys not projected by their consumers. The existing ordering guards for `WITH FILL`, `LIMIT WITH TIES`, and `PASTE JOIN` inputs also apply to collated keys.
- **ClickHouse lightweight UPDATE/DELETE**: the required `WHERE` and the optional single `IN PARTITION` follow the ClickHouse 26.8 syntax. Both the predicate and any partition-value expressions contribute reads to a filtered write. No full-table overwrite, affected partition, or asynchronous visibility is inferred. The lightweight parser never uses the separate `ALTER TABLE` mutation grammar. Engine and session settings determine whether these commands can execute.
- **DuckDB POSITIONAL JOIN**: DuckDB pads the shorter input with NULLs, unlike ClickHouse `PASTE JOIN`. Both observe the order of each input. Keep participating input histories, including updates that move physical rows without changing projected values. Protect the input order and positional pairing from local edits; an independent output sort can still be edited. Occam does not infer row counts or assume a deterministic scan order.
- **ClickHouse PASTE JOIN**: the native engine truncates to the shorter input and pairs by each input's order. Occam retains candidate rows and prior touches of the participating relations, including sort-key writes that a projection does not return. It does not infer a row count, unique pairing, or deterministic physical order. Ordinary views carry this requirement to evaluation instead of running the pipeline at definition. If a rename, schema change, missing source, or changed unqualified view binding leaves the physical history unproved, a named conservative barrier preserves it. Same-statement input edits leave the positional FROM block, inline sources, CTEs (including projection bundles over generators), and settings intact; separately defined ordinary view edits remain subject to the oracle.
- **ClickHouse Merge engine**: a table declared with `ENGINE = Merge(...)` keeps an explicit global dependency barrier while the set of live source tables is unmodeled. This preserves source definitions and writes both before and after the Merge table is declared; the analyzer does not guess its database or table matches. Ordinary engines such as `MergeTree` and `Memory` do not get this barrier.
- **DuckDB schema changes**: keep earlier index releases on the altered table for column drops, table/column renames, column type or nullability changes, and additions of primary keys, unique constraints, or explicitly NOT NULL columns. A surviving index can block these changes even when its key is a different column. Plain column additions and default changes do not need the releases. A release is not proof that the engine has detached the index, especially in a transaction or on a temporary table. An ordinary table or column rename preserves a missing-source error when an explicitly qualified table slot is still known vacant after DROP. Statement-level ALTER TABLE IF EXISTS skips the absence check, not errors on an existing table.
- **SQLite column drops**: keep earlier index releases when the dropped column is an input to the old key or partial-index predicate, including after a column rename. Opaque index inputs stay conservative; releases of indexes on known unrelated columns do not become dependencies. A released view's known direct column references use the same prerequisite on the surviving source table, resolved in the view's old catalog scope. Validation follows the complete definitions of live source views, even when the outer view consumes only a disjoint column or a row count. An already removed source view can forward its recorded column releases to a reader removed later, even if a same-named replacement was created later: the slice might omit the replacement. A wildcard does not name a specific column, but does not erase separately written column references either. Named trigger conditions and body reads also participate, even if the trigger never fires. If a trigger was removed, including with its owner, only its named column prerequisites can require that release. Those prerequisites can pass through ordinary source views in either removal order, even when the trigger only counts their rows. If a reader remains live after a relevant source release, retain that reader and its current bindings for SQLite's validation, including a same-named replacement. A plain DML target list is not such a read. This does not record a whole-table release.
- **PostgreSQL column changes**: a restrictive column drop or a type change can require dropping a view bound to the affected column first. Retain these releases, whether from an explicit drop, a cascade, or a view replacement that changes its bound inputs, when a previous read such as a snapshot can keep the old definition. `CASCADE` does not require a separate view drop.
- **PostgreSQL table hierarchies**: Inheritance and partition parents bind at creation or attachment, not under a later `search_path`. Dropping a child changes a surviving parent's row membership, just like `NO INHERIT` or `DETACH PARTITION`. Owned partitions follow a single parent drop even with `RESTRICT`; ordinary inheritance children require `CASCADE`. When a snapshot can keep a removed child's index, reusing that index name retains the parent drop. Blocked restrictive hierarchy drops retain their error. Multi-target hierarchy drops stay conservative because their dependency checks are atomic. An untracked or ambiguous hierarchy link also stays conservative.
- **PostgreSQL hierarchy constraints**: Constraint changes on a parent can affect later writes to the child even when the parent itself is never scanned. Keep CHECK and nullability changes through ordinary inheritance and partition links. Key and foreign-key changes follow partitions, not ordinary inheritance. Dropping these owned constraints can remove partition clones even under ONLY; CHECK and nullability changes honor ONLY. A write to a partition uses the foreign-key bindings of its attached ancestors. Detaching may leave independent foreign keys, so this step stays conservative rather than reconstructing the clones. Do not infer effects of an unresolved drop.
- **PostgreSQL hierarchy column DDL**: A descendant can observe a parent's recursive column add, drop, type conversion, or default change. Keep the DDL and carry declared type candidates across both child definitions and later ALTERs, without interpreting a one-time USING cast as a stored type. ONLY can be local or rejected. A dependent child view, index, key, or generated expression can change the outcome of a recursive mutation; keep these cases conservative instead of reconstructing child catalog objects.
- **PostgreSQL inherited column renames**: Rename the attached descendants together and update their column history, catalog references and bound view sources. The view's output name is unchanged. ONLY, another parent outside the rename group, or an existing destination column can block the operation; keep those cases conservative.
- **PostgreSQL casts in views**: candidate type references are captured at definition. A removed or replaced view can release a type, domain or row type even if a snapshot still reads its original definition. A matching DROP with a possibly bound view still live stays conservative instead of guessing which view CASCADE removes.
- **PostgreSQL relation drops**: Removing a bound view, directly or by cascade, releases the relations it named. Replacing it releases only its old sources no longer named by the new definition. Restrictive `DROP` retains those releases, including for views that only counted rows. `DROP ... CASCADE` handles the dependencies itself.
- **View bindings and `DROP COLUMN CASCADE`**: PostgreSQL drops dependent views. Name-based views in DuckDB, MySQL and MariaDB survive and can read a replacement column of the same name. Retain the definitions and follow their reads when used.
- **Row counts**: a plain unconditional `COUNT(*)` view needs source rows, unlike a `SELECT *` view that expands individual columns. A PostgreSQL column cascade does not drop the former just for counting rows. A possible name binding, such as SQLite `TRUE` or `FALSE` shadowed by a column, prevents the row-only shortcut in counts and literal projections with a row limit.
- **View keys**: an unqualified reference can use a SELECT alias, and a sort or grouping key with no named inputs may refer to a projection by position. Keep the recorded reads when these bindings are ambiguous or row selection uses `PREWHERE`, `QUALIFY` or `LIMIT BY`. Page sizes and offsets also contribute reads, including dependencies from scalar subqueries. Qualified scalar keys remain eligible for ordinary column lineage.
- **View output names**: if the canonical output names repeat, retain the recorded source reads rather than choosing one matching projection. An autogenerated name in SQLite or DuckDB can also displace a later explicit alias. Distinct names in an explicit view column list still disambiguate duplicate projection aliases.
- **View expressions**: aggregate ordering (including `WITHIN GROUP`) and a `LIKE` or `ILIKE` escape expression can affect a projected value without appearing among the ordinary arguments. These operands participate in column lineage.
- **Distinct views**: an outer projection cannot discard inputs that affect duplicate elimination. `DISTINCT` (including MySQL/MariaDB `DISTINCTROW`) and `DISTINCT ON` retain the recorded reads of the view, including keys not projected by the consumer.
- **Whole-row & `TABLE` queries**: `TABLE t`, `(TABLE t)`, nested/CTE/set-operation `TABLE` bodies, `CREATE TABLE copied AS TABLE t`, and `SELECT *` / `t.*` retain whole-row dependencies even alongside explicit predicates or ordering, without over-expanding unrelated qualified sources.
- **Generated columns**: SQLite, DuckDB, PostgreSQL, MySQL and MariaDB reads follow local `GENERATED AS (expression)` inputs transitively. This tracks reads, not every constraint or trigger effect; identity and system-time columns have no generating expression here.
- **MariaDB sequence tables**: A sequence uses a table name, including in the temporary namespace. A table or view can reuse the slot after a sequence drop, and vice versa. Table DROP and RENAME act on the temporary owner first; DROP SEQUENCE can reach a permanent sequence behind a temporary ordinary table. Index names do not share this slot. Writing the sequence state row via `INSERT` or `REPLACE` follows renames and survives rollback. A temporary sequence survives `DROP DATABASE`, even when database-qualified. A cross-kind replacement fences rather than assuming that the old and new objects can coexist. Sequence calls (including `NEXTVAL` and `NEXT VALUE FOR`) remain conservative; the shared table slot does not imply precise tracking of advances.
- **MySQL/MariaDB AUTO_INCREMENT**: Insertions and writes to a counter column, including the `SERIAL` shorthand, can advance the counter even if the row change is rolled back. Track possible advances across rollback and savepoints; `CREATE TABLE ... LIKE` owns a separate counter and `TRUNCATE` starts a new history.
- **MySQL/MariaDB expression defaults**: `SET y = DEFAULT` in an `UPDATE` or `ON DUPLICATE KEY UPDATE` reads the local inputs of the current default for `y`. For example, `y INT DEFAULT (x+1)` can observe an earlier write to `x`, even when `x` is assigned later in the same list. Unlike a generated column, a stored `y` does not track later changes to `x`.
- **Snapshots & materialized views**:
  - Direct standalone `SELECT a INTO copied FROM src` creates a snapshot on PostgreSQL (procedural variables, nested/set-operation `INTO`, and other dialects remain opaque).
  - `CREATE TABLE ... AS ... WITH NO DATA` binds source schema without consuming source rows.
  - CTAS and materialized-view reads/writes do not follow later base-table mutations; ordinary views remain live. `REFRESH MATERIALIZED VIEW` explicitly reads recorded sources, distinguishing `WITH DATA` from `WITH NO DATA`.
- **PostgreSQL ROWS FROM**: a single FROM input zips its function results
  and NULL-pads shorter results. The analyzer visits every child's arguments
  and RECORD types even when its result columns are not projected; it does
  not infer result widths or cardinalities. A directly joined group keeps
  `USING` keys and conservatively retains the rows used for `NATURAL`
  matching. The editor does not delete individual functions from the group.
- **PostgreSQL INSERT rules**. A typed ALSO or INSTEAD action on a table
  or view may insert, update or delete rows. The analyzer binds action
  relations at rule creation and retains their current data when the
  rule fires, including inputs of INSERT … SELECT and subsequent rules.
  Conditional actions preserve possible earlier rows. The analyzer does
  not decide predicates or infer that an INSTEAD action always runs.
- **PostgreSQL composite rows**: a bare relation or alias can read the entire row. Keep the same-named column candidate too. Within `RETURNING`, `OLD` and `NEW` (or their `WITH` aliases) refer to row images of the write target; a conflicting source binding hides a default name.
- **Single-target UPDATE**: Unqualified SET columns belong to the written table, even if a FROM source has the same column. Do not reject a column because a CTAS or inherited table has an incomplete tracked shape. Reserve catalog-based assignment attribution for dialects with multi-table UPDATE.
- **PostgreSQL partial assignments**: the root column is read and written for
  field, subscript or slice assignments. Bound expressions contribute their
  ordinary dependencies, including nested queries. Occam does not infer
  which elements or fields can change, or whether the engine can bind a
  particular target path.
- **PostgreSQL object casts**: OID alias inputs such as `::regclass` and `CAST(... AS regtype)` can resolve names without a FROM item. Keep a barrier for these lookups except when a recognized sequence call already binds its literal first argument.
- **PostgreSQL default schema**: With no configured namespace or search path, permanent relations, sequences, types, domains and statistics use `public` for unqualified definitions. A temporary relation shadows an unqualified name, but not `public.t`. Explicit paths still take precedence. An unresolved `$user` entry is not treated as an empty path: a bare definition keeps the schema declarations that may determine its owner.
- **PostgreSQL type lookup**: Enums, domains and implicit table and view row types compete in the same search order. A row-type reference depends on the live shape and nested column types, not the owner's data. Dropping the owner can remove dependent columns and domains; a cascade into an explicit composite type fences because individual attributes are not tracked. Removing the first match can expose a different type or domain; a schema-qualified reference skips that search. Generic DROP TYPE, ALTER TYPE RENAME and ALTER TYPE SET SCHEMA also work on domains.
- **Type release**: Retain the drop or rename that freed a reused type or domain name, including table or column removals needed by a restrictive drop. PostgreSQL tables and views also own row types, but sequences and indexes do not. In DuckDB a temporary type can shadow both `q` and `main.q`; an explicit `memory` catalog bypasses that shadow.
- **Schema release**: cascading schema drops release the tracked schema and its member names. A later creation of the same schema retains the drop, and a previously shadowed name can become visible again. An unqualified temporary object is not a member just because its name matches the schema. MySQL and MariaDB temporary tables belong to the session even when their names are database-qualified.
- **PostgreSQL materialized query types**: An outer cast or a direct projection from a known catalog source in CTAS or SELECT INTO can fix a stored column to a mutable enum, domain or row type. When there are several inputs, only a uniquely qualified physical source supplies a projected field type; an unqualified or positional name is not inferred. Keep the definition-time type candidates separately from one-time source rows; do not infer a type through an expression, a set operation, or an unresolved input. A named scalar output of CTAS, SELECT INTO, or a bound ordinary or materialized view carries the same proven type evidence through later copies of that column; casts in a filter or another output do not become its storage type. LIKE copies the stored type, not the source binding. A lone unrenamed star or TABLE source can also forward existing column types by their original names, without guessing positions in an alias list or a mixed projection. A matching type drop stays conservative when the binder has not proved which column depends on it.
- **Foreign-key parent lookup**: In DuckDB and MySQL/MariaDB, a bare
  REFERENCES name uses the child table's namespace. A temporary name
  shadowing a permanent parent in a SELECT does not redirect the key.
  Use the same parent for definition, checks and cascades. PostgreSQL
  still binds in the creation-time search path.
- **Table replacement**: CREATE OR REPLACE TABLE releases index and
  trigger names owned by the replaced table, just like DROP TABLE.
  A prior snapshot or trigger write can keep the old definition, so a
  later reuse of the same slot must retain the replacement.
- **Duplicate column additions**: SQLite, DuckDB and PostgreSQL reject a
  single unconditional ADD COLUMN when the actually bound table already
  has that column. Keep the error and do not install a new definition.
  Matching uses each dialect's name folding and temporary-table scope.
  Conditional and compound ADD do not use this error proof.
  DuckDB's standalone ADD COLUMN IF NOT EXISTS does not replace the
  definition of a proven existing column. A simple built-in or bound alias
  without constraints can skip; retain the statement when its early
  validation is not proven (for example, an unresolved type).
- **DuckDB column ALTER**: a known live standalone index can block
  replacing its bound table's catalog entry, even when it reads a
  different column. Preserve the native rejection for a rename, column
  drop, type or nullability change, key addition, or addition of a NOT NULL
  column. Plain column additions and default changes do not use this
  rule. An index on a different table, a released index, and unrelated
  inline keys do not prove this live-index error. Do not guess opaque
  definitions. DuckDB can also reject adding a primary or unique key
  after a DROP INDEX on the same existing table generation: a TEMP
  table can retain the effect across commit, and a persistent table can
  retain a drop made in the current transaction. The same retained
  index can also block DROP COLUMN or a type change of a known input.
  Do not infer this from an opaque index, physical column positions,
  a fresh table, or an earlier committed permanent drop. RENAME and
  changes to defaults or nullability do not use this retained-index rule.
  For UPDATE, writing an input of an index dropped in the current
  explicit transaction can still move rows on a persistent table.
  Keep that transaction opener when replaying the move; otherwise
  DROP would autocommit. For an affecting release that is no longer
  pending, keep the close that made it effective, or the preceding
  close if the DROP ran between transactions. Preserve earlier
  transaction closes through the relevant boundary so an independently
  retained BEGIN cannot absorb the DROP or make the next BEGIN nest.
  The same applies if a rollback restored an index used by the UPDATE.
  An unrelated index input does not imply a move.
  DuckDB also rejects a type change to a live generated column (even a
  constant) or a column read by a surviving generated expression. Use
  the current table's recorded inputs; do not treat a literal spelling
  or a dropped generated column as a reader.
  A type change to a member of a bound table-owned PRIMARY KEY or UNIQUE
  constraint also fails, including when the requested type is unchanged.
  Unlike a standalone index, an unrelated declaration key does not
  prove that error.
  DROP COLUMN cannot remove an actual member of such a key, even with
  CASCADE or IF EXISTS. Use the same current, bound key membership;
  do not infer storage index effects on earlier non-member columns.
  A bound foreign key on the altered table also rejects dropping or
  changing the type of an actual child column. Use its current child
  membership, not the parent column list or a different table's key.
  DuckDB also rejects RENAME COLUMN on a table-owned foreign-key child
  column or an actual self-referenced parent column, including case-only
  renames. Unrelated columns in that same table can still be renamed.
  If a copied child can survive slicing, keep its recorded foreign-key
  release before a parent's catalog-replacing alteration: DROP COLUMN,
  type or nullability changes, key additions, additions of a NOT NULL
  column, and column or table renames. Even a non-key parent column can
  be blocked by that child. Preserve the rejection when a live external
  child is already bound to this parent; do not infer it from unresolved
  names or a self-reference. The same live child prevents a single-table
  DROP (including CASCADE) or CREATE OR REPLACE TABLE. Skipped CREATE
  TABLE IF NOT EXISTS does not remove the parent. Plain column additions
  and default changes do not require this release.
  A known live standalone index also prevents DuckDB from dropping an
  existing column on its actual owner, even when the index only
  references other columns. A dropped index, a different owner or an
  inline key does not prove this table-level dependency. An index dropped
  in the current uncommitted transaction can still cause a storage-level
  error; this rule does not model that case.
- **DuckDB transaction boundaries**: BEGIN and START both accept an
  optional WORK or TRANSACTION suffix before the READ ONLY/WRITE mode.
  A selected opener keeps the latest preceding explicit close. A close keeps its own
  opener. This prevents nesting when independently selected writes need
  two transaction openers, even if the last block is still open. The
  chain retains control statements, not unrelated bodies or later blocks;
  a read with no transaction dependency does not start this chain.
  DuckDB errors for close without a transaction or a nested BEGIN remain
  fenced; PostgreSQL warnings do not use this error rule. In an explicit
  DuckDB READ ONLY block, keep rejected row writes, alterations, renames,
  and drops of known permanent tables, and rejected permanent table
  declarations, even for a no-op write or CREATE TABLE IF NOT EXISTS.
  An absent DROP TABLE IF EXISTS does not add a fence. Resolved temporary
  tables remain writable; a close clears the mode. The same native rule
  applies to view and sequence declarations, bound index creates and
  drops, bound view and sequence drops, and known permanent sequence
  advances. Use the actual temporary owner, not the input name spelling.
  A missing IF EXISTS drop of these objects is not a proven mutation.
  CREATE SCHEMA and DROP SCHEMA in a persistent catalog request a write
  even when IF NOT EXISTS / IF EXISTS would otherwise skip the operation.
  Permanent type definitions and drops of bound permanent types also
  reject; temporary types and a missing DROP TYPE IF EXISTS remain legal.
  COMMENT ON a bound permanent table, view, column or type also checks
  write access, while the established object scope still applies to
  writable targets. DuckDB rejects COMMENT ON SCHEMA even outside an
  explicit transaction, so preserve its native unsupported operation.
  Outside the read-only rule, a DuckDB restrictive DROP SCHEMA rejects
  when a live, definitely owned table, view, type or sequence remains;
  IF EXISTS only checks the schema's existence. Empty and CASCADE drops
  do not use this test. The built-in main schemas cannot be dropped.
  An ordinary DuckDB CREATE TABLE or CREATE VIEW rejects a definite
  table or view in its actual destination slot. OR REPLACE allows
  replacement of the same kind only; IF NOT EXISTS skips either kind
  after a valid declaration. DuckDB binds the ordinary table's declared
  names and keys before that skip: no duplicate columns or second primary
  key, and no repeated, missing or generated members within a declared
  primary or unique key. Separate UNIQUE declarations can repeat the
  same valid key. CTAS also rejects duplicate written column names but
  may disambiguate duplicate names derived solely from the query.
  A declared table with generated columns still needs a physical
  column. DuckDB also rejects STORED generated columns and an explicit
  NOT NULL or DEFAULT declaration on a generated column. These checks
  do not infer references inside generated or CHECK expressions.
  A column also rejects a second DEFAULT or a subquery written inside
  its default expression, even under a cast, call or unused CASE arm.
  Do not infer binder rewrites or classify text literals as queries.
  A same-name object in an unrelated namespace or a separate catalog
  class, such as a sequence, does not prove a conflict. A DuckDB
  standalone index name is occupied in its actual table's namespace
  even when the existing index belongs to another table. Both ordinary
  CREATE INDEX and OR REPLACE INDEX reject that collision; an index
  in another schema or the temporary catalog does not prove one.
  An ordinary DuckDB CREATE TYPE or CREATE SEQUENCE rejects a definite
  object of that kind in its actual destination slot, not a same-name
  object in another namespace. IF NOT EXISTS and OR REPLACE retain
  their existing behavior except that DuckDB CREATE OR REPLACE TYPE
  now preserves the same rejection as restrictive DROP TYPE when a
  still-unmodified table column or another type definitely binds the
  old definition. A table schema write may remove DuckDB's initial
  catalog binding without changing the column's stored type, so old
  column metadata alone no longer proves the removal will fail.
  Possible reads, such as stored view casts, are not bound owners.
  Ordinary CREATE SCHEMA also rejects a
  known schema in its actual slot. OR REPLACE SCHEMA is restrictive:
  an internal main schema or a definite surviving member prevents
  replacement, as for restrictive DROP SCHEMA. A legal IF NOT EXISTS
  leaves the existing schema and its contents alone. A second
  unconditional DROP of an explicitly qualified table, view, type,
  sequence, index or schema preserves the missing-object error while its
  recorded release still proves the slot is vacant. Catalog-transparent
  reads and the actual close of the release's own transaction can
  intervene. Unrelated transaction closes, other catalog changes,
  search-path lookups and IF EXISTS do not use that proof. Modeled
  column alterations on an explicitly released DuckDB table also
  preserve the missing-table error. The statement-level ALTER TABLE
  IF EXISTS skips that check; an optional column action does not.
  DuckDB CREATE INDEX uses the same exact release proof for its owner.
  DuckDB COMMENT ON table, view, column or type preserves a
  missing-target error using that same exact released slot proof.
  A DuckDB foreign key to a known table in a different schema or
  between the embedded permanent and temporary catalogs is rejected
  before IF NOT EXISTS can skip the child. Missing parent qualifiers
  inherit those of the child, not the current schema or a temporary
  shadow; `memory.p` selects the catalog and still inherits the child's
  schema. A proven binding needs only the referenced table, not the
  result of a separate session-relative lookup. Unknown parents retain
  the prior conservative read. A known external parent also needs a
  table-declared key: an omitted reference list uses only its primary
  key; an explicit list must match an ordered PRIMARY KEY or UNIQUE
  constraint and the child arity. A standalone UNIQUE INDEX does not
  qualify. An actually bound view or a parent slot still known absent
  after DROP also rejects the declaration before IF NOT EXISTS skips.
  Ordinary reads and the real close of the DROP's own transaction can
  retain that proof; an intervening catalog-changing statement can
  prevent it. A same-name object in another namespace is not evidence
  of either error, and a self-reference binds the incoming
  definition. Do not infer key availability for unknown parents or
  opaque table copies.
- **ABORT** is a full rollback alias in DuckDB and PostgreSQL, including
  the optional WORK/TRANSACTION suffix. PostgreSQL also allows its
  normal full-rollback completion tail. ABORT is not ROLLBACK TO a
  savepoint and is not treated as transaction control in other dialects.
  It is not reserved in expressions or changed in SQLite conflict actions.
- **SQLite constraint changes (3.54)** resolve a written name on the
  target table in declaration order. ALTER can add a CHECK and drop a
  named CHECK, foreign key or explicit NOT NULL constraint. A duplicate
  ADD, a missing DROP or a primary or unique key DROP preserves the old
  definition. If existing rows may prevent validation of ADD CHECK or
  SET NOT NULL, replay keeps the change and its history. Lint reports
  `unverified-alter` and avoids assuming the new schema. A subsequent
  DML conflict policy applies only after validation succeeds. IGNORE can
  preserve an earlier value, REPLACE can substitute a default and
  ROLLBACK can end the transaction. Explicit DML policies override
  these defaults.
- **SQLite key-column ALTER**: a standalone ADD COLUMN cannot add an
  inline PRIMARY KEY or UNIQUE constraint. A standalone DROP COLUMN
  cannot remove a column of a table-owned PRIMARY KEY or UNIQUE key.
  Preserve the native rejection without changing the tracked definition.
  SQLite also rejects DROP COLUMN while an attached index still has a
  known key, expression or predicate read of that column. Use the live,
  bound index after drops, renames and rollback; do not guess opaque
  index inputs. Released indexes still use their own dependency history.
  A surviving generated column with a bound read of the dropped column
  also makes SQLite reject the change. A generated column that is itself
  dropped or already removed is not a surviving reader. With a fully
  tracked ordinary table declaration, also preserve errors for a missing
  column or removal of the last non-generated column. Do not infer a
  complete column list from CTAS. The same declared-column facts preserve
  missing-source and occupied-destination RENAME COLUMN errors; a
  spelling-only rename remains legal. SQLite cannot rename columns of a
  known view through ALTER TABLE.
- **DuckDB CHECK dependencies** use the physical columns of the
  declaration. A table qualifier precedes the column. Fields such as
  `s.x` and `s.y` both depend on `s`. Dropping the only input removes
  the check, even when it was declared on another column. A check with
  multiple inputs blocks dropping any of them. A type change on a bound
  input is also blocked. Incomplete bindings keep the old definition.
- **DuckDB column names**: With a complete declared column list on the
  resolved table, retain missing-column errors for ALTER COLUMN type,
  default and nullability actions. Also retain native rejection of
  SET NOT NULL, SET DEFAULT and DROP DEFAULT on generated columns, or
  DROP NOT NULL on a table-owned primary key column. DROP NOT NULL on a
  generated column and ordinary attribute changes retain their existing
  paths; this is not row-level NOT NULL validation or default lineage.
  The same declared-column proof retains rename errors
  for an absent source column or an occupied destination. Identical and
  case-only names are legal. Table-level
  IF EXISTS cannot suppress a missing column on a surviving table. Do not
  infer missing columns from CTAS or a possible schema binding. An ordinary
  DROP COLUMN of an absent name uses the same proof. Only action-level
  DROP COLUMN IF EXISTS suppresses this error on a live table; the
  table-level condition does not. Read-only checks still apply first.
  On an existing column, either spelling of DROP also preserves native
  rejection if a surviving generated column reads it, or a complete
  column list proves it is the last non-generated column. A generated
  constant is not a stored column, and a generated column that was
  already removed is not a surviving reader.
- **DuckDB ADD COLUMN declarations**: The engine rejects adding generated
  columns and adding inline PRIMARY KEY, CHECK or REFERENCES constraints.
  UNIQUE and NOT NULL are allowed on a regular ADD COLUMN where their
  existing data and catalog conditions permit, but neither is supported
  with ADD COLUMN IF NOT EXISTS. Preserve these declaration errors
  before table lookup, even under ALTER TABLE IF EXISTS, without
  installing a column or its constraints.
- **DuckDB ALTER TABLE constraints**: DROP CONSTRAINT is unsupported
  before table binding, even with either IF EXISTS. Plain ADD CHECK and
  ADD FOREIGN KEY instead fail on a live table after the existing owner
  and read-only checks, so ALTER TABLE IF EXISTS skips an absent owner.
  Do not install or release constraints on these rejected paths.
  ADD PRIMARY KEY and ADD UNIQUE keep native errors for repeated members,
  generated members and members absent from a fully declared table.
  The live table may own only one primary key, and an identical ordered
  UNIQUE tuple cannot be added again. Names alone and reversed UNIQUE
  tuples are not duplicates. Do not infer missing CTAS members or model
  validation of current row values.
- **Column-list ALTER on views**: SQLite, DuckDB, and PostgreSQL reject ADD COLUMN and DROP COLUMN on a known ordinary view; PostgreSQL rejects them on materialized views as well. Keep the failure before attempting any subcommand. DuckDB also rejects column attribute changes, column renames and ADD CONSTRAINT on an actually bound view, without changing the stored view. A whole-view rename remains legal, including DuckDB's ALTER TABLE spelling.
- **DuckDB ALTER VIEW**: Accept RENAME TO with a single destination
  identifier, including a quoted literal dot. Reuse the existing
  source-relative rename only after binding a proven view, not a
  same-name table. Leave unknown sources behind a barrier even with
  IF EXISTS. Column renames and qualified destinations are not accepted.
- **DuckDB relation renames**: A table or view cannot take another
  table or view's name in its actual destination namespace. Use the
  source-relative catalog and schema. A same-name object in the other
  TEMP/permanent namespace or a different schema is not a collision,
  and neither is a same-name type, sequence or index. Same-name and case-only renames are legal in a
  writable catalog. A read-only transaction also rejects permanent
  view renames, even for the same name; renaming a TEMP view is allowed.
  A source slot vacated by a real rename is available to the existing
  exact-slot release proof, just like a dropped relation. Only a vacant,
  exactly resolved slot and the existing visibility window suffice:
  ordinary lookups need explicit qualification, while foreign keys
  reuse their already resolved parent slot. An occupied endpoint is
  not a release. INSERT, UPDATE, DELETE, MERGE and TRUNCATE use the
  same exact-slot and visibility proof after a DROP or rename. A known
  missing write target retains the native error without recording a write.
  Explicit INSERT and UPDATE target lists cannot repeat a bound name,
  including case-equivalent spellings. Target columns must also exist on
  the bound declared table and cannot be generated columns. Pseudo-rowid is not a
  declared target. Do not use inferred BY NAME output names or synthesize
  a complete CTAS column list for these rejection proofs. MERGE checks
  the written columns of each arm separately, including arms with a
  false condition. Reusing a target column in more than one arm is legal;
  do not infer target columns for the implicit UPDATE or INSERT forms.
  INSERT checks explicit ON CONFLICT DO UPDATE assignments before
  recording either write effect, even if no row conflicts or the update
  filter is false. The input list and the SET list are separate groups.
  These column proofs do not infer which conflict arbiter is accepted.
- **DuckDB index syntax**: Give CREATE INDEX an unqualified index name.
  Qualify the owning table instead; a quoted dot in the index name is
  literal. Put USING after the table and before the key list.
- **Index owner kind**: SQLite, DuckDB, and PostgreSQL reject index creation on a known ordinary view, even if an IF NOT EXISTS index already has that name. Keep that error without installing an index in the catalog. PostgreSQL materialized views can own indexes.
- **SQLite index syntax**: Qualify the index name, not the table after ON.
  An identifier containing a quoted dot is still a single name. Explicit
  NULLS FIRST/LAST is not valid on index keys, with or without IF NOT EXISTS.
- **SQLite conditional indexes**: CREATE INDEX IF NOT EXISTS checks the
  table before skipping an existing index in its database. An existing
  index keeps its original owner, keys and uniqueness. Expression keys
  and partial predicates stay fenced even for a duplicate: SQLite parses
  them before skipping. A new index also fences on unknown inputs,
  CTAS targets or uniqueness checks on existing rows.
- **SQLite CREATE TABLE declarations**: unlike DuckDB, SQLite skips an
  existing table or view in the CREATE slot before binding a conditional
  declaration. When it actually creates a table, preserve errors for
  duplicate column names, a second primary key, key members missing from
  the new table, a generated primary-key member, or a table with no
  physical column. WITHOUT ROWID needs a declared primary key; UNIQUE
  does not satisfy this requirement. A UNIQUE key may contain generated
  or repeated columns.
  Do not validate derived CTAS output names as written columns.
- **SQLite generated write targets**: an explicitly written generated
  column rejects INSERT or UPDATE, including a conflict SET list, even
  if the statement would change no rows. All potential effects of the
  same statement share the authored evidence, including REPLACE's
  implicit delete. A generated UNIQUE column can still be an arbiter;
  do not treat repeated ordinary target names as DuckDB errors.
  For a definitely declared table, also retain a write naming a missing
  column. An actual rowid alias is writable on a rowid table and a
  declared column may shadow it. WITHOUT ROWID has no implicit
  alias. Do not infer a complete column list for CTAS or a virtual table.
  A qualified write target is known missing after an exact DROP or a
  rename vacates its source within the existing catalog visibility
  window, or when a live index occupies that exact slot. As with ALTER TABLE, do not extend either proof to a
  bare name that could resolve in another namespace.
  A plain unquoted arbiter name absent from the resolved ordinary table,
  including its implicit rowid names, preserves the write error. Generated
  columns may be arbiters; expression, quoted-name and unique-key matching
  are not inferred by this check.
- **SQLite view write binding**: preserve a write error on a freshly
  bound main or TEMP view without a matching INSTEAD OF trigger. Checks
  use the actual event and the written UPDATE OF intersection. Only
  catalog-transparent reads and definitions of still-attached triggers
  may intervene; other changes are not proof of trigger absence.
  A written ON CONFLICT clause still rejects a view even with INSTEAD OF
  triggers, including DO NOTHING and statements with a separate OR
  policy. Ordinary INSERT OR IGNORE and REPLACE are not UPSERT clauses;
  a possible internal REPLACE delete does not bind a second view write.
- **SQLite DROP COLUMN validation**: a view with a just-released source
  can reject the change even on another table. Use the stored resolved
  source, its tracked release and the existing catalog visibility window.
  Only the target database and TEMP are validated here. Keep the reader
  definitions and observed releases, not unrelated prior writes. Do not
  assume invalidity for a rebound source or a bare TEMP reader; databases
  with live triggers stay outside this view-only proof.
- **SQLite shared names**: tables, views and indexes share names within
  one database. A live index blocks even CREATE TABLE or VIEW IF NOT
  EXISTS. Tables and views can skip each other with IF NOT EXISTS, and
  duplicate index declarations can skip an index. Other known conflicts
  fence rather than replacing the occupant. A snapshot can retain an old definition, so
  keep the drop or rename that freed a reused name. Main and temporary
  databases are independent; triggers do not occupy these slots.
- **SQLite table renames**: ALTER TABLE ... RENAME TO cannot rename a known
  ordinary view. Preserve that native error without moving the binding.
  A bound table can still be renamed if a different namespace has a
  same-named view. ALTER TABLE also preserves the missing-relation error
  for an exact slot freed by the immediately preceding DROP. A bare
  name may still resolve in another database.
- **PostgreSQL shared names**: tables, views, sequences and named indexes compete for the same name within a schema. Reusing a name across those kinds retains the corresponding release, including in the temporary schema. Conditional table, view and sequence definitions do not install a second owner over a known object.
- **DuckDB table casts**: Keep casts in stored defaults, checks and generated expressions separate from declared column types. Writes can rebind an expression against a new temporary type or search path. Reads of virtual generated values can do so again, including through an enclosing view; stored defaults on their own do not re-evaluate on a scan.
- **DuckDB nested views**: A temporary view can inherit an outer permanent view's schema for its table sources. Even a constant projection depends on the rows from the current binding. An explicit `memory` catalog in the temporary view still bypasses temporary tables. Follow the same scope for `rowid` and sampling, and keep releases of sources captured by the enclosing view.
- **DuckDB view casts**: Resolve stored type names at definition and on every read, including nested views. A new enum can reverse ordering without changing its labels. Preserve the first visible type and releases exposing it; a permanent view searches temporary types, its own schema and `main` before the caller's path.
- **PostgreSQL ordinary views**: column lineage, condition columns, and conservative source reads refer to the relations bound at definition time, not to same-named relations in a later `search_path`. Catalog renames update those references. DuckDB's dynamic view resolution is unchanged.
- **PostgreSQL materialized views**: refresh reads the sources bound by the stored definition, including after an underlying rename or a change to `search_path`. Reads use the stored snapshot. `CREATE` or `REFRESH ... WITH NO DATA` binds source schema without scanning rows and leaves the view unpopulated. Scans of an unpopulated view, including through ordinary views, receive a relation-scoped barrier. Refresh with data makes the snapshot scannable even if it has zero rows; transaction rollback restores the prior population state.
  A refresh of a defined non-materialized relation, use of CONCURRENTLY with
  WITH NO DATA, or a concurrent refresh of a known unpopulated view gets a
  global barrier to retain the engine error even for unrelated result roots.
- **Direct view writes**: DuckDB rejects writes to defined ordinary views,
  and PostgreSQL rejects writes to defined materialized views. PostgreSQL
  also rejects TRUNCATE on an ordinary view, even if it is updatable.
  Keep these errors when the result root does not read the target. An
  external name or an ordinary PostgreSQL INSERT, UPDATE, DELETE, or
  MERGE is not classified as a rejection by this rule.
- **Conditional sequence definitions**: `CREATE SEQUENCE IF NOT EXISTS` on a known sequence preserves its prior advances. A missing or dropped sequence starts a new history. Reusing a released name or exposing a previously shadowed sequence keeps the relevant DROP, even if an earlier allocation survives in a table.
- **Literal sequence references**: PostgreSQL `pg_temp.q` and DuckDB `temp.q` use the same temporary owner as the corresponding DDL. DuckDB also accepts `temp.main.q`; `main.q` can be shadowed by a temporary sequence, while `memory.main.q` bypasses it.
- **Releasing a foreign key**: a snapshot can keep an earlier child declaration alive. In PostgreSQL, DuckDB, MySQL and MariaDB, a restrictive parent drop can therefore need a later child drop or key removal. PostgreSQL `DROP TABLE ... CASCADE` removes incoming keys itself; DuckDB still needs them released before a drop or table replacement.
- **Writes after a foreign key release**: with checks enabled at the parent write, deletes, restrictive truncation and updates of referenced columns can need the former child's removal. A plain insert or a change to unrelated columns does not. A detached key cannot emit new cascades.
- **PostgreSQL detached foreign keys**: a restrictive key or unique index drop retains the child removal for its referenced column set. A parent column drop or type change uses membership in that set, including renamed columns and implicit primary keys. Independent columns and explicit `CASCADE` do not require that removal.
- **PostgreSQL foreign keys**: removing a parent schema, table, column
  or key with `CASCADE` can alter a surviving child. Keep the release
  in that child's schema history. References added through `ALTER TABLE`
  can also retain the original parent when its name is reused. An explicit
  column list may bind to a standalone unique index; dropping the sole
  matching plain index with `CASCADE` removes the FK. Competing or opaque
  key support and potentially rejected restricted drops fence instead of
  inferring PostgreSQL's physical choice.
- **PostgreSQL generated names**: A copied table generation can retain its
  implicit serial/identity sequences and primary/unique indexes. When a table,
  column or key is removed, later table, view, sequence and index names in the
  same namespace can require that release. Use the exact name for an explicitly
  named constraint; do not synthesize server-generated spellings. Fence an
  unresolved DROP CONSTRAINT that could target an unnamed key, since spelling
  can depend on existing names. Changing a serial default alone does not
  release the owned sequence. A later owner can also require an earlier table
  or view to occupy a name while PostgreSQL disambiguates its generated name.
- **PostgreSQL inserts through views**. A single-source projection can
  map direct columns and stars, including aliases, nested views, filters,
  ordering, explicit `ALL` and `WITH [LOCAL|CASCADED] CHECK OPTION`.
  A rejected check can still have evaluated a default. Simple computed outputs are not writable
  source columns. An unproven source order cannot rule out a positional
  default. Materialized and aggregate views are outside this mapping.
  An omitted column or explicit `DEFAULT` can run a sequence-backed
  default at INSERT, not at CREATE VIEW or ALTER VIEW. Competing view
  and base-table defaults may both be retained. Direct inserts into a
  partition child use its own defaults.
  A rejected `CREATE OR REPLACE VIEW` can leave an earlier INSERT route
  active. Occam keeps the possible routes, separate from normal view reads;
  it fences a table, schema or column drop when those bindings can change
  what the drop removes.
- **PostgreSQL DEFAULT assignments**: explicitly defaulted columns in
  UPDATE, ON CONFLICT DO UPDATE and MERGE UPDATE may evaluate stored
  sequence defaults. UPDATE through a view evaluates the view's own
  default rather than inheriting the base-table default used by INSERT.
  Conditional writes and supported INSERT-triggered rewrite rules preserve
  dependencies without assuming a row matched or the action fired.
- **PostgreSQL owned defaults**: For explicitly declared `serial` variants and identity columns, possible allocations depend on the preceding allocation for the same owner, even after renames, row deletion, truncation or rollback. Insertions and assignments targeting those columns may allocate; reassignments and INSERT … SELECT also retain target or source heap history because scan order can determine which row receives each value. Unresolved accesses that may reference an implicit owner fence instead of guessing a sequence name.
- **DuckDB TRUNCATE**: checks existing incoming foreign-key rows, not
  just the child declaration. Keep row presence, the referenced child
  columns, and the relevant transaction boundary. Read self-references
  before the reset. In an explicit transaction also use the opening
  snapshot of the same child generation: a pending delete or key update
  can leave a committed reference visible. Parent DELETE and referenced-key
  UPDATE use the same boundary. In autocommit, retain the last explicit
  close so an independently selected earlier BEGIN cannot turn the child
  change into an uncommitted release. An in-place update to an unrelated
  parent column does not add this dependency.
  A DuckDB UPDATE that reinserts rows can check all incoming keys, even
  without assigning any parent key. Reuse the existing row-replacement
  classification (including bound index inputs, RETURNING and non-in-place
  storage) to retain the matching child rows and their recorded releases.
  DuckDB MERGE uses the same incoming-key rules for its DELETE and UPDATE
  actions, including UPDATE reinsertion. Its INSERT action does not take
  the place of an update to an existing key.
  Unrelated child columns are not inputs to the TRUNCATE check.
- **PostgreSQL TRUNCATE**: `RESTART IDENTITY` retains the existing table and cascade writes and adds an explicit ordering barrier for the unmodeled owned-sequence reset. The analyzer does not guess the name of a generated sequence or treat the reset as a nontransactional `nextval` write. Default and explicit `CONTINUE IDENTITY` do not add this barrier.
- **MariaDB anonymous blocks** execute at the point where they appear.
  For a top-level `BEGIN NOT ATOMIC ... END` the static slice keeps the
  preceding statements and the block through any later observation.
  The body stays opaque, including handler decisions and possible session
  or table changes. Ordinary transaction openers and stored definitions
  keep their own semantics.
- **MariaDB system-time reads**: a written `FOR SYSTEM_TIME` selector
  retains earlier relation history, including overwritten values and
  histories reached through ordinary views. Temporal expressions contribute
  their own reads. CTE inputs with unproved binding conservatively retain
  the statement's physical input histories. The analyzer does not evaluate
  timestamp windows, infer which versions survive, or model an implicit
  session-wide as-of selector.
- **MariaDB history purges**: `DELETE HISTORY` removes archived versions,
  not current rows. A resolved base-table purge reads its cutoff and touches
  the table's history without advancing the live write frontier or propagating
  an ordinary DELETE event. A later system-time scan, including a stored
  view, retains the purge. Explicit transactions, uncertain target identity,
  and cutoff reads that may resolve back to the target use a named global
  barrier. In particular, MariaDB 13.1.2 can use its multi-table DELETE path
  and fire triggers for a self-reading cutoff or legacy index hints; hints
  and explicit target partition selection are not modeled. `ROW_COUNT()`
  observes the affected history rows, so that diagnostic has an explicit
  ordering barrier.
- **MySQL statement diagnostics**. `@@warning_count`, `SHOW WARNINGS` and
  `SHOW COUNT(*) WARNINGS` retain the preceding producer and its inputs.
  A diagnostic SHOW preserves the messages. A SELECT sees the previous
  count before replacing the diagnostics with its own.
- **MariaDB statement results**. `ROW_COUNT()` observes the last statement
  status. `FOUND_ROWS()` follows the preceding SELECT, including one with
  `SQL_CALC_FOUND_ROWS`, across DO, SET and ordinary DML. Returning rows
  from DELETE or a VALUES-based INSERT or REPLACE does not by itself
  replace that count. A query inside a mutation can affect it, so a later
  `FOUND_ROWS()` conservatively retains the replay prefix. A SELECT that
  reads either value publishes a new result.
- **MariaDB CTE cycle restriction**: `CYCLE ... RESTRICT` matches keys
  against the CTE's output, without creating a mark or path column.
  The analyzer retains reads from all arms, including producers of
  unprojected cycle keys, but does not infer row counts or termination.
  The editor preserves the keyed CTE body and positional column list;
  full CTE removal still includes the suffix.
- **MySQL/MariaDB named table modifiers**: `PARTITION (...)` restricts the
  input; legacy index hints affect access paths and may require named indexes.
  The analyzer retains the resolved relation's reads and schema/write history,
  including through ordinary views. It does not infer partition membership,
  key availability, optimizer plans, or row counts. Where physical identity
  cannot be proved, the `MySQLTableAccessBarrier` conservatively preserves
  history; a MySQL CTE reference is not a same-named physical table. Column
  removal does not rewrite partition or hint requirements.
- **MySQL/MariaDB temporary InnoDB tables**: `CREATE TEMPORARY TABLE ... ENGINE=InnoDB` keeps the definition across rollback while transactional row changes are restored, including rollback to a savepoint. Drops are not undone; a replacement table does not inherit the old table's rows. Without an explicit engine the temporary definition survives and either row history may be needed.
- **MySQL/MariaDB storage engines**: explicit `ENGINE=MyISAM` and `ENGINE=MEMORY` writes survive transaction and savepoint rollback, without changing permanent DDL's implicit-commit behavior. Explicit unmodeled engines get a global ordering barrier. An omitted permanent engine keeps the normal default path unless the session default was explicitly set before creation. A known `ALTER TABLE ... ENGINE` conversion may fail: on the affected table a later rollback retains both the potential surviving writes and the undo boundary. A table copied with LIKE carries that uncertainty; an explicit ENGINE on a new table does not inherit it.
- **MySQL/MariaDB MERGE storage**: a MERGE table reads and writes its MyISAM
  members. A backward slice keeps the full prefix through its root after a
  `CREATE` or `ALTER TABLE` with `ENGINE=MERGE` or `ENGINE=MRG_MyISAM`.
  The same applies to `UNION` or `INSERT_METHOD` table options without an
  explicit engine: the default or existing engine could be MERGE. Explicit
  MyISAM on the same statement does not route. The fence is conservative,
  even after a later DROP; Occam does not bind per-member storage routes.
- **MySQL/MariaDB foreign keys**: engine-driven referential actions retain child writes, including transitive cascades, without firing child SQL triggers. Direct SQL writes, including statements inside a trigger body, still use the normal trigger path.
- **PostgreSQL column statistics**: `ALTER TABLE ... ALTER [COLUMN] ...
  SET STATISTICS` accepts `DEFAULT` or a signed decimal integer and
  records a metadata change without replacing column inputs. Unresolved
  or generated columns, targets below -1, or mixed ALTER actions keep a
  semantic fence. The catalog does not distinguish virtual columns (which
  reject this operation) from stored ones. PostgreSQL applies the effective
  target, including its upper limit.
- **PostgreSQL constraint validation**: `ALTER TABLE ... ADD ... NOT VALID`
  records a pending CHECK or foreign key. It skips validation of
  existing rows, but PostgreSQL still checks expressions, key compatibility
  and later writes, so installation keeps a semantic fence.
  A standalone `VALIDATE CONSTRAINT` on a known valid CHECK or foreign
  key is a no-op. Pending, unresolved or compound validation retains a
  semantic fence. Table-level NOT NULL is outside this production.
- **Cascade diagnostics**: `--dump-facts` collects possible foreign-key writes from the same catalog scan as slicing, including database switches, transactional DDL and trigger effects. Direct writes keep the input target. Inferred cascades use resolved names; SQLite now distinguishes `main.c` and `temp.c` rather than reporting a bare `c`. These are possible writes, not a count of rows that actually changed.
- **PostgreSQL foreign keys**: the parent binds when the constraint is installed, not when its name is later used under a changed `search_path`. An unresolved parent stays unbound and fences that definition. Cascades and checks use the bound relation; the PostgreSQL facts dump uses the same tracking as the dependency graph.
- **PostgreSQL CREATE TABLE LIKE**: every source contributes a schema-only dependency. The catalog snapshots known column names and per-column type/domain references at creation without copying rows or establishing a live source link. Optional copied metadata is not synthesized: effective `INCLUDING` options and incomplete sources (such as tables whose inherited columns are not stored locally) fence creation and writes to the copy. `EXCLUDING` cancels the corresponding option in clause order.
- **SQLite primary keys**: column nullability reflects stored values. An ordinary rowid-table primary key is nullable unless its column declares `NOT NULL` or aliases the rowid (a single exact `INTEGER` key, except inline `PRIMARY KEY DESC`). All primary-key columns in `STRICT` or `WITHOUT ROWID` tables are non-nullable.
- **`RETURNING *`**: an update can expose unassigned fields of the target. PostgreSQL also expands joined `FROM` or `USING` inputs on UPDATE, DELETE and MERGE; a qualified star can select just one side. In DuckDB, SQLite and MariaDB the bare star projects only the target row. MariaDB permits only single-table UPDATE RETURNING; unmodeled OLD_VALUE calls remain fenced.
- **PostgreSQL, DuckDB and SQLite UPSERT**: an INSERT with `ON CONFLICT ... DO UPDATE` records both a possible insert and a possible filtered update under the same statement. Only assignment targets from update arms are update columns; inserted columns and a lone `DO NOTHING` arm do not imply an update. The possible update uses the ordinary UPDATE trigger and foreign-key action analysis; the analyzer does not predict row conflicts. Explicit arbiter expressions read their input columns. Without an explicit key list (including PostgreSQL's named constraint form), conservatively consult all primary and unique keys. Only SQLite also consults implicit rowids. When a possible update has `RETURNING`, keep the stored row as well: the output can include fields omitted from both the input and assignment lists.
- **DuckDB INSERT OR**: both `OR IGNORE` and `OR REPLACE` probe existing unique keys. Unlike SQLite, DuckDB's `OR REPLACE` updates supplied columns on conflict without deleting the row. A partial insert can therefore leave omitted values unchanged.
- **SQLite REPLACE**: explicit `REPLACE` and `INSERT OR REPLACE` record a possible conflict delete before the insert, including foreign-key actions when enabled. The replaced table's DELETE triggers are possible unless `recursive_triggers` is known to be off; child cascade triggers are independent of that switch. Assignments to `recursive_triggers` retain their existing fence. Explicit `UPDATE OR REPLACE` keeps the corresponding conflict delete, scan order and column defaults. This does not infer implicit conflict policies from constraint declarations.
- **Deferred foreign keys**: SQLite and PostgreSQL can satisfy an initially deferred key after the referencing write. Keep the transaction opener for that write, and the frame's mutations at its close (including an outer SQLite `RELEASE`). This conservatively includes other writes in the same frame, not unrelated reads or earlier transactions. A PostgreSQL write with no explicit opener can belong to an implicit batch and fences globally. Immediate checks and disabled enforcement do not use this rule.
- **PostgreSQL constraint timing**: Inside an explicit transaction, `SET
  CONSTRAINTS ALL DEFERRED` / `IMMEDIATE` overrides the timing of modeled
  deferrable foreign keys. A named target updates the matching explicitly
  named deferrable foreign keys in a known schema; unqualified names require
  a single resolved schema, and the modeled catalog must establish the
  selected inventory. The setter and constraint declarations are retained
  where needed. An override is transaction-local: rollback to a savepoint
  restores the prior mode, and transaction closure clears the overrides.
  Non-deferrable keys are not made deferrable by `ALL`. Unsupported named
  constraint kinds, incomplete name inventories, and unresolved targets
  keep a conservative dependency barrier and replay history rather than
  assuming a successful mode change. Switching to `IMMEDIATE` after a
  potentially deferred check preserves the necessary mutation and
  transaction history, including the closing transaction boundary when a
  failure is possible. Without an explicit transaction, preserve an
  implicit-batch barrier. This models timing dependencies for foreign keys,
  not deferrable primary/unique/exclusion checks or a complete simulation of
  constraint violations and transaction aborts.
- **PostgreSQL constraint rename**: a proven standalone rename preserves the identity of a directly named ordinary CHECK or foreign-key constraint. Directly named primary and unique keys also move their backing index slot, including its old-name release and new-name reservation. Unknown names, occupied destinations, unproven index backing and inherited or partitioned constraints retain a conservative ALTER barrier instead of predicting a rename.
- **Relation DROP kind**: SQLite, DuckDB, and PostgreSQL reject a known relation of the wrong kind, even with IF EXISTS. Keep the rejection without applying the DROP in the dependency catalog. A name in an unrelated object namespace or an unknown external relation is not proof of that mismatch. An immediate non-optional DROP of the same explicitly scoped slot just released by a DROP retains the missing-object error; bare lookup and IF EXISTS do not establish that error. SQLite also retains it across catalog-transparent reads, including in modeled ALTER TABLE operations and table or column renames; this does not generalize to transaction closes or other intervening writes. Explicit main/temp DROP INDEX and DROP TRIGGER use the same read-only interval with their separate recorded object releases. An ordinary SQLite DROP of a table, view, or index also keeps a missing-object error when the exact shared table/view/index slot is known to be occupied by the other class. IF EXISTS suppresses this DROP error, and trigger names are not part of this shared slot. A live index also proves that modeled SQLite ALTER TABLE and rename operations cannot target a table in that exact slot. SQLite CREATE TRIGGER preserves failure for a proven missing explicitly qualified owner and for an ordinary duplicate trigger name in the resolved trigger schema. A legal conditional creation or a same-named trigger in a different schema does not imply duplication.
- **SQLite DROP TABLE**: with foreign keys enabled, the implicit delete records child writes for supported referential actions. The dropped table's SQL triggers are removed before those actions; cascaded child triggers can still run. Reachable `RESTRICT` and `NO ACTION` checks remain fenced because success depends on live rows and deferral. With enforcement disabled, no child writes are inferred.
- **Schema & namespace moves**: `ALTER VIEW s.v SET SCHEMA dest` preserves lineage at the new name; bare MySQL and MariaDB table rename destinations use the active database, even for a qualified source. This includes temporary tables where the operation supports them and MariaDB sequences. A cross-database move of a view or a table with triggers is fenced: both engines reject it. PostgreSQL bare renames retain the resolved source schema. Schema-owned definitions, namespace switches, and moves retain schema-generation dependencies. A dropped schema can predate the script: preserve the release for reuse of that name and for search paths that skip it. Ambiguous mutation targets are fenced rather than mutating every possible match.
- **Partitioning & inheritance**: `PARTITION OF` / `INHERITS` parents, `ATTACH` / `DETACH PARTITION`, and `ONLY`-aware parent/child reads and writes are modeled.
- **Session & storage settings**:
  - **DuckDB search path**: `SET search_path` replaces a previous `USE`. Bare names, including type casts, search the listed schemas before falling back to `main`. For bare table-bound types, also keep possible definitions or releases in the table schema and `main`: column declarations, defaults and column additions can resolve differently. A possible read is not proof of column ownership. Fence a matching drop while the ambiguous table is live instead of assuming that the drop failed. A reference such as `memory.t` uses the first catalog-qualified entry for memory, or `main` if none was set. A bare first entry inherits a previously selected catalog. Quoted dots, commas and `$user` are literal; unmodeled catalogs and ambiguous spellings fence.
  - **PostgreSQL creation paths**: an absent first `search_path` schema may be supplied externally or skipped. For unqualified tables, views, sequences, types and domains, keep possible fallback schemas from declaration time. A DROP SCHEMA affecting a provisional owner or one of its alternatives cannot safely decide which objects to remove; fence that mutation. Enums, domains and implicit row types compete in the same namespace; reading a row type retains its shape, not row data. Consider these candidates before later search-path matches. Indexes inherit their table’s possible schemas. Fence a release or reuse of a provisional index name, but not an earlier exact path match. An exact qualified owner still takes precedence. Fence ambiguous writes and stored bindings, reuse of a provisional name, conditional definitions that can collide, and uncertain name releases rather than guessing which owner changed.
  - `USE` survives rollback in MySQL, MariaDB and DuckDB; InnoDB's session `foreign_key_checks` survives both full and savepoint rollback. PostgreSQL restores `search_path` at a rollback and removes local overrides at commit. An ordinary `SET search_path` supersedes the earlier local setting. A PostgreSQL `SET LOCAL` without an explicit transaction is conservatively fenced because batch and statement-at-a-time execution can differ.
  - Scoped `foreign_key_checks` assignments (`bare` / `SESSION` / `GLOBAL` / `@@`; `@user` variables and foreign qualifiers still fence). For InnoDB, a session with checks disabled can drop and recreate a referenced parent without removing the child key. Once checks resume, supported actions apply to the replacement, including after `DROP TABLE ... CASCADE`.
  - SQLite `PRAGMA foreign_keys` and inert storage pragmas (`journal_mode`, `synchronous`, `cache_size`, `page_size`); assignments to `recursive_triggers` and `temp_store` fence. An unrecognized schema qualifier on `foreign_keys` is fenced rather than interpreted as a session change.
  - **Views & temporary shadowing**: `postgresql` binds views to relation identities, so `RESTRICT` rejects drops and `CASCADE` drops dependent views. SQLite rewrites table and column references in the namespace of the view (so a permanent view ignores a temporary shadow even during a rename), but can rebind after a drop. DuckDB, MySQL, MariaDB and ClickHouse keep source names in ordinary views: a new table or column with the old name can supply the result. When a surviving view needs both the original and replacement definitions, keep the DROP or rename that freed the name. An intervening `CREATE OR REPLACE` does not erase the need for a DROP when a retained snapshot still uses an earlier view or table definition. `sqlite` permanent views ignore `TEMP` shadows (`semPermViewIgnoresTemp = True`); `mysql`/`mariadb` scope `TEMPORARY` tables by active database (`semTempInNamespace = True`) while `mysql` `RENAME TABLE` skips shadowing `TEMPORARY` tables (`RenamePermanentRelation`) and `mariadb` `RENAME TABLE` renames them (`RenameRelation`).
- **Routines & sequences**:
  - Unproved scalar routines and deferred stored expressions (including sequence defaults) fence conservatively across all dialects while preserving argument column reads. SQLite connection-state functions (`changes()`, `total_changes()`, `last_insert_rowid()`) and direct references to its implicitly maintained `sqlite_sequence` table also fence.
  - MySQL/MariaDB index length prefixes (`b(1)`) are recognized structurally in key position as first-class AST nodes.
  - Non-transactional sequence advances (`PostgreSQL` `pg_catalog.nextval`/`setval`/`currval`, `DuckDB` `nextval`/`currval`) preserve `sequenceNonTxWrites` across `ROLLBACK` / `ROLLBACK TO SAVEPOINT` without globally fencing unrelated tables when the sequence exists in the catalog; unresolved sequence targets inside active transactions, unqualified/custom calls, dynamic targets, and `lastval` still fence conservatively.
  - A direct system catalog query can observe unrelated DDL or writes. Track prior mutations, transaction boundaries and scoped effects for qualified catalog namespaces (including `information_schema` where supported), SQLite schema tables and selected unqualified PostgreSQL and DuckDB catalog names. A catalog SELECT does not serialize future queries. Outside ordinary queries, fence possible deferred catalog reads (such as a view) rather than guessing the time of observation. A same-named lexical CTE is not a catalog read.
  - Catalog readers such as PostgreSQL `to_regclass` and DuckDB `pg_get_viewdef` can observe definitions absent from their arguments' read sets. Leave unmodeled lookups and PostgreSQL text-search calls that accept SQL (`ts_stat`, `ts_rewrite`) fenced rather than treating them as ordinary scalars or pure table generators.
  - Declarative built-in function modeling (`Occam.Parser.Builtins`) classifies built-ins per dialect (`FnPureDeterministic`, `FnVolatileReadOnly`, `FnSequence`, `FnTableGenerator`, `FnExternalIO`, `FnSessionEffect`), eliminating spurious `UnknownStatementBarrier` fences for modeled built-ins while conservatively fencing external I/O, session mutators, and user-defined routines.
  - **Semantic invariant & scoped barriers**: `Native` constructs emit exact catalog/relation/schema effects with zero global fence; modeled `ParseOnly` / metadata statements (`CREATE`/`DROP POLICY`, `DROP RULE`, `COMMENT ON` table/view/column/trigger/policy/rule/constraint/schema, table `VACUUM` without `INTO`, `REINDEX TABLE`, `EXCHANGE TABLES`, `DESCRIBE`/`SUMMARIZE`, `EXISTS`, `DO expr`) emit `ReadSchema`/relation ops and the narrowest sound barrier scope (`RelationScope` or `SchemaScope`), while `Unsupported` constructs reject at parse time and unmodeled `SET`/`RESET` retain `UnknownSessionEffectBarrier`.
  - Any script containing routine DDL or a parse error stays fenced.
- **Live multi-engine verification**: [SemanticAlignmentChecks.hs](../test/SemanticAlignmentChecks.hs) verifies dependency-slicing and semantic facts against in-process SQLite 3 and DuckDB 2.0.1 LTS, PostgreSQL 18 policy checks, live `mysqld` 8.4.11, live `mariadbd` 11.4.13, and live `clickhouse local` 26.8.7.19-lts inside `nix develop .#syntax`.

### PostgreSQL conformance baseline

PostgreSQL 18 is the verification baseline. Strict syntax checks use the
PostgreSQL 18 parser through `libpg_query`; dependency checks exercise
Occam's model, not execution on a PostgreSQL server. Passing them does not
establish PostgreSQL 19 conformance.

[PostgreSQL 19](https://www.postgresql.org/docs/19/release-19.html) adds
`REPACK`, no longer permits `standard_conforming_strings = off`, and makes
`JSON_ARRAY(SELECT ...)` return `[]` rather than SQL `NULL` when the
subquery returns no rows. Do not assume Occam models `REPACK` effects or
that a reduction preserving a result on one major version preserves it on
the other. To validate behavior on PostgreSQL 19, use an external check
against the target server.

### DuckDB native baseline

Both the default development shell and `nix develop .#syntax` use the pinned
DuckDB 2.0.1 LTS CLI and matching C API library. Run
`nix develop .#syntax --command make syntax-check` and check the native
preflight's `DuckDB: v2.0.1`, not just the CLI version. To build and check the
two binaries alone, run `nix build .#duckdb-test-engine`.

In 2.0.1, `* EXCEPT` can exclude a qualified column without removing a
same-named column from another input. The frontend distinguishes acceptance
from binding: `CREATE TEMP SCHEMA` is parsed but has no catalog effect, and
`CREATE OR REPLACE INDEX` still errors when the name is already in use. DuckDB's
result oracle uses the engine's actual regex and lambda semantics; writing JSON's
`->` operator is not the same as binding an old-style lambda.

---

## 3. Explicit Opaque & Parser Boundaries

Unknown global effects establish a persistent fence (see [Architecture](ARCHITECTURE.md#1-system-pipeline)); merely recording an unmodeled identifier is never substituted for modeling its semantics.

- **Global / opaque fences**: privileges/roles, routine DDL/`CALL`/procedural `DO` blocks, unsupported session/transaction settings and unmodeled `SET`/`RESET`, partial/default namespace changes, `COPY`/bulk/external-I/O forms (including `VACUUM INTO`), partitioned/multi-table `INSERT` forms, persistent `CREATE VIEW ... TO` routing, unproved table functions/computed row expansion, database/type-level metadata (`COMMENT ON DATABASE`/`TYPE`, `REINDEX DATABASE`/`SYSTEM`), and option-bearing `CREATE DATABASE`.
- **Scoped parse-only fences**: `CREATE POLICY`, `DROP POLICY`/`RULE`, relation/schema `COMMENT ON`, table `VACUUM`, `REINDEX TABLE`, `EXCHANGE TABLES`, `ALTER`, and `DROP` metadata statements emit `ReadSchema` and narrow `RelationScope`/`SchemaScope` barriers when targets resolve, isolating unrelated tables during backward slicing.
- Strict dialect grammar validation ensures constructs invalid for the active dialect emit `SyntaxErrorBarrier` on that statement unit without corrupting neighboring unit boundaries.


### Developer-only builtin metadata drift audit

The static registry remains authoritative for Occam's decisions. Engine catalogs
provide review evidence about function shape and optimizer stability, **not**
proof of purity, dependency completeness, or syntax support. Catalog names can
be absent because they are special SQL syntax, implemented as macros, or
build-dependent extensions. One name may have several different overloads.
The audit groups distinct kind/stability pairs under each name and reports
disagreements without changing any classification. It deliberately does not
automatically fail for such disagreements.

Build the existing test runner and obtain its binary:

```sh
cabal build test:occam-test
audit=$(cabal list-bin test:occam-test)
```

For DuckDB 2.0.1, use a clean in-memory instance of the matching binary with
extension autoload, installation, and external access disabled:

```sh
set -o pipefail
duckdb -init /dev/null -no-agent -noheader -list -separator "$(printf '\t')" :memory: <<'SQL' | "$audit" --builtin-metadata duckdb
SET autoload_known_extensions=false;
SET autoinstall_known_extensions=false;
SET enable_external_access=false;
SELECT 'duckdb', version();
SELECT DISTINCT function_name,
       CASE function_type WHEN 'aggregate' THEN 'ordinary-aggregate'
                          WHEN 'table_macro' THEN 'table-macro'
                          ELSE function_type END,
       CASE stability WHEN 'CONSISTENT' THEN 'immutable'
                      WHEN 'CONSISTENT_WITHIN_QUERY' THEN 'statement'
                      WHEN 'VOLATILE' THEN 'volatile'
                      ELSE 'unknown' END
FROM duckdb_functions() WHERE internal ORDER BY 1, 2, 3;
SQL
```

For PostgreSQL 18.0, the corresponding query below is for a developer's
explicitly selected, pristine **disposable** local PostgreSQL 18.0 fixture.
It can run with a preconfigured local fixture connection. The audit does not
start or connect to a database itself. Do not run against application databases.

```sql
SELECT 'postgresql', current_setting('server_version_num');
COPY (
    SELECT p.proname,
           CASE p.prokind
               WHEN 'a' THEN CASE a.aggkind
                   WHEN 'n' THEN 'ordinary-aggregate'
                   WHEN 'o' THEN 'ordered-aggregate'
                   WHEN 'h' THEN 'ordered-aggregate'
               END
               WHEN 'w' THEN 'window'
               WHEN 'p' THEN 'procedure'
               ELSE CASE WHEN p.proretset THEN 'table' ELSE 'scalar' END
           END,
           CASE p.provolatile WHEN 'i' THEN 'immutable'
                              WHEN 's' THEN 'statement'
                              WHEN 'v' THEN 'volatile' ELSE 'unknown' END
    FROM pg_catalog.pg_proc p
    JOIN pg_catalog.pg_namespace n ON n.oid = p.pronamespace
    LEFT JOIN pg_catalog.pg_aggregate a ON a.aggfnoid = p.oid
    WHERE n.nspname = 'pg_catalog'
    ORDER BY 1, 2, 3
) TO STDOUT;
```

Use unaligned, tuples-only, tab-separated client output (`psql -X -qAt -F
"$(printf '\t')" -v ON_ERROR_STOP=1`) and pipe that output to
`"$audit" --builtin-metadata postgresql`. The version header must be
`postgresql<TAB>180000` or `duckdb<TAB>v2.0.1` respectively; subsequent
rows contain name, kind, and stability separated by tabs. Supply the complete
successful catalog export, not a filtered sample. This locks the
comparison to the documented registry baseline. Update the pin deliberately
when updating that baseline. Names absent from the input are reported as
unlisted rather than declared invalid SQL.

The normalized stability labels simply convey PostgreSQL's
[`provolatile`](https://www.postgresql.org/docs/18/catalog-pg-proc.html)
and DuckDB's [`stability`](https://duckdb.org/docs/2.0/sql/meta/duckdb_table_functions)
flags. In particular, immutability/consistency is not evidence of no hidden
reads. PostgreSQL ordered-set/hypothetical aggregates differ from ordinary
aggregates in what modifier syntax they admit. Actual semantic changes still
require independent source review and regression tests.
