# Architecture and execution contract

Occam uses the dependency graph to **suggest** smaller scripts. The oracle
decides which candidates it accepts. Neither the graph nor a single accepted
candidate proves that the script is minimal.

<a id="1-system-pipeline"></a>

## Follow one input through Occam

| Question | Where to start |
| :--- | :--- |
| How did these bytes become statements, facts and edits? | [Parser facade](../src/Occam/Parser.hs) · [Frontend pipeline](../src/Occam/Frontend/Pipeline.hs) |
| Why might one statement depend on another? | [Dependency analysis](../src/Occam/Dependency.hs) · [Dialect effects](DIALECTS.md) |
| How are candidate deletions and rewrites chosen? | [Full reducer](../src/Occam/Reducer/Pipeline.hs) · [Exact reducer](../src/Occam/Reducer/Exact.hs) |
| What executes a candidate and validates the output? | [CLI runner](../app/Runner.hs) · [Evaluation](../src/Occam/Evaluation.hs) · [Oracle](../src/Occam/Oracle.hs) |

### From SQL bytes to a conservative graph

The pure-Haskell frontend lexes and splits the script before applying
statement grammar. A parser error inside one split unit carries its own
classification and UTF-8 byte span. MySQL-family client `DELIMITER`
directives guide splitting but are not counted as SQL statements.

A `DialectProfile` selects supported grammar explicitly; parsing does not
fall back to another dialect. A recognized opaque fragment is different
from a parser error: it has a known boundary, but its contents are not
fully modeled. The frontend can report both without treating either as
validated SQL. When requested, it also builds exact-span edit candidates
and column bundles. Edits operate on source bytes, not pretty-printed ASTs.
See the [grammar and span contract](FRONTEND_GRAMMAR.md) for scope and
coverage.

Dependency analysis walks recognized catalog operations and reads in source
order. It tracks object generations, scoped names and transaction/savepoint
state. Missing knowledge can produce a named barrier instead of an assumed
precise dependency. A global barrier conservatively links earlier state and
propagates as a fence to later statements without a dense all-prior edge set.

The read-only `--explain-slice` and `--dump-deps` commands stop at this
static graph. Their IDs refer to the current input, and their edges point
from dependent to prerequisite. They do not run a predicate, use a native
result trace, or reconstruct the reducer's actual search. For a chosen
path, an optional replay records one observed typed dependency contribution
per requested edge at its emission site. This does not change the graph;
uninstrumented edges remain unattributed. Ordinary graph construction does
not collect these witnesses. Barrier labels still describe statements, not
individual edge causes.

### From proposals to a validated output

1. **Establish the baseline.** The external predicate must accept the original.
   The embedded result oracle records the original result contract. This is a
   real check, not a static graph property.
2. **Choose and test proposals.** The default `full` strategy can use slicing,
   deletion groups, closure-based search and graph-free search. Each proposal
   that needs an oracle verdict is checked under the same baseline contract.
   Caches and sound rejection certificates can avoid replay; a static
   missing-definition guess cannot. Removing a definition can expose another
   object of the same name.
3. **Refine accepted bytes.** The default statement audit retries singleton
   deletions after an accepted shrink. With syntax edits enabled, the audit and
   exact-span syntax edits interleave until no further shrink is found.
   Successful changes can restart analysis and expose new candidates. A
   completed audit establishes statement-deletion 1-minimality: no one
   remaining statement can be deleted directly under the tested predicate.
4. **Validate without search caches.** Evaluation reserves up to two fresh
   checks for the final accepted bytes when budget permits. The CLI reports
   whether those checks passed. An interrupted run can preserve an accepted
   checkpoint without completing the audit or fresh validation.

For slicing, a native result trace can select the last result-producing
statement when engine and frontend statement counts align, instead of
using the last script statement. Deterministic evidence can identify an
earlier matching prefix; otherwise prefix bisection is a proposal strategy.
The proposal graph may also be relaxed, so it is not identical to the
read-only graph.

With a global fence and closure/unrestricted search enabled, `full` can try
graph-free deletions first. If closure on an edgeless graph did not shrink
the script, a duplicate unrestricted pass is skipped. `--unrestricted`
(balanced tier, the default) also enables relaxed slicing: when the
conservative slice cannot shrink under a global fence, the proposal graph
drops global barriers and the oracle arbitrates. The singleton audit is
independent of `--unrestricted` and runs in `full` either way; use
`--strategy audit-only` for a standalone audit. `--strategy ddmin-only`
defaults to `ranked`; `full` defaults to balanced deletion complements
(`bisect`). Checked-in profiles mirror the tiers: `balanced` (the defaults)
and `stable` (unrestricted fallback and relaxed slicing disabled).

`--scope` controls the edits allowed, not how the search is scheduled.
The default `statements` only deletes statements. The `ddmin-only` and
`audit-only` strategies require this scope. With `full` and `exact`,
`syntax` also enables edits within statements. These visit clauses, lists,
constraints, types, expressions and literals in that order. Committed
edits shrink the input, and affected statements and dependents can be
prioritized before a global fixed-point check. `syntax+columns` additionally
enables per-column candidates and joint bundles. Both require unambiguous
table scopes. The reducer can skip an unsafe bundle
without applying a partial edit.

## Exact search and its claims

`--strategy exact` without intra-statement rewrites searches subsets of
fixed original statement extents. The cost is the rendered byte count:
the original preamble plus the retained extents in source order. This is
not the domain of arbitrary SQL rewrites. The worst case has exponentially
many subsets; use budgets for large inputs.

The [implementation](../src/Occam/Reducer/Exact.hs) orders a complete
frontier by lower cost. It can group byte-identical extents without changing
the rendered search domain, and use signed certificates backed by native
evidence to exclude a failing prefix or prerequisite combination.
Supported native fragments can partition by last result-producing
statement; general exact search handles the remaining cases. The
[Lean frontier model](../proofs/Proofs/ExactSearch.lean) describes the
coverage and lower-bound assumptions: deterministic verdicts and sound
rejection certificates.

On a completed search with fresh validation, `--stats` can report
`original-statement-deletion-optimal`. On interruption,
`evaluation_metrics.evaluation_statement_deletion_bounds` reports
`lower_bytes` and `upper_bytes` once a bound is known. The interval covers
the minimum in that deletion domain, not all possible rewrites.

With either syntax scope, exact search instead includes reachable, shrinking
frontend rewrites and can step through rejected intermediate snapshots.
`--ast-batching` extends that domain with compatible simultaneous edits of
one category, and `--scope syntax+columns` adds enabled column bundles.
After completion with validation, the claim is
`reachable-rewrite-optimal`, not equivalence to arbitrary minimum-size SQL.

## Ordered scheduling and caching

See [Pool](../src/Occam/Pool.hs) and [Cache](../src/Occam/Cache.hs).

- Every search phase uses ordered retirement under the `--jobs N` concurrency cap, which defaults to one. The audit and syntax sweeps build candidate SQL as slots become available.
- The scheduler reserves cache entries and execution permits in candidate order before forking. Each window uses the fixed `--jobs` width.
- Retirement commits the earliest acceptance, surfaces the earliest inconclusive result or budget denial, then cancels and reaps losers. Completed-but-unselected physical work remains billed; killed tasks are counted as cancelled.
- When a launched candidate has already published a decisive result, the scheduler leaves later slots empty while it retires the earlier candidates in order.
- Progress, curve, and checkpoint updates occur only at ordered retirement, and every window drains fully before reparse, phase transition, or serial final validation.
- With caching enabled (default), duplicate candidate bytes single-flight onto one in-flight execution (`cache_joins`). Timeouts, errors, and cancellations are never cached and never converted into rejections.
- Native SQLite and DuckDB result oracles can also share a key for ordinary whitespace variations of explicitly aliased literal SELECTs. The Haskell lexer preserves the original token bytes, and the oracle receives the original candidate.

---

## Oracle and process contract

### External predicate (`--oracle` / `--reset`)

- Candidate SQL is sent on `stdin`. **Exit `0` accepts**; **every nonzero exit** (including `125` and signal exits) **rejects**.
- `stdout` and `stderr` are opaque and never influence the verdict.
- Timeouts, process-start/I/O failures, and `--reset` failures are distinct control outcomes, never inferred from output text or reserved predicate exit codes. Occam does not interpret crashes or treat failures as interesting automatically.

### Work directories and process groups

See [Oracle.Process](../src/Occam/Oracle/Process.hs) for subprocess lifecycle.

- Each execution receives a fresh temporary directory exported as `OCCAM_WORKDIR`, `TMP`, `TMPDIR`, and `TEMP` (shared by `--reset` and `--oracle`). The caller's original working directory is exported as `OCCAM_ORIGINAL_CWD`.
- Set the parent process's `TMPDIR` to a writable tmpfs directory to place these fresh per-candidate directories on tmpfs.
- **Database isolation is the caller's responsibility**: `OCCAM_WORKDIR` provides filesystem hygiene only and never isolates a shared database under `--jobs > 1`. With `--jobs N`, both `--oracle` and `--reset` must safely support `N` concurrent independent runs with independent database state.
- Each in-flight worker holds a scheduler slot from reset spawn through oracle exit and process-group reaping. On timeout or cancellation, the owned POSIX process group is killed before pipe helpers are joined so blocked writers cannot stall cleanup.
- If an owned process leader cannot be reaped after `SIGKILL` (e.g., kernel `D`-state), Occam fails loudly and refuses further oracle executions. Descendants calling `setsid` escape process groups, and full Windows process-tree cleanup is outside the verified contract; process groups provide job control, not a security sandbox.

### Budgets and final validation

- The initial input must pass before reduction begins.
- Shared `--budget` (wall time) and `--max-oracle-executions` (uncached executions) budgets include initial preflight and final checks.
- After preflight, Occam gives reduction the first available attempt, reserves room for up to two final validation checks when the budget allows, and uses remaining budget for uncached final checks.
- If preflight exhausts the execution cap, Occam reports `execution-budget`, performs no reduction/final calls, and preserves the accepted checkpoint.
- On budget exhaustion at any stage, Occam preserves the last accepted SQL checkpoint and exits nonzero (`124`).

### Embedded result oracle (`--result-oracle`)

- Available with `--dialect sqlite` or `--dialect duckdb`; replaces both `--oracle` and `--reset`.
- Evaluates the complete candidate in isolated in-memory state with external data access restricted. It preserves the **last result set** produced by the original script, including ordered rows, column names, and value types. Reduction may reuse an exact deterministic prefix under the same result contract. Each final validation starts with a fresh database and executes the entire SQL without replay.
- Trailing statements after the last result set must still execute without error. Zero-row results still compare column names; scripts without any result set cannot seed a contract. Use deterministic queries and `ORDER BY` keys that distinguish different output rows; otherwise tied rows can still follow the engine's input order.
- SQLite starts with foreign keys disabled (matching the reducer's session model). Scripts can enable them via `PRAGMA foreign_keys = ON`. A probe shares one deadline across execution and checkpoint work. Cancellation interrupts the worker and waits for native calls and statement cleanup before releasing the connection.
- SQLite contracts store valid UTF-8 TEXT as JSON strings. Malformed TEXT uses a `text_bytes` array of the bytes returned by SQLite so it remains distinct from both a replacement character and a `blob` with the same bytes.
- DuckDB loads its native shared library dynamically (`OCCAM_DUCKDB_LIB` if not on the standard library path). Decimal results compare exact values, precision, and scale. DuckDB reports unsupported types in the compared result set. Earlier ignored result sets may contain other types.

---

## JSON accounting with stats

When `--stats FILE` is passed, Occam writes an atomic JSON report:

- **Phase-separated reset timings** (`evaluation_metrics`): `evaluation_preflight_reset_seconds`, `evaluation_reset_seconds`, and `evaluation_validation_reset_seconds` are tracked distinctly (summed once, never double-counted); `evaluation_preflight_oracle_seconds` records initial predicate time; unavailable optional measurements serialize as `null`.
- **Concurrency & caching**:
  - `evaluation_budget.evaluation_jobs` records the configured concurrency (no top-level echo).
  - `evaluation_oracle_attempts` counts every physical start including speculative runs.
  - `evaluation_database_observations` counts spawned oracle processes or started in-process DB observations.
  - `evaluation_cancelled_observations` (echoed top-level as `cancelled_observations`) counts speculatively started tasks killed/dropped without producing an observation (never timeouts or errors).
  - `evaluation_cache_joins` (echoed top-level as `cache_joins`) counts duplicate candidates coalesced onto an in-flight execution.
- **Per-family cost attribution**: `snapshot_families` serializes as an array of `{tag, counters}` records where `tag` carries a structured `kind` discriminator (`unknown`, `statement`, `syntax`, or `bundle`). Retired decisions, physical starts/completions, finished-but-unselected losers, cancelled/failed wall time, candidate byte-assembly cost, and skipped-candidate causes are accounted separately; when no metrics store is attached, no measurement clocks run.

---

## Changing the frontend or dependency model

Start with one minimal SQL script and one nearby control. Choose the
observable contract that changes:

| Change | Find the rule | Add the smallest regression |
| :--- | :--- | :--- |
| A spelling, precedence rule, or dialect guard | [Dialect profiles](../src/Occam/Frontend/Parser/Dialect) and [statement parsers](../src/Occam/Frontend/Parser) | [Parser checks](../test/ParserChecks/AstAndScriptChecks.hs): AST shape, or classified error and byte span. Include a neighboring legal form. |
| A missed read, write, or conservative boundary | [Frontend semantics](../src/Occam/Frontend/Semantics) and [graph analyzer](../src/Occam/Dependency.hs) | [Frontend semantics checks](../test/FrontendSemanticsChecks.hs) for facts; [facade checks](../test/FrontendFacadeChecks.hs) or [semantic alignment checks](../test/SemanticAlignmentChecks.hs) for the required slice. |
| An unsafe edit | [Edit generation](../src/Occam/Frontend/Edits) and [column analysis](../src/Occam/Frontend/Columns) | [Edit checks](../test/FrontendEditsChecks.hs): assert the source extent and reparse the changed bytes, or assert an unsafe candidate is absent. |

```bash
cabal test occam-test --test-options='-p "/Engine-free frontend/"' --test-show-details=direct
# Or use: make parser-check
```

For one regression, replace the Tasty pattern with its test name.
`occam case.sql -d sqlite --dump-facts` (select your dialect) is a
developer diagnostic for statement spans, parse errors, opaque regions and
facts; it is not a native parser check or a stable API. When a graph edge
matters, assert that the graph keeps the needed statement, replay the
original and its static slice on the engine, and remove the suspected
prerequisite in a control. A successful reducer run alone is not evidence
for a static dependency: the oracle may have rejected a bad proposal.

Run `make census-check` when changing barriers or dependency analysis.
Use `make test` for the general suite. For strict conformance, run
`nix develop .#syntax --command make syntax-check` or configure the
required oracles from the [grammar verification section](FRONTEND_GRAMMAR.md#verification).
That entry point fails missing or unusable oracles and unexecuted required
coverage. It uses `libpg_query` for PostgreSQL syntax and modeled PostgreSQL
semantics, not a live PostgreSQL server. The test environment's checked-in
versions are not the grammar target; dialect policy targets each engine's
latest stable release without per-version switches. Report the actual
engine version you tested rather than inferring it from a fixture.

Use `make check` for the broader gate (format, build, analysis, tests,
census and proofs). For local incremental Haskell iteration if needed,
put `package occam` and an indented `optimization: 0` in the ignored
`cabal.project.local`; [cabal.project](../cabal.project) supplies shared
build settings.

<a id="5-verification-boundaries"></a>

## What verification does and does not cover

- **Formal proofs (`proofs/`)**: Lean 4 theorems verify DAG acyclicity, backward-slice soundness, reduction monotonicity/termination, and 1-minimality on the abstract model (see [proofs/README.md](../proofs/README.md)).
- **Bounded property tests (`test/`)**: verify slicing and closure against independent `Data.Graph` reachability across all nodes and root subsets on graphs up to 8 statements, and compare two-table SQLite generation/latest-write snapshots across drop/recreate, rollback, savepoint rollback/release, and outer release. These exclude transaction-control barrier IDs and do not prove nested-savepoint, column/index/view, or general SQL semantics.
- **Live engine proofs**: real SQLite and DuckDB CLI reductions passed double final validation; these do not constitute execution proofs for the remaining dialects.
