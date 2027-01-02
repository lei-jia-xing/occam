# Architecture and Execution Contract

Occam uses static dependency analysis to propose smaller scripts, and delegates
acceptance to the oracle.

<a id="1-system-pipeline"></a>

## System pipeline

| Question | Starting points |
| :--- | :--- |
| How do SQL bytes become statements, facts, and edits? | [Parser facade](../src/Occam/Parser.hs) · [Frontend pipeline](../src/Occam/Frontend/Pipeline.hs) |
| How are statement dependencies inferred? | [Dependency analysis](../src/Occam/Dependency.hs) · [Dialect coverage](DIALECTS.md) |
| How are candidate deletions and rewrites scheduled? | [Full reducer](../src/Occam/Reducer/Pipeline.hs) · [Exact reducer](../src/Occam/Reducer/Exact.hs) |
| How are candidates evaluated and validated? | [CLI runner](../app/Runner.hs) · [Evaluation](../src/Occam/Evaluation.hs) · [Oracle](../src/Occam/Oracle.hs) |

### Frontend and dependency graph

The pure-Haskell frontend lexes and splits the script before parsing individual
statements. Parse errors are isolated to their split unit with a classification
and UTF-8 byte span. MySQL-family client `DELIMITER` directives guide splitting
and are not emitted as SQL statements.

A `DialectProfile` selects the dialect's grammar explicitly with no fallback to
other dialects. Recognized opaque fragments have known boundaries without full
AST modeling, distinct from parse errors. When intra-statement reduction is
enabled, the frontend builds exact-span edit candidates and column bundles that
operate directly on UTF-8 source bytes. See the
[grammar and span contract](FRONTEND_GRAMMAR.md).

Dependency analysis walks recognized catalog operations and reads in source
order, tracking object generations, scoped names, and transaction/savepoint
state. Unmodeled effects produce a named barrier rather than guessing precise
edges; a global barrier links earlier state and acts as a fence for later
statements without materializing a dense all-pairs edge set.

The offline `--explain-slice` and `--dump-deps` commands stop at this static
graph (one-based statement IDs, edges from dependent to prerequisite). For a
requested path, `--explain-slice` replays edge attribution to list observed
contributions per edge; barrier labels mark statements with conservative fences.

### Reduction and validation

1. **Preflight.** The original input must pass the external predicate, or seed
   the embedded result oracle's baseline contract.
2. **Proposal search.** The default `full` strategy combines slicing, deletion
   groups, closure-based search, and graph-free search. Every candidate needing
   a verdict runs against the same baseline contract. Caches and sound rejection
   certificates skip redundant probes; static missing-definition heuristics are
   never used to reject candidates, because removing one definition can expose
   another object of the same name.
3. **Audit and syntax refinement.** The statement audit retries singleton
   deletions after each accepted shrink. With syntax edits enabled, the audit
   and exact-span edits interleave until convergence, reparsing after accepted
   changes to expose new candidates. A completed audit establishes
   statement-deletion 1-minimality under the tested predicate.
4. **Fresh validation.** When budget permits, Occam reserves up to two uncached
   checks for the final accepted SQL and reports their outcome. An interrupted
   run can keep an accepted checkpoint without completing the audit or final
   validation.

For slicing, a native result trace anchors on the last result-producing
statement when engine and frontend statement counts align, rather than the last
statement in the script. Deterministic evidence can jump to an earlier matching
prefix; otherwise prefix bisection proposes prefixes.

Under a global fence with unrestricted search enabled (`--unrestricted`, the
default balanced tier), `full` can attempt graph-free deletions first (skipping
a redundant pass if closure on an edgeless graph already made no progress) and
can fall back to relaxed slicing that drops global barriers and lets the oracle
arbitrate. The singleton audit runs in `full` regardless of `--unrestricted`;
use `--strategy audit-only` to run it standalone. `--strategy ddmin-only`
defaults to `ranked` order, while `full` defaults to balanced complements
(`bisect`). Checked-in profiles under `config/generated/profiles/` mirror the
`balanced` and `stable` (unrestricted/relaxed slicing off) tiers.

`--scope` selects allowed edits:

- `statements` (default): statement deletion only (required by `ddmin-only` and
  `audit-only`).
- `syntax`: adds intra-statement edits in `full` and `exact`, visiting clauses,
  lists, constraints, types, expressions, and literals in order. Accepted edits
  shrink the input and prioritize affected statements and dependents before a
  global fixed-point pass.
- `syntax+columns`: adds per-column edits and atomic column bundles across
  unambiguous table scopes; unsafe bundles are skipped atomically.

<a id="exact-search-and-its-claims"></a>

## Exact search

With `--scope statements`, `--strategy exact` searches subsets of the original
statement extents to minimize rendered byte length (preamble plus retained
extents in source order). Because subset search is exponential in the worst
case, pair it with budgets on large inputs.

The [exact solver](../src/Occam/Reducer/Exact.hs) expands a cost-ordered
frontier, merges byte-identical extents without changing the rendered domain,
and uses signed certificates backed by native evidence to prune failing prefixes
and prerequisites. Supported native fragments can partition by the last
result-producing statement. The
[Lean frontier model](../proofs/Proofs/ExactSearch.lean) formalizes the
completeness and lower-bound properties under deterministic verdicts and sound
certificates.

On validated completion, `--stats` reports `original-statement-deletion-optimal`.
On interruption, `evaluation_metrics.evaluation_statement_deletion_bounds`
reports `lower_bytes` and `upper_bytes` for the statement-deletion domain once a
lower bound is established.

With `--scope syntax` or `syntax+columns`, exact search extends the domain to
reachable shrinking frontend rewrites (allowing steps through rejected
intermediate snapshots), plus compatible batch edits under `--ast-batching` and
column bundles under `syntax+columns`. Validated completion reports
`reachable-rewrite-optimal`.

## Ordered scheduling and caching

See [Pool](../src/Occam/Pool.hs) and [Cache](../src/Occam/Cache.hs).

- Parallel sweeps retire candidates in deterministic order under `--jobs N`
  (default `1`). Exact search probes one candidate at a time regardless of
  `--jobs`. Audit and syntax sweeps materialize candidate SQL lazily as worker
  slots open.
- Cache entries and execution permits are reserved in candidate order before
  spawning, using a fixed `--jobs` window.
- Retirement commits the earliest accepted candidate, surfaces the earliest
  inconclusive error or budget denial, and cancels and reaps later speculative
  workers. Completed-but-unselected physical executions remain billed; killed
  workers are counted as cancelled.
- Once a launched candidate publishes a decisive result, later window slots stay
  idle while earlier candidates retire in order.
- Progress, curve, and checkpoint updates happen only at ordered retirement, and
  every window drains before reparsing, phase transitions, or serial final
  validation.
- With caching enabled (default), identical in-flight candidates coalesce via
  single-flight (`cache_joins`). Timeouts, errors, and cancellations are never
  cached.
- Native SQLite and DuckDB result oracles share cache keys across whitespace
  variations of explicitly aliased literal `SELECT`s while sending original
  bytes to the engine.

---

## Oracle and process contract

### External predicate (`--oracle` / `--reset`)

- Candidate SQL is piped to `stdin`. Exit `0` accepts; any nonzero exit
  (including `125` and signal exits) rejects.
- `stdout` and `stderr` are ignored.
- Timeouts, spawn/I/O failures, and `--reset` failures are handled as
  infrastructure outcomes rather than rejections.

### Work directories and process groups

See [Oracle.Process](../src/Occam/Oracle/Process.hs).

- Each execution gets a fresh temporary directory exported as `OCCAM_WORKDIR`,
  `TMP`, `TMPDIR`, and `TEMP` (shared across `--reset` and `--oracle`), and the
  caller's directory as `OCCAM_ORIGINAL_CWD`. Point the parent `TMPDIR` at tmpfs
  to keep per-candidate directories in RAM.
- **Database isolation:** `OCCAM_WORKDIR` isolates scratch files only. Under
  `--jobs N`, `--oracle` and `--reset` must support `N` concurrent independent
  runs with separate database state.
- Each worker holds its scheduler slot from `--reset` spawn through `--oracle`
  exit and process-group reaping. On timeout or cancellation, the POSIX process
  group is killed before joining pipe helpers so blocked writers cannot stall
  cleanup.
- If a process leader cannot be reaped after `SIGKILL` (for example, kernel
  `D`-state), Occam fails immediately and stops further executions. Descendants
  calling `setsid` escape process-group cleanup, and full Windows process-tree
  cleanup is outside the verified contract.

### Budgets and final validation

- `--budget` (wall time) and `--max-oracle-executions` (uncached runs) cover
  preflight, reduction, and final validation together.
- After preflight, Occam gives reduction the first available attempt, reserves
  up to two checks for uncached final validation when budget allows, and uses
  remaining budget for validation.
- If preflight exhausts `--max-oracle-executions`, Occam reports
  `execution-budget`, skips reduction and final checks, and preserves the
  accepted checkpoint.
- Budget exhaustion at any stage preserves the last accepted SQL checkpoint and
  exits `124`.

### Embedded result oracle (`--result-oracle`)

- Supported for `--dialect sqlite` and `--dialect duckdb`; replaces both
  `--oracle` and `--reset`.
- Runs each candidate in an isolated in-memory database with external data
  access disabled, preserving the last result set's ordered rows, column names,
  and value types, plus successful execution of trailing statements. Reduction
  may reuse a deterministic prefix under the same contract; each final
  validation executes the entire script from a fresh database.
- Zero-row results still compare column names; scripts that produce no result
  set cannot seed a contract. Use deterministic queries and tie-breaking
  `ORDER BY` keys when row order matters.
- SQLite starts with foreign keys disabled (enabling via
  `PRAGMA foreign_keys = ON` inside the script works as expected). Each probe
  shares one deadline across execution and checkpointing; cancellation
  interrupts the worker and waits for native cleanup before releasing the
  connection.
- SQLite contracts serialize valid UTF-8 `TEXT` as JSON strings and malformed
  `TEXT` as `text_bytes` arrays so invalid UTF-8 remains distinct from both
  replacement characters and `BLOB`s.
- DuckDB loads its shared library dynamically (`OCCAM_DUCKDB_LIB` overrides the
  standard search path). `DECIMAL` values compare exact value, precision, and
  scale. Unsupported types in the final compared result set are reported as
  errors; earlier ignored result sets may contain other types.

---

## JSON statistics (`--stats`)

`--stats FILE` writes an atomic JSON report containing:

- **Phase-separated timings** (`evaluation_metrics`):
  `evaluation_preflight_reset_seconds`, `evaluation_reset_seconds`,
  `evaluation_validation_reset_seconds`, and
  `evaluation_preflight_oracle_seconds` (unavailable optional measurements
  serialize as `null`).
- **Concurrency and caching:**
  - `evaluation_budget.evaluation_jobs`: configured concurrency.
  - `evaluation_oracle_attempts`: every physical execution start, including
    speculative runs.
  - `evaluation_database_observations`: spawned external oracles or started
    in-process DB observations.
  - `evaluation_cancelled_observations` (top-level `cancelled_observations`):
    speculative tasks cancelled before producing an observation.
  - `evaluation_cache_joins` (top-level `cache_joins`): duplicate candidates
    coalesced onto an in-flight execution.
- **Per-family attribution:** `snapshot_families` serializes as an array of
  `{tag, counters}` records where `tag.kind` is `unknown`, `statement`,
  `syntax`, or `bundle`. Retired decisions, physical starts/completions,
  unselected losers, cancelled/failed wall time, byte-assembly cost, and skip
  causes are tracked separately; clocks do not run when stats are disabled.

---

## Changing the frontend or dependency model

Start with one minimal SQL script and a nearby control case:

| Change | Implementation | Smallest regression |
| :--- | :--- | :--- |
| Grammar, precedence, or dialect guard | [Dialect profiles](../src/Occam/Frontend/Parser/Dialect) · [Statement parsers](../src/Occam/Frontend/Parser) | [Parser checks](../test/ParserChecks/AstAndScriptChecks.hs): AST shape or error kind/span, plus a neighboring valid form. |
| Read/write fact or conservative barrier | [Frontend semantics](../src/Occam/Frontend/Semantics) · [Dependency analyzer](../src/Occam/Dependency.hs) | [Frontend semantics checks](../test/FrontendSemanticsChecks.hs) for facts; [facade](../test/FrontendFacadeChecks.hs) or [semantic alignment checks](../test/SemanticAlignmentChecks.hs) for the slice. |
| Unsafe edit or column bundle | [Edit generation](../src/Occam/Frontend/Edits) · [Column analysis](../src/Occam/Frontend/Columns) | [Edit checks](../test/FrontendEditsChecks.hs): source span and reparse check, or absence of the unsafe candidate. |

```bash
cabal test occam-test --test-options='-p "/Engine-free frontend/"' --test-show-details=direct
# Equivalent: make parser-check
```

Replace the Tasty pattern to run a single test. Use
`occam case.sql -d <dialect> --dump-facts` to inspect statement spans, parse
errors, opaque regions, and extracted facts during debugging. When verifying a
dependency edge, assert that the static slice keeps the prerequisite and check
a control that omits it (a passing reduction run alone only shows the oracle
rejected a bad proposal).

- Run `make census-check` after barrier or dependency changes.
- Run `make test` for the general suite (including SQLite/DuckDB product tests).
- Run `nix develop .#syntax --command make syntax-check` for strict six-dialect
  conformance (see [grammar verification](FRONTEND_GRAMMAR.md#verification)).
  This uses `libpg_query` for PostgreSQL syntax and native engines for the
  other five dialects; missing or unusable oracles fail the run. Dialect rules
  target each engine's latest stable release rather than the pinned test-shell
  versions.
- Run `make check` for the full project gate (format, build, hlint, weeder,
  stan, Dhall, docs, tests, harness shellcheck, barrier census, and Lean proofs).
- For fast local Haskell iteration, put `package occam` with indented
  `optimization: 0` in the gitignored `cabal.project.local`.

<a id="5-verification-boundaries"></a>

## Verification scope

- **Lean 4 proofs (`proofs/`):** machine-checked theorems over the abstract
  model covering DAG acyclicity, backward-slice soundness, reduction
  monotonicity and termination, 1-minimality, ordered parallel windows, exact
  frontier search, and scoped-oracle bounds (see
  [proofs/README.md](../proofs/README.md)).
- **Property and alignment tests (`test/`):** exhaustive slicing/closure checks
  against `Data.Graph` on graphs up to 8 statements; two-table SQLite
  generation/snapshot model checks across drop/recreate and savepoints;
  differential syntax fuzzing and native semantic alignment across the six
  dialects.
- **Live end-to-end tests:** SQLite and DuckDB CLI reductions verified with
  double final validation, plus the harness test suite covering mocked and live
  multi-DBMS crash reproduction.
