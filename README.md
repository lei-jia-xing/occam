<p align="center">
  <img src="docs/assets/occam-logo.png" width="180" alt="Occam logo" />
</p>

<h1 align="center">Occam</h1>

<p align="center">
  <em>Entia non sunt multiplicanda praeter necessitatem.</em><br/>
  Pure-Haskell, dependency-aware test-case reducer for multi-statement SQL.
</p>

Occam reduces multi-statement SQL test cases while keeping a behavior you
specify. It analyzes **PostgreSQL, MySQL, MariaDB, SQLite, DuckDB, and
ClickHouse**. You can preserve query results with embedded SQLite or DuckDB,
or run your own predicate for any supported dialect.
See [dialect coverage and limits](docs/DIALECTS.md).

## Quick start

**Keep the last result set** (SQLite or DuckDB):

```bash
printf 'CREATE TABLE t(x);\nINSERT INTO t VALUES (7);\nSELECT 99;\nSELECT x FROM t;\n' |
  occam - -d sqlite --result-oracle
```

The built-in oracle runs the whole script against an in-memory database.
It compares the last result set's column names, ordered rows, and value
types. Later statements must also run successfully. Use a deterministic
`ORDER BY` when result order matters.
SQLite starts with foreign keys off unless the script enables them with
`PRAGMA foreign_keys = ON`.

By default, reduction deletes statements. The `--scope syntax` and
`--scope syntax+columns` options also allow rewriting statements, including
the final SELECT. Equal results for this script do not imply equivalent
queries on other data. To keep an application query fixed and shrink only
its setup data, use the [fixture-reduction example](harness/README.md#reduce-a-fixture-without-changing-the-application-query).

**Keep a crash or another behavior** (your own predicate):

```bash
occam case.sql -d postgresql --oracle './interesting.sh' \
  --timeout 30 --budget 300 --max-oracle-executions 1000 --out reduced.sql
```

Your command receives candidate SQL on stdin. Exit zero means “keep this
candidate.” A nonzero command exit rejects it. Occam rejects empty or
whitespace-only `--oracle` and `--reset` commands with exit code 2, including
commands supplied through `--config`. If the initial check fails,
Occam reports the exit status and a bounded stderr excerpt (up to 4096 bytes).
Add `--reset './reset-db.sh'`
if each attempt needs fresh database state. Occam does not detect a crash
or isolate your database for you. See the
[execution contract](docs/ARCHITECTURE.md#oracle-and-process-contract)
before using multiple jobs, or the [crash harness](harness/README.md) for
ready-made predicates and resets.

Both modes need a writable temporary directory (`TMPDIR` on Unix), even
when using an in-memory database and stdin/stdout. Occam uses temporary
working directories, not persistent reduction state.

Both modes take a file or `-` for stdin. Reduced SQL goes to stdout unless
you set `--out PATH`. With `--in-place`, Occam replaces the input only when
the validated SQL has changed. It saves the previous input in `.bak` and
preserves the original permissions on both files. A run that makes no
changes leaves any existing backup alone. When requested, Occam writes
`--stats` before replacing SQL, so a statistics write failure leaves the
input, backup and SQL destination untouched.
If the budget runs out before fresh validation succeeds, the input and backup
are left unchanged. Use `--out PATH` to retain a provisional checkpoint.
On exit 124, check stderr for the output destination and validation status. A validated checkpoint still means the
search stopped early. The final oracle attempt count includes the initial
check and fresh validation, matching `oracle_attempts` in `--stats`.
`--no-cache` disables saved candidate verdicts, including DDMin's feedback.
This reduces memory use but allows duplicate candidates to run again, so a
fixed oracle-attempt budget can run out earlier.

## Inspect dependencies without running SQL

```bash
occam case.sql -d sqlite --explain-slice 7:5
occam case.sql -d sqlite --dump-deps reduced -o deps.dot
dot -Tsvg deps.dot -o deps.svg
```

`--explain-slice 7:5` shows one shortest dependency path from statement 7 to
statement 5, if there is one. `--dump-deps` emits the whole graph, including
isolated statements; add `--root 7` to show only that root's backward slice.
Use `reduced` for the transitive reduction of the dependency graph
(reachability preserved, implied edges omitted) so Graphviz drawings stay
readable; use `--dump-deps full` for every graph edge. Graphviz is an
optional external renderer. Statement IDs are one-based in the supplied
script. Both commands accept stdin and write to stdout by default.
Use `-o PATH` to save either report to a file.

Arrows run from dependent to prerequisite. `--explain-slice` can show several
observed contributions per path edge, e.g. a relation read or write, name
binding, or transaction history. These are partial and collected only for
the requested path; some edges remain unattributed. A barrier label is a separate observation at a
statement, not by itself the cause of an edge. Neither command runs an
oracle or describes an actual reduction attempt: an absent edge or path does
not mean deletion will pass.

## Review migration risks without a database

```bash
occam migration.sql -d postgresql --lint text
occam migration.sql -d mysql --lint json -o lint.json
occam migration.sql -d postgresql --lint sarif -o lint.sarif
occam migrations/ -d postgresql --lint sarif --only 003_drop.sql
occam migrations/ -d postgresql --slice backward --object public.orders
```

Lint reports parser errors, modeled implicit DDL commits in MySQL and
MariaDB, ignored SQLite foreign-key PRAGMA assignments inside a transaction,
invalid unconditional SQLite table declarations, and potentially destructive
DDL. Directory arguments expand all top-level `*.sql` files in natural order
so catalog and transaction state carry across migrations. Use a directory only
when this is your intended replay sequence (for example, a directory of forward
migrations). Occam does not infer migration framework conventions or skip
rollback scripts. For a directory containing `*.up.sql` and `*.down.sql`
pairs, pass the forward files in the migration tool's order instead:

```bash
occam migrations/001_init.up.sql migrations/002_add_index.up.sql -d postgresql --lint text
```

If the framework stores rollback SQL in the same file or adds transaction
boundaries, pass the actual execution sequence instead of the raw migration
files.

Canonical duplicate paths replay once under the first supplied path; explicitly
supplied aliases also select that migration.
`--only FILE` scopes reported findings while still replaying the full sequence.
When the counts differ, the text summary shows both (for example,
`1 reported / 3 replayed`). JSON and SARIF keep the selected count in
`statements` and the total in `replayed_statements`. Lint reports dependents visible
from the supplied script; it does not inspect a live catalog, execute SQL,
or certify that a migration is safe. Parse errors and semantic coverage gaps in
unselected replay files are reported separately as incomplete context
(`context_parse_errors` and `context_unmodeled_details` in the JSON report and
SARIF run properties); they do not count as selected findings or affect exit status. Selected parse errors produce a nonzero exit status after writing the report; warnings alone do not fail the command
unless you opt in with `--warnings-as-errors` (e.g. for migration CI).
The switch leaves diagnostics and their severities unchanged and only checks
the emitted report, including any `--only` filtering.
The JSON `unmodeled_statements` array lists one-based IDs of statements
whose effects lint cannot assess (for example, opaque procedural blocks).
Text output gives each statement's source location and explains why its coverage
is incomplete. JSON and SARIF include `unmodeled_details` with source locations, stable reason codes
and their descriptions. These explain existing conservative boundaries, not
new lint findings; they do not change the exit status.

JSON findings include `related_locations` for modeled related statements,
including earlier replay context outside `--only`. SARIF exposes these as
`relatedLocations` so editors and CI can navigate to the original source.

Modeled object-name fields in JSON lint and impact reports (and lint SARIF)
retain canonical spelling with necessary identifier quotes. Single-line lint
diagnostics replace literal control characters, so use the structured fields
for exact names. An unqualified name can match several schemas when used with
`--object`; column references are not object selectors.

For offline migration impact review, select the changed migrations while
keeping the complete ordered scripts as context:

```bash
occam migrations/ -d postgresql --impact text --only 003_drop.sql
occam migrations/ -d postgresql --impact json --only 003_drop.sql -o impact.json
```

The impact report distinguishes modeled schema-change attempts and visible
references before each attempt, modeled later references to removed or renamed
objects, and possible later dependencies with one graph witness and its
observed contributions where available. The JSON `observed_reasons` array
can contain multiple reasons for one edge; an empty array means no reason was
captured. The deterministic witness prefers the most recent reachable direct
predecessor; the observed contributions are partial, not a proof of runtime
necessity or an inventory of all possible causes. Transaction
context and conservative boundaries describe the entire replay, including
unselected files. A reported change need not have succeeded or been committed;
this is not a final schema diff, an exhaustive impact inventory, or a safety
certification. SQL is never executed. Recoverable statement parse errors
anywhere in the supplied replay produce exit 1 after the report; fatal input
errors (such as invalid UTF-8) fail before a report is produced. Possible
dependencies alone do not fail the command.

To inspect why a location is retained by the actual selected static slice, use

```bash
occam migrations/ -d postgresql --slice backward --object public.orders --explain-at 001_init.sql:12
```

This writes a text explanation instead of SQL, using exactly the same roots
and relaxed dependency graph as the slice. It shows membership and one
dependency path for each statement covering the requested line, with partial
observed contributions from the same relaxed graph policy. These are captured
only for the requested paths; it does not run an oracle or establish runtime necessity; `--explain-slice ROOT:STATEMENT`
continues to inspect the separate conservative single-file graph.

A static slice retains the original SQL for selected statements and their
graph dependencies (`backward`) or dependents (`forward`). With multiple
input files, the output adds `-- source:` headers and statement boundaries
where needed. Select a read-only statement by its one-based line with
`--line LINE` for a single file or `--line FILE:LINE` for multiple files
(for example, `--line 002_views.sql:1`); `--object NAME` selects statements
that operate on the named object, not its readers. Use the dialect's SQL
identifier quoting and pass the name as one shell argument, for example
`--object '[Team.Events]'` for a single SQLite name containing a dot.
A bare selector such as `--object orders` matches across schemas. A qualified
selector such as `--object public.orders` also matches unqualified operations
that resolve to that table during replay. Occam models PostgreSQL's default
`public` schema, SQLite and DuckDB's `main` schema, and supported changes
to the active namespace.
Neither operation runs an oracle.

## Choose search, limits, and output

| If you want to… | Use |
| :--- | :--- |
| Reduce statements with graph-guided proposals and a final deletion audit | `--strategy full` (default, balanced tier) |
| No barrier-ignoring bulk proposals (graph-free fallback + relaxed slicing off) | `--no-unrestricted`, or `--config config/generated/profiles/stable.json` |
| Use only statement search or only its singleton audit | `--strategy ddmin-only` or `--strategy audit-only` |
| Look for a global byte minimum in a defined search domain | `--strategy exact`; see [what exact proves](docs/ARCHITECTURE.md#exact-search-and-its-claims) |
| Choose what can change | `--scope statements` (default) deletes statements; `--scope syntax` also simplifies them; `--scope syntax+columns` also removes linked columns and values |
| Anonymize identifiers & literals for bug reports | `--anonymize` tries oracle-verified renaming after reduction. Comments stay intact and values may remain. Review the output before sharing. |
| Change the statement search order | `--statement-order ranked` also tries subset candidates; `full` defaults to `bisect` |
| Bound work and record what happened | `--timeout` per check (default 10 s), `--budget` total wall time, `--max-oracle-executions` physical calls, `--stats FILE` JSON |
| Use a checked-in configuration | `--config FILE` (JSON; e.g. `config/generated/profiles/`); CLI overrides it; use `"scope": "syntax+columns"` for syntax and column reduction |

Overriding a profile with `--strategy ddmin-only` or `--strategy audit-only`
uses statement-only scope. An explicit incompatible `--scope` is rejected.

Check `occam --help` for a one-screen guide, `--help-all` for all flags, `--list-dialects` for script dialects,
`--list-strategies` for search options, or
`--print-defaults` for the effective defaults before overrides.
The reducer exits `0` on a validated completion, `1` on an initial predicate
failure or runtime error, `2` for option validation errors, and `124` on
time/execution budget exhaustion (keeps the last accepted checkpoint).

## Install

### Linux x86-64 binary

The prebuilt binary requires glibc and GMP, but no Haskell toolchain.
Download the Linux x86-64 archive and its matching `.sha256` file from
[GitHub Releases](https://github.com/lei-jia-xing/occam/releases). In a fresh
directory containing only those two files, verify the download before installing:

```bash
sha256sum --check *.tar.gz.sha256 &&
  tar -xzf *.tar.gz &&
  install -Dm755 occam "$HOME/.local/bin/occam"
```

Run `~/.local/bin/occam --version` to check the install. Add `~/.local/bin`
to your `PATH` to run it as `occam`. Generate shell completions with
`occam --completion=bash` (or `zsh` or `fish`).

### Nix

```bash
nix run github:lei-jia-xing/occam -- --help
nix profile install github:lei-jia-xing/occam
```

The flake includes shell completions and configures both SQLite and DuckDB
shared libraries for the native result oracles. For NixOS or Home Manager, use
`overlays.default` with `pkgs.occam`, or
`packages.<system>.default` for the wrapped binary.

### Arch Linux

Install [`occam-bin`](https://aur.archlinux.org/packages/occam-bin) with an
AUR helper such as `yay -S occam-bin`, or build the package with `makepkg`:

```bash
git clone https://aur.archlinux.org/occam-bin.git
cd occam-bin
makepkg -si
```

The package installs the release binary and shell completions. Install Arch's
`sqlite` or `duckdb` package if you need that engine's result oracle.

### Build from source with Cabal or Stack

Occam uses GHC2024. Use GHC **9.12.1 or newer** (`base >= 4.21`) and
`cabal-install` **3.12.1.0 or newer** for the Cabal commands, or use the Stack
resolver checked into the repository. Run from the cloned checkout:

```bash
cabal update
cabal install exe:occam
# Or use the pinned resolver:
stack install
```

The Stack resolver is in [stack.yaml](stack.yaml). From the checkout,
`make install-completions` builds Occam and installs its shell completions.

### Native result oracles

With the standalone binary or a source install, `--result-oracle` needs the
matching SQLite or DuckDB shared library. On Linux, SQLite discovery also
checks `../lib/libsqlite3.so` relative to the directory of `sqlite3` on
`PATH`. If Occam cannot find your library, point `OCCAM_SQLITE_LIB` or
`OCCAM_DUCKDB_LIB` at the library file. Static commands such as `--lint` and
`--slice` need neither library.

## Develop and verify

Start with `nix develop` or use your local toolchain. `make hooks` installs
the repository pre-commit hook. The frontend is pure Haskell; the result
oracle component uses native SQLite/DuckDB APIs.

```bash
make build
make parser-check  # Engine-free frontend and parser checks
make test          # General suite, including SQLite/DuckDB product tests
```

For a parser or dependency change, follow the
[focused verification route](docs/ARCHITECTURE.md#changing-the-frontend-or-dependency-model).
It separates engine-free checks from the strict conformance suite and the
full project gate.

| Look here for… | Document |
| :--- | :--- |
| Code paths, runtime contracts, metrics, and focused checks | [Architecture](docs/ARCHITECTURE.md) |
| Dialect boundaries and fixture conventions | [Dialect coverage](docs/DIALECTS.md) · [Frontend grammar](docs/FRONTEND_GRAMMAR.md) |
| Performance, real fuzz cases, and crash replay | [Benchmarks](benchmarks/README.md) · [Crash corpus](benchmarks/real_fuzz_corpus/README.md) · [Harness](harness/README.md) |
| What has been formally proved | [Lean proofs](proofs/README.md) |

### Inspect a reduction trace

Run `make example` to build the visualizer and open a live SQLite demo (saves
`dist-newstyle-tui/demo.jsonl` and `dist-newstyle-tui/demo.min.sql`). The
visualizer lives in its own Cabal project and uses `occam` on `PATH` unless
`OCCAM_BIN` is set:

```bash
cabal build --project-file=cabal.tui.project all
export OCCAM_BIN="$(cabal list-bin --project-file=cabal.tui.project exe:occam)"
cabal run --project-file=cabal.tui.project occam-tui -- run --save-trace run.jsonl -- \
  input.sql --dialect sqlite --result-oracle --scope syntax --jobs 4
cabal run --project-file=cabal.tui.project occam-tui -- replay run.jsonl
```

To record a trace offline, pass `--trace-out run.jsonl` to `occam`. Trace files
contain candidate SQL and add runtime overhead, so account for that in
time-limited comparisons.

In the visualizer, navigate the timeline with `j`/`k` (or `↓`/`↑`), switch focus
with `Enter`/`Tab`/`Esc`, toggle diff vs. full SQL with `v`, inspect statement
relationships for the selected step with `p`, view the run summary and shrink
sparkline with `s`, filter events with `f`, search
with `/`, and pause live following with `Space`. Press `?` for the full keymap
and `q` to quit (interrupting a live run).

## License

MIT License. See [LICENSE](LICENSE).
