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

The built-in oracle runs the whole script in memory. It compares column names,
ordered rows, and value types. Statements after the last result set must also
run successfully. Use a deterministic `ORDER BY` when result order matters.
SQLite starts with foreign keys off unless the script enables them with
`PRAGMA foreign_keys = ON`.

**Keep a crash or another behavior** (your own predicate):

```bash
occam case.sql -d postgresql --oracle './interesting.sh' \
  --timeout 30 --budget 300 --max-oracle-executions 1000 --out reduced.sql
```

Your command receives candidate SQL on stdin. Exit zero means “keep this
candidate”; a nonzero command exit rejects it. Add `--reset './reset-db.sh'`
if each attempt needs fresh database state. Occam does not detect a crash
or isolate your database for you. See the
[execution contract](docs/ARCHITECTURE.md#oracle-and-process-contract)
before using multiple jobs, or the [crash harness](harness/README.md) for
ready-made predicates and resets.

Both modes take a file or `-` for stdin. Reduced SQL goes to stdout unless
you set `--out PATH`. With `--in-place`, Occam replaces the input and keeps a
`.bak` copy; both files retain the original permissions. If the budget runs
out, replacement can write the last accepted checkpoint even when fresh
validation did not finish. On exit 124, check stderr for the checkpoint
destination and validation status. A validated checkpoint still means the
search stopped early. The final oracle attempt count includes the initial
check and fresh validation, matching `oracle_attempts` in `--stats`.
`--no-cache` disables saved candidate verdicts, including DDMin's feedback.
This reduces memory use but allows duplicate candidates to run again, so a
fixed oracle-attempt budget can run out earlier.

## Inspect dependencies without running SQL

```bash
occam case.sql -d sqlite --explain-slice 7:5
occam case.sql -d sqlite --dump-deps reduced > deps.dot
dot -Tsvg deps.dot -o deps.svg
```

`--explain-slice 7:5` shows one shortest dependency path from statement 7 to
statement 5, if there is one. `--dump-deps` emits the whole graph, including
isolated statements; add `--root 7` to show only that root's backward slice.
Use `reduced` for the transitive reduction of the dependency graph
(reachability preserved, implied edges omitted) so Graphviz drawings stay
readable; use `--dump-deps full` for every graph edge. Graphviz is an
optional external renderer. Statement IDs are one-based in the supplied
script; both commands accept stdin.

Arrows run from dependent to prerequisite. A barrier label is an observed
effect at a statement, not the cause assigned to an edge. Neither command
runs an oracle or describes an actual reduction attempt: an absent edge or
path does not mean deletion will pass.

## Review migration risks without a database

```bash
occam migration.sql -d postgresql --lint text
occam migration.sql -d mysql --lint json -o lint.json
occam migration.sql -d postgresql --slice backward --object public.orders
```

Lint reports parser errors, modeled implicit DDL commits in MySQL and
MariaDB, and potentially destructive DDL. It reports dependents visible
from the supplied script; it does not inspect a live catalog, execute SQL,
or certify that a migration is safe. Parse errors produce a nonzero exit
status after writing the report; warnings alone do not fail the command.
The JSON `unmodeled_statements` array lists one-based IDs of statements
whose effects lint cannot assess (for example, opaque procedural blocks).
Text output notes these separately from findings; they do not change the
exit status.

A static slice emits original SQL bytes for the selected statements and
their graph dependencies (`backward`) or dependents (`forward`). Use
`--line LINE` for a read-only statement; `--object NAME` selects statements
that operate on the named object, not its readers. Use the dialect's SQL
identifier quoting and pass the name as one shell argument, for example
`--object '[Team.Events]'` for a single SQLite name containing a dot.
Neither operation runs an oracle.

## Choose search, limits, and output

| If you want to… | Use |
| :--- | :--- |
| Reduce statements with graph-guided proposals and a final deletion audit | `--strategy full` (default, balanced tier) |
| No barrier-ignoring bulk proposals (graph-free fallback + relaxed slicing off) | `--no-unrestricted`, or `--config config/generated/profiles/stable.json` |
| Use only statement search or only its singleton audit | `--strategy ddmin-only` or `--strategy audit-only` |
| Look for a global byte minimum in a defined search domain | `--strategy exact`; see [what exact proves](docs/ARCHITECTURE.md#exact-search-and-its-claims) |
| Choose what can change | `--scope statements` (default) deletes statements; `--scope syntax` also simplifies them; `--scope syntax+columns` also removes linked columns and values |
| Change the statement search order | `--statement-order ranked` also tries subset candidates; `full` defaults to `bisect` |
| Bound work and record what happened | `--timeout` per check (default 10 s), `--budget` total wall time, `--max-oracle-executions` physical calls, `--stats FILE` JSON |
| Use a checked-in configuration | `--config FILE` (JSON; e.g. `config/generated/profiles/`); CLI overrides it |

Check `occam --help` for a one-screen guide, `--help-all` for all flags, `--list-dialects` for script dialects,
`--list-strategies` for search options, or
`--print-defaults` for the effective defaults before overrides.
The reducer exits `0` on a validated completion, `1` on an initial predicate
failure or runtime error, `2` for option validation errors, and `124` on
time/execution budget exhaustion (keeps the last accepted checkpoint).

### Migrating from v0.1.1

- Use `--scope syntax` instead of `--intra-statement`, or `--scope syntax+columns`
  instead of `--intra-statement --column-mode atomic`. Use `--scope statements`
  instead of `--no-intra-statement`. Levels are cumulative, not columns-only.
  Existing JSON configs still work: omit `--scope` to use their settings, or
  specify it to override both `intra_statement` and `column_mode`. See `--help`
  for the levels rather than `--list-column-modes`.
- Replace bare `--dump-deps` with `--dump-deps full` to retain every edge.
  If you used the reduced graph on development builds, choose `--dump-deps reduced`.
- Use `--budget` for `--time-limit` and `--max-oracle-executions` for `--max-evals`.
- Invalid arguments now exit 2 consistently, including parser errors. Runtime
  failures still exit 1. Use `--help-all` for the full option reference.

## Install

### Nix

```bash
nix run github:lei-jia-xing/occam -- --help
nix profile install github:lei-jia-xing/occam
```

The flake includes shell completions and DuckDB library support. For NixOS
or Home Manager, use `overlays.default` with `pkgs.occam`, or
`packages.<system>.default` for the wrapped binary.

### Arch Linux

Install [`occam-bin`](https://aur.archlinux.org/packages/occam-bin) from the AUR
using an AUR helper (such as `yay` or `paru`) or manually with `makepkg`:

```bash
yay -S occam-bin
# Or manually from the AUR git repository:
git clone https://aur.archlinux.org/occam-bin.git
cd occam-bin
makepkg -si
```

The package repackages the prebuilt x86-64 Linux
[release artifact](https://github.com/lei-jia-xing/occam/releases) (mirrored in
[`packaging/aur/occam-bin/`](packaging/aur/occam-bin/)). Install the optional
`duckdb` package for the native DuckDB result oracle. The old `occam-git`
source recipe is no longer maintained.

### Cabal or Stack

Occam uses GHC2024. Use GHC **9.10.1 or newer** (`base >= 4.20`) and
`cabal-install` **3.12.1.0 or newer** for the Cabal commands, or use the Stack
resolver checked into the repository. Run from the cloned checkout:

```bash
cabal update
cabal install exe:occam
# Or use the pinned resolver:
stack install
```

See [stack.yaml](stack.yaml) for the resolver. For DuckDB result preservation,
make `libduckdb` available on the library path or set `OCCAM_DUCKDB_LIB`.
Use `make install-completions` or `occam --completion bash|zsh|fish` for shells.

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

Run `make example` to build the visualizer and open a live SQLite demo.
It saves the trace as `dist-newstyle-tui/demo.jsonl` and the reduced SQL as
`dist-newstyle-tui/demo.min.sql`. The visualizer uses your terminal's default
background, including transparency when enabled.

The development visualizer builds from its own Cabal project. Use the Occam
binary installed on `PATH`, or set `OCCAM_BIN` to the executable you want to
inspect.

```bash
cabal build --project-file=cabal.tui.project all
export OCCAM_BIN="$(cabal list-bin --project-file=cabal.tui.project exe:occam)"
cabal run --project-file=cabal.tui.project occam-tui -- run --save-trace run.jsonl -- \
  input.sql --dialect sqlite --result-oracle --scope syntax --jobs 4
cabal run --project-file=cabal.tui.project occam-tui -- replay run.jsonl
```

You can also collect a trace on another machine with
`occam input.sql --dialect sqlite --result-oracle --trace-out run.jsonl`.
Trace files contain the SQL and its candidates. Tracing adds work to a run,
so allow for that when comparing time-limited reductions.

Select an event in the left Timeline with `j`/`k` or `↓`/`↑` to see its SQL
on the right. The default Changes filter shows the initial SQL, accepted
shrinks, exact bounds, and the final status. Press `f` and select **All events**
to inspect candidate execution and stage transitions.

Press `Enter` to focus SQL and `Esc` to return to Timeline. `Tab` switches
focus between panes. In SQL, `j`/`k` scroll and `h`/`l` pan.
`Ctrl-d`/`Ctrl-u` move by half a page,
`PageDown`/`PageUp` move by a full page, and `gg`/`G` go to the ends of the
focused pane.

Press `p` to preview statement relationships for the selected step while
keeping the timeline visible. On taller terminals the current SQL or diff stays
above the preview. The heading identifies the source: candidate relationships
come from **before** the edit, even when viewing the best SQL. This is why a
removed statement can still be inspected. Slices open at the recorded root and offer the
removed statements. A rewrite affecting one statement opens there. When
several statements are affected, choose one from the list. Use `j`/`k` to
preview a statement and `Enter` to follow its **Used by** and **Requires**
links. In the preview, `Ctrl-d`/`Ctrl-u` scroll the statement SQL. The preview
shows recorded slice retention and barriers. Press `Esc` to retrace one jump
or close the initial preview. Press `p` at any depth to return directly to the
same SQL view and scroll position.

Use `J`/`K` to jump between accepted shrinks and `[`/`]` to jump by stage.
The candidate diff shows whole-line additions and deletions in hunks with three
lines of context.
Use `v` to switch between the diff and the full best SQL. `/` searches
events, `n`/`N` repeat the search, and `Esc` clears the highlights.
`f` opens the event filter.
On Timeline, `G` goes to the latest visible event. `Space` pauses or resumes
live following. Press `?` for the keymap and `q` to quit. Quitting a live
session interrupts a running reduction.

### Browse the library API with Hoogle

Run from the repository root:

```bash
nix develop .#docs
cabal update  # If the Cabal package index is missing or stale
cabal haddock lib:occam --disable-tests --disable-benchmarks \
  --haddock-html --haddock-hoogle --haddock-output-dir="$PWD/dist-newstyle/occam-docs"
hoogle generate --local="$PWD/dist-newstyle/occam-docs" --download=no --database="$PWD/dist-newstyle/occam-docs/occam.hoo"
hoogle search --database="$PWD/dist-newstyle/occam-docs/occam.hoo" analyzeStatements
```

The search finds `Occam.Dependency.analyzeStatements` and its type. Open
`dist-newstyle/occam-docs/index.html` for the Haddock pages. This indexes the main library's
public API, not private helpers or the Stackage package set. Rerun Haddock
and regenerate the index after API changes.

## License

MIT License. See [LICENSE](LICENSE).
