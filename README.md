<p align="center">
  <img src="docs/assets/occam-logo.png" width="180" alt="Occam logo" />
</p>

<h1 align="center">Occam</h1>

<p align="center">
  <em>Entia non sunt multiplicanda praeter necessitatem.</em><br/>
  Pure-Haskell, dependency-aware test-case reducer for multi-statement SQL.
</p>

Occam reduces multi-statement SQL test cases while preserving a behavior you
specify. It supports **PostgreSQL, MySQL, MariaDB, SQLite, DuckDB, and
ClickHouse**. You can preserve query results using the embedded SQLite or
DuckDB oracle, or supply an external predicate for any dialect. See
[dialect coverage](docs/DIALECTS.md).

## Quick start

**Keep the last result set** (SQLite or DuckDB):

```bash
printf 'CREATE TABLE t(x);\nINSERT INTO t VALUES (7);\nSELECT 99;\nSELECT x FROM t;\n' |
  occam - -d sqlite --result-oracle
```

The built-in oracle executes the script in memory and compares the last result
set's column names, ordered rows, and value types, while requiring trailing
statements to succeed. Add a deterministic `ORDER BY` when row order matters.
SQLite starts with foreign keys disabled unless the script runs
`PRAGMA foreign_keys = ON`.

By default, reduction only deletes statements. Passing `--scope syntax` or
`--scope syntax+columns` also rewrites statements, including the final query.
To keep an application query fixed and shrink only its setup data, see the
[fixture-reduction example](harness/README.md#reduce-a-fixture-without-changing-the-application-query).

**Keep a crash or custom behavior** (external predicate):

```bash
occam case.sql -d postgresql --oracle './interesting.sh' \
  --timeout 30 --budget 300 --max-oracle-executions 1000 --out reduced.sql
```

Candidate SQL is sent on stdin; exit `0` accepts and any nonzero exit rejects.
Empty `--oracle` or `--reset` commands exit `2`. If the initial script fails
the predicate, Occam prints the exit status and up to 4096 bytes of stderr.
Add `--reset './reset-db.sh'` when each candidate needs fresh database state.
See the [execution contract](docs/ARCHITECTURE.md#oracle-and-process-contract)
before enabling `--jobs > 1`, or the [crash harness](harness/README.md) for
ready-made predicates and resets.

**I/O, checkpoints, and caching:**

- Both modes accept a file path or `-` for stdin, write to stdout or
  `--out PATH`, and require a writable temporary directory (`TMPDIR`).
- `--in-place` overwrites the input only after a validated change, saving the
  original in `.bak` with permissions preserved. `--stats` is written before
  replacing SQL so a stats write failure leaves the input untouched.
- If a time or execution budget runs out (exit `124`), stderr reports the
  output path and validation status; pass `--out PATH` to retain a provisional
  checkpoint. The final attempt count includes the initial check and fresh
  validation, matching `oracle_attempts` in `--stats`.
- `--no-cache` disables candidate verdict caching (including DDMin feedback),
  trading extra oracle calls for lower memory use.

## Offline static analysis

The commands below analyze SQL statically without connecting to a database or
executing queries.

### Dependency inspection

```bash
occam case.sql -d sqlite --explain-slice 7:5
occam case.sql -d sqlite --dump-deps reduced -o deps.dot
dot -Tsvg deps.dot -o deps.svg
```

Statement IDs are one-based, and edges point from dependent to prerequisite.
`--explain-slice 7:5` prints one shortest path from statement 7 to statement 5
along with observed edge contributions (such as relation reads/writes, name
bindings, or transaction history). `--dump-deps` emits Graphviz DOT for the
whole graph, or for one root's backward slice with `--root N`. Use `reduced`
for the transitive reduction (same reachability, fewer edges) or `full` for
every edge. Both commands read from files or stdin and write to stdout or
`-o PATH`.

### Migration lint and impact analysis

```bash
occam migration.sql -d postgresql --lint text
occam migration.sql -d mysql --lint json -o lint.json
occam migration.sql -d postgresql --lint sarif -o lint.sarif
occam migrations/ -d postgresql --lint sarif --only 003_drop.sql
occam migrations/ -d postgresql --impact text --only 003_drop.sql
occam migrations/ -d postgresql --impact json --only 003_drop.sql -o impact.json
```

**Input order:** passing a directory expands top-level `*.sql` files in natural
order so catalog and transaction state carry across files. When a directory
mixes up/down migrations or uses a framework-specific order, pass the forward
files explicitly:

```bash
occam migrations/001_init.up.sql migrations/002_add_index.up.sql -d postgresql --lint text
```

Duplicate canonical paths replay once under the first supplied path. Use
`--only FILE` to scope reported output while still replaying the full sequence.

**Lint (`--lint text|json|sarif`):** reports parser errors, modeled implicit
DDL commits in MySQL/MariaDB, ignored SQLite foreign-key `PRAGMA` statements
inside transactions, invalid unconditional SQLite table declarations, and
potentially destructive DDL.

- Selected parse errors exit nonzero after writing the report; warnings fail
  only with `--warnings-as-errors`.
- Unmodeled statements (such as opaque procedural blocks) appear in
  `unmodeled_statements` and `unmodeled_details` (and unselected context issues
  in `context_parse_errors` / `context_unmodeled_details`) without affecting
  exit status.
- JSON and SARIF include `related_locations` / `relatedLocations` (including
  context outside `--only`) and preserve canonical quoted object names.

**Impact (`--impact text|json`):** lists modeled schema changes, references
visible before each change, later references to removed or renamed objects, and
possible downstream dependencies with a deterministic graph witness
(`observed_reasons`). Recoverable parse errors exit `1` after writing the
report; fatal input errors (such as invalid UTF-8) fail immediately.

### Static slicing

```bash
occam migrations/ -d postgresql --slice backward --object public.orders
occam migrations/ -d postgresql --slice backward --object public.orders --explain-at 001_init.sql:12
```

`--slice backward` or `--slice forward` extracts the original SQL for selected
statements and their graph dependencies or dependents, adding `-- source:`
headers across multiple files. Select roots with `--line LINE` (or
`--line FILE:LINE` for multiple files) or `--object NAME` (selects statements
operating on the object, using dialect identifier quoting such as
`--object '[Team.Events]'`). Unqualified names match across schemas; qualified
names also match unqualified operations that resolve to that schema (`public`
in PostgreSQL, `main` in SQLite/DuckDB, plus modeled namespace changes).

Add `--explain-at FILE:LINE` to print why statements covering that line are
retained by the selected slice, using the same roots and graph as `--slice`.

## Search strategies, limits, and configuration

| Goal | Flag |
| :--- | :--- |
| Graph-guided reduction with final deletion audit | `--strategy full` (default, balanced tier) |
| Disable barrier-ignoring fallback and relaxed slicing | `--no-unrestricted` or `--config config/generated/profiles/stable.json` |
| Statement search only, or singleton audit only | `--strategy ddmin-only` or `--strategy audit-only` |
| Byte-minimum search | `--strategy exact` ([details](docs/ARCHITECTURE.md#exact-search-and-its-claims)) |
| Control allowed edits | `--scope statements` (default), `--scope syntax`, `--scope syntax+columns` |
| Anonymize identifiers and literals after reduction | `--anonymize` (oracle-verified; comments stay intact, review before sharing) |
| Change statement search order | `--statement-order ranked` (default for `full` is `bisect`) |
| Bound work and record metrics | `--timeout` (default 10 s), `--budget`, `--max-oracle-executions`, `--stats FILE` |
| Load a JSON configuration profile | `--config FILE` (for example `config/generated/profiles/`; CLI flags override) |

`--strategy ddmin-only` and `--strategy audit-only` run in statement-only scope
and reject incompatible `--scope` flags.

Run `occam --help` for a quick summary, `--help-all` for every flag,
`--list-dialects`, `--list-strategies`, or `--print-defaults` to inspect
defaults. Exit codes: `0` on validated completion, `1` on initial predicate
failure or runtime error, `2` on option validation error, and `124` on budget
exhaustion.

## Install

### Linux x86-64 binary

Prebuilt binaries require glibc and GMP. Download the Linux x86-64 archive and
its `.sha256` file from
[GitHub Releases](https://github.com/lei-jia-xing/occam/releases), then verify
and install in a clean directory containing both files:

```bash
sha256sum --check *.tar.gz.sha256 &&
  tar -xzf *.tar.gz &&
  install -Dm755 occam "$HOME/.local/bin/occam"
```

Verify with `~/.local/bin/occam --version` and ensure `~/.local/bin` is on
`PATH`. Generate shell completions with `occam --completion=bash` (`zsh` or
`fish`).

### Nix

```bash
nix run github:lei-jia-xing/occam -- --help
nix profile install github:lei-jia-xing/occam
```

The flake bundles shell completions and configures the SQLite and DuckDB shared
libraries. For NixOS or Home Manager, use `overlays.default` (`pkgs.occam`) or
`packages.<system>.default`.

### Arch Linux

Install [`occam-bin`](https://aur.archlinux.org/packages/occam-bin) with an
AUR helper such as `yay -S occam-bin`, or build with `makepkg`:

```bash
git clone https://aur.archlinux.org/occam-bin.git
cd occam-bin
makepkg -si
```

Install Arch's `sqlite` or `duckdb` package if you use that engine's
`--result-oracle`.

### Build from source (Cabal or Stack)

Occam uses GHC2024 and requires GHC **9.12.1+** (`base >= 4.21`) and
`cabal-install` **3.12.1.0+**, or the pinned Stack resolver in
[stack.yaml](stack.yaml):

```bash
cabal update
cabal install exe:occam
# Or with Stack:
stack install
```

From a local checkout, `make install-completions` builds Occam and installs
shell completions.

### Native result oracles

With a standalone binary or source install, `--result-oracle` dynamically loads
the matching SQLite or DuckDB shared library. On Linux, SQLite lookup also
checks `../lib/libsqlite3.so` relative to `sqlite3` on `PATH`. Override paths
with `OCCAM_SQLITE_LIB` or `OCCAM_DUCKDB_LIB`. Offline commands (`--lint`,
`--impact`, `--slice`, `--dump-deps`) do not need either library.

## Develop and verify

Enter `nix develop` or use a local toolchain. Run `make hooks` to install the
pre-commit hook.

```bash
make build
make parser-check  # Engine-free frontend and parser checks
make test          # Full test suite, including SQLite/DuckDB oracle tests
```

For parser or dependency changes, see the
[focused verification route](docs/ARCHITECTURE.md#changing-the-frontend-or-dependency-model).

| Topic | Document |
| :--- | :--- |
| Code paths, runtime contracts, metrics, and dev workflow | [Architecture](docs/ARCHITECTURE.md) |
| Dialect semantics and frontend grammar | [Dialect coverage](docs/DIALECTS.md) · [Frontend grammar](docs/FRONTEND_GRAMMAR.md) |
| Benchmarks, real fuzz corpus, and crash harness | [Benchmarks](benchmarks/README.md) · [Crash corpus](benchmarks/real_fuzz_corpus/README.md) · [Harness](harness/README.md) |
| Lean 4 proofs | [Lean proofs](proofs/README.md) |

### Trace visualizer

Run `make example` to build `occam-tui` and launch a live SQLite demo (saves
`dist-newstyle-tui/demo.jsonl` and `dist-newstyle-tui/demo.min.sql`). The TUI
lives in `cabal.tui.project` and invokes `occam` from `PATH` unless `OCCAM_BIN`
is set:

```bash
cabal build --project-file=cabal.tui.project all
export OCCAM_BIN="$(cabal list-bin --project-file=cabal.tui.project exe:occam)"
cabal run --project-file=cabal.tui.project occam-tui -- run --save-trace run.jsonl -- \
  input.sql --dialect sqlite --result-oracle --scope syntax --jobs 4
cabal run --project-file=cabal.tui.project occam-tui -- replay run.jsonl
```

You can also record a trace directly with `occam --trace-out run.jsonl`.

Keybindings: `j`/`k` or `↓`/`↑` to move through the timeline, `Enter`/`Tab`/`Esc`
to switch panes, `v` for diff vs. full SQL, `p` for statement relationships,
`s` for summary and shrink sparkline, `f` to filter events, `/` to search,
`Space` to pause live following, `?` for help, and `q` to quit.

## License

MIT License. See [LICENSE](LICENSE).
