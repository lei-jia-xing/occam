<p align="center">
  <img src="docs/assets/occam-logo.png" width="180" alt="Occam logo" />
</p>

<h1 align="center">Occam</h1>

<p align="center">
  <em>Entia non sunt multiplicanda praeter necessitatem.</em><br/>
  Pure-Haskell, dependency-aware test-case reducer for multi-statement SQL.
</p>

---

**Occam** minimizes multi-statement SQL scripts (plus optional exact-span intra-statement syntax and co-reduced columns) while preserving an interestingness predicate or embedded result set across **PostgreSQL**, **MySQL**, **MariaDB**, **SQLite**, **DuckDB**, and **ClickHouse**.

---

## Installation

### Nix (Flakes)

Run directly without installing, or install into your profile (includes shell completions and `libduckdb` support for `--result-oracle --dialect duckdb`):

```bash
# Run once
nix run github:lei-jia-xing/occam -- --help

# Install into Nix profile
nix profile install github:lei-jia-xing/occam
```

For NixOS / Home Manager flake configurations, `overlays.default` provides `pkgs.occam`, and `packages.<system>.default` exposes the standalone wrapped binary.

### Arch Linux (AUR `PKGBUILD`)

A ready-to-publish AUR `occam-git` package definition lives in [packaging/aur/PKGBUILD](packaging/aur/PKGBUILD) (with [packaging/aur/.SRCINFO](packaging/aur/.SRCINFO)), building against Arch `extra/ghc` (`9.6.7`) and `extra/haskell-*` packages without requiring GitHub releases:

```bash
cd packaging/aur
makepkg -si
```

Install optional `duckdb` if using `--result-oracle --dialect duckdb`.

### From Source (Cabal / Stack)

Occam compiles with GHC `>= 9.6` (`base >= 4.18`).

#### Cabal

```bash
git clone https://github.com/lei-jia-xing/occam.git
cd occam
cabal update
cabal install exe:occam
```

#### Stack

Using [stack.yaml](stack.yaml) (`lts-24.68`, GHC `9.10.3`):

```bash
git clone https://github.com/lei-jia-xing/occam.git
cd occam
stack install
```

Optionally install shell completions via `make install-completions` (or `occam --completion bash|zsh|fish`), and ensure `libduckdb` is available on the system library path (or via `OCCAM_DUCKDB_LIB`) if using `--result-oracle --dialect duckdb`.

---

## Quick Start

### External predicate (`--oracle`)

```bash
occam input.sql \
  --oracle './interesting.sh' \
  --reset './reset-db.sh' \
  --dialect postgresql \
  --timeout 30 --budget 300 --max-oracle-executions 1000 \
  --out reduced.sql
```

- **Input**: pass a file path, or `-` to read SQL from `stdin` (never implicit).
- Reduced SQL goes to `stdout` by default. Use `--out PATH` to write a file or `--in-place` (`-i`) to replace the input with a `.bak` backup after final validation. The replacement and backup inherit the input's permission bits.
- **`--reset`** is optional and runs before each oracle invocation.

```bash
# Pipe from stdin to stdout
cat crash.sql | occam - -d sqlite -c './interesting.sh' > reduced.sql
```

### In-process result oracle (`--result-oracle`)

Preserve the last result set (ordered rows, column names, and value types) using an embedded `:memory:` SQLite or DuckDB engine, replacing both `--oracle` and `--reset`:

```bash
occam input.sql --dialect sqlite --result-oracle --out reduced.sql
occam input.sql --dialect duckdb --result-oracle --out reduced.sql
```

Trailing statements after the last result set must still execute cleanly. Use deterministic queries (`ORDER BY`) to fix row order. SQLite starts with foreign keys disabled unless enabled in the script (`PRAGMA foreign_keys = ON`).

---

## CLI Summary

Run `occam --help` for the full flag list, or use `--list-dialects`, `--list-strategies`, `--list-column-modes`, and `--print-defaults`.

| Flag | Purpose |
| :--- | :--- |
| `-c, --oracle COMMAND` | External predicate reading candidate SQL on `stdin` (exit `0` accepts) |
| `--reset COMMAND` | State reset command executed before each oracle check |
| `--result-oracle` | In-process result-preserving oracle (`--dialect sqlite` or `duckdb`) |
| `-d, --dialect DIALECT` | SQL dialect (**required**; 6 active dialects via `--list-dialects`) |
| `-o, --out PATH` / `-i, --in-place` | Output destination (`-` / `stdout` default) or safe in-place replacement |
| `--stats FILE` | Write structured JSON reduction and evaluation metrics |
| `--explain-slice ROOT:STATEMENT` | Show static backward-slice retention for one statement without running an oracle |
| `--dump-deps [--root STATEMENT]` | Write the static dependency graph to stdout as Graphviz DOT |
| `--probe-delete STATEMENT` | Ask the configured oracle about exactly one statement deletion, without running reduction |
| `--timeout` / `--budget` / `--max-oracle-executions` | Per-probe timeout (`10s` default), total wall-time budget, uncached attempt cap |
| `-j, --jobs N` | Max concurrent oracle/reset executions (`1` default; caller must isolate DB state) |
| `--strategy STRATEGY` | `full` (default), `ddmin-only`, `audit-only`, or `exact` |
| `--statement-order ORDER` | `bisect` for `full` by default. Choose `ranked` to try both deletion complements and subset candidates. |
| `--config FILE` | Load JSON option presets (e.g. from `config/generated/profiles/*.json`); explicit CLI flags override |
| `--intra-statement` / `--column-mode MODE` | Opt-in exact-span intra-statement reduction and atomic column co-reduction (`off`\|`atomic`) |
| `--completion bash\|zsh\|fish` | Emit shell completion script |

**Exit codes**: `0` completed & validated · `1` initial predicate failed or runtime error · `2` CLI usage/validation error · `124` time or execution budget exhausted (last accepted checkpoint preserved).

### Why is a statement in the backward slice?

Use the same SQL snapshot you want to inspect and choose its root and the statement in question. IDs are one-based top-level statement ordinals in that snapshot, not IDs saved from a previous reduction. This also works with stdin (input `-`).

```sh
occam case.sql -d sqlite --explain-slice 7:5
```

A retained statement has a witness like `#7 → #5`: the query at #7 depends on #5 in Occam's conservative input graph. Each hop has a UTF-8 byte range and a short SQL preview. If several paths exist, the command shows one shortest path, visiting dependencies in increasing statement order. It also lists barrier actions observed at the statements on that path, including barriers that only arise while analyzing a trigger invocation. Those are **statement-local observations**, not proof that a particular edge was caused by a given barrier.

The graph uses the dialect's static session defaults and models supported session changes in the supplied script. The command does **not** execute SQL, invoke an oracle/reset, reproduce a reduction run, or use a result oracle's root or its relaxed proposal graph. A statement outside the static slice might still remain in an actual reduction: its deletion might have been rejected, or it might not have been tried at all. The command does not distinguish those cases. Keep oracle, output and fact-dump options out of this read-only invocation.

### Visualizing the dependency graph

```sh
occam case.sql -d sqlite --dump-deps > deps.dot
dot -Tsvg deps.dot -o deps.svg
```

This writes the whole graph, including isolated statements. Add `--root 7`
to show only the backward slice of statement 7; IDs are the same one-based
ordinals as in `--explain-slice`. Arrows run from dependent to prerequisite.
Nodes show UTF-8 byte ranges and short SQL previews. Highlighted nodes list
barrier actions observed on that statement, not causes assigned to its edges.

Input can be `-` for stdin. Occam writes only DOT to stdout; Graphviz is an
optional, separate renderer. Like `--explain-slice`, this is the conservative
static input graph: no SQL, oracle or reset commands are run, and the graph
does not represent a specific reducer trial or result-oracle proposal.

### What happens if I remove statement #5?

```sh
occam case.sql -d sqlite --result-oracle --probe-delete 5
# Or run the same predicate used for reduction:
occam case.sql -d sqlite --oracle ./check.sh --probe-delete 5
```

The probe uses one-based input statement IDs, as in `--explain-slice`. It checks
the original input first. Only if that passes and the budget allows it does
Occam check one candidate, with exactly the displayed half-open UTF-8 byte
range removed. All bytes outside that range stay unchanged, including statement
terminators and client directives; this is not the reducer's larger deletion
extent. Even an empty candidate is given to the oracle. There is no search,
graph rule, extra validation replay, or SQL output file.

The probe honors `--timeout`, a single `--budget` across both checks, and the
usual oracle reset (external mode). An execution cap of one permits the baseline
but not the candidate. The candidate verdict is one observation for this
snapshot and predicate, not an explanation of an earlier reduction or proof
that the deletion is universally valid. The probe returns `0` for accepted,
`1` for rejected, `2` for invalid options or statement selection, `3` if the baseline does not
pass or the probe encounters an execution error, and `124` for a candidate
timeout or exhausted budget. As in normal external mode, the shell command
must implement the predicate: a positive nonzero shell exit status is treated
as rejection, not as a diagnostic of the script's internals.

### Choosing a reduction strategy

For interactive debugging, the default `full` strategy tries semantic group deletions and then balanced two-way statement deletion. When the singleton audit completes, `full` establishes statement-deletion 1-minimality. Use `--budget` or `--max-oracle-executions` to cap the wait and retain the most recent accepted result. `--intra-statement` also runs syntax rewrites. `ddmin-only` defaults to `ranked`.

Use `--strategy exact` for offline minimization or when you need a proof. With a deterministic predicate, it minimizes retained bytes over every subset of the original statement extents. Occam preserves the initial preamble and the order and bytes of retained extents. Exact search supports external predicates and the native result oracle. The worst case requires up to `2^n - 1` probes for `n` original statements. After exact search and final validation complete, `--stats` reports `original-statement-deletion-optimal`.

For exact statement deletion, `evaluation_metrics.evaluation_statement_deletion_bounds` in `--stats` reports `lower_bytes` and `upper_bytes` once the search has a bound, including after a budget interruption. The interval contains the global minimum under the recorded oracle decisions. A gap of `upper_bytes - lower_bytes` bounds the additional savings still possible. The existing validation status reports whether the chosen output passed both final checks.

Add `--intra-statement` to exact search to minimize over SQL reachable by statement deletions and strictly shrinking frontend rewrites, including enabled atomic column bundles. With `--ast-batching`, the search also considers compatible simultaneous edits of the same category. It explores rewrites of rejected intermediate snapshots. This domain can be substantially larger than the original statement subsets. On completion and final validation, `--stats` reports `reachable-rewrite-optimal`.

---

## Predicate & Isolation Contract

- **Verdict**: Occam pipes candidate SQL to `--oracle` on `stdin`. Exit `0` accepts; **every nonzero exit** (including `125` and signal exits) rejects. `stdout` and `stderr` are opaque and never determine the verdict.
- **Control outcomes**: timeouts, spawn/I/O failures, and `--reset` failures are handled separately from rejections. Occam does not interpret crashes automatically.
- **Workdir & concurrency**: each run gets a fresh `OCCAM_WORKDIR` (also `TMP`/`TMPDIR`/`TEMP`) and `OCCAM_ORIGINAL_CWD`. This is filesystem hygiene only—Occam never isolates or resets a DBMS for you. With `--jobs > 1`, `--oracle` and `--reset` must safely support concurrent independent database state.

See [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) for process-group reaping, budget reservation, scheduler semantics, and `stats.json` schema details.

---

## Building & Testing

`nix develop` provides GHC, Cabal, Fourmolu, `cabal-gild`, HLint, Weeder, Stan, HLS, Lean (`elan`), DuckDB, and `libpg_query`. `nix develop .#syntax` additionally provides prebuilt ClickHouse `26.8`, MySQL `8.4`, and MariaDB `11.4` binaries for the strict six-dialect conformance suite without Dockerfiles. It checks PostgreSQL syntax with libpg_query, not live PostgreSQL execution. Occam has a 100% pure-Haskell SQL frontend with zero FFI/Cargo/C-toolchain dependencies for SQL parsing, lexing, splitting, semantic analysis, and edit generation. The core `occam` binary links the `occam-oracle` component, which uses `direct-sqlite` and small C shims for DuckDB/SQLite result handling, so those native dependencies apply to oracle-enabled builds. Run `make hooks` once per checkout to install the pre-commit hook.

```bash
make build        # Build Haskell library and occam binary
make parser-check # Frontend, AST and parser corpus tests; no DB engines configured
make test         # General tests, including existing SQLite/DuckDB product tests
nix develop .#syntax --command make syntax-check  # Strict DB conformance, no skips
make weeder       # Detect dead code across built components from .hie files
make stan         # Run curated static analysis checks from .stan.toml and .hie files
make check        # Full gate: fmt, hlint, build, weeder, stan, tests, harness tests, Lean 4 proofs
```

`cabal.project` applies `-Werror -fwrite-ide-info` consistently and sets package optimization to
`2` for normal and CI builds. For faster local incremental builds, create an
ignored `cabal.project.local` with:

```cabal
package occam
  optimization: 0
```

---

## Documentation

| Document | Contents |
| :--- | :--- |
| [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) | Pipeline, dependency fences, ordered scheduler, oracle/process contract, `stats.json`, verification boundaries |
| [docs/DIALECTS.md](docs/DIALECTS.md) | 6 supported SQL dialects, modeled dependency effects, and explicit opaque boundaries |
| [docs/FRONTEND_GRAMMAR.md](docs/FRONTEND_GRAMMAR.md) | Pure-Haskell strict SQL frontend module map, dialect dispatch, grammar coverage, and seed corpus |
| [benchmarks/README.md](benchmarks/README.md) | 4-tier benchmark suite, flame graphs, and search/result baseline scripts |
| [benchmarks/real_fuzz_corpus/README.md](benchmarks/real_fuzz_corpus/README.md) | 71 multi-statement real DBMS crash cases across 6 DBMS targets |
| [harness/README.md](harness/README.md) | Crash oracle, target DBMS containers, fuzzer drivers, and batch evaluation |
| [proofs/README.md](proofs/README.md) | Lean 4 formal proofs for DAG, reduction convergence, and 1-minimality |

---

## License

MIT License. See [LICENSE](LICENSE).
