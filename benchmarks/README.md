# Occam Benchmarks

Occam benchmark architecture spans four distinct tiers:

| Tier | What | Where |
| :--- | :--- | :--- |
| 1 | In-process engine microbenchmarks (parse, DAG analysis, backward slice, span surgery, HAMT cache) | `bench/Main.hs` via `cabal bench` |
| 2 | In-process native SQLite result oracle (`:memory:`, column names and typed rows) | `Occam.Oracle.Sqlite` |
| 3 | Native corpus and scale timings, plus the paired result-slicing baseline | `bench/Main.hs` (`reduction/scale-064`, `reduction/corpus/*`) |
| 4 | Real DBMS crash reproduction (71 multi-statement cases across 6 DBMS targets) | `benchmarks/real_fuzz_corpus/` + `harness/` |

## Tiers 1–3: Native Haskell Benchmarks (`occam-bench`)

All engine microbenchmarks and corpus reduction runs execute natively in Haskell via `tasty-bench` and dynamically loaded `libsqlite3`:

```bash
# Run all benchmarks (microbenchmarks + full reduction corpus):
cabal bench

# Run only the SQLite reduction corpus benchmarks:
cabal bench --benchmark-options="-p corpus --stdev 20 --timeout 5s"

# Run with GHC RTS allocation memory statistics:
cabal bench --benchmark-options="+RTS -T -RTS"
```

`make bench-product` also exercises the shared native evaluator on two audit
workloads with 512 candidate deletions. One accepts deletions frequently. The
other preserves a row count and rejects all deletions from a wide SQL script.
Both check the exact endpoint, the minimality claim, and two fresh validations.
`make microbench` includes native cache key eligibility and raw versus prepared
cache lookups for 4 KiB, 32 KiB, and 128 KiB keys.

The `dag.transitive-reduction` microbenchmarks measure in-memory graph
reduction separately from SQL parsing, native execution and DOT rendering.
At each size they compare a chain, a narrow window of transitive edges,
a long-span redundant edge alongside each chain edge, and a wide fan-in
of independent prerequisites. Run them with
`cabal bench --benchmark-options='-p transitive-reduction'`.
No analysis state is retained between invocations.

### GHC cost-centre flame graph

Run `make flamegraph` from the pinned development environment. It builds
a profiling executable in `dist-newstyle/flamegraph` and runs SQLite
result-preserving intra-statement reduction on `06_views_and_aggregates.sql`
with one RTS capability. Open `dist-newstyle/flamegraph/occam.prof` in
[Speedscope](https://www.speedscope.app/) and select **Left Heavy**. The same
run writes `stats.json` next to the profile. Set `FLAMEGRAPH_SQL` to profile
another SQLite input.

**NOTE** GHC cost-centre instrumentation changes optimization and excludes time
in safe foreign calls. Use the profile to locate Haskell work, the regular
benchmark for timings, and native CPU sampling for SQLite/DuckDB C calls.
[GHC profiling guide](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/profiling.html)

### In-Process SQLite Evaluation (`Occam.Oracle.Sqlite`)

Tiers 2 and 3 evaluate candidate SQL directly against an in-memory SQLite instance via dynamically loaded `libsqlite3`, using SQLite-prepared statement boundaries and a per-probe timeout. It checks the
last result set’s column names and typed rows and requires trailing statements to
execute successfully.

### Search and policy evaluations (`occam-bench`)

Build `occam-bench` directly to control RTS options and CPU affinity:

```bash
cabal build bench:occam-bench --offline
bin=$(cabal list-bin bench:occam-bench --offline)
"$bin" --search-baseline 8 unlimited /tmp/search-unlimited.json +RTS -N1 -RTS
"$bin" --search-baseline 8 64 /tmp/search-calls-64.json +RTS -N1 -RTS
"$bin" --search-baseline 8 wall:20 /tmp/search-wall-20.json +RTS -N1 -RTS
```

Paired baseline flags take `EVEN_PAIRS (unlimited|CALLS >= 4|wall:SECONDS >= 20) OUTPUT.json`,
warm each arm once, alternate AB/BA order, and record phase metrics, physical
calls (including preflight and two final validations), and checkpoint curves.
Call caps reserve room for validation; report capped runs separately from
completed runs.

- Statement and syntax baselines (see `searchModes` in [`bench/Main.hs`](../bench/Main.hs) for the full list):
  `--search-baseline`, `--ast-batching-baseline`, `--column-mode-baseline`,
  `--statement-yield-baseline`, `--statement-order-baseline`,
  `--statement-bisect-baseline`, `--statement-weight-baseline`,
  `--group-proposals-baseline`, `--group-proposals-noloc-baseline`,
  `--distributed-literal-batch-baseline`, and `--worker-baseline` (run with
  `+RTS -N4 -RTS` and fixed CPU affinity to compare 1 vs. 4 ordered workers).
- Standalone JSON evaluations:

| Flag | Purpose |
| :--- | :--- |
| `--external-search-eval (unlimited\|CALLS >= 4) OUT.json` | Compare `ranked`, `byte-weighted`, and `bisect` across black-box and native workloads |
| `--barrier-proposal-eval OUT.json` | Ablate declared global barriers individually against conservative and fully relaxed graphs |
| `--resume-eval OUT.json` | Interrupt exact search by call budget, persist settled verdicts, and resume in a fresh pool |
| `--scoped-search-eval OUT.json` | Run scoped-search evaluation fixtures |
| `--result-baseline EVEN_PAIRS OUT.json` | Compare frontend-end anchor (A) vs. engine last-result anchor (B) across SQLite and DuckDB (set `OCCAM_DUCKDB_LIB`, pin CPU with `taskset -c <cpu>`) |

`--result-baseline` enforces a 5 s per-probe timeout, 60 s per-arm budget, and
256 physical call cap; both arms must complete, shrink, pass the statement
audit and two fresh validations, and match the reference SQL result. When
comparing JSON reports across builds, record the revision, local diff, binary
and DuckDB library digests, machine, and CPU affinity.

## Tier 4: Real DBMS Crash Reproduction

71 authentic multi-statement fuzz crashes across PostgreSQL, MySQL, MariaDB, ClickHouse, SQLite, and DuckDB with `.meta.json` provenance and crash signatures (see [real_fuzz_corpus/README.md](real_fuzz_corpus/README.md) and [harness/README.md](../harness/README.md)).

Run Occam against a target crash:

```bash
occam benchmarks/real_fuzz_corpus/pg_fuzzer_mcv_clauses.sql \
  --oracle "occam-harness oracle --dbms postgres --container-name occam-target-pg --expected-signature 'clauses != NIL'" \
  --reset "occam-harness reset --dbms postgres --container-name occam-target-pg" \
  --dialect postgresql \
  --timeout 10 \
  --jobs 1 \
  --out /tmp/occam-reduced.sql
```

The oracle requires `--log-file` or `--container-name`; client stderr is not
accepted as crash evidence. Use `--jobs 1` because the harness shares one
`occam_test` database.

## Unit & Contract Tests

```bash
# Full Haskell test, lint, harness, and proof suites:
make check

# Crash oracle & harness contract tests:
make harness-check
```
