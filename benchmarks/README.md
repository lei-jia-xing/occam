# Occam Benchmarks

Occam's benchmarks are organized into four tiers:

| Tier | What | Where |
| :--- | :--- | :--- |
| 1 | In-process engine microbenchmarks (parse, DAG analysis, backward slice, span surgery, HAMT cache) | `bench/Main.hs` via `cabal bench` |
| 2 | In-process native SQLite result oracle (`:memory:`, column names and typed rows) | `Occam.Oracle.Sqlite` |
| 3 | Native corpus and scale timings, plus paired result-slicing baselines | `bench/Main.hs` (`reduction/scale-064`, `reduction/corpus/*`) |
| 4 | Real DBMS crash reproduction (71 multi-statement cases across 6 DBMS targets) | `benchmarks/real_fuzz_corpus/` + `harness/` |

## Tiers 1–3: Native Haskell Benchmarks (`occam-bench`)

Engine microbenchmarks and corpus reduction runs execute natively in Haskell via
`tasty-bench` and dynamically loaded `libsqlite3`:

```bash
# Run all benchmarks (microbenchmarks + full reduction corpus):
cabal bench

# Run only the SQLite reduction corpus benchmarks:
cabal bench --benchmark-options="-p corpus --stdev 20 --timeout 5s"

# Run with GHC RTS allocation statistics:
cabal bench --benchmark-options="+RTS -T -RTS"
```

- `make bench-product` exercises the shared native evaluator on two 512-candidate
  audit workloads (one accepting most deletions, one rejecting all deletions on
  a wide script), verifying the endpoint, minimality claim, and two fresh
  validations.
- `make microbench` includes native cache-key eligibility and raw vs. prepared
  cache lookups for 4 KiB, 32 KiB, and 128 KiB keys.
- `cabal bench --benchmark-options='-p transitive-reduction'` benchmarks
  in-memory DAG transitive reduction across chains, narrow redundant windows,
  long-span redundant edges, and wide fan-in graphs.

### GHC cost-centre flame graph

Run `make flamegraph` from the pinned development shell to build a profiling
executable in `dist-newstyle/flamegraph` and profile SQLite syntax reduction on
`06_views_and_aggregates.sql` (override with `FLAMEGRAPH_SQL`). Open
`dist-newstyle/flamegraph/occam.prof` in
[Speedscope](https://www.speedscope.app/) using **Left Heavy** view; `stats.json`
is written alongside it.

Cost-centre instrumentation changes GHC optimizations and excludes time in safe
foreign calls—use the profile to locate Haskell hotspots, regular benchmarks for
timings, and native CPU sampling for SQLite/DuckDB C calls (see the
[GHC profiling guide](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/profiling.html)).

### In-process SQLite evaluation (`Occam.Oracle.Sqlite`)

Tiers 2 and 3 run candidates directly against in-memory SQLite via `libsqlite3`
with prepared statement boundaries and per-probe timeouts, comparing the last
result set's column names and typed rows while requiring trailing statements to
succeed.

### Search and policy evaluations (`occam-bench`)

Build `occam-bench` directly to control RTS flags and CPU affinity:

```bash
cabal build bench:occam-bench --offline
bin=$(cabal list-bin bench:occam-bench --offline)
"$bin" --search-baseline 8 unlimited /tmp/search-unlimited.json +RTS -N1 -RTS
"$bin" --search-baseline 8 64 /tmp/search-calls-64.json +RTS -N1 -RTS
"$bin" --search-baseline 8 wall:20 /tmp/search-wall-20.json +RTS -N1 -RTS
```

Paired baseline flags take
`EVEN_PAIRS (unlimited|CALLS >= 4|wall:SECONDS >= 20) OUTPUT.json`, warm each
arm once, alternate AB/BA order, and record phase metrics, physical calls
(including preflight and two final validations), and checkpoint curves. Call
caps reserve validation budget; keep capped and completed runs separate when
reporting.

- Statement and syntax baselines (full list in `searchModes` in
  [`bench/Main.hs`](../bench/Main.hs)):
  `--search-baseline`, `--ast-batching-baseline`, `--column-mode-baseline`,
  `--statement-yield-baseline`, `--statement-order-baseline`,
  `--statement-bisect-baseline`, `--statement-weight-baseline`,
  `--group-proposals-baseline`, `--group-proposals-noloc-baseline`,
  `--distributed-literal-batch-baseline`, and `--worker-baseline` (run with
  `+RTS -N4 -RTS` and pinned CPU affinity to compare 1 vs. 4 ordered workers).
- Standalone JSON evaluations:

| Flag | Purpose |
| :--- | :--- |
| `--external-search-eval (unlimited\|CALLS >= 4) OUT.json` | Compare `ranked`, `byte-weighted`, and `bisect` across black-box and native workloads |
| `--barrier-proposal-eval OUT.json` | Ablate declared global barriers individually against conservative and relaxed graphs |
| `--resume-eval OUT.json` | Interrupt exact search by call budget, persist settled verdicts, and resume in a fresh pool |
| `--scoped-search-eval OUT.json` | Run scoped-search evaluation fixtures |
| `--result-baseline EVEN_PAIRS OUT.json` | Compare frontend-end anchor (A) vs. engine last-result anchor (B) across SQLite and DuckDB (set `OCCAM_DUCKDB_LIB`, pin CPU with `taskset -c <cpu>`) |

`--result-baseline` uses a 5 s per-probe timeout, 60 s per-arm budget, and 256
physical call cap, requiring both arms to shrink, complete the audit, pass two
fresh validations, and match the reference result. Record the commit, binary and
library digests, machine, and CPU affinity when comparing JSON reports across
builds.

## Tier 4: Real DBMS Crash Reproduction

71 multi-statement fuzz crashes across PostgreSQL, MySQL, MariaDB, ClickHouse,
SQLite, and DuckDB with `.meta.json` provenance and crash signatures (see
[real_fuzz_corpus/README.md](real_fuzz_corpus/README.md) and
[harness/README.md](../harness/README.md)).

Example run:

```bash
occam benchmarks/real_fuzz_corpus/pg_fuzzer_mcv_clauses.sql \
  --oracle "occam-harness oracle --dbms postgres --container-name occam-target-pg --expected-signature 'clauses != NIL'" \
  --reset "occam-harness reset --dbms postgres --container-name occam-target-pg" \
  --dialect postgresql \
  --timeout 10 \
  --jobs 1 \
  --out /tmp/occam-reduced.sql
```

Pass `--log-file` or `--container-name` so the oracle reads server logs, and
keep `--jobs 1` when sharing one `occam_test` database.

## Unit and contract tests

```bash
# Full Haskell test, lint, harness, and proof suites:
make check

# Harness shellcheck suite:
make harness-check
```
