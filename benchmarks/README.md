# Occam Benchmarks

Occam benchmark architecture spans four distinct tiers:

| Tier | What | Where |
| :--- | :--- | :--- |
| 1 | In-process engine microbenchmarks (parse, DAG analysis, backward slice, span surgery, HAMT cache) | `bench/Main.hs` via `cabal bench` |
| 2 | In-process native SQLite result oracle (`:memory:`, column names and typed rows) | `Occam.Oracle.Sqlite` |
| 3 | Native corpus and scale timings, plus the paired result-slicing baseline | `bench/Main.hs` (`reduction/scale-064`, `reduction/corpus/*`) |
| 4 | Real DBMS crash reproduction (71 multi-statement cases across 6 DBMS targets) | `benchmarks/real_fuzz_corpus/` + `harness/` |

## Tiers 1–3: Native Haskell Benchmarks (`occam-bench`)

All engine microbenchmarks and corpus reduction runs execute natively in Haskell via `tasty-bench` and `direct-sqlite`:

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

Tiers 2 and 3 evaluate candidate SQL directly against an in-memory SQLite instance via `direct-sqlite`, using SQLite-prepared statement boundaries and a per-probe timeout. It checks the
last result set’s column names and typed rows and requires trailing statements to
execute successfully.

### Search policy comparisons

```bash
cabal build bench:occam-bench --offline
bin=$(cabal list-bin bench:occam-bench --offline)
"$bin" --search-baseline 8 unlimited /tmp/search-unlimited.json +RTS -N1 -RTS
"$bin" --search-baseline 8 64 /tmp/search-calls-64.json +RTS -N1 -RTS
"$bin" --search-baseline 8 wall:20 /tmp/search-wall-20.json +RTS -N1 -RTS
```

For `--search-baseline`, the control enables statement reduction and the
treatment adds intra-statement rewrites. All search baseline modes use the shared evaluation entry point, a fresh result oracle
and one worker. The cohort includes removable and required VALUES rows,
independent and interacting literals, and both precise and globally fenced
graphs. The JSON records AB/BA order, warmups, phase metrics, physical calls
including preflight and validation, and the improving checkpoint curve.

Use `--ast-batching-baseline` to isolate independent
AST edit batching with intra-statement reduction enabled in both arms. A local
four-pair AB/BA run reduced unlimited physical calls from 4344 to 3556 (-18.1%)
with byte-identical endpoints; capped runs at 64 and 128 calls improved 11.5%
and 11.9% respectively.

Use `--column-mode-baseline` to compare column co-reduction off with atomic
bundles on explicit, implicit, star, wide, fenced, and DuckDB fixtures. A local
four-pair AB/BA run recorded 304 calls for off and 412 for atomic; atomic reduced
four of six endpoints (for example, wide explicit 162→71 B) while matching the
other two. The retired single-site mode used 664 calls with no size improvement
and has been removed.

Use `--statement-yield-baseline` for graph-free ddmin versus the current
statement reducer on 8- and 32-row scripts with interleaved noise statements.
The report includes subset and complement oracle costs, selected byte savings,
and closure projections rejected for duplicate bytes or lack of shrinkage.
Use `--statement-order-baseline` to isolate complement-first ordering while
retaining both search lanes and the normal audit.
Use `--statement-weight-baseline` to compare equal-count and byte-weighted
partitions with complement-first ordering in both arms. This comparison
includes scripts with unusually large noise statements. Ranked scheduling is now
fixed to the canonical estimated-byte, bounded-preference-4, monotonic-resume
policy; retired partition/serial/cursor/stable-tie ablation modes regressed calls
by 25–97%, while quota 2/8 differed from quota 4 by at most 2%.

To compare the fixed `ranked` reference with `byte-weighted` and `bisect`, run
`"$bin" --external-search-eval 32 /tmp/search-calls-32.json +RTS -N1 -RTS`.
Use `16`, `64`, or `unlimited` to repeat at other budgets. In a one-worker
comparison with caching enabled, always selecting `ranked` gave the same
uncapped final sizes as the former `ranked-fallback` switch on 21 black-box
workloads and 34 SQLite/DuckDB fixtures, with 1341 versus 1347 and 1073 versus
1074 calls, respectively. The native endpoints were identical at caps 32 and 64.
The black-box cohort had one larger checkpoint at each cap with `ranked`. The
largest relative increase was 66 to 77 bytes at cap 64, where another case
improved from 531 to 404 bytes. `bisect` used 717 calls on the native cohort
and left three larger endpoints, including a script with 35 instead of 3
statements in that earlier comparison.

The current `full` default uses `bisect` with semantic groups. To isolate the
search schedule with groups enabled in both arms, run
`"$bin" --statement-bisect-baseline 2 unlimited /tmp/statement-bisect.json +RTS -N1 -RTS`.
Two repetitions on 26 SQLite and DuckDB fixtures used 1,538 physical calls
with `ranked` and 970 with `bisect`. The two arms produced byte-identical
outputs and completed all audits. At 32 calls per run the same fixtures
used 810 and 726 calls, completed 36 and 42 audits out of 52 runs per arm,
and returned byte-identical checkpoints. Counts include preflight and final
validation.

In `--external-search-eval`, the 14 Boolean workloads used 1,086 calls with
`ranked` and 733 with `bisect` with identical final byte counts. On the 15
eligible SQLite and DuckDB corpus pairs, the statement-only CLI used 119 and
107 calls with byte-identical outputs. With intra-statement reduction, the
two policies used 1,639 and 1,616 calls and reached byte-identical checkpoints.
One SQLite case stopped on an inconclusive timeout in both arms, and both
checkpoints passed final validation.

The same one-worker report supplies `search_calls_by_stage`,
`calls_to_first_shrink`, and `validation_passed`. The first-shrink index
includes preflight. On all 21 workloads, ranked search and grouped bisection
used 1,321 and 862 uncapped calls with identical final byte counts. Both
validated all 21 outputs and had the same first-shrink index on all 17
workloads with an accepted shrink. The median was four calls.

| Reduction stage | Ranked | Grouped bisection |
| :--- | ---: | ---: |
| Slicing and semantic group proposals | 569 | 577 |
| Closure search | 480 | 23 |
| Unrestricted fallback | 209 | 23 |
| Statement audit | 0 | 176 |

Preflight and final validation account for the remaining 63 calls in each
arm. The ranked arm reused singleton minimality evidence from its search
and completed all audits without a separate audit stage. At the 32-call cap
the arms used 569 and 489 calls in total. Bisection
produced three smaller checkpoints, matched the other 18, and completed
13 audits versus 10 with ranked search.

For an interactive default, compare elapsed time to a useful accepted result
and accepted byte counts at matched budgets. Final size and oracle calls serve
as separate end-of-run metrics. On the 15 eligible engine and script pairs in
`benchmarks/corpus`, removing the static missing-definition filter kept the
same output sizes. Physical calls for `ranked` rose from 50 to 79 on SQLite
and from 26 to 40 on DuckDB. All pairs completed at a 32-call per-run cap.
With the filter removed, `bisect` used 69 and 38 calls on the same respective
pairs and produced the same sizes. Exact statement deletion produced byte-for-byte
identical results to `ranked` on all 15 pairs and established optimality in
858 SQLite calls and 44 DuckDB calls. In a separate DuckDB catalog-name collision
control, `ranked` shortened the output from 150 to 122 bytes in five calls
under both implementations. The oracle accepted removal of the same-name table.

Using the SQLite trace to select the earliest matching prefix found a
20-byte reproducer in a nonmonotone four-statement control. Prefix bisection
produced a 31-byte result. The earlier result took five oracle calls against
four for bisection. On the same 15 corpus pairs, both implementations returned
the same final sizes and used 119 calls with `ranked`, including at a 32-call
cap per run.

For exact statement deletion, grouping adjacent byte-identical extents reduced
the search from 262,143 masks to 18 candidates on an irreducible 18-copy script.
The external line-count predicate executed 21 times in both runs, including
preflight and final validation. Median elapsed time across three paired runs
fell from 1.739 to 0.140 seconds. A 64-copy script completed in 64 search probes
with a five-second wall-time budget. The original search reached the budget.
The same 15 eligible native corpus pairs retained byte-identical optima and
used 902 physical calls in each implementation.

On a Boolean-oracle control with 2,048 two-byte edits and a three-byte optimum,
both exact frontiers made 2,050 probes. Across three paired runs, expanding
branches on demand reduced median solver time from 1.97 seconds to 4.45 ms,
GHC allocations from 1,696 MB to 6.8 MB, and peak RTS memory in use from 852 MiB
to 6 MiB. With a 97-statement external text predicate across the six dialects,
both implementations found the same 36-byte optimum in 101 executions per
dialect. At a cap of 12 executions both reported [22, 2148] bytes and preserved
the same checkpoint. The 15 eligible native corpus pairs produced byte-identical
optima. Physical calls rose from 902 to 903, with one additional call on SQLite's
transaction fixture.

With an in-process Boolean predicate and 16,385 distinct statements, indexing
source offsets reduced median exact search time from 3.22 seconds to 74.7 ms
across three paired runs. Both implementations probed 16,386 candidates and
found the same optimum. With 4,097 statements, the corresponding times were
160 ms and 21 ms. Search timings start after parsing. The external-oracle
controls across six dialects and all 15 eligible native corpus pairs produced
the same outputs, physical call counts, and reported bounds in both versions.

On an external text predicate with 18 identical extents interleaved with
heavier separators, canonical subsequences reduced search probes from 262,144
to 19 and elapsed time from 1.98 to 0.18 seconds. Caching kept physical calls
at 22 in each run, including preflight and final validation. With caching
disabled on a six-copy control, physical calls fell from 67 to 10. The
64-copy control completed in 65 probes within a five-second budget that the
previous search reached. The six-dialect comparison preserved the optimum
and interruption interval, and the 15 eligible native corpus pairs had
identical outputs and physical calls. On a separate all-distinct
16,001-statement control with five physical calls, median elapsed time across
three paired runs rose from 93 to 102 ms.

Separate ablations with `ranked` held fixed support semantic groups and prefix
search in the default pipeline. Disabling groups increased native calls from
1073 to 1215 and gave five larger checkpoints at cap 32. Disabling prefix
search increased black-box calls from 1341 to 1397. At cap 32, one ClickHouse
case grew from 5 to 37 statements and five black-box workloads got smaller.
In the native cohort with traces hidden, disabling prefix search instead
reduced uncapped calls from 2817 to 2726 with the same final sizes. Disabling
rejection certificates when traces were available increased uncapped calls
from 1073 to 2818 with the same final sizes.

A separate `ranked` ablation disabled lane preference and singleton resumption
together. It increased uncapped black-box calls from 1341 to 2746 for the same
final sizes. At cap 32 it also produced three larger native checkpoints.
`--statement-order ranked` uses both scheduling rules.

`--group-proposals-baseline` and `--group-proposals-noloc-baseline` exercise
noncontiguous dependency and transaction proposals. A local projection-on/off
comparison reduced tx-noop-block calls from 160 to 24 (precise) and 156 to 24
(fenced), and savepoint-mix calls from 132 to 28, with identical endpoints. In
no-location mode at cap 64, projection improved the tx-noop checkpoint from
461 to 77 B. One FK-wrapper fixture regressed by eight calls, so the projection
is retained for its substantial transaction-heavy benefit.

Use `--worker-baseline` with `+RTS -N4 -RTS` and the same CPU affinity for
both arms to compare one and four ordered workers on
SQLite. Each worker gets a fresh in-memory database. Include speculative
starts and cancellations when comparing physical calls.

The call cap includes a reserve for two final checks. A run that hits a
configured cap retains its status and checkpoint. Successful final checks
and agreement with the reference result are required in every recorded arm,
while completed runs also require a confirmed statement audit. Endpoint
quality and timing comparisons should report capped runs separately.

### Follow-up measurements

The atomic CTE census looked for one nonrecursive CTE with a plain `SELECT *`
from a single relation, referenced directly by the outer `SELECT`. Among 80
original scripts and 427 statement units, a broader token screen found one
occurrence inside a recursive `WITH`. The AST check found zero eligible
statements. Historical scripts were inspected by the frontend.

The nine regular corpus scripts were reduced with intra-statement edits and
one worker under the SQLite and DuckDB result contracts. Fifteen pairs passed
preflight and their last checkpoint passed both final validations. The census
found zero matches across 180 accepted checkpoint events and all final
checkpoints. One SQLite run stopped on an inconclusive timed-out candidate.
The checkpoint again passed both final validations on a retry with a
ten-second per-candidate timeout.

The two native controls gave the same results on both engines. The existing
CTE body promotion took the plain projection from 116 to 88 bytes, matching
the atomic trial. The control with an outer projection and filter reached 122
bytes with the existing pipeline and 94 bytes after the atomic trial. Removing
`WITH` alone was rejected. Replacing the reference alone preserved the result
and the byte count. The production decision to revisit the rule depends on
finding such a gain in a representative workload.

For `searchExactFromIncumbent`, a deterministic Boolean control with 128
unit-weight edits placed the sole accepted pair last among candidates of its
cost. Reusing that already accepted mask reduced exact search from 8,257 to
129 probes. An accepted three-edit seed still required 8,257 probes to prove
the minimum. At a 32-execution cap, the cold and seeded runs returned accepted
costs of 128 and 3. With eight powers-of-two weights and a known optimal seed,
the counts were 129 and 128. These counts cover search calls under the same
predicate and original edit domain, with both seeds already accepted.

Whole-candidate verdicts can also carry across phases through the same
`OraclePool`. In three eight-statement Boolean controls parsed under each of
the six dialects, cold exact search consumed 6, 34, and 255 physical
executions. With the pool from an already-requested `full` run, the exact
phase consumed 4, 26, and 224. The earlier runs cost 6, 29, and 31. On the
irreducible control, an initial exact search spent 25 executions before its
node limit. A second exact search in that pool required 230 more to prove
the same optimum. A fresh exact search required 255. These synthetic
measurements exclude the original preflight and final validation and use
byte-exact cached verdicts under one deterministic predicate.

### Paired order-sensitivity witness

```bash
cabal build exe:occam
python3 benchmarks/order_sensitivity/run.py "$(cabal list-bin exe:occam)" "$(mktemp -d)/paired"
```

This opt-in companion to `--external-search-eval` asks a different question:
can a legal input permutation change the checkpoint when **every deletion
mask** has the same cost and oracle answer? Two tiny scripts permute eight
equal-sized integer updates. The external predicate starts a fresh SQLite
database with `a.x = 0` and accepts only one integer row equal to 1.
Occam parses the scripts as PostgreSQL; the updates also run in SQLite,
which is the only database the predicate actually executes.

The runner verifies all 256 pairs by statement ID, measuring actual bytes and
typed SQLite results. It computes the 27-byte minimum in this finite deletion
domain independently of Occam. Then it runs default search and the existing
`ranked` option for both inputs, with one worker, statement deletion only,
and a 24-physical-call cap. The cap includes baseline and validation.
The report keeps the SQL checkpoints, CLI statistics, and independently logged
oracle calls; it checks verdicts and work accounting, not a fixed winner.

On Occam `c7f4d10` with SQLite 3.53.1, default search returned 108 and 216 bytes in 10 and
14 calls respectively, **before** reaching the cap. Ranked found 27 bytes in
both orders, in 8 calls each. This is an existence witness for order sensitivity,
not a corpus-wide recommendation or a claim that ranked always finds the
optimum. Wall times include external process startup; use byte sizes and call
counts for this comparison.

### Resuming exact search from disk

Run `cabal run bench:occam-bench -- --resume-eval /tmp/resume.json`.
The benchmark interrupts by oracle-call budget, writes a versioned snapshot
of settled verdicts after the interruption, and loads it into a new pool
after checking the declared oracle/reset identity and exact original bytes.
It restarts exact search from the original deletion domain and performs a
fresh preflight and two final validations for each run.

| Workload | Interrupted search calls | Resumed search calls | Uninterrupted search calls | Interrupted byte bounds | Final bytes |
| :--- | ---: | ---: | ---: | :--- | ---: |
| Irreducible Boolean control | 25 | 230 | 255 | 29–95 | 95 |
| SQLite aggregate | 8 | 20 | 28 | 51–134 | 106 |

Both resumed runs reproduced the uninterrupted output byte-for-byte and
proved the same final bounds. The two-session total repeats three oracle
calls for preflight and validation. The JSON snapshots occupied 2,475 and
1,267 bytes. This prototype covers orderly budget interruption and repeats
the local optimizer work when replaying the search in a new pool.

### Distributed literal batching by write target

With intra-statement reduction enabled, compare the CLI against commit
`a1a408b` on the nine corpus scripts under SQLite and DuckDB. Fifteen pairs
passed preflight. Trying each whole distributed batch and its two halves
gave the same counts and outputs as recursive subdivision at the 32- and
64-call caps and without a call cap. It also matched the recursive policy
on the 14 fixtures in `--distributed-literal-batch-baseline` at both caps.

Grouping by write target and deferring mixed-target batches reduced total
calls from 1,616 to 1,600 and distributed batch calls from 62 to 46. All 15
pairs had byte-identical final checkpoints. One SQLite input reached a
candidate timeout in each build and passed final validation at its last
checkpoint. At 32 calls per run the corpus checkpoints were identical. At
64 calls the two engines each produced a smaller checkpoint on
`06_views_and_aggregates.sql`, with the other 13 checkpoints identical. On
the 14 batch fixtures at cap 64, two paired runs used 1,526 calls per policy.
The typed DuckDB insert fixture reached 1,311 bytes with deferred mixed
batches and 1,549 bytes with the previous policy. The other sizes matched.

A Boolean control requires replacing literals in writes to two different
tables together. The mixed-target pass reaches the same 98-byte result as
the earlier policy. Grouping solely within each target leaves 104 bytes.

### Aggressive expression deferral

Compare against commit `20c611c` on the same 15 corpus pairs. Ordering
expression edits by bytes saved within each statement and tier raised
uncapped physical calls from 1,600 to 1,613 with byte-identical outputs.
The largest capped regression was 691 to 731 bytes at 64 calls.

The current schedule tries expression unwrapping during the ordinary sweep
and reserves aggressive replacements for the first deferred pass. Uncapped
calls fell from 1,600 to 1,506, including a drop from 337 to 243 expression
calls. On the 14 completed runs, calls fell from 1,200 to 1,120. The SQLite
CTE fixture stopped on an inconclusive probe in both arms and validated its
checkpoint. All 15 uncapped checkpoints were byte-identical. At 32 and 64
calls the new schedule produced two and five smaller corpus checkpoints,
respectively, and matched the other checkpoints. Across two repetitions
of the 14 distributed literal fixtures at cap 64, calls fell from 1,526 to
1,506. The typed DuckDB insert checkpoint fell from 1,311 to 1,199 bytes and
the other fixture sizes matched.

### Ablating individual semantic barriers

Run `cabal run bench:occam-bench -- --barrier-proposal-eval /tmp/barriers.json`.
The benchmark holds the trailing slice anchor fixed and compares the
conservative graph, the graph with all declared global barriers removed,
and graphs with one declared barrier removed at a time. Across 71 scripts,
383 statements, and 19 cases with global fences, five individual removals
produced byte-distinct smaller slices in four scripts. Two removals were
unknown session effects, and one each was unknown DDL, an unknown statement,
and an unsupported expression. This portion measures static candidates.

On the 21 deterministic oracle controls, the three policies generated 18
unique shrinking case/candidate pairs in total. Every candidate produced
by dropping an individual barrier also appeared under one of the two
baselines. The runnable controls leave the novel corpus slices unvalidated.

### Native preflight and transaction certificates

Compare `--strategy exact --result-oracle` with one worker, caching enabled,
and statement deletion only. The counts include preflight and both fresh
final validations.

| Fixture | Engine | Previous calls | Current calls | Optimal bytes |
| :--- | :--- | ---: | ---: | ---: |
| 64 mismatching literal queries and one matching query | SQLite | 68 | 4 | 277 |
| Same literal queries | DuckDB | 68 | 4 | 277 |
| Byte-aligned rejected prefix with trailing comment | SQLite | 5 | 4 | 84 |
| Savepoint control with eight unrelated tables | SQLite | 36 | 16 | 96 |
| `02_transaction_savepoint_churn.sql` | SQLite | 663 | 630 | 1000 |

The nine eligible SQLite corpus runs used 859 calls before and 826 after the
change. The six eligible DuckDB runs used 44 calls in each build. All 15
pairs returned byte-identical optima and passed both validations. Per-run
caps of 8 and 32 calls also returned identical corpus checkpoints. Every
reported interval contained the corresponding uncapped optimum. The literal
control reached the certified 277-byte optimum under the 8-call cap on both
engines. The previous interval at that cap was [20, 1611] bytes.

### Result semantics and dependency slicing baseline

Build in the pinned development environment and run the benchmark directly to
control RTS options and CPU affinity. Pin `OCCAM_DUCKDB_LIB` to the library of the
DuckDB build being measured. Use an available, otherwise idle CPU for `<cpu>`.

```bash
cabal build bench:occam-bench --offline
bin=$(cabal list-bin bench:occam-bench --offline)
OCCAM_DUCKDB_LIB=/path/to/libduckdb.so \
  taskset -c <cpu> "$bin" --result-baseline 12 /tmp/occam-result-baseline.json +RTS -N1 -RTS
```

- A seeds the slice from the last frontend statement. B uses the engine’s last
  result statement when the ordinal and count align. Both use the same tracking,
  oracle, parser, reducer settings, evaluation entry point, and audit policy.
- The runner warms both arms once per case and alternates AB/BA in adjacent
  pairs. It runs one job with caching enabled, a 5-second per-probe timeout, a
  60-second per-arm budget, and a cap of 256 physical oracle executions per arm
  including preflight and final validation. Each arm starts with fresh
  evaluation state and checkpoint. JSON retains all measured runs in execution
  order, plus warmups and failures.
- Fixtures fix the expected result in separate SQL and exercise a result before
  trailing DDL, rolled-back writes, an opaque aggregate fence, a DuckDB
  intermediate result with an unsupported type, and an empty DuckDB final
  result. Controls must reject a result change and a failed trailing statement.
  Both arms must complete, shrink the script, confirm statement minimality,
  pass two fresh final oracle executions, and match the reference SQL result.
  A timeout or oracle error fails the baseline. A missing DuckDB library fails
  fixture setup.
- Compare final bytes and statements and reduction attempts and physical
  database observations per case. For timing, report the median of within-pair
  B/A ratios per case and retain the raw ratios. Keep warmups and unsuccessful
  pairs out of the timing estimate. The JSON has phase timings, cost
  attribution, and an attempt curve for each run. Record the source revision
  and local diff, executable and DuckDB library digests, machine, and CPU
  affinity alongside it when comparing runs across builds.

#### Reference run

One local run used an Intel i7-7700HQ pinned to logical CPU 2, GHC 9.10.3
with the project’s `-O2` settings, DuckDB 1.5.5, and `+RTS -N1`. The
benchmark binary SHA-256 was
`bd974d770ab1da28de610a2314f5e0da381c6f21c0a110cefd22c6bc0b95c83a`.
All 120 measured arms and 10 warmups completed and passed the audit, two final
oracle checks, and reference-result check. A and B produced byte-identical
SQL in every pair. Reduction attempts and physical database observations
were equal within each arm in this run, excluding preflight and validation.

| Fixture | Final bytes / statements | Reduction attempts A → B | Total wall B/A, median (range) |
| :--- | ---: | ---: | ---: |
| SQLite trailing DDL | 21 / 1 | 5 → 3 | 0.75 (0.56–1.16) |
| SQLite savepoint | 86 / 3 | 30 → 30 | 0.99 (0.58–1.66) |
| SQLite opaque aggregate | 97 / 3 | 11 → 11 | 0.96 (0.66–1.36) |
| DuckDB trailing DDL | 21 / 1 | 5 → 4 | 0.90 (0.85–1.02) |
| DuckDB empty result | 33 / 1 | 5 → 3 | 0.73 (0.64–0.86) |

The call counts are stable across repetitions. The elapsed ratios describe
this machine and these fixtures.

#### Notes & Limitations

- The count-mismatch fallback is tested by feeding mismatched counts and invalid ordinals to the reducer and comparing its search trace with A; the timed corpus uses actual engine observations with matching statement counts. The validated contract is the last result set (including row order and column names).
- The legacy `reduction-audit-validation` and `reduction-duckdb-validation` timings validate the SQL returned by their audit, but measure a direct reducer/audit probe with one final oracle call. Use `--result-baseline` to measure the shared evaluation path.
- Remaining measurement gaps: naturally mismatched engine/frontend fixtures, larger inputs, and isolating native DuckDB setup overhead.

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

## Stateful static-slice audit (SQLite)

Use the normal Occam CLI and the chosen SQLite baseline, with no extra
dependencies. Every input runs in a fresh database, and the tool compares the
original against the exact backward slice, including the first failing
statement and its diagnostic. The starting fixtures exercise view/trigger and
stored-view/DDL transitions with main/TEMP names and transaction close/rollback.
This is a local discovery aid, not part of the default test gate.

```sh
python3 benchmarks/stateful_slices/run.py --occam "$(cabal list-bin exe:occam)" \
  --sqlite /path/to/sqlite3 --budget 240 --seed 7 > round-7.json
python3 benchmarks/stateful_slices/run.py --occam "$(cabal list-bin exe:occam)" \
  --sqlite /path/to/sqlite3 --budget 240 --seed 19 \
  --previous round-7.json > round-19.json
```

Read the coverage, actual cuts, no-cut and inconclusive counts separately.
A difference is in the static graph, not a claim that the final reducer's
runtime oracle accepted a bad output. The tool groups matching
family/failing-step/diagnostic signatures and tries bounded statement
deletions. Treat these as leads, not confirmed common causes. Keep one small
native regression per actionable cause; leave data-dependent enforcement
to the runtime oracle instead of reproducing DBMS state logic here.

Start with a fixed budget. After two differently sampled rounds cover the
relevant transition strata without new actionable causes, stop expanding
those fixtures. Repeat only for new changes or a new independently motivated
family. A no-cut or inconclusive script is not evidence of equivalence.

## Unit & Contract Tests

```bash
# Full Haskell test, lint, harness, and proof suites:
make check

# Crash oracle & harness contract tests:
make harness-check
```
