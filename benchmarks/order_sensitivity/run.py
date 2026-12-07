"""Prove and replay a paired-order control against the Occam CLI."""

import argparse
import hashlib
import json
import re
import shlex
import sqlite3
import subprocess
import sys
import time
from contextlib import closing
from pathlib import Path

FIXTURES = Path(__file__).resolve().parent
TAG = re.compile(rb"/\*(\d\d)\*/")
SETUP = "CREATE TABLE a(x INT); INSERT INTO a VALUES(0);\n"
EXPECTED = (("int", 1),)


def answer(sql):
    """Run each input in a fresh SQLite database; include storage types."""
    with closing(sqlite3.connect(":memory:")) as db:
        db.executescript(SETUP + sql.decode("utf-8"))
        return tuple((type(x).__name__, x) for (x,) in db.execute("SELECT x FROM a"))


def digest(data):
    return hashlib.sha256(data).hexdigest()


def oracle(log):
    sql = sys.stdin.buffer.read()
    try:
        accepted = answer(sql) == EXPECTED
    except (sqlite3.Error, UnicodeError):
        accepted = False
    with log.open("a", encoding="utf-8") as out:
        print(json.dumps({
            "ids": [tag.decode("ascii") for tag in TAG.findall(sql)],
            "bytes": len(sql),
            "sha256": digest(sql),
            "accepted": accepted,
        }), file=out)
    return 0 if accepted else 1


def require(condition, message):
    if not condition:
        raise SystemExit(message)


def paired_masks(inputs):
    """Pair candidates by statement identity, never by ordinal in the permutation."""
    variants = {}
    for name, sql in inputs.items():
        lines = [(int(TAG.search(line)[1]), line) for line in sql.splitlines(keepends=True)]
        require(len(lines) == 8 and {tag for tag, _ in lines} == set(range(8)),
                f"{name}: expected each statement ID 00 through 07 exactly once")
        variants[name] = lines

    ordered, permuted = variants["ordered"], variants["permuted"]
    require(ordered != permuted and dict(ordered) == dict(permuted),
            "expected two distinct permutations of byte-identical statements")

    candidates = {name: [] for name in variants}
    accepted_sizes = []
    for mask in range(1 << len(ordered)):
        a, b = (b"".join(line for tag, line in order if mask & (1 << tag))
                for order in (ordered, permuted))
        observed = answer(a)
        require(len(a) == len(b) and observed == answer(b),
                f"mask {mask:#04x} does not preserve byte cost and typed SQLite result")
        candidates["ordered"].append(a)
        candidates["permuted"].append(b)
        if observed == EXPECTED:
            accepted_sizes.append(len(a))

    require(answer(inputs["ordered"]) == EXPECTED, "original is not accepted")
    return candidates, min(accepted_sizes)


def run_arm(binary, output, name, sql, candidates, budget, policy, options):
    case = output / f"{policy}-{name}"
    case.mkdir()
    trace = case / "oracle.jsonl"
    report = case / "stats.json"
    args = [
        str(binary), "-", "--dialect", "postgresql", "--jobs", "1", "--timeout", "4",
        "--max-oracle-executions", str(budget), "--stats", str(report),
        "--oracle", shlex.join([sys.executable, str(Path(__file__).resolve()), "--oracle", str(trace)]),
        *options, "+RTS", "-N1", "-RTS",
    ]
    (case / "args.json").write_text(json.dumps(args) + "\n", encoding="utf-8")
    started = time.perf_counter()
    result = subprocess.run(args, input=sql, capture_output=True, timeout=30)
    elapsed = time.perf_counter() - started
    (case / "output.sql").write_bytes(result.stdout)
    (case / "stderr.txt").write_bytes(result.stderr)
    (case / "exit-status.txt").write_text(f"{result.returncode}\n", encoding="utf-8")

    prefix = f"{policy}/{name}"
    require(result.returncode in (0, 124), f"{prefix}: unexpected exit {result.returncode}; see {case}")
    stats = json.loads(report.read_text(encoding="utf-8"))
    metrics = stats["evaluation_metrics"]
    calls = [json.loads(line) for line in trace.read_text(encoding="utf-8").splitlines()]
    require(3 <= len(calls) == stats["oracle_executions"] <= budget,
            f"{prefix}: physical oracle calls disagree with statistics or exceed cap")
    require(
        metrics["evaluation_validation_passed"]
        and metrics["evaluation_validation_observations"] == 2
        and calls[0]["accepted"] and calls[0]["sha256"] == digest(sql)
        and all(c["accepted"] and c["sha256"] == digest(result.stdout) for c in calls[-2:]),
        f"{prefix}: missing accepted baseline or two fresh validations of the actual output",
    )
    require(result.stdout in candidates and answer(result.stdout) == EXPECTED,
            f"{prefix}: output is not an accepted whole-statement mask of this input")
    return {
        "policy": policy,
        "statement_order": stats["reduction_settings"]["statement_order"],
        "input": name,
        "checkpoint_bytes": len(result.stdout),
        "physical_calls": len(calls),
        "status": metrics["evaluation_status"],
        "wall_seconds": elapsed,
    }


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("occam", type=Path, help="already built Occam executable")
    cli.add_argument("output", type=Path, help="new directory for reports and raw traces")
    cli.add_argument("--calls", type=int, default=24, help="maximum physical calls per arm (default: 24)")
    args = cli.parse_args()
    if args.calls < 4:
        cli.error("--calls requires at least four calls to reserve baseline and validation")

    binary = args.occam.resolve(strict=True)
    output = args.output.resolve()
    output.mkdir(parents=True)
    inputs = {name: (FIXTURES / f"{name}.sql").read_bytes() for name in ("ordered", "permuted")}
    candidates, minimum = paired_masks(inputs)
    summary = {
        "paired_masks": len(candidates["ordered"]),
        "minimum_bytes": minimum,
        "oracle_call_cap": args.calls,
        "sqlite_version": sqlite3.sqlite_version,
        "arms": [],
    }
    print(f"{summary['paired_masks']} equal masks; exact optimum {minimum} bytes; "
          f"SQLite {sqlite3.sqlite_version}")
    for policy, opts in (("default", []), ("ranked", ["--statement-order", "ranked"])):
        for name, sql in inputs.items():
            arm = run_arm(binary, output, name, sql, candidates[name], args.calls, policy, opts)
            summary["arms"].append(arm)
            print(f"{policy:7} {name:8} {arm['checkpoint_bytes']:3} bytes, "
                  f"{arm['physical_calls']:2} calls, {arm['status']}, {arm['wall_seconds']:.3f}s")
    (output / "summary.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    if len(sys.argv) == 3 and sys.argv[1] == "--oracle":
        raise SystemExit(oracle(Path(sys.argv[2])))
    raise SystemExit(main())
