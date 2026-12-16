"""Budgeted discovery of static-slice drift on the pinned SQLite executable."""

import argparse
import hashlib
import json
import os
import random
import re
import subprocess
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from itertools import product
from pathlib import Path
from time import monotonic

# Use the real frontend/graph, not an independent parser or binder. Match
# source offsets too so missing/split statements do not become false witnesses.
NODE = re.compile(rb'^  s(\d+) \[label="#\d+ \[(\d+),', re.MULTILINE)
ERROR_LINE = re.compile(rb" near line (\d+):")


def cases():
    operations = {
        "insert": "INSERT INTO {v} VALUES(1,2);",
        "replace": "REPLACE INTO {v} VALUES(1,2);",
        "update-a": "UPDATE {v} SET a=9;",
        "update-b": "UPDATE {v} SET b=9;",
        "delete": "DELETE FROM {v};",
        "upsert": "INSERT INTO {v} VALUES(1,2) ON CONFLICT DO NOTHING;",
    }
    events = ("INSERT", "UPDATE OF a", "UPDATE OF b", "DELETE")
    for ns, event, history, shadow, mutation, observe in product(
        ("main", "temp"),
        events,
        ("keep", "drop", "rollback", "commit", "savepoint"),
        (False, True),
        operations,
        (False, True),
    ):
        v = f"{ns}.v"
        temp = "TEMP " if ns == "temp" else ""
        other = "TEMP " if not temp else ""
        setup = ["CREATE TABLE t(a INT,b INT);", "CREATE TABLE log(a INT);"]
        if shadow:
            setup.append(f"CREATE {other}TABLE v(a INT,b INT);")
        setup += [
            f"CREATE {temp}VIEW {v} AS SELECT a,b FROM main.t;",
            f"CREATE {temp}TRIGGER tr INSTEAD OF {event} ON {v} BEGIN INSERT INTO log VALUES(7); END;",
        ]
        change = transaction(f"DROP TRIGGER {ns}.tr;", history)
        root = "SELECT a FROM log ORDER BY a;" if observe else "SELECT 42;"
        yield ("view-write", ns, history), steps(setup, change, operations[mutation].format(v=v), root)

    for reader, history, edit, observe in product(
        ("unused-b", "direct-b", "nested"),
        ("keep", "drop", "rollback", "commit", "savepoint"),
        ("DROP COLUMN b", "RENAME COLUMN b TO z"),
        (False, True),
    ):
        fields = "a" if reader == "unused-b" else "a,b"
        setup = [
            "CREATE TABLE t(a INT,b INT);",
            "INSERT INTO t VALUES(1,2);",
            f"CREATE VIEW main.v AS SELECT {fields} FROM main.t;",
        ]
        if reader == "nested":
            setup.append("CREATE VIEW outer_v AS SELECT a FROM main.v;")
        change = transaction("DROP VIEW main.v;", history)
        root = "SELECT a FROM main.t ORDER BY a;" if observe else "SELECT 42;"
        yield ("view-ddl", reader, history), steps(setup, change, f"ALTER TABLE main.t {edit};", root)


def transaction(sql, kind):
    return {
        "keep": (),
        "drop": (sql,),
        "rollback": ("BEGIN;", sql, "ROLLBACK;"),
        "commit": ("BEGIN;", sql, "COMMIT;"),
        "savepoint": ("SAVEPOINT s;", sql, "ROLLBACK TO s;", "RELEASE s;"),
    }[kind]


def steps(setup, change, mutation, root):
    return tuple(
        [(f"setup-{n}", sql) for n, sql in enumerate(setup)]
        + [(f"transition-{n}", sql) for n, sql in enumerate(change)]
        + [("mutation", mutation), ("root", root)]
    )


def run(command, sql=b""):
    return subprocess.run(command, input=sql, capture_output=True, timeout=8, check=False)


def sql_bytes(rows):
    return b"".join(sql.encode() + b"\n" for _, sql in rows)


def native(binary, rows):
    p = run([binary, "-init", os.devnull, "-batch", "-bail", "-noheader", "-quote", ":memory:"], sql_bytes(rows))
    if p.returncode == 0:
        return (p.stdout.decode(), "", "")
    headline, *_ = p.stderr.splitlines() or [b""]
    line = ERROR_LINE.search(headline)
    if p.returncode != 1 or not line or not 1 <= int(line[1]) <= len(rows):
        raise ValueError("native failure without a fixture statement ID")
    return (p.stdout.decode(), rows[int(line[1]) - 1][0], ERROR_LINE.sub(b":", headline).decode())


def retained(occam, rows):
    sql = sql_bytes(rows)
    p = run([occam, "--dialect", "sqlite", "--dump-deps", "full", "--root", str(len(rows)), "-"], sql)
    nodes = [(int(n), int(byte)) for n, byte in NODE.findall(p.stdout)]
    offsets = [0] + [m.end() for m in re.finditer(b"\n", sql)]
    if (
        p.returncode != 0 or not nodes or nodes[-1][0] != len(rows)
        or any(not 1 <= n <= len(rows) or offsets[n - 1] != byte for n, byte in nodes)
    ):
        raise ValueError("unrecognized statement boundaries or dependency graph")
    return tuple(rows[n - 1] for n, _ in nodes)


def compare(occam, sqlite, rows):
    try:
        base = native(sqlite, rows)
        if base[1].startswith("setup-"):
            return "invalid-setup", None
        chosen = retained(occam, rows)
        if chosen == rows:
            return "no-cut", None
        cut = native(sqlite, chosen)
    except (ValueError, subprocess.TimeoutExpired):
        return "inconclusive", None
    return ("equal", None) if base == cut else ("difference", (base, cut, chosen))


def signature(base, cut):
    # A triage bucket, not a proof that two scripts have the same root cause.
    return (base[1:], cut[1:])


def shrink(rows, detail, check):
    expected = detail[:2]
    for _ in range(2):
        for step in rows[:-1]:
            trial = tuple(x for x in rows if x != step)
            status, smaller = check(trial)
            if status == "difference" and smaller[:2] == expected:
                rows, detail = trial, smaller
    return rows, detail


def samples(groups, limit, seed):
    rng = random.Random(seed)
    pending = list(groups.values())
    for group in pending:
        rng.shuffle(group)
    rng.shuffle(pending)
    while limit and any(pending):
        for group in pending:
            if group and limit:
                limit -= 1
                yield group.pop()


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--occam", required=True, help="built Occam executable")
    ap.add_argument("--sqlite", default="sqlite3", help="pinned sqlite3 executable")
    ap.add_argument("--family", choices=("view-write", "view-ddl"))
    ap.add_argument("--budget", type=int, default=240, help="maximum scripts before shrinking")
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--workers", type=int, choices=range(1, 5), default=3)
    ap.add_argument("--previous", type=Path, action="append", default=[], help="prior same-engine JSON report (repeatable)")
    args = ap.parse_args()
    if args.budget < 1:
        ap.error("--budget must be positive")
    occam = str(Path(args.occam).resolve(strict=True))
    version = subprocess.check_output([args.sqlite, "--version"], text=True).strip()
    prior = [json.loads(path.read_text()) for path in args.previous]
    if any(report["sqlite"] != version for report in prior):
        ap.error("a previous report used a different SQLite build")
    previous = {cluster["id"] for report in prior for cluster in report["clusters"]}
    groups = defaultdict(list)
    for group, rows in cases():
        if args.family is None or group[0] == args.family:
            groups[group].append((group, rows))
    count = sum(map(len, groups.values()))
    selected = list(samples(groups, args.budget, args.seed))
    def check(rows):
        return compare(occam, args.sqlite, rows)

    found, outcome, coverage = defaultdict(list), Counter(), Counter()
    start = monotonic()
    with ThreadPoolExecutor(max_workers=args.workers) as pool:
        for (group, rows), (status, detail) in zip(selected, pool.map(check, (r for _, r in selected))):
            outcome[status] += 1
            coverage["/".join(group)] += 1
            if status == "difference":
                found[(group[0], *signature(*detail[:2]))].append((rows, detail))
    sample_seconds = round(monotonic() - start, 3)
    shrink_start = monotonic()
    clusters = []
    for evidence, matches in sorted(found.items()):
        cid = hashlib.sha256(json.dumps(evidence).encode()).hexdigest()[:16]
        smallest = min(matches, key=lambda candidate: len(candidate[0]))
        rows, (base, cut, chosen) = shrink(*smallest, check)
        clusters.append({
            "id": cid, "new": cid not in previous, "family": evidence[0],
            "frequency": len(matches), "original": base, "slice": cut,
            "steps": [{"id": step, "sql": sql} for step, sql in rows],
            "retained_steps": [step for step, _ in chosen],
        })
    print(json.dumps({
        "sqlite": version, "occam_sha256": hashlib.sha256(Path(occam).read_bytes()).hexdigest(),
        "seed": args.seed, "available": count, "selected": len(selected),
        "sample_seconds": sample_seconds, "shrink_seconds": round(monotonic() - shrink_start, 3),
        "coverage": dict(coverage),
        "outcomes": dict(outcome), "clusters": clusters,
    }, indent=2))


if __name__ == "__main__":
    main()
