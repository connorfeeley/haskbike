#!/usr/bin/env python3
"""Correlate haskbike k6 results with pg_stat_statements deltas.

Reads a run directory produced by `just bench-server`, which contains:
  - <scenario>.ndjson         : k6 raw event stream (--out json=...)
  - <scenario>.json           : k6 summary export
  - pg_stat_statements.before.csv
  - pg_stat_statements.after_<scenario>.csv

Outputs a single per-scenario report:
  - per-endpoint p50/p95/p99 + request count from k6 events
  - top SQL queries by total_exec_time delta from pg_stat_statements

Usage:
  python3 scripts/correlate-bench.py bench-results/<timestamp>
"""

from __future__ import annotations

import csv
import json
import math
import os
import sys
from collections import defaultdict
from pathlib import Path
from typing import Dict, Iterable, List, Tuple


SCENARIOS = ["smoke", "steady", "burst"]


def percentile(values: List[float], pct: float) -> float:
    if not values:
        return float("nan")
    s = sorted(values)
    if len(s) == 1:
        return s[0]
    k = (len(s) - 1) * (pct / 100.0)
    lo = math.floor(k)
    hi = math.ceil(k)
    if lo == hi:
        return s[int(k)]
    return s[lo] + (s[hi] - s[lo]) * (k - lo)


def aggregate_k6_ndjson(path: Path) -> Dict[str, Dict[str, float]]:
    """Return {endpoint_tag: {count, p50, p95, p99, errors}}."""
    durations: Dict[str, List[float]] = defaultdict(list)
    errors: Dict[str, int] = defaultdict(int)

    with path.open() as f:
        for line in f:
            try:
                rec = json.loads(line)
            except json.JSONDecodeError:
                continue
            if rec.get("type") != "Point":
                continue
            metric = rec.get("metric")
            data = rec.get("data") or {}
            tags = data.get("tags") or {}
            ep = tags.get("endpoint") or "<untagged>"
            if metric == "http_req_duration":
                durations[ep].append(float(data["value"]))
            elif metric == "http_req_failed":
                if float(data.get("value", 0)) > 0.5:
                    errors[ep] += 1

    summary: Dict[str, Dict[str, float]] = {}
    for ep, vals in durations.items():
        summary[ep] = {
            "count": len(vals),
            "p50": percentile(vals, 50),
            "p95": percentile(vals, 95),
            "p99": percentile(vals, 99),
            "errors": errors.get(ep, 0),
        }
    return summary


def load_pg_stats(path: Path) -> Dict[str, Dict[str, float]]:
    """Return {queryid: {calls, total_exec_time, mean_exec_time, rows, query, ...}}."""
    out: Dict[str, Dict[str, float]] = {}
    if not path.exists():
        return out
    with path.open() as f:
        reader = csv.DictReader(f)
        for row in reader:
            qid = row.get("queryid", "")
            try:
                out[qid] = {
                    "calls": float(row.get("calls", 0) or 0),
                    "total_exec_time": float(row.get("total_exec_time", 0) or 0),
                    "mean_exec_time": float(row.get("mean_exec_time", 0) or 0),
                    "rows": float(row.get("rows", 0) or 0),
                    "shared_blks_hit": float(row.get("shared_blks_hit", 0) or 0),
                    "shared_blks_read": float(row.get("shared_blks_read", 0) or 0),
                    "query": row.get("query", "") or "",
                }
            except ValueError:
                continue
    return out


def diff_pg_stats(
    before: Dict[str, Dict[str, float]],
    after: Dict[str, Dict[str, float]],
) -> List[Dict[str, float]]:
    """Return list of {queryid, calls_delta, total_exec_time_delta, mean, query}, sorted by total_exec_time_delta DESC."""
    out: List[Dict[str, float]] = []
    seen = set()
    for qid, a in after.items():
        b = before.get(qid, {})
        calls_d = a["calls"] - b.get("calls", 0)
        time_d = a["total_exec_time"] - b.get("total_exec_time", 0)
        rows_d = a["rows"] - b.get("rows", 0)
        if calls_d <= 0 and time_d <= 0:
            continue
        out.append({
            "queryid": qid,
            "calls_delta": calls_d,
            "total_exec_time_delta_ms": time_d,
            "mean_exec_time_ms": (time_d / calls_d) if calls_d > 0 else 0.0,
            "rows_delta": rows_d,
            "query": a["query"],
        })
        seen.add(qid)
    out.sort(key=lambda r: r["total_exec_time_delta_ms"], reverse=True)
    return out


def fmt_ms(x: float) -> str:
    if math.isnan(x):
        return "  -"
    return f"{x:8.2f}"


def render_endpoint_table(summary: Dict[str, Dict[str, float]]) -> str:
    if not summary:
        return "  (no http_req_duration events)\n"
    rows = sorted(summary.items(), key=lambda kv: kv[1]["p95"], reverse=True)
    out = []
    out.append(f"  {'endpoint':<40s} {'count':>7s} {'p50ms':>9s} {'p95ms':>9s} {'p99ms':>9s} {'errors':>7s}")
    out.append("  " + "-" * 84)
    for ep, s in rows:
        out.append(
            f"  {ep:<40s} {int(s['count']):>7d} "
            f"{fmt_ms(s['p50'])} {fmt_ms(s['p95'])} {fmt_ms(s['p99'])} "
            f"{int(s['errors']):>7d}"
        )
    return "\n".join(out) + "\n"


def render_pg_table(deltas: List[Dict[str, float]], top_n: int = 15) -> str:
    if not deltas:
        return "  (no pg_stat_statements deltas; ensure extension is enabled)\n"
    out = []
    out.append(f"  {'calls':>7s} {'total_ms':>10s} {'mean_ms':>9s} {'rows':>8s}  query")
    out.append("  " + "-" * 100)
    for d in deltas[:top_n]:
        q = (d["query"] or "").replace("\n", " ").replace("\r", " ")
        if len(q) > 90:
            q = q[:87] + "..."
        out.append(
            f"  {int(d['calls_delta']):>7d} "
            f"{d['total_exec_time_delta_ms']:>10.1f} "
            f"{d['mean_exec_time_ms']:>9.2f} "
            f"{int(d['rows_delta']):>8d}  {q}"
        )
    return "\n".join(out) + "\n"


def main(argv: List[str]) -> int:
    if len(argv) != 2:
        print(__doc__, file=sys.stderr)
        return 2
    run_dir = Path(argv[1])
    if not run_dir.is_dir():
        print(f"not a directory: {run_dir}", file=sys.stderr)
        return 1

    before_path = run_dir / "pg_stat_statements.before.csv"
    baseline = load_pg_stats(before_path)

    print(f"Run directory: {run_dir}")
    print(f"pg_stat_statements before: {len(baseline)} rows from {before_path.name}")
    print()

    # Chain snapshots so each scenario's delta is from the previous snapshot,
    # not from the global baseline. Otherwise steady's deltas include smoke's
    # queries and burst's deltas include both.
    prev = baseline
    for scenario in SCENARIOS:
        ndjson = run_dir / f"{scenario}.ndjson"
        after_csv = run_dir / f"pg_stat_statements.after_{scenario}.csv"
        after = load_pg_stats(after_csv) if after_csv.exists() else None
        if not ndjson.exists():
            print(f"=== {scenario} ===  (skipped: missing {ndjson.name})")
            print()
            prev = after
            continue
        endpoint_summary = aggregate_k6_ndjson(ndjson)
        deltas = diff_pg_stats(prev, after) if prev is not None and after is not None else []

        print(f"=== {scenario} ===")
        print("Per-endpoint HTTP latency (k6):")
        print(render_endpoint_table(endpoint_summary), end="")
        print()
        print("Top SQL by total_exec_time delta (pg_stat_statements):")
        print(render_pg_table(deltas), end="")
        print()

        prev = after
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
