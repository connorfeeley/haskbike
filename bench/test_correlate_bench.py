#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Connor Feeley <git@cfeeley.org>
#
# SPDX-License-Identifier: BSD-3-Clause

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "correlate-bench.py"

CSV_HEADER = "queryid,calls,total_exec_time,mean_exec_time,rows,shared_blks_hit,shared_blks_read,query\n"


def write_csv(path: Path, rows):
    lines = [CSV_HEADER]
    for queryid, calls, total, query in rows:
        lines.append(f"{queryid},{calls},{total},{total},{calls},0,0,{query}\n")
    path.write_text("".join(lines))


def section(output: str, scenario: str) -> str:
    marker = f"=== {scenario} ==="
    start = output.index(marker)
    next_marker = output.find("\n=== ", start + len(marker))
    return output[start:] if next_marker == -1 else output[start:next_marker]


class CorrelateBenchTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.run_dir = Path(self.tmp.name) / "run"
        self.run_dir.mkdir()
        write_csv(self.run_dir / "pg_stat_statements.before.csv", [])
        for scenario in ("smoke", "steady", "burst"):
            self.write_ndjson(scenario)
        write_csv(
            self.run_dir / "pg_stat_statements.after_smoke.csv",
            [("1", "1", "100", "select smoke")],
        )
        write_csv(
            self.run_dir / "pg_stat_statements.after_steady.csv",
            [("1", "1", "100", "select smoke"), ("2", "1", "500", "select steady")],
        )
        write_csv(
            self.run_dir / "pg_stat_statements.after_burst.csv",
            [
                ("1", "1", "100", "select smoke"),
                ("2", "1", "500", "select steady"),
                ("3", "1", "50", "select burst"),
            ],
        )

    def tearDown(self):
        self.tmp.cleanup()

    def write_ndjson(self, scenario: str):
        record = (
            '{"type":"Point","metric":"http_req_duration",'
            f'"data":{{"value":10,"tags":{{"endpoint":"/{scenario}"}}}}}}\n'
        )
        (self.run_dir / f"{scenario}.ndjson").write_text(record)

    def run_script(self, run_dir: Path) -> str:
        result = subprocess.run(
            ["python3", str(SCRIPT), str(run_dir)],
            check=True,
            capture_output=True,
            text=True,
        )
        return result.stdout

    def test_normal_scenarios_chain_from_previous_snapshot(self):
        output = self.run_script(self.run_dir)
        self.assertIn("select smoke", section(output, "smoke"))
        self.assertNotIn("select steady", section(output, "smoke"))
        self.assertIn("select steady", section(output, "steady"))
        self.assertNotIn("select smoke", section(output, "steady"))
        self.assertIn("select burst", section(output, "burst"))
        self.assertNotIn("select steady", section(output, "burst"))

    def test_missing_ndjson_still_advances_snapshot_chain(self):
        (self.run_dir / "steady.ndjson").unlink()
        output = self.run_script(self.run_dir)
        burst = section(output, "burst")
        self.assertIn("select burst", burst)
        self.assertNotIn("select steady", burst)
        self.assertNotIn("select smoke", burst)

    def test_missing_after_snapshot_breaks_chain_for_next_scenario(self):
        (self.run_dir / "pg_stat_statements.after_steady.csv").unlink()
        output = self.run_script(self.run_dir)
        burst = section(output, "burst")
        self.assertNotIn("select steady", burst)
        self.assertNotIn("select smoke", burst)
        self.assertNotIn("select burst", burst)

    @unittest.skipUnless(shutil.which("just"), "just is required")
    def test_bench_correlate_recipe_quotes_run_dir(self):
        spaced = Path(self.tmp.name) / "run with spaces"
        shutil.move(str(self.run_dir), str(spaced))
        result = subprocess.run(
            ["just", "--justfile", str(ROOT / "justfile"), "bench-correlate", str(spaced)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(str(spaced), result.stdout)


if __name__ == "__main__":
    unittest.main()
