#!/usr/bin/env python3
"""Process-boundary tests; the fixture never invokes Maude or AProVE."""
import csv
import json
import fcntl
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest

DRIVER = Path(__file__).with_name("run.py")
FAKE = r'''#!/usr/bin/env python3
import json, os, pathlib, subprocess, sys, time
a = sys.argv[1:]
root = pathlib.Path(__file__).parent
with (root / "calls.jsonl").open("a") as f:
    f.write(json.dumps(a) + "\n")
assert os.environ.get("TZ") == "Asia/Seoul"
def arg(k, default=None):
    return a[a.index(k) + 1] if k in a else default
if "--list-symbols" in a:
    print("2\t$ok\n3\t$maybe\n4\t$bad\n5\t$slow\n6\t$na\n7\t$exportfail\n8\t$duplicate\n9\t$wrongexit\n10\t$badcoherence\n11\t$mutate\n0\t$empty\n12\t$leak\n13\t$modelna\n14\t$zombie")
    sys.exit(0)
s = arg("--symbol")
if "--emit" in a:
    if s == "$modelna" and ("--itrs" in a or "--itrs-lengths" in a):
        print("unravel: list-length lift: unsupported fixture" if "--itrs-lengths" in a else "unravel: open scalar magnitude(s) the integer encoding cannot express: fixture", file=sys.stderr)
        sys.exit(1)
    if s == "$exportfail":
        print("unsupported length operation", file=sys.stderr)
        sys.exit(1)
    if s == "$na" and a[0] == "confluence":
        print("NOT_APPLICABLE: WLL gate", file=sys.stderr)
        sys.exit(1)
    if a[0] == "confluence":
        print("(mod SPEC is\n eq f(X) = X .\nendm)")
        print("rules=1 conditions=0", file=sys.stderr)
    else:
        print("(VAR X)\n(RULES\nf(X) -> X\n)")
        print("eqs=1 rules=1 u=0 vars=1 owise=0", file=sys.stderr)
    sys.exit(0)
if s in ["$slow", "$leak"]:
    marker = root / "orphan"
    subprocess.Popen([sys.executable, "-c", "import time,pathlib; time.sleep(0.7); pathlib.Path(" + repr(str(marker)) + ").write_text('alive')"], start_new_session=True)
    (root / "running").write_text("ready")
    if s == "$slow":
        time.sleep(10)
if s == "$bad":
    print("not a result")
    sys.exit(0)
if s == "$badcoherence":
    print(s + "\tMAYBE\tgarbage\t0.1")
    sys.exit(1)
if s == "$empty":
    print(s + "\tDEGENERATE\t-\t0.0")
    sys.exit(1)
if s == "$mutate":
    (root / "spec.spectec").write_text("changed during experiment")
if s == "$zombie":
    pid = os.fork()
    if pid == 0:
        os.setsid()
        os._exit(0)
    (root / "zombie_pid").write_text(str(pid))
    time.sleep(0.1)
v = "MAYBE" if s == "$maybe" else "YES"
if a[0] == "confluence":
    assert arg("--crc-strategy") in ["base", "inline", "unravel", "unravel-bare", "rebind"]
    row = s + "\t" + v + "\t" + v + "\t0.1"
else:
    assert "--no-child-split" in a and "--no-integer-retry" in a
    assert arg("--budget") == arg("--budget-from")
    row = s + "\t" + v + "\teqs=1 rules=1 u=0 vars=1 owise=0\t0.1\twhole:" + v + "@0.1s"
print(row)
if s == "$duplicate":
    print(row)
sys.exit(1 if v == "MAYBE" else 7 if s == "$wrongexit" else 0)
'''


@unittest.skipUnless(sys.platform == "linux", "driver requires Linux /proc and child-subreaper")
class DriverTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.repo = self.root / "repo"
        self.repo.mkdir()
        self.exe = self.repo / "fake.py"
        self.exe.write_text(FAKE)
        self.exe.chmod(0o755)
        self.spec = self.repo / "spec.spectec"
        self.spec.write_text("fixture spec\n")
        self.out = self.root / "results"
        self.mfe = self.root / "mfe"
        self.mfe.mkdir()
        (self.mfe / "mfe.maude").write_text("fixture MFE")
        self.aprove = self.root / "aprove"
        self.aprove.mkdir()
        (self.aprove / "runme").write_text("fixture wrapper")
        (self.aprove / "aprove.jar").write_text("fixture jar")
        (self.root / "z3").mkdir()
        (self.root / "z3/z3").write_text("fixture z3")
        (self.repo / "prelude.maude").write_text("fixture prelude")
        (self.root / "bin").mkdir()
        (self.root / "bin/java").write_text("fixture java")
        (self.root / "bin/java").chmod(0o755)
        self.env = {**os.environ, "PATH": str(self.root / "bin") + os.pathsep + os.environ["PATH"]}
        self.baseline = self.root / "baseline"
        (self.baseline / "timeout-retry").mkdir(parents=True)
        (self.baseline / "measurement-exit.tsv").write_text("2026-09-30T12:00:00+09:00\t0\n")
        (self.baseline / "timeout-retry/exit.tsv").write_text("2026-09-30T12:00:00+09:00\t0\n")
        self.common = ["--repo", str(self.repo), "--exe", str(self.exe),
                       "--spec", str(self.spec), "--out", str(self.out),
                       "--maude-bin", str(self.exe), "--mfe-dir", str(self.mfe),
                       "--aprove-bin", str(self.aprove / "runme"),
                       "--wait-for-baseline-dir", str(self.baseline)]

    def tearDown(self):
        self.temp.cleanup()

    def invoke(self, mode="run", *args):
        if not DRIVER.exists():
            self.fail("serial experiment driver run.py has not been implemented")
        return subprocess.run([sys.executable, str(DRIVER), mode, *self.common, *args],
                              capture_output=True, text=True, timeout=15, env=self.env)

    def calls(self):
        path = self.repo / "calls.jsonl"
        return [json.loads(line) for line in path.read_text().splitlines()] if path.exists() else []

    def records(self):
        return [json.loads(p.read_text()) for p in sorted(self.out.glob("jobs/*/record.json"))]

    def test_plan_lists_matrix_without_solver_or_export_processes(self):
        result = self.invoke("plan", "--symbol", "$ok")
        self.assertEqual(result.returncode, 0, result.stderr)
        plan = json.loads((self.out / "plan.json").read_text())
        self.assertEqual(len(plan["jobs"]), 14)
        self.assertTrue(all("--list-symbols" in call for call in self.calls()))
        self.assertTrue((self.out / "manifest.json").exists())
        self.assertFalse(self.records())

    def test_runs_all_variants_despite_previous_success_and_preserves_scope(self):
        result = self.invoke("run", "--group", "models", "--symbol", "$ok")
        self.assertEqual(result.returncode, 0, result.stderr)
        records = self.records()
        self.assertEqual(len(records), 3)
        self.assertEqual({r["proof_scope"] for r in records},
                         {"analysis_ctrs_operational_termination", "integer_model", "length_model"})
        self.assertTrue(all(r["verdict"] == "YES" for r in records))
        self.assertTrue(all(r["input_sha256"] and r["input_bytes"] > 0 for r in records))
        self.assertTrue(all(r["started_kst"].endswith("+09:00") for r in records))
        self.assertTrue(all(r["wall_seconds"] > 0 and r["solver_reported_seconds"] == 0.1 for r in records))
        summary = json.loads((self.out / "summary.json").read_text())
        self.assertEqual(len(summary["variants"]), 3)
        self.assertIn("integer_model", json.dumps(summary))
        solves = [c for c in self.calls() if "--emit" not in c and "--list-symbols" not in c]
        self.assertEqual(len(solves), 3)

    def test_resume_requires_matching_inputs_and_does_not_repeat_finished_jobs(self):
        args = ("--group", "carry", "--symbol", "$ok")
        self.assertEqual(self.invoke("run", *args).returncode, 0)
        self.assertNotEqual(self.invoke("run", *args).returncode, 0)
        count = len([c for c in self.calls() if "--emit" in c])
        resumed = self.invoke("run", *args, "--resume")
        self.assertEqual(resumed.returncode, 0, resumed.stderr)
        self.assertEqual(len([c for c in self.calls() if "--emit" in c]), count)
        self.assertNotEqual(self.invoke("run", *args, "--resume", "--term-budget", "21").returncode, 0)
        self.spec.write_text("changed spec\n")
        self.assertNotEqual(self.invoke("run", *args, "--resume").returncode, 0)

    def test_resume_rejects_changed_tool_jar(self):
        args = ("--group", "carry", "--symbol", "$ok")
        self.assertEqual(self.invoke("plan", *args).returncode, 0)
        (self.aprove / "aprove.jar").write_text("changed jar")
        self.assertNotEqual(self.invoke("run", *args, "--resume").returncode, 0)

    def test_inconclusive_exit_one_is_valid_result(self):
        result = self.invoke("run", "--group", "carry", "--symbol", "$maybe")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual([r["verdict"] for r in self.records()], ["MAYBE", "MAYBE"])

    def test_malformed_duplicate_and_abnormal_exit_are_errors(self):
        result = self.invoke("run", "--group", "carry", "--symbol", "$bad",
                             "--symbol", "$duplicate", "--symbol", "$wrongexit")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(len(self.records()), 6)
        self.assertTrue(all(r["verdict"] == "ERROR" for r in self.records()))

    def test_crc_ineligible_and_model_export_failure_remain_distinct(self):
        result = self.invoke("run", "--group", "crc", "--symbol", "$na", "--symbol", "$exportfail")
        self.assertNotEqual(result.returncode, 0)
        records = self.records()
        self.assertEqual(sum(r["verdict"] == "NOT_APPLICABLE" for r in records), 5)
        self.assertEqual(sum(r["verdict"] == "ERROR" for r in records), 5)
        self.assertFalse([c for c in self.calls() if "--emit" not in c and "--list-symbols" not in c])

    def test_outer_timeout_kills_descendants(self):
        result = self.invoke("run", "--group", "carry", "--symbol", "$slow", "--outer-timeout", "0.2")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(all(r["verdict"] == "TIMEOUT" and r["reason"] == "outer_timeout" for r in self.records()))
        time.sleep(0.8)
        self.assertFalse((self.repo / "orphan").exists())

    def test_duplicate_symbols_unknown_symbols_and_repo_output_are_rejected(self):
        for args in [("--symbol", "$ok", "--symbol", "$ok"),
                     ("--symbol", "$absent"), ("--out", str(self.repo / "results")),
                     ("--outer-timeout", "0"), ("--group", "crc", "--group", "crc")]:
            with self.subTest(args=args):
                self.assertNotEqual(self.invoke("plan", *args).returncode, 0)
        self.assertFalse(self.records())

    def test_failed_baseline_prevents_any_solver_call(self):
        (self.baseline / "timeout-retry/exit.tsv").write_text("timestamp\t1\n")
        result = self.invoke("run", "--group", "carry", "--symbol", "$ok")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("baseline", result.stderr)
        self.assertFalse([c for c in self.calls() if "--list-symbols" not in c])

    def test_summary_recovers_deleted_aggregate_from_atomic_records(self):
        self.assertEqual(self.invoke("run", "--group", "equality", "--symbol", "$ok").returncode, 0)
        (self.out / "results.tsv").unlink()
        result = subprocess.run([sys.executable, str(DRIVER), "summarize", "--out", str(self.out)],
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len((self.out / "results.tsv").read_text().splitlines()), 5)
        summary = json.loads((self.out / "summary.json").read_text())
        self.assertEqual(len(summary["comparisons"]), 2)
        self.assertTrue(all(c["common_success"] == ["$ok"] for c in summary["comparisons"]))

    def test_corrupt_coherence_field_is_not_a_valid_inconclusive_crc_result(self):
        result = self.invoke("run", "--group", "crc", "--symbol", "$badcoherence")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual([r["verdict"] for r in self.records()], ["ERROR"] * 5)

    def test_model_success_overlap_retains_per_variant_proof_scopes(self):
        result = self.invoke("run", "--group", "models", "--symbol", "$ok")
        self.assertEqual(result.returncode, 0, result.stderr)
        summary = json.loads((self.out / "summary.json").read_text())
        self.assertEqual(len(summary["comparisons"]), 1)
        comparison = summary["comparisons"][0]
        self.assertEqual(comparison["common_success"], ["$ok"])
        self.assertEqual(comparison["proof_scopes"], {"plain": "analysis_ctrs_operational_termination",
                         "integer": "integer_model", "lengths": "length_model"})

    def test_input_changes_during_run_prevent_completed_record(self):
        result = self.invoke("run", "--group", "carry", "--symbol", "$mutate")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("changed", result.stderr)
        self.assertEqual(len(self.records()), 0)

    def test_global_lock_rejects_another_driver_before_process_start(self):
        with Path("/tmp/spectec-rewrite-experiments.lock").open("a") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            result = self.invoke("run", "--group", "carry", "--symbol", "$ok")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("lock", result.stderr)
        self.assertFalse(self.calls())

    def test_resume_reexecutes_only_incomplete_record(self):
        args = ("--group", "carry", "--symbol", "$ok")
        self.assertEqual(self.invoke("run", *args).returncode, 0)
        record = next(self.out.glob("jobs/*/record.json"))
        record.unlink()
        record.with_suffix(".json.tmp").write_text("partial write")
        before = len(self.calls())
        self.assertEqual(self.invoke("run", *args, "--resume").returncode, 0)
        self.assertEqual(len(self.calls()) - before, 2)
        self.assertEqual(len(self.records()), 2)

    def test_empty_crc_slice_remains_degenerate_and_retains_zero_time(self):
        result = self.invoke("run", "--group", "crc", "--symbol", "$empty")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual([r["verdict"] for r in self.records()], ["DEGENERATE"] * 5)
        with (self.out / "results.tsv").open() as file:
            rows = list(csv.DictReader(file, delimiter="\t"))
        self.assertTrue(all(r["solver_reported_seconds"] == "0.0" for r in rows))

    def test_resume_and_summary_reject_modified_plan_commands(self):
        args = ("--group", "carry", "--symbol", "$ok")
        self.assertEqual(self.invoke("plan", *args).returncode, 0)
        path = self.out / "plan.json"
        plan = json.loads(path.read_text())
        plan["jobs"][0]["command"].append("--changed")
        path.write_text(json.dumps(plan))
        self.assertNotEqual(self.invoke("run", *args, "--resume").returncode, 0)
        result = subprocess.run([sys.executable, str(DRIVER), "summarize", "--out", str(self.out)],
                                capture_output=True, text=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse(self.records())

    def test_sigterm_cleans_detached_solver_before_releasing_lock(self):
        process = subprocess.Popen([sys.executable, str(DRIVER), "run", *self.common,
                                    "--group", "carry", "--symbol", "$slow", "--outer-timeout", "10"],
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, env=self.env)
        deadline = time.monotonic() + 5
        while not (self.repo / "running").exists() and time.monotonic() < deadline:
            time.sleep(0.01)
        self.assertTrue((self.repo / "running").exists())
        process.terminate()
        process.communicate(timeout=5)
        time.sleep(0.8)
        self.assertFalse((self.repo / "orphan").exists())
        self.assertNotEqual(process.returncode, 0)

    def test_normal_exit_with_detached_solver_aborts_instead_of_advancing(self):
        result = self.invoke("run", "--group", "carry", "--symbol", "$leak")
        self.assertNotEqual(result.returncode, 0)
        time.sleep(0.8)
        self.assertFalse((self.repo / "orphan").exists())
        self.assertFalse(self.records())

    def test_resume_rejects_changed_z3_or_maude_prelude(self):
        args = ("--group", "carry", "--symbol", "$ok")
        self.assertEqual(self.invoke("plan", *args).returncode, 0)
        manifest = json.loads((self.out / "manifest.json").read_text())
        self.assertTrue(manifest["inputs"].get("java"))
        for path in (self.root / "z3/z3", self.repo / "prelude.maude"):
            original = path.read_text()
            path.write_text("changed tool")
            self.assertNotEqual(self.invoke("run", *args, "--resume").returncode, 0)
            path.write_text(original)

    def test_known_model_domain_rejections_are_not_applicable(self):
        result = self.invoke("run", "--group", "models", "--symbol", "$modelna")
        self.assertEqual(result.returncode, 0, result.stderr)
        outcomes = {r["variant"]: r["verdict"] for r in self.records()}
        self.assertEqual(outcomes, {"plain": "YES", "integer": "NOT_APPLICABLE", "lengths": "NOT_APPLICABLE"})

    def test_normal_exit_reaps_dead_detached_children_without_rejecting_result(self):
        result = self.invoke("run", "--group", "carry", "--symbol", "$zombie")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual([r["verdict"] for r in self.records()], ["YES", "YES"])
        self.assertFalse(Path("/proc", (self.repo / "zombie_pid").read_text()).exists())


if __name__ == "__main__":
    unittest.main()
