import ast
import contextlib
import importlib.util
import io
import json
import os
import signal
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock


SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"
sys.path.insert(0, str(SCRIPTS))
spec = importlib.util.spec_from_file_location(
    "compare_performance", SCRIPTS / "compare-performance.py"
)
compare = importlib.util.module_from_spec(spec)
spec.loader.exec_module(compare)


COSTS = {"cpu": 100, "process": 160, "temperature": 100}


def probe_output(costs=COSTS, cores=16) -> str:
    """Return a complete probe log; CORES may give one count per iteration."""
    counts = [cores] * compare.ITERATIONS if isinstance(cores, int) else cores
    lines = ["compiling noise"]
    for iteration, count in enumerate(counts):
        lines += [f"NTOP_PERF cpu {iteration} {name} {cost}" for name, cost in costs.items()]
        lines += [f"NTOP_PERF cores {iteration} {count}",
                  f"NTOP_PERF processes {iteration} 2000"]
    return "\n".join(lines)


def observations(cpu: int, process: int, unavailable=()) -> dict:
    lines = [f"NTOP_PERF unavailable {name} read-failed" for name in unavailable]
    return compare.parse_observations(
        "\n".join([probe_output({"cpu": cpu, "process": process}), *lines])
    )


class ComparePerformanceTest(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.work = directory.name

    def test_ratios_cover_the_cpu_collector_and_the_whole_pass(self):
        ratios = compare.set_ratios(observations(100, 300), observations(20, 220))
        self.assertEqual(ratios, (0.2, 0.6))

    def test_unavailable_collectors_are_a_measurement_failure(self):
        for head in (observations(1, 1, ["gpu"]), observations(1, 1, ["process"])):
            with self.assertRaises(compare.MeasurementError):
                compare.set_ratios(observations(1, 1), head)

    def run_main(self, base=None, head=None, rss=100.0):
        """Run main over canned probe logs; return its status, report and messages."""
        logs = {"base": base or probe_output(),
                "head": head or probe_output({"cpu": 20, "process": 100, "temperature": 90})}
        rss_probe = mock.Mock(side_effect=[rss])
        stdout, stderr = io.StringIO(), io.StringIO()
        arguments = ["compare-performance.py", "--base-ref", "x", "--work-dir", self.work]
        with mock.patch.multiple(
            compare,
            _host_state=lambda: {},
            _load_resolver=lambda: None,
            _environment=lambda resolve, tree, fasl: {},
            extract_source=lambda ref, tree: tree.mkdir(),
            run_probe=lambda env, tree, iterations: logs[tree.name] if iterations else "",
            build_executable=lambda env, tree: tree,
            max_rss_mib=rss_probe,
        ), mock.patch.object(sys, "platform", "darwin"), mock.patch.object(
            sys, "argv", arguments
        ), contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
            status = compare.main()
        report = json.loads(stdout.getvalue()) if stdout.getvalue() else None
        return status, report, stderr.getvalue()

    def assert_not_measured(self, reason, **options):
        status, report, messages = self.run_main(**options)
        self.assertEqual((status, report), (2, None), messages)
        self.assertRegex(messages, reason)

    def test_complete_observations_within_the_limits_pass(self):
        status, report, messages = self.run_main()
        self.assertEqual(status, 0, messages)
        self.assertEqual(report["frequency_cores"], {"base": 16, "head": 16})

    def test_a_collector_missing_from_one_side_is_not_measured(self):
        partial = {"cpu": 100, "process": 160}
        self.assert_not_measured("temperature", head=probe_output(partial))
        self.assert_not_measured("temperature", base=probe_output(partial))

    def test_a_collector_missing_from_one_iteration_is_not_measured(self):
        log = probe_output().replace("NTOP_PERF cpu 4 temperature 100\n", "")
        self.assert_not_measured("temperature", base=log, head=log)

    def test_a_repeated_or_renumbered_iteration_is_not_measured(self):
        row = "NTOP_PERF cpu 4 temperature 100"
        self.assert_not_measured("twice", head=probe_output().replace(row, f"{row}\n{row}"))
        self.assert_not_measured("every iteration", head=probe_output().replace(
            "NTOP_PERF cpu 4 ", "NTOP_PERF cpu 10 "))

    def test_frequency_failures_are_not_measured(self):
        gaps = [0 if iteration % 2 else 16 for iteration in range(compare.ITERATIONS)]
        partial = [15, *[16] * (compare.ITERATIONS - 1)]
        never = probe_output(cores=0)
        missing = probe_output().replace("NTOP_PERF cores 4 16\n", "")
        renumbered = probe_output().replace("NTOP_PERF cores 4 16", "NTOP_PERF cores 5 16")
        for options in (
            {"head": probe_output(cores=gaps)},
            {"base": probe_output(cores=gaps)},
            {"head": probe_output(cores=partial)},
            {"base": never, "head": never},
            {"head": never},
            {"head": missing},
            {"head": renumbered},
        ):
            self.assert_not_measured("[Ff]requenc", **options)

    def test_a_steady_difference_in_frequency_cores_fails_the_threshold(self):
        status, report, messages = self.run_main(
            head=probe_output({"cpu": 20, "process": 100, "temperature": 90}, cores=15)
        )
        self.assertEqual(status, 1, messages)
        self.assertEqual(report["frequency_cores"], {"base": 16, "head": 15})

    def test_thresholds_apply_to_unrounded_values(self):
        base = probe_output({"cpu": 100000, "process": 100000})
        for options in (
            {"head": probe_output({"cpu": 10000, "process": 150008})},
            {"head": probe_output({"cpu": 40004, "process": 10000})},
            {"head": probe_output({"cpu": 10000, "process": 10000}), "rss": 160.04},
        ):
            status, _, messages = self.run_main(base=base, **options)
            self.assertEqual(status, 1, messages)

    def test_the_working_directory_is_removed_after_success_and_failure(self):
        self.assertEqual(self.run_main()[0], 0)
        self.assertEqual(os.listdir(self.work), [])
        self.assert_not_measured("RuntimeError", rss=RuntimeError("no terminal"))
        self.assertEqual(os.listdir(self.work), [])

    def test_the_default_working_directory_is_the_system_temporary_one(self):
        measure = mock.Mock(side_effect=compare.MeasurementError("stop"))
        with mock.patch.object(compare, "measure", measure), mock.patch.object(
            sys, "argv", ["compare-performance.py", "--base-ref", "x"]
        ), contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(compare.main(), 2)
        self.assertEqual(measure.call_args[0][2], Path(tempfile.gettempdir()))

    def test_sigterm_stops_the_child_and_removes_the_working_directory(self):
        driver = f"""
import importlib.util, sys
sys.path.insert(0, {str(SCRIPTS)!r})
spec = importlib.util.spec_from_file_location("compare", {spec.origin!r})
compare = importlib.util.module_from_spec(spec)
spec.loader.exec_module(compare)
sys.platform = "darwin"
compare._host_state = dict
compare._load_resolver = dict
child = "import os, time; print(os.getpid(), file=open(2, 'w'), flush=True); time.sleep(60)"
compare.extract_source = lambda ref, tree: compare.run_bounded(
    [sys.executable, "-c", child], timeout_seconds=60)
sys.argv = ["compare-performance.py", "--base-ref", "x", "--work-dir", {self.work!r}]
raise SystemExit(compare.main())
"""
        with subprocess.Popen(
            [sys.executable, "-c", driver], stderr=subprocess.PIPE, text=True
        ) as process:
            line = process.stderr.readline()
            while line and not line.strip().isdigit():
                line = process.stderr.readline()
            child = int(line)
            process.terminate()
            status = process.wait(timeout=30)
            try:
                os.kill(child, signal.SIGKILL)
                survived = True
            except ProcessLookupError:
                survived = False
        self.assertEqual((status, survived), (128 + signal.SIGTERM, False))
        self.assertEqual(os.listdir(self.work), [])

    def test_annotations_evaluate_on_python_3_9(self):
        for name in ("compare-performance.py", "process_runner.py", "darwin-workflow.py"):
            for node in ast.walk(ast.parse((SCRIPTS / name).read_text(encoding="utf-8"))):
                for annotation in (getattr(node, "annotation", None),
                                   getattr(node, "returns", None)):
                    unions = [part for part in ast.walk(annotation or ast.Pass())
                              if isinstance(part, ast.BinOp)]
                    self.assertEqual(unions, [], f"{name}:{getattr(node, 'lineno', 0)}")

    def test_verdict_accepts_the_limits_and_rejects_each_excess(self):
        report = {
            "cpu_collector_ratio": 0.40,
            "total_cpu_ratio": 0.80,
            "max_rss_mib": 160,
            "frequency_cores": {"base": 16, "head": 16},
        }
        self.assertEqual(compare.verdict(report), 0)
        for key, value in (
            ("cpu_collector_ratio", 0.41),
            ("total_cpu_ratio", 0.81),
            ("max_rss_mib", 160.1),
            ("frequency_cores", {"base": 16, "head": 15}),
        ):
            self.assertEqual(compare.verdict({**report, key: value}), 1, key)

    @unittest.skipUnless(sys.platform == "darwin", "the comparison needs macOS")
    def test_unknown_revision_exits_with_the_measurement_status(self):
        result = subprocess.run(
            [sys.executable, str(SCRIPTS / "compare-performance.py"),
             "--base-ref", "0" * 40, "--work-dir", self.work],
            capture_output=True, text=True, timeout=600, check=False,
        )
        self.assertEqual((result.returncode, result.stdout), (2, ""), result.stderr)
        self.assertRegex(result.stderr, "(?m)^fatal: .*" + "0" * 40)
        self.assertIn(f"Reading revision {'0' * 40} failed", result.stderr)


if __name__ == "__main__":
    unittest.main()
