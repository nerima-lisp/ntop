import importlib.util
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"
sys.path.insert(0, str(SCRIPTS))
spec = importlib.util.spec_from_file_location(
    "compare_performance", SCRIPTS / "compare-performance.py"
)
compare = importlib.util.module_from_spec(spec)
spec.loader.exec_module(compare)


def observations(cpu: int, process: int, unavailable=()) -> dict:
    lines = [
        f"NTOP_PERF cpu {iteration} {name} {value}"
        for iteration in range(compare.ITERATIONS)
        for name, value in (("cpu", cpu), ("process", process))
    ]
    lines += [f"NTOP_PERF unavailable {name} read-failed" for name in unavailable]
    return compare.parse_observations("\n".join(["compiling noise", *lines]))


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

    def test_unknown_revision_exits_with_the_measurement_status(self):
        result = subprocess.run(
            [sys.executable, str(SCRIPTS / "compare-performance.py"),
             "--base-ref", "0" * 40, "--work-dir", self.work],
            capture_output=True, text=True, timeout=600, check=False,
        )
        self.assertEqual((result.returncode, result.stdout), (2, ""), result.stderr)


if __name__ == "__main__":
    unittest.main()
