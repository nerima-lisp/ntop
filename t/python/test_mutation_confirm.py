import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))

import mutation_exec
from mutation_confirm import run_confirmed_mutant
from mutation_driver import _driver_source
from mutation_exec import _mutant_record
from mutation_lisp import Mutation


SOURCE = "src/a.lisp"
USER = "src/b.lisp"
CONTROL = "printf 'MUTATION_SELECTED_COUNT=0\\nMUTATION_RUNNABLE_COUNT=0\\n"
CONTROL += "MUTATION_EMPTY_CONTROL=confirmed\\n'; exit 0"


def _crash(path=USER, error="TYPE-ERROR broken", stage="production-load"):
    location = (
        f"MUTATION_COMPILE_FILE={path}\\nMUTATION_COMPILE_ERROR={error}\\n" if path else ""
    )
    return (
        f"printf '{location}MUTATION_RUNNER_ERROR_STAGE={stage}\\n"
        "MUTATION_RUNNER_ERROR=broken\\n' >&2; exit 20"
    )


class MutationConfirmTests(unittest.TestCase):
    def _run(self, first, second=None, control=CONTROL, empty=False):
        with tempfile.TemporaryDirectory(prefix="ntop-mutation-confirm-") as directory:
            root = Path(directory) / "root"
            (root / "src").mkdir(parents=True)
            (root / "t").mkdir()
            (root / SOURCE).write_text("(or a)", encoding="utf-8")
            test = root / "t" / "a-test.lisp"
            test.write_text("(test)", encoding="utf-8")
            calls = Path(directory) / "calls"
            sbcl = Path(directory) / "sbcl"
            sbcl.write_text(
                "#!/bin/sh\n"
                f"if grep -q 'and a' {SOURCE}; then\n"
                f"  echo mutant >> '{calls}'\n"
                f"  if [ \"$(grep -c mutant '{calls}')\" = 1 ]; then {first}; fi\n"
                f"  {second or first}\n"
                "fi\n"
                f"echo control >> '{calls}'\n"
                f"[ -s t/a-test.lisp ] && exit 99\n"
                f"{control}\n",
                encoding="utf-8",
            )
            sbcl.chmod(0o755)
            mutation = Mutation(
                source=SOURCE, line=1, column=2, form="a", operator="or-and",
                original="or", replacement="and", start=1, end=3,
            )
            with mock.patch.object(
                mutation_exec, "_project_environment", return_value=os.environ.copy()
            ):
                result = run_confirmed_mutant(
                    root, mutation, [test], [], str(sbcl), 1, 1, empty
                )
            return _mutant_record(1, mutation, result), calls.read_text().split()

    def _assert_runner_error(self, expected_calls, *arguments, **options):
        record, calls = self._run(*arguments, **options)
        self.assertEqual(record["outcome"], "runner_error")
        self.assertEqual(calls, expected_calls)

    def test_kills_a_repeated_failure_that_the_control_does_not_have(self):
        record, calls = self._run(_crash())
        self.assertEqual(record["outcome"], "killed")
        self.assertEqual(record["failure_stage"], "production-load")
        self.assertEqual(record["compile_file"], USER)
        self.assertEqual(calls, ["mutant", "control", "mutant"])

    def test_keeps_a_failure_that_the_unmutated_control_shares(self):
        self._assert_runner_error(["mutant", "control"], _crash(), control=_crash())

    def test_keeps_a_failure_that_does_not_repeat(self):
        passed = "printf 'MUTATION_SELECTED_COUNT=1\\nMUTATION_RUNNABLE_COUNT=1\\n"
        passed += "MUTATION_TEST_RESULT=passed\\n'; exit 0"
        for second in (passed, _crash(path="src/c.lisp"), _crash(error="OTHER broken")):
            with self.subTest(second=second):
                self._assert_runner_error(
                    ["mutant", "control", "mutant"], _crash(), second=second
                )

    def test_keeps_failures_outside_project_source_compilation(self):
        for crash in (
            _crash(path=None),
            _crash(path="/deps/src/b.lisp"),
            _crash(path="t/b.lisp"),
            _crash(path=SOURCE),
            _crash().replace("exit 20", "kill -9 $$"),
            _crash(stage="cl-weave-load"),
            "kill -9 $$",
        ):
            with self.subTest(crash=crash):
                self._assert_runner_error(["mutant"], crash)

    def test_empty_test_calibration_never_kills(self):
        self._assert_runner_error(["mutant"], _crash(), empty=True)


class MutationDriverTests(unittest.TestCase):
    def _load(self, user_source):
        with tempfile.TemporaryDirectory(prefix="ntop-mutation-driver-") as directory:
            root = Path(directory).resolve() / "project"
            (root / "src").mkdir(parents=True)
            (root / "ntop.asd").write_text(
                '(asdf:defsystem "ntop" :serial t'
                ' :components ((:file "src/a") (:file "src/b")))',
                encoding="utf-8",
            )
            (root / SOURCE).write_text("(defun a () 1)", encoding="utf-8")
            (root / USER).write_text(user_source, encoding="utf-8")
            driver = root.parent / "driver.lisp"
            driver.write_text(_driver_source(root, [], [], False), encoding="utf-8")
            environment = os.environ.copy()
            environment["XDG_CACHE_HOME"] = str(root.parent / "cache")
            completed = subprocess.run(
                ["sbcl", "--script", str(driver)],
                cwd=root, env=environment, capture_output=True, text=True,
                check=False, timeout=60,
            )
        self.assertEqual(completed.returncode, 20)
        self.assertIn("MUTATION_RUNNER_ERROR_STAGE=production-load\n", completed.stderr)
        return completed.stderr

    def test_names_the_file_whose_compilation_signals(self):
        stderr = self._load('(eval-when (:compile-toplevel) (error "two~%lines"))')
        self.assertIn(f"MUTATION_COMPILE_FILE={USER}\n", stderr)
        self.assertIn("MUTATION_COMPILE_ERROR=SIMPLE-ERROR two lines\n", stderr)

    def test_names_no_file_for_a_load_time_error(self):
        self.assertNotIn("MUTATION_COMPILE_", self._load('(error "broken at load")'))


if __name__ == "__main__":
    unittest.main()
