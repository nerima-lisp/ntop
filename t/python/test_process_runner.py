import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from scripts.process_runner import ProcessTimeoutError, run_bounded


class ProcessRunnerTests(unittest.TestCase):
    def test_timeout_kills_ignoring_parent_and_child(self):
        with tempfile.TemporaryDirectory(prefix="ntop-timeout-") as directory:
            marker = Path(directory) / "survived"
            child_code = (
                "import signal,time; "
                "signal.signal(signal.SIGTERM, signal.SIG_IGN); "
                "time.sleep(0.5); "
                f"open({str(marker)!r}, 'w').write('alive')"
            )
            parent_code = (
                "import signal,subprocess,sys,time; "
                "signal.signal(signal.SIGTERM, signal.SIG_IGN); "
                f"subprocess.Popen([sys.executable, '-c', {child_code!r}]); "
                "time.sleep(5)"
            )
            with self.assertRaises(ProcessTimeoutError):
                run_bounded(
                    [sys.executable, "-c", parent_code],
                    timeout_seconds=0.15,
                    kill_after_seconds=0.15,
                )
            time.sleep(0.7)
            self.assertFalse(marker.exists())

    def test_sigterm_stops_the_child_in_both_output_modes(self):
        root = str(Path(__file__).resolve().parents[2])
        child = ("import os, sys, time; "
                 "print(os.getpid(), file=open(sys.argv[1], 'w'), flush=True); time.sleep(60)")
        for capture_output in (False, True):
            with self.subTest(capture_output=capture_output), \
                    tempfile.TemporaryDirectory(prefix="ntop-sigterm-") as directory:
                marker = Path(directory) / "pid"
                driver = (
                    f"import sys; sys.path.insert(0, {root!r}); "
                    "from scripts.process_runner import run_bounded; "
                    f"run_bounded([sys.executable, '-c', {child!r}, {str(marker)!r}], "
                    f"timeout_seconds=60, capture_output={capture_output})"
                )
                with subprocess.Popen([sys.executable, "-c", driver]) as process:
                    deadline = time.monotonic() + 30
                    while not (marker.exists() and marker.read_text().endswith("\n")):
                        self.assertLess(time.monotonic(), deadline)
                        time.sleep(0.02)
                    process.terminate()
                    status = process.wait(timeout=30)
                try:
                    os.kill(int(marker.read_text()), signal.SIGKILL)
                    survived = True
                except ProcessLookupError:
                    survived = False
                self.assertEqual((status, survived), (128 + signal.SIGTERM, False))

    def test_sigterm_during_the_kill_grace_still_kills_the_child(self):
        root = str(Path(__file__).resolve().parents[2])
        child = ("import os, signal, sys, time; "
                 "signal.signal(signal.SIGTERM, lambda *_: os.kill(os.getppid(), signal.SIGTERM)); "
                 "print(os.getpid(), flush=True); time.sleep(60)")
        driver = (
            f"import sys; sys.path.insert(0, {root!r}); "
            "from scripts.process_runner import run_bounded; "
            f"run_bounded([sys.executable, '-c', {child!r}], "
            "timeout_seconds=1.5, kill_after_seconds=20)"
        )
        with subprocess.Popen(
            [sys.executable, "-c", driver], stdout=subprocess.PIPE, text=True
        ) as process:
            pid = int(process.stdout.readline())
            status = process.wait(timeout=30)
            try:
                os.kill(pid, signal.SIGKILL)
                survived = True
            except ProcessLookupError:
                survived = False
        self.assertEqual((status, survived), (128 + signal.SIGTERM, False))

    def test_the_sigterm_handler_is_restored(self):
        before = signal.getsignal(signal.SIGTERM)
        run_bounded([sys.executable, "-c", ""], timeout_seconds=30)
        self.assertEqual(signal.getsignal(signal.SIGTERM), before)

    def test_success_returns_exit_status_and_captured_output(self):
        result = run_bounded(
            [sys.executable, "-c", "print('bounded')"],
            timeout_seconds=2,
            capture_output=True,
        )
        self.assertEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "bounded\n")
