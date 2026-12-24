import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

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

    def test_a_signal_during_the_launch_stops_the_child(self):
        self.addCleanup(signal.signal, signal.SIGINT, signal.getsignal(signal.SIGINT))
        signal.signal(signal.SIGINT, signal.default_int_handler)
        cases = ((signal.SIGTERM, SystemExit), (signal.SIGINT, KeyboardInterrupt))
        for number, expected in cases:
            for capture_output in (False, True):
                started = []

                class InterruptedPopen(subprocess.Popen):
                    def __init__(self, *args, **kwargs):
                        super().__init__(*args, **kwargs)
                        started.append(self)
                        os.kill(os.getpid(), number)

                with self.subTest(signal=number.name, capture_output=capture_output):
                    before = signal.getsignal(number)
                    with mock.patch.object(subprocess, "Popen", InterruptedPopen), \
                            self.assertRaises(expected):
                        run_bounded(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            timeout_seconds=30,
                            capture_output=capture_output,
                        )
                    [process] = started
                    survived = process.poll() is None
                    if survived:
                        process.kill()
                        process.communicate()
                    self.assertFalse(survived)
                    self.assertEqual(signal.getsignal(number), before)

    def test_sigterm_kills_a_grandchild_that_outlives_its_parent(self):
        grandchild = ("import signal, time; signal.signal(signal.SIGTERM, signal.SIG_IGN); "
                      "print('ready', flush=True); time.sleep(60)")
        child = ("import os, signal, subprocess, sys, time; "
                 f"p = subprocess.Popen([sys.executable, '-c', {grandchild!r}], "
                 "stdout=subprocess.PIPE); p.stdout.readline(); "
                 "print(p.pid, file=open(sys.argv[1], 'w'), flush=True); "
                 "os.kill(os.getppid(), signal.SIGTERM); time.sleep(60)")
        with tempfile.TemporaryDirectory(prefix="ntop-grandchild-") as directory:
            marker = Path(directory) / "pid"
            with self.assertRaises(SystemExit):
                run_bounded(
                    [sys.executable, "-c", child, str(marker)],
                    timeout_seconds=60,
                    kill_after_seconds=30,
                )
            pid = int(marker.read_text())
        deadline = time.monotonic() + 5
        survived = True
        while survived and time.monotonic() < deadline:
            try:
                os.kill(pid, 0)
                time.sleep(0.02)
            except ProcessLookupError:
                survived = False
        if survived:
            os.kill(pid, signal.SIGKILL)
        self.assertFalse(survived)

    def test_sigterm_just_before_the_kill_still_kills_the_child(self):
        started = []
        sent = []
        popen, killpg = subprocess.Popen, os.killpg

        def launch(*args, **kwargs):
            started.append(popen(*args, **kwargs))
            return started[-1]

        def interrupted_killpg(group, number):
            sent.append(number)
            if number == signal.SIGKILL:
                if sent.count(number) == 1:
                    os.kill(os.getpid(), signal.SIGTERM)
                killpg(group, number)

        with mock.patch.object(subprocess, "Popen", launch), \
                mock.patch.object(os, "killpg", interrupted_killpg), \
                self.assertRaises(SystemExit):
            run_bounded(
                [sys.executable, "-c", "import time; time.sleep(60)"],
                timeout_seconds=0.1,
                kill_after_seconds=0.1,
            )
        [process] = started
        survived = process.poll() is None
        if survived:
            process.kill()
            process.wait()
        self.assertFalse(survived)

    def test_a_detached_pipe_holder_does_not_delay_the_exit(self):
        child = ("import os, signal, subprocess, sys, time; "
                 "p = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)'], "
                 "start_new_session=True); "
                 "print(p.pid, file=open(sys.argv[1], 'w'), flush=True); "
                 "os.kill(os.getppid(), signal.SIGTERM); time.sleep(60)")
        with tempfile.TemporaryDirectory(prefix="ntop-holder-") as directory:
            marker = Path(directory) / "pid"
            with self.assertRaises(SystemExit):
                run_bounded(
                    [sys.executable, "-c", child, str(marker)],
                    timeout_seconds=60,
                    kill_after_seconds=0.2,
                    capture_output=True,
                )
            holder = int(marker.read_text())
        try:
            os.kill(holder, signal.SIGKILL)
            returned_before_the_holder = True
        except ProcessLookupError:
            returned_before_the_holder = False
        self.assertTrue(returned_before_the_holder)

    def test_sigint_during_the_restoration_keeps_the_callers_sigterm_handler(self):
        for number in (signal.SIGTERM, signal.SIGINT):
            self.addCleanup(signal.signal, number, signal.getsignal(number))

        def callers_handler(_number, _frame):
            pass

        install = signal.signal

        def interrupted_install(number, handler):
            if handler is callers_handler:
                os.kill(os.getpid(), signal.SIGINT)
            return install(number, handler)

        signal.signal(signal.SIGINT, signal.default_int_handler)
        signal.signal(signal.SIGTERM, callers_handler)
        with mock.patch.object(signal, "signal", interrupted_install), \
                self.assertRaises(KeyboardInterrupt):
            run_bounded([sys.executable, "-c", "import time; time.sleep(60)"], timeout_seconds=30)
        self.assertIs(signal.getsignal(signal.SIGTERM), callers_handler)
        self.assertIs(signal.getsignal(signal.SIGINT), signal.default_int_handler)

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
