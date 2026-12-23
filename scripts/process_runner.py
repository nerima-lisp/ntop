import contextlib
import os
import signal
import subprocess
import threading
from collections.abc import Mapping, Sequence
from typing import Optional


class ProcessTimeoutError(TimeoutError):
    pass


@contextlib.contextmanager
def sigterm_as_exit():
    """Turn the first SIGTERM into SystemExit so that cleanup runs, and ignore later ones.

    A handler that is already installed stays in charge. Only the main thread can install one.
    """
    if (
        threading.current_thread() is not threading.main_thread()
        or signal.getsignal(signal.SIGTERM) != signal.SIG_DFL
    ):
        yield
        return

    def leave(number, _frame):
        signal.signal(number, signal.SIG_IGN)
        raise SystemExit(128 + number)

    signal.signal(signal.SIGTERM, leave)
    try:
        yield
    finally:
        signal.signal(signal.SIGTERM, signal.SIG_DFL)


def _signal_group(process: subprocess.Popen, sig: int) -> None:
    try:
        os.killpg(process.pid, sig)
    except ProcessLookupError:
        pass


def _stop_group(
    process: subprocess.Popen,
    grace_seconds: float,
    capture_output: bool,
) -> None:
    try:
        _signal_group(process, signal.SIGTERM)
        if capture_output:
            process.communicate(timeout=grace_seconds)
        else:
            process.wait(timeout=grace_seconds)
    except (subprocess.TimeoutExpired, KeyboardInterrupt, SystemExit) as condition:
        _signal_group(process, signal.SIGKILL)
        if capture_output:
            process.communicate()
        else:
            process.wait()
        if not isinstance(condition, subprocess.TimeoutExpired):
            raise


def run_bounded(
    command: Sequence[str],
    *,
    timeout_seconds: float,
    kill_after_seconds: float = 15,
    cwd: Optional[str] = None,
    env: Optional[Mapping[str, str]] = None,
    capture_output: bool = False,
) -> subprocess.CompletedProcess:
    if os.name != "posix":
        raise RuntimeError("Process-group timeouts require a POSIX host.")
    if not command:
        raise ValueError("A command is required.")
    if timeout_seconds <= 0 or kill_after_seconds < 0:
        raise ValueError("Timeouts must be positive and the kill grace non-negative.")

    with sigterm_as_exit():
        process = subprocess.Popen(
            command,
            cwd=cwd,
            env=env,
            start_new_session=True,
            stdout=subprocess.PIPE if capture_output else None,
            stderr=subprocess.PIPE if capture_output else None,
            text=capture_output,
        )
        try:
            if capture_output:
                stdout, stderr = process.communicate(timeout=timeout_seconds)
            else:
                stdout = None
                stderr = None
                process.wait(timeout=timeout_seconds)
        except subprocess.TimeoutExpired as condition:
            _stop_group(process, kill_after_seconds, capture_output)
            raise ProcessTimeoutError(
                f"{command[0]} exceeded its {timeout_seconds:g}s time limit."
            ) from condition
        except (KeyboardInterrupt, SystemExit):
            _stop_group(process, kill_after_seconds, capture_output)
            raise

    return subprocess.CompletedProcess(command, process.returncode, stdout, stderr)
