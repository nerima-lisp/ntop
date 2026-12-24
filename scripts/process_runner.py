import contextlib
import os
import signal
import subprocess
import threading
from collections.abc import Mapping, Sequence
from typing import Optional


REAP_SECONDS = 5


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


@contextlib.contextmanager
def _signals_held_back():
    """Deliver SIGTERM and SIGINT after the block when a Python handler is in charge of them.

    The signals are not blocked inside the block, because a child would inherit the mask.
    """
    handlers = {
        number: handler
        for number in (signal.SIGTERM, signal.SIGINT)
        if callable(handler := signal.getsignal(number))
    }
    if threading.current_thread() is not threading.main_thread() or not handlers:
        yield
        return

    received = []
    try:
        for number in handlers:
            signal.signal(number, lambda held, _frame: received.append(held))
        yield
    finally:
        mask = signal.pthread_sigmask(signal.SIG_BLOCK, handlers)
        try:
            for number, handler in handlers.items():
                signal.signal(number, handler)
            for number in received:
                signal.raise_signal(number)
        finally:
            signal.pthread_sigmask(signal.SIG_SETMASK, mask)


def _signal_group(process: subprocess.Popen, sig: int) -> None:
    # Darwin reports EPERM for a group that only has zombies left.
    with contextlib.suppress(ProcessLookupError, PermissionError):
        os.killpg(process.pid, sig)


def _wait(
    process: subprocess.Popen,
    timeout_seconds: float,
    capture_output: bool,
) -> tuple[Optional[str], Optional[str]]:
    if capture_output:
        return process.communicate(timeout=timeout_seconds)
    process.wait(timeout=timeout_seconds)
    return None, None


def _reap(process: subprocess.Popen) -> None:
    """Collect the killed PROCESS without waiting for others that still hold its pipes."""
    for pipe in (process.stdout, process.stderr):
        if pipe is not None:
            pipe.close()
    with contextlib.suppress(subprocess.TimeoutExpired):
        process.wait(timeout=REAP_SECONDS)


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

    process = None
    with sigterm_as_exit():
        try:
            try:
                with _signals_held_back():
                    process = subprocess.Popen(
                        command,
                        cwd=cwd,
                        env=env,
                        start_new_session=True,
                        stdout=subprocess.PIPE if capture_output else None,
                        stderr=subprocess.PIPE if capture_output else None,
                        text=capture_output,
                    )
                stdout, stderr = _wait(process, timeout_seconds, capture_output)
            except BaseException:
                if process is not None:
                    _signal_group(process, signal.SIGTERM)
                    with contextlib.suppress(subprocess.TimeoutExpired):
                        _wait(process, kill_after_seconds, capture_output)
                    _signal_group(process, signal.SIGKILL)
                raise
        except BaseException as condition:
            if process is not None:
                _signal_group(process, signal.SIGKILL)
                _reap(process)
            if isinstance(condition, subprocess.TimeoutExpired):
                raise ProcessTimeoutError(
                    f"{command[0]} exceeded its {timeout_seconds:g}s time limit."
                ) from condition
            raise

    return subprocess.CompletedProcess(command, process.returncode, stdout, stderr)
