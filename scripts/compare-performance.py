"""Compare the collection cost and memory use of two ntop sources on this Mac.

Exit status: 0 every threshold holds, 1 a threshold fails, 2 the comparison could not be made.
"""

import argparse
import importlib.util
import json
import os
import pty
import select
import shutil
import signal
import statistics
import struct
import subprocess
import sys
import tempfile
import time
from pathlib import Path
from typing import Optional

from process_runner import run_bounded, sigterm_as_exit


ROOT = Path(__file__).resolve().parents[1]
SOURCE_PATHS = ("ntop.asd", "src", "scripts/build.lisp")
SETS = 3
ITERATIONS = 10
INTERVAL_MS = 700
RSS_SECONDS = 60
TERMINAL_COLUMNS = 180
TERMINAL_ROWS = 50
MAX_CPU_COLLECTOR_RATIO = 0.40
MAX_TOTAL_CPU_RATIO = 0.80
MAX_RSS_MIB = 160
REQUIRED_COLLECTORS = ("cpu", "process")


class MeasurementError(RuntimeError):
    pass


def parse_observations(output: str) -> dict:
    """Read the probe's lines into per-iteration CPU times, core counts and failures."""
    cpu: dict[int, dict[str, int]] = {}
    cores: dict[int, int] = {}
    processes: list[int] = []
    unavailable: set[str] = set()
    for line in output.splitlines():
        fields = line.split()
        if not fields or fields[0] != "NTOP_PERF":
            continue
        if fields[1] == "cpu":
            passed = cpu.setdefault(int(fields[2]), {})
            if fields[3] in passed:
                raise MeasurementError(
                    f"Collector {fields[3]} reported iteration {fields[2]} twice."
                )
            passed[fields[3]] = int(fields[4])
        elif fields[1] == "cores":
            cores[int(fields[2])] = int(fields[3])
        elif fields[1] == "processes":
            processes.append(int(fields[3]))
        elif fields[1] == "unavailable":
            unavailable.add(fields[2])
    return {"cpu": cpu, "cores": cores, "processes": processes, "unavailable": unavailable}


def _ratio(head: float, base: float) -> float:
    if base <= 0 or head <= 0:
        raise MeasurementError("A collector used no measurable CPU time.")
    return head / base


def set_ratios(base: dict, head: dict) -> tuple[float, float]:
    """Return the CPU collector ratio and the all-collector ratio of one alternating set."""
    failed = base["unavailable"] | head["unavailable"]
    if base["unavailable"] != head["unavailable"] or failed & set(REQUIRED_COLLECTORS):
        raise MeasurementError(f"Collectors were unavailable: {sorted(failed)}.")
    for side in (base, head):
        if side["cpu"].keys() != set(range(ITERATIONS)):
            raise MeasurementError("The probe did not report every iteration.")
    passes = [set(passed) for side in (base, head) for passed in side["cpu"].values()]
    reported = set().union(*passes)
    partial = reported - set.intersection(*passes)
    if partial:
        raise MeasurementError(f"Collectors missed some passes: {sorted(partial)}.")
    if not set(REQUIRED_COLLECTORS) <= reported:
        raise MeasurementError(f"The probe must report {', '.join(REQUIRED_COLLECTORS)}.")

    def median_cpu(side: dict) -> float:
        return statistics.median(passed["cpu"] for passed in side["cpu"].values())

    def median_total(side: dict) -> float:
        return statistics.median(sum(passed.values()) for passed in side["cpu"].values())

    return (
        _ratio(median_cpu(head), median_cpu(base)),
        _ratio(median_total(head), median_total(base)),
    )


def frequency_cores(observations: list[dict]) -> int:
    """Return the number of cores with a frequency, which every pass must agree on."""
    counts = [side["cores"].get(number, 0) for side in observations for number in range(ITERATIONS)]
    if 0 in counts or len(set(counts)) != 1:
        raise MeasurementError(f"Core frequencies were not read in every pass: {counts}.")
    return counts[0]


def verdict(report: dict) -> int:
    cores = report["frequency_cores"]
    holds = (
        report["cpu_collector_ratio"] <= MAX_CPU_COLLECTOR_RATIO
        and report["total_cpu_ratio"] <= MAX_TOTAL_CPU_RATIO
        and report["max_rss_mib"] <= MAX_RSS_MIB
        and cores["head"] == cores["base"]
    )
    return 0 if holds else 1


def _log(message: str) -> None:
    print(f"compare-performance: {message}", file=sys.stderr, flush=True)


def _host_state() -> dict:
    state = {"load_average": [round(value, 2) for value in os.getloadavg()]}
    battery = subprocess.run(
        ["pmset", "-g", "batt"], capture_output=True, text=True, timeout=30, check=False
    )
    state["power"] = battery.stdout.split("'")[1] if "'" in battery.stdout else "unknown"
    return state


def _checked(command: list[str], label: str, **options) -> subprocess.CompletedProcess:
    result = run_bounded(command, timeout_seconds=1800, capture_output=True, **options)
    if result.returncode != 0:
        sys.stderr.write((result.stdout or "")[-4000:] + (result.stderr or "")[-4000:])
        raise MeasurementError(f"{label} failed with exit code {result.returncode}.")
    return result


def extract_source(ref: Optional[str], destination: Path) -> None:
    """Copy the sources of REF, or of the current files when REF is None, to DESTINATION."""
    destination.mkdir(parents=True)
    if ref is None:
        for name in SOURCE_PATHS:
            source, target = ROOT / name, destination / name
            target.parent.mkdir(parents=True, exist_ok=True)
            if source.is_dir():
                shutil.copytree(source, target)
            else:
                shutil.copyfile(source, target)
        return
    archive = destination.with_suffix(".tar")
    _checked(
        ["git", "-C", str(ROOT), "archive", "--format=tar", f"--output={archive}",
         "--end-of-options", ref, *SOURCE_PATHS],
        f"Reading revision {ref}",
    )
    _checked(["tar", "-xf", str(archive), "-C", str(destination)], "Unpacking the revision")


def _environment(resolve, tree: Path, fasl: Path) -> dict[str, str]:
    env, _ = resolve(tree)
    env["ASDF_OUTPUT_TRANSLATIONS"] = (
        f'(:output-translations (t ("{fasl}/" :implementation :**/ :*.*.*)) '
        ":ignore-inherited-configuration)"
    )
    return env


def run_probe(env: dict[str, str], tree: Path, iterations: int) -> str:
    env = dict(env, NTOP_PERF_ITERATIONS=str(iterations),
               NTOP_PERF_INTERVAL_MS=str(INTERVAL_MS))
    probe = ROOT / "scripts" / "compare-performance-probe.lisp"
    return _checked(
        ["sbcl", "--script", str(probe)], "Collection probe", env=env, cwd=str(tree)
    ).stdout


def build_executable(env: dict[str, str], tree: Path) -> Path:
    output = _checked(
        ["sbcl", "--script", str(tree / "scripts" / "build.lisp")],
        "Executable build", env=env, cwd=str(tree),
    ).stdout
    for line in output.splitlines():
        if line.startswith("NTOP_BUILD_OUTPUT="):
            executable = Path(line.partition("=")[2])
            if executable.is_file() and os.access(executable, os.X_OK):
                return executable
    raise MeasurementError("The build did not produce an executable.")


def _drain(terminal: int, seconds: float) -> int:
    """Read and discard terminal output for SECONDS; return the number of bytes read."""
    received = 0
    deadline = time.monotonic() + seconds
    while (remaining := deadline - time.monotonic()) > 0:
        if select.select([terminal], [], [], remaining)[0]:
            try:
                chunk = os.read(terminal, 65536)
            except OSError:
                chunk = b""
            if not chunk:
                time.sleep(remaining)
                break
            received += len(chunk)
    return received


def max_rss_mib(executable: Path) -> float:
    """Run ntop in a terminal and return the largest resident size seen once a second."""
    import fcntl
    import termios

    child, terminal = pty.fork()
    if child == 0:
        try:
            size = struct.pack("HHHH", TERMINAL_ROWS, TERMINAL_COLUMNS, 0, 0)
            fcntl.ioctl(0, termios.TIOCSWINSZ, size)
            os.environ["TERM"] = "xterm-256color"
            os.execv(executable, [str(executable), "--rate", str(INTERVAL_MS)])
        finally:
            os._exit(127)
    reaped = False
    try:
        peak_kib = 0
        received = 0
        for _ in range(RSS_SECONDS):
            received += _drain(terminal, 1.0)
            reaped = os.waitpid(child, os.WNOHANG)[0] != 0
            if reaped:
                raise MeasurementError("ntop exited during the memory measurement.")
            sample = subprocess.run(
                ["ps", "-o", "rss=", "-p", str(child)],
                capture_output=True, text=True, timeout=30, check=True,
            )
            peak_kib = max(peak_kib, int(sample.stdout))
        if not received:
            raise MeasurementError("ntop drew nothing during the memory measurement.")
        return peak_kib / 1024
    finally:
        if not reaped:
            os.kill(child, signal.SIGTERM)
            for _ in range(50):
                _drain(terminal, 0.1)
                if os.waitpid(child, os.WNOHANG)[0]:
                    break
            else:
                os.kill(child, signal.SIGKILL)
                os.waitpid(child, 0)
        os.close(terminal)


def _load_resolver():
    spec = importlib.util.spec_from_file_location(
        "darwin_workflow", ROOT / "scripts" / "darwin-workflow.py"
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.resolve_source_registry


def measure(base_ref: str, head_ref: Optional[str], work: Path) -> dict:
    if sys.platform != "darwin":
        raise MeasurementError("This comparison needs macOS.")
    work.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="compare-", dir=work) as directory:
        return _measure_in(Path(directory).resolve(), base_ref, head_ref)


def _measure_in(run: Path, base_ref: str, head_ref: Optional[str]) -> dict:
    _log(f"working in {run}")
    conditions = {"start": _host_state()}
    resolve = _load_resolver()
    trees = {"base": run / "base", "head": run / "head"}
    extract_source(base_ref, trees["base"])
    extract_source(head_ref, trees["head"])
    environments = {}
    for side, tree in trees.items():
        _log(f"compiling {side}")
        environments[side] = _environment(resolve, tree, run / "fasl")
        run_probe(environments[side], tree, 0)

    observations: dict[str, list[dict]] = {"base": [], "head": []}
    sets = []
    for number in range(SETS):
        order = ("base", "head") if number % 2 == 0 else ("head", "base")
        for side in order:
            _log(f"set {number + 1} of {SETS}: {side}")
            output = run_probe(environments[side], trees[side], ITERATIONS)
            observations[side].append(parse_observations(output))
        cpu_ratio, total_ratio = set_ratios(
            observations["base"][-1], observations["head"][-1]
        )
        sets.append({
            "cpu_collector_ratio": cpu_ratio,
            "total_cpu_ratio": total_ratio,
            **_host_state(),
        })

    _log("building the head executable")
    executable = build_executable(environments["head"], trees["head"])
    _log(f"sampling resident memory for {RSS_SECONDS} seconds")
    rss = max_rss_mib(executable)
    conditions["end"] = _host_state()
    conditions["processes"] = statistics.median_low(
        [count for side in observations["head"] for count in side["processes"]]
    )
    return {
        "cpu_collector_ratio": statistics.median(entry["cpu_collector_ratio"] for entry in sets),
        "total_cpu_ratio": statistics.median(entry["total_cpu_ratio"] for entry in sets),
        "max_rss_mib": rss,
        "frequency_cores": {
            side: frequency_cores(observations[side]) for side in ("base", "head")
        },
        "sets": sets,
        "conditions": conditions,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--base-ref", required=True)
    parser.add_argument("--head-ref", help="compare this revision instead of the current files")
    parser.add_argument("--work-dir", type=Path, default=Path(tempfile.gettempdir()),
                        help="where to create the temporary directory of this run")
    arguments = parser.parse_args()
    try:
        with sigterm_as_exit():
            report = measure(arguments.base_ref, arguments.head_ref, arguments.work_dir)
        status = verdict(report)
    except Exception as condition:  # Status 1 is reserved for a failed threshold.
        _log(f"could not measure: {type(condition).__name__}: {condition}")
        return 2
    print(json.dumps(report, indent=2))
    return status


if __name__ == "__main__":
    raise SystemExit(main())
