import argparse
import re
import sys
import unittest
from pathlib import Path

from process_runner import ProcessTimeoutError, run_bounded


MAX_LINES = 500
MAX_COLUMNS = 100
CODE_SUFFIXES = {".asd", ".lisp", ".py"}
MAX_DEFINITION_LINES = 80
MAX_DEFINITION_DEPTH = 2
DEFINITION = re.compile(r"\(def(?:un|macro|method|generic)\s+\S")
TOP_LEVEL_PROGN = re.compile(r"\(progn\b")
IN_PACKAGE = re.compile(r"\(in-package #?:?\"?([^)\"\s]+)")
INTERNAL_SYMBOL = re.compile(r"(ntop\.[a-z0-9.-]+)::[^\s()']", re.IGNORECASE)
LISP_TOKEN = re.compile(
    r'''(?P<skip>;[^\n]*|"(?:[^"\\]|\\.)*"|#\|.*?\|#|#\\.)'''
    r'''|(?P<open>\()|(?P<close>\))|(?P<unterminated>"|#\|)''',
    re.DOTALL,
)


def _code_files(root: Path) -> list[Path]:
    files = [root / "ntop.asd", root / "run-tests.lisp"]
    for directory in ("src", "t", "scripts"):
        files.extend(
            path for path in (root / directory).rglob("*")
            if path.is_file() and path.suffix in CODE_SUFFIXES
        )
    return sorted(set(path for path in files if path.is_file()))


def _check_file_limits(files: list[Path]) -> None:
    if not files:
        raise RuntimeError("No Common Lisp or Python source files were selected.")
    violations = []
    for path in files:
        lines = path.read_text(encoding="utf-8").splitlines()
        if len(lines) > MAX_LINES:
            violations.append(f"{path}: {len(lines)} lines exceeds {MAX_LINES}.")
        violations.extend(
            f"{path}:{number}: {len(line)} columns exceeds {MAX_COLUMNS}."
            for number, line in enumerate(lines, 1)
            if len(line) > MAX_COLUMNS
        )
    if violations:
        raise RuntimeError("\n".join(violations))
    print(f"Source limits passed for {len(files)} files.")


def _lists(text: str) -> list[tuple[int, int, int]]:
    stack, lists = [], []
    for token in LISP_TOKEN.finditer(text):
        if token["unterminated"]:
            raise ValueError("unterminated string or comment")
        if token["open"]:
            stack.append(token.start())
        elif token["close"]:
            if not stack:
                raise ValueError("unmatched closing parenthesis")
            start = stack.pop()
            lists.append((len(stack), start, token.start()))
    if stack:
        raise ValueError("unmatched opening parenthesis")
    return lists


def _long_definitions(text: str) -> list[int]:
    return [
        text.count("\n", 0, start) + 1
        for depth, start, end in _lists(text)
        if depth <= MAX_DEFINITION_DEPTH
        and text.count("\n", start, end) + 1 > MAX_DEFINITION_LINES
        and DEFINITION.match(text, start)
    ]


def _top_level_progns(text: str) -> list[int]:
    lines = text.split("\n")
    return [
        number
        for number, (previous, line) in enumerate(zip(["", *lines], lines), 1)
        if TOP_LEVEL_PROGN.match(line)
        and not previous.lstrip().startswith(("#+", "#-"))
    ]


def _internal_symbols(text: str) -> list[int]:
    package = IN_PACKAGE.search(text)
    own = package[1].lower() if package else ""
    return [
        text.count("\n", 0, reference.start()) + 1
        for reference in INTERNAL_SYMBOL.finditer(text)
        if reference[1].lower() != own
    ]


STRUCTURE_RULES = {
    "definition-length": _long_definitions,
    "top-level-progn": _top_level_progns,
    "internal-symbol": _internal_symbols,
}


def _structure_violations(root: Path) -> list[str]:
    files = sorted((root / "src").rglob("*.lisp"))
    if not files:
        raise RuntimeError("No Common Lisp sources were found under src.")
    violations = []
    for path in files:
        text = path.read_text(encoding="utf-8")
        name = path.relative_to(root)
        try:
            found = sorted(
                (line, rule) for rule, find in STRUCTURE_RULES.items() for line in find(text)
            )
        except ValueError as condition:
            raise RuntimeError(f"{name}: {condition}.") from condition
        violations.extend(f"{name}:{line}: {rule}" for line, rule in found)
    return violations


def _check_structure(root: Path) -> None:
    violations = _structure_violations(root)
    if violations:
        raise RuntimeError(
            "\n".join([f"{len(violations)} structure violations.", *violations])
        )
    print("Structure rules passed.")


def _check_python_supervisor(root: Path) -> None:
    suite = unittest.defaultTestLoader.discover(
        str(root / "t" / "python"), pattern="test_*.py"
    )
    count = suite.countTestCases()
    if count == 0:
        raise RuntimeError("No process-supervisor tests were discovered.")
    result = unittest.TextTestRunner(verbosity=2).run(suite)
    if not result.wasSuccessful():
        raise RuntimeError(
            f"Process-supervisor tests failed: {len(result.failures)} failures, "
            f"{len(result.errors)} errors, {count} selected."
        )


def _check_package_use(root: Path, sbcl: str) -> None:
    result = run_bounded(
        [sbcl, "--script", str(root / "scripts" / "check-package-use.lisp")],
        timeout_seconds=60,
        cwd=str(root),
    )
    if result.returncode != 0:
        raise RuntimeError(
            f"Package-use check failed with exit code {result.returncode}."
        )


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--root", type=Path, default=Path(__file__).resolve().parents[1])
    parser.add_argument("--sbcl", default="sbcl")
    arguments = parser.parse_args()
    root = arguments.root.resolve()
    _check_file_limits(_code_files(root))
    _check_structure(root)
    _check_python_supervisor(root)
    _check_package_use(root, arguments.sbcl)
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except (ProcessTimeoutError, RuntimeError) as condition:
        print(f"ERROR: {condition}", file=sys.stderr)
        raise SystemExit(1) from condition
