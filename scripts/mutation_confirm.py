from __future__ import annotations

from pathlib import Path

from mutation_exec import RunResult, _execute_project, _run_mutant
from mutation_lisp import Mutation


DRIVER_ERROR_EXIT_CODE = 20


def _dependent_compile_failure(
    mutation: Mutation, result: RunResult
) -> tuple[str, str] | None:
    if (
        result.result != "runner-error"
        or result.returncode != DRIVER_ERROR_EXIT_CODE
        or result.error_stage != "production-load"
        or result.compile_file is None
        or result.compile_error is None
        or result.compile_file == mutation.source
    ):
        return None
    compile_file = Path(result.compile_file)
    if compile_file.is_absolute() or compile_file.parts[:1] != ("src",):
        return None
    return result.compile_file, result.compile_error


def run_confirmed_mutant(
    root: Path,
    mutation: Mutation,
    tests: list[Path],
    support: list[Path],
    sbcl: str,
    baseline_selected_count: int | None,
    baseline_runnable_count: int | None,
    empty_test_control: bool,
) -> RunResult:
    """Run MUTATION; kill a compile failure in another source file only if it is the cause.

    The unmutated project with empty tests must load after the failure, and a second
    run of the mutant must fail with the same error in the same file. Any other
    outcome stays a runner error.
    """

    def run() -> RunResult:
        return _run_mutant(
            root,
            mutation,
            tests,
            support,
            sbcl,
            baseline_selected_count,
            baseline_runnable_count,
            empty_test_control,
        )

    first = run()
    failure = _dependent_compile_failure(mutation, first)
    if empty_test_control or failure is None:
        return first
    control = _execute_project(root, tests, support, sbcl, True)
    if control.result != "empty-control-confirmed":
        first.error_message = (
            f"{first.error_message} (the unmutated empty-test control also failed)"
        )
        return first
    if _dependent_compile_failure(mutation, run()) != failure:
        first.error_message = f"{first.error_message} (a second run did not repeat it)"
        return first
    first.result = "failed"
    return first
