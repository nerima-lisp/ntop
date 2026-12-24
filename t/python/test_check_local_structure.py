import contextlib
import importlib.util
import io
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"


def _load_check_local():
    sys.path.insert(0, str(SCRIPTS))
    try:
        spec = importlib.util.spec_from_file_location(
            "check_local", SCRIPTS / "check-local.py"
        )
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        return module
    finally:
        sys.path.remove(str(SCRIPTS))


check_local = _load_check_local()


def _definition(lines, operator="defun", name="sample"):
    return "\n".join([f"({operator} {name} ()", *["  1"] * (lines - 2), "  2)"])


class StructureTestCase(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory(prefix="ntop-structure-")
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name).resolve()

    def write(self, text, name="src/sample.lisp"):
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")

    def assert_violations(self, text, *expected):
        self.write(text)
        self.assertEqual(
            check_local._structure_violations(self.root),
            [f"src/sample.lisp:{item}" for item in expected],
        )


class DefinitionLengthTests(StructureTestCase):
    def test_81_lines_fail_for_every_operator(self):
        for operator in ("defun", "defmacro", "defmethod", "defgeneric"):
            with self.subTest(operator=operator):
                self.assert_violations(
                    "\n" + _definition(81, operator) + "\n", "2: definition-length"
                )

    def test_exactly_80_lines_pass(self):
        self.assert_violations(_definition(80) + "\n")

    def test_docstring_and_blank_lines_count(self):
        text = '(defun sample ()\n  "doc' + "\n" * 78 + '"\n  1)\n'
        self.assert_violations(text, "1: definition-length")

    def test_other_operators_pass(self):
        self.assert_violations(_definition(81, "defparameter") + "\n")

    def test_two_enclosing_lists_fail_and_three_pass(self):
        nested = "(eval-when (:execute)\n (progn\n" + _definition(81) + "))\n"
        self.assert_violations(nested, "3: definition-length")
        self.assert_violations("(list\n" + nested + ")\n")

    def test_parentheses_in_strings_comments_and_characters_do_not_close(self):
        for noise in ('  "\\")"', "  ; )", "  #| ) |#", "  #\\)"):
            with self.subTest(noise=noise):
                text = _definition(81).replace("  1", noise, 1)
                self.assert_violations(text + "\n", "1: definition-length")

    def test_definitions_in_comments_and_strings_pass(self):
        long_text = _definition(81)
        for text in (
            f"#|\n{long_text}\n|#\n",
            f'(defvar *text* "\n{long_text}\n")\n',
            "; " + long_text.replace("\n", "\n; ") + "\n",
        ):
            with self.subTest(start=text[:10]):
                self.assert_violations(text)


class TopLevelPrognTests(StructureTestCase):
    def test_progn_at_line_start_fails(self):
        self.assert_violations("(progn\n  1)\n\n(progn 2)\n",
                               "1: top-level-progn", "4: top-level-progn")

    def test_progn_directly_after_feature_condition_passes(self):
        for condition in ("#+darwin", "#-darwin", "  #+(or darwin linux)"):
            with self.subTest(condition=condition):
                self.assert_violations(f"{condition}\n(progn\n  1)\n")

    def test_blank_or_comment_line_after_feature_condition_fails(self):
        for between in ("", "; note"):
            with self.subTest(between=between):
                self.assert_violations(f"#+darwin\n{between}\n(progn 1)\n",
                                       "3: top-level-progn")

    def test_indented_commented_and_longer_names_pass(self):
        self.assert_violations(" (progn 1)\n; (progn 1)\n(prognosis 1)\n")

    def test_line_start_inside_comment_or_string_fails(self):
        for text in ("#|\n(progn 1)\n|#\n", '"\n(progn 1)\n"\n'):
            with self.subTest(text=text):
                self.assert_violations(text, "2: top-level-progn")


class InternalSymbolTests(StructureTestCase):
    HEADER = "(in-package #:ntop.ui)\n"

    def test_every_reference_to_another_package_fails(self):
        self.assert_violations(
            self.HEADER + "(list ntop.app::a\n ntop.cpu::b NTOP.CPU::C)\n",
            "2: internal-symbol", "3: internal-symbol", "3: internal-symbol",
        )

    def test_package_names_with_digits_and_hyphens(self):
        for package in ("ntop.app-x", "ntop.app2", "NTOP.APP-X2"):
            with self.subTest(package=package):
                self.assert_violations(
                    self.HEADER + f"{package}::a\n", "2: internal-symbol"
                )
                self.assert_violations(f"(in-package #:{package})\n{package}::a\n")

    def test_comments_and_strings_fail(self):
        self.assert_violations(
            self.HEADER + '; ntop.app::a\n"ntop.app::b"\n#| ntop.app::c |#\n',
            "2: internal-symbol", "3: internal-symbol", "4: internal-symbol",
        )

    def test_own_package_passes_in_any_case_and_designator(self):
        for designator in ("#:ntop.ui", ":ntop.ui", '"NTOP.UI"', "ntop.ui"):
            with self.subTest(designator=designator):
                self.assert_violations(
                    f"(in-package {designator})\n(list ntop.ui::a NTOP.UI::B)\n"
                )

    def test_file_without_in_package_fails(self):
        self.assert_violations("(list ntop.ui::a)\n", "1: internal-symbol")

    def test_public_references_and_other_systems_pass(self):
        self.assert_violations(
            self.HEADER + "(list ntop.app:a sb-impl::b sb-thread::c)\n"
        )


class StructureCheckTests(StructureTestCase):
    def test_only_lisp_files_under_src_are_checked_in_order(self):
        for name in ("t/a.lisp", "scripts/a.lisp", "src/a.py", "src/b/c.lisp", "src/a.lisp"):
            self.write("(progn 1)\n", name)
        self.assertEqual(
            check_local._structure_violations(self.root),
            ["src/a.lisp:1: top-level-progn", "src/b/c.lisp:1: top-level-progn"],
        )

    def test_missing_sources_fail(self):
        with self.assertRaisesRegex(RuntimeError, "No Common Lisp sources"):
            check_local._structure_violations(self.root)

    def test_unterminated_source_fails(self):
        for text in ('(list "open)\n', "#| open\n", "(defun open ()\n", "1)\n"):
            with self.subTest(text=text):
                self.write(text)
                with self.assertRaisesRegex(RuntimeError, r"src/sample\.lisp: "):
                    check_local._structure_violations(self.root)

    def run_main(self):
        with (
            mock.patch.object(sys, "argv", ["check-local.py", "--root", str(self.root)]),
            mock.patch.object(check_local, "_check_python_supervisor") as supervisor,
            mock.patch.object(check_local, "_check_package_use") as package_use,
            contextlib.redirect_stdout(io.StringIO()),
        ):
            result = check_local.main()
        supervisor.assert_called_once()
        package_use.assert_called_once()
        return result

    def test_main_fails_for_each_rule_and_passes_without_violations(self):
        for text, line in (
            (_definition(81) + "\n", "src/sample.lisp:1: definition-length"),
            ("(progn 1)\n", "src/sample.lisp:1: top-level-progn"),
            ("(list ntop.ui::a)\n", "src/sample.lisp:1: internal-symbol"),
        ):
            with self.subTest(line=line):
                self.write(text)
                with self.assertRaises(RuntimeError) as raised:
                    self.run_main()
                self.assertIn(line, str(raised.exception).splitlines())
        self.write(_definition(80) + "\n")
        self.assertEqual(self.run_main(), 0)


if __name__ == "__main__":
    unittest.main()
