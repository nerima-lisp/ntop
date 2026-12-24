import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "e2e"))

from btm_reference import require_reference_btm
from wp15b_measure_support import (
    TerminalGrid,
    infer_layout,
    layout_marker_row,
)


class TerminalGridTests(unittest.TestCase):
    def test_device_status_request_does_not_invalidate_screen(self):
        grid = TerminalGrid(2, 8)

        self.assertTrue(grid.feed(b"screen\x1b[6n"))
        self.assertEqual(grid.signature()[0], "screen  ")


class LayoutMarkerTests(unittest.TestCase):
    def test_default_marker_row_is_found_from_the_screen(self):
        grid = TerminalGrid(48, 160)
        grid.feed("\x1b[1;1H┌ CPU".encode())
        grid.feed("\x1b[13;1H┌ Network".encode())
        grid.feed("\x1b[25;1H┌ Processes".encode())

        self.assertEqual(layout_marker_row(grid, "default"), 12)
        self.assertIsNone(layout_marker_row(grid, "expanded"))
        self.assertEqual(infer_layout(grid)[0], "default")

    def test_expanded_marker_row_is_found_from_the_screen(self):
        grid = TerminalGrid(48, 160)
        grid.feed("\x1b[7;1H┌ Processes".encode())

        self.assertEqual(layout_marker_row(grid, "expanded"), 6)
        self.assertEqual(infer_layout(grid)[0], "expanded")

    def test_duplicate_marker_rows_do_not_identify_a_layout(self):
        grid = TerminalGrid(48, 160)
        grid.feed("\x1b[13;1H┌ Network\x1b[20;1H┌ Network".encode())

        self.assertIsNone(layout_marker_row(grid, "default"))
        self.assertIsNone(infer_layout(grid)[0])


class ReferenceBtmTests(unittest.TestCase):
    def _btm(self, output, exit_code=0):
        program = f"import sys; print({output!r}); sys.exit({exit_code})"
        return [sys.executable, "-c", program]

    def test_the_reference_version_is_accepted(self):
        self.assertEqual(require_reference_btm(self._btm("bottom 0.15.0")), "bottom 0.15.0")

    def test_any_other_version_is_refused(self):
        for output in ("bottom 0.14.9", "bottom 0.15.1", "bottom 0.15.0-nightly", ""):
            with self.subTest(output=output):
                with self.assertRaisesRegex(ValueError, "Expected 'bottom 0.15.0'"):
                    require_reference_btm(self._btm(output))

    def test_a_failing_btm_is_refused(self):
        with self.assertRaisesRegex(ValueError, "Expected 'bottom 0.15.0'"):
            require_reference_btm(self._btm("bottom 0.15.0", exit_code=1))


if __name__ == "__main__":
    unittest.main()
