import subprocess
from pathlib import Path

VERSION_FILE = Path(__file__).with_name("BTM_VERSION")


def require_reference_btm(command: list[str]) -> str:
    expected = f"bottom {VERSION_FILE.read_text(encoding='utf-8').strip()}"
    result = subprocess.run(
        [*command, "--version"],
        capture_output=True,
        check=False,
        timeout=30,
    )
    reported = (result.stdout + result.stderr).decode("utf-8", errors="replace").strip()
    if result.returncode != 0 or reported != expected:
        raise ValueError(f"Expected {expected!r}; btm reported {reported!r}")
    return reported
