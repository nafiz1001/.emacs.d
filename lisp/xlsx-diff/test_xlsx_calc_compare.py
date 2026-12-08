"""Tests of the pyuno Python version check of xlsx_calc_compare.py.

The script exits at import if `uno` is missing, so the tests run it in a subprocess. A fake
`uno.py` that raises ImportError shows that the script passed the version check.

Run with `pytest lisp/xlsx-diff/test_xlsx_calc_compare.py` in the Nix devshell.
"""
import os
import subprocess
import sys
from pathlib import Path

SCRIPT = Path(__file__).resolve().parent / "xlsx_calc_compare.py"
RUNNING = (sys.version_info.major, sys.version_info.minor)
OTHER_MINOR = RUNNING[1] + 1


def _run(program_dir: Path) -> subprocess.CompletedProcess[str]:
    environment = dict(os.environ, PYTHONPATH=str(program_dir))
    return subprocess.run(
        [sys.executable, str(SCRIPT), "--soffice", "soffice", "old.xlsx", "new.xlsx"],
        capture_output=True,
        text=True,
        env=environment,
        check=False,
    )


def _fake_office(tmp_path: Path, library: bytes | None) -> Path:
    _ = (tmp_path / "uno.py").write_text("raise ImportError('fake uno')\n")
    if library is not None:
        _ = (tmp_path / "libpyuno.so").write_bytes(library)
    return tmp_path


def test_other_minor_version_stops_with_both_versions(tmp_path: Path):
    library = b"\x00libpython3.%d.so.1.0\x00" % OTHER_MINOR
    result = _run(_fake_office(tmp_path, library))
    assert result.returncode == 2
    assert f"needs Python 3.{OTHER_MINOR}" in result.stderr
    assert f"is 3.{RUNNING[1]}" in result.stderr
    assert "xlsx-diff-uno-python" in result.stderr


def test_same_version_passes_the_check(tmp_path: Path):
    library = b"\x00libpython%d.%d.so.1.0\x00" % RUNNING
    result = _run(_fake_office(tmp_path, library))
    assert result.returncode == 2
    assert "cannot import uno" in result.stderr


def test_library_without_version_passes_the_check(tmp_path: Path):
    result = _run(_fake_office(tmp_path, b"no version here"))
    assert result.returncode == 2
    assert "cannot import uno" in result.stderr


def test_no_library_passes_the_check(tmp_path: Path):
    result = _run(_fake_office(tmp_path, None))
    assert result.returncode == 2
    assert "cannot import uno" in result.stderr
