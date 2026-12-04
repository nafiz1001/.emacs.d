import os
import sys
from pathlib import Path

from openpyxl import Workbook
from openpyxl.workbook.defined_name import DefinedName
from openpyxl.worksheet.formula import ArrayFormula, DataTableFormula

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent))
from xlsx_textconv import dump_workbook  # noqa: E402

# Templates live in the freezeman repo, not here. Set the variable to a folder of .xlsx files to run the real-template test.
VALID_TEMPLATES = Path(os.environ.get("XLSX_DIFF_TEMPLATES", "/nonexistent"))


def _make_workbook(path: Path, cell: str = "a", global_ref: str = "Data!$A$1:$A$5", local_ref: str = "Data!$B$1") -> str:
    wb = Workbook()
    ws = wb.active
    assert ws is not None
    ws.title = "Data"
    ws["A1"] = "header"
    ws["A2"] = cell
    wb.defined_names["GlobalRange"] = DefinedName("GlobalRange", attr_text=global_ref)
    ws.defined_names["LocalRange"] = DefinedName("LocalRange", attr_text=local_ref)
    wb.save(path)
    return str(path)


def test_dump_real_template():
    path = next(VALID_TEMPLATES.glob("*.xlsx"), None)
    if path is None:
        pytest.skip("XLSX_DIFF_TEMPLATES does not point to a folder with .xlsx files")
    lines = list(dump_workbook(str(path)))
    assert any(line.startswith("=== Sheet: ") for line in lines)
    assert any("!A1:" in line or "!B1:" in line for line in lines) or len(lines) > 1


def test_single_cell_change(tmp_path):
    old = list(dump_workbook(_make_workbook(tmp_path / "old.xlsx", cell="a")))
    new = list(dump_workbook(_make_workbook(tmp_path / "new.xlsx", cell="b")))
    assert [l for l in old if l not in new] == ["Data!A2: 'a'"]
    assert [l for l in new if l not in old] == ["Data!A2: 'b'"]


def test_named_range_change(tmp_path):
    old = list(dump_workbook(_make_workbook(tmp_path / "old.xlsx")))
    new = list(dump_workbook(_make_workbook(tmp_path / "new.xlsx", global_ref="Data!$A$1:$A$9")))
    assert "name GlobalRange: Data!$A$1:$A$5" in old
    assert [l for l in old if l not in new] == ["name GlobalRange: Data!$A$1:$A$5"]
    assert [l for l in new if l not in old] == ["name GlobalRange: Data!$A$1:$A$9"]

    newer = list(dump_workbook(_make_workbook(tmp_path / "newer.xlsx", local_ref="Data!$C$1")))
    assert [l for l in old if l not in newer] == ["Data name LocalRange: Data!$B$1"]
    assert [l for l in newer if l not in old] == ["Data name LocalRange: Data!$C$1"]


def test_by_column_order(tmp_path):
    wb = Workbook()
    ws = wb.active
    assert ws is not None
    ws.title = "Data"
    ws["A1"], ws["B1"], ws["A2"], ws["B2"] = "a1", "b1", "a2", "b2"
    path = tmp_path / "order.xlsx"
    wb.save(path)

    def cells(by_column: bool) -> list[str]:
        return [l.split(":")[0] for l in dump_workbook(str(path), by_column=by_column) if l.startswith("Data!")]

    assert cells(False) == ["Data!A1", "Data!B1", "Data!A2", "Data!B2"]
    assert cells(True) == ["Data!A1", "Data!A2", "Data!B1", "Data!B2"]


def _make_table_workbook(path: Path) -> str:
    wb = Workbook()
    ws = wb.active
    assert ws is not None
    ws.title = "Data"
    ws["A1"] = "Title"
    ws["A2"] = "note"
    ws["A3"], ws["B3"], ws["C3"] = "Name", "Index", "Volume"
    ws["A4"], ws["B4"], ws["C4"] = "s1", "i1", 5
    ws["E4"] = "no header"
    wb.save(path)
    return str(path)


def test_by_column_header_annotation(tmp_path):
    path = _make_table_workbook(tmp_path / "table.xlsx")
    lines = list(dump_workbook(path, by_column=True))
    assert "Data!A4 [Name]: 's1'" in lines
    assert "Data!B4 [Index]: 'i1'" in lines
    assert "Data!C4 [Volume]: 5" in lines
    assert "Data!A3: 'Name'" in lines
    assert "Data!A1: 'Title'" in lines
    assert "Data!A2: 'note'" in lines
    assert "Data!E4: 'no header'" in lines


def test_row_mode_has_no_annotation(tmp_path):
    path = _make_table_workbook(tmp_path / "table.xlsx")
    assert not any("[" in l for l in dump_workbook(path) if l.startswith("Data!"))


def test_by_column_no_header_row(tmp_path):
    wb = Workbook()
    ws = wb.active
    assert ws is not None
    ws.title = "Data"
    ws["A1"], ws["B1"] = "a", "b"
    ws["A2"], ws["B2"] = "c", "d"
    path = tmp_path / "small.xlsx"
    wb.save(path)
    assert not any("[" in l for l in dump_workbook(str(path), by_column=True) if l.startswith("Data!"))


def _make_formula_workbook(path: Path, array_text: str = "=A1:A3*B1:B3") -> str:
    wb = Workbook()
    ws = wb.active
    assert ws is not None
    ws.title = "Data"
    ws["C1"] = ArrayFormula("C1:C3", array_text)
    ws["E2"] = DataTableFormula("E2:E4", dt2D=False, r1="A1")
    wb.save(path)
    return str(path)


def test_formula_objects_are_stable(tmp_path):
    path = _make_formula_workbook(tmp_path / "formula.xlsx")
    first = list(dump_workbook(path))
    second = list(dump_workbook(path))
    assert first == second
    assert "Data!C1: ArrayFormula(ref='C1:C3', text='=A1:A3*B1:B3')" in first
    assert "Data!E2: DataTableFormula(ref='E2:E4', r1='A1')" in first
    assert not any(" at 0x" in line for line in first)


def test_array_formula_change(tmp_path):
    old = list(dump_workbook(_make_formula_workbook(tmp_path / "old.xlsx")))
    new = list(dump_workbook(_make_formula_workbook(tmp_path / "new.xlsx", array_text="=A1:A3+B1:B3")))
    assert [l for l in old if l not in new] == ["Data!C1: ArrayFormula(ref='C1:C3', text='=A1:A3*B1:B3')"]
    assert [l for l in new if l not in old] == ["Data!C1: ArrayFormula(ref='C1:C3', text='=A1:A3+B1:B3')"]
