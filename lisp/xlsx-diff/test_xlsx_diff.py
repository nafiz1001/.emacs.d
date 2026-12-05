import json
import os
import sys
from pathlib import Path
from typing import Protocol, cast

import pytest
from openpyxl import Workbook
from openpyxl.comments import Comment as XlComment
from openpyxl.formatting.rule import Rule
from openpyxl.workbook.defined_name import DefinedName
from openpyxl.worksheet.formula import ArrayFormula, DataTableFormula
from openpyxl.worksheet.table import Table as XlTable
from openpyxl.worksheet.table import TableStyleInfo
from openpyxl.worksheet.worksheet import Worksheet

sys.path.insert(0, str(Path(__file__).resolve().parent))
from xlsx_diff import (  # noqa: E402
    Cell,
    Comment,
    ConditionalFormat,
    Hyperlink,
    Item,
    Merge,
    Name,
    NumberFormat,
    SheetState,
    Table,
    dump_workbook,
    main,
)

# Templates live in the freezeman repo, not here. Set the variable to a folder of .xlsx files to run the real-template test.
VALID_TEMPLATES = Path(os.environ.get("XLSX_DIFF_TEMPLATES", "/nonexistent"))


def _new_sheet(title: str = "Data") -> tuple[Workbook, Worksheet]:
    wb = Workbook()
    ws = cast(Worksheet | None, wb.active)
    assert ws is not None
    ws.title = title
    return wb, ws


def _items(path: str) -> list[Item]:
    return list(dump_workbook(path))


def _make_workbook(path: Path, cell: str = "a", global_ref: str = "Data!$A$1:$A$5", local_ref: str = "Data!$B$1") -> str:
    wb, ws = _new_sheet()
    ws["A1"] = "header"
    ws["A2"] = cell
    global_names = cast(dict[str, DefinedName], wb.defined_names)
    global_names["GlobalRange"] = DefinedName("GlobalRange", attr_text=global_ref)
    local_names = cast(dict[str, DefinedName], ws.defined_names)
    local_names["LocalRange"] = DefinedName("LocalRange", attr_text=local_ref)
    wb.save(path)
    return str(path)


def test_dump_real_template():
    path = next(VALID_TEMPLATES.glob("*.xlsx"), None)
    if path is None:
        pytest.skip("XLSX_DIFF_TEMPLATES does not point to a folder with .xlsx files")
    items = _items(str(path))
    assert any(isinstance(item, SheetState) for item in items)


def test_single_cell_change(tmp_path: Path):
    old = _items(_make_workbook(tmp_path / "old.xlsx", cell="a"))
    new = _items(_make_workbook(tmp_path / "new.xlsx", cell="b"))
    assert [i for i in old if i not in new] == [Cell(sheet="Data", key="A2", value="'a'")]
    assert [i for i in new if i not in old] == [Cell(sheet="Data", key="A2", value="'b'")]


def test_named_range_change(tmp_path: Path):
    old = _items(_make_workbook(tmp_path / "old.xlsx"))
    new = _items(_make_workbook(tmp_path / "new.xlsx", global_ref="Data!$A$1:$A$9"))
    assert Name(sheet=None, key="GlobalRange", value="Data!$A$1:$A$5") in old
    assert [i for i in old if i not in new] == [Name(sheet=None, key="GlobalRange", value="Data!$A$1:$A$5")]
    assert [i for i in new if i not in old] == [Name(sheet=None, key="GlobalRange", value="Data!$A$1:$A$9")]

    newer = _items(_make_workbook(tmp_path / "newer.xlsx", local_ref="Data!$C$1"))
    assert [i for i in old if i not in newer] == [Name(sheet="Data", key="LocalRange", value="Data!$B$1")]
    assert [i for i in newer if i not in old] == [Name(sheet="Data", key="LocalRange", value="Data!$C$1")]


def test_sheet_state_comes_first_for_each_sheet(tmp_path: Path):
    wb, _ = _new_sheet("First")
    _ = cast(object, wb.create_sheet("Second"))
    path = tmp_path / "two.xlsx"
    wb.save(path)
    items = _items(str(path))
    assert items[0] == SheetState(sheet="First", key="state", value="visible")
    assert SheetState(sheet="Second", key="state", value="visible") in items


def _make_table_workbook(path: Path) -> str:
    wb, ws = _new_sheet()
    ws["A1"] = "Title"
    ws["A2"] = "note"
    ws["A3"], ws["B3"], ws["C3"] = "Name", "Index", "Volume"
    ws["A4"], ws["B4"], ws["C4"] = "s1", "i1", 5
    ws["E4"] = "no header"
    wb.save(path)
    return str(path)


def test_header_annotation(tmp_path: Path):
    items = _items(_make_table_workbook(tmp_path / "table.xlsx"))
    assert Cell(sheet="Data", key="A4", value="'s1'", header="Name") in items
    assert Cell(sheet="Data", key="B4", value="'i1'", header="Index") in items
    assert Cell(sheet="Data", key="C4", value="5", header="Volume") in items
    assert Cell(sheet="Data", key="A3", value="'Name'") in items
    assert Cell(sheet="Data", key="A1", value="'Title'") in items
    assert Cell(sheet="Data", key="A2", value="'note'") in items
    assert Cell(sheet="Data", key="E4", value="'no header'") in items


def test_no_header_row(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"], ws["B1"] = "a", "b"
    ws["A2"], ws["B2"] = "c", "d"
    path = tmp_path / "small.xlsx"
    wb.save(path)
    cells = [i for i in _items(str(path)) if isinstance(i, Cell)]
    assert len(cells) == 4
    assert all(cell.header is None for cell in cells)


def test_merge_item(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = "x"
    ws.merge_cells("A1:B1")
    path = tmp_path / "merge.xlsx"
    wb.save(path)
    assert Merge(sheet="Data", key="A1:B1") in _items(str(path))


def _make_formula_workbook(path: Path, array_text: str = "=A1:A3*B1:B3") -> str:
    wb, ws = _new_sheet()
    ws["C1"] = ArrayFormula("C1:C3", array_text)
    ws["E2"] = DataTableFormula("E2:E4", dt2D=False, r1="A1")
    wb.save(path)
    return str(path)


def test_formula_objects_are_stable(tmp_path: Path):
    path = _make_formula_workbook(tmp_path / "formula.xlsx")
    first = _items(path)
    second = _items(path)
    assert first == second
    assert Cell(sheet="Data", key="C1", value="ArrayFormula(ref='C1:C3', text='=A1:A3*B1:B3')") in first
    assert Cell(sheet="Data", key="E2", value="DataTableFormula(ref='E2:E4', r1='A1')") in first
    assert not any(" at 0x" in json.dumps(item.to_json()) for item in first)


def test_array_formula_change(tmp_path: Path):
    old = _items(_make_formula_workbook(tmp_path / "old.xlsx"))
    new = _items(_make_formula_workbook(tmp_path / "new.xlsx", array_text="=A1:A3+B1:B3"))
    assert [i for i in old if i not in new] == [
        Cell(sheet="Data", key="C1", value="ArrayFormula(ref='C1:C3', text='=A1:A3*B1:B3')")
    ]
    assert [i for i in new if i not in old] == [
        Cell(sheet="Data", key="C1", value="ArrayFormula(ref='C1:C3', text='=A1:A3+B1:B3')")
    ]


def test_main_prints_json_lines(tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]):
    path = _make_table_workbook(tmp_path / "table.xlsx")
    monkeypatch.setattr(sys, "argv", ["xlsx_diff.py", path])
    assert main() == 0
    objects = [cast(dict[str, str | None], json.loads(line)) for line in capsys.readouterr().out.splitlines()]
    assert objects[0] == {"kind": "sheet-state", "sheet": "Data", "key": "state", "value": "visible"}
    assert {"kind": "cell", "sheet": "Data", "key": "A4", "value": "'s1'", "header": "Name"} in objects
    assert {"kind": "cell", "sheet": "Data", "key": "A3", "value": "'Name'", "header": None} in objects


def test_main_reports_unreadable_file(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
):
    missing = tmp_path / "missing.xlsx"
    monkeypatch.setattr(sys, "argv", ["xlsx_diff.py", str(missing)])
    assert main() == 1
    assert "cannot read" in capsys.readouterr().err


def _save(wb: Workbook, path: Path) -> str:
    wb.save(path)
    return str(path)


def test_comment_item(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = "x"
    ws["A1"].comment = XlComment("check this", "Ann")
    items = _items(_save(wb, tmp_path / "comment.xlsx"))
    assert Comment(sheet="Data", key="A1", value="'check this' author='Ann'") in items


def test_hyperlink_item_lists_only_set_fields(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = "site"
    ws["A1"].hyperlink = "https://example.com/a"
    ws["B1"] = "inside"
    ws["B1"].hyperlink = "#Data!C3"
    items = _items(_save(wb, tmp_path / "link.xlsx"))
    links = {i.key: i.value for i in items if isinstance(i, Hyperlink)}
    assert links["A1"] == "target='https://example.com/a'"
    assert "location=" not in links["A1"]
    assert "target=" in links["B1"] or "location=" in links["B1"]


def test_number_format_item_skips_general(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = 1
    ws["B1"] = 0.5
    ws["B1"].number_format = "0.00%"
    ws["C1"].number_format = "yyyy-mm-dd"
    items = _items(_save(wb, tmp_path / "format.xlsx"))
    formats = [i for i in items if isinstance(i, NumberFormat)]
    assert NumberFormat(sheet="Data", key="B1", value="'0.00%'") in formats
    assert NumberFormat(sheet="Data", key="C1", value="'yyyy-mm-dd'") in formats
    assert not any(i.key == "A1" for i in formats)


class _RuleSink(Protocol):
    """The part of openpyxl's `ConditionalFormattingList` that the tests use. Its stub has no types."""

    def add(self, range_string: str, cfRule: Rule) -> None: ...


def _make_rule_workbook(path: Path, extra_range: bool = False) -> str:
    wb, ws = _new_sheet()
    ws["A1"] = 1
    sink = cast(_RuleSink, cast(object, ws.conditional_formatting))
    sink.add("A2:C2", Rule(type="cellIs", operator="greaterThan", formula=["5"]))
    sink.add("A2:C2", Rule(type="expression", formula=["$A2=1"], stopIfTrue=True))
    if extra_range:
        sink.add("E2:E9", Rule(type="cellIs", operator="lessThan", formula=["0"]))
    return _save(wb, path)


def test_conditional_format_item_has_rules_in_priority_order(tmp_path: Path):
    items = _items(_make_rule_workbook(tmp_path / "rules.xlsx"))
    formats = [i for i in items if isinstance(i, ConditionalFormat)]
    assert formats == [
        ConditionalFormat(
            sheet="Data",
            key="A2:C2",
            value="type=cellIs operator=greaterThan formula=['5']; type=expression operator=None formula=['$A2=1'] stopIfTrue=True",
        )
    ]


def test_conditional_format_value_ignores_rules_on_other_ranges(tmp_path: Path):
    old = _items(_make_rule_workbook(tmp_path / "old.xlsx"))
    new = _items(_make_rule_workbook(tmp_path / "new.xlsx", extra_range=True))
    assert [i for i in old if i not in new] == []
    added = [i for i in new if i not in old]
    assert [(i.key, i.kind) for i in added] == [("E2:E9", "conditional-format")]


def test_table_item(tmp_path: Path):
    wb, ws = _new_sheet()
    ws.append(["Name", "Count"])
    ws.append(["a", 1])
    table = XlTable(displayName="Tbl", ref="A1:B2")
    table.tableStyleInfo = TableStyleInfo(name="TableStyleMedium9", showRowStripes=True)
    ws.add_table(table)
    items = _items(_save(wb, tmp_path / "table.xlsx"))
    assert Table(sheet="Data", key="Tbl", value="ref=A1:B2 columns=['Name', 'Count'] style=TableStyleMedium9") in items


def test_main_prints_value_for_new_kinds(tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]):
    wb, ws = _new_sheet()
    ws["A1"] = "x"
    ws["A1"].comment = XlComment("hi", "Ann")
    path = _save(wb, tmp_path / "comment.xlsx")
    monkeypatch.setattr(sys, "argv", ["xlsx_diff.py", path])
    assert main() == 0
    objects = [cast(dict[str, str | None], json.loads(line)) for line in capsys.readouterr().out.splitlines()]
    assert {"kind": "comment", "sheet": "Data", "key": "A1", "value": "'hi' author='Ann'"} in objects
