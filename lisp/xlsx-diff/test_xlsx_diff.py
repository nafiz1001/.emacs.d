import json
import os
import sys
from pathlib import Path
from typing import Protocol, cast

import pytest
from openpyxl import Workbook, load_workbook
from openpyxl.cell.cell import Cell as XlCell
from openpyxl.comments import Comment as XlComment
from openpyxl.formatting.rule import Rule
from openpyxl.workbook.defined_name import DefinedName
from openpyxl.worksheet.formula import ArrayFormula, DataTableFormula
from openpyxl.worksheet.table import Table as XlTable
from openpyxl.worksheet.table import TableStyleInfo
from openpyxl.worksheet.worksheet import Worksheet

sys.path.insert(0, str(Path(__file__).resolve().parent))
from xlsx_diff import (  # noqa: E402
    SHEET_EXTRACTORS,
    WORKBOOK_EXTRACTORS,
    Cell,
    Change,
    Comment,
    ConditionalFormat,
    Hyperlink,
    Item,
    Merge,
    Name,
    NumberFormat,
    SheetState,
    Table,
    align_rows,
    compare_workbooks,
    main,
    worksheets_of,
)

# Templates live in the freezeman repo, not here. Set the variable to a folder of .xlsx files to run the real-template test.
VALID_TEMPLATES = Path(os.environ.get("XLSX_DIFF_TEMPLATES", "/nonexistent"))


def _new_sheet(title: str = "Data") -> tuple[Workbook, Worksheet]:
    wb = Workbook()
    ws = cast(Worksheet | None, wb.active)
    assert ws is not None
    ws.title = title
    return wb, ws


def _cell(ws: Worksheet, coordinate: str) -> XlCell:
    """Return the one cell at `coordinate`.

    The openpyxl stubs type `ws[...]` with the tuple of a range too, which has no cell attributes.
    """
    cell = cast(object, ws[coordinate])
    assert isinstance(cell, XlCell)
    return cell


def _save(wb: Workbook, path: Path) -> str:
    wb.save(path)
    return str(path)


def _items(path: str) -> list[Item]:
    """Run every extractor on the workbook at `path`, as the comparison does."""
    wb = load_workbook(path, data_only=False)
    items: list[Item] = []
    for ws in worksheets_of(wb):
        for extract_sheet in SHEET_EXTRACTORS:
            items.extend(extract_sheet(ws))
    for extract_workbook in WORKBOOK_EXTRACTORS:
        items.extend(extract_workbook(wb))
    return items


def _rows_workbook(path: Path, rows: list[list[object]], title: str = "Data") -> str:
    """Save a workbook whose first sheet has `rows`, one list for each row from row 1."""
    wb, ws = _new_sheet(title)
    for row in rows:
        ws.append(row)
    return _save(wb, path)


def _changes(old: str, new: str) -> list[Change]:
    return list(compare_workbooks(old, new))


def _summary(change: Change) -> tuple[str, str, str | None, str, str | None, str | None]:
    return (change.type, change.kind, change.sheet, change.key, change.old, change.new)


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


# --- Extractors -------------------------------------------------------------------------------


def test_extract_real_template():
    path = next(VALID_TEMPLATES.glob("*.xlsx"), None)
    if path is None:
        pytest.skip("XLSX_DIFF_TEMPLATES does not point to a folder with .xlsx files")
    items = _items(str(path))
    assert any(isinstance(item, SheetState) for item in items)


def test_cell_items_have_row_and_column(tmp_path: Path):
    items = _items(_make_workbook(tmp_path / "book.xlsx"))
    assert Cell(sheet="Data", key="A2", value="'a'", row=2, column=1) in items


def test_name_items(tmp_path: Path):
    items = _items(_make_workbook(tmp_path / "book.xlsx"))
    assert Name(sheet=None, key="GlobalRange", value="Data!$A$1:$A$5") in items
    assert Name(sheet="Data", key="LocalRange", value="Data!$B$1") in items


def test_sheet_state_comes_first_for_each_sheet(tmp_path: Path):
    wb, _ = _new_sheet("First")
    _ = cast(object, wb.create_sheet("Second"))
    items = _items(_save(wb, tmp_path / "two.xlsx"))
    assert items[0] == SheetState(sheet="First", key="state", value="visible")
    assert SheetState(sheet="Second", key="state", value="visible") in items


def _make_table_workbook(path: Path) -> str:
    wb, ws = _new_sheet()
    ws["A1"] = "Title"
    ws["A2"] = "note"
    ws["A3"], ws["B3"], ws["C3"] = "Name", "Index", "Volume"
    ws["A4"], ws["B4"], ws["C4"] = "s1", "i1", 5
    ws["E4"] = "no header"
    return _save(wb, path)


def test_header_annotation(tmp_path: Path):
    items = _items(_make_table_workbook(tmp_path / "table.xlsx"))
    assert Cell(sheet="Data", key="A4", value="'s1'", header="Name", row=4, column=1) in items
    assert Cell(sheet="Data", key="B4", value="'i1'", header="Index", row=4, column=2) in items
    assert Cell(sheet="Data", key="C4", value="5", header="Volume", row=4, column=3) in items
    assert Cell(sheet="Data", key="A3", value="'Name'", row=3, column=1) in items
    assert Cell(sheet="Data", key="A1", value="'Title'", row=1, column=1) in items
    assert Cell(sheet="Data", key="E4", value="'no header'", row=4, column=5) in items


def test_no_header_row(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"], ws["B1"] = "a", "b"
    ws["A2"], ws["B2"] = "c", "d"
    cells = [i for i in _items(_save(wb, tmp_path / "small.xlsx")) if isinstance(i, Cell)]
    assert len(cells) == 4
    assert all(cell.header is None for cell in cells)


def test_merge_item(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = "x"
    ws.merge_cells("A1:B1")
    assert Merge(sheet="Data", key="A1:B1") in _items(_save(wb, tmp_path / "merge.xlsx"))


def _make_formula_workbook(path: Path, array_text: str = "=A1:A3*B1:B3") -> str:
    wb, ws = _new_sheet()
    ws["C1"] = ArrayFormula("C1:C3", array_text)
    ws["E2"] = DataTableFormula("E2:E4", dt2D=False, r1="A1")
    return _save(wb, path)


def test_formula_objects_are_stable(tmp_path: Path):
    path = _make_formula_workbook(tmp_path / "formula.xlsx")
    first = _items(path)
    second = _items(path)
    assert first == second
    assert Cell(sheet="Data", key="C1", value="ArrayFormula(ref='C1:C3', text='=A1:A3*B1:B3')", row=1, column=3) in first
    assert Cell(sheet="Data", key="E2", value="DataTableFormula(ref='E2:E4', r1='A1')", row=2, column=5) in first
    assert not any(" at 0x" in repr(item) for item in first)


def test_comment_item(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["B3"] = "x"
    _cell(ws, "B3").comment = XlComment("check this", "Ann")
    items = _items(_save(wb, tmp_path / "comment.xlsx"))
    assert Comment(sheet="Data", key="B3", value="'check this' author='Ann'", row=3, column=2) in items


def test_hyperlink_item_lists_only_set_fields(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = "site"
    _cell(ws, "A1").hyperlink = "https://example.com/a"
    ws["B1"] = "inside"
    _cell(ws, "B1").hyperlink = "#Data!C3"
    items = _items(_save(wb, tmp_path / "link.xlsx"))
    links = {i.key: i for i in items if isinstance(i, Hyperlink)}
    assert links["A1"].value == "target='https://example.com/a'"
    assert (links["A1"].row, links["A1"].column) == (1, 1)
    assert "location=" not in links["A1"].value
    assert "target=" in links["B1"].value or "location=" in links["B1"].value


def test_number_format_item_skips_general(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = 1
    ws["B1"] = 0.5
    _cell(ws, "B1").number_format = "0.00%"
    _cell(ws, "C1").number_format = "yyyy-mm-dd"
    items = _items(_save(wb, tmp_path / "format.xlsx"))
    formats = [i for i in items if isinstance(i, NumberFormat)]
    assert NumberFormat(sheet="Data", key="B1", value="'0.00%'", row=1, column=2) in formats
    assert NumberFormat(sheet="Data", key="C1", value="'yyyy-mm-dd'", row=1, column=3) in formats
    assert not any(i.key == "A1" for i in formats)


def test_number_format_item_skips_locale_tagged_general(tmp_path: Path):
    wb, ws = _new_sheet()
    ws["A1"] = 1
    _cell(ws, "A1").number_format = "[$-1009]General"
    ws["B1"] = 2
    _cell(ws, "B1").number_format = "[$-409]mmmm d"
    ws["C1"] = 3
    _cell(ws, "C1").number_format = "[$€-407]General"
    items = _items(_save(wb, tmp_path / "format.xlsx"))
    formats = {i.key: i.value for i in items if isinstance(i, NumberFormat)}
    assert formats == {"B1": "'[$-409]mmmm d'", "C1": "'[$€-407]General'"}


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


def test_table_item(tmp_path: Path):
    wb, ws = _new_sheet()
    ws.append(["Name", "Count"])
    ws.append(["a", 1])
    table = XlTable(displayName="Tbl", ref="A1:B2")
    table.tableStyleInfo = TableStyleInfo(name="TableStyleMedium9", showRowStripes=True)
    ws.add_table(table)
    items = _items(_save(wb, tmp_path / "table.xlsx"))
    assert Table(sheet="Data", key="Tbl", value="ref=A1:B2 columns=['Name', 'Count'] style=TableStyleMedium9") in items


# --- Row alignment ----------------------------------------------------------------------------


def _sheet_of(path: str) -> Worksheet:
    ws = cast(Worksheet | None, load_workbook(path).active)
    assert ws is not None
    return ws


def test_align_rows_identical_maps_each_row_to_itself(tmp_path: Path):
    path = _rows_workbook(tmp_path / "a.xlsx", [["a"], ["b"], ["c"]])
    ws = _sheet_of(path)
    assert align_rows(ws, ws) == {1: 1, 2: 2, 3: 3}


def test_align_rows_insert_shifts_the_rows_below(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["a"], ["b"], ["c"]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["a"], ["b"], ["x"], ["c"]])
    assert align_rows(_sheet_of(old), _sheet_of(new)) == {1: 1, 2: 2, 3: 4}


def test_align_rows_delete_has_no_partner(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["a"], ["b"], ["c"]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["a"], ["c"]])
    assert align_rows(_sheet_of(old), _sheet_of(new)) == {1: 1, 3: 2}


def test_align_rows_pairs_by_position_in_a_replace_block(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["a"], ["b"], ["c"], ["d"]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["a"], ["B"], ["d"]])
    assert align_rows(_sheet_of(old), _sheet_of(new)) == {1: 1, 2: 2, 4: 3}


# --- Comparison -------------------------------------------------------------------------------


def test_compare_single_cell_change(tmp_path: Path):
    changes = _changes(
        _make_workbook(tmp_path / "old.xlsx", cell="a"), _make_workbook(tmp_path / "new.xlsx", cell="b")
    )
    assert [_summary(c) for c in changes] == [("changed", "cell", "Data", "A2", "'a'", "'b'")]
    assert (changes[0].row, changes[0].column, changes[0].old_key) == (2, 1, None)


def test_compare_identical_is_empty(tmp_path: Path):
    path = _make_workbook(tmp_path / "book.xlsx")
    assert _changes(path, path) == []


def test_compare_named_range_change(tmp_path: Path):
    old = _make_workbook(tmp_path / "old.xlsx")
    changes = _changes(old, _make_workbook(tmp_path / "new.xlsx", global_ref="Data!$A$1:$A$9"))
    assert [_summary(c) for c in changes] == [
        ("changed", "name", None, "GlobalRange", "Data!$A$1:$A$5", "Data!$A$1:$A$9")
    ]
    assert (changes[0].row, changes[0].column) == (None, None)
    changes = _changes(old, _make_workbook(tmp_path / "newer.xlsx", local_ref="Data!$C$1"))
    assert [_summary(c) for c in changes] == [("changed", "name", "Data", "LocalRange", "Data!$B$1", "Data!$C$1")]


def test_compare_array_formula_change(tmp_path: Path):
    changes = _changes(
        _make_formula_workbook(tmp_path / "old.xlsx"),
        _make_formula_workbook(tmp_path / "new.xlsx", array_text="=A1:A3+B1:B3"),
    )
    assert [_summary(c) for c in changes] == [
        (
            "changed",
            "cell",
            "Data",
            "C1",
            "ArrayFormula(ref='C1:C3', text='=A1:A3*B1:B3')",
            "ArrayFormula(ref='C1:C3', text='=A1:A3+B1:B3')",
        )
    ]


def test_compare_added_removed_changed_cells(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["same", "old"], ["x", None, "gone"]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["same", "new"], ["x", "fresh"]])
    changes = _changes(old, new)
    assert [_summary(c) for c in changes] == [
        ("changed", "cell", "Data", "B1", "'old'", "'new'"),
        ("removed", "cell", "Data", "C2", "'gone'", None),
        ("added", "cell", "Data", "B2", None, "'fresh'"),
    ]


def test_compare_same_key_in_two_sheets_is_two_items(tmp_path: Path):
    def make(path: Path, second: int) -> str:
        wb, ws = _new_sheet("A")
        ws["A1"] = 1
        other = cast(Worksheet, wb.create_sheet("B"))
        other["A1"] = second
        return _save(wb, path)

    changes = _changes(make(tmp_path / "old.xlsx", 1), make(tmp_path / "new.xlsx", 2))
    assert [_summary(c) for c in changes] == [("changed", "cell", "B", "A1", "1", "2")]


def _header_workbook(path: Path, header: str, value: str) -> str:
    wb, ws = _new_sheet()
    ws.append(["Name", header, "Volume"])
    ws.append(["s1", value, 5])
    return _save(wb, path)


def test_compare_header_only_change_is_flagged(tmp_path: Path):
    changes = _changes(_header_workbook(tmp_path / "old.xlsx", "Old", "v"), _header_workbook(tmp_path / "new.xlsx", "New", "v"))
    by_key = {c.key: c for c in changes}
    # The header cell itself changes in value. The cell below it changes only by header.
    assert by_key["B1"].header_only is False
    below = by_key["B2"]
    assert (below.type, below.old, below.new) == ("changed", "'v'", "'v'")
    assert (below.old_header, below.new_header, below.header_only) == ("Old", "New", True)


def test_compare_value_and_header_change_is_not_header_only(tmp_path: Path):
    changes = _changes(_header_workbook(tmp_path / "old.xlsx", "Old", "v"), _header_workbook(tmp_path / "new.xlsx", "New", "w"))
    below = next(c for c in changes if c.key == "B2")
    assert below.header_only is False
    assert (below.old, below.new) == ("'v'", "'w'")


def test_compare_sheet_order_new_sheets_then_removed_sheets(tmp_path: Path):
    def make(path: Path, titles: list[str]) -> str:
        wb = Workbook()
        first = cast(Worksheet, wb.active)
        first.title = titles[0]
        first["A1"] = 1
        for title in titles[1:]:
            sheet = cast(Worksheet, wb.create_sheet(title))
            sheet["A1"] = 1
        return _save(wb, path)

    old = make(tmp_path / "old.xlsx", ["Gone", "Kept"])
    new = make(tmp_path / "new.xlsx", ["Zed", "Kept"])
    states = [(c.type, c.sheet) for c in _changes(old, new) if c.kind == "sheet-state"]
    assert states == [("added", "Zed"), ("removed", "Gone")]


def test_compare_workbook_names_come_last(tmp_path: Path):
    old = _make_workbook(tmp_path / "old.xlsx", cell="a")
    new = _make_workbook(tmp_path / "new.xlsx", cell="b", global_ref="Data!$A$1:$A$9")
    kinds = [(c.kind, c.sheet) for c in _changes(old, new)]
    assert kinds == [("cell", "Data"), ("name", None)]


def test_compare_inserted_row_is_one_row_change(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["h1", "h2"], ["a", 1], ["b", 2], ["c", 3]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["h1", "h2"], ["a", 1], ["x", 9], ["b", 2], ["c", 3]])
    changes = _changes(old, new)
    assert len(changes) == 1
    row = changes[0]
    assert (row.type, row.kind, row.key, row.row, row.column) == ("added", "row", "3", 3, None)
    assert (row.old, row.new) == (None, "A='x' B=9")


def test_compare_deleted_row_is_one_row_change(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["a", 1], ["b", 2], ["c", 3]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["a", 1], ["c", 3]])
    changes = _changes(old, new)
    assert [_summary(c) for c in changes] == [("removed", "row", "Data", "2", "A='b' B=2", None)]
    assert changes[0].row == 2


def test_compare_shifted_row_with_changed_cell_has_old_key(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["h1", "h2"], ["a", 1], ["b", 2], ["c", 3]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["h1", "h2"], ["a", 1], ["x", 9], ["b", 2], ["c", 4]])
    changes = _changes(old, new)
    assert [c.kind for c in changes] == ["cell", "row"]
    cell = changes[0]
    assert (cell.type, cell.key, cell.old_key, cell.row, cell.column) == ("changed", "B5", "B4", 5, 2)
    assert (cell.old, cell.new) == ("3", "4")


def test_compare_removed_cell_in_shifted_row_uses_new_row(tmp_path: Path):
    old = _rows_workbook(tmp_path / "old.xlsx", [["h1", "h2", "h3"], ["a", 1, "p"], ["b", 2, "q"]])
    new = _rows_workbook(tmp_path / "new.xlsx", [["h1", "h2", "h3"], ["x", 9, "z"], ["a", 1, "p"], ["b", None, "Q"]])
    changes = _changes(old, new)
    cells = [c for c in changes if c.kind == "cell"]
    assert [(c.type, c.key, c.old_key, c.row) for c in cells] == [
        ("removed", "B4", "B3", 4),
        ("changed", "C4", "C3", 4),
    ]


def test_compare_comment_follows_its_aligned_row(tmp_path: Path):
    def make(path: Path, rows: list[list[object]], note: str) -> str:
        wb, ws = _new_sheet()
        for row in rows:
            ws.append(row)
        target = ws.max_row
        ws.cell(row=target, column=1).comment = XlComment(note, "Ann")
        return _save(wb, path)

    old = make(tmp_path / "old.xlsx", [["a"], ["b"], ["c"]], "old note")
    new = make(tmp_path / "new.xlsx", [["a"], ["b"], ["x"], ["c"]], "new note")
    changes = _changes(old, new)
    kinds = [(c.type, c.kind, c.key) for c in changes]
    assert ("added", "row", "3") in kinds
    comment = next(c for c in changes if c.kind == "comment")
    assert (comment.type, comment.key, comment.old_key) == ("changed", "A4", "A3")
    assert comment.old == "'old note' author='Ann'"
    assert len(changes) == 2


def test_compare_added_sheet_is_row_changes(tmp_path: Path):
    def make(path: Path, with_second: bool) -> str:
        wb, ws = _new_sheet("One")
        ws["A1"] = 1
        if with_second:
            second = cast(Worksheet, wb.create_sheet("Two"))
            second["A1"], second["B1"] = "x", "y"
        return _save(wb, path)

    changes = _changes(make(tmp_path / "old.xlsx", False), make(tmp_path / "new.xlsx", True))
    assert [_summary(c) for c in changes] == [
        ("added", "sheet-state", "Two", "state", None, "visible"),
        ("added", "row", "Two", "1", None, "A='x' B='y'"),
    ]


def test_compare_conditional_format_ignores_rules_on_other_ranges(tmp_path: Path):
    changes = _changes(
        _make_rule_workbook(tmp_path / "old.xlsx"), _make_rule_workbook(tmp_path / "new.xlsx", extra_range=True)
    )
    assert [(c.type, c.kind, c.key) for c in changes] == [("added", "conditional-format", "E2:E9")]


# --- Command line -----------------------------------------------------------------------------


def _run_main(monkeypatch: pytest.MonkeyPatch, *paths: str) -> int:
    monkeypatch.setattr(sys, "argv", ["xlsx_diff.py", *paths])
    return main()


def test_main_prints_json_lines(tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]):
    old = _make_workbook(tmp_path / "old.xlsx", cell="a")
    new = _make_workbook(tmp_path / "new.xlsx", cell="b")
    assert _run_main(monkeypatch, old, new) == 0
    objects = [cast(dict[str, object], json.loads(line)) for line in capsys.readouterr().out.splitlines()]
    assert objects == [
        {
            "type": "changed",
            "kind": "cell",
            "sheet": "Data",
            "key": "A2",
            "old_key": None,
            "row": 2,
            "column": 1,
            "old": "'a'",
            "new": "'b'",
            "old_header": None,
            "new_header": None,
            "header_only": False,
        }
    ]


def test_main_prints_nothing_for_identical_files(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
):
    path = _make_workbook(tmp_path / "book.xlsx")
    assert _run_main(monkeypatch, path, path) == 0
    assert capsys.readouterr().out == ""


def test_main_reports_unreadable_file(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
):
    good = _make_workbook(tmp_path / "good.xlsx")
    missing = tmp_path / "missing.xlsx"
    assert _run_main(monkeypatch, good, str(missing)) == 1
    err = capsys.readouterr().err
    assert "cannot read" in err
    assert "missing.xlsx" in err


def test_main_rejects_one_argument(tmp_path: Path, monkeypatch: pytest.MonkeyPatch):
    path = _make_workbook(tmp_path / "book.xlsx")
    with pytest.raises(SystemExit) as exit_info:
        _ = _run_main(monkeypatch, path)
    assert exit_info.value.code == 2

