# /// script
# dependencies = ["openpyxl"]
# ///
"""Print the comparable parts of an Excel workbook as JSON Lines, for `xlsx-diff.el`.

Each line is one JSON object, one item of the workbook. Every object has the fields `kind`,
`sheet` (`null` for a workbook-level item) and `key`. The `kind` selects the extra fields.
`kind` and `key` together with `sheet` identify the item in the workbook.

To add a kind of item, add a subclass of `Item` and an extractor, and put the extractor in
`SHEET_EXTRACTORS` or `WORKBOOK_EXTRACTORS`.

Tests: lisp/xlsx-diff/test_xlsx_diff.py.
"""
import argparse
import json
import sys
from collections.abc import Callable, Iterable, Iterator
from dataclasses import dataclass
from datetime import date, time
from typing import ClassVar, cast, override

from openpyxl import Workbook, load_workbook
from openpyxl.cell.cell import Cell as XlCell
from openpyxl.cell.cell import MergedCell as XlMergedCell
from openpyxl.formatting.rule import Rule
from openpyxl.utils import get_column_letter
from openpyxl.workbook.defined_name import DefinedName
from openpyxl.worksheet.datavalidation import DataValidation
from openpyxl.worksheet.formula import ArrayFormula, DataTableFormula
from openpyxl.worksheet.table import Table as XlTable
from openpyxl.worksheet.table import TableColumn
from openpyxl.worksheet.worksheet import Worksheet

_HEADER_SCAN_ROWS = 20
_MIN_HEADER_CELLS = 3
_DEFAULT_NUMBER_FORMAT = "General"

JsonObject = dict[str, str | None]


@dataclass(frozen=True)
class Item:
    """One comparable part of a workbook.

    Attributes:
        sheet: The sheet title, or `None` for a workbook-level item.
        key: The text that identifies the item inside its sheet.
    """

    kind: ClassVar[str]
    sheet: str | None
    key: str

    def to_json(self) -> JsonObject:
        """Return the fields of the item, with its kind, for one JSON line."""
        return {"kind": self.kind, "sheet": self.sheet, "key": self.key}


@dataclass(frozen=True)
class ValueItem(Item):
    """An item that has a text value, which the comparison reads.

    Attributes:
        value: The text that describes the item. Two items with the same key differ if their values differ.
    """

    value: str

    @override
    def to_json(self) -> JsonObject:
        return {**super().to_json(), "value": self.value}


@dataclass(frozen=True)
class SheetState(ValueItem):
    """The visibility of a sheet. The key is always `state`. The Elisp Model takes the sheet order from these."""

    kind: ClassVar[str] = "sheet-state"


@dataclass(frozen=True)
class Cell(Item):
    """A cell that has a value. The key is the coordinate.

    Attributes:
        value: The formatted value, see `_format_value`.
        header: The header text of the column, for a cell below the header row of the sheet.
    """

    kind: ClassVar[str] = "cell"
    value: str
    header: str | None = None

    @override
    def to_json(self) -> JsonObject:
        return {**super().to_json(), "value": self.value, "header": self.header}


@dataclass(frozen=True)
class Merge(Item):
    """A merged range. The key is the range."""

    kind: ClassVar[str] = "merge"


# Tests of the kinds below: lisp/xlsx-diff/test_xlsx_diff.py.
@dataclass(frozen=True)
class Comment(ValueItem):
    """The comment (note) of a cell. The key is the coordinate."""

    kind: ClassVar[str] = "comment"


@dataclass(frozen=True)
class Hyperlink(ValueItem):
    """The hyperlink of a cell. The key is the coordinate."""

    kind: ClassVar[str] = "hyperlink"


@dataclass(frozen=True)
class NumberFormat(ValueItem):
    """The number format of a cell, if it is not `General`. The key is the coordinate."""

    kind: ClassVar[str] = "number-format"


@dataclass(frozen=True)
class Validation(ValueItem):
    """A data validation. The key is its `sqref`."""

    kind: ClassVar[str] = "validation"


@dataclass(frozen=True)
class ConditionalFormat(ValueItem):
    """The conditional formatting rules of a range. The key is the `sqref`."""

    kind: ClassVar[str] = "conditional-format"


@dataclass(frozen=True)
class Table(ValueItem):
    """An Excel table. The key is the table name."""

    kind: ClassVar[str] = "table"


@dataclass(frozen=True)
class Name(ValueItem):
    """A defined name. The key is the name. `sheet` is `None` for a workbook-level name."""

    kind: ClassVar[str] = "name"


def _format_name(name: DefinedName) -> str:
    """Format the target of a defined name as `<reference>` with its optional flags.

    Args:
        name: The defined name (named range) to format.

    Returns:
        The text for the target, without the name itself.
    """
    text = str(cast(object, name.attr_text))
    if name.hidden:
        text += " [hidden]"
    if name.comment:
        text += f" comment={name.comment!r}"
    return text


def _format_value(value: object) -> str:
    """Format a cell value so that the same content always gives the same text.

    Args:
        value: The value of a cell, as openpyxl loads it without `data_only`.

    Returns:
        ISO text for a date or time, the fields of an array or data table formula,
        and `repr()` for any other value.
    """
    if isinstance(value, (date, time)):
        return value.isoformat()
    # These classes have no __repr__, so repr() shows a memory address that changes on each load.
    if isinstance(value, ArrayFormula):
        return f"ArrayFormula(ref={str(cast(object, value.ref))!r}, text={value.text!r})"
    if isinstance(value, DataTableFormula):
        fields = ", ".join(f"{key}={text!r}" for key, text in value if key != "t")
        return f"DataTableFormula({fields})"
    return repr(value)


def _sorted_names(names: Iterable[DefinedName]) -> list[DefinedName]:
    """Sort defined names alphabetically so that their internal order never shows as a change."""
    return sorted(names, key=lambda n: n.name)


def _find_header_row(ws: Worksheet) -> int | None:
    """Find the header row of a sheet: the row with the most non-empty text cells in the first rows.

    Args:
        ws: The worksheet to inspect.

    Returns:
        The row number, or `None` if no row has at least `_MIN_HEADER_CELLS` text cells.
        On a tie, the first row wins.
    """
    best_row, best_count = None, 0
    for row_number, row in enumerate(ws.iter_rows(max_row=_HEADER_SCAN_ROWS), start=1):
        count = sum(1 for cell in row if isinstance(cell.value, str) and cell.value.strip())
        if count > best_count:
            best_row, best_count = row_number, count
    return best_row if best_count >= _MIN_HEADER_CELLS else None


def _column_headers(ws: Worksheet, header_row: int) -> dict[str, str]:
    """Map each column letter to the stripped header text in `header_row`."""
    headers: dict[str, str] = {}
    for row in ws.iter_rows(min_row=header_row, max_row=header_row):
        for column_number, cell in enumerate(row, start=1):
            if isinstance(cell.value, str) and cell.value.strip():
                headers[get_column_letter(column_number)] = cell.value.strip()
    return headers


def extract_sheet_state(ws: Worksheet) -> list[Item]:
    """Return the `SheetState` of the sheet."""
    return [SheetState(sheet=ws.title, key="state", value=str(cast(object, ws.sheet_state)))]


def _cells(ws: Worksheet) -> Iterator[tuple[str, XlCell | XlMergedCell]]:
    """Yield `(coordinate, cell)` for each cell of the used range, row by row.

    This includes empty cells that have a format, and the cells that a merge covers.
    """
    for row_number, row in enumerate(ws.iter_rows(), start=1):
        for column_number, cell in enumerate(row, start=1):
            yield f"{get_column_letter(column_number)}{row_number}", cell


def extract_cells(ws: Worksheet) -> list[Item]:
    """Return a `Cell` for each cell with a value, row by row.

    A cell below the header row (see `_find_header_row`) gets the header text of its column.
    """
    header_row = _find_header_row(ws)
    headers = _column_headers(ws, header_row) if header_row is not None else {}
    cells: list[Item] = []
    for key, cell in _cells(ws):
        if cell.value is None:
            continue
        below_header = header_row is not None and cell.row > header_row
        header = headers.get(get_column_letter(cell.column)) if below_header else None
        cells.append(Cell(sheet=ws.title, key=key, value=_format_value(cell.value), header=header))
    return cells


def extract_comments(ws: Worksheet) -> list[Item]:
    """Return a `Comment` for each cell that has a comment, row by row."""
    return [
        Comment(sheet=ws.title, key=key, value=f"{cell.comment.text!r} author={cast(object, cell.comment.author)!r}")
        for key, cell in _cells(ws)
        if cell.comment is not None
    ]


def extract_hyperlinks(ws: Worksheet) -> list[Item]:
    """Return a `Hyperlink` for each cell that has a hyperlink, row by row.

    The value lists the fields that are not `None`.
    """
    hyperlinks: list[Item] = []
    for key, cell in _cells(ws):
        link = cell.hyperlink
        if link is None:
            continue
        fields = {"target": link.target, "location": link.location, "tooltip": link.tooltip, "display": link.display}
        value = " ".join(f"{name}={text!r}" for name, text in fields.items() if text is not None)
        hyperlinks.append(Hyperlink(sheet=ws.title, key=key, value=value))
    return hyperlinks


def extract_number_formats(ws: Worksheet) -> list[Item]:
    """Return a `NumberFormat` for each cell with a format other than `General`, row by row."""
    return [
        NumberFormat(sheet=ws.title, key=key, value=repr(cell.number_format))
        for key, cell in _cells(ws)
        if cell.number_format != _DEFAULT_NUMBER_FORMAT
    ]


def extract_merges(ws: Worksheet) -> list[Item]:
    """Return a `Merge` for each merged range, sorted by range."""
    merged = cast(Iterable[object], ws.merged_cells.ranges)
    ranges = sorted(str(r) for r in merged)
    return [Merge(sheet=ws.title, key=text) for text in ranges]


def extract_validations(ws: Worksheet) -> list[Item]:
    """Return a `Validation` for each data validation, in sheet order."""
    validations: list[Item] = []
    for dv in cast(Iterable[DataValidation], ws.data_validations.dataValidation):
        value = f"type={cast(object, dv.type)} formula1={cast(object, dv.formula1)}"
        validations.append(Validation(sheet=ws.title, key=str(cast(object, dv.sqref)), value=value))
    return validations


def _format_rule(rule: Rule) -> str:
    """Format a conditional formatting rule without its priority and `dxfId`.

    Both are indexes: they change when an unrelated rule or style is added. The order of the rules
    keeps the priority information (see `extract_conditional_formats`).
    """
    text = f"type={cast(object, rule.type)} operator={cast(object, rule.operator)} formula={list(cast(Iterable[object], rule.formula))}"
    if rule.stopIfTrue:
        text += " stopIfTrue=True"
    if rule.text is not None:
        text += f" text={rule.text!r}"
    return text


def extract_conditional_formats(ws: Worksheet) -> list[Item]:
    """Return a `ConditionalFormat` for each range that has rules, in sheet order.

    The value joins the rules in priority order with `; `.
    """
    formats: list[Item] = []
    for formatting in ws.conditional_formatting:
        rules = sorted(cast(Iterable[Rule], formatting.rules), key=lambda rule: rule.priority)
        value = "; ".join(_format_rule(rule) for rule in rules)
        formats.append(ConditionalFormat(sheet=ws.title, key=str(cast(object, formatting.sqref)), value=value))
    return formats


def extract_tables(ws: Worksheet) -> list[Item]:
    """Return a `Table` for each Excel table of the sheet, in sheet order."""
    tables: list[Item] = []
    for table in cast(Iterable[XlTable], ws.tables.values()):
        columns = [column.name for column in cast(Iterable[TableColumn], table.tableColumns)]
        style = table.tableStyleInfo.name if table.tableStyleInfo is not None else None
        value = f"ref={cast(object, table.ref)} columns={columns} style={style}"
        if table.totalsRowCount:
            value += f" totals={table.totalsRowCount}"
        tables.append(Table(sheet=ws.title, key=cast(str, table.name), value=value))
    return tables


def extract_sheet_names(ws: Worksheet) -> list[Item]:
    """Return a `Name` for each defined name of the sheet, sorted by name."""
    names = cast(dict[str, DefinedName], ws.defined_names)
    return [Name(sheet=ws.title, key=n.name, value=_format_name(n)) for n in _sorted_names(names.values())]


def extract_workbook_names(wb: Workbook) -> list[Item]:
    """Return a `Name` for each workbook-level defined name, sorted by name."""
    names = cast(dict[str, DefinedName], wb.defined_names)
    return [Name(sheet=None, key=n.name, value=_format_name(n)) for n in _sorted_names(names.values())]


# `extract_sheet_state` must come first: the Elisp Model takes the sheet order from it.
SHEET_EXTRACTORS: list[Callable[[Worksheet], Iterable[Item]]] = [
    extract_sheet_state,
    extract_cells,
    extract_comments,
    extract_hyperlinks,
    extract_number_formats,
    extract_merges,
    extract_validations,
    extract_conditional_formats,
    extract_tables,
    extract_sheet_names,
]
WORKBOOK_EXTRACTORS: list[Callable[[Workbook], Iterable[Item]]] = [
    extract_workbook_names,
]


def dump_workbook(path: str) -> Iterator[Item]:
    """Yield the items of the workbook: the sheet items of each sheet, then the workbook items.

    Formulas appear as formula text. Values use `repr()` so that `"1"` and `1` differ.

    Args:
        path: Path to the `.xlsx` or `.xlsm` file.

    Yields:
        The items, with the sheets in workbook order.
    """
    wb = load_workbook(path, data_only=False)
    for ws in wb.worksheets:
        for extract_sheet in SHEET_EXTRACTORS:
            yield from extract_sheet(ws)
    for extract_workbook in WORKBOOK_EXTRACTORS:
        yield from extract_workbook(wb)


def main() -> int:
    """Print the workbook given on the command line as JSON Lines.

    Returns:
        0 on success, 1 on an unreadable file. A bad command line exits with code 2.
    """
    parser = argparse.ArgumentParser(description="Print an Excel workbook as JSON Lines for xlsx-diff.el.")
    _ = parser.add_argument("workbook", help="Path to the .xlsx or .xlsm file.")
    args = parser.parse_args()
    workbook = cast(str, args.workbook)
    try:
        for item in dump_workbook(workbook):
            print(json.dumps(item.to_json(), ensure_ascii=False))
    except Exception as e:
        print(f"xlsx_diff: cannot read {workbook}: {e}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
