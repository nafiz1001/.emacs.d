# /// script
# dependencies = ["openpyxl"]
# ///
"""Compare two Excel workbooks and print the changes as JSON Lines.

Usage: `xlsx_diff.py OLD NEW`. Each output line is one JSON object, one change. Unchanged items
do not appear. The fields of a change are:

- `type`: `added`, `removed` or `changed`.
- `kind`: the kind of item, such as `cell`, `comment`, `merge` or `name`, or `row` for a whole
  row that exists on one side only.
- `sheet`: the sheet title, `null` for a workbook-level item.
- `key`: the key of the item in the new workbook, or in the old workbook if it is `removed`.
  A removed cell kind in a row that has a partner row takes the coordinate in the partner row.
  For a cell kind it is the coordinate. For a `row` change it is the row number.
- `old_key`: the key in the old workbook, only if it differs from `key` (the row moved), else `null`.
- `row`, `column`: the position of `key`, as numbers. `null` for a kind that has no cell position.
  A `row` change has `row` and no `column`.
- `old`, `new`: the text value on each side, `null` if the side has none or the kind has no value.
- `old_header`, `new_header`: the header text of the column of a `cell`, or `null`.
- `header_only`: `true` if only the header differs and the value is the same.

Rows are aligned before the comparison (see `align_rows`), so an inserted or deleted row is one
`row` change and the rows below it do not show as changed cells.

To add a kind of item, add a subclass of `Item` (or of `CellValueItem` for a part of a cell) and
an extractor, and put the extractor in `SHEET_EXTRACTORS` or `WORKBOOK_EXTRACTORS`.

Tests: test_xlsx_diff.py (same folder).
"""
import argparse
import difflib
import json
import re
import sys
from collections.abc import Callable, Iterable, Iterator
from dataclasses import dataclass, field
from datetime import date, time
from typing import ClassVar, cast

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
# A locale-only tag at the start of a number format: `[$-` and a hex LCID, with no currency symbol.
_LOCALE_TAG = re.compile(r"^\[\$-[0-9A-Fa-f]+\]")

ROW_KIND = "row"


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


@dataclass(frozen=True)
class ValueItem(Item):
    """An item that has a text value, which the comparison reads.

    Attributes:
        value: The text that describes the item. Two items with the same key differ if their values differ.
    """

    value: str


@dataclass(frozen=True)
class CellValueItem(ValueItem):
    """An item that belongs to one cell. The key is the coordinate.

    Attributes:
        row: The 1-based row number of the cell.
        column: The 1-based column number of the cell.
    """

    row: int = field(kw_only=True)
    column: int = field(kw_only=True)


@dataclass(frozen=True)
class SheetState(ValueItem):
    """The visibility of a sheet. The key is always `state`."""

    kind: ClassVar[str] = "sheet-state"


@dataclass(frozen=True)
class Cell(CellValueItem):
    """A cell that has a value.

    Attributes:
        value: The formatted value, see `_format_value`.
        header: The header text of the column, for a cell below the header row of the sheet.
    """

    kind: ClassVar[str] = "cell"
    header: str | None = None


@dataclass(frozen=True)
class Merge(Item):
    """A merged range. The key is the range."""

    kind: ClassVar[str] = "merge"


# Tests of the kinds below: test_xlsx_diff.py (same folder).
@dataclass(frozen=True)
class Comment(CellValueItem):
    """The comment (note) of a cell. The key is the coordinate."""

    kind: ClassVar[str] = "comment"


@dataclass(frozen=True)
class Hyperlink(CellValueItem):
    """The hyperlink of a cell. The key is the coordinate."""

    kind: ClassVar[str] = "hyperlink"


@dataclass(frozen=True)
class NumberFormat(CellValueItem):
    """The number format of a cell, if it is not `General` (see `_is_default_number_format`). The key is the coordinate."""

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
    return sorted(names, key=lambda n: cast(str, n.name))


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


def _cells(ws: Worksheet) -> Iterator[tuple[str, int, int, XlCell | XlMergedCell]]:
    """Yield `(coordinate, row, column, cell)` for each cell of the used range, row by row.

    This includes empty cells that have a format, and the cells that a merge covers.
    """
    for row_number, row in enumerate(ws.iter_rows(), start=1):
        for column_number, cell in enumerate(row, start=1):
            yield f"{get_column_letter(column_number)}{row_number}", row_number, column_number, cell


def extract_cells(ws: Worksheet) -> list[Item]:
    """Return a `Cell` for each cell with a value, row by row.

    A cell below the header row (see `_find_header_row`) gets the header text of its column.
    """
    header_row = _find_header_row(ws)
    headers = _column_headers(ws, header_row) if header_row is not None else {}
    cells: list[Item] = []
    for key, row, column, cell in _cells(ws):
        if cell.value is None:
            continue
        below_header = header_row is not None and row > header_row
        header = headers.get(get_column_letter(column)) if below_header else None
        cells.append(
            Cell(
                sheet=ws.title,
                key=key,
                value=_format_value(cell.value),
                header=header,
                row=row,
                column=column,
            )
        )
    return cells


def extract_comments(ws: Worksheet) -> list[Item]:
    """Return a `Comment` for each cell that has a comment, row by row."""
    return [
        Comment(
            sheet=ws.title,
            key=key,
            value=f"{cell.comment.text!r} author={cast(object, cell.comment.author)!r}",
            row=row,
            column=column,
        )
        for key, row, column, cell in _cells(ws)
        if cell.comment is not None
    ]


def extract_hyperlinks(ws: Worksheet) -> list[Item]:
    """Return a `Hyperlink` for each cell that has a hyperlink, row by row.

    The value lists the fields that are not `None`.
    """
    hyperlinks: list[Item] = []
    for key, row, column, cell in _cells(ws):
        link = cell.hyperlink
        if link is None:
            continue
        fields = {"target": link.target, "location": link.location, "tooltip": link.tooltip, "display": link.display}
        value = " ".join(f"{name}={text!r}" for name, text in fields.items() if text is not None)
        hyperlinks.append(Hyperlink(sheet=ws.title, key=key, value=value, row=row, column=column))
    return hyperlinks


def _is_default_number_format(number_format: str) -> bool:
    """Return whether the format is `General`, with or without a locale tag such as `[$-1009]`.

    Excel adds the locale tag of the editor to the formats it writes. On `General` the tag changes
    nothing, so a tagged `General` would show as a false change. On other formats, such as dates,
    the locale changes the text, so they keep the tag.
    """
    untagged = _LOCALE_TAG.sub("", number_format, count=1)
    return untagged == _DEFAULT_NUMBER_FORMAT


# Tests: test_xlsx_diff.py (same folder).
def extract_number_formats(ws: Worksheet) -> list[Item]:
    """Return a `NumberFormat` for each cell with a format other than `General`, row by row."""
    return [
        NumberFormat(sheet=ws.title, key=key, value=repr(cell.number_format), row=row, column=column)
        for key, row, column, cell in _cells(ws)
        if not _is_default_number_format(cell.number_format)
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
        rules = sorted(cast(Iterable[Rule], formatting.rules), key=lambda rule: cast(int, rule.priority))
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
    return [Name(sheet=ws.title, key=cast(str, n.name), value=_format_name(n)) for n in _sorted_names(names.values())]


def extract_workbook_names(wb: Workbook) -> list[Item]:
    """Return a `Name` for each workbook-level defined name, sorted by name."""
    names = cast(dict[str, DefinedName], wb.defined_names)
    return [Name(sheet=None, key=cast(str, n.name), value=_format_name(n)) for n in _sorted_names(names.values())]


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




@dataclass(frozen=True)
class Change:
    """One difference between the old and the new workbook.

    See the module docstring for the meaning of the fields.
    """

    type: str
    kind: str
    sheet: str | None
    key: str
    old_key: str | None = None
    row: int | None = None
    column: int | None = None
    old: str | None = None
    new: str | None = None
    old_header: str | None = None
    new_header: str | None = None
    header_only: bool = False

    def to_json(self) -> dict[str, str | int | bool | None]:
        """Return the fields of the change for one JSON line."""
        return {
            "type": self.type,
            "kind": self.kind,
            "sheet": self.sheet,
            "key": self.key,
            "old_key": self.old_key,
            "row": self.row,
            "column": self.column,
            "old": self.old,
            "new": self.new,
            "old_header": self.old_header,
            "new_header": self.new_header,
            "header_only": self.header_only,
        }


class WorkbookError(Exception):
    """A workbook file cannot be read."""


def _load(path: str) -> Workbook:
    """Load the workbook at `path`. Formulas stay as formula text.

    Raises:
        WorkbookError: If openpyxl cannot read the file.
    """
    try:
        return load_workbook(path, data_only=False)
    except Exception as e:
        raise WorkbookError(f"cannot read {path}: {e}") from e


def worksheets_of(wb: Workbook) -> list[Worksheet]:
    """Return the worksheets of a workbook that `load_workbook` read without `read_only`.

    The openpyxl stubs type `wb.worksheets` with the read-only and write-only sheet classes too.
    A workbook loaded without `read_only` has only `Worksheet`, so the filter removes nothing.
    """
    return [ws for ws in wb.worksheets if isinstance(ws, Worksheet)]


def _row_signatures(ws: Worksheet) -> list[tuple[tuple[int, str], ...]]:
    """Return one signature for each row 1..max_row: the `(column, formatted value)` of its cells that have a value."""
    signatures: list[tuple[tuple[int, str], ...]] = []
    for row in ws.iter_rows(min_row=1, max_row=ws.max_row):
        signatures.append(
            tuple(
                (column, _format_value(cell.value))
                for column, cell in enumerate(row, start=1)
                if cell.value is not None
            )
        )
    return signatures


def align_rows(old_ws: Worksheet, new_ws: Worksheet) -> dict[int, int]:
    """Pair the rows of two versions of a sheet, so that an inserted or deleted row does not shift the rest.

    Rows that `difflib` finds equal are paired. In a block of rows that differ on both sides, rows
    are paired by position up to the shorter side, because a changed row is likely the same row.
    The extra rows of the longer side have no partner, as do all rows that only one side has.

    Args:
        old_ws: The sheet in the old workbook.
        new_ws: The sheet in the new workbook.

    Returns:
        A map from the old row number to the new row number, for the paired rows.
    """
    old_signatures = _row_signatures(old_ws)
    new_signatures = _row_signatures(new_ws)
    matcher = difflib.SequenceMatcher(None, old_signatures, new_signatures, autojunk=False)
    row_map: dict[int, int] = {}
    for tag, old_start, old_end, new_start, new_end in matcher.get_opcodes():
        if tag not in ("equal", "replace"):
            continue
        for offset in range(min(old_end - old_start, new_end - new_start)):
            row_map[old_start + offset + 1] = new_start + offset + 1
    return row_map


def _sheet_items(ws: Worksheet | None) -> list[Item]:
    """Return the items of the sheet from every sheet extractor. A missing sheet has none."""
    if ws is None:
        return []
    items: list[Item] = []
    for extract_sheet in SHEET_EXTRACTORS:
        items.extend(extract_sheet(ws))
    return items


def _value_of(item: Item | None) -> str | None:
    """Return the text value of the item, or `None` if it has none."""
    return item.value if isinstance(item, ValueItem) else None


def _header_of(item: Item | None) -> str | None:
    """Return the column header of a `Cell`, or `None`."""
    return item.header if isinstance(item, Cell) else None


def _row_of(item: Item) -> int | None:
    return item.row if isinstance(item, CellValueItem) else None


def _column_of(item: Item) -> int | None:
    return item.column if isinstance(item, CellValueItem) else None


def _make_change(kind_type: str, old: Item | None, new: Item | None) -> Change | None:
    """Return the change from `old` to `new`, or `None` if they do not differ.

    `old` is `None` for an added item and `new` is `None` for a removed one.
    """
    item = new if new is not None else old
    assert item is not None
    old_value, new_value = _value_of(old), _value_of(new)
    old_header, new_header = _header_of(old), _header_of(new)
    value_changed = old_value != new_value
    header_changed = old_header != new_header
    if old is not None and new is not None and not value_changed and not header_changed:
        return None
    old_key = old.key if old is not None and new is not None and old.key != new.key else None
    return Change(
        type=kind_type,
        kind=item.kind,
        sheet=item.sheet,
        key=item.key,
        old_key=old_key,
        row=_row_of(item),
        column=_column_of(item),
        old=old_value,
        new=new_value,
        old_header=old_header,
        new_header=new_header,
        header_only=old is not None and new is not None and not value_changed,
    )


def _compare_keyed(old_items: Iterable[Item], new_items: Iterable[Item]) -> Iterator[Change]:
    """Compare items that have no cell position, by kind and key.

    Yields the removed and changed items in the order of `old_items`, then the added items.
    """
    old_by_id = {(item.kind, item.key): item for item in old_items}
    new_by_id = {(item.kind, item.key): item for item in new_items}
    for item_id, old in old_by_id.items():
        new = new_by_id.get(item_id)
        change = _make_change("removed", old, None) if new is None else _make_change("changed", old, new)
        if change is not None:
            yield change
    for item_id, new in new_by_id.items():
        if item_id not in old_by_id:
            change = _make_change("added", None, new)
            if change is not None:
                yield change


def _row_text(items: Iterable[CellValueItem]) -> str | None:
    """Format the cells of one row as `A='x' B=2`, or `None` if the row has no cell with a value."""
    cells = sorted((item for item in items if isinstance(item, Cell)), key=lambda cell: cell.column)
    if not cells:
        return None
    return " ".join(f"{get_column_letter(cell.column)}={cell.value}" for cell in cells)


def _row_changes(
    sheet: str, items: Iterable[CellValueItem], row_map_rows: set[int], change_type: str
) -> Iterator[Change]:
    """Yield one `row` change for each row of `items` that has no partner row."""
    by_row: dict[int, list[CellValueItem]] = {}
    for item in items:
        if item.row not in row_map_rows:
            by_row.setdefault(item.row, []).append(item)
    for row in sorted(by_row):
        text = _row_text(by_row[row])
        removed = change_type == "removed"
        yield Change(
            type=change_type,
            kind=ROW_KIND,
            sheet=sheet,
            key=str(row),
            row=row,
            old=text if removed else None,
            new=None if removed else text,
        )


def _compare_cells(
    sheet: str, old_cells: list[CellValueItem], new_cells: list[CellValueItem], row_map: dict[int, int]
) -> Iterator[Change]:
    """Compare the cell items through the row map.

    Items in a row without a partner are not compared one by one: each such row is one `row` change.
    """
    paired_new_rows = set(row_map.values())
    new_by_id = {(item.kind, item.row, item.column): item for item in new_cells if item.row in paired_new_rows}
    matched: set[tuple[str, int, int]] = set()
    for old in old_cells:
        new_row = row_map.get(old.row)
        if new_row is None:
            continue
        new_id = (old.kind, new_row, old.column)
        new = new_by_id.get(new_id)
        if new is None:
            # Key the removal by the new row, so it groups with the other changes of the same row.
            new_key = f"{get_column_letter(old.column)}{new_row}"
            yield Change(
                type="removed",
                kind=old.kind,
                sheet=sheet,
                key=new_key,
                old_key=old.key if old.key != new_key else None,
                row=new_row,
                column=old.column,
                old=old.value,
                old_header=_header_of(old),
            )
            continue
        matched.add(new_id)
        change = _make_change("changed", old, new)
        if change is not None:
            yield change
    for new_id, new in new_by_id.items():
        if new_id not in matched:
            change = _make_change("added", None, new)
            if change is not None:
                yield change
    yield from _row_changes(sheet, old_cells, set(row_map), "removed")
    yield from _row_changes(sheet, new_cells, paired_new_rows, "added")


def _compare_sheet(title: str, old_ws: Worksheet | None, new_ws: Worksheet | None) -> Iterator[Change]:
    """Yield the changes of one sheet. A sheet that one workbook lacks has all its items added or removed."""
    old_items = _sheet_items(old_ws)
    new_items = _sheet_items(new_ws)
    row_map = align_rows(old_ws, new_ws) if old_ws is not None and new_ws is not None else {}
    old_cells = [item for item in old_items if isinstance(item, CellValueItem)]
    new_cells = [item for item in new_items if isinstance(item, CellValueItem)]
    old_other = [item for item in old_items if not isinstance(item, CellValueItem)]
    new_other = [item for item in new_items if not isinstance(item, CellValueItem)]
    yield from _compare_keyed(old_other, new_other)
    yield from _compare_cells(title, old_cells, new_cells, row_map)


def _workbook_items(wb: Workbook) -> list[Item]:
    """Return the workbook-level items from every workbook extractor."""
    items: list[Item] = []
    for extract_workbook in WORKBOOK_EXTRACTORS:
        items.extend(extract_workbook(wb))
    return items


def compare_workbooks(old_path: str, new_path: str) -> Iterator[Change]:
    """Yield the changes from the old workbook to the new one.

    The sheets come in the order of the new workbook, then the sheets that only the old workbook
    has. The changes of one sheet come together. The workbook-level changes come last.

    Args:
        old_path: Path to the old `.xlsx` or `.xlsm` file.
        new_path: Path to the new file.

    Raises:
        WorkbookError: If a file cannot be read.
    """
    old_wb = _load(old_path)
    new_wb = _load(new_path)
    old_sheets = {ws.title: ws for ws in worksheets_of(old_wb)}
    new_sheets = {ws.title: ws for ws in worksheets_of(new_wb)}
    titles = list(new_sheets) + [title for title in old_sheets if title not in new_sheets]
    for title in titles:
        yield from _compare_sheet(title, old_sheets.get(title), new_sheets.get(title))
    yield from _compare_keyed(_workbook_items(old_wb), _workbook_items(new_wb))


def main() -> int:
    """Print the changes between the two workbooks given on the command line as JSON Lines.

    Returns:
        0 on success, 1 on an unreadable file. A bad command line exits with code 2.
    """
    parser = argparse.ArgumentParser(description="Print the changes between two Excel workbooks as JSON Lines.")
    _ = parser.add_argument("old", help="Path to the old .xlsx or .xlsm file.")
    _ = parser.add_argument("new", help="Path to the new .xlsx or .xlsm file.")
    args = parser.parse_args()
    try:
        for change in compare_workbooks(cast(str, args.old), cast(str, args.new)):
            print(json.dumps(change.to_json(), ensure_ascii=False))
    except WorkbookError as e:
        print(f"xlsx_diff: {e}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
