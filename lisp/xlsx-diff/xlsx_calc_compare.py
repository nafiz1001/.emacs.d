"""Open two Excel workbooks in LibreOffice Calc with Compare Document.

Usage: `xlsx_calc_compare.py --soffice SOFFICE OLD NEW`. The script starts LibreOffice (or uses the
instance that runs), opens NEW as an untitled copy and runs Edit > Track Changes > Compare Document
against OLD. Calc then shows the changes from OLD to NEW as tracked changes. The script exits after
the compare and leaves LibreOffice open.

Run it with the Python of LibreOffice: the one that can `import uno`. On a Linux distribution this is
usually the system `python3` with the `python3-uno` package. On Windows and macOS it is the `python`
in the LibreOffice installation. On Nix, put the LibreOffice program directory on PYTHONPATH and run
it with a `python3` of the minor version that pyuno links.

Exit status: 0 on success, 1 if LibreOffice does not answer or the compare fails, 2 if `uno` is
missing or needs another Python version.
"""
import argparse
import importlib.util
import os
import re
import subprocess
import sys
import time
from typing import TYPE_CHECKING, cast

# Only for annotations and casts: the types-unopy stubs type `uno.getComponentContext()` as Any and
# service instances as XInterface.
if TYPE_CHECKING:
    from com.sun.star.bridge import XUnoUrlResolver
    from com.sun.star.frame import XComponentLoader, XDispatchHelper, XDispatchProvider, XModel
    from com.sun.star.lang import XComponent
    from com.sun.star.uno import XComponentContext


def _pyuno_python_version(program_dir: str) -> tuple[int, int] | None:
    """Return the (major, minor) version of the libpython that pyuno in PROGRAM_DIR links, or None.

    None if PROGRAM_DIR has no pyuno library or the library names no libpython. Then the check
    cannot tell, for example with the bundled Python of Windows and macOS.
    """
    for name in ("libpyuno.so", "libpyuno.dylib"):
        path = os.path.join(program_dir, name)
        if not os.path.isfile(path):
            continue
        with open(path, "rb") as library:
            match = re.search(rb"libpython(\d+)\.(\d+)", library.read())
        if match:
            return (int(match.group(1)), int(match.group(2)))
    return None


# Tests: lisp/xlsx-diff/test_xlsx_calc_compare.py.
def _exit_if_pyuno_needs_another_python():
    # pyuno of another minor version loads a second libpython into this process, which crashes
    # instead of raising ImportError.
    spec = importlib.util.find_spec("uno")
    if spec is None or spec.origin is None:
        return
    program_dir = os.path.dirname(spec.origin)
    needed = _pyuno_python_version(program_dir)
    running = (sys.version_info.major, sys.version_info.minor)
    if needed is None or needed == running:
        return
    needed_text = "%d.%d" % needed
    running_text = "%d.%d" % running
    print(
        f"LibreOffice pyuno needs Python {needed_text}, but {sys.executable} is {running_text}: "
        + f"run this script with a Python {needed_text} (in Emacs: set xlsx-diff-uno-python)",
        file=sys.stderr,
    )
    sys.exit(2)


_exit_if_pyuno_needs_another_python()

try:
    import uno
    from com.sun.star.beans import PropertyValue
    from com.sun.star.connection import NoConnectException
except ImportError:
    print(
        "cannot import uno: install python3-uno, "
        + "or run this script with the Python of LibreOffice (in Emacs: set xlsx-diff-uno-python)",
        file=sys.stderr,
    )
    sys.exit(2)

_CONNECT_TIMEOUT_SECONDS = 30.0
_CONNECT_RETRY_SECONDS = 0.5


class _Arguments(argparse.Namespace):
    soffice: str = ""
    old: str = ""
    new: str = ""


def _property(name: str, value: object) -> PropertyValue:
    prop = PropertyValue()
    prop.Name = name
    prop.Value = value
    return prop


def _file_url(path: str) -> str:
    absolute = os.path.abspath(path)
    return uno.systemPathToFileUrl(absolute)


def compare_in_calc(
    desktop: "XComponentLoader", context: "XComponentContext", old_path: str, new_path: str
) -> "XModel":
    """Open NEW_PATH as an untitled document and compare it with OLD_PATH.

    Return the document. It stays open with the changes as tracked changes.
    """
    new_url = _file_url(new_path)
    old_url = _file_url(old_path)
    # As a template, the document is untitled, so Save does not overwrite NEW or a temporary
    # Git blob.
    load_args = (_property("AsTemplate", True),)
    # pyuno gives None for a null reference. The stub omits None.
    component = cast(
        "XComponent | None", desktop.loadComponentFromURL(new_url, "_blank", 0, load_args)
    )
    if component is None:
        raise RuntimeError(f"LibreOffice cannot open {new_path}")
    # A Calc document implements XModel.
    document = cast("XModel", component)
    # The Frame service implements XDispatchProvider. The XFrame interface does not inherit it.
    frame = cast("XDispatchProvider", cast(object, document.getCurrentController().getFrame()))
    smgr = context.getServiceManager()
    # The factory returns the base XInterface. The service implements XDispatchHelper.
    dispatcher = cast(
        "XDispatchHelper",
        smgr.createInstanceWithContext("com.sun.star.frame.DispatchHelper", context),
    )
    compare_args = (_property("URL", old_url),)
    dispatcher.executeDispatch(frame, ".uno:CompareDocuments", "", 0, compare_args)
    return document


def _start_office(soffice: str, pipe_name: str) -> None:
    accept = f"--accept=pipe,name={pipe_name};urp;"
    # If LibreOffice already runs, this process gives the accept string to it and exits.
    # Else it becomes LibreOffice, so it must not end with this script.
    _ = subprocess.Popen(
        [soffice, accept, "--norestore", "--nologo"],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        start_new_session=(os.name == "posix"),
    )


def _connect(pipe_name: str) -> "XComponentContext | None":
    """Return the component context of the office at PIPE_NAME, or None after the timeout."""
    local_context = cast("XComponentContext", cast(object, uno.getComponentContext()))
    # The factory returns the base XInterface. The service implements XUnoUrlResolver.
    resolver = cast(
        "XUnoUrlResolver",
        local_context.getServiceManager().createInstanceWithContext(
            "com.sun.star.bridge.UnoUrlResolver", local_context
        ),
    )
    url = f"uno:pipe,name={pipe_name};urp;StarOffice.ComponentContext"
    deadline = time.monotonic() + _CONNECT_TIMEOUT_SECONDS
    while True:
        try:
            # The URL names StarOffice.ComponentContext, so the object is the component context.
            return cast("XComponentContext", resolver.resolve(url))
        except NoConnectException:
            if time.monotonic() > deadline:
                return None
            time.sleep(_CONNECT_RETRY_SECONDS)


def main() -> int:
    parser = argparse.ArgumentParser(description="Compare two workbooks in LibreOffice Calc.")
    _ = parser.add_argument("--soffice", required=True, help="the soffice program")
    _ = parser.add_argument("old", help="the old workbook")
    _ = parser.add_argument("new", help="the new workbook")
    args = parser.parse_args(namespace=_Arguments())

    pipe_name = f"xlsx_diff_{os.getpid()}"
    _start_office(args.soffice, pipe_name)
    context = _connect(pipe_name)
    if context is None:
        print(f"LibreOffice did not answer within {_CONNECT_TIMEOUT_SECONDS:.0f} s", file=sys.stderr)
        return 1
    smgr = context.getServiceManager()
    # The Desktop service implements XDesktop2, which inherits XComponentLoader.
    desktop = cast(
        "XComponentLoader", smgr.createInstanceWithContext("com.sun.star.frame.Desktop", context)
    )
    try:
        _ = compare_in_calc(desktop, context, args.old, args.new)
    except Exception as error:  # A UNO exception has no common Python base class.
        print(f"Compare Document failed: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
