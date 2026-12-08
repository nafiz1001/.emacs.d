;;; xlsx-diff.el --- Cell-level diff of two Excel workbooks  -*- lexical-binding: t; -*-

;;; Commentary:

;; Show what changed between two .xlsx files: cell values, and the
;; comments, hyperlinks and number formats of cells, inserted and deleted
;; rows, and hidden changes (merged ranges, data validations, conditional
;; formatting rules, Excel tables, named ranges, sheet state).
;; The viewer groups the changes by sheet and row, or by sheet and
;; column after `o' (`xlsx-diff-toggle-grouping'), and shows the old and
;; new value side by side.  It draws no grid.  `xlsx-diff-default-axis'
;; sets the first grouping.  In column grouping, each cell shows the
;; header text of its column, and a renamed header shows as a change.
;; A comment, hyperlink or number format shows under the heading of its
;; row or column, after the value change of the same cell.  A cell that
;; moved with its row shows its old coordinate: `B7 (was B5)'.
;;
;; The Python tool `xlsx_diff.py' (next to this file) compares the two
;; workbooks, aligns their rows, and prints one JSON object per change
;; (see its docstring).  `xlsx-diff-parse-changes' turns each object into
;; an `xlsx-diff-change'.  An inserted or deleted row is one change of
;; kind `row', and the rows below it do not show as changed cells.  The
;; tool runs once for a comparison.  Lisp only groups and sorts the
;; changes, so `o' regroups without the tool.  If `nix' and `direnv'
;; exist and the envrc package is installed, the tool runs with
;; `python3' in the Nix devshell of this repository (flake.nix and
;; .envrc at the top), through `envrc-mode' in a buffer at that
;; directory.  So it works from a buffer of any repository.  Run
;; `direnv allow' there one time.  Else `uv run' starts it, and the
;; PEP 723 header of the script gives it openpyxl.
;;
;; A copy of the Python files is in `scripts/xlsx-diff/' of the
;; freezeman-workspace repository (github.com/c3g/freezeman-workspace),
;; for the team.  Keep the two copies identical.
;;
;; To add a kind of item: add a Python class and extractor in the tool.
;; Here, a kind of key and text value needs no code.  Add it to
;; `xlsx-diff--kind-ranks' if it must not sort last, and to
;; `xlsx-diff--kind-words' if its name is not the right word for its
;; change lines.  A kind that belongs to one cell (it has a row and a
;; column) must also go in `xlsx-diff--cell-kinds'.
;;
;; Commands:
;;   `xlsx-diff-files'          compare two files.
;;   `xlsx-diff-file-revisions' compare one file at two Git revisions.
;;   `xlsx-diff-magit-dwim'     compare the file at point in a Magit buffer.
;;   `xlsx-diff-open-in-calc'   (`c' in the report) open the comparison
;;                              in LibreOffice Calc.
;;
;; `xlsx-diff-open-in-calc' runs `xlsx_calc_compare.py' (next to this
;; file) with the Python of LibreOffice, which can import `uno'.  Calc
;; opens the new workbook as an untitled copy and runs Compare Document
;; against the old one, so the changes show as tracked changes.  On a
;; Linux distribution, install `python3-uno'.  Set
;; `xlsx-diff-soffice-program' or `xlsx-diff-uno-python' if the search
;; does not find the right program.
;;
;; Emacs puts the program directory of LibreOffice (where the real
;; `soffice' is) first on PYTHONPATH, so the Python finds `uno.py' there.
;; It sets URE_BOOTSTRAP to the real `fundamentalrc' in that directory,
;; after symbolic links, if it is not set, so pyuno knows the office
;; types.  The Nix package of LibreOffice has no Python of its own, so Emacs uses
;; the Python whose `lib' directory is in the run path of `libpyuno.so'.
;; The Python must have the minor version that pyuno links.  If it does
;; not, the script stops with an error that gives both versions.  Then
;; set `xlsx-diff-uno-python' to a Python of that version.  On Nix, that
;; is "${pkgs.libreoffice.unwrapped.python}/bin/python3".
;;
;; Run the tests of the Model with:
;;   emacs -Q --batch -L lisp/xlsx-diff -l lisp/xlsx-diff/xlsx-diff-tests.el \
;;         -f ert-run-tests-batch-and-exit
;; The tests of the tool are in test_xlsx_diff.py.
;;
;; Known limits: an inserted or deleted column shows as many changed
;; cells.  Rows in a block that changed on both sides pair by position,
;; so a row that moved and changed shows as a removed and an added row.
;; Merged ranges, validations and conditional formats are keyed by range,
;; so they do not follow row alignment.  Styles other than number formats
;; are not compared.  The formats of conditional formatting rules (fill,
;; font) are not compared.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'outline)
(require 'diff-mode)

;;;; Model

;; The Model is pure: it takes strings and structures and returns
;; structures.  It uses no buffers, windows or processes.

;;;;; Changes

(cl-defstruct (xlsx-diff-change (:constructor xlsx-diff-change-create)
                                (:copier nil))
  "One difference between the old and the new workbook.
TYPE is `added', `removed' or `changed'.  KIND is the symbol of the
`kind' field of the tool, such as `cell', `row', `merge' or `name'.
SHEET is the sheet title, or nil for a workbook-level change.  KEY
identifies the item inside its sheet: in the new workbook, or in the old
one if TYPE is `removed'.  A removed cell part in a row that moved takes
the coordinate of the row in the new workbook.  OLD-KEY is the key in the old workbook if the
item moved, else nil.  ROW and COLUMN are the numbers of the cell of KEY,
or nil for a kind without a cell (a `row' change has a ROW only).  OLD
and NEW are the text values on each side, or nil.  OLD-HEADER and
NEW-HEADER are the header texts of the column of a cell.  HEADER-ONLY is
non-nil if only the header changed."
  type kind sheet key old-key row column old new old-header new-header
  header-only)

(defconst xlsx-diff--cell-kinds
  '(cell number-format comment hyperlink)
  "Kinds that belong to one cell and group with cells.
Their changes have a row and a column.  At one coordinate the changes
come in this order.")

(defconst xlsx-diff--kind-ranks
  '((row . 0)
    (sheet-state . 1)
    (merge . 2)
    (validation . 3)
    (table . 4)
    (conditional-format . 5))
  "Alist from a kind to its sort rank among the hidden changes of a sheet.
A lower rank comes first.  A kind that is not here has the rank
`xlsx-diff--default-rank'.")

(defconst xlsx-diff--default-rank 6
  "Sort rank of a kind that `xlsx-diff--kind-ranks' does not list.")

(defun xlsx-diff-change-rank (change)
  "Return the sort rank of CHANGE among the hidden changes of a sheet."
  (let* ((kind (xlsx-diff-change-kind change))
         (entry (assq kind xlsx-diff--kind-ranks)))
    (if entry (cdr entry) xlsx-diff--default-rank)))

(cl-defstruct (xlsx-diff-sheet (:constructor xlsx-diff-sheet-create))
  "The changes of one sheet.
AXIS is `row' or `column'.  GROUPS is a list of (NUMBER . CHANGES) of
cell changes.  NUMBER is the row or column number on AXIS, and the
groups are in that order.  NAMES is the list of changes of named ranges
of the sheet.  HIDDEN is the list of the other changes."
  name axis groups names hidden)

(cl-defstruct (xlsx-diff-report (:constructor xlsx-diff-report-create))
  "All changes between two workbooks.
SHEETS is a list of `xlsx-diff-sheet'.  NAMES is the list of changes of
workbook-level names."
  sheets names)

;;;;; Host functions

;; Each function here wraps one Emacs-only function.  A port to another
;; Lisp replaces only these.

;; Host function: Emacs-only.
(defun xlsx-diff--string-lines (text)
  "Return the non-empty lines of TEXT as a list.
Both LF and CRLF end a line."
  (split-string text "\r?\n" t))

;; Host function: Emacs-only.
(defun xlsx-diff--parse-json-object (line)
  "Parse LINE as a JSON object into a plist, or return nil.
A JSON null is nil.  Return nil if LINE is not valid JSON."
  (condition-case nil
      (json-parse-string line :object-type 'plist :null-object nil)
    (error nil)))

;; Host function: Emacs-only.
(defun xlsx-diff--join-strings (separator strings)
  "Return STRINGS joined, with SEPARATOR between each two."
  (string-join strings separator))

;;;;; Column names

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff-column-name (number)
  "Return the column name of the column NUMBER.
1 is \"A\", 26 is \"Z\" and 27 is \"AA\"."
  (let ((letters nil)
        (rest number))
    (while (> rest 0)
      (let* ((zero-based (1- rest))
             (digit (% zero-based 26))
             (letter (+ ?A digit)))
        (setq letters (cons letter letters))
        (setq rest (/ zero-based 26))))
    (cl-coerce letters 'string)))

;;;;; Parse

(defun xlsx-diff--integer-or-nil-p (object)
  "Return non-nil if OBJECT is an integer or nil."
  (or (null object) (integerp object)))

(defun xlsx-diff--valid-position-p (kind row column)
  "Return non-nil if ROW and COLUMN fit KIND.
A kind in `xlsx-diff--cell-kinds' needs two integers.  Any other kind
needs integers or nil."
  (and (xlsx-diff--integer-or-nil-p row)
       (xlsx-diff--integer-or-nil-p column)
       (or (not (memq kind xlsx-diff--cell-kinds))
           (and row column))))

(defun xlsx-diff--line-change (line)
  "Return the `xlsx-diff-change' that the JSON Lines text LINE describes, or nil.
Return nil if LINE is not a JSON object with a `type' of `added',
`removed' or `changed', a string `kind' and a string `key', or if its
row or column does not fit its kind."
  (let* ((object (xlsx-diff--parse-json-object line))
         (valid (consp object))
         (type (and valid (plist-get object :type)))
         (kind (and valid (plist-get object :kind)))
         (key (and valid (plist-get object :key)))
         (row (and valid (plist-get object :row)))
         (column (and valid (plist-get object :column)))
         (kind-symbol (and (stringp kind) (intern kind))))
    (when (and (member type '("added" "removed" "changed"))
               kind-symbol
               (stringp key)
               (xlsx-diff--valid-position-p kind-symbol row column))
      (xlsx-diff-change-create
       :type (intern type)
       :kind kind-symbol
       :sheet (plist-get object :sheet)
       :key key
       :old-key (plist-get object :old_key)
       :row row
       :column column
       :old (plist-get object :old)
       :new (plist-get object :new)
       :old-header (plist-get object :old_header)
       :new-header (plist-get object :new_header)
       ;; A JSON false is the keyword :false.
       :header-only (eq (plist-get object :header_only) t)))))

(defun xlsx-diff-parse-changes (text)
  "Parse the output TEXT of the tool into a list of `xlsx-diff-change'.
TEXT is JSON Lines.  The changes keep the order of the lines.  Lines that
are not valid changes are dropped."
  (let ((lines (xlsx-diff--string-lines text))
        (changes nil))
    (dolist (line lines)
      (let ((change (xlsx-diff--line-change line)))
        (when change
          (setq changes (cons change changes)))))
    (nreverse changes)))

(defun xlsx-diff-read-changes (compare-function old-side new-side)
  "Return the list of changes from OLD-SIDE to NEW-SIDE.
COMPARE-FUNCTION takes the two sides and returns the JSON Lines text of
the changes.  It does the I/O, so the Model does not know how the text is
made."
  (let ((text (funcall compare-function old-side new-side)))
    (xlsx-diff-parse-changes text)))

;;;;; Group

(defun xlsx-diff--sheet-order (changes)
  "Return the sheet titles of CHANGES in the order of their first change.
The tool lists the sheets of the new workbook first, then the removed
ones.  Workbook-level changes have no sheet and do not count."
  (let ((titles nil))
    (dolist (change changes)
      (let ((sheet (xlsx-diff-change-sheet change)))
        (when (and sheet (not (member sheet titles)))
          (setq titles (cons sheet titles)))))
    (nreverse titles)))

(defun xlsx-diff--cell-change-p (change)
  "Return non-nil if CHANGE is a cell change.
A change of a kind in `xlsx-diff--cell-kinds' is a cell change."
  (let ((kind (xlsx-diff-change-kind change)))
    (memq kind xlsx-diff--cell-kinds)))

(defun xlsx-diff--name-change-p (change)
  "Return non-nil if CHANGE is a change of a named range."
  (eq (xlsx-diff-change-kind change) 'name))

(defun xlsx-diff--axis-number (change axis)
  "Return the number of the cell of CHANGE on AXIS, `row' or `column'."
  (if (eq axis 'row)
      (xlsx-diff-change-row change)
    (xlsx-diff-change-column change)))

(defun xlsx-diff--cross-axis (axis)
  "Return the axis across AXIS: `column' for `row', `row' for `column'."
  (if (eq axis 'row) 'column 'row))

(defun xlsx-diff--cell-kind-index (change)
  "Return the position of the kind of CHANGE in `xlsx-diff--cell-kinds'."
  (let ((kind (xlsx-diff-change-kind change)))
    (cl-position kind xlsx-diff--cell-kinds)))

(defun xlsx-diff--cell-change< (a b axis)
  "Return non-nil if the cell of change A comes before that of B.
Compare the numbers on AXIS first, then the numbers across it.  At the
same coordinate, compare the kinds in the order of `xlsx-diff--cell-kinds'."
  (let* ((cross (xlsx-diff--cross-axis axis))
         (major-a (xlsx-diff--axis-number a axis))
         (major-b (xlsx-diff--axis-number b axis))
         (minor-a (xlsx-diff--axis-number a cross))
         (minor-b (xlsx-diff--axis-number b cross))
         (kind-a (xlsx-diff--cell-kind-index a))
         (kind-b (xlsx-diff--cell-kind-index b)))
    (or (< major-a major-b)
        (and (= major-a major-b) (< minor-a minor-b))
        (and (= major-a major-b) (= minor-a minor-b) (< kind-a kind-b)))))

(defun xlsx-diff--hidden-change< (a b)
  "Return non-nil if the hidden change A comes before B.
Order by rank of the kind, then by row number if both have one, else by
key."
  (let* ((rank-a (xlsx-diff-change-rank a))
         (rank-b (xlsx-diff-change-rank b))
         (row-a (xlsx-diff-change-row a))
         (row-b (xlsx-diff-change-row b))
         (key-a (xlsx-diff-change-key a))
         (key-b (xlsx-diff-change-key b))
         (same-rank (= rank-a rank-b))
         (by-row (and row-a row-b))
         (before-in-rank (if by-row (< row-a row-b) (string< key-a key-b))))
    (or (< rank-a rank-b)
        (and same-rank before-in-rank))))

(defun xlsx-diff--finish-group (entry)
  "Return the group ENTRY (NUMBER . REVERSED-CHANGES) with the changes in order."
  (let ((number (car entry))
        (changes (nreverse (cdr entry))))
    (cons number changes)))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--group-cells (cell-changes axis)
  "Group CELL-CHANGES by their number on AXIS, `row' or `column'.
Return a list of (NUMBER . CHANGES) in the order of NUMBER.  The changes
of a group are in the order of their number across AXIS."
  (let* ((copy (copy-sequence cell-changes))
         (sorted (cl-stable-sort copy (lambda (a b)
                                        (xlsx-diff--cell-change< a b axis))))
         (entries nil))
    (dolist (change sorted)
      (let* ((number (xlsx-diff--axis-number change axis))
             (current (car entries)))
        (if (and current (= (car current) number))
            (let ((changes (cdr current)))
              (setcdr current (cons change changes)))
          (let ((entry (cons number (list change))))
            (setq entries (cons entry entries))))))
    (let ((ordered (nreverse entries)))
      (mapcar #'xlsx-diff--finish-group ordered))))

(defun xlsx-diff--sort-hidden (changes)
  "Return a sorted copy of the hidden CHANGES."
  (let ((copy (copy-sequence changes)))
    (cl-stable-sort copy #'xlsx-diff--hidden-change<)))

(defun xlsx-diff--changes-of-sheet (changes name)
  "Return the elements of CHANGES that belong to the sheet NAME."
  (cl-remove-if-not (lambda (change)
                      (let ((sheet (xlsx-diff-change-sheet change)))
                        (equal sheet name)))
                    changes))

(defun xlsx-diff--make-sheet (name changes axis)
  "Return the `xlsx-diff-sheet' of the sheet NAME for CHANGES, or nil.
Group the cell changes on AXIS.  Return nil if CHANGES has no change of
that sheet."
  (let* ((own (xlsx-diff--changes-of-sheet changes name))
         (cells (cl-remove-if-not #'xlsx-diff--cell-change-p own))
         (not-cells (cl-remove-if #'xlsx-diff--cell-change-p own))
         (name-changes (cl-remove-if-not #'xlsx-diff--name-change-p not-cells))
         (others (cl-remove-if #'xlsx-diff--name-change-p not-cells))
         (groups (xlsx-diff--group-cells cells axis))
         (names (xlsx-diff--sort-hidden name-changes))
         (hidden (xlsx-diff--sort-hidden others)))
    (when own
      (xlsx-diff-sheet-create :name name :axis axis :groups groups
                              :names names :hidden hidden))))

(defun xlsx-diff-group (changes sheet-order axis)
  "Group CHANGES into an `xlsx-diff-report'.
SHEET-ORDER is the list of sheet titles in report order.  Sheets without
changes do not appear.  The cell changes of a sheet are grouped on AXIS,
`row' or `column'.  Changes of workbook-level names come last."
  (let ((sheets nil)
        (workbook-changes (cl-remove-if #'xlsx-diff-change-sheet changes)))
    (dolist (name sheet-order)
      (let ((sheet (xlsx-diff--make-sheet name changes axis)))
        (when sheet
          (setq sheets (cons sheet sheets)))))
    (let ((names (xlsx-diff--sort-hidden workbook-changes)))
      (xlsx-diff-report-create :sheets (nreverse sheets) :names names))))

(defun xlsx-diff--visible-changes (changes axis)
  "Return CHANGES without those that AXIS does not show.
A header names the column, so only the column grouping shows a change
of the header alone."
  (if (eq axis 'column)
      changes
    (cl-remove-if #'xlsx-diff-change-header-only changes)))

(defun xlsx-diff-build-report (changes axis)
  "Return the `xlsx-diff-report' of CHANGES.
Group the cell changes of each sheet on AXIS, `row' or `column'."
  (cl-check-type axis (member row column))
  (let* ((visible (xlsx-diff--visible-changes changes axis))
         (order (xlsx-diff--sheet-order visible)))
    (xlsx-diff-group visible order axis)))

(defun xlsx-diff-report-empty-p (report)
  "Return non-nil if REPORT has no change."
  (and (null (xlsx-diff-report-sheets report))
       (null (xlsx-diff-report-names report))))

;;;;; Tool command

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(define-error 'xlsx-diff-env-denied
  "The direnv environment of the Nix devshell is not allowed")

(define-error 'xlsx-diff-env-failed
  "The direnv environment of the Nix devshell failed to load")

(defun xlsx-diff-tool-command (env-status script old-path new-path)
  "Return the argument list that compares OLD-PATH with NEW-PATH with SCRIPT.
ENV-STATUS is the state of the Nix devshell environment: `on' runs
SCRIPT with `python3' of the devshell, nil or `none' runs it with
`uv run'.  `denied' signals `xlsx-diff-env-denied' and `error' signals
`xlsx-diff-env-failed'."
  (let* ((targets (list old-path new-path))
         (script-arguments (cons script targets)))
    (cl-case env-status
      (on (cons "python3" script-arguments))
      (denied (signal 'xlsx-diff-env-denied nil))
      (error (signal 'xlsx-diff-env-failed nil))
      ((nil none)
       (let ((uv-run (list "uv" "run")))
         (append uv-run script-arguments)))
      (t (error "Unknown environment status: %S" env-status)))))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff-calc-command (python script soffice old-path new-path)
  "Return the argument list that opens OLD-PATH and NEW-PATH in Calc.
PYTHON is a Python that imports `uno'.  SCRIPT opens NEW-PATH in
LibreOffice Calc with SOFFICE and compares it with OLD-PATH."
  (list python script "--soffice" soffice old-path new-path))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff-calc-pythonpath (program-dir pythonpath separator)
  "Return a PYTHONPATH value with PROGRAM-DIR first.
PROGRAM-DIR is the program directory of LibreOffice, which has `uno.py'.
PYTHONPATH is the current value, or nil.  SEPARATOR goes between two
directories."
  (if (or (null pythonpath) (equal pythonpath ""))
      program-dir
    (let ((directories (list program-dir pythonpath)))
      (xlsx-diff--join-strings separator directories))))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff-calc-ure-bootstrap (fundamentalrc ure-bootstrap)
  "Return the URE_BOOTSTRAP value that names the file FUNDAMENTALRC.
FUNDAMENTALRC is the absolute name of `fundamentalrc' of LibreOffice.
URE_BOOTSTRAP is the current value, or nil.  If it is not empty, return
it unchanged."
  (if (or (null ure-bootstrap) (equal ure-bootstrap ""))
      (let ((parts (list "vnd.sun.star.pathname:" fundamentalrc)))
        (xlsx-diff--join-strings "" parts))
    ure-bootstrap))

;;;; View

(defface xlsx-diff-added
  '((t :inherit diff-added))
  "Face of a value that the new workbook has."
  :group 'xlsx-diff)

(defface xlsx-diff-removed
  '((t :inherit diff-removed))
  "Face of a value that only the old workbook has."
  :group 'xlsx-diff)

(defface xlsx-diff-changed
  '((t :inherit diff-changed))
  "Face of the arrow between the old and the new value."
  :group 'xlsx-diff)

(defun xlsx-diff--outline-level ()
  "Return the outline level of the heading that the last match found."
  (let ((width (- (match-end 0) (match-beginning 0))))
    (1- width)))

(defun xlsx-diff--insert-heading (level text)
  "Insert an outline heading with TEXT at LEVEL."
  (let* ((stars (make-string level ?*))
         (line (concat stars " " text))
         (face (if (= level 1) 'outline-1 'outline-2))
         (heading (propertize line 'face face)))
    (insert heading "\n")))

(defconst xlsx-diff--kind-words
  '((sheet-state . nil)
    ;; A cell shows its coordinate alone.
    (cell . nil)
    ;; A named range has no word: its heading says what it is.
    (name . nil)
    (merge . "merged")
    (validation . "validation")
    (number-format . "number format")
    (conditional-format . "conditional format"))
  "Alist from a kind to the word before the key in a change line, or nil.
A kind that is not here uses its own name as the word.")

(defun xlsx-diff--kind-word (kind)
  "Return the word that names KIND in a change line, or nil."
  (let ((entry (assq kind xlsx-diff--kind-words)))
    (if entry (cdr entry) (symbol-name kind))))

(defun xlsx-diff--header-text (change)
  "Return the bracketed header text of the cell of CHANGE, or nil.
A header that differs between the two sides of a changed cell shows as
a rename.  A cell without a header gives nil."
  (let ((type (xlsx-diff-change-type change))
        (old-header (xlsx-diff-change-old-header change))
        (new-header (xlsx-diff-change-new-header change)))
    (cond
     ((and (eq type 'changed) (not (equal old-header new-header)))
      (format "[%s → %s]" (or old-header "∅") (or new-header "∅")))
     ((or new-header old-header)
      (format "[%s]" (or new-header old-header))))))

(defun xlsx-diff--change-label (change axis)
  "Return the text that names the item of CHANGE in its change line.
AXIS is `row' or `column', the grouping of the report.  A kind that has a
word shows it before the key.  A cell on the column axis shows the header
of its column.  An item that moved shows its old key: `B7 (was B5)'."
  (let* ((kind (xlsx-diff-change-kind change))
         (word (xlsx-diff--kind-word kind))
         (key (xlsx-diff-change-key change))
         (old-key (xlsx-diff-change-old-key change))
         (header (and (eq axis 'column) (eq kind 'cell)
                      (xlsx-diff--header-text change)))
         (was (and old-key (format "(was %s)" old-key)))
         (named (if word (format "%s %s" word key) key))
         (parts (delq nil (list named header was))))
    (string-join parts " ")))

(defun xlsx-diff--side-text (value face)
  "Return VALUE in FACE, or a dim mark if VALUE is nil."
  (if value
      (propertize value 'face face)
    (propertize "∅" 'face 'shadow)))

(defun xlsx-diff--change-line (change axis)
  "Return the one-line text of CHANGE, marked as a change line.
AXIS is the grouping of the report.  If neither side has a value, the
line shows the type of the change in place of the values."
  (let* ((label (xlsx-diff--change-label change axis))
         (type (xlsx-diff-change-type change))
         (old (xlsx-diff-change-old change))
         (new (xlsx-diff-change-new change))
         (face (if (eq type 'added) 'xlsx-diff-added 'xlsx-diff-removed))
         (type-text (propertize (symbol-name type) 'face face))
         (old-text (xlsx-diff--side-text old 'xlsx-diff-removed))
         (arrow (propertize " → " 'face 'xlsx-diff-changed))
         (new-text (xlsx-diff--side-text new 'xlsx-diff-added))
         (values (if (or old new)
                     (concat old-text arrow new-text)
                   type-text))
         (line (concat label ": " values)))
    ;; The change itself, so a command can find its line again.
    (propertize line 'xlsx-diff-change change)))

(defun xlsx-diff--insert-changes (changes axis)
  "Insert one line for each of CHANGES, labelled for the grouping AXIS."
  (dolist (change changes)
    (let ((line (xlsx-diff--change-line change axis)))
      (insert line "\n"))))

(defun xlsx-diff--cell-value-change-p (change)
  "Return non-nil if CHANGE is a change of a cell value, not of a cell part."
  (eq (xlsx-diff-change-kind change) 'cell))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--group-title (axis group)
  "Return the heading text of GROUP, a (NUMBER . CHANGES) on AXIS.
A column title has the header of the first cell change, if there is one.
A comment or other cell part has no header."
  (let ((number (car group)))
    (if (eq axis 'row)
        (format "Row %d" number)
      (let* ((letters (xlsx-diff-column-name number))
             (cell (cl-find-if #'xlsx-diff--cell-value-change-p (cdr group)))
             (header (and cell (or (xlsx-diff-change-new-header cell)
                                   (xlsx-diff-change-old-header cell)))))
        (if header
            (format "Column %s [%s]" letters header)
          (format "Column %s" letters))))))

(defun xlsx-diff--insert-sheet (sheet)
  "Insert the headings and change lines of SHEET."
  (let* ((name (xlsx-diff-sheet-name sheet))
         (title (format "Sheet: %s" name))
         (axis (xlsx-diff-sheet-axis sheet))
         (hidden (xlsx-diff-sheet-hidden sheet))
         (names (xlsx-diff-sheet-names sheet)))
    (xlsx-diff--insert-heading 1 title)
    (dolist (group (xlsx-diff-sheet-groups sheet))
      (let ((group-title (xlsx-diff--group-title axis group)))
        (xlsx-diff--insert-heading 2 group-title)
        (xlsx-diff--insert-changes (cdr group) axis)))
    (when hidden
      (xlsx-diff--insert-heading 2 "Hidden changes")
      (xlsx-diff--insert-changes hidden axis))
    ;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
    (when names
      (xlsx-diff--insert-heading 2 "Sheet Named Ranges")
      (xlsx-diff--insert-changes names axis))))

(defun xlsx-diff--insert-report (report old-label new-label)
  "Insert REPORT at point, below lines that name OLD-LABEL and NEW-LABEL."
  (let ((names (xlsx-diff-report-names report)))
    (insert "Old: " old-label "\nNew: " new-label "\n\n")
    (if (xlsx-diff-report-empty-p report)
        (insert "No changes.\n")
      (dolist (sheet (xlsx-diff-report-sheets report))
        (xlsx-diff--insert-sheet sheet))
      (when names
        (xlsx-diff--insert-heading 1 "Workbook Named Ranges")
        (xlsx-diff--insert-changes names 'row)))))

;;;; Controller

(defgroup xlsx-diff nil
  "Cell-level diff of Excel workbooks."
  :group 'tools
  :prefix "xlsx-diff-")

(defcustom xlsx-diff-default-axis 'row
  "The axis on which a new comparison groups the cell changes.
`row' groups by sheet and row.  `column' groups by sheet and column, and
shows the header text of each column.  `xlsx-diff-toggle-grouping'
changes the axis of one buffer."
  :type '(choice (const :tag "Row" row)
                 (const :tag "Column" column)))

(defconst xlsx-diff--script
  (let ((package-directory (file-name-directory (or load-file-name
                                                     buffer-file-name
                                                     default-directory))))
    (expand-file-name "xlsx_diff.py" package-directory))
  "File name of the Python tool that compares two workbooks and prints JSON Lines.")

(defconst xlsx-diff--calc-script
  (let ((package-directory (file-name-directory xlsx-diff--script)))
    (expand-file-name "xlsx_calc_compare.py" package-directory))
  "File name of the Python-UNO script that compares two workbooks in Calc.")

(defcustom xlsx-diff-soffice-program nil
  "The LibreOffice program for `xlsx-diff-open-in-calc', or nil.
If nil, search `soffice', then `libreoffice', in `exec-path'."
  :type '(choice (const :tag "Search exec-path" nil) file))

(defcustom xlsx-diff-uno-python nil
  "The Python that can import `uno', for `xlsx-diff-open-in-calc', or nil.
If nil, use the Python in the directory of the LibreOffice program, or
`python3' in `exec-path'."
  :type '(choice (const :tag "Search" nil) file))

(defconst xlsx-diff--root
  (let* ((package-directory (file-name-directory xlsx-diff--script))
         (root (locate-dominating-file package-directory "flake.nix")))
    (and root (expand-file-name root)))
  "Directory of the flake.nix and .envrc of the Nix devshell, or nil.")

(cl-defstruct (xlsx-diff-side (:constructor xlsx-diff-side-create))
  "One workbook to compare.
If REV is nil, FILE is the absolute name of a file to read as it is.
Otherwise FILE is the name of a file relative to ROOT, the top directory
of a Git repository, and REV is the revision string to read it from, or
`:index' for the Git index."
  root rev file)

;;;;; Read the workbooks

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(declare-function envrc-mode "envrc")
(defvar envrc--status)

(defun xlsx-diff--use-devshell-p ()
  "Return non-nil if the tool can run in the Nix devshell through envrc."
  (and xlsx-diff--root
       (executable-find "nix")
       (executable-find "direnv")
       (require 'envrc nil t)))

(defun xlsx-diff--enter-devshell ()
  "Load the environment of the Nix devshell into the current buffer.
Return the status of `envrc-mode': `on', `denied', `error' or `none'."
  (setq default-directory xlsx-diff--root)
  (envrc-mode 1)
  ;; envrc has no public function that returns the status.
  envrc--status)

(defun xlsx-diff--tool-command (env-status old-path new-path)
  "Return the argument list that compares OLD-PATH with NEW-PATH.
ENV-STATUS is as for `xlsx-diff-tool-command'.  Signal a `user-error' if
the devshell environment cannot load or `uv' is missing."
  (let ((command (condition-case nil
                     (xlsx-diff-tool-command env-status xlsx-diff--script
                                             old-path new-path)
                   (xlsx-diff-env-denied
                    (user-error "direnv does not allow %s.envrc; run `direnv allow' there or M-x envrc-allow in a buffer there"
                                xlsx-diff--root))
                   (xlsx-diff-env-failed
                    (user-error "The Nix devshell of %s failed to load; see M-x envrc-show-log in a buffer there"
                                xlsx-diff--root)))))
    (when (and (equal (car command) "uv")
               (not (executable-find "uv")))
      (user-error "Cannot find `uv'; install it, or Nix and direnv, to run the Excel tool"))
    command))

;; Copy of the logic of `difftool--write-blob' in lisp/difftool/difftool.el.
(defun xlsx-diff--write-blob (root rev file dest)
  "Write FILE of REV in the Git repository ROOT to the file DEST.
REV is a revision string or `:index'.  Signal a `user-error' if Git
fails."
  (let* ((default-directory root)
         (coding-system-for-read 'binary)
         (coding-system-for-write 'binary)
         ;; Git reads `:FILE' from the index.
         (rev-spec (if (eq rev :index) "" rev))
         (spec (concat rev-spec ":" file))
         (dest-dir (file-name-directory dest)))
    (make-directory dest-dir t)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((status (call-process "git" nil t nil "cat-file" "--filters" spec)))
        (unless (eq status 0)
          (let* ((output (decode-coding-string (buffer-string) 'utf-8))
                 (message (string-trim output)))
            (user-error "Git cannot read %s: %s" spec message))))
      (write-region nil nil dest nil 'silent))))

(defun xlsx-diff--side-path (side temp-dir index)
  "Return the name of a file that holds the workbook of SIDE.
For a revision, write the blob into a folder of TEMP-DIR that INDEX makes
unique."
  (let ((rev (xlsx-diff-side-rev side))
        (file (xlsx-diff-side-file side)))
    (if (null rev)
        file
      (let* ((root (xlsx-diff-side-root side))
             (folder (number-to-string index))
             (side-dir (expand-file-name folder temp-dir))
             (basename (file-name-nondirectory file))
             (dest (expand-file-name basename side-dir)))
        (xlsx-diff--write-blob root rev file dest)
        dest))))

(defun xlsx-diff--read-stderr (file)
  "Return the trimmed text of the file FILE, or an empty string."
  (if (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((text (buffer-string)))
          (string-trim text)))
    ""))

(defun xlsx-diff--run-tool (old-path new-path temp-dir)
  "Return the JSON Lines text that the tool prints for OLD-PATH and NEW-PATH.
Keep the standard error of the tool in a file of TEMP-DIR.  Signal a
`user-error' with that text if the tool fails.  If the Nix devshell is
usable, the tool runs with its environment."
  (let* ((stderr-file (expand-file-name "stderr" temp-dir))
         (destination (list t stderr-file))
         (coding-system-for-read 'utf-8))
    (with-temp-buffer
      ;; `call-process' takes the buffer-local environment that
      ;; `envrc-mode' sets in this buffer.
      (let* ((env-status (when (xlsx-diff--use-devshell-p)
                           (xlsx-diff--enter-devshell)))
             (command (xlsx-diff--tool-command env-status old-path new-path))
             (program (car command))
             (arguments (cdr command))
             (status (apply #'call-process program nil destination nil arguments)))
        (unless (eq status 0)
          (let ((errors (xlsx-diff--read-stderr stderr-file)))
            (user-error "The Excel tool failed (status %s): %s" status errors)))
        (buffer-string)))))

(defun xlsx-diff--make-compare-function (temp-dir)
  "Return a function that compares two sides, using files in TEMP-DIR.
The function takes the old and the new side, writes the blob of each side
that is a revision, runs the tool once and returns its output text."
  (lambda (old-side new-side)
    (let* ((old-path (xlsx-diff--side-path old-side temp-dir 0))
           (new-path (xlsx-diff--side-path new-side temp-dir 1)))
      (xlsx-diff--run-tool old-path new-path temp-dir))))

(defun xlsx-diff--read-sides (old-side new-side)
  "Return the list of changes from OLD-SIDE to NEW-SIDE.
Remove the temporary files before it returns."
  (let ((temp-dir (make-temp-file "xlsx-diff" t)))
    (unwind-protect
        (let* ((default-directory temp-dir)
               (compare-function (xlsx-diff--make-compare-function temp-dir)))
          (xlsx-diff-read-changes compare-function old-side new-side))
      (delete-directory temp-dir t))))

;;;;; Buffer and mode

(defvar-local xlsx-diff--request nil
  "The (OLD-SIDE . NEW-SIDE) that the buffer shows, for `xlsx-diff-refresh'.")

(defvar-local xlsx-diff--changes nil
  "The list of `xlsx-diff-change' that the buffer shows.
`xlsx-diff-toggle-grouping' groups them again without the tool.")

(defvar-local xlsx-diff--axis 'row
  "The axis, `row' or `column', on which the buffer groups cell changes.")

(defun xlsx-diff--rev-label (rev)
  "Return the name of the revision REV, a string or `:index'."
  (if (eq rev :index) "index" rev))

(defun xlsx-diff--side-label (side)
  "Return the long name of SIDE."
  (let* ((rev (xlsx-diff-side-rev side))
         (file (xlsx-diff-side-file side))
         (rev-label (and rev (xlsx-diff--rev-label rev))))
    (if rev (format "%s:%s" rev-label file) file)))

(defun xlsx-diff--side-short-label (side)
  "Return the short name of SIDE, for a buffer name."
  (let* ((rev (xlsx-diff-side-rev side))
         (file (xlsx-diff-side-file side))
         (basename (file-name-nondirectory file))
         (rev-label (and rev (xlsx-diff--rev-label rev))))
    (if rev (format "%s@%s" basename rev-label) basename)))

(defun xlsx-diff--buffer-name (old-side new-side)
  "Return the buffer name for a comparison of OLD-SIDE with NEW-SIDE."
  (let ((old-label (xlsx-diff--side-short-label old-side))
        (new-label (xlsx-diff--side-short-label new-side)))
    (format "*xlsx-diff: %s..%s*" old-label new-label)))

(defun xlsx-diff--move-to-change (step)
  "Move point STEP lines at a time to the next visible change line.
STEP is 1 or -1.  Return non-nil if point moved to a change line.  If
there is none, leave point where it was."
  (let ((origin (point))
        (more t)
        (found nil))
    (while (and more (not found))
      (let ((shortfall (forward-line step)))
        (setq more (zerop shortfall))
        (when (and more (xlsx-diff--visible-change-line-p))
          (setq found t))))
    (unless found
      (goto-char origin))
    found))

(defun xlsx-diff--visible-change-line-p ()
  "Return non-nil if the line at point is a change line that is not folded."
  (let* ((start (line-beginning-position))
         (marked (get-text-property start 'xlsx-diff-change)))
    (and marked (not (invisible-p start)))))

(defun xlsx-diff-next-change ()
  "Move to the next change line."
  (interactive)
  (unless (xlsx-diff--move-to-change 1)
    (user-error "No next change")))

(defun xlsx-diff-previous-change ()
  "Move to the previous change line."
  (interactive)
  (unless (xlsx-diff--move-to-change -1)
    (user-error "No previous change")))

(defun xlsx-diff-toggle-fold ()
  "Fold or unfold the children of the heading that contains point."
  (interactive)
  (save-excursion
    (condition-case nil
        (outline-back-to-heading)
      (error (user-error "No heading at point")))
    (outline-toggle-children)))

(defun xlsx-diff-refresh ()
  "Run the comparison of this buffer again."
  (interactive)
  (unless xlsx-diff--request
    (user-error "This buffer has no comparison to refresh"))
  (let ((old-side (car xlsx-diff--request))
        (new-side (cdr xlsx-diff--request)))
    (xlsx-diff--show old-side new-side xlsx-diff--axis)))

(defun xlsx-diff--same-change-p (a b)
  "Return non-nil if the changes A and B are of the same item."
  (and (eq (xlsx-diff-change-kind a) (xlsx-diff-change-kind b))
       (equal (xlsx-diff-change-sheet a) (xlsx-diff-change-sheet b))
       (equal (xlsx-diff-change-key a) (xlsx-diff-change-key b))))

(defun xlsx-diff--goto-change (change)
  "Move point to the line of the change of the same item as CHANGE.
If there is none, move to the start of the buffer."
  (goto-char (point-min))
  (let ((match (text-property-search-forward 'xlsx-diff-change change
                                             #'xlsx-diff--same-change-p)))
    (when match
      (let ((start (prop-match-beginning match)))
        (goto-char start)))))

(defun xlsx-diff-toggle-grouping ()
  "Group the cell changes by column if they are grouped by row, else by row.
This does not run the tool again.  Point stays on the same change."
  (interactive)
  (unless xlsx-diff--request
    (user-error "This buffer has no comparison to regroup"))
  (let* ((line-start (line-beginning-position))
         (change (get-text-property line-start 'xlsx-diff-change))
         (axis (xlsx-diff--cross-axis xlsx-diff--axis)))
    (xlsx-diff--redraw axis)
    (when change
      (xlsx-diff--goto-change change))
    (message "Grouped by %s" axis)))

(defvar-keymap xlsx-diff-mode-map
  :doc "Keymap of `xlsx-diff-mode'."
  :parent special-mode-map
  "n" #'xlsx-diff-next-change
  "p" #'xlsx-diff-previous-change
  "TAB" #'xlsx-diff-toggle-fold
  "o" #'xlsx-diff-toggle-grouping
  "c" #'xlsx-diff-open-in-calc
  "g" #'xlsx-diff-refresh)

(define-derived-mode xlsx-diff-mode special-mode "XLSX-Diff"
  "Major mode that shows the changes between two Excel workbooks.
The buffer has outline headings for sheets, rows or columns, hidden
changes, sheet named ranges and workbook named ranges.

\\{xlsx-diff-mode-map}"
  (setq-local outline-regexp "\\*+ ")
  (setq-local outline-level #'xlsx-diff--outline-level)
  (setq-local truncate-lines nil)
  (outline-minor-mode 1))

(defun xlsx-diff--redraw (axis)
  "Group the changes of the current buffer on AXIS and draw the report."
  (let* ((report (xlsx-diff-build-report xlsx-diff--changes axis))
         (old-label (xlsx-diff--side-label (car xlsx-diff--request)))
         (new-label (xlsx-diff--side-label (cdr xlsx-diff--request))))
    (setq xlsx-diff--axis axis)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (xlsx-diff--insert-report report old-label new-label))
    (goto-char (point-min))))

(defun xlsx-diff--show (old-side new-side axis)
  "Compare OLD-SIDE with NEW-SIDE and show the result in its buffer.
Group the cell changes on AXIS, `row' or `column'."
  (let* ((changes (xlsx-diff--read-sides old-side new-side))
         (name (xlsx-diff--buffer-name old-side new-side))
         (buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'xlsx-diff-mode)
        (xlsx-diff-mode))
      (setq xlsx-diff--request (cons old-side new-side))
      (setq xlsx-diff--changes changes)
      (xlsx-diff--redraw axis))
    (pop-to-buffer buffer)))

;;;;; LibreOffice Calc

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--soffice ()
  "Return the LibreOffice program.
Signal a `user-error' if there is none."
  (or xlsx-diff-soffice-program
      (executable-find "soffice")
      (executable-find "libreoffice")
      (user-error "Cannot find LibreOffice (soffice); install it or set `xlsx-diff-soffice-program'")))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--soffice-program-dir (soffice)
  "Return the program directory of LibreOffice, where the real SOFFICE is.
It has `uno.py'.  SOFFICE on `exec-path' is often a symbolic link."
  (let ((true-soffice (file-truename soffice)))
    (file-name-directory true-soffice)))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--fundamentalrc (program-dir)
  "Return the real `fundamentalrc' in PROGRAM-DIR, after symbolic links.
LibreOffice takes its installation directory from the directory of the
`fundamentalrc' name it gets.  The wrapped Nix package has only links to
the files of `program', and no `share' next to it, so LibreOffice
without the real name starts with no configuration and aborts."
  (let ((fundamentalrc (expand-file-name "fundamentalrc" program-dir)))
    (file-truename fundamentalrc)))

(defconst xlsx-diff--python-lib-dir-regexp
  "\\(/[^\0:]*/[^/\0:]*python3[^/\0:]*\\)/lib[\0:]"
  "Regexp for the `lib' directory of a Python in the run path of a library.
Group 1 is the directory of that Python installation.")

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--pyuno-linked-python (program-dir)
  "Return the `python3' that pyuno in PROGRAM-DIR links, or nil.
The Nix package of LibreOffice has no Python of its own.  The run path
of its `libpyuno.so' gives the `lib' directory of the Python it links,
and that Python is in the `bin' directory next to it."
  (let ((library (expand-file-name "libpyuno.so" program-dir))
        (start 0)
        (python nil))
    (when (file-readable-p library)
      (let ((text (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally library)
                    (buffer-string))))
        (while (and (not python)
                    (string-match xlsx-diff--python-lib-dir-regexp text start))
          ;; Read the match data first: `expand-file-name' can change it.
          (let* ((python-dir (match-string 1 text))
                 (end (match-end 1))
                 (candidate (expand-file-name "bin/python3" python-dir)))
            (setq start end)
            (when (file-executable-p candidate)
              (setq python candidate))))))
    python))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--calc-python (soffice)
  "Return the Python that can import `uno' for the LibreOffice program SOFFICE.
Windows and macOS installations have their own Python near SOFFICE.
The Nix package links the Python that its pyuno names.  A Linux
distribution package uses `python3'.  Signal a `user-error' if there is
none."
  (let* ((program-dir (xlsx-diff--soffice-program-dir soffice))
         (candidates (list (expand-file-name "python.exe" program-dir)
                           (expand-file-name "python" program-dir)
                           (expand-file-name "../Resources/python" program-dir))))
    (or xlsx-diff-uno-python
        (cl-find-if #'file-executable-p candidates)
        (xlsx-diff--pyuno-linked-python program-dir)
        (executable-find "python3")
        (user-error "Cannot find a Python for LibreOffice; set `xlsx-diff-uno-python'"))))

(defun xlsx-diff--calc-sentinel (process _event)
  "Remove the temporary files of the Calc PROCESS when it ends.
Show its output if it failed."
  (unless (process-live-p process)
    (let ((temp-dir (process-get process 'xlsx-diff-temp-dir))
          (buffer (process-buffer process))
          (status (process-exit-status process)))
      (when (and temp-dir (file-directory-p temp-dir))
        (delete-directory temp-dir t))
      (when (buffer-live-p buffer)
        (unless (eq status 0)
          (let* ((output (with-current-buffer buffer (buffer-string)))
                 (errors (string-trim output)))
            (message "LibreOffice Calc compare failed (status %s): %s" status errors)))
        (kill-buffer buffer)))))

(defun xlsx-diff--start-calc (old-side new-side temp-dir)
  "Start the Calc compare of OLD-SIDE with NEW-SIDE, using files in TEMP-DIR.
Return the process.  Its sentinel removes TEMP-DIR when it ends."
  (let* ((default-directory temp-dir)
         (soffice (xlsx-diff--soffice))
         (python (xlsx-diff--calc-python soffice))
         (old-path (xlsx-diff--side-path old-side temp-dir 0))
         (new-path (xlsx-diff--side-path new-side temp-dir 1))
         (command (xlsx-diff-calc-command python xlsx-diff--calc-script
                                          soffice old-path new-path))
         (program-dir (xlsx-diff--soffice-program-dir soffice))
         (old-pythonpath (getenv "PYTHONPATH"))
         (pythonpath (xlsx-diff-calc-pythonpath program-dir old-pythonpath
                                                path-separator))
         (fundamentalrc (xlsx-diff--fundamentalrc program-dir))
         (old-ure-bootstrap (getenv "URE_BOOTSTRAP"))
         (ure-bootstrap (xlsx-diff-calc-ure-bootstrap fundamentalrc
                                                      old-ure-bootstrap))
         ;; Nix and the LibreOffice tarball have `uno.py' only in the
         ;; program directory, which is not on the path of `python3'.
         ;; Without URE_BOOTSTRAP, pyuno does not read `fundamentalrc'
         ;; and knows no office types (Debian's `uno.py' sets it).
         ;; The script starts `soffice', which inherits URE_BOOTSTRAP,
         ;; so it must name the real `fundamentalrc' (see
         ;; `xlsx-diff--fundamentalrc').
         (process-environment (append
                               (list (concat "PYTHONPATH=" pythonpath)
                                     (concat "URE_BOOTSTRAP=" ure-bootstrap))
                               process-environment))
         (buffer (generate-new-buffer " *xlsx-diff-calc*"))
         (process (make-process :name "xlsx-diff-calc"
                                :buffer buffer
                                :command command
                                :connection-type 'pipe
                                :sentinel #'xlsx-diff--calc-sentinel)))
    (process-put process 'xlsx-diff-temp-dir temp-dir)
    process))

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff-open-in-calc ()
  "Open the comparison of this buffer in LibreOffice Calc.
Calc opens the new workbook as an untitled copy and compares it with the
old one (Edit > Track Changes > Compare Document), so the changes show
as tracked changes.  The command runs in the background."
  (interactive)
  (unless xlsx-diff--request
    (user-error "This buffer has no comparison"))
  (let ((old-side (car xlsx-diff--request))
        (new-side (cdr xlsx-diff--request))
        (temp-dir (make-temp-file "xlsx-diff-calc" t)))
    ;; The sentinel removes TEMP-DIR only after a start.
    (condition-case err
        (xlsx-diff--start-calc old-side new-side temp-dir)
      (error
       (delete-directory temp-dir t)
       (let ((symbol (car err))
             (data (cdr err)))
         (signal symbol data))))
    (message "Opening the comparison in LibreOffice Calc...")))

;;;;; Commands

(defun xlsx-diff--read-files ()
  "Read the two file names for `xlsx-diff-files'."
  (let* ((old (read-file-name "Old workbook: " nil nil t))
         (new (read-file-name "New workbook: " nil nil t)))
    (list old new)))

;;;###autoload
(defun xlsx-diff-files (old new)
  "Show the changes between the workbooks in the files OLD and NEW."
  (interactive (xlsx-diff--read-files))
  (let* ((old-file (expand-file-name old))
         (new-file (expand-file-name new))
         (old-side (xlsx-diff-side-create :file old-file))
         (new-side (xlsx-diff-side-create :file new-file)))
    (xlsx-diff--show old-side new-side xlsx-diff-default-axis)))

(defun xlsx-diff--read-revisions ()
  "Read the arguments for `xlsx-diff-file-revisions'."
  (let* ((file (read-file-name "Workbook: " nil buffer-file-name t))
         (rev-a (read-string "Old revision: " "HEAD"))
         (rev-b (read-string "New revision (empty for the working tree): ")))
    (list file rev-a rev-b)))

(defun xlsx-diff--repository-root (file)
  "Return the top directory of the Git repository that contains FILE.
Signal a `user-error' if there is none."
  (let* ((directory (file-name-directory file))
         (root (locate-dominating-file directory ".git")))
    (or root (user-error "%s is not in a Git repository" file))))

(defun xlsx-diff--revision-side (root relative rev)
  "Return the side for the file RELATIVE to ROOT at REV.
REV is a revision string or `:index'.  If REV is nil or empty, return the
side for the file in the working tree."
  (if (or (null rev) (equal rev ""))
      (let ((absolute (expand-file-name relative root)))
        (xlsx-diff-side-create :file absolute))
    (xlsx-diff-side-create :root root :rev rev :file relative)))

;;;###autoload
(defun xlsx-diff-file-revisions (file rev-a rev-b)
  "Show the changes of the workbook FILE between the revisions REV-A and REV-B.
An empty or nil revision means the file in the working tree, and `:index'
means the file in the Git index."
  (interactive (xlsx-diff--read-revisions))
  (let* ((absolute (expand-file-name file))
         (root (xlsx-diff--repository-root absolute))
         (relative (file-relative-name absolute root))
         (old-side (xlsx-diff--revision-side root relative rev-a))
         (new-side (xlsx-diff--revision-side root relative rev-b)))
    (xlsx-diff--show old-side new-side xlsx-diff-default-axis)))

;;;;; Magit

(declare-function magit-current-file "magit-files")
(declare-function magit-toplevel "magit-git")
(declare-function magit-rev-verify "magit-git")
(declare-function magit-split-range "magit-git")
(declare-function magit-diff--dwim "magit-diff")
(declare-function magit-diff-read-range-or-commit "magit-diff")

;; Copy of the logic of `difftool--magit-endpoints' in lisp/difftool/difftool.el.
;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--magit-endpoints (range)
  "Return (OLD . NEW) for the Magit diff RANGE, or nil if unknown.
RANGE is a value of `magit-diff--dwim'.  A revision is a string, `:index'
or nil for the working tree."
  (pcase range
    ('unstaged (cons :index nil))
    ('staged (cons "HEAD" :index))
    ('unmerged (user-error "Merge conflicts are not supported"))
    (`(commit . ,commit)
     (let ((parent (concat commit "^")))
       (unless (magit-rev-verify parent)
         (user-error "Commit %s has no parent" commit))
       (cons parent commit)))
    (`(stash . ,stash)
     (let ((parent (concat stash "^1")))
       (cons parent stash)))
    ;; `magit-split-range' turns A...B into (MERGE-BASE . B).
    ((pred stringp)
     (or (magit-split-range range)
         (cons range nil)))))

;;;###autoload
(defun xlsx-diff-magit-dwim ()
  "Show the changes of the workbook at point in a Magit buffer.
The revisions come from the diff, commit, stash or range at point, as in
`magit-ediff-dwim'.  A staged diff compares HEAD with the index, and an
unstaged diff compares the index with the working tree.  If Magit finds no
revisions, read a range or commit."
  (interactive)
  (require 'magit)
  (let ((relative (magit-current-file)))
    (unless relative
      (user-error "No file at point"))
    (unless (string-match-p "\\.xls[xm]\\'" relative)
      (user-error "%s is not an Excel workbook" relative))
    (let* ((range (magit-diff--dwim))
           (endpoints (or (xlsx-diff--magit-endpoints range)
                          (let ((input (magit-diff-read-range-or-commit
                                        "Compare range or commit")))
                            (xlsx-diff--magit-endpoints input))))
           (root (magit-toplevel))
           (absolute (expand-file-name relative root)))
      (xlsx-diff-file-revisions absolute (car endpoints) (cdr endpoints)))))

(provide 'xlsx-diff)

;;; xlsx-diff.el ends here
