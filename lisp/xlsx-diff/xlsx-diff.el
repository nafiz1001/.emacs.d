;;; xlsx-diff.el --- Cell-level diff of two Excel workbooks  -*- lexical-binding: t; -*-

;;; Commentary:

;; Show what changed between two .xlsx files: cell values and hidden
;; changes (merged ranges, data validations, named ranges, sheet state).
;; The viewer groups the changes by sheet and row, or by sheet and
;; column after `o' (`xlsx-diff-toggle-grouping'), and shows the old and
;; new value side by side.  It draws no grid.  `xlsx-diff-default-axis'
;; sets the first grouping.  In column grouping, each cell shows the
;; header text of its column, and a renamed header shows as a change.
;;
;; The Python tool `xlsx_diff.py' (next to this file) prints one JSON
;; object per line for each item of a workbook.  The `kind' field of an
;; object selects its type in the Model: `xlsx-diff-make-item' makes one
;; `xlsx-diff-item' type for each kind.  If `nix' and `direnv'
;; exist and the envrc package is installed, the tool runs with
;; `python3' in the Nix devshell of this repository (flake.nix and
;; .envrc at the top), through `envrc-mode' in a buffer at that
;; directory.  So it works from a buffer of any repository.  Run
;; `direnv allow' there one time.  Else `uv run' starts it, and the
;; PEP 723 header of the script gives it openpyxl.  Each item has a
;; unique kind, sheet and key, so the Model compares the two dumps by
;; key and needs no `diff' program.
;;
;; To add a kind of item: add a Python class and extractor in the tool,
;; and here one `cl-defstruct' that includes `xlsx-diff-item', with
;; methods of `xlsx-diff-make-item', `xlsx-diff-item-kind',
;; `xlsx-diff-item-value', `xlsx-diff-item-rank' (if it is not last) and
;; `xlsx-diff-item-label'.
;;
;; Commands:
;;   `xlsx-diff-files'          compare two files.
;;   `xlsx-diff-file-revisions' compare one file at two Git revisions.
;;   `xlsx-diff-magit-dwim'     compare the file at point in a Magit buffer.
;;
;; Run the tests of the Model with:
;;   emacs -Q --batch -L lisp/xlsx-diff -l lisp/xlsx-diff/xlsx-diff-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Known limits: an inserted row or column shows as many changed cells.
;; Formats and styles are not compared.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'outline)
(require 'diff-mode)

;;;; Model

;; The Model is pure: it takes strings and structures and returns
;; structures.  It uses no buffers, windows or processes.

;;;;; Items

(cl-defstruct (xlsx-diff-item (:constructor nil) (:copier nil))
  "One part of a workbook that the tool prints.
SHEET is the sheet title, or nil for a workbook-level item.  KEY
identifies the item inside its sheet.  A type that includes this one adds
its own fields.  Items of the same type, sheet and key are the same item."
  sheet key)

(cl-defstruct (xlsx-diff-sheet-state (:include xlsx-diff-item)
                                     (:constructor xlsx-diff-sheet-state-create)
                                     (:copier nil))
  "The visibility of a sheet.  KEY is \"state\".  VALUE is its text."
  value)

(cl-defstruct (xlsx-diff-cell (:include xlsx-diff-item)
                              (:constructor xlsx-diff-cell-create)
                              (:copier nil))
  "A cell.  KEY is the coordinate.  VALUE is the text of its value.
HEADER is the header text of its column, or nil."
  value header)

(cl-defstruct (xlsx-diff-merge (:include xlsx-diff-item)
                               (:constructor xlsx-diff-merge-create)
                               (:copier nil))
  "A merged range.  KEY is the range.  It has no value.")

(cl-defstruct (xlsx-diff-validation (:include xlsx-diff-item)
                                    (:constructor xlsx-diff-validation-create)
                                    (:copier nil))
  "A data validation.  KEY is its sqref.  VALUE describes the rule."
  value)

(cl-defstruct (xlsx-diff-name (:include xlsx-diff-item)
                              (:constructor xlsx-diff-name-create)
                              (:copier nil))
  "A defined name.  KEY is the name.  VALUE is its target.
SHEET is nil for a name of the workbook."
  value)

(cl-defstruct (xlsx-diff-unknown (:include xlsx-diff-item)
                                 (:constructor xlsx-diff-unknown-create)
                                 (:copier nil))
  "An item of a kind that this version of the Model does not know.
KIND is the kind symbol.  VALUE is the `value' field of the object, or nil."
  kind value)

(cl-defgeneric xlsx-diff-make-item (kind object)
  "Return the item of KIND that the plist OBJECT describes.
KIND is the interned `kind' field of the object.  A kind that has no
method makes an `xlsx-diff-unknown'.")

(cl-defmethod xlsx-diff-make-item (kind object)
  (xlsx-diff-unknown-create :sheet (plist-get object :sheet)
                            :key (plist-get object :key)
                            :kind kind
                            :value (plist-get object :value)))

(cl-defmethod xlsx-diff-make-item ((_kind (eql 'sheet-state)) object)
  (xlsx-diff-sheet-state-create :sheet (plist-get object :sheet)
                                :key (plist-get object :key)
                                :value (plist-get object :value)))

(cl-defmethod xlsx-diff-make-item ((_kind (eql 'cell)) object)
  (xlsx-diff-cell-create :sheet (plist-get object :sheet)
                         :key (plist-get object :key)
                         :value (plist-get object :value)
                         :header (plist-get object :header)))

(cl-defmethod xlsx-diff-make-item ((_kind (eql 'merge)) object)
  (xlsx-diff-merge-create :sheet (plist-get object :sheet)
                          :key (plist-get object :key)))

(cl-defmethod xlsx-diff-make-item ((_kind (eql 'validation)) object)
  (xlsx-diff-validation-create :sheet (plist-get object :sheet)
                               :key (plist-get object :key)
                               :value (plist-get object :value)))

(cl-defmethod xlsx-diff-make-item ((_kind (eql 'name)) object)
  (xlsx-diff-name-create :sheet (plist-get object :sheet)
                         :key (plist-get object :key)
                         :value (plist-get object :value)))

(cl-defgeneric xlsx-diff-item-kind (item)
  "Return the kind symbol of ITEM.")

(cl-defmethod xlsx-diff-item-kind ((item xlsx-diff-item))
  (error "Item type has no kind: %S" item))

(cl-defmethod xlsx-diff-item-kind ((_item xlsx-diff-sheet-state)) 'sheet-state)
(cl-defmethod xlsx-diff-item-kind ((_item xlsx-diff-cell)) 'cell)
(cl-defmethod xlsx-diff-item-kind ((_item xlsx-diff-merge)) 'merge)
(cl-defmethod xlsx-diff-item-kind ((_item xlsx-diff-validation)) 'validation)
(cl-defmethod xlsx-diff-item-kind ((_item xlsx-diff-name)) 'name)
(cl-defmethod xlsx-diff-item-kind ((item xlsx-diff-unknown))
  (xlsx-diff-unknown-kind item))

(cl-defgeneric xlsx-diff-item-value (item)
  "Return the text that the comparison reads from ITEM, or nil.")

(cl-defmethod xlsx-diff-item-value ((_item xlsx-diff-item))
  nil)

(cl-defmethod xlsx-diff-item-value ((item xlsx-diff-sheet-state))
  (xlsx-diff-sheet-state-value item))

(cl-defmethod xlsx-diff-item-value ((item xlsx-diff-cell))
  (xlsx-diff-cell-value item))

(cl-defmethod xlsx-diff-item-value ((item xlsx-diff-validation))
  (xlsx-diff-validation-value item))

(cl-defmethod xlsx-diff-item-value ((item xlsx-diff-name))
  (xlsx-diff-name-value item))

(cl-defmethod xlsx-diff-item-value ((item xlsx-diff-unknown))
  (xlsx-diff-unknown-value item))

(cl-defgeneric xlsx-diff-item-rank (item)
  "Return the sort rank of ITEM among the hidden changes of a sheet.
A lower rank comes first.")

(cl-defmethod xlsx-diff-item-rank ((_item xlsx-diff-item))
  3)

(cl-defmethod xlsx-diff-item-rank ((_item xlsx-diff-sheet-state))
  0)

(cl-defmethod xlsx-diff-item-rank ((_item xlsx-diff-merge))
  1)

(cl-defmethod xlsx-diff-item-rank ((_item xlsx-diff-validation))
  2)

(cl-defgeneric xlsx-diff-item-changed-p (old new axis)
  "Return non-nil if the item NEW differs from OLD, the same item before.
AXIS is `row' or `column', the grouping of the cell changes.")

(cl-defmethod xlsx-diff-item-changed-p ((old xlsx-diff-item) new _axis)
  (let ((old-value (xlsx-diff-item-value old))
        (new-value (xlsx-diff-item-value new)))
    (not (equal old-value new-value))))

;; A header names the column, so only the column grouping shows its change.
(cl-defmethod xlsx-diff-item-changed-p ((old xlsx-diff-cell) new axis)
  (let ((value-changed (cl-call-next-method))
        (old-header (xlsx-diff-cell-header old))
        (new-header (xlsx-diff-cell-header new)))
    (or value-changed
        (and (eq axis 'column) (not (equal old-header new-header))))))

(cl-defstruct (xlsx-diff-change (:constructor xlsx-diff-change-create))
  "The difference of one item between the old and the new workbook.
TYPE is `added', `removed' or `changed'.  OLD and NEW are the items, and
one is nil if the item exists on one side only."
  type old new)

(defun xlsx-diff-change-item (change)
  "Return the item of CHANGE: the new one, or the old one if removed."
  (or (xlsx-diff-change-new change) (xlsx-diff-change-old change)))

(defun xlsx-diff-change-kind (change)
  "Return the kind symbol of the item of CHANGE."
  (let ((item (xlsx-diff-change-item change)))
    (xlsx-diff-item-kind item)))

(defun xlsx-diff-change-sheet (change)
  "Return the sheet title of the item of CHANGE, or nil."
  (let ((item (xlsx-diff-change-item change)))
    (xlsx-diff-item-sheet item)))

(defun xlsx-diff-change-key (change)
  "Return the key of the item of CHANGE."
  (let ((item (xlsx-diff-change-item change)))
    (xlsx-diff-item-key item)))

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
(defun xlsx-diff--parse-integer (string)
  "Return the integer that STRING spells."
  (string-to-number string))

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

;;;;; Coordinates

(defun xlsx-diff--letter-p (char)
  "Return non-nil if CHAR is an upper-case ASCII letter."
  (and (>= char ?A) (<= char ?Z)))

(defun xlsx-diff--digit-p (char)
  "Return non-nil if CHAR is an ASCII digit."
  (and (>= char ?0) (<= char ?9)))

(defun xlsx-diff-column-number (letters)
  "Return the column number of the column name LETTERS.
\"A\" is 1, \"Z\" is 26 and \"AA\" is 27."
  (let ((number 0))
    (dolist (char (append letters nil))
      (let ((shifted (* number 26))
            (digit (- char ?A -1)))
        (setq number (+ shifted digit))))
    number))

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

(defun xlsx-diff-split-coordinate (coordinate)
  "Split the cell COORDINATE, such as \"N7\", into (COLUMN . ROW).
COLUMN and ROW are numbers.  Return nil if COORDINATE is not a
coordinate."
  (let* ((length (length coordinate))
         (split (cl-position-if-not #'xlsx-diff--letter-p coordinate)))
    (when (and split (> split 0) (< split length))
      (let* ((letters (cl-subseq coordinate 0 split))
             (digits (cl-subseq coordinate split)))
        (when (cl-every #'xlsx-diff--digit-p digits)
          (let ((column (xlsx-diff-column-number letters))
                (row (xlsx-diff--parse-integer digits)))
            (cons column row)))))))

;;;;; Parse

(defun xlsx-diff--line-item (line)
  "Return the item that the JSON Lines text LINE describes, or nil.
Return nil if LINE is not a JSON object with a string `kind' and a string
`key'."
  (let* ((object (xlsx-diff--parse-json-object line))
         (kind (and (consp object) (plist-get object :kind)))
         (key (and (consp object) (plist-get object :key))))
    (when (and (stringp kind) (stringp key))
      (let ((kind-symbol (intern kind)))
        (xlsx-diff-make-item kind-symbol object)))))

(defun xlsx-diff-parse-dump (text)
  "Parse the dump TEXT of a workbook into a list of `xlsx-diff-item'.
TEXT is JSON Lines.  The items keep the order of the lines.  Lines that
are not valid items are dropped."
  (let ((lines (xlsx-diff--string-lines text))
        (items nil))
    (dolist (line lines)
      (let ((item (xlsx-diff--line-item line)))
        (when item
          (setq items (cons item items)))))
    (nreverse items)))

(defun xlsx-diff-read-items (dump-function old-side new-side)
  "Return (OLD-ITEMS . NEW-ITEMS) for the workbooks OLD-SIDE and NEW-SIDE.
DUMP-FUNCTION takes one side and returns the JSON Lines dump text of its
workbook.  It does the I/O, so the Model does not know how the text is
made."
  (let* ((old-text (funcall dump-function old-side))
         (new-text (funcall dump-function new-side))
         (old-items (xlsx-diff-parse-dump old-text))
         (new-items (xlsx-diff-parse-dump new-text)))
    (cons old-items new-items)))

;;;;; Compare

(defun xlsx-diff--item-id (item)
  "Return the identity of ITEM: a list of its kind, sheet and key."
  (let ((kind (xlsx-diff-item-kind item))
        (sheet (xlsx-diff-item-sheet item))
        (key (xlsx-diff-item-key item)))
    (list kind sheet key)))

(defun xlsx-diff--index-items (items)
  "Return a hash table from the identity of each of ITEMS to the item."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (item items)
      (let ((id (xlsx-diff--item-id item)))
        (puthash id item table)))
    table))

(defun xlsx-diff-compare (old-items new-items &optional axis)
  "Return the changes from OLD-ITEMS to NEW-ITEMS as a list of changes.
Items with the same kind, sheet and key are the same item.  Unchanged
items do not appear.  AXIS is `row' (the default) or `column'; see
`xlsx-diff-item-changed-p'.  The result lists the removed and changed
items in the order of OLD-ITEMS, then the added items in the order of
NEW-ITEMS."
  (let ((old-table (xlsx-diff--index-items old-items))
        (new-table (xlsx-diff--index-items new-items))
        (compare-axis (or axis 'row))
        (changes nil))
    (dolist (old old-items)
      (let* ((id (xlsx-diff--item-id old))
             (new (gethash id new-table)))
        (cond
         ((null new)
          (let ((change (xlsx-diff-change-create :type 'removed :old old)))
            (setq changes (cons change changes))))
         ((xlsx-diff-item-changed-p old new compare-axis)
          (let ((change (xlsx-diff-change-create :type 'changed :old old :new new)))
            (setq changes (cons change changes)))))))
    (dolist (new new-items)
      (let* ((id (xlsx-diff--item-id new))
             (old (gethash id old-table)))
        (unless old
          (let ((change (xlsx-diff-change-create :type 'added :new new)))
            (setq changes (cons change changes))))))
    (nreverse changes)))

;;;;; Group

(defun xlsx-diff--sheet-titles (items)
  "Return the sheet titles of ITEMS in order."
  (let ((titles nil))
    (dolist (item items)
      (when (eq (xlsx-diff-item-kind item) 'sheet-state)
        (let ((title (xlsx-diff-item-sheet item)))
          (setq titles (cons title titles)))))
    (nreverse titles)))

(defun xlsx-diff-sheet-order (old-items new-items)
  "Return the sheet titles to report: those of NEW-ITEMS, then removed ones."
  (let ((new-titles (xlsx-diff--sheet-titles new-items))
        (old-titles (xlsx-diff--sheet-titles old-items))
        (removed nil))
    (dolist (title old-titles)
      (unless (member title new-titles)
        (setq removed (cons title removed))))
    (append new-titles (nreverse removed))))

(defun xlsx-diff--cell-change-p (change)
  "Return non-nil if CHANGE is a cell change."
  (eq (xlsx-diff-change-kind change) 'cell))

(defun xlsx-diff--name-change-p (change)
  "Return non-nil if CHANGE is a change of a named range."
  (eq (xlsx-diff-change-kind change) 'name))

(defun xlsx-diff--change-position (change)
  "Return the (COLUMN . ROW) of the cell of CHANGE."
  (let ((coordinate (xlsx-diff-change-key change)))
    (xlsx-diff-split-coordinate coordinate)))

(defun xlsx-diff--axis-number (position axis)
  "Return the number of the (COLUMN . ROW) POSITION on AXIS.
AXIS is `row' or `column'."
  (if (eq axis 'row) (cdr position) (car position)))

(defun xlsx-diff--cross-axis (axis)
  "Return the axis across AXIS: `column' for `row', `row' for `column'."
  (if (eq axis 'row) 'column 'row))

(defun xlsx-diff--cell-change< (a b axis)
  "Return non-nil if the cell of change A comes before that of B.
Compare the numbers on AXIS first, then the numbers across it."
  (let* ((position-a (xlsx-diff--change-position a))
         (position-b (xlsx-diff--change-position b))
         (cross (xlsx-diff--cross-axis axis))
         (major-a (xlsx-diff--axis-number position-a axis))
         (major-b (xlsx-diff--axis-number position-b axis))
         (minor-a (xlsx-diff--axis-number position-a cross))
         (minor-b (xlsx-diff--axis-number position-b cross)))
    (or (< major-a major-b)
        (and (= major-a major-b) (< minor-a minor-b)))))

(defun xlsx-diff--hidden-change< (a b)
  "Return non-nil if the hidden change A comes before B.
Order by rank of the item, then by key."
  (let* ((item-a (xlsx-diff-change-item a))
         (item-b (xlsx-diff-change-item b))
         (rank-a (xlsx-diff-item-rank item-a))
         (rank-b (xlsx-diff-item-rank item-b))
         (key-a (xlsx-diff-change-key a))
         (key-b (xlsx-diff-change-key b)))
    (or (< rank-a rank-b)
        (and (= rank-a rank-b) (string< key-a key-b)))))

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
      (let* ((position (xlsx-diff--change-position change))
             (number (xlsx-diff--axis-number position axis))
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

(defun xlsx-diff-build-report (old-items new-items axis)
  "Compare OLD-ITEMS with NEW-ITEMS and return the `xlsx-diff-report'.
Group the cell changes of each sheet on AXIS, `row' or `column'."
  (cl-check-type axis (member row column))
  (let ((changes (xlsx-diff-compare old-items new-items axis))
        (order (xlsx-diff-sheet-order old-items new-items)))
    (xlsx-diff-group changes order axis)))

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

(defun xlsx-diff-tool-command (env-status script path)
  "Return the argument list that dumps the workbook PATH with SCRIPT.
ENV-STATUS is the state of the Nix devshell environment: `on' runs
SCRIPT with `python3' of the devshell, nil or `none' runs it with
`uv run'.  `denied' signals `xlsx-diff-env-denied' and `error' signals
`xlsx-diff-env-failed'."
  (let* ((target (list path))
         (script-arguments (cons script target)))
    (cl-case env-status
      (on (cons "python3" script-arguments))
      (denied (signal 'xlsx-diff-env-denied nil))
      (error (signal 'xlsx-diff-env-failed nil))
      ((nil none)
       (let ((uv-run (list "uv" "run")))
         (append uv-run script-arguments)))
      (t (error "Unknown environment status: %S" env-status)))))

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

(cl-defgeneric xlsx-diff-item-label (item axis &optional previous)
  "Return the text that names ITEM in a change line.
AXIS is `row' or `column', the grouping of the report.  PREVIOUS is the
old version of ITEM, or nil.")

(cl-defmethod xlsx-diff-item-label ((item xlsx-diff-item) _axis &optional _previous)
  (xlsx-diff-item-key item))

(cl-defmethod xlsx-diff-item-label ((item xlsx-diff-cell) axis &optional previous)
  (let* ((key (xlsx-diff-item-key item))
         (header (xlsx-diff-cell-header item))
         (old-header (and previous (xlsx-diff-cell-header previous))))
    (cond
     ((not (eq axis 'column)) key)
     ((and previous (not (equal old-header header)))
      (format "%s [%s → %s]" key (or old-header "∅") (or header "∅")))
     (header (format "%s [%s]" key header))
     (t key))))

(cl-defmethod xlsx-diff-item-label ((item xlsx-diff-merge) _axis &optional _previous)
  (let ((range (xlsx-diff-item-key item)))
    (format "merged %s" range)))

(cl-defmethod xlsx-diff-item-label ((item xlsx-diff-validation) _axis &optional _previous)
  (let ((sqref (xlsx-diff-item-key item)))
    (format "validation %s" sqref)))

;; A named range has no word: its heading says what it is.
(cl-defmethod xlsx-diff-item-label ((item xlsx-diff-name) _axis &optional _previous)
  (xlsx-diff-item-key item))

(cl-defmethod xlsx-diff-item-label ((item xlsx-diff-unknown) _axis &optional _previous)
  (let ((kind (xlsx-diff-unknown-kind item))
        (key (xlsx-diff-item-key item)))
    (format "%s %s" kind key)))

(defun xlsx-diff--side-text (value face)
  "Return VALUE in FACE, or a dim mark if VALUE is nil."
  (if value
      (propertize value 'face face)
    (propertize "∅" 'face 'shadow)))

(defun xlsx-diff--change-line (change axis)
  "Return the one-line text of CHANGE, marked as a change line.
AXIS is the grouping of the report.  If neither side has a value, the
line shows the type of the change in place of the values."
  (let* ((item (xlsx-diff-change-item change))
         (old-item (xlsx-diff-change-old change))
         (new-item (xlsx-diff-change-new change))
         (label (xlsx-diff-item-label item axis old-item))
         (type (xlsx-diff-change-type change))
         (old (and old-item (xlsx-diff-item-value old-item)))
         (new (and new-item (xlsx-diff-item-value new-item)))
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

;; Tests: lisp/xlsx-diff/xlsx-diff-tests.el.
(defun xlsx-diff--group-title (axis group)
  "Return the heading text of GROUP, a (NUMBER . CHANGES) on AXIS.
A column title has the header of its first change, if there is one."
  (let ((number (car group)))
    (if (eq axis 'row)
        (format "Row %d" number)
      (let* ((letters (xlsx-diff-column-name number))
             (first-change (cadr group))
             (item (xlsx-diff-change-item first-change))
             (header (xlsx-diff-cell-header item)))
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
  "File name of the Python tool that dumps a workbook as JSON Lines.")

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

(defun xlsx-diff--tool-command (env-status path)
  "Return the argument list that dumps the workbook PATH.
ENV-STATUS is as for `xlsx-diff-tool-command'.  Signal a `user-error' if
the devshell environment cannot load or `uv' is missing."
  (let ((command (condition-case nil
                     (xlsx-diff-tool-command env-status xlsx-diff--script path)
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

(defun xlsx-diff--dump (path temp-dir index)
  "Return the JSON Lines dump of the workbook PATH.
Keep the standard error of the tool in a file of TEMP-DIR that INDEX makes
unique.  Signal a `user-error' with that text if the tool fails.
If the Nix devshell is usable, the tool runs with its environment."
  (let* ((stderr-name (format "stderr-%d" index))
         (stderr-file (expand-file-name stderr-name temp-dir))
         (destination (list t stderr-file))
         (coding-system-for-read 'utf-8))
    (with-temp-buffer
      ;; `call-process' takes the buffer-local environment that
      ;; `envrc-mode' sets in this buffer.
      (let* ((env-status (when (xlsx-diff--use-devshell-p)
                           (xlsx-diff--enter-devshell)))
             (command (xlsx-diff--tool-command env-status path))
             (program (car command))
             (arguments (cdr command))
             (status (apply #'call-process program nil destination nil arguments)))
        (unless (eq status 0)
          (let ((errors (xlsx-diff--read-stderr stderr-file)))
            (user-error "The Excel tool failed on %s (status %s): %s"
                        path status errors)))
        (buffer-string)))))

(defun xlsx-diff--make-dump-function (temp-dir)
  "Return a function that dumps a side to text, using files in TEMP-DIR.
The function takes a side, writes its blob if it is a revision, runs the
tool and returns the dump text.  Each call uses the next index of TEMP-DIR."
  (let ((index 0))
    (lambda (side)
      (let* ((path (xlsx-diff--side-path side temp-dir index))
             (text (xlsx-diff--dump path temp-dir index)))
        (setq index (1+ index))
        text))))

(defun xlsx-diff--read-sides (old-side new-side)
  "Return (OLD-ITEMS . NEW-ITEMS) for the workbooks OLD-SIDE and NEW-SIDE.
Remove the temporary files before it returns."
  (let ((temp-dir (make-temp-file "xlsx-diff" t)))
    (unwind-protect
        (let* ((default-directory temp-dir)
               (dump-function (xlsx-diff--make-dump-function temp-dir)))
          (xlsx-diff-read-items dump-function old-side new-side))
      (delete-directory temp-dir t))))

;;;;; Buffer and mode

(defvar-local xlsx-diff--request nil
  "The (OLD-SIDE . NEW-SIDE) that the buffer shows, for `xlsx-diff-refresh'.")

(defvar-local xlsx-diff--items nil
  "The (OLD-ITEMS . NEW-ITEMS) that the buffer shows.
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
  (unless xlsx-diff--items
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
  "Group the items of the current buffer on AXIS and draw the report."
  (let* ((old-items (car xlsx-diff--items))
         (new-items (cdr xlsx-diff--items))
         (report (xlsx-diff-build-report old-items new-items axis))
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
  (let* ((items (xlsx-diff--read-sides old-side new-side))
         (name (xlsx-diff--buffer-name old-side new-side))
         (buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'xlsx-diff-mode)
        (xlsx-diff-mode))
      (setq xlsx-diff--request (cons old-side new-side))
      (setq xlsx-diff--items items)
      (xlsx-diff--redraw axis))
    (pop-to-buffer buffer)))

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
