;;; xlsx-diff.el --- Cell-level diff of two Excel workbooks  -*- lexical-binding: t; -*-

;;; Commentary:

;; Show what changed between two .xlsx files: cell values and hidden
;; changes (merged ranges, data validations, named ranges, sheet state).
;; The viewer groups the changes by sheet and row and shows the old and
;; new value side by side.  It draws no grid.
;;
;; The Python tool `xlsx_textconv.py' (next to this file) prints one line
;; for each cell, merge, validation and name.  `uv run' starts it, and
;; the PEP 723 header of the script gives it openpyxl, so no virtual
;; environment is needed.  Each line has a unique key, so the Model
;; compares the two dumps by key and needs no `diff' program.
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
;; With `xlsx-diff-by-column', a renamed header changes the label of
;; every cell below it, but the Model compares values only, so it does
;; not report a label change alone.  Formats and styles are not compared.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'outline)
(require 'diff-mode)

;;;; Model

;; The Model is pure: it takes strings and structures and returns
;; structures.  It uses no buffers, windows or processes.

(cl-defstruct (xlsx-diff-item (:constructor xlsx-diff-item-create))
  "One line of a workbook dump.
KIND is `cell', `merge', `validation', `name' or `sheet-state'.
SHEET is the sheet title, or nil for a workbook-level name.
KEY is the coordinate, range, sqref or name that identifies the item
inside its sheet.  HEADER is the column label of a cell, or nil.
VALUE is the text after the key, or nil for a merge."
  kind sheet key header value)

(cl-defstruct (xlsx-diff-change (:constructor xlsx-diff-change-create))
  "The difference of one item between the old and the new workbook.
TYPE is `added', `removed' or `changed'.  OLD and NEW are the values,
and one is nil if the item exists on one side only."
  type kind sheet key header old new)

(cl-defstruct (xlsx-diff-sheet (:constructor xlsx-diff-sheet-create))
  "The changes of one sheet.
ROWS is a list of (ROW . CHANGES) of cell changes in row order.  HIDDEN
is the list of the other changes."
  name rows hidden)

(cl-defstruct (xlsx-diff-report (:constructor xlsx-diff-report-create))
  "All changes between two workbooks.
SHEETS is a list of `xlsx-diff-sheet'.  NAMES is the list of changes of
workbook-level names."
  sheets names)

;;;;; Host functions

;; Each function here wraps one Emacs-only function.  A port to another
;; Lisp replaces only these.

;; Host function: Emacs-only.
(defun xlsx-diff--string-prefix-p (prefix string)
  "Return non-nil if STRING starts with PREFIX."
  (string-prefix-p prefix string))

;; Host function: Emacs-only.
(defun xlsx-diff--string-suffix-p (suffix string)
  "Return non-nil if STRING ends with SUFFIX."
  (string-suffix-p suffix string))

;; Host function: Emacs-only.
(defun xlsx-diff--string-search (needle string)
  "Return the index of the first NEEDLE in STRING, or nil."
  (string-search needle string))

;; Host function: Emacs-only.
(defun xlsx-diff--parse-integer (string)
  "Return the integer that STRING spells."
  (string-to-number string))

;; Host function: Emacs-only.
(defun xlsx-diff--string-lines (text)
  "Return the non-empty lines of TEXT as a list.
Both LF and CRLF end a line."
  (split-string text "\r?\n" t))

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
      (setq number (+ (* number 26) (- char ?A -1))))
    number))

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

(defun xlsx-diff--drop-prefix (text prefix)
  "Return TEXT without its first (length PREFIX) characters."
  (let ((width (length prefix)))
    (cl-subseq text width)))

(defun xlsx-diff--split-at (text separator)
  "Split TEXT at the first SEPARATOR into (BEFORE . AFTER), or return nil."
  (let ((index (xlsx-diff--string-search separator text)))
    (when index
      (let* ((before (cl-subseq text 0 index))
             (after-start (+ index (length separator)))
             (after (cl-subseq text after-start)))
        (cons before after)))))

(defun xlsx-diff--parse-sheet-header (line)
  "Parse LINE as `=== Sheet: TITLE [state=STATE] ===' into an item, or nil."
  (let ((prefix "=== Sheet: ")
        (suffix "] ==="))
    (when (and (xlsx-diff--string-prefix-p prefix line)
               (xlsx-diff--string-suffix-p suffix line))
      (let* ((inner (xlsx-diff--drop-prefix line prefix))
             (inner-end (- (length inner) (length suffix)))
             (body (cl-subseq inner 0 inner-end))
             (parts (xlsx-diff--split-at body " [state=")))
        (when parts
          (let ((title (car parts))
                (state (cdr parts)))
            (xlsx-diff-item-create :kind 'sheet-state :sheet title
                                   :key "state" :value state)))))))

(defun xlsx-diff--parse-cell (line prefix sheet)
  "Parse LINE, which starts with PREFIX, as a cell of SHEET.
The forms are `SHEET!A1: value' and `SHEET!N7 [Header]: value'.  Return
an item, or nil."
  (let* ((rest (xlsx-diff--drop-prefix line prefix))
         (end (cl-position-if #'xlsx-diff--coordinate-end-p rest)))
    (when end
      (let* ((coordinate (cl-subseq rest 0 end))
             (after (cl-subseq rest end))
             (position (xlsx-diff-split-coordinate coordinate))
             (labelled (xlsx-diff--string-prefix-p " [" after))
             (plain (xlsx-diff--string-prefix-p ": " after)))
        (when position
          (cond
           (labelled
            (let* ((labelled-text (xlsx-diff--drop-prefix after " ["))
                   (parts (xlsx-diff--split-at labelled-text "]: ")))
              (when parts
                (let ((header (car parts))
                      (value (cdr parts)))
                  (xlsx-diff-item-create :kind 'cell :sheet sheet :key coordinate
                                         :header header :value value)))))
           (plain
            (let ((value (xlsx-diff--drop-prefix after ": ")))
              (xlsx-diff-item-create :kind 'cell :sheet sheet :key coordinate
                                     :value value)))))))))

(defun xlsx-diff--coordinate-end-p (char)
  "Return non-nil if CHAR ends the coordinate in a cell line."
  (or (eql char ?\s) (eql char ?:)))

(defun xlsx-diff--parse-keyed (line prefix kind sheet)
  "Parse LINE as `PREFIXKEY: VALUE' into an item of KIND in SHEET, or nil."
  (let* ((rest (xlsx-diff--drop-prefix line prefix))
         (parts (xlsx-diff--split-at rest ": ")))
    (when parts
      (let ((key (car parts))
            (value (cdr parts)))
        (xlsx-diff-item-create :kind kind :sheet sheet :key key :value value)))))

(defun xlsx-diff--parse-sheet-line (line sheet)
  "Parse LINE as a cell, merge, validation or name of SHEET, or return nil."
  (let ((cell-prefix (concat sheet "!"))
        (merge-prefix (concat sheet " merged: "))
        (validation-prefix (concat sheet " validation "))
        (name-prefix (concat sheet " name ")))
    (cond
     ((xlsx-diff--string-prefix-p cell-prefix line)
      (xlsx-diff--parse-cell line cell-prefix sheet))
     ((xlsx-diff--string-prefix-p merge-prefix line)
      (let ((range (xlsx-diff--drop-prefix line merge-prefix)))
        (xlsx-diff-item-create :kind 'merge :sheet sheet :key range)))
     ((xlsx-diff--string-prefix-p validation-prefix line)
      (xlsx-diff--parse-keyed line validation-prefix 'validation sheet))
     ((xlsx-diff--string-prefix-p name-prefix line)
      (xlsx-diff--parse-keyed line name-prefix 'name sheet)))))

(defun xlsx-diff--parse-workbook-name (line)
  "Parse LINE as `name NAME: REF' of the workbook into an item, or nil."
  (let ((prefix "name "))
    (when (xlsx-diff--string-prefix-p prefix line)
      (xlsx-diff--parse-keyed line prefix 'name nil))))

(defun xlsx-diff--parse-line (line sheet)
  "Parse LINE of a dump into an item, or return nil.
SHEET is the title of the sheet that the last header line opened."
  (or (xlsx-diff--parse-sheet-header line)
      (and sheet (xlsx-diff--parse-sheet-line line sheet))
      (xlsx-diff--parse-workbook-name line)))

(defun xlsx-diff-parse-dump (text)
  "Parse the dump TEXT of a workbook into a list of `xlsx-diff-item'.
The items keep the order of the lines.  Lines of an unknown form are
dropped."
  (let ((lines (xlsx-diff--string-lines text))
        (sheet nil)
        (items nil))
    (dolist (line lines)
      (let ((item (xlsx-diff--parse-line line sheet)))
        (when item
          (when (eq (xlsx-diff-item-kind item) 'sheet-state)
            (setq sheet (xlsx-diff-item-sheet item)))
          (setq items (cons item items)))))
    (nreverse items)))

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

(defun xlsx-diff--make-change (type old new)
  "Return a change of TYPE between the items OLD and NEW.
One of OLD and NEW can be nil."
  (let* ((item (or new old))
         (kind (xlsx-diff-item-kind item))
         (sheet (xlsx-diff-item-sheet item))
         (key (xlsx-diff-item-key item))
         (new-header (and new (xlsx-diff-item-header new)))
         (old-header (and old (xlsx-diff-item-header old)))
         (header (or new-header old-header))
         (old-value (and old (xlsx-diff-item-value old)))
         (new-value (and new (xlsx-diff-item-value new))))
    (xlsx-diff-change-create :type type :kind kind :sheet sheet :key key
                             :header header :old old-value :new new-value)))

(defun xlsx-diff-compare (old-items new-items)
  "Return the changes from OLD-ITEMS to NEW-ITEMS as a list of changes.
Items with the same kind, sheet and key are the same item.  Unchanged
items do not appear.  The result lists the removed and changed items in
the order of OLD-ITEMS, then the added items in the order of NEW-ITEMS."
  (let ((old-table (xlsx-diff--index-items old-items))
        (new-table (xlsx-diff--index-items new-items))
        (changes nil))
    (dolist (old old-items)
      (let* ((id (xlsx-diff--item-id old))
             (new (gethash id new-table))
             (old-value (xlsx-diff-item-value old))
             (new-value (and new (xlsx-diff-item-value new))))
        (cond
         ((null new)
          (let ((change (xlsx-diff--make-change 'removed old nil)))
            (setq changes (cons change changes))))
         ((not (equal old-value new-value))
          (let ((change (xlsx-diff--make-change 'changed old new)))
            (setq changes (cons change changes)))))))
    (dolist (new new-items)
      (let* ((id (xlsx-diff--item-id new))
             (old (gethash id old-table)))
        (unless old
          (let ((change (xlsx-diff--make-change 'added nil new)))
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

(defun xlsx-diff--change-position (change)
  "Return the (COLUMN . ROW) of the cell of CHANGE."
  (let ((coordinate (xlsx-diff-change-key change)))
    (xlsx-diff-split-coordinate coordinate)))

(defun xlsx-diff--cell-change< (a b)
  "Return non-nil if the cell of change A comes before that of B.
Rows come first, then columns."
  (let* ((position-a (xlsx-diff--change-position a))
         (position-b (xlsx-diff--change-position b))
         (row-a (cdr position-a))
         (row-b (cdr position-b))
         (column-a (car position-a))
         (column-b (car position-b)))
    (or (< row-a row-b)
        (and (= row-a row-b) (< column-a column-b)))))

(defun xlsx-diff--kind-rank (kind)
  "Return the sort rank of the hidden-change KIND."
  (cl-case kind
    (sheet-state 0)
    (merge 1)
    (validation 2)
    (t 3)))

(defun xlsx-diff--hidden-change< (a b)
  "Return non-nil if the hidden change A comes before B.
Order by kind, then by key."
  (let* ((kind-a (xlsx-diff-change-kind a))
         (kind-b (xlsx-diff-change-kind b))
         (rank-a (xlsx-diff--kind-rank kind-a))
         (rank-b (xlsx-diff--kind-rank kind-b))
         (key-a (xlsx-diff-change-key a))
         (key-b (xlsx-diff-change-key b)))
    (or (< rank-a rank-b)
        (and (= rank-a rank-b) (string< key-a key-b)))))

(defun xlsx-diff--finish-row (entry)
  "Return the row ENTRY (ROW . REVERSED-CHANGES) with the changes in order."
  (let ((row (car entry))
        (changes (nreverse (cdr entry))))
    (cons row changes)))

(defun xlsx-diff--group-rows (cell-changes)
  "Group CELL-CHANGES by row.
Return a list of (ROW . CHANGES) in row order.  The changes of a row are
in column order."
  (let* ((copy (copy-sequence cell-changes))
         (sorted (cl-stable-sort copy #'xlsx-diff--cell-change<))
         (entries nil))
    (dolist (change sorted)
      (let* ((position (xlsx-diff--change-position change))
             (row (cdr position))
             (current (car entries)))
        (if (and current (= (car current) row))
            (let ((changes (cdr current)))
              (setcdr current (cons change changes)))
          (let ((entry (cons row (list change))))
            (setq entries (cons entry entries))))))
    (let ((ordered (nreverse entries)))
      (mapcar #'xlsx-diff--finish-row ordered))))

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

(defun xlsx-diff--make-sheet (name changes)
  "Return the `xlsx-diff-sheet' of the sheet NAME for CHANGES, or nil.
Return nil if CHANGES has no change of that sheet."
  (let* ((own (xlsx-diff--changes-of-sheet changes name))
         (cells (cl-remove-if-not #'xlsx-diff--cell-change-p own))
         (others (cl-remove-if #'xlsx-diff--cell-change-p own))
         (rows (xlsx-diff--group-rows cells))
         (hidden (xlsx-diff--sort-hidden others)))
    (when own
      (xlsx-diff-sheet-create :name name :rows rows :hidden hidden))))

(defun xlsx-diff-group (changes sheet-order)
  "Group CHANGES into an `xlsx-diff-report'.
SHEET-ORDER is the list of sheet titles in report order.  Sheets without
changes do not appear.  Changes of workbook-level names come last."
  (let ((sheets nil)
        (workbook-changes (cl-remove-if #'xlsx-diff-change-sheet changes)))
    (dolist (name sheet-order)
      (let ((sheet (xlsx-diff--make-sheet name changes)))
        (when sheet
          (setq sheets (cons sheet sheets)))))
    (let ((names (xlsx-diff--sort-hidden workbook-changes)))
      (xlsx-diff-report-create :sheets (nreverse sheets) :names names))))

(defun xlsx-diff-build-report (old-items new-items)
  "Compare OLD-ITEMS with NEW-ITEMS and return the `xlsx-diff-report'."
  (let ((changes (xlsx-diff-compare old-items new-items))
        (order (xlsx-diff-sheet-order old-items new-items)))
    (xlsx-diff-group changes order)))

(defun xlsx-diff-report-empty-p (report)
  "Return non-nil if REPORT has no change."
  (and (null (xlsx-diff-report-sheets report))
       (null (xlsx-diff-report-names report))))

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

(defun xlsx-diff--change-label (change)
  "Return the text that names the item of CHANGE."
  (let ((kind (xlsx-diff-change-kind change))
        (key (xlsx-diff-change-key change))
        (header (xlsx-diff-change-header change)))
    (cl-case kind
      (cell (if header (format "%s [%s]" key header) key))
      (merge (format "merged %s" key))
      (validation (format "validation %s" key))
      (name (format "name %s" key))
      (t key))))

(defun xlsx-diff--side-text (value face)
  "Return VALUE in FACE, or a dim mark if VALUE is nil."
  (if value
      (propertize value 'face face)
    (propertize "∅" 'face 'shadow)))

(defun xlsx-diff--change-line (change)
  "Return the one-line text of CHANGE, marked as a change line."
  (let* ((label (xlsx-diff--change-label change))
         (type (xlsx-diff-change-type change))
         (merge-p (eq (xlsx-diff-change-kind change) 'merge))
         (old (xlsx-diff-change-old change))
         (new (xlsx-diff-change-new change))
         (face (if (eq type 'added) 'xlsx-diff-added 'xlsx-diff-removed))
         (merge-text (propertize (symbol-name type) 'face face))
         (old-text (xlsx-diff--side-text old 'xlsx-diff-removed))
         (arrow (propertize " → " 'face 'xlsx-diff-changed))
         (new-text (xlsx-diff--side-text new 'xlsx-diff-added))
         (values (if merge-p merge-text (concat old-text arrow new-text)))
         (line (concat label ": " values)))
    (propertize line 'xlsx-diff-change t)))

(defun xlsx-diff--insert-changes (changes)
  "Insert one line for each of CHANGES."
  (dolist (change changes)
    (let ((line (xlsx-diff--change-line change)))
      (insert line "\n"))))

(defun xlsx-diff--insert-sheet (sheet)
  "Insert the headings and change lines of SHEET."
  (let* ((name (xlsx-diff-sheet-name sheet))
         (title (format "Sheet: %s" name))
         (hidden (xlsx-diff-sheet-hidden sheet)))
    (xlsx-diff--insert-heading 1 title)
    (dolist (entry (xlsx-diff-sheet-rows sheet))
      (let ((row-title (format "Row %d" (car entry))))
        (xlsx-diff--insert-heading 2 row-title)
        (xlsx-diff--insert-changes (cdr entry))))
    (when hidden
      (xlsx-diff--insert-heading 2 "Hidden changes")
      (xlsx-diff--insert-changes hidden))))

(defun xlsx-diff--insert-report (report old-label new-label)
  "Insert REPORT at point, below lines that name OLD-LABEL and NEW-LABEL."
  (let ((names (xlsx-diff-report-names report)))
    (insert "Old: " old-label "\nNew: " new-label "\n\n")
    (if (xlsx-diff-report-empty-p report)
        (insert "No changes.\n")
      (dolist (sheet (xlsx-diff-report-sheets report))
        (xlsx-diff--insert-sheet sheet))
      (when names
        (xlsx-diff--insert-heading 1 "Workbook names")
        (xlsx-diff--insert-changes names)))))

;;;; Controller

(defgroup xlsx-diff nil
  "Cell-level diff of Excel workbooks."
  :group 'tools
  :prefix "xlsx-diff-")

(defcustom xlsx-diff-by-column nil
  "If non-nil, label each cell with the header text of its column.
This passes `--by-column' to the tool.  A header row must have at least
three text cells in the first 20 rows."
  :type 'boolean)

(defconst xlsx-diff--script
  (expand-file-name "xlsx_textconv.py"
                    (file-name-directory (or load-file-name
                                             buffer-file-name
                                             default-directory)))
  "File name of the Python tool that dumps a workbook as text.")

(cl-defstruct (xlsx-diff-side (:constructor xlsx-diff-side-create))
  "One workbook to compare.
If REV is nil, FILE is the absolute name of a file to read as it is.
Otherwise FILE is the name of a file relative to ROOT, the top directory
of a Git repository, and REV is the revision to read it from."
  root rev file)

;;;;; Read the workbooks

(defun xlsx-diff--find-uv ()
  "Return the file name of `uv', or signal a `user-error' if it is missing."
  (or (executable-find "uv")
      (user-error "Cannot find `uv'; install it to run the Excel tool")))

;; Copy of the logic of `difftool--write-blob' in lisp/difftool/difftool.el.
(defun xlsx-diff--write-blob (root rev file dest)
  "Write FILE of REV in the Git repository ROOT to the file DEST.
Signal a `user-error' if Git fails."
  (let* ((default-directory root)
         (coding-system-for-read 'binary)
         (coding-system-for-write 'binary)
         (spec (concat rev ":" file))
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

(defun xlsx-diff--tool-arguments (path)
  "Return the arguments of `uv' that dump the workbook PATH."
  (let ((base (list "run" xlsx-diff--script))
        (option (when xlsx-diff-by-column (list "--by-column")))
        (target (list path)))
    (append base option target)))

(defun xlsx-diff--read-stderr (file)
  "Return the trimmed text of the file FILE, or an empty string."
  (if (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((text (buffer-string)))
          (string-trim text)))
    ""))

(defun xlsx-diff--dump (path temp-dir index)
  "Return the text dump of the workbook PATH.
Keep the standard error of the tool in a file of TEMP-DIR that INDEX makes
unique.  Signal a `user-error' with that text if the tool fails."
  (let* ((uv (xlsx-diff--find-uv))
         (stderr-name (format "stderr-%d" index))
         (stderr-file (expand-file-name stderr-name temp-dir))
         (destination (list t stderr-file))
         (arguments (xlsx-diff--tool-arguments path))
         (coding-system-for-read 'utf-8))
    (with-temp-buffer
      (let ((status (apply #'call-process uv nil destination nil arguments)))
        (unless (eq status 0)
          (let ((errors (xlsx-diff--read-stderr stderr-file)))
            (user-error "The Excel tool failed on %s (status %s): %s"
                        path status errors)))
        (buffer-string)))))

(defun xlsx-diff--compute-report (old-side new-side)
  "Return the `xlsx-diff-report' between the workbooks OLD-SIDE and NEW-SIDE.
Remove the temporary files before it returns."
  (let ((temp-dir (make-temp-file "xlsx-diff" t)))
    (unwind-protect
        (let* ((default-directory temp-dir)
               (old-path (xlsx-diff--side-path old-side temp-dir 0))
               (new-path (xlsx-diff--side-path new-side temp-dir 1))
               (old-text (xlsx-diff--dump old-path temp-dir 0))
               (new-text (xlsx-diff--dump new-path temp-dir 1))
               (old-items (xlsx-diff-parse-dump old-text))
               (new-items (xlsx-diff-parse-dump new-text)))
          (xlsx-diff-build-report old-items new-items))
      (delete-directory temp-dir t))))

;;;;; Buffer and mode

(defvar-local xlsx-diff--request nil
  "The (OLD-SIDE . NEW-SIDE) that the buffer shows, for `xlsx-diff-refresh'.")

(defun xlsx-diff--side-label (side)
  "Return the long name of SIDE."
  (let ((rev (xlsx-diff-side-rev side))
        (file (xlsx-diff-side-file side)))
    (if rev (format "%s:%s" rev file) file)))

(defun xlsx-diff--side-short-label (side)
  "Return the short name of SIDE, for a buffer name."
  (let* ((rev (xlsx-diff-side-rev side))
         (file (xlsx-diff-side-file side))
         (basename (file-name-nondirectory file)))
    (if rev (format "%s@%s" basename rev) basename)))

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
    (xlsx-diff--show old-side new-side)))

(defvar-keymap xlsx-diff-mode-map
  :doc "Keymap of `xlsx-diff-mode'."
  :parent special-mode-map
  "n" #'xlsx-diff-next-change
  "p" #'xlsx-diff-previous-change
  "TAB" #'xlsx-diff-toggle-fold
  "g" #'xlsx-diff-refresh)

(define-derived-mode xlsx-diff-mode special-mode "XLSX-Diff"
  "Major mode that shows the changes between two Excel workbooks.
The buffer has outline headings for sheets, rows, hidden changes and
workbook names.

\\{xlsx-diff-mode-map}"
  (setq-local outline-regexp "\\*+ ")
  (setq-local outline-level #'xlsx-diff--outline-level)
  (setq-local truncate-lines nil)
  (outline-minor-mode 1))

(defun xlsx-diff--show (old-side new-side)
  "Compare OLD-SIDE with NEW-SIDE and show the result in its buffer."
  (let* ((report (xlsx-diff--compute-report old-side new-side))
         (name (xlsx-diff--buffer-name old-side new-side))
         (old-label (xlsx-diff--side-label old-side))
         (new-label (xlsx-diff--side-label new-side))
         (buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'xlsx-diff-mode)
        (xlsx-diff-mode))
      (setq xlsx-diff--request (cons old-side new-side))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (xlsx-diff--insert-report report old-label new-label))
      (goto-char (point-min)))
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
    (xlsx-diff--show old-side new-side)))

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
If REV is nil or empty, return the side for the file in the working tree."
  (if (or (null rev) (string-empty-p rev))
      (let ((absolute (expand-file-name relative root)))
        (xlsx-diff-side-create :file absolute))
    (xlsx-diff-side-create :root root :rev rev :file relative)))

;;;###autoload
(defun xlsx-diff-file-revisions (file rev-a rev-b)
  "Show the changes of the workbook FILE between the revisions REV-A and REV-B.
An empty or nil revision means the file in the working tree."
  (interactive (xlsx-diff--read-revisions))
  (let* ((absolute (expand-file-name file))
         (root (xlsx-diff--repository-root absolute))
         (relative (file-relative-name absolute root))
         (old-side (xlsx-diff--revision-side root relative rev-a))
         (new-side (xlsx-diff--revision-side root relative rev-b)))
    (xlsx-diff--show old-side new-side)))

;;;;; Magit

(declare-function magit-file-at-point "magit-git")
(declare-function magit-toplevel "magit-git")
(declare-function magit-commit-at-point "magit-git")
(defvar magit-buffer-range)
(defvar magit-buffer-revision)

(defun xlsx-diff--merge-base (root rev-a rev-b)
  "Return the merge base of REV-A and REV-B in the Git repository ROOT."
  (let ((default-directory root))
    (with-temp-buffer
      (let ((status (call-process "git" nil t nil "merge-base" rev-a rev-b))
            (output (buffer-string)))
        (unless (eq status 0)
          (user-error "Git cannot find a merge base: %s" (string-trim output)))
        (string-trim output)))))

(defun xlsx-diff--range-revisions (root range)
  "Return the (OLD . NEW) revisions of the Git RANGE in the repository ROOT.
RANGE is `A..B' or `A...B'.  A missing end means HEAD.  A RANGE with no
dots is one revision, which is compared with the working tree."
  (let* ((three-dots (string-search "..." range))
         (separator (if three-dots "..." ".."))
         (parts (xlsx-diff--split-at range separator)))
    (if (null parts)
        (cons range nil)
      (let* ((before (car parts))
             (after (cdr parts))
             (rev-a (if (string-empty-p before) "HEAD" before))
             (rev-b (if (string-empty-p after) "HEAD" after)))
        (if three-dots
            (let ((base (xlsx-diff--merge-base root rev-a rev-b)))
              (cons base rev-b))
          (cons rev-a rev-b))))))

(defun xlsx-diff--commit-revisions (commit)
  "Return the (OLD . NEW) revisions that show what COMMIT changed."
  (let ((parent (concat commit "^")))
    (cons parent commit)))

(defun xlsx-diff--magit-revisions (root)
  "Return the (OLD . NEW) revisions that the current Magit buffer shows.
ROOT is the top directory of the repository.  In a diff of a range, use
the range.  In a revision buffer or at a commit in a log, use the commit
and its first parent.  Elsewhere compare HEAD with the working tree,
where NEW is nil."
  (let ((range (and (boundp 'magit-buffer-range) magit-buffer-range))
        (revision (and (boundp 'magit-buffer-revision) magit-buffer-revision))
        (commit (magit-commit-at-point)))
    (cond
     ((stringp range) (xlsx-diff--range-revisions root range))
     ((stringp revision) (xlsx-diff--commit-revisions revision))
     (commit (xlsx-diff--commit-revisions commit))
     (t (cons "HEAD" nil)))))

;;;###autoload
(defun xlsx-diff-magit-dwim ()
  "Show the changes of the workbook at point in a Magit buffer.
The file comes from the diff or log at point.  See
`xlsx-diff--magit-revisions' for the revisions."
  (interactive)
  (unless (fboundp 'magit-file-at-point)
    (user-error "Magit is not loaded"))
  (let* ((relative (magit-file-at-point nil t))
         (root (magit-toplevel))
         (absolute (expand-file-name relative root))
         (revisions (xlsx-diff--magit-revisions root)))
    (unless (string-match-p "\\.xls[xm]\\'" absolute)
      (user-error "%s is not an Excel workbook" relative))
    (xlsx-diff-file-revisions absolute (car revisions) (cdr revisions))))

(provide 'xlsx-diff)

;;; xlsx-diff.el ends here
