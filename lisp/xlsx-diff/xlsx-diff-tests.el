;;; xlsx-diff-tests.el --- Tests for the Model of xlsx-diff  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L lisp/xlsx-diff -l lisp/xlsx-diff/xlsx-diff-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; The tests use JSON Lines dump text as fixtures.  They need no process
;; or daemon.

;;; Code:

(require 'ert)
(require 'xlsx-diff)

;;;; Fixture helpers

(defun xlsx-diff-tests--line (kind sheet key &rest fields)
  "Return one JSON Lines text line for an item.
KIND, SHEET and KEY are strings (SHEET can be nil).  FIELDS is a plist of
more fields, such as (:value \"1\"); a nil value becomes a JSON null."
  (let* ((base (list :kind kind :sheet (or sheet :null) :key key))
         (extra (cl-loop for (name value) on fields by #'cddr
                         append (list name (or value :null))))
         (object (append base extra)))
    (json-serialize object)))

(defun xlsx-diff-tests--sheet (sheet &optional state)
  "Return the line of the sheet state of SHEET, `visible' if STATE is nil."
  (xlsx-diff-tests--line "sheet-state" sheet "state" :value (or state "visible")))

(defun xlsx-diff-tests--cell (sheet key value &optional header)
  "Return the line of the cell KEY of SHEET with VALUE and HEADER."
  (xlsx-diff-tests--line "cell" sheet key :value value :header header))

(defun xlsx-diff-tests--merge (sheet key)
  "Return the line of the merged range KEY of SHEET."
  (xlsx-diff-tests--line "merge" sheet key))

(defun xlsx-diff-tests--validation (sheet key value)
  "Return the line of the validation KEY of SHEET with VALUE."
  (xlsx-diff-tests--line "validation" sheet key :value value))

(defun xlsx-diff-tests--name (sheet key value)
  "Return the line of the name KEY of SHEET (nil for the workbook) with VALUE."
  (xlsx-diff-tests--line "name" sheet key :value value))

(defun xlsx-diff-tests--comment (sheet key value)
  "Return the line of the comment on the cell KEY of SHEET with VALUE."
  (xlsx-diff-tests--line "comment" sheet key :value value))

(defun xlsx-diff-tests--number-format (sheet key value)
  "Return the line of the number format of the cell KEY of SHEET with VALUE."
  (xlsx-diff-tests--line "number-format" sheet key :value value))

(defun xlsx-diff-tests--conditional-format (sheet key value)
  "Return the line of the conditional format KEY of SHEET with VALUE."
  (xlsx-diff-tests--line "conditional-format" sheet key :value value))

(defun xlsx-diff-tests--table (sheet key value)
  "Return the line of the table KEY of SHEET with VALUE."
  (xlsx-diff-tests--line "table" sheet key :value value))

(defun xlsx-diff-tests--dump (&rest lines)
  "Return the dump text of LINES."
  (string-join lines "\n"))

(defconst xlsx-diff-tests--dump-all-forms
  (xlsx-diff-tests--dump
   (xlsx-diff-tests--sheet "Library")
   (xlsx-diff-tests--cell "Library" "A1" "'Name'")
   (xlsx-diff-tests--cell "Library" "N7" "'old'" "Index Set")
   (xlsx-diff-tests--merge "Library" "A1:C1")
   (xlsx-diff-tests--validation "Library" "A2:A9"
                                "type=list formula1=\"a,b\"")
   (xlsx-diff-tests--name "Library" "LocalRange" "Library!$B$1")
   (xlsx-diff-tests--sheet "Hidden Tab" "hidden")
   (xlsx-diff-tests--name nil "GlobalRange"
                          "Library!$A$1:$A$5 [hidden] comment='x'"))
  "A dump with every kind of item.")

(defun xlsx-diff-tests--items (text)
  "Return the items of the dump TEXT as lists (KIND SHEET KEY VALUE HEADER)."
  (let ((items (xlsx-diff-parse-dump text)))
    (mapcar (lambda (item)
              (list (xlsx-diff-item-kind item)
                    (xlsx-diff-item-sheet item)
                    (xlsx-diff-item-key item)
                    (xlsx-diff-item-value item)
                    (and (xlsx-diff-cell-p item)
                         (xlsx-diff-cell-header item))))
            items)))

(defun xlsx-diff-tests--change-value (item)
  "Return the value of ITEM, or nil if ITEM is nil."
  (and item (xlsx-diff-item-value item)))

(defun xlsx-diff-tests--summary (change)
  "Return CHANGE as a list (TYPE KIND SHEET KEY OLD-VALUE NEW-VALUE)."
  (let ((old (xlsx-diff-change-old change))
        (new (xlsx-diff-change-new change)))
    (list (xlsx-diff-change-type change)
          (xlsx-diff-change-kind change)
          (xlsx-diff-change-sheet change)
          (xlsx-diff-change-key change)
          (xlsx-diff-tests--change-value old)
          (xlsx-diff-tests--change-value new))))

(defun xlsx-diff-tests--report (old new &optional axis)
  "Return the report of the dump texts OLD and NEW.
Group the cell changes on AXIS, `row' if nil."
  (let ((old-items (xlsx-diff-parse-dump old))
        (new-items (xlsx-diff-parse-dump new))
        (group-axis (or axis 'row)))
    (xlsx-diff-build-report old-items new-items group-axis)))

(defun xlsx-diff-tests--group-layout (sheet)
  "Return the groups of SHEET as (NUMBER KEY...) lists."
  (mapcar (lambda (group)
            (cons (car group)
                  (mapcar #'xlsx-diff-change-key (cdr group))))
          (xlsx-diff-sheet-groups sheet)))

;;;; Coordinates

(ert-deftest xlsx-diff-test-column-number ()
  (should (= 1 (xlsx-diff-column-number "A")))
  (should (= 26 (xlsx-diff-column-number "Z")))
  (should (= 27 (xlsx-diff-column-number "AA")))
  (should (= 703 (xlsx-diff-column-number "AAA"))))

(ert-deftest xlsx-diff-test-column-name ()
  (should (equal "A" (xlsx-diff-column-name 1)))
  (should (equal "Z" (xlsx-diff-column-name 26)))
  (should (equal "AA" (xlsx-diff-column-name 27)))
  (should (equal "ZZ" (xlsx-diff-column-name 702)))
  (should (equal "AAA" (xlsx-diff-column-name 703))))

(ert-deftest xlsx-diff-test-split-coordinate ()
  (should (equal '(14 . 7) (xlsx-diff-split-coordinate "N7")))
  (should (equal '(1 . 1) (xlsx-diff-split-coordinate "A1")))
  (should (equal '(28 . 120) (xlsx-diff-split-coordinate "AB120")))
  (should-not (xlsx-diff-split-coordinate "7N"))
  (should-not (xlsx-diff-split-coordinate "N"))
  (should-not (xlsx-diff-split-coordinate "7"))
  (should-not (xlsx-diff-split-coordinate "N7x"))
  (should-not (xlsx-diff-split-coordinate "")))

;;;; Parse

(ert-deftest xlsx-diff-test-parse-every-kind ()
  (should (equal
           '((sheet-state "Library" "state" "visible" nil)
             (cell "Library" "A1" "'Name'" nil)
             (cell "Library" "N7" "'old'" "Index Set")
             (merge "Library" "A1:C1" nil nil)
             (validation "Library" "A2:A9" "type=list formula1=\"a,b\"" nil)
             (name "Library" "LocalRange" "Library!$B$1" nil)
             (sheet-state "Hidden Tab" "state" "hidden" nil)
             (name nil "GlobalRange"
                   "Library!$A$1:$A$5 [hidden] comment='x'" nil))
           (xlsx-diff-tests--items xlsx-diff-tests--dump-all-forms))))

(ert-deftest xlsx-diff-test-parse-sheet-title-with-punctuation ()
  (should (equal
           '((sheet-state "My Sheet!" "state" "visible" nil)
             (cell "My Sheet!" "B2" "1" nil)
             (merge "My Sheet!" "A1:B1" nil nil))
           (xlsx-diff-tests--items
            (xlsx-diff-tests--dump
             (xlsx-diff-tests--sheet "My Sheet!")
             (xlsx-diff-tests--cell "My Sheet!" "B2" "1")
             (xlsx-diff-tests--merge "My Sheet!" "A1:B1"))))))

(ert-deftest xlsx-diff-test-parse-header-and-title-with-line-syntax ()
  "A header with `]: ' and a sheet title with ` name ' are plain data."
  (should (equal
           '((sheet-state "A name B" "state" "visible" nil)
             (cell "A name B" "A1" "'x: y'" "H]: [I")
             (name "A name B" "N" "A!$A$1" nil))
           (xlsx-diff-tests--items
            (xlsx-diff-tests--dump
             (xlsx-diff-tests--sheet "A name B")
             (xlsx-diff-tests--cell "A name B" "A1" "'x: y'" "H]: [I")
             (xlsx-diff-tests--name "A name B" "N" "A!$A$1"))))))

(ert-deftest xlsx-diff-test-parse-crlf-and-blank-lines ()
  (let ((text (concat (xlsx-diff-tests--sheet "S") "\r\n\r\n"
                      (xlsx-diff-tests--cell "S" "A1" "1") "\r\n")))
    (should (equal '((sheet-state "S" "state" "visible" nil)
                     (cell "S" "A1" "1" nil))
                   (xlsx-diff-tests--items text)))))

(ert-deftest xlsx-diff-test-parse-drops-malformed-lines ()
  (let ((text (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               "random text"
               "{\"kind\": \"cell\", \"sheet\": \"S\", \"key\": "
               "[1, 2]"
               "{\"kind\": 5, \"key\": \"A1\"}"
               "{\"kind\": \"cell\", \"sheet\": \"S\"}"
               (xlsx-diff-tests--cell "S" "A2" "2"))))
    (should (equal '((sheet-state "S" "state" "visible" nil)
                     (cell "S" "A2" "2" nil))
                   (xlsx-diff-tests--items text)))))

(ert-deftest xlsx-diff-test-parse-empty-text ()
  (should (null (xlsx-diff-parse-dump ""))))

(ert-deftest xlsx-diff-test-unlisted-kind-gets-defaults ()
  (let* ((line (xlsx-diff-tests--line "comment" "S" "A1" :value "note"))
         (items (xlsx-diff-parse-dump line))
         (item (car items)))
    (should (= 1 (length items)))
    (should (eq 'xlsx-diff-item (type-of item)))
    (should (eq 'comment (xlsx-diff-item-kind item)))
    (should (equal "note" (xlsx-diff-item-value item)))
    (should (= 5 (xlsx-diff-item-rank item)))
    (should (equal "comment A1" (xlsx-diff-item-label item 'row)))))

(ert-deftest xlsx-diff-test-item-ranks ()
  (let ((items (xlsx-diff-parse-dump xlsx-diff-tests--dump-all-forms)))
    (should (equal '(0 5 5 1 2 5 0 5)
                   (mapcar #'xlsx-diff-item-rank items)))))

(ert-deftest xlsx-diff-test-table-and-conditional-format-ranks ()
  (let* ((text (xlsx-diff-tests--dump
                (xlsx-diff-tests--table "S" "Tbl" "ref=A1:B2")
                (xlsx-diff-tests--conditional-format "S" "A2:C2" "type=cellIs")))
         (items (xlsx-diff-parse-dump text)))
    (should (equal '(3 4) (mapcar #'xlsx-diff-item-rank items)))))

(ert-deftest xlsx-diff-test-read-items-uses-dump-function ()
  (let* ((old-side 'old)
         (new-side 'new)
         (seen nil)
         (dump-function
          (lambda (side)
            (setq seen (cons side seen))
            (if (eq side 'old)
                (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "S")
                                       (xlsx-diff-tests--cell "S" "A1" "1"))
              (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "S")))))
         (result (xlsx-diff-read-items dump-function old-side new-side)))
    (should (equal '(old new) (reverse seen)))
    (should (= 2 (length (car result))))
    (should (= 1 (length (cdr result))))
    (should (xlsx-diff-cell-p (cadr (car result))))))

;;;; Compare

(ert-deftest xlsx-diff-test-compare-pairs-added-removed-changed ()
  (let* ((old (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "S")
                                      (xlsx-diff-tests--cell "S" "A1" "'same'")
                                      (xlsx-diff-tests--cell "S" "A2" "'old'")
                                      (xlsx-diff-tests--cell "S" "A3" "'gone'"))))
         (new (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "S")
                                      (xlsx-diff-tests--cell "S" "A1" "'same'")
                                      (xlsx-diff-tests--cell "S" "A2" "'new'")
                                      (xlsx-diff-tests--cell "S" "A4" "'fresh'"))))
         (changes (mapcar #'xlsx-diff-tests--summary
                          (xlsx-diff-compare old new))))
    (should (equal '((changed cell "S" "A2" "'old'" "'new'")
                     (removed cell "S" "A3" "'gone'" nil)
                     (added cell "S" "A4" nil "'fresh'"))
                   changes))))

(ert-deftest xlsx-diff-test-compare-identical-is-empty ()
  (let ((items (xlsx-diff-parse-dump xlsx-diff-tests--dump-all-forms)))
    (should (null (xlsx-diff-compare items items)))
    (should (null (xlsx-diff-compare items items 'column)))))

(ert-deftest xlsx-diff-test-compare-hidden-kinds ()
  (let* ((old (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump
                (xlsx-diff-tests--sheet "S")
                (xlsx-diff-tests--merge "S" "A1:B1")
                (xlsx-diff-tests--validation "S" "A1" "type=list formula1=x")
                (xlsx-diff-tests--name "S" "N" "S!$A$1")
                (xlsx-diff-tests--name nil "G" "S!$A$1"))))
         (new (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump
                (xlsx-diff-tests--sheet "S" "hidden")
                (xlsx-diff-tests--merge "S" "A1:C1")
                (xlsx-diff-tests--validation "S" "A1" "type=list formula1=y")
                (xlsx-diff-tests--name "S" "N" "S!$A$2")
                (xlsx-diff-tests--name nil "G" "S!$A$2"))))
         (changes (mapcar #'xlsx-diff-tests--summary
                          (xlsx-diff-compare old new))))
    (should (member '(changed sheet-state "S" "state" "visible" "hidden")
                    changes))
    (should (member '(removed merge "S" "A1:B1" nil nil) changes))
    (should (member '(added merge "S" "A1:C1" nil nil) changes))
    (should (member '(changed validation "S" "A1"
                              "type=list formula1=x" "type=list formula1=y")
                    changes))
    (should (member '(changed name "S" "N" "S!$A$1" "S!$A$2") changes))
    (should (member '(changed name nil "G" "S!$A$1" "S!$A$2") changes))))

(ert-deftest xlsx-diff-test-compare-same-key-in-two-sheets-is-two-items ()
  (let* ((old (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "A")
                                      (xlsx-diff-tests--cell "A" "A1" "1")
                                      (xlsx-diff-tests--sheet "B")
                                      (xlsx-diff-tests--cell "B" "A1" "1"))))
         (new (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "A")
                                      (xlsx-diff-tests--cell "A" "A1" "1")
                                      (xlsx-diff-tests--sheet "B")
                                      (xlsx-diff-tests--cell "B" "A1" "2"))))
         (changes (mapcar #'xlsx-diff-tests--summary
                          (xlsx-diff-compare old new))))
    (should (equal '((changed cell "B" "A1" "1" "2")) changes))))

(ert-deftest xlsx-diff-test-compare-keeps-header-on-item ()
  (let* ((old (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump
                (xlsx-diff-tests--sheet "S")
                (xlsx-diff-tests--cell "S" "N7" "'a'" "Index Set"))))
         (new (xlsx-diff-parse-dump
               (xlsx-diff-tests--dump
                (xlsx-diff-tests--sheet "S")
                (xlsx-diff-tests--cell "S" "N7" "'b'" "Index Set"))))
         (changes (xlsx-diff-compare old new))
         (item (xlsx-diff-change-item (car changes))))
    (should (equal "Index Set" (xlsx-diff-cell-header item)))))

(ert-deftest xlsx-diff-test-compare-header-only-change-depends-on-axis ()
  (let ((old (xlsx-diff-parse-dump
              (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "N7" "'a'" "Old Name"))))
        (new (xlsx-diff-parse-dump
              (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "N7" "'a'" "New Name")))))
    (should (null (xlsx-diff-compare old new)))
    (should (null (xlsx-diff-compare old new 'row)))
    (let ((changes (xlsx-diff-compare old new 'column)))
      (should (equal '((changed cell "S" "N7" "'a'" "'a'"))
                     (mapcar #'xlsx-diff-tests--summary changes))))))

;;;; Group

(defconst xlsx-diff-tests--scattered-cells
  (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "S")
                         (xlsx-diff-tests--cell "S" "B2" "1")
                         (xlsx-diff-tests--cell "S" "A10" "1")
                         (xlsx-diff-tests--cell "S" "AA2" "1")
                         (xlsx-diff-tests--cell "S" "A2" "1")
                         (xlsx-diff-tests--cell "S" "C1" "1"))
  "A dump with cells in no row or column order.")

(ert-deftest xlsx-diff-test-group-sorts-by-row-then-column ()
  (let* ((old (xlsx-diff-tests--sheet "S"))
         (report (xlsx-diff-tests--report old xlsx-diff-tests--scattered-cells))
         (sheet (car (xlsx-diff-report-sheets report)))
         (layout (xlsx-diff-tests--group-layout sheet)))
    (should (eq 'row (xlsx-diff-sheet-axis sheet)))
    (should (equal '((1 "C1") (2 "A2" "B2" "AA2") (10 "A10")) layout))))

(ert-deftest xlsx-diff-test-group-by-column-sorts-by-column-then-row ()
  (let* ((old (xlsx-diff-tests--sheet "S"))
         (report (xlsx-diff-tests--report old xlsx-diff-tests--scattered-cells
                                          'column))
         (sheet (car (xlsx-diff-report-sheets report)))
         (layout (xlsx-diff-tests--group-layout sheet)))
    (should (eq 'column (xlsx-diff-sheet-axis sheet)))
    (should (equal '((1 "A2" "A10") (2 "B2") (3 "C1") (27 "AA2")) layout))))

(ert-deftest xlsx-diff-test-build-report-rejects-unknown-axis ()
  (let ((items (xlsx-diff-parse-dump xlsx-diff-tests--scattered-cells)))
    (should-error (xlsx-diff-build-report items items 'diagonal))))

(ert-deftest xlsx-diff-test-group-hidden-after-cells-in-kind-order ()
  (let* ((old (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--name "S" "Z" "1")
               (xlsx-diff-tests--validation "S" "B1" "type=list formula1=x")
               (xlsx-diff-tests--merge "S" "D1:E1")))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S" "hidden")
               (xlsx-diff-tests--cell "S" "A1" "1")
               (xlsx-diff-tests--name "S" "A" "2")
               (xlsx-diff-tests--validation "S" "A1" "type=list formula1=y")
               (xlsx-diff-tests--merge "S" "A1:B1")))
         (report (xlsx-diff-tests--report old new))
         (sheet (car (xlsx-diff-report-sheets report)))
         (hidden (xlsx-diff-sheet-hidden sheet))
         (order (mapcar (lambda (change)
                          (list (xlsx-diff-change-kind change)
                                (xlsx-diff-change-key change)))
                        hidden))
         (names (xlsx-diff-sheet-names sheet))
         (name-keys (mapcar #'xlsx-diff-change-key names)))
    (should (= 1 (length (xlsx-diff-sheet-groups sheet))))
    (should (equal '((sheet-state "state")
                     (merge "A1:B1")
                     (merge "D1:E1")
                     (validation "A1")
                     (validation "B1"))
                   order))
    (should (equal '("A" "Z") name-keys))))

(ert-deftest xlsx-diff-test-group-sheet-order-and-workbook-names-last ()
  (let* ((old (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "Gone")
               (xlsx-diff-tests--cell "Gone" "A1" "1")
               (xlsx-diff-tests--sheet "Kept")
               (xlsx-diff-tests--name nil "G" "1")))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "Zed")
               (xlsx-diff-tests--cell "Zed" "A1" "1")
               (xlsx-diff-tests--sheet "Kept")
               (xlsx-diff-tests--cell "Kept" "A1" "2")
               (xlsx-diff-tests--name nil "G" "2")))
         (report (xlsx-diff-tests--report old new))
         (names (mapcar #'xlsx-diff-sheet-name
                        (xlsx-diff-report-sheets report)))
         (workbook (mapcar #'xlsx-diff-change-key
                           (xlsx-diff-report-names report))))
    (should (equal '("Zed" "Kept" "Gone") names))
    (should (equal '("G") workbook))))

(ert-deftest xlsx-diff-test-group-drops-sheets-without-changes ()
  (let* ((text (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "A")
                                      (xlsx-diff-tests--cell "A" "A1" "1")
                                      (xlsx-diff-tests--sheet "B")
                                      (xlsx-diff-tests--cell "B" "A1" "1")))
         (new (xlsx-diff-tests--dump (xlsx-diff-tests--sheet "A")
                                     (xlsx-diff-tests--cell "A" "A1" "1")
                                     (xlsx-diff-tests--sheet "B")
                                     (xlsx-diff-tests--cell "B" "A1" "2")))
         (report (xlsx-diff-tests--report text new)))
    (should (equal '("B") (mapcar #'xlsx-diff-sheet-name
                                  (xlsx-diff-report-sheets report))))))

(ert-deftest xlsx-diff-test-report-empty-p ()
  (let ((report (xlsx-diff-tests--report xlsx-diff-tests--dump-all-forms
                                         xlsx-diff-tests--dump-all-forms)))
    (should (xlsx-diff-report-empty-p report)))
  (let ((report (xlsx-diff-tests--report "" (xlsx-diff-tests--sheet "S"))))
    (should-not (xlsx-diff-report-empty-p report))))

;;;; View

(ert-deftest xlsx-diff-test-view-renders-headings-and-lines ()
  (let* ((old (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "Library")
               (xlsx-diff-tests--cell "Library" "N7" "'old'" "Index Set")
               (xlsx-diff-tests--merge "Library" "A1:B1")))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "Library")
               (xlsx-diff-tests--cell "Library" "N7" "'new'" "Index Set")))
         (report (xlsx-diff-tests--report old new)))
    (with-temp-buffer
      (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
      (should (equal (concat "Old: old.xlsx\nNew: new.xlsx\n\n"
                             "* Sheet: Library\n"
                             "** Row 7\n"
                             "N7: 'old' → 'new'\n"
                             "** Hidden changes\n"
                             "merged A1:B1: removed\n")
                     (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest xlsx-diff-test-view-renders-column-headings ()
  (let* ((old (xlsx-diff-tests--sheet "S"))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "N7" "'a'" "Index Set")
               (xlsx-diff-tests--cell "S" "AA2" "'b'")))
         (report (xlsx-diff-tests--report old new 'column)))
    (with-temp-buffer
      (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
      (should (equal (concat "Old: old.xlsx\nNew: new.xlsx\n\n"
                             "* Sheet: S\n"
                             "** Column N [Index Set]\n"
                             "N7 [Index Set]: ∅ → 'a'\n"
                             "** Column AA\n"
                             "AA2: ∅ → 'b'\n")
                     (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest xlsx-diff-test-view-renders-header-rename-on-column-axis ()
  (let* ((old (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "N7" "'a'" "Old Name")))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "N7" "'a'" "New Name")))
         (report (xlsx-diff-tests--report old new 'column)))
    (with-temp-buffer
      (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
      (should (string-search "N7 [Old Name → New Name]: 'a' → 'a'\n"
                             (buffer-string))))))

(ert-deftest xlsx-diff-test-view-renders-named-ranges-without-label ()
  (let* ((old (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--name "S" "Local" "S!$A$1")
               (xlsx-diff-tests--name nil "Global" "S!$B$1")))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--name "S" "Local" "S!$A$2")
               (xlsx-diff-tests--name nil "Global" "S!$B$2")))
         (report (xlsx-diff-tests--report old new)))
    (with-temp-buffer
      (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
      (should (equal (concat "Old: old.xlsx\nNew: new.xlsx\n\n"
                             "* Sheet: S\n"
                             "** Sheet Named Ranges\n"
                             "Local: S!$A$1 → S!$A$2\n"
                             "* Workbook Named Ranges\n"
                             "Global: S!$B$1 → S!$B$2\n")
                     (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest xlsx-diff-test-group-cell-parts-follow-value-in-row ()
  (let* ((old (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "B2" "1")
               (xlsx-diff-tests--comment "S" "B2" "'a' author='x'")))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--cell "S" "B2" "2")
               (xlsx-diff-tests--comment "S" "B2" "'b' author='x'")
               (xlsx-diff-tests--number-format "S" "B2" "'0%'")
               (xlsx-diff-tests--comment "S" "A2" "'new' author='x'")))
         (report (xlsx-diff-tests--report old new))
         (sheet (car (xlsx-diff-report-sheets report)))
         (group (car (xlsx-diff-sheet-groups sheet)))
         (kinds (mapcar (lambda (change)
                          (list (xlsx-diff-change-kind change)
                                (xlsx-diff-change-key change)))
                        (cdr group))))
    (should (= 1 (length (xlsx-diff-sheet-groups sheet))))
    (should (null (xlsx-diff-sheet-hidden sheet)))
    (should (equal '((comment "A2") (cell "B2") (number-format "B2") (comment "B2"))
                   kinds))))

(ert-deftest xlsx-diff-test-group-title-column-skips-leading-comment ()
  (let* ((old (xlsx-diff-tests--sheet "S"))
         (with-cell (xlsx-diff-tests--dump
                     (xlsx-diff-tests--sheet "S")
                     (xlsx-diff-tests--comment "S" "A2" "'c' author='x'")
                     (xlsx-diff-tests--cell "S" "A9" "'v'" "Name")))
         (comment-only (xlsx-diff-tests--dump
                        (xlsx-diff-tests--sheet "S")
                        (xlsx-diff-tests--comment "S" "A2" "'c' author='x'")))
         (group-with-cell (car (xlsx-diff-sheet-groups
                                (car (xlsx-diff-report-sheets
                                      (xlsx-diff-tests--report old with-cell 'column))))))
         (group-comment-only (car (xlsx-diff-sheet-groups
                                   (car (xlsx-diff-report-sheets
                                         (xlsx-diff-tests--report old comment-only 'column)))))))
    (should (eq 'comment (xlsx-diff-change-kind (cadr group-with-cell))))
    (should (equal "Column A [Name]"
                   (xlsx-diff--group-title 'column group-with-cell)))
    (should (equal "Column A"
                   (xlsx-diff--group-title 'column group-comment-only)))))

(ert-deftest xlsx-diff-test-view-renders-new-kind-labels ()
  (let* ((old (xlsx-diff-tests--sheet "S"))
         (new (xlsx-diff-tests--dump
               (xlsx-diff-tests--sheet "S")
               (xlsx-diff-tests--number-format "S" "C2" "'0%'")
               (xlsx-diff-tests--conditional-format "S" "A2:C2" "type=cellIs")
               (xlsx-diff-tests--table "S" "Tbl" "ref=A1:B2")))
         (report (xlsx-diff-tests--report old new)))
    (with-temp-buffer
      (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
      (should (equal (concat "Old: old.xlsx\nNew: new.xlsx\n\n"
                             "* Sheet: S\n"
                             "** Row 2\n"
                             "number format C2: ∅ → '0%'\n"
                             "** Hidden changes\n"
                             "table Tbl: ∅ → ref=A1:B2\n"
                             "conditional format A2:C2: ∅ → type=cellIs\n")
                     (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest xlsx-diff-test-view-no-changes ()
  (let ((report (xlsx-diff-tests--report "" "")))
    (with-temp-buffer
      (xlsx-diff--insert-report report "a" "b")
      (should (string-suffix-p "No changes.\n" (buffer-string))))))

;;;; Controller

(ert-deftest xlsx-diff-test-magit-endpoints ()
  (cl-letf (((symbol-function 'magit-rev-verify) #'identity)
            ((symbol-function 'magit-split-range)
             (lambda (range)
               (and (equal range "main...topic") (cons "base" "topic")))))
    (should (equal '(:index . nil) (xlsx-diff--magit-endpoints 'unstaged)))
    (should (equal '("HEAD" . :index) (xlsx-diff--magit-endpoints 'staged)))
    (should (equal '("abc^" . "abc")
                   (xlsx-diff--magit-endpoints '(commit . "abc"))))
    (should (equal '("stash@{0}^1" . "stash@{0}")
                   (xlsx-diff--magit-endpoints '(stash . "stash@{0}"))))
    (should (equal '("base" . "topic")
                   (xlsx-diff--magit-endpoints "main...topic")))
    (should (equal '("v1" . nil) (xlsx-diff--magit-endpoints "v1")))
    (should-not (xlsx-diff--magit-endpoints nil))
    (should-error (xlsx-diff--magit-endpoints 'unmerged) :type 'user-error)))

(ert-deftest xlsx-diff-test-magit-endpoints-root-commit ()
  (cl-letf (((symbol-function 'magit-rev-verify) #'ignore))
    (should-error (xlsx-diff--magit-endpoints '(commit . "root"))
                  :type 'user-error)))

(ert-deftest xlsx-diff-test-side-labels ()
  (let ((index-side (xlsx-diff-side-create :root "/r/" :rev :index
                                           :file "a/book.xlsx"))
        (rev-side (xlsx-diff-side-create :root "/r/" :rev "HEAD"
                                         :file "a/book.xlsx"))
        (tree-side (xlsx-diff-side-create :file "/r/a/book.xlsx")))
    (should (equal "index:a/book.xlsx" (xlsx-diff--side-label index-side)))
    (should (equal "book.xlsx@index" (xlsx-diff--side-short-label index-side)))
    (should (equal "book.xlsx@HEAD" (xlsx-diff--side-short-label rev-side)))
    (should (equal "/r/a/book.xlsx" (xlsx-diff--side-label tree-side)))))

(ert-deftest xlsx-diff-test-write-blob-reads-index ()
  (skip-unless (executable-find "git"))
  (let ((root (file-name-as-directory (make-temp-file "xlsx-diff-git" t))))
    (unwind-protect
        (let ((default-directory root)
              (dest (expand-file-name "out/book.xlsx" root)))
          (call-process "git" nil nil nil "init" "-q")
          (with-temp-file "book.xlsx" (insert "committed"))
          (call-process "git" nil nil nil "add" "book.xlsx")
          (call-process "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t"
                        "commit" "-qm" "init")
          (with-temp-file "book.xlsx" (insert "staged"))
          (call-process "git" nil nil nil "add" "book.xlsx")
          (with-temp-file "book.xlsx" (insert "worktree"))
          (xlsx-diff--write-blob root :index "book.xlsx" dest)
          (should (equal "staged" (with-temp-buffer
                                    (insert-file-contents dest)
                                    (buffer-string))))
          (xlsx-diff--write-blob root "HEAD" "book.xlsx" dest)
          (should (equal "committed" (with-temp-buffer
                                       (insert-file-contents dest)
                                       (buffer-string)))))
      (delete-directory root t))))

(ert-deftest xlsx-diff-test-toggle-grouping-does-not-run-the-tool-again ()
  (let* ((calls 0)
         (old-text (xlsx-diff-tests--dump
                    (xlsx-diff-tests--sheet "S")
                    (xlsx-diff-tests--cell "S" "N7" "'a'" "Index Set")))
         (new-text (xlsx-diff-tests--dump
                    (xlsx-diff-tests--sheet "S")
                    (xlsx-diff-tests--cell "S" "N7" "'b'" "Index Set")))
         (old-side (xlsx-diff-side-create :file "/w/old.xlsx"))
         (new-side (xlsx-diff-side-create :file "/w/new.xlsx"))
         (buffer-name (xlsx-diff--buffer-name old-side new-side))
         (buffer nil))
    (cl-letf (((symbol-function 'xlsx-diff--dump)
               (lambda (_path _temp-dir index)
                 (setq calls (1+ calls))
                 (if (= index 0) old-text new-text)))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (xlsx-diff--show old-side new-side 'row)
            (setq buffer (get-buffer buffer-name))
            (should (= 2 calls))
            (with-current-buffer buffer
              (should (string-search "** Row 7" (buffer-string)))
              (xlsx-diff-toggle-grouping)
              (should (eq 'column xlsx-diff--axis))
              (should (string-search "** Column N [Index Set]" (buffer-string)))
              (xlsx-diff-toggle-grouping)
              (should (string-search "** Row 7" (buffer-string))))
            (should (= 2 calls))
            (with-current-buffer buffer
              (xlsx-diff-refresh))
            (should (= 4 calls)))
        (when buffer
          (kill-buffer buffer))))))

;;;; Tool command

(ert-deftest xlsx-diff-test-tool-command-devshell ()
  (should (equal '("python3" "/s/t.py" "/w/a.xlsx")
                 (xlsx-diff-tool-command 'on "/s/t.py" "/w/a.xlsx"))))

(ert-deftest xlsx-diff-test-tool-command-uv ()
  (should (equal '("uv" "run" "/s/t.py" "/w/a.xlsx")
                 (xlsx-diff-tool-command nil "/s/t.py" "/w/a.xlsx")))
  (should (equal '("uv" "run" "/s/t.py" "/w/a.xlsx")
                 (xlsx-diff-tool-command 'none "/s/t.py" "/w/a.xlsx"))))

(ert-deftest xlsx-diff-test-tool-command-errors ()
  (should-error (xlsx-diff-tool-command 'denied "/s/t.py" "/w/a.xlsx")
                :type 'xlsx-diff-env-denied)
  (should-error (xlsx-diff-tool-command 'error "/s/t.py" "/w/a.xlsx")
                :type 'xlsx-diff-env-failed)
  (should-error (xlsx-diff-tool-command 'running "/s/t.py" "/w/a.xlsx")))

(ert-deftest xlsx-diff-test-script-is-xlsx-diff-py ()
  (should (equal "xlsx_diff.py" (file-name-nondirectory xlsx-diff--script)))
  (should (file-exists-p xlsx-diff--script)))

(ert-deftest xlsx-diff-test-root-has-flake ()
  (should xlsx-diff--root)
  (let ((flake (expand-file-name "flake.nix" xlsx-diff--root)))
    (should (file-exists-p flake))))

(ert-deftest xlsx-diff-test-no-devshell-without-nix ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &optional _remote)
               (unless (equal program "nix")
                 (concat "/bin/" program)))))
    (should-not (xlsx-diff--use-devshell-p))))

(ert-deftest xlsx-diff-test-controller-tool-command-errors ()
  (should-error (xlsx-diff--tool-command 'denied "/w/a.xlsx") :type 'user-error)
  (should-error (xlsx-diff--tool-command 'error "/w/a.xlsx") :type 'user-error)
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_program &optional _remote) nil)))
    (should-error (xlsx-diff--tool-command nil "/w/a.xlsx") :type 'user-error)))

(provide 'xlsx-diff-tests)

;;; xlsx-diff-tests.el ends here
