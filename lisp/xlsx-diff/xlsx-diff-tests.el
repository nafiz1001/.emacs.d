;;; xlsx-diff-tests.el --- Tests for the Model of xlsx-diff  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L lisp/xlsx-diff -l lisp/xlsx-diff/xlsx-diff-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; The tests build `xlsx-diff-change' records, or JSON Lines text that
;; looks like the output of the Python tool, as fixtures.  They need no
;; process or daemon.  The comparison itself is tested in
;; test_xlsx_diff.py.

;;; Code:

(require 'ert)
(require 'xlsx-diff)

;;;; Fixture helpers

(cl-defun xlsx-diff-tests--change (type kind sheet key
                                        &key old-key row column old new
                                        old-header new-header header-only)
  "Return an `xlsx-diff-change' of TYPE and KIND for the item KEY of SHEET.
The keywords set the other slots."
  (xlsx-diff-change-create :type type :kind kind :sheet sheet :key key
                           :old-key old-key :row row :column column
                           :old old :new new
                           :old-header old-header :new-header new-header
                           :header-only header-only))

(defun xlsx-diff-tests--cell (sheet key row column old new &rest more)
  "Return a changed cell KEY of SHEET at ROW and COLUMN from OLD to NEW.
MORE are keywords for `xlsx-diff-tests--change'."
  (apply #'xlsx-diff-tests--change 'changed 'cell sheet key
         :row row :column column :old old :new new more))

(defun xlsx-diff-tests--added-cell (sheet key row column new &optional header)
  "Return an added cell KEY of SHEET at ROW and COLUMN with the value NEW."
  (xlsx-diff-tests--change 'added 'cell sheet key
                           :row row :column column :new new
                           :new-header header))

(defun xlsx-diff-tests--part (kind sheet key row column new)
  "Return an added cell part of KIND, such as `comment', with the value NEW."
  (xlsx-diff-tests--change 'added kind sheet key
                           :row row :column column :new new))

(defun xlsx-diff-tests--hidden (type kind sheet key &optional old new)
  "Return a change of TYPE for the item KEY of KIND, without a cell position."
  (xlsx-diff-tests--change type kind sheet key :old old :new new))

(defun xlsx-diff-tests--row (type sheet row text)
  "Return a `row' change of TYPE for the row number ROW with TEXT."
  (xlsx-diff-tests--change type 'row sheet (number-to-string row)
                           :row row
                           :old (and (eq type 'removed) text)
                           :new (and (eq type 'added) text)))

(defun xlsx-diff-tests--line (&rest fields)
  "Return one JSON Lines text line for the plist FIELDS.
A nil value becomes a JSON null."
  (let ((object (cl-loop for (name value) on fields by #'cddr
                         append (list name (or value :null)))))
    (json-serialize object)))

(defun xlsx-diff-tests--dump (&rest lines)
  "Return the text of LINES."
  (string-join lines "\n"))

(defun xlsx-diff-tests--report (changes &optional axis)
  "Return the report of CHANGES, grouped on AXIS, `row' if nil."
  (xlsx-diff-build-report changes (or axis 'row)))

(defun xlsx-diff-tests--group-layout (sheet)
  "Return the groups of SHEET as (NUMBER KEY...) lists."
  (mapcar (lambda (group)
            (cons (car group)
                  (mapcar #'xlsx-diff-change-key (cdr group))))
          (xlsx-diff-sheet-groups sheet)))

(defun xlsx-diff-tests--rendered (report)
  "Return the text that the View draws for REPORT, without properties."
  (with-temp-buffer
    (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
    (buffer-substring-no-properties (point-min) (point-max))))

(defconst xlsx-diff-tests--preamble "Old: old.xlsx\nNew: new.xlsx\n\n"
  "The first lines of every drawn report.")

;;;; Column names

(ert-deftest xlsx-diff-test-column-name ()
  (should (equal "A" (xlsx-diff-column-name 1)))
  (should (equal "Z" (xlsx-diff-column-name 26)))
  (should (equal "AA" (xlsx-diff-column-name 27)))
  (should (equal "ZZ" (xlsx-diff-column-name 702)))
  (should (equal "AAA" (xlsx-diff-column-name 703))))

;;;; Parse

(ert-deftest xlsx-diff-test-parse-every-field ()
  (let* ((line (xlsx-diff-tests--line
                :type "changed" :kind "cell" :sheet "Library" :key "B7"
                :old_key "B5" :row 7 :column 2 :old "'a'" :new "'b'"
                :old_header "Old" :new_header "New" :header_only t))
         (changes (xlsx-diff-parse-changes line))
         (change (car changes)))
    (should (= 1 (length changes)))
    (should (eq 'changed (xlsx-diff-change-type change)))
    (should (eq 'cell (xlsx-diff-change-kind change)))
    (should (equal "Library" (xlsx-diff-change-sheet change)))
    (should (equal "B7" (xlsx-diff-change-key change)))
    (should (equal "B5" (xlsx-diff-change-old-key change)))
    (should (= 7 (xlsx-diff-change-row change)))
    (should (= 2 (xlsx-diff-change-column change)))
    (should (equal "'a'" (xlsx-diff-change-old change)))
    (should (equal "'b'" (xlsx-diff-change-new change)))
    (should (equal "Old" (xlsx-diff-change-old-header change)))
    (should (equal "New" (xlsx-diff-change-new-header change)))
    (should (eq t (xlsx-diff-change-header-only change)))))

(ert-deftest xlsx-diff-test-parse-null-and-false-fields ()
  (let* ((text "{\"type\":\"removed\",\"kind\":\"merge\",\"sheet\":null,\"key\":\"A1:B1\",\"old_key\":null,\"row\":null,\"column\":null,\"old\":null,\"new\":null,\"header_only\":false}")
         (change (car (xlsx-diff-parse-changes text))))
    (should (eq 'removed (xlsx-diff-change-type change)))
    (should (eq 'merge (xlsx-diff-change-kind change)))
    (should (null (xlsx-diff-change-sheet change)))
    (should (null (xlsx-diff-change-old-key change)))
    (should (null (xlsx-diff-change-row change)))
    (should (null (xlsx-diff-change-header-only change)))))

(ert-deftest xlsx-diff-test-parse-keeps-order-and-title-punctuation ()
  (let* ((text (xlsx-diff-tests--dump
                (xlsx-diff-tests--line :type "added" :kind "row" :sheet "My Sheet!"
                                       :key "3" :row 3 :new "A='x: y'")
                (xlsx-diff-tests--line :type "changed" :kind "name" :sheet "A name B"
                                       :key "N" :old "A!$A$1" :new "A!$A$2")))
         (changes (xlsx-diff-parse-changes text)))
    (should (equal '("My Sheet!" "A name B")
                   (mapcar #'xlsx-diff-change-sheet changes)))
    (should (equal "A='x: y'" (xlsx-diff-change-new (car changes))))))

(ert-deftest xlsx-diff-test-parse-crlf-and-blank-lines ()
  (let* ((one (xlsx-diff-tests--line :type "added" :kind "merge" :sheet "S" :key "A1:B1"))
         (two (xlsx-diff-tests--line :type "removed" :kind "merge" :sheet "S" :key "C1:D1"))
         (text (concat one "\r\n\r\n" two "\r\n")))
    (should (equal '("A1:B1" "C1:D1")
                   (mapcar #'xlsx-diff-change-key
                           (xlsx-diff-parse-changes text))))))

(ert-deftest xlsx-diff-test-parse-drops-malformed-lines ()
  (let* ((good (xlsx-diff-tests--line :type "added" :kind "cell" :sheet "S"
                                      :key "A2" :row 2 :column 1 :new "2"))
         (text (xlsx-diff-tests--dump
                "random text"
                "{\"type\": \"added\", \"kind\": \"cell\", \"key\": "
                "[1, 2]"
                ;; Wrong type of a field.
                (xlsx-diff-tests--line :type "added" :kind 5 :key "A1")
                (xlsx-diff-tests--line :type "moved" :kind "merge" :key "A1")
                (xlsx-diff-tests--line :kind "merge" :key "A1")
                (xlsx-diff-tests--line :type "added" :kind "merge")
                ;; A cell kind needs a row and a column.
                (xlsx-diff-tests--line :type "added" :kind "cell" :key "A1")
                (xlsx-diff-tests--line :type "added" :kind "cell" :key "A1"
                                       :row "1" :column 1)
                good)))
    (should (equal '("A2")
                   (mapcar #'xlsx-diff-change-key
                           (xlsx-diff-parse-changes text))))))

(ert-deftest xlsx-diff-test-parse-empty-text ()
  (should (null (xlsx-diff-parse-changes ""))))

(ert-deftest xlsx-diff-test-unlisted-kind-gets-defaults ()
  (let* ((line (xlsx-diff-tests--line :type "added" :kind "hyperlink-extra"
                                      :sheet "S" :key "A1" :new "note"))
         (change (car (xlsx-diff-parse-changes line))))
    (should (eq 'hyperlink-extra (xlsx-diff-change-kind change)))
    (should (= 6 (xlsx-diff-change-rank change)))
    (should (equal "hyperlink-extra A1" (xlsx-diff--change-label change 'row)))))

(ert-deftest xlsx-diff-test-change-ranks ()
  (let ((kinds '(row sheet-state merge validation table conditional-format name cell)))
    (should (equal '(0 1 2 3 4 5 6 6)
                   (mapcar (lambda (kind)
                             (xlsx-diff-change-rank
                              (xlsx-diff-tests--hidden 'added kind "S" "k")))
                           kinds)))))

(ert-deftest xlsx-diff-test-read-changes-uses-compare-function ()
  (let* ((calls nil)
         (line (xlsx-diff-tests--line :type "added" :kind "merge" :sheet "S"
                                      :key "A1:B1"))
         (compare-function (lambda (old new)
                             (setq calls (cons (list old new) calls))
                             line))
         (changes (xlsx-diff-read-changes compare-function 'old 'new)))
    (should (equal '((old new)) calls))
    (should (equal '("A1:B1") (mapcar #'xlsx-diff-change-key changes)))))

;;;; Group

(defconst xlsx-diff-tests--scattered-cells
  (list (xlsx-diff-tests--added-cell "S" "B2" 2 2 "1")
        (xlsx-diff-tests--added-cell "S" "A10" 10 1 "1")
        (xlsx-diff-tests--added-cell "S" "AA2" 2 27 "1")
        (xlsx-diff-tests--added-cell "S" "A2" 2 1 "1")
        (xlsx-diff-tests--added-cell "S" "C1" 1 3 "1"))
  "Cell changes in no row or column order.")

(ert-deftest xlsx-diff-test-group-sorts-by-row-then-column ()
  (let* ((report (xlsx-diff-tests--report xlsx-diff-tests--scattered-cells))
         (sheet (car (xlsx-diff-report-sheets report)))
         (layout (xlsx-diff-tests--group-layout sheet)))
    (should (eq 'row (xlsx-diff-sheet-axis sheet)))
    (should (equal '((1 "C1") (2 "A2" "B2" "AA2") (10 "A10")) layout))))

(ert-deftest xlsx-diff-test-group-by-column-sorts-by-column-then-row ()
  (let* ((report (xlsx-diff-tests--report xlsx-diff-tests--scattered-cells
                                          'column))
         (sheet (car (xlsx-diff-report-sheets report)))
         (layout (xlsx-diff-tests--group-layout sheet)))
    (should (eq 'column (xlsx-diff-sheet-axis sheet)))
    (should (equal '((1 "A2" "A10") (2 "B2") (3 "C1") (27 "AA2")) layout))))

(ert-deftest xlsx-diff-test-build-report-rejects-unknown-axis ()
  (should-error (xlsx-diff-build-report xlsx-diff-tests--scattered-cells
                                        'diagonal)))

(ert-deftest xlsx-diff-test-group-hidden-after-cells-in-kind-order ()
  (let* ((changes (list
                   (xlsx-diff-tests--hidden 'changed 'name "S" "Z" "1" "2")
                   (xlsx-diff-tests--hidden 'changed 'name "S" "A" "1" "2")
                   (xlsx-diff-tests--hidden 'changed 'validation "S" "B1" "x" "y")
                   (xlsx-diff-tests--hidden 'changed 'validation "S" "A1" "x" "y")
                   (xlsx-diff-tests--hidden 'removed 'merge "S" "D1:E1")
                   (xlsx-diff-tests--hidden 'added 'merge "S" "A1:B1")
                   (xlsx-diff-tests--hidden 'changed 'sheet-state "S" "state"
                                            "visible" "hidden")
                   (xlsx-diff-tests--added-cell "S" "A1" 1 1 "1")))
         (report (xlsx-diff-tests--report changes))
         (sheet (car (xlsx-diff-report-sheets report)))
         (order (mapcar (lambda (change)
                          (list (xlsx-diff-change-kind change)
                                (xlsx-diff-change-key change)))
                        (xlsx-diff-sheet-hidden sheet)))
         (name-keys (mapcar #'xlsx-diff-change-key
                            (xlsx-diff-sheet-names sheet))))
    (should (= 1 (length (xlsx-diff-sheet-groups sheet))))
    (should (equal '((sheet-state "state")
                     (merge "A1:B1")
                     (merge "D1:E1")
                     (validation "A1")
                     (validation "B1"))
                   order))
    (should (equal '("A" "Z") name-keys))))

(ert-deftest xlsx-diff-test-row-changes-sort-first-and-by-number ()
  (let* ((changes (list
                   (xlsx-diff-tests--hidden 'added 'merge "S" "A1:B1")
                   (xlsx-diff-tests--row 'added "S" 10 "A='x'")
                   (xlsx-diff-tests--row 'removed "S" 3 "A='y'")))
         (report (xlsx-diff-tests--report changes))
         (sheet (car (xlsx-diff-report-sheets report)))
         (hidden (xlsx-diff-sheet-hidden sheet)))
    (should (null (xlsx-diff-sheet-groups sheet)))
    (should (equal '((row "3") (row "10") (merge "A1:B1"))
                   (mapcar (lambda (change)
                             (list (xlsx-diff-change-kind change)
                                   (xlsx-diff-change-key change)))
                           hidden)))))

(ert-deftest xlsx-diff-test-sheet-order-from-changes-and-workbook-names-last ()
  (let* ((changes (list
                   (xlsx-diff-tests--added-cell "Zed" "A1" 1 1 "1")
                   (xlsx-diff-tests--cell "Kept" "A1" 1 1 "1" "2")
                   (xlsx-diff-tests--hidden 'removed 'sheet-state "Gone" "state"
                                            "visible")
                   (xlsx-diff-tests--hidden 'changed 'name nil "G" "1" "2")))
         (report (xlsx-diff-tests--report changes))
         (names (mapcar #'xlsx-diff-sheet-name
                        (xlsx-diff-report-sheets report)))
         (workbook (mapcar #'xlsx-diff-change-key
                           (xlsx-diff-report-names report))))
    (should (equal '("Zed" "Kept" "Gone") names))
    (should (equal '("G") workbook))))

(ert-deftest xlsx-diff-test-group-drops-sheets-without-changes ()
  (let* ((changes (list (xlsx-diff-tests--cell "B" "A1" 1 1 "1" "2")))
         (report (xlsx-diff-tests--report changes)))
    (should (equal '("B") (mapcar #'xlsx-diff-sheet-name
                                  (xlsx-diff-report-sheets report))))))

(ert-deftest xlsx-diff-test-report-empty-p ()
  (should (xlsx-diff-report-empty-p (xlsx-diff-tests--report nil)))
  (let ((changes (list (xlsx-diff-tests--hidden 'added 'sheet-state "S" "state"
                                                nil "visible"))))
    (should-not (xlsx-diff-report-empty-p (xlsx-diff-tests--report changes)))))

(ert-deftest xlsx-diff-test-header-only-change-depends-on-axis ()
  (let ((changes (list (xlsx-diff-tests--cell "S" "N7" 7 14 "'a'" "'a'"
                                              :old-header "Old Name"
                                              :new-header "New Name"
                                              :header-only t))))
    (should (xlsx-diff-report-empty-p (xlsx-diff-tests--report changes 'row)))
    (let* ((report (xlsx-diff-tests--report changes 'column))
           (sheet (car (xlsx-diff-report-sheets report))))
      (should (equal '((14 "N7")) (xlsx-diff-tests--group-layout sheet))))))

(ert-deftest xlsx-diff-test-group-cell-parts-follow-value-in-row ()
  (let* ((changes (list
                   (xlsx-diff-tests--part 'comment "S" "B2" 2 2 "'b'")
                   (xlsx-diff-tests--cell "S" "B2" 2 2 "1" "2")
                   (xlsx-diff-tests--part 'number-format "S" "B2" 2 2 "'0%'")
                   (xlsx-diff-tests--part 'comment "S" "A2" 2 1 "'new'")))
         (report (xlsx-diff-tests--report changes))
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
  (let* ((with-cell (list (xlsx-diff-tests--part 'comment "S" "A2" 2 1 "'c'")
                          (xlsx-diff-tests--added-cell "S" "A9" 9 1 "'v'" "Name")))
         (comment-only (list (xlsx-diff-tests--part 'comment "S" "A2" 2 1 "'c'")))
         (group-with-cell
          (car (xlsx-diff-sheet-groups
                (car (xlsx-diff-report-sheets
                      (xlsx-diff-tests--report with-cell 'column))))))
         (group-comment-only
          (car (xlsx-diff-sheet-groups
                (car (xlsx-diff-report-sheets
                      (xlsx-diff-tests--report comment-only 'column)))))))
    (should (eq 'comment (xlsx-diff-change-kind (cadr group-with-cell))))
    (should (equal "Column A [Name]"
                   (xlsx-diff--group-title 'column group-with-cell)))
    (should (equal "Column A"
                   (xlsx-diff--group-title 'column group-comment-only)))))

;;;; View

(ert-deftest xlsx-diff-test-view-renders-headings-and-lines ()
  (let* ((changes (list (xlsx-diff-tests--cell "Library" "N7" 7 14 "'old'" "'new'"
                                               :old-header "Index Set"
                                               :new-header "Index Set")
                        (xlsx-diff-tests--hidden 'removed 'merge "Library" "A1:B1")))
         (report (xlsx-diff-tests--report changes)))
    (should (equal (concat xlsx-diff-tests--preamble
                           "* Sheet: Library\n"
                           "** Row 7\n"
                           "N7: 'old' → 'new'\n"
                           "** Hidden changes\n"
                           "merged A1:B1: removed\n")
                   (xlsx-diff-tests--rendered report)))))

(ert-deftest xlsx-diff-test-view-renders-column-headings ()
  (let* ((changes (list (xlsx-diff-tests--added-cell "S" "N7" 7 14 "'a'" "Index Set")
                        (xlsx-diff-tests--added-cell "S" "AA2" 2 27 "'b'")))
         (report (xlsx-diff-tests--report changes 'column)))
    (should (equal (concat xlsx-diff-tests--preamble
                           "* Sheet: S\n"
                           "** Column N [Index Set]\n"
                           "N7 [Index Set]: ∅ → 'a'\n"
                           "** Column AA\n"
                           "AA2: ∅ → 'b'\n")
                   (xlsx-diff-tests--rendered report)))))

(ert-deftest xlsx-diff-test-view-renders-header-rename-on-column-axis ()
  (let* ((changes (list (xlsx-diff-tests--cell "S" "N7" 7 14 "'a'" "'a'"
                                               :old-header "Old Name"
                                               :new-header "New Name"
                                               :header-only t)))
         (report (xlsx-diff-tests--report changes 'column)))
    (should (string-search "N7 [Old Name → New Name]: 'a' → 'a'\n"
                           (xlsx-diff-tests--rendered report)))))

(ert-deftest xlsx-diff-test-view-shows-old-key-of-a-moved-cell ()
  (let* ((changes (list (xlsx-diff-tests--cell "S" "B7" 7 2 "'a'" "'b'"
                                               :old-key "B5"
                                               :old-header "Name"
                                               :new-header "Name")))
         (row-report (xlsx-diff-tests--report changes 'row))
         (column-report (xlsx-diff-tests--report changes 'column)))
    (should (string-search "B7 (was B5): 'a' → 'b'\n"
                           (xlsx-diff-tests--rendered row-report)))
    (should (string-search "B7 [Name] (was B5): 'a' → 'b'\n"
                           (xlsx-diff-tests--rendered column-report)))))

(ert-deftest xlsx-diff-test-view-renders-row-changes ()
  (let* ((changes (list (xlsx-diff-tests--row 'added "S" 3 "A='x' B=2")
                        (xlsx-diff-tests--row 'removed "S" 9 "A='y'")))
         (report (xlsx-diff-tests--report changes)))
    (should (equal (concat xlsx-diff-tests--preamble
                           "* Sheet: S\n"
                           "** Hidden changes\n"
                           "row 3: ∅ → A='x' B=2\n"
                           "row 9: A='y' → ∅\n")
                   (xlsx-diff-tests--rendered report)))))

(ert-deftest xlsx-diff-test-view-renders-named-ranges-without-label ()
  (let* ((changes (list (xlsx-diff-tests--hidden 'changed 'name "S" "Local"
                                                 "S!$A$1" "S!$A$2")
                        (xlsx-diff-tests--hidden 'changed 'name nil "Global"
                                                 "S!$B$1" "S!$B$2")))
         (report (xlsx-diff-tests--report changes)))
    (should (equal (concat xlsx-diff-tests--preamble
                           "* Sheet: S\n"
                           "** Sheet Named Ranges\n"
                           "Local: S!$A$1 → S!$A$2\n"
                           "* Workbook Named Ranges\n"
                           "Global: S!$B$1 → S!$B$2\n")
                   (xlsx-diff-tests--rendered report)))))

(ert-deftest xlsx-diff-test-view-renders-new-kind-labels ()
  (let* ((changes (list (xlsx-diff-tests--part 'number-format "S" "C2" 2 3 "'0%'")
                        (xlsx-diff-tests--hidden 'added 'conditional-format "S"
                                                 "A2:C2" nil "type=cellIs")
                        (xlsx-diff-tests--hidden 'added 'table "S" "Tbl" nil
                                                 "ref=A1:B2")))
         (report (xlsx-diff-tests--report changes)))
    (should (equal (concat xlsx-diff-tests--preamble
                           "* Sheet: S\n"
                           "** Row 2\n"
                           "number format C2: ∅ → '0%'\n"
                           "** Hidden changes\n"
                           "table Tbl: ∅ → ref=A1:B2\n"
                           "conditional format A2:C2: ∅ → type=cellIs\n")
                   (xlsx-diff-tests--rendered report)))))

(ert-deftest xlsx-diff-test-view-no-changes ()
  (let ((report (xlsx-diff-tests--report nil)))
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
         (output (xlsx-diff-tests--line
                  :type "changed" :kind "cell" :sheet "S" :key "N7"
                  :row 7 :column 14 :old "'a'" :new "'b'"
                  :old_header "Index Set" :new_header "Index Set"))
         (old-side (xlsx-diff-side-create :file "/w/old.xlsx"))
         (new-side (xlsx-diff-side-create :file "/w/new.xlsx"))
         (buffer-name (xlsx-diff--buffer-name old-side new-side))
         (buffer nil))
    (cl-letf (((symbol-function 'xlsx-diff--run-tool)
               (lambda (old-path new-path _temp-dir)
                 (should (equal "/w/old.xlsx" old-path))
                 (should (equal "/w/new.xlsx" new-path))
                 (setq calls (1+ calls))
                 output))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (xlsx-diff--show old-side new-side 'row)
            (setq buffer (get-buffer buffer-name))
            (should (= 1 calls))
            (with-current-buffer buffer
              (should (string-search "** Row 7" (buffer-string)))
              (xlsx-diff-toggle-grouping)
              (should (eq 'column xlsx-diff--axis))
              (should (string-search "** Column N [Index Set]" (buffer-string)))
              (xlsx-diff-toggle-grouping)
              (should (string-search "** Row 7" (buffer-string))))
            (should (= 1 calls))
            (with-current-buffer buffer
              (xlsx-diff-refresh))
            (should (= 2 calls)))
        (when buffer
          (kill-buffer buffer))))))

(ert-deftest xlsx-diff-test-toggle-grouping-works-without-changes ()
  (let* ((old-side (xlsx-diff-side-create :file "/w/old.xlsx"))
         (new-side (xlsx-diff-side-create :file "/w/new.xlsx"))
         (buffer-name (xlsx-diff--buffer-name old-side new-side))
         (buffer nil))
    (cl-letf (((symbol-function 'xlsx-diff--run-tool)
               (lambda (_old-path _new-path _temp-dir) ""))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (xlsx-diff--show old-side new-side 'row)
            (setq buffer (get-buffer buffer-name))
            (with-current-buffer buffer
              (xlsx-diff-toggle-grouping)
              (should (eq 'column xlsx-diff--axis))
              (should (string-suffix-p "No changes.\n" (buffer-string)))))
        (when buffer
          (kill-buffer buffer))))))

;;;; Tool command

(ert-deftest xlsx-diff-test-tool-command-devshell ()
  (should (equal '("python3" "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")
                 (xlsx-diff-tool-command 'on "/s/t.py" "/w/a.xlsx" "/w/b.xlsx"))))

(ert-deftest xlsx-diff-test-tool-command-uv ()
  (should (equal '("uv" "run" "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")
                 (xlsx-diff-tool-command nil "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")))
  (should (equal '("uv" "run" "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")
                 (xlsx-diff-tool-command 'none "/s/t.py" "/w/a.xlsx" "/w/b.xlsx"))))

(ert-deftest xlsx-diff-test-tool-command-errors ()
  (should-error (xlsx-diff-tool-command 'denied "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")
                :type 'xlsx-diff-env-denied)
  (should-error (xlsx-diff-tool-command 'error "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")
                :type 'xlsx-diff-env-failed)
  (should-error (xlsx-diff-tool-command 'running "/s/t.py" "/w/a.xlsx" "/w/b.xlsx")))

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
  (should-error (xlsx-diff--tool-command 'denied "/w/a.xlsx" "/w/b.xlsx")
                :type 'user-error)
  (should-error (xlsx-diff--tool-command 'error "/w/a.xlsx" "/w/b.xlsx")
                :type 'user-error)
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_program &optional _remote) nil)))
    (should-error (xlsx-diff--tool-command nil "/w/a.xlsx" "/w/b.xlsx")
                  :type 'user-error)))

;;;; LibreOffice Calc

(ert-deftest xlsx-diff-test-calc-command ()
  (should (equal '("/p/python3" "/s/c.py" "--soffice" "/o/soffice"
                   "/w/a.xlsx" "/w/b.xlsx")
                 (xlsx-diff-calc-command "/p/python3" "/s/c.py" "/o/soffice"
                                         "/w/a.xlsx" "/w/b.xlsx"))))

(ert-deftest xlsx-diff-test-calc-pythonpath ()
  (should (equal "/lo/program" (xlsx-diff-calc-pythonpath "/lo/program" nil ":")))
  (should (equal "/lo/program" (xlsx-diff-calc-pythonpath "/lo/program" "" ":")))
  (should (equal "/lo/program:/a:/b"
                 (xlsx-diff-calc-pythonpath "/lo/program" "/a:/b" ":")))
  (should (equal "C:/lo/program;C:/a"
                 (xlsx-diff-calc-pythonpath "C:/lo/program" "C:/a" ";"))))

(ert-deftest xlsx-diff-test-calc-ure-bootstrap ()
  (should (equal "vnd.sun.star.pathname:/lo/program/fundamentalrc"
                 (xlsx-diff-calc-ure-bootstrap "/lo/program/fundamentalrc"
                                               nil)))
  (should (equal "vnd.sun.star.pathname:/lo/program/fundamentalrc"
                 (xlsx-diff-calc-ure-bootstrap "/lo/program/fundamentalrc"
                                               "")))
  (should (equal "file:///mine/fundamentalrc"
                 (xlsx-diff-calc-ure-bootstrap "/lo/program/fundamentalrc"
                                               "file:///mine/fundamentalrc"))))

(ert-deftest xlsx-diff-test-fundamentalrc-follows-link ()
  (let* ((root (make-temp-file "xlsx-diff-lo" t))
         (real-dir (expand-file-name "real/program" root))
         (wrapped-dir (expand-file-name "wrapped/program" root))
         (real-rc (expand-file-name "fundamentalrc" real-dir))
         (wrapped-rc (expand-file-name "fundamentalrc" wrapped-dir)))
    (unwind-protect
        (progn
          (make-directory real-dir t)
          (make-directory wrapped-dir t)
          (write-region "" nil real-rc)
          (make-symbolic-link real-rc wrapped-rc)
          (should (equal (file-truename real-rc)
                         (xlsx-diff--fundamentalrc wrapped-dir))))
      (delete-directory root t))))

(ert-deftest xlsx-diff-test-soffice-program-dir-follows-link ()
  (let* ((root (make-temp-file "xlsx-diff-lo" t))
         (program-dir (file-name-as-directory
                       (expand-file-name "program" root)))
         (soffice (expand-file-name "soffice" program-dir))
         (link (expand-file-name "soffice-link" root)))
    (unwind-protect
        (progn
          (make-directory program-dir)
          (xlsx-diff-tests--make-executable soffice)
          (make-symbolic-link soffice link)
          (should (equal (file-truename program-dir)
                         (xlsx-diff--soffice-program-dir link))))
      (delete-directory root t))))

(ert-deftest xlsx-diff-test-calc-script-exists ()
  (should (equal "xlsx_calc_compare.py"
                 (file-name-nondirectory xlsx-diff--calc-script)))
  (should (file-exists-p xlsx-diff--calc-script)))

(defun xlsx-diff-tests--make-executable (file)
  "Create FILE as an empty executable file."
  (write-region "" nil file nil 'silent)
  (set-file-modes file #o755))

(ert-deftest xlsx-diff-test-calc-python-next-to-soffice ()
  (let* ((program-dir (make-temp-file "xlsx-diff-lo" t))
         (soffice (expand-file-name "soffice" program-dir))
         (python (expand-file-name "python" program-dir))
         (xlsx-diff-uno-python nil))
    (unwind-protect
        (progn
          (xlsx-diff-tests--make-executable soffice)
          (xlsx-diff-tests--make-executable python)
          (should (equal python (xlsx-diff--calc-python soffice))))
      (delete-directory program-dir t))))

(ert-deftest xlsx-diff-test-calc-python-falls-back-to-python3 ()
  (let* ((program-dir (make-temp-file "xlsx-diff-lo" t))
         (soffice (expand-file-name "soffice" program-dir))
         (xlsx-diff-uno-python nil))
    (unwind-protect
        (progn
          (xlsx-diff-tests--make-executable soffice)
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (program &optional _remote)
                       (concat "/bin/" program))))
            (should (equal "/bin/python3" (xlsx-diff--calc-python soffice))))
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (_program &optional _remote) nil)))
            (should-error (xlsx-diff--calc-python soffice) :type 'user-error)))
      (delete-directory program-dir t))))

(ert-deftest xlsx-diff-test-pyuno-linked-python ()
  (let* ((root (make-temp-file "xlsx-diff-lo" t))
         (program-dir (expand-file-name "program" root))
         (other-dir (expand-file-name "other-python3-3.1" root))
         (python-dir (expand-file-name "fake-python3-3.14" root))
         (bin-dir (expand-file-name "bin" python-dir))
         (python (expand-file-name "python3" bin-dir))
         (library (expand-file-name "libpyuno.so" program-dir))
         (run-path (concat "\0" root "/lib:" other-dir "/lib:"
                           python-dir "/lib\0")))
    (unwind-protect
        (progn
          (make-directory program-dir)
          (should-not (xlsx-diff--pyuno-linked-python program-dir))
          (write-region run-path nil library nil 'silent)
          (should-not (xlsx-diff--pyuno-linked-python program-dir))
          (make-directory bin-dir t)
          (xlsx-diff-tests--make-executable python)
          (should (equal python (xlsx-diff--pyuno-linked-python program-dir))))
      (delete-directory root t))))

(ert-deftest xlsx-diff-test-calc-python-uses-pyuno-linked-python ()
  (let ((xlsx-diff-uno-python nil))
    (cl-letf (((symbol-function 'xlsx-diff--pyuno-linked-python)
               (lambda (_program-dir) "/nix/python3/bin/python3"))
              ((symbol-function 'executable-find)
               (lambda (program &optional _remote)
                 (concat "/bin/" program))))
      (should (equal "/nix/python3/bin/python3"
                     (xlsx-diff--calc-python "/no/such/soffice"))))))

(ert-deftest xlsx-diff-test-calc-python-option-wins ()
  (let ((xlsx-diff-uno-python "/opt/lo/python"))
    (should (equal "/opt/lo/python" (xlsx-diff--calc-python "/no/such/soffice")))))

(ert-deftest xlsx-diff-test-soffice-missing ()
  (let ((xlsx-diff-soffice-program nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_program &optional _remote) nil)))
      (should-error (xlsx-diff--soffice) :type 'user-error))))

(ert-deftest xlsx-diff-test-open-in-calc-needs-a-comparison ()
  (with-temp-buffer
    (should-error (xlsx-diff-open-in-calc) :type 'user-error)))

(provide 'xlsx-diff-tests)

;;; xlsx-diff-tests.el ends here
