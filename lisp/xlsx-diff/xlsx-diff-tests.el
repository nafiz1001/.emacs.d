;;; xlsx-diff-tests.el --- Tests for the Model of xlsx-diff  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L lisp/xlsx-diff -l lisp/xlsx-diff/xlsx-diff-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; The tests use dump text as fixtures.  They need no buffer, process or
;; daemon.

;;; Code:

(require 'ert)
(require 'xlsx-diff)

(defconst xlsx-diff-tests--dump-all-forms
  (string-join
   '("=== Sheet: Library [state=visible] ==="
     "Library!A1: 'Name'"
     "Library!N7 [Index Set]: 'old'"
     "Library merged: A1:C1"
     "Library validation A2:A9: type=list formula1=\"a,b\""
     "Library name LocalRange: Library!$B$1"
     "=== Sheet: Hidden Tab [state=hidden] ==="
     "name GlobalRange: Library!$A$1:$A$5 [hidden] comment='x'")
   "\n")
  "A dump with every line form.")

(defun xlsx-diff-tests--items (text)
  "Return the items of the dump TEXT as lists (KIND SHEET KEY HEADER VALUE)."
  (let ((items (xlsx-diff-parse-dump text)))
    (mapcar (lambda (item)
              (list (xlsx-diff-item-kind item)
                    (xlsx-diff-item-sheet item)
                    (xlsx-diff-item-key item)
                    (xlsx-diff-item-header item)
                    (xlsx-diff-item-value item)))
            items)))

(defun xlsx-diff-tests--summary (change)
  "Return CHANGE as a list (TYPE KIND SHEET KEY OLD NEW)."
  (list (xlsx-diff-change-type change)
        (xlsx-diff-change-kind change)
        (xlsx-diff-change-sheet change)
        (xlsx-diff-change-key change)
        (xlsx-diff-change-old change)
        (xlsx-diff-change-new change)))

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

(ert-deftest xlsx-diff-test-parse-every-line-form ()
  (should (equal
           '((sheet-state "Library" "state" nil "visible")
             (cell "Library" "A1" nil "'Name'")
             (cell "Library" "N7" "Index Set" "'old'")
             (merge "Library" "A1:C1" nil nil)
             (validation "Library" "A2:A9" nil "type=list formula1=\"a,b\"")
             (name "Library" "LocalRange" nil "Library!$B$1")
             (sheet-state "Hidden Tab" "state" nil "hidden")
             (name nil "GlobalRange" nil
                   "Library!$A$1:$A$5 [hidden] comment='x'"))
           (xlsx-diff-tests--items xlsx-diff-tests--dump-all-forms))))

(ert-deftest xlsx-diff-test-parse-sheet-title-with-punctuation ()
  (should (equal
           '((sheet-state "My Sheet!" "state" nil "visible")
             (cell "My Sheet!" "B2" nil "1")
             (merge "My Sheet!" "A1:B1" nil nil))
           (xlsx-diff-tests--items
            (concat "=== Sheet: My Sheet! [state=visible] ===\n"
                    "My Sheet!!B2: 1\n"
                    "My Sheet! merged: A1:B1")))))

(ert-deftest xlsx-diff-test-parse-value-with-colons ()
  (should (equal '((sheet-state "S" "state" nil "visible")
                   (cell "S" "A1" nil "'a: b [c]: d'"))
                 (xlsx-diff-tests--items
                  "=== Sheet: S [state=visible] ===\nS!A1: 'a: b [c]: d'"))))

(ert-deftest xlsx-diff-test-parse-crlf-and-blank-lines ()
  (should (equal '((sheet-state "S" "state" nil "visible")
                   (cell "S" "A1" nil "1"))
                 (xlsx-diff-tests--items
                  "=== Sheet: S [state=visible] ===\r\n\r\nS!A1: 1\r\n"))))

(ert-deftest xlsx-diff-test-parse-drops-unknown-lines ()
  (should (equal '((sheet-state "S" "state" nil "visible"))
                 (xlsx-diff-tests--items
                  "=== Sheet: S [state=visible] ===\nrandom text\nS!7N: 1"))))

(ert-deftest xlsx-diff-test-parse-empty-text ()
  (should (null (xlsx-diff-parse-dump ""))))

;;;; Compare

(ert-deftest xlsx-diff-test-compare-pairs-added-removed-changed ()
  (let* ((old (xlsx-diff-parse-dump
               (string-join '("=== Sheet: S [state=visible] ==="
                              "S!A1: 'same'"
                              "S!A2: 'old'"
                              "S!A3: 'gone'")
                            "\n")))
         (new (xlsx-diff-parse-dump
               (string-join '("=== Sheet: S [state=visible] ==="
                              "S!A1: 'same'"
                              "S!A2: 'new'"
                              "S!A4: 'fresh'")
                            "\n")))
         (changes (mapcar #'xlsx-diff-tests--summary
                          (xlsx-diff-compare old new))))
    (should (equal '((changed cell "S" "A2" "'old'" "'new'")
                     (removed cell "S" "A3" "'gone'" nil)
                     (added cell "S" "A4" nil "'fresh'"))
                   changes))))

(ert-deftest xlsx-diff-test-compare-identical-is-empty ()
  (let ((items (xlsx-diff-parse-dump xlsx-diff-tests--dump-all-forms)))
    (should (null (xlsx-diff-compare items items)))))

(ert-deftest xlsx-diff-test-compare-hidden-kinds ()
  (let* ((old (xlsx-diff-parse-dump
               (string-join '("=== Sheet: S [state=visible] ==="
                              "S merged: A1:B1"
                              "S validation A1: type=list formula1=x"
                              "S name N: S!$A$1"
                              "name G: S!$A$1")
                            "\n")))
         (new (xlsx-diff-parse-dump
               (string-join '("=== Sheet: S [state=hidden] ==="
                              "S merged: A1:C1"
                              "S validation A1: type=list formula1=y"
                              "S name N: S!$A$2"
                              "name G: S!$A$2")
                            "\n")))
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
               (string-join '("=== Sheet: A [state=visible] ==="
                              "A!A1: 1"
                              "=== Sheet: B [state=visible] ==="
                              "B!A1: 1")
                            "\n")))
         (new (xlsx-diff-parse-dump
               (string-join '("=== Sheet: A [state=visible] ==="
                              "A!A1: 1"
                              "=== Sheet: B [state=visible] ==="
                              "B!A1: 2")
                            "\n")))
         (changes (mapcar #'xlsx-diff-tests--summary
                          (xlsx-diff-compare old new))))
    (should (equal '((changed cell "B" "A1" "1" "2")) changes))))

(ert-deftest xlsx-diff-test-compare-keeps-header-label ()
  (let* ((old (xlsx-diff-parse-dump
               "=== Sheet: S [state=visible] ===\nS!N7 [Index Set]: 'a'"))
         (new (xlsx-diff-parse-dump
               "=== Sheet: S [state=visible] ===\nS!N7 [Index Set]: 'b'"))
         (changes (xlsx-diff-compare old new)))
    (should (equal "Index Set" (xlsx-diff-change-header (car changes))))))

(ert-deftest xlsx-diff-test-compare-ignores-header-only-change ()
  (let ((old (xlsx-diff-parse-dump
              "=== Sheet: S [state=visible] ===\nS!N7 [Old Name]: 'a'"))
        (new (xlsx-diff-parse-dump
              "=== Sheet: S [state=visible] ===\nS!N7 [New Name]: 'a'")))
    (should (null (xlsx-diff-compare old new)))))

;;;; Group

(defconst xlsx-diff-tests--scattered-cells
  (string-join '("=== Sheet: S [state=visible] ==="
                 "S!B2: 1"
                 "S!A10: 1"
                 "S!AA2: 1"
                 "S!A2: 1"
                 "S!C1: 1")
               "\n")
  "A dump with cells in no row or column order.")

(ert-deftest xlsx-diff-test-group-sorts-by-row-then-column ()
  (let* ((old "=== Sheet: S [state=visible] ===")
         (report (xlsx-diff-tests--report old xlsx-diff-tests--scattered-cells))
         (sheet (car (xlsx-diff-report-sheets report)))
         (layout (xlsx-diff-tests--group-layout sheet)))
    (should (eq 'row (xlsx-diff-sheet-axis sheet)))
    (should (equal '((1 "C1") (2 "A2" "B2" "AA2") (10 "A10")) layout))))

(ert-deftest xlsx-diff-test-group-by-column-sorts-by-column-then-row ()
  (let* ((old "=== Sheet: S [state=visible] ===")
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
  (let* ((old (string-join '("=== Sheet: S [state=visible] ==="
                             "S name Z: 1"
                             "S validation B1: type=list formula1=x"
                             "S merged: D1:E1")
                           "\n"))
         (new (string-join '("=== Sheet: S [state=hidden] ==="
                             "S!A1: 1"
                             "S name A: 2"
                             "S validation A1: type=list formula1=y"
                             "S merged: A1:B1")
                           "\n"))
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
  (let* ((old (string-join '("=== Sheet: Gone [state=visible] ==="
                             "Gone!A1: 1"
                             "=== Sheet: Kept [state=visible] ==="
                             "name G: 1")
                           "\n"))
         (new (string-join '("=== Sheet: Zed [state=visible] ==="
                             "Zed!A1: 1"
                             "=== Sheet: Kept [state=visible] ==="
                             "Kept!A1: 2"
                             "name G: 2")
                           "\n"))
         (report (xlsx-diff-tests--report old new))
         (names (mapcar #'xlsx-diff-sheet-name
                        (xlsx-diff-report-sheets report)))
         (workbook (mapcar #'xlsx-diff-change-key
                           (xlsx-diff-report-names report))))
    (should (equal '("Zed" "Kept" "Gone") names))
    (should (equal '("G") workbook))))

(ert-deftest xlsx-diff-test-group-drops-sheets-without-changes ()
  (let* ((text (string-join '("=== Sheet: A [state=visible] ==="
                              "A!A1: 1"
                              "=== Sheet: B [state=visible] ==="
                              "B!A1: 1")
                            "\n"))
         (new (string-join '("=== Sheet: A [state=visible] ==="
                             "A!A1: 1"
                             "=== Sheet: B [state=visible] ==="
                             "B!A1: 2")
                           "\n"))
         (report (xlsx-diff-tests--report text new)))
    (should (equal '("B") (mapcar #'xlsx-diff-sheet-name
                                  (xlsx-diff-report-sheets report))))))

(ert-deftest xlsx-diff-test-report-empty-p ()
  (let ((report (xlsx-diff-tests--report xlsx-diff-tests--dump-all-forms
                                         xlsx-diff-tests--dump-all-forms)))
    (should (xlsx-diff-report-empty-p report)))
  (let ((report (xlsx-diff-tests--report "" "=== Sheet: S [state=visible] ===")))
    (should-not (xlsx-diff-report-empty-p report))))

;;;; View

(ert-deftest xlsx-diff-test-view-renders-headings-and-lines ()
  (let* ((old (string-join '("=== Sheet: Library [state=visible] ==="
                             "Library!N7 [Index Set]: 'old'"
                             "Library merged: A1:B1")
                           "\n"))
         (new (string-join '("=== Sheet: Library [state=visible] ==="
                             "Library!N7 [Index Set]: 'new'")
                           "\n"))
         (report (xlsx-diff-tests--report old new)))
    (with-temp-buffer
      (xlsx-diff--insert-report report "old.xlsx" "new.xlsx")
      (should (equal (concat "Old: old.xlsx\nNew: new.xlsx\n\n"
                             "* Sheet: Library\n"
                             "** Row 7\n"
                             "N7 [Index Set]: 'old' → 'new'\n"
                             "** Hidden changes\n"
                             "merged A1:B1: removed\n")
                     (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest xlsx-diff-test-view-renders-column-headings ()
  (let* ((old "=== Sheet: S [state=visible] ===")
         (new (string-join '("=== Sheet: S [state=visible] ==="
                             "S!N7 [Index Set]: 'a'"
                             "S!AA2: 'b'")
                           "\n"))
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

(ert-deftest xlsx-diff-test-view-renders-named-ranges-without-label ()
  (let* ((old (string-join '("=== Sheet: S [state=visible] ==="
                             "S name Local: S!$A$1"
                             "name Global: S!$B$1")
                           "\n"))
         (new (string-join '("=== Sheet: S [state=visible] ==="
                             "S name Local: S!$A$2"
                             "name Global: S!$B$2")
                           "\n"))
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

;;;; Tool command

(ert-deftest xlsx-diff-test-tool-command-devshell ()
  (should (equal '("python3" "/s/t.py" "/w/a.xlsx")
                 (xlsx-diff-tool-command 'on "/s/t.py" nil "/w/a.xlsx")))
  (should (equal '("python3" "/s/t.py" "--by-column" "/w/a.xlsx")
                 (xlsx-diff-tool-command 'on "/s/t.py" t "/w/a.xlsx"))))

(ert-deftest xlsx-diff-test-tool-command-uv ()
  (should (equal '("uv" "run" "/s/t.py" "/w/a.xlsx")
                 (xlsx-diff-tool-command nil "/s/t.py" nil "/w/a.xlsx")))
  (should (equal '("uv" "run" "/s/t.py" "--by-column" "/w/a.xlsx")
                 (xlsx-diff-tool-command 'none "/s/t.py" t "/w/a.xlsx"))))

(ert-deftest xlsx-diff-test-tool-command-errors ()
  (should-error (xlsx-diff-tool-command 'denied "/s/t.py" nil "/w/a.xlsx")
                :type 'xlsx-diff-env-denied)
  (should-error (xlsx-diff-tool-command 'error "/s/t.py" nil "/w/a.xlsx")
                :type 'xlsx-diff-env-failed)
  (should-error (xlsx-diff-tool-command 'running "/s/t.py" nil "/w/a.xlsx")))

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
