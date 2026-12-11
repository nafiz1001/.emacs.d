;;; org-capture-tests.el --- Tests for the idea and journal captures -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for `my/org-capture-region-block' in the capture templates
;; "i", "n" and "j", and for `my/org-capture-project-tag' in templates
;; "i" and "j", of the init.el block `org'.  The tests read the
;; block from init.el, so they test the real config without loading
;; all of init.el.  Each test captures into a temporary `org-directory'.
;;
;; Run:
;;   emacs -Q --batch -l test/org-capture-tests.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org-capture)
(require 'python)

(defconst my/org-capture-tests-init
  (let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
         (test-dir-name (directory-file-name test-dir))
         (root (file-name-directory test-dir-name)))
    (expand-file-name "init.el" root)))

(defconst my/org-capture-tests--code
  "def f():
* not a heading
#+not a keyword
    return \"100%\"
"
  "Python code with lines that Org reads as a heading and a keyword.")

(defun my/org-capture-tests--org-form ()
  "Return the (use-package org ...) form of init.el."
  (with-temp-buffer
    (insert-file-contents my/org-capture-tests-init)
    (let ((case-fold-search nil))
      (re-search-forward "^(use-package org$")
      (goto-char (match-beginning 0))
      (read (current-buffer)))))

(defun my/org-capture-tests--keyword-forms (keyword)
  "Return the forms after KEYWORD in the org block of init.el."
  (let* ((org-form (my/org-capture-tests--org-form))
         (from-keyword (memq keyword org-form))
         (after-keyword (cdr from-keyword)))
    (seq-take-while (lambda (item) (not (keywordp item))) after-keyword)))

(defun my/org-capture-tests--templates ()
  "Return `org-capture-templates' from the org block of init.el."
  (let* ((entries (my/org-capture-tests--keyword-forms :custom))
         (entry (assq 'org-capture-templates entries))
         (value-form (cadr entry)))
    (eval value-form t)))

;; Load only the :preface of the org block, not the whole config.
(let ((preface (my/org-capture-tests--keyword-forms :preface)))
  (dolist (definition preface)
    (eval definition t)))

(defmacro my/org-capture-tests--with-notes (&rest body)
  "Run BODY with a temporary `org-directory' and the templates of init.el.
BODY can use `directory'.  ideas.org has one idea, \"Old idea\".
Afterward, kill the buffers of the note files without saving them."
  (declare (indent 0) (debug t))
  `(let* ((temp-directory (make-temp-file "org-notes" t))
          (directory (file-name-as-directory temp-directory))
          (org-directory directory)
          ;; `project-current' saves projects to the project list.
          ;; Under emacs -Q that list is projects.eld in the repo.
          (project-list-file (expand-file-name "projects.eld" directory))
          (ideas-file (expand-file-name "ideas.org" directory))
          (org-capture-templates (my/org-capture-tests--templates)))
     (with-temp-file ideas-file
       (insert "* Old idea\n** Why\n** Notes\n** Next steps\n"))
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (buffer-list))
         (let ((file (buffer-file-name buffer)))
           (when (and file (file-in-directory-p file directory))
             (with-current-buffer buffer
               (set-buffer-modified-p nil))
             (kill-buffer buffer))))
       (delete-directory temp-directory t))))

(defun my/org-capture-tests--capture (keys text)
  "Capture with KEYS from the current buffer.  Insert TEXT and finalize.
Answer \"Old idea\" if the template asks for an idea."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _) "Old idea")))
    (org-capture nil keys))
  (insert text)
  (org-capture-finalize))

(defun my/org-capture-tests--capture-region (mode keys text)
  "Select all of `my/org-capture-tests--code' in MODE and capture.
KEYS and TEXT are as in `my/org-capture-tests--capture'."
  (with-temp-buffer
    ;; Outside a project, so the heading gets no project tag.
    (setq default-directory org-directory)
    (insert my/org-capture-tests--code)
    (funcall mode)
    (transient-mark-mode 1)
    (push-mark (point-min) t t)
    (goto-char (point-max))
    (my/org-capture-tests--capture keys text)))

(defun my/org-capture-tests--text (name)
  "Return the text of the buffer that visits NAME in `org-directory'."
  (let* ((file (expand-file-name name org-directory))
         (buffer (find-buffer-visiting file)))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (buffer-substring-no-properties (point-min) (point-max))))))

(defconst my/org-capture-tests--escaped-code
  (concat "def f():\n"
          ",\\* not a heading\n"
          ",#\\+not a keyword\n"
          "    return \"100%\"\n")
  "Regexp for `my/org-capture-tests--code' after Org escapes it.")

(defun my/org-capture-tests--make-project (parent name)
  "Make a git project NAME in PARENT and return a file buffer in it."
  (let* ((root-name (file-name-as-directory name))
         (root (expand-file-name root-name parent))
         (git-directory (expand-file-name ".git" root))
         (source (expand-file-name "notes.txt" root)))
    (make-directory git-directory t)
    (with-temp-file source
      (insert "text\n"))
    (find-file-noselect source)))

(defun my/org-capture-tests--project-tag (buffer)
  "Call `my/org-capture-project-tag' as if a capture started in BUFFER."
  (let ((org-capture-plist (list :original-buffer buffer)))
    (my/org-capture-project-tag)))

;;;; Tests

(ert-deftest my/org-capture-tests-project-tag ()
  "The tag is the project name with characters not valid in a tag as _."
  (my/org-capture-tests--with-notes
    (let* ((buffer (my/org-capture-tests--make-project directory "my proj.el"))
           (tag (my/org-capture-tests--project-tag buffer)))
      (should (equal tag "  :my_proj_el:")))))

(ert-deftest my/org-capture-tests-project-tag-keeps-valid-characters ()
  "Letters, digits, _, @, # and % stay in the tag."
  (my/org-capture-tests--with-notes
    (let* ((buffer (my/org-capture-tests--make-project directory "a_1@b#c%"))
           (tag (my/org-capture-tests--project-tag buffer)))
      (should (equal tag "  :a_1@b#c%:")))))

(ert-deftest my/org-capture-tests-project-tag-no-project ()
  "Outside a project, the tag is empty."
  (my/org-capture-tests--with-notes
    (with-temp-buffer
      (setq default-directory directory)
      (let ((tag (my/org-capture-tests--project-tag (current-buffer))))
        (should (equal tag ""))))))

(ert-deftest my/org-capture-tests-project-tag-dead-buffer ()
  "If the original buffer is gone, the tag is empty."
  (let ((buffer (generate-new-buffer "dead")))
    (kill-buffer buffer)
    (let ((tag (my/org-capture-tests--project-tag buffer)))
      (should (equal tag "")))))

(ert-deftest my/org-capture-tests-idea-project-tag ()
  "Template \"i\" puts the project tag on the idea heading."
  (my/org-capture-tests--with-notes
    (let ((buffer (my/org-capture-tests--make-project directory "freezeman")))
      (with-current-buffer buffer
        (my/org-capture-tests--capture "i" "Pitch an audit log")))
    (let ((text (my/org-capture-tests--text "ideas.org")))
      (should (string-match-p
               "^\\* Pitch an audit log +:freezeman:\n:PROPERTIES:\n"
               text)))))

(ert-deftest my/org-capture-tests-idea-no-project-tag ()
  "Template \"i\" outside a project makes an idea heading with no tag."
  (my/org-capture-tests--with-notes
    (with-temp-buffer
      (setq default-directory directory)
      (my/org-capture-tests--capture "i" "Learn Nextflow plugins"))
    (let ((text (my/org-capture-tests--text "ideas.org")))
      (should (string-match-p
               "^\\* Learn Nextflow plugins\n:PROPERTIES:\n"
               text)))))

(ert-deftest my/org-capture-tests-journal-project-tag ()
  "Template \"j\" puts the project tag on the heading."
  (my/org-capture-tests--with-notes
    (let ((buffer (my/org-capture-tests--make-project directory "freezeman")))
      (with-current-buffer buffer
        (my/org-capture-tests--capture "j" "Fixed the import")))
    (let ((text (my/org-capture-tests--text "journal.org")))
      (should (string-match-p
               "^\\*\\*\\*\\* [0-9][0-9]:[0-9][0-9] Fixed the import +:freezeman:$"
               text)))))

(ert-deftest my/org-capture-tests-src-language ()
  "The language is the mode name.  A mode that is not for code has none."
  (should (equal (my/org-src-language 'python-mode) "python"))
  (should (equal (my/org-src-language 'emacs-lisp-mode) "emacs-lisp"))
  (should-not (my/org-src-language 'text-mode)))

(ert-deftest my/org-capture-tests-journal-region-src ()
  "Template \"j\" puts code from a programming mode in a source block."
  (my/org-capture-tests--with-notes
    (my/org-capture-tests--capture-region #'python-mode "j" "Found the bug")
    (let* ((text (my/org-capture-tests--text "journal.org"))
           (expected (concat "Found the bug\n\n"
                             "#\\+begin_src python\n"
                             my/org-capture-tests--escaped-code
                             "#\\+end_src$")))
      (should (string-match-p expected text))
      ;; The escaped lines did not become headings.
      (should-not (string-match-p "^\\* not a heading" text)))))

(ert-deftest my/org-capture-tests-idea-region-quote ()
  "Template \"i\" puts text from a non-code mode in a quote block."
  (my/org-capture-tests--with-notes
    (my/org-capture-tests--capture-region #'text-mode "i" "New idea")
    (let* ((text (my/org-capture-tests--text "ideas.org"))
           (expected (concat "^\\* New idea\n"
                             ":PROPERTIES:\n"
                             ":CREATED: [^\n]+\n"
                             ":END:\n"
                             "#\\+begin_quote\n"
                             my/org-capture-tests--escaped-code
                             "#\\+end_quote\n"
                             "\\*\\* Why\n")))
      (should (string-match-p expected text)))))

(ert-deftest my/org-capture-tests-note-region-src ()
  "Template \"n\" puts the region under Notes of the idea."
  (my/org-capture-tests--with-notes
    (my/org-capture-tests--capture-region #'python-mode "n" "Saw this")
    (let* ((text (my/org-capture-tests--text "ideas.org"))
           (expected (concat "^\\*\\* Notes\n"
                             "\\*\\*\\* Saw this\n"
                             "[^\n]+\n\n"
                             "#\\+begin_src python\n"
                             my/org-capture-tests--escaped-code
                             "#\\+end_src\n"
                             "\\*\\* Next steps")))
      (should (string-match-p expected text)))))

(ert-deftest my/org-capture-tests-no-region ()
  "Without a region, the templates add no block."
  (my/org-capture-tests--with-notes
    (with-temp-buffer
      (my/org-capture-tests--capture "i" "Plain idea")
      (my/org-capture-tests--capture "j" "Plain entry"))
    (let ((ideas (my/org-capture-tests--text "ideas.org"))
          (journal (my/org-capture-tests--text "journal.org")))
      (should (string-match-p ":END:\n\\*\\* Why" ideas))
      (should-not (string-search "#+begin" ideas))
      (should-not (string-search "#+begin" journal)))))

;;; org-capture-tests.el ends here
