;;; flymake-eslint-tests.el --- Tests for the flymake-eslint block of init.el -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for `my/flymake-eslint-setup' in the init.el block
;; `flymake-eslint'.  The tests stub flymake-eslint, Eglot and
;; freezeman, so they need none of them.
;;
;; Run:
;;   emacs -Q --batch -l test/flymake-eslint-tests.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'js)

(defconst my/flymake-eslint-tests-init
  (let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
         (root (file-name-directory (directory-file-name test-dir))))
    (expand-file-name "init.el" root)))

;; Load only the :preface of the flymake-eslint block of init.el, not
;; the whole config.
(with-temp-buffer
  (insert-file-contents my/flymake-eslint-tests-init)
  (search-forward "(use-package flymake-eslint")
  (goto-char (match-beginning 0))
  (let* ((form (read (current-buffer)))
         (body (cdr (cdr form)))
         (keyword nil))
    (dolist (item body)
      (if (keywordp item)
          (setq keyword item)
        (when (eq keyword :preface)
          (eval item t))))))

(defvar flymake-eslint-executable-name)
(defvar flymake-eslint-prefer-json-diagnostics)

(defun my/flymake-eslint-tests--setup (programs &optional managed freezeman)
  "Run `my/flymake-eslint-setup' in a `js-mode' buffer.
PROGRAMS are the programs that `executable-find' finds.  If MANAGED
is `no', `eglot-managed-p' returns nil, else t.  FREEZEMAN is the value
of `freezeman-flymake-eslint-setup'.  Return the executable name that
flymake-eslint got, or nil if it was not enabled."
  (let ((enabled nil)
        (managed-value (if (eq managed 'no) nil t)))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (program) (and (member program programs) program)))
              ((symbol-function 'eglot-managed-p)
               (lambda () managed-value))
              ((symbol-function 'freezeman-flymake-eslint-setup)
               (lambda () freezeman))
              ((symbol-function 'flymake-eslint-enable)
               (lambda ()
                 (should flymake-eslint-prefer-json-diagnostics)
                 (setq enabled flymake-eslint-executable-name))))
      (with-temp-buffer
        (delay-mode-hooks (js-mode))
        (my/flymake-eslint-setup)))
    enabled))

(ert-deftest my/flymake-eslint-tests-prefer-eslint-d ()
  (should (equal (my/flymake-eslint-tests--setup '("eslint_d" "eslint"))
                 "eslint_d")))

(ert-deftest my/flymake-eslint-tests-fallback-eslint ()
  (should (equal (my/flymake-eslint-tests--setup '("eslint")) "eslint")))

(ert-deftest my/flymake-eslint-tests-no-program ()
  (should-not (my/flymake-eslint-tests--setup nil)))

(ert-deftest my/flymake-eslint-tests-not-managed ()
  (should-not (my/flymake-eslint-tests--setup '("eslint_d") 'no)))

(ert-deftest my/flymake-eslint-tests-freezeman ()
  "In a Freezeman buffer, freezeman runs ESLint, not flymake-eslint."
  (should-not (my/flymake-eslint-tests--setup '("eslint_d") nil t)))

(ert-deftest my/flymake-eslint-tests-other-mode ()
  (cl-letf (((symbol-function 'executable-find) #'identity)
            ((symbol-function 'eglot-managed-p) (lambda () t))
            ((symbol-function 'freezeman-flymake-eslint-setup) #'ignore)
            ((symbol-function 'flymake-eslint-enable)
             (lambda () (error "Enabled in a non-JavaScript mode"))))
    (with-temp-buffer
      (python-mode)
      (my/flymake-eslint-setup))))

;;; flymake-eslint-tests.el ends here
