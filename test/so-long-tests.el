;;; so-long-tests.el --- Tests for the so-long block of init.el -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for `my/so-long-minor-mode-keep-colors' in the init.el
;; block `so-long'.
;;
;; The test `my/so-long-tests-upstream-turns-off-font-lock' is a canary.
;; It runs so-long without the workaround and passes while so-long
;; turns off font-lock.  If it fails, remove the workaround and the
;; tests.
;;
;; Run:
;;   emacs -Q --batch -l test/so-long-tests.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'comint)
(require 'so-long)
(require 'display-line-numbers)

(defconst my/so-long-tests-init
  (let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
         (root (file-name-directory (directory-file-name test-dir))))
    (expand-file-name "init.el" root)))

;; Load only the :preface of the so-long block of init.el, not the whole
;; config.
(with-temp-buffer
  (insert-file-contents my/so-long-tests-init)
  (search-forward "(use-package so-long")
  (goto-char (match-beginning 0))
  (let* ((form (read (current-buffer)))
         (body (cdr (cdr form)))
         (keyword nil))
    (dolist (item body)
      (if (keywordp item)
          (setq keyword item)
        (when (eq keyword :preface)
          (eval item t))))))

(defmacro my/so-long-tests--in-log-buffer (&rest body)
  "Run BODY in a `comint-mode' buffer with line numbers on."
  (declare (indent 0))
  `(with-temp-buffer
     (comint-mode)
     (display-line-numbers-mode 1)
     ,@body))

(ert-deftest my/so-long-tests-keep-colors ()
  "so-long does not turn off font-lock, but turns off line numbers.
`font-lock-mode' does not turn on in batch Emacs.  So the test sets
the mode variable and records the calls of the mode function."
  (my/so-long-tests--in-log-buffer
    (let ((font-lock-calls nil))
      (setq-local font-lock-mode t)
      (cl-letf (((symbol-function 'font-lock-mode)
                 (lambda (&rest args) (push args font-lock-calls))))
        (my/so-long-minor-mode-keep-colors))
      (should so-long-minor-mode)
      (should-not font-lock-calls)
      (should-not display-line-numbers-mode)
      (should buffer-read-only))))

(ert-deftest my/so-long-tests-upstream-turns-off-font-lock ()
  "Canary: plain `so-long-minor-mode' calls (font-lock-mode 0).
This also shows that `my/so-long-tests-keep-colors' sees the call.
If this fails, upstream keeps font-lock on.  Remove
`my/so-long-minor-mode-keep-colors' in the init.el block `so-long',
its tests and this test."
  (my/so-long-tests--in-log-buffer
    (let ((font-lock-calls nil))
      (setq-local font-lock-mode t)
      (cl-letf (((symbol-function 'font-lock-mode)
                 (lambda (&rest args) (push args font-lock-calls))))
        (so-long-minor-mode 1))
      (should (member '(0) font-lock-calls)))))

(ert-deftest my/so-long-tests-global-list-unchanged ()
  "The function changes only the buffer-local list of modes."
  (my/so-long-tests--in-log-buffer
    (my/so-long-minor-mode-keep-colors))
  (let ((global-modes (default-value 'so-long-minor-modes)))
    (should (memq 'font-lock-mode global-modes))))

;;; so-long-tests.el ends here
