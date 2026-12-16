;;; outline-tests.el --- Tests for the outline block of init.el -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for `my/outline-enable-for-elisp-comment-headings' in the
;; init.el block `outline'.
;;
;; Run:
;;   emacs -Q --batch -l test/outline-tests.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'outline)
(require 'hideshow)

(defconst my/outline-tests-init
  (let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
         (root (file-name-directory (directory-file-name test-dir))))
    (expand-file-name "init.el" root)))

;; Load only the :preface of the outline block of init.el, not the whole
;; config.
(with-temp-buffer
  (insert-file-contents my/outline-tests-init)
  (search-forward "(use-package outline")
  (goto-char (match-beginning 0))
  (let* ((form (read (current-buffer)))
         (body (cdr (cdr form)))
         (keyword nil))
    (dolist (item body)
      (if (keywordp item)
          (setq keyword item)
        (when (eq keyword :preface)
          (eval item t))))))

(defconst my/outline-tests-source
  ";;; Code:

;;;###autoload
\(defun foo ()
  1)

;;;; Section

\(defun bar ()
  2)
"
  "Elisp text with comment headings, an autoload cookie and forms.")

(defun my/outline-tests--heading-lines ()
  "Return the line numbers of all outline headings in the buffer."
  (let ((lines nil))
    (save-excursion
      (goto-char (point-min))
      (while (outline-next-heading)
        (push (line-number-at-pos) lines)))
    (nreverse lines)))

(defmacro my/outline-tests--in-elisp-buffer (&rest body)
  "Run BODY in an `emacs-lisp-mode' buffer with the test source."
  (declare (indent 0))
  `(with-temp-buffer
     (insert my/outline-tests-source)
     (emacs-lisp-mode)
     (goto-char (point-min))
     ,@body))

(ert-deftest my/outline-tests-only-comment-headings ()
  "Only ;;; comments are headings.  Forms and autoload cookies are not."
  (my/outline-tests--in-elisp-buffer
    (my/outline-enable-for-elisp-comment-headings)
    (should outline-minor-mode)
    ;; outline-next-heading starts after line 1, so add it by hand.
    (let ((lines (cons 1 (my/outline-tests--heading-lines))))
      (should (equal lines '(1 7))))))

(ert-deftest my/outline-tests-heading-levels ()
  "More semicolons give a deeper level."
  (my/outline-tests--in-elisp-buffer
    (my/outline-enable-for-elisp-comment-headings)
    (let* ((code-level (progn (goto-char (point-min))
                              (outline-back-to-heading)
                              (funcall outline-level)))
           (section-level (progn (forward-line 6)
                                 (outline-back-to-heading)
                                 (funcall outline-level))))
      (should (< code-level section-level)))))

(ert-deftest my/outline-tests-hideshow-folds-forms ()
  "A form line is not an outline heading but a hideshow block."
  (my/outline-tests--in-elisp-buffer
    (my/outline-enable-for-elisp-comment-headings)
    (hs-minor-mode 1)
    (forward-line 3)
    (should-not (outline-on-heading-p))
    (hs-hide-block)
    (let* ((overlays (overlays-in (pos-bol) (point-max)))
           (invisible-values (mapcar (lambda (o) (overlay-get o 'invisible))
                                     overlays))
           (kinds (delq nil invisible-values)))
      (should (equal kinds '(hs))))))

(ert-deftest my/outline-tests-upstream-forms-are-headings ()
  "Canary: the default Elisp `outline-regexp' makes forms headings.
If this fails, upstream dropped forms from the headings.  Remove
`my/outline-enable-for-elisp-comment-headings' in the init.el block
`outline' and its tests."
  (my/outline-tests--in-elisp-buffer
    (outline-minor-mode 1)
    (forward-line 3)
    (should (outline-on-heading-p))))

;;; outline-tests.el ends here
