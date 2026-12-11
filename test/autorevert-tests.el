;;; autorevert-tests.el --- Tests for auto-revert through symlinks -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for `find-file-visit-truename' in the init.el block
;; `autorevert'.  A file under a symlinked directory must revert after
;; a change to its target.
;;
;; The test `my/autorevert-tests-upstream-link-path-stays-stale' is a
;; canary.  It visits a file through the link without the setting and
;; passes while the buffer misses a change.  If it fails, upstream Emacs
;; follows the link.  Then remove the setting and these tests.
;;
;; The tests need symlinks and file notification, so they skip on
;; systems without them.
;;
;; Run:
;;   emacs -Q --batch -l test/autorevert-tests.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'autorevert)
(require 'filenotify)

(defconst my/autorevert-tests-init
  (let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
         (test-dir-name (directory-file-name test-dir))
         (root (file-name-directory test-dir-name)))
    (expand-file-name "init.el" root)))

(defun my/autorevert-tests--custom-value (variable)
  "Return the value that the :custom of the autorevert block gives VARIABLE."
  (with-temp-buffer
    (insert-file-contents my/autorevert-tests-init)
    (re-search-forward "^(use-package autorevert$")
    (goto-char (match-beginning 0))
    (let* ((form (read (current-buffer)))
           (from-custom (memq :custom form))
           (after-custom (cdr from-custom))
           (entries (seq-take-while #'consp after-custom))
           (entry (assq variable entries))
           (value-form (cadr entry)))
      (should entry)
      (eval value-form t))))

(defun my/autorevert-tests--wait-until (predicate seconds)
  "Process events until PREDICATE returns non-nil or SECONDS pass.
Return the last value of PREDICATE."
  (let ((deadline (+ (float-time) seconds))
        (result nil))
    (while (and (not (setq result (funcall predicate)))
                (< (float-time) deadline))
      ;; read-event processes file notification events in batch mode.
      (read-event nil nil 0.1))
    result))

(defun my/autorevert-tests--replace (file text)
  "Replace FILE with a new file that holds TEXT, as an editor saves it.
Write a temporary file next to FILE and rename it over FILE."
  (let ((temp (concat file ".tmp")))
    (with-temp-file temp
      (insert text))
    (rename-file temp file t)))

(defmacro my/autorevert-tests--with-link (&rest body)
  "Run BODY with a directory, a symlink to it and a file in it.
BODY can use `real-file' (the file through the directory) and
`link-file' (the same file through the symlink).  Turn on
`global-auto-revert-mode' with notification.  Afterward, kill the
buffers of the file and remove the directories."
  (declare (indent 0) (debug t))
  `(let* ((temp-directory (make-temp-file "autorevert" t))
          (real-directory (expand-file-name "real" temp-directory))
          (link-directory (expand-file-name "link" temp-directory))
          (real-file (expand-file-name "file.txt" real-directory))
          (link-file (expand-file-name "file.txt" link-directory))
          (auto-revert-use-notify t)
          (auto-revert-interval 0.5)
          (auto-revert-verbose nil))
     (make-directory real-directory)
     (with-temp-file real-file
       (insert "version 1\n"))
     (make-symbolic-link real-directory link-directory)
     (global-auto-revert-mode 1)
     (unwind-protect
         (progn ,@body)
       (global-auto-revert-mode -1)
       (dolist (file (list real-file link-file))
         (let ((buffer (get-file-buffer file)))
           (when buffer
             (kill-buffer buffer))))
       (delete-directory temp-directory t))))

(defun my/autorevert-tests--visit (file)
  "Visit FILE and return the buffer once auto-revert watches it."
  (let ((buffer (find-file-noselect file)))
    (should (my/autorevert-tests--wait-until
             (lambda ()
               (buffer-local-value 'auto-revert-notify-watch-descriptor
                                   buffer))
             5))
    buffer))

(defun my/autorevert-tests--change-and-wait (buffer file text seconds)
  "Replace FILE with TEXT and wait up to SECONDS for BUFFER to show it.
Return non-nil if BUFFER shows TEXT."
  (my/autorevert-tests--replace file text)
  (my/autorevert-tests--wait-until
   (lambda ()
     (with-current-buffer buffer
       (string= (buffer-string) text)))
   seconds))

(defmacro my/autorevert-tests--skip-unless-supported ()
  "Skip the test without symlinks or file notification."
  `(skip-unless (and file-notify--library
                     (not (memq system-type '(windows-nt ms-dos))))))

;;;; Tests

(ert-deftest my/autorevert-tests-visit-truename ()
  "With the setting, a file through a symlink visits the target."
  (my/autorevert-tests--skip-unless-supported)
  (my/autorevert-tests--with-link
    (let* ((find-file-visit-truename
            (my/autorevert-tests--custom-value 'find-file-visit-truename))
           (buffer (find-file-noselect link-file))
           (visited (buffer-file-name buffer))
           (expected (file-truename real-file)))
      (should (equal visited expected)))))

;; Each revert test changes the file two times.  A new watch sets
;; `auto-revert-notify-modified-p', so the timer reverts after the
;; first change even if no notification comes.  Only the second change
;; depends on the notification.

(ert-deftest my/autorevert-tests-link-path-reverts ()
  "With the setting, a file through a symlink reverts after each change."
  (my/autorevert-tests--skip-unless-supported)
  (my/autorevert-tests--with-link
    (let* ((find-file-visit-truename
            (my/autorevert-tests--custom-value 'find-file-visit-truename))
           (buffer (my/autorevert-tests--visit link-file)))
      (should (my/autorevert-tests--change-and-wait
               buffer real-file "version 2\n" 5))
      (should (my/autorevert-tests--change-and-wait
               buffer real-file "version 3\n" 5)))))

(ert-deftest my/autorevert-tests-upstream-link-path-stays-stale ()
  "Canary: without the setting, a symlinked file misses the second change.
If this fails, upstream Emacs follows the link.  Remove
`find-file-visit-truename' in the init.el block `autorevert', its
tests and this test."
  (my/autorevert-tests--skip-unless-supported)
  (my/autorevert-tests--with-link
    (let* ((find-file-visit-truename nil)
           (buffer (my/autorevert-tests--visit link-file)))
      (should (my/autorevert-tests--change-and-wait
               buffer real-file "version 2\n" 5))
      (should-not (my/autorevert-tests--change-and-wait
                   buffer real-file "version 3\n" 3)))))

;;; autorevert-tests.el ends here
