;;; project-claude-tests.el --- Tests for the project Claude command -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for `my/project-claude' in the init.el block `mistty'.
;; The tests stub `mistty-create' and `executable-find', so they need
;; neither MisTTY nor the claude program.
;;
;; Run:
;;   emacs -Q --batch -l test/project-claude-tests.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'project)

(defconst my/project-claude-tests-init
  (let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
         (root (file-name-directory (directory-file-name test-dir))))
    (expand-file-name "init.el" root)))

;; Load only the mistty block of init.el, not the whole config.
;; Evaluate its :preface and :init forms directly.
(with-temp-buffer
  (insert-file-contents my/project-claude-tests-init)
  (search-forward "(use-package mistty")
  (goto-char (match-beginning 0))
  (let* ((form (read (current-buffer)))
         (body (cdr (cdr form)))
         (keyword nil))
    (dolist (item body)
      (if (keywordp item)
          (setq keyword item)
        (when (memq keyword '(:preface :init))
          (eval item t))))))

(defvar my/project-claude-tests--created nil
  "Buffers that the stub of `mistty-create' made, newest first.")

(defun my/project-claude-tests--mistty-create (command &optional _other-window)
  "Stub of `mistty-create': make a buffer with a live process for COMMAND."
  (let* ((buffer (generate-new-buffer "*mistty*"))
         (process (make-process :name "claude-stub"
                                :buffer buffer
                                :command (list "sleep" "60")
                                :noquery t)))
    (process-put process 'command command)
    (push buffer my/project-claude-tests--created)
    buffer))

(defun my/project-claude-tests--find-claude (name &optional _remote)
  "Stub of `executable-find': find only claude."
  (and (equal name "claude") "/usr/bin/claude"))

(defmacro my/project-claude-tests--in-project (&rest body)
  "Run BODY in a temporary git project with the stubs."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "claude-proj" t)))
          ;; `project-current' saves the temp project to the project
          ;; list.  Under emacs -Q that list is projects.eld in the repo.
          (project-list-file (expand-file-name "projects.eld" root))
          (default-directory root)
          (my/project-claude-tests--created nil))
     (unwind-protect
         (progn
           (make-directory (expand-file-name ".git" root))
           (cl-letf (((symbol-function 'mistty-create)
                      #'my/project-claude-tests--mistty-create)
                     ((symbol-function 'executable-find)
                      #'my/project-claude-tests--find-claude)
                     ((symbol-function 'pop-to-buffer) #'set-buffer))
             ,@body))
       (dolist (buffer my/project-claude-tests--created)
         (let ((kill-buffer-query-functions nil))
           (kill-buffer buffer)))
       (delete-directory root t))))

(ert-deftest my/project-claude-tests-names-buffer-after-project ()
  "The Claude buffer name contains the project directory name."
  (my/project-claude-tests--in-project
    (my/project-claude)
    (let* ((project-name (file-name-nondirectory (directory-file-name root)))
           (expected (format "*%s-claude*" project-name))
           (buffer (car my/project-claude-tests--created)))
      (should (equal (buffer-name buffer) expected))
      (should (equal (buffer-local-value 'default-directory buffer) root)))))

(ert-deftest my/project-claude-tests-reuses-live-buffer ()
  "A second call shows the live buffer and starts no new session."
  (my/project-claude-tests--in-project
    (my/project-claude)
    (my/project-claude)
    (should (= (length my/project-claude-tests--created) 1))))

(ert-deftest my/project-claude-tests-new-starts-second-session ()
  "A call with NEW starts a second buffer with a unique name."
  (my/project-claude-tests--in-project
    (my/project-claude)
    (my/project-claude t)
    (let ((names (mapcar #'buffer-name my/project-claude-tests--created)))
      (should (= (length names) 2))
      (should (equal (length (delete-dups (copy-sequence names))) 2)))))

(ert-deftest my/project-claude-tests-missing-program ()
  "Without the claude program, the command signals `user-error'."
  (my/project-claude-tests--in-project
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should-error (my/project-claude) :type 'user-error))))

(ert-deftest my/project-claude-tests-project-bindings ()
  "C-x p a and the project switch menu run the command."
  (should (eq (lookup-key project-prefix-map "a") #'my/project-claude))
  (should (member '(my/project-claude "Claude" ?a) project-switch-commands)))

;;; project-claude-tests.el ends here
