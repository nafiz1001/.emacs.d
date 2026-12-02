;;; freezeman-tests.el --- Tests for freezeman.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/freezeman -l lisp/freezeman/freezeman-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'freezeman)

;; Without this, `let' binds the variable lexically in the tests, and
;; freezeman.el does not see the value.
(defvar eglot-server-programs)

;; The expected commands below have only the two files of the checkout.
;; freezeman-tests-compose-args tests the extra files.
(setq freezeman-compose-extra-files nil)

(defconst freezeman-tests--running-dev
  "exited,com.docker.compose.service=db,\nrunning,a=1,com.docker.compose.service=dev,b=2,\n"
  "Output of podman-compose ps when `dev' runs.")

(defvar freezeman-tests--ps-output freezeman-tests--running-dev
  "Output of the stubbed \"podman-compose ps\".")

(defvar freezeman-tests--up-status 0
  "Exit status of the stubbed \"podman-compose up\".")

(defvar freezeman-tests--tools-status 0
  "Exit status of the stubbed check for the tools in `dev'.")

(defmacro freezeman-tests--with-checkout (marker &rest body)
  "Run BODY in a temporary git repo with a backend settings file.
If MARKER is non-nil, the settings file contains the Freezeman marker.
Bind `root' to the directory name of the repo."
  (declare (indent 1))
  `(let* ((root (make-temp-file "freezeman-tests-" t "/"))
          (settings-dir (file-name-concat root "backend" "fms")))
     (unwind-protect
         (let ((default-directory root))
           (call-process "git" nil nil nil "init" "--quiet")
           (make-directory settings-dir t)
           (let ((settings (file-name-concat settings-dir "settings.py")))
             (with-temp-file settings
               (insert "INSTALLED_APPS = [\n")
               (when ,marker
                 (insert "    'fms_core.apps.FmsCoreConfig',\n"))
               (insert "]\n")))
           ,@body)
       (delete-directory root t))))

(defmacro freezeman-tests--with-stubs (&rest body)
  "Run BODY with the external programs stubbed.
`async-shell-command', `run-python', `make-process' and
`call-process' only record their calls.  `executable-find' finds every
program.  The stubbed `call-process' prints
`freezeman-tests--ps-output' for \"ps\", returns
`freezeman-tests--up-status' for \"up\" and
`freezeman-tests--tools-status' for the check of the tools.
Bind `calls' to the list of (FUNCTION . ARGS) in call order, with
`default-directory' at the call as the last element of ARGS for
`async-shell-command' and `run-python'.  The stubbed `make-process'
returns a pipe process.  The macro deletes the processes at the end.
It also kills the events buffers first, so the events of a test start
empty."
  `(let ((calls nil))
     (freezeman-podman-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'executable-find) #'identity)
               ((symbol-function 'call-process)
                (lambda (program &optional _infile destination _display
                                 &rest args)
                  (push (append (list 'call-process program) args) calls)
                  (cond
                   ((member "ps" args)
                    (when destination
                      (insert freezeman-tests--ps-output))
                    0)
                   ((member "up" args) freezeman-tests--up-status)
                   ((seq-find (lambda (arg) (string-prefix-p "command -v" arg))
                              args)
                    freezeman-tests--tools-status)
                   (t 0))))
               ((symbol-function 'make-process)
                (lambda (&rest args)
                  (push (cons 'make-process args) calls)
                  (make-pipe-process :name "freezeman-tests-process"
                                     :noquery t)))
               ((symbol-function 'async-shell-command)
                (lambda (&rest args)
                  (push (append (list 'async-shell-command) args
                                (list default-directory))
                        calls)))
               ((symbol-function 'run-python)
                (lambda (&rest args)
                  (push (append (list 'run-python) args
                                (list default-directory))
                        calls)
                  ;; run-python returns the process of its buffer.
                  (make-pipe-process
                   :name "freezeman-tests"
                   :buffer (generate-new-buffer "*freezeman-tests-python*")
                   :noquery t))))
       (unwind-protect
           (progn ,@body
                  (setq calls (nreverse calls)))
         (dolist (process (process-list))
           (when (string-match-p "\\`freezeman-\\(?:tests-process\\|podman-stderr\\)"
                                 (process-name process))
             (delete-process process)))))
     calls))

(defun freezeman-tests--calls-of (function calls)
  "Return the calls of FUNCTION in CALLS."
  (seq-filter (lambda (call) (eq (car call) function)) calls))

(ert-deftest freezeman-tests-no-project ()
  (let ((freezeman-project-root nil)
        (default-directory temporary-file-directory))
    (cl-letf (((symbol-function 'project-current) #'ignore))
      (dolist (command '(freezeman-manage-runserver
                         freezeman-npm-start
                         freezeman-manage-shell))
        (should-error (freezeman-tests--with-stubs (funcall command))
                      :type 'user-error)))))

(ert-deftest freezeman-tests-project-with-marker ()
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root nil)
          (expected (file-name-as-directory (expand-file-name root))))
      (should (equal (freezeman--root) expected))
      (let ((default-directory (file-name-concat root "backend" "fms/")))
        (should (equal (freezeman--root) expected))))))

(ert-deftest freezeman-tests-project-without-marker ()
  (freezeman-tests--with-checkout nil
    (let ((freezeman-project-root nil))
      (should-not (freezeman--find-root))
      (should-error (freezeman--root) :type 'user-error))))

(ert-deftest freezeman-tests-option-wins ()
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root "/srv/freezeman"))
      (should (equal (freezeman--root) "/srv/freezeman/")))))

(ert-deftest freezeman-tests-compose-args ()
  "The extra files follow the files of the checkout, in order.
A relative extra file is relative to the root."
  (let ((base '("-f" "/srv/freezeman/oci/compose.base.yaml"
                "-f" "/srv/freezeman/oci/compose.dev.yaml")))
    (let ((freezeman-compose-extra-files nil))
      (should (equal (freezeman--compose-args "/srv/freezeman/") base)))
    (let ((freezeman-compose-extra-files '("/opt/a.yaml" "oci/b.yaml")))
      (should (equal (freezeman--compose-args "/srv/freezeman/")
                     (append base '("-f" "/opt/a.yaml"
                                    "-f" "/srv/freezeman/oci/b.yaml")))))))

(ert-deftest freezeman-tests-compose-default-file ()
  "The default extra file is compose.emacs.yaml of the package."
  (let* ((standard (get 'freezeman-compose-extra-files 'standard-value))
         (default (eval (car standard) t))
         (library (locate-library "freezeman.el"))
         (expected (expand-file-name "compose.emacs.yaml"
                                     (file-name-directory library))))
    (should (equal default (list expected)))
    (should (file-exists-p expected))))

(ert-deftest freezeman-tests-manage-runserver-command ()
  (let* ((system-type 'gnu/linux)
         (freezeman-project-root "/srv/freezeman")
         (calls (freezeman-tests--with-stubs (freezeman-manage-runserver))))
    (should (equal (car (freezeman-tests--calls-of 'async-shell-command calls))
                   '(async-shell-command
                     "podman-compose -f /srv/freezeman/oci/compose.base.yaml -f /srv/freezeman/oci/compose.dev.yaml exec dev python backend/manage.py runserver 0.0.0.0\\:8000"
                     "python manage.py runserver"
                     "/srv/freezeman/")))))

(ert-deftest freezeman-tests-manage-runserver-command-windows ()
  "The space in the root tests the quoting for cmd.exe.
`system-type' is bound inside the stubs: stubbing the primitive
`call-process' compiles a native trampoline, which fails on a fake
`windows-nt'."
  (cl-letf (((symbol-function 'w32-shell-dos-semantics) (lambda () t)))
    (let* ((freezeman-project-root "/srv/free man")
           (calls (freezeman-tests--with-stubs
                   (let ((system-type 'windows-nt))
                     (freezeman-manage-runserver))))
           (call (car (freezeman-tests--calls-of 'async-shell-command calls))))
      (should (equal
               (nth 1 call)
               "\"podman-compose\" \"-f\" \"/srv/free man/oci/compose.base.yaml\" \"-f\" \"/srv/free man/oci/compose.dev.yaml\" \"exec\" \"dev\" \"python\" \"backend/manage.py\" \"runserver\" \"0.0.0.0:8000\"")))))

(ert-deftest freezeman-tests-npm-start-command ()
  (let* ((system-type 'gnu/linux)
         (freezeman-project-root "/srv/freezeman")
         (calls (freezeman-tests--with-stubs (freezeman-npm-start))))
    (should (equal (car (freezeman-tests--calls-of 'async-shell-command calls))
                   '(async-shell-command
                     "podman-compose -f /srv/freezeman/oci/compose.base.yaml -f /srv/freezeman/oci/compose.dev.yaml exec dev npm --prefix frontend start -- --host 0.0.0.0"
                     "npm start"
                     "/srv/freezeman/")))))

(ert-deftest freezeman-tests-manage-shell-command ()
  "The shell command, and the temporary files in the checkout."
  (let* ((temp-root (make-temp-file "freezeman-tests-" t))
         (temp-directory (file-name-concat temp-root "emacs-tmp/")))
    (unwind-protect
        (let* ((system-type 'gnu/linux)
               (freezeman-project-root "/srv/freezeman")
               (freezeman-manage-shell-temp-directory temp-directory)
               (calls (freezeman-tests--with-stubs (freezeman-manage-shell)))
               (buffer (get-buffer "*freezeman-tests-python*")))
          (unwind-protect
              (progn
                (should (equal (car (freezeman-tests--calls-of 'run-python calls))
                               '(run-python
                                 "podman-compose -f /srv/freezeman/oci/compose.base.yaml -f /srv/freezeman/oci/compose.dev.yaml exec dev sh -c \"stty -echo && exec python backend/manage.py shell\""
                                 nil t "/srv/freezeman/")))
                (should (file-directory-p temp-directory))
                (should (equal (buffer-local-value 'temporary-file-directory
                                                   buffer)
                               temp-directory)))
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buffer))))
      (delete-directory temp-root t))))

(ert-deftest freezeman-tests-kill-old-buffer ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (dolist (case '((freezeman-manage-runserver . "python manage.py runserver")
                    (freezeman-npm-start . "npm start")))
      (let ((old (get-buffer-create (cdr case))))
        (freezeman-tests--with-stubs (funcall (car case)))
        (should-not (buffer-live-p old)))
      ;; No old buffer: the command must not signal an error.
      (freezeman-tests--with-stubs (funcall (car case))))))

(ert-deftest freezeman-tests-dev-running ()
  "If `dev' runs, the commands do not run \"up\"."
  (let* ((freezeman-project-root "/srv/freezeman")
         (calls (freezeman-tests--with-stubs (freezeman-manage-runserver)))
         (processes (freezeman-tests--calls-of 'call-process calls)))
    (should (= (length processes) 1))
    (should (member "ps" (car processes)))))

(ert-deftest freezeman-tests-dev-running-first-label ()
  "The service label can be the first label."
  (let* ((freezeman-project-root "/srv/freezeman")
         (freezeman-tests--ps-output "running,com.docker.compose.service=dev,\n")
         (calls (freezeman-tests--with-stubs (freezeman-manage-runserver)))
         (processes (freezeman-tests--calls-of 'call-process calls)))
    (should (= (length processes) 1))))

(ert-deftest freezeman-tests-dev-not-running ()
  "If `dev' is stopped or absent, the commands run \"up\" before exec."
  (let ((freezeman-project-root "/srv/freezeman"))
    (dolist (ps-output '(""
                         "exited,com.docker.compose.service=dev,\n"
                         "running,com.docker.compose.service=db,\n"
                         "running,com.docker.compose.service=devx,\n"))
      (let* ((freezeman-tests--ps-output ps-output)
             (calls (freezeman-tests--with-stubs (freezeman-manage-runserver)))
             (processes (freezeman-tests--calls-of 'call-process calls))
             (up (nth 1 processes))
             (up-tail (last up 4)))
        (should (equal up-tail '("up" "-d" "--no-recreate" "dev")))
        ;; "up" runs before the server starts.
        (should (eq (caar (last calls)) 'async-shell-command))))))

(ert-deftest freezeman-tests-up-fails ()
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-tests--ps-output "")
        (freezeman-tests--up-status 1))
    (let ((display-buffer-alist '((".*" display-buffer-no-window))))
      (should-error (freezeman-tests--with-stubs (freezeman-manage-runserver))
                    :type 'user-error))
    ;; The events buffer has the failed "up".
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* up -d --no-recreate dev (exit 1)$"
                              events)))))

(ert-deftest freezeman-tests-no-podman-compose ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should-error (freezeman--ensure-dev "/srv/freezeman/")
                    :type 'user-error))))

(ert-deftest freezeman-tests-eglot-contact ()
  "The TypeScript server gets tsserver.path, unless the option is nil."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-tsserver-path "/opt/ts/lib"))
    (dolist (case '((python-ts-mode "basedpyright-langserver")
                    (typescript-ts-mode "typescript-language-server"
                                        :initializationOptions
                                        (:tsserver (:path "/opt/ts/lib")))
                    (js-mode "typescript-language-server"
                             :initializationOptions
                             (:tsserver (:path "/opt/ts/lib")))))
      (with-temp-buffer
        (delay-mode-hooks (funcall (car case)))
        (let* ((contact nil)
               (calls (freezeman-tests--with-stubs
                       (setq contact (freezeman-eglot-contact t))))
               (server (nth 1 case))
               (options (nthcdr 2 case)))
          (should (freezeman-tests--calls-of 'call-process calls))
          (should (equal contact
                         (append (list "podman-compose"
                                       "-f" "/srv/freezeman/oci/compose.base.yaml"
                                       "-f" "/srv/freezeman/oci/compose.dev.yaml"
                                       "exec" "-T" "dev" server "--stdio")
                                 options))))))
    ;; A relative path is relative to the root.
    (with-temp-buffer
      (delay-mode-hooks (js-mode))
      (let* ((freezeman-tsserver-path "frontend/ts")
             (contact nil))
        (freezeman-tests--with-stubs
         (setq contact (freezeman-eglot-contact t)))
        (should (equal (car (last contact))
                       '(:tsserver (:path "/srv/freezeman/frontend/ts"))))))
    (with-temp-buffer
      (delay-mode-hooks (js-mode))
      (let* ((freezeman-tsserver-path nil)
             (contact nil))
        (freezeman-tests--with-stubs
         (setq contact (freezeman-eglot-contact t)))
        (should-not (memq :initializationOptions contact))))))

(ert-deftest freezeman-tests-eglot-contact-tools-missing ()
  "If a tool is missing in `dev', the contact signals a `user-error'."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-tests--tools-status 1))
    (with-temp-buffer
      (delay-mode-hooks (python-mode))
      (should-error (freezeman-tests--with-stubs (freezeman-eglot-contact t))
                    :type 'user-error))))

(ert-deftest freezeman-tests-install-tools ()
  "npm runs in `dev' as a process, and Emacs does not wait for it."
  (let* ((freezeman-project-root "/srv/freezeman")
         (display-buffer-alist '((".*" display-buffer-no-window)))
         (calls (freezeman-tests--with-stubs (freezeman-install-tools)))
         (processes (freezeman-tests--calls-of 'make-process calls))
         (process-count (length processes))
         (arguments (cdar processes))
         (command (plist-get arguments :command))
         (words (butlast command))
         (tail (last command))
         (script (car tail))
         (npm-regexp (regexp-quote
                      "npm i -g --prefix /opt/lsp basedpyright typescript-language-server")))
    (should (= process-count 1))
    (should (equal words
                   '("podman-compose"
                     "-f" "/srv/freezeman/oci/compose.base.yaml"
                     "-f" "/srv/freezeman/oci/compose.dev.yaml"
                     "exec" "-T" "dev" "sh" "-c")))
    (should (string-match-p npm-regexp script))
    (should (eq (plist-get arguments :sentinel)
                #'freezeman--install-tools-sentinel)))
  (kill-buffer "*freezeman install tools*"))

(ert-deftest freezeman-tests-install-tools-script ()
  "The script picks eslint_d 14 if Node is older than 22."
  (skip-unless (executable-find "sh"))
  (let* ((freezeman-project-root "/srv/freezeman")
         (display-buffer-alist '((".*" display-buffer-no-window)))
         (calls (freezeman-tests--with-stubs (freezeman-install-tools)))
         (processes (freezeman-tests--calls-of 'make-process calls))
         (arguments (cdar processes))
         (command (plist-get arguments :command))
         (tail (last command))
         (script (car tail))
         (dir (make-temp-file "freezeman-tests-install-" t))
         (shell (executable-find "sh"))
         ;; PATH has only the fake node and npm.
         (path-entry (concat "PATH=" dir))
         (process-environment (cons path-entry process-environment)))
    (unwind-protect
        (pcase-dolist (`(,major . ,eslint-d) '(("20" . "eslint_d@14")
                                               ("22" . "eslint_d")))
          ;; The fake node prints the major version.  The fake npm
          ;; prints its arguments.
          (let ((node (file-name-concat dir "node"))
                (npm (file-name-concat dir "npm")))
            (with-temp-file node
              (insert "#!" shell "\necho " major "\n"))
            (with-temp-file npm
              (insert "#!" shell "\necho \"$*\"\n"))
            (set-file-modes node #o755)
            (set-file-modes npm #o755))
          (with-temp-buffer
            (call-process shell nil t nil "-c" script)
            (let ((output (buffer-string))
                  (expected (concat "i -g --prefix /opt/lsp basedpyright"
                                    " typescript-language-server "
                                    eslint-d "\n")))
              (should (equal output expected)))))
      (delete-directory dir t)))
  (kill-buffer "*freezeman install tools*"))

(ert-deftest freezeman-tests-eglot-setup ()
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root nil)
          (eglot-server-programs '((foo-mode "foo"))))
      ;; File in the checkout: a local entry for the major mode.
      (with-temp-buffer
        (setq buffer-file-name (file-name-concat root "backend" "a.py"))
        (setq major-mode 'python-ts-mode)
        (freezeman-eglot-setup)
        (should (local-variable-p 'eglot-server-programs))
        (should (equal eglot-server-programs
                       '((python-ts-mode . freezeman-eglot-contact)
                         (foo-mode "foo"))))
        (setq buffer-file-name nil))
      ;; File outside any checkout.
      (with-temp-buffer
        (setq buffer-file-name (file-name-concat temporary-file-directory "a.py"))
        (let ((default-directory temporary-file-directory))
          (cl-letf (((symbol-function 'project-current) #'ignore))
            (freezeman-eglot-setup)))
        (should-not (local-variable-p 'eglot-server-programs))
        (setq buffer-file-name nil)))))

(ert-deftest freezeman-tests-eglot-setup-outside-option-root ()
  "With `freezeman-project-root' set, a file outside it is left alone."
  (let ((freezeman-project-root "/srv/freezeman")
        (eglot-server-programs nil))
    (with-temp-buffer
      (setq buffer-file-name "/home/me/other/a.py")
      (freezeman-eglot-setup)
      (should-not (local-variable-p 'eglot-server-programs))
      (setq buffer-file-name nil))))

(ert-deftest freezeman-tests-flymake-eslint-setup ()
  "The backend is added only to an Eglot JavaScript buffer of a checkout."
  (require 'js)
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root nil)
          (file (file-name-concat root "frontend" "a.js")))
      (cl-letf (((symbol-function 'eglot-managed-p) (lambda () t)))
        ;; JavaScript file in the checkout.
        (with-temp-buffer
          (delay-mode-hooks (js-mode))
          (setq buffer-file-name file)
          (should (freezeman-flymake-eslint-setup))
          (should (memq #'freezeman-flymake-eslint
                        flymake-diagnostic-functions))
          (should (local-variable-p 'flymake-diagnostic-functions))
          (setq buffer-file-name nil))
        ;; Python file in the checkout.
        (with-temp-buffer
          (setq buffer-file-name (file-name-concat root "backend" "a.py"))
          (setq major-mode 'python-ts-mode)
          (should-not (freezeman-flymake-eslint-setup))
          (setq buffer-file-name nil))
        ;; JavaScript file outside any checkout.
        (with-temp-buffer
          (delay-mode-hooks (js-mode))
          (setq buffer-file-name (file-name-concat temporary-file-directory
                                                   "a.js"))
          (let ((default-directory temporary-file-directory))
            (cl-letf (((symbol-function 'project-current) #'ignore))
              (should-not (freezeman-flymake-eslint-setup))))
          (should-not (memq #'freezeman-flymake-eslint
                            flymake-diagnostic-functions))
          (setq buffer-file-name nil)))
      ;; Eglot does not manage the buffer.
      (cl-letf (((symbol-function 'eglot-managed-p) #'ignore))
        (with-temp-buffer
          (delay-mode-hooks (js-mode))
          (setq buffer-file-name file)
          (should-not (freezeman-flymake-eslint-setup))
          (setq buffer-file-name nil))))))

(defconst freezeman-tests--eslint-output
  (json-serialize
   [(:filePath "/x/a.js"
     :messages [(:ruleId "no-unused-vars" :severity 2
                 :message "'a' is unused." :line 1 :column 7
                 :endLine 1 :endColumn 8)
                (:ruleId :null :severity 1
                 :message "Parsing note." :line 2 :column 1)
                (:ruleId :null :severity 1
                 :message "File ignored." :fatal :false)])])
  "JSON output of eslint_d with an error, a warning and a file message.")

(defun freezeman-tests--run-eslint (lisp)
  "Run `freezeman-flymake-eslint' with a fake eslint_d.
The fake is Emacs in batch mode that evaluates the form LISP.  Return
a list (COMMAND REPORT BUFFER-TEXT): the command of the real
process, the arguments of the call of the report function, and the
text of the checked buffer."
  (freezeman-tests--with-checkout t
    (let* ((freezeman-project-root nil)
           (frontend (file-name-concat root "frontend"))
           (file (file-name-concat frontend "src" "a.js"))
           (emacs (expand-file-name invocation-name invocation-directory))
           (fake (list emacs "-Q" "--batch" "--eval" (prin1-to-string lisp)))
           (real-make-process (symbol-function 'make-process))
           (command nil)
           (report nil))
      (make-directory (file-name-directory file) t)
      (with-temp-file (file-name-concat frontend "package.json")
        (insert "{}\n"))
      (with-temp-buffer
        (insert "const a = 1;\nfoo();\n")
        (setq buffer-file-name file)
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq command (plist-get args :command))
                     (apply real-make-process
                            (plist-put args :command fake)))))
          (freezeman-flymake-eslint
           (lambda (&rest args) (setq report args)))
          (with-timeout (30 (error "No report from the fake eslint_d"))
            (while (not report)
              (accept-process-output nil 0.1))))
        (let ((text (buffer-string)))
          (setq buffer-file-name nil)
          (list command report text root))))))

(ert-deftest freezeman-tests-flymake-eslint-command ()
  "eslint_d runs in `dev', in the directory of package.json."
  (let* ((lisp `(progn (princ ,freezeman-tests--eslint-output)
                       (kill-emacs 0)))
         (run (freezeman-tests--run-eslint lisp))
         (command (nth 0 run))
         (root (nth 3 run))
         (expected-root (directory-file-name (expand-file-name root)))
         (frontend (file-name-concat expected-root "frontend"))
         (file (file-name-concat frontend "src" "a.js")))
    (should (equal (seq-drop command 5)
                   (list "exec" "-T" "--workdir" frontend "dev"
                         "eslint_d" "--stdin" "--stdin-filename" file
                         "--format" "json")))
    (should (equal (car command) "podman-compose"))))

(ert-deftest freezeman-tests-flymake-eslint-diagnostics ()
  "Exit status 1 with JSON gives one diagnostic per message with a line."
  (let* ((lisp `(progn (princ ,freezeman-tests--eslint-output)
                       (kill-emacs 1)))
         (run (freezeman-tests--run-eslint lisp))
         (report (nth 1 run))
         (diagnostics (car report)))
    (should (= (length report) 1))
    (should (= (length diagnostics) 2))
    (let ((error-diagnostic (nth 0 diagnostics))
          (warning-diagnostic (nth 1 diagnostics)))
      (should (eq (flymake-diagnostic-type error-diagnostic) :error))
      (should (equal (flymake-diagnostic-text error-diagnostic)
                     "'a' is unused. [no-unused-vars]"))
      ;; Column 7 to 8 of line 1 is "a".
      (should (= (flymake-diagnostic-beg error-diagnostic) 7))
      (should (= (flymake-diagnostic-end error-diagnostic) 8))
      (should (eq (flymake-diagnostic-type warning-diagnostic) :warning))
      (should (equal (flymake-diagnostic-text warning-diagnostic)
                     "Parsing note."))
      ;; Line 2 starts at position 14.
      (should (= (flymake-diagnostic-beg warning-diagnostic) 14)))))

(ert-deftest freezeman-tests-flymake-eslint-failure ()
  "Exit status 2 makes the backend panic with the stderr text."
  (let* ((lisp '(progn (message "eslint_d: not found")
                       (kill-emacs 2)))
         (run (freezeman-tests--run-eslint lisp))
         (report (nth 1 run)))
    (should (eq (nth 0 report) :panic))
    (should (string-match-p "(2): eslint_d: not found"
                            (plist-get (cdr report) :explanation)))))

;;;; Podman menu

(defconst freezeman-podman-tests--compose-dev
  '("-f" "/srv/freezeman/oci/compose.base.yaml"
    "-f" "/srv/freezeman/oci/compose.dev.yaml"
    "-f" "/x/compose.emacs.yaml")
  "Compose arguments of the dev stack in the tests.")

(defconst freezeman-podman-tests--compose-prod
  '("-f" "/srv/freezeman/oci/compose.base.yaml"
    "-f" "/srv/freezeman/oci/compose.prod.yaml")
  "Compose arguments of the prod stack in the tests.")

(defun freezeman-podman-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*freezeman-podman events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun freezeman-podman-tests--events-text (name)
  "Return the text of the events buffer for the checkout directory NAME."
  (let* ((buffer-name (format "*freezeman-podman events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro freezeman-podman-tests--dry (&rest body)
  "Run BODY in a dry run of the dev stack in /srv/freezeman/."
  (declare (indent 0))
  `(let ((freezeman-project-root "/srv/freezeman/")
         (freezeman-compose-extra-files '("/x/compose.emacs.yaml"))
         (freezeman-podman-stack 'dev)
         (freezeman-podman-dry-run t))
     (freezeman-podman-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (freezeman-podman-tests--kill-events-buffers)))))

(defun freezeman-podman-tests--compose (stack &rest words)
  "Return the words of podman-compose for STACK followed by WORDS."
  (let ((files (if (eq stack 'prod)
                   freezeman-podman-tests--compose-prod
                 freezeman-podman-tests--compose-dev)))
    (append '("podman-compose") files words)))

(ert-deftest freezeman-podman-tests-compose-up ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-up '("-d") '("db"))
                   (freezeman-podman-tests--compose 'dev "up" "-d" "db")))
    (should (equal (freezeman-podman-up '("-d" "--no-recreate") nil)
                   (freezeman-podman-tests--compose
                    'dev "up" "-d" "--no-recreate")))))

(ert-deftest freezeman-podman-tests-prod-stack ()
  "The prod stack has no compose.emacs.yaml and has its own services."
  (freezeman-podman-tests--dry
    (let ((freezeman-podman-stack 'prod))
      (should (equal (freezeman-podman-up '("-d") nil)
                     (freezeman-podman-tests--compose 'prod "up" "-d")))
      (should (equal (freezeman-podman--services) '("db" "backend" "web"))))
    (should (equal (freezeman-podman--services) '("db" "dev")))))

(ert-deftest freezeman-podman-tests-toggle-stack ()
  (let ((freezeman-podman-stack 'dev))
    (freezeman-podman-toggle-stack)
    (should (eq freezeman-podman-stack 'prod))
    (should (string-match-p "prod" (freezeman-podman--stack-description)))
    (freezeman-podman-toggle-stack)
    (should (eq freezeman-podman-stack 'dev))))

(ert-deftest freezeman-tests-menu ()
  "Each key of `freezeman', and the new keys of `freezeman-podman', run
their command."
  (pcase-dolist (`(,menu ,key ,expected)
                 '((freezeman "r" freezeman-manage-runserver)
                   (freezeman "n" freezeman-npm-start)
                   (freezeman "s" freezeman-manage-shell)
                   (freezeman "i" freezeman-install-tools)
                   (freezeman "p" freezeman-podman)
                   (freezeman "E" freezeman-podman-events-buffer)
                   (freezeman-podman "t" freezeman-podman-dev-shell)))
    ;; The layout format changes between transient versions: a list or
    ;; a vector, with the properties at different places.
    (let* ((suffix (transient-get-suffix menu key))
           (spec (if (vectorp suffix) (append suffix nil) suffix))
           (words (flatten-tree spec))
           (command (cadr (memq :command words))))
      (should (eq command expected)))))

(ert-deftest freezeman-tests-dev-container ()
  "The name comes from the labels of the project and of `dev'."
  (let* ((freezeman-project-root "/srv/freezeman")
         (freezeman-tests--ps-output "freezeman_dev_1\n")
         (name nil)
         (calls (freezeman-tests--with-stubs
                 (setq name (freezeman--dev-container "/srv/freezeman/"))))
         (ps (car (freezeman-tests--calls-of 'call-process calls))))
    (should (equal name "freezeman_dev_1"))
    (should (member "label=io.podman.compose.project=freezeman" ps))
    (should (member "label=com.docker.compose.service=dev" ps)))
  (let ((freezeman-tests--ps-output ""))
    (should-error (freezeman-tests--with-stubs
                   (freezeman--dev-container "/srv/freezeman/"))
                  :type 'user-error)))

(ert-deftest freezeman-tests-dev-shell ()
  "The shell runs bash in the root of the checkout in `dev'."
  (let ((freezeman-project-root "/srv/freezeman")
        (shell-calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'freezeman--dev-container)
                   (lambda (_root) "freezeman_dev_1"))
                  ((symbol-function 'shell)
                   (lambda (buffer program)
                     (let ((directory (buffer-local-value 'default-directory
                                                          buffer)))
                       (push (list (buffer-name buffer) program directory)
                             shell-calls)))))
          (freezeman-tests--with-stubs (freezeman-podman-dev-shell))
          (should (equal shell-calls
                         '(("*freezeman dev shell*" "/bin/bash"
                            "/podman:freezeman_dev_1:/srv/freezeman/")))))
      (freezeman--kill-buffer "*freezeman dev shell*"))))

(ert-deftest freezeman-podman-tests-compose-commands ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-down)
                   (freezeman-podman-tests--compose 'dev "down")))
    (should (equal (freezeman-podman-stop '("dev"))
                   (freezeman-podman-tests--compose 'dev "stop" "dev")))
    (should (equal (freezeman-podman-build '("--pull" "--no-cache") '("db"))
                   (freezeman-podman-tests--compose
                    'dev "build" "--pull" "--no-cache" "db")))
    (should (equal (freezeman-podman-ps)
                   (freezeman-podman-tests--compose 'dev "ps")))
    (should (equal (freezeman-podman-logs '("-f" "-n") '("db" "dev"))
                   (freezeman-podman-tests--compose
                    'dev "logs" "-f" "-n" "db" "dev")))))

(ert-deftest freezeman-podman-tests-exec-and-run ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-exec '("-T") "db" "psql -U \"a b\"")
                   (freezeman-podman-tests--compose
                    'dev "exec" "-T" "db" "psql" "-U" "a b")))
    (should (equal (freezeman-podman-exec nil "dev" "bash")
                   (freezeman-podman-tests--compose
                    'dev "exec" "dev" "bash")))
    (should (equal (freezeman-podman-run '("--rm" "--no-deps") "dev" "ls")
                   (freezeman-podman-tests--compose
                    'dev "run" "--rm" "--no-deps" "dev" "ls")))))

(ert-deftest freezeman-podman-tests-podman-commands ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-containers) '("podman" "ps" "-a")))
    (should (equal (freezeman-podman-images) '("podman" "images")))
    (should (equal (freezeman-podman-volumes) '("podman" "volume" "ls")))
    (should (equal (freezeman-podman-remove-db-volume)
                   '("podman" "volume" "rm" "freezeman_pgdata")))
    (should (equal (freezeman-podman-inspect-log-config "freezeman_db_1")
                   '("podman" "inspect" "--format"
                     "{{.HostConfig.LogConfig}}" "freezeman_db_1")))
    (should (equal (freezeman-podman-cgroup-manager)
                   '("podman" "info" "--format"
                     "{{.Host.CgroupManager}}")))))

(defun freezeman-podman-tests--stub-ps (names stderr-text calls)
  "Return a function to stub `call-process' of podman ps.
The function writes NAMES, one on each line, as output and STDERR-TEXT
as standard error.  It saves the standard error file name and the
program arguments in the cons CALLS, as (FILE . ARGS)."
  (lambda (_program _infile destination _display &rest args)
    (let ((stderr-file (cadr destination)))
      (setcar calls stderr-file)
      (setcdr calls args)
      (insert (mapconcat (lambda (name) (concat name "\n")) names ""))
      (with-temp-file stderr-file
        (insert stderr-text))
      0)))

(defmacro freezeman-podman-tests--with-ps (names stderr-text calls &rest body)
  "Run BODY with `call-process' stubbed as in `freezeman-podman-tests--stub-ps'."
  (declare (indent 3))
  `(let ((stub (freezeman-podman-tests--stub-ps ,names ,stderr-text ,calls)))
     (cl-letf (((symbol-function 'call-process) stub)
               ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
       ,@body)))

(ert-deftest freezeman-podman-tests-color-logs ()
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps '("a_db_1" "a_dev_1") "" calls
        (should (equal (freezeman-podman-color-logs '("a_db_1" "a_dev_1"))
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_dev_1")))
        ;; The selected containers need no lookup.
        (should-not (car calls))
        (should (equal (freezeman-podman-color-logs nil)
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_dev_1")))
        (should (equal (cdr calls)
                       '("ps" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=freezeman")))))))

(ert-deftest freezeman-podman-tests-color-logs-none-running ()
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps nil "" calls
        (should-error (freezeman-podman-color-logs nil) :type 'user-error)))))

(ert-deftest freezeman-podman-tests-restore-steps ()
  (freezeman-podman-tests--dry
    (let* ((steps (freezeman-podman-restore "/b/prod.pgsql.gz" t t))
           (words (mapcar (lambda (step) (plist-get step :words)) steps))
           (compose (freezeman-podman-tests--compose 'dev)))
      (should (= (length steps) 8))
      (should (equal (nth 0 words) (append compose '("down"))))
      (should (equal (nth 1 words)
                     '("podman" "volume" "rm" "freezeman_pgdata")))
      (should (equal (nth 2 words) (append compose '("up" "-d" "db"))))
      (should (equal (nth 3 words)
                     (append compose '("exec" "-T" "db" "pg_isready"
                                       "-h" "127.0.0.1" "-U" "postgres"
                                       "-d" "fms"))))
      (should (= (plist-get (nth 3 steps) :retry) 60))
      (should (equal (plist-get (nth 4 steps) :stdin-file) "/b/prod.pgsql.gz"))
      (should (equal (butlast (nth 4 words) 1)
                     (append compose '("exec" "-T" "db" "sh" "-c"))))
      (should (string-match-p "^gunzip -c | grep -vE .* | psql -U postgres"
                              (car (last (nth 4 words)))))
      (should (equal (nth 5 words) (append compose '("up" "-d"))))
      (should (string-match-p "manage.py migrate"
                              (car (last (nth 6 words)))))
      (should (string-match-p "ALTER ROLE .*FMS_DB_USER.*FMS_DB_PASSWORD"
                              (car (last (nth 7 words))))))))

(ert-deftest freezeman-podman-tests-restore-switches ()
  (freezeman-podman-tests--dry
    (should (= (length (freezeman-podman-restore "/b/x.pgsql.gz" nil nil)) 6))
    (let* ((steps (freezeman-podman-restore "/b/x.pgsql.gz" t nil))
           (last-words (plist-get (car (last steps)) :words)))
      (should (= (length steps) 7))
      (should (string-match-p "migrate" (car (last last-words)))))
    (let* ((steps (freezeman-podman-restore "/b/x.pgsql.gz" nil t))
           (last-words (plist-get (car (last steps)) :words)))
      (should (= (length steps) 7))
      (should (string-match-p "ALTER ROLE" (car (last last-words)))))))

(ert-deftest freezeman-podman-tests-restore-errors ()
  (freezeman-podman-tests--dry
    (let ((freezeman-podman-stack 'prod))
      (should-error (freezeman-podman-restore "/b/x.pgsql.gz" t t)
                    :type 'user-error))
    (should-error (freezeman-podman-restore nil t t) :type 'user-error)))

(ert-deftest freezeman-podman-tests-events-dry-run ()
  "Two dry runs make two entries with the quoted commands."
  (freezeman-podman-tests--dry
    (let ((freezeman-project-root "/srv/free man/"))
      (freezeman-podman-images)
      (freezeman-podman-up '("-d") '("db")))
    (let* ((text (freezeman-podman-tests--events-text "free man"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 2))
      (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
      (should (string-match-p "^podman images$" text))
      (should (string-match-p
               "^podman-compose -f /srv/free\\\\ man/oci/compose.base.yaml .* up -d db$"
               text)))))

(ert-deftest freezeman-podman-tests-events-two-checkouts ()
  (freezeman-podman-tests--dry
    (let ((freezeman-project-root "/srv/a/"))
      (freezeman-podman-images))
    (let ((freezeman-project-root "/srv/b/"))
      (freezeman-podman-volumes))
    (let ((a (freezeman-podman-tests--events-text "a"))
          (b (freezeman-podman-tests--events-text "b")))
      (should (string-match-p "podman images" a))
      (should-not (string-match-p "volume" a))
      (should (string-match-p "podman volume ls" b))
      (should-not (string-match-p "images" b)))
    (with-current-buffer "*freezeman-podman events: a*"
      (should (derived-mode-p 'freezeman-podman-events-mode))
      (should buffer-read-only))))

(ert-deftest freezeman-podman-tests-events-restore-steps ()
  "A dry run of the restore logs each step."
  (freezeman-podman-tests--dry
    (freezeman-podman-restore "/b/x.pgsql.gz" t t)
    (let* ((text (freezeman-podman-tests--events-text "freezeman"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 8))
      (should (string-match-p "restore step 1/8" text))
      (should (string-match-p "restore step 8/8" text)))))

(ert-deftest freezeman-podman-tests-stderr-filter ()
  "The filter logs the standard error and shows it in the command buffer."
  (freezeman-podman-tests--dry
    (let* ((command-buffer (generate-new-buffer " *fp-test-command*"))
           (target (make-pipe-process :name "fp-test-target"
                                      :buffer command-buffer :noquery t))
           (stderr (make-pipe-process :name "fp-test-stderr" :noquery t)))
      (unwind-protect
          (progn
            (with-current-buffer command-buffer
              (comint-mode)
              (set-marker (process-mark target) (point-max)))
            (process-put stderr 'freezeman-podman-root "/srv/freezeman/")
            (process-put stderr 'freezeman-podman-short "podman-compose up -d x")
            (process-put stderr 'freezeman-podman-target target)
            (freezeman-podman--stderr-filter stderr "no such service: x\n")
            (let ((events (freezeman-podman-tests--events-text "freezeman"))
                  (shown (with-current-buffer command-buffer (buffer-string))))
              (should (string-match-p
                       "^\\[stderr\\] [0-9:.]+ podman-compose up -d x\nno such service: x\n"
                       events))
              (should (string-match-p "no such service: x" shown))))
        (delete-process stderr)
        (delete-process target)
        (kill-buffer command-buffer)))))

(ert-deftest freezeman-podman-tests-sync-stderr ()
  "A lookup logs its standard error and deletes the temporary file."
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps '("a_db_1") "Error: boom\n" calls
        (should (equal (freezeman-podman--project-containers "/srv/freezeman/")
                       '("a_db_1")))
        (should-not (file-exists-p (car calls)))
        (let ((events (freezeman-podman-tests--events-text "freezeman")))
          (should (string-match-p "^\\[sync\\] [0-9:.]+ podman ps .*(exit 0)\na_db_1\n"
                                  events))
          (should (string-match-p "^\\[stderr\\] [0-9:.]+ podman ps .*\nError: boom\n"
                                  events)))))))

(ert-deftest freezeman-podman-tests-sync-no-stderr ()
  "An empty standard error makes no [stderr] entry."
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps '("a_db_1") "" calls
        (freezeman-podman--project-containers "/srv/freezeman/")
        (let ((events (freezeman-podman-tests--events-text "freezeman")))
          (should-not (string-match-p "\\[stderr\\]" events)))))))

;;;; Podman utilities in the commands of freezeman

(ert-deftest freezeman-tests-ensure-dev-logs ()
  "The lookup and the start of `dev' are entries in the events buffer."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-tests--ps-output ""))
    (freezeman-tests--with-stubs (freezeman--ensure-dev "/srv/freezeman/"))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* ps --format .*(exit 0)$"
                              events))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* up -d --no-recreate dev (exit 0)$"
                              events)))))

(ert-deftest freezeman-tests-check-tools-logs ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (freezeman-tests--with-stubs (freezeman--check-tools "/srv/freezeman/"))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* exec -T dev sh -c command.*(exit 0)$"
                              events)))))

(ert-deftest freezeman-tests-eglot-contact-logs ()
  "The contact that Eglot gets is an `eglot' entry."
  (let ((freezeman-project-root "/srv/freezeman"))
    (with-temp-buffer
      (delay-mode-hooks (python-ts-mode))
      (freezeman-tests--with-stubs (freezeman-eglot-contact t)))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[eglot\\] [0-9:.]+ (dev) /srv/freezeman/\n"
                              events))
      (should (string-match-p "^podman-compose -f .* exec -T dev basedpyright-langserver --stdio$"
                              events)))))

(ert-deftest freezeman-tests-install-tools-spawn ()
  "The install runs without a pty, with its standard error in a pipe."
  (let* ((freezeman-project-root "/srv/freezeman")
         (display-buffer-alist '((".*" display-buffer-no-window)))
         (calls (freezeman-tests--with-stubs (freezeman-install-tools)))
         (processes (freezeman-tests--calls-of 'make-process calls))
         (arguments (cdar processes)))
    (should (eq (plist-get arguments :connection-type) 'pipe))
    (should (processp (plist-get arguments :stderr)))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[start\\] [0-9:.]+ (dev) /srv/freezeman/\n"
                              events))
      (should (string-match-p "Output in \\*freezeman install tools\\*" events))))
  (kill-buffer "*freezeman install tools*"))

(ert-deftest freezeman-tests-finish-quiet ()
  "A quiet process gets no status line in its buffer."
  (skip-unless (executable-find "sh"))
  (freezeman-podman-tests--dry
    (dolist (quiet '(t nil))
      (let* ((buffer (generate-new-buffer " *freezeman-tests-finish*"))
             (process (freezeman-podman--spawn
                       "/srv/freezeman/" '("sh" "-c" "exit 0") buffer
                       :type 'pipe :filter nil :quiet quiet
                       ;; Without a sentinel, Emacs adds its own line.
                       :sentinel #'ignore)))
        (unwind-protect
            (progn
              (while (process-live-p process)
                (accept-process-output process 0.1))
              (should (eql (freezeman-podman--finish process) 0))
              (with-current-buffer buffer
                (if quiet
                    (should (string-empty-p (buffer-string)))
                  (should (string-match-p "Process finished"
                                          (buffer-string))))))
          (kill-buffer buffer))))))

(ert-deftest freezeman-tests-finish-quiet-log ()
  "A quiet process is logged only if it exits with a status other than 0 or 1."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,code . ,logged) '((0 . nil) (1 . nil) (2 . t)))
    (freezeman-podman-tests--dry
      (let* ((buffer (generate-new-buffer " *freezeman-tests-finish*"))
             (script (format "exit %d" code))
             (process (freezeman-podman--spawn
                       "/srv/freezeman/" (list "sh" "-c" script) buffer
                       :type 'pipe :filter nil :quiet t :sentinel #'ignore)))
        (unwind-protect
            (progn
              (while (process-live-p process)
                (accept-process-output process 0.1))
              (freezeman-podman--finish process)
              ;; With no entry, the events buffer does not exist.
              (if logged
                  (let ((events (freezeman-podman-tests--events-text "freezeman"))
                        (entry (format "^\\[exit %d\\] " code)))
                    (should (string-match-p entry events)))
                (should-not (get-buffer "*freezeman-podman events: freezeman*"))))
          (kill-buffer buffer))))))

(ert-deftest freezeman-tests-send-chunk ()
  "The backup goes to the process in chunks, then the standard input closes."
  (let* ((file (make-temp-file "freezeman-tests-backup"))
         (freezeman-podman--chunk-size 4)
         (sent nil)
         (eof 0)
         (timers nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert "abcdefghij"))
          (cl-letf (((symbol-function 'process-live-p) (lambda (_p) t))
                    ((symbol-function 'process-send-string)
                     (lambda (_p string) (push string sent)))
                    ((symbol-function 'process-send-eof)
                     (lambda (_p) (setq eof (1+ eof))))
                    ;; Run the timers in order, with no wait.
                    ((symbol-function 'run-at-time)
                     (lambda (_time _repeat function &rest args)
                       (setq timers (append timers (list (cons function args)))))))
            (freezeman-podman--send-chunk 'process file 0)
            (while timers
              (let ((timer (pop timers)))
                (apply (car timer) (cdr timer)))))
          (should (equal (nreverse sent) '("abcd" "efgh" "ij")))
          (should (= eof 1)))
      (delete-file file))))

(ert-deftest freezeman-tests-stderr-buffer ()
  "With a stderr buffer, the filter adds the text there and not to the command buffer."
  (freezeman-podman-tests--dry
    (let* ((stderr-buffer (generate-new-buffer " *freezeman-tests-stderr*"))
           (command-buffer (generate-new-buffer " *freezeman-tests-command*"))
           (target (make-pipe-process :name "freezeman-tests-target"
                                      :buffer command-buffer :noquery t))
           (stderr (make-pipe-process :name "freezeman-tests-stderr"
                                      :noquery t)))
      (unwind-protect
          (progn
            (process-put stderr 'freezeman-podman-root "/srv/freezeman/")
            (process-put stderr 'freezeman-podman-short "eslint_d")
            (process-put stderr 'freezeman-podman-target target)
            (process-put stderr 'freezeman-podman-stderr-buffer stderr-buffer)
            (freezeman-podman--stderr-filter stderr "bad config\n")
            (should (equal (with-current-buffer stderr-buffer (buffer-string))
                           "bad config\n"))
            (should (string-empty-p
                     (with-current-buffer command-buffer (buffer-string))))
            (let ((events (freezeman-podman-tests--events-text "freezeman")))
              (should (string-match-p "^\\[stderr\\] [0-9:.]+ eslint_d\nbad config\n"
                                      events))))
        (delete-process stderr)
        (delete-process target)
        (kill-buffer stderr-buffer)
        (kill-buffer command-buffer)))))

;;; freezeman-tests.el ends here
