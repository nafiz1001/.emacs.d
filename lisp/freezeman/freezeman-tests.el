;;; freezeman-tests.el --- Tests for freezeman.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch --eval '(setq treesit-extra-load-path (list (expand-file-name "var/treesit")))' -L lisp/podman-lib -L lisp/podman-menu -L lisp/freezeman -l lisp/freezeman/freezeman-tests.el -f ert-run-tests-batch-and-exit
;;
;; no-littering in init.el installs the tree-sitter grammars in
;; var/treesit.  -Q does not load it, so the command gives the path.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'freezeman)
;; freezeman-podman-db-psql loads sql.  Loaded inside a test, sql would
;; replace the stub of `sql-postgres'.
(require 'sql)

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

(defvar freezeman-tests--mount-status 0
  "Exit status of the stubbed check for the checkout in `dev'.")

(defvar freezeman-tests--debugpy-status 0
  "Exit status of the stubbed check for debugpy in `dev'.")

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
`freezeman-tests--up-status' for \"up\",
`freezeman-tests--tools-status' for the check of the tools,
`freezeman-tests--debugpy-status' for the check of debugpy and
`freezeman-tests--mount-status' for the check of the checkout.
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
                   ((member "import debugpy.adapter" args)
                    freezeman-tests--debugpy-status)
                   ((member "test" args) freezeman-tests--mount-status)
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
           (when (string-match-p "\\`\\(?:freezeman-tests-process\\|podman-lib-stderr\\)"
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

(ert-deftest freezeman-tests-stack-files ()
  "The extra files follow the files of the checkout, in order.
A relative extra file is relative to the root."
  (let ((base '("/srv/freezeman/oci/compose.prod.yaml"
                "/srv/freezeman/oci/compose.dev.yaml")))
    (let ((stack (freezeman--dev-stack "/srv/freezeman/" nil)))
      (should (equal (podman-lib-stack-files stack) base))
      (should (equal (podman-lib-stack-workdir stack) "/srv/freezeman/"))
      (should (equal (podman-lib-stack-project stack) "freezeman")))
    (let ((stack (freezeman--dev-stack "/srv/freezeman/"
                                       '("/opt/a.yaml" "oci/b.yaml"))))
      (should (equal (podman-lib-stack-files stack)
                     (append base '("/opt/a.yaml"
                                    "/srv/freezeman/oci/b.yaml")))))))

(ert-deftest freezeman-tests-current-stacks ()
  "The Controller gives the options to the Model."
  (let* ((freezeman-compose-extra-files '("/opt/a.yaml"))
         (dev (freezeman--current-dev-stack "/srv/freezeman/")))
    (should (member "/opt/a.yaml" (podman-lib-stack-files dev)))))

(ert-deftest freezeman-tests-model-menu-spec ()
  "The spec is a valid project.  The stacks have the files of Freezeman."
  (let* ((spec (freezeman--menu-spec '("/x.yaml" "oci/b.yaml")))
         (project (podman-menu-make-project spec "/srv/freezeman/"))
         (dev (podman-menu-project-entry project 'dev))
         (prod (podman-menu-project-entry project 'prod)))
    (should (podman-menu-project-spec-p spec))
    (should (equal (mapcar #'podman-menu-entry-name
                           (podman-menu-project-entries project))
                   '(dev prod)))
    (should (equal (podman-menu-project-name project) "freezeman"))
    (should (equal (podman-lib-stack-files
                    (podman-menu-entry-stack dev))
                   '("/srv/freezeman/oci/compose.prod.yaml"
                     "/srv/freezeman/oci/compose.dev.yaml"
                     "/x.yaml" "/srv/freezeman/oci/b.yaml")))
    ;; The dev stack of the Model has the same files.
    (should (equal (podman-lib-stack-files
                    (podman-menu-entry-stack dev))
                   (podman-lib-stack-files
                    (freezeman--dev-stack "/srv/freezeman/"
                                          '("/x.yaml" "oci/b.yaml")))))
    ;; The prod stack has no extra file.
    (should (equal (podman-lib-stack-files
                    (podman-menu-entry-stack prod))
                   '("/srv/freezeman/oci/compose.prod.yaml")))
    (should (equal (podman-lib-stack-project
                    (podman-menu-entry-stack prod))
                   "freezeman"))
    (should (equal (podman-menu-entry-service dev) "dev"))
    (should (equal (podman-menu-entry-command dev) "bash"))
    (should (equal (podman-menu-entry-service prod) "backend"))
    (should (equal (podman-menu-entry-command prod) "sh"))))

(defun freezeman-tests--model-stack ()
  "Return a dev stack in /srv/freezeman/ with no extra file."
  (freezeman--dev-stack "/srv/freezeman/" nil))

(ert-deftest freezeman-tests-model-commands ()
  "The builders return the words of each command, and run nothing."
  (let* ((stack (freezeman-tests--model-stack))
         (head '("podman-compose"
                 "-f" "/srv/freezeman/oci/compose.prod.yaml"
                 "-f" "/srv/freezeman/oci/compose.dev.yaml")))
    (should (equal (podman-lib-command-words
                    (freezeman--mount-check-command stack "/srv/freezeman/"))
                   (append head '("exec" "-T" "dev" "test" "-d"
                                  "/srv/freezeman/"))))
    (should (equal (butlast (podman-lib-command-words
                             (freezeman--tools-check-command stack)))
                   (append head '("exec" "-T" "dev" "sh" "-c"))))
    (should (equal (podman-lib-command-words
                    (freezeman--runserver-command stack))
                   (append head '("exec" "-e"
                                  "PODMAN_LIB_ID=freezeman-runserver"
                                  "dev" "python" "backend/manage.py"
                                  "runserver" "127.0.0.1:8001"))))
    (should (equal (podman-lib-command-words
                    (freezeman--npm-start-command stack))
                   (append head (list "exec" "-e"
                                      "PODMAN_LIB_ID=freezeman-npm-start"
                                      "dev" "sh" "-c"
                                      freezeman--npm-start-script))))
    (should (equal (podman-lib-command-words
                    (freezeman--npm-ci-command stack))
                   (append head '("exec" "-e" "PODMAN_LIB_ID=freezeman-npm-ci"
                                  "-T" "dev" "npm" "--prefix"
                                  "frontend" "ci"))))
    (should (equal (butlast (podman-lib-command-words
                             (freezeman--django-shell-command stack)))
                   (append head '("exec" "-e"
                                  "PODMAN_LIB_ID=freezeman-django-shell"
                                  "dev" "sh" "-c"))))
    (should (equal (butlast (podman-lib-command-words
                             (freezeman--psql-command stack)))
                   (append head '("exec" "-e" "PODMAN_LIB_ID=freezeman-psql"
                                  "db" "sh" "-c"))))
    (should (string-match-p
             "exec psql --no-readline"
             (car (last (podman-lib-command-words
                         (freezeman--psql-command stack))))))
    (should (string-match-p
             "npm i -g --prefix /opt/lsp"
             (car (last (podman-lib-command-words
                         (freezeman--install-tools-command stack))))))
    (should (equal (podman-lib-command-words
                    (freezeman--language-server-command stack t))
                   (append head '("exec" "-e"
                                  "PODMAN_LIB_ID=freezeman-basedpyright"
                                  "-T" "dev"
                                  "basedpyright-langserver" "--stdio"))))
    (should (equal (podman-lib-command-words
                    (freezeman--language-server-command stack nil))
                   (append head '("exec" "-e"
                                  "PODMAN_LIB_ID=freezeman-typescript-language-server"
                                  "-T" "dev"
                                  "typescript-language-server" "--stdio"))))
    (should (equal (podman-lib-command-words
                    (freezeman--eslint-command stack "/srv/freezeman/frontend"
                                               "/f/a.js"))
                   (append head '("exec" "-T" "--workdir"
                                  "/srv/freezeman/frontend" "dev" "eslint_d"
                                  "--stdin" "--stdin-filename" "/f/a.js"
                                  "--format" "json"))))))

(ert-deftest freezeman-tests-model-eglot-contact-words ()
  (let ((words '("podman-compose" "exec")))
    (should (equal (freezeman--eglot-contact-words words t "/ts") words))
    (should (equal (freezeman--eglot-contact-words words nil nil) words))
    (should (equal (freezeman--eglot-contact-words words nil "/ts")
                   (append words '(:initializationOptions
                                   (:tsserver (:path "/ts"))))))
    (should (equal (freezeman--language-server t) "basedpyright-langserver"))
    (should (equal (freezeman--language-server nil)
                   "typescript-language-server"))))

(ert-deftest freezeman-tests-model-eslint-findings ()
  "A message with a line is a finding.  The type follows the severity."
  (let* ((results (json-parse-string freezeman-tests--eslint-output
                                     :object-type 'plist :array-type 'list
                                     :null-object nil :false-object nil))
         (findings (freezeman--eslint-findings results)))
    (should (= (length findings) 2))
    (should (equal (nth 0 findings)
                   '(:line 1 :column 7 :end-line 1 :end-column 8
                     :type :error :text "'a' is unused. [no-unused-vars]")))
    (should (equal (nth 1 findings)
                   '(:line 2 :column 1 :end-line nil :end-column nil
                     :type :warning :text "Parsing note.")))))

(ert-deftest freezeman-tests-model-eslint-outcome ()
  (let ((results '((:messages ((:line 3 :message "m" :severity 2))))))
    (should (eq (car (freezeman--eslint-outcome nil 0 results "")) :findings))
    (should (eq (car (freezeman--eslint-outcome nil 1 results "")) :findings))
    (should (equal (freezeman--eslint-outcome nil 2 nil " not found\n")
                   '(:panic "eslint_d in dev failed (2): not found")))
    (should (equal (freezeman--eslint-outcome t 15 nil "")
                   '(:panic "eslint_d in dev failed (15): ")))
    (should (freezeman--eslint-parsable-p nil 1))
    (should-not (freezeman--eslint-parsable-p t 0))
    (should-not (freezeman--eslint-parsable-p nil 2))))

(ert-deftest freezeman-tests-model-restore-steps ()
  "The restore steps have the retry, the stdin file and the optional steps."
  (let* ((stack (freezeman-tests--model-stack))
         (all (freezeman--restore-steps stack "/b/x.gz" t t))
         (plain (freezeman--restore-steps stack "/b/x.gz" nil nil)))
    (should (= (length all) 8))
    (should (= (length plain) 6))
    (should (= (podman-lib-step-retry (nth 3 all)) 60))
    (should (= (podman-lib-step-retry-delay (nth 3 all)) 2))
    (should (equal (podman-lib-step-stdin-file (nth 4 all)) "/b/x.gz"))
    (should (equal (podman-lib-command-words
                    (podman-lib-step-command (nth 1 all)))
                   '("podman" "volume" "rm" "freezeman_pgdata")))))

(ert-deftest freezeman-tests-view-text ()
  (should (equal (freezeman--stack-detail 'prod) "(prod)")))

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
                     "podman-compose -f /srv/freezeman/oci/compose.prod.yaml -f /srv/freezeman/oci/compose.dev.yaml exec -e PODMAN_LIB_ID\\=freezeman-runserver dev python backend/manage.py runserver 127.0.0.1\\:8001"
                     "python manage.py runserver"
                     "/srv/freezeman/")))))

(defvar freezeman-tests--log-hook-buffers nil
  "Buffers where `freezeman-tests--record-log-hook' ran, last first.")

(defun freezeman-tests--record-log-hook ()
  "Record the current buffer in `freezeman-tests--log-hook-buffers'."
  (push (current-buffer) freezeman-tests--log-hook-buffers))

(ert-deftest freezeman-tests-manage-runserver-log-hook ()
  "`freezeman-log-buffer-hook' runs in the buffer of the server."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-log-buffer-hook (list #'freezeman-tests--record-log-hook))
        (freezeman-tests--log-hook-buffers nil))
    (unwind-protect
        (progn
          (freezeman-tests--with-stubs
            (cl-letf (((symbol-function 'async-shell-command)
                       (lambda (_command buffer-name)
                         (get-buffer-create buffer-name))))
              (freezeman-manage-runserver)))
          (should (equal freezeman-tests--log-hook-buffers
                         (list (get-buffer freezeman--runserver-buffer)))))
      (freezeman--kill-buffer freezeman--runserver-buffer))))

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
               "\"podman-compose\" \"-f\" \"/srv/free man/oci/compose.prod.yaml\" \"-f\" \"/srv/free man/oci/compose.dev.yaml\" \"exec\" \"-e\" \"PODMAN_LIB_ID=freezeman-runserver\" \"dev\" \"python\" \"backend/manage.py\" \"runserver\" \"127.0.0.1:8001\"")))))

(ert-deftest freezeman-tests-npm-start-command ()
  (let* ((system-type 'gnu/linux)
         (freezeman-project-root "/srv/freezeman")
         (calls (freezeman-tests--with-stubs (freezeman-npm-start)))
         (script (shell-quote-argument freezeman--npm-start-script))
         (expected (concat "podman-compose -f /srv/freezeman/oci/compose.prod.yaml -f /srv/freezeman/oci/compose.dev.yaml exec -e PODMAN_LIB_ID\\=freezeman-npm-start dev sh -c "
                           script)))
    (should (equal (car (freezeman-tests--calls-of 'async-shell-command calls))
                   (list 'async-shell-command expected "npm start"
                         "/srv/freezeman/")))))

(ert-deftest freezeman-tests-npm-start-command-windows ()
  "cmd.exe gets the script as one argument with no inner double quote.
See `freezeman-tests-manage-runserver-command-windows' for the stubs."
  (cl-letf (((symbol-function 'w32-shell-dos-semantics) (lambda () t)))
    (let* ((freezeman-project-root "/srv/freezeman")
           (calls (freezeman-tests--with-stubs
                   (let ((system-type 'windows-nt))
                     (freezeman-npm-start))))
           (call (car (freezeman-tests--calls-of 'async-shell-command calls)))
           (command (nth 1 call))
           (script-argument (concat "\"" freezeman--npm-start-script "\""))
           (inner-quote (string-search "\"" freezeman--npm-start-script)))
      (should-not inner-quote)
      (should (string-suffix-p script-argument command)))))

(ert-deftest freezeman-tests-npm-start-script ()
  "The script runs npm ci only if the packages are not installed, and
npm start only if npm ci works."
  (skip-unless (executable-find "sh"))
  (let* ((dir (make-temp-file "freezeman-tests-npm-start-" t))
         (bin (file-name-concat dir "bin"))
         (modules (file-name-concat dir "frontend" "node_modules"))
         (lock (file-name-concat modules ".package-lock.json"))
         (npm (file-name-concat bin "npm"))
         (shell (executable-find "sh"))
         ;; PATH has only the fake npm.
         (path-entry (concat "PATH=" bin))
         (process-environment (cons path-entry process-environment))
         (default-directory (file-name-as-directory dir))
         (start "--prefix frontend start -- --host 0.0.0.0\n")
         (ci "--prefix frontend ci\n"))
    (unwind-protect
        (progn
          (make-directory bin)
          (make-directory modules t)
          ;; The empty volume: npm ci, then npm start.
          (pcase-dolist (`(,lock-exists ,ci-status ,expected)
                         `((nil 0 ,(concat ci start))
                           (nil 1 ,ci)
                           (t 0 ,start)))
            (if lock-exists
                (with-temp-file lock (insert "{}"))
              (when (file-exists-p lock)
                (delete-file lock)))
            ;; The fake npm prints its arguments.  Its ci exits with
            ;; CI-STATUS.
            (let ((status (number-to-string ci-status)))
              (with-temp-file npm
                (insert "#!" shell "\necho \"$*\"\n"
                        "[ \"$3\" = ci ] && exit " status "\nexit 0\n")))
            (set-file-modes npm #o755)
            (with-temp-buffer
              (call-process shell nil t nil "-c" freezeman--npm-start-script)
              (let ((output (buffer-string)))
                (should (equal output expected))))))
      (delete-directory dir t))))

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
                                 "podman-compose -f /srv/freezeman/oci/compose.prod.yaml -f /srv/freezeman/oci/compose.dev.yaml exec -e PODMAN_LIB_ID=freezeman-django-shell dev sh -c \"stty -echo && exec python backend/manage.py shell\""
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
    ;; ps, then the check of the checkout.
    (should (= (length processes) 2))
    (should (member "ps" (car processes)))
    (should (equal (last (nth 1 processes) 5)
                   '("-T" "dev" "test" "-d" "/srv/freezeman/")))))

(ert-deftest freezeman-tests-dev-running-first-label ()
  "The service label can be the first label."
  (let* ((freezeman-project-root "/srv/freezeman")
         (freezeman-tests--ps-output "running,com.docker.compose.service=dev,\n")
         (calls (freezeman-tests--with-stubs (freezeman-manage-runserver)))
         (processes (freezeman-tests--calls-of 'call-process calls)))
    (should (= (length processes) 2))))

(ert-deftest freezeman-tests-ensure-dev-mount ()
  "If `dev' does not see the checkout, the commands stop before they run."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-tests--mount-status 1)
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (dolist (command '(freezeman-manage-runserver
                       freezeman-npm-start
                       freezeman-manage-shell))
      ;; The macro returns no calls after an error, so keep a copy.
      (let ((recorded nil))
        (should-error
         (freezeman-tests--with-stubs
          (unwind-protect (funcall command)
            (setq recorded (copy-sequence calls))))
         :type 'user-error)
        (should (freezeman-tests--calls-of 'call-process recorded))
        (should-not (freezeman-tests--calls-of 'run-python recorded))
        (should-not (freezeman-tests--calls-of 'async-shell-command recorded))))))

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
             (up-tail (last up 3)))
        (should (equal up-tail '("up" "-d" "--no-recreate")))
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
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* up -d --no-recreate (exit 1)$"
                              events)))))

(ert-deftest freezeman-tests-no-podman-compose ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should-error (freezeman--ensure-dev "/srv/freezeman/")
                    :type 'user-error))))

;; This test needs the tree-sitter grammars of Python and TypeScript.
;; `emacs -Q' does not find them.  Setting `treesit-extra-load-path' to
;; var/treesit fixes this.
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
               (id (if (equal server "basedpyright-langserver")
                       "freezeman-basedpyright"
                     "freezeman-typescript-language-server"))
               (options (nthcdr 2 case)))
          (should (freezeman-tests--calls-of 'call-process calls))
          (should (equal contact
                         (append (list "podman-compose"
                                       "-f" "/srv/freezeman/oci/compose.prod.yaml"
                                       "-f" "/srv/freezeman/oci/compose.dev.yaml"
                                       "exec" "-e"
                                       (concat "PODMAN_LIB_ID=" id)
                                       "-T" "dev" server "--stdio")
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
                     "-f" "/srv/freezeman/oci/compose.prod.yaml"
                     "-f" "/srv/freezeman/oci/compose.dev.yaml"
                     "exec" "-e" "PODMAN_LIB_ID=freezeman-install-tools"
                     "-T" "dev" "sh" "-c")))
    (should (string-match-p npm-regexp script))
    (should (eq (plist-get arguments :sentinel) #'podman-lib--sentinel)))
  (kill-buffer "*freezeman install tools*"))

(ert-deftest freezeman-tests-npm-ci ()
  "npm ci runs in `dev' as a process, and Emacs does not wait for it."
  (let* ((freezeman-project-root "/srv/freezeman")
         (display-buffer-alist '((".*" display-buffer-no-window)))
         (calls (freezeman-tests--with-stubs (freezeman-npm-ci)))
         (processes (freezeman-tests--calls-of 'make-process calls))
         (process-count (length processes))
         (arguments (cdar processes)))
    (should (= process-count 1))
    (should (equal (plist-get arguments :command)
                   '("podman-compose"
                     "-f" "/srv/freezeman/oci/compose.prod.yaml"
                     "-f" "/srv/freezeman/oci/compose.dev.yaml"
                     "exec" "-e" "PODMAN_LIB_ID=freezeman-npm-ci"
                     "-T" "dev" "npm" "--prefix" "frontend" "ci")))
    (should (eq (plist-get arguments :sentinel) #'podman-lib--sentinel)))
  (kill-buffer "*freezeman npm ci*"))

(ert-deftest freezeman-tests-npm-ci-report ()
  "The end of npm ci says if the frontend packages are installed."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest _args)
                 (push format-string messages))))
      (freezeman--on-npm-ci-event nil '(:stderr "x"))
      (freezeman--on-npm-ci-event nil '(:ended 0))
      (freezeman--on-npm-ci-event nil '(:ended 1)))
    (setq messages (nreverse messages))
    (should (= (length messages) 2))
    (should (string-match-p "installed" (nth 0 messages)))
    (should (string-match-p "failed" (nth 1 messages)))))

(ert-deftest freezeman-tests-install-tools-report ()
  "The end of the install says if the language servers are installed."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest _args)
                 (push format-string messages))))
      (freezeman--on-install-tools-event nil '(:stderr "x"))
      (freezeman--on-install-tools-event nil '(:ended 0))
      (freezeman--on-install-tools-event nil '(:ended 1))
      (freezeman--on-install-tools-event nil '(:ended nil)))
    (setq messages (nreverse messages))
    (should (= (length messages) 3))
    (should (string-match-p "installed" (nth 0 messages)))
    (should (string-match-p "failed" (nth 1 messages)))
    (should (string-match-p "failed" (nth 2 messages)))))

(ert-deftest freezeman-tests-install-tools-script ()
  "The script installs debugpy first, and stops if pip fails.  It picks
eslint_d 14 if Node is older than 22."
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
         ;; PATH has only the fake node, npm and python.
         (path-entry (concat "PATH=" dir))
         (process-environment (cons path-entry process-environment))
         (pip-line (concat "-m pip install --upgrade --target "
                           freezeman--debugpy-directory " debugpy\n")))
    (unwind-protect
        (pcase-dolist (`(,major ,python-status ,eslint-d)
                       '(("20" 0 "eslint_d@14")
                         ("22" 0 "eslint_d")
                         ("22" 1 nil)))
          ;; The fake node prints the major version.  The fake npm and
          ;; python print their arguments.
          (let ((node (file-name-concat dir "node"))
                (npm (file-name-concat dir "npm"))
                (python (file-name-concat dir "python")))
            (with-temp-file node
              (insert "#!" shell "\necho " major "\n"))
            (with-temp-file npm
              (insert "#!" shell "\necho \"$*\"\n"))
            (with-temp-file python
              (insert "#!" shell "\necho \"$*\"\nexit "
                      (number-to-string python-status) "\n"))
            (set-file-modes node #o755)
            (set-file-modes npm #o755)
            (set-file-modes python #o755))
          (with-temp-buffer
            (let* ((status (call-process shell nil t nil "-c" script))
                   (output (buffer-string))
                   (npm-line (and eslint-d
                                  (concat "i -g --prefix /opt/lsp basedpyright"
                                          " typescript-language-server "
                                          eslint-d "\n")))
                   (expected (concat pip-line npm-line)))
              (should (equal output expected))
              (should (equal (zerop status) (and eslint-d t))))))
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

(ert-deftest freezeman-tests-eglot-setup-language-modes ()
  "The local entry has all modes of the global entry of the language."
  (freezeman-tests--with-checkout t
    (let* ((freezeman-project-root nil)
           (ts-modes '((tsx-ts-mode :language-id "typescriptreact")
                       (typescript-ts-mode :language-id "typescript")))
           (eglot-server-programs `((foo-mode "foo") (,ts-modes "tsls"))))
      (with-temp-buffer
        (setq buffer-file-name (file-name-concat root "frontend" "a.ts"))
        (setq major-mode 'typescript-ts-mode)
        (freezeman-eglot-setup)
        (should (equal (car eglot-server-programs)
                       (cons ts-modes #'freezeman-eglot-contact)))
        (setq buffer-file-name nil)))))

(ert-deftest freezeman-tests-eglot-setup-before-eglot-loads ()
  "Before Eglot loads, the local entry still has the modes of the global entry.
The test does not bind `eglot-server-programs', so it reads the default
value of Eglot.  Other tests load Eglot, so in a full run this test
skips.  `freezeman-tests-eglot-setup-before-eglot-loads-in-new-emacs'
runs it in a new Emacs."
  (skip-unless (not (featurep 'eglot)))
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root nil))
      (with-temp-buffer
        (setq buffer-file-name (file-name-concat root "frontend" "a.ts"))
        (setq major-mode 'typescript-ts-mode)
        (freezeman-eglot-setup)
        (let ((modes (caar eglot-server-programs)))
          (should (consp modes))
          (should (assq 'tsx-ts-mode modes))
          (should (assq 'typescript-ts-mode modes)))
        (setq buffer-file-name nil)))))

(ert-deftest freezeman-tests-eglot-setup-before-eglot-loads-in-new-emacs ()
  "Run `freezeman-tests-eglot-setup-before-eglot-loads' in a new Emacs."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (tests-file (locate-library "freezeman-tests.el" t))
         (tests-dir (file-name-directory tests-file))
         (lisp-dir (file-name-directory (directory-file-name tests-dir)))
         (podman-lib-dir (file-name-concat lisp-dir "podman-lib"))
         (podman-menu-dir (file-name-concat lisp-dir "podman-menu"))
         (selector "(ert-run-tests-batch-and-exit 'freezeman-tests-eglot-setup-before-eglot-loads)"))
    (with-temp-buffer
      (let ((status (call-process emacs nil t nil "-Q" "--batch"
                                  "-L" podman-lib-dir "-L" podman-menu-dir
                                  "-L" tests-dir "-l" tests-file
                                  "--eval" selector))
            (output (buffer-string)))
        (should (equal status 0))
        (should (string-match-p "Ran 1 tests, 1 results as expected" output))
        (should-not (string-match-p "skipped" output))))))

(ert-deftest freezeman-tests-eglot-managed-modes ()
  "Each form of the modes part of an entry is found."
  (let ((programs '((foo-mode "foo")
                    ((python-mode python-ts-mode) "pyls")
                    ((bar-mode :language-id "x") "bar"))))
    (should (eq (freezeman--eglot-managed-modes 'foo-mode programs)
                'foo-mode))
    (should (equal (freezeman--eglot-managed-modes 'python-ts-mode programs)
                   '(python-mode python-ts-mode)))
    (should (equal (freezeman--eglot-managed-modes 'bar-mode programs)
                   '(bar-mode :language-id "x")))
    (should (eq (freezeman--eglot-managed-modes 'baz-mode programs)
                'baz-mode))))

(ert-deftest freezeman-tests-eglot-command ()
  "`freezeman-eglot' sets up the buffer, then starts Eglot."
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root nil)
          (eglot-server-programs '((foo-mode "foo")))
          (eglot-calls 0))
      (with-temp-buffer
        (setq buffer-file-name (file-name-concat root "backend" "a.py"))
        (setq major-mode 'python-ts-mode)
        ;; Load Eglot first, so the `require' in the setup does not
        ;; replace the stub.
        (require 'eglot)
        (cl-letf (((symbol-function 'eglot)
                   (lambda (&rest _args) (interactive) (cl-incf eglot-calls))))
          (freezeman-eglot))
        (should (= eglot-calls 1))
        (should (eq (caar eglot-server-programs) 'python-ts-mode))
        (setq buffer-file-name nil)))))

(ert-deftest freezeman-tests-eglot-command-outside-checkout ()
  "`freezeman-eglot' signals a `user-error' and starts no Eglot."
  (let ((freezeman-project-root "/srv/freezeman")
        (eglot-calls 0))
    (with-temp-buffer
      (setq buffer-file-name "/home/me/other/a.py")
      (cl-letf (((symbol-function 'eglot)
                 (lambda (&rest _args) (interactive) (cl-incf eglot-calls))))
        (should-error (freezeman-eglot) :type 'user-error))
      (should (= eglot-calls 0))
      (setq buffer-file-name nil))))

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

(ert-deftest freezeman-tests-flymake-eslint-always-safe ()
  "Flymake runs the backend in files outside `trusted-content'."
  (should (function-get #'freezeman-flymake-eslint 'flymake-always-safe)))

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

(ert-deftest freezeman-tests-flymake-eslint-workdir-under-home ()
  "The workdir of eslint_d is absolute when the checkout is under HOME.
`locate-dominating-file' gives ~/..., which the container cannot use."
  (let* ((home (directory-file-name temporary-file-directory))
         (home-entry (concat "HOME=" home))
         (process-environment (cons home-entry process-environment))
         ;; nil makes `abbreviate-file-name' read HOME again.
         (abbreviated-home-dir nil)
         (lisp `(progn (princ ,freezeman-tests--eslint-output)
                       (kill-emacs 0)))
         (run (freezeman-tests--run-eslint lisp))
         (command (nth 0 run))
         (workdir-flag (member "--workdir" command))
         (workdir (cadr workdir-flag)))
    (should workdir)
    (should (file-name-absolute-p workdir))
    (should-not (string-prefix-p "~" workdir))))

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
  '("-f" "/srv/freezeman/oci/compose.prod.yaml"
    "-f" "/srv/freezeman/oci/compose.dev.yaml"
    "-f" "/x/compose.emacs.yaml")
  "Compose arguments of the dev stack in the tests.")

(defun freezeman-podman-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*podman-lib events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun freezeman-podman-tests--events-text (name)
  "Return the text of the events buffer for the checkout directory NAME."
  (let* ((buffer-name (format "*podman-lib events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro freezeman-podman-tests--dry (&rest body)
  "Run BODY in a dry run of the dev stack in /srv/freezeman/."
  (declare (indent 0))
  `(let ((freezeman-project-root "/srv/freezeman/")
         (freezeman-compose-extra-files '("/x/compose.emacs.yaml"))
         (freezeman-podman-dry-run t))
     (freezeman-podman-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (freezeman-podman-tests--kill-events-buffers)))))

(defun freezeman-podman-tests--compose (_stack &rest words)
  "Return the words of podman-compose for the dev stack followed by WORDS."
  (append '("podman-compose") freezeman-podman-tests--compose-dev words))

(ert-deftest freezeman-tests-menu ()
  "Each key of `freezeman' and `freezeman-pytest' runs its command."
  (pcase-dolist (`(,menu ,key ,expected)
                 '((freezeman "r" freezeman-manage-runserver)
                   (freezeman "n" freezeman-npm-start)
                   (freezeman "s" freezeman-manage-shell)
                   (freezeman "e" freezeman-manage-shell-eval)
                   (freezeman "l" freezeman-eglot)
                   (freezeman "i" freezeman-install-tools)
                   (freezeman "c" freezeman-npm-ci)
                   (freezeman "t" freezeman-pytest)
                   (freezeman "p" freezeman-podman)
                   (freezeman "R" freezeman-podman-restore-menu)
                   (freezeman "T" freezeman-podman-dev-shell)
                   (freezeman "D" freezeman-podman-db-psql)
                   (freezeman "V" freezeman-podman-remove-db-volume)
                   (freezeman "E" freezeman-podman-events-buffer)
                   (freezeman-pytest "a" freezeman-pytest-all)
                   (freezeman-pytest "f" freezeman-pytest-file)
                   (freezeman-pytest "c" freezeman-pytest-class)
                   (freezeman-pytest "m" freezeman-pytest-function)
                   (freezeman-pytest "s f" freezeman-pytest-select-file)
                   (freezeman-pytest "s c" freezeman-pytest-select-class)
                   (freezeman-pytest "s m" freezeman-pytest-select-function)
                   (freezeman-pytest "s a" freezeman-pytest-select)
                   (freezeman-podman-restore-menu "r" freezeman-podman-restore)))
    ;; The layout format changes between transient versions: a list or
    ;; a vector, with the properties at different places.
    (let* ((suffix (transient-get-suffix menu key))
           (spec (if (vectorp suffix) (append suffix nil) suffix))
           (words (flatten-tree spec))
           (command (cadr (memq :command words))))
      (should (eq command expected)))))

(defvar freezeman-podman-tests--opened nil
  "The projects that the stub of `podman-menu-open' got, last first.")

(defun freezeman-podman-tests--record-open (project)
  "Stub of `podman-menu-open'.  Record PROJECT."
  (push project freezeman-podman-tests--opened))

(ert-deftest freezeman-podman-tests-menu-project ()
  "The lookup function gives the dev and prod stacks inside the checkout."
  (let* ((freezeman-project-root "/srv/freezeman/")
         (freezeman-compose-extra-files '("/x/compose.emacs.yaml"))
         (project (freezeman--menu-project "/srv/freezeman/backend/"))
         (dev (podman-menu-project-entry project 'dev))
         (prod (podman-menu-project-entry project 'prod)))
    (should (equal (podman-menu-project-workdir project)
                   "/srv/freezeman/"))
    (should (equal (podman-lib-stack-files
                    (podman-menu-entry-stack dev))
                   '("/srv/freezeman/oci/compose.prod.yaml"
                     "/srv/freezeman/oci/compose.dev.yaml"
                     "/x/compose.emacs.yaml")))
    (should (equal (podman-lib-stack-files
                    (podman-menu-entry-stack prod))
                   '("/srv/freezeman/oci/compose.prod.yaml")))
    (should (freezeman--menu-project "/srv/freezeman/"))))

(ert-deftest freezeman-podman-tests-menu-project-outside ()
  "A set `freezeman-project-root' does not take the menu in other projects."
  (let ((freezeman-project-root "/srv/freezeman/"))
    (should-not (freezeman--menu-project "/srv/other/"))
    (should-not (freezeman--menu-project "/srv/freezeman-other/")))
  (freezeman-tests--with-checkout nil
    (let ((freezeman-project-root nil))
      (should-not (freezeman--menu-project root)))))

(ert-deftest freezeman-podman-tests-menu-project-case ()
  "On a file system that ignores case, the case of the directory does not
matter.  On one that keeps it, it does."
  (let ((freezeman-project-root "/srv/freezeman/"))
    (cl-letf (((symbol-function 'file-name-case-insensitive-p)
               (lambda (_file) t)))
      (should (freezeman--menu-project "/SRV/Freezeman/backend/")))
    (cl-letf (((symbol-function 'file-name-case-insensitive-p)
               (lambda (_file) nil)))
      (should-not (freezeman--menu-project "/SRV/Freezeman/backend/")))))

(ert-deftest freezeman-podman-tests-menu-project-detected ()
  "Without the option, the checkout is found from the directory."
  (freezeman-tests--with-checkout t
    (let ((freezeman-project-root nil)
          (default-directory (file-name-concat root "backend/")))
      (should (freezeman--menu-project default-directory))
      (should (equal (podman-menu-project-workdir
                      (freezeman--menu-project default-directory))
                     (file-name-as-directory (expand-file-name root)))))))

(ert-deftest freezeman-podman-tests-menu-hook ()
  "`podman-menu' finds a checkout through the hook of this package."
  (should (memq #'freezeman--menu-project
                podman-menu-project-functions))
  (let ((freezeman-project-root "/srv/freezeman/")
        (default-directory "/srv/freezeman/backend/"))
    (let ((project (podman-menu-find-project default-directory)))
      (should (equal (podman-menu-project-name project)
                     "freezeman")))))

(ert-deftest freezeman-podman-tests-open-menu ()
  "`freezeman-podman' opens the menu for the checkout, from any buffer."
  (let ((freezeman-project-root "/srv/freezeman/")
        (freezeman-podman-tests--opened nil)
        (default-directory temporary-file-directory))
    (cl-letf (((symbol-function 'podman-menu-open)
               #'freezeman-podman-tests--record-open))
      (freezeman-podman))
    (should (= (length freezeman-podman-tests--opened) 1))
    (should (equal (podman-menu-project-workdir
                    (car freezeman-podman-tests--opened))
                   "/srv/freezeman/")))
  (let ((freezeman-project-root nil)
        (default-directory temporary-file-directory))
    (cl-letf (((symbol-function 'project-current) #'ignore))
      (should-error (freezeman-podman) :type 'user-error))))

(ert-deftest freezeman-podman-tests-remove-db-volume ()
  "The removal runs \"podman volume rm\" in the dev stack."
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-remove-db-volume)
                   '("podman" "volume" "rm" "freezeman_pgdata")))
    (let ((text (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
      (should (string-match-p "^podman volume rm freezeman_pgdata$" text)))))

(ert-deftest freezeman-tests-dev-shell ()
  "The shell runs bash in the root of the checkout in `dev'."
  (let ((freezeman-project-root "/srv/freezeman")
        (shell-calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'podman-lib-service-container)
                   (lambda (_stack _service) "freezeman_dev_1"))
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

(ert-deftest freezeman-tests-db-psql ()
  "psql runs in `db' through sql.el, with no login parameters of sql.el."
  (let ((freezeman-project-root "/srv/freezeman")
        (sql-calls nil))
    (cl-letf (((symbol-function 'sql-postgres)
               (lambda (buffer)
                 (push (list buffer sql-postgres-program sql-postgres-options
                             sql-postgres-login-params sql-user sql-server
                             sql-database sql-port sql-default-directory
                             default-directory)
                       sql-calls))))
      (let ((calls (freezeman-tests--with-stubs (freezeman-podman-db-psql))))
        ;; The stubbed ps shows `db' exited, so the command starts it.
        (should (seq-find (lambda (call) (member "up" call)) calls))))
    (should (equal sql-calls
                   '(("*freezeman psql*" "podman-compose"
                      ("-f" "/srv/freezeman/oci/compose.prod.yaml"
                       "-f" "/srv/freezeman/oci/compose.dev.yaml"
                       "exec" "-e" "PODMAN_LIB_ID=freezeman-psql"
                       "db" "sh" "-c"
                       "stty -echo && exec psql --no-readline -P pager=off -U postgres -d \"$POSTGRES_DB\"")
                      nil "" "" "" 0 nil "/srv/freezeman/"))))))

(ert-deftest freezeman-tests-db-psql-reuse ()
  "A live psql buffer is reused.  sql.el starts nothing."
  (let ((freezeman-project-root "/srv/freezeman")
        (buffer (get-buffer-create "*freezeman psql*"))
        (sql-called nil))
    (unwind-protect
        (progn
          (make-pipe-process :name "freezeman-tests-process" :buffer buffer
                             :noquery t)
          (cl-letf (((symbol-function 'sql-postgres)
                     (lambda (&rest _) (setq sql-called t))))
            (freezeman-tests--with-stubs (freezeman-podman-db-psql)))
          (should-not sql-called))
      (freezeman--kill-buffer "*freezeman psql*"))))

(ert-deftest freezeman-podman-tests-restore-steps ()
  (freezeman-podman-tests--dry
    (let* ((steps (freezeman-podman-restore "/b/prod.pgsql.gz" t t))
           (words (mapcar (lambda (step)
                            (podman-lib-command-words
                             (podman-lib-step-command step)))
                          steps))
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
      (should (= (podman-lib-step-retry (nth 3 steps)) 60))
      (should (= (podman-lib-step-retry-delay (nth 3 steps)) 2))
      (should (equal (podman-lib-step-stdin-file (nth 4 steps)) "/b/prod.pgsql.gz"))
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
           (last-command (podman-lib-step-command (car (last steps))))
           (last-words (podman-lib-command-words last-command)))
      (should (= (length steps) 7))
      (should (string-match-p "migrate" (car (last last-words)))))
    (let* ((steps (freezeman-podman-restore "/b/x.pgsql.gz" nil t))
           (last-command (podman-lib-step-command (car (last steps))))
           (last-words (podman-lib-command-words last-command)))
      (should (= (length steps) 7))
      (should (string-match-p "ALTER ROLE" (car (last last-words)))))))

(ert-deftest freezeman-podman-tests-restore-errors ()
  (freezeman-podman-tests--dry
    (should-error (freezeman-podman-restore nil t t) :type 'user-error)))

(ert-deftest freezeman-podman-tests-events-restore-steps ()
  "A dry run of the restore logs each step."
  (freezeman-podman-tests--dry
    (freezeman-podman-restore "/b/x.pgsql.gz" t t)
    (let* ((text (freezeman-podman-tests--events-text "freezeman"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 8))
      (should (string-match-p "restore step 1/8" text))
      (should (string-match-p "restore step 8/8" text)))))

;;;; Podman utilities in the commands of freezeman

(ert-deftest freezeman-tests-ensure-dev-logs ()
  "The lookup and the start of `dev' are entries in the events buffer."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-tests--ps-output ""))
    (freezeman-tests--with-stubs (freezeman--ensure-dev "/srv/freezeman/"))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* ps --format .*(exit 0)$"
                              events))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* up -d --no-recreate (exit 0)$"
                              events)))))

(ert-deftest freezeman-tests-check-tools-logs ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (freezeman-tests--with-stubs (freezeman--check-tools "/srv/freezeman/"))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[sync\\] [0-9:.]+ .* exec -T dev sh -c command.*(exit 0)$"
                              events)))))

;; This test needs the tree-sitter grammar of Python.  `emacs -Q' does
;; not find it.  Setting `treesit-extra-load-path' to var/treesit fixes
;; this.
(ert-deftest freezeman-tests-eglot-contact-logs ()
  "The contact that Eglot gets is an `eglot' entry."
  (let ((freezeman-project-root "/srv/freezeman"))
    (with-temp-buffer
      (delay-mode-hooks (python-ts-mode))
      (freezeman-tests--with-stubs (freezeman-eglot-contact t)))
    (let ((events (freezeman-podman-tests--events-text "freezeman")))
      (should (string-match-p "^\\[eglot\\] [0-9:.]+ (dev) /srv/freezeman/\n"
                              events))
      (should (string-match-p "^podman-compose -f .* exec -e PODMAN_LIB_ID\\\\=freezeman-basedpyright -T dev basedpyright-langserver --stdio$"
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
      (should (string-match-p "Output in #<buffer \\*freezeman install tools\\*>" events))))
  (kill-buffer "*freezeman install tools*"))

;;;; pytest

(defconst freezeman-tests--python-tests "import pytest


class SampleTestCase(TestCase):
    x = 1

    @pytest.mark.slow
    def test_one(self):
        def helper():
            return 1
        sql = \"\"\"
def fake():
    pass_in_string
\"\"\"
        self.assertEqual(helper(), 1)


async def test_async():
    pass


class Outer:
    class TestInner:
        def test_deep(self):
            pass
"
  "Python test file with class-based and function-based tests.")

;; The tests that use this macro need the tree-sitter grammar of Python.
;; `emacs -Q' does not find it.  Setting `treesit-extra-load-path' to
;; var/treesit fixes this.
(defmacro freezeman-tests--with-python-tests (file &rest body)
  "Run BODY in a `python-ts-mode' buffer of the sample tests that visits FILE.
Fail if the Python grammar is missing."
  (declare (indent 1))
  `(progn
     (should (treesit-language-available-p 'python))
     (with-temp-buffer
       (insert freezeman-tests--python-tests)
       (delay-mode-hooks (python-ts-mode))
       (setq buffer-file-name ,file)
       (unwind-protect
           (progn ,@body)
         (setq buffer-file-name nil)))))

(defun freezeman-tests--goto (text)
  "Move point to the start of the first TEXT in the buffer."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0)))

(defun freezeman-tests--scopes-at (text)
  "Return the test scopes at the start of the first TEXT in the buffer."
  (freezeman-tests--goto text)
  (freezeman--test-scopes-at-point))

(ert-deftest freezeman-tests-model-test-node-id ()
  (let ((method '((class . "A") (def . "test_m")))
        (helper '((class . "A") (def . "test_m") (def . "helper")))
        (nested '((class . "Outer") (class . "Inner") (def . "test_d")))
        (function '((def . "test_f") (def . "helper"))))
    (should (equal (freezeman--test-node-id "t.py" method 'file) "t.py"))
    (should (equal (freezeman--test-node-id "t.py" method 'class) "t.py::A"))
    (should (equal (freezeman--test-node-id "t.py" method 'function)
                   "t.py::A::test_m"))
    (should (equal (freezeman--test-node-id "t.py" helper 'function)
                   "t.py::A::test_m"))
    (should (equal (freezeman--test-node-id "t.py" nested 'class)
                   "t.py::Outer::Inner"))
    (should (equal (freezeman--test-node-id "t.py" nested 'function)
                   "t.py::Outer::Inner::test_d"))
    (should (equal (freezeman--test-node-id "t.py" function 'function)
                   "t.py::test_f"))
    (should (equal (freezeman--test-node-id "t.py" nil 'file) "t.py"))))

(ert-deftest freezeman-tests-model-test-node-id-errors ()
  (should-error (freezeman--test-node-id "t.py" '((def . "test_f")) 'class)
                :type 'freezeman-no-test-at-point)
  (should-error (freezeman--test-node-id "t.py" '((class . "A")) 'function)
                :type 'freezeman-no-test-at-point)
  (should-error (freezeman--test-node-id "t.py" nil 'function)
                :type 'freezeman-no-test-at-point))

;; This test needs the tree-sitter grammar of Python.  Setting
;; `treesit-extra-load-path' to var/treesit fixes it in `emacs -Q'.
(ert-deftest freezeman-tests-test-scopes-at-point ()
  (freezeman-tests--with-python-tests nil
    (should (equal (freezeman-tests--scopes-at "self.assertEqual")
                   '((class . "SampleTestCase") (def . "test_one"))))
    (should (equal (freezeman-tests--scopes-at "return 1")
                   '((class . "SampleTestCase") (def . "test_one")
                     (def . "helper"))))
    (should (equal (freezeman-tests--scopes-at "@pytest.mark.slow")
                   '((class . "SampleTestCase") (def . "test_one"))))
    (should (equal (freezeman-tests--scopes-at "x = 1")
                   '((class . "SampleTestCase"))))
    ;; "def fake" is text of a string, not a scope.
    (should (equal (freezeman-tests--scopes-at "pass_in_string")
                   '((class . "SampleTestCase") (def . "test_one"))))
    (should (equal (freezeman-tests--scopes-at "async def")
                   '((def . "test_async"))))
    (should (equal (freezeman-tests--scopes-at "def test_deep")
                   '((class . "Outer") (class . "TestInner")
                     (def . "test_deep"))))
    (should (equal (freezeman-tests--scopes-at "import pytest") nil))))

(ert-deftest freezeman-tests-test-scopes-no-parser ()
  "The commands at point need the tree-sitter parser of Python."
  (let ((freezeman-project-root "/srv/freezeman/"))
    (with-temp-buffer
      (insert freezeman-tests--python-tests)
      (delay-mode-hooks (python-mode))
      (setq buffer-file-name "/srv/freezeman/backend/tests/test_a.py")
      (unwind-protect
          (should-error (freezeman-pytest-class nil) :type 'user-error)
        (setq buffer-file-name nil)))))

(defmacro freezeman-tests--with-pytest-dry-run (&rest body)
  "Run BODY in a dry run, in a checkout with a backend/ directory.
`file-in-directory-p' needs the directories to exist.  Bind `root' and
`backend' (with no trailing slash)."
  (declare (indent 0))
  `(freezeman-tests--with-checkout t
     (let ((freezeman-project-root root)
           (freezeman-podman-dry-run t)
           (backend (file-name-concat root "backend")))
       (freezeman-podman-tests--kill-events-buffers)
       (cl-letf (((symbol-function 'message) #'ignore))
         (unwind-protect
             (progn ,@body)
           (freezeman-podman-tests--kill-events-buffers))))))

(defun freezeman-tests--pytest-tail (backend node-id)
  "Return the words that end a pytest command with -x in BACKEND on NODE-ID."
  (list "exec" "-e" "PODMAN_LIB_ID=freezeman-pytest" "-T" "--workdir"
        backend "dev" "python" "-m" "pytest" "-x" node-id))

;; This test needs the tree-sitter grammar of Python.  Setting
;; `treesit-extra-load-path' to var/treesit fixes it in `emacs -Q'.
(ert-deftest freezeman-tests-pytest-commands ()
  "The commands run pytest in backend/ of `dev', on a path relative to it."
  (freezeman-tests--with-pytest-dry-run
    (let ((file (file-name-concat backend "fms_core" "tests" "test_sample.py"))
          (path "fms_core/tests/test_sample.py"))
      (freezeman-tests--with-python-tests file
        (freezeman-tests--goto "return 1")
        (pcase-dolist (`(,command ,node-id)
                       `((freezeman-pytest-file ,path)
                         (freezeman-pytest-class ,(concat path "::SampleTestCase"))
                         (freezeman-pytest-function
                          ,(concat path "::SampleTestCase::test_one"))))
          (let ((words (funcall command '("-x"))))
            (should (equal (car words) "podman-compose"))
            (should (equal (last words 12)
                           (freezeman-tests--pytest-tail backend node-id)))))
        (freezeman-tests--goto "pass\n")
        (should-error (freezeman-pytest-class '("-x")) :type 'user-error)
        (let ((words (freezeman-pytest-function '("-x"))))
          (should (equal (last words 12)
                         (freezeman-tests--pytest-tail
                          backend (concat path "::test_async")))))))))

(ert-deftest freezeman-tests-pytest-all ()
  "All the tests run from a buffer with no file, with no node id."
  (freezeman-tests--with-pytest-dry-run
    (with-temp-buffer
      (let ((words (freezeman-pytest-all '("-x"))))
        (should (equal (car words) "podman-compose"))
        (should (equal (last words 11)
                       (list "exec" "-e" "PODMAN_LIB_ID=freezeman-pytest"
                             "-T" "--workdir" backend "dev"
                             "python" "-m" "pytest" "-x")))))))

(defconst freezeman-tests--collect-output "\
fms_core/tests/test_sample.py::SampleTestCase::test_one
fms_core/tests/test_sample.py::SampleTestCase::test_two
fms_core/tests/test_sample.py::test_values[a::b]
fms_core/tests/test_sample.py::test_values[c]
fms_core/tests/test_other.py::test_alone

=============================== warnings summary ===============================
fms_core/tests/test_other.py::test_alone
  DeprecationWarning: old

5 tests collected in 0.10s
"
  "Output of \"pytest --collect-only -q\" in backend/.")

(defconst freezeman-tests--collected-tests
  '(("fms_core/tests/test_sample.py" . file)
    ("fms_core/tests/test_sample.py::SampleTestCase" . class)
    ("fms_core/tests/test_sample.py::SampleTestCase::test_one" . function)
    ("fms_core/tests/test_sample.py::SampleTestCase::test_two" . function)
    ("fms_core/tests/test_sample.py::test_values" . function)
    ("fms_core/tests/test_sample.py::test_values[a::b]" . parameter)
    ("fms_core/tests/test_sample.py::test_values[c]" . parameter)
    ("fms_core/tests/test_other.py" . file)
    ("fms_core/tests/test_other.py::test_alone" . function))
  "The tests of `freezeman-tests--collect-output'.")

(ert-deftest freezeman-tests-collected-tests ()
  "Each node id gives its file, classes, function and parameters, once."
  (should (equal (freezeman--collected-tests freezeman-tests--collect-output)
                 freezeman-tests--collected-tests))
  (should (equal (freezeman--collected-tests "\n0 tests collected\n") nil))
  (should (equal (freezeman--tests-of-kinds freezeman-tests--collected-tests
                                            '(class))
                 '(("fms_core/tests/test_sample.py::SampleTestCase" . class)))))

(defmacro freezeman-tests--with-collect-stub (output status &rest body)
  "Run BODY with stubs of the collection and of `completing-read'.
The collection prints OUTPUT and exits with STATUS.  Bind
`collect-commands' to the list of the words of the collections and
`candidates' to the list of (NODE-ID . ANNOTATION) of the last read.
The read returns the first candidate."
  (declare (indent 2))
  `(let ((collect-commands nil)
         (candidates nil))
     (cl-letf (((symbol-function 'podman-lib-run-sync)
                (lambda (command)
                  (let ((words (podman-lib-command-words command)))
                    (push words collect-commands))
                  (podman-lib--make-result :status ,status
                                           :output ,output
                                           :stderr "")))
               ((symbol-function 'completing-read)
                (lambda (_prompt table &rest _)
                  (let* ((metadata (funcall table "" nil 'metadata))
                         (annotate (alist-get 'annotation-function
                                              (cdr metadata)))
                         (ids (all-completions "" table)))
                    (setq candidates
                          (mapcar (lambda (id) (cons id (funcall annotate id)))
                                  ids))
                    (car ids)))))
       ,@body)))

(ert-deftest freezeman-tests-pytest-select ()
  "Each search reads the collected tests of its kinds and runs the chosen one."
  (freezeman-tests--with-pytest-dry-run
    (freezeman-tests--with-collect-stub freezeman-tests--collect-output 0
      (with-temp-buffer
        (pcase-dolist (`(,command ,kinds)
                       '((freezeman-pytest-select-file (file))
                         (freezeman-pytest-select-class (class))
                         (freezeman-pytest-select-function
                          (function parameter))
                         (freezeman-pytest-select nil)))
          (let* ((words (funcall command '("-x")))
                 (expected (freezeman--tests-of-kinds
                            freezeman-tests--collected-tests kinds))
                 (expected-candidates
                  (mapcar (lambda (test)
                            (cons (car test) (format "  %s" (cdr test))))
                          expected)))
            (should (equal candidates expected-candidates))
            (should (equal (last words 12)
                           (freezeman-tests--pytest-tail
                            backend (caar expected))))))
        (let ((collect (car collect-commands)))
          (should (equal (last collect 9)
                         (list "-T" "--workdir" backend "dev" "python" "-m"
                               "pytest" "--collect-only" "-q")))
          (should-not (member "-x" collect)))))))

(ert-deftest freezeman-tests-pytest-select-error ()
  "A failed collection, or no test of the kind, is a user error."
  (freezeman-tests--with-pytest-dry-run
    (freezeman-tests--with-collect-stub "" 2
      (should-error (freezeman-pytest-select '("-x")) :type 'user-error))
    (freezeman-tests--with-collect-stub
        "fms_core/tests/test_other.py::test_alone\n" 0
      (should-error (freezeman-pytest-select-class '("-x"))
                    :type 'user-error))
    (freezeman-tests--with-collect-stub "\n0 tests collected\n" 5
      (should-error (freezeman-pytest-select '("-x")) :type 'user-error))))

(ert-deftest freezeman-tests-pytest-db-flags ()
  "The menu reuses the test database by default, and -C recreates it."
  (let* ((prefix (get 'freezeman-pytest 'transient--prefix))
         (value (transient-default-value prefix)))
    (should (equal value '("--reuse-db"))))
  ;; The layout format changes between transient versions, as in
  ;; `freezeman-tests-menu'.
  (let* ((suffix (transient-get-suffix 'freezeman-pytest "-C"))
         (spec (if (vectorp suffix) (append suffix nil) suffix))
         (words (flatten-tree spec)))
    (should (member "--create-db" words))))

;; This test needs the tree-sitter grammar of Python.  Setting
;; `treesit-extra-load-path' to var/treesit fixes it in `emacs -Q'.
(ert-deftest freezeman-tests-pytest-outside-backend ()
  "A file outside backend/ has no tests to run."
  (freezeman-tests--with-pytest-dry-run
    (let ((file (file-name-concat root "frontend" "a.py")))
      (freezeman-tests--with-python-tests file
        (should-error (freezeman-pytest-file nil) :type 'user-error)))))

;;;; Debugging

(defconst freezeman-tests--debugpy-exec-head
  '("podman-compose"
    "-f" "/srv/freezeman/oci/compose.prod.yaml"
    "-f" "/srv/freezeman/oci/compose.dev.yaml"
    "exec")
  "Words of a command in `dev' of the model stack, up to exec.")

(ert-deftest freezeman-tests-model-debugpy-commands ()
  "The adapter and the check run with debugpy on PYTHONPATH, with no pty.
Only the adapter has an id."
  (let* ((stack (freezeman-tests--model-stack))
         (adapter (freezeman--debugpy-adapter-command stack))
         (check (freezeman--debugpy-check-command stack)))
    (should (equal (podman-lib-command-words adapter)
                   (append freezeman-tests--debugpy-exec-head
                           '("-e" "PODMAN_LIB_ID=freezeman-debugpy"
                             "-T" "-e" "PYTHONPATH=/opt/lsp/python" "dev"
                             "python" "-m" "debugpy.adapter"))))
    (should (equal (podman-lib-command-id adapter) "freezeman-debugpy"))
    (should (equal (podman-lib-command-words check)
                   (append freezeman-tests--debugpy-exec-head
                           '("-T" "-e" "PYTHONPATH=/opt/lsp/python" "dev"
                             "python" "-c" "import debugpy.adapter"))))
    (should-not (podman-lib-command-id check))))

(ert-deftest freezeman-tests-model-dape-config ()
  "The adapter is a stdio command.  The program runs in `dev'."
  (let ((config (freezeman--dape-config '("podman-compose" "exec" "x")
                                        "/srv/freezeman/"
                                        '(:module "pytest"))))
    (should (equal (plist-get config 'command) "podman-compose"))
    (should (equal (plist-get config 'command-args) '("exec" "x")))
    (should (equal (plist-get config 'command-cwd) "/srv/freezeman/"))
    ;; With a port, dape would connect to the adapter over TCP.
    (should-not (plist-member config 'port))
    (should (equal (plist-get config :type) "python"))
    (should (equal (plist-get config :request) "launch"))
    (should (equal (plist-get config :console) "internalConsole"))
    (should (eq (plist-get config :subProcess) nil))
    (should (plist-member config :subProcess))
    (should (equal (plist-get config :module) "pytest"))))

(ert-deftest freezeman-tests-model-runserver-launch ()
  "The server in dape has the address of uwsgi and no autoreloader."
  (should (equal (freezeman--runserver-launch "/srv/freezeman/")
                 '(:program "/srv/freezeman/backend/manage.py"
                   :args ["runserver" "127.0.0.1:8001" "--noreload"]
                   :cwd "/srv/freezeman/" :django t))))

(ert-deftest freezeman-tests-model-pytest-launch ()
  "pytest runs as a module, with the flags and the node id as a vector."
  (should (equal (freezeman--pytest-launch "/b" '("-x") "a.py::test")
                 '(:module "pytest" :args ["-x" "a.py::test"] :cwd "/b")))
  (should (equal (freezeman--pytest-launch "/b" nil nil)
                 '(:module "pytest" :args [] :cwd "/b")))
  (dolist (flag '("--numprocesses=auto" "-n"))
    (should-error (freezeman--pytest-launch "/b" (list flag) nil)
                  :type 'freezeman-debug-parallel)))

(ert-deftest freezeman-tests-model-pytest-debug-flags ()
  "The switch -D is removed from the flags of pytest."
  (should (equal (freezeman--pytest-debug-flags '("-x" "--dape" "-v"))
                 '(t "-x" "-v")))
  (should (equal (freezeman--pytest-debug-flags '("-x"))
                 '(nil "-x"))))

(ert-deftest freezeman-tests-debug-switches ()
  "The switch -D of both menus has the value `freezeman--dape-flag'.
The pytest menu does not turn it on by default."
  (dolist (menu '(freezeman freezeman-pytest))
    ;; The layout format changes between transient versions, as in
    ;; `freezeman-tests-menu'.
    (let* ((suffix (transient-get-suffix menu "-D"))
           (spec (if (vectorp suffix) (append suffix nil) suffix))
           (words (flatten-tree spec)))
      (should (member freezeman--dape-flag words))))
  (let* ((prefix (get 'freezeman-pytest 'transient--prefix))
         (value (transient-default-value prefix)))
    (should-not (member freezeman--dape-flag value))))

(defmacro freezeman-tests--with-dape-stub (&rest body)
  "Run BODY with a stub of `dape' and the feature dape provided.
Bind `dape-calls' to the list of the configurations that `dape' got,
in call order."
  (declare (indent 0))
  `(let ((dape-calls nil)
         (had-dape (featurep 'dape)))
     ;; A let binding of `features' does not reach `require'.
     (unless had-dape
       (provide 'dape))
     (unwind-protect
         (cl-letf (((symbol-function 'dape)
                    (lambda (config)
                      (setq dape-calls (append dape-calls (list config))))))
           ,@body)
       (unless had-dape
         (setq features (delq 'dape features))))))

(ert-deftest freezeman-tests-runserver-debug ()
  "With DEBUG, the server runs in dape, not in a terminal, and replaces
the server of the buffer."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-podman-dry-run nil)
        (old-buffer (get-buffer-create freezeman--runserver-buffer)))
    (unwind-protect
        (freezeman-tests--with-dape-stub
          (let* ((ids nil)
                 (calls (freezeman-tests--with-stubs
                         (setq ids (freezeman-tests--tracked-ids
                                    (lambda ()
                                      (freezeman-manage-runserver t))))))
                 (config (car dape-calls)))
            (should-not (buffer-live-p old-buffer))
            (should (equal ids '("freezeman-debugpy")))
            (should-not (freezeman-tests--calls-of 'async-shell-command calls))
            (should (= (length dape-calls) 1))
            (should (equal (plist-get config 'command) "podman-compose"))
            (should (member "debugpy.adapter"
                            (plist-get config 'command-args)))
            (should (equal (plist-get config :program)
                           "/srv/freezeman/backend/manage.py"))))
      (freezeman--kill-buffer freezeman--runserver-buffer))))

(ert-deftest freezeman-tests-runserver-debug-no-debugpy ()
  "If debugpy is missing in `dev', dape does not start."
  (let ((freezeman-project-root "/srv/freezeman")
        (freezeman-podman-dry-run nil)
        (freezeman-tests--debugpy-status 1))
    (freezeman-tests--with-dape-stub
      (let* ((err (should-error (freezeman-tests--with-stubs
                                 (freezeman-manage-runserver t))
                                :type 'user-error))
             (text (cadr err)))
        (should (string-match-p "debugpy is missing" text)))
      (should-not dape-calls))))

(ert-deftest freezeman-tests-runserver-pdbtrack ()
  "Without DEBUG, the server runs in its buffer with pdbtrack, not in dape."
  (let ((freezeman-project-root "/srv/freezeman"))
    (unwind-protect
        (freezeman-tests--with-dape-stub
          (let ((tracking nil))
            (freezeman-tests--with-stubs
             (cl-letf (((symbol-function 'async-shell-command)
                        (lambda (_command buffer-name)
                          (let ((buffer (get-buffer-create buffer-name)))
                            (make-pipe-process :name "freezeman-tests-process"
                                               :buffer buffer
                                               :noquery t)))))
               (freezeman-manage-runserver)
               (with-current-buffer freezeman--runserver-buffer
                 (setq tracking
                       (memq #'python-pdbtrack-comint-output-filter-function
                             comint-output-filter-functions)))))
            (should tracking)
            (should-not dape-calls)))
      (freezeman--kill-buffer freezeman--runserver-buffer))))

(ert-deftest freezeman-tests-pytest-debug ()
  "With -D, pytest runs in dape on the same tests, without -D in its flags."
  (freezeman-tests--with-pytest-dry-run
    (with-temp-buffer
      (let ((config (freezeman-pytest-all '("-x" "--dape"))))
        (should (equal (plist-get config :module) "pytest"))
        (should (equal (plist-get config :args) ["-x"]))
        (should (equal (plist-get config :cwd) backend))
        (should (member "debugpy.adapter" (plist-get config 'command-args))))
      (should-error (freezeman-pytest-all '("--dape" "--numprocesses=auto"))
                    :type 'user-error)
      ;; Without -D, the run is the compilation command.
      (let ((words (freezeman-pytest-all '("-x"))))
        (should (equal (car words) "podman-compose"))))))

;;;; Shell eval

(ert-deftest freezeman-tests-shell-eval-code ()
  "The code has the helper and the call with the encoded source."
  (let ((code (freezeman--shell-eval-code "a\"b" t)))
    (should (string-prefix-p freezeman--shell-eval-helper-source code))
    (should (string-suffix-p "__freezeman_emacs_eval(\"a\\\"b\", True)\n"
                             code)))
  (let ((code (freezeman--shell-eval-code "1" nil)))
    (should (string-suffix-p "__freezeman_emacs_eval(\"1\", False)\n" code))))

(ert-deftest freezeman-tests-shell-eval-output-value ()
  "The value comes from the last marker line.  null and false differ
from a missing key."
  (let ((output (concat "noise\r\n"
                        "FREEZEMAN-EMACS:{\"ok\": true, \"value\": 1}\r\n"
                        ">>> FREEZEMAN-EMACS:{\"ok\": true, \"value\": "
                        "{\"a\": null, \"b\": false, \"c\": {}, "
                        "\"d\": [1, [2, \"x\"]]}}")))
    (should (equal (freezeman--shell-eval-output-value output)
                   '((a . :null) (b . :false) (c) (d 1 (2 "x"))))))
  (let ((err (should-error
              (freezeman--shell-eval-output-value
               "FREEZEMAN-EMACS:{\"ok\": false, \"error\": \"Traceback: boom\"}")
              :type 'freezeman-manage-shell-eval-error)))
    (should (equal (cadr err) "Traceback: boom")))
  (dolist (output '(nil "" "NameError: x"))
    (should-error (freezeman--shell-eval-output-value output)
                  :type 'freezeman-manage-shell-eval-error)))

(defconst freezeman-tests--fake-django
  '(("django/__init__.py" . "")
    ("django/db/__init__.py" . "")
    ("django/db/models/__init__.py" . "\
class Model:
    pass

class QuerySet(list):
    pass

Q = 'Q'
Count = 'models Count'
")
    ("django/db/models/functions.py" . "Lower = 'Lower'\n"))
  "Files of a fake Django package: (FILE . TEXT).")

(defconst freezeman-tests--fake-shell-prelude "\
import sys, datetime
sys.path.insert(0, sys.argv[1])
from decimal import Decimal
from django.db import models

Count = 'shell Count'

class Field:
    def __init__(self, attname):
        self.attname = attname

class Meta:
    concrete_fields = [Field('id'), Field('name')]

class Sample(models.Model):
    _meta = Meta()

    def __init__(self, id, name, n):
        self.id, self.name, self.n = id, name, n

class Query:
    annotation_select = {'n': None}

def samples():
    queryset = models.QuerySet([Sample(1, 'a', 5), Sample(2, None, 6)])
    queryset.query = Query()
    return queryset
"
  "Python code that makes the namespace of a fake Django shell.")

(defun freezeman-tests--python-eval (source convert)
  "Return the value of SOURCE from the helper, run by python3.
The shell is fake: a namespace with a fake Django.  CONVERT is as in
`freezeman-manage-shell-eval'."
  (let ((directory (make-temp-file "freezeman-tests-django-" t)))
    (unwind-protect
        (progn
          (pcase-dolist (`(,file . ,text) freezeman-tests--fake-django)
            (let ((path (expand-file-name file directory)))
              (make-directory (file-name-directory path) t)
              (with-temp-file path
                (insert text))))
          (let* ((code (freezeman--shell-eval-code source convert))
                 (script (concat freezeman-tests--fake-shell-prelude code))
                 (output (with-temp-buffer
                           (insert script)
                           (call-process-region (point-min) (point-max)
                                                "python3" t t nil
                                                "-I" "-" directory)
                           (buffer-string))))
            (freezeman--shell-eval-output-value output)))
      (delete-directory directory t))))

(ert-deftest freezeman-tests-shell-eval-python ()
  "The helper converts the values, in a fake Django shell."
  (skip-unless (executable-find "python3"))
  (should (equal (freezeman-tests--python-eval
                  (concat "{'a': None, 'b': False, 'c': [1, 2.5, (3,)],"
                          " 'd': {}, 'e': Decimal('1.10'),"
                          " 'f': datetime.date(2026, 12, 4), 7: 'seven'}")
                  t)
                 '((a . :null) (b . :false) (c 1 2.5 (3)) (d)
                   (e . "1.10") (f . "2026-12-04") (\7 . "seven"))))
  ;; The source text arrives intact.
  (should (equal (freezeman-tests--python-eval
                  "'a\"b\\\\c/\u00e9' + \"\\n\"" t)
                 "a\"b\\c/\u00e9\n"))
  (should (equal (freezeman-tests--python-eval "[1, None]" nil)
                 "[1, None]"))
  ;; The names of django.db.models, of its functions and of the shell.
  (should (equal (freezeman-tests--python-eval "[Q, Lower, Count]" t)
                 '("Q" "Lower" "shell Count")))
  (should (equal (freezeman-tests--python-eval "samples()" t)
                 '(((id . 1) (name . "a") (n . 5))
                   ((id . 2) (name . :null) (n . 6)))))
  (let ((err (should-error (freezeman-tests--python-eval "1/0" t)
                           :type 'freezeman-manage-shell-eval-error)))
    (should (string-match-p "ZeroDivisionError" (cadr err)))))

(defun freezeman-tests--ready-shell-process ()
  "Return a pipe process with a buffer like a ready Django shell."
  (let ((buffer (generate-new-buffer " *freezeman-tests-shell*")))
    (with-current-buffer buffer
      (setq-local python-shell--first-prompt-received t))
    (make-pipe-process :name "freezeman-tests-shell" :buffer buffer
                       :noquery t)))

(ert-deftest freezeman-tests-shell-eval-reuses-shell ()
  "The command reuses a live shell, and starts one if it is dead."
  (require 'python)
  (let ((freezeman--manage-shell-process nil)
        (starts 0)
        (sent nil))
    (cl-letf (((symbol-function 'freezeman--start-manage-shell)
               (lambda (show)
                 (should-not show)
                 (setq starts (1+ starts))
                 (setq freezeman--manage-shell-process
                       (freezeman-tests--ready-shell-process))))
              ((symbol-function 'python-shell-send-string-no-output)
               (lambda (code process)
                 (push (cons code process) sent)
                 "x\nFREEZEMAN-EMACS:{\"ok\": true, \"value\": 3}")))
      (unwind-protect
          (progn
            (should (equal (freezeman-manage-shell-eval "1 + 2" t) 3))
            (should (equal (freezeman-manage-shell-eval "1 + 2" t) 3))
            (should (= starts 1))
            (should (eq (cdar sent) freezeman--manage-shell-process))
            (should (string-suffix-p "(\"1 + 2\", True)\n" (caar sent)))
            (delete-process freezeman--manage-shell-process)
            (freezeman-manage-shell-eval "1 + 2" t)
            (should (= starts 2)))
        (let ((buffer (process-buffer freezeman--manage-shell-process)))
          (delete-process freezeman--manage-shell-process)
          (kill-buffer buffer))))))

(ert-deftest freezeman-tests-shell-eval-start-timeout ()
  "The wait for the first prompt ends with a `user-error'."
  (require 'python)
  (let* ((buffer (generate-new-buffer " *freezeman-tests-shell*"))
         (process (make-pipe-process :name "freezeman-tests-shell"
                                     :buffer buffer :noquery t)))
    (unwind-protect
        (should-error (freezeman--wait-for-first-prompt process 0.2)
                      :type 'user-error)
      (delete-process process)
      (kill-buffer buffer))))

;;;; Tracked commands

(defun freezeman-tests--tracked-ids (thunk)
  "Call THUNK, and return the ids that `podman-lib-track' got, in order.
Skip the commands with no id."
  (let ((ids nil)
        (original (symbol-function 'podman-lib-track)))
    (cl-letf (((symbol-function 'podman-lib-track)
               (lambda (cmd)
                 (let ((id (podman-lib-command-id cmd)))
                   (when id
                     (push id ids)))
                 (funcall original cmd))))
      (funcall thunk))
    (nreverse ids)))

(ert-deftest freezeman-tests-exec-ids ()
  "The language servers have a fixed id."
  (should (equal (freezeman--language-server-id t) "freezeman-basedpyright"))
  (should (equal (freezeman--language-server-id nil)
                 "freezeman-typescript-language-server")))

(ert-deftest freezeman-tests-untracked-commands ()
  "The lookups, ESLint and the restore steps have no id."
  (let* ((stack (freezeman-tests--model-stack))
         (steps (freezeman--restore-steps stack "/b/x.gz" t t))
         (commands (append
                    (list (freezeman--mount-check-command stack "/srv/")
                          (freezeman--tools-check-command stack)
                          (freezeman--eslint-command stack "/w" "/w/a.js"))
                    (mapcar #'podman-lib-step-command steps))))
    (dolist (command commands)
      (should-not (podman-lib-command-id command))
      (should-not (podman-lib-command-stop command)))))

(ert-deftest freezeman-tests-track-server-and-npm ()
  "`async-shell-command' launches get tracked before they start."
  (let ((freezeman-project-root "/srv/freezeman"))
    (should (equal (freezeman-tests--tracked-ids
                    (lambda () (freezeman-tests--with-stubs
                                (freezeman-manage-runserver))))
                   '("freezeman-runserver")))
    (should (equal (freezeman-tests--tracked-ids
                    (lambda () (freezeman-tests--with-stubs
                                (freezeman-npm-start))))
                   '("freezeman-npm-start")))))

(ert-deftest freezeman-tests-track-django-shell ()
  (let* ((temp-root (make-temp-file "freezeman-tests-" t))
         (freezeman-project-root "/srv/freezeman")
         (freezeman-manage-shell-temp-directory
          (file-name-concat temp-root "emacs-tmp/")))
    (unwind-protect
        (should (equal (freezeman-tests--tracked-ids
                        (lambda () (freezeman-tests--with-stubs
                                    (freezeman-manage-shell))))
                       '("freezeman-django-shell")))
      (let ((buffer (get-buffer "*freezeman-tests-python*"))
            (kill-buffer-query-functions nil))
        (when buffer
          (kill-buffer buffer)))
      (delete-directory temp-root t))))

(ert-deftest freezeman-tests-track-psql-and-pytest ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (cl-letf (((symbol-function 'sql-postgres) #'ignore)
              ((symbol-function 'compile) #'ignore))
      (should (equal (freezeman-tests--tracked-ids
                      (lambda () (freezeman-tests--with-stubs
                                  (freezeman-podman-db-psql))))
                     '("freezeman-psql")))
      (should (equal (freezeman-tests--tracked-ids
                      (lambda () (with-temp-buffer
                                   (freezeman-tests--with-stubs
                                    (freezeman-pytest-all '("-x"))))))
                     '("freezeman-pytest"))))))

(ert-deftest freezeman-tests-track-eglot-contact ()
  (let ((freezeman-project-root "/srv/freezeman"))
    (dolist (case '((python-mode "freezeman-basedpyright")
                    (js-mode "freezeman-typescript-language-server")))
      (with-temp-buffer
        (delay-mode-hooks (funcall (car case)))
        (should (equal (freezeman-tests--tracked-ids
                        (lambda () (freezeman-tests--with-stubs
                                    (freezeman-eglot-contact t))))
                       (cdr case)))))))

(ert-deftest freezeman-tests-track-runner-launches ()
  "The installs start through `podman-lib'."
  (let ((freezeman-project-root "/srv/freezeman")
        (display-buffer-alist '((".*" display-buffer-no-window)))
        (freezeman-podman-dry-run nil))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (should (equal (freezeman-tests--tracked-ids
                          (lambda ()
                            (freezeman-tests--with-stubs
                             (freezeman-install-tools)
                             (freezeman-npm-ci))))
                         '("freezeman-install-tools" "freezeman-npm-ci")))
        (dolist (name '("*freezeman install tools*" "*freezeman npm ci*"))
          (freezeman--kill-buffer name))))))

;;; freezeman-tests.el ends here
