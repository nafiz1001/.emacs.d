;;; podman-runner-menu-tests.el --- Tests for podman-runner-menu.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/podman-runner -L lisp/podman-runner-menu -l lisp/podman-runner-menu/podman-runner-menu-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'podman-runner-menu)

(defconst podman-runner-menu-tests--spec
  '(:stacks ((dev :files ("compose.yaml" "compose.dev.yaml")
                  :project "app" :service "web" :command "bash")
             (prod :files ("compose.yaml")
                   :project "app" :service "backend" :command "sh")))
  "Declaration of the project of the tests.")

(defconst podman-runner-menu-tests--compose-dev
  '("-f" "/srv/app/compose.yaml" "-f" "/srv/app/compose.dev.yaml")
  "Compose arguments of the dev stack in the tests.")

(defconst podman-runner-menu-tests--compose-prod
  '("-f" "/srv/app/compose.yaml")
  "Compose arguments of the prod stack in the tests.")

(defun podman-runner-menu-tests--project (&optional workdir)
  "Return the project of the tests, in WORKDIR (default /srv/app/)."
  (podman-runner-menu-make-project podman-runner-menu-tests--spec
                                   (or workdir "/srv/app/")))

(defun podman-runner-menu-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*podman-runner events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun podman-runner-menu-tests--events-text (name)
  "Return the text of the events buffer for the project directory NAME."
  (let* ((buffer-name (format "*podman-runner events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro podman-runner-menu-tests--dry (&rest body)
  "Run BODY in a dry run of the dev stack of the project in /srv/app/."
  (declare (indent 0))
  `(let* ((podman-runner-menu--active (podman-runner-menu-tests--project))
          (podman-runner-menu--selected (make-hash-table :test 'equal))
          (podman-runner-menu-dry-run t))
     (podman-runner-menu-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (podman-runner-menu-tests--kill-events-buffers)))))

(defun podman-runner-menu-tests--compose (stack &rest words)
  "Return the words of podman-compose for STACK followed by WORDS."
  (let ((files (if (eq stack 'prod)
                   podman-runner-menu-tests--compose-prod
                 podman-runner-menu-tests--compose-dev)))
    (append '("podman-compose") files words)))

;;;; Model

(ert-deftest podman-runner-menu-tests-spec-valid ()
  (should (podman-runner-menu-project-spec-p podman-runner-menu-tests--spec))
  (should (podman-runner-menu-project-spec-p
           '(:stacks ((only :files ("a.yaml") :project "p"))))))

(ert-deftest podman-runner-menu-tests-spec-invalid ()
  (dolist (spec '(nil
                  :stacks
                  (:stacks)
                  (:stacks nil)
                  (:other ((a :files ("a") :project "p")))
                  (:stacks ((a :files ("a") :project "p")) :more 1)
                  (:stacks (a))
                  (:stacks (("a" :files ("a") :project "p")))
                  (:stacks ((nil :files ("a") :project "p")))
                  (:stacks ((a :project "p")))
                  (:stacks ((a :files ("a"))))
                  (:stacks ((a :files "a" :project "p")))
                  (:stacks ((a :files (1) :project "p")))
                  (:stacks ((a :files ("a") :project p)))
                  (:stacks ((a :files ("a") :project "p" :service 1)))
                  (:stacks ((a :files ("a") :project "p" :extra "x")))
                  (:stacks ((a :files ("a") :project "p" :service)))
                  (:stacks ((a :files ("a") . "p")))))
    (should-not (podman-runner-menu-project-spec-p spec))))

(ert-deftest podman-runner-menu-tests-make-project ()
  "A relative file is relative to the workdir.  The name is the directory."
  (let* ((project (podman-runner-menu-tests--project))
         (dev (podman-runner-menu-project-entry project 'dev))
         (prod (podman-runner-menu-project-entry project 'prod))
         (stack (podman-runner-menu-entry-stack dev)))
    (should (equal (podman-runner-menu-project-workdir project) "/srv/app/"))
    (should (equal (podman-runner-menu-project-name project) "app"))
    (should (equal (mapcar #'podman-runner-menu-entry-name
                           (podman-runner-menu-project-entries project))
                   '(dev prod)))
    (should (equal (podman-runner-stack-files stack)
                   '("/srv/app/compose.yaml" "/srv/app/compose.dev.yaml")))
    (should (equal (podman-runner-stack-project stack) "app"))
    (should (equal (podman-runner-menu-entry-service dev) "web"))
    (should (equal (podman-runner-menu-entry-command prod) "sh"))))

(ert-deftest podman-runner-menu-tests-make-project-optional ()
  "The service and the command are optional."
  (let* ((project (podman-runner-menu-make-project
                   '(:stacks ((only :files ("/abs/a.yaml") :project "p")))
                   "/srv/free man"))
         (entry (podman-runner-menu-project-entry project 'only)))
    (should-not (podman-runner-menu-entry-service entry))
    (should-not (podman-runner-menu-entry-command entry))
    (should (equal (podman-runner-menu-project-name project) "free man"))
    (should (equal (podman-runner-stack-files
                    (podman-runner-menu-entry-stack entry))
                   '("/abs/a.yaml")))))

(ert-deftest podman-runner-menu-tests-make-project-errors ()
  (should-error (podman-runner-menu-make-project '(:stacks) "/srv/app/")
                :type 'error)
  (should-error (podman-runner-menu-make-project
                 podman-runner-menu-tests--spec nil)
                :type 'wrong-type-argument))

(ert-deftest podman-runner-menu-tests-project-entry ()
  "An unknown name or nil gives the first entry, the default stack."
  (let ((project (podman-runner-menu-tests--project)))
    (should (eq (podman-runner-menu-entry-name
                 (podman-runner-menu-project-entry project 'prod))
                'prod))
    (should (eq (podman-runner-menu-entry-name
                 (podman-runner-menu-project-entry project nil))
                'dev))
    (should (eq (podman-runner-menu-entry-name
                 (podman-runner-menu-project-entry project 'unknown))
                'dev))))

(ert-deftest podman-runner-menu-tests-next-entry-name ()
  (let ((project (podman-runner-menu-tests--project)))
    (should (eq (podman-runner-menu-next-entry-name project 'dev) 'prod))
    (should (eq (podman-runner-menu-next-entry-name project 'prod) 'dev))
    ;; No name: the default stack is the current one.
    (should (eq (podman-runner-menu-next-entry-name project nil) 'prod)))
  (let ((single (podman-runner-menu-make-project
                 '(:stacks ((only :files ("a.yaml") :project "p")))
                 "/srv/app/")))
    (should (eq (podman-runner-menu-next-entry-name single 'only) 'only))))

(ert-deftest podman-runner-menu-tests-model-args ()
  (should (equal (podman-runner-menu-in-service-args "exec" '("-T") "dev"
                                                     '("ls" "-l"))
                 '("exec" "-T" "dev" "ls" "-l")))
  (should (equal (podman-runner-menu-color-logs-args '("a" "b"))
                 '("logs" "-f" "--names" "--color" "a" "b"))))

(ert-deftest podman-runner-menu-tests-exec-id ()
  "The id has only the characters that podman-runner allows."
  (should (equal (podman-runner-menu-exec-id "app" "db")
                 "podman-runner-menu-exec-app-db"))
  (should (equal (podman-runner-menu-exec-id "free man" "web.1")
                 "podman-runner-menu-exec-free-man-web-1"))
  (should (podman-runner--id-valid-p
           (podman-runner-menu-exec-id "free man" "web.1"))))

(ert-deftest podman-runner-menu-tests-buffer-name ()
  (should (equal (podman-runner-menu-buffer-name "app" "up")
                 "*podman-runner-menu app: up*")))

(ert-deftest podman-runner-menu-tests-view-text ()
  (should (equal (podman-runner-menu--stack-description 'dev) "Stack: dev"))
  (should (equal (podman-runner-menu--stack-detail 'prod) "(prod)")))

;;;; Controller: the project of a directory

(ert-deftest podman-runner-menu-tests-safe-local-variable ()
  (should (eq (get 'podman-runner-menu-project 'safe-local-variable)
              #'podman-runner-menu-project-spec-p)))

(defvar podman-runner-menu-tests--found nil
  "The project that `podman-runner-menu-tests--find' returns.")

(defvar podman-runner-menu-tests--directories nil
  "The directories that the lookup functions of the tests got.")

(defun podman-runner-menu-tests--find-nothing (directory)
  "Lookup function of the tests that finds nothing.  Record DIRECTORY."
  (push directory podman-runner-menu-tests--directories)
  nil)

(defun podman-runner-menu-tests--find (directory)
  "Lookup function of the tests that finds a project.  Record DIRECTORY."
  (push directory podman-runner-menu-tests--directories)
  podman-runner-menu-tests--found)

(defun podman-runner-menu-tests--find-unreached (_directory)
  "Lookup function of the tests that must not run."
  (error "A lookup function ran after a project was found"))

(ert-deftest podman-runner-menu-tests-find-project-hook ()
  "The first project that a function returns wins."
  (let* ((podman-runner-menu-tests--found (podman-runner-menu-tests--project))
         (podman-runner-menu-tests--directories nil)
         (podman-runner-menu-project-functions
          (list #'podman-runner-menu-tests--find-nothing
                #'podman-runner-menu-tests--find
                #'podman-runner-menu-tests--find-unreached)))
    (should (eq (podman-runner-menu-find-project "/srv/app/src/")
                podman-runner-menu-tests--found))
    (should (equal podman-runner-menu-tests--directories
                   '("/srv/app/src/" "/srv/app/src/")))))

(ert-deftest podman-runner-menu-tests-find-project-none ()
  (let ((podman-runner-menu-project-functions
         (list #'podman-runner-menu-tests--find-nothing)))
    (should-error (podman-runner-menu-find-project "/srv/app/")
                  :type 'user-error))
  (let ((podman-runner-menu-project-functions nil))
    (should-error (podman-runner-menu-find-project "/srv/app/")
                  :type 'user-error)))

(ert-deftest podman-runner-menu-tests-default-lookup-function ()
  (should (memq #'podman-runner-menu-project-from-variable
                (default-value 'podman-runner-menu-project-functions))))

(defun podman-runner-menu-tests--dir-locals-file (_file)
  "Stub of `dir-locals-find-file': a dir-locals file in /srv/app/."
  "/srv/app/.dir-locals.el")

(defun podman-runner-menu-tests--dir-locals-class (_file)
  "Stub of `dir-locals-find-file': a directory class for /srv/app."
  (list "/srv/app" 'app 0))

(ert-deftest podman-runner-menu-tests-from-variable ()
  "The workdir is the directory of the dir-locals file or class."
  (let ((podman-runner-menu-project podman-runner-menu-tests--spec))
    (cl-letf (((symbol-function 'dir-locals-find-file)
               #'podman-runner-menu-tests--dir-locals-file))
      (let ((project (podman-runner-menu-project-from-variable
                      "/srv/app/src/")))
        (should (equal (podman-runner-menu-project-workdir project)
                       "/srv/app/"))
        (should (equal (podman-runner-menu-project-name project) "app"))))
    (cl-letf (((symbol-function 'dir-locals-find-file)
               #'podman-runner-menu-tests--dir-locals-class))
      (let ((project (podman-runner-menu-project-from-variable
                      "/srv/app/src/")))
        (should (equal (podman-runner-menu-project-workdir project)
                       "/srv/app/"))))
    ;; The value is not from a dir-locals file: use the directory.
    (cl-letf (((symbol-function 'dir-locals-find-file) #'ignore))
      (let ((project (podman-runner-menu-project-from-variable
                      "/srv/other/")))
        (should (equal (podman-runner-menu-project-workdir project)
                       "/srv/other/"))))))

(ert-deftest podman-runner-menu-tests-from-variable-unset ()
  (let ((podman-runner-menu-project nil))
    (should-not (podman-runner-menu-project-from-variable "/srv/app/"))))

(ert-deftest podman-runner-menu-tests-from-variable-invalid ()
  "An invalid value signals an error, so the user sees the mistake."
  (let ((podman-runner-menu-project '(:stacks)))
    (cl-letf (((symbol-function 'dir-locals-find-file) #'ignore))
      (should-error (podman-runner-menu-project-from-variable "/srv/app/")
                    :type 'error))))

(defvar podman-runner-menu-tests--opened nil
  "The projects that the stub of the menu prefix got, last first.")

(defun podman-runner-menu-tests--record-open ()
  "Stub of `podman-runner-menu-prefix'.  Record the active project."
  (push podman-runner-menu--active podman-runner-menu-tests--opened))

(ert-deftest podman-runner-menu-tests-open-command ()
  "`podman-runner-menu' finds the project of `default-directory'.
`podman-runner-menu-open' opens a given project."
  (let* ((podman-runner-menu--active nil)
         (podman-runner-menu-tests--opened nil)
         (podman-runner-menu-tests--found (podman-runner-menu-tests--project))
         (podman-runner-menu-tests--directories nil)
         (default-directory "/srv/app/src/")
         (podman-runner-menu-project-functions
          (list #'podman-runner-menu-tests--find)))
    (cl-letf (((symbol-function 'podman-runner-menu-prefix)
               #'podman-runner-menu-tests--record-open))
      (podman-runner-menu)
      (should (equal podman-runner-menu-tests--opened
                     (list podman-runner-menu-tests--found)))
      (should (equal podman-runner-menu-tests--directories
                     '("/srv/app/src/")))
      (let ((other (podman-runner-menu-tests--project "/srv/other/")))
        (podman-runner-menu-open other)
        (should (eq podman-runner-menu--active other))
        (should (eq (car podman-runner-menu-tests--opened) other)))
      (should-error (podman-runner-menu-open "/srv/app/")
                    :type 'wrong-type-argument))))

(ert-deftest podman-runner-menu-tests-menu-keys ()
  "Each key of the menu runs its command.  The menu has no project key."
  (pcase-dolist (`(,key ,expected)
                 '(("s" podman-runner-menu-next-stack)
                   ("u" podman-runner-menu-up-menu)
                   ("d" podman-runner-menu-down)
                   ("S" podman-runner-menu-stop)
                   ("b" podman-runner-menu-build-menu)
                   ("p" podman-runner-menu-ps)
                   ("l" podman-runner-menu-logs-menu)
                   ("e" podman-runner-menu-exec-menu)
                   ("r" podman-runner-menu-run-menu)
                   ("P" podman-runner-menu-containers)
                   ("i" podman-runner-menu-images)
                   ("v" podman-runner-menu-volumes)
                   ("I" podman-runner-menu-inspect-log-config)
                   ("c" podman-runner-menu-cgroup-manager)
                   ("L" podman-runner-menu-color-logs-menu)
                   ("E" podman-runner-menu-events-buffer)))
    ;; The layout format changes between transient versions: a list or
    ;; a vector, with the properties at different places.
    (let* ((suffix (transient-get-suffix 'podman-runner-menu-prefix key))
           (spec (if (vectorp suffix) (append suffix nil) suffix))
           (words (flatten-tree spec))
           (command (cadr (memq :command words))))
      (should (eq command expected))))
  (dolist (key '("R" "t" "D" "V"))
    (should-not (ignore-errors
                  (transient-get-suffix 'podman-runner-menu-prefix key)))))

;;;; Controller: the commands

(ert-deftest podman-runner-menu-tests-compose-up ()
  (podman-runner-menu-tests--dry
    (should (equal (podman-runner-menu-up '("-d") '("db"))
                   (podman-runner-menu-tests--compose 'dev "up" "-d" "db")))
    (should (equal (podman-runner-menu-up '("-d" "--no-recreate") nil)
                   (podman-runner-menu-tests--compose
                    'dev "up" "-d" "--no-recreate")))))

(ert-deftest podman-runner-menu-tests-prod-stack ()
  "The prod stack has only its own files."
  (podman-runner-menu-tests--dry
    (puthash "/srv/app/" 'prod podman-runner-menu--selected)
    (should (equal (podman-runner-menu-up '("-d") nil)
                   (podman-runner-menu-tests--compose 'prod "up" "-d")))))

(defun podman-runner-menu-tests--stack-files (stack)
  "Stub of `podman-runner-services'.  Return the files of STACK."
  (podman-runner-stack-files stack))

(ert-deftest podman-runner-menu-tests-services ()
  "The services come from the compose files of the selected stack."
  (podman-runner-menu-tests--dry
    (cl-letf (((symbol-function 'podman-runner-services)
               #'podman-runner-menu-tests--stack-files))
      (should (equal (podman-runner-menu--services)
                     '("/srv/app/compose.yaml" "/srv/app/compose.dev.yaml")))
      (puthash "/srv/app/" 'prod podman-runner-menu--selected)
      (should (equal (podman-runner-menu--services)
                     '("/srv/app/compose.yaml"))))))

(ert-deftest podman-runner-menu-tests-next-stack ()
  "The switch cycles through the stacks and keeps the choice for each project."
  (let* ((podman-runner-menu--active (podman-runner-menu-tests--project))
         (other (podman-runner-menu-tests--project "/srv/other/"))
         (podman-runner-menu--selected (make-hash-table :test 'equal)))
    (should (string-match-p "dev" (podman-runner-menu--switch-description)))
    (podman-runner-menu-next-stack)
    (should (string-match-p "prod" (podman-runner-menu--switch-description)))
    ;; Another project keeps its own stack.
    (let ((podman-runner-menu--active other))
      (should (string-match-p "dev"
                              (podman-runner-menu--switch-description))))
    (podman-runner-menu-next-stack)
    (should (string-match-p "dev" (podman-runner-menu--switch-description)))))

(ert-deftest podman-runner-menu-tests-compose-commands ()
  (podman-runner-menu-tests--dry
    (should (equal (podman-runner-menu-down)
                   (podman-runner-menu-tests--compose 'dev "down")))
    (should (equal (podman-runner-menu-stop '("web"))
                   (podman-runner-menu-tests--compose 'dev "stop" "web")))
    (should (equal (podman-runner-menu-build '("--pull" "--no-cache") '("db"))
                   (podman-runner-menu-tests--compose
                    'dev "build" "--pull" "--no-cache" "db")))
    (should (equal (podman-runner-menu-ps)
                   (podman-runner-menu-tests--compose 'dev "ps")))
    (should (equal (podman-runner-menu-logs '("-f" "-n") '("db" "web"))
                   (podman-runner-menu-tests--compose
                    'dev "logs" "-f" "-n" "db" "web")))))

(ert-deftest podman-runner-menu-tests-exec-and-run ()
  (podman-runner-menu-tests--dry
    (should (equal (podman-runner-menu-exec '("-T") "db" "psql -U \"a b\"")
                   (podman-runner-menu-tests--compose
                    'dev "exec" "-e"
                    "PODMAN_RUNNER_ID=podman-runner-menu-exec-app-db"
                    "-T" "db" "psql" "-U" "a b")))
    (should (equal (podman-runner-menu-exec nil "web" "bash")
                   (podman-runner-menu-tests--compose
                    'dev "exec" "-e"
                    "PODMAN_RUNNER_ID=podman-runner-menu-exec-app-web"
                    "web" "bash")))
    (should (equal (podman-runner-menu-run '("--rm" "--no-deps") "web" "ls")
                   (podman-runner-menu-tests--compose
                    'dev "run" "--rm" "--no-deps" "web" "ls")))))

(defvar podman-runner-menu-tests--prompts nil
  "The (FUNCTION . DEFAULT) pairs that the stubs of the prompts recorded.")

(defun podman-runner-menu-tests--completing-read
    (_prompt collection _predicate _require-match _initial _history default)
  "Stub of `completing-read'.  Record DEFAULT, return the first of COLLECTION."
  (push (cons 'service default) podman-runner-menu-tests--prompts)
  (car collection))

(defun podman-runner-menu-tests--read-string
    (_prompt _initial _history default)
  "Stub of `read-string'.  Record DEFAULT and return it."
  (push (cons 'command default) podman-runner-menu-tests--prompts)
  default)

(ert-deftest podman-runner-menu-tests-read-in-service-defaults ()
  "The exec and run menus propose the service and the command of the stack."
  (podman-runner-menu-tests--dry
    (let ((podman-runner-menu-tests--prompts nil))
      (cl-letf (((symbol-function 'podman-runner-services)
                 (lambda (_stack) '("db" "web" "backend")))
                ((symbol-function 'transient-args) (lambda (_menu) '("-T")))
                ((symbol-function 'completing-read)
                 #'podman-runner-menu-tests--completing-read)
                ((symbol-function 'read-string)
                 #'podman-runner-menu-tests--read-string))
        (should (equal (podman-runner-menu--read-in-service
                        'podman-runner-menu-exec-menu)
                       '(("-T") "db" "bash")))
        (puthash "/srv/app/" 'prod podman-runner-menu--selected)
        (should (equal (podman-runner-menu--read-in-service
                        'podman-runner-menu-exec-menu)
                       '(("-T") "db" "sh")))
        (should (equal (reverse podman-runner-menu-tests--prompts)
                       '((service . "web") (command . "bash")
                         (service . "backend") (command . "sh"))))))))

(ert-deftest podman-runner-menu-tests-podman-commands ()
  (podman-runner-menu-tests--dry
    (should (equal (podman-runner-menu-containers) '("podman" "ps" "-a")))
    (should (equal (podman-runner-menu-images) '("podman" "images")))
    (should (equal (podman-runner-menu-volumes) '("podman" "volume" "ls")))
    (should (equal (podman-runner-menu-inspect-log-config "app_db_1")
                   '("podman" "inspect" "--format"
                     "{{.HostConfig.LogConfig}}" "app_db_1")))
    (should (equal (podman-runner-menu-cgroup-manager)
                   '("podman" "info" "--format"
                     "{{.Host.CgroupManager}}")))))

(defun podman-runner-menu-tests--stub-ps (names stderr-text calls)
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

(defmacro podman-runner-menu-tests--with-ps (names stderr-text calls &rest body)
  "Run BODY with `call-process' stubbed as in `podman-runner-menu-tests--stub-ps'."
  (declare (indent 3))
  `(let ((stub (podman-runner-menu-tests--stub-ps ,names ,stderr-text ,calls)))
     (cl-letf (((symbol-function 'call-process) stub)
               ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
       ,@body)))

(ert-deftest podman-runner-menu-tests-color-logs ()
  (podman-runner-menu-tests--dry
    (let ((calls (cons nil nil)))
      (podman-runner-menu-tests--with-ps '("a_db_1" "a_web_1") "" calls
        (should (equal (podman-runner-menu-color-logs '("a_db_1" "a_web_1"))
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_web_1")))
        ;; The selected containers need no lookup.
        (should-not (car calls))
        (should (equal (podman-runner-menu-color-logs nil)
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_web_1")))
        (should (equal (cdr calls)
                       '("ps" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=app")))))))

(ert-deftest podman-runner-menu-tests-color-logs-none-running ()
  (podman-runner-menu-tests--dry
    (let ((calls (cons nil nil)))
      (podman-runner-menu-tests--with-ps nil "" calls
        (should-error (podman-runner-menu-color-logs nil)
                      :type 'user-error)))))

(defvar podman-runner-menu-tests--log-hook-buffers nil
  "Buffers where `podman-runner-menu-tests--record-log-hook' ran.")

(defun podman-runner-menu-tests--record-log-hook ()
  "Record the current buffer in `podman-runner-menu-tests--log-hook-buffers'."
  (push (current-buffer) podman-runner-menu-tests--log-hook-buffers))

(defun podman-runner-menu-tests--make-process (&rest args)
  "Stub of `make-process'.  Return a pipe process in the buffer of ARGS."
  (make-pipe-process :name "podman-runner-menu-tests-process"
                     :buffer (plist-get args :buffer)
                     :noquery t))

(defun podman-runner-menu-tests--delete-processes ()
  "Delete the processes that the tests made."
  (dolist (process (process-list))
    (when (string-match-p
           "\\`\\(?:podman-runner-menu-tests-process\\|podman-runner-stderr\\)"
           (process-name process))
      (delete-process process))))

(ert-deftest podman-runner-menu-tests-logs-log-hook ()
  "`podman-runner-menu-log-buffer-hook' runs in the buffer of the logs."
  (let* ((podman-runner-menu--active (podman-runner-menu-tests--project))
         (podman-runner-menu--selected (make-hash-table :test 'equal))
         (podman-runner-menu-dry-run nil)
         (podman-runner-menu-log-buffer-hook
          (list #'podman-runner-menu-tests--record-log-hook))
         (podman-runner-menu-tests--log-hook-buffers nil)
         (buffer-name "*podman-runner-menu app: logs*"))
    (podman-runner-menu-tests--kill-events-buffers)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'executable-find) #'identity)
                    ((symbol-function 'make-process)
                     #'podman-runner-menu-tests--make-process)
                    ((symbol-function 'pop-to-buffer) #'ignore))
            (podman-runner-menu-logs '("-f") '("web")))
          (should (equal podman-runner-menu-tests--log-hook-buffers
                         (list (get-buffer buffer-name)))))
      (podman-runner-menu-tests--delete-processes)
      (podman-runner-menu-tests--kill-events-buffers)
      (when (get-buffer buffer-name)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer-name))))))

(ert-deftest podman-runner-menu-tests-logs-dry-run-no-log-hook ()
  "A dry run of the logs starts no buffer, so the hook does not run."
  (let ((podman-runner-menu-log-buffer-hook
         (list #'podman-runner-menu-tests--record-log-hook))
        (podman-runner-menu-tests--log-hook-buffers nil))
    (podman-runner-menu-tests--dry
      (podman-runner-menu-logs '("-f") '("web")))
    (should-not podman-runner-menu-tests--log-hook-buffers)))

(ert-deftest podman-runner-menu-tests-events-dry-run ()
  "Two dry runs make two entries with the quoted commands."
  (let ((podman-runner-menu--selected (make-hash-table :test 'equal))
        (podman-runner-menu--active
         (podman-runner-menu-tests--project "/srv/free man/"))
        (podman-runner-menu-dry-run t))
    (podman-runner-menu-tests--kill-events-buffers)
    (cl-letf (((symbol-function 'message) #'ignore))
      (unwind-protect
          (progn
            (podman-runner-menu-images)
            (podman-runner-menu-up '("-d") '("db"))
            (let* ((text (podman-runner-menu-tests--events-text "free man"))
                   (entries (split-string text "^\\[dry run\\]" t)))
              (should (= (length entries) 2))
              (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
              (should (string-match-p "^podman images$" text))
              (should (string-match-p
                       "^podman-compose -f /srv/free\\\\ man/compose.yaml .* up -d db$"
                       text))))
        (podman-runner-menu-tests--kill-events-buffers)))))

(ert-deftest podman-runner-menu-tests-events-buffer-command ()
  "The command shows the events buffer of the selected stack."
  (podman-runner-menu-tests--dry
    (let ((shown nil))
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (buffer) (setq shown buffer))))
        (podman-runner-menu-events-buffer)
        (should (equal (buffer-name shown) "*podman-runner events: app*"))))))

(provide 'podman-runner-menu-tests)

;;; podman-runner-menu-tests.el ends here
