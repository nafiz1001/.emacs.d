;;; podman-menu-tests.el --- Tests for podman-menu.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/podman-lib -L lisp/podman-menu -l lisp/podman-menu/podman-menu-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'podman-menu)

(defconst podman-menu-tests--spec
  '(:stacks ((dev :files ("compose.yaml" "compose.dev.yaml")
                  :project "app" :service "web" :command "bash")
             (prod :files ("compose.yaml")
                   :project "app" :service "backend" :command "sh")))
  "Declaration of the project of the tests.")

(defconst podman-menu-tests--compose-dev
  '("-f" "/srv/app/compose.yaml" "-f" "/srv/app/compose.dev.yaml")
  "Compose arguments of the dev stack in the tests.")

(defconst podman-menu-tests--compose-prod
  '("-f" "/srv/app/compose.yaml")
  "Compose arguments of the prod stack in the tests.")

(defun podman-menu-tests--project (&optional workdir)
  "Return the project of the tests, in WORKDIR (default /srv/app/)."
  (podman-menu-make-project podman-menu-tests--spec
                            (or workdir "/srv/app/")))

(defun podman-menu-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*podman-lib events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun podman-menu-tests--events-text (name)
  "Return the text of the events buffer for the project directory NAME."
  (let* ((buffer-name (format "*podman-lib events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro podman-menu-tests--dry (&rest body)
  "Run BODY in a dry run of the dev stack of the project in /srv/app/."
  (declare (indent 0))
  `(let* ((podman-menu--active (podman-menu-tests--project))
          (podman-menu--selected (make-hash-table :test 'equal))
          (podman-menu-dry-run t))
     (podman-menu-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (podman-menu-tests--kill-events-buffers)))))

(defun podman-menu-tests--compose (stack &rest words)
  "Return the words of podman-compose for STACK followed by WORDS."
  (let ((files (if (eq stack 'prod)
                   podman-menu-tests--compose-prod
                 podman-menu-tests--compose-dev)))
    (append '("podman-compose") files words)))

;;;; Model

(ert-deftest podman-menu-tests-spec-valid ()
  (should (podman-menu-project-spec-p podman-menu-tests--spec))
  (should (podman-menu-project-spec-p
           '(:stacks ((only :files ("a.yaml") :project "p"))))))

(ert-deftest podman-menu-tests-spec-invalid ()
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
    (should-not (podman-menu-project-spec-p spec))))

(ert-deftest podman-menu-tests-make-project ()
  "A relative file is relative to the workdir.  The name is the directory."
  (let* ((project (podman-menu-tests--project))
         (dev (podman-menu-project-entry project 'dev))
         (prod (podman-menu-project-entry project 'prod))
         (stack (podman-menu-entry-stack dev)))
    (should (equal (podman-menu-project-workdir project) "/srv/app/"))
    (should (equal (podman-menu-project-name project) "app"))
    (should (equal (mapcar #'podman-menu-entry-name
                           (podman-menu-project-entries project))
                   '(dev prod)))
    (should (equal (podman-lib-stack-files stack)
                   '("/srv/app/compose.yaml" "/srv/app/compose.dev.yaml")))
    (should (equal (podman-lib-stack-project stack) "app"))
    (should (equal (podman-menu-entry-service dev) "web"))
    (should (equal (podman-menu-entry-command prod) "sh"))))

(ert-deftest podman-menu-tests-make-project-optional ()
  "The service and the command are optional."
  (let* ((project (podman-menu-make-project
                   '(:stacks ((only :files ("/abs/a.yaml") :project "p")))
                   "/srv/free man"))
         (entry (podman-menu-project-entry project 'only)))
    (should-not (podman-menu-entry-service entry))
    (should-not (podman-menu-entry-command entry))
    (should (equal (podman-menu-project-name project) "free man"))
    (should (equal (podman-lib-stack-files
                    (podman-menu-entry-stack entry))
                   '("/abs/a.yaml")))))

(ert-deftest podman-menu-tests-make-project-errors ()
  (should-error (podman-menu-make-project '(:stacks) "/srv/app/")
                :type 'error)
  (should-error (podman-menu-make-project
                 podman-menu-tests--spec nil)
                :type 'wrong-type-argument))

(ert-deftest podman-menu-tests-project-entry ()
  "An unknown name or nil gives the first entry, the default stack."
  (let ((project (podman-menu-tests--project)))
    (should (eq (podman-menu-entry-name
                 (podman-menu-project-entry project 'prod))
                'prod))
    (should (eq (podman-menu-entry-name
                 (podman-menu-project-entry project nil))
                'dev))
    (should (eq (podman-menu-entry-name
                 (podman-menu-project-entry project 'unknown))
                'dev))))

(ert-deftest podman-menu-tests-next-entry-name ()
  (let ((project (podman-menu-tests--project)))
    (should (eq (podman-menu-next-entry-name project 'dev) 'prod))
    (should (eq (podman-menu-next-entry-name project 'prod) 'dev))
    ;; No name: the default stack is the current one.
    (should (eq (podman-menu-next-entry-name project nil) 'prod)))
  (let ((single (podman-menu-make-project
                 '(:stacks ((only :files ("a.yaml") :project "p")))
                 "/srv/app/")))
    (should (eq (podman-menu-next-entry-name single 'only) 'only))))

(ert-deftest podman-menu-tests-model-args ()
  (should (equal (podman-menu-in-service-args "exec" '("-T") "dev"
                                              '("ls" "-l"))
                 '("exec" "-T" "dev" "ls" "-l")))
  (should (equal (podman-menu-color-logs-args '("a" "b"))
                 '("logs" "-f" "--names" "--color" "a" "b"))))

(ert-deftest podman-menu-tests-exec-id ()
  "The id has only the characters that podman-lib allows."
  (should (equal (podman-menu-exec-id "app" "db")
                 "podman-menu-exec-app-db"))
  (should (equal (podman-menu-exec-id "free man" "web.1")
                 "podman-menu-exec-free-man-web-1"))
  (should (podman-lib--id-valid-p
           (podman-menu-exec-id "free man" "web.1"))))

(ert-deftest podman-menu-tests-buffer-name ()
  (should (equal (podman-menu-buffer-name "app" "up")
                 "*podman-menu app: up*")))

(ert-deftest podman-menu-tests-view-text ()
  (should (equal (podman-menu--stack-description 'dev) "Stack: dev"))
  (should (equal (podman-menu--stack-detail 'prod) "(prod)")))

;;;; Controller: the project of a directory

(ert-deftest podman-menu-tests-safe-local-variable ()
  (should (eq (get 'podman-menu-project 'safe-local-variable)
              #'podman-menu-project-spec-p)))

(defvar podman-menu-tests--found nil
  "The project that `podman-menu-tests--find' returns.")

(defvar podman-menu-tests--directories nil
  "The directories that the lookup functions of the tests got.")

(defun podman-menu-tests--find-nothing (directory)
  "Lookup function of the tests that finds nothing.  Record DIRECTORY."
  (push directory podman-menu-tests--directories)
  nil)

(defun podman-menu-tests--find (directory)
  "Lookup function of the tests that finds a project.  Record DIRECTORY."
  (push directory podman-menu-tests--directories)
  podman-menu-tests--found)

(defun podman-menu-tests--find-unreached (_directory)
  "Lookup function of the tests that must not run."
  (error "A lookup function ran after a project was found"))

(ert-deftest podman-menu-tests-find-project-hook ()
  "The first project that a function returns wins."
  (let* ((podman-menu-tests--found (podman-menu-tests--project))
         (podman-menu-tests--directories nil)
         (podman-menu-project-functions
          (list #'podman-menu-tests--find-nothing
                #'podman-menu-tests--find
                #'podman-menu-tests--find-unreached)))
    (should (eq (podman-menu-find-project "/srv/app/src/")
                podman-menu-tests--found))
    (should (equal podman-menu-tests--directories
                   '("/srv/app/src/" "/srv/app/src/")))))

(ert-deftest podman-menu-tests-find-project-none ()
  (let ((podman-menu-project-functions
         (list #'podman-menu-tests--find-nothing)))
    (should-error (podman-menu-find-project "/srv/app/")
                  :type 'user-error))
  (let ((podman-menu-project-functions nil))
    (should-error (podman-menu-find-project "/srv/app/")
                  :type 'user-error)))

(ert-deftest podman-menu-tests-default-lookup-function ()
  (should (memq #'podman-menu-project-from-variable
                (default-value 'podman-menu-project-functions))))

(defun podman-menu-tests--dir-locals-file (_file)
  "Stub of `dir-locals-find-file': a dir-locals file in /srv/app/."
  "/srv/app/.dir-locals.el")

(defun podman-menu-tests--dir-locals-class (_file)
  "Stub of `dir-locals-find-file': a directory class for /srv/app."
  (list "/srv/app" 'app 0))

(ert-deftest podman-menu-tests-from-variable ()
  "The workdir is the directory of the dir-locals file or class."
  (let ((podman-menu-project podman-menu-tests--spec))
    (cl-letf (((symbol-function 'dir-locals-find-file)
               #'podman-menu-tests--dir-locals-file))
      (let ((project (podman-menu-project-from-variable
                      "/srv/app/src/")))
        (should (equal (podman-menu-project-workdir project)
                       "/srv/app/"))
        (should (equal (podman-menu-project-name project) "app"))))
    (cl-letf (((symbol-function 'dir-locals-find-file)
               #'podman-menu-tests--dir-locals-class))
      (let ((project (podman-menu-project-from-variable
                      "/srv/app/src/")))
        (should (equal (podman-menu-project-workdir project)
                       "/srv/app/"))))
    ;; The value is not from a dir-locals file: use the directory.
    (cl-letf (((symbol-function 'dir-locals-find-file) #'ignore))
      (let ((project (podman-menu-project-from-variable
                      "/srv/other/")))
        (should (equal (podman-menu-project-workdir project)
                       "/srv/other/"))))))

(ert-deftest podman-menu-tests-from-variable-unset ()
  (let ((podman-menu-project nil))
    (should-not (podman-menu-project-from-variable "/srv/app/"))))

(ert-deftest podman-menu-tests-from-variable-invalid ()
  "An invalid value signals an error, so the user sees the mistake."
  (let ((podman-menu-project '(:stacks)))
    (cl-letf (((symbol-function 'dir-locals-find-file) #'ignore))
      (should-error (podman-menu-project-from-variable "/srv/app/")
                    :type 'error))))

(defvar podman-menu-tests--opened nil
  "The projects that the stub of the menu prefix got, last first.")

(defun podman-menu-tests--record-open ()
  "Stub of `podman-menu-prefix'.  Record the active project."
  (push podman-menu--active podman-menu-tests--opened))

(ert-deftest podman-menu-tests-open-command ()
  "`podman-menu' finds the project of `default-directory'.
`podman-menu-open' opens a given project."
  (let* ((podman-menu--active nil)
         (podman-menu-tests--opened nil)
         (podman-menu-tests--found (podman-menu-tests--project))
         (podman-menu-tests--directories nil)
         (default-directory "/srv/app/src/")
         (podman-menu-project-functions
          (list #'podman-menu-tests--find)))
    (cl-letf (((symbol-function 'podman-menu-prefix)
               #'podman-menu-tests--record-open))
      (podman-menu)
      (should (equal podman-menu-tests--opened
                     (list podman-menu-tests--found)))
      (should (equal podman-menu-tests--directories
                     '("/srv/app/src/")))
      (let ((other (podman-menu-tests--project "/srv/other/")))
        (podman-menu-open other)
        (should (eq podman-menu--active other))
        (should (eq (car podman-menu-tests--opened) other)))
      (should-error (podman-menu-open "/srv/app/")
                    :type 'wrong-type-argument))))

(ert-deftest podman-menu-tests-menu-keys ()
  "Each key of the menu runs its command.  The menu has no project key."
  (pcase-dolist (`(,key ,expected)
                 '(("s" podman-menu-next-stack)
                   ("u" podman-menu-up-menu)
                   ("d" podman-menu-down)
                   ("S" podman-menu-stop)
                   ("b" podman-menu-build-menu)
                   ("p" podman-menu-ps)
                   ("l" podman-menu-logs-menu)
                   ("e" podman-menu-exec-menu)
                   ("r" podman-menu-run-menu)
                   ("P" podman-menu-containers)
                   ("i" podman-menu-images)
                   ("v" podman-menu-volumes)
                   ("I" podman-menu-inspect-log-config)
                   ("c" podman-menu-cgroup-manager)
                   ("L" podman-menu-color-logs-menu)
                   ("E" podman-menu-events-buffer)))
    ;; The layout format changes between transient versions: a list or
    ;; a vector, with the properties at different places.
    (let* ((suffix (transient-get-suffix 'podman-menu-prefix key))
           (spec (if (vectorp suffix) (append suffix nil) suffix))
           (words (flatten-tree spec))
           (command (cadr (memq :command words))))
      (should (eq command expected))))
  (dolist (key '("R" "t" "D" "V"))
    (should-not (ignore-errors
                  (transient-get-suffix 'podman-menu-prefix key)))))

;;;; Controller: the commands

(ert-deftest podman-menu-tests-compose-up ()
  (podman-menu-tests--dry
    (should (equal (podman-menu-up '("-d") '("db"))
                   (podman-menu-tests--compose 'dev "up" "-d" "db")))
    (should (equal (podman-menu-up '("-d" "--no-recreate") nil)
                   (podman-menu-tests--compose
                    'dev "up" "-d" "--no-recreate")))))

(ert-deftest podman-menu-tests-prod-stack ()
  "The prod stack has only its own files."
  (podman-menu-tests--dry
    (puthash "/srv/app/" 'prod podman-menu--selected)
    (should (equal (podman-menu-up '("-d") nil)
                   (podman-menu-tests--compose 'prod "up" "-d")))))

(defun podman-menu-tests--stack-files (stack)
  "Stub of `podman-lib-services'.  Return the files of STACK."
  (podman-lib-stack-files stack))

(ert-deftest podman-menu-tests-services ()
  "The services come from the compose files of the selected stack."
  (podman-menu-tests--dry
    (cl-letf (((symbol-function 'podman-lib-services)
               #'podman-menu-tests--stack-files))
      (should (equal (podman-menu--services)
                     '("/srv/app/compose.yaml" "/srv/app/compose.dev.yaml")))
      (puthash "/srv/app/" 'prod podman-menu--selected)
      (should (equal (podman-menu--services)
                     '("/srv/app/compose.yaml"))))))

(ert-deftest podman-menu-tests-next-stack ()
  "The switch cycles through the stacks and keeps the choice for each project."
  (let* ((podman-menu--active (podman-menu-tests--project))
         (other (podman-menu-tests--project "/srv/other/"))
         (podman-menu--selected (make-hash-table :test 'equal)))
    (should (string-match-p "dev" (podman-menu--switch-description)))
    (podman-menu-next-stack)
    (should (string-match-p "prod" (podman-menu--switch-description)))
    ;; Another project keeps its own stack.
    (let ((podman-menu--active other))
      (should (string-match-p "dev"
                              (podman-menu--switch-description))))
    (podman-menu-next-stack)
    (should (string-match-p "dev" (podman-menu--switch-description)))))

(ert-deftest podman-menu-tests-compose-commands ()
  (podman-menu-tests--dry
    (should (equal (podman-menu-down)
                   (podman-menu-tests--compose 'dev "down")))
    (should (equal (podman-menu-stop '("web"))
                   (podman-menu-tests--compose 'dev "stop" "web")))
    (should (equal (podman-menu-build '("--pull" "--no-cache") '("db"))
                   (podman-menu-tests--compose
                    'dev "build" "--pull" "--no-cache" "db")))
    (should (equal (podman-menu-ps)
                   (podman-menu-tests--compose 'dev "ps")))
    (should (equal (podman-menu-logs '("-f" "-n") '("db" "web"))
                   (podman-menu-tests--compose
                    'dev "logs" "-f" "-n" "db" "web")))))

(ert-deftest podman-menu-tests-exec-and-run ()
  (podman-menu-tests--dry
    (should (equal (podman-menu-exec '("-T") "db" "psql -U \"a b\"")
                   (podman-menu-tests--compose
                    'dev "exec" "-e"
                    "PODMAN_LIB_ID=podman-menu-exec-app-db"
                    "-T" "db" "psql" "-U" "a b")))
    (should (equal (podman-menu-exec nil "web" "bash")
                   (podman-menu-tests--compose
                    'dev "exec" "-e"
                    "PODMAN_LIB_ID=podman-menu-exec-app-web"
                    "web" "bash")))
    (should (equal (podman-menu-run '("--rm" "--no-deps") "web" "ls")
                   (podman-menu-tests--compose
                    'dev "run" "--rm" "--no-deps" "web" "ls")))))

(defvar podman-menu-tests--prompts nil
  "The (FUNCTION . DEFAULT) pairs that the stubs of the prompts recorded.")

(defun podman-menu-tests--completing-read
    (_prompt collection _predicate _require-match _initial _history default)
  "Stub of `completing-read'.  Record DEFAULT, return the first of COLLECTION."
  (push (cons 'service default) podman-menu-tests--prompts)
  (car collection))

(defun podman-menu-tests--read-string
    (_prompt _initial _history default)
  "Stub of `read-string'.  Record DEFAULT and return it."
  (push (cons 'command default) podman-menu-tests--prompts)
  default)

(ert-deftest podman-menu-tests-read-in-service-defaults ()
  "The exec and run menus propose the service and the command of the stack."
  (podman-menu-tests--dry
    (let ((podman-menu-tests--prompts nil))
      (cl-letf (((symbol-function 'podman-lib-services)
                 (lambda (_stack) '("db" "web" "backend")))
                ((symbol-function 'transient-args) (lambda (_menu) '("-T")))
                ((symbol-function 'completing-read)
                 #'podman-menu-tests--completing-read)
                ((symbol-function 'read-string)
                 #'podman-menu-tests--read-string))
        (should (equal (podman-menu--read-in-service
                        'podman-menu-exec-menu)
                       '(("-T") "db" "bash")))
        (puthash "/srv/app/" 'prod podman-menu--selected)
        (should (equal (podman-menu--read-in-service
                        'podman-menu-exec-menu)
                       '(("-T") "db" "sh")))
        (should (equal (reverse podman-menu-tests--prompts)
                       '((service . "web") (command . "bash")
                         (service . "backend") (command . "sh"))))))))

(ert-deftest podman-menu-tests-podman-commands ()
  (podman-menu-tests--dry
    (should (equal (podman-menu-containers) '("podman" "ps" "-a")))
    (should (equal (podman-menu-images) '("podman" "images")))
    (should (equal (podman-menu-volumes) '("podman" "volume" "ls")))
    (should (equal (podman-menu-inspect-log-config "app_db_1")
                   '("podman" "inspect" "--format"
                     "{{.HostConfig.LogConfig}}" "app_db_1")))
    (should (equal (podman-menu-cgroup-manager)
                   '("podman" "info" "--format"
                     "{{.Host.CgroupManager}}")))))

(defun podman-menu-tests--stub-ps (names stderr-text calls)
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

(defmacro podman-menu-tests--with-ps (names stderr-text calls &rest body)
  "Run BODY with `call-process' stubbed as in `podman-menu-tests--stub-ps'."
  (declare (indent 3))
  `(let ((stub (podman-menu-tests--stub-ps ,names ,stderr-text ,calls)))
     (cl-letf (((symbol-function 'call-process) stub)
               ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
       ,@body)))

(ert-deftest podman-menu-tests-color-logs ()
  (podman-menu-tests--dry
    (let ((calls (cons nil nil)))
      (podman-menu-tests--with-ps '("a_db_1" "a_web_1") "" calls
        (should (equal (podman-menu-color-logs '("a_db_1" "a_web_1"))
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_web_1")))
        ;; The selected containers need no lookup.
        (should-not (car calls))
        (should (equal (podman-menu-color-logs nil)
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_web_1")))
        (should (equal (cdr calls)
                       '("ps" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=app")))))))

(ert-deftest podman-menu-tests-color-logs-none-running ()
  (podman-menu-tests--dry
    (let ((calls (cons nil nil)))
      (podman-menu-tests--with-ps nil "" calls
        (should-error (podman-menu-color-logs nil)
                      :type 'user-error)))))

(defvar podman-menu-tests--log-hook-buffers nil
  "Buffers where `podman-menu-tests--record-log-hook' ran.")

(defun podman-menu-tests--record-log-hook ()
  "Record the current buffer in `podman-menu-tests--log-hook-buffers'."
  (push (current-buffer) podman-menu-tests--log-hook-buffers))

(defun podman-menu-tests--make-process (&rest args)
  "Stub of `make-process'.  Return a pipe process in the buffer of ARGS."
  (make-pipe-process :name "podman-menu-tests-process"
                     :buffer (plist-get args :buffer)
                     :noquery t))

(defun podman-menu-tests--delete-processes ()
  "Delete the processes that the tests made."
  (dolist (process (process-list))
    (when (string-match-p
           "\\`\\(?:podman-menu-tests-process\\|podman-lib-stderr\\)"
           (process-name process))
      (delete-process process))))

(ert-deftest podman-menu-tests-logs-log-hook ()
  "`podman-menu-log-buffer-hook' runs in the buffer of the logs."
  (let* ((podman-menu--active (podman-menu-tests--project))
         (podman-menu--selected (make-hash-table :test 'equal))
         (podman-menu-dry-run nil)
         (podman-menu-log-buffer-hook
          (list #'podman-menu-tests--record-log-hook))
         (podman-menu-tests--log-hook-buffers nil)
         (buffer-name "*podman-menu app: logs*"))
    (podman-menu-tests--kill-events-buffers)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'executable-find) #'identity)
                    ((symbol-function 'make-process)
                     #'podman-menu-tests--make-process)
                    ((symbol-function 'pop-to-buffer) #'ignore))
            (podman-menu-logs '("-f") '("web")))
          (should (equal podman-menu-tests--log-hook-buffers
                         (list (get-buffer buffer-name)))))
      (podman-menu-tests--delete-processes)
      (podman-menu-tests--kill-events-buffers)
      (when (get-buffer buffer-name)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer-name))))))

(ert-deftest podman-menu-tests-logs-dry-run-no-log-hook ()
  "A dry run of the logs starts no buffer, so the hook does not run."
  (let ((podman-menu-log-buffer-hook
         (list #'podman-menu-tests--record-log-hook))
        (podman-menu-tests--log-hook-buffers nil))
    (podman-menu-tests--dry
      (podman-menu-logs '("-f") '("web")))
    (should-not podman-menu-tests--log-hook-buffers)))

(ert-deftest podman-menu-tests-events-dry-run ()
  "Two dry runs make two entries with the quoted commands."
  (let ((podman-menu--selected (make-hash-table :test 'equal))
        (podman-menu--active
         (podman-menu-tests--project "/srv/free man/"))
        (podman-menu-dry-run t))
    (podman-menu-tests--kill-events-buffers)
    (cl-letf (((symbol-function 'message) #'ignore))
      (unwind-protect
          (progn
            (podman-menu-images)
            (podman-menu-up '("-d") '("db"))
            (let* ((text (podman-menu-tests--events-text "free man"))
                   (entries (split-string text "^\\[dry run\\]" t)))
              (should (= (length entries) 2))
              (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
              (should (string-match-p "^podman images$" text))
              (should (string-match-p
                       "^podman-compose -f /srv/free\\\\ man/compose.yaml .* up -d db$"
                       text))))
        (podman-menu-tests--kill-events-buffers)))))

(ert-deftest podman-menu-tests-events-buffer-command ()
  "The command shows the events buffer of the selected stack."
  (podman-menu-tests--dry
    (let ((shown nil))
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (buffer) (setq shown buffer))))
        (podman-menu-events-buffer)
        (should (equal (buffer-name shown) "*podman-lib events: app*"))))))

(defvar podman-menu-tests--project-root nil
  "Root of the project that `podman-menu-tests--find-project' returns.")

(defun podman-menu-tests--find-project (_directory)
  "Return a transient project.el project at `podman-menu-tests--project-root'."
  (cons 'transient podman-menu-tests--project-root))

(defconst podman-menu-tests--dir-locals
  "((nil . ((podman-menu-project
          . (:stacks ((dev :files (\"compose.yaml\")
                           :project \"chosen\")))))))\n"
  "A .dir-locals.el that declares a podman project.")

(ert-deftest podman-menu-tests-for-project-uses-chosen-project ()
  "The menu opens for the chosen project, not the current buffer's."
  (let* ((chosen (make-temp-file "podman-chosen-" t))
         (chosen-root (file-name-as-directory chosen))
         (dir-locals (expand-file-name ".dir-locals.el" chosen-root))
         (other (make-temp-file "podman-other-" t))
         (opened nil))
    (unwind-protect
        (progn
          (with-temp-file dir-locals
            (insert podman-menu-tests--dir-locals))
          (with-temp-buffer
            ;; The current buffer is in another directory, as when
            ;; C-x p p runs from a buffer of another project.
            (setq default-directory (file-name-as-directory other))
            (setq-local project-current-directory-override chosen-root)
            (let ((podman-menu-tests--project-root chosen-root)
                  (project-find-functions
                   (list #'podman-menu-tests--find-project)))
              (cl-letf (((symbol-function 'podman-menu-open)
                         (lambda (project) (setq opened project))))
                (podman-menu-for-project))))
          (should opened)
          (should (equal (podman-menu-project-workdir opened) chosen-root)))
      (delete-directory chosen t)
      (delete-directory other t))))

(ert-deftest podman-menu-tests-add-project-keys ()
  "C-x p P and P in the switch menu run `podman-menu-for-project'."
  (let ((project-prefix-map (make-sparse-keymap))
        (project-switch-commands (list '(project-find-file "Find file" ?f))))
    (podman-menu-add-project-keys)
    (should (eq (keymap-lookup project-prefix-map "P")
                #'podman-menu-for-project))
    (should (member '(podman-menu-for-project "Podman" ?P)
                    project-switch-commands))))

(provide 'podman-menu-tests)

;;; podman-menu-tests.el ends here
