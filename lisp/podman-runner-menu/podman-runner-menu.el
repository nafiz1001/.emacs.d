;;; podman-runner-menu.el --- Transient menu of podman commands for a compose project -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; A transient menu of the podman and podman-compose commands of a
;; project.  Any project can use it if it declares its compose stacks.
;; `podman-runner' (lisp/podman-runner) runs the commands.  `M-x
;; podman-runner-menu' opens the menu for the project of
;; `default-directory'.
;;
;; The menu has these keys:
;;
;; - s: switch the stack.  It goes to the next stack of the project, in
;;   the order of the declaration.  The stack changes every command of the
;;   menu.  The choice is kept for each project until Emacs exits.
;; - u, b, l, e, r: menus of "up", "build", "logs", "exec" and "run"
;;   with their switches.  d, S and p run "down", "stop" and "ps".
;; - P, i, v, I, c: "podman ps -a", "images", "volume ls", show the log
;;   configuration of a container, show the cgroup manager.
;; - L: menu of the colored logs of the containers (podman logs).
;; - E: the events buffer of podman-runner.
;;
;; Each command runs in a buffer "*podman-runner-menu NAME: SUBCOMMAND*"
;; in `comint-mode', with a pty, so an interactive "exec dev bash" works.
;; NAME is the directory name of the working directory of the project.
;; The commands are lists of words.  No shell reads them.
;;
;; If `podman-runner-menu-dry-run' is non-nil, the commands start
;; nothing.  They log the command in the events buffer of podman-runner
;; and return its list of words.  After the logs and the colored logs
;; start, `podman-runner-menu-log-buffer-hook' runs in their buffer.
;;
;; Declare a project
;; -----------------
;;
;; A project is a plist with the key :stacks.  Its value is an alist from
;; a stack name (a symbol) to a plist of the stack:
;;
;; - :files (required): the compose files, in the order that
;;   podman-compose reads them.  A relative file is relative to the
;;   working directory of the project.
;; - :project (required): the name of the compose project.
;; - :service and :command (optional): the service and the command that
;;   the exec and run menus propose.
;;
;; The first stack is the default stack.  The working directory is the
;; directory of the dir-locals file that declares the project.  Example
;; of a .dir-locals.el:
;;
;;   ((nil . ((podman-runner-menu-project
;;             . (:stacks ((dev  :files ("compose.yaml" "compose.dev.yaml")
;;                               :project "app" :service "web"
;;                               :command "bash")
;;                         (prod :files ("compose.yaml")
;;                               :project "app")))))))
;;
;; The same declaration works from init.el, with a directory class:
;;
;;   (dir-locals-set-class-variables
;;    'app '((nil . ((podman-runner-menu-project . (:stacks ...))))))
;;   (dir-locals-set-directory-class "~/Projects/app/" 'app)
;;
;; Emacs asks before it uses a dir-locals value that it does not know to
;; be safe.  `podman-runner-menu-project-spec-p' checks the shape of the
;; value (symbols, strings and lists), so Emacs accepts a value of this
;; shape.  The commands start only when you run them.
;;
;; A package can find its project by other means.  Add a function to
;; `podman-runner-menu-project-functions'.  Like
;; `project-find-functions', each function gets a directory and returns a
;; project made with `podman-runner-menu-make-project', or nil.  The
;; default function reads `podman-runner-menu-project'.
;; `podman-runner-menu-open' opens the menu for a given project.
;;
;; The file has three sections, as the rule "Library design (MVC)" of
;; AGENTS.md says.  ";;;; Model" has the projects, the stacks and the
;; builders of arguments.  It reads no user option.  ";;;; View" has the
;; text that the user sees.  ";;;; Controller" has the user options, the
;; lookup of the project, the commands and the menus.
;;
;; Example with use-package:
;;
;;   (use-package podman-runner-menu
;;     :load-path ("path/to/podman-runner" "path/to/podman-runner-menu")
;;     :commands (podman-runner-menu))
;;
;; Tests: lisp/podman-runner-menu/podman-runner-menu-tests.el has the
;; command that runs them.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'podman-runner)

;;;; Model

;; The Model has the data and the rules of a project: its stacks and the
;; arguments of the commands.  It reads no user option.  The Controller
;; gives it the values as arguments.

;;;;; Host functions

;; Host function: Emacs-only.
(defun podman-runner-menu--proper-list-p (value)
  "Return non-nil if VALUE is a list that ends with nil."
  (and (proper-list-p value) t))

;; Host function: Emacs-only.
(defun podman-runner-menu--directory-name (directory)
  "Return the name of the last directory in the path DIRECTORY."
  (let ((trimmed (directory-file-name directory)))
    (file-name-nondirectory trimmed)))

;; Host function: Emacs-only.
(defun podman-runner-menu--id-safe (name)
  "Return NAME with each character that a podman-runner id forbids as -."
  (replace-regexp-in-string "[^A-Za-z0-9_-]" "-" name))

;; Host function: Emacs-only.
(defun podman-runner-menu--concat (&rest strings)
  "Return the STRINGS joined with nothing between them, as one string."
  (apply #'concat strings))

;; Host function: Emacs-only.
(defun podman-runner-menu--format (control &rest arguments)
  "Return the string that CONTROL makes from ARGUMENTS, as `format' does."
  (apply #'format control arguments))

;;;;; Projects and stacks

(cl-defstruct (podman-runner-menu-entry
               (:constructor podman-runner-menu--make-entry)
               (:copier nil))
  "A stack of a project, as the menu uses it.
NAME is a symbol.  STACK is a `podman-runner-stack'.  SERVICE and
COMMAND are strings or nil.  They are the service and the command that
the exec and run menus propose."
  name stack service command)

(cl-defstruct (podman-runner-menu-project
               (:constructor podman-runner-menu--make-project)
               (:copier nil))
  "A project: WORKDIR (host directory), NAME (the directory name of
WORKDIR, for the buffer names) and ENTRIES (a list of
`podman-runner-menu-entry', the default stack first)."
  workdir name entries)

(defun podman-runner-menu--strings-p (value)
  "Return non-nil if VALUE is a list of strings."
  (and (podman-runner-menu--proper-list-p value)
       (cl-every #'stringp value)))

(defun podman-runner-menu--stack-spec-p (plist)
  "Return non-nil if PLIST has the shape of a stack of a project.
It has :files and :project, and may have :service and :command.  No
other key is allowed."
  (and (podman-runner-menu--proper-list-p plist)
       (let ((size (length plist)))
         (cl-evenp size))
       (let ((keys (cl-loop for (key) on plist by #'cddr
                            collect key)))
         (and (member :files keys)
              (member :project keys)))
       (cl-loop for (key value) on plist by #'cddr
                always (cl-case key
                         (:files (podman-runner-menu--strings-p value))
                         (:project (stringp value))
                         ((:service :command) (or (null value)
                                                  (stringp value)))
                         (t nil)))))

(defun podman-runner-menu--stack-item-p (item)
  "Return non-nil if ITEM is (NAME . STACK-PLIST) of a project."
  (and (consp item)
       (let ((name (car item))
             (plist (cdr item)))
         (and name
              (symbolp name)
              (podman-runner-menu--stack-spec-p plist)))))

(defun podman-runner-menu-project-spec-p (spec)
  "Return non-nil if SPEC has the shape of a project.
SPEC is (:stacks ((NAME :files FILES :project PROJECT [:service S]
[:command C]) ...)).  Only the shape is checked, with symbols, strings
and lists.  So it is a safe value of `podman-runner-menu-project'."
  (and (podman-runner-menu--proper-list-p spec)
       (let ((size (length spec))
             (key (car spec)))
         (and (= size 2)
              (eq key :stacks)))
       (let ((stacks (cadr spec)))
         (and (podman-runner-menu--proper-list-p stacks)
              stacks
              (cl-every #'podman-runner-menu--stack-item-p stacks)))))

(defun podman-runner-menu--entry-from-item (item workdir)
  "Return the `podman-runner-menu-entry' of ITEM, for the directory WORKDIR.
ITEM is (NAME . STACK-PLIST), as in `podman-runner-menu-project-spec-p'."
  (let* ((name (car item))
         (plist (cdr item))
         (files (cl-getf plist :files))
         (project (cl-getf plist :project))
         (service (cl-getf plist :service))
         (command (cl-getf plist :command))
         (stack (podman-runner-stack :workdir workdir :files files
                                     :project project)))
    (podman-runner-menu--make-entry :name name :stack stack
                                    :service service :command command)))

;; lisp/podman-runner-menu/podman-runner-menu-tests.el tests the Model
;; (specs, projects, stacks, arguments) and the Controller (lookup,
;; commands and menu keys).
(defun podman-runner-menu-make-project (spec workdir)
  "Return the `podman-runner-menu-project' of SPEC for the directory WORKDIR.
SPEC must pass `podman-runner-menu-project-spec-p'.  A relative compose
file is relative to WORKDIR."
  (cl-check-type workdir string)
  (unless (podman-runner-menu-project-spec-p spec)
    (error "Invalid podman-runner-menu project: %S" spec))
  (let* ((items (cl-getf spec :stacks))
         (entries (mapcar (lambda (item)
                            (podman-runner-menu--entry-from-item item workdir))
                          items))
         (first-entry (car entries))
         (first-stack (podman-runner-menu-entry-stack first-entry))
         (root (podman-runner-stack-workdir first-stack))
         (name (podman-runner-menu--directory-name root)))
    (podman-runner-menu--make-project :workdir root :name name
                                      :entries entries)))

(defun podman-runner-menu-project-entry (project name)
  "Return the entry of PROJECT named NAME.
If PROJECT has no such entry, or NAME is nil, return the first entry,
the default stack."
  (cl-check-type project podman-runner-menu-project)
  (let* ((entries (podman-runner-menu-project-entries project))
         (found (cl-find name entries :key #'podman-runner-menu-entry-name)))
    (or found (car entries))))

(defun podman-runner-menu-next-entry-name (project name)
  "Return the name of the entry after the entry NAME of PROJECT.
The entries go in the order of the declaration.  The one after the last
is the first.  The entry NAME is the one that
`podman-runner-menu-project-entry' returns."
  (let* ((entries (podman-runner-menu-project-entries project))
         (names (mapcar #'podman-runner-menu-entry-name entries))
         (current (podman-runner-menu-project-entry project name))
         (current-name (podman-runner-menu-entry-name current))
         (position (cl-position current-name names))
         (following (1+ position))
         (count (length names))
         (next (mod following count)))
    (nth next names)))

;;;;; Arguments of the commands

(defun podman-runner-menu-in-service-args (subcommand flags service words)
  "Return the compose arguments that run WORDS in SERVICE.
SUBCOMMAND is exec or run.  FLAGS are the flags of the subcommand."
  (let ((head (list subcommand))
        (tail (cons service words)))
    (append head flags tail)))

(defun podman-runner-menu-exec-id (project-name service)
  "Return the podman-runner id of the exec menu command in SERVICE.
PROJECT-NAME is the name of the project."
  (let ((safe-project (podman-runner-menu--id-safe project-name))
        (safe-service (podman-runner-menu--id-safe service)))
    (podman-runner-menu--concat "podman-runner-menu-exec-" safe-project
                                "-" safe-service)))

(defun podman-runner-menu-color-logs-args (containers)
  "Return the \"podman\" arguments that follow the colored logs of CONTAINERS."
  (let ((head (list "logs" "-f" "--names" "--color")))
    (append head containers)))

(defun podman-runner-menu-buffer-name (project-name subcommand)
  "Return the name of the buffer of SUBCOMMAND in the project PROJECT-NAME."
  (podman-runner-menu--format "*podman-runner-menu %s: %s*"
                              project-name subcommand))

;;;; View

(defun podman-runner-menu--stack-description (name)
  "Return the menu text of the stack switch, for the stack NAME."
  (podman-runner-menu--format "Stack: %s" name))

(defun podman-runner-menu--stack-detail (name)
  "Return the stack NAME in parentheses, for the headline of a log entry."
  (podman-runner-menu--format "(%s)" name))

;;;; Controller

(defgroup podman-runner-menu nil
  "A transient menu of podman commands for a compose project."
  :group 'tools)

(defvar podman-runner-menu-dry-run nil
  "If non-nil, the commands of the menu start nothing.
They log the command and return its list of words.")

(defvar podman-runner-menu-log-buffer-hook nil
  "Hook run in a buffer that shows container logs.
The logs are the output of \"podman-compose logs\" and of the colored
logs.  The hook runs after the command starts.")

(defvar podman-runner-menu--command-history nil
  "History of the commands of the exec and run menus.")

(defvar-local podman-runner-menu-project nil
  "Declaration of the compose stacks of a project, or nil.
It is a plist (:stacks ((NAME :files FILES :project PROJECT ...) ...)).
The commentary of podman-runner-menu.el describes it.  Set it in
.dir-locals.el.  The working directory of the project is the directory
of that file.")

(put 'podman-runner-menu-project 'safe-local-variable
     #'podman-runner-menu-project-spec-p)

(defvar podman-runner-menu--active nil
  "The `podman-runner-menu-project' of the menu that was opened last.")

(defvar podman-runner-menu--selected (make-hash-table :test 'equal)
  "Table from the working directory of a project to the name of its stack.")

;;;;; Find the project

(defun podman-runner-menu--dir-locals-directory (directory)
  "Return the directory of the dir-locals file or class that covers DIRECTORY.
Return nil if there is none."
  (let* ((expanded (expand-file-name directory))
         (as-directory (file-name-as-directory expanded))
         (found (dir-locals-find-file as-directory)))
    (cond
     ((stringp found) (file-name-directory found))
     ((consp found)
      (let ((class-directory (car found)))
        (file-name-as-directory class-directory))))))

(defun podman-runner-menu-project-from-variable (directory)
  "Return the project that `podman-runner-menu-project' declares, or nil.
The working directory is the directory of the dir-locals file or class
that covers DIRECTORY.  If the value comes from another place, for
example `setq-local', the working directory is DIRECTORY."
  (let ((spec podman-runner-menu-project))
    (when spec
      (let ((workdir (or (podman-runner-menu--dir-locals-directory directory)
                         directory)))
        (podman-runner-menu-make-project spec workdir)))))

(defvar podman-runner-menu-project-functions
  (list #'podman-runner-menu-project-from-variable)
  "Functions that find the project of a directory.
Each function gets a directory.  It returns a project made with
`podman-runner-menu-make-project', or nil.  `podman-runner-menu' uses the
first project that a function returns.")

(defun podman-runner-menu-find-project (directory)
  "Return the project of DIRECTORY.
Signal a `user-error' if no function of
`podman-runner-menu-project-functions' returns one."
  (let ((project (run-hook-with-args-until-success
                  'podman-runner-menu-project-functions directory)))
    (or project
        (user-error "No podman project here.  Set `podman-runner-menu-project'"))))

(defun podman-runner-menu--project ()
  "Return the project of the menu.
It is the project of the menu that was opened last.  If no menu was
opened, it is the project of `default-directory'."
  (or podman-runner-menu--active
      (podman-runner-menu-find-project default-directory)))

(defun podman-runner-menu--entry ()
  "Return the selected entry of the project of the menu."
  (let* ((project (podman-runner-menu--project))
         (workdir (podman-runner-menu-project-workdir project))
         (name (gethash workdir podman-runner-menu--selected)))
    (podman-runner-menu-project-entry project name)))

(defun podman-runner-menu--stack ()
  "Return the selected `podman-runner-stack' of the project of the menu."
  (let ((entry (podman-runner-menu--entry)))
    (podman-runner-menu-entry-stack entry)))

;;;;; Stack

;; lisp/podman-runner-menu/podman-runner-menu-tests.el tests the stack
;; functions and the commands below in a dry run.
(defun podman-runner-menu--services ()
  "Return the service names of the selected stack."
  (let ((stack (podman-runner-menu--stack)))
    (podman-runner-services stack)))

(defun podman-runner-menu--switch-description (&optional _suffix)
  "Return the menu text of the stack switch."
  (let* ((entry (podman-runner-menu--entry))
         (name (podman-runner-menu-entry-name entry)))
    (podman-runner-menu--stack-description name)))

(transient-define-suffix podman-runner-menu-next-stack ()
  "Switch the menu to the next stack of the project."
  :transient t
  :description #'podman-runner-menu--switch-description
  (interactive)
  (let* ((project (podman-runner-menu--project))
         (workdir (podman-runner-menu-project-workdir project))
         (entry (podman-runner-menu--entry))
         (current (podman-runner-menu-entry-name entry))
         (next (podman-runner-menu-next-entry-name project current)))
    (puthash workdir next podman-runner-menu--selected)))

;;;;; Running commands

;;;###autoload
(defun podman-runner-menu-events-buffer ()
  "Show the events buffer of the project of the menu."
  (interactive)
  (let* ((stack (podman-runner-menu--stack))
         (buffer (podman-runner-events-buffer stack)))
    (pop-to-buffer buffer)))

(defun podman-runner-menu--run (cmd)
  "Run the command CMD in the working directory of the project.
In a dry run, start nothing and return the list of words."
  (let* ((project (podman-runner-menu--project))
         (project-name (podman-runner-menu-project-name project))
         (entry (podman-runner-menu--entry))
         (stack-name (podman-runner-menu-entry-name entry))
         (detail (podman-runner-menu--stack-detail stack-name))
         (subcommand (podman-runner-subcommand cmd))
         (buffer-name (podman-runner-menu-buffer-name project-name
                                                      subcommand)))
    (if podman-runner-menu-dry-run
        (podman-runner-dry-run cmd :detail detail)
      (podman-runner-run-comint cmd :buffer buffer-name :detail detail))))

;; After the start: `podman-runner-run-comint' calls `comint-mode', which
;; kills the local variables that a hook function sets.
;; lisp/podman-runner-menu/podman-runner-menu-tests.el tests this function.
(defun podman-runner-menu--run-log-buffer-hook (buffer)
  "Run `podman-runner-menu-log-buffer-hook' in BUFFER, if BUFFER is live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (run-hooks 'podman-runner-menu-log-buffer-hook))))

(defun podman-runner-menu--run-log-hook-of-run (run)
  "Run `podman-runner-menu-log-buffer-hook' in the buffer of RUN.
Do nothing if RUN is not a `podman-runner-run', for example the list of
words of a dry run."
  (when (podman-runner-run-p run)
    (let* ((process (podman-runner-run-process-of run))
           (buffer (process-buffer process)))
      (podman-runner-menu--run-log-buffer-hook buffer))))

;;;;; Compose commands

(defun podman-runner-menu--compose (words)
  "Run podman-compose with the files of the stack and WORDS."
  (let* ((stack (podman-runner-menu--stack))
         (command (apply #'podman-runner-compose stack words)))
    (podman-runner-menu--run command)))

(defun podman-runner-menu--podman (&rest args)
  "Run \"podman\" with ARGS in the working directory of the project."
  (let* ((stack (podman-runner-menu--stack))
         (command (apply #'podman-runner-podman stack args)))
    (podman-runner-menu--run command)))

(defun podman-runner-menu--in-service (subcommand flags service command)
  "Run SUBCOMMAND (exec or run) with FLAGS of SERVICE.
COMMAND is a string.  Split it into words."
  (let* ((words (split-string-and-unquote command))
         (all (podman-runner-menu-in-service-args subcommand flags service
                                                  words)))
    (podman-runner-menu--compose all)))

;;;;;; Reading arguments

(defun podman-runner-menu--read-services ()
  "Read service names.  Empty input means all services."
  (let ((services (podman-runner-menu--services)))
    (completing-read-multiple "Services (empty for all): " services)))

(defun podman-runner-menu--read-in-service (menu)
  "Read the flags of MENU, a service and a command."
  (let* ((flags (transient-args menu))
         (services (podman-runner-menu--services))
         (entry (podman-runner-menu--entry))
         (default-service (podman-runner-menu-entry-service entry))
         (default-command (podman-runner-menu-entry-command entry))
         (service (completing-read "Service: " services nil t nil nil
                                   default-service))
         (prompt (format "Command in %s: " service))
         (command (read-string prompt nil
                               'podman-runner-menu--command-history
                               default-command)))
    (list flags service command)))

(defun podman-runner-menu--read-containers (prompt initial-input _history)
  "Read container names for the colored logs.  Return one string.
Use PROMPT and INITIAL-INPUT.  The names have commas between them."
  (let* ((stack (podman-runner-menu--stack))
         (names (podman-runner-project-containers stack))
         (chosen (completing-read-multiple prompt names nil t initial-input)))
    (string-join chosen ",")))

(defun podman-runner-menu--compose-services (subcommand flags services)
  "Run \"podman-compose SUBCOMMAND\" with FLAGS for SERVICES."
  (let* ((head (list subcommand))
         (words (append head flags services)))
    (podman-runner-menu--compose words)))

(defun podman-runner-menu-up (flags services)
  "Run \"podman-compose up\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'podman-runner-menu-up-menu))
          (services (podman-runner-menu--read-services)))
     (list flags services)))
  (podman-runner-menu--compose-services "up" flags services))

(defun podman-runner-menu-down ()
  "Run \"podman-compose down\"."
  (interactive)
  (podman-runner-menu--compose '("down")))

(defun podman-runner-menu-stop (services)
  "Run \"podman-compose stop\" for SERVICES."
  (interactive
   (let ((services (podman-runner-menu--read-services)))
     (list services)))
  (podman-runner-menu--compose-services "stop" nil services))

(defun podman-runner-menu-build (flags services)
  "Run \"podman-compose build\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'podman-runner-menu-build-menu))
          (services (podman-runner-menu--read-services)))
     (list flags services)))
  (podman-runner-menu--compose-services "build" flags services))

(defun podman-runner-menu-ps ()
  "Run \"podman-compose ps\"."
  (interactive)
  (podman-runner-menu--compose '("ps")))

(defun podman-runner-menu-logs (flags services)
  "Run \"podman-compose logs\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'podman-runner-menu-logs-menu))
          (services (podman-runner-menu--read-services)))
     (list flags services)))
  (let ((run (podman-runner-menu--compose-services "logs" flags services)))
    (podman-runner-menu--run-log-hook-of-run run)
    run))

(defun podman-runner-menu-exec (flags service command)
  "Run COMMAND in SERVICE with \"podman-compose exec\" and FLAGS."
  (interactive (podman-runner-menu--read-in-service
                'podman-runner-menu-exec-menu))
  (let* ((project (podman-runner-menu--project))
         (project-name (podman-runner-menu-project-name project))
         (stack (podman-runner-menu--stack))
         (words (split-string-and-unquote command))
         (id (podman-runner-menu-exec-id project-name service))
         (exec (podman-runner-exec stack :service service :flags flags
                                   :command words :id id)))
    (podman-runner-menu--run exec)))

(defun podman-runner-menu-run (flags service command)
  "Run COMMAND in a new container of SERVICE with \"podman-compose run\".
FLAGS are the flags of the command."
  (interactive (podman-runner-menu--read-in-service
                'podman-runner-menu-run-menu))
  (podman-runner-menu--in-service "run" flags service command))

;;;;; Podman commands

(defun podman-runner-menu-containers ()
  "Run \"podman ps -a\"."
  (interactive)
  (podman-runner-menu--podman "ps" "-a"))

(defun podman-runner-menu-images ()
  "Run \"podman images\"."
  (interactive)
  (podman-runner-menu--podman "images"))

(defun podman-runner-menu-volumes ()
  "Run \"podman volume ls\"."
  (interactive)
  (podman-runner-menu--podman "volume" "ls"))

(defun podman-runner-menu-inspect-log-config (name)
  "Show the log configuration of the container NAME."
  (interactive
   (let* ((stack (podman-runner-menu--stack))
          (names (podman-runner-project-containers stack :all t))
          (name (completing-read "Container: " names nil t)))
     (list name)))
  (podman-runner-menu--podman
   "inspect" "--format" "{{.HostConfig.LogConfig}}" name))

(defun podman-runner-menu-cgroup-manager ()
  "Show the cgroup manager of podman."
  (interactive)
  (podman-runner-menu--podman "info" "--format" "{{.Host.CgroupManager}}"))

(defun podman-runner-menu-color-logs (containers)
  "Follow the colored logs of CONTAINERS, a list of names.
If CONTAINERS is nil, use all running containers of the project."
  (interactive
   (let* ((args (transient-args 'podman-runner-menu-color-logs-menu))
          (value (transient-arg-value "--containers=" args))
          (names (and value (split-string value "," t))))
     (list names)))
  (let* ((stack (podman-runner-menu--stack))
         (running (unless containers
                    (podman-runner-project-containers stack)))
         (chosen (or containers running))
         (args (podman-runner-menu-color-logs-args chosen)))
    (unless chosen
      (user-error "No running container"))
    (let ((run (apply #'podman-runner-menu--podman args)))
      (podman-runner-menu--run-log-hook-of-run run)
      run)))

;;;;; Menus

(transient-define-prefix podman-runner-menu-up-menu ()
  "Run \"podman-compose up\"."
  :value '("-d")
  ["Flags"
   ("-d" "Detach" "-d")
   ("-n" "No recreate" "--no-recreate")
   ("-r" "Force recreate" "--force-recreate")]
  ["Run"
   ("u" "Up" podman-runner-menu-up)])

(transient-define-prefix podman-runner-menu-build-menu ()
  "Run \"podman-compose build\"."
  ["Flags"
   ("-p" "Pull" "--pull")
   ("-n" "No cache" "--no-cache")]
  ["Run"
   ("b" "Build" podman-runner-menu-build)])

(transient-define-prefix podman-runner-menu-logs-menu ()
  "Run \"podman-compose logs\"."
  ["Flags"
   ("-f" "Follow" "-f")
   ("-n" "Container name on each line" "-n")]
  ["Run"
   ("l" "Logs" podman-runner-menu-logs)])

(transient-define-prefix podman-runner-menu-exec-menu ()
  "Run \"podman-compose exec\"."
  ["Flags"
   ("-T" "No pty" "-T")]
  ["Run"
   ("e" "Exec" podman-runner-menu-exec)])

(transient-define-prefix podman-runner-menu-run-menu ()
  "Run \"podman-compose run\"."
  :value '("--rm" "--no-deps")
  ["Flags"
   ("-r" "Remove the container" "--rm")
   ("-n" "No dependencies" "--no-deps")]
  ["Run"
   ("r" "Run" podman-runner-menu-run)])

(transient-define-prefix podman-runner-menu-color-logs-menu ()
  "Follow the colored logs of the containers with \"podman logs\"."
  ["Containers"
   ("c" "Containers" "--containers="
    :reader podman-runner-menu--read-containers)]
  ["Run"
   ("l" "Show logs" podman-runner-menu-color-logs)])

(transient-define-prefix podman-runner-menu-prefix ()
  "Menu of the podman and podman-compose commands of a project.
`podman-runner-menu' and `podman-runner-menu-open' open it."
  ["Stack"
   ("s" podman-runner-menu-next-stack)]
  [["Compose"
    ("u" "Up..." podman-runner-menu-up-menu)
    ("d" "Down" podman-runner-menu-down)
    ("S" "Stop" podman-runner-menu-stop)
    ("b" "Build..." podman-runner-menu-build-menu)
    ("p" "Ps" podman-runner-menu-ps)
    ("l" "Logs..." podman-runner-menu-logs-menu)
    ("e" "Exec..." podman-runner-menu-exec-menu)
    ("r" "Run..." podman-runner-menu-run-menu)]
   ["Podman"
    ("P" "All containers" podman-runner-menu-containers)
    ("i" "Images" podman-runner-menu-images)
    ("v" "Volumes" podman-runner-menu-volumes)
    ("I" "Log config of a container" podman-runner-menu-inspect-log-config)
    ("c" "Cgroup manager" podman-runner-menu-cgroup-manager)
    ("L" "Colored logs..." podman-runner-menu-color-logs-menu)]
   ["Other"
    ("E" "Events buffer" podman-runner-menu-events-buffer)]])

(defun podman-runner-menu-open (project)
  "Open the podman menu for PROJECT, a `podman-runner-menu-project'."
  (cl-check-type project podman-runner-menu-project)
  (setq podman-runner-menu--active project)
  (podman-runner-menu-prefix))

;;;###autoload
(defun podman-runner-menu ()
  "Open the podman menu for the project of `default-directory'.
The commentary of podman-runner-menu.el tells how to declare a project."
  (interactive)
  (let ((project (podman-runner-menu-find-project default-directory)))
    (podman-runner-menu-open project)))

(provide 'podman-runner-menu)

;;; podman-runner-menu.el ends here
