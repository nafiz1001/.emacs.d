;;; podman-menu.el --- Transient menu of podman commands for a compose project -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; A transient menu of the podman and podman-compose commands of a
;; project.  Any project can use it if it declares its compose stacks.
;; `podman-lib' (lisp/podman-lib) runs the commands.  `M-x
;; podman-menu' opens the menu for the project of `default-directory'.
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
;; - E: the events buffer of podman-lib.
;;
;; Each command runs in a buffer "*podman-menu NAME: SUBCOMMAND*" in
;; `comint-mode', with a pty, so an interactive "exec dev bash" works.
;; NAME is the directory name of the working directory of the project.
;; The commands are lists of words.  No shell reads them.
;;
;; If `podman-menu-dry-run' is non-nil, the commands start nothing.
;; They log the command in the events buffer of podman-lib and return
;; its list of words.  After the logs and the colored logs start,
;; `podman-menu-log-buffer-hook' runs in their buffer.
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
;;   ((nil . ((podman-menu-project
;;             . (:stacks ((dev  :files ("compose.yaml" "compose.dev.yaml")
;;                               :project "app" :service "web"
;;                               :command "bash")
;;                         (prod :files ("compose.yaml")
;;                               :project "app")))))))
;;
;; The same declaration works from init.el, with a directory class:
;;
;;   (dir-locals-set-class-variables
;;    'app '((nil . ((podman-menu-project . (:stacks ...))))))
;;   (dir-locals-set-directory-class "~/Projects/app/" 'app)
;;
;; Emacs asks before it uses a dir-locals value that it does not know to
;; be safe.  `podman-menu-project-spec-p' checks the shape of the
;; value (symbols, strings and lists), so Emacs accepts a value of this
;; shape.  The commands start only when you run them.
;;
;; A package can find its project by other means.  Add a function to
;; `podman-menu-project-functions'.  Like `project-find-functions',
;; each function gets a directory and returns a project made with
;; `podman-menu-make-project', or nil.  The default function reads
;; `podman-menu-project'.  `podman-menu-open' opens the menu for a
;; given project.
;;
;; Project key
;; -----------
;;
;; `podman-menu-for-project' opens the menu for the current project of
;; project.el.  From the menu of C-x p p, that is the chosen project.
;; `podman-menu-add-project-keys' binds it to C-x p P and to P in the
;; menu of C-x p p:
;;
;;   (with-eval-after-load 'project
;;     (podman-menu-add-project-keys))
;;
;; This call loads podman-menu and transient when project loads.  To
;; load them only at the first P, bind the same keys yourself and
;; autoload `podman-menu-for-project':
;;
;;   (with-eval-after-load 'project
;;     (keymap-set project-prefix-map "P" #'podman-menu-for-project)
;;     (add-to-list 'project-switch-commands
;;                  '(podman-menu-for-project "Podman" ?P) t))
;;
;; The file has three sections, as the rule "Library design (MVC)" of
;; AGENTS.md says.  ";;;; Model" has the projects, the stacks and the
;; builders of arguments.  It reads no user option.  ";;;; View" has the
;; text that the user sees.  ";;;; Controller" has the user options, the
;; lookup of the project, the commands and the menus.
;;
;; Example with use-package, with the lazy project keys:
;;
;;   (use-package podman-menu
;;     :load-path ("path/to/podman-lib" "path/to/podman-menu")
;;     :commands (podman-menu podman-menu-for-project)
;;     :init
;;     (with-eval-after-load 'project
;;       (keymap-set project-prefix-map "P" #'podman-menu-for-project)
;;       (add-to-list 'project-switch-commands
;;                    '(podman-menu-for-project "Podman" ?P) t)))
;;
;; Tests: lisp/podman-menu/podman-menu-tests.el has the command that
;; runs them.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'project)
(require 'podman-lib)

;;;; Model

;; The Model has the data and the rules of a project: its stacks and the
;; arguments of the commands.  It reads no user option.  The Controller
;; gives it the values as arguments.

;;;;; Host functions

;; Host function: Emacs-only.
(defun podman-menu--proper-list-p (value)
  "Return non-nil if VALUE is a list that ends with nil."
  (and (proper-list-p value) t))

;; Host function: Emacs-only.
(defun podman-menu--directory-name (directory)
  "Return the name of the last directory in the path DIRECTORY."
  (let ((trimmed (directory-file-name directory)))
    (file-name-nondirectory trimmed)))

;; Host function: Emacs-only.
(defun podman-menu--id-safe (name)
  "Return NAME with each character that a podman-lib id forbids as -."
  (replace-regexp-in-string "[^A-Za-z0-9_-]" "-" name))

;; Host function: Emacs-only.
(defun podman-menu--concat (&rest strings)
  "Return the STRINGS joined with nothing between them, as one string."
  (apply #'concat strings))

;; Host function: Emacs-only.
(defun podman-menu--format (control &rest arguments)
  "Return the string that CONTROL makes from ARGUMENTS, as `format' does."
  (apply #'format control arguments))

;;;;; Projects and stacks

(cl-defstruct (podman-menu-entry
               (:constructor podman-menu--make-entry)
               (:copier nil))
  "A stack of a project, as the menu uses it.
NAME is a symbol.  STACK is a `podman-lib-stack'.  SERVICE and COMMAND
are strings or nil.  They are the service and the command that the exec
and run menus propose."
  name stack service command)

(cl-defstruct (podman-menu-project
               (:constructor podman-menu--make-project)
               (:copier nil))
  "A project: WORKDIR (host directory), NAME (the directory name of
WORKDIR, for the buffer names) and ENTRIES (a list of
`podman-menu-entry', the default stack first)."
  workdir name entries)

(defun podman-menu--strings-p (value)
  "Return non-nil if VALUE is a list of strings."
  (and (podman-menu--proper-list-p value)
       (cl-every #'stringp value)))

(defun podman-menu--stack-spec-p (plist)
  "Return non-nil if PLIST has the shape of a stack of a project.
It has :files and :project, and may have :service and :command.  No
other key is allowed."
  (and (podman-menu--proper-list-p plist)
       (let ((size (length plist)))
         (cl-evenp size))
       (let ((keys (cl-loop for (key) on plist by #'cddr
                            collect key)))
         (and (member :files keys)
              (member :project keys)))
       (cl-loop for (key value) on plist by #'cddr
                always (cl-case key
                         (:files (podman-menu--strings-p value))
                         (:project (stringp value))
                         ((:service :command) (or (null value)
                                                  (stringp value)))
                         (t nil)))))

(defun podman-menu--stack-item-p (item)
  "Return non-nil if ITEM is (NAME . STACK-PLIST) of a project."
  (and (consp item)
       (let ((name (car item))
             (plist (cdr item)))
         (and name
              (symbolp name)
              (podman-menu--stack-spec-p plist)))))

(defun podman-menu-project-spec-p (spec)
  "Return non-nil if SPEC has the shape of a project.
SPEC is (:stacks ((NAME :files FILES :project PROJECT [:service S]
[:command C]) ...)).  Only the shape is checked, with symbols, strings
and lists.  So it is a safe value of `podman-menu-project'."
  (and (podman-menu--proper-list-p spec)
       (let ((size (length spec))
             (key (car spec)))
         (and (= size 2)
              (eq key :stacks)))
       (let ((stacks (cadr spec)))
         (and (podman-menu--proper-list-p stacks)
              stacks
              (cl-every #'podman-menu--stack-item-p stacks)))))

(defun podman-menu--entry-from-item (item workdir)
  "Return the `podman-menu-entry' of ITEM, for the directory WORKDIR.
ITEM is (NAME . STACK-PLIST), as in `podman-menu-project-spec-p'."
  (let* ((name (car item))
         (plist (cdr item))
         (files (cl-getf plist :files))
         (project (cl-getf plist :project))
         (service (cl-getf plist :service))
         (command (cl-getf plist :command))
         (stack (podman-lib-stack :workdir workdir :files files
                                  :project project)))
    (podman-menu--make-entry :name name :stack stack
                             :service service :command command)))

;; lisp/podman-menu/podman-menu-tests.el tests the Model (specs,
;; projects, stacks, arguments) and the Controller (lookup, commands
;; and menu keys).
(defun podman-menu-make-project (spec workdir)
  "Return the `podman-menu-project' of SPEC for the directory WORKDIR.
SPEC must pass `podman-menu-project-spec-p'.  A relative compose file is
relative to WORKDIR."
  (cl-check-type workdir string)
  (unless (podman-menu-project-spec-p spec)
    (error "Invalid podman-menu project: %S" spec))
  (let* ((items (cl-getf spec :stacks))
         (entries (mapcar (lambda (item)
                            (podman-menu--entry-from-item item workdir))
                          items))
         (first-entry (car entries))
         (first-stack (podman-menu-entry-stack first-entry))
         (root (podman-lib-stack-workdir first-stack))
         (name (podman-menu--directory-name root)))
    (podman-menu--make-project :workdir root :name name
                               :entries entries)))

(defun podman-menu-project-entry (project name)
  "Return the entry of PROJECT named NAME.
If PROJECT has no such entry, or NAME is nil, return the first entry,
the default stack."
  (cl-check-type project podman-menu-project)
  (let* ((entries (podman-menu-project-entries project))
         (found (cl-find name entries :key #'podman-menu-entry-name)))
    (or found (car entries))))

(defun podman-menu-next-entry-name (project name)
  "Return the name of the entry after the entry NAME of PROJECT.
The entries go in the order of the declaration.  The one after the last
is the first.  The entry NAME is the one that
`podman-menu-project-entry' returns."
  (let* ((entries (podman-menu-project-entries project))
         (names (mapcar #'podman-menu-entry-name entries))
         (current (podman-menu-project-entry project name))
         (current-name (podman-menu-entry-name current))
         (position (cl-position current-name names))
         (following (1+ position))
         (count (length names))
         (next (mod following count)))
    (nth next names)))

;;;;; Arguments of the commands

(defun podman-menu-in-service-args (subcommand flags service words)
  "Return the compose arguments that run WORDS in SERVICE.
SUBCOMMAND is exec or run.  FLAGS are the flags of the subcommand."
  (let ((head (list subcommand))
        (tail (cons service words)))
    (append head flags tail)))

(defun podman-menu-exec-id (project-name service)
  "Return the podman-lib id of the exec menu command in SERVICE.
PROJECT-NAME is the name of the project."
  (let ((safe-project (podman-menu--id-safe project-name))
        (safe-service (podman-menu--id-safe service)))
    (podman-menu--concat "podman-menu-exec-" safe-project
                         "-" safe-service)))

(defun podman-menu-color-logs-args (containers)
  "Return the \"podman\" arguments that follow the colored logs of CONTAINERS."
  (let ((head (list "logs" "-f" "--names" "--color")))
    (append head containers)))

(defun podman-menu-buffer-name (project-name subcommand)
  "Return the name of the buffer of SUBCOMMAND in the project PROJECT-NAME."
  (podman-menu--format "*podman-menu %s: %s*"
                       project-name subcommand))

;;;; View

(defun podman-menu--stack-description (name)
  "Return the menu text of the stack switch, for the stack NAME."
  (podman-menu--format "Stack: %s" name))

(defun podman-menu--stack-detail (name)
  "Return the stack NAME in parentheses, for the headline of a log entry."
  (podman-menu--format "(%s)" name))

;;;; Controller

(defgroup podman-menu nil
  "A transient menu of podman commands for a compose project."
  :group 'tools)

(defvar podman-menu-dry-run nil
  "If non-nil, the commands of the menu start nothing.
They log the command and return its list of words.")

(defvar podman-menu-log-buffer-hook nil
  "Hook run in a buffer that shows container logs.
The logs are the output of \"podman-compose logs\" and of the colored
logs.  The hook runs after the command starts.")

(defvar podman-menu--command-history nil
  "History of the commands of the exec and run menus.")

(defvar-local podman-menu-project nil
  "Declaration of the compose stacks of a project, or nil.
It is a plist (:stacks ((NAME :files FILES :project PROJECT ...) ...)).
The commentary of podman-menu.el describes it.  Set it in
.dir-locals.el.  The working directory of the project is the directory
of that file.")

(put 'podman-menu-project 'safe-local-variable
     #'podman-menu-project-spec-p)

(defvar podman-menu--active nil
  "The `podman-menu-project' of the menu that was opened last.")

(defvar podman-menu--selected (make-hash-table :test 'equal)
  "Table from the working directory of a project to the name of its stack.")

;;;;; Find the project

(defun podman-menu--dir-locals-directory (directory)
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

(defun podman-menu-project-from-variable (directory)
  "Return the project that `podman-menu-project' declares, or nil.
The working directory is the directory of the dir-locals file or class
that covers DIRECTORY.  If the value comes from another place, for
example `setq-local', the working directory is DIRECTORY."
  (let ((spec podman-menu-project))
    (when spec
      (let ((workdir (or (podman-menu--dir-locals-directory directory)
                         directory)))
        (podman-menu-make-project spec workdir)))))

(defvar podman-menu-project-functions
  (list #'podman-menu-project-from-variable)
  "Functions that find the project of a directory.
Each function gets a directory.  It returns a project made with
`podman-menu-make-project', or nil.  `podman-menu' uses the
first project that a function returns.")

(defun podman-menu-find-project (directory)
  "Return the project of DIRECTORY.
Signal a `user-error' if no function of
`podman-menu-project-functions' returns one."
  (let ((project (run-hook-with-args-until-success
                  'podman-menu-project-functions directory)))
    (or project
        (user-error "No podman project here.  Set `podman-menu-project'"))))

(defun podman-menu--project ()
  "Return the project of the menu.
It is the project of the menu that was opened last.  If no menu was
opened, it is the project of `default-directory'."
  (or podman-menu--active
      (podman-menu-find-project default-directory)))

(defun podman-menu--entry ()
  "Return the selected entry of the project of the menu."
  (let* ((project (podman-menu--project))
         (workdir (podman-menu-project-workdir project))
         (name (gethash workdir podman-menu--selected)))
    (podman-menu-project-entry project name)))

(defun podman-menu--stack ()
  "Return the selected `podman-lib-stack' of the project of the menu."
  (let ((entry (podman-menu--entry)))
    (podman-menu-entry-stack entry)))

;;;;; Stack

;; lisp/podman-menu/podman-menu-tests.el tests the stack functions and
;; the commands below in a dry run.
(defun podman-menu--services ()
  "Return the service names of the selected stack."
  (let ((stack (podman-menu--stack)))
    (podman-lib-services stack)))

(defun podman-menu--switch-description (&optional _suffix)
  "Return the menu text of the stack switch."
  (let* ((entry (podman-menu--entry))
         (name (podman-menu-entry-name entry)))
    (podman-menu--stack-description name)))

(transient-define-suffix podman-menu-next-stack ()
  "Switch the menu to the next stack of the project."
  :transient t
  :description #'podman-menu--switch-description
  (interactive)
  (let* ((project (podman-menu--project))
         (workdir (podman-menu-project-workdir project))
         (entry (podman-menu--entry))
         (current (podman-menu-entry-name entry))
         (next (podman-menu-next-entry-name project current)))
    (puthash workdir next podman-menu--selected)))

;;;;; Running commands

;;;###autoload
(defun podman-menu-events-buffer ()
  "Show the events buffer of the project of the menu."
  (interactive)
  (let* ((stack (podman-menu--stack))
         (buffer (podman-lib-events-buffer stack)))
    (pop-to-buffer buffer)))

(defun podman-menu--run (cmd)
  "Run the command CMD in the working directory of the project.
In a dry run, start nothing and return the list of words."
  (let* ((project (podman-menu--project))
         (project-name (podman-menu-project-name project))
         (entry (podman-menu--entry))
         (stack-name (podman-menu-entry-name entry))
         (detail (podman-menu--stack-detail stack-name))
         (subcommand (podman-lib-subcommand cmd))
         (buffer-name (podman-menu-buffer-name project-name
                                               subcommand)))
    (if podman-menu-dry-run
        (podman-lib-dry-run cmd :detail detail)
      (podman-lib-run-comint cmd :buffer buffer-name :detail detail))))

;; After the start: `podman-lib-run-comint' calls `comint-mode', which
;; kills the local variables that a hook function sets.
;; lisp/podman-menu/podman-menu-tests.el tests this function.
(defun podman-menu--run-log-buffer-hook (buffer)
  "Run `podman-menu-log-buffer-hook' in BUFFER, if BUFFER is live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (run-hooks 'podman-menu-log-buffer-hook))))

(defun podman-menu--run-log-hook-of-run (run)
  "Run `podman-menu-log-buffer-hook' in the buffer of RUN.
Do nothing if RUN is not a `podman-lib-run', for example the list of
words of a dry run."
  (when (podman-lib-run-p run)
    (let* ((process (podman-lib-run-process-of run))
           (buffer (process-buffer process)))
      (podman-menu--run-log-buffer-hook buffer))))

;;;;; Compose commands

(defun podman-menu--compose (words)
  "Run podman-compose with the files of the stack and WORDS."
  (let* ((stack (podman-menu--stack))
         (command (apply #'podman-lib-compose stack words)))
    (podman-menu--run command)))

(defun podman-menu--podman (&rest args)
  "Run \"podman\" with ARGS in the working directory of the project."
  (let* ((stack (podman-menu--stack))
         (command (apply #'podman-lib-podman stack args)))
    (podman-menu--run command)))

(defun podman-menu--in-service (subcommand flags service command)
  "Run SUBCOMMAND (exec or run) with FLAGS of SERVICE.
COMMAND is a string.  Split it into words."
  (let* ((words (split-string-and-unquote command))
         (all (podman-menu-in-service-args subcommand flags service
                                           words)))
    (podman-menu--compose all)))

;;;;;; Reading arguments

(defun podman-menu--read-services ()
  "Read service names.  Empty input means all services."
  (let ((services (podman-menu--services)))
    (completing-read-multiple "Services (empty for all): " services)))

(defun podman-menu--read-in-service (menu)
  "Read the flags of MENU, a service and a command."
  (let* ((flags (transient-args menu))
         (services (podman-menu--services))
         (entry (podman-menu--entry))
         (default-service (podman-menu-entry-service entry))
         (default-command (podman-menu-entry-command entry))
         (service (completing-read "Service: " services nil t nil nil
                                   default-service))
         (prompt (format "Command in %s: " service))
         (command (read-string prompt nil
                               'podman-menu--command-history
                               default-command)))
    (list flags service command)))

(defun podman-menu--read-containers (prompt initial-input _history)
  "Read container names for the colored logs.  Return one string.
Use PROMPT and INITIAL-INPUT.  The names have commas between them."
  (let* ((stack (podman-menu--stack))
         (names (podman-lib-project-containers stack))
         (chosen (completing-read-multiple prompt names nil t initial-input)))
    (string-join chosen ",")))

(defun podman-menu--compose-services (subcommand flags services)
  "Run \"podman-compose SUBCOMMAND\" with FLAGS for SERVICES."
  (let* ((head (list subcommand))
         (words (append head flags services)))
    (podman-menu--compose words)))

(defun podman-menu-up (flags services)
  "Run \"podman-compose up\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'podman-menu-up-menu))
          (services (podman-menu--read-services)))
     (list flags services)))
  (podman-menu--compose-services "up" flags services))

(defun podman-menu-down ()
  "Run \"podman-compose down\"."
  (interactive)
  (podman-menu--compose '("down")))

(defun podman-menu-stop (services)
  "Run \"podman-compose stop\" for SERVICES."
  (interactive
   (let ((services (podman-menu--read-services)))
     (list services)))
  (podman-menu--compose-services "stop" nil services))

(defun podman-menu-build (flags services)
  "Run \"podman-compose build\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'podman-menu-build-menu))
          (services (podman-menu--read-services)))
     (list flags services)))
  (podman-menu--compose-services "build" flags services))

(defun podman-menu-ps ()
  "Run \"podman-compose ps\"."
  (interactive)
  (podman-menu--compose '("ps")))

(defun podman-menu-logs (flags services)
  "Run \"podman-compose logs\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'podman-menu-logs-menu))
          (services (podman-menu--read-services)))
     (list flags services)))
  (let ((run (podman-menu--compose-services "logs" flags services)))
    (podman-menu--run-log-hook-of-run run)
    run))

(defun podman-menu-exec (flags service command)
  "Run COMMAND in SERVICE with \"podman-compose exec\" and FLAGS."
  (interactive (podman-menu--read-in-service
                'podman-menu-exec-menu))
  (let* ((project (podman-menu--project))
         (project-name (podman-menu-project-name project))
         (stack (podman-menu--stack))
         (words (split-string-and-unquote command))
         (id (podman-menu-exec-id project-name service))
         (exec (podman-lib-exec stack :service service :flags flags
                                :command words :id id)))
    (podman-menu--run exec)))

(defun podman-menu-run (flags service command)
  "Run COMMAND in a new container of SERVICE with \"podman-compose run\".
FLAGS are the flags of the command."
  (interactive (podman-menu--read-in-service
                'podman-menu-run-menu))
  (podman-menu--in-service "run" flags service command))

;;;;; Podman commands

(defun podman-menu-containers ()
  "Run \"podman ps -a\"."
  (interactive)
  (podman-menu--podman "ps" "-a"))

(defun podman-menu-images ()
  "Run \"podman images\"."
  (interactive)
  (podman-menu--podman "images"))

(defun podman-menu-volumes ()
  "Run \"podman volume ls\"."
  (interactive)
  (podman-menu--podman "volume" "ls"))

(defun podman-menu-inspect-log-config (name)
  "Show the log configuration of the container NAME."
  (interactive
   (let* ((stack (podman-menu--stack))
          (names (podman-lib-project-containers stack :all t))
          (name (completing-read "Container: " names nil t)))
     (list name)))
  (podman-menu--podman
   "inspect" "--format" "{{.HostConfig.LogConfig}}" name))

(defun podman-menu-cgroup-manager ()
  "Show the cgroup manager of podman."
  (interactive)
  (podman-menu--podman "info" "--format" "{{.Host.CgroupManager}}"))

(defun podman-menu-color-logs (containers)
  "Follow the colored logs of CONTAINERS, a list of names.
If CONTAINERS is nil, use all running containers of the project."
  (interactive
   (let* ((args (transient-args 'podman-menu-color-logs-menu))
          (value (transient-arg-value "--containers=" args))
          (names (and value (split-string value "," t))))
     (list names)))
  (let* ((stack (podman-menu--stack))
         (running (unless containers
                    (podman-lib-project-containers stack)))
         (chosen (or containers running))
         (args (podman-menu-color-logs-args chosen)))
    (unless chosen
      (user-error "No running container"))
    (let ((run (apply #'podman-menu--podman args)))
      (podman-menu--run-log-hook-of-run run)
      run)))

;;;;; Menus

(transient-define-prefix podman-menu-up-menu ()
  "Run \"podman-compose up\"."
  :value '("-d")
  ["Flags"
   ("-d" "Detach" "-d")
   ("-n" "No recreate" "--no-recreate")
   ("-r" "Force recreate" "--force-recreate")]
  ["Run"
   ("u" "Up" podman-menu-up)])

(transient-define-prefix podman-menu-build-menu ()
  "Run \"podman-compose build\"."
  ["Flags"
   ("-p" "Pull" "--pull")
   ("-n" "No cache" "--no-cache")]
  ["Run"
   ("b" "Build" podman-menu-build)])

(transient-define-prefix podman-menu-logs-menu ()
  "Run \"podman-compose logs\"."
  ["Flags"
   ("-f" "Follow" "-f")
   ("-n" "Container name on each line" "-n")]
  ["Run"
   ("l" "Logs" podman-menu-logs)])

(transient-define-prefix podman-menu-exec-menu ()
  "Run \"podman-compose exec\"."
  ["Flags"
   ("-T" "No pty" "-T")]
  ["Run"
   ("e" "Exec" podman-menu-exec)])

(transient-define-prefix podman-menu-run-menu ()
  "Run \"podman-compose run\"."
  :value '("--rm" "--no-deps")
  ["Flags"
   ("-r" "Remove the container" "--rm")
   ("-n" "No dependencies" "--no-deps")]
  ["Run"
   ("r" "Run" podman-menu-run)])

(transient-define-prefix podman-menu-color-logs-menu ()
  "Follow the colored logs of the containers with \"podman logs\"."
  ["Containers"
   ("c" "Containers" "--containers="
    :reader podman-menu--read-containers)]
  ["Run"
   ("l" "Show logs" podman-menu-color-logs)])

(transient-define-prefix podman-menu-prefix ()
  "Menu of the podman and podman-compose commands of a project.
`podman-menu' and `podman-menu-open' open it."
  ["Stack"
   ("s" podman-menu-next-stack)]
  [["Compose"
    ("u" "Up..." podman-menu-up-menu)
    ("d" "Down" podman-menu-down)
    ("S" "Stop" podman-menu-stop)
    ("b" "Build..." podman-menu-build-menu)
    ("p" "Ps" podman-menu-ps)
    ("l" "Logs..." podman-menu-logs-menu)
    ("e" "Exec..." podman-menu-exec-menu)
    ("r" "Run..." podman-menu-run-menu)]
   ["Podman"
    ("P" "All containers" podman-menu-containers)
    ("i" "Images" podman-menu-images)
    ("v" "Volumes" podman-menu-volumes)
    ("I" "Log config of a container" podman-menu-inspect-log-config)
    ("c" "Cgroup manager" podman-menu-cgroup-manager)
    ("L" "Colored logs..." podman-menu-color-logs-menu)]
   ["Other"
    ("E" "Events buffer" podman-menu-events-buffer)]])

(defun podman-menu-open (project)
  "Open the podman menu for PROJECT, a `podman-menu-project'."
  (cl-check-type project podman-menu-project)
  (setq podman-menu--active project)
  (podman-menu-prefix))

;;;###autoload
(defun podman-menu ()
  "Open the podman menu for the project of `default-directory'.
The commentary of podman-menu.el tells how to declare a project."
  (interactive)
  (let ((project (podman-menu-find-project default-directory)))
    (podman-menu-open project)))

;;;###autoload
(defun podman-menu-for-project ()
  "Open the podman menu for the current project of project.el.
From the menu of `project-switch-project', it is the chosen project."
  (interactive)
  (let* ((project (project-current t))
         (root (project-root project)))
    ;; project-switch-project does not bind default-directory, and
    ;; `podman-menu' reads `podman-menu-project' of the current buffer.
    ;; So read the dir-locals of the project in a buffer of its root.
    ;; The menu keeps the project for its suffixes.
    (with-temp-buffer
      (setq default-directory root)
      (hack-dir-local-variables-non-file-buffer)
      (podman-menu))))

;;;###autoload
(defun podman-menu-add-project-keys ()
  "Bind `podman-menu-for-project' to P in the project keys.
The keys are C-x p P and P in the menu of `project-switch-project'."
  (keymap-set project-prefix-map "P" #'podman-menu-for-project)
  (add-to-list 'project-switch-commands
               '(podman-menu-for-project "Podman" ?P) t))

(provide 'podman-menu)

;;; podman-menu.el ends here
