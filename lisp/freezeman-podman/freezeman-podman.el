;;; freezeman-podman.el --- Transient menu for the Freezeman containers -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; A transient menu for the podman and podman-compose commands of the
;; Freezeman container stack (https://github.com/c3g/freezeman).  The
;; commands and flags are the ones that oci/README.md,
;; oci/DEVELOPMENT.md and DEPLOYMENT.md of the checkout use.
;;
;; `freezeman-podman' opens the main menu:
;;
;; - s: switch the stack between dev (default) and prod.  The dev stack
;;   uses oci/compose.base.yaml, oci/compose.dev.yaml and the files of
;;   `freezeman-compose-extra-files' (`freezeman' reads them).  The
;;   prod stack uses oci/compose.base.yaml and oci/compose.prod.yaml.
;; - u, b, l, e, r: menus of "up", "build", "logs", "exec" and "run"
;;   with their switches.  d, S and p run "down", "stop" and "ps".
;; - P, i, v, V, I, c: "podman ps -a", "images", "volume ls", remove the
;;   database volume, show the log configuration of a container, show
;;   the cgroup manager.
;; - L: menu of the colored logs of the containers (podman logs).
;; - R: restore a production database in the dev stack.  It follows
;;   "Restore a production database" of oci/DEVELOPMENT.md.
;; - E: `freezeman-podman-events-buffer'.
;;
;; Each command runs in a buffer "*freezeman-podman: SUBCOMMAND*" in
;; `comint-mode', with a pty, so an interactive "exec dev bash" works.
;; The commands are lists of words.  No shell reads them.
;;
;; Like Eglot, the package keeps one events buffer for each Freezeman
;; checkout: "*freezeman-podman events: NAME*", where NAME is the
;; directory name of the checkout.  Two checkouts with the same
;; directory name share one buffer.  It logs the start and the end of
;; each command, each restore step and retry, each lookup with
;; `call-process' and each dry run.  The command lines are quoted for a
;; shell, so you can copy them into a terminal.  The buffer has no size
;; limit.
;;
;; The standard output of a command stays in the command buffer.  The
;; standard error goes to both buffers, as "[stderr]" entries in the
;; events buffer.  This catches the errors of podman and podman-compose
;; (for example an unknown service), and, for the steps of the restore
;; (no pty), the errors of the container command.  With a pty, the
;; container command writes standard output and standard error to the
;; same terminal.  So its errors stay in the command buffer only.
;;
;; If `freezeman-podman-dry-run' is non-nil, the commands start nothing.
;; They log the command and return its list of words.
;;
;; Example with use-package:
;;
;;   (use-package freezeman-podman
;;     :load-path "path/to/freezeman-podman"
;;     :commands (freezeman-podman freezeman-podman-events-buffer))

;;; Code:

(require 'comint)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'freezeman)

(defgroup freezeman-podman nil
  "Transient menu for the Freezeman containers."
  :group 'tools)

(defvar freezeman-podman-stack 'dev
  "Stack of the commands: `dev' or `prod'.")

(defvar freezeman-podman-dry-run nil
  "If non-nil, the commands start nothing.
They log the command and return its list of words.")

(defconst freezeman-podman--project "freezeman"
  "Name of the compose project of Freezeman.")

(defconst freezeman-podman--db-volume "freezeman_pgdata"
  "Name of the volume of the database.")

(defconst freezeman-podman--pg-ready-tries 60
  "Number of pg_isready tries before the restore stops.")

(defconst freezeman-podman--pg-ready-delay 2
  "Seconds between two pg_isready tries.")

(defvar freezeman-podman--command-history nil
  "History of the commands of the exec and run menus.")

;;;; Stack

;; lisp/freezeman-podman/freezeman-podman-tests.el tests the stack
;; functions and the commands below in a dry run.
(defun freezeman-podman--services ()
  "Return the service names of the current stack."
  (if (eq freezeman-podman-stack 'prod)
      '("db" "backend" "web")
    '("db" "dev")))

(defun freezeman-podman--compose-args (root)
  "Return the \"-f FILE\" arguments of the current stack for ROOT.
The dev stack keeps the files of `freezeman-compose-extra-files'.  The
prod stack has no \"dev\" service for them to override."
  (if (eq freezeman-podman-stack 'prod)
      (let* ((oci (file-name-concat root "oci"))
             (base (file-name-concat oci "compose.base.yaml"))
             (prod (file-name-concat oci "compose.prod.yaml")))
        (list "-f" base "-f" prod))
    (freezeman--compose-args root)))

(defun freezeman-podman--stack-description (&optional _suffix)
  "Return the menu text of the stack switch."
  (format "Stack: %s" freezeman-podman-stack))

(transient-define-suffix freezeman-podman-toggle-stack ()
  "Switch between the dev and prod stacks."
  :transient t
  :description #'freezeman-podman--stack-description
  (interactive)
  (setq freezeman-podman-stack
        (if (eq freezeman-podman-stack 'dev) 'prod 'dev)))

;;;; Command words

(defun freezeman-podman--short-words (words)
  "Return WORDS without the \"-f FILE\" pairs after the program."
  (let ((rest (cdr words))
        (program (car words)))
    (while (equal (car rest) "-f")
      (setq rest (cddr rest)))
    (cons program rest)))

(defun freezeman-podman--command-line (words)
  "Return WORDS quoted for a shell and joined with spaces."
  (let ((quoted (mapcar #'shell-quote-argument words)))
    (string-join quoted " ")))

(defun freezeman-podman--short-command (words)
  "Return the quoted command line of WORDS without the compose files."
  (let ((short (freezeman-podman--short-words words)))
    (freezeman-podman--command-line short)))

(defun freezeman-podman--subcommand (words)
  "Return the subcommand name of WORDS, for example \"up\" or \"volume rm\"."
  (let* ((short (freezeman-podman--short-words words))
         (rest (cdr short))
         (names (seq-take-while (lambda (word) (not (string-prefix-p "-" word)))
                                rest))
         (first-names (seq-take names 2)))
    (string-join first-names " ")))

(defun freezeman-podman--require-program (program)
  "Signal a `user-error' if PROGRAM is not installed."
  (unless (executable-find program)
    (user-error "%s is not installed" program)))

;;;; Events buffer

(defvar-local freezeman-podman--events-root nil
  "Root of the Freezeman checkout that the events buffer belongs to.")

(define-derived-mode freezeman-podman-events-mode special-mode
  "Freezeman-Podman-Events"
  "Mode of the events buffer of freezeman-podman.")

(defun freezeman-podman--events-buffer (root)
  "Return the events buffer of the checkout ROOT.  Make it if necessary."
  (let* ((directory (directory-file-name root))
         (name (file-name-nondirectory directory))
         (buffer-name (format "*freezeman-podman events: %s*" name))
         (buffer (get-buffer-create buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'freezeman-podman-events-mode)
        (freezeman-podman-events-mode))
      (setq freezeman-podman--events-root root))
    buffer))

;;;###autoload
(defun freezeman-podman-events-buffer ()
  "Show the events buffer of the current Freezeman checkout."
  (interactive)
  (let* ((root (freezeman--root))
         (buffer (freezeman-podman--events-buffer root)))
    (pop-to-buffer buffer)))

(defun freezeman-podman--timestamp ()
  "Return the current time for an entry of the events buffer."
  (format-time-string "%H:%M:%S.%3N"))

(defun freezeman-podman--window-at-end-p (window)
  "Return non-nil if the point of WINDOW is at the end of its buffer.
The current buffer must be the buffer of WINDOW."
  (let ((end (point-max))
        (position (window-point window)))
    (= position end)))

;; lisp/freezeman-podman/freezeman-podman-tests.el tests the entries.
(defun freezeman-podman--log (root kind headline &optional body)
  "Add an entry to the events buffer of ROOT.
The entry has the line \"[KIND] TIME HEADLINE\" and then BODY.  Like
Eglot, only the windows with the point at the end follow the buffer."
  (let* ((buffer (freezeman-podman--events-buffer root))
         (time (freezeman-podman--timestamp))
         (head (format "[%s] %s %s\n" kind time headline))
         (tail (or body ""))
         (entry (concat head tail))
         (ends-with-newline (string-suffix-p "\n" entry)))
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (windows (get-buffer-window-list buffer nil t))
             (following (seq-filter #'freezeman-podman--window-at-end-p
                                    windows)))
        (save-excursion
          (goto-char (point-max))
          (insert entry)
          (unless ends-with-newline
            (insert "\n")))
        (dolist (window following)
          (set-window-point window (point-max)))))))

;;;; Synchronous lookups

;; lisp/freezeman-podman/freezeman-podman-tests.el tests this function
;; with a stub of `call-process'.
(defun freezeman-podman--call (root words)
  "Run WORDS in ROOT with `call-process'.  Return (STATUS . OUTPUT).
Log the call and its standard error in the events buffer."
  (let ((program (car words))
        (args (cdr words)))
    (freezeman-podman--require-program program)
    (let* ((default-directory root)
           (stderr-file (make-temp-file "freezeman-podman-stderr"))
           (destination (list t stderr-file))
           (short (freezeman-podman--short-command words))
           status output stderr)
      (unwind-protect
          (progn
            (with-temp-buffer
              (setq status (apply #'call-process program nil destination nil
                                  args))
              (setq output (buffer-string)))
            (with-temp-buffer
              (insert-file-contents stderr-file)
              (setq stderr (buffer-string))))
        (delete-file stderr-file))
      (let ((headline (format "%s (exit %s)" short status)))
        (freezeman-podman--log root "sync" headline output))
      (unless (string-empty-p stderr)
        (freezeman-podman--log root "stderr" short stderr))
      (cons status output))))

(defun freezeman-podman--project-containers (root &optional all)
  "Return the names of the running containers of the project in ROOT.
If ALL is non-nil, also return the stopped containers."
  (let* ((subcommand (if all '("ps" "-a") '("ps")))
         (label (concat "label=io.podman.compose.project="
                        freezeman-podman--project))
         (options (list "--format" "{{.Names}}" "--filter" label))
         (words (append '("podman") subcommand options))
         (result (freezeman-podman--call root words))
         (status (car result))
         (output (cdr result)))
    (unless (eql status 0)
      (user-error "podman ps failed.  See the events buffer"))
    (split-string output "\n" t)))

;;;; Runner

(defun freezeman-podman--dry-run (root words &optional detail)
  "Log WORDS as a dry run in the events buffer of ROOT.  Return WORDS.
DETAIL is text after the stack in the headline."
  (let* ((command (freezeman-podman--command-line words))
         (stack (format "(%s)" freezeman-podman-stack))
         (extra (or detail ""))
         (text (concat stack " " extra))
         (headline (string-trim text)))
    (message "%s" command)
    (freezeman-podman--log root "dry run" headline command)
    words))

(defun freezeman-podman--show (process string)
  "Insert STRING in the buffer of PROCESS, at the end of the output.
`comint-output-filter' handles a process that runs.  For a process that
ended, it fails, because the ANSI color code looks for a live process
in the buffer.  So insert the text at the end of the buffer."
  (let ((buffer (process-buffer process)))
    (when (buffer-live-p buffer)
      (if (process-live-p process)
          (comint-output-filter process string)
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (save-excursion
              (goto-char (point-max))
              (insert string))))))))

;; lisp/freezeman-podman/freezeman-podman-tests.el tests this filter.
(defun freezeman-podman--stderr-filter (process string)
  "Log STRING, standard error of a command, and show it in its buffer.
PROCESS is the pipe process that receives the standard error."
  (let ((root (process-get process 'freezeman-podman-root))
        (short (process-get process 'freezeman-podman-short))
        (target (process-get process 'freezeman-podman-target)))
    (freezeman-podman--log root "stderr" short string)
    (when target
      (freezeman-podman--show target string))))

(defun freezeman-podman--spawn (root words buffer type sentinel &optional coding)
  "Start WORDS in BUFFER and return the process.
TYPE is the connection type, `pty' or `pipe'.  SENTINEL is the
sentinel of the process.  CODING is the coding system of the process.
BUFFER must be in `comint-mode'.  The standard error goes to a pipe
process, which `freezeman-podman--stderr-filter' reads.  This is what
`make-comint-in-buffer' cannot do."
  (let* ((short (freezeman-podman--short-command words))
         (stderr (make-pipe-process
                  :name "freezeman-podman-stderr"
                  :noquery t
                  :filter #'freezeman-podman--stderr-filter))
         (process (make-process
                   :name "freezeman-podman"
                   :buffer buffer
                   :command words
                   :connection-type type
                   :coding coding
                   :noquery t
                   :stderr stderr
                   :filter #'comint-output-filter
                   :sentinel sentinel)))
    (process-put stderr 'freezeman-podman-root root)
    (process-put stderr 'freezeman-podman-short short)
    (process-put stderr 'freezeman-podman-target process)
    (process-put process 'freezeman-podman-root root)
    (process-put process 'freezeman-podman-short short)
    (process-put process 'freezeman-podman-stderr stderr)
    ;; As `comint-exec' does: the output goes after the text that the
    ;; buffer already has.
    (with-current-buffer buffer
      (set-marker (process-mark process) (point-max)))
    process))

(defun freezeman-podman--finish (process)
  "Log the end of PROCESS and show it in its buffer.
Return the exit status, or nil if a signal ended PROCESS."
  (let* ((root (process-get process 'freezeman-podman-root))
         (short (process-get process 'freezeman-podman-short))
         (stderr (process-get process 'freezeman-podman-stderr))
         (code (process-exit-status process))
         (signaled (eq (process-status process) 'signal))
         (word (if signaled "signal" "exit"))
         (kind (format "%s %d" word code))
         (line (format "\nProcess finished: %s [%s]\n" short kind)))
    ;; The pipe of the standard error is read apart from the process.
    ;; Read what is left before the pipe process goes away.
    (when (process-live-p stderr)
      (accept-process-output stderr 0.05)
      (delete-process stderr))
    (freezeman-podman--log root kind short)
    (freezeman-podman--show process line)
    (and (not signaled) code)))

(defun freezeman-podman--sentinel (process _event)
  "Sentinel of the commands: log the end of PROCESS."
  (unless (process-live-p process)
    (freezeman-podman--finish process)))

(defun freezeman-podman--prepare-buffer (name root)
  "Return the buffer NAME, empty and in `comint-mode', for a command in ROOT.
If a process of the buffer runs, ask the user to kill it."
  (let* ((buffer (get-buffer-create name))
         (old (get-buffer-process buffer)))
    (when old
      (let ((question (format "%s has a running process.  Kill it? " name)))
        (unless (yes-or-no-p question)
          (user-error "The command did not start")))
      (delete-process old))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (comint-mode)
      (setq default-directory root))
    buffer))

(defun freezeman-podman--start (root words)
  "Start WORDS in ROOT in a comint buffer.  Return the process."
  (let* ((subcommand (freezeman-podman--subcommand words))
         (name (format "*freezeman-podman: %s*" subcommand))
         (buffer (freezeman-podman--prepare-buffer name root))
         (command (freezeman-podman--command-line words))
         (headline (format "(%s) %s" freezeman-podman-stack root))
         (body (format "%s\nOutput in %s\n" command name))
         (default-directory root))
    (freezeman-podman--log root "start" headline body)
    (let ((process (freezeman-podman--spawn
                    root words buffer 'pty #'freezeman-podman--sentinel)))
      (pop-to-buffer buffer)
      process)))

(defun freezeman-podman--run (program args)
  "Run PROGRAM with ARGS in the root of the Freezeman checkout.
In a dry run, start nothing and return the list of words."
  (let* ((root (freezeman--root))
         (words (cons program args)))
    (if freezeman-podman-dry-run
        (freezeman-podman--dry-run root words)
      (freezeman-podman--require-program program)
      (freezeman-podman--start root words))))

(defun freezeman-podman--compose (words)
  "Run podman-compose with the files of the stack and WORDS."
  (let* ((root (freezeman--root))
         (files (freezeman-podman--compose-args root))
         (args (append files words)))
    (freezeman-podman--run "podman-compose" args)))

(defun freezeman-podman--in-service (subcommand flags service command)
  "Run SUBCOMMAND (exec or run) with FLAGS of SERVICE.
COMMAND is a string.  Split it into words."
  (let* ((words (split-string-and-unquote command))
         (tail (cons service words))
         (all (append (list subcommand) flags tail)))
    (freezeman-podman--compose all)))

;;;; Reading arguments

(defun freezeman-podman--read-services ()
  "Read service names.  Empty input means all services."
  (let ((services (freezeman-podman--services)))
    (completing-read-multiple "Services (empty for all): " services)))

(defun freezeman-podman--read-in-service (menu)
  "Read the flags of MENU, a service and a command."
  (let* ((flags (transient-args menu))
         (services (freezeman-podman--services))
         (default-service (if (eq freezeman-podman-stack 'prod) "backend" "dev"))
         (service (completing-read "Service: " services nil t nil nil
                                   default-service))
         (default-command (if (eq freezeman-podman-stack 'prod) "sh" "bash"))
         (prompt (format "Command in %s: " service))
         (command (read-string prompt nil 'freezeman-podman--command-history
                               default-command)))
    (list flags service command)))

(defun freezeman-podman--read-containers (prompt initial-input _history)
  "Read container names for the colored logs.  Return one string.
Use PROMPT and INITIAL-INPUT.  The names have commas between them."
  (let* ((root (freezeman--root))
         (names (freezeman-podman--project-containers root))
         (chosen (completing-read-multiple prompt names nil t initial-input)))
    (string-join chosen ",")))

(defun freezeman-podman--read-backup-file (prompt initial-input _history)
  "Read the file of a database backup.
Use PROMPT.  INITIAL-INPUT is the earlier file.  Start in backups/ of
the checkout."
  (let* ((root (freezeman--root))
         (directory (file-name-concat root "backups/"))
         (file (read-file-name prompt directory initial-input t)))
    (expand-file-name file)))

;;;; Compose commands

(defun freezeman-podman--compose-services (subcommand flags services)
  "Run \"podman-compose SUBCOMMAND\" with FLAGS for SERVICES."
  (let* ((head (list subcommand))
         (words (append head flags services)))
    (freezeman-podman--compose words)))

(defun freezeman-podman-up (flags services)
  "Run \"podman-compose up\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'freezeman-podman-up-menu))
          (services (freezeman-podman--read-services)))
     (list flags services)))
  (freezeman-podman--compose-services "up" flags services))

(defun freezeman-podman-down ()
  "Run \"podman-compose down\"."
  (interactive)
  (freezeman-podman--compose '("down")))

(defun freezeman-podman-stop (services)
  "Run \"podman-compose stop\" for SERVICES."
  (interactive
   (let ((services (freezeman-podman--read-services)))
     (list services)))
  (freezeman-podman--compose-services "stop" nil services))

(defun freezeman-podman-build (flags services)
  "Run \"podman-compose build\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'freezeman-podman-build-menu))
          (services (freezeman-podman--read-services)))
     (list flags services)))
  (freezeman-podman--compose-services "build" flags services))

(defun freezeman-podman-ps ()
  "Run \"podman-compose ps\"."
  (interactive)
  (freezeman-podman--compose '("ps")))

(defun freezeman-podman-logs (flags services)
  "Run \"podman-compose logs\" with FLAGS for SERVICES."
  (interactive
   (let* ((flags (transient-args 'freezeman-podman-logs-menu))
          (services (freezeman-podman--read-services)))
     (list flags services)))
  (freezeman-podman--compose-services "logs" flags services))

(defun freezeman-podman-exec (flags service command)
  "Run COMMAND in SERVICE with \"podman-compose exec\" and FLAGS."
  (interactive (freezeman-podman--read-in-service 'freezeman-podman-exec-menu))
  (freezeman-podman--in-service "exec" flags service command))

(defun freezeman-podman-run (flags service command)
  "Run COMMAND in a new container of SERVICE with \"podman-compose run\".
FLAGS are the flags of the command."
  (interactive (freezeman-podman--read-in-service 'freezeman-podman-run-menu))
  (freezeman-podman--in-service "run" flags service command))

;;;; Podman commands

(defun freezeman-podman-containers ()
  "Run \"podman ps -a\"."
  (interactive)
  (freezeman-podman--run "podman" '("ps" "-a")))

(defun freezeman-podman-images ()
  "Run \"podman images\"."
  (interactive)
  (freezeman-podman--run "podman" '("images")))

(defun freezeman-podman-volumes ()
  "Run \"podman volume ls\"."
  (interactive)
  (freezeman-podman--run "podman" '("volume" "ls")))

(defun freezeman-podman-remove-db-volume ()
  "Remove the volume of the database, after a confirmation."
  (interactive)
  (let* ((question (format "Delete the volume %s and the database in it? "
                           freezeman-podman--db-volume))
         (args (list "volume" "rm" freezeman-podman--db-volume)))
    (when (or freezeman-podman-dry-run (yes-or-no-p question))
      (freezeman-podman--run "podman" args))))

(defun freezeman-podman-inspect-log-config (name)
  "Show the log configuration of the container NAME."
  (interactive
   (let* ((root (freezeman--root))
          (names (freezeman-podman--project-containers root t))
          (name (completing-read "Container: " names nil t)))
     (list name)))
  (let ((args (list "inspect" "--format" "{{.HostConfig.LogConfig}}" name)))
    (freezeman-podman--run "podman" args)))

(defun freezeman-podman-cgroup-manager ()
  "Show the cgroup manager of podman."
  (interactive)
  (freezeman-podman--run
   "podman" '("info" "--format" "{{.Host.CgroupManager}}")))

(defun freezeman-podman-color-logs (containers)
  "Follow the colored logs of CONTAINERS, a list of names.
If CONTAINERS is nil, use all running containers of the project."
  (interactive
   (let* ((args (transient-args 'freezeman-podman-color-logs-menu))
          (value (transient-arg-value "--containers=" args))
          (names (and value (split-string value "," t))))
     (list names)))
  (let* ((root (freezeman--root))
         (chosen (or containers (freezeman-podman--project-containers root)))
         (args (append '("logs" "-f" "--names" "--color") chosen)))
    (unless chosen
      (user-error "No running Freezeman container"))
    (freezeman-podman--run "podman" args)))

;;;; Restore

;; lisp/freezeman-podman/freezeman-podman-tests.el tests the steps in a
;; dry run.
(defun freezeman-podman--restore-steps (root file migrate reset-role)
  "Return the steps that restore the backup FILE in the dev stack of ROOT.
Each step is a plist with :words, and maybe :stdin-file and :retry.
If MIGRATE is non-nil, add the Django migrations.  If RESET-ROLE is
non-nil, give the role of the application its development settings.
The container steps use -T, because they run without a pty."
  (let* ((files (freezeman-podman--compose-args root))
         (compose (cons "podman-compose" files))
         (down (append compose '("down")))
         (remove-volume (list "podman" "volume" "rm" freezeman-podman--db-volume))
         (up-db (append compose '("up" "-d" "db")))
         (ready (append compose '("exec" "-T" "db" "pg_isready" "-h" "127.0.0.1"
                                  "-U" "postgres" "-d" "fms")))
         ;; The dump has the role postgres.  The server has it already.
         (restore-script (concat "gunzip -c"
                                 " | grep -vE '^(CREATE|ALTER) ROLE postgres[ ;]'"
                                 " | psql -U postgres -d postgres"))
         (restore-tail (list "exec" "-T" "db" "sh" "-c" restore-script))
         (restore (append compose restore-tail))
         (up-all (append compose '("up" "-d")))
         (migrate-script (concat "cd backend && python manage.py migrate"
                                 " && python manage.py createinitialrevisions"))
         (migrate-tail (list "exec" "-T" "dev" "sh" "-c" migrate-script))
         (migrate-words (append compose migrate-tail))
         ;; The db container has these variables from .env, so Emacs
         ;; never reads the password.
         (role-script (concat "psql -U postgres -d postgres"
                              " -c \"ALTER ROLE \\\"$FMS_DB_USER\\\" LOGIN CREATEDB"
                              " PASSWORD '$FMS_DB_PASSWORD'\""
                              " -c \"ALTER DATABASE \\\"$POSTGRES_DB\\\""
                              " OWNER TO \\\"$FMS_DB_USER\\\"\""))
         (reset-tail (list "exec" "-T" "db" "sh" "-c" role-script))
         (reset-words (append compose reset-tail))
         (step-down (list :words down))
         (step-remove (list :words remove-volume))
         (step-up-db (list :words up-db))
         (step-ready (list :words ready
                           :retry freezeman-podman--pg-ready-tries))
         (step-restore (list :words restore :stdin-file file))
         (step-up-all (list :words up-all))
         (step-migrate (list :words migrate-words))
         (step-reset (list :words reset-words))
         (steps (list step-down step-remove step-up-db step-ready
                      step-restore step-up-all))
         (migrate-steps (and migrate (list step-migrate)))
         (reset-steps (and reset-role (list step-reset))))
    (append steps migrate-steps reset-steps)))

(defun freezeman-podman--send-file (process file)
  "Send the bytes of FILE to the standard input of PROCESS, then close it."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (process-send-region process (point-min) (point-max)))
  (process-send-eof process))

(defun freezeman-podman--start-step (root buffer steps index total tries)
  "Start the first of STEPS in BUFFER.
INDEX and TOTAL give its place in the restore.  TRIES is the number of
the try of a step with :retry."
  (when (buffer-live-p buffer)
    (let* ((step (car steps))
           (words (plist-get step :words))
           (stdin-file (plist-get step :stdin-file))
           (retry (plist-get step :retry))
           (command (freezeman-podman--command-line words))
           (command-line (concat command "\n"))
           (short (freezeman-podman--short-command words))
           (kind (if (> tries 1)
                     (format "retry %d/%d" tries retry)
                   (format "restore step %d/%d" index total)))
           (header (format "\n=== %s: %s ===\n" kind short))
           (coding (and stdin-file '(utf-8-unix . no-conversion)))
           (default-directory root))
      (freezeman-podman--log root kind short command-line)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert header)))
      (let ((process (freezeman-podman--spawn
                      root words buffer 'pipe
                      #'freezeman-podman--step-sentinel coding))
            (state (list :root root :buffer buffer :steps steps :index index
                         :total total :tries tries)))
        (process-put process 'freezeman-podman-state state)
        (when stdin-file
          (freezeman-podman--send-file process stdin-file))))))

(defun freezeman-podman--step-sentinel (process _event)
  "Sentinel of a restore step: start the next step, retry or stop."
  (unless (process-live-p process)
    (let* ((status (freezeman-podman--finish process))
           (state (process-get process 'freezeman-podman-state))
           (root (plist-get state :root))
           (buffer (plist-get state :buffer))
           (steps (plist-get state :steps))
           (index (plist-get state :index))
           (total (plist-get state :total))
           (tries (plist-get state :tries))
           (step (car steps))
           (retry (plist-get step :retry))
           (later (cdr steps))
           (next-index (1+ index))
           (next-tries (1+ tries)))
      (cond
       ((eql status 0)
        (if later
            (freezeman-podman--start-step root buffer later next-index total 1)
          (message "Freezeman restore finished")))
       ((and retry (< tries retry))
        (run-at-time freezeman-podman--pg-ready-delay nil
                     #'freezeman-podman--start-step
                     root buffer steps index total next-tries))
       (t
        (let ((headline (format "step %d/%d" index total)))
          (freezeman-podman--log root "restore failed" headline))
        (when (buffer-live-p buffer)
          (display-buffer buffer))
        (message "Freezeman restore stopped at step %d/%d" index total))))))

(defun freezeman-podman--run-steps (root steps)
  "Run STEPS in order in the buffer \"*freezeman-podman: restore*\".
Stop at the first step that fails.  In a dry run, start nothing and
return STEPS."
  (if freezeman-podman-dry-run
      (let ((total (length steps))
            (index 0))
        (dolist (step steps)
          (setq index (1+ index))
          (let ((words (plist-get step :words))
                (detail (format "restore step %d/%d" index total)))
            (freezeman-podman--dry-run root words detail)))
        steps)
    (let ((buffer (freezeman-podman--prepare-buffer
                   "*freezeman-podman: restore*" root))
          (total (length steps)))
      (freezeman-podman--start-step root buffer steps 1 total 1)
      (pop-to-buffer buffer)
      steps)))

(defun freezeman-podman-restore (file migrate reset-role)
  "Restore the backup FILE in the dev stack, after a confirmation.
It deletes the development database.  If MIGRATE is non-nil, run the
Django migrations after it.  If RESET-ROLE is non-nil, give the role of
the application its development settings after it."
  (interactive
   (let* ((args (transient-args 'freezeman-podman-restore-menu))
          (file (transient-arg-value "--file=" args))
          (migrate (member "--migrate" args))
          (reset-role (member "--reset-role" args)))
     (list file migrate reset-role)))
  (when (eq freezeman-podman-stack 'prod)
    (user-error "The restore is for the dev stack.  Switch the stack"))
  (unless file
    (user-error "Choose a backup file first"))
  (let* ((root (freezeman--root))
         (question (format "Delete the development database and restore %s? "
                           file)))
    (when (or freezeman-podman-dry-run (yes-or-no-p question))
      (unless freezeman-podman-dry-run
        (freezeman-podman--require-program "podman-compose"))
      (let ((steps (freezeman-podman--restore-steps
                    root file migrate reset-role)))
        (freezeman-podman--run-steps root steps)))))

;;;; Menus

(transient-define-prefix freezeman-podman-up-menu ()
  "Run \"podman-compose up\"."
  :value '("-d")
  ["Flags"
   ("-d" "Detach" "-d")
   ("-n" "No recreate" "--no-recreate")
   ("-r" "Force recreate" "--force-recreate")]
  ["Run"
   ("u" "Up" freezeman-podman-up)])

(transient-define-prefix freezeman-podman-build-menu ()
  "Run \"podman-compose build\"."
  ["Flags"
   ("-p" "Pull" "--pull")
   ("-n" "No cache" "--no-cache")]
  ["Run"
   ("b" "Build" freezeman-podman-build)])

(transient-define-prefix freezeman-podman-logs-menu ()
  "Run \"podman-compose logs\"."
  ["Flags"
   ("-f" "Follow" "-f")
   ("-n" "Container name on each line" "-n")]
  ["Run"
   ("l" "Logs" freezeman-podman-logs)])

(transient-define-prefix freezeman-podman-exec-menu ()
  "Run \"podman-compose exec\"."
  ["Flags"
   ("-T" "No pty" "-T")]
  ["Run"
   ("e" "Exec" freezeman-podman-exec)])

(transient-define-prefix freezeman-podman-run-menu ()
  "Run \"podman-compose run\"."
  :value '("--rm" "--no-deps")
  ["Flags"
   ("-r" "Remove the container" "--rm")
   ("-n" "No dependencies" "--no-deps")]
  ["Run"
   ("r" "Run" freezeman-podman-run)])

(transient-define-prefix freezeman-podman-color-logs-menu ()
  "Follow the colored logs of the containers with \"podman logs\"."
  ["Containers"
   ("c" "Containers" "--containers="
    :reader freezeman-podman--read-containers)]
  ["Run"
   ("l" "Show logs" freezeman-podman-color-logs)])

(transient-define-prefix freezeman-podman-restore-menu ()
  "Restore a production database in the dev stack."
  :value '("--migrate" "--reset-role")
  ["Backup"
   ("f" "Backup file" "--file="
    :reader freezeman-podman--read-backup-file)]
  ["After the restore"
   ("-m" "Run the Django migrations" "--migrate")
   ("-r" "Reset the role of the application" "--reset-role")]
  ["Run"
   ("r" "Restore" freezeman-podman-restore)])

;;;###autoload (autoload 'freezeman-podman "freezeman-podman" nil t)
(transient-define-prefix freezeman-podman ()
  "Menu of the podman and podman-compose commands of Freezeman."
  ["Stack"
   ("s" freezeman-podman-toggle-stack)]
  [["Compose"
    ("u" "Up..." freezeman-podman-up-menu)
    ("d" "Down" freezeman-podman-down)
    ("S" "Stop" freezeman-podman-stop)
    ("b" "Build..." freezeman-podman-build-menu)
    ("p" "Ps" freezeman-podman-ps)
    ("l" "Logs..." freezeman-podman-logs-menu)
    ("e" "Exec..." freezeman-podman-exec-menu)
    ("r" "Run..." freezeman-podman-run-menu)]
   ["Podman"
    ("P" "All containers" freezeman-podman-containers)
    ("i" "Images" freezeman-podman-images)
    ("v" "Volumes" freezeman-podman-volumes)
    ("V" "Remove the database volume" freezeman-podman-remove-db-volume)
    ("I" "Log config of a container" freezeman-podman-inspect-log-config)
    ("c" "Cgroup manager" freezeman-podman-cgroup-manager)
    ("L" "Colored logs..." freezeman-podman-color-logs-menu)]
   ["Other"
    ("R" "Restore a database..." freezeman-podman-restore-menu)
    ("E" "Events buffer" freezeman-podman-events-buffer)]])

(provide 'freezeman-podman)

;;; freezeman-podman.el ends here
