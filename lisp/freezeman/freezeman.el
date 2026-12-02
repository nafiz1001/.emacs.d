;;; freezeman.el --- Commands for Freezeman development -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; Commands to run the parts of a Freezeman checkout
;; (https://github.com/c3g/freezeman) from Emacs.  `freezeman' opens a
;; transient menu of the commands below, but the hook functions:
;;
;; - `freezeman-manage-runserver': Django development server
;;   ("python manage.py runserver").
;; - `freezeman-npm-start': "npm start" in the frontend.
;; - `freezeman-manage-shell': Django shell in an inferior Python buffer.
;; - `freezeman-eglot-setup': run the language servers through Eglot.
;; - `freezeman-install-tools': install the language servers and
;;   eslint_d.
;; - `freezeman-flymake-eslint-setup': show ESLint diagnostics
;;   beside the Eglot diagnostics.  ESLint only reports.  It does not
;;   fix the code.
;; - `freezeman-podman': a transient menu for the podman and
;;   podman-compose commands of the container stack (see below).  p in
;;   `freezeman' opens it.
;;
;; All of them, but the menus, run in the `dev' container of
;; oci/compose.dev.yaml (see oci/DEVELOPMENT.md of the checkout).  They
;; use "podman-compose exec" with oci/compose.base.yaml,
;; oci/compose.dev.yaml and the files of `freezeman-compose-extra-files'
;; (default compose.emacs.yaml next to this file).  If `dev' does not
;; run, they start it first with "podman-compose up -d --no-recreate
;; dev".  If it runs, they reuse it.
;;
;; Eglot sends host file names to the servers.  So the container must
;; mount the checkout at its host path: set CONTAINER_FMS_ROOT in
;; oci/.env to the absolute path of the checkout, then rebuild the
;; images.  The servers (basedpyright-langserver and
;; typescript-language-server) and eslint_d must be on the PATH of
;; `dev'.
;; compose.emacs.yaml adds them through a volume.  Install them with
;; `freezeman-install-tools'.  If one is missing, `freezeman-eglot-contact'
;; signals an error.
;;
;; The commands find the checkout as follows:
;; 1. If `freezeman-project-root' is set, they use it.
;; 2. Else, they use the root of the current project if it is a
;;    Freezeman checkout.
;;
;; The podman menu
;; ---------------
;;
;; The commands and flags of `freezeman-podman' are the ones that
;; oci/README.md, oci/DEVELOPMENT.md and DEPLOYMENT.md of the checkout
;; use.  p in `freezeman', or M-x `freezeman-podman', opens it:
;;
;; - s: switch the stack between dev (default) and prod.  The dev stack
;;   uses oci/compose.base.yaml, oci/compose.dev.yaml and the files of
;;   `freezeman-compose-extra-files'.  The prod stack uses
;;   oci/compose.base.yaml and oci/compose.prod.yaml.  The stack
;;   changes only the menu.  The other commands always use `dev'.
;; - u, b, l, e, r: menus of "up", "build", "logs", "exec" and "run"
;;   with their switches.  d, S and p run "down", "stop" and "ps".
;; - P, i, v, V, I, c: "podman ps -a", "images", "volume ls", remove the
;;   database volume, show the log configuration of a container, show
;;   the cgroup manager.
;; - L: menu of the colored logs of the containers (podman logs).
;; - R: restore a production database in the dev stack.  It follows
;;   "Restore a production database" of oci/DEVELOPMENT.md.
;; - t: a shell in `dev' through TRAMP, at the root of the checkout.
;;   Like the other commands, it always uses `dev'.
;; - E: `freezeman-podman-events-buffer'.
;;
;; Each menu command runs in a buffer "*freezeman-podman: SUBCOMMAND*"
;; in `comint-mode', with a pty, so an interactive "exec dev bash"
;; works.  The commands are lists of words.  No shell reads them.
;;
;; Like Eglot, the package keeps one events buffer for each Freezeman
;; checkout: "*freezeman-podman events: NAME*", where NAME is the
;; directory name of the checkout.  Two checkouts with the same
;; directory name share one buffer.  It logs the start and the end of
;; each podman command of the menu and of the commands above (the
;; lookups of `dev', the install of the tools and the contact of Eglot),
;; each restore step and retry, and each dry run.  Each Flymake check
;; runs ESLint, so the buffer logs ESLint only if it fails: its standard
;; error and an exit status other than 0 and 1.  The command lines are
;; quoted for a shell, so you can copy them into a terminal.  The buffer
;; has no size limit.
;;
;; The standard output of a command stays in the command buffer.  The
;; standard error goes to both buffers, as "[stderr]" entries in the
;; events buffer.  This catches the errors of podman and podman-compose
;; (for example an unknown service), and, for commands with no pty,
;; the errors of the container command.  With a pty, the container
;; command writes standard output and standard error to the same
;; terminal.  So its errors stay in the command buffer only.
;;
;; If `freezeman-podman-dry-run' is non-nil, the commands of the menu
;; start nothing.  They log the command and return its list of words.
;;
;; Example with use-package:
;;
;;   (use-package freezeman
;;     :load-path "path/to/freezeman"
;;     :commands (freezeman)
;;     :hook (((python-base-mode js-base-mode typescript-ts-base-mode)
;;             . freezeman-eglot-setup)
;;            (eglot-managed-mode . freezeman-flymake-eslint-setup))
;;     :custom
;;     (freezeman-project-root "~/projects/freezeman/"))

;;; Code:

(require 'project)
(require 'subr-x)
(require 'seq)
(require 'cl-lib)
(require 'comint)
(require 'shell)
(require 'flymake)
(require 'transient)

(defvar eglot-server-programs)
(declare-function eglot-managed-p "eglot")
(defvar python-shell-prompt-detect-enabled)

(defgroup freezeman nil
  "Commands for Freezeman development."
  :group 'tools)

(defcustom freezeman-project-root nil
  "Root directory of the Freezeman checkout.
If nil, the commands use the root of the current project if it is a
Freezeman checkout."
  :type '(choice (const :tag "Current project" nil) directory))

(defconst freezeman--directory
  (let ((file (or load-file-name buffer-file-name)))
    (file-name-directory file))
  "Directory of this file.")

;; compose.emacs.yaml is in this package and not in the checkout,
;; because only Emacs uses the language servers that it adds.
(defcustom freezeman-compose-extra-files
  (list (expand-file-name "compose.emacs.yaml" freezeman--directory))
  "Compose files after oci/compose.base.yaml and oci/compose.dev.yaml.
podman-compose reads them in this order.  A relative name is relative
to the root of the Freezeman checkout."
  :type '(repeat file))

;; typescript-language-server looks for TypeScript only in
;; node_modules of the project root, but node_modules is in frontend/.
;; The default uses the TypeScript of the frontend, the version that
;; builds it.  TypeScript 7 has no tsserver.
(defcustom freezeman-tsserver-path "frontend/node_modules/typescript/lib"
  "Directory of tsserver in the `dev' container, or nil.
Eglot passes it to typescript-language-server as tsserver.path.  A
relative name is relative to the root of the Freezeman checkout,
which has the same path in the container."
  :type '(choice (const :tag "Server default" nil) string))

;; python.el sends code through temporary files, which the container
;; must see.  logs/ is git-ignored.
(defcustom freezeman-manage-shell-temp-directory "logs/emacs-tmp/"
  "Directory of the temporary files of `freezeman-manage-shell'.
It must be in the checkout, which has the same path in the
container.  A relative name is relative to the root of the Freezeman
checkout."
  :type 'directory)

(defun freezeman--find-root ()
  "Return the root directory of the Freezeman checkout, or nil.
Use `freezeman-project-root' if it is set.  Else use the root of the
current project if it is a Freezeman checkout."
  (if freezeman-project-root
      (let ((root (expand-file-name freezeman-project-root)))
        (file-name-as-directory root))
    (let* ((project (project-current))
           (root (and project (project-root project)))
           (settings (and root
                          (file-name-concat root "backend" "fms" "settings.py"))))
      ;; Freezeman lists this app in INSTALLED_APPS.  Forks and
      ;; worktrees have other remote URLs and directory names, so
      ;; neither identifies a checkout.
      (when (and settings
                 (file-readable-p settings)
                 (with-temp-buffer
                   (insert-file-contents settings)
                   (search-forward "fms_core.apps.FmsCoreConfig" nil t)))
        (let ((expanded (expand-file-name root)))
          (file-name-as-directory expanded))))))

(defun freezeman--root ()
  "Return the root directory of the Freezeman checkout.
Signal a `user-error' if there is none."
  (or (freezeman--find-root)
      (user-error "Not in a Freezeman project.  Set `freezeman-project-root'")))

(defun freezeman--compose-args (root)
  "Return the \"-f FILE\" arguments of podman-compose for ROOT.
The files are oci/compose.base.yaml, oci/compose.dev.yaml and the files of
`freezeman-compose-extra-files'."
  (let* ((oci (file-name-concat root "oci"))
         (base (list (file-name-concat oci "compose.base.yaml")
                     (file-name-concat oci "compose.dev.yaml")))
         (extra (mapcar (lambda (file) (expand-file-name file root))
                        freezeman-compose-extra-files))
         (files (append base extra)))
    (mapcan (lambda (file) (list "-f" file)) files)))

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

;; lisp/freezeman/freezeman-tests.el tests the stack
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
        (freezeman-podman-events-mode)))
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

;; lisp/freezeman/freezeman-tests.el tests the entries.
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

;; lisp/freezeman/freezeman-tests.el tests this function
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

;; lisp/freezeman/freezeman-tests.el tests this filter.
(defun freezeman-podman--stderr-filter (process string)
  "Log STRING, standard error of a command, and show it.
PROCESS is the pipe process that receives the standard error.  If it
has a stderr buffer, add STRING to that buffer.  Else add STRING to the
buffer of the command."
  (let ((root (process-get process 'freezeman-podman-root))
        (short (process-get process 'freezeman-podman-short))
        (target (process-get process 'freezeman-podman-target))
        (stderr-buffer (process-get process 'freezeman-podman-stderr-buffer)))
    (freezeman-podman--log root "stderr" short string)
    (cond
     ((buffer-live-p stderr-buffer)
      (with-current-buffer stderr-buffer
        (goto-char (point-max))
        (insert string)))
     (target
      (freezeman-podman--show target string)))))

(cl-defun freezeman-podman--spawn
    (root words buffer &key (type 'pty) sentinel coding stderr-buffer
          (filter #'comint-output-filter) quiet)
  "Start WORDS in BUFFER and return the process.
ROOT is the checkout.  TYPE is the connection type, `pty' or `pipe'.
SENTINEL is the sentinel of the process.  CODING is the coding system
of the process.  FILTER is the process filter.  The default shows the
output in a buffer in `comint-mode'.  The standard error goes to a pipe
process, which `freezeman-podman--stderr-filter' reads.  This is what
`make-comint-in-buffer' cannot do.  If STDERR-BUFFER is non-nil, the
standard error is added to that buffer and not to BUFFER.  If QUIET is
non-nil, `freezeman-podman--finish' does not add a status line to
BUFFER."
  (let* ((short (freezeman-podman--short-command words))
         (stderr (make-pipe-process
                  :name "freezeman-podman-stderr"
                  :noquery t
                  :filter #'freezeman-podman--stderr-filter))
         (process (condition-case err
                      (make-process
                       :name "freezeman-podman"
                       :buffer buffer
                       :command words
                       :connection-type type
                       :coding coding
                       :noquery t
                       :stderr stderr
                       :filter filter
                       :sentinel sentinel)
                    ;; No process uses the pipe.  Delete it, so that it
                    ;; does not stay open.
                    (error
                     (delete-process stderr)
                     (signal (car err) (cdr err))))))
    (process-put stderr 'freezeman-podman-root root)
    (process-put stderr 'freezeman-podman-short short)
    (process-put stderr 'freezeman-podman-target process)
    (process-put stderr 'freezeman-podman-stderr-buffer stderr-buffer)
    (process-put process 'freezeman-podman-root root)
    (process-put process 'freezeman-podman-short short)
    (process-put process 'freezeman-podman-stderr stderr)
    (process-put process 'freezeman-podman-quiet quiet)
    ;; As `comint-exec' does: the output goes after the text that the
    ;; buffer already has.
    (with-current-buffer buffer
      (let ((mark (process-mark process)))
        (set-marker mark (point-max))))
    process))

;; lisp/freezeman/freezeman-tests.el tests the log of a quiet process.
(defun freezeman-podman--finish (process)
  "Log the end of PROCESS and show it in its buffer.
If PROCESS is quiet, do not show it, and log it only if its exit
status is not 0 or 1.  Return the exit status, or nil if a signal
ended PROCESS.  Call this first in a sentinel.  Then the standard
error is complete."
  (let* ((root (process-get process 'freezeman-podman-root))
         (short (process-get process 'freezeman-podman-short))
         (stderr (process-get process 'freezeman-podman-stderr))
         (quiet (process-get process 'freezeman-podman-quiet))
         (code (process-exit-status process))
         (signaled (eq (process-status process) 'signal))
         (word (if signaled "signal" "exit"))
         (kind (format "%s %d" word code))
         (line (format "\nProcess finished: %s [%s]\n" short kind))
         ;; ESLint, the only quiet process, exits with 1 if it finds
         ;; errors in the code.  A new Flymake check kills the earlier
         ;; process with a signal.  Each check runs ESLint, so these
         ;; normal ends would fill the events buffer.
         (failed (and (not signaled) (not (memq code '(0 1))))))
    ;; The pipe of the standard error is read apart from the process.
    ;; PROCESS has ended, so its standard error is already in the pipe.
    ;; A timeout of 0 reads it with no wait.
    (when (process-live-p stderr)
      (accept-process-output stderr 0)
      (delete-process stderr))
    (when (or (not quiet) failed)
      (freezeman-podman--log root kind short))
    (unless quiet
      (freezeman-podman--show process line))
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

(defun freezeman-podman--log-start (root words buffer stack)
  "Log the start of WORDS in ROOT, with its output in BUFFER.
STACK is the stack of the command."
  (let* ((command (freezeman-podman--command-line words))
         (name (buffer-name buffer))
         (headline (format "(%s) %s" stack root))
         (body (format "%s\nOutput in %s\n" command name)))
    (freezeman-podman--log root "start" headline body)))

(defun freezeman-podman--start (root words)
  "Start WORDS in ROOT in a comint buffer.  Return the process."
  (let* ((subcommand (freezeman-podman--subcommand words))
         (name (format "*freezeman-podman: %s*" subcommand))
         (buffer (freezeman-podman--prepare-buffer name root))
         (default-directory root))
    (freezeman-podman--log-start root words buffer freezeman-podman-stack)
    (let ((process (freezeman-podman--spawn
                    root words buffer :sentinel #'freezeman-podman--sentinel)))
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

;;;; Commands in the dev container

;; lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman--ensure-dev (root)
  "Start the `dev' container of ROOT if it does not run."
  (let* ((compose-args (freezeman--compose-args root))
         ;; podman-compose ps has no --filter option.  It lists the
         ;; containers of the project, also the stopped ones.  The
         ;; labels are one comma-separated string.
         (ps-tail (list "ps" "--format" "{{.State}},{{.Labels}},"))
         (ps-words (append '("podman-compose") compose-args ps-tail))
         (ps-result (freezeman-podman--call root ps-words))
         (ps-output (cdr ps-result)))
    (unless (string-match-p
             "^running,\\(?:.*,\\)?com\\.docker\\.compose\\.service=dev,"
             ps-output)
      (message "Starting the Freezeman dev container...")
      (let* (;; Without --no-recreate, up recreates the containers whose
             ;; configuration changed.
             (up-tail (list "up" "-d" "--no-recreate" "dev"))
             (up-words (append '("podman-compose") compose-args up-tail))
             (up-result (freezeman-podman--call root up-words))
             (status (car up-result)))
        (unless (eql status 0)
          (let ((events (freezeman-podman--events-buffer root)))
            (display-buffer events))
          (user-error "podman-compose up failed.  See the events buffer"))))))

(defun freezeman--dev-words (root &rest args)
  "Return the words of a command that runs ARGS in `dev' of ROOT."
  (let ((compose-args (freezeman--compose-args root)))
    (append (list "podman-compose") compose-args (list "exec" "dev") args)))

(defun freezeman--dev-shell-command (root &rest args)
  "Return a shell command that runs ARGS in the `dev' container of ROOT."
  (let* ((words (apply #'freezeman--dev-words root args))
         (quoted (mapcar #'shell-quote-argument words)))
    (string-join quoted " ")))

(defun freezeman--kill-buffer (name)
  "Kill the buffer NAME if it exists, with no question."
  (let ((buffer (get-buffer name)))
    (when buffer
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

;; lisp/freezeman/freezeman-tests.el tests these functions.
(defun freezeman--dev-container (root)
  "Return the name of the running `dev' container of ROOT."
  (let* ((project (concat "label=io.podman.compose.project="
                          freezeman-podman--project))
         (service "label=com.docker.compose.service=dev")
         (words (list "podman" "ps" "--format" "{{.Names}}"
                      "--filter" project "--filter" service))
         (result (freezeman-podman--call root words))
         (status (car result))
         (output (cdr result))
         (names (split-string output "\n" t)))
    (unless (and (eql status 0) names)
      (user-error "No running Freezeman dev container.  See the events buffer"))
    (car names)))

(defun freezeman-podman-dev-shell ()
  "Open a shell in `dev' through TRAMP, at the root of the checkout.
Start `dev' first if it does not run.  If the buffer has a live shell,
switch to it."
  (interactive)
  (let ((root (freezeman--root)))
    (freezeman--ensure-dev root)
    (let* ((container (freezeman--dev-container root))
           ;; The container mounts the checkout at its host path.
           (directory (concat "/podman:" container ":" root))
           (buffer (get-buffer-create "*freezeman dev shell*")))
      ;; `shell' starts the shell in the default-directory of BUFFER.
      (unless (comint-check-proc buffer)
        (with-current-buffer buffer
          (setq default-directory directory)))
      ;; With a program, `shell' does not ask for the remote shell.
      (shell buffer "/bin/bash"))))

;; lisp/freezeman/freezeman-tests.el tests these commands with stubs.
;; lisp/freezeman/freezeman-live-tests.el tests them, and the Eglot
;; functions below, in a real `dev' container.
;;
;; The commands quote each word with `shell-quote-argument', because
;; `async-shell-command' uses cmd.exe on native Windows.  The servers
;; listen on 0.0.0.0, because the published ports connect to the
;; container IP.  The working directory in `dev' is the root of the
;; checkout.

;;;###autoload
(defun freezeman-manage-runserver ()
  "Run the Django development server of the Freezeman backend.
Kill the buffer of an earlier server first."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (command (freezeman--dev-shell-command
                   root "python" "backend/manage.py" "runserver" "0.0.0.0:8000")))
    (freezeman--ensure-dev root)
    (freezeman--kill-buffer "python manage.py runserver")
    (async-shell-command command "python manage.py runserver")))

;;;###autoload
(defun freezeman-npm-start ()
  "Run \"npm start\" in the Freezeman frontend.
Kill the buffer of an earlier run first."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (command (freezeman--dev-shell-command
                   root "npm" "--prefix" "frontend" "start" "--" "--host" "0.0.0.0")))
    (freezeman--ensure-dev root)
    (freezeman--kill-buffer "npm start")
    (async-shell-command command "npm start")))

;;;###autoload
(defun freezeman-manage-shell ()
  "Run the Django shell of the Freezeman backend in an inferior Python.
To restart the shell, kill its buffer and run this command again.
`python-shell-restart' loses the container settings."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         ;; exec gives the container a TTY with echo on, so python.el
         ;; would read its own input back as output.
         (words (freezeman--dev-words
                 root "sh" "-c"
                 "stty -echo && exec python backend/manage.py shell"))
         ;; run-python splits its command with `split-string-and-unquote',
         ;; not with a shell, so quote with its inverse.
         (command (combine-and-quote-strings words))
         (temp-directory (expand-file-name
                          freezeman-manage-shell-temp-directory root)))
    (freezeman--ensure-dev root)
    (make-directory temp-directory t)
    (let* ((process
            ;; Prompt detection runs the first word of the command,
            ;; podman-compose, as a Python interpreter.  It fails and
            ;; warns.  The default prompt regexps match the Django shell.
            (let ((python-shell-prompt-detect-enabled nil))
              (run-python command nil t)))
           (buffer (process-buffer process)))
      ;; python.el makes its temporary files in the process buffer.
      ;; The process output, and so the setup code that python.el sends
      ;; at the first prompt, is read only after this command returns.
      (with-current-buffer buffer
        (setq-local temporary-file-directory
                    (file-name-as-directory temp-directory))))))

;; lisp/freezeman/freezeman-tests.el tests the tool functions.

;;;###autoload
(defun freezeman-install-tools ()
  "Install the language servers and eslint_d into `dev' with npm.
npm installs them into the volume of compose.emacs.yaml, so they stay
after the container is created again.  The output is in the buffer
*freezeman install tools*.  Emacs does not wait for npm."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (compose-args (freezeman--compose-args root))
         (script "# eslint_d 15 needs Node 22 or later.
major=$(node -p 'process.versions.node.split(\".\")[0]')
if [ \"$major\" -lt 22 ] 2>/dev/null; then
  eslint_d=eslint_d@14
else
  eslint_d=eslint_d
fi
exec npm i -g --prefix /opt/lsp basedpyright typescript-language-server \\
  \"$eslint_d\"")
         ;; A list of words, not a shell command, so that no shell of
         ;; the host reads the script.  sh runs in the Linux container.
         (command (append (list "podman-compose") compose-args
                          (list "exec" "-T" "dev" "sh" "-c" script))))
    (freezeman--ensure-dev root)
    (let ((buffer (freezeman-podman--prepare-buffer
                   "*freezeman install tools*" root)))
      (display-buffer buffer)
      (message "Installing the Freezeman language servers in dev...")
      (freezeman-podman--log-start root command buffer 'dev)
      (freezeman-podman--spawn
       root command buffer :type 'pipe
       :sentinel #'freezeman--install-tools-sentinel))))

(defun freezeman--install-tools-sentinel (process _event)
  "Report the end of the npm PROCESS of `freezeman-install-tools'."
  (let ((state (process-status process)))
    (when (memq state '(exit signal))
      (let* ((status (freezeman-podman--finish process))
             (buffer (process-buffer process))
             (name (buffer-name buffer)))
        (if (and (eq state 'exit) (eql status 0))
            (message "Freezeman language servers installed.  Start Eglot again")
          (message "Installing the Freezeman language servers failed.  See the buffer %s"
                   name))))))

(defun freezeman--check-tools (root)
  "Signal a `user-error' if a tool is missing in `dev' of ROOT.
The tools are the language servers and eslint_d."
  (let* ((compose-args (freezeman--compose-args root))
         (script (concat "command -v basedpyright-langserver"
                         " && command -v typescript-language-server"
                         " && command -v eslint_d"))
         (check-tail (list "exec" "-T" "dev" "sh" "-c" script))
         (check-words (append '("podman-compose") compose-args check-tail))
         (result (freezeman-podman--call root check-words))
         (status (car result)))
    (unless (eql status 0)
      (user-error "Language servers are missing in the Freezeman dev container.  Run M-x freezeman-install-tools"))))

;; lisp/freezeman/freezeman-tests.el tests the Eglot functions.
;;;###autoload
(defun freezeman-eglot-contact (&optional _interactive)
  "Return the Eglot contact of the language server in `dev'.
Start `dev' first if it does not run."
  (let* ((root (freezeman--root))
         (python (derived-mode-p 'python-base-mode))
         (server (if python
                     "basedpyright-langserver"
                   "typescript-language-server"))
         (compose-args (freezeman--compose-args root))
         ;; -T: no pseudo-TTY.  A TTY would change the bytes of the LSP
         ;; stream.
         (command (append (list "podman-compose") compose-args
                          (list "exec" "-T" "dev" server "--stdio"))))
    (freezeman--ensure-dev root)
    (freezeman--check-tools root)
    ;; Eglot starts the server itself.  Log the command that it gets.
    (let ((headline (format "(dev) %s" root))
          (command-line (freezeman-podman--command-line command)))
      (freezeman-podman--log root "eglot" headline command-line))
    (if (or python (not freezeman-tsserver-path))
        command
      (let* ((path (expand-file-name freezeman-tsserver-path root))
             (options (list :tsserver (list :path path))))
        (append command (list :initializationOptions options))))))

;;;###autoload
(defun freezeman-eglot-setup ()
  "Make Eglot run the language server of this buffer in `dev'.
Do nothing if the file of the buffer is not in a Freezeman checkout.
Put this function on the hooks of the Python and JavaScript/TypeScript
modes."
  (let ((root (freezeman--find-root)))
    (when (and root
               buffer-file-name
               (file-in-directory-p buffer-file-name root))
      ;; A buffer-local value, so other projects keep the global
      ;; servers.  Eglot reads the variable in the buffer.
      (let ((entry (cons major-mode #'freezeman-eglot-contact))
            (global (bound-and-true-p eglot-server-programs)))
        (setq-local eglot-server-programs (cons entry global))))))

;; Eglot gives a buffer one language server, so ESLint runs as a second
;; Flymake backend.  lisp/freezeman/freezeman-tests.el tests these
;; functions.

(defvar-local freezeman--eslint-process nil
  "Last ESLint process that `freezeman-flymake-eslint' started.")

;;;###autoload
(defun freezeman-flymake-eslint-setup ()
  "Make Flymake run ESLint in `dev' on this buffer.
Do this only if Eglot manages the buffer, the mode is a JavaScript or
TypeScript mode, and the file is in a Freezeman checkout.  Return
non-nil if the buffer got the backend.  Put this function on
`eglot-managed-mode-hook'."
  (when (and buffer-file-name
             (fboundp 'eglot-managed-p)
             (eglot-managed-p)
             (derived-mode-p 'js-base-mode 'typescript-ts-base-mode))
    (let ((root (freezeman--find-root)))
      (when (and root (file-in-directory-p buffer-file-name root))
        ;; Eglot sets the global backends of the buffer before it runs
        ;; `eglot-managed-mode-hook', so this addition stays.
        (add-hook 'flymake-diagnostic-functions #'freezeman-flymake-eslint
                  nil t)
        t))))

(defun freezeman-flymake-eslint (report-fn &rest _args)
  "Flymake backend that runs eslint_d in `dev' on the buffer text.
Call REPORT-FN with the diagnostics."
  (when (process-live-p freezeman--eslint-process)
    (kill-process freezeman--eslint-process))
  (let* ((root (freezeman--root))
         (file (expand-file-name buffer-file-name))
         ;; ESLint 9 looks for the flat config and node_modules/eslint
         ;; in its working directory, not in the directory of the file.
         (package-dir (or (locate-dominating-file file "package.json")
                          root))
         (workdir (directory-file-name package-dir))
         (compose-args (freezeman--compose-args root))
         ;; -T: no pseudo-TTY.  A TTY would change the bytes of the JSON
         ;; output.
         (command (append (list "podman-compose") compose-args
                          (list "exec" "-T" "--workdir" workdir "dev"
                                "eslint_d" "--stdin" "--stdin-filename" file
                                "--format" "json")))
         (output (generate-new-buffer " *freezeman-eslint*"))
         (stderr (generate-new-buffer " *freezeman-eslint stderr*"))
         (source (current-buffer)))
    ;; The output buffer holds only the JSON, so the standard error goes
    ;; to its own buffer, and the sentinel adds no status line.
    (let ((process (freezeman-podman--spawn
                    root command output :type 'pipe :filter nil
                    :stderr-buffer stderr :quiet t
                    :sentinel #'freezeman--flymake-eslint-sentinel)))
      (process-put process 'freezeman-source source)
      (process-put process 'freezeman-report-fn report-fn)
      (process-put process 'freezeman-stderr stderr)
      (setq freezeman--eslint-process process)
      (save-restriction
        (widen)
        (process-send-region process (point-min) (point-max)))
      (process-send-eof process))))

(defun freezeman--flymake-eslint-sentinel (process _event)
  "Report the result of the ESLint PROCESS to Flymake when it ends.
Ignore the result if the buffer started a newer process."
  (let ((state (process-status process)))
    (when (memq state '(exit signal))
      ;; This reads the rest of the standard error, before the code
      ;; below reads the stderr buffer.
      (freezeman-podman--finish process)
      (let ((source (process-get process 'freezeman-source))
            (report-fn (process-get process 'freezeman-report-fn))
            (output (process-buffer process))
            (stderr (process-get process 'freezeman-stderr)))
        (unwind-protect
            (let ((current (and (buffer-live-p source)
                                (buffer-local-value 'freezeman--eslint-process
                                                    source)))
                  (status (process-exit-status process)))
              (cond
               ((not (eq process current)))
               ;; ESLint exits with 1 if it finds errors.
               ((and (eq state 'exit) (memq status '(0 1)))
                (let* ((results (with-current-buffer output
                                  (goto-char (point-min))
                                  (json-parse-buffer :object-type 'plist
                                                     :array-type 'list
                                                     :null-object nil
                                                     :false-object nil)))
                       (messages (mapcan (lambda (result)
                                           (let ((result-messages
                                                  (plist-get result :messages)))
                                             (copy-sequence result-messages)))
                                         results))
                       ;; A message with no line is about the whole file,
                       ;; for example "File ignored".
                       (located (seq-filter (lambda (message)
                                              (plist-get message :line))
                                            messages))
                       (diagnostics (with-current-buffer source
                                      (mapcar #'freezeman--eslint-diagnostic
                                              located))))
                  (funcall report-fn diagnostics)))
               (t
                (let* ((text (with-current-buffer stderr
                               (string-trim (buffer-string))))
                       (explanation (format "eslint_d in dev failed (%s): %s"
                                            status text)))
                  (funcall report-fn :panic :explanation explanation)))))
          (kill-buffer output)
          (kill-buffer stderr))))))

(defun freezeman--eslint-position (line column)
  "Return the position of the 1-based LINE and COLUMN of ESLint.
Stay on LINE if COLUMN is after its end."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((lines-down (1- line)))
        (forward-line lines-down))
      (let* ((offset (1- column))
             (position (+ (point) offset)))
        (min position (line-end-position))))))

(defun freezeman--eslint-diagnostic (message)
  "Return the Flymake diagnostic of the ESLint MESSAGE in this buffer."
  (let* ((line (plist-get message :line))
         (column (or (plist-get message :column) 1))
         (end-line (plist-get message :endLine))
         (end-column (plist-get message :endColumn))
         (start (freezeman--eslint-position line column))
         ;; ESLint's end column is the column after the last character.
         (end (and end-line end-column
                   (freezeman--eslint-position end-line end-column)))
         (region (if (and end (< start end))
                     (cons start end)
                   (flymake-diag-region (current-buffer) line column)))
         (severity (plist-get message :severity))
         (type (if (eql severity 2) :error :warning))
         (rule (plist-get message :ruleId))
         (text (plist-get message :message))
         (full-text (if rule (format "%s [%s]" text rule) text)))
    (flymake-make-diagnostic (current-buffer) (car region) (cdr region)
                             type full-text)))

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

;; lisp/freezeman/freezeman-tests.el tests the steps in a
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

(defconst freezeman-podman--chunk-size 65536
  "Number of bytes that `freezeman-podman--send-chunk' sends at a time.")

;; A backup can be large.  One send of the whole file keeps Emacs busy
;; until psql reads it.  A timer between the chunks lets Emacs read
;; input.  lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman-podman--send-chunk (process file offset)
  "Send the bytes of FILE from OFFSET to the standard input of PROCESS.
Send one chunk, then start a timer for the next one.  After the last
chunk, close the standard input."
  (when (process-live-p process)
    (let* ((attributes (file-attributes file))
           (size (file-attribute-size attributes))
           (full-end (+ offset freezeman-podman--chunk-size))
           (end (min size full-end)))
      (when (< offset end)
        (let ((chunk (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file nil offset end)
                       (buffer-string))))
          (process-send-string process chunk)))
      (if (< end size)
          (run-at-time 0 nil #'freezeman-podman--send-chunk process file end)
        (process-send-eof process)))))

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
                      root words buffer :type 'pipe
                      :sentinel #'freezeman-podman--step-sentinel
                      :coding coding))
            (state (list :root root :buffer buffer :steps steps :index index
                         :total total :tries tries)))
        (process-put process 'freezeman-podman-state state)
        (when stdin-file
          (freezeman-podman--send-chunk process stdin-file 0))))))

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

;;;###autoload (autoload 'freezeman-podman "freezeman" nil t)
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
    ("t" "Shell in dev (TRAMP)" freezeman-podman-dev-shell)
    ("E" "Events buffer" freezeman-podman-events-buffer)]])

;; lisp/freezeman/freezeman-tests.el tests this menu.
;; Events buffer is also here, because the buffer logs the commands of
;; both menus.
;;;###autoload (autoload 'freezeman "freezeman" nil t)
(transient-define-prefix freezeman ()
  "Menu of the Freezeman commands."
  [["Run in dev"
    ("r" "Django server (manage.py runserver)" freezeman-manage-runserver)
    ("n" "Frontend (npm start)" freezeman-npm-start)
    ("s" "Django shell (manage.py shell)" freezeman-manage-shell)]
   ["Tools"
    ("i" "Install the language servers" freezeman-install-tools)
    ("p" "Podman..." freezeman-podman)
    ("E" "Events buffer" freezeman-podman-events-buffer)]])

(provide 'freezeman)

;;; freezeman.el ends here
