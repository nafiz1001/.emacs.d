;;; podman-runner.el --- Run podman and podman-compose commands -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; The engine that runs podman and podman-compose commands for a project
;; directory.  It has two kinds of object and plain functions on them:
;;
;; - A stack (`podman-runner-stack') holds the working directory, the
;;   compose files and the compose project name.  The caller makes it one
;;   time.
;; - A command (`podman-runner-command') holds the arguments of one
;;   command and the directory where it runs.  Its type gives the
;;   program: `podman-runner-podman-command' or
;;   `podman-runner-compose-command', which also holds the compose files.
;;   A command becomes a list of words only when it runs.  No shell reads
;;   the words.
;;
;; Example:
;;
;;   (let* ((stack (podman-runner-stack :workdir "~/projects/app/"
;;                                      :files '("compose.yaml")
;;                                      :project "app"))
;;          (command (podman-runner-exec stack :service "web"
;;                                       :command '("bash"))))
;;     (podman-runner-ensure-service stack "web")
;;     (podman-runner-run-comint command :buffer "*app: bash*"
;;                               :detail "(dev)"))
;;
;; - Builders take a stack and return a command, and run nothing:
;;   `podman-runner-compose', `podman-runner-podman' and
;;   `podman-runner-exec'.
;; - Lookups and actions of a stack: `podman-runner-ensure-service',
;;   `podman-runner-service-container', `podman-runner-project-containers',
;;   `podman-runner-events-buffer' and `podman-runner-log'.
;; - Runners take a command: `podman-runner-run-sync' (a lookup that
;;   waits), `podman-runner-run-comint' (a `comint-mode' buffer, with a pty
;;   by default), `podman-runner-run-process' (a command with its own
;;   sentinel; call `podman-runner-finish' first in the sentinel) and
;;   `podman-runner-dry-run' (logs a command and starts nothing).
;; - A chain of commands, one after the other: `podman-runner-run-steps'.
;;   Each step is a plist with :command, and maybe :stdin-file, :retry and
;;   :retry-delay.  :stdin-file is a file that goes to the standard input
;;   of the step.  :retry is the maximum number of tries of the step, and
;;   :retry-delay is the number of seconds between two tries.
;; - Text of a command: `podman-runner-shell-command' and
;;   `podman-runner-subcommand'.
;; - A shell in a container through TRAMP: `podman-runner-tramp-shell'.
;;
;; Like Eglot, the package keeps one events buffer for each working
;; directory: "*podman-runner events: NAME*", where NAME is the directory
;; name of the working directory.  Two directories with the same name
;; share one buffer.  It logs the start and the end of each command, each
;; step and retry, and each dry run.  Callers can add their own entries
;; with `podman-runner-log'.  A quiet process (see
;; `podman-runner-run-process') is logged only if it fails: its standard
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

;;; Code:

(require 'subr-x)
(require 'seq)
(require 'cl-lib)
(require 'comint)
(require 'shell)

;;;; Types

(cl-defstruct (podman-runner-stack
               (:constructor podman-runner--make-stack)
               (:copier nil))
  "A compose stack: WORKDIR (host directory), FILES (absolute compose
files, in order) and PROJECT (compose project name)."
  workdir files project)

(cl-defstruct (podman-runner-command
               ;; Only the subtypes below are made.  The subtype gives
               ;; the program.
               (:constructor nil)
               (:copier nil))
  "A command of podman-runner.
ARGS are the subcommand and its arguments.  WORKDIR is the host
directory where it runs.  The events buffer of WORKDIR logs it.  The
functions in \"Command text\" below turn a command into words or a
string, only where Emacs or a person needs them."
  args workdir)

(cl-defstruct (podman-runner-podman-command
               (:include podman-runner-command)
               (:constructor podman-runner--make-podman-command)
               (:copier nil))
  "A podman command.")

(cl-defstruct (podman-runner-compose-command
               (:include podman-runner-command)
               (:constructor podman-runner--make-compose-command)
               (:copier nil))
  "A podman-compose command.  FILES are the compose files, in order."
  files)

;; lisp/podman-runner/podman-runner-tests.el tests the constructor, the
;; builders below and the type checks of the public functions.
(cl-defun podman-runner-stack (&key workdir files project)
  "Return a stack for the directory WORKDIR.
FILES are the compose files, in the order that podman-compose reads
them.  A relative file is relative to WORKDIR.  PROJECT is the name of
the compose project."
  (cl-check-type workdir string)
  (cl-check-type files list)
  (let* ((expanded (expand-file-name workdir))
         (directory (file-name-as-directory expanded))
         (absolute (mapcar (lambda (file) (expand-file-name file directory))
                           files)))
    (podman-runner--make-stack :workdir directory :files absolute
                               :project project)))

;;;; Command text

;; The examples below use this command, built from a stack with the
;; compose file /app/a.yaml:
;;
;;   (podman-runner-exec stack :service "db" :command '("sh" "-c" "ls -l"))

;; lisp/podman-runner/podman-runner-tests.el tests the functions of this
;; section.  Its process tests stub `podman-runner--program'.
(defun podman-runner--program (cmd)
  "Return the program of CMD: \"podman\" or \"podman-compose\"."
  (cl-etypecase cmd
    (podman-runner-compose-command "podman-compose")
    (podman-runner-podman-command "podman")))

(defun podman-runner-command-words (cmd)
  "Return the list of words of CMD: the program, \"-f FILE\" pairs, args.
Only a compose command has \"-f FILE\" pairs.  `make-process',
`call-process' and Eglot take this list.  Example:

  (\"podman-compose\" \"-f\" \"/app/a.yaml\" \"exec\" \"db\" \"sh\" \"-c\" \"ls -l\")"
  (cl-check-type cmd podman-runner-command)
  (let* ((program (podman-runner--program cmd))
         (files (cl-etypecase cmd
                  (podman-runner-compose-command
                   (podman-runner-compose-command-files cmd))
                  (podman-runner-podman-command nil)))
         (file-args (mapcan (lambda (file) (list "-f" file)) files))
         (args (podman-runner-command-args cmd)))
    (append (list program) file-args args)))

(defun podman-runner-shell-command (cmd)
  "Return the full command line of CMD, quoted for a shell.
You can paste it into a terminal.  Example:

  \"podman-compose -f /app/a.yaml exec db sh -c ls\\\\ -l\""
  (let ((words (podman-runner-command-words cmd)))
    (mapconcat #'shell-quote-argument words " ")))

(defun podman-runner--headline (cmd)
  "Return the command line of CMD without the compose files, quoted.
The log entries and the step headers name a command with it, because
the compose files are the same in each command.  Example:

  \"podman-compose exec db sh -c ls\\\\ -l\""
  (let* ((program (podman-runner--program cmd))
         (args (podman-runner-command-args cmd))
         (words (cons program args)))
    (mapconcat #'shell-quote-argument words " ")))

(defun podman-runner-subcommand (cmd)
  "Return the subcommand name of CMD, for example \"up\" or \"volume rm\".
It is the first two arguments before an option.  Example: \"exec db\"."
  (cl-check-type cmd podman-runner-command)
  (let* ((args (podman-runner-command-args cmd))
         (names (seq-take-while (lambda (word) (not (string-prefix-p "-" word)))
                                args))
         (first-names (seq-take names 2)))
    (string-join first-names " ")))

(defun podman-runner--require-program (cmd)
  "Signal a `user-error' if the program of CMD is not installed."
  (let ((program (podman-runner--program cmd)))
    (unless (executable-find program)
      (user-error "%s is not installed" program))))

;;;; Builders

(defun podman-runner-compose (stack &rest args)
  "Return the command \"podman-compose -f FILE... ARGS\" of STACK."
  (cl-check-type stack podman-runner-stack)
  (let ((files (podman-runner-stack-files stack))
        (workdir (podman-runner-stack-workdir stack)))
    (podman-runner--make-compose-command :files files :args args
                                         :workdir workdir)))

(defun podman-runner-podman (stack &rest args)
  "Return the command \"podman ARGS\" in the working directory of STACK."
  (cl-check-type stack podman-runner-stack)
  (let ((workdir (podman-runner-stack-workdir stack)))
    (podman-runner--make-podman-command :args args :workdir workdir)))

(cl-defun podman-runner-exec (stack &key service command (tty t)
                                    container-workdir)
  "Return the command \"podman-compose exec\" of STACK.
SERVICE is the service name.  COMMAND is the list of words that run in
the container.  If TTY is nil, add -T, so the command has no pty.  If
CONTAINER-WORKDIR is non-nil, it is the directory in the container."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (let* ((tty-args (unless tty (list "-T")))
         (workdir-args (when container-workdir
                         (list "--workdir" container-workdir)))
         (args (append (list "exec") tty-args workdir-args
                       (list service) command)))
    (apply #'podman-runner-compose stack args)))

;;;; Events buffer

(define-derived-mode podman-runner-events-mode special-mode
  "Podman-Runner-Events"
  "Mode of the events buffer of podman-runner."
  ;; `podman-runner-ensure-service' streams output with `call-process'.
  ;; A window with its point at the end then follows that output.
  (setq-local window-point-insertion-type t))

(defun podman-runner--events-buffer (workdir)
  "Return the events buffer of the directory WORKDIR.  Make it if necessary."
  (let* ((directory (directory-file-name workdir))
         (name (file-name-nondirectory directory))
         (buffer-name (format "*podman-runner events: %s*" name))
         (buffer (get-buffer-create buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'podman-runner-events-mode)
        (podman-runner-events-mode)))
    buffer))

(defun podman-runner-events-buffer (stack)
  "Return the events buffer of STACK.  Make it if necessary."
  (cl-check-type stack podman-runner-stack)
  (let ((workdir (podman-runner-stack-workdir stack)))
    (podman-runner--events-buffer workdir)))

(defun podman-runner--timestamp ()
  "Return the current time for an entry of the events buffer."
  (format-time-string "%H:%M:%S.%3N"))

(defun podman-runner--window-at-end-p (window)
  "Return non-nil if the point of WINDOW is at the end of its buffer.
The current buffer must be the buffer of WINDOW."
  (let ((end (point-max))
        (position (window-point window)))
    (= position end)))

;; lisp/podman-runner/podman-runner-tests.el tests the entries.
(defun podman-runner--log (workdir kind headline &optional body)
  "Add an entry to the events buffer of WORKDIR.
The entry has the line \"[KIND] TIME HEADLINE\" and then BODY.  Like
Eglot, only the windows with the point at the end follow the buffer."
  (let* ((buffer (podman-runner--events-buffer workdir))
         (time (podman-runner--timestamp))
         (head (format "[%s] %s %s\n" kind time headline))
         (tail (or body ""))
         (entry (concat head tail))
         (ends-with-newline (string-suffix-p "\n" entry)))
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (windows (get-buffer-window-list buffer nil t))
             (following (seq-filter #'podman-runner--window-at-end-p
                                    windows)))
        (save-excursion
          (goto-char (point-max))
          (insert entry)
          (unless ends-with-newline
            (insert "\n")))
        (dolist (window following)
          (set-window-point window (point-max)))))))

(cl-defun podman-runner-log (stack &key kind headline body)
  "Add an entry to the events buffer of STACK.
The entry has the line \"[KIND] TIME HEADLINE\" and then BODY."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type kind string)
  (cl-check-type headline string)
  (let ((workdir (podman-runner-stack-workdir stack)))
    (podman-runner--log workdir kind headline body)))

;;;; Synchronous lookups

;; lisp/podman-runner/podman-runner-tests.el tests this function
;; with a stub of `call-process'.
(defun podman-runner-run-sync (cmd)
  "Run CMD with `call-process'.  Return (STATUS . OUTPUT).
Log the call and its standard error in the events buffer."
  (cl-check-type cmd podman-runner-command)
  (podman-runner--require-program cmd)
  (let* ((words (podman-runner-command-words cmd))
         (workdir (podman-runner-command-workdir cmd))
         (program (car words))
         (args (cdr words)))
    (let* ((default-directory workdir)
           (stderr-file (make-temp-file "podman-runner-stderr"))
           (destination (list t stderr-file))
           (short (podman-runner--headline cmd))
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
        (podman-runner--log workdir "sync" headline output))
      (unless (string-empty-p stderr)
        (podman-runner--log workdir "stderr" short stderr))
      (cons status output))))

(cl-defun podman-runner-project-containers (stack &key all)
  "Return the names of the running containers of the project of STACK.
If ALL is non-nil, also return the stopped containers."
  (cl-check-type stack podman-runner-stack)
  (let ((project (podman-runner-stack-project stack)))
    (cl-check-type project string)
    (let* ((subcommand (if all '("ps" "-a") '("ps")))
           (label (concat "label=io.podman.compose.project=" project))
           (options (list "--format" "{{.Names}}" "--filter" label))
           (args (append subcommand options))
           (command (apply #'podman-runner-podman stack args))
           (result (podman-runner-run-sync command))
           (status (car result))
           (output (cdr result)))
      (unless (eql status 0)
        (user-error "podman ps failed.  See the events buffer"))
      (split-string output "\n" t))))

;; lisp/podman-runner/podman-runner-tests.el tests this function.
(defun podman-runner-services (stack)
  "Return the service names of the compose files of STACK."
  (cl-check-type stack podman-runner-stack)
  (let* ((command (podman-runner-compose stack "config" "--services"))
         (result (podman-runner-run-sync command))
         (status (car result))
         (output (cdr result)))
    (unless (eql status 0)
      (user-error "podman-compose config failed.  See the events buffer"))
    (split-string output "\n" t)))

;; lisp/podman-runner/podman-runner-tests.el tests the entries of this
;; function.  lisp/freezeman/freezeman-tests.el tests it for `dev'.
(defun podman-runner-service-container (stack service)
  "Return the name of the running container of SERVICE of STACK."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (let ((project (podman-runner-stack-project stack)))
    (cl-check-type project string)
    (let* ((project-label (concat "label=io.podman.compose.project=" project))
           (service-label (concat "label=com.docker.compose.service=" service))
           (command (podman-runner-podman
                     stack "ps" "--format" "{{.Names}}"
                     "--filter" project-label "--filter" service-label))
           (result (podman-runner-run-sync command))
           (status (car result))
           (output (cdr result))
           (names (split-string output "\n" t)))
      (unless (and (eql status 0) names)
        (user-error "No running %s container.  See the events buffer" service))
      (car names))))

(defun podman-runner-ensure-service (stack service)
  "Start STACK if the container of SERVICE does not run.
\"up\" starts all the services with no inactive profile, and builds
their missing images.  The output of \"up\" shows in the events buffer
while it runs.  Emacs waits for \"up\" to end."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (let* (;; podman-compose ps has no --filter option.  It lists the
         ;; containers of the project, also the stopped ones.  The
         ;; labels are one comma-separated string.
         (ps-command (podman-runner-compose
                      stack "ps" "--format" "{{.State}},{{.Labels}},"))
         (ps-result (podman-runner-run-sync ps-command))
         (ps-output (cdr ps-result))
         (service-regexp (regexp-quote service))
         (running-regexp (concat "^running,\\(?:.*,\\)?"
                                 "com\\.docker\\.compose\\.service="
                                 service-regexp ",")))
    (unless (string-match-p running-regexp ps-output)
      (message "Starting the %s container..." service)
      (let* (;; Without --no-recreate, up recreates the containers whose
             ;; configuration changed.  No service name: in podman-compose
             ;; 1.5.0, "up SERVICE" builds only the image of SERVICE, not
             ;; the images of its dependencies.  A bare "up" builds each
             ;; missing image of the services with no inactive profile.
             (up-command (podman-runner-compose
                          stack "up" "-d" "--no-recreate"))
             (up-words (podman-runner-command-words up-command))
             (workdir (podman-runner-stack-workdir stack))
             (program (car up-words))
             (args (cdr up-words))
             (short (podman-runner--headline up-command))
             (events (podman-runner--events-buffer workdir))
             (window (display-buffer events))
             status)
        (when window
          (let ((end (with-current-buffer events (point-max))))
            (set-window-point window end)))
        (podman-runner--log workdir "start" short)
        ;; lisp/podman-runner/podman-runner-tests.el tests the live output.
        ;; Not `podman-runner-run-sync': it shows the output only after the
        ;; end, and "up" can take minutes.  With DISPLAY, `call-process'
        ;; redisplays each time it inserts output.
        (with-current-buffer events
          (let ((inhibit-read-only t)
                (default-directory workdir))
            (save-excursion
              (goto-char (point-max))
              (setq status (apply #'call-process program nil events t args))
              (goto-char (point-max))
              (unless (bolp)
                (insert "\n")))))
        (let ((headline (format "%s (exit %s)" short status)))
          (podman-runner--log workdir "sync" headline))
        (unless (eql status 0)
          (user-error "podman-compose up failed.  See the events buffer"))))))

;;;; Runners

(cl-defun podman-runner-dry-run (cmd &key detail)
  "Log CMD as a dry run in the events buffer of its directory.
Return the words of CMD.  DETAIL is the text of the headline, for
example the name of the stack."
  (cl-check-type cmd podman-runner-command)
  (let ((workdir (podman-runner-command-workdir cmd))
        (line (podman-runner-shell-command cmd))
        (headline (string-trim (or detail ""))))
    (message "%s" line)
    (podman-runner--log workdir "dry run" headline line)
    (podman-runner-command-words cmd)))

(defun podman-runner--show (process string)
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

;; lisp/podman-runner/podman-runner-tests.el tests this filter.
(defun podman-runner--stderr-filter (process string)
  "Log STRING, standard error of a command, and show it.
PROCESS is the pipe process that receives the standard error.  If it
has a stderr buffer, add STRING to that buffer.  Else add STRING to the
buffer of the command."
  (let* ((command (process-get process 'podman-runner-command))
         (workdir (podman-runner-command-workdir command))
         (headline (podman-runner--headline command))
         (target (process-get process 'podman-runner-target))
         (stderr-buffer (process-get process 'podman-runner-stderr-buffer)))
    (podman-runner--log workdir "stderr" headline string)
    (cond
     ((buffer-live-p stderr-buffer)
      (with-current-buffer stderr-buffer
        (goto-char (point-max))
        (insert string)))
     (target
      (podman-runner--show target string)))))

(cl-defun podman-runner-run-process
    (cmd &key buffer (type 'pty) sentinel coding stderr-buffer
         (filter #'comint-output-filter) quiet)
  "Start CMD in BUFFER and return the process.
BUFFER is a buffer or a buffer name.  TYPE is the connection type,
`pty' or `pipe'.  SENTINEL is the sentinel of the process.  CODING is
the coding system of the process.  FILTER is the process filter.  The
default shows the output in a buffer in `comint-mode'.  The standard
error goes to a pipe process, which `podman-runner--stderr-filter'
reads.  This is what `make-comint-in-buffer' cannot do.  If
STDERR-BUFFER is non-nil, the standard error is added to that buffer and
not to BUFFER.  If QUIET is non-nil, `podman-runner-finish' does not add
a status line to BUFFER."
  (cl-check-type cmd podman-runner-command)
  (cl-check-type buffer (or buffer string))
  (podman-runner--require-program cmd)
  (let ((workdir (podman-runner-command-workdir cmd))
        (output (get-buffer-create buffer)))
    (let* ((stderr (make-pipe-process
                    :name "podman-runner-stderr"
                    :noquery t
                    :filter #'podman-runner--stderr-filter))
           ;; The process starts in the directory of the command.
           (default-directory workdir)
           (words (podman-runner-command-words cmd))
           (process (condition-case err
                        (make-process
                         :name "podman-runner"
                         :buffer output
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
      (process-put stderr 'podman-runner-command cmd)
      (process-put stderr 'podman-runner-target process)
      (process-put stderr 'podman-runner-stderr-buffer stderr-buffer)
      (process-put process 'podman-runner-command cmd)
      (process-put process 'podman-runner-stderr stderr)
      (process-put process 'podman-runner-quiet quiet)
      ;; As `comint-exec' does: the output goes after the text that the
      ;; buffer already has.
      (with-current-buffer output
        (let ((mark (process-mark process)))
          (set-marker mark (point-max))))
      process)))

;; lisp/podman-runner/podman-runner-tests.el tests the log of a quiet
;; process.
(defun podman-runner-finish (process)
  "Log the end of PROCESS and show it in its buffer.
If PROCESS is quiet, do not show it, and log it only if its exit
status is not 0 or 1.  Return the exit status, or nil if a signal
ended PROCESS.  Call this first in a sentinel.  Then the standard
error is complete."
  (let* ((command (process-get process 'podman-runner-command))
         (workdir (podman-runner-command-workdir command))
         (short (podman-runner--headline command))
         (stderr (process-get process 'podman-runner-stderr))
         (quiet (process-get process 'podman-runner-quiet))
         (code (process-exit-status process))
         (signaled (eq (process-status process) 'signal))
         (word (if signaled "signal" "exit"))
         (kind (format "%s %d" word code))
         (line (format "\nProcess finished: %s [%s]\n" short kind))
         ;; A quiet process is for a check that runs often, such as a
         ;; linter.  A linter exits with 1 if it finds errors in the
         ;; code, and a new check kills the earlier process with a
         ;; signal.  These normal ends would fill the events buffer.
         (failed (and (not signaled) (not (memq code '(0 1))))))
    ;; The pipe of the standard error is read apart from the process.
    ;; PROCESS has ended, so its standard error is already in the pipe.
    ;; A timeout of 0 reads it with no wait.
    (when (process-live-p stderr)
      (accept-process-output stderr 0)
      (delete-process stderr))
    (when (or (not quiet) failed)
      (podman-runner--log workdir kind short))
    (unless quiet
      (podman-runner--show process line))
    (and (not signaled) code)))

(defun podman-runner--sentinel (process _event)
  "Sentinel of the commands: log the end of PROCESS."
  (unless (process-live-p process)
    (podman-runner-finish process)))

(defun podman-runner--prepare-buffer (name workdir)
  "Return the buffer NAME, empty and in `comint-mode', for a command in WORKDIR.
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
      (setq default-directory workdir))
    buffer))

(defun podman-runner--log-start (cmd buffer detail)
  "Log the start of CMD with its output in BUFFER.
DETAIL is the text before the directory in the headline, for example
the name of the stack."
  (let* ((workdir (podman-runner-command-workdir cmd))
         (line (podman-runner-shell-command cmd))
         (name (buffer-name buffer))
         (untrimmed (format "%s %s" (or detail "") workdir))
         (headline (string-trim untrimmed))
         (body (format "%s\nOutput in %s\n" line name)))
    (podman-runner--log workdir "start" headline body)))

(cl-defun podman-runner-run-comint
    (cmd &key buffer detail (type 'pty) sentinel (display #'pop-to-buffer))
  "Start CMD in the comint buffer named BUFFER.  Return the process.
The buffer is empty before the start.  DETAIL is the text of the
headline of the log entry.  TYPE is the connection type.  SENTINEL is
the sentinel of the process.  The default logs the end.  DISPLAY is a
function that shows the buffer after the start, or nil."
  (cl-check-type cmd podman-runner-command)
  (cl-check-type buffer string)
  (let ((workdir (podman-runner-command-workdir cmd))
        (end-sentinel (or sentinel #'podman-runner--sentinel)))
    ;; Before the buffer is prepared: an error must not kill a process.
    (podman-runner--require-program cmd)
    (let ((output (podman-runner--prepare-buffer buffer workdir)))
      (podman-runner--log-start cmd output detail)
      (let ((process (podman-runner-run-process
                      cmd :buffer output :type type :sentinel end-sentinel)))
        (when display
          (funcall display output))
        process))))

;;;; Steps

(defconst podman-runner-chunk-size 65536
  "Number of bytes that `podman-runner--send-chunk' sends at a time.")

;; A backup can be large.  One send of the whole file keeps Emacs busy
;; until psql reads it.  A timer between the chunks lets Emacs read
;; input.  lisp/podman-runner/podman-runner-tests.el tests this function.
(defun podman-runner--send-chunk (process file offset)
  "Send the bytes of FILE from OFFSET to the standard input of PROCESS.
Send one chunk, then start a timer for the next one.  After the last
chunk, close the standard input."
  (when (process-live-p process)
    (let* ((attributes (file-attributes file))
           (size (file-attribute-size attributes))
           (full-end (+ offset podman-runner-chunk-size))
           (end (min size full-end)))
      (when (< offset end)
        (let ((chunk (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file nil offset end)
                       (buffer-string))))
          (process-send-string process chunk)))
      (if (< end size)
          (run-at-time 0 nil #'podman-runner--send-chunk process file end)
        (process-send-eof process)))))

(defun podman-runner--start-step (buffer label steps index total tries)
  "Start the first of STEPS in BUFFER.
LABEL names the chain in the end message.  INDEX and TOTAL give the
place of the step in the chain.  TRIES is the number of the try of a
step with :retry."
  (when (buffer-live-p buffer)
    (let* ((step (car steps))
           (command (plist-get step :command))
           (workdir (podman-runner-command-workdir command))
           (stdin-file (plist-get step :stdin-file))
           (retry (plist-get step :retry))
           (line (podman-runner-shell-command command))
           (command-line (concat line "\n"))
           (short (podman-runner--headline command))
           (kind (if (> tries 1)
                     (format "retry %d/%d" tries retry)
                   (format "step %d/%d" index total)))
           (header (format "\n=== %s: %s ===\n" kind short))
           (coding (and stdin-file '(utf-8-unix . no-conversion))))
      (podman-runner--log workdir kind short command-line)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert header)))
      (let ((process (podman-runner-run-process
                      command :buffer buffer :type 'pipe
                      :sentinel #'podman-runner--step-sentinel
                      :coding coding))
            (state (list :buffer buffer :steps steps :index index
                         :total total :tries tries :label label)))
        (process-put process 'podman-runner-state state)
        (when stdin-file
          (podman-runner--send-chunk process stdin-file 0))))))

(defun podman-runner--step-sentinel (process _event)
  "Sentinel of a step: start the next step, retry or stop."
  (unless (process-live-p process)
    (let* ((status (podman-runner-finish process))
           (state (process-get process 'podman-runner-state))
           (buffer (plist-get state :buffer))
           (steps (plist-get state :steps))
           (index (plist-get state :index))
           (total (plist-get state :total))
           (tries (plist-get state :tries))
           (label (plist-get state :label))
           (step (car steps))
           (command (plist-get step :command))
           (workdir (podman-runner-command-workdir command))
           (retry (plist-get step :retry))
           (retry-delay (or (plist-get step :retry-delay) 0))
           (later (cdr steps))
           (next-index (1+ index))
           (next-tries (1+ tries)))
      (cond
       ((eql status 0)
        (if later
            (podman-runner--start-step buffer label later next-index total 1)
          (message "%s finished" label)))
       ((and retry (< tries retry))
        (run-at-time retry-delay nil
                     #'podman-runner--start-step
                     buffer label steps index total next-tries))
       (t
        (let ((headline (format "step %d/%d" index total)))
          (podman-runner--log workdir "steps failed" headline))
        (when (buffer-live-p buffer)
          (display-buffer buffer))
        (message "%s stopped at step %d/%d" label index total))))))

(cl-defun podman-runner-run-steps (steps &key buffer label)
  "Run STEPS in order in the comint buffer named BUFFER.
Each step is a plist with :command (a `podman-runner-command') and
maybe :stdin-file, :retry and :retry-delay.  The buffer starts in the
directory of the first command.  Stop at the first step that fails.
LABEL names the chain in the end message, for example \"Restore\".
Return STEPS."
  (cl-check-type buffer string)
  (cl-check-type label string)
  (dolist (step steps)
    (let ((command (plist-get step :command)))
      (cl-check-type command podman-runner-command)
      (podman-runner--require-program command)))
  (let* ((first-command (plist-get (car steps) :command))
         (workdir (podman-runner-command-workdir first-command))
         (output (podman-runner--prepare-buffer buffer workdir))
         (total (length steps)))
    (podman-runner--start-step output label steps 1 total 1)
    (pop-to-buffer output)
    steps))

;;;; TRAMP shell

(cl-defun podman-runner-tramp-shell (container &key directory buffer)
  "Open a shell in CONTAINER through TRAMP, at DIRECTORY.
Use the buffer named BUFFER.  If the buffer has a live shell, switch to
it."
  (cl-check-type container string)
  (cl-check-type directory string)
  (cl-check-type buffer string)
  (let* ((remote (concat "/podman:" container ":" directory))
         (shell-buffer (get-buffer-create buffer)))
    ;; `shell' starts the shell in the default-directory of the buffer.
    (unless (comint-check-proc shell-buffer)
      (with-current-buffer shell-buffer
        (setq default-directory remote)))
    ;; With a program, `shell' does not ask for the remote shell.
    (shell shell-buffer "/bin/bash")))

(provide 'podman-runner)

;;; podman-runner.el ends here
