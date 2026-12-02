;;; podman-runner.el --- Run podman and podman-compose commands -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; The engine that runs podman and podman-compose commands for a project
;; directory.  It has no project state.  The callers pass the directory
;; (ROOT), the compose arguments, the project and service names, and the
;; buffer names.  Commands are lists of words.  No shell reads them.
;;
;; - Synchronous lookups: `podman-runner-call',
;;   `podman-runner-project-containers', `podman-runner-service-container'
;;   and `podman-runner-ensure-service'.
;; - A command in a `comint-mode' buffer with a pty:
;;   `podman-runner-start'.
;; - A chain of commands, one after the other: `podman-runner-run-steps'.
;;   Each step is a plist with :words, and maybe :stdin-file, :retry and
;;   :retry-delay.  :stdin-file is a file that goes to the standard input
;;   of the step.  :retry is the maximum number of tries of the step, and
;;   :retry-delay is the number of seconds between two tries.
;; - Lower-level pieces: `podman-runner-spawn' and
;;   `podman-runner-finish' for a command with its own sentinel, and
;;   `podman-runner-prepare-buffer'.
;; - A shell in a container through TRAMP: `podman-runner-tramp-shell'.
;; - A dry run: `podman-runner-dry-run' logs a command and starts nothing.
;;
;; Like Eglot, the package keeps one events buffer for each project
;; directory: "*podman-runner events: NAME*", where NAME is the
;; directory name of ROOT.  Two directories with the same name share one
;; buffer.  It logs the start and the end of each command, each step and
;; retry, and each dry run.  Callers can add their own entries with
;; `podman-runner-log'.  A quiet process (see `podman-runner-spawn') is
;; logged only if it fails: its standard error and an exit status other
;; than 0 and 1.  The command lines are quoted for a shell, so you can
;; copy them into a terminal.  The buffer has no size limit.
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

;;;; Command words

(defun podman-runner--short-words (words)
  "Return WORDS without the \"-f FILE\" pairs after the program."
  (let ((rest (cdr words))
        (program (car words)))
    (while (equal (car rest) "-f")
      (setq rest (cddr rest)))
    (cons program rest)))

(defun podman-runner-command-line (words)
  "Return WORDS quoted for a shell and joined with spaces."
  (let ((quoted (mapcar #'shell-quote-argument words)))
    (string-join quoted " ")))

(defun podman-runner--short-command (words)
  "Return the quoted command line of WORDS without the compose files."
  (let ((short (podman-runner--short-words words)))
    (podman-runner-command-line short)))

(defun podman-runner-subcommand (words)
  "Return the subcommand name of WORDS, for example \"up\" or \"volume rm\"."
  (let* ((short (podman-runner--short-words words))
         (rest (cdr short))
         (names (seq-take-while (lambda (word) (not (string-prefix-p "-" word)))
                                rest))
         (first-names (seq-take names 2)))
    (string-join first-names " ")))

(defun podman-runner-require-program (program)
  "Signal a `user-error' if PROGRAM is not installed."
  (unless (executable-find program)
    (user-error "%s is not installed" program)))

;;;; Events buffer

(define-derived-mode podman-runner-events-mode special-mode
  "Podman-Runner-Events"
  "Mode of the events buffer of podman-runner."
  ;; `podman-runner-ensure-service' streams output with `call-process'.
  ;; A window with its point at the end then follows that output.
  (setq-local window-point-insertion-type t))

(defun podman-runner-events-buffer (root)
  "Return the events buffer of the directory ROOT.  Make it if necessary."
  (let* ((directory (directory-file-name root))
         (name (file-name-nondirectory directory))
         (buffer-name (format "*podman-runner events: %s*" name))
         (buffer (get-buffer-create buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'podman-runner-events-mode)
        (podman-runner-events-mode)))
    buffer))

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
(defun podman-runner-log (root kind headline &optional body)
  "Add an entry to the events buffer of ROOT.
The entry has the line \"[KIND] TIME HEADLINE\" and then BODY.  Like
Eglot, only the windows with the point at the end follow the buffer."
  (let* ((buffer (podman-runner-events-buffer root))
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

;;;; Synchronous lookups

;; lisp/podman-runner/podman-runner-tests.el tests this function
;; with a stub of `call-process'.
(defun podman-runner-call (root words)
  "Run WORDS in ROOT with `call-process'.  Return (STATUS . OUTPUT).
Log the call and its standard error in the events buffer."
  (let ((program (car words))
        (args (cdr words)))
    (podman-runner-require-program program)
    (let* ((default-directory root)
           (stderr-file (make-temp-file "podman-runner-stderr"))
           (destination (list t stderr-file))
           (short (podman-runner--short-command words))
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
        (podman-runner-log root "sync" headline output))
      (unless (string-empty-p stderr)
        (podman-runner-log root "stderr" short stderr))
      (cons status output))))

(defun podman-runner-project-containers (root project &optional all)
  "Return the names of the running containers of PROJECT, looked up in ROOT.
PROJECT is the name of the compose project.  If ALL is non-nil, also
return the stopped containers."
  (let* ((subcommand (if all '("ps" "-a") '("ps")))
         (label (concat "label=io.podman.compose.project=" project))
         (options (list "--format" "{{.Names}}" "--filter" label))
         (words (append '("podman") subcommand options))
         (result (podman-runner-call root words))
         (status (car result))
         (output (cdr result)))
    (unless (eql status 0)
      (user-error "podman ps failed.  See the events buffer"))
    (split-string output "\n" t)))

;; lisp/podman-runner/podman-runner-tests.el tests the entries of this
;; function.  lisp/freezeman/freezeman-tests.el tests it for `dev'.
(defun podman-runner-service-container (root project service)
  "Return the name of the running container of SERVICE of PROJECT, in ROOT."
  (let* ((project-label (concat "label=io.podman.compose.project=" project))
         (service-label (concat "label=com.docker.compose.service=" service))
         (words (list "podman" "ps" "--format" "{{.Names}}"
                      "--filter" project-label "--filter" service-label))
         (result (podman-runner-call root words))
         (status (car result))
         (output (cdr result))
         (names (split-string output "\n" t)))
    (unless (and (eql status 0) names)
      (user-error "No running %s container.  See the events buffer" service))
    (car names)))

(defun podman-runner-ensure-service (root compose-args service)
  "Start the stack in ROOT if the container of SERVICE does not run.
COMPOSE-ARGS are the \"-f FILE\" arguments of podman-compose.  \"up\"
starts all the services with no inactive profile, and builds their
missing images.  The output of \"up\" shows in the events buffer while
it runs.  Emacs waits for \"up\" to end."
  (let* (;; podman-compose ps has no --filter option.  It lists the
         ;; containers of the project, also the stopped ones.  The
         ;; labels are one comma-separated string.
         (ps-tail (list "ps" "--format" "{{.State}},{{.Labels}},"))
         (ps-words (append '("podman-compose") compose-args ps-tail))
         (ps-result (podman-runner-call root ps-words))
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
             (up-tail (list "up" "-d" "--no-recreate"))
             (up-words (append '("podman-compose") compose-args up-tail))
             (program (car up-words))
             (args (cdr up-words))
             (short (podman-runner--short-command up-words))
             (events (podman-runner-events-buffer root))
             (window (display-buffer events))
             status)
        (when window
          (let ((end (with-current-buffer events (point-max))))
            (set-window-point window end)))
        (podman-runner-log root "start" short)
        ;; lisp/podman-runner/podman-runner-tests.el tests the live output.
        ;; Not `podman-runner-call': it shows the output only after the
        ;; end, and "up" can take minutes.  With DISPLAY, `call-process'
        ;; redisplays each time it inserts output.
        (with-current-buffer events
          (let ((inhibit-read-only t)
                (default-directory root))
            (save-excursion
              (goto-char (point-max))
              (setq status (apply #'call-process program nil events t args))
              (goto-char (point-max))
              (unless (bolp)
                (insert "\n")))))
        (let ((headline (format "%s (exit %s)" short status)))
          (podman-runner-log root "sync" headline))
        (unless (eql status 0)
          (user-error "podman-compose up failed.  See the events buffer"))))))

;;;; Runner

(defun podman-runner-dry-run (root words detail)
  "Log WORDS as a dry run in the events buffer of ROOT.  Return WORDS.
DETAIL is the text of the headline, for example the name of the stack."
  (let* ((command (podman-runner-command-line words))
         (headline (string-trim detail)))
    (message "%s" command)
    (podman-runner-log root "dry run" headline command)
    words))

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
  (let ((root (process-get process 'podman-runner-root))
        (short (process-get process 'podman-runner-short))
        (target (process-get process 'podman-runner-target))
        (stderr-buffer (process-get process 'podman-runner-stderr-buffer)))
    (podman-runner-log root "stderr" short string)
    (cond
     ((buffer-live-p stderr-buffer)
      (with-current-buffer stderr-buffer
        (goto-char (point-max))
        (insert string)))
     (target
      (podman-runner--show target string)))))

(cl-defun podman-runner-spawn
    (root words buffer &key (type 'pty) sentinel coding stderr-buffer
          (filter #'comint-output-filter) quiet)
  "Start WORDS in BUFFER and return the process.
ROOT is the project directory.  TYPE is the connection type, `pty' or
`pipe'.  SENTINEL is the sentinel of the process.  CODING is the coding
system of the process.  FILTER is the process filter.  The default shows
the output in a buffer in `comint-mode'.  The standard error goes to a
pipe process, which `podman-runner--stderr-filter' reads.  This is what
`make-comint-in-buffer' cannot do.  If STDERR-BUFFER is non-nil, the
standard error is added to that buffer and not to BUFFER.  If QUIET is
non-nil, `podman-runner-finish' does not add a status line to BUFFER."
  (let* ((short (podman-runner--short-command words))
         (stderr (make-pipe-process
                  :name "podman-runner-stderr"
                  :noquery t
                  :filter #'podman-runner--stderr-filter))
         (process (condition-case err
                      (make-process
                       :name "podman-runner"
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
    (process-put stderr 'podman-runner-root root)
    (process-put stderr 'podman-runner-short short)
    (process-put stderr 'podman-runner-target process)
    (process-put stderr 'podman-runner-stderr-buffer stderr-buffer)
    (process-put process 'podman-runner-root root)
    (process-put process 'podman-runner-short short)
    (process-put process 'podman-runner-stderr stderr)
    (process-put process 'podman-runner-quiet quiet)
    ;; As `comint-exec' does: the output goes after the text that the
    ;; buffer already has.
    (with-current-buffer buffer
      (let ((mark (process-mark process)))
        (set-marker mark (point-max))))
    process))

;; lisp/podman-runner/podman-runner-tests.el tests the log of a quiet
;; process.
(defun podman-runner-finish (process)
  "Log the end of PROCESS and show it in its buffer.
If PROCESS is quiet, do not show it, and log it only if its exit
status is not 0 or 1.  Return the exit status, or nil if a signal
ended PROCESS.  Call this first in a sentinel.  Then the standard
error is complete."
  (let* ((root (process-get process 'podman-runner-root))
         (short (process-get process 'podman-runner-short))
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
      (podman-runner-log root kind short))
    (unless quiet
      (podman-runner--show process line))
    (and (not signaled) code)))

(defun podman-runner--sentinel (process _event)
  "Sentinel of the commands: log the end of PROCESS."
  (unless (process-live-p process)
    (podman-runner-finish process)))

(defun podman-runner-prepare-buffer (name root)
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

(defun podman-runner-log-start (root words buffer detail)
  "Log the start of WORDS in ROOT, with its output in BUFFER.
DETAIL is the text before ROOT in the headline, for example the name of
the stack."
  (let* ((command (podman-runner-command-line words))
         (name (buffer-name buffer))
         (headline (format "%s %s" detail root))
         (body (format "%s\nOutput in %s\n" command name)))
    (podman-runner-log root "start" headline body)))

(defun podman-runner-start (root words detail buffer-name)
  "Start WORDS in ROOT in the comint buffer BUFFER-NAME.  Return the process.
DETAIL is the text of the headline of the log entry."
  (let* ((buffer (podman-runner-prepare-buffer buffer-name root))
         (default-directory root))
    (podman-runner-log-start root words buffer detail)
    (let ((process (podman-runner-spawn
                    root words buffer :sentinel #'podman-runner--sentinel)))
      (pop-to-buffer buffer)
      process)))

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

(defun podman-runner--start-step (root buffer label steps index total tries)
  "Start the first of STEPS in BUFFER.
LABEL names the chain in the end message.  INDEX and TOTAL give the
place of the step in the chain.  TRIES is the number of the try of a
step with :retry."
  (when (buffer-live-p buffer)
    (let* ((step (car steps))
           (words (plist-get step :words))
           (stdin-file (plist-get step :stdin-file))
           (retry (plist-get step :retry))
           (command (podman-runner-command-line words))
           (command-line (concat command "\n"))
           (short (podman-runner--short-command words))
           (kind (if (> tries 1)
                     (format "retry %d/%d" tries retry)
                   (format "step %d/%d" index total)))
           (header (format "\n=== %s: %s ===\n" kind short))
           (coding (and stdin-file '(utf-8-unix . no-conversion)))
           (default-directory root))
      (podman-runner-log root kind short command-line)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert header)))
      (let ((process (podman-runner-spawn
                      root words buffer :type 'pipe
                      :sentinel #'podman-runner--step-sentinel
                      :coding coding))
            (state (list :root root :buffer buffer :steps steps :index index
                         :total total :tries tries :label label)))
        (process-put process 'podman-runner-state state)
        (when stdin-file
          (podman-runner--send-chunk process stdin-file 0))))))

(defun podman-runner--step-sentinel (process _event)
  "Sentinel of a step: start the next step, retry or stop."
  (unless (process-live-p process)
    (let* ((status (podman-runner-finish process))
           (state (process-get process 'podman-runner-state))
           (root (plist-get state :root))
           (buffer (plist-get state :buffer))
           (steps (plist-get state :steps))
           (index (plist-get state :index))
           (total (plist-get state :total))
           (tries (plist-get state :tries))
           (label (plist-get state :label))
           (step (car steps))
           (retry (plist-get step :retry))
           (retry-delay (or (plist-get step :retry-delay) 0))
           (later (cdr steps))
           (next-index (1+ index))
           (next-tries (1+ tries)))
      (cond
       ((eql status 0)
        (if later
            (podman-runner--start-step root buffer label later next-index
                                       total 1)
          (message "%s finished" label)))
       ((and retry (< tries retry))
        (run-at-time retry-delay nil
                     #'podman-runner--start-step
                     root buffer label steps index total next-tries))
       (t
        (let ((headline (format "step %d/%d" index total)))
          (podman-runner-log root "steps failed" headline))
        (when (buffer-live-p buffer)
          (display-buffer buffer))
        (message "%s stopped at step %d/%d" label index total))))))

(defun podman-runner-run-steps (root steps buffer-name label)
  "Run STEPS in order in the comint buffer BUFFER-NAME, in ROOT.
Stop at the first step that fails.  LABEL names the chain in the end
message, for example \"Restore\".  Return STEPS."
  (let ((buffer (podman-runner-prepare-buffer buffer-name root))
        (total (length steps)))
    (podman-runner--start-step root buffer label steps 1 total 1)
    (pop-to-buffer buffer)
    steps))

;;;; TRAMP shell

(defun podman-runner-tramp-shell (container directory buffer-name)
  "Open a shell in CONTAINER through TRAMP, at DIRECTORY.
Use the buffer BUFFER-NAME.  If the buffer has a live shell, switch to
it."
  (let* ((remote (concat "/podman:" container ":" directory))
         (buffer (get-buffer-create buffer-name)))
    ;; `shell' starts the shell in the default-directory of BUFFER.
    (unless (comint-check-proc buffer)
      (with-current-buffer buffer
        (setq default-directory remote)))
    ;; With a program, `shell' does not ask for the remote shell.
    (shell buffer "/bin/bash")))

(provide 'podman-runner)

;;; podman-runner.el ends here
