;;; podman-runner.el --- Run podman and podman-compose commands -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;;         Claude Sonnet 5.5 <noreply@anthropic.com>

;;; Commentary:

;; The engine that runs podman and podman-compose commands for a project
;; directory.  The file has three sections, as the rule "Library design
;; (MVC)" of AGENTS.md says:
;;
;; - ";;;; Model": portable data and rules.  A stack
;;   (`podman-runner-stack') holds the working directory, the compose
;;   files and the compose project name.  A command
;;   (`podman-runner-command') holds the arguments of one command and the
;;   directory where it runs.  Its type gives the program:
;;   `podman-runner-podman-command' or `podman-runner-compose-command',
;;   which also holds the compose files.  A command becomes a list of
;;   words only when it runs.  No shell reads the words.  The Model also
;;   has the builders and the parsers of the lookups, the log entries
;;   (`podman-runner-entry'), the result of a lookup
;;   (`podman-runner-result'), the steps of a chain (`podman-runner-step'),
;;   and two state machines that tell their subscribers about changes:
;;   a run (`podman-runner-run', one started process) and a chain
;;   (`podman-runner-chain', steps one after the other).
;; - ";;;; View": the events buffer and the other text that the user sees.
;; - ";;;; Controller": the functions that call Emacs: the programs,
;;   the processes, the sentinels, the timers and the subscribers that
;;   connect the Model to the View.
;;
;; Example:
;;
;;   (let* ((stack (podman-runner-stack :workdir "~/Projects/app/"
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
;;   `podman-runner-exec'.  Other builders and parsers give the lookups
;;   their commands and read their output, for example
;;   `podman-runner-containers-command' and `podman-runner-parse-names'.
;; - Lookups and actions of a stack: `podman-runner-ensure-service',
;;   `podman-runner-service-container', `podman-runner-project-containers',
;;   `podman-runner-events-buffer' and `podman-runner-log'.
;; - Runners take a command: `podman-runner-run-sync' (a lookup that
;;   waits; it returns a `podman-runner-result'),
;;   `podman-runner-run-comint' (a `comint-mode' buffer, with a pty by
;;   default), `podman-runner-run-process' (a command in a buffer of the
;;   caller) and `podman-runner-dry-run' (logs a command and starts
;;   nothing).  The last two return a `podman-runner-run' (or nothing).
;;   `podman-runner-async-shell-command' and `podman-runner-compile' give
;;   the command line to `async-shell-command' and `compile'.  They log
;;   and track the command, and return the output buffer.  Each runner
;;   that logs a start takes :kind, a tag of the caller for the log entry.
;;   `podman-runner-subscribe' adds a function that gets the object and an
;;   event.  A run tells `(:ended STATUS)' last, when its process ended and
;;   `podman-runner-run-stderr' is complete.  STATUS is the exit status,
;;   or nil if a signal ended the process.  `podman-runner-run-process-of'
;;   gives the Emacs process of a run.
;; - A chain of commands, one after the other: `podman-runner-run-steps'.
;;   Each step is a `podman-runner-step' made with
;;   `(podman-runner-step :command C :stdin-file F :retry N :retry-delay S)'.
;;   :stdin-file is a file that goes to the standard input of the step.
;;   :retry is the maximum number of tries of the step, and :retry-delay is
;;   the number of seconds between two tries.  The function returns the
;;   `podman-runner-chain'.
;; - Text of a command: `podman-runner-command-line' and
;;   `podman-runner-subcommand'.
;; - A shell in a container through TRAMP: `podman-runner-tramp-shell'.
;; - A transient menu of these commands for a project: the package
;;   `podman-runner-menu' (lisp/podman-runner-menu).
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
;; Tracked exec commands
;; ---------------------
;;
;; Killing the host client of "podman exec" does not signal the process
;; in the container.  So a process that Emacs kills, or that dies with
;; Emacs, would keep running in the container.  To stop it, give the exec
;; an id: `(podman-runner-exec stack ... :id "my-id")'.  The id is the
;; variable PODMAN_RUNNER_ID in the container, and each process that the
;; command starts inherits it.  `podman-runner-stop-command' makes one
;; more exec that sends SIGTERM to each process with this variable.
;; Emacs runs it, with `podman-runner-run-sync', when Emacs exits
;; (`kill-emacs-hook') and when the buffer of a live process is killed
;; (`kill-buffer-hook'), or when a run in a buffer replaces a live
;; process (`podman-runner-run-comint').  Emacs finds the ids in the
;; `process-command' of the process: `podman-runner-command-ids' scans
;; its words and shell strings.  `podman-runner-run-process',
;; `podman-runner-async-shell-command' and `podman-runner-compile' track
;; the command that they start.  For another launcher (Eglot, dape,
;; `run-python', sql.el), call `podman-runner-track' on the command
;; before the launch.  The stop is logged in the events buffer.
;;
;; Limits:
;; - A process that a launcher deletes without a buffer kill, for example
;;   `compile' and `recompile', keeps running in the container.
;; - Two commands with the same id share the stop: it stops both.  This
;;   includes two Emacs instances and two stacks.  The last tracked stack
;;   of an id runs its stop.
;; - If Emacs crashes or gets SIGKILL, no hook runs.
;; - The container needs a Linux /proc, sh, grep with -z and kill.
;;
;; The standard output of a command stays in the command buffer.  The
;; standard error goes to both buffers, as "[stderr]" entries in the
;; events buffer.  This catches the errors of podman and podman-compose
;; (for example an unknown service), and, for commands with no pty,
;; the errors of the container command.  With a pty, the container
;; command writes standard output and standard error to the same
;; terminal.  So its errors stay in the command buffer only.  If a caller
;; asks for the output `raw', the buffer gets only the standard output,
;; and the caller reads the standard error in `podman-runner-run-stderr'.

;;; Code:

(require 'subr-x)
(require 'seq)
(require 'cl-lib)
(require 'comint)
(require 'shell)
(require 'compile)

;;;; Model

;;;;; Host functions

;; Host function: Emacs-only.
(defun podman-runner--expand-file (file directory)
  "Return the absolute name of FILE, relative to DIRECTORY."
  (expand-file-name file directory))

;; Host function: Emacs-only.
(defun podman-runner--as-directory (directory)
  "Return the absolute name of DIRECTORY, with a slash at the end."
  (let ((expanded (expand-file-name directory)))
    (file-name-as-directory expanded)))

;; Host function: Emacs-only.
(defun podman-runner--shell-quote (word)
  "Return WORD quoted for a shell."
  (shell-quote-argument word))

;; Host function: Emacs-only.
(defun podman-runner--join (words separator)
  "Return the strings WORDS, with SEPARATOR between them, as one string."
  (mapconcat #'identity words separator))

;; Host function: Emacs-only.
(defun podman-runner--concat (&rest strings)
  "Return the STRINGS joined with nothing between them, as one string."
  (apply #'concat strings))

;; Host function: Emacs-only.
(defun podman-runner--lines (text)
  "Return the non-empty lines of TEXT."
  (split-string text "\n" t))

;; Host function: Emacs-only.
(defun podman-runner--trim (text)
  "Return TEXT without the white space at its ends."
  (string-trim text))

;; Host function: Emacs-only.
(defun podman-runner--format (control &rest arguments)
  "Return the string that CONTROL makes from ARGUMENTS, as `format' does."
  (apply #'format control arguments))

;; Host function: Emacs-only.
;; lisp/podman-runner/podman-runner-tests.el tests that it matches `prin1'.
(defun podman-runner--buffer-repr (name)
  "Return the printed form of the buffer named NAME, as `prin1' gives it."
  (podman-runner--format "#<buffer %s>" name))

;; Host function: Emacs-only.
(defun podman-runner--id-valid-p (id)
  "Return non-nil if the string ID has only letters, digits, _ and -."
  (and (string-match-p "\\`[A-Za-z0-9_-]+\\'" id) t))

;; The word of a shell string can have a \ (POSIX) or a ^ (cmd.exe) before
;; the =, because of the quoting of `shell-quote-argument'.
;; Host function: Emacs-only.
(defun podman-runner--match-ids (text)
  "Return the ids in TEXT, each from a mention of PODMAN_RUNNER_ID=ID."
  (let ((start 0)
        (ids nil))
    (while (string-match "PODMAN_RUNNER_ID[\\^]*=\\([A-Za-z0-9_-]+\\)"
                         text start)
      (push (match-string 1 text) ids)
      (setq start (match-end 0)))
    (nreverse ids)))

;;;;; Observable objects

(cl-defstruct (podman-runner-observable
               (:constructor nil)
               (:copier nil))
  "An object that tells its subscribers about its changes.
SUBSCRIBERS is the list of the functions that get the object and an
event, in the order of their subscription."
  subscribers)

(defun podman-runner-subscribe (object function)
  "Add FUNCTION to the subscribers of OBJECT.
After a change, OBJECT calls FUNCTION with OBJECT and an event.  An event
is a list whose first element is a keyword."
  (cl-check-type object podman-runner-observable)
  (let* ((subscribers (podman-runner-observable-subscribers object))
         (new (list function))
         (added (append subscribers new)))
    (setf (podman-runner-observable-subscribers object) added)))

(defun podman-runner--notify (object kind &rest arguments)
  "Call each subscriber of OBJECT with OBJECT and the event (KIND . ARGUMENTS).
KIND is a keyword."
  (let ((event (cons kind arguments)))
    (dolist (subscriber (podman-runner-observable-subscribers object))
      (funcall subscriber object event))))

;;;;; Stacks and commands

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
string, only where Emacs or a person needs them.  ID and STOP are nil,
or the id of a tracked command and the command that stops its processes
in the container (see `podman-runner-exec')."
  args workdir id stop)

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
  (let* ((directory (podman-runner--as-directory workdir))
         (absolute (cl-loop for file in files
                            collect (podman-runner--expand-file
                                     file directory))))
    (podman-runner--make-stack :workdir directory :files absolute
                               :project project)))

;;;;; Command text

;; The examples below use this command, built from a stack with the
;; compose file /app/a.yaml:
;;
;;   (podman-runner-exec stack :service "db" :command '("sh" "-c" "ls -l"))

(defun podman-runner-command-program (cmd)
  "Return the program of CMD, for example \"podman\"."
  (cl-etypecase cmd
    (podman-runner-compose-command "podman-compose")
    (podman-runner-podman-command "podman")))

(defun podman-runner-command-file-args (cmd)
  "Return the \"-f FILE\" words of CMD, or nil if its type has no files."
  (cl-etypecase cmd
    (podman-runner-compose-command
     (let ((files (podman-runner-compose-command-files cmd)))
       (cl-loop for file in files
                append (list "-f" file))))
    (podman-runner-podman-command nil)))

(defun podman-runner-command-words (cmd)
  "Return the list of words of CMD: the program, \"-f FILE\" pairs, args.
Only a compose command has \"-f FILE\" pairs.  `make-process',
`call-process' and Eglot take this list.  Example:

  (\"podman-compose\" \"-f\" \"/app/a.yaml\" \"exec\" \"db\" \"sh\" \"-c\" \"ls -l\")"
  (cl-check-type cmd podman-runner-command)
  (let* ((program (podman-runner-command-program cmd))
         (file-args (podman-runner-command-file-args cmd))
         (args (podman-runner-command-args cmd)))
    (append (list program) file-args args)))

(defun podman-runner--quote-words (words)
  "Return WORDS quoted for a shell and joined with spaces."
  (let ((quoted (mapcar #'podman-runner--shell-quote words)))
    (podman-runner--join quoted " ")))

(defun podman-runner-command-line (cmd)
  "Return the full command line of CMD, quoted for a shell.
You can paste it into a terminal.  Example:

  \"podman-compose -f /app/a.yaml exec db sh -c ls\\\\ -l\""
  (let ((words (podman-runner-command-words cmd)))
    (podman-runner--quote-words words)))

(defun podman-runner--headline (cmd)
  "Return the command line of CMD without the compose files, quoted.
The log entries and the step headers name a command with it, because
the compose files are the same in each command.  Example:

  \"podman-compose exec db sh -c ls\\\\ -l\""
  (let* ((program (podman-runner-command-program cmd))
         (args (podman-runner-command-args cmd))
         (words (cons program args)))
    (podman-runner--quote-words words)))

(defun podman-runner--option-p (word)
  "Return non-nil if the command line word WORD is an option."
  (let ((size (length word)))
    (and (> size 0)
         (let ((first-char (aref word 0)))
           (eql first-char ?-)))))

(defun podman-runner-subcommand (cmd)
  "Return the subcommand name of CMD, for example \"up\" or \"volume rm\".
It is the first two arguments before an option.  Example: \"exec db\"."
  (cl-check-type cmd podman-runner-command)
  (let* ((args (podman-runner-command-args cmd))
         (names (cl-loop for word in args
                         repeat 2
                         until (podman-runner--option-p word)
                         collect word)))
    (podman-runner--join names " ")))

;;;;; Builders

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

;; lisp/podman-runner/podman-runner-tests.el tests the id of an exec, the
;; stop command and the scan of the ids.
(defconst podman-runner--id-variable "PODMAN_RUNNER_ID"
  "Name of the environment variable that marks the processes of a command.")

(defun podman-runner--check-id (id)
  "Signal an `error' if the string ID has a character that is not allowed.
The characters are letters, digits, _ and -.  So no shell must quote ID."
  (cl-check-type id string)
  (unless (podman-runner--id-valid-p id)
    (error "Invalid podman-runner id: %S" id)))

(cl-defun podman-runner-exec (stack &key service command (tty t)
                                    container-workdir flags id)
  "Return the command \"podman-compose exec\" of STACK.
SERVICE is the service name.  COMMAND is the list of words that run in
the container.  If TTY is nil, add -T, so the command has no pty.  If
CONTAINER-WORKDIR is non-nil, it is the directory in the container.
FLAGS are more words of exec, before the service.

If ID is non-nil, it is a string of letters, digits, _ and -.  The
command gets \"-e PODMAN_RUNNER_ID=ID\", so each process that it starts in
the container has this variable.  The command also gets a stop command
(see `podman-runner-stop-command').  `podman-runner-track' uses both."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (when id
    (podman-runner--check-id id))
  (let* ((id-args (when id
                    (let ((setting (podman-runner--concat
                                    podman-runner--id-variable "=" id)))
                      (list "-e" setting))))
         (tty-args (unless tty (list "-T")))
         (workdir-args (when container-workdir
                         (list "--workdir" container-workdir)))
         (args (append (list "exec") id-args tty-args flags workdir-args
                       (list service) command))
         (cmd (apply #'podman-runner-compose stack args)))
    (when id
      (let ((stop (podman-runner-stop-command stack service id)))
        (setf (podman-runner-command-id cmd) id)
        (setf (podman-runner-command-stop cmd) stop)))
    cmd))

(defun podman-runner-stop-command (stack service id)
  "Return the command that stops the processes of ID in SERVICE of STACK.
It is an exec with no pty and no id.  Its shell sends SIGTERM to each
process of the container whose environment has PODMAN_RUNNER_ID=ID.  The
shell has no such variable, so it does not stop itself.  /proc must have
the environment of the processes: Linux containers do."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (podman-runner--check-id id)
  (let* ((setting (podman-runner--concat podman-runner--id-variable "=" id))
         (script (podman-runner--concat
                  "for p in /proc/[0-9]*; do grep -qsxz " setting
                  " $p/environ && kill -TERM ${p#/proc/}; done; true"))
         (words (list "sh" "-c" script)))
    (podman-runner-exec stack :service service :tty nil :command words)))

(defun podman-runner-command-ids (words)
  "Return the ids that the strings WORDS mention, without duplicates.
WORDS are the words of a process command, or the shell strings in it.  A
mention is PODMAN_RUNNER_ID=ID."
  (let ((ids nil))
    (dolist (word words)
      (dolist (id (podman-runner--match-ids word))
        (unless (member id ids)
          (push id ids))))
    (nreverse ids)))

;;;;; Commands and parsers of the lookups

(defun podman-runner--project-label (project)
  "Return the podman label filter of the compose PROJECT."
  (cl-check-type project string)
  (podman-runner--concat "label=io.podman.compose.project=" project))

(cl-defun podman-runner-containers-command (stack &key all)
  "Return the command that lists the names of the containers of STACK.
It lists the running containers.  If ALL is non-nil, it also lists the
stopped containers."
  (cl-check-type stack podman-runner-stack)
  (let* ((project (podman-runner-stack-project stack))
         (label (podman-runner--project-label project))
         (subcommand (if all (list "ps" "-a") (list "ps")))
         (options (list "--format" "{{.Names}}" "--filter" label))
         (args (append subcommand options)))
    (apply #'podman-runner-podman stack args)))

(defun podman-runner-service-container-command (stack service)
  "Return the command that lists the running containers of SERVICE of STACK."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (let* ((project (podman-runner-stack-project stack))
         (project-label (podman-runner--project-label project))
         (service-label (podman-runner--concat
                         "label=com.docker.compose.service=" service)))
    (podman-runner-podman stack "ps" "--format" "{{.Names}}"
                          "--filter" project-label
                          "--filter" service-label)))

(defun podman-runner-state-command (stack)
  "Return the command that lists the state and the labels of the containers.
podman-compose ps has no --filter option.  It lists the containers of
the project, also the stopped ones.  The labels are one comma-separated
string."
  (cl-check-type stack podman-runner-stack)
  (podman-runner-compose stack "ps" "--format" "{{.State}},{{.Labels}},"))

(defun podman-runner-up-command (stack)
  "Return the command that starts the services of STACK.
Without --no-recreate, up recreates the containers whose configuration
changed.  The command has no service name: in podman-compose 1.5.0, \"up
SERVICE\" builds only the image of SERVICE, not the images of its
dependencies.  A bare \"up\" builds each missing image of the services
with no inactive profile."
  (cl-check-type stack podman-runner-stack)
  (podman-runner-compose stack "up" "-d" "--no-recreate"))

(defun podman-runner-parse-names (output)
  "Return the names in OUTPUT, one for each non-empty line."
  (podman-runner--lines output))

(defun podman-runner--comma-fields (line)
  "Return the fields of LINE, split at each comma.  Keep the empty fields."
  (cl-loop with start = 0
           for comma = (cl-position ?, line :start start)
           collect (cl-subseq line start comma)
           while comma
           do (setq start (1+ comma))))

(defun podman-runner-service-running-p (ps-output service)
  "Return non-nil if PS-OUTPUT shows a running container of SERVICE.
PS-OUTPUT is the output of `podman-runner-state-command'.  Each line is
\"STATE,LABEL,LABEL,\".  A label is the field before a comma, so the
text after the last comma is not a label."
  (let ((wanted (podman-runner--concat "com.docker.compose.service=" service))
        (lines (podman-runner--lines ps-output)))
    (cl-loop for line in lines
             for fields = (podman-runner--comma-fields line)
             for state = (car fields)
             for after-state = (cdr fields)
             for labels = (butlast after-state)
             thereis (and (equal state "running")
                          (member wanted labels)
                          t))))

(defun podman-runner--tramp-directory (container directory)
  "Return the TRAMP name of DIRECTORY in the podman CONTAINER."
  (podman-runner--concat "/podman:" container ":" directory))

;;;;; Results and steps

(cl-defstruct (podman-runner-result
               (:constructor podman-runner--make-result)
               (:copier nil))
  "The result of a command that waited: STATUS (exit status), OUTPUT and
STDERR (strings)."
  status output stderr)

(defun podman-runner-result-ok-p (result)
  "Return non-nil if the exit status of RESULT is 0."
  (cl-check-type result podman-runner-result)
  (let ((status (podman-runner-result-status result)))
    (eql status 0)))

(cl-defstruct (podman-runner-step
               (:constructor podman-runner--make-step)
               (:copier nil))
  "A step of a chain.
COMMAND is a `podman-runner-command'.  STDIN-FILE is a file for the
standard input.  RETRY is the maximum number of tries.  RETRY-DELAY is
the number of seconds between two tries."
  command stdin-file retry retry-delay)

(cl-defun podman-runner-step (&key command stdin-file retry retry-delay)
  "Return a step of a chain that runs COMMAND.
STDIN-FILE is a file that goes to the standard input.  RETRY is the
maximum number of tries.  RETRY-DELAY is the number of seconds between
two tries."
  (cl-check-type command podman-runner-command)
  (podman-runner--make-step :command command :stdin-file stdin-file
                            :retry retry :retry-delay retry-delay))

;;;;; Log entries

(cl-defstruct (podman-runner-entry
               (:constructor podman-runner--make-entry)
               (:copier nil))
  "An entry of the events log.  KIND and HEADLINE are strings.  BODY is a
string or nil.  OUTPUT-NAME is the name of the output buffer of the
command, or nil.  CATEGORY is the meaning of the entry: `:start',
`:success', `:failure' or `:note'."
  kind headline body output-name (category :note))

(defun podman-runner--exit-category (status)
  "Return the category of an entry for the exit STATUS of a command."
  (if (eql status 0) :success :failure))

;; lisp/podman-runner/podman-runner-tests.el tests the entries.
(defun podman-runner--sync-entries (cmd status output stderr)
  "Return the entries for CMD that waited, with STATUS, OUTPUT and STDERR.
The \"sync\" entry comes first.  If STDERR is not empty, a \"stderr\" entry
follows."
  (let* ((short (podman-runner--headline cmd))
         (headline (podman-runner--format "%s (exit %s)" short status))
         (category (podman-runner--exit-category status))
         (sync (podman-runner--make-entry :kind "sync" :headline headline
                                          :body output :category category))
         (error-entry (podman-runner--make-entry :kind "stderr"
                                                 :headline short
                                                 :body stderr
                                                 :category :failure)))
    (if (let ((size (length stderr)))
          (> size 0))
        (list sync error-entry)
      (list sync))))

(defun podman-runner--start-entry (cmd output-name detail &optional kind)
  "Return the entry for the start of CMD with its output in OUTPUT-NAME.
The body names the buffer OUTPUT-NAME in its printed form.  DETAIL is
the text before the directory in the headline, for example the name of
the stack.  KIND is the kind of the entry, a tag of the caller, or nil
for \"start\"."
  (let* ((workdir (podman-runner-command-workdir cmd))
         (line (podman-runner-command-line cmd))
         (untrimmed (podman-runner--format "%s %s" (or detail "") workdir))
         (headline (podman-runner--trim untrimmed))
         (output (podman-runner--buffer-repr output-name))
         (body (podman-runner--format "%s\nOutput in %s\n" line output))
         (entry-kind (or kind "start")))
    (podman-runner--make-entry :kind entry-kind :headline headline
                               :body body :output-name output-name
                               :category :start)))

(defun podman-runner--dry-run-entry (cmd detail)
  "Return the entry for the dry run of CMD.  DETAIL is the headline."
  (let* ((line (podman-runner-command-line cmd))
         (headline (podman-runner--trim (or detail ""))))
    (podman-runner--make-entry :kind "dry run" :headline headline :body line)))

(defun podman-runner--live-start-entry (cmd)
  "Return the entry for the start of CMD, a command that shows live output."
  (let ((short (podman-runner--headline cmd)))
    (podman-runner--make-entry :kind "start" :headline short
                               :category :start)))

(defun podman-runner--live-end-entry (cmd status)
  "Return the entry for the end of CMD, with exit STATUS, after live output."
  (let* ((short (podman-runner--headline cmd))
         (headline (podman-runner--format "%s (exit %s)" short status))
         (category (podman-runner--exit-category status)))
    (podman-runner--make-entry :kind "sync" :headline headline
                               :category category)))

;;;;; Runs

(cl-defstruct (podman-runner-run
               (:include podman-runner-observable)
               (:constructor podman-runner--make-run)
               (:copier nil))
  "A process that started.  COMMAND is its `podman-runner-command'.  If
QUIET is non-nil, the run logs only a failure.  STATE is `:running',
`:exited' or `:signaled'.  CODE is the exit status or the signal number.
STDERR is the standard error text that came so far."
  command quiet (state :running) code (stderr ""))

(cl-defun podman-runner-run (&key command quiet)
  "Return a run of COMMAND, in the state `:running'.
If QUIET is non-nil, the run logs only a failure."
  (cl-check-type command podman-runner-command)
  (podman-runner--make-run :command command :quiet quiet))

(defun podman-runner--run-stderr-event (run text)
  "Add TEXT to the standard error of RUN and tell its subscribers."
  (let* ((cmd (podman-runner-run-command run))
         (short (podman-runner--headline cmd))
         (old (podman-runner-run-stderr run))
         (entry (podman-runner--make-entry :kind "stderr" :headline short
                                           :body text :category :failure)))
    (setf (podman-runner-run-stderr run) (podman-runner--concat old text))
    (podman-runner--notify run :entry entry)
    (podman-runner--notify run :stderr text)))

(defun podman-runner--run-ended-event (run signaled code)
  "Tell the subscribers of RUN that its process ended.
SIGNALED is non-nil if a signal ended it.  CODE is the exit status or the
signal number.  Ignore the event if RUN has ended already."
  (when (let ((state (podman-runner-run-state run)))
          (eq state :running))
    (let* ((cmd (podman-runner-run-command run))
           (quiet (podman-runner-run-quiet run))
           (short (podman-runner--headline cmd))
           (word (if signaled "signal" "exit"))
           (kind (podman-runner--format "%s %d" word code))
           (line (podman-runner--format "\nProcess finished: %s [%s]\n"
                                        short kind))
           (status (and (not signaled) code))
           (category (podman-runner--exit-category status))
           (entry (podman-runner--make-entry :kind kind :headline short
                                             :category category))
           ;; A quiet process is for a check that runs often, such as a
           ;; linter.  A linter exits with 1 if it finds errors in the
           ;; code, and a new check kills the earlier process with a
           ;; signal.  These normal ends would fill the events log.
           (failed (and (not signaled) (not (member code '(0 1))))))
      (setf (podman-runner-run-state run) (if signaled :signaled :exited))
      (setf (podman-runner-run-code run) code)
      (when (or (not quiet) failed)
        (podman-runner--notify run :entry entry))
      (unless quiet
        (podman-runner--notify run :status-line line))
      ;; Last, so that a subscriber of the caller sees the whole standard
      ;; error.
      (podman-runner--notify run :ended status))))

;; lisp/podman-runner/podman-runner-tests.el tests the events.
(defun podman-runner-run-handle (run event)
  "Give EVENT, a change of the process of RUN, to RUN.
EVENT is `(:stderr TEXT)' or `(:ended SIGNALED CODE)'.  RUN changes its
state and tells its subscribers: `(:entry ENTRY)' for the log,
`(:stderr TEXT)', `(:status-line LINE)' and, last, `(:ended STATUS)'."
  (cl-check-type run podman-runner-run)
  (cl-ecase (car event)
    (:stderr
     (cl-destructuring-bind (text) (cdr event)
       (podman-runner--run-stderr-event run text)))
    (:ended
     (cl-destructuring-bind (signaled code) (cdr event)
       (podman-runner--run-ended-event run signaled code)))))

;;;;; Chains

(cl-defstruct (podman-runner-chain
               (:include podman-runner-observable)
               (:constructor podman-runner--make-chain)
               (:copier nil))
  "Steps that run one after the other.
STEPS is a list of `podman-runner-step'.  INDEX is the number of the
current step, from 1.  TOTAL is the number of steps.  TRIES is the number
of the try of the current step.  LABEL names the chain in the messages.
STATE is `:idle', `:running', `:done' or `:failed'.  RUNNER is a function
that gets the chain, a step and a delay in seconds, and starts the step
after the delay.  It calls `podman-runner-chain-handle' with `(:started)'
when the step starts and with `(:exited STATUS)' when the step ends."
  steps (index 1) total (tries 1) label (state :idle) runner)

(cl-defun podman-runner-chain (&key steps label runner)
  "Return a chain of STEPS, in the state `:idle'.
LABEL names the chain in the messages.  RUNNER is a function that gets
the chain, a step and a delay in seconds, and starts the step."
  (cl-check-type steps cons)
  (cl-check-type label string)
  (dolist (step steps)
    (cl-check-type step podman-runner-step))
  (let ((total (length steps)))
    (podman-runner--make-chain :steps steps :total total
                               :label label :runner runner)))

(defun podman-runner-chain-current-step (chain)
  "Return the current step of CHAIN."
  (cl-check-type chain podman-runner-chain)
  (let* ((steps (podman-runner-chain-steps chain))
         (index (podman-runner-chain-index chain))
         (position (1- index)))
    (nth position steps)))

(defun podman-runner--chain-announce (chain)
  "Tell the subscribers of CHAIN that its current step starts.
The event is `(:step KIND HEADLINE COMMAND-LINE)'."
  (let* ((step (podman-runner-chain-current-step chain))
         (command (podman-runner-step-command step))
         (retry (podman-runner-step-retry step))
         (tries (podman-runner-chain-tries chain))
         (index (podman-runner-chain-index chain))
         (total (podman-runner-chain-total chain))
         (line (podman-runner-command-line command))
         (command-line (podman-runner--concat line "\n"))
         (short (podman-runner--headline command))
         (kind (if (> tries 1)
                   (podman-runner--format "retry %d/%d" tries retry)
                 (podman-runner--format "step %d/%d" index total))))
    (podman-runner--notify chain :step kind short command-line)))

(defun podman-runner--chain-run-step (chain delay)
  "Call the runner of CHAIN for its current step, after DELAY seconds."
  (let ((runner (podman-runner-chain-runner chain))
        (step (podman-runner-chain-current-step chain)))
    (funcall runner chain step delay)))

(defun podman-runner-chain-start (chain)
  "Start the first step of CHAIN."
  (cl-check-type chain podman-runner-chain)
  (setf (podman-runner-chain-state chain) :running)
  (podman-runner--chain-run-step chain 0))

(defun podman-runner--chain-fail (chain)
  "Set CHAIN to `:failed' and tell its subscribers."
  (let* ((index (podman-runner-chain-index chain))
         (total (podman-runner-chain-total chain))
         (label (podman-runner-chain-label chain))
         (headline (podman-runner--format "step %d/%d" index total))
         (entry (podman-runner--make-entry :kind "steps failed"
                                           :headline headline
                                           :category :failure)))
    (setf (podman-runner-chain-state chain) :failed)
    (podman-runner--notify chain :entry entry)
    (podman-runner--notify chain :failed label index total)))

(defun podman-runner--chain-exited (chain status)
  "Move CHAIN on after its current step exited with STATUS.
Start the next step, retry the step or stop."
  (let* ((step (podman-runner-chain-current-step chain))
         (retry (podman-runner-step-retry step))
         (retry-delay (or (podman-runner-step-retry-delay step) 0))
         (tries (podman-runner-chain-tries chain))
         (index (podman-runner-chain-index chain))
         (total (podman-runner-chain-total chain))
         (label (podman-runner-chain-label chain)))
    (cond
     ((and (eql status 0) (< index total))
      (setf (podman-runner-chain-index chain) (1+ index))
      (setf (podman-runner-chain-tries chain) 1)
      (podman-runner--chain-run-step chain 0))
     ((eql status 0)
      (setf (podman-runner-chain-state chain) :done)
      (podman-runner--notify chain :done label))
     ((and retry (< tries retry))
      (setf (podman-runner-chain-tries chain) (1+ tries))
      (podman-runner--chain-run-step chain retry-delay))
     (t
      (podman-runner--chain-fail chain)))))

;; lisp/podman-runner/podman-runner-tests.el tests the chain.
(defun podman-runner-chain-handle (chain event)
  "Give EVENT, a change of the current step of CHAIN, to CHAIN.
EVENT is `(:started)' or `(:exited STATUS)'.  CHAIN tells its
subscribers `(:step KIND HEADLINE COMMAND-LINE)' when a step or a retry
starts, `(:entry ENTRY)' and `(:failed LABEL INDEX TOTAL)' when it stops,
and `(:done LABEL)' when all the steps passed."
  (cl-check-type chain podman-runner-chain)
  (cl-ecase (car event)
    ;; The runner tells the start, after the delay of a retry.  So the
    ;; header of a retry shows when the retry starts, not when it is
    ;; scheduled.
    (:started (podman-runner--chain-announce chain))
    (:exited
     (cl-destructuring-bind (status) (cdr event)
       (podman-runner--chain-exited chain status)))))

;;;; View

(defgroup podman-runner nil
  "Run podman and podman-compose commands for a compose stack."
  :group 'tools)

(defface podman-runner-tag-start
  '((t :inherit font-lock-function-name-face))
  "Face of the tag of an events entry for the start of a command.")

(defface podman-runner-tag-success
  '((t :inherit success))
  "Face of the tag of an events entry for a command that succeeded.")

(defface podman-runner-tag-failure
  '((t :inherit error))
  "Face of the tag of an events entry for a failure or standard error.")

(defface podman-runner-tag-note
  '((t :inherit shadow))
  "Face of the tag of an events entry that only informs, such as a dry run.")

;; lisp/podman-runner/podman-runner-tests.el tests the tag faces.
(defun podman-runner--tag-face (category)
  "Return the face of the tag of an events entry in CATEGORY."
  (cl-ecase category
    (:start 'podman-runner-tag-start)
    (:success 'podman-runner-tag-success)
    (:failure 'podman-runner-tag-failure)
    (:note 'podman-runner-tag-note)))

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

(defun podman-runner--window-at-end-p (window)
  "Return non-nil if the point of WINDOW is at the end of its buffer.
The current buffer must be the buffer of WINDOW."
  (let ((end (point-max))
        (position (window-point window)))
    (= position end)))

;; lisp/podman-runner/podman-runner-tests.el tests the button.
(defun podman-runner--buttonize-output (entry start end)
  "Make the output buffer of ENTRY, between START and END, a button.
The text is the printed form of the buffer.  Do nothing if ENTRY names
no output buffer."
  (let ((output-name (podman-runner-entry-output-name entry)))
    (when output-name
      (let ((repr (podman-runner--buffer-repr output-name)))
        (save-excursion
          (goto-char end)
          ;; The output line is the last line of the body.
          (when (search-backward repr start t)
            (let ((button-start (match-beginning 0))
                  (button-end (match-end 0)))
              (make-text-button button-start button-end
                                :type 'podman-runner-output
                                'podman-runner-output-name output-name))))))))

(defun podman-runner--insert-entry (workdir entry time)
  "Add the log ENTRY, made at TIME, to the events buffer of WORKDIR.
The entry has the line \"[KIND] TIME HEADLINE\" and then BODY.  The face
of [KIND] shows the category of ENTRY.  Like Eglot, only the windows with
the point at the end follow the buffer."
  (let* ((buffer (podman-runner--events-buffer workdir))
         (kind (podman-runner-entry-kind entry))
         (headline (podman-runner-entry-headline entry))
         (body (podman-runner-entry-body entry))
         (category (podman-runner-entry-category entry))
         (face (podman-runner--tag-face category))
         (tag (format "[%s]" kind))
         (styled-tag (propertize tag 'face face))
         (head (format "%s %s %s\n" styled-tag time headline))
         (tail (or body ""))
         (text (concat head tail))
         (ends-with-newline (string-suffix-p "\n" text)))
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (windows (get-buffer-window-list buffer nil t))
             (following (seq-filter #'podman-runner--window-at-end-p
                                    windows)))
        (save-excursion
          (goto-char (point-max))
          (let ((start (point)))
            (insert text)
            (unless ends-with-newline
              (insert "\n"))
            (let ((end (point)))
              (podman-runner--buttonize-output entry start end))))
        (dolist (window following)
          (set-window-point window (point-max)))))))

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

(defun podman-runner--insert-step-header (buffer kind headline)
  "Insert the line \"=== KIND: HEADLINE ===\" at the end of BUFFER."
  (let ((header (format "\n=== %s: %s ===\n" kind headline)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert header)))))

(defun podman-runner--report-chain-end (buffer event)
  "Tell the user that a chain ended, after the chain event EVENT.
EVENT is `(:done LABEL)' or `(:failed LABEL INDEX TOTAL)'.  Show BUFFER if
the chain failed."
  (cl-ecase (car event)
    (:done
     (let ((label (nth 1 event)))
       (message "%s finished" label)))
    (:failed
     (let ((label (nth 1 event))
           (index (nth 2 event))
           (total (nth 3 event)))
       (when (buffer-live-p buffer)
         (display-buffer buffer))
       (message "%s stopped at step %d/%d" label index total)))))

(defun podman-runner--clear-buffer (buffer workdir)
  "Erase BUFFER, put it in `comint-mode' and start it in WORKDIR."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer))
    (comint-mode)
    (setq default-directory workdir)))

;;;; Controller

(defun podman-runner--require-program (cmd)
  "Signal a `user-error' if the program of CMD is not installed."
  (let ((program (podman-runner-command-program cmd)))
    (unless (executable-find program)
      (user-error "%s is not installed" program))))

(defun podman-runner--timestamp ()
  "Return the current time for an entry of the events buffer."
  (format-time-string "%H:%M:%S.%3N"))

(defun podman-runner--log (workdir entry)
  "Add the `podman-runner-entry' ENTRY to the events buffer of WORKDIR."
  (let ((time (podman-runner--timestamp)))
    (podman-runner--insert-entry workdir entry time)))

;; lisp/podman-runner/podman-runner-tests.el tests the button.
(defun podman-runner--visit-output (button)
  "Show the output buffer that BUTTON in the events buffer names."
  (let* ((name (button-get button 'podman-runner-output-name))
         (buffer (get-buffer name)))
    (unless buffer
      (user-error "Buffer %s does not exist" name))
    (pop-to-buffer buffer)))

(define-button-type 'podman-runner-output
  'action #'podman-runner--visit-output
  'help-echo "Show the output buffer"
  'follow-link t)

(cl-defun podman-runner-log (stack &key kind headline body)
  "Add an entry to the events buffer of STACK.
The entry has the line \"[KIND] TIME HEADLINE\" and then BODY.  It is
the start of a command of the caller."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type kind string)
  (cl-check-type headline string)
  (let ((workdir (podman-runner-stack-workdir stack))
        (entry (podman-runner--make-entry :kind kind :headline headline
                                          :body body :category :start)))
    (podman-runner--log workdir entry)))

;;;;; Synchronous lookups

;; lisp/podman-runner/podman-runner-tests.el tests this function
;; with a stub of `call-process'.
(defun podman-runner-run-sync (cmd)
  "Run CMD with `call-process'.  Return a `podman-runner-result'.
Log the call and its standard error in the events buffer."
  (cl-check-type cmd podman-runner-command)
  (podman-runner--require-program cmd)
  (let* ((words (podman-runner-command-words cmd))
         (workdir (podman-runner-command-workdir cmd))
         (program (car words))
         (args (cdr words))
         (default-directory workdir)
         (stderr-file (make-temp-file "podman-runner-stderr"))
         (destination (list t stderr-file))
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
    (let ((entries (podman-runner--sync-entries cmd status output stderr)))
      (dolist (entry entries)
        (podman-runner--log workdir entry)))
    (podman-runner--make-result :status status :output output
                                :stderr stderr)))

(cl-defun podman-runner-project-containers (stack &key all)
  "Return the names of the running containers of the project of STACK.
If ALL is non-nil, also return the stopped containers."
  (cl-check-type stack podman-runner-stack)
  (let* ((command (podman-runner-containers-command stack :all all))
         (result (podman-runner-run-sync command))
         (output (podman-runner-result-output result)))
    (unless (podman-runner-result-ok-p result)
      (user-error "podman ps failed.  See the events buffer"))
    (podman-runner-parse-names output)))

;; lisp/podman-runner/podman-runner-tests.el tests this function.
(defun podman-runner-services (stack)
  "Return the service names of the compose files of STACK."
  (cl-check-type stack podman-runner-stack)
  (let* ((command (podman-runner-compose stack "config" "--services"))
         (result (podman-runner-run-sync command))
         (output (podman-runner-result-output result)))
    (unless (podman-runner-result-ok-p result)
      (user-error "podman-compose config failed.  See the events buffer"))
    (podman-runner-parse-names output)))

;; lisp/podman-runner/podman-runner-tests.el tests the entries of this
;; function.  lisp/freezeman/freezeman-tests.el tests it for `dev'.
(defun podman-runner-service-container (stack service)
  "Return the name of the running container of SERVICE of STACK."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (let* ((command (podman-runner-service-container-command stack service))
         (result (podman-runner-run-sync command))
         (output (podman-runner-result-output result))
         (names (podman-runner-parse-names output)))
    (unless (and (podman-runner-result-ok-p result) names)
      (user-error "No running %s container.  See the events buffer" service))
    (car names)))

(defun podman-runner--run-up (stack)
  "Run \"up\" for STACK, with its output live in the events buffer.
Return the exit status."
  (let* ((up-command (podman-runner-up-command stack))
         (up-words (podman-runner-command-words up-command))
         (workdir (podman-runner-stack-workdir stack))
         (program (car up-words))
         (args (cdr up-words))
         (start (podman-runner--live-start-entry up-command))
         (events (podman-runner--events-buffer workdir))
         (window (display-buffer events))
         status)
    (when window
      (let ((end (with-current-buffer events (point-max))))
        (set-window-point window end)))
    (podman-runner--log workdir start)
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
    (let ((end (podman-runner--live-end-entry up-command status)))
      (podman-runner--log workdir end))
    status))

(defun podman-runner-ensure-service (stack service)
  "Start STACK if the container of SERVICE does not run.
\"up\" starts all the services with no inactive profile, and builds
their missing images.  The output of \"up\" shows in the events buffer
while it runs.  Emacs waits for \"up\" to end."
  (cl-check-type stack podman-runner-stack)
  (cl-check-type service string)
  (let* ((state-command (podman-runner-state-command stack))
         (state-result (podman-runner-run-sync state-command))
         (state-output (podman-runner-result-output state-result))
         (running (podman-runner-service-running-p state-output service)))
    (unless running
      (message "Starting the %s container..." service)
      (let ((status (podman-runner--run-up stack)))
        (unless (eql status 0)
          (user-error "podman-compose up failed.  See the events buffer"))))))

;;;;; Tracked commands

;; Killing the host client of "podman exec" does not signal the process
;; in the container.  So a tracked command (see `podman-runner-exec') is
;; stopped with one more exec.  lisp/podman-runner/podman-runner-tests.el
;; tests these functions with a stub of `podman-runner-run-sync'.

(defvar podman-runner--tracked (make-hash-table :test 'equal)
  "Table from an id to the stop command of the commands with this id.")

(defun podman-runner-track (cmd)
  "Stop the container processes of CMD when Emacs exits or its buffer dies.
Do it for each launch of CMD that the runners of podman-runner do not
do, for example Eglot and `run-python'.  Do nothing if CMD has no id.
Return CMD."
  (cl-check-type cmd podman-runner-command)
  (let ((id (podman-runner-command-id cmd))
        (stop (podman-runner-command-stop cmd)))
    (when (and id stop)
      (puthash id stop podman-runner--tracked)
      (add-hook 'kill-buffer-hook #'podman-runner--stop-on-kill-buffer)
      (add-hook 'kill-emacs-hook #'podman-runner--stop-on-kill-emacs))
    cmd))

(defun podman-runner--process-ids (process)
  "Return the tracked ids that the command of PROCESS mentions."
  (let* ((words (process-command process))
         (strings (and (listp words) (seq-filter #'stringp words)))
         (ids (podman-runner-command-ids strings)))
    (seq-filter (lambda (id) (gethash id podman-runner--tracked)) ids)))

(defun podman-runner--stop-id (id)
  "Run the stop command of the tracked ID and log it.
Never signal an error: it must not stop `kill-emacs' or `kill-buffer'."
  (let ((stop (gethash id podman-runner--tracked)))
    (when stop
      (condition-case err
          (let* ((workdir (podman-runner-command-workdir stop))
                 (entry (podman-runner--make-entry :kind "stop"
                                                   :headline id
                                                   :category :start)))
            (podman-runner--log workdir entry)
            (podman-runner-run-sync stop))
        (error
         (let ((text (error-message-string err)))
           (message "podman-runner: stop of %s failed: %s" id text)))))))

(defun podman-runner--stop-process (process)
  "Stop the container processes of the tracked ids of the live PROCESS."
  (when (process-live-p process)
    (dolist (id (podman-runner--process-ids process))
      (podman-runner--stop-id id))))

(defun podman-runner--stop-on-kill-buffer ()
  "Stop the container processes of the process of the current buffer.
It is a function of `kill-buffer-hook'."
  (let ((process (get-buffer-process (current-buffer))))
    (when process
      (podman-runner--stop-process process))))

(defun podman-runner--stop-on-kill-emacs ()
  "Stop the container processes of each live process of Emacs.
It is a function of `kill-emacs-hook'.  It runs one exec for each id, and
each exec takes about a second."
  (let ((ids nil))
    (dolist (process (process-list))
      (when (process-live-p process)
        (dolist (id (podman-runner--process-ids process))
          (unless (member id ids)
            (push id ids)))))
    (dolist (id (nreverse ids))
      (podman-runner--stop-id id))))

;;;;; Runners

(cl-defun podman-runner-dry-run (cmd &key detail)
  "Log CMD as a dry run in the events buffer of its directory.
Return the words of CMD.  DETAIL is the text of the headline, for
example the name of the stack."
  (cl-check-type cmd podman-runner-command)
  (let* ((workdir (podman-runner-command-workdir cmd))
         (line (podman-runner-command-line cmd))
         (entry (podman-runner--dry-run-entry cmd detail)))
    (message "%s" line)
    (podman-runner--log workdir entry)
    (podman-runner-command-words cmd)))

;; Model objects hold only portable data.  These tables map a run or a
;; chain to its Emacs objects.
(defvar podman-runner--processes (make-hash-table :test 'eq :weakness 'key)
  "Table from a `podman-runner-run' to a plist (:process P :output KIND).")

(defvar podman-runner--chain-buffers
  (make-hash-table :test 'eq :weakness 'key)
  "Table from a `podman-runner-chain' to the buffer of its output.")

(defvar podman-runner--step-chains (make-hash-table :test 'eq :weakness 'key)
  "Table from the run of a step to its `podman-runner-chain'.")

(defun podman-runner-run-process-of (run)
  "Return the Emacs process of RUN."
  (cl-check-type run podman-runner-run)
  (let ((record (gethash run podman-runner--processes)))
    (plist-get record :process)))

(defun podman-runner--on-run-event (run event)
  "Show the EVENT of RUN: log it, or show it in the buffer of its process."
  (let* ((cmd (podman-runner-run-command run))
         (workdir (podman-runner-command-workdir cmd))
         (record (gethash run podman-runner--processes))
         (process (plist-get record :process))
         (output (plist-get record :output)))
    (cl-case (car event)
      (:entry
       (cl-destructuring-bind (entry) (cdr event)
         (podman-runner--log workdir entry)))
      (:stderr
       (cl-destructuring-bind (text) (cdr event)
         (unless (eq output 'raw)
           (podman-runner--show process text))))
      (:status-line
       (cl-destructuring-bind (line) (cdr event)
         (podman-runner--show process line))))))

;; lisp/podman-runner/podman-runner-tests.el tests this filter.
(defun podman-runner--stderr-filter (stderr-process string)
  "Give STRING, standard error of a command, to the run of STDERR-PROCESS.
STDERR-PROCESS is the pipe process that receives the standard error."
  (let ((run (process-get stderr-process 'podman-runner-run))
        (event (list :stderr string)))
    (podman-runner-run-handle run event)))

(defun podman-runner--finish (process)
  "Give the end of PROCESS to its run.
Read the rest of its standard error first, so that the standard error of
the run is complete."
  (let* ((run (process-get process 'podman-runner-run))
         (stderr-process (process-get process 'podman-runner-stderr))
         (code (process-exit-status process))
         (signaled (eq (process-status process) 'signal)))
    ;; The pipe of the standard error is read apart from the process.
    ;; PROCESS has ended, so its standard error is already in the pipe.
    ;; A timeout of 0 reads it with no wait.
    (when (process-live-p stderr-process)
      (accept-process-output stderr-process 0)
      (delete-process stderr-process))
    (let ((event (list :ended signaled code)))
      (podman-runner-run-handle run event))))

(defun podman-runner--sentinel (process _event)
  "Sentinel of the commands: give the end of PROCESS to its run."
  (unless (process-live-p process)
    (podman-runner--finish process)))

(cl-defun podman-runner-run-process
    (cmd &key buffer (type 'pty) coding quiet (output 'comint))
  "Start CMD in BUFFER and return its `podman-runner-run'.
BUFFER is a buffer or a buffer name.  TYPE is the connection type,
`pty' or `pipe'.  CODING is the coding system of the process.  OUTPUT is
`comint' (the default) or `raw'.  `comint' shows the output in a buffer
in `comint-mode' and adds the standard error to the buffer.  `raw' only
inserts the standard output, as it comes.  In both cases the standard
error goes to a pipe process, which `podman-runner--stderr-filter' reads.
This is what `make-comint-in-buffer' cannot do.  The run keeps the
standard error.  If QUIET is non-nil, the run adds no status line to
BUFFER.  Use `podman-runner-subscribe' on the run to know its end."
  (cl-check-type cmd podman-runner-command)
  (cl-check-type buffer (or buffer string))
  (cl-check-type output (member comint raw))
  (podman-runner--require-program cmd)
  (podman-runner-track cmd)
  (let* ((workdir (podman-runner-command-workdir cmd))
         (output-buffer (get-buffer-create buffer))
         (run (podman-runner-run :command cmd :quiet quiet))
         (stderr-process (make-pipe-process
                          :name "podman-runner-stderr"
                          :noquery t
                          :filter #'podman-runner--stderr-filter))
         ;; The process starts in the directory of the command.
         (default-directory workdir)
         (words (podman-runner-command-words cmd))
         (filter (if (eq output 'raw) nil #'comint-output-filter))
         (process (condition-case err
                      (make-process
                       :name "podman-runner"
                       :buffer output-buffer
                       :command words
                       :connection-type type
                       :coding coding
                       :noquery t
                       :stderr stderr-process
                       :filter filter
                       :sentinel #'podman-runner--sentinel)
                    ;; No process uses the pipe.  Delete it, so that it
                    ;; does not stay open.
                    (error
                     (delete-process stderr-process)
                     (signal (car err) (cdr err)))))
         (record (list :process process :output output)))
    (process-put stderr-process 'podman-runner-run run)
    (process-put process 'podman-runner-run run)
    (process-put process 'podman-runner-stderr stderr-process)
    (puthash run record podman-runner--processes)
    (podman-runner-subscribe run #'podman-runner--on-run-event)
    ;; As `comint-exec' does: the output goes after the text that the
    ;; buffer already has.
    (with-current-buffer output-buffer
      (let ((mark (process-mark process)))
        (set-marker mark (point-max))))
    run))

(defun podman-runner--kill-old-process (name)
  "Ask the user to kill the process of the buffer NAME, if it has one.
Signal a `user-error' if the user does not agree."
  (let* ((buffer (get-buffer-create name))
         (old (get-buffer-process buffer)))
    (when old
      (let ((question (format "%s has a running process.  Kill it? " name)))
        (unless (yes-or-no-p question)
          (user-error "The command did not start")))
      ;; `delete-process' does not run `kill-buffer-hook'.
      (podman-runner--stop-process old)
      (delete-process old))
    buffer))

(defun podman-runner--prepare-buffer (name workdir)
  "Return the buffer NAME, empty and in `comint-mode', for a command in WORKDIR.
If a process of the buffer runs, ask the user to kill it."
  (let ((buffer (podman-runner--kill-old-process name)))
    (podman-runner--clear-buffer buffer workdir)
    buffer))

(cl-defun podman-runner-run-comint
    (cmd &key buffer detail kind (type 'pty) (display #'pop-to-buffer))
  "Start CMD in the comint buffer named BUFFER.  Return its run.
The buffer is empty before the start.  DETAIL is the text of the
headline of the log entry.  KIND is the kind of the log entry, a tag of
the caller, or nil for \"start\".  TYPE is the connection type.  DISPLAY
is a function that shows the buffer after the start, or nil."
  (cl-check-type cmd podman-runner-command)
  (cl-check-type buffer string)
  (let ((workdir (podman-runner-command-workdir cmd)))
    ;; Before the buffer is prepared: an error must not kill a process.
    (podman-runner--require-program cmd)
    (let* ((output (podman-runner--prepare-buffer buffer workdir))
           (output-name (buffer-name output))
           (entry (podman-runner--start-entry cmd output-name detail kind)))
      (podman-runner--log workdir entry)
      (let ((run (podman-runner-run-process
                  cmd :buffer output :type type)))
        (when display
          (funcall display output))
        run))))

;;;;; Launchers that take a shell string

;; `async-shell-command' and `compile' take one string for a shell.  They
;; start the process themselves, so podman-runner does not see it.
;; lisp/podman-runner/podman-runner-tests.el tests these functions with
;; stubs of the launchers.

(defun podman-runner--launch-shell-string (cmd output-name kind detail)
  "Prepare the launch of CMD by a shell-string launcher.  Return its line.
Check its program, track it and log its start with KIND and DETAIL.
OUTPUT-NAME is the name of the buffer of the launcher."
  (podman-runner--require-program cmd)
  (podman-runner-track cmd)
  (let ((workdir (podman-runner-command-workdir cmd))
        (entry (podman-runner--start-entry cmd output-name detail kind)))
    (podman-runner--log workdir entry))
  (podman-runner-command-line cmd))

(cl-defun podman-runner-async-shell-command
    (cmd &key buffer directory kind detail)
  "Run CMD with `async-shell-command' in the buffer named BUFFER.
Return the output buffer.  If BUFFER is nil, use the buffer of
`async-shell-command'.  The command runs in DIRECTORY, or in the
directory of CMD if DIRECTORY is nil.  KIND is the kind of the log
entry, a tag of the caller, or nil for \"start\".  DETAIL is the text of
the headline of the log entry.  Track CMD (see `podman-runner-track')."
  (cl-check-type cmd podman-runner-command)
  (cl-check-type buffer (or null string))
  (let* ((default-directory (or directory
                                (podman-runner-command-workdir cmd)))
         (output-name (or buffer shell-command-buffer-name-async))
         (line (podman-runner--launch-shell-string cmd output-name kind
                                                   detail)))
    (async-shell-command line buffer)
    (get-buffer output-name)))

(cl-defun podman-runner-compile (cmd &key directory kind detail)
  "Run CMD with `compile'.  Return the compilation buffer.
The command runs in DIRECTORY, or in the directory of CMD if DIRECTORY
is nil.  KIND is the kind of the log entry, a tag of the caller, or nil
for \"start\".  DETAIL is the text of the headline of the log entry.
Track CMD (see `podman-runner-track')."
  (cl-check-type cmd podman-runner-command)
  ;; `compilation-mode' finds the file names of the output relative to
  ;; this directory.
  (let* ((default-directory (or directory
                                (podman-runner-command-workdir cmd)))
         ;; `compile' names its buffer only when it starts.  It calls
         ;; `compilation-start' in this buffer with these arguments, so
         ;; the name is the same.  lisp/podman-runner/podman-runner-tests.el
         ;; tests the name in the start entry.
         (output-name (compilation-buffer-name "compilation"
                                               'compilation-mode nil))
         (line (podman-runner--launch-shell-string cmd output-name
                                                   kind detail)))
    (compile line)))

;;;;; Steps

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

(defun podman-runner--on-step-run-event (run event)
  "Give the end of the run of a step, RUN, to its chain.
EVENT is an event of RUN."
  (pcase event
    (`(:ended ,status)
     (let ((chain (gethash run podman-runner--step-chains))
           (chain-event (list :exited status)))
       (podman-runner-chain-handle chain chain-event)))))

(defun podman-runner--start-step (chain step)
  "Start the process of STEP of CHAIN.
Do nothing if the buffer of CHAIN is dead."
  (let ((buffer (gethash chain podman-runner--chain-buffers)))
    (when (buffer-live-p buffer)
      ;; Before the process: the header goes before the process mark, so
      ;; the output of the step comes after it.
      (podman-runner-chain-handle chain '(:started))
      (let* ((command (podman-runner-step-command step))
             (stdin-file (podman-runner-step-stdin-file step))
             (coding (and stdin-file '(utf-8-unix . no-conversion)))
             (run (podman-runner-run-process
                   command :buffer buffer :type 'pipe :coding coding)))
        (puthash run chain podman-runner--step-chains)
        (podman-runner-subscribe run #'podman-runner--on-step-run-event)
        (when stdin-file
          (let ((process (podman-runner-run-process-of run)))
            (podman-runner--send-chunk process stdin-file 0)))))))

(defun podman-runner--run-step (chain step delay)
  "Runner of a chain: start STEP of CHAIN after DELAY seconds."
  (if (> delay 0)
      (run-at-time delay nil #'podman-runner--start-step chain step)
    (podman-runner--start-step chain step)))

(defun podman-runner--on-chain-event (chain event)
  "Show the EVENT of CHAIN: log it and write in its buffer."
  (let* ((buffer (gethash chain podman-runner--chain-buffers))
         (step (podman-runner-chain-current-step chain))
         (command (podman-runner-step-command step))
         (workdir (podman-runner-command-workdir command)))
    (cl-case (car event)
      (:step
       (when (buffer-live-p buffer)
         (let* ((kind (nth 1 event))
                (headline (nth 2 event))
                (command-line (nth 3 event))
                (entry (podman-runner--make-entry :kind kind
                                                  :headline headline
                                                  :body command-line
                                                  :category :start)))
           (podman-runner--log workdir entry)
           (podman-runner--insert-step-header buffer kind headline))))
      (:entry
       (cl-destructuring-bind (entry) (cdr event)
         (podman-runner--log workdir entry)))
      ((:done :failed) (podman-runner--report-chain-end buffer event)))))

(cl-defun podman-runner-run-steps (steps &key buffer label)
  "Run STEPS in order in the comint buffer named BUFFER.
Each step is a `podman-runner-step'.  The buffer starts in the directory
of the first command.  Stop at the first step that fails.  LABEL names
the chain in the end message, for example \"Restore\".  Return the
`podman-runner-chain'."
  (cl-check-type buffer string)
  (cl-check-type label string)
  (dolist (step steps)
    (cl-check-type step podman-runner-step)
    (let ((command (podman-runner-step-command step)))
      (podman-runner--require-program command)))
  (let* ((first-step (car steps))
         (first-command (podman-runner-step-command first-step))
         (workdir (podman-runner-command-workdir first-command))
         (output (podman-runner--prepare-buffer buffer workdir))
         (chain (podman-runner-chain :steps steps :label label
                                     :runner #'podman-runner--run-step)))
    (podman-runner-subscribe chain #'podman-runner--on-chain-event)
    (puthash chain output podman-runner--chain-buffers)
    (podman-runner-chain-start chain)
    (pop-to-buffer output)
    chain))

;;;;; TRAMP shell

(cl-defun podman-runner-tramp-shell (container &key directory buffer)
  "Open a shell in CONTAINER through TRAMP, at DIRECTORY.
Use the buffer named BUFFER.  If the buffer has a live shell, switch to
it."
  (cl-check-type container string)
  (cl-check-type directory string)
  (cl-check-type buffer string)
  (let* ((remote (podman-runner--tramp-directory container directory))
         (shell-buffer (get-buffer-create buffer)))
    ;; `shell' starts the shell in the default-directory of the buffer.
    (unless (comint-check-proc shell-buffer)
      (with-current-buffer shell-buffer
        (setq default-directory remote)))
    ;; With a program, `shell' does not ask for the remote shell.
    (shell shell-buffer "/bin/bash")))

(provide 'podman-runner)

;;; podman-runner.el ends here
