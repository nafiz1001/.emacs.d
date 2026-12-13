;;; podman-runner-tests.el --- Tests for podman-runner.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/podman-runner -l lisp/podman-runner/podman-runner-tests.el -f ert-run-tests-batch-and-exit
;;
;; The Model tests use no buffer and no process.  The Controller tests
;; run sh, so that they need no podman.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'podman-runner)

(defun podman-runner-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*podman-runner events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun podman-runner-tests--events-text (name)
  "Return the text of the events buffer for the directory NAME."
  (let* ((buffer-name (format "*podman-runner events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro podman-runner-tests--with-events (&rest body)
  "Run BODY with no events buffers before and after it."
  (declare (indent 0))
  `(progn
     (podman-runner-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (podman-runner-tests--kill-events-buffers)))))

(defun podman-runner-tests--stub-ps (names stderr-text calls)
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

(defmacro podman-runner-tests--with-ps (names stderr-text calls &rest body)
  "Run BODY with `call-process' stubbed as in `podman-runner-tests--stub-ps'."
  (declare (indent 3))
  `(let ((stub (podman-runner-tests--stub-ps ,names ,stderr-text ,calls)))
     (cl-letf (((symbol-function 'call-process) stub)
               ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
       ,@body)))

(defun podman-runner-tests--sh-program (_cmd)
  "Return \"sh\", the program of each command in the process tests."
  "sh")

;; The process tests run sh, so that they need no podman.  The filter
;; and the sentinel read the program while the test waits, so BODY must
;; include the wait.
(defmacro podman-runner-tests--with-sh (&rest body)
  "Run BODY where the program of each command is sh."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'podman-runner-command-program)
              #'podman-runner-tests--sh-program))
     ,@body))

(defun podman-runner-tests--sh (workdir &rest args)
  "Return a command that runs \"sh ARGS\" in WORKDIR.
Use it in `podman-runner-tests--with-sh'."
  (podman-runner--make-podman-command :args args :workdir workdir))

(defun podman-runner-tests--stack (&optional workdir)
  "Return a stack in WORKDIR (default /srv/freezeman/) with one file."
  (podman-runner-stack :workdir (or workdir "/srv/freezeman/")
                       :files '("c.yaml") :project "freezeman"))

(defvar podman-runner-tests--recorded nil
  "Events that `podman-runner-tests--record' got, newest first.")

(defun podman-runner-tests--record (_object event)
  "Subscriber that saves EVENT in `podman-runner-tests--recorded'."
  (push event podman-runner-tests--recorded))

(defun podman-runner-tests--recorded-events ()
  "Return the saved events, oldest first."
  (reverse podman-runner-tests--recorded))

(defun podman-runner-tests--event-names ()
  "Return the first element of each saved event, oldest first."
  (mapcar #'car (podman-runner-tests--recorded-events)))

(defun podman-runner-tests--entry-kinds ()
  "Return the kinds of the saved `:entry' events, oldest first."
  (let ((kinds nil))
    (dolist (event (podman-runner-tests--recorded-events))
      (when (eq (car event) :entry)
        (push (podman-runner-entry-kind (nth 1 event)) kinds)))
    (nreverse kinds)))

;;;; Model: commands

(ert-deftest podman-runner-tests-command-words ()
  "Words and strings are made from the parts of a command."
  (let* ((compose (podman-runner--make-compose-command
                   :files '("/a b/x.yaml" "/c.yaml")
                   :args '("exec" "db" "sh" "-c" "ls -l") :workdir "/x/"))
         (volume (podman-runner--make-podman-command
                  :args '("volume" "rm" "x") :workdir "/x/")))
    (should (equal (podman-runner-command-words compose)
                   '("podman-compose" "-f" "/a b/x.yaml" "-f" "/c.yaml"
                     "exec" "db" "sh" "-c" "ls -l")))
    (should (equal (podman-runner-command-line compose)
                   (concat "podman-compose -f /a\\ b/x.yaml -f /c.yaml"
                           " exec db sh -c ls\\ -l")))
    (should (equal (podman-runner--headline compose)
                   "podman-compose exec db sh -c ls\\ -l"))
    (should (equal (podman-runner-command-line volume)
                   "podman volume rm x"))
    (should (equal (podman-runner--headline volume)
                   "podman volume rm x"))
    (should (equal (podman-runner-subcommand compose) "exec db"))
    (should (equal (podman-runner-subcommand volume) "volume rm"))))

(ert-deftest podman-runner-tests-command-types ()
  "Each command type gives its program and its file arguments."
  (let ((compose (podman-runner--make-compose-command
                  :files '("/a.yaml" "/b.yaml") :args '("up") :workdir "/x/"))
        (podman (podman-runner--make-podman-command
                 :args '("ps") :workdir "/x/"))
        (sh (podman-runner-tests--sh "/x/" "-c" "true")))
    (should (equal (podman-runner-command-program compose) "podman-compose"))
    (should (equal (podman-runner-command-program podman) "podman"))
    (should (equal (podman-runner-command-file-args compose)
                   '("-f" "/a.yaml" "-f" "/b.yaml")))
    (should-not (podman-runner-command-file-args podman))
    (podman-runner-tests--with-sh
      (should (equal (podman-runner-command-words sh)
                     '("sh" "-c" "true"))))))

(ert-deftest podman-runner-tests-command-type-unknown ()
  "A value that is not a command subtype has no program and no files."
  (should-error (podman-runner-command-program "podman"))
  (should-error (podman-runner-command-file-args nil)))

(ert-deftest podman-runner-tests-subcommand-options ()
  "The subcommand stops at the first option, and has at most two words."
  (let ((cmd (podman-runner--make-podman-command
              :args '("ps" "-a" "--format" "x") :workdir "/x/"))
        (long (podman-runner--make-podman-command
               :args '("a" "b" "c") :workdir "/x/"))
        (none (podman-runner--make-podman-command
               :args '("-v") :workdir "/x/")))
    (should (equal (podman-runner-subcommand cmd) "ps"))
    (should (equal (podman-runner-subcommand long) "a b"))
    (should (equal (podman-runner-subcommand none) ""))))

(ert-deftest podman-runner-tests-stack-files ()
  "A relative file is relative to the working directory."
  (let ((stack (podman-runner-stack :workdir "/srv/x"
                                    :files '("a.yaml" "/opt/b.yaml")
                                    :project "x")))
    (should (equal (podman-runner-stack-workdir stack) "/srv/x/"))
    (should (equal (podman-runner-stack-files stack)
                   '("/srv/x/a.yaml" "/opt/b.yaml")))
    (should (equal (podman-runner-stack-project stack) "x"))))

(ert-deftest podman-runner-tests-builders ()
  "The builders return commands in the working directory and run nothing."
  (let* ((stack (podman-runner-stack :workdir "/srv/x/"
                                     :files '("a.yaml" "/opt/b.yaml")))
         (compose (podman-runner-compose stack "up" "-d" "db"))
         (podman (podman-runner-podman stack "images")))
    (should (podman-runner-compose-command-p compose))
    (should (podman-runner-podman-command-p podman))
    (should-not (podman-runner-compose-command-p podman))
    (should (podman-runner-command-p compose))
    (should (podman-runner-command-p podman))
    ;; Only the subtypes are made.
    (should-not (fboundp 'make-podman-runner-command))
    (should (equal (podman-runner-command-words compose)
                   '("podman-compose" "-f" "/srv/x/a.yaml" "-f" "/opt/b.yaml"
                     "up" "-d" "db")))
    (should (equal (podman-runner-command-workdir compose) "/srv/x/"))
    (should (equal (podman-runner-command-words podman) '("podman" "images")))
    (should (equal (podman-runner-command-workdir podman) "/srv/x/"))))

(ert-deftest podman-runner-tests-exec ()
  ":tty nil adds -T.  :container-workdir adds --workdir before the service."
  (let* ((stack (podman-runner-stack :workdir "/srv/x/" :files '("a.yaml")))
         (head '("podman-compose" "-f" "/srv/x/a.yaml" "exec")))
    (should (equal (podman-runner-command-words
                    (podman-runner-exec stack :service "dev"
                                        :command '("bash")))
                   (append head '("dev" "bash"))))
    (should (equal (podman-runner-command-words
                    (podman-runner-exec stack :service "dev" :tty nil
                                        :command '("ls" "-l")))
                   (append head '("-T" "dev" "ls" "-l"))))
    (should (equal (podman-runner-command-words
                    (podman-runner-exec stack :service "dev" :tty nil
                                        :container-workdir "/app"
                                        :command '("eslint_d")))
                   (append head '("-T" "--workdir" "/app" "dev" "eslint_d"))))))

(ert-deftest podman-runner-tests-lookup-commands ()
  "The lookup builders make the commands that the lookups run."
  (let ((stack (podman-runner-stack :workdir "/srv/x/" :files '("c.yaml")
                                    :project "proj")))
    (should (equal (podman-runner-command-words
                    (podman-runner-containers-command stack))
                   '("podman" "ps" "--format" "{{.Names}}" "--filter"
                     "label=io.podman.compose.project=proj")))
    (should (equal (podman-runner-command-words
                    (podman-runner-containers-command stack :all t))
                   '("podman" "ps" "-a" "--format" "{{.Names}}" "--filter"
                     "label=io.podman.compose.project=proj")))
    (should (equal (podman-runner-command-words
                    (podman-runner-service-container-command stack "dev"))
                   '("podman" "ps" "--format" "{{.Names}}"
                     "--filter" "label=io.podman.compose.project=proj"
                     "--filter" "label=com.docker.compose.service=dev")))
    (should (equal (podman-runner-command-words
                    (podman-runner-state-command stack))
                   '("podman-compose" "-f" "/srv/x/c.yaml" "ps" "--format"
                     "{{.State}},{{.Labels}},")))
    (should (equal (podman-runner-command-words
                    (podman-runner-up-command stack))
                   '("podman-compose" "-f" "/srv/x/c.yaml" "up" "-d"
                     "--no-recreate")))
    (should-error (podman-runner-containers-command
                   (podman-runner-stack :workdir "/srv/x/"))
                  :type 'wrong-type-argument)))

(ert-deftest podman-runner-tests-parse-names ()
  "One name for each non-empty line."
  (should (equal (podman-runner-parse-names "a\n\nb\n") '("a" "b")))
  (should-not (podman-runner-parse-names "")))

(ert-deftest podman-runner-tests-service-running-p ()
  "A running container with the label of the service, as a whole field."
  (dolist (case '(("running,a=1,com.docker.compose.service=web,b=2,\n" . t)
                  ("running,com.docker.compose.service=web,\n" . t)
                  ("exited,com.docker.compose.service=web,\n" . nil)
                  ("running,com.docker.compose.service=webx,\n" . nil)
                  ("running,xcom.docker.compose.service=web,\n" . nil)
                  ("running,a=1,com.docker.compose.service=web\n" . nil)
                  ("exited,a=1,\nrunning,com.docker.compose.service=web,\n"
                   . t)
                  ("running,a=1,\n" . nil)
                  ("" . nil)))
    (should (eq (podman-runner-service-running-p (car case) "web")
                (cdr case)))))

(ert-deftest podman-runner-tests-tramp-directory ()
  (should (equal (podman-runner--tramp-directory "proj_dev_1" "/srv/x/")
                 "/podman:proj_dev_1:/srv/x/")))

(ert-deftest podman-runner-tests-step-and-result ()
  "A step needs a command.  A result is ok if its status is 0."
  (let* ((stack (podman-runner-tests--stack))
         (command (podman-runner-podman stack "images"))
         (step (podman-runner-step :command command :stdin-file "f"
                                   :retry 3 :retry-delay 2)))
    (should (eq (podman-runner-step-command step) command))
    (should (equal (podman-runner-step-stdin-file step) "f"))
    (should (= (podman-runner-step-retry step) 3))
    (should (= (podman-runner-step-retry-delay step) 2))
    (should-error (podman-runner-step :command stack)
                  :type 'wrong-type-argument))
  (should (podman-runner-result-ok-p
           (podman-runner--make-result :status 0)))
  (should-not (podman-runner-result-ok-p
               (podman-runner--make-result :status 1)))
  (should-not (podman-runner-result-ok-p
               (podman-runner--make-result :status nil))))

(ert-deftest podman-runner-tests-wrong-type ()
  "A function that needs a stack or a command rejects another argument."
  (let ((stack (podman-runner-tests--stack))
        (command (podman-runner--make-podman-command :args '("images")
                                                     :workdir "/x/")))
    (should-error (podman-runner-run-sync stack)
                  :type 'wrong-type-argument)
    (should-error (podman-runner-run-sync '("podman" "images"))
                  :type 'wrong-type-argument)
    (should-error (podman-runner-dry-run stack) :type 'wrong-type-argument)
    (should-error (podman-runner-run-comint stack :buffer "x")
                  :type 'wrong-type-argument)
    (should-error (podman-runner-run-process stack :buffer "x")
                  :type 'wrong-type-argument)
    (should-error (podman-runner-subcommand '("podman")) :type 'wrong-type-argument)
    (should-error (podman-runner-compose command "up") :type 'wrong-type-argument)
    (should-error (podman-runner-ensure-service command "web")
                  :type 'wrong-type-argument)
    (should-error (podman-runner-service-container command "web")
                  :type 'wrong-type-argument)
    (should-error (podman-runner-run-steps (list stack)
                                           :buffer "x" :label "Test")
                  :type 'wrong-type-argument)
    (should-error (podman-runner-run-steps
                   (list (list :command command)) :buffer "x" :label "Test")
                  :type 'wrong-type-argument)))

;;;; Model: entries

(ert-deftest podman-runner-tests-sync-entries ()
  "The sync entry comes first.  An empty standard error makes no entry."
  (let* ((stack (podman-runner-tests--stack))
         (command (podman-runner-podman stack "ps"))
         (entries (podman-runner--sync-entries command 0 "out\n" "bad\n"))
         (plain (podman-runner--sync-entries command 3 "" "")))
    (should (= (length entries) 2))
    (should (equal (podman-runner-entry-kind (nth 0 entries)) "sync"))
    (should (equal (podman-runner-entry-headline (nth 0 entries))
                   "podman ps (exit 0)"))
    (should (equal (podman-runner-entry-body (nth 0 entries)) "out\n"))
    (should (equal (podman-runner-entry-kind (nth 1 entries)) "stderr"))
    (should (equal (podman-runner-entry-headline (nth 1 entries))
                   "podman ps"))
    (should (equal (podman-runner-entry-body (nth 1 entries)) "bad\n"))
    (should (= (length plain) 1))
    (should (equal (podman-runner-entry-headline (car plain))
                   "podman ps (exit 3)"))
    (should (eq (podman-runner-entry-category (nth 0 entries)) :success))
    (should (eq (podman-runner-entry-category (nth 1 entries)) :failure))
    (should (eq (podman-runner-entry-category (car plain)) :failure))))

(ert-deftest podman-runner-tests-start-and-dry-run-entries ()
  (let* ((stack (podman-runner-tests--stack))
         (command (podman-runner-podman stack "images"))
         (start (podman-runner--start-entry command "*out*" "(dev)"))
         (bare (podman-runner--start-entry command "*out*" nil))
         (tagged (podman-runner--start-entry command "*out*" nil "pytest"))
         (dry (podman-runner--dry-run-entry command " (dev) "))
         (live-start (podman-runner--live-start-entry command))
         (live-end (podman-runner--live-end-entry command 1)))
    (should (equal (podman-runner-entry-kind start) "start"))
    (should (equal (podman-runner-entry-headline start)
                   "(dev) /srv/freezeman/"))
    (should (equal (podman-runner-entry-body start)
                   "podman images\nOutput in #<buffer *out*>\n"))
    (should (equal (podman-runner-entry-headline bare) "/srv/freezeman/"))
    (should (equal (podman-runner-entry-kind tagged) "pytest"))
    (should (equal (podman-runner-entry-kind dry) "dry run"))
    (should (equal (podman-runner-entry-headline dry) "(dev)"))
    (should (equal (podman-runner-entry-body dry) "podman images"))
    (should (equal (podman-runner-entry-kind live-start) "start"))
    (should (equal (podman-runner-entry-headline live-start)
                   "podman images"))
    (should-not (podman-runner-entry-body live-start))
    (should (equal (podman-runner-entry-kind live-end) "sync"))
    (should (equal (podman-runner-entry-headline live-end)
                   "podman images (exit 1)"))
    (should (equal (podman-runner-entry-output-name start) "*out*"))
    (should-not (podman-runner-entry-output-name dry))
    (should (eq (podman-runner-entry-category start) :start))
    (should (eq (podman-runner-entry-category tagged) :start))
    (should (eq (podman-runner-entry-category dry) :note))
    (should (eq (podman-runner-entry-category live-start) :start))
    (should (eq (podman-runner-entry-category live-end) :failure))
    (let ((live-success (podman-runner--live-end-entry command 0)))
      (should (eq (podman-runner-entry-category live-success) :success)))))

;; The host function must give the same text as `prin1' of a live buffer.
(ert-deftest podman-runner-tests-buffer-repr ()
  (let ((buffer (generate-new-buffer "*podman-runner repr*")))
    (unwind-protect
        (let* ((name (buffer-name buffer))
               (repr (podman-runner--buffer-repr name)))
          (should (equal repr (prin1-to-string buffer))))
      (kill-buffer buffer))))

;;;; Model: runs

(defun podman-runner-tests--subscriber-a (_object _event)
  "Subscriber that saves the symbol a."
  (push 'a podman-runner-tests--recorded))

(defun podman-runner-tests--subscriber-b (_object _event)
  "Subscriber that saves the symbol b."
  (push 'b podman-runner-tests--recorded))

(ert-deftest podman-runner-tests-subscribe-order ()
  "A run calls its subscribers in the order of their subscription."
  (let* ((stack (podman-runner-tests--stack))
         (command (podman-runner-podman stack "images"))
         (run (podman-runner-run :command command))
         (podman-runner-tests--recorded nil))
    (podman-runner-subscribe run #'podman-runner-tests--subscriber-a)
    (podman-runner-subscribe run #'podman-runner-tests--subscriber-b)
    (podman-runner-run-handle run '(:stderr "x"))
    ;; Two events, each to two subscribers.
    (should (equal (reverse podman-runner-tests--recorded)
                   '(a b a b)))))

(defun podman-runner-tests--run-with-recorder (&optional quiet)
  "Return a new run of a podman command that saves its events.
If QUIET is non-nil, the run is quiet."
  (let* ((stack (podman-runner-tests--stack))
         (command (podman-runner-podman stack "images"))
         (run (podman-runner-run :command command :quiet quiet)))
    (setq podman-runner-tests--recorded nil)
    (podman-runner-subscribe run #'podman-runner-tests--record)
    run))

(ert-deftest podman-runner-tests-run-stderr ()
  "The standard error adds up in the run, and each piece is an entry."
  (let ((run (podman-runner-tests--run-with-recorder t)))
    (podman-runner-run-handle run '(:stderr "a\n"))
    (podman-runner-run-handle run '(:stderr "b\n"))
    (should (equal (podman-runner-run-stderr run) "a\nb\n"))
    (should (equal (podman-runner-tests--event-names)
                   '(:entry :stderr :entry :stderr)))
    (let ((entry (nth 1 (nth 0 (podman-runner-tests--recorded-events)))))
      (should (equal (podman-runner-entry-kind entry) "stderr"))
      (should (equal (podman-runner-entry-headline entry) "podman images"))
      (should (equal (podman-runner-entry-body entry) "a\n"))
      (should (eq (podman-runner-entry-category entry) :failure)))))

(defun podman-runner-tests--entry-categories ()
  "Return the categories of the saved `:entry' events, oldest first."
  (let ((categories nil))
    (dolist (event (podman-runner-tests--recorded-events))
      (when (eq (car event) :entry)
        (push (podman-runner-entry-category (nth 1 event)) categories)))
    (nreverse categories)))

(ert-deftest podman-runner-tests-run-ended-category ()
  "Exit 0 is a success.  Another exit status or a signal is a failure."
  (pcase-dolist (`(,signaled ,code ,category) '((nil 0 :success)
                                                (nil 2 :failure)
                                                (t 15 :failure)))
    (let ((run (podman-runner-tests--run-with-recorder)))
      (podman-runner-run-handle run (list :ended signaled code))
      (should (equal (podman-runner-tests--entry-categories)
                     (list category))))))

(ert-deftest podman-runner-tests-run-ended ()
  "A run that is not quiet logs its end, adds a status line and ends last."
  (let ((run (podman-runner-tests--run-with-recorder)))
    (podman-runner-run-handle run '(:ended nil 0))
    (should (equal (podman-runner-tests--event-names)
                   '(:entry :status-line :ended)))
    (should (equal (podman-runner-tests--entry-kinds) '("exit 0")))
    (should (equal (nth 1 (nth 1 (podman-runner-tests--recorded-events)))
                   "\nProcess finished: podman images [exit 0]\n"))
    (should (equal (nth 2 (podman-runner-tests--recorded-events))
                   '(:ended 0)))
    (should (eq (podman-runner-run-state run) :exited))
    (should (eql (podman-runner-run-code run) 0))))

(ert-deftest podman-runner-tests-run-ended-quiet ()
  "A quiet run logs only an exit status other than 0 and 1."
  (pcase-dolist (`(,code . ,names) '((0 . (:ended))
                                     (1 . (:ended))
                                     (2 . (:entry :ended))))
    (let ((run (podman-runner-tests--run-with-recorder t)))
      (podman-runner-run-handle run (list :ended nil code))
      (should (equal (podman-runner-tests--event-names) names))
      (should (equal (car (last (podman-runner-tests--recorded-events)))
                     (list :ended code))))))

(ert-deftest podman-runner-tests-run-signaled ()
  "A signal gives the status nil.  A quiet run does not log it."
  (let ((run (podman-runner-tests--run-with-recorder t)))
    (podman-runner-run-handle run '(:ended t 15))
    (should (equal (podman-runner-tests--event-names) '(:ended)))
    (should (equal (car (podman-runner-tests--recorded-events))
                   '(:ended nil)))
    (should (eq (podman-runner-run-state run) :signaled))
    (should (eql (podman-runner-run-code run) 15)))
  (let ((run (podman-runner-tests--run-with-recorder)))
    (podman-runner-run-handle run '(:ended t 15))
    (should (equal (podman-runner-tests--entry-kinds) '("signal 15")))
    (should (equal (podman-runner-tests--event-names)
                   '(:entry :status-line :ended)))))

(ert-deftest podman-runner-tests-run-ended-once ()
  "A second end event changes nothing."
  (let ((run (podman-runner-tests--run-with-recorder t)))
    (podman-runner-run-handle run '(:ended nil 0))
    (podman-runner-run-handle run '(:ended nil 5))
    (should (equal (podman-runner-tests--event-names) '(:ended)))
    (should (eql (podman-runner-run-code run) 0))))

;;;; Model: chains

(defvar podman-runner-tests--statuses nil
  "Exit statuses that `podman-runner-tests--instant-runner' gives, in order.")

(defvar podman-runner-tests--delays nil
  "Delays that `podman-runner-tests--instant-runner' got, newest first.")

(defun podman-runner-tests--instant-runner (chain _step delay)
  "Runner of a chain that ends the step at once with the next status."
  (push delay podman-runner-tests--delays)
  (podman-runner-chain-handle chain '(:started))
  (let* ((status (pop podman-runner-tests--statuses))
         (event (list :exited status)))
    (podman-runner-chain-handle chain event)))

(defun podman-runner-tests--waiting-runner (_chain _step delay)
  "Runner of a chain that saves DELAY and starts nothing, as a timer waits."
  (push delay podman-runner-tests--delays))

(defun podman-runner-tests--chain (steps)
  "Return a chain of STEPS with the instant runner and a recording subscriber."
  (let ((chain (podman-runner-chain
                :steps steps :label "Test"
                :runner #'podman-runner-tests--instant-runner)))
    (setq podman-runner-tests--recorded nil
          podman-runner-tests--delays nil)
    (podman-runner-subscribe chain #'podman-runner-tests--record)
    chain))

(defun podman-runner-tests--steps (count &rest keys)
  "Return COUNT steps of podman commands.  KEYS are for the last step."
  (let ((stack (podman-runner-tests--stack))
        (steps nil))
    (dotimes (index count)
      (let ((command (podman-runner-podman stack "step"
                                           (number-to-string index))))
        (push (if (= index (1- count))
                  (apply #'podman-runner-step :command command keys)
                (podman-runner-step :command command))
              steps)))
    (nreverse steps)))

(defun podman-runner-tests--step-kinds ()
  "Return the kinds of the saved `:step' events, oldest first."
  (let ((kinds nil))
    (dolist (event (podman-runner-tests--recorded-events))
      (when (eq (car event) :step)
        (push (nth 1 event) kinds)))
    (nreverse kinds)))

(ert-deftest podman-runner-tests-chain-passes ()
  "All steps pass: one :step for each, then :done."
  (let* ((chain (podman-runner-tests--chain (podman-runner-tests--steps 3)))
         (podman-runner-tests--statuses '(0 0 0)))
    (podman-runner-chain-start chain)
    (should (equal (podman-runner-tests--step-kinds)
                   '("step 1/3" "step 2/3" "step 3/3")))
    (should (equal (car (last (podman-runner-tests--recorded-events)))
                   '(:done "Test")))
    (should (eq (podman-runner-chain-state chain) :done))
    (should (equal podman-runner-tests--delays '(0 0 0)))
    (let ((first (nth 0 (podman-runner-tests--recorded-events))))
      (should (equal (nth 2 first) "podman step 0"))
      (should (equal (nth 3 first) "podman step 0\n")))))

(ert-deftest podman-runner-tests-chain-retry-then-pass ()
  "A step with :retry runs again, after :retry-delay, until it passes."
  (let* ((steps (podman-runner-tests--steps 1 :retry 3 :retry-delay 2))
         (chain (podman-runner-tests--chain steps))
         (podman-runner-tests--statuses '(1 1 0)))
    (podman-runner-chain-start chain)
    (should (equal (podman-runner-tests--step-kinds)
                   '("step 1/1" "retry 2/3" "retry 3/3")))
    (should (equal (reverse podman-runner-tests--delays) '(0 2 2)))
    (should (eq (podman-runner-chain-state chain) :done))))

(ert-deftest podman-runner-tests-chain-retry-limit ()
  "The chain fails if the last try fails."
  (let* ((steps (podman-runner-tests--steps 1 :retry 2))
         (chain (podman-runner-tests--chain steps))
         (podman-runner-tests--statuses '(1 1)))
    (podman-runner-chain-start chain)
    (should (equal (podman-runner-tests--step-kinds)
                   '("step 1/1" "retry 2/2")))
    (should (equal (reverse podman-runner-tests--delays) '(0 0)))
    (should (equal (podman-runner-tests--entry-kinds) '("steps failed")))
    (should (equal (car (last (podman-runner-tests--recorded-events)))
                   '(:failed "Test" 1 1)))
    (should (eq (podman-runner-chain-state chain) :failed))))

(ert-deftest podman-runner-tests-chain-step-fails ()
  "A step with no :retry that fails stops the chain."
  (let* ((chain (podman-runner-tests--chain (podman-runner-tests--steps 3)))
         (podman-runner-tests--statuses '(0 3 0)))
    (podman-runner-chain-start chain)
    (should (equal (podman-runner-tests--step-kinds)
                   '("step 1/3" "step 2/3")))
    (let ((entry (nth 1 (nth 2 (podman-runner-tests--recorded-events)))))
      (should (equal (podman-runner-entry-kind entry) "steps failed"))
      (should (equal (podman-runner-entry-headline entry) "step 2/3")))
    (should (equal (car (last (podman-runner-tests--recorded-events)))
                   '(:failed "Test" 2 3)))
    (should (equal podman-runner-tests--statuses '(0)))
    (should (eq (podman-runner-chain-state chain) :failed))))

(ert-deftest podman-runner-tests-chain-signal ()
  "A step that a signal ended has the status nil and fails."
  (let* ((chain (podman-runner-tests--chain (podman-runner-tests--steps 2)))
         (podman-runner-tests--statuses '(nil)))
    (podman-runner-chain-start chain)
    (should (eq (podman-runner-chain-state chain) :failed))
    (should (equal (podman-runner-tests--step-kinds) '("step 1/2")))))

(ert-deftest podman-runner-tests-chain-retry-announced-at-start ()
  "A retry has no :step event until the runner tells its start."
  (let* ((steps (podman-runner-tests--steps 1 :retry 3 :retry-delay 2))
         (chain (podman-runner-tests--chain steps)))
    (setf (podman-runner-chain-runner chain)
          #'podman-runner-tests--waiting-runner)
    (podman-runner-chain-start chain)
    (should (null (podman-runner-tests--step-kinds)))
    (podman-runner-chain-handle chain '(:started))
    (podman-runner-chain-handle chain '(:exited 1))
    (should (equal (podman-runner-tests--step-kinds) '("step 1/1")))
    (should (equal podman-runner-tests--delays '(2 0)))
    (podman-runner-chain-handle chain '(:started))
    (should (equal (podman-runner-tests--step-kinds)
                   '("step 1/1" "retry 2/3")))))

(ert-deftest podman-runner-tests-chain-needs-steps ()
  (should-error (podman-runner-chain :steps nil :label "x")
                :type 'wrong-type-argument)
  (should-error (podman-runner-chain :steps '(a) :label "x")
                :type 'wrong-type-argument))

;;;; Controller: synchronous lookups

(ert-deftest podman-runner-tests-sync-stderr ()
  "A lookup logs its standard error and deletes the temporary file."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-runner-tests--with-ps '("a_db_1") "Error: boom\n" calls
        (should (equal (podman-runner-project-containers
                        (podman-runner-tests--stack))
                       '("a_db_1")))
        (should-not (file-exists-p (car calls)))
        (let ((events (podman-runner-tests--events-text "freezeman")))
          (should (string-match-p "^\\[sync\\] [0-9:.]+ podman ps .*(exit 0)\na_db_1\n"
                                  events))
          (should (string-match-p "^\\[stderr\\] [0-9:.]+ podman ps .*\nError: boom\n"
                                  events)))))))

(ert-deftest podman-runner-tests-sync-no-stderr ()
  "An empty standard error makes no [stderr] entry."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-runner-tests--with-ps '("a_db_1") "" calls
        (podman-runner-project-containers (podman-runner-tests--stack))
        (let ((events (podman-runner-tests--events-text "freezeman")))
          (should-not (string-match-p "\\[stderr\\]" events)))))))

(ert-deftest podman-runner-tests-sync-result ()
  "The result has the status, the output and the standard error."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil))
          (command (podman-runner-podman (podman-runner-tests--stack) "ps")))
      (podman-runner-tests--with-ps '("a") "warn\n" calls
        (let ((result (podman-runner-run-sync command)))
          (should (podman-runner-result-p result))
          (should (eql (podman-runner-result-status result) 0))
          (should (equal (podman-runner-result-output result) "a\n"))
          (should (equal (podman-runner-result-stderr result) "warn\n"))
          (should (podman-runner-result-ok-p result)))))))

(ert-deftest podman-runner-tests-project-containers-all ()
  "ALL adds -a, and the label has the project."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil))
          (stack (podman-runner-stack :workdir "/srv/x/" :project "proj")))
      (podman-runner-tests--with-ps '("a_db_1") "" calls
        (podman-runner-project-containers stack :all t)
        (should (equal (cdr calls)
                       '("ps" "-a" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=proj")))))))

(ert-deftest podman-runner-tests-services ()
  "podman-compose config --services gives the names, one on each line."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil))
          (stack (podman-runner-tests--stack)))
      (podman-runner-tests--with-ps '("db" "dev") "" calls
        (should (equal (podman-runner-services stack) '("db" "dev")))
        (should (equal (cdr calls)
                       '("-f" "/srv/freezeman/c.yaml"
                         "config" "--services")))))))

(defun podman-runner-tests--fail-process (&rest _args)
  "Stub of `call-process' that exits with status 1."
  1)

(ert-deftest podman-runner-tests-services-fail ()
  "A failed podman-compose config is a `user-error'."
  (podman-runner-tests--with-events
    (let ((stack (podman-runner-tests--stack)))
      (cl-letf (((symbol-function 'call-process)
                 #'podman-runner-tests--fail-process)
                ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
        (should-error (podman-runner-services stack) :type 'user-error)))))

(ert-deftest podman-runner-tests-service-container ()
  "The name comes from the labels of the project and of the service."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil))
          (stack (podman-runner-tests--stack)))
      (podman-runner-tests--with-ps '("freezeman_dev_1") "" calls
        (should (equal (podman-runner-service-container stack "dev")
                       "freezeman_dev_1"))
        (should (member "label=io.podman.compose.project=freezeman" (cdr calls)))
        (should (member "label=com.docker.compose.service=dev" (cdr calls)))))
    (let ((calls (cons nil nil))
          (stack (podman-runner-tests--stack)))
      (podman-runner-tests--with-ps nil "" calls
        (should-error (podman-runner-service-container stack "dev")
                      :type 'user-error)))))

(ert-deftest podman-runner-tests-ensure-service ()
  "A running service needs no \"up\".  Else \"up\" starts only that service."
  (let ((stack (podman-runner-stack :workdir "/srv/x/" :files '("c.yaml")))
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (dolist (case '(("running,a=1,com.docker.compose.service=web,b=2,\n" . nil)
                    ("running,com.docker.compose.service=webx,\n" . t)
                    ("exited,com.docker.compose.service=web,\n" . t)
                    ("" . t)))
      (podman-runner-tests--with-events
        (let ((up-args nil))
          (cl-letf (((symbol-function 'executable-find) #'identity)
                    ((symbol-function 'call-process)
                     (lambda (_program _infile destination _display &rest args)
                       (cond
                        ((member "ps" args)
                         (when destination
                           (insert (car case))))
                        ((member "up" args)
                         (setq up-args args)))
                       0)))
            (podman-runner-ensure-service stack "web"))
          (if (cdr case)
              (progn
                (should (equal (last up-args 3) '("up" "-d" "--no-recreate")))
                (should-not (member "web" up-args)))
            (should-not up-args)))))
    (podman-runner-tests--with-events
      (cl-letf (((symbol-function 'executable-find) #'identity)
                ((symbol-function 'call-process)
                 (lambda (_program _infile _destination _display &rest args)
                   (if (member "up" args) 1 0))))
        (should-error (podman-runner-ensure-service stack "web")
                      :type 'user-error)))))

(ert-deftest podman-runner-tests-ensure-service-shows-up ()
  "The output of \"up\" goes to the events buffer while \"up\" runs."
  (let ((stack (podman-runner-stack :workdir "/srv/x/" :files '("c.yaml")))
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (podman-runner-tests--with-events
      (let ((up-destination nil)
            (up-display nil)
            (up-directory nil))
        (cl-letf (((symbol-function 'executable-find) #'identity)
                  ((symbol-function 'call-process)
                   (lambda (_program _infile destination display &rest args)
                     (when (member "up" args)
                       (setq up-destination destination)
                       (setq up-display display)
                       (setq up-directory default-directory)
                       (insert "line 1\nline 2"))
                     0)))
          (podman-runner-ensure-service stack "web"))
        (let ((events (get-buffer "*podman-runner events: x*")))
          (should (eq up-destination events))
          (should up-display)
          (should (equal up-directory "/srv/x/"))
          (should (buffer-local-value 'window-point-insertion-type events)))
        (let ((text (podman-runner-tests--events-text "x")))
          (should (string-match-p
                   (concat "^\\[start\\] [0-9:.]+ .* up -d --no-recreate\n"
                           "line 1\nline 2\n"
                           "\\[sync\\] [0-9:.]+ .* up -d --no-recreate (exit 0)$")
                   text)))))))

;;;; View and Controller: the events buffer

(ert-deftest podman-runner-tests-events-entry-format ()
  "Two dry runs make two entries with the quoted commands."
  (podman-runner-tests--with-events
    (let* ((stack (podman-runner-stack :workdir "/srv/free man/"
                                       :files '("c.yaml")))
           (images (podman-runner-podman stack "images"))
           (up (podman-runner-compose stack "up" "-d" "db")))
      (podman-runner-dry-run images :detail "(dev)")
      (podman-runner-dry-run up :detail "(dev)"))
    (let* ((text (podman-runner-tests--events-text "free man"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 2))
      (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
      (should (string-match-p "^podman images$" text))
      (should (string-match-p
               "^podman-compose -f /srv/free\\\\ man/c.yaml up -d db$"
               text)))))

(ert-deftest podman-runner-tests-events-two-checkouts ()
  (podman-runner-tests--with-events
    (let* ((stack-a (podman-runner-stack :workdir "/srv/a/"))
           (stack-b (podman-runner-stack :workdir "/srv/b/"))
           (images (podman-runner-podman stack-a "images"))
           (volumes (podman-runner-podman stack-b "volume" "ls")))
      (podman-runner-dry-run images :detail "(dev)")
      (podman-runner-dry-run volumes :detail "(dev)"))
    (let ((a (podman-runner-tests--events-text "a"))
          (b (podman-runner-tests--events-text "b")))
      (should (string-match-p "podman images" a))
      (should-not (string-match-p "volume" a))
      (should (string-match-p "podman volume ls" b))
      (should-not (string-match-p "images" b)))
    (with-current-buffer "*podman-runner events: a*"
      (should (derived-mode-p 'podman-runner-events-mode))
      (should buffer-read-only))))

(ert-deftest podman-runner-tests-events-tag-face ()
  "The face of the tag shows the category.  The headline has no tag face."
  (podman-runner-tests--with-events
    (let* ((stack (podman-runner-stack :workdir "/srv/a/"))
           (command (podman-runner-podman stack "ps"))
           (start (podman-runner--start-entry command "*pr-out*" nil))
           (failed (car (podman-runner--sync-entries command 3 "" ""))))
      (podman-runner--log "/srv/a/" start)
      (podman-runner--log "/srv/a/" failed))
    (with-current-buffer "*podman-runner events: a*"
      (goto-char (point-min))
      (should (eq (get-text-property (point) 'face) 'podman-runner-tag-start))
      (should (eq (get-text-property (+ (point) 6) 'face)
                  'podman-runner-tag-start))
      (should-not (get-text-property (+ (point) 7) 'face))
      (search-forward "[sync]")
      (let ((tag-start (match-beginning 0)))
        (should (eq (get-text-property tag-start 'face)
                    'podman-runner-tag-failure))))))

(ert-deftest podman-runner-tests-events-output-button ()
  "The printed output buffer of a start entry is a button.  A dry run has none."
  (podman-runner-tests--with-events
    (let* ((stack (podman-runner-stack :workdir "/srv/a/"))
           (command (podman-runner-podman stack "ps"))
           (start (podman-runner--start-entry command "*pr-out*" nil)))
      (podman-runner--log "/srv/a/" start)
      (podman-runner-dry-run command :detail "(dev)"))
    (with-current-buffer "*podman-runner events: a*"
      (goto-char (point-min))
      (search-forward "#<buffer *pr-out*>")
      (let* ((match-start (match-beginning 0))
             (match-end (match-end 0))
             (button (button-at match-start)))
        (should button)
        (should (eq (button-type button) 'podman-runner-output))
        (should (= (button-start button) match-start))
        (should (= (button-end button) match-end))
        (should (equal (button-get button 'podman-runner-output-name)
                       "*pr-out*")))
      (search-forward "[dry run]")
      (let ((dry-start (match-beginning 0)))
        (should-not (next-button dry-start))))))

(ert-deftest podman-runner-tests-events-output-button-push ()
  "Pushing the button shows the output buffer, or fails if it is gone."
  (podman-runner-tests--with-events
    (let* ((stack (podman-runner-stack :workdir "/srv/a/"))
           (command (podman-runner-podman stack "ps"))
           (start (podman-runner--start-entry command "*pr-out*" nil))
           (output (get-buffer-create "*pr-out*")))
      (unwind-protect
          (progn
            (podman-runner--log "/srv/a/" start)
            (with-current-buffer "*podman-runner events: a*"
              (let ((button (next-button (point-min))))
                (push-button (button-start button))))
            (should (eq (window-buffer (selected-window)) output))
            (kill-buffer output)
            (with-current-buffer "*podman-runner events: a*"
              (let ((button (next-button (point-min))))
                (should-error (push-button (button-start button))
                              :type 'user-error))))
        (when (buffer-live-p output)
          (kill-buffer output))))))

(ert-deftest podman-runner-tests-log-entry ()
  "A caller adds its own entry with `podman-runner-log'."
  (podman-runner-tests--with-events
    (let ((stack (podman-runner-stack :workdir "/srv/a/")))
      (podman-runner-log stack :kind "psql" :headline "(db)" :body "line")
      (let ((text (podman-runner-tests--events-text "a")))
        (should (string-match-p "\\`\\[psql\\] [0-9:.]+ (db)\nline\n\\'"
                                text))))))

;;;; Controller: processes

(defun podman-runner-tests--wait-ended ()
  "Wait until the saved events have an `:ended' event."
  (with-timeout (30 (error "The process did not end"))
    (while (not (assq :ended podman-runner-tests--recorded))
      (accept-process-output nil 0.1))))

(defun podman-runner-tests--comint-buffer ()
  "Return a new buffer in `comint-mode', like the buffer of a command."
  (let ((buffer (generate-new-buffer " *pr-test-output*")))
    (with-current-buffer buffer
      (comint-mode))
    buffer))

(defmacro podman-runner-tests--with-sh-run (spec &rest body)
  "Run sh in a temporary directory, wait for its end, and run BODY.
SPEC is (RUN BUFFER WORKDIR SCRIPT KEYS...).  BODY has RUN, the output
BUFFER and the WORKDIR bound.  The macro cleans up."
  (declare (indent 1))
  (let ((script (nth 3 spec))
        (keys (nthcdr 4 spec)))
    `(podman-runner-tests--with-sh
       (let* ((,(nth 1 spec) (podman-runner-tests--comint-buffer))
              (,(nth 2 spec) (file-name-as-directory
                              (make-temp-file "pr-run-" t)))
              (command (podman-runner-tests--sh ,(nth 2 spec) "-c" ,script))
              (podman-runner-tests--recorded nil)
              (,(nth 0 spec) (podman-runner-run-process
                              command :buffer ,(nth 1 spec) :type 'pipe
                              ,@keys)))
         (podman-runner-subscribe ,(nth 0 spec) #'podman-runner-tests--record)
         (unwind-protect
             (progn
               (podman-runner-tests--wait-ended)
               ,@body)
           (kill-buffer ,(nth 1 spec))
           (delete-directory ,(nth 2 spec) t))))))

(ert-deftest podman-runner-tests-run-process-ended ()
  "A subscriber gets the exit status, and the run has its process."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-events
    (podman-runner-tests--with-sh-run (run buffer workdir "exit 3")
      (should (podman-runner-run-p run))
      (should (processp (podman-runner-run-process-of run)))
      (should (equal (car podman-runner-tests--recorded) '(:ended 3)))
      (should (eql (podman-runner-run-code run) 3)))))

(ert-deftest podman-runner-tests-finish-quiet ()
  "A quiet process gets no status line in its buffer."
  (skip-unless (executable-find "sh"))
  (dolist (quiet '(t nil))
    (podman-runner-tests--with-events
      (podman-runner-tests--with-sh-run (run buffer workdir "exit 0"
                                             :quiet quiet)
        (should (equal (car podman-runner-tests--recorded) '(:ended 0)))
        (with-current-buffer buffer
          (if quiet
              (should (string-empty-p (buffer-string)))
            (should (string-match-p "Process finished"
                                    (buffer-string)))))))))

(ert-deftest podman-runner-tests-finish-quiet-log ()
  "A quiet process is logged only if it exits with a status other than 0 or 1."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,code . ,logged) '((0 . nil) (1 . nil) (2 . t)))
    (podman-runner-tests--with-events
      (let ((script (format "exit %d" code)))
        (podman-runner-tests--with-sh-run (run buffer workdir script
                                               :quiet t)
          (let ((name (file-name-nondirectory
                       (directory-file-name workdir))))
            ;; With no entry, the events buffer does not exist.
            (if logged
                (let ((events (podman-runner-tests--events-text name))
                      (entry (format "^\\[exit %d\\] " code)))
                  (should (string-match-p entry events)))
              (should-not (get-buffer
                           (format "*podman-runner events: %s*" name))))))))))

(ert-deftest podman-runner-tests-stderr-shown ()
  "The standard error goes to the run, the events buffer and the command buffer."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-events
    (podman-runner-tests--with-sh-run (run buffer workdir
                                           "echo out; echo oops >&2")
      (let ((name (file-name-nondirectory (directory-file-name workdir))))
        (should (equal (podman-runner-run-stderr run) "oops\n"))
        (should (string-match-p "^\\[stderr\\] [0-9:.]+ sh -c .*\noops\n"
                                (podman-runner-tests--events-text name)))
        (with-current-buffer buffer
          (should (string-match-p "oops" (buffer-string)))
          (should (string-match-p "out" (buffer-string))))))))

(ert-deftest podman-runner-tests-stderr-raw ()
  "With `raw' output, the buffer has only the standard output."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-events
    (podman-runner-tests--with-sh-run (run buffer workdir
                                           "echo out; echo oops >&2; exit 2"
                                           :output 'raw :quiet t)
      (should (equal (podman-runner-run-stderr run) "oops\n"))
      (should (eq (car (car podman-runner-tests--recorded)) :ended))
      (with-current-buffer buffer
        (should (equal (buffer-string) "out\n"))))))

(ert-deftest podman-runner-tests-send-chunk ()
  "The backup goes to the process in chunks, then the standard input closes."
  (let* ((file (make-temp-file "podman-runner-tests-backup"))
         (podman-runner-chunk-size 4)
         (sent nil)
         (eof 0)
         (timers nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert "abcdefghij"))
          (cl-letf (((symbol-function 'process-live-p) (lambda (_p) t))
                    ((symbol-function 'process-send-string)
                     (lambda (_p string) (push string sent)))
                    ((symbol-function 'process-send-eof)
                     (lambda (_p) (setq eof (1+ eof))))
                    ;; Run the timers in order, with no wait.
                    ((symbol-function 'run-at-time)
                     (lambda (_time _repeat function &rest args)
                       (setq timers (append timers (list (cons function args)))))))
            (podman-runner--send-chunk 'process file 0)
            (while timers
              (let ((timer (pop timers)))
                (apply (car timer) (cdr timer)))))
          (should (equal (nreverse sent) '("abcd" "efgh" "ij")))
          (should (= eof 1)))
      (delete-file file))))

(ert-deftest podman-runner-tests-run-steps-stop ()
  "The chain stops at the first step that fails and logs it."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-sh
    (podman-runner-tests--with-events
      (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
             (root (file-name-as-directory (make-temp-file "pr-steps-" t)))
             (first (podman-runner-tests--sh root "-c" "echo first"))
             (failing (podman-runner-tests--sh root "-c" "exit 3"))
             (never (podman-runner-tests--sh root "-c" "echo never"))
             (steps (list (podman-runner-step :command first)
                          (podman-runner-step :command failing)
                          (podman-runner-step :command never)))
             (name "*podman-runner-tests-steps*")
             (root-name (file-name-nondirectory (directory-file-name root))))
        (unwind-protect
            (let ((chain (podman-runner-run-steps steps :buffer name
                                                  :label "Test")))
              (should (podman-runner-chain-p chain))
              (should (equal (podman-runner-chain-steps chain) steps))
              (with-timeout (30 (error "The steps did not stop"))
                (while (not (let ((buffer (get-buffer
                                           (format "*podman-runner events: %s*"
                                                   root-name))))
                              (and buffer
                                   (with-current-buffer buffer
                                     (string-match-p "\\[steps failed\\]"
                                                     (buffer-string))))))
                  (accept-process-output nil 0.1)))
              (should (eq (podman-runner-chain-state chain) :failed))
              (let ((events (podman-runner-tests--events-text root-name))
                    (output (with-current-buffer name (buffer-string))))
                (should (string-match-p "^\\[step 1/3\\]" events))
                (should (string-match-p "^\\[step 2/3\\]" events))
                (should-not (string-match-p "^\\[step 3/3\\]" events))
                (should (string-match-p "^\\[steps failed\\] [0-9:.]+ step 2/3"
                                        events))
                (should (string-match-p "=== step 1/3: sh -c echo\\\\ first ==="
                                        output))
                (should (string-match-p "first" output))
                (should-not (string-match-p "never" output))))
          (delete-directory root t)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer name)))))))

(ert-deftest podman-runner-tests-run-steps-pass ()
  "A chain whose steps pass ends in the state :done."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-sh
    (podman-runner-tests--with-events
      (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
             (root (file-name-as-directory (make-temp-file "pr-steps-" t)))
             (one (podman-runner-tests--sh root "-c" "echo one"))
             (two (podman-runner-tests--sh root "-c" "echo two"))
             (steps (list (podman-runner-step :command one)
                          (podman-runner-step :command two)))
             (name "*podman-runner-tests-steps-pass*"))
        (unwind-protect
            (let ((chain (podman-runner-run-steps steps :buffer name
                                                  :label "Test")))
              (with-timeout (30 (error "The steps did not end"))
                (while (not (eq (podman-runner-chain-state chain) :done))
                  (accept-process-output nil 0.1)))
              (let ((output (with-current-buffer name (buffer-string))))
                (should (string-match-p "one" output))
                (should (string-match-p "two" output))))
          (delete-directory root t)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer name)))))))

(ert-deftest podman-runner-tests-tramp-shell ()
  "The shell runs bash in the directory of the container."
  (let ((shell-calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'shell)
                   (lambda (buffer program)
                     (let ((directory (buffer-local-value 'default-directory
                                                          buffer)))
                       (push (list (buffer-name buffer) program directory)
                             shell-calls)))))
          (podman-runner-tramp-shell "proj_dev_1" :directory "/srv/x/"
                                     :buffer "*pr-test-shell*")
          (should (equal shell-calls
                         '(("*pr-test-shell*" "/bin/bash"
                            "/podman:proj_dev_1:/srv/x/")))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer "*pr-test-shell*")))))

;;;; Tracked exec commands

(ert-deftest podman-runner-tests-exec-id-words ()
  "An id adds -e PODMAN_RUNNER_ID=ID after exec, and a stop command."
  (let* ((stack (podman-runner-tests--stack))
         (cmd (podman-runner-exec stack :service "dev" :tty nil
                                  :container-workdir "/w" :flags '("-u" "x")
                                  :command '("ls") :id "my-id_1"))
         (plain (podman-runner-exec stack :service "dev" :command '("ls"))))
    (should (equal (podman-runner-command-words cmd)
                   '("podman-compose" "-f" "/srv/freezeman/c.yaml" "exec"
                     "-e" "PODMAN_RUNNER_ID=my-id_1" "-T" "-u" "x"
                     "--workdir" "/w" "dev" "ls")))
    (should (equal (podman-runner-command-id cmd) "my-id_1"))
    (should (podman-runner-command-stop cmd))
    (should-not (podman-runner-command-id plain))
    (should-not (podman-runner-command-stop plain))))

(ert-deftest podman-runner-tests-exec-invalid-id ()
  "An id with a character that a shell reads is an error."
  (let ((stack (podman-runner-tests--stack)))
    (dolist (id '("a b" "a;b" "a=b" "a$b" ""))
      (should-error (podman-runner-exec stack :service "dev" :command '("ls")
                                        :id id)))
    (should-error (podman-runner-stop-command stack "dev" "a b"))))

(ert-deftest podman-runner-tests-stop-command ()
  "The stop command is an exec with no pty, no id and the script."
  (let* ((stack (podman-runner-tests--stack))
         (stop (podman-runner-stop-command stack "db" "my-id"))
         (words (podman-runner-command-words stop))
         (script (car (last words))))
    (should (equal (seq-take words 5)
                   '("podman-compose" "-f" "/srv/freezeman/c.yaml" "exec"
                     "-T")))
    (should (equal (seq-subseq words -4 -1) '("db" "sh" "-c")))
    (should (string-match-p "grep -qsxz PODMAN_RUNNER_ID=my-id " script))
    (should (string-match-p "kill -TERM" script))
    (should-not (member "-e" words))
    (should-not (podman-runner-command-id stop))
    (should-not (podman-runner-command-stop stop))))

(ert-deftest podman-runner-tests-command-ids ()
  "The scan finds ids in the words and in quoted shell strings."
  (let* ((stack (podman-runner-tests--stack))
         (one (podman-runner-exec stack :service "dev" :command '("ls")
                                  :id "id-one"))
         (line (podman-runner-command-line one)))
    (should (equal (podman-runner-command-ids
                    (podman-runner-command-words one))
                   '("id-one")))
    ;; `shell-quote-argument' puts a \ before the =.
    (should (equal (podman-runner-command-ids (list "/bin/bash" "-c" line))
                   '("id-one")))
    (should (equal (podman-runner-command-ids
                    '("x \"PODMAN_RUNNER_ID=win-id\" y"
                      "PODMAN_RUNNER_ID^=caret-id"
                      "PODMAN_RUNNER_ID=win-id"))
                   '("win-id" "caret-id")))
    (should-not (podman-runner-command-ids '("podman-compose" "exec" "dev")))
    (should-not (podman-runner-command-ids nil))))

(defmacro podman-runner-tests--with-tracking (&rest body)
  "Run BODY with an empty registry, and remove the hooks afterward."
  (declare (indent 0))
  `(let ((podman-runner--tracked (make-hash-table :test 'equal)))
     (unwind-protect
         (podman-runner-tests--with-events
           ,@body)
       (remove-hook 'kill-buffer-hook #'podman-runner--stop-on-kill-buffer)
       (remove-hook 'kill-emacs-hook #'podman-runner--stop-on-kill-emacs))))

(defun podman-runner-tests--process-with-id (id)
  "Return a live process whose command mentions the id ID."
  (make-process :name "pr-test-tracked" :noquery t
                :command (list "sh" "-c" "sleep 30"
                               (concat "PODMAN_RUNNER_ID=" id))))

(ert-deftest podman-runner-tests-track ()
  "Tracking records the stop command and adds the hooks once."
  (podman-runner-tests--with-tracking
    (let* ((stack (podman-runner-tests--stack))
           (cmd (podman-runner-exec stack :service "dev" :command '("ls")
                                    :id "tr-1"))
           (plain (podman-runner-exec stack :service "dev" :command '("ls"))))
      (should (eq (podman-runner-track cmd) cmd))
      (podman-runner-track cmd)
      (should (eq (gethash "tr-1" podman-runner--tracked)
                  (podman-runner-command-stop cmd)))
      (should (= (cl-count #'podman-runner--stop-on-kill-buffer
                           kill-buffer-hook)
                 1))
      (should (memq #'podman-runner--stop-on-kill-emacs kill-emacs-hook))
      (podman-runner-track plain)
      (should (= (hash-table-count podman-runner--tracked) 1)))))

(ert-deftest podman-runner-tests-stop-on-kill-buffer ()
  "Killing the buffer of a live tracked process runs its stop command."
  (podman-runner-tests--with-tracking
    (let* ((stack (podman-runner-tests--stack))
           (cmd (podman-runner-exec stack :service "dev" :command '("ls")
                                    :id "kb-1"))
           (stopped nil)
           (process (podman-runner-tests--process-with-id "kb-1"))
           (buffer (generate-new-buffer " *pr-test-kb*")))
      (podman-runner-track cmd)
      (set-process-buffer process buffer)
      (unwind-protect
          (cl-letf (((symbol-function 'podman-runner-run-sync)
                     (lambda (stop) (push stop stopped))))
            (with-current-buffer buffer
              (podman-runner--stop-on-kill-buffer))
            (should (equal stopped (list (podman-runner-command-stop cmd))))
            (let ((text (podman-runner-tests--events-text "freezeman")))
              (should (string-match-p "\\[stop\\].* kb-1" text)))
            ;; A buffer with no process, or a dead process, stops nothing.
            (setq stopped nil)
            (with-temp-buffer
              (podman-runner--stop-on-kill-buffer))
            (delete-process process)
            (podman-runner--stop-process process)
            (should-not stopped))
        (when (process-live-p process)
          (delete-process process))
        (kill-buffer buffer)))))

(ert-deftest podman-runner-tests-stop-on-kill-emacs ()
  "Exit runs the stop command once for each tracked id of the live processes."
  (podman-runner-tests--with-tracking
    (let* ((stack (podman-runner-tests--stack))
           (tracked (podman-runner-exec stack :service "dev" :command '("ls")
                                        :id "ke-1"))
           (stopped nil)
           (process-a (podman-runner-tests--process-with-id "ke-1"))
           (process-b (podman-runner-tests--process-with-id "ke-1"))
           ;; The id ke-2 is not tracked.
           (process-c (podman-runner-tests--process-with-id "ke-2")))
      (podman-runner-track tracked)
      (unwind-protect
          (cl-letf (((symbol-function 'podman-runner-run-sync)
                     (lambda (stop) (push stop stopped))))
            (podman-runner--stop-on-kill-emacs)
            (should (equal stopped (list (podman-runner-command-stop tracked)))))
        (dolist (process (list process-a process-b process-c))
          (when (process-live-p process)
            (delete-process process)))))))

(ert-deftest podman-runner-tests-stop-error-is-contained ()
  "An error of the stop command does not reach `kill-emacs' or `kill-buffer'."
  (podman-runner-tests--with-tracking
    (let* ((stack (podman-runner-tests--stack))
           (cmd (podman-runner-exec stack :service "dev" :command '("ls")
                                    :id "er-1")))
      (podman-runner-track cmd)
      (cl-letf (((symbol-function 'podman-runner-run-sync)
                 (lambda (_stop) (user-error "podman is not installed"))))
        (podman-runner--stop-id "er-1")))))

;;;; Controller: launchers that take a shell string

(defvar podman-runner-tests--launches nil
  "Calls of the stubbed launchers, newest first.
Each call is (FUNCTION DEFAULT-DIRECTORY . ARGS).")

(defun podman-runner-tests--stub-launcher (function)
  "Return a stub of the launcher FUNCTION that saves its calls.
The stub returns the buffer \"*pr-compilation*\", as `compile' returns its
buffer."
  (lambda (&rest args)
    (push (append (list function default-directory) args)
          podman-runner-tests--launches)
    (get-buffer-create "*pr-compilation*")))

(defmacro podman-runner-tests--with-launchers (&rest body)
  "Run BODY with stubs of `async-shell-command' and `compile'.
`executable-find' finds each program.  Each id is tracked in an empty
registry."
  (declare (indent 0))
  `(let ((podman-runner-tests--launches nil)
         (async-stub (podman-runner-tests--stub-launcher
                      'async-shell-command))
         (compile-stub (podman-runner-tests--stub-launcher 'compile)))
     (podman-runner-tests--with-tracking
       (cl-letf (((symbol-function 'async-shell-command) async-stub)
                 ((symbol-function 'compile) compile-stub)
                 ((symbol-function 'executable-find)
                  (lambda (_program) "/bin/x")))
         (unwind-protect
             (progn ,@body)
           (dolist (name '("*pr-out*" "*pr-compilation*"))
             (when (get-buffer name)
               (kill-buffer name))))))))

(ert-deftest podman-runner-tests-async-shell-command ()
  "The launcher gets the line in the directory, logs the kind and tracks."
  (podman-runner-tests--with-launchers
    (let* ((stack (podman-runner-tests--stack))
           (cmd (podman-runner-exec stack :service "dev" :command '("ls")
                                    :id "as-1"))
           (line (podman-runner-command-line cmd))
           (output (get-buffer-create "*pr-out*"))
           (returned (podman-runner-async-shell-command
                      cmd :buffer "*pr-out*" :kind "npm start"
                      :detail "(dev)"))
           (text (podman-runner-tests--events-text "freezeman")))
      (should (eq returned output))
      (should (equal podman-runner-tests--launches
                     (list (list 'async-shell-command "/srv/freezeman/"
                                 line "*pr-out*"))))
      (should (string-match-p
               "^\\[npm start\\] [0-9:.]+ (dev) /srv/freezeman/$" text))
      (should (string-search (concat line "\nOutput in #<buffer *pr-out*>\n") text))
      (should (eq (gethash "as-1" podman-runner--tracked)
                  (podman-runner-command-stop cmd))))))

(ert-deftest podman-runner-tests-async-shell-command-directory ()
  "DIRECTORY replaces the directory of the command.  The kind is start."
  (podman-runner-tests--with-launchers
    (let* ((stack (podman-runner-tests--stack))
           (cmd (podman-runner-podman stack "ps")))
      (podman-runner-async-shell-command cmd :buffer "*pr-out*"
                                         :directory "/elsewhere/")
      (should (equal (nth 1 (car podman-runner-tests--launches))
                     "/elsewhere/"))
      (should (string-match-p
               "^\\[start\\] [0-9:.]+ /srv/freezeman/$"
               (podman-runner-tests--events-text "freezeman"))))))

(ert-deftest podman-runner-tests-compile ()
  "`compile' gets the line in DIRECTORY.  Return its buffer."
  (podman-runner-tests--with-launchers
    (let* ((stack (podman-runner-tests--stack))
           (cmd (podman-runner-exec stack :service "dev" :command '("pytest")
                                    :id "co-1"))
           (line (podman-runner-command-line cmd))
           (returned (podman-runner-compile cmd :directory "/b/"
                                            :kind "pytest" :detail "(dev) t"))
           (text (podman-runner-tests--events-text "freezeman")))
      (should (eq returned (get-buffer "*pr-compilation*")))
      (should (equal podman-runner-tests--launches
                     (list (list 'compile "/b/" line))))
      (should (string-match-p
               "^\\[pytest\\] [0-9:.]+ (dev) t /srv/freezeman/$" text))
      (should (gethash "co-1" podman-runner--tracked)))))

(defun podman-runner-tests--compilation-name (_name-of-mode)
  "Return the name of the stub compilation buffer."
  "*pr-compilation*")

(ert-deftest podman-runner-tests-compile-output-name ()
  "The start entry names the buffer that `compile' will use."
  (podman-runner-tests--with-launchers
    (let* ((compilation-buffer-name-function
            #'podman-runner-tests--compilation-name)
           (stack (podman-runner-tests--stack))
           (cmd (podman-runner-exec stack :service "dev" :command '("pytest")
                                    :id "co-2"))
           (line (podman-runner-command-line cmd))
           (_returned (podman-runner-compile cmd :directory "/b/"))
           (text (podman-runner-tests--events-text "freezeman"))
           (expected (concat line "\nOutput in #<buffer *pr-compilation*>\n")))
      (should (string-search expected text)))))

(ert-deftest podman-runner-tests-launchers-need-program ()
  "A missing program signals `user-error' and starts no launcher."
  (podman-runner-tests--with-launchers
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (let* ((stack (podman-runner-tests--stack))
             (cmd (podman-runner-exec stack :service "dev" :command '("ls")
                                      :id "np-1")))
        (should-error (podman-runner-async-shell-command cmd)
                      :type 'user-error)
        (should-error (podman-runner-compile cmd) :type 'user-error)
        (should-not podman-runner-tests--launches)
        (should (= (hash-table-count podman-runner--tracked) 0))))))

(ert-deftest podman-runner-tests-stop-script-on-host ()
  "The stop script ends the processes with the id, and no other."
  (skip-unless (file-directory-p "/proc/self"))
  (skip-unless (executable-find "sh"))
  (skip-unless (executable-find "grep"))
  (skip-unless (executable-find "sleep"))
  (let* ((stack (podman-runner-tests--stack))
         (stop (podman-runner-stop-command stack "dev" "host-kill-1"))
         (script (car (last (podman-runner-command-words stop))))
         (victim (let ((process-environment
                        (cons "PODMAN_RUNNER_ID=host-kill-1"
                              process-environment)))
                   (make-process :name "pr-victim" :noquery t
                                 :command '("sleep" "60"))))
         (bystander (let ((process-environment
                           (cons "PODMAN_RUNNER_ID=host-keep-2"
                                 process-environment)))
                      (make-process :name "pr-bystander" :noquery t
                                    :command '("sleep" "60")))))
    (unwind-protect
        (progn
          (call-process "sh" nil nil nil "-c" script)
          (with-timeout (10 (error "The process with the id did not end"))
            (while (process-live-p victim)
              (accept-process-output nil 0.1)))
          (should (eq (process-status victim) 'signal))
          (should (process-live-p bystander)))
      (dolist (process (list victim bystander))
        (when (process-live-p process)
          (delete-process process))))))

;;; podman-runner-tests.el ends here
