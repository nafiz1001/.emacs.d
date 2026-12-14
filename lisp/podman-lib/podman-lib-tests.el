;;; podman-lib-tests.el --- Tests for podman-lib.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/podman-lib -l lisp/podman-lib/podman-lib-tests.el -f ert-run-tests-batch-and-exit
;;
;; The Model tests use no buffer and no process.  The Controller tests
;; run sh, so that they need no podman.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'podman-lib)

(defun podman-lib-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*podman-lib events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun podman-lib-tests--events-text (name)
  "Return the text of the events buffer for the directory NAME."
  (let* ((buffer-name (format "*podman-lib events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro podman-lib-tests--with-events (&rest body)
  "Run BODY with no events buffers before and after it."
  (declare (indent 0))
  `(progn
     (podman-lib-tests--kill-events-buffers)
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (podman-lib-tests--kill-events-buffers)))))

(defun podman-lib-tests--stub-ps (names stderr-text calls)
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

(defmacro podman-lib-tests--with-ps (names stderr-text calls &rest body)
  "Run BODY with `call-process' stubbed as in `podman-lib-tests--stub-ps'."
  (declare (indent 3))
  `(let ((stub (podman-lib-tests--stub-ps ,names ,stderr-text ,calls)))
     (cl-letf (((symbol-function 'call-process) stub)
               ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
       ,@body)))

(defun podman-lib-tests--sh-program (_cmd)
  "Return \"sh\", the program of each command in the process tests."
  "sh")

;; The process tests run sh, so that they need no podman.  The filter
;; and the sentinel read the program while the test waits, so BODY must
;; include the wait.
(defmacro podman-lib-tests--with-sh (&rest body)
  "Run BODY where the program of each command is sh."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'podman-lib-command-program)
              #'podman-lib-tests--sh-program))
     ,@body))

(defun podman-lib-tests--sh (workdir &rest args)
  "Return a command that runs \"sh ARGS\" in WORKDIR.
Use it in `podman-lib-tests--with-sh'."
  (podman-lib--make-podman-command :args args :workdir workdir))

(defun podman-lib-tests--stack (&optional workdir)
  "Return a stack in WORKDIR (default /srv/freezeman/) with one file."
  (podman-lib-stack :workdir (or workdir "/srv/freezeman/")
                    :files '("c.yaml") :project "freezeman"))

(defvar podman-lib-tests--recorded nil
  "Events that `podman-lib-tests--record' got, newest first.")

(defun podman-lib-tests--record (_object event)
  "Subscriber that saves EVENT in `podman-lib-tests--recorded'."
  (push event podman-lib-tests--recorded))

(defun podman-lib-tests--recorded-events ()
  "Return the saved events, oldest first."
  (reverse podman-lib-tests--recorded))

(defun podman-lib-tests--event-names ()
  "Return the first element of each saved event, oldest first."
  (mapcar #'car (podman-lib-tests--recorded-events)))

(defun podman-lib-tests--entry-kinds ()
  "Return the kinds of the saved `:entry' events, oldest first."
  (let ((kinds nil))
    (dolist (event (podman-lib-tests--recorded-events))
      (when (eq (car event) :entry)
        (push (podman-lib-entry-kind (nth 1 event)) kinds)))
    (nreverse kinds)))

;;;; Model: commands

(ert-deftest podman-lib-tests-command-words ()
  "Words and strings are made from the parts of a command."
  (let* ((compose (podman-lib--make-compose-command
                   :files '("/a b/x.yaml" "/c.yaml")
                   :args '("exec" "db" "sh" "-c" "ls -l") :workdir "/x/"))
         (volume (podman-lib--make-podman-command
                  :args '("volume" "rm" "x") :workdir "/x/")))
    (should (equal (podman-lib-command-words compose)
                   '("podman-compose" "-f" "/a b/x.yaml" "-f" "/c.yaml"
                     "exec" "db" "sh" "-c" "ls -l")))
    (should (equal (podman-lib-command-line compose)
                   (concat "podman-compose -f /a\\ b/x.yaml -f /c.yaml"
                           " exec db sh -c ls\\ -l")))
    (should (equal (podman-lib--headline compose)
                   "podman-compose exec db sh -c ls\\ -l"))
    (should (equal (podman-lib-command-line volume)
                   "podman volume rm x"))
    (should (equal (podman-lib--headline volume)
                   "podman volume rm x"))
    (should (equal (podman-lib-subcommand compose) "exec db"))
    (should (equal (podman-lib-subcommand volume) "volume rm"))))

(ert-deftest podman-lib-tests-command-types ()
  "Each command type gives its program and its file arguments."
  (let ((compose (podman-lib--make-compose-command
                  :files '("/a.yaml" "/b.yaml") :args '("up") :workdir "/x/"))
        (podman (podman-lib--make-podman-command
                 :args '("ps") :workdir "/x/"))
        (sh (podman-lib-tests--sh "/x/" "-c" "true")))
    (should (equal (podman-lib-command-program compose) "podman-compose"))
    (should (equal (podman-lib-command-program podman) "podman"))
    (should (equal (podman-lib-command-file-args compose)
                   '("-f" "/a.yaml" "-f" "/b.yaml")))
    (should-not (podman-lib-command-file-args podman))
    (podman-lib-tests--with-sh
      (should (equal (podman-lib-command-words sh)
                     '("sh" "-c" "true"))))))

(ert-deftest podman-lib-tests-command-type-unknown ()
  "A value that is not a command subtype has no program and no files."
  (should-error (podman-lib-command-program "podman"))
  (should-error (podman-lib-command-file-args nil)))

(ert-deftest podman-lib-tests-subcommand-options ()
  "The subcommand stops at the first option, and has at most two words."
  (let ((cmd (podman-lib--make-podman-command
              :args '("ps" "-a" "--format" "x") :workdir "/x/"))
        (long (podman-lib--make-podman-command
               :args '("a" "b" "c") :workdir "/x/"))
        (none (podman-lib--make-podman-command
               :args '("-v") :workdir "/x/")))
    (should (equal (podman-lib-subcommand cmd) "ps"))
    (should (equal (podman-lib-subcommand long) "a b"))
    (should (equal (podman-lib-subcommand none) ""))))

(ert-deftest podman-lib-tests-stack-files ()
  "A relative file is relative to the working directory."
  (let ((stack (podman-lib-stack :workdir "/srv/x"
                                 :files '("a.yaml" "/opt/b.yaml")
                                 :project "x")))
    (should (equal (podman-lib-stack-workdir stack) "/srv/x/"))
    (should (equal (podman-lib-stack-files stack)
                   '("/srv/x/a.yaml" "/opt/b.yaml")))
    (should (equal (podman-lib-stack-project stack) "x"))))

(ert-deftest podman-lib-tests-builders ()
  "The builders return commands in the working directory and run nothing."
  (let* ((stack (podman-lib-stack :workdir "/srv/x/"
                                  :files '("a.yaml" "/opt/b.yaml")))
         (compose (podman-lib-compose stack "up" "-d" "db"))
         (podman (podman-lib-podman stack "images")))
    (should (podman-lib-compose-command-p compose))
    (should (podman-lib-podman-command-p podman))
    (should-not (podman-lib-compose-command-p podman))
    (should (podman-lib-command-p compose))
    (should (podman-lib-command-p podman))
    ;; Only the subtypes are made.
    (should-not (fboundp 'make-podman-lib-command))
    (should (equal (podman-lib-command-words compose)
                   '("podman-compose" "-f" "/srv/x/a.yaml" "-f" "/opt/b.yaml"
                     "up" "-d" "db")))
    (should (equal (podman-lib-command-workdir compose) "/srv/x/"))
    (should (equal (podman-lib-command-words podman) '("podman" "images")))
    (should (equal (podman-lib-command-workdir podman) "/srv/x/"))))

(ert-deftest podman-lib-tests-exec ()
  ":tty nil adds -T.  :container-workdir adds --workdir before the service."
  (let* ((stack (podman-lib-stack :workdir "/srv/x/" :files '("a.yaml")))
         (head '("podman-compose" "-f" "/srv/x/a.yaml" "exec")))
    (should (equal (podman-lib-command-words
                    (podman-lib-exec stack :service "dev"
                                     :command '("bash")))
                   (append head '("dev" "bash"))))
    (should (equal (podman-lib-command-words
                    (podman-lib-exec stack :service "dev" :tty nil
                                     :command '("ls" "-l")))
                   (append head '("-T" "dev" "ls" "-l"))))
    (should (equal (podman-lib-command-words
                    (podman-lib-exec stack :service "dev" :tty nil
                                     :container-workdir "/app"
                                     :command '("eslint_d")))
                   (append head '("-T" "--workdir" "/app" "dev" "eslint_d"))))))

(ert-deftest podman-lib-tests-lookup-commands ()
  "The lookup builders make the commands that the lookups run."
  (let ((stack (podman-lib-stack :workdir "/srv/x/" :files '("c.yaml")
                                 :project "proj")))
    (should (equal (podman-lib-command-words
                    (podman-lib-containers-command stack))
                   '("podman" "ps" "--format" "{{.Names}}" "--filter"
                     "label=io.podman.compose.project=proj")))
    (should (equal (podman-lib-command-words
                    (podman-lib-containers-command stack :all t))
                   '("podman" "ps" "-a" "--format" "{{.Names}}" "--filter"
                     "label=io.podman.compose.project=proj")))
    (should (equal (podman-lib-command-words
                    (podman-lib-service-container-command stack "dev"))
                   '("podman" "ps" "--format" "{{.Names}}"
                     "--filter" "label=io.podman.compose.project=proj"
                     "--filter" "label=com.docker.compose.service=dev")))
    (should (equal (podman-lib-command-words
                    (podman-lib-state-command stack))
                   '("podman-compose" "-f" "/srv/x/c.yaml" "ps" "--format"
                     "{{.State}},{{.Labels}},")))
    (should (equal (podman-lib-command-words
                    (podman-lib-up-command stack))
                   '("podman-compose" "-f" "/srv/x/c.yaml" "up" "-d"
                     "--no-recreate")))
    (should-error (podman-lib-containers-command
                   (podman-lib-stack :workdir "/srv/x/"))
                  :type 'wrong-type-argument)))

(ert-deftest podman-lib-tests-parse-names ()
  "One name for each non-empty line."
  (should (equal (podman-lib-parse-names "a\n\nb\n") '("a" "b")))
  (should-not (podman-lib-parse-names "")))

(ert-deftest podman-lib-tests-service-running-p ()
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
    (should (eq (podman-lib-service-running-p (car case) "web")
                (cdr case)))))

(ert-deftest podman-lib-tests-tramp-directory ()
  (should (equal (podman-lib--tramp-directory "proj_dev_1" "/srv/x/")
                 "/podman:proj_dev_1:/srv/x/")))

(ert-deftest podman-lib-tests-step-and-result ()
  "A step needs a command.  A result is ok if its status is 0."
  (let* ((stack (podman-lib-tests--stack))
         (command (podman-lib-podman stack "images"))
         (step (podman-lib-step :command command :stdin-file "f"
                                :retry 3 :retry-delay 2)))
    (should (eq (podman-lib-step-command step) command))
    (should (equal (podman-lib-step-stdin-file step) "f"))
    (should (= (podman-lib-step-retry step) 3))
    (should (= (podman-lib-step-retry-delay step) 2))
    (should-error (podman-lib-step :command stack)
                  :type 'wrong-type-argument))
  (should (podman-lib-result-ok-p
           (podman-lib--make-result :status 0)))
  (should-not (podman-lib-result-ok-p
               (podman-lib--make-result :status 1)))
  (should-not (podman-lib-result-ok-p
               (podman-lib--make-result :status nil))))

(ert-deftest podman-lib-tests-wrong-type ()
  "A function that needs a stack or a command rejects another argument."
  (let ((stack (podman-lib-tests--stack))
        (command (podman-lib--make-podman-command :args '("images")
                                                  :workdir "/x/")))
    (should-error (podman-lib-run-sync stack)
                  :type 'wrong-type-argument)
    (should-error (podman-lib-run-sync '("podman" "images"))
                  :type 'wrong-type-argument)
    (should-error (podman-lib-dry-run stack) :type 'wrong-type-argument)
    (should-error (podman-lib-run-comint stack :buffer "x")
                  :type 'wrong-type-argument)
    (should-error (podman-lib-run-process stack :buffer "x")
                  :type 'wrong-type-argument)
    (should-error (podman-lib-subcommand '("podman")) :type 'wrong-type-argument)
    (should-error (podman-lib-compose command "up") :type 'wrong-type-argument)
    (should-error (podman-lib-ensure-service command "web")
                  :type 'wrong-type-argument)
    (should-error (podman-lib-service-container command "web")
                  :type 'wrong-type-argument)
    (should-error (podman-lib-run-steps (list stack)
                                        :buffer "x" :label "Test")
                  :type 'wrong-type-argument)
    (should-error (podman-lib-run-steps
                   (list (list :command command)) :buffer "x" :label "Test")
                  :type 'wrong-type-argument)))

;;;; Model: entries

(ert-deftest podman-lib-tests-sync-entries ()
  "The sync entry comes first.  An empty standard error makes no entry."
  (let* ((stack (podman-lib-tests--stack))
         (command (podman-lib-podman stack "ps"))
         (entries (podman-lib--sync-entries command 0 "out\n" "bad\n"))
         (plain (podman-lib--sync-entries command 3 "" "")))
    (should (= (length entries) 2))
    (should (equal (podman-lib-entry-kind (nth 0 entries)) "sync"))
    (should (equal (podman-lib-entry-headline (nth 0 entries))
                   "podman ps (exit 0)"))
    (should (equal (podman-lib-entry-body (nth 0 entries)) "out\n"))
    (should (equal (podman-lib-entry-kind (nth 1 entries)) "stderr"))
    (should (equal (podman-lib-entry-headline (nth 1 entries))
                   "podman ps"))
    (should (equal (podman-lib-entry-body (nth 1 entries)) "bad\n"))
    (should (= (length plain) 1))
    (should (equal (podman-lib-entry-headline (car plain))
                   "podman ps (exit 3)"))
    (should (eq (podman-lib-entry-category (nth 0 entries)) :success))
    (should (eq (podman-lib-entry-category (nth 1 entries)) :failure))
    (should (eq (podman-lib-entry-category (car plain)) :failure))))

(ert-deftest podman-lib-tests-start-and-dry-run-entries ()
  (let* ((stack (podman-lib-tests--stack))
         (command (podman-lib-podman stack "images"))
         (start (podman-lib--start-entry command "*out*" "(dev)"))
         (bare (podman-lib--start-entry command "*out*" nil))
         (tagged (podman-lib--start-entry command "*out*" nil "pytest"))
         (dry (podman-lib--dry-run-entry command " (dev) "))
         (live-start (podman-lib--live-start-entry command))
         (live-end (podman-lib--live-end-entry command 1)))
    (should (equal (podman-lib-entry-kind start) "start"))
    (should (equal (podman-lib-entry-headline start)
                   "(dev) /srv/freezeman/"))
    (should (equal (podman-lib-entry-body start)
                   "podman images\nOutput in #<buffer *out*>\n"))
    (should (equal (podman-lib-entry-headline bare) "/srv/freezeman/"))
    (should (equal (podman-lib-entry-kind tagged) "pytest"))
    (should (equal (podman-lib-entry-kind dry) "dry run"))
    (should (equal (podman-lib-entry-headline dry) "(dev)"))
    (should (equal (podman-lib-entry-body dry) "podman images"))
    (should (equal (podman-lib-entry-kind live-start) "start"))
    (should (equal (podman-lib-entry-headline live-start)
                   "podman images"))
    (should-not (podman-lib-entry-body live-start))
    (should (equal (podman-lib-entry-kind live-end) "sync"))
    (should (equal (podman-lib-entry-headline live-end)
                   "podman images (exit 1)"))
    (should (equal (podman-lib-entry-output-name start) "*out*"))
    (should-not (podman-lib-entry-output-name dry))
    (should (eq (podman-lib-entry-category start) :start))
    (should (eq (podman-lib-entry-category tagged) :start))
    (should (eq (podman-lib-entry-category dry) :note))
    (should (eq (podman-lib-entry-category live-start) :start))
    (should (eq (podman-lib-entry-category live-end) :failure))
    (let ((live-success (podman-lib--live-end-entry command 0)))
      (should (eq (podman-lib-entry-category live-success) :success)))))

;; The host function must give the same text as `prin1' of a live buffer.
(ert-deftest podman-lib-tests-buffer-repr ()
  (let ((buffer (generate-new-buffer "*podman-lib repr*")))
    (unwind-protect
        (let* ((name (buffer-name buffer))
               (repr (podman-lib--buffer-repr name)))
          (should (equal repr (prin1-to-string buffer))))
      (kill-buffer buffer))))

;;;; Model: runs

(defun podman-lib-tests--subscriber-a (_object _event)
  "Subscriber that saves the symbol a."
  (push 'a podman-lib-tests--recorded))

(defun podman-lib-tests--subscriber-b (_object _event)
  "Subscriber that saves the symbol b."
  (push 'b podman-lib-tests--recorded))

(ert-deftest podman-lib-tests-subscribe-order ()
  "A run calls its subscribers in the order of their subscription."
  (let* ((stack (podman-lib-tests--stack))
         (command (podman-lib-podman stack "images"))
         (run (podman-lib-run :command command))
         (podman-lib-tests--recorded nil))
    (podman-lib-subscribe run #'podman-lib-tests--subscriber-a)
    (podman-lib-subscribe run #'podman-lib-tests--subscriber-b)
    (podman-lib-run-handle run '(:stderr "x"))
    ;; Two events, each to two subscribers.
    (should (equal (reverse podman-lib-tests--recorded)
                   '(a b a b)))))

(defun podman-lib-tests--run-with-recorder (&optional quiet)
  "Return a new run of a podman command that saves its events.
If QUIET is non-nil, the run is quiet."
  (let* ((stack (podman-lib-tests--stack))
         (command (podman-lib-podman stack "images"))
         (run (podman-lib-run :command command :quiet quiet)))
    (setq podman-lib-tests--recorded nil)
    (podman-lib-subscribe run #'podman-lib-tests--record)
    run))

(ert-deftest podman-lib-tests-run-stderr ()
  "The standard error adds up in the run, and each piece is an entry."
  (let ((run (podman-lib-tests--run-with-recorder t)))
    (podman-lib-run-handle run '(:stderr "a\n"))
    (podman-lib-run-handle run '(:stderr "b\n"))
    (should (equal (podman-lib-run-stderr run) "a\nb\n"))
    (should (equal (podman-lib-tests--event-names)
                   '(:entry :stderr :entry :stderr)))
    (let ((entry (nth 1 (nth 0 (podman-lib-tests--recorded-events)))))
      (should (equal (podman-lib-entry-kind entry) "stderr"))
      (should (equal (podman-lib-entry-headline entry) "podman images"))
      (should (equal (podman-lib-entry-body entry) "a\n"))
      (should (eq (podman-lib-entry-category entry) :failure)))))

(defun podman-lib-tests--entry-categories ()
  "Return the categories of the saved `:entry' events, oldest first."
  (let ((categories nil))
    (dolist (event (podman-lib-tests--recorded-events))
      (when (eq (car event) :entry)
        (push (podman-lib-entry-category (nth 1 event)) categories)))
    (nreverse categories)))

(ert-deftest podman-lib-tests-run-ended-category ()
  "Exit 0 is a success.  Another exit status or a signal is a failure."
  (pcase-dolist (`(,signaled ,code ,category) '((nil 0 :success)
                                                (nil 2 :failure)
                                                (t 15 :failure)))
    (let ((run (podman-lib-tests--run-with-recorder)))
      (podman-lib-run-handle run (list :ended signaled code))
      (should (equal (podman-lib-tests--entry-categories)
                     (list category))))))

(ert-deftest podman-lib-tests-run-ended ()
  "A run that is not quiet logs its end, adds a status line and ends last."
  (let ((run (podman-lib-tests--run-with-recorder)))
    (podman-lib-run-handle run '(:ended nil 0))
    (should (equal (podman-lib-tests--event-names)
                   '(:entry :status-line :ended)))
    (should (equal (podman-lib-tests--entry-kinds) '("exit 0")))
    (should (equal (nth 1 (nth 1 (podman-lib-tests--recorded-events)))
                   "\nProcess finished: podman images [exit 0]\n"))
    (should (equal (nth 2 (podman-lib-tests--recorded-events))
                   '(:ended 0)))
    (should (eq (podman-lib-run-state run) :exited))
    (should (eql (podman-lib-run-code run) 0))))

(ert-deftest podman-lib-tests-run-ended-quiet ()
  "A quiet run logs only an exit status other than 0 and 1."
  (pcase-dolist (`(,code . ,names) '((0 . (:ended))
                                     (1 . (:ended))
                                     (2 . (:entry :ended))))
    (let ((run (podman-lib-tests--run-with-recorder t)))
      (podman-lib-run-handle run (list :ended nil code))
      (should (equal (podman-lib-tests--event-names) names))
      (should (equal (car (last (podman-lib-tests--recorded-events)))
                     (list :ended code))))))

(ert-deftest podman-lib-tests-run-signaled ()
  "A signal gives the status nil.  A quiet run does not log it."
  (let ((run (podman-lib-tests--run-with-recorder t)))
    (podman-lib-run-handle run '(:ended t 15))
    (should (equal (podman-lib-tests--event-names) '(:ended)))
    (should (equal (car (podman-lib-tests--recorded-events))
                   '(:ended nil)))
    (should (eq (podman-lib-run-state run) :signaled))
    (should (eql (podman-lib-run-code run) 15)))
  (let ((run (podman-lib-tests--run-with-recorder)))
    (podman-lib-run-handle run '(:ended t 15))
    (should (equal (podman-lib-tests--entry-kinds) '("signal 15")))
    (should (equal (podman-lib-tests--event-names)
                   '(:entry :status-line :ended)))))

(ert-deftest podman-lib-tests-run-ended-once ()
  "A second end event changes nothing."
  (let ((run (podman-lib-tests--run-with-recorder t)))
    (podman-lib-run-handle run '(:ended nil 0))
    (podman-lib-run-handle run '(:ended nil 5))
    (should (equal (podman-lib-tests--event-names) '(:ended)))
    (should (eql (podman-lib-run-code run) 0))))

;;;; Model: chains

(defvar podman-lib-tests--statuses nil
  "Exit statuses that `podman-lib-tests--instant-runner' gives, in order.")

(defvar podman-lib-tests--delays nil
  "Delays that `podman-lib-tests--instant-runner' got, newest first.")

(defun podman-lib-tests--instant-runner (chain _step delay)
  "Runner of a chain that ends the step at once with the next status."
  (push delay podman-lib-tests--delays)
  (podman-lib-chain-handle chain '(:started))
  (let* ((status (pop podman-lib-tests--statuses))
         (event (list :exited status)))
    (podman-lib-chain-handle chain event)))

(defun podman-lib-tests--waiting-runner (_chain _step delay)
  "Runner of a chain that saves DELAY and starts nothing, as a timer waits."
  (push delay podman-lib-tests--delays))

(defun podman-lib-tests--chain (steps)
  "Return a chain of STEPS with the instant runner and a recording subscriber."
  (let ((chain (podman-lib-chain
                :steps steps :label "Test"
                :runner #'podman-lib-tests--instant-runner)))
    (setq podman-lib-tests--recorded nil
          podman-lib-tests--delays nil)
    (podman-lib-subscribe chain #'podman-lib-tests--record)
    chain))

(defun podman-lib-tests--steps (count &rest keys)
  "Return COUNT steps of podman commands.  KEYS are for the last step."
  (let ((stack (podman-lib-tests--stack))
        (steps nil))
    (dotimes (index count)
      (let ((command (podman-lib-podman stack "step"
                                        (number-to-string index))))
        (push (if (= index (1- count))
                  (apply #'podman-lib-step :command command keys)
                (podman-lib-step :command command))
              steps)))
    (nreverse steps)))

(defun podman-lib-tests--step-kinds ()
  "Return the kinds of the saved `:step' events, oldest first."
  (let ((kinds nil))
    (dolist (event (podman-lib-tests--recorded-events))
      (when (eq (car event) :step)
        (push (nth 1 event) kinds)))
    (nreverse kinds)))

(ert-deftest podman-lib-tests-chain-passes ()
  "All steps pass: one :step for each, then :done."
  (let* ((chain (podman-lib-tests--chain (podman-lib-tests--steps 3)))
         (podman-lib-tests--statuses '(0 0 0)))
    (podman-lib-chain-start chain)
    (should (equal (podman-lib-tests--step-kinds)
                   '("step 1/3" "step 2/3" "step 3/3")))
    (should (equal (car (last (podman-lib-tests--recorded-events)))
                   '(:done "Test")))
    (should (eq (podman-lib-chain-state chain) :done))
    (should (equal podman-lib-tests--delays '(0 0 0)))
    (let ((first (nth 0 (podman-lib-tests--recorded-events))))
      (should (equal (nth 2 first) "podman step 0"))
      (should (equal (nth 3 first) "podman step 0\n")))))

(ert-deftest podman-lib-tests-chain-retry-then-pass ()
  "A step with :retry runs again, after :retry-delay, until it passes."
  (let* ((steps (podman-lib-tests--steps 1 :retry 3 :retry-delay 2))
         (chain (podman-lib-tests--chain steps))
         (podman-lib-tests--statuses '(1 1 0)))
    (podman-lib-chain-start chain)
    (should (equal (podman-lib-tests--step-kinds)
                   '("step 1/1" "retry 2/3" "retry 3/3")))
    (should (equal (reverse podman-lib-tests--delays) '(0 2 2)))
    (should (eq (podman-lib-chain-state chain) :done))))

(ert-deftest podman-lib-tests-chain-retry-limit ()
  "The chain fails if the last try fails."
  (let* ((steps (podman-lib-tests--steps 1 :retry 2))
         (chain (podman-lib-tests--chain steps))
         (podman-lib-tests--statuses '(1 1)))
    (podman-lib-chain-start chain)
    (should (equal (podman-lib-tests--step-kinds)
                   '("step 1/1" "retry 2/2")))
    (should (equal (reverse podman-lib-tests--delays) '(0 0)))
    (should (equal (podman-lib-tests--entry-kinds) '("steps failed")))
    (should (equal (car (last (podman-lib-tests--recorded-events)))
                   '(:failed "Test" 1 1)))
    (should (eq (podman-lib-chain-state chain) :failed))))

(ert-deftest podman-lib-tests-chain-step-fails ()
  "A step with no :retry that fails stops the chain."
  (let* ((chain (podman-lib-tests--chain (podman-lib-tests--steps 3)))
         (podman-lib-tests--statuses '(0 3 0)))
    (podman-lib-chain-start chain)
    (should (equal (podman-lib-tests--step-kinds)
                   '("step 1/3" "step 2/3")))
    (let ((entry (nth 1 (nth 2 (podman-lib-tests--recorded-events)))))
      (should (equal (podman-lib-entry-kind entry) "steps failed"))
      (should (equal (podman-lib-entry-headline entry) "step 2/3")))
    (should (equal (car (last (podman-lib-tests--recorded-events)))
                   '(:failed "Test" 2 3)))
    (should (equal podman-lib-tests--statuses '(0)))
    (should (eq (podman-lib-chain-state chain) :failed))))

(ert-deftest podman-lib-tests-chain-signal ()
  "A step that a signal ended has the status nil and fails."
  (let* ((chain (podman-lib-tests--chain (podman-lib-tests--steps 2)))
         (podman-lib-tests--statuses '(nil)))
    (podman-lib-chain-start chain)
    (should (eq (podman-lib-chain-state chain) :failed))
    (should (equal (podman-lib-tests--step-kinds) '("step 1/2")))))

(ert-deftest podman-lib-tests-chain-retry-announced-at-start ()
  "A retry has no :step event until the runner tells its start."
  (let* ((steps (podman-lib-tests--steps 1 :retry 3 :retry-delay 2))
         (chain (podman-lib-tests--chain steps)))
    (setf (podman-lib-chain-runner chain)
          #'podman-lib-tests--waiting-runner)
    (podman-lib-chain-start chain)
    (should (null (podman-lib-tests--step-kinds)))
    (podman-lib-chain-handle chain '(:started))
    (podman-lib-chain-handle chain '(:exited 1))
    (should (equal (podman-lib-tests--step-kinds) '("step 1/1")))
    (should (equal podman-lib-tests--delays '(2 0)))
    (podman-lib-chain-handle chain '(:started))
    (should (equal (podman-lib-tests--step-kinds)
                   '("step 1/1" "retry 2/3")))))

(ert-deftest podman-lib-tests-chain-needs-steps ()
  (should-error (podman-lib-chain :steps nil :label "x")
                :type 'wrong-type-argument)
  (should-error (podman-lib-chain :steps '(a) :label "x")
                :type 'wrong-type-argument))

;;;; Controller: synchronous lookups

(ert-deftest podman-lib-tests-sync-stderr ()
  "A lookup logs its standard error and deletes the temporary file."
  (podman-lib-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-lib-tests--with-ps '("a_db_1") "Error: boom\n" calls
        (should (equal (podman-lib-project-containers
                        (podman-lib-tests--stack))
                       '("a_db_1")))
        (should-not (file-exists-p (car calls)))
        (let ((events (podman-lib-tests--events-text "freezeman")))
          (should (string-match-p "^\\[sync\\] [0-9:.]+ podman ps .*(exit 0)\na_db_1\n"
                                  events))
          (should (string-match-p "^\\[stderr\\] [0-9:.]+ podman ps .*\nError: boom\n"
                                  events)))))))

(ert-deftest podman-lib-tests-sync-no-stderr ()
  "An empty standard error makes no [stderr] entry."
  (podman-lib-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-lib-tests--with-ps '("a_db_1") "" calls
        (podman-lib-project-containers (podman-lib-tests--stack))
        (let ((events (podman-lib-tests--events-text "freezeman")))
          (should-not (string-match-p "\\[stderr\\]" events)))))))

(ert-deftest podman-lib-tests-sync-result ()
  "The result has the status, the output and the standard error."
  (podman-lib-tests--with-events
    (let ((calls (cons nil nil))
          (command (podman-lib-podman (podman-lib-tests--stack) "ps")))
      (podman-lib-tests--with-ps '("a") "warn\n" calls
        (let ((result (podman-lib-run-sync command)))
          (should (podman-lib-result-p result))
          (should (eql (podman-lib-result-status result) 0))
          (should (equal (podman-lib-result-output result) "a\n"))
          (should (equal (podman-lib-result-stderr result) "warn\n"))
          (should (podman-lib-result-ok-p result)))))))

(ert-deftest podman-lib-tests-project-containers-all ()
  "ALL adds -a, and the label has the project."
  (podman-lib-tests--with-events
    (let ((calls (cons nil nil))
          (stack (podman-lib-stack :workdir "/srv/x/" :project "proj")))
      (podman-lib-tests--with-ps '("a_db_1") "" calls
        (podman-lib-project-containers stack :all t)
        (should (equal (cdr calls)
                       '("ps" "-a" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=proj")))))))

(ert-deftest podman-lib-tests-services ()
  "podman-compose config --services gives the names, one on each line."
  (podman-lib-tests--with-events
    (let ((calls (cons nil nil))
          (stack (podman-lib-tests--stack)))
      (podman-lib-tests--with-ps '("db" "dev") "" calls
        (should (equal (podman-lib-services stack) '("db" "dev")))
        (should (equal (cdr calls)
                       '("-f" "/srv/freezeman/c.yaml"
                         "config" "--services")))))))

(defun podman-lib-tests--fail-process (&rest _args)
  "Stub of `call-process' that exits with status 1."
  1)

(ert-deftest podman-lib-tests-services-fail ()
  "A failed podman-compose config is a `user-error'."
  (podman-lib-tests--with-events
    (let ((stack (podman-lib-tests--stack)))
      (cl-letf (((symbol-function 'call-process)
                 #'podman-lib-tests--fail-process)
                ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
        (should-error (podman-lib-services stack) :type 'user-error)))))

(ert-deftest podman-lib-tests-service-container ()
  "The name comes from the labels of the project and of the service."
  (podman-lib-tests--with-events
    (let ((calls (cons nil nil))
          (stack (podman-lib-tests--stack)))
      (podman-lib-tests--with-ps '("freezeman_dev_1") "" calls
        (should (equal (podman-lib-service-container stack "dev")
                       "freezeman_dev_1"))
        (should (member "label=io.podman.compose.project=freezeman" (cdr calls)))
        (should (member "label=com.docker.compose.service=dev" (cdr calls)))))
    (let ((calls (cons nil nil))
          (stack (podman-lib-tests--stack)))
      (podman-lib-tests--with-ps nil "" calls
        (should-error (podman-lib-service-container stack "dev")
                      :type 'user-error)))))

(ert-deftest podman-lib-tests-ensure-service ()
  "A running service needs no \"up\".  Else \"up\" starts only that service."
  (let ((stack (podman-lib-stack :workdir "/srv/x/" :files '("c.yaml")))
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (dolist (case '(("running,a=1,com.docker.compose.service=web,b=2,\n" . nil)
                    ("running,com.docker.compose.service=webx,\n" . t)
                    ("exited,com.docker.compose.service=web,\n" . t)
                    ("" . t)))
      (podman-lib-tests--with-events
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
            (podman-lib-ensure-service stack "web"))
          (if (cdr case)
              (progn
                (should (equal (last up-args 3) '("up" "-d" "--no-recreate")))
                (should-not (member "web" up-args)))
            (should-not up-args)))))
    (podman-lib-tests--with-events
      (cl-letf (((symbol-function 'executable-find) #'identity)
                ((symbol-function 'call-process)
                 (lambda (_program _infile _destination _display &rest args)
                   (if (member "up" args) 1 0))))
        (should-error (podman-lib-ensure-service stack "web")
                      :type 'user-error)))))

(ert-deftest podman-lib-tests-ensure-service-shows-up ()
  "The output of \"up\" goes to the events buffer while \"up\" runs."
  (let ((stack (podman-lib-stack :workdir "/srv/x/" :files '("c.yaml")))
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (podman-lib-tests--with-events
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
          (podman-lib-ensure-service stack "web"))
        (let ((events (get-buffer "*podman-lib events: x*")))
          (should (eq up-destination events))
          (should up-display)
          (should (equal up-directory "/srv/x/"))
          (should (buffer-local-value 'window-point-insertion-type events)))
        (let ((text (podman-lib-tests--events-text "x")))
          (should (string-match-p
                   (concat "^\\[start\\] [0-9:.]+ .* up -d --no-recreate\n"
                           "line 1\nline 2\n"
                           "\\[sync\\] [0-9:.]+ .* up -d --no-recreate (exit 0)$")
                   text)))))))

;;;; View and Controller: the events buffer

(ert-deftest podman-lib-tests-events-entry-format ()
  "Two dry runs make two entries with the quoted commands."
  (podman-lib-tests--with-events
    (let* ((stack (podman-lib-stack :workdir "/srv/free man/"
                                    :files '("c.yaml")))
           (images (podman-lib-podman stack "images"))
           (up (podman-lib-compose stack "up" "-d" "db")))
      (podman-lib-dry-run images :detail "(dev)")
      (podman-lib-dry-run up :detail "(dev)"))
    (let* ((text (podman-lib-tests--events-text "free man"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 2))
      (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
      (should (string-match-p "^podman images$" text))
      (should (string-match-p
               "^podman-compose -f /srv/free\\\\ man/c.yaml up -d db$"
               text)))))

(ert-deftest podman-lib-tests-events-two-checkouts ()
  (podman-lib-tests--with-events
    (let* ((stack-a (podman-lib-stack :workdir "/srv/a/"))
           (stack-b (podman-lib-stack :workdir "/srv/b/"))
           (images (podman-lib-podman stack-a "images"))
           (volumes (podman-lib-podman stack-b "volume" "ls")))
      (podman-lib-dry-run images :detail "(dev)")
      (podman-lib-dry-run volumes :detail "(dev)"))
    (let ((a (podman-lib-tests--events-text "a"))
          (b (podman-lib-tests--events-text "b")))
      (should (string-match-p "podman images" a))
      (should-not (string-match-p "volume" a))
      (should (string-match-p "podman volume ls" b))
      (should-not (string-match-p "images" b)))
    (with-current-buffer "*podman-lib events: a*"
      (should (derived-mode-p 'podman-lib-events-mode))
      (should buffer-read-only))))

(ert-deftest podman-lib-tests-events-tag-face ()
  "The face of the tag shows the category.  The headline has no tag face."
  (podman-lib-tests--with-events
    (let* ((stack (podman-lib-stack :workdir "/srv/a/"))
           (command (podman-lib-podman stack "ps"))
           (start (podman-lib--start-entry command "*pr-out*" nil))
           (failed (car (podman-lib--sync-entries command 3 "" ""))))
      (podman-lib--log "/srv/a/" start)
      (podman-lib--log "/srv/a/" failed))
    (with-current-buffer "*podman-lib events: a*"
      (goto-char (point-min))
      (should (eq (get-text-property (point) 'face) 'podman-lib-tag-start))
      (should (eq (get-text-property (+ (point) 6) 'face)
                  'podman-lib-tag-start))
      (should-not (get-text-property (+ (point) 7) 'face))
      (search-forward "[sync]")
      (let ((tag-start (match-beginning 0)))
        (should (eq (get-text-property tag-start 'face)
                    'podman-lib-tag-failure))))))

(ert-deftest podman-lib-tests-events-output-button ()
  "The printed output buffer of a start entry is a button.  A dry run has none."
  (podman-lib-tests--with-events
    (let* ((stack (podman-lib-stack :workdir "/srv/a/"))
           (command (podman-lib-podman stack "ps"))
           (start (podman-lib--start-entry command "*pr-out*" nil)))
      (podman-lib--log "/srv/a/" start)
      (podman-lib-dry-run command :detail "(dev)"))
    (with-current-buffer "*podman-lib events: a*"
      (goto-char (point-min))
      (search-forward "#<buffer *pr-out*>")
      (let* ((match-start (match-beginning 0))
             (match-end (match-end 0))
             (button (button-at match-start)))
        (should button)
        (should (eq (button-type button) 'podman-lib-output))
        (should (= (button-start button) match-start))
        (should (= (button-end button) match-end))
        (should (equal (button-get button 'podman-lib-output-name)
                       "*pr-out*")))
      (search-forward "[dry run]")
      (let ((dry-start (match-beginning 0)))
        (should-not (next-button dry-start))))))

(ert-deftest podman-lib-tests-events-output-button-push ()
  "Pushing the button shows the output buffer, or fails if it is gone."
  (podman-lib-tests--with-events
    (let* ((stack (podman-lib-stack :workdir "/srv/a/"))
           (command (podman-lib-podman stack "ps"))
           (start (podman-lib--start-entry command "*pr-out*" nil))
           (output (get-buffer-create "*pr-out*")))
      (unwind-protect
          (progn
            (podman-lib--log "/srv/a/" start)
            (with-current-buffer "*podman-lib events: a*"
              (let ((button (next-button (point-min))))
                (push-button (button-start button))))
            (should (eq (window-buffer (selected-window)) output))
            (kill-buffer output)
            (with-current-buffer "*podman-lib events: a*"
              (let ((button (next-button (point-min))))
                (should-error (push-button (button-start button))
                              :type 'user-error))))
        (when (buffer-live-p output)
          (kill-buffer output))))))

(ert-deftest podman-lib-tests-log-entry ()
  "A caller adds its own entry with `podman-lib-log'."
  (podman-lib-tests--with-events
    (let ((stack (podman-lib-stack :workdir "/srv/a/")))
      (podman-lib-log stack :kind "psql" :headline "(db)" :body "line")
      (let ((text (podman-lib-tests--events-text "a")))
        (should (string-match-p "\\`\\[psql\\] [0-9:.]+ (db)\nline\n\\'"
                                text))))))

;;;; Controller: processes

(defun podman-lib-tests--wait-ended ()
  "Wait until the saved events have an `:ended' event."
  (with-timeout (30 (error "The process did not end"))
    (while (not (assq :ended podman-lib-tests--recorded))
      (accept-process-output nil 0.1))))

(defun podman-lib-tests--comint-buffer ()
  "Return a new buffer in `comint-mode', like the buffer of a command."
  (let ((buffer (generate-new-buffer " *pr-test-output*")))
    (with-current-buffer buffer
      (comint-mode))
    buffer))

(defmacro podman-lib-tests--with-sh-run (spec &rest body)
  "Run sh in a temporary directory, wait for its end, and run BODY.
SPEC is (RUN BUFFER WORKDIR SCRIPT KEYS...).  BODY has RUN, the output
BUFFER and the WORKDIR bound.  The macro cleans up."
  (declare (indent 1))
  (let ((script (nth 3 spec))
        (keys (nthcdr 4 spec)))
    `(podman-lib-tests--with-sh
       (let* ((,(nth 1 spec) (podman-lib-tests--comint-buffer))
              (,(nth 2 spec) (file-name-as-directory
                              (make-temp-file "pr-run-" t)))
              (command (podman-lib-tests--sh ,(nth 2 spec) "-c" ,script))
              (podman-lib-tests--recorded nil)
              (,(nth 0 spec) (podman-lib-run-process
                              command :buffer ,(nth 1 spec) :type 'pipe
                              ,@keys)))
         (podman-lib-subscribe ,(nth 0 spec) #'podman-lib-tests--record)
         (unwind-protect
             (progn
               (podman-lib-tests--wait-ended)
               ,@body)
           (kill-buffer ,(nth 1 spec))
           (delete-directory ,(nth 2 spec) t))))))

(ert-deftest podman-lib-tests-run-process-ended ()
  "A subscriber gets the exit status, and the run has its process."
  (skip-unless (executable-find "sh"))
  (podman-lib-tests--with-events
    (podman-lib-tests--with-sh-run (run buffer workdir "exit 3")
      (should (podman-lib-run-p run))
      (should (processp (podman-lib-run-process-of run)))
      (should (equal (car podman-lib-tests--recorded) '(:ended 3)))
      (should (eql (podman-lib-run-code run) 3)))))

(ert-deftest podman-lib-tests-finish-quiet ()
  "A quiet process gets no status line in its buffer."
  (skip-unless (executable-find "sh"))
  (dolist (quiet '(t nil))
    (podman-lib-tests--with-events
      (podman-lib-tests--with-sh-run (run buffer workdir "exit 0"
                                          :quiet quiet)
        (should (equal (car podman-lib-tests--recorded) '(:ended 0)))
        (with-current-buffer buffer
          (if quiet
              (should (string-empty-p (buffer-string)))
            (should (string-match-p "Process finished"
                                    (buffer-string)))))))))

(ert-deftest podman-lib-tests-finish-quiet-log ()
  "A quiet process is logged only if it exits with a status other than 0 or 1."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,code . ,logged) '((0 . nil) (1 . nil) (2 . t)))
    (podman-lib-tests--with-events
      (let ((script (format "exit %d" code)))
        (podman-lib-tests--with-sh-run (run buffer workdir script
                                            :quiet t)
          (let ((name (file-name-nondirectory
                       (directory-file-name workdir))))
            ;; With no entry, the events buffer does not exist.
            (if logged
                (let ((events (podman-lib-tests--events-text name))
                      (entry (format "^\\[exit %d\\] " code)))
                  (should (string-match-p entry events)))
              (should-not (get-buffer
                           (format "*podman-lib events: %s*" name))))))))))

(ert-deftest podman-lib-tests-stderr-shown ()
  "The standard error goes to the run, the events buffer and the command buffer."
  (skip-unless (executable-find "sh"))
  (podman-lib-tests--with-events
    (podman-lib-tests--with-sh-run (run buffer workdir
                                        "echo out; echo oops >&2")
      (let ((name (file-name-nondirectory (directory-file-name workdir))))
        (should (equal (podman-lib-run-stderr run) "oops\n"))
        (should (string-match-p "^\\[stderr\\] [0-9:.]+ sh -c .*\noops\n"
                                (podman-lib-tests--events-text name)))
        (with-current-buffer buffer
          (should (string-match-p "oops" (buffer-string)))
          (should (string-match-p "out" (buffer-string))))))))

(ert-deftest podman-lib-tests-stderr-raw ()
  "With `raw' output, the buffer has only the standard output."
  (skip-unless (executable-find "sh"))
  (podman-lib-tests--with-events
    (podman-lib-tests--with-sh-run (run buffer workdir
                                        "echo out; echo oops >&2; exit 2"
                                        :output 'raw :quiet t)
      (should (equal (podman-lib-run-stderr run) "oops\n"))
      (should (eq (car (car podman-lib-tests--recorded)) :ended))
      (with-current-buffer buffer
        (should (equal (buffer-string) "out\n"))))))

(ert-deftest podman-lib-tests-send-chunk ()
  "The backup goes to the process in chunks, then the standard input closes."
  (let* ((file (make-temp-file "podman-lib-tests-backup"))
         (podman-lib-chunk-size 4)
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
            (podman-lib--send-chunk 'process file 0)
            (while timers
              (let ((timer (pop timers)))
                (apply (car timer) (cdr timer)))))
          (should (equal (nreverse sent) '("abcd" "efgh" "ij")))
          (should (= eof 1)))
      (delete-file file))))

(ert-deftest podman-lib-tests-run-steps-stop ()
  "The chain stops at the first step that fails and logs it."
  (skip-unless (executable-find "sh"))
  (podman-lib-tests--with-sh
    (podman-lib-tests--with-events
      (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
             (root (file-name-as-directory (make-temp-file "pr-steps-" t)))
             (first (podman-lib-tests--sh root "-c" "echo first"))
             (failing (podman-lib-tests--sh root "-c" "exit 3"))
             (never (podman-lib-tests--sh root "-c" "echo never"))
             (steps (list (podman-lib-step :command first)
                          (podman-lib-step :command failing)
                          (podman-lib-step :command never)))
             (name "*podman-lib-tests-steps*")
             (root-name (file-name-nondirectory (directory-file-name root))))
        (unwind-protect
            (let ((chain (podman-lib-run-steps steps :buffer name
                                               :label "Test")))
              (should (podman-lib-chain-p chain))
              (should (equal (podman-lib-chain-steps chain) steps))
              (with-timeout (30 (error "The steps did not stop"))
                (while (not (let ((buffer (get-buffer
                                           (format "*podman-lib events: %s*"
                                                   root-name))))
                              (and buffer
                                   (with-current-buffer buffer
                                     (string-match-p "\\[steps failed\\]"
                                                     (buffer-string))))))
                  (accept-process-output nil 0.1)))
              (should (eq (podman-lib-chain-state chain) :failed))
              (let ((events (podman-lib-tests--events-text root-name))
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

(ert-deftest podman-lib-tests-run-steps-pass ()
  "A chain whose steps pass ends in the state :done."
  (skip-unless (executable-find "sh"))
  (podman-lib-tests--with-sh
    (podman-lib-tests--with-events
      (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
             (root (file-name-as-directory (make-temp-file "pr-steps-" t)))
             (one (podman-lib-tests--sh root "-c" "echo one"))
             (two (podman-lib-tests--sh root "-c" "echo two"))
             (steps (list (podman-lib-step :command one)
                          (podman-lib-step :command two)))
             (name "*podman-lib-tests-steps-pass*"))
        (unwind-protect
            (let ((chain (podman-lib-run-steps steps :buffer name
                                               :label "Test")))
              (with-timeout (30 (error "The steps did not end"))
                (while (not (eq (podman-lib-chain-state chain) :done))
                  (accept-process-output nil 0.1)))
              (let ((output (with-current-buffer name (buffer-string))))
                (should (string-match-p "one" output))
                (should (string-match-p "two" output))))
          (delete-directory root t)
          (let ((kill-buffer-query-functions nil))
            (kill-buffer name)))))))

(ert-deftest podman-lib-tests-tramp-shell ()
  "The shell runs bash in the directory of the container."
  (let ((shell-calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'shell)
                   (lambda (buffer program)
                     (let ((directory (buffer-local-value 'default-directory
                                                          buffer)))
                       (push (list (buffer-name buffer) program directory)
                             shell-calls)))))
          (podman-lib-tramp-shell "proj_dev_1" :directory "/srv/x/"
                                  :buffer "*pr-test-shell*")
          (should (equal shell-calls
                         '(("*pr-test-shell*" "/bin/bash"
                            "/podman:proj_dev_1:/srv/x/")))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer "*pr-test-shell*")))))

;;;; Tracked exec commands

(ert-deftest podman-lib-tests-exec-id-words ()
  "An id adds -e PODMAN_LIB_ID=ID after exec, and a stop command."
  (let* ((stack (podman-lib-tests--stack))
         (cmd (podman-lib-exec stack :service "dev" :tty nil
                               :container-workdir "/w" :flags '("-u" "x")
                               :command '("ls") :id "my-id_1"))
         (plain (podman-lib-exec stack :service "dev" :command '("ls"))))
    (should (equal (podman-lib-command-words cmd)
                   '("podman-compose" "-f" "/srv/freezeman/c.yaml" "exec"
                     "-e" "PODMAN_LIB_ID=my-id_1" "-T" "-u" "x"
                     "--workdir" "/w" "dev" "ls")))
    (should (equal (podman-lib-command-id cmd) "my-id_1"))
    (should (podman-lib-command-stop cmd))
    (should-not (podman-lib-command-id plain))
    (should-not (podman-lib-command-stop plain))))

(ert-deftest podman-lib-tests-exec-invalid-id ()
  "An id with a character that a shell reads is an error."
  (let ((stack (podman-lib-tests--stack)))
    (dolist (id '("a b" "a;b" "a=b" "a$b" ""))
      (should-error (podman-lib-exec stack :service "dev" :command '("ls")
                                     :id id)))
    (should-error (podman-lib-stop-command stack "dev" "a b"))))

(ert-deftest podman-lib-tests-stop-command ()
  "The stop command is an exec with no pty, no id and the script."
  (let* ((stack (podman-lib-tests--stack))
         (stop (podman-lib-stop-command stack "db" "my-id"))
         (words (podman-lib-command-words stop))
         (script (car (last words))))
    (should (equal (seq-take words 5)
                   '("podman-compose" "-f" "/srv/freezeman/c.yaml" "exec"
                     "-T")))
    (should (equal (seq-subseq words -4 -1) '("db" "sh" "-c")))
    (should (string-match-p "grep -qsxz PODMAN_LIB_ID=my-id " script))
    (should (string-match-p "kill -TERM" script))
    (should-not (member "-e" words))
    (should-not (podman-lib-command-id stop))
    (should-not (podman-lib-command-stop stop))))

(ert-deftest podman-lib-tests-command-ids ()
  "The scan finds ids in the words and in quoted shell strings."
  (let* ((stack (podman-lib-tests--stack))
         (one (podman-lib-exec stack :service "dev" :command '("ls")
                               :id "id-one"))
         (line (podman-lib-command-line one)))
    (should (equal (podman-lib-command-ids
                    (podman-lib-command-words one))
                   '("id-one")))
    ;; `shell-quote-argument' puts a \ before the =.
    (should (equal (podman-lib-command-ids (list "/bin/bash" "-c" line))
                   '("id-one")))
    (should (equal (podman-lib-command-ids
                    '("x \"PODMAN_LIB_ID=win-id\" y"
                      "PODMAN_LIB_ID^=caret-id"
                      "PODMAN_LIB_ID=win-id"))
                   '("win-id" "caret-id")))
    (should-not (podman-lib-command-ids '("podman-compose" "exec" "dev")))
    (should-not (podman-lib-command-ids nil))))

(defmacro podman-lib-tests--with-tracking (&rest body)
  "Run BODY with an empty registry, and remove the hooks afterward."
  (declare (indent 0))
  `(let ((podman-lib--tracked (make-hash-table :test 'equal)))
     (unwind-protect
         (podman-lib-tests--with-events
           ,@body)
       (remove-hook 'kill-buffer-hook #'podman-lib--stop-on-kill-buffer)
       (remove-hook 'kill-emacs-hook #'podman-lib--stop-on-kill-emacs))))

(defun podman-lib-tests--process-with-id (id)
  "Return a live process whose command mentions the id ID."
  (make-process :name "pr-test-tracked" :noquery t
                :command (list "sh" "-c" "sleep 30"
                               (concat "PODMAN_LIB_ID=" id))))

(ert-deftest podman-lib-tests-track ()
  "Tracking records the stop command and adds the hooks once."
  (podman-lib-tests--with-tracking
    (let* ((stack (podman-lib-tests--stack))
           (cmd (podman-lib-exec stack :service "dev" :command '("ls")
                                 :id "tr-1"))
           (plain (podman-lib-exec stack :service "dev" :command '("ls"))))
      (should (eq (podman-lib-track cmd) cmd))
      (podman-lib-track cmd)
      (should (eq (gethash "tr-1" podman-lib--tracked)
                  (podman-lib-command-stop cmd)))
      (should (= (cl-count #'podman-lib--stop-on-kill-buffer
                           kill-buffer-hook)
                 1))
      (should (memq #'podman-lib--stop-on-kill-emacs kill-emacs-hook))
      (podman-lib-track plain)
      (should (= (hash-table-count podman-lib--tracked) 1)))))

(ert-deftest podman-lib-tests-stop-on-kill-buffer ()
  "Killing the buffer of a live tracked process runs its stop command."
  (podman-lib-tests--with-tracking
    (let* ((stack (podman-lib-tests--stack))
           (cmd (podman-lib-exec stack :service "dev" :command '("ls")
                                 :id "kb-1"))
           (stopped nil)
           (process (podman-lib-tests--process-with-id "kb-1"))
           (buffer (generate-new-buffer " *pr-test-kb*")))
      (podman-lib-track cmd)
      (set-process-buffer process buffer)
      (unwind-protect
          (cl-letf (((symbol-function 'podman-lib-run-sync)
                     (lambda (stop) (push stop stopped))))
            (with-current-buffer buffer
              (podman-lib--stop-on-kill-buffer))
            (should (equal stopped (list (podman-lib-command-stop cmd))))
            (let ((text (podman-lib-tests--events-text "freezeman")))
              (should (string-match-p "\\[stop\\].* kb-1" text)))
            ;; A buffer with no process, or a dead process, stops nothing.
            (setq stopped nil)
            (with-temp-buffer
              (podman-lib--stop-on-kill-buffer))
            (delete-process process)
            (podman-lib--stop-process process)
            (should-not stopped))
        (when (process-live-p process)
          (delete-process process))
        (kill-buffer buffer)))))

(ert-deftest podman-lib-tests-stop-on-kill-emacs ()
  "Exit runs the stop command once for each tracked id of the live processes."
  (podman-lib-tests--with-tracking
    (let* ((stack (podman-lib-tests--stack))
           (tracked (podman-lib-exec stack :service "dev" :command '("ls")
                                     :id "ke-1"))
           (stopped nil)
           (process-a (podman-lib-tests--process-with-id "ke-1"))
           (process-b (podman-lib-tests--process-with-id "ke-1"))
           ;; The id ke-2 is not tracked.
           (process-c (podman-lib-tests--process-with-id "ke-2")))
      (podman-lib-track tracked)
      (unwind-protect
          (cl-letf (((symbol-function 'podman-lib-run-sync)
                     (lambda (stop) (push stop stopped))))
            (podman-lib--stop-on-kill-emacs)
            (should (equal stopped (list (podman-lib-command-stop tracked)))))
        (dolist (process (list process-a process-b process-c))
          (when (process-live-p process)
            (delete-process process)))))))

(ert-deftest podman-lib-tests-stop-error-is-contained ()
  "An error of the stop command does not reach `kill-emacs' or `kill-buffer'."
  (podman-lib-tests--with-tracking
    (let* ((stack (podman-lib-tests--stack))
           (cmd (podman-lib-exec stack :service "dev" :command '("ls")
                                 :id "er-1")))
      (podman-lib-track cmd)
      (cl-letf (((symbol-function 'podman-lib-run-sync)
                 (lambda (_stop) (user-error "podman is not installed"))))
        (podman-lib--stop-id "er-1")))))

;;;; Controller: launchers that take a shell string

(defvar podman-lib-tests--launches nil
  "Calls of the stubbed launchers, newest first.
Each call is (FUNCTION DEFAULT-DIRECTORY . ARGS).")

(defun podman-lib-tests--stub-launcher (function)
  "Return a stub of the launcher FUNCTION that saves its calls.
The stub returns the buffer \"*pr-compilation*\", as `compile' returns its
buffer."
  (lambda (&rest args)
    (push (append (list function default-directory) args)
          podman-lib-tests--launches)
    (get-buffer-create "*pr-compilation*")))

(defmacro podman-lib-tests--with-launchers (&rest body)
  "Run BODY with stubs of `async-shell-command' and `compile'.
`executable-find' finds each program.  Each id is tracked in an empty
registry."
  (declare (indent 0))
  `(let ((podman-lib-tests--launches nil)
         (async-stub (podman-lib-tests--stub-launcher
                      'async-shell-command))
         (compile-stub (podman-lib-tests--stub-launcher 'compile)))
     (podman-lib-tests--with-tracking
       (cl-letf (((symbol-function 'async-shell-command) async-stub)
                 ((symbol-function 'compile) compile-stub)
                 ((symbol-function 'executable-find)
                  (lambda (_program) "/bin/x")))
         (unwind-protect
             (progn ,@body)
           (dolist (name '("*pr-out*" "*pr-compilation*"))
             (when (get-buffer name)
               (kill-buffer name))))))))

(ert-deftest podman-lib-tests-async-shell-command ()
  "The launcher gets the line in the directory, logs the kind and tracks."
  (podman-lib-tests--with-launchers
    (let* ((stack (podman-lib-tests--stack))
           (cmd (podman-lib-exec stack :service "dev" :command '("ls")
                                 :id "as-1"))
           (line (podman-lib-command-line cmd))
           (output (get-buffer-create "*pr-out*"))
           (returned (podman-lib-async-shell-command
                      cmd :buffer "*pr-out*" :kind "npm start"
                      :detail "(dev)"))
           (text (podman-lib-tests--events-text "freezeman")))
      (should (eq returned output))
      (should (equal podman-lib-tests--launches
                     (list (list 'async-shell-command "/srv/freezeman/"
                                 line "*pr-out*"))))
      (should (string-match-p
               "^\\[npm start\\] [0-9:.]+ (dev) /srv/freezeman/$" text))
      (should (string-search (concat line "\nOutput in #<buffer *pr-out*>\n") text))
      (should (eq (gethash "as-1" podman-lib--tracked)
                  (podman-lib-command-stop cmd))))))

(ert-deftest podman-lib-tests-async-shell-command-directory ()
  "DIRECTORY replaces the directory of the command.  The kind is start."
  (podman-lib-tests--with-launchers
    (let* ((stack (podman-lib-tests--stack))
           (cmd (podman-lib-podman stack "ps")))
      (podman-lib-async-shell-command cmd :buffer "*pr-out*"
                                      :directory "/elsewhere/")
      (should (equal (nth 1 (car podman-lib-tests--launches))
                     "/elsewhere/"))
      (should (string-match-p
               "^\\[start\\] [0-9:.]+ /srv/freezeman/$"
               (podman-lib-tests--events-text "freezeman"))))))

(ert-deftest podman-lib-tests-compile ()
  "`compile' gets the line in DIRECTORY.  Return its buffer."
  (podman-lib-tests--with-launchers
    (let* ((stack (podman-lib-tests--stack))
           (cmd (podman-lib-exec stack :service "dev" :command '("pytest")
                                 :id "co-1"))
           (line (podman-lib-command-line cmd))
           (returned (podman-lib-compile cmd :directory "/b/"
                                         :kind "pytest" :detail "(dev) t"))
           (text (podman-lib-tests--events-text "freezeman")))
      (should (eq returned (get-buffer "*pr-compilation*")))
      (should (equal podman-lib-tests--launches
                     (list (list 'compile "/b/" line))))
      (should (string-match-p
               "^\\[pytest\\] [0-9:.]+ (dev) t /srv/freezeman/$" text))
      (should (gethash "co-1" podman-lib--tracked)))))

(defun podman-lib-tests--compilation-name (_name-of-mode)
  "Return the name of the stub compilation buffer."
  "*pr-compilation*")

(ert-deftest podman-lib-tests-compile-output-name ()
  "The start entry names the buffer that `compile' will use."
  (podman-lib-tests--with-launchers
    (let* ((compilation-buffer-name-function
            #'podman-lib-tests--compilation-name)
           (stack (podman-lib-tests--stack))
           (cmd (podman-lib-exec stack :service "dev" :command '("pytest")
                                 :id "co-2"))
           (line (podman-lib-command-line cmd))
           (_returned (podman-lib-compile cmd :directory "/b/"))
           (text (podman-lib-tests--events-text "freezeman"))
           (expected (concat line "\nOutput in #<buffer *pr-compilation*>\n")))
      (should (string-search expected text)))))

(ert-deftest podman-lib-tests-launchers-need-program ()
  "A missing program signals `user-error' and starts no launcher."
  (podman-lib-tests--with-launchers
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (let* ((stack (podman-lib-tests--stack))
             (cmd (podman-lib-exec stack :service "dev" :command '("ls")
                                   :id "np-1")))
        (should-error (podman-lib-async-shell-command cmd)
                      :type 'user-error)
        (should-error (podman-lib-compile cmd) :type 'user-error)
        (should-not podman-lib-tests--launches)
        (should (= (hash-table-count podman-lib--tracked) 0))))))

(ert-deftest podman-lib-tests-stop-script-on-host ()
  "The stop script ends the processes with the id, and no other."
  (skip-unless (file-directory-p "/proc/self"))
  (skip-unless (executable-find "sh"))
  (skip-unless (executable-find "grep"))
  (skip-unless (executable-find "sleep"))
  (let* ((stack (podman-lib-tests--stack))
         (stop (podman-lib-stop-command stack "dev" "host-kill-1"))
         (script (car (last (podman-lib-command-words stop))))
         (victim (let ((process-environment
                        (cons "PODMAN_LIB_ID=host-kill-1"
                              process-environment)))
                   (make-process :name "pr-victim" :noquery t
                                 :command '("sleep" "60"))))
         (bystander (let ((process-environment
                           (cons "PODMAN_LIB_ID=host-keep-2"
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

;;; podman-lib-tests.el ends here
