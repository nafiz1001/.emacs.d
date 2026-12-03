;;; podman-runner-tests.el --- Tests for podman-runner.el -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/podman-runner -l lisp/podman-runner/podman-runner-tests.el -f ert-run-tests-batch-and-exit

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
  "Return \"sh\", the program of each command in `podman-runner-tests--with-sh'."
  "sh")

;; A command type gives the program podman or podman-compose.  The
;; process tests run sh, so that they need no podman.  One stub of
;; `podman-runner--program' gives the words, the headline and the program
;; check.  The stub covers the whole body, because the sentinels run
;; while the test waits for the process.
(defmacro podman-runner-tests--with-sh (&rest body)
  "Run BODY where the program of each command is sh."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'podman-runner--program)
              #'podman-runner-tests--sh-program))
     ,@body))

(defun podman-runner-tests--sh-command (workdir &rest args)
  "Return a command that runs \"sh ARGS\" in WORKDIR.
Use it in `podman-runner-tests--with-sh'."
  (podman-runner--make-podman-command :args args :workdir workdir))

(defun podman-runner-tests--stack (&optional workdir)
  "Return a stack in WORKDIR (default /srv/freezeman/) with one file."
  (podman-runner-stack :workdir (or workdir "/srv/freezeman/")
                       :files '("c.yaml") :project "freezeman"))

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
    (should (equal (podman-runner-shell-command compose)
                   (concat "podman-compose -f /a\\ b/x.yaml -f /c.yaml"
                           " exec db sh -c ls\\ -l")))
    (should (equal (podman-runner--headline compose)
                   "podman-compose exec db sh -c ls\\ -l"))
    (should (equal (podman-runner-shell-command volume)
                   "podman volume rm x"))
    (should (equal (podman-runner--headline volume)
                   "podman volume rm x"))
    (should (equal (podman-runner-subcommand compose) "exec db"))
    (should (equal (podman-runner-subcommand volume) "volume rm"))))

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
    (should-error (podman-runner-run-steps (list (list :command stack))
                                           :buffer "x" :label "Test")
                  :type 'wrong-type-argument)))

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

(ert-deftest podman-runner-tests-stderr-filter ()
  "The filter logs the standard error and shows it in the command buffer."
  (podman-runner-tests--with-events
    (let* ((command-buffer (generate-new-buffer " *pr-test-command*"))
           (target (make-pipe-process :name "pr-test-target"
                                      :buffer command-buffer :noquery t))
           (stderr (make-pipe-process :name "pr-test-stderr" :noquery t)))
      (unwind-protect
          (progn
            (with-current-buffer command-buffer
              (comint-mode)
              (set-marker (process-mark target) (point-max)))
            (let* ((stack (podman-runner-tests--stack))
                   (command (podman-runner-compose stack "up" "-d" "x")))
              (process-put stderr 'podman-runner-command command))
            (process-put stderr 'podman-runner-target target)
            (podman-runner--stderr-filter stderr "no such service: x\n")
            (let ((events (podman-runner-tests--events-text "freezeman"))
                  (shown (with-current-buffer command-buffer (buffer-string))))
              (should (string-match-p
                       "^\\[stderr\\] [0-9:.]+ podman-compose up -d x\nno such service: x\n"
                       events))
              (should (string-match-p "no such service: x" shown))))
        (delete-process stderr)
        (delete-process target)
        (kill-buffer command-buffer)))))

(ert-deftest podman-runner-tests-stderr-buffer ()
  "With a stderr buffer, the filter adds the text there and not to the command buffer."
  (podman-runner-tests--with-events
    (let* ((stderr-buffer (generate-new-buffer " *pr-test-stderr*"))
           (command-buffer (generate-new-buffer " *pr-test-command*"))
           (target (make-pipe-process :name "pr-test-target"
                                      :buffer command-buffer :noquery t))
           (stderr (make-pipe-process :name "pr-test-stderr" :noquery t)))
      (unwind-protect
          (progn
            (let ((command (podman-runner--make-podman-command
                            :args '("logs") :workdir "/srv/freezeman/")))
              (process-put stderr 'podman-runner-command command))
            (process-put stderr 'podman-runner-target target)
            (process-put stderr 'podman-runner-stderr-buffer stderr-buffer)
            (podman-runner--stderr-filter stderr "bad config\n")
            (should (equal (with-current-buffer stderr-buffer (buffer-string))
                           "bad config\n"))
            (should (string-empty-p
                     (with-current-buffer command-buffer (buffer-string))))
            (let ((events (podman-runner-tests--events-text "freezeman")))
              (should (string-match-p "^\\[stderr\\] [0-9:.]+ podman logs\nbad config\n"
                                      events))))
        (delete-process stderr)
        (delete-process target)
        (kill-buffer stderr-buffer)
        (kill-buffer command-buffer)))))

(ert-deftest podman-runner-tests-finish-quiet ()
  "A quiet process gets no status line in its buffer."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-events
    (podman-runner-tests--with-sh
      (dolist (quiet '(t nil))
        (let* ((buffer (generate-new-buffer " *pr-test-finish*"))
               ;; The process starts in the directory of the command.
               (workdir (file-name-as-directory (make-temp-file "pr-finish-" t)))
               (command (podman-runner-tests--sh-command
                         workdir "-c" "exit 0"))
               (process (podman-runner-run-process
                         command :buffer buffer
                         :type 'pipe :filter nil :quiet quiet
                         ;; Without a sentinel, Emacs adds its own line.
                         :sentinel #'ignore)))
          (unwind-protect
              (progn
                (while (process-live-p process)
                  (accept-process-output process 0.1))
                (should (eql (podman-runner-finish process) 0))
                (with-current-buffer buffer
                  (if quiet
                      (should (string-empty-p (buffer-string)))
                    (should (string-match-p "Process finished"
                                            (buffer-string))))))
            (kill-buffer buffer)
            (delete-directory workdir t)))))))

(ert-deftest podman-runner-tests-finish-quiet-log ()
  "A quiet process is logged only if it exits with a status other than 0 or 1."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,code . ,logged) '((0 . nil) (1 . nil) (2 . t)))
    (podman-runner-tests--with-events
      (podman-runner-tests--with-sh
        (let* ((buffer (generate-new-buffer " *pr-test-finish*"))
               (script (format "exit %d" code))
               (workdir (file-name-as-directory (make-temp-file "pr-finish-" t)))
               (name (file-name-nondirectory (directory-file-name workdir)))
               (command (podman-runner-tests--sh-command workdir "-c" script))
               (process (podman-runner-run-process
                         command :buffer buffer
                         :type 'pipe :filter nil :quiet t :sentinel #'ignore)))
          (unwind-protect
              (progn
                (while (process-live-p process)
                  (accept-process-output process 0.1))
                (podman-runner-finish process)
                ;; With no entry, the events buffer does not exist.
                (if logged
                    (let ((events (podman-runner-tests--events-text name))
                          (entry (format "^\\[exit %d\\] " code)))
                      (should (string-match-p entry events)))
                  (should-not (get-buffer
                               (format "*podman-runner events: %s*" name)))))
            (kill-buffer buffer)
            (delete-directory workdir t)))))))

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
  (podman-runner-tests--with-events
    (podman-runner-tests--with-sh
      (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
             (root (file-name-as-directory (make-temp-file "pr-steps-" t)))
             (first (podman-runner-tests--sh-command root "-c" "echo first"))
             (failing (podman-runner-tests--sh-command root "-c" "exit 3"))
             (never (podman-runner-tests--sh-command root "-c" "echo never"))
             (steps (list (list :command first)
                          (list :command failing)
                          (list :command never)))
             (name "*podman-runner-tests-steps*")
             (root-name (file-name-nondirectory (directory-file-name root))))
        (unwind-protect
            (progn
              (should (equal (podman-runner-run-steps steps :buffer name
                                                      :label "Test")
                             steps))
              (with-timeout (30 (error "The steps did not stop"))
                (while (not (let ((buffer (get-buffer
                                           (format "*podman-runner events: %s*"
                                                   root-name))))
                              (and buffer
                                   (with-current-buffer buffer
                                     (string-match-p "\\[steps failed\\]"
                                                     (buffer-string))))))
                  (accept-process-output nil 0.1)))
              (let ((events (podman-runner-tests--events-text root-name))
                    (output (with-current-buffer name (buffer-string))))
                (should (string-match-p "^\\[step 1/3\\]" events))
                (should (string-match-p "^\\[step 2/3\\]" events))
                (should-not (string-match-p "^\\[step 3/3\\]" events))
                (should (string-match-p "^\\[steps failed\\] [0-9:.]+ step 2/3"
                                        events))
                (should (string-match-p "first" output))
                (should-not (string-match-p "never" output))))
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

;;; podman-runner-tests.el ends here
