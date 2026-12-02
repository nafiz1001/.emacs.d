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

(ert-deftest podman-runner-tests-command-words ()
  (let ((words '("podman-compose" "-f" "/a b/x.yaml" "-f" "/c.yaml"
                 "up" "-d" "db")))
    (should (equal (podman-runner-command-line '("a" "b c"))
                   "a b\\ c"))
    (should (equal (podman-runner--short-command words)
                   "podman-compose up -d db"))
    (should (equal (podman-runner-subcommand words) "up"))
    (should (equal (podman-runner-subcommand '("podman" "volume" "rm" "x"))
                   "volume rm"))))

(ert-deftest podman-runner-tests-sync-stderr ()
  "A lookup logs its standard error and deletes the temporary file."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-runner-tests--with-ps '("a_db_1") "Error: boom\n" calls
        (should (equal (podman-runner-project-containers
                        "/srv/freezeman/" "freezeman")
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
        (podman-runner-project-containers "/srv/freezeman/" "freezeman")
        (let ((events (podman-runner-tests--events-text "freezeman")))
          (should-not (string-match-p "\\[stderr\\]" events)))))))

(ert-deftest podman-runner-tests-project-containers-all ()
  "ALL adds -a, and the label has the project."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-runner-tests--with-ps '("a_db_1") "" calls
        (podman-runner-project-containers "/srv/x/" "proj" t)
        (should (equal (cdr calls)
                       '("ps" "-a" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=proj")))))))

(ert-deftest podman-runner-tests-service-container ()
  "The name comes from the labels of the project and of the service."
  (podman-runner-tests--with-events
    (let ((calls (cons nil nil)))
      (podman-runner-tests--with-ps '("freezeman_dev_1") "" calls
        (should (equal (podman-runner-service-container
                        "/srv/freezeman/" "freezeman" "dev")
                       "freezeman_dev_1"))
        (should (member "label=io.podman.compose.project=freezeman" (cdr calls)))
        (should (member "label=com.docker.compose.service=dev" (cdr calls)))))
    (let ((calls (cons nil nil)))
      (podman-runner-tests--with-ps nil "" calls
        (should-error (podman-runner-service-container
                       "/srv/freezeman/" "freezeman" "dev")
                      :type 'user-error)))))

(ert-deftest podman-runner-tests-ensure-service ()
  "A running service needs no \"up\".  Else \"up\" starts only that service."
  (let ((compose '("-f" "/srv/x/c.yaml"))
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
            (podman-runner-ensure-service "/srv/x/" compose "web"))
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
        (should-error (podman-runner-ensure-service "/srv/x/" compose "web")
                      :type 'user-error)))))

(ert-deftest podman-runner-tests-ensure-service-shows-up ()
  "The output of \"up\" goes to the events buffer while \"up\" runs."
  (let ((compose '("-f" "/srv/x/c.yaml"))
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
          (podman-runner-ensure-service "/srv/x/" compose "web"))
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
    (podman-runner-dry-run "/srv/free man/" '("podman" "images") "(dev)")
    (podman-runner-dry-run "/srv/free man/"
                           '("podman-compose" "-f" "/srv/free man/c.yaml"
                             "up" "-d" "db")
                           "(dev)")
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
    (podman-runner-dry-run "/srv/a/" '("podman" "images") "(dev)")
    (podman-runner-dry-run "/srv/b/" '("podman" "volume" "ls") "(dev)")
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
            (process-put stderr 'podman-runner-root "/srv/freezeman/")
            (process-put stderr 'podman-runner-short "podman-compose up -d x")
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
            (process-put stderr 'podman-runner-root "/srv/freezeman/")
            (process-put stderr 'podman-runner-short "eslint_d")
            (process-put stderr 'podman-runner-target target)
            (process-put stderr 'podman-runner-stderr-buffer stderr-buffer)
            (podman-runner--stderr-filter stderr "bad config\n")
            (should (equal (with-current-buffer stderr-buffer (buffer-string))
                           "bad config\n"))
            (should (string-empty-p
                     (with-current-buffer command-buffer (buffer-string))))
            (let ((events (podman-runner-tests--events-text "freezeman")))
              (should (string-match-p "^\\[stderr\\] [0-9:.]+ eslint_d\nbad config\n"
                                      events))))
        (delete-process stderr)
        (delete-process target)
        (kill-buffer stderr-buffer)
        (kill-buffer command-buffer)))))

(ert-deftest podman-runner-tests-finish-quiet ()
  "A quiet process gets no status line in its buffer."
  (skip-unless (executable-find "sh"))
  (podman-runner-tests--with-events
    (dolist (quiet '(t nil))
      (let* ((buffer (generate-new-buffer " *pr-test-finish*"))
             (process (podman-runner-spawn
                       "/srv/freezeman/" '("sh" "-c" "exit 0") buffer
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
          (kill-buffer buffer))))))

(ert-deftest podman-runner-tests-finish-quiet-log ()
  "A quiet process is logged only if it exits with a status other than 0 or 1."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,code . ,logged) '((0 . nil) (1 . nil) (2 . t)))
    (podman-runner-tests--with-events
      (let* ((buffer (generate-new-buffer " *pr-test-finish*"))
             (script (format "exit %d" code))
             (process (podman-runner-spawn
                       "/srv/freezeman/" (list "sh" "-c" script) buffer
                       :type 'pipe :filter nil :quiet t :sentinel #'ignore)))
        (unwind-protect
            (progn
              (while (process-live-p process)
                (accept-process-output process 0.1))
              (podman-runner-finish process)
              ;; With no entry, the events buffer does not exist.
              (if logged
                  (let ((events (podman-runner-tests--events-text "freezeman"))
                        (entry (format "^\\[exit %d\\] " code)))
                    (should (string-match-p entry events)))
                (should-not (get-buffer "*podman-runner events: freezeman*"))))
          (kill-buffer buffer))))))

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
    (let* ((display-buffer-alist '((".*" display-buffer-no-window)))
           (steps (list (list :words '("sh" "-c" "echo first"))
                        (list :words '("sh" "-c" "exit 3"))
                        (list :words '("sh" "-c" "echo never"))))
           (name "*podman-runner-tests-steps*")
           (root (file-name-as-directory (make-temp-file "pr-steps-" t)))
           (root-name (file-name-nondirectory (directory-file-name root))))
      (unwind-protect
          (progn
            (should (equal (podman-runner-run-steps root steps name "Test")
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
          (kill-buffer name))))))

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
          (podman-runner-tramp-shell "proj_dev_1" "/srv/x/" "*pr-test-shell*")
          (should (equal shell-calls
                         '(("*pr-test-shell*" "/bin/bash"
                            "/podman:proj_dev_1:/srv/x/")))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer "*pr-test-shell*")))))

;;; podman-runner-tests.el ends here
