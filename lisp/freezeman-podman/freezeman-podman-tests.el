;;; freezeman-podman-tests.el --- Tests for freezeman-podman -*- lexical-binding: t -*-

;;; Commentary:

;; Run from the root of the Emacs configuration:
;;
;;   emacs -Q --batch -L lisp/freezeman -L lisp/freezeman-podman \
;;     -l lisp/freezeman-podman/freezeman-podman-tests.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; The tests check the dry-run output, the events buffer and the
;; filter of the standard error.  They start no process.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'freezeman-podman)

(defconst freezeman-podman-tests--compose-dev
  '("-f" "/srv/freezeman/oci/compose.base.yaml"
    "-f" "/srv/freezeman/oci/compose.dev.yaml"
    "-f" "/x/compose.emacs.yaml")
  "Compose arguments of the dev stack in the tests.")

(defconst freezeman-podman-tests--compose-prod
  '("-f" "/srv/freezeman/oci/compose.base.yaml"
    "-f" "/srv/freezeman/oci/compose.prod.yaml")
  "Compose arguments of the prod stack in the tests.")

(defun freezeman-podman-tests--kill-events-buffers ()
  "Kill the events buffers that the tests made."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*freezeman-podman events: " (buffer-name buffer))
      (kill-buffer buffer))))

(defun freezeman-podman-tests--events-text (name)
  "Return the text of the events buffer for the checkout directory NAME."
  (let* ((buffer-name (format "*freezeman-podman events: %s*" name))
         (buffer (get-buffer buffer-name)))
    (should buffer)
    (with-current-buffer buffer
      (buffer-string))))

(defmacro freezeman-podman-tests--dry (&rest body)
  "Run BODY in a dry run of the dev stack in /srv/freezeman/."
  (declare (indent 0))
  `(let ((freezeman-project-root "/srv/freezeman/")
         (freezeman-compose-extra-files '("/x/compose.emacs.yaml"))
         (freezeman-podman-stack 'dev)
         (freezeman-podman-dry-run t))
     (cl-letf (((symbol-function 'message) #'ignore))
       (unwind-protect
           (progn ,@body)
         (freezeman-podman-tests--kill-events-buffers)))))

(defun freezeman-podman-tests--compose (stack &rest words)
  "Return the words of podman-compose for STACK followed by WORDS."
  (let ((files (if (eq stack 'prod)
                   freezeman-podman-tests--compose-prod
                 freezeman-podman-tests--compose-dev)))
    (append '("podman-compose") files words)))

(ert-deftest freezeman-podman-tests-compose-up ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-up '("-d") '("db"))
                   (freezeman-podman-tests--compose 'dev "up" "-d" "db")))
    (should (equal (freezeman-podman-up '("-d" "--no-recreate") nil)
                   (freezeman-podman-tests--compose
                    'dev "up" "-d" "--no-recreate")))))

(ert-deftest freezeman-podman-tests-prod-stack ()
  "The prod stack has no compose.emacs.yaml and has its own services."
  (freezeman-podman-tests--dry
    (let ((freezeman-podman-stack 'prod))
      (should (equal (freezeman-podman-up '("-d") nil)
                     (freezeman-podman-tests--compose 'prod "up" "-d")))
      (should (equal (freezeman-podman--services) '("db" "backend" "web"))))
    (should (equal (freezeman-podman--services) '("db" "dev")))))

(ert-deftest freezeman-podman-tests-toggle-stack ()
  (let ((freezeman-podman-stack 'dev))
    (freezeman-podman-toggle-stack)
    (should (eq freezeman-podman-stack 'prod))
    (should (string-match-p "prod" (freezeman-podman--stack-description)))
    (freezeman-podman-toggle-stack)
    (should (eq freezeman-podman-stack 'dev))))

(ert-deftest freezeman-podman-tests-compose-commands ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-down)
                   (freezeman-podman-tests--compose 'dev "down")))
    (should (equal (freezeman-podman-stop '("dev"))
                   (freezeman-podman-tests--compose 'dev "stop" "dev")))
    (should (equal (freezeman-podman-build '("--pull" "--no-cache") '("db"))
                   (freezeman-podman-tests--compose
                    'dev "build" "--pull" "--no-cache" "db")))
    (should (equal (freezeman-podman-ps)
                   (freezeman-podman-tests--compose 'dev "ps")))
    (should (equal (freezeman-podman-logs '("-f" "-n") '("db" "dev"))
                   (freezeman-podman-tests--compose
                    'dev "logs" "-f" "-n" "db" "dev")))))

(ert-deftest freezeman-podman-tests-exec-and-run ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-exec '("-T") "db" "psql -U \"a b\"")
                   (freezeman-podman-tests--compose
                    'dev "exec" "-T" "db" "psql" "-U" "a b")))
    (should (equal (freezeman-podman-exec nil "dev" "bash")
                   (freezeman-podman-tests--compose
                    'dev "exec" "dev" "bash")))
    (should (equal (freezeman-podman-run '("--rm" "--no-deps") "dev" "ls")
                   (freezeman-podman-tests--compose
                    'dev "run" "--rm" "--no-deps" "dev" "ls")))))

(ert-deftest freezeman-podman-tests-podman-commands ()
  (freezeman-podman-tests--dry
    (should (equal (freezeman-podman-containers) '("podman" "ps" "-a")))
    (should (equal (freezeman-podman-images) '("podman" "images")))
    (should (equal (freezeman-podman-volumes) '("podman" "volume" "ls")))
    (should (equal (freezeman-podman-remove-db-volume)
                   '("podman" "volume" "rm" "freezeman_pgdata")))
    (should (equal (freezeman-podman-inspect-log-config "freezeman_db_1")
                   '("podman" "inspect" "--format"
                     "{{.HostConfig.LogConfig}}" "freezeman_db_1")))
    (should (equal (freezeman-podman-cgroup-manager)
                   '("podman" "info" "--format"
                     "{{.Host.CgroupManager}}")))))

(defun freezeman-podman-tests--stub-ps (names stderr-text calls)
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

(defmacro freezeman-podman-tests--with-ps (names stderr-text calls &rest body)
  "Run BODY with `call-process' stubbed as in `freezeman-podman-tests--stub-ps'."
  (declare (indent 3))
  `(let ((stub (freezeman-podman-tests--stub-ps ,names ,stderr-text ,calls)))
     (cl-letf (((symbol-function 'call-process) stub)
               ((symbol-function 'executable-find) (lambda (_program) "/bin/x")))
       ,@body)))

(ert-deftest freezeman-podman-tests-color-logs ()
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps '("a_db_1" "a_dev_1") "" calls
        (should (equal (freezeman-podman-color-logs '("a_db_1" "a_dev_1"))
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_dev_1")))
        ;; The selected containers need no lookup.
        (should-not (car calls))
        (should (equal (freezeman-podman-color-logs nil)
                       '("podman" "logs" "-f" "--names" "--color"
                         "a_db_1" "a_dev_1")))
        (should (equal (cdr calls)
                       '("ps" "--format" "{{.Names}}" "--filter"
                         "label=io.podman.compose.project=freezeman")))))))

(ert-deftest freezeman-podman-tests-color-logs-none-running ()
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps nil "" calls
        (should-error (freezeman-podman-color-logs nil) :type 'user-error)))))

(ert-deftest freezeman-podman-tests-restore-steps ()
  (freezeman-podman-tests--dry
    (let* ((steps (freezeman-podman-restore "/b/prod.pgsql.gz" t t))
           (words (mapcar (lambda (step) (plist-get step :words)) steps))
           (compose (freezeman-podman-tests--compose 'dev)))
      (should (= (length steps) 8))
      (should (equal (nth 0 words) (append compose '("down"))))
      (should (equal (nth 1 words)
                     '("podman" "volume" "rm" "freezeman_pgdata")))
      (should (equal (nth 2 words) (append compose '("up" "-d" "db"))))
      (should (equal (nth 3 words)
                     (append compose '("exec" "-T" "db" "pg_isready"
                                       "-h" "127.0.0.1" "-U" "postgres"
                                       "-d" "fms"))))
      (should (= (plist-get (nth 3 steps) :retry) 60))
      (should (equal (plist-get (nth 4 steps) :stdin-file) "/b/prod.pgsql.gz"))
      (should (equal (butlast (nth 4 words) 1)
                     (append compose '("exec" "-T" "db" "sh" "-c"))))
      (should (string-match-p "^gunzip -c | grep -vE .* | psql -U postgres"
                              (car (last (nth 4 words)))))
      (should (equal (nth 5 words) (append compose '("up" "-d"))))
      (should (string-match-p "manage.py migrate"
                              (car (last (nth 6 words)))))
      (should (string-match-p "ALTER ROLE .*FMS_DB_USER.*FMS_DB_PASSWORD"
                              (car (last (nth 7 words))))))))

(ert-deftest freezeman-podman-tests-restore-switches ()
  (freezeman-podman-tests--dry
    (should (= (length (freezeman-podman-restore "/b/x.pgsql.gz" nil nil)) 6))
    (let* ((steps (freezeman-podman-restore "/b/x.pgsql.gz" t nil))
           (last-words (plist-get (car (last steps)) :words)))
      (should (= (length steps) 7))
      (should (string-match-p "migrate" (car (last last-words)))))
    (let* ((steps (freezeman-podman-restore "/b/x.pgsql.gz" nil t))
           (last-words (plist-get (car (last steps)) :words)))
      (should (= (length steps) 7))
      (should (string-match-p "ALTER ROLE" (car (last last-words)))))))

(ert-deftest freezeman-podman-tests-restore-errors ()
  (freezeman-podman-tests--dry
    (let ((freezeman-podman-stack 'prod))
      (should-error (freezeman-podman-restore "/b/x.pgsql.gz" t t)
                    :type 'user-error))
    (should-error (freezeman-podman-restore nil t t) :type 'user-error)))

(ert-deftest freezeman-podman-tests-events-dry-run ()
  "Two dry runs make two entries with the quoted commands."
  (freezeman-podman-tests--dry
    (let ((freezeman-project-root "/srv/free man/"))
      (freezeman-podman-images)
      (freezeman-podman-up '("-d") '("db")))
    (let* ((text (freezeman-podman-tests--events-text "free man"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 2))
      (should (string-match-p "\\`\\[dry run\\] [0-9:.]+ (dev)" text))
      (should (string-match-p "^podman images$" text))
      (should (string-match-p
               "^podman-compose -f /srv/free\\\\ man/oci/compose.base.yaml .* up -d db$"
               text)))))

(ert-deftest freezeman-podman-tests-events-two-checkouts ()
  (freezeman-podman-tests--dry
    (let ((freezeman-project-root "/srv/a/"))
      (freezeman-podman-images))
    (let ((freezeman-project-root "/srv/b/"))
      (freezeman-podman-volumes))
    (let ((a (freezeman-podman-tests--events-text "a"))
          (b (freezeman-podman-tests--events-text "b")))
      (should (string-match-p "podman images" a))
      (should-not (string-match-p "volume" a))
      (should (string-match-p "podman volume ls" b))
      (should-not (string-match-p "images" b)))
    (with-current-buffer "*freezeman-podman events: a*"
      (should (derived-mode-p 'freezeman-podman-events-mode))
      (should (equal freezeman-podman--events-root "/srv/a/"))
      (should buffer-read-only))))

(ert-deftest freezeman-podman-tests-events-restore-steps ()
  "A dry run of the restore logs each step."
  (freezeman-podman-tests--dry
    (freezeman-podman-restore "/b/x.pgsql.gz" t t)
    (let* ((text (freezeman-podman-tests--events-text "freezeman"))
           (entries (split-string text "^\\[dry run\\]" t)))
      (should (= (length entries) 8))
      (should (string-match-p "restore step 1/8" text))
      (should (string-match-p "restore step 8/8" text)))))

(ert-deftest freezeman-podman-tests-stderr-filter ()
  "The filter logs the standard error and shows it in the command buffer."
  (freezeman-podman-tests--dry
    (let* ((command-buffer (generate-new-buffer " *fp-test-command*"))
           (target (make-pipe-process :name "fp-test-target"
                                      :buffer command-buffer :noquery t))
           (stderr (make-pipe-process :name "fp-test-stderr" :noquery t)))
      (unwind-protect
          (progn
            (with-current-buffer command-buffer
              (comint-mode)
              (set-marker (process-mark target) (point-max)))
            (process-put stderr 'freezeman-podman-root "/srv/freezeman/")
            (process-put stderr 'freezeman-podman-short "podman-compose up -d x")
            (process-put stderr 'freezeman-podman-target target)
            (freezeman-podman--stderr-filter stderr "no such service: x\n")
            (let ((events (freezeman-podman-tests--events-text "freezeman"))
                  (shown (with-current-buffer command-buffer (buffer-string))))
              (should (string-match-p
                       "^\\[stderr\\] [0-9:.]+ podman-compose up -d x\nno such service: x\n"
                       events))
              (should (string-match-p "no such service: x" shown))))
        (delete-process stderr)
        (delete-process target)
        (kill-buffer command-buffer)))))

(ert-deftest freezeman-podman-tests-sync-stderr ()
  "A lookup logs its standard error and deletes the temporary file."
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps '("a_db_1") "Error: boom\n" calls
        (should (equal (freezeman-podman--project-containers "/srv/freezeman/")
                       '("a_db_1")))
        (should-not (file-exists-p (car calls)))
        (let ((events (freezeman-podman-tests--events-text "freezeman")))
          (should (string-match-p "^\\[sync\\] [0-9:.]+ podman ps .*(exit 0)\na_db_1\n"
                                  events))
          (should (string-match-p "^\\[stderr\\] [0-9:.]+ podman ps .*\nError: boom\n"
                                  events)))))))

(ert-deftest freezeman-podman-tests-sync-no-stderr ()
  "An empty standard error makes no [stderr] entry."
  (freezeman-podman-tests--dry
    (let ((calls (cons nil nil)))
      (freezeman-podman-tests--with-ps '("a_db_1") "" calls
        (freezeman-podman--project-containers "/srv/freezeman/")
        (let ((events (freezeman-podman-tests--events-text "freezeman")))
          (should-not (string-match-p "\\[stderr\\]" events)))))))

(provide 'freezeman-podman-tests)

;;; freezeman-podman-tests.el ends here
