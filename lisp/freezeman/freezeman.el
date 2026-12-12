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
;;   ("python manage.py runserver"), in a comint buffer.  A
;;   `breakpoint()' in the code stops it at a (Pdb) prompt in that
;;   buffer, and pdbtrack shows the current line in the source.  With
;;   the switch -D of `freezeman', r runs the server in dape instead
;;   (see "Debugging with dape" below).
;; - `freezeman-npm-start': "npm start" in the frontend.  It runs "npm
;;   ci" first if the packages are not installed, for example in a new
;;   volume frontend_node_modules (frontend/node_modules of `dev').
;; - `freezeman-npm-ci': "npm ci" in the frontend.  Run it after a
;;   change to package-lock.json.
;; - `freezeman-manage-shell': Django shell in an inferior Python buffer.
;; - `freezeman-manage-shell-eval': evaluate a Python expression, for
;;   example a QuerySet, in that shell.  Return its repr text, or the
;;   value as Lisp data (alists and lists).  It starts the shell if it
;;   does not run.
;; - `freezeman-eglot-setup': run the language servers through Eglot.
;; - `freezeman-install-tools': install the language servers,
;;   eslint_d and debugpy.
;; - `freezeman-flymake-eslint-setup': show ESLint diagnostics
;;   beside the Eglot diagnostics.  ESLint only reports.  It does not
;;   fix the code.
;; - `freezeman-podman': a transient menu for the podman and
;;   podman-compose commands of the container stack (see below).  p in
;;   `freezeman' opens it.
;; - `freezeman-pytest': a transient menu that runs the backend tests
;;   with pytest, in a compilation buffer "*freezeman pytest*".  It runs
;;   all the backend tests, the file of the buffer, the test class at
;;   point or the test method or function at point.  s f, s c, s m and
;;   s a run "pytest --collect-only" in `dev', then read a collected
;;   file, class, method or function, or any of them, with completion.
;;   t in `freezeman' opens it.  The commands at
;;   point need the tree-sitter parser of Python (`python-ts-mode').
;;   --reuse-db is on by default.  -C (--create-db) recreates the test
;;   database, for example after a branch change with other migrations.
;;   -D runs the test in dape instead of a compilation buffer.
;;
;; Debugging with dape
;; -------------------
;;
;; The switch -D of `freezeman' (for r) and of `freezeman-pytest' (for
;; each run command) starts the code in dape, the DAP client.  Set the
;; breakpoints first, for example with `dape-breakpoint-toggle' (C-x C-a
;; b).  At a stop, `*dape-repl*' evaluates Python expressions in the
;; stopped frame and takes the step commands (next, step, continue).
;; Under debugpy, a `breakpoint()' in the code stops in dape too.
;;
;; - The adapter is debugpy in `dev', with no port: dape talks to
;;   "podman-compose exec -T dev python -m debugpy.adapter" through its
;;   standard input and output.  `freezeman-install-tools' installs
;;   debugpy in /opt/lsp/python, in the volume of compose.emacs.yaml.
;; - The server runs with --noreload, because dape does not debug child
;;   processes.  After a change to the code, run `dape-restart'.  It
;;   replaces the server of r without -D, because uwsgi forwards to one
;;   address.
;; - pytest refuses -n (pytest-xdist) with -D, for the same reason.
;; - `dape-quit' ends the session: debugpy stops the server or pytest.
;;   The adapter has no buffer, so podman-runner stops its id only when
;;   Emacs exits.
;;
;; All of them, but the menus, run in the `dev' container of
;; oci/compose.dev.yaml (see oci/DEVELOPMENT.md of the checkout).  They
;; use "podman-compose exec" with oci/compose.prod.yaml,
;; oci/compose.dev.yaml and the files of `freezeman-compose-extra-files'
;; (default compose.emacs.yaml next to this file).  If `dev' does not
;; run, they start the stack first with "podman-compose up -d
;; --no-recreate".  This also starts `db' and builds the missing images
;; of `dev' and `db'.  If `dev' runs, they reuse it.
;;
;; The service `web-dev' (nginx) is the entry of the dev stack, at
;; http://localhost:9000.  It passes /api/ to uwsgi in `dev', which
;; forwards to `freezeman-manage-runserver', and the other paths to
;; `freezeman-npm-start'.  "up -d" in the podman menu starts it.
;;
;; Eglot sends host file names to the servers.  So the container must
;; mount the checkout at its host path: set CONTAINER_FMS_ROOT in
;; oci/.env to the absolute path of the checkout, then rebuild the
;; images.  The commands check this mount after they find or start
;; `dev', and signal an error if it is missing.  The servers (basedpyright-langserver and
;; typescript-language-server) and eslint_d must be on the PATH of
;; `dev'.
;; compose.emacs.yaml adds them through a volume.  Install them with
;; `freezeman-install-tools'.  If one is missing, `freezeman-eglot-contact'
;; signals an error.
;;
;; Stopping the processes of `dev' and `db'
;; ----------------------------------------
;;
;; Killing the "podman-compose exec" client on the host does not signal
;; the process in the container.  So the long commands (the server, npm
;; start, the Django shell, pytest, the language servers, psql, the
;; installs and the exec of the podman menu) have a podman-runner id.
;; When Emacs exits, or the buffer of such a process is killed,
;; podman-runner runs one more exec that stops the processes with this
;; id in the container.  See "Tracked exec commands" in the Commentary
;; of podman-runner.el.  The lookups, ESLint, the restore steps, the
;; TRAMP shell and "run" of the menu are not tracked.
;;
;; Known limits:
;; - `compile' and `recompile' delete the old pytest process without a
;;   buffer kill, so the old pytest runs in `dev' until it ends.
;; - Each command has a fixed id.  Two Emacs instances on one checkout
;;   share the ids, so a stop in one also stops the command of the other.
;; - If Emacs crashes or gets SIGKILL, no hook runs.  Stop the processes
;;   by hand: "podman-compose ... restart dev".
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
;;   uses oci/compose.prod.yaml, oci/compose.dev.yaml and the files of
;;   `freezeman-compose-extra-files'.  The prod stack uses only
;;   oci/compose.prod.yaml.  The stack
;;   changes only the menu.  The other commands always use `dev', or
;;   `db' of the dev stack.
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
;; - D: psql in `db' of the dev stack, as the role postgres, in a SQLi
;;   buffer (sql.el).  sql-mode buffers can send code to it.
;; - E: `freezeman-podman-events-buffer'.
;;
;; Each menu command runs in a buffer "*freezeman-podman: SUBCOMMAND*"
;; in `comint-mode', with a pty, so an interactive "exec dev bash"
;; works.  The commands are lists of words.  No shell reads them.
;;
;; The package `podman-runner' (lisp/podman-runner) runs the commands.
;; It keeps one events buffer for each checkout:
;; "*podman-runner events: NAME*", where NAME is the directory name of
;; the checkout.  It logs each podman command of the menu and of the
;; commands above (the lookups of `dev', the install of the tools and
;; the contact of Eglot), each restore step and retry, and each dry
;; run.  Each Flymake check runs ESLint, so the buffer logs ESLint only
;; if it fails.  The standard error of the commands goes to the events
;; buffer too.  See the Commentary of podman-runner.el.
;;
;; If `freezeman-podman-dry-run' is non-nil, the commands of the menu
;; start nothing.  They log the command and return its list of words.
;;
;; The file has three sections, as the rule "Library design (MVC)" of
;; AGENTS.md says.  ";;;; Model" has the stacks, the commands, the steps
;; of a restore, the rules that read an ESLint result, the rules that
;; make a pytest node id and the Python code and result of
;; `freezeman-manage-shell-eval'.  It reads no
;; user option.  ";;;; View" has the text and the Flymake diagnostics
;; that the user sees.  ";;;; Controller" has the user options, the
;; interactive commands, the menus and the code that calls Emacs and
;; podman-runner.
;;
;; Example with use-package:
;;
;;   (use-package freezeman
;;     :load-path ("path/to/podman-runner" "path/to/freezeman")
;;     :commands (freezeman)
;;     :hook (((python-base-mode js-base-mode typescript-ts-base-mode)
;;             . freezeman-eglot-setup)
;;            (eglot-managed-mode . freezeman-flymake-eslint-setup))
;;     :custom
;;     (freezeman-project-root "~/Projects/freezeman/"))

;;; Code:

(require 'project)
(require 'subr-x)
(require 'seq)
(require 'cl-lib)
(require 'flymake)
(require 'transient)
(require 'treesit)
(require 'podman-runner)
(require 'json)

(defvar eglot-server-programs)
(declare-function eglot-managed-p "eglot")
(defvar python-shell-prompt-detect-enabled)
(defvar python-shell--first-prompt-received)
(declare-function python-shell-send-string-no-output "python")
(declare-function python-pdbtrack-setup-tracking "python")
(declare-function dape "dape")
(defvar sql-postgres-program)
(defvar sql-postgres-options)
(defvar sql-postgres-login-params)
(defvar sql-user)
(defvar sql-server)
(defvar sql-database)
(defvar sql-port)
(defvar sql-default-directory)
(defvar compilation-buffer-name-function)

;;;; Model

;; The Model has the data and the rules of Freezeman: the stacks, the
;; commands, the steps of a restore and the reading of the ESLint result.
;; It never reads a user option or `freezeman-podman-stack'.  The
;; Controller gives it their values as arguments.

(defconst freezeman-podman--project "freezeman"
  "Name of the compose project of Freezeman.")

(defconst freezeman-podman--db-volume "freezeman_pgdata"
  "Name of the volume of the database.")

(defconst freezeman-podman--pg-ready-tries 60
  "Number of pg_isready tries before the restore stops.")

(defconst freezeman-podman--pg-ready-delay 2
  "Seconds between two pg_isready tries.")

;; Freezeman lists this app in INSTALLED_APPS.  Forks and worktrees have
;; other remote URLs and directory names, so neither identifies a
;; checkout.
(defconst freezeman--checkout-marker "fms_core.apps.FmsCoreConfig"
  "Text of backend/fms/settings.py that identifies a Freezeman checkout.")

(defconst freezeman--install-tools-script "# eslint_d 15 needs Node 22 or later.
major=$(node -p 'process.versions.node.split(\".\")[0]')
if [ \"$major\" -lt 22 ] 2>/dev/null; then
  eslint_d=eslint_d@14
else
  eslint_d=eslint_d
fi
# debugpy for dape.  The path is `freezeman--debugpy-directory'.
python -m pip install --upgrade --target /opt/lsp/python debugpy || exit 1
exec npm i -g --prefix /opt/lsp basedpyright typescript-language-server \\
  \"$eslint_d\""
  "Shell script that installs the language servers, eslint_d and debugpy.
It runs in `dev'.")

;;;;; Host functions

;; Host function: Emacs-only.
(defun freezeman--path-join (&rest parts)
  "Return the file name made of the path PARTS."
  (apply #'file-name-concat parts))

;; Host function: Emacs-only.
(defun freezeman--concat (&rest strings)
  "Return the STRINGS joined with nothing between them, as one string."
  (apply #'concat strings))

;; Host function: Emacs-only.
(defun freezeman--format (control &rest arguments)
  "Return the string that CONTROL makes from ARGUMENTS, as `format' does."
  (apply #'format control arguments))

;; Host function: Emacs-only.
(defun freezeman--trim (text)
  "Return TEXT without the white space at its ends."
  (string-trim text))

;;;;; Stacks

;; lisp/freezeman/freezeman-tests.el tests the files of this stack.
(defun freezeman--dev-stack (root extra-files)
  "Return the dev stack of the checkout ROOT.
The files are oci/compose.prod.yaml, oci/compose.dev.yaml and
EXTRA-FILES.  A relative extra file is relative to ROOT."
  (let* ((oci (freezeman--path-join root "oci"))
         (prod (freezeman--path-join oci "compose.prod.yaml"))
         (dev (freezeman--path-join oci "compose.dev.yaml"))
         (base (list prod dev))
         (files (append base extra-files)))
    (podman-runner-stack :workdir root :files files
                         :project freezeman-podman--project)))

(defun freezeman--prod-stack (root)
  "Return the prod stack of the checkout ROOT.
It has only oci/compose.prod.yaml."
  (let* ((oci (freezeman--path-join root "oci"))
         (prod (freezeman--path-join oci "compose.prod.yaml")))
    (podman-runner-stack :workdir root :files (list prod)
                         :project freezeman-podman--project)))

(defun freezeman--menu-stack (root kind extra-files)
  "Return the stack of the menu for the checkout ROOT.
KIND is `dev' or `prod'.  The dev stack keeps EXTRA-FILES.  The prod
stack has no \"dev\" service for them to override."
  (if (eq kind 'prod)
      (freezeman--prod-stack root)
    (freezeman--dev-stack root extra-files)))

(defun freezeman--other-stack-kind (kind)
  "Return the stack kind that the switch gives after KIND."
  (if (eq kind 'dev) 'prod 'dev))

(defun freezeman--default-service (kind)
  "Return the service that the menu proposes for the stack KIND."
  (if (eq kind 'prod) "backend" "dev"))

(defun freezeman--default-container-command (kind)
  "Return the command that the menu proposes for the stack KIND."
  (if (eq kind 'prod) "sh" "bash"))

;;;;; Commands

;; ID is a podman-runner id, or nil for a short command that nothing
;; stops.  With an id, Emacs stops the processes of the command in `dev'
;; when Emacs exits or the buffer of the process dies.  See "Tracked
;; exec commands" in lisp/podman-runner/podman-runner.el.
;; lisp/freezeman/freezeman-tests.el tests the ids and the calls of
;; `podman-runner-track' ("Tracked commands").
(defun freezeman--dev-exec (stack id &rest args)
  "Return the command that runs ARGS in `dev' of STACK, with a pty.
ID is the id of the command or nil."
  (podman-runner-exec stack :service "dev" :command args :id id))

(defun freezeman--dev-exec-no-pty (stack id &rest args)
  "Return the command that runs ARGS in `dev' of STACK, with no pty.
ID is the id of the command or nil."
  (podman-runner-exec stack :service "dev" :tty nil :command args :id id))

(defun freezeman--mount-check-command (stack root)
  "Return the command that checks that `dev' of STACK sees the directory ROOT."
  (freezeman--dev-exec-no-pty stack nil "test" "-d" root))

(defun freezeman--tools-check-command (stack)
  "Return the command that checks the tools in `dev' of STACK.
The tools are the language servers and eslint_d."
  (let ((script (freezeman--concat "command -v basedpyright-langserver"
                                   " && command -v typescript-language-server"
                                   " && command -v eslint_d")))
    (freezeman--dev-exec-no-pty stack nil "sh" "-c" script)))

;; A list of words, not a shell command, so that no shell of the host
;; reads the script.  sh runs in the Linux container.
(defun freezeman--install-tools-command (stack)
  "Return the command that installs the language servers in `dev' of STACK."
  (freezeman--dev-exec-no-pty stack "freezeman-install-tools"
                              "sh" "-c" freezeman--install-tools-script))

;; uwsgi in `dev' forwards each request of web-dev to this address
;; (oci/backend/uwsgi.dev.ini of the checkout).  So the server in a
;; terminal and the server in dape use it, and one replaces the other.
(defconst freezeman--runserver-address "127.0.0.1:8001"
  "Address of the Django development server in `dev'.")

(defun freezeman--runserver-command (stack)
  "Return the command that runs the Django development server in `dev'."
  (freezeman--dev-exec stack "freezeman-runserver"
                       "python" "backend/manage.py" "runserver"
                       freezeman--runserver-address))

;; frontend/node_modules is a volume mount point, so it always exists.
;; npm writes node_modules/.package-lock.json at the end of an install,
;; so an empty or half-installed volume does not have it.  sh reads
;; "A || B && C" as "(A || B) && C": a failed npm ci stops npm start.
;; No double quotes, because `async-shell-command' quotes the script for
;; cmd.exe on native Windows.  0.0.0.0, because web-dev connects to the
;; container IP.  lisp/freezeman/freezeman-tests.el tests this script.
(defconst freezeman--npm-start-script
  "[ -e frontend/node_modules/.package-lock.json ] || npm --prefix frontend ci && exec npm --prefix frontend start -- --host 0.0.0.0"
  "Shell script that runs \"npm start\" of the frontend in `dev'.
It runs \"npm ci\" first if the frontend packages are not installed.")

(defun freezeman--npm-start-command (stack)
  "Return the command that runs \"npm start\" of the frontend in `dev'.
The command runs \"npm ci\" first if the packages are not installed."
  (freezeman--dev-exec stack "freezeman-npm-start"
                       "sh" "-c" freezeman--npm-start-script))

(defun freezeman--npm-ci-command (stack)
  "Return the command that runs \"npm ci\" of the frontend in `dev' of STACK."
  (freezeman--dev-exec-no-pty stack "freezeman-npm-ci"
                              "npm" "--prefix" "frontend" "ci"))

;; exec gives the container a TTY with echo on, so python.el would read
;; its own input back as output.
(defun freezeman--django-shell-command (stack)
  "Return the command that runs the Django shell in `dev' of STACK."
  (freezeman--dev-exec stack "freezeman-django-shell" "sh" "-c"
                       "stty -echo && exec python backend/manage.py shell"))

;; exec gives the container a TTY with echo on, and readline echoes the
;; input again.  Without a TTY, psql shows no prompt.  -P pager=off is
;; the default of `sql-postgres-options', which the command replaces.  The
;; db container has POSTGRES_DB from .env.
(defun freezeman--psql-command (stack)
  "Return the command that runs psql in `db' of STACK, as postgres."
  (let* ((script (freezeman--concat
                  "stty -echo && exec psql --no-readline"
                  " -P pager=off -U postgres -d \"$POSTGRES_DB\""))
         (words (list "sh" "-c" script)))
    (podman-runner-exec stack :service "db" :command words
                        :id "freezeman-psql")))

(defun freezeman--language-server (python)
  "Return the name of the language server.  If PYTHON is non-nil, it is Python's."
  (if python
      "basedpyright-langserver"
    "typescript-language-server"))

(defun freezeman--language-server-id (python)
  "Return the podman-runner id of the language server.
If PYTHON is non-nil, it is the id of the Python server."
  (if python
      "freezeman-basedpyright"
    "freezeman-typescript-language-server"))

;; -T: no pseudo-TTY.  A TTY would change the bytes of the LSP stream.
(defun freezeman--language-server-command (stack python)
  "Return the command that runs the language server in `dev' of STACK.
If PYTHON is non-nil, it is the Python server."
  (let ((server (freezeman--language-server python))
        (id (freezeman--language-server-id python)))
    (freezeman--dev-exec-no-pty stack id server "--stdio")))

(defun freezeman--eglot-contact-words (words python tsserver-path)
  "Return the Eglot contact for the command WORDS of a language server.
If PYTHON is non-nil, the server is Python's and takes no options.
Else, if TSSERVER-PATH, an absolute directory, is non-nil, add it as
tsserver.path."
  (if (or python (not tsserver-path))
      words
    (let ((options (list :tsserver (list :path tsserver-path))))
      (append words (list :initializationOptions options)))))

;; -T: no pseudo-TTY.  A TTY would change the bytes of the JSON output.
(defun freezeman--eslint-command (stack workdir file)
  "Return the command that runs eslint_d in `dev' of STACK on FILE.
WORKDIR is the directory of the container where it runs."
  (let ((words (list "eslint_d" "--stdin" "--stdin-filename" file
                     "--format" "json")))
    (podman-runner-exec stack :service "dev" :tty nil
                        :container-workdir workdir :command words)))

(defun freezeman--in-service-args (subcommand flags service words)
  "Return the compose arguments that run WORDS in SERVICE.
SUBCOMMAND is exec or run.  FLAGS are the flags of the subcommand."
  (let ((tail (cons service words)))
    (append (list subcommand) flags tail)))

;; Host function: Emacs-only.
(defun freezeman--id-safe (name)
  "Return NAME with each character that a podman-runner id forbids as -."
  (replace-regexp-in-string "[^A-Za-z0-9_-]" "-" name))

(defun freezeman--exec-id (service)
  "Return the podman-runner id of the exec menu command in SERVICE."
  (let ((safe (freezeman--id-safe service)))
    (freezeman--concat "freezeman-exec-" safe)))

(defun freezeman--color-logs-args (containers)
  "Return the \"podman\" arguments that follow the colored logs of CONTAINERS."
  (let ((head (list "logs" "-f" "--names" "--color")))
    (append head containers)))

;;;;; ESLint results

(defun freezeman--eslint-findings (results)
  "Return the findings of the parsed ESLint JSON RESULTS.
Each finding is a plist with :line, :column, :end-line, :end-column,
:type (`:error' or `:warning') and :text.  Skip a message with no line:
it is about the whole file, for example \"File ignored\"."
  (let ((findings nil))
    (dolist (result results)
      (dolist (message (plist-get result :messages))
        (let ((line (plist-get message :line)))
          (when line
            (let* ((column (or (plist-get message :column) 1))
                   (end-line (plist-get message :endLine))
                   (end-column (plist-get message :endColumn))
                   (severity (plist-get message :severity))
                   (type (if (eql severity 2) :error :warning))
                   (rule (plist-get message :ruleId))
                   (text (plist-get message :message))
                   (full-text (if rule
                                  (freezeman--format "%s [%s]" text rule)
                                text))
                   (finding (list :line line :column column
                                  :end-line end-line :end-column end-column
                                  :type type :text full-text)))
              (push finding findings))))))
    (nreverse findings)))

(defun freezeman--eslint-parsable-p (signaled status)
  "Return non-nil if an ESLint run that ended has a result in its output.
SIGNALED is non-nil if a signal ended it.  STATUS is its exit status.
ESLint exits with 1 if it finds errors."
  (and (not signaled) (member status '(0 1)) t))

(defun freezeman--eslint-outcome (signaled status results stderr-text)
  "Return the outcome of an ESLint run that ended.
SIGNALED is non-nil if a signal ended it.  STATUS is its exit status, or
the signal number.  RESULTS is the parsed JSON of its output.
STDERR-TEXT is its standard error.  The outcome is `(:findings LIST)', or
`(:panic TEXT)' if the run failed."
  (if (freezeman--eslint-parsable-p signaled status)
      (let ((findings (freezeman--eslint-findings results)))
        (list :findings findings))
    (let* ((text (freezeman--trim stderr-text))
           (explanation (freezeman--format
                         "eslint_d in dev failed (%s): %s" status text)))
      (list :panic explanation))))

;;;;; Restore

;; lisp/freezeman/freezeman-tests.el tests the steps in a
;; dry run.
(defun freezeman--restore-steps (stack file migrate reset-role)
  "Return the steps that restore the backup FILE in the dev STACK.
Each step is a `podman-runner-step' for `podman-runner-run-steps'.
If MIGRATE is non-nil, add the Django migrations.  If RESET-ROLE is
non-nil, give the role of the application its development settings.
The container steps use -T, because they run without a pty."
  (let* ((down (podman-runner-compose stack "down"))
         (remove-volume (podman-runner-podman
                         stack "volume" "rm" freezeman-podman--db-volume))
         (up-db (podman-runner-compose stack "up" "-d" "db"))
         (ready (podman-runner-exec
                 stack :service "db" :tty nil
                 :command '("pg_isready" "-h" "127.0.0.1" "-U" "postgres"
                            "-d" "fms")))
         ;; The dump has the role postgres.  The server has it already.
         (restore-script (freezeman--concat
                          "gunzip -c"
                          " | grep -vE '^(CREATE|ALTER) ROLE postgres[ ;]'"
                          " | psql -U postgres -d postgres"))
         (restore (podman-runner-exec
                   stack :service "db" :tty nil
                   :command (list "sh" "-c" restore-script)))
         (up-all (podman-runner-compose stack "up" "-d"))
         (migrate-script (freezeman--concat
                          "cd backend && python manage.py migrate"
                          " && python manage.py createinitialrevisions"))
         (migrate-command (podman-runner-exec
                           stack :service "dev" :tty nil
                           :command (list "sh" "-c" migrate-script)))
         ;; The db container has these variables from .env, so Emacs
         ;; never reads the password.
         (role-script (freezeman--concat
                       "psql -U postgres -d postgres"
                       " -c \"ALTER ROLE \\\"$FMS_DB_USER\\\" LOGIN CREATEDB"
                       " PASSWORD '$FMS_DB_PASSWORD'\""
                       " -c \"ALTER DATABASE \\\"$POSTGRES_DB\\\""
                       " OWNER TO \\\"$FMS_DB_USER\\\"\""))
         (reset-command (podman-runner-exec
                         stack :service "db" :tty nil
                         :command (list "sh" "-c" role-script)))
         (step-down (podman-runner-step :command down))
         (step-remove (podman-runner-step :command remove-volume))
         (step-up-db (podman-runner-step :command up-db))
         (step-ready (podman-runner-step
                      :command ready
                      :retry freezeman-podman--pg-ready-tries
                      :retry-delay freezeman-podman--pg-ready-delay))
         (step-restore (podman-runner-step :command restore
                                           :stdin-file file))
         (step-up-all (podman-runner-step :command up-all))
         (step-migrate (podman-runner-step :command migrate-command))
         (step-reset (podman-runner-step :command reset-command))
         (steps (list step-down step-remove step-up-db step-ready
                      step-restore step-up-all))
         (migrate-steps (and migrate (list step-migrate)))
         (reset-steps (and reset-role (list step-reset))))
    (append steps migrate-steps reset-steps)))

;;;;; Tests

(define-error 'freezeman-no-test-at-point "No test at point")

;; Host function: Emacs-only.
(defun freezeman--join (strings separator)
  "Return STRINGS joined with SEPARATOR between them, as one string."
  (string-join strings separator))

(defun freezeman--signal-no-test (text)
  "Signal `freezeman-no-test-at-point' with the message TEXT."
  (let ((data (list text)))
    (signal 'freezeman-no-test-at-point data)))

;; lisp/freezeman/freezeman-tests.el tests the node ids.
(defun freezeman--test-node-id (path scopes level)
  "Return the pytest node id of the test at LEVEL in the file PATH.
SCOPES is the list of the scopes around the test, outermost first.  Each
scope is (KIND . NAME).  KIND is `class' or `def'.  LEVEL is `file',
`class' or `function'.  At `class', the node is the leading classes of
SCOPES.  At `function', it is the leading classes and the first `def'
after them.  The scopes inside that `def' are not tests.  Signal
`freezeman-no-test-at-point' if SCOPES has no node of LEVEL."
  (let* ((classes (cl-loop for (kind . name) in scopes
                           while (eq kind 'class)
                           collect name))
         (after-classes (nthcdr (length classes) scopes))
         ;; The first scope that is not a class is a `def'.
         (test-function (car after-classes))
         (names (cl-ecase level
                  (file nil)
                  (class
                   (or classes
                       (freezeman--signal-no-test "No test class at point")))
                  (function
                   (if test-function
                       (let ((function-name (list (cdr test-function))))
                         (append classes function-name))
                     (freezeman--signal-no-test
                      "No test function or method at point")))))
         (parts (cons path names)))
    (freezeman--join parts "::")))

;; -T: `compile' gives the process no pty.
(defun freezeman--pytest-command (stack backend flags node-id)
  "Return the command that runs pytest on NODE-ID in `dev' of STACK.
BACKEND is the directory of pytest.ini in the container.  FLAGS are the
flags of pytest.  If NODE-ID is nil, pytest runs all the tests that
pytest.ini finds."
  (let* ((head (list "python" "-m" "pytest"))
         (tail (and node-id (list node-id)))
         (words (append head flags tail)))
    (podman-runner-exec stack :service "dev" :tty nil
                        :container-workdir backend :command words
                        :id "freezeman-pytest")))

;; lisp/freezeman/freezeman-tests.el tests the collection and the search
;; of the tests ("pytest").

;; The collection has no id: it is a short lookup, like the check of the
;; mount.
(defun freezeman--pytest-collect-command (stack backend)
  "Return the command that lists the tests of BACKEND in `dev' of STACK.
BACKEND is the directory of pytest.ini in the container.  pytest prints
the node id of each test on its own line."
  (let ((words (list "python" "-m" "pytest" "--collect-only" "-q")))
    (podman-runner-exec stack :service "dev" :tty nil
                        :container-workdir backend :command words)))

(defun freezeman--pytest-collect-ok-p (status)
  "Return non-nil if STATUS is the exit status of a good collection.
pytest exits with 5 if it finds no test."
  (or (eql status 0) (eql status 5)))

;; Host function: Emacs-only.
(defun freezeman--split (string separator)
  "Return the parts of STRING between the occurrences of SEPARATOR."
  (let ((regexp (regexp-quote separator)))
    (split-string string regexp)))

(defun freezeman--node-id-tests (node-id)
  "Return the tests that the collected NODE-ID contains, outermost first.
Each test is (NODE-ID . KIND).  KIND is `file', `class', `function' or
`parameter'.  A parametrized NODE-ID gives its function too."
  ;; A parameter id can contain \"::\", so split only the part before it.
  (let* ((bracket (cl-position ?\[ node-id))
         (base (if bracket (cl-subseq node-id 0 bracket) node-id))
         (parts (freezeman--split base "::"))
         (count (length parts))
         (tests (cl-loop for index from 1 to count
                         for prefix = (cl-subseq parts 0 index)
                         for id = (freezeman--join prefix "::")
                         for kind = (cond ((= index 1) 'file)
                                          ((= index count) 'function)
                                          (t 'class))
                         collect (cons id kind)))
         (parameter (and bracket (list (cons node-id 'parameter)))))
    (append tests parameter)))

(defun freezeman--collected-tests (output)
  "Return the tests in OUTPUT, the output of \"pytest --collect-only -q\".
Each test is (NODE-ID . KIND), as `freezeman--node-id-tests' gives
them, with no duplicate, in the order of the collection."
  (let* ((lines (freezeman--lines output))
         ;; An empty line ends the node ids.  The count and the warnings
         ;; come after it, and a warning can contain \"::\".
         (start (cl-loop for tail on lines
                         when (cl-search "::" (car tail))
                         return tail))
         (node-ids (cl-loop for line in start
                            until (string= line "")
                            collect line))
         (seen (make-hash-table :test #'equal))
         (tests nil))
    (dolist (node-id node-ids)
      (dolist (test (freezeman--node-id-tests node-id))
        (let ((id (car test)))
          (unless (gethash id seen)
            (setf (gethash id seen) t)
            (push test tests)))))
    (nreverse tests)))

(defun freezeman--tests-of-kinds (tests kinds)
  "Return the TESTS whose kind is in KINDS, or all TESTS if KINDS is nil.
Each test is (NODE-ID . KIND)."
  (if kinds
      (cl-remove-if-not (lambda (test) (memq (cdr test) kinds)) tests)
    tests))

;;;;; Debugging

;; lisp/freezeman/freezeman-tests.el tests the debug commands and
;; configurations ("Debugging").

;; In the volume of compose.emacs.yaml, so debugpy stays after `dev' is
;; created again.  `freezeman--install-tools-script' installs it here.
(defconst freezeman--debugpy-directory "/opt/lsp/python"
  "Directory of the debugpy package in `dev'.")

(defconst freezeman--dape-flag "--dape"
  "Value of the menu switches that run the code in dape.")

(define-error 'freezeman-debug-parallel
  "pytest-xdist (-n) cannot run in the debugger")

(defun freezeman--debugpy-exec (stack id words)
  "Return the command that runs WORDS in `dev' of STACK, with debugpy.
ID is the id of the command or nil.  Only this command gets PYTHONPATH,
so the other Python commands of `dev' do not change."
  (let* ((setting (freezeman--concat "PYTHONPATH="
                                     freezeman--debugpy-directory))
         (flags (list "-e" setting)))
    ;; -T: no pseudo-TTY.  A TTY would change the bytes of the DAP stream.
    (podman-runner-exec stack :service "dev" :tty nil :flags flags
                        :command words :id id)))

(defun freezeman--debugpy-adapter-command (stack)
  "Return the command that runs the debugpy adapter in `dev' of STACK.
The adapter talks DAP through its standard input and output."
  (let ((words (list "python" "-m" "debugpy.adapter")))
    (freezeman--debugpy-exec stack "freezeman-debugpy" words)))

(defun freezeman--debugpy-check-command (stack)
  "Return the command that checks for debugpy in `dev' of STACK."
  (let ((words (list "python" "-c" "import debugpy.adapter")))
    (freezeman--debugpy-exec stack nil words)))

;; A full configuration, not the `debugpy' entry of `dape-configs': that
;; entry always starts an adapter on the host and connects to it by TCP,
;; even for an attach (https://github.com/svaante/dape/issues/308).  With
;; a command and no port, dape talks to the adapter in `dev' through its
;; standard input and output.  An attach to a running debugpy must start
;; from the `attach' entry (host and port, no command).
(defun freezeman--dape-config (words root launch)
  "Return the dape configuration that debugs Python in `dev'.
WORDS is the command of the debugpy adapter.  ROOT is the checkout.
LAUNCH is the plist of the launch arguments of the program."
  (append (list 'command (car words)
                'command-args (cdr words)
                'command-cwd root
                :type "python"
                :request "launch"
                ;; "integratedTerminal" makes dape start the program on
                ;; the host, not in `dev'.
                :console "internalConsole"
                :justMyCode nil
                :showReturnValue t
                ;; dape does not attach to the child processes of
                ;; debugpy.
                :subProcess nil)
          launch))

(defun freezeman--runserver-launch (root)
  "Return the launch arguments of the Django server of the checkout ROOT."
  (let* ((manage (freezeman--path-join root "backend" "manage.py"))
         ;; The autoreloader runs the server in a child process.
         (args (vector "runserver" freezeman--runserver-address
                       "--noreload")))
    (list :program manage :args args :cwd root :django t)))

(defun freezeman--pytest-debug-flags (flags)
  "Return (DEBUG . PYTEST-FLAGS) for the FLAGS of the pytest menu.
DEBUG is non-nil if FLAGS has `freezeman--dape-flag'.  PYTEST-FLAGS
are FLAGS without it."
  (let ((debug (member freezeman--dape-flag flags))
        (pytest-flags (remove freezeman--dape-flag flags)))
    (cons (and debug t) pytest-flags)))

(defun freezeman--parallel-flag-p (flag)
  "Return non-nil if FLAG makes pytest-xdist run the tests in workers."
  (or (equal flag "-n")
      (eql (cl-search "--numprocesses" flag) 0)))

(defun freezeman--pytest-launch (backend flags node-id)
  "Return the launch arguments of pytest on NODE-ID with FLAGS.
BACKEND is the directory of pytest.ini in the container.  If NODE-ID
is nil, pytest runs all the tests.  Signal `freezeman-debug-parallel'
if FLAGS run the tests in pytest-xdist workers."
  (when (cl-some #'freezeman--parallel-flag-p flags)
    (signal 'freezeman-debug-parallel nil))
  (let* ((tail (and node-id (list node-id)))
         (words (append flags tail))
         ;; dape sends a vector as a JSON array.
         (args (cl-coerce words 'vector)))
    (list :module "pytest" :args args :cwd backend)))

;;;;; Shell eval

(define-error 'freezeman-manage-shell-eval-error "Error in the Django shell")

(defconst freezeman--shell-eval-marker "FREEZEMAN-EMACS:"
  "Text before the JSON result in the output of the Django shell.")

;; The function gets the namespace of the shell as its `globals()',
;; because code.interact runs the input with exec in that dict.  The
;; names of django.db.models come first, so Subquery, OuterRef and Count
;; work without an import, and the names of the shell win.
;; lisp/freezeman/freezeman-tests.el runs this code with a fake Django.
(defconst freezeman--shell-eval-helper-source "\
def __freezeman_emacs_eval(source, convert):
    import datetime, json, traceback
    from django.db import models
    from django.db.models import functions

    def public(module):
        return {name: getattr(module, name)
                for name in dir(module) if not name.startswith('_')}

    def to_data(value, annotations=()):
        if value is None or isinstance(value, (bool, int, float, str)):
            return value
        if isinstance(value, models.Model):
            row = {field.attname: to_data(getattr(value, field.attname))
                   for field in value._meta.concrete_fields}
            for name in annotations:
                row[name] = to_data(getattr(value, name, None))
            return row
        if isinstance(value, models.QuerySet):
            names = list(value.query.annotation_select)
            return [to_data(item, names) for item in value]
        if isinstance(value, dict):
            return {str(key): to_data(item) for key, item in value.items()}
        if isinstance(value, (list, tuple, set, frozenset)):
            return [to_data(item) for item in value]
        if isinstance(value, (datetime.date, datetime.time)):
            return value.isoformat()
        return str(value)

    try:
        namespace = public(models)
        namespace.update(public(functions))
        namespace.update(globals())
        result = eval(source, namespace)
        value = to_data(result) if convert else repr(result)
        envelope = {'ok': True, 'value': value}
    except Exception:
        envelope = {'ok': False, 'error': traceback.format_exc()}
    print('FREEZEMAN-EMACS:' + json.dumps(envelope, ensure_ascii=True))
"
  "Python source of the function that evaluates an expression for Emacs.
It prints `freezeman--shell-eval-marker' and a JSON object: ok and
value, or ok and the traceback in error.")

;; Host function: Emacs-only.
(defun freezeman--python-string-literal (text)
  "Return TEXT as a Python string literal.
A JSON string is a valid Python string literal."
  (json-encode-string text))

;; Host function: Emacs-only.
(defun freezeman--parse-json (text)
  "Return the parsed JSON TEXT.
Objects are alists and arrays are lists.  null is `:null' and false is
`:false', so they differ from a missing key."
  (json-parse-string text :object-type 'alist :array-type 'list
                     :null-object :null :false-object :false))

;; Host function: Emacs-only.
(defun freezeman--json-field (object key)
  "Return the value of KEY, a symbol, in OBJECT, a parsed JSON object."
  (alist-get key object))

;; Host function: Emacs-only.
(defun freezeman--lines (text)
  "Return the lines of TEXT."
  (split-string text "\r?\n"))

(defun freezeman--shell-eval-code (source convert)
  "Return the Python code that evaluates the expression SOURCE for Emacs.
If CONVERT is non-nil, the result is the value as JSON.  Else it is the
repr text of the value."
  (let ((literal (freezeman--python-string-literal source))
        (flag (if convert "True" "False")))
    (freezeman--format "%s\n__freezeman_emacs_eval(%s, %s)\n"
                       freezeman--shell-eval-helper-source literal flag)))

(defun freezeman--signal-shell-eval-error (text)
  "Signal `freezeman-manage-shell-eval-error' with the message TEXT."
  (let ((data (list text)))
    (signal 'freezeman-manage-shell-eval-error data)))

;; lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman--shell-eval-output-value (output)
  "Return the value in OUTPUT, the output of `freezeman--shell-eval-code'.
Use the last line with `freezeman--shell-eval-marker'.  OUTPUT can be
nil.  Signal `freezeman-manage-shell-eval-error' if the expression
failed or OUTPUT has no result."
  (let* ((lines (freezeman--lines (or output "")))
         (marker freezeman--shell-eval-marker)
         (marker-length (length marker))
         (json nil))
    (dolist (line lines)
      (let ((start (cl-search marker line)))
        (when start
          (let ((json-start (+ start marker-length)))
            (setq json (cl-subseq line json-start))))))
    (unless json
      (let ((text (freezeman--format "No result from the Django shell: %s"
                                     output)))
        (freezeman--signal-shell-eval-error text)))
    (let* ((envelope (freezeman--parse-json json))
           (ok (freezeman--json-field envelope 'ok)))
      (unless (eq ok t)
        (let ((traceback (freezeman--json-field envelope 'error)))
          (freezeman--signal-shell-eval-error traceback)))
      (freezeman--json-field envelope 'value))))

;;;; View

(defun freezeman--stack-description (kind)
  "Return the menu text of the stack switch, for the stack KIND."
  (format "Stack: %s" kind))

(defun freezeman--stack-detail (kind)
  "Return the stack KIND in parentheses, for the headline of a log entry."
  (format "(%s)" kind))

(defun freezeman--install-tools-report (succeeded buffer-name)
  "Tell the user how the install of the tools ended.
SUCCEEDED is non-nil if it worked.  BUFFER-NAME is the buffer of the
output."
  (if succeeded
      (message "Freezeman language servers installed.  Start Eglot again")
    (message "Installing the Freezeman language servers failed.  See the buffer %s"
             buffer-name)))

(defun freezeman--npm-ci-report (succeeded buffer-name)
  "Tell the user how the install of the frontend packages ended.
SUCCEEDED is non-nil if it worked.  BUFFER-NAME is the buffer of the
output."
  (if succeeded
      (message "Freezeman frontend packages installed.  Run npm start")
    (message "Installing the Freezeman frontend packages failed.  See the buffer %s"
             buffer-name)))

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

(defun freezeman--finding-diagnostic (finding)
  "Return the Flymake diagnostic of the ESLint FINDING in this buffer."
  (let* ((line (plist-get finding :line))
         (column (plist-get finding :column))
         (end-line (plist-get finding :end-line))
         (end-column (plist-get finding :end-column))
         (start (freezeman--eslint-position line column))
         ;; ESLint's end column is the column after the last character.
         (end (and end-line end-column
                   (freezeman--eslint-position end-line end-column)))
         (region (if (and end (< start end))
                     (cons start end)
                   (flymake-diag-region (current-buffer) line column)))
         (type (plist-get finding :type))
         (text (plist-get finding :text)))
    (flymake-make-diagnostic (current-buffer) (car region) (cdr region)
                             type text)))

(defun freezeman--pytest-buffer-name (_mode)
  "Return the name of the buffer of the pytest runs, for `compile'."
  "*freezeman pytest*")

(defun freezeman--collected-test-annotation (tests candidate)
  "Return the completion annotation of CANDIDATE, a node id in TESTS.
Each test is (NODE-ID . KIND).  The annotation is the kind."
  (let* ((test (assoc candidate tests))
         (kind (cdr test)))
    (format "  %s" kind)))

(defun freezeman--show-shell-eval-result (value convert)
  "Show VALUE, a result of `freezeman-manage-shell-eval', in a buffer.
If CONVERT is non-nil, VALUE is Lisp data.  Else it is repr text."
  (let ((buffer (get-buffer-create "*freezeman shell eval*")))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if convert
            (pp value (current-buffer))
          (insert value))
        (goto-char (point-min))))
    (display-buffer buffer)))

;;;; Controller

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
  "Compose files after oci/compose.prod.yaml and oci/compose.dev.yaml.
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

(defvar freezeman-podman-stack 'dev
  "Stack of the commands: `dev' or `prod'.")

(defvar freezeman-podman-dry-run nil
  "If non-nil, the commands start nothing.
They log the command and return its list of words.")

(defvar freezeman-podman--command-history nil
  "History of the commands of the exec and run menus.")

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
      (when (and settings
                 (file-readable-p settings)
                 (with-temp-buffer
                   (insert-file-contents settings)
                   (search-forward freezeman--checkout-marker nil t)))
        (let ((expanded (expand-file-name root)))
          (file-name-as-directory expanded))))))

(defun freezeman--root ()
  "Return the root directory of the Freezeman checkout.
Signal a `user-error' if there is none."
  (or (freezeman--find-root)
      (user-error "Not in a Freezeman project.  Set `freezeman-project-root'")))

(defun freezeman--current-dev-stack (root)
  "Return the dev stack of the checkout ROOT, with the current options."
  (freezeman--dev-stack root freezeman-compose-extra-files))

(defun freezeman--current-menu-stack (root)
  "Return the stack of the menu for the checkout ROOT.
It follows `freezeman-podman-stack' and `freezeman-compose-extra-files'."
  (freezeman--menu-stack root freezeman-podman-stack
                         freezeman-compose-extra-files))

;;;;; Stack

;; lisp/freezeman/freezeman-tests.el tests the stack
;; functions and the commands below in a dry run.
(defun freezeman-podman--services ()
  "Return the service names of the current stack."
  (let* ((root (freezeman--root))
         (stack (freezeman--current-menu-stack root)))
    (podman-runner-services stack)))

(defun freezeman-podman--stack-description (&optional _suffix)
  "Return the menu text of the stack switch."
  (freezeman--stack-description freezeman-podman-stack))

(transient-define-suffix freezeman-podman-toggle-stack ()
  "Switch between the dev and prod stacks."
  :transient t
  :description #'freezeman-podman--stack-description
  (interactive)
  (setq freezeman-podman-stack
        (freezeman--other-stack-kind freezeman-podman-stack)))

;;;;; Running commands

;;;###autoload
(defun freezeman-podman-events-buffer ()
  "Show the events buffer of the current Freezeman checkout."
  (interactive)
  (let* ((root (freezeman--root))
         (stack (freezeman--current-dev-stack root))
         (buffer (podman-runner-events-buffer stack)))
    (pop-to-buffer buffer)))

(defun freezeman-podman--run (cmd)
  "Run the command CMD in the root of the Freezeman checkout.
In a dry run, start nothing and return the list of words."
  (let* ((detail (freezeman--stack-detail freezeman-podman-stack))
         (subcommand (podman-runner-subcommand cmd))
         (buffer-name (format "*freezeman-podman: %s*" subcommand)))
    (if freezeman-podman-dry-run
        (podman-runner-dry-run cmd :detail detail)
      (podman-runner-run-comint cmd :buffer buffer-name :detail detail))))

(defvar freezeman-log-buffer-hook nil
  "Hook run in a buffer that shows a log.
The logs are the container logs and the output of the Django server
and npm start.  The hook runs after the command starts.")

;; After the start: `podman-runner-run-comint' calls `comint-mode', which
;; kills the local variables that a hook function sets.
;; lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman--run-log-buffer-hook (buffer)
  "Run `freezeman-log-buffer-hook' in BUFFER, if BUFFER is live."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (run-hooks 'freezeman-log-buffer-hook))))

(defun freezeman--run-log-hook-of-run (run)
  "Run `freezeman-log-buffer-hook' in the buffer of RUN.
Do nothing if RUN is not a `podman-runner-run', for example the list of
words of a dry run."
  (when (podman-runner-run-p run)
    (let* ((process (podman-runner-run-process-of run))
           (buffer (process-buffer process)))
      (freezeman--run-log-buffer-hook buffer))))

;;;;; Commands in the dev container

;; lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman--ensure-dev (root)
  "Start the `dev' container of ROOT if it does not run.
Signal a `user-error' if `dev' does not mount ROOT at its host path."
  (let ((stack (freezeman--current-dev-stack root)))
    (podman-runner-ensure-service stack "dev")
    ;; The commands give `dev' host file names: python.el temporary
    ;; files, Eglot URIs, the TRAMP directory.  With the default
    ;; CONTAINER_FMS_ROOT, they fail later with obscure errors.
    ;; lisp/freezeman/freezeman-tests.el tests this check.
    (let* ((check (freezeman--mount-check-command stack root))
           (result (podman-runner-run-sync check)))
      (unless (podman-runner-result-ok-p result)
        (user-error "The Freezeman dev container does not mount the checkout at %s.  Set CONTAINER_FMS_ROOT in oci/.env to this path and recreate dev"
                    root)))))

(defun freezeman--kill-buffer (name)
  "Kill the buffer NAME if it exists, with no question."
  (let ((buffer (get-buffer name)))
    (when buffer
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

;; lisp/freezeman/freezeman-tests.el tests this command.
(defun freezeman-podman-dev-shell ()
  "Open a shell in `dev' through TRAMP, at the root of the checkout.
Start `dev' first if it does not run.  If the buffer has a live shell,
switch to it."
  (interactive)
  (let* ((root (freezeman--root))
         (stack (freezeman--current-dev-stack root)))
    (freezeman--ensure-dev root)
    (let ((container (podman-runner-service-container stack "dev")))
      ;; The container mounts the checkout at its host path.
      (podman-runner-tramp-shell container :directory root
                                 :buffer "*freezeman dev shell*"))))

;; lisp/freezeman/freezeman-tests.el tests this command.
(defun freezeman-podman-db-psql ()
  "Run psql in `db' of the dev stack in a SQLi buffer, as postgres.
Start `db' first if it does not run.  If the buffer has a live psql,
switch to it."
  (interactive)
  (let* ((root (freezeman--root))
         (stack (freezeman--current-dev-stack root))
         (buffer-name "*freezeman psql*")
         (process (get-buffer-process buffer-name)))
    ;; `sql-product-interactive' reuses the buffer only if
    ;; `sql-find-sqli-buffer' returns it first.
    (if (process-live-p process)
        (pop-to-buffer buffer-name)
      (podman-runner-ensure-service stack "db")
      (let* ((command (freezeman--psql-command stack))
             (words (podman-runner-command-words command))
             (headline (format "(db) %s" root))
             (command-line (podman-runner-shell-command command)))
        ;; sql.el starts the process.  Log the command that it gets.
        (podman-runner-log stack :kind "psql" :headline headline
                           :body command-line)
        ;; Before the let: a defcustom loaded inside a let of its
        ;; variable does not keep the let value reliably.
        (require 'sql)
        (podman-runner-track command)
        ;; `sql-comint-postgres' puts -U, -h and -p before the options
        ;; and the database after them.  Empty values add nothing.
        (let ((sql-postgres-program (car words))
              (sql-postgres-options (cdr words))
              (sql-postgres-login-params nil)
              (sql-user "")
              (sql-server "")
              (sql-database "")
              (sql-port 0)
              (sql-default-directory nil)
              (default-directory root))
          (sql-postgres buffer-name))))))

;; lisp/freezeman/freezeman-tests.el tests these commands with stubs.
;; lisp/freezeman/freezeman-live-tests.el tests them, and the Eglot
;; functions below, in a real `dev' container.
;;
;; The commands quote each word with `shell-quote-argument', because
;; `async-shell-command' uses cmd.exe on native Windows.  The working
;; directory in `dev' is the root of the checkout.

(defconst freezeman--runserver-buffer "python manage.py runserver"
  "Name of the buffer of `freezeman-manage-runserver'.")

(defconst freezeman--npm-start-buffer "npm start"
  "Name of the buffer of `freezeman-npm-start'.")

(defun freezeman--menu-debug-p ()
  "Return non-nil if the switch -D of the menu `freezeman' is on."
  (let ((flags (transient-args 'freezeman)))
    (and (member freezeman--dape-flag flags) t)))

;;;###autoload
(defun freezeman-manage-runserver (&optional debug)
  "Run the Django development server of the Freezeman backend.
Kill the buffer of an earlier server first.  If DEBUG is nil, run the
server in a comint buffer, where pdb of a `breakpoint()' takes the
input.  Else run it in dape.  Interactively, DEBUG is the switch -D of
`freezeman'.  In a dry run with DEBUG, start nothing and return the
dape configuration."
  (interactive
   (let ((debug (freezeman--menu-debug-p)))
     (list debug)))
  (let* ((root (freezeman--root))
         (default-directory root))
    (if debug
        (let ((launch (freezeman--runserver-launch root)))
          ;; The server in dape listens on the address of the server in
          ;; the buffer.
          (freezeman--kill-buffer freezeman--runserver-buffer)
          (freezeman--start-dape root launch))
      (freezeman--run-server-in-terminal root))))

(defun freezeman--run-server-in-terminal (root)
  "Run the Django server of the checkout ROOT in its comint buffer.
Kill the buffer of an earlier server first."
  (let* ((stack (freezeman--current-dev-stack root))
         (server (freezeman--runserver-command stack))
         (command (podman-runner-shell-command server)))
    (freezeman--ensure-dev root)
    (freezeman--kill-buffer freezeman--runserver-buffer)
    (podman-runner-track server)
    (async-shell-command command freezeman--runserver-buffer)
    (let* ((buffer (get-buffer freezeman--runserver-buffer))
           (process (and buffer (get-buffer-process buffer))))
      ;; pdb prints the file names of `dev'.  They are the host file
      ;; names, because `dev' mounts the checkout at its host path.
      ;; pdbtrack needs the process, and the stubs of the tests start
      ;; none.
      (when process
        (require 'python)
        (with-current-buffer buffer
          (python-pdbtrack-setup-tracking)))
      (freezeman--run-log-buffer-hook buffer))))

;;;###autoload
(defun freezeman-npm-start ()
  "Run \"npm start\" in the Freezeman frontend.
Kill the buffer of an earlier run first.  If the packages are not
installed, run \"npm ci\" first.  After a change to package-lock.json,
run `freezeman-npm-ci'."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (stack (freezeman--current-dev-stack root))
         (npm (freezeman--npm-start-command stack))
         (command (podman-runner-shell-command npm)))
    (freezeman--ensure-dev root)
    (freezeman--kill-buffer freezeman--npm-start-buffer)
    (podman-runner-track npm)
    (async-shell-command command freezeman--npm-start-buffer)
    (let ((buffer (get-buffer freezeman--npm-start-buffer)))
      (freezeman--run-log-buffer-hook buffer))))

(defvar freezeman--manage-shell-process nil
  "Process of the last Django shell that `freezeman-manage-shell' started.")

;;;###autoload
(defun freezeman-manage-shell ()
  "Run the Django shell of the Freezeman backend in an inferior Python.
To restart the shell, kill its buffer and run this command again.
`python-shell-restart' loses the container settings."
  (interactive)
  (freezeman--start-manage-shell t))

(defun freezeman--start-manage-shell (show)
  "Start the Django shell of the Freezeman backend and return its process.
If SHOW is non-nil, show its buffer."
  (let* ((root (freezeman--root))
         (default-directory root)
         (stack (freezeman--current-dev-stack root))
         (dev-command (freezeman--django-shell-command stack))
         (words (podman-runner-command-words dev-command))
         ;; run-python splits its command with `split-string-and-unquote',
         ;; not with a shell, so quote with its inverse.
         (command (combine-and-quote-strings words))
         (temp-directory (expand-file-name
                          freezeman-manage-shell-temp-directory root)))
    (freezeman--ensure-dev root)
    (make-directory temp-directory t)
    (podman-runner-track dev-command)
    (let* ((process
            ;; Prompt detection runs the first word of the command,
            ;; podman-compose, as a Python interpreter.  It fails and
            ;; warns.  The default prompt regexps match the Django shell.
            (let ((python-shell-prompt-detect-enabled nil))
              (run-python command nil show)))
           (buffer (process-buffer process)))
      ;; python.el makes its temporary files in the process buffer.
      ;; The process output, and so the setup code that python.el sends
      ;; at the first prompt, is read only after this command returns.
      (with-current-buffer buffer
        (setq-local temporary-file-directory
                    (file-name-as-directory temp-directory)))
      (setq freezeman--manage-shell-process process))))

(defcustom freezeman-manage-shell-eval-timeout 120
  "Seconds that `freezeman-manage-shell-eval' waits for a new shell."
  :type 'number)

(defvar freezeman--shell-eval-history nil
  "History of the expressions of `freezeman-manage-shell-eval'.")

;; lisp/freezeman/freezeman-tests.el tests this wait.
(defun freezeman--wait-for-first-prompt (process seconds)
  "Wait up to SECONDS until the Django shell PROCESS is ready.
Signal a `user-error' if it exits or the time ends."
  (let ((buffer (process-buffer process))
        (deadline (+ (float-time) seconds)))
    ;; python.el sets this variable and sends its setup code in the same
    ;; process filter call, so the setup is done when it is non-nil.
    (while (not (buffer-local-value 'python-shell--first-prompt-received
                                    buffer))
      (unless (process-live-p process)
        (user-error "The Freezeman Django shell exited.  See its buffer %s"
                    (buffer-name buffer)))
      (when (> (float-time) deadline)
        (user-error "The Freezeman Django shell did not start in %s seconds"
                    seconds))
      (accept-process-output process 0.5))))

(defun freezeman--live-manage-shell-process ()
  "Return the process of a ready Django shell of Freezeman.
Use the shell of `freezeman-manage-shell' if it runs.  Else start one
and wait for its first prompt.  Output before that prompt, like the
banner, would end the read of `python-shell-send-string-no-output'
early."
  (require 'python)
  (let ((process (if (process-live-p freezeman--manage-shell-process)
                     freezeman--manage-shell-process
                   (freezeman--start-manage-shell nil))))
    (freezeman--wait-for-first-prompt process
                                      freezeman-manage-shell-eval-timeout)
    process))

;; lisp/freezeman/freezeman-tests.el tests this command with stubs.
;; lisp/freezeman/freezeman-live-tests.el tests it in a real `dev'.
;;;###autoload
(defun freezeman-manage-shell-eval (source &optional convert)
  "Evaluate the Python expression SOURCE in the Freezeman Django shell.
Use the shell of `freezeman-manage-shell'.  Start it if it does not run.
The names of django.db.models and django.db.models.functions, like
Subquery, OuterRef and Count, are available without an import.

If CONVERT is nil, return the repr text of the value.  Else return the
value as Lisp data: an object (dict, model instance) is an alist with
symbol keys, a list or a QuerySet is a list, None is `:null' and False
is `:false'.  A model instance has its concrete fields and the
annotations of its QuerySet.  Dates are ISO 8601 text.  Decimal, UUID
and other values are their str text.

Signal `freezeman-manage-shell-eval-error' with the traceback if the
expression fails.

Interactively, read SOURCE, set CONVERT with a prefix argument, and
show the result in the buffer *freezeman shell eval*."
  (interactive
   (let ((source (read-string "Python expression: " nil
                              'freezeman--shell-eval-history)))
     (list source current-prefix-arg)))
  (let* ((process (freezeman--live-manage-shell-process))
         (code (freezeman--shell-eval-code source convert))
         (output (python-shell-send-string-no-output code process)))
    (if (not (called-interactively-p 'any))
        (freezeman--shell-eval-output-value output)
      (let ((value (condition-case err
                       (freezeman--shell-eval-output-value output)
                     (freezeman-manage-shell-eval-error
                      (let ((text (cadr err)))
                        (user-error "%s" text))))))
        (freezeman--show-shell-eval-result value convert)
        value))))

;; lisp/freezeman/freezeman-tests.el tests the tool functions.

(defconst freezeman--install-tools-buffer "*freezeman install tools*"
  "Name of the buffer of the output of `freezeman-install-tools'.")

;;;###autoload
(defun freezeman-install-tools ()
  "Install the language servers and eslint_d into `dev' with npm.
npm installs them into the volume of compose.emacs.yaml, so they stay
after the container is created again.  The output is in the buffer
*freezeman install tools*.  Emacs does not wait for npm."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (stack (freezeman--current-dev-stack root))
         (command (freezeman--install-tools-command stack)))
    (freezeman--ensure-dev root)
    (message "Installing the Freezeman language servers in dev...")
    (let ((run (podman-runner-run-comint
                command :buffer freezeman--install-tools-buffer
                :detail "(dev)" :type 'pipe :display #'display-buffer)))
      (podman-runner-subscribe run #'freezeman--on-install-tools-event))))

(defun freezeman--on-install-tools-event (_run event)
  "Report the end of the npm run of `freezeman-install-tools'.
EVENT is an event of the run."
  (pcase event
    (`(:ended ,status)
     (let ((succeeded (eql status 0)))
       (freezeman--install-tools-report succeeded
                                        freezeman--install-tools-buffer)))))

;; lisp/freezeman/freezeman-tests.el tests the npm ci functions.

(defconst freezeman--npm-ci-buffer "*freezeman npm ci*"
  "Name of the buffer of the output of `freezeman-npm-ci'.")

;;;###autoload
(defun freezeman-npm-ci ()
  "Install the packages of the Freezeman frontend in `dev' with \"npm ci\".
npm installs them into the volume of frontend/node_modules of
oci/compose.dev.yaml.  The output is in the buffer *freezeman npm ci*.
Emacs does not wait for npm."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (stack (freezeman--current-dev-stack root))
         (command (freezeman--npm-ci-command stack)))
    (freezeman--ensure-dev root)
    (message "Installing the Freezeman frontend packages in dev...")
    (let ((run (podman-runner-run-comint
                command :buffer freezeman--npm-ci-buffer
                :detail "(dev)" :type 'pipe :display #'display-buffer)))
      (podman-runner-subscribe run #'freezeman--on-npm-ci-event))))

(defun freezeman--on-npm-ci-event (_run event)
  "Report the end of the npm run of `freezeman-npm-ci'.
EVENT is an event of the run."
  (pcase event
    (`(:ended ,status)
     (let ((succeeded (eql status 0)))
       (freezeman--npm-ci-report succeeded freezeman--npm-ci-buffer)))))

(defun freezeman--check-tools (root)
  "Signal a `user-error' if a tool is missing in `dev' of ROOT.
The tools are the language servers and eslint_d."
  (let* ((stack (freezeman--current-dev-stack root))
         (check (freezeman--tools-check-command stack))
         (result (podman-runner-run-sync check)))
    (unless (podman-runner-result-ok-p result)
      (user-error "Language servers are missing in the Freezeman dev container.  Run M-x freezeman-install-tools"))))

;; lisp/freezeman/freezeman-tests.el tests the Eglot functions.
;;;###autoload
(defun freezeman-eglot-contact (&optional _interactive)
  "Return the Eglot contact of the language server in `dev'.
Start `dev' first if it does not run."
  (let* ((root (freezeman--root))
         (python (derived-mode-p 'python-base-mode))
         (stack (freezeman--current-dev-stack root))
         (server-command (freezeman--language-server-command stack python))
         (words (podman-runner-command-words server-command))
         (tsserver-path (and freezeman-tsserver-path
                             (expand-file-name freezeman-tsserver-path
                                               root))))
    (freezeman--ensure-dev root)
    (freezeman--check-tools root)
    ;; Eglot starts the server itself, after this function returns.
    (podman-runner-track server-command)
    ;; Log the command that Eglot gets.
    (let ((headline (format "(dev) %s" root))
          (command-line (podman-runner-shell-command server-command)))
      (podman-runner-log stack :kind "eglot" :headline headline
                         :body command-line))
    (freezeman--eglot-contact-words words python tsserver-path)))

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

(defvar-local freezeman--eslint-run nil
  "Last ESLint run that `freezeman-flymake-eslint' started.")

(defvar freezeman--eslint-requests (make-hash-table :test 'eq :weakness 'key)
  "Table from an ESLint run to a plist (:source BUFFER :report-fn FUNCTION).")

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
  (let ((old-process (and freezeman--eslint-run
                          (podman-runner-run-process-of
                           freezeman--eslint-run))))
    (when (process-live-p old-process)
      (kill-process old-process)))
  (let* ((root (freezeman--root))
         (file (expand-file-name buffer-file-name))
         ;; ESLint 9 looks for the flat config and node_modules/eslint
         ;; in its working directory, not in the directory of the file.
         (package-dir (or (locate-dominating-file file "package.json")
                          root))
         ;; `locate-dominating-file' abbreviates the name to ~/..., and
         ;; the container does not expand ~.  Test:
         ;; `freezeman-tests-flymake-eslint-workdir-under-home'.
         (expanded-dir (expand-file-name package-dir))
         (workdir (directory-file-name expanded-dir))
         (stack (freezeman--current-dev-stack root))
         (command (freezeman--eslint-command stack workdir file))
         (output (generate-new-buffer " *freezeman-eslint*"))
         (source (current-buffer)))
    ;; The output buffer holds only the JSON: `raw' output adds no
    ;; standard error to it, and `quiet' adds no status line.  The run
    ;; keeps the standard error.
    (let* ((run (podman-runner-run-process
                 command :buffer output :type 'pipe :output 'raw
                 :quiet t))
           (process (podman-runner-run-process-of run))
           (request (list :source source :report-fn report-fn)))
      (puthash run request freezeman--eslint-requests)
      (podman-runner-subscribe run #'freezeman--on-eslint-event)
      (setq freezeman--eslint-run run)
      (save-restriction
        (widen)
        (process-send-region process (point-min) (point-max)))
      (process-send-eof process))))

;; Emacs 31 Flymake runs a backend only in `trusted-content' files.
;; ESLint loads the config of the project, but it runs in `dev', which
;; already runs the code of the project.
;; Test: `freezeman-tests-flymake-eslint-always-safe'.
(put 'freezeman-flymake-eslint 'flymake-always-safe t)

(defun freezeman--parse-eslint-output (buffer)
  "Return the parsed JSON in BUFFER, the output of ESLint."
  (with-current-buffer buffer
    (goto-char (point-min))
    (json-parse-buffer :object-type 'plist
                       :array-type 'list
                       :null-object nil
                       :false-object nil)))

(defun freezeman--report-eslint (run output source report-fn)
  "Give the result of the ended ESLint RUN to REPORT-FN.
OUTPUT is the buffer of its output.  SOURCE is the checked buffer."
  (let* ((state (podman-runner-run-state run))
         (signaled (eq state :signaled))
         (status (podman-runner-run-code run))
         (stderr-text (podman-runner-run-stderr run))
         (results (and (freezeman--eslint-parsable-p signaled status)
                       (freezeman--parse-eslint-output output)))
         (outcome (freezeman--eslint-outcome signaled status results
                                             stderr-text))
         (payload (nth 1 outcome)))
    (cl-ecase (car outcome)
      (:findings
       (let ((diagnostics (with-current-buffer source
                            (mapcar #'freezeman--finding-diagnostic
                                    payload))))
         (funcall report-fn diagnostics)))
      (:panic
       (funcall report-fn :panic :explanation payload)))))

(defun freezeman--on-eslint-event (run event)
  "Report the result of the ESLint RUN to Flymake when it ends.
EVENT is an event of RUN.  Ignore the result if the buffer started a
newer run."
  (when (let ((kind (car event)))
          (eq kind :ended))
    (let* ((request (gethash run freezeman--eslint-requests))
           (source (plist-get request :source))
           (report-fn (plist-get request :report-fn))
           (process (podman-runner-run-process-of run))
           (output (process-buffer process)))
      (unwind-protect
          (let ((current (and (buffer-live-p source)
                              (buffer-local-value 'freezeman--eslint-run
                                                  source))))
            (when (eq run current)
              (freezeman--report-eslint run output source report-fn)))
        (kill-buffer output)))))

;;;;; Debugging

;; lisp/freezeman/freezeman-tests.el tests these functions ("Debugging").

(defun freezeman--check-debugpy (root)
  "Signal a `user-error' if debugpy is missing in `dev' of ROOT."
  (let* ((stack (freezeman--current-dev-stack root))
         (check (freezeman--debugpy-check-command stack))
         (result (podman-runner-run-sync check)))
    (unless (podman-runner-result-ok-p result)
      (user-error "debugpy is missing in the Freezeman dev container.  Run M-x freezeman-install-tools"))))

(defun freezeman--start-dape (root launch)
  "Debug a program of the checkout ROOT with debugpy in `dev', in dape.
LAUNCH is the plist of the launch arguments of the program.  Start
`dev' first if it does not run.  In a dry run, start nothing and return
the dape configuration."
  (let* ((stack (freezeman--current-dev-stack root))
         (adapter (freezeman--debugpy-adapter-command stack))
         (words (podman-runner-command-words adapter))
         (config (freezeman--dape-config words root launch)))
    (if freezeman-podman-dry-run
        (progn
          (podman-runner-dry-run adapter :detail "(dev)")
          config)
      (unless (require 'dape nil t)
        (user-error "The package dape is not installed"))
      (freezeman--ensure-dev root)
      (freezeman--check-debugpy root)
      ;; dape starts the adapter itself, in `dape'.
      (podman-runner-track adapter)
      ;; Log the command that dape gets.
      (let ((headline (format "(dev) %s" root))
            (command-line (podman-runner-shell-command adapter)))
        (podman-runner-log stack :kind "dape" :headline headline
                           :body command-line))
      (dape config))))

;;;;; Tests

;; lisp/freezeman/freezeman-tests.el tests the scopes at point and the
;; pytest commands.

(defconst freezeman--test-scope-kinds
  '(("class_definition" . class)
    ("function_definition" . def))
  "Python tree-sitter node types that open a test scope, with their kind.
\"async def\" is a function_definition too.")

(defun freezeman--test-scope-node (node child)
  "Return the node of the scope that NODE opens, or nil.
CHILD is the child of NODE that the walk up from point came from."
  (let ((type (treesit-node-type node)))
    (cond
     ((assoc type freezeman--test-scope-kinds) node)
     ;; On a decorator, point is in the decorated_definition but not in
     ;; its definition.
     ((equal type "decorated_definition")
      (let ((definition (treesit-node-child-by-field-name node "definition")))
        (unless (treesit-node-eq definition child)
          definition))))))

(defun freezeman--test-scope (node)
  "Return the scope (KIND . NAME) of NODE, a scope node."
  (let* ((type (treesit-node-type node))
         (kind-entry (assoc type freezeman--test-scope-kinds))
         (kind (cdr kind-entry))
         (name-node (treesit-node-child-by-field-name node "name"))
         (name (treesit-node-text name-node t)))
    (cons kind name)))

(defun freezeman--test-scopes-at-point ()
  "Return the classes and functions around point, outermost first.
Each element is (KIND . NAME), as `freezeman--test-node-id' takes them.
Signal a `user-error' if the buffer has no Python tree-sitter parser."
  (unless (and (treesit-available-p)
               (treesit-parser-list nil 'python))
    (user-error "This needs the tree-sitter parser of Python.  Use python-ts-mode"))
  (let ((node (treesit-node-at (point) 'python))
        (child nil)
        (scopes nil))
    (while node
      (let ((scope-node (freezeman--test-scope-node node child)))
        (when scope-node
          (let ((scope (freezeman--test-scope scope-node)))
            (push scope scopes))))
      (setq child node
            node (treesit-node-parent node)))
    scopes))

(defun freezeman--pytest-node-id (level backend)
  "Return the pytest node id of the test at LEVEL in this buffer.
LEVEL is `file', `class' or `function'.  The path of the node id is
relative to BACKEND.  Signal a `user-error' if there is no such test."
  (let* ((path (file-relative-name buffer-file-name backend))
         (scopes (unless (eq level 'file)
                   (freezeman--test-scopes-at-point))))
    (condition-case err
        (freezeman--test-node-id path scopes level)
      (freezeman-no-test-at-point
       (let ((text (cadr err)))
         (user-error "%s" text))))))

(defun freezeman--pytest-run (level flags)
  "Run pytest with FLAGS in `dev' on the test at LEVEL of this buffer.
LEVEL is `all', `file', `class' or `function'.  At `all', run all the
backend tests, from any buffer of the checkout.  In a dry run, start
nothing and return the list of words."
  (let* ((root (freezeman--root))
         (backend (expand-file-name "backend/" root)))
    (unless (or (eq level 'all)
                (and buffer-file-name
                     (file-in-directory-p buffer-file-name backend)))
      (user-error "This buffer does not visit a file in %s" backend))
    (let ((node-id (unless (eq level 'all)
                     (freezeman--pytest-node-id level backend))))
      (freezeman--pytest-run-node-id root node-id flags))))

(defun freezeman--pytest-run-node-id (root node-id flags)
  "Run pytest with FLAGS in `dev' of the checkout ROOT on NODE-ID.
NODE-ID is relative to backend/.  If it is nil, run all the backend
tests.  If FLAGS has the switch -D of the menu, run pytest in dape.
Else run it in a compilation buffer.  In a dry run, start nothing and
return the list of words, or the dape configuration."
  (let* ((split (freezeman--pytest-debug-flags flags))
         (debug (car split))
         (pytest-flags (cdr split))
         (backend (expand-file-name "backend/" root))
         ;; The checkout has the same path in `dev'.
         (container-backend (directory-file-name backend)))
    (if debug
        (let ((launch (condition-case nil
                          (freezeman--pytest-launch container-backend
                                                    pytest-flags node-id)
                        (freezeman-debug-parallel
                         (user-error "pytest-xdist cannot run in dape.  Turn off -n")))))
          (freezeman--start-dape root launch))
      (freezeman--pytest-compile root container-backend node-id
                                 pytest-flags))))

(defun freezeman--pytest-compile (root container-backend node-id flags)
  "Run pytest with FLAGS on NODE-ID in a compilation buffer.
ROOT is the checkout.  CONTAINER-BACKEND is backend/ of ROOT in `dev'.
In a dry run, start nothing and return the list of words."
  (let* ((backend (file-name-as-directory container-backend))
         (stack (freezeman--current-dev-stack root))
         (command (freezeman--pytest-command stack container-backend
                                             flags node-id)))
    (if freezeman-podman-dry-run
        (podman-runner-dry-run command :detail "(dev)")
      (freezeman--ensure-dev root)
      (let ((headline (format "(dev) %s" (or node-id "all tests")))
            (command-line (podman-runner-shell-command command))
            ;; pytest prints the file names relative to backend/.  So
            ;; compilation-mode finds them from there.
            (default-directory backend)
            (compilation-buffer-name-function
             #'freezeman--pytest-buffer-name))
        ;; compile starts the process.  Log the command that it gets.
        (podman-runner-log stack :kind "pytest" :headline headline
                           :body command-line)
        (podman-runner-track command)
        (compile command-line)))))

(defun freezeman--collect-tests (root)
  "Return the tests that pytest collects in `dev' of the checkout ROOT.
Each test is (NODE-ID . KIND), as `freezeman--collected-tests' gives
them.  A dry run collects too, because the choice of a test needs the
list.  Signal a `user-error' if the collection fails."
  (let* ((backend (expand-file-name "backend/" root))
         (stack (freezeman--current-dev-stack root))
         (container-backend (directory-file-name backend))
         (command (freezeman--pytest-collect-command stack
                                                     container-backend)))
    (unless freezeman-podman-dry-run
      (freezeman--ensure-dev root))
    (message "Collecting the Freezeman tests...")
    (let* ((result (podman-runner-run-sync command))
           (status (podman-runner-result-status result)))
      (unless (freezeman--pytest-collect-ok-p status)
        (user-error "pytest could not collect the tests.  See the events buffer (E in the podman menu)"))
      (let ((output (podman-runner-result-output result)))
        (freezeman--collected-tests output)))))

(defun freezeman--read-collected-test (tests)
  "Read a node id of TESTS in the minibuffer, and return it.
Each test is (NODE-ID . KIND).  Keep the order of TESTS."
  (let* ((annotate (apply-partially #'freezeman--collected-test-annotation
                                    tests))
         (metadata `(metadata (category . freezeman-pytest-node-id)
                              (display-sort-function . identity)
                              (cycle-sort-function . identity)
                              (annotation-function . ,annotate)))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      metadata
                    (complete-with-action action tests string predicate)))))
    (completing-read "Test: " table nil t)))

(defun freezeman--pytest-select (kinds flags)
  "Read a collected test of KINDS and run pytest with FLAGS on it in `dev'.
KINDS is a list of the kinds of `freezeman--node-id-tests', or nil for
all of them.  In a dry run, start nothing and return the list of words."
  (let* ((root (freezeman--root))
         (collected (freezeman--collect-tests root))
         (tests (freezeman--tests-of-kinds collected kinds)))
    (unless tests
      (user-error "pytest collected no test of this kind"))
    (let ((node-id (freezeman--read-collected-test tests)))
      (freezeman--pytest-run-node-id root node-id flags))))

;;;###autoload
(defun freezeman-pytest-file (flags)
  "Run pytest with FLAGS in `dev' on the file of this buffer."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-run 'file flags))

;;;###autoload
(defun freezeman-pytest-class (flags)
  "Run pytest with FLAGS in `dev' on the test class at point."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-run 'class flags))

;;;###autoload
(defun freezeman-pytest-function (flags)
  "Run pytest with FLAGS in `dev' on the test method or function at point."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-run 'function flags))

;; lisp/freezeman/freezeman-tests.el tests this command.
;;;###autoload
(defun freezeman-pytest-all (flags)
  "Run pytest with FLAGS in `dev' on all the backend tests."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-run 'all flags))

;;;###autoload
(defun freezeman-pytest-select-file (flags)
  "Run pytest with FLAGS in `dev' on a test file that pytest collects."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-select '(file) flags))

;;;###autoload
(defun freezeman-pytest-select-class (flags)
  "Run pytest with FLAGS in `dev' on a test class that pytest collects."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-select '(class) flags))

;;;###autoload
(defun freezeman-pytest-select-function (flags)
  "Run pytest with FLAGS in `dev' on a test method or function.
The choices are the methods, functions and parametrized tests that
pytest collects."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-select '(function parameter) flags))

;;;###autoload
(defun freezeman-pytest-select (flags)
  "Run pytest with FLAGS in `dev' on a test that pytest collects.
The choices are the files, classes, methods, functions and parametrized
tests."
  (interactive
   (let ((flags (transient-args 'freezeman-pytest)))
     (list flags)))
  (freezeman--pytest-select nil flags))

;;;;; Compose commands

(defun freezeman-podman--compose (words)
  "Run podman-compose with the files of the stack and WORDS."
  (let* ((root (freezeman--root))
         (stack (freezeman--current-menu-stack root))
         (command (apply #'podman-runner-compose stack words)))
    (freezeman-podman--run command)))

(defun freezeman-podman--podman (&rest args)
  "Run \"podman\" with ARGS in the root of the Freezeman checkout."
  (let* ((root (freezeman--root))
         (stack (freezeman--current-menu-stack root))
         (command (apply #'podman-runner-podman stack args)))
    (freezeman-podman--run command)))

(defun freezeman-podman--in-service (subcommand flags service command)
  "Run SUBCOMMAND (exec or run) with FLAGS of SERVICE.
COMMAND is a string.  Split it into words."
  (let* ((words (split-string-and-unquote command))
         (all (freezeman--in-service-args subcommand flags service words)))
    (freezeman-podman--compose all)))

;;;;;; Reading arguments

(defun freezeman-podman--read-services ()
  "Read service names.  Empty input means all services."
  (let ((services (freezeman-podman--services)))
    (completing-read-multiple "Services (empty for all): " services)))

(defun freezeman-podman--read-in-service (menu)
  "Read the flags of MENU, a service and a command."
  (let* ((flags (transient-args menu))
         (services (freezeman-podman--services))
         (default-service (freezeman--default-service freezeman-podman-stack))
         (service (completing-read "Service: " services nil t nil nil
                                   default-service))
         (default-command (freezeman--default-container-command
                           freezeman-podman-stack))
         (prompt (format "Command in %s: " service))
         (command (read-string prompt nil 'freezeman-podman--command-history
                               default-command)))
    (list flags service command)))

(defun freezeman-podman--read-containers (prompt initial-input _history)
  "Read container names for the colored logs.  Return one string.
Use PROMPT and INITIAL-INPUT.  The names have commas between them."
  (let* ((root (freezeman--root))
         (stack (freezeman--current-menu-stack root))
         (names (podman-runner-project-containers stack))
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
  (let ((run (freezeman-podman--compose-services "logs" flags services)))
    (freezeman--run-log-hook-of-run run)
    run))

(defun freezeman-podman-exec (flags service command)
  "Run COMMAND in SERVICE with \"podman-compose exec\" and FLAGS."
  (interactive (freezeman-podman--read-in-service 'freezeman-podman-exec-menu))
  (let* ((root (freezeman--root))
         (stack (freezeman--current-menu-stack root))
         (words (split-string-and-unquote command))
         (id (freezeman--exec-id service))
         (exec (podman-runner-exec stack :service service :flags flags
                                   :command words :id id)))
    (freezeman-podman--run exec)))

(defun freezeman-podman-run (flags service command)
  "Run COMMAND in a new container of SERVICE with \"podman-compose run\".
FLAGS are the flags of the command."
  (interactive (freezeman-podman--read-in-service 'freezeman-podman-run-menu))
  (freezeman-podman--in-service "run" flags service command))

;;;;; Podman commands

(defun freezeman-podman-containers ()
  "Run \"podman ps -a\"."
  (interactive)
  (freezeman-podman--podman "ps" "-a"))

(defun freezeman-podman-images ()
  "Run \"podman images\"."
  (interactive)
  (freezeman-podman--podman "images"))

(defun freezeman-podman-volumes ()
  "Run \"podman volume ls\"."
  (interactive)
  (freezeman-podman--podman "volume" "ls"))

(defun freezeman-podman-remove-db-volume ()
  "Remove the volume of the database, after a confirmation."
  (interactive)
  (let ((question (format "Delete the volume %s and the database in it? "
                          freezeman-podman--db-volume)))
    (when (or freezeman-podman-dry-run (yes-or-no-p question))
      (freezeman-podman--podman "volume" "rm" freezeman-podman--db-volume))))

(defun freezeman-podman-inspect-log-config (name)
  "Show the log configuration of the container NAME."
  (interactive
   (let* ((root (freezeman--root))
          (stack (freezeman--current-menu-stack root))
          (names (podman-runner-project-containers stack :all t))
          (name (completing-read "Container: " names nil t)))
     (list name)))
  (freezeman-podman--podman
   "inspect" "--format" "{{.HostConfig.LogConfig}}" name))

(defun freezeman-podman-cgroup-manager ()
  "Show the cgroup manager of podman."
  (interactive)
  (freezeman-podman--podman "info" "--format" "{{.Host.CgroupManager}}"))

(defun freezeman-podman-color-logs (containers)
  "Follow the colored logs of CONTAINERS, a list of names.
If CONTAINERS is nil, use all running containers of the project."
  (interactive
   (let* ((args (transient-args 'freezeman-podman-color-logs-menu))
          (value (transient-arg-value "--containers=" args))
          (names (and value (split-string value "," t))))
     (list names)))
  (let* ((root (freezeman--root))
         (stack (freezeman--current-menu-stack root))
         (running (unless containers
                    (podman-runner-project-containers stack)))
         (chosen (or containers running))
         (args (freezeman--color-logs-args chosen)))
    (unless chosen
      (user-error "No running Freezeman container"))
    (let ((run (apply #'freezeman-podman--podman args)))
      (freezeman--run-log-hook-of-run run)
      run)))

;;;;; Restore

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
      (let* ((stack (freezeman--current-dev-stack root))
             (steps (freezeman--restore-steps stack file migrate
                                              reset-role)))
        (if freezeman-podman-dry-run
            (let ((total (length steps))
                  (index 0)
                  (stack-detail (freezeman--stack-detail
                                 freezeman-podman-stack)))
              (dolist (step steps)
                (setq index (1+ index))
                (let* ((command (podman-runner-step-command step))
                       (detail (format "%s restore step %d/%d"
                                       stack-detail index total)))
                  (podman-runner-dry-run command :detail detail)))
              steps)
          (podman-runner-run-steps steps
                                   :buffer "*freezeman-podman: restore*"
                                   :label "Freezeman restore"))))))

;;;;; Menus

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
    ("D" "psql in db (SQLi)" freezeman-podman-db-psql)
    ("E" "Events buffer" freezeman-podman-events-buffer)]])

;;;###autoload (autoload 'freezeman-pytest "freezeman" nil t)
(transient-define-prefix freezeman-pytest ()
  "Run the Freezeman backend tests with pytest in `dev'."
  ;; The test database survives between runs, so a run skips the
  ;; migrations.  --create-db recreates it even with --reuse-db.
  ;; freezeman-tests-pytest-db-flags in
  ;; lisp/freezeman/freezeman-tests.el tests these flags.
  :value '("--reuse-db")
  ["Flags"
   ("-x" "Stop at the first failure" "--exitfirst")
   ("-v" "Verbose" "-v")
   ("-l" "Only the last failures" "--lf")
   ("-s" "No output capture" "-s")
   ("-r" "Reuse the test database" "--reuse-db")
   ("-C" "Recreate the test database" "--create-db")
   ("-n" "Parallel (pytest-xdist)" "--numprocesses=auto")
   ;; The value is `freezeman--dape-flag'.  pytest never gets it.
   ("-D" "Debug in dape" "--dape")]
  ["Run"
   ("a" "All tests" freezeman-pytest-all)
   ("f" "File of the buffer" freezeman-pytest-file)
   ("c" "Class at point" freezeman-pytest-class)
   ("m" "Method or function at point" freezeman-pytest-function)]
  ["Search collected tests"
   ("s f" "File..." freezeman-pytest-select-file)
   ("s c" "Class..." freezeman-pytest-select-class)
   ("s m" "Method or function..." freezeman-pytest-select-function)
   ("s a" "Any..." freezeman-pytest-select)])

;; lisp/freezeman/freezeman-tests.el tests this menu.
;; Events buffer is also here, because the buffer logs the commands of
;; both menus.
;;;###autoload (autoload 'freezeman "freezeman" nil t)
(transient-define-prefix freezeman ()
  "Menu of the Freezeman commands."
  ;; The value is `freezeman--dape-flag'.  Only r reads it.
  ["Switches"
   ("-D" "Debug the server (r) in dape" "--dape")]
  [["Run in dev"
    ("r" "Django server (manage.py runserver)" freezeman-manage-runserver)
    ("n" "Frontend (npm start)" freezeman-npm-start)
    ("s" "Django shell (manage.py shell)" freezeman-manage-shell)
    ("e" "Eval in the Django shell" freezeman-manage-shell-eval)]
   ["Tools"
    ("i" "Install the language servers" freezeman-install-tools)
    ("c" "Install the frontend packages (npm ci)" freezeman-npm-ci)
    ("p" "Podman..." freezeman-podman)
    ("t" "Tests (pytest)..." freezeman-pytest)
    ("E" "Events buffer" freezeman-podman-events-buffer)]])

(provide 'freezeman)

;;; freezeman.el ends here
