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
;; Example with use-package:
;;
;;   (use-package freezeman
;;     :load-path ("path/to/podman-runner" "path/to/freezeman")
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
(require 'flymake)
(require 'transient)
(require 'podman-runner)

(defvar eglot-server-programs)
(declare-function eglot-managed-p "eglot")
(defvar python-shell-prompt-detect-enabled)
(defvar sql-postgres-program)
(defvar sql-postgres-options)
(defvar sql-postgres-login-params)
(defvar sql-user)
(defvar sql-server)
(defvar sql-database)
(defvar sql-port)
(defvar sql-default-directory)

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

(defconst freezeman-podman--project "freezeman"
  "Name of the compose project of Freezeman.")

;; lisp/freezeman/freezeman-tests.el tests the files of this stack.
(defun freezeman--stack (root)
  "Return the dev stack of the checkout ROOT.
The files are oci/compose.prod.yaml, oci/compose.dev.yaml and the files of
`freezeman-compose-extra-files'."
  (let* ((oci (file-name-concat root "oci"))
         (base (list (file-name-concat oci "compose.prod.yaml")
                     (file-name-concat oci "compose.dev.yaml")))
         (files (append base freezeman-compose-extra-files)))
    (podman-runner-stack :workdir root :files files
                         :project freezeman-podman--project)))

(defvar freezeman-podman-stack 'dev
  "Stack of the commands: `dev' or `prod'.")

(defvar freezeman-podman-dry-run nil
  "If non-nil, the commands start nothing.
They log the command and return its list of words.")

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
  (let* ((root (freezeman--root))
         (stack (freezeman-podman--stack root)))
    (podman-runner-services stack)))

(defun freezeman-podman--stack (root)
  "Return the stack of the menu for the checkout ROOT.
The dev stack keeps the files of `freezeman-compose-extra-files'.  The
prod stack has no \"dev\" service for them to override."
  (if (eq freezeman-podman-stack 'prod)
      (let* ((oci (file-name-concat root "oci"))
             (prod (file-name-concat oci "compose.prod.yaml")))
        (podman-runner-stack :workdir root :files (list prod)
                             :project freezeman-podman--project))
    (freezeman--stack root)))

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

;;;; Running commands

;;;###autoload
(defun freezeman-podman-events-buffer ()
  "Show the events buffer of the current Freezeman checkout."
  (interactive)
  (let* ((root (freezeman--root))
         (stack (freezeman--stack root))
         (buffer (podman-runner-events-buffer stack)))
    (pop-to-buffer buffer)))

(defun freezeman-podman--stack-detail ()
  "Return the stack in parentheses, for the headline of a log entry."
  (format "(%s)" freezeman-podman-stack))

(defun freezeman-podman--run (cmd)
  "Run the command CMD in the root of the Freezeman checkout.
In a dry run, start nothing and return the list of words."
  (let* ((detail (freezeman-podman--stack-detail))
         (subcommand (podman-runner-subcommand cmd))
         (buffer-name (format "*freezeman-podman: %s*" subcommand)))
    (if freezeman-podman-dry-run
        (podman-runner-dry-run cmd :detail detail)
      (podman-runner-run-comint cmd :buffer buffer-name :detail detail))))

;;;; Commands in the dev container

;; lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman--ensure-dev (root)
  "Start the `dev' container of ROOT if it does not run.
Signal a `user-error' if `dev' does not mount ROOT at its host path."
  (let ((stack (freezeman--stack root)))
    (podman-runner-ensure-service stack "dev")
    ;; The commands give `dev' host file names: python.el temporary
    ;; files, Eglot URIs, the TRAMP directory.  With the default
    ;; CONTAINER_FMS_ROOT, they fail later with obscure errors.
    ;; lisp/freezeman/freezeman-tests.el tests this check.
    (let* ((check (podman-runner-exec stack :service "dev" :tty nil
                                      :command (list "test" "-d" root)))
           (result (podman-runner-run-sync check))
           (status (car result)))
      (unless (eql status 0)
        (user-error "The Freezeman dev container does not mount the checkout at %s.  Set CONTAINER_FMS_ROOT in oci/.env to this path and recreate dev"
                    root)))))

(defun freezeman--dev-command (root &rest args)
  "Return the command that runs ARGS in `dev' of ROOT."
  (let ((stack (freezeman--stack root)))
    (podman-runner-exec stack :service "dev" :command args)))

(defun freezeman--dev-shell-command (root &rest args)
  "Return a shell command that runs ARGS in the `dev' container of ROOT."
  (let ((command (apply #'freezeman--dev-command root args)))
    (podman-runner-shell-command command)))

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
         (stack (freezeman--stack root)))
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
         (stack (freezeman--stack root))
         (buffer-name "*freezeman psql*")
         (process (get-buffer-process buffer-name)))
    ;; `sql-product-interactive' reuses the buffer only if
    ;; `sql-find-sqli-buffer' returns it first.
    (if (process-live-p process)
        (pop-to-buffer buffer-name)
      (podman-runner-ensure-service stack "db")
      ;; exec gives the container a TTY with echo on, and readline
      ;; echoes the input again.  Without a TTY, psql shows no prompt.
      ;; -P pager=off is the default of `sql-postgres-options', which
      ;; the command replaces.  The db container has POSTGRES_DB from
      ;; .env.
      (let* ((script (concat "stty -echo && exec psql --no-readline"
                             " -P pager=off -U postgres -d \"$POSTGRES_DB\""))
             (container-command (list "sh" "-c" script))
             (command (podman-runner-exec stack :service "db"
                                          :command container-command))
             (words (podman-runner-command-words command))
             (headline (format "(db) %s" root))
             (command-line (podman-runner-shell-command command)))
        ;; sql.el starts the process.  Log the command that it gets.
        (podman-runner-log stack :kind "psql" :headline headline
                           :body command-line)
        ;; Before the let: a defcustom loaded inside a let of its
        ;; variable does not keep the let value reliably.
        (require 'sql)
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

;;;###autoload
(defun freezeman-manage-runserver ()
  "Run the Django development server of the Freezeman backend.
Kill the buffer of an earlier server first."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         ;; uwsgi in `dev' forwards each request of web-dev to this
         ;; address (oci/backend/uwsgi.dev.ini of the checkout).
         (command (freezeman--dev-shell-command
                   root "python" "backend/manage.py" "runserver" "127.0.0.1:8001")))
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
         ;; 0.0.0.0, because web-dev connects to the container IP.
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
         (dev-command (freezeman--dev-command
                       root "sh" "-c"
                       "stty -echo && exec python backend/manage.py shell"))
         (words (podman-runner-command-words dev-command))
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
         (stack (freezeman--stack root))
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
         (command (podman-runner-exec stack :service "dev" :tty nil
                                      :command (list "sh" "-c" script))))
    (freezeman--ensure-dev root)
    (message "Installing the Freezeman language servers in dev...")
    (podman-runner-run-comint
     command :buffer "*freezeman install tools*" :detail "(dev)"
     :type 'pipe :display #'display-buffer
     :sentinel #'freezeman--install-tools-sentinel)))

(defun freezeman--install-tools-sentinel (process _event)
  "Report the end of the npm PROCESS of `freezeman-install-tools'."
  (let ((state (process-status process)))
    (when (memq state '(exit signal))
      (let* ((status (podman-runner-finish process))
             (buffer (process-buffer process))
             (name (buffer-name buffer)))
        (if (and (eq state 'exit) (eql status 0))
            (message "Freezeman language servers installed.  Start Eglot again")
          (message "Installing the Freezeman language servers failed.  See the buffer %s"
                   name))))))

(defun freezeman--check-tools (root)
  "Signal a `user-error' if a tool is missing in `dev' of ROOT.
The tools are the language servers and eslint_d."
  (let* ((stack (freezeman--stack root))
         (script (concat "command -v basedpyright-langserver"
                         " && command -v typescript-language-server"
                         " && command -v eslint_d"))
         (check (podman-runner-exec stack :service "dev" :tty nil
                                    :command (list "sh" "-c" script)))
         (result (podman-runner-run-sync check))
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
         (stack (freezeman--stack root))
         ;; -T: no pseudo-TTY.  A TTY would change the bytes of the LSP
         ;; stream.
         (server-command (podman-runner-exec stack :service "dev" :tty nil
                                             :command (list server "--stdio")))
         (command (podman-runner-command-words server-command)))
    (freezeman--ensure-dev root)
    (freezeman--check-tools root)
    ;; Eglot starts the server itself.  Log the command that it gets.
    (let ((headline (format "(dev) %s" root))
          (command-line (podman-runner-shell-command server-command)))
      (podman-runner-log stack :kind "eglot" :headline headline
                         :body command-line))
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
         (stack (freezeman--stack root))
         ;; -T: no pseudo-TTY.  A TTY would change the bytes of the JSON
         ;; output.
         (command (podman-runner-exec
                   stack :service "dev" :tty nil :container-workdir workdir
                   :command (list "eslint_d" "--stdin" "--stdin-filename" file
                                  "--format" "json")))
         (output (generate-new-buffer " *freezeman-eslint*"))
         (stderr (generate-new-buffer " *freezeman-eslint stderr*"))
         (source (current-buffer)))
    ;; The output buffer holds only the JSON, so the standard error goes
    ;; to its own buffer, and the sentinel adds no status line.
    (let ((process (podman-runner-run-process
                    command :buffer output :type 'pipe :filter nil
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
      (podman-runner-finish process)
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
         (stack (freezeman-podman--stack root))
         (command (apply #'podman-runner-compose stack words)))
    (freezeman-podman--run command)))

(defun freezeman-podman--podman (&rest args)
  "Run \"podman\" with ARGS in the root of the Freezeman checkout."
  (let* ((root (freezeman--root))
         (stack (freezeman-podman--stack root))
         (command (apply #'podman-runner-podman stack args)))
    (freezeman-podman--run command)))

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
         (stack (freezeman-podman--stack root))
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
          (stack (freezeman-podman--stack root))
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
         (stack (freezeman-podman--stack root))
         (running (unless containers
                    (podman-runner-project-containers stack)))
         (chosen (or containers running))
         (args (append '("logs" "-f" "--names" "--color") chosen)))
    (unless chosen
      (user-error "No running Freezeman container"))
    (apply #'freezeman-podman--podman args)))

;;;; Restore

;; lisp/freezeman/freezeman-tests.el tests the steps in a
;; dry run.
(defun freezeman-podman--restore-steps (root file migrate reset-role)
  "Return the steps that restore the backup FILE in the dev stack of ROOT.
Each step is a plist for `podman-runner-run-steps'.
If MIGRATE is non-nil, add the Django migrations.  If RESET-ROLE is
non-nil, give the role of the application its development settings.
The container steps use -T, because they run without a pty."
  (let* ((stack (freezeman-podman--stack root))
         (down (podman-runner-compose stack "down"))
         (remove-volume (podman-runner-podman
                         stack "volume" "rm" freezeman-podman--db-volume))
         (up-db (podman-runner-compose stack "up" "-d" "db"))
         (ready (podman-runner-exec
                 stack :service "db" :tty nil
                 :command '("pg_isready" "-h" "127.0.0.1" "-U" "postgres"
                            "-d" "fms")))
         ;; The dump has the role postgres.  The server has it already.
         (restore-script (concat "gunzip -c"
                                 " | grep -vE '^(CREATE|ALTER) ROLE postgres[ ;]'"
                                 " | psql -U postgres -d postgres"))
         (restore (podman-runner-exec
                   stack :service "db" :tty nil
                   :command (list "sh" "-c" restore-script)))
         (up-all (podman-runner-compose stack "up" "-d"))
         (migrate-script (concat "cd backend && python manage.py migrate"
                                 " && python manage.py createinitialrevisions"))
         (migrate-command (podman-runner-exec
                           stack :service "dev" :tty nil
                           :command (list "sh" "-c" migrate-script)))
         ;; The db container has these variables from .env, so Emacs
         ;; never reads the password.
         (role-script (concat "psql -U postgres -d postgres"
                              " -c \"ALTER ROLE \\\"$FMS_DB_USER\\\" LOGIN CREATEDB"
                              " PASSWORD '$FMS_DB_PASSWORD'\""
                              " -c \"ALTER DATABASE \\\"$POSTGRES_DB\\\""
                              " OWNER TO \\\"$FMS_DB_USER\\\"\""))
         (reset-command (podman-runner-exec
                         stack :service "db" :tty nil
                         :command (list "sh" "-c" role-script)))
         (step-down (list :command down))
         (step-remove (list :command remove-volume))
         (step-up-db (list :command up-db))
         (step-ready (list :command ready
                           :retry freezeman-podman--pg-ready-tries
                           :retry-delay freezeman-podman--pg-ready-delay))
         (step-restore (list :command restore :stdin-file file))
         (step-up-all (list :command up-all))
         (step-migrate (list :command migrate-command))
         (step-reset (list :command reset-command))
         (steps (list step-down step-remove step-up-db step-ready
                      step-restore step-up-all))
         (migrate-steps (and migrate (list step-migrate)))
         (reset-steps (and reset-role (list step-reset))))
    (append steps migrate-steps reset-steps)))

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
      (let ((steps (freezeman-podman--restore-steps
                    root file migrate reset-role)))
        (if freezeman-podman-dry-run
            (let ((total (length steps))
                  (index 0)
                  (stack (freezeman-podman--stack-detail)))
              (dolist (step steps)
                (setq index (1+ index))
                (let* ((command (plist-get step :command))
                       (detail (format "%s restore step %d/%d"
                                       stack index total)))
                  (podman-runner-dry-run command :detail detail)))
              steps)
          (podman-runner-run-steps steps
                                   :buffer "*freezeman-podman: restore*"
                                   :label "Freezeman restore"))))))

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
    ("D" "psql in db (SQLi)" freezeman-podman-db-psql)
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
