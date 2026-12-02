;;; freezeman.el --- Commands for Freezeman development -*- lexical-binding: t -*-

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>

;;; Commentary:

;; Commands to run the parts of a Freezeman checkout
;; (https://github.com/c3g/freezeman) from Emacs:
;;
;; - `freezeman-backend': Django development server
;;   ("python manage.py runserver").
;; - `freezeman-frontend': "npm start" in the frontend.
;; - `freezeman-shell': Django shell in an inferior Python buffer.
;; - `freezeman-eglot-setup': run the language servers through Eglot.
;; - `freezeman-install-tools': install the language servers and
;;   eslint_d.
;; - `freezeman-flymake-eslint-setup': show ESLint diagnostics
;;   beside the Eglot diagnostics.  ESLint only reports.  It does not
;;   fix the code.
;;
;; All of them run in the `dev' container of oci/compose.dev.yaml
;; (see oci/DEVELOPMENT.md of the checkout).  They use
;; "podman-compose exec" with oci/compose.base.yaml, oci/compose.dev.yaml
;; and the files of `freezeman-compose-extra-files' (default
;; compose.emacs.yaml next to this file).  If `dev' does not run, they
;; start it first with "podman-compose up -d --no-recreate dev".  If
;; it runs, they reuse it.
;;
;; Eglot sends host file names to the servers.  So the container must
;; mount the checkout at its host path: set CONTAINER_FMS_ROOT in
;; oci/.env to the absolute path of the checkout, then rebuild the
;; images.  The servers (basedpyright-langserver and
;; typescript-language-server) and eslint_d must be on the PATH of
;; `dev'.
;; compose.emacs.yaml adds them through a volume.  Install them with
;; `freezeman-install-tools'.  If one is missing, `freezeman-eglot-contact'
;; signals an error.
;;
;; The commands find the checkout as follows:
;; 1. If `freezeman-project-root' is set, they use it.
;; 2. Else, they use the root of the current project, if it is a
;;    Freezeman checkout.
;;
;; Example with use-package:
;;
;;   (use-package freezeman
;;     :load-path "path/to/freezeman"
;;     :commands (freezeman-backend freezeman-frontend freezeman-shell
;;                freezeman-install-tools freezeman-eglot-setup
;;                freezeman-flymake-eslint-setup)
;;     :hook (((python-base-mode js-base-mode typescript-ts-base-mode)
;;             . freezeman-eglot-setup)
;;            (eglot-managed-mode . freezeman-flymake-eslint-setup))
;;     :custom
;;     (freezeman-project-root "~/projects/freezeman/"))

;;; Code:

(require 'project)
(require 'subr-x)
(require 'flymake)

(defvar eglot-server-programs)
(declare-function eglot-managed-p "eglot")
(defvar python-shell-prompt-detect-enabled)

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
  "Compose files after oci/compose.base.yaml and oci/compose.dev.yaml.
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
(defcustom freezeman-shell-temp-directory "logs/emacs-tmp/"
  "Directory of the temporary files of `freezeman-shell'.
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

(defun freezeman--compose-args (root)
  "Return the \"-f FILE\" arguments of podman-compose for ROOT.
The files are oci/compose.base.yaml, oci/compose.dev.yaml and the files of
`freezeman-compose-extra-files'."
  (let* ((oci (file-name-concat root "oci"))
         (base (list (file-name-concat oci "compose.base.yaml")
                     (file-name-concat oci "compose.dev.yaml")))
         (extra (mapcar (lambda (file) (expand-file-name file root))
                        freezeman-compose-extra-files))
         (files (append base extra)))
    (mapcan (lambda (file) (list "-f" file)) files)))

;; lisp/freezeman/freezeman-tests.el tests this function.
(defun freezeman--ensure-dev (root)
  "Start the `dev' container of ROOT if it does not run."
  (unless (executable-find "podman-compose")
    (user-error "podman-compose is not installed"))
  (let* ((compose-args (freezeman--compose-args root))
         ;; podman-compose ps has no --filter option.  It lists the
         ;; containers of the project, also the stopped ones.  The
         ;; labels are one comma-separated string.
         (ps-args (append compose-args
                          (list "ps" "--format" "{{.State}},{{.Labels}},")))
         (ps-output (with-temp-buffer
                      (apply #'call-process "podman-compose" nil '(t nil) nil
                             ps-args)
                      (buffer-string))))
    (unless (string-match-p
             "^running,\\(?:.*,\\)?com\\.docker\\.compose\\.service=dev,"
             ps-output)
      (message "Starting the Freezeman dev container...")
      (let* ((buffer (get-buffer-create "*freezeman podman-compose up*"))
             ;; Without --no-recreate, up recreates the containers whose
             ;; configuration changed.
             (up-args (append compose-args
                              (list "up" "-d" "--no-recreate" "dev")))
             (status (with-current-buffer buffer
                       (erase-buffer)
                       (apply #'call-process "podman-compose" nil t nil
                              up-args))))
        (unless (eql status 0)
          (display-buffer buffer)
          (user-error "podman-compose up failed.  See the buffer %s"
                      (buffer-name buffer)))))))

(defun freezeman--dev-words (root &rest args)
  "Return the words of a command that runs ARGS in `dev' of ROOT."
  (let ((compose-args (freezeman--compose-args root)))
    (append (list "podman-compose") compose-args (list "exec" "dev") args)))

(defun freezeman--dev-shell-command (root &rest args)
  "Return a shell command that runs ARGS in the `dev' container of ROOT."
  (let* ((words (apply #'freezeman--dev-words root args))
         (quoted (mapcar #'shell-quote-argument words)))
    (string-join quoted " ")))

(defun freezeman--kill-buffer (name)
  "Kill the buffer NAME if it exists, with no question."
  (let ((buffer (get-buffer name)))
    (when buffer
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

;; lisp/freezeman/freezeman-tests.el tests these commands with stubs.
;; lisp/freezeman/freezeman-live-tests.el tests them, and the Eglot
;; functions below, in a real `dev' container.
;;
;; The commands quote each word with `shell-quote-argument', because
;; `async-shell-command' uses cmd.exe on native Windows.  The servers
;; listen on 0.0.0.0, because the published ports connect to the
;; container IP.  The working directory in `dev' is the root of the
;; checkout.

;;;###autoload
(defun freezeman-backend ()
  "Run the Django development server of the Freezeman backend.
Kill the buffer of an earlier server first."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (command (freezeman--dev-shell-command
                   root "python" "backend/manage.py" "runserver" "0.0.0.0:8000")))
    (freezeman--ensure-dev root)
    (freezeman--kill-buffer "python manage.py runserver")
    (async-shell-command command "python manage.py runserver")))

;;;###autoload
(defun freezeman-frontend ()
  "Run \"npm start\" in the Freezeman frontend.
Kill the buffer of an earlier run first."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         (command (freezeman--dev-shell-command
                   root "npm" "--prefix" "frontend" "start" "--" "--host" "0.0.0.0")))
    (freezeman--ensure-dev root)
    (freezeman--kill-buffer "npm start")
    (async-shell-command command "npm start")))

;;;###autoload
(defun freezeman-shell ()
  "Run the Django shell of the Freezeman backend in an inferior Python.
To restart the shell, kill its buffer and run this command again.
`python-shell-restart' loses the container settings."
  (interactive)
  (let* ((root (freezeman--root))
         (default-directory root)
         ;; exec gives the container a TTY with echo on, so python.el
         ;; would read its own input back as output.
         (words (freezeman--dev-words
                 root "sh" "-c"
                 "stty -echo && exec python backend/manage.py shell"))
         ;; run-python splits its command with `split-string-and-unquote',
         ;; not with a shell, so quote with its inverse.
         (command (combine-and-quote-strings words))
         (temp-directory (expand-file-name freezeman-shell-temp-directory
                                           root)))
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
         (compose-args (freezeman--compose-args root))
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
         (command (append (list "podman-compose") compose-args
                          (list "exec" "-T" "dev" "sh" "-c" script)))
         (buffer (get-buffer-create "*freezeman install tools*")))
    (freezeman--ensure-dev root)
    (with-current-buffer buffer
      (erase-buffer))
    (display-buffer buffer)
    (message "Installing the Freezeman language servers in dev...")
    (make-process :name "freezeman-install-tools"
                  :buffer buffer
                  :command command
                  :connection-type 'pipe
                  :sentinel #'freezeman--install-tools-sentinel)))

(defun freezeman--install-tools-sentinel (process _event)
  "Report the end of the npm PROCESS of `freezeman-install-tools'."
  (let ((state (process-status process)))
    (when (memq state '(exit signal))
      (let* ((status (process-exit-status process))
             (buffer (process-buffer process))
             (name (buffer-name buffer)))
        (if (and (eq state 'exit) (eql status 0))
            (message "Freezeman language servers installed.  Start Eglot again")
          (message "Installing the Freezeman language servers failed.  See the buffer %s"
                   name))))))

(defun freezeman--check-tools (root)
  "Signal a `user-error' if a tool is missing in `dev' of ROOT.
The tools are the language servers and eslint_d."
  (let* ((compose-args (freezeman--compose-args root))
         (script (concat "command -v basedpyright-langserver"
                         " && command -v typescript-language-server"
                         " && command -v eslint_d"))
         (check-args (append compose-args
                             (list "exec" "-T" "dev" "sh" "-c" script)))
         (status (apply #'call-process "podman-compose" nil nil nil
                        check-args)))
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
         (compose-args (freezeman--compose-args root))
         ;; -T: no pseudo-TTY.  A TTY would change the bytes of the LSP
         ;; stream.
         (command (append (list "podman-compose") compose-args
                          (list "exec" "-T" "dev" server "--stdio"))))
    (freezeman--ensure-dev root)
    (freezeman--check-tools root)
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
         (compose-args (freezeman--compose-args root))
         ;; -T: no pseudo-TTY.  A TTY would change the bytes of the JSON
         ;; output.
         (command (append (list "podman-compose") compose-args
                          (list "exec" "-T" "--workdir" workdir "dev"
                                "eslint_d" "--stdin" "--stdin-filename" file
                                "--format" "json")))
         (output (generate-new-buffer " *freezeman-eslint*"))
         (stderr (generate-new-buffer " *freezeman-eslint stderr*"))
         (process (make-process :name "freezeman-eslint"
                                :buffer output
                                :stderr stderr
                                :command command
                                :connection-type 'pipe
                                :noquery t
                                :sentinel #'freezeman--flymake-eslint-sentinel)))
    (process-put process 'freezeman-source (current-buffer))
    (process-put process 'freezeman-report-fn report-fn)
    (process-put process 'freezeman-stderr stderr)
    (setq freezeman--eslint-process process)
    (save-restriction
      (widen)
      (process-send-region process (point-min) (point-max)))
    (process-send-eof process)))

(defun freezeman--flymake-eslint-sentinel (process _event)
  "Report the result of the ESLint PROCESS to Flymake when it ends.
Ignore the result if the buffer started a newer process."
  (let ((state (process-status process)))
    (when (memq state '(exit signal))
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

(provide 'freezeman)

;;; freezeman.el ends here
