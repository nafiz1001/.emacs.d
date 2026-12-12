;;; freezeman-live-tests.el --- Live tests of freezeman.el with podman -*- lexical-binding: t -*-

;;; Commentary:

;; These tests run the real commands in the `dev' container of a
;; Freezeman checkout.  They need podman-compose, the checkout in
;; FREEZEMAN_ROOT, CONTAINER_FMS_ROOT in oci/.env set to that path, and
;; the language servers and debugpy of compose.emacs.yaml (next to
;; freezeman.el, M-x freezeman-install-tools).  The dape tests need the
;; package dape: `package-activate-all' loads it from the elpa directory
;; of this configuration.  They start runserver on 127.0.0.1:8001 in
;; `dev', and write files in logs/emacs-tmp/ of the checkout.  Run from
;; the root of the Emacs configuration, outside any sandbox:
;;
;;   FREEZEMAN_ROOT=/path/to/freezeman emacs -Q --batch --eval '(package-activate-all)' -L lisp/podman-runner -L lisp/freezeman -l lisp/freezeman/freezeman-live-tests.el -f ert-run-tests-batch-and-exit
;;
;; To run only the dape tests, replace "-f ert-run-tests-batch-and-exit"
;; with "--eval '(ert-run-tests-batch-and-exit \"dape\")'".

;;; Code:

(require 'ert)
(require 'freezeman)
(require 'python)
(require 'eglot)
(require 'dape nil t)

(defvar freezeman-live-tests--root (getenv "FREEZEMAN_ROOT")
  "Root of the Freezeman checkout under test.")

(defun freezeman-live-tests--dape-ready-p ()
  "Return non-nil if the dape tests can run."
  (and freezeman-live-tests--root
       (executable-find "podman-compose")
       (featurep 'dape)))

(defun freezeman-live-tests--wait-for (buffer regexp seconds)
  "Wait up to SECONDS for REGEXP in BUFFER.  Return non-nil if found."
  (with-timeout (seconds nil)
    (let ((found nil))
      (while (not found)
        (accept-process-output nil 0.5)
        (setq found (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (re-search-forward regexp nil t)))))
      found)))

(defun freezeman-live-tests--kill (buffer)
  "Kill BUFFER and its process with no question."
  (let ((kill-buffer-query-functions nil))
    (kill-buffer buffer)))

(ert-deftest freezeman-live-tests-manage-runserver-restart ()
  "runserver starts, and starts again after its buffer is killed.
The second start fails with \"port is already in use\" if killing
the buffer leaves runserver alive in the container."
  (skip-unless (and freezeman-live-tests--root
                    (executable-find "podman-compose")))
  (let ((freezeman-project-root freezeman-live-tests--root)
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (dotimes (_ 2)
      (freezeman-manage-runserver)
      (let ((buffer (get-buffer "python manage.py runserver")))
        (should (freezeman-live-tests--wait-for
                 buffer "Starting development server\\|port is already in use"
                 120))
        (should-not (with-current-buffer buffer
                      (string-match-p "port is already in use"
                                      (buffer-string))))
        (freezeman-live-tests--kill buffer)
        ;; Let the container process see the hangup.
        (sleep-for 3)))))

(ert-deftest freezeman-live-tests-manage-shell ()
  "The Django shell runs single-line and multi-line code.
python.el sends multi-line code through a temporary file."
  (skip-unless (and freezeman-live-tests--root
                    (executable-find "podman-compose")))
  (let ((freezeman-project-root freezeman-live-tests--root)
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (freezeman-manage-shell)
    (let* ((process (python-shell-get-process-or-error))
           (buffer (process-buffer process)))
      (unwind-protect
          (progn
            (should (freezeman-live-tests--wait-for buffer "^>>> " 120))
            (should (equal (python-shell-send-string-no-output
                            "print(1 + 1)" process)
                           "2"))
            (should (equal (python-shell-send-string-no-output
                            "a = 40\nb = 2\nprint(a + b)" process)
                           "42"))
            ;; The setup code at the first prompt goes through a
            ;; temporary file, which the container must see.
            (should-not (with-current-buffer buffer
                          (string-match-p "No such file\\|Traceback"
                                          (buffer-string))))
            ;; No warning from prompt detection.
            (should-not (get-buffer "*Warnings*")))
        (freezeman-live-tests--kill buffer)))))

(ert-deftest freezeman-live-tests-manage-shell-eval ()
  "Expressions and model queries run in a Django shell that the
command starts."
  (skip-unless (and freezeman-live-tests--root
                    (executable-find "podman-compose")))
  (let ((freezeman-project-root freezeman-live-tests--root)
        (freezeman--manage-shell-process nil)
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (unwind-protect
        (progn
          (should (equal (freezeman-manage-shell-eval "1 + 1" t) 2))
          (should (equal (freezeman-manage-shell-eval "1 + 1") "2"))
          (should (equal (freezeman-manage-shell-eval
                          "{'a': None, 'b': False}" t)
                         '((a . :null) (b . :false))))
          (should (integerp (freezeman-manage-shell-eval
                             "Sample.objects.count()" t)))
          (let ((rows (freezeman-manage-shell-eval
                       "list(Sample.objects.annotate(n=Count('id')).values('id', 'n')[:2])"
                       t)))
            (dolist (row rows)
              (should (integerp (alist-get 'id row)))
              (should (eql (alist-get 'n row) 1))))
          (let ((rows (freezeman-manage-shell-eval
                       "Sample.objects.annotate(x=Subquery(Sample.objects.filter(pk=OuterRef('pk')).values('name')[:1]))[:2]"
                       t)))
            (dolist (row rows)
              (should (equal (alist-get 'x row) (alist-get 'name row)))))
          (let ((err (should-error (freezeman-manage-shell-eval "1/0")
                                   :type 'freezeman-manage-shell-eval-error)))
            (should (string-match-p "ZeroDivisionError" (cadr err)))))
      (when freezeman--manage-shell-process
        (freezeman-live-tests--kill
         (process-buffer freezeman--manage-shell-process))))))

(defun freezeman-live-tests--eglot (file mode)
  "Open FILE of the checkout in MODE, start Eglot, return the server."
  (let* ((path (expand-file-name file freezeman-live-tests--root))
         (buffer (find-file-noselect path)))
    (with-current-buffer buffer
      (funcall mode)
      (freezeman-eglot-setup)
      (should (local-variable-p 'eglot-server-programs))
      (let ((eglot-sync-connect 60)
            (contact (eglot--guess-contact)))
        (apply #'eglot contact))
      (eglot-current-server))))

(ert-deftest freezeman-live-tests-eglot ()
  "basedpyright and typescript-language-server start in `dev'."
  (skip-unless (and freezeman-live-tests--root
                    (executable-find "podman-compose")))
  (let ((freezeman-project-root freezeman-live-tests--root))
    (dolist (case '(("backend/fms/settings.py" python-mode :hoverProvider)
                    ("frontend/webpack.config.js" js-mode :hoverProvider)))
      (let ((server (freezeman-live-tests--eglot (nth 0 case) (nth 1 case))))
        (unwind-protect
            (progn
              (should server)
              (should (process-live-p (jsonrpc--process server)))
              (with-current-buffer (car (eglot--managed-buffers server))
                (should (eglot-server-capable (nth 2 case)))))
          (when server
            (eglot-shutdown server)))))))

;;;; dape

;; The helpers read the internal state of dape (`dape--connections',
;; `dape--live-connection', `dape--current-stack-frame'), because dape
;; has no public function that returns the stopped frame.

(defun freezeman-live-tests--wait-until (predicate seconds)
  "Wait up to SECONDS until PREDICATE returns non-nil.  Return its value."
  (with-timeout (seconds nil)
    (let ((value (funcall predicate)))
      (while (not value)
        (accept-process-output nil 0.5)
        (setq value (funcall predicate)))
      value)))

(defun freezeman-live-tests--temp-file (name text)
  "Write TEXT to the file NAME in the temporary directory of the checkout.
The directory is in the checkout, so `dev' sees the file at the same
path.  Return the file name."
  (let* ((directory (expand-file-name freezeman-manage-shell-temp-directory
                                      freezeman-live-tests--root))
         (file (expand-file-name name directory)))
    (make-directory directory t)
    (with-temp-file file
      (insert text))
    file))

(defun freezeman-live-tests--add-breakpoint (file line)
  "Visit FILE and add a dape breakpoint at LINE.  Return the buffer."
  (let ((buffer (find-file-noselect file)))
    (with-current-buffer buffer
      (python-mode)
      (goto-char (point-min))
      (forward-line (1- line))
      (dape-breakpoint-toggle))
    buffer))

(defun freezeman-live-tests--stopped-frame ()
  "Return the top stack frame of the stopped dape session, or nil."
  (let ((connection (dape--live-connection 'stopped t)))
    (and connection
         (dape--current-stack-frame connection))))

(defun freezeman-live-tests--dape-quit ()
  "End the dape sessions, and wait until dape has no connection."
  (when dape--connections
    (dape-quit)
    (freezeman-live-tests--wait-until (lambda () (null dape--connections))
                                      30)))

(defun freezeman-live-tests--dape-cleanup (buffer file)
  "End dape, remove the breakpoints, kill BUFFER and delete FILE."
  (freezeman-live-tests--dape-quit)
  (dape-breakpoint-remove-all)
  (when (buffer-live-p buffer)
    (freezeman-live-tests--kill buffer))
  (when (file-exists-p file)
    (delete-file file)))

(defun freezeman-live-tests--should-stop-at (file line)
  "Check that dape stops at LINE of FILE in 120 seconds."
  (let* ((frame (freezeman-live-tests--wait-until
                 #'freezeman-live-tests--stopped-frame 120))
         (source (plist-get frame :source))
         (stopped-file (plist-get source :path))
         (stopped-line (plist-get frame :line)))
    (should frame)
    (should (equal stopped-file file))
    (should (eql stopped-line line))))

(defconst freezeman-live-tests--dape-script "\
value = 41
value += 1
print('freezeman dape live', value)
"
  "Python script with a breakpoint on line 2.")

(ert-deftest freezeman-live-tests-dape-breakpoint ()
  "debugpy runs in `dev', and dape stops at a breakpoint of a host file.
The file name is the same in `dev' and on the host."
  (skip-unless (freezeman-live-tests--dape-ready-p))
  (let* ((freezeman-project-root freezeman-live-tests--root)
         (display-buffer-alist '((".*" display-buffer-no-window)))
         (root (freezeman--root))
         (file (freezeman-live-tests--temp-file
                "freezeman_dape_live.py" freezeman-live-tests--dape-script))
         (buffer (freezeman-live-tests--add-breakpoint file 2))
         (launch (list :program file :cwd root)))
    (unwind-protect
        (progn
          (freezeman--start-dape root launch)
          (freezeman-live-tests--should-stop-at file 2))
      (freezeman-live-tests--dape-cleanup buffer file))))

(defconst freezeman-live-tests--probe-script "\
import urllib.error, urllib.request
try:
    urllib.request.urlopen('http://127.0.0.1:8001/', timeout=5)
except urllib.error.HTTPError:
    pass
"
  "Python script that exits with 0 if the server on port 8001 answers.
An HTTP error status is an answer too.")

(defun freezeman-live-tests--server-answers-p ()
  "Return non-nil if the Django server in `dev' answers on port 8001."
  (let* ((root (freezeman--root))
         (stack (freezeman--current-dev-stack root))
         (probe (freezeman--dev-exec-no-pty stack nil "python" "-c"
                                            freezeman-live-tests--probe-script))
         (result (podman-runner-run-sync probe)))
    (podman-runner-result-ok-p result)))

(defun freezeman-live-tests--server-silent-p ()
  "Return non-nil if no server in `dev' answers on port 8001."
  (not (freezeman-live-tests--server-answers-p)))

(ert-deftest freezeman-live-tests-dape-runserver ()
  "The server runs in dape on the address of uwsgi, and `dape-quit'
stops it in `dev'."
  (skip-unless (freezeman-live-tests--dape-ready-p))
  (let ((freezeman-project-root freezeman-live-tests--root)
        (display-buffer-alist '((".*" display-buffer-no-window))))
    (unwind-protect
        (progn
          (freezeman-manage-runserver t)
          (should (freezeman-live-tests--wait-until
                   #'freezeman-live-tests--server-answers-p 120))
          (freezeman-live-tests--dape-quit)
          (should (freezeman-live-tests--wait-until
                   #'freezeman-live-tests--server-silent-p 30)))
      (freezeman-live-tests--dape-quit))))

(defconst freezeman-live-tests--dape-pytest "\
def test_freezeman_dape_live():
    value = 41
    value += 1
    assert value == 42
"
  "pytest test with a breakpoint on line 3.")

(ert-deftest freezeman-live-tests-dape-pytest ()
  "With the switch -D, pytest runs in dape and stops at a breakpoint.
The test needs no database."
  (skip-unless (freezeman-live-tests--dape-ready-p))
  (let* ((freezeman-project-root freezeman-live-tests--root)
         (display-buffer-alist '((".*" display-buffer-no-window)))
         (root (freezeman--root))
         (file (freezeman-live-tests--temp-file
                "test_freezeman_dape_live.py" freezeman-live-tests--dape-pytest))
         (buffer (freezeman-live-tests--add-breakpoint file 3))
         (backend (expand-file-name "backend/" root))
         ;; pytest runs in backend/, and the file is outside it.
         (node-id (file-relative-name file backend))
         (flags (list freezeman--dape-flag)))
    (unwind-protect
        (progn
          (freezeman--pytest-run-node-id root node-id flags)
          (freezeman-live-tests--should-stop-at file 3))
      (freezeman-live-tests--dape-cleanup buffer file))))

;;; freezeman-live-tests.el ends here
