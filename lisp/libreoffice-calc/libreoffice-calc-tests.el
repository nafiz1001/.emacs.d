;;; libreoffice-calc-tests.el --- Tests for libreoffice-calc -*- lexical-binding: t -*-

;;; Commentary:

;; Run with:
;;   emacs -Q --batch -L lisp/libreoffice-calc \
;;         -l lisp/libreoffice-calc/libreoffice-calc-tests.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; The tests stub `executable-find' and start no LibreOffice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'libreoffice-calc)

;;;; Model

(ert-deftest libreoffice-calc-test-blob-file-name-moves-revision ()
  (should (equal "book~main.xlsx"
                 (libreoffice-calc-blob-file-name "dir/book.xlsx.~main~"))))

(ert-deftest libreoffice-calc-test-blob-file-name-leading-space ()
  (should (equal "book~main.xlsx"
                 (libreoffice-calc-blob-file-name " dir/book.xlsx.~main~"))))

(ert-deftest libreoffice-calc-test-blob-file-name-windows-characters ()
  (should (equal "book~HEAD_1.xlsx"
                 (libreoffice-calc-blob-file-name "book.xlsx.~HEAD:1~"))))

(ert-deftest libreoffice-calc-test-blob-file-name-without-revision ()
  (should (equal "book.xlsx"
                 (libreoffice-calc-blob-file-name "dir/book.xlsx"))))

(ert-deftest libreoffice-calc-test-arguments ()
  (should (equal '("--calc" "/w/book.xlsx")
                 (libreoffice-calc-arguments "/w/book.xlsx" nil)))
  (should (equal '("--calc" "--view" "/w/book.xlsx")
                 (libreoffice-calc-arguments "/w/book.xlsx" t))))

(ert-deftest libreoffice-calc-test-excel-file-regexp ()
  (should (string-match-p libreoffice-calc-excel-file-regexp "a.xlsx"))
  (should (string-match-p libreoffice-calc-excel-file-regexp "a.xlsm"))
  (should (string-match-p libreoffice-calc-excel-file-regexp "a.xls"))
  (should-not (string-match-p libreoffice-calc-excel-file-regexp "a.xlsx.bak")))

;;;; Controller

(defun libreoffice-calc-tests--executable-find-only (name)
  "Return a stub of `executable-find' that finds only NAME, in /bin."
  (lambda (program &optional _remote)
    (and (equal program name)
         (concat "/bin/" name))))

(ert-deftest libreoffice-calc-test-program-prefers-soffice ()
  (cl-letf (((symbol-function 'executable-find)
             (lambda (program &optional _remote) (concat "/bin/" program))))
    (should (equal "/bin/soffice" (libreoffice-calc-program)))))

(ert-deftest libreoffice-calc-test-program-libreoffice ()
  (let ((stub (libreoffice-calc-tests--executable-find-only "libreoffice")))
    (cl-letf (((symbol-function 'executable-find) stub))
      (should (equal "/bin/libreoffice" (libreoffice-calc-program))))))

(ert-deftest libreoffice-calc-test-program-mac-app ()
  (let ((system-type 'darwin))
    (cl-letf (((symbol-function 'executable-find) #'ignore)
              ((symbol-function 'file-executable-p) (lambda (_file) t)))
      (should (equal "/Applications/LibreOffice.app/Contents/MacOS/soffice"
                     (libreoffice-calc-program))))))

(ert-deftest libreoffice-calc-test-program-mac-app-only-on-darwin ()
  (let ((system-type 'gnu/linux))
    (cl-letf (((symbol-function 'executable-find) #'ignore)
              ((symbol-function 'file-executable-p) (lambda (_file) t)))
      (should-not (libreoffice-calc-program)))))

(ert-deftest libreoffice-calc-test-mode-toggles-entry-and-hook ()
  (let ((auto-mode-alist nil)
        (kill-emacs-hook nil)
        (libreoffice-calc-excel-mode nil)
        (stub (libreoffice-calc-tests--executable-find-only "soffice")))
    (cl-letf (((symbol-function 'executable-find) stub))
      (libreoffice-calc-excel-mode 1)
      (should (member libreoffice-calc--auto-mode-entry auto-mode-alist))
      (should (memq #'libreoffice-calc--delete-blob-directory kill-emacs-hook))
      (libreoffice-calc-excel-mode -1)
      (should-not (member libreoffice-calc--auto-mode-entry auto-mode-alist))
      (should-not (memq #'libreoffice-calc--delete-blob-directory
                        kill-emacs-hook)))))

(ert-deftest libreoffice-calc-test-mode-without-program ()
  (let ((auto-mode-alist nil)
        (kill-emacs-hook nil)
        (libreoffice-calc-excel-mode nil)
        (system-type 'gnu/linux))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should-error (libreoffice-calc-excel-mode 1) :type 'user-error)
      (should-not libreoffice-calc-excel-mode)
      (should-not auto-mode-alist)
      (should-not kill-emacs-hook))))

(ert-deftest libreoffice-calc-test-blob-file-writes-bytes ()
  (let ((libreoffice-calc--blob-directory nil)
        (buffer (generate-new-buffer "dir/book.xlsx.~main~")))
    (unwind-protect
        (let* ((bytes (unibyte-string 80 75 3 4 0 255))
               (file (progn
                       (with-current-buffer buffer
                         (set-buffer-multibyte nil)
                         (insert bytes))
                       (libreoffice-calc--blob-file buffer)))
               (base (file-name-nondirectory file)))
          (should (equal "book~main.xlsx" base))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (should (equal bytes (buffer-string)))))
      (kill-buffer buffer)
      (libreoffice-calc--delete-blob-directory))))

;;; libreoffice-calc-tests.el ends here
