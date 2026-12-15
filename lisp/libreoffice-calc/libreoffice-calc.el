;;; libreoffice-calc.el --- Open Excel workbooks in LibreOffice Calc -*- lexical-binding: t -*-

;; Copyright (C) 2026 Nafiz Islam

;; Author: Nafiz Islam
;;         Claude Opus 5.5 <noreply@anthropic.com>
;; Maintainer: Nafiz Islam
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: files, data

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Open Excel workbooks in LibreOffice Calc, not as a zip listing.
;;
;; Usage:
;;
;;   M-x libreoffice-calc-excel-mode    Toggle the feature.
;;
;; The mode covers `find-file' and Magit blob buffers (a file at a
;; revision or in the index), because both choose the mode from
;; `auto-mode-alist'.  A blob opens as a read-only copy.  The copies
;; are in one temporary directory, which is deleted when Emacs exits.
;;
;; To see the zip listing, use M-x find-file-literally, then
;; M-x archive-mode.

;;; Code:

(require 'subr-x)

;;;; Model

(defconst libreoffice-calc-excel-file-regexp
  "\\.\\(?:xlsx\\|xlsm\\|xls\\)\\'"
  "Regexp for the file names of Excel workbooks.")

;; Host function: Emacs-only.
(defun libreoffice-calc--base-name (buffer-name)
  "Return BUFFER-NAME without leading spaces and directory."
  (let ((visible-name (string-trim-left buffer-name " ")))
    (file-name-nondirectory visible-name)))

;; Host function: Emacs-only.
(defun libreoffice-calc--replace-unsafe-characters (name)
  "Return NAME with each character that Windows rejects replaced by `_'."
  (replace-regexp-in-string "[:*?\"<>|\\]" "_" name))

(defun libreoffice-calc-blob-file-name (buffer-name)
  "Return the file name for a copy of the Magit blob buffer BUFFER-NAME.
Magit names a blob buffer \"dir/book.xlsx.~REV~\".  The result is
\"book~REV.xlsx\": Calc detects the format from the last extension."
  (let* ((base (libreoffice-calc--base-name buffer-name))
         (safe-base (libreoffice-calc--replace-unsafe-characters base)))
    (if (string-match "\\`\\(.*\\)\\(\\.[^.]+\\)\\.~\\(.*\\)~\\'" safe-base)
        (let ((stem (match-string 1 safe-base))
              (extension (match-string 2 safe-base))
              (rev (match-string 3 safe-base)))
          (concat stem "~" rev extension))
      safe-base)))

(defun libreoffice-calc-arguments (file read-only)
  "Return the LibreOffice arguments that open FILE in Calc.
If READ-ONLY is non-nil, Calc opens FILE read-only."
  (let ((view-arguments (and read-only (list "--view"))))
    (append (list "--calc") view-arguments (list file))))

;;;; View

(defun libreoffice-calc--report-opened (file)
  "Tell the user that Calc opened FILE."
  (message "Opened %s in LibreOffice Calc" file))

;;;; Controller

(defvar libreoffice-calc--blob-directory nil
  "Directory of the copies of Magit blob workbooks, or nil.
One directory for each Emacs session.  `kill-emacs-hook' deletes it.")

(defun libreoffice-calc-program ()
  "Return the LibreOffice program, or nil if there is none."
  (let ((mac-app "/Applications/LibreOffice.app/Contents/MacOS/soffice"))
    (or (executable-find "soffice")
        (executable-find "libreoffice")
        ;; The macOS app does not put soffice on PATH.
        (and (eq system-type 'darwin)
             (file-executable-p mac-app)
             mac-app))))

(defun libreoffice-calc--blob-file (buffer)
  "Write the bytes of the Magit blob BUFFER to a file and return its name."
  (unless (and libreoffice-calc--blob-directory
               (file-directory-p libreoffice-calc--blob-directory))
    (setq libreoffice-calc--blob-directory (make-temp-file "emacs-excel" t)))
  (let* ((name (buffer-name buffer))
         (base (libreoffice-calc-blob-file-name name))
         (file (expand-file-name base libreoffice-calc--blob-directory))
         (coding-system-for-write 'binary))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (write-region nil nil file nil 'silent)))
    file))

(defun libreoffice-calc--delete-blob-directory ()
  "Delete the directory of the copies of Magit blob workbooks."
  (when (and libreoffice-calc--blob-directory
             (file-directory-p libreoffice-calc--blob-directory))
    (delete-directory libreoffice-calc--blob-directory t)))

(defun libreoffice-calc--kill-buffer-if-live (buffer)
  "Kill BUFFER if it is live."
  (when (buffer-live-p buffer)
    (kill-buffer buffer)))

(defun libreoffice-calc-open-excel ()
  "Open the workbook of the current buffer in LibreOffice Calc.
Then kill the buffer.  A Magit blob opens as a read-only copy.
`libreoffice-calc-excel-mode' puts this function in `auto-mode-alist'."
  (let* ((blob (bound-and-true-p magit-buffer-file-name))
         (buffer (current-buffer))
         (file (if blob
                   (libreoffice-calc--blob-file buffer)
                 (expand-file-name buffer-file-name)))
         (arguments (libreoffice-calc-arguments file blob))
         (program (libreoffice-calc-program)))
    ;; Destination 0: Emacs does not wait, and Calc stays open after
    ;; Emacs exits.
    (apply #'call-process program nil 0 nil arguments)
    ;; `find-file' and Magit still use the buffer after the mode
    ;; function returns, so kill it later.
    (run-at-time 0 nil #'libreoffice-calc--kill-buffer-if-live buffer)
    (libreoffice-calc--report-opened file)))

(defconst libreoffice-calc--auto-mode-entry
  (cons libreoffice-calc-excel-file-regexp #'libreoffice-calc-open-excel)
  "The `auto-mode-alist' entry of `libreoffice-calc-excel-mode'.")

;;;###autoload
(define-minor-mode libreoffice-calc-excel-mode
  "Open Excel workbooks in LibreOffice Calc, not as a zip listing."
  :global t
  :group 'files
  (cond
   ((not libreoffice-calc-excel-mode)
    (setq auto-mode-alist
          (delete libreoffice-calc--auto-mode-entry auto-mode-alist))
    (remove-hook 'kill-emacs-hook #'libreoffice-calc--delete-blob-directory))
   ((libreoffice-calc-program)
    (add-to-list 'auto-mode-alist libreoffice-calc--auto-mode-entry)
    (add-hook 'kill-emacs-hook #'libreoffice-calc--delete-blob-directory))
   (t
    (setq libreoffice-calc-excel-mode nil)
    (user-error "Cannot find LibreOffice (soffice or libreoffice)"))))

(provide 'libreoffice-calc)

;;; libreoffice-calc.el ends here
