;; -*- lexical-binding: t -*-

;;; Bootstrap

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

(require 'package)
(setopt package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
			               ("nongnu" . "https://elpa.nongnu.org/nongnu/")
			               ("melpa" . "https://melpa.org/packages/")))

;; Must be set before use-package loads. Adds a "Packages" group to imenu.
(setopt use-package-enable-imenu-support t)

;; Keeps the files of packages in etc/ and var/.
(use-package no-littering
  :ensure t
  :config
  (no-littering-theme-backups))

;; Emacs.app started from the Dock, or a daemon started by launchd, does
;; not get the PATH of the login shell.  Then git, rg, direnv and LSP
;; servers are not found.  Emacs in a terminal inherits the PATH.
;; `when', not :if: use-package installs an :ensure package even if
;; :if is nil.
(when (and (eq system-type 'darwin)
           (or (memq window-system '(mac ns))
               (daemonp)))
  (use-package exec-path-from-shell
    :ensure t
    :config
    (exec-path-from-shell-initialize)))

;;; Core

;; Built-in Emacs settings: core behavior.
(use-package emacs
  :ensure nil
  :custom
  (mouse-wheel-progressive-speed nil)
  ;; Scroll just enough to keep point visible.
  (scroll-conservatively 101)
  (delete-by-moving-to-trash t)
  (visible-bell t)
  ;; After a kill or bury, do not show a buffer that another window
  ;; of the frame already shows.
  (switch-to-prev-buffer-skip 'this)
  :config
  ;; Enable without a confirmation prompt.
  (put 'upcase-region 'disabled nil)
  (put 'narrow-to-region 'disabled nil))

;; Saves minibuffer history between sessions.
(use-package savehist
  :ensure nil
  :custom
  (savehist-mode t))

;; List of recently opened files.
(use-package recentf
  :ensure nil
  :custom
  (recentf-mode t))

;; Reopens a file at the last point.
(use-package saveplace
  :ensure nil
  :custom
  (save-place-mode t))

;; Reloads buffers when their files change on disk.
(use-package autorevert
  :ensure nil
  :custom
  (auto-revert-verbose nil)
  ;; Also Dired and other non-file buffers.
  (global-auto-revert-non-file-buffers t)
  ;; Visit the target of a symlink.  Else a file under a symlinked
  ;; directory (~/.config/emacs links to this repo) never reverts:
  ;; file-notify watches the link itself (inotify `dont-follow'), so
  ;; changes in the target directory send no event.  With a watch,
  ;; auto-revert does not poll the buffer.
  ;; test/autorevert-tests.el tests this.
  (find-file-visit-truename t)
  (global-auto-revert-mode t))

;; Keeps Emacs fast in files with very long lines.
(use-package so-long
  :ensure nil
  :preface
  ;; `global-so-long-mode' checks a file only when it opens, so log
  ;; buffers turn this on from their own hooks. comint shows ANSI colors
  ;; with the `font-lock-face' property, which needs `font-lock-mode'.
  ;; Log buffers have no font-lock keywords, so font-lock costs little.
  ;; Test: test/so-long-tests.el
  (defun my/so-long-minor-mode-keep-colors ()
    "Turn on `so-long-minor-mode', but keep `font-lock-mode'."
    (let ((modes (remq 'font-lock-mode so-long-minor-modes)))
      (setq-local so-long-minor-modes modes))
    (so-long-minor-mode 1))
  :custom
  (global-so-long-mode t)
  ;; Above this line length, redisplay and font-lock look only at a
  ;; region around point. Unlike so-long, this also acts on lines that
  ;; grow after the buffer opens, as in logs. Default: 50000.
  (long-line-threshold 10000))

;; Repeats some commands with their last key, for example C-x o o.
(use-package repeat
  :ensure nil
  :custom
  (repeat-mode t))

;; Mouse support in terminal frames.
(use-package xt-mouse
  :ensure nil
  :custom
  (xterm-mouse-mode t))

;; System clipboard in terminal frames.
(use-package xclip
  :ensure t
  :config
  ;; xclip-mode signals an error if the clipboard program is missing,
  ;; for example on native Windows or on Linux without xclip.
  (when (executable-find xclip-program)
    (xclip-mode 1)))

;; Draws ASCII art with the mouse or keys.
(use-package artist
  :ensure nil
  :preface
  (defun my/artist-disable-tabs ()
    (setq indent-tabs-mode nil))
  :hook (artist-mode . my/artist-disable-tabs))

;;; UI

;; Built-in Emacs settings: UI.
(use-package emacs
  :ensure nil
  :custom
  (custom-enabled-themes '(modus-vivendi))
  (inhibit-startup-screen t))

;; Basic editing commands and mode line indicators.
(use-package simple
  :ensure nil
  :custom
  (column-number-mode t)
  (size-indication-mode t))

;; Line numbers in buffers.
(use-package display-line-numbers
  :ensure nil
  :custom
  (global-display-line-numbers-mode t))

;; Tool bar of graphical frames.
(use-package tool-bar
  :ensure nil
  :custom
  (tool-bar-mode nil))

;; Tab bar for window configurations.
(use-package tab-bar
  :ensure nil
  :custom
  (tab-bar-mode nil))

;; Shows the keys that can follow a prefix key.
(use-package which-key
  :ensure nil
  :custom
  (which-key-mode t))

;; Mouse commands, including the right-click context menu.
(use-package mouse
  :ensure nil
  :custom
  (context-menu-mode t))

;; Start buffer with recent files, projects and bookmarks.
(use-package dashboard
  :ensure t
  :preface
  (defun my/dashboard-initial-buffer ()
    (dashboard-open)
    (get-buffer dashboard-buffer-name))
  :custom
  (dashboard-startup-banner 'logo)
  (dashboard-projects-backend 'project-el)
  (dashboard-items '((recents   . 5)
                     (projects  . 10)
                     (bookmarks . 5)))
  ;; `dashboard-setup-startup-hook' skips `emacs --daemon', so client
  ;; frames need this to show the dashboard.
  (initial-buffer-choice #'my/dashboard-initial-buffer)
  :config
  (dashboard-setup-startup-hook))

;;; Completion

;; Minibuffer input and completion.
(use-package minibuffer
  :ensure nil
  :custom
  (enable-recursive-minibuffers t)
  (completion-styles '(basic partial-completion emacs22 substring flex))
  (completions-sort 'historical)
  (completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  (read-file-name-completion-ignore-case t)
  :config
  ;; SPC runs `minibuffer-complete-word', so a prompt such as
  ;; `project-find-file' cannot take the space between orderless terms.
  ;; Without the binding, SPC inserts a space.
  (keymap-unset minibuffer-local-completion-map "SPC" t))

;; Completion style that matches space-separated terms in any order.
(use-package orderless
  :ensure t)

;; Completion UI in the minibuffer (Fido).
(use-package icomplete
  :ensure nil
  :preface
  (defun my/fido-use-orderless ()
    "Use orderless, then flex, in a minibuffer that fido set up.
`icomplete--fido-mode-setup' sets `completion-styles' and
`completion-category-defaults' to flex in the minibuffer.  Category
defaults win over `completion-styles', so clear them too."
    (when (and fido-mode icomplete-mode)
      (setq-local completion-styles '(orderless flex)
                  completion-category-defaults nil)))
  :custom
  ;; icomplete with orderless matching, flex as fallback.
  (fido-mode t)
  :config
  ;; `icomplete-minibuffer-setup' runs this hook after
  ;; `icomplete--fido-mode-setup', so these values replace fido's flex.
  (add-hook 'icomplete-minibuffer-setup-hook #'my/fido-use-orderless))

;; Copy the candidates of a minibuffer prompt into a buffer that stays
;; after the prompt exits.
(use-package embark
  :ensure t
  :bind (:map minibuffer-local-map
         ("C-c C-c" . embark-collect)
         ("C-c C-e" . embark-export)))

;;; Files

;; File manager.
(use-package dired
  :ensure nil
  :preface
  (defun my/dired-copy-absolute-file-name ()
    (interactive)
    (dired-copy-filename-as-kill 0))
  :custom
  ;; Copy and rename target the other Dired window.
  (dired-dwim-target t)
  (dired-listing-switches "-alh --group-directories-first")
  ;; Keep one Dired buffer.
  (dired-kill-when-opening-new-dired-buffer t)
  :bind (:map dired-mode-map
              ;; Copy the absolute file name.
              ("W" . my/dired-copy-absolute-file-name))
  :config
  ;; Enable `a' without a prompt.
  (put 'dired-find-alternate-file 'disabled nil)
  ;; --group-directories-first needs GNU ls.  The BSD ls of macOS
  ;; signals an error on it.  On macOS, use GNU ls from coreutils (gls)
  ;; if it exists.  Else use ls-lisp, the Lisp emulation of ls.  Native
  ;; Windows has no ls and uses ls-lisp by default.
  (let ((gls (and (eq system-type 'darwin)
                  (executable-find "gls"))))
    (cond
     (gls
      (setopt insert-directory-program gls))
     ((memq system-type '(darwin windows-nt))
      (require 'ls-lisp)
      (setopt ls-lisp-use-insert-directory-program nil
              ls-lisp-dirs-first t
              dired-listing-switches "-alh")))))

;; Rename files and edit permissions as text in Dired.
(use-package wdired
  :ensure nil
  :custom
  (wdired-allow-to-change-permissions t))

;; Extra colors in Dired.
(use-package diredfl
  :ensure t
  :config
  (diredfl-global-mode))

;; Opens very large files in parts.
(use-package vlf
  :ensure t)

;;; Navigation

;; Selects a window by number.
(use-package ace-window
  :ensure t
  :bind ("C-x o" . ace-window))

;; Find definitions and references, and search files.
(use-package xref
  :ensure nil
  :custom-face
  (xref-file-header ((t (:weight bold :underline t))))
  :config
  ;; Without rg, keep the default grep.
  (when (executable-find "rg")
    (setopt xref-search-program 'ripgrep)))

;; Jumps to the source of functions and variables.
(use-package find-func
  :ensure nil
  :config
  ;; Packaged builds of Emacs (snap, Arch and others) often have no C
  ;; source.  This checkout of the installed version lets
  ;; find-function jump to C definitions.
  ;; find-function-C-source-directory is a defvar, not a defcustom.
  ;; :custom sets it before find-func loads, and the defvar then
  ;; replaces the value with nil.
  (let ((checkout "~/Projects/emacs/src"))
    ;; On a system without the checkout, keep the default.  Then
    ;; find-function asks for the directory and does not signal an
    ;; error.
    (when (file-directory-p checkout)
      (setq find-function-C-source-directory checkout))))

;;; VC and projects

;; Git interface.
(use-package magit
  :ensure t)

;; Opens file versions in an external diff tool such as difft or meld
;; (lisp/difftool).  Tests: lisp/difftool/difftool-tests.el.
(use-package difftool
  :ensure nil
  :load-path "lisp/difftool"
  :commands (difftool-compare difftool-magit-dwim)
  :init
  (with-eval-after-load 'magit-diff
    (transient-append-suffix 'magit-diff "t"
      '("x" "External tool" difftool-magit-dwim))))

;; Cell-level diff of two Excel workbooks.  Runs its Python tool in the
;; Nix devshell of this repo (flake.nix, through envrc), else with `uv'.
(use-package xlsx-diff
  :ensure nil
  :load-path "lisp/xlsx-diff"
  :commands (xlsx-diff-files xlsx-diff-file-revisions xlsx-diff-magit-dwim)
  :init
  (with-eval-after-load 'magit-diff
    (transient-append-suffix 'magit-diff "t"
      '("X" "Excel diff" xlsx-diff-magit-dwim))))

;; Open Excel workbooks in LibreOffice Calc, not as a zip listing.  This
;; covers `find-file' and Magit blob buffers (a file at a revision or in
;; the index), because both choose the mode from `auto-mode-alist'.  A
;; blob opens as a read-only copy.  To see the zip listing, use M-x
;; find-file-literally, then M-x archive-mode.
(use-package arc-mode
  :ensure nil
  :preface
  (defconst my/excel-file-regexp "\\.\\(?:xlsx\\|xlsm\\|xls\\)\\'"
    "Regexp for the file names of Excel workbooks.")

  (defvar my/excel-blob-directory nil
    "Directory of the copies of Magit blob workbooks, or nil.
One directory for each Emacs session.  `kill-emacs-hook' deletes it.")

  (defun my/libreoffice-program ()
    "Return the LibreOffice program, or nil if there is none."
    (let ((mac-app "/Applications/LibreOffice.app/Contents/MacOS/soffice"))
      (or (executable-find "soffice")
          (executable-find "libreoffice")
          ;; The macOS app does not put soffice on PATH.
          (and (eq system-type 'darwin)
               (file-executable-p mac-app)
               mac-app))))

  (defun my/excel-blob-file-name (buffer-name)
    "Return the file name for a copy of the Magit blob buffer BUFFER-NAME.
Magit names a blob buffer \"dir/book.xlsx.~REV~\".  The result is
\"book~REV.xlsx\": Calc detects the format from the last extension."
    (let* ((visible-name (string-trim-left buffer-name " "))
           (base (file-name-nondirectory visible-name))
           ;; Windows does not allow these characters in a file name.
           (safe-base (replace-regexp-in-string "[:*?\"<>|\\]" "_" base)))
      (if (string-match "\\`\\(.*\\)\\(\\.[^.]+\\)\\.~\\(.*\\)~\\'" safe-base)
          (let ((stem (match-string 1 safe-base))
                (extension (match-string 2 safe-base))
                (rev (match-string 3 safe-base)))
            (concat stem "~" rev extension))
        safe-base)))

  (defun my/excel-blob-file (buffer)
    "Write the bytes of the Magit blob BUFFER to a file and return its name."
    (unless (and my/excel-blob-directory
                 (file-directory-p my/excel-blob-directory))
      (setq my/excel-blob-directory (make-temp-file "emacs-excel" t)))
    (let* ((name (buffer-name buffer))
           (base (my/excel-blob-file-name name))
           (file (expand-file-name base my/excel-blob-directory))
           (coding-system-for-write 'binary))
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (write-region nil nil file nil 'silent)))
      file))

  (defun my/delete-excel-blob-directory ()
    "Delete the directory of the copies of Magit blob workbooks."
    (when (and my/excel-blob-directory
               (file-directory-p my/excel-blob-directory))
      (delete-directory my/excel-blob-directory t)))

  (defun my/kill-buffer-if-live (buffer)
    "Kill BUFFER if it is live."
    (when (buffer-live-p buffer)
      (kill-buffer buffer)))

  (defun my/open-in-libreoffice-calc ()
    "Open the workbook of the current buffer in LibreOffice Calc.
Then kill the buffer.  A Magit blob opens as a read-only copy."
    (let* ((blob (bound-and-true-p magit-buffer-file-name))
           (buffer (current-buffer))
           (file (if blob
                     (my/excel-blob-file buffer)
                   (expand-file-name buffer-file-name)))
           (view-arguments (and blob (list "--view")))
           (arguments (append (list "--calc") view-arguments (list file)))
           (program (my/libreoffice-program)))
      ;; Destination 0: Emacs does not wait, and Calc stays open after
      ;; Emacs exits.
      (apply #'call-process program nil 0 nil arguments)
      ;; `find-file' and Magit still use the buffer after the mode
      ;; function returns, so kill it later.
      (run-at-time 0 nil #'my/kill-buffer-if-live buffer)
      (message "Opened %s in LibreOffice Calc" file)))
  :init
  (when (my/libreoffice-program)
    (add-to-list 'auto-mode-alist
                 (cons my/excel-file-regexp #'my/open-in-libreoffice-calc))
    (add-hook 'kill-emacs-hook #'my/delete-excel-blob-directory)))

;; Project commands (C-x p).
;; magit-project-status is autoloaded, so this does not wait for Magit to load.
(use-package project
  :ensure nil
  :config
  (add-to-list 'project-switch-commands '(magit-project-status "Magit" ?m) t)
  (define-key project-prefix-map "m" #'magit-project-status)
  (add-to-list 'project-switch-commands '(project-shell "Shell" ?s) t)
  ;; project-buffers expands the default-directory of every buffer.  For
  ;; a stale TRAMP buffer, such as one for "/podman::", TRAMP opens a
  ;; new connection, which fails if the host does not exist.  With
  ;; non-essential, TRAMP uses only connections that are already open.
  (cl-defmethod project-buffers :around (_project)
    (let ((non-essential t))
      (cl-call-next-method))))

;; Marks changed lines in the fringe and in Dired.
(use-package diff-hl
  :ensure t
  :vc (diff-hl :url "https://github.com/dgutov/diff-hl"
               :rev "8dfb5c27ea43b8c7ac1c008bb97090ad4f059285")
  ;; :hook defers loading, but global-diff-hl-mode must start at init.
  :demand t
  :hook ((magit-post-refresh . diff-hl-magit-post-refresh)
         (dired-mode . diff-hl-dired-mode))
  :custom
  ;; Off in TRAMP buffers.
  (diff-hl-disable-on-remote t)
  :config
  (global-diff-hl-mode))

;;; Programming

;;;; Indentation

;; Built-in Emacs settings: indentation.
;; Precedence: .editorconfig and file variables, then tree-sitter
;; detection, then the default offset of the major mode.
(use-package emacs
  :ensure nil
  :custom
  (indent-tabs-mode nil)
  (tab-width 4))

;; Guesses the indent offset of a file from tree-sitter rules
;; (lisp/ts-indent-guess).
(use-package ts-indent-guess
  :ensure nil
  :load-path "lisp/ts-indent-guess"
  :config
  (ts-indent-guess-mode 1))

;; Tree-sitter mode for C.
;; Detection does not find the brace style. The default GNU style indents
;; a brace on its own line one extra level.
(use-package c-ts-mode
  :ensure nil
  :defer t
  :custom
  ;; In c-ts-mode, k&r and linux also indent a brace on its own line one
  ;; extra level. bsd does not, and it keeps K&R code unchanged.
  (c-ts-mode-indent-style 'bsd))

;; CC mode for C, C++, Java and AWK.
(use-package cc-mode
  :ensure nil
  :defer t
  :custom
  ;; In CC mode, "k&r" sets `c-basic-offset' to 5. "stroustrup" uses 4.
  (c-default-style '((java-mode . "java")
                     (awk-mode . "awk")
                     (other . "stroustrup"))))

;; Python modes.
(use-package python
  :ensure nil
  :preface
  ;; python-ts-mode enables node-based `sexp' navigation. Then
  ;; `backward-sexp' after a closing paren that ends a method moves to
  ;; the `def', not to the matching paren. Use list-based navigation,
  ;; which is the treesit default. The hook sets the same values as
  ;; `treesit-cycle-sexp-thing' gives in list mode. It does not call
  ;; that command, because the command toggles, so a later change of
  ;; the python-ts-mode default would flip the result.
  (defun my/python-ts-use-list-sexp ()
    (setq-local treesit-sexp-thing nil
                forward-sexp-function
                #'treesit-forward-sexp-list))
  :hook (python-ts-mode . my/python-ts-use-list-sexp))

;; Shell script modes.
;; Emacs has no .env mode. Dotenv syntax is a subset of shell.
;; The regexp does not match .envrc.
(use-package sh-script
  :ensure nil
  :mode ("\\.env\\(?:\\..*\\)?\\'" . bash-ts-mode))

;; Tree-sitter mode for Nix.
;; The package does not add itself to auto-mode-alist and gives no
;; grammar source. Eglot finds nil or nixd through the built-in nix-mode
;; entry, because nix-ts-mode declares nix-mode as an extra parent.
(use-package nix-ts-mode
  :ensure t
  :mode "\\.nix\\'"
  :preface
  ;; nix-ts-mode calls only `treesit-ready-p', which does not offer to
  ;; install a missing grammar. Built-in ts modes call
  ;; `treesit-ensure-installed', which obeys `treesit-auto-install-grammar'.
  (defun my/nix-ts-mode-ensure-grammar (&rest _)
    (treesit-ensure-installed 'nix))
  :config
  (add-to-list 'treesit-language-source-alist
               '(nix "https://github.com/nix-community/tree-sitter-nix"))
  (advice-add 'nix-ts-mode :before #'my/nix-ts-mode-ensure-grammar))

;;;; Other

;; Tree-sitter parsing for major modes.
(use-package treesit
  :ensure nil
  :custom
  ;; Use tree-sitter modes for all languages.
  (treesit-enabled-modes t)
  (treesit-auto-install-grammar 'ask))

;; LSP client.
(use-package eglot
  :ensure nil
  :after (treesit)
  ;; Inlay hints are overlay strings. If a hint wraps at the window edge,
  ;; scrolling gets blocked. The display engine handles wrapped overlay
  ;; strings badly, see:
  ;; https://debbugs.gnu.org/20847
  ;; https://debbugs.gnu.org/25246
  ;; https://debbugs.gnu.org/67470
  ;; Canary test: test/eglot-tests.el
  :hook (eglot-managed-mode . visual-line-mode)
  :config
  ;; :custom-face only sets the defface spec, and the modus theme spec wins over it.
  (custom-set-faces
   '(eglot-highlight-symbol-face ((t (:inherit bold :underline t)))))
  ;; Eglot's imenu index drops the position of a symbol that has
  ;; children, so imenu cannot jump to a class or function signature.
  ;; The tree-sitter index keeps it. Cost: imenu loses LSP-only
  ;; symbols, such as local variables, and symbol kinds from the server.
  ;; In modes without tree-sitter, imenu uses the major mode's own index.
  ;; Canary test: test/eglot-tests.el
  (add-to-list 'eglot-stay-out-of 'imenu)
  ;; Emacs 31 Flymake runs a backend only in `trusted-content' files.
  ;; Eglot starts the server without that check, and this backend only
  ;; reports the diagnostics that the server sent.
  (put 'eglot-flymake-backend 'flymake-always-safe t)
  ;; Servers in containers (Freezeman `dev') do not see the Emacs PID.
  ;; vscode-languageserver checks the PID every 3 s and exits if it is
  ;; missing. A global value, because `eglot-reconnect' runs outside the
  ;; file buffer. Servers still exit when their stdin closes.
  (setq eglot-withhold-process-id t))

;; ESLint diagnostics beside the Eglot diagnostics, as a second Flymake
;; backend. Eglot gives a buffer only one language server. ESLint only
;; reports: no --fix, so it does not change unrelated code.
(use-package flymake-eslint
  :ensure t
  :preface
  ;; Eglot sets the Flymake backends of the buffer before it runs
  ;; `eglot-managed-mode-hook', so the ESLint backend stays.
  ;; Test: test/flymake-eslint-tests.el
  (defun my/flymake-eslint-setup ()
    (when (and (eglot-managed-p)
               (derived-mode-p 'js-base-mode 'typescript-ts-base-mode)
               ;; Freezeman runs ESLint in its dev container.
               (not (freezeman-flymake-eslint-setup)))
      ;; eslint_d keeps ESLint loaded, so a check takes no Node start-up.
      (let ((program (cond ((executable-find "eslint_d") "eslint_d")
                           ((executable-find "eslint") "eslint"))))
        (when program
          (setq-local flymake-eslint-executable-name program)
          (setq-local flymake-eslint-prefer-json-diagnostics t)
          (flymake-eslint-enable)))))
  :hook (eglot-managed-mode . my/flymake-eslint-setup))

;; DAP client in the style of Eglot. The key prefix is C-x C-a, as in gud.
(use-package dape
  :ensure t
  :custom
  ;; Source on the left and info buffers on the right, as in `gdb-many-windows'.
  (dape-buffer-window-arrangement 'gud)
  :config
  ;; Toggle breakpoints with a mouse click in the left fringe or margin.
  (dape-breakpoint-global-mode 1))

;; Applies .editorconfig settings.
(use-package editorconfig
  :ensure nil
  :config
  ;; The default maps json-ts-mode to js-indent-level, which it ignores.
  ;; Canary test: test/editorconfig-tests.el
  (add-to-list 'editorconfig-indentation-alist
               '(json-ts-mode json-ts-indent-offset))
  (editorconfig-mode 1))

;; Formats buffers on save with external formatters.
(use-package apheleia
  :ensure t
  :preface
  ;; .env files use bash-ts-mode for highlighting only. shfmt can
  ;; change unquoted values, for example a&b to a & b.
  (defun my/apheleia-inhibit-env-file ()
    (and buffer-file-name
         (string-match-p "\\.env\\(?:\\..*\\)?\\'"
                         buffer-file-name)))
  :config
  (add-hook 'apheleia-inhibit-functions #'my/apheleia-inhibit-env-file)
  (apheleia-global-mode))

;; Ctags completion and jump to definition.
(use-package citre
  :ensure t
  :config
  (require 'citre-config))

;; Highlights TODO, FIXME and similar keywords.
(use-package hl-todo
  :ensure t
  :hook (prog-mode))

;; Inserts closing brackets and quotes.
(use-package elec-pair
  :ensure nil
  :custom
  (electric-pair-mode t))

;; Markdown modes.
;; Eglot renders LSP documentation with gfm-view-mode from markdown-mode.
;; Without it, Eglot shows raw markdown in text-mode.
(use-package markdown-mode
  :ensure t
  :preface
  ;; Bug in markdown-mode: if the source buffer of a live preview dies
  ;; first, the preview keeps a pointer to the dead buffer.  The kill
  ;; hook of the preview then calls with-current-buffer on it, which
  ;; signals "Selecting deleted buffer".  An error in kill-buffer-hook
  ;; aborts kill-buffer, so the preview (an eww buffer) cannot be
  ;; killed.  Clear the dead pointer first.
  ;; Canary test: test/markdown-mode-tests.el
  (defun my/markdown-live-preview-clear-dead-source ()
    (unless (buffer-live-p markdown-live-preview-source-buffer)
      (setq markdown-live-preview-source-buffer nil)))
  :config
  (advice-add 'markdown-live-preview-remove-on-kill :before
              #'my/markdown-live-preview-clear-dead-source))

;; Tree-sitter mode for Markdown.
;; markdown-ts-mode does not add itself to auto-mode-alist.
;; This block comes after markdown-mode, so its .md entry wins.
(use-package markdown-ts-mode
  :ensure nil
  ;; Canary test: test/markdown-ts-mode-tests.el
  :mode "\\.md\\'"
  :preface
  ;; Line numbers make each redisplay in this mode allocate about 40%
  ;; more. A read-only view does not need them.
  ;; Possible Emacs bug (31.1): line numbers cost much more here than
  ;; in text-mode. Most allocation is in C (redisplay_internal and
  ;; line-move-visual), not in Lisp. A guess: something in
  ;; markdown-ts-mode makes each line move redisplay the whole window,
  ;; so Emacs builds every line number again. If a later Emacs fixes
  ;; this, remove the hook. Candidate for M-x report-emacs-bug.
  (defun my/markdown-ts-view-hide-line-numbers ()
    (display-line-numbers-mode -1))
  ;; Emacs bug (31.1): a link button gives a relative URL to find-file
  ;; unchanged.  "file.md#frag" opens a new empty buffer
  ;; "file.md#frag", and "my%20file.md" opens "my%20file.md".  Split
  ;; off the fragment, decode the file part, open the file, then jump
  ;; to the heading of the fragment.  The fragment stays encoded: the
  ;; heading slugs of markdown-ts-mode use the same form.
  ;; If a later Emacs fixes this, remove the advice.
  ;; Tests and canary test: test/markdown-ts-link-tests.el
  (defun my/markdown-ts-follow-file-link (button)
    (let* ((url (button-get button 'my/markdown-ts-url))
           (hash (string-search "#" url))
           (encoded-file (substring url 0 hash))
           ;; url-unhex-string returns raw bytes.  Decode them as
           ;; UTF-8, or a non-ASCII character becomes several chars.
           (file-bytes (url-unhex-string encoded-file))
           (file (decode-coding-string file-bytes 'utf-8))
           (fragment (and hash
                          (let ((fragment-start (1+ hash)))
                            (substring url fragment-start)))))
      (find-file file)
      (when (and fragment
                 (not (string-empty-p fragment))
                 (derived-mode-p 'markdown-ts-mode))
        (markdown-ts--follow-fragment fragment))))
  (defun my/markdown-ts-fix-file-link (beg end url)
    (let ((case-fold-search nil))
      (unless (or (string-prefix-p "#" url)
                  (string-match-p "\\`[a-z]+:" url))
        (add-text-properties
         beg end
         `(action my/markdown-ts-follow-file-link
                  my/markdown-ts-url ,url)))))
  :hook (markdown-ts-view-mode . my/markdown-ts-view-hide-line-numbers)
  :config
  (advice-add 'markdown-ts--make-link-button :after
              #'my/markdown-ts-fix-file-link))

;; Folds buffers by headings.
(use-package outline
  :ensure nil
  :preface
  ;; Only tree-sitter modes with headings set these variables.
  ;; treesit-major-mode-setup sets the search function. Some
  ;; modes, such as python-ts-mode, set their own regexp instead.
  (defun my/outline-enable-for-treesit-headings ()
    (when (and (treesit-parser-list)
               (seq-some #'local-variable-p
                         '(outline-search-function outline-regexp)))
      (outline-minor-mode 1)))
  :custom
  (outline-minor-mode-cycle t)
  (outline-minor-mode-use-buttons 'in-margin)
  :hook ((emacs-lisp-mode . outline-minor-mode)
         (after-change-major-mode . my/outline-enable-for-treesit-headings)))

;; Lisp modes.
(use-package lisp-mode
  :ensure nil
  :config
  ;; Lists ;;; and ;;;; outline headings in imenu as a flat group.
  ;; The space after the semicolons skips ;;;###autoload.
  (add-to-list 'lisp-imenu-generic-expression
               '("Sections" "^;;;+ \\(.+\\)$" 1)))

;;; Remote and shells

;; Edit remote files and run remote commands.
(use-package tramp
  :ensure nil
  :custom
  ;; Do not reuse SSH ControlMaster connections.
  (tramp-use-connection-share nil)
  :config
  ;; configurations for flatpak Emacs
  ;; flatpak-spawn and toolbox exist only on Linux.
  (when (and (eq system-type 'gnu/linux)
             (not (assoc "toolbox" tramp-methods)))
    (push
     (cons
	  "toolbox"
	  '((tramp-login-program "flatpak-spawn --host toolbox")
	    (tramp-login-args (("enter" "-c") ("%h")))
	    (tramp-remote-shell "/bin/sh")
	    (tramp-remote-shell-args ("-i") ("-c"))))
     tramp-methods))
  ;; TRAMP replaces the remote PATH with `tramp-remote-path', so a container
  ;; loses PATH entries of its image, such as a venv. Read the PATH of a
  ;; login shell in podman containers only.
  (let* ((own-path (cons 'tramp-own-remote-path tramp-remote-path))
         (variables `((tramp-remote-path . ,own-path))))
    (connection-local-set-profile-variables 'tramp-podman-own-path variables)
    (connection-local-set-profiles
     '(:application tramp :protocol "podman")
     'tramp-podman-own-path)))

;; Base mode for shell and REPL buffers.
(use-package comint
  :ensure nil
  :custom
  (comint-buffer-maximum-size 10000)
  :config
  ;; Shell buffers grow with no limit. Keep only the last lines.
  (add-hook 'comint-output-filter-functions #'comint-truncate-buffer))

;; Eshell buffers.
;; `esh-mode' defines both variables, and `eshell' does not load it.
(use-package esh-mode
  :ensure nil
  :custom
  (eshell-buffer-maximum-lines 10000)
  :config
  ;; Eshell buffers grow with no limit. Keep only the last lines.
  (add-hook 'eshell-output-filter-functions #'eshell-truncate-buffer))

;; Shell command output buffers.
(use-package simple
  :ensure nil
  :preface
  ;; Several commands share "*Async Shell Command*" or
  ;; "*Shell Command Output*".  Name the output buffer after the
  ;; command.  Change only interactive calls, because many Lisp callers
  ;; run `shell-command' with no output buffer and would each leave a
  ;; buffer.  A remote command gets the TRAMP prefix in the name, so the
  ;; buffer shows where the command runs.
  (defun my/shell-command-output-buffer-args (spec)
    (let ((interactive-args (advice-eval-interactive-spec spec)))
      (pcase-let ((`(,command ,output-buffer . ,rest) interactive-args))
        (if output-buffer
            interactive-args
          (let* ((remote (file-remote-p default-directory))
                 (buffer-name (if remote
                                  (format "*%s* @ %s" command remote)
                                (format "*%s*" command))))
            `(,command ,buffer-name ,@rest))))))
  (defun my/shell-command-name-output-buffer (args)
    (interactive #'my/shell-command-output-buffer-args)
    args)
  :config
  (advice-add 'shell-command :filter-args #'my/shell-command-name-output-buffer)
  (advice-add 'async-shell-command :filter-args #'my/shell-command-name-output-buffer))

;; Process list, like top.
(use-package proced
  :ensure nil
  :custom
  ;; Show processes of the remote host in a TRAMP directory.
  (proced-show-remote-processes t))

;; Terminal for shells that keeps normal Emacs editing.
;; MisTTY needs a pty, which native Windows Emacs does not have.
;; `unless', not :if: use-package installs an :ensure package even if
;; :if is nil.
;; C-x p a starts Claude Code at the project root in MisTTY.  Tests:
;; test/project-claude-tests.el.
(unless (eq system-type 'windows-nt)
  (use-package mistty
    :ensure t
    :preface
    (defun my/project-claude-buffer-name ()
      "Return the name of the Claude buffer of the project in `default-directory'."
      (project-prefixed-buffer-name "claude"))

    (defun my/project-claude (&optional new)
      "Show the Claude Code buffer of the current project, or start one.
With prefix argument NEW, start one more session."
      (interactive "P")
      (let* ((project (project-current t))
             (default-directory (project-root project))
             (name (my/project-claude-buffer-name))
             (buffer (get-buffer name)))
        ;; Remote: look for claude on the host of the project.
        (unless (executable-find "claude" t)
          (user-error "Cannot find the claude program"))
        (if (and (not new)
                 (buffer-live-p buffer)
                 (process-live-p (get-buffer-process buffer)))
            (pop-to-buffer buffer)
          (let ((created (mistty-create "claude")))
            (with-current-buffer created
              (rename-buffer name t))))))

    (defun my/project-add-claude-command ()
      "Add `my/project-claude' to C-x p and to the project switch menu."
      (define-key project-prefix-map "a" #'my/project-claude)
      (add-to-list 'project-switch-commands '(my/project-claude "Claude" ?a) t))
    :init
    (with-eval-after-load 'project
      (my/project-add-claude-command))))

;; Manages Docker and Podman containers.
(use-package docker
  :ensure t
  :custom
  ;; Podman's `network ls' has no .Scope field.
  (docker-network-columns
   '((:name "Network ID" :width 20 :template "{{ json .ID }}" :sort nil :format nil)
     (:name "Name" :width 50 :template "{{ json .Name }}" :sort nil :format nil)
     (:name "Driver" :width 10 :template "{{ json .Driver }}" :sort nil :format nil))))

;;; Org

;; Org capture of key bindings into cheatsheet.org
;; (lisp/cheatsheet-capture).
(use-package cheatsheet-capture
  :ensure nil
  :load-path "lisp/cheatsheet-capture"
  :commands (cheatsheet-capture-goto-section cheatsheet-capture-row)
  :hook (org-capture-prepare-finalize . cheatsheet-capture-remove-extra-newline))

;; Notes, tasks and agenda.
(use-package org
  :ensure nil
  :preface
  (defun my/org-notes-directory ()
    "Return ~/Documents/Org if it exists, else nil."
    (let ((directory (expand-file-name "~/Documents/Org")))
      (and (file-directory-p directory)
           directory)))

  (defun my/org-use-notes-directory ()
    "Use `my/org-notes-directory' as `org-directory' if it exists.
Also add its ideas.org and journal.org to the text search files."
    ;; Another machine can lack the directory.  Then keep the Org
    ;; default, ~/org.
    (let ((directory (my/org-notes-directory)))
      (when directory
        (setopt org-directory directory)
        (dolist (name '("ideas.org" "journal.org"))
          (let ((file (expand-file-name name directory)))
            (add-to-list 'org-agenda-text-search-extra-files file t))))))

  ;; test/org-capture-tests.el tests the project tag.
  (defun my/org-capture-project-tag ()
    "Return \"  :TAG:\" for the project of the capture's original buffer.
TAG is the project name with each character that Org does not allow
in a tag changed to _.  Return \"\" if the buffer is not in a project."
    (let* ((buffer (org-capture-get :original-buffer))
           (project (and (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (project-current)))))
      (if project
          (let* ((name (project-name project))
                 (tag (replace-regexp-in-string "[^[:alnum:]_@#%]" "_" name)))
            (concat "  :" tag ":"))
        "")))

  ;; test/org-capture-tests.el tests the region block of the capture
  ;; templates "i", "n" and "j".
  (defun my/org-src-language (mode)
    "Return the Org source block language for major MODE, or nil.
Return nil if MODE is not a programming mode.  The language is the
mode name without \"-ts-mode\" or \"-mode\", for example \"python\"
for `python-ts-mode'."
    (when (provided-mode-derived-p mode 'prog-mode)
      (let ((mode-name-string (symbol-name mode)))
        (replace-regexp-in-string "\\(-ts\\)?-mode\\'" "" mode-name-string))))

  (defun my/org-capture-region-block ()
    "Return the region of the capture as an Org block, or \"\" if none.
The block is a source block in the language of the capture's original
buffer if that buffer is in a programming mode, else a quote block."
    (let ((region (org-capture-get :initial)))
      (if (or (null region) (string-empty-p region))
          ""
        (let* ((buffer (org-capture-get :original-buffer))
               (mode (and (buffer-live-p buffer)
                          (buffer-local-value 'major-mode buffer)))
               (language (and mode (my/org-src-language mode)))
               ;; Escape lines that start with * or #+, so Org does not
               ;; read them as headings or keywords.
               (escaped (org-escape-code-in-string region))
               (body (string-trim-right escaped)))
          (if language
              (format "#+begin_src %s\n%s\n#+end_src\n" language body)
            (format "#+begin_quote\n%s\n#+end_quote\n" body))))))

  (defun my/org-idea-files ()
    "Return a list with the file of the idea capture template."
    ;; Refile expands relative names against `default-directory', not
    ;; `org-directory', so give it an absolute name.
    (list (expand-file-name "ideas.org" org-directory)))

  (defun my/org-capture-goto-idea-notes ()
    "Prompt for an idea in the current buffer and go to its Notes heading.
An idea is a top-level heading.  If the idea has no Notes heading, go
to the idea heading."
    (let* ((ideas (org-map-entries
                   (lambda ()
                     (cons (org-get-heading t t t t) (point)))
                   "LEVEL=1"))
           (title (if ideas
                      (completing-read "Idea: " ideas nil t)
                    (user-error "No ideas in %s" (buffer-name))))
           (idea (assoc title ideas)))
      (goto-char (cdr idea))
      (let ((subtree-end (save-excursion
                           (org-end-of-subtree t t)))
            (notes-regexp (format org-complex-heading-regexp-format
                                  "Notes")))
        (when (re-search-forward notes-regexp subtree-end t)
          (forward-line 0)))))
  :bind (("C-c c" . org-capture)
         ("C-c a" . org-agenda))
  :custom
  ;; Not in org-agenda-files: the cheat sheet has no tasks.  Org reads
  ;; this list only for text search (C-c a s), not for agenda views.
  (org-agenda-text-search-extra-files
   (list (expand-file-name "cheatsheet.org" user-emacs-directory)))
  ;; lisp/cheatsheet-capture/cheatsheet-capture-tests.el tests template
  ;; "k", and test/org-capture-tests.el tests the region block of "i",
  ;; "n" and "j" and the project tag of "i" and "j".  The tests read the
  ;; templates from this block, so run them after a change here.  The files of "i", "n" and "j" are relative to
  ;; `org-directory', so Org finds them at capture time.
  (org-capture-templates
   `(("k" "Key binding" table-line
      (file+function
       ,(expand-file-name "cheatsheet.org" user-emacs-directory)
       cheatsheet-capture-goto-section)
      (function cheatsheet-capture-row))
     ("i" "Idea" entry
      (file "ideas.org")
      "* %?%(my/org-capture-project-tag)\n:PROPERTIES:\n:CREATED: %U\n:END:\n%(my/org-capture-region-block)** Why\n** Notes\n** Next steps"
      :empty-lines 1)
     ("n" "Note on idea" entry
      (file+function "ideas.org" my/org-capture-goto-idea-notes)
      "* %?\n%U\n%a\n%(my/org-capture-region-block)")
     ("j" "Journal" entry
      (file+olp+datetree "journal.org")
      "* %<%H:%M> %?%(my/org-capture-project-tag)\n%a\n%(my/org-capture-region-block)")))
  ;; Refile (C-c C-w) moves entries, for example from journal.org, into
  ;; an idea or its Notes heading.  The outline path ("Idea/Notes")
  ;; tells the Notes headings of the ideas apart.
  (org-refile-targets '((my/org-idea-files :maxlevel . 2)))
  (org-refile-use-outline-path t)
  (org-outline-path-complete-in-steps nil)
  :hook (org-mode . visual-line-mode)
  :config
  (my/org-use-notes-directory))

;; Org makes the mode name from the language: "json" gives json-mode.
;; Emacs has no json-mode.  js-json-mode is built in, and
;; `treesit-enabled-modes' remaps it to json-ts-mode.
(use-package org-src
  :ensure nil
  :config
  (add-to-list 'org-src-lang-modes '("json" . js-json)))

;;; Commands

(defun unhighlight-all ()
  (interactive)
  (hi-lock-mode -1))

(defun copy-buffer-file-name ()
  (interactive)
  (kill-new (buffer-file-name)))

(defun copy-buffer-name ()
  (interactive)
  (kill-new (buffer-name)))

;;; Projects

;; Commands to run the Freezeman backend, frontend and shell, and the
;; Eglot servers, in the dev container of the checkout, and its podman
;; commands (lisp/freezeman).  M-x freezeman opens a transient menu of
;; them.  freezeman requires podman-lib (lisp/podman-lib), the engine
;; that runs the podman commands, and podman-menu (lisp/podman-menu),
;; the podman menu, so the load path has all three.  No hook starts
;; Eglot: l in the menu starts it for the buffer.
(use-package freezeman
  :ensure nil
  :load-path ("lisp/podman-lib" "lisp/podman-menu"
              "lisp/freezeman")
  :commands (freezeman)
  :hook ((podman-lib-events-mode freezeman-log-buffer
                                 podman-menu-log-buffer)
         . my/so-long-minor-mode-keep-colors))

;; M-x podman-menu opens a transient menu of the podman commands of
;; the project of the current buffer.  A project declares its compose
;; stacks in .dir-locals.el (see the Commentary of podman-menu.el).
;; The predicate is in :autoload and :init, so Emacs knows the value
;; of `podman-menu-project' is safe before the package loads.  Else
;; each file of a project that declares it asks about it.
;; C-x p P, and P in the menu of C-x p p, open the menu for a project.
(use-package podman-menu
  :ensure nil
  :load-path ("lisp/podman-lib" "lisp/podman-menu")
  :commands (podman-menu podman-menu-for-project)
  :autoload (podman-menu-project-spec-p)
  :init
  (put 'podman-menu-project 'safe-local-variable
       #'podman-menu-project-spec-p)
  ;; Same keys as `podman-menu-add-project-keys'.  A call to it would
  ;; load podman-menu and transient when project loads.
  (with-eval-after-load 'project
    (keymap-set project-prefix-map "P" #'podman-menu-for-project)
    (add-to-list 'project-switch-commands
                 '(podman-menu-for-project "Podman" ?P) t)))

;;; Late Init

;; Loads the direnv environment per buffer.
;; envrc must enable after the other global modes, so that its hook runs
;; first and sets the buffer environment before Eglot starts a server.
(use-package envrc
  :ensure t
  :preface
  ;; envrc needs the direnv program.  Native Windows and a new macOS
  ;; install do not have it.  `envrc-direnv-executable' is not bound
  ;; yet, because envrc loads only when the mode starts.
  (defun my/envrc-enable-if-direnv ()
    (when (executable-find "direnv")
      (envrc-global-mode 1)))
  :hook (after-init . my/envrc-enable-if-direnv))
