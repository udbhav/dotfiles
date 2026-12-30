;;; emacs-config --- for Udbhav Gupta

;;; Commentary:
;; lives in ~/, also symlink Emacs directory to your home

;;; Code:

;; start emacs-server!
 (server-start)


;; PACKAGE MANAGEMENT

(require 'use-package)
(require 'package)
(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/"))

;; ido (for completion in opening and switching buffers)
(require 'ido)
(ido-mode t)

;; Tabbing
(setq tab-width 2); ;; Tab width
(setq-default indent-tabs-mode nil); ;; Use spaces for tabs only!
(setq css-indent-offset 2)
(setq js-indent-level 2)

;; no backups
(setq make-backup-files nil)

;; don't autosave in project dirs
(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

;; Set a default starting directory
(setq default-directory "~/Sites/" )

;; Don't make me type yes or no in full!
(defalias 'yes-or-no-p 'y-or-n-p)

;; rectangle support without the silly keys
(setq cua-enable-cua-keys nil)

;; UTF-8!
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(prefer-coding-system 'utf-8)

;; No more double slashes in re-builder
(setq reb-re-syntax 'string)

;; delete trailing whitespace on save
(add-hook 'before-save-hook 'delete-trailing-whitespace)

;; window navigation
(defun other-window-backward ()
  "Goto previous window"
  (interactive)
  (other-window -1))
(global-set-key (kbd "\C-x p") 'other-window-backward)2

;; query-replace
(global-set-key (kbd "C-c r") 'query-replace)

;; copy and paste to and from os x
(defun copy-from-osx ()
  (shell-command-to-string "pbpaste"))

(defun paste-to-osx (text &optional push)
  (let ((process-connection-type nil))
    (let ((proc (start-process "pbcopy" "*Messages*" "pbcopy")))
      (process-send-string proc text)
      (process-send-eof proc))))

(when (eq system-type 'darwin)
  (setq interprogram-cut-function 'paste-to-osx)
  (setq interprogram-paste-function 'copy-from-osx))

;; LSP / EGLOT CONFIGURATION
;;
;; Installation instructions for language servers:
;;
;; Python (pyright for typechecking, ruff for formatting and linting
;;   npm install -g pyright
;;   uv tool install ruff@latest
;;
;; JavaScript/TypeScript:
;;   npm install -g typescript-language-server typescript
;;
;; After installing, restart Emacs and open a .py, .js, or .ts file
;; eglot will automatically connect to the language server

;; eglot - built-in LSP client for IDE features
(use-package eglot
  :ensure t
  :hook ((python-mode . eglot-ensure)
         (js-mode . eglot-ensure)
         (typescript-ts-mode . eglot-ensure)
         (tsx-ts-mode . eglot-ensure)
         (typescript-mode . eglot-ensure))
  :config
  ;; Optional: disable event logging for better performance
  (setq eglot-events-buffer-size 0)
  ;; Optional: timeout for completion requests
  (setq eglot-sync-connect 1))

;; use ruff-format with python files
(use-package ruff-format
  :ensure t
)
(add-hook 'python-mode-hook 'ruff-format-on-save-mode)
;;(require 'ruff-format)
;; (with-eval-after-load 'eglot
;;   ;; Add ruff-server to the list of available language servers for Python
;;   (add-to-list 'eglot-server-programs '(python-mode . ("ruff" "server")))
;;   ;; Enable formatting on save when eglot is managed
;;   (add-hook 'eglot-managed-mode-hook
;;             (lambda ()
;;               (add-hook 'before-save-hook 'eglot-format-buffer nil t))))

;; company-mode for autocompletion UI
(use-package company
  :ensure t
  :hook (after-init . global-company-mode)
  :config
  (setq company-idle-delay 0.1)
  (setq company-minimum-prefix-length 1)
  (setq company-tooltip-align-annotations t))

;; Useful eglot keybindings
(with-eval-after-load 'eglot
  (define-key eglot-mode-map (kbd "C-c l r") 'eglot-rename)
  (define-key eglot-mode-map (kbd "C-c l f") 'eglot-format)
  (define-key eglot-mode-map (kbd "C-c l a") 'eglot-code-actions)
  (define-key eglot-mode-map (kbd "C-c l d") 'xref-find-definitions)
  (define-key eglot-mode-map (kbd "C-c l i") 'eglot-find-implementation))

;; Flymake error navigation
(global-set-key (kbd "C-c n") 'flymake-goto-next-error)
(global-set-key (kbd "C-c p") 'flymake-goto-prev-error)
(global-set-key (kbd "C-c e") 'flymake-show-diagnostics-buffer)

;; APPEARANCE

;; colors
(add-to-list 'custom-theme-load-path (expand-file-name "~/.emacs.d/themes/"))
(load-theme 'nord t)

;; nord only sets its background (nord0, #2E3440) when the display is graphical
;; or truecolor; at 256 colors it left the background alone and the terminal's
;; own black showed through. macOS 26's Terminal.app started exporting
;; COLORTERM=truecolor, which flipped that on. Override nord's own default face
;; to keep the black background.
;;
;; #010101 rather than #000000 on purpose: Emacs maps an exact #000000 to ANSI
;; color index 0 and emits ESC[40m, which Terminal.app renders using the
;; profile's "Black" swatch -- and the Nord profile defines that as #2D3241,
;; the very grey-blue we're trying to avoid. One step off pure black forces
;; Emacs to emit a real 24-bit color instead.
(custom-theme-set-faces
 'nord
 '(default ((t (:foreground "#D8DEE9" :background "#010101"))))
 ;; hidden org stars are drawn in the background color, so keep them matching
 '(org-hide ((t (:foreground "#010101" :background "#010101")))))

;; remove menu and startup screen
(setq inhibit-startup-screen t)
(menu-bar-mode -1)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages
   '(color-theme color-theme-modern dockerfile-mode elpy flymake-ruff
                 json-mode lsp-ui magit multi-vterm nord-theme
                 org-modern pabbrev prettier-js protobuf-mode
                 rjsx-mode ruff-format sass-mode swift-mode
                 terraform-mode typescript-mode web-mode xref-js2
                 yaml-mode)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )

;; typescript with tree-sitter
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
(add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))

;; prettier mode
(require 'prettier-js)
(add-hook 'js-mode-hook 'prettier-js-mode)
(add-hook 'tsx-ts-mode-hook 'prettier-js-mode)
(add-hook 'typescript-mode-hook 'prettier-js-mode)
(add-hook 'typescript-ts-mode-hook 'prettier-js-mode)

;; ruff linting with flymake
(use-package flymake-ruff
  :ensure t
  :config
  ;; Ensure we can find ruff (installed with uv tool install)
  (setq flymake-ruff-program (or (executable-find "ruff") "ruff")))

;; Set up flymake-ruff to work with eglot
;; Run flymake-ruff-load AFTER eglot-managed-mode starts
(defun my-eglot-flymake-setup ()
  "Add flymake-ruff alongside eglot's flymake backend."
  (when (derived-mode-p 'python-mode 'python-ts-mode)
    (flymake-ruff-load)))

(add-hook 'eglot-managed-mode-hook #'my-eglot-flymake-setup)

;; org-mode setup

;; Must do this so the agenda knows where to look for my files
(setq org-agenda-files '("~/Documents/org"))

;; When a TODO is set to a done state, record a timestamp
(setq org-log-done 'time)

;; Follow the links
(setq org-return-follows-link  t)

;; Associate all org files with org mode
(add-to-list 'auto-mode-alist '("\\.org\\'" . org-mode))

;; TODO states
(setq org-todo-keywords
      '((sequence "TODO(t)" "PLANNING(p)" "IN-PROGRESS(i@/!)" "VERIFYING(v!)" "BLOCKED(b@)"  "|" "DONE(d!)" "OBE(o@!)" "WONT-DO(w@/!)" )
        ))

;; TODO colors
(setq org-todo-keyword-faces
      '(
        ("TODO" . (:foreground "GoldenRod" :weight bold))
        ("PLANNING" . (:foreground "DeepPink" :weight bold))
        ("IN-PROGRESS" . (:foreground "Cyan" :weight bold))
        ("VERIFYING" . (:foreground "DarkOrange" :weight bold))
        ("BLOCKED" . (:foreground "Red" :weight bold))
        ("DONE" . (:foreground "LimeGreen" :weight bold))
        ("OBE" . (:foreground "LimeGreen" :weight bold))
        ("WONT-DO" . (:foreground "LimeGreen" :weight bold))
        ))

;; Make the indentation look nicer
(setq org-startup-indented t)

;; Open files showing all headings, with the body text folded
(setq org-startup-folded 'content)

;; Shortcuts for storing links, viewing the agenda, and starting a capture
(define-key global-map "\C-cl" 'org-store-link)
(define-key global-map "\C-ca" 'org-agenda)
(define-key global-map "\C-cc" 'org-capture)

;; Wrap the lines in org mode so that things are easier to read
(add-hook 'org-mode-hook 'visual-line-mode)

;; Nicer looking stars, checkboxes, tags, dates and tables
(setq org-hide-emphasis-markers t
      org-ellipsis " …"
      org-modern-star 'replace
      org-modern-todo nil) ; keep the TODO colors defined above
(global-org-modern-mode)

(setq org-capture-templates
      '(
        ("g" "General To-Do"
         entry (file+headline "~/Documents/org/todos.org" "General Tasks")
         "* TODO [#B] %?\n:Created: %T\n "
         :empty-lines 0)
        ("n" "Note"
         entry (file+headline "~/Documents/org/notes.org" "Random Notes")
         "** %?"
         :empty-lines 0)
        ("c" "Code To-Do"
         entry (file+headline "~/Documents/org/todos.org" "Code Related Tasks")
         "* TODO [#B] %?\n:Created: %T\n%i\n%a\nProposed Solution: "
         :empty-lines 0)
      )
)
