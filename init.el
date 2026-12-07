;;; init.el --- Main Emacs configuration entry point -*- lexical-binding: t -*-

;; Copyright (C) 2024 Ango Wang
;; Author: Ango Wang
;; Description: Modular Emacs configuration for Emacs 30+

;;; Commentary:
;; This is the main entry point for the Emacs configuration.
;; It loads modular configuration files from the core/ directory.
;;
;; Design Principles:
;; - Lightweight and fast startup
;; - LSP/language servers on-demand (not auto-enabled)
;; - Consistent Evil keybindings across all buffers
;; - Everything is a buffer, navigable with hjkl
;; - Dark (noctilux) and Light (minimal) themes available
;;
;; Module Structure:
;; - init-core.el     : Core settings, macros, utilities
;; - init-straight.el : Package management (straight.el + use-package)
;; - init-ui.el       : UI settings, fonts, ligatures
;; - init-themes.el   : Theme configuration with toggle
;; - init-evil.el     : Evil mode and all keybindings
;; - init-completion.el: Completion framework (company)
;; - init-lsp.el      : LSP-mode (on-demand, C-x l to start)
;; - init-languages.el: Language-specific settings, tree-sitter
;; - init-org.el      : Org-mode configuration
;; - init-tools.el    : Projectile, Treemacs, shells, etc.
;; - init-git.el      : Magit package ownership and Git dispatch
;; - init-git-store.el: Canonical repository identity and local contexts
;; - init-git-sync.el : Shared mirror and explicit synchronization
;; - init-git-ui.el   : Review display, Evil mode, native visits
;; - init-forge.el    : Forge package ownership and cached PR adapter
;; - init-git-pr.el   : Shared pull-request review workspace
;; - init-pilish.el   : Pi coding agent (Pilish) as native Emacs buffers
;; - init-orgbrain-notes.el : OrgBrain notes from Pi's menu (C-c C-p o)
;; - init-tradeoffs-trace.el : programmed Pi review pipeline (C-c m r/s/d)

;;; Code:

;; Capture the process launch directory before visiting files or generated
;; buffers changes `default-directory'.  Long-lived tools such as vterm use
;; this stable value instead of inheriting a PR mirror or file directory.
(defvar +emacs-launch-directory
  (file-name-as-directory
   (expand-file-name
    (or (and (boundp 'command-line-default-directory)
             command-line-default-directory)
        default-directory)))
  "Directory from which this Emacs process was launched.")

;; =============================================================================
;; Startup Performance
;; =============================================================================

;; Measure startup time
(defun +emacs/display-startup-time ()
  "Display startup time and GC count."
  (message "Emacs loaded in %.2f seconds with %d garbage collections."
           (float-time (time-subtract after-init-time before-init-time))
           gcs-done))

(add-hook 'emacs-startup-hook #'+emacs/display-startup-time)

;; Reset GC threshold after startup (set to 16MB for smooth operation)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024)
                  gc-cons-percentage 0.1)))

;; =============================================================================
;; Core Settings
;; =============================================================================

;; User info (change as needed)
(setq user-full-name "Angold Wang"
      user-mail-address "awang@weids.dev")


;; Render center
(setq org-html-head "
<style>
  body {
    max-width: 880px;
    margin: auto;
    padding: 1em;
    font-family: sans-serif;
  }
</style>
")

;; Define the core configuration directory
(defvar +emacs-core-dir (expand-file-name "core/" user-emacs-directory)
  "Directory containing modular configuration files.")

;; =============================================================================
;; Line Ending / ^M Handling (load early, even if packages fail)
;; =============================================================================

;; Prefer Unix line endings and allow EOL conversion from DOS files
(set-language-environment "UTF-8")
(prefer-coding-system 'utf-8-unix)
(set-default-coding-systems 'utf-8-unix)
(setq-default buffer-file-coding-system 'utf-8-unix)
(setq inhibit-eol-conversion nil)

(defun +emacs/remove-carriage-returns ()
  "Remove carriage return characters from the current buffer."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (search-forward "\r" nil t)
      (replace-match "" nil t))))

(defun +emacs/hide-carriage-return-display ()
  "Hide ^M display in the current buffer."
  (setq-local buffer-display-table (or buffer-display-table (make-display-table)))
  (aset buffer-display-table ?\r []))

(defun +emacs/normalize-line-endings-on-visit ()
  "Convert visited files with CRLF characters to Unix line endings."
  (when (and buffer-file-name
             (not (derived-mode-p 'special-mode))
             (save-excursion
               (goto-char (point-min))
               (search-forward "\r" nil t)))
    (set-buffer-file-coding-system 'utf-8-unix t)))

;; Hide ^M globally and per-buffer
(setq standard-display-table (or standard-display-table (make-display-table)))
(aset standard-display-table ?\r [])
(add-hook 'after-change-major-mode-hook #'+emacs/hide-carriage-return-display)

;; Normalize on open and clean on save
(add-hook 'find-file-hook #'+emacs/normalize-line-endings-on-visit)
(add-hook 'before-save-hook
          (lambda ()
            (when (and buffer-file-name (not (derived-mode-p 'special-mode)))
              (+emacs/remove-carriage-returns))))

;; Helper function to load configuration modules
(defun +load-module (module)
  "Load a configuration MODULE from the core directory."
  (let ((file (expand-file-name (concat (symbol-name module) ".el") +emacs-core-dir)))
    (if (file-exists-p file)
        (load-file file)
      (message "Warning: Module %s not found at %s" module file))))

;; =============================================================================
;; Load Configuration Modules (in order)
;; =============================================================================

;; List of modules to load (order matters)
(defvar +init-modules
  '(init-core       ; Core settings, macros, utilities (load first)
    init-straight   ; Package management
    init-ui         ; UI settings
    init-themes     ; Theme configuration
    init-evil       ; Evil mode and keybindings
    init-completion ; Completion framework
    init-lsp        ; LSP support (on-demand)
    init-languages  ; Language-specific settings
    init-org        ; Org-mode configuration
    init-tools      ; Development tools (non-Git)
    init-git        ; Magit package ownership and Git dispatch
    init-git-store  ; Canonical repository identity and local contexts
    init-git-sync   ; Shared mirror and explicit synchronization
    init-git-ui     ; Review display, Evil mode, native visits
    init-forge      ; Forge package ownership and cached PR adapter
    init-git-pr     ; Shared pull-request review workspace
    init-pilish     ; Pi coding agent (Pilish) as native Emacs buffers
    init-orgbrain-notes ; OrgBrain notes: C-c C-p o in a Pi session
    init-tradeoffs-trace ; Programmed Pi review pipeline (C-c m r/s/d)
    )
  "List of configuration modules to load.")
;; Load all modules
(dolist (module +init-modules)
  (+load-module module))

;; =============================================================================
;; Final Settings
;; =============================================================================

;; These settings are applied after all modules are loaded

;; Disable backup and auto-save files
(setq make-backup-files nil
      auto-save-default nil
      create-lockfiles nil)

;; Silence bell
(setq ring-bell-function 'ignore
      visible-bell nil)

;; Smooth scrolling
(setq scroll-conservatively 101
      scroll-margin 2
      scroll-preserve-screen-position t)

;; Show column number in mode line
(column-number-mode 1)

;; Don't wrap lines by default (extend beyond window)
(set-default 'truncate-lines t)

;; Use spaces instead of tabs
(setq-default indent-tabs-mode nil
              tab-width 2)

;; Confirm before quit
(setq confirm-kill-emacs 'y-or-n-p)

;; Use y/n instead of yes/no
(fset 'yes-or-no-p 'y-or-n-p)

;; GPG: use loopback pinentry so Emacs handles passphrase prompts
;; in the minibuffer (or programmatically in batch mode).
;; Without this, GPG tries to launch a GUI pinentry and fails in terminal/WSL2.
(setq epg-pinentry-mode 'loopback
      epa-pinentry-mode 'loopback)

;; Set PATH from shell so external tools (LSP servers, delta, difft, rg,
;; brew-installed binaries) are findable in both GUI and terminal Emacs.
;;
;; On macOS, GUI launches inherit a stripped PATH from launchd that
;; excludes Homebrew. The previous version of this block only ran for
;; GUI Emacs and used `bash -c' non-interactively, so a zsh user with
;; Homebrew configured in `.zprofile' would still end up with a stripped
;; PATH (and `executable-find' would miss difft, delta, rg, etc.).
;;
;; Use the user's actual login shell with `-lc' so it sources the right
;; profile file, and run it on all macOS so terminal Emacs benefits too.
(when (eq system-type 'darwin)
  (let* ((shell (or (getenv "SHELL") "/bin/zsh"))
         (shell-path
          (string-trim
           (shell-command-to-string
            (format "%s -lc 'printf %%s \"$PATH\"'"
                    (shell-quote-argument shell))))))
    (when (and shell-path
               (not (string-empty-p shell-path))
               (string-match-p ":" shell-path))
      (setenv "PATH" shell-path)
      (setq exec-path (split-string shell-path ":")))))

;; =============================================================================
;; Startup buffer: open Magit in the current directory
;; =============================================================================

;; When launched as a bare `emacs' (no file arguments) inside a git repo,
;; jump straight to `magit-status' for the working directory instead of the
;; scratch buffer. If no files were passed but we're not in a repo, fall back
;; to the normal startup buffer. Skipped for the daemon (no initial frame).
(add-hook 'emacs-startup-hook
          (lambda ()
            (when (and (not (daemonp))
                       ;; No file was visited on the command line.
                       (not (seq-some #'buffer-file-name (buffer-list))))
              (when (require 'magit nil t)
                ;; Open the repository root: `magit-status' on a subdirectory
                ;; (e.g. ~/orgw/skills/tradeoffs-trace/) asks whether to
                ;; create a second, nested repository there.
                (when-let* ((top (magit-toplevel)))
                  (magit-status top))))))

;;; init.el ends here
