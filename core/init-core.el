;;; init-core.el --- Core settings and utility macros -*- lexical-binding: t -*-

;; Copyright (C) 2024 Ango Wang
;; Description: Core Emacs settings, macros, and utility functions

;;; Commentary:
;; This module provides:
;; - Custom macros for cleaner configuration (add-hook!, defadvice!)
;; - Core Emacs settings that should be set early
;; - Utility functions used throughout the configuration

;;; Code:

;; =============================================================================
;; Utility Macros
;; =============================================================================

(defmacro add-hook! (hooks &rest rest)
  "A convenience macro for adding N functions to M hooks.

This macro accepts, in order:
  1. The hook(s) to add to.
  2. Optional properties :local, :append, and/or :depth [N].
  3. The function(s) to be added: this can be a quoted function, a quoted list
     thereof, a list of `defun' or `cl-defun' forms, or arbitrary forms (will
     implicitly be wrapped in a lambda).

Examples:
  (add-hook! after-init-hook (message \"Loaded!\"))
  (add-hook! (prog-mode-hook text-mode-hook) :append #'my-func)

\(fn HOOKS [:append :local [:depth N] :remove :call-immediately] FUNCTIONS-OR-FORMS...)"
  (declare (indent defun))
  (let* ((hook-forms (if (listp hooks) hooks (list hooks)))
         (func-forms ())
         (defn-forms ())
         append-p local-p remove-p call-immediately-p depth)
    (while (keywordp (car rest))
      (pcase (pop rest)
        (:append (setq append-p t))
        (:depth  (setq depth (pop rest)))
        (:local  (setq local-p t))
        (:remove (setq remove-p t))
        (:call-immediately (setq call-immediately-p t))))
    (while rest
      (let* ((next (pop rest))
             (first (car-safe next)))
        (push (cond ((memq first '(function nil)) next)
                    ((eq first 'quote)
                     (let ((quoted (cadr next)))
                       (if (atom quoted)
                           next
                         (when (cdr quoted)
                           (setq rest (cons (list first (cdr quoted)) rest)))
                         (list first (car quoted)))))
                    ((memq first '(defun cl-defun))
                     (push next defn-forms)
                     (list 'function (cadr next)))
                    ((prog1 `(lambda (&rest _) ,@(cons next rest))
                       (setq rest nil))))
              func-forms)))
    `(progn
       ,@defn-forms
       (dolist (func (list ,@func-forms))
         (dolist (hook (nreverse ',hook-forms))
           ,(if remove-p
                `(remove-hook hook func ,local-p)
              `(add-hook hook func ,(or depth append-p) ,local-p)))
         ,(if call-immediately-p `(funcall func))))))


(defmacro defadvice! (symbol arglist &rest body)
  "Define an advice called SYMBOL and add it to PLACES.

ARGLIST is as in `defun'. WHERE is a keyword as passed to `advice-add', and
PLACE is the function to which to add the advice, like in `advice-add'.
DOCSTRING and BODY are as in `defun'.

Example:
  (defadvice! +my-advice (fn &rest args)
    :around #'some-function
    (message \"Before\")
    (apply fn args)
    (message \"After\"))

\(fn SYMBOL ARGLIST &rest [WHERE PLACES...] BODY\)"
  (declare (indent defun))
  (let (where-alist)
    (while (keywordp (car body))
      (push `(cons ,(pop body) (ensure-list ,(pop body)))
            where-alist))
    `(progn
       (defun ,symbol ,arglist ,@body)
       (dolist (targets (list ,@(nreverse where-alist)))
         (dolist (target (cdr targets))
           (advice-add target (car targets) #',symbol))))))


;; =============================================================================
;; Utility Functions
;; =============================================================================

(defun +temp-buffer-p (buffer)
  "Return t if BUFFER is temporary."
  (string-match-p "^ " (buffer-name buffer)))

(defun +call-fn-with-pp-to-prin1 (fn &rest args)
  "Call FN with ARGS, mapping `pp' to `prin1' when called."
  (cl-letf (((symbol-function #'pp) #'prin1)
            ((symbol-function #'pp-to-string) #'prin1-to-string))
    (apply fn args)))

(defun +unfill-region (start end)
  "Replace newline chars in region from START to END by single spaces.
This command does the inverse of `fill-region'."
  (interactive "r")
  (let ((fill-column most-positive-fixnum))
    (fill-region start end)))

;; =============================================================================
;; Core Emacs Settings
;; =============================================================================

;; Silence some warnings
(setq byte-compile-warnings '(not obsolete))
(setq warning-suppress-log-types '((comp) (bytecomp)))
(setq warning-minimum-level :error)

;; Better default settings
(setq
 ;; Don't create lock files
 create-lockfiles nil
 
 ;; Increase read-process-output-max (helps with LSP performance)
 read-process-output-max (* 1024 1024)  ; 1MB
 
 ;; Faster interaction with subprocesses
 process-adaptive-read-buffering nil
 
 ;; Handle long lines better (Emacs 29+)
 bidi-paragraph-direction 'left-to-right
 bidi-inhibit-bpa t
 
 ;; Don't ping random machines
 ffap-machine-p-known 'reject
 
 ;; Enable recursive minibuffers
 enable-recursive-minibuffers t
 
 ;; Selection replaces region when typing
 delete-selection-mode t)

;; =============================================================================
;; Large / long-line file performance
;; =============================================================================

;; The usual cause of "Emacs lags when there's lots of text" is a buffer with
;; very long lines (minified code, generated files, big JSON, logs). Emacs's
;; redisplay and font-lock get quadratically slow on long lines. `so-long'
;; detects these buffers and automatically turns off the expensive minor modes
;; (font-lock, ligatures, rainbow-delimiters, hl-todo, line numbers, ...),
;; which removes the lag. Toggle a buffer back with M-x so-long-revert.
(global-so-long-mode 1)
;; Trip so-long a bit earlier than the 10k default so heavy files are caught.
(setq so-long-threshold 5000)

;; Smoother scrolling through big buffers: don't pause to fully fontify/lay out
;; while scrolling fast (Emacs catches up when you stop).
(setq fast-but-imprecise-scrolling t)
;; Defer syntax highlighting of off-screen text until idle, so typing and
;; scrolling stay responsive in large files.
(setq jit-lock-defer-time 0)

;; Remember cursor position in files
(save-place-mode 1)

;; Remember recent files
(recentf-mode 1)
(setq recentf-max-saved-items 100)

;; Save minibuffer history
(savehist-mode 1)

;; Auto-refresh buffers when files change on disk
(global-auto-revert-mode 1)
(setq auto-revert-verbose nil
      auto-revert-avoid-polling t)

;; =============================================================================
;; Built-in Package Configuration
;; =============================================================================

;; [xref] Cross-reference support
(with-eval-after-load 'xref
  (setq xref-search-program 'ripgrep
        xref-history-storage 'xref-window-local-history))

;; [project] Project management (built-in)
(require 'project)

;; Add Go module support
(defun +project-find-go-module (dir)
  "Find go.mod in DIR to identify Go project root."
  (when-let ((root (locate-dominating-file dir "go.mod")))
    (cons 'go-module root)))

(cl-defmethod project-root ((project (head go-module)))
  "Return root of go-module PROJECT."
  (cdr project))

(add-hook 'project-find-functions #'+project-find-go-module)

;; =============================================================================
;; WSL detection & host integration
;; =============================================================================

(defvar +is-wsl
  (and (eq system-type 'gnu/linux)
       (or (getenv "WSL_DISTRO_NAME")
           (getenv "WSLENV")
           (string-match-p "microsoft\\|WSL"
                           (shell-command-to-string "uname -r"))))
  "Non-nil if running inside WSL.")

;; Open URLs in the Windows host browser (Chrome) from WSL2.
(when +is-wsl
  (setq browse-url-generic-program "/mnt/c/Program Files/Google/Chrome/Application/chrome.exe"
        browse-url-browser-function 'browse-url-generic))

;; =============================================================================
;; Clipboard integration
;; =============================================================================
;;
;; Two separate clipboards, on purpose:
;;
;;   Emacs kill ring    y / d / p and friends.  Instant, keeps Evil's line
;;                      shape, never leaves Emacs.
;;   System clipboard   the clipboard of the machine you sit at.  Visual C-y
;;                      copies to it; C-v pastes from it (see init-evil.el).
;;
;; Every host goes through one helper, scripts/clip, shared with tmux and the
;; shell: Windows clipboard from WSL (PowerShell, UTF-8 safe), pbcopy/pbpaste
;; on macOS, wl-copy/xclip on Linux desktops, and on remote SSH hosts the tmux
;; buffer plus OSC 52 to your terminal.  When the helper has no way to reach a
;; clipboard (remote host, no tmux), Emacs sends OSC 52 to the terminal itself.

(defvar +clipboard-program
  (expand-file-name "scripts/clip" user-emacs-directory)
  "Path of the clip helper used for the system clipboard.")

;; Keep the kill ring and the system clipboard apart: plain kills and yanks
;; never call out to PowerShell/pbcopy, and never emit OSC 52 behind your back.
(setq select-enable-clipboard nil
      select-enable-primary nil
      save-interprogram-paste-before-kill nil
      interprogram-cut-function nil
      interprogram-paste-function nil)

(defun +clipboard--osc52 (text)
  "Send TEXT to the terminal's clipboard with OSC 52.
Works in terminals that allow it (iTerm2, Windows Terminal, kitty, WezTerm);
PuTTY ignores it.  Only reached when scripts/clip cannot copy, i.e. outside
tmux on a host with no clipboard of its own (inside tmux the helper already
uses `tmux load-buffer -w', which forwards OSC 52 to the outer terminal)."
  (unless (display-graphic-p)
    (send-string-to-terminal
     (format "\e]52;c;%s\a"
             (base64-encode-string (encode-coding-string text 'utf-8) t)))
    t))

(defvar +clipboard-copy-timeout 3
  "Seconds a clipboard copy may run before it is treated as stuck and killed.")

(defvar +clipboard--copy-process nil
  "The running clipboard copy, including a copy whose sentinel has yet to run.")

(defvar +clipboard--next-copy nil
  "Latest clipboard text requested while a copy is running.")

(defun +clipboard--start-copy (text)
  (if (not (file-executable-p +clipboard-program))
      (+clipboard--osc52 text)
    (let* ((process-connection-type nil)
           (coding-system-for-write 'utf-8-unix)
           (proc (start-process "clip-copy" nil +clipboard-program "copy")))
      (setq +clipboard--copy-process proc)
      (process-put proc 'clip-started (float-time))
      (set-process-query-on-exit-flag proc nil)
      (set-process-sentinel
       proc
       (lambda (p _event)
         (when (and (eq p +clipboard--copy-process)
                    (memq (process-status p) '(exit signal)))
           (let ((next +clipboard--next-copy))
             (setq +clipboard--copy-process nil
                   +clipboard--next-copy nil)
             (cond (next (+clipboard--start-copy next))
                   ((and (eq (process-status p) 'exit)
                         (= (process-exit-status p) 2))
                    (+clipboard--osc52 text)))))))
      (process-send-string proc text)
      (process-send-eof proc))))

(defun +clipboard--copy-stuck-p ()
  "Non-nil when the running copy has outlived `+clipboard-copy-timeout'."
  (let ((proc +clipboard--copy-process))
    (and proc
         (> (- (float-time) (or (process-get proc 'clip-started) 0))
            +clipboard-copy-timeout))))

(defun +clipboard--abandon-copy ()
  "Kill the running copy and start the waiting one, if any.
A hung helper (e.g. a stalled powershell.exe) must not hold up every later
copy and paste for the rest of the session."
  (let ((proc +clipboard--copy-process)
        (next +clipboard--next-copy))
    ;; Clear first, so the dying process's sentinel does nothing.
    (setq +clipboard--copy-process nil
          +clipboard--next-copy nil)
    (when (process-live-p proc)
      (delete-process proc))
    (when next
      (+clipboard--start-copy next))))

(defun +clipboard/set (text)
  "Put TEXT on the system clipboard asynchronously, newest copy last.
Falls back to OSC 52 when the clip helper reports no backend."
  (when (and text (not (string-empty-p text)))
    (cond ((null +clipboard--copy-process)
           (+clipboard--start-copy text))
          ((+clipboard--copy-stuck-p)
           (setq +clipboard--next-copy text)
           (+clipboard--abandon-copy))
          (t (setq +clipboard--next-copy text)))))

(defun +clipboard--await-copy ()
  "Wait up to `+clipboard-copy-timeout' seconds for our pending copies.
A copy still running after that is killed (the waiting one is started), so
a stuck helper costs one slow paste, not every paste after it."
  (unless (with-timeout (+clipboard-copy-timeout nil)
            (while +clipboard--copy-process
              (accept-process-output nil 0.05))
            t)
    (+clipboard--abandon-copy)))

(defun +clipboard/get ()
  "Return the system clipboard as a string (LF line endings), or nil.
Wait briefly for our own pending copies before reading, then read whatever the
clipboard holds.  Trailing newlines are kept, so a copied block of lines stays
a block of lines."
  (+clipboard--await-copy)
  (when (file-executable-p +clipboard-program)
    (with-temp-buffer
      (let* ((coding-system-for-read 'utf-8-unix)
             (status (call-process +clipboard-program nil (list t nil) nil "paste")))
        (when (and (eq status 0) (> (buffer-size) 0))
          (buffer-string))))))

(defun +clipboard/paste ()
  "Insert the system clipboard at point."
  (interactive)
  (if-let ((clip (+clipboard/get)))
      (insert clip)
    (message "System clipboard is empty or unreachable from this host")))

(defun +clipboard--visible-text (beg end)
  "Text between BEG and END without invisible parts (e.g. folded Magit sections)."
  (let ((pos beg) (parts nil))
    (while (< pos end)
      (let ((next (next-single-char-property-change pos 'invisible nil end)))
        (unless (invisible-p pos)
          (push (buffer-substring-no-properties pos next) parts))
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun +clipboard/copy-region (beg end)
  "Copy the visible text from BEG to END to the kill ring and system clipboard.
For non-Evil use; in Evil visual state C-y runs `+copy-to-system-clipboard'."
  (interactive "r")
  (let ((text (+clipboard--visible-text beg end)))
    (kill-new text)
    (+clipboard/set text)
    (deactivate-mark)
    (message "Copied %d chars to system clipboard" (length text))))

;;; init-core.el ends here
