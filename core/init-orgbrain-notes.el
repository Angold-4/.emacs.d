;;; init-orgbrain-notes.el --- OrgBrain: a Pi session with Qwen on Vienna -*- lexical-binding: t -*-

;; Copyright (C) 2026 Ango Wang

;;; Commentary:
;;
;; `C-c C-p o' (Pi's menu) opens the OrgBrain session: an ordinary Pilish
;; session, the same chat and input as `:pi', whose Pi runs on Vienna (over
;; TRAMP and Tailscale SSH) in the directory scripts/notes/agent of the orgbrain
;; repository.  That directory's .pi/ makes it Qwen on Vienna with the OrgBrain
;; tools only (topics, search, add_note, undo, create_topic), and a system
;; prompt (.pi/SYSTEM.md).  Each request is its own fresh session, bounded
;; by `+orgbrain-request-seconds':
;;
;;   note for books/thinking-in-systems: a stock is the memory of changing flows
;;   what did I note about delays?
;;   create topic books: Antifragile
;;   undo books/thinking-in-systems 48f279e2ea3a50fc
;;
;; Views and Overleaf come from the page at orgbrain.weids.dev, not from here.
;;
;; Nothing here decides anything.  On Vienna, a gate (.pi/extensions/gate.ts)
;; blocks any tool call whose arguments are not in your message word for word,
;; and the notes service checks the rest.  Your own Pi sessions reach the same
;; tools through ~/.pi/agent/mcp.json (docs/28-notes.md in Angold-4/orgbrain).

;;; Code:

(require 'cl-lib)

(defcustom +orgbrain-agent-directory
  "/ssh:awang@vienna.tail9e210f.ts.net:/home/awang/.orgbrain-agent/"
  "Where the OrgBrain Pi session runs: on Vienna, ~/.orgbrain-agent links to the
agent directory of the deployed orgbrain checkout (scripts/notes/agent/install.sh)."
  :type 'directory :group 'tools)

(defconst +orgbrain-pi-args
  '("--no-context-files" "--no-skills" "--no-prompt-templates" "--tools" "mcp__orgbrain__*")
  "Pi flags for the OrgBrain session: none of the coding setup, only the OrgBrain tools.")

(defcustom +orgbrain-request-seconds 90
  "Longest one OrgBrain request may run; then it is aborted."
  :type 'integer :group 'tools)

(defun +orgbrain--agent-directory-p (directory)
  (string= (file-name-as-directory (expand-file-name directory))
           (file-name-as-directory (expand-file-name +orgbrain-agent-directory))))

(defun +orgbrain--pi-command (command)
  "Add `+orgbrain-pi-args' to Pi's COMMAND when it starts in the agent directory.
Pilish binds `default-directory' to the session directory when it starts or
reloads Pi, so this holds for both."
  (if (+orgbrain--agent-directory-p default-directory)
      (append command +orgbrain-pi-args)
    command))

(with-eval-after-load 'pilish-core
  (advice-add 'pilish--pi-command :filter-return #'+orgbrain--pi-command))

(defun +orgbrain--session-p ()
  (and (derived-mode-p 'pilish-chat-mode 'pilish-input-mode)
       (+orgbrain--agent-directory-p (pilish--session-directory))))

(defun +orgbrain--after (chat seconds test action)
  "Run ACTION once TEST is true in CHAT, polling for at most SECONDS."
  (let ((deadline (+ (float-time) seconds)) timer)
    (setq timer (run-with-timer
                 0.1 0.1
                 (lambda ()
                   (cond ((not (buffer-live-p chat)) (cancel-timer timer))
                         ((with-current-buffer chat (funcall test)) (cancel-timer timer) (funcall action))
                         ((> (float-time) deadline) (cancel-timer timer))))))))

(defvar +orgbrain--deadline nil
  "The timer bounding the one OrgBrain request in flight, or nil.
A new request or an interrupt cancels it, so it never stops a later request.")

(defun +orgbrain--cancel-deadline ()
  (when (timerp +orgbrain--deadline) (cancel-timer +orgbrain--deadline))
  (setq +orgbrain--deadline nil))

(defun +orgbrain--send-fresh (send &rest args)
  "In the OrgBrain session: start a fresh session, then SEND, then bound the request.
Elsewhere, or while a request runs (a second RET interrupts it), just SEND."
  (let ((chat (and (+orgbrain--session-p) (pilish--get-chat-buffer)))
        (input (current-buffer)))
    (cond
     ((null chat) (apply send args))
     ((pilish--session-busy-p chat)
      (+orgbrain--cancel-deadline)      ; the interrupt ends the request it bounded
      (apply send args))
     (t
      (+orgbrain--cancel-deadline)
      (pilish-new-session)
      (+orgbrain--after
       chat 10 (lambda () (not (pilish--session-transition-active-p)))
       (lambda ()
         (with-current-buffer input (apply send args))
         (let (timer)
           (setq timer
                 (run-with-timer
                  +orgbrain-request-seconds nil
                  (lambda ()
                    ;; only this request's own timer acts: a later one has replaced it
                    (when (eq timer +orgbrain--deadline)
                      (setq +orgbrain--deadline nil)
                      (when (and (buffer-live-p chat) (pilish--session-busy-p chat))
                        (with-current-buffer chat (pilish-abort))
                        (message "OrgBrain: no answer within %d s; stopped" +orgbrain-request-seconds))))))
           (setq +orgbrain--deadline timer))))))))

(with-eval-after-load 'init-pilish
  (advice-add '+pilish/send-or-interrupt :around #'+orgbrain--send-fresh))

(defun +orgbrain/open ()
  "Open the OrgBrain session: Pilish's UI, Qwen and the notes tools on Vienna."
  (interactive)
  (require 'pilish)
  (with-temp-buffer
    (setq default-directory +orgbrain-agent-directory)
    (cl-letf (((symbol-function 'project-current) #'ignore))
      (pilish "orgbrain"))))

(with-eval-after-load 'pilish-menu
  (ignore-errors
    (transient-append-suffix 'pilish-menu "y" '("o" "OrgBrain (Qwen on Vienna)" +orgbrain/open))))

(provide 'init-orgbrain-notes)
;;; init-orgbrain-notes.el ends here
