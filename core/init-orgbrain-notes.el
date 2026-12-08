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

;;;; One request at a time, each a fresh session with its own deadline

(defun +orgbrain--after (chat seconds test action &optional expired)
  "Run ACTION once TEST is true in CHAT, polling for at most SECONDS; else run EXPIRED.
EXPIRED, the request's own recovery, also runs if CHAT is closed meanwhile."
  (let ((deadline (+ (float-time) seconds)) timer)
    (setq timer (run-with-timer
                 0.1 0.1
                 (lambda ()
                   (cond ((not (buffer-live-p chat)) (cancel-timer timer) (when expired (funcall expired)))
                         ((with-current-buffer chat (funcall test)) (cancel-timer timer) (funcall action))
                         ((> (float-time) deadline) (cancel-timer timer) (when expired (funcall expired)))))))))

(defvar +orgbrain--deadline nil
  "The timer bounding the one OrgBrain request in flight, or nil.
A new request or a stop replaces or cancels it; a timer acts only while it is
this one, so it never stops a later request.")

(defvar +orgbrain--queued nil
  "(TEXT . TIME): a request sent while another ran, held until that one ends.")

(defconst +orgbrain-stop-window 2.0
  "Seconds after queueing in which RET again stops the running request.")

(defun +orgbrain--cancel-deadline ()
  (when (timerp +orgbrain--deadline) (cancel-timer +orgbrain--deadline))
  (setq +orgbrain--deadline nil))

(defun +orgbrain--fresh (chat input text)
  "Start a fresh session in CHAT and send TEXT, the bytes taken at RET, then bound it.
TEXT goes straight to the chat, never back through INPUT, so what the owner
types meanwhile stays in INPUT as a draft and is never added to it."
  (+orgbrain--cancel-deadline)
  (with-current-buffer input (pilish-new-session))
  (+orgbrain--after
   chat 10 (lambda () (not (pilish--session-transition-active-p)))
   (lambda ()
     (with-current-buffer chat (pilish--prepare-and-send text))
     (let (timer)
       (setq timer
             (run-with-timer
              +orgbrain-request-seconds nil
              (lambda ()
                (when (eq timer +orgbrain--deadline)
                  (setq +orgbrain--deadline nil)
                  (when (and (buffer-live-p chat) (pilish--session-busy-p chat))
                    (with-current-buffer chat (pilish-abort))
                    (message "OrgBrain: no answer within %s s; stopped" +orgbrain-request-seconds))))))
       (setq +orgbrain--deadline timer)))
   (lambda () (+orgbrain--give-back input text))))

(defun +orgbrain--run-queued (chat input entry)
  "Run ENTRY, the held request, as a fresh request of its own, if it is still the one held."
  (when (eq +orgbrain--queued entry)
    (setq +orgbrain--queued nil)
    (+orgbrain--fresh chat input (car entry))))

(defun +orgbrain--give-back (input text)
  "Keep TEXT, a request that could not be sent, without touching any other request.
It goes back to INPUT when INPUT is empty; else to the buffer *OrgBrain unsent*,
so it is never joined to a newer draft (sending that would send both)."
  (let ((back (and (buffer-live-p input)
                   (string-empty-p (string-trim (with-current-buffer input (buffer-string)))))))
    (if back
        (with-current-buffer input (insert text))
      (with-current-buffer (get-buffer-create "*OrgBrain unsent*")
        (goto-char (point-max))
        (insert (if (bobp) "" "\n\n") text)))
    (message "OrgBrain: a request could not be sent; its text is %s"
             (if back "back in the input" "in *OrgBrain unsent*"))))

(defun +orgbrain--send-fresh (send &rest args)
  "In the OrgBrain session every request is a fresh session with its own deadline.
The text is taken at RET and sent as it was then. While one request runs, RET
holds the next (it runs, fresh and bounded, when this one ends), and RET again
within `+orgbrain-stop-window' stops the running one. Slash commands, and
everything outside the OrgBrain session, go through SEND as usual."
  (let* ((chat (and (+orgbrain--session-p) (pilish--get-chat-buffer)))
         (input (current-buffer))
         (text (buffer-string))              ; sent byte for byte: the service judges it
         (words (string-trim text)))
    (cond
     ((or (null chat) (string-prefix-p "/" words)) (apply send args))
     ((and (pilish--session-busy-p chat) +orgbrain--queued
           (<= (- (float-time) (cdr +orgbrain--queued)) +orgbrain-stop-window))
      ;; RET again: stop the running request (its deadline with it); the held one runs next
      (+orgbrain--cancel-deadline)
      (with-current-buffer chat (pilish-abort))
      (message "OrgBrain: stopping; your request runs next"))
     ((string-empty-p words) nil)
     ((not (pilish--session-busy-p chat))
      (erase-buffer)
      (+orgbrain--fresh chat input text))
     (+orgbrain--queued
      (message "OrgBrain: one request is already waiting; send this one after it"))
     (t
      (let ((entry (cons text (float-time))))   ; this request's own: only its callbacks act on it
        (setq +orgbrain--queued entry)
        (erase-buffer)
        (message "OrgBrain: queued; it runs as a fresh request when this one ends (RET again to stop this one)")
        (+orgbrain--after
         chat (+ +orgbrain-request-seconds 30) (lambda () (not (pilish--session-busy-p chat)))
         (lambda () (+orgbrain--run-queued chat input entry))
         (lambda ()
           (when (eq +orgbrain--queued entry)
             (setq +orgbrain--queued nil)
             (+orgbrain--give-back input text)))))))))

(defun +orgbrain--restore-input (restore text &optional prompt-image)
  "In the OrgBrain session, a prompt Pi refused goes back as `+orgbrain--give-back' puts it:
to an empty input, else to *OrgBrain unsent*, never joined to a newer draft.
Elsewhere, and with an image, RESTORE as Pilish does."
  (if (and (not prompt-image) (boundp 'pilish--input-buffer) (buffer-live-p pilish--input-buffer)
           (+orgbrain--agent-directory-p (pilish--session-directory)))
      (+orgbrain--give-back pilish--input-buffer text)
    (funcall restore text prompt-image)))

(with-eval-after-load 'init-pilish
  (advice-add '+pilish/send-or-interrupt :around #'+orgbrain--send-fresh))
(with-eval-after-load 'pilish-ui
  (advice-add 'pilish--restore-input-text :around #'+orgbrain--restore-input))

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
