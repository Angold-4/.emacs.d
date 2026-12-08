;;; orgbrain-notes-test.el --- The OrgBrain Pi session -*- lexical-binding: t -*-
;; Run: emacs -Q --batch -l ert -l test/orgbrain-notes-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(load (expand-file-name "../core/init-orgbrain-notes.el" (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest orgbrain-pi-flags-only-in-the-agent-directory ()
  (let ((+orgbrain-agent-directory "/tmp/orgbrain-agent/"))
    (let ((default-directory "/tmp/orgbrain-agent/"))
      (should (equal (+orgbrain--pi-command '("pi" "--mode" "rpc" "--approve"))
                     '("pi" "--mode" "rpc" "--approve" "--no-context-files" "--no-skills"
                       "--no-prompt-templates" "--tools" "mcp__orgbrain__*"))))
    (let ((default-directory "/tmp/orgbrain-agent"))  ; without the slash too
      (should (member "--no-context-files" (+orgbrain--pi-command '("pi")))))
    (let ((default-directory "/tmp/some-project/"))
      (should (equal (+orgbrain--pi-command '("pi" "--mode" "rpc")) '("pi" "--mode" "rpc"))))))

(ert-deftest orgbrain-open-starts-pilish-in-the-agent-directory ()
  (let ((+orgbrain-agent-directory "/tmp/orgbrain-agent/")
        seen)
    (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
              ((symbol-function 'pilish)
               (lambda (session) (setq seen (list session default-directory (project-current))))))
      (+orgbrain/open))
    (should (equal seen '("orgbrain" "/tmp/orgbrain-agent/" nil)))))

;; Stubs for the Pilish functions the send path uses.
(defvar orgbrain-test--log nil)

;;;; Requests: a fake Pilish. The text is taken at RET and sent with pilish--prepare-and-send.

(defvar orgbrain-test--log nil "What the fake Pilish did, newest first.")
(defvar orgbrain-test--busy nil)
(defvar orgbrain-test--transition nil)
(defvar orgbrain-test--stuck nil "When non-nil, a new session never settles.")

(defmacro orgbrain-test--with-pilish (&rest body)
  (declare (indent 0))
  `(let ((orgbrain-test--log nil) (orgbrain-test--busy nil) (orgbrain-test--transition nil)
         (orgbrain-test--stuck nil) (+orgbrain--queued nil) (+orgbrain--deadline nil)
         (chat (generate-new-buffer " chat")) (input (generate-new-buffer " input")))
     (unwind-protect
         (cl-letf (((symbol-function 'pilish--session-directory) (lambda () "/tmp/orgbrain-agent/"))
                   ((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                   ((symbol-function 'pilish--get-chat-buffer) (lambda () chat))
                   ((symbol-function 'pilish--session-busy-p) (lambda (&optional _) orgbrain-test--busy))
                   ((symbol-function 'pilish-new-session)
                    (lambda () (push 'new-session orgbrain-test--log) (setq orgbrain-test--transition t)
                      (unless orgbrain-test--stuck
                        (run-with-timer 0.1 nil (lambda () (setq orgbrain-test--transition nil))))))
                   ((symbol-function 'pilish--session-transition-active-p) (lambda (&rest _) orgbrain-test--transition))
                   ((symbol-function 'pilish--prepare-and-send)
                    (lambda (text) (push (list 'send text) orgbrain-test--log) (setq orgbrain-test--busy t)))
                   ((symbol-function 'pilish-abort)
                    (lambda () (push 'abort orgbrain-test--log) (setq orgbrain-test--busy nil))))
           (let ((+orgbrain-agent-directory "/tmp/orgbrain-agent/") (+orgbrain-request-seconds 1))
             (when (get-buffer "*OrgBrain unsent*") (kill-buffer "*OrgBrain unsent*"))
             ,@body))
       (when (buffer-live-p chat) (kill-buffer chat)) (kill-buffer input)
       (when (timerp +orgbrain--deadline) (cancel-timer +orgbrain--deadline)))))

(defun orgbrain-test--ret (input text &optional send)
  "RET in INPUT holding TEXT; SEND is Pilish's own send (only slash commands and other sessions use it)."
  (with-current-buffer input
    (erase-buffer) (insert text)
    (+orgbrain--send-fresh (or send (lambda () (error "the input buffer must not be sent"))))))

(defun orgbrain-test--wait (seconds)
  (dotimes (_ (round (* seconds 20))) (accept-process-output nil 0.05)))

(defun orgbrain-test--sent ()
  (nreverse (delq nil (mapcar (lambda (e) (and (consp e) (cadr e))) orgbrain-test--log))))

(ert-deftest orgbrain-each-send-is-a-fresh-session ()
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "note for books/x: A")
    (should (equal orgbrain-test--log '(new-session)))       ; the send waits for the fresh session
    (orgbrain-test--wait 0.4)
    (should (equal (orgbrain-test--sent) '("note for books/x: A")))
    (should (equal (with-current-buffer input (buffer-string)) ""))))

(ert-deftest orgbrain-a-request-is-bounded ()
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "A")
    (orgbrain-test--wait 1.6)
    (should (memq 'abort orgbrain-test--log))))

(ert-deftest orgbrain-other-sessions-and-slash-commands-use-pilish-send ()
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "/new" (lambda () (push 'pilish-send orgbrain-test--log)))
    (should (equal orgbrain-test--log '(pilish-send)))
    (cl-letf (((symbol-function 'pilish--session-directory) (lambda () "/tmp/some-project/")))
      (orgbrain-test--ret input "x" (lambda () (push 'pilish-send orgbrain-test--log))))
    (should (equal orgbrain-test--log '(pilish-send pilish-send)))))

(ert-deftest orgbrain-an-old-deadline-never-stops-a-later-request ()
  (orgbrain-test--with-pilish
    (let ((+orgbrain-request-seconds 0.6))
      (orgbrain-test--ret input "A") (orgbrain-test--wait 0.3) (setq orgbrain-test--busy nil)
      (orgbrain-test--ret input "B") (orgbrain-test--wait 0.5)   ; A's deadline has passed
      (should (equal (orgbrain-test--sent) '("A" "B")))
      (should-not (memq 'abort orgbrain-test--log))
      (orgbrain-test--wait 0.6)                                   ; B's own deadline
      (should (memq 'abort orgbrain-test--log)))))

(ert-deftest orgbrain-a-request-sent-mid-request-is-held-then-runs-fresh ()
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "A") (orgbrain-test--wait 0.3)
    (orgbrain-test--ret input "B") (orgbrain-test--wait 0.2)
    (should (equal (orgbrain-test--sent) '("A")))                ; B held; A keeps its deadline
    (should (timerp +orgbrain--deadline))
    (setq orgbrain-test--busy nil) (orgbrain-test--wait 0.6)
    (should (equal (orgbrain-test--sent) '("A" "B")))
    (should (= 2 (cl-count 'new-session orgbrain-test--log)))))

(ert-deftest orgbrain-ret-twice-stops-the-running-request ()
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "C") (orgbrain-test--wait 0.3)
    (orgbrain-test--ret input "D") (orgbrain-test--ret input "")
    (orgbrain-test--wait 0.6)
    (should (memq 'abort orgbrain-test--log))
    (should (equal (orgbrain-test--sent) '("C" "D")))))

(ert-deftest orgbrain-a-newer-draft-is-never-added-to-a-queued-note ()
  "Review 3: a draft typed after queueing went out with the queued note."
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "note for books/x: A") (orgbrain-test--wait 0.3)
    (orgbrain-test--ret input "note for books/systems: Measure the backlog.")
    (with-current-buffer input (insert "Draft to be edited tomorrow."))
    (setq orgbrain-test--busy nil) (orgbrain-test--wait 0.6)
    (should (equal (car (last (orgbrain-test--sent))) "note for books/systems: Measure the backlog."))
    (should (equal (with-current-buffer input (buffer-string)) "Draft to be edited tomorrow."))))

(ert-deftest orgbrain-a-failed-reset-keeps-the-queued-request ()
  "Review 4: A's session reset timed out while B was queued; B was then neither sent nor kept."
  (orgbrain-test--with-pilish
    (cl-letf (((symbol-function '+orgbrain--after)
               (let ((real (symbol-function '+orgbrain--after)))
                 (lambda (chat seconds test action &optional expired)   ; a session reset (10 s) gives up after 0.3 s here
                   (funcall real chat (if (<= seconds 10) 0.3 seconds) test action expired)))))
      (setq orgbrain-test--stuck t)                                 ; A's session reset will hang
      (orgbrain-test--ret input "note for books/x: A")              ; A: a fresh session that never settles
      (setq orgbrain-test--busy t)
      (orgbrain-test--ret input "note for books/x: B")              ; B: held behind it
      (orgbrain-test--wait 0.5)                                     ; A's reset times out
      (should (equal (with-current-buffer input (buffer-string)) "note for books/x: A"))   ; A kept, alone
      (should (equal (car +orgbrain--queued) "note for books/x: B"))  ; B still held
      (setq orgbrain-test--stuck nil orgbrain-test--transition nil orgbrain-test--busy nil)
      (orgbrain-test--wait 0.6)
      (should (member "note for books/x: B" (orgbrain-test--sent)))  ; B sent when Pilish is idle
      (should (equal (with-current-buffer input (buffer-string)) "note for books/x: A")))))

(ert-deftest orgbrain-closing-the-chat-keeps-the-queued-request ()
  "Review 5: closing the chat cancelled the queue's poll; the queued text was lost."
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "note for books/x: A") (orgbrain-test--wait 0.3)
    (orgbrain-test--ret input "note for books/x: B")
    (kill-buffer chat)
    (orgbrain-test--wait 0.3)
    (should-not +orgbrain--queued)
    (should (equal (with-current-buffer input (buffer-string)) "note for books/x: B"))))

(ert-deftest orgbrain-the-text-is-sent-as-typed ()
  "Review 5: RET trimmed the text before the service could judge it."
  (orgbrain-test--with-pilish
    (orgbrain-test--ret input "  note for books/x: A  \n")
    (orgbrain-test--wait 0.4)
    (should (equal (orgbrain-test--sent) '("  note for books/x: A  \n")))))

(defvar pilish--input-buffer)

(ert-deftest orgbrain-a-refused-prompt-never-joins-a-newer-draft ()
  "Review 6: Pilish's prompt-failure recovery put the failed note before the newer draft,
so the next RET sent both."
  (orgbrain-test--with-pilish
    (let ((pilish--input-buffer input))
      (with-current-buffer input (insert "a newer draft"))
      (+orgbrain--restore-input (lambda (&rest _) (error "Pilish's restore must not run")) "note for books/x: A")
      (should (equal (with-current-buffer input (buffer-string)) "a newer draft"))
      (should (equal (with-current-buffer "*OrgBrain unsent*" (buffer-string)) "note for books/x: A"))
      (cl-letf (((symbol-function 'pilish--session-directory) (lambda () "/tmp/some-project/")))
        (let (restored)
          (+orgbrain--restore-input (lambda (text &rest _) (setq restored text)) "elsewhere")
          (should (equal restored "elsewhere")))))))

(ert-deftest orgbrain-failed-text-never-joins-a-newer-draft ()
  (orgbrain-test--with-pilish
    (with-current-buffer input (insert "a newer draft"))
    (+orgbrain--give-back input "note for books/x: unsent")
    (should (equal (with-current-buffer input (buffer-string)) "a newer draft"))
    (should (equal (with-current-buffer "*OrgBrain unsent*" (buffer-string)) "note for books/x: unsent"))))

;;; orgbrain-notes-test.el ends here
