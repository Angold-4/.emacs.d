;;; orgbrain-notes-test.el --- The OrgBrain Pi session -*- lexical-binding: t -*-

(require 'ert)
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

(defmacro orgbrain-test--with-pilish (busy &rest body)
  (declare (indent 1))
  `(let ((orgbrain-test--log nil)
         (transition nil)
         (chat (generate-new-buffer " chat")))
     (unwind-protect
         (cl-letf (((symbol-function 'pilish--session-directory) (lambda () "/tmp/orgbrain-agent/"))
                   ((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                   ((symbol-function 'pilish--get-chat-buffer) (lambda () chat))
                   ((symbol-function 'pilish--session-busy-p) (lambda (&optional _) ,busy))
                   ((symbol-function 'pilish-new-session)
                    (lambda () (push 'new-session orgbrain-test--log) (setq transition t)
                      (run-with-timer 0.2 nil (lambda () (setq transition nil)))))
                   ((symbol-function 'pilish--session-transition-active-p) (lambda () transition))
                   ((symbol-function 'pilish-abort) (lambda () (push 'abort orgbrain-test--log))))
           (let ((+orgbrain-agent-directory "/tmp/orgbrain-agent/"))
             ,@body))
       (kill-buffer chat))))

(ert-deftest orgbrain-each-send-is-a-fresh-session ()
  (orgbrain-test--with-pilish nil
    (+orgbrain--send-fresh (lambda () (push 'send orgbrain-test--log)))
    (should (equal orgbrain-test--log '(new-session)))       ; the send waits for the fresh session
    (let ((deadline (+ (float-time) 3)))
      (while (and (< (float-time) deadline) (not (memq 'send orgbrain-test--log)))
        (accept-process-output nil 0.05)))
    (should (equal orgbrain-test--log '(send new-session)))))

(ert-deftest orgbrain-a-busy-session-just-sends ()
  (orgbrain-test--with-pilish t
    (+orgbrain--send-fresh (lambda () (push 'send orgbrain-test--log)))
    (should (equal orgbrain-test--log '(send)))))             ; RET while busy: Pilish's interrupt, unchanged

(ert-deftest orgbrain-a-request-is-bounded ()
  (orgbrain-test--with-pilish nil
    (let ((+orgbrain-request-seconds 0.3) (busy t))
      (cl-letf (((symbol-function 'pilish--session-busy-p) (lambda (&optional _) (and (memq 'send orgbrain-test--log) busy))))
        (+orgbrain--send-fresh (lambda () (push 'send orgbrain-test--log)))
        (let ((deadline (+ (float-time) 3)))
          (while (and (< (float-time) deadline) (not (memq 'abort orgbrain-test--log)))
            (accept-process-output nil 0.05)))
        (should (equal orgbrain-test--log '(abort send new-session)))))))

(ert-deftest orgbrain-other-sessions-are-untouched ()
  (orgbrain-test--with-pilish nil
    (cl-letf (((symbol-function 'pilish--session-directory) (lambda () "/tmp/some-project/")))
      (+orgbrain--send-fresh (lambda () (push 'send orgbrain-test--log)))
      (should (equal orgbrain-test--log '(send))))))

;;; orgbrain-notes-test.el ends here
