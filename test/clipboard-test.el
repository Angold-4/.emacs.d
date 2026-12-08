;;; clipboard-test.el --- System clipboard (C-y / C-v) tests -*- lexical-binding: t -*-

;;; Commentary:
;; Covers the two-clipboard model: y/p use the Emacs kill ring, visual C-y
;; copies to the system clipboard, C-v pastes from it.  The system clipboard
;; is a fake `scripts/clip' backed by a temp file, so the suite is hermetic.
;;
;; Run:
;;   emacs -Q --batch -l test/clipboard-test.el -f ert-run-tests-batch-and-exit
;; Evil is loaded from straight's build dir (EMACS_STRAIGHT_BUILD overrides).

;;; Code:

(require 'ert)
(require 'cl-lib)

(defconst clipboard-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(let ((build (or (getenv "EMACS_STRAIGHT_BUILD")
                 (expand-file-name "straight/build" clipboard-test--root)
                 )))
  (unless (file-directory-p (expand-file-name "evil" build))
    (setq build (expand-file-name "~/.emacs.d/straight/build")))
  (dolist (pkg '("evil" "goto-chg"))
    (add-to-list 'load-path (expand-file-name pkg build))))

(setq evil-want-keybinding nil)
(require 'evil)
(evil-mode 1)

(defun clipboard-test--eval-section (file from to)
  "Evaluate FILE (relative to the repo) from regexp FROM up to regexp TO."
  (with-temp-buffer
    (setq lexical-binding t)            ; as the real files' cookies say
    (insert-file-contents (expand-file-name file clipboard-test--root))
    (goto-char (point-min))
    (re-search-forward from)
    (beginning-of-line)
    (let ((start (point)))
      (re-search-forward to)
      (beginning-of-line)
      (eval-region start (point)))))

;; The real code under test.
(let ((user-emacs-directory clipboard-test--root))
  (clipboard-test--eval-section "core/init-core.el"
                                "^;; Clipboard integration" "^;;; init-core.el ends here")
  (clipboard-test--eval-section "core/init-evil.el"
                                "^;; System clipboard: C-y copies" "^;; Evil Collection"))

;;;; Fake system clipboard

(defvar clipboard-test--store (make-temp-file "clip-store"))

(defvar clipboard-test--fake
  (let ((f (make-temp-file "fake-clip")))
    (with-temp-file f
      (insert "#!/bin/sh\n"
              "[ -n \"$FAKE_CLIP_NONE\" ] && exit 2\n"
              "case \"$1\" in\n"
              "  copy)\n"
              "    if [ -n \"$FAKE_CLIP_DELAY\" ]; then sleep \"$FAKE_CLIP_DELAY\"; fi\n"
              ;; Swap the store in whole, as a real clipboard is set: a
              ;; paste during a copy sees the old text, never an empty file.
              "    cat > \"$FAKE_CLIP_STORE.$$\" && mv \"$FAKE_CLIP_STORE.$$\" \"$FAKE_CLIP_STORE\" ;;\n"
              "  paste) cat \"$FAKE_CLIP_STORE\" ;;\n"
              "esac\n"))
    (set-file-modes f #o755)
    f))

(setenv "FAKE_CLIP_STORE" clipboard-test--store)
(setq +clipboard-program clipboard-test--fake)

(defun clipboard-test--system ()
  "Contents of the fake system clipboard, after pending copies finish."
  (let ((deadline (+ (float-time) 3)))
    (while (and (process-list) (< (float-time) deadline))
      (accept-process-output nil 0.05)))
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents clipboard-test--store))
    (buffer-string)))

(defun clipboard-test--set-system (text)
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file clipboard-test--store (insert text))))

(defmacro clipboard-test--in-buffer (content &rest body)
  "Run BODY in an Evil normal-state buffer holding CONTENT, point at bob."
  (declare (indent 1))
  `(let ((kill-ring nil) (kill-ring-yank-pointer nil))
     (clipboard-test--set-system "")
     (with-current-buffer (get-buffer-create "*clipboard-test*")
       (switch-to-buffer (current-buffer))
       (erase-buffer)
       (fundamental-mode)
       (evil-local-mode 1)
       (insert ,content)
       (goto-char (point-min))
       (evil-normal-state)
       ,@body)))

(defconst clipboard-test--lines "line1\nline2\nline3\nline4\nline5\n")

;;;; Copy (visual C-y)

(ert-deftest clipboard-copy-visual-line-downward ()
  (clipboard-test--in-buffer clipboard-test--lines
    (execute-kbd-macro (kbd "j V j j C-y"))
    (should (equal (clipboard-test--system) "line2\nline3\nline4\n"))
    (should (equal (substring-no-properties (car kill-ring)) "line2\nline3\nline4\n"))))

(ert-deftest clipboard-copy-visual-line-upward-keeps-last-line ()
  "Selecting upward must not drop the line the selection started on."
  (clipboard-test--in-buffer clipboard-test--lines
    (execute-kbd-macro (kbd "3j V k k C-y"))
    (should (equal (clipboard-test--system) "line2\nline3\nline4\n"))))

(ert-deftest clipboard-copy-visual-line-last-line-of-buffer ()
  "The final buffer line has no newline; a line copy still ends in one."
  (clipboard-test--in-buffer "aaa\nbbb"
    (execute-kbd-macro (kbd "V j C-y"))
    (should (equal (clipboard-test--system) "aaa\nbbb\n"))))

(ert-deftest clipboard-copy-visual-char-both-directions ()
  "Character selections include the character under the cursor."
  (clipboard-test--in-buffer clipboard-test--lines
    (execute-kbd-macro (kbd "2j l v j l C-y"))
    (should (equal (clipboard-test--system) "ine3\nlin")))
  (clipboard-test--in-buffer clipboard-test--lines
    (execute-kbd-macro (kbd "3j l l v k k C-y"))
    (should (equal (clipboard-test--system) "ne2\nline3\nlin"))))

(ert-deftest clipboard-copy-visual-block ()
  (clipboard-test--in-buffer clipboard-test--lines
    (execute-kbd-macro (kbd "C-q j l C-y"))
    (should (equal (clipboard-test--system) "li\nli"))))

(ert-deftest clipboard-copy-unicode ()
  (clipboard-test--in-buffer "naïve — 中文 😀\n"
    (execute-kbd-macro (kbd "V C-y"))
    (should (equal (clipboard-test--system) "naïve — 中文 😀\n"))))

(ert-deftest clipboard-copy-skips-invisible-text ()
  (clipboard-test--in-buffer "shown\nHIDDEN\nshown2\n"
    (put-text-property 7 14 'invisible t)
    (execute-kbd-macro (kbd "V j j C-y"))
    (should (equal (clipboard-test--system) "shown\nshown2\n"))))

(ert-deftest clipboard-copied-lines-paste-back-as-lines ()
  "C-y also fills the kill ring, and p pastes it with its line shape."
  (clipboard-test--in-buffer clipboard-test--lines
    (execute-kbd-macro (kbd "V j C-y 4 j p"))
    (should (equal (buffer-string)
                   "line1\nline2\nline3\nline4\nline5\nline1\nline2\n"))))

;;;; Paste (C-v)

(ert-deftest clipboard-paste-normal-lines-go-below ()
  "Clipboard text ending in a newline pastes as whole lines, like \"+p."
  (clipboard-test--in-buffer "one\ntwo\n"
    (clipboard-test--set-system "A\nB\n")
    (execute-kbd-macro (kbd "l C-v"))
    (should (equal (buffer-string) "one\nA\nB\ntwo\n"))))

(ert-deftest clipboard-paste-normal-chars-go-after-cursor ()
  (clipboard-test--in-buffer "one\n"
    (clipboard-test--set-system "XY")
    (execute-kbd-macro (kbd "C-v"))
    (should (equal (buffer-string) "oXYne\n"))))

(ert-deftest clipboard-paste-insert-state ()
  (clipboard-test--in-buffer "ab\n"
    (clipboard-test--set-system "中\nx")
    (execute-kbd-macro (kbd "a C-v"))
    (should (equal (buffer-string) "a中\nxb\n"))))

(ert-deftest clipboard-paste-visual-replaces-selection ()
  (clipboard-test--in-buffer "keep REPLACE keep\n"
    (clipboard-test--set-system "new")
    (execute-kbd-macro (kbd "w v e C-v"))
    (should (equal (buffer-string) "keep new keep\n"))))

(ert-deftest clipboard-paste-leaves-kill-ring-alone ()
  "C-v must not push the system clipboard into the kill ring."
  (clipboard-test--in-buffer "one\n"
    (kill-new "from-emacs")
    (clipboard-test--set-system "from-system")
    (execute-kbd-macro (kbd "C-v"))
    (should (equal (car kill-ring) "from-emacs"))
    (should (= (length kill-ring) 1))))

;;;; The kill ring stays separate

(ert-deftest clipboard-plain-yank-does-not-touch-system ()
  (clipboard-test--in-buffer clipboard-test--lines
    (clipboard-test--set-system "untouched")
    (execute-kbd-macro (kbd "y y j d d"))
    (should (equal (clipboard-test--system) "untouched"))))

(ert-deftest clipboard-p-pastes-kill-ring-not-system ()
  (clipboard-test--in-buffer "one\n"
    (clipboard-test--set-system "SYSTEM\n")
    (execute-kbd-macro (kbd "y y p"))
    (should (equal (buffer-string) "one\none\n"))))

(ert-deftest clipboard-interprogram-hooks-are-off ()
  (should-not interprogram-paste-function)
  (should-not interprogram-cut-function)
  (should-not select-enable-clipboard))

(ert-deftest clipboard-paste-waits-for-a-pending-copy ()
  (clipboard-test--set-system "previous")
  (let ((process-environment (cons "FAKE_CLIP_DELAY=0.2" process-environment)))
    (+clipboard/set "fresh\n"))
  (should (equal (+clipboard/get) "fresh\n")))

(ert-deftest clipboard-an-older-copy-cannot-overwrite-a-newer-one ()
  (let ((process-environment (cons "FAKE_CLIP_DELAY=0.2" process-environment)))
    (+clipboard/set "older"))
  (+clipboard/set "newer")
  (should (equal (clipboard-test--system) "newer")))

;; A copy that never finishes (e.g. powershell.exe stalls) must not hold up
;; later copies and pastes.
(ert-deftest clipboard-a-hung-copy-does-not-block-paste ()
  (clipboard-test--set-system "old")
  (let ((+clipboard-copy-timeout 0.3))
    (let ((process-environment (cons "FAKE_CLIP_DELAY=10" process-environment)))
      (+clipboard/set "hung"))
    (+clipboard/set "later")
    (let ((start (float-time)))
      (should (+clipboard/get))           ; reads, instead of reporting empty
      (should (< (- (float-time) start) 2)))
    (should (equal (clipboard-test--system) "later"))
    (should-not +clipboard--copy-process)
    (should-not +clipboard--next-copy)))

(ert-deftest clipboard-a-new-copy-replaces-a-hung-one ()
  (clipboard-test--set-system "old")
  (let ((+clipboard-copy-timeout 0.3))
    (let ((process-environment (cons "FAKE_CLIP_DELAY=10" process-environment)))
      (+clipboard/set "hung"))
    (sleep-for 0.4)
    (+clipboard/set "later")
    (should (equal (clipboard-test--system) "later"))
    (should-not +clipboard--copy-process)))

;;;; No backend

(ert-deftest clipboard-no-backend-paste-is-graceful ()
  (clipboard-test--in-buffer "one\n"
    (let ((process-environment (cons "FAKE_CLIP_NONE=1" process-environment)))
      (execute-kbd-macro (kbd "C-v"))
      (should (equal (buffer-string) "one\n")))))

(ert-deftest clipboard-no-backend-copy-falls-back-to-osc52 ()
  (let ((sent nil))
    (cl-letf (((symbol-function 'send-string-to-terminal)
               (lambda (s &rest _) (setq sent s)))
              ((symbol-function 'display-graphic-p) #'ignore))
      (let ((process-environment (cons "FAKE_CLIP_NONE=1" process-environment)))
        (+clipboard/set "hi 中")
        (let ((deadline (+ (float-time) 3)))
          (while (and (not sent) (< (float-time) deadline))
            (accept-process-output nil 0.05)))))
    (should (equal sent (format "\e]52;c;%s\a"
                                (base64-encode-string
                                 (encode-coding-string "hi 中" 'utf-8) t))))))

;;; clipboard-test.el ends here
