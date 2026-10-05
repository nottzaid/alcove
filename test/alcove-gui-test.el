;;; alcove-gui-test.el --- Popup frames, on a real display  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Batch Emacs has no frames to show, so these tests need a graphical
;; Emacs.  `make gui' runs them on a virtual X display.

;;; Code:

(require 'alcove-test)

(defun alcove-gui--wait-visible (frame visible)
  "Wait until FRAME's visibility is VISIBLE."
  (alcove-test--wait (lambda () (eq (eq (frame-visible-p frame) t) visible))
                    (if visible "the frame to show" "the frame to hide") 5))

(ert-deftest alcove-gui-frame-hides-and-comes-back ()
  "A popup frame hides without being deleted, and comes back as it was."
  (skip-unless (display-graphic-p))
  (alcove-test--with-agent (opencode "opencode-session")
    (let* ((popup (alcove-test--open dir))
           (frame (alcove-frame-of popup)))
      (should (frame-live-p frame))
      (should (eq (selected-frame) frame))
      (should (equal (frame-parameter frame 'name)
                     (format "alcove · %s" (file-name-nondirectory dir))))
      (with-current-buffer popup (insert "half a prompt"))
      (with-current-buffer popup (alcove-dismiss))
      (alcove-gui--wait-visible frame nil)
      (with-temp-buffer (alcove-toggle))
      (alcove-gui--wait-visible frame t)
      (should (eq (alcove-frame-of popup) frame))
      (should (equal (with-current-buffer popup (alcove--prompt-text)) "half a prompt"))
      (kill-buffer popup)
      (should-not (frame-live-p frame)))))

(ert-deftest alcove-gui-permission-brings-a-hidden-popup-back ()
  "Sending with :wq hides the popup; a permission request shows it again."
  (skip-unless (display-graphic-p))
  (alcove-test--with-agent (opencode "opencode-session")
    (let* ((popup (alcove-test--open dir))
           (frame (alcove-frame-of popup)))
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (goto-char (point-max))
      (insert (nth 1 alcove-test--prompts))
      (alcove-send-and-dismiss)
      (alcove-gui--wait-visible frame nil)
      (with-current-buffer popup (alcove-test--request))
      (alcove-gui--wait-visible frame t)
      (with-current-buffer popup
        ;; The cursor waits on the first option; RET chooses it.
        (should (equal (plist-get (get-text-property (window-point (frame-root-window frame))
                                                     'alcove-option)
                                  :name)
                       "Allow once"))
        (with-selected-window (frame-root-window frame)
          (execute-kbd-macro (kbd "RET")))
        (should-not (alcove-turn-requests alcove--turn))
        (alcove-test--finish)))))

(ert-deftest alcove-gui-prompt-bar-is-unbroken ()
  "In a popup frame the prompt bar is drawn in the fringe.
A fringe bitmap fills each line to its full height, so the bar runs
unbroken even past keycaps or symbols from taller fonts."
  (skip-unless (display-graphic-p))
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (should (> (or (car (window-fringes)) 0) 0))
      (let ((bar (overlay-get alcove--prompt-overlay 'line-prefix)))
        (should (equal (get-text-property 0 'display bar)
                       '(left-fringe alcove-bar alcove-prompt-bar-fringe))))
      ;; The hint's second line carries its own piece of the bar.
      (should (string-search "alcove-bar" (format "%S" (overlay-get alcove--placeholder
                                                                   'after-string))))))
  ;; Without a fringe, a thin stretch of colour; on a terminal, a glyph.
  (let ((alcove-display 'window))
    (should (equal (get-text-property 0 'display (alcove--prompt-bar)) '(space :width 0.25))))
  (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
    (should (string-prefix-p (alcove-turn-glyph 'bar)
                             (substring-no-properties (alcove--prompt-bar))))))

(ert-deftest alcove-gui-list-takes-the-popup-window ()
  "A list of choices shows in the popup's own frame, answers real keys,
and gives the frame back to the popup as it was."
  (skip-unless (display-graphic-p))
  (alcove-test--with-agent (opencode "opencode-session")
    (let* ((popup (alcove-test--open dir))
           (frame (alcove-frame-of popup))
           (frames (length (frame-list)))
           chosen)
      (with-current-buffer popup (insert "half a prompt"))
      (with-current-buffer popup
        (alcove--choose "Mode" '(("Build" build) ("Plan" plan "Read only")) :current 'build
                       :then (lambda (value) (setq chosen value))))
      (should (= (length (frame-list)) frames))
      (should (eq (window-buffer (frame-root-window frame)) (alcove-test--list)))
      (with-selected-window (frame-root-window frame)
        (execute-kbd-macro (kbd "C-n RET")))
      (should (eq chosen 'plan))
      (should (eq (window-buffer (frame-root-window frame)) popup))
      (should (equal (with-current-buffer popup (alcove--prompt-text)) "half a prompt")))))

(ert-deftest alcove-gui-resume-moves-the-popup-that-has-the-session ()
  "When another popup has the chosen session open, it moves into this
popup's frame, its own frame goes, and no second frame stays up."
  (skip-unless (display-graphic-p))
  (let* ((dir (alcove-test--project))
         (alcove-agents (list (alcove-test--fake 'claude "claude-load" dir)))
         (alcove-default-agent 'claude)
         (alcove-notify nil)
         (alcove--connections nil)
         (alcove--last-agent nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (let* ((here (let ((default-directory (file-name-as-directory dir)))
                       (alcove)
                       (current-buffer)))
               (frame (alcove-frame-of here))
               (other (alcove--create 'claude dir)))
          (alcove-test--wait (lambda () (with-current-buffer here
                                         (memq alcove--state '(failed ready))))
                            "the popup")
          (alcove--show other)
          (let ((other-frame (alcove-frame-of other)))
            (alcove--show here)
            (alcove-test--resume-into here other)
            (should-not (frame-live-p other-frame)))
          (should-not (buffer-live-p here))
          (should (eq (alcove-frame-of other) frame))
          (should (eq (window-buffer (frame-root-window frame)) other))
          (should (eq (selected-frame) frame)))
      (dolist (buffer (alcove--popups)) (kill-buffer buffer))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory dir t))))

(defun alcove-gui-run ()
  "Run these tests, print the results and exit with their status."
  (let ((stats (ert-run-tests-batch "\\`alcove-gui-")))
    (with-current-buffer "*Messages*"
      (princ (buffer-string) #'external-debugging-output))
    (kill-emacs (if (zerop (ert-stats-completed-unexpected stats)) 0 1))))

(provide 'alcove-gui-test)
;;; alcove-gui-test.el ends here
