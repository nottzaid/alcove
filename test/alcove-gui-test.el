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
        (alcove-answer "o")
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

(defun alcove-gui--type (&rest events)
  "Type EVENTS once the next prompt is waiting."
  (run-at-time 0.3 nil (lambda () (setq unread-command-events events))))

(ert-deftest alcove-gui-menu-answers-with-one-key ()
  "A menu lists every choice and returns the one whose key is pressed.
Once answered, it leaves nothing in the echo area or in *Messages*."
  (skip-unless (display-graphic-p))
  (let (shown)
    (run-at-time 0.3 nil (lambda ()
                           (setq shown (with-current-buffer (window-buffer (minibuffer-window))
                                         (buffer-string)))
                           (setq unread-command-events (list ?p))))
    (should (eq (alcove--menu "Mode" '(("Build" build) ("Plan" plan "Read only")) 'build)
                'plan))
    (should (string-search "Plan" shown))
    (should (string-search "Read only" shown))
    (should-not (current-message))
    (should-not (with-current-buffer (messages-buffer) (string-search "press a key" (buffer-string))))))

(ert-deftest alcove-gui-completion-shows-the-list-and-ignores-case ()
  "Long lists show at once in the popup, match any case, and default on RET."
  (skip-unless (display-graphic-p))
  (let ((models (mapcar (lambda (name) (list name (downcase name) nil))
                        '("OpenCode Zen/Big Pickle" "OpenCode Go/DeepSeek V4 Flash" "Cline"
                          "OpenCode Go/GLM-5.3" "OpenCode Go/Grok 4.7" "OpenCode Go/Hy3"
                          "OpenCode Go/Kimi K3" "OpenCode Go/Qwen 4 Coder" "OpenCode Go/GPT-6 Luna"
                          "OpenCode Go/GLM-5.2" "OpenCode Go/Grok 4.6")))
        listed)
    (alcove-test--with-agent (opencode "opencode-session")
      (alcove-test--open dir)
      (run-at-time 0.5 nil
                   (lambda ()
                     (let ((window (get-buffer-window "*Completions*" t)))
                       (setq listed (and window
                                         (list (window-frame window)
                                               (buffer-local-value 'display-line-numbers
                                                                   (window-buffer window))))))
                     (setq unread-command-events (append "cline" '(return)))))
      (should (equal (alcove--complete "Model" models nil "models") "cline"))
      (should (eq (car listed) (selected-frame)))
      (should-not (cadr listed))
      ;; Type, wait for the list to narrow, then pick its first entry.
      (alcove-gui--type ?d ?e ?e ?p)
      (run-at-time 0.9 nil (lambda () (setq unread-command-events (list 'down 'return))))
      (should (equal (alcove--complete "Model" models nil "models")
                     "opencode go/deepseek v4 flash"))
      (alcove-gui--type 'return)
      (should (equal (alcove--complete "Model" models "opencode go/hy3" "models")
                     "opencode go/hy3")))))

(defun alcove-gui-run ()
  "Run these tests, print the results and exit with their status."
  (let ((stats (ert-run-tests-batch "\\`alcove-gui-")))
    (with-current-buffer "*Messages*"
      (princ (buffer-string) #'external-debugging-output))
    (kill-emacs (if (zerop (ert-stats-completed-unexpected stats)) 0 1))))

(provide 'alcove-gui-test)
;;; alcove-gui-test.el ends here
