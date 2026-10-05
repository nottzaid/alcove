;;; alcove-live-test.el --- alcove against real agents  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; The same popup flow the replayed tests use, against the real agents:
;; a reply, a file write (approving any permission asked) and a shell
;; command.  It costs a little quota, so it only runs when asked:
;;
;;   make live AGENTS="opencode claude codex cline"
;;
;; Each agent's program must be on PATH, or named in the environment
;; variable ALCOVE_<AGENT>_COMMAND, such as ALCOVE_CLAUDE_COMMAND.  Cheap
;; models are chosen where the agent offers them.

;;; Code:

(require 'alcove-test)

(defconst alcove-live--options
  '((opencode ("model" . "opencode/big-pickle"))
    (claude ("model" . "haiku") ("effort" . "low"))
    (codex ("model" . "gpt-6-luna") ("reasoning_effort" . "low"))
    (cline ("model" . "nex-agi/nex-n2.5-pro:free")))
  "Cheap settings for each agent.")

(defun alcove-live--wanted-p (agent)
  "Return non-nil if AGENT should be tested live."
  (member (symbol-name agent) (split-string (or (getenv "ALCOVE_LIVE") ""))))

(defun alcove-live--spec (agent)
  "Return AGENT's entry for `alcove-agents', with any command override."
  (let* ((spec (copy-sequence (alist-get agent alcove-agents)))
         (override (getenv (format "ALCOVE_%s_COMMAND" (upcase (symbol-name agent))))))
    (if override
        (plist-put spec :command (split-string-shell-command override))
      spec)))

(defun alcove-live--finish-approving ()
  "Wait for the turn to end, approving each permission request."
  (let ((deadline (+ (float-time) 300)))
    (while (alcove--busy-p)
      (when (> (float-time) deadline)
        (ert-fail "The agent took more than five minutes"))
      (when-let* ((request (car (alcove-turn-requests alcove--turn))))
        (alcove-answer (car (rassoc (cl-find "allow_once"
                                            (plist-get (alcove-turn-block-request request) :options)
                                            :key (lambda (o) (plist-get o :kind))
                                            :test #'equal)
                                   (alcove-turn-request-keys (alcove-turn-block-request request))))))
      (accept-process-output nil 0.05))))

(defun alcove-live--run (agent)
  "Take AGENT through a reply, a file write and a shell command."
  (let* ((dir (alcove-test--project))
         (alcove-agents (list (cons agent (alcove-live--spec agent))))
         (alcove-session-options alcove-live--options)
         (alcove-default-agent agent)
         (alcove-notify nil)
         (alcove--connections nil)
         (alcove--preferences nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (when (eq agent 'opencode)
      (with-temp-file (expand-file-name "opencode.json" dir)
        (insert "{\"permission\": {\"edit\": \"ask\", \"bash\": \"ask\"}}\n")))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir)))
          (alcove)
          (alcove-test--wait (lambda () (memq alcove--state '(ready failed))) "the session" 120)
          (should-not alcove--problem)
          (alcove-test--send (nth 0 alcove-test--prompts))
          (alcove-live--finish-approving)
          (should-not (alcove-turn-error alcove--turn))
          (should (string-match-p "pong" (downcase (alcove-turn-answer alcove--turn))))
          (alcove-test--send (nth 1 alcove-test--prompts))
          (alcove-live--finish-approving)
          (should-not (alcove-turn-error alcove--turn))
          (should (equal (string-trim (with-temp-buffer
                                        (insert-file-contents (expand-file-name "notes.txt" dir))
                                        (buffer-string)))
                         "hello from alcove"))
          (alcove-test--send (nth 2 alcove-test--prompts))
          (alcove-live--finish-approving)
          (should (string-search "alcove-42" (alcove-turn-answer alcove--turn)))
          (message "live %s:\n%s" agent (alcove-test--text)))
      (mapc #'kill-buffer (alcove--popups))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory dir t))))

(defmacro alcove-live--deftest (agent)
  "Define the live test for AGENT."
  `(ert-deftest ,(intern (format "alcove-live-%s" agent)) ()
     ,(format "%s, for real." (alcove--agent-name agent))
     :tags '(live)
     (skip-unless (alcove-live--wanted-p ',agent))
     (alcove-live--run ',agent)))

(alcove-live--deftest opencode)
(alcove-live--deftest claude)
(alcove-live--deftest codex)
(alcove-live--deftest cline)

(provide 'alcove-live-test)
;;; alcove-live-test.el ends here
