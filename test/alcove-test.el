;;; alcove-test.el --- Tests for alcove  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Most of these tests drive the real popup against real agents'
;; recorded sessions, replayed by alcove-fake-agent.el: nothing in
;; alcove is stubbed, and the agent's side is what OpenCode, Claude Code,
;; Codex and Cline actually sent (see alcove-record.el).  The rest check
;; pieces that are easier to pin down on their own.
;;
;; Run with `make test'.  `make live' runs the same flow against the
;; real agents instead; see alcove-live-test.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'alcove)

(defconst alcove-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "This directory.")

(defun alcove-test--transcript (name)
  "Return the recorded transcript called NAME."
  (expand-file-name (format "transcripts/%s.jsonl" name) alcove-test--dir))

(defun alcove-test--wait (predicate what &optional timeout)
  "Process input until PREDICATE holds; fail after TIMEOUT seconds naming WHAT."
  (let ((deadline (+ (float-time) (or timeout 15))))
    (while (not (funcall predicate))
      (when (> (float-time) deadline)
        (ert-fail (format "Timed out waiting for %s" what)))
      (accept-process-output nil 0.02))))

(defun alcove-test--project ()
  "Return a new empty git project directory."
  (let ((dir (directory-file-name (make-temp-file "alcove-test-" t))))
    (let ((default-directory dir))
      (call-process "git" nil nil nil "init" "-q"))
    dir))

(defmacro alcove-test--with-agent (spec &rest body)
  "Run BODY with an agent replaying a transcript, in a fresh project.
SPEC is (AGENT TRANSCRIPT); AGENT is the name it goes by in
`alcove-agents'.  BODY runs with `dir' bound to the project directory."
  (declare (indent 1))
  (let ((agent (car spec)) (transcript (cadr spec)))
    `(let* ((dir (alcove-test--project))
            (alcove-agents
             (list (cons ',agent
                         (list :name (plist-get (alist-get ',agent alcove-agents) :name)
                               :login (plist-get (alist-get ',agent alcove-agents) :login)
                               :command (list (expand-file-name invocation-name invocation-directory)
                                              "--batch" "-Q" "-l"
                                              (expand-file-name "alcove-fake-agent.el"
                                                                alcove-test--dir)
                                              "-f" "alcove-fake-agent"
                                              (alcove-test--transcript ,transcript) dir)))))
            (alcove-default-agent ',agent)
            (alcove-notify nil)
            (alcove--connections nil)
            (alcove--waiting nil)
            (alcove--last-agent nil)
            (alcove--preferences nil)
            (alcove--sessions (make-hash-table :test #'equal)))
       (unwind-protect
           (progn ,@body)
         (dolist (buffer (alcove--popups))
           (kill-buffer buffer))
         (pcase-dolist (`(,_ . ,conn) alcove--connections)
           (alcove-acp-stop conn))
         (delete-directory dir t)))))

(defun alcove-test--open (dir)
  "Open the popup for DIR and wait until its session is ready."
  (let ((default-directory (file-name-as-directory dir)))
    (alcove))
  (alcove-test--wait (lambda () (eq alcove--state 'ready)) "the session")
  (current-buffer))

(defun alcove-test--send (text)
  "Write TEXT as the prompt and send it."
  (goto-char (point-max))
  (insert text)
  (alcove-send))

(defun alcove-test--finish ()
  "Wait for the current turn to end."
  (alcove-test--wait (lambda () (not (alcove--busy-p))) "the turn to end"))

(defun alcove-test--request ()
  "Wait for a permission request and return its block."
  (alcove-test--wait (lambda () (alcove-turn-requests alcove--turn)) "a permission request")
  (car (alcove-turn-requests alcove--turn)))

(defun alcove-test--text ()
  "Return the popup's text."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun alcove-test--should-show (&rest strings)
  "Check that every one of STRINGS appears in the popup."
  (dolist (string strings)
    (should (string-search string (alcove-test--text)))))

(defun alcove-test--cancel-after-first-words ()
  "Stop the turn once the agent has started answering."
  (alcove-test--wait (lambda () (alcove-turn-blocks alcove--turn)) "the agent to start")
  (alcove-cancel)
  (alcove-test--finish))

;;;; Whole sessions, replayed

(defconst alcove-test--prompts
  '("Reply with exactly the word pong and nothing else. Do not use any tools."
    "Create a file named notes.txt in the current directory containing exactly one line: hello from alcove. Then reply with the single word: done."
    "Run the shell command `echo alcove-$((40+2))` and reply with exactly what it printed."
    "Count from 1 to 300, one number per line. Do not use any tools.")
  "The prompts the transcripts were recorded with.")

(ert-deftest alcove-opencode-session ()
  "OpenCode: replies, a file write and a command it asks permission for, a stop."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (should (equal (alcove--option-label "model") "Big Pickle"))
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "── OpenCode · Big Pickle" "pong")
      (should (equal (alcove--prompt-text) ""))

      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (alcove-test--should-show "? notes.txt" "+hello from alcove" "o Allow once" "r Reject")
      ;; Options can be chosen at point too, as a click or RET would.
      (goto-char (point-min))
      (search-forward "Allow once")
      (goto-char (match-beginning 0))
      (should (eq (lookup-key (get-text-property (point) 'keymap) (kbd "RET"))
                  #'alcove-answer-at-point))
      (alcove-answer-at-point)
      (alcove-test--finish)
      (should (equal (with-temp-buffer
                       (insert-file-contents (expand-file-name "notes.txt" dir))
                       (buffer-string))
                     "hello from alcove\n"))
      (alcove-test--should-show "done" "edited notes.txt")
      (should-not (string-search "Allow once" (alcove-test--text)))

      (alcove-test--send (nth 2 alcove-test--prompts))
      (alcove-test--request)
      (alcove-test--should-show "$ echo alcove-$((40+2))")
      (alcove-answer "o")
      (alcove-test--finish)
      (alcove-test--should-show "alcove-42" "ran 1 command")

      (alcove-test--send (nth 3 alcove-test--prompts))
      (alcove-test--cancel-after-first-words)
      (alcove-test--should-show "cancelled"))))

(ert-deftest alcove-claude-session ()
  "Claude Code: asks before writing a file, which it then writes itself."
  (alcove-test--with-agent (claude "claude-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "── Claude Code" "pong")

      (alcove-test--send (nth 1 alcove-test--prompts))
      (let ((request (alcove-test--request)))
        (should (equal (mapcar #'car (alcove-turn-request-keys
                                      (alcove-turn-block-request request)))
                       '("o" "a" "r"))))
      (alcove-test--should-show "? Write notes.txt" "+hello from alcove"
                               "Yes, allow all edits during this session")
      (alcove-answer "o")
      (alcove-test--finish)
      (alcove-test--should-show "done" "edited notes.txt")

      (alcove-test--send (nth 2 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "alcove-42" "ran 1 command")

      (alcove-test--send (nth 3 alcove-test--prompts))
      (alcove-test--cancel-after-first-words)
      (alcove-test--should-show "cancelled"))))

(ert-deftest alcove-codex-session ()
  "Codex: separate messages stay separate paragraphs; edits happen through the shell."
  (alcove-test--with-agent (codex "codex-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "── Codex" "pong")

      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "requested single line.\n\ndone" "ran 1 command")

      (alcove-test--send (nth 2 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "alcove-42"))))

(ert-deftest alcove-cline-signed-out ()
  "Cline: a signed-out agent's error says how to sign in."
  (alcove-test--with-agent (cline "cline-error")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--should-show "Cline requires re-authentication. Sign in with"
                               "cline auth")
      (should-not (string-search ".." (alcove-test--text)))
      (should (alcove-turn-error alcove--turn))
      ;; The prompt can be written again right away.
      (should-not buffer-read-only)
      (should (equal (alcove--prompt-text) "")))))

(ert-deftest alcove-resume-shows-last-exchange ()
  "Resuming a session shows its last answered exchange, for each agent."
  (pcase-dolist (`(,agent ,prompt ,answer)
                 `((opencode ,(nth 3 alcove-test--prompts) "1")
                   (claude ,(nth 3 alcove-test--prompts) "1")
                   (codex ,(nth 2 alcove-test--prompts) "alcove-42")))
    (let* ((dir (alcove-test--project))
           (transcript (alcove-test--transcript (format "%s-load" agent)))
           (alcove-agents
            (list (cons agent (list :name (alcove--agent-name agent)
                                    :command (list (expand-file-name invocation-name
                                                                     invocation-directory)
                                                   "--batch" "-Q" "-l"
                                                   (expand-file-name "alcove-fake-agent.el"
                                                                     alcove-test--dir)
                                                   "-f" "alcove-fake-agent" transcript dir)))))
           (alcove--connections nil)
           (alcove--sessions (make-hash-table :test #'equal)))
      (unwind-protect
          (cl-letf (((symbol-function 'read-char-choice)
                     (lambda (_prompt keys &rest _) (car keys))))
            (let ((default-directory (file-name-as-directory dir))
                  (alcove-default-agent agent))
              (alcove-resume))
            (alcove-test--wait (lambda () (eq alcove--state 'ready)) "the session to load")
            (alcove-test--should-show prompt answer)
            (should (equal (alcove--prompt-text) "")))
        (mapc #'kill-buffer (alcove--popups))
        (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
        (delete-directory dir t)))))

(ert-deftest alcove-region-goes-with-the-next-prompt ()
  "A region selected when opening the popup is sent with the next prompt."
  (alcove-test--with-agent (opencode "opencode-session")
    (let ((file (expand-file-name "lib.el" dir))
          sent)
      (with-temp-file file (insert "(defun f ()\n  1)\n(defun g ()\n  2)\n"))
      (with-current-buffer (find-file-noselect file)
        (let ((transient-mark-mode t))
          (goto-char (point-min))
          (forward-line 2)
          (set-mark (point))
          (goto-char (point-max))
          (alcove)))
      (set-buffer (alcove--project-popup dir))
      (alcove-test--wait (lambda () (eq alcove--state 'ready)) "the session")
      (should (string-search "lib.el:3-4" (format "%s" header-line-format)))
      (add-hook 'alcove-acp-trace-functions
                (lambda (_ direction line)
                  (when (and (eq direction 'out) (string-search "session/prompt" line))
                    (setq sent line))))
      (unwind-protect
          (progn
            (alcove-test--send (nth 0 alcove-test--prompts))
            (alcove-test--finish))
        (setq alcove-acp-trace-functions nil)
        (kill-buffer (get-file-buffer file)))
      (should (string-search "\"type\":\"resource\"" sent))
      (should (string-search (format "file://%s#L3-4" file) sent))
      (should (string-search "(defun g ()" sent))
      (should-not header-line-format))))

(ert-deftest alcove-toggles-the-project-popup ()
  "Calling `alcove' again from the popup hides it; calling it elsewhere brings it back."
  (alcove-test--with-agent (opencode "opencode-session")
    (let ((popup (alcove-test--open dir)))
      (should (alcove-frame-selected-p popup))
      (let ((default-directory (file-name-as-directory dir)))
        (alcove))
      (should-not (alcove-frame-visible-p popup))
      (with-temp-buffer
        (setq default-directory (file-name-as-directory dir))
        (alcove))
      (should (eq (window-buffer (selected-window)) popup))
      (should (alcove-frame-visible-p popup)))))

(ert-deftest alcove-survives-an-agent-crash ()
  "If the agent dies mid-turn, the turn ends with the reason and the popup stays usable."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (delete-process (alcove-acp-process alcove--conn))
      (alcove-test--finish)
      (alcove-test--should-show "OpenCode stopped (killed)")
      (should-not (string-search "Allow once" (alcove-test--text)))
      (should-not alcove-request-mode)
      (should-not buffer-read-only)
      (should-not alcove--conn))))

(ert-deftest alcove-applies-session-options ()
  "New sessions get the options in `alcove-session-options' before the first prompt."
  (alcove-test--with-agent (opencode "opencode-session")
    (let ((alcove-session-options '((opencode ("model" . "opencode-go/glm-5.3"))
                                   (claude ("model" . "haiku"))))
          (sent nil))
      (add-hook 'alcove-acp-trace-functions
                (lambda (_ direction line)
                  (when (and (eq direction 'out) (string-search "set_config_option" line))
                    (push line sent))))
      (unwind-protect
          (alcove-test--open dir)
        (setq alcove-acp-trace-functions nil))
      (should (= (length sent) 1))
      (should (string-search "\"value\":\"opencode-go/glm-5.3\"" (car sent))))))

;;;; Choosing

(ert-deftest alcove-choice-keys-come-from-the-names ()
  "Menu keys are letters from each name, distinct, or digits when numbered."
  (should (equal (alcove--choice-keys '("OpenCode" "Claude Code" "Codex" "Cline"))
                 '(?o ?c ?d ?l)))
  (should (equal (alcove--choice-keys '("Manual" "Accept edits" "Plan" "Auto" "Bypass permissions"))
                 '(?m ?a ?p ?u ?b)))
  (should (equal (alcove--choice-keys '("x" "y" "z") t) '(?1 ?2 ?3))))

(ert-deftest alcove-offers-only-installed-agents ()
  "The agent menu lists agents that can run; one is used without asking."
  (let ((alcove-agents '((here :name "Here" :command ("sh"))
                        (there :name "There" :command ("true"))
                        (gone :name "Gone" :command ("alcove-no-such-program")
                              :install "npm install -g gone")))
        (alcove--last-agent nil)
        offered note)
    (cl-letf (((symbol-function 'alcove--menu)
               (lambda (_title choices &optional _current menu-note &rest _)
                 (setq offered (mapcar #'car choices) note menu-note)
                 (cadr (car choices)))))
      (should (eq (alcove--read-agent) 'here))
      (should (equal offered '("Here" "There")))
      (should (equal note "Not installed: Gone")))
    (setq alcove-agents '((here :name "Here" :command ("sh"))
                         (gone :name "Gone" :command ("alcove-no-such-program"))))
    (should (eq (alcove--read-agent) 'here))
    (setq alcove-agents '((gone :name "Gone" :command ("alcove-no-such-program")
                               :install "npm install -g gone")))
    (should-error (alcove--read-agent) :type 'user-error)))

(ert-deftest alcove-option-menu-sets-the-chosen-value ()
  "C-c C-o lists the session's options; choosing Mode then Plan sets it."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      ;; OpenCode offers Model and Session Mode, whose values it names
      ;; in lower case; the menus capitalize them.
      (let ((keys (list ?s ?p)) sent prompts)
        (add-hook 'alcove-acp-trace-functions
                  (lambda (_ direction line)
                    (when (and (eq direction 'out) (string-search "set_config_option" line))
                      (push line sent))))
        (unwind-protect
            (cl-letf (((symbol-function 'read-char-choice)
                       (lambda (prompt _keys &rest _)
                         (push (substring-no-properties prompt) prompts)
                         (pop keys))))
              (alcove-set-option))
          (setq alcove-acp-trace-functions nil))
        (should (string-search "s  Session Mode" (cadr prompts)))
        (should (string-search "Build" (car prompts)))
        (should (string-search "Plan" (car prompts)))
        (should (string-search "\"configId\":\"mode\"" (car sent)))
        (should (string-search "\"value\":\"plan\"" (car sent)))))))

(defun alcove-test--key-for (label prompt)
  "Return the key PROMPT's menu shows beside LABEL."
  (and (string-match (format "\\([[:alnum:]]\\)  \\(?:[^ ] \\)?%s\\>" (regexp-quote label))
                     prompt)
       (string-to-char (match-string 1 prompt))))

(ert-deftest alcove-effort-is-a-key-away ()
  "C-c C-e chooses the reasoning effort, or says why there is none."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (let ((err (should-error (alcove-select-effort) :type 'user-error)))
        (should (string-search "OpenCode offers no reasoning effort with Big Pickle"
                               (cadr err)))
        (should (string-search "C-c C-m" (cadr err))))))
  (alcove-test--with-agent (claude "claude-session")
    (with-current-buffer (alcove-test--open dir)
      (should (string-search "Xhigh effort" (alcove--mode-line)))
      (let (sent shown)
        (add-hook 'alcove-acp-trace-functions
                  (lambda (_ direction line)
                    (when (and (eq direction 'out) (string-search "set_config_option" line))
                      (push line sent))))
        (unwind-protect
            (cl-letf (((symbol-function 'read-char-choice)
                       (lambda (prompt _keys &rest _)
                         (setq shown (substring-no-properties prompt))
                         (alcove-test--key-for "Low" shown))))
              (alcove-select-effort))
          (setq alcove-acp-trace-functions nil))
        (should (string-search "Effort" shown))
        (should (string-search "\"configId\":\"effort\"" (car sent)))
        (should (string-search "\"value\":\"low\"" (car sent)))))))

(ert-deftest alcove-mode-line-parts-can-be-clicked ()
  "The model, effort and mode in the mode line open their choices."
  (alcove-test--with-agent (claude "claude-session")
    (with-current-buffer (alcove-test--open dir)
      (let ((line (alcove--mode-line)))
        (dolist (pair '(("Opus 5.5" . alcove-select-model)
                        ("Xhigh effort" . alcove-select-effort)
                        ("Manual" . alcove-set-option)))
          (let ((map (get-text-property (string-search (car pair) line) 'local-map line)))
            (should (eq (lookup-key map [mode-line mouse-1]) (cdr pair)))))))))

(ert-deftest alcove-empty-prompt-shows-the-keys ()
  "The hint in an empty prompt names the keys that change the session."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (let ((hint (substring-no-properties (overlay-get alcove--placeholder 'after-string))))
        (dolist (text '("C-c C-a agent" "C-c C-m model" "C-c C-e effort" "Ask OpenCode"))
          (should (string-search text hint)))))))

;;;; Agents

(defun alcove-test--fake (agent transcript dir)
  "Return an `alcove-agents' entry for AGENT replaying TRANSCRIPT in DIR."
  (cons agent (list :name (plist-get (alist-get agent alcove-agents) :name)
                    :command (list (expand-file-name invocation-name invocation-directory)
                                   "--batch" "-Q" "-l"
                                   (expand-file-name "alcove-fake-agent.el" alcove-test--dir)
                                   "-f" "alcove-fake-agent" (alcove-test--transcript transcript)
                                   dir))))

(ert-deftest alcove-switches-agent-in-the-popup ()
  "C-c C-a starts the popup over with another agent, and says so in the mode line."
  (let* ((dir (alcove-test--project))
         (alcove-agents (list (alcove-test--fake 'opencode "opencode-session" dir)
                             (alcove-test--fake 'claude "claude-session" dir)))
         (alcove-default-agent 'opencode)
         (alcove--connections nil)
         (alcove--last-agent nil)
         (alcove--sessions (make-hash-table :test #'equal))
         shown)
    (unwind-protect
        (with-current-buffer (alcove-test--open dir)
          (cl-letf (((symbol-function 'read-char-choice)
                     (lambda (prompt _keys &rest _)
                       (setq shown (substring-no-properties prompt))
                       (alcove-test--key-for "Claude Code" shown))))
            (alcove-switch-agent))
          (should (string-search "● OpenCode" shown))
          (alcove-test--wait (lambda () (eq alcove--state 'ready)) "Claude's session")
          (should (eq alcove--agent 'claude))
          (should (string-search "Claude Code" (buffer-name)))
          (should (string-match-p "\\` Claude Code" (substring-no-properties (alcove--mode-line))))
          (should (string-search "Ask Claude Code" (alcove-test--hint))))
      (mapc #'kill-buffer (alcove--popups))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory dir t))))

(ert-deftest alcove-says-when-it-reuses-the-last-agent ()
  "Opening a popup with the agent used last says so, and how to switch."
  (let* ((one (alcove-test--project))
         (two (alcove-test--project))
         (alcove-agents (list (alcove-test--fake 'opencode "opencode-session" one)
                             (alcove-test--fake 'claude "claude-session" one)))
         (alcove-default-agent nil)
         (alcove--connections nil)
         (alcove--last-agent nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'read-char-choice)
                     (lambda (prompt _keys &rest _)
                       (alcove-test--key-for "OpenCode" (substring-no-properties prompt)))))
            (let ((default-directory (file-name-as-directory one))) (alcove)))
          (should (eq alcove--last-agent 'opencode))
          (let ((default-directory (file-name-as-directory two))) (alcove))
          (should (string-search "OpenCode, as last time; C-c C-a switches agent"
                                 (alcove-test--last-message))))
      (mapc #'kill-buffer (alcove--popups))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory one t)
      (delete-directory two t))))

;;;; Hints

(defun alcove-test--hint ()
  "Return the hint in the empty prompt, without properties."
  (substring-no-properties (overlay-get alcove--placeholder 'after-string)))

(defun alcove-test--last-message ()
  "Return the last line logged in *Messages*."
  (with-current-buffer "*Messages*"
    (save-excursion
      (goto-char (point-max))
      (string-trim (buffer-substring-no-properties (line-beginning-position 0) (point-max))))))

(ert-deftest alcove-hint-fits-the-moment ()
  "The empty prompt invites a first question, then a follow-up or a new session."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (should (string-search "Ask OpenCode" (alcove-test--hint)))
      (should (string-search "C-c ? all keys" (alcove-test--hint)))
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (should (string-search "Follow up with OpenCode" (alcove-test--hint)))
      (should (string-search "C-c C-n new session" (alcove-test--hint))))))

(ert-deftest alcove-hint-keeps-the-reason-a-session-failed ()
  "When the agent won't start, the empty prompt says why and how to retry."
  (let* ((dir (alcove-test--project))
         (alcove-agents '((codex :name "Codex"
                                :command ("sh" "-c" "echo 'Error: no credentials' >&2; exit 1"))))
         (alcove-default-agent 'codex)
         (alcove--connections nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (with-current-buffer (let ((default-directory (file-name-as-directory dir)))
                               (alcove)
                               (current-buffer))
          (alcove-test--wait (lambda () (eq alcove--state 'failed)) "the failure")
          (should (string-search "Codex stopped" (alcove-test--hint)))
          (should (string-search "Error: no credentials" (alcove-test--hint)))
          (should (string-search "C-c C-c retries" (alcove-test--hint))))
      (mapc #'kill-buffer (alcove--popups))
      (delete-directory dir t))))

(ert-deftest alcove-keys-menu-lists-and-runs-the-keys ()
  "C-c ? lists what you can do, with each key, and does what you pick."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (let (shown ran)
        (cl-letf (((symbol-function 'read-char-choice)
                   (lambda (prompt _keys &rest _)
                     (setq shown (substring-no-properties prompt))
                     (alcove-test--key-for "Hide the popup" shown)))
                  ((symbol-function 'alcove-cancel) (lambda () (interactive) (setq ran t))))
          (alcove-keys))
        (dolist (text '("Model" "C-c C-m" "Effort" "C-c C-e" "New session" "C-c C-n"
                        "Resume a session" "Hide the popup" "C-c C-k"
                        "Select a region before"))
          (should (string-search text shown)))
        (should ran)))))

(ert-deftest alcove-says-how-to-stop-and-that-hidden-work-goes-on ()
  "While working, the mode line says how to stop; hiding says it continues."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (alcove-answer "o")
      (setq alcove--queued "next")
      (should (string-search "C-c C-k stops" (substring-no-properties (alcove--mode-line-status))))
      (alcove-dismiss)
      (should (string-search "OpenCode keeps working" (alcove-test--last-message)))
      (setq alcove--queued nil)
      (alcove-test--finish))))

(ert-deftest alcove-summary-links-edited-files ()
  "Files named in the summary open, in the frame the popup came from."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (alcove-answer "o")
      (alcove-test--finish)
      (goto-char (point-min))
      (search-forward "edited notes.txt")
      (goto-char (match-end 0))
      (backward-char 2)
      (should (equal (get-text-property (point) 'alcove-file)
                     (expand-file-name "notes.txt" dir)))
      (should (eq (lookup-key (get-text-property (point) 'keymap) (kbd "RET")) #'alcove-visit-file))
      (let ((popup (current-buffer)))
        (alcove-visit-file)
        (should (equal buffer-file-name (expand-file-name "notes.txt" dir)))
        (kill-buffer)
        (set-buffer popup)))))

(ert-deftest alcove-warns-once-when-the-context-is-nearly-full ()
  "At 80% of the context window, alcove says so once and suggests a new session."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove--update '(:sessionUpdate "usage_update" :used 170000 :size 200000))
      (should (string-search "85% of this session" (alcove-test--last-message)))
      (should (string-search "C-c C-n starts a new session" (alcove-test--last-message)))
      (message "something else")
      (alcove--update '(:sessionUpdate "usage_update" :used 180000 :size 200000))
      (should (equal (alcove-test--last-message) "something else"))
      (should (eq (get-text-property 0 'face (alcove--usage-text)) 'alcove-request)))))

(ert-deftest alcove-marks-free-models-and-says-what-a-model-means-for-effort ()
  "Free models are marked; after a model change, alcove says if it has effort."
  (should (equal (alcove--value-note '(:name "Nex N2.5 Pro" :value "nex-agi/nex-n2.5-pro:free"))
                 "free"))
  (should (equal (alcove--value-note '(:name "Space Bunny" :value "opencode/space-bunny-free"))
                 "free"))
  (should-not (alcove--value-note '(:name "Space Bunny Free" :value "opencode/space-bunny-free")))
  (should-not (alcove--value-note '(:name "Big Pickle" :value "opencode/big-pickle")))
  (should (equal (alcove--value-note '(:name "Plan" :value "plan" :description "Plans only"))
                 "Plans only"))
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (cl-letf (((symbol-function 'alcove--pick) (lambda (&rest _) "opencode/big-pickle")))
        (alcove-select-model))
      (alcove-test--wait (lambda () (string-prefix-p "Model:" (alcove-test--last-message)))
                        "the confirmation")
      (should (equal (alcove-test--last-message) "Model: Big Pickle · no effort setting")))))

;;;; The transport

(ert-deftest alcove-acp-reassembles-split-lines ()
  "Messages split across reads, or sharing one, are each dispatched once."
  (let* ((seen nil)
         (conn (alcove-acp--make :name "test"
                                :notification-handler
                                (lambda (_conn method params)
                                  (push (cons method (plist-get params :n)) seen))))
         (process (make-process :name "alcove-test" :command '("sleep" "30")
                                :buffer (generate-new-buffer " *alcove-test*")
                                :noquery t)))
    (unwind-protect
        (progn
          (process-put process 'alcove-acp conn)
          (alcove-acp--filter process "{\"jsonrpc\":\"2.0\",\"method\":\"a\",\"par")
          (should-not seen)
          (alcove-acp--filter process "ams\":{\"n\":1}}\n{\"jsonrpc\":\"2.0\",\"method\":\"b\",\"params\":{\"n\":2}}\n\n{\"jsonrpc\"")
          (alcove-acp--filter process ":\"2.0\",\"method\":\"c\",\"params\":{\"n\":3}}\n")
          (should (equal (reverse seen) '(("a" . 1) ("b" . 2) ("c" . 3)))))
      (delete-process process)
      (kill-buffer (process-buffer process)))))

(ert-deftest alcove-acp-reports-an-agent-that-wont-start ()
  "An agent that exits at once fails its handshake with a reason."
  (let (problem)
    (alcove-acp-start :name "broken" :command '("sh" "-c" "echo nope >&2; exit 3")
                     :on-error (lambda (err) (setq problem (alcove-acp-error-text err))))
    (alcove-test--wait (lambda () problem) "the failure")
    (should (equal problem "broken stopped (exited abnormally with code 3)"))))

(ert-deftest alcove-explains-an-agent-that-wont-start ()
  "A popup whose agent dies at start shows why, with the agent's own words."
  (let* ((dir (alcove-test--project))
         (alcove-agents '((codex :name "Codex"
                                :command ("sh" "-c" "echo 'Error: no credentials' >&2; exit 1"))))
         (alcove-default-agent 'codex)
         (alcove--connections nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (with-current-buffer (let ((default-directory (file-name-as-directory dir)))
                               (alcove)
                               (current-buffer))
          (alcove-test--wait (lambda () (eq alcove--state 'failed)) "the failure")
          (should (equal alcove--problem
                         "Codex stopped (exited abnormally with code 1). Send again to restart it.\nError: no credentials"))
          (should (string-search "couldn't start" (alcove--mode-line))))
      (mapc #'kill-buffer (alcove--popups))
      (delete-directory dir t))))

(ert-deftest alcove-explains-an-agent-it-cant-find ()
  "A popup whose agent program isn't on `exec-path' says so, and how to fix it."
  (let* ((dir (alcove-test--project))
         (alcove-agents '((codex :name "Codex" :command ("alcove-no-such-program")
                                :install "npm install -g @agentclientprotocol/codex-acp")))
         (alcove-default-agent 'codex)
         (alcove--connections nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (with-current-buffer (let ((default-directory (file-name-as-directory dir)))
                               (alcove)
                               (current-buffer))
          (alcove-test--wait (lambda () (eq alcove--state 'failed)) "the failure")
          (should (equal alcove--problem
                         (format-message "Can't find `alcove-no-such-program' on `exec-path'. Install Codex (npm install -g @agentclientprotocol/codex-acp), or add its directory to `exec-path'"))))
      (mapc #'kill-buffer (alcove--popups))
      (delete-directory dir t))))

(ert-deftest alcove-acp-error-text-reads-details ()
  "Error details are shown however the agent nests them."
  (should (equal (alcove-acp-error-text '(:code -32603 :message "Internal error"
                                         :data (:details "cline requires re-authentication.")))
                 "Cline requires re-authentication."))
  (should (equal (alcove-acp-error-text '(:code 1 :message "Quota" :data (:message "used up")))
                 "Quota: used up"))
  (should (equal (alcove-acp-error-text '(:code 1 :message "Bad" :data "worse"))
                 "Bad: worse"))
  (should (equal (alcove-acp-error-text '(:code 1 :message "Plain")) "Plain")))

;;;; Files

(ert-deftest alcove-reads-files-as-emacs-has-them ()
  "Agents reading a file see unsaved edits, and can ask for some lines."
  (let* ((dir (make-temp-file "alcove-files-" t))
         (file (expand-file-name "a.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "one\ntwo\nthree\nfour\n"))
          (should (equal (alcove--read-file (list :path file :line 2 :limit 2)) "two\nthree\n"))
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-min))
            (insert "zero\n")
            (should (equal (alcove--read-file (list :path file :limit 1)) "zero\n"))
            (set-buffer-modified-p nil)
            (kill-buffer)))
      (delete-directory dir t))))

(ert-deftest alcove-writes-files-without-clobbering-edits ()
  "Writing updates an unmodified buffer, but never one with unsaved edits."
  (let* ((dir (make-temp-file "alcove-files-" t))
         (clean (expand-file-name "clean.txt" dir))
         (dirty (expand-file-name "dirty.txt" dir))
         (fresh (expand-file-name "new/fresh.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file clean (insert "old\n"))
          (with-temp-file dirty (insert "old\n"))
          (let ((clean-buffer (find-file-noselect clean))
                (dirty-buffer (find-file-noselect dirty)))
            (with-current-buffer dirty-buffer (insert "mine "))
            (alcove--write-file (list :path clean :content "new\n"))
            (alcove--write-file (list :path dirty :content "new\n"))
            (alcove--write-file (list :path fresh :content "fresh\n"))
            (with-current-buffer clean-buffer
              (should (equal (buffer-string) "new\n"))
              (should-not (buffer-modified-p))
              (should (verify-visited-file-modtime)))
            (with-current-buffer dirty-buffer
              (should (equal (buffer-string) "mine old\n"))
              (should (buffer-modified-p))
              (set-buffer-modified-p nil))
            (should (file-exists-p fresh))
            (kill-buffer clean-buffer)
            (kill-buffer dirty-buffer)))
      (delete-directory dir t))))

(ert-deftest alcove-refreshes-buffers-an-agent-changed ()
  "After a turn, unmodified buffers catch up with their files; others are reported."
  (let* ((dir (directory-file-name (make-temp-file "alcove-files-" t)))
         (clean (expand-file-name "clean.txt" dir))
         (dirty (expand-file-name "dirty.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file clean (insert "old\n"))
          (with-temp-file dirty (insert "old\n"))
          (let ((clean-buffer (find-file-noselect clean))
                (dirty-buffer (find-file-noselect dirty)))
            (with-current-buffer dirty-buffer (insert "mine "))
            (sleep-for 0.01)
            (with-temp-file clean (insert "agent\n"))
            (with-temp-file dirty (insert "agent\n"))
            (set-file-times clean (time-add nil 2))
            (set-file-times dirty (time-add nil 2))
            (should (equal (with-temp-buffer
                             (setq alcove--root dir)
                             (alcove--refresh-buffers))
                           (list dirty)))
            (should (equal (with-current-buffer clean-buffer (buffer-string)) "agent\n"))
            (should (equal (with-current-buffer dirty-buffer (buffer-string)) "mine old\n"))
            (with-current-buffer dirty-buffer (set-buffer-modified-p nil))
            (kill-buffer clean-buffer)
            (kill-buffer dirty-buffer)))
      (delete-directory dir t))))

;;;; How things look

(ert-deftest alcove-turn-highlights-markdown ()
  "Answers get highlighted code, inline code and emphasis."
  (with-temp-buffer
    (insert "## Fix\nUse **care** with `x`, *gently*.\n* a bullet *\n```elisp\n(setq x 1)\n```\n")
    (alcove-turn-fontify-markdown (point-min) (point-max))
    (goto-char (point-min))
    (search-forward "Fix")
    (should (eq (get-text-property (1- (point)) 'face) 'alcove-heading))
    (search-forward "care")
    (should (memq 'bold (ensure-list (get-text-property (1- (point)) 'face))))
    (search-forward "`x")
    (should (eq (get-text-property (1- (point)) 'face) 'alcove-code))
    (search-forward "gently")
    (should (memq 'italic (ensure-list (get-text-property (1- (point)) 'face))))
    (search-forward "bullet")
    (should-not (get-text-property (1- (point)) 'face))
    (search-forward "setq")
    (should (get-text-property (1- (point)) 'face))
    (should-not (eq (get-text-property (1- (point)) 'face) 'alcove-code))))

(ert-deftest alcove-turn-summarises-what-happened ()
  "The summary names edited files, commands, failures and how it ended."
  (let ((turn (alcove-turn-create :prompt "p" :started (- (float-time) 75)
                                 :finished (float-time) :stop-reason "end_turn")))
    (alcove-turn-update turn '(:sessionUpdate "tool_call" :toolCallId "1" :kind "edit"
                              :status "completed" :locations ((:path "/p/a.el"))))
    (alcove-turn-update turn '(:sessionUpdate "tool_call" :toolCallId "2" :kind "execute"
                              :status "failed" :title "make"))
    (let ((summary (substring-no-properties (alcove-turn-summary turn "/p"))))
      (should (string-search "edited a.el" summary))
      (should (string-search "ran 1 command" summary))
      (should (string-search "1 failed" summary))
      (should (string-search "1m 15s" summary)))
    (setf (alcove-turn-stop-reason turn) "cancelled")
    (should (string-search "cancelled" (alcove-turn-summary turn "/p")))))

(ert-deftest alcove-mode-line-says-what-is-going-on ()
  "The mode line names the agent and model and shows its state."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (let ((line (substring-no-properties (alcove--mode-line))))
        (should (string-match-p "\\` OpenCode · Big Pickle · Build" line)))
      ;; The replay follows the recording, so the first prompt comes first.
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (should (string-search "needs your answer" (alcove--mode-line)))
      (alcove-answer "o")
      (alcove-test--finish)
      (should-not (string-search "needs your answer" (alcove--mode-line)))
      ;; A % must reach the mode line escaped, in the same face as its number.
      (let* ((alcove--usage '(:used 42 :size 200))
             (line (alcove--mode-line))
             (at (string-search "21%%" line)))
        (should at)
        (should (equal (get-text-property at 'face line)
                       (get-text-property (+ at 2) 'face line)))))))

(ert-deftest alcove-shows-no-line-numbers ()
  "Popups have no line numbers, even when they are on everywhere else."
  (let ((was global-display-line-numbers-mode))
    (global-display-line-numbers-mode 1)
    (unwind-protect
        (alcove-test--with-agent (opencode "opencode-session")
          (with-current-buffer (alcove-test--open dir)
            (should-not display-line-numbers)))
      (global-display-line-numbers-mode (if was 1 -1)))))

(ert-deftest alcove-placeholder-only-in-an-empty-prompt ()
  "The hint shows in an empty prompt and goes away when you type."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (should (overlayp alcove--placeholder))
      (should (string-search "Ask OpenCode" (overlay-get alcove--placeholder 'after-string)))
      (insert "x")
      (should-not alcove--placeholder)
      (delete-char -1)
      (should (overlayp alcove--placeholder)))))

(ert-deftest alcove-refuses-to-send-nothing-or-twice ()
  "Empty prompts aren't sent, and a second prompt waits for the first."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (should-error (alcove-send) :type 'user-error)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (should-error (alcove-send) :type 'user-error)
      (alcove-test--finish))))

;;;; Evil

(defvar evil-mode)
(defvar evil-state)
(declare-function evil-mode "evil-core")
(declare-function evil-normal-state "evil-states")
(declare-function evil-ex-completed-binding "evil-ex")
(declare-function evil-write "evil-commands")

(ert-deftest alcove-evil-writes-and-quits ()
  "With Evil, :w sends, :wq sends and hides, :q hides, and q hides too."
  (skip-unless (require 'evil nil t))
  (let ((evil-mode-was evil-mode))
    (evil-mode 1)
    (unwind-protect
        (alcove-test--with-agent (opencode "opencode-session")
          (with-current-buffer (alcove-test--open dir)
            (should (eq evil-state 'insert))
            (should (eq (evil-ex-completed-binding "w") #'alcove-send))
            (should (eq (evil-ex-completed-binding "wq") #'alcove-send-and-dismiss))
            (should (eq (evil-ex-completed-binding "q") #'alcove-dismiss))
            (evil-normal-state)
            (should (eq (key-binding "q") #'alcove-dismiss))
            ;; Elsewhere, :w still saves.
            (with-temp-buffer
              (should (eq (evil-ex-completed-binding "w") #'evil-write)))))
      (unless evil-mode-was (evil-mode -1)))))

(ert-deftest alcove-evil-answers-permission-with-one-key ()
  "With Evil in normal state, o, a and r answer a permission request."
  (skip-unless (require 'evil nil t))
  (let ((evil-mode-was evil-mode))
    (evil-mode 1)
    (unwind-protect
        (alcove-test--with-agent (opencode "opencode-session")
          (with-current-buffer (alcove-test--open dir)
            (alcove-test--send (nth 0 alcove-test--prompts))
            (alcove-test--finish)
            (alcove-test--send (nth 1 alcove-test--prompts))
            (alcove-test--request)
            (evil-normal-state)
            (should (eq (key-binding "o") #'alcove-answer))
            (should (eq (key-binding "r") #'alcove-answer))
            (alcove-answer "o")
            (alcove-test--finish)
            (should-not (eq (key-binding "o") #'alcove-answer))))
      (unless evil-mode-was (evil-mode -1)))))

(provide 'alcove-test)
;;; alcove-test.el ends here
