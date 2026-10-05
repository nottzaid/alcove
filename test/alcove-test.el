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
         (dolist (buffer (buffer-list))
           (when (memq (buffer-local-value 'major-mode buffer) '(alcove-mode alcove-list-mode))
             (kill-buffer buffer)))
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

(defun alcove-test--answer (name)
  "Answer the oldest permission request with its option called NAME.
The cursor goes to the option's line and RET is pressed there."
  (let* ((block (car (alcove-turn-requests alcove--turn)))
         (option (cl-find name (plist-get (alcove-turn-block-request block) :options)
                          :key (lambda (o) (plist-get o :name)) :test #'equal))
         (pos (and option (text-property-any (point-min) (point-max) 'alcove-option option))))
    (unless pos
      (ert-fail (format "No option called %s" name)))
    (goto-char pos)
    (should (eq (lookup-key (get-text-property (point) 'keymap) (kbd "RET"))
                #'alcove-answer-at-point))
    (alcove-answer-at-point)))

(defun alcove-test--list ()
  "Return the list of choices on screen; fail if there is none."
  (or (cl-find-if (lambda (buffer)
                    (and (eq (buffer-local-value 'major-mode buffer) 'alcove-list-mode)
                         (get-buffer-window buffer t)))
                  (buffer-list))
      (ert-fail "No list of choices is shown")))

(defun alcove-test--list-text ()
  "Return the heading and the lines of the list on screen."
  (with-current-buffer (alcove-test--list)
    (concat (substring-no-properties header-line-format) "\n"
            (buffer-substring-no-properties (point-min) (point-max))
            (mapconcat (lambda (overlay)
                         (substring-no-properties (or (overlay-get overlay 'after-string) "")))
                       (overlays-in (point-min) (point-max)) ""))))

(defun alcove-test--choose (&optional label)
  "Choose LABEL, or else the choice under the cursor, in the list on screen.
Return what the list showed."
  (let ((text (alcove-test--list-text)))
    (with-current-buffer (alcove-test--list)
      (when label
        (goto-char (point-min))
        (unless (re-search-forward (format "^ *\\(?:[●○*-] \\)?\\(?:[^\n/]*/\\)?%s\\(?: \\|$\\)"
                                           (regexp-quote label))
                                   nil t)
          (ert-fail (format "No choice called %s in:\n%s" label text)))
        (beginning-of-line))
      (alcove-list-choose-at-point))
    text))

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
      (alcove-test--should-show "? notes.txt" "+hello from alcove"
                               "○ Allow once\n    ○ Always allow\n    ○ Reject")
      ;; The cursor waits on the first option, highlighted.
      (should (equal (plist-get (get-text-property (point) 'alcove-option) :name) "Allow once"))
      (should (overlay-buffer alcove--option-overlay))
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
      (alcove-test--answer "Allow once")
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
      (alcove-test--request)
      (alcove-test--should-show "? Write notes.txt" "+hello from alcove"
                               "○ Yes\n    ○ Yes, allow all edits during this session\n    ○ No")
      (alcove-test--answer "Yes")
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
          (progn
            (let ((default-directory (file-name-as-directory dir))
                  (alcove-default-agent agent))
              (alcove-resume))
            ;; The newest session is under the cursor.
            (should (string-search "Resume · 1 session" (alcove-test--choose)))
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

(ert-deftest alcove-list-takes-the-window-and-gives-it-back ()
  "A list shows in the popup's window, starts on the current choice, and
puts the popup back as it was whether you choose or cancel."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (insert "half a prompt")
      (let ((popup (current-buffer))
            (window (get-buffer-window (current-buffer)))
            chosen)
        (alcove--choose "Mode" '(("Build" build) ("Plan" plan "Read only"))
                       :current 'build :then (lambda (value) (setq chosen value)))
        (let ((list (alcove-test--list)))
          (should (eq (window-buffer window) list))
          (with-current-buffer list
            (should (looking-at-p "Build"))
            (should (string-search "● Build" (buffer-string)))
            (should (string-search "○ Plan" (buffer-string)))
            (forward-line 1)
            (alcove-list-choose-at-point))
          (should-not (buffer-live-p list)))
        (should (eq chosen 'plan))
        (should (eq (window-buffer window) popup))
        (should (equal (alcove--prompt-text) "half a prompt"))
        (setq chosen nil)
        (alcove--choose "Mode" '(("Build" build) ("Plan" plan))
                       :then (lambda (value) (setq chosen value))
                       :cancel (lambda () (setq chosen 'cancelled)))
        (with-current-buffer (alcove-test--list) (alcove-list-cancel))
        (should (eq chosen 'cancelled))
        (should (eq (window-buffer window) popup))))))

(ert-deftest alcove-offers-only-installed-agents ()
  "The agent list offers agents that can run; one is used without asking."
  (let ((alcove-agents '((here :name "Here" :command ("sh"))
                        (there :name "There" :command ("true"))
                        (gone :name "Gone" :command ("alcove-no-such-program")
                              :install "npm install -g gone")))
        (alcove--last-agent nil)
        offered note chosen)
    (cl-letf (((symbol-function 'alcove--choose)
               (lambda (_title choices &rest args)
                 (setq offered (mapcar #'car choices) note (plist-get args :note))
                 (funcall (plist-get args :then) (cadr (car choices))))))
      (alcove--read-agent "Agent" nil (lambda (agent) (setq chosen agent)))
      (should (eq chosen 'here))
      (should (equal offered '("Here" "There")))
      (should (equal note "Not installed: Gone")))
    (setq alcove-agents '((here :name "Here" :command ("sh"))
                         (gone :name "Gone" :command ("alcove-no-such-program")))
          chosen nil)
    (alcove--read-agent "Agent" nil (lambda (agent) (setq chosen agent)))
    (should (eq chosen 'here))
    (setq alcove-agents '((gone :name "Gone" :command ("alcove-no-such-program")
                               :install "npm install -g gone")))
    (should-error (alcove--read-agent "Agent" nil #'ignore) :type 'user-error)))

(defun alcove-test--watch-options ()
  "Return a function that returns the option changes sent so far, newest first."
  (let ((sent nil))
    (add-hook 'alcove-acp-trace-functions
              (lambda (_ direction line)
                (when (and (eq direction 'out) (string-search "set_config_option" line))
                  (push line sent))))
    (lambda () sent)))

(ert-deftest alcove-option-list-sets-the-chosen-value ()
  "C-c C-o lists the session's options; choosing Session Mode then Plan sets it."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (let ((sent (alcove-test--watch-options)))
        (unwind-protect
            (progn
              (alcove-set-option)
              ;; OpenCode names its values in lower case; lists capitalize them.
              (should (string-search "Session Mode" (alcove-test--choose "Session Mode")))
              (let ((shown (alcove-test--choose "Plan")))
                (should (string-search "● Build" shown))
                (should (string-search "○ Plan" shown))))
          (setq alcove-acp-trace-functions nil))
        (should (string-search "\"configId\":\"mode\"" (car (funcall sent))))
        (should (string-search "\"value\":\"plan\"" (car (funcall sent))))))))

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
      (let ((sent (alcove-test--watch-options)))
        (unwind-protect
            (progn
              (alcove-select-effort)
              (should (string-search "Effort" (alcove-test--choose "Low"))))
          (setq alcove-acp-trace-functions nil))
        (should (string-search "\"configId\":\"effort\"" (car (funcall sent))))
        (should (string-search "\"value\":\"low\"" (car (funcall sent))))))))

(ert-deftest alcove-mode-line-parts-can-be-clicked ()
  "The model, effort and mode in the mode line open their choices."
  (alcove-test--with-agent (claude "claude-session")
    (with-current-buffer (alcove-test--open dir)
      (let ((line (alcove--mode-line))
            (event (list 'mouse-1 (posn-at-point (point-min) (get-buffer-window)))))
        (dolist (pair '(("Claude Code" . alcove-switch-agent)
                        ("Opus 5.5" . alcove-select-model)
                        ("Xhigh effort" . alcove-select-effort)
                        ("Manual" . alcove-set-option)))
          (let ((map (get-text-property (string-search (car pair) line) 'local-map line))
                ran)
            (cl-letf (((symbol-function (cdr pair))
                       (lambda () (interactive) (setq ran (current-buffer)))))
              ;; Clicked from another window, it still acts on the popup.
              (with-temp-buffer
                (funcall (lookup-key map [mode-line mouse-1]) event)))
            (should (eq ran (current-buffer)))))))))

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
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (with-current-buffer (alcove-test--open dir)
          (alcove-switch-agent)
          (should (string-search "● OpenCode" (alcove-test--choose "Claude Code")))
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
          (let ((default-directory (file-name-as-directory one))) (alcove))
          ;; Nothing used before, so it asks, in the popup.
          (alcove-test--choose "OpenCode")
          (should (eq alcove--last-agent 'opencode))
          (let ((default-directory (file-name-as-directory two))) (alcove))
          (should (string-search "OpenCode, as last time; C-c C-a switches agent"
                                 (alcove-test--last-message))))
      (mapc #'kill-buffer (alcove--popups))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory one t)
      (delete-directory two t))))

;;;; Resuming and the full history

(ert-deftest alcove-resume-loads-into-the-popup-in-use ()
  "Resuming from a popup loads the session there; no second popup opens.
The full history then has every replayed turn, and a turn Claude Code
says you interrupted shows as stopped, not as something you wrote."
  (let* ((dir (alcove-test--project))
         (alcove-agents (list (alcove-test--fake 'claude "claude-load" dir)))
         (alcove-default-agent 'claude)
         (alcove-notify nil)
         (alcove--connections nil)
         (alcove--last-agent nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (let ((popup (let ((default-directory (file-name-as-directory dir)))
                       (alcove)
                       (current-buffer))))
          ;; The recording has no new session to open; this popup fails
          ;; to start one, which is beside the point here.
          (alcove-test--wait (lambda () (memq alcove--state '(failed ready))) "the popup")
          (with-current-buffer popup (alcove-resume))
          (alcove-test--choose)
          (alcove-test--wait (lambda () (with-current-buffer popup (eq alcove--state 'ready)))
                            "the session to load")
          (should (equal (alcove--popups) (list popup)))
          (with-current-buffer popup
            (should-not (string-search (nth 0 alcove-test--prompts) (alcove-test--text)))
            (alcove-toggle-history)
            (dolist (prompt alcove-test--prompts)
              (should (string-search prompt (alcove-test--text))))
            (alcove-test--should-show "$ echo alcove-$((40+2))" "alcove-42" "cancelled")
            (should-not (string-search "Request interrupted" (alcove-test--text)))
            (should (equal (alcove--prompt-text) ""))))
      (dolist (buffer (alcove--popups)) (kill-buffer buffer))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory dir t))))

(defun alcove-test--resume-into (here other)
  "From the popup HERE, resume the session that the popup OTHER has open.
OTHER stands for a second popup of the same project, as 0.4 left behind."
  (with-current-buffer here (alcove-resume))
  (let ((id (with-current-buffer (alcove-test--list)
              (cadr (nth (alcove-list--index) alcove-list--choices)))))
    (with-current-buffer other (setq alcove--session id))
    (puthash id other alcove--sessions)
    (alcove-test--choose)))

(ert-deftest alcove-resume-moves-the-popup-that-has-the-session ()
  "Choosing a session that another popup has open puts that popup in this
one's place and closes this one, so one popup is left."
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
               (window (get-buffer-window here t))
               (other (alcove--create 'claude dir)))
          (alcove-test--wait (lambda () (with-current-buffer here
                                         (memq alcove--state '(failed ready))))
                            "the popup")
          (alcove-test--resume-into here other)
          (should-not (buffer-live-p here))
          (should (equal (alcove--popups) (list other)))
          (should (eq (window-buffer window) other)))
      (dolist (buffer (alcove--popups)) (kill-buffer buffer))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory dir t))))

(ert-deftest alcove-resume-leaves-no-popup-when-it-cant ()
  "A popup opened only to list sessions goes away when there are none to
list: the agent can't list them, or none were made in this project."
  (let* ((dir (alcove-test--project))
         (elsewhere (alcove-test--project))
         (alcove--connections nil)
         (alcove--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (pcase-dolist (`(,agent ,transcript ,complaint)
                       '((cline "cline-error" "list its sessions")
                         (claude "claude-load" "No earlier Claude Code sessions")))
          (let ((alcove-agents (list (alcove-test--fake agent transcript elsewhere)))
                (alcove-default-agent agent))
            (with-temp-buffer
              (setq default-directory (file-name-as-directory dir))
              (should (string-search complaint (cadr (should-error (alcove-resume))))))
            (should-not (alcove--popups))))
      (dolist (buffer (alcove--popups)) (kill-buffer buffer))
      (pcase-dolist (`(,_ . ,conn) alcove--connections) (alcove-acp-stop conn))
      (delete-directory dir t)
      (delete-directory elsewhere t))))

(ert-deftest alcove-history-shows-every-turn-in-full ()
  "C-c C-l shows all turns in full above your prompt, which is left as it
was; C-c C-l again brings back the usual view."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (should-error (alcove-toggle-history) :type 'user-error)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (alcove-test--answer "Allow once")
      (alcove-test--finish)
      (alcove-test--send (nth 2 alcove-test--prompts))
      (alcove-test--request)
      (alcove-test--answer "Allow once")
      (alcove-test--finish)
      (goto-char (point-max))
      (insert "a draft")
      (let ((usual (alcove-test--text))
            (thought (cl-loop for turn in alcove--log
                              thereis (cl-loop for block in (alcove-turn-blocks turn)
                                               when (eq (alcove-turn-block-kind block) 'thought)
                                               return (string-trim (alcove-turn--text block))))))
        (should-not (string-search (nth 0 alcove-test--prompts) usual))
        (alcove-toggle-history)
        (should (string-search "full history" (alcove--mode-line)))
        ;; Every prompt, whole thoughts, commands and what they printed,
        ;; and your answers.
        (dolist (prompt (seq-take alcove-test--prompts 3))
          (should (string-search prompt (alcove-test--text))))
        (should (string-search thought (alcove-test--text)))
        (alcove-test--should-show "$ echo alcove-$((40+2))\n    alcove-42"
                                 "? notes.txt → Allow once" "Wrote file successfully.")
        ;; The last exchange is there in full, so its short form is hidden.
        (should (overlay-get alcove--compact-overlay 'invisible))
        (should (equal (alcove--prompt-text) "a draft"))
        (alcove-toggle-history)
        (should (equal (alcove-test--text) usual))
        (should (equal (alcove--prompt-text) "a draft"))
        (should-not (string-search "full history" (alcove--mode-line)))))))

(ert-deftest alcove-history-stays-through-the-next-turn ()
  "With the full history shown, the next turn runs below it, and joins it."
  (alcove-test--with-agent (opencode "opencode-session")
    (with-current-buffer (alcove-test--open dir)
      (alcove-test--send (nth 0 alcove-test--prompts))
      (alcove-test--finish)
      (alcove-toggle-history)
      (alcove-test--send (nth 1 alcove-test--prompts))
      (alcove-test--request)
      (should (string-search (nth 0 alcove-test--prompts) (alcove-test--text)))
      (alcove-test--answer "Allow once")
      (alcove-test--finish)
      (should alcove--history-shown)
      (should (= (length alcove--log) 2))
      (alcove-test--should-show (nth 0 alcove-test--prompts) "? notes.txt → Allow once"))))

(ert-deftest alcove-history-says-when-turns-were-compacted ()
  "A session Claude Code compacted replays only its summary, and says so;
long text folds, and RET on the fold shows the rest."
  (let* ((summary (concat "This session is being continued from a previous conversation "
                          "that ran out of context.\nSummary:\n"
                          (mapconcat #'number-to-string (number-sequence 1 30) "\n")))
         (turn (alcove-turn-create :prompt summary :started nil :finished t
                                  :stop-reason "end_turn")))
    (alcove-turn-update turn '(:sessionUpdate "agent_message_chunk" :messageId "m"
                              :content (:type "text" :text "Carrying on.")))
    (with-temp-buffer
      (insert (alcove--full-turn turn "/p" 70 "Claude Code"))
      (should (string-search "Earlier turns were compacted; Claude Code kept only this summary"
                             (buffer-string)))
      (should (string-search "Carrying on." (buffer-string)))
      (should-not (string-search "\n  30\n" (buffer-string)))
      (goto-char (point-min))
      (search-forward "more lines")
      (alcove-turn-unfold (point))
      (should (string-search "\n  30\n" (buffer-string))))))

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
        (cl-letf (((symbol-function 'alcove-cancel) (lambda () (interactive) (setq ran t))))
          (alcove-keys)
          (setq shown (alcove-test--choose "Hide the popup")))
        (dolist (text '("Model" "C-c C-m" "Effort" "C-c C-e" "Full history" "C-c C-l"
                        "New session" "C-c C-n" "Resume a session" "Hide the popup"
                        "C-c C-k" "Select a region before"))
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
      (alcove-test--answer "Allow once")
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
      (alcove-test--answer "Allow once")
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
      (alcove-select-model)
      (should (string-search "Model · 6 models" (alcove-test--choose "Big Pickle")))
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
      (alcove-test--answer "Allow once")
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
(declare-function evil-insert-state "evil-states")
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

(defmacro alcove-test--with-evil (&rest body)
  "Run BODY with Evil on, if Evil can be loaded; skip the test if not."
  (declare (indent 0))
  `(progn
     (skip-unless (require 'evil nil t))
     (let ((evil-mode-was evil-mode))
       (evil-mode 1)
       (unwind-protect (progn ,@body)
         (unless evil-mode-was (evil-mode -1))))))

(ert-deftest alcove-evil-moves-to-a-permission-option ()
  "With Evil, a request puts the cursor on its first option in normal state;
j moves to the next, RET chooses it, and insert state comes back after."
  (alcove-test--with-evil
    (alcove-test--with-agent (opencode "opencode-session")
      (with-current-buffer (alcove-test--open dir)
        (alcove-test--send (nth 0 alcove-test--prompts))
        (alcove-test--finish)
        (evil-insert-state)
        (alcove-test--send (nth 1 alcove-test--prompts))
        (alcove-test--request)
        (should (eq evil-state 'normal))
        (should (equal (plist-get (get-text-property (point) 'alcove-option) :name)
                       "Allow once"))
        (execute-kbd-macro "j")
        (should (equal (plist-get (get-text-property (point) 'alcove-option) :name)
                       "Always allow"))
        (execute-kbd-macro (kbd "RET"))
        (should-not (alcove-turn-requests alcove--turn))
        (should (eq evil-state 'insert))
        (alcove-test--finish)))))

(ert-deftest alcove-evil-moves-in-lists ()
  "With Evil, a list is in motion state: j, k, G and gg move, RET chooses, q cancels."
  (alcove-test--with-evil
    (alcove-test--with-agent (opencode "opencode-session")
      (with-current-buffer (alcove-test--open dir)
        (let (chosen)
          (alcove--choose "Pick" '(("One" 1) ("Two" 2) ("Three" 3) ("Four" 4))
                         :then (lambda (value) (setq chosen value)))
          (with-current-buffer (alcove-test--list)
            (should (eq evil-state 'motion))
            (execute-kbd-macro "G")
            (should (looking-at-p "Four"))
            (execute-kbd-macro "gg")
            (should (looking-at-p "One"))
            (execute-kbd-macro "jj")
            (should (looking-at-p "Three"))
            (execute-kbd-macro (kbd "RET")))
          (should (eq chosen 3))
          (alcove--choose "Pick" '(("One" 1) ("Two" 2))
                         :then (lambda (value) (setq chosen value))
                         :cancel (lambda () (setq chosen 'cancelled)))
          (with-current-buffer (alcove-test--list)
            (execute-kbd-macro "q"))
          (should (eq chosen 'cancelled)))))))

(provide 'alcove-test)
;;; alcove-test.el ends here
