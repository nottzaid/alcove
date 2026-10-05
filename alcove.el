;;; alcove.el --- Ask a coding agent something, in a popup  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;; Author: nottzaid
;; Version: 0.3.1
;; Package-Requires: ((emacs "30.1"))
;; Keywords: tools, convenience
;; URL: https://github.com/nottzaid/alcove

;; This file is not part of GNU Emacs.

;;; Commentary:

;; alcove opens a small popup where you write a prompt for a coding
;; agent and watch it work: OpenCode, Claude Code, Codex, Cline, or any
;; other agent that speaks the Agent Client Protocol.  While the agent
;; works, the popup shows its reasoning, the tools it runs and any
;; permission it asks for; when it finishes, all that gives way to its
;; answer and a line saying what it changed.  Write below the answer to
;; follow up.
;;
;; M-x alcove opens the current project's popup, or hides it when it is
;; in front.  M-x alcove-resume picks up an earlier session.  In the
;; popup, C-c C-c (or Evil's :w) sends, and C-c C-k stops the agent or
;; puts the popup away.  See the README for the rest.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'alcove-acp)
(require 'alcove-turn)
(require 'alcove-frame)

(defconst alcove-version "0.3.1"
  "The version of alcove.")

(defgroup alcove nil
  "Ask coding agents things in a popup."
  :group 'tools
  :prefix "alcove-")

;;;; Options

(defcustom alcove-agents
  '((opencode :name "OpenCode" :command ("opencode" "acp")
              :login "opencode auth login"
              :install "see https://opencode.ai")
    (claude :name "Claude Code" :command ("claude-agent-acp")
            :login "claude, then /login"
            :install "npm install -g @agentclientprotocol/claude-agent-acp")
    (codex :name "Codex" :command ("codex-acp")
           :login "codex login"
           :install "npm install -g @agentclientprotocol/codex-acp")
    (cline :name "Cline" :command ("cline" "--acp")
           :login "cline auth"
           :install "npm install -g cline"))
  "The agents alcove can talk to.
Each entry is (AGENT . PROPERTIES): AGENT is a symbol and PROPERTIES a
plist with these keys:

  :name     how popups name the agent
  :command  the program and arguments that start it speaking ACP
  :login    the command that signs in to it, offered when it asks
  :install  how to install it, offered when it is missing

Any program that speaks the Agent Client Protocol can be added."
  :type '(alist :key-type symbol :value-type (plist :value-type sexp)))

(defcustom alcove-session-options nil
  "Options to set in every new session, by agent.
Each entry is (AGENT . OPTIONS), where OPTIONS is an alist of option ids
and values, such as ((claude (\"model\" . \"haiku\"))).  In a popup,
\\[alcove-set-option] lists the options an agent offers."
  :type '(alist :key-type symbol
                :value-type (alist :key-type string :value-type sexp)))

(defcustom alcove-default-agent nil
  "The agent for new popups; nil means the one you used last."
  :type '(choice (const :tag "The last one used" nil) symbol))

(defcustom alcove-reveal-on-request t
  "Whether a hidden popup comes back when its agent asks permission."
  :type 'boolean)

(defcustom alcove-notify t
  "Whether to send a desktop notification when a hidden popup's agent is done."
  :type 'boolean)

;;;; Faces

(defface alcove-mode-line-agent '((t :inherit bold))
  "The agent's name in the mode line."
  :group 'alcove)

;;;; State

(defvar alcove--connections nil
  "Alist of (AGENT . CONNECTION) for running agents.")

(defvar alcove--waiting nil
  "Alist of (AGENT . CALLBACKS) for agents still starting.
Each callback is a cons of an on-ready and an on-error function.")

(defvar alcove--sessions (make-hash-table :test #'equal)
  "Map from session id to the popup buffer showing it.")

(defvar alcove--last-agent nil
  "The agent used most recently.")

(defvar alcove--preferences nil
  "Alist of (AGENT . OPTIONS): option values you chose, reused for new sessions.")

(defvar alcove--ticker nil
  "Timer animating busy popups.")

(defvar-local alcove--agent nil "The agent behind this popup.")
(defvar-local alcove--conn nil "The connection to this popup's agent.")
(defvar-local alcove--session nil "This popup's session id.")
(defvar-local alcove--root nil "The project directory this popup works in.")
(defvar-local alcove--state nil
  "Where this popup's session stands.
One of `starting', `loading', `reviving', `ready' or `failed'.")
(defvar-local alcove--problem nil "Why the session failed, as text.")
(defvar-local alcove--options nil "The session's configuration options.")
(defvar-local alcove--usage nil "The latest usage report from the agent.")
(defvar-local alcove--turn nil "The current or most recent turn.")
(defvar-local alcove--queued nil "Prompt text waiting for the session to be ready.")
(defvar-local alcove--history nil "Turns replayed while loading a session, newest first.")
(defvar-local alcove--context nil "Regions to send with the next prompt.")
(defvar-local alcove--prompt-start nil "Where the prompt being written begins.")
(defvar-local alcove--live-start nil "Where the agent's reply begins during a turn.")
(defvar-local alcove--status-block nil "The placeholder shown before the agent replies.")
(defvar-local alcove--prompt-overlay nil "Overlay marking the prompt being written.")
(defvar-local alcove--placeholder nil "Overlay showing the hint in an empty prompt.")

;;;; Agents and connections

(defun alcove--spec (agent)
  "Return the properties of AGENT from `alcove-agents'."
  (or (alist-get agent alcove-agents)
      (user-error "No agent called `%s' in `alcove-agents'" agent)))

(defun alcove--agent-name (agent)
  "Return AGENT's display name."
  (or (plist-get (alist-get agent alcove-agents) :name)
      (capitalize (symbol-name agent))))

(defun alcove--installed-p (agent)
  "Return non-nil if AGENT's program can be found."
  (executable-find (car (plist-get (alcove--spec agent) :command))))

(defun alcove--read-agent (&optional prompt)
  "Ask which agent to use, with PROMPT."
  (let* ((names (mapcar (lambda (entry) (cons (alcove--agent-name (car entry)) (car entry)))
                        alcove-agents))
         (annotate (lambda (name)
                     (let ((agent (cdr (assoc name names))))
                       (propertize
                        (if (alcove--installed-p agent)
                            (concat "  " (string-join (plist-get (alcove--spec agent) :command) " "))
                          (concat "  not found: " (plist-get (alcove--spec agent) :install)))
                        'face 'completions-annotations))))
         (default (and alcove--last-agent (alcove--agent-name alcove--last-agent)))
         (choice (completing-read
                  (format-prompt (or prompt "Agent") default)
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata (category . alcove-agent)
                                   (annotation-function . ,annotate))
                      (complete-with-action action names string pred)))
                  nil t nil nil default)))
    (cdr (assoc choice names))))

(defun alcove--default-agent ()
  "Return the agent for a new popup, asking the first time."
  (or alcove-default-agent alcove--last-agent (alcove--read-agent)))

(defun alcove--client-info ()
  "Return what alcove tells agents about itself."
  (list :name "alcove" :title "alcove" :version alcove-version))

(defun alcove--connect (agent on-ready on-error)
  "Call ON-READY with a ready connection to AGENT, starting it if needed.
ON-ERROR is called with a description if that fails."
  (let ((conn (alist-get agent alcove--connections)))
    (cond
     ((and (alcove-acp-live-p conn) (alcove-acp-ready conn))
      (funcall on-ready conn))
     ((alcove-acp-live-p conn)
      (push (cons on-ready on-error) (alist-get agent alcove--waiting)))
     ((not (alcove--installed-p agent))
      (funcall on-error
               (format-message
                (concat "Can't find `%s' on `exec-path'. Install %s (%s), "
                        "or add its directory to `exec-path'")
                (car (plist-get (alcove--spec agent) :command)) (alcove--agent-name agent)
                (plist-get (alcove--spec agent) :install))))
     (t
      (setf (alist-get agent alcove--waiting) (list (cons on-ready on-error)))
      (condition-case err
          (setf (alist-get agent alcove--connections)
                (alcove-acp-start
                 :name (symbol-name agent)
                 :command (plist-get (alcove--spec agent) :command)
                 :client-info (alcove--client-info)
                 :client-capabilities '(:fs (:readTextFile t :writeTextFile t)
                                        :terminal :false)
                 :on-request #'alcove--on-request
                 :on-notification #'alcove--on-notification
                 :on-exit (lambda (conn why) (alcove--on-exit agent conn why))
                 :on-ready (lambda (conn) (alcove--release agent conn nil))
                 :on-error (lambda (err)
                             (alcove--release agent nil (alcove-acp-error-text err)))))
        (error (alcove--release agent nil (error-message-string err))))))))

(defun alcove--release (agent conn problem)
  "Hand CONN, or PROBLEM, to everything waiting for AGENT."
  (let ((callbacks (reverse (alist-get agent alcove--waiting))))
    (setf (alist-get agent alcove--waiting nil t) nil)
    (dolist (callback callbacks)
      (if conn
          (funcall (car callback) conn)
        (funcall (cdr callback) problem)))))

(defun alcove--agent-of (conn)
  "Return the agent CONN talks to."
  (car (rassq conn alcove--connections)))

(defun alcove--on-exit (agent conn why)
  "Clean up after AGENT's process CONN ended, as WHY says."
  (when (eq (alist-get agent alcove--connections) conn)
    (setf (alist-get agent alcove--connections nil t) nil))
  (let* ((detail (alcove-acp-stderr-tail conn 3))
         (problem (concat (format "%s stopped (%s)" (alcove--agent-name agent) why)
                          (if (and detail (not (string-empty-p detail)))
                              (concat "\n" detail) ""))))
    (alcove--release agent nil problem)
    (dolist (buffer (alcove--popups))
      (with-current-buffer buffer
        (when (eq alcove--conn conn)
          (setq alcove--conn nil)
          (when (alcove-turn-running-p alcove--turn)
            (alcove--finish-turn nil problem)))))))

(defun alcove--capability (conn &rest path)
  "Return CONN's agent capability at PATH, or nil if it lacks it.
ACP announces many capabilities as empty objects, which count."
  (let ((value (alcove-acp-agent-capabilities conn))
        (present t))
    (dolist (key path)
      (setq present (and present (plist-member value key))
            value (plist-get value key)))
    (and present (not (eq value :false)) (or value t))))

;;;; Popups

(defun alcove--popups ()
  "Return all live popup buffers, most recently used first."
  (cl-remove-if-not (lambda (buffer)
                      (eq (buffer-local-value 'major-mode buffer) 'alcove-mode))
                    (buffer-list)))

(defun alcove--project-root ()
  "Return the directory a popup opened from here should work in."
  (directory-file-name
   (expand-file-name (if-let* ((project (project-current)))
                         (project-root project)
                       default-directory))))

(defun alcove--project-popup (root)
  "Return the most recently used popup working in ROOT."
  (cl-find root (alcove--popups) :key (lambda (b) (buffer-local-value 'alcove--root b))
           :test #'equal))

(defun alcove--frame-title ()
  "Return the title for this popup's frame."
  (format "%s · %s" alcove-frame-title (file-name-nondirectory alcove--root)))

(defun alcove--create (agent root)
  "Return a new popup buffer for AGENT working in ROOT."
  (let ((buffer (generate-new-buffer
                 (format "*alcove: %s (%s)*" (file-name-nondirectory root)
                         (alcove--agent-name agent)))))
    (with-current-buffer buffer
      (alcove-mode)
      (setq alcove--agent agent
            alcove--root root
            default-directory (file-name-as-directory root))
      (alcove--compose))
    (setq alcove--last-agent agent)
    buffer))

(defun alcove--show (buffer)
  "Show BUFFER's popup, select it and make it current."
  (alcove-frame-show buffer (with-current-buffer buffer (alcove--frame-title)))
  (set-buffer buffer)
  (goto-char (point-max)))

;;;; The prompt

(defun alcove--placeholder-text ()
  "Return the hint shown in an empty prompt."
  (let ((send (if (bound-and-true-p evil-local-mode) ":w" "C-c C-c"))
        (close (if (bound-and-true-p evil-local-mode) ":q" "C-c C-k")))
    (concat (propertize (format "Ask %s" (alcove--agent-name alcove--agent))
                        'face 'alcove-placeholder 'cursor t)
            (propertize (format "   %s sends · %s closes" send close)
                        'face 'alcove-placeholder))))

(defun alcove--prompt-bar ()
  "Return the bar drawn beside your prompt.
On graphical displays the bar is a thin stretch of colour.  A stretch
fills its line to the full height, so the lines of a prompt join into
one unbroken bar.  Text terminals get a box-drawing character."
  (if (display-graphic-p)
      (concat (propertize " " 'display '(space :width 0.25)
                          'face '(:inherit alcove-prompt-bar :inverse-video t))
              (propertize " " 'display '(space :width 1.75)))
    (propertize (concat (alcove-turn-glyph 'bar) " ") 'face 'alcove-prompt-bar)))

(defun alcove--compose ()
  "Set up an empty prompt at the end of the buffer."
  (let ((end (point-max)))
    (setq alcove--prompt-start (copy-marker end))
    (if (overlayp alcove--prompt-overlay)
        (move-overlay alcove--prompt-overlay end end)
      (setq alcove--prompt-overlay (make-overlay end end nil nil t))
      (overlay-put alcove--prompt-overlay 'line-prefix (alcove--prompt-bar))
      (overlay-put alcove--prompt-overlay 'wrap-prefix (alcove--prompt-bar)))
    (alcove--update-placeholder)))

(defun alcove--prompt-text ()
  "Return the prompt being written, trimmed."
  (string-trim (buffer-substring-no-properties alcove--prompt-start (point-max))))

(defun alcove--update-placeholder (&rest _)
  "Show the hint when the prompt is empty, and hide it otherwise."
  (when (markerp alcove--prompt-start)
    (let ((empty (and (= alcove--prompt-start (point-max))
                      (not (alcove-turn-running-p alcove--turn)))))
      (cond
       ((and empty (not (overlayp alcove--placeholder)))
        (setq alcove--placeholder (make-overlay (point-max) (point-max)))
        (overlay-put alcove--placeholder 'before-string (alcove--prompt-bar))
        (overlay-put alcove--placeholder 'after-string (alcove--placeholder-text)))
       ((and empty (overlayp alcove--placeholder))
        (move-overlay alcove--placeholder (point-max) (point-max))
        (overlay-put alcove--placeholder 'after-string (alcove--placeholder-text)))
       ((and (not empty) (overlayp alcove--placeholder))
        (delete-overlay alcove--placeholder)
        (setq alcove--placeholder nil))))))

;;;; Context

(defun alcove--region-context ()
  "Return the active region as context to send, and deactivate it."
  (when (use-region-p)
    (let* ((start (region-beginning))
           (end (region-end))
           (last (if (and (> end start) (eq (char-before end) ?\n)) (1- end) end)))
      (prog1 (list :path (and buffer-file-name (expand-file-name buffer-file-name))
                   :name (buffer-name)
                   :from (line-number-at-pos start t)
                   :to (line-number-at-pos last t)
                   :text (buffer-substring-no-properties start end))
        (deactivate-mark)))))

(defun alcove--context-label (context)
  "Return a short name for CONTEXT."
  (let ((name (if-let* ((path (plist-get context :path)))
                  (file-relative-name path alcove--root)
                (plist-get context :name)))
        (from (plist-get context :from))
        (to (plist-get context :to)))
    (if (= from to) (format "%s:%d" name from) (format "%s:%d-%d" name from to))))

(defun alcove--update-header ()
  "Show the context waiting to be sent, if any, in the header line."
  (setq header-line-format
        (when alcove--context
          (concat " " (propertize "with" 'face 'alcove-summary) " "
                  (mapconcat (lambda (c) (propertize (alcove--context-label c) 'face 'alcove-code))
                             (reverse alcove--context) ", ")
                  "   " (propertize "C-c C-x drops it" 'face 'alcove-summary)))))

(defun alcove--add-context (context)
  "Attach CONTEXT to the next prompt."
  (push context alcove--context)
  (alcove--update-header))

(defun alcove-clear-context ()
  "Stop sending the attached regions with the next prompt."
  (interactive nil alcove-mode)
  (setq alcove--context nil)
  (alcove--update-header)
  (message "Context dropped"))

(defun alcove--prompt-blocks (text)
  "Return the ACP prompt for TEXT and the attached context."
  (let ((embedded (eq t (alcove--capability alcove--conn :promptCapabilities :embeddedContext))))
    (vconcat
     (list (list :type "text" :text text))
     (mapcar
      (lambda (context)
        (let ((uri (if-let* ((path (plist-get context :path)))
                       (format "file://%s#L%d-%d" path (plist-get context :from)
                               (plist-get context :to))
                     (format "untitled:%s" (plist-get context :name)))))
          (if embedded
              (list :type "resource"
                    :resource (list :uri uri :mimeType "text/plain"
                                    :text (plist-get context :text)))
            (list :type "text"
                  :text (format "%s:\n```\n%s\n```" (alcove--context-label context)
                                (string-trim-right (plist-get context :text)))))))
      (reverse alcove--context)))))

;;;; Sessions

(defun alcove--open-session (&optional session-id)
  "Connect this popup to its agent and open a session.
Create one, or resume SESSION-ID quietly when given."
  (let ((buffer (current-buffer)))
    (setq alcove--state (if session-id 'reviving 'starting)
          alcove--problem nil)
    (alcove--tick-soon)
    (alcove--connect
     alcove--agent
     (lambda (conn)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq alcove--conn conn)
           (if session-id
               (alcove--revive conn session-id)
             (alcove-acp-request conn "session/new"
                                (list :cwd alcove--root :mcpServers [])
                                (lambda (result) (alcove--opened buffer result))
                                (lambda (err) (alcove--failed buffer (alcove-acp-error-text err))))))))
     (lambda (problem) (alcove--failed buffer problem)))))

(defun alcove--revive (conn session-id)
  "Pick SESSION-ID up again on CONN without replaying it."
  (let ((buffer (current-buffer))
        (params (list :sessionId session-id :cwd alcove--root :mcpServers [])))
    (puthash session-id buffer alcove--sessions)
    (cond
     ((alcove--capability conn :sessionCapabilities :resume)
      (alcove-acp-request conn "session/resume" params
                         (lambda (result) (alcove--opened buffer result session-id))
                         (lambda (err) (alcove--failed buffer (alcove-acp-error-text err)))))
     ((eq t (alcove--capability conn :loadSession))
      (alcove-acp-request conn "session/load" params
                         (lambda (result) (alcove--opened buffer result session-id))
                         (lambda (err) (alcove--failed buffer (alcove-acp-error-text err)))))
     (t (setq alcove--session nil)
        (alcove-acp-request conn "session/new" (list :cwd alcove--root :mcpServers [])
                           (lambda (result) (alcove--opened buffer result))
                           (lambda (err) (alcove--failed buffer (alcove-acp-error-text err))))))))

(defun alcove--opened (buffer result &optional session-id)
  "Record the session described by RESULT in BUFFER, then apply preferences.
SESSION-ID names a session that was resumed rather than created."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((id (or session-id (plist-get result :sessionId))))
        (setq alcove--session id)
        (puthash id buffer alcove--sessions)
        (when (plist-member result :configOptions)
          (setq alcove--options (plist-get result :configOptions)))
        (alcove--apply-preferences
         (if session-id nil (alcove--wanted-options))
         (lambda ()
           (setq alcove--state 'ready)
           (force-mode-line-update)
           (alcove--flush)))))))

(defun alcove--wanted-options ()
  "Return the options to set in a new session, as (ID . VALUE) pairs."
  (let ((wanted (copy-alist (alist-get alcove--agent alcove-session-options))))
    (pcase-dolist (`(,id . ,value) (alist-get alcove--agent alcove--preferences))
      (setf (alist-get id wanted nil nil #'equal) value))
    wanted))

(defun alcove--apply-preferences (wanted then)
  "Set each of WANTED that the session offers and lacks, then call THEN.
Options can depend on each other, so they are set one at a time."
  (let* ((buffer (current-buffer))
         (pair (cl-find-if (lambda (pair)
                             (let ((option (alcove--option (car pair))))
                               (and option
                                    (not (equal (plist-get option :currentValue) (cdr pair))))))
                           wanted)))
    (if (null pair)
        (funcall then)
      (alcove--set-option-value
       (car pair) (cdr pair)
       (lambda ()
         (with-current-buffer buffer
           (alcove--apply-preferences (remove pair wanted) then)))))))

(defun alcove--failed (buffer problem)
  "Note in BUFFER that its session couldn't be opened, because of PROBLEM."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq alcove--state 'failed
            alcove--problem (alcove--explain problem))
      (if (or alcove--queued (alcove-turn-running-p alcove--turn))
          (alcove--finish-turn nil alcove--problem)
        (message "alcove: %s" alcove--problem))
      (setq alcove--queued nil)
      (force-mode-line-update))))

(defun alcove--explain (problem)
  "Return PROBLEM with advice on signing in, when that is what it's about."
  (let ((login (plist-get (alcove--spec alcove--agent) :login)))
    (if (and login (string-match-p "auth\\|log ?in\\|sign ?in\\|credential" problem))
        (format-message "%s. Sign in with `%s' in a terminal, then send again."
                        (string-trim-right problem "[.[:space:]]+") login)
      problem)))

(defun alcove--option (id)
  "Return the session option ID, or the first option in category ID."
  (or (cl-find id alcove--options :key (lambda (o) (plist-get o :id)) :test #'equal)
      (cl-find id alcove--options :key (lambda (o) (plist-get o :category)) :test #'equal)))

(defun alcove--tidy-name (name)
  "Return NAME without a provider prefix, starting with a capital.
OpenCode, for one, calls its models \"OpenCode Zen/Big Pickle\" and
its modes \"build\"."
  (let ((name (car (last (split-string name "/" t " ")))))
    (if (string-match-p "\\`[[:lower:]]" name)
        (concat (upcase (substring name 0 1)) (substring name 1))
      name)))

(defun alcove--option-label (id)
  "Return a short name for the current value of the option ID."
  (when-let* ((option (alcove--option id)))
    (let* ((value (plist-get option :currentValue))
           (choice (cl-find value (plist-get option :options)
                            :key (lambda (o) (plist-get o :value)) :test #'equal)))
      (cond (choice (alcove--tidy-name (plist-get choice :name)))
            ((eq value t) (concat (plist-get option :name) " on"))
            ((memq value '(nil :false)) nil)
            (t (alcove--tidy-name (format "%s" value)))))))

(defun alcove--set-option-value (id value &optional then)
  "Set the session option ID to VALUE, then call THEN."
  (let ((buffer (current-buffer)))
    (alcove-acp-request
     alcove--conn "session/set_config_option"
     (list :sessionId alcove--session :configId id :value value)
     (lambda (result)
       (with-current-buffer buffer
         (when (plist-member result :configOptions)
           (setq alcove--options (plist-get result :configOptions)))
         (force-mode-line-update)
         (when then (funcall then))))
     (lambda (err)
       (message "alcove: couldn't set %s: %s" id (alcove-acp-error-text err))
       (when then (with-current-buffer buffer (funcall then)))))))

;;;; Sending

(defun alcove--busy-p ()
  "Return non-nil while this popup's agent is working."
  (or (alcove-turn-running-p alcove--turn) alcove--queued))

(defun alcove-send ()
  "Send the prompt you wrote to the agent."
  (interactive nil alcove-mode)
  (when (alcove--busy-p)
    (user-error "%s is still working; %s stops it" (alcove--agent-name alcove--agent)
                (substitute-command-keys "\\[alcove-cancel]")))
  (let ((text (alcove--prompt-text)))
    (when (string-empty-p text)
      (user-error "Write something to send first"))
    (setq alcove--queued text)
    (alcove--begin-turn text)
    (if (and (eq alcove--state 'ready) (alcove-acp-live-p alcove--conn))
        (alcove--flush)
      (unless (memq alcove--state '(starting reviving))
        (alcove--open-session alcove--session)))))

(defun alcove--flush ()
  "Send the queued prompt, if there is one."
  (when-let* ((text alcove--queued))
    (let ((buffer (current-buffer))
          (blocks (alcove--prompt-blocks text)))
      (setq alcove--queued nil
            alcove--context nil)
      (alcove--update-header)
      (alcove--status (format "Waiting for %s" (alcove--agent-name alcove--agent)))
      (alcove-acp-request
       alcove--conn "session/prompt"
       (list :sessionId alcove--session :prompt blocks)
       (lambda (result)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (alcove--finish-turn (plist-get result :stopReason)))))
       (lambda (err)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (when (alcove-turn-running-p alcove--turn)
               (alcove--finish-turn nil (alcove--explain (alcove-acp-error-text err)))))))))))

(defun alcove--label ()
  "Return the agent and model, for the divider."
  (string-join (delq nil (list (alcove--agent-name alcove--agent) (alcove--option-label "model")))
               " · "))

(defun alcove--begin-turn (text)
  "Clear the popup down to the prompt TEXT and open the agent's reply."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (when (overlayp alcove--placeholder)
      (delete-overlay alcove--placeholder)
      (setq alcove--placeholder nil))
    (delete-overlay alcove--prompt-overlay)
    (insert (propertize text 'line-prefix (alcove--prompt-bar) 'wrap-prefix (alcove--prompt-bar))
            "\n\n" (alcove-turn-divider (alcove--label)))
    (setq alcove--live-start (point-marker)
          alcove--turn (alcove-turn-create :prompt text)
          alcove--status-block nil
          buffer-read-only t)
    (alcove--status (if (eq alcove--state 'ready)
                       (format "Waiting for %s" (alcove--agent-name alcove--agent))
                     (format "Starting %s" (alcove--agent-name alcove--agent))))
    (goto-char (point-max))
    (alcove--tick-soon)))

(defun alcove--status (text)
  "Show TEXT with a spinner until the agent replies."
  (when (alcove-turn-running-p alcove--turn)
    (if alcove--status-block
        (setf (alcove-turn-block-title alcove--status-block) text)
      (setq alcove--status-block (alcove-turn-block-create :kind 'status :title text)))
    (when (or (alcove-turn-block-marker alcove--status-block)
              (null (alcove-turn-blocks alcove--turn)))
      (alcove--draw-status))))

(defun alcove--draw-status ()
  "Draw the waiting line at the end of the reply."
  (let ((inhibit-read-only t)
        (block alcove--status-block)
        (text (concat "  " (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
                      (propertize (alcove-turn-block-title alcove--status-block)
                                  'face 'alcove-summary)
                      "\n")))
    (save-excursion
      (if-let* ((start (alcove-turn-block-marker block)))
          (progn (delete-region start (point-max)) (goto-char start))
        (goto-char (point-max))
        (setf (alcove-turn-block-marker block) (point-marker)))
      (insert text))))

(defun alcove--clear-status ()
  "Remove the waiting line once the agent has replied."
  (when-let* ((block alcove--status-block)
              (start (alcove-turn-block-marker block)))
    (let ((inhibit-read-only t))
      (delete-region start (point-max)))
    (set-marker start nil))
  (setq alcove--status-block nil))

;;;; Drawing the reply

(defun alcove--following-windows ()
  "Return the windows showing this popup with point at its end."
  (cl-remove-if-not (lambda (window) (>= (window-point window) (point-max)))
                    (get-buffer-window-list nil nil t)))

(defun alcove--follow (windows)
  "Keep WINDOWS at the end of the popup."
  (dolist (window windows)
    (set-window-point window (point-max)))
  (when (memq (selected-window) windows)
    (goto-char (point-max))))

(defun alcove--width ()
  "Return the width available for one line of the reply."
  (if-let* ((window (get-buffer-window nil t)))
      (window-max-chars-per-line window)
    70))

(defun alcove--next-marker (block)
  "Return where the block after BLOCK begins, if it has been drawn."
  (cl-loop for next in (cdr (memq block (alcove-turn-blocks alcove--turn)))
           thereis (alcove-turn-block-marker next)))

(defun alcove--draw (block &optional chunk)
  "Draw BLOCK, or just add CHUNK to the end of it when that's enough."
  (let ((inhibit-read-only t)
        (windows (alcove--following-windows)))
    (alcove--clear-status)
    (save-excursion
      (if (and chunk (alcove-turn-block-marker block)
               (eq (alcove-turn-block-kind block) 'message)
               (null (alcove--next-marker block)))
          (progn (goto-char (1- (point-max))) (insert chunk))
        (alcove--redraw block)))
    (alcove--follow windows)))

(defun alcove--redraw (block)
  "Replace BLOCK's text with how it should look now."
  (let* ((blocks (alcove-turn-blocks alcove--turn))
         (previous (cadr (memq block (reverse blocks))))
         (body (alcove-turn-block-string
                block t alcove--root (alcove--width)
                (and (eq (alcove-turn-block-kind block) 'request)
                     (alcove-turn-request-keys (alcove-turn-block-request block)))))
         (text (if (string-empty-p body) "" (concat (alcove-turn-separator previous block) body)))
         (next (alcove--next-marker block))
         (start (alcove-turn-block-marker block)))
    (if start
        (progn (delete-region start (or next (point-max)))
               (goto-char start))
      (goto-char (or next (point-max)))
      (setf (alcove-turn-block-marker block) (point-marker)))
    (insert text)
    (when next (set-marker next (point)))))

(defun alcove--erase (block)
  "Remove BLOCK from the turn and the popup."
  (when-let* ((start (alcove-turn-block-marker block)))
    (let ((inhibit-read-only t))
      (delete-region start (or (alcove--next-marker block) (point-max))))
    (set-marker start nil))
  (alcove-turn-remove alcove--turn block))

(defun alcove--finish-turn (stop-reason &optional problem)
  "End the turn and show its answer.
STOP-REASON is why the agent stopped; PROBLEM, if any, why it failed."
  (let ((turn alcove--turn)
        (windows (alcove--following-windows))
        (inhibit-read-only t))
    (setf (alcove-turn-finished turn) (float-time)
          (alcove-turn-stop-reason turn) stop-reason
          (alcove-turn-error turn) problem)
    (dolist (block (alcove-turn-requests turn))
      (alcove--answer block nil))
    (setq alcove--queued nil
          alcove--status-block nil)
    (delete-region alcove--live-start (point-max))
    (goto-char (point-max))
    (alcove--insert-outcome turn (alcove--refresh-buffers))
    (add-text-properties (point-min) (point-max)
                         '(read-only t front-sticky (read-only) rear-nonsticky t))
    (setq buffer-read-only nil)
    (alcove--compose)
    (alcove--follow windows)
    (alcove-request-mode -1)
    (force-mode-line-update)
    (alcove--notify-done turn)))

(defun alcove--insert-outcome (turn &optional unsaved)
  "Insert TURN's answer, any error, and what it did.
UNSAVED lists buffers whose files changed under unsaved edits."
  (let ((answer (alcove-turn-answer turn))
        (start (point)))
    (unless (string-empty-p answer)
      (insert answer "\n")
      (alcove-turn-fontify-markdown start (point)))
    (when-let* ((problem (alcove-turn-error turn)))
      (unless (string-empty-p answer) (insert "\n"))
      (insert (propertize (concat (alcove-turn-glyph 'failed) " " problem) 'face 'alcove-failed
                          'wrap-prefix "  ")
              "\n"))
    (when-let* ((summary (alcove-turn-summary turn alcove--root)))
      (insert "\n" summary "\n"))
    (dolist (file unsaved)
      (insert (propertize (format "%s %s changed, but its buffer has unsaved edits\n"
                                  (alcove-turn-glyph 'request)
                                  (file-relative-name file alcove--root))
                          'face 'alcove-request)))
    (insert "\n")))

(defun alcove--refresh-buffers ()
  "Revert unmodified buffers whose files changed during the turn.
Return the files of modified buffers that were left alone."
  (let ((root (file-name-as-directory alcove--root))
        unsaved)
    (dolist (buffer (buffer-list))
      (when-let* ((file (buffer-file-name buffer)))
        (when (and (string-prefix-p root (expand-file-name file))
                   (not (verify-visited-file-modtime buffer))
                   (file-exists-p file))
          (if (buffer-modified-p buffer)
              (push file unsaved)
            (with-current-buffer buffer
              (ignore-errors (revert-buffer t t t)))))))
    unsaved))

(defun alcove--notify-done (turn)
  "Tell you TURN is over when its popup isn't on screen."
  (unless (alcove-frame-visible-p (current-buffer))
    (let ((summary (format "%s %s in %s" (alcove--agent-name alcove--agent)
                           (if (alcove-turn-error turn) "failed" "finished")
                           (file-name-nondirectory alcove--root))))
      (if (and alcove-notify (require 'notifications nil t))
          (ignore-errors
            (notifications-notify :title summary
                                  :body (truncate-string-to-width
                                         (alcove-turn-answer turn) 200 nil nil "…")
                                  :app-name "Emacs"))
        (message "%s" summary)))))

;;;; Hearing from agents

(defun alcove--on-notification (_conn method params)
  "Handle the notification METHOD with PARAMS from an agent."
  (when (equal method "session/update")
    (when-let* ((buffer (gethash (plist-get params :sessionId) alcove--sessions))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (alcove--update (plist-get params :update))))))

(defun alcove--update (update)
  "Apply the session UPDATE to this popup."
  (pcase (plist-get update :sessionUpdate)
    ("config_option_update"
     (setq alcove--options (plist-get update :configOptions))
     (force-mode-line-update))
    ("current_mode_update"
     (when-let* ((option (alcove--option "mode")))
       (setq alcove--options
             (cons (plist-put (copy-sequence option) :currentValue
                              (plist-get update :currentModeId))
                   (remq option alcove--options))))
     (force-mode-line-update))
    ("usage_update"
     (setq alcove--usage update)
     (force-mode-line-update))
    ((or "available_commands_update" "session_info_update") nil)
    (_
     (cond
      ((eq alcove--state 'loading) (alcove--remember-history update))
      ((alcove-turn-running-p alcove--turn)
       (when-let* ((block (alcove-turn-update alcove--turn update)))
         (alcove--draw block (and (equal (plist-get update :sessionUpdate)
                                        "agent_message_chunk")
                                 (plist-get (plist-get update :content) :text)))))))))

(defun alcove--on-request (_conn method params reply)
  "Answer the agent's request METHOD with PARAMS through REPLY."
  (pcase method
    ("session/request_permission" (alcove--on-permission params reply))
    ("fs/read_text_file" (funcall reply (list :content (alcove--read-file params))))
    ("fs/write_text_file" (alcove--write-file params) (funcall reply nil))
    (_ (funcall reply nil (list :code -32601 :message (format "alcove can't %s" method))))))

;;;; Permission

(defvar-keymap alcove-request-mode-map
  :doc "Keys that answer a permission request."
  "o" #'alcove-answer "a" #'alcove-answer "r" #'alcove-answer "R" #'alcove-answer
  "1" #'alcove-answer "2" #'alcove-answer "3" #'alcove-answer "4" #'alcove-answer
  "5" #'alcove-answer "6" #'alcove-answer "7" #'alcove-answer "8" #'alcove-answer
  "9" #'alcove-answer)

(define-minor-mode alcove-request-mode
  "Answer the agent's permission request with a single key."
  :lighter nil
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

(defun alcove--on-permission (params reply)
  "Show the permission request in PARAMS in its popup; REPLY answers it."
  (let ((buffer (gethash (plist-get params :sessionId) alcove--sessions)))
    (if (not (and (buffer-live-p buffer)
                  (alcove-turn-running-p (buffer-local-value 'alcove--turn buffer))))
        (funcall reply (list :outcome (list :outcome "cancelled")))
      (with-current-buffer buffer
        (let ((block (alcove-turn-add-request alcove--turn (append params (list :reply reply)))))
          (alcove--draw block))
        (alcove-request-mode 1)
        (force-mode-line-update)
        (cond
         ((alcove-frame-selected-p buffer))
         (alcove-reveal-on-request
          (alcove-frame-reveal buffer (alcove--frame-title)))
         (t (message "%s is waiting for your permission in %s"
                     (alcove--agent-name alcove--agent) (buffer-name buffer))))))))

(defun alcove-answer (key)
  "Answer the oldest permission request with the option on KEY."
  (interactive (list (key-description (this-command-keys))) alcove-mode)
  (let* ((block (or (car (alcove-turn-requests alcove--turn))
                    (user-error "Nothing is waiting for an answer")))
         (option (cdr (assoc key (alcove-turn-request-keys (alcove-turn-block-request block))))))
    (unless option
      (user-error "No option on %s" key))
    (alcove--answer block (plist-get option :optionId))))

(defun alcove--answer (block option-id)
  "Answer the request in BLOCK with OPTION-ID, or cancel it when nil."
  (funcall (plist-get (alcove-turn-block-request block) :reply)
           (list :outcome (if option-id
                              (list :outcome "selected" :optionId option-id)
                            (list :outcome "cancelled"))))
  (alcove--erase block)
  (unless (alcove-turn-requests alcove--turn)
    (alcove-request-mode -1))
  (force-mode-line-update))

(defun alcove-answer-at-point (&optional event)
  "Answer the permission request with the option at point, or clicked in EVENT."
  (interactive (list last-nonmenu-event) alcove-mode)
  (let ((pos (if (mouse-event-p event) (posn-point (event-start event)) (point))))
    (alcove-answer (or (get-text-property pos 'alcove-key)
                      (user-error "No option here")))))

;;;; Files

(defun alcove--read-file (params)
  "Return the text of the file in PARAMS, as Emacs has it."
  (let* ((path (plist-get params :path))
         (line (plist-get params :line))
         (limit (plist-get params :limit))
         (buffer (find-buffer-visiting path)))
    (with-temp-buffer
      (if buffer
          (insert (with-current-buffer buffer
                    (save-restriction (widen) (buffer-substring-no-properties
                                               (point-min) (point-max)))))
        (insert-file-contents path))
      (goto-char (point-min))
      (let ((start (if line (progn (forward-line (1- line)) (point)) (point-min))))
        (when limit (forward-line limit))
        (buffer-substring-no-properties start (if limit (point) (point-max)))))))

(defun alcove--write-file (params)
  "Write the file in PARAMS, keeping a buffer visiting it in step.
A buffer with unsaved edits is left alone; the file changes anyway,
and the end of the turn says so."
  (let* ((path (plist-get params :path))
         (content (plist-get params :content))
         (buffer (find-buffer-visiting path)))
    (unless (file-name-absolute-p path)
      (error "Not an absolute path: %s" path))
    (make-directory (file-name-directory path) t)
    (if (and buffer (not (buffer-modified-p buffer))
             (verify-visited-file-modtime buffer))
        ;; Edit the buffer, then save it as is: point, marks and undo
        ;; survive, and no save hooks reformat what the agent wrote.
        (with-current-buffer buffer
          (let ((source (generate-new-buffer " *alcove write*"))
                (inhibit-read-only t)
                (inhibit-message t))
            (unwind-protect
                (save-restriction
                  (widen)
                  (with-current-buffer source (insert content))
                  (if (>= emacs-major-version 31)
                      (replace-region-contents (point-min) (point-max) source 1)
                    (with-no-warnings (replace-buffer-contents source 1)))
                  (write-region nil nil path nil t))
              (kill-buffer source))))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region content nil path nil 'silent)))
    (when-let* ((popup (gethash (plist-get params :sessionId) alcove--sessions))
                ((buffer-live-p popup)))
      (with-current-buffer popup
        (when alcove--turn
          (push path (alcove-turn-written alcove--turn)))))))

;;;; Resuming

(defun alcove--remember-history (update)
  "Collect UPDATE, replayed while loading a session."
  (let ((turn (car alcove--history)))
    (if (equal (plist-get update :sessionUpdate) "user_message_chunk")
        (let ((text (alcove-turn--chunk-text (plist-get update :content))))
          (when (or (null turn) (alcove-turn-blocks turn))
            (setq turn (alcove-turn-create :prompt "" :started nil))
            (push turn alcove--history))
          (when text
            (setf (alcove-turn-prompt turn) (concat (alcove-turn-prompt turn) text))))
      (unless turn
        (setq turn (alcove-turn-create :prompt "" :started nil))
        (push turn alcove--history))
      (alcove-turn-update turn update))))

(defun alcove--show-history ()
  "Show the last answered turn of the loaded session."
  (let ((turn (cl-find-if (lambda (turn) (not (string-empty-p (alcove-turn-answer turn))))
                          alcove--history))
        (inhibit-read-only t))
    (erase-buffer)
    (when turn
      (setf (alcove-turn-finished turn) t
            (alcove-turn-stop-reason turn) "end_turn")
      (insert (propertize (string-trim (alcove-turn-prompt turn))
                          'line-prefix (alcove--prompt-bar) 'wrap-prefix (alcove--prompt-bar))
              "\n\n" (alcove-turn-divider (alcove--label)))
      (alcove--insert-outcome turn)
      (add-text-properties (point-min) (point-max)
                           '(read-only t front-sticky (read-only) rear-nonsticky t)))
    (setq alcove--turn turn
          alcove--history nil)
    (alcove--compose)))

(defun alcove--load (session-id)
  "Load SESSION-ID into this popup and show its last exchange."
  (let ((buffer (current-buffer)))
    (setq alcove--state 'loading
          alcove--session session-id)
    (puthash session-id buffer alcove--sessions)
    (alcove--tick-soon)
    (alcove-acp-request
     alcove--conn "session/load"
     (list :sessionId session-id :cwd alcove--root :mcpServers [])
     (lambda (result)
       (with-current-buffer buffer
         (when (plist-member result :configOptions)
           (setq alcove--options (plist-get result :configOptions)))
         (setq alcove--state 'ready)
         (alcove--show-history)
         (force-mode-line-update)))
     (lambda (err) (alcove--failed buffer (alcove-acp-error-text err))))))

(defun alcove--connect-now (agent)
  "Return a ready connection to AGENT, waiting for it to start."
  (let (conn problem)
    (alcove--connect agent (lambda (c) (setq conn c)) (lambda (p) (setq problem p)))
    (with-local-quit
      (let ((reporter (make-progress-reporter
                       (format "Starting %s..." (alcove--agent-name agent)))))
        (while (not (or conn problem))
          (accept-process-output nil 0.05)
          (progress-reporter-update reporter))
        (progress-reporter-done reporter)))
    (or conn (user-error "%s" (or problem "Stopped")))))

(defun alcove--relative-time (iso)
  "Return how long ago the ISO 8601 time ISO was."
  (if-let* ((time (ignore-errors (date-to-time iso))))
      (let ((seconds (float-time (time-subtract nil time))))
        (cond ((< seconds 60) "just now")
              ((< seconds 3600) (format "%d min ago" (/ seconds 60)))
              ((< seconds 86400) (format "%d h ago" (/ seconds 3600)))
              (t (format "%d d ago" (/ seconds 86400)))))
    ""))

(defun alcove--read-session (conn root)
  "Ask which of ROOT's sessions on CONN to resume; return its id."
  (let* ((sessions (plist-get (alcove-acp-request-sync conn "session/list" (list :cwd root))
                              :sessions))
         (sessions (cl-remove-if-not (lambda (s) (equal (plist-get s :cwd) root)) sessions))
         (seen (make-hash-table :test #'equal))
         (choices
          (mapcar (lambda (session)
                    (let* ((title (string-trim (or (plist-get session :title) "Untitled")))
                           (n (cl-incf (gethash title seen 0)))
                           (label (if (> n 1) (format "%s <%d>" title n) title)))
                      (cons label session)))
                  sessions)))
    (unless choices
      (user-error "No earlier %s sessions in %s" (alcove--agent-name (alcove--agent-of conn))
                  (abbreviate-file-name root)))
    (plist-get
     (cdr (assoc (completing-read
                  "Resume: "
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata (category . alcove-session)
                                   (display-sort-function . identity)
                                   (annotation-function
                                    . ,(lambda (label)
                                         (propertize
                                          (concat "  " (alcove--relative-time
                                                        (plist-get (cdr (assoc label choices))
                                                                   :updatedAt)))
                                          'face 'completions-annotations))))
                      (complete-with-action action choices string pred)))
                  nil t)
                 choices))
     :sessionId)))

;;;; The mode line

(defun alcove--mode-line-status ()
  "Return the state shown at the right of the mode line."
  (let ((name (alcove--agent-name alcove--agent)))
    (cond
     ((and alcove--turn (alcove-turn-requests alcove--turn))
      (propertize (concat (alcove-turn-glyph 'request) " needs your answer") 'face 'alcove-request))
     ((alcove--busy-p)
      (concat (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
              (propertize (format "working %s" (alcove-turn--duration alcove--turn))
                          'face 'alcove-summary)))
     ((eq alcove--state 'starting)
      (concat (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
              (propertize (format "starting %s" name) 'face 'alcove-summary)))
     ((eq alcove--state 'loading)
      (concat (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
              (propertize "loading" 'face 'alcove-summary)))
     ((eq alcove--state 'failed)
      (propertize (concat (alcove-turn-glyph 'failed) " couldn't start") 'face 'alcove-failed))
     (t (alcove--usage-text)))))

(defun alcove--usage-text ()
  "Return how much of the context window the session uses, and its cost."
  (let* ((used (plist-get alcove--usage :used))
         (size (plist-get alcove--usage :size))
         (cost (plist-get (plist-get alcove--usage :cost) :amount)))
    (propertize
     (string-join
      (delq nil (list (and (numberp used) (numberp size) (> size 0)
                           (format "%d%% of context" (round (* 100.0 (/ (float used) size)))))
                      (and (numberp cost) (> cost 0) (format "$%.2f" cost))))
      "  ")
     'face 'alcove-summary)))

(defun alcove--mode-line ()
  "Return the popup's mode line."
  (let* ((parts (delq nil (list (alcove--option-label "model") (alcove--option-label "mode"))))
         (left (concat " " (propertize (alcove--agent-name alcove--agent) 'face 'alcove-mode-line-agent)
                       (mapconcat (lambda (part)
                                    (concat " " (alcove-turn-glyph 'dot) " "
                                            (truncate-string-to-width part 28 nil nil "…")))
                                  parts "")))
         (right (alcove--mode-line-status)))
    (concat (alcove--mode-line-escape left)
            (propertize " " 'display `(space :align-to (- right ,(1+ (string-width right)))))
            (alcove--mode-line-escape right))))

(defun alcove--mode-line-escape (string)
  "Escape the % signs in STRING, which the mode line reads as directives.
Each run of text keeps its face."
  (let ((pos 0) (runs nil))
    (while (< pos (length string))
      (let ((next (next-single-property-change pos 'face string (length string))))
        (push (propertize (string-replace "%" "%%" (substring-no-properties string pos next))
                          'face (get-text-property pos 'face string))
              runs)
        (setq pos next)))
    (apply #'concat (nreverse runs))))

(defun alcove--tick ()
  "Animate busy popups; stop when none are."
  (let ((busy nil))
    (dolist (buffer (alcove--popups))
      (with-current-buffer buffer
        (when (or (alcove--busy-p) (memq alcove--state '(starting loading reviving)))
          (setq busy t)
          (when (alcove-turn-running-p alcove--turn)
            (let ((windows (alcove--following-windows)))
              (when (and alcove--status-block (alcove-turn-block-marker alcove--status-block))
                (alcove--draw-status))
              (dolist (block (alcove-turn-blocks alcove--turn))
                (when (and (eq (alcove-turn-block-kind block) 'tool)
                           (equal (alcove-turn-block-status block) "in_progress"))
                  (let ((inhibit-read-only t))
                    (save-excursion (alcove--redraw block)))))
              (alcove--follow windows)))
          (force-mode-line-update))))
    (unless busy
      (cancel-timer alcove--ticker)
      (setq alcove--ticker nil))))

(defun alcove--tick-soon ()
  "Start animating busy popups."
  (unless alcove--ticker
    (setq alcove--ticker (run-with-timer 0.1 0.1 #'alcove--tick))))

;;;; The popup's major mode

(defvar-keymap alcove-mode-map
  :doc "Keys in an alcove popup."
  "C-c C-c" #'alcove-send
  "C-c C-k" #'alcove-cancel
  "C-c C-m" #'alcove-select-model
  "C-c C-o" #'alcove-set-option
  "C-c C-n" #'alcove-new-session
  "C-c C-r" #'alcove-resume
  "C-c C-x" #'alcove-clear-context)

(keymap-set alcove-turn-option-map "<mouse-1>" #'alcove-answer-at-point)
(keymap-set alcove-turn-option-map "RET" #'alcove-answer-at-point)

(defvar evil-ex-commands)
(declare-function evil-ex-define-cmd "evil-ex")
(declare-function evil-define-key* "evil-core")
(declare-function evil-set-initial-state "evil-core")
(declare-function evil-make-overriding-map "evil-core")
(declare-function notifications-notify "notifications")
(declare-function evil-normalize-keymaps "evil-core")

(define-derived-mode alcove-mode text-mode "alcove"
  "Write a prompt for a coding agent and read its answer.
\\<alcove-mode-map>
Send with \\[alcove-send] (or :w with Evil).  While the agent works,
\\[alcove-cancel] stops it; otherwise it puts the popup away, as does
:q.  :wq sends and puts the popup away; you get a notification when
the agent is done.  When the agent asks permission, answer with the
key shown beside each option.

\\{alcove-mode-map}"
  (setq-local word-wrap t
              truncate-lines nil
              ;; Even with `global-display-line-numbers-mode', a popup has none.
              display-line-numbers-type nil
              mode-line-format '(:eval (alcove--mode-line))
              header-line-format nil)
  (add-hook 'after-change-functions #'alcove--update-placeholder nil t)
  (add-hook 'kill-buffer-hook #'alcove--on-kill nil t)
  (when (boundp 'evil-ex-commands)
    (setq-local evil-ex-commands (copy-alist evil-ex-commands))
    (evil-ex-define-cmd "w[rite]" #'alcove-send)
    (evil-ex-define-cmd "wq" #'alcove-send-and-dismiss)
    (evil-ex-define-cmd "x[it]" #'alcove-send-and-dismiss)
    (evil-ex-define-cmd "q[uit]" #'alcove-dismiss)))

(with-eval-after-load 'evil
  (evil-set-initial-state 'alcove-mode 'insert)
  (evil-define-key* 'normal alcove-mode-map "q" #'alcove-dismiss)
  (evil-make-overriding-map alcove-request-mode-map))

(defun alcove--on-kill ()
  "Stop this popup's work when its buffer is killed."
  (when (and alcove--conn alcove--session (alcove-acp-live-p alcove--conn))
    (when (alcove--busy-p)
      (alcove-acp-notify alcove--conn "session/cancel" (list :sessionId alcove--session)))
    (when (alcove--capability alcove--conn :sessionCapabilities :close)
      (alcove-acp-request alcove--conn "session/close" (list :sessionId alcove--session)
                         #'ignore #'ignore)))
  (when alcove--turn
    (dolist (block (alcove-turn-requests alcove--turn))
      (funcall (plist-get (alcove-turn-block-request block) :reply)
               (list :outcome (list :outcome "cancelled")))))
  (when alcove--session
    (remhash alcove--session alcove--sessions))
  (alcove-frame-delete (current-buffer)))

;;;; Commands

(defun alcove--popup-buffer ()
  "Return the popup buffer the selected window shows, or signal."
  (if (derived-mode-p 'alcove-mode)
      (current-buffer)
    (user-error "Not in an alcove popup")))

;;;###autoload
(defun alcove (&optional choose-agent)
  "Open the current project's popup, or hide it if it's in front.
With an active region, attach the region to the next prompt.  With a
prefix argument CHOOSE-AGENT, start a new session and ask which agent
it should use."
  (interactive "P")
  (let* ((context (alcove--region-context))
         (root (alcove--project-root))
         (buffer (and (not choose-agent) (alcove--project-popup root))))
    (if (and buffer (not context) (alcove-frame-selected-p buffer))
        (alcove-dismiss)
      (unless buffer
        (setq buffer (alcove--create (if choose-agent (alcove--read-agent) (alcove--default-agent))
                                    root))
        (with-current-buffer buffer (alcove--open-session)))
      (when context
        (with-current-buffer buffer (alcove--add-context context)))
      (alcove--show buffer))))

;;;###autoload
(defun alcove-resume (&optional choose-agent)
  "Resume one of the current project's earlier sessions.
With a prefix argument CHOOSE-AGENT, ask which agent's sessions to list."
  (interactive "P")
  (let* ((root (if (derived-mode-p 'alcove-mode) alcove--root (alcove--project-root)))
         (agent (cond (choose-agent (alcove--read-agent "Resume a session of"))
                      ((derived-mode-p 'alcove-mode) alcove--agent)
                      (t (alcove--default-agent))))
         (conn (alcove--connect-now agent)))
    (unless (alcove--capability conn :sessionCapabilities :list)
      (user-error "%s can't list its sessions" (alcove--agent-name agent)))
    (let* ((session-id (alcove--read-session conn root))
           (existing (gethash session-id alcove--sessions))
           (buffer (if (buffer-live-p existing) existing (alcove--create agent root))))
      (unless (buffer-live-p existing)
        (with-current-buffer buffer
          (setq alcove--conn conn)
          (alcove--load session-id)))
      (alcove--show buffer))))

;;;###autoload
(defun alcove-toggle ()
  "Hide the popup you're in, or bring back the last one used."
  (interactive)
  (cond
   ((derived-mode-p 'alcove-mode) (alcove-dismiss))
   ((car (alcove--popups)) (alcove--show (car (alcove--popups))))
   (t (call-interactively #'alcove))))

(defun alcove-dismiss ()
  "Put the popup away; the agent keeps working."
  (interactive nil alcove-mode)
  (alcove-frame-hide (alcove--popup-buffer)))

(defun alcove-send-and-dismiss ()
  "Send the prompt and put the popup away."
  (interactive nil alcove-mode)
  (alcove-send)
  (alcove-dismiss))

(defun alcove-cancel ()
  "Stop the agent's current turn, or put the popup away if it's idle."
  (interactive nil alcove-mode)
  (cond
   ((and (alcove-turn-running-p alcove--turn) alcove--queued)
    (alcove--finish-turn "cancelled"))
   ((alcove-turn-running-p alcove--turn)
    (alcove-acp-notify alcove--conn "session/cancel" (list :sessionId alcove--session))
    (dolist (block (alcove-turn-requests alcove--turn))
      (alcove--answer block nil))
    (alcove--status "Stopping"))
   (t (alcove-dismiss))))

(defun alcove-new-session (&optional choose-agent)
  "Start over in this popup with a new session.
With a prefix argument CHOOSE-AGENT, ask which agent to use."
  (interactive "P" alcove-mode)
  (when (alcove--busy-p)
    (user-error "%s is still working" (alcove--agent-name alcove--agent)))
  (let ((inhibit-read-only t))
    (when alcove--session (remhash alcove--session alcove--sessions))
    (when choose-agent
      (setq alcove--agent (alcove--read-agent)
            alcove--last-agent alcove--agent
            alcove--conn nil))
    (setq alcove--session nil alcove--turn nil alcove--options nil alcove--usage nil)
    (erase-buffer)
    (alcove--compose)
    (alcove--open-session)))

(defun alcove--remember (id value)
  "Use VALUE for option ID in this agent's new sessions too."
  (setf (alist-get id (alist-get alcove--agent alcove--preferences) nil nil #'equal) value))

(defun alcove--choose-value (option)
  "Ask for a new value of OPTION and set it."
  (let ((id (plist-get option :id)))
    (if (equal (plist-get option :type) "boolean")
        (let ((value (if (eq (plist-get option :currentValue) t) :false t)))
          (alcove--remember id value)
          (alcove--set-option-value id value))
      (let* ((choices (mapcar (lambda (o) (cons (plist-get o :name) o))
                              (plist-get option :options)))
             (current (car (cl-find (plist-get option :currentValue) choices
                                    :key (lambda (c) (plist-get (cdr c) :value))
                                    :test #'equal)))
             (choice (completing-read
                      (format-prompt (plist-get option :name) current)
                      (lambda (string pred action)
                        (if (eq action 'metadata)
                            `(metadata (display-sort-function . identity)
                                       (annotation-function
                                        . ,(lambda (name)
                                             (when-let* ((d (plist-get (cdr (assoc name choices))
                                                                       :description)))
                                               (propertize (concat "  " d)
                                                           'face 'completions-annotations)))))
                          (complete-with-action action choices string pred)))
                      nil t nil nil current))
             (value (plist-get (cdr (assoc choice choices)) :value)))
        (alcove--remember id value)
        (alcove--set-option-value id value)))))

(defun alcove--require-session ()
  "Signal unless this popup's session is open."
  (unless (and (eq alcove--state 'ready) alcove--options)
    (user-error "%s has no session options yet" (alcove--agent-name alcove--agent))))

(defun alcove-select-model ()
  "Choose the model this session uses."
  (interactive nil alcove-mode)
  (alcove--require-session)
  (alcove--choose-value (or (alcove--option "model")
                           (user-error "%s doesn't offer a choice of model"
                                       (alcove--agent-name alcove--agent)))))

(defun alcove-set-option ()
  "Change one of the session's options, such as its mode or reasoning effort."
  (interactive nil alcove-mode)
  (alcove--require-session)
  (let* ((choices (mapcar (lambda (option)
                            (cons (format "%s: %s" (plist-get option :name)
                                          (or (let ((alcove--options (list option)))
                                                (alcove--option-label (plist-get option :id)))
                                              "off"))
                                  option))
                          alcove--options))
         (choice (completing-read "Option: " choices nil t)))
    (alcove--choose-value (cdr (assoc choice choices)))))

;;;###autoload
(defun alcove-stop-agents ()
  "Stop every running agent process."
  (interactive)
  (pcase-dolist (`(,_ . ,conn) alcove--connections)
    (alcove-acp-stop conn))
  (message "Agents stopped"))

(provide 'alcove)
;;; alcove.el ends here
