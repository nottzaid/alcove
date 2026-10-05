;;; alcove.el --- Ask a coding agent something, in a popup  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;; Author: nottzaid
;; Version: 0.5.0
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
(require 'alcove-list)

(defconst alcove-version "0.5.0"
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

;;;; Choosing

;; Every question alcove asks shows all its answers, in a list that
;; takes the popup's window until you choose; see alcove-list.el.

(defun alcove--choose (title choices &rest args)
  "Show CHOICES, headed TITLE, in place of this popup until you choose.
ARGS are as for `alcove-list-choose'.  The popup comes into view first
if it isn't."
  (unless (eq (window-buffer (selected-window)) (current-buffer))
    (alcove--show (current-buffer)))
  (apply #'alcove-list-choose title choices args))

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
(defvar-local alcove--origin-frame nil "The frame the popup was last opened from.")
(defvar-local alcove--state nil
  "Where this popup's session stands.
One of `starting', `loading', `reviving', `ready' or `failed'.")
(defvar-local alcove--problem nil "Why the session failed, as text.")
(defvar-local alcove--options nil "The session's configuration options.")
(defvar-local alcove--usage nil "The latest usage report from the agent.")
(defvar-local alcove--context-warned nil "Non-nil once you were told the context is nearly full.")
(defvar-local alcove--turn nil "The current or most recent turn.")
(defvar-local alcove--queued nil "Prompt text waiting for the session to be ready.")
(defvar-local alcove--history nil "Turns replayed while loading a session, newest first.")
(defvar-local alcove--log nil "The session's finished turns, oldest first.")
(defvar-local alcove--history-shown nil "Non-nil while the full history is shown.")
(defvar-local alcove--history-end nil "Where the full history ends and the usual view begins.")
(defvar-local alcove--compact-overlay nil "Hides the last exchange while the full history has it.")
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

(defun alcove--installed-agents ()
  "Return the agents whose programs can be found; signal if none can."
  (or (cl-remove-if-not #'alcove--installed-p (mapcar #'car alcove-agents))
      (user-error "No agent found on `exec-path'.  Install one: %s"
                  (mapconcat (lambda (agent)
                               (format "%s (%s)" (alcove--agent-name agent)
                                       (plist-get (alcove--spec agent) :install)))
                             (mapcar #'car alcove-agents) "; "))))

(defun alcove--read-agent (title current then &optional cancel)
  "Ask which agent to use, in a list headed TITLE, and call THEN with it.
CURRENT, or else the agent used last, is marked.  Only agents whose
programs can be found are offered; when just one can, THEN gets it
without asking.  CANCEL is called if you choose none."
  (let* ((installed (alcove--installed-agents))
         (missing (cl-remove-if (lambda (agent) (memq agent installed))
                                (mapcar #'car alcove-agents))))
    (if (null (cdr installed))
        (funcall then (car installed))
      (alcove--choose title
                     (mapcar (lambda (agent) (list (alcove--agent-name agent) agent))
                             installed)
                     :current (or current alcove--last-agent)
                     :note (and missing (format "Not installed: %s"
                                                (mapconcat #'alcove--agent-name missing ", ")))
                     :then then
                     :cancel cancel))))

(defun alcove--known-agent ()
  "Return the agent new popups use without asking, or nil to ask."
  (or alcove-default-agent alcove--last-agent))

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
         (problem (concat (format "%s stopped (%s). Send again to restart it."
                                  (alcove--agent-name agent) why)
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
    buffer))

(defun alcove--show (buffer)
  "Show BUFFER's popup, select it and make it current."
  (alcove-frame-show buffer (with-current-buffer buffer (alcove--frame-title)))
  (set-buffer buffer)
  (goto-char (point-max)))

;;;; The prompt

(defun alcove--key-hints (pairs)
  "Return PAIRS of (KEY . WHAT) as a line of key hints."
  (mapconcat (lambda (pair)
               (concat (propertize (car pair) 'face 'alcove-key)
                       (propertize (concat " " (cdr pair)) 'face 'alcove-placeholder)))
             pairs
             (propertize (concat " " (alcove-turn-glyph 'dot) " ") 'face 'alcove-placeholder)))

(defun alcove--placeholder-text ()
  "Return the hint shown in an empty prompt.
Before the first prompt it says how to ask and which keys change the
session; after an answer, how to follow up or start over.  When the
session couldn't be opened, it says why and how to retry."
  (let* ((evil (bound-and-true-p evil-local-mode))
         (send (if evil ":w" "C-c C-c"))
         (dot (concat " " (alcove-turn-glyph 'dot) " "))
         (name (alcove--agent-name alcove--agent))
         (failed (and (eq alcove--state 'failed) alcove--problem (null alcove--turn)))
         (answered (and alcove--turn (alcove-turn-finished alcove--turn))))
    (concat
     (if failed
         ;; Each line of the reason beside its own bar, which keeps its
         ;; face; long lines wrap under the text, not under the bar.
         (let ((lines (split-string (concat (alcove-turn-glyph 'failed) " " alcove--problem)
                                    "\n")))
           (concat (propertize (car lines) 'face 'alcove-failed 'cursor t
                               'wrap-prefix (alcove--prompt-bar))
                   (mapconcat (lambda (line)
                                (concat "\n" (alcove--prompt-bar)
                                        (propertize line 'face 'alcove-failed
                                                    'wrap-prefix (alcove--prompt-bar))))
                              (cdr lines) "")))
       (concat (propertize (format (if answered "Follow up with %s" "Ask %s") name)
                           'face 'alcove-placeholder 'cursor t)
               (propertize (format "   %s sends%s%s hides" send dot (if evil ":q" "C-c C-k"))
                           'face 'alcove-placeholder)))
     "\n" (alcove--prompt-bar)
     (alcove--key-hints
      (cond (failed `((,send . "retries") ("C-c ?" . "all keys")))
            (answered '(("C-c C-l" . "history") ("C-c C-n" . "new session")
                        ("C-c C-a" . "agent") ("C-c ?" . "all keys")))
            (t '(("C-c C-a" . "agent") ("C-c C-m" . "model") ("C-c C-e" . "effort")
                 ("C-c ?" . "all keys"))))))))

(when (fboundp 'define-fringe-bitmap)
  ;; One row, repeated to fill each line's whole height, and exactly as
  ;; wide as the bar, so no pixel shows the theme's fringe colour.
  (define-fringe-bitmap 'alcove-bar [#b111] nil 3 '(center t)))

(defun alcove--prompt-bar ()
  "Return the bar drawn beside your prompt.
In a popup frame the bar is drawn in the fringe, which fills each line
to its full height whatever is on it, so the lines of a prompt join into
one unbroken bar.  Elsewhere it is a thin stretch of colour, or a
box-drawing character on a text terminal."
  (if (alcove-frame-has-fringe-p)
      (concat (propertize " " 'display '(left-fringe alcove-bar alcove-prompt-bar-fringe))
              (propertize " " 'display '(space :width 1)))
    (alcove-turn-title-bar)))

(defun alcove--compose ()
  "Set up an empty prompt at the end of the buffer."
  (let ((end (point-max)))
    (setq alcove--prompt-start (copy-marker end))
    (if (overlayp alcove--prompt-overlay)
        (move-overlay alcove--prompt-overlay end end)
      (setq alcove--prompt-overlay (make-overlay end end nil nil t)))
    (overlay-put alcove--prompt-overlay 'line-prefix (alcove--prompt-bar))
    (overlay-put alcove--prompt-overlay 'wrap-prefix (alcove--prompt-bar))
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
        (overlay-put alcove--placeholder 'before-string (alcove--prompt-bar))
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
          alcove--problem nil
          alcove--last-agent alcove--agent)
    (alcove--update-placeholder)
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
           (alcove--update-placeholder)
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
      (alcove--update-placeholder)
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

(defun alcove--capitalized (name)
  "Return NAME starting with a capital letter."
  (if (string-match-p "\\`[[:lower:]]" name)
      (concat (upcase (substring name 0 1)) (substring name 1))
    name))

(defun alcove--tidy-name (name)
  "Return NAME without a provider prefix, starting with a capital.
OpenCode, for one, calls its models \"OpenCode Zen/Big Pickle\" and
its modes \"build\"."
  (alcove--capitalized (car (last (split-string name "/" t " ")))))

(defun alcove--option-label (id)
  "Return a short name for the current value of the option ID.
On-off options are named only when they are on."
  (when-let* ((option (alcove--option id)))
    (let ((value (plist-get option :currentValue)))
      (cond ((eq value t) (concat (plist-get option :name) " on"))
            ((memq value '(nil :false)) nil)
            (t (alcove--value-name option))))))

(defun alcove--value-name (option)
  "Return a short name for OPTION's current value."
  (let* ((value (plist-get option :currentValue))
         (choice (cl-find value (plist-get option :options)
                          :key (lambda (o) (plist-get o :value)) :test #'equal)))
    (cond (choice (alcove--tidy-name (plist-get choice :name)))
          ((eq value t) "On")
          ((memq value '(nil :false)) "Off")
          (t (alcove--tidy-name (format "%s" value))))))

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
  "Clear the popup down to the prompt TEXT and open the agent's reply.
The full history, if shown, stays above it."
  (let ((inhibit-read-only t)
        (history alcove--history-shown))
    (when history (alcove--hide-full-history))
    (erase-buffer)
    (when (overlayp alcove--placeholder)
      (delete-overlay alcove--placeholder)
      (setq alcove--placeholder nil))
    (delete-overlay alcove--prompt-overlay)
    (insert (propertize text 'line-prefix (alcove--prompt-bar) 'wrap-prefix (alcove--prompt-bar))
            "\n\n" (alcove-turn-divider (alcove--label)))
    (setq alcove--live-start (point-marker)
          alcove--turn (alcove-turn-create :prompt text :label (alcove--label))
          alcove--status-block nil
          buffer-read-only t)
    (when history (alcove--show-full-history))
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
         (body (alcove-turn-block-string block t alcove--root (alcove--width)
                                        alcove--history-shown))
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

(defun alcove--undraw (block)
  "Remove BLOCK's text from the popup, keeping it in the turn."
  (when-let* ((start (alcove-turn-block-marker block)))
    (let ((inhibit-read-only t))
      (delete-region start (or (alcove--next-marker block) (point-max))))
    (set-marker start nil)
    (setf (alcove-turn-block-marker block) nil)))

(defun alcove--redraw-live ()
  "Draw the running turn again, as the full history wants it or not."
  (let ((windows (alcove--following-windows))
        (inhibit-read-only t))
    (alcove--clear-status)
    (save-excursion
      (dolist (block (alcove-turn-blocks alcove--turn))
        (alcove--redraw block)))
    (alcove--follow windows)))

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
    (setq alcove--log (append alcove--log (list turn)))
    (when alcove--history-shown
      (alcove--hide-full-history)
      (alcove--show-full-history))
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
          (let ((buffer (current-buffer)))
            (ignore-errors
              (notifications-notify
               :title summary
               :body (truncate-string-to-width (alcove-turn-answer turn) 200 nil nil "…")
               :app-name "Emacs"
               ;; Clicking the notification brings the popup back.
               :actions '("default" "Show")
               :on-action (lambda (_id _key)
                            (when (buffer-live-p buffer) (alcove--show buffer))))))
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
     (let ((share (alcove--context-share)))
       (when (and share (>= share 80) (not alcove--context-warned))
         (setq alcove--context-warned t)
         (message "%s has used %d%% of this session's context; %s starts a new session"
                  (alcove--agent-name alcove--agent) share (alcove--key-text 'alcove-new-session))))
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

;; A request shows each option on a line of its own.  The cursor goes
;; to the first; move as anywhere else and choose with RET or a click.

(defvar-local alcove--option-overlay nil "Highlights the option under the cursor.")
(defvar-local alcove--evil-state-before nil
  "Evil's state before a request took the cursor, to go back to after.")

(defvar evil-state)
(declare-function evil-change-state "evil-core")

(define-minor-mode alcove-request-mode
  "Highlight the permission option under the cursor while a request waits."
  :lighter nil
  (if alcove-request-mode
      (add-hook 'post-command-hook #'alcove--highlight-option nil t)
    (remove-hook 'post-command-hook #'alcove--highlight-option t)
    (when (overlayp alcove--option-overlay)
      (delete-overlay alcove--option-overlay))
    (when alcove--evil-state-before
      (when (bound-and-true-p evil-local-mode)
        (evil-change-state alcove--evil-state-before))
      (setq alcove--evil-state-before nil))))

(defun alcove--highlight-option ()
  "Highlight the permission option on the line at point, if any."
  (if (not (get-text-property (point) 'alcove-option))
      (when (overlayp alcove--option-overlay)
        (delete-overlay alcove--option-overlay))
    (unless (overlayp alcove--option-overlay)
      (setq alcove--option-overlay (make-overlay 1 1))
      (overlay-put alcove--option-overlay 'face 'alcove-choice-row))
    (move-overlay alcove--option-overlay (line-beginning-position)
                  (min (1+ (line-end-position)) (point-max)))))

(defun alcove--point-to-request ()
  "Put the cursor on the first option of the oldest unanswered request.
With Evil in insert state, switch to normal state, so moving works."
  (when-let* ((block (car (alcove-turn-requests alcove--turn)))
              (start (alcove-turn-block-marker block))
              (pos (text-property-not-all start (point-max) 'alcove-option nil)))
    (when (and (bound-and-true-p evil-local-mode) (eq evil-state 'insert))
      (setq alcove--evil-state-before 'insert)
      (evil-change-state 'normal))
    (goto-char pos)
    (skip-chars-forward " ")
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point)))
    (alcove--highlight-option)))

(defun alcove--on-permission (params reply)
  "Show the permission request in PARAMS in its popup; REPLY answers it."
  (let ((buffer (gethash (plist-get params :sessionId) alcove--sessions)))
    (if (not (and (buffer-live-p buffer)
                  (alcove-turn-running-p (buffer-local-value 'alcove--turn buffer))))
        (funcall reply (list :outcome (list :outcome "cancelled")))
      (with-current-buffer buffer
        (let ((block (alcove-turn-add-request alcove--turn (append params (list :reply reply)))))
          (alcove--draw block)
          (alcove-request-mode 1)
          (when (eq block (car (alcove-turn-requests alcove--turn)))
            (alcove--point-to-request)))
        (force-mode-line-update)
        (cond
         ((alcove-frame-selected-p buffer))
         (alcove-reveal-on-request
          (alcove-frame-reveal buffer (alcove--frame-title)))
         (t (message "%s is waiting for your permission in %s"
                     (alcove--agent-name alcove--agent) (buffer-name buffer))))))))

(defun alcove--answer (block option)
  "Answer the request in BLOCK with OPTION, a plist from the agent.
Nil cancels it.  The answer stays in the turn, for the full history."
  (funcall (plist-get (alcove-turn-block-request block) :reply)
           (list :outcome (if option
                              (list :outcome "selected" :optionId (plist-get option :optionId))
                            (list :outcome "cancelled"))))
  (alcove--undraw block)
  (setf (alcove-turn-block-kind block) 'decision
        (alcove-turn-block-answer block) (if option (plist-get option :name) "cancelled"))
  (when alcove--history-shown
    (let ((inhibit-read-only t))
      (save-excursion (alcove--redraw block))))
  (if (alcove-turn-requests alcove--turn)
      (alcove--point-to-request)
    (alcove-request-mode -1)
    (goto-char (point-max))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point-max))))
  (force-mode-line-update))

(defun alcove-unfold (&optional event)
  "Show the rest of the folded output at point, or clicked in EVENT."
  (interactive (list last-nonmenu-event) alcove-mode)
  (let ((pos (if (mouse-event-p event) (posn-point (event-start event)) (point))))
    (unless (get-text-property pos 'alcove-fold)
      (user-error "Nothing is folded here"))
    (alcove-turn-unfold pos)))

(defun alcove-answer-at-point (&optional event)
  "Answer the permission request with the option at point, or clicked in EVENT."
  (interactive (list last-nonmenu-event) alcove-mode)
  (let* ((pos (if (mouse-event-p event) (posn-point (event-start event)) (point)))
         (option (or (get-text-property pos 'alcove-option)
                     (user-error "No option here")))
         (block (cl-find-if (lambda (block)
                              (memq option (plist-get (alcove-turn-block-request block) :options)))
                            (alcove-turn-requests alcove--turn))))
    (unless block
      (user-error "That request was already answered"))
    (alcove--answer block option)))

(defun alcove-visit-file (&optional event)
  "Open the file named at point, or clicked in EVENT.
It opens in the frame the popup was opened from, so the popup stays
small."
  (interactive (list last-nonmenu-event) alcove-mode)
  (let* ((pos (if (mouse-event-p event) (posn-point (event-start event)) (point)))
         (file (or (get-text-property pos 'alcove-file) (user-error "No file here")))
         (frame alcove--origin-frame))
    (if (and (frame-live-p frame) (eq (frame-visible-p frame) t))
        (progn (select-frame-set-input-focus frame)
               (find-file file))
      (find-file-other-window file))))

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

(defconst alcove--interrupted-regexp "\\`\\[Request interrupted by user[^]]*\\]\\'"
  "What Claude Code records as your words when you stopped a turn.")

(defconst alcove--compacted-regexp
  "\\`[ \t\n]*This session is being continued from a previous conversation"
  "How Claude Code begins the summary it keeps when it compacts a session.")

(defun alcove--remember-history (update)
  "Collect UPDATE, replayed while loading a session."
  (let ((turn (car alcove--history))
        (text (and (equal (plist-get update :sessionUpdate) "user_message_chunk")
                   (alcove-turn--chunk-text (plist-get update :content)))))
    (cond
     ((not (equal (plist-get update :sessionUpdate) "user_message_chunk"))
      (unless turn
        (setq turn (alcove-turn-create :prompt "" :started nil))
        (push turn alcove--history))
      (alcove-turn-update turn update))
     ;; Not something you wrote: the turn before it was stopped.
     ((and turn text (string-match-p alcove--interrupted-regexp (string-trim text)))
      (setf (alcove-turn-stop-reason turn) "cancelled"))
     (t
      (when (or (null turn) (alcove-turn-blocks turn))
        (setq turn (alcove-turn-create :prompt "" :started nil))
        (push turn alcove--history))
      (when text
        (setf (alcove-turn-prompt turn) (concat (alcove-turn-prompt turn) text)))))))

(defun alcove--show-history ()
  "Show the last answered turn of the loaded session; keep all of them."
  (dolist (turn alcove--history)
    (setf (alcove-turn-finished turn) t)
    (unless (alcove-turn-stop-reason turn)
      (setf (alcove-turn-stop-reason turn) "end_turn")))
  (let ((turn (cl-find-if (lambda (turn) (not (string-empty-p (alcove-turn-answer turn))))
                          alcove--history))
        (inhibit-read-only t))
    (erase-buffer)
    (when turn
      (insert (propertize (string-trim (alcove-turn-prompt turn))
                          'line-prefix (alcove--prompt-bar) 'wrap-prefix (alcove--prompt-bar))
              "\n\n" (alcove-turn-divider (alcove--label)))
      (alcove--insert-outcome turn)
      (add-text-properties (point-min) (point-max)
                           '(read-only t front-sticky (read-only) rear-nonsticky t)))
    (setq alcove--turn turn
          alcove--log (reverse alcove--history)
          alcove--history nil)
    (alcove--compose)))

(defun alcove--load (session-id)
  "Load SESSION-ID into this popup and show its last exchange."
  (let ((buffer (current-buffer)))
    (setq alcove--state 'loading
          alcove--session session-id
          alcove--last-agent alcove--agent)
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

;;;; The full history

;; The popup shows the last exchange.  C-c C-l shows every turn of the
;; session above it, in full: whole thoughts, the commands tools ran
;; and what they printed, your answers to permission requests.  alcove
;; keeps all it sees, because it is all there is: when an agent
;; compacts a session, replaying it gives back only the summary, and
;; some agents replay neither thoughts nor output.

(defun alcove--full-turn (turn root width name)
  "Return TURN in full, with paths under ROOT shortened.
WIDTH is the popup's; NAME, the agent's, for turns that don't say."
  (with-temp-buffer
    (let ((prompt (string-trim (alcove-turn-prompt turn)))
          (previous nil))
      (if (string-match-p alcove--compacted-regexp prompt)
          (insert (propertize (format "%s Earlier turns were compacted; %s kept only this summary\n"
                                      (alcove-turn-glyph 'more) name)
                              'face 'alcove-summary)
                  (alcove-turn-fold (split-string prompt "\n") "  " 'alcove-output)
                  "\n")
        (insert (propertize prompt 'line-prefix (alcove--prompt-bar) 'wrap-prefix (alcove--prompt-bar))
                "\n\n"))
      (when (or (alcove-turn-blocks turn) (not (string-match-p alcove--compacted-regexp prompt)))
        (insert (alcove-turn-divider (or (alcove-turn-label turn) name))))
      (dolist (block (alcove-turn-blocks turn))
        (let ((body (alcove-turn-block-string block nil root width t)))
          (unless (string-empty-p body)
            (let ((start (point)))
              (insert (alcove-turn-separator previous block) body)
              (when (eq (alcove-turn-block-kind block) 'message)
                (alcove-turn-fontify-markdown start (point))))
            (setq previous block))))
      (when-let* ((problem (alcove-turn-error turn)))
        (insert "\n" (propertize (concat (alcove-turn-glyph 'failed) " " problem)
                                 'face 'alcove-failed 'wrap-prefix "  ")
                "\n"))
      (when-let* ((summary (alcove-turn-summary turn root)))
        (insert "\n" summary "\n"))
      (insert "\n")
      (buffer-string))))

(defun alcove--show-full-history ()
  "Show every finished turn in full above the usual view."
  (let* ((inhibit-read-only t)
         (root alcove--root)
         (width (alcove--width))
         (name (alcove--agent-name alcove--agent))
         (text (mapconcat (lambda (turn) (alcove--full-turn turn root width name))
                          alcove--log "")))
    (add-text-properties 0 (length text)
                         '(read-only t front-sticky (read-only) rear-nonsticky t) text)
    (save-excursion
      (goto-char (point-min))
      ;; Before markers, so the usual view, prompt and all, moves down.
      (insert-before-markers text)
      (setq alcove--history-end (point-marker)))
    ;; The last exchange is in the history already, in full.
    (unless (alcove-turn-running-p alcove--turn)
      (setq alcove--compact-overlay (make-overlay alcove--history-end alcove--prompt-start))
      (overlay-put alcove--compact-overlay 'invisible t))
    (setq alcove--history-shown t)
    (when (alcove-turn-running-p alcove--turn)
      (alcove--redraw-live))))

(defun alcove--hide-full-history ()
  "Go back to the usual view."
  (let ((inhibit-read-only t))
    (when (markerp alcove--history-end)
      (delete-region (point-min) alcove--history-end)
      (set-marker alcove--history-end nil))
    (when (overlayp alcove--compact-overlay)
      (delete-overlay alcove--compact-overlay))
    (setq alcove--history-end nil
          alcove--compact-overlay nil
          alcove--history-shown nil)
    (when (alcove-turn-running-p alcove--turn)
      (alcove--redraw-live))))

(defun alcove--show-end (window)
  "Scroll WINDOW to the end of the popup, filling it from the top if all fits."
  (with-selected-window window
    (goto-char (point-max))
    (set-window-start window (point-min) t)
    (unless (pos-visible-in-window-p (point-max) window)
      (recenter (if (overlayp alcove--placeholder) -2 -1)))))

(defun alcove-toggle-history ()
  "Show the whole session in full above the last exchange, or hide it.
The full history has each turn's thoughts, the commands tools ran and
what they printed, and your answers to permission requests.  Your
prompt stays below it, as you left it."
  (interactive nil alcove-mode)
  (if alcove--history-shown
      (alcove--hide-full-history)
    (unless (or alcove--log (alcove-turn-running-p alcove--turn))
      (user-error "Nothing has happened in this session yet"))
    (alcove--show-full-history))
  (dolist (window (get-buffer-window-list nil nil t))
    (alcove--show-end window))
  (force-mode-line-update)
  (when alcove--history-shown
    (message "Full history; %s hides it" (alcove--key-text 'alcove-toggle-history))))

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

(defun alcove--read-session (conn root then &optional cancel)
  "Ask which of ROOT's sessions on CONN to resume, and call THEN with its id.
The most recent comes first; this popup's own is marked.  CANCEL is
called if you choose none."
  (let* ((sessions (plist-get (alcove-acp-request-sync conn "session/list" (list :cwd root))
                              :sessions))
         (sessions (cl-remove-if-not (lambda (s) (equal (plist-get s :cwd) root)) sessions))
         (seen (make-hash-table :test #'equal))
         (choices
          (mapcar (lambda (session)
                    (let* ((title (truncate-string-to-width
                                   (string-trim (or (plist-get session :title) "Untitled"))
                                   50 nil nil (alcove-turn-glyph 'more)))
                           (n (cl-incf (gethash title seen 0))))
                      (list (if (> n 1) (format "%s <%d>" title n) title)
                            (plist-get session :sessionId)
                            (alcove--relative-time (plist-get session :updatedAt)))))
                  sessions)))
    (unless choices
      (user-error "No earlier %s sessions in %s" (alcove--agent-name (alcove--agent-of conn))
                  (abbreviate-file-name root)))
    (alcove--choose "Resume" choices :current alcove--session :start (cadr (car choices))
                   :noun "sessions" :then then :cancel cancel)))

;;;; The mode line

(defun alcove--mode-line-status ()
  "Return the state shown at the right of the mode line."
  (let ((name (alcove--agent-name alcove--agent)))
    (cond
     ((and alcove--turn (alcove-turn-requests alcove--turn))
      (propertize (concat (alcove-turn-glyph 'request) " needs your answer") 'face 'alcove-request))
     ((alcove--busy-p)
      (concat (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
              (propertize (format "working %s %s %s stops"
                                  (alcove-turn--duration alcove--turn) (alcove-turn-glyph 'dot)
                                  (alcove--key-text 'alcove-cancel))
                          'face 'alcove-summary)))
     ((eq alcove--state 'starting)
      (concat (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
              (propertize (format "starting %s" name) 'face 'alcove-summary)))
     ((eq alcove--state 'loading)
      (concat (propertize (alcove-turn-spinner) 'face 'alcove-running) " "
              (propertize "loading" 'face 'alcove-summary)))
     ((eq alcove--state 'failed)
      (propertize (concat (alcove-turn-glyph 'failed) " couldn't start") 'face 'alcove-failed))
     (t (concat (and alcove--history-shown
                     (propertize (format "full history %s %s hides  " (alcove-turn-glyph 'dot)
                                         (alcove--key-text 'alcove-toggle-history))
                                 'face 'alcove-summary))
                (alcove--usage-text))))))

(defun alcove--context-share ()
  "Return the percentage of the context window the session uses, or nil."
  (let ((used (plist-get alcove--usage :used))
        (size (plist-get alcove--usage :size)))
    (and (numberp used) (numberp size) (> size 0)
         (round (* 100.0 (/ (float used) size))))))

(defun alcove--usage-text ()
  "Return how much of the context window the session uses, and its cost.
From 80% the share stands out, as the agent will soon have to forget."
  (let ((share (alcove--context-share))
        (cost (plist-get (plist-get alcove--usage :cost) :amount)))
    (concat
     (and share (propertize (format "%d%% of context" share)
                            'face (if (>= share 80) 'alcove-request 'alcove-summary)))
     (and (numberp cost) (> cost 0)
          (propertize (format "  $%.2f" cost) 'face 'alcove-summary)))))

(defun alcove--mode-line-button (text command help)
  "Return TEXT for the mode line, running COMMAND on a click; HELP explains it."
  (propertize (truncate-string-to-width text 28 nil nil (alcove-turn-glyph 'more))
              'mouse-face 'mode-line-highlight
              'help-echo help
              'local-map (make-mode-line-mouse-map
                          'mouse-1 (lambda (event)
                                     (interactive "e")
                                     ;; Act on the popup clicked, which
                                     ;; need not be the selected window.
                                     (select-window (posn-window (event-start event)))
                                     (call-interactively command)))))

(defun alcove--mode-line ()
  "Return the popup's mode line.
The model, effort and mode it names can be clicked to change them."
  (let* ((model (alcove--option-label "model"))
         (effort (alcove--option-label "thought_level"))
         (mode (alcove--option-label "mode"))
         (parts
          (delq nil
                (list (and model (alcove--mode-line-button
                                  model #'alcove-select-model "mouse-1: choose the model"))
                      (and effort (alcove--mode-line-button
                                   (concat effort " effort") #'alcove-select-effort
                                   "mouse-1: choose the reasoning effort"))
                      (and mode (alcove--mode-line-button
                                 mode #'alcove-set-option "mouse-1: change an option")))))
         (left (concat " " (alcove--mode-line-button
                            (propertize (alcove--agent-name alcove--agent) 'face 'alcove-mode-line-agent)
                            #'alcove-switch-agent "mouse-1: switch to another agent")
                       (mapconcat (lambda (part) (concat " " (alcove-turn-glyph 'dot) " " part))
                                  parts "")))
         (right (alcove--mode-line-status)))
    (concat (alcove--mode-line-escape left)
            (propertize " " 'display `(space :align-to (- right ,(1+ (string-width right)))))
            (alcove--mode-line-escape right))))

(defun alcove--mode-line-escape (string)
  "Escape the % signs in STRING, which the mode line reads as directives.
Each run of text keeps its properties."
  (let ((pos 0) (runs nil))
    (while (< pos (length string))
      (let ((next (or (next-property-change pos string) (length string))))
        (push (apply #'propertize
                     (string-replace "%" "%%" (substring-no-properties string pos next))
                     (text-properties-at pos string))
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
  "C-c C-e" #'alcove-select-effort
  "C-c C-o" #'alcove-set-option
  "C-c C-n" #'alcove-new-session
  "C-c C-a" #'alcove-switch-agent
  "C-c C-r" #'alcove-resume
  "C-c C-x" #'alcove-clear-context
  "C-c C-l" #'alcove-toggle-history
  "C-c ?" #'alcove-keys)

(keymap-set alcove-turn-file-map "<mouse-1>" #'alcove-visit-file)
(keymap-set alcove-turn-file-map "RET" #'alcove-visit-file)
(keymap-set alcove-turn-option-map "<mouse-1>" #'alcove-answer-at-point)
(keymap-set alcove-turn-option-map "RET" #'alcove-answer-at-point)
(keymap-set alcove-turn-fold-map "<mouse-1>" #'alcove-unfold)
(keymap-set alcove-turn-fold-map "RET" #'alcove-unfold)

(defvar evil-ex-commands)
(declare-function evil-ex-define-cmd "evil-ex")
(declare-function evil-define-key* "evil-core")
(declare-function evil-set-initial-state "evil-core")
(declare-function notifications-notify "notifications")
(declare-function evil-normalize-keymaps "evil-core")

(define-derived-mode alcove-mode text-mode "alcove"
  "Write a prompt for a coding agent and read its answer.
\\<alcove-mode-map>
Send with \\[alcove-send] (or :w with Evil).  While the agent works,
\\[alcove-cancel] stops it; otherwise it puts the popup away, as does
:q.  :wq sends and puts the popup away; you get a notification when
the agent is done.  When the agent asks permission, the cursor goes to
its options: move to one and press RET, or click it.  \\[alcove-toggle-history]
shows the whole session in full, and hides it again.

\\{alcove-mode-map}"
  ;; The fringe holds only the prompt bar: no wrap arrows, and the
  ;; same background as the text, whatever the theme gives fringes.
  (setq-local fringe-indicator-alist
              (cons '(continuation nil nil) fringe-indicator-alist))
  (face-remap-add-relative 'fringe '(:inherit default))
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
  (evil-define-key* 'normal alcove-mode-map "q" #'alcove-dismiss))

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
         (buffer (alcove--project-popup root))
         (known (alcove--known-agent))
         (new (null buffer)))
    (if (and buffer (not context) (not choose-agent) (alcove-frame-selected-p buffer))
        (alcove-dismiss)
      (when buffer
        (with-current-buffer buffer
          (when choose-agent (alcove--check-idle))))
      (when new
        (setq buffer (alcove--create (or known (car (alcove--installed-agents))) root)))
      (when context
        (with-current-buffer buffer (alcove--add-context context)))
      (unless (frame-parameter nil 'alcove-buffer)
        (with-current-buffer buffer (setq alcove--origin-frame (selected-frame))))
      (alcove--show buffer)
      (cond
       ((or choose-agent (not known))
        (alcove--read-agent "Agent" (and (not new) alcove--agent)
                           #'alcove--start-over
                           ;; A popup opened only to ask goes away again.
                           (and new (lambda () (kill-buffer buffer)))))
       (new
        (alcove--open-session)
        (unless alcove-default-agent
          (message "%s, as last time; %s switches agent" (alcove--agent-name known)
                   (alcove--key-text 'alcove-switch-agent))))))))

;;;###autoload
(defun alcove-resume (&optional choose-agent)
  "Resume one of the current project's earlier sessions, in its popup.
The popup's current session can be resumed later in turn.  With a
prefix argument CHOOSE-AGENT, ask which agent's sessions to list."
  (interactive "P")
  (let* ((in-popup (derived-mode-p 'alcove-mode))
         (root (if in-popup alcove--root (alcove--project-root)))
         (buffer (if in-popup (current-buffer) (alcove--project-popup root)))
         (known (alcove--known-agent))
         (new (null buffer)))
    (if buffer
        (with-current-buffer buffer (alcove--check-idle))
      (setq buffer (alcove--create (or known (car (alcove--installed-agents))) root)))
    (unless (frame-parameter nil 'alcove-buffer)
      (with-current-buffer buffer (setq alcove--origin-frame (selected-frame))))
    (alcove--show buffer)
    (let ((cancel (and new (lambda () (kill-buffer buffer)))))
      (if (or choose-agent (not known))
          (alcove--read-agent "Resume a session of" alcove--agent
                             (lambda (agent) (alcove--resume-from agent cancel))
                             cancel)
        (alcove--resume-from alcove--agent cancel)))))

(defun alcove--resume-from (agent cancel)
  "List AGENT's sessions in this popup's project, and load the one chosen.
CANCEL is called if none is, or if they can't be listed."
  (condition-case err
      (let ((conn (alcove--connect-now agent)))
        (unless (alcove--capability conn :sessionCapabilities :list)
          (user-error "%s can't list its sessions" (alcove--agent-name agent)))
        (alcove--read-session
         conn alcove--root
         (lambda (id)
           (let ((existing (gethash id alcove--sessions)))
             (cond
              ((eq existing (current-buffer))
               (message "This is that session"))
              ((buffer-live-p existing)
               (alcove--replace-with existing))
              (t (alcove--start-over agent id conn)))))
         cancel))
    ((error quit)
     (when cancel (funcall cancel))
     (signal (car err) (cdr err)))))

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
  (let ((busy (alcove--busy-p))
        (name (alcove--agent-name alcove--agent)))
    (alcove-frame-hide (alcove--popup-buffer))
    (when busy
      (message "%s keeps working; %s brings the popup back" name
               (substitute-command-keys "\\<global-map>\\[alcove-toggle]")))))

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

(defun alcove--replace-with (other)
  "Put the popup OTHER in this one's place, and close this one.
This popup's session stays with its agent, to be resumed later."
  (let ((this (current-buffer)))
    (alcove--check-idle)
    (alcove-frame-replace this other (with-current-buffer other (alcove--frame-title)))
    (with-current-buffer other
      (setq alcove--origin-frame (buffer-local-value 'alcove--origin-frame this)))
    (kill-buffer this)
    (alcove--show other)))

(defun alcove--check-idle ()
  "Signal if this popup's agent is working."
  (when (alcove--busy-p)
    (user-error "%s is still working; %s stops it" (alcove--agent-name alcove--agent)
                (alcove--key-text 'alcove-cancel))))

(defun alcove-new-session (&optional choose-agent)
  "Start over in this popup with a new session.
With a prefix argument CHOOSE-AGENT, ask which agent to use.  The old
session can still be resumed."
  (interactive "P" alcove-mode)
  (alcove--check-idle)
  (if choose-agent
      (alcove--read-agent "Agent" alcove--agent #'alcove--start-over)
    (alcove--start-over alcove--agent)))

(defun alcove-switch-agent ()
  "Start a new session in this popup with another agent.
The old session can still be resumed."
  (interactive nil alcove-mode)
  (alcove--check-idle)
  (unless (cdr (alcove--installed-agents))
    (user-error "%s is the only agent installed" (alcove--agent-name alcove--agent)))
  (alcove--read-agent "Agent" alcove--agent
                     (lambda (agent)
                       (if (eq agent alcove--agent)
                           (message "%s it is" (alcove--agent-name agent))
                         (alcove--start-over agent)))))

(defun alcove--start-over (agent &optional session-id conn)
  "Start over in this popup with AGENT, in a new session.
With SESSION-ID, load that session through CONN instead."
  (alcove--check-idle)
  (let ((inhibit-read-only t))
    (when alcove--session (remhash alcove--session alcove--sessions))
    (unless (eq agent alcove--agent)
      (setq alcove--agent agent
            alcove--conn nil)
      (rename-buffer (generate-new-buffer-name
                      (format "*alcove: %s (%s)*" (file-name-nondirectory alcove--root)
                              (alcove--agent-name agent)))))
    (when (overlayp alcove--compact-overlay)
      (delete-overlay alcove--compact-overlay))
    (setq alcove--session nil alcove--turn nil alcove--options nil alcove--usage nil
          alcove--context-warned nil alcove--state nil alcove--problem nil
          alcove--log nil alcove--history-shown nil alcove--history-end nil
          alcove--compact-overlay nil)
    (erase-buffer)
    (alcove--compose)
    (if session-id
        (progn (setq alcove--conn conn)
               (alcove--load session-id))
      (alcove--open-session))
    (force-mode-line-update)))

(defun alcove--remember (id value)
  "Use VALUE for option ID in this agent's new sessions too."
  (setf (alist-get id (alist-get alcove--agent alcove--preferences) nil nil #'equal) value))

(defun alcove--choose-value (option)
  "Ask for a new value of OPTION and set it; switch it if it is on-off."
  (if (equal (plist-get option :type) "boolean")
      (alcove--set-chosen-value option (if (eq (plist-get option :currentValue) t) :false t))
    (alcove--choose (plist-get option :name)
                   (mapcar (lambda (o)
                             (list (alcove--choice-label (plist-get o :name))
                                   (plist-get o :value)
                                   (alcove--value-note o)))
                           (plist-get option :options))
                   :current (plist-get option :currentValue)
                   :noun (and (equal (plist-get option :category) "model") "models")
                   :then (lambda (value) (alcove--set-chosen-value option value)))))

(defun alcove--set-chosen-value (option value)
  "Set OPTION to VALUE, remember it for new sessions and say so."
  (let ((id (plist-get option :id))
        (name (plist-get option :name)))
    (alcove--remember id value)
    (alcove--set-option-value
     id value
     (lambda ()
       (let ((chosen (alcove--value-name (or (alcove--option id) option)))
             (effort (alcove--option "thought_level")))
         (if (equal (plist-get option :category) "model")
             ;; A model may or may not reason; say which, so the effort
             ;; setting appearing or vanishing is no surprise.
             (message "%s: %s %s %s" name chosen (alcove-turn-glyph 'dot)
                      (if effort
                          (format "%s effort (%s changes it)" (alcove--value-name effort)
                                  (alcove--key-text 'alcove-select-effort))
                        "no effort setting"))
           (message "%s: %s" name chosen)))))))

(defun alcove--choice-label (name)
  "Return NAME for a list of choices: capitalized, any provider prefix dimmed.
OpenCode, for one, names its models \"OpenCode Zen/Big Pickle\"."
  (let ((name (alcove--capitalized name)))
    (if (string-match "\\`\\(.*/\\)[^/]+\\'" name)
        (concat (propertize (match-string 1 name) 'face 'alcove-summary)
                (substring name (match-end 1)))
      name)))

(defun alcove--value-note (value)
  "Return the note for the option VALUE: its description, and if it is free."
  (let ((free (and (string-match-p "\\bfree\\b" (format "%s" (plist-get value :value)))
                   ;; No need to say so when the name already does.
                   (not (string-match-p "\\bfree\\b" (format "%s" (plist-get value :name)))))))
    (when-let* ((notes (delq nil (list (plist-get value :description) (and free "free")))))
      (string-join notes (concat " " (alcove-turn-glyph 'dot) " ")))))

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

(defun alcove-select-effort ()
  "Choose how hard the model reasons, when the model offers a choice."
  (interactive nil alcove-mode)
  (alcove--require-session)
  (alcove--choose-value
   (or (alcove--option "thought_level")
       ;; Spelled out: Emacs would write C-c C-m as "C-c RET".
       (user-error "%s offers no reasoning effort with %s.  Models that reason \
do; choose one with C-c C-m"
                   (alcove--agent-name alcove--agent)
                   (or (alcove--option-label "model") "this model")))))

(defun alcove--key-text (command)
  "Return the popup's key for COMMAND, as people read it."
  (if-let* ((keys (where-is-internal command alcove-mode-map t)))
      ;; Emacs writes C-m as RET, which hides the mnemonic.
      (string-replace "C-c RET" "C-c C-m" (key-description keys))
    ""))

(defun alcove-keys ()
  "List what you can do in the popup, with each key, and do the one chosen."
  (interactive nil alcove-mode)
  (let ((actions
         (delq nil
               (list '("Agent" alcove-switch-agent)
                     '("Model" alcove-select-model)
                     '("Effort" alcove-select-effort)
                     '("Options" alcove-set-option)
                     (list (if alcove--history-shown "Hide the full history" "Full history")
                           'alcove-toggle-history)
                     '("New session" alcove-new-session)
                     '("Resume a session" alcove-resume)
                     (and alcove--context '("Drop the attached regions" alcove-clear-context))
                     (list (if (alcove--busy-p) "Stop the agent" "Hide the popup")
                           'alcove-cancel)))))
    (alcove--choose "Keys"
                   (mapcar (lambda (action)
                             (list (car action) (cadr action) (alcove--key-text (cadr action))))
                           actions)
                   :note (format "Select a region before %s to send it with the next prompt."
                                 (substitute-command-keys "\\<global-map>\\[alcove]"))
                   :then #'call-interactively)))

(defun alcove-set-option ()
  "Change one of the session's options, such as its mode or reasoning effort."
  (interactive nil alcove-mode)
  (alcove--require-session)
  (alcove--choose "Option"
                 (mapcar (lambda (option)
                           (list (alcove--capitalized (plist-get option :name)) option
                                 (alcove--value-name option)))
                         alcove--options)
                 :then #'alcove--choose-value))

;;;###autoload
(defun alcove-stop-agents ()
  "Stop every running agent process."
  (interactive)
  (pcase-dolist (`(,_ . ,conn) alcove--connections)
    (alcove-acp-stop conn))
  (message "Agents stopped"))

(provide 'alcove)
;;; alcove.el ends here
