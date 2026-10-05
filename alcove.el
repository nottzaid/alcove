;;; alcove.el --- Ask a coding agent something, in a popup  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;; Author: nottzaid
;; Version: 0.4.1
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

(defconst alcove-version "0.4.1"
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

;; Every question alcove asks shows its answers.  Up to ten choices make
;; a menu, answered with one key; longer lists use completion, with the
;; whole list shown at once.

(defface alcove-choice-title '((t :inherit bold))
  "The heading of a menu of choices."
  :group 'alcove)

(defface alcove-choice-current '((t :inherit (bold font-lock-keyword-face)))
  "The choice in use."
  :group 'alcove)

(defconst alcove--menu-limit 10
  "The most choices a menu offers; longer lists use completion.")

(defun alcove--choice-keys (labels &optional numbered)
  "Return a distinct key for each of LABELS.
Keys are letters from each label where possible.  With NUMBERED, they
are digits, for choices in an order such as recency."
  (let ((used nil))
    (mapcar (lambda (label)
              (let ((key (or (and (not numbered)
                                  (cl-find-if (lambda (char)
                                                (and (<= ?a char ?z) (not (memq char used))))
                                              (downcase label)))
                             (cl-find-if (lambda (char) (not (memq char used)))
                                         "1234567890"))))
                (push key used)
                key))
            labels)))

(defun alcove--menu-row (key choice width radio current)
  "Return the menu line offering CHOICE on KEY.
WIDTH is the width of the widest label.  RADIO adds a column marking
the choice whose value is CURRENT."
  (pcase-let* ((`(,label ,value ,note) choice)
               (chosen (and radio (equal value current))))
    (concat "  " (propertize (string key) 'face 'alcove-key) "  "
            (cond ((not radio) "")
                  (chosen (propertize (concat (alcove-turn-glyph 'selected) " ")
                                      'face 'alcove-choice-current))
                  (t (propertize (concat (alcove-turn-glyph 'unselected) " ")
                                 'face 'alcove-summary)))
            (propertize label 'face (if chosen 'alcove-choice-current 'default))
            (when note
              (concat (propertize " " 'display
                                  `(space :align-to ,(+ width (if radio 10 8))))
                      (propertize (truncate-string-to-width
                                   note (max 20 (- (frame-width) width 14)) nil nil
                                   (alcove-turn-glyph 'more))
                                  'face 'alcove-summary)))
            "\n")))

(defun alcove--menu (title choices &optional current note numbered)
  "Ask for one of CHOICES with a single key, and return its value.
Each choice is a list (LABEL VALUE NOTE), where NOTE may be nil.  The
menu shows TITLE, then every choice with its key and note, then NOTE.
When CURRENT is one of the values, the menu marks it as in use.
NUMBERED keys the choices by digit instead of by letter."
  (let* ((keys (alcove--choice-keys (mapcar #'car choices) numbered))
         (radio (and (cl-find current choices :key #'cadr :test #'equal) t))
         (width (apply #'max (mapcar (lambda (choice) (string-width (car choice))) choices)))
         (prompt
          (concat (alcove--title-bar) (propertize title 'face 'alcove-choice-title) "\n"
                  (apply #'concat (cl-mapcar (lambda (key choice)
                                               (alcove--menu-row key choice width radio current))
                                             keys choices))
                  (and note (let ((note (copy-sequence note)))
                              ;; Appended, so keys in the note keep their keycaps.
                              (add-face-text-property 0 (length note) 'alcove-summary t note)
                              (concat "  " note "\n")))
                  (propertize (format "  press a key %s C-g cancels " (alcove-turn-glyph 'dot))
                              'face 'alcove-summary)))
         ;; Room for the whole menu, even in a small popup frame.
         (max-mini-window-height (+ (length choices) 4)))
    (prog1 (let ((message-log-max nil))  ; Keep menus out of *Messages*.
             (cadr (nth (cl-position (read-char-choice prompt keys) keys) choices)))
      ;; Emacs echoes the menu and the key pressed, and the echo would
      ;; stay until something else is said.
      (message nil))))

(defun alcove--plain-completion-p ()
  "Return non-nil if completion shows its list in the *Completions* buffer."
  (and (eq completing-read-function #'completing-read-default)
       (not (bound-and-true-p icomplete-mode))
       (not (bound-and-true-p vertico-mode))))

(defun alcove--complete (title choices &optional current noun default)
  "Ask for one of CHOICES with completion, and return its value.
CHOICES are as for `alcove--menu'.  The whole list shows at once and
narrows as you type; matching ignores case and finds words anywhere.
CURRENT marks the value in use, NOUN names the choices in the count
above the list, and DEFAULT is the value RET picks on an empty prompt;
it defaults to CURRENT."
  (let* ((labels (mapcar #'car choices))
         (width (apply #'max (mapcar #'string-width labels)))
         (default (or default current))
         (default-label (car (cl-find default choices :key #'cadr :test #'equal)))
         (affix
          (lambda (labels)
            (mapcar (lambda (label)
                      (pcase-let ((`(,_ ,value ,note) (assoc-string label choices t)))
                        (list label
                              (if (and current (equal value current))
                                  (propertize (concat (alcove-turn-glyph 'selected) " ")
                                              'face 'alcove-choice-current)
                                "  ")
                              (if note
                                  (concat (propertize " " 'display
                                                      `(space :align-to ,(+ width 5)))
                                          (propertize note 'face 'alcove-summary))
                                ""))))
                    labels)))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      `(metadata (category . alcove-choice)
                                 (display-sort-function . identity)
                                 (cycle-sort-function . identity)
                                 (affixation-function . ,affix)
                                 (eager-display . t)
                                 (eager-update . t))
                    (complete-with-action action labels string pred))))
         (completion-ignore-case t)
         (completions-format 'one-column)
         (completion-show-help nil)
         (completions-header-format
          (propertize (format "%%s %s\n" (or noun "choices")) 'face 'alcove-summary))
         (minibuffer-visible-completions t)
         (completion-list-mode-hook (cons #'alcove--tidy-completions
                                          completion-list-mode-hook))
         (choice
          (minibuffer-with-setup-hook
              (lambda ()
                ;; Show the list now.  Emacs 31's own eager display waits
                ;; for an idle moment, which the focus events of a newly
                ;; raised popup can postpone until you type.  Emacs 31
                ;; then keeps the list up to date itself.
                (when (alcove--plain-completion-p)
                  (minibuffer-completion-help)
                  (when (< emacs-major-version 31)
                    (add-hook 'after-change-functions
                              (lambda (&rest _) (minibuffer-completion-help)) nil t))))
            (completing-read (format-prompt title default-label) table nil t
                             nil nil default-label))))
    (cadr (assoc-string choice choices t))))

(defun alcove--tidy-completions ()
  "Keep the list of choices plain: no line numbers, mode line or cursor."
  (setq-local display-line-numbers-type nil
              display-line-numbers nil
              mode-line-format nil
              cursor-in-non-selected-windows nil))

(add-to-list 'completion-category-defaults
             '(alcove-choice (styles basic substring partial-completion)))

(defun alcove--pick (title choices &optional current noun numbered default)
  "Ask for one of CHOICES: in a menu when they are few, else by completion.
TITLE, CURRENT, NOUN, NUMBERED and DEFAULT are as for `alcove--menu'
and `alcove--complete'."
  (cond ((null choices) (user-error "There is nothing to choose from"))
        ((<= (length choices) alcove--menu-limit)
         (alcove--menu title choices (or current default) nil numbered))
        (t (alcove--complete title choices current noun default))))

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

(defun alcove--read-agent (&optional title current)
  "Ask which agent to use, in a menu headed TITLE; return it.
CURRENT, or else the agent used last, is marked.  Only agents whose
programs can be found are offered.  When just one can, it is used
without asking."
  (let* ((agents (mapcar #'car alcove-agents))
         (installed (cl-remove-if-not #'alcove--installed-p agents))
         (missing (cl-remove-if #'alcove--installed-p agents)))
    (pcase installed
      ('nil (user-error "No agent found on `exec-path'.  Install one: %s"
                        (mapconcat (lambda (agent)
                                     (format "%s (%s)" (alcove--agent-name agent)
                                             (plist-get (alcove--spec agent) :install)))
                                   agents "; ")))
      (`(,only) only)
      (_ (alcove--menu (or title "Agent")
                      (mapcar (lambda (agent) (list (alcove--agent-name agent) agent))
                              installed)
                      (or current alcove--last-agent)
                      (and missing (format "Not installed: %s"
                                           (mapconcat #'alcove--agent-name missing ", "))))))))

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
    (setq alcove--last-agent agent)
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
            (answered '(("C-c C-n" . "new session") ("C-c C-a" . "agent")
                        ("C-c C-m" . "model") ("C-c ?" . "all keys")))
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
    (alcove--title-bar)))

(defun alcove--title-bar ()
  "Return the bar beside a single line, such as a menu's heading."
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
          alcove--problem nil)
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
  "Ask which of ROOT's sessions on CONN to resume; return its id.
The most recent comes first, and RET on an empty prompt picks it."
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
    (alcove--pick "Resume" choices nil "sessions" t (cadr (car choices)))))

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
     (t (alcove--usage-text)))))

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
              'local-map (make-mode-line-mouse-map 'mouse-1 command)))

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
  "C-c ?" #'alcove-keys)

(keymap-set alcove-turn-file-map "<mouse-1>" #'alcove-visit-file)
(keymap-set alcove-turn-file-map "RET" #'alcove-visit-file)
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
         (buffer (and (not choose-agent) (alcove--project-popup root)))
         (remembered nil))
    (if (and buffer (not context) (alcove-frame-selected-p buffer))
        (alcove-dismiss)
      (unless buffer
        (setq remembered (and (not choose-agent) (not alcove-default-agent) alcove--last-agent))
        (setq buffer (alcove--create (if choose-agent (alcove--read-agent) (alcove--default-agent))
                                    root))
        (with-current-buffer buffer (alcove--open-session)))
      (when context
        (with-current-buffer buffer (alcove--add-context context)))
      (unless (frame-parameter nil 'alcove-buffer)
        (with-current-buffer buffer (setq alcove--origin-frame (selected-frame))))
      (alcove--show buffer)
      (when remembered
        (message "%s, as last time; %s switches agent" (alcove--agent-name remembered)
                 (alcove--key-text 'alcove-switch-agent))))))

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

(defun alcove-new-session (&optional choose-agent)
  "Start over in this popup with a new session.
With a prefix argument CHOOSE-AGENT, ask which agent to use.  The old
session can still be resumed."
  (interactive "P" alcove-mode)
  (alcove--start-over (if choose-agent
                         (alcove--read-agent "Agent" alcove--agent)
                       alcove--agent)))

(defun alcove-switch-agent ()
  "Start a new session in this popup with another agent.
The old session can still be resumed."
  (interactive nil alcove-mode)
  (unless (cdr (cl-remove-if-not #'alcove--installed-p (mapcar #'car alcove-agents)))
    (user-error "%s is the only agent installed" (alcove--agent-name alcove--agent)))
  (let ((agent (alcove--read-agent "Agent" alcove--agent)))
    (if (eq agent alcove--agent)
        (message "%s it is" (alcove--agent-name agent))
      (alcove--start-over agent))))

(defun alcove--start-over (agent)
  "Start a new session with AGENT in this popup."
  (when (alcove--busy-p)
    (user-error "%s is still working" (alcove--agent-name alcove--agent)))
  (let ((inhibit-read-only t))
    (when alcove--session (remhash alcove--session alcove--sessions))
    (unless (eq agent alcove--agent)
      (setq alcove--agent agent
            alcove--last-agent agent
            alcove--conn nil)
      (rename-buffer (generate-new-buffer-name
                      (format "*alcove: %s (%s)*" (file-name-nondirectory alcove--root)
                              (alcove--agent-name agent)))))
    (setq alcove--session nil alcove--turn nil alcove--options nil alcove--usage nil
          alcove--context-warned nil alcove--state nil alcove--problem nil)
    (erase-buffer)
    (alcove--compose)
    (alcove--open-session)))

(defun alcove--remember (id value)
  "Use VALUE for option ID in this agent's new sessions too."
  (setf (alist-get id (alist-get alcove--agent alcove--preferences) nil nil #'equal) value))

(defun alcove--choose-value (option)
  "Ask for a new value of OPTION and set it; switch it if it is on-off."
  (let* ((id (plist-get option :id))
         (name (plist-get option :name))
         (value
          (if (equal (plist-get option :type) "boolean")
              (if (eq (plist-get option :currentValue) t) :false t)
            ;; Model names share prefixes such as "OpenCode Go/", so
            ;; letters from them make poor keys; number models instead.
            (let ((models (equal (plist-get option :category) "model")))
              (alcove--pick name
                           (mapcar (lambda (o)
                                     (list (alcove--capitalized (plist-get o :name))
                                           (plist-get o :value)
                                           (alcove--value-note o)))
                                   (plist-get option :options))
                           (plist-get option :currentValue)
                           (if models "models" "choices")
                           models)))))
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
  "Show what you can do in the popup, and do the one whose key you press."
  (interactive nil alcove-mode)
  (let ((actions
         (delq nil
               (list '("Agent" alcove-switch-agent)
                     '("Model" alcove-select-model)
                     '("Effort" alcove-select-effort)
                     '("Options" alcove-set-option)
                     '("New session" alcove-new-session)
                     '("Resume a session" alcove-resume)
                     (and alcove--context '("Drop the attached regions" alcove-clear-context))
                     (list (if (alcove--busy-p) "Stop the agent" "Hide the popup")
                           'alcove-cancel)))))
    (call-interactively
     (alcove--menu "Keys"
                  (mapcar (lambda (action)
                            (list (car action) (cadr action) (alcove--key-text (cadr action))))
                          actions)
                  nil
                  (format "Select a region before %s to send it with the next prompt."
                          (substitute-command-keys "\\<global-map>\\[alcove]"))))))

(defun alcove-set-option ()
  "Change one of the session's options, such as its mode or reasoning effort."
  (interactive nil alcove-mode)
  (alcove--require-session)
  (alcove--choose-value
   (alcove--menu "Option"
                (mapcar (lambda (option)
                          (list (alcove--capitalized (plist-get option :name)) option
                                (alcove--value-name option)))
                        alcove--options))))

;;;###autoload
(defun alcove-stop-agents ()
  "Stop every running agent process."
  (interactive)
  (pcase-dolist (`(,_ . ,conn) alcove--connections)
    (alcove-acp-stop conn))
  (message "Agents stopped"))

(provide 'alcove)
;;; alcove.el ends here
