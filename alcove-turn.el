;;; alcove-turn.el --- What one exchange with an agent looks like  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;; Author: nottzaid
;; URL: https://github.com/nottzaid/alcove

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A turn is one prompt and everything the agent does about it: its
;; thoughts, tool calls, plan, permission requests and answer.  This
;; file keeps a turn as data, updated from ACP `session/update'
;; notifications, and turns that data into text.  It owns no buffers
;; or markers; alcove.el decides where the text goes.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'diff)
(require 'diff-mode)

(defcustom alcove-show-thoughts 'brief
  "How much of the agent's reasoning to show while it works.
`brief' shows the latest line, `full' all of it, nil nothing."
  :type '(choice (const :tag "Latest line" brief)
                 (const :tag "Everything" full)
                 (const :tag "Nothing" nil))
  :group 'alcove)

(defcustom alcove-diff-preview-lines 8
  "How many lines of a proposed edit to show with a permission request."
  :type 'natnum
  :group 'alcove)

(defcustom alcove-output-lines 12
  "How many lines of a tool's output the full history shows at first.
The rest opens when you press RET on, or click, the line saying how
many more there are."
  :type 'natnum
  :group 'alcove)

;;;; Faces

(defface alcove-prompt-bar '((t :inherit font-lock-keyword-face))
  "The bar beside your prompt; its foreground is the bar's colour."
  :group 'alcove)

(defface alcove-prompt-bar-fringe '((t :inherit (alcove-prompt-bar default)))
  "The prompt bar drawn in the fringe.
Its background is the text's, whatever colour the theme gives fringes."
  :group 'alcove)

(defface alcove-placeholder '((t :inherit shadow :slant italic))
  "The hint shown in an empty prompt."
  :group 'alcove)

(defface alcove-divider '((t :inherit shadow))
  "The rule between your prompt and the agent's reply."
  :group 'alcove)

(defface alcove-divider-label '((t :inherit (bold shadow)))
  "The agent and model named in the divider."
  :group 'alcove)

(defface alcove-thought '((t :inherit shadow :slant italic))
  "The agent's reasoning."
  :group 'alcove)

(defface alcove-tool '((t :inherit default))
  "A tool call's title."
  :group 'alcove)

(defface alcove-running '((t :inherit font-lock-keyword-face))
  "Marks work in progress."
  :group 'alcove)

(defface alcove-done '((t :inherit success))
  "Marks finished work."
  :group 'alcove)

(defface alcove-failed '((t :inherit error))
  "Marks failed work."
  :group 'alcove)

(defface alcove-request '((t :inherit (warning bold)))
  "A request waiting for your decision."
  :group 'alcove)

(defface alcove-key '((t :inherit help-key-binding))
  "A key you can press."
  :group 'alcove)

(defface alcove-summary '((t :inherit shadow))
  "The line saying what the agent did."
  :group 'alcove)

(defface alcove-output '((t :inherit shadow))
  "What a tool printed, in the full history."
  :group 'alcove)

(defface alcove-choice-row '((t :inherit hl-line))
  "The choice under the cursor."
  :group 'alcove)

(defface alcove-file-link '((t :underline t))
  "A file name that opens the file when clicked."
  :group 'alcove)

(defvar alcove-turn-file-map (make-sparse-keymap)
  "Keymap on file names in a turn's summary; alcove.el binds it.")

(defface alcove-code '((t :inherit font-lock-constant-face))
  "Inline code in an answer."
  :group 'alcove)

(defface alcove-markup '((t :inherit shadow))
  "Markdown punctuation in an answer."
  :group 'alcove)

(defface alcove-heading '((t :inherit bold))
  "Headings in an answer."
  :group 'alcove)

;;;; Glyphs

(defconst alcove-turn--glyphs
  '((done "✓" "+") (failed "✗" "x") (pending "○" "-") (thought "✻" "*")
    (request "?" "?") (cancelled "⊘" "/") (todo "☐" "[ ]") (doing "◐" "[~]")
    (finished "☑" "[x]") (more "…" "...") (bar "▎" "|") (dot "·" "-")
    (selected "●" "*") (unselected "○" "-") (arrow "→" "->"))
  "Glyphs by name, each with an ASCII fallback.")

(defconst alcove-turn--spinner '("◐" "◓" "◑" "◒")
  "Frames of the progress spinner.")

(defun alcove-turn-glyph (name)
  "Return the glyph called NAME, or its ASCII fallback if it can't be shown."
  (let ((entry (alist-get name alcove-turn--glyphs)))
    (if (char-displayable-p (string-to-char (car entry)))
        (car entry)
      (cadr entry))))

(defun alcove-turn-title-bar ()
  "Return the bar to set before a heading.
On graphical displays it is a thin stretch of colour, elsewhere a
box-drawing character."
  (if (display-graphic-p)
      (concat (propertize " " 'display '(space :width 0.25)
                          'face '(:inherit alcove-prompt-bar :inverse-video t))
              (propertize " " 'display '(space :width 1.75)))
    (propertize (concat (alcove-turn-glyph 'bar) " ") 'face 'alcove-prompt-bar)))

(defun alcove-turn-spinner ()
  "Return the spinner frame for the current moment."
  (nth (mod (floor (* (float-time) 8)) 4)
       (if (char-displayable-p ?◐) alcove-turn--spinner '("|" "/" "-" "\\"))))

;;;; Data

(cl-defstruct (alcove-turn (:constructor alcove-turn-create)
                          (:copier nil))
  "One prompt and the agent's work on it.
LABEL names the agent and model that answered it."
  prompt blocks
  (started (float-time))
  finished stop-reason error
  written label)

(cl-defstruct (alcove-turn-block (:constructor alcove-turn-block-create)
                                (:copier nil))
  "One visible piece of a turn.
A permission request, once answered, becomes a `decision' block whose
ANSWER is the name of the option chosen."
  kind id chunks title status tool-kind locations content raw-input
  raw-output entries request answer marker)

(defun alcove-turn--find (turn kind id)
  "Return TURN's block of KIND with ID."
  (cl-find-if (lambda (block)
                (and (eq (alcove-turn-block-kind block) kind)
                     (equal (alcove-turn-block-id block) id)))
              (alcove-turn-blocks turn)))

(defun alcove-turn--add (turn block)
  "Append BLOCK to TURN and return it."
  (setf (alcove-turn-blocks turn) (nconc (alcove-turn-blocks turn) (list block)))
  block)

(defun alcove-turn-running-p (turn)
  "Return non-nil while TURN has not finished."
  (and turn (not (alcove-turn-finished turn))))

(defun alcove-turn--chunk-text (content)
  "Return the text of the ACP content block CONTENT."
  (pcase (plist-get content :type)
    ("text" (plist-get content :text))
    ("resource_link" (format "[%s]" (or (plist-get content :title)
                                        (plist-get content :name)
                                        (plist-get content :uri))))
    ("image" "[image]")
    (_ nil)))

(defun alcove-turn-update (turn update)
  "Apply the ACP session UPDATE to TURN.
Return the block whose text changed, or nil if nothing visible did."
  (pcase (plist-get update :sessionUpdate)
    ((and (or "agent_message_chunk" "agent_thought_chunk") kind)
     (when-let* ((text (alcove-turn--chunk-text (plist-get update :content)))
                 ((not (string-empty-p text))))
       (let* ((kind (if (equal kind "agent_message_chunk") 'message 'thought))
              (id (and (eq kind 'message) (plist-get update :messageId)))
              (last (car (last (alcove-turn-blocks turn))))
              (block (if (and last (eq (alcove-turn-block-kind last) kind)
                              (equal (alcove-turn-block-id last) id))
                         last
                       (alcove-turn--add turn (alcove-turn-block-create
                                              :kind kind :id id)))))
         (push text (alcove-turn-block-chunks block))
         block)))
    ((or "tool_call" "tool_call_update")
     (let* ((id (plist-get update :toolCallId))
            (block (or (alcove-turn--find turn 'tool id)
                       (alcove-turn--add turn (alcove-turn-block-create
                                              :kind 'tool :id id :status "pending")))))
       (alcove-turn--merge-tool block update)
       block))
    ("plan"
     (let ((block (or (alcove-turn--find turn 'plan nil)
                      (alcove-turn--add turn (alcove-turn-block-create :kind 'plan)))))
       (setf (alcove-turn-block-entries block) (plist-get update :entries))
       block))))

(defun alcove-turn--merge-tool (block update)
  "Copy the tool fields present in UPDATE into BLOCK."
  (cl-macrolet ((take (key slot)
                  `(when (plist-member update ,key)
                     (setf (,slot block) (plist-get update ,key)))))
    (take :title alcove-turn-block-title)
    (take :status alcove-turn-block-status)
    (take :kind alcove-turn-block-tool-kind)
    (take :locations alcove-turn-block-locations)
    (take :content alcove-turn-block-content)
    (take :rawInput alcove-turn-block-raw-input)
    (take :rawOutput alcove-turn-block-raw-output)))

(defun alcove-turn-add-request (turn request)
  "Add the permission REQUEST, a plist from the agent, to TURN."
  (alcove-turn--add turn (alcove-turn-block-create :kind 'request :request request)))

(defun alcove-turn-remove (turn block)
  "Remove BLOCK from TURN."
  (setf (alcove-turn-blocks turn) (delq block (alcove-turn-blocks turn))))

(defun alcove-turn-requests (turn)
  "Return TURN's unanswered permission requests, oldest first."
  (cl-remove-if-not (lambda (block) (eq (alcove-turn-block-kind block) 'request))
                    (alcove-turn-blocks turn)))

(defun alcove-turn--text (block)
  "Return the text accumulated in BLOCK."
  (apply #'concat (reverse (alcove-turn-block-chunks block))))

(defun alcove-turn-answer (turn)
  "Return TURN's answer: everything the agent said, without its thoughts."
  (string-trim
   (mapconcat #'identity
              (delete "" (mapcar (lambda (block)
                                   (if (eq (alcove-turn-block-kind block) 'message)
                                       (string-trim (alcove-turn--text block))
                                     ""))
                                 (alcove-turn-blocks turn)))
              "\n\n")))

;;;; Paths

(defun alcove-turn--relative (path root)
  "Return PATH relative to ROOT when it lies inside it."
  (if (and root (stringp path) (file-name-absolute-p path)
           (string-prefix-p (file-name-as-directory root) path))
      (file-relative-name path root)
    path))

(defun alcove-turn--relativize (text root)
  "Shorten absolute paths under ROOT inside TEXT."
  (if (and root (stringp text))
      (string-replace (file-name-as-directory root) "" text)
    text))

(defun alcove-turn-edited-files (turn)
  "Return the files TURN changed, as absolute paths."
  (let ((files (copy-sequence (alcove-turn-written turn))))
    (dolist (block (alcove-turn-blocks turn))
      (when (and (eq (alcove-turn-block-kind block) 'tool)
                 (member (alcove-turn-block-tool-kind block) '("edit" "delete" "move"))
                 (equal (alcove-turn-block-status block) "completed"))
        (dolist (location (alcove-turn-block-locations block))
          (push (plist-get location :path) files))
        (dolist (content (alcove-turn-block-content block))
          (when (equal (plist-get content :type) "diff")
            (push (plist-get content :path) files)))))
    (delete-dups (cl-remove-if-not
                  (lambda (file) (and (stringp file) (not (directory-name-p file))))
                  files))))

;;;; Drawing blocks

(defun alcove-turn-divider (label)
  "Return the rule that opens the agent's reply, naming LABEL."
  (concat (propertize (concat "── " label " ") 'face 'alcove-divider-label)
          (propertize " " 'face '(:inherit alcove-divider :strike-through t)
                      'display '(space :align-to right))
          "\n"))

(defun alcove-turn-block-string (block running root width &optional full)
  "Return the text for BLOCK.
RUNNING is non-nil while the turn is in progress; ROOT shortens paths;
WIDTH limits one-line summaries.  FULL shows everything: whole
thoughts, what each tool was given and printed, and the answers to
permission requests."
  (pcase (alcove-turn-block-kind block)
    ('message (let ((text (alcove-turn--text block)))
                (if (string-empty-p text) "" (concat (string-trim-left text "\n+") "\n"))))
    ('thought (alcove-turn--thought-string block width full))
    ('tool (concat (alcove-turn--tool-string block running root)
                   (and full (alcove-turn--tool-detail block root))))
    ('plan (alcove-turn--plan-string block))
    ('request (alcove-turn--request-string block root))
    ('decision (if full (alcove-turn--decision-string block root) ""))
    (_ "")))

(defun alcove-turn-separator (previous block)
  "Return the spacing to put between PREVIOUS and BLOCK.
Paragraphs of the answer and the indented lines of work between them
are set apart by a blank line."
  (if (and previous
           (or (eq (alcove-turn-block-kind block) 'message)
               (eq (alcove-turn-block-kind previous) 'message)))
      "\n"
    ""))

(defun alcove-turn--thought-string (block width &optional full)
  "Return the thought BLOCK as configured by `alcove-show-thoughts', within WIDTH.
FULL shows all of it whatever the setting."
  (let ((text (string-trim (alcove-turn--text block))))
    (cond
     ((string-empty-p text) "")
     ((or full (eq alcove-show-thoughts 'full))
      ;; Lines after the first sit under it, whether they wrap or not.
      (concat "  " (propertize (alcove-turn-glyph 'thought) 'face 'alcove-thought) " "
              (propertize text 'face 'alcove-thought 'line-prefix "    " 'wrap-prefix "    ")
              "\n"))
     ((null alcove-show-thoughts) "")
     (t
      (let ((line (car (last (split-string text "\n+" t "[ \t]+")))))
        (concat "  " (propertize (alcove-turn-glyph 'thought) 'face 'alcove-thought) " "
                (propertize (truncate-string-to-width
                             line (max 10 (- width 6)) nil nil (alcove-turn-glyph 'more))
                            'face 'alcove-thought)
                "\n"))))))

(defun alcove-turn--status-glyph (status running)
  "Return the glyph for a tool STATUS, animated while RUNNING."
  (pcase status
    ("completed" (propertize (alcove-turn-glyph 'done) 'face 'alcove-done))
    ("failed" (propertize (alcove-turn-glyph 'failed) 'face 'alcove-failed))
    ("in_progress" (if running
                       (propertize (alcove-turn-spinner) 'face 'alcove-running)
                     (propertize (alcove-turn-glyph 'cancelled) 'face 'alcove-summary)))
    (_ (propertize (alcove-turn-glyph 'pending) 'face 'alcove-summary))))

(defun alcove-turn--tool-title (block root)
  "Return a short, readable title for the tool BLOCK.
Paths under ROOT are shortened."
  (let* ((title (string-trim (or (alcove-turn-block-title block) "")))
         (title (car (split-string title "\n")))
         (title (alcove-turn--relativize title root)))
    (if (string-empty-p (or title ""))
        (capitalize (or (alcove-turn-block-tool-kind block) "tool"))
      title)))

(defun alcove-turn--tool-string (block running root)
  "Return the one-line view of the tool BLOCK.
RUNNING animates it while the turn is in progress; ROOT shortens paths."
  (concat "  " (alcove-turn--status-glyph (alcove-turn-block-status block) running) " "
          (propertize (alcove-turn--tool-title block root) 'face 'alcove-tool)
          "\n"))

(defun alcove-turn--command (block)
  "Return the shell command the tool BLOCK ran, if it ran one."
  (let ((command (plist-get (alcove-turn-block-raw-input block) :command)))
    (cond ((and (stringp command) (not (string-blank-p command))) command)
          ((and (or (consp command) (and (vectorp command) (> (length command) 0)))
                (cl-every #'stringp command))
           (mapconcat #'shell-quote-argument command " ")))))

(defun alcove-turn--unfence (text)
  "Return TEXT without a Markdown code fence around all of it."
  (if (string-match "\\`[ \t]*```[^\n]*\n\\(\\(?:.\\|\n\\)*?\\)\n?[ \t]*```[ \t]*\\'" text)
      (match-string 1 text)
    text))

(defun alcove-turn--tool-output (block root)
  "Return what the tool BLOCK printed or changed, as lines, or nil.
Agents share output as text, as diffs, or only in their raw report."
  (let ((lines nil))
    (dolist (item (alcove-turn-block-content block))
      (pcase (plist-get item :type)
        ("content"
         (when-let* ((text (alcove-turn--chunk-text (plist-get item :content))))
           (setq lines (append lines (split-string (alcove-turn--unfence (string-trim-right text))
                                                   "\n")))))
        ("diff"
         (setq lines
               (append lines
                       (list (propertize (alcove-turn--relative (plist-get item :path) root)
                                         'face 'alcove-summary))
                       (mapcar (lambda (line)
                                 (propertize line 'face (if (string-prefix-p "+" line)
                                                            'diff-indicator-added
                                                          'diff-indicator-removed)))
                               (ignore-errors
                                 (alcove-turn--diff-lines (plist-get item :oldText)
                                                         (plist-get item :newText)))))))))
    (unless lines
      (let* ((raw (alcove-turn-block-raw-output block))
             (text (cond ((stringp raw) raw)
                         ((and (consp raw) (stringp (plist-get raw :output)))
                          (plist-get raw :output)))))
        (when (and text (not (string-blank-p text)))
          (setq lines (split-string (alcove-turn--unfence (string-trim-right text)) "\n")))))
    lines))

(defvar alcove-turn-fold-map (make-sparse-keymap)
  "Keymap on the line that opens folded output; alcove.el binds it.")

(defun alcove-turn-fold (lines indent face)
  "Return LINES, each after INDENT and in FACE, folded after `alcove-output-lines'.
The line standing for the rest opens it, through `alcove-turn-unfold'."
  (let* ((format-line (lambda (line)
                        (concat indent (propertize line 'face (or (get-text-property 0 'face line)
                                                                  face))
                                "\n")))
         (shown (seq-take lines alcove-output-lines))
         (rest (nthcdr (length shown) lines)))
    (concat
     (mapconcat format-line shown "")
     (when rest
       (propertize (concat indent
                           (propertize (format "%s %d more line%s" (alcove-turn-glyph 'more)
                                               (length rest) (if (cdr rest) "s" ""))
                                       'face 'alcove-summary)
                           "\n")
                   'alcove-fold (mapconcat format-line rest "")
                   'keymap alcove-turn-fold-map
                   'mouse-face 'highlight
                   'help-echo "Click or press RET to show the rest")))))

(defun alcove-turn-unfold (pos)
  "Replace the folded line at POS with the lines it stands for."
  (when-let* ((rest (get-text-property pos 'alcove-fold)))
    (let* ((start (or (previous-single-property-change (1+ pos) 'alcove-fold) (point-min)))
           (end (or (next-single-property-change pos 'alcove-fold) (point-max)))
           (read-only (get-text-property start 'read-only))
           (inhibit-read-only t))
      (save-excursion
        (goto-char start)
        (delete-region start end)
        (insert rest)
        (when read-only
          (add-text-properties start (point)
                               '(read-only t front-sticky (read-only) rear-nonsticky t)))))))

(defun alcove-turn--tool-detail (block root)
  "Return what the tool BLOCK was given and what it printed, for the full history."
  (let ((command (alcove-turn--command block))
        (output (alcove-turn--tool-output block root)))
    (concat
     (and command
          (propertize (concat "    $ " (alcove-turn--relativize command root) "\n")
                      'face 'alcove-code 'wrap-prefix "      "))
     (and output (alcove-turn-fold output "    " 'alcove-output)))))

(defun alcove-turn--plan-string (block)
  "Return the plan BLOCK as a checklist."
  (mapconcat
   (lambda (entry)
     (pcase (plist-get entry :status)
       ("completed" (concat "  " (propertize (alcove-turn-glyph 'finished) 'face 'alcove-done)
                            " " (propertize (plist-get entry :content) 'face 'alcove-summary) "\n"))
       ("in_progress" (concat "  " (propertize (alcove-turn-glyph 'doing) 'face 'alcove-running)
                              " " (plist-get entry :content) "\n"))
       (_ (concat "  " (propertize (alcove-turn-glyph 'todo) 'face 'alcove-summary)
                  " " (plist-get entry :content) "\n"))))
   (alcove-turn-block-entries block) ""))

;;;; Permission requests

(defvar alcove-turn-option-map (make-sparse-keymap)
  "Keymap on each option of a permission request; alcove.el binds it.")

(defun alcove-turn--diff-lines (old new)
  "Return the changed lines between the strings OLD and NEW, as a list."
  (let ((a (make-temp-file "alcove-old")) (b (make-temp-file "alcove-new")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (or old "") nil a nil 'silent)
            (write-region (or new "") nil b nil 'silent))
          (with-temp-buffer
            (call-process diff-command nil t nil "-U0" a b)
            (cl-loop for line in (split-string (buffer-string) "\n" t)
                     when (and (string-match-p "\\`[-+]" line)
                               (not (string-match-p "\\`\\(---\\|\\+\\+\\+\\) " line)))
                     collect line)))
      (delete-file a)
      (delete-file b))))

(defun alcove-turn--request-preview (tool root)
  "Return preview lines for the tool call TOOL awaiting permission.
Paths under ROOT are shortened."
  (let* ((diff (cl-find "diff" (plist-get tool :content)
                        :key (lambda (c) (plist-get c :type)) :test #'equal))
         (command (plist-get (plist-get tool :rawInput) :command)))
    (cond
     (diff
      (let* ((lines (ignore-errors (alcove-turn--diff-lines (plist-get diff :oldText)
                                                           (plist-get diff :newText))))
             (shown (seq-take lines alcove-diff-preview-lines))
             (hidden (- (length lines) (length shown))))
        (append
         (mapcar (lambda (line)
                   (propertize line 'face (if (string-prefix-p "+" line)
                                              'diff-indicator-added
                                            'diff-indicator-removed)))
                 shown)
         (when (> hidden 0)
           (list (propertize (format "%s %d more line%s" (alcove-turn-glyph 'more)
                                     hidden (if (= hidden 1) "" "s"))
                             'face 'alcove-summary))))))
     ((stringp command)
      (list (propertize (concat "$ " (alcove-turn--relativize command root))
                        'face 'alcove-code))))))

(defun alcove-turn-request-title (request root)
  "Return the one-line title of the permission REQUEST, paths under ROOT shortened."
  (let* ((tool (plist-get request :toolCall))
         (title (alcove-turn--relativize
                 (or (plist-get tool :title) (plist-get tool :kind) "Permission")
                 root)))
    (car (split-string (string-trim title) "\n"))))

(defun alcove-turn--request-string (block root)
  "Return the permission request BLOCK, with paths under ROOT shortened.
Each option is a line of its own; RET on it, or a click, chooses it."
  (let ((request (alcove-turn-block-request block)))
    (concat
     "  " (propertize (alcove-turn-glyph 'request) 'face 'alcove-request) " "
     (propertize (alcove-turn-request-title request root) 'face 'alcove-request) "\n"
     (mapconcat (lambda (line)
                  (propertize (concat "    " line "\n") 'wrap-prefix "      "))
                (alcove-turn--request-preview (plist-get request :toolCall) root) "")
     (mapconcat (lambda (option)
                  ;; The whole line, so RET works wherever the cursor is on it.
                  (propertize (concat "    " (propertize (alcove-turn-glyph 'unselected)
                                                         'face 'alcove-summary)
                                      " " (plist-get option :name) "\n")
                              'alcove-option option
                              'keymap alcove-turn-option-map
                              'mouse-face 'highlight
                              'help-echo "Click or press RET to choose this"))
                (plist-get request :options) ""))))

(defun alcove-turn--decision-string (block root)
  "Return the answered request BLOCK, for the full history."
  (concat "  " (propertize (alcove-turn-glyph 'request) 'face 'alcove-summary) " "
          (propertize (concat (alcove-turn-request-title (alcove-turn-block-request block) root)
                              " " (alcove-turn-glyph 'arrow) " "
                              (or (alcove-turn-block-answer block) "no answer"))
                      'face 'alcove-summary)
          "\n"))

;;;; The finished turn

(defun alcove-turn--duration (turn)
  "Return how long TURN took, as text."
  (let ((seconds (round (- (or (alcove-turn-finished turn) (float-time))
                           (alcove-turn-started turn)))))
    (if (< seconds 60)
        (format "%ds" seconds)
      (format "%dm %02ds" (/ seconds 60) (% seconds 60)))))

(defun alcove-turn-summary (turn root)
  "Return the line saying what TURN did, naming files relative to ROOT.
Return nil when there is nothing worth saying, as when it failed at once."
  (let* ((tools (cl-remove-if-not (lambda (b) (eq (alcove-turn-block-kind b) 'tool))
                                  (alcove-turn-blocks turn)))
         (files (alcove-turn-edited-files turn))
         (commands (cl-count "execute" tools :key #'alcove-turn-block-tool-kind :test #'equal))
         (failed (cl-count "failed" tools :key #'alcove-turn-block-status :test #'equal))
         (stop (alcove-turn-stop-reason turn))
         (work
          (delq nil
                (list
                 (cond ((null files) nil)
                       ((<= (length files) 2)
                        (concat "edited "
                                (mapconcat (lambda (file)
                                             (alcove-turn--file-link file root))
                                           files ", ")))
                       (t (format "edited %d files" (length files))))
                 (and (> commands 0)
                      (format "ran %d command%s" commands (if (= commands 1) "" "s")))
                 (and (> failed 0)
                      (propertize (format "%d failed" failed) 'face 'alcove-failed))
                 (pcase stop
                   ("cancelled" "cancelled")
                   ("max_tokens" "stopped at the token limit")
                   ("max_turn_requests" "stopped at the request limit")
                   ("refusal" "refused")))))
         (parts (append work
                        (and (numberp (alcove-turn-started turn))
                             (numberp (alcove-turn-finished turn))
                             (list (alcove-turn--duration turn)))))
         (glyph (cond ((alcove-turn-error turn)
                       (propertize (alcove-turn-glyph 'failed) 'face 'alcove-failed))
                      ((equal stop "cancelled") (alcove-turn-glyph 'cancelled))
                      (t (propertize (alcove-turn-glyph 'done) 'face 'alcove-done)))))
    (unless (or (null parts) (and (alcove-turn-error turn) (null work)))
      (let ((text (string-join parts (concat " " (alcove-turn-glyph 'dot) " "))))
        ;; Appended, so the faces of failures and file names show through.
        (add-face-text-property 0 (length text) 'alcove-summary t text)
        (concat glyph " " text)))))

(defun alcove-turn--file-link (file root)
  "Return FILE, shortened under ROOT, as a link that opens it."
  (propertize (alcove-turn--relative file root)
              'face 'alcove-file-link
              'alcove-file file
              'mouse-face 'highlight
              'help-echo "Click or press RET to open this file"
              'keymap alcove-turn-file-map))

;;;; Markdown

(defcustom alcove-code-languages
  '(("elisp" . emacs-lisp-mode) ("emacs-lisp" . emacs-lisp-mode)
    ("sh" . sh-mode) ("bash" . sh-mode) ("shell" . sh-mode) ("zsh" . sh-mode)
    ("console" . sh-mode) ("js" . js-mode) ("javascript" . js-mode)
    ("ts" . typescript-ts-mode) ("typescript" . typescript-ts-mode)
    ("py" . python-mode) ("python" . python-mode) ("rb" . ruby-mode)
    ("rs" . rust-ts-mode) ("rust" . rust-ts-mode) ("go" . go-ts-mode)
    ("c++" . c++-mode) ("cpp" . c++-mode) ("yml" . yaml-ts-mode)
    ("json" . js-json-mode) ("diff" . diff-mode) ("patch" . diff-mode))
  "Major modes for fenced code blocks, by the language named after the fence.
Languages not listed here use `LANGUAGE-mode' when it exists."
  :type '(alist :key-type string :value-type function)
  :group 'alcove)

(defun alcove-turn--code-mode (language)
  "Return the major mode to highlight LANGUAGE with, or nil."
  (let ((mode (or (cdr (assoc (downcase language) alcove-code-languages))
                  (intern-soft (concat (downcase language) "-mode")))))
    (and mode (fboundp mode) mode)))

(defun alcove-turn--highlight-code (start end mode)
  "Highlight the text between START and END as MODE would."
  (let ((code (buffer-substring-no-properties start end))
        (faces nil))
    (with-temp-buffer
      (insert code)
      (delay-mode-hooks (ignore-errors (funcall mode)))
      (ignore-errors (font-lock-ensure))
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'face nil (point-max)))
                (face (get-text-property pos 'face)))
            (when face (push (list (1- pos) (1- next) face) faces))
            (setq pos next)))))
    (pcase-dolist (`(,from ,to ,face) faces)
      (put-text-property (+ start from) (+ start to) 'face face))))

(defun alcove-turn-fontify-markdown (start end)
  "Highlight the Markdown in the answer between START and END."
  (save-excursion
    (save-restriction
      (narrow-to-region start end)
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*```\\([[:alnum:]+#-]*\\).*\n" nil t)
        (let ((fence-start (match-beginning 0))
              (body (point))
              (mode (alcove-turn--code-mode (match-string 1))))
          (put-text-property fence-start body 'face 'alcove-markup)
          (when (re-search-forward "^[ \t]*```[ \t]*$" nil 'move)
            (put-text-property (match-beginning 0) (match-end 0) 'face 'alcove-markup)
            (when mode (alcove-turn--highlight-code body (match-beginning 0) mode))
            (put-text-property fence-start (point) 'alcove-code-block t))))
      (alcove-turn--fontify-inline))))

(defun alcove-turn--outside-code-p (pos)
  "Return non-nil if POS is not inside a fenced code block."
  (not (get-text-property pos 'alcove-code-block)))

(defun alcove-turn--fontify-inline ()
  "Highlight headings, emphasis and inline code outside code blocks."
  (goto-char (point-min))
  (while (re-search-forward "^\\(#+ \\)\\(.+\\)$" nil t)
    (when (alcove-turn--outside-code-p (match-beginning 0))
      (put-text-property (match-beginning 1) (match-end 1) 'face 'alcove-markup)
      (put-text-property (match-beginning 2) (match-end 2) 'face 'alcove-heading)))
  (goto-char (point-min))
  (while (re-search-forward "\\*\\*\\([^*\n]+\\)\\*\\*" nil t)
    (when (alcove-turn--outside-code-p (match-beginning 0))
      (put-text-property (match-beginning 0) (match-beginning 1) 'face 'alcove-markup)
      (put-text-property (match-end 1) (match-end 0) 'face 'alcove-markup)
      (add-face-text-property (match-beginning 1) (match-end 1) 'bold)))
  (goto-char (point-min))
  (while (re-search-forward "\\(?:^\\|[^*[:alnum:]]\\)\\(\\*\\)\\([^*[:space:]]\\(?:[^*\n]*[^*[:space:]]\\)?\\)\\(\\*\\)\\(?:[^*[:alnum:]]\\|$\\)"
                            nil t)
    (when (alcove-turn--outside-code-p (match-beginning 2))
      (put-text-property (match-beginning 1) (match-end 1) 'face 'alcove-markup)
      (put-text-property (match-beginning 3) (match-end 3) 'face 'alcove-markup)
      (add-face-text-property (match-beginning 2) (match-end 2) 'italic))
    (goto-char (match-end 3)))
  (goto-char (point-min))
  (while (re-search-forward "`\\([^`\n]+\\)`" nil t)
    (when (alcove-turn--outside-code-p (match-beginning 0))
      (put-text-property (match-beginning 0) (match-beginning 1) 'face 'alcove-markup)
      (put-text-property (match-end 1) (match-end 0) 'face 'alcove-markup)
      (put-text-property (match-beginning 1) (match-end 1) 'face 'alcove-code))))

(provide 'alcove-turn)
;;; alcove-turn.el ends here
