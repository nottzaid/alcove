;;; alcove-fake-agent.el --- Replay a recorded agent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Plays the agent's side of a transcript recorded by alcove-record.el,
;; so tests can drive alcove against what real agents actually sent.
;; Emacs runs it in batch mode: load this file, call `alcove-fake-agent',
;; and give it the transcript FILE and project DIR as arguments.
;;
;; Whenever the client sends what the recording shows the client sending
;; next, the agent's messages that followed it are sent back, in order.
;; Client messages the recording doesn't have are refused, and recorded
;; client messages that never come are skipped along with the agent's
;; replies to them.  Response ids follow the client's own request ids,
;; and the recorded project directory, /project, becomes DIR.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar alcove-fake--entries nil
  "The transcript as a vector of (DIRECTION . MESSAGE).")

(defvar alcove-fake--next 0
  "Index of the next unplayed transcript entry.")

(defvar alcove-fake--ids (make-hash-table :test #'equal)
  "Map from recorded client request ids to live ones.")

(defvar alcove-fake--project "/project"
  "Directory that replaces /project in replayed messages.")

(defun alcove-fake--parse (line)
  "Parse the JSON LINE into an alist."
  (json-parse-string line :object-type 'alist :array-type 'array
                     :null-object :null :false-object :false))

(defun alcove-fake--load (file)
  "Read the transcript FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (vconcat
     (mapcar (lambda (line)
               (let ((entry (alcove-fake--parse line)))
                 (cons (intern (alist-get 'dir entry)) (alist-get 'msg entry))))
             (split-string (buffer-string) "\n" t)))))

(defun alcove-fake--send (message)
  "Write MESSAGE to standard output as one JSON line."
  (princ (string-replace
          "/project" alcove-fake--project
          (decode-coding-string (json-serialize message) 'utf-8)))
  (terpri))

(defun alcove-fake--kind (message)
  "Return MESSAGE's kind: `request', `notification' or `response'."
  (cond ((and (alist-get 'method message) (alist-get 'id message)) 'request)
        ((alist-get 'method message) 'notification)
        (t 'response)))

(defun alcove-fake--matches-p (recorded live)
  "Return non-nil if the LIVE client message plays the RECORDED one."
  (and (eq (alcove-fake--kind recorded) (alcove-fake--kind live))
       (if (eq (alcove-fake--kind live) 'response)
           (equal (alist-get 'id recorded) (alist-get 'id live))
         (equal (alist-get 'method recorded) (alist-get 'method live)))))

(defun alcove-fake--find (live)
  "Return the index of the next recorded client message LIVE plays."
  (cl-loop for i from alcove-fake--next below (length alcove-fake--entries)
           for (direction . recorded) = (aref alcove-fake--entries i)
           when (and (eq direction 'out) (alcove-fake--matches-p recorded live))
           return i))

(defun alcove-fake--reply (message)
  "Return the recorded agent MESSAGE ready to send, or nil to skip it."
  (if (eq (alcove-fake--kind message) 'response)
      (when-let* ((id (gethash (alist-get 'id message) alcove-fake--ids)))
        (cons (cons 'id id) (assq-delete-all 'id (copy-alist message))))
    message))

(defun alcove-fake--play-from (index)
  "Send the agent's messages from INDEX up to the client's next one."
  (setq alcove-fake--next index)
  (while (and (< alcove-fake--next (length alcove-fake--entries))
              (eq (car (aref alcove-fake--entries alcove-fake--next)) 'in))
    (when-let* ((message (alcove-fake--reply (cdr (aref alcove-fake--entries alcove-fake--next)))))
      (alcove-fake--send message))
    (cl-incf alcove-fake--next)))

(defun alcove-fake--receive (live)
  "Answer the client message LIVE."
  (if-let* ((index (alcove-fake--find live)))
      (progn
        (when (eq (alcove-fake--kind live) 'request)
          (puthash (alist-get 'id (cdr (aref alcove-fake--entries index)))
                   (alist-get 'id live) alcove-fake--ids))
        (alcove-fake--play-from (1+ index)))
    (when (eq (alcove-fake--kind live) 'request)
      (alcove-fake--send
       `((jsonrpc . "2.0") (id . ,(alist-get 'id live))
         (error . ((code . -32601)
                   (message . ,(format "%s is not in the transcript"
                                       (alist-get 'method live))))))))))

(defun alcove-fake-agent ()
  "Replay the transcript named on the command line."
  (setq alcove-fake--entries (alcove-fake--load (pop command-line-args-left))
        alcove-fake--project (or (pop command-line-args-left) "/project"))
  (condition-case nil
      (while t
        (let ((line (read-from-minibuffer "")))
          (unless (string-blank-p line)
            (alcove-fake--receive (alcove-fake--parse line)))))
    (end-of-file nil)))

(provide 'alcove-fake-agent)
;;; alcove-fake-agent.el ends here
