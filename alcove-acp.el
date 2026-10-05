;;; alcove-acp.el --- Agent Client Protocol transport for alcove  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;; Author: nottzaid
;; URL: https://github.com/nottzaid/emacs-oc

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A small client for the Agent Client Protocol
;; <https://agentclientprotocol.com>: JSON-RPC 2.0 with one message
;; per line on an agent's standard input and output.
;;
;; This file moves messages and nothing else.  It starts an agent,
;; performs the `initialize' handshake, correlates responses with
;; requests, and hands incoming requests and notifications to the
;; handlers given to `alcove-acp-start'.  Everything about sessions,
;; buffers and frames lives in alcove.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst alcove-acp-protocol-version 1
  "The ACP protocol version this client speaks.")

(define-error 'alcove-acp-error "Agent error")

(defvar alcove-acp-trace-functions nil
  "Abnormal hook run for every message line sent or received.
Each function is called with three arguments: the connection, the
symbol `in' or `out', and the raw JSON line.")

(cl-defstruct (alcove-acp (:constructor alcove-acp--make)
                         (:copier nil))
  "A connection to one agent process."
  name process stderr
  (next-id 0)
  (pending (make-hash-table :test #'eql))
  request-handler notification-handler exit-handler
  agent-capabilities agent-info auth-methods
  ready)

;;;; Starting and stopping

(cl-defun alcove-acp-start (&key name command client-info client-capabilities
                                on-request on-notification on-exit
                                on-ready on-error)
  "Start the agent COMMAND and return its connection.
NAME labels the process and its buffers.  COMMAND is a list of
program and arguments.  CLIENT-INFO and CLIENT-CAPABILITIES are sent
as-is during `initialize'.

ON-REQUEST is called with the connection, a method name, its params
and a REPLY function; it must eventually call REPLY with a result, or
with nil and an error plist (:code :message).  ON-NOTIFICATION is
called with the connection, a method name and its params.  ON-EXIT is
called with the connection and a description of how the process
ended.  ON-READY is called with the connection once the handshake
succeeds, ON-ERROR with an error plist if it fails."
  (let* ((stderr (get-buffer-create (format " *alcove %s stderr*" name)))
         (conn (alcove-acp--make :name name :stderr stderr
                                :request-handler on-request
                                :notification-handler on-notification
                                :exit-handler on-exit))
         (process
          (make-process
           :name (format "alcove-%s" name)
           :command command
           :buffer (generate-new-buffer (format " *alcove %s*" name))
           ;; A silent sentinel, so the buffer holds only what the agent said.
           :stderr (make-pipe-process :name (format "alcove-%s stderr" name)
                                      :buffer (with-current-buffer stderr
                                                (erase-buffer)
                                                stderr)
                                      :noquery t
                                      :sentinel #'ignore)
           :connection-type 'pipe
           :coding 'utf-8-unix
           :noquery t
           :filter #'alcove-acp--filter
           :sentinel #'alcove-acp--sentinel)))
    (process-put process 'alcove-acp conn)
    (setf (alcove-acp-process conn) process)
    (alcove-acp-request
     conn "initialize"
     (list :protocolVersion alcove-acp-protocol-version
           :clientCapabilities client-capabilities
           :clientInfo client-info)
     (lambda (result)
       (setf (alcove-acp-agent-capabilities conn)
             (plist-get result :agentCapabilities)
             (alcove-acp-agent-info conn) (plist-get result :agentInfo)
             (alcove-acp-auth-methods conn) (plist-get result :authMethods)
             (alcove-acp-ready conn) t)
       (when on-ready (funcall on-ready conn)))
     on-error)
    conn))

(defun alcove-acp-live-p (conn)
  "Return non-nil if CONN's agent process is running."
  (and conn (process-live-p (alcove-acp-process conn))))

(defun alcove-acp-stop (conn)
  "Stop CONN's agent process and fail its outstanding requests."
  (when-let* ((process (and conn (alcove-acp-process conn))))
    (when (process-live-p process)
      (delete-process process))))

(defun alcove-acp-stderr-tail (conn &optional lines)
  "Return the last LINES (default 5) of CONN's standard error."
  (let ((buffer (alcove-acp-stderr conn)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-max))
          (skip-chars-backward " \t\n")
          (let ((end (point)))
            (forward-line (- 1 (or lines 5)))
            (string-trim (buffer-substring-no-properties
                          (line-beginning-position) end))))))))

;;;; Sending

(defun alcove-acp--send (conn message)
  "Write MESSAGE, a plist, to CONN as one JSON line."
  (let ((line (decode-coding-string
               (json-serialize (cons :jsonrpc (cons "2.0" message)))
               'utf-8)))
    (run-hook-with-args 'alcove-acp-trace-functions conn 'out line)
    (process-send-string (alcove-acp-process conn) (concat line "\n"))))

(defun alcove-acp-request (conn method params &optional on-success on-error)
  "Send METHOD with PARAMS to CONN and return the request id.
ON-SUCCESS is called with the result, ON-ERROR with an error plist
holding :code and :message.  Without ON-ERROR, failures are reported
in the echo area."
  (let ((id (cl-incf (alcove-acp-next-id conn))))
    (puthash id (cons on-success on-error) (alcove-acp-pending conn))
    (alcove-acp--send conn (list :id id :method method :params params))
    id))

(defun alcove-acp-notify (conn method params)
  "Send the notification METHOD with PARAMS to CONN."
  (alcove-acp--send conn (list :method method :params params)))

(defun alcove-acp-request-sync (conn method params &optional timeout)
  "Send METHOD with PARAMS to CONN and wait for the result.
Signal `alcove-acp-error' if the agent answers with an error, and
`user-error' after TIMEOUT seconds (default 30).  \\[keyboard-quit]
stops waiting.  Never call this from a process filter or handler."
  (let* ((done nil) result failure
         (deadline (+ (float-time) (or timeout 30))))
    (alcove-acp-request conn method params
                       (lambda (value) (setq done t result value))
                       (lambda (err) (setq done t failure err)))
    (while (and (not done) (< (float-time) deadline)
                (alcove-acp-live-p conn))
      (accept-process-output (alcove-acp-process conn) 0.05))
    (cond (failure (signal 'alcove-acp-error (list (alcove-acp-error-text failure))))
          (done result)
          ((not (alcove-acp-live-p conn))
           (signal 'alcove-acp-error (list "the agent exited")))
          (t (user-error "%s did not answer %s in time"
                         (alcove-acp-name conn) method)))))

(defun alcove-acp-error-text (err)
  "Return a readable description of the error plist ERR."
  (let* ((message (plist-get err :message))
         (data (plist-get err :data))
         (details (cond ((stringp data) data)
                        ((consp data) (or (plist-get data :message)
                                          (plist-get data :details)
                                          (plist-get data :error))))))
    (cond ((and (stringp details) (not (string-empty-p details))
                (not (equal details message)))
           ;; JSON-RPC's own names for errors say nothing the details don't.
           (if (and message (not (member message '("Internal error" "Invalid params"
                                                   "Invalid request" "Server error"))))
               (format "%s: %s" message details)
             (concat (upcase (substring details 0 1)) (substring details 1))))
          (message message)
          (t (format "%S" err)))))

;;;; Receiving

(defun alcove-acp--filter (process output)
  "Collect OUTPUT from PROCESS and dispatch every complete line."
  (let ((conn (process-get process 'alcove-acp))
        (lines nil))
    (when (buffer-live-p (process-buffer process))
      (with-current-buffer (process-buffer process)
        (goto-char (point-max))
        (insert output)
        (when (string-search "\n" output)
          (goto-char (point-min))
          (let ((start (point-min)))
            (while (search-forward "\n" nil t)
              (push (buffer-substring-no-properties start (1- (point))) lines)
              (setq start (point)))
            (delete-region (point-min) start)))))
    (dolist (line (nreverse lines))
      (unless (string-blank-p line)
        (alcove-acp--dispatch conn line)))))

(defun alcove-acp--dispatch (conn line)
  "Route the JSON message LINE received on CONN."
  (run-hook-with-args 'alcove-acp-trace-functions conn 'in line)
  (let ((message (condition-case nil
                     (json-parse-string line :object-type 'plist
                                        :array-type 'list
                                        :null-object nil
                                        :false-object :false)
                   (json-error nil))))
    (when (consp message)
      (let ((id (plist-get message :id))
            (method (plist-get message :method)))
        (cond
         ((and method id) (alcove-acp--handle-request conn id method message))
         (method (alcove-acp--call (alcove-acp-notification-handler conn)
                                  conn method (plist-get message :params)))
         (id (alcove-acp--handle-response conn id message)))))))

(defun alcove-acp--handle-response (conn id message)
  "Deliver MESSAGE, the response to request ID, on CONN."
  (when-let* ((callbacks (gethash id (alcove-acp-pending conn))))
    (remhash id (alcove-acp-pending conn))
    (if-let* ((err (plist-get message :error)))
        (if (cdr callbacks)
            (alcove-acp--call (cdr callbacks) err)
          (message "%s: %s" (alcove-acp-name conn) (alcove-acp-error-text err)))
      (alcove-acp--call (car callbacks) (plist-get message :result)))))

(defun alcove-acp--handle-request (conn id method message)
  "Pass the agent's request METHOD (with ID and MESSAGE) on CONN to its handler."
  (let* ((answered nil)
         (reply (lambda (result &optional err)
                  (unless answered
                    (setq answered t)
                    (when (alcove-acp-live-p conn)
                      (alcove-acp--send
                       conn (if err
                                (list :id id :error err)
                              (list :id id :result result))))))))
    (condition-case err
        (if-let* ((handler (alcove-acp-request-handler conn)))
            (funcall handler conn method (plist-get message :params) reply)
          (funcall reply nil (list :code -32601 :message "Method not found")))
      (error (funcall reply nil (list :code -32603
                                      :message (error-message-string err)))))))

(defun alcove-acp--call (function &rest args)
  "Apply FUNCTION to ARGS, reporting rather than propagating errors."
  (when function
    (condition-case err
        (apply function args)
      (error (message "alcove: %s" (error-message-string err))))))

(defun alcove-acp--sentinel (process event)
  "Report that PROCESS ended with EVENT, then fail its outstanding requests.
The exit handler runs first, so it can explain the failure better than
the failed requests can."
  (unless (process-live-p process)
    (let ((conn (process-get process 'alcove-acp))
          (why (string-trim event)))
      (when (buffer-live-p (process-buffer process))
        (kill-buffer (process-buffer process)))
      (alcove-acp--call (alcove-acp-exit-handler conn) conn why)
      (let ((callbacks (hash-table-values (alcove-acp-pending conn))))
        (clrhash (alcove-acp-pending conn))
        (dolist (pair callbacks)
          (alcove-acp--call (cdr pair)
                           (list :code -32000
                                 :message (format "%s stopped (%s)"
                                                  (alcove-acp-name conn) why))))))))

(provide 'alcove-acp)
;;; alcove-acp.el ends here
