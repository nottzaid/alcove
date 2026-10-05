;;; alcove-frame.el --- Where alcove popups appear  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nottzaid
;; SPDX-License-Identifier: MIT

;; Author: nottzaid
;; URL: https://github.com/nottzaid/alcove

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A popup lives in a small frame of its own, or in a window of the
;; current frame on a text terminal.  Hiding a frame makes it
;; invisible rather than deleting it, so showing it again is instant
;; and keeps its window state.  Popup frames have predictable titles,
;; so a tiling window manager can be told to float them.

;;; Code:

(require 'cl-lib)

(defcustom alcove-display 'frame
  "Where popups appear.
`frame' gives each popup a small frame of its own; `window' uses a
window at the bottom of the selected frame.  Text terminals always
use `window'."
  :type '(choice (const :tag "A frame of its own" frame)
                 (const :tag "A window in the current frame" window))
  :group 'alcove)

(defcustom alcove-frame-title "alcove"
  "First word of every popup frame's title.
Titles read \"alcove · PROJECT\"; match \"^alcove\" in a window
manager rule to float popups."
  :type 'string
  :group 'alcove)

(defcustom alcove-frame-parameters
  '((width . 78) (height . 22)
    (minibuffer . t)
    (tool-bar-lines . 0) (menu-bar-lines . 0) (tab-bar-lines . 0)
    (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
    (internal-border-width . 14) (left-fringe . 8) (right-fringe . 0))
  "Frame parameters for popup frames."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'alcove)

(defcustom alcove-window-height 0.35
  "Height of the popup window when `alcove-display' is `window'."
  :type 'number
  :group 'alcove)

(defun alcove-frame--use-frame-p ()
  "Return non-nil if popups should get frames of their own."
  (and (eq alcove-display 'frame) (display-graphic-p)))

(defun alcove-frame-has-fringe-p ()
  "Return non-nil if popups get frames with a left fringe to draw in."
  (and (alcove-frame--use-frame-p)
       (> (or (alist-get 'left-fringe alcove-frame-parameters) 0) 0)))

(defun alcove-frame-of (buffer)
  "Return the live popup frame showing BUFFER, visible or not."
  (cl-find-if (lambda (frame)
                (eq (frame-parameter frame 'alcove-buffer) buffer))
              (frame-list)))

(defun alcove-frame-visible-p (buffer)
  "Return non-nil if BUFFER's popup can be seen."
  (if-let* ((frame (alcove-frame-of buffer)))
      (eq (frame-visible-p frame) t)
    (get-buffer-window buffer 'visible)))

(defun alcove-frame-selected-p (buffer)
  "Return non-nil if BUFFER's popup is the one in use."
  (and (eq (window-buffer (selected-window)) buffer)
       (alcove-frame-visible-p buffer)))

(defun alcove-frame--make (buffer title)
  "Make a popup frame titled TITLE showing BUFFER."
  (let* ((frame (make-frame `((name . ,title)
                              (alcove-buffer . ,buffer)
                              ,@alcove-frame-parameters)))
         (window (frame-root-window frame)))
    (set-window-buffer window buffer)
    (set-window-dedicated-p window t)
    ;; The fringe is for the prompt bar; the echo area needs none.
    (set-window-fringes (minibuffer-window frame) 0 0)
    frame))

(defun alcove-frame-show (buffer title)
  "Show BUFFER's popup, titled TITLE, and select it."
  (if (alcove-frame--use-frame-p)
      (let ((frame (or (alcove-frame-of buffer) (alcove-frame--make buffer title))))
        (make-frame-visible frame)
        (raise-frame frame)
        (select-frame-set-input-focus frame)
        (select-window (frame-root-window frame)))
    (select-window
     (display-buffer buffer `((display-buffer-reuse-window
                               display-buffer-in-side-window)
                              (side . bottom)
                              (window-height . ,alcove-window-height))))))

(defun alcove-frame-swap (window buffer)
  "Show BUFFER in WINDOW in place of its buffer, though WINDOW is dedicated."
  (let ((dedicated (window-dedicated-p window)))
    (set-window-dedicated-p window nil)
    (set-window-buffer window buffer)
    (set-window-dedicated-p window dedicated)))

(defun alcove-frame-replace (old new title)
  "Show NEW where OLD is shown, titled TITLE, and drop NEW's own frame.
NEW then has OLD's frame, or OLD's window when popups aren't frames."
  (let ((frame (alcove-frame-of old))
        (own (alcove-frame-of new)))
    (if frame
        (progn
          (when (and own (not (eq own frame)))
            (delete-frame own t))
          (set-frame-parameter frame 'alcove-buffer new)
          (set-frame-parameter frame 'name title)
          (alcove-frame-swap (frame-root-window frame) new))
      (when-let* ((window (get-buffer-window old t)))
        (alcove-frame-swap window new)))))

(defun alcove-frame-reveal (buffer title)
  "Bring BUFFER's popup, titled TITLE, into view if it is hidden."
  (unless (alcove-frame-visible-p buffer)
    (alcove-frame-show buffer title)))

(defun alcove-frame--visible-graphic-frames ()
  "Return how many graphical frames are visible."
  (cl-count-if (lambda (frame)
                 (and (display-graphic-p frame) (eq (frame-visible-p frame) t)))
               (frame-list)))

(defun alcove-frame-hide (buffer)
  "Hide BUFFER's popup without losing it."
  (if-let* ((frame (alcove-frame-of buffer)))
      (if (<= (alcove-frame--visible-graphic-frames) 1)
          (user-error "This is the only visible frame; alcove can't hide it")
        (make-frame-invisible frame t))
    (when-let* ((window (get-buffer-window buffer)))
      (if (window-parameter window 'window-side)
          (delete-window window)
        (quit-window nil window)))))

(defun alcove-frame-delete (buffer)
  "Delete BUFFER's popup frame, if it has one."
  (when-let* ((frame (alcove-frame-of buffer)))
    (if (and (eq (frame-visible-p frame) t)
             (<= (alcove-frame--visible-graphic-frames) 1))
        (set-frame-parameter frame 'alcove-buffer nil)
      (delete-frame frame t))))

(provide 'alcove-frame)
;;; alcove-frame.el ends here
