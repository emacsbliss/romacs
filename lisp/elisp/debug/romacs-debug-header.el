;;; romacs-debug-header.el --- Explain errors in the debugger  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Keep the explanation with the header so redisplay never recomputes it.
;; A frame is one line, cut at the window's edge.  The header breaks there
;; instead, by overlays, so the buffer's text stays as it is.

;;; Code:

(require 'backtrace)

(declare-function debugger--insert-header "debug" (args))
(declare-function romacs-debug-explain-context "romacs-debug-explain" (err callee args caller caller-args))

(defun romacs-debug-header--frame (frames)
  "Return the first non-signal frame in FRAMES if named."
  (while (and frames (eq (backtrace-frame-fun (car frames)) 'signal))
    (setq frames (cdr frames)))
  (let ((fun (and frames (backtrace-frame-fun (car frames)))))
    (and (symbolp fun) (car frames))))

(defun romacs-debug-header--hint (err buffer frame)
  "Explain ERR in BUFFER with possible FRAME, or return nil on failure."
  (ignore-errors
    (let ((caller (and frame (cadr (memq frame backtrace-frames)))))
      (with-current-buffer buffer
        (require 'romacs-debug-explain)
        (when-let* ((hint (romacs-debug-explain-context
                           err (and frame (backtrace-frame-fun frame))
                           (and frame (backtrace-frame-evald frame) (backtrace-frame-args frame))
                           (and caller (backtrace-frame-fun caller))
                           (and caller (backtrace-frame-evald caller) (backtrace-frame-args caller))))
                    (cause (plist-get hint :cause))
                    (next (plist-get hint :next)))
          (concat "  " (substring-no-properties cause)
                  (when-let* ((site (plist-get hint :site)))
                    (concat "\n  Enclosing call: " (substring-no-properties site)))
                  "\n  Next: " (substring-no-properties next) "\n"))))))

(defconst romacs-debug-header--rows 8
  "The most rows of a header line, so a long value leaves room for the frames.")

(defconst romacs-debug-header--hang "\n    "
  "What starts a row that continues a header line.")

(defun romacs-debug-header--breaks (line width)
  "Where LINE breaks to show in WIDTH columns, a list of indexes into it.
It breaks after a space if a row has one past its first half."
  (let ((from 0) (room width) (breaks nil) end)
    (while (and (length< breaks (1- romacs-debug-header--rows))
                (setq end (romacs--string-cut line room from)))
      (let ((space (string-match-p " [^ ]*\\'" (substring line from end))))
        (setq from (if (and space (> space (/ (- end from) 2))) (+ from space 1) (max end (1+ from)))
              room (max 1 (- width (1- (length romacs-debug-header--hang)))))
        ;; None before the newline: a character can be wider than the room.
        (when (length> line from) (push from breaks))))
    (nreverse breaks)))

(defvar-local romacs-debug-header--width nil
  "The columns this buffer's header is broken for.")

(defun romacs-debug-header--break (width)
  "Break this buffer's header lines to show in WIDTH columns."
  (save-excursion
    (goto-char (point-min))
    (let ((end (if (backtrace-get-index) (point)
                 (next-single-property-change (point) 'backtrace-index nil (point-max)))))
      (remove-overlays (point-min) end 'romacs-debug-header t)
      (while (< (point) end)
        (dolist (at (romacs-debug-header--breaks (buffer-substring (point) (pos-eol)) width))
          (let ((break (make-overlay (+ (point) at) (+ (point) at 1) nil t)))
            (overlay-put break 'romacs-debug-header t)
            (overlay-put break 'evaporate t)
            (overlay-put break 'before-string romacs-debug-header--hang)))
        (forward-line)))
    (setq romacs-debug-header--width width)))

(defun romacs-debug-header-fit (&rest _)
  "Break the header anew if the narrowest window that shows it has a new width."
  (when-let* ((windows (get-buffer-window-list nil nil 'visible))
              ;; Measuring a window selects it, which moves the buffer's point
              ;; to its: the text being written goes on where it was.
              (width (save-excursion (apply #'min (mapcar #'window-max-chars-per-line windows))))
              ((not (eql width romacs-debug-header--width))))
    (romacs-debug-header--break width)))

(defun romacs-debug-header-fit-again ()
  "Break the header of a buffer that got new text."
  (setq romacs-debug-header--width nil)
  (romacs-debug-header-fit))

(defun romacs-debug-header-unfit ()
  "Leave no breaks to another mode, which would not fit them again."
  (remove-overlays nil nil 'romacs-debug-header t))

(defun romacs-debug-header (args buffer)
  "Return a header printer for debugger ARGS raised in BUFFER.
Capture the explanation once so redrawing the backtrace keeps it."
  (let ((hint (when (eq (car args) 'error)
                (romacs-debug-header--hint
                 (cadr args) buffer (romacs-debug-header--frame backtrace-frames)))))
    (lambda ()
      (debugger--insert-header args)
      (when hint (insert hint))
      (romacs-debug-header-fit-again))))

(provide 'romacs-debug-header)
;;; romacs-debug-header.el ends here
