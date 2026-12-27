;;; romacs-problems-process.el --- Check buffer contents on stdin  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Runs one checker program per buffer and slot on the buffer's text.  A new
;; run replaces the old one, whose late output is dropped.

;;; Code:

(defun romacs-problems--cancel-process (slot)
  ;; A clone can inherit another buffer's process.  Invalidate our slot
  ;; before stopping anything, since the sentinel may run immediately.
  (let ((old (symbol-value slot)))
    (set (make-local-variable slot) nil)
    (when (and old (process-live-p old)
               (equal (process-get old 'romacs-problems-owner)
                      (cons (current-buffer) slot)))
      (kill-process old))))

(defun romacs-problems--finish-process (proc source slot output parser)
  (when (memq (process-status proc) '(exit signal))
    (unwind-protect
        (when (and (eq (process-status proc) 'exit)
                   (buffer-live-p source) (buffer-live-p output)
                   (eq proc (buffer-local-value slot source)))
          (with-current-buffer output
            (goto-char (point-min))
            (funcall parser proc source)))
      (when (buffer-live-p output) (kill-buffer output)))))

(put 'romacs-problems-run-process 'romacs-lint-cost '(process . "starts a checker"))
(defun romacs-problems-run-process (slot name command parser)
  "Run checker NAME with COMMAND on the whole current buffer.
SLOT is the buffer-local variable holding this checker's process.
COMMAND is an argument list or a function returning one in the widened
source buffer.  On normal exit, including nonzero status, call PARSER
with the process and source buffer at the start of the output buffer.
Only the latest run in SLOT may report.  Always dispose of its output."
  (romacs-problems--cancel-process slot)
  (save-restriction
    (widen)
    (let ((source (current-buffer))
          (output (generate-new-buffer (format " *%s*" name)))
          proc sent)
      (unwind-protect
          (progn
            (setq proc
                  (make-process
                   :name name :noquery t :connection-type 'pipe :buffer output
                   :command (if (functionp command) (funcall command) command)
                   :sentinel (lambda (process _event)
                               (romacs-problems--finish-process
                                process source slot output parser))))
            (process-put proc 'romacs-problems-owner (cons source slot))
            (set slot proc)
            (process-send-region proc (point-min) (point-max))
            (process-send-eof proc)
            (setq sent t))
        (unless sent
          (when (and proc (eq proc (symbol-value slot))) (set slot nil))
          (when (and proc (process-live-p proc)) (delete-process proc))
          (when (buffer-live-p output) (kill-buffer output)))))))

(provide 'romacs-problems-process)
;;; romacs-problems-process.el ends here
