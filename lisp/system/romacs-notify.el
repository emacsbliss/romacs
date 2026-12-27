;;; romacs-notify.el --- Desktop notifications  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Shows a desktop notification through the system's own program:
;; notify-send on Linux, osascript on macOS.

;;; Code:

(defun romacs-notify--command (title body timeout urgency)
  (if (eq system-type 'darwin)
      (list "/usr/bin/osascript" "-e"
            (if body
                "on run argv\n display notification (item 2 of argv) with title (item 1 of argv)\nend run"
              "on run argv\n display notification (item 1 of argv) with title \"Romacs\"\nend run")
            "--" title)
    (append '("notify-send" "--app-name=Romacs")
            (when timeout (list (format "--expire-time=%d" timeout)))
            (when urgency (list (format "--urgency=%s" urgency)))
            (list "--" title))))

(defun romacs-notify (title &optional body timeout urgency on-failure)
  "Send TITLE and optional BODY to the desktop as local process arguments.
On Linux request TIMEOUT milliseconds and URGENCY.  Call ON-FAILURE
with the process event on unsuccessful exit.  Spawn errors propagate."
  (let ((default-directory temporary-file-directory))
    (make-process
     :name "romacs-notify" :buffer nil :noquery t :connection-type 'pipe
     :command (append (romacs-notify--command title body timeout urgency)
                      (when body (list body)))
     :sentinel (lambda (process event)
                 (when (and on-failure (memq (process-status process) '(exit signal))
                            (not (zerop (process-exit-status process))))
                   (funcall on-failure event))))))

(provide 'romacs-notify)
;;; romacs-notify.el ends here
