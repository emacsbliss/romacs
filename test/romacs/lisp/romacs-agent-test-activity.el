;;; romacs-agent-test-activity.el --- Full worker projection for tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'romacs-agent-test-state)
(require 'romacs-agent-log-activity)

(defun romacs-agent-test-activity-lines (rows width &optional since)
  "Render the threads of the round begun SINCE, active subagents and
background commands in ROWS within WIDTH, from a cold read."
  (let ((romacs-agent-log-activity--width (or romacs-agent-log-activity--width width))
        (threads (romacs-agent-log-threads-of rows since)) (above nil))
    (cl-flet ((section (entries &optional joined)
                (when entries
                  (prog1 (concat (and above (not joined) "\n") (mapconcat #'cadr entries "")) (setq above t)))))
      (apply #'concat
             (section (romacs-agent-log-activity--thread-entries threads))
             (mapcar (lambda (group)
                       (section (romacs-agent-log-activity--group-entries (list group))
                                (and (eq (car group) 'Subagents) (not (romacs-agent-log-threads-over-p threads)))))
                     (romacs-agent-log-activity--groups rows))))))

(provide 'romacs-agent-test-activity)
;;; romacs-agent-test-activity.el ends here
