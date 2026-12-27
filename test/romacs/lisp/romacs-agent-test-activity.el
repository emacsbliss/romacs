;;; romacs-agent-test-activity.el --- Full worker projection for tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'romacs-agent-test-state)
(require 'romacs-agent-log-activity)

(defun romacs-agent-test-activity-lines (rows width &optional since)
  "Render the threads of the round begun SINCE, active subagents and
background commands in ROWS within WIDTH, from a cold read."
  (let* ((romacs-agent-log-activity--width (or romacs-agent-log-activity--width width))
         (threads (romacs-agent-log-threads-of rows since))
         (romacs-agent-log-activity--threads threads) (above nil))
    (cl-flet ((section (entries &optional joined)
                (when entries
                  (prog1 (concat (and above (not joined) "\n") (mapconcat #'cadr entries "")) (setq above t)))))
      (apply #'concat
             (section (romacs-agent-log-activity--thread-entries threads))
             (mapcar (lambda (group)
                       (section (romacs-agent-log-activity--group-entries (list group))
                                (and (eq (car group) 'Subagents) (not (romacs-agent-log-threads-over-p threads)))))
                     (romacs-agent-log-activity--groups rows))))))

(defun romacs-agent-test-collaboration (session step)
  "Fold STEP of a Codex collaboration on SESSION and return its events."
  (let ((json
         (pcase step
           ('spawn "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"collabAgentToolCall\",\"id\":\"spawn\",\"tool\":\"spawnAgent\",\"prompt\":\"Audit changes\",\"agentsStates\":{\"child\":{\"status\":\"running\"}}}}}")
           ('started "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"subAgentActivity\",\"id\":\"started\",\"kind\":\"started\",\"agentThreadId\":\"child\",\"agentPath\":\"/root/audit\"}}}")
           ('sleep "{\"method\":\"item/started\",\"params\":{\"threadId\":\"child\",\"item\":{\"type\":\"commandExecution\",\"id\":\"command\",\"command\":\"sleep 30\"}}}")
           ('turn-end "{\"method\":\"turn/completed\",\"params\":{\"threadId\":\"child\",\"turn\":{\"status\":\"completed\"}}}")
           ('read "{\"method\":\"item/started\",\"params\":{\"threadId\":\"child\",\"item\":{\"type\":\"commandExecution\",\"id\":\"read\",\"command\":\"cat tools/check\",\"commandActions\":[{\"type\":\"read\",\"path\":\"tools/check\"}]}}}")
           ('finished "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"subAgentActivity\",\"id\":\"finished\",\"kind\":\"completed\",\"agentThreadId\":\"child\",\"agentPath\":\"/root/audit\"}}}")
           (_ (error "Unknown collaboration step %s" step)))))
    (let ((events (romacs-agent--decode-driver-record session 'out (json-parse-string json))))
      (dolist (event events) (romacs-agent-ui-track-workers session event))
      events)))

(provide 'romacs-agent-test-activity)
;;; romacs-agent-test-activity.el ends here
