;;; romacs-agent-asks.el --- What a run asks of its user  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A request a run waits on, as its session keeps it: its id among
;; `romacs-agent-asks', and what it asks, for a list to show
;; and an answer given there to be about.

;;; Code:

(require 'romacs-agent-core)
(require 'romacs-agent-journal)

(defun romacs-agent--ask-says (event)
  "What EVENT asks as (TOOL TEXT KIND).
KIND is `command' for a whole command or `target' for a path or URL."
  (let ((input (plist-get event :input)) (questions (plist-get event :questions)) (tool (plist-get event :tool)))
    (cond (questions (list nil (car (split-string (or (car-safe (car questions)) "") "\n" t)) nil))
          ((plist-get event :plan) nil)
          ((hash-table-p input)
           (cl-loop for key in '("command" "file_path" "path" "url" "query" "description")
                    for value = (gethash key input)
                    when (and (stringp value) (not (string-blank-p value)))
                    return (list tool value
                                 (cond ((member key '("file_path" "path" "url")) 'target)
                                       ((plist-get event :whole-command) 'command)))
                    finally return (list tool)))
          (t (list tool)))))

(defun romacs-agent--add-ask (session id event)
  "Let SESSION wait for the user's answer to request ID, which EVENT makes."
  (romacs-agent--set-asks session (cons id (romacs-agent-asks session)))
  (romacs-agent--apply-driver-state session (list :ask-says (cons id (romacs-agent--ask-says event))))
  (when (plist-get event :questions)
    (romacs-agent--set-questions session (cons id (romacs-agent-questions session)))))

(provide 'romacs-agent-asks)
;;; romacs-agent-asks.el ends here
