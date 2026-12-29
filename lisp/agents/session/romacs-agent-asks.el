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
  "What EVENT asks, as (TOOL . TEXT).  With TEXT, keep TOOL only
when TEXT is the entire command and no other argument is left out.
A path or description alone cannot say what the tool will do."
  (let ((input (plist-get event :input)) (questions (plist-get event :questions)))
    (cond (questions (cons nil (car (split-string (or (car-safe (car questions)) "") "\n" t))))
          ((plist-get event :plan) (cons nil nil))
          (t (let ((text (when (hash-table-p input)
                           (cl-loop for key in '("command" "file_path" "path" "url" "query" "description")
                                    for value = (gethash key input)
                                    when (and (stringp value) (not (string-blank-p value))) return value))))
               (cons (when (or (not text)
                               (and (equal text (gethash "command" input))
                                    (= 1 (length (delq nil (hash-table-values input))))))
                       (plist-get event :tool))
                     text))))))

(defun romacs-agent--add-ask (session id event)
  "Let SESSION wait for the user's answer to request ID, which EVENT makes."
  (romacs-agent--set-asks session (cons id (romacs-agent-asks session)))
  (romacs-agent--apply-driver-state session (list :ask-says (cons id (romacs-agent--ask-says event))))
  (when (plist-get event :questions)
    (romacs-agent--set-questions session (cons id (romacs-agent-questions session)))))

(provide 'romacs-agent-asks)
;;; romacs-agent-asks.el ends here
