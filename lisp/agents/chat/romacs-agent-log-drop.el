;;; romacs-agent-log-drop.el --- Files let go on an agent chat  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Files another program lets go on a chat, or on its floating composer, are
;; linked at its draft's end (`romacs-agent-log--link-files'): the agent reads
;; them where they are.  Nothing is sent, copied or uploaded, and a queued
;; message the composer holds to edit is its draft as any other.

;;; Code:

(require 'dnd)
(require 'romacs-agent-log-core)
(require 'romacs-agent-log-draft)
(require 'romacs-agent-log-images)

(declare-function romacs-drop-names "romacs-drop" (paths))
(declare-function romacs-drop-tell "romacs-drop" (why))

(defun romacs-agent-log-drop--elsewhere-p ()
  "Whether this chat's agent runs on another computer."
  (or (not (romacs-agent-log--commands-p))
      (and-let* ((session romacs-agent-log--session) (cwd (romacs-agent-cwd session))) (file-remote-p cwd))))

(defun romacs-agent-log-drop--refusal ()
  "Why this chat takes no files now, or nil."
  (cond (romacs-agent-log--sending "Your message is being sent: drop the files again after it")
        ((romacs-agent-log-drop--elsewhere-p)
         (substitute-command-keys
          "This agent runs on another computer, without these files: \\[romacs-agent-chat-attach] links one by name"))))

(defun romacs-agent-log-drop (uris _action)
  "Link the files of URIS at the end of this chat's draft, as one edit."
  (when-let* ((why (romacs-agent-log-drop--refusal))) (user-error "%s" why))
  (let (good bad)
    (dolist (uri uris)
      (when-let* ((file (dnd-get-local-file-name uri t)))
        (if (romacs-agent-log-images-linkable-p file) (push file good) (push file bad))))
    (when good (romacs-agent-log--link-files (nreverse good)))
    (when bad (romacs-drop-tell (concat "A link cannot hold these names as they are: " (romacs-drop-names (nreverse bad)))))
    'copy))

(put 'romacs-agent-log-drop 'dnd-multiple-handler t)
(put 'romacs-agent-log-drop 'romacs-drop-label
     (lambda (what)
       (or (romacs-agent-log-drop--refusal) (list 'agent-attachment (concat "Attach " what) "your draft"))))

(provide 'romacs-agent-log-drop)
;;; romacs-agent-log-drop.el ends here
