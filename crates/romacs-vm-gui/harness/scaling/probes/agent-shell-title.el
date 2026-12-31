;;; agent-shell-title.el --- scaling probe  -*- lexical-binding: t -*-

;; The title of a call whose shell invocation goes on after its quoted script,
;; so it is no single literal word.  A chat titles a call at its start and at
;; its end.  Searching for the closing quote costs about 10 instructions a
;; character.  Backtracking over the word grew with the fourth power of its
;; length past what the matcher remembers: 36 G at 8,192, 184 G at 12,288.
;; Both commands must fit the 65,536-character limit for unwrapping.
(scaling-probe agent-shell-title :n 30720 :k 2 :slope 40
  :setup (progn
           (require 'romacs-agent-shell)
           (let ((input (make-hash-table :test #'equal)))
             (puthash "command" (concat "/bin/bash -lc 'echo $HOME " (make-string n ?x) "' || true") input)
             input))
  :body (romacs-agent-shell-title it))
