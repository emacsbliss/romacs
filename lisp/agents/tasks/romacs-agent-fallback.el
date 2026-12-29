;;; romacs-agent-fallback.el --- Going on past a cybersecurity filter -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A provider's cybersecurity filter can stop a turn of ordinary work.
;; Its driver says so (a `done' event's :failure `cyber').  The session
;; then goes on under the next harness of `romacs-agent-cyber-fallbacks',
;; as a switch by hand does: the same task, a new conversation briefed on
;; the old.  Asking the same model again mostly stops at the filter again,
;; and the prompt is never reworded to pass it.
;;
;; The parent of a delegated task is told of the switch, and of one its
;; harness made itself (a `status' event's :switched).  With nowhere to
;; go on, the stopped turn's end reaches it as any failure does.

;;; Code:
(require 'cl-lib)
(require 'romacs-agent-room)
(require 'romacs-agent-selection)
(require 'romacs-agent-renew)
(require 'romacs-agent-ends)
(require 'romacs-agent-wake)

(defcustom romacs-agent-cyber-fallbacks '((agy . "gemini-4-neon") (claude . "claude-opus-5-6"))
  "Where a session goes on when a cybersecurity filter stops its turn.
Each is (PROVIDER . MODEL), tried in order: PROVIDER a harness's symbol,
for the first account of its pool with room, or an instance's name; MODEL
nil for its default.  Those of the session's own harness are passed over.
A turn that goes on this way and is stopped again tries only the ones
after its own.  Nil: the session stays, its turn failed."
  :type '(repeat (cons (choice (symbol :tag "Harness") (string :tag "Instance"))
                       (choice (const :tag "Its default" nil) (string :tag "Model"))))
  :group 'romacs-agent)

(defun romacs-agent-fallback--rest (chain harness again)
  "The entries of CHAIN, each (HARNESS PROVIDER . MODEL), to try from HARNESS.
AGAIN: its turn was itself a fallback's, so only those after its own."
  (cl-remove harness (if again (cdr (cl-member harness chain :key #'car)) chain) :key #'car))

(defun romacs-agent-fallback--instance (provider model)
  "The enabled instance PROVIDER names that has room for MODEL, or nil."
  (when-let* ((instance (if (symbolp provider) (romacs-agent-pool-pick provider nil model)
                          (romacs-agent--configured provider)))
              ((plist-get instance :enabled))
              ((romacs-agent-room (plist-get instance :name))))
    instance))

(defun romacs-agent-fallback--target (session)
  "Where SESSION goes on from its stopped turn, (INSTANCE . MODEL), or nil."
  (let ((chain (cl-loop for (provider . model) in romacs-agent-cyber-fallbacks
                        for harness = (if (symbolp provider) provider
                                        (plist-get (romacs-agent--configured provider) :harness))
                        when harness collect (cl-list* harness provider model))))
    (cl-loop for (_ provider . model) in (romacs-agent-fallback--rest
                                          chain (romacs-agent-harness session)
                                          (equal (romacs-agent-own-turn session) romacs-agent--fallback-continue))
             for instance = (romacs-agent-fallback--instance provider model)
             when instance return (cons instance model))))

(defun romacs-agent-fallback--tell (session state text)
  "Tell the parent of SESSION TEXT, its STATE, unless none of its ends wake it."
  (when-let* ((id (plist-get (romacs-agent-options session) :parent))
              ((not (equal (romacs-agent-tools--wake-rule session) "none")))
              (parent (romacs-agent-load-session id))
              ((romacs-agent--goes-on-p parent)))
    (romacs-agent-tools--deliver parent (romacs-agent-tools--notice session state text) #'ignore nil nil 'next)))

(defun romacs-agent-fallback--switched (session end text outcome)
  "SESSION's switch from its stopped turn has OUTCOME; END is that turn's.
Done, its parent is told TEXT in END's place.  Failed, END goes to it."
  (if (eq (car outcome) :done)
      (progn
        (when end
          (romacs-agent-tools--write-answered session (car end))
          (romacs-agent-tools--owed-paid session))
        (romacs-agent-fallback--tell session "model switched" text))
    (remhash session romacs-agent--going-on)
    (romacs-agent--raise session (list :type 'error :text (format "Not switched to another model: %s" (cadr outcome))))
    (when end
      (remhash (car end) (romacs-agent-tools--answered-table session))
      (push end (romacs-agent-ends session))
      (romacs-agent--summary-stale (romacs-agent-id session))
      (romacs-agent-tools--wake session))))

(defun romacs-agent-fallback--go-on (session instance model)
  "Switch SESSION, its turn just stopped, to INSTANCE on MODEL.
Its end is held from its parent until the switch is made: a task that goes
on is not reported failed, nor given to another."
  (let* ((from (format "%s on %s" (or (romacs-agent-model session) "its model") (romacs-agent-provider session)))
         (to (format "%s on %s" (or model "the default model") (plist-get instance :name)))
         (end (car (romacs-agent-ends session)))
         (end (and (eql (car end) (romacs-agent-done-seq session)) end))
         (text (format "A cybersecurity filter stopped its turn with %s. The same task goes on with %s, \
in a new conversation briefed on this one. Its result comes as usual: do not delegate it again." from to)))
    (romacs-agent-switch-harness
     session (plist-get instance :name) model nil
     (romacs-agent-item (format "A cybersecurity filter stopped the last turn, run with %s. You now run with %s. \
Go on with the work from where it stopped." from to)
                        :own romacs-agent--fallback-continue)
     (lambda (outcome) (romacs-agent-fallback--switched session end text outcome)))
    (puthash session t romacs-agent--going-on)
    (when end (romacs-agent-tools--answer session (car end) t))
    (romacs-agent--raise session (list :type 'status :text (format "Stopped by a cybersecurity filter: going on with %s" to)))))

(defun romacs-agent-fallback--stopped (session)
  "SESSION's live turn was stopped by a cybersecurity filter: go on elsewhere.
A switch or renewal asked for already decides instead."
  (when-let* (((romacs-agent--limit-allowed-p session))
              ((not (or (romacs-agent--held-p session) (romacs-agent-pending-selection session)
                        (romacs-agent-renew-pending-switch session))))
              (target (romacs-agent-fallback--target session)))
    (condition-case err (romacs-agent-fallback--go-on session (car target) (cdr target))
      (user-error (romacs-agent--raise session (list :type 'error :text (error-message-string err)))))))

(defvar romacs-agent-fallback--told (make-hash-table :test #'eq :weakness 'key)
  "A session to the last (FROM . TO) switch of its harness's its parent was
told: a harness can switch anew each turn.")

(defun romacs-agent-fallback--on-event (session event)
  "Go on from a stopped turn of SESSION, or tell of a switch, as EVENT says."
  (pcase (plist-get event :type)
    ((or 'input 'unstarted) (remhash session romacs-agent--going-on))
    ('done (when (and (eq (plist-get event :failure) 'cyber) (romacs-agent--live-p session))
             (romacs-agent-fallback--stopped session)))
    ('status (when-let* ((switched (plist-get event :switched))
                         ((romacs-agent--live-p session))
                         ((not (equal switched (gethash session romacs-agent-fallback--told)))))
               (puthash session switched romacs-agent-fallback--told)
               (romacs-agent-fallback--tell session "model switched" (plist-get event :text))))))

;; Before a full context renews at the same end (`romacs-agent-renew--at-end').
(add-hook 'romacs-agent-event-functions #'romacs-agent-fallback--on-event -10)

(provide 'romacs-agent-fallback)
;;; romacs-agent-fallback.el ends here
