;;; romacs-agent-attempt.el --- Launch attempts and their deadline -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; One launch attempt of a session at a time: its deadline, and how a launch
;; that fails or never comes up ends the session (`romacs-agent--launch-attempt').

;;; Code:
(require 'romacs-agent-core)
(require 'romacs-agent-supervisor)
(require 'romacs-agent-relay)
(require 'romacs-agent-state)
(require 'romacs-agent-lease)
(require 'romacs-agent-late)
(require 'romacs-agent-attach)

(defvar romacs-agent--attempts (make-hash-table :test #'eq :weakness 'key)
  "Each session launching to its attempt, (TOKEN TIMER RAN): TIMER the
attempt's deadline (`romacs-agent-start-deadline'), nil until it
launches; RAN non-nil once its run began.  One at a time: a new attempt
replaces an earlier one.")

(defvar romacs-agent--resuming (make-hash-table :test #'equal)
  "The ids of the sessions resumed whose launch waits for their move.")

(defun romacs-agent--set-resuming (session waiting)
  "Say whether SESSION, resumed, is WAITING for its launch."
  (if waiting (puthash (romacs-agent-id session) t romacs-agent--resuming)
    (remhash (romacs-agent-id session) romacs-agent--resuming)))

(defun romacs-agent--attempt (session)
  "Begin a launch attempt of SESSION: its token."
  (romacs-agent--attempt-over session)
  (romacs-agent--forget-stop session)
  (let ((token (list 'attempt)))
    (puthash session (list token nil nil) romacs-agent--attempts)
    token))

(defun romacs-agent--attempt-current-p (session token)
  "Whether TOKEN is SESSION's launch attempt still: no other began since,
and its deadline has not ended it."
  (eq (car (gethash session romacs-agent--attempts)) token))

(defun romacs-agent--attempt-over (session &optional _event)
  "SESSION's launch attempt is over: its deadline disarmed."
  (when-let* ((attempt (gethash session romacs-agent--attempts)))
    (when (timerp (nth 1 attempt)) (cancel-timer (nth 1 attempt)))
    (remhash session romacs-agent--attempts)))

(defun romacs-agent--attempt-ended (session event)
  "Its launch failed (EVENT): SESSION's attempt is over.  A run of it began:
its deadline now waits for the run to come up."
  (pcase (romacs-agent--own-type session event)
    ('unstarted (romacs-agent--attempt-over session))
    ('run (when-let* ((attempt (gethash session romacs-agent--attempts))) (setf (nth 2 attempt) t)))))

(add-hook 'romacs-agent-event-functions #'romacs-agent--attempt-ended 2)

(defun romacs-agent--attempt-due (session token)
  "The deadline of SESSION's launch attempt TOKEN.  Still `starting', or
`detached' with no run begun (its new supervisor never attached: a
session with records of an earlier run is taken for detached), it ends
failed.  A run that began and never came up is said failed and left
running: stopped here, its queue would resume it at once, and it may yet
come up."
  (when (romacs-agent--attempt-current-p session token)
    (let ((ran (nth 2 (gethash session romacs-agent--attempts))))
      (romacs-agent--attempt-over session)
      (when-let* ((how (romacs-agent--overdue-launch (romacs-agent-state session) ran)))
        (romacs-agent--set-resuming session nil)
        (romacs-agent--unstarted
         session (format (if (eq how 'silent) "its harness began but did not come up within %s s of its launch: stop it to try again"
                           "no run of its harness began within %s s of its launch")
                         romacs-agent-start-deadline)
         (eq how 'silent))))))

(defun romacs-agent--unstarted (session why &optional running)
  "End SESSION unstarted and failed, WHY its reason: shown in its view,
logged (`romacs-agent-issues-record', the usage log), its held notes
sent through another host, unless its supervisor is RUNNING."
  (let ((lease (romacs-agent--lease session)))
    (romacs-agent--raise session (list :type 'unstarted :seq (1+ (romacs-agent-seq session)) :text why))
    (when (fboundp 'romacs-usage-log-note)
      (romacs-usage-log-note "agent-unstarted" :session (romacs-agent-id session) :reason why))
    ;; An observer can have launched the next, whose host its notes wait for.
    (unless (or running (not (romacs-agent--leased-p session lease))) (romacs-agent--no-supervisor session))))

(defun romacs-agent--launch-failed (session err)
  "End SESSION unstarted for ERR, its launch's, while it is `starting'."
  (when (eq (romacs-agent-state session) 'starting)
    (romacs-agent--unstarted session (format "its supervisor could not start: %s" (error-message-string err)))))

(defun romacs-agent--launch-attempt (session launch)
  "Call LAUNCH, which launches SESSION, as one launch attempt with a
deadline (`romacs-agent-start-deadline', from the launch:
`romacs-agent--attempted')."
  (romacs-agent--attempted session (romacs-agent--attempt session) t launch))

(defun romacs-agent--attempted (session token now launch)
  "Call LAUNCH, SESSION's launch attempt TOKEN, unless the attempt is over
\(its deadline passed, another began).  An error or a quit in it ends
SESSION unstarted and failed, saying why, while it is `starting', as a
supervisor that never came up does: no attach is left to, and what waits
for its start would wait for ever.  NOW, called from where the attempt
began: the error then reaches that caller too."
  (when (romacs-agent--attempt-current-p session token)
    ;; Its deadline from now, the launch's start.
    (setf (nth 1 (gethash session romacs-agent--attempts))
          (run-at-time romacs-agent-start-deadline nil #'romacs-agent--attempt-due session token))
    (condition-case err (funcall launch)
      ((error quit)
       ;; One replaced as it was launched has no say in the next.
       (when (romacs-agent--attempt-current-p session token) (romacs-agent--launch-failed session err))
       (when now (signal (car err) (cdr err)))))))

(provide 'romacs-agent-attempt)
;;; romacs-agent-attempt.el ends here
