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
(require 'romacs-agent-journal)
(require 'romacs-agent-ends)
(require 'subr-x)
(require 'romacs-agent-preparation)
(require 'romacs-agent-providers)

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
  "Begin SESSION's attempt.  Its token remembers any prior cancellation."
  (romacs-agent--attempt-over session)
  (romacs-agent--forget-stop session)
  (let ((token (list (romacs-agent-cancelled session))))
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
    (remhash session romacs-agent--attempts)
    (romacs-agent--cancel-check (car attempt))))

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
    (if (romacs-agent--checking-p session)
        (romacs-agent--fail-check session (format "Before-launch check timed out after %s s" romacs-agent-start-deadline))
      (romacs-agent--launch-due session))))

(defun romacs-agent--launch-due (session)
  "End SESSION's overdue launch."
  (let ((ran (nth 2 (gethash session romacs-agent--attempts))))
    (romacs-agent--attempt-over session)
    (when-let* ((how (romacs-agent--overdue-launch (romacs-agent-state session) ran)))
      (romacs-agent--set-resuming session nil)
      (romacs-agent--void-run session)
      (romacs-agent--unstarted
       session (format (if (eq how 'silent) "its harness began but did not come up within %s s of its launch: stop it to try again"
                         "no run of its harness began within %s s of its launch")
                       romacs-agent-start-deadline)
       (eq how 'silent)))))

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

(defun romacs-agent--owner-key (lease)
  "Identify the editor and LEASE that own a pending check."
  (let ((pid (emacs-pid)))
    (format "checking:%d:%s:%s" pid (or (romacs-agent-tools--start-time pid) 0)
            (romacs-agent-lease-host-run lease))))

(define-error 'romacs-agent-busy-peer "Another editor is checking this session" 'user-error)

(defun romacs-agent--check-available (status)
  "Refuse to take over a live editor's check recorded in STATUS."
  (when (and status (string-prefix-p "checking:" status))
    (pcase-let* ((`(,_ ,owner ,start ,run) (split-string status ":"))
                 (pid (string-to-number owner)))
      (when (if (= pid (emacs-pid))
                (cl-loop for other being the hash-keys of romacs-agent--attempts
                         thereis (equal run (romacs-agent-lease-host-run (romacs-agent--lease other))))
              (and (> pid 0) (eql (signal-process pid 0) 0)
                   (or (equal start "0") (eql (string-to-number start) (romacs-agent-tools--start-time pid)))))
        (signal 'romacs-agent-busy-peer
                (list (format "Romacs process %s is checking this session before launch. Try again when it finishes" owner)))))))

(defun romacs-agent--hold-reason (status)
  "The user-facing reason for persisted check STATUS."
  (if (string-prefix-p "held:" status)
      (string-remove-prefix "held:" status)
    "Romacs stopped during a before-launch check.  Resume to try again."))

(defun romacs-agent--begin-existing-run (session launch &optional explicit)
  "Claim SESSION before checking for another editor, then call LAUNCH.
Stop or replacement during the manifest read revokes the same lease.
Unless EXPLICIT, reconcile a persisted hold or dead check without launching."
  (romacs-agent--begin-run
   session
   (lambda ()
     (let* ((lease (romacs-agent--lease session))
            (manifest (romacs-agent--manifest-of session))
            (status (and manifest (gethash "beforeLaunch" manifest))))
       (when status (romacs-agent--check-available status))
       (romacs-agent--check-launch session lease)
       (if (and (stringp status) (not explicit))
           (progn
             (romacs-agent--restore-check session status (gethash "beforeLaunchSeq" manifest))
             (when (romacs-agent--leased-p session lease)
               (romacs-agent--void-run session)
               (romacs-agent--changed session))
             nil)
         (when (and (stringp status) (not (romacs-agent-lease-check-error lease)))
           (setf (romacs-agent-lease-check-error lease) (romacs-agent--hold-reason status)))
         (funcall launch))))))

(put 'romacs-agent--save-check 'romacs-lint-cost '(wait . "writes the session manifest"))
(defun romacs-agent--save-check (session status &optional seq expected guard)
  "Keep SESSION's check STATUS and failure SEQ.
If EXPECTED is given, replace only that marker.  If GUARD is given,
refuse the write when it returns nil."
  (romacs-agent--change-manifest
   session (lambda (manifest)
             (when (and guard (not (funcall guard)))
               (user-error "Session stopped during a before-launch check"))
             (let ((old (gethash "beforeLaunch" manifest)))
               (when (and (not expected) (stringp old)) (romacs-agent--check-available old))
               (when (and expected (not (equal expected old)))
                 (user-error "Another launch replaced the before-launch check"))
               (list "beforeLaunch" (or status :null) "beforeLaunchSeq" (or seq :null)))))
  (let ((manifest (romacs-agent--manifest-of session)))
    (unless (and manifest (equal (gethash "beforeLaunch" manifest) status))
      (error "Could not save before-launch status for %s" (romacs-agent-title session)))))

(defun romacs-agent--clear-held-before-launch (session lease)
  "Clear SESSION's persisted hold right before spawning under LEASE."
  (when-let* ((held (romacs-agent--check-error session)))
    (romacs-agent--save-check
     session nil nil nil
     (lambda () (and (romacs-agent--leased-p session lease) (romacs-agent--preparing-p session))))
    (cond ((and (romacs-agent--leased-p session lease) (romacs-agent--preparing-p session))
           (setf (romacs-agent-lease-check-error lease) nil))
          ((romacs-agent--leased-p session lease)
           (with-demoted-errors "Cannot keep check failure: %S"
             (romacs-agent--save-check session (concat "held:" held) (romacs-agent-lease-end-seq lease)))
           (romacs-agent--check-launch session lease))
          (t (romacs-agent--check-launch session lease)))))

(defun romacs-agent--turn-write-failed (session lease err)
  "Report an asynchronous per-turn failure ERR for SESSION under LEASE."
  (when (and (not romacs-agent--admitting-item)
             (romacs-agent--leased-p session lease)
             (romacs-agent--preparing-p session))
    (romacs-agent--void-run session)
    (romacs-agent--unstarted session (error-message-string err))))

(defun romacs-agent--with-turn-write (session lease body)
  "Call BODY under LEASE, marking SESSION unstarted on async failure."
  (condition-case err (funcall body)
    ((error quit)
     (romacs-agent--turn-write-failed session lease err)
     (signal (car err) (cdr err)))))

(defun romacs-agent--explicit-turn-p (item)
  "Whether dispatching ITEM may retry a persisted check hold."
  (or romacs-agent--explicit-launch
      (and (eq item romacs-agent--admitting-item)
           (or (romacs-agent-item-user item) (romacs-agent-item-messages item)))))

(defun romacs-agent--fail-check (session why &optional abandoned)
  "Retire SESSION's checks before reporting WHY.  ABANDONED is a recovered check."
  (let ((lease (romacs-agent--lease session)) (checking (romacs-agent--checking-p session)))
    (romacs-agent--set-resuming session nil)
    (setf (romacs-agent-lease-check-error lease) why)
    (romacs-agent--attempt-over session)
    (when (romacs-agent--leased-p session lease)
      (romacs-agent--void-run session)
      (romacs-agent--unstarted session why)
      (when (romacs-agent--leased-p session lease)
        (with-demoted-errors "Cannot keep check failure: %S"
          (romacs-agent--save-check session (concat "held:" why) (romacs-agent-lease-end-seq lease)
                                    (or abandoned (and checking (romacs-agent--owner-key lease)))))))))

(defun romacs-agent--restore-check (session status seq)
  "Restore SESSION's interrupted or already reported check from STATUS and SEQ."
  (romacs-agent--set-run-state session 'starting)
  (if (string-prefix-p "checking:" status)
      (romacs-agent--fail-check session "Romacs stopped during a before-launch check.  Resume to try again." status)
    ;; There is no host record for this end.  Restore it without raising
    ;; it again: the parent's receipt must still count after a restart.
    (let ((why (string-remove-prefix "held:" status)))
      (setf (romacs-agent-lease-check-error (romacs-agent--lease session)) why)
      (romacs-agent--apply-unstarted-event session (list :seq (or seq (1+ (romacs-agent-seq session))) :text why)))))

(defun romacs-agent--check-current-p (session lease token)
  "Whether TOKEN may still complete SESSION's checks under LEASE."
  (and (romacs-agent--attempt-current-p session token)
       (romacs-agent--leased-p session lease) (romacs-agent--checking-p session)))

(defvar romacs-agent--dispatch-turn-function nil
  "Function to let the queue dispatch a checked per-turn launch.")

(defun romacs-agent--ready-turn (session)
  "SESSION's one approved per-turn dispatch, if ready."
  (when (romacs-agent--checking-p session)
    (let ((token (car (gethash session romacs-agent--attempts))))
      (when (functionp (cdr token))
        (let ((next (cdr token)))
          (setcdr token nil)
          (lambda () (romacs-agent--attempted session token 'dispatch next)))))))

(defvar romacs-agent--refresh-fork-function nil
  "Function to validate a new fork against its source after login.")

(defun romacs-agent--check-resume (session)
  "Check SESSION's worktree, configuration directory and launch companions."
  (romacs-agent--check-worktree-cwd session)
  (romacs-agent--check-session-config session)
  (romacs-agent--check-companions))

(defun romacs-agent--approve-check (session token lease)
  "Clear SESSION's check for LEASE unless cancelled since TOKEN began."
  (when (or (romacs-agent-stopped session)
            (and (not (car token))
                 (or (romacs-agent-cancelled session)
                     (file-exists-p (expand-file-name "cancelled" (romacs-agent-dir session))))))
    (user-error "Session stopped during a before-launch check"))
  (when (romacs-agent--check-current-p session lease token)
    (romacs-agent--save-check session nil nil (romacs-agent--owner-key lease))))

(defun romacs-agent--checks-passed (session lease token launch)
  "Complete SESSION's checks under LEASE for TOKEN before LAUNCH.
A per-turn launch must reselect its prompt inside queue dispatch."
  (let ((go (lambda ()
              (when (romacs-agent--check-current-p session lease token)
                (unless (romacs-agent--per-turn-p session) (romacs-agent--check-resume session))
                (when (plist-get (romacs-agent-options session) :fork)
                  (funcall romacs-agent--refresh-fork-function session))
                (when (romacs-agent--check-current-p session lease token)
                  (romacs-agent--approve-check session token lease))
                (when (romacs-agent--check-current-p session lease token)
                  (setf (romacs-agent-lease-phase lease) 'preparing)
                  (funcall launch))))))
    (if (not (romacs-agent--per-turn-p session)) (funcall go)
      (setcdr token go)
      (funcall romacs-agent--dispatch-turn-function session))))

(defun romacs-agent--prepare-launch (session token checks launch prepare)
  "PREPARE, then run CHECKS before LAUNCH for SESSION's attempt TOKEN."
  (let ((lease (romacs-agent--lease session)))
    (romacs-agent--check-launch session lease)
    (setf (romacs-agent-lease-phase lease) 'checking
          (romacs-agent-lease-check-error lease) nil)
    (setcdr token 'checking)
    (let ((owner (romacs-agent--owner-key lease)))
      (when (romacs-agent--check-current-p session lease token)
        (romacs-agent--save-check session owner nil nil
                                  (lambda () (romacs-agent--check-current-p session lease token)))))
    (when (romacs-agent--check-current-p session lease token)
      (romacs-agent--owe-input session nil)
      (romacs-agent--set-stopped session nil))
    (when (and prepare (romacs-agent--check-current-p session lease token))
      (funcall prepare))
    (when (romacs-agent--check-current-p session lease token)
      (romacs-agent--run-launch-checks
       session token checks
       (lambda () (romacs-agent--checks-passed session lease token launch))
       (lambda (next)
         (when (romacs-agent--check-current-p session lease token)
           (romacs-agent--attempted session token nil next)))))))

(defun romacs-agent--launch-attempt (session launch &optional prepare)
  "Check and LAUNCH SESSION under one `romacs-agent-start-deadline'.
If there are checks, call PREPARE under their lease before the first."
  (let ((token (romacs-agent--attempt session)))
    (romacs-agent--attempted
     session token t
     (lambda ()
       (if-let* ((checks (and romacs-agent-before-launch-functions (romacs-agent--launch-checks))))
           (romacs-agent--prepare-launch session token checks launch prepare)
         (funcall launch))))))

(defvar romacs-agent--defer-check-error nil
  "Non-nil when a deferred reply will report the session's launch failure.")

(defun romacs-agent--attempted (session token now launch)
  "Call LAUNCH, SESSION's launch attempt TOKEN, unless the attempt is over
\(its deadline passed, another began).  An error or a quit in it ends
SESSION unstarted and failed, saying why, while it is `starting', as a
supervisor that never came up does: no attach is left to, and what waits
for its start would wait for ever.  NOW, called from where the attempt
began (t) or in its approved queue dispatch (`dispatch'): the caller
handles any error there too."
  (when (romacs-agent--attempt-current-p session token)
    (when (eq now t)
      (setf (nth 1 (gethash session romacs-agent--attempts))
            (run-at-time romacs-agent-start-deadline nil #'romacs-agent--attempt-due session token)))
    (condition-case err (funcall launch)
      ((error quit)
       ;; One replaced as it was launched has no say in the next.
       (when (romacs-agent--attempt-current-p session token)
         (romacs-agent--set-resuming session nil)
         (if (romacs-agent--checking-p session)
             (romacs-agent--fail-check session (error-message-string err))
           ;; An asynchronous check returned from `romacs-agent--begin-run'
           ;; before the launch could fail.  Retire its lease here too.
           (romacs-agent--void-run session)
           (romacs-agent--launch-failed session err)))
       (when (and now (not (and romacs-agent--defer-check-error (romacs-agent--check-error session))))
         (signal (car err) (cdr err)))))))

(defvar romacs-agent--approved-turn nil
  "Session and lease whose checks approved one per-turn dispatch.")

(defun romacs-agent--dispatch-under (session lease dispatch)
  "DISPATCH under SESSION's LEASE, retiring it if no turn could start."
  (let ((romacs-agent--approved-turn (cons session lease))
        (romacs-agent--retrying-turn (if (romacs-agent--check-error session) session romacs-agent--retrying-turn)))
    (unwind-protect (funcall dispatch session)
      ;; A pending prompt can be dropped, held or edited before dispatch.
      (when (and (romacs-agent--leased-p session lease) (romacs-agent--preparing-p session))
        (romacs-agent--attempt-over session)
        (romacs-agent--void-run session)
        (when (and (romacs-agent-pending-selection session) romacs-agent--settle-function)
          (funcall romacs-agent--settle-function session))))))

(defun romacs-agent--checked-turn (session dispatch &optional explicit)
  "Claim SESSION before DISPATCH even when only a peer has login checks.
EXPLICIT permits retrying a persisted check hold."
  (romacs-agent--begin-existing-run
   session
   (lambda ()
     (let ((previous (romacs-agent-state session)) (lease (romacs-agent--lease session)))
       (if (not romacs-agent-before-launch-functions)
           (romacs-agent--dispatch-under session lease dispatch)
         (romacs-agent--set-run-state session 'starting)
         (romacs-agent--launch-attempt
          session
          (lambda ()
            (romacs-agent--set-run-state session previous)
            (romacs-agent--dispatch-under session lease dispatch)))
         nil)))
   explicit))

(defun romacs-agent--release-held-launch (session)
  "Return t if SESSION can restart after a failed check.
Keep dispatch held while committing any selection made during login.
Stop can withdraw the restart from a selection observer or a file wait.
The persisted hold stays intact until the next check or launch commits."
  (let ((lease (romacs-agent--lease session))
        (restart (romacs-agent--claim-restart session)))
    (unwind-protect
        (let ((host (romacs-agent--verified-host session)))
          (when (and (not host) (eq restart (gethash session romacs-agent--relaunching))
                     (romacs-agent--leased-p session lease)
                     (eq (plist-get (romacs-agent-pending-selection session) :state) 'armed)
                     romacs-agent--settle-function)
            (funcall romacs-agent--settle-function session))
          (when (and (eq restart (gethash session romacs-agent--relaunching))
                     (romacs-agent--leased-p session lease)
                     (romacs-agent--release-restart session restart))
            (if (not host) t
              (setf (romacs-agent-lease-check-error lease) nil)
              (romacs-agent--attach session 0 nil nil lease)
              nil)))
      (romacs-agent--release-restart session restart))))

(provide 'romacs-agent-attempt)
;;; romacs-agent-attempt.el ends here
