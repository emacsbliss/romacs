;;; romacs-agent-dead-host-test-support.el --- Fixtures for dead-host and dead-peer tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Shared real-host fixture, deterministic wake draining, and fake Claude
;; harness for `romacs-agent-dead-host-tests' and `romacs-agent-dead-peer-tests'.

;;; Code:

(require 'ert)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'cl-lib)
(require 'timer)
(require 'romacs-agent)
(require 'romacs-agent-kept)
(require 'romacs-agent-log)
(require 'romacs-test-socket)

(defconst romacs-agent-dead-host-tests--prompts
  '((claude . "{\"type\":\"user\",\"uuid\":\"u1\",\"message\":{\"role\":\"user\",\"content\":\"go\"}}")
    (codex . "{\"id\":\"turn/start:1\",\"method\":\"turn/start\",\"params\":{\"threadId\":\"native\",\"input\":[{\"type\":\"text\",\"text\":\"go\"}]}}")
    (agy . "{\"jsonrpc\":\"2.0\",\"id\":\"session/prompt:1\",\"method\":\"session/prompt\",\"params\":{\"sessionId\":\"native\",\"prompt\":[{\"type\":\"text\",\"text\":\"go\"}]}}"))
  "Each harness's line that begins a turn.")

(defconst romacs-agent-dead-host-tests--done
  '((claude . "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"all done\"}")
    (codex . "{\"method\":\"turn/completed\",\"params\":{\"threadId\":\"native\",\"turn\":{\"id\":\"t1\",\"status\":\"completed\"}}}")
    (agy . "{\"jsonrpc\":\"2.0\",\"id\":\"session/prompt:1\",\"result\":{\"stopReason\":\"end_turn\"}}"))
  "Each harness's line that ends that turn.")

(defun romacs-agent-dead-host-tests--wait (what pred)
  "Wait until PRED holds, else fail saying WHAT."
  (let ((end (+ (float-time) 15)) (held nil))
    (while (and (not (setq held (funcall pred))) (< (float-time) end)) (accept-process-output nil 0.01))
    (or held (ert-fail (list 'timeout what)))))

(cl-defstruct (romacs-agent-dead-host-tests--run (:conc-name romacs-agent-dead-host-tests--))
  session (sessions nil) host dir (wakes nil) (events nil))

(defconst romacs-agent-dead-host-tests--drain-functions
  '(romacs-agent--reattach
    romacs-agent--attach
    romacs-agent--stop-when-ready
    romacs-agent--after-stop
    romacs-agent--finish-stop
    romacs-agent--when-gone
    romacs-agent--notes-connect
    romacs-agent--settle
    romacs-agent-settle--finish)
  "Session retry and stop timer functions that must finish before quiescence.")

(defun romacs-agent-dead-host-tests--drain-timers (sessions)
  "Return pending retry, stop, attach, or drain timers for SESSIONS."
  (and sessions
       (cl-loop for timer in timer-list
                for fn = (timer--function timer)
                for arg = (car (timer--args timer))
                when (or (and (memq fn romacs-agent-dead-host-tests--drain-functions)
                              (memq arg sessions))
                         (and (eq fn #'romacs-agent--drain-later)
                              (processp arg)
                              (memq (process-get arg 'romacs-agent) sessions)))
                collect timer)))

(defun romacs-agent-dead-host-tests--timer-for-sessions-p (timer sessions)
  "Return non-nil when TIMER targets any session in SESSIONS."
  (let ((args (timer--args timer)))
    (or (cl-some (lambda (session) (memq session args)) sessions)
        (and (processp (car args))
             (memq (process-get (car args) 'romacs-agent) sessions)))))

(defun romacs-agent-dead-host-tests--quiescent-p (run)
  "Return non-nil when RUN has no pending recovery, stop/retry timers, or wakes."
  (let ((sessions (romacs-agent-dead-host-tests--sessions run)))
    (and (not (cl-some (lambda (s) (eq (gethash s romacs-agent--recovering-ends) t)) sessions))
         (not (cl-some (lambda (s) (gethash s romacs-agent--pending-stops)) sessions))
         (not (romacs-agent-dead-host-tests--drain-timers sessions))
         (zerop (hash-table-count romacs-agent-tools--scheduled))
         (zerop (hash-table-count romacs-agent-tools--waking)))))

(defun romacs-agent-dead-host-tests--fire-wake-table (table)
  "Cancel and invoke every timer currently held in TABLE.
Return non-nil if any timer fired."
  (let (timers)
    (maphash (lambda (_id value) (when (timerp value) (push value timers))) table)
    (dolist (timer (nreverse timers))
      (cancel-timer timer)
      (apply (timer--function timer) (timer--args timer)))
    (and timers t)))

(defun romacs-agent-dead-host-tests--drain (run)
  "Wait for RUN's async recovery, stop/retry timers, and scheduled wakes."
  (accept-process-output nil 0.01)
  (romacs-agent-dead-host-tests--wait
   "wakes"
   (lambda ()
     (and (romacs-agent-dead-host-tests--quiescent-p run)
          (progn (accept-process-output nil 0)
                 (romacs-agent-dead-host-tests--quiescent-p run))))))

(defun romacs-agent-dead-host-tests--release-wakes (run)
  "Fire held wake timers, then drain RUN until quiescent."
  (while (or (romacs-agent-dead-host-tests--fire-wake-table romacs-agent-tools--scheduled)
             (romacs-agent-dead-host-tests--fire-wake-table romacs-agent-tools--waking)))
  (romacs-agent-dead-host-tests--drain run))

(defun romacs-agent-dead-host-tests--wait-closed (run &optional release)
  "Wait for RUN's host to exit, its sentinel to close the connection, and drain.
With RELEASE, fire any held wake timers before draining."
  (let ((host (romacs-agent-dead-host-tests--host run))
        (session (romacs-agent-dead-host-tests--session run)))
    (when host
      (romacs-agent-dead-host-tests--wait "host exit" (lambda () (not (process-live-p host)))))
    (romacs-agent-dead-host-tests--wait "connection closed" (lambda () (null (romacs-agent-connection session))))
    (if release
        (romacs-agent-dead-host-tests--release-wakes run)
      (romacs-agent-dead-host-tests--drain run))))

(defun romacs-agent-dead-host-tests--load (run)
  "Load RUN's session as a restart does, the last one forgotten."
  (let ((id (file-name-nondirectory (romacs-agent-dead-host-tests--dir run))))
    (when-let* ((old (gethash id romacs-agent--sessions)) (connection (romacs-agent-connection old)))
      (remhash id romacs-agent--sessions)
      (set-process-filter connection #'ignore)
      (set-process-sentinel connection #'ignore)
      (setf (romacs-agent-connection old) nil)
      (when (process-live-p connection) (delete-process connection)))
    (remhash id romacs-agent--sessions)
    (let ((session (romacs-agent--load (romacs-agent-dead-host-tests--dir run))))
      (setf (romacs-agent-dead-host-tests--session run) session)
      (cl-pushnew session (romacs-agent-dead-host-tests--sessions run) :test #'eq)
      (romacs-agent-tools--wake-missed)
      session)))

(defun romacs-agent-dead-host-tests--write-manifest (dir id harness root parent)
  "Record in DIR the session ID of HARNESS, a task of PARENT's, under ROOT."
  (romacs-agent--write-json
   (expand-file-name "manifest.json" dir)
   (romacs-mcp--object "id" id "harness" (symbol-name harness) "provider" (symbol-name harness) "cwd" root
                       "title" "task" "titleAuto" :false "harnessSession" "native" "argv" []
                       "options" (romacs-mcp--object "parent" parent))))

(defun romacs-agent-dead-host-tests--start (harness dir id shell &optional journal)
  "Start the host of session ID in DIR, its HARNESS the command SHELL."
  (let ((host (romacs-agent--found-program "romacs-agent-host")) (socket (romacs-agent--host-socket id)))
    (unless host (ert-skip "no agent host"))
    (make-directory (file-name-directory socket) t)
    (prog1 (apply #'start-process "romacs-dead-host" nil host "--dir" dir "--socket" socket
                  "--note" (format "{\"type\":\"run\",\"harness\":\"%s\",\"provider\":\"%s\"}" harness harness)
                  (append (unless (or journal (eq harness 'agy)) '("--ring")) (list "--" "/bin/sh" "-c" shell)))
      (romacs-agent-dead-host-tests--wait "host.json" (lambda () (file-exists-p (expand-file-name "host.json" dir)))))))

(defun romacs-agent-dead-host-tests--cancel-session-timers (sessions)
  "Cancel wake timers and every `timer-list' timer owned by SESSIONS."
  (dolist (table (list romacs-agent-tools--scheduled romacs-agent-tools--waking))
    (maphash (lambda (_id value) (when (timerp value) (cancel-timer value))) table)
    (clrhash table))
  (dolist (timer (copy-sequence timer-list))
    (when (romacs-agent-dead-host-tests--timer-for-sessions-p timer sessions)
      (cancel-timer timer))))

(defun romacs-agent-dead-host-tests--cleanup (run root runtime)
  "Stop RUN's processes, cancel fixture timers, and remove ROOT and RUNTIME."
  (let ((sessions (romacs-agent-dead-host-tests--sessions run))
        (romacs-agent--reattach-delays nil))
    (dolist (session sessions)
      (setf (romacs-agent-cancelled session) t)
      (remhash session romacs-agent--pending-stops)
      (remhash session romacs-agent--reattaching)
      (remhash session romacs-agent--recovering-ends)
      (remhash session romacs-agent--attempts)
      (when-let* ((connection (romacs-agent-connection session)))
        (set-process-filter connection #'ignore)
        (set-process-sentinel connection #'ignore)
        (setf (romacs-agent-connection session) nil)
        (when (process-live-p connection) (delete-process connection))))
    (when-let* ((host (romacs-agent-dead-host-tests--host run)) ((process-live-p host)))
      (signal-process host 'SIGCONT)
      (set-process-sentinel host #'ignore)
      (delete-process host))
    (maphash (lambda (_ buffer) (when (buffer-live-p buffer) (kill-buffer buffer))) romacs-agent-log--chats)
    (when (cdr romacs-agent-store--db) (ignore-errors (sqlite-close (cdr romacs-agent-store--db))))
    (romacs-agent-dead-host-tests--cancel-session-timers sessions)
    ;; A worker may still write a last file there.
    (romacs-agent-dead-host-tests--wait
     "cleanup" (lambda () (ignore-errors (delete-directory root t)) (not (file-exists-p root))))
    (delete-directory runtime t)
    (romacs-agent-dead-host-tests--cancel-session-timers sessions)))

(defun romacs-agent-dead-host-tests--with (harness shell fn &optional journal)
  "Call FN with a run of HARNESS whose process is SHELL, attached, its
wakes and events kept."
  (let* ((root (make-temp-file "romacs-dead-host-" t)) (runtime (romacs-test-socket-directory "dead"))
         (process-environment (append (list (concat "HOME=" root) (concat "XDG_STATE_HOME=" root "/state")
                                            (concat "XDG_RUNTIME_DIR=" runtime))
                                      process-environment))
         (romacs-agent--sessions (make-hash-table :test #'equal))
         (romacs-agent-tools--pending (make-hash-table :test #'equal))
         (romacs-agent-tools--scheduled (make-hash-table :test #'equal))
         (romacs-agent-tools--waking (make-hash-table :test #'equal))
         (romacs-agent-tools--wake-delay 0)
         (romacs-agent-tools--batch-delay 0)
         (romacs-agent-log--chats (make-hash-table :test #'equal))
         (romacs-agent-store--db nil)
         (romacs-agent--reattach-delays '(0.01 0.01 0.01 0.01 0.01))
         ;; Each run's own: what is cached of a session is kept by its id.
         (id (romacs-agent--uuid)) (parent-id (romacs-agent--uuid))
         (dir (expand-file-name id (romacs-agent--state-root)))
         (parent (romacs-agent--make :id parent-id :harness 'claude :title "parent"
                                     :state 'idle :dir (expand-file-name parent-id (romacs-agent--state-root))))
         (run (make-romacs-agent-dead-host-tests--run :dir dir :sessions (list parent)))
         (romacs-agent-event-functions
          (cons (lambda (session event)
                  (when (equal (romacs-agent-id session) id) (push event (romacs-agent-dead-host-tests--events run))))
                romacs-agent-event-functions)))
    (make-directory dir t)
    (make-directory (romacs-agent-dir parent) t)
    (puthash (romacs-agent-id parent) parent romacs-agent--sessions)
    (romacs-agent-dead-host-tests--write-manifest dir id harness root parent-id)
    (cl-letf (((symbol-function 'romacs-agent-tools--deliver)
               (lambda (_session text delivered &rest _)
                 (push text (romacs-agent-dead-host-tests--wakes run)) (funcall delivered) nil)))
      (unwind-protect
          (progn
            (setf (romacs-agent-dead-host-tests--host run) (romacs-agent-dead-host-tests--start harness dir id shell journal))
            (romacs-agent-dead-host-tests--load run)
            (romacs-agent-dead-host-tests--wait
             "attachment" (lambda () (romacs-agent-caught-up (romacs-agent-dead-host-tests--session run))))
            (funcall fn run))
        (romacs-agent-dead-host-tests--cleanup run root runtime)))))

(defun romacs-agent-dead-host-tests--write (conn harness)
  "Write HARNESS's opening prompt line to connection CONN."
  (let ((line (cdr (assq harness romacs-agent-dead-host-tests--prompts))))
    (process-send-string conn (concat (json-serialize (romacs-mcp--object "write" line)) "\n"))))

(defun romacs-agent-dead-host-tests--prompt (run harness)
  "Begin a turn of RUN's HARNESS; return once its host says so."
  (let ((session (romacs-agent-dead-host-tests--session run)))
    (romacs-agent-dead-host-tests--write (romacs-agent-connection session) harness)
    (romacs-agent-dead-host-tests--wait
     "turn" (lambda () (integerp (gethash "turnSeq" (or (romacs-agent--read-status session) (make-hash-table))))))))

(defun romacs-agent-dead-host-tests--kill (run)
  "Kill RUN's host with SIGKILL and wait for its end."
  (let ((host (romacs-agent-dead-host-tests--host run)))
    (signal-process host 'SIGKILL)
    (romacs-agent-dead-host-tests--wait "death" (lambda () (not (process-live-p host))))))

(defun romacs-agent-dead-host-tests--told (run)
  "How many turn ends RUN's parent was told: a wake can say several."
  (cl-loop for text in (romacs-agent-dead-host-tests--wakes run)
           sum (cl-count-if (lambda (line) (string-prefix-p "Delegated task " line)) (split-string text "\n"))))

(defun romacs-agent-dead-host-tests--exits (run)
  "How many exits RUN's session told."
  (cl-count 'exit (romacs-agent-dead-host-tests--events run) :key (lambda (event) (plist-get event :type))))

(defconst romacs-agent-dead-host-tests--claude
  "#!/bin/sh
log=$(dirname \"$0\")/read
echo \"goes on: ${CLAUDE_CODE_RESUME_INTERRUPTED_TURN:-0}\" >> \"$log\"
while IFS= read -r line; do
  printf '%s\\n' \"$line\" >> \"$log\"
  case $line in
    *'\"initialize\"'*)
      if [ \"$CLAUDE_CODE_RESUME_INTERRUPTED_TURN\" = 1 ]; then
        echo '{\"type\":\"system\",\"subtype\":\"init\",\"session_id\":\"native\",\"model\":\"m\"}'
      fi
      id=${line#*'\"request_id\":\"'}
      printf '{\"type\":\"control_response\",\"response\":{\"subtype\":\"success\",\"request_id\":\"%s\",\"response\":{}}}\\n' \"${id%%'\"'*}\" ;;
    *'\"type\":\"finish\"'*) echo '{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"finished\"}' ;;
    *'\"type\":\"user\"'*) echo '{\"type\":\"system\",\"subtype\":\"init\",\"session_id\":\"native\",\"model\":\"m\"}' ;;
  esac
done
"
  "A Claude Code that keeps what it reads and ends a turn on request.")

(defun romacs-agent-dead-host-tests--read (run)
  "What the harness RUN was resumed with read: how it goes on, then its messages."
  (let ((file (expand-file-name "read" (file-name-directory (directory-file-name (romacs-agent-dead-host-tests--dir run))))))
    (when (file-exists-p file)
      (cl-loop for line in (split-string (with-temp-buffer (insert-file-contents file) (buffer-string)) "\n" t)
               when (or (string-prefix-p "goes on" line) (string-search "\"type\":\"user\"" line)) collect line))))

(defun romacs-agent-dead-host-tests--resuming (run fn)
  "Call FN with RUN's session, its harness resumed being a real process."
  (let* ((romacs-agent-claude-program
          (expand-file-name "claude" (file-name-directory (directory-file-name (romacs-agent-dead-host-tests--dir run)))))
         ;; Not one this editor itself was started with.
         (process-environment (cons "CLAUDE_CODE_RESUME_INTERRUPTED_TURN" process-environment))
         (session (romacs-agent-dead-host-tests--session run)) (old (process-id (romacs-agent-dead-host-tests--host run))))
    (with-temp-file romacs-agent-claude-program (insert romacs-agent-dead-host-tests--claude))
    (set-file-modes romacs-agent-claude-program #o700)
    ;; A child of the test's own, never a unit of the user's.
    (cl-letf (((symbol-function 'romacs-agent--launch-unit) #'ignore))
      (unwind-protect (funcall fn session)
        (when-let* ((file (expand-file-name "host.json" (romacs-agent-dir session)))
                    ((file-exists-p file))
                    (pid (gethash "pid" (romacs-agent--read-json file)))
                    ((and (integerp pid) (not (eql pid old)))))
          (ignore-errors (signal-process pid 'SIGTERM)))))))

(provide 'romacs-agent-dead-host-test-support)
;;; romacs-agent-dead-host-test-support.el ends here
