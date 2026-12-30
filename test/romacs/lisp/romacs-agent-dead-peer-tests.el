;;; romacs-agent-dead-peer-tests.el --- A host dead as it is connected to -*- lexical-binding: t; -*-

;;; Commentary:

;; A host can die after its socket took a connection, before the first
;; write to it or just after.  Run: tools/test ert --file FILE.

;;; Code:

(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-dead-host-test-support))

(defun romacs-agent-dead-peer-tests--await-host (host what pred)
  "Wait until PRED holds of HOST, else fail saying WHAT.
Only HOST is waited for: what a connection has to read stays unread."
  (let ((end (+ (float-time) 15)))
    (while (not (funcall pred host))
      (when (> (float-time) end) (ert-fail (list 'timeout what)))
      (accept-process-output host 0.02 nil 1))))

;; Called as each connection is made, before a word is sent on it.
(defun romacs-agent-dead-peer-tests--dying (run seen fn)
  "Call FN, RUN's host killed once it is connected to, its end SEEN or not.
Return that connection."
  (let ((frame (symbol-function 'romacs-agent--frame)) (host (romacs-agent-dead-host-tests--host run)) (connection nil))
    (cl-letf (((symbol-function 'romacs-agent--frame)
               (lambda (process)
                 (prog1 (funcall frame process)
                   (when (process-live-p host)
                     (setq connection process)
                     (signal-process host 'SIGKILL)
                     (if seen (romacs-agent-dead-host-tests--wait "end" (lambda () (not (process-live-p process))))
                       ;; The host is reaped once all its threads are gone and its
                       ;; socket closed.
                       (romacs-agent-dead-peer-tests--await-host host "death" (lambda (h) (not (process-live-p h))))
                       (should (process-live-p process))))))))
      (funcall fn))
    (should connection)
    connection))

(defun romacs-agent-dead-peer-tests--disconnect (session)
  "End SESSION's connection unnoticed: nothing is scheduled for its end."
  (set-process-sentinel (romacs-agent-connection session) #'ignore)
  (delete-process (romacs-agent-connection session))
  (setf (romacs-agent-connection session) nil))

(defun romacs-agent-dead-peer-tests--dying-after-write (run fn)
  "Call FN, RUN's host killed once the first write to it went through.
Stopped before, it takes the connection and the write and reads neither."
  (let ((send (symbol-function 'process-send-string)) (host (romacs-agent-dead-host-tests--host run)) (written nil))
    (signal-process host 'SIGSTOP)
    ;; On a busy CPU it still runs a while, and could answer.
    (romacs-agent-dead-peer-tests--await-host host "stop" (lambda (h) (eq (process-status h) 'stop)))
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (process string)
                 (prog1 (funcall send process string)
                   (unless written
                     (setq written t)
                     (signal-process host 'SIGKILL))))))
      (funcall fn))
    (should written)))

(ert-deftest romacs-agent-dead-peer-between-connection-and-first-write ()
  "A host that dies once connected to, before it is asked to attach, is
one not reached: no error leaves the attempt, and its turn ends once."
  (dolist (seen '(nil t))
    (romacs-agent-dead-host-tests--with
     'claude "exec sleep 600"
     (lambda (run)
       (let ((session (romacs-agent-dead-host-tests--session run)))
         (romacs-agent-dead-host-tests--prompt run 'claude)
         (romacs-agent-dead-peer-tests--disconnect session)
         (should-not (process-live-p (romacs-agent-dead-peer-tests--dying
                                      run seen (lambda () (romacs-agent--attach session 0)))))
         (should-not (romacs-agent-connection session))
         (romacs-agent-dead-host-tests--drain run)
         (should (= (romacs-agent-dead-host-tests--exits run) 1))
         (should (= (romacs-agent-dead-host-tests--told run) 1)))))))

(ert-deftest romacs-agent-dead-peer-between-notes-connection-and-first-write ()
  "A notes-only host that dies so is let go, and the notes go to another."
  (romacs-agent-dead-host-tests--with
   'claude "exec sleep 600"
   (lambda (run)
     (let* ((session (romacs-agent-dead-host-tests--session run)) (id (romacs-agent-id session)) (again 0)
            (romacs-agent--note-hosts (make-hash-table :test #'equal)))
       (puthash id t romacs-agent--note-hosts)
       (cl-letf (((symbol-function 'romacs-agent--notes-again) (lambda (&rest _) (cl-incf again))))
         (should-not (process-live-p (romacs-agent-dead-peer-tests--dying
                                      run nil (lambda () (romacs-agent--notes-connect session 0)))))
         (should-not (gethash id romacs-agent--note-hosts))
         (should (= again 1)))))))

(ert-deftest romacs-agent-dead-peer-after-first-write ()
  "A host that dies once asked to attach is let go when its end is read,
and its turn ends once."
  (romacs-agent-dead-host-tests--with
   'claude "exec sleep 600"
   (lambda (run)
     (let ((session (romacs-agent-dead-host-tests--session run)))
       (romacs-agent-dead-host-tests--prompt run 'claude)
       (romacs-agent-dead-peer-tests--disconnect session)
       (romacs-agent-dead-peer-tests--dying-after-write run (lambda () (romacs-agent--attach session 0)))
       (romacs-agent-dead-host-tests--wait-closed run)
       (should-not (romacs-agent-connection session))
       (should (= (romacs-agent-dead-host-tests--exits run) 1))
       (should (= (romacs-agent-dead-host-tests--told run) 1))))))

(ert-deftest romacs-agent-dead-peer-after-first-notes-write ()
  "A notes-only host that dies so is let go, and another writes the note once."
  (romacs-agent-dead-host-tests--with
   'claude "exec sleep 600"
   (lambda (run)
     (let* ((session (romacs-agent-dead-host-tests--session run)) (id (romacs-agent-id session)) (first nil)
            (romacs-agent--note-hosts (make-hash-table :test #'equal))
            (romacs-agent--held-notes (make-hash-table :test #'equal)))
       (romacs-agent-dead-peer-tests--disconnect session)
       (puthash id t romacs-agent--note-hosts)
       (puthash id (list (romacs-mcp--object "type" "title" "title" "kept" "romacsNote" "held")) romacs-agent--held-notes)
       (romacs-agent-dead-peer-tests--dying-after-write run (lambda () (romacs-agent--notes-connect session 0)))
       (setq first (gethash id romacs-agent--note-hosts))
       (should (processp first))
       (romacs-agent-dead-host-tests--wait "the note" (lambda () (null (gethash id romacs-agent--held-notes))))
       (should-not (process-live-p first))
       (romacs-agent-dead-host-tests--wait "the second host's end" (lambda () (null (gethash id romacs-agent--note-hosts))))
       (with-temp-buffer
         (insert-file-contents (expand-file-name "journal.jsonl" (romacs-agent-dir session)))
         (should (= (how-many "\"romacsNote\":\"held\"" (point-min)) 1)))))
   t))

(ert-deftest romacs-agent-dead-peer-resumed-ring-exits-before-replay ()
  "An accepted follow-up survives a ring exit reported only by status."
  (romacs-agent-dead-host-tests--with
   'claude (format "while read -r line; do case $line in *'\"go\"'*) echo '%s';; esac; done"
                   (cdar romacs-agent-dead-host-tests--done))
   (lambda (run)
     (romacs-agent-dead-host-tests--resuming
      run
      (lambda (session)
        (romacs-agent-dead-host-tests--prompt run 'claude)
        (romacs-agent-dead-host-tests--wait "answer" (lambda () (romacs-agent-dead-host-tests--wakes run)))
        (setf (romacs-agent-dead-host-tests--wakes run) nil)
        (romacs-agent-stop session 'reaped)
        (delete-process (romacs-agent-dead-host-tests--host run))
        (romacs-agent-dead-host-tests--wait-closed run)
        (with-temp-file romacs-agent-claude-program (insert "#!/bin/sh\nread -r line\nexit 1\n"))
        ;; Lose the reply to attach, leaving the real sentinel and status file.
        (cl-letf* ((parent (romacs-agent-get (plist-get (romacs-agent-options session) :parent)))
                   (frame (symbol-function 'romacs-agent--frame))
                   ((symbol-function 'romacs-agent--frame)
                    (lambda (conn) (prog1 (funcall frame conn) (set-process-filter conn #'ignore)))))
          (should (equal "queued" (gethash "delivery" (romacs-agent-tools--message-to parent session "one more" "auto"))))
          (romacs-agent-dead-host-tests--wait "connection" (lambda () (process-live-p (romacs-agent-connection session))))
          (romacs-agent--line session (romacs-mcp--object "type" "finish")))
        (romacs-agent-dead-host-tests--wait "exit" (lambda () (eq (romacs-agent-state session) 'ended)))
        (romacs-agent-dead-host-tests--drain run)
        (should (romacs-agent--ring-host-p session))
        (should (romacs-agent-failed session))
        (should (equal (mapcar #'romacs-agent-item-text (romacs-agent-queue session)) '("one more")))
        (should (= (romacs-agent-dead-host-tests--told run) 1))
        (should (string-search "harness exited" (car (romacs-agent-dead-host-tests--wakes run))))
        (let ((seq (gethash "seq" (romacs-agent--read-status session))))
          (should (= seq (romacs-agent-done-seq session)))
          (romacs-agent--record session (romacs-mcp--object "seq" seq "exit" 1))
          (romacs-agent--caught-up-p session))
        (should (= (romacs-agent-dead-host-tests--exits run) 1))
        (setq session (romacs-agent-dead-host-tests--load run))
        (romacs-agent-dead-host-tests--drain run)
        (should (= (romacs-agent-dead-host-tests--told run) 1))
        (should (equal (mapcar #'romacs-agent-item-text (romacs-agent-queue session)) '("one more"))))))))

(provide 'romacs-agent-dead-peer-tests)
;;; romacs-agent-dead-peer-tests.el ends here
