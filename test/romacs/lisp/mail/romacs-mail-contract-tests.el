;;; romacs-mail-contract-tests.el --- Mail daemon connection contracts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-rpc)
(require 'romacs-mail)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-tests))

(defmacro romacs-mail-contract--with-daemon (&rest body)
  "Hold each peer's hello until `greet'.
Record writes, toasts and hooks in EVENTS."
  (declare (indent 0) (debug t))
  `(let* ((romacs-mail--reconnect-delay 5.0)
          (romacs-mail--replaced nil)
          (romacs-mail-status-functions nil)
          (events nil)
          (romacs-mail-reconnect-functions (list (lambda () (push 'reconnect events))))
          (send (symbol-function 'romacs-agent-rpc-send))
          (hello nil))
     (romacs-mail-tests--with-daemon #'ignore
       (cl-letf (((symbol-function 'romacs-agent-rpc-send)
                  (lambda (rpc msg)
                    (if (gethash "hello" msg)
                        (setq hello msg)
                      (when (and (gethash "id" msg) (gethash "method" msg))
                        (push (gethash "method" msg) events))
                      (funcall send rpc msg))))
                 ((symbol-function 'romacs-layer-notify)
                  (lambda (text &optional kind)
                    (push (cons text kind) fake-toasts)
                    (when (string-match-p "index is upgraded" text)
                      (push 'upgraded events)))))
         (romacs-mail-connect)
         (should (romacs-mail-tests--wait (lambda () hello)))
         (cl-flet ((greet ()
                     (funcall send fake-peer hello)
                     (should (romacs-mail-tests--wait (lambda () (assoc "client" fake-requests))))
                     (caddr (assoc "client" fake-requests))))
           (ignore #'greet)
           ,@body)))))

(defun romacs-mail-contract--ask (method record)
  "Report each answer to METHOD through RECORD, including its error kind."
  (romacs-mail-request
   method nil (lambda (result err)
                (funcall record (list method result (romacs-mail-error-kind err))))))

(defun romacs-mail-contract--refuse (peer method kind)
  "Check both queued and new requests refused with KIND after METHOD from PEER."
  (let* ((answers nil) (record (lambda (answer) (push answer answers))))
    (romacs-mail-contract--ask "status" record)
    (should-not answers)
    (romacs-agent-rpc-send
     peer (romacs-agent-rpc-notification
           method (romacs-agent-rpc-object "op" "index" "message" "failed")))
    (should (romacs-mail-tests--wait (lambda () answers)))
    (romacs-mail-contract--ask "sync" record)
    (should (equal answers (list (list "sync" nil kind) (list "status" nil kind))))
    (should-not (romacs-mail-connected-p))))

(defun romacs-mail-contract--drop (peer)
  "Close PEER and wait for its connection to leave."
  (let ((old romacs-mail--conn))
    (romacs-agent-rpc-close peer)
    (should (romacs-mail-tests--wait (lambda () (not (eq old romacs-mail--conn)))))))

(defun romacs-mail-contract--ended-p (toasts)
  "Whether TOASTS report an interrupted upgrade."
  (seq-some (lambda (toast) (string-search "ended before" (car toast))) toasts))

(ert-deftest romacs-mail-contract-upgrading-before-hello-ends-without-retry ()
  (romacs-mail-contract--with-daemon
    (romacs-mail-contract--refuse fake-peer "upgrading" "upgrading")
    (romacs-mail-contract--drop fake-peer)
    (should (romacs-mail-contract--ended-p fake-toasts))
    (should-not romacs-mail--conn)
    (should-not romacs-mail--reconnect-timer)))

(ert-deftest romacs-mail-contract-error-before-hello-ends-without-retry ()
  (romacs-mail-contract--with-daemon
    (romacs-mail-contract--refuse fake-peer "error" "unavailable")
    (romacs-mail-contract--drop fake-peer)
    (should-not (romacs-mail-contract--ended-p fake-toasts))
    (should-not romacs-mail--conn)
    (should-not romacs-mail--reconnect-timer)))

(ert-deftest romacs-mail-contract-drop-after-upgrade-hello-retries-during-client ()
  (romacs-mail-contract--with-daemon
    (romacs-mail-contract--refuse fake-peer "upgrading" "upgrading")
    (greet)
    (romacs-mail-contract--drop fake-peer)
    (should-not (romacs-mail-contract--ended-p fake-toasts))
    (should-not romacs-mail--conn)
    (should (memq romacs-mail--reconnect-timer timer-list))))

(defun romacs-mail-contract--retire (peer id)
  "Have PEER retire in reply to ID and check the immediate hand-over."
  (romacs-agent-rpc-send peer (romacs-agent-rpc-result id (romacs-agent-rpc-object "retiring" t)))
  (should (romacs-mail-tests--wait (lambda () romacs-mail--replaced)))
  (should-not (romacs-mail-connected-p))
  (romacs-mail-contract--drop peer)
  (should-not romacs-mail--reconnect-timer)
  (should (romacs-mail--socket-live-p romacs-mail--conn)))

(ert-deftest romacs-mail-contract-retirement-after-upgrade-opens-next-socket ()
  (romacs-mail-contract--with-daemon
    (romacs-mail-contract--refuse fake-peer "upgrading" "upgrading")
    (let ((first fake-peer))
      (romacs-mail-contract--retire first (greet))
      (should (romacs-mail-tests--wait (lambda () (not (eq first fake-peer)))))
      (should-not (romacs-mail-contract--ended-p fake-toasts))
      (should (equal events '("client"))))))

(defun romacs-mail-contract--ready (peer id)
  "Answer client ID normally on PEER and wait for readiness."
  (romacs-agent-rpc-send peer (romacs-agent-rpc-result id (romacs-agent-rpc-object)))
  (should (romacs-mail-tests--wait #'romacs-mail-connected-p)))

(ert-deftest romacs-mail-contract-upgrade-announced-before-configure-and-hook ()
  (romacs-mail-contract--with-daemon
    (romacs-mail-contract--refuse fake-peer "upgrading" "upgrading")
    (romacs-mail-contract--ready fake-peer (greet))
    (should (equal (reverse events) '("client" upgraded "configure" reconnect)))
    (romacs-mail-request "status" nil)
    (should (romacs-mail-tests--wait (lambda () (assoc "status" fake-requests))))))

(defun romacs-mail-contract--admission (retire)
  "Check admission at each write, across a hand-over if RETIRE."
  (romacs-mail-contract--with-daemon
    (let ((timer-list nil) answers)
      (romacs-mail-request "status" nil nil (lambda () (push 'first events)))
      (romacs-mail-request "send" nil
                           (lambda (result err)
                             (push (list result (romacs-mail-error-kind err)) answers))
                           (lambda () (push 'withdraw events) nil))
      (romacs-mail-request "sync" nil nil (lambda () (push 'last events)))
      (should-not events)
      (when retire
        (let ((first fake-peer))
          (romacs-mail-contract--retire first (greet))
          (should (romacs-mail-tests--wait (lambda () (not (eq first fake-peer)))))
          (should (equal events '("client")))
          (setq events nil fake-requests nil)))
      (romacs-mail-contract--ready fake-peer (greet))
      (should (equal (reverse events)
                     '("client" "configure" first "status" withdraw last "sync")))
      (should (romacs-mail-tests--wait (lambda () (assoc "sync" fake-requests))))
      (should (equal (mapcar #'car (reverse fake-requests))
                     '("client" "configure" "status" "sync")))
      ;; Batch process output need not run the deferred withdrawal.
      (dolist (timer timer-list)
        (when (eq (timer--function timer) #'romacs-mail--fail-callbacks)
          (timer-event-handler timer)))
      (should (equal answers '((nil "withdrawn")))))))

(ert-deftest romacs-mail-contract-withdrawal-at-write-lets-next-request-through ()
  (romacs-mail-contract--admission nil))

(ert-deftest romacs-mail-contract-retirement-preserves-admission-and-fifo ()
  (romacs-mail-contract--admission t))

(ert-deftest romacs-mail-contract-replies-route-once-by-id ()
  (romacs-mail-contract--with-daemon
    (romacs-mail-contract--ready fake-peer (greet))
    (let* ((answers nil)
           (first (romacs-mail-request "status" nil (lambda (r e) (push (list 'status r e) answers))))
           (second (romacs-mail-request "sync" nil (lambda (r e) (push (list 'sync r e) answers)))))
      (should (romacs-mail-tests--wait (lambda () (assoc "sync" fake-requests))))
      (cl-flet ((answer (id value)
                  (romacs-agent-rpc-send fake-peer (romacs-agent-rpc-result id value))))
        (answer (+ second 100) "unknown")
        (answer second "two")
        (answer second "duplicate")
        (answer first "one"))
      (should (romacs-mail-tests--wait (lambda () (assq 'status answers))))
      (should (equal (reverse answers) '((sync "two" nil) (status "one" nil)))))))

(ert-deftest romacs-mail-contract-drop-distinguishes-written-and-queued ()
  (dolist (written '(nil t))
    (romacs-mail-contract--with-daemon
      (when written (romacs-mail-contract--ready fake-peer (greet)))
      (let* ((kind (if written "disconnected" "unavailable"))
             (answers nil)
             (record (lambda (answer) (push answer answers))))
        (romacs-mail-contract--ask "status" record)
        (romacs-mail-contract--ask "sync" record)
        (when written (should (romacs-mail-tests--wait (lambda () (assoc "sync" fake-requests)))))
        (should-not answers)
        (romacs-mail-contract--drop fake-peer)
        (should (= (length answers) 2))
        (should (member (list "status" nil kind) answers))
        (should (member (list "sync" nil kind) answers))))))

(provide 'romacs-mail-contract-tests)
;;; romacs-mail-contract-tests.el ends here
