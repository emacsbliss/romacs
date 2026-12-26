;;; romacs-agent-queue-recovery-tests.el --- Queue durability -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-test-state)
(require 'romacs-agent-test-attached)
(require 'romacs-agent-tools)
(require 'romacs-agent-test-stored)

(ert-deftest romacs-agent-queue-refuses-unsaved-task-message ()
  (romacs-agent-test-with-store
    (let* ((id (romacs-agent--uuid))
           (dir (expand-file-name id (romacs-agent--state-root)))
           (session (romacs-agent-test-attach (romacs-agent--make :id id :dir dir :harness 'claude :state 'running) t)))
      (make-directory dir t)
      (write-region "[" nil (expand-file-name "queued.json" dir) nil 'silent)
      (should-error (romacs-agent-send-later session "notice" nil nil nil
                                            (list (romacs-agent-make-message "m" "parent" '(:session "p")))))
      (should-not (romacs-agent-queue session)))))

(ert-deftest romacs-agent-queue-ended-connection-leaves-write-resolvable ()
  (romacs-agent-test-with-store
    (let* ((id (romacs-agent--uuid))
           (dir (expand-file-name id (romacs-agent--state-root)))
           (session (romacs-agent-test-attach (romacs-agent--make :id id :dir dir :harness 'claude :state 'idle) t))
           (host (romacs-agent-connection session)))
      (make-directory dir t)
      (cl-letf (((symbol-function 'process-send-string) #'ignore))
        (romacs-agent-send session "unknown" nil nil nil nil t))
      (should (gethash session romacs-agent--unconfirmed))
      (setf (romacs-agent-state session) 'ended)
      (delete-process host)
      (romacs-agent--connection-closed session)
      (should (equal (mapcar #'car (romacs-agent-unconfirmed-messages session)) '("unknown"))))))

(ert-deftest romacs-agent-queue-explicit-delay-allows-later-steering-after-restart ()
  (romacs-agent-test-with-store
    (let* ((id (romacs-agent--uuid))
           (dir (expand-file-name id (romacs-agent--state-root)))
           (session (romacs-agent-test-attach (romacs-agent--make :id id :dir dir :harness 'claude :state 'running) t))
           (message (romacs-agent-make-message "m" "parent" '(:session "p" :name "parent"))))
      (make-directory dir t)
      (romacs-agent-send-later session "later" nil nil nil (list (plist-put (copy-sequence message) :explicit-queue t)))
      (romacs-agent--rebuild-queue session (romacs-agent-store-queued id))
      (should-not (romacs-agent-tools--same-sender-waiting-p session "p"))
      (romacs-agent-send-later session "auto" nil nil nil (list message))
      (romacs-agent--rebuild-queue session (romacs-agent-store-queued id))
      (should (romacs-agent-tools--same-sender-waiting-p session "p")))))

(provide 'romacs-agent-queue-recovery-tests)
;;; romacs-agent-queue-recovery-tests.el ends here
