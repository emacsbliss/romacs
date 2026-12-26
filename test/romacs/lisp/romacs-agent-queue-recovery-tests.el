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

(provide 'romacs-agent-queue-recovery-tests)
;;; romacs-agent-queue-recovery-tests.el ends here
