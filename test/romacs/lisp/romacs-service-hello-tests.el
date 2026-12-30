;;; romacs-service-hello-tests.el --- Which `:on-hello' values gate a service  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A service is gated by an `:on-hello' that is callable when the greeting
;; arrives.  `romacs-service-host-hello' decides that for the pure core, so
;; these tests feed greetings to the shell, without a socket.

;;; Code:

(require 'ert)
(require 'romacs-service-core)
(require 'romacs-service-host)
(require 'romacs-service)

(defun romacs-service-hello-tests--phases (on-hello &optional before-hello)
  "Return the phases a greeting takes a service with gate ON-HELLO through.
Call BEFORE-HELLO, if any, between registration and the greeting.
The session's own services and their observers see nothing of it."
  (let* ((romacs-service--registry (make-hash-table :test #'eq))
         (romacs-service-registry-hook nil)
         (romacs-service-change-hook nil)
         (romacs-service-activity-hook nil)
         (phases nil)
         (svc (romacs-service-register
               'hello-test :on-hello on-hello
               :on-state (lambda (_svc _old new) (push new phases)))))
    (unwind-protect
        (progn
          (setf (romacs-service-state svc) (romacs-service-state-make :phase 'handshaking))
          (when before-hello (funcall before-hello))
          (romacs-service--handle-hello svc (romacs-service-core-object "hello" t "protocol" 1))
          (reverse phases))
      (romacs-service-close svc))))

(ert-deftest romacs-service-hello-uncallable-gate-is-no-gate ()
  "A service whose `:on-hello' cannot be called is ready at the greeting."
  (dolist (gate (list nil 42 "gate" (make-symbol "unbound")))
    (ert-info ((format "%S" gate) :prefix "Gate: ")
      (should (equal (romacs-service-hello-tests--phases gate) '(ready))))))

(ert-deftest romacs-service-hello-gate-defined-after-registration-gates ()
  "A gate symbol defined between registration and the greeting is called."
  (let ((gate (make-symbol "late-gate")))
    (should (equal (romacs-service-hello-tests--phases
                    gate (lambda () (fset gate (lambda (_svc _hello done) (funcall done t)))))
                   '(configuring ready)))))

(provide 'romacs-service-hello-tests)
;;; romacs-service-hello-tests.el ends here
