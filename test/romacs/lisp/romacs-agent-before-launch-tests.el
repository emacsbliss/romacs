;;; romacs-agent-before-launch-tests.el --- Launch checks before a supervisor starts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent)
(require 'romacs-agent-preparation)

(ert-deftest romacs-agent-before-launch-checks-advance-once-across-processes ()
  ;; A delayed duplicate notification from one check must not let a
  ;; second login through.  The last process has already ended on return.
  (let ((token (cons 'attempt 'checking)) events first second)
    (cl-labels ((login () (make-process :name "login" :command '("cat") :connection-type 'pipe :noquery t))
                (finish (process)
                  (process-send-eof process)
                  (let ((until (+ (float-time) 5)))
                    (while (and (process-live-p process) (< (float-time) until))
                      (accept-process-output process 0.1)))
                  (should-not (process-live-p process))))
      (let ((romacs-agent-before-launch-functions
             (list (lambda (s) (push s events) (setq first (login)))
                   (lambda (s) (push s events) (setq second (login)))
                   (lambda (s) (push s events) (let ((done (login))) (finish done) done)))))
        (unwind-protect
            (progn
              (romacs-agent--run-launch-checks 'session token (romacs-agent--launch-checks)
                                               (lambda () (push 'launched events)) #'funcall)
              (should (equal events '(session)))
              (let ((late (process-sentinel first)))
                (finish first)
                (should (process-live-p second))
                (funcall late first "finished")
                (should (equal events '(session session)))
                (finish second)
                (funcall late first "finished")
                (should (equal events '(launched session session session)))))
          (romacs-agent--cancel-check token))))))

(provide 'romacs-agent-before-launch-tests)
;;; romacs-agent-before-launch-tests.el ends here
