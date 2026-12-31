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

(defmacro romacs-agent-before-launch-tests--with (&rest body)
  "Run BODY in a fresh store, collecting supervisor launches in STARTED."
  (declare (indent 0))
  `(ert-with-temp-directory root
     (let ((romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-agent--children (make-hash-table :test #'equal))
           (romacs-agent-providers '(("claude") ("codex") ("agy")))
           (romacs-agent-before-launch-functions nil)
           started login)
       (cl-letf (((symbol-function 'romacs-agent--check-companions) #'ignore)
                 ((symbol-function 'romacs-agent--check-config-dir) #'ignore)
                 ((symbol-function 'romacs-agent--state-root) (lambda () root))
                 ((symbol-function 'romacs-agent--argv) (lambda (&rest _) '("harness")))
                 ((symbol-function 'romacs-agent--launch) (lambda (s &rest _) (push s started)))
                 ((symbol-function 'romacs-agent--attach) #'ignore)
                 ((symbol-function 'romacs-agent--no-supervisor) #'ignore))
         (unwind-protect (progn ,@body)
           (when (process-live-p login) (delete-process login))
           (maphash (lambda (_ session) (romacs-agent--attempt-over session)) romacs-agent--sessions))))))

(ert-deftest romacs-agent-before-launch-vetoes-new-and-resumed-harnesses ()
  (dolist (provider '("claude" "codex" "agy"))
    (romacs-agent-before-launch-tests--with
      (let ((romacs-agent-before-launch-functions
             (list (lambda (session)
                     (when (equal (romacs-agent-provider session) provider)
                       (user-error "Login refused")))))
            child)
        (should-error (romacs-agent-start root nil nil provider nil (lambda (s) (setq child s)))
                      :type 'user-error)
        (should (eq (romacs-agent-state child) 'unstarted))
        (should (string-match-p "Login refused" (romacs-agent-reply child)))
        (should-error (romacs-agent-resume child) :type 'user-error)
        (should-not started)))))

(ert-deftest romacs-agent-before-launch-waits-in-order-with-queued-prompts ()
  (romacs-agent-before-launch-tests--with
    (let* ((seen nil)
           (romacs-agent-before-launch-functions
            (list (lambda (s)
                    (push s seen)
                    (setq login (make-process :name "login" :command '("cat") :connection-type 'pipe :noquery t)))
                  (lambda (s) (push s seen))))
           (child (romacs-agent-start root "first" nil "claude")))
      (should (equal seen (list child)))
      (romacs-agent-send child "second")
      (should-not started)
      (should (equal (mapcar #'romacs-agent-item-text (romacs-agent-queue child)) '("first" "second")))
      (process-send-eof login)
      (let ((until (+ 5 (float-time))))
        (while (and (not started) (< (float-time) until)) (accept-process-output login 0.1)))
      (should (equal seen (list child child)))
      (should (equal started (list child))))))

(ert-deftest romacs-agent-before-launch-stop-retires-the-login ()
  (romacs-agent-before-launch-tests--with
    (let* ((romacs-agent-before-launch-functions
            (list (lambda (_s) (setq login (make-process :name "login" :command '("cat") :noquery t)))))
           (child (romacs-agent-start root "wait" nil "codex")))
      (should (process-live-p login))
      (let ((late (process-sentinel login)))
        (romacs-agent-stop child)
        (should-not (process-live-p login))
        (should-not (eq (romacs-agent-state child) 'starting))
        (let ((romacs-agent-before-launch-functions nil))
          (romacs-agent-resume child))
        (funcall late login "killed")
        (should (equal started (list child)))
        (should (eq (romacs-agent-state child) 'starting))))))

(ert-deftest romacs-agent-before-launch-failed-or-expired-login-keeps-its-prompt ()
  (dolist (reason '(exit timeout))
    (romacs-agent-before-launch-tests--with
      (let* ((romacs-agent-before-launch-functions
              (list (lambda (_s)
                      (setq login (make-process :name "login" :connection-type 'pipe :noquery t
                                                :command '("sh" "-c" "read answer || exit 7"))))
                    (lambda (_) (ert-fail "A failed login advanced to another check"))))
             (child (romacs-agent-start root "wait" nil "codex")))
        (should (process-live-p login))
        (let ((late (process-sentinel login)))
          (if (eq reason 'timeout)
              (romacs-agent--attempt-due child (car (gethash child romacs-agent--attempts)))
            (process-send-eof login)
            (let ((limit (+ 5 (float-time))))
              (while (and (eq (romacs-agent-state child) 'starting) (< (float-time) limit))
                (accept-process-output login 0.1))))
          (should-not (process-live-p login))
          (should-not (gethash child romacs-agent--attempts))
          (should (eq (romacs-agent-state child) 'unstarted))
          (should (string-match-p (if (eq reason 'timeout) "check" "exit 7") (romacs-agent-reply child)))
          (funcall late login "late")
          (should-not started)
          (should (equal (mapcar #'romacs-agent-item-text (romacs-agent-queue child)) '("wait"))))))))

(ert-deftest romacs-agent-before-launch-restart-retains-the-unsent-prompt ()
  (romacs-agent-before-launch-tests--with
    (let* ((romacs-agent-before-launch-functions
            (list (lambda (_s) (setq login (make-process :name "login" :command '("cat") :noquery t)))))
           (child (romacs-agent-start root "keep me" nil "agy")))
      (romacs-agent--attempt-over child)
      (romacs-agent--unpublish child)
      (let ((loaded (romacs-agent--load (romacs-agent-dir child))))
        (should (eq (romacs-agent-state loaded) 'unstarted))
        (should (romacs-agent-failed loaded))
        (should (equal (mapcar #'romacs-agent-item-text (romacs-agent-queue loaded)) '("keep me")))
        (should-not started)))))

(provide 'romacs-agent-before-launch-tests)
;;; romacs-agent-before-launch-tests.el ends here
