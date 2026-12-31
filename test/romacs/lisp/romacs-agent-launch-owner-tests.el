;;; romacs-agent-launch-owner-tests.el --- Launch ownership during waits -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-before-launch))
(require 'romacs-agent)

(ert-deftest romacs-agent-before-launch-bulk-restore-skips-busy-peer ()
  (romacs-agent-before-launch-tests--with
    (let* ((romacs-agent-before-launch-functions
            (list (lambda (_) (setq login (make-process :name "login" :command '("cat")
                                                        :connection-type 'pipe :noquery t)))))
           (a (romacs-agent-start root "busy" nil "codex"))
           (b (let ((romacs-agent-before-launch-functions nil)) (romacs-agent-start root "ready" nil "claude")))
           (romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-agent--restored romacs-agent--sessions)
           (romacs-agent--rows-seen nil) (romacs-agent--restoring nil)
           (restores 0) (romacs-agent-restored-hook (list (lambda () (cl-incf restores)))))
      (romacs-agent--manifest b nil)
      (romacs-agent-know-sessions)
      (should (= restores 1))
      (should (romacs-agent-loaded (romacs-agent-id b)))
      (should-not (romacs-agent-loaded (romacs-agent-id a)))
      (romacs-agent-stop a)
      (romacs-agent-know-sessions)
      (should (romacs-agent-loaded (romacs-agent-id a)))
      (should (= restores 2))
      (romacs-agent--attempt-over b))))

(ert-deftest romacs-agent-before-launch-preloaded-peer-without-hooks ()
  (romacs-agent-before-launch-tests--with
    (let* ((a (romacs-agent-before-launch-tests--turn root))
           (b (copy-romacs-agent a))
           (romacs-agent-before-launch-functions
            (list (lambda (_) (setq login (make-process :name "login" :command '("cat")
                                                        :connection-type 'pipe :noquery t))))))
      (romacs-agent-send a "busy")
      (let ((romacs-agent-before-launch-functions nil))
        (should-error (romacs-agent-send b "other") :type 'user-error))
      (should-not (file-exists-p (expand-file-name "input" (romacs-agent-dir a))))
      (should-not started)
      (romacs-agent-stop a))))

(ert-deftest romacs-agent-before-launch-stop-in-ownership-read ()
  (romacs-agent-before-launch-tests--with
    (let* ((s (romacs-agent--create :id (romacs-agent--uuid) :harness 'claude :provider "claude"
                                    :cwd root :title "Work" :state 'ended))
           (read (symbol-function 'romacs-agent--manifest-of))
           (romacs-agent-before-launch-functions '(ignore)) stopped)
      (romacs-agent--manifest s nil)
      ;; SMELL(test-stub): Stop while reading the recorded owner, before the launch.
      (cl-letf (((symbol-function 'romacs-agent--manifest-of)
                 (lambda (session)
                   (unless stopped (setq stopped t) (romacs-agent-stop session))
                   (funcall read session))))
        (should-error (romacs-agent-resume s)))
      (should stopped)
      (should-not started))))

(ert-deftest romacs-agent-before-launch-retries-own-unsaved-veto ()
  (romacs-agent-before-launch-tests--with
    (let ((romacs-agent-before-launch-functions (list (lambda (_) (user-error "Denied"))))
          (save (symbol-function 'romacs-agent--save-check)) child)
      ;; SMELL(test-stub): Refuse only the write that would mark the failure held.
      (cl-letf (((symbol-function 'romacs-agent--save-check)
                 (lambda (s status &rest rest)
                   (if (string-prefix-p "held:" status) (error "Disk full")
                     (apply save s status rest)))))
        (should-error (romacs-agent-start root "keep" nil "codex" nil (lambda (s) (setq child s)))))
      (should (romacs-agent--check-error child))
      (let ((romacs-agent-before-launch-functions nil))
        (romacs-agent-resume child))
      (should (equal started (list child))))))

(ert-deftest romacs-agent-before-launch-wake-retries-a-busy-parent ()
  (romacs-agent-before-launch-tests--with
    (let* ((romacs-agent-before-launch-functions
            (list (lambda (_) (setq login (make-process :name "login" :command '("cat")
                                                        :connection-type 'pipe :noquery t)))))
           (a (romacs-agent-start root "busy" nil "codex"))
           (romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-agent-tools--scheduled (make-hash-table :test #'equal))
           (child (romacs-agent--create :id (romacs-agent--uuid) :harness 'claude :provider "claude"
                                        :cwd root :title "Work" :state 'ended :seq 4 :turns 2
                                        :options (list :parent (romacs-agent-id a)))))
      (setf (romacs-agent-ends child) '((4 "done")))
      (unwind-protect
          (progn
            (romacs-agent-tools--wake-missed)
            (should (timerp (gethash (romacs-agent-id child) romacs-agent-tools--scheduled)))
            (should (romacs-agent-tools--unhanded child)))
        (when-let* ((timer (gethash (romacs-agent-id child) romacs-agent-tools--scheduled)))
          (cancel-timer timer))
        (romacs-agent-stop a)))))

(ert-deftest romacs-agent-before-launch-retries-a-failed-initial-write ()
  (romacs-agent-before-launch-tests--with
    (let ((romacs-agent-before-launch-functions '(ignore))
          (save (symbol-function 'romacs-agent--save-check)) child)
      ;; SMELL(test-stub): Lose only the initial preparation marker.
      (cl-letf (((symbol-function 'romacs-agent--save-check)
                 (lambda (s status &rest rest)
                   (if (and status (string-prefix-p "checking:" status)) (error "Disk full")
                     (apply save s status rest)))))
        (should-error (romacs-agent-start root "keep" nil "codex" nil (lambda (s) (setq child s)))))
      (should (romacs-agent--check-error child))
      (romacs-agent-resume child)
      (should (equal started (list child))))))

(ert-deftest romacs-agent-before-launch-held-peer-follows-replacement ()
  (dolist (action '(resume stop attached))
    (romacs-agent-before-launch-tests--with
      (let ((romacs-agent-before-launch-functions (list (lambda (_) (user-error "Expired"))))
            s attached stopped)
        (should-error (romacs-agent-start root nil nil "codex" nil (lambda (child) (setq s child))))
        (let* ((romacs-agent--sessions (make-hash-table :test #'equal))
               (romacs-agent-before-launch-functions nil)
               (b (romacs-agent--load (romacs-agent-dir s))))
          (romacs-agent-resume b)
          (should (equal started (list b)))
          (romacs-agent--attempt-over b)
          ;; SMELL(test-stub): The peer's host answers, without a real socket or unit.
          (cl-letf (((symbol-function 'romacs-agent--verified-host) #'always)
                    ;; SMELL(test-stub): Observe attachment instead of opening a socket.
                    ((symbol-function 'romacs-agent--attach) (lambda (&rest _) (setq attached t)))
                    ;; SMELL(test-stub): Observe Stop without signalling any host.
                    ((symbol-function 'romacs-agent--stop-harness) (lambda (&rest _) (setq stopped t))))
            (pcase action
              ('resume (romacs-agent-resume s) (should attached))
              ('stop (romacs-agent-stop s) (should stopped))
              ('attached (romacs-agent--lease-attached s)
                         (romacs-agent--lease-acknowledged s (romacs-agent-lease-host-run (romacs-agent--lease b)))))
            (should-not (romacs-agent--check-error s))
            (should (equal started (list b)))))))))

(ert-deftest romacs-agent-before-launch-preloaded-peer-reconciles-hold ()
  ;; Automatic background delivery on a preloaded peer without hooks must
  ;; reconcile a durable veto or abandoned check instead of launching, while
  ;; a later explicit resume still retries.
  (dolist (kind '(persistent-held persistent-abandoned turn-held turn-abandoned))
    (romacs-agent-before-launch-tests--with
      (let* ((per-turn (memq kind '(turn-held turn-abandoned)))
             (abandoned (memq kind '(persistent-abandoned turn-abandoned)))
             (a (if per-turn (romacs-agent-before-launch-tests--turn root)
                  (let ((s (romacs-agent--create :id (romacs-agent--uuid) :harness 'claude
                                                 :provider "claude" :cwd root :title "Work" :state 'ended)))
                    (romacs-agent--manifest s nil) s)))
             (b (copy-romacs-agent a)))
        (if abandoned
            (romacs-agent--save-check a "checking:999999:0:run-dead")
          (let ((romacs-agent-before-launch-functions (list (lambda (_) (user-error "Denied")))))
            (if per-turn (should-error (romacs-agent-send a "from-a" nil nil nil nil t) :type 'user-error)
              (should-error (romacs-agent-resume a) :type 'user-error))))
        (should-not (romacs-agent--check-error b))
        (let ((romacs-agent-before-launch-functions nil))
          (romacs-agent-tools--deliver b "child result" #'ignore nil nil 'next)
          (romacs-agent-tools--tell b "watch notice" 'next))
        (should-not started)
        (should (romacs-agent--check-error b))
        (should (= (length (romacs-agent-queue b)) 2))
        (let ((romacs-agent-before-launch-functions nil))
          (romacs-agent-resume b))
        (should (equal started (list b)))))))

(ert-deftest romacs-agent-before-launch-stop-during-retry-survives-reload ()
  ;; Stopping a retry during its ownership read must preserve the hold and
  ;; prevent `romacs-agent--resume-promised' from relaunching on reload.
  (dolist (per-turn '(nil t))
    (romacs-agent-before-launch-tests--with
      (let* ((romacs-agent-before-launch-functions (list (lambda (_) (user-error "Denied"))))
             (s (if per-turn
                    (let ((session (romacs-agent-before-launch-tests--turn root)))
                      (romacs-agent--enqueue session (romacs-agent-item "keep" :user t))
                      (romacs-agent--dispatch session)
                      session)
                  (let (child)
                    (should-error (romacs-agent-start root "keep" nil "codex" nil (lambda (c) (setq child c)))
                                  :type 'user-error)
                    child)))
             (dir (romacs-agent-dir s))
             (read (symbol-function 'romacs-agent--manifest-of)) stopped)
        (should (romacs-agent--check-error s))
        ;; SMELL(test-stub): Stop while the retry reads ownership under its preparing lease.
        (cl-letf (((symbol-function 'romacs-agent--manifest-of)
                   (lambda (session)
                     (when (and (not stopped) (romacs-agent--preparing-p session))
                       (setq stopped t)
                       (romacs-agent-stop session))
                     (funcall read session))))
          (let ((romacs-agent-before-launch-functions '(ignore)))
            (if per-turn (romacs-agent-resume s)
              (should-error (romacs-agent-resume s)))))
        (should stopped)
        (should-not started)
        (let ((romacs-agent--sessions (make-hash-table :test #'equal))
              (romacs-agent-before-launch-functions nil))
          (let ((reloaded (romacs-agent--load dir)))
            (romacs-agent--resume-restored reloaded)
            (romacs-agent--dispatch reloaded)
            (should (romacs-agent--check-error reloaded))
            (should-not started)
            (should (equal (mapcar #'romacs-agent-item-text (romacs-agent-queue reloaded)) '("keep")))))))))

(provide 'romacs-agent-launch-owner-tests)
;;; romacs-agent-launch-owner-tests.el ends here
