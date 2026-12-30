;;; isolate-transition-tests.el --- Reachable isolate lifecycles  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'isolate-transition)

;; Start just before or after accepting a call (generation 1).  Extend
;; the lifecycle facts with list membership, end mark and hook history.
(defun isolate-transition--roots ()
  (cl-loop for (role forked lingering) in
           '((nil t) (pool t) (fresh t) (job nil) (job t) (zygote t) (zygote t t))
           append
           (cl-loop for pending in '(nil t)
                    collect (list :phase 'live :role role :forked forked
                                  :pending pending :lingering lingering
                                  :child (eq role 'job)
                                  :spent (and pending (memq role '(pool fresh)) t)
                                  :signal nil :ending nil :listed t :hooks nil :refusal nil))))

(defun isolate-transition--events (state)
  (let ((role (plist-get state :role))
        (busy (plist-get state :pending)))
    (if (plist-get state :refusal)
        '((refuse reason nil) (refuse reason t))
      (append '((end) (kill) (retire) (deadline) (shutdown) (death isolate-died nil)
                (hello-refused (mismatch text)) (world-refused reason world))
              ;; A reply queued before retirement can arrive after settlement.
              (when (or busy (eq (plist-get state :phase) 'retired))
                '((answered result 1 (42 t))
                  (answered error 1 ((error nil nil nil) nil))
                  (answered error 1 ((isolate-retired nil nil nil) nil))))
              (when (eq role 'zygote)
                '((child-gone)))
              (when (eq role 'job)
                (cons '(memory (isolate-memory-exhausted (1024)))
                      (when busy
                        (if (plist-get state :forked)
                            '((orphaned nil) (orphaned shutdown) (orphaned (refused why)))
                          '((death isolate-killed nil shutdown) (death isolate-refused (why)))))))))))

(defun isolate-transition--apply (state plan)
  (let ((next (copy-sequence state)))
    (plist-put next :refusal nil)
    (when (car plan) (plist-put next :phase (car plan)))
    (dolist (effect (cdr plan))
      (pcase (car effect)
        ('end
         (plist-put next :ending t)
         (plist-put next :signal (cadr effect)))
        ('forget (plist-put next :listed nil))
        ('taint (plist-put next :spent t))
        ((or 'settle 'resubmit) (plist-put next :pending nil))
        ('reply
         (when (eql (cadr effect) 1)
           ;; A failed preparation future delivers one zygote refusal.
           (when (and (eq (plist-get state :role) 'zygote)
                      (plist-get state :pending) (eq (nth 2 effect) 'error))
             (plist-put next :refusal t))
           (plist-put next :pending nil)))
        ('hook
         (let ((hooks (plist-get next :hooks)) (condition (cadr effect)))
           (when (memq condition hooks) (error "Repeated hook %S" condition))
           (plist-put next :hooks (cons condition hooks))))))
    next))

(defun isolate-transition--check (state event plan next)
  (let ((phase (plist-get next :phase))
        (signal (plist-get state :signal))
        (after (plist-get next :signal)))
    (when (and (not (eq (plist-get state :phase) 'live)) (eq phase 'live))
      (error "Returned to live"))
    (when (and (eq (car event) 'deadline) (eql signal 9) (assq 'signal (cdr plan)))
      (error "Deadline signalled after SIGKILL"))
    (when (and signal (not (or (eql after 9) (eql signal after))))
      (error "Signal dropped from %S to %S" signal after))
    (when (and (eq (car event) 'death) (eq (plist-get state :phase) 'retired)
               (assq 'hook (cdr plan)))
      (error "Retired death reported again"))
    (unless (eq (eq (car event) 'death) (not (plist-get next :listed)))
      (error "Wrong list membership after %S" event))
    (when (and (eq (car event) 'answered) (plist-get state :pending)
               (memq (plist-get state :role) '(pool fresh))
               (not (assq 'spent-check (cdr plan))))
      (error "One-job worker missed spent check"))
    ;; A synchronous kill settles in its immediate death transition.
    (unless (or (eq phase 'live) (assq 'kill-wait (cdr plan)))
      (when (plist-get next :pending) (error "Pending call in %S" phase))
      (when (and (plist-get next :listed) (not (plist-get next :ending)))
        (error "Missing end mark in %S" phase)))))

(defun isolate-transition--advance (state event path)
  (condition-case err
      (let (follow)
        (while event
          (push event path)
          (unless (plist-get state :listed) (error "Event after removal"))
          (when (eq (car event) 'child-gone)
            (setq state (plist-put (copy-sequence state) :lingering nil)))
          (let* ((plan (romacs--isolate-transition state event))
                 (next (isolate-transition--apply state plan))
                 (kill (assq 'kill-wait (cdr plan)))
                 (spent (assq 'spent-check (cdr plan))))
            (when (and follow (or kill spent)) (error "Recursive follow-up"))
            (isolate-transition--check state event plan next)
            (setq state next follow t
                  event (cond (kill (list 'death 'isolate-killed nil (cadr kill)))
                              (spent '(spent))))))
        (cons state path))
    (error
     (let ((print-length nil) (print-level nil))
       (message "Isolate events %S" (reverse path))
       (ert-fail (format "Isolate path %S: %S" (reverse path) err))))))

(defun isolate-transition--graph (roots)
  (let ((seen (make-hash-table :test #'equal)) todo (edges 0))
    (dolist (root roots)
      (puthash root t seen)
      (push (list root root) todo))
    (while todo
      (pcase-let ((`(,state . ,path) (pop todo)))
        (dolist (event (isolate-transition--events state))
          (let* ((step (isolate-transition--advance state event path))
                 (next (car step)))
            (cl-incf edges)
            (when (and (plist-get next :listed) (not (gethash next seen)))
              (puthash next t seen)
              (when (>= (hash-table-count seen) 512)
                (ert-fail (list 'state-cap (reverse (cdr step)))))
              (push step todo))))))
    (list (hash-table-count seen) edges)))

(defun isolate-transition--walk (root seed)
  (let ((step (list root root)) (remaining 32))
    (while (and (> remaining 0) (plist-get (car step) :listed))
      (let ((events (isolate-transition--events (car step))))
        (setq seed (mod (+ (* 1664525 seed) 1013904223) 4294967296)
              step (isolate-transition--advance
                    (car step) (nth (mod (ash seed -8) (length events)) events) (cdr step)))
        (cl-decf remaining)))))

(ert-deftest isolate-transition-reachable-sequences ()
  (let* ((roots (isolate-transition--roots))
         (counts (isolate-transition--graph roots)))
    (message "Isolate listed states/edges %S" counts)
    (should (> (car counts) (length roots)))
    (dolist (root roots)
      (dolist (seed '(1 17 42 2026))
        (isolate-transition--walk root seed)))))

(ert-deftest isolate-transition-dead-ignores-repeated-death ()
  (should-not (romacs--isolate-transition '(:phase dead) '(death isolate-died nil))))

(provide 'isolate-transition-tests)
;;; isolate-transition-tests.el ends here
