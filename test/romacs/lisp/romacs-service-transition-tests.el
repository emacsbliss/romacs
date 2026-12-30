;;; romacs-service-transition-tests.el --- Service event sequences  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-service-core)
(require 'romacs-service)

;; A node is (STATE OPEN TIMER PENDING QUEUED).  STATE's socket slot is
;; an address.  Only transport effects open and close the actual socket.
(defun romacs-service-transition--events (phase id)
  (append '((connected) (hello :protocol 1 :epoch "e") (configured)
            (disconnect . "EOF") (fail protocol . "bad greeting") (close))
          (when (memq phase '(stopped failed reconnecting starting))
            '((connect . "svc.sock")))
          (when (memq phase '(stopped failed reconnecting connecting))
            '((spawn . "svc.sock")))
          (unless (memq phase '(stopped failed)) (list (list 'request id)))
          (when (eq phase 'configuring) (list (list 'gate-request id)))))

(defun romacs-service-transition--destination (phase tag spec)
  "Expected phase, or nil for an obsolete delivery."
  (pcase tag
    ('connect 'connecting)
    ('spawn 'starting)
    ('connected (and (eq phase 'connecting) 'handshaking))
    ('hello (and (memq phase '(connecting handshaking))
                 (if (romacs-service-spec-on-hello spec) 'configuring 'ready)))
    ('configured (and (eq phase 'configuring) 'ready))
    ('disconnect (unless (memq phase '(stopped failed))
                   (if (romacs-service-spec-reconnect spec) 'reconnecting 'failed)))
    ('fail 'failed)
    ('close 'stopped)))

(defun romacs-service-transition--check-retry (state tag now next effects)
  (let* ((old (romacs-service-state-phase state))
         (phase (romacs-service-state-phase next))
         (attempt (romacs-service-state-attempt state))
         (retry (and (eq tag 'disconnect) (eq phase 'reconnecting)))
         (delay (assq 'schedule-reconnect effects)))
    (when (and (eq phase 'ready) (not (eq old 'ready)))
      (unless (equal now (romacs-service-state-connected-at next))
        (error "Wrong connection timestamp")))
    (unless (= (romacs-service-state-attempt next)
               (cond (retry (1+ attempt))
                     ((or (eq phase 'ready) (eq tag 'close)) 0)
                     (t attempt)))
      (error "Wrong attempt after %d in %S" attempt next))
    (unless (if retry
                (= (cadr delay) (aref [1 2 4 8 8] (min attempt 4)))
              (null delay))
      (error "Wrong reconnect delay at %d in %S" attempt effects))))

(defun romacs-service-transition--effects (node next effects)
  (pcase-let* ((`(,state ,open ,timer ,pending ,queued) node)
               (old (romacs-service-state-phase state))
               (phase (romacs-service-state-phase next))
               (changed (not (eq old phase)))
               (notified nil) (failure nil))
    (dolist (effect effects)
      (pcase (car effect)
        ('start-socket (setq open t))
        ('close-socket (setq open nil))
        ('cancel-timers (setq timer nil))
        ('start-handshake-timer (setq timer 'handshake))
        ('schedule-reconnect (setq timer 'retry))
        ('flush-queue (setq pending (append queued pending) queued nil))
        ('notify-state
         (when (or notified (not (equal (cdr effect) (list old phase))))
           (error "Bad notification in %S" effects))
         (setq notified t))
        ((or 'fail-pending 'fail-all)
         ;; A same-phase close or failure has no observer notification.
         (when (or failure (and changed (not notified)))
           (error "Duplicate or premature settlement in %S" effects))
         (setq failure (car effect) pending nil)
         (when (eq failure 'fail-all) (setq queued nil)))))
    (unless (eq notified changed) (error "Wrong notification in %S" effects))
    (when (and (memq phase '(stopped failed)) changed
               (or pending queued (not (eq failure 'fail-all))))
      (error "Incomplete settlement on entry to %S in %S" phase effects))
    (when (and (eq phase 'reconnecting) changed (not (eq failure 'fail-pending)))
      (error "Wrong retry settlement in %S" effects))
    (list next open timer pending queued)))

(defun romacs-service-transition--check-node (node)
  (pcase-let* ((`(,state ,open ,timer ,pending ,queued) node)
               (phase (romacs-service-state-phase state)))
    (when (and (not open) (memq phase '(connecting handshaking configuring ready)))
      (error "Missing socket in %S" phase))
    (when (and open (memq phase '(stopped failed reconnecting)))
      (error "Open socket in %S" phase))
    (unless (eq timer (pcase phase
                        ('reconnecting 'retry)
                        ((or 'handshaking 'configuring) 'handshake)))
      (error "Timer %S in %S" timer phase))
    (when (and pending (not (memq phase '(configuring ready))))
      (error "Pending %S in %S" pending phase))
    (when (and queued (memq phase '(stopped failed ready)))
      (error "Queued %S in %S" queued phase))
    node))

(defun romacs-service-transition--step (node event spec now)
  (pcase-let* ((`(,state ,open ,timer ,pending ,queued) node)
               (phase (romacs-service-state-phase state))
               (tag (car event)))
    (if (memq tag '(request gate-request))
        (progn
          (if (or (eq tag 'gate-request) (eq phase 'ready))
              (push (cadr event) pending)
            (push (cadr event) queued))
          (list state open timer pending queued))
      (let* ((before (copy-tree state t))
             (expected (romacs-service-transition--destination phase tag spec))
             (out (romacs-service-core-transition state event spec now))
             (next (car out)))
        (unless (equal state before) (error "Mutated input %S" before))
        (if expected
            (unless (eq expected (romacs-service-state-phase next))
              (error "Expected %S, got %S" expected next))
          (unless (and (eq state next) (null (cdr out)))
            (error "Obsolete event changed %S" state)))
        (romacs-service-transition--check-retry state tag now next (cdr out))
        (romacs-service-transition--check-node
         (romacs-service-transition--effects node next (cdr out)))))))

(defun romacs-service-transition--advance (node path spec)
  (condition-case err
      (romacs-service-transition--step node (car path) spec (length path))
    (error
     (let ((print-length nil) (print-level nil))
       ;; ERT caps condition text.  Every payload is fixed except IDs,
       ;; which are the one-based step numbers, just like NOW.
       (message "Service events %S" (reverse path))
       (ert-fail (format "Gate %S reconnect %S path %S: %S"
                         (romacs-service-spec-on-hello spec)
                         (romacs-service-spec-reconnect spec)
                         (mapcar #'car (reverse path)) err))))))

;; IDs, timestamps and diagnostics never select a transition.  Collapse
;; attempts only in the visited key, after checking the fifth delay.
(defun romacs-service-transition--key (node)
  (pcase-let ((`(,state ,open ,timer ,pending ,queued) node))
    (list (romacs-service-state-phase state)
          (min 4 (romacs-service-state-attempt state))
          open timer (and pending t) (and queued t))))

(defun romacs-service-transition--graph (root spec)
  (let ((seen (make-hash-table :test #'equal)) (todo (list (list root))) (edges 0))
    (puthash (romacs-service-transition--key root) t seen)
    (while todo
      (pcase-let* ((`(,node . ,path) (pop todo))
                   (phase (romacs-service-state-phase (car node))))
        (dolist (event (romacs-service-transition--events phase (1+ (length path))))
          (let* ((steps (cons event path))
                 (next (romacs-service-transition--advance node steps spec))
                 (key (romacs-service-transition--key next)))
            (cl-incf edges)
            (unless (gethash key seen)
              (puthash key t seen)
              (when (>= (hash-table-count seen) 128)
                (ert-fail (list 'state-cap (reverse steps))))
              (push (cons next steps) todo))))))
    (list (hash-table-count seen) edges)))

(defun romacs-service-transition--walk (node spec seed)
  (let (path)
    (dotimes (index 64)
      (let* ((phase (romacs-service-state-phase (car node)))
             (events (romacs-service-transition--events phase (1+ index))))
        (setq seed (mod (+ (* 1664525 seed) 1013904223) 4294967296))
        (push (nth (mod (ash seed -8) (length events)) events) path)
        (setq node (romacs-service-transition--advance node path spec))))))

(ert-deftest romacs-service-transition-reachable-sequences ()
  (dolist (gate '(nil ignore))
    (dolist (retry '(nil t))
      (let* ((spec (romacs-service-core-make-spec
                    'sequence (append (when gate (list :on-hello gate))
                                      (list :reconnect retry :backoff-min 1 :backoff-max 8))))
             (root (list (romacs-service-state-make) nil nil nil nil))
             (counts (romacs-service-transition--graph root spec)))
        (message "Service gate=%S retry=%S states/edges %S" gate retry counts)
        (should (> (car counts) (if retry 30 10)))
        ;; Seed 280 exercises a gate request and reaches attempt seven.
        (dolist (seed '(1 17 280 2026))
          (romacs-service-transition--walk root spec seed))))))

(defun romacs-service-transition--with-peer (observer exercise)
  (let* ((romacs-service--registry (make-hash-table :test #'eq))
         (romacs-service-registry-hook nil)
         (romacs-service-change-hook nil)
         (romacs-service-activity-hook nil)
         (dir (make-temp-file "svc-" t))
         (socket (expand-file-name "s" dir))
         (name (make-symbol "observer"))
         server clients)
    (unwind-protect
        (progn
          (setq server
                (make-network-process
                 :name "observer-peer" :server t :family 'local :service socket
                 :noquery t :coding 'binary
                 :log (lambda (_server peer _event)
                        (push peer clients)
                        (process-send-string peer "{\"hello\":true,\"protocol\":1}\n"))))
          (funcall exercise
                   (romacs-service-register name :socket-option (lambda () socket)
                                            :reconnect nil :on-state observer)
                   (lambda () (delete-process (car clients)))))
      (romacs-service-unregister name)
      (dolist (proc (cons server clients))
        (when proc
          (let ((buffer (process-buffer proc)))
            (when (process-live-p proc) (delete-process proc))
            (when (buffer-live-p buffer) (kill-buffer buffer)))))
      (delete-directory dir t))))

(ert-deftest romacs-service-transition-close-supersedes-open ()
  (let (observed)
    (romacs-service-transition--with-peer
     (lambda (svc _old phase)
       (push phase observed)
       (when (eq phase 'connecting) (romacs-service-close svc)))
     (lambda (svc _drop)
       (romacs-service-connect svc)
       (should (equal observed '(stopped connecting)))
       (should (eq (plist-get (romacs-service-status svc) :phase) 'stopped))
       (should-not (romacs-service-process svc))
       (should-not (romacs-service-child-process svc))))))

(defun romacs-service-transition--wait (predicate)
  (let ((limit (+ (float-time) 2)))
    (while (and (not (funcall predicate)) (< (float-time) limit))
      (accept-process-output nil 0.005))
    (should (funcall predicate))))

(ert-deftest romacs-service-transition-drop-detaches-before-observer ()
  (let (observed old-errors new-errors)
    (romacs-service-transition--with-peer
     (lambda (svc _old phase)
       (when (eq phase 'failed)
         (push (plist-get (romacs-service-status svc) :pending-count) observed)
         (romacs-service-request svc "new" nil #'ignore
                                 (lambda (err) (push err new-errors)))))
     (lambda (svc drop)
       (romacs-service-connect svc)
       (romacs-service-transition--wait (lambda () (romacs-service-connected-p svc)))
       (romacs-service-request svc "old" nil #'ignore
                               (lambda (err) (push (plist-get err :kind) old-errors)))
       (should (= 1 (hash-table-count (romacs-service-pending svc))))
       (funcall drop)
       (romacs-service-transition--wait (lambda () observed))
       (should (equal observed '(0)))
       (should (equal old-errors '(disconnected)))
       (should-not new-errors)
       (romacs-service-transition--wait (lambda () (romacs-service-connected-p svc)))
       (should (= 1 (hash-table-count (romacs-service-pending svc))))
       (should-not new-errors)
       (romacs-service-close svc)
       (should (equal (mapcar (lambda (err) (plist-get err :kind)) new-errors) '(closed)))))))

(provide 'romacs-service-transition-tests)
;;; romacs-service-transition-tests.el ends here
