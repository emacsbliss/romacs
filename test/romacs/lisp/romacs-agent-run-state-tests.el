;;; romacs-agent-run-state-tests.el --- What events make of a run's state -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The decisions of romacs-agent-run-state.el as tables, sequences of events
;; folded into a session, and what a callback sees in the middle of one.

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-mcp)

;; Loading romacs-agent installs romacs-agent-tools: the endpoint's
;; registrations are left as they were.
(let ((romacs-mcp-call-function romacs-mcp-call-function)
      (romacs-mcp-tools (copy-alist romacs-mcp-tools)))
  (require 'romacs-agent))

;;; Decisions

(ert-deftest romacs-agent-run-state-a-prompt-opens-or-steers ()
  (should (eq (romacs-agent--written-transition nil nil) 'opens))
  ;; Its result came before the write returned: the turn stays over.
  (should-not (romacs-agent--written-transition t nil))
  (should (eq (romacs-agent--written-transition t t) 'steers))
  (should (eq (romacs-agent--written-transition nil t) 'steers)))

(ert-deftest romacs-agent-run-state-an-opening-needs-evidence ()
  (pcase-dolist (`(,opens ,worked ,interrupted ,state)
                 '((nil nil nil running) (t nil nil nil) (t t nil running) (t nil t running)))
    (should (eq (romacs-agent--session-transition opens worked interrupted) state)))
  (should (eq (romacs-agent--handshake-transition 'idle t) 'running))
  (should-not (romacs-agent--handshake-transition 'idle nil))
  ;; An approval on screen, or a run that starts or ended, is no idle one.
  (dolist (state '(starting running waiting-approval detached ended unstarted))
    (should-not (romacs-agent--handshake-transition state t))))

(ert-deftest romacs-agent-run-state-an-approval-leaves-what-is-under-way ()
  (pcase-dolist (`(,others ,input ,completed ,open ,state)
                 '((("b") 1 2 nil waiting-approval) (nil 3 2 nil running) (nil 2 2 t running)
                   (nil 2 2 sent running) (nil 2 2 nil idle) (nil nil 0 nil idle)))
    (should (eq (romacs-agent--approval-transition 'waiting-approval others input completed open) state))
    (should (eq (romacs-agent--attached-state others input completed open) state))
    ;; An answer that comes late moves nothing.
    (dolist (state '(starting running idle detached ended unstarted))
      (should (eq (romacs-agent--approval-transition state others input completed open) state))))
  (should (eq (romacs-agent--run-transition 'waiting-approval) 'starting))
  (dolist (state '(starting running idle detached ended unstarted))
    (should (eq (romacs-agent--run-transition state) state))))

(ert-deftest romacs-agent-run-state-startup-frees-only-a-quiet-run ()
  (pcase-dolist (`(,state ,input ,completed ,open ,after)
                 '((starting nil 0 nil idle) (running 2 2 nil idle) (starting 3 2 nil starting)
                   (running 2 2 t running) (waiting-approval 2 2 nil waiting-approval) (ended nil 0 nil ended)))
    (should (eq (romacs-agent--ready-state state input completed open) after))))

(ert-deftest romacs-agent-run-state-a-steer-keeps-its-turns-owner ()
  (cl-flet ((owner (event input-seq)
              (let ((change (romacs-agent--input-transition event input-seq 2 nil nil "before")))
                (list (plist-get change :begins) (plist-get change :answering) (plist-get change :seq)))))
    (let ((messages '((:kind "sibling" :id "a") (:kind "parent" :id "b") (:kind "parent" :id "c") (:kind "self" :id "d"))))
      (should (equal (owner `(:seq 5 :messages ,messages) 2) '(t "c" 5)))
      (should (equal (owner `(:seq 5 :messages ,messages) 3) '(nil nil 5)))
      ;; With no parent's, the first that is not its own.
      (should (equal (owner '(:seq 5 :messages ((:kind "self" :id "d") (:kind "sibling" :id "a") (:kind "child" :id "e"))) 2)
                     '(t "a" 5)))
      (should (equal (owner '(:seq 5 :messages ((:kind "self" :id "d"))) 2) '(t nil 5)))
      ;; Its end was told when the run was cut: only the event says it is open.
      (should (equal (owner `(:seq 5 :steer t :messages ,messages) 2) '(nil nil 5)))
      (dolist (own (list romacs-agent--limit-continue romacs-agent--fallback-continue))
        (should (equal (owner `(:own ,own :messages ,messages) 2) '(t "before" 2))))))
  (cl-flet ((compacts (text state steer)
              (plist-get (romacs-agent--input-transition (list :text text :steer steer) 1 2 state "/compact" nil)
                         :compact-turn)))
    (should (eq (compacts " /COMPACT now" nil nil) t))
    (should-not (compacts "/compacted" nil nil))
    (should-not (compacts "more" '(:compact-turn t) nil))
    (should (eq (compacts "more" '(:compact-turn t) t) t)))
  ;; A harness with no such command still leaves a compaction it was in.
  (should-not (plist-get (romacs-agent--input-transition '(:text "x") 1 2 '(:compact-turn t) nil nil) :compact-turn))
  ;; No compaction and none before: the driver's state is not touched.
  (should (eq (plist-get (romacs-agent--input-transition '(:text "x") 1 2 nil nil nil) :compact-turn) :absent)))

(ert-deftest romacs-agent-run-state-an-exit-says-what-it-cut ()
  (pcase-dolist (`(,renewing ,per-turn ,open ,input ,completed ,cut)
                 '((nil nil nil 3 2 t) (nil nil sent 2 2 t) (nil nil t nil 0 t) (nil nil nil 2 2 nil)
                   (nil nil nil nil 0 nil) ((:harness codex) nil t 3 2 nil) (nil t t 3 2 nil)))
    (should (eq (and (romacs-agent--resumable-cut-p renewing per-turn open input completed) t) cut)))
  (cl-flet ((end (state interrupted cut)
              (romacs-agent--exit-transition state interrupted cut '(:type exit :status 9 :seq 4))))
    (let ((words "the harness exited (9) before its turn ended"))
      (should (equal (end 'running nil t) `(:interrupted t :failure ,words :seq 4)))
      ;; A turn cut by the run before is still to take up.
      (should (equal (end 'starting t nil) `(:interrupted t :failure ,words :seq 4)))
      (dolist (state '(idle unstarted))
        (should (equal (end state nil nil) '(:interrupted nil :failure nil :seq 4))))))
  (should (= (plist-get (romacs-agent--exit-transition 'running nil nil '(:type exit)) :seq) 0))
  (should (eq (romacs-agent--unstarted-transition 'unstarted t) 'corrects))
  (should (eq (romacs-agent--unstarted-transition 'unstarted nil) 'ends))
  (should (eq (romacs-agent--unstarted-transition 'starting t) 'ends))
  (should (eq (romacs-agent--terminal-state 'idle nil) 'idle))
  (should (eq (romacs-agent--terminal-state 'ended t) 'ended))
  (should (eq (romacs-agent--terminal-state nil t) 'idle))
  (should (eq (romacs-agent--terminal-state nil nil) 'ended)))

(ert-deftest romacs-agent-run-state-a-parent-hears-only-of-lost-work ()
  (should (romacs-agent--exit-reported-p "p" nil nil nil t t))
  (should (romacs-agent--exit-reported-p nil t t t nil nil))
  ;; Each fact alone keeps it from the parent.
  (dolist (facts '((t nil nil t t) (nil t nil t t) (nil nil t t t) (nil nil nil nil t) (nil nil nil t nil)))
    (should-not (apply #'romacs-agent--exit-reported-p "p" facts))))

;;; A session under test

(defun romacs-agent-run-state-tests--call (function &rest fields)
  "Call FUNCTION with a live session of FIELDS, its files and tables its own.
No timer outlives it: one asked for is an error."
  (let* ((dir (make-temp-file "romacs-run-state-" t))
         (session (apply #'romacs-agent--make
                         (append fields (list :id "run-state" :harness 'claude :provider "claude" :dir dir :cwd dir
                                              :state 'idle :caught-up t :options (list :parent "p")))))
         (romacs-agent--sessions (make-hash-table :test #'equal))
         (romacs-agent--summaries (make-hash-table :test #'equal))
         (romacs-agent--resuming (make-hash-table :test #'equal))
         (romacs-agent-tools--woken-seqs (make-hash-table :test #'eq :weakness 'key))
         (romacs-agent--copies (make-hash-table :test #'eq :weakness 'key))
         (romacs-agent-event-functions nil) (romacs-agent-input-functions nil) (romacs-agent-echo-functions nil)
         (romacs-agent--record-before-function nil) (romacs-agent--advance-function nil)
         (romacs-agent--forget-ask-function nil) (romacs-agent--auto-answer-function nil)
         (romacs-agent--settle-function nil) (romacs-agent--held nil) (romacs-agent--write-group nil)
         (romacs-agent-approval-policy 'ask))
    (puthash "run-state" session romacs-agent--sessions)
    (unwind-protect
        (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) (error "A timer was set"))))
          (funcall function session))
      (delete-directory dir t))))

(defconst romacs-agent-run-state-tests--events
  '((input :type input :text "go" :messages ((:kind "parent" :id "m")))
    (steer :type input :text "also" :messages ((:kind "parent" :id "later")))
    (done :type done :text "ok") (abort :type done :error t :interrupted t)
    (exit :type exit :status 1) (run :type run) (resume :type run :resume-turn t)
    (open :type handshake :state (:turn-open t))
    (approval :type approval :request-id "a" :user t :tool "Bash") (answered :type answered :request-id "a")
    (unstarted :type unstarted :text "no host") (rollback :type rolled-back))
  "The events a sequence names.")

(defun romacs-agent-run-state-tests--raise (session name seq)
  "Raise the event NAME in SESSION as its record SEQ."
  (romacs-agent--raise session (append (copy-tree (alist-get name romacs-agent-run-state-tests--events))
                                       (list :seq seq))))

(defun romacs-agent-run-state-tests--facts (session)
  "SESSION's state, whether its turn is cut, its cursors and its ends' seqs."
  (list (romacs-agent-state session) (and (romacs-agent-interrupted session) t)
        (romacs-agent-done-seq session) (romacs-agent-completed-seq session)
        (mapcar #'car (romacs-agent-ends session))))

;;; Sequences

(ert-deftest romacs-agent-run-state-sequences ()
  (pcase-dolist
      (`(,names . ,facts)
       '(((input) running nil 0 0 nil)
         ((input done) idle nil 2 2 (2))
         ((input done exit) ended nil 2 2 (2))
         ;; A cut turn is told once and stays to take up.
         ((input exit) ended t 2 0 (2))
         ((input steer exit) ended t 3 0 (3))
         ((input exit resume) ended t 2 0 (2))
         ((input exit resume done) idle nil 4 4 (4 2))
         ;; The run before left no exit: the next one's note says it was cut.
         ((input run) running t 0 0 nil)
         ((resume) idle t 0 0 nil)
         ((input approval run) starting t 0 0 nil)
         ;; An idle harness that goes ends nothing.  One started again does,
         ;; before its first result too.
         ((run exit) ended nil 0 0 nil)
         ((approval run exit) ended nil 3 0 (3))
         ;; A turn the harness opened by itself.
         ((open) running nil 0 0 nil)
         ((open exit) ended t 2 0 (2))
         ((input done open exit) ended t 4 2 (4 2))
         ((open approval answered) running nil 0 0 nil)
         ((input approval answered) running nil 0 0 nil)
         ((approval answered) idle nil 0 0 nil)
         ((input approval done) idle nil 3 3 (3))
         ;; Approvals end with their run, and an answer to one is late.
         ((input approval exit answered) ended t 3 0 (3))
         ((unstarted) unstarted nil 1 0 (1))
         ((unstarted unstarted) unstarted nil 1 0 (1))
         ((unstarted exit) ended nil 1 0 (1))
         ((input rollback) running nil 0 0 nil)
         ((input exit rollback) ended t 2 0 (2))))
    (ert-info ((format "%s" names))
      (romacs-agent-run-state-tests--call
       (lambda (session)
         (cl-loop for name in names for seq from 1
                  do (romacs-agent-run-state-tests--raise session name seq))
         (should (equal (romacs-agent-run-state-tests--facts session) facts)))))))

(defun romacs-agent-run-state-tests--check (session name seq before ends)
  "Check what holds after event NAME, SESSION's record SEQ.
BEFORE is its state as the event came, ENDS its ends then."
  (let ((state (romacs-agent-state session)) (driver (romacs-agent-driver-state session))
        (seqs (mapcar #'car (romacs-agent-ends session))))
    (pcase name
      ((or 'input 'steer) (should (eq state 'running)))
      ((or 'done 'abort)
       (should (equal (list state (romacs-agent-interrupted session) (romacs-agent-done-seq session)
                            (romacs-agent-completed-seq session))
                      (list 'idle nil seq seq))))
      ('exit (should (eq state 'ended)))
      ((or 'run 'resume) (should-not (eq state 'waiting-approval)))
      ('open (should (eq state (if (eq before 'idle) 'running before))))
      ('approval (should (eq state 'waiting-approval)))
      ('answered (should (if (eq before 'waiting-approval) (memq state '(running idle)) (eq state before))))
      ('unstarted (should (eq state 'unstarted)))
      ('rollback (should (eq state before))))
    (when (memq name '(done abort exit run resume))
      (should-not (plist-get driver :turn-open))
      (should-not (romacs-agent-asks session)))
    (when (eq state 'waiting-approval) (should (romacs-agent-asks session)))
    ;; An idle or never started run that goes has nothing to tell.
    (when (and (eq name 'exit) (memq before '(idle unstarted)))
      (should (eq (romacs-agent-ends session) ends)))
    (should (<= (romacs-agent-completed-seq session) (romacs-agent-done-seq session)))
    (should (or (null seqs) (apply #'> seqs)))))

(ert-deftest romacs-agent-run-state-every-short-sequence-holds ()
  "Every sequence of three events, each checked as it is folded."
  (let ((names (mapcar #'car romacs-agent-run-state-tests--events)))
    (dolist (first names)
      (dolist (second names)
        (dolist (third names)
          (ert-info ((format "%s %s %s" first second third))
            (romacs-agent-run-state-tests--call
             (lambda (session)
               (cl-loop for name in (list first second third) for seq from 1
                        do (let ((before (romacs-agent-state session)) (ends (romacs-agent-ends session)))
                             (romacs-agent-run-state-tests--raise session name seq)
                             (romacs-agent-run-state-tests--check session name seq before ends)))))))))))

(defconst romacs-agent-run-state-tests--lines
  '((claude "{\"type\":\"user\",\"uuid\":\"u1\",\"message\":{\"role\":\"user\",\"content\":\"go\"}}"
            "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":\"all done\"}")
    (codex "{\"id\":\"turn/start:1\",\"method\":\"turn/start\",\"params\":{\"threadId\":\"n\",\"input\":[{\"type\":\"text\",\"text\":\"go\"}]}}"
           "{\"method\":\"turn/completed\",\"params\":{\"threadId\":\"n\",\"turn\":{\"id\":\"t1\",\"status\":\"completed\"}}}")
    (agy "{\"jsonrpc\":\"2.0\",\"id\":\"session/prompt:1\",\"method\":\"session/prompt\",\"params\":{\"sessionId\":\"n\",\"prompt\":[{\"type\":\"text\",\"text\":\"go\"}]}}"
         "{\"jsonrpc\":\"2.0\",\"id\":\"session/prompt:1\",\"result\":{\"stopReason\":\"end_turn\"}}"))
  "Each harness's line that begins a turn and the one that ends it.")

(defun romacs-agent-run-state-tests--record (harness name seq)
  "HARNESS's journal record NAME at SEQ."
  (pcase-let ((`(,prompt ,result) (alist-get harness romacs-agent-run-state-tests--lines)))
    (cl-flet ((parse (line) (json-parse-string line :null-object :null :false-object :false)))
      (pcase name
        ('input (romacs-mcp--object "seq" seq "t" seq "in" (parse prompt)))
        ('done (romacs-mcp--object "seq" seq "t" seq "out" (parse result)))
        ('exit (romacs-mcp--object "seq" seq "t" seq "exit" 1))
        ('run (romacs-mcp--object "seq" seq "t" seq "note" (romacs-mcp--object "type" "run")))
        ('resume (romacs-mcp--object "seq" seq "t" seq "note" (romacs-mcp--object "type" "run" "resumeTurn" t)))))))

(ert-deftest romacs-agent-run-state-records-fold-alike-live-and-replayed ()
  "Each harness's own records leave one state, live, from disk and in a copy."
  (dolist (harness '(claude codex agy))
    (pcase-dolist (`(,names . ,facts)
                   '(((run input done) idle nil 3 3 (3))
                     ((run input exit) ended t 3 0 (3))
                     ((run input exit resume input done) idle nil 6 6 (6 3))
                     ((run input run) running t 0 0 nil)
                     ((run input done exit) ended nil 3 3 (3))))
      (ert-info ((format "%s %s" harness names))
        (let ((records (cl-loop for name in names for seq from 1
                                collect (romacs-agent-run-state-tests--record harness name seq))))
          (dolist (fold (list #'romacs-agent--record #'romacs-agent--record-from-disk))
            (romacs-agent-run-state-tests--call
             (lambda (session)
               (let ((copy (romacs-agent-replay-copy session nil harness)))
                 (dolist (record records)
                   (funcall fold session record)
                   (romacs-agent-replay-record copy record))
                 (should (equal (romacs-agent-run-state-tests--facts session) facts))
                 (should (equal (romacs-agent-run-state-tests--facts copy) facts))))
             :harness harness :provider (symbol-name harness))))))))

(ert-deftest romacs-agent-run-state-sessions-stay-in-their-test ()
  "In a live editor, the sessions made here enter none of its tables."
  (dolist (name '(romacs-agent-run-state-every-short-sequence-holds
                  romacs-agent-run-state-records-fold-alike-live-and-replayed))
    (ert-info ((symbol-name name))
      (let ((noninteractive nil) (mine (romacs-agent--make :id "mine"))
            (romacs-agent-tools--woken-seqs (make-hash-table :test #'eq :weakness 'key))
            (romacs-agent--copies (make-hash-table :test #'eq :weakness 'key)))
        (puthash mine 7 romacs-agent-tools--woken-seqs)
        (puthash mine t romacs-agent--copies)
        (funcall (ert-test-body (ert-get-test name)))
        (should (= (hash-table-count romacs-agent-tools--woken-seqs) 1))
        (should (eql (gethash mine romacs-agent-tools--woken-seqs) 7))
        (should (= (hash-table-count romacs-agent--copies) 1))
        (should (eq (gethash mine romacs-agent--copies) t))))))

;;; What a callback sees in the middle

(ert-deftest romacs-agent-run-state-the-writer-tells-nobody ()
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (let ((romacs-agent-event-functions (list (lambda (&rest _) (error "Told of a bare write")))))
       (puthash "run-state" 'kept romacs-agent--summaries)
       (should (eq (romacs-agent--set-run-state session 'running) 'running))
       (should (eq (romacs-agent-state session) 'running))
       (should (eq (gethash "run-state" romacs-agent--summaries) 'kept))))))

(ert-deftest romacs-agent-run-state-increments-write-no-state ()
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (let ((driver (romacs-agent-driver-state session)) (streamed (romacs-agent-streamed session))
           (tools (romacs-agent-tools session)) (seen 0))
       (let ((romacs-agent-event-functions (list (lambda (told _) (should (eq told session)) (cl-incf seen)))))
         (dolist (type romacs-agent--increments)
           (romacs-agent--raise session (list :type type :id "x" :text "more" :seq 3))))
       (should (= seen 3))
       (should (eq (romacs-agent-state session) 'waiting-approval))
       (should (eq (romacs-agent-driver-state session) driver))
       (should (eq (romacs-agent-streamed session) streamed))
       (should (eq (romacs-agent-tools session) tools))))
   :state 'waiting-approval :driver-state (list :turn-open t)))

(ert-deftest romacs-agent-run-state-a-write-commits-before-it-is-told ()
  (cl-flet ((send (session answering)
              (let* ((told nil)
                     (note (lambda (what)
                             (push (list what (romacs-agent-state session) (romacs-agent-answering session)
                                         (romacs-agent-own-turn session)
                                         (plist-get (romacs-agent-driver-state session) :turn-open))
                                   told)))
                     (romacs-agent-event-functions (list (lambda (_ event) (funcall note (plist-get event :type)))))
                     (romacs-agent-input-functions (list (lambda (&rest _) (funcall note 'input)))))
                (romacs-agent--input-sent session (list :id 7 :own "own") answering)
                (nreverse told))))
    ;; An opening asks no driver whether a turn is parked.
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (should (equal (send session "m") '((changed running "m" "own" sent) (input running "m" "own" sent)))))
     :driver (list :background-waiting (lambda (_) (error "Asked of no turn"))))
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (let ((romacs-agent--write-group (list nil nil 'echoed)))
         (should (equal (send session "m") '((input idle nil nil nil))))))
     :input-seq 1 :done-seq 2 :completed-seq 2)
    ;; A steer keeps the turn's owner and what the harness said of it.
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (should (equal (send session "m") '((input running "first" nil t)))))
     :state 'running :answering "first" :driver-state (list :turn-open t))
    ;; One into a turn parked on background work wakes it, and says so.
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (should (romacs-agent--background-waiting-p session))
       (should (equal (send session "m") '((changed running "first" nil t) (input running "first" nil t))))
       (should-not (romacs-agent--background-waiting-p session)))
     :harness 'agy :provider "agy" :state 'running :answering "first"
     :driver-state (list :turn-open t :waiting-bg t :prompt "p" :bg-tools '("t")))))

(ert-deftest romacs-agent-run-state-an-exit-is-judged-after-its-round-is-kept ()
  "The round's file write lets another turn run: here the harness's result
comes and a new prompt is written.  The exit ends neither turn again."
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (romacs-agent-run-state-tests--raise session 'input 1)
     (let ((waits 0))
       ;; SMELL(test-stub): the file write another turn runs in, at a known moment.
       (cl-letf (((symbol-function 'romacs-agent--keep-round)
                  (lambda (_)
                    (when (= (cl-incf waits) 1)
                      (romacs-agent-run-state-tests--raise session 'done 2)
                      (romacs-agent--input-sent session (list :id 2) nil)))))
         (romacs-agent-run-state-tests--raise session 'exit 3))
       (should (= waits 2)))
     (should (equal (romacs-agent-run-state-tests--facts session) '(ended t 2 2 (2))))
     (should-not (romacs-agent-failed session)))))

(ert-deftest romacs-agent-run-state-an-exit-reads-its-facts-in-order ()
  ;; What the reset forgets is read before it: that the harness opened a turn.
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (romacs-agent-run-state-tests--raise session 'exit 4)
     (should (equal (romacs-agent-run-state-tests--facts session) '(ended t 4 3 (4))))
     (should (eq (romacs-agent-handover session) 'cut)))
   :state 'running :input-seq 2 :done-seq 3 :completed-seq 3 :driver-state (list :turn-open t))
  ;; Whether the parent is told is read once the approvals are forgotten.
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (puthash "a" t (romacs-agent-approvals session))
     (let ((romacs-agent--forget-ask-function
            (lambda (owner _)
              (should (romacs-agent-interrupted owner))
              (should-not (plist-get (romacs-agent-driver-state owner) :turn-open))
              (setf (romacs-agent-cancelled owner) t))))
       (romacs-agent-run-state-tests--raise session 'exit 2))
     (should (equal (romacs-agent-run-state-tests--facts session) '(ended t 0 0 nil))))
   :state 'waiting-approval :input-seq 1)
  ;; The stop marker is read last: a reap while the end is noted counts.
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (let ((note (symbol-function 'romacs-agent--note-end)) (state nil))
       ;; SMELL(test-stub): the last step before the marker is read has no hook.
       (cl-letf (((symbol-function 'romacs-agent--note-end)
                  (lambda (owner &rest told)
                    (setq state (romacs-agent-state owner))
                    (apply note owner told)
                    (romacs-agent--set-stopped owner 'reaped))))
         (romacs-agent-run-state-tests--raise session 'exit 2))
       (should (eq state 'running))
       (should (equal (romacs-agent-run-state-tests--facts session) '(idle t 2 0 (2))))))
   :state 'running :input-seq 1))

(ert-deftest romacs-agent-run-state-a-new-run-retires-approvals-first ()
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (puthash "a" t (romacs-agent-approvals session))
     (let* ((seen nil)
            (romacs-agent--forget-ask-function
             (lambda (owner _)
               (push (list (romacs-agent-state owner) (and (romacs-agent-interrupted owner) t) (romacs-agent-handover owner)) seen))))
       (romacs-agent-run-state-tests--raise session 'run 2)
       (should (equal seen '((waiting-approval t cut)))))
     (should (zerop (hash-table-count (romacs-agent-approvals session))))
     (should (eq (romacs-agent-state session) 'starting)))
   :state 'waiting-approval :input-seq 1))

(ert-deftest romacs-agent-run-state-a-failed-launch-is-told-once ()
  (cl-flet ((fail (session text seq) (romacs-agent--raise session (list :type 'unstarted :text text :seq seq))))
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (fail session "deadline" 1)
       (fail session "no host" 2)
       (should (equal (mapcar (lambda (end) (take 3 end)) (romacs-agent-ends session)) '((1 "no host" t))))
       (should (equal (romacs-agent-reply session) "no host")))
     :state 'starting)
    ;; Replayed, each is its own launch's.
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (fail session "first" 1)
       (fail session "second" 2)
       (should (equal (mapcar #'cadr (romacs-agent-ends session)) '("second" "first"))))
     :state 'starting :caught-up nil)))

(ert-deftest romacs-agent-run-state-a-mode-is-told-of-the-new-state ()
  "A harness's mode changes the options, which is told inside its event."
  (cl-flet ((told (session event)
              (let* ((seen nil)
                     (romacs-agent-event-functions
                      (list (lambda (owner event)
                              (push (list (plist-get event :type) (romacs-agent-state owner)
                                          (and (plist-get (romacs-agent-options owner) :plan) t))
                                    seen)))))
                (romacs-agent--raise session event)
                (nreverse seen))))
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (should (equal (told session '(:type session :harness-session "n" :permission-mode "plan" :turn-open t))
                      '((changed running t) (session running t)))))
     :harness-session "n" :driver-state (list :spoken t))
    (romacs-agent-run-state-tests--call
     (lambda (session)
       (should (equal (told session '(:type plan-refused)) '((changed running nil) (plan-refused running nil)))))
     :state 'running :options (list :parent "p" :plan t))))

(ert-deftest romacs-agent-run-state-a-resume-writes-in-order ()
  "The brief is made of the old run, then the state, then the driver's reset,
and the startup flag last.  Views are told once all of it stands."
  (romacs-agent-run-state-tests--call
   (lambda (session)
     (let ((seen nil))
       (cl-labels ((note (what)
                     (push (list what (romacs-agent-state session) (and (plist-get (romacs-agent-brief session) :cut) t)
                                 (plist-get (romacs-agent-driver-state session) :for-message)
                                 (romacs-agent-startup-pending session))
                           seen))
                   (noting (what function) (lambda (&rest args) (note what) (apply function args))))
         ;; SMELL(test-stub): it looks for the installed host.
         (cl-letf (((symbol-function 'romacs-agent--check-resume) #'ignore)
                   ;; SMELL(test-stub): no harness runs here.
                   ((symbol-function 'romacs-agent--launch-attempt) #'ignore)
                   ;; SMELL(test-stub): the real one, noting what is written as it is asked.
                   ((symbol-function 'romacs-agent--resume-brief)
                    (noting 'brief (symbol-function 'romacs-agent--resume-brief)))
                   ;; SMELL(test-stub): the real one, noting what is written as it is asked.
                   ((symbol-function 'romacs-agent--driver-anew)
                    (noting 'driver (symbol-function 'romacs-agent--driver-anew)))
                   (romacs-agent-event-functions (list (lambda (_ event) (note (plist-get event :type))))))
           (romacs-agent--resume-now session t)))
       (should (equal (nreverse seen)
                      '((brief detached nil nil t) (driver starting t nil t) (changed starting t t nil))))
       (should (romacs-agent-interrupted session))))
   :state 'detached :input-seq 3 :startup-pending t :driver-state (list :turn-open t)))

(ert-deftest romacs-agent-run-state-no-supervisor-reads-only-what-it-needs ()
  (pcase-dolist (`(,state ,per-turn ,stopped ,recorded ,after . ,read)
                 '((ended nil t t nil) (idle t t t nil)
                   (running nil t t ended stopped) (idle nil nil t detached stopped recorded)
                   (running t nil nil detached stopped) (starting nil nil nil unstarted stopped recorded)))
    (ert-info ((format "%s per-turn %s stopped %s recorded %s" state per-turn stopped recorded))
      (romacs-agent-run-state-tests--call
       (lambda (session)
         (let ((asked nil))
           (when stopped (romacs-agent--set-stopped session t))
           ;; SMELL(test-stub): which files are read is what is asked here.
           (cl-letf (((symbol-function 'romacs-agent-stopped) (lambda (_) (push 'stopped asked) stopped))
                     ;; SMELL(test-stub): the same.
                     ((symbol-function 'romacs-agent--recorded-p) (lambda (_) (push 'recorded asked) recorded)))
             (should (eq (romacs-agent--unsupervised-state session) after)))
           (should (equal (nreverse asked) read))))
       :state state :driver (list :lifetime (if per-turn 'per-turn 'persistent))))))

(provide 'romacs-agent-run-state-tests)
;;; romacs-agent-run-state-tests.el ends here
