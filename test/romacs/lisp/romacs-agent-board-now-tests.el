;;; romacs-agent-board-now-tests.el --- What the board says goes on  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'romacs-agent-test-state)
(require 'romacs-agent-board)
(require 'romacs-agent-board-tests)

(defun romacs-agent-board-now-tests--input (&rest pairs)
  (let ((table (make-hash-table :test #'equal)))
    (cl-loop for (key value) on pairs by #'cddr do (puthash key value table))
    table))

(defun romacs-agent-board-now-tests--calls (&rest events)
  "What is kept of the calls after EVENTS, each (STATE ID &optional PARENT) or a type."
  (cl-reduce #'romacs-agent-now--after
             (mapcar (lambda (event)
                       (if (symbolp event) (list :type event)
                         (pcase-let ((`(,state ,id ,parent) event))
                           (list :type 'tool :state state :id id :name id :parent parent))))
                     events)
             :initial-value nil))

;; Defects: a call that ended still said to run; of two calls at once, the
;; one still running lost as the other ends; a subagent's taken for the
;; session's own; the last turn's shown in the next.
(ert-deftest romacs-agent-now-tells-open-calls-from-ended ()
  (cl-flet ((now (&rest events)
              (let ((calls (apply #'romacs-agent-board-now-tests--calls events)))
                (cons (mapcar #'car (car calls)) (cadr calls)))))
    (should (equal (now '(started "a")) '(("a"))))
    (should (equal (now '(started "a") '(completed "a")) '(nil . completed)))
    (should (equal (now '(started "a") '(failed "a")) '(nil . failed)))
    (should (equal (now '(started "a") '(started "b") '(completed "b")) '(("a") . completed)))
    (should (equal (now '(started "a") '(started "b" "a")) '(("a"))))
    (dolist (over '(done exit run)) (should (equal (now '(started "a") over) '(nil))))))

;; Defect: a failed call says why no more, or its reason stays over the next call.
(ert-deftest romacs-agent-now-keeps-why-a-call-failed ()
  (cl-flet ((after (calls state id &optional output)
              (romacs-agent-now--after calls (list :type 'tool :state state :id id :name "Bash" :output output))))
    (let ((session (list 'session)) (failed (after (after nil 'started "a") 'failed "a" "ran 14\nleft 2, right 3\n\n")))
      (cl-letf (((gethash session romacs-agent-now--calls) failed))
        (should (equal (cddr (romacs-agent-now session)) "left 2, right 3"))
        (puthash session (after failed 'started "b") romacs-agent-now--calls)
        (should-not (cddr (romacs-agent-now session)))
        (puthash session (after (after failed 'started "b") 'completed "b" "fine") romacs-agent-now--calls)
        (should-not (cddr (romacs-agent-now session)))))))

;; Defect: a harness's way to give a call its input leaves only the tool's name.
(ert-deftest romacs-agent-now-says-a-call-in-words ()
  (cl-loop for (name input words) in
           `(("Read" ("file_path" "/w/lisp/ui/list.el") "Read list.el")
             ("Read" ("file_path" "/home/u/.claude/skills/tidy/SKILL.md") "Read skill tidy")
             ("Edit" ("changes" ,(vector (romacs-agent-board-now-tests--input "path" "/w/a.el")
                                         (romacs-agent-board-now-tests--input "path" "/w/b.el")))
              "Edit a.el +1")
             ("Bash" ("read_paths" ["/w/a.el"]) "Read a.el")
             ("Bash" ("command" "cargo test") "cargo test")
             ("Grep" ("pattern" "defun" "path" "/w/") "Search defun")
             ("Read" ("file_path" "/w/two\nlines.el") "Read two")
             ("imageView" ("file_path" "/w/shot.png") "Read shot.png")
             ("mcp__romacs__romacs_wait_idle" ("instance" "1:2") "wait idle"))
           do (should (equal (romacs-agent-now-brief name (apply #'romacs-agent-board-now-tests--input input)) words)))
  (should (equal (romacs-agent-now-brief "Read" nil) "Read")))

;; Defect: a long call cut together with the mark that it is over reads as running.
(ert-deftest romacs-agent-board-keeps-the-mark-of-an-ended-call ()
  (let ((text (romacs-agent-board--call-text (list 'failed (make-string 90 ?x)) 20)))
    (should (string-suffix-p "✗" text))
    (should (<= (string-width text) 20))))

;; Defect: a card whose text lies under the drawer, or off the frame, where there is no room.
(ert-deftest romacs-agent-board-card-stays-beside-its-drawer ()
  (let ((root '(1400 880 10 25)))
    (pcase-let ((`(,left ,top ,columns ,lines) (romacs-agent-board-card--place root '(left 6 40 590) 12)))
      (should (> (+ left 12) 590 left))
      (should (= top 40))
      (should (<= (+ left 24 (* 10 columns)) 1400))
      (should (<= (+ top 24 (* 25 lines)) 880)))
    (pcase-let ((`(,left ,_ ,columns ,_) (romacs-agent-board-card--place root '(right 810 40 1394) 12)))
      (should (>= left 0))
      (should (< (+ left 12 (* 10 columns)) 810 (+ left 24 (* 10 columns)))))
    (should-not (romacs-agent-board-card--place '(900 880 10 25) '(left 6 40 590) 12))
    (should-not (romacs-agent-board-card--place '(1400 150 10 25) '(left 6 40 590) 12))))

;; Defects: the last of seven workers cut in half, since the air between two
;; is painted higher than it was counted; a card measured again at each tick.
(ert-deftest romacs-agent-board-card-is-as-high-as-it-is-painted ()
  (let ((buffer (get-buffer-create romacs-agent-board-card--buffer)) (measured 0) shown)
    (cl-letf (((symbol-function 'make-frame) #'romacs--create-frame)
              ((symbol-function 'romacs-agent-board-card--beside-drawer-p) #'always)
              ((symbol-function 'romacs-popup-show) (lambda (&rest args) (setq shown (plist-get (cddr args) :lines))))
              ((symbol-function 'romacs-agent-board-workers)
               (lambda (_) (cl-loop for i from 1 to 7 collect (list :key 'working :subagent t :title (format "Worker %d" i)))))
              ;; A line of 25 pixels is 34 high with the air's space in it.
              ((symbol-function 'buffer-text-pixel-size)
               (lambda (buffer &rest _)
                 (cl-incf measured)
                 (with-current-buffer buffer
                   (let ((tall (cl-count 'romacs-ui-row-tall (number-sequence (point-min) (1- (point-max)))
                                         :key (lambda (at) (get-text-property at 'face)))))
                     (cons 30 (+ (count-lines (point-min) (point-max)) (* tall 0.36))))))))
      (unwind-protect
          (cl-flet ((lines (text room) (setq shown nil) (romacs-agent-board-card--draw text (list 600 40 50 room)) shown))
            (let ((workers (romacs-agent-board-card--workers nil 48 40)))
              (should (= (lines workers 40) 18))
              ;; As it was, it is neither measured nor shown again.
              (should-not (lines workers 40))
              (should (= measured 1))
              (should (= (lines workers 12) 12))
              (should (= (lines "one line" 40) romacs-agent-board-card--rest-lines))))
        (kill-buffer buffer)))))

;; Defects: a request of a megabyte wrapped whole at each key and tick; one
;; cut there with no sign that more follows.
(ert-deftest romacs-agent-board-card-reads-no-more-than-it-shows ()
  (let ((wrapped 0) (fill (symbol-function 'string-fill)))
    (cl-letf (((symbol-function 'string-fill)
               (lambda (text width) (cl-incf wrapped (length text)) (funcall fill text width))))
      (let ((lines (split-string (romacs-agent-board-card--lines (string-join (make-list 40000 "git add a file") "\n") 40 6) "\n")))
        (should (= (length lines) 6))
        (should (string-suffix-p "…" (car (last lines))))
        (should (< wrapped 2000))))
    (should (equal (romacs-agent-board-card--lines "\n one\n\n\n\ntwo \n" 40 6) "one\n\ntwo"))))

;; Defect: a refresh that fails breaks each key on the board, or comes back each second.
(ert-deftest romacs-agent-board-card-goes-when-it-cannot-be-drawn ()
  (let ((romacs-agent-board-card--timer nil) (inhibit-message t))
    (cl-letf (((symbol-function 'romacs-agent-board-card--row) (lambda () (error "No such file"))))
      (romacs-agent-board-card--at 60 1)
      (romacs-agent-board-card--update)
      (should-not romacs-agent-board-card--timer))))

;; Defect: a thread just approved, still held in Needs you, says no more what it does.
(ert-deftest romacs-agent-board-says-what-a-held-thread-does ()
  (romacs-agent-board-tests--with
    (mk "p" "Parent" 'running 10 :activity "Bash")
    (romacs-agent-board-tests--board
      (romacs-list-goto "p")
      (let ((row (plist-put (copy-sequence (romacs-list-row)) :section 'needs)))
        (should (string-match-p "claude Bash" (romacs-agent-board--thread-line row 60)))))))

;; Defect: the text kept of a thread at rest names its project as it was
;; before a second one of that name came.
(ert-deftest romacs-agent-board-card-follows-its-project-name ()
  (let ((romacs-agent-board-card--made nil) (summary (list 'same)))
    (cl-letf (((symbol-function 'romacs-agent-board-active-p) #'ignore)
              ((symbol-function 'romacs-agent-board-card-text) (lambda (row &rest _) (plist-get row :project))))
      (cl-flet ((page (project) (romacs-agent-board-card--page (list :summary summary :key 'done :project project) '(0 0 40 20))))
        (should (string-suffix-p "app" (page "app")))
        (should (string-suffix-p "work/app" (page "work/app")))))))

(provide 'romacs-agent-board-now-tests)
;;; romacs-agent-board-now-tests.el ends here
