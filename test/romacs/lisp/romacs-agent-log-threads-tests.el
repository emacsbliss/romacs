;;; romacs-agent-log-threads-tests.el --- The threads of a chat's round -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)

;; Import the chat fixture without selecting the other file's tests.
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (cl-letf (((symbol-function 'ert-set-test) #'ignore))
    (require 'romacs-agent-log-tests))
  (require 'romacs-agent-test-activity))
(require 'romacs-agent-menu)

(defun romacs-agent-log-threads-tests--row (id key &rest fields)
  "The row of thread ID in state KEY, with FIELDS."
  (append (list :id id :title id :key key) fields))

(defun romacs-agent-log-threads-tests--ended (id at &optional failed)
  "The row of thread ID, settled since it ended AT, FAILED or not."
  (romacs-agent-log-threads-tests--row id 'settled :inactive (if failed 'failed 'completed) :ended at))

(defun romacs-agent-log-threads-tests--lines (rows since &optional width)
  "What a chat whose round began SINCE says of thread ROWS, WIDTH columns wide."
  (let ((romacs-agent-log-activity--width (or width 80)))
    (mapcar (lambda (line) (string-join (split-string line) " "))
            (split-string (substring-no-properties (romacs-agent-test-activity-lines rows 80 since)) "\n" t))))

(ert-deftest romacs-agent-log-threads-count-the-round ()
  (cl-letf (((symbol-function 'romacs-working-mark) (lambda (&rest _) "~")))
    (cl-flet ((lines #'romacs-agent-log-threads-tests--lines) (ended #'romacs-agent-log-threads-tests--ended))
      (let ((open (mapcar (lambda (i) (romacs-agent-log-threads-tests--row (format "t%d" i) 'working :started (- 100 i) :time i))
                          (number-sequence 1 9)))
            (asks (romacs-agent-log-threads-tests--row "last" 'question :started 200 :time 1))
            (failed (list (append (ended "late" 61 t) '(:started 300)) (append (ended "broke" 62 t) '(:started 250))))
            (rest (list (ended "done" 60) (ended "before" 49 t)
                        ;; An old record that does not say when.
                        (ended "unknown" nil t))))
        ;; The one that asks, those that failed, then the others, each as they
        ;; started; what is done and what has no room is counted.
        (should (equal (lines (append open failed (list asks) rest) 50)
                       (append '("Threads 13 ▾" "◆ last Asks you" "✗ broke Failed" "✗ late Failed")
                               (mapcar (lambda (i) (format "~ t%d" i)) (number-sequence 9 5 -1))
                               '("5 more: 4 working, 1 done ▾"))))
        (should (equal (last (lines open 50)) '("1 more working ▾")))
        (should (equal (last (lines open 50 20)) '("1 more working")))
        ;; One that waits for something is not at work; none is said to be.
        (should (equal (last (lines (append (mapcar (lambda (row) (plist-put (copy-sequence row) :key 'limited)) open) rest) 50))
                       '("2 more: 1 held up, 1 done ▾")))
        ;; What has not ended can stand before what failed.
        (should (equal (lines (list asks (car failed) (car rest)) 50)
                       '("Threads 3 ▾" "◆ last Asks you" "✗ late Failed" "1 more done ▾")))
        ;; None that needs the user is only counted: the failed say so there.
        (should (equal (last (lines (append failed (mapcar (lambda (row) (plist-put (copy-sequence row) :key 'approval)) (append open (list asks)))) 50) 2)
                       '("◆ last Needs approval" "2 more failed ▾")))
        ;; All ended, those that failed stay until the user writes again.
        (should (equal (lines (append failed rest) 50) '("Threads 3 ▾ 1 done" "✗ broke Failed" "✗ late Failed")))
        (should (equal (lines failed 50) '("Threads 2 ▾" "✗ broke Failed" "✗ late Failed")))
        (let ((head (romacs-agent-log-threads-head (romacs-agent-log-threads-of failed 50) 18)))
          (should (string-search "▾" head))
          (should (equal (get-text-property (- (length head) 2) 'display head)
                         '(space :align-to right :rule hairline))))
        (should (equal (lines rest 50) '("Threads 1 ▾ all done")))
        (should (equal (lines rest 50 28) '("Threads 1 ▾ all done")))
        (should (equal (lines rest 50 27) '("Threads 1 all done")))
        (should (equal (lines rest 50 26) '("Threads 1 all done")))
        (should-not (lines (append failed rest) 63))
        ;; One that ended says a new title: only its own line, if any, does.
        (let ((threads (romacs-agent-log-threads-of (append failed rest) 50)))
          (dolist (old (list (car failed) (car rest)))
            (should-not (romacs-agent-log-threads-change threads old (plist-put (copy-sequence old) :title "new")))))
        ;; No one knows when the round began: what goes on is known all the same.
        (should (equal (lines (append failed (list asks)) nil) '("Threads 1 ▾" "◆ last Asks you")))))))

(ert-deftest romacs-agent-log-threads-keep-what-is-settled-or-at-its-limit ()
  (cl-letf (((symbol-function 'romacs-working-mark) (lambda (&rest _) "~"))
            ((symbol-function 'float-time) (lambda (&optional of) (or of 1000.0))))
    (let ((child (romacs-agent--make :id "x" :title "x" :state 'running :input-seq 3 :settled-seq 3 :options '(:parent "L"))))
      (should (equal (romacs-agent-log-threads-tests--lines (list (romacs-agent-ui--child-row child)) nil)
                     '("Threads 1 ▾" "~ x")))
      (setf (romacs-agent-state child) 'idle (romacs-agent-settled-seq child) nil)
      (dolist (case `((nil "Limit") (900.0 "Limit") (4600.0 ,(format-time-string "Limit until %H:%M" 4600.0))
                      (900000.0 ,(format-time-string "Limit until %b %-d" 900000.0))))
        (setf (romacs-agent-limited child) (list :text "limit" :resets (car case)))
        (let ((row (romacs-agent-ui--child-row child)))
          (should (equal (romacs-agent-log-threads-tests--lines (list row) nil 80) (list "Threads 1 ▾" (concat "○ x " (cadr case)))))
          ;; Short of room, it says that much.
          (should (equal (romacs-agent-log-threads-tests--lines (list row) nil 20) '("Threads 1 ▾" "○ x Limit"))))))))

(ert-deftest romacs-agent-log-threads-end-their-line-in-its-state ()
  "Every state ends at the edge and a title has the room before it, all of
it while the thread works, which its mark alone says."
  (pcase-dolist (`(,width ,working ,quiet ,asks ,limited) '((80 35 35 35 35) (41 35 30 21 30) (38 35 27 18 27) (24 21 13 8 13)))
    (dolist (state '(working quiet approval limited))
      (cl-letf* (((symbol-function 'romacs-working-mark-silent-p) (lambda (_) (eq state 'quiet)))
                 (row (romacs-agent-log-threads-tests--row (make-string 35 ?t) (if (eq state 'quiet) 'working state)
                                                           :resets (+ (float-time) 60)))
                 (line (romacs-agent-log-threads-line row "~~" width))
                 (stop (next-single-property-change 4 'display line))
                 (words (string-trim-right (substring-no-properties line (if stop (1+ stop) (length line))))))
        (should (= (string-width (substring line 3 (or stop (1- (length line)))))
                   (pcase state ('working working) ('quiet quiet) ('approval asks) (_ limited))))
        (if (eq state 'working) (should-not stop)
          (should (equal (get-text-property stop 'display line) `(space :align-to (- right ,(string-width words)))))
          (when (> width 24)
            (should (string-prefix-p (pcase state ('quiet "Quiet") ('approval "Needs approval") (_ (if (= width 80) "Limit until" "Limit")))
                                     words))))))))

(ert-deftest romacs-agent-log-threads-cut-close-to-the-last-word ()
  "No gap before the dots in a clipped title or progress message."
  (let ((truncate-string-ellipsis "..."))
    (dolist (words '("Check now before" "Check now\tbefore" "Check now   before"))
      (let ((row (romacs-agent-log-threads-row "~~" words "Reading it again" 13 32)))
        (should (equal row "~~ Check now... Reading it...\n"))))))

(ert-deftest romacs-agent-log-threads-give-room-only-to-finish-a-short-state ()
  "Keep eight title columns when the state fits or would still be clipped."
  (let ((truncate-string-ellipsis "..."))
    (pcase-dolist (`(,width ,state ,kept ,line)
                   '((22 "Asks you" 8 "Check... Asks you")
                     (20 "Asks you" 8 "Chec... Asks you")
                     (18 "Asks you" 8 "Check... As...")
                     (27 "Reading it again" 15 "Check... Reading it...")))
      (should (equal (romacs-agent-log-threads-row "~~" "Check now before" state kept width)
                     (concat "~~ " line "\n"))))))

(ert-deftest romacs-agent-log-threads-colour-only-what-needs-the-user-or-failed ()
  (dolist (key '(working approval question watching waiting queued limited ended))
    (let* ((row (romacs-agent-log-threads-tests--row "title" key :harness 'codex :model "gpt-6.3-astra" :resets 1.0
                                                     :inactive (if (eq key 'ended) 'failed 'idle)))
           (line (romacs-agent-log-threads-line row nil 120)) (at 0) (coloured nil))
      (while at
        (let ((face (get-text-property at 'face line)))
          (when (memq face '(romacs-agent-approval romacs-agent-error))
            (push (cons face (substring-no-properties line at (next-single-property-change at 'face line (length line)))) coloured)))
        (setq at (next-single-property-change at 'face line)))
      (should (equal (nreverse coloured)
                     (pcase key
                       ((or 'approval 'question)
                        `((romacs-agent-approval . ,(romacs-agent-glyph 'chip-you)) (romacs-agent-approval . ,(romacs-agent-log-threads-label row))))
                       ('ended `((romacs-agent-error . ,(romacs-agent-glyph 'failure)) (romacs-agent-error . "Failed")))))))))

(ert-deftest romacs-agent-log-threads-count-in-colour-only-those-that-failed ()
  "The count of those without a row fits a narrow window."
  (let* ((rows (append (mapcar (lambda (i) (romacs-agent-log-threads-tests--row (format "t%d" i) 'question :started i)) (number-sequence 1 9))
                       (list (romacs-agent-log-threads-tests--ended "broke" 60 t) (romacs-agent-log-threads-tests--ended "done" 61))))
         (threads (romacs-agent-log-threads-of rows 50)))
    (pcase-dolist (`(,width ,text) `((80 "2 more: 1 failed, 1 done ▾")
                                    (27 "2 more: 1 failed, 1 done")
                                    (16 ,(concat "2 more: 1 fa" (truncate-string-ellipsis)))))
      (let ((line (romacs-agent-log-threads-more threads width)))
        (should (equal (string-trim (substring-no-properties line)) text))
        (should (equal (seq-filter (lambda (at) (memq 'romacs-agent-error (ensure-list (get-text-property at 'face line))))
                                   (number-sequence 0 (1- (length line))))
                       (let ((at (string-search "1 fa" line)))
                         (number-sequence at (+ at (if (= width 16) (length "1 fa") (length "1 failed")) -1)))))))))

(ert-deftest romacs-agent-log-threads-open-from-their-counts ()
  "RET where threads are counted offers the round's, in the chat's order,
until the user writes again; the menu's digits have that order too."
  (romacs-agent-log-tests--with
    (ignore #'draw)
    (let ((romacs-agent--sessions (make-hash-table :test #'equal))
          (romacs-agent--children (make-hash-table :test #'equal))
          (offered nil))
      (puthash "L" session romacs-agent--sessions)
      (setq-local romacs-agent-log--session-id "L")
      (setf (romacs-agent-round-at session) 50.0)
      (dolist (spec '(("early" idle 10.0 20.0) ("ended" idle 11.0 60.0) ("second" running 30.0) ("first" running 12.0) ("asks" waiting-approval 40.0)
                      ("broke" idle 13.0 61.0 t)))
        (pcase-let* ((`(,id ,state ,created ,ended ,failed) spec)
                     (child (romacs-agent--make :id id :title id :state state :created created :ended-at ended :done-seq (if ended 1 0) :failed failed
                                                :input-seq 1 :dir temporary-file-directory :options '(:parent "L") :last-time created)))
          (puthash id child romacs-agent--sessions)
          (romacs-agent--index child)))
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (cl-flet ((show () (romacs-agent-ui--summarize-children session) (romacs-agent-log--activity-refresh))
                  (open-at (words)
                    (goto-char (point-min))
                    (when (search-forward words nil t)
                      (cl-letf (((symbol-function 'romacs-agent--read-ordered)
                                 (lambda (_prompt lines &rest _) (setq offered lines) (car lines)))
                                ((symbol-function 'romacs-agent-show) (lambda (shown &rest _) (romacs-agent-id shown))))
                        (call-interactively (key-binding (kbd "RET"))))))
                  (titles () (mapcar (lambda (line) (nth 1 (split-string line))) offered)))
          (show)
          (should (equal (romacs-agent-menu--workers) '("asks" "broke" "first" "second")))
          (pcase-dolist (`(,line ,key) '(("Threads  5" Threads) ("1 more done" more)))
            (setq offered nil)
            (open-at line)
            (let ((look (cdr (nth 2 (romacs-agent-log-activity--row-at-point t)))))
              (should (eq (plist-get look :id) key))
              (should (eq (plist-get look :edge) (eq key 'more)))
              (when (eq key 'Threads)
                (should (eq (plist-get look :face) 'romacs-layer-selection)))
              (should (= (car (plist-get look :bleed)) (- (romacs-ui-space 'xs)))))
            (should-not (romacs-agent-log-activity--at-point))
            (should (equal (titles) '("asks" "broke" "first" "second" "ended"))))
          ;; One is cancelled at its work, as its parent does.
          (let ((child (gethash "second" romacs-agent--sessions)))
            (setf (romacs-agent-cancelled child) t)
            (romacs-agent--raise child (list :type 'status :text "cancelled" :time 65.0))
            (cl-letf (((symbol-function 'romacs-agent--stop-harness) #'ignore) ((symbol-function 'romacs-agent--set-stopped) #'ignore)
                      ((symbol-function 'romacs-agent--revoke) #'ignore))
              (romacs-agent-stop child)))
          (show)
          (should (string-match-p "2 more done" (buffer-substring (pos-bol) (pos-eol))))
          (setq offered nil)
          (open-at "2 more done")
          (should (equal (titles) '("asks" "broke" "first" "second" "ended")))
          (remhash "broke" romacs-agent--sessions)
          (dolist (id '("first" "asks"))
            (let ((child (gethash id romacs-agent--sessions)))
              (setf (romacs-agent-state child) 'idle (romacs-agent-done-seq child) 1 (romacs-agent-ended-at child) 70.0)))
          (romacs-agent-log-fit-to 26)
          (show)
          (setq offered nil)
          (open-at "all done")
          (should-not (string-search "▾" (buffer-substring (pos-bol) (pos-eol))))
          (let ((look (cdr (nth 2 (romacs-agent-log-activity--row-at-point t)))))
            (should-not (plist-get look :edge))
            (should (eq (plist-get look :face) 'romacs-layer-selection))
            (should (= (car (plist-get look :bleed)) 0)))
          (should (equal (sort (titles) #'string<) '("asks" "ended" "first" "second")))
          ;; Its user wrote again.
          (setf (romacs-agent-round-at session) 80.0)
          (romacs-agent-log--activity-refresh)
          (should-not (romacs-agent-log-activity-bounds)))))))

(provide 'romacs-agent-log-threads-tests)
;;; romacs-agent-log-threads-tests.el ends here
