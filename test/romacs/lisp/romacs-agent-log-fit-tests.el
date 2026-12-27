;;; romacs-agent-log-fit-tests.el --- What a chat cuts to its windows' width -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(require 'cl-lib)
(require 'romacs-mcp)

(let ((romacs-mcp-call-function romacs-mcp-call-function)
      (romacs-mcp-tools (copy-alist romacs-mcp-tools)))
  (require 'romacs-agent)
  (require 'romacs-agent-log))

(require 'romacs-agent-log-test-page)

(defmacro romacs-agent-log-fit-tests--with (columns &rest body)
  "BODY in a chat whose windows leave COLUMNS (a variable `width' BODY may
set), `draw' drawing an event and `seen' giving the transcript's lines as
they show."
  (declare (indent 1))
  `(let ((width ,columns)
         (session (romacs-agent--make :id "F" :harness 'claude :state 'running
                                      :tools (make-hash-table :test #'equal)
                                      :streamed (make-hash-table :test #'equal))))
     (with-temp-buffer
       (romacs-agent-log-mode)
       (setq romacs-agent-log--session session
             romacs-agent-log--end (point-min-marker)
             romacs-agent-log--input (point-min-marker))
       (set-marker-insertion-type romacs-agent-log--end t)
       (cl-letf (((symbol-function 'window-max-chars-per-line) (lambda (&rest _) width)))
         (save-window-excursion
           (set-window-buffer (selected-window) (current-buffer))
           (cl-flet ((draw (&rest event) (romacs-agent-log-draw session event))
                     (seen () (romacs-agent-log-fit-tests--seen)))
             (ignore #'draw #'seen)
             ,@body))))))

(defun romacs-agent-log-fit-tests--seen ()
  "The lines of the current chat's transcript as they show."
  (let ((at (point-min)) (text ""))
    (while (< at romacs-agent-log--end)
      (let ((next (min romacs-agent-log--end (next-char-property-change at)))
            (hidden (invisible-p at)) (shown (get-text-property at 'display)))
        (setq text (concat text (cond (hidden (if (or (eq hidden t) (string-suffix-p "…" text)) "" "…"))
                                      ((stringp shown) shown)
                                      (t (buffer-substring-no-properties at next))))
              at next)))
    (split-string text "\n" t)))

(defun romacs-agent-log-fit-tests--input (command)
  (let ((input (make-hash-table :test #'equal)))
    (puthash "command" command input)
    input))

(defun romacs-agent-log-fit-tests--calls (draw)
  "Have DRAW draw a long command, one inside a subagent, and a failed one."
  (funcall draw :type 'tool :state 'started :name "Bash" :id "a"
           :input (romacs-agent-log-fit-tests--input (concat "cat " (make-string 600 ?界))))
  (funcall draw :type 'tool :state 'completed :output "one\ntwo" :id "a")
  (funcall draw :type 'tool :state 'started :name "Agent" :id "p")
  (funcall draw :type 'tool :state 'started :name "Bash" :parent "p" :id "b"
           :input (romacs-agent-log-fit-tests--input (concat "cat " (make-string 80 ?a))))
  (funcall draw :type 'tool :state 'completed :id "b" :parent "p" :output "ok")
  (funcall draw :type 'tool :state 'started :name "Bash" :id "c"
           :input (romacs-agent-log-fit-tests--input (concat "ls " (make-string 90 ?b))))
  (funcall draw :type 'tool :state 'failed :id "c" :output "no"))

;; Defect: a row drawn before its window's width was known, or for a wider
;; one, wrapped and left its outcome alone on the next line.
(ert-deftest romacs-agent-log-fit-a-tool-row-is-one-line-at-any-width ()
  (romacs-agent-log-fit-tests--with 42
    (romacs-agent-log-fit-tests--calls #'draw)
    (romacs-agent-log-test-unfold)
    (cl-flet ((rows () (cl-remove-if-not (lambda (line) (string-match-p "cat\\|ls b" line)) (seen))))
      (let ((drawn (rows)) (whole (buffer-substring-no-properties (point-min) romacs-agent-log--end)))
        (should (= (length drawn) 3))
        (should (string-suffix-p "… · 2 lines" (nth 0 drawn)))
        (should (string-suffix-p "… · ok" (nth 1 drawn)))
        (dolist (columns '(30 200 42))
          (setq width columns)
          (romacs-agent-log-fit)
          (should (< (- columns 4) (string-width (car (rows)))))
          (dolist (row (rows)) (should (< (string-width row) columns))))
        (should (equal (rows) drawn))
        ;; All of it is there to search and to open.
        (should (equal (buffer-substring-no-properties (point-min) romacs-agent-log--end) whole))
        (should (string-search (make-string 80 ?a) whole))))))

;; Defect: an item pasted in another buffer still hung there.
(ert-deftest romacs-agent-log-an-item-is-copied-without-its-hang ()
  (romacs-agent-log-fit-tests--with 50
    (draw :type 'delta :text "- An item to copy.\n\nWords.")
    (draw :type 'message-end)
    (goto-char (point-min))
    (search-forward "An item")
    (should (equal (get-text-property (point) 'wrap-prefix) "  "))
    (let ((copied (filter-buffer-substring (pos-bol) (pos-eol))))
      (should (equal copied "- An item to copy."))
      (should-not (text-property-not-all 0 (length copied) 'wrap-prefix nil copied)))))

(ert-deftest romacs-agent-log-fit-what-is-paged-in-is-cut-as-what-was-live ()
  (romacs-agent-log-fit-tests--with 50
    (cl-flet ((all ()
                (romacs-agent-log-fit-tests--calls #'draw)
                (draw :type 'thinking :text (string-join (make-list 40 "word") " "))
                (draw :type 'message-end)))
      (all)
      (romacs-agent-log-test-unfold)
      (let ((live (cdr (seen))))
        (romacs-agent-log--clear)
        (romacs-agent-log--draw-above session nil #'all)
        (romacs-agent-log-test-unfold)
        (should (equal (cdr (seen)) live))))))

;; Defect: a tool's output, a request's input and what waits to be sent
;; stopped at the page beside another window, or stayed as they were drawn.
(ert-deftest romacs-agent-log-fit-output-and-what-waits-follow-the-width ()
  (romacs-agent-log-fit-tests--with 60
    (let ((long (lambda (char) (make-string 300 char))) (romacs-agent-approval-policy 'ask)
          (romacs-agent--sessions (make-hash-table :test #'equal)))
      (puthash "F" session romacs-agent--sessions)
      (setf (romacs-agent-queue session) (list (romacs-agent-item (funcall long ?q) :kind 'next)))
      (romacs-agent-log--separator t)
      (romacs-agent-log-fit)
      (draw :type 'tool :state 'started :name "Bash" :id "a" :input (romacs-agent-log-fit-tests--input "make"))
      (draw :type 'tool :state 'failed :id "a" :output (concat (funcall long ?f) "\nshort"))
      (draw :type 'tool :state 'started :name "Bash" :id "b" :input (romacs-agent-log-fit-tests--input "make"))
      (draw :type 'tool-output :id "b" :text (concat "so far\n" (funcall long ?r)))
      (draw :type 'approval :request-id "r" :tool "Other" :input (romacs-agent-log-fit-tests--input (funcall long ?i)))
      (romacs-agent-log-test-unfold)
      (dolist (columns '(60 160 45))
        (setq width columns)
        (romacs-agent-log-fit)
        (let ((lines (append (seen) (split-string (buffer-substring-no-properties romacs-agent-log--end (point-max)) "\n"))))
          (pcase-dolist (`(,text ,least) '(("fff" 1) ("rrr" 1) ("iii" 5) ("qqq" 1)))
            (let ((line (seq-find (lambda (line) (string-search text line)) lines)))
              (should (equal (list text columns (string-width line)) (list text columns (- columns least))))
              (should (string-suffix-p "…" line))))
          (should (seq-find (lambda (line) (string-suffix-p "short" line)) lines)))))))

;; Defect: a plan's steps were cut once, to the width they were drawn at.
(ert-deftest romacs-agent-log-fit-a-plan-s-steps-follow-the-width ()
  (romacs-agent-log-fit-tests--with 40
    (draw :type 'steps :steps `((:text ,(make-string 60 ?a) :status "doing") (:text ,(make-string 60 ?b) :status "todo")))
    (cl-flet ((widths () (mapcar #'string-width (cdr (seen)))))
      (should (equal (widths) '(39 39)))
      (setq width 80)
      (romacs-agent-log-fit)
      (should (equal (widths) '(64 64)))
      (setq width 40)
      (draw :type 'steps :steps `((:text ,(make-string 60 ?a) :status "done") (:text ,(make-string 60 ?b) :status "doing")))
      (romacs-agent-log-fit)
      (should (equal (widths) '(39 39))))))

(ert-deftest romacs-agent-log-fit-a-thought-is-cut-to-the-width ()
  (let ((thought "Reading how a reflink, a snapshot, and a copy differ on this file system. Then more."))
    (romacs-agent-log-fit-tests--with 27
      (draw :type 'thinking :text (substring thought 0 50))
      (draw :type 'thinking :text (substring thought 50))
      (draw :type 'thinking :text "\n\nA second paragraph.")
      (draw :type 'message-end)
      (should (string-suffix-p " a reflink…" (cadr (seen))))
      (setq width 80)
      (romacs-agent-log-fit)
      (should (string-suffix-p " on this file system…" (cadr (seen))))
      ;; One opened stays open at another width.
      (romacs-agent-log-test-unfold)
      (romacs-agent-log-open)
      (setq width 27)
      (romacs-agent-log-fit)
      (should (= (length (seen)) 3))
      (romacs-agent-log-open)
      (should (equal (length (seen)) 2))
      (should (string-suffix-p " a reflink…" (cadr (seen)))))))

;; Defect: titles too long for the width they were thought at stayed apart
;; in a wider window, which showed the first alone.
(ert-deftest romacs-agent-log-fit-titles-of-thoughts-are-joined-at-any-width ()
  (romacs-agent-log-fit-tests--with 27
    (draw :type 'thinking :text "**Checking the index**\n\n**Reading the library**")
    (draw :type 'message-end)
    (should (string-suffix-p " Checking the index…" (cadr (seen))))
    (setq width 80)
    (romacs-agent-log-fit)
    (should (string-suffix-p " Checking the index → Reading the library" (cadr (seen))))))

;; Defect: four options had to change together for a wider page.
(ert-deftest romacs-agent-log-fit-one-option-widens-the-page ()
  (let ((old romacs-agent-log-width))
    (romacs-agent-log-fit-tests--with 100
      (cl-letf (((symbol-function 'romacs-agent-log-fit--window-width) (lambda () romacs-measure)))
        (unwind-protect
            (progn
              (romacs-agent-log-fit-tests--calls #'draw)
              (draw :type 'tool :state 'started :name "Bash" :id "d" :input (romacs-agent-log-fit-tests--input "make"))
              (draw :type 'tool :state 'failed :id "d" :output (make-string 300 ?x))
              (draw :type 'thinking :text (string-join (make-list 40 "word") " "))
              (draw :type 'message-end)
              (romacs-agent-log-test-unfold)
              (dolist (columns '(100 60))
                (setopt romacs-agent-log-width columns)
                (should (= romacs-measure columns))
                (let ((widths (mapcar #'string-width (cdr (seen)))))
                  (should (< (- columns 6) (nth 0 widths) columns))
                  (should (< (- columns 6) (car (last widths)) columns)))
                (should (= (string-width (seq-find (lambda (line) (string-search "xxx" line)) (seen))) (1- columns)))))
          (setopt romacs-agent-log-width old))))))

(defun romacs-agent-log-fit-tests--worker (prefix cell status &optional gap)
  "Check PREFIX at CELL pixels, leaving GAP columns (normally three) before STATUS."
  (goto-char (car (romacs-agent-log-activity-bounds)))
  (search-forward prefix romacs-agent-log--divider)
  (let* ((start (match-beginning 0))
         (end (next-single-property-change start 'romacs-agent-log-thread-title))
         (title (string-width (buffer-substring-no-properties start end)))
         (inset (* 2 (car (plist-get (cdr (get-text-property (pos-eol) 'romacs-block)) :pad))))
         (room (- (* (romacs-agent-log-fit-known-width) cell) inset (* cell (+ title 3 (string-width status))))))
    (should (<= (if (string-empty-p status) 0 (* (or gap 3) cell)) room))
    (unless (= cell (frame-char-width))
      (should (equal (get-text-property (1- start) 'display) `(space :align-to (,(* 3 cell)))))
      (unless (string-empty-p status)
        (should (equal (get-text-property end 'display) `(space :align-to (- right (,(* cell (string-width status)))))))))
    (should (equal (buffer-substring-no-properties (if (string-empty-p status) end (1+ end)) (pos-eol)) status))
    title))

(defun romacs-agent-log-fit-tests--zoom (step)
  "Scale by STEP and check that the current row fitter runs once."
  (let* ((fit romacs-agent-log-fit-rows-function)
         (calls 0)
         (romacs-agent-log-fit-rows-function (lambda () (cl-incf calls) (funcall fit))))
    (text-scale-set step)
    (should (= step text-scale-mode-amount))
    (should (= 1 calls))))

(ert-deftest romacs-agent-log-fit-zoom-workers-on-an-unchanged-page ()
  (romacs-agent-log-fit-tests--with 100
    (cl-letf (((symbol-function 'frame-char-width) (lambda (&rest _) 11))
              ((symbol-function 'frame-char-height) (lambda (&rest _) 27))
              ((symbol-function 'default-font-width) (lambda () (if (bound-and-true-p text-scale-mode) 8 11))))
      (romacs-agent-log-fit-to width)
      (romacs-agent-log--separator t)
      (draw :type 'input :text "Look into the redraw")
      (let* ((long (make-string 150 ?x))
             (ask (list :id "a" :key 'question :title (concat "Choose " long) :started 1))
             (agent (list :tool "s" :state "running" :subagent t :title (concat "Check " long) :started 2))
             (crew (romacs-agent-crew-fill (romacs-agent-crew--make) (list ask agent))))
        (setf (romacs-agent-round-at session) 1 (romacs-agent-crew session) crew)
        (romacs-agent-log--activity-refresh)
        (let ((normal (romacs-agent-log-fit-tests--worker "Choose" 11 "Asks you")))
          (let ((face-remapping-alist '((shadow italic))))
            (cl-letf (((symbol-function 'default-font-width) (lambda () (ert-fail "Measured an unscaled font"))))
              (romacs-agent-log--activity-refresh)))
          (romacs-agent-log-fit-tests--zoom -2)
          (should (= (romacs-agent-log-fit-known-width) 100))
          (should (< (romacs-agent-log-fit-tests--worker "Choose" 8 "Asks you") normal))
          (romacs-agent-log-fit-tests--worker "Check" 8 "")
          (let ((progress (plist-put (copy-sequence agent) :activity "Reading")))
            (romacs-agent-crew-change crew (list (cons (romacs-agent-crew-key agent) progress)))
            (romacs-agent-log--activity-refresh)
            (romacs-agent-log-fit-tests--worker "Check" 8 "Reading"))
          (romacs-agent-log-fit-tests--zoom 0)
          (should (= (romacs-agent-log-fit-tests--worker "Choose" 11 "Asks you") normal)))))))

(ert-deftest romacs-agent-log-fit-zoom-completed-threads ()
  "Through zoom and reset, all done has one cell of space on either side."
  (romacs-agent-log-fit-tests--with 100
    (let ((cell 11) (row '(:id "a" :key settled :inactive completed :ended 5)))
      (cl-letf (((symbol-function 'frame-char-width) (lambda (&rest _) 11))
                ((symbol-function 'frame-char-height) (lambda (&rest _) 27))
                ((symbol-function 'default-font-width) (lambda () cell)))
        (romacs-agent-log-fit-to width)
        (romacs-agent-log--separator t)
        (draw :type 'input :text "Look into the redraw")
        (setf (romacs-agent-round-at session) 1
              (romacs-agent-crew session) (romacs-agent-crew-fill (romacs-agent-crew--make) (list row)))
        (romacs-agent-log--activity-refresh)
        (pcase-dolist (`(,step ,pixels ,unit ,offset) '((2 15 (15) (9 15)) (-2 8 (8) (9 8)) (0 11 1 9)))
          (setq cell pixels)
          (romacs-agent-log-fit-tests--zoom step)
          (goto-char (car (romacs-agent-log-activity-bounds)))
          (should (looking-at-p "Threads"))
          (should (equal (plist-get (cdr (get-text-property (point) 'romacs-block)) :pad) '(20 . 0)))
          (search-forward "Threads" romacs-agent-log--divider)
          (should (eq (get-text-property (1- (point)) 'face) 'romacs-ui-section-heading))
          (search-forward "1" (pos-eol))
          (let ((tag (cdr (cadr (get-text-property (1- (point)) 'romacs-block)))))
            (should (equal (plist-get tag :bleed) (cons 0 (if (= step -2) -3 -4)))))
          (search-forward "all done" romacs-agent-log--divider)
          (should (equal (get-text-property (- (match-beginning 0) 2) 'display)
                         `(space :align-to (- (- right ,unit) ,offset) :rule hairline))))))))

(ert-deftest romacs-agent-log-fit-zoom-after-split ()
  "Scaling a split chat changes its available columns without a window resize."
  (romacs-agent-log-fit-tests--with 53
    (delete-other-windows)
    (let ((narrow (selected-window)) (cell 11)
          (ask (list :id "a" :key 'question :title (make-string 120 ?x) :started 1)))
      (split-window-right 55)
      ;; Reproduce the narrower pane's measurements on an 11px frame.
      (cl-letf (((symbol-function 'window-max-chars-per-line)
                 (lambda (window &rest _) (if (eq window narrow) width 90)))
                ((symbol-function 'frame-char-width) (lambda (&rest _) 11))
                ((symbol-function 'frame-char-height) (lambda (&rest _) 27))
                ((symbol-function 'default-font-width) (lambda () cell)))
        (romacs-agent-log--separator t)
        (draw :type 'steps :steps `((:text ,(make-string 120 ?p) :status "doing")))
        (setf (romacs-agent-round-at session) 1
              (romacs-agent-crew session) (romacs-agent-crew-fill (romacs-agent-crew--make) (list ask)))
        (romacs-agent-log-fit)
        (should (= 53 (romacs-agent-log-fit-known-width)))
        ;; At twice the cell width in a tighter split, the outline must
        ;; leave the diamond and trailing ellipsis room inside the card.
        (setq width 20 cell 22)
        (romacs-agent-log-fit-tests--zoom 4)
        (should (= (romacs-agent-log-fit-tests--worker "xxx" cell "Asks you" 2) 6))
        (let ((card (cdr (get-text-property (pos-eol) 'romacs-block)))
              (row (cdr (nth 2 (romacs-agent-log-activity--row-at-point t)))))
          (should (= (car (plist-get card :pad)) 10))
          (should (= (car (plist-get row :bleed)) -5)))
        (pcase-dolist (`(,step ,cols ,pixels) '((2 38 15) (-2 72 8) (0 53 11)))
          (setq width cols cell pixels)
          (romacs-agent-log-fit-tests--zoom step)
          (should (= width (romacs-agent-log-fit-width)))
          (should (= width (romacs-agent-log-fit-known-width)))
          (should (= (1- width) (string-width (cadr (seen)))))
          (let ((span (- width (ceiling (* 2 romacs-agent-log-message-pad) cell))))
            (should (= (romacs-agent-log-fit-tests--worker "xxxx" cell "Asks you")
                       (- span 3 3 (length "Asks you"))))))))))

(provide 'romacs-agent-log-fit-tests)
;;; romacs-agent-log-fit-tests.el ends here
