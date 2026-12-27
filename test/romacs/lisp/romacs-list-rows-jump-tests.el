;;; romacs-list-rows-jump-tests.el --- A row by number, whatever the list  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-list-rows-held-tests))

(defun romacs-list-rows-jump-tests--source (rows shape)
  "A source of ROWS rows, every other a keeper, SHAPE `vector', `plist' or,
read anew each time with ids of its own as from a database, `fresh'."
  (cl-flet ((row (i)
              (let ((id (if (eq shape 'plist) i (format "id-%05d" i)))
                    (text (format "%s %05d" (if (cl-evenp i) "keep" "other") i)))
                (if (eq shape 'plist) (list :id id :text text) (vector id text)))))
    (let ((plain (romacs-rows-sequence (vconcat (cl-loop for i below rows collect (row i))) :id (if (eq shape 'plist) 1 0))))
      (if (not (eq shape 'fresh)) plain
        (romacs-rows-source
         (lambda (view anchor n land)
           (let ((page (romacs-rows-ask plain view anchor n land)))
             `(:rows ,(cl-loop for at from (plist-get page :start) repeat (plist-get page :n) collect (row at))
                     :start 0 ,@page)))
         :key (romacs-rows-source-key plain))))))

(defmacro romacs-list-rows-jump-tests--with (rows shape filter head limit &rest body)
  "BODY in a window's list of ROWS rows of SHAPE, those FILTER matches, with a
HEAD or none, LIMIT of them text at most."
  (declare (indent 5) (debug t))
  `(let ((buffer (generate-new-buffer " *list-rows-jump*")) (romacs-list-rows-ahead 30))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (set-window-buffer (selected-window) buffer)
           (with-current-buffer buffer
             (romacs-list-rows-mode)
             (setq-local romacs-list-rows-columns (if (eq ,shape 'plist) '(("Text" 3 fill)) '(("Text" 1 fill)))
                         romacs-list-rows-slice 50 romacs-list-rows-limit ,limit)
             (when ,head (romacs-list-rows-frame 'head "Heading\n"))
             (cl-letf (((symbol-function 'romacs-list-rows--schedule) #'ignore))
               (romacs-list-rows-show (romacs-list-rows-jump-tests--source ,rows ,shape)
                                      (list :filter ,filter :cells (list (if (eq ,shape 'plist) 3 1))))
               ,@body)))
       (kill-buffer buffer))))

(defun romacs-list-rows-jump-tests--text ()
  "What the row at point says."
  (string-trim-right (buffer-substring-no-properties (pos-bol) (pos-eol))))

;; Defect: a jump past the most rows a list has as text goes on for ever, or
;; ends elsewhere, where the rows are read anew, filtered or under a heading.
(ert-deftest romacs-list-rows-each-jump-is-the-uncapped-lists ()
  (dolist (shape '(vector plist fresh))
    (dolist (filter '(nil "keep"))
      (dolist (head '(nil t))
        (dolist (shown '(100 101 400))
          (let* ((rows (if filter (* 2 shown) shown))
                 (jumps '(0 -7 1 20 99 100 101 130 250 399 400 401 9999 20 250 last 20 last 130 1))
                 (said (lambda (limit)
                         (romacs-list-rows-jump-tests--with rows shape filter head limit
                           (mapcar (lambda (n)
                                     (if (eq n 'last) (romacs-list-rows-last) (romacs-list-rows-goto n))
                                     (cons n (romacs-list-rows-jump-tests--text)))
                                   jumps)))))
            (ert-info ((format "%s, filter %s, head %s, %d rows" shape filter head shown))
              (should (equal (funcall said 100) (funcall said 1000000))))))))))

;; Defect: a page with more matches than were asked for ends the count at its last.
(ert-deftest romacs-list-rows-a-jump-counts-the-matches ()
  (romacs-list-rows-jump-tests--with 4000 'vector "keep" nil 100
    (pcase-dolist (`(,n . ,text) '((200 . "keep 00398") (1300 . "keep 02598")))
      (romacs-list-rows-goto n)
      (should (equal (romacs-list-rows-jump-tests--text) text)))))

;; Defect: the jump's own row is not found, and it starts over without end.
(ert-deftest romacs-list-rows-a-jump-under-a-heading-ends ()
  (romacs-list-rows-jump-tests--with 3500 'fresh nil t 1000
    (let ((jumps 0) (find (symbol-function 'romacs-list-rows-find)))
      (cl-letf (((symbol-function 'romacs-list-rows-find)
                 (lambda (&rest row) (should (< (cl-incf jumps) 5)) (apply find row))))
        (romacs-list-rows-goto 1500)))
    (should (equal (romacs-list-rows-jump-tests--text) "other 01499"))
    ;; Others go to a row by its id alone.
    (should (romacs-list-goto "id-01500"))
    (should (equal (romacs-list-rows-jump-tests--text) "keep 01500"))))

(defun romacs-list-rows-jump-tests--partly ()
  "What a search of this list says of rows it did not see."
  (string-trim (romacs-text-search-begin)))

;; Defect: a search says rows are missing that are not, or claims there are
;; some where nothing has looked.
(ert-deftest romacs-list-rows-a-search-claims-no-more-than-is-known ()
  (cl-flet ((says (rows filter) (romacs-list-rows-jump-tests--with rows 'vector filter nil 10 (romacs-list-rows-jump-tests--partly))))
    (should (equal (says 10 nil) ""))
    (should (equal (says 11 nil) "[Searched the 10 rows shown: there may be more]"))
    ;; Its first ten rows alone match.
    (should (equal (says 4000 "0000") "[Searched the 10 rows shown: there may be more]")))
  (romacs-list-rows-jump-tests--with 4000 'vector nil nil 100
    (narrow-to-region (point-min) (pos-bol 11))
    (should (equal (romacs-list-rows-jump-tests--partly) ""))))

;;; What is cut short

(defun romacs-list-rows-jump-tests--state ()
  "What a jump cut short leaves as it was."
  (list (point) (buffer-string) romacs-list-rows--ends (romacs-list-pending-p)
        (mapcar (lambda (window) (list (window-point window) (window-start window))) (window-list))))

(defun romacs-list-rows-jump-tests--acts-on (window)
  "The id of the row a command in WINDOW, typed now, acts on, or nil."
  (with-selected-window window
    (let ((this-command #'ignore))
      (run-hooks 'pre-command-hook)
      (prog1 (plist-get (romacs-list-row) :id) (run-hooks 'post-command-hook)))))

(defun romacs-list-rows-jump-tests--cut (rows on command signal nth)
  "Have COMMAND run in a list of 180 rows of a source, at most ROWS of them
text, the last, its windows ON two rows, and its request NTH end in
SIGNAL.  Return (CUT BEFORE AFTER THIS OTHER): whether it did, the states, and
the ids a command then acts on in each window."
  (romacs-list-rows-jump-tests--with 180 'fresh nil t 100
    (let* ((source romacs-list-rows--source) (ask (romacs-rows-source-ask source)) (requests -1000000)
           (this (selected-window)) (other (split-window)) (before nil) (cut nil))
      (setq-local romacs-list-rows-limit rows)
      (romacs-list-rows-last)
      (romacs-list-rows-grow 'less)
      (setq-local romacs-list-rows-limit 100)
      (cl-loop for window in (list this other) for id in on
               do (set-window-point window (romacs-list--find id))
               (set-window-start window (save-excursion (goto-char (window-point window)) (pos-bol -1))))
      (goto-char (window-point this))
      (cl-flet ((counted (old) (lambda (&rest args) (when (= (cl-incf requests) nth) (signal signal '("cut"))) (apply old args))))
        (setf (romacs-rows-source-ask source) (counted ask)
              (romacs-rows-source-nth source)
              (counted (lambda (_view n) (let ((at (1- (min n 180)))) (cons (format "id-%05d" at) at))))))
      (setq before (romacs-list-rows-jump-tests--state) requests 0)
      (condition-case nil (call-interactively command) ((quit error) (setq cut t)))
      (list cut before (romacs-list-rows-jump-tests--state)
            (romacs-list-rows-jump-tests--acts-on this) (romacs-list-rows-jump-tests--acts-on other)))))

(defun romacs-list-rows-jump-tests--each-cut (rows command check)
  "Cut COMMAND short at each request it makes, by a quit and by an error, and
call CHECK with the ids the windows were on and what came of it."
  (dolist (signal '(quit error))
    (dolist (on '(("id-00175" "id-00125") ("id-00125" "id-00175")))
      (cl-loop for nth from 1 for got = (romacs-list-rows-jump-tests--cut rows on command signal nth)
               while (car got)
               do (should (< nth 100))
               (ert-info ((format "%s at request %d, windows on %s" signal nth on)) (apply check on (cdr got)))
               finally (should (> nth 1))))))

;; Defect: a jump or a draw cut short has replaced the text already, and a
;; window is on a row it did not choose, which the next command deletes.
(ert-deftest romacs-list-rows-a-jump-cut-short-changes-nothing ()
  (pcase-dolist (`(,what . ,command)
                 `(,@(cl-loop for (what . jump) in '(("row 3" romacs-list-rows-goto 3) ("row 60" romacs-list-rows-goto 60)
                                                     ("find" romacs-list-rows-find "id-00030" 30))
                              ;; Nor is it to go on by itself later.
                              collect (let ((jump jump))
                                        (cons what (lambda () (interactive) (unwind-protect (apply jump) (should-not romacs-list-rows--due))))))
                   ("a draw" . ,(lambda () (interactive) (romacs-list-rows-redraw t)))
                   ("a filter" . ,(lambda () (interactive) (romacs-list-rows--filter "keep" (romacs-list-rows--window-spots t))))
                   ("a row read anew" . ,(lambda ()
                                           (interactive)
                                           (romacs-rows-changed romacs-list-rows--source '("id-00125" "id-00175"))
                                           (romacs-list-rows--freshen t)))))
    (ert-info (what)
      (romacs-list-rows-jump-tests--each-cut
       100 command (lambda (on before after this other)
                     (should (equal before after))
                     (should (equal (list this other) on)))))))

;; Defect: the same where rows come a slice at a time, or an end is shown: no
;; window is ever on a row it was not on, but the one that jumped, at the end.
(ert-deftest romacs-list-rows-growth-cut-short-leaves-each-window-on-its-row ()
  (pcase-dolist (`(,what ,rows ,end . ,command)
                 `(("the start" 100 ("id-00000") . romacs-list-rows-first)
                   ("the last" 60 ("id-00000" "id-00179") . ,(lambda () (interactive) (romacs-list-rows-first) (romacs-list-rows-last)))
                   ("growth" 60 nil . ,(lambda () (interactive) (romacs-list-rows-grow)))
                   ("a search" 60 nil . ,(lambda () (interactive) (romacs-text-search-begin)))
                   ("a row above" 60 nil . ,(lambda () (interactive) (romacs-list-rows-goto 3)))))
    (ert-info (what)
      (romacs-list-rows-jump-tests--each-cut
       rows command (lambda (on _before _after this other)
                      (should (member this (cons (car on) end)))
                      (should (member other (list (cadr on) nil))))))))

;; Defect: a row deleted between its count and its page sends the jump to the first.
(ert-deftest romacs-list-rows-a-jump-to-a-row-gone-stays ()
  (romacs-list-rows-jump-tests--with 3500 'fresh nil t 100
    (romacs-list-rows-grow)
    (romacs-list-rows-goto 5)
    (setf (romacs-rows-source-nth romacs-list-rows--source) (lambda (&rest _) '("gone" . 1500)))
    (let ((before (romacs-list-rows-jump-tests--state)))
      (romacs-list-rows-goto 1501)
      (should (equal (romacs-list-rows-jump-tests--state) before))
      (should-not romacs-list-rows--due))))

(provide 'romacs-list-rows-jump-tests)
;;; romacs-list-rows-jump-tests.el ends here
