;;; romacs-list-rows-jump-tests.el --- A row by number, whatever the list  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-list-rows-cut-tests))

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

(ert-deftest romacs-list-rows-a-count-without-a-key-finds-only-shown-rows ()
  "A match inside a filtered page can have an ID but no key to seek by."
  (let ((romacs-rows--budget 1))
    (romacs-list-rows-jump-tests--with 2000 'vector "keep" nil 100
      (romacs-list-rows-show (romacs-rows-source (romacs-rows-source-ask romacs-list-rows--source)) romacs-list-rows--view)
      (romacs-list-rows-last)
      (romacs-list-rows-grow)
      (set-window-point (split-window) (point-min))
      (romacs-list-rows-goto 975)
      (should (equal (plist-get (romacs-list-row) :id) "id-01948"))
      (let ((before (romacs-list-rows-cut-tests--state)) (said nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
          (romacs-list-rows-goto 700))
        (should (equal (romacs-list-rows-cut-tests--state) before))
        (should (seq-some (lambda (s) (string-search "700" s)) said))))))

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

;; Defect: a count that cannot finish sends the next command to the last row shown.
(ert-deftest romacs-list-rows-a-missing-count-keeps-both-windows ()
  (dolist (last '(nil t))
    (romacs-list-rows-jump-tests--with 300 'vector nil t 100
      (when last (romacs-list-rows-last))
      (romacs-list-rows-grow)
      (goto-char (romacs-list-rows--from))
      (forward-line 9)
      (set-window-point (split-window) (pos-bol 76))
      (let ((before (romacs-list-rows-cut-tests--state)))
        (dolist (reply '(ticket (:rows nil)))
          (let ((said nil))
            (setf (romacs-rows-source-ask romacs-list-rows--source) (lambda (&rest _) reply))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
              (romacs-list-rows-goto 145))
            (should (equal (romacs-list-rows-cut-tests--state) before))
            (should (seq-some (lambda (s) (string-search "145" s)) said))
            (should-not romacs-list-rows--jump)))))))

(ert-deftest romacs-list-rows-a-pending-page-does-not-end-a-count ()
  "A count that stalls after one page must not move either window to its last row."
  (romacs-list-rows-jump-tests--with 900 'vector nil nil 100
    (romacs-list-rows-last)
    (romacs-list-rows-grow)
    (goto-char (point-min))
    (forward-line 8)
    (set-window-point (split-window) (pos-bol 36))
    (let ((ask (romacs-rows-source-ask romacs-list-rows--source))
          (before (romacs-list-rows-cut-tests--state)) (late nil) (last nil))
      (setf (romacs-rows-source-ask romacs-list-rows--source)
            (lambda (view anchor n land)
              (cond ((not (eq (car-safe anchor) 'after)) (funcall ask view anchor n land))
                    (late '(:rows []))
                    (t (setq last (cddr anchor) late (lambda () (funcall land (funcall ask view anchor n land))))
                       '(:rows [] :more t)))))
      (execute-kbd-macro (kbd "C-u 700 M-g g"))
      (should late)
      (should (equal (romacs-list-rows-cut-tests--state) before))
      (funcall late)
      (should (equal (romacs-list-rows-cut-tests--state) before))
      ;; The same empty page, now with no more rows, confirms the end.
      (execute-kbd-macro (kbd "C-u 700 M-g g"))
      (should (equal (plist-get (romacs-list-row) :id) (format "id-%05d" last))))))

;; Defect: counting from the source widens a narrowed list or skips its first row.
(ert-deftest romacs-list-rows-a-narrowed-jump-stops-at-the-restriction ()
  (dolist (last '(nil t))
    (romacs-list-rows-jump-tests--with 300 'vector nil t 100
      (when last (romacs-list-rows-last))
      (romacs-list-rows-grow)
      (goto-char (romacs-list-rows--from))
      (let ((start (pos-bol 11)) (stop (pos-bol 20)))
        (dolist (end (list (pos-bol 21) (+ stop 3)))
          (save-restriction
            (narrow-to-region start end)
            (romacs-list-rows-goto 145)
            (should (equal (list (point-min) (point-max)) (list start end)))
            (should (= (point) stop))
            (romacs-list-rows-goto 1)
            (should (= (point) start))))))))

(ert-deftest romacs-list-rows-a-landed-jump-leaves-the-next-redraw-alone ()
  "The next command must not cancel a redraw as if it were the completed jump."
  (romacs-list-rows-jump-tests--with 300 'vector nil nil 100
    (romacs-list-rows-grow)
    (let ((ask (romacs-rows-source-ask romacs-list-rows--source)) (deliver nil))
      (setf (romacs-rows-source-ask romacs-list-rows--source)
            (lambda (view anchor n land)
              (if (eq (car-safe anchor) 'at) (progn (setq deliver land) 'ticket)
                (funcall ask view anchor n land))))
      (romacs-list-rows-goto 145)
      (funcall deliver '(:rows [["id-00144" "found"]] :first 144 :last 144))
      (should (equal (romacs-list-rows-jump-tests--text) "found"))
      (setq deliver nil)
      (romacs-list-rows-redraw)
      (run-hooks 'pre-command-hook)
      (funcall deliver '(:rows [["id-00144" "renewed"]] :first 144 :last 144))
      (should (equal (romacs-list-rows-jump-tests--text) "renewed")))))

;;; What is cut short

;; Defect: a jump cut short as it counts its row, or reads its page, has moved
;; point or a window, or goes on by itself later.
(ert-deftest romacs-list-rows-a-jump-by-number-cut-short-changes-nothing ()
  (dolist (n '(3 60))
    (romacs-list-rows-cut-tests--each
     (format "row %d" n)
     (lambda () (interactive) (unwind-protect (romacs-list-rows-goto n) (should-not romacs-list-rows--due)))
     (lambda (on before after this other)
       (should (equal before after))
       (should (equal (list this other) on))))))

(ert-deftest romacs-list-rows-a-cut-find-does-not-replace-a-refresh ()
  "After quitting a find, the next refresh must update the original row."
  (dolist (timing '(request now later))
    (romacs-list-rows-jump-tests--with 300 'vector nil nil 100
      (romacs-list-rows-goto 5)
      (romacs-list-rows-grow)
      (let* ((source romacs-list-rows--source) (ask (romacs-rows-source-ask source)) late)
        (cl-letf (((romacs-rows-source-ask source)
                   (lambda (view anchor n land)
                     (when (eq anchor 'first) ; The source changes as the jump counts.
                       (romacs-rows-replace source (vconcat (cl-loop for i below 300 collect (vector (format "id-%05d" i) (format "new %d" i))))))
                     (cond ((eq (car-safe anchor) (if (eq timing 'request) 'at 'before)) (signal 'quit nil))
                           ((and (eq timing 'later) (eq (car-safe anchor) 'at))
                            (setq late (lambda () (funcall land (funcall ask view anchor n land))))
                            'ticket)
                           (t (funcall ask view anchor n land))))))
          (should (eq 'cut (condition-case nil
                               (progn (execute-kbd-macro (kbd "C-u 145 M-g g")) (when late (funcall late)))
                             (quit 'cut)))))
        (run-hooks 'pre-command-hook)
        (romacs-list-rows-grow)
        (ert-info ((format "Delivery: %s" timing))
          (should (equal (romacs-list-rows-jump-tests--text) "new 4")))))))

;; Defect: a row deleted between its count and its page sends the jump to the first.
(ert-deftest romacs-list-rows-a-jump-to-a-row-gone-stays ()
  (romacs-list-rows-jump-tests--with 3500 'fresh nil t 100
    (romacs-list-rows-grow)
    (romacs-list-rows-goto 5)
    (setf (romacs-rows-source-nth romacs-list-rows--source) (lambda (&rest _) '("gone" . 1500)))
    (let ((before (romacs-list-rows-cut-tests--state)))
      (romacs-list-rows-goto 1501)
      (should (equal (romacs-list-rows-cut-tests--state) before))
      (should-not romacs-list-rows--due))))

;; Defect: the jump stays due after its row is found gone, and each idle turn
;; looks for the row again and says so, while the refresh never comes.
(ert-deftest romacs-list-rows-a-jump-to-a-row-gone-leaves-the-refresh-due ()
  (romacs-list-rows-jump-tests--with 3500 'fresh nil t 100
    (romacs-list-rows-grow)
    (romacs-list-rows-goto 5)
    (let ((ask (romacs-rows-source-ask romacs-list-rows--source)) (told 0))
      (romacs-rows-changed romacs-list-rows--source)
      (should romacs-list-rows--due)
      (romacs-list-rows-find "gone" 1500 (lambda () (cl-incf told)))
      (should (= told 1))
      (should (equal (romacs-list-rows-jump-tests--text) "keep 00004"))
      ;; Idle turns then draw the rows, new, once.
      (let ((anchors nil))
        (setf (romacs-rows-source-ask romacs-list-rows--source)
              (lambda (view anchor &rest more) (push anchor anchors) (apply ask view anchor more)))
        (cl-loop repeat 5 while romacs-list-rows--due do (romacs-list-rows--turn (current-buffer)))
        (should-not romacs-list-rows--due)
        (should (= told 1))
        (should anchors)
        (should-not (seq-some (lambda (anchor) (equal (car-safe (cdr-safe anchor)) "gone")) anchors)))
      (should (equal (romacs-list-rows-jump-tests--text) "keep 00004")))))

(provide 'romacs-list-rows-jump-tests)
;;; romacs-list-rows-jump-tests.el ends here
