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
                 (jumps '(1 20 99 100 101 130 250 399 400 401 9999 20 250 last 20 last 130 1))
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

;; Defect: C-g while the row is looked for leaves point, the text or a draw
;; still to come elsewhere.
(ert-deftest romacs-list-rows-a-jump-quit-leaves-all-as-it-was ()
  (dolist (start '(5 last))
    (dolist (in '(romacs-list-rows--nth romacs-list-rows--start))
      (ert-info ((format "from %s, in %s" start in))
        (romacs-list-rows-jump-tests--with 3500 'fresh nil t 100
          (if (eq start 'last) (progn (romacs-list-rows-last) (romacs-list-rows-grow 'less)) (romacs-list-rows-goto 200) (romacs-list-rows-goto 5) (romacs-list-rows-grow 'more))
          (let ((state (lambda () (list (point) (window-point) (buffer-string) romacs-list-rows--ends (romacs-list-pending-p)))) (before nil))
            (setq before (funcall state))
            (cl-letf (((symbol-function in) (lambda (&rest _) (signal 'quit nil))))
              (should (eq 'quit (condition-case nil (romacs-list-rows-goto 1500) (quit 'quit)))))
            (let ((this-command #'ignore)) (run-hooks 'pre-command-hook 'post-command-hook))
            (should-not romacs-list-rows--due)
            (should (equal (funcall state) before))))))))

(provide 'romacs-list-rows-jump-tests)
;;; romacs-list-rows-jump-tests.el ends here
