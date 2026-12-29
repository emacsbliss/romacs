;;; romacs-rows-tests.el --- Tests of rows' sources  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'romacs-rows)

(defun romacs-rows-tests--ids (source page)
  "The ids of PAGE's rows of SOURCE."
  (let* ((rows (append (plist-get page :rows) nil))
         (rows (nthcdr (or (plist-get page :start) 0) rows)))
    (mapcar (lambda (row) (romacs-rows-id source row)) (if (plist-get page :n) (take (plist-get page :n) rows) rows))))

(defun romacs-rows-tests--walk (source view n backward)
  "Every id of SOURCE's VIEW, N a page, from its end when BACKWARD."
  (let ((page (romacs-rows-ask source view (if backward 'last 'first) n #'ignore)) (ids nil) (more t))
    (while more
      (let ((here (romacs-rows-tests--ids source page)))
        (setq ids (if backward (append here ids) (append ids here))
              more (and here (plist-get page (if backward :less :more))))
        (when more
          (setq page (romacs-rows-ask source view
                                      (if backward `(before ,(car here) . ,(plist-get page :first))
                                        `(after ,(car (last here)) . ,(plist-get page :last)))
                                      n #'ignore)))))
    ids))

(ert-deftest romacs-rows-sequence-pages ()
  (let ((source (romacs-rows-sequence (vconcat (cl-loop for i below 10 collect (vector i (format "row %d" i)))))))
    (dolist (n '(1 3 10 20))
      (should (equal (romacs-rows-tests--walk source nil n nil) (number-sequence 0 9)))
      (should (equal (romacs-rows-tests--walk source nil n t) (number-sequence 0 9))))
    (should (equal (romacs-rows-tests--ids source (romacs-rows-ask source nil '(at 4 . 4) 3 #'ignore)) '(4 5 6)))
    (should-error (romacs-rows-ask source '(:order (("a" . asc))) 'first 3 #'ignore) :type 'romacs-rows-unsupported)))

(defun romacs-rows-tests--made (ids title &optional made)
  "A source over IDS whose rows are made: their ids and TITLE's of them.
MADE is called with the ids each time."
  (romacs-rows-sequence ids :make (lambda (ids)
                                    (when made (funcall made ids))
                                    (mapcar (lambda (id) (vector id (funcall title id))) ids))))

(ert-deftest romacs-rows-made-as-asked-for-are-the-rows ()
  "Either way, filtered or not, and none is made twice."
  (let* ((ids (vconcat (number-sequence 1000 1349))) (made nil)
         (title (lambda (id) (format "title %d" id)))
         (whole (romacs-rows-sequence (vconcat (mapcar (lambda (id) (vector id (funcall title id))) ids)))))
    (dolist (view '(nil (:filter "7" :cells (1)) (:filter "1349" :cells (1)) (:filter "none" :cells (1))))
      (dolist (n '(3 60 500))
        (dolist (backward '(nil t))
          (setq made nil)
          (let ((source (romacs-rows-tests--made ids title (lambda (ids) (setq made (append ids made)))))
                (romacs-rows--budget 1))
            (should (equal (romacs-rows-tests--walk source view n backward) (romacs-rows-tests--walk whole view n backward)))
            (should (equal (sort (copy-sequence made)) (append ids nil)))))))))

(ert-deftest romacs-rows-one-ask-makes-few ()
  "No key waits for more, wherever the page is."
  (let* ((asks nil)
         (source (romacs-rows-tests--made (vconcat (number-sequence 0 4999)) #'number-to-string (lambda (ids) (push (length ids) asks)))))
    (dolist (anchor '(first last (at 3000 . 3000) (after nil . 1000) (before nil . 2000)))
      (setq asks nil)
      (let ((page (romacs-rows-ask source nil anchor 2000 #'ignore)))
        (should (equal asks (list romacs-rows--makes)))
        (should (= (plist-get page :n) romacs-rows--makes))))
    ;; Next to what it was asked for, not the other end.
    (should (= (plist-get (romacs-rows-ask source nil '(before nil . 4000) 500 #'ignore) :last) 3999))))

(ert-deftest romacs-rows-a-made-row-that-changed-is-made-anew ()
  "The list told of it reads the new one, and the others stay."
  (let* ((titles (vector "a" "b" "c")) (made nil) (told nil)
         (source (romacs-rows-tests--made [0 1 2] (lambda (id) (aref titles id)) (lambda (ids) (push ids made))))
         (read (lambda () (mapcar (lambda (row) (aref row 1)) (plist-get (romacs-rows-ask source nil 'first 3 #'ignore) :rows)))))
    (romacs-rows-listen source 'list (lambda (ids) (push (cons ids (funcall read)) told)))
    (should (equal (funcall read) '("a" "b" "c")))
    (aset titles 1 "B")
    (romacs-rows-changed source '(1 99))
    (should (equal told '(((1 99) "a" "B" "c"))))
    (should (equal made '((1) (0 1 2))))
    (aset titles 0 "A")
    (romacs-rows-changed source)
    (should (equal (car told) '(nil "A" "B" "c")))))

(ert-deftest romacs-rows-in-another-order-are-found-and-stamped ()
  "A page read before is of other rows, and an id is where it went."
  (let* ((source (romacs-rows-tests--made ["a" "b" "c" "d"] #'identity)) (told 0)
         (at (lambda (id key) (romacs-rows-tests--ids source (romacs-rows-ask source nil `(at ,id . ,key) 1 #'ignore))))
         (stamp (plist-get (romacs-rows-ask source nil 'first 2 #'ignore) :stamp)))
    (should (equal (funcall at "d" 0) '("d")))
    (romacs-rows-listen source 'list (lambda (_ids) (cl-incf told)))
    (romacs-rows-replace source ["d" "e" "a"])
    (should (= told 1))
    (should-not (romacs-rows-current-p source stamp 0))
    (should-not (equal stamp (plist-get (romacs-rows-ask source nil 'first 2 #'ignore) :stamp)))
    (should (equal (romacs-rows-tests--walk source nil 2 nil) '("d" "e" "a")))
    (should (equal (funcall at "a" 0) '("a")))
    ;; One that went leaves the place it had.
    (should (equal (funcall at "b" 1) '("e")))))

(ert-deftest romacs-rows-changed-while-they-are-made-are-made-again ()
  "Making a row may wait, and another turn change it meanwhile."
  (let* ((title "old") (changes 1) source)
    (setq source (romacs-rows-sequence [0 1] :make (lambda (ids)
                                                     (let ((was title))
                                                       (when (>= (cl-decf changes) 0)
                                                         (setq title "new")
                                                         (romacs-rows-changed source '(1)))
                                                       (mapcar (lambda (id) (vector id was)) ids)))))
    (should (equal (append (plist-get (romacs-rows-ask source nil 'first 2 #'ignore) :rows) nil) '([0 "new"] [1 "new"])))
    (setq changes 100)
    (romacs-rows-changed source)
    (should-error (romacs-rows-ask source nil 'first 2 #'ignore))))

(ert-deftest romacs-rows-empty-sources ()
  (let ((page (romacs-rows-ask (romacs-rows-sequence []) nil 'first 5 #'ignore)))
    (should (equal (list (plist-get page :n) (plist-get page :less) (plist-get page :more)) '(0 nil nil))))
  (let* ((db (sqlite-open)) (_ (sqlite-execute db "create table item (id integer primary key, a)"))
         (source (romacs-rows-sql db :from "item" :columns '("a")))
         (page (romacs-rows-ask source nil 'last 5 #'ignore)))
    (should-not (plist-get page :rows))
    (should-not (or (plist-get page :less) (plist-get page :more)))))

(defun romacs-rows-tests--table ()
  "A database of rows whose columns repeat and hold null."
  (let ((db (sqlite-open)))
    (sqlite-execute db "create table item (id integer primary key, title text, a integer, b text)")
    (sqlite-execute db "create index item_ab on item (a, b, id)")
    (dotimes (i 60)
      (sqlite-execute db "insert into item values (?, ?, ?, ?)"
                      (list i (format "title %d" i) (and (/= 0 (% i 4)) (% i 5)) (and (/= 0 (% i 3)) (format "b%d" (% i 2))))))
    db))

(ert-deftest romacs-rows-sql-pages-in-order ()
  "Pages of any size, either way, are the whole order: equal keys, null
keys and mixed directions."
  (let ((db (romacs-rows-tests--table)))
    (dolist (order '(nil (("a" . asc)) (("a" . desc)) (("a" . asc) ("b" . desc)) (("a" . desc) ("b" . asc)) (("id" . desc))))
      (let* ((source (romacs-rows-sql db :from "item" :columns '("title") :order order))
             (sql (romacs-rows--sql-by (romacs-rows--sql-order order "id") nil))
             (expected (mapcar #'car (sqlite-select db (concat "select id from item order by " sql)))))
        (dolist (n '(1 2 7 60 100))
          (should (equal (romacs-rows-tests--walk source nil n nil) expected))
          (should (equal (romacs-rows-tests--walk source nil n t) expected)))))))

(ert-deftest romacs-rows-sql-at-a-row-that-went ()
  (let* ((db (romacs-rows-tests--table))
         (source (romacs-rows-sql db :from "item" :columns '("title") :order '(("a" . asc))))
         (page (romacs-rows-ask source nil 'first 60 #'ignore))
         (row (nth 20 (plist-get page :rows))) (key (nthcdr 2 row)))
    (should (equal (car (romacs-rows-tests--ids source (romacs-rows-ask source nil `(at ,(car row) . ,key) 3 #'ignore))) (car row)))
    (sqlite-execute db "delete from item where id = ?" (list (car row)))
    (should (equal (romacs-rows-tests--ids source (romacs-rows-ask source nil `(at ,(car row) . ,key) 3 #'ignore))
                   (mapcar #'car (take 3 (nthcdr 21 (plist-get page :rows))))))
    (should (equal (romacs-rows-tests--ids source (romacs-rows-ask source nil `(at nil . ,key) 3 #'ignore))
                   (mapcar #'car (take 3 (nthcdr 21 (plist-get page :rows))))))))

(ert-deftest romacs-rows-sql-where ()
  (let* ((db (romacs-rows-tests--table))
         (source (romacs-rows-sql db :from "item" :columns '("title" "a") :order '(("a" . desc)) :where "a > ? or b = ?" :args '(1 "b1")))
         (expected (mapcar #'car (sqlite-select db "select id from item where a > 1 or b = 'b1' order by a desc, id asc"))))
    (should (equal (romacs-rows-tests--walk source nil 4 nil) expected))
    (should (equal (romacs-rows-tests--walk source nil 4 t) expected))))

;; Defect: a row asked for by its number is another than the pages have there.
(ert-deftest romacs-rows-sql-nth-is-the-pages ()
  (let* ((source (romacs-rows-sql (romacs-rows-tests--table) :from "item" :columns '("title") :order '(("a" . desc)) :where "a > ? or b = ?" :args '(1 "b1")))
         (rows (plist-get (romacs-rows-ask source nil 'first 60 #'ignore) :rows)))
    (dolist (n (list 1 2 (length rows) (1+ (length rows)) 999))
      (let ((row (nth (1- (min n (length rows))) rows)))
        (should (equal (funcall (romacs-rows-source-nth source) nil n) (cons (car row) (nthcdr 2 row))))))))

(ert-deftest romacs-rows-sql-plans-are-index-ranges ()
  "No page sorts: each arm is one range of the order's index."
  (let ((db (romacs-rows-tests--table)) (plans nil))
    (cl-letf* ((select (symbol-function 'sqlite-select))
               ((symbol-function 'sqlite-select)
                (lambda (db query &optional values type)
                  (push (funcall select db (concat "explain query plan " query) values) plans)
                  (funcall select db query values type))))
      (romacs-rows-tests--walk (romacs-rows-sql db :from "item" :columns '("title") :order '(("a" . asc) ("b" . asc))) nil 7 nil)
      (romacs-rows-tests--walk (romacs-rows-sql db :from "item" :columns '("title") :order '(("a" . asc) ("b" . asc))) nil 7 t))
    (should plans)
    (should-not (string-match-p "TEMP B-TREE" (format "%S" plans)))))

;; Defect: a row that is no more shows as its bare id, to be selected and acted on.
(ert-deftest romacs-rows-a-made-row-that-is-no-more-does-not-show ()
  (let ((source (romacs-rows-sequence (vconcat (number-sequence 0 299))
                                      :make (lambda (ids) (mapcar (lambda (id) (unless (or (< 50 id 200) (= id 299)) (vector id (format "title %d" id)))) ids))))
        (romacs-rows--budget 1) (left (append (number-sequence 0 50) (number-sequence 200 298))))
    (dolist (view '(nil (:filter "title" :cells (1))))
      (let ((ids nil) (page (romacs-rows-ask source view 'first 20 #'ignore)) (asks 0))
        (while (progn (setq ids (append ids (romacs-rows-tests--ids source page)))
                      (and (plist-get page :more) (< (cl-incf asks) 100)))
          (setq page (romacs-rows-ask source view `(after nil . ,(plist-get page :last)) 20 #'ignore)))
        (should (equal ids left))))))

(ert-deftest romacs-rows-sql-bound-source-anchors ()
  (let* ((db (sqlite-open))
         (source (romacs-rows-sql db :from "json_each(?) j" :id "j.value"
                                  :where "j.value > ?" :args '("[7,1,6,9,3]" 2)
                                  :order '(("j.rowid" . asc))))
         (view '(:order (("j.value" . desc)))))
    (should (equal (romacs-rows-tests--walk source nil 2 nil) '(7 6 9 3)))
    (should (equal (romacs-rows-tests--walk source nil 2 t) '(7 6 9 3)))
    (should (equal (romacs-rows-tests--walk source view 1 nil) '(9 7 6 3)))
    (should (equal (funcall (romacs-rows-source-nth source) view 2) '(7 7)))
    (should (equal (romacs-rows-tests--ids source (romacs-rows-ask source nil '(at 6) 2 #'ignore))
                   '(6 9)))
    (should (equal (romacs-rows-tests--ids source (romacs-rows-ask source view '(at 7) 2 #'ignore))
                   '(7 6)))
    (sqlite-close db)))

(provide 'romacs-rows-tests)
;;; romacs-rows-tests.el ends here
