;;; romacs-page-walk-tests.el --- Window histories on a changing page  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'library-ui-tests)

(defun romacs-page-walk--draw (books)
  "A plain page with the same choices as the fixture, independent of Home."
  (romacs-page-show
   (list (romacs-page-section 'continue "Books" 'cards
                              (mapcar (lambda (id) (romacs-page-item (cons 'card id) id)) (take 2 books)))
         (romacs-page-section 'tags "Subjects" 'chips
                              (mapcar (lambda (tag) (romacs-page-item (cons 'tag tag) tag)) '("maps" "zulu"))))))

(defun romacs-page-walk--visit (buffer)
  (switch-to-buffer buffer)
  (romacs--run-window-change-functions))

(defun romacs-page-walk--refresh (books gone model page plain)
  (dolist (entry model) (with-selected-window (car entry) (romacs-page-walk--visit "*scratch*")))
  (pcase-let ((`(,a ,b ,c) books)) (setq books (if gone (list a c b) (list b a c))))
  (with-current-buffer page
    (if plain (romacs-page-walk--draw books)
      (library--do "UPDATE items SET opened = CASE id WHEN ? THEN 200 WHEN ? THEN 100 END" (car books) (cadr books))
      (run-hooks 'library-refresh-hook)))
  (dolist (entry model)
    (when (equal (cdr entry) (cons 'card (caddr books))) (setcdr entry (cons 'card (car books))))
    (with-selected-window (car entry) (romacs-page-walk--visit page)))
  books)

(defun romacs-page-walk--open (plain books)
  (if plain
      (progn
        (switch-to-buffer (get-buffer-create " *walk*"))
        (romacs-page-mode)
        (romacs-page-walk--draw books))
    (library-ui))
  (romacs--run-window-change-functions)
  (current-buffer))

(defun romacs-page-walk--delete (model plain)
  "Close one window while Results occupies the page."
  (when (cdr model)
    (unless plain (library-ui-tests--keys "RET"))
    (delete-window (caar model))
    (romacs--run-window-change-functions)
    (unless plain
      (should-not (assq (caar model) romacs-page--left))
      (library-ui-tests--keys "DEL")))
  (or (cdr model) model))

(defun romacs-page-walk--run (seed plain books)
  "Each window remembers just an ID.  BOOKS has two on the page and one spare."
  (let ((page nil) (state seed) (model nil))
    (cl-labels
        ((start ()
           (setq page (romacs-page-walk--open plain books)
                 model (list (cons (selected-window) (cons 'card (car books))))))
         (choose (id)
           (should (romacs-page-goto (if (eq (car id) 'card) 'continue 'tags) id))
           (setf (alist-get (selected-window) model) id))
         (search (keys)
           (if plain
               (progn (romacs-page-walk--visit (get-buffer-create " *Results*")) (romacs-page-walk--visit page))
             (if keys (library-ui-tests--keys "RET" keys) (library-ui-tests--keys "/ x C-g")))))
      (start)
      (dotimes (step 14)
        (setq state (% (* state 48271) 2147483647))
        (select-window (car (nth (% (/ state 10) (length model)) model)))
        (set-buffer page)
        (ert-info ((format "Seed %d step %d op %d" seed step (% state 10)))
          (pcase (% state 10)
            ((or 0 2) (choose (cons 'card (cadr books)))
                      (setq books (romacs-page-walk--refresh books (= (% state 10) 2) model page plain)))
            (1 (choose '(tag . "maps")) (search "/ C-a C-k RET")
               (library-ui-tests--stop "zulu")
               (setf (alist-get (selected-window) model) '(tag . "zulu")))
            (3 (when (< (length model) 3) (push (cons (split-window-below) (alist-get (selected-window) model)) model)))
            (4 (choose '(tag . "maps")) (setq model (romacs-page-walk--delete model plain)))
            (5 (choose '(tag . "maps")) (search "DEL"))
            (6 (search nil))
            (7 (romacs-page-walk--visit "*scratch*") (romacs-page-walk--visit page))
            (8 (choose '(tag . "zulu")))
            (9 (delete-other-windows)
               (romacs-page-down 1)
               (romacs-page-walk--visit "*scratch*")
               (kill-buffer page)
               (should-not (eq page (cddr (window-parameter nil 'romacs-page-goal))))
               (start)))
          (romacs--run-window-change-functions)
          (with-current-buffer page
            (pcase-dolist (`(,window . ,id) model)
              (should (equal (cadr (romacs-page-selected-name window)) id)))))))))

(ert-deftest romacs-page-walk-library ()
  (romacs-page-walk--test nil))

(ert-deftest romacs-page-walk-plain ()
  (romacs-page-walk--test t))

(defun romacs-page-walk--test (plain)
  (dolist (seed '(271 10 203))
    (library-ui-tests--with '(("demo:one" "One" :type book :opened 200.0 :tags ("maps" "zulu"))
                              ("demo:two" "Two" :type book :opened 100.0)
                              ("demo:three" "Three" :type book))
      (romacs-page-walk--run seed plain (mapcar #'library-ui-tests--id '("demo:one" "demo:two" "demo:three"))))))

(provide 'romacs-page-walk-tests)
;;; romacs-page-walk-tests.el ends here
