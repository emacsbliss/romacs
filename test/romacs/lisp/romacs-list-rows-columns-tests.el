;;; romacs-list-rows-columns-tests.el --- Column commands on paged lists  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'romacs-list-rows-columns)
(require 'romacs-pane-header)

(defconst romacs-list-rows-columns-tests--columns
  '(("Name" 1 6 :gap 3 :sort "name") ("Score" 2 8 :align right :sort "score") ("Group" 3 fill)))

(ert-deftest romacs-list-rows-gaps-in-both-printers ()
  (with-temp-buffer
    (romacs-list-rows-mode)
    (let ((row [1 "Zoe" 4 "A"]))
      (setq romacs-list-rows-columns romacs-list-rows-columns-tests--columns)
      (romacs-list-rows-show (romacs-rows-sequence (vector row)))
      (should (string-prefix-p "Zoe             4 A" (buffer-string)))
      (should (= (string-width (buffer-substring (point-min) (pos-eol))) romacs-list-drawn-width))
      (should (equal-including-properties (buffer-string) (romacs-list-rows--line row)))
      (should-not header-line-format))))

(ert-deftest romacs-list-rows-table-widths-follow-the-drawn-columns ()
  (with-temp-buffer
    (romacs-list-rows-table-mode)
    (let ((row [1 "Ζωγραφική" 4 "A"]))
      (setq romacs-list-rows-columns romacs-list-rows-columns-tests--columns)
      (romacs-list-rows-show (romacs-rows-sequence (vector row)))
      (should (eq romacs-pane-header t))
      (should (equal-including-properties (buffer-string) (romacs-list-rows--line row)))
      (should (equal (funcall (get-text-property (point) 'help-echo) nil (current-buffer) (point))
                     "Name: Ζωγραφική"))
      (call-interactively (key-binding "}"))
      (let ((header (nth 2 header-line-format)))
        (should (equal (get-text-property (1- (string-search "Score" header)) 'display header)
                       '(space :align-to (+ header-line-indent-width 13))))
        (should-not (get-text-property (string-search "Group" header) 'keymap header)))
      (should (equal (string-search "4 A" (buffer-string)) 17))
      (call-interactively (key-binding "{"))
      (should (equal (string-search "4 A" (buffer-string)) 16))
      (should (= (caddar romacs-list-rows-columns-tests--columns) 6))
      (let ((before header-line-format))
        (should-error (romacs-list-rows-sort) :type 'romacs-rows-unsupported)
        (should (eq header-line-format before))
        (should-not (romacs-list-rows-view))
        (should (equal (plist-get (romacs-list-row) :id) 1))))))

(defun romacs-list-rows-columns-tests--ids ()
  (romacs-list-rows-grow)
  (mapcar (lambda (row) (plist-get row :id)) (romacs-list-shown-rows)))

(ert-deftest romacs-list-rows-sort-by-key-and-click-keeps-filter-and-row ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (romacs-list-rows-table-mode)
      (let ((db (sqlite-open)))
        (sqlite-execute db "create table scores (id integer primary key, name, score, team)")
        (sqlite-execute db "insert into scores values (1,'Zoe',4,'red'),(2,'Ana',20,'red'),(3,'Ian',2,'blue')")
        (setq romacs-list-rows-columns romacs-list-rows-columns-tests--columns)
        (romacs-list-rows-show (romacs-rows-sql db :from "scores" :columns '("name" "score" "team"))
                               '(:filter "red" :cells (3)))
        (forward-line 1)
        (move-to-column 10)
        (call-interactively (key-binding "S"))
        (should (equal (romacs-list-rows-columns-tests--ids) '(1 2)))
        (should (equal (plist-get (romacs-list-row) :id) 2))
        (let* ((header (nth 2 header-line-format))
               (at (string-search "▼" header))
               (map (get-text-property at 'keymap header)))
          ;; A pointer sees plain spacing and the keymap, but no column name.
          (should (= (string-width (substring header 1 (string-search "Score" header))) 12))
          (funcall (lookup-key map [header-line mouse-1])
                   `(mouse-1 (,(selected-window) header-line (0 . 0) 0
                              (,(substring-no-properties header) . ,at)))))
        (should (equal (romacs-list-rows-columns-tests--ids) '(2 1)))
        (should (string-search "▲" (nth 2 header-line-format)))
        (should (equal (plist-get (romacs-list-row) :id) 2))
        (romacs-list-rows-sort -1)
        (should (equal (get-text-property (window-start) 'romacs-list-id) 1))
        (should (equal (romacs-list-rows-columns-tests--ids) '(1 2)))
        (should (equal (romacs-list-rows-filter-text) "red"))
        (setq romacs-list-rows-columns
              (cons '("Name" 1 6 :gap 0 :sort "name") (cdr romacs-list-rows-columns)))
        (romacs-list-rows-sort 0)
        (let ((header (nth 2 header-line-format)))
          (should (= (string-width (substring header 1 (string-search "Score" header))) 9)))))))

(ert-deftest romacs-list-rows-sort-header-waits-for-the-winning-page ()
  (with-temp-buffer
    (romacs-list-rows-table-mode)
    (setq romacs-list-rows-columns romacs-list-rows-columns-tests--columns)
    (let (replies)
      (romacs-list-rows-show
       (romacs-rows-source
        (lambda (view _anchor _n land)
          (if (plist-get view :order) (progn (push land replies) 'later)
            '(:rows [[1 "Zoe" 4 "A"]] :first 1 :last 1)))))
      (let ((header header-line-format))
        (romacs-list-rows-sort 0)
        (romacs-list-rows-sort 1)
        (funcall (cadr replies) '(:rows [[1 "Zoe" 4 "A"]] :first 1 :last 1))
        (should (equal-including-properties (nth 2 header-line-format) (nth 2 header)))
        (should-not (romacs-list-row))
        (funcall (car replies) '(:rows [[1 "Zoe" 4 "A"]] :first 1 :last 1))
        (let ((drawn (nth 2 header-line-format)))
          (should (equal (get-text-property (string-search "▼" drawn) 'tabulated-list-column-name drawn)
                         "Score")))
        (should (equal (plist-get (romacs-list-row) :id) 1))))))

(ert-deftest romacs-list-rows-sort-fills-until-the-user-scrolls ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (romacs-list-rows-table-mode)
      (setq romacs-list-rows-columns '(("Name" 1 6 :sort "name")))
      (let (reply)
        (romacs-list-rows-show
         (romacs-rows-source
          (lambda (view _anchor _n land)
            (if (plist-get view :order) (progn (setq reply land) 'later)
              '(:rows [[1 "Z"] [2 "Y"] [3 "X"] [4 "W"]] :first 1 :last 4)))
          :key (lambda (_row first offset) (+ first offset))))
        (let ((other (split-window-below)))
          (set-window-point other (pos-bol 2))
          (romacs-list-rows-sort 0)
          (funcall reply '(:rows [[1 "Z"]] :first 4 :last 4 :less t))
          (romacs-list-rows-grow)
          (funcall reply '(:rows [[3 "X"] [2 "Y"]] :first 2 :last 3 :less t))
          (should (= (get-text-property (window-start) 'romacs-list-id) 3))
          (set-window-start nil (pos-bol 0))
          (romacs-list-rows-grow)
          (funcall reply '(:rows [[4 "W"]] :first 1 :last 1))
          (should (= (get-text-property (window-start) 'romacs-list-id) 2))
          (should (= (get-text-property (window-start other) 'romacs-list-id) 4))
          (should (= (get-text-property (window-point other) 'romacs-list-id) 2))
          (should (= (plist-get (romacs-list-row) :id) 1)))))))

(ert-deftest romacs-list-rows-resizes-accumulate-before-delivery ()
  (with-temp-buffer
    (romacs-list-rows-table-mode)
    (setq romacs-list-rows-columns romacs-list-rows-columns-tests--columns)
    (let ((page '(:rows [[1 "Ζωγραφική" 45 "Art"]] :first 1 :last 1))
          delayed replies)
      (romacs-list-rows-show
       (romacs-rows-source
        (lambda (_view _anchor _n land)
          (if delayed (progn (push land replies) 'later) page))))
      (setq delayed t)
      (let ((header header-line-format))
        (dotimes (_ 3) (call-interactively (key-binding "}")))
        (should (= (caddar romacs-list-rows-columns) 9))
        (funcall (cadr replies) page)
        (should (eq header-line-format header))
        (funcall (car replies) page)
        (should (string-prefix-p "Ζωγραφική " (buffer-string)))
        (dotimes (_ 2) (call-interactively (key-binding "{")))
        (funcall (car replies) page)
        (funcall (car (last replies)) '(:rows [[1 "Old" 1 "Other"]] :first 1 :last 1))
        (should (= (caddar romacs-list-rows-columns) 7))
        (should (= (string-search "45 Art" (buffer-string)) 16)))
      (search-forward "Art")
      (backward-char)
      (let ((width (aref (aref romacs-list-rows--printed 2) 1)))
        (dotimes (_ 2) (call-interactively (key-binding "{")))
        (funcall (car replies) page)
        (should (= (aref (aref romacs-list-rows--printed 2) 1) (- width 2)))))))

(provide 'romacs-list-rows-columns-tests)
;;; romacs-list-rows-columns-tests.el ends here
