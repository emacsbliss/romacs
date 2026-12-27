;;; romacs-mail-cut-tests.el --- No other mail is hit after a draw cut short  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A mail list and a thread's tree of more rows than are text at once, each in
;; two windows.  Each request the keys typed make of the rows ends in turn in a
;; quit or an error, and then a key that deletes is typed in either window.

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-place-tests))

(defun romacs-mail-cut-tests--type (keys)
  "Type KEYS; end a command cut short as the command loop does.
Return whether one was."
  (condition-case nil (progn (romacs-mail-place-tests--type keys) nil)
    (error (set-buffer (window-buffer)) (run-hooks 'post-command-hook) t)))

(defun romacs-mail-cut-tests--windows (rows)
  "Two windows of the current view on ROWS of its first hundred, five lines
below their starts, those mails seen there."
  (delete-other-windows)
  (switch-to-buffer (current-buffer))
  (romacs-list-rows-first)
  (romacs-list-rows-grow 'more)
  (let ((windows (list (selected-window) (split-window))))
    (cl-loop for window in windows for row in rows
             do (with-selected-window window
                  (goto-char (romacs-list-rows--from))
                  (forward-line row)
                  (set-window-start window (pos-bol -4))
                  (romacs-mail-point-seen)))
    windows))

(defun romacs-mail-cut-tests--cut (rows keys signal nth)
  "Type KEYS, windows on ROWS, and end the request NTH they make in SIGNAL.
Return the windows, the mails they were on and the one after the second's; nil
when fewer were made."
  (let* ((windows (romacs-mail-cut-tests--windows rows)) (ids (mapcar #'romacs-mail-place-tests--id windows))
         (after (save-excursion (goto-char (window-point (cadr windows))) (forward-line) (romacs-mail-place-tests--here)))
         (ask (symbol-function 'romacs-rows-ask)) (requests 0))
    (cl-letf (((symbol-function 'romacs-rows-ask)
               (lambda (&rest args) (when (= (cl-incf requests) nth) (signal signal '("cut"))) (apply ask args))))
      (romacs-mail-cut-tests--type keys))
    (and (>= requests nth) (list windows ids after))))

(defun romacs-mail-cut-tests--each (what rows keys &optional ends next)
  "Cut KEYS, which WHAT says, short at each request, windows on ROWS: in each a
key then deletes the mail it was on, or none.  The first may be on one of ENDS
instead, and the second, with NEXT, on the row after its own."
  (dolist (signal '(quit error))
    (dotimes (i 2) ; Deleting may draw the list again: in one window each time.
      (cl-loop for nth from 1 for cut = (romacs-mail-cut-tests--cut rows keys signal nth)
               while cut
               do (should (< nth 60))
               (pcase-let* ((`(,windows ,ids ,after) cut)
                            (may (cons (nth i ids) (if (= i 0) ends (and next (list after)))))
                            (did (romacs-mail-place-tests--unmarked #'romacs-mail-delete (nth i windows))))
                 (ert-info ((format "%s, %s at request %d, windows on %s" what signal nth ids))
                   (should (or (memq did '(nil asked refused)) (member did (mapcar #'list may))))))
               finally (should (> nth 1))))))

(defun romacs-mail-cut-tests--row (n)
  "The mail in row N, counted from 1, of the list, all of it text for that."
  (prog1 (let ((romacs-list-rows-limit 1000))
           (romacs-list-rows-grow)
           (goto-char (romacs-list-rows--from))
           (forward-line (1- n))
           (romacs-mail-place-tests--here))
    (romacs-list-rows-first)
    (romacs-list-rows-redraw t)))

;; Defect: the new page is text before the rows around it have come, and the
;; other window is on whatever is there now, which the key deletes.
(ert-deftest romacs-mail-cut-short-a-list-deletes-no-other-mail ()
  (romacs-mail-identity-tests--with (cl-loop for n from 100 to 339 collect (list (number-to-string n) (format "m%d" n) (format "Mail %d" n)))
    (let ((list (romacs-mail-search "*")) (last nil) (first nil))
      (should (romacs-mail-e2e--wait (lambda () (with-current-buffer list romacs-mail-search--shown))))
      (switch-to-buffer list)
      (setq-local romacs-list-rows-limit 100)
      (romacs-list-rows-last) (setq last (romacs-mail-place-tests--here))
      (romacs-list-rows-first) (setq first (romacs-mail-place-tests--here))
      (romacs-mail-cut-tests--each "a waiting window's next row" '(9 84) "M-> C-x o n" (list last) t)
      (romacs-mail-cut-tests--each "the last and the first" '(9 84) "M-> M-<" (list last first))
      ;; By numbers past the text's, counted by the index.
      (romacs-mail-cut-tests--each "a row by number" '(9 84) "C-u 145 M-g g" (list (romacs-mail-cut-tests--row 145)))
      (dolist (rows '((9 84) (84 9)))
        ;; As an idle turn draws it.
        (let ((romacs-mail-place-tests--do (lambda () (romacs-list-rows-redraw) (romacs-list-rows--freshen t))))
          (romacs-mail-cut-tests--each "a draw" rows "<f8>"))))))

(defun romacs-mail-cut-tests--short (row)
  "The Message-ID of the tree's ROW, less its host."
  (string-remove-suffix "@example.org" (romacs-mail-message-id (gethash "id" row))))

(ert-deftest romacs-mail-cut-short-a-tree-deletes-no-other-mail ()
  (romacs-mail-identity-tests--with
      (cons '("100" "m100" "Plans")
            (cl-loop for n from 101 to 339 collect (list (number-to-string n) (format "m%d" n) "Plans" "In-Reply-To: <m100@example.org>")))
    (with-current-buffer (romacs-mail-identity-tests--open "subject:plans" t)
      (delete-other-windows)
      (switch-to-buffer (current-buffer))
      (setq-local romacs-list-rows-limit 100)
      (romacs-list-rows-redraw t)
      (romacs-mail-cut-tests--each "the next reply" '(99 84) "]" (list (romacs-mail-cut-tests--short (aref romacs-mail-tree--visible 100))))
      (let ((romacs-mail-place-tests--do (lambda () (romacs-list-rows-redraw t))))
        (romacs-mail-cut-tests--each "a draw" '(84 9) "<f8>")))))

;; Defect: a draw that moved point and failed, or a window then selected, counts
;; as the user having seen the mail there.
(ert-deftest romacs-mail-cut-short-a-draw-shows-no-mail ()
  (romacs-mail-identity-tests--with (cl-loop for n from 100 to 119 collect (list (number-to-string n) (format "m%d" n) (format "Mail %d" n)))
    (switch-to-buffer (romacs-mail-identity-tests--search "*" 20))
    (cl-flet ((cut (&optional request)
                (let* ((windows (romacs-mail-cut-tests--windows '(12 15))) (ids (mapcar #'romacs-mail-place-tests--id windows)))
                  (cl-letf (((symbol-function 'romacs-list-rows--put)
                             (lambda (&rest _)
                               (dolist (window windows) (set-window-point window (romacs-list-rows--from)))
                               (goto-char (romacs-list-rows--from))
                               (error "Cut"))))
                    (let ((romacs-mail-place-tests--do (lambda () (when request (romacs-mail-point-await request)) (romacs-list-rows-redraw t))))
                      (should (romacs-mail-cut-tests--type "<f8>"))))
                  (setq romacs-list-rows--due nil)
                  (should-not (member (romacs-mail-place-tests--id (selected-window)) ids)))))
      (dolist (keys '("" "C-x o" "C-x o C-x o" "C-l"))
        (cut)
        (romacs-mail-place-tests--type keys)
        (should (string-search "another mail" (or (romacs-mail-place-tests--type "d") "nothing said")))
        (should-not (romacs-mail-identity-tests--tagged "deleted")))
      ;; Nor does the answer waited for, when it finds point there.
      (cut 'request)
      (romacs-mail-point-drawn 'request)
      (should (string-search "another mail" (or (romacs-mail-place-tests--type "d") "nothing said")))
      (should-not (romacs-mail-identity-tests--tagged "deleted"))
      ;; What the user goes to is seen.
      (cut)
      (should-not (romacs-mail-place-tests--type "n d"))
      (should (= 1 (length (romacs-mail-identity-tests--tagged "deleted")))))))

(provide 'romacs-mail-cut-tests)
;;; romacs-mail-cut-tests.el ends here
