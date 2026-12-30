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
  (require 'romacs-mail-place-test-support)
  (require 'romacs-mail-field-test-support))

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

(defun romacs-mail-cut-tests--interrupt-filter ()
  "Quit the first page of the unread filter, leaving the old rows on screen."
  (cl-letf (((symbol-function 'romacs-rows-ask) (lambda (&rest _) (signal 'quit nil))))
    (should (condition-case nil (progn (romacs-mail-tree-filter "tag:unread") nil) (quit t))))
  (should (romacs-list-pending-p)))

(defun romacs-mail-cut-tests--resume-tree ()
  "Quit the first page of a filter that hides the reply, then resume by key."
  (romacs-mail-tag-message "start@example.org" '("unread") nil)
  (should (equal '("start") (romacs-mail-identity-tests--tagged "unread")))
  (switch-to-buffer (romacs-mail-identity-tests--open "subject:plans" t))
  (romacs-mail-place-tests--go "reply")
  (let ((target (romacs-mail--target)))
    (romacs-mail-cut-tests--interrupt-filter)
    (should (romacs-mail-place-tests--type "RET"))
    (should (romacs-mail-place-tests--type "A"))
    (should-error (romacs-mail-tag-all '(("early")) target) :type 'user-error))
  (should-not (romacs-mail-place-tests--type "M-<"))
  (should (equal "start" (romacs-mail-place-tests--here))))

(ert-deftest romacs-mail-cut-resumed-tree-reads-at-point ()
  (romacs-mail-identity-tests--with romacs-mail-identity-tests--mine
    (romacs-mail-cut-tests--resume-tree)
    (should-not (romacs-mail-place-tests--type "RET"))
    (set-buffer (window-buffer))
    (should (derived-mode-p 'romacs-mail-show-mode))
    (should (romacs-mail-e2e--wait (lambda () (equal "start" (romacs-mail-place-tests--here)))))
    (should-not (rassq 'error e2e-toasts))
    (should-not (romacs-mail-identity-tests--tagged "unread"))))

(ert-deftest romacs-mail-cut-viewer-waits-for-the-tree-filter ()
  "The viewer must not skip the first reply or archive on an undrawn filter."
  (romacs-mail-identity-tests--with
      (append romacs-mail-identity-tests--mine '(("102" "last" "Re: Plans" "In-Reply-To: <start@example.org>")))
    (romacs-mail-tag-message "last@example.org" '("unread") nil)
    (should (equal '("last") (romacs-mail-identity-tests--tagged "unread")))
    (let* ((tree (romacs-mail-identity-tests--open "subject:plans" t))
           (other (cadr (romacs-mail-place-tests--two tree "start" "start"))))
      (should (equal '("start" "reply" "last") (mapcar #'romacs-mail-cut-tests--short romacs-mail-tree--visible)))
      (should-not (romacs-mail-place-tests--type "RET"))
      (set-buffer (window-buffer))
      (should (romacs-mail-e2e--wait (lambda () (equal "start" (romacs-mail-place-tests--here)))))
      (with-selected-window other
        (romacs-mail-cut-tests--interrupt-filter)
        (should (equal '("start" "last") (mapcar #'romacs-mail-cut-tests--short romacs-mail-tree--visible))))
      (dolist (key '("n" "p" "x" "a"))
        (should (romacs-mail-place-tests--type key)))
      (should (equal "start" (romacs-mail-place-tests--here)))
      (should-not (romacs-mail-identity-tests--tagged "archived"))
      (should (equal '("last") (romacs-mail-identity-tests--tagged "unread")))
      (with-selected-window other (should-not (romacs-mail-place-tests--type "M-<")))
      (should-not (romacs-mail-place-tests--type "a"))
      (should (romacs-mail-e2e--wait (lambda () (equal "last" (romacs-mail-place-tests--here)))))
      (should (equal '("start") (romacs-mail-identity-tests--tagged "archived")))
      (should-not (romacs-mail-identity-tests--tagged "unread"))
      (should-not (romacs-mail-place-tests--type "a"))
      (should (equal '("last" "start") (romacs-mail-identity-tests--tagged "archived")))
      (should (with-current-buffer (window-buffer) (derived-mode-p 'romacs-mail-show-mode)))
      (should (equal "last" (romacs-mail-place-tests--here))))))

(ert-deftest romacs-mail-cut-resumed-tree-tags-only-matches ()
  (romacs-mail-identity-tests--with romacs-mail-identity-tests--mine
    (romacs-mail-cut-tests--resume-tree)
    (should-not (romacs-mail-place-tests--type "* + h e l d RET"))
    (should (equal '("start") (romacs-mail-identity-tests--tagged "held")))))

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

(defun romacs-mail-cut-tests--lists-settled-p ()
  "Whether every list of threads shows what it was last asked."
  (cl-loop for buffer in (buffer-list)
           always (with-current-buffer buffer
                    (or (not (derived-mode-p 'romacs-mail-search-mode)) (romacs-mail-search-field-tests--settled-p)))))

(defun romacs-mail-cut-tests--given-up (keys how nth acts)
  "Over two windows on m109 and m123, type KEYS, whose <f6> replaces the index,
the request NTH for rows from then on ending in HOW, a signal, or, `late', its
page coming once KEYS are typed.  Go to the other window and call ACTS there.
Return whether so many were made."
  (romacs-mail-search-field-tests--with 30
    (let ((list (current-buffer)) (other (split-window)) (requests -1000000) (late nil)
          (ask (symbol-function 'romacs-rows-ask)) (cancel (symbol-function 'romacs-rows-cancel)))
      (with-selected-window other (romacs-mail-place-tests--go "m123"))
      (romacs-mail-place-tests--go "m109")
      (cl-letf (((symbol-function 'romacs-rows-ask)
                 (lambda (source view anchor n land)
                   (cond ((/= (cl-incf requests) nth) (funcall ask source view anchor n land))
                         ((eq how 'late)
                          (setq late (lambda () (funcall land (funcall ask source view anchor n land))))
                          (list 'late))
                         (t (signal how '("cut"))))))
                ((symbol-function 'romacs-rows-cancel)
                 (lambda (source ticket) (unless (equal ticket '(late)) (funcall cancel source ticket)))))
        (condition-case err
            (romacs-mail-search-field-tests--type
             keys (lambda ()
                    (setq requests 0)
                    (condition-case nil
                        (progn
                          (rebuild (cl-loop for n below 30 collect (list (number-to-string (+ 300 n)) (format "new%d" n) "New"))
                                   (romacs-mail-search-field-tests--mails 30))
                          ;; However late the answers, what the lists ask is asked before the next key.
                          (should (romacs-mail-e2e--wait
                                   (lambda () (or (>= requests nth) (romacs-mail-cut-tests--lists-settled-p))))))
                      (quit nil))))
          (error (unless (equal err '(error "cut")) (signal (car err) (cdr err)))))
        (when late (funcall late)))
      (should (eq (window-buffer) list))
      (should (romacs-mail-e2e--wait #'romacs-mail-search-field-tests--settled-p))
      (romacs-list-rows--freshen t)
      (ert-info ((format "%s, %s at request %d" keys how nth))
        (should (equal "m109" (romacs-mail-place-tests--id (selected-window))))
        (should-not (romacs-mail-place-tests--type "C-x o"))
        (should (eq (selected-window) other))
        (should (equal "m123" (romacs-mail-place-tests--id other)))
        (funcall acts))
      (>= requests nth))))

;; Defect: a list of a new index forgets where the windows are until its first
;; page is drawn; a search given up before that puts back its own window alone,
;; and keys typed in the other act on whatever mail is there.
(ert-deftest romacs-mail-cut-short-a-new-index-moves-no-other-window ()
  (cl-flet ((tags ()
              (keymap-local-set "<f9>" #'romacs-mail-toggle-flag)
              (dolist (key '("+ zed RET" "<f9>" "d")) (should-not (romacs-mail-place-tests--type key)))
              (dolist (tag '("zed" "flagged" "deleted")) (should (equal '("m123") (romacs-mail-identity-tests--tagged tag)))))
            (opens ()
              (should-not (romacs-mail-place-tests--type "RET"))
              (set-buffer (window-buffer))
              (should (derived-mode-p 'romacs-mail-show-mode))
              (should (romacs-mail-e2e--wait (lambda () (equal "m123" (romacs-mail-place-tests--here)))))))
    ;; An error takes a quit's way: over one of the two is enough.
    (pcase-dolist (`(,keys . ,hows) '(("/ <f6> C-g" quit error late) ("s boats <f5> <f6> C-g" quit late)))
      (dolist (how hows)
        (cl-loop for nth from 1
                 while (romacs-mail-cut-tests--given-up keys how nth (if (cl-oddp nth) #'tags #'opens))
                 finally (should (> nth 2)))))))

(provide 'romacs-mail-cut-tests)
;;; romacs-mail-cut-tests.el ends here
