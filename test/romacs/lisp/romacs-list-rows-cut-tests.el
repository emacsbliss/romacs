;;; romacs-list-rows-cut-tests.el --- Draws and growth cut short  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A list in two windows whose source ends each request in turn in a quit or an
;; error, and what a command in either window acts on then.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-rows)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-list-rows-held-tests))

(defun romacs-list-rows-cut-tests--source (rows gone)
  "A source of ROWS rows, read anew each time as from a database; those whose
ids GONE has as its car are no more."
  (let ((all (vconcat (cl-loop for i below rows collect (vector (format "id-%05d" i) (format "%s %05d" (if (cl-evenp i) "keep" "other") i))))))
    (cl-flet ((plain () (romacs-rows-sequence (vconcat (seq-remove (lambda (row) (member (aref row 0) (car gone))) all)))))
      (romacs-rows-source
       (lambda (view anchor n land)
         (let ((page (romacs-rows-ask (plain) view anchor n land)))
           `(:rows ,(seq-map #'copy-sequence (seq-subseq (plist-get page :rows) (plist-get page :start) (+ (plist-get page :start) (plist-get page :n))))
                   :start 0 ,@page)))
       :key (romacs-rows-source-key (plain))))))

(defun romacs-list-rows-cut-tests--state ()
  "What a draw cut short leaves as it was."
  (list (point) (buffer-string) romacs-list-rows--ends (romacs-list-pending-p)
        (mapcar (lambda (window) (list (window-point window) (window-start window))) (window-list))))

(defun romacs-list-rows-cut-tests--acts-on (window)
  "The id of the row a command in WINDOW, typed now, acts on, or nil."
  (with-selected-window window
    (let ((this-command #'ignore))
      (run-hooks 'pre-command-hook)
      (prog1 (plist-get (romacs-list-row) :id) (run-hooks 'post-command-hook)))))

(defun romacs-list-rows-cut-tests--cut (on gone command signal nth)
  "Have COMMAND run in a list of 180 rows, the last 100 of them text, its
windows ON two of these, the rows GONE since, and its request NTH end in
SIGNAL.  Return (CUT BEFORE AFTER THIS OTHER): whether it did, the states, and
the ids a command then acts on in each window."
  (let ((buffer (generate-new-buffer " *list-rows-cut*")) (lost (list nil)) (requests -1000000) (cut nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (romacs-list-rows-mode)
            (setq-local romacs-list-rows-columns '(("Text" 1 fill)) romacs-list-rows-slice 50 romacs-list-rows-limit 100 romacs-list-rows-ahead 30)
            (cl-letf* (((symbol-function 'romacs-list-rows--schedule) #'ignore)
                       (source (romacs-list-rows-cut-tests--source 180 lost)) (ask (romacs-rows-source-ask source))
                       (this (selected-window)) (other nil) (before nil))
              (romacs-list-rows-show source '(:cells (1)))
              (setq other (split-window))
              (romacs-list-rows-last)
              (romacs-list-rows-grow 'less)
              (cl-loop for window in (list this other) for id in on
                       do (set-window-point window (romacs-list--find id))
                       (set-window-start window (save-excursion (goto-char (window-point window)) (pos-bol -1))))
              (goto-char (window-point this))
              (setf (romacs-rows-source-ask source)
                    (lambda (&rest args) (when (= (cl-incf requests) nth) (signal signal '("cut"))) (apply ask args)))
              (setcar lost gone)
              (setq before (romacs-list-rows-cut-tests--state) requests 0)
              (condition-case err (call-interactively command)
                ((quit error) (if (equal (cdr err) '("cut")) (setq cut t) (signal (car err) (cdr err)))))
              (setq requests -1000000)
              (list cut before (romacs-list-rows-cut-tests--state)
                    (romacs-list-rows-cut-tests--acts-on this) (romacs-list-rows-cut-tests--acts-on other)))))
      (kill-buffer buffer))))

(defun romacs-list-rows-cut-tests--each (what command check &optional gone)
  "Cut COMMAND, which is WHAT, short at each request it makes, by a quit and by
an error, and call CHECK with the ids the windows were on and what came of it.
GONE are rows that are no more then."
  (dolist (signal '(quit error))
    (dolist (on '(("id-00175" "id-00125") ("id-00125" "id-00175")))
      (cl-loop for nth from 1 for got = (romacs-list-rows-cut-tests--cut on gone command signal nth)
               while (car got)
               do (should (< nth 100))
               (ert-info ((format "%s, %s at request %d, windows on %s" what signal nth on)) (apply check on (cdr got)))
               finally (should (> nth 1))))))

;; Defect: a draw cut short has replaced the text already, and a window is on a
;; row nobody went to, which the next command deletes.
(ert-deftest romacs-list-rows-a-draw-cut-short-changes-nothing ()
  (pcase-dolist (`(,what ,gone . ,command)
                 `(("a refresh" nil . ,(lambda () (interactive) (romacs-list-rows-redraw t)))
                   ("a refresh, a window's row gone" ("id-00125") . ,(lambda () (interactive) (romacs-list-rows-redraw t)))
                   ("a filter" nil . ,(lambda () (interactive) (romacs-list-rows--filter "keep" (romacs-list-rows--window-spots t))))
                   ("a row read anew" nil . ,(lambda ()
                                               (interactive)
                                               (romacs-rows-changed romacs-list-rows--source '("id-00125" "id-00175"))
                                               (romacs-list-rows--freshen t)))
                   ;; Nor is a jump to go on by itself later.
                   ("a row far off" nil . ,(lambda ()
                                             (interactive)
                                             (unwind-protect (romacs-list-rows-find "id-00030" 30) (should-not romacs-list-rows--due))))
                   ("the first row" nil . romacs-list-rows-first)))
    (romacs-list-rows-cut-tests--each
     what command
     (lambda (on before after this other)
       ;; The first row's page may show, and only the other window still wait.
       (unless (and (eq command 'romacs-list-rows-first) (equal this "id-00000") (null other))
         (should (equal before after))
         (should (equal (list this other) on))))
     gone)))

;; Defect: the same as rows come a slice at a time.  A window is on its row, on
;; the one its command went to, or, waiting for its row, on none.
(ert-deftest romacs-list-rows-growth-cut-short-puts-no-window-on-another-row ()
  (pcase-dolist (`(,what ,ends . ,command)
                 `(("growth" nil . ,(lambda () (interactive) (setq-local romacs-list-rows-limit 1000) (romacs-list-rows-grow)))
                   ("a search" nil . ,(lambda () (interactive) (setq-local romacs-list-rows-limit 1000) (romacs-text-search-begin)))
                   ("a row by its number" nil . ,(lambda () (interactive) (setq-local romacs-list-rows-limit 1000) (romacs-list-rows-goto 3)))
                   ("the first row, near" ("id-00000")
                    . ,(lambda () (interactive) (setq-local romacs-list-rows-limit 1000 romacs-list-rows-ahead 1000) (romacs-list-rows-first)))
                   ("the last row" ("id-00000" "id-00179")
                    . ,(lambda () (interactive) (romacs-list-rows-first) (romacs-list-rows-last)))
                   ;; The other window goes on from a row that has not come.
                   ("a waiting window's next row" ("id-00000")
                    . ,(lambda ()
                         (interactive)
                         (romacs-list-rows-first)
                         (with-selected-window (next-window)
                           (romacs-list-next)
                           (should (romacs-list-row)))))))
    (romacs-list-rows-cut-tests--each
     what command
     (lambda (on _before _after this other)
       (should (member this (cons (car on) ends)))
       (should (member other (list (cadr on) nil)))))))

;; Defect: a source that changes between two requests of one draw has rows of
;; both its states in the list, some twice or missing.
(ert-deftest romacs-list-rows-a-draw-has-rows-of-one-state ()
  (romacs-list-rows-held-tests--with
    (let* ((ask (romacs-rows-source-ask romacs-list-rows--source)) (requests 0))
      (romacs-list-rows-grow)
      (goto-char (romacs-list--find 200))
      (set-window-point (selected-window) (point))
      (set-window-start (selected-window) (pos-bol -5))
      (setf (romacs-rows-source-ask romacs-list-rows--source)
            (lambda (&rest args)
              (append (list :stamp (cl-incf requests)) (apply ask args))))
      (romacs-list-rows-redraw t)
      (should (> requests 1))
      ;; Those of the first page's state alone: the others come as it grows.
      (should (equal (plist-get romacs-list-rows--ends :first) '(200 . 200))))))

;; Defect: a jump takes the windows for moved since a draw cut short before it,
;; and puts its own back on the row it left, or on none.
(ert-deftest romacs-list-rows-a-jump-after-a-draw-cut-short-gets-there ()
  (dolist (jump '(romacs-list-rows-show-last romacs-list-rows-last))
    (pcase-let ((`(,_ ,_ ,_ ,this ,other)
                 (romacs-list-rows-cut-tests--cut
                  '("id-00125" "id-00150") nil
                  (lambda ()
                    (interactive)
                    (should (eq 'cut (condition-case nil (romacs-list-rows-redraw t) (quit 'cut))))
                    (romacs-list-next)
                    (funcall jump))
                  'quit 1)))
      (ert-info ((format "%s" jump))
        (should (equal this "id-00179"))
        (should (member other '("id-00150" nil)))))))

;; Defect: once a source is shown and none of its rows is drawn, no window has a
;; place, and whatever asks for the list then forgets where the others were, or
;; takes the text of the source before for its rows.
(ert-deftest romacs-list-rows-a-source-cut-short-keeps-each-windows-place ()
  (cl-labels ((id (n) (format "id-%05d" (% (+ n 10) 180))) ; Row N's in the new source, which has it last first.
              (now (spot) (let ((n (string-to-number (substring (car spot) 3)))) `(,(id n) ,(- 179 n) . ,(cddr spot)))))
    (pcase-dolist (`(,what ,end . ,next)
                   `(("nothing" nil . ,#'ignore)
                     ("a refresh" nil . ,(lambda (_) (romacs-list-rows-show romacs-list-rows--source nil t)))
                     ("back to a place" nil . ,#'funcall)
                     ("back to one kept since" nil . ,(lambda (_)
                                                        (let ((back (romacs-list-rows-keep-place (selected-window))))
                                                          (romacs-list-rows--freshen t)
                                                          (goto-char (point-min))
                                                          (set-window-point nil (point))
                                                          (funcall back))))
                     ("the last row" 0 . ,(lambda (_) (romacs-list-rows-show-last)))))
      (dolist (on '((175 125) (125 175)))
        (pcase-let ((`(,_ ,_ ,_ ,this ,other)
                     (romacs-list-rows-cut-tests--cut
                      (mapcar (lambda (n) (format "id-%05d" n)) on) nil
                      (lambda ()
                        (interactive)
                        (let* ((back (romacs-list-rows-keep-place (selected-window) #'now)) (cut t)
                               (rows (romacs-rows-sequence (vconcat (cl-loop for n from 179 downto 0 collect (vector (id n) (format "row %d" n))))))
                               (source (romacs-rows-source (lambda (&rest args) (if cut (signal 'quit '("new")) (apply #'romacs-rows-ask rows args)))
                                                           :key (romacs-rows-source-key rows)))
                               (spots (cl-loop for (where . spot) in (cdr (romacs-list-rows-spots))
                                               ;; Its window can show another list as this one is drawn.
                                               unless (and (eq next #'funcall) (eq where (selected-window)))
                                               collect (cons where (now spot)))))
                          (should (equal '("new") (condition-case err (romacs-list-rows-show source nil (cons :windows spots)) (quit (cdr err)))))
                          (should-not (romacs-list-row))
                          (setq cut nil)
                          (setq-local romacs-list-rows-limit 1000)
                          (funcall next back)
                          (romacs-list-rows--freshen t)
                          (romacs-list-rows-grow)))
                      'quit -1)))
          (ert-info ((format "%s, windows on %s" what on))
            (should (equal (list this other) (list (id (or end (car on))) (id (cadr on)))))))))))

(provide 'romacs-list-rows-cut-tests)
;;; romacs-list-rows-cut-tests.el ends here
