;;; romacs-list-rows-held-tests.el --- Tests of how much of a list is text  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'romacs-list-rows)

(defmacro romacs-list-rows-held-tests--with (&rest body)
  "BODY in a window's list of 3000 rows, 300 of them ahead, once it rests."
  (declare (indent 0) (debug t))
  `(let ((buffer (generate-new-buffer " *list-rows-held*")) (romacs-list-rows-ahead 300))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (set-window-buffer (selected-window) buffer)
           (with-current-buffer buffer
             (romacs-list-rows-mode)
             (setq-local romacs-list-rows-columns '(("Id" 0 6) ("Title" 1 fill)) romacs-list-rows-slice 100)
             (cl-letf (((symbol-function 'romacs-list-rows--schedule) #'ignore))
               (romacs-list-rows-show (romacs-rows-sequence
                                       (vconcat (cl-loop for i below 3000 collect (vector i (format "title %04d" i))))))
               (romacs-list-rows-held-tests--idle)
               ,@body)))
       (kill-buffer buffer))))

(defun romacs-list-rows-held-tests--idle ()
  "Take every turn an idle Romacs would."
  (let ((turns 0))
    (while (or (romacs-list-rows--drawable-p) (romacs-list-rows--growable-p))
      (should (< (cl-incf turns) 1000))
      (romacs-list-rows--turn (current-buffer)))))

(defun romacs-list-rows-held-tests--ids ()
  "The first and the last row there is text of, and how many."
  (let ((ids (mapcar (lambda (row) (plist-get row :id)) (romacs-list-shown-rows))))
    (list (car ids) (car (last ids)) (length ids))))

(defun romacs-list-rows-held-tests--note ()
  "The text's last line, if it is no row."
  (save-excursion
    (goto-char (1- (point-max)))
    (and (not (get-text-property (pos-bol) 'romacs-list-row)) (buffer-substring-no-properties (pos-bol) (pos-eol)))))

(ert-deftest romacs-list-rows-rest-some-way-past-the-window-and-go-on ()
  (romacs-list-rows-held-tests--with
    (pcase-let ((`(,first ,last ,held) (romacs-list-rows-held-tests--ids)))
      (should (= first 0))
      (should (< 300 last 700))
      (should (equal (romacs-list-rows-held-tests--note) (format "⋯ %d rows shown, more below as you get there" held)))
      (should-not (cdr (romacs-list-rows-held)))
      ;; Not for a move with enough ahead of it, but for one that nears the end.
      (romacs-list-next 5)
      (should-not (romacs-list-rows--growable-p))
      (romacs-list-goto last)
      (set-window-point nil (point))
      (romacs-list-rows-held-tests--idle)
      (should (< (+ last 299) (nth 1 (romacs-list-rows-held-tests--ids)) (+ last 700)))
      (should (= (plist-get (romacs-list-row) :id) last)))))

(ert-deftest romacs-list-rows-an-end-is-shown-without-the-rows-between ()
  (romacs-list-rows-held-tests--with
    (call-interactively #'romacs-list-rows-last)
    (should (= (plist-get (romacs-list-row) :id) 2999))
    (romacs-list-rows-held-tests--idle)
    (should (< 2000 (car (romacs-list-rows-held-tests--ids))))
    (should (string-suffix-p "more above as you get there" (romacs-list-rows-held-tests--note)))
    (call-interactively #'romacs-list-rows-first)
    (should (equal (car (romacs-list-rows-held-tests--ids)) 0))
    (should (= (plist-get (romacs-list-row) :id) 0))))

(ert-deftest romacs-list-rows-asked-for-whole-are-all-there ()
  "Marked to be copied, or grown to."
  (romacs-list-rows-held-tests--with
    (call-interactively #'romacs-list-rows-mark-whole)
    (should (equal (romacs-list-rows-held-tests--ids) '(0 2999 3000)))
    (should-not (romacs-list-rows-held-tests--note))
    (should (= (count-lines (region-beginning) (region-end)) 3000)))
  (romacs-list-rows-held-tests--with
    (romacs-list-rows-goto 2500)
    (should (= (plist-get (romacs-list-row) :id) 2499))))

(ert-deftest romacs-list-rows-a-region-to-the-end-has-every-row ()
  (romacs-list-rows-held-tests--with
    (let ((transient-mark-mode t))
      (romacs-list-next 3)
      (push-mark (point) t t)
      (call-interactively #'romacs-list-rows-last)
      (should (= (plist-get (romacs-list-row) :id) 2999))
      (should (= (count-lines (region-beginning) (region-end)) 2996)))))

(ert-deftest romacs-list-rows-another-window-gets-its-row-back-after-a-jump ()
  "No key waits for the rows between: they come while Romacs is idle."
  (romacs-list-rows-held-tests--with
    (let ((other (split-window)) (romacs-list-rows--budget 0))
      (set-window-point other (save-excursion (romacs-list-goto 40) (point)))
      (call-interactively #'romacs-list-rows-last)
      (should (= (plist-get (romacs-list-row) :id) 2999))
      (should (< (car (romacs-list-rows-held)) 1000))
      (romacs-list-rows-held-tests--idle)
      (should (= (plist-get (romacs-list-row) :id) 2999))
      (should (= (get-text-property (window-point other) 'romacs-list-id) 40)))))

(ert-deftest romacs-list-rows-drawn-again-bring-a-far-window-its-row ()
  "What it waits for comes, however far."
  (romacs-list-rows-held-tests--with
    (let ((other (split-window)))
      (romacs-list-rows-grow)
      (set-window-point other (save-excursion (romacs-list-goto 2400) (point)))
      (romacs-list-rows-redraw)
      (romacs-list-rows-held-tests--idle)
      (should (= (get-text-property (window-point other) 'romacs-list-id) 2400)))))

;; Defect: a few rows are jumped over too, and the list then ends in the middle.
(ert-deftest romacs-list-rows-an-end-not-far-has-the-rows-between ()
  (romacs-list-rows-held-tests--with
    (romacs-list-rows-show (romacs-rows-sequence (vconcat (cl-loop for i below 400 collect (vector i "title")))))
    (setq-local romacs-list-rows-ahead 5000)
    (should-not (cdr (romacs-list-rows-held)))
    (call-interactively #'romacs-list-rows-last)
    (should (equal (romacs-list-rows-held-tests--ids) '(0 399 400)))))

(defun romacs-list-rows-held-tests--quits-at (nth command)
  "Call COMMAND, quit in the NTH print of rows; return whether it was."
  (let ((insert (symbol-function 'romacs-insert-rows)) (calls 0))
    (condition-case nil
        (cl-letf (((symbol-function 'romacs-insert-rows)
                   (lambda (&rest args) (if (= (cl-incf calls) nth) (signal 'quit nil) (apply insert args)))))
          (call-interactively command)
          nil)
      (quit t))))

;; Defect: after C-g in a jump the list never goes on, or the quit is lost.
(ert-deftest romacs-list-rows-a-jump-quit-goes-on ()
  (dolist (nth '(1 2))
    (romacs-list-rows-held-tests--with
      (let ((two (split-window)) (romacs-list-rows--budget 1))
        (set-window-point two (save-excursion (romacs-list-goto 200) (point)))
        (should (romacs-list-rows-held-tests--quits-at nth #'romacs-list-rows-last))
        ;; The next command, and an idle Romacs.
        (run-hooks 'pre-command-hook)
        (romacs-list-next)
        (run-hooks 'post-command-hook)
        (should-not romacs-list-rows--due)
        ;; With this set, no turn is arranged.
        (should-not (eq romacs-list-rows--rests t))
        (romacs-list-rows-held-tests--idle)
        (should (= (get-text-property (window-point two) 'romacs-list-id) 200))
        (call-interactively #'romacs-list-rows-last)
        (should (= (plist-get (romacs-list-row) :id) 2999))
        (romacs-list-rows-first)
        (should (= (plist-get (romacs-list-row) :id) 0))))))

;; Defect: a window that waits for its row stands on one nobody went to there.
(ert-deftest romacs-list-rows-a-window-a-jump-leaves-is-on-no-row ()
  (dolist (jump '(romacs-list-rows-last romacs-list-rows-first))
    (romacs-list-rows-held-tests--with
      (let ((two (split-window)) (romacs-list-rows--budget 0) (row (lambda (w) (get-text-property (save-excursion (goto-char (window-point w)) (pos-bol)) 'romacs-list-id))))
        (when (eq jump 'romacs-list-rows-first) (romacs-list-rows-last))
        (let ((there (if (eq jump 'romacs-list-rows-first) 2950 40)))
          (set-window-point two (save-excursion (romacs-list-goto there) (point)))
          (call-interactively jump)
          (let ((turns 0))
            (while (not (eql (funcall row two) there))
              (should-not (funcall row two))
              (should (romacs-list-pending-p two))
              (should (< (cl-incf turns) 1000))
              (romacs-list-rows--turn (current-buffer))))
          (should-not (romacs-list-pending-p two)))))))

;; Defect: a list at the most rows it holds is marked as if it were whole.
(ert-deftest romacs-list-rows-marked-as-far-as-it-goes-says-so ()
  (romacs-list-rows-held-tests--with
    (dolist (case '((1000 . t) (1000000)))
      (let ((romacs-list-rows-limit (car case)) (said nil))
        (cl-letf (((symbol-function 'message) (lambda (&rest args) (when (car args) (push (apply #'format args) said)))))
          (call-interactively #'romacs-list-rows-mark-whole))
        (should (eq (cdr case) (and (string-prefix-p "Marked the 1" (or (car said) "")) t)))))))

;; Defect: Evil's keys go to the ends of the text.
(ert-deftest romacs-list-rows-evil-goes-to-the-lists-ends ()
  (romacs-list-rows-held-tests--with
    (cl-flet ((goes (command &optional n) (let ((current-prefix-arg n)) (call-interactively (command-remapping command)) (plist-get (romacs-list-row) :id))))
      (should (= (goes 'evil-goto-line) 2999))
      (should (= (goes 'evil-goto-first-line) 0))
      (should (= (goes 'evil-goto-line 2500) 2499)))))

;; Defect: past the most rows a list holds, a row asked for by number is another.
(ert-deftest romacs-list-rows-a-row-by-number-is-that-one-at-the-limit ()
  (romacs-list-rows-held-tests--with
    (setq-local romacs-list-rows-limit 1000)
    (dolist (case '((2500 . 2499) (20 . 19) (1500 . 1499) (999 . 998) (9999 . 2999) (1 . 0)))
      (romacs-list-rows-goto (car case))
      (should (equal case (cons (car case) (plist-get (romacs-list-row) :id)))))
    (romacs-list-rows-last)
    (romacs-list-rows-goto 20)
    (should (= (plist-get (romacs-list-row) :id) 19))))

(provide 'romacs-list-rows-held-tests)
;;; romacs-list-rows-held-tests.el ends here
