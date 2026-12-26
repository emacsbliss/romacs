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

(provide 'romacs-list-rows-held-tests)
;;; romacs-list-rows-held-tests.el ends here
