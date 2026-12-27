;;; romacs-list-rows-held.el --- How many of a list's rows are text  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; How far the text of a list of a source's rows (romacs-list-rows.el)
;; reaches, and how far it is to.  While Romacs is idle rows come until
;; `romacs-list-rows-ahead' of them are text on either side of every window,
;; and more once one gets near an end.  A command that needs a row farther on
;; has the list grow to it, to every row if need be.  A list that is not
;; whole and rests ends in a line that says so.

;;; Code:

(require 'romacs-list)
(require 'romacs-list-rows-spot)

(defcustom romacs-list-rows-ahead 5000
  "The rows a list has as text on either side of a window, those it has
not come to yet.  A shorter list is all text."
  :type 'natnum
  :group 'romacs-list)

(defconst romacs-list-rows--walk 500 "The rows a jump to an end looks through before it shows the end alone.")

(defvar romacs-list-rows-held-hook nil
  "Run in a list as it is drawn or grows: `romacs-list-rows-held' tells more.")

(defun romacs-list-rows-held ()
  "How many rows the list holds as text, (ROWS . WHOLE), WHOLE when that is
all there are; nil before the first page of what is asked for."
  (when-let* ((ends (and (not (eq romacs-list-pending t)) romacs-list-rows--ends)))
    (cons (plist-get ends :rows) (not (or (plist-get ends :more) (plist-get ends :less))))))

(defun romacs-list-rows--partly (done)
  "What to say of a command that has DONE something to the rows shown alone.
Whether others match is not looked for: a search would wait for that."
  (format "%s the %d rows shown: there may be more" done (or (plist-get romacs-list-rows--ends :rows) 0)))

;;; What comes next

(defun romacs-list-rows--wants (&optional end)
  "Which end can grow next, `more' or `less', or nil: whole, or at its limit.
With END, whether that one can."
  (let ((ends romacs-list-rows--ends))
    (and ends (< (plist-get ends :rows) romacs-list-rows-limit)
         ;; With no KEY to go on from, the source has none yet, and says when.
         (cond ((and (not (eq end 'less)) (plist-get ends :more) (cdr (plist-get ends :last))) 'more)
               ((and (not (eq end 'more)) (plist-get ends :less) (cdr (plist-get ends :first))) 'less)))))

(defun romacs-list-rows--near-p (end)
  "Whether some window is within `romacs-list-rows-ahead' rows of the END,
`more' or `less', of the text: by the text between, at the rows' mean length."
  (let* ((from (romacs-list-rows--from)) (to (romacs-list-rows--to))
         (most (* romacs-list-rows-ahead (- to from))) (rows (plist-get romacs-list-rows--ends :rows)))
    (seq-some (lambda (window)
                (let ((start (window-start window)) (point (window-point window)))
                  (<= (* rows (if (eq end 'more) (- to (max start point)) (- (min start point) from))) most)))
              (romacs-list-windows (current-buffer)))))

(defun romacs-list-rows--idle-end ()
  "Which end grows while Romacs is idle, `more' or `less', or nil: every
window has rows enough around it, and none waits for its own."
  (cond ((seq-some (lambda (spot) (windowp (car spot))) romacs-list-rows--spots) (romacs-list-rows--wants))
        ((and (romacs-list-rows--wants 'more) (romacs-list-rows--near-p 'more)) 'more)
        ((and (romacs-list-rows--wants 'less) (romacs-list-rows--near-p 'less)) 'less)))

(defun romacs-list-rows--full-p ()
  "Whether the list holds as many rows as it may."
  (>= (or (plist-get romacs-list-rows--ends :rows) 0) romacs-list-rows-limit))

(defun romacs-list-rows--far-p ()
  "Whether an end not reached yet is shown by its own page: the list can't
grow there, or no region needs the rows between, which may be many.  Those
another window needs come while Romacs is idle."
  (or (romacs-list-rows--full-p)
      (and (>= (or (plist-get romacs-list-rows--ends :rows) 0) (min romacs-list-rows--walk romacs-list-rows-ahead))
           (not (region-active-p)))))

;;; What the list says of it

(defun romacs-list-rows--unsay ()
  "Remove the line saying the list is not whole."
  (let ((to (romacs-list-rows--to)))
    (when (and (> to (point-min)) (get-text-property (1- to) 'romacs-list-rows-limit))
      (romacs-list-rows--drawing
        (delete-region (save-excursion (goto-char (1- to)) (pos-bol)) to)))))

(defun romacs-list-rows--unfinished ()
  "What the list says when it is not whole and does not go on by itself, or nil."
  (let ((rows (plist-get romacs-list-rows--ends :rows))
        (more (plist-get romacs-list-rows--ends :more)) (less (plist-get romacs-list-rows--ends :less)))
    (cond ((not (and (or more less) (> rows 0))) nil)
          ((romacs-list-rows--full-p) (format "⋯ %d rows shown\n" rows))
          ((and (romacs-list-windows (current-buffer)) (not (romacs-list-rows--idle-end)))
           (format "⋯ %d rows shown, more %s as you get there\n" rows
                   (cond ((not less) "below") ((not more) "above") (t "above and below")))))))

(defun romacs-list-rows--say ()
  "Say there is no row, once none can come, or that the list is not whole;
then run `romacs-list-rows-held-hook'."
  (let ((ends romacs-list-rows--ends)
        ;; Before point, the selected window's too, moves.
        (unfinished (romacs-list-rows--unfinished)))
    (save-excursion
      (goto-char (romacs-list-rows--to))
      (cond (unfinished
             (romacs-list-rows--drawing (insert (propertize unfinished 'face 'shadow 'romacs-list-rows-limit t))))
            ((and (= (plist-get ends :rows) 0) (not (plist-get ends :more)) (not (plist-get ends :less))
                  (= (point) (romacs-list-rows--from)))
             (romacs-list-rows--drawing (romacs-list--insert-empty))))))
  (run-hooks 'romacs-list-rows-held-hook))

(provide 'romacs-list-rows-held)
;;; romacs-list-rows-held.el ends here
