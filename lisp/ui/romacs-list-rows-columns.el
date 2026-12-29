;;; romacs-list-rows-columns.el --- Column commands for paged tables  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A table is a list of a source's rows.  The source orders the rows,
;; including those not yet shown.  The header follows the fitted widths
;; of the page that was drawn, not the one still being asked for.

;;; Code:

(require 'romacs-list-rows)
(require 'tabulated-list)

(defun romacs-list-rows--sort-key (column)
  "COLUMN's key in the source's order, or nil if it cannot sort."
  (plist-get (nthcdr 3 column) :sort))

(defun romacs-list-rows--sort-column (column &optional window)
  "Order by COLUMN, reversing the current order on a second click.
With nil, return to the source's own order.  Show WINDOW's row first."
  (let* ((view (romacs-list-rows-view))
         (last (car (plist-get view :order)))
         (key (romacs-list-rows--sort-key column))
         (reverse (and (equal key (car last)) (eq (cdr last) 'asc)))
         (order (and key (list (cons key (if reverse 'desc 'asc))))))
    (when (and column (not key)) (user-error "Cannot sort by %s" (car column)))
    (romacs-list-rows--set-view (plist-put (copy-sequence view) :order order)
                                (romacs-list-rows--window-spots (or window t)) 'sort)))

(defun romacs-list-rows-set-order (order)
  "Show the current view from its first row in explicit source ORDER."
  (romacs-list-rows--set-view (plist-put (copy-sequence (romacs-list-rows-view)) :order order) nil))

(defun romacs-list-rows--current-column ()
  "The column containing point, including its padding and gap."
  (or (assoc (get-text-property (point) 'tabulated-list-column-name) romacs-list-rows-columns)
      (user-error "No column here")))

(defun romacs-list-rows-sort (&optional n)
  "Sort by the column at point, or column N counting from zero.
Repeat to reverse the order.
With -1 or a bare minus, restore the source's default order."
  (interactive "P" romacs-list-rows-table-mode)
  (romacs-list-rows--sort-column
   (cond ((null n) (romacs-list-rows--current-column))
         ((or (eq n '-) (equal n -1)) nil)
         ((and (natnump n) (< n (length romacs-list-rows-columns))) (nth n romacs-list-rows-columns))
         (t (user-error "Invalid column number")))))

(defun romacs-list-rows-col-sort (event)
  "Sort by the header label clicked in EVENT."
  (interactive "e" romacs-list-rows-table-mode)
  (let ((pos (event-start event)))
    (with-current-buffer (window-buffer (posn-window pos))
      (when-let* (((derived-mode-p 'romacs-list-rows-table-mode))
                  (column (assoc (tabulated-list--clicked-column pos) romacs-list-rows-columns)))
        (romacs-list-rows--sort-column column (posn-window pos))))))

(defvar-keymap romacs-list-rows--sort-button-map
  "<header-line> <mouse-1>" #'romacs-list-rows-col-sort
  "<header-line> <mouse-2>" #'romacs-list-rows-col-sort
  "<follow-link>" 'mouse-face)

(defun romacs-list-rows--header (printed)
  "Header line for PRINTED, the columns of the new page."
  (let* ((order (car (plist-get (romacs-list-rows-view) :order)))
         (sorted (and order (seq-find (lambda (col) (equal (romacs-list-rows--sort-key col) (car order)))
                                     romacs-list-rows-columns)))
         (key (and sorted (cons (car sorted) (eq (cdr order) 'desc))))
         (padding romacs-list-rows-padding)
         (columns (cl-mapcar
                   (pcase-lambda (column `[,_ ,width ,align ,_ ,options])
                     (list (car column) (or width (string-width (car column)))
                           (romacs-list-rows--sort-key column)
                           :pad-right (plist-get options :gap) :right-align (eq align 'right)))
                   romacs-list-rows-columns (if (> padding 0) (substring printed 1) printed))))
    (list "" 'header-line-indent
          (tabulated-list-header-string (vconcat columns) padding key romacs-list-rows--sort-button-map))))

(defun romacs-list-rows-widen-current-column (&optional n)
  "Widen the column at point by N characters (default one).
A manually resized column keeps its new width."
  (interactive "p" romacs-list-rows-table-mode)
  (let* ((column (romacs-list-rows--current-column))
         (i (cl-position column romacs-list-rows-columns))
         (requested (nth 2 column))
         (width (or (and (integerp requested) (min requested romacs-list-rows--widest))
                    (aref (aref romacs-list-rows--printed (if (> romacs-list-rows-padding 0) (1+ i) i)) 1)
                    (string-width (buffer-substring
                                   (or (previous-single-property-change (1+ (point)) 'tabulated-list-column-name nil (pos-bol))
                                       (pos-bol))
                                   (pos-eol)))))
         (columns (copy-tree romacs-list-rows-columns)))
    (setf (nth 2 (nth i columns)) (max 1 (min romacs-list-rows--widest (+ width (or n 1)))))
    (setq romacs-list-rows-columns columns)
    (romacs-list-rows-redraw t)))

(defun romacs-list-rows-narrow-current-column (&optional n)
  "Narrow the column at point by N characters (default one)."
  (interactive "p" romacs-list-rows-table-mode)
  (romacs-list-rows-widen-current-column (- (or n 1))))

(defvar-keymap romacs-list-rows-table-mode-map
  :doc "Column commands in a paged table."
  :parent romacs-list-rows-mode-map
  "S" #'romacs-list-rows-sort
  "}" #'romacs-list-rows-widen-current-column
  "{" #'romacs-list-rows-narrow-current-column
  "M-<left>" #'tabulated-list-previous-column
  "M-<right>" #'tabulated-list-next-column)

(define-derived-mode romacs-list-rows-table-mode romacs-list-rows-mode "Table"
  "A paged list with a sortable header below the pane header.
Set `romacs-list-rows-columns' and call `romacs-list-rows-show'."
  :interactive nil
  (setq-local bidi-paragraph-direction 'left-to-right
              romacs-pane-header t
              romacs-list-rows--header-function #'romacs-list-rows--header))

(provide 'romacs-list-rows-columns)
;;; romacs-list-rows-columns.el ends here
