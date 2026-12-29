;;; romacs-list-rows-print.el --- A source's rows as a list's lines  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The lines of a list of a source's rows (romacs-list-rows.el): its columns
;; fitted to a width, and a page of rows inserted.  Rows print natively
;; (`romacs-insert-rows'); a row that takes Lisp prints in Lisp, the same.

;;; Code:

(require 'cl-lib)
(require 'romacs-list)
(require 'romacs-rows)
(require 'romacs-truncate)
(require 'tabulated-list)

(defconst romacs-list-rows--widest 10000 "The most columns a column fills.")

(defconst romacs-list-rows--empty-cell most-positive-fixnum
  "An index beyond the end of any row, for the empty gutter.")

(defvar-local romacs-list-rows-padding 0
  "Number of spaces before the first column of every row and the header.")

(defvar-local romacs-list-rows-after-insert-functions nil
  "Hook called with the start and end of each newly inserted page.")

(defvar-local romacs-list-rows-after-install-functions nil
  "Hook called with the page stamp when a new page replaces the displayed rows.
Runs after the rows, header and columns are installed, before placing windows.")

(defvar-local romacs-list-rows-columns nil
  "The list's columns: each (NAME CELL WIDTH . PROPS).  CELL is the index
in a row of the column's cell: a string, an integer or nil.  WIDTH is its
columns, or `fill' for what the others leave, or nil, the last, for as many as
it takes.  PROPS are :align, `right' or `left', :face and :gap, the
spaces before the next column (default 1).  With :elide display the
ellipsis displays the original tail, retaining its text and face.
In `romacs-list-rows-table-mode'
give each column a distinct name and, to make it sortable, a :sort key
as the source's :order takes it.")

(defvar-local romacs-list-rows-fit-columns-function nil
  "Optional function of the available width returning columns for a new page.
It can use the requested view to fit the sorted column.  The list installs
the returned columns when replacing its displayed rows.")

(defvar-local romacs-list-rows--source nil "The source whose rows the list shows.")
(defvar-local romacs-list-rows--printed nil "The columns as `romacs-insert-rows' takes them.")

(defvar-local romacs-list-rows--header-function nil
  "Function of the fitted columns returning the table's header line.")

(defun romacs-list-rows-source ()
  "Return the current list's source, or nil after retirement."
  romacs-list-rows--source)

(defun romacs-list-rows--subscribe (source changed)
  "Switch to SOURCE, calling CHANGED with the buffer and changed IDs."
  (let ((buffer (current-buffer)))
    (when romacs-list-rows--source (romacs-rows-unlisten romacs-list-rows--source buffer))
    (setq romacs-list-rows--source source)
    (when source (romacs-rows-listen source buffer (lambda (ids) (funcall changed buffer ids))))))

(defun romacs-list-rows--help-echo (window object pos)
  "Show the full text of the cell at POS in OBJECT in WINDOW."
  (with-current-buffer (if (bufferp object) object (window-buffer window))
    (let* ((string (and (stringp object) object))
           (name (get-text-property pos 'tabulated-list-column-name string))
           (row (get-text-property pos 'romacs-list-row string))
           (cell (cadr (assoc name romacs-list-rows-columns))))
      (when (and (natnump cell) (< cell (length row)))
        (format "%s: %s" name (or (elt row cell) ""))))))

(defun romacs-list-rows--spec (columns width)
  "COLUMNS, WIDTH in all, as `romacs-insert-rows' takes them."
  (let* ((padding romacs-list-rows-padding)
         (left (- width padding)) fill
         (fitted (and (> padding 0)
                      (list (vector romacs-list-rows--empty-cell padding nil nil '(:gap 0))))))
    (while columns
      (pcase-let* ((`(,name ,cell ,size . ,props) (pop columns))
                   (gap (if columns (min romacs-list-rows--widest (max 0 (or (plist-get props :gap) 1))) 0))
                   (fixed (and (numberp size) (min romacs-list-rows--widest size)))
                   (face (plist-get props :face))
                   (options `(:gap ,gap
                              ,@(and (eq (plist-get props :elide) 'display) '(:elide display))
                              :under (,@(when romacs-list-rows--header-function
                                          '(help-echo romacs-list-rows--help-echo))
                                      ,@(and face (list 'face face)))
                              ,@(when romacs-list-rows--header-function
                                  `(:whole (tabulated-list-column-name ,name)))))
                   (column (vector cell fixed (plist-get props :align) nil options)))
        (when (eq size 'fill) (push column fill))
        (cl-decf left (+ (or fixed 0) gap))
        (push column fitted)))
    (dolist (column fill) (aset column 1 (max 8 left)))
    (setq fitted (nreverse fitted))
    (when romacs-list-rows--header-function
      (let ((x padding) (rest (if (> padding 0) (cdr fitted) fitted)))
        (while (cdr rest)
          (let* ((column (car rest)) (options (aref column 4)))
            (setq rest (cdr rest) x (+ x (aref column 1) (plist-get options :gap)))
            (aset column 4 (plist-put options :pad `(display (space :align-to (,x . width)))))))))
    (vconcat fitted)))

(defun romacs-list-rows--layout (width)
  "Prepare the columns, print specification and header for WIDTH together."
  (let* ((romacs-list-rows-columns
          (if romacs-list-rows-fit-columns-function
              (funcall romacs-list-rows-fit-columns-function width)
            romacs-list-rows-columns))
         (printed (romacs-list-rows--spec romacs-list-rows-columns width)))
    (list romacs-list-rows-columns printed
          (and romacs-list-rows--header-function (funcall romacs-list-rows--header-function printed)))))

(defun romacs-list-rows--properties ()
  "The properties of a row's whole line, as `romacs-insert-rows' takes them."
  `((romacs-list-id . ,(romacs-rows-source-id romacs-list-rows--source)) (romacs-list-row . t)))

(defun romacs-list-rows--cell (text width align options)
  "TEXT in WIDTH columns as `romacs-insert-rows' prints a cell."
  (let* ((text (string-replace "\n" " " (string-replace "\t" " " (cond ((stringp text) text) ((null text) "") (t (format "%s" text))))))
         (text (copy-sequence text)))
    ;; What has no width of its own.
    (remove-text-properties 0 (length text) '(composition nil) text)
    (when (and width (> (string-width text) width))
      (setq text (if (eq (plist-get options :elide) 'display)
                     (tabulated-list--elide text width)
                   (romacs-truncate text width))))
    (let ((pad (make-string (max 0 (- (or width 0) (string-width text))) ?\s)))
      (when-let* ((under (plist-get options :under)))
        (setq text (tabulated-list--under text under)))
      (let ((cell (concat (if (eq align 'right) (concat pad text) (concat text pad))
                          (make-string (plist-get options :gap) ?\s))))
        (add-text-properties (if (eq align 'right) (+ (length pad) (length text)) (length text))
                             (length cell) (plist-get options :pad) cell)
        (add-text-properties 0 (length cell) (plist-get options :whole) cell)
        cell))))

(defun romacs-list-rows--line (row)
  "ROW's line, in Lisp: what `romacs-insert-rows' would insert.  A row that
cannot be printed says why."
  (let ((id (romacs-rows-id romacs-list-rows--source row)))
    (propertize
     (concat (condition-case err
                 (mapconcat (pcase-lambda (`[,cell ,width ,align ,_ ,options])
                              (romacs-list-rows--cell (and (< cell (length row)) (elt row cell)) width align options))
                            romacs-list-rows--printed "")
               (error (string-replace "\n" " " (format "%S: %s" id (error-message-string err)))))
             "\n")
     'romacs-list-id id 'romacs-list-row row)))

(defun romacs-list-rows--insert (page &optional before)
  "Insert PAGE's rows at point, BEFORE the markers there or after: all of
them or, on an error or a quit, none.  Once all are, quits are inhibited in
the caller's binding of `inhibit-quit', for it to note what came."
  (let* ((rows (plist-get page :rows)) (at (or (plist-get page :start) 0))
         (end (if (plist-get page :n) (+ at (plist-get page :n)) (length rows)))
         (from (point)) (done nil))
    ;; A list's, no more than these: all of what is passed is read.
    (when (listp rows) (setq rows (take (- end at) (nthcdr at rows)) end (- end at) at 0))
    (unwind-protect
        (progn
          (romacs-list-insert-rows rows romacs-list-rows--printed (romacs-list-rows--properties)
                                   (lambda (row)
                                     (funcall (if before #'insert-before-markers #'insert) (romacs-list-rows--line row)))
                                   at (- end at) (truncate-string-ellipsis) before)
          (when romacs-list-rows-after-insert-functions
            (save-excursion
              (run-hook-with-args 'romacs-list-rows-after-insert-functions from (point))))
          (setq inhibit-quit t done t))
      (unless done (delete-region from (point))))))

(defun romacs-list-rows--size (page)
  "How many rows PAGE has."
  (or (plist-get page :n) (length (plist-get page :rows))))

(defun romacs-list-rows--end (page last)
  "(ID . KEY) of PAGE's first row, or its LAST; ID nil for a page of none."
  (let ((size (romacs-list-rows--size page)))
    (cons (and (> size 0)
               (romacs-rows-id romacs-list-rows--source
                               (elt (plist-get page :rows) (+ (or (plist-get page :start) 0) (if last (1- size) 0)))))
          (plist-get page (if last :last :first)))))

(provide 'romacs-list-rows-print)
;;; romacs-list-rows-print.el ends here
