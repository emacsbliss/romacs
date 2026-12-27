;;; romacs-list-rows-spot.el --- Places in a list's text  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Where a row is in the text of a list of a source's rows
;; (romacs-list-rows.el), and point and windows put there.  Which of the rows
;; are text is noted here; that file adds to them, and asks for those to come.  Before and after the
;; rows a list may show lines of its own, its head and foot
;; (`romacs-list-rows-frame'): they are no rows, and nothing counts, pages or
;; selects them.

;;; Code:

(require 'cl-lib)
(require 'romacs-list)
(require 'romacs-list-rows-print)
(require 'romacs-rows)

(defcustom romacs-list-rows-limit 1000000
  "The most rows a list holds as text.  Past it the list ends in a line
saying how many it holds.  A filtered list may go past it by a slice."
  :type 'natnum
  :group 'romacs-list)

(defvar-local romacs-list-rows--view nil "What it shows of them, as `romacs-rows-ask' takes it.")
(defvar-local romacs-list-rows--ends nil
  "The stretch, a plist: :first and :last, (ID . KEY) of its first and last
row, :less and :more, whether rows come past them, :rows, how many it has,
:stamp, the source's when it was last read, and :since and :read, its stamp
when all of it was and the time: a row read anew alone tells nothing of the
others.  :fill keeps windows still short of rows after a sort.")
(defvar-local romacs-list-rows--spots nil
  "What is to go to a row that has not come yet: each (WHERE . SPOT), WHERE a
window, or for the mark a marker where the mark was left, SPOT as
`romacs-list-rows--spot' has it and, for a window, where it is until then and
the row it falls back on once its own is known to be no more, or nil.")
(defvar-local romacs-list-rows--moved nil "What had moved when the list was drawn: each (WHERE . SPOT).")
(defvar-local romacs-list-rows--asked nil
  "Where the windows and the mark were when the list was asked for: what
moves until it is drawn stays on the row it moved to.")

(defmacro romacs-list-rows--drawing (&rest body)
  "Change the list's text in BODY."
  (declare (indent 0) (debug t))
  `(let ((inhibit-read-only t)) (with-silent-modifications ,@body)))

;;; The head and the foot

(defun romacs-list-rows--from ()
  "Where the rows start: the buffer's start, or its head's end."
  (if (eq (get-text-property (point-min) 'romacs-list-rows-side) 'head)
      (next-single-property-change (point-min) 'romacs-list-rows-side nil (point-max))
    (point-min)))

(defun romacs-list-rows--to ()
  "Where the rows end: the buffer's end, or its foot's start."
  (if (and (> (point-max) (point-min)) (eq (get-text-property (1- (point-max)) 'romacs-list-rows-side) 'foot))
      (previous-single-property-change (point-max) 'romacs-list-rows-side nil (point-min))
    (point-max)))

(defun romacs-list-rows-frame (side text)
  "Show TEXT, whole lines, before the list's rows, SIDE being `head', or
after them, SIDE being `foot'; nil, nothing there.  The rows, and the
windows on them, stay as they are, and so does what shows TEXT already."
  (let* ((head (eq side 'head)) (from (romacs-list-rows--from))
         (beg (if head (point-min) (romacs-list-rows--to))) (end (if head from (point-max)))
         (text (propertize (or text "") 'romacs-list-rows-side side))
         (windows (and head (romacs-list-windows (current-buffer))))
         ;; A window that starts within the head goes on doing so.
         (starts (cl-loop for window in windows for start = (window-start window)
                          when (< beg start from) collect (cons window (count-lines beg start))))
         ;; Without a head yet, the first row is where it goes.  Who waits
         ;; for rows does so from the place it has.
         (first (and head (= beg from) (append (and (= (point) beg) (not (romacs-list-pending-p)) '(nil))
                                               (seq-filter (lambda (window) (and (= (window-point window) beg)
                                                                                 (not (romacs-list-pending-p window))))
                                                           windows)))))
    (unless (equal-including-properties text (buffer-substring beg end))
      (save-excursion
        (goto-char beg)
        (let ((inhibit-read-only t))
          (with-silent-modifications (insert text) (delete-region (point) (+ (point) (- end beg)))))
        (pcase-dolist (`(,window . ,lines) starts)
          (goto-char beg)
          (forward-line lines)
          (set-window-start window (min (point) (romacs-list-rows--from)) t)))
      (dolist (window first)
        (if window (set-window-point window (romacs-list-rows--from)) (goto-char (romacs-list-rows--from)))))))

(defun romacs-list-rows-headed-p (window)
  "Whether WINDOW, which shows this list, starts with its head."
  (and (< (window-start window) (romacs-list-rows--from)) (= (window-vscroll window t) 0)))

(defun romacs-list-rows--to-last ()
  "Move to the last row there is text of that row motion stops on."
  (goto-char (romacs-list-rows--to))
  (forward-line 0)
  (while (and (not (bobp)) (or (eobp) (not (romacs-list--stop-p)))) (forward-line -1)))

(defun romacs-list-rows--off-sides ()
  "Move point off the head or the foot, where a click or a scroll may leave
it, to the row next to it; over the first row show the head."
  (let ((from (romacs-list-rows--from)))
    (when (and (not (romacs-list-pending-p)) (or (> from (point-min)) (< (romacs-list-rows--to) (point-max))) (get-text-property from 'romacs-list-row))
      (cond ((< (point) from) (goto-char from) (romacs-list--to-stop))
            ((>= (point) (romacs-list-rows--to)) (romacs-list-rows--to-last)))
      (when (and (= (pos-bol) from) (eq (window-buffer) (current-buffer)) (> (window-start) from))
        (set-window-start nil (point-min) t)))))

(defun romacs-list-rows--page-size ()
  "The rows a list's first page has: what its windows show, twice."
  (min (max 1 romacs-list-rows-limit)
       (* 2 (apply #'max 30 (mapcar #'window-body-height (romacs-list-windows (current-buffer)))))))

(defun romacs-list-rows--laid-out-p ()
  "Whether the list is text, laid out as it would be now."
  (let ((width (romacs-list-columns (current-buffer))))
    (and romacs-list-rows--ends (eql romacs-list-drawn-width width)
         (equal romacs-list-rows--printed (romacs-list-rows--spec romacs-list-rows-columns width)))))

;;; Places

(defun romacs-list-rows--top ()
  "Point, and the list's windows, at the first row, its head over it."
  (romacs-list-rows--place (romacs-list-rows--from))
  (when (> (romacs-list-rows--from) (point-min))
    (dolist (window (romacs-list-windows (current-buffer))) (set-window-start window (point-min) t))))

(defun romacs-list-rows--place (position)
  "Point, and the list's windows, at POSITION, or the stop nearest it."
  (goto-char position)
  (romacs-list--to-stop)
  (dolist (window (romacs-list-windows (current-buffer))) (set-window-point window (point))))

(defun romacs-list-rows--windows-to-stops ()
  "Move each window showing the list off a row that is no stop."
  (dolist (window (romacs-list-windows (current-buffer)))
    (set-window-point window (save-excursion (goto-char (window-point window)) (romacs-list--to-stop) (point)))))

(defun romacs-list-rows--here-p (where)
  "Whether WHERE is as it was left: a window that shows the list, a marker
the mark is still at."
  (if (markerp where) (and (eq (marker-buffer where) (current-buffer)) (equal (mark t) (marker-position where)))
    (and (window-live-p where) (eq (window-buffer where) (current-buffer)))))

(defun romacs-list-rows--find (id from to)
  "Where in FROM..TO the row named ID starts, or nil."
  (or (text-property-any from to 'romacs-list-id id)
      ;; One read anew is `equal' at most.
      (unless (or (symbolp id) (fixnump id))
        (cl-loop for at = from then (next-single-property-change at 'romacs-list-id nil to)
                 while (< at to)
                 when (equal (get-text-property at 'romacs-list-id) id) return at))))

(defun romacs-list-rows--put (window spot position)
  "Put WINDOW, if it still shows the list, at SPOT, whose row is at
POSITION; return where."
  (pcase-let* ((`(,_ ,_ ,line ,column) spot)
               (`(,position . ,start)
                (save-excursion
                  (goto-char position)
                  (move-to-column (or column 0))
                  (cons (point) (progn (forward-line (- line)) (point))))))
    (when (romacs-list-rows--here-p window)
      (set-window-start window start t)
      (set-window-point window position))
    position))

(defun romacs-list-rows--bol (window)
  "Beginning of WINDOW's current row in this buffer."
  (save-excursion (goto-char (window-point window)) (pos-bol)))

(defun romacs-list-rows--rewrite (at page)
  "Write the line at AT anew as PAGE's row, each window, the mark and point at
its column."
  (let* ((windows (seq-filter (lambda (window) (= (romacs-list-rows--bol window) at)) (romacs-list-windows (current-buffer))))
         (columns (mapcar (lambda (window) (save-excursion (goto-char (window-point window)) (current-column))) windows))
         (column (and (= (pos-bol) at) (current-column)))
         (mark (and (mark t) (save-excursion (goto-char (mark t)) (and (= (pos-bol) at) (current-column))))))
    (save-excursion
      (goto-char at)
      (romacs-list-rows--drawing
        ;; Its newline last: what is on the next line's start stays there.
        (delete-region at (pos-eol))
        (romacs-list-rows--insert page)
        (delete-char 1)))
    (when mark (set-marker (mark-marker) (save-excursion (goto-char at) (move-to-column mark) (point))))
    (when column (goto-char at) (move-to-column column))
    (cl-loop for window in windows for column in columns
             do (set-window-point window (save-excursion (goto-char at) (move-to-column column) (point))))))

;;; What waits for its row

(defun romacs-list-rows--left-p (spot)
  "Whether SPOT is of a window that moved while it waited for its row, or that
shows the list no more."
  (pcase-let ((`(,where ,_ ,_ ,_ ,_ ,at) spot))
    (and at (or (not (romacs-list-rows--here-p where)) (/= at (window-point where))))))

(defun romacs-list-rows--fall-back (waiting)
  "Put the window of WAITING, one of `romacs-list-rows--spots' whose row does
not show, on the row it falls back on, or on the first."
  (pcase-let ((`(,window ,_ ,_ ,_ ,_ ,_ ,fallback) waiting))
    (romacs-list-rows--put window (cdr waiting)
                           (save-excursion
                             (goto-char (or fallback (romacs-list-rows--from)))
                             (romacs-list--to-stop)
                             (pos-bol)))))

(defun romacs-list-rows--wait (spots)
  "Have the windows and the mark of SPOTS wait for their rows.  While more
rows may come a window has no current row (`romacs-list-pending'), and its
point is on none, past them all: nobody chose what is there.  With no more to
come it falls back on another, but goes on waiting, for others to show."
  (let ((more (or (plist-get romacs-list-rows--ends :more) (plist-get romacs-list-rows--ends :less))))
    (setq romacs-list-rows--spots
          (mapcar (pcase-lambda ((and waiting `(,where ,id ,key ,line ,column ,at ,fallback)))
                    (if (not (windowp where)) (list where id key line column)
                      (cond ((or (eq romacs-list-pending t) (not (romacs-list-rows--here-p where))))
                            (more (set-window-point where (romacs-list-rows--to)))
                            (t (romacs-list-rows--fall-back waiting)))
                      (list where id key line column (set-marker (or at (make-marker)) (window-point where)) fallback)))
                  spots)))
  ;; While the whole list waits, none has.
  (unless (eq romacs-list-pending t)
    (setq romacs-list-pending
          (and (or (plist-get romacs-list-rows--ends :more) (plist-get romacs-list-rows--ends :less))
               (cl-loop for (where _ _ _ _ at) in romacs-list-rows--spots when at collect (cons where at))))))

(defun romacs-list-rows--settle (from to &optional exhaust)
  "Put what waits for rows in FROM..TO, but a window that moved since; with
EXHAUST, drop unfound windows once an unfiltered source has both `:more' and
`:less' nil."
  (let ((done (and exhaust romacs-list-rows--ends (not (plist-get romacs-list-rows--view :filter)) (not (plist-get romacs-list-rows--ends :more)) (not (plist-get romacs-list-rows--ends :less)))))
    (romacs-list-rows--wait
     (seq-remove (pcase-lambda ((and whole `(,where . ,spot)))
                   (or (romacs-list-rows--left-p whole) (not (romacs-list-rows--here-p where))
                       (when-let* ((at (romacs-list-rows--find (car spot) from to)))
                         (if (markerp where) (progn (set-marker (mark-marker) (romacs-list-rows--put nil spot at)) (set-marker where nil))
                           (romacs-list-rows--put where spot at)) t)
                       (and done (windowp where) (romacs-list-rows--fall-back whole))))
                 romacs-list-rows--spots))))

(defun romacs-list-rows--settle-windows (base-pos offsets)
  "Have each waiting window of OFFSETS fall back, once its row is known to be no
more, on the one as far from BASE-POS as its own was."
  (romacs-list-rows--wait
   (mapcar (lambda (spot)
             (if-let* (((windowp (car spot))) (off (cdr (assq (car spot) offsets))))
                 (append (take 6 spot)
                         (list (save-excursion
                                 (goto-char base-pos) (forward-line off)
                                 (while (and (not (bobp)) (or (eobp) (not (get-text-property (pos-bol) 'romacs-list-row)))) (forward-line -1))
                                 (copy-marker (pos-bol)))))
               spot))
           romacs-list-rows--spots))
  (romacs-list-rows--settle (point-min) (point-min) t))

(defun romacs-list-rows--filling ()
  "Windows that have not moved since a sort left room for more rows."
  (cl-loop for (window start pos) in (plist-get romacs-list-rows--ends :fill)
           when (and (romacs-list-rows--here-p window)
                     (= pos (window-point window))
                     ;; Redisplay follows a pending point to the end of the page.
                     (or (= start (window-start window)) (romacs-list-pending-p window)))
           collect window))

(defun romacs-list-rows--fill-windows (windows)
  "Fill WINDOWS after a sort, continuing as missing pages arrive."
  (let* ((ends romacs-list-rows--ends)
         (more (plist-get ends :more))
         (waiting nil))
    (dolist (window windows)
      (when (and (romacs-list-rows--here-p window)
                 (or (assq window romacs-list-rows--spots) (romacs-list-fill-window window more))
                 (or more (plist-get ends :less)))
        (push (list window (window-start window) (window-point window)) waiting)))
    (setq romacs-list-rows--ends (plist-put ends :fill waiting))))

(defun romacs-list-rows--marked (spots)
  "SPOTS, each (WHERE . SPOT), as `romacs-list-rows--spots' has them."
  (mapcar (pcase-lambda (`(,where . ,spot)) (cons (if (eq where 'mark) (copy-marker (mark-marker)) where) spot)) spots))

(defun romacs-list-rows--ask-for (spots)
  "Note that the list is asked for with SPOTS, each (WHERE . SPOT), on their
rows: what moves until it is drawn stays there.  Without a row of its source
yet, the rows of SPOTS are where the windows and the mark are, whatever asks."
  (setq romacs-list-rows--asked (cons t (romacs-list-rows--points)))
  (unless romacs-list-rows--ends (setq romacs-list-rows--spots (romacs-list-rows--marked (seq-filter #'car spots)))))

(defun romacs-list-rows--forget-asked ()
  "Have nothing count as moved since a draw that was cut short was asked for."
  (setq romacs-list-rows--asked nil))

(defun romacs-list-rows--await (spots)
  "Put the windows and the mark of SPOTS, or where they have moved since, on
their rows, now or as they come."
  (setq romacs-list-rows--spots
        (romacs-list-rows--marked
         (append romacs-list-rows--moved
                 (seq-remove (lambda (spot) (or (null (car spot)) (assq (car spot) romacs-list-rows--moved)
                                                (and (markerp (car spot)) (assq 'mark romacs-list-rows--moved))))
                             spots)))
        romacs-list-rows--moved nil)
  (romacs-list-rows--settle (point-min) (point-max))
  ;; No region ends at a row that does not show.
  (when (seq-some (lambda (spot) (markerp (car spot))) romacs-list-rows--spots) (deactivate-mark)))

(defun romacs-list-rows--stay ()
  "Wait for no row in a window the user moved, which stays where it is, or closed."
  (when (seq-some #'romacs-list-rows--left-p romacs-list-rows--spots)
    (romacs-list-rows--wait (seq-remove #'romacs-list-rows--left-p romacs-list-rows--spots))))

(defun romacs-list-rows--push-mark ()
  "Leave the mark at point, and have it wait for no other row."
  (push-mark)
  (setq romacs-list-rows--spots (seq-remove (lambda (spot) (markerp (car spot))) romacs-list-rows--spots)))

;;; Where point, the windows and the mark are

(defun romacs-list-rows--spot (&optional window)
  "Where point is, or WINDOW's: (ID KEY LINE COLUMN), its row, how many lines
of the window are above it and its column; nil on no row.  With no KEY, as
some sources give none, it is found as rows come."
  (save-excursion
    (when window (goto-char (window-point window)))
    (when-let* ((ends romacs-list-rows--ends)
                (row (get-text-property (pos-bol) 'romacs-list-row)))
      (let ((key (romacs-list-rows--key row)) (start (and window (window-start window))))
        (list (get-text-property (pos-bol) 'romacs-list-id) key
              (if (and start (<= start (point))) (min (window-body-height window) (count-lines start (pos-bol))) 0)
              (current-column))))))

(defun romacs-list-rows-spot ()
  "The row at point as plain data, for `romacs-list-rows-show' to find it
again in another session, or nil."
  (romacs-list-rows--spot (get-buffer-window nil t)))

(defun romacs-list-rows--request-view (view &optional asked)
  "Use VIEW with new window positions, or restore its pending request ASKED."
  (setq romacs-list-rows--view view romacs-list-rows--asked asked))

(defun romacs-list-rows-view ()
  "The current list's view, including its row filter and order.
Pass it to `romacs-list-rows-show' to show another source the same way."
  romacs-list-rows--view)

(defun romacs-list-rows-at-first-p ()
  "Whether the list's window, or point without one, is on its first row."
  (and (not (plist-get romacs-list-rows--ends :less))
       (let ((window (get-buffer-window nil t)))
         (<= (if window (romacs-list-rows--bol window) (pos-bol)) (romacs-list-rows--from)))))

(defun romacs-list-rows--key (row)
  "The KEY of ROW, point's, where the source gives one for any row."
  (when-let* ((key (romacs-rows-source-key romacs-list-rows--source)))
    (funcall key row (cdr (plist-get romacs-list-rows--ends :first)) (count-lines (romacs-list-rows--from) (pos-bol)))))

(defun romacs-list-rows--points ()
  "Where each window and the mark are: each (WHERE . POSITION)."
  `(,@(when (mark t) `((mark . ,(mark t))))
    ,@(mapcar (lambda (window) (cons window (window-point window))) (romacs-list-windows (current-buffer)))))

(defun romacs-list-rows--moves ()
  "What has moved since the list was asked for, on a row: each (WHERE . SPOT)."
  (let ((asked romacs-list-rows--asked))
    (seq-filter #'cdr
                (mapcar (pcase-lambda (`(,where . ,position))
                          (cons where (and (not (eql position (cdr (assq where asked))))
                                           (if (eq where 'mark) (save-excursion (goto-char position) (romacs-list-rows--spot))
                                             (romacs-list-rows--spot where)))))
                        (and asked (romacs-list-rows--points))))))

(defun romacs-list-rows--window-spots (&optional selected)
  "Every window's spot, the selected one's first (or, but for SELECTED, the
earliest when all windows fit inside `romacs-list-rows-limit'), and the mark's.
When SELECTED is a window, put that window first without selecting it."
  (let* ((windows (romacs-list-windows (current-buffer)))
         (first (if (windowp selected) selected (selected-window)))
         (windows (if (memq first windows) (cons first (delq first windows)) windows))
         (waiting (cl-loop for spot in romacs-list-rows--spots
                           when (and (romacs-list-rows--here-p (car spot)) (not (romacs-list-rows--left-p spot)))
                           collect (take 5 spot)))
         (sorted (and (cdr windows) (not waiting) (not selected)
                      (sort (copy-sequence windows) (lambda (a b) (< (romacs-list-rows--bol a) (romacs-list-rows--bol b))))))
         (windows (if (and sorted (< (count-lines (romacs-list-rows--bol (car sorted))
                                                  (romacs-list-rows--bol (car (last sorted))))
                                     romacs-list-rows-limit)) sorted windows)))
    (seq-filter #'cdr
                `(,@(if windows (mapcar (lambda (w) (cons w (or (cdr (assq w waiting)) (romacs-list-rows--spot w)))) windows)
                      (list (cons nil (romacs-list-rows--spot))))
                  ,@(when (and (mark t) (not (seq-some (lambda (spot) (markerp (car spot))) waiting)))
                      (list (cons 'mark (save-excursion (goto-char (mark t)) (romacs-list-rows--spot)))))
                  ,@(seq-remove (lambda (spot) (memq (car spot) windows)) waiting)))))

(defun romacs-list-rows--others ()
  "The spots of the mark and of every window but the one a command moves:
the selected one, or without it all that show the list."
  (let* ((windows (romacs-list-windows (current-buffer)))
         (moved (if (memq (selected-window) windows) (list (selected-window)) (cons nil windows))))
    (seq-remove (lambda (spot) (memq (car spot) moved)) (romacs-list-rows--window-spots))))

(defun romacs-list-rows-spots ()
  "Where each window showing the list is, for `romacs-list-rows-show' to put
them back once other rows have shown."
  (cons :windows (romacs-list-rows--window-spots)))

(provide 'romacs-list-rows-spot)
;;; romacs-list-rows-spot.el ends here
