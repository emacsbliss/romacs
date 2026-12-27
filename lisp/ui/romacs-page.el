;;; romacs-page.el --- A screen written as a list of what is on it  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A page is a screen like Mail's home.  Its author says what is on it, in
;; sections of items, and no width, column or colour:
;;
;;   (romacs-page-show
;;    (list (romacs-page-section 'search nil 'field
;;            (list (romacs-page-item '(search) "Search mail")))
;;          (romacs-page-section 'tags "Tags" 'chips
;;            (list (romacs-page-item "tag:travel" "travel" :note "41")))))
;;
;; `romacs-page-replace' changes one section alone.  The kinds are
;;
;;   `field'  something to search with, and quiet lines under it
;;   `chips'  items as wide as their words, many to a line
;;   `cards'  equal cards side by side, the text over the note
;;   `links'  equal places side by side, the note right after the text
;;   `rows'   an item a line, in one card, its note at the right edge
;;
;; The buffer's text is the one record of the page, and the same whatever
;; windows show it: the display wraps it and aligns it in each.  An item is
;; known by its section's key and its own ID, and what is selected is the one
;; at point.  A mode turns on `romacs-page-mode', which has the keys, and sets
;; `romacs-page-open-function', which is called with an item's action, and
;; `romacs-page-draw-function', which shows all of the page.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-list-select)
(require 'romacs-page-draw)
(require 'romacs-ui-card)
(require 'romacs-ui-field-read)
(require 'romacs-working)

;;;; Writing what changed

(defun romacs-page--same (a b from-end)
  "How many characters A and B have in common, properties too, at the start or
FROM-END."
  (let ((low 0) (high (min (length a) (length b))))
    (while (< low high)
      (let ((n (ceiling (+ low high) 2)))
        (if (if from-end (equal-including-properties (substring a (- (length a) n)) (substring b (- (length b) n)))
              (equal-including-properties (substring a 0 n) (substring b 0 n)))
            (setq low n)
          (setq high (1- n)))))
    low))

(defun romacs-page--end (at)
  "Where the item of the text AT ends."
  (or (next-single-property-change at 'romacs-page-item) (point-max)))

(defun romacs-page--start (at)
  "Where the item of the text AT starts."
  (or (previous-single-property-change (1+ at) 'romacs-page-item) (point-min)))

(defun romacs-page--renew (new)
  "Have the item at point say NEW, writing what differs, and go to its end."
  (let* ((beg (point)) (old (buffer-substring beg (romacs-page--end beg))))
    ;; Its name stays the very same, as a run of it is one item.
    (put-text-property 0 (length new) 'romacs-page-item (get-text-property beg 'romacs-page-item) new)
    (unless (equal-including-properties old new)
      (let* ((head (romacs-page--same old new nil))
             (tail (min (romacs-page--same old new t) (- (min (length old) (length new)) head))))
        (goto-char (+ beg head))
        (delete-region (point) (- (+ beg (length old)) tail))
        (insert (substring new head (- (length new) tail)))))
    (goto-char (+ beg (length new)))))

(defun romacs-page--write (beg end texts)
  "Have BEG to END, whole items, say TEXTS, and return where they end.
An item that stays is changed where it differs alone.  Others come and go
in their places."
  (let ((left (make-hash-table :test #'equal)) (end (copy-marker end t)))
    (cl-flet ((name (text) (get-text-property 0 'romacs-page-item text))
              (here () (and (< (point) end) (get-text-property (point) 'romacs-page-item))))
      (dolist (text texts) (puthash (name text) t left))
      (goto-char beg)
      (dolist (text texts)
        ;; What is no more goes, and what was written before its turn came.
        (while (and (< (point) end) (not (gethash (here) left)))
          (delete-region (point) (min end (romacs-page--end (point)))))
        (if (equal (here) (name text)) (romacs-page--renew text) (insert text))
        (remhash (name text) left))
      (delete-region (point) end)
      (set-marker end nil)
      (point))))

(defvar-local romacs-page--torn nil
  "What was not put back, (BEG END . TEXT), as a second quit stopped even that,
or nil: markers around what should say TEXT.")

(defun romacs-page--rewrite (beg end texts)
  "Have BEG to END say TEXTS (`romacs-page--write'), or, when a quit or an
error stops that, what they said before.  What was written is undone alone:
markers and overlays in the rest stay where they are."
  (let* ((torn (cons (copy-marker beg) (cons (copy-marker end t) (buffer-substring beg end)))) (done nil)
         ;; The edits of this write alone, and all: none may be forgotten.
         (buffer-undo-list nil) (edits (prepare-change-group))
         (undo-limit most-positive-fixnum) (undo-strong-limit most-positive-fixnum) (undo-outer-limit nil))
    (unwind-protect (prog1 (romacs-page--write beg end texts) (setq done t))
      ;; What is told of changes may be what failed.
      (let ((inhibit-quit t) (inhibit-modification-hooks t) (before romacs-page--torn))
        (unless done
          ;; A forced quit does not heed `inhibit-quit'.
          (unless before (setq romacs-page--torn torn))
          (cancel-change-group edits)
          (setq romacs-page--torn before))
        (set-marker (car torn) nil)
        (set-marker (cadr torn) nil)))))

(defun romacs-page--items-of (text)
  "TEXT, of whole items, as the texts of each."
  (let ((at 0))
    (cl-loop while (< at (length text))
             collect (substring text at (setq at (or (next-single-property-change at 'romacs-page-item text) (length text)))))))

(defvar-local romacs-page--starts nil
  "Where sections were found last, ((KEY . MARKER) ...): a hint, as the text
says where they are, but reading it to there costs all that is before.")

(defun romacs-page--starts-at (at key)
  "Whether the section KEY starts AT."
  (and (<= (point-min) at) (< at (point-max)) (eq (get-text-property at 'romacs-page-section) key)
       (or (= at (point-min)) (not (eq (get-text-property (1- at) 'romacs-page-section) key)))))

(defun romacs-page--section (key)
  "Where the section KEY is, (BEG . END), or nil."
  (let* ((hint (alist-get key romacs-page--starts))
         (beg (if (and hint (romacs-page--starts-at hint key)) (marker-position hint)
                (text-property-any (point-min) (point-max) 'romacs-page-section key))))
    (when beg
      (if hint (set-marker hint beg) (push (cons key (copy-marker beg t)) romacs-page--starts))
      (cons beg (or (next-single-property-change beg 'romacs-page-section) (point-max))))))

(defun romacs-page--find (name)
  "Where the item NAME, (KEY ID), starts, or nil."
  (when-let* ((section (romacs-page--section (car name))))
    (let ((at (car section)))
      (while (and (< at (cdr section)) (not (equal (get-text-property at 'romacs-page-item) name)))
        (setq at (romacs-page--end at)))
      (and (< at (cdr section)) at))))

(defun romacs-page--place (at)
  "What names the place AT when all is written anew: (NAME . OFFSET), or nil."
  (when-let* ((at (min at (1- (point-max)))) ((>= at (point-min))) (name (get-text-property at 'romacs-page-item)))
    (cons name (- at (romacs-page--start at)))))

(defun romacs-page--content-end (at)
  "End of the item at AT, excluding the separator after a stop."
  (let ((end (romacs-page--end at)))
    (if (and (get-text-property at 'romacs-page-stop) (not (get-text-property (1- end) 'romacs-page-stop)))
        (previous-single-property-change end 'romacs-page-stop)
      end)))

(defun romacs-page--back (place at beg end)
  "Where PLACE is, now that BEG to END were written, or AT, where its text
went, or by that the last item of its section when that ends there.
With nil AT return nil for an item that is gone."
  (pcase place
    ('end end)
    (`((,key . ,id) . ,offset)
     (if-let* ((start (romacs-page--find (cons key id))))
         (min (+ start offset) (1- (romacs-page--content-end start)))
       (if (and at (> at beg) (not (eq (get-text-property at 'romacs-page-section) key))
                (eq (get-text-property (1- at) 'romacs-page-section) key))
           (romacs-page--start (1- at))
         at)))))

(defun romacs-page--change-at (beg end texts)
  "Have BEG to END, whole sections, say TEXTS, all of them or none.
Point, and point and the start of each window that shows the page, stay on
their items.  Those that are outside of BEG to END move as text does."
  (cl-flet ((place (at) (cond ((< at beg) nil) ((or (< at end) (= at end (point-max))) (romacs-page--place at))
                              ;; What follows starts there, and stays with it.
                              ((= at end) 'end))))
    (let ((here (place (point))) (inhibit-read-only t)
          (views (mapcar (lambda (window) (list window (place (window-point window)) (place (window-start window))))
                         (get-buffer-window-list nil nil t))))
      (unwind-protect (setq end (save-excursion (romacs-page--rewrite beg end texts)))
        (let ((inhibit-quit t))
          (when here (goto-char (romacs-page--back here (point) beg end)))
          (pcase-dolist (`(,window ,point ,start) views)
            (when point (set-window-point window (romacs-page--back point (window-point window) beg end)))
            (when start (set-window-start window (romacs-page--back start (window-start window) beg end) t)))
          (set-buffer-modified-p nil))))))

(defun romacs-page-shown-p ()
  "Whether the text is a page's.  Who writes something else in its place, as
why it cannot be read, leaves none of it."
  (save-restriction
    (widen)
    (and (< (point-min) (point-max)) (get-text-property (point-min) 'romacs-page-section) t)))

(defun romacs-page--mend ()
  "Put back what a second quit left torn, unless that is gone since."
  (pcase romacs-page--torn
    (`(,beg ,end . ,text)
     (when (romacs-page-shown-p)
       (romacs-page--change-at (marker-position beg) (marker-position end) (romacs-page--items-of text)))
     (set-marker beg nil)
     (set-marker end nil)
     (setq romacs-page--torn nil))))

(defun romacs-page--change (texts &optional key end)
  "Have the section KEY, or the whole page without one, say TEXTS.
END limits the page when the buffer has other content after it.
Where no page is shown a section waits for all of it.  A page that is narrowed
is written all the same, and stays so."
  (unwind-protect
      (save-restriction
        (widen)
        (romacs-page--mend)
        (when (or (not key) (romacs-page-shown-p))
          (let ((at (if key (romacs-page--section key) (cons (point-min) (or end (point-max))))))
            (unless at (error "The page has no section %S" key))
            ;; A tile needs a newline between rows, but none after the last
            ;; one at EOF.  Otherwise line numbers show an extra empty row.
            (when-let* (((= (cdr at) (point-max))) (tail (last texts)) (tile (car tail))
                        ((get-text-property 0 'romacs-tiles tile)) ((> (length tile) 1)))
              (setcar tail (substring tile 0 -1)))
            (romacs-page--change-at (car at) (cdr at) texts))))
    (romacs-list-highlight)))

(defun romacs-page-from-top (window &optional pixels)
  "Show the page in WINDOW from its top, or PIXELS under that.
A window that shows another buffer, as when the page is hidden, stays as it is."
  (when (eq (window-buffer window) (current-buffer))
    (set-window-start window (point-min) t)
    (set-window-vscroll window (or pixels 0) t)))

(defun romacs-page-show (sections &optional end)
  "Have the current buffer show the page of SECTIONS, those that are not nil.
Leave any text at END and beyond untouched.
A page shown for the first time has its first item selected."
  (let ((texts (mapcan #'romacs-page--drawn (remq nil sections)))
        (fresh (save-restriction (widen) (not (text-property-not-all (point-min) (point-max) 'romacs-page-section nil)))))
    (romacs-page--change texts nil end)
    (when fresh
      (goto-char (or (romacs-page--stop-after (point-min)) (point-min)))
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-point window (point))
        (romacs-page-from-top window))
      (romacs-list-highlight))))

(defun romacs-page-replace (section)
  "Have the page show SECTION in place of its section of that key, alone.
Its items are values: one that was changed in place is not drawn again, so what
an item says now takes a new one.
Nothing happens before `romacs-page-show', or once another text took the
page's place (`romacs-page-shown-p'): show the whole page then."
  (romacs-page--change (romacs-page--drawn section) (romacs-page-section-key section)))

;;;; What is selected

(defun romacs-page--stop-after (at)
  "The first item to stop at from AT on, or nil."
  (text-property-not-all at (point-max) 'romacs-page-stop nil))

(defun romacs-page--stop-before (at)
  "The start of the last item to stop at that is before AT, or nil."
  (let ((end (cond ((= at (point-min)) nil) ((get-text-property (1- at) 'romacs-page-stop) at)
                   (t (previous-single-property-change at 'romacs-page-stop)))))
    (and end (> end (point-min)) (romacs-page--start (1- end)))))

(defun romacs-page-selected ()
  "The start of the selected item: the one at point, else the next to stop at,
else the last, or nil on a page without any.  It is stored nowhere."
  (cond ((get-text-property (point) 'romacs-page-stop) (romacs-page--start (point)))
        ((romacs-page--stop-after (point)))
        ((romacs-page--stop-before (point)))))

(defun romacs-page-selected-name (&optional window)
  "What names the selected item, that of WINDOW if given: (KEY ID), or nil."
  (save-excursion
    (when window (goto-char (window-point window)))
    (when-let* ((at (romacs-page-selected))) (get-text-property at 'romacs-page-item))))

(defun romacs-page--selection (focused &optional window)
  "The selected item as `romacs-list-select-setup' asks for it.
A row in a card has a bar at its left, an only one its card's outline and a chip
or a tile one of its own, all quiet unless FOCUSED.  A chip's fill has the
colour of the page it lies on in a light theme.  None is where the field is
typed in: the keys are that one's."
  (when-let* (((not (romacs-ui-field-typed-p window))) (at (romacs-page-selected)))
    (let* ((stop (get-text-property at 'romacs-page-stop)) (id (get-text-property at 'romacs-page-item))
           (face (if focused (romacs-ui-selected-face) 'romacs-ui-surface-selected-unfocused)))
      (list at (romacs-page--content-end at)
            (pcase stop
              ('row (romacs-ui-inner-row id face (if focused 'romacs-ui-accent 'romacs-ui-muted)))
              ('only-row (romacs-ui-only-row id face))
              ((or 'card 'link)
               (let ((rule (and (eq stop 'card) (plist-get (cdar (last (get-text-property at 'romacs-block))) :rule))))
                 (romacs-ui-tile id stop face rule)))
              (_ (romacs-ui-over-chip (car (last (get-text-property at 'romacs-block))) id face)))))))

;;;; Moving

(defvar-local romacs-page--goal-key nil "A token distinguishing this page's goal columns from another's.")

(defun romacs-page--column ()
  "The column kept through consecutive vertical moves in this window."
  (pcase (window-parameter nil 'romacs-page-goal)
    ((and `(,column ,at . ,key) (guard (and (eq at (point)) (eq key romacs-page--goal-key)))) column)
    (_ (if-let* ((x (car (posn-x-y (posn-at-point))))) (/ (float x) (frame-char-width)) 0.0))))

(defun romacs-page--on-row (from)
  "The item to stop at on the row of the display point is in, the one at point
or the nearest before or after it, or nil.  FROM is none."
  (let* ((beg (save-excursion (vertical-motion 0) (point)))
         (end (save-excursion (if (= (vertical-motion 1) 1) (point) (point-max))))
         (at (if (get-text-property (point) 'romacs-page-stop) (romacs-page--start (point))
               (let ((before (romacs-page--stop-before (point))) (after (romacs-page--stop-after (point))))
                 (cond ((and before (>= before beg)) before) ((and after (< after end)) after))))))
    (and at (/= at from) at)))

(defun romacs-page--step (step column)
  "Move to the next row that has an item to stop at, STEP being 1, or to the
one before, -1, near COLUMN.  Return whether there was one."
  (let ((from (romacs-page-selected)) (found nil))
    (when (and from (if (> step 0) (romacs-page--stop-after (romacs-page--end from)) (romacs-page--stop-before from)))
      (save-excursion
        (goto-char from)
        (while (and (not found) (= (vertical-motion (cons column step)) step))
          (setq found (romacs-page--on-row from))))
      (when found (goto-char found)))))

(defun romacs-page-down (n)
  "Move N rows of items down, as the window has them.
From the last one show what is under it."
  (interactive "p" romacs-page-mode)
  (let ((column (romacs-page--column)) (step (if (< n 0) -1 1)))
    (dotimes (_ (abs n))
      (unless (romacs-page--step step column)
        (cond ((< step 0) (romacs-page-from-top nil))
              ;; Its last line, and not the empty one after that.
              ((not (pos-visible-in-window-p (max (point-min) (1- (point-max))))) (scroll-up 1)))))
    (set-window-parameter nil 'romacs-page-goal `(,column ,(point) . ,romacs-page--goal-key))))

(defun romacs-page-up (n)
  "Move N rows of items up, as the window has them.
From the first one show the start of the page."
  (interactive "p" romacs-page-mode)
  (romacs-page-down (- n)))

(defun romacs-page-right (n)
  "Move N items on, no further than the last."
  (interactive "p" romacs-page-mode)
  (when-let* ((at (romacs-page-selected)))
    (dotimes (_ (abs n))
      (setq at (or (if (> n 0) (romacs-page--stop-after (romacs-page--end at)) (romacs-page--stop-before at)) at)))
    (goto-char at)))

(defun romacs-page-left (n)
  "Move N items back, no further than the first."
  (interactive "p" romacs-page-mode)
  (romacs-page-right (- n)))

(defun romacs-page-next (&optional n)
  "Move N items on, from the last to the first."
  (interactive "p" romacs-page-mode)
  (when-let* ((n (or n 1)) (at (romacs-page-selected)))
    (dotimes (_ (abs n))
      (setq at (if (> n 0) (or (romacs-page--stop-after (romacs-page--end at)) (romacs-page--stop-after (point-min)))
                 (or (romacs-page--stop-before at) (romacs-page--stop-before (point-max))))))
    (goto-char at)))

(defun romacs-page-previous (&optional n)
  "Move N items back, from the first to the last."
  (interactive "p" romacs-page-mode)
  (romacs-page-next (- (or n 1))))

(defun romacs-page-first ()
  "Move to the first item and show the start of the page."
  (interactive nil romacs-page-mode)
  (goto-char (or (romacs-page--stop-after (point-min)) (point-min)))
  (romacs-page-from-top nil))

(defun romacs-page-section-first (&optional last)
  "Move to the first item of the section point is in, or to its LAST."
  (interactive nil romacs-page-mode)
  (when-let* ((at (romacs-page-selected)) (section (romacs-page--section (get-text-property at 'romacs-page-section))))
    (goto-char (if last (romacs-page--stop-before (cdr section)) (romacs-page--stop-after (car section))))))

(defun romacs-page-section-last ()
  "Move to the last item of the section point is in, as to what more there is."
  (interactive nil romacs-page-mode)
  (romacs-page-section-first t))

(defun romacs-page--reach-field ()
  "Show the start of the page if its field is there and out of sight, which
moves point.  Return nil without a field."
  (when (and (romacs-page-shown-p) (get-text-property (point-min) 'romacs-page-field))
    (unless (romacs-ui-field-place (selected-window))
      (romacs-page-first)
      ;; A window too short for that item too would scroll the field off to show it.
      (unless (pos-visible-in-window-p) (goto-char (point-min))))
    t))

(defun romacs-page-last ()
  "Move to the last item."
  (interactive nil romacs-page-mode)
  (goto-char (or (romacs-page--stop-before (point-max)) (point-max))))

;;;; Opening, and what Lisp asks

(defvar-local romacs-page-open-function #'ignore
  "Called with the action of an item to open it, in the page's buffer.")

(defvar-local romacs-page-draw-function nil
  "Shows all of the page (`romacs-page-show') once its text has another size:
the room in its boxes is as large as that.")

(defun romacs-page--zoomed ()
  "Draw the page again, where there is one, in the size the text has now."
  (when (and romacs-page-draw-function (romacs-page-shown-p)) (funcall romacs-page-draw-function)))

(defun romacs-page-open (&optional key id)
  "Open the selected item, or the one of the section KEY that ID names."
  (interactive nil romacs-page-mode)
  (let ((at (if key (romacs-page--find (list key id)) (romacs-page-selected))))
    (if-let* ((action (and at (get-text-property at 'romacs-page-action))))
        (funcall romacs-page-open-function action)
      (user-error "Nothing to open here"))))

(defun romacs-page-open-clicked (event)
  "Open what EVENT, a click, is on.  A field takes no selection."
  (interactive "e" romacs-page-mode)
  (let ((start (event-start event)))
    (select-window (posn-window start))
    (when-let* ((at (posn-point start)) (action (get-text-property at 'romacs-page-action)))
      (when (get-text-property at 'romacs-page-stop) (goto-char (romacs-page--start at)))
      (funcall romacs-page-open-function action))))

(keymap-set romacs-page-field-map "<mouse-1>" #'romacs-page-open-clicked)

(defun romacs-page--part (at part)
  "What the item AT has as its PART, `text' or `note', plain, or nil."
  (when-let* ((beg (text-property-any at (romacs-page--end at) 'romacs-page-part part)))
    (buffer-substring-no-properties beg (next-single-property-change beg 'romacs-page-part nil (romacs-page--end at)))))

(defun romacs-page-items ()
  "The items of the page in order, each (KEY ID TEXT NOTE)."
  (let ((at (point-min)) (items nil))
    (while (< at (point-max))
      (pcase (get-text-property at 'romacs-page-item)
        (`(,key ,id) (push (list key id (romacs-page--part at 'text) (romacs-page--part at 'note)) items)))
      (setq at (romacs-page--end at)))
    (nreverse items)))

(defun romacs-page-goto (key id)
  "Move to the item of the section KEY that ID names, and return where it is,
or nil when there is none.  This choice supersedes the showing window's
saved place, even when made by the function refreshing the page on return."
  (when-let* ((at (romacs-page--find (list key id))))
    (goto-char at)
    (when-let* ((window (get-buffer-window nil t)))
      (romacs-page--put window at))
    (romacs-list-highlight)
    at))

(defun romacs-page-places ()
  "Where point and each window that shows the page are: ((WINDOW . PLACE) ...),
point's own under nil."
  (cons (cons nil (romacs-page--place (point)))
        (mapcar (lambda (window) (cons window (romacs-page--place (window-point window)))) (get-buffer-window-list nil nil t))))

(defvar-local romacs-page--left nil
  "Windows away from this page and their last views, each used once.")

(defun romacs-page--live-views (&optional returned)
  "Read the views of live windows, consuming those of RETURNED."
  (let ((live (seq-filter (lambda (entry) (window-live-p (car entry))) romacs-page--left)))
    (setq romacs-page--left (if returned (seq-remove (lambda (entry) (memq (car entry) returned)) live) live))
    (unless romacs-page--left
      (remove-hook 'window-configuration-change-hook #'romacs-page--live-views t)
      (remove-hook 'window-split-functions #'romacs-page--split t))
    live))

(defun romacs-page--split (source new)
  "Give NEW the view of SOURCE when splitting a window away from the page."
  (when-let* ((view (alist-get source (romacs-page--live-views))))
    (push (cons new view) romacs-page--left)))

(defun romacs-page--put (window at)
  "Place WINDOW explicitly AT, superseding any saved view."
  (when romacs-page--left (romacs-page--live-views (list window)))
  (set-window-point window at))

(defun romacs-page-view (window)
  "The selection and start of WINDOW, for `romacs-page-view-back'.
For a window away from the page, its view when it left, if known."
  (if (not (eq (window-buffer window) (current-buffer))) (alist-get window (romacs-page--live-views))
    (cl-flet ((spot (at) (cons (romacs-page--place at) (copy-marker at))))
      (list (spot (save-excursion
                    (goto-char (window-point window))
                    (or (and (not (get-text-property (point) 'romacs-page-stop)) (romacs-page-selected)) (point))))
            (spot (window-start window))))))

(defun romacs-page-view-back (window view &optional returning)
  "Put WINDOW back on the items of VIEW, as for a change in sight.
When RETURNING to the page, start over if the selected item is gone."
  (cl-flet ((now (spot &optional exact)
              (let ((at (unless exact (marker-position (cdr spot)))))
                (if (car spot) (romacs-page--back (car spot) at (point-min) (point-max)) at))))
    (if-let* ((point (now (car view) returning)))
        (progn (set-window-start window (now (cadr view)) t) (romacs-page--put window point))
      (romacs-page-start window))))

(defun romacs-page-leave (&optional window keep)
  "Remember WINDOW, or all shown windows before another view takes the page.
With KEEP, retain views saved before bringing a search field into sight,
even if the field reader has already closed."
  (when (romacs-page-shown-p)
    (romacs-page--live-views)
    (dolist (pane (if window (list window) (get-buffer-window-list nil nil t)))
      (when (and (eq (window-buffer pane) (current-buffer))
                 (not (and (or keep (romacs-ui-field-typed-p pane)) (assq pane romacs-page--left))))
        (setf (alist-get pane romacs-page--left) (romacs-page-view pane))))
    (when romacs-page--left
      (add-hook 'window-configuration-change-hook #'romacs-page--live-views nil t)
      (add-hook 'window-split-functions #'romacs-page--split nil t))))

(defun romacs-page-start (window)
  "Show the first card or first item in WINDOW, or at point for nil."
  (let ((at (or (text-property-any (point-min) (point-max) 'romacs-page-stop 'card)
                (romacs-page--stop-after (point-min)) (point-min))))
    (when window (romacs-page-from-top window) (romacs-page--put window at))
    (when (or (null window) (eq window (selected-window))) (goto-char at))))

(defun romacs-page-return (&optional window fresh)
  "Restore WINDOW by item, or all windows after another view gives way.
On a FRESH page, start windows without a saved place at the first card."
  (when (or (null window) (and (window-live-p window) (eq (window-buffer window) (current-buffer))))
    (let* ((windows (if window (list window) (get-buffer-window-list nil nil t)))
           (left (romacs-page--live-views windows)))
      (when (or fresh (seq-some (lambda (pane) (assq pane left)) windows))
        (dolist (pane (or windows '(nil)))
          (if-let* ((view (alist-get pane left))) (romacs-page-view-back pane view t)
            (when fresh (romacs-page-start pane))))
        (romacs-list-highlight)))))

(defun romacs-page-goto-from (places key id)
  "Move to the item of the section KEY that ID names, for one that came late:
point, and each window, that is still where PLACES (`romacs-page-places')
has it, a window shown since where that has point.  Nil if there is none."
  (when-let* ((at (romacs-page--find (list key id))))
    (cl-flet ((waits (window now) (equal (romacs-page--place now) (alist-get window places (alist-get nil places)))))
      (dolist (window (get-buffer-window-list nil nil t))
        (when (waits window (window-point window)) (romacs-page--put window at)))
      (when (waits nil (point)) (goto-char at)))
    (romacs-list-highlight)
    t))

(defun romacs-page-heard (key id)
  "Show that something was heard of the work the item of KEY that ID names
tells of, if its state is `running'."
  (save-restriction
    (widen)
    (when-let* ((at (romacs-page--find (list key id)))
                (mark (text-property-not-all at (romacs-page--end at) 'romacs-film nil)))
      (romacs-working-heard mark 4))))

;;;; The mode

(defvar-keymap romacs-page-mode-map
  :doc "Keys of a page.  Its mode has those of what it shows."
  "n" #'romacs-page-down
  "p" #'romacs-page-up
  "<remap> <next-line>" #'romacs-page-down
  "<remap> <previous-line>" #'romacs-page-up
  "<remap> <forward-char>" #'romacs-page-right
  "<remap> <right-char>" #'romacs-page-right
  "<remap> <backward-char>" #'romacs-page-left
  "<remap> <left-char>" #'romacs-page-left
  "<remap> <move-beginning-of-line>" #'romacs-page-section-first
  "<remap> <move-end-of-line>" #'romacs-page-section-last
  "<remap> <beginning-of-buffer>" #'romacs-page-first
  "<remap> <end-of-buffer>" #'romacs-page-last
  "TAB" #'romacs-page-next
  "<backtab>" #'romacs-page-previous
  "RET" #'romacs-page-open
  "<mouse-2>" #'romacs-page-open-clicked
  "<follow-link>" 'mouse-face)

(defconst romacs-page--settings
  '((truncate-lines . nil) (truncate-partial-width-windows . nil) (word-wrap . t)
    (cursor-type . nil) (buffer-undo-list . t)
    (romacs-ui-field-reach-function . romacs-page--reach-field))
  "How a page's buffer shows its text: (VARIABLE . VALUE).")

(defconst romacs-page--hooks
  '((window-record-buffer-functions . romacs-page-leave)
    (window-buffer-change-functions . romacs-page-return)
    (text-scale-mode-hook . romacs-page--zoomed) (romacs-ui-field-reading-hook . romacs-list-highlight))
  "What a page's buffer keeps up with: (HOOK . FUNCTION).")

(defvar-local romacs-page--before nil
  "What a buffer that shows a page for a while had, (FUNCTION . STATES): what
`romacs-list-select-setup' returned, and of each of `romacs-page--settings'
what `buffer-local-restore-state' takes.")

(defun romacs-page--begin ()
  "Have this buffer show its text and what is selected as a page's."
  (let ((states (mapcar (pcase-lambda (`(,variable . ,_)) (list variable (local-variable-p variable) (symbol-value variable))) romacs-page--settings)))
    (pcase-dolist (`(,variable . ,value) romacs-page--settings) (set (make-local-variable variable) value))
    (pcase-dolist (`(,hook . ,function) romacs-page--hooks) (add-hook hook function (and (eq hook 'window-buffer-change-functions) 10) t))
    (setq romacs-page--goal-key (make-symbol "page")
          romacs-page--before (cons (romacs-list-select-setup #'romacs-page--selection) states))))

(defun romacs-page--finish ()
  "Give this buffer back what it had before `romacs-page--begin'."
  (pcase-dolist (`(,hook . ,function) romacs-page--hooks) (remove-hook hook function t))
  (romacs-list-select-setup nil)
  (when (car romacs-page--before) (romacs-list-select-setup (car romacs-page--before)))
  (buffer-local-restore-state (cdr romacs-page--before))
  (setq romacs-page--before nil))

(define-minor-mode romacs-page-mode
  "Show a page (romacs-page.el) in this buffer and move over its items.
A list may do so for a while: without this mode it is as it was before.
\\{romacs-page-mode-map}"
  :interactive nil
  (cond ((not romacs-page-mode) (when romacs-page--before (romacs-page--finish)))
        ((not romacs-page--before) (romacs-page--begin))))

(provide 'romacs-page)
;;; romacs-page.el ends here
