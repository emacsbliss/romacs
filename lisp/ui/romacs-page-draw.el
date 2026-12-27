;;; romacs-page-draw.el --- The items of a page as text  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What the author of a page (romacs-page.el) writes, its sections and items,
;; and the text each is drawn as.  No width is in that: the display wraps it,
;; aligns it and puts it side by side in each window.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-icons-roles)
(require 'romacs-list)
(require 'romacs-quantity)
(require 'romacs-ui-card)
(require 'romacs-ui-faces)
(require 'romacs-working)

;;;; What an author writes

(cl-defstruct (romacs-page-item
               (:constructor romacs-page-item (id text &key (action id) icon note tone state key help progress picture))
               (:copier nil))
  "Something on a page: TEXT, which ID names in its section.
ACTION, by default ID, is what opening it gives `romacs-page-open-function',
and nil for something to read.  ICON is a text before it, NOTE a quiet one
after it, KEY the keys that open it too and HELP what the mouse is told.
PROGRESS, 0.0 to 1.0, is how far a card's is.  PICTURE is for a card to show
beside its text, and not drawn yet.
TONE is `strong' for what waits, `accent', `tint' (accent without a chip's
outline) or nil.  STATE is `running' or
`failed', and its NOTE says which, or `pending' for what is not known yet: a
dash is in the place of NOTE, the last that was known, then."
  id text action icon note tone state key help progress picture)

(cl-defstruct (romacs-page-section
               (:constructor romacs-page-section (key title kind items &key count more empty note main across))
               (:copier nil))
  "ITEMS under TITLE, or none if nil, drawn as KIND: `field', `chips',
`cards', `links' or `rows'.
KEY, a symbol, names it on its page.  Of COUNT items, more than there are
here, a last one says how many are left, and its action is MORE.  EMPTY is
what it says without items, by default that there are none, or t when they are
not known yet: it is always drawn, so that it has a place to be written in.
NOTE is a quiet text after TITLE, which is larger if it is MAIN, what the page
is of.  Chips are as many to a row as fit, or ACROSS at the most."
  key title kind items count more empty note main across)

;;;; How it is drawn

(defconst romacs-page-chip-columns 40 "The most columns of a chip's text.")
(defconst romacs-page--single-line '(320 . 8192)
  "The most chips and bytes of a section that is one line of the buffer.")
(defconst romacs-page--many-lines '(64 . 4096)
  "The most chips and bytes of a line of a section that is not: a key costs as
much as the lines in sight are long, and those are shorter.")

(defvar-keymap romacs-page-field-map
  :doc "Keys of the mouse on a page's field, which takes no selection."
  "<down-mouse-1>" #'ignore)

(defun romacs-page--styled (text face)
  "TEXT in FACE where it has none of its own."
  (let ((text (copy-sequence text)))
    (when face (add-face-text-property 0 (length text) face t text))
    text))

(defun romacs-page--title (item &optional tone)
  "The text of ITEM, with what comes before it, in TONE unless it has its own."
  (let ((icon (romacs-page-item-icon item)))
    (concat (if (member icon '(nil "")) "" (concat icon " "))
            (propertize (romacs-page--styled (romacs-page-item-text item)
                                             (pcase (or (romacs-page-item-tone item) tone)
                                               ('strong 'bold) ((or 'accent 'tint) '(bold romacs-ui-accent))))
                        'romacs-page-part 'text))))

(defun romacs-page--state (item)
  "The sign of ITEM's state, or \"\"."
  (pcase (romacs-page-item-state item)
    ('running (concat (romacs-working-mark 4) " "))
    ('failed (concat (or (romacs-icon 'error 'romacs-ui-error) (propertize "!" 'face 'romacs-ui-error)) " "))
    (_ "")))

(defun romacs-page--waiting (note)
  "What stands for NOTE while that is not known: a dash, as wide."
  (string-pad "–" (string-width note) nil t))

(defun romacs-page--note (item)
  "The note of ITEM after the sign of its state, or \"\"."
  (concat (romacs-page--state item)
          (if-let* ((note (romacs-page-item-note item))
                    (note (if (eq (romacs-page-item-state item) 'pending) (romacs-page--waiting note) note)))
              (propertize (romacs-page--styled note (pcase (list (romacs-page-item-state item) (romacs-page-item-tone item))
                                                      ('(running nil) 'romacs-working-running) ('(failed nil) 'romacs-ui-error)
                                                      ('(nil strong) 'bold) (_ 'romacs-ui-muted)))
                          'romacs-page-part 'note)
            "")))

(defun romacs-page--with-note (title note)
  "TITLE, and NOTE, which ends the line, at the right edge.
One that is too long comes a space after it, and wraps."
  (if (equal note "\n") (concat title note)
    ;; The display's own columns are the frame's: a zoomed text has others.
    (concat title " " (romacs-ui-at-right note (if (= (romacs-ui-zoom) 0) 1 (list (default-font-width)))))))

(defun romacs-page--live (text item)
  "TEXT, what of ITEM can be opened, with what the mouse is told."
  (if-let* ((action (romacs-page-item-action item)))
      (propertize text 'romacs-page-action action 'mouse-face 'highlight 'pointer 'hand
                  'help-echo (romacs-page-item-help item))
    text))

(defun romacs-page--row (item key column only)
  "ITEM as a row of the card of the section KEY, its keys at COLUMN.
Each row has a box of its own, for a selection to lie in the card, but for the
ONLY one, whose box is the card."
  (let ((keys (romacs-page-item-key item)) (title (romacs-page--title item)))
    (propertize (romacs-page--with-note
                 (if (member keys '(nil "")) title
                   (concat title (make-string (- column (string-width title)) ?\s)
                           (romacs-page--styled keys 'romacs-ui-caption-key)))
                 (concat (romacs-page--note item) "\n"))
                'romacs-block (funcall (if only #'romacs-ui-only-row #'romacs-ui-inner-row) (list key (romacs-page-item-id item)))
                'romacs-page-stop (and (romacs-page-item-action item) (if only 'only-row 'row)))))

(defun romacs-page-row-columns ()
  "The columns the text of a row has in the narrowest window of this buffer."
  (let ((sides (+ (romacs-ui-space 'l) (romacs-ui-space 'xs) (car (romacs-ui-row-room))))
        (windows (or (romacs-list-windows (current-buffer)) (list (selected-window)))))
    (/ (- (apply #'min (mapcar (lambda (window) (window-body-width window t)) windows)) (* 2 sides)) (default-font-width))))

(defun romacs-page--rows (items key)
  "ITEMS as the rows of one card, the section KEY's.
Their keys are in one column, after the longest name."
  (let ((column (+ 3 (seq-max (mapcar (lambda (item) (string-width (romacs-page--title item))) items)))) (only (null (cdr items))))
    (mapcar (lambda (item)
              (romacs-ui-block (let ((row (romacs-page--live (romacs-page--row item key column only) item)))
                                 (if only row (romacs-ui-on-block row (romacs-ui-rows-card (list 'card key)))))
                               :id (list 'margin key) :pad (cons (romacs-ui-space 'l) 0)))
            items)))

(defun romacs-page--cut (item columns)
  "ITEM, or one that says as much of its text as COLUMNS have, and all of it
before its help."
  (let ((text (romacs-page-item-text item)) (help (romacs-page-item-help item)))
    (if (<= (string-width text) columns) item
      (let ((cut (copy-sequence item)))
        (setf (romacs-page-item-text cut) (truncate-string-to-width text columns nil nil "…")
              (romacs-page-item-help cut) (concat (substring-no-properties text) (and help (concat " · " help))))
        cut))))

(defun romacs-page--chip (item)
  "ITEM as a chip: a plain text if only to read."
  (let* ((note (romacs-page--note item)) (tone (romacs-page-item-tone item))
         (text (concat (romacs-page--title item) (if (string-empty-p note) "" (concat " " note)))))
    (cond ((romacs-page-item-action item)
           (propertize (romacs-page--live text item)
                       'romacs-block (romacs-ui-item-chip (romacs-page-item-id item)
                                                         (romacs-ui-surface-face (and (memq tone '(accent tint)) 'accent))
                                                         (eq tone 'accent))
                       'romacs-page-stop 'chip))
          ;; It is in the place of a row of chips, and as high.
          ((eq (romacs-page-item-state item) 'pending) (romacs-ui-block text :pad (cons 0 (romacs-ui-space 'xs))))
          (t text))))

(defun romacs-page--chip-bytes (item chip)
  "The bytes to count for CHIP, which shows ITEM, and what parts it from the
next or the line: as many whether its note is known or not, so that lines end
alike."
  (let* ((note (or (romacs-page-item-note item) ""))
         (known (string-bytes note)) (waiting (string-bytes (romacs-page--waiting note))))
    (+ 2 (string-bytes chip)
       (max 0 (if (eq (romacs-page-item-state item) 'pending) (- known waiting) (- waiting known))))))

(defun romacs-page--chip-limits (sizes across)
  "The most chips and bytes of a line of chips of SIZES, bytes: (CHIPS . BYTES).
All of them are one line unless that would cost each key more, or if ACROSS is
the most."
  (cond (across (cons across most-positive-fixnum))
        ((and (<= (length sizes) (car romacs-page--single-line)) (<= (apply #'+ sizes) (cdr romacs-page--single-line))) romacs-page--single-line)
        (t romacs-page--many-lines)))

(defun romacs-page--chips (items key &optional across)
  "ITEMS as chips of the section KEY, many to a line of the buffer or ACROSS.
The next line is as far under one as its own rows are from each other.  The
space after a chip is in the margin where that one ends a row, so that it
reaches the edge."
  (let* ((chips (mapcar (lambda (item) (romacs-page--chip (if (romacs-page-item-action item) (romacs-page--cut item romacs-page-chip-columns) item))) items))
         (sizes (cl-mapcar #'romacs-page--chip-bytes items chips)) (limits (romacs-page--chip-limits sizes across))
         (count 0) (bytes 0) (line 0) (l (romacs-ui-space 'l)) (gap (romacs-ui-chip-gap))
         (after (if (seq-some #'romacs-page-item-action items) " " "")) (right (if (string-empty-p after) l (max 0 (- l gap)))))
    (cl-loop for chip in chips for (size . more) on sizes
             collect (let ((ends (progn (cl-incf count)
                                        (cl-incf bytes size)
                                        (or (null more) (= count (car limits)) (> (+ bytes (car more)) (cdr limits))))))
                       (prog1 (romacs-ui-block (concat chip after (if ends "\n" ""))
                                               :id (list 'chips key line) :pad (list l (if (= line 0) 0 gap) right 0))
                         (when ends (setq count 0 bytes 0 line (1+ line))))))))

(defun romacs-page--far (item)
  "ITEM with how far it is in its note, first: a card may have no room for the
rest, and the light at its edge is not to be the only sign."
  (if-let* ((progress (romacs-page-item-progress item)))
      (let ((far (copy-sequence item)) (note (romacs-page-item-note item)))
        (setf (romacs-page-item-note far) (concat (format "%d%%" (floor (+ (* 100 progress) 1e-9)))
                                                  (and note (not (string-empty-p note)) " · ") note))
        far)
    item))

(defun romacs-page--told (item)
  "ITEM, which its tile may cut, with its text as its help unless it has one."
  (if (romacs-page-item-help item) item
    (let ((told (copy-sequence item)))
      (setf (romacs-page-item-help told) (substring-no-properties (romacs-page-item-text item)))
      told)))

(defun romacs-page--card (item)
  "ITEM as a card: its text over its note, each as much as its place has room
for."
  (let ((progress (romacs-page-item-progress item))
        (text (concat (romacs-page--title item 'strong) (propertize " " 'romacs-tile-break t) (romacs-page--note (romacs-page--far item)) "\n")))
    (romacs-ui-on-block (romacs-page--live text (romacs-page--told item))
                        (romacs-ui-tile (romacs-page-item-id item) 'card nil (and progress (cons 'romacs-ui-accent progress))))))

(defun romacs-page--link (item)
  "ITEM as a link, its note after its text.
That is cut for the least place there is, as the note would go first."
  (let ((note (romacs-page--note item)) (columns (plist-get (alist-get 'link romacs-ui-tile-kinds) :columns)))
    (if (string-empty-p note) (romacs-page--live (concat (romacs-page--title item) "\n") (romacs-page--told item))
      (setq item (romacs-page--cut item (max 8 (- columns 4 (string-width note)))))
      (romacs-page--live (concat (romacs-page--title item) "  " note "\n") item))))

(defvar-local romacs-page--tiles-drawn nil
  "The tiles of each section as drawn last, ((KEY RUN . TILES) ...), TILES a hash
table of (ITEM . TEXT) by the item's ID.")

(defun romacs-page--tile (item key run kind draw)
  "ITEM as a tile of KIND in the RUN of the section KEY, as DRAW has it."
  (romacs-ui-block (propertize (funcall draw item) 'romacs-tiles run
                               'romacs-page-stop (and (romacs-page-item-action item) kind))
                   :id (list 'margin key) :pad (cons (romacs-ui-tiles-margin kind) 0)))

(defun romacs-page--tiles (items key kind draw)
  "ITEMS as tiles of KIND of the section KEY, each as DRAW has it, and a line of
the buffer.  Each window has as many side by side as it has room for.
One that says what it did is not drawn again, in text of the same size: the run
is another in any other.  What has a state shows more than the item says."
  (let* ((run (romacs-ui-tiles key kind)) (before (alist-get key romacs-page--tiles-drawn))
         (known (if (eq (car before) run) (cdr before) (make-hash-table :test #'equal))) (now (make-hash-table :test #'equal)))
    (prog1 (mapcar (lambda (item)
                     (let ((drawn (gethash (romacs-page-item-id item) known)))
                       (unless (and drawn (not (romacs-page-item-state item)) (equal-including-properties (car drawn) item))
                         (setq drawn (cons item (romacs-page--tile item key run kind draw))))
                       (cdr (puthash (romacs-page-item-id item) drawn now))))
                   items)
      (setf (alist-get key romacs-page--tiles-drawn) (cons run now)))))

(defun romacs-page--field (items key)
  "The first of ITEMS as the field of the section KEY, the others as quiet
lines under it."
  (let* ((l (romacs-ui-space 'l)) (item (car items)))
    (cl-flet ((quiet (item)
                (romacs-ui-block
                 (romacs-page--live (romacs-page--styled (concat (romacs-page--state item) (romacs-page--title item) "\n") 'romacs-ui-caption)
                                    item)
                 :id (list 'quiet key) :pad (list l (romacs-ui-space 's) l 0))))
      (cons (romacs-ui-field
             (propertize (romacs-page--live
                          (concat (romacs-ui-field-mark)
                                  (romacs-page--with-note (romacs-page--styled (romacs-page--title item) 'romacs-ui-muted)
                                                          (concat (romacs-page--note item) "\n")))
                          item)
                         'keymap romacs-page-field-map 'romacs-page-field t)
             ;; What comes after it alone may have no heading, whose room is over that.
             (list 'field key) (list l l l (if (cdr items) 0 l)))
            (mapcar #'quiet (cdr items))))))

(defun romacs-page--field-room (measure)
  "The pixels a page of MEASURE columns would leave beside it in the narrowest
window that shows the current buffer, a list: none if nil, as in a list that has
the page's measure itself."
  (let ((windows (and measure (romacs-list-windows (current-buffer)))))
    (if windows (apply #'min (mapcar (lambda (window) (window-measure-room window measure)) windows)) 0)))

(defun romacs-page-field-edge (measure)
  "The pixels the field `romacs-page-field-over' draws for MEASURE stands in from
the left."
  (+ (romacs-ui-space 'l) (/ (romacs-page--field-room measure) 2)))

(defun romacs-page-field-columns (measure)
  "The columns of a line in the field `romacs-page-field-over' draws for MEASURE."
  (let ((windows (romacs-list-windows (current-buffer))))
    (max 0 (/ (- (apply #'min (or (mapcar (lambda (window) (window-body-width window t)) windows) (list (frame-pixel-width))))
                 (romacs-page--field-room measure) (* 4 (romacs-ui-space 'l)))
              (default-font-width)))))

(defun romacs-page-field-over (line measure)
  "LINE, a whole one, as a field for the first line of the current buffer, a
list, where a page of MEASURE columns (`romacs-measure') has the one at its
top: what is typed in either stays where it is as the other shows.
A list is the same text in all its windows.  With some as wide as their frame
and others not, the field is from side to side in each."
  (let ((l (romacs-ui-space 'l)) (room (romacs-page--field-room measure)))
    (romacs-ui-field line 'field (list (+ l (/ room 2)) l (+ l (- room (/ room 2))) l))))

(defun romacs-page--one-line (text)
  "TEXT, or nil, without what would end its line or is no text to show."
  (if (and text (string-match-p "[[:cntrl:]\u0085\u2028\u2029]" text))
      (string-trim (replace-regexp-in-string "[[:cntrl:]\u0085\u2028\u2029]+" " " text))
    text))

(defun romacs-page--item-on-one-line (item)
  "ITEM, or one like it whose icon, text and note have no line breaks."
  (pcase-let* (((cl-struct romacs-page-item icon text note) item)
               (was (list icon text note)) (now (mapcar #'romacs-page--one-line was)))
    (if (cl-every #'eq was now) item
      (let ((line (copy-sequence item)))
        (cl-psetf (romacs-page-item-icon line) (car now) (romacs-page-item-text line) (cadr now) (romacs-page-item-note line) (caddr now))
        line))))

(defun romacs-page--heading (section)
  "The heading of SECTION, a list of its line, or nil when it has no title."
  (when-let* ((title (romacs-page--one-line (romacs-page-section-title section))))
    (list (romacs-ui-block (concat (propertize title 'face (if (romacs-page-section-main section) 'romacs-ui-title 'romacs-ui-heading))
                                   (if-let* ((note (romacs-page--one-line (romacs-page-section-note section)))) (concat "  " (propertize note 'face 'romacs-ui-muted)) "")
                                   "\n")
                           :id (list 'heading (romacs-page-section-key section))
                           :pad (mapcar #'romacs-ui-space '(l xl l s))))))

(defun romacs-page--items (section)
  "The items SECTION is drawn with: one says how many more there are, that
there is none, or that it is not known."
  (pcase-let (((cl-struct romacs-page-section items count more empty) section))
    (let ((left (- (or count 0) (length items))))
      (cond ((null items)
             (list (romacs-page-item '(empty) (romacs-page--styled (if (eq empty t) "…" (or empty "None")) 'romacs-ui-muted)
                                     :action nil :state (and (eq empty t) 'pending))))
            ((and more (> left 0)) (append items (list (romacs-page-item '(more) (concat "+" (romacs-grouped left) " more") :action more :tone 'accent
                                                                         :help (format "Show all %s" (romacs-grouped count))))))
            (t items)))))

(defun romacs-page--drawn (section)
  "SECTION as texts, its heading's and one of each item, named by the property
`romacs-page-item': (KEY) and (KEY ID)."
  (let* ((key (romacs-page-section-key section)) (items (mapcar #'romacs-page--item-on-one-line (romacs-page--items section))) (seen (make-hash-table :test #'equal))
         (draw (pcase (romacs-page-section-kind section)
                 ('field #'romacs-page--field) ('rows #'romacs-page--rows)
                 ('chips (lambda (items key) (romacs-page--chips items key (romacs-page-section-across section))))
                 ('cards (lambda (items key) (romacs-page--tiles items key 'card #'romacs-page--card)))
                 ('links (lambda (items key) (romacs-page--tiles items key 'link #'romacs-page--link)))
                 (kind (error "Unknown kind of section: %S" kind)))))
    (dolist (item items)
      (let ((id (romacs-page-item-id item)))
        (when (gethash id seen) (error "Two items of the section %S are %S" key id))
        (puthash id t seen)))
    (nconc (mapcar (lambda (text) (propertize text 'romacs-page-section key 'romacs-page-item (list key)))
                   (romacs-page--heading section))
           (cl-mapcar (lambda (item text)
                        (propertize text 'romacs-page-section key 'romacs-page-item (list key (romacs-page-item-id item))))
                      items (funcall draw items key)))))

(provide 'romacs-page-draw)
;;; romacs-page-draw.el ends here
