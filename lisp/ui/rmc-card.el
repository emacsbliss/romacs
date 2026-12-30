;;; rmc-card.el --- the help of a multiple choice question in a card  -*- lexical-binding: t -*-

;; Copyright (C) 2016-2026 Free Software Foundation, Inc.

;; This file is part of Romacs.

;; Romacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; Romacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Romacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; What a question's choices do, in pages of a card that hangs from the
;; question or stands over it.  rmc.el asks the question; this says where
;; its card goes, what is on each page and whose card gives way.  And what
;; is left of a question too long for its room.

;;; Code:

;; A question measures its text without layers too, in batch.
(dolist (function '(romacs-layer--painted-height romacs-layer--toast-abbreviate romacs-layer--toast-line romacs-layer--toast-text
                    romacs-layer--toast-width romacs-layer--untab))
  (autoload function "romacs-layer-text"))
(declare-function romacs-chrome-bottom "romacs-chrome" (&optional frame except))
(declare-function romacs-chrome-root-frame "romacs-chrome" (&optional frame))
(declare-function romacs-chrome-top "romacs-chrome" (&optional frame))
(declare-function romacs-layer--box "romacs-layer-text" (frame))
(declare-function romacs-layer--frame-of "romacs-layer" (buffer &optional root))
(declare-function romacs-layer--toast-area "romacs-layer" ())
(declare-function romacs-layer--question-p "romacs-layer-text" (toast))
(declare-function romacs-layer-toast-hide-text "romacs-layer" (text))
(declare-function romacs-popup-padding "romacs-popup" (kind))
(declare-function romacs-popup-clear-drawers "romacs-popup-view" (root left width))
(declare-function romacs-popup-hide "romacs-popup" (buffer))
(declare-function romacs-popup-kind-p "romacs-popup" (kind buffer))
(declare-function romacs-popup-room "romacs-popup" (kind))
(declare-function romacs-popup-show "romacs-popup" (kind buffer &rest args))
(defvar romacs-layer--question)
(defvar romacs-layer--toasts)
(defvar romacs-layer-margin)

(defconst rmc--card-gap -10
  "Pixels between a question and the card by it: the card hangs from under the
question, by the round of a corner, so that no text shows between the two.")

(defconst rmc--card-air 10
  "Pixels between that edge of the question and the card's text, as at its end.")

(defconst rmc--card-turn-air 6 "Pixels over a card's last row, which turns its pages, where they are free.")

(defvar-local rmc--card nil
  "What this buffer's card says, (HELP KEY PAGE SAY).
HELP is (PROMPT CHOICES . TEXT), any of them nil; KEY the key that turns the
pages or nil; PAGE the one shown.  SAY is a function that shows the question
as it fits now and returns what it shows, or nil where a dialog asks.  It
takes how, as `rmc--question' does, or (HOW . COLUMNS) for a toast as wide as
its card.  The read alone calls it with nil, for as
it was, and a redraw with `same'; then whether a key was refused.")

(defun rmc--card-p ()
  "Whether help shows in a card: on a display with layers."
  (and (display-graphic-p) (require 'romacs-popup nil t)))

(defun rmc--choice-lines (choices columns)
  "What CHOICES do: a line each of the key, the name and the description.
Descriptions start in one column, at most half of COLUMNS from the left,
where a long one goes on."
  (let* ((widest (lambda (strings) (apply #'max 0 (mapcar #'string-width strings))))
         (pad (lambda (string to) (concat string (make-string (max 0 (- to (string-width string))) ?\s))))
         (key (lambda (choice) (key-description (vector (car choice)))))
         (names (+ 2 (funcall widest (mapcar key choices))))
         (texts (min (/ columns 2) (+ names 2 (funcall widest (mapcar #'cadr (seq-filter #'caddr choices)))))))
    (mapcar (lambda (choice)
              (let ((named (concat (funcall pad (propertize (funcall key choice) 'face 'romacs-popup-key) names) (cadr choice)))
                    (text (caddr choice)))
                (propertize (if text (concat (funcall pad named (- texts 2)) "  " (propertize text 'face 'romacs-ui-muted))
                              named)
                            'rmc-choice choice
                            'wrap-prefix (make-string (if text texts names) ?\s))))
            choices)))

(defun rmc--help-lines (help columns)
  "The lines of HELP, as in `rmc--card', its parts an empty line apart.
What the keys do is first.
Descriptions keep to COLUMNS as in `rmc--choice-lines'."
  (pcase-let* ((`(,prompt ,choices . ,text) help)
               (lines (and text (split-string (string-trim-right text) "\n"))))
    (append (rmc--choice-lines choices columns) (and choices (or prompt text) '(""))
            (and prompt (split-string prompt "\n")) (and prompt text '("")) lines)))

(defun rmc--card-rows (lines columns &optional whole)
  "LINES as rows of at most COLUMNS.
A file name too long for one loses its start unless WHOLE."
  (mapcan (lambda (line) (romacs-layer--toast-line (romacs-layer--untab line) columns nil whole)) lines))

(defun rmc--fits-p (text columns rows &optional height buffer whole)
  "Whether ROWS rows of COLUMNS hold TEXT, and HEIGHT pixels if not nil.
It is painted as in BUFFER, with its file names WHOLE as in `rmc--card-rows'.
No room is too low for a single row."
  (let ((laid (rmc--card-rows (split-string text "\n") columns whole)))
    (and (not (length> laid rows))
         (or (not height) (length= laid 1) (<= (romacs-layer--painted-height laid buffer) height)))))

(defconst rmc--most-near 12 "How many numbers past a boundary `rmc--most' tries.")

(defun rmc--most (fits most)
  "MOST if FITS, a predicate, holds for it, else a smaller number that does.
It is by a boundary, found by halves, or 0.  Rows end between words, so some
numbers a little past one that does not fit may."
  (if (or (<= most 0) (funcall fits most)) most
    (let ((low 0) (high most))
      (while (> (- high low) 1)
        (let ((middle (/ (+ low high) 2)))
          (if (funcall fits middle) (setq low middle) (setq high middle))))
      (or (seq-find fits (number-sequence (min (1- most) (+ low rmc--most-near)) (1+ low) -1)) low))))

(defun rmc--whole-in-toast-p (prompt)
  "Whether a toast has a room that says all of PROMPT."
  (seq-some (lambda (room) (apply #'rmc--told-p prompt prompt room)) (rmc--toast-rooms)))

(defun rmc--keys-at (prompt choices)
  "Where the keys that PROMPT ends in begin, or nil if it does not name them so.
They are in brackets, with the keys of CHOICES alone or in one word, and nothing
of what they do: that is of the question."
  (when-let* ((at (string-match rmc--keys-regexp prompt)))
    (let ((words (split-string (substring prompt at) "[] \t:,/|()[`']+" t)))
      (and words (seq-every-p (lambda (word) (or (member word '("Type" "type" "or" "and" "?")) (key-valid-p word)
                                                 (seq-every-p (lambda (key) (assq key choices)) word)))
                              words)
           at))))

(defun rmc--keys-lost-p (prompt choices)
  "Whether the end of PROMPT, which stays where it is cut, leaves out some CHOICES.
Not counted are the keys that a text has no letter for, and a capital is named
by its small letter."
  (when choices
    (let* ((at (rmc--keys-at prompt choices)) (end (and at (append (substring prompt at) nil)))
           (lost (lambda (key) (and (characterp key) (> key ?\s) (/= key ?\d) (not (memq key end)) (not (memq (downcase key) end))))))
      (seq-some (lambda (choice) (funcall lost (car choice))) choices))))

(defun rmc--without-keys (prompt choices)
  "PROMPT without the keys of CHOICES it ends in: a line of all follows."
  (substring prompt 0 (rmc--keys-at prompt choices)))

(defconst rmc--cursor-room "\u00a0\u00a0" "What keeps a row's end free for a blank and the text cursor.")

(defun rmc--cut-to-keys (prompt help &optional choices room)
  "PROMPT, or as much of its start and end as its toast holds with its keys.
Those are of CHOICES, as `rmc--keys-at' takes them.  In ROOM it is always cut.
What is cut names the key HELP too, if not nil."
  (if (and (not room) (rmc--whole-in-toast-p prompt)) prompt
    (pcase-let* ((`(,columns ,rows . ,more) (or room (car (last (rmc--toast-rooms))))) (at (rmc--keys-at prompt choices))
                 (question (substring prompt 0 at)) (keys (if at (substring prompt at) " ")) (key (if help (key-description (vector help)) ""))
                 (help (if (string-search key keys) "" (propertize key 'face 'help-key-binding)))
                 (fits (lambda (text) (apply #'rmc--fits-p (if room (concat (string-trim-right text) rmc--cursor-room) text) columns rows more)))
                 (ends (or (seq-find fits `(,@(unless (equal help "") (list (concat keys help " help ") (concat keys help " "))) ,keys)) keys))
                 (said (rmc--cut question columns rows (lambda (text) (funcall fits (concat text ends))))))
      (concat said ends))))

(defun rmc--measured (rows line)
  "ROWS, each taller than LINE pixels with its height in the property `rmc-lines'."
  (if (<= (romacs-layer--painted-height rows) (* line (length rows))) rows
    (mapcar (lambda (row)
              (let ((height (if (equal row "") line (romacs-layer--painted-height (list row)))))
                (if (> height line) (propertize row 'rmc-lines (/ height (float line))) row)))
            rows)))

(defun rmc--lines (rows)
  "The lines of plain text as high as ROWS, as `rmc--measured' has them."
  (cl-loop for row in rows sum (or (and (length> row 0) (get-text-property 0 'rmc-lines row)) 1)))

(defun rmc--row-choice (row)
  "The choice that ROW of a card is of, or nil."
  (and row (length> row 0) (get-text-property (1- (length row)) 'rmc-choice row)))

(defun rmc--card-fill (rows most)
  "How many of ROWS, from the first, fit in MOST lines.  It reads no further."
  (let ((used 0))
    (cl-loop for row in rows while (<= (cl-incf used (rmc--lines (list row))) most) count t)))

(defun rmc--card-break (rows most)
  "How many of ROWS, at most MOST lines, a page takes: not a part of a choice.
Only one of more rows than a page has goes on over a page's end."
  (let* ((choice (lambda (at) (rmc--row-choice (nth at rows)))) (most (max 1 (rmc--card-fill rows most))) (at most))
    (while (and (> at 0) (funcall choice at) (eq (funcall choice at) (funcall choice (1- at)))) (cl-decf at))
    (if (> at 0) at most)))

(defun rmc--card-pages (rows most &optional first)
  "ROWS in pages of at most MOST lines, none with an empty row at its top or end.
The first has at most FIRST, or MOST.  No row is on two pages."
  (let* ((blank (lambda (row) (string-blank-p row)))
         (trim (lambda (rows) (nreverse (seq-drop-while blank (reverse (seq-drop-while blank rows))))))
         (rows (funcall trim rows)) (room (or first most)) pages)
    (while (and (cdr rows) (nthcdr (rmc--card-fill rows room) rows))
      (let ((take (rmc--card-break rows room)))
        (push (funcall trim (take take rows)) pages)
        (setq rows (seq-drop-while blank (nthcdr take rows)) room most)))
    (nreverse (cons rows pages))))

(defun rmc--card-tells-p (rows page)
  "Whether PAGE has every choice of ROWS, so that the question need not."
  (let ((told (seq-filter #'rmc--row-choice rows)))
    (and told (not (seq-difference told page #'eq)))))

(defun rmc--card-turns (rows alone most)
  "ROWS in the pages of a card, which has a row to turn them if more than one.
The card has ALONE lines by a question alone, nil for none, and MOST by one
that says its choices.
The first is by the question alone if it can tell them all."
  (let* ((turned (lambda (rows) (max 1 (1- rows)))) (whole (rmc--card-pages rows most))
         (first (and alone (car (rmc--card-pages rows (funcall turned alone))))))
    (cond ((and first (rmc--card-tells-p rows first)) (rmc--card-pages rows (funcall turned most) (funcall turned alone)))
          ((cdr whole) (rmc--card-pages rows (funcall turned most)))
          (t whole))))

(defun rmc--card-page (pages page most key)
  "PAGE of PAGES, as `rmc--card-turns' has them, in at most MOST lines.
If there are more its number and KEY, which turns them, if any, are in the last,
which stays where the longest page has it."
  (let* ((count (length pages)) (shown (nth page pages))
         (short (floor (- (min (1- most) (apply #'max (mapcar #'rmc--lines pages))) (rmc--lines shown)))) (muted (lambda (text) (propertize text 'face 'romacs-ui-muted))))
    (if (or (= count 1) (< most 2)) shown
      `(,@shown ,@(make-list (max 0 short) "")
        ,(propertize (concat (funcall muted (format "%d/%d" (1+ page) count))
                             (and key (concat (funcall muted " · ") (propertize (key-description (vector key)) 'face 'romacs-popup-key)
                                              (funcall muted (if (< (1+ page) count) " next" " first")))))
                     'rmc-turn t)))))

(defun rmc--askers (root)
  "The frames on ROOT of the question and of the prompt it was asked in.
A question with a toast of its own can have one, else nil.  Else it is in the
minibuffer's layer, if that shows."
  (let ((toast (seq-some (lambda (toast) (and (romacs-layer--question-p toast) (romacs-layer--frame-of (car toast) root)))
                         romacs-layer--toasts))
        (host (romacs--minibuffer-host root)))
    (seq-filter (lambda (frame) (and frame (frame-visible-p frame))) (list toast host))))

(defun rmc--boxes (root)
  "The boxes on ROOT of `rmc--askers', with none the middle of ROOT's top."
  (or (mapcar #'romacs-layer--box (rmc--askers root))
      (let ((middle (/ (frame-native-width root) 2)) (top (romacs-chrome-top root)))
        (list (list middle top middle top)))))

(defun rmc--card-place (question prompt room edges line rows)
  "Where a card of ROWS goes by QUESTION: (BELOW MOST . EDGE), or nil for nowhere.
It is BELOW or above EDGE, the edge of a box.  MOST is the rows it may have
there, each LINE pixels, whole ones unless that is a float, between EDGES
pixels of its own.  QUESTION and
PROMPT, one in the card's way that waits or nil, are boxes; ROOM is the (TOP
. BOTTOM) between the frame's chrome, whose end it keeps off.  QUESTION is
never covered.  Where
neither side has two rows clear of PROMPT, the card goes over PROMPT."
  (pcase-let* ((`(,_ ,top ,_ ,bottom) question) (`(,ceiling . ,floor) room)
               (`(,_ ,start ,_ ,end) (or prompt (list 0 0 0 0)))
               ;; Below a prompt under the question, else right by the question.
               (edge (if (< top start) (max bottom end) bottom))
               (least (min 2 rows))
               (fit (lambda (pixels) (/ (max 0 (- pixels edges)) line)))
               (under (lambda (edge) (funcall fit (- floor romacs-layer-margin edge rmc--card-gap))))
               (over (lambda (ceiling) (funcall fit (- top rmc--card-gap ceiling))))
               (clear-under (funcall under edge))
               (clear-over (funcall over (if (< top start) ceiling (max ceiling end))))
               (clear (max clear-under clear-over))
               (by (lambda (most) (if (>= clear-under clear-over) `(t ,most . ,edge) `(nil ,most . ,top)))))
    (cond ((<= rows clear-under) `(t ,clear-under . ,edge))
          ((>= clear least) (funcall by clear))
          ((>= (funcall under bottom) least) `(t ,least . ,bottom))
          ((>= (funcall over 0) least) `(nil ,least . ,top))
          ((>= clear 1) (funcall by 1)))))

(defun rmc--says-p (question prompt)
  "Whether QUESTION, in rows of its own, begins with all of PROMPT."
  (let ((words (lambda (text) (replace-regexp-in-string "[ \t\n]+" "" text))))
    (string-prefix-p (funcall words prompt) (funcall words question))))

(defun rmc--left-out (said prompt)
  "What SAID, a question as it shows, lacks of PROMPT, or nil: whole lines.
SAID has the first of them, whole or cut, and the last, with its choices after.
Whoever cut it, and how, the two are compared.  Of a line that lacks no more
than a part of its names (`rmc--names') it is those."
  (unless (rmc--says-p said prompt)
    (let* ((solid (lambda (text) (replace-regexp-in-string "[ \t]+" "" text))) (rows (mapcar solid (split-string said "\n")))
           (lines (seq-remove #'string-blank-p (split-string prompt "\n"))) left)
      (while lines
        (let* ((line (pop lines)) (text (funcall solid line)) (rest (rmc--rows-after text rows (not lines))))
          (if rest (setq rows (cdr rest))
            (push (or (rmc--names-left line (string-join rows)) line) left)
            ;; Its start can show, up to the row that ends in the dots.
            (while (and rows (not (equal (car rows) "")) (string-prefix-p (car rows) text)) (setq text (substring text (length (pop rows)))))
            (when (and rows (string-search (truncate-string-ellipsis) (car rows))) (pop rows)))))
      (string-join (nreverse left) "\n"))))

(defun rmc--rows-after (text rows last)
  "The rest of ROWS after those that make TEXT, in a cons, or nil if none do.
They are the first ones, or for the LAST line any, which more can follow."
  (let (found)
    (while (and rows (not found))
      (let* ((tail rows) (room (length text))
             (said (string-join (cl-loop while (and tail (> room 0)) do (cl-decf room (length (car tail))) collect (pop tail)))))
        (when (if last (string-prefix-p text said) (equal text said)) (setq found (list nil)) (setcdr found tail)))
      (setq rows (and last (cdr rows))))
    found))

(defun rmc--names-left (line said)
  "The names in LINE that SAID, its rows as one, has a part of, or nil.
That is all it lacks: the rest of LINE is there."
  (when-let* ((names (rmc--names line)))
    (let ((at 0) (solid (lambda (text) (replace-regexp-in-string "[ \t]+" "" text))) (rest ""))
      (pcase-dolist (`(,_ ,from . ,to) names)
        (setq rest (concat rest (regexp-quote (funcall solid (substring line at from))) "\\(.*?\\)") at to))
      (when (string-match (concat rest (regexp-quote (funcall solid (substring line at)))) said)
        (string-join (cl-loop for (name . _) in names for n from 1
                              unless (equal (funcall solid name) (match-string n said)) collect name)
                     "\n")))))

(defun rmc--names (text)
  "The names in TEXT, as of a file: a list of (NAME FROM . TO).
They have the property `rmc-name'."
  (let ((at 0) names)
    (while (setq at (text-property-not-all at (length text) 'rmc-name nil text))
      (let ((end (or (next-single-property-change at 'rmc-name text) (length text))))
        (push `(,(substring text at end) ,at . ,end) names)
        (setq at end)))
    (nreverse names)))

(defun rmc--cut-names (question fits)
  "QUESTION with its names cut till it FITS, or nil: all the rest is said."
  (when-let* ((names (rmc--names question)))
    (let* ((cut (lambda (width)
                  (let ((said question))
                    (pcase-dolist (`(,name ,from . ,to) (reverse names) said)
                      (pcase (romacs-truncate-middle-part name width)
                        (`(,start . ,end)
                         (setq said (concat (substring said 0 from) (substring name 0 start) (truncate-string-ellipsis)
                                            (substring name end) (substring said to)))))))))
           (most (rmc--most (lambda (width) (funcall fits (funcall cut (max 1 width)))) (apply #'max (mapcar (lambda (name) (string-width (car name))) names)))))
      (when (> most 0) (funcall cut most)))))

(defun rmc--more (lines)
  "The mark of LINES left out in a list, or nil where none says anything."
  (let ((count (seq-count (lambda (line) (not (string-blank-p line))) lines)))
    (when (> count 0) (list (propertize (format "%s %d more" (truncate-string-ellipsis) count) 'face rmc--more-face)))))

(defconst rmc--more-face '(:inherit shadow :weight normal) "The face of what a question leaves out.")

(defun rmc--cut-lines (lines cells fits)
  "As many of LINES as FITS holds for, how many more there are and the last.
The first that has no room shows its start where a row is left for that.  None
is measured of more than CELLS columns.  Return nil where not even one stays."
  (let* ((last (last lines)) (kept (list (car lines))) (left (butlast (cdr lines)))
         (say (lambda (kept left &optional part) (string-join (append kept part (rmc--more left) last) "\n")))
         (small (lambda (text) (<= (string-width text) cells)))
         (holds (lambda (text) (and (funcall small text) (funcall fits text)))))
    (when (and (cddr lines) (funcall holds (funcall say kept left)))
      (while (and left (funcall small (car left)) (funcall holds (funcall say (append kept (list (car left))) (cdr left))))
        (setq kept (append kept (list (pop left)))))
      (let* ((line (or (car left) ""))
             (part (lambda (width)
                     (when (> width 0)
                       (list (concat (substring line 0 (romacs--string-cut line width)) (propertize (truncate-string-ellipsis) 'face rmc--more-face))))))
             (width (rmc--most (lambda (width) (funcall holds (funcall say kept (cdr left) (funcall part width)))) (min cells (1- (string-width line))))))
        (if (and (> width 0) (not (string-blank-p line))) (funcall say kept (cdr left) (funcall part width)) (funcall say kept left))))))

(defun rmc--cut-to-ends (lines width)
  "The first and last of LINES in WIDTH columns, with how many are between.
They share WIDTH, and the one that needs less leaves its rest to the other."
  (let* ((first (car lines)) (last (car (last lines))) (more (car (rmc--more (butlast (cdr lines)))))
         (dots (truncate-string-ellipsis)) (room (if more (1+ (string-width more)) 0)) (all (string-width last)) (half (/ width 2))
         (end (min all (max half (- width (string-width first) room)))) (start (max 0 (- width end room)))
         (whole (<= (string-width first) start)))
    (concat (if whole first (substring first 0 (romacs--string-cut first start)))
            (cond ((not whole) (or more dots)) (more (concat " " more)))
            "\n" (if (= end all) last (concat dots (substring last (or (romacs--string-cut last end t) 0)))))))

(defun rmc--cut (question columns rows fits)
  "QUESTION, or as much of it as FITS, a predicate of a text, holds for.
That is in ROWS of COLUMNS.  Its names are cut first, if that will do.  Of lines
the first stay and the last, in one row the first alone, and of one its ends.
What it lacks is `rmc--left-out''s to say."
  (let* ((cells (* columns rows)) (lines (split-string question "\n"))
         (most (lambda (question cut)
                 (funcall cut (rmc--most (lambda (width) (funcall fits (funcall cut width))) (min cells (string-width question))))))
         (ends (lambda (line)
                 (funcall most line (lambda (width)
                                      (pcase (romacs-truncate-middle-part line width)
                                        (`(,from . ,to) (concat (substring line 0 from) (romacs-truncate--dots width) (substring line to)))
                                        (_ line)))))))
    (cond ((and (<= (string-width question) cells) (funcall fits question)) question)
          ((rmc--cut-names question fits))
          ((not (cdr lines)) (funcall ends question))
          ((= rows 1)
           (if (not (rmc--more (cdr lines))) (rmc--cut (car lines) columns rows fits)
             (funcall most (car lines) (lambda (width) (concat (substring (car lines) 0 (romacs--string-cut (car lines) width)) (truncate-string-ellipsis))))))
          ((rmc--cut-lines lines cells fits))
          ((funcall most question (lambda (width) (rmc--cut-to-ends lines width)))))))

(defconst rmc--keys-regexp " *\\(?:([^()\n]*)\\|\\[[^][\n]*]\\)[?:]? *\\'"
  "The keys that answer a question, as the end of its prompt names them.")

(defun rmc--told-p (asked prompt &optional columns rows height)
  "Whether a toast that asks ASKED says all of PROMPT, a home directory by its `~'.
It has COLUMNS, or those of now, and with ROWS those rows and HEIGHT pixels."
  (let ((columns (or columns (caar (rmc--toast-rooms)))) (said (romacs-layer--toast-abbreviate prompt)))
    (and (or (not rows) (and (<= (string-width said) (* columns rows)) (rmc--fits-p said columns rows height)))
         (rmc--says-p (romacs-layer--toast-text asked columns (1+ (length asked))) said))))

(defun rmc--names-p (question choices)
  "Whether QUESTION, laid out, names all CHOICES, in capitals or not."
  (let ((case-fold-search t))
    (seq-every-p (lambda (choice) (string-match-p (concat "\u00a0" (regexp-quote (cadr choice))) question)) choices)))

(defun rmc--help-by (help question)
  "HELP, as in `rmc--card', by QUESTION, or nil for one that says it all.
With more to say it is without choices that have a name alone, if QUESTION says
those."
  (pcase-let ((`(,prompt ,choices . ,text) help))
    (if (and (or text (and question (rmc--left-out question prompt))) (not (seq-some #'caddr choices))
             (or (not question) (rmc--names-p question choices))) `(,prompt nil . ,text)
      help)))

(defun rmc--plan-by-question (prompt rest say how)
  "Have SAY show the question as HOW, and return the plan of a card by it.
That says what is cut of PROMPT there, and REST.  A toast grows to a wider card:
the two have one outline."
  (let* ((by (lambda (how)
               (let ((shown (funcall say how)))
                 (rmc--card-plan `(,(and shown prompt (rmc--left-out shown prompt)) . ,rest)))))
         (plan (funcall by how)) (wide (rmc--card-outgrows plan)))
    (if wide (funcall by (cons how wide)) plan)))

(defun rmc--turned-above (rows page alone plan)
  "PAGE of ROWS and its plan, a cons, where the question says what turns it.
It does where the first page, of ALONE lines, has a row for every choice but
none to turn it.  Else return nil.  PLAN takes how the question is said, as in
`rmc--draw-card'."
  (when (rmc--card-tells-p rows (car (rmc--card-pages rows alone)))
    (let* ((at (funcall plan 'full)) (pages (and (nth 4 at) (rmc--card-pages rows (nth 4 at)))) (page (and pages (mod page (length pages)))))
      (when (and pages (rmc--card-tells-p rows (car pages)))
        (cons (nth page pages) (if (= page 0) (funcall plan 'more) at))))))

(defun rmc--turned-in-card (rows page alone plan)
  "PAGES of ROWS, the number of PAGE and its plan, a list, as `rmc--draw-card'.
The card says what turns them.  ALONE and PLAN are as in `rmc--turned-above'."
  (let* ((at (funcall plan 'named)) (at (if (nth 4 at) at (funcall plan 'keys)))
         (rows (if alone rows (car at))) (pages (rmc--card-turns rows alone (or (nth 4 at) 1))) (page (mod page (length pages))))
    (list pages page (if (and alone (rmc--card-tells-p rows (nth page pages))) (funcall plan 'alone) at))))

(defun rmc--card-shown (page plan)
  "What a card shows by PLAN at PAGE: (PAGES NUMBER PLAN), as `rmc--place-card'.
A question is alone by a page that tells every choice (`rmc--card-tells-p')."
  (pcase-let* ((at (funcall plan 'alone)) (`(,rows ,_ ,_ ,_ ,alone . ,_) at) (alone (and (rmc--card-tells-p rows rows) alone))
               (pages (and alone (rmc--card-pages rows alone))))
    (cond ((and pages (not (cdr pages))) (list pages 0 at))
          ((and alone (not (rmc--card-tells-p rows (car (rmc--card-turns rows alone 1)))))
           (pcase (rmc--turned-above rows page alone plan)
             (`(,shown . ,at) (list (list shown) 0 at))
             (_ (rmc--turned-in-card rows page alone plan))))
          ((rmc--turned-in-card rows page alone plan)))))

(defun rmc--draw-card (buffer)
  "Show BUFFER's `rmc--card' by the question, or hide it.
A question in the prompt is alone by a page that tells every choice
\(`rmc--card-tells-p').  By another it says them: their names where that leaves
the card a row, else their keys.  With no room for a card or on an error it is
full.  The card says what is cut of it."
  (pcase-let* ((`(,help ,_ ,page ,say) (buffer-local-value 'rmc--card buffer)) (stands nil)
               (`(,prompt . ,rest) (rmc--help-by help (and (cadr help) (not (seq-some #'caddr (cadr help))) (funcall say 'named))))
               ;; Its text starts under the question's.
               (romacs-popup-look `((card :radius 8 :padding ,romacs-layer--toast-padding :interaction passive) . ,romacs-popup-look))
               (plan (lambda (how) (rmc--plan-by-question prompt rest say how))))
    (unwind-protect
        (pcase-let ((`(,pages ,page ,at) (if (car rest) (rmc--card-shown page plan) (rmc--turned-in-card nil page nil plan))))
          (setq stands (rmc--place-card buffer at pages page)))
      (unless stands (rmc--hide-card buffer)))))

(defconst rmc--prose-most 80 "The most columns of a line that is read, not scanned.")

(defun rmc--help-rows (help question columns)
  "The rows of HELP, as in `rmc--card', by a QUESTION with room for that many
columns.  A line has COLUMNS, but one with the property `rmc-prose' no more
than the question and the other rows need, nor than `rmc--prose-most'."
  (let* ((rows (mapcar (lambda (line)
                         (if (and (length> line 0) (get-text-property 0 'rmc-prose line)) line (rmc--card-rows (list line) columns t)))
                       (rmc--help-lines help columns)))
         (present (min columns rmc--prose-most (max question (rmc--widest (apply #'append (seq-filter #'listp rows)))))))
    (mapcan (lambda (rows) (if (stringp rows) (rmc--card-rows (list rows) present t) rows)) rows)))

(defun rmc--widest (rows)
  "The columns of the widest of ROWS."
  (apply #'max 1 (mapcar #'romacs-layer--toast-width rows)))

(defun rmc--card-outgrows (plan)
  "The columns of a question's toast as wide as its card by PLAN, a
`rmc--card-plan', or nil if none asks or it is as wide."
  (let* ((root (romacs-chrome-root-frame)) (toast (rmc--asking-toast root)))
    (when toast
      (pcase-let ((`(,start ,_ ,end ,_) (romacs-layer--box toast)))
        (when (> (nth 2 plan) (- end start))
          (1- (/ (- (nth 2 plan) (* 2 (romacs-popup-padding 'card))) (frame-char-width root))))))))

(defun rmc--asking-toast (root)
  "The frame of the toast on ROOT that asks, or nil if a minibuffer or none does."
  (let ((asker (car (rmc--askers root)))) (and (not (eq asker (romacs--minibuffer-host root))) asker)))

(defun rmc--card-columns (root columns)
  "The most columns of a card's text on ROOT, by a question of COLUMNS.
A toast can be as wide as its card, and a prompt's box keeps its width."
  (cond ((rmc--asking-toast root) (min (car (romacs-popup-room 'card)) (nth 4 (romacs-layer--toast-area))))
        ((rmc--askers root) columns)
        ((car (romacs-popup-room 'card)))))

(defun rmc--card-plan (help)
  "Where a card with HELP, as in `rmc--card', goes: (ROWS LEFT WIDTH . PLACE).
It is at least as wide as the question, and ends where that does in a corner,
if that leaves it the margin at the frame's left.
PLACE is `rmc--card-place''s."
  (pcase-let*
      ((root (romacs-chrome-root-frame)) (cw (frame-char-width root))
       (edges (* 2 (romacs-popup-padding 'card)))
       (`(,(and question `(,start ,_ ,end ,_)) ,prompt) (rmc--boxes root))
       (host (romacs--minibuffer-host root)) (toast (rmc--asking-toast root))
       ;; A window's last column is its continuation glyph's.
       (columns (1- (/ (- end start edges) cw)))
       (rows (rmc--measured (rmc--help-rows help columns (max 1 (rmc--card-columns root columns)))
                            (frame-char-height root)))
       (room (cons (romacs-chrome-top root) (romacs-chrome-bottom root host)))
       (width (max (- end start) (+ edges (* cw (1+ (rmc--widest rows))))))
       (left (max (min start romacs-layer-margin)
                  (min (/ (- (+ start end) width) 2)
                       (- (if toast end (max end (- (frame-native-width root) romacs-layer-margin))) width))))
       (prompt (and prompt (< left (nth 2 prompt)) (< (car prompt) (+ left width)) prompt)))
    `(,rows ,left ,width . ,(rmc--card-place question prompt room (+ edges rmc--card-air) (float (frame-char-height root)) (rmc--lines rows)))))

(defconst rmc--refusal (propertize "not a choice" 'face '(:inherit warning :weight normal))
  "What a question says to a key that answers nothing.")

(declare-function romacs-icon "romacs-icons-roles" (name &optional face))

(defconst rmc--sign-room 2
  "The columns of a refusal's mark: a blank and its own.")

(defconst rmc--refusal-room (+ rmc--sign-room 3 (length rmc--refusal)) "Those of its mark and words, off the last key.")

(defun rmc--cursor (question)
  "Where the text cursor stands in QUESTION, as `rmc--question' has it."
  (text-property-not-all 0 (length question) 'cursor nil question))

(defun rmc--refuse (question refused &optional typed columns)
  "QUESTION, as `rmc--question' has it, without the room at its end.
If REFUSED it ends in a mark and what that means, if the room beside TYPED, an
answer's text, holds both.  Else in the mark alone, or in neither if REFUSED is
`foot': a card has them.  With TYPED the row has COLUMNS."
  (let* ((cursor (rmc--cursor question)) (end (max (1+ cursor) (length (string-trim-right question " +"))))
         (room (- (length question) end (string-width (or typed ""))))
         (row (lambda () (concat (substring question 0 cursor) typed (substring question cursor end))))
         ;; Without a blank to spare, as in a draft's later rows, the mark is by the text.
         (free (if columns (- columns (rmc--widest (last (split-string (funcall row) "\n")))) (- (length question) end))))
    (concat (substring question 0 end)
            (and refused (or (>= room rmc--refusal-room) (not (eq refused 'foot)))
                 (if (>= room rmc--refusal-room) (rmc--refusal-said)
                   (concat (and (>= free rmc--sign-room) (propertize " " 'rmc-gap t)) (rmc--refusal-mark)))))))

(defun rmc--refusal-mark () "The mark of a refused key." (romacs-icon 'agent-failed '(:inherit warning :weight normal)))
(defun rmc--refusal-said () "That mark and what it means."
  (concat (propertize "   " 'rmc-gap t) (rmc--refusal-mark) " " rmc--refusal))

(defun rmc--at-edge (text)
  "TEXT, with the refusal it ends in, if any, at its window's far edge.
It is for the current buffer, in the font of that."
  (when-let* ((gap (text-property-any 0 (length text) 'rmc-gap t text)) (end (next-single-property-change gap 'rmc-gap text)))
    ;; Off a layer's last column, its continuation glyph's.
    (let ((width (string-pixel-width (concat (substring text end) " ") (current-buffer))))
      (put-text-property gap end 'display `(space :align-to (- right (,width))) text)))
  text)

(defun rmc--card-foot (card)
  "Where CARD, a buffer or nil, turns its pages in a row with room for a refusal."
  (when-let* ((window (and card (get-buffer-window card t))) (end (with-current-buffer card (point-max)))
              (turn (text-property-any 1 end 'rmc-turn t card)))
    ;; One blank parts them at least: more where there is room, off the last column.
    (and (>= (window-body-width window) (+ (- end turn) rmc--refusal-room -1)) turn)))

(defun rmc--refuse-in-card (said card)
  "End the foot of CARD (`rmc--card-foot') in a refusal, unless SAID does."
  (when card (with-current-buffer card (remove-overlays nil nil 'evaporate t)))
  (when-let* ((turn (and (not (string-suffix-p rmc--refusal said)) (rmc--card-foot card))))
    (with-current-buffer card
      (let ((over (make-overlay turn (point-max) nil nil t)))
        (overlay-put over 'evaporate t)
        (overlay-put over 'after-string (rmc--at-edge (rmc--refusal-said)))))))

(defun rmc--place-card (buffer plan pages page)
  "Show PAGE of PAGES in BUFFER's card where PLAN, a `rmc--card-plan', says.
The question is over its edge (`rmc--card-gap').  Return its frame, or nil
where there is no room."
  (pcase-let* ((key (nth 1 (buffer-local-value 'rmc--card buffer)))
               (`(,_ ,left ,width ,below ,most . ,edge) plan) (rows (and most (rmc--card-page pages page most key)))
               (root (romacs-chrome-root-frame)) (cw (frame-char-width root)) (ch (frame-char-height root))
               (edges (* 2 (romacs-popup-padding 'card))))
    (when most
      (with-current-buffer buffer
        (let ((inhibit-read-only t)) (erase-buffer) (insert (string-join rows "\n")) (goto-char (point-min))))
      (let* ((height (+ rmc--card-air (romacs-layer--painted-height rows)))
             (free (- (if below (- (romacs-chrome-bottom root (romacs--minibuffer-host root)) romacs-layer-margin edge)
                        (- edge (romacs-chrome-top root)))
                      rmc--card-gap edges height))
             (air (if (cdr pages) (max 0 (min free rmc--card-turn-air)) 0)))
        (cl-incf height air)
        (with-current-buffer buffer
          (with-silent-modifications
            (put-text-property (point-min) (point-max) 'romacs-block `(romacs-block :pad (0 ,(if below rmc--card-air 0) 0 ,(if below 0 rmc--card-air))))
            (when (> air 0)
              (let ((turn (save-excursion (goto-char (point-max)) (pos-bol))))
                (put-text-property (point-min) turn 'romacs-block `(romacs-block :pad (0 ,(if below rmc--card-air 0) 0 0)))
                (put-text-property turn (point-max) 'romacs-block `(romacs-block :id turn :pad (0 ,air 0 ,(if below 0 rmc--card-air))))))))
        (prog1 (romacs-popup-show 'card buffer :columns (/ (- width edges) (float cw)) :lines (/ height (float ch))
                                  :anchor (cons (romacs-popup-clear-drawers root left width)
                                                (if below (+ edge rmc--card-gap) (- edge rmc--card-gap edges height))))
          (when-let* ((asker (car (rmc--askers root)))) (raise-frame asker)))))))

(defun rmc--hide-card (buffer)
  "Show the keys of BUFFER's question with it again, and hide its card."
  (unwind-protect
      (when-let* ((card (buffer-local-value 'rmc--card buffer))) (funcall (nth 3 card) 'full))
    (romacs-popup-hide buffer)))

(defun rmc--close-card (buffer)
  "Remove BUFFER, a card's: its question is answered, and nothing says it again."
  (with-current-buffer buffer (setq rmc--card nil))
  ;; Asked until its card has gone: the toasts that kept off it move back.
  (when (rmc--card-p)
    (let ((romacs-layer--question (or romacs-layer--question t))) (romacs-popup-hide buffer)))
  (let ((kill-buffer-quit-windows t)) (kill-buffer buffer)))

(defvar rmc--asking nil
  "The questions that wait for an answer, the innermost first.
Each is a function that puts its card away until its own read goes on, or with
an argument says its question again as it now stands.")

(defvar rmc--edit-said nil
  "What the recursive edit of a question says of its end, while in it.")

(defun rmc--under-p (asker)
  "Whether a question is asked over that of ASKER, one of `rmc--asking'."
  (and (memq asker rmc--asking) (not (eq asker (car rmc--asking)))))

(defun rmc--look-again (askers)
  "Have the first of ASKERS say its question as it now stands.
No error of its drawing is one of the question over it, and a quit waits."
  (when askers
    (let ((inhibit-quit t)) (with-demoted-errors "Question: %S" (funcall (car askers) t)))))

(defun rmc--make-way (&optional _ by-key &rest watched)
  "Put away the card of the question that waits: something else asks now.
What asks for a key binds `cursor-in-echo-area': WATCHED, that it is BY-KEY.
No error of the drawing of that question is one of what asks."
  (when (and rmc--asking (or by-key (not watched)))
    (with-demoted-errors "Question: %S" (funcall (car rmc--asking)))))

(defun rmc--follow-question (draw hide)
  "Call DRAW when the room of the question changes and HIDE as another asks.
Return a function that ends that."
  (let* ((root (romacs-chrome-root-frame))
         ;; After the question's own layer has moved.
         (follow (lambda (frame) (when (eq frame root) (run-at-time 0 nil draw)))))
    (add-hook 'window-size-change-functions follow)
    (add-hook 'text-scale-mode-hook draw)
    (add-hook 'minibuffer-setup-hook #'rmc--make-way)
    (add-variable-watcher 'cursor-in-echo-area #'rmc--make-way)
    (push hide rmc--asking)
    (lambda ()
      (setq rmc--asking (delq hide rmc--asking))
      (remove-hook 'window-size-change-functions follow)
      (remove-hook 'text-scale-mode-hook draw)
      (unless rmc--asking
        (remove-hook 'minibuffer-setup-hook #'rmc--make-way)
        (remove-variable-watcher 'cursor-in-echo-area #'rmc--make-way)))))

(defun rmc--while-asking (draw hide ask done)
  "Call ASK while DRAW and HIDE follow its question, and DONE after.
However ASK ends, or the drawing of the question under it, nothing of it stays."
  (let ((end #'ignore) (layers (rmc--card-p)) (edit rmc--edit-said))
    (unwind-protect
        (progn
          (when layers
            (let ((inhibit-quit t)) (setq end (rmc--follow-question draw hide)))
            (rmc--look-again (cdr rmc--asking))
            ;; Of the question before: this one has other keys.
            (when edit (romacs-layer-toast-hide-text edit)))
          (let ((rmc--edit-said nil)) (funcall ask)))
      (let ((inhibit-quit t))
        (funcall end)
        (unwind-protect (funcall done)
          (when layers (rmc--look-again rmc--asking))
          (when (and layers edit) (message "%s" edit)))))))

(defun rmc--show-card (buffer help key say turn)
  "Show HELP in BUFFER's card by the question, and return its frame if it stands.
KEY turns the pages: with TURN, the one after the page that shows.  HELP and
SAY are as in `rmc--card'."
  (with-current-buffer buffer
    (unless rmc--card
      ;; One colour for the keys of a floater, those in a caller's text too.
      (setq-local mode-line-format nil header-line-format nil cursor-type nil truncate-lines t nobreak-char-display nil
                  face-remapping-alist '((help-key-binding romacs-popup-key)))
      (add-hook 'kill-buffer-hook (lambda () (rmc--hide-card buffer)) nil t))
    (setq rmc--card (list help key (cond ((not (romacs-popup-kind-p 'card buffer)) 0)
                                         (turn (1+ (nth 2 rmc--card)))
                                         (t (nth 2 rmc--card)))
                          say)))
  (rmc--draw-card buffer))

(provide 'rmc-card)

;;; rmc-card.el ends here
