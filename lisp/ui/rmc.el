;;; rmc.el --- read from a multiple choice question -*- lexical-binding: t -*-

;; Copyright (C) 2016-2026 Free Software Foundation, Inc.

;; Maintainer: emacs-devel@gnu.org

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

;; A question answered with one key.  Its help is a card by it, which
;; changes no window; without layers, in batch, it is a message.

;;; Code:

(require 'rmc-card)

(autoload 'romacs-truncate-middle-part "romacs-truncate")
(declare-function romacs-truncate--dots "romacs-truncate" (width))
(declare-function romacs-chrome-root-frame "romacs-chrome" (&optional frame))
(declare-function romacs-complete--prompt-follow "romacs-complete" (buffer))
(declare-function romacs-complete--given-placement "romacs-complete-panel" (frame rows))
(declare-function romacs-complete--measure-prompt "romacs-complete-panel" (buffer column room))
(declare-function romacs-complete--prompt-box "romacs-complete-panel" (widest room column))
(declare-function romacs-complete--prompt-room "romacs-complete-panel" (frame))
(declare-function romacs-complete--window-placement "romacs-complete-panel" (frame rows))
(declare-function romacs-layer--toast-area "romacs-layer" ())
(declare-function romacs-layer-question "romacs-layer" (text))
(declare-function romacs-layer-toast "romacs-layer" (text &optional kind))
(declare-function romacs-layer-toast-hide-text "romacs-layer" (text))
(declare-function romacs-popup-kind-p "romacs-popup" (kind buffer))
(declare-function romacs-popup-room "romacs-popup" (kind))
(defvar romacs-complete-position)
(defvar romacs-layer--question)
(defvar romacs-layer-toast-lines)

(defun rmc--add-key-description (elem)
  "ELEM, a (CHAR NAME), as (CHAR . TEXT): NAME with CHAR marked in it.
CHAR comes before a NAME without it, and where it is a special character."
  (pcase-let* ((`(,char ,name . ,_) elem)
               (pos (seq-position name char))
               (desc (key-description (char-to-string char))))
    (if (or (not pos) (member desc '("ESC" "TAB" "RET" "DEL" "SPC")))
        (cons char (format "%s %s" (propertize desc 'face 'read-multiple-choice-face) name))
      (setq name (copy-sequence name))
      (put-text-property pos (1+ pos) 'face 'read-multiple-choice-face name)
      (cons char name))))

(defun rmc--help-key (choices)
  "The key that shows the help of CHOICES: `?', or `help-char' where that is
one of them, or nil where both are."
  (seq-find (lambda (key) (not (assq key choices))) (list ?? help-char)))

(defun rmc--open-help (help name key say)
  "Return (SHOW DRAW HIDE . DONE) for HELP by a question about to be asked.
HELP, KEY and SAY are as in `rmc--card'.  It is in a buffer of this question
alone, named by NAME.  On a display with layers it is a card; else a message.
SHOW shows it.  It takes whether to turn to the next page, or `again' for the
card put away while another asked, or `refused' for that and to say that a key
was no choice, or `heard' for that and to say so no more.  The others are as
`rmc--while-asking' takes them.  SAY is called when the question's room changes
too."
  (let* (buffer aside refused me
         (stands (lambda () (and (buffer-live-p buffer) (romacs-popup-kind-p 'card buffer))))
         ;; A refusal can take one more row: the card is laid out by the question with it.
         ;; Whether another is asked over this one is looked up at every drawing.
         (keep (lambda (how) (funcall say how (if (rmc--under-p me) 'under refused))))
         (refuse (lambda (how)
                   (let ((card (and (funcall stands) buffer)))
                     (setq refused (if (rmc--card-foot card) 'foot t))
                     (when-let* ((said (funcall keep how))) (rmc--refuse-in-card said card)))))
         (show (lambda (&optional turn)
                 (when (and (eq turn 'heard) refused)
                   (setq refused nil)
                   (when (funcall stands) (rmc--draw-card buffer)))
                 (if (memq turn '(again refused heard))
                     (let ((back (and aside (buffer-live-p buffer))) (how (unless (eq turn 'refused) 'same)))
                       ;; The card's place is by the question: that has the screen first.
                       (when back (unless how (funcall keep nil)) (rmc--draw-card buffer))
                       (when (or (not how) (and back refused)) (funcall refuse how)))
                   (setq refused nil)
                   (if (not (rmc--card-p)) (message "%s" (string-join (rmc--help-lines help 80) "\n"))
                     (unless (buffer-live-p buffer) (setq buffer (generate-new-buffer name)))
                     (rmc--show-card buffer help key keep turn)))
                 (setq aside nil)))
         (draw (lambda () (if (funcall stands) (rmc--draw-card buffer) (funcall keep 'full)) (when refused (funcall refuse 'same))))
         ;; What another question interrupts is no longer the last key's: the refusal goes.
         (hide (lambda (&optional look)
                 (let ((was refused) (card (and (not look) (funcall stands))))
                   (setq refused nil)
                   (cond (card (setq aside t) (rmc--hide-card buffer))
                         (was (funcall say 'same)))
                   (when look (funcall keep 'same))))))
    (setq me hide)
    `(,show ,draw ,hide . ,(lambda () (when (buffer-live-p buffer) (rmc--close-card buffer))))))

(defun rmc--ask-by-help (help name key say ask)
  "Call ASK with what shows HELP, and remove the help after.
All are as in `rmc--open-help', and ASK's argument is its SHOW."
  (pcase-let ((`(,show ,draw ,hide . ,done) (rmc--open-help help name key say)))
    (rmc--make-way)
    (rmc--while-asking draw hide (lambda () (funcall ask show)) done)))

(defun rmc--with-help (prompt choices help-string show-help say ask)
  "Call ASK with a function that shows the help, and remove the help after.
It is what CHOICES do, then HELP-STRING unless blank, which stands alone
where no choice has a description.  SHOW-HELP names its buffer if it is a
string, and PROMPT heads it as a message.  The function and SAY are as in
`rmc--open-help'."
  (let ((text (and (stringp help-string) (not (string-blank-p help-string)) help-string)))
    (rmc--ask-by-help `(,prompt ,(and (or (not text) (seq-some #'caddr choices)) choices) . ,text)
                      (if (stringp show-help) show-help "*Multiple Choice Help*") (rmc--help-key choices) say ask)))

(defvar-local rmc--form-help nil
  "What shows the `help-form' of the question this minibuffer asks, or nil.")

(defun rmc-help-form (text)
  "Show TEXT, a `help-form''s, in a card by the question this minibuffer asks.
Called again it turns to the card's next page.  The card goes with the
question.  Return nil, with nothing shown, where no minibuffer asks or no
card can show."
  (when (and (minibufferp nil t) (rmc--card-p))
    (unless rmc--form-help
      (pcase-let* ((`(,show ,draw ,hide . ,done) (rmc--open-help `(nil nil . ,text) " *Char Help*" help-char #'ignore))
                   (end (progn (rmc--make-way) (rmc--follow-question draw hide))))
        (setq rmc--form-help show)
        (rmc--look-again (cdr rmc--asking))
        (add-hook 'post-command-hook (lambda () (funcall show 'again)) nil t)
        (add-hook 'minibuffer-exit-hook
                  (lambda ()
                    (setq rmc--form-help nil)
                    (funcall end)
                    (unwind-protect (funcall done) (rmc--look-again rmc--asking)))
                  nil t)))
    (funcall rmc--form-help t)
    t))

(defun rmc-read-key (prompt)
  "Read a key as `read-key' does with PROMPT, for a question.
PROMPT shows over an open minibuffer too, in a toast, where the echo area says
nothing.  For `help-char' a string from `help-form' shows, and stays until
another key, which is the answer: in a card by the question, whose pages
`help-char' turns, or without layers in a window.
A toast has the rows PROMPT needs, up to the pane's.  Where those do not say it
whole it ends in its keys, and in `help-char', whose card does."
  ;; Its toast is its own by this very string: another can ask the same words.
  (let* ((layers (rmc--card-p)) (asked (copy-sequence (if layers (rmc--cut-for-toast prompt) prompt))) me)
    (if (not layers) (rmc--read-key-or-help asked prompt)
      (rmc--make-way)
      ;; Another over it took its toast down: that is back once nothing is over it.
      (setq me (lambda (&optional look) (when (and look (not (rmc--under-p me))) (rmc--put-toast asked asked 'same))))
      (rmc--while-asking #'ignore me
                         (lambda () (rmc--put-toast asked asked) (rmc--read-key-or-help asked prompt))
                         (lambda () (rmc--take-toast asked))))))

(defun rmc--read-key-or-help (asked prompt)
  "Read a key with ASKED, and for `help-char' show the help until another.
That is `help-form', and PROMPT where ASKED, as its toast says it, is cut."
  (let* ((key (read-key asked)) (help (eq key help-char)) (text (and help help-form (eval help-form t))) (text (and (stringp text) text)))
    (cond ((and help (rmc--card-p) (or text (not (rmc--told-p asked prompt)))) (rmc--read-key-by-card asked prompt text))
          ((not text) key)
          (t (save-window-excursion
               ;; Made once: another time it can say something else, or fail.
               (let ((help-form text)) (help-form-show))
               (unwind-protect (rmc-read-key prompt)
                 (when (get-buffer " *Char Help*") (kill-buffer " *Char Help*"))))))))

(defun rmc--read-key-by-card (asked prompt text)
  "Ask ASKED with TEXT in a card by it, and return the key that answers.
ASKED is a string of this question alone, as `rmc--put-toast' takes it: PROMPT,
which the card says whole where that is cut."
  (let* (gone key
         (say (lambda (how &optional refused)
                (if (eq refused 'under) (when (rmc--take-toast asked) (setq gone t) nil)
                  (let ((back gone))
                    (when (or gone (not how) (eq asked romacs-layer--question)) (setq gone nil) (rmc--put-toast asked asked how))
                    (unless (and back (eq how 'same))
                      ;; Cut there, the card says it whole.
                      (with-local-quit (if (rmc--told-p asked prompt) asked ""))))))))
    (rmc--ask-by-help
     `(,prompt nil . ,text) " *Char Help*" help-char say
     (lambda (show)
       ;; Its toast goes before one that it is over comes back.
       (unwind-protect
           (while (progn (funcall say nil)
                         (funcall show t)
                         (eq (setq key (read-key asked)) help-char)))
         (rmc--take-toast asked))
       key))))

(defun rmc--refit-prompt (buffer)
  "Give the prompt in BUFFER the rows it needs now, no more."
  ;; Another prompt over it has the box then.
  (when (and (fboundp 'romacs-complete--prompt-follow) (eq (window-buffer (minibuffer-window)) buffer))
    (let ((resize-mini-windows t)) (romacs-complete--prompt-follow buffer))))

(defun rmc--dim (text) "TEXT as one of a question under another."
  (let ((text (copy-sequence text))) (add-face-text-property 0 (length text) 'shadow nil text) text))

(defun rmc--cover (under live over end)
  "Leave the question of the overlays OVER and END its words alone if UNDER.
Else put back LIVE, its caret and texts before that, as this returned them.
Neither waits for a new layout, which can fail."
  (cond ((and under (not live))
         (prog1 (list cursor-type (overlay-get over 'before-string) (overlay-get end 'after-string))
           (setq-local cursor-type nil)
           (overlay-put over 'before-string (rmc--dim (or (overlay-get over 'before-string) "")))
           (overlay-put end 'after-string nil)))
        ((and live (not under))
         (setq-local cursor-type (nth 0 live))
         (overlay-put over 'before-string (nth 1 live))
         (overlay-put end 'after-string (nth 2 live))
         nil)
        (live)))

(defun rmc--say-in-minibuffer (prompt choices)
  "A function that shows PROMPT and CHOICES in a minibuffer, as in `rmc--card'.
HOW `open' is for the call in its setup: till then nothing is said, whatever
another setup hook asks.  Its own prompt is hidden, never edited, under the
question as it is laid out for the room and font of now: what was typed, its
undo and every position stay.  The keys and a refusal are after the cursor.
REFUSED `under' is for one that another is asked over: its words alone, dim.
That it is, or no more, is said first, and laid out if its room changed then."
  (let (over end live moved (now 'full))
    (lambda (how &optional refused)
      (when (eq how 'open)
        (setq how 'full)
        (let ((at (max (point-min) (1- (minibuffer-prompt-end)))))
          (setq over (make-overlay (point-min) at) end (make-overlay at (point-max) nil nil t)))
        (overlay-put over 'invisible t)
        (dolist (overlay (list over end)) (overlay-put overlay 'evaporate t)))
      (when (and over (overlay-buffer over))
        (with-current-buffer (overlay-buffer over)
          (unless (memq how '(nil same)) (setq now how))
          (let ((was live) (under (eq refused 'under)))
            (setq live (rmc--cover under live over end))
            (when (and was under) (setq moved t))
            (with-local-quit
              (unwind-protect
                  (unless (if under (not was) (and was (not moved)))
                    (prog1 (rmc--lay-in-minibuffer prompt choices (if under 'under now) refused over end)
                      (setq moved under)))
                (rmc--refit-prompt (current-buffer))))))))))

(defun rmc--lay-in-minibuffer (prompt choices how refused over end)
  "Lay out PROMPT and CHOICES by the overlays OVER and END, and return that.
HOW is as in `rmc--question', or `under' for its words alone, dim; REFUSED as
in `rmc--refuse'."
  (let* ((room (rmc--prompt-room)) (under (eq how 'under))
         (said (rmc--at-edge (rmc--refuse (rmc--question prompt choices room (if under 'alone how)) (and (not under) refused)
                                          (minibuffer-contents) (car room))))
         (said (if under (rmc--dim said) said))
         (at (rmc--cursor said)))
    ;; Between the two are the hidden prompt's last blank and what is typed.
    (cl-loop for (overlay side text) in `((,over before-string ,(substring said 0 (1- at))) (,end after-string ,(substring said at)))
             unless (equal-including-properties text (overlay-get overlay side)) do (overlay-put overlay side text))
    said))

(defun rmc--read-with-help (show say at-once read)
  "Call READ, which asks in the minibuffer, with keys for the help SHOW shows.
`?' and `help-char' show it and turn its pages, where READ takes neither.
Once the question shows SAY lays it out, and AT-ONCE the help shows by it."
  (let ((depth (1+ (minibuffer-depth))))
    (minibuffer-with-setup-hook
        ;; Another setup hook can ask first, in a minibuffer over this one.
        (:append (lambda () (when (= (minibuffer-depth) depth) (rmc--set-up-help show say at-once))))
      (funcall read))))

(defun rmc--set-up-help (show say at-once)
  "Set up the minibuffer of a question, as `rmc--read-with-help' has it."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (current-local-map))
    (dolist (key (list help-char ??))
      (unless (lookup-key (current-local-map) (vector key))
        (define-key map (vector key) (lambda () (interactive) (funcall show t)))))
    (use-local-map map))
  (when (rmc--card-p)
    (funcall say 'open)
    ;; After a command that asked, however that ended.
    (add-hook 'post-command-hook (lambda () (funcall show 'again)) nil t))
  (when at-once (funcall show)))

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

(defun rmc--prompt-width (host column)
  "The pixels that this minibuffer's text has in its layer, HOST.
A box its place gives it, or its window's, is as wide whatever it says.  Else
it goes by the prompt it has, COLUMN pixels a character."
  (or (nth 2 (or (romacs-complete--given-placement host 0)
                 (and (eq romacs-complete-position 'window) (romacs-complete--window-placement host 0))))
      (let ((room (romacs-complete--prompt-room host)))
        (romacs-complete--prompt-box (romacs-complete--measure-prompt (current-buffer) column room) room column))))

(defun rmc--prompt-room ()
  "The room a question in this minibuffer can have: (COLUMNS ROWS HEIGHT BUFFER).
COLUMNS and ROWS are of plain text in its font and HEIGHT is in pixels, as
`rmc--fits-p' takes them.  A card open by it is as wide, and takes no height."
  (let* ((root (romacs-chrome-root-frame)) (most (or max-mini-window-height 0.25))
         (host (romacs--minibuffer-host root))
         ;; The box goes by this buffer's text, which the question hides.
         (width (if (and host (fboundp 'romacs-complete--prompt-room)) (rmc--prompt-width host (frame-char-width root))
                  (* (frame-char-width root) (car (romacs-popup-room 'card)))))
         (height (if (integerp most) (* most (frame-char-height root)) (floor (* most (frame-native-height root))))))
    (list (max 1 (1- (floor width (if face-remapping-alist (default-font-width) (frame-char-width root)))))
          (max 1 (floor height (if face-remapping-alist (default-font-height) (frame-char-height root))))
          height (current-buffer))))

(defun rmc--toast-rooms ()
  "The rooms, (COLUMNS ROWS . HEIGHT), a question in a toast can have.
The first that says it whole is its own: `romacs-layer-toast-lines', else all
that the pane has but two rows for the card by it.  The last is for one that
none does, half of those: its card says it whole."
  (pcase-let* ((`(,_ ,top ,_ ,bottom ,columns) (romacs-layer--toast-area)) (line (frame-char-height (romacs-chrome-root-frame)))
               (few (max 1 romacs-layer-toast-lines))
               (height (- bottom top rmc--card-gap rmc--card-air (* 4 romacs-layer--toast-padding) (* 2 (+ romacs-layer-margin line))))
               (most (/ height line)))
    `((,columns ,few) ,@(when (> most few) `((,columns ,most ,height) (,columns ,(max few (/ most 2)) ,height))))))

(defun rmc--form (columns rows question named keys)
  "How a question says its choices, (PLACE . ITEMS).
PLACE is `beside' the question or `under' it.  NAMED and KEYS are ways to say
them, with names and without, the longest first: each (WIDTH . ITEMS), with the
columns ITEMS take in one row.  Names are all in one row or not said.  COLUMNS
are the room's, ROWS those left under the question and QUESTION the columns of
its last row."
  (let ((put (lambda (place ways)
               (when-let* ((room (if (eq place 'beside) (- columns question 2) (if (> rows 0) columns 0)))
                           (way (seq-find (lambda (way) (<= (car way) room)) ways)))
                 (cons place (cdr way))))))
    (or (funcall put 'beside named) (funcall put 'under named) (funcall put 'beside keys) (funcall put 'under keys)
        (cons 'under (cdar (last keys))))))

(defun rmc--item-rows (items columns)
  "ITEMS, strings, in rows of COLUMNS that end between two of them."
  (let ((dot (propertize " · " 'face '(:inherit default :weight normal))) rows)
    (dolist (item items (nreverse rows))
      (let ((row (if rows (concat (car rows) dot item))))
        (if (and row (<= (romacs-layer--toast-width row) columns)) (setcar rows row) (push item rows))))))

(defun rmc--items-from (used items columns rows)
  "ITEMS after a question whose last row has USED of COLUMNS: in rows under it.
Where ROWS do not hold them they start beside it."
  (let ((under (rmc--item-rows items columns)) beside)
    (when (length> under rows)
      (while (and items (<= (+ used (romacs-layer--toast-width (car (rmc--item-rows (append beside (list (car items))) most-positive-fixnum)))) columns))
        (setq beside (append beside (list (pop items)))))
      (setq under (rmc--item-rows items columns)))
    (concat (car (rmc--item-rows beside most-positive-fixnum)) (and under "\n") (string-join under "\n"))))

(defun rmc--lay-out (question named keys columns rows)
  "QUESTION and its choices, NAMED or by their KEYS, as `rmc--form' says.
NAMED and KEYS are lists of ways to say them, each a list of strings, one for a
choice.  COLUMNS and ROWS are the room's.  The text cursor stands a blank after
QUESTION, whatever follows.  The spaces at the end are the room for a refusal:
for its mark, and where the last row has it for its words too."
  (pcase-let*
      ((one (lambda (items) (car (rmc--item-rows items most-positive-fixnum))))
       (wide (lambda (items) (cons (+ rmc--sign-room (romacs-layer--toast-width (funcall one items))) items)))
       (wrap (lambda (columns) (rmc--card-rows (split-string question "\n") (max 1 columns))))
       ;; Its last row has the cursor, and the mark where no key follows.
       (short (- columns 3))
       (lines (funcall wrap columns))
       (lines (if (> (rmc--widest (last lines)) short) (funcall wrap short) lines))
       (`(,place . ,items) (rmc--form columns (- rows (length lines)) (romacs-layer--toast-width (car (last lines)))
                                      (mapcar wide named) (mapcar wide keys)))
       (text (concat (string-join lines "\n") " " (propertize " " 'cursor t)
                     (cond ((not items) "")
                           ((eq place 'beside) (funcall one items))
                           (t (rmc--items-from (+ 2 (rmc--widest (last lines))) items (- columns rmc--sign-room) (- rows (length lines)))))))
       (free (- columns (rmc--widest (last (split-string text "\n"))))))
    (concat text (make-string (if (>= free rmc--refusal-room) rmc--refusal-room (max 0 (min free rmc--sign-room))) ?\s))))

(defun rmc--ways (choices how)
  "The ways to say CHOICES, (NAMED . KEYS) as `rmc--lay-out' takes them.
HOW is as in `rmc--question'."
  (let* ((help (and (memq how '(nil full)) (rmc--help-key choices)))
         (stay (propertize "\u00a0" 'display '(space :width 1)))
         (face (if (facep 'romacs-popup-key) 'romacs-popup-key 'help-key-binding))
         (key (lambda (choice) (propertize (key-description (vector (car choice))) 'face face)))
         (named (lambda (choice) (concat (funcall key choice) stay (propertize (cadr choice) 'face '(:inherit default :weight normal)))))
         ;; The help's key gives up its name before anything wraps.
         (helps (if help (list (list (funcall named (list help "help"))) (list (funcall key (list help)))) '(nil)))
         (say (lambda (say) (mapcar (lambda (help) (append (mapcar say choices) help)) helps))))
    (cons (unless (memq how '(alone keys)) (funcall say named)) (unless (eq how 'alone) (funcall say key)))))

(defun rmc--cut-over-lines (question from to dots columns)
  "QUESTION without FROM to TO, which has a line's end in it.
No row joins two lines.  One cut short is left out, and DOTS have a row of their
own, but for the outer two and any wider than COLUMNS: what is left of those
stands with DOTS where it was cut."
  (let* ((above (split-string (substring question 0 from) "\n")) (below (split-string (substring question to) "\n"))
         (start (car (last above))) (end (car below))
         (left (lambda (part whole outer marked)
                 (cond ((equal part whole) part)
                       ((and (not (string-empty-p part)) (or outer (> (romacs-layer--toast-width whole) columns))) marked))))
         (first (funcall left start (substring question (- from (length start)) (string-search "\n" question from))
                         (not (cdr above)) (concat start dots)))
         (last (funcall left end (concat (car (last (split-string (substring question 0 to) "\n"))) end)
                        (not (cdr below)) (concat dots end))))
    (string-join (append (butlast above) (and first (list first))
                         (and (member first (list nil start)) (member last (list nil end)) (list (propertize dots 'face 'shadow)))
                         (and last (list last)) (cdr below))
                 "\n")))

(defun rmc--cut-to-ends (question width)
  "The first and last lines of QUESTION in WIDTH columns, without those between.
They share WIDTH, and the one that needs less leaves its rest to the other."
  (let* ((first (substring question 0 (string-search "\n" question))) (last (substring question (string-match-p "[^\n]*\\'" question)))
         (dots (truncate-string-ellipsis)) (all (string-width last)) (half (/ width 2))
         (end (min all (max half (- width (string-width first))))) (start (- width end)))
    (concat (substring first 0 (romacs--string-cut first start)) dots "\n"
            (if (= end all) last (concat dots (substring last (or (romacs--string-cut last end t) 0)))))))

(defun rmc--cut (question width columns)
  "QUESTION in at most WIDTH columns, its middle elided, for rows of COLUMNS."
  (pcase (romacs-truncate-middle-part question width)
    (`(,from . ,to)
     (let ((dots (romacs-truncate--dots width)))
       (if (and (string-search "\n" (substring question from to)) (not (string-empty-p dots)))
           (rmc--cut-over-lines question from to dots columns)
         (concat (substring question 0 from) dots (substring question to)))))
    (_ question)))

(defun rmc--cut-for-toast (prompt)
  "PROMPT, or as much of its start and end as its toast holds with its keys.
What is cut names the key of the help too."
  (let ((rooms (rmc--toast-rooms)))
    (if (seq-some (lambda (room) (apply #'rmc--told-p prompt prompt room)) rooms) prompt
      (pcase-let* ((`(,columns ,rows . ,more) (car (last rooms))) (at (string-match-p rmc--keys-regexp prompt))
                   (question (substring prompt 0 at)) (keys (if at (substring prompt at) " ")) (key (key-description (vector help-char)))
                   (help (if (string-search key keys) "" (propertize key 'face 'help-key-binding)))
                   (fits (lambda (text) (apply #'rmc--fits-p text columns rows more)))
                   (ends (or (seq-find fits `(,@(unless (equal help "") (list (concat keys help " help ") (concat keys help " "))) ,keys)) keys))
                   (cut (lambda (width) (concat (rmc--cut question width columns) ends))))
        (funcall cut (rmc--most (lambda (width) (funcall fits (funcall cut width))) (min (string-width question) (* columns rows))))))))

(defun rmc--dress (question)
  "Give QUESTION its faces: its first and last lines ask, those between tell."
  (let ((above (string-search "\n" question)) (below (string-match-p "[^\n]*\\'" question)))
    (when (and above (< (1+ above) below))
      (add-face-text-property (1+ above) below '(:inherit default :weight normal) t question))
    (dolist (part `((0 . ,(or above (length question))) (,below . ,(length question))))
      (add-face-text-property (car part) (cdr part) 'minibuffer-prompt t question))))

(defun rmc--question (prompt choices &optional room how)
  "PROMPT, the keys and names of CHOICES and the key of the help, if any.
In ROOM, (COLUMNS ROWS . MORE) as `rmc--fits-p' takes it, they are in rows
\(`rmc--lay-out').  Where it does not hold them all PROMPT gives up its
middle, whatever is said: the text cursor after it stays.
Without ROOM they are in one.  HOW is what a card leaves to
say: `alone' no key, `named' all but the help's, `keys' those without names, or
`full', the default."
  (pcase-let* ((`(,columns ,rows . ,more) room) (question (copy-sequence (string-trim-right prompt)))
               ;; One row has only its first line, and says there is more.
               (question (if (and (eql rows 1) (string-search "\n" question))
                             (concat (substring question 0 (string-search "\n" question)) (truncate-string-ellipsis))
                           question))
               (lay (lambda (question how)
                      (pcase-let ((`(,named . ,keys) (rmc--ways choices how))) (rmc--lay-out question named keys columns rows)))))
    (rmc--dress question)
    (if (not columns)
        (concat question " " (propertize " " 'cursor t) (car (rmc--item-rows (caar (rmc--ways choices how)) most-positive-fixnum)))
      (let* ((room (min (string-width question) (* columns rows)))
             (fitted (lambda (cut) (funcall cut (rmc--most (lambda (width) (apply #'rmc--fits-p (funcall lay (funcall cut width) 'full) columns rows more)) room))))
             (said (funcall fitted (lambda (width) (rmc--cut question width columns)))))
        ;; Two lines alone of more: each has the room that the other leaves.
        (when (and (string-match-p "\\`[^\n]*\n[^\n]*\\'" said) (string-match-p "\n[^\n]*\n" question))
          (setq said (funcall fitted (lambda (width) (rmc--cut-to-ends question width)))))
        (funcall lay said how)))))

;;;###autoload
(defun read-multiple-choice (prompt choices &optional help-string show-help
                                    long-form)
  "Ask user to select an entry from CHOICES, prompting with PROMPT.
This function is used to ask the user a question with multiple
choices.

CHOICES should be a list of the form (KEY NAME [DESCRIPTION]).
KEY is a character the user should type to select the entry.
NAME is a short name for the entry to be displayed while prompting
\(if there's no room, it might be shortened).
DESCRIPTION is an optional longer description of the entry; it will
be displayed in a card by the question, or in batch as a message,
if the user requests more help.  The optional argument HELP-STRING
is a string with more to say.  It comes after the descriptions;
where no entry has one it is all the help, and should say what each
of the choices does.
If optional argument SHOW-HELP is non-nil, show the help screen
immediately, before any user input.  If SHOW-HELP is a string,
use it as the name of the help buffer.

By default, this function uses the minibuffer to read the key
non-modally (see `read-from-minibuffer').  However, if
`read-char-choice-use-read-key' is non-nil, the modal `read-key'
function is used instead.

In case of using the modal `read-key', this function translates user
input into responses by consulting the bindings in `query-replace-map';
see the documentation of that variable for more information.  The
relevant bindings for the purposes of this function are `recenter',
`scroll-up', `scroll-down', and `edit'.
If the user types the `recenter', `scroll-up', or `scroll-down'
responses, the function performs the requested window recentering or
scrolling, and then asks the question again.  If the user enters `edit',
the function starts a recursive edit.  When the user exit the recursive
edit, the multiple-choice prompt gains focus again.

When `use-dialog-box' is t (the default), and the command using this
function was invoked via the mouse, this function pops up a GUI dialog
to collect the user input, but only if Romacs is capable of using GUI
dialogs.  Otherwise, the function will always use text-mode dialogs.

The return value is the matching entry from the CHOICES list.

If LONG-FORM is non-nil, do a `completing-read' over the NAME elements
in CHOICES instead.  In this case, GUI dialog is not used, regardless
of the value of `use-dialog-box' and whether the function was invoked
via a mouse gesture.

Usage example:

\(read-multiple-choice \"Continue connecting?\"
                      \\='((?a \"always\")
                        (?s \"session only\")
                        (?n \"no\")))"
  (cond (long-form
         (read-multiple-choice--long-answers prompt choices))
        ((or read-char-choice-use-read-key (use-dialog-box-p))
         (read-multiple-choice--short-answers
          prompt choices help-string show-help))
        (t
         (read-multiple-choice--from-minibuffer
          prompt choices help-string show-help))))

(defun rmc--read-dialog (prompt choices)
  "The key of the one of CHOICES picked in a dialog that asks PROMPT."
  (x-popup-dialog
   t (cons prompt (mapcar (lambda (elem) (romacs-menu-answer (car elem) (capitalize (cadr elem)) (car elem)))
                          choices))))

(defun rmc--read-key (choices)
  "Read a key, one of CHOICES or of `query-replace-map', or nil.
\\`C-g' quits, and Escape where it is no choice."
  (condition-case nil
      ;; Do NOT use read-event here.  That function does not consult
      ;; input-decode-map (bug#75886).  `rmc--make-way' watches the others.
      (let ((key (romacs-key-or-latin
                  (read-key)
                  (lambda (key) (or (assq key choices) (lookup-key query-replace-map (vector key) t))))))
        (when (or (eq key ?\C-g) (and (eq key ?\e) (not (assq key choices))))
          (signal 'quit nil))
        key)
    (error nil)))

(defun rmc--obey-key (key)
  "Scroll, recenter or edit as KEY asks in `query-replace-map', if it does."
  (pcase (lookup-key query-replace-map (vector key) t)
    ('recenter (recenter) t)
    ('scroll-up (ignore-errors (scroll-up-command)) t)
    ('scroll-down (ignore-errors (scroll-down-command)) t)
    ('scroll-other-window (ignore-errors (scroll-other-window)) t)
    ('scroll-other-window-down (ignore-errors (scroll-other-window-down)) t)
    ('edit (rmc--edit) t)))

(defun rmc--edit ()
  "Edit with the question put away until that ends."
  (rmc--make-way)
  ;; Its keys answer nothing in there: the read says it again after.
  (when (fboundp 'romacs-layer-question) (romacs-layer-question nil))
  (let ((rmc--edit-said (substitute-command-keys "Recursive edit: \\[exit-recursive-edit] returns to the question")))
    (message "%s" rmc--edit-said)
    (unwind-protect (save-match-data (save-excursion (recursive-edit)))
      (when (rmc--card-p) (romacs-layer-toast-hide-text rmc--edit-said)))))

(defun rmc--sized (text full)
  "TEXT with blanks to the columns and rows of FULL, before a refusal in it."
  (let* ((lines (split-string text "\n")) (rows (split-string full "\n"))
         (columns (max 0 (- (rmc--widest rows) (rmc--widest (last lines)))))
         (at (or (text-property-any 0 (length text) 'rmc-gap t text) (length text))))
    (concat (substring text 0 at) (make-string columns ?\s) (substring text at)
            (string-join (make-list (max 0 (- (length rows) (length lines))) "\n ")))))

(defun rmc--put-toast (text &optional asked how)
  "Ask TEXT in the toast of the question asked, and return it, or ASKED.
That is the string this question has asked, still up if it says the same.
Whose the toast is goes by the very string: another can say the same too.
With HOW it is only drawn again: a message since, maybe a prompt, stays."
  (let ((since (and how asked (rmc--card-p) (not (member (current-message) (list nil asked))))))
    (if (and asked (eq asked (bound-and-true-p romacs-layer--question)) (equal-including-properties text asked)) (setq text asked)
      (when (fboundp 'romacs-layer-question) (romacs-layer-question text)))
    (unless since (message "%s" text))
    ;; Its toast now, not at the next wait: the card goes by it.
    ;; The echo area shows nothing while a minibuffer is active.
    (cond ((or since (and (> (minibuffer-depth) 0) (rmc--card-p))) (romacs-layer-toast text))
          ((fboundp 'romacs--echo-sync) (romacs--echo-sync))))
  text)

(defun rmc--lay-in-toast (prompt choices how refused)
  "PROMPT and CHOICES, laid out for a toast: (SAID . TEXT), TEXT of its full size.
HOW is as in `rmc--question' and REFUSED as in `rmc--refuse'."
  (let* ((room (rmc--card-p)) (rooms (if room (rmc--toast-rooms) '(nil)))
         (full (seq-some (lambda (tail) (let ((full (rmc--question prompt choices (car tail)))) (and (or (not (cdr tail)) (rmc--says-p full prompt)) full)))
                         (list rooms (cdr rooms) (cddr rooms))))
         (rows (split-string full "\n"))
         (laid (if room (rmc--question prompt choices (list (rmc--widest rows) (length rows)) how) full))
         (said (rmc--refuse laid refused)))
    (cons said (if room (rmc--sized said full) (copy-sequence said)))))

(defun rmc--take-toast (asked)
  "Take down the toast of ASKED, a question's very string, and return if it was up."
  (when (and asked (eq asked (bound-and-true-p romacs-layer--question))) (romacs-layer-question nil) t))

(defun rmc--say-in-toast (prompt choices)
  "A function that asks PROMPT and CHOICES in a toast, as in `rmc--card'.
A toast that shrank could move: it keeps the size of the full question.  When
the read calls it this is the question asked, whatever was asked or searched
in a recursive edit.  Else it is only laid out again, if it is still asked.
REFUSED `under' takes its toast down, which is back once nothing is over it:
as it was, and laid out if its room changed then."
  (let (asked gone (now 'full))
    (lambda (how &optional refused)
      (unless (memq how '(nil same)) (setq now how))
      (let ((up (and asked (eq asked (bound-and-true-p romacs-layer--question)))) (was gone))
        (cond
         ((eq refused 'under)
          (cond (up (setq gone t) (romacs-layer-question nil))
                (gone (setq gone 'moved)))
          nil)
         ((or up gone (not how))
          (when gone (setq gone nil) (rmc--put-toast asked))
          (unless (and (eq was t) (eq how 'same))
            (with-local-quit
              (pcase-let ((`(,said . ,text) (rmc--lay-in-toast prompt choices now refused)))
                ;; Asked anew, a question takes down the toast of the last one.
                (setq asked (rmc--put-toast text asked how))
                said)))))))))

(defun rmc--ask-with-keys (choices say show help)
  "Ask with SAY until a key of one of CHOICES is read, and return it.
SHOW shows the help, first of all with HELP (`rmc--with-help')."
  (let (answer wrong)
    (unwind-protect
        (while (not answer)
          (if wrong (funcall show 'refused)
            (funcall say nil)
            (funcall show (cond ((not help) 'heard) ((eq help 'turn)))))
          (setq help nil wrong nil)
          (let ((key (rmc--read-key (append choices '((??))))))
            (cond ((null key))
                  ((rmc--obey-key key))
                  ((assq key choices) (setq answer key))
                  ((memq key `(?? ,help-char)) (setq help 'turn))
                  (t (ding) (setq wrong t)))))
      (when (fboundp 'romacs-layer-question) (romacs-layer-question nil)))
    answer))

(defun read-multiple-choice--short-answers (prompt choices help-string show-help)
  (let* ((dialog (use-dialog-box-p)) (say (if dialog #'ignore (rmc--say-in-toast prompt choices))))
    (rmc--with-help
     prompt choices help-string show-help say
     (lambda (show)
       (save-window-excursion
         (save-excursion
           (assq (if dialog (rmc--read-with-help show say show-help (lambda () (rmc--read-dialog prompt choices)))
                   (rmc--ask-with-keys choices say show show-help))
                 choices)))))))

(defun read-multiple-choice--long-answers (prompt choices)
  (let ((answer
         (completing-read
          (concat prompt " ("
                  (mapconcat #'identity (mapcar #'cadr choices) "/")
                  ") ")
          (mapcar #'cadr choices) nil t)))
    (seq-find (lambda (elem)
                (equal (cadr elem) answer))
              choices)))

(defvar overriding-text-conversion-style)

(defun rmc--refuse-key (show)
  "Say with SHOW that the key typed is no choice, till the next help or answer."
  (ding)
  (if (rmc--card-p) (funcall show 'refused) (minibuffer-message rmc--refusal)))

(defun rmc--minibuffer-map (choices show answer)
  "The keys of a question in the minibuffer.
Those of CHOICES but \\`C-g', which quits, call ANSWER with the key.
`help-char' and `?', where they are none, call SHOW for the help's next page.
Another key is refused (`rmc--refuse-key')."
  (let ((map (make-sparse-keymap))
        (help (lambda () (interactive) (funcall show t))))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map (vector help-char) help)
    (define-key map [??] help)
    (pcase-dolist (`(,key . ,_) choices)
      (let ((pick (lambda () (interactive) (funcall answer key))))
        (unless (eq key ?\C-g) (define-key map (vector key) pick))
        ;; The parent quits with the key itself.
        (when (eq key ?\e) (define-key map [escape] pick))))
    ;; Return would answer with nothing, which no caller expects.
    (dolist (command '(self-insert-command exit-minibuffer))
      (define-key map (vector 'remap command) (romacs-refusing-command (lambda () (interactive) (rmc--refuse-key show)))))
    map))

(defun read-multiple-choice--from-minibuffer (prompt choices help-string show-help)
  ;; Read short answers from the minibuffer.
  (let ((this-command this-command)
        (real-this-command real-this-command)
        (enable-recursive-minibuffers t)
        (overriding-text-conversion-style nil)
        (say (rmc--say-in-minibuffer prompt choices))
        answer)
    (rmc--with-help
     prompt choices help-string show-help say
     (lambda (show)
       (when (fboundp 'set-text-conversion-style)
         (set-text-conversion-style text-conversion-style))
       (let ((map (rmc--minibuffer-map choices show (lambda (key) (setq answer key) (exit-minibuffer)))))
         (rmc--read-with-help show say show-help
                              (lambda ()
                                ;; Hidden, its width is the box's: with room for a refusal.
                                (read-from-minibuffer (concat (rmc--question prompt choices)
                                                              (and (rmc--card-p) (make-string rmc--refusal-room ?\s)) " ") nil map))))))
    (assq answer choices)))

(provide 'rmc)

;;; rmc.el ends here
