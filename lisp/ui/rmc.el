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

;;;; The help in a card by the question

(declare-function romacs-chrome-bottom "romacs-chrome" (&optional frame except))
(declare-function romacs-chrome-root-frame "romacs-chrome" (&optional frame))
(declare-function romacs-chrome-top "romacs-chrome" (&optional frame))
(declare-function romacs-complete--prompt-follow "romacs-complete" (buffer))
(declare-function romacs-complete--prompt-room "romacs-complete-panel" (frame))
(declare-function romacs-layer--toast-line "romacs-layer-text" (line columns most))
(declare-function romacs-layer--toast-area "romacs-layer" ())
(declare-function romacs-layer--toast-width "romacs-layer-text" (string))
(declare-function romacs-layer--untab "romacs-layer-text" (line))
(declare-function romacs-layer--box "romacs-layer-text" (frame))
(declare-function romacs-layer--frame-of "romacs-layer" (buffer &optional root))
(declare-function romacs-layer--question-p "romacs-layer" (toast))
(declare-function romacs-layer-text-size "romacs-layer" (buffer columns lines &optional root))
(declare-function romacs-layer-question "romacs-layer" (text))
(declare-function romacs-layer-toast "romacs-layer" (text &optional kind))
(declare-function romacs-popup--padding "romacs-popup" (kind))
(declare-function romacs-popup-clear-drawers "romacs-popup-view" (root left width))
(declare-function romacs-popup-hide "romacs-popup" (buffer))
(declare-function romacs-popup-kind-p "romacs-popup" (kind buffer))
(declare-function romacs-popup-room "romacs-popup" (kind))
(declare-function romacs-popup-show "romacs-popup" (kind buffer &rest args))
(defvar romacs-layer--question)
(defvar romacs-layer--toasts)
(defvar romacs-layer-toast-lines)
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
takes how, as `rmc--question' does.  The read alone calls it with nil, for as
it was, and whether a key was refused.")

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
Descriptions keep to COLUMNS as in `rmc--choice-lines'."
  (pcase-let* ((`(,prompt ,choices . ,text) help)
               (lines (and text (split-string (string-trim-right text) "\n"))))
    (append (and prompt (append (split-string prompt "\n") '(""))) (rmc--choice-lines choices columns) (and choices text '("")) lines)))

(defun rmc--card-rows (lines columns)
  "LINES as rows of at most COLUMNS."
  (mapcan (lambda (line) (romacs-layer--toast-line (romacs-layer--untab line) columns nil)) lines))

(defun rmc--row-choice (row)
  "The choice that ROW of a card is of, or nil."
  (and row (length> row 0) (get-text-property (1- (length row)) 'rmc-choice row)))

(defun rmc--card-break (rows most)
  "How many of ROWS, at most MOST, a page takes: not a part of a choice.
Only one of more rows than a page has goes on over a page's end."
  (let ((choice (lambda (at) (rmc--row-choice (nth at rows)))) (at most))
    (while (and (> at 0) (funcall choice at) (eq (funcall choice at) (funcall choice (1- at)))) (cl-decf at))
    (if (> at 0) at most)))

(defun rmc--card-pages (rows most &optional first)
  "ROWS in pages of at most MOST, none with an empty row at its top or end.
The first has at most FIRST, or MOST.  No row is on two pages."
  (let* ((blank (lambda (row) (string-blank-p row)))
         (trim (lambda (rows) (nreverse (seq-drop-while blank (reverse (seq-drop-while blank rows))))))
         (rows (funcall trim rows)) (room (or first most)) pages)
    (while (length> rows room)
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
The card has ALONE rows by a question alone, nil for never, and MOST by one that
says its choices.  The first is by the question alone if it can tell them all."
  (let* ((turned (lambda (rows) (max 1 (1- rows)))) (whole (rmc--card-pages rows most))
         (first (and alone (car (rmc--card-pages rows (funcall turned alone))))))
    (cond ((and first (rmc--card-tells-p rows first)) (rmc--card-pages rows (funcall turned most) (funcall turned alone)))
          ((cdr whole) (rmc--card-pages rows (funcall turned most)))
          (t whole))))

(defun rmc--card-page (pages page most key)
  "PAGE of PAGES, as `rmc--card-turns' has them, in at most MOST rows.
If there are more its number and KEY, which turns them, if any, are in the last."
  (let ((count (length pages)) (muted (lambda (text) (propertize text 'face 'romacs-ui-muted))))
    (if (or (= count 1) (= most 1)) (nth page pages)
      `(,@(nth page pages)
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
there, each LINE pixels, between EDGES pixels of its own.  QUESTION and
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
          ((> clear 0) (funcall by 1)))))

(defun rmc--draw-card (buffer)
  "Show BUFFER's `rmc--card' by the question, or hide it.
A question in the prompt is alone by a page that tells every choice
\(`rmc--card-tells-p').  By another it says them: their names where that leaves
the card a row, else their keys.  With no room for a card or on an error it is
full.  The card says it whole where it is cut."
  (pcase-let* ((card (buffer-local-value 'rmc--card buffer)) (`((,prompt . ,rest) ,_ ,page ,say) card) (stands nil)
               ;; Its text starts under the question's.
               (romacs-popup-look `((card :radius 8 :padding ,romacs-layer--toast-padding :interaction passive) . ,romacs-popup-look))
               (plan (lambda (how)
                       (let ((shown (funcall say how)))
                         (rmc--card-plan `(,(and shown (not (rmc--says-p shown prompt)) prompt) . ,rest))))))
    (unwind-protect
        (pcase-let* ((at (and (car rest) (funcall plan 'alone))) (`(,rows ,_ ,_ ,_ ,alone . ,_) at)
                     (pages (and alone (rmc--card-tells-p rows rows) (rmc--card-pages rows alone))))
          (when (or (not pages) (cdr pages))
            (setq at (funcall plan 'named))
            (unless (nth 4 at) (setq at (funcall plan 'keys)))
            (unless alone (setq rows (car at)))
            (setq pages (rmc--card-turns rows alone (or (nth 4 at) 1)) page (mod page (length pages)))
            (when (and alone (rmc--card-tells-p rows (nth page pages))) (setq at (funcall plan 'alone))))
          (setq stands (rmc--place-card buffer at pages (mod page (length pages)))))
      (unless stands (rmc--hide-card buffer)))))

(defun rmc--help-rows (help question columns)
  "The rows of HELP, as in `rmc--card', by a QUESTION with room for that many
columns.  A line has COLUMNS, but one with the property `rmc-prose' no more
than the question and the other rows need."
  (let* ((rows (mapcar (lambda (line)
                         (if (and (length> line 0) (get-text-property 0 'rmc-prose line)) line (rmc--card-rows (list line) columns)))
                       (rmc--help-lines help columns)))
         (present (min columns (max question (rmc--widest (apply #'append (seq-filter #'listp rows)))))))
    (mapcan (lambda (rows) (if (stringp rows) (rmc--card-rows (list rows) present) rows)) rows)))

(defun rmc--widest (rows)
  "The columns of the widest of ROWS."
  (apply #'max 1 (mapcar #'romacs-layer--toast-width rows)))

(defun rmc--card-plan (help)
  "Where a card with HELP, as in `rmc--card', goes: (ROWS LEFT WIDTH . PLACE).
It is at least as wide as the question, and ends where that does in a corner.
PLACE is `rmc--card-place''s."
  (pcase-let*
      ((root (romacs-chrome-root-frame)) (cw (frame-char-width root))
       (edges (* 2 (romacs-popup--padding 'card)))
       (`(,(and question `(,start ,_ ,end ,_)) ,prompt) (rmc--boxes root))
       (host (romacs--minibuffer-host root)) (toast (not (memq (car (rmc--askers root)) (list nil host))))
       ;; A window's last column is its continuation glyph's.
       (rows (rmc--help-rows help (1- (/ (- end start edges) cw)) (max 1 (1- (car (romacs-popup-room 'card))))))
       (room (cons (romacs-chrome-top root) (romacs-chrome-bottom root host)))
       (width (max (- end start) (+ edges (* cw (1+ (rmc--widest rows))))))
       (left (max 0 (min (/ (- (+ start end) width) 2)
                         (- (if toast end (max end (- (frame-native-width root) romacs-layer-margin))) width))))
       (prompt (and prompt (< left (nth 2 prompt)) (< (car prompt) (+ left width)) prompt)))
    `(,rows ,left ,width . ,(rmc--card-place question prompt room (+ edges rmc--card-air) (frame-char-height root) (length rows)))))

(defun rmc--place-card (buffer plan pages page)
  "Show PAGE of PAGES in BUFFER's card where PLAN, a `rmc--card-plan', says.
The question is over its edge (`rmc--card-gap').  Return its frame, or nil
where there is no room."
  (pcase-let* ((key (nth 1 (buffer-local-value 'rmc--card buffer)))
               (`(,_ ,left ,width ,below ,most . ,edge) plan)
               (root (romacs-chrome-root-frame)) (cw (frame-char-width root)) (ch (frame-char-height root))
               (edges (* 2 (romacs-popup--padding 'card))))
    (when most
      (with-current-buffer buffer
        (let ((inhibit-read-only t)) (erase-buffer) (insert (string-join (rmc--card-page pages page most key) "\n")) (goto-char (point-min))))
      ;; Rows with glyphs of another font can be taller than the frame's.
      (let* ((height (+ rmc--card-air (* ch (cdr (romacs-layer-text-size buffer (/ width cw) most root)))))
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

(defvar rmc--asking nil
  "The questions that wait for an answer, the innermost first.
Each is a function that puts its card away until its own read goes on.")

(defun rmc--make-way (&optional _ by-key &rest watched)
  "Put away the card of the question that waits: something else asks now.
What asks for a key binds `cursor-in-echo-area': WATCHED, that it is BY-KEY."
  (when (and rmc--asking (or by-key (not watched))) (funcall (car rmc--asking))))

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

(defun rmc--show-card (buffer help key say turn)
  "Show HELP in BUFFER's card by the question, and return its frame if it stands.
KEY turns the pages: with TURN, the one after the page that shows.  HELP and
SAY are as in `rmc--card'."
  (with-current-buffer buffer
    (unless rmc--card
      ;; One colour for the keys of a floater, those in a caller's text too.
      (setq-local mode-line-format nil header-line-format nil cursor-type nil truncate-lines t
                  face-remapping-alist '((help-key-binding romacs-popup-key)))
      (add-hook 'kill-buffer-hook (lambda () (rmc--hide-card buffer)) nil t))
    (setq rmc--card (list help key (cond ((not (romacs-popup-kind-p 'card buffer)) 0)
                                         (turn (1+ (nth 2 rmc--card)))
                                         (t (nth 2 rmc--card)))
                          say)))
  (rmc--draw-card buffer))

(defun rmc--help-key (choices)
  "The key that shows the help of CHOICES: `?', or `help-char' where that is
one of them, or nil where both are."
  (seq-find (lambda (key) (not (assq key choices))) (list ?? help-char)))

(defun rmc--with-help (prompt choices help-string show-help say ask)
  "Call ASK with a function that shows the help, and remove the help after.
It is what CHOICES do, then HELP-STRING unless blank, which stands alone
where no choice has a description.  It is in a buffer of this question
alone, which SHOW-HELP names if it is a string.  On a display with layers it
is a card; else a message, which PROMPT heads.  The function takes whether to
turn to the next page, or `again' for the card put away while another asked,
or `refused' for that and to say that a key was no choice.
SAY, as in `rmc--card', is called when the room of the question changes too."
  (let* ((name (if (stringp show-help) show-help "*Multiple Choice Help*"))
         (text (and (stringp help-string) (not (string-blank-p help-string)) help-string))
         (help `(,prompt ,(and (or (not text) (seq-some #'caddr choices)) choices) . ,text))
         buffer aside
         (stands (lambda () (and (buffer-live-p buffer) (romacs-popup-kind-p 'card buffer))))
         (show (lambda (&optional turn)
                 (if (memq turn '(again refused))
                     (progn (when (and aside (buffer-live-p buffer)) (rmc--draw-card buffer))
                            (when (eq turn 'refused)
                              (let ((card (and (funcall stands) buffer)))
                                (rmc--refuse-in-card (funcall say nil (if (rmc--card-foot card) 'foot t)) card))))
                   (if (not (rmc--card-p)) (message "%s" (string-join (rmc--help-lines help 80) "\n"))
                     (unless (buffer-live-p buffer) (setq buffer (generate-new-buffer name)))
                     (rmc--show-card buffer help (rmc--help-key choices) say turn)))
                 (setq aside nil)))
         (draw (lambda () (if (funcall stands) (rmc--draw-card buffer) (funcall say 'full))))
         (hide (lambda () (when (funcall stands) (setq aside t) (rmc--hide-card buffer))))
         (end (progn (rmc--make-way) (if (rmc--card-p) (rmc--follow-question draw hide) #'ignore))))
    (unwind-protect (funcall ask show)
      (funcall end)
      (when (buffer-live-p buffer)
        ;; Answered: nothing says the question again.
        (with-current-buffer buffer (setq rmc--card nil))
        ;; Asked until its card has gone: the toasts that kept off it move back.
        (when (rmc--card-p)
          (let ((romacs-layer--question (or romacs-layer--question t))) (romacs-popup-hide buffer)))
        (let ((kill-buffer-quit-windows t)) (kill-buffer buffer))))))

(defun rmc--refit-prompt (buffer)
  "Give the prompt in BUFFER the rows it needs now, no more."
  ;; Another prompt over it has the box then.
  (when (and (fboundp 'romacs-complete--prompt-follow) (eq (window-buffer (minibuffer-window)) buffer))
    (let ((resize-mini-windows t)) (romacs-complete--prompt-follow buffer))))

(defun rmc--say-in-minibuffer (prompt choices)
  "A function that shows PROMPT and CHOICES in a minibuffer, as in `rmc--card'.
The first call is in it.  Its own prompt is hidden, never edited, under the
question as it is laid out for the room and font of now: what was typed, its
undo and every position stay.  The keys and a refusal are after the cursor."
  (let (over end (now 'full))
    (lambda (how &optional refused)
      (unless over
        (let ((at (max (point-min) (1- (minibuffer-prompt-end)))))
          (setq over (make-overlay (point-min) at) end (make-overlay at (point-max) nil nil t)))
        (overlay-put over 'invisible t)
        (dolist (overlay (list over end)) (overlay-put overlay 'evaporate t)))
      (when (overlay-buffer over)
        (with-current-buffer (overlay-buffer over)
          (setq now (or how now))
          (let* ((said (rmc--refuse (rmc--question prompt choices (rmc--prompt-room) now) refused (minibuffer-contents)))
                 (at (rmc--cursor said)))
            ;; Between the two are the hidden prompt's last blank and what is typed.
            (cl-loop for (overlay side text) in `((,over before-string ,(substring said 0 (1- at))) (,end after-string ,(substring said at)))
                     unless (equal-including-properties text (overlay-get overlay side)) do (overlay-put overlay side text))
            (rmc--refit-prompt (current-buffer))
            said))))))

(defun rmc--read-with-help (show say at-once read)
  "Call READ, which asks in the minibuffer, with keys for the help SHOW shows.
`?' and `help-char' show it and turn its pages, where READ takes neither.
Once the question shows SAY lays it out, and AT-ONCE the help shows by it."
  (minibuffer-with-setup-hook
      (:append (lambda ()
                 (let ((map (make-sparse-keymap)))
                   (set-keymap-parent map (current-local-map))
                   (dolist (key (list help-char ??))
                     (unless (lookup-key (current-local-map) (vector key))
                       (define-key map (vector key) (lambda () (interactive) (funcall show t)))))
                   (use-local-map map))
                 (when (rmc--card-p)
                   (funcall say 'full)
                   ;; After a command that asked, however that ended.
                   (add-hook 'post-command-hook (lambda () (funcall show 'again)) nil t))
                 (when at-once (funcall show))))
    (funcall read)))

(defconst rmc--refusal (propertize "not a choice" 'face '(:inherit warning :weight normal))
  "What a question says to a key that answers nothing.")

(declare-function romacs-icon "romacs-icons-roles" (name &optional face))

(defconst rmc--sign-room 2
  "The columns of a refusal's mark: a blank and its own.")

(defconst rmc--refusal-room (+ rmc--sign-room 1 (length rmc--refusal)) "Those of its mark and its words.")

(defun rmc--cursor (question)
  "Where the text cursor stands in QUESTION, as `rmc--question' has it."
  (text-property-not-all 0 (length question) 'cursor nil question))

(defun rmc--refuse (question refused &optional typed)
  "QUESTION, as `rmc--question' has it, without the room at its end.
If REFUSED it ends in a mark and what that means, if the room beside TYPED, an
answer's text, holds both.  Else in the mark alone, or in neither if REFUSED is
`foot': a card has them."
  (let* ((end (max (1+ (rmc--cursor question)) (length (string-trim-right question " +"))))
         (room (- (length question) end (string-width (or typed "")))))
    (concat (substring question 0 end)
            (and refused (or (>= room rmc--refusal-room) (not (eq refused 'foot)))
                 (concat (and (> end (1+ (rmc--cursor question))) " ")
                         (if (>= room rmc--refusal-room) (rmc--refusal-said) (rmc--refusal-mark)))))))

(defun rmc--refusal-mark () "The mark of a refused key." (romacs-icon 'agent-failed '(:inherit warning :weight normal)))
(defun rmc--refusal-said () "That mark and what it means." (concat (rmc--refusal-mark) " " rmc--refusal))

(defun rmc--card-foot (card)
  "Where CARD, a buffer or nil, turns its pages in a row with room for a refusal."
  (when-let* ((window (and card (get-buffer-window card t))) (end (with-current-buffer card (point-max)))
              (turn (text-property-any 1 end 'rmc-turn t card)))
    (and (> (window-body-width window) (+ (- end turn) rmc--refusal-room)) turn)))

(defun rmc--refuse-in-card (said card)
  "End the foot of CARD (`rmc--card-foot') in a refusal, unless SAID does."
  (when card (with-current-buffer card (remove-overlays nil nil 'evaporate t)))
  (when-let* ((turn (and (not (string-suffix-p rmc--refusal said)) (rmc--card-foot card))))
    (with-current-buffer card
      (let ((over (make-overlay turn (point-max) nil nil t)))
        (overlay-put over 'evaporate t)
        (overlay-put over 'after-string ; A layer's last column is its continuation glyph's.
                     (concat (propertize " " 'display `(space :align-to (- right ,rmc--refusal-room))) (rmc--refusal-said)))))))

(defun rmc--fits-p (text columns rows)
  "Whether ROWS rows of COLUMNS hold TEXT."
  (not (length> (rmc--card-rows (split-string text "\n") columns) rows)))

(defun rmc--prompt-room ()
  "The (COLUMNS ROWS) a question in this minibuffer can have, in its font.
A card open by it is as wide, and takes none of the rows."
  (let* ((root (romacs-chrome-root-frame)) (most (or max-mini-window-height 0.25))
         (host (romacs--minibuffer-host root))
         (width (if (and host (fboundp 'romacs-complete--prompt-room)) (romacs-complete--prompt-room host)
                  (* (frame-char-width root) (car (romacs-popup-room 'card)))))
         (height (if (integerp most) (* most (frame-char-height root)) (floor (* most (frame-native-height root))))))
    (list (max 1 (1- (floor width (if face-remapping-alist (default-font-width) (frame-char-width root)))))
          (max 1 (floor height (if face-remapping-alist (default-font-height) (frame-char-height root)))))))

(defun rmc--toast-room ()
  "The (COLUMNS ROWS) a question in a toast can have."
  (list (nth 4 (romacs-layer--toast-area)) (max 1 romacs-layer-toast-lines)))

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
                           (t (concat "\n" (string-join (rmc--item-rows items (- columns rmc--sign-room)) "\n"))))))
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

(defun rmc--question (prompt choices &optional room how)
  "PROMPT, the keys and names of CHOICES and the key of the help, if any.
In ROOM, (COLUMNS ROWS), they are in rows (`rmc--lay-out').  Where it does not
hold them all PROMPT gives up its middle, whatever is said: the text cursor
after it stays.  Without ROOM they are in one.  HOW is what a card leaves to
say: `alone' no key, `named' all but the help's, `keys' those without names, or
`full', the default."
  (pcase-let* ((`(,columns ,rows) room) (question (copy-sequence (string-trim-right prompt)))
               (lay (lambda (question how)
                      (pcase-let ((`(,named . ,keys) (rmc--ways choices how))) (rmc--lay-out question named keys columns rows)))))
    (add-face-text-property 0 (length question) 'minibuffer-prompt t question)
    (if (not columns)
        (concat question " " (propertize " " 'cursor t) (car (rmc--item-rows (caar (rmc--ways choices how)) most-positive-fixnum)))
      (cl-loop for cut = question then (romacs-truncate-middle question width)
               for width downfrom (min (string-width question) (* columns rows)) to 1
               until (rmc--fits-p (funcall lay cut 'full) columns rows) finally return (funcall lay cut how)))))

(defun rmc--says-p (question prompt)
  "Whether QUESTION, in rows of its own, begins with all of PROMPT."
  (let ((words (lambda (text) (replace-regexp-in-string "[ \n]+" "" text))))
    (string-prefix-p (funcall words prompt) (funcall words question))))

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
    ('edit (rmc--make-way)
           (save-match-data
             (save-excursion
               (message "%s" (substitute-command-keys
                              "Recursive edit; type \\[exit-recursive-edit] to return to help screen"))
               (recursive-edit)))
           t)))

(defun rmc--sized (text full)
  "TEXT with blanks to the columns and rows of FULL."
  (let* ((lines (split-string text "\n")) (rows (split-string full "\n"))
         (columns (max 0 (- (rmc--widest rows) (rmc--widest (last lines))))))
    (concat text (make-string columns ?\s)
            (string-join (make-list (max 0 (- (length rows) (length lines))) "\n ")))))

(defun rmc--say-in-toast (prompt choices)
  "A function that asks PROMPT and CHOICES in a toast, as in `rmc--card'.
A toast that shrank could move: it keeps the size of the full question.  When
the read calls it this is the question asked, whatever was asked or searched
in a recursive edit.  Else it is only laid out again, if it is still asked."
  (let (asked (now 'full))
    (lambda (how &optional refused)
      (setq now (or how now))
      (when (or (not how) (equal asked (bound-and-true-p romacs-layer--question)))
        (pcase-let* ((room (and (rmc--card-p) (rmc--toast-room))) (full (rmc--question prompt choices room))
                     (rows (split-string full "\n"))
                     (laid (if room (rmc--question prompt choices (list (rmc--widest rows) (length rows)) now) full))
                     (said (rmc--refuse laid refused))
                     (text (if room (rmc--sized said full) said)))
          ;; Asked anew, a question takes down the toast of the last one.
          (setq asked text)
          (unless (equal-including-properties text (bound-and-true-p romacs-layer--question))
            (when (fboundp 'romacs-layer-question) (romacs-layer-question text)))
          (message "%s" text)
          ;; Its toast now, not at the next wait: the card goes by it.
          ;; The echo area shows nothing while a minibuffer is active.
          (cond ((and (> (minibuffer-depth) 0) (rmc--card-p)) (romacs-layer-toast text))
                ((fboundp 'romacs--echo-sync) (romacs--echo-sync)))
          said)))))

(defun rmc--ask-with-keys (choices say show help)
  "Ask with SAY until a key of one of CHOICES is read, and return it.
SHOW shows the help, first of all with HELP (`rmc--with-help')."
  (let (answer wrong)
    (unwind-protect
        (while (not answer)
          (if wrong (funcall show 'refused)
            (funcall say nil)
            (funcall show (cond ((not help) 'again) ((eq help 'turn)))))
          (setq help nil)
          (let ((key (rmc--read-key (append choices '((??))))))
            (cond ((null key))
                  ((rmc--obey-key key))
                  ((assq key choices) (setq answer key))
                  ((memq key `(?? ,help-char)) (setq help 'turn wrong nil))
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
    (define-key map [remap self-insert-command]
                (romacs-refusing-command (lambda () (interactive) (rmc--refuse-key show))))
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
