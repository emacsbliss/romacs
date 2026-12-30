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
;; changes no window; without layers it is a window at the bottom.

;;; Code:

(defun rmc--add-key-description (elem)
  (let* ((char (car elem))
         (name (cadr elem))
         (pos (seq-position name char))
         (desc (key-description (char-to-string char)))
         (graphical-terminal
          (display-supports-face-attributes-p
           '(:underline t) (window-frame)))
         (altered-name
          (cond
           ;; Not in the name string, or a special character.
           ((or (not pos)
                (member desc '("ESC" "TAB" "RET" "DEL" "SPC")))
            (format "%s %s"
                    (if graphical-terminal
                        (propertize desc 'face 'read-multiple-choice-face)
                      (propertize desc 'face 'help-key-binding))
                    name))
           ;; The prompt character is in the name, so highlight
           ;; it on graphical terminals.
           (graphical-terminal
            (setq name (copy-sequence name))
            (put-text-property pos (1+ pos)
                               'face 'read-multiple-choice-face
                               name)
            name)
           ;; And put it in [bracket] on non-graphical terminals.
           (t
            (concat
             (substring name 0 pos)
             "["
             (upcase (substring name pos (1+ pos)))
             "]"
             (substring name (1+ pos)))))))
    (cons char altered-name)))

(defun rmc--show-window (buf prompt help)
  "Show HELP, as in `rmc--card', under PROMPT in a window of BUF."
  (let* (;; Show non-selected resized Help window at bottom.
         (help-window-select nil)
         (display-buffer-base-action
          `(display-buffer--maybe-at-bottom
            . ((window-height . ,#'fit-window-to-buffer))))
         ;; Inhibit useless message "Type q in help window to delete it".
         (set-message-functions (cons 'inhibit-message set-message-functions))
         (inhibit-message-regexps (cons "^Type " inhibit-message-regexps)))
    (with-help-window buf
      (with-current-buffer buf
        (insert (string-join (rmc--help-lines (cons prompt (cdr help)) (window-width)) "\n"))))))

;;;; The help in a card by the question

(declare-function minibuffer--delete-message-overlay "minibuffer" ())
(declare-function romacs-chrome-bottom "romacs-chrome" (&optional frame except))
(declare-function romacs-chrome-root-frame "romacs-chrome" (&optional frame))
(declare-function romacs-chrome-top "romacs-chrome" (&optional frame))
(declare-function romacs-complete--prompt-follow "romacs-complete" (buffer))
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

(defvar-local rmc--card nil
  "What this buffer's card says, (HELP KEY PAGE SAY REFUSED).
HELP is (WHOLE CHOICES . TEXT), any of them nil, WHOLE the question where
it shows cut; KEY the key that turns the pages or nil; PAGE the one shown;
REFUSED the last key, if it answers nothing.  SAY is a function that shows
the question alone with t, else with its keys, where it owns the prompt, and
returns non-nil if that changed it.")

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
                            'wrap-prefix (make-string (if text texts names) ?\s))))
            choices)))

(defun rmc--help-lines (help columns)
  "The lines of HELP, as in `rmc--card', its parts an empty line apart.
Descriptions keep to COLUMNS as in `rmc--choice-lines'."
  (pcase-let* ((`(,whole ,choices . ,text) help)
               (lines (and text (split-string (string-trim-right text) "\n"))))
    (append (and whole (append (split-string whole "\n") '(""))) (rmc--choice-lines choices columns) (and choices text '("")) lines)))

(defun rmc--card-rows (lines columns)
  "LINES as rows of at most COLUMNS."
  (mapcan (lambda (line) (romacs-layer--toast-line (romacs-layer--untab line) columns nil)) lines))

(defun rmc--card-pages (rows most)
  "ROWS in pages of at most MOST, none with an empty row at its top or end.
The last is a full one, which can begin with rows of the page before."
  (let* ((blank (lambda (row) (string-blank-p row)))
         (trim (lambda (rows) (nreverse (seq-drop-while blank (reverse (seq-drop-while blank rows))))))
         (rows (funcall trim rows)) (last (last rows most)) pages)
    (while (length> rows most)
      (push (funcall trim (take most rows)) pages)
      (setq rows (seq-drop-while blank (nthcdr most rows))))
    (nreverse (cons (if pages (funcall trim last) rows) pages))))

(defun rmc--card-tells-p (choices rows most)
  "Whether a card tells every answer, so that its question need not.
ROWS, with CHOICES among them, are then all on one page of at most MOST."
  (and choices most (not (cdr (rmc--card-pages rows most)))))

(defun rmc--card-page (rows page most key &optional refused)
  "PAGE of ROWS, all of them where MOST hold them.
Else its last row counts the pages and names KEY, which turns them, if any.
That row, or one more, says that REFUSED, a key, is no choice.  Without a
row left by MOST there is none."
  (let* ((muted (lambda (text) (propertize text 'face 'romacs-ui-muted)))
         (pages (rmc--card-pages rows most))
         (turns (cdr pages))
         (pages (if turns (rmc--card-pages rows (max 1 (1- most))) pages))
         (count (length pages)) (page (mod page count)) (shown (nth page pages))
         (foot `(,@(when turns
                     (list (concat (funcall muted (format "%d/%d" (1+ page) count))
                                   (when key
                                     (concat (funcall muted " · ") (propertize (key-description (vector key)) 'face 'romacs-popup-key)
                                             (funcall muted (if (< (1+ page) count) " next" " first")))))))
                 ,@(when refused (list (funcall muted (format "%s is not a choice" (key-description (vector refused)))))))))
    (append shown (and foot (length< shown most) (list (string-join foot (funcall muted " · ")))))))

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
A question in the prompt is alone while `rmc--card-tells-p' holds, tried
first for the room that leaves the card.  Else, with no room for a card or
on an error, it has its keys."
  (pcase-let ((`(,help ,_ ,_ ,say) (buffer-local-value 'rmc--card buffer)) (stands nil))
    (unwind-protect
        (let ((plan (progn (funcall say (and (cadr help) t)) (rmc--card-plan help))))
          (unless (rmc--card-tells-p (cadr help) (car plan) (nth 4 plan))
            (when (funcall say nil) (setq plan (rmc--card-plan help))))
          (setq stands (rmc--place-card buffer plan)))
      (unless stands (rmc--hide-card buffer)))))

(defun rmc--card-plan (help)
  "Where a card of HELP goes now: (ROWS LEFT WIDTH . PLACE).
It is at least as wide as the question.  PLACE is `rmc--card-place''s."
  (pcase-let*
      ((root (romacs-chrome-root-frame)) (cw (frame-char-width root))
       (edges (* 2 (romacs-popup--padding 'card)))
       (`(,(and question `(,left ,_ ,right ,_)) ,prompt) (rmc--boxes root))
       ;; A window's last column is its continuation glyph's.
       (columns (max 1 (1- (car (romacs-popup-room 'card)))))
       (rows (rmc--card-rows (rmc--help-lines help columns) columns))
       (room (cons (romacs-chrome-top root) (romacs-chrome-bottom root (romacs--minibuffer-host root))))
       ;; As wide on every page.
       (width (max (- right left) (+ edges (* cw (1+ (apply #'max (mapcar #'romacs-layer--toast-width rows)))))))
       (left (max 0 (min (/ (- (+ left right) width) 2) (- (max right (- (frame-native-width root) romacs-layer-margin)) width))))
       (prompt (and prompt (< left (nth 2 prompt)) (< (car prompt) (+ left width)) prompt)))
    `(,rows ,left ,width . ,(rmc--card-place question prompt room edges (frame-char-height root) (length rows)))))

(defun rmc--place-card (buffer plan)
  "Show the page of BUFFER's `rmc--card' as PLAN, a `rmc--card-plan', says.
The question is over its edge (`rmc--card-gap').  Return its frame, or nil
where there is no room."
  (pcase-let* ((`(,_ ,key ,page ,_ ,refused) (buffer-local-value 'rmc--card buffer))
               (`(,rows ,left ,width ,below ,most . ,edge) plan)
               (root (romacs-chrome-root-frame)) (cw (frame-char-width root))
               (edges (* 2 (romacs-popup--padding 'card))))
    (when most
      (with-current-buffer buffer
        (let ((inhibit-read-only t)) (erase-buffer) (insert (string-join (rmc--card-page rows page most key refused) "\n")) (goto-char (point-min))))
      ;; Rows with glyphs of another font can be taller than the frame's.
      (let ((lines (cdr (romacs-layer-text-size buffer (/ width cw) most root))))
        (prog1 (romacs-popup-show 'card buffer :columns (/ (- width edges) (float cw)) :lines lines
                                  :anchor (cons (romacs-popup-clear-drawers root left width)
                                                (if below (+ edge rmc--card-gap)
                                                  (- edge rmc--card-gap edges (* (frame-char-height root) lines)))))
          (when-let* ((asker (car (rmc--askers root)))) (raise-frame asker)))))))

(defun rmc--hide-card (buffer)
  "Show the keys of BUFFER's question with it again, and hide its card."
  (unwind-protect
      (when-let* ((card (buffer-local-value 'rmc--card buffer))) (funcall (nth 3 card) nil))
    (romacs-popup-hide buffer)))

(defun rmc--follow-question (buffer)
  "Until BUFFER is killed, move its card with the question.
Another prompt, which takes the question's place, hides it."
  (let* ((root (romacs-chrome-root-frame))
         (draw (lambda () (when (and (buffer-live-p buffer) (romacs-popup-kind-p 'card buffer)) (rmc--draw-card buffer))))
         ;; After the question's own layer has moved.
         (follow (lambda (frame) (when (eq frame root) (run-at-time 0 nil draw))))
         (hide (lambda () (rmc--hide-card buffer))))
    (add-hook 'window-size-change-functions follow)
    (add-hook 'minibuffer-setup-hook hide)
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook
                (lambda ()
                  (remove-hook 'window-size-change-functions follow)
                  (remove-hook 'minibuffer-setup-hook hide)
                  (funcall hide))
                nil t))))

(defun rmc--show-card (buffer help key say turn refused)
  "Show HELP in BUFFER's card by the question, and return its frame if it stands.
KEY turns the pages: with TURN, the one after the page that shows.  HELP,
SAY and REFUSED are as in `rmc--card'."
  (with-current-buffer buffer
    (unless rmc--card
      ;; One colour for the keys of a floater, those in a caller's text too.
      (setq-local mode-line-format nil header-line-format nil cursor-type nil truncate-lines t
                  face-remapping-alist '((help-key-binding romacs-popup-key)))
      (rmc--follow-question buffer))
    (setq rmc--card (list help key (cond ((not (romacs-popup-kind-p 'card buffer)) 0)
                                         (turn (1+ (nth 2 rmc--card)))
                                         (t (nth 2 rmc--card)))
                          say refused)))
  (rmc--draw-card buffer))

(defun rmc--help-key (choices)
  "The key that shows the help of CHOICES: `?', or `help-char' where that is
one of them, or nil where both are."
  (seq-find (lambda (key) (not (assq key choices))) (list ?? help-char)))

(defun rmc--with-help (prompt choices help-string show-help room ask)
  "Call ASK with the question in ROOM (`rmc--question') and a function that
shows the help, and remove the help after.
It is what CHOICES do, then HELP-STRING unless blank, which stands alone
where no choice has a description.  It is in a buffer of this question
alone, which SHOW-HELP names if it is a string.  On a display
with layers it is a card; else a window, which PROMPT heads.  The function
takes SAY, as in `rmc--card', whether to turn to the next page and the key
refused, if one was.  It returns non-nil where a card stands."
  (let* ((name (if (stringp show-help) show-help "*Multiple Choice Help*"))
         (text (and (stringp help-string) (not (string-blank-p help-string)) help-string))
         (question (apply #'rmc--question prompt choices room))
         (whole (and (not (rmc--says-p question prompt)) prompt))
         (help `(,whole ,(and (or (not text) (seq-some #'caddr choices)) choices) . ,text))
         buffer
         (show (lambda (say &optional turn refused)
                 (unless (buffer-live-p buffer) (setq buffer (generate-new-buffer name)))
                 (if (rmc--card-p) (rmc--show-card buffer help (rmc--help-key choices) say turn refused)
                   (rmc--show-window buffer prompt help)
                   nil))))
    (unwind-protect (funcall ask question show)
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

(defun rmc--say-in-minibuffer ()
  "A function that shows the question of one minibuffer, as in `rmc--card'.
The first call is in it.  The question's keys are hidden, never edited, so
what was typed, its undo and every position stay; their rows go to the card."
  (let (keys)
    (lambda (alone)
      (unless keys
        (when-let* ((start (text-property-any (point-min) (point-max) 'rmc-keys t)))
          (setq keys (make-overlay start (next-single-property-change start 'rmc-keys nil (point-max))))
          (overlay-put keys 'evaporate t)))
      (when (and keys (overlay-buffer keys) (not (eq alone (overlay-get keys 'invisible))))
        (overlay-put keys 'invisible alone)
        (rmc--refit-prompt (overlay-buffer keys))
        t))))

(defun rmc--read-with-help (show at-once read)
  "Call READ, which asks in the minibuffer, with keys for the help SHOW shows.
`?' and `help-char' show it and turn its pages, where READ takes neither.
AT-ONCE, it shows once the question does, for its place is by it."
  (minibuffer-with-setup-hook
      (:append (lambda ()
                 (let ((map (make-sparse-keymap)))
                   (set-keymap-parent map (current-local-map))
                   (dolist (key (list help-char ??))
                     (unless (lookup-key (current-local-map) (vector key))
                       (define-key map (vector key) (lambda () (interactive) (funcall show t)))))
                   (use-local-map map))
                 (when at-once (funcall show))))
    (funcall read)))

(defconst rmc--refusal "Invalid choice" "What a question says to a key that answers nothing.")

(defun rmc--fits-p (text columns rows)
  "Whether ROWS rows of COLUMNS hold TEXT."
  (not (length> (rmc--card-rows (split-string text "\n") columns) rows)))

(defun rmc--prompt-room ()
  "The (COLUMNS ROWS) a question in the minibuffer can have.
A card open by it is as wide, and takes none of the rows."
  (let ((root (romacs-chrome-root-frame)) (most (or max-mini-window-height 0.25)))
    (list (max 1 (1- (car (romacs-popup-room 'card))))
          (max 1 (if (integerp most) most (floor (* most (frame-native-height root)) (frame-char-height root)))))))

(defun rmc--toast-room ()
  "The (COLUMNS ROWS) a question in a toast can have."
  (list (nth 4 (romacs-layer--toast-area)) (max 1 romacs-layer-toast-lines)))

(defun rmc--item-rows (items room columns)
  "ITEMS, strings, in rows of COLUMNS, each a list, with ROOM on the first.
A row ends between two of them, and the last is alone only where the one
before it leaves no room for both.  The first row is empty without room."
  (let* ((width (lambda (items) (+ (apply #'+ (mapcar #'romacs-layer--toast-width items)) (* 3 (1- (length items))))))
         (fits (lambda (items room) (<= (funcall width items) room)))
         (rows (list nil)))
    (dolist (item items)
      (let ((row (append (car rows) (list item))))
        (if (funcall fits row (if (cdr rows) columns room)) (setcar rows row) (push (list item) rows))))
    (pcase rows
      ((and `((,last) ,before . ,_) (guard before) (guard (funcall fits (append (last before) (list last)) columns)))
       (setcar rows (append (last before) (list last)))
       (setcar (cdr rows) (butlast before))))
    (nreverse rows)))

(defun rmc--lay-out (question items columns)
  "QUESTION and then ITEMS, in rows of COLUMNS where that is non-nil.
ITEMS and what parts them have the property `rmc-keys'."
  (let* ((lines (split-string question "\n"))
         (lines (if columns (rmc--card-rows lines columns) lines))
         (rows (if columns (rmc--item-rows items (- columns (romacs-layer--toast-width (car (last lines))) 2) columns)
                 (list items)))
         (dot (propertize " · " 'face '(:inherit default :weight normal)))
         (keys (mapconcat (lambda (row) (string-join row dot)) rows "\n")))
    (concat (string-join lines "\n") (propertize (if (car rows) (concat "  " keys) keys) 'rmc-keys t))))

(defun rmc--question (prompt choices &optional columns rows)
  "PROMPT, the keys and names of CHOICES and the key of the help, if any.
In COLUMNS they are in rows (`rmc--lay-out').  Where ROWS do not hold them the
keys are all there without the names, which the help says, and where they do
not hold the keys either, PROMPT gives up its middle."
  (let* ((question (copy-sequence (string-trim-right prompt)))
         (help (rmc--help-key choices))
         (plain (lambda (text) (propertize text 'face '(:inherit default :weight normal))))
         (stay (propertize "\u00a0" 'display '(space :width 1)))
         (face (if (facep 'romacs-popup-key) 'romacs-popup-key 'help-key-binding))
         (key (lambda (choice) (propertize (key-description (vector (car choice))) 'face face)))
         (named (lambda (choice) (concat (funcall key choice) stay (funcall plain (cadr choice)))))
         (ask (lambda (question say)
                (rmc--lay-out question `(,@(mapcar say choices) ,@(and help (list (funcall named (list help "help"))))) columns))))
    (add-face-text-property 0 (length question) 'minibuffer-prompt t question)
    (let ((full (funcall ask question named)))
      (if (or (not columns) (rmc--fits-p full columns rows)) full
        (cl-loop for width downfrom (min (string-width question) (* columns rows)) to 1
                 for text = (funcall ask question key) then (funcall ask (romacs-truncate-middle question width) key)
                 until (rmc--fits-p text columns rows) finally return text)))))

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
be displayed in a card by the question, or without layers in a help
window, if the user requests more help.  The optional argument
HELP-STRING is a string with more to say.  It comes after the
descriptions; where no entry has one it is all the help, and should
say what each of the choices does.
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
      (let* ((cursor-in-echo-area t)
             ;; Do NOT use read-event here.  That function does not
             ;; consult input-decode-map (bug#75886).
             (key (romacs-key-or-latin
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
    ('edit (save-match-data
             (save-excursion
               (message "%s" (substitute-command-keys
                              "Recursive edit; type \\[exit-recursive-edit] to return to help screen"))
               (recursive-edit)))
           t)))

(defun rmc--ask-with-keys (question refused choices show help)
  "Ask QUESTION until a key of one of CHOICES is read, and return it.
SHOW shows the help, first of all with HELP (`rmc--with-help').  The
question keeps its keys meanwhile: a toast that shrank could move.  With no
card to say that a key is no choice, REFUSED is asked instead."
  (let (answer wrong asked)
    (unwind-protect
        (while (not answer)
          (let ((text (if wrong refused question)))
            ;; Asked anew, a question takes down the toast of the last one.
            (unless (equal text asked)
              (setq asked text)
              (when (fboundp 'romacs-layer-question) (romacs-layer-question text)))
            (message "%s" text)
            ;; Its toast now, not at the next wait: the card goes by it.
            ;; The echo area shows nothing while a minibuffer is active.
            (cond ((and (> (minibuffer-depth) 0) (rmc--card-p)) (romacs-layer-toast text))
                  ((fboundp 'romacs--echo-sync) (romacs--echo-sync))))
          (when help (funcall show #'ignore (eq help 'turn)))
          (setq help nil wrong nil)
          (let ((key (rmc--read-key (append choices '((??))))))
            (cond ((null key))
                  ((rmc--obey-key key))
                  ((assq key choices) (setq answer key))
                  ((memq key `(?? ,help-char)) (setq help 'turn))
                  (t (ding) (setq wrong (not (funcall show #'ignore nil key)))))))
      (when (fboundp 'romacs-layer-question) (romacs-layer-question nil)))
    answer))

(defun read-multiple-choice--short-answers (prompt choices help-string show-help)
  (let* ((dialog (use-dialog-box-p)) (room (and (not dialog) (rmc--card-p) (rmc--toast-room))))
    (rmc--with-help
     prompt choices help-string show-help room
     (lambda (question show)
       (save-window-excursion
         (save-excursion
           (assq (if dialog
                     (rmc--read-with-help (lambda (&optional turn) (funcall show #'ignore turn)) show-help
                                          (lambda () (rmc--read-dialog prompt choices)))
                   (rmc--ask-with-keys question (apply #'rmc--question (concat rmc--refusal ".  " prompt) choices room)
                                         choices show show-help))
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

(defun rmc--refuse-key (show say)
  "Show the help with SHOW, which says that the key typed is no choice.
Without a card the minibuffer does, with SAY."
  (ding)
  (unless (or (funcall show nil last-command-event) (not say))
    (minibuffer-message rmc--refusal)
    (sit-for 2)))

(defun rmc--minibuffer-map (choices show say answer)
  "The keys of a question in the minibuffer.
Those of CHOICES but \\`C-g', which quits, call ANSWER with the key.
`help-char' and `?', where they are none, call SHOW for the help's next page.
Another key is refused (`rmc--refuse-key', with SAY)."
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
                (romacs-refusing-command (lambda () (interactive) (rmc--refuse-key show say))))
    map))

(defun read-multiple-choice--from-minibuffer (prompt choices help-string show-help)
  ;; Read short answers from the minibuffer.
  (let ((this-command this-command)
        (real-this-command real-this-command)
        (enable-recursive-minibuffers t)
        (overriding-text-conversion-style nil)
        (room (and (rmc--card-p) (rmc--prompt-room)))
        answer)
    (rmc--with-help
     prompt choices help-string show-help room
     (lambda (question show)
       (when (fboundp 'set-text-conversion-style)
         (set-text-conversion-style text-conversion-style))
       (let* ((say (rmc--say-in-minibuffer))
              (show (lambda (&optional turn refused) (funcall show say turn refused)))
              (refusal (or (not room) (apply #'rmc--fits-p (format "%s  [%s]" question rmc--refusal) room)))
              (map (rmc--minibuffer-map choices show refusal (lambda (key) (setq answer key) (exit-minibuffer))))
              (read (lambda () (read-from-minibuffer (concat question " ") nil map))))
         (rmc--read-with-help show show-help read))))
    (assq answer choices)))

(provide 'rmc)

;;; rmc.el ends here
