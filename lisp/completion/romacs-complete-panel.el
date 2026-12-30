;;; romacs-complete-panel.el --- Minibuffer panel  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Portions Copyright (C) 2021-2026 Free Software Foundation, Inc.,
;; from vertico.el by Daniel Mendler, kept as the GPL requires.

;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; Keywords: convenience, files, matching, completion

;; Romacs: derived from vertico.el by Daniel Mendler
;; (https://github.com/minad/vertico), vertico commit c60d802 ("README:
;; Remove old section about Tramp"), version 2.15.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Turn the visible candidates into rows and fit the panel to the frame.  A
;; prompt without candidates measures its own text.

;;; Code:

(eval-when-compile
  (require 'cl-lib)
  (require 'subr-x))
(require 'romacs-faces)
(require 'romacs-layer)
(require 'romacs-popup)
(require 'romacs-input-core)
(require 'romacs-icons)
(require 'romacs-complete-state)
(require 'romacs-complete-mouse)
(require 'romacs-complete-preview)
(require 'romacs-key-hint)
(require 'romacs-truncate)
(require 'romacs-ui-card)

;; Romacs: one panel, as Zed's file finder shows one (its proportions:
;; about 11% down, 42% wide); the position moves it and nothing else.
(defcustom romacs-complete-position 'top
  "Where the minibuffer's panel shows, vertically.
`top': near the frame's top.  `center': centred on the frame.
`bottom': near its bottom, above the mode line of the window the
minibuffer was entered from.  `window': over the header line (else the
top line) of that window, as wide as it, so a reader that filters the
window's rows covers none of them while it offers no candidates; bind
it around such a read.  A function: over the box it returns, (LEFT TOP
WIDTH HEIGHT RADIUS [SIDE]) in the frame's pixels, as `romacs-ui-box-place'
does, the input filling that box, its text SIDE pixels in or as many as are
over it, whichever is less, and the candidates below.  The window the
minibuffer was entered from, the panel's `romacs-layer-anchor', stays the
active one.  Nil from it is as `top'.  It is called without arguments as the
panel opens, and when the frame changes size.  Set it in the minibuffer,
from its setup hook: a box is one read's, not of those entered from it.  The
panel is otherwise the same in each: centred across the frame,
`romacs-complete-center-width' of it wide, glass
\(`romacs-layer-glass'), its input on top and its candidates below.
At `top' and `center' its input stays where the tallest panel would
start, so it grows downward as candidates come and go; at `bottom' it is
as tall as what it shows, its bottom edge a line above the mode line, so
a prompt alone is one line there and the panel grows upward."
  :group 'romacs-complete
  :type '(choice (const top) (const center) (const bottom) (const window) function))

(defcustom romacs-complete-center-width 0.42
  "Width of the centred panel, as a fraction of the frame's width."
  :group 'romacs-complete
  :type 'number)

(defgroup romacs-complete-faces nil
  "Faces used by `romacs-complete-mode'."
  :group 'romacs-complete
  :group 'faces)

(defface romacs-complete-multiline '((t :inherit shadow))
  "Face used to highlight multiline replacement characters.")

(defface romacs-complete-group-title '((t :inherit shadow :slant italic))
  "Face used for the title text of the candidate group headlines.")

(defface romacs-complete-group-separator '((t :inherit romacs-complete-group-title :strike-through t))
  "Face used for the separator lines of the candidate groups.")

;; Romacs: the look of a picker's rows, after Zed's file finder (crates/picker,
;; crates/file_finder, crates/ui ListItem and HighlightedLabel at 5a5fbe79;
;; Apache-2.0 or GPL-3.0; ideas and values only, no code): the selected row a
;; subtle tinted band, rounded and inset (the host draws it from the
;; `romacs-layer-selection' parameter), matched characters in the accent
;; colour, a file's directory muted beside its name.  The row, match and
;; prompt faces are romacs-faces.el's; a theme colours them.
(defface romacs-complete-directory '((t :inherit shadow))
  "Face of the directory part of a file candidate, shown after its name;
the name keeps the default face.")

;;;; Candidate rows

(defvar-local romacs-complete-indent 0
  "In a minibuffer over a box it is given, a field, the columns its rows stand
in, for their text to start where what is typed does.")

;; Romacs: the rows shown, for the layer's size and for agents and tests.
(defvar-local romacs-complete--current-line nil
  "The row of the shown candidates the current one is on, or nil.")

(defvar-local romacs-complete--lines nil
  "The candidate rows last shown.")

(defvar-local romacs-complete--titles-above 0
  "How many lines above the first shown the group titles pushed out.")

(defun romacs-complete--affixate (cands)
  "Annotate CANDS using the table's affixes or annotations, then add icons."
  (romacs-complete--icons
   (if-let* ((aff (romacs-complete--metadata-get 'affixation-function)))
       (funcall aff cands)
     (let ((ann (romacs-complete--metadata-get 'annotation-function)))
       (cl-loop for cand in cands
                for text = (or (and ann (funcall ann cand)) "")
                for suffix = (if (or (not ann) (text-property-not-all 0 (length text) 'face nil text))
                                 text
                               (propertize text 'face 'completions-annotations))
                collect (list cand "" suffix))))))

;; Romacs: icons, before the prefix the table's affixation gives.
(defun romacs-complete--icons (rows)
  "ROWS, each (CANDIDATE PREFIX SUFFIX), with each candidate's icon before
its prefix, where its category has icons (`romacs-icons-for-completion').
While nerd-icons-completion's mode is on, that package's show instead."
  (if (or (not (romacs-icons-p 'completion)) (bound-and-true-p nerd-icons-completion-mode))
      rows
    (let ((category (romacs-complete--metadata-get 'category)))
      (mapcar (lambda (row)
                (if-let* ((icon (romacs-icons-for-completion category (car row))))
                    (list (car row) (concat icon (nth 1 row)) (nth 2 row))
                  row))
              rows))))

;; Romacs: a file candidate shown as a file finder shows it, its name
;; first and its directory muted after it.  Only the display changes: the
;; candidate itself is what RET and TAB take.
(defun romacs-complete--file-text (cand room)
  "CAND, a file name, shown as its last component (a trailing separator
kept) then its directory in `romacs-complete-directory'.  Names can differ
only at their ends, so one wider than ROOM columns is cut in its middle."
  (let ((slash (and (string-search "/" cand) (string-match-p "/[^/]+/?\\'" cand))))
    (if (not slash)
        (romacs-truncate-middle cand room)
      (let ((dir (substring cand 0 (1+ slash))))
        (add-face-text-property 0 (length dir) 'romacs-complete-directory 'append dir)
        (concat (romacs-truncate-middle (substring cand (1+ slash)) room) "  " dir)))))

(defun romacs-complete--display-string (str)
  "Return display STR without display and invisible properties."
  (if (or (text-property-not-all 0 (length str) 'display nil str)
          (text-property-not-all 0 (length str) 'invisible nil str))
      (romacs-complete--expand-display str)
    str))

(defun romacs-complete--expand-display (str)
  "Expand the display runs in STR and remove invisible text."
  (let ((end (length str)) (pos 0) chunks)
    (while (< pos end)
      (let ((nextd (next-single-property-change pos 'display str end))
            (disp (get-text-property pos 'display str)))
        (if (stringp disp)
            (let ((face (get-text-property pos 'face str)))
              (when face
                (add-face-text-property
                 0 (length disp) face t (setq disp (concat disp))))
              (setq pos nextd chunks (cons disp chunks)))
          (pcase disp (`(space :align-to . ,_) (push " " chunks)))
          (while (< pos nextd)
            (let ((nexti
                   (next-single-property-change pos 'invisible str nextd)))
              (unless (get-text-property pos 'invisible str)
                (push (substring str pos nexti) chunks))
              (setq pos nexti))))))
    (apply #'concat (nreverse chunks))))

;; Romacs: the rows are as wide as the layer's candidate window.
(defun romacs-complete--window-width ()
  "The width of the window showing the candidates, in columns of their text."
  (let ((window (frame-root-window (romacs-complete--frame))))
    (if (romacs-complete--text) (/ (window-body-width window t) (default-font-width))
      (window-width window))))

(defun romacs-complete--truncate-multiline (str max)
  "Truncate multiline STR to MAX."
  (let ((pos 0) (res ""))
    (while (and (< (length res) (* 2 max)) (string-match "\\(\\S-+\\)\\|\\s-+" str pos))
      (setq res (concat res (if (match-end 1) (match-string 0 str)
                              (if (string-search "\n" (match-string 0 str))
                                  (car romacs-complete-multiline) " ")))
            pos (match-end 0)))
    (truncate-string-to-width (string-trim res) max 0 nil (cdr romacs-complete-multiline))))

(defun romacs-complete--format-group-title (title cand)
  "Format group TITLE given the current CAND."
  ;; Copy candidate highlighting if title is a prefix of the candidate.
  (when (string-prefix-p title cand)
    (setq title (substring cand 0 (length title)))
    (romacs-complete--remove-face 0 (length title) 'completions-first-difference title))
  (setq title (substring title))
  (add-face-text-property 0 (length title) 'romacs-complete-group-title t title)
  (format (concat romacs-complete-group-format "\n") title))

(defun romacs-complete--display-count ()
  "Align the prompt with candidate names and the count with the right edge."
  (let ((ov romacs-complete--count-ov) (inhibit-field-text-motion t))
    (save-excursion
      (goto-char (point-min))
      (end-of-line)
      (move-overlay ov (point-min) (point))
      (overlay-put ov 'before-string
                   (and (romacs-icons-p 'completion) (not (bound-and-true-p nerd-icons-completion-mode))
                        (romacs-icons-for-completion (romacs-complete--metadata-get 'category) "") "  "))
      (overlay-put ov 'after-string (romacs-complete--count-suffix))
      (when (and (eq (char-after) ?\n) (>= (point) (minibuffer-prompt-end)) (overlay-get ov 'after-string))
        (romacs-complete--remove-face (point) (1+ (point)) 'romacs-complete-current)))))

(defun romacs-complete--prompt-selection ()
  "Highlight the prompt if selected, but for one in a box it was given: that
is a field, where such text would look marked."
  (let ((inhibit-modification-hooks t))
    (if (and (< romacs-complete--index 0) romacs-complete--allow-prompt (not (romacs-complete--given)))
        (add-face-text-property (minibuffer-prompt-end) (point-max) 'romacs-complete-current 'append)
      (romacs-complete--remove-face (minibuffer-prompt-end) (point-max) 'romacs-complete-current))))

(defun romacs-complete--key-mark (row width)
  "The key that takes the candidate shown as ROW, for after that, at the right
where a field has its note, or nothing if there is none or it has no room in
WIDTH columns."
  (let ((key (string-trim (substring-no-properties (romacs-key-hints '((romacs-complete-insert . ""))))))
        (unit (if (romacs-complete--text) (list (default-font-width)) 1)))
    (if (or (string-empty-p key) (> (+ (string-width row) 3 (string-width key)) width)) ""
      (romacs-ui-at-right (propertize key 'face 'shadow) unit (cons 1 unit)))))

(defun romacs-complete--offered-p ()
  "Whether a key takes the first candidate, none being selected: in a field."
  (and (< romacs-complete--index 0) (romacs-complete--given)))

(defun romacs-complete--marked-line ()
  "The row that has the bar: the current one, or the one that is offered."
  (or romacs-complete--current-line
      (and (romacs-complete--offered-p)
           (cl-position 0 romacs-complete--lines
                        :key (lambda (line) (get-text-property 0 'romacs-complete-index line))))))

(defun romacs-complete--format-candidate (cand prefix suffix index width)
  "Format CAND with PREFIX and SUFFIX at INDEX, fitting multiline text to WIDTH.
In a field it is `romacs-complete-indent' in."
  ;; A kill can have a display string on each newline.
  (when (string-search "\n" cand)
    (setq cand (romacs-complete--truncate-multiline cand width)))
  (setq cand (romacs-complete--display-string cand)
        prefix (romacs-complete--display-string (or prefix ""))
        suffix (romacs-complete--display-string (or suffix "")))
  (let ((room (max 1 (- width (if (romacs-complete--given) romacs-complete-indent 0)
                        (string-width prefix)))))
    ;; File rows share the space with attributes.  Other annotations give
    ;; way to the name and are clipped at the right edge.
    (setq cand (if (memq (romacs-complete--metadata-get 'category) '(file project-file))
                   (romacs-complete--file-text cand (max 1 (/ room 2) (- room (string-width suffix))))
                 (romacs-truncate-middle cand room))))
  (setq cand (concat prefix cand suffix))
  (when (romacs-complete--given) (setq cand (concat (make-string romacs-complete-indent ?\s) cand)))
  ;; In a field, where RET keeps what is typed, the row has the key that takes it.
  (when (and (= index (max 0 romacs-complete--index)) (romacs-complete--given))
    (setq cand (concat cand (romacs-complete--key-mark cand width))))
  (setq cand (concat cand "\n"))
  (when (or (= index romacs-complete--index) (and (= index 0) (romacs-complete--offered-p)))
    ;; On a box in a field: the ground of its text would reach over the room there.
    ;; Only a chosen one has an outline: RET takes that, and not what is offered.
    (if (romacs-complete--given)
        (setq cand (romacs-ui-block cand :id 'current :face 'romacs-complete-current :radius 7 :edge (= index romacs-complete--index)))
      (add-face-text-property 0 (length cand) 'romacs-complete-current 'append cand)))
  ;; The row a click is on (`romacs-complete-mouse-press').
  (put-text-property 0 (length cand) 'romacs-complete-index index cand)
  cand)

(defun romacs-complete--arrange-candidates ()
  "Format visible candidates, keeping the selection among group titles.
While a button is down on a row no row moves."
  (let* ((held (romacs-gesture-shows-p (list romacs-complete--candidates)))
         (index (progn (unless held (romacs-complete--compute-scroll)) romacs-complete--scroll))
         (group (and romacs-complete-group-format (romacs-complete--metadata-get 'group-function)))
         (visible (cl-loop for i from index below (min romacs-complete--total (+ index romacs-complete-count))
                           collect (romacs-complete--hilit (aref romacs-complete--candidates i))))
         (curr-line 0) title lines)
    (pcase-dolist ((and cand `(,str . ,_)) (romacs-complete--affixate visible))
      (when-let* ((new-title (and group (funcall group str nil))))
        (unless (equal title new-title)
          (setq title new-title)
          (push (romacs-complete--format-group-title title str) lines))
        (setcar cand (funcall group str 'transform)))
      (when (= index romacs-complete--index)
        (setq curr-line (length lines)))
      (push (cons index cand) lines)
      (incf index))
    (let* ((extra (max 0 (- (length lines) romacs-complete-count)))
           (middle (/ (1- romacs-complete-count) 2))
           (above (min extra (if held romacs-complete--titles-above
                               (max 0 (- curr-line middle))))))
      (setq romacs-complete--titles-above above
            lines (nthcdr above (nreverse (nthcdr (- extra above) lines)))
            romacs-complete--current-line (and (>= romacs-complete--index 0) (- curr-line above))))
    (let ((width (- (romacs-complete--window-width) (if (romacs-complete--given) 4 1))))
      (cl-loop for line on lines
               do (pcase (car line)
                    (`(,index ,cand ,prefix ,suffix)
                     (setcar line (romacs-complete--format-candidate cand prefix suffix index width))))))
    lines))

;; Romacs: the rows go into the layer's candidate buffer; vertico puts
;; them in an overlay of the minibuffer and grows its window.
(defun romacs-complete--display-candidates (lines)
  "Show LINES in the minibuffer's layer."
  (setq romacs-complete--lines lines)
  (let ((buffer (romacs-complete--candidates-buffer)) (candidates romacs-complete--candidates)
        (over (if (romacs-complete--given) (romacs-complete--over-rows (romacs-complete--frame)) 0)))
    (with-current-buffer buffer
      (setq romacs-complete--shown candidates)
      (let ((inhibit-read-only t) (inhibit-modification-hooks t))
        (erase-buffer)
        (if (= over 0) (apply #'insert lines)
          (insert (romacs-ui-block (apply #'concat lines) :id 'rows :pad (list 0 over 0 0))))
        (when lines (delete-char -1))
        (goto-char (point-min))))
    (romacs-complete--show buffer (length lines) (romacs-complete--marked-line))))

(defvar-local romacs-complete--input-hints nil
  "The reader's commands for accepting free input, for `romacs-key-hints'.")

(defun romacs-complete--no-match ()
  "A note without a candidate index, with a way out for free input."
  (let* ((label (concat (make-string romacs-complete-indent ?\s) "No match"))
         (hint (and (memq minibuffer--require-match '(nil confirm confirm-after-completion))
                    (romacs-key-hints romacs-complete--input-hints 'romacs-ui-muted
                                      (- (romacs-complete--window-width) (string-width label) 4))))
         (line (concat (propertize label 'face 'romacs-ui-muted)
                       (when (and hint (not (string-empty-p hint))) (concat "  " hint)) "\n")))
    (when-let* ((key (text-property-any 0 (length line) 'face 'help-key-binding line)))
      (put-text-property key (next-single-property-change key 'face line) 'face 'romacs-popup-key line))
    line))

(defun romacs-complete--lay-out ()
  "Show as many candidates as the panel has room for, the current one of them."
  (setq romacs-complete--current-line nil)
  (romacs-complete--display-candidates
   (let ((romacs-complete-count (romacs-complete--rows)))
     (cond ((zerop romacs-complete-count) nil)
           (romacs-complete--candidates (romacs-complete--arrange-candidates))
           ((romacs-complete--unmatched-p) (list (romacs-complete--no-match)))))))

;;;; The minibuffer's layer (Romacs)

(defvar romacs-complete--layer nil "The child frame hosting the current prompt.")

(defun romacs-complete--candidates-name (depth)
  "Return the name of the candidate buffer for minibuffer DEPTH."
  (format " *romacs-complete-%d*" (max 1 depth)))

(defun romacs-complete--text ()
  "How the text of this input, in a box it is given, differs from the frame's,
as `face-remapping-alist' has it, or nil: its candidates' does so too."
  (and (romacs-complete--given) (assq 'default face-remapping-alist)))

(defun romacs-complete--row-height (root)
  "The pixels in ROOT of a row of this input's candidates."
  (if (romacs-complete--text) (default-line-height) (frame-char-height root)))

(defun romacs-complete--candidates-buffer ()
  "The buffer showing the candidates of the current minibuffer depth."
  (let ((buffer (get-buffer-create (romacs-complete--candidates-name (minibuffer-depth))))
        (text (romacs-complete--text)))
    (with-current-buffer buffer
      (unless (equal face-remapping-alist (and text (list text)))
        (setq-local face-remapping-alist (and text (list text))))
      (use-local-map romacs-complete-mouse-map)
      (setq-local truncate-lines t mode-line-format nil header-line-format nil
                  cursor-type nil cursor-in-non-selected-windows nil
                  ;; A truncated candidate ends in the layer's one-cell `›', not `$'.
                  buffer-display-table (romacs-layer-display-table)))
    buffer))

(defun romacs-complete--host (root)
  "Give top-level ROOT its own minibuffer layer, even before its first prompt."
  (unless (or (frame-parent root) (romacs--minibuffer-host root))
    (let* ((after-make-frame-functions nil)
           (frame (make-frame `((parent-frame . ,root) (romacs-popup-kind . palette)
                                (minibuffer . ,(minibuffer-window root)) (romacs-complete-host . t)
                                (visibility . nil) (romacs-layer-interaction . focusable)
                                ,@romacs-layer-frame-parameters)))
           (window (frame-root-window frame)))
      (set-window-buffer window (romacs-complete--candidates-buffer))
      (set-window-parameter window 'no-other-window t)
      (set-window-parameter window 'no-delete-other-windows t)
      (romacs--host-minibuffer frame))))

(defun romacs-complete--frame ()
  "The selected root's minibuffer layer, styled for the current prompt."
  (setq romacs-complete--layer
        (or (romacs--minibuffer-host) (romacs-complete--host (romacs-chrome-root-frame))))
  (romacs-complete--look romacs-complete--layer)
  romacs-complete--layer)

(defun romacs-complete--panel-width (room column)
  "The panel's width for COLUMN-pixel characters, at least 60 columns
where ROOM pixels allow."
  (min room (max (* 60 column)
                 (min (- room (* 4 column))
                      (round (* romacs-complete-center-width room))))))

(defvar romacs-complete--prompt-width nil
  "The widest line of the shown prompt-only minibuffer, as painted, in
pixels; nil for a completion one (`romacs-complete--measure-prompt').")

(defvar romacs-complete--prompt-lines nil
  "Line count of the shown prompt-only minibuffer, or nil.")

(defvar romacs-complete--prompt-height nil
  "Minibuffer window pixel height last placed for a prompt-only layer, or nil.")

(defvar-local romacs-complete--given nil
  "What `romacs-complete-position', a function, returned in this minibuffer:
\(FUNCTION ROOM . PLACE), with ROOM pixels over the input in PLACE, and so
under it.")

(defun romacs-complete--given ()
  "The box `romacs-complete-position' gives the panel, or nil."
  (when (functionp romacs-complete-position)
    (unless (eq (car romacs-complete--given) romacs-complete-position)
      (let ((place (funcall romacs-complete-position)))
        ;; An input that needs a line less than it did gives it up, or it
        ;; would not fill the box.
        (when (and place resize-mini-windows) (setq-local resize-mini-windows t))
        (setq romacs-complete--given
              `(,romacs-complete-position
                ,(and place (max 0 (ceiling (- (nth 3 place) (default-font-height)) 2))) ,@place))))
    (cddr romacs-complete--given)))

(defun romacs-complete--border (frame)
  "The pixels of FRAME's border."
  (or (frame-parameter frame 'child-frame-border-width) 0))

(defun romacs-complete--air (frame rows)
  "The pixels free in FRAME, the panel, over its input and under it when it
shows ROWS: (OVER . UNDER).  They are what the border leaves of the room in a
box it is given, but all of it over rows, so that the line that parts the
input from them is where the box ends."
  (if (romacs-complete--given)
      (let* ((room (nth 1 romacs-complete--given)) (more (- room (romacs-complete--border frame))))
        (cons more (if (> rows 0) room more)))
    '(0 . 0)))

(defun romacs-complete--over-rows (frame)
  "The pixels free over the first candidate in FRAME, the panel, in a box it is
given: as many as its border has under the last."
  (if (romacs-complete--given) (romacs-complete--border frame) 0))

(defun romacs-complete--row-cut (end)
  "How many pixels under END, the bottom of a panel over a box it is given, the
line of text ends that it would cut in the window under it: 0 for none."
  (let* ((window (minibuffer-selected-window)) (y (- end (nth 1 (window-edges window nil nil t))))
         (posn (and (< 0 y (window-pixel-height window)) (posn-at-x-y 0 y window)))
         (in (cdr (posn-object-x-y posn))) (height (cdr (posn-object-width-height posn))))
    (if (and in height (null (posn-area posn)) (< 0 in height)) (- height in) 0)))

(defun romacs-complete--cut-air (frame rows height)
  "`romacs-complete--air' of FRAME with ROWS as FRAME is HEIGHT pixels, less
than it needs where its parent ends: the input is never what is cut."
  (pcase-let ((`(,over . ,under) (romacs-complete--air frame rows))
              (mini (window-pixel-height (minibuffer-window (frame-parent frame)))))
    (cons over (max 0 (min under (- height over mini))))))

(defun romacs-complete--input-height (frame rows)
  "The pixels the input takes in FRAME, the panel, when it shows ROWS."
  (pcase-let ((`(,over . ,under) (romacs-complete--air frame rows)))
    (+ over (window-pixel-height (minibuffer-window (frame-parent frame))) under)))

(defun romacs-complete--prompt-room (frame)
  "The widest FRAME's layer can be, in pixels: its root frame's text width
less the layer's borders."
  (- (frame-text-width (frame-parent frame)) (* 2 (or (frame-parameter frame 'child-frame-border-width) 0))))

(defun romacs-complete--measure-prompt (buffer column room)
  "The widest line of BUFFER's text (its prompt and input) as painted, in
pixels, COLUMN-pixel characters, at most ROOM: each line with its own
faces and display properties through `string-pixel-width', in BUFFER,
so a glyph the font draws wider than a cell and a face's height count;
its columns times COLUMN where the display cannot measure.  Only what
can matter is read, so an edit of a long input costs no more: a line is
read no further than ROOM's columns of characters, its end searched
for no further, and one longer than that counts as filling ROOM (a
small face's characters might still fit it: the layer then takes the
room rather than wrap them); no line is read once one has filled ROOM."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (let ((widest 0) (most (1+ (/ room (max 1 column)))))
        (while (and (not (eobp)) (< widest room))
          (let* ((start (point))
                 (limit (min (point-max) (+ start most)))
                 ;; The line's end, searched no further than LIMIT (past the
                 ;; prompt's field: the input is on the line too).
                 (end (if (search-forward "\n" limit t) (1- (point)) limit))
                 (cut (and (= end limit) (< limit (point-max)) (/= (char-after limit) ?\n))))
            (if cut
                (setq widest room)
              ;; The line with its faces, without the prompt's read-only and
              ;; field properties, which refuse its copy into the measuring
              ;; buffer.
              (let ((line (buffer-substring start end)))
                (remove-text-properties 0 (length line) '(read-only nil field nil front-sticky nil rear-nonsticky nil
                                                           inhibit-read-only nil cursor-intangible nil)
                                        line)
                (setq widest (max widest (or (and (fboundp 'string-pixel-width)
                                                  (ignore-errors (string-pixel-width line buffer)))
                                             (* column (string-width line))))))
              (goto-char (min (point-max) (1+ end))))))
        (min widest room)))))

(defun romacs-complete--prompt-only-p (buffer)
  "Whether BUFFER is a minibuffer with no completion of Romacs's: a
read-from-minibuffer menu (notmuch-jump, read-multiple-choice, y-or-n-p)."
  (and (buffer-live-p buffer) (not (local-variable-p 'romacs-complete--input buffer))))

(defun romacs-complete--prompt-clear-metrics ()
  "Forget where the last prompt was given a place, and a prompt-only one's size."
  (setq romacs-complete--given nil
        romacs-complete--prompt-width nil
        romacs-complete--prompt-lines nil
        romacs-complete--prompt-height nil))

(defun romacs-complete--prompt-record (frame buffer &optional resize)
  "Record prompt metrics for BUFFER in FRAME and return whether they changed.
With RESIZE, let the visible minibuffer wrap before recording its height."
  (let* ((root (frame-parent frame))
         (width (and buffer
                     (romacs-complete--measure-prompt
                      buffer (frame-char-width root) (romacs-complete--prompt-room frame))))
         (lines (and buffer (with-current-buffer buffer (count-lines (point-min) (point-max)))))
         (resized (and resize (frame-visible-p frame) (romacs--resize-mini-window)))
         (height (and buffer (window-pixel-height (minibuffer-window root))))
         (changed (or resized
                      (not (equal width romacs-complete--prompt-width))
                      (not (equal lines romacs-complete--prompt-lines))
                      (not (equal height romacs-complete--prompt-height)))))
    (setq romacs-complete--prompt-width width
          romacs-complete--prompt-lines lines
          romacs-complete--prompt-height height)
    changed))

(defun romacs-complete--refit-panel (panel rows)
  "Place PANEL for ROWS candidates, refitting if the minibuffer height changes."
  (romacs-complete--place panel rows)
  (when (romacs--resize-mini-window)
    (romacs-complete--place panel rows)))

(defun romacs-complete--mode-line-top (root)
  "The top of the mode line of the window the minibuffer was entered
from, or the ROOT window a layer it was in is anchored to, in ROOT's
native pixels, or where the native window clips that; or where a layer
anchored at ROOT's bottom ends without one (`romacs-chrome-bottom', the panel
itself excepted)."
  (let ((window (romacs-layer-anchored-window (minibuffer-selected-window) root)))
    (if window (nth 3 (romacs-chrome-window-edges window romacs-complete--layer))
      (romacs-chrome-bottom root romacs-complete--layer))))

(defun romacs-complete--panel-top (root ch borders text-height)
  "Outer top in ROOT with CH-pixel lines and BORDERS pixels around the text.
Only `bottom' follows TEXT-HEIGHT.  Centre the tallest panel with one
input line so wrapping takes room from below without moving the prompt."
  (let ((height (frame-text-height root)) (inset (frame-internal-border-width root)))
    (pcase romacs-complete-position
      ('center
       (let ((lines (min (1+ romacs-complete-count) (/ (- height borders) ch))))
         (+ inset (/ (- height borders (* lines ch)) 2))))
      ('bottom (- (romacs-complete--mode-line-top root) ch borders text-height))
      ;; Below the top row's pane headers (`romacs-chrome-top') by a line.
      (_
       ;; Reserve up to three input lines on very short frames.
       (let* ((native (frame-native-height root))
              (limit (cond ((not resize-mini-windows) ch)
                           ((integerp max-mini-window-height) (* ch max-mini-window-height))
                           (t (ceiling (* native (or max-mini-window-height 0.25)))))))
         (min (- native borders (min (* 3 ch) (max ch limit)))
              (max (+ (romacs-chrome-top root) ch) (+ inset (max (* 2 ch) (round (* 0.11 height)))))))))))

(defun romacs-complete--below (frame root)
  "The pixels in ROOT for the text of FRAME, the panel, under the top of the
box it is given: in the window that is in, whose last one is its outline."
  (- (min (romacs-chrome-bottom root frame) (1- (romacs-complete--mode-line-top root))) (nth 1 (romacs-complete--given)) (* 2 (romacs-complete--border frame))))

(defun romacs-complete--room (frame root ch)
  "Text height available to FRAME in ROOT with CH-pixel rows."
  (let ((borders (* 2 (romacs-complete--border frame))))
    (cond
     ((romacs-complete--given) (romacs-complete--below frame root))
     ((eq romacs-complete-position 'bottom) (romacs-complete--panel-top root ch borders 0))
     ;; Over a low window the panel can move up to keep the rows in sight.
     ((eq romacs-complete-position 'window) (- (frame-native-height root) borders))
     (t (- (frame-native-height root) borders (max 0 (romacs-complete--panel-top root ch borders 0)))))))

(defun romacs-complete--rows ()
  "Whole rows left below the input at the panel's intended position."
  (if-let* ((frame (or (romacs--minibuffer-host) romacs-complete--layer))
            ((frame-live-p frame)) (root (frame-parent frame)))
      (progn
        (romacs-complete--look frame)
        (let* ((ch (romacs-complete--row-height root))
               (room (- (romacs-complete--room frame root ch)
                        (romacs-complete--input-height frame 1) (romacs-complete--over-rows frame))))
          (max 0 (min romacs-complete-count (/ room ch)))))
    romacs-complete-count))

(defun romacs-complete--window-placement (frame rows)
  "FRAME's (LEFT TOP WIDTH HEIGHT) for `window' with ROWS candidate rows, or
nil: its input over the header line of the root window the minibuffer was
entered from, or a layer it was in is anchored to: that of its pane where
one line has both, else its top line.  Its bottom is on that line's, and it
is as wide as the window; the candidates are below."
  (let* ((root (frame-parent frame)) (window (romacs-layer-anchored-window (minibuffer-selected-window) root)))
    (when window
      (pcase-let* ((border (or (frame-parameter frame 'child-frame-border-width) 0))
                   (`(,left ,top . ,_) (window-edges window nil nil t))
                   (tab (window-tab-line-height window)) (header (window-header-line-height window))
                   (line (if (= tab header 0) (frame-char-height root) (+ tab header)))
                   (mini (window-pixel-height (minibuffer-window root))))
        (list left
              (- (+ top line) mini (* 2 border))
              (max (frame-char-width root) (- (window-pixel-width window) (* 2 border)))
              (+ (* rows (frame-char-height root)) mini))))))

(defun romacs-complete--given-placement (frame rows)
  "FRAME's (LEFT TOP WIDTH HEIGHT) with ROWS candidate rows over the box
`romacs-complete--given', or nil without one: as high as that at least, ending
under a line of text it would cut, and cut where the frame ends, so its input
is always there."
  (pcase (romacs-complete--given)
    (`(,left ,top ,width ,height . ,_)
     (let* ((root (frame-parent frame)) (borders (* 2 (romacs-complete--border frame)))
            (tall (max (- height borders)
                       (+ (* rows (romacs-complete--row-height root)) (romacs-complete--input-height frame rows)
                          (if (> rows 0) (romacs-complete--over-rows frame) 0)))))
       (list left top (- width borders)
             (min (+ tall (if (> rows 0) (romacs-complete--row-cut (+ top tall borders)) 0))
                  (romacs-complete--below frame root)))))))

(defun romacs-complete--placement (frame rows)
  "Where FRAME goes with ROWS candidate rows below the minibuffer
window: (LEFT TOP WIDTH HEIGHT) in pixels, the outer position in the
root frame and the text size.  Centre the tallest panel that fits so
its input stays put.  At `bottom' grow upward from the mode line."
  (let* ((root (frame-parent frame))
         (border (or (frame-parameter frame 'child-frame-border-width) 0))
         (ch (frame-char-height root)) (cw (frame-char-width root))
         (mini (window-pixel-height (minibuffer-window root)))
         (room (- (frame-text-width root) (* 2 border)))
         (normal (romacs-complete--panel-width room cw))
         ;; A prompt with no candidates under it (read-from-minibuffer's
         ;; menus: notmuch-jump, read-multiple-choice, a long y-or-n-p) was
         ;; laid out for a minibuffer as wide as the frame, as GNU's is: the
         ;; layer widens to its widest line, two columns spare (the
         ;; continuation glyph's and the cursor's), up to the room.
         (prompt (and (= rows 0) romacs-complete--prompt-width))
         (width (if (and prompt (> (+ prompt (* 2 cw)) normal)) (min room (+ prompt (* 2 cw))) normal))
         (height (+ (* rows ch) mini)))
    ;; Centred on the frame: child frames are placed from its native
    ;; origin, outside the internal border round the windows.
    (list (/ (- (frame-native-width root) width (* 2 border)) 2)
          (max 0 (romacs-complete--panel-top root ch (* 2 border) height))
          width height)))

(defvar romacs-complete--looks nil
  "The frame, glass setting and given box the layer's look was last made for.")

(defun romacs-complete--look (frame)
  "Make FRAME glass (`romacs-layer-glass'), else the plain square border,
when the setting changed.  Over a box it is given it has that one's look with
either, as round, with the same room around a line, and an edge in the accent:
glass is then its ground, a floating input's, which parts it from the cards
under it, and its shadow.  It is anchored to the window it was
entered from, which so stays the active one."
  (let* ((given (romacs-complete--given))
         (room (and given (nth 1 romacs-complete--given)))
         (room (and given (min room (or (nth 5 given) room))))
         (anchor (and given (minibuffer-selected-window)))
         (look (list frame romacs-layer-glass room (nth 4 given) anchor)))
    (unless (equal look romacs-complete--looks)
      (setq romacs-complete--looks look)
      (modify-frame-parameters
       frame `((romacs-layer-shadow . ,(and romacs-layer-glass t)) (romacs-layer-anchor . ,anchor)
               ,@(assq-delete-all 'romacs-layer-shadow
                                  (romacs-layer-glass-parameters (or given romacs-layer-glass)
                                                                 (cond ((not romacs-layer-glass) 'default) (given 'romacs-input-surface))
                                                                 room (nth 4 given)))
               ,@(romacs-layer-rim-parameters (and given 'romacs-layer-glow)))))))

(defun romacs-complete--fit (placement border frame-width frame-height)
  "PLACEMENT, (LEFT TOP WIDTH HEIGHT) with BORDER round it, moved and cut
to lie inside a FRAME-WIDTH by FRAME-HEIGHT parent: a child frame out
of its parent is not drawn."
  (pcase-let* ((`(,left ,top ,width ,height) placement)
               (width (max 1 (min width (- frame-width (* 2 border)))))
               (height (max 1 (min height (- frame-height (* 2 border))))))
    (list (max 0 (min left (- frame-width width (* 2 border))))
          (max 0 (min top (- frame-height height (* 2 border))))
          width height)))

(defun romacs-complete--ground (left width rows)
  "What the panel hides of the page round it as it shows ROWS, WIDTH pixels wide
from LEFT: a `romacs-layer-ground', or nil.  Beside a box it is given that is
nearly as wide as its window, only parts of what is in the lines there would
show, of a mark or a selected row."
  (when-let* (((romacs-complete--given)) ((> rows 0)) (window (minibuffer-selected-window)))
    (pcase-let* ((`(,start ,_ ,end ,_) (window-edges window t nil t)) (near (* 3 (window-font-width window)))
                 (sides (mapcar (lambda (room) (if (<= 0 room near) room 0)) (list (- left start) (- end left width)))))
      (unless (equal sides '(0 0)) (cons 0 sides)))))

(defun romacs-complete--place (frame rows)
  "Move and size FRAME for ROWS candidate rows (`romacs-complete--placement')."
  (pcase-let* ((root (frame-parent frame))
               (border (or (frame-parameter frame 'child-frame-border-width) 0))
               (`(,left ,top ,width ,height)
                (romacs-complete--fit
                 (or (romacs-complete--given-placement frame rows)
                     (and (eq romacs-complete-position 'window) (romacs-complete--window-placement frame rows))
                     (romacs-complete--placement frame rows))
                 border (frame-native-width root) (frame-native-height root)))
               (room (and (romacs-complete--given) (romacs-complete--cut-air frame rows height))))
    (unless (equal (frame-parameter frame 'romacs-input-room) room)
      (set-frame-parameter frame 'romacs-input-room room))
    (setq left (romacs-popup-clear-drawers root left (+ width (* 2 border))))
    (unless (equal (frame-position frame) (cons left top))
      (set-frame-position frame left top))
    (unless (and (= (frame-text-width frame) width) (= (frame-text-height frame) height))
      (set-frame-size frame width height t)
      (when romacs-complete--count-ov (romacs-complete--display-count)))
    (let ((ground (romacs-complete--ground left (+ width (* 2 border)) rows)))
      (unless (equal (frame-parameter frame 'romacs-layer-ground) ground)
        (set-frame-parameter frame 'romacs-layer-ground ground)))))

(defun romacs-complete--show (buffer rows &optional selection)
  "Show the minibuffer's layer with BUFFER's ROWS candidate rows, SELECTION
the current one's, running `romacs-floater-show-functions' when shown anew."
  (let* ((frame (romacs-complete--frame))
         (window (frame-root-window frame)))
    (unless (eq (frame-parameter frame 'romacs-layer-selection) selection)
      (set-frame-parameter frame 'romacs-layer-selection selection))
    (unless (eq (window-buffer window) buffer) (set-window-buffer window buffer))
    (romacs-complete--refit-panel frame rows)
    (set-window-start window (with-current-buffer buffer (point-min)))
    (unless (frame-visible-p frame)
      (make-frame-visible frame)
      ;; There may be no room beside a drawer on a narrow frame.
      (raise-frame frame)
      (run-hook-with-args 'romacs-floater-show-functions frame 'palette))))

(defun romacs-complete--preview-resize (&optional frame)
  "Refit the active prompt panel and any file preview.
FRAME, by default the selected one, had a window change size or move."
  (when-let* ((panel romacs-complete--layer)
              ((frame-live-p panel))
              ((frame-visible-p panel))
              ((eq (or frame (selected-frame)) (frame-parent panel)))
              (mini (active-minibuffer-window)))
    (with-current-buffer (window-buffer mini)
      (when (functionp romacs-complete-position)
        (setq romacs-complete--given nil)
        (romacs-complete--look panel))
      (cond
       ((romacs-complete--prompt-only-p (current-buffer))
        (when (or (eq romacs-complete-position 'bottom)
                  romacs-complete--prompt-width)
          (romacs-complete--prompt-record panel (current-buffer))
          (romacs-complete--refit-panel panel 0)
          (setq romacs-complete--prompt-height
                (window-pixel-height (minibuffer-window frame)))))
       (t
        ;; The rows are cut to its width, and to what its input leaves them.
        (romacs-complete--refit-panel panel (min (length romacs-complete--lines) (romacs-complete--rows)))
        (romacs-complete--lay-out)
        (when romacs-complete--file-preview
          (romacs-complete--preview panel)))))))

(provide 'romacs-complete-panel)
;;; romacs-complete-panel.el ends here
