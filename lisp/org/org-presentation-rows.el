;;; org-presentation-rows.el --- Agenda entries as one-line rows  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Each entry of an agenda in one line that fits its window: when it is, a
;; mark for its state, its heading, and at the right edge what else there is
;; to know.  The text and its properties stay as Org made them, for its
;; commands and any other Lisp: a row is overlays over the prefix, over the
;; heading and over what follows it, put there as the line shows.  So a
;; change of Org's to a line has it drawn again, and a new width costs what
;; is in sight.  A line in a prefix format of the user's own is left alone.

;;; Code:

(require 'jit-lock)
(require 'romacs-list-select)
(require 'romacs-truncate)
(require 'romacs-ui-card)
(require 'romacs-fit)
(require 'org-agenda)
(require 'org-presentation-agenda)

(defface org-presentation-rows-heading '((t :inherit default :weight normal :underline nil))
  "The heading of an open entry: when it is says how late it is."
  :group 'org-faces)

(defcustom org-presentation-rows-glyphs
  '(("NEXT" "●" romacs-ui-accent) ("WAITING" "◐" org-presentation-agenda-secondary)
    (open "○" org-presentation-rows-heading) (done "✓" romacs-ui-success) (event "◇" org-presentation-agenda-secondary))
  "The mark of each state in an agenda's rows, as (STATE GLYPH FACE).
STATE is a keyword, `open' or `done' for the keywords not listed, or
`event' for an entry that has none.  A keyword's face in
`org-todo-keyword-faces' goes before FACE."
  :type '(repeat (list (choice (string :tag "Keyword") (const open) (const done) (const event)) string face))
  :initialize #'custom-initialize-default
  :set #'org-display--set
  :group 'org-agenda)

;;;; What an entry says

(defun org-presentation-rows--parse (text entry)
  "Where the heading is in TEXT, and what is around it, as a plist.
ENTRY is the properties Org gave the line: a keyword, a priority or a tag that
is not one of the entry's own is a word of the heading.  That is \(START . END)
in TEXT, :heading, and what an indented view has before it are :dots."
  (let* ((case-fold-search nil) (own (plist-get entry 'tags)) (sexp (equal (plist-get entry 'type) "sexp"))
         (end (string-match "[ \t]*\\'" text)) tags state priority
         (dots (if (get-text-property 0 'org-agenda-dots text)
                   (or (next-single-property-change 0 'org-agenda-dots text) (length text))
                 0))
         (start dots))
    ;; With t Org took the tags off the line, and what looks like some is a word.
    (when (and (not (eq org-agenda-remove-tags t)) (string-match "[ \t]+:\\([[:alnum:]_@#%:]+\\):[ \t]*\\'" text))
      (let ((from (match-beginning 0)) (said (split-string (match-string-no-properties 1 text) ":" t)))
        (when (cl-subsetp said own :test #'equal) (setq tags said end from))))
    (unless sexp
      (when-let* ((regexp (plist-get entry 'org-todo-regexp))
                  ((eql start (string-match (concat regexp "\\(?:[ \t]+\\|\\'\\)") text start))))
        (setq state (match-string-no-properties 1 text) start (match-end 0)))
      (when-let* (((eql start (string-match (format "\\[#\\(%s\\)\\][ \t]*" org-priority-value-regexp) text start)))
                  (value (match-string-no-properties 1 text)) (next (match-end 0))
                  ((<= (plist-get entry 'org-priority-highest) (org-priority-to-value value) (plist-get entry 'org-priority-lowest))))
        (setq priority value start next)))
    (list :dots dots :state state :priority priority :heading (cons start (max start end))
          :tags (if (eq org-agenda-show-inherited-tags 'always) tags
                  (seq-remove (lambda (tag) (get-text-property 0 'inherited (car (member tag own)))) tags)))))

(defun org-presentation-rows--days (days)
  "DAYS, a number in digits, in three columns, or as good as."
  (let ((days (string-to-number days)))
    (cond ((< days 100) (format "%dd" days))
          ((< days 300) (format "%dmo" (/ days 30)))
          (t (format "%dy" (round days 365))))))

(defun org-presentation-rows--leader (extra)
  "EXTRA, what Org has before a planned entry, in short.
It is nil for words other than Org's own, which a row does not say."
  (cond ((member extra '("" "Scheduled: ")) "")
        ((equal extra "Deadline:  ") "due")
        ((string-match "\\`In +\\([0-9]+\\) d\\.: \\'" extra) (concat "in " (org-presentation-rows--days (match-string 1 extra))))
        ((string-match "\\` *\\([0-9]+\\) d\\. ago: \\'" extra) (concat (org-presentation-rows--days (match-string 1 extra)) " late"))
        ((string-match "\\`Sched\\. *\\([0-9]+\\)x: \\'" extra) (concat (org-presentation-rows--days (match-string 1 extra)) " ago"))))

(defconst org-presentation-rows--times
  (let ((time "[ \t]*\\(\\+?[0-9]+:[0-9]+\\(?:[ap]m\\)?\\)")) (concat "\\`" time "\\(?:-" time "\\)?"))
  "A start, and an end if there is one, in an entry's `time'.")

(defun org-presentation-rows--when (entry &optional done)
  "When ENTRY, a line's properties, is, as (WHEN DUE END NOTE), each a text or nil.
DUE is what WHEN, its time, has no room for, and NOTE how long was clocked, or
which day of a range it is.  Nothing is due any more once it is DONE.  All is
nil for words of the user's own before a planned entry."
  (let* ((extra (or (plist-get entry 'extra) "")) (time (or (plist-get entry 'time) ""))
         (timed (string-match org-presentation-rows--times time))
         (start (and timed (match-string 1 time))) (end (and timed (match-string 2 time)))
         (planned (string-match-p "deadline\\|scheduled" (plist-get entry 'type)))
         (leader (if planned (org-presentation-rows--leader extra) ""))
         (leader (if (and done (equal leader "due")) "" leader))
         (extra (if (member (plist-get entry 'type) '("timestamp" "block")) (replace-regexp-in-string "\\`\\[" "inactive " extra) extra))
         (words (unless planned (split-string extra "[ ()]+\\|:[ ]+\\|:\\'" t))))
    (when leader
      (list (or start leader) (and start (not (equal leader "")) leader)
            (and end (concat "to " end)) (and words (string-join words " "))))))

(defun org-presentation-rows--done-p (state not-done)
  "Whether STATE is a keyword, and none of NOT-DONE, its file's regexp of those.
Without that regexp none is known to be done."
  (let ((case-fold-search nil))
    (and state not-done (not (string-match-p (concat "\\`" not-done "\\'") state)))))

(defun org-presentation-rows--urgent-p (entry done)
  "Whether ENTRY, DONE or not, is a deadline that presses today: tomorrow's,
or an earlier one."
  (and (not done) (equal (plist-get entry 'day) (org-today)) (string-suffix-p "deadline" (plist-get entry 'type))
       (<= (- (or (plist-get entry 'ts-date) most-positive-fixnum) (plist-get entry 'day)) 1)))

;;;; How a row looks

(defvar org-presentation-rows--scale 1 "How many columns of the frame one of the text is, larger with `text-scale-set'.")

(defun org-presentation-rows--space (columns &optional right)
  "A blank's `display' up to COLUMNS from the left, or from the RIGHT."
  (let ((at (* org-presentation-rows--scale columns)))
    `(space :align-to ,(if right `(- right ,at) at))))

(defconst org-presentation-rows--when-width 8 "The columns up to the end of the first one.")

(defun org-presentation-rows--column (dated)
  "The column of the marks in a view whose entries have a day if DATED."
  (if dated (+ org-presentation-rows--when-width 2) 1))

(defun org-presentation-rows--mark (state done)
  "The mark of STATE, a keyword of an entry that is DONE or not, or nil."
  (pcase-let ((`(,_ ,glyph ,face) (or (assoc state org-presentation-rows-glyphs)
                                      (assq (cond ((null state) 'event) (done 'done) (t 'open)) org-presentation-rows-glyphs))))
    (propertize (or glyph " ") 'help-echo state
                'face (if (assoc state org-todo-keyword-faces) (org-get-todo-face state) face))))

(defun org-presentation-rows--lead (when mark column)
  "What a row has before its heading, which is three columns after MARK's COLUMN:
a list of `display' values, one after the other.  WHEN is a text, or nil in a
view without days.
The first two are for the characters a bulk mark goes over: a blank of the
text, for point to be at, and nothing."
  `(nil "" ,@(when when
               (list (org-presentation-rows--space (max 1 (- org-presentation-rows--when-width (length when)))) when))
        ;; A glyph may be drawn wider than its column.
        ,(org-presentation-rows--space column) ,mark ,(org-presentation-rows--space (+ column 3))))

(defun org-presentation-rows--priority (priority highest)
  "PRIORITY's words, in the accent if it is HIGHEST or in the user's own face."
  (let ((value (org-priority-to-value priority)))
    (propertize (concat "#" priority) 'face
                (cond ((assoc value org-priority-faces) (org-get-priority-face value))
                      ((eql value highest) 'org-presentation-items-priority)
                      (t 'org-presentation-agenda-secondary)))))

(defun org-presentation-rows--edge (parts file width file-width &optional room)
  "The right edge of a row in WIDTH columns, nil for none.
PARTS are a priority, that it is due, notes and tags, those there are, in ROOM
columns or a third of the row.  FILE has a column of FILE-WIDTH in a wide
window, and is not said in a narrower one.  In a narrow pane the heading needs
the room, and only the first two parts stay."
  (let* ((quiet (lambda (text) (propertize text 'face 'org-presentation-agenda-secondary)))
         (said (romacs-truncate (string-join (delq nil (if (< width 50) (take 2 parts) parts)) (funcall quiet "  "))
                                (or room (/ width 3)))))
    (cond ((>= width 100) (concat said (propertize "  " 'display (org-presentation-rows--space (1+ file-width) t))
                                 (funcall quiet (romacs-truncate (or file "") file-width ?\s))))
          ((not (string-empty-p said)) said))))

(defun org-presentation-rows--tail (kept edge)
  "What is drawn after a row's heading: KEPT, the end of that, then EDGE."
  (concat kept (when edge (propertize " " 'display (org-presentation-rows--space (1+ (string-width edge)) t))) edge))

;;;; Drawing one

(defvar-local org-presentation-rows--file-width nil "The columns of the file in this agenda's rows.")

(defun org-presentation-rows--over (beg end &rest properties)
  "Draw BEG to END with PROPERTIES.  What Org puts there itself, a mark, a
clock or a column, goes before."
  (when (< beg end)
    (let ((overlay (make-overlay beg end nil t)))
      (overlay-put overlay 'org-presentation-row t)
      (overlay-put overlay 'evaporate t)
      (overlay-put overlay 'priority -60)
      (cl-loop for (key value) on properties by #'cddr do (overlay-put overlay key value)))))

(defun org-presentation-rows--under (at)
  "The face of Org's overlay over all of the line at AT, or nil."
  (seq-some (lambda (overlay) (car (memq (overlay-get overlay 'face) '(org-agenda-dimmed-todo-face org-agenda-clocking))))
            (overlays-at at)))

(defun org-presentation-rows--dress (string under)
  "STRING in the face of a heading, and in UNDER, that of Org's over the line."
  (let ((string (copy-sequence string)))
    (when under (add-face-text-property 0 (length string) under (eq under 'org-agenda-clocking) string))
    (add-face-text-property 0 (length string) 'org-presentation-rows-heading t string)
    string))

(defun org-presentation-rows--instead (beg end string)
  "Draw STRING where the text from BEG to END is.
A `display' string aligns nothing, one before the text does, but has the
text's own face and no overlay's: STRING says those itself."
  (org-presentation-rows--over beg end 'display "" 'before-string
                               (org-presentation-rows--dress string (org-presentation-rows--under beg))))

(defun org-presentation-rows--begin (end lead)
  "Draw LEAD, as `org-presentation-rows--lead' has it, over point's line up to END.
Each piece takes one character, and the last what is left."
  (let* ((at (pos-bol)) (under (org-presentation-rows--under at)) (face (delq nil (list under 'org-presentation-rows-heading))))
    ;; In a narrow pane Org puts a new date over the first character too.
    (when (get-text-property at 'display) (setq lead (cons " " (cdr lead))))
    (while lead
      (let ((next (if (cdr lead) (min end (1+ at)) end)) (piece (pop lead)))
        (when piece
          (org-presentation-rows--over
           at next 'face face 'display (if (stringp piece) (org-presentation-rows--dress piece under) piece)))
        (setq at next)))))

(defun org-presentation-rows--cut (beg end room)
  "Where the text shown from BEG to END passes ROOM columns, or nil.
Not after a blank, which would part an ellipsis from its word."
  (let ((from beg) cut)
    (while (and (not cut) (< beg end))
      (let ((next (next-single-char-property-change beg 'invisible nil end)))
        (unless (invisible-p beg)
          (let ((text (buffer-substring beg next)))
            (if-let* ((at (romacs--string-cut text room))) (setq cut (+ beg at))
              (cl-decf room (string-width text)))))
        (setq beg next)))
    (when cut
      (save-excursion (goto-char cut) (skip-chars-backward " \t" from) (point)))))

(defun org-presentation-rows--shown (beg end)
  "The text shown from BEG to END, faces and all."
  (let (texts)
    (while (< beg end)
      (let ((next (next-single-char-property-change beg 'invisible nil end)))
        (unless (invisible-p beg) (push (buffer-substring beg next) texts))
        (setq beg next)))
    (string-join (nreverse texts))))

(defun org-presentation-rows--colour (beg end face)
  "Draw the heading from BEG to END in FACE, but links in their own."
  (while (< beg end)
    (let ((next (next-single-property-change beg 'htmlize-link nil end)))
      (unless (get-text-property beg 'htmlize-link) (org-presentation-rows--over beg next 'face face))
      (setq beg next))))

(defun org-presentation-rows--stamp (beg end)
  "Where Org put an entry's new date over its line's text, BEG to END, or nil."
  (when-let* (((< beg end)) (display (get-text-property (1- end) 'display)) ((stringp display)) ((string-match-p " => " display)))
    (or (previous-single-property-change end 'display nil beg) beg)))

(defun org-presentation-rows--put (beg end lead edge face room)
  "Draw point's line as LEAD, its text from BEG to END in ROOM columns, and EDGE.
The text is in FACE, unless that is nil.  What is left after it is not shown."
  (let* ((cut (and (org-presentation-rows--cut beg end room) (org-presentation-rows--cut beg end (1- room))))
         (eol (pos-eol)) (stamp (org-presentation-rows--stamp beg eol))
         ;; An edge needs a character to be drawn over: the last if no more follow.
         (from (cond (cut) ((< end eol) end) ((= beg eol) (1- eol))
                     (edge (org-presentation-rows--cut beg end (1- (string-width (org-presentation-rows--shown beg end)))))))
         ;; What a new date is over is to be seen as well.
         (from (if (and stamp from) (min stamp from) (or stamp from)))
         (kept (when (and from (< beg eol)) (concat (org-presentation-rows--shown from (or cut (max from end))) (and cut "…"))))
         (own (or (null face) (and from (get-text-property from 'htmlize-link)))))
    (when kept (remove-text-properties 0 (length kept) '(display nil) kept))
    (org-presentation-rows--begin (if (= beg eol) (1- beg) beg) lead)
    (when face (org-presentation-rows--colour beg (or from end) face))
    (when from
      (org-presentation-rows--instead from eol (org-presentation-rows--tail (if (or own (null kept)) kept (propertize kept 'face face)) edge)))))

(defun org-presentation-rows--parts (entry facts when)
  "What ENTRY, its FACTS and WHEN it is have for the right edge, before the file."
  (let ((quiet (lambda (text) (and text (propertize text 'face 'org-presentation-agenda-secondary))))
        (priority (plist-get facts :priority)) (tags (plist-get facts :tags)))
    (cons (and priority (org-presentation-rows--priority priority (plist-get entry 'org-priority-highest)))
          (mapcar quiet (append (cdr when) (list (and tags (string-join tags " "))))))))

(defun org-presentation-rows--moved (eol room)
  "The new date Org put over the end of the line at EOL, in ROOM columns, or nil."
  (when (org-presentation-rows--stamp (pos-bol) eol)
    (romacs-truncate (string-trim (replace-regexp-in-string "[[<]\\([0-9][^]>]*\\)[]>]" "\\1" (get-text-property (1- eol) 'display)))
                     (max 12 room))))

(defun org-presentation-rows--draw-entry (beg width)
  "Draw the entry on point's line, whose heading is from BEG, in WIDTH columns.
A line that a row could not say stays as Org made it."
  (let* ((entry (text-properties-at (pos-bol))) (eol (pos-eol)) (dated (eq (plist-get entry 'org-agenda-type) 'agenda))
         (txt (or (plist-get entry 'txt) "")) (habit (plist-get entry 'org-habit-p))
         ;; Org writes a habit's graph over its line's text.
         (facts (org-presentation-rows--parse (if habit txt (buffer-substring beg eol)) entry))
         (state (plist-get facts :state)) (done (org-presentation-rows--done-p state (plist-get entry 'org-not-done-regexp)))
         (when (org-presentation-rows--when entry done)))
    (when (and when (equal state (plist-get (org-presentation-rows--parse txt entry) :state)))
      (let* ((face (if done 'org-presentation-agenda-secondary 'org-presentation-rows-heading))
             (column (+ (org-presentation-rows--column dated) (plist-get facts :dots)))
             (urgent (if (org-presentation-rows--urgent-p entry done) 'org-presentation-agenda-imminent 'org-presentation-agenda-secondary))
             (lead (org-presentation-rows--lead (and dated (propertize (car when) 'face urgent))
                                                (org-presentation-rows--mark state done) column))
             (parts (org-presentation-rows--parts entry facts when)) (moved (org-presentation-rows--moved eol (- width column 17)))
             (place (and habit (not moved) (org-presentation-rows--graph beg eol)
                         (org-presentation-rows--graph-place width column)))
             (edge (or moved
                       (org-presentation-rows--edge (if (or (null place) (cddr place)) parts (butlast parts)) (plist-get entry 'org-category)
                                                    width org-presentation-rows--file-width (cadr place))
                       ;; Org's face over the line goes to the end of the row.
                       (and (org-presentation-rows--under (pos-bol)) "")))
             (room (max 1 (- width column 3 (if edge (+ 2 (string-width edge)) 0)))))
        (pcase-let ((`(,start . ,end) (plist-get facts :heading)))
          (if habit
              (org-presentation-rows--put-habit beg (org-link-display-format (substring-no-properties txt start end)) lead edge face
                                                (if place (- width column 5 (car place)) room) (car place))
            (org-presentation-rows--put (+ beg start) (+ beg end) lead edge face room)))))))

;;;; A habit, whose graph Org writes over its line's text

(defvar org-habit-preceding-days)
(defvar org-habit-following-days)

(defun org-presentation-rows--graph (beg end)
  "The graph Org wrote over the line of a habit somewhere from BEG to END, or nil."
  (when-let* ((at (text-property-any beg end 'org-habit-p nil))
              (to (or (next-single-property-change at 'org-habit-p nil end) end)))
    ;; Blanks fill a line too short to have it at its column.
    (buffer-substring (max at (- to 1 org-habit-preceding-days org-habit-following-days)) to)))

(defvar-local org-presentation-rows--habit-widths nil
  "The columns this agenda's habits need after a graph, with tags and without.")

(defun org-presentation-rows--measure-habits ()
  "What the habits of this agenda need, for `org-presentation-rows--habit-widths'."
  (let ((at (point-min)) (most 0) (bare 0))
    (cl-flet ((wider (columns parts) (max columns (string-width (string-join (remq nil parts) "  ")))))
      (while (setq at (text-property-not-all at (point-max) 'org-habit-p nil))
        (let* ((entry (text-properties-at at)) (facts (org-presentation-rows--parse (or (plist-get entry 'txt) "") entry))
               (parts (org-presentation-rows--parts entry facts (org-presentation-rows--when entry))))
          (setq most (wider most parts) bare (wider bare (butlast parts))
                at (next-single-property-change at 'org-habit-p nil (point-max))))))
    (cons most bare)))

(defun org-presentation-rows--graph-place (width column)
  "Where in WIDTH columns the graphs start, all in one column, as (AT ROOM . TAGS).
AT is in columns from the right, and ROOM what comes after a graph has, but for
the file's column.  TAGS is nil if that is too little for tags.  It is all nil
where a heading, after a mark at COLUMN, would have fewer than 12 columns."
  (pcase-let* ((`(,most . ,bare) org-presentation-rows--habit-widths) (file org-presentation-rows--file-width)
               (at (+ 2 org-habit-preceding-days org-habit-following-days (if (>= width 100) (+ 2 file) 0))))
    (cl-flet ((place (room tags)
                (let ((at (+ at (if (> room 0) (+ 2 room) 0))))
                  (when (>= (- width column 17 at) 0) `(,at ,room . ,tags)))))
      (or (place (max bare (min (/ width 6) most)) t)
          (place bare nil)))))

(defun org-presentation-rows--put-habit (beg heading lead edge face room at)
  "Draw point's line, a habit's whose text is from BEG, as LEAD, HEADING and EDGE.
HEADING, in FACE, has ROOM columns.  The graph is AT columns from the right,
or left out if that is nil."
  (let ((graph (when at (concat (propertize " " 'display (org-presentation-rows--space at t))
                                (org-presentation-rows--graph beg (pos-eol))))))
    (org-presentation-rows--begin beg lead)
    (org-presentation-rows--instead
     beg (pos-eol) (concat (propertize (romacs-truncate heading room) 'face face) graph (org-presentation-rows--tail nil edge)))))

;;;; The other lines

(defun org-presentation-rows--draw-day ()
  "Draw the date on point's line shorter, and off the entries over it.
A date in a format of the user's own stays."
  (let* ((at (pos-bol)) (day (get-text-property at 'day)) (date (calendar-gregorian-from-absolute day)))
    (when (equal (buffer-substring-no-properties at (pos-eol)) (org-agenda-format-date-aligned date))
      (org-presentation-rows--over
       at (pos-eol) 'display
       (concat (format "%s %d %s" (calendar-day-name date) (cadr date) (calendar-month-name (car date)))
               ;; Half a year off, the year is not plain any more.
               (when (> (abs (- day (org-today))) 182) (format " %d" (nth 2 date)))
               ;; A taller blank keeps the day off the entries over it.
               (when (get-text-property (max (point-min) (- at 2)) 'day) (propertize " " 'face '(:height 1.4))))))))

(defun org-presentation-rows--draw-hour (beg face width)
  "Draw the hour of the time grid on point's line, whose text is from BEG, in FACE."
  (let ((time (string-trim (get-text-property (pos-bol) 'time) nil "[^0-9apm]+")) (column (org-presentation-rows--column t)))
    (org-presentation-rows--put
     beg (pos-eol) (org-presentation-rows--lead (propertize time 'face face) "" column) nil nil (max 1 (- width column 3)))))

;;;; Drawing them as they show

(defvar org-presentation-rows--formats nil "What `org-presentation-rows--format' compiled, by view.")

(defun org-presentation-rows--format (view)
  "Org's own prefix format for VIEW, compiled as in an entry's `format'."
  (with-memoization (alist-get view org-presentation-rows--formats)
    (let (org-prefix-has-time org-prefix-has-tag org-prefix-category-length org-prefix-category-max-length
          org-prefix-has-effort org-prefix-has-breadcrumbs org-prefix-format-compiled
          (org-agenda-buffer nil) (org-agenda-prefix-format (org-presentation-default-prefix view)))
      (org-compile-prefix-format view))))

(defun org-presentation-rows--draw-line (width)
  "Draw point's line in WIDTH columns, if it is one to draw."
  (let* ((at (pos-bol)) (eol (pos-eol)) (beg (or (text-property-any at eol 'org-heading t) eol))
         (format (get-text-property at 'format)) (face (get-text-property (max at (min (+ at 2) (1- eol))) 'face)))
    (when (and format (not org-agenda-columns-active)
               (equal format (org-presentation-rows--format (get-text-property at 'org-agenda-type))))
      (cond ((get-text-property at 'org-agenda-date-header) (org-presentation-rows--draw-day))
            ((get-text-property at 'type) (org-presentation-rows--draw-entry beg width))
            ((memq face '(org-time-grid org-agenda-current-time)) (org-presentation-rows--draw-hour beg face width))))))

(defun org-presentation-rows--draw (start end)
  "Draw the lines from START to END as they show, for `jit-lock-mode'."
  (save-excursion
    (save-match-data
      (goto-char start)
      (forward-line 0)
      (let ((width (romacs-fit-columns))
            (org-presentation-rows--scale (if (= (romacs-ui-zoom) 0) 1 (/ (default-font-width) (float (frame-char-width))))))
        (while (< (point) end)
          (remove-overlays (point) (pos-eol) 'org-presentation-row t)
          (org-presentation-rows--draw-line width)
          (forward-line 1))))))

(defun org-presentation-rows--measure ()
  "The columns the longest file of this agenda needs in a row."
  (let ((at (point-min)) (widest 0))
    (while at
      (setq widest (max widest (string-width (or (get-text-property at 'org-category) "")))
            at (next-single-property-change at 'org-category)))
    (min widest 18)))

(defun org-presentation-rows--all-p ()
  "Whether no entry of this agenda has a prefix format of the user's own."
  (let ((at (point-min)) (all t))
    (while (and at all)
      (let ((format (get-text-property at 'format)))
        (setq all (or (null format) (equal format (org-presentation-rows--format (get-text-property at 'org-agenda-type))))
              at (next-single-property-change at 'format))))
    all))

(defun org-presentation-rows--at-point ()
  "What names the entry on the line at point, or nil: where it is, as an
entry can be listed twice."
  (and (get-text-property (point) 'format) (get-text-property (point) 'type) (point)))

(defun org-presentation-rows--refresh (enable)
  "Have this agenda's accessible lines drawn as rows as they show if ENABLE,
or show them as Org made them.  Org asks for a line again once it changed it."
  (if (not (and enable org-presentation-rows (org-presentation-standard-p))) (org-presentation-rows--remove)
    (unless (and (buffer-narrowed-p) org-presentation-rows--file-width)
      (setq org-presentation-rows--file-width (org-presentation-rows--measure)
            org-presentation-rows--habit-widths (org-presentation-rows--measure-habits))
      ;; Rows fit, but are measured before they are drawn.
      (when (org-presentation-rows--all-p) (setq-local truncate-lines t))
      (romacs-list-select-lines #'org-presentation-rows--at-point)
      (romacs-fit-watch (lambda (_) (jit-lock-refontify)))
      (add-hook 'change-major-mode-hook #'org-presentation-rows--remove nil t)
      (jit-lock-register #'org-presentation-rows--draw))
    (romacs-fit-draw #'ignore)
    (jit-lock-refontify (point-min) (point-max))))

(defun org-presentation-rows--remove ()
  "Show this agenda as Org made it."
  (when org-presentation-rows--file-width
    (setq org-presentation-rows--file-width nil)
    (jit-lock-unregister #'org-presentation-rows--draw)
    (remove-hook 'change-major-mode-hook #'org-presentation-rows--remove t)
    (romacs-fit-watch nil)
    (romacs-list-select-setup nil)
    (if org-startup-truncated (setq truncate-lines t) (kill-local-variable 'truncate-lines))
    (save-restriction
      (widen)
      (remove-overlays nil nil 'org-presentation-row t)
      (with-silent-modifications (remove-text-properties (point-min) (point-max) '(fontified nil))))))

(add-hook 'org-display-agenda-functions #'org-presentation-rows--refresh t)

(provide 'org-presentation-rows)
;;; org-presentation-rows.el ends here
