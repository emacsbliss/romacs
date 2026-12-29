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
(require 'vc-fit)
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

(defun org-presentation-rows--parse (text keywords)
  "What TEXT, an entry's from its heading on, says, as a plist.
KEYWORDS are the states there are.  Its :heading is (START . END) in TEXT,
and :tags are its own, not those it inherits, which Org puts before \"::\"."
  (let* ((case-fold-search nil)
         (tags (and (string-match "[ \t]+:\\([[:alnum:]_@#%:]+\\):[ \t]*\\'" text) (match-string 1 text)))
         (end (if tags (match-beginning 0) (string-match "[ \t]*\\'" text)))
         (start 0) indent state priority)
    ;; Dots before a keyword are the depth of an indented tags view's match.
    (when (and (string-match "\\`\\(\\.*\\)\\([^ \t]+\\)[ \t]*" text) (member (match-string 2 text) keywords))
      (setq indent (- (match-end 1) (match-beginning 1)) state (match-string 2 text) start (match-end 0)))
    (when (eql start (string-match "\\[#\\([A-Z0-9]+\\)\\][ \t]*" text start))
      (setq priority (match-string 1 text) start (match-end 0)))
    (list :indent (or indent 0) :state state :priority priority :heading (cons start (max start end))
          :tags (and tags (split-string (if (string-match "::\\|:\\'" tags) (substring tags (match-end 0)) tags) ":" t)))))

(defun org-presentation-rows--days (days)
  "DAYS in three columns, or as good as."
  (cond ((< days 100) (format "%dd" days))
        ((< days 300) (format "%dmo" (/ days 30)))
        (t (format "%dy" (round days 365)))))

(defconst org-presentation-rows--times "\\`[ \t]*\\(\\+?[0-9]+:[0-9]+\\(?:[ap]m\\)?\\)\\(?:-\\(\\+?[0-9]+:[0-9]+\\(?:[ap]m\\)?\\)\\)?"
  "A start, and an end if there is one, in an entry's `time'.")

(defun org-presentation-rows--when (entry today)
  "When ENTRY, a line's properties, is, as (TEXT . FACE).
It is seen from TODAY, a day number."
  (let* ((time (or (plist-get entry 'time) "")) (type (or (plist-get entry 'type) ""))
         (day (plist-get entry 'day)) (date (plist-get entry 'ts-date)) (here (and day (= day today)))
         (days (if (and here (numberp date)) (- date day) 0))
         (deadline (string-suffix-p "deadline" type)))
    (cons (cond ((string-match org-presentation-rows--times time) (match-string 1 time))
                ((and deadline (> days 0)) (concat "in " (org-presentation-rows--days days)))
                ((and deadline (< days 0)) (concat (org-presentation-rows--days (- days)) " late"))
                (deadline "due")
                ((and (equal type "past-scheduled") (< days 0)) (concat (org-presentation-rows--days (- days)) " ago"))
                (t ""))
          (if (and deadline here (<= days 1)) 'org-presentation-agenda-imminent 'org-presentation-agenda-secondary))))

(defun org-presentation-rows--note (entry)
  "What else ENTRY's prefix says, or nil: when it ends, how long was clocked,
or which day of a range it is."
  (let ((time (or (plist-get entry 'time) "")) (type (or (plist-get entry 'type) "")))
    (cond ((string-match-p "deadline\\|scheduled" type) nil)
          ((and (not (equal type "clock")) (string-match org-presentation-rows--times time) (match-string 2 time))
           (concat "to " (match-string 2 time)))
          (t (let ((words (split-string (or (plist-get entry 'extra) "") "[ ()]+\\|:[ ]+\\|:\\'" t)))
               (and words (string-join words " ")))))))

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
a list of `display' values, one after the other.  WHEN is as
`org-presentation-rows--when' has it, or nil in a view without days.
The first two are for the characters a bulk mark goes over: a blank of the
text, for point to be at, and nothing."
  `(nil "" ,@(when when
               (list (org-presentation-rows--space (max 1 (- org-presentation-rows--when-width (length (car when)))))
                     (propertize (car when) 'face (cdr when))))
        ;; A glyph may be drawn wider than its column.
        ,(org-presentation-rows--space column) ,mark ,(org-presentation-rows--space (+ column 3))))

(defun org-presentation-rows--priority (priority highest)
  "PRIORITY's words, in the accent if it is HIGHEST or in the user's own face."
  (let ((value (org-priority-to-value priority)))
    (propertize (concat "#" priority) 'face
                (cond ((assoc value org-priority-faces) (org-get-priority-face value))
                      ((eql value highest) 'org-presentation-items-priority)
                      (t 'org-presentation-agenda-secondary)))))

(defun org-presentation-rows--edge (parts file width file-width)
  "The right edge of a row in WIDTH columns, nil for none.
PARTS are a priority, a note and tags, those there are.  FILE has a column of
FILE-WIDTH in a wide window, and where there is nothing else is said in a
narrower one.  In a narrow pane the heading needs the room, and only the
priority stays."
  (let* ((quiet (lambda (text) (propertize text 'face 'org-presentation-agenda-secondary)))
         (file (or file ""))
         (said (romacs-truncate (string-join (delq nil (if (< width 50) (list (car parts)) parts)) (funcall quiet "  "))
                                (/ width 3))))
    (cond ((>= width 100) (concat said (propertize "  " 'display (org-presentation-rows--space (1+ file-width) t))
                                 (funcall quiet (romacs-truncate file file-width ?\s))))
          ((not (string-empty-p said)) said)
          ((and (>= width 60) (not (string-empty-p file))) (funcall quiet (romacs-truncate file 12))))))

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

(defun org-presentation-rows--instead (beg end string)
  "Draw STRING where the text from BEG to END is.
A `display' string aligns nothing, one before the text does, but has the
text's own face and no overlay's: STRING says those itself."
  (let ((string (copy-sequence string)) (under (org-presentation-rows--under beg)))
    (when under (add-face-text-property 0 (length string) under (eq under 'org-agenda-clocking) string))
    (add-face-text-property 0 (length string) 'org-presentation-rows-heading t string)
    (org-presentation-rows--over beg end 'display "" 'before-string string)))

(defun org-presentation-rows--begin (end lead)
  "Draw LEAD, as `org-presentation-rows--lead' has it, over point's line up to END.
Each piece takes one character, and the last what is left."
  (let ((at (pos-bol)))
    (while lead
      (let ((next (if (cdr lead) (min end (1+ at)) end)))
        (when-let* ((piece (pop lead))) (org-presentation-rows--over at next 'display piece 'face 'org-presentation-rows-heading))
        (setq at next)))))

(defun org-presentation-rows--cut (beg end room)
  "Where the text shown from BEG to END passes ROOM columns, or nil."
  (let (cut)
    (while (and (not cut) (< beg end))
      (let ((next (next-single-char-property-change beg 'invisible nil end)))
        (unless (invisible-p beg)
          (let ((text (buffer-substring beg next)))
            (if-let* ((at (romacs--string-cut text room))) (setq cut (+ beg at))
              (cl-decf room (string-width text)))))
        (setq beg next)))
    cut))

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

(defun org-presentation-rows--put (beg end lead edge face room)
  "Draw point's line as LEAD, its text from BEG to END in ROOM columns, and EDGE.
The text is in FACE, unless that is nil.  What is left after it is not shown."
  (let* ((cut (and (org-presentation-rows--cut beg end room) (org-presentation-rows--cut beg end (1- room))))
         (eol (pos-eol))
         ;; An edge needs a character to be drawn over: the last if no more follow.
         (from (cond (cut) ((< end eol) end) ((= beg eol) (1- eol))
                     (edge (org-presentation-rows--cut beg end (1- (string-width (org-presentation-rows--shown beg end)))))))
         (kept (cond (cut "…") ((and from (< from end) (< beg eol)) (org-presentation-rows--shown from end))))
         (own (or (null face) (and from (get-text-property from 'htmlize-link))))
         (tail (org-presentation-rows--tail (if (or own (null kept)) kept (propertize kept 'face face)) edge)))
    (org-presentation-rows--begin (if (= beg eol) (1- beg) beg) lead)
    (when face (org-presentation-rows--colour beg (or from end) face))
    (when from (org-presentation-rows--instead from eol tail))))

(defun org-presentation-rows--stamp (beg end)
  "Where Org put an entry's new date over the end of its line, BEG to END, or nil."
  (when-let* (((< beg end)) ((stringp (get-text-property (1- end) 'display))))
    (previous-single-property-change end 'display nil beg)))

(defun org-presentation-rows--parts (entry facts)
  "What ENTRY and its FACTS have for the right edge, before the file."
  (let ((quiet (lambda (text) (propertize text 'face 'org-presentation-agenda-secondary)))
        (priority (plist-get facts :priority)) (note (org-presentation-rows--note entry)) (tags (plist-get facts :tags)))
    (list (and priority (org-presentation-rows--priority priority (plist-get entry 'org-priority-highest)))
          (and note (funcall quiet note))
          (and tags (funcall quiet (string-join tags " "))))))

(defun org-presentation-rows--draw-entry (beg today width)
  "Draw the entry on point's line, whose heading is from BEG, on the day TODAY."
  (let* ((entry (text-properties-at (pos-bol))) (eol (pos-eol)) (dated (eq (plist-get entry 'org-agenda-type) 'agenda))
         (facts (org-presentation-rows--parse (buffer-substring-no-properties beg eol) org-todo-keywords-for-agenda))
         (state (or (plist-get facts :state)
                    (and (equal org-agenda-todo-keyword-format "") (plist-get entry 'todo-state))))
         (done (and (member state org-done-keywords-for-agenda) t))
         (face (if done 'org-presentation-agenda-secondary 'org-presentation-rows-heading))
         (column (+ (org-presentation-rows--column dated) (plist-get facts :indent)))
         (lead (org-presentation-rows--lead (and dated (org-presentation-rows--when entry today))
                                            (org-presentation-rows--mark state done) column))
         (start (+ beg (car (plist-get facts :heading)))) (stamp (org-presentation-rows--stamp start eol))
         (edge (if stamp (string-trim (get-text-property (1- eol) 'display))
                 (org-presentation-rows--edge (org-presentation-rows--parts entry facts) (plist-get entry 'org-category)
                                              width org-presentation-rows--file-width)))
         (room (- width column 3 (if edge (+ 2 (string-width edge)) 0))))
    (if (plist-get entry 'org-habit-p)
        (org-presentation-rows--put-habit start lead edge face room)
      (org-presentation-rows--put start (min (+ beg (cdr (plist-get facts :heading))) (or stamp eol)) lead edge face (max 1 room)))))

;;;; A habit, whose graph Org writes over its line's text

(defvar org-habit-preceding-days)
(defvar org-habit-following-days)

(defun org-presentation-rows--graph (beg end)
  "The graph Org wrote over the line of a habit somewhere from BEG to END, or nil."
  (when-let* ((at (text-property-any beg end 'org-habit-p nil))
              (to (or (next-single-property-change at 'org-habit-p nil end) end)))
    ;; Blanks fill a line too short to have it at its column.
    (buffer-substring (max at (- to 1 org-habit-preceding-days org-habit-following-days)) to)))

(defun org-presentation-rows--put-habit (beg lead edge face room)
  "Draw point's line, a habit's whose heading is from BEG, as LEAD, that, its
graph and EDGE.  The heading, in FACE, has ROOM columns with the graph, which
is left out where too few would be left."
  (let* ((text (or (get-text-property (pos-bol) 'txt) ""))
         (span (plist-get (org-presentation-rows--parse text org-todo-keywords-for-agenda) :heading))
         (graph (org-presentation-rows--graph beg (pos-eol)))
         (left (- room (if graph (+ 2 (string-width graph)) 0))))
    (when (< left 12) (setq graph nil left (max 1 room)))
    (org-presentation-rows--begin beg lead)
    (org-presentation-rows--instead
     beg (pos-eol)
     (concat (propertize (romacs-truncate (substring-no-properties text (car span) (cdr span)) left) 'face face)
             (org-presentation-rows--tail
              nil (concat graph (unless (string-prefix-p " " (or edge " ")) "  ") edge))))))

;;;; The other lines

(defun org-presentation-rows--draw-day ()
  "Draw the date on point's line shorter, and off the entries over it.
A date in a format of the user's own stays."
  (when (eq org-agenda-format-date 'org-agenda-format-date-aligned)
    (let* ((at (pos-bol)) (day (get-text-property at 'day)) (date (calendar-gregorian-from-absolute day)))
      (org-presentation-rows--over
       at (pos-eol) 'display
       (concat (format "%s %d %s" (calendar-day-name date) (cadr date) (calendar-month-name (car date)))
               ;; Half a year off, the year is not plain any more.
               (when (> (abs (- day (org-today))) 182) (format " %d" (nth 2 date)))
               ;; A taller blank keeps the day off the entries over it.
               (when (get-text-property (max (point-min) (- at 2)) 'day) (propertize " " 'face '(:height 1.4))))))))

(defun org-presentation-rows--draw-hour (beg width)
  "Draw the hour of the time grid on point's line, whose text is from BEG."
  (let ((time (string-trim (get-text-property (pos-bol) 'time) nil "[^0-9apm]+")) (column (org-presentation-rows--column t)))
    (org-presentation-rows--put
     beg (pos-eol) (org-presentation-rows--lead (cons time (get-text-property beg 'face)) "" column)
     nil nil (- width column 3))))

;;;; Drawing them as they show

(defvar org-presentation-rows--formats nil "What `org-presentation-rows--format' compiled, by view.")

(defun org-presentation-rows--format (view)
  "Org's own prefix format for VIEW, compiled as in an entry's `format'."
  (with-memoization (alist-get view org-presentation-rows--formats)
    (let (org-prefix-has-time org-prefix-has-tag org-prefix-category-length org-prefix-category-max-length
          org-prefix-has-effort org-prefix-has-breadcrumbs org-prefix-format-compiled
          (org-agenda-buffer nil) (org-agenda-prefix-format (org-presentation-default-prefix view)))
      (org-compile-prefix-format view))))

(defun org-presentation-rows--draw-line (today width)
  "Draw point's line, on the day TODAY, in WIDTH columns, if it is one to draw."
  (let* ((at (pos-bol)) (beg (or (text-property-any at (pos-eol) 'org-heading t) (pos-eol)))
         (format (get-text-property at 'format)) (face (and (< beg (pos-eol)) (get-text-property beg 'face))))
    (cond (org-agenda-columns-active)
          ((and (get-text-property at 'org-agenda-date-header) (get-text-property at 'day)) (org-presentation-rows--draw-day))
          ((or (null format) (not (equal format (org-presentation-rows--format (get-text-property at 'org-agenda-type))))))
          ((memq face '(org-time-grid org-agenda-current-time)) (org-presentation-rows--draw-hour beg width))
          (t (org-presentation-rows--draw-entry beg today width)))))

(defun org-presentation-rows--draw (start end)
  "Draw the lines from START to END as they show, for `jit-lock-mode'."
  (save-excursion
    (save-match-data
      (goto-char start)
      (forward-line 0)
      (let ((today (org-today)) (width (vc-fit-columns))
            (org-presentation-rows--scale (if (= (romacs-ui-zoom) 0) 1 (/ (default-font-width) (float (frame-char-width))))))
        (while (< (point) end)
          (remove-overlays (point) (pos-eol) 'org-presentation-row t)
          (org-presentation-rows--draw-line today width)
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
  (if (not (and enable org-presentation-rows)) (org-presentation-rows--remove)
    (unless (buffer-narrowed-p)
      (setq org-presentation-rows--file-width (org-presentation-rows--measure))
      ;; Rows fit, but are measured before they are drawn.
      (when (org-presentation-rows--all-p) (setq-local truncate-lines t))
      (romacs-list-select-lines #'org-presentation-rows--at-point)
      (vc-fit-watch (lambda (_) (jit-lock-refontify)))
      (jit-lock-register #'org-presentation-rows--draw))
    (vc-fit-draw #'ignore)
    (jit-lock-refontify (point-min) (point-max))))

(defun org-presentation-rows--remove ()
  "Show this agenda as Org made it."
  (when org-presentation-rows--file-width
    (setq org-presentation-rows--file-width nil)
    (jit-lock-unregister #'org-presentation-rows--draw)
    (vc-fit-watch nil)
    (romacs-list-select-setup nil)
    (if org-startup-truncated (setq truncate-lines t) (kill-local-variable 'truncate-lines))
    (save-restriction
      (widen)
      (remove-overlays nil nil 'org-presentation-row t)
      (with-silent-modifications (remove-text-properties (point-min) (point-max) '(fontified nil))))))

(add-hook 'org-display-agenda-functions #'org-presentation-rows--refresh t)

(provide 'org-presentation-rows)
;;; org-presentation-rows.el ends here
