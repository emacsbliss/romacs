;;; vc-log-track.el --- Visible ancestry in the commit list  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'vc-log-lanes)
(require 'romacs-list-rows)
(require 'romacs-theme)
(require 'romacs-icons-roles)

(defface vc-log-graph-commit '((t :inherit bold))
  "A commit's mark in a log's graph.")

(defface vc-log-graph-lane-1 '((t :inherit romacs-icons-cyan)) "First log lane.")
(defface vc-log-graph-lane-2 '((t :inherit romacs-icons-magenta)) "Second log lane.")
(defface vc-log-graph-lane-3 '((t :inherit romacs-icons-green)) "Third log lane.")
(defface vc-log-graph-lane-4 '((t :inherit romacs-icons-yellow)) "Fourth log lane.")
(defface vc-log-graph-lane-5 '((t :inherit romacs-icons-blue)) "Fifth log lane.")
(defface vc-log-graph-lane-6 '((t :inherit romacs-icons-orange)) "Sixth log lane.")

(defconst vc-log-graph--lanes
  [vc-log-graph-lane-1 vc-log-graph-lane-2 vc-log-graph-lane-3
   vc-log-graph-lane-4 vc-log-graph-lane-5 vc-log-graph-lane-6])

(defconst vc-log-track--palette
  [romacs-icons-cyan romacs-icons-magenta romacs-icons-green
   romacs-icons-yellow romacs-icons-blue romacs-icons-orange])

(defvar vc-log-track--bright vc-log-track--palette)

(defun vc-log-track--order (tones)
  "Indices into TONES, skipping neighbours that look alike, including at the wrap."
  (let* ((n (length tones)) (order (make-vector n 0)))
    (cl-loop for i from 1 below n
             for last = (aref order (1- i))
             do (aset order i
                      (or (cl-loop for step from 1 to n
                                   for j = (% (+ last step) n)
                                   for tone = (aref tones j)
                                   unless (or (romacs-color-alike-p tone (aref tones last))
                                              (and (= i (1- n)) (romacs-color-alike-p tone (aref tones 0))))
                                   return j)
                          i)))
    order))

(defun vc-log-track--colours (&rest _)
  "Keep inactive lines quieter than the selected path across theme changes."
  (when-let* ((bg (romacs-color-hex (face-background 'default nil t))))
    (let* ((tones (cl-map 'vector
                          (lambda (face)
                            (let ((fg (or (romacs-color-hex (face-foreground face nil t)) bg)))
                              (romacs-color-floor (romacs-color-mix fg bg 0.3) bg 3.0)))
                          vc-log-track--palette))
           (order (vc-log-track--order tones)))
      (setq vc-log-track--bright (cl-map 'vector (lambda (i) (aref vc-log-track--palette i)) order))
      (dotimes (i (length order))
        (set-face-foreground (aref vc-log-graph--lanes i) (aref tones (aref order i)))))))

(add-hook 'enable-theme-functions #'vc-log-track--colours)
(add-hook 'disable-theme-functions #'vc-log-track--colours)
(vc-log-track--colours)

(defun vc-log-graph--lane (index)
  "The hue of the lane at INDEX."
  (aref vc-log-graph--lanes (% index (length vc-log-graph--lanes))))

(defun vc-log-graph--node (graph)
  "The lane that owns the commit in GRAPH."
  (if (= (length graph) 1) 0
    (cl-position-if (lambda (mask) (/= 0 (logand mask 48))) graph)))

(defconst vc-log-graph--strokes
  [" " "╵" "╷" "│" "╴" "╯" "╮" "┤" "╶" "╰" "╭" "├" "─" "┴" "┬" "┼"]
  "Box drawing strokes indexed by the four edges of a lane.")

(defconst vc-log-track--pairs
  [0 5 4 6 2 10 8 12 1 9 7 11 3 14 13 15]
  "Kitty branch node pairs indexed by up, down, left and right bits.")

(defun vc-log-graph--glyph (mask)
  "One cell of the graph for MASK from `vc-log-lanes-step'."
  (let ((edges (logand mask 15))
        (merge (/= 0 (logand mask 32)))
        (node (/= 0 (logand mask 48))))
    (cond ((= mask 64) (vc-log-track--gap))
          (romacs-icons-ascii
           (cond (merge "o") (node "*") ((= edges 0) " ") ((<= edges 3) "|")
                 ((zerop (logand edges 3)) "-") (t "+")))
          ((= mask 140) "\uF60E")
          ((memq mask '(80 81 96 97))
           (string (+ #xf60f (if merge 1 0) (* 2 edges))))
          (node (string (+ #xf5ee (* 2 (aref vc-log-track--pairs edges)) (if merge 1 0))))
          (t (aref vc-log-graph--strokes edges)))))

(defun vc-log-track--gap ()
  "The sign for hidden lanes or a skipped parent."
  (if romacs-icons-ascii "." "┊"))

(defun vc-log-track--copy (text)
  "Leave ordinary nodes and ref names in copied TEXT."
  (replace-regexp-in-string
   "[\uE000-\uF8FF\U000F0000-\U0010FFFD]"
   (lambda (glyph)
     (let ((ch (aref glyph 0)))
       (cond ((<= #xf5ee ch #xf60d) (if (zerop (% ch 2)) "*" "o"))
             ((= ch #xf60e) "─")
             ((<= #xf60f ch #xf612) (if (zerop (% ch 2)) "o" "*"))
             (t " "))))
   (substring-no-properties text) t t))

(defun vc-log-track--ink (mask i node columns lane first)
  "Face of projected cell I with MASK.  Light LANE up to FIRST."
  (let* ((slot (if columns (nth i columns) i))
         (to (or first lane))
         (owner (if (or (memq mask '(12 140)) (/= 0 (logand mask 48))) node slot)))
    (cond
     ((= mask 64) 'vc-log-graph-hint)
     ((and lane slot (<= (min lane to) slot (max lane to))
           (not (and (= lane to) (memq mask '(12 140)))))
      (aref vc-log-track--bright (% lane (length vc-log-track--bright))))
     ((/= 0 (logand mask 48)) (list (vc-log-graph--lane owner) 'vc-log-graph-commit))
     (t (vc-log-graph--lane owner)))))

(defun vc-log-graph--graph (graph width &optional columns lane first)
  "Draw GRAPH in WIDTH columns.  COLUMNS projects lanes for one window."
  (let* ((node (vc-log-graph--node graph))
         (slots (or columns (and (> (length graph) width) (number-sequence 0 (- width 2)))))
         (cells (if slots (vc-log-lanes-project graph slots) graph))
         (gap (/= 0 (logand 64 (aref graph node))))
         (end (length cells)) pieces)
    (dotimes (i end)
      (let ((mask (aref cells i)))
        (push (propertize (vc-log-graph--glyph mask) 'face
                          (vc-log-track--ink mask i node slots lane first)) pieces)))
    (when (and gap (< end width))
      (push (propertize (vc-log-track--gap) 'face 'vc-log-graph-hint) pieces)
      (cl-incf end))
    (concat (apply #'concat (nreverse pieces)) (make-string (- width end) ?\s))))

(defvar-local vc-log-track-caps nil "Lanes and last child indices for excluded parents.")
(defvar-local vc-log-track-sparse nil "Whether the backend omits commits.")
(defvar-local vc-log-track--moving nil "Window using the feed projection during rapid motion.")
(defvar-local vc-log-track--shown nil "One (WINDOW (CHOICE VIEW SLOTS) . STRIPS) per window displaying the log.")

(defun vc-log-track-width (width)
  "Lane columns in a subject cell of WIDTH."
  (if width (max 2 (min 12 (/ width 9))) 12))

(defun vc-log-track--sparse (previous record next)
  "Draw only proven edges among consecutive visible records."
  (let ((parents (plist-get record :parents)))
    (+ (if (cdr parents) 32 16)
       (if (member (plist-get record :id) (plist-get previous :parents)) 1 0)
       (cond ((null parents) 0) ((member (plist-get next :id) parents) 2) (t 64)))))

(defun vc-log-track--sparse-cell (mask)
  "One node with its parent edge in two columns, including the gutter."
  (concat (vc-log-graph--glyph mask) (if (and romacs-icons-ascii (>= mask 64)) "." " ")))

(defun vc-log-track--record ()
  "The log record on the present line."
  (when-let* ((row (get-text-property (pos-bol) 'romacs-list-row)))
    (aref row 6)))

(defun vc-log-track--strip (start text window)
  "Show TEXT across the graph at START in WINDOW, preserving copy text."
  (let ((strip (make-overlay start (+ start (length text)))))
    (overlay-put strip 'window window)
    (overlay-put strip 'display text)
    (push strip (cddr (assq window vc-log-track--shown)))))

(defun vc-log-track--rows (start count)
  "Collect COUNT rows at START.  Leave point at the next row for sparse links."
  (goto-char start)
  (let (rows)
    (dotimes (_ count)
      (when-let* ((row (get-text-property (point) 'romacs-list-row))
                  (graph (plist-get (aref row 6) :graph)))
        (push (list (point) row (vc-log-lanes-cap graph vc-log-track-caps (aref row 5))) rows))
      (forward-line 1))
    (nreverse rows)))

(defun vc-log-track--columns (rows chosen width previous)
  "Fit the chosen commit's branch when ROWS exceed WIDTH."
  (when (seq-some (lambda (item) (> (length (nth 2 item)) width)) rows)
    (let ((item (assq chosen rows)))
      (vc-log-lanes-columns (mapcar #'caddr rows) width
                            (and item (vc-log-graph--node (nth 2 item)))
                            (and item (plist-get (aref (cadr item) 6) :first-lane))
                            previous))))

(defun vc-log-track--draw (rows slots chosen emit)
  "Send the projected graph cells in ROWS to EMIT, lighting CHOSEN."
  (let* ((offset (1+ (nth 2 (assoc "Commit" romacs-list-rows-columns))))
         (after (vc-log-track--record))
         (previous (save-excursion
                     (goto-char (caar rows))
                     (when (zerop (forward-line -1)) (vc-log-track--record))))
         lane)
    (while rows
      (pcase-let* ((`(,at ,row ,graph) (pop rows))
                   (record (aref row 6))
                   (node (vc-log-graph--node graph))
                   (first (plist-get record :first-lane)))
        (when (eq at chosen) (setq lane node))
        (when-let* ((last (alist-get lane vc-log-track-caps)))
          (when (> (aref row 5) last) (setq lane nil)))
        (cond
         ((aref row 10)
          (let* ((next (if rows (aref (cadar rows) 6) after))
                 (mask (vc-log-track--sparse previous record next))
                 (glyph (vc-log-track--sparse-cell mask)))
            (funcall emit (+ at offset) (propertize glyph 'face 'vc-log-graph-lane-1))))
         ((or lane slots (not (eq graph (plist-get record :graph))))
          (funcall emit (+ at offset)
                   (vc-log-graph--graph graph (vc-log-track-width (aref row 7))
                                        slots lane (and (eq lane node) first)))))
        (when (eq lane node) (setq lane first))
        (setq previous record)))))

(defun vc-log-track--paint (window start sparse)
  "Replace WINDOW's strips for a changed view from START, SPARSE if filtered."
  (let* ((height (window-body-height window))
         (view (list start height (buffer-chars-modified-tick) sparse vc-log-track-caps vc-log-track--bright))
         (chosen (save-excursion (goto-char (window-point window)) (pos-bol)))
         (old (assq window vc-log-track--shown))
         (key (cadr old))
         (same (equal view (cadr key))))
    (unless (and same (eq chosen (car key)))
      (when old
        (mapc #'delete-overlay (cddr old))
        (setq vc-log-track--shown (delq old vc-log-track--shown)))
      (save-excursion
        (let* ((rows (vc-log-track--rows start (1+ height)))
               (width (and rows (vc-log-track-width (aref (cadar rows) 7))))
               (previous (and same (nth 2 key)))
               (slots (unless sparse (vc-log-track--columns rows chosen width previous))))
          (push (list window (list chosen view slots)) vc-log-track--shown)
          (when rows
            (vc-log-track--draw rows slots chosen (lambda (at text) (vc-log-track--strip at text window)))))))))

(defun vc-log-track--update (&optional window start)
  "Refresh each window independently.  WINDOW may be scrolling to START."
  ;; During a burst, the connected rows already carry one consistent
  ;; projection.  Keep explicit links for filters and excluded parents.
  (let* ((sparse (or vc-log-track-sparse (romacs-list-rows-filter-text)))
         (windows (get-buffer-window-list (current-buffer) nil t)))
    (unless (or sparse vc-log-track-caps)
      (setq windows (remq vc-log-track--moving windows)))
    (dolist (entry vc-log-track--shown)
      (unless (memq (car entry) windows)
        (mapc #'delete-overlay (cddr entry))
        (setq vc-log-track--shown (delq entry vc-log-track--shown))))
    (dolist (w windows)
      (vc-log-track--paint w (or (and (eq w window) start) (window-start w)) sparse))))

(defun vc-log-track-motion (window)
  "Use the feed's own projection while WINDOW moves.  Pass nil to settle."
  (unless (and window (eq vc-log-track--moving window))
    (setq vc-log-track--moving window)
    (vc-log-track--update)))

(defun vc-log-track--copy-cells (text from at glyph)
  "Copy the part of GLYPH at AT included in TEXT starting at FROM."
  (cl-loop for i from (max at from) below (min (+ from (length text)) (+ at (length glyph)))
           do (aset text (- i from) (aref glyph (- i at)))))

(defun vc-log-track--copy-columns (rows key)
  "Keep KEY's slots unless ROWS need room for an additional overflow lane."
  (let ((slots (nth 2 key)) (width (vc-log-track-width (aref (cadar rows) 7))))
    (cond
     ((aref (cadar rows) 10) nil)
     ((and slots (or (< (length slots) width)
                     (cl-loop for (_ _ graph) in rows
                              always (cl-loop for mask across graph for i from 0
                                              always (or (memq mask '(0 12)) (memq i slots))))))
      slots)
     (t (vc-log-track--columns rows (car key) width nil)))))

(defun vc-log-track--copy-region (original beg end &optional delete)
  "Use one lane set from BEG to END, even across a window edge."
  (let* ((from (min beg end)) (to (max beg end))
         (text (funcall original beg end delete))
         (window (get-buffer-window (current-buffer)))
         (key (cadr (assq window vc-log-track--shown))))
    (when (and (not delete) (= (length text) (- to from)))
      (save-excursion
        (goto-char from)
        (let* ((start (pos-bol))
               (rows (vc-log-track--rows start (count-lines start to))))
          (when rows
            (vc-log-track--draw rows (vc-log-track--copy-columns rows key) nil
                                (lambda (at glyph) (vc-log-track--copy-cells text from at glyph)))))))
    (vc-log-track--copy text)))

(defun vc-log-track-setup ()
  "Follow point and scrolling within this log."
  (add-function :around (local 'filter-buffer-substring-function) #'vc-log-track--copy-region)
  (add-hook 'window-buffer-change-functions #'vc-log-track--update nil t)
  (add-hook 'romacs-list-highlight-hook #'vc-log-track--update nil t)
  (add-hook 'window-scroll-functions #'vc-log-track--update nil t))

(provide 'vc-log-track)
;;; vc-log-track.el ends here
