;;; vc-log-track.el --- Visible ancestry in the commit list  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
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
    (cond (romacs-icons-ascii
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

(defun vc-log-graph--graph (graph width)
  "Draw GRAPH in WIDTH columns, folding excess lanes into the final cell."
  (let* ((fold (> (length graph) width))
         (end (min (length graph) (if fold (1- width) width)))
         (node (vc-log-graph--node graph))
         (pieces nil))
    (dotimes (i end)
      (let* ((mask (aref graph i))
             (lane (vc-log-graph--lane (if (memq mask '(12 140)) node i))))
        (push (propertize (vc-log-graph--glyph mask) 'face
                          (if (= i node) (list lane 'vc-log-graph-commit) lane)) pieces)))
    (when fold
      (push (if (>= node end)
                (propertize (vc-log-graph--glyph (logand (aref graph node) 48)) 'face (vc-log-graph--lane node))
              (propertize (vc-log-track--gap) 'face 'vc-log-graph-hint)) pieces))
    (concat (apply #'concat (nreverse pieces)) (make-string (if fold 0 (- width end)) ?\s))))

(defvar-local vc-log-track-caps nil "Lanes and last child indices for excluded parents.")
(defvar-local vc-log-track-sparse nil "Whether the backend omits commits.")
(defvar-local vc-log-track--shown nil "One (WINDOW KEY . STRIPS) per window displaying the log.")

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

(defun vc-log-track--light (at graph lane first width window)
  "Light the visible portion of LANE as it turns towards FIRST at AT."
  (let* ((end (if (> (length graph) width) (1- width) (length graph)))
         (face (aref vc-log-track--bright (% lane (length vc-log-track--bright))))
         (to (or first lane)))
    (cl-loop for i from (min lane to) to (min (1- end) (max lane to))
             for mask = (aref graph i)
             unless (and (memq mask '(12 140)) (= lane to))
             do (vc-log-track--strip (+ at i) (propertize (vc-log-graph--glyph mask) 'face face) window))))

(defun vc-log-track--cap (row at width window)
  "Cover rails past the last child of an excluded parent in ROW."
  (let* ((graph (plist-get (aref row 6) :graph))
         (end (if (> (length graph) width) (1- width) (length graph))))
    (pcase-dolist (`(,i . ,last) vc-log-track-caps)
      (when (and (> (aref row 5) last) (< i end))
        (pcase (aref graph i)
          (3 (vc-log-track--strip (+ at i) " " window))
          (140 (vc-log-track--strip (+ at i) (vc-log-graph--glyph 12) window)))))))

(defun vc-log-track--trace (window start sparse)
  "Trace the chosen commit through WINDOW's visible rows from START."
  (let* ((chosen (save-excursion (goto-char (window-point window)) (pos-bol)))
         (offset (1+ (nth 2 (assoc "Commit" romacs-list-rows-columns))))
         (previous (save-excursion (goto-char start) (when (zerop (forward-line -1)) (vc-log-track--record))))
         (record (progn (goto-char start) (vc-log-track--record)))
         lane)
    (dotimes (_ (1+ (window-body-height window)))
      (when record
        (let* ((at (point))
               (row (get-text-property at 'romacs-list-row))
               (graph (plist-get record :graph))
               (width (vc-log-track-width (aref row 7)))
               (node (vc-log-graph--node graph))
               (next (progn (forward-line 1) (vc-log-track--record))))
          (when (= at chosen) (setq lane node))
          (when (and vc-log-track-caps (not sparse))
            (vc-log-track--cap row (+ at offset) width window)
            (when-let* ((last (alist-get lane vc-log-track-caps)))
              (when (> (aref row 5) last) (setq lane nil))))
          (cond
           (sparse
            (let* ((mask (vc-log-track--sparse previous record next))
                   (glyph (vc-log-track--sparse-cell mask)))
              (vc-log-track--strip (+ at offset) (propertize glyph 'face 'vc-log-graph-lane-1) window)))
           (lane
            (vc-log-track--light (+ at offset) graph lane
                                 (and (= lane node) (plist-get record :first-lane)) width window)))
          (when (eq lane node) (setq lane (plist-get record :first-lane)))
          (setq previous record record next))))))

(defun vc-log-track--paint (window start sparse)
  "Replace WINDOW's strips for a changed view from START, SPARSE if filtered."
  (let* ((key (list start (window-point window) (window-body-height window)
                    (buffer-chars-modified-tick) sparse vc-log-track-caps vc-log-track--bright))
         (old (assq window vc-log-track--shown)))
    (unless (equal key (cadr old))
      (when old
        (mapc #'delete-overlay (cddr old))
        (setq vc-log-track--shown (delq old vc-log-track--shown)))
      (push (list window key) vc-log-track--shown)
      (save-excursion (vc-log-track--trace window start sparse)))))

(defun vc-log-track--update (&optional window start)
  "Refresh each window independently.  WINDOW may be scrolling to START."
  (let ((windows (get-buffer-window-list (current-buffer) nil t))
        (sparse (or vc-log-track-sparse (romacs-list-rows-filter-text))))
    (dolist (entry vc-log-track--shown)
      (unless (memq (car entry) windows)
        (mapc #'delete-overlay (cddr entry))
        (setq vc-log-track--shown (delq entry vc-log-track--shown))))
    (dolist (w windows)
      (vc-log-track--paint w (or (and (eq w window) start) (window-start w)) sparse))))

(defun vc-log-track--copy-region (original beg end &optional delete)
  "Use the graph displayed by this window when copying from BEG to END."
  (let* ((from (min beg end)) (to (max beg end))
         (text (funcall original beg end delete))
         (window (get-buffer-window (current-buffer))))
    (when (and (not delete) (= (length text) (- to from)))
      (dolist (strip (cddr (assq window vc-log-track--shown)))
        (when (overlay-buffer strip)
          (let ((at (overlay-start strip)) (glyph (overlay-get strip 'display)))
            (cl-loop for i from (max at from) below (min to (overlay-end strip))
                     do (aset text (- i from) (aref glyph (- i at))))))))
    (vc-log-track--copy text)))

(defun vc-log-track-setup ()
  "Follow point and scrolling within this log."
  (add-function :around (local 'filter-buffer-substring-function) #'vc-log-track--copy-region)
  (add-hook 'window-buffer-change-functions #'vc-log-track--update nil t)
  (add-hook 'romacs-list-highlight-hook #'vc-log-track--update nil t)
  (add-hook 'window-scroll-functions #'vc-log-track--update nil t))

(provide 'vc-log-track)
;;; vc-log-track.el ends here
