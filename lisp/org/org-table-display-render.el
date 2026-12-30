;;; org-table-display-render.el --- Fitted Org table rows as display strings  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The pure half of `org-table-display': theme-derived table faces, inline
;; cell markup, column widths solved for a budget, rows rendered as
;; propertized display strings.  No buffer, window or overlay state.

;;; Code:

(require 'cl-lib)
(require 'romacs-ui)
(require 'romacs-ui-faces)
(require 'romacs-ui-card)

(declare-function romacs-color-from-oklab "crates/romacs-vm/src/prims/colour.rs" (lab))
(declare-function romacs-color--oklch "crates/romacs-vm/src/prims/colour.rs" (l chroma hue))
(declare-function romacs-color-oklab "crates/romacs-vm/src/prims/colour.rs" (hex))

(defgroup romacs-org-table nil
  "Responsive Romacs UI surfaces for Org tables."
  :group 'org-appearance :group 'romacs-ui)

(defcustom romacs-org-table-min-column-width 8
  "Preferred minimum width for a wrapped column when space permits."
  :type 'natnum :group 'romacs-org-table)

;;;; Faces

(defface romacs-org-table-header '((t :inherit bold)) "A header's text in a styled Org table.")
(defface romacs-org-table-cell '((t :inherit default)) "Default foreground for styled Org table body cells.")
(defface romacs-org-table-arrow '((t :inherit romacs-ui-rule-label)) "Prettified directional arrow inside a styled Org table cell.")

(defface romacs-org-table-row-active '((t :inherit romacs-ui-surface-selected)) "The box of the Org table row at point.")

(defun romacs-org-table--step-bg (bg fg dark-step dark-floor light-step hue chroma)
  "A surface band off BG in Oklch HUE at CHROMA keeping FG legible."
  (pcase-let* ((`(,l . ,_) (romacs-color-oklab bg))
               (step (if (< l 0.5) (max dark-step (- dark-floor l)) light-step))
               (rad (* (or hue 0) (/ float-pi 180)))
               (floor (min 7.0 (* 0.85 (romacs-color-contrast fg bg))))
               (tint nil))
    (while (progn (setq tint (romacs-color-from-oklab
                              (romacs-color--oklch (+ l step) (if hue chroma 0.0) rad)))
                  (and (< (romacs-color-contrast fg tint) floor) (> (abs step) 0.006)))
      (setq step (* step 0.8)))
    tint))

(defun romacs-org-table-faces-derive (colours)
  "Pure table face specs ((FACE . ATTRS) ...) derived from COLOURS plist."
  (let ((bg (plist-get colours :bg)) (fg (plist-get colours :fg)) (accent (plist-get colours :accent)))
    (when (and bg fg)
      (let* ((hue (romacs-ui-faces--hue accent))
             (active-bg (romacs-org-table--step-bg bg fg 0.055 0.20 -0.042 hue 0.042))
             (header-fg (romacs-ui-faces--on (or accent fg) (list bg) 7.0))
             (cell-fg (romacs-ui-faces--on fg (list bg active-bg) 7.0)))
        `((romacs-org-table-header :foreground ,header-fg :weight bold)
          (romacs-org-table-cell :foreground ,cell-fg)
          (romacs-org-table-row-active :background ,active-bg))))))

(defun romacs-org-table-faces-refresh (&rest _)
  "Refresh derived Org table surface faces for the current theme."
  (pcase-dolist (`(,face . ,attrs) (romacs-org-table-faces-derive (romacs-ui-faces-colours)))
    (romacs-faces-derive face attrs)))

(add-hook 'romacs-chrome-faces-functions #'romacs-org-table-faces-refresh)
(romacs-org-table-faces-refresh)

;;;; Pure parsing and inline formatting

(defun romacs-org-table--parse-line (line)
  "Parse raw Org table LINE into `hline' or a list of trimmed cell strings."
  (let ((trimmed (string-trim line)))
    (if (string-prefix-p "|-" trimmed) 'hline
      (mapcar #'string-trim
              (split-string (string-remove-prefix "|" (string-remove-suffix "|" trimmed)) "|")))))

(defconst romacs-org-table--inline-rules
  '(("\\[\\[\\([^][]+\\)\\]\\[\\([^][]+\\)\\]\\]" 2 org-link "[[")
    ("\\(?:^\\|[[:space:]({\"'/-]\\)\\(\\*\\([^ \t\n*]\\(?:[^\n*]*?[^ \t\n*]\\)?\\)\\*\\)\\(?:$\\|[[:space:])},.;:!?\"'/-]\\)" 2 bold "*")
    ("\\(?:^\\|[[:space:]({\"'*]\\)\\(/\\([^ \t\n/]\\(?:[^\n/]*?[^ \t\n/]\\)?\\)/\\)\\(?:$\\|[[:space:])},.;:!?\"'*]\\)" 2 italic "/")
    ("\\(?:^\\|[[:space:]({\"']\\)\\(_\\([^ \t\n_]\\(?:[^\n_]*?[^ \t\n_]\\)?\\)_\\)\\(?:$\\|[[:space:])},.;:!?\"']\\)" 2 underline "_")
    ("\\(?:^\\|[[:space:]({\"']\\)\\(\\+\\([^ \t\n+]\\(?:[^\n+]*?[^ \t\n+]\\)?\\)\\+\\)\\(?:$\\|[[:space:])},.;:!?\"']\\)" 2 (:strike-through t) "+"))
  "Inline Org markup rules (REGEXP CONTENT-GROUP FACE MARKER) for table cells.")

(defconst romacs-org-table--arrows '(("<->" . "↔") ("->" . "→") ("<-" . "←") ("=>" . "⇒"))
  "ASCII directional arrows prettified inside table cells.")
(defconst romacs-org-table--arrow-regexp (regexp-opt (mapcar #'car romacs-org-table--arrows) t)
  "Precompiled regexp matching ASCII directional arrows.")

(defun romacs-org-table--apply-inline-rule (text regexp group face)
  "Replace matches of REGEXP in TEXT with GROUP propertized in FACE."
  (if (not (string-match-p regexp text)) text
    (let ((pos 0) (parts nil) (link-p (string-prefix-p "\\[\\[" regexp)))
      (while (string-match regexp text pos)
        (let* ((whole-beg (match-beginning (if (and (not link-p) (= group 2) (match-beginning 1)) 1 0)))
               (whole-end (match-end (if (and (not link-p) (= group 2) (match-end 1)) 1 0)))
               (styled (copy-sequence (match-string group text))))
          (push (substring text pos whole-beg) parts)
          (add-face-text-property 0 (length styled) face nil styled)
          (push styled parts) (setq pos whole-end)))
      (apply #'concat (nreverse (cons (substring text pos) parts))))))

(defun romacs-org-table--prettify-arrows (text)
  "Replace ASCII arrows in TEXT with crisp typographic glyphs."
  (if (not (and (or (string-search "-" text) (string-search "=" text))
                (string-match-p romacs-org-table--arrow-regexp text)))
      text
    (let ((pos 0) (parts nil))
      (while (string-match romacs-org-table--arrow-regexp text pos)
        (push (substring text pos (match-beginning 0)) parts)
        (push (propertize (cdr (assoc (match-string 1 text) romacs-org-table--arrows)) 'face 'romacs-org-table-arrow) parts)
        (setq pos (match-end 0)))
      (apply #'concat (nreverse (cons (substring text pos) parts))))))

(defun romacs-org-table--format-prose (text)
  "Format markup and arrows in the non-literal part of a cell TEXT."
  (let ((out (copy-sequence text)))
    (pcase-dolist (`(,regexp ,group ,face ,marker) romacs-org-table--inline-rules)
      (when (string-search marker out)
        (setq out (romacs-org-table--apply-inline-rule out regexp group face))))
    (romacs-org-table--prettify-arrows out)))

(defconst romacs-org-table--literal
  (rx (or bol (any space "({\"'[")) (? (any "*/_+"))
      (group (or (seq "~" (group (not (any " \t\n~")) (? (*? (not (any "\n~"))) (not (any " \t\n~")))) "~")
                 (seq "=" (group (not (any " \t\n=")) (? (*? (not (any "\n="))) (not (any " \t\n=")))) "=")))
      (? (any "*/_+")) (or eol (any space ")},.;:!?]\"'"))))

(defun romacs-org-table--restore-literals (text key)
  "Replace each character carrying KEY in formatted TEXT with its literal."
  (let ((start 0) pos parts)
    (while (setq pos (text-property-not-all start (length text) key nil text))
      (let ((literal (get-text-property pos key text))
            (face (get-text-property pos 'face text)))
        (when face (add-face-text-property 0 (length literal) face t literal))
        (push (substring text start pos) parts)
        (push literal parts)
        (setq start (1+ pos))))
    (apply #'concat (nreverse (cons (substring text start) parts)))))

(defun romacs-org-table-format-cell (text)
  "Format cell TEXT, keeping code and verbatim contents literal."
  (let ((start 0) key parts)
    (while (string-match romacs-org-table--literal text start)
      (let* ((beg (match-beginning 1))
             (end (match-end 1))
             (face (if (match-beginning 2) 'org-code 'org-verbatim))
             (literal (propertize (substring text (1+ beg) (1- end)) 'face face)))
        ;; A private property distinguishes placeholders from all input text.
        (unless key (setq key (make-symbol "literal")))
        (push (substring text start beg) parts)
        (push (propertize "x" key literal) parts)
        (setq start end)))
    (if (not key) (romacs-org-table--format-prose text)
      (push (substring text start) parts)
      (romacs-org-table--restore-literals
       (romacs-org-table--format-prose (apply #'concat (nreverse parts))) key))))

;;;; Pure layout and wrapping

(defun romacs-org-table--display-width (text)
  "Visual column width of TEXT, accounting for wide fallback arrow glyphs."
  (let ((w (string-width text)))
    (unless (= (length text) (string-bytes text))
      (let ((i (string-match-p "[→←↔⇒]" text)) (n (length text)))
        (while (and i (< i n))
          (when (memq (aref text i) '(?→ ?← ?↔ ?⇒)) (setq w (1+ w)))
          (setq i (1+ i)))))
    w))

(defun romacs-org-table--numeric-columns (body ncols)
  "Return alignment flags for NCOLS, ignoring empty cells and rules in BODY."
  (let ((right (make-vector ncols nil)))
    (dolist (row body)
      (unless (eq row 'hline)
        (cl-loop for cell in row for i from 0
                 unless (or (eq (aref right i) 'text) (string-empty-p cell))
                 do (aset right i (if (string-match-p
                                       "\\`[+-]?[0-9]+\\(?:\\.[0-9]+\\)?%?\\'" cell)
                                      t 'text)))))
    (mapcar (lambda (flag) (eq flag t)) right)))

(defun romacs-org-table--column-stats (rows ncols)
  "Return (MAX-WIDTHS . TYPICAL-WIDTHS) lists across formatted ROWS."
  (let ((maxw (make-vector ncols 1)) (samples (make-vector ncols nil)) (typical (make-vector ncols 1)))
    (dolist (row rows)
      (unless (eq row 'hline)
        (cl-loop for cell in row for i from 0
                 for w = (romacs-org-table--display-width cell)
                 do (aset maxw i (max w (aref maxw i)))
                 (push w (aref samples i)))))
    (dotimes (i ncols)
      (let* ((sorted (sort (aref samples i) #'<)) (len (length sorted)))
        (aset typical i (max 1 (or (nth (min (max 0 (1- len)) (floor (* 0.75 len))) sorted) 1)))))
    (cons (append maxw nil) (append typical nil))))

;; `romacs-org-table-wrap-cell' breaks rows at the same spaces.
(defun romacs-org-table--longest-words (rows ncols)
  "Return the width of the longest word of each of NCOLS columns in ROWS."
  (let ((longest (make-vector ncols 1)))
    (dolist (row rows)
      (unless (eq row 'hline)
        (cl-loop for cell in row for i from 0
                 when (> (romacs-org-table--display-width cell) (aref longest i))
                 do (dolist (word (split-string cell "[ \t]+" t))
                      (aset longest i (max (aref longest i) (romacs-org-table--display-width word)))))))
    (append longest nil)))

(defun romacs-org-table--distribute-open (widths natural typical open rem)
  "Distribute REM columns proportionally across OPEN column indices."
  (let* ((nat (vconcat natural)) (typ (vconcat typical))
         (weights (mapcar (lambda (i) (max 1 (/ (+ (* 2 (aref nat i)) (aref typ i)) 3))) open))
         (total-w (apply #'+ weights)) (used 0))
    (cl-mapc (lambda (i w)
               (let* ((n (aref nat i))
                      (alloc (min n (max (min n romacs-org-table-min-column-width) (/ (* rem w) total-w)))))
                 (aset widths i alloc) (setq used (+ used alloc))))
             open weights)
    (let ((extra (- rem used)) (pos 0) (items nil))
      (when (> extra 0)
        (dolist (i open)
          (let ((d (- (aref nat i) (aref widths i)))) (when (> d 0) (push (cons i (cons d pos)) items)))
          (setq pos (1+ pos)))
        (setq items (vconcat (sort (nreverse items) (lambda (a b) (> (cadr a) (cadr b))))))
        (let ((k (length items)) (p 1))
          (while (<= p k)
            (let* ((h (cadr (aref items (1- p)))) (next (if (< p k) (cadr (aref items p)) 0))
                   (need (* p (- h next))))
              (if (and (>= extra need) (> (- extra need) 0) (< p k))
                  (setq extra (- extra need) p (1+ p))
                (let* ((q (if (>= extra need) (- h next) (/ extra p)))
                       (r (if (>= extra need) 0 (% extra p))) (lvl (- h q))
                       (top (if (zerop r) items
                              (vconcat (sort (cl-loop for j below p collect (aref items j))
                                             (lambda (a b) (< (cddr a) (cddr b))))))))
                  (dotimes (j p)
                    (let ((col (car (aref top j))))
                      (aset widths col (- (aref nat col) (- lvl (if (< j r) 1 0))))))
                  (setq p (1+ k)))))))))))

(defun romacs-org-table--gutter (ncols)
  "Return the space between columns in a table with NCOLS columns."
  (if (>= ncols 5) "  " "   "))

(defun romacs-org-table--overhead (ncols)
  "Return padding and gutter width for NCOLS columns."
  (+ 2 (* (length (romacs-org-table--gutter ncols)) (max 0 (1- ncols)))))

(defun romacs-org-table--fit-tallest (natural floors avail)
  "Return column widths filling AVAIL with the tallest cell as low as can be.
No column is narrower than its width in FLOORS, which fit; the NATURAL
widths, of cells one line tall, do not."
  (cl-flet ((widths (tall) (cl-mapcar (lambda (width floor) (max floor (ceiling width tall)))
                                      natural floors))
            (sum (widths) (apply #'+ widths)))
    (let ((tall (max 2 (ceiling (sum natural) avail))) (enough (apply #'max natural)))
      (while (< tall enough)
        (let ((half (/ (+ tall enough) 2)))
          (if (> (sum (widths half)) avail) (setq tall (1+ half)) (setq enough half))))
      ;; What is over goes to the columns that are as tall as that.
      (let* ((fit (widths tall)) (spare (- avail (sum fit))))
        (cl-mapcar (lambda (width wanted)
                     (let ((more (min spare (- wanted width))))
                       (cl-decf spare more)
                       (+ width more)))
                   fit (widths (1- tall)))))))

(defun romacs-org-table--floors (natural words avail)
  "Return the least widths for columns of NATURAL widths, or nil if none fit AVAIL.
A column no wider than its share keeps its cells on one line where there is
room for that too, and else its longest word, in WORDS, whole."
  (let ((share (/ avail (length natural))))
    (cl-find-if (lambda (floors) (<= (apply #'+ floors) avail))
                (list (cl-mapcar (lambda (width word) (if (<= width share) width word)) natural words)
                      words))))

(defun romacs-org-table--share-widths (natural typical avail)
  "Return AVAIL shared among columns weighted by NATURAL and TYPICAL widths."
  (let* ((nat (vconcat natural)) (ncols (length nat))
         (widths (make-vector ncols nil)) (rem avail)
         (open (number-sequence 0 (1- ncols))) (changed t))
    (while (and changed open)
      (setq changed nil)
      (let ((share (/ rem (length open))) (keep nil))
        (dolist (i open)
          (if (<= (aref nat i) share)
              (progn (aset widths i (aref nat i)) (setq rem (- rem (aref nat i)) changed t))
            (push i keep)))
        (setq open (nreverse keep))))
    (when open
      (romacs-org-table--distribute-open widths natural typical open rem)
      (when (> (cl-loop for i in open sum (aref widths i)) rem)
        (let ((n (length open)))
          (cl-loop for i in open for j from 0
                   do (aset widths i (+ (/ rem n) (if (< j (% rem n)) 1 0)))))))
    (append widths nil)))

(defun romacs-org-table-solve-widths (natural typical budget &optional words)
  "Compute column widths fitting BUDGET from NATURAL and TYPICAL widths.
Columns that fit their natural width keep it; overflowing columns share
remaining space weighted by their typical and max widths.  WORDS are the
widths of the columns' longest words: where that would break one and BUDGET
has room for them all, each is whole, and the tallest cells get what is over."
  (let* ((ncols (length natural))
         (avail (max ncols (- budget (romacs-org-table--overhead ncols)))))
    (if (<= (apply #'+ natural) avail) (copy-sequence natural)
      (let ((shared (romacs-org-table--share-widths natural typical avail)))
        (if-let* (((not (cl-every #'<= words shared)))
                  (floors (romacs-org-table--floors natural words avail)))
            (romacs-org-table--fit-tallest natural floors avail)
          shared)))))

(defun romacs-org-table--simple-token-p (token len full-w)
  "Non-nil when TOKEN's display width is strictly additive per character."
  (and (not (or (text-property-not-all 0 len 'display nil token)
                (text-property-not-all 0 len 'invisible nil token)
                (text-property-not-all 0 len 'composition nil token)
                (string-search "\t" token)))
       (or (= len (string-bytes token))
           (let ((i 0) (sum 0) (ok t))
             (while (and ok (< i len))
               (let* ((c (aref token i))
                      (cw (if (<= 32 c 126) 1 (+ (char-width c) (if (memq c '(?→ ?← ?↔ ?⇒)) 1 0)))))
                 (if (or (zerop cw) (= c #x200d) (= c #x20e3) (<= #xfe0e c #xfe0f)
                         (<= #x1f3fb c #x1f3ff) (<= #x1f1e6 c #x1f1ff))
                     (setq ok nil)
                   (setq sum (+ sum cw) i (1+ i)))))
             (and ok (= sum full-w))))))

(defun romacs-org-table--break-token (token width)
  "Split propertized TOKEN into chunks of at most WIDTH display columns."
  (let ((len (length token)) (full-w (romacs-org-table--display-width token)))
    (if (<= full-w width) (list token)
      (let ((simple (romacs-org-table--simple-token-p token len full-w)) (chunks nil) (i 0))
        (while (< i len)
          (let ((end (1+ i)))
            (if simple
                (let* ((c0 (aref token i)) (w (if (<= 32 c0 126) 1 (+ (char-width c0) (if (memq c0 '(?→ ?← ?↔ ?⇒)) 1 0)))))
                  (while (and (< end len)
                              (let* ((c (aref token end)) (cw (if (<= 32 c 126) 1 (+ (char-width c) (if (memq c '(?→ ?← ?↔ ?⇒)) 1 0)))))
                                (when (<= (+ w cw) width) (setq w (+ w cw)) t)))
                    (setq end (1+ end))))
              (while (and (< end len) (<= (romacs-org-table--display-width (substring token i (1+ end))) width)) (setq end (1+ end))))
            (push (substring token i end) chunks) (setq i end)))
        (nreverse chunks)))))

(defun romacs-org-table-wrap-cell (text width)
  "Word-wrap propertized TEXT into lines at most WIDTH columns wide."
  (let ((tokens (split-string text "[ \t]+" t)) (lines nil) (cur nil) (cur-w 0))
    (dolist (raw tokens)
      (dolist (tok (romacs-org-table--break-token raw width))
        (let ((tw (romacs-org-table--display-width tok)))
          (cond ((null cur) (setq cur tok cur-w tw))
                ((<= (+ cur-w 1 tw) width) (setq cur (concat cur " " tok) cur-w (+ cur-w 1 tw)))
                (t (push cur lines) (setq cur tok cur-w tw))))))
    (when cur (push cur lines)) (or (nreverse lines) (list ""))))

(defun romacs-org-table--pad (text width right)
  "Pad TEXT to WIDTH display columns, aligning to the right if RIGHT."
  (let ((pad (make-string (max 0 (- width (romacs-org-table--display-width text))) ?\s)))
    (if right (concat pad text) (concat text pad))))

(defun romacs-org-table--starts (widths)
  "The column each column of WIDTHS starts at in a row, and its right edge."
  (let ((gap (length (romacs-org-table--gutter (length widths)))) (at 1))
    (nconc (cl-loop for width in widths collect at do (cl-incf at (+ width gap)))
           (list (1+ (- at gap))))))

(defun romacs-org-table--render-line (cells widths right face indent places)
  "CELLS after INDENT, padded to WIDTHS per RIGHT flags and in FACE.
Each ends where PLACES has the next one start, so a glyph wider than its
columns moves no cell after it."
  (let ((line (apply #'concat " "
                     (cl-loop for text in cells for width in widths
                              for (start next) on (romacs-org-table--starts widths) for place = (pop places)
                              collect (romacs-org-table--pad text width (pop right))
                              for gap = (make-string (- next start width) ?\s)
                              collect (if place (propertize gap 'display `(space :align-to (,place))) gap)))))
    (add-face-text-property 0 (length line) face t line)
    (concat indent line)))

(defun romacs-org-table-render-row (cells widths &optional kind indent right places)
  "Render formatted CELLS into WIDTHS as a (possibly multi-line) display string.
KIND is `header' or nil.  INDENT is leading whitespace, RIGHT
per-column right alignment flags, PLACES where in pixels the cell after
each starts."
  (let* ((wrapped (cl-mapcar #'romacs-org-table-wrap-cell cells widths))
         (height (apply #'max 1 (mapcar #'length wrapped)))
         (face (if (eq kind 'header) 'romacs-org-table-header 'romacs-org-table-cell)))
    (string-join
     (cl-loop for r from 1 to height
              for row = (cl-loop for tail on wrapped collect (or (pop (car tail)) ""))
              collect (romacs-org-table--render-line
                       row widths right face indent places))
     "\n")))

(defun romacs-org-table--span (widths)
  "Total display column width of a rendered table for column WIDTHS."
  (+ (apply #'+ widths) (romacs-org-table--overhead (length widths))))

(defun romacs-org-table-places (widths left unit)
  "Pixel starts after each cell of WIDTHS, LEFT columns in, UNIT pixels each."
  (cl-loop for start in (cdr (romacs-org-table--starts widths)) collect (* unit (+ left start))))

(provide 'org-table-display-render)
;;; org-table-display-render.el ends here
