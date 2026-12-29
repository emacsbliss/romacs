;;; romacs-agent-board-row.el --- The board's lines  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Every thread has one shape, so that the box at point never changes its
;; size and a part is always found in its corner: after its state's mark
;; its title, and since when at the right; under it, small, the harness
;; and model it runs on, and what it does at the right.  What it is about
;; shows on hover.  Threads that need the user have a card's fill, the
;; only one there is, and name their project and what is asked.  Titles
;; are in the text's own weight and dim at rest: headings alone are bold.
;; The rows are made in romacs-agent-board-view.el and put under headings
;; in romacs-agent-board-project.el.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'romacs-agent-summary)
(require 'romacs-agent-rows)
(require 'romacs-agent-workers)
(require 'romacs-agent-board-now)
(require 'romacs-agent-board-order)
(require 'romacs-agent-board-project)
(require 'romacs-agent-glyphs)
(require 'romacs-agent-ui-marks)
(require 'romacs-list)
(require 'romacs-markdown)
(require 'romacs-popup)
(require 'romacs-quantity)
(require 'romacs-truncate)
(require 'romacs-ui)
(require 'romacs-ui-card)
(defvar romacs-agent-board--settled)

;;; Faces

(defface romacs-agent-board-small '((t :height 0.85))
  "The size of what stands beside a title on the board, or under it."
  :group 'romacs-agent)

(defface romacs-agent-board-meta '((t :inherit (romacs-agent-board-small romacs-ui-card-note)))
  "What a thread on the board does, since when, and what it runs on."
  :group 'romacs-agent)

(defface romacs-agent-board-heading '((t :weight bold))
  "A project's heading on the board."
  :group 'romacs-agent)

(defface romacs-agent-board-settled '((t :inherit romacs-ui-card-note))
  "A settled or idle thread's title, quieter than active items yet legible."
  :group 'romacs-agent)

(defface romacs-agent-board-row '((t :inherit romacs-ui-surface-selected))
  "The box of the board's item at point, when no state fills it."
  :group 'romacs-agent)

(defun romacs-agent-board--derive (&rest _)
  "Keep quiet titles legible on both the drawer and its selection."
  (when-let* ((glass (romacs-color-hex (face-background 'romacs-layer-glass nil t)))
              (selected (romacs-color-hex (face-background 'romacs-agent-board-row nil t))))
    (let* ((light (romacs-ui-faces-light-p glass))
           (ink (romacs-color-hex (face-foreground 'romacs-ui-card-note nil t))))
      (when ink
        (romacs-faces-derive 'romacs-agent-board-settled
                             (list :weight (if light 'light 'normal)
                                   :foreground (romacs-color-floor-on ink (list glass selected) 4.5)))))))

(add-hook 'romacs-chrome-faces-functions #'romacs-agent-board--derive 90)
(romacs-agent-board--derive)

(defconst romacs-agent-board--context-threshold 60
  "Minimum context fill percentage the board says of the thread at point.")

(defconst romacs-agent-board--text-column 4
  "Where a title starts, past its mark.")

(defconst romacs-agent-board--time-columns 4 "The columns of a thread's time.")

(defun romacs-agent-board--age (time now)
  "Return the age of TIME at NOW as a compact label."
  (if (not (numberp time)) ""
    (let ((seconds (max 0 (- now time))))
      (cond ((< seconds 60) "now")
            ((< seconds 3600) (format "%dm" (/ seconds 60)))
            ((< seconds 86400) (format "%dh" (/ seconds 3600)))
            (t (format "%dd" (/ seconds 86400)))))))

;;; Small text beside large

(defvar romacs-agent-board--small-width nil
  "Pixels a column of small text takes, or nil to measure it anew.")

(defun romacs-agent-board--small-width ()
  "Pixels a column of `romacs-agent-board-small' takes."
  (or romacs-agent-board--small-width
      (setq romacs-agent-board--small-width
            (/ (string-pixel-width (propertize (make-string 20 ?0) 'face 'romacs-agent-board-small)) 20.0))))

(defun romacs-agent-board--small (text &optional face)
  "TEXT small, in FACE's colour, by default the text's own.
What has a face of its own keeps it."
  (let ((text (copy-sequence text)) (at 0) (face (if face (list face 'romacs-agent-board-small) 'romacs-agent-board-small)))
    (while (setq at (text-property-any at (length text) 'face nil text))
      (put-text-property at (next-single-property-change at 'face text (length text)) 'face face text))
    text))

(defun romacs-agent-board--columns (small)
  "The columns of the board's text that SMALL columns of small text take."
  (if (display-graphic-p) (ceiling (* small (romacs-agent-board--small-width)) (frame-char-width)) small))

(defun romacs-agent-board--small-room (columns)
  "The columns of small text that fit in COLUMNS of the board's text."
  (if (display-graphic-p) (floor (* columns (frame-char-width)) (romacs-agent-board--small-width)) columns))

(defun romacs-agent-board--align-right (left right width &optional small)
  "Place RIGHT after LEFT, one column short of WIDTH's right edge.
SMALL: RIGHT is all small text."
  (let* ((columns (string-width right))
         (taken (cond ((not (display-graphic-p)) (1+ columns))
                      (small (list (+ (ceiling (* columns (romacs-agent-board--small-width))) (frame-char-width))))
                      ;; Its glyphs may be wider than their columns.
                      ((string-match-p "[^[:ascii:]]" right) (list (+ (string-pixel-width right) (frame-char-width))))
                      (t (1+ columns))))
         (gap (max 1 (- width (string-width left) columns 1))))
    (concat left (propertize (make-string gap ?\s) 'display `(space :align-to (- right ,taken))) right)))

(defun romacs-agent-board--band (left right width)
  "LEFT and RIGHT on a header or mode line of WIDTH columns, which would
read a `%' of theirs as a construct."
  (replace-regexp-in-string "%" (lambda (sign) (concat sign sign))
                            (romacs-agent-board--align-right left right width) t t))

(defun romacs-agent-board--one-line (text)
  "TEXT, which anyone may have written, on one line."
  (subst-char-in-string ?\n ?\s text))

(defun romacs-agent-board--cut (text width)
  "TEXT in at most WIDTH columns, right after its last word an ellipsis in
the face of what it cuts: in the full size it would widen and push down a
line of small text."
  (if (<= (string-width text) width) text
    (let ((kept (string-trim-right (truncate-string-to-width text (1- width)))))
      (concat kept (propertize "…" 'face (get-text-property (max 0 (1- (length kept))) 'face kept))))))

(defun romacs-agent-board--right-cell (text width)
  "Right-align small TEXT inside WIDTH columns."
  (let ((cut (romacs-agent-board--cut text width)))
    (concat (propertize (make-string (max 0 (- width (string-width cut))) ?\s) 'face 'romacs-agent-board-small) cut)))

;;; What a thread's line says

(defun romacs-agent-board-mark (key)
  "The mark of state KEY, its word on hover: its state's (`romacs-agent-ui--marks'),
but a solid dot while at work, a small hollow one while something holds it
up that is not the user and a circle at rest.  Empty without glyphs."
  (let ((kind (romacs-agent-ui--chip-kind key)))
    (cond ((not romacs-agent-glyphs) "")
          ((not (memq kind '(idle working limited))) (romacs-agent-ui--mark kind))
          (t (propertize (romacs-agent-glyph (cond ((eq kind 'idle) 'chip-rests)
                                                   ((memq key romacs-agent-board-held-keys) 'board-waits)
                                                   (t 'board-mark)))
                         'face (nth 2 (assq kind romacs-agent-ui--marks))
                         'help-echo (nth 2 (romacs-agent-ui--state-of key)))))))

(defun romacs-agent-board-state (row)
  "ROW's mark (`romacs-agent-board-mark').
A worker waiting for the user lends its mark to ROW."
  (if (and romacs-agent-glyphs (eq (plist-get row :kind) 'history))
      (propertize (romacs-agent-glyph 'board-history) 'face 'romacs-agent-dim)
    (romacs-agent-board-mark (romacs-agent-board--row-priority row))))

(defun romacs-agent-board-title (row)
  "ROW's title: in the text's own colour, dim at rest.  On hover it is
whole, with what the thread is about."
  (let* ((title (if-let* ((summary (plist-get row :summary))) (romacs-agent-summary-title summary)
                  (plist-get (plist-get row :item) :title)))
         (text (if (string-blank-p (or title "")) "Untitled" (romacs-agent-board--one-line title))))
    (romacs-agent-board--level
     (propertize text 'help-echo (string-join (delq nil (list text (romacs-agent-board--about row))) "\n")
                 'face (if (memq (plist-get row :key) '(nil settled idle ended detached))
                           'romacs-agent-board-settled 'default)))))

(defun romacs-agent-board--level (text)
  "TEXT with its wide letters and emoji small: at full size the fonts they
come from are taller than the board's own and would raise their row."
  (when (string-match-p "[^[:ascii:]]" text)
    (dotimes (at (length text))
      (when (> (char-width (aref text at)) 1)
        (add-face-text-property at (1+ at) 'romacs-agent-board-small nil text))))
  text)

(defun romacs-agent-board-doing (row)
  "What a thread at rest has to say beside its model, or nil.
Without marks its state's word stands for them, but in Settled, where all
have one."
  (let ((key (plist-get row :key)))
    (cond ((and (eq key 'completed) (romacs-agent-board--handoff row))
           (propertize "review" 'face '(romacs-agent-done romacs-agent-board-small)))
          ((not (or romacs-agent-glyphs romacs-agent-board--settled))
           (propertize (nth 2 (romacs-agent-ui--state-of key)) 'face 'romacs-agent-board-meta)))))

(defun romacs-agent-board-context (row)
  "How full ROW's context is when it meets the display threshold.
Returns nil below `romacs-agent-board--context-threshold' percent."
  (when-let* ((summary (plist-get row :summary))
              (pct (romacs-agent-context-share (romacs-agent-summary-context-used summary)
                                               (romacs-agent-summary-context-window summary)))
              ((>= pct romacs-agent-board--context-threshold)))
    (format "%d%%" pct)))

(defun romacs-agent-board-instance (row)
  "ROW's harness and model, the harness by name where it has no icon or
the model is not known; its account on hover."
  (let* ((summary (plist-get row :summary))
         (harness (romacs-agent-summary-harness summary))
         (model (or (romacs-agent-summary-model summary) (romacs-agent-summary-selected-model summary)))
         (icon (and romacs-agent-glyphs (fboundp 'romacs-agent-ui--harness-icon) (romacs-agent-ui--harness-icon harness)))
         ;; An icon the font lacks is the name already.
         (name (and harness (not (and icon (or model (equal icon (symbol-name harness))))) (symbol-name harness)))
         (text (romacs-agent-ui--instance name harness model nil)))
    (propertize (string-join (delq nil (list icon (and (not (string-empty-p text)) text))) " ")
                'help-echo (format "account %s" (romacs-agent-summary-provider summary)))))

(defun romacs-agent-board--harness (row)
  "ROW's harness as its icon, or its name; what it runs on, on hover."
  (let* ((harness (romacs-agent-summary-harness (plist-get row :summary)))
         (icon (if (and romacs-agent-glyphs (fboundp 'romacs-agent-ui--harness-icon)) (romacs-agent-ui--harness-icon harness)
                 (symbol-name harness)))
         (instance (romacs-agent-board-instance row)))
    (propertize (romacs-agent-board--small icon 'romacs-ui-card-note)
                'help-echo (concat (substring-no-properties instance) " · " (get-text-property 0 'help-echo instance)))))

(defun romacs-agent-board-time (row)
  "How long ROW's turn has run, else how long ago it last did something."
  (let* ((summary (plist-get row :summary))
         (start (and (eq (plist-get row :key) 'working) (romacs-agent-summary-turn-start summary))))
    (propertize (or (and (not start) (plist-get row :age))
                    (romacs-agent-board--age (or start (romacs-agent-summary-last-time summary)) (float-time)))
                'face 'romacs-agent-board-meta)))

(defun romacs-agent-board--worker-asks-p (row)
  "Whether ROW stands on a card for what a worker of its asks: its own
request comes first, as it is what `romacs-agent-board-approve' allows."
  (and (plist-get row :worker-asks) (not (memq (plist-get row :key) '(approval question)))))

(defun romacs-agent-board--reply (row)
  "The first line of ROW's last reply, as plain text, or nil."
  (when-let* ((summary (plist-get row :summary)) (said (romacs-agent-summary-said summary)))
    (substring-no-properties (romacs-markdown-plain-string said))))

(defun romacs-agent-board--objective (row)
  "What ROW said it is after, when its title does not say it, or nil."
  (when-let* ((summary (plist-get row :summary)) (objective (romacs-agent-summary-objective summary))
              ((not (member objective (list "" (romacs-agent-summary-title summary))))))
    objective))

(defun romacs-agent-board--request (row)
  "Read ROW's request.  Keep only the id and tool from older records."
  (when-let* ((ask (romacs-agent-summary-ask (plist-get row :summary))))
    (if (eq (proper-list-p ask) 4) ask
      (list (car-safe ask) (car-safe (cdr-safe ask))))))

(defun romacs-agent-board--ask-text (ask)
  "Show ASK on the row and card, naming tools for paths, URLs and MCP calls."
  (let ((tool (cadr ask)) (text (nth 2 ask)))
    (if (and text (or (eq (nth 3 ask) 'target) (and (stringp tool) (string-prefix-p "mcp__" tool))))
        (concat (romacs-agent-rows-name tool t) " " text)
      text)))

(defun romacs-agent-board--ask (row)
  "What ROW asks of the user, or why it stopped, in a line."
  (let* ((summary (plist-get row :summary)) (key (plist-get row :key))
         (ask (romacs-agent-board--request row)) (text (romacs-agent-board--ask-text ask)))
    (cond ((romacs-agent-board--worker-asks-p row) (concat "worker: " (or (nth 2 (car (plist-get row :worker-asks))) "")))
          ((and (memq key '(failed unstarted))
                (or (romacs-agent-summary-failure-reason summary) (romacs-agent-board--reply row))))
          ((and text (not (string-blank-p text))) (if (string-search "\n" text) (romacs-first-line text) text))
          ((cadr ask) (romacs-agent-rows-name (cadr ask) t))
          ((eq (romacs-agent-summary-user-wait-kind summary) 'plan) "Review plan")
          (t (nth 2 (romacs-agent-ui--state-of key))))))

(defun romacs-agent-board--ask-more (row)
  "How many lines more than its first ROW's own request has, in words, or nil."
  (when-let* (((memq (plist-get row :key) '(approval question)))
              (text (nth 2 (romacs-agent-board--request row)))
              (more (cl-count ?\n text)) ((> more 0)))
    (concat "+" (romacs-counted more "line"))))

(defun romacs-agent-board--about (row)
  "What ROW is about: while it goes on what it is after, once over what it
last said, or nil."
  (let ((over (memq (plist-get row :key) (cons 'settled romacs-agent-board--over-keys))))
    (or (and over (romacs-agent-board--reply row))
        (romacs-agent-board--objective row)
        (romacs-agent-board--reply row))))

(defun romacs-agent-board--model (row)
  "ROW's model or transcript label in small text."
  (let ((text (if (plist-get row :summary) (romacs-agent-board-instance row)
                (nth 2 (romacs-agent-ui--state-of 'history)))))
    (romacs-agent-board--small (romacs-agent-board--one-line text) 'romacs-ui-card-note)))

(defun romacs-agent-board--handoff-line (row width tone)
  "Keep ROW's project at the right of WIDTH and shorten the request or model.
TONE marks a request or failure.  A result keeps its review label, a
request how many lines more it has."
  (let* ((project (plist-get row :project))
         (right (romacs-agent-board--cut (romacs-agent-board--small project 'romacs-ui-card-note) (/ width 3)))
         (room (- (romacs-agent-board--small-room (- width romacs-agent-board--text-column 1)) (string-width right) 2))
         (main (if tone (romacs-agent-board--small (romacs-agent-board--one-line (romacs-agent-board--ask row)))
                 (romacs-agent-board--model row)))
         (label (if tone (when-let* ((more (romacs-agent-board--ask-more row))) (propertize more 'face 'romacs-agent-board-meta))
                  (romacs-agent-board-doing row)))
         (suffix (when label (concat (propertize " · " 'face 'romacs-agent-board-meta)
                                     (romacs-agent-board--cut label (max 1 (- room 4))))))
         (left (romacs-agent-board--cut main (max 1 (- room (string-width (or suffix ""))))))
         (line (romacs-agent-board--align-right (concat romacs-agent-board--indent left suffix) right width t)))
    (when (eq (plist-get row :key) 'approval)
      (let ((ask (romacs-agent-board--request row)))
        (when (and (eq (nth 3 ask) 'command) (equal left (nth 2 ask)))
          (put-text-property 0 (length line) 'romacs-agent-board-approval ask line))))
    (if (or (not (eq left main)) (not (equal right project)))
        (propertize line 'help-echo (substring-no-properties (concat main suffix " · " project)))
      line)))

(defun romacs-agent-board--note-in (note room)
  "Fit NOTE in ROOM.  Omit the separator if no project name fits."
  (let ((whole (concat (car note) (cdr note))))
    (if (<= (string-width whole) room) whole
      (let ((text (if (< (- room (string-width (car note))) 5) (car note) whole)))
        (propertize (romacs-agent-board--cut text room) 'help-echo (substring-no-properties whole))))))

;;; Boxes

(defun romacs-agent-board--heading-p (row)
  "Whether ROW is the heading of what shows under it: one line, and no stop.
All else, a folded section too, is an entry of two lines in one box."
  (and (eq (plist-get row :kind) 'section) (not (plist-get row :closed))))

(defun romacs-agent-board--tone (row)
  "The tone of ROW's card: `warning' when it or a worker of its waits for
the user, `error' when it failed or never started, else nil."
  (pcase (romacs-agent-board--row-priority row)
    ((or 'approval 'question) 'warning)
    ((or 'failed 'unstarted) 'error)))

(defun romacs-agent-board--box (row face &optional edge)
  "The `romacs-block' of ROW: a box in FACE, with an outline when EDGE."
  (romacs-ui-row-box (plist-get row :id) face :edge edge :card t
                     :spaced (and (eq (plist-get row :kind) 'section) (not (plist-get row :first)))))

(defun romacs-agent-board--selected-box (row &optional _window)
  "The `romacs-block' of ROW at point: the fill still says its state, the
outline that point is here."
  (let ((tone (romacs-agent-board--tone row)))
    (romacs-agent-board--box row (if tone (romacs-ui-selected-face tone) 'romacs-agent-board-row) t)))

;;; Lines

(defun romacs-agent-board--lead (mark)
  "MARK in the middle of the columns before a title."
  (let* ((text romacs-agent-board--text-column) (columns (string-width mark))
         (before (max 1 (/ (- text columns) 2)))
         (pixels (and (display-graphic-p) (> columns 0)
                      (max 0 (/ (- (* text (frame-char-width)) (string-pixel-width mark)) 2)))))
    (concat (if pixels (propertize (make-string before ?\s) 'display `(space :width (,pixels))) (make-string before ?\s))
            mark
            (propertize (make-string (max 1 (- text before columns)) ?\s) 'display `(space :align-to ,text)))))

(defconst romacs-agent-board--indent
  (propertize (make-string romacs-agent-board--text-column ?\s)
              'face 'romacs-ui-row-tall 'display `(space :align-to ,romacs-agent-board--text-column))
  "The columns before a second line, with air below it.")

(defun romacs-agent-board--cell (function row width)
  "FUNCTION's small text of ROW at the right of WIDTH columns, asked again
while ROW works."
  (cl-flet ((cell (row) (romacs-agent-board--right-cell (or (funcall function row) "") width)))
    (if (eq (plist-get row :key) 'working)
        (propertize (cell row) 'romacs-list-live (list #'cell width))
      (cell row))))

(defun romacs-agent-board--title-line (row width)
  "The first line of ROW, WIDTH columns wide: its mark, title and time."
  (let* ((time (if (eq (plist-get row :key) 'working)
                   (romacs-agent-board--cell #'romacs-agent-board-time row romacs-agent-board--time-columns)
                 (romacs-agent-board-time row)))
         ;; The display aligns the time inside the edge.  Plain text needs
         ;; both the inset and two spaces between the title and time.
         (gap (if (display-graphic-p) 1 3))
         (room (max 8 (- width romacs-agent-board--text-column gap (romacs-agent-board--columns (string-width time))))))
    (romacs-agent-board--align-right
     (concat (romacs-agent-board--lead (romacs-agent-board-state row))
             (propertize (romacs-agent-board--cut (romacs-agent-board-title row) room) 'romacs-agent-board-title t))
     time width t)))

(defun romacs-agent-board--call-text (call width)
  "CALL, (STATE TEXT), in WIDTH columns.  One that is over is quiet, and
the mark of how it went stays however long its text."
  (let ((mark (romacs-agent-board--call-mark (car call))))
    (concat (propertize (romacs-agent-board--cut (cadr call) (if mark (- width 2) width))
                        'face (cond ((get-text-property 0 'face (cadr call)))
                                    ((eq (car call) 'started) 'romacs-agent-board-small)
                                    (t 'romacs-agent-board-meta)))
            (when mark (propertize (concat " " mark) 'face 'romacs-agent-board-meta)))))

(defun romacs-agent-board--activity-cell (row width)
  "What ROW does, in just WIDTH columns, asked again while it works."
  (cl-flet ((cell (row)
              (let ((text (romacs-agent-board--call-text (romacs-agent-board-activity row) width)))
                (concat text (propertize (make-string (max 0 (- width (string-width text))) ?\s)
                                         'face 'romacs-agent-board-small)))))
    (if (eq (plist-get row :key) 'working)
        (propertize (cell row) 'romacs-list-live (list #'cell width))
      (cell row))))

(defun romacs-agent-board--activity-line (row width)
  "The second line of ROW at work, WIDTH columns wide: what it does, and
how many workers it has at the right, which no call moves."
  (let* ((count (romacs-agent-board-worker-count row))
         (workers (if (zerop count) "" (propertize (romacs-counted count "worker") 'face 'romacs-agent-board-meta)))
         (harness (romacs-agent-board--harness row))
         (room (- (romacs-agent-board--small-room (- width romacs-agent-board--text-column 1))
                  ;; The marks may be wider than their columns.
                  (string-width harness) 3 (if (zerop count) 0 (+ 2 (string-width workers))))))
    (romacs-agent-board--align-right
     (concat romacs-agent-board--indent harness (propertize " " 'face 'romacs-agent-board-small)
             (romacs-agent-board--activity-cell row (max 8 room)))
     workers width t)))

(defun romacs-agent-board--rest-line (row width)
  "The second line of ROW at rest, WIDTH columns wide: what it runs on."
  (let* ((doing (or (romacs-agent-board-doing row) ""))
         (note (cons (romacs-agent-board--model row)
                     (when (and romacs-agent-board--settled (not romacs-agent-board--project))
                       (propertize (concat " · " (plist-get row :project)) 'face 'romacs-agent-board-meta))))
         (columns (string-width doing))
         (room (- (romacs-agent-board--small-room (- width romacs-agent-board--text-column 1))
                  columns (if (zerop columns) 0 2))))
    (romacs-agent-board--align-right
     (concat romacs-agent-board--indent (romacs-agent-board--note-in note room)) doing width t)))

(defun romacs-agent-board--note-line (row width)
  "The second line of ROW, WIDTH columns wide, where it needs no one."
  (if (romacs-agent-board-active-p row)
      (romacs-agent-board--activity-line row width)
    (romacs-agent-board--rest-line row width)))

(defun romacs-agent-board--thread-line (row width)
  "Thread or transcript ROW, WIDTH columns wide, on its card.
That shows only when it needs the user, but is what light on the row fills."
  (let ((tone (romacs-agent-board--tone row)))
    (romacs-ui-on-block
     (concat (romacs-agent-board--title-line row width) "\n"
             ;; One at work again may stay in Needs you a while.
             (if (or tone (and (eq (plist-get row :section) 'needs)
                               (not (memq (plist-get row :key) romacs-agent-board-active-keys))))
                 (romacs-agent-board--handoff-line row width tone)
               (romacs-agent-board--note-line row width)))
     (romacs-agent-board--box row (if tone (romacs-ui-surface-face tone) 'default)))))

(defun romacs-agent-board--attention-text (count)
  "The header count for COUNT sessions in Needs you."
  (if (zerop count) (propertize "nothing needs you" 'face 'romacs-popup-also)
    (propertize (format "%d need%s you" count (if (= count 1) "s" "")) 'face 'romacs-agent-approval)))

(defun romacs-agent-board--counts-text (row width)
  "The counts of folded ROW, keeping the parts visible at WIDTH."
  (let* ((parts (cl-loop for (kind word face) in '((you "asking" romacs-agent-approval)
                                                   (failed "failed" romacs-agent-error)
                                                   (ready "ready" romacs-agent-done)
                                                   (working "working" romacs-agent-running)
                                                   (limited "limited" romacs-agent-limited)
                                                   (idle "idle" romacs-ui-card-note)
                                                   (done "done" romacs-ui-card-note))
                         for n = (alist-get kind (plist-get row :counts))
                         when n collect (romacs-agent-board--small (format "%d %s" n word) face)))
         (text (string-join parts (romacs-agent-board--small " · " 'romacs-ui-card-note))))
    (if (<= (string-width text) (romacs-agent-board--small-room (- width romacs-agent-board--text-column 1)))
        text
      (string-join parts " "))))

(defun romacs-agent-board--first (mark title width)
  "MARK and TITLE of what is no thread, in WIDTH columns, where a thread has them."
  (concat (romacs-agent-board--lead (propertize mark 'face 'romacs-agent-dim))
          (romacs-agent-board--cut title (- width romacs-agent-board--text-column 1))))

(defun romacs-agent-board--entry (mark title note width)
  "An entry that is no thread, WIDTH columns wide: MARK and TITLE, NOTE under them."
  (concat (romacs-agent-board--first mark title width)
          "\n"
          ;; Through the thread's own layout, so that the two lines sit alike.
          (romacs-agent-board--align-right
           (concat romacs-agent-board--indent
                   (romacs-agent-board--cut (romacs-agent-board--small note)
                                            (romacs-agent-board--small-room (- width romacs-agent-board--text-column 1))))
           "" width t)))

(defun romacs-agent-board--section-line (row width)
  "The heading of the section ROW, WIDTH columns wide, under a blank line
but for the first, right under the header's rule.  Folded, it is an entry
that says what is in it."
  (let ((name (propertize (if (eq (plist-get row :section) 'needs) "Needs you" (or (plist-get row :project) ""))
                          'face 'romacs-agent-board-heading 'help-echo (plist-get row :cwd))))
    (concat (if (plist-get row :first) "" "\n")
            (if (romacs-agent-board--heading-p row)
                (concat (romacs-agent-board--first (romacs-agent-glyph 'board-open) name width)
                        ;; Its letters clear the box of the entry under it.
                        (propertize " " 'face '(:height 1.2) 'display '(space :width 1)))
              (romacs-agent-board--entry (romacs-agent-glyph 'board-closed) name
                                         (romacs-agent-board--counts-text row width) width)))))

(defun romacs-agent-board--fold-line (row width)
  "The line of ROW, the finished threads a project folds, WIDTH columns wide."
  (let ((count (plist-get row :count)))
    (romacs-agent-board--entry
     (romacs-agent-glyph 'board-closed)
     (propertize (if (zerop count) "Show fewer" (format "%d more" count)) 'face 'romacs-agent-board-settled)
     (propertize (if (zerop count) "Only the newest"
                   (mapconcat (lambda (row) (substring-no-properties (romacs-agent-board-title row))) (plist-get row :hidden) " · "))
                 'face 'romacs-agent-board-meta)
     width)))

(provide 'romacs-agent-board-row)
;;; romacs-agent-board-row.el ends here
