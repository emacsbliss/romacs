;;; romacs-complete-at-point.el --- Completion beside the text  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; One completion-in-region session.  Its markers and table live in
;; completion-in-region--data.  Only the source asks the table anything.
;; The card keeps the resulting selection and scroll, even in a prompt.

;;; Code:

(require 'romacs-complete-state)
(require 'romacs-popup)
(require 'romacs-complete-mouse)
(require 'cl-lib)

(defvar romacs-fzf-source)
(defvar romacs-fzf--last)
(defvar romacs-capf--listing nil)
(defvar romacs-capf--window nil)
(defvar romacs-capf--source nil)
(defvar romacs-capf--card nil)
(defvar romacs-capf--properties nil)
(defvar romacs-capf--ignored nil)
(defvar romacs-capf--side nil)
(defvar romacs-capf--frame nil)
(defvar romacs-capf--position nil)
(defvar-local romacs-capf--titles 0)

(defun romacs-capf--row (&optional step)
  "Row to take or move to by STEP in the card.
Without a choice, TAB and the first forward step use the first visible row."
  (let ((n (or step 0)))
    (if (>= romacs-complete--index 0)
        (+ romacs-complete--index n)
      (+ romacs-complete--scroll (if (> n 0) (1- n) n)))))

(defun romacs-capf--candidate ()
  (with-current-buffer romacs-capf--card
    (aref romacs-complete--candidates (romacs-capf--row))))

(defun romacs-capf--bounds ()
  "The token's X and the vertical interval to keep clear, in root pixels."
  (let* ((win romacs-capf--window) (frame (window-frame win))
         (offset (and (frame-parent frame) (frame-position frame)))
         (body (window-edges win t nil t))
         (host (and (window-minibuffer-p win) (romacs--minibuffer-host))))
    (when-let* ((start (posn-at-point (car completion-in-region--data) win))
                (cursor (posn-at-point (point) win)))
      (let ((top (+ (or (cdr offset) 0) (nth 1 body))))
        (list (+ (or (car offset) 0) (car body) (car (posn-x-y start)))
              (if host (- (cdr (frame-position host)) romacs-floater-card-gap) (+ top (cdr (posn-x-y start))))
              (if host (+ (cdr (frame-position host)) (frame-pixel-height host) romacs-floater-card-gap)
                (+ top (cdr (posn-x-y cursor)) (max (window-default-line-height win)
                                                     (cdr (posn-object-width-height cursor))))))))))

(defun romacs-capf--left (root x width)
  "Keep WIDTH pixels inside ROOT and, when possible, under the prompt at X."
  (let* ((margin (max romacs-layer-margin (frame-internal-border-width root)))
         (right (- (frame-native-width root) margin))
         (host (and (window-minibuffer-p romacs-capf--window) (romacs--minibuffer-host root))))
    (when (and host (<= width (frame-pixel-width host)))
      (setq right (min right (+ (car (frame-position host)) (frame-pixel-width host)))))
    (max margin (min x (- right width)))))

(defun romacs-capf--tray-room (top)
  "Fit the card above TOP, as wide as the floating input."
  (let* ((root (romacs-chrome-root-frame))
         (line (frame-char-height root))
         (border (romacs-popup-padding 'card))
         (edge (- (funcall top) romacs-floater-card-gap))
         ;; The frame cells can lag a font change.  Fit the measured glyphs.
         (width (frame-char-width root))
         (pixels (- (frame-pixel-width) (* 2 border)))
         (columns (/ pixels (float width)))
         (body (/ pixels (max 1 (string-pixel-width "0"))))
         (row (max 1 (default-font-height)))
         (cells (/ (- edge (romacs-chrome-top root) (* 2 border)) line))
         (count (min 6 (/ (* cells line) row))))
    (when (and (> columns 12) (> count 0))
      (setq romacs-capf--side 'above)
      (list (car (frame-position)) edge columns count line border body row
            (- (car (window-edges nil t nil t)) border)))))

(defun romacs-capf--room ()
  (if-let* ((top (plist-get romacs-capf--properties :romacs-top)))
      (romacs-capf--tray-room top)
    (romacs-capf--point-room)))

(defun romacs-capf--point-room ()
  "Return (LEFT EDGE COLUMNS CAPACITY LINE BORDER) for the chosen side."
  (when-let* ((area (romacs-capf--bounds)))
    (pcase-let* ((`(,x ,top ,bottom) area)
                 (root (romacs-chrome-root-frame))
                 (line (frame-char-height root))
                 (border (romacs-popup-padding 'card))
                 (above (- top (romacs-chrome-top root)))
                 (below (- (romacs-chrome-bottom root (romacs--minibuffer-host)) bottom))
                 (columns (min 54 (car (romacs-popup-room 'card)))))
      (unless (and romacs-capf--side
                   (>= (if (eq romacs-capf--side 'below) below above) (+ (* 2 border) line)))
        (setq romacs-capf--side (if (or (>= below (+ (* 2 border) (* line romacs-complete-count)))
                                        (>= below above)) 'below 'above)))
      (let* ((down (eq romacs-capf--side 'below))
             (count (min romacs-complete-count (/ (- (if down below above) (* 2 border)) line))))
        (when (> count 0)
          (list (romacs-capf--left root (- x border (frame-char-width root))
                                   (+ (* 2 border) (* columns (frame-char-width root))))
                (if down bottom top) columns count line border))))))

(defun romacs-capf--waiting ()
  "Leave old rows visible but remove their selection and highlight."
  (when romacs-capf--frame
    (when (framep romacs-capf--frame) (set-frame-parameter romacs-capf--frame 'romacs-layer-selection nil))
    (with-current-buffer romacs-capf--card
      (set-text-properties (point-min) (point-max) '(face romacs-ui-muted)))))

(defun romacs-capf--searching ()
  (when-let* ((room (romacs-capf--room)))
    (setq romacs-capf--frame
          (with-current-buffer romacs-capf--card
            (romacs-capf--paint room (list nil (propertize "Searching…\n" 'face 'romacs-ui-muted)) nil)))))

(defun romacs-capf--paint (room rows held)
  (pcase-let* ((`(,left ,edge ,columns ,count ,line ,border . ,metrics) room)
               (selection (and (natnump romacs-complete--index) romacs-complete--index))
               (layout (romacs-complete--layout rows count selection
                                                 (- (or (car metrics) columns) 2) 1 nil
                                                 (and held romacs-capf--titles)))
               (lines (cddr layout))
               (height (if metrics (ceiling (* (length lines) (cadr metrics)) line) (length lines)))
               (top (if (eq romacs-capf--side 'below) edge (- edge (* 2 border) (* height line)))))
    (when lines
      (setq romacs-capf--titles (cadr layout))
      (romacs-complete-mouse--show)
      (erase-buffer)
      ;; In a tray the input inset can be a fraction of a cell.
      (when (and metrics (> (nth 2 metrics) 0))
        (dolist (text lines)
          (put-text-property 0 1 'display (list 'space :width (list (nth 2 metrics))) text)))
      (insert (apply #'concat lines))
      (goto-char (point-min))
      (let ((frame (romacs-popup-show 'card (current-buffer) :columns columns :lines height :anchor (cons left top))))
        (when (and (framep frame) (not (eq (frame-parameter frame 'romacs-layer-selection) (car layout))))
          (set-frame-parameter frame 'romacs-layer-selection (car layout)))
        frame))))

(defun romacs-capf--cell (text)
  (if (or (string-search "\n" text) (string-search "\r" text) (string-search "\t" text))
      (replace-regexp-in-string "[\n\r\t]+" " " text)
    text))

(defun romacs-capf--actions (start count)
  "Prepare visible ranked rows, with their notes in the annotation column."
  (cons nil
        (cl-loop for i from start below (min (+ start count) romacs-complete--total)
                 for row = (aref romacs-complete--candidates i)
                 collect (list i (romacs-capf--cell (car row)) ""
                               (propertize (romacs-capf--cell (or (cadr row) ""))
                                           'face 'romacs-ui-muted)))))

(defun romacs-capf--draw (current-p)
  "Prepare visible rows in the source, then draw them in the card."
  (when-let* ((room (romacs-capf--room)))
    (let* ((data completion-in-region--data) (card romacs-capf--card)
           (count (nth 3 room))
           (held (with-current-buffer card (romacs-gesture-shows-p (list romacs-complete--candidates))))
           (start (with-current-buffer card
                    (cond (held romacs-complete--scroll)
                          ((< romacs-complete--index 0) (romacs-complete--fit-scroll count))
                          (t (romacs-complete--compute-scroll count)))))
           (romacs-complete--metadata (buffer-local-value 'romacs-complete--metadata card))
           (romacs-complete--candidates (buffer-local-value 'romacs-complete--candidates card))
           (romacs-complete--hilit (buffer-local-value 'romacs-complete--hilit card))
           (romacs-complete--total (length romacs-complete--candidates))
           (rows (if (plist-get romacs-capf--properties :romacs-choose)
                     (romacs-capf--actions start count)
                   (romacs-complete--prepare-rows start count (buffer-local-value 'romacs-complete--titles card)))))
      (when (funcall current-p)
        (let ((frame (with-current-buffer card (romacs-capf--paint room rows held))))
          (when (funcall current-p)
            (setq romacs-capf--position (marker-position (car data)) romacs-capf--frame frame)))))))

(defun romacs-capf--compute (field)
  "Compute matches and file memo for FIELD without installing them."
  (let* ((romacs-fzf-source romacs-capf--listing) (romacs-fzf--last nil)
         (romacs-complete--ignored romacs-capf--ignored)
         (romacs-complete--lock-candidate nil) (romacs-complete--lock-groups nil)
         (romacs-complete-preselect 'prompt)
         (data completion-in-region--data)
         (state (romacs-complete--compute field (nth 2 data) (nth 3 data) nil nil)))
    (cons romacs-complete--ignored state)))

(defun romacs-capf--install (answer)
  (setq romacs-capf--ignored (car answer))
  (with-current-buffer romacs-capf--card
    (unless (equal (car-safe romacs-complete--input) (car (alist-get 'romacs-complete--input (cdr answer))))
      (romacs-complete--reset-column))
    ;; Retain the choice by name only.  The new candidate owns its properties.
    (when (equal romacs-complete--input (alist-get 'romacs-complete--input (cdr answer)))
      (when-let* ((rows (alist-get 'romacs-complete--candidates (cdr answer)))
                  (index (romacs-complete--locked-index rows nil)))
        (setf (alist-get 'romacs-complete--index (cdr answer)) index
              (alist-get 'romacs-complete--lock-candidate (cdr answer)) t)))
    (romacs-complete--fit-scroll)
    (dolist (pair (cdr answer)) (set (car pair) (cdr pair)))))

(provide 'romacs-complete-at-point)
;;; romacs-complete-at-point.el ends here
