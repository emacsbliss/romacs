;;; romacs-sides.el --- Navigation beside a centred page -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A page owns its index.  Each window owns the small slice it shows,
;; as transparent layers.  Only the right side can replace something
;; on the page, and only while the whole replacement fits.

;;; Code:

(require 'cl-lib)
(require 'romacs-layer)
(require 'romacs-truncate)
(require 'romacs-ui)

(defvar-local romacs-sides-function nil
  "Function of WINDOW and free columns returning (INDEX TEXT START END).
INDEX is a sorted vector of (LABEL . POSITION), as in a flat Imenu.
Optional TEXT stands on the right, one line per row, in place of
START..END in this window.  Use `romacs-sides-link' on its buttons.
Call `romacs-sides-refresh' when either side changes.")

(defvar-local romacs-sides-label-function #'identity
  "Function turning one index label into a single line when it is shown.")

(defvar-local romacs-sides-cover-changed-function #'ignore
  "Function called in the page window after hiding or restoring its rows.")

(defconst romacs-sides-wide 30 "Free columns at which words replace ticks.")
(defconst romacs-sides--gap 3 "Empty columns next to the page.")

(cl-defstruct (romacs-sides--view (:copier nil))
  window page left right cover low high)

(defvar romacs-sides--views nil "Windows with sides, paired with their view.")
(defvar romacs-sides--pending nil "Windows awaiting layout after redisplay.")
(defvar-local romacs-sides--owner nil "The view owning this layer.")
(defvar-local romacs-sides--geometry nil "Last placement of this layer.")

(defun romacs-sides-current (index pos)
  "Return the last place in nonempty INDEX at or before POS, else zero."
  (let ((lo 0) (hi (length index)))
    (while (> (- hi lo) 1)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (cdr (aref index mid)) pos) (setq lo mid) (setq hi mid))))
    lo))

(defun romacs-sides-jump (position)
  "Show POSITION near the top of the page."
  (push-mark nil t)
  (deactivate-mark)
  (goto-char position)
  (skip-chars-forward "\n")
  (recenter 1))

(defun romacs-sides-click (event)
  "Follow the place pressed and released by EVENT, if still there."
  ;; Only a press on a side's own rows means anything.
  (declare (completion ignore))
  (interactive "e")
  (let* ((pos (event-start event)) (at (posn-point pos))
         (buffer (window-buffer (posn-window pos))))
    (when-let* (((integerp at))
                (view (buffer-local-value 'romacs-sides--owner buffer))
                (window (romacs-sides--view-window view))
                ((and (window-live-p window) (eq (window-buffer window) (romacs-sides--view-page view))))
                (link (with-current-buffer buffer (get-text-property at 'romacs-sides-link)))
                (shown (list buffer (buffer-modified-tick buffer) (buffer-local-value 'romacs-sides--geometry buffer))))
      (if (memq 'down (event-modifiers event))
          (romacs-gesture-hold event link shown)
        (when (and (not (memq window romacs-sides--pending))
                   (romacs-gesture-choose-p event link link shown))
          (select-window window)
          (funcall (car link) (cdr link)))))))

(defvar-keymap romacs-sides-map
  :doc "Follow places beside a page."
  "<down-mouse-1>" #'romacs-sides-click
  "<mouse-1>" #'romacs-sides-click)

(defun romacs-sides-link (line help function argument)
  "Make LINE a button showing HELP and calling FUNCTION with ARGUMENT on the page."
  (propertize line 'help-echo help 'mouse-face 'highlight 'pointer 'hand
              'keymap romacs-sides-map 'romacs-sides-link (cons function argument)))

(defun romacs-sides--line (item lit width)
  "Show ITEM in WIDTH columns, with a rail when LIT."
  (let ((title (funcall romacs-sides-label-function (car item))) (position (cdr item)))
    (romacs-sides-link
     (if (< width romacs-sides-wide)
         (propertize (if lit "━━" " ─") 'face (if lit 'romacs-layer-glow 'romacs-ui-muted))
       (concat (if lit (romacs-ui-rail 'romacs-layer-glow) " ") " "
               (propertize (truncate-string-to-width (romacs-truncate-words title (- width 2)) (- width 2) nil ?\s)
                           'face (if lit 'default 'romacs-ui-muted))))
     (string-trim-left title) #'romacs-sides-jump position)))

(defun romacs-sides--outline (index current width rows)
  "At most ROWS of INDEX around CURRENT, each WIDTH columns wide."
  (let* ((n (length index)) (start (max 0 (min (- current (/ rows 2)) (- n rows)))))
    (cl-loop for i from start below (min n (+ start rows))
             collect (romacs-sides--line (aref index i) (= i current) width))))

(defun romacs-sides--room (window)
  "Free columns on either side of selected WINDOW, reserving the gap,
a truncation column and the left edge taken by line numbers."
  (let ((width (frame-char-width (window-frame window))))
    (max 0 (- (/ (- (/ (window-measure-room window) 2)
                    (if display-line-numbers (line-number-display-width t) 0)) width)
              romacs-sides--gap 2))))

(defun romacs-sides--layer (view)
  "Make a passive layer buffer for VIEW."
  (let ((buffer (generate-new-buffer " *page side*" t)))
    (with-current-buffer buffer
      (setq-local romacs-sides--owner view mode-line-format nil header-line-format nil
                  cursor-type nil truncate-lines t buffer-read-only t
                  buffer-display-table (romacs-layer-display-table))
      (add-hook 'kill-buffer-hook #'romacs-sides--layer-gone nil t))
    buffer))

(defun romacs-sides--place (view buffer text columns rows left ticks)
  "Show TEXT in VIEW's BUFFER, COLUMNS by ROWS, on the LEFT or right.
Centre TICKS vertically."
  (pcase-let* ((window (romacs-sides--view-window view))
               (root (window-frame window))
               (width (frame-char-width root))
               (height (max (frame-char-height root) (default-line-height)))
               (`(,x ,top ,right ,bottom) (window-edges window t nil t))
               (gap (* romacs-sides--gap width))
               (at (list 'pixel (if left (- x gap (* (1+ columns) width)) (+ right gap))
                         (+ top (if ticks (/ (- bottom top (* rows height)) 2) (/ height 2)))))
               (geometry (list at columns rows height width)))
    (with-current-buffer buffer
      (unless (equal-including-properties (buffer-string) text)
        (let ((inhibit-read-only t)) (erase-buffer) (insert text) (goto-char (point-min))))
      (unless (and (equal geometry romacs-sides--geometry) (romacs-layer--frame-of buffer root))
        (setq-local line-spacing (- height (frame-char-height root)))
        (romacs-layer-show buffer :root root :position at :columns (1+ columns) :lines rows :max-lines rows
                           :parameters `((alpha-background . 0) (child-frame-border-width . 0)
                                         (romacs-layer-anchor . ,window) (no-accept-focus . t)))
        (setq romacs-sides--geometry geometry)))))

(defun romacs-sides--kill (buffer)
  "Retire BUFFER without asking for a replacement."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (romacs-gesture-end buffer)
      (setq romacs-sides--owner nil)
      (kill-buffer buffer))))

(defun romacs-sides--left (view index room rows)
  "Show INDEX beside VIEW in ROOM columns and ROWS lines."
  (let* ((window (romacs-sides--view-window view))
         (i (romacs-sides-current index (window-point window)))
         (width (if (< room romacs-sides-wide) 2 (min room 40)))
         (lines (romacs-sides--outline index i width rows)))
    (setf (romacs-sides--view-low view) (and (> i 0) (cdr (aref index i)))
          (romacs-sides--view-high view) (and (< (1+ i) (length index)) (cdr (aref index (1+ i)))))
    (unless (buffer-live-p (romacs-sides--view-left view))
      (setf (romacs-sides--view-left view) (romacs-sides--layer view)))
    (romacs-sides--place view (romacs-sides--view-left view) (string-join lines "\n")
                         width (length lines) t (= width 2))))

(defun romacs-sides--cover-changed (view)
  "Tell VIEW's page that the rows showing in its window changed."
  (let ((window (romacs-sides--view-window view)))
    (when (and (window-live-p window) (eq (window-buffer window) (romacs-sides--view-page view)))
      (with-selected-window window
        (funcall romacs-sides-cover-changed-function)))))

(defun romacs-sides--uncover (view)
  "Restore the part of the page replaced in VIEW."
  (when-let* ((cover (romacs-sides--view-cover view)))
    (delete-overlay cover)
    (setf (romacs-sides--view-cover view) nil)
    (romacs-sides--cover-changed view)))

(defun romacs-sides--right (view text room rows start end)
  "Show TEXT in ROOM by ROWS beside VIEW instead of START through END."
  (unless (buffer-live-p (romacs-sides--view-right view))
    (setf (romacs-sides--view-right view) (romacs-sides--layer view)))
  (romacs-sides--place view (romacs-sides--view-right view) text room rows nil nil)
  (if (not (and start end))
      (romacs-sides--uncover view)
    (let* ((window (romacs-sides--view-window view))
           (cover (romacs-sides--view-cover view))
           (inside (< start (window-point window) end)))
      (unless (and cover (= start (overlay-start cover)) (= end (overlay-end cover)) (not inside))
        (if cover (move-overlay cover start end)
          (setq cover (make-overlay start end nil t nil))
          (overlay-put cover 'window window)
          (overlay-put cover 'invisible t)
          (setf (romacs-sides--view-cover view) cover))
        (when inside (set-window-point window end))
        (romacs-sides--cover-changed view)))))

(defun romacs-sides--drop (view)
  "Release both sides of VIEW, even if its window has gone."
  (setq romacs-sides--views (assq-delete-all (romacs-sides--view-window view) romacs-sides--views))
  (romacs-sides--uncover view)
  (romacs-sides--kill (romacs-sides--view-left view))
  (romacs-sides--kill (romacs-sides--view-right view))
  (unless romacs-sides--views
    (remove-hook 'window-state-change-hook #'romacs-sides--prune)
    (remove-hook 'delete-frame-functions #'romacs-sides--prune)))

(defun romacs-sides--prune (&optional frame)
  "Release views whose page has left, or whose FRAME is going away."
  (when (and frame (frame-parent frame))
    (with-current-buffer (window-buffer (frame-root-window frame))
      (romacs-sides--layer-gone)))
  (pcase-dolist (`(,window . ,view) romacs-sides--views)
    (when (or (not (window-live-p window)) (eq (window-frame window) frame)
              (not (eq (window-buffer window) (romacs-sides--view-page view))))
      (romacs-sides--drop view))))

(defun romacs-sides--forget ()
  "The current buffer has stopped being a page."
  (pcase-dolist (`(,_ . ,view) romacs-sides--views)
    (when (eq (current-buffer) (romacs-sides--view-page view))
      (romacs-sides--drop view))))

(defun romacs-sides--new (window)
  "Track a new view of this page in WINDOW."
  (let ((view (make-romacs-sides--view :window window :page (current-buffer))))
    (push (cons window view) romacs-sides--views)
    (add-hook 'window-state-change-hook #'romacs-sides--prune)
    (add-hook 'delete-frame-functions #'romacs-sides--prune)
    view))

(defun romacs-sides--show (window)
  "Update the sides of selected WINDOW."
  (let* ((view (cdr (assq window romacs-sides--views)))
         (room (and romacs-sides-function (romacs-sides--room window)))
         (height (max (default-line-height) (frame-char-height (window-frame window))))
         (rows (1- (/ (window-body-height window t) height)))
         (sides (and room (>= room 2) (> rows 0) (funcall romacs-sides-function window (min room 48))))
         (index (car sides)) (left (> (length index) 1))
         (text (cadr sides)) (lines (and text (1+ (cl-count ?\n text))))
         (right (and lines (<= lines rows))))
    (when (and view (not (eq (current-buffer) (romacs-sides--view-page view))))
      (romacs-sides--drop view)
      (setq view nil))
    (if (not (or left right))
        (when view (romacs-sides--drop view))
      (unless view (setq view (romacs-sides--new window)))
      (if left (romacs-sides--left view index room rows)
        (romacs-sides--kill (romacs-sides--view-left view))
        (setf (romacs-sides--view-low view) nil (romacs-sides--view-high view) nil))
      (if right (romacs-sides--right view text (min room 48) lines (nth 2 sides) (nth 3 sides))
        (romacs-sides--kill (romacs-sides--view-right view))
        (romacs-sides--uncover view)))))

(defun romacs-sides--flush ()
  "Apply one batch of changes outside redisplay."
  (let ((windows romacs-sides--pending))
    (setq romacs-sides--pending nil)
    (dolist (window windows)
      (when (window-live-p window)
        (with-selected-window window (romacs-sides--show window))))))

(defun romacs-sides--queue (window)
  "Update WINDOW after redisplay."
  (unless romacs-sides--pending (run-at-time 0 nil #'romacs-sides--flush))
  (cl-pushnew window romacs-sides--pending))

(defun romacs-sides--layer-gone ()
  "A layer was killed independently of its owner."
  (when romacs-sides--owner
    (when (eq (current-buffer) (romacs-sides--view-right romacs-sides--owner))
      (romacs-sides--uncover romacs-sides--owner))
    (romacs-sides--queue (romacs-sides--view-window romacs-sides--owner))))

(defun romacs-sides-refresh (&rest _)
  "Update the current page's sides once after this batch of changes."
  (unless noninteractive
    (mapc #'romacs-sides--queue (get-buffer-window-list nil nil 'visible))))

(defun romacs-sides--follow (&optional window _start)
  "Follow point in WINDOW only when it leaves the lit place."
  (let* ((window (or window (selected-window))) (view (cdr (assq window romacs-sides--views))))
    (when view
      (let ((low (romacs-sides--view-low view)) (high (romacs-sides--view-high view))
            (pos (window-point window)))
        (when (or (and low (< pos low)) (and high (>= pos high)))
          (romacs-sides--queue window))))))

(defun romacs-sides-set-option (option value)
  "Set OPTION to VALUE and refresh the pages currently in view."
  (let ((refresh (and (boundp option) (not noninteractive))))
    (set-default-toplevel-value option value)
    (when refresh
      (walk-windows (lambda (window)
                      (when (buffer-local-value 'romacs-sides-function (window-buffer window))
                        (romacs-sides--queue window)))
                    'never 'visible))))

(defun romacs-sides-setup (function)
  "Have FUNCTION describe the sides of this page.  See `romacs-sides-function'."
  (setq romacs-sides-function function)
  (unless noninteractive
    (add-hook 'window-buffer-change-functions #'romacs-sides--queue nil t)
    (add-hook 'window-configuration-change-hook #'romacs-sides-refresh nil t)
    (add-hook 'text-scale-mode-hook #'romacs-sides-refresh nil t)
    (add-hook 'display-line-numbers-mode-hook #'romacs-sides-refresh nil t)
    (add-hook 'post-command-hook #'romacs-sides--follow nil t)
    (add-hook 'window-scroll-functions #'romacs-sides--follow nil t)
    (add-hook 'kill-buffer-hook #'romacs-sides--forget nil t)
    (add-hook 'change-major-mode-hook #'romacs-sides--forget nil t)
    (romacs-sides-refresh)))

(provide 'romacs-sides)
;;; romacs-sides.el ends here
