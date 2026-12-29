;;; window-x.el --- Extra window related commands  -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.

;; Author: Pranshu Sharma <pranshusharma366@gmail.com>
;;         Martin Rudalics <rudalics@gmx.at>
;; Maintainer: emacs-devel@gnu.org
;; Keywords: window, convenience
;; Package: emacs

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

;; This file defines less frequently used window organization commands.

;;; Code:

;; A layout is what `romacs--rearrange-window-tree' takes: a window, moved as
;; it is, or (AXIS LIMIT (PIXELS . LAYOUT) ...), a combination along AXIS with
;; LIMIT as its `window-combination-limit'.

(defun window--layout (window)
  "Return the layout of WINDOW, an atomic window group as one window."
  (let ((child (window-child window)))
    (if (or (not child) (window-parameter window 'window-atom))
        window
      (let ((horizontal (window-combined-p child t))
            children)
        (while child
          (push (cons (if horizontal (window-pixel-width child) (window-pixel-height child))
                      (window--layout child))
                children)
          (setq child (window-next-sibling child)))
        (cons (if horizontal 'horizontal 'vertical)
              (cons (window-combination-limit window) (nreverse children)))))))

(defun window--layout-turn (layout transpose &rest reversed)
  "Return LAYOUT with its combinations along the axes REVERSED in reverse order.
With TRANSPOSE non-nil, also change the axis of every combination."
  (if (windowp layout)
      layout
    (pcase-let* ((`(,axis ,limit . ,children) layout)
                 (turned (mapcar (pcase-lambda (`(,pixels . ,child))
                                   (cons pixels (apply #'window--layout-turn child transpose reversed)))
                                 children)))
      (cons (if transpose (if (eq axis 'horizontal) 'vertical 'horizontal) axis)
            (cons limit (if (memq axis reversed) (nreverse turned) turned))))))

(defun window--layout-replace (layout places)
  "Return LAYOUT with each window replaced by its associate in PLACES."
  (if (windowp layout)
      (alist-get layout places)
    `(,(car layout) ,(cadr layout)
      ,@(mapcar (pcase-lambda (`(,pixels . ,child))
                  (cons pixels (window--layout-replace child places)))
                (cddr layout)))))

(defun window--rotate-interactive-arg ()
  "Return interactive window argument for window rotation commands."
  (if current-prefix-arg (window-parent) (window-main-window)))

(defcustom transpose-dedicated-windows nil
  "Whether dedicated windows may be transposed.
If this is nil, functions for transposing or rotating the window layout
and functions for rotating windows will report an error when they
encounter a dedicated window.  If this is t, they handle dedicated
windows like non-dedicated ones.  Flipping the layout keeps the size of
every window and always moves dedicated ones."
  :type 'boolean
  :version "31.1"
  :group 'windows)

(defun window--layout-root (window &optional resize)
  "Return WINDOW, by default the main window, if its layout can be changed.
Signal an error unless it is a combination in the main window area.  With
RESIZE non-nil also signal an error if it holds an atomic, fixed-size or
dedicated window, whose size has to stay."
  (let ((window (window-normalize-window (or window (window-main-window))))
        windows)
    (when (window-live-p window)
      (user-error "No other windows to rearrange"))
    (when (window-atom-root window)
      (user-error "Windows of an atomic group move only together"))
    (walk-window-subtree
     (lambda (child)
       (when (window-parameter child 'window-side)
         (user-error "Side windows keep their places"))
       (when (window-live-p child) (push child windows)))
     window t)
    (when resize
      (cond
       ((seq-some #'window-atom-root windows)
        (user-error "An atomic window group cannot be turned or resized"))
       ((seq-some #'window-fixed-size-p windows)
        (user-error "A fixed-size window cannot be turned or resized"))
       ((and (not transpose-dedicated-windows) (seq-some #'window-dedicated-p windows))
        (user-error "A dedicated window stays while `transpose-dedicated-windows' is nil"))))
    window))

(defun window--rearrange (window resize transpose &rest reversed)
  "Turn the layout of WINDOW, by default the main window.
RESIZE is as in `window--layout-root', TRANSPOSE and REVERSED as in
`window--layout-turn'."
  (let ((root (window--layout-root window resize)))
    (romacs--rearrange-window-tree
     root (apply #'window--layout-turn (window--layout root) transpose reversed))))

;;;###autoload
(defun window-layout-rotate-clockwise (&optional window)
  "Rotate layout of WINDOW's child windows clockwise by 90 degrees.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, rotate clockwise
the layout of the child windows of the selected window's parent.

Recursively rotate the entire layout of WINDOW's child windows clockwise
by 90 degrees.  Do not change the selected window of WINDOW's frame.  If
you want to rotate windows within their frame's layout, consider using
`rotate-windows' instead.

Signal an error if WINDOW is not a parent window or some descendants of
WINDOW are of fixed size or atomic.  Also signal an error if
`transpose-dedicated-windows' is nil and a descendant window is
dedicated.
Parent windows inside WINDOW are made anew and lose their parameters."
  (interactive (list (window--rotate-interactive-arg)))
  (window--rearrange window t t 'vertical))

;;;###autoload
(defun window-layout-rotate-anticlockwise (&optional window)
  "Rotate layout of WINDOW's child windows counterclockwise by 90 degrees.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, rotate
counterclockwise the layout of the child windows of the selected
window's parent.

Recursively rotate the entire layout of WINDOW's child windows
counterclockwise by 90 degrees.  Do not change the selected window of
WINDOW's frame.  If you want to rotate windows within their frame's
layout, consider using `rotate-windows-back' instead.

Signal an error if WINDOW is not a parent window or one of WINDOW's
descendants is of fixed size or atomic.  Also signal an error if
`transpose-dedicated-windows' is nil and a descendant window is
dedicated.
Parent windows inside WINDOW are made anew and lose their parameters."
  (interactive (list (window--rotate-interactive-arg)))
  (window--rearrange window t t 'horizontal))

;;;###autoload
(defun window-layout-flip-leftright (&optional window)
  "Flip WINDOW's child windows horizontally.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, flip
horizontally the layout of the child windows of the selected window's
parent.

Recursively flip the layout of WINDOW's child windows so that a child
window on the right becomes a child window on the left and vice-versa.
Every window keeps its size, and an atomic window group moves as one.
Signal an error if WINDOW is not a parent window, is part of an atomic
window or has side windows.
Parent windows inside WINDOW are made anew and lose their parameters."
  (interactive (list (window--rotate-interactive-arg)))
  (window--rearrange window nil nil 'horizontal))

;;;###autoload
(defun window-layout-flip-topdown (&optional window)
  "Flip WINDOW's child windows vertically.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, flip vertically
the layout of the child windows of the selected window's parent.

Recursively flip the layout of WINDOW's child windows so that a child
window on the top becomes a child window on the bottom and vice-versa.
Every window keeps its size, and an atomic window group moves as one.
Signal an error if WINDOW is not a parent window, is part of an atomic
window or has side windows.
Parent windows inside WINDOW are made anew and lose their parameters."
  (interactive (list (window--rotate-interactive-arg)))
  (window--rearrange window nil nil 'vertical))

;;;###autoload
(defun window-layout-transpose (&optional window)
  "Transpose child windows of WINDOW.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, transpose the
layout of the child windows of the selected window's parent.

Recursively reorganize WINDOW's child windows so that each horizontal
split becomes a vertical split and vice versa.  Signal an error if
WINDOW is not a parent window or one of WINDOW's descendants is of fixed
size or atomic.  Also signal an error if `transpose-dedicated-windows'
is nil and a descendant window is dedicated.
Parent windows inside WINDOW are made anew and lose their parameters."
  (interactive (list (window--rotate-interactive-arg)))
  (window--rearrange window t t))

(defcustom rotate-windows-change-selected t
  "Whether rotating windows will change the selected window.
If this is nil, `rotate-windows' and `rotate-windows-back' do not change
a frame's selected window.  Otherwise, the new selected window will be
the window that appears at the location of the previously selected
window."
  :type 'boolean
  :version "31.1"
  :group 'windows)

;;;###autoload
(defun rotate-windows (&optional window reverse)
  "Rotate child windows of WINDOW in cyclic ordering.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, rotate the child
windows of the selected window's parent.

Optional argument REVERSE non-nil means to rotate windows backwards, in
reverse cyclic order.  Signal an error if WINDOW is not a parent window
or some descendants of WINDOW are of fixed size or atomic.  Also signal
an error if `transpose-dedicated-windows' is nil and a descendant window
is dedicated.

Rotating windows leaves the way a frame layout has been produced via
splitting, deleting and resizing windows unaltered.  It only \"moves\"
windows within that layout such that the space formerly occupied by any
window is now occupied by the window preceding (following if REVERSE is
non-nil) it in the cycling ordering.  Parent windows inside WINDOW
are made anew and lose their parameters.

If you want to rotate the entire layout of windows, consider using the
function `window-layout-rotate-clockwise' instead.  If you want to
rotate a layout twice in a row in order to have a window on the bottom
appear on the top and a window on the right appear on the left (or
vice-versa), consider running `window-layout-flip-leftright' and
`window-layout-flip-topdown' instead."
  (interactive (list (window--rotate-interactive-arg)))
  (let* ((root (window--layout-root window t))
         (frame (window-frame root))
         (layout (window--layout root))
         (windows (seq-filter #'windowp (flatten-tree layout)))
         (rotated (if reverse
                      (append (cdr windows) (list (car windows)))
                    (append (last windows) (butlast windows))))
         (places (seq-mapn #'cons windows rotated))
         (selected (and rotate-windows-change-selected
                        (alist-get (frame-selected-window frame) places))))
    (romacs--rearrange-window-tree root (window--layout-replace layout places))
    (when selected (set-frame-selected-window frame selected))))

;;;###autoload
(defun rotate-windows-back (&optional window)
  "Rotate child windows of WINDOW backwards in cyclic ordering.
WINDOW must be a parent window and defaults to the main window of the
selected frame.  Interactively, with a prefix argument, rotate backwards
the child windows of the selected window's parent.

Signal an error if WINDOW is not a parent window or descendants of
WINDOW are of fixed size or atomic.  Also signal an error if
`transpose-dedicated-windows' is nil and a descendant window is
dedicated.

Rotating windows backwards leaves the way a frame layout has been
produced via splitting, deleting and resizing windows unaltered.  It
only \"moves\" windows within that layout such that the space formerly
occupied by any window is now occupied by the window following it in
the cycling ordering.  Parent windows inside WINDOW
are made anew and lose their parameters.

If you want to rotate the entire layout of windows backwards, consider
using the function `window-layout-rotate-anticlockwise' instead.  If you
want to rotate a layout backwards twice in a row, consider running
`window-layout-flip-leftright' and `window-layout-flip-topdown'
instead."
  (interactive (list (window--rotate-interactive-arg)))
  (rotate-windows window t))

;;;###autoload
(defun merge-frames (&optional frame1 frame2 vertical)
  "Merge the main window of FRAME2 into FRAME1.
Split the main window of FRAME1 and make the new window display the main
window of FRAME2.  Both FRAME1 and FRAME2 must be live frames.  FRAME1
defaults to the selected frame and FRAME2 to the frame that follows FRAME1
in the frame list.
If VERTICAL is non-nil, make the new window below the old main window of
FRAME1.  Otherwise, make the new window on the right of FRAME1's main
window.  Interactively, VERTICAL is the prefix argument, FRAME1 is the
selected frame and FRAME2 is the frame following FRAME1 in the frame
list.  Delete FRAME2 if the merge completed successfully and return
FRAME1."
  (interactive "i\ni\nP")
  (let* ((frame1 (window-normalize-frame frame1))
         (frame2 (or (if frame2
                         (window-normalize-frame frame2)
                       (next-frame frame1))
                     (user-error "Cannot find frame to merge"))))
    (window-state-put
     ;; Source window on frame2.
     (window-state-get (window-main-window frame2))
     ;; Make new window on frame1.
     (split-window (window-main-window frame1) nil (not vertical)))
    (delete-frame frame2)
    frame1))

;;;###autoload
(defun window-get-split-combination (window arg)
  "Return window combination suitable for `split-frame'.

WINDOW is the main window in which the combination should be derived.
ARG is the argument passed to `split-frame'.  Return a
combination of windows `split-frame' is considered to split off."
  (let* ((reverse (< arg 0))
	 ;; This is where the pivot window is.
         (total-window-count (window-child-count window))
	 (pivot-window-pos (- (if reverse
				  (+ total-window-count arg)
				arg)
                              1))
	 (pivot-window (window-child window))
	 (active-window (frame-selected-window window))
         ;; If FRAME's selected window is on the left side of the
         ;; pivot window.
	 (active-window-on-left (eq pivot-window active-window)))
    ;; We want the 2nd level window that the active window is a
    ;; part of.
    (while (not (eq (window-parent active-window) window))
      (setq active-window (window-parent active-window)))

    ;; Now we need to find the pivot window
    (dotimes (_ pivot-window-pos)
      (setq pivot-window (window-next-sibling pivot-window))
      (when (eq active-window pivot-window)
	(setq active-window-on-left t)))

    ;; Now we have pivot-window set, and we just need to
    ;; combine.  We want to split away all windows from the
    ;; side of the pivot that doesn't contain the active
    ;; window.
    (let* ((first (window-child window))
	   (last (window-last-child window))
	   (next-pivot-sib (window-next-sibling pivot-window))
	   (right-comb (if (eq next-pivot-sib last)
			   last
			 (combine-windows next-pivot-sib last)))
	   (left-comb (if (eq first pivot-window)
			  first
			(combine-windows first pivot-window))))
      (if active-window-on-left right-comb left-comb))))

;;;###autoload
(defun split-frame (&optional frame arg)
  "Split windows of specified FRAME into two separate frames.
FRAME must be a live frame and defaults to the selected frame.  ARG
specifies the number of windows to consider for splitting and defaults
to 1.  Interactively, ARG is the prefix argument.

First divide the child windows of FRAME's main window into two parts.
The first part includes the first ARG child windows if ARG is positive,
or -ARG last windows if it's negative.  The second part includes the
remaining child windows of FRAME's main window.  Then clone into a
newly-created frame each of the windows of the part which does not
include FRAME's selected window and delete those windows from FRAME.

Signal an error if ARG is either zero or not a number, if FRAME's main
window is live or does not have more child windows than specified by the
absolute value of ARG.  Return the new frame."
  (interactive "i\nP")
  (let* ((frame (window-normalize-frame frame))
         ;; MAIN is FRAME'S main window.
         (main (window-main-window frame))
	 (total-window-count (window-child-count main))
	 (arg (or arg 1)))
    (cond
     ((window-live-p main)
      (user-error "Cannot split frame with only one window"))
     ((or (not (numberp arg)) (zerop arg))
      (user-error "Invalid ARG %s for splitting frame" arg))
     ((>= (abs arg) total-window-count)
      (user-error "ARG %s exceeds number of windows %s that can be split off"
		  (abs arg) (1- total-window-count)))
     (t
      (let ((comb (window-get-split-combination main arg)))
        (window-state-put (window-state-get comb)
			  (window-main-window (make-frame)))
        (delete-window comb))))))

(provide 'window-x)
;;; window-x.el ends here
