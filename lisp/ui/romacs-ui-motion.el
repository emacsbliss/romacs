;;; romacs-ui-motion.el --- Reusable GPU motion: sweeps, beacons  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Small animated touches any buffer inserts, drawn by the GPU over real
;; text (lisp/ui/romacs-animate.el's overlaid kinds) so no Lisp runs per
;; frame, in root windows and in floating child frames alike:
;;
;;   `romacs-ui-rule-sweep-insert'  a rule a band of light runs along
;;   `romacs-ui-beacon-insert'      a status dot, pulsing while live, else still
;;
;; Each anchors on a character it inserted (a block it marks with the text
;; property `romacs-ui-motion'), never on a stretch: the GPU finds the
;; block by that character.  The inserted text is the still frame a
;; display without a GPU shows: a row of `─', a `●'.  A buffer
;; redrawn from scratch loses the block, and its animation draws nothing
;; until the block is inserted again under the same ID.  An animation
;; stops with its buffer.

;;; Code:

(require 'cl-lib)
(require 'romacs-animate)
(require 'romacs-ui)

(defvar-local romacs-ui-motion--epochs nil
  "This buffer's animations' epochs, an alist (ID . EPOCH): a new one
restarts the motion of a one-shot sweep or flash.")

(defun romacs-ui-motion-epoch (id)
  "Animation ID's epoch in the current buffer, 1 until it is bumped."
  (or (alist-get id romacs-ui-motion--epochs nil nil #'equal) 1))

(defun romacs-ui-motion--bump (id)
  "Start animation ID's motion over: its epoch, in its buffer, plus one."
  (when-let* ((buffer (romacs-animate-buffer id)))
    (with-current-buffer buffer
      (setf (alist-get id romacs-ui-motion--epochs nil nil #'equal) (1+ (romacs-ui-motion-epoch id))))
    (romacs-animate-refresh id)))

(defun romacs-ui-motion--face (face default)
  "FACE when it is a face symbol, else DEFAULT: the display takes symbols."
  (if (and face (symbolp face) (facep face)) face default))

(defun romacs-ui-motion--anchored-p (marker id)
  "Whether the block ID inserted still starts at MARKER."
  (and (marker-buffer marker) (equal (get-text-property marker 'romacs-ui-motion) id)))

(defun romacs-ui-motion-start (id marker cols rows kind-fn &optional anchor-fn)
  "Animate ID over the COLS by ROWS block starting at MARKER, its kind
what KIND-FN returns for an epoch (see `romacs-animate-start').  The
block shows while ANCHOR-FN, given MARKER, says so: by default while the
text there is still the block ID inserted (`romacs-ui-motion--anchored-p')."
  (let ((anchored (or anchor-fn (lambda (m) (romacs-ui-motion--anchored-p m id)))))
    (romacs-animate-start
     id (marker-buffer marker) 30 #'ignore
     (lambda (_window)
       (when (funcall anchored marker)
         (list :start (marker-position marker) :cols cols :rows rows
               :kind (funcall kind-fn (romacs-ui-motion-epoch id))))))))

(defun romacs-ui-motion-stop (id)
  "Stop animation ID and forget its epoch."
  (when-let* ((buffer (romacs-animate-buffer id)))
    (with-current-buffer buffer
      (setq romacs-ui-motion--epochs (cl-remove id romacs-ui-motion--epochs :key #'car :test #'equal))))
  (romacs-animate-stop id))

(defun romacs-ui-motion--insert-block (id text)
  "Insert TEXT at point marked as ID's block; return a marker at its start."
  (let ((start (point)))
    (insert (propertize text 'romacs-ui-motion id))
    (copy-marker start t)))

;;;; Rule sweep, beacon

(defun romacs-ui-motion--room ()
  "The columns from point to the edge of the window showing this buffer."
  (let ((window (or (get-buffer-window (current-buffer) t) (selected-window))))
    (max 1 (- (window-body-width window) (current-column) 1))))

(cl-defun romacs-ui-rule-sweep-insert (id &key cols face accent-face looping)
  "Insert COLS `─' (by default to the window's edge) at point as animation
ID, a rule in FACE (`romacs-ui-rule') a band of ACCENT-FACE light
\(`romacs-ui-rule-accent') runs along: once, or over and over when
LOOPING.  `romacs-ui-rule-sweep-trigger' runs a one-shot one again.  Return ID."
  (let* ((cols (or cols (romacs-ui-motion--room)))
         (face (romacs-ui-motion--face face 'romacs-ui-rule))
         (accent (romacs-ui-motion--face accent-face 'romacs-ui-rule-accent))
         (marker (romacs-ui-motion--insert-block id (propertize (make-string cols ?─) 'face face))))
    (romacs-ui-motion-start id marker cols 1
                            (lambda (epoch) (list 'rule-sweep epoch face accent (and looping t))))
    id))

(defun romacs-ui-rule-sweep-trigger (id)
  "Run sweep ID's band of light along its rule again, from the start."
  (romacs-ui-motion--bump id))

(cl-defun romacs-ui-beacon-insert (id &key face still)
  "Insert a `●' at point as animation ID, a dot pulsing in FACE
\(`romacs-ui-beacon' by default): a live state's.  STILL makes it the
same GPU dot at rest, never pulsing, for a settled or idle state; it asks
for no frames.  Return ID."
  (let ((face (romacs-ui-motion--face face 'romacs-ui-beacon)))
    (romacs-ui-motion-start id (romacs-ui-motion--insert-block id (propertize "●" 'face face)) 1 1
                            (lambda (epoch) (list 'beacon epoch face)))
    (when still (romacs-animate-pause id))
    id))

(provide 'romacs-ui-motion)
;;; romacs-ui-motion.el ends here
