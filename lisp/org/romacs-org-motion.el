;;; romacs-org-motion.el --- Lights and newline transitions for Org  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Lights for styled Org buffers (`romacs-ui-glow'), and what a newline
;; commits: a `title', a `heading' or a `rule'.
;;
;; Holds no reference to `org-display-headings': callers pass narrow
;; arguments, so the dependency goes one way.

;;; Code:

(require 'romacs-glow)

(defvar-local romacs-org-motion--pending nil
  "Cons (KIND . MARKER) queued by a newline commit for `post-command-hook'.")

;;;; Lights

(defun romacs-org-motion-flash-line (enabled ms &optional face)
  "Light the current line in FACE for MS milliseconds, when ENABLED."
  (when enabled
    (romacs-ui-glow (line-beginning-position) (line-end-position) 'romacs-flash :face (or face 'romacs-ui-flash) :ms ms)))

;;;; Newline commit classifier & queue

(defun romacs-org-motion-classify-newline (beg end old-len)
  "Classify a single newline commit in BEG..END (replacing OLD-LEN chars).
Return `title', `heading', `rule', or nil."
  (when (and (zerop old-len)
             (save-excursion (goto-char beg) (search-forward "\n" end t)))
    (save-excursion
      (goto-char beg)
      (beginning-of-line)
      (let ((case-fold-search t))
        (cond
         ((looking-at-p "^[ \t]*#\\+title:[ \t]*\\S-") 'title)
         ((looking-at-p "^\\*+ +\\S-") 'heading)
         ((looking-at-p "^[ \t]*-\\{5,\\}[ \t]*$") 'rule))))))

(defun romacs-org-motion-queue-newline (beg end old-len)
  "Queue a commit transition when BEG..END inserts a newline ending a structure."
  (when-let* ((kind (romacs-org-motion-classify-newline beg end old-len)))
    (romacs-org-motion-teardown)
    (let ((bol (save-excursion (goto-char beg) (line-beginning-position))))
      (setq romacs-org-motion--pending (cons kind (copy-marker bol nil)))
      kind)))

(defun romacs-org-motion-take-pending ()
  "Pop and return any queued `(KIND . POS)' newline transition, or nil."
  (when romacs-org-motion--pending
    (pcase-let ((`(,kind . ,marker) romacs-org-motion--pending))
      (setq romacs-org-motion--pending nil)
      (let ((pos (and (marker-buffer marker) (marker-position marker))))
        (set-marker marker nil)
        (and pos (cons kind pos))))))

(defun romacs-org-motion-teardown ()
  "Forget a queued newline transition."
  (when romacs-org-motion--pending (set-marker (cdr romacs-org-motion--pending) nil))
  (setq romacs-org-motion--pending nil))

(provide 'romacs-org-motion)
;;; romacs-org-motion.el ends here
