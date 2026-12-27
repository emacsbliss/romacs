;;; tiles.el --- two windows on the same tiled page  -*- lexical-binding: t -*-

(require 'scaling-probes
         (expand-file-name "probes.el" (file-name-directory load-file-name)))

(defvar scaling-tiles-plain nil
  "When non-nil, leave the same source lines under ordinary layout.")

(defun scaling--tile-page (n)
  "Show N tiles from the middle, in two windows of different widths."
  (switch-to-buffer (get-buffer-create "*Scaling tiles*"))
  (erase-buffer)
  (setq-local word-wrap t)
  (insert "Field notes\n")
  (let ((start (point))
        (separator (propertize " " 'romacs-tile-break t)))
    (dotimes (index n)
      (insert (format "Cloud %06d" index) separator "Light rain\n"))
    (unless scaling-tiles-plain
      (put-text-property start (point) 'romacs-tiles
                         '(:min 14 :gap 12 :pad (10 . 8) :rows 2))))
  (insert "End of notes\n")
  (goto-char (/ (point-max) 2))
  (beginning-of-line)
  (delete-other-windows)
  (split-window-right 30)
  (recenter)
  (current-buffer))

(defun scaling--tile-move (key step)
  "Keep KEY's goal column from the first STEP of the run."
  (setq this-command key last-command (and (> step 0) key))
  (call-interactively key))

(provide 'scaling-tiles)
;;; tiles.el ends here
