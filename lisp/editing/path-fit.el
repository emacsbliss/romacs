;;; path-fit.el --- Rows that end in a path, cut in its middle  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A list whose rows end in a file's path gives it through `path-fit-text'
;; and calls `path-fit-setup' in its mode.  A path that passes the window's
;; side is then drawn with an ellipsis for directories in it, so that the
;; file's own name shows whole while that has room.  The text stays whole for
;; motion, search, sorting and copying.
;; Where lines wrap, paths are drawn whole: at once with `visual-line-mode', and
;; after `toggle-truncate-lines', which tells no one, once the list is reverted.

;;; Code:

(require 'romacs-truncate)
(require 'romacs-fit)

(defun path-fit-text (path)
  "PATH, to be drawn cut in its middle where it ends a row too long."
  (propertize path 'path-fit t))

(defun path-fit--part (path width)
  "The part of PATH, (FROM . TO), to leave out in WIDTH columns, nil if it fits.
It is one of the directories while the file's name has room, and then its start."
  (when (romacs--string-cut path width)
    (let* ((space (- width (string-width (truncate-string-ellipsis)))) (name (string-match-p "/[^/]+/?\\'" path))
           (left (and name (- space (string-width (substring path name))))))
      (cond ((null name) (romacs-truncate-middle-part path width))
            ((>= left 0) (cons (romacs--string-cut path left) name))
            (t (cons 0 (or (romacs--string-cut path (max 0 space) t) 0)))))))

(defun path-fit--draw-row (columns)
  "Draw the path that ends point's line, if one does, to fit in COLUMNS."
  (when-let* ((end (pos-eol)) (start (text-property-any (pos-bol) end 'path-fit t))
              ((= end (next-single-property-change start 'path-fit nil end))))
    (remove-list-of-text-properties start end '(display))
    (when-let* ((truncate-lines)
                (room (- columns (save-excursion (goto-char start) (current-column))))
                (part (path-fit--part (buffer-substring-no-properties start end) (max 1 room))))
      (put-text-property (+ start (car part)) (+ start (cdr part)) 'display (truncate-string-ellipsis)))))

(defun path-fit--draw (start end)
  "Draw the rows between START and END as they show, for `jit-lock-mode'."
  (let ((columns (romacs-fit-columns)))
    (save-excursion
      (goto-char start)
      (forward-line 0)
      (while (< (point) end)
        (path-fit--draw-row columns)
        (forward-line 1)))))

(defun path-fit--copied (text)
  "TEXT copied from the list, without how its rows are drawn."
  (remove-list-of-text-properties 0 (length text) '(display path-fit) text)
  text)

(defun path-fit-setup ()
  "Fit the paths of `path-fit-text' in this buffer to its windows."
  (jit-lock-register #'path-fit--draw)
  (romacs-fit-watch (lambda (_columns) (jit-lock-refontify)))
  (add-hook 'visual-line-mode-hook #'jit-lock-refontify nil t)
  (romacs-fit-draw #'ignore)                ; Each row comes fitted as it shows.
  (add-function :filter-return (local 'filter-buffer-substring-function) #'path-fit--copied))

(provide 'path-fit)
;;; path-fit.el ends here
