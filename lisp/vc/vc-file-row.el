;;; vc-file-row.el --- A changed file as one row  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; How Romacs says that a file changed: its status, its path, the lines
;; added and removed and a bar of them.  The change views head a file's
;; section with it and an agent's chat ends a turn with it.  An entry is a
;; plist as `change-files' gives it: :file, :status, :added, :deleted, :old
;; when it moved, :binary.  Nothing here knows a buffer or a repository.

;;; Code:

(require 'romacs-icons)
(require 'romacs-truncate)
(require 'romacs-ui-faces)

(defcustom vc-change-status-glyphs
  '((added "A" vc-change-added) (modified "M" vc-change-modified)
    (deleted "D" vc-change-removed) (renamed "R" vc-change-moved)
    (copied "C" vc-change-moved) (typechange "T" vc-change-modified)
    (unmerged "U" error) (untracked "?" shadow))
  "Each file status's glyph in a change view: (STATUS GLYPH FACE)."
  :type '(repeat (list symbol string face)) :group 'vc-change)

(defcustom vc-change-bar-glyph "■"
  "The glyph diffstat bars are drawn with."
  :type 'string :group 'vc-change)

(defface vc-change-added '((t :inherit success :weight normal))
  "Added: a status glyph, a count, a bar's part." :group 'vc-change)

(defface vc-change-removed '((t :inherit error :weight normal))
  "Removed: a status glyph, a count, a bar's part." :group 'vc-change)

(defface vc-change-modified '((t :inherit warning :weight normal))
  "A modified file's status glyph." :group 'vc-change)

(defface vc-change-moved '((t :inherit font-lock-keyword-face))
  "A renamed or copied file's status glyph." :group 'vc-change)

(defun vc-file-row-bar (added deleted width)
  "A bar of WIDTH glyphs, as much added as ADDED is of ADDED and DELETED."
  (let* ((total (+ added deleted))
         (plus (if (zerop total) 0 (round (* width (/ added (float total)))))))
    (concat (propertize (apply #'concat (make-list plus vc-change-bar-glyph)) 'face 'vc-change-added)
            (propertize (apply #'concat (make-list (- width plus) vc-change-bar-glyph)) 'face 'vc-change-removed))))

(defun vc-file-row-counts (added deleted)
  "ADDED and DELETED as `+N −M' in diff faces."
  (concat (propertize (format "+%d" added) 'face 'vc-change-added) " "
          (propertize (format "−%d" deleted) 'face 'vc-change-removed)))

(defun vc-file-row-path (entry)
  "ENTRY's path as its line shows it, its old one first when it moved."
  (if-let* ((old (plist-get entry :old)))
      (concat (propertize old 'face 'shadow) (propertize " → " 'face 'shadow) (plist-get entry :file))
    (plist-get entry :file)))

(defun vc-file-row--cut-path (entry width)
  "ENTRY's path in at most WIDTH columns: a longer one has its middle elided,
each of its two when it moved, and shows whole under the mouse."
  (let ((path (vc-file-row-path entry)) (old (plist-get entry :old)) (file (plist-get entry :file)))
    (cond ((<= (string-width path) width) path)
          ((null old) (propertize (romacs-truncate-middle file width) 'help-echo file))
          (t (let* ((room (- width 3))  ; The arrow's.
                    (first (min (string-width old) (max (- room (string-width file)) (/ room 2)))))
               (propertize (vc-file-row-path (list :old (romacs-truncate-middle old first)
                                                   :file (romacs-truncate-middle file (- room first))))
                           'help-echo (substring-no-properties path)))))))

(defconst vc-file-row--bar-columns 2
  "The columns to leave a bar's glyph: many a font draws it wider than one.")

(defun vc-file-row--bar-length (added deleted largest)
  "The glyphs of the bar of ADDED and DELETED lines, ten for LARGEST."
  (let ((total (+ added deleted)))
    (if (zerop total) 0 (max 1 (round (* 10 (/ total (float (max 10 largest)))))))))

(defun vc-file-row--stats (entry largest &optional width)
  "ENTRY's counts and a bar scaled against at least 10 lines or LARGEST, the
bar cut for both to fit in WIDTH columns (nil: any)."
  (let ((added (plist-get entry :added)) (deleted (plist-get entry :deleted)))
    (cond ((plist-get entry :binary) (propertize "binary" 'face 'shadow))
          (added (let* ((counts (vc-file-row-counts added deleted))
                        (length (vc-file-row--bar-length added deleted largest))
                        (room (and width (max 0 (/ (- width 1 (string-width counts)) vc-file-row--bar-columns)))))
                   (concat counts " " (vc-file-row-bar added deleted (if room (min room length) length))))))))

(defun vc-file-row--stats-width (entry largest)
  "The columns of ENTRY's counts and whole bar."
  (let ((added (plist-get entry :added)) (deleted (plist-get entry :deleted)))
    (cond ((plist-get entry :binary) 6)
          (added (+ 4 (length (number-to-string added)) (length (number-to-string deleted))
                    (* vc-file-row--bar-columns (vc-file-row--bar-length added deleted largest))))
          (t 0))))

(defconst vc-file-row--lead 4 "The columns before a row's path: its icon and status.")

(defun vc-file-row (entry width largest &optional columns)
  "ENTRY's row: its icon, status, and path padded to WIDTH, then its counts
and bar, scaled against LARGEST.  With COLUMNS, those a row has, a path too
long for WIDTH has its middle elided, then the bar is cut."
  (let* ((status (assq (plist-get entry :status) vc-change-status-glyphs))
         (file (plist-get entry :file)) (path (if columns (vc-file-row--cut-path entry (- width 2)) (vc-file-row-path entry)))
         (icon (and (romacs-icons-p 'vc)
                    (if (string-suffix-p "/" file) (romacs-icons-for-directory file) (romacs-icons-for-file file)))))
    (concat (and icon (concat icon " "))
            (propertize (or (nth 1 status) " ") 'face (nth 2 status)) " "
            path (make-string (max 1 (- width (string-width path))) ?\s)
            (vc-file-row--stats entry largest (and columns (- columns vc-file-row--lead width))))))

(defun vc-file-row-width (files &optional columns largest)
  "The column FILES' counts align to: past the longest path, within reason.
In rows of COLUMNS, it leaves the counts and bars, scaled against LARGEST,
their room, while the paths keep 24."
  (let ((width (min 72 (+ 2 (apply #'max 0 (mapcar (lambda (f) (string-width (vc-file-row-path f))) files))))))
    (if columns
        (min width (max 24 (- columns vc-file-row--lead
                              (apply #'max 0 (mapcar (lambda (f) (vc-file-row--stats-width f largest)) files)))))
      width)))

(defun vc-file-row-largest (files)
  "The most lines any of FILES changed."
  (apply #'max 1 (mapcar (lambda (f) (+ (or (plist-get f :added) 0) (or (plist-get f :deleted) 0))) files)))

(provide 'vc-file-row)
;;; vc-file-row.el ends here
