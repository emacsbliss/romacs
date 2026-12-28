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

(require 'cl-lib)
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

(defun vc-file-row--bar-length (added deleted largest)
  "The glyphs of the bar of ADDED and DELETED lines, ten for LARGEST."
  (let ((total (+ added deleted)))
    (if (zerop total) 0 (max 1 (round (* 10 (/ total (float (max 10 largest)))))))))

(defun vc-file-row--stats (entry largest part)
  "ENTRY's counts and a bar scaled against at least 10 lines or LARGEST.
PART is as in `vc-file-row'."
  (let ((added (plist-get entry :added)) (deleted (plist-get entry :deleted)))
    (cond ((plist-get entry :binary) (propertize "binary" 'face 'shadow))
          (added (concat (vc-file-row-counts added deleted) " "
                         (funcall part 'bar (vc-file-row-bar added deleted (vc-file-row--bar-length added deleted largest))))))))

(defun vc-file-row (entry width largest &optional fits)
  "ENTRY's row: its icon, status, and path padded to WIDTH, then its counts
and bar, scaled against LARGEST.  With FITS the `vc-file-part' of its text is
`path', `pad' or `bar' where `vc-file-row-cuts' can shorten it."
  (let* ((status (assq (plist-get entry :status) vc-change-status-glyphs))
         (part (if fits (lambda (name text) (propertize text 'vc-file-part name)) (lambda (_name text) text)))
         (file (plist-get entry :file)) (path (vc-file-row-path entry))
         (icon (and (romacs-icons-p 'vc)
                    (if (string-suffix-p "/" file) (romacs-icons-for-directory file) (romacs-icons-for-file file)))))
    (concat (and icon (concat icon " "))
            (propertize (or (nth 1 status) " ") 'face (nth 2 status)) " "
            (funcall part 'path path)
            (funcall part 'pad (make-string (max 1 (- width (string-width path))) ?\s))
            (vc-file-row--stats entry largest part))))

(defun vc-file-row-width (files)
  "The column FILES' counts align to: past the longest path, within reason."
  (min 72 (+ 2 (apply #'max 0 (mapcar (lambda (f) (string-width (vc-file-row-path f))) files)))))

(defun vc-file-row-largest (files)
  "The most lines any of FILES changed."
  (apply #'max 1 (mapcar (lambda (f) (+ (or (plist-get f :added) 0) (or (plist-get f :deleted) 0))) files)))

;;;; Rows too long for their window

;; A row's text never depends on a window, so point and marks in it stay as
;; one changes.  What is too long there is drawn shorter instead.

(cl-defstruct (vc-file-rows (:constructor vc-file-rows--make) (:copier nil))
  "How the rows of a group of files are laid out.
LARGEST is their bars' scale and WIDTH the column their counts align to.
PATH, COUNTS and STATS are the columns of the longest path, the longest
counts, and the longest counts with their bar.  CUT is how they are drawn
now, as `vc-file-rows-cut-for' says."
  largest width path counts stats cut)

(defconst vc-file-row--bar-columns 2
  "The columns to leave a bar's glyph: many a font draws it wider than one.")

(defconst vc-file-row--lead 4 "The columns before a row's path: its icon and status.")

(defun vc-file-row--counts-width (entry)
  "The columns of ENTRY's counts and the space after them."
  (let ((added (plist-get entry :added)) (deleted (plist-get entry :deleted)))
    (cond ((plist-get entry :binary) 6)
          (added (+ 4 (length (number-to-string added)) (length (number-to-string deleted))))
          (t 0))))

(defun vc-file-row--bar-of (entry largest)
  "The glyphs of ENTRY's bar, scaled against LARGEST."
  (if-let* (((not (plist-get entry :binary))) (added (plist-get entry :added)))
      (vc-file-row--bar-length added (plist-get entry :deleted) largest)
    0))

(defun vc-file-rows (files &optional largest)
  "How FILES' rows are laid out, their bars scaled against LARGEST, by
default the most lines one of them changed."
  (let ((largest (or largest (vc-file-row-largest files))) (path 0) (counts 0) (stats 0))
    (dolist (file files)
      (let ((count (vc-file-row--counts-width file)))
        (setq path (max path (string-width (vc-file-row-path file)))
              counts (max counts count)
              stats (max stats (+ count (* vc-file-row--bar-columns (vc-file-row--bar-of file largest)))))))
    (vc-file-rows--make :largest largest :width (min 72 (+ 2 path)) :path path :counts counts :stats stats)))

(defun vc-file-rows-cut-for (rows columns)
  "How ROWS are drawn in COLUMNS: nil, whole, or (COLUMN . COLUMNS), their
counts aligned to COLUMN.  The paths give way first, to 24 columns, then
the bars, then the paths again: the counts stay whole."
  (let ((room (- columns vc-file-row--lead)) (width (vc-file-rows-width rows)))
    (unless (<= (+ (max width (1+ (vc-file-rows-path rows))) (vc-file-rows-stats rows)) room)
      (cons (min width (max 4 (min 24 (- room (vc-file-rows-counts rows))) (- room (vc-file-rows-stats rows))))
            columns))))

(defun vc-file-row--elided (name width)
  "The part of NAME to draw as an ellipsis for it to fit in WIDTH columns,
\(FROM . TO), its middle; nil when it fits."
  (let ((cut (romacs-truncate-middle name width)))
    (unless (equal cut name)
      (let ((from (1- (abs (compare-strings name nil nil cut nil nil)))))
        (cons from (- (length name) (max 0 (- (length cut) from (length (truncate-string-ellipsis))))))))))

(defun vc-file-row--path-cuts (entry width)
  "The parts of ENTRY's path to draw as an ellipsis for it to fit in WIDTH
columns, one in each of its two when it moved."
  (let ((old (plist-get entry :old)) (file (plist-get entry :file)))
    (cond ((<= (string-width (vc-file-row-path entry)) width) nil)
          ((null old) (list (vc-file-row--elided file width)))
          (t (let* ((room (- width 3))  ; The arrow's.
                    (first (min (string-width old) (max (- room (string-width file)) (/ room 2))))
                    (after (+ (length old) 3)))
               (delq nil (list (vc-file-row--elided old first)
                               (when-let* ((cut (vc-file-row--elided file (- room first))))
                                 (cons (+ after (car cut)) (+ after (cdr cut)))))))))))

(defun vc-file-row--bar-cut (entry largest room)
  "The part of ENTRY's bar, scaled against LARGEST, to leave out for it to
fit in ROOM columns, (FROM . TO), or nil: its middle, as much added as was."
  (let* ((length (vc-file-row--bar-of entry largest)) (fits (min length (max 0 (/ room vc-file-row--bar-columns)))))
    (when (< fits length)
      (let* ((added (plist-get entry :added)) (share (/ added (float (+ added (plist-get entry :deleted)))))
             (plus (min (round (* fits share)) (round (* length share)))))
        (cons (* plus (length vc-change-bar-glyph))
              (* (- length (- fits plus)) (length vc-change-bar-glyph)))))))

(defun vc-file-row-cuts (entry rows before)
  "How ENTRY's row, BEFORE columns into its line, is drawn as ROWS are now:
a list of (PART FROM TO . DISPLAY), the text of `vc-file-part' PART from
FROM to TO, nil its end, having that `display'."
  (when-let* ((cut (vc-file-rows-cut rows)))
    (let ((column (car cut)))
      `(,@(mapcar (lambda (range) `(path ,(car range) ,(cdr range) . ,(truncate-string-ellipsis)))
                  (vc-file-row--path-cuts entry (- column 2)))
        (pad 0 nil . (space :align-to ,(+ before vc-file-row--lead column)))
        ,@(when-let* ((range (vc-file-row--bar-cut entry (vc-file-rows-largest rows)
                                                   (- (cdr cut) vc-file-row--lead column (vc-file-row--counts-width entry)))))
            `((bar ,(car range) ,(cdr range) . "")))))))

(provide 'vc-file-row)
;;; vc-file-row.el ends here
