;;; vc-file-row.el --- A changed file as one row  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; How Romacs says that a file changed: its status, its path, the lines
;; added and removed and a bar of them.  The change views head a file's
;; section with it and an agent's chat ends a turn with it.  An entry is a
;; plist as `change-files' gives it: :file, :status, :added, :deleted, :old
;; when it moved, :binary.  Layout is independent of the view.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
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

(defface vc-change-added '((t :inherit romacs-ui-success :weight normal))
  "Added: a status glyph, a count, a bar's part." :group 'vc-change)

(defface vc-change-removed '((t :inherit romacs-ui-error :weight normal))
  "Removed: a status glyph, a count, a bar's part." :group 'vc-change)

(defface vc-change-modified '((t :inherit warning :weight normal))
  "A modified file's status glyph." :group 'vc-change)

(defface vc-change-moved '((t :inherit font-lock-keyword-face))
  "A renamed or copied file's status glyph." :group 'vc-change)

(cl-defstruct (vc-file-rows (:constructor vc-file-rows--make) (:copier nil))
  "How the rows of a group of files are laid out.
LARGEST is their bars' scale and WIDTH the columns their text pads a path to.
PATH is the longest path's width, COUNTS the signed widths (PLUS . MINUS),
BARS the glyphs of the longest bar.  LAYOUT is how they are drawn now, as
`vc-file-rows-layout-in' says."
  largest width path counts bars layout)

(defun vc-file-row--plus (added deleted width)
  "How many of WIDTH blocks to give ADDED, leaving one for DELETED if needed."
  (max (min 1 added) (min (- width (min 1 deleted)) (round (* width added) (+ added deleted)))))

(defun vc-file-row-bar (added deleted width)
  "A bar of WIDTH blocks, one per nonempty side at least, or none if too narrow."
  (if (or (zerop (+ added deleted)) (< width (+ (min 1 added) (min 1 deleted)))) ""
    (let ((plus (vc-file-row--plus added deleted width)))
      (concat (propertize (apply #'concat (make-list plus vc-change-bar-glyph)) 'face 'vc-change-added)
              (propertize (apply #'concat (make-list (- width plus) vc-change-bar-glyph)) 'face 'vc-change-removed)))))

(defun vc-file-row-counts (added deleted &optional widths)
  "ADDED and DELETED as `+N −M', flush right in WIDTHS (PLUS . MINUS)."
  (concat (propertize (string-pad (format "+%d" added) (or (car widths) 0) nil t) 'face 'vc-change-added) " "
          (propertize (string-pad (format "−%d" deleted) (or (cdr widths) 0) nil t) 'face 'vc-change-removed)))

(defun vc-file-row--shown-name (name)
  "The file NAME with its control characters as their pictures, a line break
as ␊: it would end its row.  An escape could be what another name says."
  (replace-regexp-in-string (rx (any (0 . 31) 127))
                            (lambda (c) (string (if (equal c "\C-?") ?␡ (+ ?␀ (aref c 0)))))
                            name t t))

(defun vc-file-row-path (entry)
  "ENTRY's path as its line shows it, its old one first when it moved."
  (let ((old (plist-get entry :old)) (file (vc-file-row--shown-name (plist-get entry :file))))
    (if old (concat (propertize (concat (vc-file-row--shown-name old) " → ") 'face 'shadow) file)
      file)))

(defun vc-file-row--bar-length (added deleted largest &optional limit)
  "Scale ADDED and DELETED against LARGEST, with LIMIT blocks available."
  (let ((room (or limit 10)) (least (+ (min 1 added) (min 1 deleted))))
    (if (< room least) 0 (max least (round (* room (+ added deleted)) (if limit largest (max 10 largest)))))))

(defun vc-file-row--stats (entry rows part)
  "ENTRY's aligned counts and bar in ROWS, or nil.  PART is as in `vc-file-row'."
  (let ((added (plist-get entry :added)) (deleted (plist-get entry :deleted)))
    (cond ((plist-get entry :binary) (propertize "binary" 'face 'shadow))
          (added (let ((width (vc-file-row--bar-length added deleted (vc-file-rows-largest rows))))
                   (concat (vc-file-row-counts added deleted (vc-file-rows-counts rows)) " "
                           (funcall part 'bar (vc-file-row-bar added deleted width))))))))

(defun vc-file-row-icon (entry)
  "The icon of ENTRY's file or directory, or nil while the vc views show no glyphs."
  (when (romacs-icons-p 'vc)
    (let ((file (plist-get entry :file)))
      (if (string-suffix-p "/" file) (romacs-icons-for-directory file) (romacs-icons-for-file file)))))

(defun vc-file-row-drawn-status (entry status)
  "What to draw in place of STATUS, that part of ENTRY's row: its icon, a
space and STATUS in its face, or nil while the vc views show no glyphs."
  (when-let* ((icon (vc-file-row-icon entry)))
    (concat icon " " (propertize (substring-no-properties status) 'face (get-text-property 0 'face status)))))

(defun vc-file-row (entry rows &optional fits)
  "ENTRY's icon, status, path, counts and bar, aligned and scaled with ROWS.
With FITS the `vc-file-part' of its text is `path', `pad' or `bar' where
`vc-file-row-cuts' can shorten it, and `status' where its icon, left out then,
is to be drawn, by `vc-file-row-drawn-status'.  With FITS `inline' the icon
stays in the text."
  (let* ((status (assq (plist-get entry :status) vc-change-status-glyphs))
         (part (if fits (lambda (name text) (propertize text 'vc-file-part name)) (lambda (_name text) text)))
         (path (vc-file-row-path entry)) (icon (and (not (eq fits t)) (vc-file-row-icon entry)))
         (stats (vc-file-row--stats entry rows part)))
    (concat (and icon (concat icon " "))
            (funcall part 'status (propertize (or (nth 1 status) " ") 'face (nth 2 status))) " "
            (funcall part 'path path)
            (and stats (funcall part 'pad (make-string (max 1 (- (vc-file-rows-width rows) (string-width path))) ?\s)))
            stats)))

(defun vc-file-row-largest (files)
  "The most lines any of FILES changed."
  (apply #'max 1 (mapcar (lambda (f) (+ (or (plist-get f :added) 0) (or (plist-get f :deleted) 0))) files)))

;;;; Rows too long for their window

;; A row's text never depends on a window, so point and marks in it stay as
;; one changes.  What is too long there is drawn shorter instead.

(defconst vc-file-row--bar-columns 2
  "The columns to leave a bar's glyph: many a font draws it wider than one.")

(defconst vc-file-row--bar-least 3
  "The glyphs the longest bar keeps while paths can still give way.")

(defconst vc-file-row--path-least 24
  "The columns the paths keep, their gap too, while bars can still give way.")

(defconst vc-file-row--name-least 4
  "The columns each of a moved file's two names needs to be told at all.")

(defconst vc-file-row--name-fair 12
  "The columns the old name keeps, up to a third, where the new one is cut too.")

(defconst vc-file-row--lead 4 "The columns before a row's path: its icon and status.")

(defun vc-file-row--bar-of (entry largest)
  "The glyphs of ENTRY's bar, scaled against LARGEST."
  (if-let* (((not (plist-get entry :binary))) (added (plist-get entry :added)))
      (vc-file-row--bar-length added (plist-get entry :deleted) largest)
    0))

(defun vc-file-rows (files)
  "How FILES' rows are laid out."
  (let ((largest (vc-file-row-largest files)) (path 0) (plus 0) (minus 0) (bars 0))
    (dolist (file files)
      (setq path (max path (string-width (vc-file-row-path file)))
            bars (max bars (vc-file-row--bar-of file largest)))
      (when (or (plist-get file :added) (plist-get file :binary))
        ;; The word "binary" fits the six columns of the smallest pair.
        (setq plus (max plus (1+ (length (number-to-string (or (plist-get file :added) 0)))))
              minus (max minus (1+ (length (number-to-string (or (plist-get file :deleted) 0))))))))
    (vc-file-rows--make :largest largest :width (min 72 (+ 2 path)) :path path
                        :counts (when (> plus 0) (cons plus minus)) :bars bars)))

(defun vc-file-row-layout (room path counts bars)
  "How a group's rows are drawn in ROOM columns, from where their paths start:
\(COLUMN BARS BARE), their counts at COLUMN, past the longest path where all
fits, the longest bar scaled to BARS glyphs, and a path without counts in BARE
columns.  PATH and COUNTS are the columns of the longest of each, BARS the
longest bar's glyphs.
The bars give way first, to `vc-file-row--bar-least', then the paths, to
`vc-file-row--path-least', then the bars, then the paths, to an ellipsis and a
space: the counts never do."
  (let* ((whole (+ path (if (zerop counts) 0 2)))
         (space (- room counts))
         (bars-beside (lambda (column) (max 0 (/ (- space column) vc-file-row--bar-columns))))
         (bars (min bars
                    (max vc-file-row--bar-least (funcall bars-beside whole))
                    (funcall bars-beside (min whole vc-file-row--path-least)))))
    (list (min whole (max 2 (- space (* vc-file-row--bar-columns bars)))) bars (max 1 (min path room)))))

(defun vc-file-rows-layout-in (rows columns)
  "How ROWS are drawn in COLUMNS, as `vc-file-row-layout' says."
  (let ((counts (vc-file-rows-counts rows)))
    (vc-file-row-layout (- columns vc-file-row--lead) (vc-file-rows-path rows)
                        (if counts (+ 2 (car counts) (cdr counts)) 0) (vc-file-rows-bars rows))))

(defun vc-file-row--elided (name width)
  "The part of NAME to draw as an ellipsis for it to fit in WIDTH columns,
\(FROM . TO), its middle, or all where no more fits; nil when it fits."
  (when-let* ((part (romacs-truncate-middle-part name width)))
    (if (<= width (string-width (truncate-string-ellipsis))) (cons 0 (length name)) part)))

(defun vc-file-row--path-cuts (entry width)
  "The parts of ENTRY's path to draw as an ellipsis for it to fit in WIDTH
columns: its old one's when it moved, then its new one's too, or one in all
where that has no room for both."
  (let* ((old (and (plist-get entry :old) (vc-file-row--shown-name (plist-get entry :old))))
         (file (vc-file-row--shown-name (plist-get entry :file))) (path (vc-file-row-path entry))
         (room (- width 3)))            ; Without the arrow.
    (cond ((<= (string-width path) width) nil)
          ((or (null old) (< room (* 2 vc-file-row--name-least))) (list (vc-file-row--elided path width)))
          (t (let* ((left (- room (string-width file)))
                    (first (min (string-width old)
                                (if (>= left vc-file-row--name-least) left
                                  (max vc-file-row--name-least (min vc-file-row--name-fair (/ room 3))))))
                    (after (+ (length old) 3)))
               (delq nil (list (vc-file-row--elided old first)
                               (when-let* ((cut (vc-file-row--elided file (- room first))))
                                 (cons (+ after (car cut)) (+ after (cdr cut)))))))))))

(defun vc-file-row--bar-cut (entry rows bars)
  "The part of ENTRY's bar to leave out where the longest of ROWS has BARS
glyphs, (FROM . TO), or nil: its middle, as much added as was."
  (let* ((largest (vc-file-rows-largest rows)) (length (vc-file-row--bar-of entry largest))
         (longest (vc-file-rows-bars rows)))
    (when (and (> length 0) (< bars longest))
      (let* ((added (plist-get entry :added)) (deleted (plist-get entry :deleted))
             (fits (vc-file-row--bar-length added deleted largest bars))
             (plus (if (zerop fits) 0 (vc-file-row--plus added deleted fits))))
        (when (< fits length)
          (cons (* plus (length vc-change-bar-glyph))
                (* (- length (- fits plus)) (length vc-change-bar-glyph))))))))

(defun vc-file-row-cuts (entry rows before)
  "How ENTRY's row, BEFORE columns into its line, is drawn as ROWS are now:
a list of (PART FROM TO . DISPLAY), the text of `vc-file-part' PART from
FROM to TO, nil its end, having that `display'.  The counts are aligned by
their column, not by blanks: a font may draw a moved file's arrow wider."
  (pcase-let* ((`(,column ,bars ,bare) (vc-file-rows-layout rows))
               (counted (or (plist-get entry :added) (plist-get entry :binary))))
    `(,@(mapcar (lambda (range) `(path ,(car range) ,(cdr range) . ,(truncate-string-ellipsis)))
                (vc-file-row--path-cuts entry (if counted (max 1 (- column 2)) bare)))
      ,@(when counted
          `((pad 0 nil . (space :align-to ,(+ before vc-file-row--lead column)))))
      ,@(when-let* ((range (vc-file-row--bar-cut entry rows bars)))
          `((bar ,(car range) ,(cdr range) . ""))))))

(defun vc-file-row-fit (entry rows before beg end &optional text)
  "Apply ENTRY's cuts in ROWS to BEG..END of TEXT or the current buffer.
BEFORE is as in `vc-file-row-cuts'.  Return the start of a shortened path."
  (let (path)
    (pcase-dolist (`(,part ,from ,to . ,display) (vc-file-row-cuts entry rows before))
      (when-let* ((start (text-property-any beg end 'vc-file-part part text)))
        (put-text-property (+ start from) (if to (+ start to) (next-single-property-change start 'vc-file-part text end))
                           'display display text)
        (when (eq part 'path) (setq path start))))
    path))

(provide 'vc-file-row)
;;; vc-file-row.el ends here
