;;; romacs-mail-search-format.el --- The rows of a mail search -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; How `romacs-mail-search-mode' (romacs-mail-search.el) shows a thread: its
;; sender, subject, why it matched, and tags, in the columns there are.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-mail)
(require 'romacs-mail-find)

(defconst romacs-mail-search--lead 13 "Columns the State and Date take, with their gaps.")
(defconst romacs-mail-search--subject-col 38 "Column where a wide row's subject starts.")
(defconst romacs-mail-search--narrow-width 88 "Columns under which a search list is narrow.")
(defconst romacs-mail-search--narrow-subject-col 20 "Column where a narrow row's subject starts.")
(defconst romacs-mail-search--state-tags '("unread" "flagged" "replied" "attachment")
  "Tags already rendered as state glyphs and hidden from tag chips.")

(defun romacs-mail-search--hidden-tags (query)
  "Return tags hidden from search chips for QUERY."
  (append romacs-mail-search--state-tags (romacs-mail-find-query-tags query)))

(defun romacs-mail-search--author (authors hit unread narrow column)
  "Fit the sender of HIT or AUTHORS before COLUMN in a NARROW or wide row.
Use the first name in narrow lists, and the heavier face when UNREAD."
  (let* ((sender (and hit (gethash "author" hit)))
         (from (and (stringp sender) (romacs-mail-split-from sender)))
         (who (if from (or (car from) (cdr from) "") authors))
         (name (if narrow (romacs-mail-find-first-name who) who)))
    (propertize (romacs-mail-truncate-width name (- column romacs-mail-search--lead 2))
                'face (if unread 'romacs-mail-author 'romacs-mail-author-read))))

(defun romacs-mail-search--narrow-p (width)
  "Whether a list WIDTH columns wide is narrow: one state glyph, short
dates and first names, the hit line before tags and counts."
  (< (or width 100) romacs-mail-search--narrow-width))

(defun romacs-mail-search--subject-and-hit (subject total hit budget narrow char-px)
  "Fit SUBJECT, message TOTAL and the excerpt of HIT in BUDGET columns.
The subject takes what it needs up to half the room (a third when NARROW),
never under 14 columns, and the hit the rest; the hit has none when that
is too short to read, the subject then all of it.  CHAR-PX is the font
cell width."
  (let* ((count (if (and (integerp total) (> total 1) (not (and narrow hit)))
                    (propertize (format " (%d)" total) 'face 'romacs-mail-count)
                  ""))
         (room (min budget (max 14 (/ budget (if narrow 3 2)))
                    (+ (string-width subject) (string-width count))))
         (hit (and hit (>= (- budget room) (if narrow 14 20)) hit))
         (room (if hit room budget)))
    (concat (romacs-mail-find-fit-subject subject count room char-px)
            (if hit (concat "  " (romacs-mail-find-excerpt hit (- budget room 2))) ""))))

(defun romacs-mail-search--format-row (raw sql-key &optional hidden width char-px hit)
  "Format RAW and SQL-KEY as a thread row WIDTH columns wide, omitting HIDDEN tags.
CHAR-PX is the font cell width.  A search HIT supplies its own author and
highlighted excerpt.  Narrow rows give up tags and count for that excerpt."
  (let* ((id (nth 0 raw))
         (newest (nth 1 raw))
         (subject (or (nth 2 raw) "(no subject)"))
         (authors (or (nth 3 raw) ""))
         (total (or (nth 4 raw) 1))
         (unread (or (nth 5 raw) 0))
         (tags (split-string (or (nth 6 raw) "") " " t))
         (attach (or (nth 7 raw) 0))
         (unread-p (or (and (integerp unread) (> unread 0)) (member "unread" tags)))
         (narrow (romacs-mail-search--narrow-p width))
         (column (if narrow romacs-mail-search--narrow-subject-col romacs-mail-search--subject-col))
         (avail (max 20 (- (or width 100) column)))
         (text (romacs-mail-find-hit-text hit 'romacs-mail-snippet))
         (chips (if (and narrow text) ""
                  (romacs-mail-format-tags-bounded tags (or hidden romacs-mail-search--state-tags)
                                                   (min 40 (max 12 (/ avail 2))))))
         (chips-w (string-width chips))
         (budget (max 10 (- avail (if (> chips-w 0) (+ chips-w 3) 1))))
         (author (romacs-mail-search--author authors (and text hit) unread-p narrow column))
         (title (romacs-mail-search--subject-and-hit
                 (romacs-mail-find-subject subject unread-p) total text budget narrow char-px))
         (body (concat author (propertize " " 'display `(space :align-to ,(romacs-mail-find-align column char-px))) title
                       (when (> chips-w 0) (romacs-mail-find-chips-pad chips-w char-px)) chips))
         (state (romacs-ui-state-slots
                 (list (and unread-p (romacs-mail-glyph 'unread 'romacs-mail-unread-mark))
                       (romacs-mail-find-secondary-mark tags attach))))
         (meta (list :thread (nth 8 raw) :newest newest :subject subject :authors authors
                     :total total :unread unread :tags tags :attach attach :mails (nth 9 raw))))
    (vector id state (propertize (romacs-mail-compact-date newest) 'face 'romacs-mail-date)
            author body chips meta sql-key)))

(defvar-local romacs-mail-search--fitted nil
  "What this list's rows were last cut to, as `romacs-mail-find-buffer-metrics' has it.")

(defun romacs-mail-search--format-page (page key-fn &optional buf hidden hits)
  "Return PAGE with its `:rows' formatted using KEY-FN for BUF and HIDDEN tags.
HITS maps a thread id to why it matched."
  (let* ((raw-rows (plist-get page :rows))
         (start (or (plist-get page :start) 0))
         (n (plist-get page :n))
         (slice (if n (seq-subseq raw-rows start (+ start n))
                  (if (> start 0) (seq-subseq raw-rows start) raw-rows)))
         (metrics (romacs-mail-find-buffer-metrics buf))
         (first-key (plist-get page :first))
         ;; Measured as the list shows them.
         (formatted (with-current-buffer (if (buffer-live-p buf) buf (current-buffer))
                      (setq romacs-mail-search--fitted metrics)
                      (vconcat
                       (seq-map-indexed
                        (lambda (raw idx)
                          (let ((hit (and hits (gethash (nth 0 raw) hits))))
                            (romacs-mail-search--format-row
                             raw (funcall key-fn raw first-key idx) hidden
                             (car metrics) (cdr metrics) (and (hash-table-p hit) hit))))
                        slice)))))
    (list :rows formatted
          :first (plist-get page :first)
          :last (plist-get page :last)
          :less (plist-get page :less)
          :more (plist-get page :more)
          :stamp (plist-get page :stamp))))

(defun romacs-mail-search--to-first ()
  "Move point to the first row there is text of."
  (goto-char (point-min))
  (unless (romacs-list-row) (romacs-list-next 1)))

(defun romacs-mail-search--aged ()
  "The ids of the rows whose date reads otherwise by now than when drawn.
The newest are first: past the ages, a week back, the dates stay."
  (save-excursion
    (save-restriction
      (widen)
      (romacs-mail-search--to-first)
      (cl-loop for row = (and (not (eobp)) (romacs-list-row)) while row
               for cells = (plist-get row :cells)
               for newest = (plist-get (aref cells 6) :newest)
               for aged = (not (equal (aref cells 2) (romacs-mail-compact-date newest)))
               while (or aged (not newest) (< (- (float-time) newest) (* 7 86400)))
               when aged collect (plist-get row :id)
               do (forward-line 1)))))

(provide 'romacs-mail-search-format)
;;; romacs-mail-search-format.el ends here
