;;; romacs-dired-compact.el --- Dired with the name first  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A line shows its icon and name, and at the right edge, quietly, its size
;; and date, and its permissions where they are not the usual ones.
;;
;; The buffer's text is `ls's as ever, so marks, Wdired and every command read
;; what they always did.  This is how `dired-hide-details-mode' looks: what
;; comes before a name is hidden as that hides it, and its key shows it again.
;; The columns at the right are the string of an overlay on the name, and the
;; middle of a name too long is hidden by another.  Both are made as lines
;; come to show, for the columns the windows have (romacs-fit.el), so a directory
;; of any size costs the lines on the screen.
;;
;; A line whose format is not known shows as `ls' wrote it.

;;; Code:

(require 'cl-lib)
(require 'romacs-truncate)
(require 'romacs-fit)

(defvar dired-hide-details-mode)
(defvar dired-hide-details-preserved-columns)
(defvar dired-filename-display-length)
(defvar dired-actual-switches)
(defvar dired-subdir-regexp)
(declare-function dired-hide-details-mode "dired" (&optional arg))
(declare-function dired-hide-details-update-invisibility-spec "dired" ())
(declare-function dired-move-to-filename "dired" (&optional raise-error eol))
(declare-function dired-move-to-end-of-filename "dired" (&optional no-error))
(declare-function dired-details-hidden-p "dired" ())

(defcustom romacs-dired-compact t
  "Whether Dired shows a file's name first, and its size and date at the right.
Permissions show only where they are not the usual ones.  `.' and `..' are
left out where `dired-listing-switches' is \"-al\", which counts as the
default: \"-la\" keeps them.
\\<dired-mode-map>\\[dired-hide-details-mode] shows the lines of `ls' again,
and so does turning that mode off in `dired-mode-hook'.  With
`dired-hide-details-preserved-columns' set, those columns show instead.
It counts for the Dired buffers made from then on, and `dired-mode-hook' or
a directory's variables can set it for theirs."
  :type 'boolean
  :safe #'booleanp
  :group 'dired)

(defface romacs-dired-detail '((t :inherit (romacs-ui-muted shadow)))
  "What a compact Dired line says at its right edge."
  :group 'dired-faces)

(defface romacs-dired-odd '((t :inherit (romacs-ui-warning warning)))
  "Permissions that let everyone write a file, or run it as its owner."
  :group 'dired-faces)

;;;; What `ls' says of a file

(defconst romacs-dired-compact--day
  (let* ((month "\\(?:[^- 0-9][^- ]*\\|[01]?[0-9][^- 0-9]\\)") (date "[0-3]?[0-9][^- 0-9]?")
         (day (format "\\(?1:%s +%s\\|%s +%s\\)" month date date month)) (year "\\(?3:[0-9]\\{4\\}\\)[^- 0-9]?"))
    (concat day " +\\(?:\\(?2:[0-9]+[:.][0-9]+\\)\\|" year "\\)\\|" year " +" day))
  "A date in the words of a language: a day and a time or its year.")

(defconst romacs-dired-compact--iso
  (concat "\\(?:\\(?3:[0-9]\\{4\\}\\)-\\)?\\(?1:[01][0-9]-[0-3][0-9]\\)"
          "\\(?:[ T]\\(?2:[0-9]+:[0-9]+\\)[^ ]*\\(?: [-+][0-9]\\{4\\}\\)?\\)?")
  "A date in digits: the year unless it is left out, the day, and a time.")

(defconst romacs-dired-compact--line
  (concat "\\`[0-9 \t]*[.,0-9]*[BkKMGTPEZYRQ]?[ \t]*" ; Inode and blocks.
          "\\(?4:[^ ]\\)\\(?5:[-r][-w][-xsS][-r][-w][-xsS][-r][-w][-xtT]\\)[^ ]? "
          "\\(?:.* \\)?\\(?6:[0-9]+\\(?:[.,][0-9]\\)?[BkKMGTPEZYRQ]?\\) +"
          "\\(?:" romacs-dired-compact--day "\\|" romacs-dired-compact--iso "\\) +\\'")
  "What `ls -l' says before a name: the type, the permissions, the size and
the date, whoever owns the file.")

(defun romacs-dired-compact--parse (line)
  "What LINE, `ls's text before a name, says of the file, or nil if unknown:
\(TYPE MODE SIZE DAY TIME YEAR), strings, the last two nil where it has none."
  (when (string-match romacs-dired-compact--line line)
    (mapcar (lambda (group) (match-string group line)) '(4 5 6 1 2 3))))

(defun romacs-dired-compact--size (size)
  "SIZE, digits, in two or three of them and its unit, as \"3.0k\" and \"26k\".
One that has a unit already stays."
  (let ((bytes (string-to-number size)))
    (cond ((not (string-match-p "\\`[0-9]+\\'" size)) size)
          ((< bytes 1000) (concat size "B"))
          (t (replace-regexp-in-string "\\`[0-9]\\([^0-9.]\\)" ".0\\1" (file-size-human-readable bytes 'si) t nil 1)))))

(defun romacs-dired-compact--date (day time year now)
  "The most telling of DAY, TIME and YEAR, each nil if unknown, at NOW.
NOW is the list of today's year, month and date, numbers, and the name of
its month."
  (pcase-let ((`(,this-year ,month ,date ,name) now))
    (if (string-match "\\`\\([0-9]+\\)-\\([0-9]+\\)\\'" day)
        (let ((age (+ (* 372 (- this-year (if year (string-to-number year) this-year))) ; Months of 31 days.
                      (* 31 (- month (string-to-number (match-string 1 day))))
                      (- date (string-to-number (match-string 2 day))))))
          (cond ((and time (= age 0)) time)
                ((or (null year) (<= 0 age 186)) day) ; Half a year, as `ls' has it.
                (t year)))
      (cond (year)
            ((let ((words (split-string day))) ; "1月" is no part of "11月".
               (and (member name words)
                    (= date (string-to-number (replace-regexp-in-string "[^0-9]" "" (string-join (remove name words)))))))
             time)
            (t day)))))

(defun romacs-dired-compact--mode (type mode usual)
  "What to say of the permissions MODE of a file of TYPE, nil if they are USUAL.
USUAL lists the permissions a plain file and a directory have."
  (cond ((or (equal type "l") (member mode usual)) (and (equal type "-") (string-search "x" mode) "x"))
        ((string-match-p "[sS]\\|\\`.......w[^tT]" mode) (propertize mode 'face 'romacs-dired-odd))
        (t mode)))

;;;; A row

(defconst romacs-dired-compact--columns '((9 . 64) (5 . 26) (6 . 44))
  "The columns at the right, each (WIDTH . ROOM): permissions, size and date.
A window with fewer than ROOM columns does without it.")

(defconst romacs-dired-compact--lead 4
  "The columns before a name: its mark and its icon.")

(defun romacs-dired-compact--details (file columns usual now)
  "What the row of FILE, from `romacs-dired-compact--parse', says at its right
edge in COLUMNS, with the USUAL permissions and at NOW; the empty string for
nothing."
  (pcase-let* ((`(,type ,mode ,size ,day ,time ,year) file)
               (cells (list (romacs-dired-compact--mode type mode usual)
                            (and (equal type "-") (romacs-dired-compact--size size))
                            (romacs-dired-compact--date day time year now)))
               (shown (cl-loop for cell in cells for (width . least) in romacs-dired-compact--columns
                               when (>= columns least)
                               collect (concat (make-string (max 0 (- width (string-width (or cell "")))) ?\s) cell)))
               (text (string-trim-left (string-join shown "  "))))
    (add-face-text-property 0 (length text) 'romacs-dired-detail t text)
    text))

(defun romacs-dired-compact--cuts (text end width)
  "The parts of TEXT to hide for it to fit in WIDTH columns: ((FROM TO DOTS)...),
DOTS what shows instead.  TEXT is a name up to END, and after it an arrow and
what a link is to, which gives way first."
  (when (romacs--string-cut text width)
    (let* ((name (substring text 0 end)) (dots (truncate-string-ellipsis)) (arrow (min (length text) (+ end 4)))
           (part (lambda (string from width)
                   (pcase (romacs-truncate-middle-part string (max 1 width))
                     (`(,start . ,stop) `((,(+ from start) ,(+ from stop) ,dots))))))
           (left (- width (string-width (substring text 0 arrow)))))
      (cond ((= end (length text)) (funcall part text 0 width))
            ((>= left 8) (funcall part (substring text arrow) arrow left))
            (t (append (funcall part name 0 width) `((,end ,(length text) nil))))))))

(defun romacs-dired-compact--name-room (columns details limit)
  "The columns a name has in COLUMNS beside DETAILS, no more than LIMIT if any."
  (let ((room (- columns romacs-dired-compact--lead (if (string-empty-p details) 0 (+ 2 (string-width details))))))
    (max 1 (if (integerp limit) (min room limit) room))))

;;;; Drawing the lines that show

(defvar-local romacs-dired-compact--columns-now nil
  "The columns the rows are drawn for, nil while the lines are `ls's.")
(defvar-local romacs-dired-compact--measure nil
  "The `romacs-measure' the buffer got here, to leave one from the user alone.")
(defvar-local romacs-dired-compact--on nil
  "Whether the lines are compact while details are hidden.")

(defun romacs-dired-compact-p ()
  "Whether this Dired buffer shows compact lines now."
  (and romacs-dired-compact--on (dired-details-hidden-p)))

(defun romacs-dired-compact--overlay (start end &rest properties)
  "Put an overlay with PROPERTIES from START to END, to go with that text."
  (let ((overlay (make-overlay start end nil nil t)))
    (cl-loop for (key value) on `(romacs-dired-compact t evaporate t ,@properties) by #'cddr
             do (overlay-put overlay key value))))

(defun romacs-dired-compact--draw-row (bol name eol usual now)
  "Draw the line from BOL to EOL, whose file's NAME starts there, compact.
One of a format not known shows as it is.  USUAL and NOW are as in
`romacs-dired-compact--details'."
  (let ((file (romacs-dired-compact--parse (buffer-substring-no-properties (min name (+ bol 2)) name))))
    (put-text-property (1+ bol) (1- name) 'invisible (and file 'dired-hide-details-detail))
    (when (and file (< name eol))
      (let* ((columns romacs-dired-compact--columns-now)
             (details (romacs-dired-compact--details file columns usual now)))
        (unless (string-empty-p details)
          (romacs-dired-compact--overlay
           name eol 'after-string
           (concat (propertize " " 'cursor t) ; Where point is at the name's end, in Wdired.
                   (propertize " " 'display `(space :align-to (- right (,(1+ (string-width details)) . width))))
                   details)))
        (unless (derived-mode-p 'wdired-mode) ; There a name is edited: all of it shows.
          (pcase-dolist (`(,from ,to ,dots)
                         (romacs-dired-compact--cuts
                          (buffer-substring-no-properties name eol)
                          ;; A name with a newline goes on in the next line.
                          (- (min eol (save-excursion (goto-char name) (or (dired-move-to-end-of-filename t) eol))) name)
                          (romacs-dired-compact--name-room columns details dired-filename-display-length)))
            (romacs-dired-compact--overlay
             (+ name from) (+ name to) 'invisible 'romacs-dired-compact 'before-string dots
             'isearch-open-invisible #'delete-overlay
             'isearch-open-invisible-temporary
             (lambda (overlay hide)
               (overlay-put overlay 'invisible (and hide 'romacs-dired-compact))
               (overlay-put overlay 'before-string (and hide dots))))))))))

(defun romacs-dired-compact--draw-heading (columns)
  "Draw point's line, a directory's name, to fit in COLUMNS.
The space free there goes first, and then the middle of the name."
  (let* ((start (match-beginning 1)) (end (match-beginning 2)) (free (get-text-property end 'display))
         (room (- columns (- start (point)))))
    (when (and (stringp free) (> (+ (string-width (buffer-substring start end)) (string-width free)) room))
      (romacs-dired-compact--overlay end (1+ end) 'display ":"))
    (pcase (romacs-truncate-middle-part (buffer-substring-no-properties start end) (max 1 (1- room)))
      (`(,from . ,to)
       (romacs-dired-compact--overlay (+ start from) (+ start to) 'invisible 'romacs-dired-compact
                                      'before-string (truncate-string-ellipsis))))))

(defun romacs-dired-compact--fontify (start end)
  "Draw the lines from START to END, as they come to show.
Say which those are, whole ones, so that none is drawn for each of its parts."
  (save-excursion
    (let ((start (progn (goto-char start) (pos-bol))) (end (progn (goto-char end) (if (bolp) end (pos-bol 2)))))
      (remove-overlays start end 'romacs-dired-compact t)
      (when romacs-dired-compact--columns-now
        (let ((usual (romacs-dired-compact--usual (default-file-modes))) (now (romacs-dired-compact--now)))
          (goto-char start)
          (while (< (point) end)
            (let* ((bol (point)) (eol (pos-eol)) (name (and (not (invisible-p bol)) (dired-move-to-filename))))
              (cond ((and name (> name (1+ bol))) (romacs-dired-compact--draw-row bol name eol usual now))
                    ((save-excursion (goto-char bol) (looking-at dired-subdir-regexp))
                     (save-excursion (goto-char bol) (romacs-dired-compact--draw-heading romacs-dired-compact--columns-now))))
              (goto-char eol)
              (forward-line 1)))))
      `(jit-lock-bounds ,start . ,end))))

(defun romacs-dired-compact--usual (modes)
  "The permissions that say nothing of a file, where new ones have MODES."
  (mapcar (lambda (bits) (substring (file-modes-number-to-symbolic bits) 1))
          (list #o644 #o755 (logand #o666 modes) (logand #o777 modes))))

(defun romacs-dired-compact--now ()
  "Today, as `romacs-dired-compact--date' takes it."
  (pcase-let ((`(,_ ,_ ,_ ,day ,month ,year) (decode-time)))
    (list year month day (format-time-string "%b"))))

;;;; The buffer

(defconst romacs-dired-compact--pages '(88 . 120)
  "The columns of a page of compact lines, and of `ls's: near enough together
for the eye to go from a name to its date.")

(defun romacs-dired-compact-page (compact)
  "Give the buffer the page of COMPACT lines or of `ls's, unless the user did."
  (when (eql romacs-measure romacs-dired-compact--measure)
    (romacs-set-page-default (funcall (if compact #'car #'cdr) romacs-dired-compact--pages))
    (setq romacs-dired-compact--measure romacs-measure)))

(defun romacs-dired-compact--shown ()
  "The parts of the buffer its windows show, (START . END) each, in order."
  (sort (mapcar (lambda (window)
                  (save-excursion
                    (goto-char (window-start window))
                    (forward-line 0)
                    (cons (point) (progn (forward-line (window-body-height window)) (point)))))
                (romacs-list-windows (current-buffer)))
        :key #'car))

(defun romacs-dired-compact--draw (columns)
  "Draw for COLUMNS the lines that show, and the others as they come to.
To have the first fontified again too would lay them out anew, at ten times
the cost."
  (setq romacs-dired-compact--columns-now (and (romacs-dired-compact-p) columns))
  (let ((from (point-min)))
    (pcase-dolist (`(,start . ,end) (romacs-dired-compact--shown))
      (when (> start from) (jit-lock-refontify from start))
      (with-silent-modifications (romacs-dired-compact--fontify (max from start) (max from end)))
      (setq from (max from end)))
    (jit-lock-refontify from)))

(defun romacs-dired-compact-refresh ()
  "Draw the buffer's lines anew, as details are shown or hidden or Wdired has it."
  (when romacs-dired-compact--on
    (romacs-dired-compact-page (romacs-dired-compact-p))
    (romacs-fit-draw #'romacs-dired-compact--draw)))

(defun romacs-dired-compact--clear ()
  "Leave the text as `ls' wrote it, for another major mode."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'romacs-dired-compact t)))

(defun romacs-dired-compact-setup (default)
  "Make a Dired buffer's lines compact, if they are to be.
What its directory's variables and `dired-mode-hook' set counts, the hook's
word on `dired-hide-details-mode' too: they have run.  DEFAULT says that
nobody asked for its switches: `.' and `..' need no line, as a key goes up."
  (if (or (not romacs-dired-compact) dired-hide-details-preserved-columns)
      (romacs-dired-compact-page nil)
    (when (and default (equal dired-actual-switches "-al")) (setq dired-actual-switches "-Al"))
    (setq romacs-dired-compact--on t)
    (add-to-invisibility-spec 'romacs-dired-compact)
    (jit-lock-register #'romacs-dired-compact--fontify)
    (romacs-fit-watch #'romacs-dired-compact--draw)
    (add-hook 'change-major-mode-hook #'romacs-dired-compact--clear nil t)
    (if (local-variable-p 'dired-hide-details-mode)
        (dired-hide-details-update-invisibility-spec)
      (dired-hide-details-mode 1))))

(provide 'romacs-dired-compact)
;;; romacs-dired-compact.el ends here
