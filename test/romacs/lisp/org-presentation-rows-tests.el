;;; org-presentation-rows-tests.el --- Agenda entries as rows  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org-agenda)
(require 'org-refile)
(require 'org-colview)
(require 'org-habit)
(require 'org-presentation-rows)

(defun org-presentation-rows-tests--day (days)
  "The date DAYS from today, as in a time stamp."
  (format-time-string "%Y-%m-%d %a" (time-add nil (days-to-time days))))

(defun org-presentation-rows-tests--source ()
  "Entries of each kind an agenda has, due about today."
  (let ((day #'org-presentation-rows-tests--day))
    (concat "#+category: post\n"
            (format "* TODO [#A] Pay rent :home:\nSCHEDULED: <%s>\n" (funcall day 0))
            (format "* NEXT Κλήση στην Ελένη for a [[https://example.org][long talk]] about it all :phone:\nDEADLINE: <%s>\n" (funcall day 1))
            (format "* Meeting\n<%s 13:00-14:00>\n" (funcall day 0))
            (format "* TODO Water the plants\nSCHEDULED: <%s .+2d>\n:PROPERTIES:\n:STYLE: habit\n:END:\n" (funcall day -1))
            "* Later\n")))

(defmacro org-presentation-rows-tests--with-agenda (rows &rest body)
  "Run BODY in an agenda of a day, of entries drawn as rows if ROWS."
  (declare (indent 1))
  `(let* ((file (make-temp-file "rows" nil ".org" (org-presentation-rows-tests--source)))
          (org-agenda-files (list file)) (org-agenda-span 'day) (org-agenda-use-time-grid nil)
          (org-todo-keywords '((sequence "TODO" "NEXT" "|" "DONE"))) (org-log-done nil)
          (org-modules (cons 'org-habit org-modules)) (org-presentation t) (org-presentation-rows ,rows)
          (org-agenda-buffer-name (generate-new-buffer-name "*Rows agenda*")))
     (unwind-protect
         (save-window-excursion
           (org-agenda-list)
           (with-current-buffer org-agenda-buffer-name ,@body))
       (when (get-buffer org-agenda-buffer-name) (kill-buffer org-agenda-buffer-name))
       (when-let* ((source (get-file-buffer file)))
         (with-current-buffer source (set-buffer-modified-p nil))
         (kill-buffer source))
       (delete-file file))))

(defun org-presentation-rows-tests--drawn ()
  "The row overlays of the agenda, all of it drawn."
  (when jit-lock-mode (jit-lock-fontify-now (point-min) (point-max)))
  (seq-filter (lambda (overlay) (overlay-get overlay 'org-presentation-row)) (overlays-in (point-min) (point-max))))

(defun org-presentation-rows-tests--steps (rows)
  "What the agenda's text is after each of some commands, with ROWS or without."
  (org-presentation-rows-tests--with-agenda rows
    (let (texts)
      (cl-flet ((then (name entry command)
                  (should (equal (list name rows) (list name (and (org-presentation-rows-tests--drawn) t))))
                  (goto-char (point-min))
                  (search-forward entry)
                  (forward-line 0)
                  (undo-boundary)
                  (let ((inhibit-message t)) (funcall command))
                  (push (list name (buffer-substring-no-properties (point-min) (point-max))
                              ;; Org puts a new date over the end of the line.
                              (get-text-property (1- (pos-eol)) 'display))
                        texts)))
        (then 'build "Pay rent" #'ignore)
        (then 'state "Pay rent" (lambda () (org-agenda-todo "DONE")))
        (then 'undo "Pay rent" (lambda () (let ((this-command 'org-agenda-undo) last-command) (org-agenda-undo))))
        (then 'mark "Meeting" #'org-agenda-bulk-mark)
        (then 'unmark "Meeting" (lambda () (org-agenda-bulk-unmark nil)))
        (then 'priority "Ελένη" (lambda () (org-agenda-priority ?A)))
        (then 'tags "Ελένη" (lambda () (org-agenda-set-tags "call" 'on)))
        (then 'later "Pay rent" (lambda () (org-agenda-date-later 1)))
        (then 'columns "Pay rent" #'org-agenda-columns)
        ;; Lines that come into sight have none either.
        (when rows (jit-lock-refontify))
        (should-not (org-presentation-rows-tests--drawn))
        (org-columns-quit)
        (then 'quit "Pay rent" #'ignore)
        (then 'drag "Pay rent" (lambda () (org-agenda-drag-line-forward 1)))
        (then 'redo "Meeting" #'org-agenda-redo)
        (then 'refile "Meeting"
              (lambda () (org-agenda-refile nil (list "Later" file nil (with-current-buffer (get-file-buffer file)
                                                                       (org-find-exact-headline-in-buffer "Later" nil t))))))
        (then 'again "Meeting" #'org-agenda-redo)
        (then 'kill "Meeting" (lambda () (let ((org-agenda-confirm-kill nil)) (org-agenda-kill))))
        (nreverse texts)))))

(ert-deftest org-presentation-rows-leave-org-its-text ()
  "An agenda's commands do to its text what they do with no rows drawn over it."
  (cl-mapc (lambda (with without) (should (equal with without)))
           (org-presentation-rows-tests--steps t) (org-presentation-rows-tests--steps nil)))

(ert-deftest org-presentation-rows-leave-a-prefix-of-the-users-own ()
  "Entries in a prefix format of the user's own, and a grid with them, stay."
  (let ((org-agenda-prefix-format '((agenda . " %-10:c %?-12t% s") (todo . " %c ") (tags . " %c ") (search . " %c "))))
    (org-presentation-rows-tests--with-agenda t
      (should-not (org-presentation-rows-tests--drawn))
      (let ((org-agenda-use-time-grid 'auto) noninteractive) (should (org-agenda--time-grid-p)))))
  (let ((org-agenda-deadline-leaders '("Due: " "In %d: " "%d ago: ")))
    (org-presentation-rows-tests--with-agenda t (should-not (org-presentation-rows-tests--drawn))))
  (let (noninteractive (org-agenda-use-time-grid 'auto) (org-presentation t) (org-presentation-rows t) (org-agenda-type 'agenda))
    (should-not (org-agenda--time-grid-p))))

;;;; What is drawn

(defun org-presentation-rows-tests--blank (string)
  "STRING as it shows, with a blank for each stretch of space."
  (let ((at 0) shown)
    (while (< at (length string))
      (let* ((next (next-single-property-change at 'display string (length string))) (display (get-text-property at 'display string)))
        (push (cond ((stringp display) display) (display " ") (t (substring string at next))) shown)
        (setq at next)))
    (apply #'concat (nreverse shown))))

(defun org-presentation-rows-tests--shown ()
  "What point's line looks like: its text under the overlays over it.
`display' and `invisible' are heeded, and stretches of blanks are one."
  (let ((at (pos-bol)) shown)
    (while (< at (pos-eol))
      (let* ((next (min (next-char-property-change at (pos-eol)) (next-single-char-property-change at 'display nil (pos-eol))))
             (display (get-char-property at 'display)))
        (dolist (overlay (overlays-at at))
          (when (= (overlay-start overlay) at)
            (push (org-presentation-rows-tests--blank (or (overlay-get overlay 'before-string) "")) shown)))
        (push (cond ((invisible-p at) "") ((stringp display) (org-presentation-rows-tests--blank display)) (display " ")
                    (t (buffer-substring at next)))
              shown)
        (setq at next)))
    (string-trim (replace-regexp-in-string "[ \t]+" " " (apply #'concat (nreverse shown))))))

(defun org-presentation-rows-tests--rows (table)
  "TABLE, of (TEXT ... ROW), with what each line looks like for ROW.
The line is the one whose Org text has TEXT."
  (org-presentation-rows-tests--drawn)
  (mapcar (lambda (entry)
            (goto-char (point-min))
            (search-forward (car entry))
            (append (butlast entry) (list (substring-no-properties (org-presentation-rows-tests--shown)))))
          table))

(defun org-presentation-rows-tests--faces (text)
  "The faces of each thing drawn over the line with TEXT."
  (org-presentation-rows-tests--drawn)
  (goto-char (point-min))
  (search-forward text)
  (cl-loop for overlay in (overlays-in (pos-bol) (pos-eol))
           for drawn = (or (overlay-get overlay 'before-string) (overlay-get overlay 'display))
           when (and (overlay-get overlay 'org-presentation-row) (not (member drawn '(nil ""))))
           collect (flatten-tree (if (stringp drawn) (get-text-property 0 'face drawn) (overlay-get overlay 'face)))))

(defun org-presentation-rows-tests--dim-p ()
  "Whether all of the row of an entry that waits for another is dimmed."
  (let ((faces (org-presentation-rows-tests--faces "Parent")))
    (and faces (cl-every (lambda (faces) (memq 'org-agenda-dimmed-todo-face faces)) faces))))

(defconst org-presentation-rows-tests--entries
  '(;; Text to find, the entry, and the row.  @N is the day N days from today.
    ("Sit" "* TODO Sit\nSCHEDULED: <@0 10:00-11:00>" "10:00 ○ Sit to 11:00 post")
    ("Hand in" "* TODO Hand in\nDEADLINE: <@0 15:00-16:00>" "15:00 ○ Hand in due to 16:00 post")
    ("Handed" "* DONE Handed\nDEADLINE: <@0>" "✓ Handed post")
    ("Given" "* DONE Given\nDEADLINE: <@0 12:00>" "12:00 ✓ Given post")
    ("Overdue" "* TODO Overdue\nDEADLINE: <@-400>" "1y late ○ Overdue post")
    ("Soon" "* NEXT Soon\nDEADLINE: <@3>" "in 3d ● Soon post")
    ("Often" "* TODO Often\nSCHEDULED: <@-2 +1w>" "2d ago ○ Often post")
    ("Trip" "* Trip\n<@-1>--<@3>" "◇ Trip 2/5 post")
    ("Lapsed" "* Lapsed\n[@0 9:00]" "9:00 ◇ Lapsed inactive post")
    ("REVIEW the" "* REVIEW the contract\n<@0>" "◇ REVIEW the contract post")
    ("[#42]" "* TODO [#42] Ticket\nSCHEDULED: <@0>" "○ [#42] Ticket post")
    ("[#ABC]" "* TODO [#ABC] Letters\nSCHEDULED: <@0>" "○ [#ABC] Letters post")
    ("Rent" "* TODO [#A] Rent :home:\nSCHEDULED: <@0>" "○ Rent #A home post")
    ("Under" "* TODO Parent :old:\nSCHEDULED: <@0>\n** TODO Under :own:\nSCHEDULED: <@0>" "○ Under own post")
    ("Exercise" "* TODO [[https://example.org][Exercise]] daily :health:\nSCHEDULED: <@-1 .+2d>\n:PROPERTIES:\n:STYLE: habit\n:END:"
     "○ Exercise daily ! health post")
    ("Jog" "* TODO [#A] Jog :refreshing:\nSCHEDULED: <@0 .+2d>\n:PROPERTIES:\n:STYLE: habit\n:END:"
     "○ Jog ! #A refreshing post")
    ("Twice" "* TODO Twice :own: :own:\nSCHEDULED: <@0>" "○ Twice :own: own post")
    ("Bob" "* TODO Names\n%%(diary-date t t t) Bob :50% at 9:15 :tag" "9:15 ◇ Bob :50% at :tag post")
    ("Plain" "* TODO Top :old:\n** [#B] .Plain\n<@0>" "◇ .Plain #B post")
    ("Lengthy" "* TODO Lengthy words on all there is to say of the room, twice over\nSCHEDULED: <@0>"
     "○ Lengthy words on all there is to say of the room, twice over post"))
  "Entries of an agenda, and what each looks like.")

(defun org-presentation-rows-tests--source-of (table)
  "An Org file of the entries in TABLE."
  (concat "#+category: post\n"
          (mapconcat (lambda (entry)
                       (replace-regexp-in-string
                        "@-?[0-9]+" (lambda (match) (org-presentation-rows-tests--day (string-to-number (substring match 1)))) (nth 1 entry) t t))
                     table "\n")
          "\n"))

(ert-deftest org-presentation-rows-draw-what-org-says ()
  "A row says what Org's line does, by the entry's own keywords, priorities and tags."
  (let ((other (make-temp-file "rows" nil ".org" "#+category: other\n#+todo: REVIEW todo | TODO\n* REVIEW Other file\n* TODO Shipped\n")) (columns 120)
        (source (org-presentation-rows-tests--source-of org-presentation-rows-tests--entries))
        (org-agenda-skip-deadline-if-done nil) (org-agenda-include-inactive-timestamps t) (org-tags-match-list-sublevels 'indented)
        (org-habit-preceding-days 4) (org-habit-following-days 2) (org-habit-graph-column 30)
        (org-enforce-todo-dependencies t) (org-blocker-hook '(org-block-todo-from-children-or-siblings-or-parent)))
    (cl-letf (((symbol-function 'org-presentation-rows-tests--source) (lambda () source))
              ((symbol-function 'romacs-fit-columns) (lambda () columns)))
      (unwind-protect
          (org-presentation-rows-tests--with-agenda t
            (push other org-agenda-files)
            (org-agenda-redo)
            (should (equal (org-presentation-rows-tests--rows org-presentation-rows-tests--entries) org-presentation-rows-tests--entries))
            (should (memq 'org-presentation-agenda-imminent (flatten-tree (org-presentation-rows-tests--faces "Overdue"))))
            (should-not (memq 'org-presentation-agenda-imminent (flatten-tree (org-presentation-rows-tests--faces "Handed"))))
            ;; Org's own face over a line is over all of its row, and `#' puts it there again.
            (should (org-presentation-rows-tests--dim-p))
            (mapc #'delete-overlay (overlays-in (point-min) (point-max)))
            (org-agenda-dim-blocked-tasks)
            (should (org-presentation-rows-tests--dim-p))
            (org-presentation-rows-tests--moves (lambda (width) (setq columns width) (jit-lock-refontify)))
            (org-presentation-rows-tests--habits (lambda (width) (setq columns width) (jit-lock-refontify)))
            (org-tags-view nil "old")
            (let ((rows '(("Parent" "○ Parent old post") ("Under" "○ Under own post") ("Plain" "◇ .Plain #B post"))))
              (should (equal (org-presentation-rows-tests--rows rows) rows)))
            (org-presentation-rows-tests--search)
            (fundamental-mode)
            (should-not (seq-filter (lambda (overlay) (overlay-get overlay 'org-presentation-row)) (overlays-in (point-min) (point-max)))))
        (when-let* ((buffer (get-file-buffer other))) (kill-buffer buffer))
        (delete-file other)))))

(defun org-presentation-rows-tests--moves (fit)
  "Tag an entry, and move it to the next day.
Its row has the title and the date, both cut where FIT makes it narrow."
  (let ((day (org-presentation-rows-tests--day 1)) (title "Lengthy words on all there is to say of the room, twice over"))
    (cl-flet ((row () (cadar (org-presentation-rows-tests--rows '(("Lengthy" ""))))))
      ;; No blank parts an ellipsis from its word.
      (funcall fit 41)
      (should (equal (row) "○ Lengthy words on all there…"))
      (funcall fit 120)
      (should (equal (row) (format "○ %s post" title)))
      (org-agenda-set-tags "new" 'on)
      (should (equal (row) (format "○ %s new post" title)))
      (org-agenda-date-later 1)
      (should (equal (row) (format "○ %s => %s" title day)))
      (funcall fit 42)
      (should (equal (row) (format "○ Lengthy wor… => %s …" (substring day 0 10))))
      ;; Org puts the date over all of a line in a pane too narrow for it.
      (cl-letf (((symbol-function 'window-max-chars-per-line) (lambda (&rest _) 20))) (org-agenda-date-later 1))
      (should (equal (row) (format "○ Lengthy wor… => %s …" (substring (org-presentation-rows-tests--day 2) 0 10))))
      (funcall fit 120))))

(defun org-presentation-rows-tests--search ()
  "Search from a buffer without keywords, in files that have their own."
  (with-temp-buffer
    (let ((org-agenda-remove-tags t)) (org-search-view nil "{\\(Oth\\|Ship\\|Soo\\|Twi\\)[a-z]}")))
  (let ((org-agenda-remove-tags t)
        (rows '(("Soon" "● Soon post") ("Twice" "○ Twice :own: post") ("Other" "○ Other file other") ("Shipped" "✓ Shipped other"))))
    (should (equal (org-presentation-rows-tests--rows rows) rows))))

(defun org-presentation-rows-tests--graph-at (text)
  "Where the graph in the row of the habit with TEXT starts."
  (org-presentation-rows-tests--drawn)
  (goto-char (point-min))
  (search-forward text)
  (cl-loop for overlay in (overlays-in (pos-bol) (pos-eol)) for drawn = (overlay-get overlay 'before-string)
           for blank = (and drawn (text-property-not-all 0 (length drawn) 'display nil drawn))
           when blank return (get-text-property blank 'display drawn)))

(defun org-presentation-rows-tests--habits (fit)
  "The graphs of habits are in one column, whatever comes after them.
Where FIT makes the rows narrow only the tags go."
  (cl-flet ((in-one-column-p () (equal (org-presentation-rows-tests--graph-at "Exercise") (org-presentation-rows-tests--graph-at "Jog"))))
    (should (in-one-column-p))
    (funcall fit 42)
    (let ((rows '(("Exercise" "○ Exercise daily !") ("Jog" "○ Jog ! #A"))))
      (should (equal (org-presentation-rows-tests--rows rows) rows)))
    (should (in-one-column-p))
    ;; A file there would look like a tag.
    (funcall fit 80)
    (let ((rows '(("Often" "2d ago ○ Often") ("Under" "○ Under own"))))
      (should (equal (org-presentation-rows-tests--rows rows) rows)))
    (funcall fit 120)))

(provide 'org-presentation-rows-tests)
;;; org-presentation-rows-tests.el ends here
