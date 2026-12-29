;;; org-presentation-rows-tests.el --- Agenda entries as rows  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org-agenda)
(require 'org-refile)
(require 'org-colview)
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
     (require 'org-habit)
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
      (should (equal (seq-uniq (mapcar (lambda (overlay) (get-text-property (overlay-start overlay) 'format))
                                       (org-presentation-rows-tests--drawn)))
                     '(nil)))
      (let ((org-agenda-use-time-grid 'auto)) (should (org-agenda--time-grid-p)))))
  (let ((org-agenda-use-time-grid 'auto) (org-presentation t) (org-presentation-rows t) (org-agenda-type 'agenda))
    (should-not (org-agenda--time-grid-p))))

(ert-deftest org-presentation-rows-say-when-and-what ()
  "What Org says in words before an entry, and in its line."
  (let ((today 1000))
    (cl-flet ((said (&rest entry) (list (car (org-presentation-rows--when entry today)) (org-presentation-rows--note entry))))
      (should (equal (said 'type "timestamp" 'day 1000 'time "13:00-14:00 ") '("13:00" "to 14:00")))
      (should (equal (said 'type "upcoming-deadline" 'day 1000 'ts-date 1003 'extra "In   3 d.: ") '("in 3d" nil)))
      (should (equal (said 'type "deadline" 'day 1000 'ts-date 600 'extra "400 d. ago: ") '("1y late" nil)))
      (should (equal (said 'type "past-scheduled" 'day 1000 'ts-date 998 'extra "Sched. 2x: ") '("2d ago" nil)))
      (should (equal (said 'type "clock" 'day 1000 'time "9:00-10:20" 'extra "Clocked:   (1:20)") '("9:00" "Clocked 1:20")))
      (should (equal (said 'type "block" 'day 1000 'extra "(2/5): ") '("" "2/5")))))
  (cl-flet ((parts (text) (let* ((facts (org-presentation-rows--parse text '("TODO" "DONE"))) (span (plist-get facts :heading)))
                            (list (plist-get facts :indent) (plist-get facts :state) (plist-get facts :priority)
                                  (substring text (car span) (cdr span)) (plist-get facts :tags)))))
    (should (equal (parts "TODO [#B] Pay rent   :home::due:") '(0 "TODO" "B" "Pay rent" ("due"))))
    (should (equal (parts "..TODO Pack   :move::") '(2 "TODO" nil "Pack" nil)))
    (should (equal (parts "TODOS and :colons: in it") '(0 nil nil "TODOS and :colons: in it" nil)))))

(provide 'org-presentation-rows-tests)
;;; org-presentation-rows-tests.el ends here
