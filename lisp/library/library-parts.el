;;; library-parts.el --- The episodes, lessons or chapters of an item  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; An item that is a folder has parts, the files in it that are played, each
;; named relative to the folder as `library-scan-parts' has them.  What there
;; is of them a worker reads when asked.  Kept of each, by the item's id, is
;; where it was left and whether it is done, so that goes along when it moves.

;;; Code:

(require 'cl-lib)
(require 'isolate)
(require 'library-scan)
(require 'library-store)

;;;; What the name of one says, pure

(defconst library-parts--episode
  "\\(?:\\`\\|[^[:alnum:]]\\)\\(?:S\\(?1:[0-9]\\{1,2\\}\\)[-._ ]*\\)?E\\(?2:[0-9]\\{1,3\\}\\)\\(?3:\\(?:-?E[0-9]+\\)*\\)\\(?:[^[:alnum:]]\\|\\'\\)"
  "S01E05, S01.E05, S01E05-E06 or E05.")

(defconst library-parts--led "\\`\\([0-9]\\{1,3\\}\\)[-._ ]+\\(?:of[-._ ]*[0-9]+[-._ ]+\\)?\\([^0-9[:space:]].*\\)\\'"
  "001 Title, 05 - Title or 05 of 12 - Title.")

(defconst library-parts--counted " - \\([0-9]\\{1,3\\}\\)\\(?:v[0-9]\\)? *\\(?:[[(].*\\)?\\'"
  "[Group] The Title - 05 [notes].")

(defun library-parts--title (text)
  "The title in TEXT, without how it was made and notes in brackets."
  (let* ((text (if (string-match library-scan--quality text) (substring text 0 (match-beginning 0)) text))
         (text (replace-regexp-in-string "\\(?:[ _]*\\[[^]]*\\]\\)+\\'" "" text)))
    (string-trim (library-scan--undotted text) "[-._ ]+" "[-._ ]+")))

(defun library-parts-named (part)
  "What the name of PART says: (GROUP NUMBER TITLE).
GROUP is its season, or the folder it is in, or nil.  NUMBER, a string, is nil
and TITLE empty where the name says none."
  (let* ((case-fold-search t) (folder (file-name-directory part))
         (group (and folder (file-name-nondirectory (directory-file-name folder))))
         (name (string-trim (file-name-sans-extension (file-name-nondirectory part))))
         (spaced (string-replace "_" " " name)))
    (cond ((and (string-match library-parts--episode name)
                ;; A lesson that leads with its number may have an E10 in its title.
                (or (match-string 1 name) (not (save-match-data (string-match-p library-parts--led spaced)))))
           (let ((season (match-string 1 name)) (last (match-string 3 name))
                 (number (number-to-string (string-to-number (match-string 2 name))))
                 (title (library-parts--title (substring name (match-end 3)))))
             (list (cond ((null season) group) ((= (string-to-number season) 0) "Specials")
                         (t (format "Season %d" (string-to-number season))))
                   (if (string-match "\\([0-9]+\\)\\'" last) (format "%s-%d" number (string-to-number (match-string 1 last))) number)
                   title)))
          ((string-match library-parts--led spaced)
           (let ((title (match-string 2 spaced))) (list group (number-to-string (string-to-number (match-string 1 spaced))) (library-parts--title title))))
          ((string-match library-parts--counted spaced)
           (list group (number-to-string (string-to-number (match-string 1 spaced))) ""))
          (t (list group nil (let ((title (library-parts--title name))) (if (equal title "") name title)))))))

(defun library-parts-all-named (parts)
  "PARTS, each (PART . `library-parts-named').
Those that would read the same have themselves for titles."
  (let ((names (mapcar (lambda (part) (cons part (library-parts-named part))) parts)) (seen (make-hash-table :test #'equal)))
    (cl-flet ((read (name) (cons (library-parts-group (cadr name)) (cddr name))))
      (dolist (name names) (cl-incf (gethash (read name) seen 0)))
      (mapcar (lambda (name)
                (if (= (gethash (read name) seen) 1) name
                  (list (car name) (cadr name) (caddr name) (car name))))
              names))))

;;;; Their order and what to go on with, pure

(defconst library-parts--season "\\`\\(?:Season\\|S\\)[-._ ]*0*\\([0-9]+\\)\\'" "A season's name, and its number.")

(defun library-parts-season (group)
  "The number of the season GROUP names, 0 being the specials, or nil."
  (let ((case-fold-search t))
    (cond ((null group) nil) ((string-equal-ignore-case group "Specials") 0)
          ((string-match library-parts--season group) (string-to-number (match-string 1 group))))))

(defun library-parts-group (group)
  "What tells GROUP, as `library-parts-named' has it, from the others.
That is a season's number, however its folder or files write it, another
folder's name, or `other', which no folder is, for what is in none."
  (cond ((null group) 'other) ((library-parts-season group)) (t group)))

(defun library-parts-group-name (group)
  "What to call GROUP, `library-parts-group''s."
  (pcase group ('other "Other") (0 "Specials") ((pred integerp) (format "Season %d" group)) (_ group)))

(defun library-parts-grouped (names)
  "NAMES, `library-parts-all-named'', by group: ((GROUP . NAMES)...).
GROUP is `library-parts-group''s.  Seasons are by number, the specials last,
and other groups before those as their parts are found."
  (cl-flet ((rank (group) (pcase (car group) (0 2.0e9) ((and n (pred integerp)) n) (_ 1.0e9))))
    (sort (seq-group-by (lambda (name) (library-parts-group (cadr name))) names) :key #'rank)))

(defun library-parts-order (groups)
  "The parts in GROUPS, `library-parts-grouped'', in their order."
  (mapcar #'car (apply #'append (mapcar #'cdr groups))))

(defun library-parts-in-order (parts)
  "PARTS, a folder's, in the one order they are shown, played and marked in."
  (library-parts-order (library-parts-grouped (library-parts-all-named parts))))

(defun library-parts-next (parts kept left)
  "The one of PARTS, in the order they are shown, to go on with, or nil.
It is the one LEFT, unless that is finished; else the first that is not done
after the one done last, looked for from the start again after the end; else,
all being done, the one after that.  KEPT is `library-parts-kept''s."
  (cl-flet ((kept (part) (gethash part kept)))
    (if (and (member left parts) (not (library-parts-finished-p (kept left)))) left
      (let ((last nil))
        (dolist (part parts)
          (when-let* ((done (car (kept part)))) (when (>= done (or (car (kept last)) 0)) (setq last part))))
        (let ((on (append (cdr (member last parts)) parts)))
          (or (seq-find (lambda (part) (null (car (kept part)))) on) (car on)))))))

(defun library-part-to-go-on (item parts kept left)
  "The one of PARTS, in the order they are shown, to go on with in ITEM, or nil.
It was LEFT in one, or in none or one that is gone, and KEPT is
`library-parts-kept''s.  Only an item of many things to play goes on after one
that is done (`library-parts-next'): a film's trailer is not what is next."
  (cond ((library-type-parts (plist-get item :type)) (library-parts-next parts kept left))
        ((member left parts) left)
        (t (car parts))))

(defun library-parts-label (name &optional series)
  "NAME, `library-parts-named'', in short, as \"S1 E4\", or nil if it is no episode.
One of no season is, as \"E4\", in a SERIES alone."
  (pcase-let ((`(,group ,number . ,_) name))
    (and number
         (pcase (library-parts-season group)
           ('nil (and series (concat "E" number)))
           (0 (concat "Special " number))
           (season (format "S%d E%s" season number))))))

;;;; What is kept of them, pure

;; A player alone tells a time, and of what it plays alone.  What is done, and
;; that a player began a part, says nothing of one, nor a time of those.
(defun library-part-after (facts event at)
  "What is kept of a part, FACTS, after EVENT AT a time.
FACTS are (DONE TIME DURATION SAVED BEGUN): when it was last done, where a
player left it, and of how much, when that was, and when one last began it.
EVENT is `begin' when a player begins it, (left TIME DURATION) when a player
tells where in it it is, `done' or `undone'.  What comes late undoes nothing
that is newer."
  (pcase-let ((`(,done ,time ,duration ,saved ,begun) facts))
    (pcase-exhaustive event
      ('begin (list done time duration saved (max at (or begun 0))))
      ('done (list (max at (or done 0)) time duration saved begun))
      ('undone (list nil time duration saved begun))
      (`(left ,now ,whole) (if (< at (or saved 0)) facts (list done now whole at begun))))))

(defun library-part-told (facts goes-on)
  "What FACTS (`library-part-after') tell of a part: (DONE TIME DURATION AGAIN).
TIME is where it goes on.  In an item that GOES-ON after a part that is the
start of one left in its last tenth.  AGAIN is whether it was begun again
since it was done."
  (pcase-let ((`(,done ,time ,duration ,_ ,begun) facts))
    (list done (and time (not (and goes-on duration (>= time (* 0.9 duration)))) time) duration
          (and done begun (>= begun done)))))

(defun library-part-over-p (before time duration paused)
  "Whether a player at TIME of DURATION has all but played to the end.
What plays goes on a little at a time, from BEFORE, what it told last of it, or
nil: going there is no playing, nor is going on while PAUSED."
  (and before (not paused) (> duration 0) (< 0 (- time before) 10) (>= time (* 0.9 duration))))

(defun library-parts-finished-p (told)
  "Whether the part of which TOLD (`library-part-told') is over: done, and not
begun again since."
  (and (car told) (not (nth 3 told))))

;;;; What is kept of them

(defvar library-left-functions nil
  "Functions told the id of an item once where it was left, or what of it is
done, is saved.")

(defun library--tell-left (id)
  "Tell `library-left-functions' of the item ID, whatever they make of it."
  (with-demoted-errors "Library: %S" (run-hook-with-args 'library-left-functions id)))

(defvar library--stamp 0 "What `library--now' said last.")

(defun library--now ()
  "The time now, to save something at: later each time it is asked."
  (setq library--stamp (max (float-time) (+ library--stamp 1e-5))))

(defun library--past (time)
  "TIME, when something was saved, or nil if that is still to come: a clock was
wrong then, and what it said keeps nothing from being saved."
  (and time (<= time (1+ (float-time))) time))

(defun library-part-named (file path)
  "Which part of the item at PATH, a folder, FILE names, or nil if none.
FILE is a whole name, or one in that folder."
  (when (and (stringp file) (directory-name-p path))
    (let ((whole (expand-file-name file path)))
      (and (string-prefix-p path whole) (not (equal path whole)) (substring whole (length path))))))

(defun library-part-left (item)
  "The part ITEM was left in, or nil."
  (library-part-named (alist-get 'filename (plist-get item :place)) (plist-get item :path)))

(defun library--parts-facts (item)
  "What is kept of the parts of ITEM, a table of `library-part-after''s FACTS by
part."
  (let ((facts (make-hash-table :test #'equal)) (left (library-part-left item)))
    (pcase-dolist (`(,part ,done ,time ,duration ,saved ,begun)
                   (library--select "SELECT part, done, time, duration, saved, at FROM parts LEFT JOIN begun USING (id, part) WHERE id = ?" (plist-get item :id)))
      (puthash part (list done time duration (library--past saved) begun) facts))
    ;; It may have been left there before places of parts were kept.
    (let-alist (plist-get item :place)
      (when (and left .time .duration (null (nth 1 (gethash left facts))))
        (puthash left (list (car (gethash left facts)) .time .duration nil (nth 4 (gethash left facts))) facts)))
    facts))

(defun library--goes-on-p (item)
  "Whether ITEM goes on with another part after one that is done."
  (and (library-type-parts (plist-get item :type)) t))

(defun library-parts-kept (item)
  "What is kept of the parts of ITEM, a table of `library-part-told' by part."
  (let ((kept (library--parts-facts item)) (goes-on (library--goes-on-p item)))
    (maphash (lambda (part facts) (puthash part (library-part-told facts goes-on) kept)) kept)
    kept))

(defun library-part-finished-p (item)
  "Whether the part ITEM was left in is over (`library-parts-finished-p')."
  (when-let* ((left (library-part-left item))) (library-parts-finished-p (gethash left (library-parts-kept item)))))

(defun library-part-text (item)
  "What the part ITEM was left in is called, as \"S1 E4\", \"lesson 5\" or its
title, or nil if it was left in none or has no others."
  (when-let* ((part (library-part-left item)))
    (pcase-let ((`(,_ ,number ,title) (library-parts-named part)) (type (plist-get item :type)))
      (or (library-parts-label (library-parts-named part) (eq type 'series))
          (and (> (or (alist-get 'parts-count (plist-get item :place)) 1) 1)
               (if number (format "%s %s" (or (cadr (library-type-parts type)) "part") number) title))))))

(defun library--note-part (id facts part event at)
  "Keep of PART of the item ID, of which the FACTS are known, what EVENT AT a
time makes of it (`library-part-after')."
  (pcase-let ((`(,done ,time ,duration ,saved ,begun) (puthash part (library-part-after (gethash part facts) event at) facts)))
    (library--do "INSERT OR REPLACE INTO parts (id, part, done, time, duration, saved) VALUES (?, ?, ?, ?, ?, ?)" id part done time duration saved)
    (when begun (library--do "INSERT OR REPLACE INTO begun (id, part, at) VALUES (?, ?, ?)" id part begun))))

(defun library-part-done (id parts &optional undo at)
  "Have PARTS of the item ID be done, or with UNDO not; where they were left stays.
AT is when, by default now."
  (let ((id (library--id id)) (at (or at (library--now))))
    (with-sqlite-transaction (library--database)
      (let ((facts (library--parts-facts (library-item id))))
        (dolist (part parts) (library--note-part id facts part (if undo 'undone 'done) at))))
    (library--tell-left id)))

(defun library--player-part (place)
  "The part PLACE, as it is saved, says a player was in, or nil.
A document in the folder is none."
  (let-alist place
    (and .time (stringp .filename) (string-prefix-p library-scan-mark .filename) (not (equal .filename library-scan-mark))
         (substring .filename (length library-scan-mark)))))

(defun library--at-its-own-time (place told)
  "PLACE, in a part of which TOLD (`library-part-told'), at the time of that."
  (pcase-let ((`(,_ ,time ,duration) told) (place (copy-alist place)))
    (setf (alist-get 'time place) (or time 0)
          (alist-get 'duration place nil t) (and time duration))
    place))

(defun library--write-left (item facts place at)
  "Save that ITEM, now kept, was at PLACE AT a time, unless it was opened since.
Of a part it is at the time that FACTS, those of its parts, have of that."
  (let* ((path (plist-get item :path)) (opened (library--past (plist-get item :opened))) (newer (>= at (or opened 0)))
         (place (if newer place (library-scan-swap (plist-get item :place) path library-scan-mark))) (part (library--player-part place)))
    (when part (setq place (library--at-its-own-time place (library-part-told (gethash part facts) (library--goes-on-p item)))))
    (library--do "UPDATE items SET place = ?, opened = ?, digest = ifnull(digest, '') WHERE id = ?"
                 (and place (prin1-to-string place)) (if newer at opened) (plist-get item :id))))

(defun library--write-place (place at id &optional begun)
  "Save that a buffer had the item ID at PLACE AT a time.
With BEGUN a player began the part that is in then."
  (with-sqlite-transaction (library--database)
    (when-let* ((item (library-item id)))
      (let ((facts (library--parts-facts item)) (part (library--player-part place)))
        (when part
          (when begun (library--note-part id facts part 'begin at))
          (library--note-part id facts part (let-alist place (list 'left .time .duration)) at))
        (library--write-left item facts place at))))
  (library--tell-left id))

;;;; What there is of them

(defun library-parts-read (id then)
  "Have a worker read what parts the item ID has, and call THEN once.
It is given their names, in the order they are played, and nil, or nil and why
they could not be read."
  (let ((path (plist-get (library-item id) :path)))
    (unless (and path (directory-name-p path)) (user-error "It is no folder of things to play"))
    (isolate-on-done
     (isolate-spawn 'library-scan-probe path (library--extensions) (library--folders) :require '(library-scan))
     (lambda (job)
       (let ((probe (condition-case err (isolate-await job) ((error quit) (error-message-string err))))
             (now (plist-get (library-item id) :path)))
         (cond ((not (and now (directory-name-p now))) (funcall then nil "It is no longer there"))
               ((not (equal path now)) (library-parts-read id then))
               ((stringp probe) (funcall then nil probe))
               (t (funcall then (cdr probe) nil))))))))

(provide 'library-parts)
;;; library-parts.el ends here
