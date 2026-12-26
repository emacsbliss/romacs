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
It is the one LEFT, unless that is done; else the first that is not done
after the one done last, looked for from the start again after the end; else,
all being done, the one after that.  KEPT is `library-parts-kept''s."
  (cl-flet ((kept (part) (gethash part kept)))
    (if (and (member left parts) (null (car (kept left)))) left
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

;;;; What is kept of them

(defvar library-left-functions nil
  "Functions told the id of an item once where it was left, or what of it is
done, is saved.")

(defun library--tell-left (id)
  "Tell `library-left-functions' of the item ID, whatever they make of it."
  (with-demoted-errors "Library: %S" (run-hook-with-args 'library-left-functions id)))

(defconst library-parts--facts
  "CASE WHEN ifnull(at, 0) <= done THEN done END,
   CASE WHEN done IS NULL OR at > done OR time < 0.9 * duration THEN time END, duration"
  "The facts `library-parts-kept' has of a part, in SQL, of `library-parts--all'.")

(defconst library-parts--all "parts LEFT JOIN begun USING (id, part)" "What is kept of every part, in SQL.")

(defun library-part-left (item)
  "The part ITEM was left in, or nil."
  (let ((path (plist-get item :path)) (file (alist-get 'filename (plist-get item :place))))
    (and (stringp file) (directory-name-p path) (string-prefix-p path file) (not (equal path file))
         (substring file (length path)))))

(defun library-parts-kept (item)
  "What is kept of the parts of ITEM, a table by part.
Each is (DONE TIME DURATION).
DONE is when it was, or nil if it was started again since, and TIME, where it
goes on, and DURATION are seconds, or nil.  A TIME near its end is none."
  (let ((kept (make-hash-table :test #'equal)) (left (library-part-left item)))
    (pcase-dolist (`(,part . ,facts)
                   (library--select (format "SELECT part, %s FROM %s WHERE id = ?" library-parts--facts library-parts--all) (plist-get item :id)))
      (puthash part facts kept))
    ;; It may have been left there before places of parts were kept.
    (unless (or (null left) (car (gethash left kept)) (cadr (gethash left kept)))
      (let-alist (plist-get item :place) (puthash left (list (car (gethash left kept)) .time .duration) kept)))
    kept))

(defun library-part-finished-p (item)
  "Whether the part ITEM was left in is done, and not started again since."
  (when-let* ((left (library-part-left item)))
    (caar (library--select (format "SELECT %s FROM %s WHERE id = ? AND part = ?" library-parts--facts library-parts--all) (plist-get item :id) left))))

(defun library-part-text (item)
  "What the part ITEM was left in is called, as \"S1 E4\", \"lesson 5\" or its
title, or nil if it was left in none or has no others."
  (when-let* ((part (library-part-left item)))
    (pcase-let ((`(,_ ,number ,title) (library-parts-named part)) (type (plist-get item :type)))
      (or (library-parts-label (library-parts-named part) (eq type 'series))
          (and (> (or (alist-get 'parts-count (plist-get item :place)) 1) 1)
               (if number (format "%s %s" (or (cadr (library-type-parts type)) "part") number) title))))))

(defun library-part-done (id parts &optional undo)
  "Have PARTS of the item ID be done, or with UNDO not; where they were left stays."
  (let ((id (library--id id)))
    (with-sqlite-transaction (library--database)
      (dolist (part parts)
        (library--do "INSERT INTO parts (id, part, done) VALUES (?1, ?2, ?3) ON CONFLICT (id, part) DO UPDATE SET done = excluded.done"
                     id part (unless undo (float-time)))))
    (library--tell-left id)))

(defun library--part-played (id part at)
  "Have PART of the item ID be done, as it played to its end AT that time.
It has no place to go on from then.  Written late, it undoes nothing newer."
  (library--do "INSERT INTO parts (id, part, done, saved) VALUES (?1, ?2, ?3, ?3)
                  ON CONFLICT (id, part) DO UPDATE SET done = max(ifnull(done, 0), ?3), saved = max(ifnull(saved, 0), ?3),
                    time = CASE WHEN saved > ?3 THEN time END"
               id part at)
  (library--tell-left id))

(defun library--part-begun (id part time at)
  "Note that the user started PART of the item ID AT that time, from TIME.
If it was done it no longer is, until it is once more.  That a player goes on
to it by itself, or how long it plays, says nothing of that."
  (with-sqlite-transaction (library--database)
    (library--do "INSERT INTO begun VALUES (?1, ?2, ?3) ON CONFLICT (id, part) DO UPDATE SET at = max(at, ?3)" id part at)
    (library--do "UPDATE parts SET time = ?3, saved = ?4 WHERE id = ?1 AND part = ?2 AND ifnull(saved, 0) <= ?4" id part time at)))

(defun library--part-loading (id place)
  "PLACE, of the item ID, or if its part is still loading where that goes on.
One that is done starts from its beginning."
  (let-alist place
    (if (or .duration (null .part) (not (stringp .filename))) place
      (pcase (library--select (format "SELECT time FROM %s WHERE id = ? AND part = ? AND (done IS NULL OR at > done) AND time IS NOT NULL" library-parts--all)
                              id (string-remove-prefix library-scan-mark .filename))
        (`((,time)) `((time . ,time) ,@(assq-delete-all 'time (copy-sequence place))))
        (_ place)))))

(defun library--write-part (id place saved)
  "Save PLACE, of the item ID, as its part's own, left at the time SAVED.
That is whatever was marked, and over all that was left earlier.  One still
loading or at its end has no duration to tell, and is none."
  (let-alist place
    (when (and .duration (stringp .filename) (string-prefix-p library-scan-mark .filename) (not (equal .filename library-scan-mark)))
      (library--do "INSERT INTO parts (id, part, time, duration, saved) VALUES (?1, ?2, ?3, ?4, ?5)
                      ON CONFLICT (id, part) DO UPDATE SET time = excluded.time, duration = excluded.duration, saved = excluded.saved
                      WHERE excluded.saved >= ifnull(parts.saved, 0)"
                   id (substring .filename (length library-scan-mark)) .time .duration saved))))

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
