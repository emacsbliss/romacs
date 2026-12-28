;;; romacs-agent-now.el --- The tool call a session is in  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; `romacs-agent-activity' names the tool a turn called last, also long
;; after that call ended.  Here is which calls are still open, and how
;; the last one went, for views that say what a session does now.
;; Kept in memory alone, by the session's own events.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-rows)
(require 'romacs-agent-shell)
(require 'romacs-truncate)

;;; A call in a few plain words

(defun romacs-agent-now--file (verb input)
  "VERB and the name of the file INPUT is about, how many more if several."
  (let* ((changes (romacs-agent-rows--get input "changes"))
         (paths (cond ((romacs-agent-rows--field input "file_path") (list (romacs-agent-rows--field input "file_path")))
                      ((vectorp changes) (mapcar (lambda (change) (romacs-agent-rows--field change "path")) changes))
                      (t (append (romacs-agent-rows--get input "read_paths") nil))))
         (path (car paths)))
    (concat verb
            (when (stringp path) (concat " " (file-name-nondirectory (directory-file-name path))))
            (when (cdr paths) (format " +%d" (length (cdr paths)))))))

(defun romacs-agent-now-brief (name input)
  "What a call of tool NAME with INPUT does, as plain words on one line:
no glyph, directory or payload, for a view with room for a few words."
  (let ((key (romacs-agent-rows-name name)))
    (cl-flet ((said (&rest keys) (cl-some (lambda (key) (romacs-agent-rows--said input key)) keys)))
      (cond
       ((not (hash-table-p input)) (romacs-agent-rows-name name t))
       ((and (equal key "Read") (romacs-agent-rows--skill-name (said "file_path")))
        (concat "Read skill " (romacs-agent-rows--skill-name (said "file_path"))))
       ((or (equal key "Read") (and (equal key "Bash") (or (said "file_path") (romacs-agent-rows--get input "read_paths"))))
        (romacs-agent-now--file "Read" input))
       ((member key '("Edit" "MultiEdit")) (romacs-agent-now--file "Edit" input))
       ((equal key "Write") (romacs-agent-now--file "Write" input))
       ((said "pattern") (concat "Search " (romacs-first-line (said "pattern") 48)))
       ((equal key "Bash") (romacs-first-line (romacs-agent-shell-title input) romacs-agent-rows--widest))
       (t (let ((what (said "description" "title" "skill" "query" "url")))
            (concat (string-replace "_" " " (string-remove-prefix "romacs_" (romacs-agent-rows-name name t)))
                    (when what (concat " " (romacs-first-line what 48))))))))))

;;; The calls of a turn

(defvar romacs-agent-now--calls (make-hash-table :test #'eq :weakness 'key)
  "Each session's calls of its turn (`romacs-agent-now--after').")

(defun romacs-agent-now--last-line (output)
  "The last line of OUTPUT that says something, bounded, or nil."
  (when (stringp output)
    (let ((lines (split-string (substring output (- (min (length output) 400))) "\n" t "[ \t\r]+")))
      (when lines (romacs-first-line (car (last lines)) 200)))))

(defun romacs-agent-now--after (calls event)
  "CALLS once EVENT happened: (OPEN . LAST), or nil for none this turn.
OPEN are those running, newest first, each (ID NAME . INPUT); LAST is the
one that ended last, (STATE SAID NAME . INPUT), SAID the last line of a
failed one.  A subagent's do not count."
  (pcase (plist-get event :type)
    ((or 'done 'exit 'run 'unstarted) nil)
    ((and 'tool (guard (not (plist-get event :parent))))
     (let* ((id (plist-get event :id)) (open (car calls)) (ended (assoc id open)))
       (cond ((eq (plist-get event :state) 'started)
              (cons (cons (cl-list* id (plist-get event :name) (plist-get event :input)) (remq ended open)) (cdr calls)))
             (ended (let ((state (plist-get event :state)))
                      (cons (remq ended open)
                            (cl-list* state (and (eq state 'failed) (romacs-agent-now--last-line (plist-get event :output)))
                                      (cdr ended)))))
             (t calls))))
    (_ calls)))

(defun romacs-agent-now-follow (session event)
  "Keep what SESSION calls as of EVENT."
  (when (memq (plist-get event :type) '(tool done exit run unstarted))
    (if-let* ((calls (romacs-agent-now--after (gethash session romacs-agent-now--calls) event)))
        (puthash session calls romacs-agent-now--calls)
      (remhash session romacs-agent-now--calls))))

(add-hook 'romacs-agent-event-functions #'romacs-agent-now-follow)

(defun romacs-agent-now (session)
  "SESSION's call as (STATE . TEXT), nil when its turn made none yet.
STATE is `started' while the call runs, else how it ended, `completed'
or `failed'; TEXT is `romacs-agent-now-brief''s."
  (when-let* ((calls (gethash session romacs-agent-now--calls))
              (call (if (car calls) (cl-list* 'started nil (cdaar calls)) (cdr calls))))
    (cons (car call) (romacs-agent-now-brief (nth 2 call) (nthcdr 3 call)))))

(defun romacs-agent-now-error (session)
  "What SESSION's last call said as it failed, nil while another runs."
  (pcase (gethash session romacs-agent-now--calls) (`(nil failed ,said . ,_) said)))

(provide 'romacs-agent-now)
;;; romacs-agent-now.el ends here
