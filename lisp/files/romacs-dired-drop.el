;;; romacs-dired-drop.el --- Copy files let go on a listing  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Files another program lets go on a listing are copied to its directory by
;; one `dired-create-files', so `n', `!', backups and the log are those of
;; `dired-do-copy'.  Wherever point is, inserted subdirectories included, they
;; go to the directory the listing is of.  What a copy could destroy unasked
;; is skipped: a link's target, any of the files let go, or files of a folder
;; that is there already.  A file the user gives up is replaced by a whole
;; copy, never written into: its other names, and what a link put there
;; meanwhile leads to, stay as they are.

;;; Code:

(require 'dnd)

(defvar dired-keep-marker-copy)
(defvar dired-copy-dereference)
(defvar dired-copy-preserve-time)
(defvar dired-recursive-copies)
(declare-function dired-copy-file-recursive "dired-aux" (from to ok-flag &optional preserve-time top recursive dereference))
(declare-function dired-create-files "dired-aux" (file-creator operation fn-list name-constructor &optional marker-char on-success))
(declare-function dired-dnd-handle-local-file "dired" (uri action))
(declare-function dired-handle-overwrite "dired-aux" (to))
(declare-function dired-goto-file "dired" (file))
(declare-function dired-current-directory "dired" (&optional localp))
(declare-function romacs-drop-confirm "romacs-drop" (pane says))
(declare-function dired-log "dired" (log &rest args))

(defun romacs-dired-drop--refusal ()
  "Why this listing takes no files, or nil."
  (cond ((file-remote-p default-directory) "Files are not uploaded: drop them on a directory of this computer")
        ((derived-mode-p 'wdired-mode) "Finish renaming here, then drop the files again")))

(defun romacs-dired-drop--directory ()
  "The directory this listing's files are dropped to, wherever point is."
  (file-name-as-directory (expand-file-name default-directory)))

(defun romacs-dired-drop--identity (file)
  "What tells FILE, or the one it leads to, from any other, or nil for none."
  (and-let* ((attributes (file-attributes (file-truename file)))) (file-attribute-file-identifier attributes)))

(defun romacs-dired-drop--identities (files)
  "The identities of FILES, as the keys of a hash table."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (file files table)
      (when-let* ((id (romacs-dired-drop--identity file))) (puthash id t table)))))

(defun romacs-dired-drop--skip (from to sources)
  "Why FROM is not to be copied as TO, a name in the listing, or nil.
SOURCES has the identities of all the files let go."
  (cond ((directory-name-p to) "It has no name")
        ((file-symlink-p to) "A link has its name, and what that leads to would be overwritten")
        ((and (file-exists-p to) (gethash (romacs-dired-drop--identity to) sources))
         "What has its name is one of the files let go")
        ((file-directory-p to) "A directory has its name")
        ((and (file-exists-p to) (not (file-regular-p to))) "What has its name is no ordinary file")
        ((not (file-directory-p from)) nil)
        ((file-exists-p to) "A file has its name")
        ((file-in-directory-p (file-name-directory to) from) "The directory is inside it")))

(defun romacs-dired-drop--to (from directory sources)
  "The name to copy FROM to in DIRECTORY, or nil with the reason in the log.
SOURCES is as for `romacs-dired-drop--skip'."
  (let* ((to (concat directory (file-name-nondirectory from))) (why (romacs-dired-drop--skip from to sources)))
    (if why (ignore (dired-log "Not copied: `%s'\n%s\n" from why)) to)))

(defun romacs-dired-drop--copy-as (from to)
  "Copy FROM as TO, which must not be there, as Dired is set to copy."
  (dired-copy-file-recursive from to nil dired-copy-preserve-time t dired-recursive-copies dired-copy-dereference))

(defun romacs-dired-drop--replace (from to)
  "Put a copy of FROM in the place of TO, once it is whole."
  (let ((new (make-temp-name (concat (file-name-directory to) ".romacs-drop-"))))
    (unwind-protect
        (progn (romacs-dired-drop--copy-as from new)
               (dired-handle-overwrite to)
               (rename-file new to t))
      (when (file-attributes new) (delete-file new)))))

(defun romacs-dired-drop--creator (sources)
  "The file creator of `dired-create-files' for files let go.
SOURCES is as for `romacs-dired-drop--skip'.  A question may have waited
since a name was found good: it is asked of again."
  (lambda (from to confirmed)
    (when-let* ((why (romacs-dired-drop--skip from to sources))) (signal 'file-error (list "Not copied" why to)))
    (if confirmed (romacs-dired-drop--replace from to) (romacs-dired-drop--copy-as from to))))

(defun romacs-dired-drop--copy (paths)
  "Copy PATHS to the directory of this listing, asking before it overwrites."
  (when-let* ((why (romacs-dired-drop--refusal))) (user-error "%s" why))
  (require 'dired-aux)
  (let* ((directory (romacs-dired-drop--directory)) (files (mapcar #'directory-file-name paths))
         (sources (romacs-dired-drop--identities files))
         (pane (selected-window))
         (confirm (and (display-graphic-p) (eq (window-buffer pane) (current-buffer))))
         (copied nil))
    (save-excursion
      ;; Asked of each when its turn comes: the last copy may have made it.
      (dired-create-files (romacs-dired-drop--creator sources) "Copy" files
                          (lambda (from) (romacs-dired-drop--to from directory sources))
                          dired-keep-marker-copy (and confirm (lambda (count) (setq copied count)))))
    ;; Each came in where point is: read once more, they are in their order.
    (with-temp-message (current-message) (revert-buffer))
    (when (and copied (> copied 0) (window-live-p pane) (eq (window-buffer pane) (current-buffer)))
      ;; Leave point in an inserted subdirectory if the user was there.
      (when (equal (dired-current-directory) directory)
        (dired-goto-file (concat directory (file-name-nondirectory (car files)))))
      (require 'romacs-drop)
      (message nil)
      (romacs-drop-confirm pane (list 'check (format (ngettext "Copied %d file" "Copied %d files" copied) copied)
                                      (abbreviate-file-name (directory-file-name directory)))))))

(defun romacs-dired-drop (uris action)
  "Copy the files of URIS to the directory of this listing.
ACTION is `copy' or `private', or else one for each of them with
`dired-dnd-handle-local-file'."
  (if (memq action '(copy private))
      (progn (romacs-dired-drop--copy (delq nil (mapcar (lambda (uri) (dnd-get-local-file-name uri t)) uris)))
             action)
    (let (did)
      (dolist (uri uris did) (setq did (dired-dnd-handle-local-file uri action))))))

(put 'romacs-dired-drop 'dnd-multiple-handler t)
(put 'romacs-dired-drop 'romacs-drop-label
     (lambda (what)
       (or (romacs-dired-drop--refusal)
           (list 'copy (concat "Copy " what) (abbreviate-file-name (directory-file-name (romacs-dired-drop--directory)))))))

(provide 'romacs-dired-drop)
;;; romacs-dired-drop.el ends here
