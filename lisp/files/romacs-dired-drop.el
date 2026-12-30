;;; romacs-dired-drop.el --- Copy files let go on a listing  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Files another program lets go on a listing are copied to its directory by
;; one `dired-create-files', so `n', `!', backups and the log are those of
;; `dired-do-copy'.  Wherever point is, inserted subdirectories included, they
;; go to the directory the listing is of.  What a copy could destroy unasked
;; is skipped: a link's target, or files of a folder that is there already.

;;; Code:

(require 'dnd)

(defvar dired-keep-marker-copy)
(declare-function dired-copy-file "dired-aux" (from to ok-flag))
(declare-function dired-create-files "dired-aux" (file-creator operation fn-list name-constructor &optional marker-char))
(declare-function dired-dnd-handle-local-file "dired" (uri action))
(declare-function dired-log "dired" (log &rest args))

(defun romacs-dired-drop--refusal ()
  "Why this listing takes no files, or nil."
  (cond ((file-remote-p default-directory) "Files are not uploaded: drop them on a directory of this computer")
        ((derived-mode-p 'wdired-mode) "Finish renaming here, then drop the files again")))

(defun romacs-dired-drop--directory ()
  "The directory this listing's files are dropped to, wherever point is."
  (expand-file-name default-directory))

(defun romacs-dired-drop--skip (from to)
  "Why FROM is not to be copied as TO, a name in the listing, or nil."
  (cond ((directory-name-p to) "It has no name")
        ((file-symlink-p to) "A link has its name, and what that leads to would be overwritten")
        ((and (file-exists-p to) (file-equal-p from to)) "It is that very file")
        ((file-directory-p to) "A directory has its name")
        ((not (file-directory-p from)) nil)
        ((file-exists-p to) "A file has its name")
        ((file-in-directory-p (file-name-directory to) from) "The directory is inside it")))

(defun romacs-dired-drop--to (from directory)
  "The name to copy FROM to in DIRECTORY, or nil with the reason in the log."
  (let* ((to (concat directory (file-name-nondirectory from))) (why (romacs-dired-drop--skip from to)))
    (if why (ignore (dired-log "Not copied: `%s'\n%s\n" from why)) to)))

(defun romacs-dired-drop--copy (paths)
  "Copy PATHS to the directory of this listing, asking before it overwrites."
  (when-let* ((why (romacs-dired-drop--refusal))) (user-error "%s" why))
  (require 'dired-aux)
  (let ((directory (romacs-dired-drop--directory)))
    ;; Asked of each when its turn comes: the last copy may have made it.
    (dired-create-files #'dired-copy-file "Copy" (mapcar #'directory-file-name paths)
                        (lambda (from) (romacs-dired-drop--to from directory))
                        dired-keep-marker-copy)))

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
