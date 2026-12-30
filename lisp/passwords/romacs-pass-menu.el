;;; romacs-pass-menu.el --- The password store as a list  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; `romacs-pass' lists the password store's entries, one per line, in
;; its folders, which open and close in place: a `romacs-list-mode'.  f
;; opens the folder at point and b closes the one point is in; RET copies
;; the entry at point (or opens its folder), and the header line names
;; the other keys.  The list shows names only: no secret is decrypted
;; until a command asks for one.

;;; Code:

(require 'romacs-pass)
(require 'romacs-key-hint)
(require 'romacs-list)
(require 'romacs-truncate)

(defvar warm-restart-regenerable)

(defgroup romacs-pass-menu nil
  "The password store's list."
  :group 'romacs-pass)

(defface romacs-pass-folder '((t :inherit font-lock-function-name-face))
  "A folder's line in the password store's list.")

(defface romacs-pass-entry '((t :inherit default))
  "An entry's line in the password store's list.")

(defvar-local romacs-pass-menu--open nil
  "The folders shown open, as names ending in a slash.")

(defvar-local romacs-pass-menu--entries nil
  "The store's entries, as last read.")

(defun romacs-pass-menu--rows (entries open)
  "The lines showing ENTRIES with the folders in OPEN open.
Each is (KIND NAME DEPTH): KIND `folder' (NAME ends in a slash) or
`entry'.  A folder comes before what it holds; what a closed folder
holds is not shown."
  (let ((rows nil) (seen (make-hash-table :test #'equal)))
    (dolist (entry entries)
      (let* ((parts (split-string entry "/"))
             (depth 0) (prefix "") (visible t))
        (dolist (part (butlast parts))
          (setq prefix (concat prefix part "/"))
          (when (and visible (not (gethash prefix seen)))
            (puthash prefix t seen)
            (push (list 'folder prefix depth) rows))
          (setq visible (and visible (member prefix open))
                depth (1+ depth)))
        (when visible (push (list 'entry entry depth) rows))))
    (nreverse rows)))

(defun romacs-pass-menu--line (row width)
  "ROW as a line WIDTH wide: a folder with a mark, whether it is open, or an
entry under where a folder's name starts."
  (let* ((name (plist-get row :id)) (indent (1+ (* 2 (plist-get row :depth))))
         (base (file-name-nondirectory (directory-file-name name)))
         (folder (eq (plist-get row :kind) 'folder)))
    (concat (make-string indent ?\s)
            (cond ((not folder) " ")
                  (t (propertize (if (plist-get row :open) "▾" "▸") 'face 'romacs-ui-rule-label)))
            ;; The mark can be wider than a column.
            (propertize " " 'display `(space :align-to ,(+ indent 2)))
            (propertize (romacs-truncate (if folder (concat base "/") base) (max 1 (- width indent 2)))
                        'face (if folder 'romacs-pass-folder 'romacs-pass-entry)))))

(defun romacs-pass-menu--redraw (&optional refresh)
  "Draw the store's entries, read anew with REFRESH."
  (when refresh (setq romacs-pass-menu--entries (romacs-pass-entries)))
  (romacs-list-render
   (current-buffer)
   (mapcar (pcase-lambda (`(,kind ,name ,depth))
             (list :id name :kind kind :depth depth :open (and (member name romacs-pass-menu--open) t)))
           (romacs-pass-menu--rows romacs-pass-menu--entries romacs-pass-menu--open))))

(defun romacs-pass-menu--empty ()
  "What the list says without an entry."
  (let ((directory (romacs-pass-directory)))
    (propertize (if (file-directory-p directory) "  No passwords yet. Insert one or generate it."
                  (format "  No password store in %s. Make one with pass init." (abbreviate-file-name (directory-file-name directory))))
                'face 'romacs-ui-muted)))

(defun romacs-pass-menu--at ()
  "The row at point as (KIND . NAME), or nil."
  (when-let* ((row (romacs-list-row))) (cons (plist-get row :kind) (plist-get row :id))))

(defun romacs-pass-menu--entry ()
  "The entry at point, or an error."
  (pcase (romacs-pass-menu--at)
    (`(entry . ,name) name)
    (_ (user-error "No entry on this line"))))

(defun romacs-pass-menu-open ()
  "Open the folder at point and move into it."
  (interactive nil romacs-pass-menu-mode)
  (pcase (romacs-pass-menu--at)
    (`(folder . ,name)
     (unless (member name romacs-pass-menu--open)
       (push name romacs-pass-menu--open)
       (romacs-pass-menu--redraw))
     (romacs-list-next))
    (_ (user-error "No folder on this line"))))

(defun romacs-pass-menu-close ()
  "Close the folder at point, or the one point is in, and move to it."
  (interactive nil romacs-pass-menu-mode)
  (let* ((at (or (romacs-pass-menu--at) (user-error "Not in a folder")))
         (folder (if (and (eq (car at) 'folder) (member (cdr at) romacs-pass-menu--open))
                     (cdr at)
                   (file-name-directory (directory-file-name (cdr at))))))
    (unless folder (user-error "Not in a folder"))
    (setq romacs-pass-menu--open
          (seq-remove (lambda (open) (string-prefix-p folder open)) romacs-pass-menu--open))
    (romacs-pass-menu--redraw)
    (romacs-list-goto folder)
    (romacs-list-highlight)))

(defun romacs-pass-menu-visit ()
  "Copy the entry at point, or open or close the folder at point."
  (interactive nil romacs-pass-menu-mode)
  (pcase (romacs-pass-menu--at)
    (`(entry . ,name) (romacs-pass-copy name))
    (`(folder . ,name) (if (member name romacs-pass-menu--open)
                           (romacs-pass-menu-close)
                         (romacs-pass-menu-open)))))

(defun romacs-pass-menu-copy ()
  "Copy the password of the entry at point."
  (interactive nil romacs-pass-menu-mode)
  (romacs-pass-copy (romacs-pass-menu--entry)))

(defun romacs-pass-menu-otp ()
  "Copy the one-time code of the entry at point."
  (interactive nil romacs-pass-menu-mode)
  (romacs-pass-otp (romacs-pass-menu--entry)))

(defun romacs-pass-menu-autotype ()
  "Type the user name and password of the entry at point."
  (interactive nil romacs-pass-menu-mode)
  (romacs-pass-autotype (romacs-pass-menu--entry)))

(defun romacs-pass-menu-edit ()
  "Edit the entry at point."
  (interactive nil romacs-pass-menu-mode)
  (romacs-pass-edit (romacs-pass-menu--entry)))

(defun romacs-pass-menu--folder ()
  "The folder of the line at point, as a name ending in a slash, or nil."
  (pcase (romacs-pass-menu--at)
    (`(folder . ,name) name)
    (`(entry . ,name) (file-name-directory name))))

(defun romacs-pass-menu-generate (entry)
  "Generate a password for a new ENTRY, read in the folder at point."
  (interactive (list (completing-read "Generate entry: " (romacs-pass-entries) nil nil
                                      (romacs-pass-menu--folder) 'romacs-pass-history))
               romacs-pass-menu-mode)
  (romacs-pass-generate entry))

(defun romacs-pass-menu-insert (entry)
  "Add an ENTRY, read in the folder at point."
  (interactive (list (completing-read "Insert entry: " (romacs-pass-entries) nil nil
                                      (romacs-pass-menu--folder) 'romacs-pass-history))
               romacs-pass-menu-mode)
  (romacs-pass--refuse-existing entry)
  (romacs-pass-insert entry (read-passwd (format "Password for %s: " entry) t)))

(defvar-keymap romacs-pass-menu-mode-map
  :parent romacs-list-mode-map
  "f" #'romacs-pass-menu-open
  "b" #'romacs-pass-menu-close
  "RET" #'romacs-pass-menu-visit
  "c" #'romacs-pass-menu-copy
  "o" #'romacs-pass-menu-otp
  "a" #'romacs-pass-menu-autotype
  "e" #'romacs-pass-menu-edit
  "+" #'romacs-pass-menu-generate
  "i" #'romacs-pass-menu-insert)

(defun romacs-pass-menu--header ()
  "The list's keys, those that fit."
  (romacs-key-hints-after " " '((romacs-pass-menu-visit . "copy") (romacs-pass-menu-otp . "code")
                                (romacs-pass-menu-autotype . "type") (romacs-pass-menu-edit . "edit")
                                (romacs-pass-menu-generate . "generate") (romacs-pass-menu-insert . "insert")
                                (romacs-pass-menu-open . "unfold") (romacs-pass-menu-close . "fold")
                                (revert-buffer . "refresh"))
                          'romacs-ui-muted))

(define-derived-mode romacs-pass-menu-mode romacs-list-mode "Pass"
  "The password store's entries, by folder.
\\{romacs-pass-menu-mode-map}"
  (setq-local romacs-list-redraw-function #'romacs-pass-menu--redraw
              romacs-list-shown-function (lambda () (romacs-pass-menu--redraw t))
              romacs-list-line-function #'romacs-pass-menu--line
              romacs-list-empty-function #'romacs-pass-menu--empty
              warm-restart-regenerable "the password store's list")
  (setq header-line-format '((:eval (romacs-pass-menu--header)))))

;;;###autoload
(defun romacs-pass ()
  "List the password store's entries."
  (interactive)
  (pop-to-buffer "*Password Store*")
  (unless (derived-mode-p 'romacs-pass-menu-mode) (romacs-pass-menu-mode))
  (romacs-pass-menu--redraw t))

(provide 'romacs-pass-menu)
;;; romacs-pass-menu.el ends here
