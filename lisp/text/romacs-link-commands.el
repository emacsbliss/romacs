;;; romacs-link-commands.el --- Copy a citation or visit its sources  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Keep the clipboard and completion UI out of the index and link parsers.

;;; Code:

(require 'romacs-link)
(autoload 'gnosis-backlinks "gnosis-backlinks")
(autoload 'romacs-markdown--format-inline-link "romacs-markdown-links")
(declare-function org-id-get-create "org-id" (&optional force))
(declare-function org-link-make-string "ol" (link &optional description))
(declare-function org-link--add-to-stored-links "ol" (link desc))
(autoload 'library-open-existing-catalog "library")
(declare-function library-keep-link "library" (link))

(defun romacs-link--current ()
  "Resolve this command's target.  Only create an ID on request."
  (when (and buffer-file-name (derived-mode-p 'documents-mode))
    (library-open-existing-catalog))
  (or (romacs-link-here t)
      (and (derived-mode-p 'org-mode)
           (or (not buffer-read-only) (user-error "No ID here and this note is read-only"))
           (if (yes-or-no-p "This note or heading has no ID. Create one here? ")
               (progn (require 'org-id) (org-id-get-create) (romacs-link-here))
             (user-error "No ID here")))
      (user-error "Nothing to link to here")))

(defun romacs-link--yank (citation)
  "Insert CITATION in the receiving buffer's syntax."
  (pcase-let ((`(,link . ,title) citation))
    (insert (cond ((derived-mode-p 'org-mode) (org-link-make-string link title))
                  ((derived-mode-p 'romacs-markdown-mode 'markdown-mode
                                   'romacs-agent-composer-mode 'romacs-agent-log-mode)
                   (romacs-markdown--format-inline-link link title))
                  (t (format "%s (%s)" title link))))))

;;;###autoload
(defun romacs-link-copy ()
  "Copy a link here.  Yank in Org or Markdown, or use \\[org-insert-link]."
  (interactive)
  (pcase-let* ((`(,link . ,raw) (romacs-link--current))
               (text (string-clean-whitespace (substring-no-properties (or raw ""))))
               (title (cond ((not (string-empty-p text)) text)
                            ((string-prefix-p "id:" link) "Note")
                            (t (capitalize (car (romacs-link-split link)))))))
    (when (string-prefix-p "library:" link) (library-keep-link link))
    (require 'ol)
    (let ((inhibit-message t)) (org-link--add-to-stored-links link title))
    (kill-new (propertize (format "%s (%s)" title link)
                          'yank-handler (list #'romacs-link--yank (cons link title))))
    (message "Copied link to %s" title)))

;;;###autoload
(defun romacs-link-backlinks ()
  "Choose a note or card linking here.  Return with \\[org-mark-ring-goto]."
  (interactive)
  (let* ((link (car (romacs-link--current)))
         (key (if (string-prefix-p "docview:" link)
                  (romacs-link-key "gnosis-lecture" buffer-file-name)
                (romacs-link-destination link))))
    (if key (gnosis-backlinks key) (message "No backlinks found"))))

;;;###autoload (keymap-global-set "C-x M-l" #'romacs-link-copy)
;;;###autoload (keymap-global-set "C-x M-b" #'romacs-link-backlinks)

(provide 'romacs-link-commands)
;;; romacs-link-commands.el ends here
