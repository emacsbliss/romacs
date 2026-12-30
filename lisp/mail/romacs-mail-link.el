;;; romacs-mail-link.el --- Cite a single mail by name  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Encode a daemon name as one opaque path.  Opening it goes to the buffer
;; that shows the message, or makes a single-message view, which owns the
;; request and its cancellation.

;;; Code:

(require 'url-util)
(defvar romacs-mail-show--tree)
(autoload 'romacs-mail-show-message-in "romacs-mail-show")
(autoload 'romacs-mail-buffer-of-message "romacs-mail-buffer")

(defun romacs-mail-link--stamped-p (name)
  "Whether NAME has a daemon stamp and a nonempty message ID."
  (let ((case-fold-search nil))
    (and (stringp name) (> (length name) 33)
         (string-match-p "~[0-9a-f]\\{32\\}\\'" name)
         (not (string-match-p "[^\000-\U0010ffff]" name)))))

(defun romacs-mail-link (name)
  "Return a link to the daemon's stable mail NAME, or nil without a stamp."
  (when (romacs-mail-link--stamped-p name)
    (concat "mail:" (url-hexify-string name))))

(defun romacs-mail-link-name (path)
  "Return the stamped name encoded by PATH, or nil for invalid input."
  (unless (string-match-p "%" (replace-regexp-in-string "%[[:xdigit:]][[:xdigit:]]" "" path))
    (let ((name (decode-coding-string (url-unhex-string path) 'utf-8-unix)))
      (and (romacs-mail-link--stamped-p name) name))))

(defun romacs-mail-link-target (path)
  "Canonicalize a mail PATH for the citation index."
  (when-let* ((name (romacs-mail-link-name path)))
    (url-hexify-string name)))

(defun romacs-mail-link-open (path)
  "Show only the message named by percent-encoded PATH."
  (let ((name (or (romacs-mail-link-name path)
                  (user-error "Expected a percent-encoded mail name with its stamp"))))
    (switch-to-buffer (or (romacs-mail-buffer-of-message name)
                          (generate-new-buffer "*romacs-mail-message: link*")))
    ;; One opened from a tree stays that tree's.
    (romacs-mail-show-message-in (current-buffer) name (bound-and-true-p romacs-mail-show--tree))))

(provide 'romacs-mail-link)
;;; romacs-mail-link.el ends here
