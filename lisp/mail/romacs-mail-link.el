;;; romacs-mail-link.el --- Cite a single mail by name  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Encode a daemon name as one opaque path.  Opening it reuses the
;; single-message view, which owns the request and its cancellation.

;;; Code:

(require 'url-util)
(autoload 'romacs-mail-show-message-in "romacs-mail-show")

(defun romacs-mail-link (name)
  "Return a link to the daemon's stable mail NAME."
  (concat "mail:" (url-hexify-string name)))

(defun romacs-mail-link-open (path)
  "Show only the message named by percent-encoded PATH."
  (let* ((case-fold-search nil)
         (name (decode-coding-string (url-unhex-string path) 'utf-8-unix)))
    (unless (and (string-match-p "~[0-9a-f]\\{32\\}\\'" name)
                 (> (length name) 33)
                 (not (string-match-p "[^\000-\U0010ffff]" name))
                 (not (string-match-p "%" (replace-regexp-in-string "%[[:xdigit:]][[:xdigit:]]" "" path))))
      (user-error "Expected a percent-encoded mail name with its stamp"))
    (switch-to-buffer (generate-new-buffer "*Mail message*"))
    (romacs-mail-show-message-in (current-buffer) name nil)))

(provide 'romacs-mail-link)
;;; romacs-mail-link.el ends here
