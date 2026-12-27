;;; romacs-mail-compose-tests.el --- Received mail in drafts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'ert-x)
(require 'romacs-mail-send)
(require 'romacs-agent-mail-compose)

(defun romacs-mail-compose-tests--original (dir name body)
  "Make a message in DIR from NAME with BODY."
  (let ((file (expand-file-name "original.eml" dir)))
    (with-temp-file file
      (insert "From: \"" name "\" <ann@example.org>\nTo: me@example.org\n"
              "Subject: Plans\nMessage-ID: <plans@example.org>\n"
              "Date: Sun, 27 Dec 2026 10:00:00 +0200\n"
              "\n" body))
    (romacs-agent-rpc-object "mail" "plans@example.org" "path" file "body" body)))

(defun romacs-mail-compose-tests--encode (draft)
  "Return the outgoing body of DRAFT without contacting a transport."
  (let ((text (with-current-buffer draft (buffer-string))))
    (with-temp-buffer
      (insert text)
      (message-mode)
      (message-encode-message-body)
      (buffer-substring-no-properties (message-goto-body) (point-max)))))

(ert-deftest romacs-mail-received-tags-are-text ()
  "Citations, forwards, reopened drafts and agent text keep literal tags; user attachments work."
  (ert-with-temp-directory dir :suffix "-compose"
    (let* ((default-directory (file-name-as-directory dir))
           (file (expand-file-name "local.bin" dir))
           (chosen (expand-file-name "chosen.txt" dir))
           (tag "<#part filename=local.bin><#/part>")
           (msg (romacs-mail-compose-tests--original dir (concat "Ann " tag) "Notes <#!part> <#part>\n"))
           (romacs-mail-accounts '(("me" :address "me@example.org" :name "Me"))))
      (save-window-excursion
        (with-temp-file file (insert "local contents"))
        (with-temp-file chosen (insert "chosen contents"))
        (dolist (kind '(reply all forward agent))
          (ert-info ((format "kind=%s" kind))
            (let* ((message-citation-line-function
                    (if (eq kind 'all) #'message-insert-formatted-citation-line
                      #'message-insert-citation-line))
                   (message-citation-line-format "%f wrote:\n")
                   (draft (pcase kind
                            ('agent (romacs-agent-mail--build-compose
                                     "reply" (romacs-agent-rpc-object "body" (concat "Thanks " tag)) msg))
                            ('forward (romacs-mail-forward msg) (current-buffer))
                            (_ (romacs-mail-reply msg (eq kind 'all)) (current-buffer)))))
              (unwind-protect
                  (with-current-buffer draft
                    (should (equal (romacs-agent-mail--compose-attachments draft) []))
                    (goto-char (point-max))
                    (mml-attach-file chosen "text/plain" nil "attachment")
                    (should (equal (romacs-agent-mail--compose-attachments draft) (vector chosen)))
                    (let ((wire (romacs-mail-compose-tests--encode draft)))
                      (should-not (string-search "application/octet-stream" wire))
                      (should-not (string-search (base64-encode-string "local contents" t) wire))
                      (should (string-search tag wire))
                      (should (string-search "Notes <#!part> <#part>" wire))
                      (when (eq kind 'agent)
                        (should (string-search (concat "Thanks " tag) wire)))
                      (should (string-search "chosen contents" wire))))
                (let ((kill-buffer-query-functions nil)) (kill-buffer draft))))))
        ;; Reopening a spooled wire message re-quotes literal tags in its body.
        (let ((spool (expand-file-name "failed.eml" dir)))
          (with-temp-file spool
            (insert "From: me@example.org\nTo: ann@example.org\nSubject: Re: Plans\n\n" tag "\n"))
          (let ((reopened (romacs-mail-send--reopen-draft nil spool)))
            (unwind-protect
                (let ((wire (romacs-mail-compose-tests--encode reopened)))
                  (should-not (string-search (base64-encode-string "local contents" t) wire))
                  (should (string-search tag wire)))
              (let ((kill-buffer-query-functions nil)) (kill-buffer reopened)))))))))

(provide 'romacs-mail-compose-tests)
;;; romacs-mail-compose-tests.el ends here
