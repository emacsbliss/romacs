;;; romacs-agent-mail-test-support.el --- The drafts that a mail test made -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The tests of the mail tools can run in a session that has its own drafts,
;; and a hook of the user's can write one meanwhile.  So they end the drafts
;; that they or the tools they call made, each named as it is made, and none
;; that only became a draft as they ran.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-mail-compose)

(defvar romacs-agent-mail-test--drafts nil
  "The drafts and views that a test, or a tool it called, made, newest first.")

(defun romacs-agent-mail-test--own (buffer)
  "Have BUFFER, made by a test, end with it, and return BUFFER."
  (cl-pushnew buffer romacs-agent-mail-test--drafts)
  buffer)

(defun romacs-agent-mail-test--end-drafts ()
  "Kill what a test made."
  (dolist (draft romacs-agent-mail-test--drafts)
    (when (buffer-live-p draft)
      (with-current-buffer draft (set-buffer-modified-p nil))
      (let ((kill-buffer-query-functions nil)) (kill-buffer draft)))))

(defun romacs-agent-mail-test--call-with-drafts (body)
  "Call BODY, then kill the drafts that it, or a tool it called, made."
  (let ((romacs-agent-mail-test--drafts nil)
        (compose (symbol-function 'romacs-agent-mail--compose-in))
        (encode (symbol-function 'romacs-agent-mail--encode-message)))
    (unwind-protect
        ;; SMELL(test-stub): Both do as ever.  They are given the buffer of the call.
        (cl-letf (((symbol-function 'romacs-agent-mail--compose-in)
                   (lambda (draft &rest arguments) (apply compose (romacs-agent-mail-test--own draft) arguments)))
                  ;; SMELL(test-stub): As above.
                  ((symbol-function 'romacs-agent-mail--encode-message)
                   (lambda () (romacs-agent-mail-test--own (current-buffer)) (funcall encode))))
          (funcall body))
      (romacs-agent-mail-test--end-drafts))))

(provide 'romacs-agent-mail-test-support)
;;; romacs-agent-mail-test-support.el ends here
