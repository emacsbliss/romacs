;;; romacs-agent-mail-test-support.el --- The drafts that a mail test made -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The tests of the mail tools can run in a session that has its own drafts,
;; and a hook of the user's can write one meanwhile, by a tool too.  So a test
;; ends only what it made itself, and the draft of a tool that it called: the
;; one composed from the very arguments of its call.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-mail-compose)

(defvar romacs-agent-mail-test--drafts nil
  "What a test made, or a tool that it called, newest first.")

(defvar romacs-agent-mail-test--calls nil
  "The arguments of each call of a tool that a test made, by identity.")

(defun romacs-agent-mail-test--own (buffer)
  "Have BUFFER, made by a test, end with it, and return BUFFER."
  (cl-pushnew buffer romacs-agent-mail-test--drafts)
  buffer)

(defun romacs-agent-mail-test--arguments (&rest pairs)
  "The arguments PAIRS for a call by a test, whose draft is the test's."
  (car (push (apply #'romacs-mcp--object pairs) romacs-agent-mail-test--calls)))

(defun romacs-agent-mail-test--encoding ()
  "The buffers in which mails are being encoded."
  (cl-remove-if-not (lambda (buffer) (string-prefix-p " *romacs-agent-mail-encode*" (buffer-name buffer))) (buffer-list)))

(defun romacs-agent-mail-test--own-p ()
  "Non-nil in what a test made, or where a mail is encoded.
What a test puts on a hook is for these, and not for a draft of the user's."
  (or (memq (current-buffer) romacs-agent-mail-test--drafts) (memq (current-buffer) (romacs-agent-mail-test--encoding))))

(defun romacs-agent-mail-test--end-drafts ()
  "Kill what a test made."
  (dolist (draft romacs-agent-mail-test--drafts)
    (when (buffer-live-p draft)
      (with-current-buffer draft (set-buffer-modified-p nil))
      (let ((kill-buffer-query-functions nil)) (kill-buffer draft)))))

(defun romacs-agent-mail-test--call-with-drafts (body)
  "Call BODY, then kill what it made, and the drafts of the tools it called."
  (let ((romacs-agent-mail-test--drafts nil) (romacs-agent-mail-test--calls nil)
        (compose (symbol-function 'romacs-agent-mail--compose-in)))
    (unwind-protect
        ;; SMELL(test-stub): It does as ever.  Its arguments say whose the draft is.
        (cl-letf (((symbol-function 'romacs-agent-mail--compose-in)
                   (lambda (draft mode arguments &rest more)
                     (when (memq arguments romacs-agent-mail-test--calls) (romacs-agent-mail-test--own draft))
                     (apply compose draft mode arguments more))))
          (funcall body))
      (romacs-agent-mail-test--end-drafts))))

(provide 'romacs-agent-mail-test-support)
;;; romacs-agent-mail-test-support.el ends here
