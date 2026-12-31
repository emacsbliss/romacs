;;; romacs-agent-mail-test-support.el --- The drafts that a mail test made -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The tests of the mail tools can run in a session that has its own drafts,
;; and a hook of the user's can write one meanwhile, by a tool too.  So a test
;; ends only what it made itself, and the draft of a tool that it called: the
;; one composed from the very arguments of its call.  Any other call of a tool
;; has the session's own accounts, and not the test's.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-mail-compose)
(require 'romacs-mcp)

(defvar romacs-mail-accounts)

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

(defun romacs-agent-mail-test--own-p ()
  "Non-nil in what a test, or a tool it called, made.
What a test puts on a hook is for that, and not for a mail of the user's."
  (memq (current-buffer) romacs-agent-mail-test--drafts))

(defun romacs-agent-mail-test--for-own (function)
  "FUNCTION for a hook or an option, which does nothing in a mail of the user's."
  (lambda (&rest arguments) (when (romacs-agent-mail-test--own-p) (apply function arguments))))

(defun romacs-agent-mail-test--end-drafts ()
  "Kill what a test made."
  (dolist (draft romacs-agent-mail-test--drafts)
    (when (buffer-live-p draft)
      (with-current-buffer draft (set-buffer-modified-p nil))
      (let ((kill-buffer-query-functions nil)) (kill-buffer draft)))))

(defvar romacs-agent-mail-test--encodes nil
  "Non-nil from when a draft of a test is to be encoded until it is.")

(defun romacs-agent-mail-test--call-with-drafts (body)
  "Call BODY, then kill what it made, and the drafts of the tools it called."
  (let ((romacs-agent-mail-test--drafts nil) (romacs-agent-mail-test--calls nil) (romacs-agent-mail-test--encodes nil)
        (compose (symbol-function 'romacs-agent-mail--compose-in))
        (spool (symbol-function 'romacs-agent-mail--encode-to-spool))
        (encode (symbol-function 'romacs-agent-mail--encode-message))
        (call (symbol-function 'romacs-mcp--call)))
    (unwind-protect
        ;; SMELL(test-stub): It does as ever.  Its arguments say whose the draft is.
        (cl-letf (((symbol-function 'romacs-agent-mail--compose-in)
                   (lambda (draft mode arguments &rest more)
                     (when (memq arguments romacs-agent-mail-test--calls) (romacs-agent-mail-test--own draft))
                     (apply compose draft mode arguments more)))
                  ;; SMELL(test-stub): As above.  A mail sent by a hook meanwhile has a draft of its own.
                  ((symbol-function 'romacs-agent-mail--encode-to-spool)
                   (lambda (draft)
                     (let ((romacs-agent-mail-test--encodes (memq draft romacs-agent-mail-test--drafts))) (funcall spool draft))))
                  ;; SMELL(test-stub): As above.  The buffer is made for it by the one before.
                  ((symbol-function 'romacs-agent-mail--encode-message)
                   (lambda ()
                     (when (cl-shiftf romacs-agent-mail-test--encodes nil) (romacs-agent-mail-test--own (current-buffer)))
                     (funcall encode)))
                  ;; SMELL(test-stub): As above.  A mail sent by a hook meanwhile is from the session's accounts.
                  ((symbol-function 'romacs-mcp--call)
                   (lambda (params &rest more)
                     (let ((romacs-mail-accounts (if (memq (gethash "arguments" params) romacs-agent-mail-test--calls) romacs-mail-accounts
                                                   (default-toplevel-value 'romacs-mail-accounts))))
                       (apply call params more)))))
          (funcall body))
      (romacs-agent-mail-test--end-drafts))))

(provide 'romacs-agent-mail-test-support)
;;; romacs-agent-mail-test-support.el ends here
