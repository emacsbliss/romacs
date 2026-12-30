;;; romacs-agent-mail-lifecycle-tests.el --- What the mail tools hold and let go -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What a call of the mail tools takes, asks and leaves behind, also when it
;; fails, is withdrawn or outlives the daemon it asked.  No daemon runs and no
;; mail is sent: the tests answer what was asked.  They end only the drafts and
;; files they made, so that they can run in a session that has its own.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent)
(require 'romacs-mail-bridge)
(require 'romacs-mail-search)
(require 'romacs-mail-send)

(defvar romacs-mcp--deferred)

(defvar romacs-agent-mail-lifecycle-tests--asked nil
  "What the daemon was asked, newest first, each (METHOD PARAMS REPLY).")

(defvar romacs-agent-mail-lifecycle-tests--drafts nil
  "The buffers that became drafts, newest first.")

(defun romacs-agent-mail-lifecycle-tests--ask (method params &optional reply admit)
  "Note that METHOD was asked with PARAMS for REPLY, unless ADMIT withdraws it."
  (if (and admit (not (funcall admit)))
      (funcall reply nil (romacs-mail--error "withdrawn" "Withdrawn"))
    (push (list method params reply) romacs-agent-mail-lifecycle-tests--asked)))

(defun romacs-agent-mail-lifecycle-tests--end-drafts ()
  "Kill the drafts of a test."
  (dolist (draft romacs-agent-mail-lifecycle-tests--drafts)
    (when (buffer-live-p draft)
      (with-current-buffer draft (set-buffer-modified-p nil))
      (let ((kill-buffer-query-functions nil)) (kill-buffer draft)))))

(defmacro romacs-agent-mail-lifecycle-tests--with (accounts &rest body)
  "Run BODY with the mail ACCOUNTS and nothing of the session that runs it.
Its files go to `dir', a directory of its own."
  (declare (indent 1) (debug t))
  `(ert-with-temp-directory dir
     :suffix "-rmail"
     (let* ((process-environment (cons (concat "XDG_RUNTIME_DIR=" dir) process-environment))
            (romacs-mail-accounts ,accounts) (romacs-mail-saved-searches nil)
            (romacs-mail--conn nil) (romacs-agent-mail--free-slots nil)
            (romacs-mcp--active nil) (romacs-mcp--deferred nil)
            (timer-list nil) (timer-idle-list nil) (undo-auto-current-boundary-timer nil)
            (undo-auto--undoably-changed-buffers nil)
            (romacs-agent-mail-lifecycle-tests--asked nil) (romacs-agent-mail-lifecycle-tests--drafts nil)
            (message-buffer-list nil) (message-auto-save-directory nil) (inhibit-message t)
            (message-mode-hook (cons (lambda () (push (current-buffer) romacs-agent-mail-lifecycle-tests--drafts))
                                     message-mode-hook)))
       (unwind-protect
           (save-window-excursion
             (save-current-buffer
               (cl-letf (((symbol-function 'romacs-mail-request) #'romacs-agent-mail-lifecycle-tests--ask))
                 ,@body)))
         (romacs-agent-mail-lifecycle-tests--end-drafts)))))

(defconst romacs-agent-mail-lifecycle-tests--work
  '(("Work" :address "me@example.org" :name "Me" :smtp "smtp.example.org:587"))
  "An account that sends.")

(defun romacs-agent-mail-lifecycle-tests--call (name &rest arguments)
  "MCP's answer of the tool NAME to ARGUMENTS: JSON, (error TEXT), or deferred."
  (let ((answer (romacs-mcp--call (romacs-mcp--object "name" name "arguments" (apply #'romacs-mcp--object arguments)) t)))
    (if (consp answer) answer
      (let ((text (gethash "text" (aref (gethash "content" answer) 0))))
        (if (eq t (gethash "isError" answer)) (list 'error text) (json-parse-string text))))))

(defun romacs-agent-mail-lifecycle-tests--refused (name &rest arguments)
  "What the tool NAME says against ARGUMENTS, for which nothing is asked."
  (let ((answer (apply #'romacs-agent-mail-lifecycle-tests--call name arguments)))
    (should (eq 'error (car-safe answer)))
    (should-not romacs-agent-mail-lifecycle-tests--asked)
    (cadr answer)))

(defun romacs-agent-mail-lifecycle-tests--draft (file)
  "A draft of the user's, saved, with text and FILE, made for it, attached."
  (write-region "plan" nil file nil 'silent)
  (romacs-mail-compose "a@example.org" "Plans")
  (message-goto-body)
  (insert "As agreed.\n")
  (mml-attach-file file "text/plain" nil "attachment")
  (set-buffer-modified-p nil)
  (current-buffer))

(defun romacs-agent-mail-lifecycle-tests--state (draft)
  "All of DRAFT that a call that fails must leave as it was."
  (with-current-buffer draft
    (list (buffer-string) (buffer-modified-p) message-sent-message-via
          (append (romacs-agent-mail--compose-attachments draft) nil))))

(ert-deftest romacs-agent-mail-lifecycle-a-draft-is-sent-as-it-is-or-not-at-all ()
  "Whoever names a draft and other recipients is told so.  The draft's own got it."
  (romacs-agent-mail-lifecycle-tests--with romacs-agent-mail-lifecycle-tests--work
    (let* ((draft (romacs-agent-mail-lifecycle-tests--draft (expand-file-name "plan.txt" dir))) (name (buffer-name draft))
           (before (romacs-agent-mail-lifecycle-tests--state draft)))
      (dolist (more `(("to" "b@example.org") ("cc" ["b@example.org"]) ("body" "Another.") ("mode" "compose")
                      ("quote" :false) ("message" "a@example.org") ("headers" ,(romacs-mcp--object "X-Note" "1"))))
        (dolist (dry '(nil ("dry_run" t)))
          (ert-info ((format "%S %S" more dry))
            (let ((why (apply #'romacs-agent-mail-lifecycle-tests--refused "mail_send" "draft" name (append more dry))))
              (should (string-match-p (format "\\bdraft\\b.*\\b%s\\b" (car more)) why)))
            (should (equal before (romacs-agent-mail-lifecycle-tests--state draft))))))
      (should-not (directory-files-recursively dir "\\.eml\\'"))
      ;; What is null was not given.
      (let ((sent (romacs-agent-mail-lifecycle-tests--call
                   "mail_send" "draft" name "to" :null "dry_run" t "instance" (gethash "instance" (romacs-mcp-identity)))))
        (should (equal '("dry_run" "a@example.org") (list (gethash "status" sent) (gethash "to" sent))))))))

(ert-deftest romacs-agent-mail-lifecycle-a-provider-s-servers-count-everywhere ()
  "What `mail_status' says an account can do, sending and syncing do."
  (let ((reads '("Reads" :address "reads@example.org" :imap "imap.example.org"))
        (able (lambda ()
                (let ((call (romacs-agent-mail-lifecycle-tests--call "mail_status")))
                  (pcase-dolist (`(,_ ,_ ,reply) (nreverse (cl-shiftf romacs-agent-mail-lifecycle-tests--asked nil)))
                    (funcall reply (romacs-mcp--object) nil))
                  (mapcar (lambda (account) (list (gethash "can_send" account) (gethash "can_sync" account)))
                          (gethash "accounts" (car (funcall (nth 1 call)))))))))
    (romacs-agent-mail-lifecycle-tests--with (list reads '("Gmail" :address "me@gmail.com" :provider gmail))
      (should (equal '((:false t) (t t)) (funcall able)))
      (dolist (from '(nil ("from" "Gmail")))
        (let ((sent (apply #'romacs-agent-mail-lifecycle-tests--call "mail_send" "to" "a@example.org" "dry_run" t from)))
          (should (hash-table-p sent))
          (should (equal "me@gmail.com" (gethash "from" sent)))))
      (let ((sync (romacs-agent-mail-lifecycle-tests--call "mail_sync")))
        (should (equal '("sync") (mapcar #'car romacs-agent-mail-lifecycle-tests--asked)))
        (funcall (nth 2 (car romacs-agent-mail-lifecycle-tests--asked)) (romacs-mcp--object) nil)
        (should (equal ["Reads" "Gmail"] (gethash "syncable_accounts" (car (funcall (nth 1 sync))))))))
    ;; Said to have none, an account has none.
    (romacs-agent-mail-lifecycle-tests--with '(("Gmail" :address "me@gmail.com" :provider gmail :smtp nil :imap nil))
      (should (equal '((:false :false)) (funcall able)))
      (should (string-search "no SMTP" (romacs-agent-mail-lifecycle-tests--refused
                                        "mail_send" "to" "a@example.org" "dry_run" t)))
      (should (equal "noop" (gethash "status" (romacs-agent-mail-lifecycle-tests--call "mail_sync"))))
      (should-not romacs-agent-mail-lifecycle-tests--asked))))

(provide 'romacs-agent-mail-lifecycle-tests)
;;; romacs-agent-mail-lifecycle-tests.el ends here
