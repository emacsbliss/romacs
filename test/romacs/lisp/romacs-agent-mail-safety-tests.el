;;; romacs-agent-mail-safety-tests.el --- What mail hooks and late calls must leave alone -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A hook of the user's can go to another draft, fail, or outlast the call that
;; ran it.  No daemon runs and no mail is sent.  The tests refuse a session in
;; use (`romacs-mail-test-buffers--excursion').

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-mail-buffer-test-support "mail/romacs-mail-buffer-test-support"))
(require 'romacs-agent)
(require 'romacs-mail-bridge)
(require 'romacs-mail-search)
(require 'romacs-mail-send)
(require 'romacs-mail-show)

(defvar romacs-mcp--deferred)

(defvar romacs-agent-mail-safety-tests--asked nil
  "What the daemon was asked, newest first, each (METHOD PARAMS REPLY).")

(defvar romacs-agent-mail-safety-tests--made nil
  "The buffers a test made, newest first.")

(defvar romacs-agent-mail-safety-tests--seen nil
  "The buffers in which functions of a hook ran, newest first.")

(defun romacs-agent-mail-safety-tests--note ()
  "Note that the test made the current buffer."
  (cl-pushnew (current-buffer) romacs-agent-mail-safety-tests--made))

(defun romacs-agent-mail-safety-tests--ask (method params &optional reply admit)
  "Note that METHOD was asked with PARAMS for REPLY, unless ADMIT withdraws it."
  (if (and admit (not (funcall admit)))
      (funcall reply nil (romacs-mail--error "withdrawn" "Withdrawn"))
    (push (list method params reply) romacs-agent-mail-safety-tests--asked)))

(defmacro romacs-agent-mail-safety-tests--with (&rest body)
  "Run BODY with an account and nothing of the session that runs it.
Its files go to `dir', a directory of its own.  The buffer is a neutral one,
so that a hook bound in BODY is bound for all."
  (declare (indent 0) (debug t))
  `(romacs-mail-test-buffers--excursion
     (ert-with-temp-directory dir
       :suffix "-rmail"
       (with-temp-buffer
         (let* ((process-environment (cons (concat "XDG_RUNTIME_DIR=" dir) process-environment))
                (romacs-mail-accounts '(("Work" :address "me@example.org" :name "Me" :smtp "smtp.example.org:587")))
                (romacs-mail--conn nil) (romacs-agent-mail--free-slots nil)
                (romacs-mail--folders nil) (romacs-mail--tag-counts nil) (romacs-mail-tags-functions nil)
                (romacs-mail--tags-asked 0) (romacs-mail--tags-read 0) (romacs-mail--tags-old 0)
                (romacs-mail-changed-functions '(romacs-mail--tags-changed))
                (romacs-mcp--active nil) (romacs-mcp--deferred nil)
                (romacs-agent-mail-safety-tests--asked nil) (romacs-agent-mail-safety-tests--made nil)
                (romacs-agent-mail-safety-tests--seen nil)
                (message-auto-save-directory nil) (inhibit-message t) (message-generate-new-buffers 'unsent)
                (message-mode-hook (cons #'romacs-agent-mail-safety-tests--note message-mode-hook)))
           (cl-letf (((symbol-function 'romacs-mail-request) #'romacs-agent-mail-safety-tests--ask))
             ,@body))))))

(defun romacs-agent-mail-safety-tests--call (name &rest arguments)
  "MCP's answer of the tool NAME to ARGUMENTS: JSON, (error TEXT), or deferred."
  (let ((answer (romacs-mcp--call (romacs-mcp--object "name" name "arguments" (apply #'romacs-mcp--object arguments)) t)))
    (if (consp answer) answer
      (let ((text (gethash "text" (aref (gethash "content" answer) 0))))
        (if (eq t (gethash "isError" answer)) (list 'error text) (json-parse-string text))))))

(defun romacs-agent-mail-safety-tests--reply (method result)
  "Answer the last request, of METHOD, with RESULT."
  (let ((last (pop romacs-agent-mail-safety-tests--asked)))
    (should (equal method (car last)))
    (funcall (nth 2 last) result nil)))

(defun romacs-agent-mail-safety-tests--mine ()
  "A saved draft of the user's, with a copy to keep."
  (with-current-buffer (generate-new-buffer "*mine*")
    (insert "To: b@example.org\nFcc: ~/sent\nSubject: Mine\n" mail-header-separator "\nAs agreed.\n\n> > Nested.\n")
    (message-mode)
    (push-mark (point-min) t)
    (set-buffer-modified-p nil)
    (current-buffer)))

(defun romacs-agent-mail-safety-tests--state (draft)
  "All of DRAFT that what is done in another must leave as it was."
  (with-current-buffer draft
    (list (buffer-string) (buffer-modified-p) (point) (mark t) mode-name romacs-mail-send--kind header-line-format
          (bound-and-true-p romacs-mail-send--transport-mode) (bound-and-true-p romacs-mail-compose-minor-mode)
          (length (overlays-in (point-min) (point-max))))))

(defun romacs-agent-mail-safety-tests--strays (mine)
  "Two functions for a hook, each of which notes its buffer and goes to MINE."
  (let ((stray (lambda () (push (current-buffer) romacs-agent-mail-safety-tests--seen) (set-buffer mine))))
    (list (lambda () (funcall stray)) (lambda () (ignore 'second) (funcall stray)))))

(defun romacs-agent-mail-safety-tests--both-in (draft)
  "Check that both functions of a hook that strays ran in DRAFT, once each."
  (should (equal (list draft draft) romacs-agent-mail-safety-tests--seen)))

(ert-deftest romacs-agent-mail-safety-the-hooks-of-a-draft-s-modes-stay-in-it ()
  "What turns a draft into one of Romacs Mail changes no other draft,
wherever a hook of its minor modes goes."
  (dolist (hook '(romacs-mail-send--transport-mode-hook romacs-mail-send--transport-mode-on-hook
                  romacs-mail-compose-minor-mode-hook romacs-mail-compose-minor-mode-on-hook))
    (dolist (how '(compose restore))
      (ert-info ((format "%s, %s" hook how) :prefix "Hook: ")
        (romacs-agent-mail-safety-tests--with
          (let* ((mine (romacs-agent-mail-safety-tests--mine)) (before (romacs-agent-mail-safety-tests--state mine)))
            (with-temp-buffer
              (cl-progv (list hook) (list (romacs-agent-mail-safety-tests--strays mine))
                (if (eq how 'compose) (romacs-mail-compose "a@example.org" "Plans" '(("Fcc" . "~/sent")))
                  (set-buffer (generate-new-buffer "*restored*"))
                  (message-mode)
                  (romacs-mail-send--restore-transport '((message-send-mail-function . romacs-mail-send-it)))
                  (romacs-mail-send--restore-compose '((romacs-mail-send--kind . compose)))))
              (let ((draft (current-buffer)))
                (should-not (eq draft mine))
                (should (equal before (romacs-agent-mail-safety-tests--state mine)))
                (romacs-agent-mail-safety-tests--both-in draft)
                (should (equal '(t t compose) (list romacs-mail-send--transport-mode romacs-mail-compose-minor-mode
                                                    romacs-mail-send--kind)))
                (should-not (message-fetch-field "Fcc"))))))))))

(ert-deftest romacs-agent-mail-safety-a-citation-stays-in-its-draft ()
  "What cites an original writes in the draft alone, wherever the user's
functions for it go."
  (dolist (how '(hook line))
    (ert-info ((symbol-name how) :prefix "Cites: ")
      (romacs-agent-mail-safety-tests--with
        (let* ((mine (romacs-agent-mail-safety-tests--mine)) (before (romacs-agent-mail-safety-tests--state mine))
               (draft (progn (romacs-mail-compose "a@example.org" "Plans") (current-buffer))))
          (message-goto-body)
          (delete-region (point) (point-max))
          (let ((start (point)))
            (insert "From: a@example.org\nX-No-Archive: yes\n\nThe plan.\n")
            (push-mark (point) t)
            (goto-char start))
          (pcase-let ((`(,one ,two) (romacs-agent-mail-safety-tests--strays mine)))
            (let ((mail-citation-hook (and (eq how 'hook) (list one two)))
                  (message-cite-articles-with-x-no-archive nil)
                  (message-citation-line-function (lambda () (insert "They wrote:\n") (funcall one) (set-buffer draft) (funcall two))))
              (message-cite-original)))
          (should (eq draft (current-buffer)))
          (romacs-agent-mail-safety-tests--both-in draft)
          (should (equal before (romacs-agent-mail-safety-tests--state mine)))
          (when (eq how 'line)
            (should (string-search "[Quoted text removed" (buffer-string)))
            (should-not (string-search "The plan." (buffer-string)))))))))

(defconst romacs-agent-mail-safety-tests--mode-hooks
  '(change-major-mode-hook change-major-mode-after-body-hook after-change-major-mode-hook hack-local-variables-hook
    auto-save-mode-hook auto-fill-mode-hook abbrev-mode-hook mml-mode-hook text-mode-hook message-mode-hook)
  "Hooks that turning on `message-mode' can run.")

(defun romacs-agent-mail-safety-tests--local-hooks ()
  "The mode hooks that have a value here alone, each with that value."
  (cl-loop for hook in romacs-agent-mail-safety-tests--mode-hooks
           when (local-variable-p hook) collect (cons hook (symbol-value hook))))

(ert-deftest romacs-agent-mail-safety-no-hook-of-a-draft-stays-guarded ()
  "Once a draft has its mode, or did not get it, every hook in it is as it was."
  (dolist (file '(nil t))
    (dolist (how '(done error quit auto-save))
      (ert-info ((format "%s, visits a file %s" how file) :prefix "Mode: ")
        (romacs-agent-mail-safety-tests--with
          (let ((message-auto-save-directory (and (not file) dir)) (draft (generate-new-buffer "*draft*")))
            (with-current-buffer draft
              (romacs-agent-mail-safety-tests--note)
              (when file (setq buffer-file-name (expand-file-name "draft" dir)))
              (cl-letf* ((fail (lambda () (signal (if (eq how 'quit) 'quit 'error) nil)))
                         (message-mode-hook (if (memq how '(error quit)) (list fail) message-mode-hook))
                         (auto-save-mode (symbol-function 'auto-save-mode))
                         ((symbol-function 'auto-save-mode)
                          (lambda (&rest args) (if (eq how 'auto-save) (funcall fail) (apply auto-save-mode args)))))
                (condition-case nil (message-turn-on-mode) ((error quit) nil)))
              (should-not (romacs-agent-mail-safety-tests--local-hooks)))))))))

(ert-deftest romacs-agent-mail-safety-a-hook-added-to-a-draft-stays ()
  "What a hook adds to the other hooks of its draft runs there, once, and is kept."
  (romacs-agent-mail-safety-tests--with
    (let* ((mine (romacs-agent-mail-safety-tests--mine)) (before (romacs-agent-mail-safety-tests--state mine))
           (draft (generate-new-buffer "*draft*")) (ran nil)
           (global (lambda () (push (cons 'global (current-buffer)) ran) (set-buffer mine)))
           (first (lambda () (push (cons 'first (current-buffer)) ran) (set-buffer mine)))
           (last (lambda () (push (cons 'last (current-buffer)) ran) (set-buffer mine)))
           (after-change-major-mode-hook (list global))
           (message-mode-hook (list #'romacs-agent-mail-safety-tests--note
                                    (lambda ()
                                      (add-hook 'after-change-major-mode-hook first nil t)
                                      (add-hook 'after-change-major-mode-hook last t t)
                                      (add-hook 'auto-save-mode-hook first nil t)))))
      (with-current-buffer draft
        (setq buffer-file-name (expand-file-name "draft" dir))
        (message-turn-on-mode)
        (should (equal `((first . ,draft) (global . ,draft) (last . ,draft)) (nreverse ran)))
        (should (equal `((after-change-major-mode-hook ,first t ,last) (auto-save-mode-hook ,first t))
                       (romacs-agent-mail-safety-tests--local-hooks))))
      (should (equal before (romacs-agent-mail-safety-tests--state mine))))))

(defconst romacs-agent-mail-safety-tests--global-hooks
  '(flyspell-mode-hook flyspell-mode-on-hook flyspell-mode-off-hook font-lock-mode-hook)
  "Hooks of minor modes that a global one turns on as a draft gets its mode.")

(ert-deftest romacs-agent-mail-safety-the-hooks-of-a-global-mode-stay-in-the-draft ()
  "Where a global mode turns a minor mode on in a draft, or a hook does too, or
Flyspell turns itself off again without a dictionary, no other draft changes."
  (let ((flyspell (bound-and-true-p global-flyspell-mode)) (font-lock global-font-lock-mode))
    (dolist (how '(global no-dictionary hook-too off))
      (dolist (tool '(("mail_draft" "show" :false) ("mail_send" "dry_run" t)))
        (ert-info ((format "%s %s" (car tool) how) :prefix "Call: ")
          (romacs-agent-mail-safety-tests--with
            (let* ((mine (romacs-agent-mail-safety-tests--mine)) (before nil) (seen nil) (answer nil)
                   (ispell-dictionary (and (eq how 'no-dictionary) "xx_NONE")) (ispell-local-dictionary nil)
                   (message-mode-hook (if (eq how 'hook-too) (cons #'flyspell-mode message-mode-hook) message-mode-hook))
                   (functions (lambda (hook)
                                (list (lambda () (push (list hook 1 (current-buffer)) seen) (set-buffer mine))
                                      (lambda () (push (list hook 2 (current-buffer)) seen) (goto-char (point-max)) (insert "Next."))))))
              (unwind-protect
                  (progn
                    (dolist (mode '(global-flyspell-mode global-font-lock-mode)) (funcall mode (if (eq how 'off) -1 1)))
                    (setq before (romacs-agent-mail-safety-tests--state mine) romacs-agent-mail-safety-tests--made nil)
                    (cl-progv romacs-agent-mail-safety-tests--global-hooks
                        (mapcar functions romacs-agent-mail-safety-tests--global-hooks)
                      (setq answer (apply #'romacs-agent-mail-safety-tests--call (car tool) "to" "a@example.org" "body" "Text." (cdr tool)))))
                (global-flyspell-mode (if flyspell 1 -1))
                (global-font-lock-mode (if font-lock 1 -1)))
              (should (hash-table-p answer))
              (should (equal before (romacs-agent-mail-safety-tests--state mine)))
              (should-not (cl-find mine seen :key #'caddr))
              ;; Its draft was the first to be made.
              (let* ((draft (car (last romacs-agent-mail-safety-tests--made))) (name (gethash "draft" answer))
                     (both (lambda (hook) (and (member (list hook 1 draft) seen) (member (list hook 2 draft) seen) t))))
                (dolist (hook '(flyspell-mode-hook font-lock-mode-hook))
                  (should (eq (not (eq how 'off)) (funcall both hook))))
                (pcase how
                  ('off (should-not seen))
                  ('no-dictionary (should (funcall both 'flyspell-mode-off-hook)))
                  (_ (should (or (funcall both 'flyspell-mode-on-hook) (funcall both 'flyspell-mode-off-hook)))))
                (when name
                  (should (eq draft (get-buffer name)))
                  (dolist (hook romacs-agent-mail-safety-tests--global-hooks)
                    (should-not (local-variable-p hook draft))))))))))))

(ert-deftest romacs-agent-mail-safety-a-view-of-a-call-given-up-is-not-shown ()
  "A hook that runs as a view opens can outlast the call: then nothing of it is left."
  (pcase-dolist (`(,tool ,hook ,method ,result)
                 `((("mail_search" "query" "plans" "show" t "hits" :false) romacs-mail-search-mode-hook
                    "search" ,(romacs-mcp--object "from" "(SELECT 1 AS id, 1 AS newest, 's' AS subject, 'a' AS authors, 1 AS total, 0 AS unread, \
'' AS tags, 0 AS attach, 'a@example.org' AS mail, '[\"a@example.org\"]' AS mails)"
                                                  "mail" "mail" "mails" "mails" "total" 1 "terms" []))
                   (("mail_read" "thread" "a@example.org" "show" t) romacs-mail-show-mode-hook)
                   (("mail_draft" "mode" "reply" "message" "a@example.org") message-setup-hook
                    "show" ,(romacs-mcp--object "messages" (vector (romacs-mcp--object "mail" "a@example.org" "path" "mail" "body" "Text."
                                                                                       "tags" [] "attachments" []))))))
    ;; Opened as its call starts, one is over only when that took too long.
    (dolist (end (list 'wanted (if method 'withdrawn 'late)))
      (ert-info ((format "%s %s" (car tool) end) :prefix "Call: ")
        (romacs-agent-mail-safety-tests--with
          (let ((shown nil) (call nil) (buffers (buffer-list)) (romacs-agent-mail--rpc-timeout (if (eq end 'late) 0 30)))
            (setq romacs-mail--conn (romacs-mail--conn-make :index-path dir :db (sqlite-open)))
            (when-let* ((mails (and method (gethash "messages" result))))
              (puthash "path" (expand-file-name "mail" dir) (aref mails 0))
              (write-region "From: a@example.org\nTo: me@example.org\nSubject: Plans\n\nText.\n" nil (expand-file-name "mail" dir) nil 'silent))
            (cl-letf (((symbol-function 'romacs-display-buffer-beside) (lambda (buffer &rest _) (push buffer shown))))
              (cl-progv (list hook)
                  (list (list (lambda ()
                                (romacs-agent-mail-safety-tests--note)
                                (when (eq end 'withdrawn) (funcall (nth 4 call))))))
                (setq call (apply #'romacs-agent-mail-safety-tests--call tool))
                (when method (romacs-agent-mail-safety-tests--reply method result))))
            (sqlite-close (romacs-mail--conn-db romacs-mail--conn))
            (should romacs-agent-mail-safety-tests--made)
            (should (= (if (eq end 'wanted) 1 0) (length shown)))
            (should (cl-every #'buffer-live-p shown))
            (should (eq (eq end 'wanted) (and (cl-some #'buffer-live-p romacs-agent-mail-safety-tests--made) t)))
            (unless (eq end 'wanted)
              (should-not (cl-set-difference (cl-remove-if (lambda (buffer) (string-prefix-p " " (buffer-name buffer))) (buffer-list))
                                             buffers)))))))))

(ert-deftest romacs-agent-mail-safety-an-account-has-the-folders-of-the-answer ()
  "Folders that mail changed under while they were read are read again, a few
times at most and only while the call waits."
  (dolist (tool '(("mail_search") ("mail_tag" "action" "flag" "dry_run" t)))
    (dolist (how '(changed-once always withdrawn none failed told))
      (ert-info ((format "%s %s" (car tool) how) :prefix "Call: ")
        (romacs-agent-mail-safety-tests--with
          (let* ((call (apply #'romacs-agent-mail-safety-tests--call (car tool) "account" "Work" (cdr tool)))
                 (changed (lambda () (romacs-mail--handle-event "changed" (romacs-mcp--object))))
                 (read-as (lambda (&rest folders)
                            (romacs-agent-mail-safety-tests--reply "tags" (romacs-mcp--object "tags" [] "folders" (vconcat folders)))))
                 (query (lambda () (pcase-let ((`(,method ,params) (pop romacs-agent-mail-safety-tests--asked)))
                                     (should (equal "search" method))
                                     (or (gethash "query" params) (gethash "change" params))))))
            (pcase how
              ('changed-once
               (funcall changed)
               (funcall read-as "Work/Inbox")
               (funcall read-as "Work/Inbox" "Work/New")
               (should (string-search "folder:Work/New" (funcall query)))
               ;; The session has them too.
               (should (equal '("Work/Inbox" "Work/New") (romacs-mail-known-folders))))
              ('always
               (let ((readings 0))
                 (while (and romacs-agent-mail-safety-tests--asked (< readings 9))
                   (cl-incf readings)
                   (funcall changed)
                   (funcall read-as "Work/Inbox"))
                 (should (< 1 readings 9))
                 (should (string-search "try again" (cadr (should-error (funcall (nth 1 call)) :type 'user-error))))))
              ('withdrawn
               (funcall changed)
               (funcall (nth 4 call))
               (funcall read-as "Work/Inbox"))
              ('none
               (funcall read-as)
               (should (string-search "No indexed folders" (cadr (should-error (funcall (nth 1 call)) :type 'user-error)))))
              ('told
               ;; A function of the user's that is told of them, and fails, holds up no call.
               (let ((romacs-mail-tags-functions (list (lambda () (error "Mine")))))
                 (ignore-errors (funcall read-as "Work/Inbox")))
               (should (string-search "folder:Work/Inbox" (funcall query))))
              ('failed
               (funcall (nth 2 (pop romacs-agent-mail-safety-tests--asked)) nil (romacs-mail--error "closed" "Closed"))
               (should (string-search "Closed" (cadr (should-error (funcall (nth 1 call)) :type 'user-error))))))
            (should-not romacs-agent-mail-safety-tests--asked)))))))

(defun romacs-agent-mail-safety-tests--put (header value)
  "Have HEADER be VALUE, or gone when nil, as `message-header-hook' finds it."
  (message-remove-header header)
  (when value
    (goto-char (point-max))
    (insert header ": " value "\n")))

(ert-deftest romacs-agent-mail-safety-a-dry-run-says-who-would-get-the-mail ()
  "The recipients, and those not allowed, are those of the mail as it goes out."
  (romacs-agent-mail-safety-tests--with
    (let ((process-environment (cons "ROMACS_MAIL_ALLOW_RCPT=a@example.org" process-environment))
          (message-header-hook (list (lambda ()
                                       (romacs-agent-mail-safety-tests--put "Cc" "Ελένη <c@example.org>")
                                       (romacs-agent-mail-safety-tests--put "Subject" "Σχέδια")
                                       (romacs-agent-mail-safety-tests--put "Bcc" nil)))))
      (let ((answer (romacs-agent-mail-safety-tests--call "mail_send" "to" "a@example.org" "bcc" "d@example.org"
                                                          "subject" "Plans" "body" "As agreed." "dry_run" t)))
        (should (equal '("dry_run" "a@example.org" "Ελένη <c@example.org>" :null "Σχέδια" "As agreed.")
                       (mapcar (lambda (key) (let ((value (gethash key answer))) (if (stringp value) (string-trim value) value)))
                               '("status" "to" "cc" "bcc" "subject" "body"))))
        (should (equal '(:false ["c@example.org"])
                       (mapcar (lambda (key) (gethash key (gethash "recipient_policy" answer))) '("allowed" "refused"))))))))

(ert-deftest romacs-agent-mail-safety-a-sender-changed-last-must-be-one-that-sends ()
  "The account is that of the mail as it goes out."
  (romacs-agent-mail-safety-tests--with
    (let* ((from "me@example.org") (message-header-hook (list (lambda () (romacs-agent-mail-safety-tests--put "From" from))))
           (romacs-mail-accounts (cons '("Home" :address "home@example.org" :smtp "smtp.example.org:587") romacs-mail-accounts))
           (send (lambda (&rest more) (apply #'romacs-agent-mail-safety-tests--call "mail_send" "to" "a@example.org" "body" "Text." more))))
      (funcall send)
      (should (equal from (gethash "from" (nth 1 (pop romacs-agent-mail-safety-tests--asked)))))
      (setq from "other@example.org")
      (should (string-search "other@example.org" (cadr (funcall send "dry_run" t)))))))

(ert-deftest romacs-agent-mail-safety-a-mail-that-is-not-encoded-leaves-no-buffer ()
  "Whatever ends the encoding of a mail, what it was encoded in goes."
  (dolist (how '(error quit encoding))
    (ert-info ((symbol-name how) :prefix "Ends by: ")
      (romacs-agent-mail-safety-tests--with
        (let* ((buffers (buffer-list)) (fail (lambda (&rest _) (signal (if (eq how 'quit) 'quit 'error) '("Mine"))))
               (message-header-hook (and (not (eq how 'encoding)) (list fail)))
               ;; What signs it runs as it is encoded.
               (mml-sign-alist `(("pgpmime" ,fail list))))
          (should (string-search (if (eq how 'quit) "Quit" "Mine")
                                 (cadr (romacs-agent-mail-safety-tests--call "mail_send" "to" "a@example.org" "body" "Text." "dry_run" t
                                                                             "sign" (if (eq how 'encoding) t :false)))))
          (should-not (cl-remove-if-not (lambda (buffer) (string-prefix-p " message temp" (buffer-name buffer)))
                                        (cl-set-difference (buffer-list) buffers)))
          (should-not (directory-files-recursively dir "\\.eml\\'")))))))

(provide 'romacs-agent-mail-safety-tests)
;;; romacs-agent-mail-safety-tests.el ends here
