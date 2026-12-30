;;; romacs-mail-place-test-support.el --- Support for mail place tests  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Shared helpers for mail place and identity tests: real-view navigation,
;; key-loop driving, a fast in-process real-view harness (in-memory SQLite +
;; real modes/keymaps/view-request), and shared-daemon E2E runners.

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-daemon-test-support)
  (require 'romacs-mail-desktop-test-support))
(require 'romacs-editing-style)

(defconst romacs-mail-place-tests--twins '(("100" "one" "One") ("160" "two" "Two"))
  "Two threads of one date.")

(defconst romacs-mail-place-tests--views '(thread tree list)
  "All three mail views.")

(defvar romacs-mail-place-tests--do #'ignore
  "What the key f8 does, as while a prompt reads.")

(defconst romacs-mail-place-tests--acts
  '((list romacs-mail-delete romacs-mail-archive romacs-mail-toggle-unread romacs-mail-add-tag
          romacs-mail-search-show-thread romacs-mail-search-tree romacs-mail-search-reply)
    (tree romacs-mail-delete romacs-mail-archive romacs-mail-toggle-unread romacs-mail-add-tag
          romacs-mail-tree-show-message romacs-mail-tree-reply)
    (thread romacs-mail-delete romacs-mail-archive romacs-mail-toggle-unread romacs-mail-add-tag
            romacs-mail-show-reply))
  "Commands that act on the mail at point, by view.")

(defconst romacs-mail-place-tests--draws '(above elsewhere gone rebuilt filled restored split cut)
  "What draws a view again across all three views.")

(defconst romacs-mail-place-tests--acts-on-none
  '(romacs-mail-search romacs-mail-search-by-tag romacs-mail-search-edit romacs-mail-search-save
    romacs-mail-search-filter romacs-mail-search-clear-filter romacs-mail-search-filter-by-tag
    romacs-mail-search-refresh romacs-mail-search-help romacs-mail-tree-filter
    romacs-mail-tree-clear-filter romacs-mail-tree-filter-by-tag romacs-mail-tree-refresh
    romacs-mail-tree-help romacs-mail-tree-next-matching romacs-mail-tree-previous-matching
    romacs-mail-tree-next-unread romacs-mail-tree-previous-unread romacs-mail-tree-next-sibling
    romacs-mail-tree-previous-sibling romacs-mail-tree-parent romacs-mail-show-next
    romacs-mail-show-previous romacs-mail-show-next-button romacs-mail-show-refresh
    romacs-mail-show-help romacs-mail-show-quit romacs-mail-jump romacs-mail-sync
    romacs-mail-compose romacs-mail-tag-jump
    ;; The thread the whole buffer is of, wherever point is.
    romacs-mail-show-archive-thread romacs-mail-show-archive-thread-then-exit
    romacs-mail-show-toggle-view romacs-mail-tree-toggle-view)
  "The mail views' commands that act on no mail at point.")

;;; Shared navigation and driving helpers

(defun romacs-mail-place-tests--here ()
  "The Message-ID at point, less its host, in a thread, a tree or a list."
  (when-let* ((name (or (get-text-property (point) 'romacs-mail-message-id)
                        (if (derived-mode-p 'romacs-mail-search-mode) (romacs-mail-point-name)
                          (get-text-property (pos-bol) 'romacs-list-id)))))
    (string-remove-suffix "@example.org" (romacs-mail-message-id name))))

(defun romacs-mail-place-tests--id (window)
  "The Message-ID at WINDOW's point."
  (with-current-buffer (window-buffer window)
    (save-excursion (goto-char (window-point window)) (romacs-mail-place-tests--here))))

(defun romacs-mail-place-tests--put (window id)
  "Put WINDOW's point on the first line of the message or thread ID."
  (with-current-buffer (window-buffer window)
    (let ((at (save-excursion
                (goto-char (romacs-list-rows--from))
                (while (not (equal id (romacs-mail-place-tests--here))) (should (= 0 (forward-line))))
                (point))))
      (when (eq window (selected-window)) (goto-char at))
      (set-window-point window at)))
  (should (equal id (romacs-mail-place-tests--id window))))

(defun romacs-mail-place-tests--two (buffer one two)
  "Show BUFFER in two windows, on ONE and, not selected, on TWO; return them."
  (delete-other-windows)
  (switch-to-buffer buffer)
  (let ((windows (list (selected-window) (split-window))))
    (set-window-buffer (cadr windows) buffer)
    (cl-mapc #'romacs-mail-place-tests--put windows (list one two))
    (dolist (window windows) (with-selected-window window (romacs-mail-point-seen)))
    windows))

(defmacro romacs-mail-place-tests--said-p (text)
  "Whether a toast had TEXT."
  `(cl-find-if (lambda (toast) (string-search ,text (car toast))) e2e-toasts))

(defun romacs-mail-place-tests--shows (buffer text)
  "Wait until BUFFER has TEXT."
  (should (romacs-mail-e2e--wait (lambda () (with-current-buffer buffer (string-search text (buffer-string)))))))

(defun romacs-mail-place-tests--settled (buffer count)
  "Wait until BUFFER, a view, has COUNT mails, or, a list, its answer."
  (should (romacs-mail-e2e--wait
           (lambda ()
             (with-current-buffer buffer
               (if (derived-mode-p 'romacs-mail-search-mode)
                   (and romacs-mail-search--shown (not (romacs-mail-search-state-asked romacs-mail-search--state)))
                 (= count (length (or romacs-mail-tree--rows romacs-mail-show--messages)))))))))

(defun romacs-mail-place-tests--drawn (when)
  "Draw the current list as an idle Romacs does, until WHEN returns non-nil."
  (should (romacs-mail-e2e--wait (lambda () (romacs-list-rows--freshen t) (funcall when)))))

(defun romacs-mail-place-tests--type (keys)
  "Type KEYS through the command loop; return what a command refused with."
  (set-buffer (window-buffer))
  (let ((romacs-mail-find-live-delay 0)
        (overriding-terminal-local-map
         (define-keymap "<f8>" (lambda () (interactive) (funcall romacs-mail-place-tests--do)))))
    (condition-case err (progn (execute-kbd-macro (kbd keys)) nil)
      (user-error (cadr err))
      (quit nil))))

(defun romacs-mail-place-tests--go (id)
  "Go to the mail ID in the selected window as a user does, by a command."
  (let ((romacs-mail-place-tests--do (lambda () (romacs-mail-place-tests--put (selected-window) id))))
    (should-not (romacs-mail-place-tests--type "<f8>"))))

(defun romacs-mail-place-tests--deletes-only (id)
  "Delete at point by key: ID went, or nothing and it is said.
Then what is at point goes, if any is.  Return whether it was said."
  (let* ((said (romacs-mail-place-tests--type "d")) (deleted (romacs-mail-identity-tests--tagged "deleted")))
    (if (not said) (should (equal (list id) deleted))
      (should-not deleted)
      (when-let* ((now (romacs-mail-place-tests--here)))
        (should (string-search "another mail" said))
        (should-not (romacs-mail-place-tests--type "d"))
        (should (equal (list now) (romacs-mail-identity-tests--tagged "deleted")))))
    said))

(defun romacs-mail-place-tests--click (window id &optional command)
  "Click the first line of the mail ID in WINDOW, by COMMAND if given."
  (let ((at (with-current-buffer (window-buffer window)
              (save-excursion
                (goto-char (romacs-list-rows--from))
                (while (not (equal id (romacs-mail-place-tests--here))) (should (= 0 (forward-line))))
                (point)))))
    (set-buffer (window-buffer))
    (let ((overriding-terminal-local-map (define-keymap "<mouse-1>" (or command #'mouse-set-point))))
      (execute-kbd-macro (vector `(mouse-1 (,window ,at (0 . 0) 0 nil ,at)))))
    (should (eq window (selected-window)))))

(defvar romacs-mail-place-test--active-state nil
  "In-process fixture state while inside `romacs-mail-place-test--run-fast'.")

(defun romacs-mail-place-tests--resolve-full-name (full state)
  "Validate FULL canonical mail name and return its short ID.
When STATE is non-nil, require an exact match against STATE's fixture names."
  (if state
      (let* ((msgs (mapcar (lambda (m) (cons (romacs-mail-place-test--name (cadr m)) (cadr m))) (plist-get state :msgs)))
             (rows (mapcar (lambda (r) (cons (romacs-mail-place-test--name (cadr r)) (cadr r))) (plist-get state :rows)))
             (hit (or (assoc full msgs) (assoc full rows))))
        (unless hit (error "Unknown mail name in command target: %S" full))
        (cdr hit))
    (unless (and (stringp full)
                 (string-match "\\`\\([a-z0-9]+\\)@example\\.org~[0-9a-f]\\{32\\}\\'" full))
      (error "Malformed canonical mail name in command target: %S" full))
    (match-string 1 full)))

(defun romacs-mail-place-tests--resolve-canonical (expr)
  "Parse canonical `id:'/`thread:' EXPR outside fast mode, checking stamps."
  (unless (and (stringp expr) (not (string-empty-p expr)))
    (error "Missing canonical tag `change' expression: %S" expr))
  (let (found)
    (dolist (term (split-string expr " or " t))
      (unless (string-match "\\`\\(?:id\\|thread\\):\"\\([^\"]+\\)\"\\'" term)
        (error "Unexpected tag target expression: %S" expr))
      (push (romacs-mail-place-tests--resolve-full-name (match-string 1 term) nil) found))
    (nreverse found)))

(defun romacs-mail-place-tests--named-ids (named)
  "Validate captured RPCs and replies in NAMED and return unique short mail IDs."
  (let ((state romacs-mail-place-test--active-state))
    (delete-dups
     (mapcan
      (lambda (entry)
        (pcase entry
          (`("tags" . ,_) nil)
          (`(reply . ,full) (list (romacs-mail-place-tests--resolve-full-name full state)))
          (`("tag" . ,params)
           (let ((expr (gethash "change" params)))
             (if state (romacs-mail-place-test--resolve-target expr state)
               (romacs-mail-place-tests--resolve-canonical expr))))
          (`(,(or "show" "tree") . ,params)
           (let ((target (or (gethash "thread" params) (gethash "message" params) (gethash "mail" params))))
             (mapcar (lambda (full) (romacs-mail-place-tests--resolve-full-name full state))
                     (if (vectorp target) (append target nil) (list target)))))
          (_ (error "Unexpected command RPC in --act: %S" entry))))
      (reverse named)))))

(defun romacs-mail-place-tests--act (command window)
  "Do COMMAND by key in WINDOW as it is, and undo what it did here.
Return `asked', `refused' while no answer is in, nil when there is no mail,
or the mails it named to the daemon or a reply."
  (with-current-buffer (window-buffer window)
    (let ((seen romacs-mail-point--seen) (at (window-point window)) (named nil)
          (romacs-mail-place-tests--do (lambda () (call-interactively command))))
      (setq romacs-mail-point--seen (copy-hash-table seen))
      (unwind-protect
          (save-window-excursion
            (cl-letf (((symbol-function 'romacs-mail-request) (lambda (method params &rest _) (push (cons method params) named)))
                      ((symbol-function 'romacs-mail-reply) (lambda (mail &rest _) (push (cons 'reply (romacs-mail-name mail)) named)))
                      ((symbol-function 'romacs-mail-read-tags) (lambda (&rest _) '("held"))))
              (select-window window)
              (let ((said (romacs-mail-place-tests--type "<f8>")))
                (cond ((null said) (romacs-mail-place-tests--named-ids named))
                      ((string-search "another mail" said) (should-not named) 'asked)
                      ((string-search "has no answer" said) (should-not named) 'refused)
                      (t (should (string-search "No message" said)) (should-not named) nil)))))
        (with-current-buffer (window-buffer window)
          (setq romacs-mail-point--seen seen)
          (set-window-point window at))))))

(defun romacs-mail-place-tests--unmarked (command window)
  "What COMMAND does in WINDOW when any mail at point passes for the one seen."
  (cl-letf (((symbol-function 'romacs-mail-point--same-p) #'always))
    (romacs-mail-place-tests--act command window)))

(defun romacs-mail-place-tests--check (view saw)
  "Check every command of VIEW in each window of SAW, (WINDOW . MAIL)...:
it is for MAIL alone, or asks.  Return, for each, what it did, and what it
does with no mail marked."
  (cl-loop for (window . id) in saw append
           (cl-loop for command in (cdr (assq view romacs-mail-place-tests--acts))
                    for did = (romacs-mail-place-tests--act command window)
                    do (ert-info ((format "%s for %s in %s did %s" command id window did))
                         (should (member did `(asked nil (,id)))))
                    collect (cons did (romacs-mail-place-tests--unmarked command window)))))

(defun romacs-mail-place-tests--commands (map)
  "Every mail command MAP binds, in its prefixes and menus too."
  (let ((found nil))
    (map-keymap (lambda (_ binding)
                  (cond ((keymapp binding) (setq found (append (romacs-mail-place-tests--commands binding) found)))
                        ((and (symbolp binding) (commandp binding)
                              (string-prefix-p "romacs-mail-" (symbol-name binding))
                              (not (string-match-p "-map-\\(?:popup\\|-enter\\)" (symbol-name binding))))
                         (push binding found))))
                map)
    (delete-dups found)))

(defun romacs-mail-place-tests--missing (view id)
  "The mails of VIEW less ID, as `romacs-mail-identity-tests--with' has them."
  (cl-remove id (if (eq view 'list) romacs-mail-place-tests--twins romacs-mail-identity-tests--mine)
             :key #'cadr :test #'equal))

;;; Fast daemon wait helpers (no blind sleeps)

(defun romacs-mail-place-test--wait-idle (&optional buffer)
  "Wait until connected with no queued/pending RPCs or pending view asks."
  (should
   (romacs-mail-e2e--wait
    (lambda ()
      (and (romacs-mail-connected-p)
           (null (romacs-mail--conn-queued romacs-mail--conn))
           (zerop (hash-table-count (romacs-mail--conn-pending romacs-mail--conn)))
           (or (null buffer) (not (buffer-live-p buffer))
               (with-current-buffer buffer
                 (and (not (bound-and-true-p romacs-mail-tree--changed))
                      (not (romacs-mail-view-asked-p "search"))
                      (not (romacs-mail-view-asked-p "tree"))
                      (not (romacs-mail-view-asked-p "filter"))
                      (not (romacs-mail-view-asked-p "show"))))))))))

(defun romacs-mail-place-test--wait-indexed (count)
  "Wait until daemon reports COUNT messages indexed without 0.3s poll stalls."
  (let ((deadline (+ (float-time) 20.0)) (done nil))
    (while (and (not done) (< (float-time) deadline))
      (let ((replied nil) (reply-deadline (+ (float-time) 2.0)))
        (romacs-mail-request
         "status" (romacs-agent-rpc-object)
         (lambda (res _err)
           (let ((index (and (hash-table-p res) (gethash "index" res))))
             (when (and index (eql (gethash "messages" index) count) (eq (gethash "indexing" index) :null))
               (setq done t)))
           (setq replied t)))
        (while (and (not replied) (< (float-time) reply-deadline))
          (accept-process-output nil 0.01))
        (unless done (accept-process-output nil 0.005))))
    done))

(defun romacs-mail-place-test--run-and-wait-changed (fn)
  "Call FN and wait until a `romacs-mail-changed-functions' event arrives."
  (let* ((got nil)
         (hook (lambda (_params) (setq got t))))
    (add-hook 'romacs-mail-changed-functions hook)
    (unwind-protect
        (progn (funcall fn)
               (should (romacs-mail-e2e--wait (lambda () got))))
      (remove-hook 'romacs-mail-changed-functions hook))))

(defun romacs-mail-place-tests--cut (view gone)
  "Filter VIEW by key, call GONE before that is answered, then lose the daemon
and find it again.  A list, which asks for its filter again, finds all there is."
  (let ((request (symbol-function 'romacs-mail-request)) (waits nil) (buf (current-buffer))
        (method (if (eq view 'tree) "filter" "search")))
    (cl-letf (((symbol-function 'romacs-mail-request)
               (lambda (asked params &optional callback &rest rest)
                 (if (equal asked method) (push callback waits)
                   (apply request asked params callback rest)))))
      (should-not (romacs-mail-place-tests--type (if (eq view 'tree) "/ p l a n s RET" "/ n o t SPC t a g : z z z RET")))
      (should waits)
      (funcall gone))
    (romacs-mail-disconnect)
    (romacs-mail--fail-callbacks waits (romacs-mail--error "disconnected" "The daemon is gone"))
    (setq romacs-mail--was-connected t)
    (romacs-mail-connect)
    (romacs-mail-place-test--wait-idle buf)))

(defmacro romacs-mail-place-tests--with-view (view &rest body)
  "Run BODY with BUFFER showing VIEW, a `thread', a `tree' or a `list', whose
first and second mails are ONE and TWO; (redraw) has it drawn again, with a
mail more or, a list, from a new index with each other's numbers."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'romacs-mail-e2e--wait-indexed) #'romacs-mail-place-test--wait-indexed))
     (let* ((list (eq ,view 'list)) (one (if list "one" "start")) (two (if list "two" "reply")))
       (romacs-mail-identity-tests--with (if list (list (car romacs-mail-place-tests--twins)) romacs-mail-identity-tests--mine)
         (when list (index (cdr romacs-mail-place-tests--twins)))
         (let ((buffer (if list (romacs-mail-identity-tests--search "*" 2)
                         (romacs-mail-identity-tests--open "subject:plans" (eq ,view 'tree)))))
           (cl-flet ((redraw ()
                       (if list (rebuild (cdr romacs-mail-place-tests--twins) (list (car romacs-mail-place-tests--twins)))
                         (index '(("002" "early" "Plans" "In-Reply-To: <start@example.org>"))))
                       (romacs-mail-place-tests--settled buffer (if list 2 3)))
                     (lose (gone)
                       (delete-file (car (directory-files-recursively
                                          root (concat "\\`" (pcase gone ("one" "100") ("two" "160") ("start" "100") (_ "101"))))))
                       (index nil)
                       (romacs-mail-place-tests--settled buffer 1)
                       (when list
                         (with-current-buffer buffer
                           (romacs-mail-place-tests--drawn (lambda () (not (string-search (capitalize gone) (buffer-string)))))))))
             (ignore one two #'redraw #'lose)
             ,@body))))))

(defmacro romacs-mail-place-tests--holding (&rest body)
  "Run BODY in a real-daemon list of two threads, point on Subject One."
  (declare (indent 0) (debug t))
  `(romacs-mail-place-tests--with-view 'list
     (let ((held nil) (request (symbol-function 'romacs-mail-request)) (holding nil))
       (delete-other-windows)
       (switch-to-buffer buffer)
       (romacs-mail-place-tests--go one)
       (cl-letf (((symbol-function 'romacs-mail-request)
                  (lambda (method params &optional callback &rest rest)
                    (if (and holding (equal method "search")) (setq held (append held (list (list params callback))))
                      (apply request method params callback rest)))))
         (cl-flet ((filter (text)
                     (let ((holding-was holding)
                           (romacs-mail-place-tests--do (lambda () (romacs-mail-search-filter text))))
                       (setq holding t)
                       (should-not (romacs-mail-place-tests--type "<f8>"))
                       (setq holding holding-was)))
                   (answer (n)
                     (let ((done nil))
                       (pcase-let ((`(,params ,callback) (nth n held)))
                         (funcall request "search" params (lambda (&rest reply) (apply callback reply) (setq done t))))
                       (should (romacs-mail-e2e--wait (lambda () done)))
                       (set-buffer buffer)
                       (romacs-list-rows--freshen t)))
                   (acts ()
                     (delete-dups (mapcar (lambda (command) (romacs-mail-place-tests--act command (selected-window)))
                                          (cdr (assq 'list romacs-mail-place-tests--acts))))))
           (ignore #'filter #'answer #'acts)
           ,@body)))))

;;; Fast in-process real-view harness (zero daemon spawns)

(defun romacs-mail-place-test--name (short)
  "Synthetic canonical mail name for SHORT matching `romacs-mail-message-id'."
  (format "%s@example.org~%032x" short (logand (sxhash-equal short) #xffffffff)))

(defun romacs-mail-place-test--kill-views ()
  "Kill open mail view buffers, reset windows, and drain any release RPCs."
  (delete-other-windows)
  (dolist (buf (buffer-list))
    (when (provided-mode-derived-p (buffer-local-value 'major-mode buf)
                                   '(romacs-mail-show-mode romacs-mail-tree-mode romacs-mail-search-mode))
      (let ((kill-buffer-query-functions nil)) (kill-buffer buf))))
  (when (and romacs-mail--conn (romacs-mail-connected-p))
    (romacs-mail-place-test--wait-idle)))

(defun romacs-mail-place-test--make-db (rows)
  "Create an in-memory SQLite index populated with thread ROWS: (ID SHORT SUBJ)."
  (let ((db (sqlite-open)))
    (sqlite-execute
     db "create table threads (id integer primary key, newest integer not null, subject text not null,
         authors text not null, total integer not null, unread integer not null, tags text not null,
         attach integer not null, mail text not null, mails text not null)")
    (sqlite-execute db "create index threads_newest on threads (newest desc, id asc)")
    (pcase-dolist (`(,id ,short ,subj) rows)
      (let ((name (romacs-mail-place-test--name short)))
        (sqlite-execute db "insert into threads values (?, 1764900000, ?, 'Ann', 1, 0, 'inbox', 0, ?, ?)"
                        (list id subj name (format "[\"%s\"]" name)))))
    db))

(defun romacs-mail-place-test--search-reply (query)
  "Build a `search' reply for exact fixture QUERY over in-memory `threads'."
  (let ((match (pcase (string-trim (or query ""))
                 ((or "*" "a" "an" "ann") '(:null . []))
                 ("subject:one" '("subject = ?" . ["One"]))
                 ("subject:two" '("subject = ?" . ["Two"]))
                 ("subject:zzz" '("subject = ?" . ["zzz"]))
                 (other (error "Unexpected in-process search query: %S" other)))))
    (romacs-agent-rpc-object
     "from" "threads" "mail" "mail" "mails" "mails" "seen" "1.0000000000000001"
     "thread" "select id from threads where mail = ?"
     "where" (car match) "args" (cdr match))))

(defun romacs-mail-place-test--make-msg (spec)
  "Build a fresh message/tree hash table from SPEC.
SPEC is (ID SHORT SUBJ PARENT DEPTH BODY TAGS)."
  (pcase-let* ((`(,id ,short ,subj ,parent ,depth ,body ,tags) spec)
               (name (romacs-mail-place-test--name short)))
    (romacs-agent-rpc-object
     "id" id "thread" 7 "mail" name "message_id" (concat short "@example.org")
     "from" "Ann <ann@example.org>" "to" "Me <me@example.org>"
     "subject" subj "date" (+ 1764900000 id) "parent" (or parent :null) "depth" (or depth 0)
     "tags" (vconcat (or tags '("inbox"))) "body" (or body "Text.\n")
     "snippet" (or body "Text.") "attachments" [])))

(defun romacs-mail-place-test--default-specs ()
  "Default two-message thread specs (`start' and `reply')."
  (list (list 1 "start" "Plans" nil 0 "Text.\n" '("inbox"))
        (list 2 "reply" "Re: Plans" 1 1 "Text.\n" '("inbox"))))

(defun romacs-mail-place-test--resolve-target (expr state)
  "Resolve canonical tag `change' EXPR against exact mail names in STATE."
  (let ((msgs (mapcar (lambda (m) (cons (romacs-mail-place-test--name (cadr m)) (cadr m))) (plist-get state :msgs)))
        (rows (mapcar (lambda (r) (cons (romacs-mail-place-test--name (cadr r)) (cadr r))) (plist-get state :rows)))
        (found nil))
    (unless (and (stringp expr) (not (string-empty-p expr)))
      (error "Missing canonical tag `change' expression: %S" expr))
    (dolist (term (split-string expr " or " t))
      (cond
       ((string-match "\\`id:\"\\([^\"]+\\)\"\\'" term)
        (let* ((full (match-string 1 term)) (hit (or (assoc full msgs) (assoc full rows))))
          (unless hit (error "Unknown mail name in tag `id:' target: %S" full))
          (push (cdr hit) found)))
       ((string-match "\\`thread:\"\\([^\"]+\\)\"\\'" term)
        (let ((full (match-string 1 term)))
          (cond ((assoc full msgs) (setq found (append (mapcar #'cdr msgs) found)))
                ((assoc full rows) (push (cdr (assoc full rows)) found))
                (t (error "Unknown mail name in tag `thread:' target: %S" full)))))
       (t (error "Unexpected tag target expression: %S" expr))))
    (sort (delete-dups found) #'string<)))

(defun romacs-mail-place-test--tagged-ids (rpcs tag state)
  "Resolve mail IDs from tag RPCS whose `add' vector includes TAG in STATE."
  (sort (delete-dups
         (cl-loop for (method . params) in rpcs
                  when (and (equal method "tag") (seq-contains-p (gethash "add" params) tag #'equal))
                  append (romacs-mail-place-test--resolve-target (gethash "change" params) state)))
        #'string<))

(defun romacs-mail-place-test--fast-reply (method params state)
  "Build the in-process reply object for METHOD and PARAMS from STATE."
  (pcase method
    ("search" (romacs-mail-place-test--search-reply (gethash "query" params)))
    ("tree" (romacs-agent-rpc-object
             "thread" 7 "rows" (vconcat (mapcar #'romacs-mail-place-test--make-msg (plist-get state :msgs)))))
    ("show" (romacs-agent-rpc-object
             "thread" 7 "messages" (vconcat (mapcar #'romacs-mail-place-test--make-msg (plist-get state :msgs)))))
    ("tag" (romacs-agent-rpc-object "messages" 1))
    (_ (romacs-agent-rpc-object))))

(defun romacs-mail-place-test--fast-open (view state)
  "Open VIEW in-process and deliver its initial async reply once displayed."
  (plist-put state :defer t)
  (let ((buf (pcase view
               ('list (romacs-mail-search "*"))
               ('tree (romacs-mail-tree (romacs-mail-place-test--name "start")))
               ('thread (romacs-mail-show-flat (romacs-mail-place-test--name "start") t)))))
    (plist-put state :defer nil)
    (dolist (pending (nreverse (plist-get state :deferred)))
      (funcall (car pending) (cdr pending) nil))
    (plist-put state :deferred nil)
    (when (eq view 'list) (with-current-buffer buf (romacs-list-rows--freshen t)))
    buf))

(defun romacs-mail-place-test--fast-refresh (view buffer)
  "Refresh BUFFER of VIEW in-process."
  (with-current-buffer buffer
    (pcase view
      ('list (romacs-mail-search-refresh) (romacs-list-rows--freshen t))
      ('tree (romacs-mail-tree-refresh))
      ('thread (romacs-mail-show-refresh)))))

(defun romacs-mail-place-test--fast-mutate (view state buffer kind &optional gone)
  "Apply KIND (`redraw' or `lose' GONE) to in-process STATE and refresh BUFFER."
  (if (eq view 'list)
      (let* ((swapped (and (eq kind 'redraw) (not (plist-get state :swapped))))
             (rows (if (eq kind 'redraw)
                       (progn (plist-put state :swapped swapped)
                              (if swapped '((2 "one" "One") (1 "two" "Two")) '((1 "one" "One") (2 "two" "Two"))))
                     (cl-remove gone (plist-get state :rows) :key #'cadr :test #'equal)))
             (db (romacs-mail-place-test--make-db rows)))
        (plist-put state :rows rows)
        (plist-put state :dbs (cons db (plist-get state :dbs)))
        (setf (romacs-mail--conn-db (plist-get state :conn)) db))
    (plist-put state :msgs
               (if (eq kind 'redraw)
                   (cons (list 3 "early" "Plans" 1 1 "Text.\n" '("inbox")) (plist-get state :msgs))
                 (cl-remove gone (plist-get state :msgs) :key #'cadr :test #'equal))))
  (romacs-mail-place-test--fast-refresh view buffer))

(defun romacs-mail-place-test--fast-dispatch (state method params &optional callback _admit)
  "Dispatch an in-process mail RPC for STATE, recording every outgoing method."
  (let ((id (1+ (plist-get state :next-id))))
    (plist-put state :next-id id)
    (plist-put state :rpcs (cons (cons method params) (plist-get state :rpcs)))
    (cond
     ((and (plist-get state :holding) (equal method "search"))
      (plist-put state :held (append (plist-get state :held) (list (list params callback)))))
     ((equal method "cancel") nil)
     (callback
      (let ((reply (romacs-mail-place-test--fast-reply method params state)))
        (if (plist-get state :defer)
            (plist-put state :deferred (cons (cons callback reply) (plist-get state :deferred)))
          (funcall callback reply nil)))))
    id))

(defun romacs-mail-place-test--run-fast (view specs body-fn)
  "Set up an in-process real VIEW with SPECS and call BODY-FN."
  (let* ((list-p (eq view 'list))
         (rows '((1 "one" "One") (2 "two" "Two")))
         (db (romacs-mail-place-test--make-db rows))
         (conn (romacs-mail--conn-make :ready t :index-path ":memory:" :db db))
         (state (list :rows rows :msgs (copy-sequence (or specs (romacs-mail-place-test--default-specs)))
                      :dbs (list db) :conn conn :next-id 0 :rpcs nil :held nil :holding nil
                      :swapped nil :defer nil :deferred nil))
         (romacs-mail--conn conn) (romacs-mail-thread-view 'flat)
         (romacs-mail-place-test--active-state state))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (cl-letf (((symbol-function 'romacs-mail-connected-p) #'always)
                    ((symbol-function 'romacs-mail-request)
                     (lambda (m p &optional cb admit) (romacs-mail-place-test--fast-dispatch state m p cb admit)))
                    ((symbol-function 'romacs-mail-find-capable-p) #'always))
            (let ((buffer (romacs-mail-place-test--fast-open view state)))
              (plist-put state :rpcs nil)
              (funcall body-fn buffer (if list-p "one" "start") (if list-p "two" "reply")
                       (lambda () (romacs-mail-place-test--fast-mutate view state buffer 'redraw))
                       (lambda (gone) (romacs-mail-place-test--fast-mutate view state buffer 'lose gone))
                       (lambda (tag) (romacs-mail-place-test--tagged-ids (plist-get state :rpcs) tag state))
                       (lambda () (plist-get state :rpcs))
                       (lambda () (plist-put state :rpcs nil))
                       (lambda (flag) (plist-put state :holding flag))
                       (lambda (n)
                         (pcase-let ((`(,params ,cb) (nth n (plist-get state :held))))
                           (funcall cb (romacs-mail-place-test--search-reply (gethash "query" params)) nil))
                         (set-buffer buffer) (romacs-list-rows--freshen t))))))
      (romacs-mail-place-test--kill-views)
      (dolist (handle (plist-get state :dbs)) (ignore-errors (sqlite-close handle))))))

(defmacro romacs-mail-place-test--with-fast (view specs &rest body)
  "Run BODY against a fast in-process real VIEW initialized with SPECS."
  (declare (indent 2) (debug t))
  `(romacs-mail-place-test--run-fast
    ,view ,specs
    (lambda (buffer one two redraw-fn lose-fn tagged-fn all-rpcs-fn clear-rpcs-fn hold-fn answer-fn)
      (cl-flet ((redraw () (funcall redraw-fn))
                (lose (gone) (funcall lose-fn gone))
                (rpc-tagged (tag) (funcall tagged-fn tag))
                (rpc-all () (funcall all-rpcs-fn))
                (clear-rpcs () (funcall clear-rpcs-fn))
                (set-holding (flag) (funcall hold-fn flag))
                (answer (n) (funcall answer-fn n)))
        (ignore buffer one two #'redraw #'lose #'rpc-tagged #'rpc-all #'clear-rpcs #'set-holding #'answer)
        ,@body))))

(defun romacs-mail-place-test--deletes-only-fast (id tagged-fn all-rpcs-fn clear-rpcs)
  "Delete at point in a fast view, checking `deleted' RPC or zero-RPC refusal."
  (funcall clear-rpcs)
  (let* ((said (romacs-mail-place-tests--type "d")) (deleted (funcall tagged-fn "deleted")))
    (if (not said) (should (equal (list id) deleted))
      (should-not (funcall all-rpcs-fn))
      (when-let* ((now (romacs-mail-place-tests--here)))
        (should (string-search "another mail" said))
        (funcall clear-rpcs)
        (should-not (romacs-mail-place-tests--type "d"))
        (should (equal (list now) (funcall tagged-fn "deleted")))))
    said))

(defmacro romacs-mail-place-test--fast-each (vars &rest body)
  "Run BODY in every in-process view, both ID directions."
  (declare (indent 1) (debug t))
  `(dolist (view romacs-mail-place-tests--views)
     (let ((list (eq view 'list)))
       (dolist (swapped '(nil t))
         (romacs-mail-place-test--with-fast view nil
           (cl-destructuring-bind ,vars (if swapped (list buffer two one) (list buffer one two))
             (delete-other-windows)
             (switch-to-buffer buffer)
             (ignore list)
             ,@body))))))

(defmacro romacs-mail-place-test--fast-beside (&rest body)
  "Run BODY in every in-process view, both ways round, with BUFFER beside."
  (declare (indent 0) (debug t))
  `(dolist (elsewhere '(nil t))
     (romacs-mail-place-test--fast-each (buffer id other)
       (romacs-mail-place-tests--go other)
       (romacs-mail-place-tests--type "C-x 2 C-x o")
       (let ((window (next-window)))
         (when elsewhere (switch-to-buffer "*elsewhere*"))
         (ignore buffer id window)
         ,@body))))

(defmacro romacs-mail-place-test--fast-holding (&rest body)
  "Run BODY in an in-process list of twins with controllable held search answers."
  (declare (indent 0) (debug t))
  `(romacs-mail-place-test--with-fast 'list nil
     (delete-other-windows)
     (switch-to-buffer buffer)
     (romacs-mail-place-tests--go one)
     (cl-flet ((filter (text)
                 (let ((romacs-mail-place-tests--do (lambda () (romacs-mail-search-filter text))))
                   (set-holding t)
                   (unwind-protect (should-not (romacs-mail-place-tests--type "<f8>"))
                     (set-holding nil))))
               (acts ()
                 (delete-dups (mapcar (lambda (cmd) (romacs-mail-place-tests--act cmd (selected-window)))
                                      (cdr (assq 'list romacs-mail-place-tests--acts))))))
       (ignore #'filter #'acts)
       ,@body)))

;;; Shared-daemon real E2E runner for the 8 redraw scenarios

(defun romacs-mail-place-test--sync-seed (root seed index-fn)
  "Ensure ROOT has exactly SEED mail files, indexing via INDEX-FN if changed."
  (let ((wanted (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (dirty nil))
    (dolist (mail seed) (puthash (car mail) t wanted))
    (dolist (file (directory-files-recursively root ""))
      (let ((prefix (car (split-string (file-name-nondirectory file) ":"))))
        (if (gethash prefix wanted) (puthash prefix t seen)
          (delete-file file)
          (setq dirty t))))
    (dolist (mail seed)
      (unless (gethash (car mail) seen)
        (apply #'romacs-mail-e2e--message root mail)
        (setq dirty t)))
    (when dirty
      (romacs-mail-place-test--run-and-wait-changed (lambda () (funcall index-fn nil (length seed)))))
    (romacs-mail-place-test--wait-idle)))

(defun romacs-mail-place-test--lose-file (root view gone index-fn buffer)
  "Remove GONE's file in ROOT, re-index, and wait for BUFFER to drop it."
  (delete-file (car (directory-files-recursively
                     root (concat "\\`" (pcase gone ("one" "100") ("two" "160") ("start" "100") (_ "101"))))))
  (funcall index-fn nil)
  (romacs-mail-place-tests--settled buffer 1)
  (when (eq view 'list)
    (with-current-buffer buffer
      (romacs-mail-place-tests--drawn (lambda () (not (string-search (capitalize gone) (buffer-string))))))))

(defun romacs-mail-place-test--draw-split (list buffer root index-fn)
  "Join and split threads for `split', waiting for both `changed' redraws."
  (romacs-mail-place-test--run-and-wait-changed
   (lambda ()
     (funcall index-fn '(("110" "mid" "Mid" "In-Reply-To: <one@example.org>"
                          "References: <start@example.org> <two@example.org> <one@example.org>")))))
  (if list
      (with-current-buffer buffer
        (romacs-mail-place-tests--drawn (lambda () (string-search "(3)" (buffer-string)))))
    (romacs-mail-place-tests--settled buffer 3))
  (delete-file (car (directory-files-recursively root "\\`110")))
  (romacs-mail-place-test--run-and-wait-changed (lambda () (funcall index-fn nil)))
  (if list
      (with-current-buffer buffer
        (romacs-mail-place-tests--settled buffer 2)
        (romacs-mail-place-tests--drawn
         (lambda () (and (= 2 (length (romacs-list-shown-rows))) (not (string-search "(3)" (buffer-string)))))))
    (romacs-mail-place-tests--settled buffer 2))
  (romacs-mail-place-test--wait-idle buffer))

(defun romacs-mail-place-test--draw-index (draw view buffer id root list-swapped index-fn rebuild-fn)
  "Apply index-mutation DRAW (`above', `rebuilt', `split', `cut') to BUFFER."
  (let ((list (eq view 'list)))
    (pcase draw
      ('above
       (if (not list)
           (progn (funcall index-fn '(("002" "early" "Plans" "In-Reply-To: <start@example.org>")))
                  (romacs-mail-place-tests--settled buffer 3))
         (funcall index-fn '(("200" "new" "New")))
         (romacs-mail-place-tests--drawn (lambda () (string-search "New" (buffer-string))))))
      ('rebuilt
       (if (not list)
           (progn (funcall index-fn '(("002" "early" "Plans" "In-Reply-To: <start@example.org>")))
                  (romacs-mail-place-tests--settled buffer 3))
         (setq list-swapped (not list-swapped))
         (if list-swapped
             (funcall rebuild-fn (cdr romacs-mail-place-tests--twins) (list (car romacs-mail-place-tests--twins)))
           (funcall rebuild-fn (list (car romacs-mail-place-tests--twins)) (cdr romacs-mail-place-tests--twins)))
         (romacs-mail-place-tests--settled buffer 2)))
      ('split (romacs-mail-place-test--draw-split list buffer root index-fn))
      ('cut
       (if (eq view 'thread)
           (romacs-mail-place-test--lose-file root view id index-fn buffer)
         (romacs-mail-place-tests--cut
          view (lambda ()
                 (delete-file (car (directory-files-recursively
                                    root (if (member id '("one" "start")) "\\`100" (if list "\\`160" "\\`101")))))
                 (funcall index-fn nil))))))
    list-swapped))

(defun romacs-mail-place-test--draw-replace (draw view buffer id index-fn replace-fn rebuild-fn)
  "Apply `filled' or `restored' DRAW to VIEW's BUFFER and return BUFFER."
  (pcase draw
    ('filled
     (funcall replace-fn)
     (should (romacs-mail-e2e--wait (lambda () (with-current-buffer buffer (null (romacs-mail-point-name))))))
     (funcall index-fn (romacs-mail-place-tests--missing view id))
     (should (romacs-mail-e2e--wait
              (lambda ()
                (set-buffer buffer)
                (when (eq view 'list) (romacs-list-rows--freshen t))
                (or (romacs-mail-point-name)
                    (and (equal id "start") (string-search "not found" (buffer-string))))))))
    ('restored
     (let ((warm-restart-activate-functions nil))
       (delete-other-windows)
       (setq buffer (romacs-mail-desktop-tests--restart buffer))
       (funcall rebuild-fn (romacs-mail-place-tests--missing view id))
       (romacs-mail-desktop-tests--show buffer)
       (should (romacs-mail-e2e--wait
                (lambda () (with-current-buffer buffer
                             (or (not (romacs-desktop-view-recipe))
                                 (string-search "not found" (buffer-string))))))))))
  buffer)

(defun romacs-mail-place-test--apply-draw (draw view buffer id other root list-swapped index-fn replace-fn rebuild-fn)
  "Apply DRAW scenario to VIEW's BUFFER and return (BUFFER . NEW-LIST-SWAPPED)."
  (pcase draw
    ('elsewhere (romacs-mail-place-test--lose-file root view other index-fn buffer))
    ('gone (romacs-mail-place-test--lose-file root view id index-fn buffer))
    ((or 'filled 'restored)
     (setq buffer (romacs-mail-place-test--draw-replace draw view buffer id index-fn replace-fn rebuild-fn)))
    (_ (setq list-swapped (romacs-mail-place-test--draw-index draw view buffer id root list-swapped index-fn rebuild-fn))))
  (cons buffer list-swapped))

(defun romacs-mail-place-test--drawn-group (draw views seed)
  "Run DRAW across VIEWS using one shared real daemon seeded with SEED."
  (let ((did nil) (list-swapped nil) (list (equal views '(list))))
    (cl-letf (((symbol-function 'romacs-mail-e2e--wait-indexed) #'romacs-mail-place-test--wait-indexed))
      (romacs-mail-identity-tests--with (if list (list (car seed)) seed)
        (when list (index (cdr seed)))
        (dolist (beside '(nil t))
          (dolist (view views)
            (dolist (swapped '(nil t))
              (romacs-mail-place-test--kill-views)
              (romacs-mail-place-test--sync-seed root seed #'index)
              (let* ((one (if list "one" "start")) (two (if list "two" "reply"))
                     (id (if swapped two one)) (other (if swapped one two))
                     (buffer (if list (romacs-mail-identity-tests--search "*" 2)
                               (romacs-mail-identity-tests--open "subject:plans" (eq view 'tree)))))
                (ert-info ((format "%s %s at %s, beside %s" draw view id beside))
                  (delete-other-windows)
                  (switch-to-buffer buffer)
                  (romacs-mail-place-tests--go other)
                  (when beside (romacs-mail-place-tests--type "C-x 2"))
                  (romacs-mail-place-tests--go id)
                  (let ((res (romacs-mail-place-test--apply-draw
                              draw view buffer id other root list-swapped #'index #'replace #'rebuild)))
                    (setq buffer (car res) list-swapped (cdr res)))
                  (when (memq draw '(gone elsewhere cut))
                    (romacs-mail-place-tests--settled buffer 1)
                    (when list
                      (with-current-buffer buffer
                        (romacs-mail-place-tests--drawn (lambda () (= 1 (length (romacs-list-shown-rows))))))))
                  (romacs-mail-place-test--wait-idle buffer)
                  (set-buffer buffer)
                  (unless (eq view 'thread) (romacs-list-rows--freshen t))
                  (setq did (append (romacs-mail-place-tests--check
                                     view (cons (cons (selected-window) id)
                                                (and (cdr (window-list)) (list (cons (next-window) other)))))
                                    did)))))))))
    did))

(defun romacs-mail-place-tests--drawn-by (draw)
  "Check each view and command after DRAW, in one window and in two.
Where a mail goes, the same commands hit another one with nothing marked."
  (let ((did (append (romacs-mail-place-test--drawn-group draw '(thread tree) romacs-mail-identity-tests--mine)
                     (romacs-mail-place-test--drawn-group draw '(list) romacs-mail-place-tests--twins))))
    (ert-info ((format "%s" draw))
      (when (memq draw '(elsewhere gone filled restored split cut))
        (should (cl-some (lambda (one) (and (eq (car one) 'asked) (consp (cdr one)))) did))))))

(provide 'romacs-mail-place-test-support)
;;; romacs-mail-place-test-support.el ends here
