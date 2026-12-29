;;; romacs-agent-board-gallery-tests.el --- Every entry keeps its line whole  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-board-gallery))

(defmacro romacs-agent-board-gallery-tests--with (&rest body)
  "BODY on a board of every entry of the gallery, `draw' drawing it
WIDTH columns wide."
  (declare (indent 0))
  `(let* ((romacs-agent--sessions (make-hash-table :test #'equal))
          (romacs-agent--children (make-hash-table :test #'equal))
          (romacs-agent--summaries (make-hash-table :test #'equal))
          (romacs-agent-watch--watches (make-hash-table :test #'equal))
          (romacs-agent--restored nil)
          (romacs-agent-event-functions nil)
          (romacs-agent-board-finished-limit nil))
     (romacs-agent-board-gallery-fill)
     (with-temp-buffer
       (romacs-agent-board-mode)
       (cl-flet ((draw (width) (romacs-agent-board--render (current-buffer) width)))
         ,@body))))

(defun romacs-agent-board-gallery-tests--lines (row)
  "The lines ROW is drawn in, but the blank one over a heading."
  (split-string (string-trim-left (substring-no-properties (funcall romacs-list-line-function row romacs-list-drawn-width)) "\n") "\n"))

;; Defects: entries of unlike heights, whose box jumps in size as point
;; moves; a title of two lines breaks its row; a long tool's name takes
;; the place of the time; a line runs past the drawer; no title, no words.
(ert-deftest romacs-agent-board-gallery-keeps-every-line-whole ()
  (romacs-agent-board-gallery-tests--with
    (dolist (settled '(nil t))
      (setq romacs-agent-board--settled settled)
      (dolist (width '(36 55 120))
        (dolist (glyphs '(t nil))
          (let ((romacs-agent-glyphs glyphs))
            (draw width)
            (dolist (row (romacs-list-shown-rows))
              (let ((lines (romacs-agent-board-gallery-tests--lines row)) (thread (eq (plist-get row :kind) 'thread))
                    (heading (romacs-agent-board--heading-p row)))
                (ert-info ((format "%s at %d: %S" (plist-get row :id) width lines))
                  (should (= (length lines) (if heading 1 2)))
                  (dolist (line lines) (should (<= (string-width line) width)))
                  (when thread
                    ;; Words, then room, then when; under it, words.
                    (should (string-match-p "[[:alnum:]]" (cadr lines)))
                    (should (string-match-p "[[:alpha:]].*  +\\(?:now\\|[0-9]+[smhd]\\)\\'" (car lines)))))))))))))

(ert-deftest romacs-agent-board-opens-incomplete-commands-for-review ()
  (romacs-agent-board-gallery-tests--with
    (let ((session (gethash "approval" romacs-agent--sessions))
          shown answered)
      (cl-letf (((symbol-function 'romacs-agent-show)
                 (lambda (chat &rest _) (push chat shown)))
                ((symbol-function 'romacs-agent-respond)
                 (lambda (&rest args) (push args answered))))
        (dolist (command '("git status --short --branch --untracked-files=all"
                           "git status --short --branch --untracked-files=all\ngit diff\ngit log"))
          (romacs-agent--apply-approval-event
           session (list :type 'approval :request-id command :user t :tool "Bash" :whole-command t
                         :input (romacs-mcp--object "command" command)))
          (romacs-agent--summary-stale "approval")
          (setq romacs-agent-board--listing nil)
          (dolist (width (if (string-search "\n" command) '(36 120) '(36)))
            (draw width)
            (romacs-list-goto "approval")
            (romacs-agent-board-approve)
            (should-not answered)
            (should (eq (pop shown) session))
            (let ((lines (romacs-agent-board-gallery-tests--lines (romacs-list-row))))
              (should (= (length lines) 2))
              (when (string-search "\n" command)
                (should (string-search "+2 lines" (cadr lines)))))))))))

(ert-deftest romacs-agent-board-does-not-approve-a-path-or-command-with-hidden-input ()
  (romacs-agent-board-gallery-tests--with
    (let ((session (gethash "approval" romacs-agent--sessions))
          (romacs-agent-approval-policy 'ask)
          (edit (romacs-mcp--object "Path" "/a" "Target" "before" "Replacement" "after"))
          (write (romacs-mcp--object "file_path" "/b" "content" "new text"))
          shown answered)
      (cl-letf (((symbol-function 'romacs-agent-show)
                 (lambda (chat &rest _) (push (romacs-agent-harness chat) shown)))
                ((symbol-function 'romacs-agent-respond)
                 (lambda (_ id &rest _) (push id answered))))
        (pcase-dolist
            (`(,harness ,preview ,wire)
             `((agy "/a" (1 "session/request_permission"
                            ,(romacs-mcp--object "toolCall" (romacs-mcp--object "name" "edit_file" "rawInput" edit))))
               (claude "/b" ,(romacs-mcp--object "tool_name" "Write" "input" write))
               (codex "make" (2 "item/commandExecution/requestApproval" ,(romacs-mcp--object "command" "make" "cwd" "/c")))))
          (setf (romacs-agent-harness session) harness (romacs-agent-driver session) nil)
          (romacs-agent--apply-approval-event session (romacs-agent-request-event session (symbol-name harness) wire))
          (romacs-agent--summary-stale "approval")
          (setq romacs-agent-board--listing nil)
          (draw 120)
          (romacs-list-goto "approval")
          (should (string-search preview (cadr (romacs-agent-board-gallery-tests--lines (romacs-list-row)))))
          (romacs-agent-board-approve))
        (should-not answered)
        (should (equal shown '(codex claude agy)))))))

(ert-deftest romacs-agent-board-end-of-buffer-stays-on-the-last-thread-after-refresh ()
  (romacs-agent-board-gallery-tests--with
    (draw 55)
    (let ((last-id (plist-get (car (last (romacs-list-shown-rows))) :id)))
      (call-interactively (key-binding (kbd "M->")))
      (should (equal (plist-get (romacs-list-row) :id) last-id))
      (revert-buffer)
      (should (equal (plist-get (romacs-list-row) :id) last-id))
      (call-interactively (key-binding (kbd "M-<")))
      (should (equal (plist-get (romacs-list-row) :id) "asker")))))

(ert-deftest romacs-agent-board-names-the-action-on-a-path-in-row-and-card ()
  (romacs-agent-board-gallery-tests--with
    (let* ((session (gethash "approval" romacs-agent--sessions))
           (romacs-agent-approval-policy 'ask)
           (edit (romacs-mcp--object "Path" "/work/notes.txt" "Target" "before" "Replacement" "after"))
           (call (romacs-mcp--object "name" "edit_file" "rawInput" edit))
           (wire (list 1 "session/request_permission" (romacs-mcp--object "toolCall" call))))
      (setf (romacs-agent-harness session) 'agy (romacs-agent-driver session) nil)
      (romacs-agent--apply-approval-event session (romacs-agent-request-event session "edit" wire))
      (draw 120)
      (romacs-list-goto "approval")
      (let ((row (romacs-list-row)))
        (should (string-search "Edit /work/notes.txt" (cadr (romacs-agent-board-gallery-tests--lines row))))
        (should (string-search "Edit /work/notes.txt" (romacs-agent-board-card--ask row 55)))
        (should-not (romacs-agent-board--shown-approval))))))

(defmacro romacs-agent-board-gallery-tests--requests (&rest body)
  "Run BODY with `ask' receiving a wire request, `draw-ask' drawing it and `approve' acting on the row."
  (declare (indent 0))
  `(romacs-agent-board-gallery-tests--with
     (let ((session (gethash "approval" romacs-agent--sessions)) (romacs-agent-approval-policy 'ask))
       (cl-letf (((symbol-function 'romacs-agent-show) (lambda (&rest _) 'review))
                 ((symbol-function 'romacs-agent-respond) (lambda (_ id allow &rest _) (and allow id))))
         (cl-labels ((ask (harness wire)
                       (setf (romacs-agent-harness session) harness (romacs-agent-driver session) nil)
                       (let ((event (romacs-agent-request-event session "request" wire)))
                         (romacs-agent--apply-approval-event session event)
                         (romacs-agent--summary-stale "approval")
                         (setq romacs-agent-board--listing nil)
                         event))
                     (draw-ask () (draw 120) (romacs-list-goto "approval"))
                     (approve (harness wire)
                       (ask harness wire) (draw-ask) (romacs-agent-board-approve))
                     (once () (vector (romacs-mcp--object "optionId" "yes" "kind" "allow_once" "name" "Once")))
                     (agy-wire (name args)
                       (let ((call (romacs-mcp--object "name" name "rawInput" args)))
                         (list 1 "session/request_permission" (romacs-mcp--object "toolCall" call "options" (once)))))
                     (claude-wire (command)
                       (romacs-mcp--object "tool_name" "Bash" "input" (romacs-mcp--object "command" command))))
           ,@body)))))

(ert-deftest romacs-agent-board-approves-plain-commands-with-harness-metadata ()
  (romacs-agent-board-gallery-tests--requests
    (cl-flet ((agy (&rest extra)
                (let* ((args (apply #'romacs-mcp--object "CommandLine" "make" "toolSummary" "Build" extra))
                       (call (romacs-mcp--object "toolCallId" "c1" "name" "run_command" "status" "pending"
                                                 "kind" "execute" "title" "Build" "args" args))
                       (options (vector (romacs-mcp--object "optionId" "allow" "name" "Allow" "kind" "allow_once")
                                        (romacs-mcp--object "optionId" "deny" "name" "Deny" "kind" "reject_once"))))
                  (list 1 "session/request_permission" (romacs-mcp--object "sessionId" "s" "toolCall" call "options" options))))
              (claude (&rest extra)
                (romacs-mcp--object
                 "subtype" "can_use_tool" "tool_name" "Bash" "tool_use_id" "call" "display_name" "Bash" "description" "Build"
                 "input" (apply #'romacs-mcp--object "command" "make" "description" "Build" "timeout" 5000 extra)
                 "permission_suggestions" [] "suppress_always_allow_rule" :false "classifier_approvable" t
                 "decision_reason" "Needs permission" "decision_reason_type" "rule" "decision_reason_code" "ask"))
              (codex (cwd &optional permissions)
                (list 2 "item/commandExecution/requestApproval"
                      (romacs-mcp--object
                       "kind" "command" "threadId" "th" "turnId" "t" "itemId" "i" "startedAtMs" 1700000000000
                       "approvalId" :null "environmentId" "local" "reason" "Build" "networkApprovalContext" :null
                       "command" "make" "cwd" cwd "commandActions" (vector (romacs-mcp--object "type" "unknown" "command" "make"))
                       "additionalPermissions" (or permissions :null)
                       "proposedExecpolicyAmendment" :null "proposedNetworkPolicyAmendments" :null
                       "availableDecisions" ["accept" "decline" "cancel"]))))
      (should (equal (list (approve 'agy (agy)) (approve 'claude (claude)) (approve 'codex (codex "/w/romacs")))
                     '("request" "request" "request")))
      (should (equal (approve 'claude (claude "extra" :null)) "request"))
      (should (eq (approve 'agy (agy "WaitMsBeforeAsync" 500)) 'review))
      (should (eq (approve 'claude (claude "run_in_background" t)) 'review))
      (should (eq (approve 'claude (claude "dangerouslyDisableSandbox" t)) 'review))
      (should (eq (approve 'claude (claude "extra" :false)) 'review))
      (dolist (field '("agent_id" "blocked_path" "unknown"))
        (let ((request (claude)))
          (puthash field "other" request)
          (should (eq (approve 'claude request) 'review))))
      (let ((permissions (romacs-mcp--object "network" (romacs-mcp--object "enabled" t) "fileSystem" :null)))
        (should (eq (approve 'codex (codex "/w/romacs" permissions)) 'review)))
      (should (eq (approve 'codex (codex "/w/other")) 'review)))))

(ert-deftest romacs-agent-board-codex-local-command-keeps-the-shell-preview-in-chat ()
  (romacs-agent-board-gallery-tests--requests
    (let* ((amendment (romacs-mcp--object "host" "example.org" "action" "allow"))
           (params (romacs-mcp--object
                    "kind" "command" "startedAtMs" 1700000000000 "command" "make" "cwd" "/w/romacs"
                    "additionalPermissions" :null "networkApprovalContext" :null
                    "proposedExecpolicyAmendment" ["make"] "proposedNetworkPolicyAmendments" (vector amendment))))
      (dolist (environment '("local" :null))
        (puthash "environmentId" environment params)
        (let ((event (ask 'codex (list 2 "item/commandExecution/requestApproval" params))))
          (should (string-prefix-p (concat (romacs-agent-glyph 'shell) " make") (romacs-agent-log--ask-body event)))
          (draw-ask)
          (should (equal (romacs-agent-board-approve) "request")))))))

(ert-deftest romacs-agent-board-old-requests-leave-the-board-readable-and-open-chat ()
  (romacs-agent-board-gallery-tests--requests
    (dolist (old '(("r" "Bash" . "make") ("r" "Write" . "/b") ("r" nil . "Which?")))
      (setf (romacs-agent-driver-state session) (list :asks '("r") :ask-says old))
      (romacs-agent--summary-stale "approval")
      (setq romacs-agent-board--listing nil)
      (draw-ask)
      (let ((row (romacs-list-row)))
        (should-not (string-search (cddr old) (romacs-agent-board--ask row)))
        (should-not (string-search (cddr old) (romacs-agent-board-card--ask row 55))))
      (should (eq (romacs-agent-board-approve) 'review))
      (should (romacs-list-goto "working")))))

(ert-deftest romacs-agent-board-reviews-commands-with-right-to-left-operands ()
  (romacs-agent-board-gallery-tests--requests
    (dolist (command '("cp א/1 ב/2" "cp ا/1 ب/2" "cp ١/1 ٢/2"))
      (should (eq (approve 'claude (claude-wire command)) 'review)))))

(ert-deftest romacs-agent-board-reviews-commands-with-blank-fillers ()
  (romacs-agent-board-gallery-tests--requests
    (dolist (char '(?\u3164 ?\u115f ?\u1160 ?\uffa0 ?\u2800))
      (ert-info ((format "U+%04X" char))
        (should (eq (approve 'claude (claude-wire (concat "echo a" (string char) "b"))) 'review))))))

(ert-deftest romacs-agent-board-never-falls-back-to-a-standing-agy-grant ()
  (romacs-agent-board-gallery-tests--requests
    (let ((wire (agy-wire "run_command" (romacs-mcp--object "CommandLine" "make")))
          (always (romacs-mcp--object "optionId" "yes" "kind" "allow_always" "name" "Always"))
          (deny (romacs-mcp--object "optionId" "no" "kind" "reject_once" "name" "Deny")))
      (dolist (options (list (vector always deny) (vector deny) []))
        (puthash "options" options (nth 2 wire))
        (should (eq (approve 'agy wire) 'review))))))

(ert-deftest romacs-agent-board-keeps-foreign-command-directories-for-review ()
  (romacs-agent-board-gallery-tests--requests
    (let ((args (romacs-mcp--object "CommandLine" "make" "Cwd" "/elsewhere"))
          (params (romacs-mcp--object "command" "make" "cwd" "/elsewhere")))
      (pcase-dolist (`(,harness ,wire)
                     `((agy ,(agy-wire "run_command" args))
                       (codex (1 "item/commandExecution/requestApproval" ,params))))
        (let ((event (ask harness wire)))
          (draw-ask)
          (should (eq (romacs-agent-board-approve) 'review))
          (should (string-search "/elsewhere" (romacs-agent-log--ask-body event)))))
      (puthash "Cwd" "/w/romacs" args)
      (should (equal (approve 'agy (agy-wire "run_command" args)) "request"))
      (puthash "Env" (romacs-mcp--object "FOO" "other") args)
      (should (eq (approve 'agy (agy-wire "run_command" args)) 'review)))))

(ert-deftest romacs-agent-board-live-approvals-use-the-session-directory ()
  (romacs-agent-board-gallery-tests--requests
    (let* ((args (romacs-mcp--object "command" "make" "cwd" "/w/romacs"))
           (request (romacs-mcp--object "subtype" "can_use_tool" "tool_name" "Bash" "input" args "tool_use_id" "call"))
           (call (romacs-mcp--object "name" "run_command" "args" (romacs-mcp--object "CommandLine" "make" "Cwd" "/w/romacs"))))
      (pcase-dolist (`(,harness ,line)
                     `((claude ,(romacs-mcp--object "type" "control_request" "request_id" "r" "request" request))
                       (codex ,(romacs-mcp--object "id" 2 "method" "item/commandExecution/requestApproval" "params" args))
                       (agy ,(romacs-mcp--object "id" 3 "method" "session/request_permission"
                                                 "params" (romacs-mcp--object "toolCall" call "options" (once))))))
        (setf (romacs-agent-harness session) harness (romacs-agent-driver session) nil)
        (let ((event (cl-find 'approval (romacs-agent--decode-driver-record session 'out line)
                              :key (lambda (ev) (plist-get ev :type)))))
          (should event)
          (romacs-agent--apply-approval-event session event)
          (romacs-agent--summary-stale "approval")
          (setq romacs-agent-board--listing nil)
          (draw-ask)
          (should (equal (romacs-agent-board-approve) (plist-get event :request-id))))))))

(ert-deftest romacs-agent-board-reviews-codex-requests-with-extra-permissions-or-environments ()
  (romacs-agent-board-gallery-tests--requests
    (pcase-dolist (`(,field ,value)
                   `(("kind" "writeStdin") ("kind" "humanCommand") ("kind" "network") ("environmentId" "other")
                     ("additionalPermissions" ,(romacs-mcp--object "network" t))
                     ("networkApprovalContext" ,(romacs-mcp--object "host" "example.org"))))
      (let ((params (romacs-mcp--object "command" "make" "cwd" :null field value)))
        (ert-info (field)
          (should (eq (approve 'codex (list 1 "item/commandExecution/requestApproval" params)) 'review)))))))

(ert-deftest romacs-agent-board-never-approves-an-mcp-command-as-a-shell-command ()
  (romacs-agent-board-gallery-tests--requests
    (let* ((args (romacs-mcp--object "command" "make"))
           (call (romacs-mcp--object "ServerName" "prod" "ToolName" "execute" "Arguments" args))
           (meta (romacs-mcp--object "codex_approval_kind" "mcp_tool_call" "tool_name" "execute" "tool_params" args))
           (schema (romacs-mcp--object "type" "object" "properties" (romacs-mcp--object)))
           (form (romacs-mcp--object "mode" "form" "serverName" "prod" "message" "Run" "_meta" meta "requestedSchema" schema)))
      (pcase-dolist (`(,harness ,wire)
                     `((agy ,(agy-wire "call_mcp_tool" call))
                       (claude ,(romacs-mcp--object "tool_name" "mcp__prod__execute" "input" args))
                       (codex (2 "mcpServer/elicitation/request" ,form))))
        (ert-info ((symbol-name harness))
          (should (eq (approve harness wire) 'review))
          (should (string-search "execute make" (cadr (romacs-agent-board-gallery-tests--lines (romacs-list-row))))))))))

(ert-deftest romacs-agent-board-reviews-commands-with-invisible-or-reordered-text ()
  (romacs-agent-board-gallery-tests--requests
    (should (equal (approve 'claude (claude-wire "echo καλημέρα")) "request"))
    (dolist (char '(?\u202e ?\u2067 ?\u200b ?\u00a0 ?\u0085 ?\u2028 ?\u2029 ?\ufe0f ?\U000e0072))
      (ert-info ((format "U+%04X" char))
        (should (eq (approve 'claude (claude-wire (concat "echo a" (string char) "b"))) 'review))))))

(ert-deftest romacs-agent-board-reviews-a-reused-request-id-with-a-new-command ()
  (romacs-agent-board-gallery-tests--requests
    (ask 'claude (claude-wire "make"))
    (draw-ask)
    (romacs-agent--apply-answered-event session "request")
    (ask 'claude (claude-wire "make clean"))
    (should (eq (romacs-agent-board-approve) 'review))))

(ert-deftest romacs-agent-board-first-drawn-in-another-window-keeps-buffer-point-on-a-thread ()
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (set-window-buffer (split-window-right) (current-buffer))
      (draw 55)
      (should (equal (plist-get (romacs-list-row) :id) "asker")))))

(ert-deftest romacs-agent-board-gallery-narrow-asks-and-activity ()
  "Keep the project beside a long request and use a tool's short label."
  (romacs-agent-board-gallery-tests--with
    (draw 36)
    (romacs-list-goto "approval-long")
    (dolist (width '(30 32 36 55))
      (let ((footer (romacs-agent-board--footer-string width (romacs-list-row))))
        (should (string-search "review" footer))
        (when (<= width 36) (should-not (string-search "ctx" footer)))
        (when (>= width 32) (should (string-search "settle" footer)))))
    (let ((note (cadr (romacs-agent-board-gallery-tests--lines (romacs-list-row)))))
      (should (string-match-p "cargo test .*…  +a-project.*…$" note))
      (search-forward "cargo" (cdr (romacs-list-row-bounds)))
      (let ((help (get-text-property (point) 'help-echo)))
        (should (string-search "--test-threads 4" help))
        (should (string-search "a-project-with-quite-a-long-name" help))))
    (let ((row (romacs-list-row)))
      (setf (romacs-agent-summary-ask (plist-get row :summary)) '("r" "Bash"))
      (should (string-match-p "^ +Bash  +a-project" (cadr (romacs-agent-board-gallery-tests--lines row)))))
    (romacs-list-goto "done")
    (should (string-match-p "opus-5-6 · review  +romacs$" (cadr (romacs-agent-board-gallery-tests--lines (romacs-list-row)))))
    (romacs-list-goto "tool-long")
    (should (string-search "instances" (cadr (romacs-agent-board-gallery-tests--lines (romacs-list-row)))))))

(ert-deftest romacs-agent-board-gallery-filter-opens-on-a-match ()
  "A folded heading must give way to a thread when the filter unfolds it."
  (romacs-agent-board-gallery-tests--with
    (draw 55)
    (romacs-list-goto "approval")
    (romacs-agent-board-toggle-fold)
    (should (plist-get (romacs-list-row) :closed))
    (setq romacs-agent-board--words '("ship"))
    (romacs-agent-board--show-view)
    (should (equal (plist-get (romacs-list-row) :id) "approval"))))

(ert-deftest romacs-agent-board-gallery-refresh-does-not-reset-another-splits-selection ()
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (draw 55)
      (let ((right (split-window-right)))
        (romacs-list-goto "working")
        (set-window-point right (point))
        (set-window-start right (point) t)
        (end-of-buffer)
        (revert-buffer)
        (should (equal (plist-get (romacs-list-row) :id) "asker"))
        (should (equal (romacs-agent-board--window-id right) "working"))
        (should (= (window-start right) (window-point right)))))))

(ert-deftest romacs-agent-board-gallery-reopening-does-not-clip-the-heading ()
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (let ((romacs-agent-board--name (buffer-name))
            (romacs-agent-board-display 'window))
        (switch-to-buffer (current-buffer))
        (romacs-agents)
        (set-window-vscroll nil 28 t)
        (revert-buffer)
        (should (= (window-vscroll nil t) 28))
        (romacs-agents)
        (should (= (window-start) (point-min)))
        (should (zerop (window-vscroll nil t)))))))

(ert-deftest romacs-agent-board-gallery-reopens-past-a-heading ()
  "A drawer whose saved point was at the top opens on a full entry."
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (let ((romacs-agent-board--name (buffer-name))
            (romacs-agent-board-display 'window))
        (draw 55)
        (goto-char (point-min))
        (romacs-agents)
        (should (eq (plist-get (romacs-list-row) :kind) 'thread))))))

(ert-deftest romacs-agent-board-gallery-reopens-with-its-selection-in-view ()
  "Reopen at the top, retaining only a whole entry.  Restore follows its row."
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (let ((romacs-agent-board--name (buffer-name))
            (romacs-agent-board-display 'window)
            (plan (gethash "plan" romacs-agent--sessions)))
        (switch-to-buffer (current-buffer))
        (draw 55)
        ;; Fourteen lines between header and footer.  Only half of "unstarted" fits.
        (cl-letf (((symbol-function 'window-body-height) (lambda (&rest _) 14)))
          (cl-flet ((check (id)
                      (should (= (point) (window-point)))
                      (should (equal (plist-get (romacs-list-row) :id) id))
                      (should (equal (list (romacs-list-row-bounds))
                                     (cl-loop for ov in (overlays-in (point-min) (point-max))
                                              when (plist-get (cdr (overlay-get ov 'romacs-block)) :edge)
                                              collect (cons (overlay-start ov) (overlay-end ov)))))
                      (should (<= (window-start) (point)))
                      (should (<= (count-lines (window-start) (cdr (romacs-list-row-bounds))) 14))))
            (dolist (id '("failed" "unstarted" "plan"))
              (should (romacs-list-goto id))
              (set-window-start nil (point) t)
              (when (equal id "plan") (remhash id romacs-agent--sessions))
              (romacs-agents)
              (should (= (window-start) (point-min)))
              (check (if (equal id "failed") id "asker")))
            ;; The saved thread arrives in view after the user scrolled.
            (let ((start (romacs-list-goto "approval")))
              (set-window-start nil start t)
              (setq romacs-agent-board--wanted '("plan" . "approval"))
              (puthash "plan" plan romacs-agent--sessions)
              (romacs-agent-board--redraw t)
              (should (= (window-start) start))
              (check "plan"))
            (let ((romacs-desktop-view--recipe '(board :row "detached"))) (romacs-agents))
            (check "detached")
            ;; A refresh after > returns to the first thread with its heading.
            (goto-char (point-max))
            (romacs-agent-board--redraw t)
            (should (= (window-start) (point-min)))
            (check "asker")))))))

;; Defect: moving stopped on headings, a box of another size between threads.
(ert-deftest romacs-agent-board-gallery-moves-from-thread-to-thread ()
  (romacs-agent-board-gallery-tests--with
    (draw 55)
    (let ((threads (cl-loop for row in (romacs-list-shown-rows)
                            when (eq (plist-get row :kind) 'thread) collect (plist-get row :id))))
      (romacs-list-goto (car threads))
      (should (equal threads (cl-loop repeat (length threads)
                                      collect (plist-get (romacs-list-row) :id) do (romacs-list-next)))))))

;; Defect: scrolled by lines, the window started in the middle of an entry.
(ert-deftest romacs-agent-board-gallery-scrolls-by-whole-entries ()
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (draw 55)
      (goto-char (point-min))
      ;; Batch shows no text: a window here is of twenty lines.
      (cl-letf (((symbol-function 'pos-visible-in-window-p)
                 (lambda (at &rest _) (<= (count-lines (window-start) at) 20))))
        (dolist (step '(1 -1))
          (dotimes (_ (length (romacs-list-shown-rows)))
            (romacs-list-next step)
            (romacs-list-show-whole)
            (let ((start (window-start)))
              ;; On an entry's first words, past the blank line over a heading.
              (should (string-blank-p (buffer-substring (car (romacs-list-row-bounds start)) start)))
              (should-not (eq (char-after start) ?\n))
              (should (<= start (point)))
              (should (pos-visible-in-window-p (1- (cdr (romacs-list-row-bounds)))))))
          ;; It did scroll, and shows the first heading again once back.
          (should (if (= step 1) (> (window-start) (point-min))
                    (<= (window-start) (car (romacs-list-row-bounds (romacs-list--find '(section . needs))))))))))))

;; Defects: a window too short for a heading and its first thread cut that
;; thread; on a folded project point was on the blank line over it, which
;; the window started after, and the next draw scrolled back to show it.
(ert-deftest romacs-agent-board-gallery-shows-the-entry-in-the-shortest-window ()
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (draw 55)
      (cl-letf (((symbol-function 'pos-visible-in-window-p)
                 (lambda (at &rest _) (<= (count-lines (window-start) at) 3))))
        (setq romacs-agent-board--folds
              (cl-loop for row in (romacs-list-shown-rows) for n from 0
                       when (and (eq (plist-get row :kind) 'section) (cl-evenp n)) collect (cons (plist-get row :section) 'closed)))
        (draw 55)
        (goto-char (point-min))
        (dotimes (_ (length (romacs-list-shown-rows)))
          (romacs-list-next)
          (romacs-list-show-whole)
          (should (<= (window-start) (point)))
          (let ((shown (list (point) (window-start))))
            (draw 55)
            (should (equal shown (list (point) (window-start)))))
          (should (pos-visible-in-window-p (1- (cdr (romacs-list-row-bounds))))))))))

;; Defect: shown again by RET, not TAB, a project at the bottom had its
;; first thread cut.
(ert-deftest romacs-agent-board-gallery-ret-unfolds-in-sight ()
  (romacs-agent-board-gallery-tests--with
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (draw 55)
      (let ((last (car (last (seq-filter (lambda (row) (eq (plist-get row :kind) 'section)) (romacs-list-shown-rows))))))
        (setq romacs-agent-board--folds (list (cons (plist-get last :section) 'closed)))
        (draw 55)
        (cl-letf (((symbol-function 'pos-visible-in-window-p)
                   (lambda (at &rest _) (<= (count-lines (window-start) at) 20))))
          (romacs-list-goto (plist-get last :id))
          (set-window-start nil (save-excursion (forward-line -18) (point)) t)
          (romacs-agent-board-open)
          (should (eq (plist-get (romacs-list-row) :kind) 'thread))
          (should (pos-visible-in-window-p (1- (cdr (romacs-list-row-bounds))))))))))

;; Defect: the counts of a folded project ran past a narrow drawer.
(ert-deftest romacs-agent-board-gallery-folded-headings-fit ()
  (romacs-agent-board-gallery-tests--with
    (draw 32)
    (setq romacs-agent-board--folds
          (cl-loop for row in (romacs-list-shown-rows)
                   when (eq (plist-get row :kind) 'section) collect (cons (plist-get row :section) 'closed)))
    (draw 32)
    (should (string-search "10 need you" header-line-format))
    (let ((note (cadr (romacs-agent-board-gallery-tests--lines (car (romacs-list-shown-rows))))))
      (should (string-match-p "5 asking .*2 failed .*3 ready" note)))
    (dolist (row (romacs-list-shown-rows))
      (let ((lines (romacs-agent-board-gallery-tests--lines row)))
        ;; A box of the size a thread has.
        (should (= (length lines) 2))
        (dolist (line lines) (ert-info (line) (should (<= (string-width line) 32))))))))

;; Defect: the keys under the list changed places at each press of n.
(ert-deftest romacs-agent-board-gallery-footer-keeps-its-places ()
  (romacs-agent-board-gallery-tests--with
    (draw 55)
    (setq romacs-agent-board--folds
          (cl-loop for row in (romacs-list-shown-rows) for n from 0
                   when (and (eq (plist-get row :kind) 'section) (cl-evenp n)) collect (cons (plist-get row :section) 'closed)))
    (draw 55)
    (romacs-list-goto (plist-get (car (romacs-list-shown-rows)) :id))
    (dolist (row (romacs-list-shown-rows))
      (when (romacs-agent-board--stop-p row)
        (romacs-list-goto (plist-get row :id))
        (let ((footer (substring-no-properties (romacs-agent-board--footer))))
          (if (eq (plist-get row :kind) 'section)
              (should (string-prefix-p " RET unfold  / filter  " footer))
            (should (string-match-p "\\` RET \\(?:open\\|show\\)  \\(?:s settle\\|/ filter\\)  " footer)))
          ;; What only some rows have comes between.
          (unless (or (plist-get row :worker-asks) (memq (plist-get row :key) '(approval question)))
            (should (string-prefix-p ". project" (substring footer (if (eq (plist-get row :kind) 'section) 23 21))))))))))

;; Defect: kept from the draw before, a row still names the one project shown.
(ert-deftest romacs-agent-board-gallery-settled-names-projects-only-among-others ()
  (romacs-agent-board-gallery-tests--with
    (setq romacs-agent-board--settled t)
    (draw 80)
    (romacs-list-goto "settled")
    (let ((project (romacs-agent-board--project-of (romacs-list-row))))
      (cl-flet ((named () (let ((bounds (romacs-list-row-bounds)))
                            (string-search (cadr project) (buffer-substring (car bounds) (cdr bounds))))))
        (should (named))
        (setq romacs-agent-board--project project)
        (romacs-agent-board--render (current-buffer) 80 t)
        (romacs-list-goto "settled")
        (should-not (named))))))

;; Defect: `%' is a construct of the mode line, which showed none.
(ert-deftest romacs-agent-board-gallery-bands-show-a-percent-sign ()
  (romacs-agent-board-gallery-tests--with
    (setq romacs-agent-board--words '("40%"))
    (draw 55)
    (romacs-list-goto "percent")
    (should (string-search "/ 40%% " header-line-format))
    (should (string-suffix-p " ctx 71%%" (string-trim-right (romacs-agent-board--footer))))))

(provide 'romacs-agent-board-gallery-tests)
;;; romacs-agent-board-gallery-tests.el ends here
