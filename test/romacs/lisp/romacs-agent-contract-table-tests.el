;;; romacs-agent-contract-table-tests.el --- One fact through every reader -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-contract-verdict-tests)
  (require 'romacs-agent-contract-replies-tests)
  (require 'romacs-agent-contract-markup-tests))
(require 'romacs-agent)

(defun romacs-agent-table--answer (text &optional tool)
  "One reply containing TEXT, optionally following a tool call."
  (cl-flet* ((obj (&rest fields) (apply #'romacs-mcp--object fields))
             (assistant (id block) (obj "type" "assistant" "message" (obj "id" id "content" (vector block))))
             (item (id type &rest fields)
               (obj "method" "item/completed" "params" (obj "item" (apply #'obj "type" type "id" id fields))))
             (update (kind &rest fields)
               (obj "method" "session/update" "params" (obj "update" (apply #'obj "sessionUpdate" kind fields)))))
    (let* ((block (obj "type" "text" "text" text))
           (claude (append (when tool (list (assistant "tool" (obj "type" "tool_use" "id" "f" "name" "Read" "input" (obj)))
                                            (obj "type" "user" "message"
                                                 (obj "content" (vector (obj "type" "tool_result" "tool_use_id" "f" "content" "ok"))))))
                           (list (assistant "a" block)))))
      (list
       (list 'claude claude claude)
       (list 'codex
             (append (when tool (list (item "f" "commandExecution" "command" "pwd" "status" "completed")))
                     (list (item "x" "agentMessage" "text" text)))
             (append (when tool (list (romacs-agent-replies--line "response_item" "type" "custom_tool_call" "call_id" "f"
                                                                 "name" "exec" "input" "text(42)")
                                       (romacs-agent-replies--line "response_item" "type" "custom_tool_call_output"
                                                                  "call_id" "f" "output" "42")))
                     (list (romacs-agent-replies--typed "x" text))))
       (list 'agy
             (append (when tool (list (update "tool_call" "toolCallId" "f" "title" "Read" "status" "completed")))
                     (list (update "agent_message_chunk" "content" block)
                           (obj "id" "session/prompt:1" "result" (obj "stopReason" "end_turn"))))
             'journal)))))

(defun romacs-agent-table--rows ()
  "FACT, (event chat-entry handoff-role task-type visible-text), then driver cells.
A cell is (driver reason) or (driver live saved [expect [saved-expect]]).
Live lines are outputs, except ask and notice sent through :input.
Saved lines are native records or the symbol journal for replay."
  (cl-flet* ((obj (&rest fields) (apply #'romacs-mcp--object fields))
             (user (text &rest fields) (apply #'obj "type" "user" "message" (obj "content" text) fields))
             (event (type &rest fields)
               (obj "type" "event_msg" "timestamp" "2026-12-24T09:00:00Z" "payload" (apply #'obj "type" type fields)))
             (request (text)
               (event "item_completed" "item"
                      (obj "type" "UserMessage" "id" "u" "content" (vector (obj "type" "text" "text" text))))))
    (let ((notice (cadr romacs-agent-verdict--quotes))
          (arrival '(arrival arrival tool "message" "Go"))
          (ask (request "Ask"))
          (answer '(delta text assistant "assistant" "Result")))
      `((prompt (input prompt user "user" "Ask")
                (claude (ask) (,(user "Ask" "promptSource" "typed"))) (codex (ask) (,ask)) (agy (ask) journal))
        (command (input prompt tool "notice" "/clear")
                 (claude "Only saved transcripts encode local commands" (,(user "<command-name>/clear</command-name>")))
                 (codex "Codex saves commands as raw messages that history ignores") (agy "ACP sends skill invocations as prompts"))
        (notice (input arrival tool "message" "Go")
                (claude (notice) (,(user notice "promptSource" "sdk")) nil ,arrival)
                (codex (notice) (,(request notice)) nil ,arrival) (agy (notice) journal))
        (answer ,answer ,@(romacs-agent-table--answer "Result"))
        (after-tool ,answer ,@(romacs-agent-table--answer "Result" t))
        ,@(romacs-agent-table--ends #'user #'event ask)
        (markup (delta text assistant "assistant" ,romacs-agent-markup-tests--link)
                (claude "No desktop directives")
                ,(assq 'codex (romacs-agent-table--answer romacs-agent-markup-tests--raw))
                (agy "No desktop directives"))))))

(defun romacs-agent-table--ends (user event ask)
  (cl-flet* ((obj (&rest fields) (apply #'romacs-mcp--object fields))
             (turn (status &rest fields)
               (obj "method" "turn/completed" "params" (obj "turn" (apply #'obj "id" "t" "status" status fields))))
             (failure (flag) (obj "type" "assistant" flag t "message"
                                  (obj "content" (vector (obj "type" "text" "text" "Refused"))))))
    (let ((err (obj "message" "Refused")))
      `((api-error (done turn tool "turn" "Refused")
                   (claude (,(failure "is_api_error_message")) (,(failure "isApiErrorMessage"))
                           (error error tool "notice" "Refused"))
                   (codex (,(turn "failed" "error" err)) (,ask ,(funcall event "task_complete" "error" err)))
                   ;; No Agy prompt error was found in the journals.
                   (agy (ask ,(obj "id" "session/prompt:1" "error" err)) journal))
        (interruption (done work tool "turn" "Interrupted")
                      (claude (,(obj "type" "result" "subtype" "error_during_execution" "is_error" t
                                     "terminal_reason" "aborted_tools" "duration_ms" 2000
                                     "errors" ["[ede_diagnostic] result_type=sample"]))
                              (,(funcall user (vector (obj "type" "text" "text" "[Request interrupted by user]"))
                                         "promptId" "u")) nil
                              (done turn tool "turn" "[Request interrupted by user]"))
                      (codex (,(turn "interrupted")) (,(funcall event "turn_aborted")))
                      (agy (ask ,(obj "id" "session/prompt:1" "result" (obj "stopReason" "cancelled"))) journal))
        (compaction (compacted note nil "notice" "context compacted")
                    (claude (,(obj "type" "system" "subtype" "compact_boundary")
                             ,(funcall user "Facts" "isSynthetic" t))
                            (,(funcall user "Facts" "isCompactSummary" t)) (compacted note nil "notice" "Facts"))
                    (codex (,(obj "method" "item/completed" "params" (obj "item" (obj "type" "contextCompaction" "id" "c"))))
                           (,(funcall event "item_completed" "item" (obj "type" "ContextCompaction" "id" "c"))))
                    (agy "ACP has no compaction update"))))))

(defun romacs-agent-table--records (session lines)
  (cl-loop for line in lines for seq from 1
           collect
           (if (hash-table-p line) (romacs-mcp--object "seq" seq "out" line)
             (let* ((notice (eq line 'notice))
                    (text (if notice (cadr romacs-agent-verdict--quotes) "Ask"))
                    (input (funcall (plist-get (romacs-agent--driver session) :input) session text 1)))
               (romacs-agent--decorate-input-record
                input (if notice '(:id 1 :messages ((:id "m-1" :kind "parent" :from (:name "lead") :text "Go")))
                        '(:id 1)) nil)
               (romacs-mcp--object "seq" seq "in" input)))))

(defun romacs-agent-table--check (harness fact expected events)
  (pcase-let* ((`(,kind ,entry ,role ,type ,text) expected)
               (chat (romacs-agent-verdict--chat harness events))
               (at (string-search text chat))
               (brief (romacs-agent-handoff-items events))
               (activity (romacs-agent-task-read-items events "activity"))
               (match (lambda (item) (string-search text (or (plist-get item :text) "")))))
    (should (cl-find kind events :key (lambda (event) (plist-get event :type))))
    (should at)
    (should-not (string-search text chat (+ at (length text))))
    (should (eq (cl-loop for i downfrom at to 0 thereis (get-text-property i 'romacs-agent-log-entry chat)) entry))
    (when (eq fact 'after-tool)
      (should (equal (cl-loop for e in events until (eq (plist-get e :type) 'delta)
                              when (eq (plist-get e :type) 'tool) collect (plist-get e :state))
                     '(started completed)))
      (should (eq (plist-get (car brief) :role) 'tool))
      (should (equal (plist-get (car activity) :type) "tool")))
    (when (eq fact 'interruption)
      (should (cl-some (lambda (e) (plist-get e :interrupted)) events))
      (should-not (string-search "[ede_diagnostic]" chat))
      (dolist (item (append brief activity))
        (should-not (string-search "[ede_diagnostic]" (or (plist-get item :text) "")))))
    (if role
        (should (equal (mapcar (lambda (i) (plist-get i :role)) (cl-remove-if-not match brief)) (list role)))
      (should-not brief))
    (let ((items (if (eq fact 'compaction) activity (cl-remove-if-not match activity))))
      (should (equal (mapcar (lambda (item) (plist-get item :type)) items) (list type)))
      (when (eq fact 'interruption) (should (equal (plist-get (car items) :status) "interrupted")))
      (when (eq fact 'api-error) (should (equal (plist-get (car items) :status) "failed"))))))

(defun romacs-agent-table--history (harness saved records)
  (if (eq saved 'journal)
      (romacs-agent-handoff--replay (romacs-agent--make :id "past" :harness harness :provider (symbol-name harness))
                                    (list :records records))
    (let ((file (make-temp-file "contract")))
      (unwind-protect
          (progn
            (with-temp-file file
              (dolist (row saved) (insert (if (stringp row) row (concat (json-serialize row) "\n")))))
            (romacs-agent-handoff--transcript harness (list :path file)))
        (delete-file file)))))

(defun romacs-agent-table--cell (harness fact expected cell)
  (pcase-let* ((`(,_ ,live ,saved ,override ,history) cell)
               (want (or override expected))
               (session (romacs-agent--make :id "table" :harness harness :provider (symbol-name harness)))
               (records (unless (stringp live) (romacs-agent-table--records session live))))
    (when records
      (ert-info ("live")
        (let* (events (romacs-agent-event-functions (list (lambda (_ e) (push (romacs-agent-reply-author harness e) events)))))
          (dolist (record records) (romacs-agent--record session record))
          (romacs-agent-table--check harness fact want (nreverse events)))))
    (ert-info ("history")
      (romacs-agent-table--check harness fact (or history want)
                                 (romacs-agent-table--history harness saved records)))))

(defconst romacs-agent-table--handover-directory
  (expand-file-name "romacs-agent-handover-resources" (file-name-directory (or load-file-name buffer-file-name))))

(defun romacs-agent-table--cases (file)
  "Read FILE, the same records that romacs-agent-host folds into status.json."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file romacs-agent-table--handover-directory))
    (append (json-parse-buffer :false-object nil :null-object :null) nil)))

(defun romacs-agent-table--fold (session records)
  (cl-loop for record across records for seq from 1 do
           (puthash "seq" seq record)
           (romacs-agent--record session record)))

(ert-deftest romacs-agent-contract-table-handover ()
  "The live driver and the restored host status must agree on the default prompt."
  (pcase-dolist (`[,name ,cut ,records] (romacs-agent-table--cases "ends.json"))
    (ert-info ((json-serialize records))
      (let* ((driver (intern name))
             (done (length records))
             (session (romacs-agent--make :id "live" :harness driver :provider name))
             (restored (romacs-agent--make :id "restored" :harness driver :provider name))
             (romacs-agent-event-functions nil))
        (romacs-agent-table--fold session records)
        (should (= (romacs-agent-completed-seq session) done))
        (romacs-agent--apply-status restored (romacs-mcp--object "turnSeq" 1 "doneSeq" done "lastTurnCut" cut))
        (dolist (s (list session restored))
          (let ((item (romacs-agent-verdict--switch-item s nil)))
            (should (equal (romacs-agent-item-text item)
                           (if cut romacs-agent-switch-after-cut romacs-agent-switch-default)))))))))

(defun romacs-agent-table--status-prompt (row flag route)
  "Fold ROW, then recover the host's later status with FLAG by ROUTE."
  (pcase-let* ((`[,name ,before ,records] row)
               (dir (make-temp-file "handover-" t))
               (manifest (romacs-mcp--object "id" (romacs-agent--uuid) "harness" name "cwd" dir "seenSeq" 0))
               (session (romacs-agent--of-manifest dir manifest))
               (romacs-agent-event-functions nil)
               (done (length records))
               (status (romacs-mcp--object "state" "exited" "seq" (+ done 3) "turnSeq" 1 "doneSeq" done "exitCode" 0)))
    (unwind-protect
        (progn
          (romacs-agent-table--fold session records)
          (should (= (romacs-agent-completed-seq session) done))
          (should (equal (romacs-agent-switch-prompt session)
                         (if before romacs-agent-switch-after-cut romacs-agent-switch-default)))
          (setf (romacs-agent-state session) 'detached)
          (when flag (puthash "lastTurnCut" flag status))
          (romacs-agent--write-json (expand-file-name "host.json" dir) (romacs-mcp--object "ring" t))
          (romacs-agent--write-json (expand-file-name "status.json" dir) status)
          (if (eq route 'catch-up)
              (should (romacs-agent--caught-up-p session))
            (romacs-agent--load-rest session manifest))
          (should (= (romacs-agent-seq session) (+ done 3)))
          (romacs-agent-switch-prompt session))
      (delete-directory dir t))))

(defun romacs-agent-table--check-status (route)
  ;; A missed steer can change lastTurnCut without advancing doneSeq.
  (let ((cases (romacs-agent-table--cases "ends.json")))
    (dolist (name '("codex" "claude" "agy"))
      (pcase-dolist (`(,before ,flag ,expected)
                     '((t nil t) (nil t t) (t :false nil)))
        (ert-info ((format "%s, lastTurnCut %S" name flag))
          (let ((row (cl-find-if (lambda (r) (and (equal (aref r 0) name) (eq (aref r 1) before))) cases)))
            (should (equal (romacs-agent-table--status-prompt row flag route)
                           (if expected romacs-agent-switch-after-cut romacs-agent-switch-default)))))))))

(ert-deftest romacs-agent-contract-table-catch-up-status ()
  (romacs-agent-table--check-status 'catch-up))

(ert-deftest romacs-agent-contract-table-load-status ()
  (romacs-agent-table--check-status 'load))

(ert-deftest romacs-agent-contract-table-handover-sequences ()
  "A cut survives until the next input, even across a harness's own turns."
  (pcase-dolist (`[,name ,harness ,cut ,records] (romacs-agent-table--cases "sequences.json"))
    (ert-info (name)
      (let ((session (romacs-agent--make :id "live" :harness (intern harness) :provider harness))
            (romacs-agent-event-functions nil))
        (romacs-agent-table--fold session records)
        (should (equal (romacs-agent-switch-prompt session)
                       (if cut romacs-agent-switch-after-cut romacs-agent-switch-default)))))))

(defun romacs-agent-table--aborted (session code)
  "An API failure with CODE followed by a Claude abort carrying diagnostics."
  (romacs-agent-table--records
   session (list 'ask (romacs-mcp--object "type" "assistant" "error" code "message" (romacs-mcp--object "content" []))
                 (romacs-mcp--object "type" "result" "subtype" "error_during_execution" "is_error" t
                                     "terminal_reason" "aborted_tools" "errors" ["[ede_diagnostic] result_type=sample"]))))

(ert-deftest romacs-agent-contract-table-attach-after-refusal ()
  "The host reports a cut flag, but only replay says a refusal preceded the abort."
  (let ((session (romacs-agent--make :id "live" :harness 'claude :provider "claude"))
        (romacs-agent-event-functions nil))
    (pcase-let ((`(,start ,refusal ,end) (romacs-agent-table--aborted session "server_error")))
      (romacs-agent--record-from-disk session start)
      (romacs-agent--record-from-disk session refusal)
      (romacs-agent--apply-status session (romacs-mcp--object "attached" 1 "turnSeq" 1 "doneSeq" 0 "lastTurnCut" :false))
      (romacs-agent--record session end)
      (should (equal (romacs-agent-switch-prompt session) romacs-agent-switch-default)))))

(ert-deftest romacs-agent-contract-table-claude-abort-after-api-error ()
  "The API failure wins for switching. The result diagnostic is not a reply."
  (let* ((session (romacs-agent--make :id "live" :harness 'claude :provider "claude"))
         (records (romacs-agent-table--aborted session "authentication_failed"))
         (live nil)
         (romacs-agent-event-functions (list (lambda (_ event) (push (romacs-agent-reply-author 'claude event) live)))))
    (dolist (record records) (romacs-agent--record session record))
    (should (equal (romacs-agent-switch-prompt session) romacs-agent-switch-default))
    (dolist (events (list (nreverse live) (romacs-agent-table--history 'claude 'journal records)))
      (let ((chat (romacs-agent-verdict--chat 'claude events))
            (turn (car (last (romacs-agent-task-read-items events "activity"))))
            (item (car (last (romacs-agent-handoff-items events)))))
        (should (string-search "Interrupted" chat))
        (should-not (string-search "ede_diagnostic" chat))
        (should (equal (plist-get turn :text) "Interrupted"))
        (should (equal (plist-get item :text) "Error: Interrupted"))))))

(ert-deftest romacs-agent-contract-table-claude-abort ()
  "Only the execution result's terminal reason identifies an interruption."
  (pcase-dolist (`(,subtype ,reason ,status)
                 '(("error_during_execution" nil "failed")
                   ("error_max_turns" "aborted_tools" "failed")
                   ("error_during_execution" "aborted_streaming" "interrupted")
                   ("error_during_execution" "aborted_sample" "interrupted")))
    (let* ((result (apply #'romacs-mcp--object "type" "result" "subtype" subtype "is_error" t "errors" ["Interrupted"]
                          (when reason (list "terminal_reason" reason))))
           (events (romacs-agent-table--history 'claude 'journal (list (romacs-mcp--object "seq" 1 "out" result))))
           (turn (car (romacs-agent-task-read-items events "activity"))))
      (should (equal (plist-get turn :status) status))
      (should (equal (plist-get turn :text) "Interrupted")))))

(ert-deftest romacs-agent-contract-table ()
  (should (> (hash-table-count romacs-agent--driver-table) 0))
  (dolist (row (romacs-agent-table--rows))
    (dolist (harness (hash-table-keys romacs-agent--driver-table))
      (let ((cell (assq harness (cddr row))))
        (ert-info ((format "%s / %s" harness (car row)))
          (should (and (cadr cell) (or (not (stringp (cadr cell))) (not (string-blank-p (cadr cell))))))
          (unless (and (stringp (cadr cell)) (null (cddr cell)))
            (romacs-agent-table--cell harness (car row) (cadr row) cell)))))))
