;;; romacs-agent-contract-reader-tests.el --- Authorship across readers -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-contract-markup-tests)
  (require 'romacs-agent-contract-replies-tests)
  (require 'romacs-agent-contract-verdict-tests)
  (require 'romacs-agent-delegate-tests)
  (require 'romacs-agent-watch-tests))
(require 'romacs-agent-service)
(require 'romacs-agent-remote)

(defun romacs-agent-reader-tests--history (from now reader)
  "Read FROM's log with READER after switching to NOW."
  (let ((file (make-temp-file "reader" nil ".jsonl")))
    (unwind-protect
        (romacs-agent-log-tests--with
          (setf (romacs-agent-harness session) now)
          (romacs-agent-markup-tests--write-log file from)
          (let* ((run (list :kind 'paged :harness from :paths (list file)))
                 (ops (list :bounded #'romacs-agent-service--bounded :unit-budget 100000
                            :adapter #'romacs-agent-service--adapter)))
            (pcase reader
              ('handoff
               (setf (romacs-agent-imported session)
                     (list :harness from :path file :size (file-attribute-size (file-attributes file))))
               (mapconcat (lambda (item) (plist-get item :text))
                          (romacs-agent-handoff-items (romacs-agent-handoff-thread session nil)) "\n"))
              ('task
               (mapconcat (lambda (item) (plist-get item :text))
                          (romacs-agent-task-read-items (car (romacs-agent-task-read--plan-events (list run))) "messages") "\n"))
              (_
               (let* ((runs (romacs-agent-service-history--indexed-runs (list run)))
                      (page (romacs-agent-service-history--read-transcript ops session runs nil nil -1))
                      (reply (romacs-agent-service-history--reply nil ops session 0 0 (plist-get page :units) nil nil)))
                 (mapc (lambda (unit)
                         (when (eq reader 'legacy) (remhash "harness" unit))
                         (romacs-agent-remote--draw-unit session unit 'snapshot))
                       (gethash "units" reply))
                 (draw :type 'done)
                 (romacs-agent-log-test-page))))))
      (delete-file file))))

(defun romacs-agent-reader-tests--switch (reader)
  (pcase-dolist (`(,from ,now ,expected)
                 `((codex claude ,romacs-agent-markup-tests--link)
                   (claude codex ,romacs-agent-markup-tests--raw)
                   (codex agy ,romacs-agent-markup-tests--link)))
    (should (string-search (concat "new " expected) (romacs-agent-reader-tests--history from now reader)))))

(ert-deftest romacs-agent-reader-remote () (romacs-agent-reader-tests--switch 'remote))
(ert-deftest romacs-agent-reader-import () (romacs-agent-reader-tests--switch 'handoff))
(ert-deftest romacs-agent-reader-task () (romacs-agent-reader-tests--switch 'task))
(ert-deftest romacs-agent-reader-legacy ()
  (should (string-search romacs-agent-markup-tests--raw (romacs-agent-reader-tests--history 'claude 'codex 'legacy))))

(ert-deftest romacs-agent-reader-journal ()
  (let* ((turn (romacs-agent-verdict--turn))
         (session (romacs-agent--make :id "reader" :harness 'claude))
         (raw romacs-agent-markup-tests--raw)
         (o #'romacs-mcp--object))
    (puthash "delta" raw (map-nested-elt (nth 1 turn) '("out" "params")))
    (puthash "text" raw (map-nested-elt (nth 2 turn) '("out" "params" "item")))
    (setq turn (append (list (funcall o "seq" 0 "note" (funcall o "type" "run" "harness" "codex")))
                       turn
                       (list (funcall o "seq" 5 "note" (funcall o "type" "run" "harness" "claude"))
                             (funcall o "seq" 6 "out"
                                      (funcall o "type" "assistant" "parent_tool_use_id" :null
                                               "message" (funcall o "id" "a" "content"
                                                                  (vector (funcall o "type" "text" "text" raw)))))
                             (funcall o "seq" 7 "out" (funcall o "type" "result" "result" raw)))))
    (cl-loop for record in turn for seq from 1 do (puthash "seq" seq record))
    (let ((texts (lambda (item) (string-trim (plist-get item :text))))
          (want (list romacs-agent-markup-tests--link raw)))
      (should (equal want (mapcar texts (romacs-agent-handoff-conversation
                                         (romacs-agent-handoff--replay session (list :records turn))))))
      (should (equal want (mapcar texts (romacs-agent-task-read-items
                                         (romacs-agent-task-read--replayed session turn nil) "messages")))))))

(ert-deftest romacs-agent-reader-journal-unit ()
  (let* ((ops (list :bounded #'romacs-agent-service--bounded :unit-budget 100000 :adapter #'romacs-agent-service--adapter))
         (session (romacs-agent--make :id "reader" :harness 'claude))
         (copy (romacs-agent-replay-copy session nil 'codex))
         (state (list :ops ops :after 0 :bytes 0 :units nil :limit 100000))
         (romacs-agent-event-functions (list (romacs-agent-service-history--collector state))))
    (dolist (record (romacs-agent-verdict--turn)) (romacs-agent-replay-record copy record))
    (let ((reply (romacs-agent-service-history--reply nil ops session 4 0 (plist-get state :units) nil nil)))
      (should (equal "codex" (gethash "harness" (aref (gethash "units" reply) 0)))))))

(ert-deftest romacs-agent-reader-identity ()
  (let* ((events (list (list :type 'delta :harness 'codex :text romacs-agent-markup-tests--raw)
                       '(:type message-end :harness codex)
                       (list :type 'done :harness 'codex :text romacs-agent-markup-tests--link)))
         (want (make-list 2 romacs-agent-markup-tests--link))
         (text (lambda (item) (plist-get item :text))))
    (should (equal want (mapcar text (romacs-agent-handoff-items events))))
    (should (equal want (mapcar text (romacs-agent-task-read-items events "messages"))))
    (should (equal romacs-agent-markup-tests--raw
                   (funcall text (car (romacs-agent-task-read-items (list (car events)) "messages")))))))

(ert-deftest romacs-agent-reader-range ()
  (let ((raw "::code-comment{title=\"Check\" body=\"Why.\" file=\"/a.py\" start=10 end=12}"))
    (should (string-search "[a.py:10-12](/a.py#L10)" (romacs-agent-reply-text 'codex raw)))))

(ert-deftest romacs-agent-reader-adapter ()
  (let* ((dir (make-temp-file "reader" t))
         (load-path (cons dir load-path))
         (romacs-agent-service--adapters (make-hash-table :test #'eq)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "romacs-agent-codex.el" dir) (insert "driver"))
          (dolist (part '("history" "markup"))
            (let ((before (romacs-agent-service--adapter 'codex)))
              (with-temp-file (expand-file-name (concat "romacs-agent-codex-" part ".el") dir) (insert part))
              (clrhash romacs-agent-service--adapters)
              (should-not (equal before (romacs-agent-service--adapter 'codex))))))
      (delete-directory dir t))))

(defun romacs-agent-reader-tests--notice (kind &optional title)
  (romacs-agent-delegate-tests--family ((child nil))
    (let ((romacs-agent-tools--asked-parents (make-hash-table :test #'equal))
          (romacs-agent--recovering-ends (make-hash-table :test #'eq))
          (romacs-agent-approval-policy 'ask))
      (when title (setf (romacs-agent-title child) title))
      (pcase kind
        ('question
         (puthash "q1" t (romacs-agent-approvals child))
         (cl-letf (((symbol-function 'romacs-agent--live-p) (lambda (_) t)))
           (romacs-agent-tools--ask-parent child '(:type approval :request-id "q1" :questions (("Which?"))))))
        ('unsure (romacs-agent-tools--say-unsure child '(:type error :unsure t :text "Delivery uncertain")))
        ('missing (puthash child (list "Missing result") romacs-agent--recovering-ends)
                  (romacs-agent--tell-damage child)))
      (should (car delivered))
      (should (romacs-agent-item-notice (romacs-agent-item (car delivered))))
      (car delivered))))

(ert-deftest romacs-agent-reader-question () (romacs-agent-reader-tests--notice 'question))
(ert-deftest romacs-agent-reader-unsure () (romacs-agent-reader-tests--notice 'unsure))
(ert-deftest romacs-agent-reader-missing () (romacs-agent-reader-tests--notice 'missing))

(defun romacs-agent-reader-tests--scheduled ()
  (romacs-agent-watch-tests--with
    (setq caller "child")
    (let ((created (romacs-agent-watch-tests--schedule "create" "everySeconds" 1800 "prompt" "Read the queue")))
      (cl-letf (((symbol-function 'romacs-agent--open-p) (lambda (&rest _) t))
                ((symbol-function 'romacs-agent--open) #'ignore)
                ((symbol-function 'romacs-agent--write) (lambda (_ item &rest _) (push item told))))
        (romacs-agent-watch--run-due (gethash "nextAt" created))
        (should (car told))
        (should (romacs-agent-item-notice (car told)))
        (romacs-agent-item-text (car told))))))

(ert-deftest romacs-agent-reader-scheduled () (romacs-agent-reader-tests--scheduled))

(ert-deftest romacs-agent-reader-task-title ()
  (dolist (kind '(unsure missing question))
    (let* ((text (romacs-agent-reader-tests--notice kind))
           (notice (romacs-agent-item-notice (romacs-agent-item text))))
      (should (equal (plist-get notice :from) "child"))
      (when (eq kind 'unsure)
        (should (string-search "child" text))
        (should (string-search "00000001-0000-4000-8000-000000000000" text))))))

(defun romacs-agent-reader-tests--notices (harness)
  (let* ((question (romacs-agent-reader-tests--notice 'question))
         (requests (list "Read the report" (concat question "\nWhy was I asked this?")
                         (concat "Explain this example\n" (romacs-agent-reader-tests--scheduled))))
         (texts (append requests (list question (romacs-agent-reader-tests--notice 'unsure)
                                       (romacs-agent-reader-tests--notice 'missing)
                                       (romacs-agent-reader-tests--scheduled))))
         (objects (cl-loop for text in texts for plain = (substring-no-properties text)
                           collect (if (eq harness 'claude)
                                       (romacs-mcp--object "type" "user" "message" (romacs-mcp--object "content" plain))
                                     (romacs-mcp--object "type" "event_msg" "payload"
                                                         (romacs-mcp--object "type" "user_message" "message" plain)))))
         (events (if (eq harness 'claude) (romacs-agent-claude-history--events objects)
                   (romacs-agent-codex-history--events objects)))
         (handoff (romacs-agent-handoff-conversation events))
         (items (romacs-agent-task-read-items events "messages")))
    (should (equal (cl-loop for e in events when (eq (plist-get e :type) 'arrival)
                            collect (list (plist-get e :from) (plist-get e :state)))
                   '(("child" "asks") ("child" "uncertain") ("child" "missing result") ("Romacs" "scheduled"))))
    (should (equal (mapcar (lambda (item) (plist-get item :role)) handoff) '(user user user tool tool tool tool)))
    (should (equal (mapcar (lambda (item) (plist-get item :type)) items)
                   '("user" "user" "user" "message" "message" "message" "message")))
    (dolist (view (list handoff items))
      (should (equal (mapcar (lambda (item) (plist-get item :text)) view) texts)))))

(ert-deftest romacs-agent-reader-claude-notices () (romacs-agent-reader-tests--notices 'claude))
(ert-deftest romacs-agent-reader-codex-notices () (romacs-agent-reader-tests--notices 'codex))

(ert-deftest romacs-agent-reader-explicit-user ()
  (let ((text (romacs-agent-reader-tests--scheduled)))
    (dolist (row romacs-agent-verdict--rows)
      (romacs-agent-verdict--check row (romacs-agent-verdict--input row text 'user) nil))))

(ert-deftest romacs-agent-reader-pasted-notice ()
  (dolist (text (list (romacs-agent-reader-tests--scheduled)
                      (romacs-agent-reader-tests--notice 'unsure)
                      (romacs-agent-reader-tests--notice 'missing)))
    (let ((quote (concat (substring-no-properties text) "\nWhy did this happen?")))
      (dolist (events (list (romacs-agent-claude-history--events
                             (list (romacs-mcp--object "type" "user" "message" (romacs-mcp--object "content" quote))))
                            (romacs-agent-codex-history--events
                             (list (romacs-mcp--object "type" "event_msg" "payload"
                                                      (romacs-mcp--object "type" "user_message" "message" quote))))))
        (should (equal (romacs-agent-handoff-items events) (list (list :role 'user :text quote)))))))
  (should (equal (plist-get (car (romacs-agent-incoming-of (romacs-agent-reader-tests--scheduled))) :text)
                 "Read the queue")))

(ert-deftest romacs-agent-reader-title-on-one-line ()
  (pcase-dolist (`(,title ,want) '(("Build\n docs " "Build docs") (" \t\n " "task")))
    (let ((text (romacs-agent-reader-tests--notice 'question title)))
      (should (equal (plist-get (romacs-agent-item-notice (romacs-agent-item text)) :from) want))
      (should (equal (plist-get (car (romacs-agent-incoming-of text)) :from) want)))))

(defun romacs-agent-reader-tests--claude-error (live)
  (let* ((body "Looks fine.")
         (o #'romacs-mcp--object)
         (flag (if live "is_api_error_message" "isApiErrorMessage"))
         (line (funcall o "type" "assistant" flag t "message"
                        (funcall o "content" (vector (funcall o "type" "text" "text" body)))))
         (decode (lambda () (if live (romacs-agent--claude-decode-output line nil)
                              (romacs-agent-claude-history--events (list line)))))
         (events (append (funcall decode)
                         (and live (romacs-agent--claude-decode-output
                                    (funcall o "type" "result" "is_error" t "result" body) nil))))
         (activity (romacs-agent-task-read-items events "activity"))
         (brief (romacs-agent-handoff-items events)))
    (should (equal (plist-get (car events) :type) 'error))
    (should (string-search body (romacs-agent-verdict--chat 'claude events)))
    (should (equal (length brief) 1))
    (should (string-search (concat "Error: " body) (plist-get (car brief) :text)))
    (should-not (eq (plist-get (car brief) :role) 'assistant))
    (should-not (romacs-agent-task-read-items events "messages"))
    (should (equal (plist-get (car activity) :status) "failed"))
    (should (equal (plist-get (car activity) :text) body))
    (puthash flag :false line)
    (should (equal (romacs-agent-handoff-items (funcall decode)) (list (list :role 'assistant :text body))))))

(ert-deftest romacs-agent-reader-claude-live-error () (romacs-agent-reader-tests--claude-error t))
(ert-deftest romacs-agent-reader-claude-history-error () (romacs-agent-reader-tests--claude-error nil))

(defun romacs-agent-reader-tests--preview (wrapper)
  (let* ((o #'romacs-mcp--object)
         (summary (concat "Continuation\n\n" wrapper "Kept facts\n"))
         (line (funcall o "type" "user" "isCompactSummary" t "message" (funcall o "content" summary)))
         (live (funcall o "type" "user" "isSynthetic" t "message"
                        (funcall o "content" (vector (funcall o "type" "text" "text" summary)))))
         (history (car (romacs-agent-claude-history--events (list line))))
         (stream (car (romacs-agent--claude-user-events live nil t))))
    (dolist (event (list history stream (romacs-agent-wire-decode (romacs-agent-wire-event history))))
      (let ((chat (romacs-agent-verdict--chat 'claude (list event))))
        (should (string-search "Kept facts" chat))
        (should-not (string-search "system-reminder" chat))
        (should (equal (cdr (get-text-property (string-search "Kept facts" chat) 'romacs-agent-log-full chat)) summary))))
    (puthash "isCompactSummary" :false line)
    (should (equal (plist-get (car (romacs-agent-handoff-items (romacs-agent-claude-history--events (list line)))) :text)
                   summary))))

(ert-deftest romacs-agent-reader-claude-summary-preview ()
  (dolist (wrapper '("<system-reminder>\nContext metadata\n</system-reminder>\n"
                     "<system-reminder>First\nSecond</system-reminder>\n"))
    (romacs-agent-reader-tests--preview wrapper))
  (let* ((body "Facts\nExample\n<system-reminder>quoted</system-reminder>\nLast")
         (event (car (romacs-agent-claude-history--events
                      (list (romacs-mcp--object "type" "user" "isCompactSummary" t
                                               "message" (romacs-mcp--object "content" body)))))))
    (should (string-search "quoted" (romacs-agent-verdict--chat 'claude (list event))))))

(ert-deftest romacs-agent-reader-codex-compaction-live ()
  (let* ((item (romacs-mcp--object "type" "contextCompaction" "id" "a"))
         (events (append (romacs-agent--codex-item-events nil item nil)
                         (romacs-agent--codex-item-events nil item t)
                         (romacs-agent--codex-notice nil "thread/compacted" (romacs-mcp--object)))))
    (should (equal (delq 'handshake (mapcar (lambda (ev) (plist-get ev :type)) events)) '(compacted)))
    (let* ((chat (romacs-agent-verdict--chat 'codex events))
           (row (string-search "context compacted" chat)))
      (should row)
      (should-not (get-text-property row 'romacs-agent-log-full chat)))))

(ert-deftest romacs-agent-reader-codex-compaction-history ()
  (let* ((file (make-temp-file "compact"))
         (raw (romacs-agent-replies--line "compacted" "message" "summary"))
         (typed (lambda (id) (romacs-agent-replies--line
                              "event_msg" "type" "item_completed" "item"
                              (romacs-mcp--object "type" "ContextCompaction" "id" id))))
         (one (funcall typed "a"))
         (two (funcall typed "b")))
    (unwind-protect
        (progn
          (with-temp-file file (insert raw one two raw))
          (dolist (direction '(up down))
            (should (equal (car (romacs-agent-replies--pages (list file) direction 1))
                           (list (list 'compacted nil (cons 0 (length raw)))
                                 (list 'compacted nil (cons 0 (+ (length raw) (length one)))))))))
      (delete-file file))))

(ert-deftest romacs-agent-reader-codex-memory ()
  (let* ((block (concat "<oai-mem-citation>\n<citation_entries>\nMEMORY.md:1-3|note=[why]\n</citation_entries>\n"
                        "<rollout_ids>\n123\n</rollout_ids>\n</oai-mem-citation>"))
         (raw (concat "Answer\n\n" block))
         (events (mapcar (lambda (ev) (romacs-agent-reply-author 'codex ev))
                         (romacs-agent-codex-history--events
                          (list (romacs-agent-transcript-parse (romacs-agent-replies--raw "inherited" raw))))))
         (delta (car events)))
    (dolist (literal (list (concat "> " block) (concat "    " block) (concat "~~~\n" block)
                           (concat "Example: " block) (substring raw 0 -1) (concat raw "\nAfter")
                           (concat "Answer\n<oai-mem-citation>\n<citation_entries>\n</oai-mem-citation>")))
      (should (equal literal (romacs-agent-reply-text 'codex literal))))
    (should (equal raw (romacs-agent-reply-text 'claude raw)))
    (should (equal "Answer" (string-trim (romacs-agent-reply-text 'codex raw))))
    (let ((spaced (string-replace "<rollout_ids>" "\n<rollout_ids>" raw)))
      (should (equal "Answer" (string-trim (romacs-agent-reply-text 'codex spaced)))))
    (let ((chat (romacs-agent-verdict--chat 'codex events)))
      (should (string-search "Answer" chat))
      (should-not (string-search "MEMORY.md" chat)))
    (dolist (items (list (romacs-agent-handoff-items events) (romacs-agent-task-read-items events "messages")))
      (should (equal "Answer" (string-trim (plist-get (car items) :text)))))
    (should (equal (plist-get delta :text) (concat raw "\n")))))

(ert-deftest romacs-agent-reader-live-failed-done ()
  (let* ((o #'romacs-mcp--object)
         (err (funcall o "message" "Refused"))
         (rpc (funcall o "id" "turn/start:4" "error" err))
         (exec (funcall o "type" "turn.failed" "error" err))
         (result (funcall o "type" "result" "is_error" t "result" "partial" "errors" ["Refused"])))
    (dolist (events (list (romacs-agent--codex-decode 'out rpc nil)
                          (romacs-agent--codex-decode 'out exec nil)
                          (romacs-agent--claude-decode-output result nil)
                          (romacs-agent--agy-answer nil "session/prompt:1" (funcall o "error" err))
                          '((:type done :error t :text "Refused"))))
      (should (equal (romacs-agent-handoff-items events) '((:role tool :text "Error: Refused")))))))

(ert-deftest romacs-agent-reader-history-failed-done ()
  (let* ((o #'romacs-mcp--object)
         (event (lambda (payload) (funcall o "type" "event_msg" "timestamp" "2026-12-24T09:00:00Z" "payload" payload)))
         (events (romacs-agent-codex-history--events
                  (list (funcall event (funcall o "type" "user_message" "message" "Read"))
                        (funcall event (funcall o "type" "task_complete" "error" (funcall o "message" "Closed")))))))
    (should (equal (romacs-agent-handoff-items events)
                   '((:role user :text "Read") (:role tool :text "Error: Closed"))))))

(ert-deftest romacs-agent-reader-failure-after-delta ()
  (let* ((o #'romacs-mcp--object)
         (delta (romacs-agent--codex-notified nil "item/agentMessage/delta" (funcall o "itemId" "m" "delta" "First")))
         (done (romacs-agent--codex-done (funcall o "status" "failed" "error" (funcall o "message" "Closed"))
                                         "First" nil)))
    (should (equal (romacs-agent-handoff-items (append delta (list done)))
                   '((:role assistant :text "First") (:role tool :text "Error: Closed"))))))

(ert-deftest romacs-agent-reader-failure-echo-is-turn-local ()
  (let* ((o #'romacs-mcp--object)
         (error-line (funcall o "type" "assistant" "isApiErrorMessage" t "message"
                              (funcall o "content" (vector (funcall o "type" "text" "text" "Retry")))))
         (error-events (romacs-agent--claude-decode-output error-line nil))
         (done (romacs-agent--claude-decode-output (funcall o "type" "result" "is_error" t "result" "Retry") nil))
         (failure '(:role tool :text "Error: Retry")))
    (should (equal (romacs-agent-handoff-items (append error-events done)) (list failure)))
    (should (equal (romacs-agent-handoff-items (append error-events done done)) (list failure failure)))
    (should (equal (romacs-agent-handoff-items (append error-events '((:type error :text "Other")) done))
                   (list failure '(:role tool :text "Error: Other"))))))

(defun romacs-agent-reader-tests--citation-only ()
  (let ((raw (concat "\n<oai-mem-citation>\n<citation_entries>\nMEMORY.md:1-3|note=[why]\n</citation_entries>\n"
                     "<rollout_ids>\n123\n</rollout_ids>\n</oai-mem-citation>")))
    (mapcar (lambda (ev) (romacs-agent-reply-author 'codex ev))
            (romacs-agent-codex-history--events
             (list (romacs-agent-transcript-parse (romacs-agent-replies--raw "citation" raw)))))))

(ert-deftest romacs-agent-reader-handoff-blank ()
  (should-not (romacs-agent-handoff-items (romacs-agent-reader-tests--citation-only))))

(ert-deftest romacs-agent-reader-task-blank ()
  (let ((events (romacs-agent-reader-tests--citation-only)))
    (should (equal "streaming" (plist-get (car (romacs-agent-task-read-items (list (car events)) "messages")) :status)))
    (dolist (view '("messages" "activity"))
      (should-not (romacs-agent-task-read-items events view)))))

(defun romacs-agent-reader-tests--steer (confirmed)
  (romacs-agent-codex-steer-tests--chat
    (let* ((events nil)
           (romacs-agent-event-functions (cons (lambda (_ event) (push event events)) romacs-agent-event-functions))
           (id (steer)))
      (notify "item/agentMessage/delta" "itemId" "m" "delta" "Answer")
      (notify "item/completed" "item" (romacs-mcp--object "type" "agentMessage" "id" "m" "text" "Answer"))
      (when confirmed
        (notify "item/started" "item" (romacs-mcp--object "type" "userMessage" "clientId" id))
        (notify "item/completed" "item" (romacs-mcp--object "type" "agentMessage" "id" "n" "text" "Answer")))
      (notify "turn/completed" "turn" (romacs-mcp--object "id" "t" "status" "completed"))
      (nreverse events))))

(ert-deftest romacs-agent-reader-steer-during-checkpoint ()
  (romacs-agent-codex-steer-tests--chat
    (romacs-agent--apply-driver-state session '(:checkpoint (:turn "t" :ack t :marker "resume" :continue "go on")))
    (steer)
    (notify "item/completed" "item" (romacs-mcp--object "type" "agentMessage" "id" "m" "text" "progress\nresume"))
    (notify "turn/completed" "turn" (romacs-mcp--object "id" "t" "status" "completed"))
    (should (equal (plist-get (romacs-agent-driver-state session) :checkpoint-ready) "resume"))
    (should (equal (plist-get (romacs-agent-driver-state session) :renew-continuation) "go on"))))

(ert-deftest romacs-agent-reader-steer-reply-identity ()
  (dolist (confirmed '(t nil))
    (let* ((events (romacs-agent-reader-tests--steer confirmed))
           (expected (append '("Answer" "Combine them") (and confirmed '("Answer")))))
      (should (equal (mapcar (lambda (items) (mapcar (lambda (item) (string-trim (plist-get item :text))) items))
                             (list (romacs-agent-handoff-items events) (romacs-agent-task-read-items events "messages")))
                     (list expected expected))))))

(provide 'romacs-agent-contract-reader-tests)
;;; romacs-agent-contract-reader-tests.el ends here
