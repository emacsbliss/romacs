;;; romacs-agent-contract-unread-tests.el --- Bounded history diagnostics -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent)
(require 'romacs-agent-claude)
(require 'romacs-agent-codex)
(require 'romacs-agent-agy)
(require 'romacs-agent-history)
(require 'romacs-agent-issues)

(defmacro romacs-agent-unread--fixture (&rest body)
  (declare (indent 0))
  `(let* ((dir (make-temp-file "unread" t))
          (id "01010101-1010-1010-1010-101010101010")
          (claude (expand-file-name (concat "projects/sample/" id ".jsonl") dir))
          (codex (expand-file-name (concat "sessions/2026/01/01/rollout-" id ".jsonl") dir))
          (romacs-agent--unread-seen (make-hash-table :test #'equal))
          (romacs-agent-history-page '(1 1 65536))
          (schedule (symbol-function 'run-at-time))
          romacs-agent-issues--pending timers issues)
     (unwind-protect
         (cl-letf (((symbol-function 'run-at-time)
                    (lambda (time repeat fn &rest args)
                      (if (eq fn #'romacs-agent-issues--publish) (push fn timers)
                        (apply schedule time repeat fn args))))
                   ((symbol-function 'romacs-agent-history--places)
                    (lambda () (list (list dir 'claude "c" nil) (list dir 'codex "x" nil))))
                   ((symbol-function 'romacs-agent--state-root) (lambda () dir))
                   ((symbol-function 'romacs-agent-issues-record) (lambda (&rest args) (push args issues))))
           (make-directory (file-name-directory claude) t)
           (make-directory (file-name-directory codex) t)
           ,@body)
       (delete-directory dir t))))

(ert-deftest romacs-agent-contract-unread-once ()
  (romacs-agent-unread--fixture
    (with-temp-file claude
      (insert "{\"type\":\"file-history-snapshot\"}\n"
              "{\"type\":\"attachment\",\"attachment\":{\"type\":\"queued_command\",\"text\":\"SECRET\"}}\n"
              "{\"type\":\"invalid.SECRET\"}\n"))
    (with-temp-file codex
      (insert "{\"type\":\"session_meta\",\"payload\":{\"id\":\"" id "\"}}\n"
              "{\"type\":\"response_item\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"id\":\"1\","
              "\"content\":[{\"type\":\"output_text\",\"text\":\"answer\"}]}}\n"
              "{\"type\":\"event_msg\",\"payload\":{\"type\":\"item_completed\",\"item\":{\"type\":\"FutureItem\"}}}\n"
              "{\"type\":\"event_msg\",\"payload\":{\"type\":\"task_started\"}}\n"))
    (let ((file-name-handler-alist nil)) (make-empty-file (concat codex ".zst")))
    (dotimes (_ 2)
      (let ((handle (romacs--harness-log-open (list codex) 'codex)))
        (unwind-protect (romacs-agent-history-page 'codex handle)
          (romacs-agent-history-close handle)))
      (while timers (funcall (pop timers)))
      (should (= (cl-count "FutureItem" issues :key (lambda (ev) (plist-get (cddr ev) :reason)) :test #'equal) 1))
      (let ((rows (romacs-agent-history-audit)))
        (dolist (row '((claude "queued_command" 1) (claude "invalid" 1)
                       (codex "FutureItem" 1) (codex "compressed" 1)))
          (should (member row rows)))
        (should-not (string-match-p "SECRET\\|task_started\\|file-history-snapshot" (prin1-to-string rows)))))
    (should (= (cl-count "FutureItem" issues :key (lambda (ev) (plist-get (cddr ev) :reason)) :test #'equal) 1))
    (should-not (cl-some #'cadr issues))
    (should-not timers)
    (should-not (string-match-p "SECRET" (prin1-to-string issues)))))

(ert-deftest romacs-agent-contract-unread-agy ()
  (romacs-agent-unread--fixture
    (make-directory (expand-file-name id dir))
    (with-temp-file (expand-file-name (concat id "/manifest.json") dir)
      (insert "{\"harness\":\"agy\"}"))
    (with-temp-file (expand-file-name (concat id "/journal.jsonl") dir)
      (insert "{\"out\":{\"method\":\"session/update\",\"params\":{\"update\":"
              "{\"sessionUpdate\":\"future_update\",\"body\":\"SECRET\"}}}}\n"))
    (should (equal (romacs-agent-history-audit) '((agy "future_update" 1))))
    (should-not (or timers issues))))

(ert-deftest romacs-agent-contract-unread-invalid ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (dolist (harness '(claude codex agy))
        (dolist (name (list "SECRET." "/SECRET" (make-string 65 ?a) nil "" id))
          (romacs-agent--unread harness name))
        (should (= (gethash (list harness "invalid") romacs-agent--audit-counts) 6)))
      (should-not (or timers issues)))))

(defun romacs-agent-unread--many-names ()
  (dotimes (i 250)
    (romacs-agent--unread 'claude (format "kind%d" i)))
  (dolist (harness '(claude codex agy))
    (romacs-agent--unread harness "another")
    (romacs-agent--unread harness nil)))

(ert-deftest romacs-agent-contract-unread-bounded-audit ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (romacs-agent-unread--many-names)
      (should (<= (hash-table-count romacs-agent--audit-counts) 200))
      (should (= (gethash '(claude "overflow") romacs-agent--audit-counts) 57))
      (should-not (or timers issues)))))

(ert-deftest romacs-agent-contract-unread-bounded-issues ()
  (romacs-agent-unread--fixture
    (romacs-agent-unread--many-names)
    (while timers (funcall (pop timers)))
    (should (<= (length issues) 200))
    (dolist (harness '(claude codex agy))
      (dolist (name '("invalid" "overflow"))
        (should (member (list 'unread nil :harness harness :reason name) issues))))))

(ert-deftest romacs-agent-contract-unread-page-evidence ()
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "malformed\n"
              "{\"type\":\"new_record\",\"body\":\"SECRET\"}\n"
              "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"hello\"}}\n"
              "{\"type\":\"response_item\",\"payload\":{\"type\":\"function_call\",\"call_id\":\"c\"}}\n"
              "unfinished"))
    (let ((rows (romacs-agent-history-audit)))
      (dolist (name '("torn" "writing" "unpaired" "new_record"))
        (should (member (list 'codex name 1) rows)))
      (should-not (string-match-p "SECRET" (prin1-to-string rows))))))

(ert-deftest romacs-agent-contract-unread-missing-input ()
  (romacs-agent-unread--fixture
    (with-temp-file claude
      (insert "{\"type\":\"user\",\"message\":{\"content\":\"<button>SECRET\"}}\n"))
    (should-not (member '(claude "user" 1) (romacs-agent-history-audit)))
    ;; Reproduce #28 at the adapter. The page knows the user record was there.
    (cl-letf (((symbol-function 'romacs-agent-claude-history--user) #'ignore))
      (should (member '(claude "user" 1) (romacs-agent-history-audit))))))

(ert-deftest romacs-agent-contract-unread-block ()
  (romacs-agent-unread--fixture
    (with-temp-file claude
      (insert "{\"type\":\"assistant\",\"message\":{\"content\":["
              "{\"type\":\"FutureBlock\",\"text\":\"SECRET\"},{\"type\":\"text\",\"text\":\"hi\"}]}}\n"))
    (should (member '(claude "FutureBlock" 1) (romacs-agent-history-audit)))))

(ert-deftest romacs-agent-contract-unread-directive ()
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "{\"type\":\"response_item\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\","
              "\"content\":[{\"type\":\"output_text\",\"text\":\"::future-widget{title=SECRET} ::empty-widget{} `::future-widget{title=SECRET}`\"}]}}\n"))
    (let ((rows (romacs-agent-history-audit)))
      (should (member '(codex "future-widget" 1) rows))
      (should (member '(codex "empty-widget" 1) rows)))
    (should-not timers)
    (should-not (string-match-p "SECRET" (prin1-to-string issues)))))

(ert-deftest romacs-agent-contract-unread-null ()
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"item_completed\","
              "\"item\":{\"type\":\"UserMessage\",\"content\":null}}}\n"))
    (should (member '(codex "UserMessage" 1) (romacs-agent-history-audit)))))

(ert-deftest romacs-agent-contract-unread-private ()
  (romacs-agent-unread--fixture
    (romacs-agent-codex-markup
     (concat "a :customer_acme{} b key:" id "{} a:hover{color=red} 3:4{} \\foo:bar{} "
             "key::word{} ::part/path{}"))
    (should-not (or timers issues))
    (romacs-agent-codex-markup (concat "::" id "{}"))
    (romacs-agent--unknown 'agy (list :type 'unknown :method (concat "session/" id)))
    (romacs-agent--unknown 'claude (list :type 'unknown :raw (romacs-mcp--object "type" "part/path")))
    (while timers (funcall (pop timers)))
    (should (equal (mapcar (lambda (ev) (plist-get (cddr ev) :reason)) issues) '("invalid" "invalid" "invalid")))))

(ert-deftest romacs-agent-contract-unread-tool ()
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"item_completed\","
              "\"item\":{\"type\":\"CommandExecution\",\"id\":\"tool\",\"command\":\"echo\"}}}\n"))
    (should-not (member '(codex "CommandExecution" 1) (romacs-agent-history-audit)))
    (cl-letf (((symbol-function 'romacs-agent-codex-history--tool) #'ignore))
      (should (member '(codex "CommandExecution" 1) (romacs-agent-history-audit))))
    (let ((romacs-agent-history-page '(50 65536 65536)))
      (write-region "{\"type\":\"response_item\",\"payload\":{\"type\":\"custom_tool_call\",\"call_id\":\"tool\",\"name\":\"exec\"}}\n"
                    nil codex t 'silent)
      (should-not (assoc "CommandExecution" (mapcar #'cdr (romacs-agent-history-audit)))))))

(ert-deftest romacs-agent-contract-unread-empty-reply ()
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "{\"type\":\"response_item\",\"payload\":{\"type\":\"message\",\"role\":\"assistant\",\"id\":\"r\",\"content\":[]}}\n"
              "{\"type\":\"event_msg\",\"payload\":{\"type\":\"item_completed\","
              "\"item\":{\"type\":\"AgentMessage\",\"id\":\"r\",\"content\":[]}}}\n"))
    (let ((rows (romacs-agent-history-audit)))
      (should (= 1 (cl-loop for (_ name count) in rows when (member name '("message" "AgentMessage")) sum count))))))

(ert-deftest romacs-agent-contract-unread-neighbours ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent-history-page '(1000 65536 65536)) lines)
      (dolist (value '("null" "false" "true" "42" "1.5" "\"scalar\"" "{}" "[]"))
        (dolist (format '("{\"type\":\"assistant\",\"message\":%s}"
                          "{\"type\":\"user\",\"message\":%s}"
                          "{\"type\":\"user\",\"isCompactSummary\":true,\"message\":%s}"
                          "{\"type\":\"user\",\"message\":{\"content\":%s}}"
                          "{\"type\":\"assistant\",\"message\":{\"content\":%s}}"
                          "{\"type\":\"user\",\"message\":{\"content\":[%s,{\"type\":\"tool_result\",\"tool_use_id\":\"t\"}]}}"
                          "{\"type\":\"assistant\",\"message\":{\"content\":[],\"usage\":{\"input_tokens\":%s}}}"
                          "{\"type\":\"assistant\",\"message\":{\"content\":[],\"usage\":{\"cache_read_input_tokens\":%s}}}"
                          "{\"type\":\"assistant\",\"message\":{\"content\":[],\"usage\":{\"cache_creation_input_tokens\":%s}}}"))
          (push (format format value) lines)))
      (with-temp-file claude
        (insert "{\"type\":\"user\",\"message\":{\"content\":\"Before\"}}\n")
        (dolist (line lines) (insert line "\n"))
        (insert "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"AfterBlock\"}]}}\n"
                "{\"type\":\"user\",\"message\":{\"content\":\"After\"}}\n"))
      (should (member '(claude "AfterBlock" 1) (romacs-agent-history-audit)))
      (let ((buffer (save-window-excursion (romacs-agent-history-open (list :path claude :harness 'claude)))))
        (unwind-protect
            (with-current-buffer buffer
              (should (string-search "Before" (buffer-string)))
              (should (string-search "After" (buffer-string))))
          (kill-buffer buffer)))
      (setq issues nil romacs-agent--unread-seen (make-hash-table :test #'equal))
      (dolist (line (cons "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"LiveBlock\"}]}}" lines))
        (funcall (plist-get (romacs-agent--driver-of 'claude) :decode) 'out (romacs-agent-transcript-parse line) nil))
      (should (gethash '(claude "LiveBlock") romacs-agent--unread-seen)))))

(ert-deftest romacs-agent-contract-unread-defer ()
  (let ((writer (symbol-function 'romacs-agent-issues-record)))
    (romacs-agent-unread--fixture
      (let ((line (romacs-agent-transcript-parse "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"NewBlock\"}]}}")))
        (cl-letf (((symbol-function 'romacs-agent-issues-record) writer))
          (dotimes (_ 2)
            (funcall (plist-get (romacs-agent--driver-of 'claude) :decode) 'out line nil)
            (romacs-agent-reply-text 'codex "::new-directive{}"))
          (should-not (file-exists-p (romacs-agent-issues--file))))
        (should (= (length timers) 1))
        (cl-letf (((symbol-function 'romacs-agent-issues-record)
                   (lambda (&rest args)
                     (should inhibit-quit)
                     (push args issues)
                     ;; Another turn rediscovers one name and finds a new one.
                     (romacs-agent--unread 'claude "NewBlock")
                     (romacs-agent--unread 'agy "Next"))))
          (funcall (pop timers))
          (should (= (length issues) 2))
          (funcall (pop timers))
          (should-not timers)
          (should (equal (sort (mapcar (lambda (ev) (plist-get (cddr ev) :reason)) issues) #'string<)
                         '("NewBlock" "Next" "new-directive"))))))))

(ert-deftest romacs-agent-contract-unread-live ()
  (romacs-agent-unread--fixture
    (let ((session (romacs-agent--make :id id :harness 'claude :state 'running :caught-up t)))
      (dotimes (_ 2)
        (run-hook-with-args 'romacs-agent-event-functions session
                            (list :type 'unknown :raw (romacs-mcp--object "type" "Future" "text" "SECRET"))))
      (while timers (funcall (pop timers)))
      (should (equal issues '((unread nil :harness claude :reason "Future")))))))

(ert-deftest romacs-agent-contract-unread-worker ()
  (romacs-agent-unread--fixture
    ;; As in renewal, replay a conversation with the issue hook loaded.
    (cl-letf (((symbol-function 'isolate-main-p) #'ignore))
      (romacs-agent-reply-text 'codex "::new-directive{}")
      (should-not timers)
      (should-not issues))
    (romacs-agent-reply-text 'codex "::new-directive{}")
    (while timers (funcall (pop timers)))
    (should (equal issues '((unread nil :harness codex :reason "new-directive"))))))

(provide 'romacs-agent-contract-unread-tests)
;;; romacs-agent-contract-unread-tests.el ends here
