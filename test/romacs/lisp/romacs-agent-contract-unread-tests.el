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
(require 'romacs-agent-handoff)

(defmacro romacs-agent-unread--fixture (&rest body)
  (declare (indent 0))
  `(let* ((dir (make-temp-file "unread" t))
          (process-environment (copy-sequence process-environment))
          (id "01010101-1010-1010-1010-101010101010")
          (claude (expand-file-name (concat "projects/sample/" id ".jsonl") dir))
          (codex (expand-file-name (concat "sessions/2026/01/01/rollout-" id ".jsonl") dir))
          (romacs-agent--unread-seen (make-hash-table :test #'equal))
          (romacs-agent-history-page '(1 1 65536))
          (schedule (symbol-function 'run-at-time))
          (encode-issue (symbol-function 'romacs-agent-issues--line))
          romacs-agent-issues--pending romacs-agent-issues--seeded timers delays issues)
     (unwind-protect
         (cl-letf (((symbol-function 'run-at-time)
                    (lambda (time repeat fn &rest args)
                      (if (eq fn #'romacs-agent-issues--publish)
                          (progn (push time delays) (push fn timers))
                        (apply schedule time repeat fn args))))
                   ((symbol-function 'romacs-agent-history--places)
                    (lambda () (list (list dir 'claude "c" nil) (list dir 'codex "x" nil))))
                   ((symbol-function 'romacs-agent--state-root) (lambda () dir))
                   ((symbol-function 'romacs-agent-issues--line)
                    (lambda (&rest args) (push args issues) (apply encode-issue args))))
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
    ;; A plain sibling wins over a broken archive. A separate compressed
    ;; rollout contains a session header and one unknown ArchivedItem.
    (let ((file-name-handler-alist nil)
          (coding-system-for-write 'no-conversion)
          (archive (concat (string-replace id "02020202-2020-2020-2020-202020202020" codex) ".zst")))
      (setenv "XDG_CACHE_HOME" (expand-file-name "cache" dir))
      (make-empty-file (concat codex ".zst"))
      (write-region
       (base64-decode-string
        (concat
         "KLUv/QRYdQMAckYVGYC3Ovb9R8KJmNpGOJbFDGr67eE40JgCFgLE7jqvA/zBCssgKMbrC5dtpbwyws"
         "ukxo8Tuw4YGQ/LxeaYAzjGyMicIKNqBaKci5U+k9HYe39GvkPUSQgAQxlAc3fHDGgojw5rBQRA6VoN"
         "rgyDti2n"))
       nil archive nil 'silent)
      ;; An archived conversation remains auditable after leaving the board.
      (let ((folder (expand-file-name "archived_sessions/" dir)))
        (make-directory folder)
        (copy-file archive folder)
        (with-temp-file (expand-file-name "rollout-old.jsonl" folder)
          (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"ArchivedEvent\"}}\n"))))
    (dotimes (_ 2)
      (let ((handle (romacs--harness-log-open (list codex) 'codex)))
        (unwind-protect (romacs-agent-history-page 'codex handle)
          (romacs-agent-history-close handle)))
      (while timers (funcall (pop timers)))
      (should (= (cl-count "FutureItem" issues :key (lambda (ev) (plist-get (cddr ev) :reason)) :test #'equal) 1))
      (let ((rows (romacs-agent-history-audit)))
        (dolist (row '((claude "queued_command" 1) (claude "invalid" 1)
                       (codex "FutureItem" 1) (codex "ArchivedItem" 2) (codex "ArchivedEvent" 1)))
          (should (member row rows)))
        (dolist (name '("unreadable" "compressed"))
          (should-not (assoc name (mapcar #'cdr rows))))
        (should-not (string-match-p "SECRET\\|task_started\\|file-history-snapshot" (prin1-to-string rows)))))
    (should (= (cl-count "FutureItem" issues :key (lambda (ev) (plist-get (cddr ev) :reason)) :test #'equal) 1))
    (should-not (cl-some #'cadr issues))
    (should-not timers)
    (should-not (string-match-p "SECRET" (prin1-to-string issues)))))

(ert-deftest romacs-agent-contract-unread-registered-journal ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent--driver-table (copy-hash-table romacs-agent--driver-table))
          (romacs-agent--drivers romacs-agent--drivers)
          (romacs-agent--driver-generation romacs-agent--driver-generation))
      (romacs-agent-define-harness 'extra
        :decode (lambda (_direction object _context) (list (list :type 'unknown :raw object))))
      (make-directory (expand-file-name id dir))
      (with-temp-file (expand-file-name (concat id "/manifest.json") dir)
        (insert "{\"harness\":\"extra\"}"))
      (with-temp-file (expand-file-name (concat id "/journal.jsonl") dir)
        (insert "{\"out\":{\"type\":\"NewRecord\"}}\n"))
      (should (equal (romacs-agent-history-audit) '((extra "NewRecord" 1)))))))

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

(ert-deftest romacs-agent-contract-unread-cold-audit ()
  "A reader with only the final driver loaded still audits the first run."
  (romacs-agent-unread--fixture
    (setenv "XDG_STATE_HOME" dir)
    (let ((session (expand-file-name (concat "romacs/agents/" id) dir)))
      (make-directory session t)
      (with-temp-file (expand-file-name "manifest.json" session)
        (insert "{\"startHarness\":\"claude\",\"harness\":\"codex\"}"))
      (with-temp-file (expand-file-name "journal.jsonl" session)
        (insert "{\"out\":{\"type\":\"FutureRecord\"}}\n"
                "{\"note\":{\"type\":\"run\",\"harness\":\"codex\"}}\n"
                "{\"out\":{\"method\":\"future/event\",\"params\":{}}}\n")))
    (with-temp-buffer
      (should (zerop (call-process
                      (expand-file-name invocation-name invocation-directory) nil t nil "-Q" "--batch"
                      "-l" "romacs-agent-history-read" "-l" "romacs-agent-codex"
                      "--eval" "(let ((romacs-agent-providers nil))
                                  (prin1 (list (mapcar #'car romacs-agent--drivers)
                                               (romacs-agent-history-audit))))")))
      (pcase-let ((`(,before ,rows) (read (buffer-string))))
        (should (equal before '(codex)))
        (should (member '(claude "FutureRecord" 1) rows))
        (should (member '(codex "future/event" 1) rows))))))

(ert-deftest romacs-agent-contract-unread-missing-driver ()
  "An unregistered name is counted without disclosing it or borrowing a decoder."
  (romacs-agent-unread--fixture
    (make-directory (expand-file-name id dir))
    (with-temp-file (expand-file-name (concat id "/journal.jsonl") dir)
      (insert "{\"out\":{\"type\":\"Before\"}}\n"
              "{\"note\":{\"type\":\"run\",\"harness\":\"SECRET\"}}\n"
              "{\"out\":{\"type\":\"Foreign\"}}\n"
              "{\"note\":{\"type\":\"run\",\"harness\":\"codex\"}}\n"
              "{\"out\":{\"method\":\"future/event\",\"params\":{}}}\n"))
    (dolist (start '("SECRET" "claude"))
      (with-temp-file (expand-file-name (concat id "/manifest.json") dir)
        (insert "{\"startHarness\":\"" start "\",\"harness\":\"codex\"}"))
      (let ((rows (romacs-agent-history-audit)))
        (should (member (list 'unknown "harness" (if (equal start "claude") 1 2)) rows))
        (should (member '(codex "future/event" 1) rows))
        (should-not (string-match-p "SECRET\\|Foreign" (prin1-to-string rows)))))))

(ert-deftest romacs-agent-contract-unread-mixed-journal ()
  (romacs-agent-unread--fixture
    (make-directory (expand-file-name id dir))
    (with-temp-file (expand-file-name (concat id "/journal.jsonl") dir)
      ;; Older sessions can predate the first run note.
      (insert "{\"out\":{\"type\":\"FutureRecord\"}}\n"
              "{\"note\":{\"type\":\"run\",\"harness\":\"agy\"}}\n"
              "{\"in\":{\"method\":\"session/prompt\"}}\n"
              "{\"out\":{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"FutureUpdate\"}}}}\n"
              "{\"note\":{\"type\":\"run\",\"harness\":\"codex\"}}\n"
              "{\"in\":{\"method\":\"turn/start\"}}\n"
              "{\"out\":{\"method\":\"future/event\",\"params\":{}}}\n"
              "unfinished"))
    (dolist (last '("codex" "agy"))
      (with-temp-file (expand-file-name (concat id "/manifest.json") dir)
        (insert "{\"startHarness\":\"claude\",\"harness\":\"" last "\"}"))
      (dolist (romacs-agent-history-page '((1 1 65536) (40 65536 65536)))
        (let ((rows (romacs-agent-history-audit)))
          (should (member '(claude "FutureRecord" 1) rows))
          (should (member '(agy "FutureUpdate" 1) rows))
          (should (member '(codex "future/event" 1) rows))
          (should (member '(codex "writing" 1) rows))
          (should (= (length rows) 4)))))
    (should-not (or timers issues))))

(ert-deftest romacs-agent-contract-unread-restart ()
  (romacs-agent-unread--fixture
    (romacs-agent-issues-record 'unread nil :harness 'claude :reason "Future")
    (let ((file (romacs-agent-issues--file)))
      (rename-file file (concat file ".1")))
    (romacs-agent-issues-record 'unread nil :harness 'codex :reason "future/event")
    (let ((reads 0) (read-issues (symbol-function 'romacs-agent-issues-read)))
      (cl-letf (((symbol-function 'romacs-agent-issues-read)
                 (lambda (&rest args)
                   (cl-incf reads)
                   ;; Another turn enters during the read.
                   (romacs-agent--unread 'agy "Future")
                   (apply read-issues args))))
        (romacs-agent--unread 'claude "Future")
        (should (zerop reads))
        (while timers (funcall (pop timers)))
        (romacs-agent--unread 'codex "future/event" nil t)
        (romacs-agent--unread 'claude "Next")
        (while timers (funcall (pop timers)))
        (should (= reads 1))))
    (let ((keys (cl-loop for row in (romacs-agent-issues-read nil "unread")
                         for fields = (gethash "details" row)
                         collect (list (gethash "harness" fields) (gethash "reason" fields)))))
      (should (equal keys '(("claude" "Future") ("codex" "future/event")
                            ("agy" "Future") ("claude" "Next")))))))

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

(ert-deftest romacs-agent-contract-unread-bounded-with-missing-driver ()
  (romacs-agent-unread--fixture
    (make-directory (expand-file-name id dir))
    (with-temp-file (expand-file-name (concat id "/manifest.json") dir)
      (insert "{\"harness\":\"SECRET\"}"))
    (with-temp-file (expand-file-name (concat id "/journal.jsonl") dir)
      (insert "unfinished"))
    (cl-letf (((symbol-function 'romacs-agent-history--walk)
               (lambda (&rest _) (romacs-agent-unread--many-names))))
      (let ((rows (romacs-agent-history-audit)))
        (should (assq 'unknown rows))
        (should (<= (length rows) 200))))))

(ert-deftest romacs-agent-contract-unread-bounded-with-extra-driver ()
  (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
        (romacs-agent--driver-table (copy-hash-table romacs-agent--driver-table))
        (romacs-agent--drivers romacs-agent--drivers)
        (romacs-agent--driver-generation romacs-agent--driver-generation))
    (romacs-agent-define-harness 'extra :lifetime 'per-turn)
    (romacs-agent-unread--many-names)
    (romacs-agent--unread 'extra "another")
    (romacs-agent--unread 'extra nil)
    (should (<= (hash-table-count romacs-agent--audit-counts) 200))))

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

(defconst romacs-agent-unread--values '("null" "false" "true" "42" "1.5" "\"scalar\"" "{}" "[]"))

(defun romacs-agent-unread--records (formats)
  (cl-loop for format in formats append
           (mapcar (lambda (value) (format format value)) romacs-agent-unread--values)))

(defun romacs-agent-unread--open (harness path)
  (let* ((item (list :path path :harness harness))
         (events (car (romacs-agent-history-events harness item)))
         (handoff (romacs-agent-handoff-items events))
         (buffer (save-window-excursion (romacs-agent-history-open item))))
    (unwind-protect
        (with-current-buffer buffer
          (dolist (text '("Before" "After"))
            (should (string-search text (buffer-string)))
            (should (cl-find-if (lambda (ev) (string-search text (plist-get ev :text))) handoff))))
      (kill-buffer buffer))))

(ert-deftest romacs-agent-contract-unread-neighbours ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent-history-page '(1000 65536 65536)) lines)
      (dolist (value romacs-agent-unread--values)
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
      (let ((rows (romacs-agent-history-audit)))
        (should (member '(claude "AfterBlock" 1) rows))
        (should (member '(claude "assistant" 15) rows)))
      (romacs-agent-unread--open 'claude claude)
      (setq issues nil romacs-agent--unread-seen (make-hash-table :test #'equal))
      (dolist (line (cons "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"LiveBlock\"}]}}" lines))
        (funcall (plist-get (romacs-agent--driver-of 'claude) :decode) 'out (romacs-agent-transcript-parse line) nil))
      (should (gethash '(claude "LiveBlock") romacs-agent--unread-seen)))))

(ert-deftest romacs-agent-contract-unread-nested-claude ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent-history-page '(1000 65536 65536)))
      (with-temp-file claude
        (insert "{\"type\":\"user\",\"message\":{\"content\":\"Before\"}}\n")
        (dolist (block (romacs-agent-unread--records
                        '("{\"type\":\"text\",\"text\":%s}"
                          "{\"type\":\"thinking\",\"thinking\":%s}"
                          "{\"type\":\"tool_use\",\"name\":%s,\"id\":\"c\",\"input\":{}}"
                          "{\"type\":\"tool_use\",\"name\":\"Read\",\"id\":%s,\"input\":{}}"
                          "{\"type\":\"tool_use\",\"name\":\"Read\",\"id\":\"c\",\"input\":%s}")))
          (insert "{\"type\":\"assistant\",\"message\":{\"content\":[" block "]}}\n"))
        (dolist (block (romacs-agent-unread--records
                        '("{\"type\":\"text\",\"text\":%s},{\"type\":\"tool_result\",\"tool_use_id\":\"c\"}"
                          "{\"type\":\"tool_result\",\"tool_use_id\":%s,\"content\":\"result\"}"
                          "{\"type\":\"tool_result\",\"tool_use_id\":\"c\",\"content\":%s}")))
          (insert "{\"type\":\"user\",\"message\":{\"content\":[" block "]}}\n"))
        (insert "{\"type\":\"user\",\"message\":{\"content\":\"After\"}}\n"))
      (romacs-agent-unread--open 'claude claude)
      (cl-letf (((symbol-function 'romacs-agent--claude-message-events) (lambda (&rest _) (error "bad record"))))
        (romacs-agent-unread--open 'claude claude)
        (should (member '(claude "unreadable" 40) (romacs-agent-history-audit))))
      (let ((rows (romacs-agent-history-audit)))
        (should (member '(claude "text" 14) rows))
        (should (member '(claude "thinking" 7) rows))
        (should (member '(claude "tool_use" 21) rows))))))

(ert-deftest romacs-agent-contract-unread-nested-codex ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent-history-page '(1000 65536 65536)))
      (with-temp-file codex
        (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Before\"}}\n")
        (dolist (item (romacs-agent-unread--records
                       '("{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":%s}]}"
                         "{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":%s}]}"
                         "{\"type\":\"function_call\",\"name\":%s,\"call_id\":\"c\"}"
                         "{\"type\":\"function_call_output\",\"output\":{\"output\":%s},\"call_id\":\"c\"}")))
          (insert "{\"type\":\"response_item\",\"payload\":" item "}\n"))
        (dolist (item (romacs-agent-unread--records
                       '("{\"type\":\"UserMessage\",\"content\":[{\"type\":\"input_text\",\"text\":%s}]}"
                         "{\"type\":\"AgentMessage\",\"content\":[{\"type\":\"output_text\",\"text\":%s}]}"
                         "{\"type\":\"CommandExecution\",\"id\":\"d\",\"command\":%s}"
                         "{\"type\":\"McpToolCall\",\"id\":\"e\",\"result\":{\"message\":%s}}"
                         "{\"type\":\"FileChange\",\"id\":\"f\",\"changes\":%s}")))
          (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"item_completed\",\"item\":" item "}}\n"))
        (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"After\"}}\n"))
      (romacs-agent-unread--open 'codex codex)
      (should (member '(codex "function_call" 7) (romacs-agent-history-audit)))
      (cl-letf (((symbol-function 'romacs-agent-codex-history--response) (lambda (&rest _) (error "bad record"))))
        (romacs-agent-unread--open 'codex codex)
        (should (assoc "unreadable" (mapcar #'cdr (romacs-agent-history-audit))))))))

(ert-deftest romacs-agent-contract-unread-codex-stream-end ()
  (romacs-agent-unread--fixture
    (let* ((romacs-agent--audit-counts (make-hash-table :test #'equal))
           (decode (plist-get (romacs-agent--driver-of 'codex) :decode))
           (start (romacs-agent-transcript-parse
                   "{\"method\":\"item/agentMessage/delta\",\"params\":{\"itemId\":\"r\",\"delta\":\"Reply\"}}")))
      (dolist (wire (romacs-agent-unread--records
                     '("{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"agentMessage\",\"id\":\"r\",\"text\":%s}}}")))
        (let* ((begin (funcall decode 'out start nil))
               (end (funcall decode 'out (romacs-agent-transcript-parse wire) '(:shown t))))
          (should (= (cl-count 'message-end end :key (lambda (ev) (plist-get ev :type))) 1))
          (should (equal (plist-get (car (last end)) :message) "r"))
          (should (equal (romacs-agent-handoff-items (append begin end))
                         (if (string-search "scalar" wire) '((:role assistant :text "Reply\n"))
                           '((:role assistant :text "Reply")))))))
      (should (= (gethash '(codex "text") romacs-agent--audit-counts 0) 7)))))

(ert-deftest romacs-agent-contract-unread-codex-deltas ()
  (romacs-agent-unread--fixture
    (dolist (method '("item/agentMessage/delta" "item/commandExecution/outputDelta"))
      (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
        (dolist (value romacs-agent-unread--values)
          (funcall (plist-get (romacs-agent--driver-of 'codex) :decode) 'out
                   (romacs-agent-transcript-parse
                    (format "{\"method\":\"%s\",\"params\":{\"itemId\":\"m\",\"delta\":%s}}" method value)) nil))
        (should (= (gethash '(codex "delta") romacs-agent--audit-counts 0) 7))))))

(ert-deftest romacs-agent-contract-unread-nested-streams ()
  (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
    (pcase-dolist
        (`(,harness . ,formats)
         '((claude "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"delta\":{\"type\":\"text_delta\",\"text\":%s}}}"
                   "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"delta\":{\"type\":\"thinking_delta\",\"thinking\":%s}}}")
           (codex "{\"method\":\"item/agentMessage/delta\",\"params\":{\"itemId\":\"r\",\"delta\":%s}}"
                  "{\"method\":\"item/commandExecution/outputDelta\",\"params\":{\"itemId\":\"c\",\"delta\":%s}}"
                  "{\"method\":\"item/mcpToolCall/progress\",\"params\":{\"itemId\":\"c\",\"message\":%s}}"
                  "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"agentMessage\",\"id\":\"r\",\"text\":%s}}}"
                  "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"reasoning\",\"id\":\"s\",\"summary\":%s}}}"
                  "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"plan\",\"id\":\"p\",\"text\":%s}}}")
           (agy "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"text\":%s}}}}"
                "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"text\":%s}}}}")))
      (dolist (line (romacs-agent-unread--records formats))
        (let ((events (funcall (plist-get (romacs-agent--driver-of harness) :decode)
                               'out (romacs-agent-transcript-parse line) nil)))
          (dolist (event events)
            (when (plist-member event :text) (should (stringp (plist-get event :text)))))
          (when (and (string-search "scalar" line) (not (string-search "summary" line)))
            (should (cl-some (lambda (ev) (string-search "scalar" (or (plist-get ev :text) ""))) events))))))
    (let* ((item (romacs-mcp--object "type" "reasoning" "id" "r" "summary" ["kept" 42]))
           (message (romacs-mcp--object "method" "item/completed" "params" (romacs-mcp--object "item" item)))
           (events (funcall (plist-get (romacs-agent--driver-of 'codex) :decode) 'out message nil)))
      (should (equal (plist-get (car events) :text) "kept")))
    (should (= (gethash '(codex "summary") romacs-agent--audit-counts 0) 8))))

(ert-deftest romacs-agent-contract-unread-nested-agy ()
  (romacs-agent-unread--fixture
    (make-directory (expand-file-name id dir))
    (with-temp-file (expand-file-name (concat id "/manifest.json") dir)
      (insert "{\"harness\":\"agy\"}"))
    (with-temp-file (expand-file-name (concat id "/journal.jsonl") dir)
      (dolist (item (append '("{\"sessionUpdate\":\"Before\"}")
                            (romacs-agent-unread--records
                             '("{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":%s}}"
                               "{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":%s}}"
                               "{\"sessionUpdate\":\"plan\",\"entries\":[{\"content\":%s}]}"
                               "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"c\",\"status\":\"completed\",\"content\":[{\"text\":%s}]}"))
                            '("{\"sessionUpdate\":\"After\"}")))
        (insert "{\"out\":{\"method\":\"session/update\",\"params\":{\"update\":" item "}}}\n")))
    (let ((rows (romacs-agent-history-audit)))
      (should (member '(agy "Before" 1) rows))
      (should (member '(agy "After" 1) rows))
      (should (member '(agy "text" 21) rows))
      (should-not (assoc "unreadable" (mapcar #'cdr rows))))
    (cl-letf (((symbol-function 'romacs-agent--agy-message-chunk) (lambda (&rest _) (error "bad record"))))
      (let ((rows (romacs-agent-history-audit)))
        (should (member '(agy "unreadable" 8) rows))
        (should (member '(agy "After" 1) rows))))))

(ert-deftest romacs-agent-contract-unread-defer ()
  (romacs-agent-unread--fixture
    (let ((line (romacs-agent-transcript-parse "{\"type\":\"assistant\",\"message\":{\"content\":[{\"type\":\"NewBlock\"}]}}"))
          (write (symbol-function 'write-region)))
      (dotimes (_ 2)
        (funcall (plist-get (romacs-agent--driver-of 'claude) :decode) 'out line nil)
        (romacs-agent-reply-text 'codex "::new-directive{}"))
      (should-not (file-exists-p (romacs-agent-issues--file)))
      (should (= (length timers) 1))
      (cl-letf (((symbol-function 'write-region)
                 (lambda (&rest args)
                   (should inhibit-quit)
                   ;; Another turn rediscovers one name and finds a new one.
                   (romacs-agent--unread 'claude "NewBlock")
                   (romacs-agent--unread 'agy "Next")
                   (apply write args))))
        (funcall (pop timers))
        (should (= (length issues) 2))
        (funcall (pop timers))
        (should-not timers)
        (should (equal (sort (mapcar (lambda (ev) (plist-get (cddr ev) :reason)) issues) #'string<)
                       '("NewBlock" "Next" "new-directive")))))))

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

(ert-deftest romacs-agent-contract-unread-one-append ()
  (romacs-agent-unread--fixture
    (let ((write (symbol-function 'write-region)) (writes 0))
      (write-region "{\"kind\":\"unread\"" nil (romacs-agent-issues--file) nil 'silent)
      (cl-letf (((symbol-function 'write-region)
                 (lambda (&rest args) (cl-incf writes) (apply write args))))
        (dotimes (i 190) (romacs-agent--unread 'claude (format "kind%d" i)))
        (funcall (pop timers))
        (should (= writes 1))
        (should (= 190 (length (romacs-agent-issues-read nil "unread"))))))))

(ert-deftest romacs-agent-contract-unread-failed-append ()
  (romacs-agent-unread--fixture
    (romacs-agent--unread 'agy "Next")
    (cl-letf (((symbol-function 'write-region) (lambda (&rest _) (error "Full disk"))))
      (funcall (pop timers)))
    (romacs-agent--unread 'agy "Next")
    (while timers (funcall (pop timers)))
    (should (= 1 (length (romacs-agent-issues-read nil "unread"))))))

(ert-deftest romacs-agent-contract-unread-full-disk ()
  (romacs-agent-unread--fixture
    (let ((reads 0) (writes 0))
      (cl-letf (((symbol-function 'romacs-agent-issues-read)
                 (lambda (&rest _) (cl-incf reads) nil))
                ((symbol-function 'write-region)
                 (lambda (&rest _)
                   (cl-incf writes)
                   ;; Another turn sees a different name during the failed append.
                   (romacs-agent--unread 'agy "Next")
                   (error "Full disk"))))
        (romacs-agent--unread 'claude "New")
        (funcall (pop timers))
        (dotimes (_ 50)
          (romacs-agent--unread 'claude "New")
          (when (and timers (zerop (car delays))) (funcall (pop timers))))
        (should (= reads writes 1))
        (should (= (length timers) 1))
        (should (> (car delays) 0))
        (funcall (pop timers))
        (should (= (length timers) 1))
        (should (> (car delays) 0)))
      ;; A retry after recovery needs no further sighting.
      (funcall (pop timers))
      (should-not timers)
      (should (= 2 (length (romacs-agent-issues-read nil "unread")))))))

(ert-deftest romacs-agent-contract-unread-quit-reading ()
  (romacs-agent-unread--fixture
    (romacs-agent--unread 'codex "Next")
    (cl-letf (((symbol-function 'romacs-agent-issues-read) (lambda (&rest _) (signal 'quit nil))))
      (should (eq 'quit (condition-case nil (funcall (pop timers)) (quit 'quit)))))
    (romacs-agent--unread 'codex "Next")
    (romacs-agent--unread 'claude "New")
    (while timers (funcall (pop timers)))
    (should (= 2 (length issues)))))

(defun romacs-agent-unread--replay (harness lines)
  "Replay LINES of HARNESS exactly as a journal's outgoing records."
  (let* ((session (romacs-agent--make :id "replay" :harness harness))
         (copy (romacs-agent-replay-copy session nil harness))
         (seq 0) events
         (romacs-agent-event-functions (list (lambda (_ event) (push event events)))))
    (dolist (line lines)
      (romacs-agent-replay-record copy (romacs-mcp--object "seq" (cl-incf seq) "out"
                                                          (romacs-agent-transcript-parse line))))
    (nreverse events)))

(ert-deftest romacs-agent-contract-unread-claude-stream-end ()
  (romacs-agent-unread--fixture
    (dolist (content '("[{\"type\":\"text\",\"text\":null}]" "[{\"type\":\"text\"}]" "null"))
      (let* ((start "{\"type\":\"stream_event\",\"event\":{\"type\":\"message_start\",\"message\":{\"id\":\"%s\"}}}")
             (delta "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"delta\":{\"type\":\"text_delta\",\"text\":\"%s\"}}}")
             (end "{\"type\":\"assistant\",\"message\":{\"id\":\"%s\",\"content\":%s}}")
             (events (romacs-agent-unread--replay
                      'claude (list (format start "m1") (format delta "First") (format end "m1" content)
                                    (format start "m2") (format delta "Second")
                                    (format end "m2" "[{\"type\":\"text\",\"text\":\"Second\"}]")))))
        (should (equal (mapcar (lambda (ev) (plist-get ev :text)) (romacs-agent-handoff-items events))
                       '("First" "Second")))))))

(ert-deftest romacs-agent-contract-unread-broken-journal ()
  (pcase-dolist
      (`(,harness ,reply . ,bad)
       '((claude "{\"type\":\"assistant\",\"message\":{\"id\":\"%s\",\"content\":[{\"type\":\"text\",\"text\":\"%s\"}]}}"
                 "{\"type\":\"assistant\",\"message\":null}")
         (codex "{\"method\":\"item/completed\",\"params\":{\"item\":{\"id\":\"%s\",\"type\":\"agentMessage\",\"text\":\"%s\"}}}"
                "{\"method\":\"item/completed\",\"params\":null}"
                "{\"method\":\"item/completed\",\"params\":{\"item\":null}}")))
    (let* ((romacs-agent--audit-counts (make-hash-table :test #'equal))
           (events (romacs-agent-unread--replay
                    harness (append (list (format reply "m1" "Before")) bad (list (format reply "m2" "After"))))))
      (should (equal (mapcar (lambda (ev) (plist-get ev :text)) (romacs-agent-handoff-items events))
                     (if (eq harness 'codex) '("Before\n" "After\n") '("Before" "After"))))
      (should (= (gethash (list harness "unreadable") romacs-agent--audit-counts 0) (length bad))))))

(ert-deftest romacs-agent-contract-unread-live-error ()
  (let* ((session (romacs-agent--make :id "live" :harness 'claude :caught-up t))
         (romacs-agent--sessions (make-hash-table :test #'equal)))
    (puthash "live" session romacs-agent--sessions)
    ;; An event hook in another session's catch-up can admit live output.
    (dolist (replaying (list nil (romacs-agent--make :id "other" :harness 'claude)))
      (let ((romacs-agent--journal-replay replaying)
            (record (romacs-agent-transcript-parse "{\"type\":\"assistant\",\"message\":null}")))
        (should-error (romacs-agent--decode-driver-record session 'out record))))))

(ert-deftest romacs-agent-contract-unread-caught-up-journal ()
  (romacs-agent-unread--fixture
    (let* ((session (romacs-agent--make :id id :dir dir :harness 'claude :caught-up t))
           (romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-agent--audit-counts (make-hash-table :test #'equal))
           events
           (romacs-agent-event-functions (list (lambda (_ event) (push event events)))))
      (puthash id session romacs-agent--sessions)
      (with-temp-file (expand-file-name "journal.jsonl" dir)
        (insert "{\"seq\":1,\"out\":{\"type\":\"assistant\",\"message\":{\"id\":\"a\",\"content\":[{\"type\":\"text\",\"text\":\"Before\"}]}}}\n"
                "{\"seq\":2,\"out\":{\"type\":\"assistant\",\"message\":null}}\n"
                "{\"seq\":3,\"out\":{\"type\":\"assistant\",\"message\":{\"id\":\"b\",\"content\":[{\"type\":\"text\",\"text\":\"After\"}]}}}\n"))
      (romacs-agent--fold-unseen session)
      (should (equal (mapcar (lambda (ev) (plist-get ev :text)) (romacs-agent-handoff-items (nreverse events)))
                     '("Before" "After")))
      (should (= 1 (gethash '(claude "unreadable") romacs-agent--audit-counts 0))))))

(ert-deftest romacs-agent-contract-unread-blank-error ()
  (dolist (wire '("{\"id\":\"turn/start:1\",\"error\":\"\"}" "{\"id\":\"turn/start:1\",\"error\":\"  \"}"))
    (let ((event (car (romacs-agent-unread--replay 'codex (list wire)))))
      (should (eq (plist-get event :type) 'done))
      (should (plist-get event :error))
      (should (equal (plist-get event :reason) "error")))))

(ert-deftest romacs-agent-contract-unread-blank-error-in-completed-turn ()
  (let* ((wire "{\"method\":\"turn/completed\",\"params\":{\"turn\":{\"id\":\"a\",\"status\":\"completed\",\"error\":\"  \"}}}")
         (events (romacs-agent-unread--replay 'codex (list wire)))
         (done (seq-find (lambda (ev) (eq (plist-get ev :type) 'done)) events)))
    (should done)
    (should-not (plist-get done :error))
    (should-not (plist-get done :reason))))

(ert-deftest romacs-agent-contract-unread-blank-error-in-history ()
  (let* ((records (mapcar #'romacs-agent-transcript-parse
                          '("{\"timestamp\":\"2026-01-02T00:00:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Hello\"}}"
                            "{\"timestamp\":\"2026-01-02T00:00:00Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"task_complete\",\"error\":\"\"}}")))
         (done (car (last (romacs-agent-codex-history--events records)))))
    (should (eq (plist-get done :type) 'done))
    (should-not (plist-get done :error))
    (should-not (plist-get done :reason))))

(ert-deftest romacs-agent-contract-unread-tool-names ()
  (dolist (item '("{\"id\":\"a\",\"type\":42}" "{\"id\":\"a\",\"type\":\"dynamicToolCall\",\"tool\":42}"))
    (let* ((romacs-agent--audit-counts (make-hash-table :test #'equal))
           (events (romacs-agent-unread--replay
                    'codex (list (format "{\"method\":\"item/completed\",\"params\":{\"item\":%s}}" item)))))
      (romacs-agent-handoff-items events)
      (should (= (hash-table-count romacs-agent--audit-counts) 1)))))

(ert-deftest romacs-agent-contract-unread-malformed-fields ()
  (pcase-dolist
      (`(,harness ,field ,wire)
       '((claude "delta" "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"delta\":42}}")
         (claude "result" "{\"type\":\"result\",\"result\":42}")
         (codex "message" "{\"id\":\"turn/start:1\",\"error\":{\"message\":42}}")
         (codex "error" "{\"method\":\"error\",\"params\":{\"error\":42}}")
         (codex "plan" "{\"method\":\"turn/plan/updated\",\"params\":{\"plan\":42}}")
         (agy "entries" "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"plan\",\"entries\":42}}}")
         (codex "step" "{\"method\":\"turn/plan/updated\",\"params\":{\"plan\":[{\"step\":42}]}}")
         (codex "agentsStates" "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"collabAgentToolCall\",\"id\":\"a\",\"tool\":\"wait\",\"agentsStates\":42}}}")
         (codex "kind" "{\"method\":\"item/completed\",\"params\":{\"item\":{\"type\":\"subAgentActivity\",\"id\":\"a\",\"kind\":42}}}")
         (codex "message" "{\"method\":\"warning\",\"params\":{\"message\":42}}")
         (codex "message" "{\"method\":\"error\",\"params\":{\"error\":{\"message\":42}}}")
         (codex "message" "{\"type\":\"error\",\"message\":42}")
         (agy "content" "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":42}}}")
         (agy "content" "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"plan\",\"entries\":[{\"content\":42}]}}}")
         (agy "toolCallId" "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"tool_call\",\"toolCallId\":42}}}")))
    (ert-info (wire)
      (let* ((romacs-agent--audit-counts (make-hash-table :test #'equal))
             (events (romacs-agent-unread--replay harness (list wire))))
        (romacs-agent-handoff-items events)
        (should (= (gethash (list harness field) romacs-agent--audit-counts 0) 1)))))
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "{\"type\":\"response_item\",\"payload\":{\"type\":\"reasoning\",\"summary\":42}}\n"))
    (should (member '(codex "summary" 1) (romacs-agent-history-audit)))))

(provide 'romacs-agent-contract-unread-tests)
;;; romacs-agent-contract-unread-tests.el ends here
