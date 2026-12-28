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
          (romacs-agent-history-page '(1 1 65536)) issues)
     (unwind-protect
         (cl-letf (((symbol-function 'romacs-agent-history--places)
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
      (should (= (cl-count "FutureItem" issues :key (lambda (ev) (plist-get (cddr ev) :reason)) :test #'equal) 1))
      (let ((rows (romacs-agent-history-audit)))
        (dolist (row '((claude "queued_command" 1) (claude "invalid" 1)
                       (codex "FutureItem" 1) (codex "compressed" 1)))
          (should (member row rows)))
        (should-not (string-match-p "SECRET\\|task_started\\|file-history-snapshot" (prin1-to-string rows)))))
    (should (= (cl-count "FutureItem" issues :key (lambda (ev) (plist-get (cddr ev) :reason)) :test #'equal) 1))
    (should-not (cl-some #'cadr issues))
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
    (should-not (string-match-p "SECRET" (prin1-to-string issues)))))

(ert-deftest romacs-agent-contract-unread-bounded ()
  (romacs-agent-unread--fixture
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (dotimes (i 250)
        (romacs-agent--unread 'claude (format "kind%d" i)))
      (dolist (harness '(claude codex agy))
        (dolist (name (list "future" "SECRET." "/SECRET" (make-string 65 ?a) nil ""))
          (romacs-agent--unread harness name))
        (should (= (gethash (list harness "invalid") romacs-agent--audit-counts) 5))
        (should (> (gethash (list harness "overflow") romacs-agent--audit-counts) 0)))
      (should (<= (hash-table-count romacs-agent--audit-counts) 200))
      (should (<= (length issues) 200))
      (should-not (string-match-p "SECRET" (prin1-to-string issues))))))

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
    (should-not (string-match-p "SECRET" (prin1-to-string issues)))))

(ert-deftest romacs-agent-contract-unread-null ()
  (romacs-agent-unread--fixture
    (with-temp-file codex
      (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"item_completed\","
              "\"item\":{\"type\":\"UserMessage\",\"content\":null}}}\n"))
    (should (member '(codex "UserMessage" 1) (romacs-agent-history-audit)))))

(provide 'romacs-agent-contract-unread-tests)
;;; romacs-agent-contract-unread-tests.el ends here
