;;; romacs-agent-switched-history-tests.el --- The history of a session that switched harness -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'romacs-agent)
(require 'romacs-agent-claude)
(require 'romacs-agent-agy)
(require 'romacs-agent-log)
(require 'romacs-agent-service)
(require 'romacs-agent-test-ring)
(require 'romacs-agent-test-state)

(defun romacs-agent-switched-tests--agy-turn (seq n)
  "An agy turn N's journal lines from SEQ on: its prompt, reply and end."
  (cl-flet ((line (seq key &rest fields)
              (concat (json-serialize (romacs-mcp--object key (apply #'romacs-mcp--object fields) "seq" seq "t" 1.0)) "\n"))
            (text (words) (romacs-mcp--object "type" "text" "text" words)))
    (let ((id (format "session/prompt:%d" n)))
      (concat
       (line seq "in" "id" id "method" "session/prompt"
             "params" (romacs-mcp--object "prompt" (vector (text (format "agy prompt %d" n)))) "romacsRequest" n)
       (line (1+ seq) "out" "method" "session/update"
             "params" (romacs-mcp--object "update" (romacs-mcp--object "sessionUpdate" "agent_message_chunk"
                                                                       "content" (text (format "agy reply %d" n)))))
       (line (+ seq 2) "out" "id" id "result" (romacs-mcp--object "stopReason" "end_turn"))))))

(ert-deftest romacs-agent-switched-to-agy-reads-its-journal-after-the-logs ()
  "A session switched from Claude to agy ends with agy's turns, which only
its journal holds, though that begins past record 1; Claude's come before."
  (let* ((root (make-temp-file "romacs-switched-" t))
         (dir (expand-file-name "s" root))
         (log (expand-file-name "claude.jsonl" root))
         (journal (expand-file-name "journal.jsonl" dir))
         (romacs-agent-log--chats (make-hash-table :test #'equal))
         (session (romacs-agent--make :id "switched" :harness 'agy :provider "agy" :dir dir :cwd root
                                      :harness-session "a"
                                      :imported (list :path log :harness 'claude)
                                      :state 'ended :seq 512))
         (ops (list :unit-budget 1000000 :live-peer-p #'always :epoch (lambda (_) 1) :adapter #'symbol-name
                    :bounded (lambda (events _) (romacs-agent-service--bounded events)) :token #'ignore))
         (chat nil))
    (make-directory dir t)
    (romacs-agent--write-json (expand-file-name "manifest.json" dir)
                              (romacs-mcp--object "id" "switched" "harness" "agy" "startHarness" "claude"))
    (with-temp-file log
      (insert "{\"type\":\"user\",\"uuid\":\"u1\",\"message\":{\"role\":\"user\",\"content\":\"claude prompt\"}}\n"))
    (with-temp-file journal
      (insert (json-serialize (romacs-mcp--object
                               "note" (romacs-mcp--object "type" "run" "harness" "agy" "provider" "agy") "seq" 500 "t" 1.0))
              "\n")
      (dotimes (i 4) (insert (romacs-agent-switched-tests--agy-turn (+ 501 (* 3 i)) (1+ i)))))
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-agent-history-segment-plan)
                   (lambda (&rest _) (list (list :kind 'paged :harness 'claude :paths (list log))
                                           (list :kind 'missing :harness 'agy :id "a")))))
          (cl-flet ((history (upto after turns)
                      (let ((reply (romacs-agent-test-history-read nil ops session upto after turns 20000)))
                        (list (json-serialize (gethash "units" reply)) (gethash "from" reply) (gethash "reset" reply)))))
            ;; Its last turn, then all before it, then the logs alone.
            (pcase-let ((`(,units ,from ,_) (history 512 nil 1)))
              (should (string-search "agy reply 4" units))
              (should-not (string-search "agy reply 3" units))
              (should (= from 510))
              (let ((units (car (history (1- from) nil 9))))
                (should (< (string-search "claude prompt" units) (string-search "agy reply 1" units)
                           (string-search "agy reply 3" units)))
                (should-not (string-search "agy reply 4" units))))
            (let ((units (car (history -1 nil 3))))
              (should (string-search "claude prompt" units))
              (should-not (string-search "agy reply" units)))
            ;; What came after a record: of the journal, else read anew.
            (let ((news (history 512 509 nil)))
              (should (string-search "agy reply 4" (car news)))
              (should-not (string-search "agy reply 3" (car news))))
            (should (eq (nth 2 (history 512 400 nil)) t))
            ;; Before any turn of agy's, the logs are all there is.
            (let ((records (with-temp-buffer (insert-file-contents journal) (buffer-string))))
              (dolist (start (list "" (substring records 0 (1+ (string-search "\n" records)))))
                (write-region start nil journal nil 'silent)
                (should (string-search "claude prompt" (car (history 512 nil 3))))
                (setq chat (romacs-agent-log-show session))
                (should (string-search "claude prompt" (with-current-buffer chat (buffer-string))))
                (kill-buffer chat))
              (write-region records nil journal nil 'silent)))
          (setq chat (romacs-agent-log-show session))
          (should (string-search "agy reply 4"
                                 (with-current-buffer chat (buffer-string))))
          (with-current-buffer chat
            (while romacs-agent-log--from (romacs-agent-log-earlier))
            (should (= (how-many "claude prompt" (point-min) (point-max)) 1))
            (should (string-match-p "claude prompt\\(?:.\\|\n\\)*agy reply 1\\(?:.\\|\n\\)*agy reply 4" (buffer-string)))))
      (when (buffer-live-p chat) (kill-buffer chat))
      (delete-directory root t))))

(provide 'romacs-agent-switched-history-tests)
;;; romacs-agent-switched-history-tests.el ends here
