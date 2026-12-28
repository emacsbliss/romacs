;;; romacs-agent-contract-reader-tests.el --- Authorship across readers -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-contract-markup-tests)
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

(defun romacs-agent-reader-tests--notice (kind)
  (romacs-agent-delegate-tests--family ((child nil))
    (let ((romacs-agent-tools--asked-parents (make-hash-table :test #'equal))
          (romacs-agent--recovering-ends (make-hash-table :test #'eq))
          (romacs-agent-approval-policy 'ask))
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

(provide 'romacs-agent-contract-reader-tests)
;;; romacs-agent-contract-reader-tests.el ends here
