;;; romacs-agent-contract-verdict-tests.el --- Keep event verdicts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent)
(require 'romacs-agent-log)
(require 'romacs-agent-handoff)
(require 'romacs-agent-task-read)
(require 'romacs-agent-wire)

(defconst romacs-agent-verdict--rows
  '((claude romacs-agent--claude-user no-delivery)
    (codex romacs-agent--codex-input agentMessage)
    (agy romacs-agent--agy-input no-delivery)))

(defconst romacs-agent-verdict--quotes
  '("Delegated task 11111111-0000-4000-8000-000000000000 (child) [completed, 4 chars]:\ndone"
    "<romacs-message id=\"m-1\" kind=\"parent\" from=\"lead\">\nGo\n</romacs-message>\nYour turn's reply answers this message from your parent."))

(defun romacs-agent-verdict--input (row text source)
  (let* ((session (romacs-agent--make :id "v" :harness (car row)))
         (in (funcall (cadr row) session text 1)))
    (when source (romacs-agent--decorate-input-record in source nil))
    (when-let* ((legacy (plist-get source :legacy)))
      (puthash "romacsMessage" (romacs-agent--message-json legacy) in))
    (cl-find 'input (romacs-agent-handoff--replay session (list :records (list (romacs-mcp--object "seq" 1 "in" in))))
             :key (lambda (event) (plist-get event :type)))))

(defun romacs-agent-verdict--chat (harness events)
  (let ((session (romacs-agent--make :id "v" :harness harness :state 'running)))
    (with-temp-buffer
      (romacs-agent-log-mode)
      (setq romacs-agent-log--session session
            romacs-agent-log--end (point-min-marker)
            romacs-agent-log--input (point-min-marker))
      (set-marker-insertion-type romacs-agent-log--end t)
      (dolist (event events) (romacs-agent-log-draw session event))
      (buffer-substring-no-properties (point-min) romacs-agent-log--end))))

(defun romacs-agent-verdict--check (row input arrival)
  (let ((chat (romacs-agent-verdict--chat (car row) (list input))))
    (should (string-search (if arrival "← " "❯ ") chat)))
  (should (equal (plist-get (car (romacs-agent-handoff-conversation (list input))) :role)
                 (if arrival 'tool 'user)))
  (let ((kind (plist-get (car (romacs-agent-task-read-items (list input) "messages")) :type)))
    (if arrival (should (member kind '("wake" "message"))) (should (equal kind "user")))))

(ert-deftest romacs-agent-verdict-literal-prompts ()
  (dolist (row romacs-agent-verdict--rows)
    (dolist (text romacs-agent-verdict--quotes)
      (dolist (source '((:id 1 :own t) (:id 1 :queued "q")))
        (let ((input (romacs-agent-verdict--input row text source)))
          (should (equal (plist-get input :text) text))
          (romacs-agent-verdict--check row input nil))))))

(ert-deftest romacs-agent-verdict-arrivals ()
  (dolist (row romacs-agent-verdict--rows)
    (dolist (text romacs-agent-verdict--quotes)
      (let ((input (romacs-agent-verdict--input row text nil)))
        (romacs-agent-verdict--check row input t)
        (romacs-agent-verdict--check row (romacs-agent-wire-decode (romacs-agent-wire-event input)) t)))
    (romacs-agent-verdict--check row
     (romacs-agent-verdict--input row "Go" '(:id 1 :messages ((:id "m-1" :kind "parent" :from (:name "lead") :text "Go"))))
     t)))

(ert-deftest romacs-agent-verdict-before-message-lists ()
  (dolist (row romacs-agent-verdict--rows)
    (romacs-agent-verdict--check row (romacs-agent-verdict--input row (car romacs-agent-verdict--quotes) '(:id 1)) t)
    (romacs-agent-verdict--check row
     (romacs-agent-verdict--input row "Go" '(:id 1 :legacy (:id "m-1" :kind "parent" :from (:name "lead"))))
     t)))

(ert-deftest romacs-agent-verdict-caption-as-prompt ()
  (let ((text "[Attached image saved at: /example]"))
    (dolist (row romacs-agent-verdict--rows)
      (should (equal (plist-get (romacs-agent-verdict--input row text '(:id 1)) :text) text)))))

(ert-deftest romacs-agent-verdict-command ()
  (let ((events '((:type input :text "/check" :command t))))
    (should-not (eq (plist-get (car (romacs-agent-handoff-items events)) :role) 'user))
    (should-not (equal (plist-get (car (romacs-agent-task-read-items events "messages")) :type) "user"))))

(defun romacs-agent-verdict--turn (&optional delivery)
  (let ((turn (romacs-mcp--object "id" "t" "status" "completed")))
    (cl-flet ((out (seq method &rest args)
                (romacs-mcp--object "seq" seq "out" (romacs-mcp--object "method" method "params"
                                                                       (apply #'romacs-mcp--object args)))))
      (delq nil
            (list (out 1 "turn/started" "turn" turn)
                  (unless delivery (out 2 "item/agentMessage/delta" "itemId" "m" "delta" "Answer"))
                  (out 3 "item/completed" "turnId" "t" "item"
                       (romacs-mcp--object "type" "agentMessage" "id" "m" "phase" "final_answer"
                                           "text" "Answer" "delivery" (or delivery :null)))
                  (out 4 "turn/completed" "turn" turn))))))

(ert-deftest romacs-agent-verdict-stream ()
  (let* ((session (romacs-agent--make :id "v" :harness 'codex))
         (events (romacs-agent-handoff--replay session (list :records (romacs-agent-verdict--turn)))))
    (should (equal (romacs-agent-handoff-conversation events) '((:role assistant :text "Answer"))))
    (should (equal (plist-get (car (last events)) :message) "m"))))

(ert-deftest romacs-agent-verdict-identity ()
  (dolist (row '(("a" "corrected" 1) ("b" "same" 2) (nil "different" 2)))
    (let ((events (list '(:type delta :text "same" :message "a") '(:type message-end :message "a")
                        (list :type 'done :message (car row) :text (cadr row)))))
      (should (= (length (romacs-agent-handoff-items events)) (nth 2 row)))
      (let ((items (romacs-agent-task-read-items events "messages")))
        (should (= (length items) (nth 2 row)))
        (should (equal (plist-get (car (last items)) :text) (cadr row)))))))

(ert-deftest romacs-agent-verdict-delivery ()
  (pcase-dolist (`(,harness ,_ ,kind) romacs-agent-verdict--rows)
    (when (eq kind 'agentMessage)
      (let* ((session (romacs-agent--make :id "v" :harness harness))
             (records (romacs-agent-verdict--turn "user"))
             (events (romacs-agent-handoff--replay session (list :records records))))
        (dolist (record records)
          (romacs-agent--record session record)
          (should-not (romacs-agent-reply session)))
        (should (string-search "· Answer" (romacs-agent-verdict--chat harness events)))
        (should-not (romacs-agent-handoff-conversation events))
        (should-not (romacs-agent-task-read-items events "messages"))))))

(ert-deftest romacs-agent-verdict-streamed-delivery ()
  (let* ((session (romacs-agent--make :id "v" :harness 'codex))
         (turn (romacs-agent-verdict--turn))
         (delivery (cadr (romacs-agent-verdict--turn "user")))
         (records (list (car turn) (cadr turn) delivery (car (last turn))))
         (events (romacs-agent-handoff--replay session (list :records records))))
    (should (string-search "Answer" (romacs-agent-verdict--chat 'codex events)))
    (should-not (romacs-agent-handoff-conversation events))
    (should-not (romacs-agent-task-read-items events "messages"))))

(defun romacs-agent-verdict--two-messages (delivery)
  (let* ((turn (romacs-agent-verdict--turn))
         (next (nth 2 (romacs-agent-verdict--turn)))
         (item (map-nested-elt next '("out" "params" "item"))))
    (puthash "id" "next" item)
    (puthash "text" "Second" item)
    (when delivery (puthash "delivery" "user" item))
    (puthash "seq" 4 next)
    (puthash "seq" 5 (car (last turn)))
    (append (butlast turn) (list next) (last turn))))

(ert-deftest romacs-agent-verdict-two-messages ()
  (dolist (delivery '(nil t))
    (let* ((session (romacs-agent--make :id "v" :harness 'codex))
           (records (romacs-agent-verdict--two-messages delivery))
           (events (romacs-agent-handoff--replay session (list :records records)))
           (texts (lambda (item) (string-trim-right (plist-get item :text))))
           (expected (if delivery '("Answer") '("Answer" "Second"))))
      (should (equal (mapcar texts (romacs-agent-handoff-conversation events)) expected))
      (should (equal (mapcar texts (romacs-agent-task-read-items events "messages")) expected))
      (should (equal (plist-get (car (last events)) :text) (car (last expected)))))))

(ert-deftest romacs-agent-verdict-tail ()
  (let* ((dir (make-temp-file "verdict" t))
         (session (romacs-agent--make :id "v" :dir dir :harness 'codex))
         (turn (romacs-agent-verdict--turn "user")))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "journal.jsonl" dir)
            (dolist (record turn) (insert (json-serialize record) "\n")))
          (should-not (romacs-agent--tail-answer session (last turn)))
          (setq turn (romacs-agent-verdict--two-messages t))
          (with-temp-file (expand-file-name "journal.jsonl" dir)
            (dolist (record turn) (insert (json-serialize record) "\n")))
          (should (equal (gethash "seq" (romacs-agent--tail-answer session (last turn))) 3)))
      (delete-directory dir t))))

(ert-deftest romacs-agent-verdict-wire ()
  (let* ((unit (romacs-agent-wire-unit '((:type input :text "/check" :command t)
                                         (:type message-end :message "m" :final t))))
         (events (romacs-agent-wire-decode-unit unit)))
    (should (equal (list (plist-get (car events) :command) (plist-get (cadr events) :final)) '(t t)))
    (let* ((romacs-agent-wire-events '((input text (images list) steer own (messages list) request)
                                       (message-end message commentary parent)))
           (old (romacs-agent-wire-decode-unit unit)))
      (should (equal (plist-get (car old) :text) "/check"))
      (should (equal (plist-get (cadr old) :message) "m"))
      (should (plist-get (cadr old) :last)))))

(provide 'romacs-agent-contract-verdict-tests)
;;; romacs-agent-contract-verdict-tests.el ends here
