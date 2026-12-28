;;; romacs-agent-contract-attribution-tests.el --- Missing sender records -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-contract-verdict-tests))

(defun romacs-agent-attribution-tests--literal (text &rest fields)
  "Read TEXT with FIELDS as a user message even without a sender record."
  (let* ((dir (make-temp-file "literal" t)) (file (expand-file-name "log" dir))
         (romacs-agent--audit-counts (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (when (plist-get fields :parentUuid)
            (romacs-agent-verdict--save
             file '(:type "assistant" :uuid "answer" :message (:role "assistant" :content [(:type "text" :text "Reply")]))))
          (romacs-agent-verdict--save file (append (list :type "user" :uuid "mine"
                                                        :message (list :role "user" :content text)) fields))
          (pcase-let ((`(,chat ,task ,handoff ,first) (romacs-agent-verdict--disk 'claude dir file '(8 8192 100000))))
            (should (string-search text (romacs-agent-verdict--chat 'claude chat)))
            (should (equal text (plist-get first :text)))
            (should (equal text (plist-get (car (last (romacs-agent-task-read-items task "messages"))) :text)))
            (should (equal (list :role 'user :text text) (car (last (romacs-agent-handoff-items handoff)))))
            (should (zerop (hash-table-count romacs-agent--audit-counts)))))
      (delete-directory dir t))))

(ert-deftest romacs-agent-contract-prompts-output-as-input ()
  (dolist (text '("<local-command-stdout> what does this tag mean?"
                  "<local-command-other>Unknown</local-command-other>"
                  "<local-command-stdout>Broken</local-command-stderr>"
                  "<local-command-stdout>One</local-command-stdout><local-command-stderr>Two</local-command-stderr>"))
    (romacs-agent-attribution-tests--literal text)
    (romacs-agent-attribution-tests--literal text :rowSource "local" :parentUuid "answer")))

(ert-deftest romacs-agent-contract-prompts-output-prompt-source ()
  (romacs-agent-attribution-tests--literal "<local-command-stdout>Compacted </local-command-stdout>"
                                           :rowSource "local" :parentUuid "answer" :promptSource "sdk"))

(ert-deftest romacs-agent-contract-prompts-output-turn-key ()
  (romacs-agent-attribution-tests--literal "<local-command-stdout>Compacted </local-command-stdout>"
                                           :rowSource "local" :parentUuid "answer" :turnAttributionKey "mine"))

(defun romacs-agent-attribution-tests--write (session)
  "Count send attempts in SESSION with the actual sender write."
  (let ((writes 0))
    (cl-letf (((symbol-function 'romacs-agent--line) (lambda (&rest _) (cl-incf writes))))
      (romacs-agent--write session (romacs-agent-item "Next" :user t)))
    (should (= writes 1))))

(ert-deftest romacs-agent-reader-no-directory ()
  (let ((session (romacs-agent--make :id "v" :harness 'claude :state 'idle)) warned)
    (cl-letf (((symbol-function 'romacs-agent--warn-attribution) (lambda (_) (setq warned t))))
      (romacs-agent-attribution-tests--write session))
    (should-not warned)))

(ert-deftest romacs-agent-reader-notice-failure ()
  (let* ((dir (make-temp-file "unwritable" t))
         (session (romacs-agent--make :id "v" :dir dir :harness 'claude :state 'idle))
         (attempts 0))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "romacs.jsonl" dir))
          (cl-letf (((symbol-function 'romacs-agent--warn-attribution)
                     (lambda (_) (cl-incf attempts) (error "Cannot draw the chat"))))
            (romacs-agent-attribution-tests--write session))
          (should (= attempts 1)))
      (delete-directory dir t))))

(defun romacs-agent-reader-tests--failed-sends (session dir items)
  "Make romacs.jsonl unwritable.  Check actual sends and the chat warning."
  (let* ((sidecar (expand-file-name "romacs.jsonl" dir))
         (events nil) (sent nil)
         (romacs-agent-event-functions (list (lambda (_ event) (push event events)))))
    (make-directory sidecar)
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-agent--line)
                   (lambda (_ wire record)
                     (push wire sent)
                     (romacs-agent--record session (romacs-mcp--object "seq" (length sent) "in" record)))))
          (dolist (item items) (romacs-agent--write session item)))
      (delete-directory sidecar))
    (should (= (length items) (length sent)))
    (let ((chat (romacs-agent-verdict--chat (romacs-agent-harness session) (nreverse events))))
      (should (= 2 (length (split-string chat "could not record who sent your last message")))))
    (nreverse sent)))

(ert-deftest romacs-agent-reader-write-failure ()
  (dolist (harness '(claude codex))
    (let* ((dir (make-temp-file "unwritable" t))
           (session (romacs-agent--make :id "v" :dir dir :harness harness :state 'idle))
           (items (list (romacs-agent-verdict--notice session 'unit) (romacs-agent-item "Next" :user t))))
      (unwind-protect
          (romacs-agent-reader-tests--failed-sends session dir items)
        (delete-directory dir t)))))

(ert-deftest romacs-agent-reader-write-failure-retry ()
  (let* ((dir (make-temp-file "unwritable" t))
         (session (romacs-agent--make :id "v" :dir dir :harness 'codex :state 'running :driver-state '(:turn "t")))
         (romacs-agent-event-functions nil))
    (unwind-protect
        (let* ((items (list (romacs-agent-item "Go" :own "renew-note")))
               (wire (car (romacs-agent-reader-tests--failed-sends session dir items)))
               (error (romacs-mcp--object "id" (gethash "id" wire) "error" (romacs-mcp--object "message" "no active turn"))))
          (romacs-agent--record session (romacs-mcp--object "seq" 2 "out" error))
          (let* ((owed (plist-get (romacs-agent-driver-state session) :owed))
                 (retry (romacs-agent--codex-owed-line session (car owed))))
            (should (= 1 (length owed)))
            (should (equal (gethash "id" wire) (gethash "clientUserMessageId" (gethash "params" retry))))
            (should (equal "Go" (romacs-agent--text-of (gethash "input" (gethash "params" retry)))))))
      (delete-directory dir t))))

(provide 'romacs-agent-contract-attribution-tests)
;;; romacs-agent-contract-attribution-tests.el ends here
