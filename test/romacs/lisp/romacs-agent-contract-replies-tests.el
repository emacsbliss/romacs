;;; romacs-agent-contract-replies-tests.el --- Codex rollout replies  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-test-state)
(require 'romacs-agent)
(require 'romacs-agent-claude)
(require 'romacs-agent-codex)
(require 'romacs-agent-history)
(require 'romacs-agent-handoff)
(require 'romacs-agent-service-history)
(require 'romacs-agent-service-subscriptions)
(require 'romacs-agent-log-render)

(defun romacs-agent-replies--line (kind &rest fields)
  (concat (json-serialize (romacs-mcp--object "type" kind "payload" (apply #'romacs-mcp--object fields))) "\n"))

(defun romacs-agent-replies--raw (id text)
  (romacs-agent-replies--line "response_item" "type" "message" "role" "assistant" "id" id
                              "content" (vector (romacs-mcp--object "type" "output_text" "text" text))))

(defun romacs-agent-replies--typed (id text &optional delivery)
  (romacs-agent-replies--line
   "event_msg" "type" "item_completed" "item"
   (romacs-mcp--object "type" "AgentMessage" "id" id "delivery" (or delivery :null)
                       "phase" "final_answer" "memory_citation" (romacs-mcp--object "entries" [])
                       "content" (vector (romacs-mcp--object "type" "Text" "text" text)))))

(defun romacs-agent-replies--pages (paths direction bytes)
  (let ((handle (romacs--harness-log-open paths 'codex)) (more t) (unpaired 0) rows)
    (unwind-protect
        (while more
          (let* ((page (romacs--harness-log-fill handle direction 40 bytes 4194304))
                 (events (romacs-agent-codex-history--page-events (plist-get page :items) nil nil))
                 (batch (cl-loop for ev in events for type = (plist-get ev :type)
                                 when (memq type '(delta status compacted))
                                 collect (list type (plist-get ev :text) (plist-get ev :at)))))
            (cl-incf unpaired (plist-get page :unpaired))
            (setq more (plist-get page :hole)
                  rows (if (eq direction 'up) (append batch rows) (append rows batch)))))
      (romacs-agent-history-close handle))
    (cons rows unpaired)))

(ert-deftest romacs-agent-contract-replies-every-cut ()
  (let* ((file (make-temp-file "twins"))
         (lines (list (romacs-agent-replies--typed "a" "first")
                      (romacs-agent-replies--typed "a" "notice" "user")
                      (romacs-agent-replies--raw "a" "first <citation>")
                      (romacs-agent-replies--raw "b" "archived <citation>")
                      (romacs-agent-replies--typed "b" "archived")
                      (romacs-agent-replies--typed "c" "unmatched")
                      (romacs-agent-replies--raw "d" "inherited")
                      (romacs-agent-replies--typed "e" "")
                      (romacs-agent-replies--raw "e" "keep")))
         (points (cl-loop for line in lines with pos = 0 collect (cons 0 pos) do (cl-incf pos (length line))))
         (expected (list (list 'status "notice" (nth 1 points))
                         (list 'delta "first\n" (nth 2 points))
                         (list 'delta "archived\n" (nth 3 points))
                         (list 'delta "unmatched\n" (nth 5 points))
                         (list 'delta "inherited\n" (nth 6 points))
                         (list 'delta "keep\n" (nth 8 points)))))
    (unwind-protect
        (progn
          (with-temp-file file (mapc #'insert lines))
          (dolist (direction '(up down))
            (let ((bytes 0))
              (dolist (line (if (eq direction 'up) (reverse lines) lines))
                (cl-incf bytes (length line))
                (should (equal (car (romacs-agent-replies--pages (list file) direction bytes)) expected))))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-distance-and-segment ()
  (let ((one (make-temp-file "one")) (two (make-temp-file "two")))
    (unwind-protect
        (progn
          (with-temp-file one
            (dolist (distance '(4 5))
              (insert (romacs-agent-replies--typed (number-to-string distance) "clean"))
              (dotimes (_ (1- distance)) (insert "{\"type\":\"session_meta\"}\n"))
              (insert (romacs-agent-replies--raw (number-to-string distance) "raw")))
            (insert (romacs-agent-replies--line "event_msg" "type" "item_completed" "item"
                                                (romacs-mcp--object "type" "Plan" "id" "p" "text" "proposal"))
                    (romacs-agent-replies--raw "p" "proposal")
                    (romacs-agent-replies--raw "" "empty") (romacs-agent-replies--typed "" "anonymous")
                    (romacs-agent-replies--raw "x" "old")))
          (with-temp-file two (insert (romacs-agent-replies--typed "x" "new")))
          (dolist (direction '(up down))
            (should (equal (mapcar #'cadr (car (romacs-agent-replies--pages (list one two) direction 1)))
                           '("clean\n" "clean\n" "raw\n" "proposal\n" "empty\n" "anonymous\n" "old\n" "new\n")))))
      (delete-file one)
      (delete-file two))))

(defun romacs-agent-replies--command (bytes)
  (romacs-agent-replies--line
   "event_msg" "type" "item_completed" "item"
   (romacs-mcp--object "type" "CommandExecution" "id" "cmd" "command" "cat"
                       "aggregated_output" (make-string bytes ?x))))

(ert-deftest romacs-agent-contract-replies-over-command ()
  (let ((file (make-temp-file "command")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (romacs-agent-replies--typed "a" "answer") (romacs-agent-replies--command 2200000)
                    (romacs-agent-replies--raw "a" "answer <citation>")))
          (let ((items (romacs-agent-handoff-items (romacs-agent-handoff--transcript 'codex (list :path file)))))
            (should (equal (cl-loop for item in items when (eq (plist-get item :role) 'assistant)
                                    collect (plist-get item :text)) '("answer\n"))))
          (dolist (direction '(up down))
            (should (equal (mapcar #'cadr (car (romacs-agent-replies--pages (list file) direction 1))) '("answer\n")))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-over-cap ()
  (let ((file (make-temp-file "cap")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (romacs-agent-replies--typed "a" "answer") (romacs-agent-replies--command 4500000)
                    (romacs-agent-replies--raw "a" "fallback")))
          (dolist (direction '(up down))
            (pcase-let ((`(,rows . ,count) (romacs-agent-replies--pages (list file) direction 1)))
              (should (equal (mapcar #'cadr rows) '("answer\n" "fallback\n")))
              (should (> count 0)))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-remote-gap ()
  (let ((file (make-temp-file "gap")) (ops (list :bounded #'romacs-agent-service--bounded)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (romacs-agent-replies--raw "a" "old")
                    "{\"type\":\"response_item\",\"payload\":{\"type\":\"function_call_output\",\"output\":\""))
          (let ((block (make-string (ash 1 20) ?x)))
            (dotimes (_ 81) (write-region block nil file t 'silent)))
          (write-region (concat "\"}}\n" (romacs-agent-replies--raw "b" "recent")) nil file t 'silent)
          (let* ((end (file-attribute-size (file-attributes file)))
                 (runs (list (list :harness 'codex :start 0 :end end :files (list (cons file end)))))
                 (requests 0) replies gap)
            (while end
              (let* ((page (romacs-agent-service-history--read-transcript ops nil runs end nil -1))
                     (next (plist-get page :next-end)))
                (cl-incf requests)
                (when next (should (< 0 next end))
                      (should (= (plist-get page :from) (- next romacs-agent-service--transcript-zero))))
                (dolist (unit (plist-get page :units))
                  (cl-loop for event across (gethash "events" (cdr unit)) do
                           (pcase (gethash "type" event)
                             ("delta" (push (gethash "text" event) replies))
                             ("status" (setq gap next)))))
                (setq end next)))
            (should (equal replies '("old\n" "recent\n")))
            (should (and gap (>= requests 3)))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-handoff-first-request ()
  (let ((file (make-temp-file "first")) (romacs-agent-history-view-bytes 1)
        (notice "<romacs-message id=\"m-1\" kind=\"parent\" from=\"lead\">\nGo\n</romacs-message>\nYour turn's reply answers this message from your parent."))
    (unwind-protect
        (dolist (harness '(claude codex))
          (with-temp-file file
            (dolist (text (list "/clear" "/model" notice (vector (romacs-mcp--object "type" "image")) "later"))
              (let ((command (and (stringp text) (string-prefix-p "/" text))))
                (insert
                 (cond
                  ((eq harness 'claude)
                   (concat (json-serialize
                            (romacs-mcp--object "type" "user" "promptId" "u"
                                                "promptSource" (if (vectorp text) "typed" :null) "message"
                                                (romacs-mcp--object "content" (if command (format "<command-name>%s</command-name>" text) text)))) "\n"))
                  (command (romacs-agent-replies--line "response_item" "type" "message" "role" "user" "content" text))
                  ((vectorp text) (romacs-agent-replies--line "event_msg" "type" "item_completed" "item"
                                                             (romacs-mcp--object "type" "UserMessage" "content" text)))
                  (t (romacs-agent-replies--line "event_msg" "type" "user_message" "message" text)))))))
          (let ((events (romacs-agent-handoff--transcript harness (list :path file))))
            (should (eq (plist-get (cadr events) :type) 'gap))
            (should (eq (plist-get (car events) :type) 'input))
            (should (equal (plist-get (car events) :text) ""))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-gap-preserves-short-record ()
  "The last fill can scan into an ordinary record after many hidden ones."
  (let* ((file (make-temp-file "hidden"))
         (reply (romacs-agent-replies--raw "a" "intact"))
         (romacs-agent-service--transcript-fills 1)
         (romacs-agent-history-page '(40 1 4194304))
         (ops (list :bounded #'romacs-agent-service--bounded)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (substring reply 0 -1) (make-string 30000 ?\s) "\n"
                    (romacs-agent-replies--line "session_meta" "hidden" (make-string 4180000 ?x))))
          (let* ((end (file-attribute-size (file-attributes file)))
                 (runs (list (list :harness 'codex :start 0 :end end :files (list (cons file end)))))
                 (page (romacs-agent-service-history--read-transcript ops nil runs end nil -1))
                 (next (plist-get page :next-end)))
            (should (equal next (+ 30000 (length reply))))
            (let* ((older (romacs-agent-service-history--read-transcript ops nil runs next t -1))
                   (unit (car (plist-get older :units))))
              (should (equal (gethash "text" (aref (gethash "events" (cdr unit)) 0)) "intact\n")))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-reopened-pair ()
  "A stateless reader must resume above both halves, including the hidden one."
  (let ((file (make-temp-file "pair")) (romacs-agent-history-page '(1 1 65536))
        (ops (list :bounded #'romacs-agent-service--bounded)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (romacs-agent-replies--raw "old" "earlier")
                    (romacs-agent-replies--typed "a" "only")
                    (romacs-agent-replies--raw "a" "only <citation>")))
          (let* ((end (file-attribute-size (file-attributes file)))
                 (runs (list (list :harness 'codex :start 0 :end end :files (list (cons file end)))))
                 texts)
            (while end
              (let ((page (romacs-agent-service-history--read-transcript ops nil runs end nil -1)))
                (dolist (unit (plist-get page :units))
                  (cl-loop for ev across (gethash "events" (cdr unit)) when (equal (gethash "type" ev) "delta")
                           do (push (gethash "text" ev) texts)))
                (should (or (not (plist-get page :next-end)) (< (plist-get page :next-end) end)))
                (setq end (plist-get page :next-end))))
            (should (equal texts '("earlier\n" "only\n")))))
      (delete-file file))))

(ert-deftest romacs-agent-contract-replies-inherited-page ()
  "Looking for a mirror must not take the entire inherited prefix."
  (let ((file (make-temp-file "inherited")))
    (unwind-protect
        (progn
          (with-temp-file file
            (dotimes (n 8) (insert (romacs-agent-replies--raw (number-to-string n) "same"))))
          (dolist (direction '(up down))
            (let ((handle (romacs--harness-log-open (list file) 'codex)))
              (unwind-protect
                  (dotimes (i 8)
                    (let ((page (romacs--harness-log-fill handle direction 1 500 1)))
                      (should (= (length (plist-get page :items)) 1))
                      (should (eq (plist-get page :hole) (< i 7)))))
                (romacs--harness-log-close handle)))))
      (delete-file file))))

(provide 'romacs-agent-contract-replies-tests)
