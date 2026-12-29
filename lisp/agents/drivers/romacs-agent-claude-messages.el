;;; romacs-agent-claude-messages.el --- Claude Code message blocks -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The journal and the native transcript share user and assistant messages.
;; Every control request Romacs writes to Claude Code has one shape.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-agent-drivers)
(require 'romacs-agent-incoming)
(require 'romacs-agent-record)
(require 'romacs-agent-transcript)
(require 'romacs-agent-transport)
(require 'romacs-mcp)
(require 'romacs-truncate)

(defun romacs-agent--claude-request (id subtype &rest fields)
  "Build a control request with ID and SUBTYPE.  FIELDS alternate keys and values."
  (romacs-mcp--object "type" "control_request" "request_id" id
                      "request" (apply #'romacs-mcp--object "subtype" subtype fields)))

(defun romacs-agent--claude-peer (line text &optional history)
  "Read LINE's peer origin, filling missing parts from TEXT's envelope.
HISTORY has already checked the origin and needs the record's coordinates.
A live message without that origin needs the envelope at the start."
  (let* ((origin (gethash "origin" line))
         (peer (and (hash-table-p origin) (equal (gethash "kind" origin) "peer") origin))
         (known (and peer (or history (stringp (gethash "body" peer)))))
         (open (concat (unless known "\\`[ \t\n]*") "<cross-session-message\\(\\(?: [^>\n]*\\)?\\)>\n?"))
         (attrs (and (string-match open text) (match-string 1 text)))
         (start (and attrs (match-end 0))))
    (when (or known attrs)
      (cl-labels ((part (v) (and (stringp v) (not (string-blank-p v)) v))
                  (field (key) (and peer (part (gethash key peer))))
                  (attr (name)
                    (and attrs (string-match (concat " " name "=\"\\([^\"]+\\)\"") attrs)
                         (part (match-string 1 attrs)))))
        (let* ((body (or (field "body")
                         (and start (part (string-trim-right (substring text start)
                                                             "\n?</cross-session-message>[ \t\n]*")))))
               (address (or (field "from") (attr "from"))))
          (if (not (and address body))
              (list (list :type 'status :text (or body (part text) "[No text]")))
            (let* ((from (list :name (or (field "name") (attr "from-name") address)
                               :address address :claude-session (attr "from-session")))
                   (uuid (part (gethash "uuid" line)))
                   (id (concat "m-" (or uuid (secure-hash 'md5 text))))
                   (message (romacs-agent-make-message id "external" from nil body))
                   (time (romacs-agent-transcript-time (gethash "timestamp" line))))
              (list (append (list :type 'input :text body :messages (list (append message (list :time time))))
                            (and history (list :time time :uuid uuid)))))))))))

(defun romacs-agent--claude-reply-line (address)
  "Claude Code's reply instruction for an external peer at ADDRESS."
  (format "Reply to this message with SendMessage(to=\"%s\", message=...)."
          (romacs-agent--attribute address)))

(defun romacs-agent--claude-notification (text)
  "TEXT, a user's turn Claude Code wrote itself, read as its notification
of a background task (<task-notification>): (:from :state :text), or nil."
  (when (and (stringp text) (string-match-p "\\`[ \t\n]*<task-notification>" text))
    (let ((tag (lambda (name) (and (string-match (format "<%s>\\(\\(?:.\\|\n\\)*?\\)</%s>" name name) text)
                                   (string-trim (match-string 1 text))))))
      (list :from "background task" :state (funcall tag "status")
            :text (or (funcall tag "summary") (funcall tag "result") "")
            ;; RET shows all of it, its result too.
            :full text))))

(defun romacs-agent--claude-incoming (text)
  "TEXT, a user's turn nobody typed, as what came from elsewhere: Claude
Code's notification, another session's message or a task's wakes
\(`romacs-agent-incoming-of'), each a plist; nil for none."
  (if-let* ((notification (romacs-agent--claude-notification text)))
      (list notification)
    (romacs-agent-incoming-of text)))

(defun romacs-agent--claude-arrivals (text parent)
  "Decode notifications and messages in TEXT from PARENT as arrivals."
  (mapcar (lambda (incoming) (append (list :type 'arrival :parent parent) incoming))
          (romacs-agent--claude-incoming text)))

(defun romacs-agent--claude-injected (text parent)
  "The events of TEXT, a turn nobody typed: what came from elsewhere, as
`arrival' events, else a local command's output.  The compaction's own
\"Compacted\" is already said by its row."
  (or (romacs-agent--claude-arrivals text parent)
      (let ((output (string-trim (replace-regexp-in-string "</?local-command-\\(?:stdout\\|stderr\\)>" "" text))))
        (unless (member output '("" "Compacted"))
          (list (list :type 'status :text output :parent parent))))))

(defconst romacs-agent--claude-subagent-tools '("Agent" "Task")
  "Claude Code tool names that spawn an internal subagent.")

(defun romacs-agent--claude-subagent-tool (name input)
  "Return (:title TITLE :type TYPE) when Claude tool NAME with INPUT spawns
a subagent, else nil."
  (when (member name romacs-agent--claude-subagent-tools)
    (list :title (or (romacs-agent--string-field input "description") "task")
          :type (romacs-agent--string-field input "subagent_type"))))

(defun romacs-agent--claude-tool-error (output)
  "Strip Claude Code's `<tool_use_error>' wrapper tags from OUTPUT."
  (string-trim (replace-regexp-in-string "</?tool_use_error>" "" (or output ""))))

(defun romacs-agent--claude-block-type (block &optional user)
  "Recognize BLOCK by the fields its assistant or USER event needs."
  (let ((type (romacs-agent--string-field block "type")))
    (unless (or (equal type "redacted_thinking")
                (and user (not (member type '("text" "tool_result")))))
      (if (pcase type
            ("text" (stringp (gethash "text" block)))
            ("tool_result" (and user (stringp (gethash "tool_use_id" block))))
            ("thinking" (stringp (gethash "thinking" block)))
            ("tool_use" (and (stringp (gethash "id" block))
                             (stringp (gethash "name" block))
                             (hash-table-p (gethash "input" block)))))
          type
        (romacs-agent--unread 'claude type)))))

(defun romacs-agent--claude-message-events (message parent streamed &optional api-error)
  "Decode PARENT's MESSAGE, possibly STREAMED or flagged as an API-ERROR."
  (let* ((content (and (hash-table-p message) (gethash "content" message)))
         (id (romacs-agent--string-field message "id")) (text nil)
         (usage (and (hash-table-p message) (not parent) (gethash "usage" message)))
         (speed (and (hash-table-p usage) (gethash "speed" usage))))
    (append
     (when (hash-table-p usage)
       (list (list :type 'handshake :state (list :speed (and (member speed '("standard" "fast" "ultrafast")) speed)))
             (list :type 'usage :context-used
                   (cl-loop for key in '("input_tokens" "cache_read_input_tokens" "cache_creation_input_tokens")
                            for n = (gethash key usage) when (natnump n) sum n))))
     (cond
      ((eq api-error t) (list (list :type 'error :text (romacs-agent--text-of content) :parent parent)))
      ((not (vectorp content)) (romacs-agent--unread 'claude "assistant"))
      (t (cl-loop for block across content
                  for btype = (romacs-agent--claude-block-type block)
                  ;; Even an unreadable text block ends the streamed reply.
                  when (equal (romacs-agent--string-field block "type") "text") do (setq text t)
                  when (and (equal btype "thinking") (not streamed))
                  collect (list :type 'thinking :text (gethash "thinking" block) :parent parent)
                  when (and (equal btype "text") (not streamed))
                  collect (list :type 'delta :text (gethash "text" block) :parent parent :message id)
                  when (equal btype "tool_use")
                  collect (let ((name (gethash "name" block)) (input (gethash "input" block)))
                            (append (list :type 'tool :state 'started :id (gethash "id" block)
                                          :name name :input input :parent parent)
                                    (when-let* ((sub (romacs-agent--claude-subagent-tool name input)))
                                      (list :subagent sub)))))))
     ;; The message's text is whole: its view may render it once.
     (when (or text (and streamed (not (vectorp content))))
       (list (list :type 'message-end :message id :parent parent))))))

(defun romacs-agent--claude-tool-result-p (blocks)
  "Return non-nil if BLOCKS include a tool result, even among text blocks."
  (cl-some (lambda (block)
             (and (hash-table-p block) (equal (gethash "type" block) "tool_result")))
           blocks))

(defconst romacs-agent--claude-injected-width 280
  "Columns of a text Claude Code injected that its row shows.")

(defconst romacs-agent--claude-injected-head
  "\\`\\(?:[ \t]*\n\\|Base directory for this skill:.*\n\\|#+ .*\n\\)*"
  "What opens a loaded skill's text before its first paragraph.")

(defun romacs-agent--claude-injected-paragraph (text)
  "The first paragraph of TEXT, a skill's or another Claude Code injected,
on one line, cut to `romacs-agent--claude-injected-width' columns."
  (string-match romacs-agent--claude-injected-head text)
  (let* ((start (match-end 0))
         (start (if (< start (length text)) start 0))
         ;; Indented text has a few blanks to a character shown.
         (text (substring text start (min (length text) (+ start (* 8 romacs-agent--claude-injected-width))))))
    (romacs-one-line (substring text 0 (string-match-p "\n[ \t]*\n" text)) romacs-agent--claude-injected-width)))

(defun romacs-agent--claude-text-status (text parent synthetic)
  "The `status' event of TEXT, a user line's block, from PARENT.
A long one Claude Code wrote itself (SYNTHETIC), as a loaded skill is, says
its first paragraph, the whole of it in :full."
  (if (and synthetic (> (length text) romacs-agent--claude-injected-width))
      (list :type 'status :text (romacs-agent--claude-injected-paragraph text) :full text :parent parent)
    (list :type 'status :text text :parent parent)))

(defun romacs-agent--claude-summary (content)
  "Keep CONTENT intact, starting the preview after Claude's leading reminder."
  (let ((text (romacs-agent--text-of content)) (case-fold-search nil))
    (append (list :type 'compacted :text text)
            (when (and (string-match "\\`\\(?:[^\n]*\n\n\\)?<system-reminder>" text)
                       (string-match "</system-reminder>[ \t\n]*" text (match-end 0)))
              (list :preview-start (match-end 0))))))

(defun romacs-agent--claude-user-events (line parent compacting)
  "Decode a Claude Code user LINE from PARENT, with its prior COMPACTING state."
  (let ((content (map-nested-elt line '("message" "content"))))
    (cond
     ((not (or (stringp content) (vectorp content))) (romacs-agent--unread 'claude "user"))
     ((and compacting (eq (gethash "isSynthetic" line) t))
      (list (romacs-agent--claude-summary content)))
     ;; Another Claude Code session's message, to this session's own
     ;; conversation: an input, said to be theirs.
     ((and (not parent)
           ;; Text, never a tool's result: those are most of these lines.
           (or (stringp content)
               (and (> (length content) 0) (hash-table-p (aref content 0)) (equal (gethash "type" (aref content 0)) "text")))
           (romacs-agent--claude-peer line (romacs-agent--text-of content))))
     ((stringp content) (romacs-agent--claude-injected content parent))
     ;; Text blocks of what came from elsewhere (no tool's result).
     ((and (not (romacs-agent--claude-tool-result-p content))
           (romacs-agent--claude-arrivals (romacs-agent--text-of content) parent)))
     (t
      (cl-loop for block across content
               for btype = (romacs-agent--claude-block-type block t)
               when (equal btype "tool_result")
               collect (let* ((failed (eq (gethash "is_error" block) t))
                              (raw (romacs-agent--text-of (gethash "content" block))))
                         (list :type 'tool :state (if failed 'failed 'completed)
                               :id (gethash "tool_use_id" block)
                               :output (if failed (romacs-agent--claude-tool-error raw) raw)
                               :parent parent))
               when (equal btype "text")
               collect (romacs-agent--claude-text-status (gethash "text" block) parent
                                                         (eq (gethash "isSynthetic" line) t)))))))

(provide 'romacs-agent-claude-messages)
;;; romacs-agent-claude-messages.el ends here
