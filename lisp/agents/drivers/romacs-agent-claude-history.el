;;; romacs-agent-claude-history.el --- Read Claude Code transcripts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Discover Claude Code transcripts and decode their recorded conversations.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-transcript)
(require 'romacs-agent-record)
(require 'romacs-agent-claude-messages)

(defun romacs-agent-claude-history--keep (object)
  "Whether Claude Code's transcript line OBJECT is a message's."
  (member (gethash "type" object) '("user" "message" "assistant")))

(defconst romacs-agent--claude-project-max 200
  "The longest project name Claude Code files under projects/ as it is:
a longer one is cut there and given a hash this cannot make.")

(defun romacs-agent--claude-project (directory)
  "The directory under projects/ where Claude Code files the
conversations run in DIRECTORY: its path, each character but an ASCII
letter or digit a hyphen."
  (replace-regexp-in-string "[^A-Za-z0-9]" "-" (directory-file-name (expand-file-name directory))))

(defun romacs-agent-claude-history--file (dir id cwd)
  "Where Claude Code run in CWD keeps session ID's transcript under DIR,
or nil when that cannot be told: for no CWD, a remote one, or one whose
project's name is longer than Claude Code keeps."
  (when (and cwd (not (file-remote-p cwd)))
    ;; Claude Code sees CWD with its links resolved.
    (let ((project (romacs-agent--claude-project (file-truename cwd))))
      (when (<= (length project) romacs-agent--claude-project-max)
        (expand-file-name (format "projects/%s/%s.jsonl" project id) dir)))))

(defun romacs-agent-claude-history--find (dir id &optional cwd)
  "Claude Code's transcript of session ID under DIR, in whichever
project it was run, or nil.  Of several, the one in CWD's project: run
there, Claude Code resumes from that one and writes to it."
  (let ((own (romacs-agent-claude-history--file dir id cwd)))
    (if (and own (file-exists-p own)) own
      ;; Its name is known: a wildcard would list every project's files.
      (let ((projects (expand-file-name "projects" dir)) (name (concat id ".jsonl")))
        (when (file-accessible-directory-p projects)
          (cl-loop for project in (directory-files projects t directory-files-no-dot-files-regexp)
                   for file = (expand-file-name name project)
                   when (file-exists-p file) return file))))))

(defun romacs-agent-claude-history--command (text)
  "Read a complete slash command record from TEXT."
  (let ((case-fold-search nil))
    (when (string-match
           (concat "\\`[ \t\n]*\\(?:<command-message>[^<]*</command-message>[ \t\n]*\\)?"
                   "<command-name>\\(/[^<\n]+\\)</command-name>[ \t\n]*"
                   "\\(?:<command-message>[^<]*</command-message>[ \t\n]*\\)?"
                   "\\(?:<command-args>\\(\\(?:.\\|\n\\)*\\)</command-args>\\)?[ \t\n]*\\'") text)
      (string-trim-right (concat (match-string 1 text) " " (match-string 2 text))))))

(defun romacs-agent-claude-history--input (line text &optional command)
  "Begin a request or COMMAND from LINE with display TEXT.
A merged input also needs the wire body without image labels for splitting."
  (let ((uuid (romacs-agent--value (gethash "uuid" line)))
        (case-fold-search nil))
    (list (list :type 'meta :permission-mode (gethash "permissionMode" line))
          (append (list :type 'input :text text :time (romacs-agent-transcript-time (gethash "timestamp" line)))
                  (and uuid (list :uuid uuid))
                  (when-let* ((ids (gethash "mergedSendUuids" line))
                              (merged (if (vectorp ids) (append ids nil) '(nil))))
                    (list :merged merged :body (romacs-agent--text-of (map-nested-elt line '("message" "content")))))
                  (and command '(:command t))
                  (when (string-match "\\`[ \t\n]*<pasted_content\\(?: [^>]*\\)?>" text)
                    (let ((body (substring text (match-end 0))))
                      (list :title (string-trim-right body "</pasted_content\\(?: [^>]*\\)?>[ \t\n]*"))))))))

(defun romacs-agent-claude-history--arrivals (line text)
  "Attach LINE's coordinates to complete notifications and incoming messages."
  (unless (and (string-match-p "\\`[ \t\n]*<task-notification>" text)
               (not (string-match-p "</task-notification>[ \t\n]*\\'" text)))
    (romacs-agent-transcript-arrivals (romacs-agent--claude-incoming text) text (gethash "uuid" line)
                                      (romacs-agent-transcript-time (gethash "timestamp" line)))))

(defun romacs-agent-claude-history--interrupted-p (line content text)
  "A lone marker block can carry a promptId, as can a literal scalar prompt."
  (and (member text '("[Request interrupted by user]" "[Request interrupted by user for tool use]"))
       (if (vectorp content)
           (and (= (length content) 1) (equal (gethash "type" (aref content 0)) "text"))
         (or (eq (gethash "interruptedByCancel" line) t) (not (stringp (gethash "promptId" line)))))))

(defun romacs-agent-claude-history--origin-kind (record)
  "Claude's explicit origin for a user RECORD or queued attachment."
  (let ((origin (gethash "origin" record)))
    (and (hash-table-p origin) (romacs-agent--value (gethash "kind" origin)))))

(defun romacs-agent-claude-history--complete-peer-p (origin)
  "Whether ORIGIN names a peer and its message without an envelope."
  (cl-every (lambda (key)
              (let ((field (gethash key origin)))
                (and (stringp field) (not (string-blank-p field)))))
            '("name" "from" "body")))

(defun romacs-agent-claude-history--prompt (line text attributed &optional queued)
  "Read TEXT from LINE by recorded author, Claude origin, then legacy arrivals.
Keep ATTRIBUTED text intact for the send-id join.  A QUEUED input
steers the current turn instead of starting another."
  (let ((kind (romacs-agent-claude-history--origin-kind line))
        (case-fold-search nil))
    (cond
     ((and text (or attributed (equal kind "human") (equal (gethash "promptSource" line) "typed")))
      (if queued
          (list (list :type 'input :text text :uuid (gethash "uuid" line)
                      :time (romacs-agent-transcript-time (gethash "timestamp" line))))
        (romacs-agent-claude-history--input line text)))
     ((and (equal kind "peer")
           (or (not queued) (romacs-agent-claude-history--complete-peer-p (gethash "origin" line))))
      (romacs-agent--claude-peer line (if queued "" (or text "")) t))
     ((and text (not (string-empty-p text))) (romacs-agent-claude-history--arrivals line text)))))

(defun romacs-agent-claude-history--queued (record requests)
  "Read a queued RECORD with the same author evidence as ordinary REQUESTS."
  (let* ((line (copy-hash-table (gethash "attachment" record)))
         (id (gethash "source_uuid" line))
         (stamp (gethash "timestamp" record))
         (text (romacs-agent-transcript-body (gethash "prompt" line)))
         (send (and requests (gethash id requests))))
    (puthash "uuid" id line)
    (puthash "timestamp" stamp line)
    (or (romacs-agent-claude-history--prompt line text (romacs-agent-transcript-attributed-p send) t)
        (list (romacs-agent-transcript-unknown id text (romacs-agent-transcript-time stamp))))))

(defun romacs-agent-claude-history--output (line text)
  "Read command output in LINE after checking senders.  Return nil for input.
Without rowSource, only a complete wrapper identifies output.  A local
child with an unfamiliar wrapper still has text worth showing."
  (let ((source (gethash "rowSource" line))
        (case-fold-search nil))
    (when (and (not (gethash "promptSource" line))
               (not (gethash "turnAttributionKey" line))
               (or (not source) (and (equal source "local") (stringp (gethash "parentUuid" line))))
               (string-match-p "\\`[ \t\n]*<local-command-" text))
      (let ((body (when (string-match (concat "\\`[ \t\n]*<local-command-\\(stdout\\|stderr\\)>"
                                              "\\(\\(?:.\\|\n\\)*\\)</local-command-\\1>[ \t\n]*\\'") text)
                    (match-string 2 text))))
        (cond
         ((and body (not (string-match-p "</?local-command-" body))) (string-trim body))
         (source
          (romacs-agent--unread 'claude "user")
          (string-join (split-string text "</?local-command-[^>\n]+>" t "[ \t\n]+") "\n")))))))

(defun romacs-agent-claude-history--user (line turn &optional requests)
  "Project a Claude user LINE in TURN, checking REQUESTS before text heuristics.
Return `empty' for a command with no output, nil for a missed record."
  (let* ((content (map-nested-elt line '("message" "content")))
         (stamp (gethash "timestamp" line))
         (case-fold-search nil)
         (send (and requests (gethash (gethash "uuid" line) requests)))
         (attributed (romacs-agent-transcript-attributed-p send))
         (text (romacs-agent-transcript-body content)))
    (cond
     ((and (vectorp content) (romacs-agent--claude-tool-result-p content))
      (romacs-agent--claude-user-events line (romacs-agent--value (gethash "parent_tool_use_id" line)) nil))
     ((and text (gethash "mergedSendUuids" line)) (romacs-agent-claude-history--input line text))
     ((when-let* (text ((or (not attributed) (plist-get send :slash)))
                  (command (romacs-agent-claude-history--command text)))
        (romacs-agent-claude-history--input line command t)))
     ((romacs-agent-claude-history--prompt line text attributed))
     ((or (not text) (string-empty-p text))
      (romacs-agent--unread 'claude "user")
      (list (list :type 'status :text "[No text]")))
     ((or (romacs-agent-claude-history--origin-kind line) (equal (gethash "promptSource" line) "system"))
      (list (list :type 'status :text text)))
     ((romacs-agent-claude-history--interrupted-p line content text)
      (list (list :type 'done :error t :interrupted t :reason text
                  :duration (romacs-agent-transcript-duration turn stamp))))
     ((when-let* ((output (romacs-agent-claude-history--output line text)))
        (if (string-empty-p output) 'empty (list (list :type 'status :text output)))))
     (t (romacs-agent-claude-history--input line text)))))

(defun romacs-agent-claude-history--close-turn (events turn last provisional)
  "Close TURN at LAST in reverse EVENTS, marking a PROVISIONAL end.
A turn begun above this page ends here only when it showed something."
  (if (or (not turn) (and (eq turn 'above) (not events))) events
    (let ((duration (and (stringp turn) (romacs-agent-transcript-duration turn last))))
      (cons (append (list :type 'done :duration duration)
                    (and provisional (list :provisional t)))
            events))))

(defun romacs-agent-claude-history--hidden-p (line)
  "Skip sidechains and metadata in LINE, except messages from peers."
  (or (eq (gethash "isSidechain" line) t)
      (and (eq (gethash "isMeta" line) t)
           (not (equal (romacs-agent-claude-history--origin-kind line) "peer")))))

(defun romacs-agent-claude-history--events (objects &optional above below requests)
  "Read transcript OBJECTS, optionally tagged by coordinate, as events.
ABOVE and BELOW indicate earlier and later pages.  A turn still open
at the end of the last page closes provisionally."
  (let ((events nil) (turn (and above 'above)) (last nil) (model nil))
    (cl-flet ((close (&optional provisional)
                (setq events (romacs-agent-claude-history--close-turn events turn last provisional)
                      turn nil))
              (emit (event at) (push (if at (append event (list :at at)) event) events)))
      (romacs-agent--each-record 'claude (entry objects)
        (let* ((tagged (and (consp entry) (hash-table-p (cdr entry))))
               (at (and tagged (car entry)))
               (line (if tagged (cdr entry) entry)))
          (cond
           ((not (hash-table-p line)) (push line events))
           ((and tagged (equal (gethash "type" line) "attachment"))
            (dolist (event (romacs-agent-claude-history--queued line requests))
              (emit (cl-list* :steer t event) at)))
           ((romacs-agent-claude-history--hidden-p line))
           (t
            (pcase (gethash "type" line)
              ((and "user" (guard (eq (gethash "isCompactSummary" line) t)))
               (emit (romacs-agent--claude-summary (map-nested-elt line '("message" "content"))) at))
              ("user"
               (let ((batch (romacs-agent-claude-history--user line turn requests)))
                 (unless batch (romacs-agent--unread 'claude "user"))
                 (unless (eq batch 'empty)
                   (pcase (plist-get (car batch) :type)
                     ('done (setq turn nil))
                     ((or 'meta 'input 'arrival) (close) (setq turn (gethash "timestamp" line))))
                   (dolist (event batch) (emit event at)))))
              ("assistant"
               (let* ((message (gethash "message" line))
                      (name (and (hash-table-p message) (gethash "model" message)))
                      (parent (romacs-agent--value (gethash "parent_tool_use_id" line))))
                 (when (and (stringp name) (not (equal name model)) (not (string-prefix-p "<" name)))
                   (setq model name)
                   (push (list :type 'meta :model name) events))
                 (dolist (event (romacs-agent--claude-message-events message parent nil (gethash "isApiErrorMessage" line)))
                   (emit event at)))))
            (setq last (or (gethash "timestamp" line) last))))))
      (unless below (close t)))
    (nreverse events)))

(defun romacs-agent-claude-history--user-ids (objects)
  "Index user send ids on a page of tagged OBJECTS, including merged sends."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (entry objects seen)
      (let ((line (cdr entry)))
        (when (and (hash-table-p line) (equal (gethash "type" line) "user"))
          (puthash (gethash "uuid" line) t seen)
          (when-let* ((merged (gethash "mergedSendUuids" line)) ((vectorp merged)))
            (mapc (lambda (id) (puthash id t seen)) merged)))))))

(defun romacs-agent-claude-history--page-entry (entry seen)
  "Keep a queued prompt in ENTRY unless its send is already in SEEN.
The pager only passes attachments with a prompt body and a source id.
Prefer user records anywhere on this page.  No transcript sampled had
both forms of one send.  We do not scan other pages for duplicates."
  (let ((line (cdr entry)))
    (if (not (and (hash-table-p line) (equal (gethash "type" line) "attachment"))) entry
      (let ((id (gethash "source_uuid" (gethash "attachment" line))))
        (unless (gethash id seen)
          (puthash id t seen)
          entry)))))

(defun romacs-agent-claude-history--page-records (items)
  "The send ids and deduplicated records of Claude page ITEMS."
  (let* ((objects (romacs-agent-transcript-page items))
         (seen (romacs-agent-claude-history--user-ids objects))
         (records (delq nil (mapcar (lambda (entry) (romacs-agent-claude-history--page-entry entry seen)) objects))))
    (cons (hash-table-keys seen) records)))

(provide 'romacs-agent-claude-history)
;;; romacs-agent-claude-history.el ends here
