;;; romacs-agent-compressed-read-tests.el --- Archived Codex history -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-test-rollout)
  (require 'romacs-agent-test-ring)
  (require 'romacs-agent-test-stored))
(require 'romacs-agent)
(require 'romacs-agent-codex)
(require 'romacs-agent-history)
(require 'romacs-agent-handoff)
(require 'romacs-agent-task-read)
(require 'romacs-agent-service-history)

(require 'romacs-agent-renew)
(require 'romacs-agent-service)
(require 'romacs-agent-claude)

(defun romacs-agent-compressed--renew (session switch)
  "Try SESSION's renewal or SWITCH with its worker run inline in batch."
  (let ((romacs-agent-providers '(("claude" :harness claude :enabled t)))
        (deadline (+ (float-time) 5)) result launched)
    (cl-letf (((symbol-function 'isolate-spawn)
               (lambda (fn &rest args) (list (apply fn (seq-take-while (lambda (a) (not (keywordp a))) args)))))
              ((symbol-function 'isolate-on-done) (lambda (future callback) (funcall callback future)))
              ((symbol-function 'isolate-await) #'car)
              ((symbol-function 'romacs-agent--relaunch) (lambda (&rest _) (setq launched t)))
              ((symbol-function 'romacs-agent--launch) (lambda (&rest _) (setq launched t)))
              ((symbol-function 'romacs-agent--line) (lambda (&rest _) (setq launched t))))
      (let ((then (lambda (value) (setq result value))))
        (if switch (romacs-agent-switch-harness session "claude" nil nil nil then)
          (romacs-agent-renew session nil then)))
      (while (and (not launched) (not result) (< (float-time) deadline)) (accept-process-output nil 0.02))
      (should-not launched)
      (should (string-search "The conversation is unchanged" (plist-get result :error)))
      (plist-get result :error))))

(ert-deftest romacs-agent-compressed-read-refuses-loss ()
  (dolist (broken '(cache archive))
    (dolist (switch '(nil t))
      (ert-info ((format "%s switch=%s" broken switch))
        (romacs-agent-compressed--with
          (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
                (romacs-agent--sessions (make-hash-table :test #'equal)))
            (setenv "XDG_STATE_HOME" root)
            (setq session (romacs-agent--create :id id :provider "codex" :harness 'codex :harness-session id
                                               :config-dir root :cwd root :title "Saved" :state 'idle :turns 2))
            (romacs-agent--manifest session nil)
            (with-temp-file (expand-file-name "host.json" (romacs-agent-dir session)) (insert "{\"ring\":true}"))
            (with-temp-file (if (eq broken 'archive) archive (expand-file-name "cache" root)) (insert "bad"))
            (should-not (string-search "/clear" (romacs-agent-compressed--renew session switch)))
            (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 1))))))))

(ert-deftest romacs-agent-compressed-read-refuses-lost-import ()
  "A stopped ring host has no logEnd, but its import still promises a prefix."
  (dolist (state '(gone short))
    (romacs-agent-compressed--with
      (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
            (romacs-agent--sessions (make-hash-table :test #'equal)))
        (setenv "XDG_STATE_HOME" root)
        (cl-letf (((symbol-function 'romacs-agent--argv) #'ignore)
                  ((symbol-function 'romacs-agent--launch-attempt)
                   (lambda (s _launch) (romacs-agent--manifest s nil))))
          (setq session (romacs-agent--import-create "saved" 'codex id archive root "Saved" "codex" root nil)))
        (setf (romacs-agent-state session) 'ended)
        (with-temp-file (expand-file-name "host.json" (romacs-agent-dir session)) (insert "{\"ring\":true}"))
        (delete-file archive)
        (when (eq state 'short)
          (with-temp-file plain
            (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Only a fragment\"}}\n")))
        (should (zerop (romacs-agent-turns session)))
        (let ((reason (romacs-agent-compressed--renew session t)))
          (should (string-search (if (eq state 'gone) "not found" "shorter") reason))
          (should (string-search "/clear" reason)))
        (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 1))))))

(ert-deftest romacs-agent-compressed-read-unsized-import ()
  "A manifest written without a size can still supply a switch."
  (romacs-agent-compressed--with
    (let ((romacs-agent--sessions (make-hash-table :test #'equal)))
      (setenv "XDG_STATE_HOME" root)
      (setq session (romacs-agent--create :id "saved" :provider "codex" :harness 'codex :harness-session id
                                         :config-dir root :cwd root :title "Saved" :state 'ended
                                         :imported (list :path plain)))
      (romacs-agent--manifest session nil)
      (with-temp-file (expand-file-name "host.json" (romacs-agent-dir session)) (insert "{\"ring\":true}"))
      (let ((answer (romacs-agent-renew--thread (romacs-agent-dir session) 0)))
        (should (null (car answer)))
        (should (cadr answer))))))

(defun romacs-agent-compressed-read--turn (seq)
  "One journal prompt numbered SEQ."
  (format (concat "{\"seq\":%d,\"in\":{\"method\":\"turn/start\",\"romacsRequest\":%d,"
                  "\"params\":{\"input\":[{\"type\":\"text\",\"text\":\"Turn %d\"}]}}}\n") seq seq seq))

(defun romacs-agent-compressed-read--order (text)
  "Read turn and gap order from TEXT."
  (let ((at 0) out)
    (while (string-match "Turn [0-9]+\\|Gap in history" text at)
      (push (match-string 0 text) out)
      (setq at (match-end 0)))
    (nreverse out)))

(ert-deftest romacs-agent-compressed-read-fallback ()
  "Compare chat through Earlier with beta's plain or absent log."
  (let (wrong)
    (pcase-dolist (`(,first ,last ,state ,expected)
                   '((codex agy live ("Turn 1" "Turn 2"))
                     (codex agy notes ("Turn 1"))
                     (codex codex empty ("Turn 1" "Turn 2" "Turn 3"))
                     (codex codex split-gone ("Turn 1"))
                     (codex codex split-bad ("Turn 1" "Gap in history"))
                     (codex codex gone ("Turn 1" "Turn 2" "Turn 3"))
                     (codex codex broken ("Turn 1" "Turn 2" "Turn 3" "Gap in history"))
                     (claude codex empty ("Turn 1"))
                     (claude codex broken ("Turn 1" "Turn 2" "Turn 3" "Gap in history"))))
      (romacs-agent-compressed--with
        (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
              (older "22222222-2222-4222-8222-222222222222")
              (live (eq last 'agy)))
          (setf (romacs-agent-dir session) root (romacs-agent-harness session) last
                (romacs-agent-seq session) 9 (romacs-agent-state session) (if live 'running 'ended))
          (romacs-agent--set-segments session (list (list :harness first :id older :config-dir root)))
          (when (memq state '(split-gone split-bad))
            (let ((middle "33333333-3333-4333-8333-333333333333"))
              (romacs-agent--record-segment session first root middle)
              (when (eq state 'split-bad)
                (with-temp-file (string-replace id middle archive) (insert "corrupt")))))
          (romacs-agent--record-segment session last root id)
          (romacs-agent-compressed-read--sources root (string-replace id older plain) older first live state)
          (delete-file archive)
          (pcase state
            ((or 'empty 'split-gone 'split-bad) (with-temp-file plain))
            ('broken (with-temp-file archive (insert "corrupt"))))
          (cl-letf (((symbol-function 'romacs-agent--live-host-p) (lambda (_) live))
                    ((symbol-function 'romacs-agent--ring-host-p) #'ignore))
            (setq chat (romacs-agent-log-chat session))
            (with-current-buffer chat
              (cl-loop repeat 8 while romacs-agent-log--from do (romacs-agent-log-earlier))
              (let ((actual (romacs-agent-compressed-read--order (buffer-string)))
                    (count (gethash '(codex "unreadable") romacs-agent--audit-counts 0)))
                (unless (and (equal expected actual) (= count (if (memq state '(broken split-bad)) 1 0)))
                  (push (list first last state actual count) wrong))))))))
    (should-not wrong)))

(defun romacs-agent-compressed-read--sources (root plain older first live state)
  "Write the older log and a journal covering only one of its turns."
  (with-temp-file (expand-file-name "manifest.json" root)
    (insert (format "{\"startHarness\":\"%s\"}" first)))
  (make-directory (expand-file-name "projects/setup" root) t)
  (with-temp-file (if (eq first 'claude) (expand-file-name (concat "projects/setup/" older ".jsonl") root)
                    plain)
    (dotimes (i (if live 1 3))
      (insert (format (if (eq first 'claude)
                          "{\"type\":\"user\",\"message\":{\"content\":\"Turn %d\"}}\n"
                        "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Turn %d\"}}\n")
                      (1+ i)))))
  (with-temp-file (expand-file-name "journal.jsonl" root)
    (if live
        (progn
          (insert "{\"seq\":5,\"note\":{\"type\":\"run\",\"harness\":\"agy\"}}\n")
          (when (eq state 'live)
            (insert "{\"seq\":6,\"in\":{\"method\":\"session/prompt\",\"romacsRequest\":2,"
                    "\"params\":{\"prompt\":[{\"type\":\"text\",\"text\":\"Turn 2\"}]}}}\n")))
      (insert (format "{\"seq\":1,\"note\":{\"type\":\"run\",\"harness\":\"%s\"}}\n" first)
              (if (eq first 'claude)
                  "{\"seq\":2,\"in\":{\"type\":\"user\",\"romacsRequest\":1,\"message\":{\"role\":\"user\",\"content\":\"Turn 1\"}}}\n"
                (string-replace "Turn 2" "Turn 1" (romacs-agent-compressed-read--turn 2)))))))

(ert-deftest romacs-agent-compressed-read-switched-to-agy ()
  "An ended session still has its SQLite turns when no log gives a page."
  (romacs-agent-test-with-store
    (romacs-agent-compressed--with
      (delete-file archive)
      (with-temp-file plain)
      (setf (romacs-agent-dir session) root (romacs-agent-state session) 'ended
            (romacs-agent-harness session) 'agy (romacs-agent-harness-session session) "new")
      (romacs-agent--record-segment session 'agy root "new")
      (with-temp-file (expand-file-name "manifest.json" root)
        (insert "{\"startHarness\":\"codex\"}"))
      (romacs-agent-test-old-records
       session (list "{\"seq\":1,\"note\":{\"type\":\"run\",\"harness\":\"codex\"}}"
                     (romacs-agent-compressed-read--turn 2)))
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat (should (string-search "Turn 2" (buffer-string)))))))

(ert-deftest romacs-agent-compressed-read-import-prefix ()
  "A restored plain log can have more turns than its imported prefix."
  (romacs-agent-compressed--with
    (let ((prefix "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Imported words\"}}\n"))
      (with-temp-file plain
        (insert prefix "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Later words\"}}\n"))
      (setf (romacs-agent-imported session) (list :path archive :size (length prefix)))
      (let ((brief (prin1-to-string (romacs-agent-handoff-native-items session))))
        (should (string-search "Imported words" brief))
        (should (string-search "Later words" brief)))
      (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
        (with-temp-file plain)
        (should-error (romacs-agent-handoff-native-items session) :type 'romacs-agent-history-unreadable)
        (delete-file plain))
      (setf (romacs-agent-id session) "saved" (romacs-agent-harness-session session) nil)
      (should-not (romacs-agent-handoff-native-items session))
      (setf (romacs-agent-harness-session session) "new-thread")
      (romacs-agent--record-segment session 'codex root "new-thread")
      (should-not (romacs-agent-handoff-native-items session)))))

(ert-deftest romacs-agent-compressed-read-journal-beside-gap ()
  "A log failure cannot stand in for the words still held in a journal."
  (dolist (whole '(nil t))
    (dolist (fault '(archive cache))
      (romacs-agent-compressed--with
        (setf (romacs-agent-dir session) root (romacs-agent-seq session) 2
              (romacs-agent-options session) '(:parent "parent") (romacs-agent-state session) 'ended)
        (with-temp-file (expand-file-name "journal.jsonl" root)
          (when whole (insert "{\"seq\":1,\"note\":{\"type\":\"run\",\"harness\":\"codex\"}}\n"))
          (insert "{\"seq\":2,\"in\":{\"method\":\"turn/start\",\"romacsRequest\":1,"
                  "\"params\":{\"input\":[{\"type\":\"text\",\"text\":\"Kept words\"}]}}}\n"))
        (with-temp-file (if (eq fault 'archive) archive (expand-file-name "cache" root)) (insert "bad"))
        (when (eq fault 'cache)
          (setf (romacs-agent-imported session) (list :path plain :size 1)))
        (dolist (reader '(chat task remote))
          (ert-info ((format "%s whole=%s %s" reader whole fault))
            (let* ((romacs-agent--audit-counts (make-hash-table :test #'equal))
                   (text (pcase reader
                           ('chat (let ((romacs-agent-log--journal-budget '(1 65 65)))
                                    (setq chat (romacs-agent-log-chat session))
                                    ;; Reloading the manifest rebuilds the same import.
                                    (setf (romacs-agent-imported session) (copy-sequence (romacs-agent-imported session)))
                                    (with-current-buffer chat
                                      (cl-loop repeat 5 while romacs-agent-log--from do (romacs-agent-log-earlier))
                                      (buffer-string))))
                           ('task (json-serialize (gethash "items" (romacs-agent-task-read session (romacs-mcp--object)))))
                           ('remote (romacs-agent-compressed-read--remote-text session)))))
              (let ((at (string-search "Kept words" text)))
                (should at)
                (should-not (string-search "Kept words" text (1+ at))))
              ;; A complete journal is served directly on the remote path.
              (unless (and whole (eq reader 'remote))
                (should (string-search "Gap in history" text))
                (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 1))))))))))

(defun romacs-agent-compressed-read--remote-text (session)
  "Read SESSION's last two records over the history service."
  (let ((ops (list :index (list nil) :unit-budget 100000 :live-peer-p #'always
                   :epoch (lambda (_) 1) :adapter #'symbol-name :bounded #'romacs-agent-service--bounded)))
    (json-serialize (gethash "units" (romacs-agent-test-history-read nil ops session 2 nil 3 100)))))

(ert-deftest romacs-agent-compressed-read-older-gap ()
  (romacs-agent-compressed--with
    (with-temp-file archive (insert "bad"))
    (setf (romacs-agent-imported session) (list :path archive :harness 'codex))
    (let ((brief (romacs-agent-handoff-conversation '((:type input :text "Healthy")) session)))
      (should (string-search "Gap in history" (prin1-to-string brief)))
      (should (string-search "Healthy" (prin1-to-string brief))))))

(ert-deftest romacs-agent-compressed-read-evicted ()
  (romacs-agent-compressed--with
    (let ((unpack (symbol-function 'romacs-agent-codex-history--unpack)) (calls 0))
      (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack)
                 (lambda (source)
                   (let ((copy (funcall unpack source)))
                     (when (= 1 (cl-incf calls)) (delete-file copy))
                     copy))))
        (should (string-search "Last reply" (prin1-to-string (romacs-agent-task-read-events session))))
        (should (= 2 calls))))))

(ert-deftest romacs-agent-compressed-read-longer-quit ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-log-chat session))
    (with-current-buffer chat
      (let ((before (buffer-string)) stopped)
        (cl-letf (((symbol-function 'romacs-agent-log-ring-snapshot) (lambda (_) (signal 'quit nil))))
          (condition-case nil
              (romacs-agent-log--redraw-session session (list :after 2 :meta (romacs-mcp--object "seq" 3)))
            (quit (setq stopped t))))
        (should stopped)
        (should (equal (buffer-string) before))))))

(ert-deftest romacs-agent-compressed-read-empty-chat ()
  "A metadata-only transcript and its optional import leave the same note."
  (let (results)
    (dolist (imported '(nil t))
      (romacs-agent-compressed--with
        (delete-file archive)
        (with-temp-file plain (insert "{\"type\":\"session_meta\",\"payload\":{\"id\":\"" id "\"}}\n"))
        (setf (romacs-agent-dir session) root (romacs-agent-state session) 'ended)
        (when imported
          (setf (romacs-agent-imported session)
                (list :harness 'codex :path plain :size (file-attribute-size (file-attributes plain)))))
        (setq chat (romacs-agent-log-chat session))
        (with-current-buffer chat
          (push (how-many "· Codex history unavailable" (point-min) (point-max)) results))))
    (should (equal results '(1 1)))))

(ert-deftest romacs-agent-compressed-read-note-guards ()
  "Only a stopped chat with no rows or Earlier link needs the note."
  (romacs-agent-compressed--with
    (with-temp-file plain
      (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Visible\"}}\n"
              "{\"type\":\"session_meta\",\"payload\":{\"id\":\"" id "\"}}\n"))
    (setq chat (romacs-agent-log-chat session))
    (with-current-buffer chat
      (should (string-search "Visible" (buffer-string)))
      (should-not (string-search "history unavailable" (buffer-string)))
      ;; Only metadata fits. The turn is on the other side of Earlier.
      (let ((romacs-agent-history-page '(1 40 40)))
        (romacs-agent-log--redraw-session session)
        (should romacs-agent-log--from)
        (should-not (string-search "Visible" (buffer-string)))
        (should-not (string-search "history unavailable" (buffer-string))))
      (delete-file plain)
      (let ((coding-system-for-write 'no-conversion))
        (write-region (unibyte-string 40 181 47 253 32 0 1 0 0) nil archive nil 'silent))
      (let ((unpack (symbol-function 'romacs-agent-codex-history--unpack)) live)
        (cl-letf (((symbol-function 'romacs-agent--live-host-p) (lambda (_) live))
                  ((symbol-function 'romacs-agent-codex-history--unpack)
                   (lambda (path) (setq live t) (funcall unpack path))))
          (romacs-agent-log--redraw-session session)
          (should live)
          (should-not (string-search "history unavailable" (buffer-string)))))
      ;; The host has stopped. A narrowing to the draft must not hide the note.
      (save-restriction
        (narrow-to-region (point-max) (point-max))
        (romacs-agent-log--redraw-session session))
      (should (string-search "Codex history unavailable" (buffer-string))))))

(ert-deftest romacs-agent-compressed-read-stale-cursor ()
  (romacs-agent-compressed--with
    (let* ((other "22222222-2222-4222-8222-222222222222")
           (new (string-replace id other plain))
           (ops (list :index (list nil) :unit-budget 100000 :epoch (lambda (_) 1)
                      :adapter #'symbol-name :bounded (lambda (evs _) (vconcat (mapcar #'prin1-to-string evs))))))
      (with-temp-file new
        (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Newest\"}}\n"))
      (romacs-agent--record-segment session 'codex root other)
      (cl-labels ((page (seq)
                    (romacs-agent-service-history-read nil ops session seq nil 3 100))
                  (earlier ()
                    (let ((first (page 0)))
                      (should (string-search "Newest" (json-serialize first)))
                      (1- (gethash "from" first))))
                  (stale (seq)
                    (let ((reply (page seq)))
                      (should (eq (gethash "reset" reply) t))
                      (should (equal (gethash "units" reply) [])))))
        ;; The file vanishes after measurement. Even if it returns before a
        ;; retry of the same request, only a new opening replaces the gap.
        (let ((before (earlier))
              (open (symbol-function 'romacs-agent-history-log-open))
              (moved (concat archive ".moved")))
          (cl-letf (((symbol-function 'romacs-agent-history-log-open)
                     (lambda (&rest args)
                       (rename-file archive moved)
                       (unwind-protect (apply open args) (rename-file moved archive)))))
            (should (string-search "Gap in history" (json-serialize (page before)))))
          (should (string-search "Gap in history" (json-serialize (page before)))))
        (let ((before (earlier)))
          (with-temp-file archive (insert "corrupt"))
          (should (string-search "Gap in history" (json-serialize (page before)))))
        (let ((broken (earlier)) (coding-system-for-write 'no-conversion))
          (write-region romacs-agent-compressed--sample nil archive nil 'silent)
          (should (string-search "Gap in history" (json-serialize (page broken)))))
        (let ((saved (earlier)))
          (should (string-search "First prompt" (json-serialize (page saved))))
          (setf (plist-get ops :index) (list nil))
          (stale saved))
        (let ((saved (earlier)))
          (write-region "{}\n" nil new t 'silent)
          (should (string-search "First prompt" (json-serialize (page saved))))
          (with-temp-file plain (insert "{}\n"))
          (stale saved))))))

(ert-deftest romacs-agent-compressed-read-newer-redraw ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-log-chat session))
    (with-current-buffer chat
      (let ((unpack (symbol-function 'romacs-agent-codex-history--unpack))
            (newer (list :meta (romacs-mcp--object "seq" 3 "logPath" plain "logEnd" 0)
                         :records '((:type error :text "More recent")))))
        (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack)
                   (lambda (path) (romacs-agent-log--redraw-session session newer) (funcall unpack path))))
          (romacs-agent-log--redraw-session session))
        (should (string-search "More recent" (buffer-string)))
        (should-not (string-search "Last reply" (buffer-string)))))))

(ert-deftest romacs-agent-compressed-read-wait-twice ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-log-chat session))
    (with-current-buffer chat
      (let ((snap (list :meta (romacs-mcp--object "seq" 0))))
        (romacs-agent-log--wait)
        (romacs-agent-log-fill-meanwhile session '(:type error :text "No record"))
        (cl-letf (((symbol-function 'romacs-agent-log--go-on) (lambda (&rest _) (romacs-agent-log--wait))))
          (romacs-agent-log--redraw-session session snap))
        (romacs-agent-log--redraw-session session snap)
        (should (= (how-many "No record" (point-min) (point-max)) 1))))))

(ert-deftest romacs-agent-compressed-read-no-turn ()
  (romacs-agent-compressed--with
    (setf (romacs-agent-imported session) (list :path archive :harness 'codex))
    (with-temp-file archive (insert "corrupt"))
    (should-error (romacs-agent-handoff-conversation nil session) :type 'romacs-agent-history-unreadable)
    (delete-file archive)
    (cl-letf (((symbol-function 'romacs-agent-handoff--ring)
               (lambda (_) (list :meta (romacs-mcp--object "logPath" plain "logEnd" 42)))))
      (should-error (romacs-agent-handoff-native-items session t) :type 'romacs-agent-history-unreadable))))

(ert-deftest romacs-agent-compressed-read-clear ()
  (romacs-agent-compressed--with
    (let ((romacs-agent--sessions (make-hash-table :test #'equal)) read submitted)
      (setenv "XDG_STATE_HOME" root)
      (setq session (romacs-agent--create :id id :provider "codex" :harness 'codex :harness-session id
                                         :config-dir root :cwd root :title "Saved" :state 'idle :turns 2))
      (with-temp-file archive (insert "broken"))
      (cl-letf (((symbol-function 'isolate-spawn) (lambda (&rest _) (setq read t)))
                ((symbol-function 'romacs-agent-renew--journal) (lambda (&rest _) (setq submitted t))))
        (romacs-agent-clear-soon session)
        (let ((end (+ (float-time) 3)))
          (while (and (not (or read submitted)) (< (float-time) end)) (accept-process-output nil 0.02)))
        (should-not read)
        (should submitted)))))

(ert-deftest romacs-agent-compressed-read-fallback-quit ()
  (romacs-agent-compressed--with
    (require 'romacs-agent-agy)
    (setq chat (romacs-agent-log-chat session))
    (with-current-buffer chat
      (setf (romacs-agent-harness session) 'agy
            (romacs-agent-dir session) root
            (romacs-agent-imported session) (list :path archive :harness 'codex))
      (romacs-agent--set-segments session nil)
      (let ((before (buffer-string)) stopped)
        (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack) (lambda (_) (signal 'quit nil))))
          (condition-case nil (romacs-agent-log--redraw-session session) (quit (setq stopped t))))
        (should stopped)
        (should (equal before (buffer-string)))))))

(ert-deftest romacs-agent-compressed-read-required ()
  "Each required opening stops at its own failure and counts it once."
  (romacs-agent-compressed--with
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (setenv "XDG_STATE_HOME" root)
      (with-temp-file archive (insert "corrupt"))
      (should-error (romacs-agent-history-find 'codex root id) :type 'user-error)
      (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 1))
      (should-error (romacs-agent--import-create id 'codex id archive root "Test" "codex" root nil) :type 'user-error)
      (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 2))
      (setf (romacs-agent-imported session) (list :path archive :harness 'codex))
      (should-error (romacs-agent-handoff-thread session '((:type gap :text "More omitted")))
                    :type 'romacs-agent-history-unreadable))))

(ert-deftest romacs-agent-compressed-read-open-error ()
  (romacs-agent-compressed--with
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'romacs--harness-log-open) (lambda (&rest _) (error "Open failed"))))
        (should (string-search "Gap in history" (prin1-to-string (romacs-agent-task-read-events session))))
        (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 1))
        (should-error (romacs-agent-handoff-native-items session) :type 'romacs-agent-history-unreadable)
        (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 2))))))

(ert-deftest romacs-agent-compressed-read-reopen ()
  "A lost session or connection restarts Earlier once, never the first page."
  (require 'romacs-agent-remote)
  (romacs-agent-compressed--with
    (let* ((other "22222222-2222-4222-8222-222222222222")
           (rpc (romacs-agent-rpc-make nil (romacs-agent-service--peer-make)))
           (client (romacs-agent-client--make))
           (source (romacs-agent-remote--make :client client))
           (romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-agent-client-session-functions '(romacs-agent-client--followed))
           (opens 0) drawn
           (romacs-agent-client-follow-functions
            (list (lambda (_client _id notice) (when (eq (car notice) 'drawn) (push notice drawn))))))
      (puthash id session romacs-agent--sessions)
      (with-temp-file (string-replace id other plain)
        (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"New turn\"}}\n"))
      (romacs-agent--record-segment session 'codex root other)
      (cl-letf (((symbol-function 'romacs-agent-client-request)
                 (lambda (_ method params then)
                   (funcall then
                            (pcase method
                              ("agents/session.open"
                               (should (<= (cl-incf opens) 3))
                               (romacs-agent-rpc-object "revision" 0 "cursor" (romacs-agent-service--cursor session 0)))
                              ("agents/session.history" (romacs-agent-service--history rpc params)))
                            nil))))
        (romacs-agent-client-follow client id 3 100)
        (dolist (lost '(session connection))
          (let ((from (nth 2 (car drawn))))
            (should (< from 0))
            (if (eq lost 'session)
                (progn (romacs-agent-service--close rpc (romacs-agent-rpc-object "id" id))
                       (with-temp-file archive (insert "corrupt")))
              (setq rpc (romacs-agent-rpc-make nil (romacs-agent-service--peer-make)))
              (let ((coding-system-for-write 'no-conversion))
                (write-region romacs-agent-compressed--sample nil archive nil 'silent)))
            (with-temp-buffer
              (let ((romacs-agent-log--from from) (romacs-agent-remote--earlier (list from)))
                (romacs-agent-client-earlier
                 client id (1- from) 3 100
                 (lambda (answer)
                   (should (equal answer '(reset)))
                   (romacs-agent-remote--earlier-read
                    (current-buffer) source client session romacs-agent-remote--earlier answer)))))))
        (should (= opens 3))
        (should (= (length drawn) 3))
        (dolist (snapshot drawn) (should (string-search "New turn" (prin1-to-string snapshot))))
        (romacs-agent-client-earlier client id (1- (nth 2 (car drawn))) 3 100
                                     (lambda (answer)
                                       (should (string-search "First prompt" (prin1-to-string answer)))
                                       (should-not (string-search "New turn" (prin1-to-string answer)))))))))

(ert-deftest romacs-agent-compressed-read-shift-within-run ()
  "A cursor in a joined run depends on the lengths of its earlier files."
  (romacs-agent-compressed--with
    (let* ((other (expand-file-name "next.jsonl" root))
           (ops (list :index (list nil) :bounded (lambda (evs _) (vconcat (mapcar #'prin1-to-string evs)))))
           (plan (list (list :kind 'paged :harness 'claude :paths (list plain other))))
           (romacs-agent-history-page '(1 65536 65536)))
      (cl-labels ((turn (text) (concat "{\"type\":\"user\",\"message\":{\"content\":\"" text "\"}}\n")))
        (with-temp-file plain (insert (turn "first")))
        (with-temp-file other (insert (turn "second") (turn "last")))
        (cl-letf (((symbol-function 'romacs-agent-history-segment-plan) (lambda (_) plan)))
          (let* ((first (romacs-agent-service-history--log-page ops session nil 0))
                 (earlier (1- (plist-get first :from))))
            (should-not (plist-get (romacs-agent-service-history--log-page ops session nil earlier) :reset))
            (write-region "{}\n" nil plain t 'silent)
            (should (plist-get (romacs-agent-service-history--log-page ops session nil earlier) :reset))))))))

(ert-deftest romacs-agent-compressed-read-missing-import ()
  "A missing plain import says it is gone. A promised Codex prefix is a counted gap."
  (require 'romacs-agent-agy)
  (dolist (case '((claude nil) (codex 42) (claude 42)))
    (ert-info ((format "Import %S" case))
      (romacs-agent-compressed--with
        (delete-file archive)
        (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
          (romacs-agent--set-segments session nil)
          (setf (romacs-agent-harness session) 'agy
                (romacs-agent-dir session) root
                (romacs-agent-imported session) (list :path plain :harness (car case) :size (cadr case)))
          (setq chat (romacs-agent-log-chat session))
          (with-current-buffer chat
            (if (eq (car case) 'codex)
                (progn
                  (should (string-search "Gap in history" (buffer-string)))
                  (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 1)))
              (should (string-search (concat (abbreviate-file-name plain) " is gone") (buffer-string)))
              (should (zerop (hash-table-count romacs-agent--audit-counts))))))))))

(ert-deftest romacs-agent-compressed-read-overlapping-opens ()
  "A late first page cannot replace the next opening's recovered index."
  (romacs-agent-compressed--with
    (let* ((rpc (romacs-agent-rpc-make nil (romacs-agent-service--peer-make)))
           (romacs-agent--sessions (make-hash-table :test #'equal))
           (index (symbol-function 'romacs-agent-service-history--indexed-runs))
           (other "22222222-2222-4222-8222-222222222222")
           newest)
      (puthash id session romacs-agent--sessions)
      (with-temp-file (string-replace id other plain)
        (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Newest\"}}\n"))
      (romacs-agent--record-segment session 'codex root other)
      (with-temp-file archive (insert "corrupt"))
      (cl-labels ((page (seq)
                    (romacs-agent-service--history rpc (romacs-agent-rpc-object "id" id "upto" seq))))
        (cl-letf (((symbol-function 'romacs-agent-service-history--indexed-runs)
                   (lambda (&rest args)
                     (prog1 (apply index args)
                       (let ((coding-system-for-write 'no-conversion))
                         (write-region romacs-agent-compressed--sample nil archive nil 'silent))
                       (cl-letf (((symbol-function 'romacs-agent-service-history--indexed-runs) index))
                         (setq newest (page 0)))))))
          (page 0))
        (should (string-search "Newest" (json-serialize newest)))
        (should (string-search "First prompt" (json-serialize (page (1- (gethash "from" newest))))))))))

(ert-deftest romacs-agent-compressed-read-empty-before-gap ()
  "An empty file occupies no position and must not consume the next run's index."
  (romacs-agent-compressed--with
    (let* ((empty (expand-file-name "empty.jsonl" root))
           (new (expand-file-name "new.jsonl" root))
           (plan (list (list :kind 'paged :harness 'claude :paths (list empty))
                       (list :kind 'paged :harness 'codex :paths (list archive))
                       (list :kind 'paged :harness 'claude :paths (list new))))
           (romacs-agent--audit-counts (make-hash-table :test #'equal))
           (ops (list :index (list nil) :bounded (lambda (evs _) (vconcat (mapcar #'prin1-to-string evs))))))
      (with-temp-file empty)
      (with-temp-file new (insert "{\"type\":\"user\",\"message\":{\"content\":\"Newest\"}}\n"))
      (cl-letf (((symbol-function 'romacs-agent-history-segment-plan) (lambda (_) plan)))
        (let* ((first (romacs-agent-service-history--log-page ops session nil 0))
               (earlier (1- (plist-get first :from))))
          (with-temp-file archive (insert "corrupt"))
          (dotimes (_ 2)
            (should (string-search "Gap in history"
                                   (prin1-to-string (romacs-agent-service-history--log-page ops session nil earlier)))))
          (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 1)))))))

(defun romacs-agent-compressed-read--remote (session)
  "Read SESSION's newest page through the service."
  (let ((ops (list :index (list nil) :unit-budget 100000 :epoch (lambda (_) 1)
                   :adapter #'symbol-name :bounded (lambda (evs _) (vconcat (mapcar #'prin1-to-string evs))))))
    (romacs-agent-service-history-read nil ops session 0 nil 3 100)))

(ert-deftest romacs-agent-compressed-read-sole-failure ()
  "A gap reaches both public task views even when there are no other messages."
  (romacs-agent-compressed--with
    (with-temp-file archive (insert "corrupt"))
    (dolist (args (list (romacs-mcp--object) (romacs-mcp--object "view" "activity")))
      (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
        (let ((page (romacs-agent-task-read session args)))
          (should (string-search "Gap in history" (json-serialize (gethash "items" page))))
          (should (eq (gethash "historyCut" page) t)))
        (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 1))))))

(ert-deftest romacs-agent-compressed-read-zero-byte-archive ()
  "A missing frame is a failure, even though its on-disk size is zero."
  (romacs-agent-compressed--with
    (with-temp-file archive)
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat (should (string-search "Gap in history" (buffer-string))))
      (should (string-search "Gap in history" (json-serialize (romacs-agent-compressed-read--remote session))))
      (should (string-search "Gap in history" (json-serialize (romacs-agent-task-read session (romacs-mcp--object)))))
      (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts 0) 3)))))

(ert-deftest romacs-agent-compressed-read-change-of-form ()
  "Compression may finish after lookup or the reader's first choice of source."
  (romacs-agent-compressed--with
    (let ((copy (romacs-agent-history-path 'codex archive t))
          (romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (dolist (stage '(romacs-agent-history--find-from romacs-agent-history-path))
        (dolist (read '(task remote handoff))
          (ert-info ((format "%s after %s" read stage))
            (copy-file copy plain)
            (let ((original (symbol-function stage)))
              (cl-letf (((symbol-function stage)
                         (lambda (&rest args)
                           (prog1 (apply original args)
                             (when (file-exists-p plain) (delete-file plain))))))
                (let ((reply (pcase read
                               ('task (romacs-agent-task-read session (romacs-mcp--object)))
                               ('remote (romacs-agent-compressed-read--remote session))
                               ('handoff (romacs-agent-handoff-native-items session)))))
                  (should-not (file-exists-p plain))
                  (should (string-search "Last reply" (prin1-to-string reply)))))))))
      (should (zerop (hash-table-count romacs-agent--audit-counts))))))

(ert-deftest romacs-agent-compressed-read-no-file ()
  "No file yet, or gone after lookup, is distinct from a broken archive."
  (romacs-agent-compressed--with
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
          (resolve (symbol-function 'romacs-agent-history-path)))
      (cl-letf (((symbol-function 'romacs-agent-history-path)
                 (lambda (&rest args)
                   (prog1 (apply resolve args) (when (file-exists-p archive) (delete-file archive))))))
        (let ((event (caar (romacs-agent-task-read-events session))))
          (should (eq (plist-get event :type) 'gap))
          (should (string-search "log missing" (plist-get event :text)))))
      (should-not (file-exists-p archive))
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat (should-not (string-search "Gap in history" (buffer-string))))
      (should (equal (gethash "units" (romacs-agent-compressed-read--remote session)) []))
      (should (equal (gethash "items" (romacs-agent-task-read session (romacs-mcp--object))) []))
      (should (zerop (hash-table-count romacs-agent--audit-counts))))))

(ert-deftest romacs-agent-compressed-read-refresh-after-compression ()
  "The previous view's stamp cannot decide which file to read."
  (romacs-agent-compressed--with
    (with-temp-file plain (insert "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Before\"}}\n"))
    (setq view (romacs-agent-history-open (list :harness 'codex :path plain :title "Saved" :id id :cwd root)))
    (with-current-buffer view
      (should (string-search "Before" (buffer-string)))
      (let ((resolve (symbol-function 'romacs-agent-history-path)))
        (cl-letf (((symbol-function 'romacs-agent-history-path)
                   (lambda (&rest args)
                     (prog1 (apply resolve args) (when (file-exists-p plain) (delete-file plain))))))
          (romacs-agent-history-refresh t)))
      (should (string-search "Last reply" (buffer-string)))
      (delete-file archive)
      (romacs-agent-history-refresh t)
      (should (string-search "Last reply" (buffer-string))))))

(ert-deftest romacs-agent-compressed-read-redraw-hole ()
  "A record between the snapshot and the unpack precedes those heard during it."
  (dolist (expired '(nil t))
    (romacs-agent-compressed--with
      (let* ((unpack (symbol-function 'romacs-agent-codex-history--unpack))
             (snap (list :meta (romacs-mcp--object "seq" 5 "state" "running")))
             (text (if expired "Last reply" "Reply six"))
             (six (list :type 'error :text text :seq 6 :last t))
             (seven '(:type error :text "Reply seven" :seq 7 :last t))
             (latest (list :meta (romacs-mcp--object "seq" 7 "firstSeq" (if expired 7 6))
                           :records (if expired (list seven) (list six seven))))
             refresh)
        (setq chat (romacs-agent-log-chat session))
        (with-current-buffer chat
          (romacs-agent-log--wait)
          (setf (romacs-agent-seq session) 6)
          (romacs-agent-log--on-event session six)
          (cl-letf (((symbol-function 'romacs-agent--fetch-ring)
                     (lambda (_ query _wait)
                       (should (equal query '(:after 5 :upto 7)))
                       latest))
                    ((symbol-function 'romacs-agent-log-ring-await)
                     (lambda (_ then) (setq refresh then)))
                    ((symbol-function 'romacs-agent-codex-history--unpack)
                     (lambda (path)
                       (setf (romacs-agent-seq session) 7)
                       (romacs-agent-log--on-event session seven)
                       (romacs-agent-log--on-event session seven)
                       (when expired (setf (romacs-agent-state session) 'detached))
                       (romacs-agent-log--on-event session '(:type error :text "Local notice"))
                       (funcall unpack path))))
            (romacs-agent-log--redraw-session session snap))
          (when expired (should refresh) (funcall refresh latest))
          (dolist (line (list text "Reply seven" "Local notice"))
            (should (= (how-many line (point-min) (point-max)) 1)))
          (should (< (string-search text (buffer-string)) (string-search "Reply seven" (buffer-string))))
          (should (= romacs-agent-log--seq 7))
          (should-not romacs-agent-log--awaited))))))
