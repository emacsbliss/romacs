;;; romacs-agent-compressed-tests.el --- Archived Codex history -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-test-stored))
(require 'romacs-agent)
(require 'romacs-agent-codex)
(require 'romacs-agent-history)
(require 'romacs-agent-handoff)
(require 'romacs-agent-task-read)
(require 'romacs-agent-service-history)

;; A resumed rollout can contain a start with no end. The supervisor must
;; accept that prefix as history. Two synthetic prompt/reply pairs follow.
(defconst romacs-agent-compressed--sample
  (base64-decode-string
   (concat
    "KLUv/WBIAaUGAJLLIh5gS5sDgwZjS2SEhEYEHxPJqXR4g6RGiyVQhuApAQ9XcLBUQZibg4+esCfL4P"
    "To4zreM2VeT42sVqP8hJy4WLqdqdUYwLMlgp6aOnGZVqg5k4AGhJoOFIZhCBSFcbdCuFKmE7EsPayQ"
    "CVMCJj09EsKWvKaH3+6JFvJ+etxClGM1TaRCRzO4p2bK+xAbAFIzENgF9NRSJNXOQDDOA0OhcoAoi6"
    "bWYbIQSBB7Wha4TP6mcJQWUSsTVxcnzBAKQuwkgBKWEg6XnLW1VJDpU+lnKJQT")))

(defmacro romacs-agent-compressed--with (&rest body)
  (declare (indent 0))
  `(let* ((root (make-temp-file "rollouts" t))
          (process-environment (copy-sequence process-environment))
          (file-name-handler-alist nil) ; Write the fixture literally, even with jka-compr loaded.
          (id "11111111-1111-4111-8111-111111111111")
          (plain (expand-file-name (concat "sessions/2026/10/01/rollout-x-" id ".jsonl") root))
          (archive (concat plain ".zst"))
          (session (romacs-agent--make :id id :harness 'codex :title "Saved" :state 'stopped :cwd "/"
                                       :config-dir root :harness-session id))
          chat view)
     (unwind-protect
         (progn
           (setenv "XDG_CACHE_HOME" (expand-file-name "cache" root))
           (romacs-agent--set-segments session (list (list :harness 'codex :id id :config-dir root)))
           (make-directory (file-name-directory plain) t)
           (let ((coding-system-for-write 'no-conversion))
             (write-region romacs-agent-compressed--sample nil archive nil 'silent))
           ,@body)
       (when (buffer-live-p view) (kill-buffer view))
       (when (buffer-live-p chat) (kill-buffer chat))
       (delete-directory root t))))

(ert-deftest romacs-agent-compressed-board ()
  "Find and open an external archive, then prefer its resumed plain sibling."
  (require 'romacs-agent-board)
  (romacs-agent-compressed--with
    (setenv "XDG_STATE_HOME" root)
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
          (romacs-agent-history--descriptions (make-hash-table :test #'equal))
          (romacs-agent-history--listing nil)
          (romacs-agent--sessions (make-hash-table :test #'equal))
          (bad (concat (file-name-directory plain) "rollout-bad.jsonl.zst"))
          (child (string-replace id "22222222-2222-4222-8222-222222222222" archive)))
      (with-temp-file bad (insert "corrupt"))
      ;; A compressed session_meta with thread_source subagent and the same prompt.
      (let ((coding-system-for-write 'no-conversion))
        (write-region
         (base64-decode-string
          (concat "KLUv/QRYBQQAMsgZGoCpOtYaISuodh+7UdIWNwEBj+jwRyMmBEAIRYzvxxx8gGa4"
                  "CD8vX6XMyxBcPhQz1G0RW8T4bqu0cBjwcIySLjT0ywM/Twnj5QOTmQKTmWny52k9"
                  "OU/qDoi+l2svQ80t5uWf70P6SQgALVIWy1YdUuKhszE0BG/JfDQu0AOZqU4l"))
         nil child nil 'silent))
      (cl-letf (((symbol-function 'romacs-agent-history--places)
                 (lambda () (list (list root 'codex "home" root)))))
        (romacs-agent-history-list)
        (let* ((items (romacs-agent-history-items))
               (listing (romacs-agent-board--prepare nil items))
               (rows (romacs-agent-board--listing-rows listing '(:settled t :words ("first" "prompt"))))
               (item (plist-get (cl-find 'history rows :key (lambda (r) (plist-get r :kind))) :item)))
          (should (equal (plist-get item :path) archive))
          (should (equal (plist-get item :id) id))
          (should (equal (plist-get item :cwd) "/"))
          (should (length= items 2))
          (should (equal (plist-get (cl-find 'unreadable items :key (lambda (r) (plist-get r :reason))) :path) bad))
          (should (equal 1 (gethash '(codex "unreadable") romacs-agent--audit-counts)))
          (should-not (file-exists-p (expand-file-name "cache/romacs/rollouts" root)))
          (setq view (romacs-agent-history-open item))
          (with-current-buffer view (should (string-search "Last reply" (buffer-string)))))
        (delete-file bad)
        (with-temp-file plain
          (insert (format "{\"type\":\"session_meta\",\"payload\":{\"id\":\"%s\",\"cwd\":\"/\"}}\n" id)
                  "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Resumed\"}}\n"))
        (set-file-times plain (seconds-to-time 100))
        (romacs-agent-history-list)
        (let ((items (romacs-agent-history-items)))
          (should (length= items 1))
          (should (equal (plist-get (car items) :path) plain))
          (should (equal (plist-get (car items) :title) "Resumed")))))))

(defun romacs-agent-compressed--check-import (resumed)
  "An imported thread switched to Claude stays off the external list."
  (romacs-agent-compressed--with
    (setenv "XDG_STATE_HOME" root)
    (let* ((romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-agent-history--listing nil)
           (romacs-agent-history--descriptions (make-hash-table :test #'equal))
           (saved (if resumed archive plain))
           (other "22222222-2222-4222-8222-222222222222")
           (dir (expand-file-name other (romacs-agent--state-root))))
      (when resumed
        (with-temp-file plain
          (insert (format "{\"type\":\"session_meta\",\"payload\":{\"id\":\"%s\",\"cwd\":\"/\"}}\n" id)
                  "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Resumed\"}}\n")))
      (cl-letf (((symbol-function 'romacs-agent-history--places)
                 (lambda () (list (list root 'codex "home" root)))))
        (should (equal (plist-get (car (romacs-agent-history-list)) :path) (if resumed plain archive)))
        (puthash other (romacs-agent--make :id other :harness 'claude :imported (list :harness 'codex :path saved))
                 romacs-agent--sessions)
        (should-not (romacs-agent-history-items))
        (clrhash romacs-agent--sessions)
        (make-directory dir t)
        (romacs-agent--write-json (expand-file-name "manifest.json" dir)
                                  (romacs-mcp--object "id" other "harness" "claude"
                                                      "imported" (romacs-mcp--object "path" saved)))
        (should-not (romacs-agent-history-list))))))

(ert-deftest romacs-agent-compressed-import-before-compression ()
  (romacs-agent-compressed--check-import nil))

(ert-deftest romacs-agent-compressed-import-before-resume ()
  (romacs-agent-compressed--check-import t))

(ert-deftest romacs-agent-compressed-readers ()
  (romacs-agent-compressed--with
    (let ((item (romacs-agent-history-find 'codex root id)))
      (should (equal (plist-get item :title) "First prompt"))
      (should (equal (plist-get item :path) archive))
      (let ((opening (romacs-agent-history-opening 'codex item)))
        (should (equal (plist-get (romacs-agent-history--request opening) :text) "First prompt")))
      (should (string-search "Last reply" (prin1-to-string (romacs-agent-handoff-native-items session))))
      (should (string-search "Last reply" (prin1-to-string (romacs-agent-task-read-events session))))
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat
        (should (string-search "First prompt" (buffer-string)))
        (should (string-search "Last reply" (buffer-string))))
      (let* ((plan (romacs-agent-history-segment-plan session))
             (runs (romacs-agent-service-history--indexed-runs plan))
             (ops (list :bounded (lambda (events _session) (vconcat (mapcar #'prin1-to-string events)))))
             (page (romacs-agent-service-history--read-transcript ops session runs nil nil -1)))
        (should (= (plist-get (car runs) :end) (plist-get item :size)))
        (should (string-search "Last reply" (prin1-to-string (plist-get page :units))))
        (should (equal (caar (plist-get (car runs) :files)) archive)))
      (setq view (romacs-agent-history-open item))
      (with-current-buffer view (should (string-search "Last reply" (buffer-string))))
      (should-not (file-exists-p plain))
      (write-region "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"Resumed\"}}\n"
                    nil plain nil 'silent)
      (should (equal (romacs-agent-codex-history--find root id) plain))
      (delete-file archive)
      (with-current-buffer view
        (romacs-agent-history-refresh)
        (should (string-search "Resumed" (buffer-string))))
      (should (string-search "Resumed" (prin1-to-string (romacs-agent-task-read-events session)))))))

(ert-deftest romacs-agent-compressed-damaged-neighbour ()
  (romacs-agent-compressed--with
    (let* ((other "22222222-2222-4222-8222-222222222222")
           (new (string-replace id other plain))
           (middle "33333333-3333-4333-8333-333333333333")
           (romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (with-temp-file new
        (insert (format "{\"type\":\"session_meta\",\"payload\":{\"id\":\"%s\",\"cwd\":\"/\"}}\n" other)
                "{\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"New question\"}}\n"))
      (with-temp-file (string-replace id middle archive) (insert "corrupt"))
      (romacs-agent--record-segment session 'codex root middle)
      (setf (romacs-agent-harness-session session) other)
      (romacs-agent--record-segment session 'codex root other)
      (should (string-search "New question" (prin1-to-string (romacs-agent-task-read-events session))))
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat
        (should (string-search "New question" (buffer-string)))
        (should-not (gethash '(codex "unreadable") romacs-agent--audit-counts))
        (romacs-agent-log-earlier)
        (should (string-search "Gap in history" (buffer-string)))
        (romacs-agent-log-earlier)
        (should (= (how-many "First prompt" (point-min) (point-max)) 1))
        (should (= (how-many "New question" (point-min) (point-max)) 1))
        (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 1)))
      (let* ((runs (romacs-agent-service-history--indexed-runs (romacs-agent-history-segment-plan session)))
             (ops (list :bounded (lambda (events _session) (vconcat (mapcar #'prin1-to-string events)))))
             (page (romacs-agent-service-history--read-transcript ops session runs nil nil -1))
             (end (plist-get page :next-end)))
        (should (string-search "New question" (prin1-to-string (plist-get page :units))))
        (should end)
        (let ((gap (romacs-agent-service-history--read-transcript ops session runs end t -1)))
          (should (string-search "Gap in history" (prin1-to-string (plist-get gap :units))))
          (should (plist-get gap :next-end))
          (let ((first (romacs-agent-service-history--read-transcript
                        ops session runs (plist-get gap :next-end) t -1)))
            (should (string-search "First prompt" (prin1-to-string (plist-get first :units))))
            (should-not (plist-get first :next-end))
            (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 2))))))))

(ert-deftest romacs-agent-compressed-changed-after-plan ()
  (romacs-agent-compressed--with
    (copy-file (romacs-agent-history-path 'codex archive t) plain)
    (let ((plan (symbol-function 'romacs-agent-history-segment-plan)))
      (cl-letf (((symbol-function 'romacs-agent-history-segment-plan)
                 (lambda (&rest args) (prog1 (apply plan args) (delete-file plain)))))
        (should (string-search "Last reply" (prin1-to-string (romacs-agent-task-read-events session))))))))

(ert-deftest romacs-agent-compressed-at-native-open ()
  (romacs-agent-compressed--with
    (copy-file (romacs-agent-history-path 'codex archive t) plain)
    (let ((open (symbol-function 'romacs--harness-log-open)))
      (cl-letf (((symbol-function 'romacs--harness-log-open)
                 (lambda (logs harness)
                   (when (file-exists-p plain) (delete-file plain))
                   (funcall open logs harness))))
        (should (string-search "Last reply" (prin1-to-string (romacs-agent-task-read-events session))))))))

(ert-deftest romacs-agent-compressed-empty-rollout ()
  (romacs-agent-compressed--with
    (let ((coding-system-for-write 'no-conversion)
          (romacs-agent--audit-counts (make-hash-table :test #'equal)))
      ;; A complete zstd frame holding zero bytes.
      (write-region (unibyte-string 40 181 47 253 32 0 1 0 0) nil archive nil 'silent)
      (should-error (romacs-agent-task-read-events session) :type 'romacs-agent-history-unreadable)
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat (should (string-search "Gap in history" (buffer-string))))
      (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 1)))))

(ert-deftest romacs-agent-compressed-resumed-before-unpack ()
  (romacs-agent-compressed--with
    (let ((unpack (symbol-function 'romacs-agent-codex-history--unpack))
          (copy (romacs-agent-history-path 'codex archive t)))
      (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack)
                 (lambda (path) (copy-file copy plain) (delete-file archive) (funcall unpack path))))
        (should (string-search "Last reply" (prin1-to-string (romacs-agent-task-read-events session))))))))

(ert-deftest romacs-agent-compressed-archived-sessions-stay-off-board ()
  (romacs-agent-compressed--with
    (let ((dir (expand-file-name "archived_sessions/" root))
          (romacs-agent-history--descriptions (make-hash-table :test #'equal))
          romacs-agent-history--listing)
      (make-directory dir)
      (rename-file archive dir)
      (cl-letf (((symbol-function 'romacs-agent-history--places)
                 (lambda () (list (list root 'codex "home" root)))))
        (should (romacs-agent-history-find 'codex root id))
        (should-not (romacs-agent-history-list))))))

(ert-deftest romacs-agent-compressed-live-boundary ()
  (romacs-agent-compressed--with
    (copy-file (romacs-agent-history-path 'codex archive t) plain)
    (let ((seq 0) records
          (limit (with-temp-buffer
                   (insert-file-contents plain)
                   (goto-char (point-min))
                   (forward-line 4)
                   (1- (point)))))
      (setf (romacs-agent-dir session) root (romacs-agent-provider session) "codex")
      (cl-flet ((out (method &rest params)
                  (push (romacs-mcp--object "seq" (cl-incf seq) "t" 1 "out"
                                            (romacs-mcp--object "method" method "params"
                                                                (apply #'romacs-mcp--object "threadId" id "turnId" "t1" params)))
                        records)))
        (out "turn/started" "turn" (romacs-mcp--object "id" "t1"))
        (out "item/agentMessage/delta" "itemId" "m1" "delta" "Last reply")
        (out "item/completed" "item" (romacs-mcp--object "type" "agentMessage" "id" "m1" "text" "Last reply")))
      (setq records (nreverse records))
      (cl-letf (((symbol-function 'romacs-agent--live-host-p) (lambda (_) t))
                ((symbol-function 'romacs-agent--ring-host-p) (lambda (_) t))
                ((symbol-function 'romacs-agent--fetch-ring)
                 (lambda (_ &optional query _wait)
                   (list :meta (romacs-mcp--object "ring" t "seq" seq "firstSeq" 1 "state" "running"
                                                   "selections" [] "logPath" plain "logEnd" limit)
                         :records (unless (plist-get query :meta-only) records)))))
        (delete-file plain)
        (should-not (romacs-agent-history-bound-plan (romacs-agent-history-segment-plan session) plain 0))
        (setq chat (romacs-agent-log-chat session))
        (with-current-buffer chat
          (dolist (reply '("First reply" "Last reply"))
            (should (= 1 (how-many reply (point-min) (point-max))))))))))

(ert-deftest romacs-agent-compressed-unusable-cache ()
  (romacs-agent-compressed--with
    (let ((romacs-agent--audit-counts (make-hash-table :test #'equal)))
      (with-temp-file (expand-file-name "cache" root) (insert "not a directory"))
      (setq chat (romacs-agent-log-chat session))
      (with-current-buffer chat (should (string-search "Gap in history" (buffer-string))))
      (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 1)))))

(ert-deftest romacs-agent-compressed-short-prefix ()
  "The announced prefix is longer than either readable source."
  (romacs-agent-compressed--with
    (dolist (form '(archive plain))
      (when (eq form 'plain) (copy-file (romacs-agent-history-path 'codex archive t) plain))
      (let ((plan (romacs-agent-history-bound-plan (romacs-agent-history-segment-plan session) plain 9000))
            (romacs-agent--audit-counts (make-hash-table :test #'equal))
            (meta (romacs-mcp--object "logPath" plain "logEnd" 9000)))
        (should (string-search "Gap in history" (prin1-to-string (romacs-agent-log--open-run session (car plan)))))
        (cl-letf (((symbol-function 'romacs-agent-handoff--ring) (lambda (_) (list :meta meta))))
          (let ((items (romacs-agent-handoff-native-items session t)))
            (should (string-search "Gap in history" (prin1-to-string items)))
            (should-not (string-search "Last reply" (prin1-to-string items))))
          (puthash "logEnd" 0 meta)
          (should-not (romacs-agent-handoff-native-items session t)))
        (should (= (gethash '(codex "unreadable") romacs-agent--audit-counts) 2))))))

(ert-deftest romacs-agent-compressed-redraw ()
  "The ring has moved on. While rereading the log, a live event arrives."
  (romacs-agent-compressed--with
    (let ((romacs-agent--sessions (make-hash-table :test #'equal))
          (unpack (symbol-function 'romacs-agent-codex-history--unpack))
          (snap (list :meta (romacs-mcp--object "ring" t "seq" 5 "firstSeq" 1 "state" "running" "selections" []))))
      (puthash id session romacs-agent--sessions)
      (setq chat (romacs-agent-log-chat session))
      (setf (romacs-agent-seq session) 5)
      (with-current-buffer chat
        (cl-letf (((symbol-function 'romacs-agent--live-host-p) (lambda (_) t))
                  ((symbol-function 'romacs-agent--ring-host-p) (lambda (_) t))
                  ((symbol-function 'romacs-agent-log-ring-earlier) (lambda (&rest _) snap))
                  ((symbol-function 'romacs-agent-log-ring-snapshot) (lambda (_) snap)))
          (setq romacs-agent-log--ring (romacs-agent-log-ring-window 1 nil nil))
          (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack)
                     (lambda (path)
                       (setf (romacs-agent-seq session) 6)
                       (with-temp-buffer
                         (romacs-agent-log--on-event session '(:type error :text "Live error" :seq 6 :last t)))
                       (funcall unpack path))))
            (romacs-agent-log--ring-earlier session))
          (should (= (how-many "Live error" (point-min) (point-max)) 1))
          (should (< (string-search "Last reply" (buffer-string)) (string-search "Live error" (buffer-string))))
          (should (= romacs-agent-log--seq 6)))))))

(ert-deftest romacs-agent-compressed-redraw-quit ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-log-chat session))
    (with-current-buffer chat
      (let ((before (buffer-string)) stopped)
        (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack)
                   (lambda (_) (signal 'quit nil))))
          (condition-case nil (romacs-agent-log--ring-earlier session) (quit (setq stopped t))))
        (should stopped)
        (should (equal before (buffer-string)))
        (should (string-search "Last reply" before))))))

(ert-deftest romacs-agent-compressed-corrupt ()
  (romacs-agent-compressed--with
    (dolist (bytes (list "not zstd" (substring romacs-agent-compressed--sample 0 -2)))
      (let ((coding-system-for-write 'no-conversion))
        (write-region bytes nil archive nil 'silent))
      (should-error (romacs-agent-history-find 'codex root id) :type 'user-error)
      (should-error (romacs-agent-task-read-events session) :type 'user-error))))

(ert-deftest romacs-agent-compressed-eviction ()
  "A reader holds its snapshot across eviction. The next open rebuilds it."
  (romacs-agent-compressed--with
    (let* ((item (romacs-agent-history-find 'codex root id))
           (budget '(1 65536 65536))
           (opened (romacs-agent-history-open-page 'codex item budget))
           (handle (cdr opened))
           (copy (romacs-agent-history-path 'codex archive t)))
      (should handle)
      (unwind-protect
          (progn
            (delete-file copy)
            (should (string-search "First prompt"
                                   (prin1-to-string (romacs-agent-history-page 'codex handle :budget budget :below t))))
            (let ((opening (romacs-agent-history-opening 'codex item)))
              (should (equal (plist-get (romacs-agent-history--request opening) :text) "First prompt"))))
        (romacs-agent-history-close handle)))))

(ert-deftest romacs-agent-compressed-before-open ()
  "An eviction before the first read must not silently lose a segment."
  (romacs-agent-compressed--with
    (let ((plan (romacs-agent-history-segment-plan session))
          (missing (expand-file-name "evicted" root)))
      (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack) (lambda (_) missing)))
        (should-error (romacs-agent-service-history--indexed-runs plan) :type 'user-error)
        (should-error (romacs-agent-history-find 'codex root id) :type 'user-error)
        (should-error (romacs-agent-history-open-run (car plan)) :type 'user-error)))))

(ert-deftest romacs-agent-compressed-cancel ()
  "A quit or a closed reader stops even a worker waiting for the cache lock."
  (romacs-agent-compressed--with
    (dolist (action '(quit close))
      (let ((reader (generate-new-buffer " *reader*"))
            (spawn (symbol-function 'make-process))
            worker)
        (unwind-protect
            (with-current-buffer reader
              ;; Stand in for a process waiting indefinitely, without a race against a small frame.
              (cl-letf (((symbol-function 'make-process)
                         (lambda (&rest args)
                           (setq worker (apply spawn (plist-put args :command (list "cat"))))))
                        ((symbol-function 'accept-process-output)
                         (lambda (&rest _)
                           (if (eq action 'quit) (signal 'quit nil) (kill-buffer reader)))))
                (should (eq 'cancelled
                            (condition-case nil (romacs-agent-history-find 'codex root id)
                              (quit 'cancelled))))
                (should worker)
                (should-not (process-live-p worker))))
          (when (and worker (process-live-p worker)) (delete-process worker))
          (when (buffer-live-p reader) (kill-buffer reader)))))))

(defun romacs-agent-compressed--switched-chat (session root id)
  "Open SESSION on a Claude segment after the earlier Codex archive."
  (let ((file (expand-file-name (concat "projects/sample/" id ".jsonl") root)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert "{\"type\":\"user\",\"message\":{\"content\":\"Later prompt\"}}\n")))
  (setf (romacs-agent-harness session) 'claude)
  (romacs-agent--set-segments session (list (list :harness 'codex :id id :config-dir root)
                                            (list :harness 'claude :id id :config-dir root)))
  (romacs-agent-log-chat session))

(defun romacs-agent-compressed--quit-opening (action)
  "Quit ACTION in the real worker wait, while another process holds the cache."
  (let* ((cache (expand-file-name "romacs/rollouts" (xdg-cache-home)))
         (wait (symbol-function 'accept-process-output))
         (inhibit-quit nil)
         worker)
    (make-directory cache t)
    (set-file-modes cache #o700)
    (with-temp-buffer
      (let ((locker (make-process
                     :name "cache-lock" :buffer (current-buffer) :connection-type 'pipe :noquery t
                     :command (list "python3" "-c" "import fcntl, os, sys
fd = os.open(sys.argv[1], os.O_RDONLY)
fcntl.flock(fd, fcntl.LOCK_EX)
print('ready', flush=True)
sys.stdin.read(1)" cache)))
            (deadline (+ 5 (float-time))))
        (unwind-protect
            (progn
              (while (and (zerop (buffer-size)) (process-live-p locker) (< (float-time) deadline))
                (accept-process-output locker 0.02))
              (should (string-search "ready" (buffer-string)))
              (cl-letf (((symbol-function 'accept-process-output)
                         (lambda (process &rest args)
                           (prog1 (apply wait process args)
                             (unless worker
                               (setq worker process)
                               (delete-process locker)
                               (setq quit-flag t)
                               (unwind-protect (romacs--maybe-quit) (setq quit-flag nil)))))))
                (should (eq 'cancelled (condition-case nil (funcall action) (quit 'cancelled)))))
              (should worker)
              (should-not (process-live-p worker)))
          (setq quit-flag nil)
          (when (process-live-p locker) (delete-process locker)))))))

(ert-deftest romacs-agent-compressed-earlier-quit ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-compressed--switched-chat session root id))
    (romacs-agent-compressed--quit-opening (lambda () (with-current-buffer chat (romacs-agent-log-earlier))))
    (with-current-buffer chat
      (should (string-search "Later prompt" (buffer-string)))
      (should-not (string-search "First prompt" (buffer-string)))
      (romacs-agent-log-earlier)
      (should (string-search "First prompt" (buffer-string))))))

(defun romacs-agent-compressed--overlap (action &optional during)
  "Start ACTION again while the first read waits at DURING or for its worker."
  (let* ((during (or during 'romacs-agent-codex-history--unpack))
         (original (symbol-function during)) nested)
    (cl-letf (((symbol-function during)
               (lambda (&rest args)
                 (unless nested (setq nested t) (funcall action))
                 (apply original args))))
      (funcall action))
    (should nested)
    (should (= 1 (how-many "First prompt" (point-min) (point-max))))))

(ert-deftest romacs-agent-compressed-earlier-overlap ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-compressed--switched-chat session root id))
    (with-current-buffer chat (romacs-agent-compressed--overlap #'romacs-agent-log-earlier))))

(ert-deftest romacs-agent-compressed-earlier-enrichment-overlap ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-compressed--switched-chat session root id))
    (with-current-buffer chat
      (romacs-agent-compressed--overlap #'romacs-agent-log-earlier #'romacs-agent-history-enrich-page))))

(ert-deftest romacs-agent-compressed-refresh-overlap ()
  (romacs-agent-compressed--with
    (setq view (romacs-agent-history-open (romacs-agent-history-find 'codex root id)))
    (with-current-buffer view
      (romacs-agent-compressed--overlap (lambda () (romacs-agent-history-refresh t))))))

(ert-deftest romacs-agent-compressed-refresh-quit ()
  (romacs-agent-compressed--with
    (setq view (romacs-agent-history-open (romacs-agent-history-find 'codex root id)))
    (let ((before (with-current-buffer view (buffer-string))))
      (romacs-agent-compressed--quit-opening (lambda () (with-current-buffer view (romacs-agent-history-refresh t))))
      (with-current-buffer view (should (equal before (buffer-string)))))))

(ert-deftest romacs-agent-compressed-refresh-failure ()
  (romacs-agent-compressed--with
    (setq view (romacs-agent-history-open (romacs-agent-history-find 'codex root id)))
    (with-current-buffer view
      (let ((before (buffer-string)))
        (should (string-search "Last reply" before))
        (with-temp-file archive (insert "corrupt"))
        (should-error (romacs-agent-history-refresh) :type 'user-error)
        (should (equal before (buffer-string)))))))

(ert-deftest romacs-agent-compressed-id-day ()
  (romacs-agent-compressed--with
    (let* ((thread "019b0000-0000-7000-8000-000000000000")
           (day (romacs-agent-codex-history--day thread))
           (file (expand-file-name (concat "sessions/" day "/rollout-x-" thread ".jsonl.zst") root))
           (expand (symbol-function 'file-expand-wildcards)))
      (make-directory (file-name-directory file) t)
      (rename-file archive file)
      (cl-letf (((symbol-function 'file-expand-wildcards)
                 (lambda (pattern &rest args)
                   (should-not (string-search "sessions/*" pattern))
                   (apply expand pattern args))))
        (should (equal file (romacs-agent-codex-history--find root thread)))))))

(ert-deftest romacs-agent-compressed-resume-during-open ()
  (romacs-agent-compressed--with
    (let ((unpack (symbol-function 'romacs-agent-codex-history--unpack)))
      (cl-letf (((symbol-function 'romacs-agent-codex-history--unpack)
                 (lambda (source)
                   (prog1 (funcall unpack source)
                     (with-temp-file plain (insert "resumed"))))))
        (should (equal plain (romacs-agent-history-path 'codex archive t))))
      (should (equal plain (romacs-agent-history-path 'codex archive)))
      (should (equal plain (romacs-agent-codex-history--find root id))))))

(defun romacs-agent-compressed--resume (session plain copy outcome)
  "Run the actual supervisor. Stand in only for Codex's resume OUTCOME."
  (let* ((reply (json-serialize
                 (romacs-mcp--object "id" "thread/resume:1" "result"
                                     (romacs-mcp--object "thread" (romacs-mcp--object "path" plain "id" "thread")))))
         (argv (pcase outcome
                 ('silent '("cat"))
                 ('refused '("sh" "-ec" "echo '{\"id\":\"thread/resume:1\",\"error\":{\"message\":\"Refused\"}}'; exec cat"))
                 ('restored (list "sh" "-ec" "cp \"$1\" \"$2\"; echo \"$3\"; exec cat" "codex" copy plain reply))))
         (command (romacs-agent--host-command session argv nil nil))
         (host (make-process :name "archive-host" :command command :connection-type 'pipe
                             :noquery t :sentinel #'ignore))
         ;; The run note is first. A resume reply, if any, follows.
         (expected (if (eq outcome 'silent) 1 2))
         (deadline (+ 5 (float-time))) meta)
    (unwind-protect
        (progn
          (while (and (process-live-p host) (< (float-time) deadline)
                      (not (and meta (>= (gethash "seq" meta) expected))))
            (accept-process-output host 0.02)
            (when (file-exists-p (romacs-agent-host-socket session))
              (setq meta (plist-get (romacs-agent--fetch-ring session) :meta))))
          (should (>= (gethash "seq" meta) expected))
          (should (member "--ring" command))
          (should-not (member "--log" command))
          (if (eq outcome 'restored)
              (progn
                (should (equal plain (gethash "logPath" meta)))
                (should (equal (gethash "logEnd" meta) (file-attribute-size (file-attributes plain))))
                (should (equal (cadr (member "--log" (romacs-agent--host-command session argv nil nil))) plain)))
            (should-not (romacs-agent--value (gethash "logPath" meta)))
            (should (eql (gethash "logEnd" meta) 0)))
          (when (eq outcome 'restored)
            ;; Codex compresses a quiet log while the supervisor is still live.
            (delete-file plain)
            (should (equal (gethash "logEnd" meta)
                           (gethash "logEnd" (plist-get (romacs-agent--fetch-ring session) :meta)))))
          (let ((handoff (romacs-agent-handoff-native-items session t)))
            (should (equal (cl-loop for item in handoff
                                    when (memq (plist-get item :role) '(user assistant))
                                    collect (string-trim (plist-get item :text)))
                           '("First prompt" "First reply" "Last prompt" "Last reply")))))
      (when (process-live-p host) (delete-process host)))))

(defun romacs-agent-compressed--unannounced (outcome)
  (romacs-agent-compressed--with
    (setf (romacs-agent-dir session) root
          (romacs-agent-host-socket session) (expand-file-name "host.sock" root)
          (romacs-agent-provider session) "codex")
    (romacs-agent-compressed--resume session plain nil outcome)))

(ert-deftest romacs-agent-compressed-silent-resume ()
  (romacs-agent-compressed--unannounced 'silent))

(ert-deftest romacs-agent-compressed-refused-resume ()
  (romacs-agent-compressed--unannounced 'refused))

(ert-deftest romacs-agent-compressed-import-and-resume ()
  (romacs-agent-compressed--with
    (setenv "XDG_STATE_HOME" root)
    (let ((romacs-agent--sessions (make-hash-table :test #'equal)))
      (cl-letf (((symbol-function 'romacs-agent--argv) #'ignore)
                ((symbol-function 'romacs-agent--launch-attempt)
                 (lambda (s _launch) (romacs-agent--manifest s nil))))
        (setq session (romacs-agent--import-create "archive" 'codex id archive root "Saved" "codex" root nil)))
      (setf (romacs-agent-host-socket session) (expand-file-name "host.sock" root))
      (let ((copy (romacs-agent-history-path 'codex archive t)))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "manifest.json" (romacs-agent-dir session)))
          (should (string-search archive (buffer-string)))
          (should-not (string-search copy (buffer-string))))
        (romacs-agent-compressed--resume session plain copy 'restored)))))

(defun romacs-agent-compressed--journal (root previous)
  "Write Agy's run note and twelve turns after PREVIOUS stored requests."
  (with-temp-file (expand-file-name "journal.jsonl" root)
    (insert (format "{\"seq\":%d,\"t\":1.0,\"note\":{\"type\":\"run\",\"harness\":\"agy\"}}\n" (1+ previous)))
    (dotimes (n 12)
      (let ((i (+ previous n 1)) (seq (+ previous 1 (* n 3))))
        (insert (format "{\"seq\":%d,\"t\":1.0,\"in\":{\"method\":\"session/prompt\",\"id\":\"session/prompt:%d\",\"romacsRequest\":%d,\"params\":{\"prompt\":[{\"type\":\"text\",\"text\":\"Question %d\"}]}}}\n"
                        (1+ seq) i (1+ i) i)
                (format "{\"seq\":%d,\"t\":1.0,\"out\":{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Answer\"}}}}}\n"
                        (+ seq 2))
                (format "{\"seq\":%d,\"t\":1.0,\"out\":{\"id\":\"session/prompt:%d\",\"result\":{\"stopReason\":\"end_turn\"}}}\n"
                        (+ seq 3) i))))))

(defun romacs-agent-compressed--cancel-prefix (chat)
  "Cancel the import at the start of CHAT's records, then retry it."
  (let ((inhibit-quit nil))
    (romacs-agent-compressed--quit-opening
     (lambda () (with-current-buffer chat (romacs-agent-log-earlier))))
    (with-current-buffer chat
      (should-not (string-search "First prompt" (buffer-string)))
      (romacs-agent-log-earlier)
      (should (= 1 (how-many "First prompt" (point-min) (point-max))))
      (should (= 1 (how-many "Last reply" (point-min) (point-max))))
      (should-not romacs-agent-log--from))))

(defun romacs-agent-compressed--at-import (id root archive)
  "Open the journal of ID in ROOT and page back as far as its imported ARCHIVE."
  (require 'romacs-agent-agy)
  (romacs-agent-compressed--journal root 0)
  (let ((session (romacs-agent--make :id id :harness 'agy :provider "agy" :dir root :cwd root :state 'ended
                                     :imported (list :harness 'codex :path archive))))
    (with-current-buffer (romacs-agent-log-chat session)
      (while romacs-agent-log--transcript (romacs-agent-log-earlier))
      (current-buffer))))

(ert-deftest romacs-agent-compressed-missing-prefix ()
  (romacs-agent-compressed--with
    (delete-file archive)
    (setq chat (romacs-agent-compressed--at-import id root archive))
    (with-current-buffer chat
      (romacs-agent-log-earlier)
      (should (string-match-p "is gone\n\n[^\n]*Question 1\n" (buffer-string))))))

(ert-deftest romacs-agent-compressed-journal-prefix ()
  "Reaching an imported archive from a journal must not mask quit."
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-compressed--at-import id root archive))
    (with-current-buffer chat
      (romacs-agent-compressed--cancel-prefix chat)
      (should (string-match-p "Last reply\n\n[^\n]*Question 1\n" (buffer-string))))))

(ert-deftest romacs-agent-compressed-import-overlap ()
  "The second reader wins. The first discards its page and closes its handle."
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-compressed--at-import id root archive))
    (with-current-buffer chat
      (let ((romacs-agent-history-page '(1 65536 65536))
            (prepare (symbol-function 'romacs-agent-log-prepare-imported))
            (unpack (symbol-function 'romacs-agent-codex-history--unpack))
            nested handles)
        (cl-letf (((symbol-function 'romacs-agent-log-prepare-imported)
                   (lambda (&rest args)
                     (let ((page (apply prepare args)))
                       (push (cadr page) handles)
                       page)))
                  ((symbol-function 'romacs-agent-codex-history--unpack)
                   (lambda (path)
                     (unless nested (setq nested t) (romacs-agent-log-earlier))
                     (funcall unpack path))))
          (romacs-agent-log-earlier))
        (should (and (length= handles 2) (car handles) (cadr handles)))
        (should (= (cadr handles) (car romacs-agent-log--transcript)))
        (should-error (romacs--harness-log-fill (car handles) 'up 1 65536 65536))
        (should (= 1 (how-many "Last reply" (point-min) (point-max))))))))

(defun romacs-agent-compressed--switch (session root id same)
  "Switch SESSION to Agy with the SAME turns or other turns in its Claude log."
  (require 'romacs-agent-renew)
  (require 'romacs-agent-agy)
  (require 'romacs-agent-claude)
  (let ((file (expand-file-name (concat "projects/sample/" id ".jsonl") root))
        (journal (expand-file-name "journal.jsonl" root))
        (romacs-agent-providers '(("agy") ("claude")))
        (target '(:provider "agy" :harness agy)))
    (with-temp-file (expand-file-name "manifest.json" root) (insert "{}"))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (dotimes (i 60)
        (insert (format "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":\"%s %d\"}}\n"
                        (if same "Question" "Other") (1+ i)))))
    (with-temp-file journal
      (dotimes (i 60)
        (insert (format "{\"seq\":%d,\"t\":1.0,\"in\":{\"type\":\"user\",\"romacsRequest\":%d,\"message\":{\"role\":\"user\",\"content\":\"Question %d\"}}}\n"
                        (1+ i) (1+ i) (1+ i)))))
    (romacs-agent-test-import session)
    (romacs-agent-renew--commit-switch session target "next")
    (romacs-agent-renew--switch-to session target)
    (setf (romacs-agent-harness-session session) "next")
    (should (equal (mapcar (lambda (seg) (plist-get seg :harness)) (romacs-agent-segments session))
                   '(claude agy)))
    (romacs-agent-compressed--journal root 60)))

(defun romacs-agent-compressed--stored-turns (same)
  "All stored prompts precede the journal once, regardless of the switch."
  (romacs-agent-test-with-store
    (romacs-agent-compressed--with
      (setq session (romacs-agent--make :id id :harness 'claude :provider "claude" :harness-session id
                                        :dir root :cwd root :config-dir root :state 'ended
                                        :imported (unless same (list :harness 'codex :path archive))))
      (romacs-agent-compressed--switch session root id same)
      (let ((romacs-agent-log-records 10))
        (setq chat (romacs-agent-log-chat session))
        (with-current-buffer chat
          (should (string-search "Question 72" (buffer-string)))
          (cl-loop repeat 30
                   while (and romacs-agent-log--from
                              (or same romacs-agent-log--transcript (numberp romacs-agent-log--from)))
                   do (romacs-agent-log-earlier))
          (should (= 72 (how-many "Question [0-9]+" (point-min) (point-max))))
          (unless same (romacs-agent-compressed--cancel-prefix chat))
          (should-not romacs-agent-log--from)
          (should-error (romacs-agent-log-earlier) :type 'user-error)
          (goto-char (point-min))
          (dotimes (i 72)
            (should (re-search-forward "Question \\([0-9]+\\)" nil t))
            (should (= (1+ i) (string-to-number (match-string 1))))))))))

(ert-deftest romacs-agent-compressed-stored-switch ()
  (romacs-agent-compressed--stored-turns t))

(ert-deftest romacs-agent-compressed-stored-import ()
  (romacs-agent-compressed--stored-turns nil))

(ert-deftest romacs-agent-compressed-segment-enrichment-failure ()
  (romacs-agent-compressed--with
    (setq chat (romacs-agent-compressed--switched-chat session root id))
    (with-current-buffer chat
      (let ((romacs-agent-history-page '(1 65536 65536))
            (page (symbol-function 'romacs-agent-history-page)) handle)
        (cl-letf (((symbol-function 'romacs-agent-history-page)
                   (lambda (harness reader &rest options)
                     (setq handle reader)
                     (apply page harness reader options)))
                  ((symbol-function 'romacs-agent-history-enrich-page)
                   (lambda (&rest _) (user-error "Enrichment failed"))))
          (should-error (romacs-agent-log-earlier) :type 'user-error))
        (should handle)
        (should-error (romacs--harness-log-fill handle 'up 1 65536 65536))
        (romacs-agent-log-earlier)
        (should (string-search "Last reply" (buffer-string)))))))

(ert-deftest romacs-agent-compressed-refresh-replacement-failure ()
  (romacs-agent-compressed--with
    (setq view (romacs-agent-history-open (romacs-agent-history-find 'codex root id)))
    (with-current-buffer view
      (let ((romacs-agent-history-page '(1 65536 65536)) handle)
        (cl-letf (((symbol-function 'romacs-agent-history--replace)
                   (lambda (_session read _stamp)
                     (setq handle (cadr read))
                     (error "Replacement failed"))))
          (should-error (romacs-agent-history-refresh t)))
        (should handle)
        (should-error (romacs--harness-log-fill handle 'up 1 65536 65536))
        (should (string-search "First prompt" (buffer-string)))))))

(provide 'romacs-agent-compressed-tests)
;;; romacs-agent-compressed-tests.el ends here
