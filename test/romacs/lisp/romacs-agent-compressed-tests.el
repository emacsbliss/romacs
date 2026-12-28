;;; romacs-agent-compressed-tests.el --- Archived Codex history -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent)
(require 'romacs-agent-codex)
(require 'romacs-agent-history)
(require 'romacs-agent-handoff)
(require 'romacs-agent-task-read)
(require 'romacs-agent-service-history)

;; zstd of session_meta followed by two synthetic user_message / message pairs.
(defconst romacs-agent-compressed--sample
  (base64-decode-string
   (concat
    "KLUv/WT6AMUFANJJHh1wxc0B7ZoqsmLHyqa0WX6xWM/h4s6Rgd5n/bOuCHhINF4S9xfwVau4VRKRvO"
    "3bchuuLlV08pN8Puy71LWl0791LJ8TrL5lcPLxEVQ9U++qIMrUti8eaBoPABQ+LhgIIYJhICcfy0zy"
    "gZks6HyMe6ZaLtWrk++WNRMXAFIzENgF9NRSJNXOQDDOA0OhcoCoRQerw2QhkCCsK75vCkdpkdojW1"
    "pI2QV9UNkDazspoISphJsMlAEWAFxS")))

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

(ert-deftest romacs-agent-compressed-readers ()
  (romacs-agent-compressed--with
    (let ((item (romacs-agent-history-find 'codex root id)))
      (should (equal (plist-get item :title) "First prompt"))
      (should (equal (plist-get item :path) archive))
      (should (equal (plist-get (romacs-agent-history-first-request 'codex item) :text) "First prompt"))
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
                                   (prin1-to-string (romacs-agent-history-page 'codex handle budget t))))
            (should (equal (plist-get (romacs-agent-history-first-request 'codex item) :text) "First prompt")))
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

(provide 'romacs-agent-compressed-tests)
;;; romacs-agent-compressed-tests.el ends here
