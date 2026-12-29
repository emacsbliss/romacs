;;; romacs-agent-test-rollout.el --- Synthetic archived history -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'romacs-agent)
(require 'romacs-agent-codex)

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

(provide 'romacs-agent-test-rollout)
;;; romacs-agent-test-rollout.el ends here
