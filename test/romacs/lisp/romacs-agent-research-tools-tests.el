;;; romacs-agent-research-tools-tests.el --- Research over MCP -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'romacs-agent-test-state)
(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-tools)

(ert-deftest romacs-agent-research-tools-startup ()
  "Each harness receives journal guidance only when requested."
  (let ((dir (make-temp-file "research-start" t)))
    (unwind-protect
        (cl-flet ((session (harness)
                    (romacs-agent--make :id "writer" :cwd dir :dir dir
                                        :provider (symbol-name harness) :harness harness)))
          (dolist (hooks '(nil (romacs-agent-research-instructions)))
            (let* ((romacs-agent-directory-functions hooks)
                   (codex (romacs-agent--codex-thread (session 'codex) 1))
                   (claude (romacs-agent--claude-argv (session 'claude) nil))
                   (agy (romacs-agent--agy-session-request (session 'agy) 1))
                   (meta (gethash "_meta" (gethash "params" agy))))
              (dolist (prompt (list (gethash "developerInstructions" (gethash "params" codex))
                                    (cadr (member "--append-system-prompt" claude))
                                    (gethash "append" (gethash "systemPrompt" (gethash "antigravity" meta)))))
                (dolist (name '("romacs_research_search" "romacs_research_read" "romacs_research_record"))
                  (should (eq (not (null hooks)) (not (null (string-search name prompt))))))))))
      (delete-directory dir t))))

(defun romacs-agent-research-tools-tests--search ()
  (romacs-mcp--call (romacs-mcp--object "name" "romacs_research_search"
                                        "arguments" (romacs-mcp--object "query" "" "history" :false))
                    t))

(defun romacs-agent-research-tools-tests--cancel (peer call)
  "Register CALL as deferred, then cancel it through PEER."
  (let ((romacs-mcp--peers (list peer))
        (romacs-mcp--deferred nil)
        (romacs-mcp--deferred-timer nil)
        (romacs-mcp--deferred-alarm nil)
        (romacs-mcp--deferred-index (make-hash-table :test #'equal))
        (request (list :peer peer :generation romacs-mcp--generation
                       :message (romacs-mcp--object "id" 1) :cancelled nil)))
    (romacs-mcp--defer-request request 1 (nth 1 call) (nth 3 call) (nth 2 call) (nth 4 call))
    (should romacs-mcp--deferred)
    (romacs-mcp--cancel peer 1)))

(ert-deftest romacs-agent-research-tools-caller ()
  "Only a relay for a loaded session may submit. Reject replies across a move."
  (let* ((peer (make-pipe-process :name "research" :noquery t))
         (romacs-mcp--active (list :peer peer))
         (romacs-agent--sessions (make-hash-table :test #'equal))
         (session (romacs-agent--make :id "owner" :cwd "/project" :harness 'claude))
         sent reply cancelled)
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-agent-research-submit)
                   (lambda (cwd id harness request callback)
                     (setq sent (list cwd id harness request) reply callback)
                     (lambda () (setq cancelled t)))))
          (should (eq t (gethash "isError" (romacs-agent-research-tools-tests--search))))
          (process-put peer 'romacs-agent-session "owner")
          (should (eq t (gethash "isError" (romacs-agent-research-tools-tests--search))))
          (should-not sent)
          (puthash "owner" session romacs-agent--sessions)
          (let* ((id (make-string 64 ?a))
                 (read (romacs-mcp--call
                        (romacs-mcp--object "name" "romacs_research_read"
                                            "arguments" (romacs-mcp--object "id" id "offset" 0)) t)))
            (should (equal (nth 3 sent) (list :op "read" :id id :offset 0)))
            (funcall reply nil "Unknown research ID")
            (should-error (funcall (nth 1 read)) :type 'user-error)
            (romacs-mcp--call
             (romacs-mcp--object "name" "romacs_research_record" "arguments"
                                 (romacs-mcp--object "kind" "finding" "text" "Changed"
                                                     "evidence" "v2" "requestId" "obs-1" "supersedes" id)) t)
            (should (equal (plist-get (nth 3 sent) :requestId) "obs-1"))
            (should (equal (plist-get (nth 3 sent) :supersedes) id)))
          (let* ((noninteractive nil) (call (romacs-agent-research-tools-tests--search)))
            (should (equal sent '("/project" "owner" "claude" (:op "search" :query ""))))
            (should-not (funcall (nth 1 call)))
            (funcall reply '(:items []) nil)
            (setf (romacs-agent-cwd session) "/elsewhere")
            (should-error (funcall (nth 1 call)) :type 'user-error))
          (let ((call (romacs-agent-research-tools-tests--search)))
            (funcall reply '(:items []) nil)
            (puthash "owner" (copy-sequence session) romacs-agent--sessions)
            (should-error (funcall (nth 1 call)) :type 'user-error))
          (romacs-agent-research-tools-tests--cancel peer (romacs-agent-research-tools-tests--search))
          (should cancelled))
      (delete-process peer))))

(provide 'romacs-agent-research-tools-tests)
;;; romacs-agent-research-tools-tests.el ends here
