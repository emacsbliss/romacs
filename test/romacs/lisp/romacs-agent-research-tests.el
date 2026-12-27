;;; romacs-agent-research-tests.el --- A handoff between three harnesses  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-test-stored))
(require 'romacs-agent-tools)

(defun romacs-agent-research-tests--call (peer harness tool &rest arguments)
  "Ask as HARNESS on PEER and decode TOOL's deferred answer to ARGUMENTS."
  (process-put peer 'romacs-agent-session harness)
  (let* ((romacs-mcp--active (list :peer peer))
         (params (romacs-mcp--object "name" tool "arguments" (apply #'romacs-mcp--object arguments)))
         (call (romacs-mcp--call params nil))
         (deadline (+ (float-time) 20))
         answer)
    (should (eq (car-safe call) 'romacs-mcp--deferred))
    (unwind-protect
        (progn
          (while (and (not (setq answer (funcall (nth 1 call)))) (< (float-time) deadline))
            (accept-process-output nil 0.01))
          (should answer)
          (let* ((envelope (romacs-mcp--result (car answer) nil nil))
                 (text (gethash "text" (aref (gethash "content" envelope) 0))))
            (json-parse-string text :object-type 'plist)))
      (when (nth 4 call) (funcall (nth 4 call))))))

(ert-deftest romacs-agent-research-across-harnesses ()
  "A record kept by Codex appears to Claude and opens from Agy.
Use the real pool: a missing worker feature or the wrong state root loses it."
  (romacs-agent-test-with-store
    (let ((romacs-agent--sessions (make-hash-table :test #'equal))
          (romacs-mcp-full-access t)
          (peer (make-pipe-process :name "journal" :noquery t)))
      (unwind-protect
          (progn
            (dolist (harness '(codex claude agy))
              (let ((id (symbol-name harness)))
                (puthash id (romacs-agent--make :id id :harness harness :provider id :cwd store-root)
                         romacs-agent--sessions)))
            (let* ((record (romacs-agent-research-tests--call
                            peer "codex" "romacs_research_record" "kind" "failure"
                            "text" "Avoid naïve fold offsets" "evidence" "ß changes length"))
                   (page (romacs-agent-research-tests--call peer "claude" "romacs_research_search" "query" "naïve"))
                   (id (plist-get (aref (plist-get page :items) 0) :id))
                   (entry (romacs-agent-research-tests--call peer "agy" "romacs_research_read" "id" id)))
              (should (equal id (plist-get record :id)))
              (should (equal "codex" (plist-get entry :harness)))
              (should (string-match-p "ß changes length" (plist-get entry :text)))))
        (delete-process peer)))))

;;; romacs-agent-research-tests.el ends here
