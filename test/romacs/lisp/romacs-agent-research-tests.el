;;; romacs-agent-research-tests.el --- A handoff between three harnesses  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-test-stored))
(require 'romacs-agent-tools)
(require 'gnosis-agent-content)
(let ((load-path (cons (expand-file-name "mail" (file-name-directory load-file-name)) load-path)))
  (require 'romacs-mail-daemon-test-support)
  (require 'romacs-mail-desktop-test-support))

(defun romacs-agent-research-tests--call (peer harness tool &rest arguments)
  "Ask as HARNESS on PEER and decode TOOL's answer to ARGUMENTS."
  (process-put peer 'romacs-agent-session harness)
  (let* ((romacs-mcp--active (list :peer peer))
         (params (romacs-mcp--object "name" tool "arguments" (apply #'romacs-mcp--object arguments)))
         (call (romacs-mcp--call params nil))
         (deadline (+ (float-time) 20))
         answer)
    (if (hash-table-p call)
        (romacs-agent-research-tests--decode call)
      (unwind-protect
          (progn
            (should (eq (car-safe call) 'romacs-mcp--deferred))
            (while (and (not (setq answer (funcall (nth 1 call)))) (< (float-time) deadline))
              (accept-process-output nil 0.01))
            (should answer)
            (romacs-agent-research-tests--decode (romacs-mcp--result (car answer) nil nil)))
        (when (nth 4 call) (funcall (nth 4 call)))))))

(defun romacs-agent-research-tests--decode (envelope)
  (let ((text (gethash "text" (aref (gethash "content" envelope) 0))))
    (unless (eq (gethash "isError" envelope) :false) (ert-fail text))
    (json-parse-string text :object-type 'plist)))

(ert-deftest romacs-agent-help-leads-with-the-tool ()
  (let* ((romacs-mcp-full-access t)
         (index (romacs-mcp--help nil)))
    (should (string-match-p "^  romacs_task_status  " index))
    (should-not (string-match-p "^  [^ ]+  Cite " index))))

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
              (dolist (row (list record (aref (plist-get page :items) 0) entry))
                (should (equal (plist-get row :link) (concat "research:" id))))
              (let ((other (make-temp-file "other-project-" t)))
                (unwind-protect
                    (dolist (name '("codex" "claude" "agy"))
                      (setf (romacs-agent-cwd (gethash name romacs-agent--sessions)) other)
                      (let ((hit (romacs-agent-research-tests--call
                                  peer name "romacs_research_read" "id" (plist-get entry :link))))
                        (should (equal (plist-get hit :link) (plist-get entry :link)))
                        (should (equal (plist-get hit :text) (plist-get entry :text)))))
                  (delete-directory other t)))
              (should (equal id (plist-get record :id)))
              (should (equal "codex" (plist-get entry :harness)))
              (should (string-match-p "ß changes length" (plist-get entry :text)))
              (let ((deadline (+ (float-time) 20)) result problem)
                (romacs-agent-research-submit
                 nil "human" "human" (list :op "lookup" :id id)
                 (lambda (page error) (setq result page problem error)) t)
                (while (and (not (or result problem)) (< (float-time) deadline))
                  (isolate-poll)
                  (accept-process-output nil 0.01))
                (should-not problem)
                (should (equal (plist-get result :id) id))
                (should (equal (plist-get result :text) (plist-get entry :text))))))
        (delete-process peer)))))

(ert-deftest romacs-agent-tools-give-each-harness-citations ()
  "Each relay gets the exact link in the outgoing MCP text."
  (romacs-agent-test-with-store
    (let* ((romacs-agent--sessions (make-hash-table :test #'equal))
           (romacs-mcp-full-access t)
           (peer (make-pipe-process :name "citations" :noquery t))
           (gnosis-dir store-root) (gnosis-db (gnosis-db--open gnosis-dir)))
      (unwind-protect
          (romacs-mail-identity-tests--with '(("101" "reply" "Other") ("102" "mail:reply" "Intended"))
            (gnosis-add-thema-fields "basic" "Q" nil '("A") "" nil 0 nil nil 123456789012345678)
            (dolist (harness '(codex claude agy))
              (let* ((id (symbol-name harness))
                     (session (romacs-agent--make :id id :harness harness :state 'idle :provider id :cwd store-root)))
                (puthash id session romacs-agent--sessions)
                (cl-flet ((ask (name &rest args) (apply #'romacs-agent-research-tests--call peer id name args)))
                  (let* ((task (ask "romacs_task_status" "taskId" id))
                         (cards (ask "gnosis_content" "action" "fetch" "ids" ["123456789012345678"]))
                         (name (romacs-mail-identity-tests--name "mail:reply"))
                         (mail (ask "mail_read" "message" name))
                         (row (aref (plist-get mail :messages) 0)))
                    (should (equal (plist-get task :link) (concat "agent:" id)))
                    (should (equal (plist-get (aref (plist-get cards :items) 0) :link) "card:123456789012345678"))
                    (dolist (tool '("romacs_task_status" "romacs_task_read"))
                      (let ((page (ask tool "taskId" (plist-get task :link))))
                        (should (equal id (plist-get (or (plist-get page :task) page) :taskId)))))
                    (should (equal cards (ask "gnosis_content" "action" "fetch" "ids" ["card:123456789012345678"])))
                    (let ((other (ask "mail_read" "message" "reply@example.org")))
                      (should (equal "Other" (plist-get (aref (plist-get other :messages) 0) :subject))))
                    (should (equal (plist-get row :subject) "Intended"))
                    (should (equal (plist-get row :message) name))
                    (should (equal row (aref (plist-get (ask "mail_read" "message" (plist-get row :link)) :messages) 0)))
                    (should (equal (plist-get row :link)
                                   (concat "mail:" (url-hexify-string (plist-get row :message))))))))))
        (gnosis-sqlite-close gnosis-db)
        (delete-process peer)))))

;;; romacs-agent-research-tests.el ends here
