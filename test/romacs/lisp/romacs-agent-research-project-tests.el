;;; romacs-agent-research-project-tests.el --- Research identity  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'romacs-agent-test-state)
(require 'ert-x)
(require 'romacs-agent-research-search)

(ert-deftest romacs-agent-research-project-rename ()
  "Citations follow the repository, never a new checkout at its old path."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((old (expand-file-name "old" root))
           (new (expand-file-name "new" root))
           (link (expand-file-name "linked" root))
           (meta (expand-file-name ".git/worktrees/linked" old))
           (request '(:op "record" :kind "finding" :text "A" :evidence "Run 1")))
      (make-directory meta t)
      (make-directory link)
      (with-temp-file (expand-file-name "commondir" meta) (insert "../..\n"))
      (let* ((id (plist-get (romacs-agent-research-run root old "s" "agy" request) :id))
             (read (list :op "read" :id id)))
        (rename-file old new)
        (with-temp-file (expand-file-name ".git" link)
          (insert "gitdir: " (expand-file-name ".git/worktrees/linked" new) "\n"))
        (make-directory (expand-file-name ".git" old) t)
        (dolist (cwd (list new link))
          (should (equal id (plist-get (romacs-agent-research-run root cwd "r" "claude" read) :id))))
        (should-error (romacs-agent-research-run root old "s" "codex" read) :type 'user-error)))))

(ert-deftest romacs-agent-research-project-restore ()
  "Reattach only Org records to a new checkout and ask a new question."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((other (expand-file-name "other" root))
           (dest (expand-file-name "restore" root))
           (src (romacs-agent-research-project-directory root root))
           (id (file-name-nondirectory src))
           (dir (expand-file-name id dest))
           (req '(:op "record" :kind "finding" :text "Sampling data" :evidence "trace"))
           (old (plist-get (romacs-agent-research-run root root "a" "agy" req) :id))
           (link (concat "[[id:" old "]]")))
      (make-directory dir t)
      (make-directory other)
      (dolist (source (directory-files src t "\\.org\\'"))
        (copy-file source (expand-file-name (file-name-nondirectory source) dir)))
      (let ((binding (concat (romacs-agent-research-project-directory dest other) ".binding")))
        (with-temp-file binding (insert "../bad"))
        (should-error (romacs-agent-research-run dest other "b" "codex" req) :type 'user-error)
        (delete-file binding)
        (let ((alias (expand-file-name "alias" root)))
          (make-symbolic-link other alias)
          (romacs-agent-research-project-attach dest alias id)
          (should (file-exists-p binding))
          (should-error (romacs-agent-research-project-attach dest other id) :type 'user-error))
        (should-error (romacs-agent-research-project-attach root root id) :type 'user-error))
      (let* ((ask (list :op "record" :kind "finding" :text "Where is time spent?"
                        :evidence (concat "[[id:" old "][Sampling]]")))
             (question (romacs-agent-research-run dest other "b" "codex" ask)))
        (with-temp-buffer
          (insert-file-contents (expand-file-name "000000000002.org" dir))
          (should (search-forward (concat ":END:\n" link "\n") nil t)))
        (delete-file (expand-file-name "index.sqlite" dir))
        (dolist (query (list (cons "sampling data" old) (cons old (plist-get question :id))))
          (let* ((search (list :op "search" :query (car query)))
                 (hits (romacs-agent-research-run dest other "c" "claude" search)))
            (should (equal (cdr query) (plist-get (aref (plist-get hits :items) 0) :id)))))))))

(ert-deftest romacs-agent-research-project-lost-binding-target ()
  "A missing backup must never silently become a new sequence."
  (ert-with-temp-directory root :suffix "-research"
    (let* ((other (expand-file-name "other" root))
           (request '(:op "record" :kind "finding" :text "A" :evidence "original"))
           (dir (romacs-agent-research-project-directory root root)))
      (make-directory other)
      (romacs-agent-research-run root root "a" "agy" request)
      (romacs-agent-research-project-attach root other (file-name-nondirectory dir))
      (rename-file dir (concat dir "-offline"))
      (dolist (op (list '(:op "search" :query "") request))
        (should-error (romacs-agent-research-run root other "a" "codex" op) :type 'user-error)
        (should-not (file-exists-p dir))))))

(ert-deftest romacs-agent-research-project-missing-identity ()
  "Never use an unknown creation time as a shared journal key."
  (ert-with-temp-directory root :suffix "-research"
    (dolist (stamp '(("1:2:-") ("1:2:0") nil))
      (cl-letf (((symbol-function 'process-lines)
                 (lambda (&rest _) (or stamp (signal 'file-missing nil)))))
        (should-error (romacs-agent-research-run root root "a" "agy" '(:op "search" :query ""))
                      :type 'user-error)))
    (should-not (directory-files root nil "^[^.]" t))))

(provide 'romacs-agent-research-project-tests)
;;; romacs-agent-research-project-tests.el ends here
