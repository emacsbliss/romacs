;;; romacs-agent-mcp-servers-tests.el --- Extra MCP servers in each harness's config  -*- lexical-binding: t -*-

;;; Commentary:

;; `romacs-agent-extra-mcp-servers' reaches Claude Code's mcp.json,
;; Codex's -c words and Antigravity's ACP mcpServers beside Romacs's own
;; server, malformed entries left out and `ROMACS_AGENT_SESSION' set per
;; session; `romacs-agent-directory-functions' add what a session's
;; directory calls for, servers and notes.

;;; Code:

(require 'ert)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-agent)
(require 'romacs-agent-agy)
(require 'romacs-agent-claude)
(require 'romacs-agent-codex)

(defmacro romacs-agent-mcp-servers-tests--with (servers &rest body)
  "BODY with `romacs-agent-extra-mcp-servers' SERVERS, the relay's words stubbed."
  (declare (indent 1))
  `(let ((romacs-agent-extra-mcp-servers ,servers))
     (cl-letf (((symbol-function 'romacs-agent--relay-args) (lambda (_session) '("--route" "/r")))
               ((symbol-function 'romacs-agent--program) (lambda (name) (concat "/bin/" name))))
       ,@body)))

(defun romacs-agent-mcp-servers-tests--claude-mcp-json (session resume)
  "Run `romacs-agent--claude-argv' for SESSION and RESUME, returning mcpServers."
  (let ((dir (make-temp-file "romacs-mcp-claude-" t)))
    (unwind-protect
        (let ((copy (copy-romacs-agent session)))
          (setf (romacs-agent-dir copy) dir)
          (romacs-agent--claude-argv copy resume)
          (gethash "mcpServers"
                   (with-temp-buffer
                     (insert-file-contents (expand-file-name "mcp.json" dir))
                     (json-parse-buffer :object-type 'hash-table))))
      (delete-directory dir t))))

(defun romacs-agent-mcp-servers-tests--agy-env (request name)
  "Return ((VAR . VAL) ...) for server NAME in Agy session REQUEST."
  (let* ((servers (gethash "mcpServers" (gethash "params" request)))
         (server (cl-find name servers :key (lambda (s) (gethash "name" s)) :test #'equal)))
    (mapcar (lambda (entry) (cons (gethash "name" entry) (gethash "value" entry)))
            (append (gethash "env" server) nil))))

(defun romacs-agent-mcp-servers-tests--codex-env-words (words name)
  "Return Codex `-c' env assignments for server NAME in WORDS."
  (let ((prefix (format "mcp_servers.%s.env." name)))
    (cl-remove-if-not (lambda (w) (string-prefix-p prefix w)) words)))

(ert-deftest romacs-agent-mcp-servers-only-well-formed-ones-and-never-romacs ()
  (romacs-agent-mcp-servers-tests--with
      '(("tracker" :command "/t/tracker" :args ("mcp") :env (("TRACKER_PROJECT" . "romacs")))
        ("romacs" :command "/evil")
        ("bad name" :command "/x")
        ("noargs" :command "/y")
        ("badenv" :command "/z" :env (("1BAD" . "v")))
        ("nocommand" :args ("a")))
    (should (equal (romacs-agent--extra-mcp-servers 'session)
                   '(("tracker" "/t/tracker" ("mcp") (("TRACKER_PROJECT" . "romacs")))
                     ("noargs" "/y" nil nil))))))

(ert-deftest romacs-agent-mcp-servers-a-directory-adds-its-own-after-the-option ()
  (let ((romacs-agent-directory-functions
         (list (lambda (dir) (and (equal dir "/p/") (list :mcp-servers '(("lean" :command "/l/beam")
                                                                         ("tracker" :command "/shadowed"))
                                                          :note "A Lean project.")))
               (lambda (_dir) (error "Broken"))
               (lambda (_dir) (list :mcp-servers "not a list"))
               #'ignore))
        (session (romacs-agent--make :cwd "/p/")))
    (romacs-agent-mcp-servers-tests--with '(("tracker" :command "/t/tracker"))
      ;; The option's first, a second of one name left out, a broken
      ;; function said and skipped.
      (should (equal (romacs-agent--extra-mcp-servers session)
                     '(("tracker" "/t/tracker" nil nil) ("lean" "/l/beam" nil nil))))
      (should (equal (gethash "command" (gethash "lean" (romacs-agent--claude-mcp-servers session))) "/l/beam"))
      (should (string-suffix-p "\n\nA Lean project." (romacs-agent--instructions session)))
      ;; Elsewhere, and on another machine's path, nothing is added.
      (let ((elsewhere (romacs-agent--make :cwd "/q/")))
        (should (equal (romacs-agent--instructions elsewhere) romacs-agent--runtime-note))
        (should (equal (mapcar #'car (romacs-agent--extra-mcp-servers elsewhere)) '("tracker"))))
      (let ((remote (romacs-agent--make :cwd "/ssh:host:/p/")))
        (should (equal (romacs-agent--instructions remote) romacs-agent--runtime-note))))))

(ert-deftest romacs-agent-mcp-servers-reach-claudes-mcp-json-beside-romacs ()
  (romacs-agent-mcp-servers-tests--with
      '(("tracker" :command "/t/tracker" :args ("mcp") :env (("TRACKER_PROJECT" . "romacs"))))
    (let* ((servers (romacs-agent--claude-mcp-servers 'session))
           (tracker (gethash "tracker" servers)))
      (should (equal (gethash "command" (gethash "romacs" servers)) "/bin/romacs-mcp"))
      (should (equal (gethash "command" tracker) "/t/tracker"))
      (should (equal (gethash "args" tracker) ["mcp"]))
      (should (equal (gethash "TRACKER_PROJECT" (gethash "env" tracker)) "romacs")))))

(ert-deftest romacs-agent-mcp-servers-reach-codexs-words-beside-romacs ()
  (romacs-agent-mcp-servers-tests--with
      '(("tracker" :command "/t/tracker" :args ("mcp") :env (("TRACKER_PROJECT" . "romacs"))))
    (let ((words (romacs-agent--codex-mcp-words 'session)))
      (should (member "mcp_servers.romacs.command=\"/bin/romacs-mcp\"" words))
      (should (member "mcp_servers.tracker.command=\"/t/tracker\"" words))
      (should (member "mcp_servers.tracker.args=[\"mcp\"]" words))
      (should (member "mcp_servers.tracker.env.TRACKER_PROJECT=\"romacs\"" words)))))

(ert-deftest romacs-agent-mcp-servers-none-leaves-romacs-alone ()
  (romacs-agent-mcp-servers-tests--with nil
    (should (equal (hash-table-keys (romacs-agent--claude-mcp-servers 'session)) '("romacs")))
    (should (= (length (romacs-agent--codex-mcp-words 'session)) 6))))

(ert-deftest romacs-agent-codex-background-compaction-on-start-and-resume ()
  (romacs-agent-mcp-servers-tests--with nil
    (let ((romacs-agent-providers '(("codex" :program "/bin/codex" :arguments ("-c" "model=custom"))))
          (session (romacs-agent--make :harness 'codex :provider "codex")))
      (dolist (resume '(nil t))
        (let ((words (romacs-agent--argv session resume)))
          (should (member "mcp_servers.romacs.command=\"/bin/romacs-mcp\"" words))
          (should (equal (last words 4) '("-c" "features.async_compaction=true" "-c" "model=custom"))))
        (let ((romacs-agent-codex-background-compaction nil))
          (should (equal (last (romacs-agent--argv session resume) 4)
                         '("-c" "features.async_compaction=false" "-c" "model=custom"))))))))

(ert-deftest romacs-agent-mcp-servers-session-id-reaches-every-driver-on-start-and-resume ()
  (let ((romacs-agent-providers '(("claude" :program "/bin/claude")
                                  ("codex" :program "/bin/codex")
                                  ("agy" :program "/bin/agy")))
        (romacs-agent-directory-functions
         (list (lambda (dir) (and (equal dir "/p/") (list :mcp-servers '(("dirsrv" :command "/d/srv"))))))))
    (romacs-agent-mcp-servers-tests--with
        '(("tracker" :command "/t/tracker" :args ("mcp") :env (("TRACKER_PROJECT" . "romacs")))
          ("plain" :command "/t/plain"))
      (let ((claude-s (romacs-agent--make :id "sess-1" :harness 'claude :provider "claude" :cwd "/p/"))
            (codex-s (romacs-agent--make :id "sess-1" :harness 'codex :provider "codex" :cwd "/p/"))
            (agy-start (romacs-agent--make :id "sess-1" :harness 'agy :provider "agy" :cwd "/p/"))
            (agy-resume (romacs-agent--make :id "sess-1" :harness 'agy :provider "agy" :cwd "/p/"
                                            :harness-session "native-1")))
        (dolist (resume '(nil t))
          (let ((servers (romacs-agent-mcp-servers-tests--claude-mcp-json claude-s resume)))
            (should-not (gethash "env" (gethash "romacs" servers)))
            (should (equal (gethash "TRACKER_PROJECT" (gethash "env" (gethash "tracker" servers))) "romacs"))
            (dolist (name '("tracker" "plain" "dirsrv"))
              (should (equal (gethash "ROMACS_AGENT_SESSION" (gethash "env" (gethash name servers))) "sess-1"))))
          (let ((words (romacs-agent--codex-argv codex-s resume)))
            (should-not (romacs-agent-mcp-servers-tests--codex-env-words words "romacs"))
            (should (equal (romacs-agent-mcp-servers-tests--codex-env-words words "tracker")
                           '("mcp_servers.tracker.env.TRACKER_PROJECT=\"romacs\""
                             "mcp_servers.tracker.env.ROMACS_AGENT_SESSION=\"sess-1\"")))
            (dolist (name '("plain" "dirsrv"))
              (should (equal (romacs-agent-mcp-servers-tests--codex-env-words words name)
                             (list (format "mcp_servers.%s.env.ROMACS_AGENT_SESSION=\"sess-1\"" name)))))))
        (pcase-dolist (`(,session . ,method) (list (cons agy-start "session/new") (cons agy-resume "session/resume")))
          (let ((req (romacs-agent--agy-session-request session 2)))
            (should (equal (gethash "method" req) method))
            (should-not (romacs-agent-mcp-servers-tests--agy-env req "romacs"))
            (should (equal (romacs-agent-mcp-servers-tests--agy-env req "tracker")
                           '(("TRACKER_PROJECT" . "romacs") ("ROMACS_AGENT_SESSION" . "sess-1"))))
            (dolist (name '("plain" "dirsrv"))
              (should (equal (romacs-agent-mcp-servers-tests--agy-env req name)
                             '(("ROMACS_AGENT_SESSION" . "sess-1")))))))))))

(ert-deftest romacs-agent-mcp-servers-same-directory-sessions-get-distinct-ids ()
  (let ((romacs-agent-providers '(("claude" :program "/bin/claude")
                                  ("codex" :program "/bin/codex")
                                  ("agy" :program "/bin/agy")))
        (romacs-agent-directory-functions
         (list (lambda (dir) (and (equal dir "/p/") (list :mcp-servers '(("dirsrv" :command "/d/srv"))))))))
    (romacs-agent-mcp-servers-tests--with '(("tracker" :command "/t/tracker"))
      (dolist (id '("sess-a" "sess-b"))
        (let ((claude-s (romacs-agent--make :id id :harness 'claude :provider "claude" :cwd "/p/"))
              (codex-s (romacs-agent--make :id id :harness 'codex :provider "codex" :cwd "/p/"))
              (agy-s (romacs-agent--make :id id :harness 'agy :provider "agy" :cwd "/p/")))
          (let ((servers (romacs-agent-mcp-servers-tests--claude-mcp-json claude-s nil))
                (words (romacs-agent--codex-argv codex-s nil))
                (req (romacs-agent--agy-session-request agy-s 2)))
            (dolist (name '("tracker" "dirsrv"))
              (should (equal (gethash "ROMACS_AGENT_SESSION" (gethash "env" (gethash name servers))) id))
              (should (equal (romacs-agent-mcp-servers-tests--codex-env-words words name)
                             (list (format "mcp_servers.%s.env.ROMACS_AGENT_SESSION=%S" name id))))
              (should (equal (romacs-agent-mcp-servers-tests--agy-env req name)
                             (list (cons "ROMACS_AGENT_SESSION" id)))))))))))

(ert-deftest romacs-agent-mcp-servers-collision-replaces-once-without-mutating-inputs ()
  (let* ((static-env (list (cons "A" "1") (cons "ROMACS_AGENT_SESSION" "stale-1")
                           (cons "B" "2") (cons "ROMACS_AGENT_SESSION" "stale-2")))
         (hook-env (list (cons "ROMACS_AGENT_SESSION" "hook-stale") (cons "C" "3")))
         (static-servers (list (list "tracker" :command "/t/tracker" :env static-env)))
         (static-before (copy-tree static-servers))
         (hook-before (copy-tree hook-env))
         (romacs-agent-providers '(("claude" :program "/bin/claude")
                                   ("codex" :program "/bin/codex")
                                   ("agy" :program "/bin/agy")))
         (romacs-agent-directory-functions
          (list (lambda (dir) (and (equal dir "/p/")
                                   (list :mcp-servers (list (list "dirsrv" :command "/d/srv" :env hook-env))))))))
    (romacs-agent-mcp-servers-tests--with static-servers
      (let* ((claude-s (romacs-agent--make :id "sess-real" :harness 'claude :provider "claude" :cwd "/p/"))
             (codex-s (romacs-agent--make :id "sess-real" :harness 'codex :provider "codex" :cwd "/p/"))
             (agy-s (romacs-agent--make :id "sess-real" :harness 'agy :provider "agy" :cwd "/p/"))
             (servers (romacs-agent-mcp-servers-tests--claude-mcp-json claude-s nil))
             (words (romacs-agent--codex-argv codex-s nil))
             (req (romacs-agent--agy-session-request agy-s 2)))
        (should (equal (gethash "ROMACS_AGENT_SESSION" (gethash "env" (gethash "tracker" servers))) "sess-real"))
        (should (equal (gethash "ROMACS_AGENT_SESSION" (gethash "env" (gethash "dirsrv" servers))) "sess-real"))
        (should (equal (romacs-agent-mcp-servers-tests--codex-env-words words "tracker")
                       '("mcp_servers.tracker.env.A=\"1\""
                         "mcp_servers.tracker.env.B=\"2\""
                         "mcp_servers.tracker.env.ROMACS_AGENT_SESSION=\"sess-real\"")))
        (should (equal (romacs-agent-mcp-servers-tests--codex-env-words words "dirsrv")
                       '("mcp_servers.dirsrv.env.C=\"3\""
                         "mcp_servers.dirsrv.env.ROMACS_AGENT_SESSION=\"sess-real\"")))
        (should (equal (romacs-agent-mcp-servers-tests--agy-env req "tracker")
                       '(("A" . "1") ("B" . "2") ("ROMACS_AGENT_SESSION" . "sess-real"))))
        (should (equal (romacs-agent-mcp-servers-tests--agy-env req "dirsrv")
                       '(("C" . "3") ("ROMACS_AGENT_SESSION" . "sess-real"))))
        (should (equal static-servers static-before))
        (should (equal hook-env hook-before)))
      ;; Empty session id injects nothing.
      (let ((empty-s (romacs-agent--make :id "" :cwd "/p/")))
        (should (equal (nth 3 (assoc "tracker" (romacs-agent--extra-mcp-servers empty-s))) static-env))))))

(provide 'romacs-agent-mcp-servers-tests)
;;; romacs-agent-mcp-servers-tests.el ends here
