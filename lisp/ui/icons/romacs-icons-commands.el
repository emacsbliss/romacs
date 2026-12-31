;;; romacs-icons-commands.el --- Which icon a command has  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A command's icon says what it does, else what it is about, else whose it
;; is.  Its name tells all three: `vc-status-refresh' is version control's
;; and refreshes, `vc-ops-stash-pop' is about a stash.  Three options map
;; the words of names to roles (`romacs-icons-roles'), and
;; `romacs-icons-command-role' reads a name with them.
;;
;; A command whose name misleads says its role itself:
;;     (put 'COMMAND 'romacs-icon ROLE)
;; `romacs-icons-for-command' (romacs-icons.el) gives the icon.

;;; Code:

(require 'cl-lib)
(require 'romacs-icons-roles)

(defcustom romacs-icons-command-actions
  '((open "open" "visit" "jump" "find-file" "find-alternate-file" "find-library" "find-function" "find-variable" "load"
          "switch" "dired" "browse" "follow" "find-definitions" "enter" "checkout" "project-find-dir" recentf)
    (view "view" "show" "inspect" "preview" "source" "reveal" "review")
    (hide "hide")
    (tree "romacs-mail-search-tree" "romacs-mail-tree")
    (message "vc-log-graph-describe" "commit-message")
    (save "save" "write" "backup" basic-save-buffer)
    (new "new" "add" "create" "insert" "clone" "duplicate" "make" "register" "bookmark-set" "landing-chat" "agent-start")
    (edit "edit" "amend" "modify" "change" "reword" "extend" "fixup" "squash" "compose" "compose-mail" "resend")
    (rename "rename")
    (copy "copy" "kill-ring-save" "clipboard-kill-ring-save" "romacs-mail-stash" append-next-kill)
    (cut "kill" "cut" "clipboard-kill-region" zap-to-char zap-up-to-char)
    (paste "yank" "paste" "clipboard-yank")
    (erase "erase" "clear" "delete-backward" "narrow-delete" "complete-directory-delete" delete-char delete-region
           delete-active-region delete-all-space delete-backward-char delete-forward-char delete-blank-lines
           delete-duplicate-lines delete-horizontal-space delete-indentation delete-matching-lines
           delete-non-matching-lines delete-minibuffer-contents delete-pair delete-rectangle delete-trailing-whitespace
           delete-whitespace-rectangle backward-delete-char backward-delete-char-untabify backward-kill-word
           flush-lines keep-lines just-one-space cycle-spacing)
    (delete "delete" "trash" "move-file-to-trash" "drop" "remove" "forget" "discard")
    (undo "undo" "restore")
    (redo "redo" undo-redo)
    (refresh "refresh" "revert-buffer" "reload" "sync" "update" "upgrade" "recompile" "rebuild" "redraw" "db-sync" "db-force-sync")
    (close "close" "quit" "exit" "cancel" "abort" "dismiss" "bury" "keyboard-quit" "keyboard-escape-quit" "kill-buffers"
           delete-window delete-other-windows delete-other-windows-vertically delete-windows-on delete-frame
           delete-other-frames kill-buffer kill-current-buffer kill-this-buffer kill-buffer-and-window kill-some-buffers
           kill-matching-buffers kill-matching-buffers-no-ask delete-completion-window delete-process kill-process
           kill-emacs save-buffers-kill-emacs save-buffers-kill-terminal suspend-emacs suspend-frame)
    (move "move" "transpose" "exchange" "relocate" "reassign" "swap")
    ;; By what the reader sees: `scroll-up' brings the text below.
    (next "next" "scroll-down" "scroll-line-down" "scroll-page-down" "down" scroll-up scroll-up-command scroll-up-line)
    (previous "previous" "prev" "scroll-up" "scroll-line-up" "scroll-page-up" "up" scroll-down scroll-down-command scroll-down-line)
    (first "first" "beginning-of" "scroll-top")
    (last "last" "end-of" "scroll-bottom")
    (back "back" "backward" "go-back" "left" "return")
    (forward "forward" "go-forward" "right" "goto" "go")
    (search "search" "find" "grep" "occur" "locate" "apropos" "lookup" "isearch" "multi-isearch" "word-search" "how-many"
            "rgrep" "lgrep" "zrgrep" "rzgrep" "multi-occur" "imenu" "nonincremental" "romacs-mail-search")
    (replace "replace" "query-replace")
    (filter "filter" "narrow" "only")
    (sort "sort" "reverse" "align")
    (mark "mark" "unmark" "pick" "done" "complete-task" "accept" "approve" "settle" "toggle-reviewed" "allow")
    (region "select")
    (toggle "toggle" "enable" "disable")
    (settings "customize" "set" "configure" "settings" "options")
    (run "run" "execute" "eval" "compile" "play" "start" "launch" "resume" "continue" "call" "submit" "async-shell-command"
         "shell-command")
    (stop "stop" "interrupt" "shutdown" "suspend" kill-compilation)
    (link "link" "backlinks" "make-xrefs")
    (listing "list" "ibuffer" "buffer-menu")
    (bookmark "bookmark")
    (window "split" "other-window" "balance-windows" "enlarge-window" "shrink-window" "window" "windmove" "maximize-window"
            "minimize-window" "fit-window-to-buffer" "rotate-windows" "winner")
    (tab "tab-bar" "tab-new" "tab-next" "tab-previous" "tab-switch" "tab-close" "other-tab-prefix")
    (frame "make-frame" "other-frame" "frame" "raise-frame" "lower-frame" "iconify-frame" "select-frame" "clone-frame")
    (zoom "zoom" "text-scale" "enlarge" "shrink" "fit")
    (theme "load-theme" "enable-theme" "disable-theme" "theme" "toggle-theme" "customize-themes" "customize-create-theme")
    (print "print-buffer" "print-region" "lpr" "ps-print")
    (spelling "ispell" "flyspell")
    (debug "debug" "edebug" "toggle-debug-on-error" "toggle-debug-on-quit" "profiler" "trace-function")
    (record "start-kbd-macro" "end-kbd-macro" "kmacro")
    (history "history" "earlier" "log" "reflog" "print-log" "print-root-log")
    (help "help" "describe" "where-is" "about" "tutorial" "manual")
    (import "import")
    (export "export" "output")
    (image "image")
    (table "table")
    (calendar "calendar" "agenda")
    ;; Version control.
    (branch "branch" "create-branch" "switch-branch")
    (tag "tag" "create-tag" "retrieve-tag" "romacs-mail-remove-tag" "romacs-mail-add-tag")
    (commit "commit" "next-action" "land")
    (compare "diff" "ediff" "compare" "root-diff" "version-diff" "version-ediff" "root-version-diff" "vc-log-graph-show-marked"
             "show-uncommitted")
    (stage "stage")
    (unstage "unstage")
    (vc-stash "stash" "archive" "show-archive" "tree-archive")
    (vc-push "push" "pull-and-push")
    (vc-pull "pull")
    (fetch "fetch" "download")
    (rebase "rebase")
    (reset "reset")
    (cherry-pick "cherry-pick")
    (bisect "bisect")
    (blame "blame" "annotate")
    (commit-merge "merge" "resolve")
    (commit-revert "revert" "uncommit")
    (danger "reset-hard")
    (worktree "worktree" "worktrees")
    ;; Mail.
    (mail-replied "reply")
    (send "send" "romacs-mail-search-forward" "romacs-mail-show-forward" "romacs-mail-tree-forward")
    (mail-attach "attach" "save-attachment")
    (mail-spam "spam")
    ;; Names that mislead.
    (nil "drop-files" open-line split-line set-mark-command remove-hook delete-other-windows-internal))
  "What commands do: (ROLE KEY...), ROLE one of `romacs-icons-roles', nil for
no icon.  KEY is a command's name, a symbol, or whole words, a string, that
its name starts with, its owner's left out or not: \"refresh\" is that of
`vc-status-refresh', whose owner's words are \"vc-status\"
\(`romacs-icons-command-owners').  A name comes before words, and the
reading that explains the most words before others."
  :type '(repeat (cons (choice (const nil) symbol) (repeat (choice symbol string))))
  :group 'romacs-icons)

(defcustom romacs-icons-command-things
  '((branch "vc-ops-branch" "vc-review-branch")
    (tag "vc-ops-tag")
    (vc-stash "vc-ops-stash")
    (worktree "vc-status-worktrees" "vc-status-worktree" "vc-ops-worktree" "vc-working-tree")
    (history "vc-log" "vc-log-graph" "vc-print" "vc-reflog" "vc-region-history" "vc-root-log")
    (search "vc-log-filter")
    (compare "vc-change")
    (commit "vc-commit")
    (blame "vc-blame")
    (rebase "vc-rebase")
    (warning "flymake" "flymake-show" "romacs-problems" "romacs-problems-show")
    (keyboard "keymap" "which-key")
    (theme "wallpaper" "omarchy")
    (bookmark "bookmark" "bookmark-bmenu"))
  "What commands are about, as `romacs-icons-command-owners' says whose they
are.  A command that does nothing `romacs-icons-command-actions' knows has
the icon of its thing."
  :type '(repeat (cons symbol (repeat string)))
  :group 'romacs-icons)

(defcustom romacs-icons-command-owners
  '((vc "vc" "vc-status" "vc-review" "vc-review-change" "vc-ops" "vc-root" "vc-git" "vc-dir" "smerge" "log-view" "log-edit")
    (mail "romacs-mail" "romacs-mail-search" "romacs-mail-show" "romacs-mail-tree" "romacs-mail-home" "romacs-mail-html"
          "romacs-mail-send" "mail" "message" "mml" "epa-mail")
    (agent "romacs-agents" "romacs-agent" "romacs-agent-board" "romacs-agent-chat" "romacs-agent-log" "romacs-agent-log-queue"
           "romacs-agent-composer" "romacs-agent-ask" "romacs-agent-limits" "romacs-agent-menu" "romacs-agent-research"
           "romacs-agent-history" "romacs-mcp" "romacs-attach" "romacs-attach-view" "romacs-attach-edit")
    (org "org" "org-agenda" "org-table" "org-babel" "romacs-org")
    (markdown "romacs-markdown" "markdown" "gfm")
    (library "library" "library-ui" "library-ui-parts" "library-ui-pick" "romacs-media")
    (document "documents" "documents-page" "doc-view")
    (gnosis "gnosis" "gnosis-dashboard" "gnosis-dashboard-nodes" "gnosis-dashboard-themata" "gnosis-dashboard-tags"
            "gnosis-exam" "gnosis-image" "gnosis-inbox" "gnosis-journal" "gnosis-model" "gnosis-model-author"
            "gnosis-model-explore" "gnosis-nodes" "gnosis-review" "gnosis-review-feedback" "gnosis-study" "gnosis-study-day"
            "gnosis-weak" "gnosis-links" "gnosis-vc" "gnosis-backup" "gnosis-lecture")
    (web "romacs-browser" "romacs-browser-video" "browse-url" "browse-web" "eww" "shr" "goto-address")
    (term "romacs-term" "romacs-term-attention" "term" "ansi-term" "shell" "eshell" "comint")
    (package "package" "package-menu" "package-vc" "use-package" "list-packages")
    (project "project" "project-or-external")
    (remote "romacs-remote" "tramp")
    (pass "romacs-pass" "romacs-otp" "romacs-authenticator")
    (dired "dired" "image-dired" "wdired")
    (buffer "ibuffer" "recentf-list" "buffer")
    (lisp "emacs-lisp" "elisp" "lisp" "romacs-lisp" "romacs-live" "ielm")
    (lsp "eglot")
    (help "help" "info" "Info" "romacs-manuals" "romacs-manual" "man" "woman" "shortdoc")
    (romacs "romacs")
    ;; Owners without an icon of their own, whose verbs tell.
    (nil "xref" "tabulated-list" "romacs-list" "romacs-list-rows" "romacs-page" "tab-line" "occur-mode" "compilation" "romacs-search"
         "romacs-link" "tags"))
  "Whose commands are: (ROLE WORDS...), ROLE one of `romacs-icons-roles', nil
for an owner without an icon.  A command is of the owner whose WORDS, a
string, its name starts with, the most words first."
  :type '(repeat (cons (choice (const nil) symbol) (repeat string)))
  :group 'romacs-icons)

(defvar romacs-icons--command-index nil
  "The options, indexed: (OPTIONS . INDEX), the values INDEX was built from
\(`romacs-icons--command-index').")

(defun romacs-icons--keys (rows kind table)
  "Add each KEY of ROWS, (ROLE KEY...), to TABLE as (ROLE . KIND); the first wins."
  (dolist (row rows table)
    (dolist (key (cdr row))
      (unless (gethash key table) (puthash key (cons (car row) kind) table)))))

(defun romacs-icons--command-index ()
  "The options as tables, and what was found so far, as a plist; built again
once an option changed."
  (let ((options (list romacs-icons-command-actions romacs-icons-command-things romacs-icons-command-owners)))
    (unless (and romacs-icons--command-index (cl-every #'eq options (car romacs-icons--command-index)))
      (setq romacs-icons--command-index
            (cons options
                  (list :actions (romacs-icons--keys (nth 0 options) 'action (make-hash-table :test 'equal))
                        :owners (romacs-icons--keys (nth 2 options) 'owner
                                                    (romacs-icons--keys (nth 1 options) 'thing (make-hash-table :test 'equal)))
                        :found (make-hash-table :test 'eq)))))
    (cdr romacs-icons--command-index)))

(defun romacs-icons--starts (words table)
  "The most of WORDS, from the first, that are a key of TABLE: (VALUE . COUNT),
or nil."
  (let ((count (length words)) (value nil))
    (while (and (> count 0) (not (setq value (gethash (string-join (take count words) "-") table))))
      (setq count (1- count)))
    (and value (cons value count))))

(defun romacs-icons--read-command (command index)
  "What INDEX makes of COMMAND's name: (ROLE . KIND), KIND `action', `thing' or
`owner', or nil."
  (let* ((actions (plist-get index :actions))
         (words (split-string (symbol-name command) "-"))
         (owner (romacs-icons--starts words (plist-get index :owners)))
         (whole (romacs-icons--starts words actions))
         (rest (and owner (romacs-icons--starts (nthcdr (cdr owner) words) actions))))
    (cond ((gethash command actions))
          ;; Of a mode the name says what it does to text, not what this does.
          ((equal (car (last words)) "mode") '(toggle . action))
          ((and rest (> (+ (cdr owner) (cdr rest)) (if whole (cdr whole) 0))) (car rest))
          ((and whole (or (null owner) (>= (cdr whole) (cdr owner)))) (car whole))
          (t (car owner)))))

(defun romacs-icons-command-role (command &optional without-owner)
  "The role of COMMAND's icon, a symbol of `romacs-icons-roles', or nil: its
`romacs-icon' property's, else what its name says it does
\(`romacs-icons-command-actions') or is about
\(`romacs-icons-command-things'), else its owner's
\(`romacs-icons-command-owners'), but nil then for WITHOUT-OWNER.  The name of
a submenu's keymap reads as a command's."
  (or (get command 'romacs-icon)
      (let* ((index (romacs-icons--command-index)) (table (plist-get index :found))
             (found (gethash command table 'unknown)))
        (when (eq found 'unknown)
          (setq found (puthash command (romacs-icons--read-command command index) table)))
        (and (not (and without-owner (eq (cdr found) 'owner)))
             (car found)))))

(provide 'romacs-icons-commands)
;;; romacs-icons-commands.el ends here
