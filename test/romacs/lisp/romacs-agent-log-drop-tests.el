;;; romacs-agent-log-drop-tests.el --- Files let go on a chat are linked in its draft -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'cl-lib)
(require 'romacs-mcp)
(let ((romacs-mcp-call-function romacs-mcp-call-function)
      (romacs-mcp-tools (copy-alist romacs-mcp-tools)))
  (require 'romacs-agent)
  (require 'romacs-agent-log)
  (require 'romacs-agent-menu))
(require 'romacs-drop)
(require 'romacs-markdown-links)

(defmacro romacs-agent-log-drop-tests--with (harness floating &rest body)
  "BODY in the selected window's chat of a HARNESS session, its draft
FLOATING or in it.  `dir' holds its files, `opened' counts how often the
composer opened, `sent' the texts submitted and `told' what the user was."
  (declare (indent 2))
  `(let* ((dir (file-name-as-directory (make-temp-file "romacs-agent-drop" t))) (opened 0) sent told (floating ,floating)
          (session (romacs-agent--make :id "drop" :harness ,harness :state 'idle :dir dir :cwd dir
                                       :tools (make-hash-table :test #'equal) :streamed (make-hash-table :test #'equal)))
          (romacs-agent--sessions (make-hash-table :test #'equal)) (chat (generate-new-buffer "chat")))
     (puthash "drop" session romacs-agent--sessions)
     (cl-letf (((symbol-function 'romacs-agent-composer-active-p) (lambda () floating))
               ((symbol-function 'romacs-agent-composer-open) (lambda (&rest _) (cl-incf opened)))
               ((symbol-function 'romacs-agent-composer-hide) #'ignore)
               ((symbol-function 'romacs-agent-log-source-submit) (lambda (_source _session intent &rest _) (push (plist-get intent :text) sent)))
               ((symbol-function 'romacs-drop-tell) (lambda (why) (push why told))))
       (unwind-protect
           (save-window-excursion
             (set-window-buffer (selected-window) chat)
             (with-current-buffer chat
               (romacs-agent-log-mode)
               (setq romacs-agent-log--session session
                     romacs-agent-log--end (point-min-marker) romacs-agent-log--input (point-min-marker))
               (set-marker-insertion-type romacs-agent-log--end t)
               (romacs-agent-log--separator t)
               ,@body))
         (when (buffer-live-p (buffer-local-value 'romacs-agent-log--composer chat))
           (kill-buffer (buffer-local-value 'romacs-agent-log--composer chat)))
         (when (buffer-live-p chat) (kill-buffer chat))
         (delete-directory dir t)))))

(defun romacs-agent-log-drop-tests--type (text)
  (romacs-agent-log--edit-draft (lambda () (goto-char (point-max)) (insert text) (undo-boundary))))

(defun romacs-agent-log-drop-tests--drop (dir &rest names)
  "Let files of NAMES in DIR go on the selected window's chat."
  (let ((paths (mapcar (lambda (name) (concat dir name)) names)))
    (dolist (path paths) (write-region "x" nil path nil 'silent))
    (funcall #'romacs-drop-files `(romacs-drop-files (,(selected-window) nil (0 . 0) 0) ,(window-buffer) ,paths nil))))

(defun romacs-agent-log-drop-tests--wire (session text)
  "What SESSION's harness is written for the message TEXT."
  (let (wire)
    (cl-letf (((symbol-function 'romacs-agent--line) (lambda (_ object _record) (setq wire object))))
      (romacs-agent--write session (romacs-agent-item text :user t)))
    (json-parse-string (json-serialize wire) :object-type 'plist)))

(defun romacs-agent-log-drop-tests--says-p (text wire)
  "Whether a string of WIRE, a message as JSON was read, holds TEXT."
  (cond ((stringp wire) (string-search text wire))
        ((vectorp wire) (seq-some (lambda (part) (romacs-agent-log-drop-tests--says-p text part)) wire))
        ((consp wire) (or (romacs-agent-log-drop-tests--says-p text (car wire)) (romacs-agent-log-drop-tests--says-p text (cdr wire))))))

(ert-deftest romacs-agent-log-drop-links-files-in-the-draft-and-sends-nothing ()
  "One edit after what is written, and the agent gets the names on RET."
  (dolist (harness '(claude codex agy))
    (dolist (floating '(t nil))
      (ert-info ((format "%s floating=%s" harness floating))
        (romacs-agent-log-drop-tests--with harness floating
          (romacs-agent-log-drop-tests--type "Compare")
          (should (equal (romacs-drop--says (selected-window) '("/a" "/b") 2 0) '(agent-attachment "Attach 2 files" "your draft")))
          (romacs-agent-log-drop-tests--drop dir "a.png" "b (1).txt" "μ%20.png")
          (let ((links (format "[image](%1$sa.png) [file](<%1$sb (1).txt>) [image](%1$sμ%%20.png)" dir)))
            (should (equal (romacs-agent-log--draft-raw) (concat "Compare " links " ")))
            (should (equal opened (if floating 1 0)))
            (should-not (or sent told))
            (with-current-buffer (romacs-agent-log--draft-buffer)
              ;; At once: never the links as they are written.  Only an image
              ;; is in the tray, the other is its name in the text.
              (should (equal (mapcar (lambda (item) (file-name-nondirectory (plist-get item :path))) romacs-attach-items)
                             '("a.png" "μ%20.png")))
              (goto-char (point-min))
              (search-forward "[file]")
              (should (string-match-p "\\`\u00a0[^ ]+\u00a0b\u00a0(1)\\.txt\u00a0\\'" (get-char-property (point) 'display)))
              (let ((last-command nil) (this-command 'undo) (inhibit-message t)) (undo)))
            (should (equal (romacs-agent-log--draft-raw) "Compare"))
            (romacs-agent-log-drop-tests--drop dir "a.png")
            (should-not sent)
            (romacs-agent-log--submit 'send)
            (should (equal sent (list (format "Compare [image](%sa.png)" dir))))
            (should (romacs-agent-log-drop-tests--says-p (car sent) (romacs-agent-log-drop-tests--wire session (car sent))))))))))

(ert-deftest romacs-agent-log-drop-typing-keeps-the-file-mark-and-tray ()
  (romacs-agent-log-drop-tests--with 'codex t
    (romacs-agent-log-drop-tests--drop dir "notes.txt")
    (with-current-buffer (romacs-agent-log--draft-buffer)
      (let ((mark (car romacs-agent-log-images--composer)) (updates 0))
        (should (overlayp mark))
        (cl-letf (((symbol-function 'romacs-attach-set-items) (lambda (_) (cl-incf updates))))
          (goto-char (point-max))
          (insert "read it")
          (romacs-agent-log-attach-sync))
        (should (eq mark (car romacs-agent-log-images--composer)))
        (should (zerop updates))))))

(ert-deftest romacs-agent-log-drop-root-has-a-name ()
  (romacs-agent-log-drop-tests--with 'codex t
    (funcall #'romacs-drop-files `(romacs-drop-files (,(selected-window) nil (0 . 0) 0) ,chat ("/") nil))
    (with-current-buffer (romacs-agent-log--draft-buffer)
      (should (string-search "/" (overlay-get (car romacs-agent-log-images--composer) 'display))))))

(ert-deftest romacs-agent-log-drop-adds-to-a-queued-message-being-edited ()
  (dolist (floating '(t nil))
    (romacs-agent-log-drop-tests--with 'claude floating
      (let ((item (romacs-agent-item "queued" :user t)))
        (setf (romacs-agent-queue session) (list item))
        (cl-letf (((symbol-function 'romacs-agent-store-queued-update) #'ignore)
                  ((symbol-function 'romacs-agent--dispatch-soon) #'ignore)
                  ((symbol-function 'romacs-agent-log-queue--target) (lambda () item)))
          (romacs-agent-log-queue-edit)
          (romacs-agent-log-drop-tests--drop dir "a.png")
          (should (eq romacs-agent-log-queue--editing item))
          (should (equal (romacs-agent-item-text item) "queued"))
          (romacs-agent-log-queue-put-back)
          (should (equal (romacs-agent-item-text item) (format "queued [image](%sa.png)" dir)))
          (should-not sent))))))

(ert-deftest romacs-agent-log-drop-refused-changes-no-draft ()
  "Neither while the draft is sent, nor for an agent on another computer."
  (dolist (floating '(t nil))
    (romacs-agent-log-drop-tests--with 'codex floating
      (romacs-agent-log-drop-tests--type "mine")
      (cl-flet ((refused (says)
                  (should (string-match-p says (romacs-drop--says (selected-window) '("/a") 1 0)))
                  (should-error (romacs-agent-log-drop-tests--drop dir "a.png") :type 'user-error)
                  (should (equal (list (romacs-agent-log--draft-raw) opened) '("mine" 0)))))
        (setf (romacs-agent-cwd session) "/ssh:elsewhere:/src/")
        (refused "another computer")
        (setf (romacs-agent-cwd session) dir)
        (cl-letf (((symbol-function 'romacs-agent-log--commands-p) #'ignore)) (refused "another computer"))
        (romacs-agent-log--submit 'send)
        (refused "being sent")
        (should (equal sent '("mine")))
        (romacs-agent-log--sending-ended)
        (romacs-agent-log-drop-tests--drop dir "a.png")
        (should (equal (romacs-agent-log--draft-raw) (format "mine [image](%sa.png) " dir)))))))

(ert-deftest romacs-agent-log-drop-links-no-name-a-link-cannot-hold ()
  "The rest is linked, the user told, and an empty draft stays unopened."
  (romacs-agent-log-drop-tests--with 'claude t
    (romacs-agent-log-drop-tests--drop dir "<b>.png" "a\001b" "a\177b" "two\nlines" "a\\_b.txt" "end\\")
    (should (equal (list (romacs-agent-log--draft-raw) opened (length told)) '("" 0 1)))
    (romacs-agent-log-drop-tests--drop dir "a>.txt" "[c].png")
    (should (equal (romacs-agent-log--draft-raw) (format "[image](%s[c].png) " dir)))
    (should (string-search "a>.txt" (car told)))
    (should-error (romacs-agent-log--link-files (list (concat dir "end\\"))) :type 'user-error)
    (should (equal (romacs-agent-log--draft-raw) (format "[image](%s[c].png) " dir)))))

(ert-deftest romacs-agent-log-drop-links-read-back-as-the-files ()
  "The link of each name it takes is, to who reads it as Markdown, a link to
that very name.  Defect: `a\\_b' was read as `a_b' and `end\\' as no link."
  (let ((reads (lambda (file)
                 (equal (nth 3 (car (romacs-markdown-links-in-string (concat "see " (romacs-agent-log-images-link file) " there")))) file))))
    (dolist (name '("plain.txt" "a b.txt" "a(b.txt" "a)b (1).txt" "a#b.txt" "αρχείο.txt" "μ%20.txt" "[c].txt" "a&b.txt"
                    "a\\b.txt" "a\\ b" "a*b_c`d.txt" "\\_x" "end\\" "a\\)" "a\\\\b" "a&amp;b" "a&#35;b"))
      (ert-info (name)
        (should (eq (romacs-agent-log-images-linkable-p (concat "/d/" name)) (funcall reads (concat "/d/" name))))))
    (should (funcall reads "/d/a\\b.txt"))
    (should-not (funcall reads "/d/\\_x"))))

(ert-deftest romacs-agent-log-drop-changes-no-draft-that-is-sent-meanwhile ()
  "Another turn sends it while the names of the files are looked up."
  (dolist (floating '(t nil))
    (romacs-agent-log-drop-tests--with 'claude floating
      (romacs-agent-log-drop-tests--type "mine")
      (let* ((draft (romacs-agent-log--draft-buffer)) (link (symbol-function 'romacs-agent-log-images-link))
             (state (lambda () (with-current-buffer draft (list (buffer-string) (point) buffer-undo-list)))) (before (funcall state)))
        (cl-letf (((symbol-function 'romacs-agent-log-images-link)
                   (lambda (file) (with-current-buffer chat (setq romacs-agent-log--sending "id")) (funcall link file))))
          (should-error (romacs-agent-log--link-files (list (concat dir "a.png"))) :type 'user-error))
        (should (equal (funcall state) before))
        (should (= opened 0))))))

(ert-deftest romacs-agent-log-drop-leaves-the-cursor-where-one-writes ()
  "Amid the draft it stays, in a composer's window, which the drop does not
select, as in the chat; from the draft's end or the transcript it goes
after the links, to write on there."
  (dolist (floating '(t nil))
    (ert-info ((format "floating=%s" floating))
      (romacs-agent-log-drop-tests--with 'agy floating
        (romacs-agent-log-drop-tests--type "mine")
        (let* ((draft (romacs-agent-log--draft-buffer)) (window (if floating (split-window) (selected-window)))
               (input (buffer-local-value 'romacs-agent-log--input draft))
               (last (lambda () (with-current-buffer draft (point-max)))))
          (set-window-buffer window draft)
          (dolist (from `(amid end . ,(unless floating '(transcript))))
            (set-window-point window (pcase from ('amid (+ input 2)) ('end (funcall last)) (_ 1)))
            (romacs-agent-log-drop-tests--drop dir "a.png")
            (should (= (window-point window) (if (eq from 'amid) (+ input 2) (funcall last))))
            (should (eq (window-buffer) chat))))))))

(ert-deftest romacs-agent-log-drop-in-a-narrowed-chat ()
  "The links go after the draft, not into what is shown, which stays."
  (romacs-agent-log-drop-tests--with 'claude nil
    (romacs-agent-log-draw session '(:type input :text "Earlier"))
    (romacs-agent-log--separator)
    (romacs-agent-log-drop-tests--type "mine")
    (narrow-to-region (point-min) romacs-agent-log--end)
    (let ((shown (buffer-string)))
      (romacs-agent-log-drop-tests--drop dir "a.png")
      (should (equal (buffer-string) shown)))
    (should (equal (romacs-agent-log--draft-raw) (format "mine [image](%sa.png) " dir)))))

;;; romacs-agent-log-drop-tests.el ends here
