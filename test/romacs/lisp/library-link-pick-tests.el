;;; library-link-pick-tests.el --- Insert citations by hand  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Exercise the shared link reader from the modes that insert links.

;;; Code:

(require 'library-ui-tests)
(require 'romacs-agent-test-state)
(require 'romacs-agent)
(require 'romacs-agent-log)
(require 'romacs-agent-composer)
(require 'romacs-markdown-mode)

(defun library-link-pick-tests--visit (record)
  "Show the page of the synthetic book in bookmark RECORD."
  (set-buffer (get-buffer-create " *Picked book*"))
  (insert (format "Page %d" (bookmark-prop-get record 'page))))

;; Defect: a queued RET accepts the old first row, or exits on an empty
;; result, when no idle turn ran between typing and accepting.
(ert-deftest library-link-pick-before-idle ()
  (library-ui-tests--with '(("demo:old" "Alpha" :type book :opened 200.0))
    (library--write-entry
     (library-scan-entry '("demo:new" "Βίος" :type book
                           :place ((handler . library-link-pick-tests--visit) (page . 17)))
                         '("Shelf")))
    (switch-to-buffer (generate-new-buffer " *Note*"))
    (org-mode)
    (let ((minibuffer-setup-hook (cdr minibuffer-setup-hook)) (id (library-ui-tests--id "demo:new")))
      (execute-kbd-macro (kbd "C-c C-l library: RET absent RET C-a C-k βίος RET"))
      (should (equal (buffer-string) (format "[[library:%s][Βίος]]" id)))
      (should (= (point) (point-max)))
      (should (caar (library--select "SELECT digest FROM items WHERE id = ?" id)))
      (goto-char 4)
      (org-open-at-point)
      (should (equal (with-current-buffer " *Picked book*" (buffer-string)) "Page 17")))))

;; Defect: region text or the selected page is lost when the command
;; returns from a second prompt, or plain RET also pins the saved page.
(ert-deftest library-link-pick-where-left ()
  (library-ui-tests--with '(("demo:one" "Atlas" :type book :place ((page . 9)))
                            ("demo:two" "Index" :type book))
    (let ((id (library-ui-tests--id "demo:one")))
      (switch-to-buffer (generate-new-buffer " *Note*"))
      (org-mode)
      (insert "Read the maps")
      (set-mark 6)
      (activate-mark)
      (execute-kbd-macro (kbd "C-c C-l Library RET <down> C-p M-RET"))
      (should (equal (buffer-string) (format "Read [[library:%s::page=9][the maps]]" id)))
      (goto-char 9)
      (execute-kbd-macro (kbd "C-c C-l RET C-e ! RET"))
      (should (equal (buffer-string) (format "Read [[library:%s::page=9][the maps!]]" id))))))

;; Defect: the chat map inherits inspection from the transcript, or a
;; Markdown target goes through Org escaping instead of the shared formatter.
(ert-deftest library-link-pick-markdown-and-chat ()
  (library-ui-tests--with '(("demo:one" "Atlas" :type book) ("demo:two" "Map ] key" :type book
                            :place ((handler . library-link-pick-tests--visit) (page . 5))))
    (let ((id (library-ui-tests--id "demo:two")))
      (dolist (mode '(romacs-markdown-mode codex claude agy))
        (switch-to-buffer (generate-new-buffer " *Draft*"))
        (if (eq mode 'romacs-markdown-mode) (romacs-markdown-mode)
          (romacs-agent-log-mode)
          (setq romacs-agent-log--session (romacs-agent--make :id (symbol-name mode) :harness mode
                                                             :provider (symbol-name mode) :state 'idle :caught-up t)
                romacs-agent-log--end (point-min-marker) romacs-agent-log--input (point-min-marker))
          (switch-to-buffer (romacs-agent-composer-buffer (current-buffer))))
        (execute-kbd-macro (kbd "C-c C-l Library RET C-n RET"))
        (should (equal (buffer-string) (format "[Map \\] key](library:%s)" id)))
        (should (equal (nth 3 (romacs-markdown-link-at 2)) (concat "library:" id)))
        (goto-char 2)
        (romacs-markdown-follow-link)
        (should (equal (with-current-buffer " *Picked book*" (buffer-string)) "Page 5"))
        (kill-buffer " *Picked book*")))))

;; Defect: reusing the Library overwrites its search, selection or scroll
;; on quit.  The saved desktop recipe must still describe the user's view.
(ert-deftest library-link-pick-quit ()
  (library-ui-tests--with (library-ui-tests--books 70)
    (library-ui-tests--keys "/ book RET" "n n n n n n")
    (let* ((screen (current-buffer)) (window (selected-window))
           (saved (funcall desktop-save-buffer nil)) (at (point))
           (note (split-window-right)) (kill-ring '("keep")))
      (set-window-start window (line-beginning-position -2))
      (select-window note)
      (switch-to-buffer (generate-new-buffer " *Note*"))
      (org-mode)
      (insert "Some text")
      (let ((start (window-start window)))
        (dolist (keys '("C-c C-l C-g" "C-c C-l Library RET 005 C-g"))
          (library-ui-tests--keys keys)
          (should (eq (selected-window) note))
          (should (equal (buffer-string) "Some text"))
          (should (equal kill-ring '("keep")))
          (should (eq (window-buffer window) screen))
          (should (= at (window-point window)))
          (should (= start (window-start window)))
          (with-current-buffer screen (should (equal saved (funcall desktop-save-buffer nil)))))))))

;; Defect: a stored title hides the Library picker or loses its actual
;; target, and accepting arbitrary input substitutes an unrelated candidate.
(ert-deftest library-link-pick-stored-and-literal ()
  (library-ui-tests--with nil
    (switch-to-buffer (generate-new-buffer " *Note*"))
    (org-mode)
    (let ((org-stored-links '(("https://example.org" "Library")))
          (org-link-keep-stored-after-insertion nil))
      (execute-kbd-macro (kbd "C-c C-l RET"))
      (should (equal (buffer-string) "[[https://example.org][Library]]"))
      (should-not org-stored-links)
      (insert " ")
      (let ((kill-ring '("https://example.org/p?q=1")))
        (execute-kbd-macro (kbd "C-c C-l C-y RET RET")))
      (should (string-suffix-p "[[https://example.org/p?q=1]]" (buffer-string))))))

;; Defect: a package's completion opens another window, leaving the
;; insertion in that buffer.  Also check local abbrevs and prefix reversal.
(ert-deftest library-link-pick-external ()
  (library-ui-tests--with nil
    (switch-to-buffer (generate-new-buffer " *Note*"))
    (org-mode)
    (let* ((origin (current-buffer))
           (org-link-abbrev-alist-local '(("docs" . "https://example.org/%s")))
           (org-link-parameters
            (cons (list "sample" :complete
                        (lambda () (switch-to-buffer (generate-new-buffer " *Choice*")) "sample:x"))
                  org-link-parameters))
           (org-stored-links '(("https://example.org" "Example")))
           (org-link-keep-stored-after-insertion t))
      (execute-kbd-macro (kbd "C-u C-u C-u C-c C-l RET"))
      (should-not org-stored-links)
      (insert " ")
      (execute-kbd-macro (kbd "C-c C-l docs: RET index RET manual RET"))
      (insert " ")
      (execute-kbd-macro (kbd "C-c C-l Sample RET test RET"))
      (should (eq origin (current-buffer)))
      (should (equal (buffer-string) "[[https://example.org][Example]] [[docs:index][manual]] [[sample:x][test]]")))))

(provide 'library-link-pick-tests)
;;; library-link-pick-tests.el ends here
