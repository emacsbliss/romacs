;;; vc-icon-tests.el --- Open version control views follow the icons' options  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'vc-status-tests))
(require 'vc-review)
(require 'vc-region-history)

(defun vc-icon-tests--wait (done)
  "Wait until DONE, a function, says so."
  (let ((deadline (+ (float-time) 20)))
    (while (and (not (funcall done)) (< (float-time) deadline)) (accept-process-output nil 0.02))
    (should (funcall done))))

(defun vc-icon-tests--glyphs ()
  "The glyphs of Romacs Icons this buffer's text and header line show."
  (run-hook-with-args 'pre-redisplay-functions (get-buffer-window))
  (seq-filter (lambda (c) (or (<= #xe000 c #xf8ff) (>= c #xf0000)))
              (concat (buffer-string) (format "%s" header-line-format))))

(defun vc-icon-tests--follows (name)
  "Turn icons off and on: the view NAME, this buffer, has none, then all again.
Its folds, patches and the row at point stay, and no process is started."
  (font-lock-ensure)
  (let ((text (buffer-substring-no-properties (point-min) (point-max)))
        (row (lambda () (list (line-number-at-pos) (romacs-sections-at))))
        (hidden (lambda () (mapcar #'romacs-section-hidden (romacs-sections-roots)))) before)
    (should (cons name (vc-icon-tests--glyphs)))
    (setq before (list (funcall row) (funcall hidden)))
    (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (error "%s started a process" name))))
      (romacs-icons-mode -1)
      (should (equal (list name (vc-icon-tests--glyphs)) (list name nil)))
      (should (equal (list (funcall row) (funcall hidden)) before))
      (romacs-icons-mode 1)
      (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
      (should (equal (list (funcall row) (funcall hidden)) before)))))

(ert-deftest vc-icon-open-views-follow-the-options ()
  "Each view open is drawn again from what it has read."
  (vc-status-tests--with-repo
    (let ((romacs-icons-mode t) (romacs-icons--font t) (romacs-icons-source 'romacs) (romacs-icons-ascii nil)
          (romacs-icons-surfaces '(dired ibuffer completion vc)))
      (vc-status-tests--git root "branch" "-q" "topic")
      (vc-status-tests--git root "worktree" "add" "-q" (expand-file-name "tree" scratch) "topic")
      (vc-status-tests--git (expand-file-name "tree" scratch) "commit" "-q" "--allow-empty" "-m" "topic work")
      (vc-status-tests--git root "checkout" "-q" "-b" "work" "--track" "main")
      (vc-status-tests--write root "b.txt" "ahead\n")
      (vc-status-tests--git root "commit" "-q" "-am" "ahead")
      (vc-status-tests--write root "a.txt" "changed\n")
      (vc-status-tests--write root "new.txt" "new\n")
      (vc-status-tests--open root)
      (romacs-sections-collapse (vc-status-tests--section 'recent))
      (let ((file (car (romacs-section-children (vc-status-tests--section 'unstaged)))))
        (romacs-sections-expand-all (list file))
        (vc-icon-tests--wait (lambda () (romacs-section-children file)))
        (goto-char (romacs-section-start file)))
      (vc-icon-tests--follows "Status")
      (set-buffer (vc-change-show root "HEAD" :worktree))
      (vc-icon-tests--wait (lambda () (and (not (vc-change-busy-p)) (romacs-sections-roots))))
      (goto-char (romacs-section-start (car (romacs-sections-roots))))
      (vc-change-toggle-reviewed)
      (vc-icon-tests--follows "Change")
      (let ((default-directory root)) (vc-review))
      (vc-icon-tests--wait (lambda () (and vc-review--work (not vc-review--loading) (null (process-list)))))
      (vc-review--draw)
      (vc-icon-tests--follows "Review")
      (set-buffer (vc-region-history-show root 'Git "a.txt" '(:lines 1 . 1)))
      (vc-icon-tests--wait (lambda () vc-region-history--done))
      (vc-icon-tests--follows "Region history"))))

(ert-deftest vc-icon-counts-keep-their-direction ()
  "Ahead and behind are told apart by a mark where no icon does."
  (let ((romacs-icons-mode t) (romacs-icons--font t) (romacs-icons-source 'romacs) (romacs-icons-ascii nil)
        (romacs-icons-surfaces '(vc)) (roles romacs-icons-alist)
        (shown (lambda () (substring-no-properties (vc-status-render--ab 1 2)))))
    (should (equal (funcall shown) (concat (vc-icon 'vc-ahead) " 1 " (vc-icon 'vc-behind) " 2")))
    (let ((romacs-icons-ascii t)) (should (equal (funcall shown) "+1 -2")))
    (let ((romacs-icons-mode nil)) (should (equal (funcall shown) "+1 -2")))
    (let ((romacs-icons-alist (append '((vc-ahead nil nil nil) (vc-behind nil nil nil)) roles)))
      (should (equal (funcall shown) "+1 -2"))
      (let ((row '(:ahead 1 :behind 2)))
        (should (equal (substring-no-properties (vc-review--counts row (vc-review-count-widths (list row)))) "+1 -2"))))))

;;; vc-icon-tests.el ends here
