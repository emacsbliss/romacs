;;; org-presentation-edit-tests.el --- Keep Org edits independent of display  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'org)
(require 'org-display)
(require 'org-display-headings)
(require 'org-display-items)
(require 'org-presentation-blocks)

(defmacro org-presentation-edit-tests--with (text &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (insert ,text)
       (org-mode)
       (goto-char 1)
       (setq-local org-presentation t)
       (org-display-refresh)
       (font-lock-ensure)
       ,@body)))

(defun org-presentation-edit-tests--drawers ()
  "What each properties drawer of the note shows for its name, nil for that."
  (run-hook-with-args 'pre-redisplay-functions (selected-window))
  (org-with-wide-buffer
   (goto-char (point-min))
   (cl-loop while (search-forward ":PROPERTIES:" nil t)
            collect (get-char-property (match-beginning 0) 'display))))

(ert-deftest org-presentation-edit-file-properties ()
  (let ((org-startup-folded 'nofold)
        (note ":PROPERTIES:\n:ID: file-id\n:VISIBILITY: folded\n:END:\n#+title: Notes\n* Entry\nBody\n"))
    (org-presentation-edit-tests--with note
      (should (invisible-p (line-beginning-position 2)))
      (should (equal (org-presentation-edit-tests--drawers) '("…")))
      (should-not (get-char-property 1 'before-string))
      (should-not (invisible-p (- (point-max) 2)))
      (org-cycle)
      (should-not (invisible-p (line-beginning-position 2)))
      (should (equal (org-presentation-edit-tests--drawers) '(nil)))
      (org-cycle)
      (should (equal (org-presentation-edit-tests--drawers) '("…")))
      (should (equal (buffer-string) note)))
    (org-presentation-edit-tests--with (concat note "#+startup: showeverything\n")
      (should-not (invisible-p (line-beginning-position 2)))
      (should (equal (org-presentation-edit-tests--drawers) '(nil))))))

(ert-deftest org-presentation-edit-heading-properties ()
  "A heading's folded drawer is a mark under its words, and open has its name."
  (let* ((org-startup-folded 'nofold)
         (entry "* Entry\nDEADLINE: <2026-05-02 Sat>\n  :PROPERTIES:\n  :ID: entry-id\n  :END:\nBody\n* Next\n")
         (note (concat ":PROPERTIES:\n:ID: file-id\n:END:\n" entry entry)))
    (org-presentation-edit-tests--with note
      (cl-flet ((shown () (org-presentation-edit-tests--drawers)))
        (should (equal (shown) '("…" "…" "…")))
        (search-forward "DEADLINE")
        (forward-line 1)
        (should (equal (get-text-property 0 'display (get-char-property (point) 'before-string)) '(space :width 2)))
        (dolist (open (list #'org-cycle #'org-fold-show-all #'org-fold-hide-drawer-toggle
                            (lambda () (romacs-org-chrome-open-drawer `(mouse-1 (,(selected-window) ,(point)))))))
          (ert-info ((format "%S" open))
            (dolist (narrow '(nil t))
              (when narrow (org-narrow-to-subtree))
              (funcall open)
              (should-not (nth 1 (shown)))
              (org-fold-hide-drawer-all)
              (widen)
              (should (equal (shown) '("…" "…" "…"))))))
        ;; A search opens the drawer it finds something in, and closes it.
        (goto-char 1)
        (dolist (found '("…" nil))
          (isearch-forward nil 1)
          (isearch-process-search-string "entry-id" "entry-id")
          (should (equal (shown) '("…" nil "…")))
          (if found (condition-case nil (isearch-cancel) (quit)) (isearch-exit))
          (should (equal (shown) (list "…" found "…"))))
        (org-fold-hide-drawer-all)
        ;; A fold taken along, and one hidden with its heading.
        (org-back-to-heading)
        (org-cycle)
        (should-not (nth 1 (shown)))
        (org-cycle)
        (should (equal (nth 1 (shown)) "…"))
        (should (equal (buffer-string) note))))))

(ert-deftest org-presentation-edit-drawer-mark-in-every-view ()
  "One mark for a drawer, however many windows show it, moved in once."
  (let ((org-startup-folded 'nofold) (window-min-width 2)
        (note "* Entry\n:PROPERTIES:\n:ID: a\n:END:\nText\n:PROPERTIES:\n:ID: b\n:END:\n"))
    (org-presentation-edit-tests--with note
      (cl-flet ((marks ()
                  (run-hook-with-args 'pre-redisplay-functions (selected-window))
                  (cl-loop for ov in (overlays-at 10) when (overlay-get ov 'display)
                           collect (and (overlay-get ov 'before-string) t))))
        ;; A drawer where Org reads no properties keeps its name.
        (org-fold-hide-drawer-all)
        (should (equal (org-presentation-edit-tests--drawers) '("…" nil)))
        (delete-other-windows)
        (dotimes (_ 3)
          (should (equal (marks) '(t)))
          (split-window nil nil t)
          (romacs-org-chrome-refresh-headings))
        ;; `org-indent-mode' moves the line itself, some time after it is on.
        (unwind-protect
            (progn (org-indent-mode 1)
                   (should (equal (marks) '(nil))))
          (org-indent-mode -1))
        (should (equal (marks) '(t)))))))

(ert-deftest org-presentation-edit-query-replace-in-a-fold ()
  "While a question shows what a fold holds, nothing says that is folded."
  (let ((org-startup-folded 'nofold) (search-invisible 'open) asked)
    (org-presentation-edit-tests--with "* Entry\n:PROPERTIES:\n:ID: needle\n:END:\n* Closed\nneedle\n"
      (org-fold-hide-drawer-all)
      (org-overview)
      (org-fold-show-entry)
      (org-fold-hide-drawer-all)
      (cl-flet ((shown ()
                  (list (car (org-presentation-edit-tests--drawers))
                        (seq-some (lambda (ov) (string-search "+1" (format "%s" (overlay-get ov 'display))))
                                  (overlays-in (- (point-max) 15) (- (point-max) 7))))))
        (let ((folded (shown)))
          (should (equal (car folded) "…"))
          (should (nth 1 folded))
          (cl-letf (((symbol-function 'read-event) (lambda (&rest _) (push (shown) asked) ?n))
                    ((symbol-function 'read-key) (lambda (&rest _) (push (shown) asked) ?n)))
            (query-replace "needle" "pin"))
          (should (equal (length asked) 2))
          (should-not (car (nth 1 asked)))
          (should-not (nth 1 (nth 0 asked)))
          (should (equal (car (nth 0 asked)) "…"))
          ;; The last question's place stays open, as a search's does.
          (should (equal (shown) (list (car folded) nil))))))))

(ert-deftest org-presentation-edit-clone-edits-its-own-line ()
  "The line at point is shown as its text in its own buffer and no other."
  (org-presentation-edit-tests--with "#+filetags: :one:two:\n* Head\n"
    (let* ((base (current-buffer)) (clone (clone-indirect-buffer nil nil)))
      (cl-flet ((shown-in (buffer line)
                  (switch-to-buffer buffer)
                  (goto-char (point-min))
                  (forward-line line)
                  (run-hooks 'post-command-hook)
                  (get-char-property 1 'display)))
        (unwind-protect
            ;; The base was on that line when it was cloned.
            (progn
              (should (equal (shown-in clone 1) "Tags   "))
              (should-not (stringp (with-current-buffer base (get-char-property 1 'display))))
              (should (equal (shown-in base 1) "Tags   "))
              (should-not (stringp (shown-in clone 0)))
              (should (equal (with-current-buffer base (get-char-property 1 'display)) "Tags   ")))
          (switch-to-buffer base)
          (kill-buffer clone))
        (should (equal (get-char-property 1 'display) "Tags   "))
        (should-not (stringp (shown-in base 0)))
        (setq-local org-presentation nil)
        (org-display-refresh)
        (should-not (get-char-property 1 'display))))))

(ert-deftest org-presentation-edit-clone-keeps-the-drawers-of-its-base ()
  "Folds are each buffer's own, and with them what a drawer shows.  A clone
that leaves Org takes none of the base's prefixes along."
  (let ((org-startup-folded 'nofold))
    (org-presentation-edit-tests--with "* Entry\n:PROPERTIES:\n:ID: a\n:END:\n- item\n"
      (jit-lock-fontify-now (point-min) (point-max))
      (let ((base (current-buffer))
            (clone (clone-indirect-buffer nil nil)))
        (unwind-protect
            (cl-flet ((shown (buffer) (switch-to-buffer buffer) (org-presentation-edit-tests--drawers)))
              (should (equal (shown clone) '("…")))
              (search-forward ":PROP")
              (org-cycle)
              (should (equal (shown clone) '(nil)))
              (should (equal (shown base) '("…")))
              (switch-to-buffer clone)
              (fundamental-mode)
              (switch-to-buffer base)
              (goto-char (point-min))
              (search-forward "- it")
              (should (get-text-property (point) 'wrap-prefix)))
          (switch-to-buffer base)
          (kill-buffer clone)))
      (setq-local org-presentation nil)
      (org-display-refresh)
      (should-not (get-text-property (point) 'wrap-prefix)))))

(ert-deftest org-presentation-edit-tags-use-source-columns ()
  (let ((org-tags-column -60))
    (dotimes (index 6)
      (let ((heading (concat (make-string (1+ index) ?*) " Read *bold*")))
        (org-presentation-edit-tests--with (concat heading " :old:\n")
          (romacs-org-chrome-refresh-headings)
          (org-align-tags)
          (should (= 60 (1- (line-end-position))))
          (org-set-tags '("ready"))
          (should (equal (buffer-substring-no-properties 1 (line-end-position))
                         (concat heading (make-string (- 53 (length heading)) ?\s)
                                 ":ready:"))))))))

(ert-deftest org-presentation-edit-checkbox-continuation ()
  (org-presentation-edit-tests--with "- [ ] Parent\n  - [X] Child\n\t  + [ ] Tabbed\n"
    (dolist (expected '(2 4 12))
      (should (= expected (org-list-item-body-column (point))))
      (forward-line 1))))

(ert-deftest org-presentation-edit-keep-manual-tag-column ()
  (let ((org-auto-align-tags nil))
    (org-presentation-edit-tests--with "**** Read this     :work:\n"
      (romacs-org-chrome-refresh-headings)
      (search-forward "Read")
      (org-return)
      (should (equal (buffer-string) "**** Read          :work:\nthis\n")))
    (org-presentation-edit-tests--with "**** Read          :work:\nthis\n"
      (romacs-org-chrome-refresh-headings)
      (forward-line)
      (org-delete-indentation nil)
      (should (equal (buffer-string) "**** Read this     :work:\n")))))

(defun org-presentation-edit-tests--keys (keys)
  "Dispatch KEYS through the command loop, including point adjustment."
  (let ((unread-command-events (append (kbd keys) '(f12)))
        (command-error-function nil)
        (overriding-local-map (make-sparse-keymap)))
    (set-keymap-parent overriding-local-map (current-local-map))
    (define-key overriding-local-map [f12] #'exit-recursive-edit)
    (recursive-edit)))

(ert-deftest org-presentation-edit-line-boundaries ()
  "A hidden delimiter must not make a line command cross a newline."
  (org-presentation-edit-tests--with "Intro line\n*Bold* starts this\nEnds in *mark*\nNext\n"
    ;; Give batch C-n the same landing just inside the star as a GUI window.
    (add-text-properties 12 13 '(front-sticky (invisible) rear-nonsticky (invisible)))
    (dolist (key '("C-a" "M-m"))
      (goto-char 1)
      (org-presentation-edit-tests--keys (concat "C-n " key))
      (should (= (point) 12))
      (org-presentation-edit-tests--keys "C-b")
      (should (= (point) 11)))
    (search-forward "Ends in ")
    (org-presentation-edit-tests--keys "M-f C-e")
    (should (= (point) 45))
    (org-presentation-edit-tests--keys "C-f")
    (should (= (point) 46)))
  ;; Cross the folded newline but stop before the visible one at 12.
  (org-presentation-edit-tests--with "Head\nhidden\nTail\n"
    (put-text-property 5 12 'invisible t)
    (goto-char 5)
    (org-presentation-edit-tests--keys "C-f")
    (should (= (point) 12))
    (org-presentation-edit-tests--keys "C-f")
    (should (= (point) 13))
    (org-presentation-edit-tests--keys "C-b C-b")
    (should (= (point) 4))))

(ert-deftest org-presentation-edit-delete-region ()
  "The two Delete keys honor the region.  C-d still deletes one character."
  (let ((delete-selection-mode nil) (transient-mark-mode t))
    (dolist (key '("DEL" "<deletechar>"))
      (org-presentation-edit-tests--with "see *bold*\n"
        (org-presentation-edit-tests--keys (concat "C-SPC C-e " key))
        (should (equal (buffer-string) "\n"))))
    (org-presentation-edit-tests--with "abc\n"
      (org-presentation-edit-tests--keys "C-SPC C-f C-d")
      (should (equal (buffer-string) "ac\n")))))

(ert-deftest org-presentation-edit-retype-mark ()
  (org-presentation-edit-tests--with "see *bold*\n"
    (end-of-line)
    (org-presentation-edit-tests--keys "DEL DEL")
    (font-lock-ensure)
    (org-presentation-edit-tests--keys "e r *")
    (font-lock-ensure)
    (should (invisible-p (1- (point))))
    (org-presentation-edit-tests--keys "DEL")
    (should (equal (buffer-string) "see *bolder*\n"))
    (should-not (invisible-p (1- (point))))))

(ert-deftest org-presentation-edit-nested-mark ()
  (org-presentation-edit-tests--with "*bold /it/ x*\n"
    (goto-char 7)
    (should (invisible-p (point)))
    (org-presentation-edit-tests--keys "C-d")
    (should (equal (buffer-string) "*bold /it/ x*\n"))
    (dolist (pos '(1 7 10 13)) (should-not (invisible-p pos)))))

(ert-deftest org-presentation-edit-insertion-above ()
  (org-presentation-edit-tests--with "see *bold*\nNext\n"
    (goto-char 7)
    (insert "x")
    (save-excursion (goto-char 1) (insert "Another paragraph\n"))
    (run-hooks 'post-command-hook)
    (should-not (invisible-p (- (point) 3)))
    (forward-line)
    (run-hooks 'post-command-hook)
    (search-backward "*bx")
    (should (invisible-p (point)))))

(ert-deftest org-presentation-edit-stay-inside-emphasis ()
  (org-presentation-edit-tests--with "a *bold* b /more/\nNext\n"
    (goto-char 5)
    (run-hooks 'post-command-hook)
    (should (invisible-p 3))
    (let ((last-command-event ?x)) (call-interactively #'org-self-insert-command))
    (font-lock-flush)
    (font-lock-ensure)
    (end-of-line)
    (run-hooks 'post-command-hook)
    (should-not (invisible-p 3))
    (should-not (invisible-p 9))
    (should (invisible-p 13))
    (forward-line)
    (run-hooks 'post-command-hook)
    (should (invisible-p 3))
    (should (invisible-p 9))))

(ert-deftest org-presentation-edit-delete-hidden-mark ()
  "The first delete exposes the syntax.  Repeating deletes just the mark."
  (dolist (case '((3 "C-d" "a bold* b\n") (4 "DEL" "a bold* b\n")
                  (8 "C-d" "a *bold b\n") (8 "<deletechar>" "a *bold b\n") (9 "DEL" "a *bold b\n")))
    (org-presentation-edit-tests--with "a *bold* b\n"
      (goto-char (car case))
      (let ((this-command (key-binding (kbd (cadr case)))))
        (save-restriction
          (when (= (point) 9) (narrow-to-region 5 (point-max)))
          (call-interactively this-command))
        (should (equal (buffer-string) "a *bold* b\n"))
        (should (= (point) (car case)))
        (should-not (invisible-p 3))
        (should-not (invisible-p 8))
        (call-interactively this-command)
        (font-lock-ensure)
        (should (equal (buffer-string) (nth 2 case)))
        (should-not (text-property-not-all 1 (point-max) 'invisible nil))))))

(ert-deftest org-presentation-edit-edge-and-undo ()
  "Type inside before the closer and outside after it.  Undo restores the pair."
  (dolist (pos '(8 9))
    (org-presentation-edit-tests--with "a *bold* b\nNext\n"
      (buffer-enable-undo)
      (goto-char pos)
      (let ((last-command-event ?!)) (call-interactively #'org-self-insert-command))
      (font-lock-ensure)
      (should (equal (buffer-string) (if (= pos 8) "a *bold!* b\nNext\n" "a *bold*! b\nNext\n")))
      (should (eq (not (invisible-p 3)) (= pos 8)))
      (primitive-undo 1 buffer-undo-list)
      (forward-line)
      (run-hooks 'post-command-hook)
      (font-lock-ensure)
      (should (equal (buffer-string) "a *bold* b\nNext\n"))
      (should (invisible-p 3))
      (should (invisible-p 8)))))

(ert-deftest org-presentation-edit-clone-and-split ()
  "The clone shares the fontification.  Only the editing buffer opens."
  (org-presentation-edit-tests--with "a *bold* b\nNext\n"
    (goto-char 5)
    (insert "x")
    (font-lock-ensure)
    (should-not (invisible-p 3))
    (let ((clone (clone-indirect-buffer nil nil)))
      (unwind-protect
          (with-current-buffer clone
            (should (invisible-p 3))
            (goto-char 5)
            (insert "y")
            (should-not (invisible-p 3))
            (forward-line)
            (run-hooks 'post-command-hook)
            (should (invisible-p 3)))
        (kill-buffer clone)))
    (should-not (invisible-p 3))
    (select-window (split-window-below))
    (forward-line)
    (run-hooks 'post-command-hook)
    (should (invisible-p 3))))

(ert-deftest org-presentation-edit-query-replace ()
  "A single command can visit two emphasized words on different lines."
  (org-presentation-edit-tests--with "a *bold* b\na *bold* b\nNext\n"
    (let ((unread-command-events (list ?y ?y)))
      (query-replace "ol" "ar"))
    (font-lock-ensure)
    (run-hooks 'post-command-hook)
    (should (equal (buffer-string) "a *bard* b\na *bard* b\nNext\n"))
    (should (invisible-p 3))
    (should-not (invisible-p 14))
    (forward-line)
    (run-hooks 'post-command-hook)
    (should (invisible-p 14))))

(ert-deftest org-presentation-edit-return-to-compact-closer ()
  (org-presentation-edit-tests--with "#+begin_quote\nText\n#+end_quote\n\nNext\n"
    (forward-line 2)
    (let ((close (point)))
      (should (equal " " (get-text-property (line-end-position) 'display)))
      (org-presentation-blocks--reveal)
      (should (equal (get-char-property close 'display) '(raise 0.0)))
      (forward-line)
      (org-presentation-blocks--reveal)
      (should (equal (get-char-property close 'display) '(raise 0.0)))
      (forward-line)
      (org-presentation-blocks--reveal)
      (should (equal " " (get-char-property close 'display)))
      (should-not (get-text-property (1- (point)) 'display)))))

(ert-deftest org-presentation-edit-tags-after-tab ()
  (let ((org-tags-column 20))
    (org-presentation-edit-tests--with "* A\tB :x:\n"
      (org-align-tags)
      (should (equal (buffer-string) (concat "* A\tB" (make-string 11 ?\s) ":x:\n"))))))

(ert-deftest org-presentation-edit-paragraph-after-closer ()
  (org-presentation-edit-tests--with "#+begin_quote\nText\n#+end_quote\n\nNext\n"
    (forward-line 3)
    (let ((newline (1- (point))))
      (should (get-text-property newline 'display))
      (org-presentation-blocks--reveal)
      (insert "AboveCode")
      (org-presentation-blocks--reveal)
      (font-lock-fontify-region (line-beginning-position) (line-end-position))
      (should-not (get-text-property newline 'display)))))

(ert-deftest org-presentation-edit-attribute-label ()
  (org-presentation-edit-tests--with "Intro\n#+ATTR_HTML: :width 100%\n[[file:plot.svg]]\n"
    (forward-line)
    (should (equal (get-text-property (point) 'display) "HTML"))
    (org-presentation-blocks--reveal)
    (should (equal (get-char-property (point) 'display) '(raise 0.0)))
    (should (looking-at-p "#[+]ATTR_HTML: :width 100%"))))

(ert-deftest org-presentation-edit-arrow-follows-text ()
  (org-presentation-edit-tests--with "a -> b\n"
    (buffer-enable-undo)
    (should (equal (get-text-property 3 'display) "→"))
    (delete-region 4 5)
    (font-lock-ensure)
    (should-not (get-text-property 3 'display))
    (primitive-undo 1 buffer-undo-list)
    (font-lock-ensure)
    (should (equal (get-text-property 3 'display) "→"))
    (put-text-property 3 5 'display "foreign")
    (font-lock-flush)
    (font-lock-ensure)
    (should (equal (get-text-property 3 'display) "foreign"))))

(ert-deftest org-presentation-edit-reveal-does-not-hide-plain-text ()
  (org-presentation-edit-tests--with "a *bold* b\n"
    (goto-char 5)
    (insert "x")
    (delete-region 3 4)
    (font-lock-ensure)
    (goto-char (point-max))
    (run-hooks 'post-command-hook)
    (should-not (text-property-not-all 1 (point-max) 'invisible nil))))

(ert-deftest org-presentation-edit-metadata-at-point ()
  (org-presentation-edit-tests--with "  #+title: Read me\n#+author: A\n"
    (buffer-enable-undo)
    (goto-char 5)
    (org-presentation-blocks--reveal)
    (should (equal (get-char-property 3 'display) '(raise 0.0)))
    (should (equal (get-char-property (line-beginning-position 2) 'display) "Author "))
    (forward-line)
    (org-presentation-blocks--reveal)
    (should (equal (get-char-property (point) 'display) '(raise 0.0)))
    (should (equal (get-char-property 3 'display) ""))
    (should-not (get-char-property 2 'display))
    (should-not buffer-undo-list)))

(ert-deftest org-presentation-edit-tags-at-the-head ()
  "A note's tags are a row like its author's, and the line at point its text."
  (org-presentation-edit-tests--with "#+title: Beds\n#+FILETAGS: :garden:raised_beds: \n#+startup: showall\n"
    (cl-flet ((shown ()
                (save-excursion
                  (goto-char (point-min))
                  (forward-line 1)
                  (cl-loop while (not (eolp))
                           for next = (next-single-char-property-change (point) 'display nil (pos-eol))
                           for display = (get-char-property (point) 'display)
                           concat (if (stringp display) display (buffer-substring-no-properties (point) next))
                           do (goto-char next))))
              (point-to (line) (goto-char (point-min)) (forward-line line) (org-presentation-blocks--reveal)))
      (should (equal (shown) "Tags   garden · raised_beds"))
      (should (eq (get-text-property (+ (string-search "garden" (buffer-string)) 1) 'face) 'org-document-info))
      (should (eq (get-text-property (pos-bol 2) 'face) 'org-document-info-keyword))
      (point-to 1)
      (should (equal (shown) "#+FILETAGS: :garden:raised_beds: "))
      ;; What is typed there is shown as it is, and as tags once left.
      (end-of-line)
      (delete-char -1)
      (insert "new:")
      (font-lock-ensure)
      (should (equal (shown) "#+FILETAGS: :garden:raised_beds:new:"))
      (point-to 2)
      (should (equal (shown) "Tags   garden · raised_beds · new"))
      ;; However they are set apart, and with no colons at all.
      (dolist (tags '(":garden: :beds: " "garden beds"))
        (goto-char (point-min))
        (forward-line 1)
        (delete-region (+ (point) 11) (pos-eol))
        (goto-char (+ (point) 11))
        (insert " " tags)
        (font-lock-ensure)
        (point-to 2)
        (should (equal (shown) "Tags   garden · beds"))
        (should (eq (get-text-property (1+ (string-search "beds" (buffer-string))) 'face) 'org-document-info)))
      ;; And the line that says how it opens is no louder than those labels.
      (should-not (text-property-not-all (point) (pos-eol) 'face 'org-document-info-keyword)))))

(ert-deftest org-presentation-edit-copies-what-is-written ()
  "What a note shows for its text stays behind when that is killed and yanked."
  (org-presentation-edit-tests--with
      "#+author: A\n#+filetags: :one:two:\n- [ ] a -> b\n* H\n#+begin_quote\nq\n#+end_quote\n#+begin_src sh\nls\n#+end_src\n"
    ;; Another's can be the very string ours is, right after it.
    (put-text-property 11 12 'display (get-text-property 1 'display))
    (dolist (ours '(display romacs-block line-prefix))
      (should (text-property-not-all 13 (point-max) ours nil)))
    (kill-new "")
    (copy-region-as-kill (point-min) (point-max))
    (let ((written (buffer-string)))
      (with-temp-buffer
        (fundamental-mode)
        (yank)
        (should (equal (buffer-string) written))
        (should (equal (get-text-property 11 'display) "Author "))
        (put-text-property 11 12 'display nil)
        (dolist (ours '(display romacs-block line-prefix wrap-prefix org-presentation-blocks org-display-items))
          (ert-info ((symbol-name ours))
            (should-not (text-property-not-all (point-min) (point-max) ours nil))))))))

(ert-deftest org-presentation-edit-pastes-a-bare-subtree ()
  "What Org and Evil insert themselves, and do not yank, is bare as well."
  (org-presentation-edit-tests--with "* Head a -> b\n- [ ] one\n"
    (should (text-property-not-all 1 (point-max) 'display nil))
    (kill-new "")
    (org-copy-subtree)
    (with-temp-buffer
      (org-paste-subtree 1)
      (should (string-search "a -> b" (buffer-string)))
      (dolist (ours '(display org-presentation-blocks org-display-items))
        (should-not (text-property-not-all (point-min) (point-max) ours nil))))))

(ert-deftest org-presentation-edit-copies-from-a-plain-clone ()
  "A buffer of the note's text that is no note shows and copies it as well."
  (org-presentation-edit-tests--with "#+filetags: :one:two:\n* Head a -> b\n"
    (goto-char (point-max))
    (org-presentation-blocks--reveal)
    (let ((clone (clone-indirect-buffer nil nil)))
      (unwind-protect
          (progn
            (with-current-buffer clone
              (fundamental-mode)
              (should (equal (get-char-property 1 'display) "Tags   "))
              (kill-new "")
              (copy-region-as-kill (point-min) (point-max)))
            (dolist (whole-lines '(nil t))
              ;; Evil pastes those with a handler that leaves all properties.
              (when whole-lines
                (put-text-property 0 (length (car kill-ring)) 'yank-handler '(insert nil t) (car kill-ring)))
              (with-temp-buffer
                (yank)
                (dolist (ours '(display org-presentation-blocks org-display-items))
                  (should-not (text-property-not-all (point-min) (point-max) ours nil))))))
        (kill-buffer clone)))))

(defconst org-presentation-edit-tests--foreign-yanks
  '(with-temp-buffer
     (insert "ab\ncd\n" (propertize "ef" 'display "E") "\n")
     (cl-flet ((yanked ()
                 (with-temp-buffer
                   (yank)
                   (list (buffer-substring-no-properties 1 (point-max))
                         (text-property-not-all 1 (point-max) 'display nil)))))
       (list (featurep 'org-display-headings)
             (let ((text (buffer-string))) (eq text (org-display--as-text text)))
             (progn (copy-region-as-kill 1 (point-max)) (yanked))
             (progn (goto-char 1) (rectangle-mark-mode 1) (goto-char 9) (copy-region-as-kill 1 9 t) (yanked)))))
  "Whether a note was ever shown here, whether another's text is left as it is,
and what yanking that gives, all of it and a rectangle.")

(ert-deftest org-presentation-edit-yanks-before-any-note ()
  "With Org loaded and no note shown yet, another's text is yanked as it is."
  (with-temp-buffer
    (let ((status (call-process (expand-file-name invocation-name invocation-directory) nil '(t nil) nil
                                "-Q" "--batch" "-l" "org" "--eval"
                                (format "(prin1 %S)" org-presentation-edit-tests--foreign-yanks))))
      (should (equal (read (buffer-string)) '(nil t ("ab\ncd\nef\n" 7) ("a\nc\nef" 5))))
      (should (equal status 0)))))

(ert-deftest org-presentation-edit-release-while-narrowed ()
  (org-presentation-edit-tests--with
      "* Head\na -> b\n#+begin_example\nText\n#+end_example\n* Second\nBody\n"
    (buffer-enable-undo)
    (search-forward "* Second")
    (let ((pos (point)))
      (save-restriction
        (narrow-to-region (line-beginning-position) (point-max))
        (let ((low (point-min)))
          (setq-local org-presentation nil)
          (org-display-refresh)
          (should (= (point-min) low))
          (should (= (point) pos))))
      (font-lock-ensure)
      (should-not buffer-undo-list)
      (should-not (text-property-not-all 1 pos 'display nil))
      (goto-char 1)
      (search-forward "Text")
      (should (get-text-property (1- (point)) 'romacs-block)))))

(provide 'org-presentation-edit-tests)
;;; org-presentation-edit-tests.el ends here
