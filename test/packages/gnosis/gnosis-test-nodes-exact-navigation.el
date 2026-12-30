;;; gnosis-test-nodes-exact-navigation.el --- Reveal chosen IDs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.
;; Author: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; Explicit destination navigation must not restore a restriction over its ID.

;;; Code:

(require 'gnosis-test-node-selection)
(ert-deftest gnosis-test-nodes-journal-link-round-trip ()
  "An indexed journal opens in place and returns, whether already open or closed."
  (gnosis-test-node-selection--with-vault
    (let ((file (gnosis-test-node-selection--file
                 "diary.org" "root" "Diary" nil
                 "* Day\n:PROPERTIES:\n:ID: today\n:END:\n" t))
          (source (gnosis-test-node-selection--file "source.org" "s" "Source" nil "[[id:today]]")))
      (delete-other-windows)
      (find-file source)
      (search-forward "id:today")
      (dotimes (_ 2)
        (let ((start (point)) (window (selected-window)))
          (org-open-at-point)
          (should (equal file buffer-file-name))
          (should (equal (window-list) (list window)))
          (should (equal (org-id-get) "today"))
          (let ((last-command 'org-open-at-point)) (call-interactively #'org-mark-ring-goto))
          (should (equal (list buffer-file-name (point)) (list source start))))))))

(ert-deftest gnosis-test-nodes-index-beats-stale-org-location ()
  "Another visited file with the same ID cannot redirect an indexed visit."
  (gnosis-test-node-selection--with-vault
    (let ((file (gnosis-test-node-selection--file "one.org" "one" "One"))
          (other (expand-file-name "outside.org" gnosis-dir))
          (org-id-locations (make-hash-table :test #'equal)))
      (with-temp-file other (insert "* Stale\n:PROPERTIES:\n:ID: one\n:END:\n"))
      (find-file other)
      (puthash "one" other org-id-locations)
      (gnosis-nodes-goto-id "one")
      (should (equal file buffer-file-name)))))

(ert-deftest gnosis-test-nodes-backlink-returns-from-selected-child ()
  "Pick a child even when its elder sibling links to the same destination."
  (gnosis-test-node-selection--with-vault
    (gnosis-test-node-selection--file
     "tree.org" "tree" "Tree" nil
     "* First\n:PROPERTIES:\n:ID: a\n:END:\n[[id:d][older]]\n* Second\n:PROPERTIES:\n:ID: b\n:END:\n[[id:d][younger]]\n")
    (gnosis-test-node-selection--file "dest.org" "d" "Destination")
    (gnosis-nodes-goto-id "d")
    (let ((start (point))
          (gnosis-nodes-completing-read-func
           (lambda (_ choices) (seq-find (lambda (s) (string-match-p "Second" s)) choices))))
      (gnosis-nodes-visit-backlinks)
      (should (looking-at "younger"))
      (let ((last-command 'org-open-at-point)) (call-interactively #'org-mark-ring-goto))
      (should (equal (list (gnosis-org-get-id) (point)) (list "d" start))))))


(ert-deftest gnosis-test-nodes-visit-title-retains-file-id ()
  "The cursor reaches the file title, where tags still belong to the file."
  (gnosis-test-node-selection--with-vault
    (let ((file (gnosis-test-node-selection--file
                 "plants.org" "plants" "Plants" nil
                 "* Seeds\n:PROPERTIES:\n:ID: seeds\n:END:\n")))
      (gnosis-nodes-goto-id "plants")
      (should (equal buffer-file-name file))
      (should (looking-at "Plants"))
      (should (equal (gnosis-org-get-id) "plants"))
      (gnosis-nodes-insert-tags '("garden"))
      (should (equal (gnosis-nodes--filetags) '("garden")))
      (gnosis-nodes-goto-id "seeds")
      (should (org-at-heading-p))
      (should (equal (gnosis-org-get-id) "seeds")))))

(ert-deftest gnosis-test-nodes-backlink-reveals-first-reference ()
  "The backlink picker reveals the first actual citation in the source node."
  (dolist (body '("* Read [[id:dest][first]]"
                  "* Read\n:PROPERTIES:\n:SEE: [[id:other]] [[id:dest][first]]\n:END:"
                  "* Read\nText [[id:dest][first]]"))
    (gnosis-test-node-selection--with-vault
      (let* ((file (gnosis-test-node-selection--file
                    "source.org" "source" "Source" nil
                    (concat "* Parent\n*" body "\nAgain [[id:dest][second]]\n")))
             (gnosis-nodes-completing-read-func
              (lambda (_prompt values) (car (all-completions "" values)))))
        (gnosis-test-node-selection--file "dest.org" "dest" "Destination")
        (find-file file)
        (org-fold-hide-drawer-all)
        (org-fold-hide-sublevels 1)
        (gnosis-nodes-goto-id "dest")
        (gnosis-nodes-visit-backlinks)
        (should (equal buffer-file-name file))
        (should (looking-at "first"))
        (should-not (org-invisible-p))
        (should (eq (key-binding (kbd "C-c C-x B")) #'gnosis-nodes-visit-backlinks))))))

(ert-deftest gnosis-test-nodes-follow-and-return ()
  "Org follows unvisited notes and walks the mark ring in reverse."
  (gnosis-test-node-selection--with-vault
    (let ((org-return-follows-link t)
          (one (gnosis-test-node-selection--file "one.org" "one" "One" nil "[[id:two]]"))
          (two (gnosis-test-node-selection--file "two.org" "two" "Two" nil "[[id:end]]"))
          (end (gnosis-test-node-selection--file "end.org" "end" "End"))
          last-command this-command)
      (find-file one)
      (search-forward "id:two")
      (let ((start (point)))
        (call-interactively (key-binding (kbd "RET")))
        (should (equal buffer-file-name two))
        (search-forward "id:end")
        (let ((middle (point)))
          (call-interactively (key-binding (kbd "C-c C-o")))
          (should (equal buffer-file-name end))
          (setq this-command (key-binding (kbd "C-c &")))
          (call-interactively this-command)
          (should (equal (list buffer-file-name (point)) (list two middle))))
        (setq last-command this-command)
        (call-interactively this-command)
        (should (equal (list buffer-file-name (point)) (list one start)))))))

(ert-deftest gnosis-test-nodes-exact-navigation-public-key ()
  "The public link key reveals node/journal siblings, retaining dirty text."
  (dolist (journal '(nil t))
    (dolist (same '(nil t))
      (gnosis-test-node-selection--with-vault
        (let* ((file (gnosis-test-node-selection--file
                      "destination.org" "root" "Root" nil
                      (concat "* One\n:PROPERTIES:\n:ID: one\n:END:\n"
                              "[[id:two][Two]]\n"
                              "* Two\n:PROPERTIES:\n:ID: two\n:END:\nTwo text.\n")
                      journal))
               (destination (find-file-noselect file)))
          (with-current-buffer destination
            (goto-char (point-max))
            (insert "Unsaved destination draft.\n")
            (goto-char (point-min))
            (search-forward "* One")
            (org-narrow-to-subtree)
            (search-forward "[[id:two]")
            (backward-char 3))
          (let ((text (with-current-buffer destination
                        (save-restriction (widen) (buffer-string))))
                (hooks (buffer-local-value 'after-save-hook destination)))
            (with-temp-buffer
              (org-mode)
              (gnosis-nodes-mode 1)
              (insert "* Source\n[[id:two][Two]]\n* Other\nKeep hidden.\n")
              (goto-char (point-min))
              (org-narrow-to-subtree)
              (search-forward "[[id:two]")
              (backward-char 3)
              (let ((origin (current-buffer))
                    (point (point))
                    (restriction (cons (point-min) (point-max))))
                (when same (set-buffer destination))
                (should (eq (key-binding (kbd "C-c C-o")) #'org-open-at-point))
                (call-interactively (key-binding (kbd "C-c C-o")))
                (should (eq (current-buffer) destination))
                (should (equal (org-id-get) "two"))
                (should-not (buffer-narrowed-p))
                (should-not (invisible-p (point)))
                (should (equal (buffer-string) text))
                (should (buffer-modified-p))
                (should (equal after-save-hook hooks))
                (should (derived-mode-p 'org-mode))
                (unless same
                  (with-current-buffer origin
                    (should (= (point) point))
                    (should (equal (cons (point-min) (point-max)) restriction))))))))))))

(provide 'gnosis-test-nodes-exact-navigation)
;;; gnosis-test-nodes-exact-navigation.el ends here
