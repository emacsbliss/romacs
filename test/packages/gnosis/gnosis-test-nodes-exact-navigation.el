;;; gnosis-test-nodes-exact-navigation.el --- Reveal chosen IDs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.
;; Author: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; Explicit destination navigation must not restore a restriction over its ID.

;;; Code:

(require 'gnosis-test-node-selection)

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
