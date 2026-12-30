;;; gnosis-test-link-here.el --- Copying and returning to citations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:
(require 'ert)
(require 'gnosis-test-helpers)
(require 'gnosis-review)
(require 'gnosis-dashboard-themata)
(require 'gnosis-model-explore)
(require 'gnosis-backlinks)
(require 'romacs-markdown-mode)
(require 'romacs-markdown-links)
(require 'documents)

(defun gnosis-test-link--copy (link title)
  "Copy here and check the destinations parsed by both readers."
  (let ((kill-ring nil) (org-stored-links nil))
    (romacs-link-copy)
    (should (equal (car org-stored-links) (list link title)))
    (with-temp-buffer (yank) (should (equal (buffer-string) (format "%s (%s)" title link))))
    (with-temp-buffer
      (org-mode)
      (yank)
      (goto-char 2)
      (should (equal link (org-element-property :raw-link (org-element-context)))))
    (with-temp-buffer
      (romacs-markdown-mode)
      (yank)
      (should (equal link (nth 3 (romacs-markdown-link-at 2)))))))

(ert-deftest gnosis-link-copy-uses-the-heading-only-with-consent ()
  (gnosis-test-with-db
    (with-temp-buffer
      (org-mode)
      (setq buffer-file-name (expand-file-name "journal.org" gnosis-dir))
      (insert ":PROPERTIES:\n:ID: root\n:END:\n#+title: Morning ]] [notes]\n")
      (gnosis-test-link--copy "id:root" "Morning ]] [notes]")
      (insert "* Afternoon\n")
      (should-not (romacs-link-here))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (should-error (romacs-link-copy) :type 'user-error))
      (should-not (org-entry-get nil "ID"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))) (romacs-link-copy))
      (let ((id (org-entry-get nil "ID")))
        (should id)
        (gnosis-test-link--copy (concat "id:" id) "Afternoon"))
      (should-not (file-exists-p buffer-file-name)))))

(ert-deftest gnosis-link-copy-keeps-the-page-and-highlight ()
  (gnosis-test-with-db
    (with-temp-buffer
      (setq major-mode 'documents-mode buffer-file-name (expand-file-name "example.pdf" gnosis-dir)
            documents--pending '(5 . 24))
      (gnosis-test-link--copy (concat "docview:" (abbreviate-file-name buffer-file-name) "::5++24") "example, p. 5")
      (should-not (file-exists-p library-database))
      (sqlite-execute (library--database)
                      "INSERT INTO items(path,id,words,title,type) VALUES (?,'book','example','Example','book')"
                      (list buffer-file-name))
      (sqlite-close (cdr library--connection))
      (setq library--connection nil)
      (should (string-prefix-p "docview:" (car (romacs-link-here))))
      (should-not library--connection)
      (gnosis-test-link--copy "library:book::page=5" "Example, p. 5"))
    (with-temp-buffer
      (gnosis-model-explore-mode)
      (setq gnosis-model-explore--state '(:resource "bones" :highlight ("ulna")
                                       :scene ((objects . (((id . "ulna") (label . "Ulna")))))))
      (gnosis-test-link--copy "gnosis-model:bones#ulna" "Ulna"))))

(ert-deftest gnosis-link-copy-review-does-not-give-away-the-card ()
  (gnosis-test-with-db
    (save-window-excursion
      (let ((id (gnosis-test--add-basic-thema "A revealing prompt" "Secret" nil nil 42)))
        (with-current-buffer (gnosis-review--setup-buffer (list id))
          (unwind-protect (gnosis-test-link--copy "card:42" "Card in review")
            (kill-buffer)))
        (gnosis-dashboard-output-themata (list id))
        (with-current-buffer gnosis-dashboard-buffer-name
          (unwind-protect
              (progn (gnosis-test-link--copy "card:42" "A revealing prompt") (romacs-link-copy))
            (kill-buffer)))
        (with-temp-buffer
          (org-mode)
          (yank)
          (goto-char 2)
          (org-open-at-point)
          (unwind-protect (gnosis-test-link--copy "card:42" "A revealing prompt")
            (kill-buffer)))))))

(ert-deftest gnosis-link-backlinks-land-on-the-right-line-and-return ()
  (gnosis-test-with-db
    (save-window-excursion
      (let ((gnosis-nodes-dir gnosis-dir) (origin (current-buffer))
            (file (expand-file-name "sky.org" gnosis-dir))
            (link "[[id:light][light in air]]"))
        (with-temp-file file
          (insert ":PROPERTIES:\n:ID: sky\n:END:\n#+title: Sky\n* Rays\nSee " link "\n"))
        (gnosis-add-thema-fields "basic" "Colour?" nil '("Blue") (concat "Recall " link) nil 0 '("light") nil 12)
        (dolist (choice '("Sky" "Colour?"))
          (let ((gnosis-nodes-completing-read-func
                 (lambda (_ choices)
                   (should (equal choices '("Sky" "Colour?")))
                   (let ((annotate (plist-get completion-extra-properties :annotation-function)))
                     (should (string-search "See light in air" (funcall annotate "Sky")))
                     (should (string-search "Recall light in air" (funcall annotate "Colour?"))))
                   choice)))
            (gnosis-backlinks "light")
            (let ((source (current-buffer)))
              (unwind-protect
                  (progn
                    (should (looking-at "light in air"))
                    (should-not (invisible-p (point)))
                    (when (equal choice "Colour?") (should buffer-read-only))
                    (let ((last-command 'romacs-link-backlinks)) (call-interactively #'org-mark-ring-goto))
                    (should (eq origin (current-buffer))))
                (kill-buffer source)))))))))

(ert-deftest gnosis-link-backlinks-keep-the-citation-in-view ()
  (gnosis-test-with-db
    (let* ((gnosis-nodes-dir gnosis-dir)
           (file (expand-file-name "echo.org" gnosis-dir))
           (link "[[id:echo][the echo]]")
           (gnosis-nodes-completing-read-func
            (lambda (_ choices)
              (let* ((metadata (completion-metadata "" choices nil))
                     (prop (lambda (key) (completion-metadata-get metadata key)))
                     (annotate (funcall prop 'annotation-function))
                     (line (funcall annotate "Ήχος"))
                     (other (funcall annotate "Ήχος:Θόρυβος")))
                (dolist (key '(display-sort-function cycle-sort-function))
                  (should (equal (funcall (funcall prop key) (reverse choices))
                                 '("Δάσος" "Ήχος" "Ήχος:Θόρυβος" "A card"))))
                (let* ((completion-styles '(flex))
                       (matches (completion-all-completions "ο" choices nil 1 metadata)))
                  (setcdr (last matches) nil)
                  (should (equal (funcall (funcall prop 'display-sort-function) matches)
                                 '("Δάσος" "Ήχος" "Ήχος:Θόρυβος"))))
                (let* ((display (funcall prop 'group-function))
                       (first (concat (funcall display "Ήχος" t) line))
                       (second (concat (funcall display "Ήχος:Θόρυβος" t) other)))
                  (should (= (string-search "…" first) (string-search "Heading" second)
                             (+ 2 (string-width "Ήχος:Θόρυβος")))))
                (should (string-search "Heading" other))
                (should (string-search "Property" (funcall annotate "Δάσος")))
                (should (memq 'link (ensure-list (get-text-property (string-search "the echo" line) 'face line))))
                (should (eq (get-text-property (string-search "…" line) 'face line) 'romacs-ui-muted))
                (throw 'read t)))))
      (with-temp-file file
        (insert ":PROPERTIES:\n:ID: sound\n:END:\n#+title: Ήχος\n"
                "Standing at the top of the hill in the late afternoon we hear " link ".\n"
                "* [[id:echo][Θόρυβος]]\n:PROPERTIES:\n:ID: noise\n:END:\n"))
      (with-temp-file (expand-file-name "forest.org" gnosis-dir)
        (insert ":PROPERTIES:\n:ID: woods\n:SOURCE: " link "\n:END:\n#+title: Δάσος\n"))
      (gnosis-add-thema-fields "basic" "A card" nil '("Echo") link nil 0 '("echo") nil 18)
      (should (catch 'read (gnosis-backlinks "echo") nil)))))

(provide 'gnosis-test-link-here)
;;; gnosis-test-link-here.el ends here
