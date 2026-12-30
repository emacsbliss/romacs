;;; imenu-generic-tests.el --- Imenu by regexps  -*- lexical-binding: t -*-

(require 'ert)
(require 'imenu)
(require 'romacs-defaults)

(ert-deftest imenu-generic-skips-strings-and-comments ()
  "Only definitions in code are listed, by every pattern that finds them."
  (with-temp-buffer
    (insert "(defun a ())\n\"\n(defun in-string ())\n\"\n(defun b ())\n"
            "; (defun in-comment ())\n(defun c ())\n")
    (emacs-lisp-mode)
    (let* ((imenu-use-markers nil)
           (regexp "(defun \\([^ ]+\\)")
           (index (imenu--generic-function `((nil ,regexp 1) ("Again" ,regexp 1)))))
      (should (equal (assoc "Again" index)
                     '("Again" ("a" . 1) ("b" . 39) ("c" . 76))))
      (should (equal (seq-difference index (list (assoc "Again" index)))
                     '(("a" . 1) ("b" . 39) ("c" . 76)))))))

(ert-deftest imenu-lisp-struct-with-options ()
  (with-temp-buffer
    (insert "(cl-defstruct (example (:constructor make-example)) field)\n"
            "(cl-defstruct\n    (other (:constructor make-other)) field)\n")
    (emacs-lisp-mode)
    (let ((types (cdr (assoc "Types" (funcall imenu-create-index-function)))))
      (should (assoc "example" types))
      (should (assoc "other" types)))))

(ert-deftest imenu-lists-names-as-they-are-written ()
  "In a session a heading's words have spaces between them, not dots."
  (let* ((setting (assq 'imenu-space-replacement romacs-defaults-settings))
         (imenu-space-replacement (if setting (eval (cadr setting) t) imenu-space-replacement))
         (heading '("Seeds to order" . 1)) shown)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt names &rest _) (car (setq shown (all-completions "" names))))))
      (should (equal (imenu--completion-buffer (list heading)) heading))
      (should (equal shown '("Seeds to order"))))))

(ert-deftest imenu-suffix-tells-children-of-long-sections-apart ()
  "A name comes before the sections it is in, which are dimmed."
  (let* ((imenu-flatten 'suffix) (imenu-space-replacement nil)
         (section "What the beds need before the first warm week of spring")
         (names (mapcar #'car (imenu--flatten-index-alist
                               `((,section . 1) (,section ("Sowing" . 2) ("Autumn" ("Sowing" . 3)))) t))))
    (should (equal names (list section (concat "Sowing  " section) (concat "Sowing  " section ":Autumn"))))
    (should (eq (get-text-property 6 'face (nth 2 names)) 'romacs-ui-kv-label))
    (should-not (get-text-property 0 'face (nth 2 names)))))

(ert-deftest imenu-lists-a-note-in-its-order ()
  "A note's headings are offered as they come, a parent before its children."
  (let ((imenu-flatten 'suffix) (imenu-space-replacement nil) (last-nonmenu-event ?i) offered)
    (with-temp-buffer
      (insert "* Zoo\n** Bear\n** Ant\n* Mill\n* Farm\n** Cow\n")
      (org-mode)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ table &rest _)
                   (let* ((metadata (completion-metadata "" table nil))
                          (names (remove "*Rescan*" (all-completions "" table))))
                     (dolist (sort '(display-sort-function cycle-sort-function))
                       (push (funcall (or (completion-metadata-get metadata sort) (lambda (n) (sort n #'string<)))
                                      (copy-sequence names))
                             offered))
                     (car names)))))
        (imenu-choose-buffer-index))
      (dolist (names offered)
        (should (equal (mapcar #'substring-no-properties names)
                       '("Zoo" "Bear  Zoo" "Ant  Zoo" "Mill" "Farm" "Cow  Farm")))))))

;;; imenu-generic-tests.el ends here
