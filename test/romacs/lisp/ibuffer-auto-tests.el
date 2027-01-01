;;; ibuffer-auto-tests.el --- Independent automatic views  -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'ibuf-ext)

(ert-deftest ibuffer-auto-isolates-broken-filters ()
  "A failing filter in one view must not prevent refresh of another."
  (with-temp-buffer
    (ibuffer-mode)
    (ibuffer-auto-mode 1)
    (with-temp-buffer
      (ibuffer-mode)
      (ibuffer-auto-mode 1)
      (setq-local ibuffer-never-show-predicates
                  (list (lambda (_) (error "Broken filter"))))
      (let ((new (generate-new-buffer "ibuffer-visible")))
        (unwind-protect
            (ibuffer--auto-refresh)
          (kill-buffer new))))
    (goto-char (point-min))
    (should (search-forward "ibuffer-visible" nil t))))

(ert-deftest ibuffer-active-filters-show-once ()
  "Wherever the column titles are, and with room beside them or without.
A `%' in one is text, no mode-line construct."
  (dolist (ibuffer-use-header-line '(title t nil))
    (dolist (formats '(((mark " " name)) ((mark " " (name 200 200)))))
      (save-window-excursion
        (ibuffer nil "*ibuffer filters*" '((name . "zzz%b")) nil nil nil formats)
        (unwind-protect
            (let ((shown (let ((noninteractive nil)) ; Batch has no mode line.
                           (concat (format-mode-line mode-line-process) (format-mode-line header-line-format)))))
              (should (= 2 (length (split-string shown "zzz%b")))))
          (kill-buffer "*ibuffer filters*"))))))

(defmacro ibuffer-auto-tests--moving (qualifiers &rest body)
  "Run BODY in an Ibuffer of QUALIFIERS, failing where it moves without end."
  (declare (indent 1))
  `(save-window-excursion
     (ibuffer nil "*ibuffer moving*" ,qualifiers)
     (unwind-protect
         ;; No timer runs in a loop that never waits, so count its steps.
         (let ((look (symbol-function 'get-text-property)) (steps 0))
           (cl-letf (((symbol-function 'get-text-property)
                      (lambda (&rest args)
                        (when (> (cl-incf steps) 1000) (ert-fail "The movement does not end"))
                        (apply look args))))
             ,@body))
       (kill-buffer "*ibuffer moving*"))))

(ert-deftest ibuffer-default-name-fits-the-window ()
  "The stock name can grow.  A user column and raw sizes stay literal."
  (with-temp-buffer
    (rename-buffer "ibuffer-window-width" t)
    (insert (make-string (* 678 1024) ?x))
    (let ((name (buffer-name)))
      (ibuffer-auto-tests--moving '((name . "^ibuffer-window-width"))
        (should (string-search name (buffer-string)))
        (should (string-search "678K" (buffer-string)))
        (ibuffer-set-mark ibuffer-marked-char)
        (setq-local ibuffer-human-readable-size nil)
        (let ((ibuffer-formats '((mark " " (name 10 10 :left :elide) " " size))))
          (ibuffer-update nil t)
          (should (eq (ibuffer-current-mark) ibuffer-marked-char))
          (should (string-search "ibuffer... 694272" (buffer-string))))))))

(ert-deftest ibuffer-read-only-names-use-the-ordinary-face ()
  (with-temp-buffer
    (rename-buffer "Commit · sample" t)
    (let ((normal (ibuffer-buffer-name-face (current-buffer) ?\s))
          (buffer-read-only t))
      (should (eq normal (ibuffer-buffer-name-face (current-buffer) ?\s)))
      (should (eq ibuffer-deletion-face (ibuffer-buffer-name-face (current-buffer) ibuffer-deletion-char))))))

(ert-deftest ibuffer-no-synthetic-heading ()
  (ibuffer-auto-tests--moving '((name . "scratch"))
    (goto-char (point-min))
    (should-not (get-text-property (point) 'ibuffer-filter-group-name))))

(ert-deftest ibuffer-backward-line-wraps-at-the-top ()
  "Whether the list's first line follows the column titles or is the buffer's."
  (dolist (ibuffer-use-header-line '(title nil))
    (with-temp-buffer
      (rename-buffer "ibuffer-moving" t)
      (let ((only (current-buffer)))
        (ibuffer-auto-tests--moving '((name . "\\`ibuffer-moving"))
          (setq-local ibuffer-show-empty-filter-groups nil)
          (let ((ibuffer-saved-filter-groups '(("Saved" ("Work" (name . "^ibuffer-moving"))))))
            (ibuffer-switch-to-saved-filter-groups "Saved"))
          (goto-char (point-min))
          (ibuffer-forward-line 0)
          (let ((top (point)))
            (should-not (ibuffer-current-buffer))
            (should (equal "Work" (get-text-property top 'ibuffer-filter-group-name)))
            (should (search-forward "▾ Work" (line-end-position) t))
            (goto-char top)
            (ibuffer-backward-line)
            (should (eq only (ibuffer-current-buffer)))
            (ibuffer-backward-line)
            (should (= top (point)))
            (ibuffer-toggle-filter-group)
            (ibuffer-redisplay t)
            (should (equal "Work" (get-text-property top 'ibuffer-filter-group-name)))
            (ibuffer-toggle-filter-group)
            (ibuffer-forward-line 1)
            (should (eq only (ibuffer-current-buffer)))))))))

(ert-deftest ibuffer-backward-line-ends-in-an-empty-list ()
  (ibuffer-auto-tests--moving '((name . "no such buffer"))
    (dolist (start (list (point-min) (point-max)))
      (dolist (skip-group-names '(t nil))
        (goto-char start)
        (ibuffer-backward-line 1 skip-group-names)
        (should-not (ibuffer-current-buffer))))))

(ert-deftest ibuffer-header-line-indents-to-body ()
  "Both header-line styles align their text to the body's left inset."
  (dolist (ibuffer-use-header-line '(title t))
    (save-window-excursion
      (ibuffer nil "*ibuffer header indent*" '((name . "scratch")))
      (unwind-protect
          (let ((spacer (nth 2 header-line-format)))
            (should (eq (nth 1 header-line-format) 'header-line-indent))
            (should (stringp spacer))
            (should (equal (get-text-property 0 'display spacer)
                           '(space :align-to header-line-indent-width))))
        (kill-buffer "*ibuffer header indent*")))))

;;; ibuffer-auto-tests.el ends here
