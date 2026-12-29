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

(ert-deftest ibuffer-backward-line-wraps-at-the-top ()
  "Whether the list's first line follows the column titles or is the buffer's."
  (dolist (ibuffer-use-header-line '(title nil))
    (with-temp-buffer
      (rename-buffer "ibuffer-moving" t)
      (let ((only (current-buffer)))
        (ibuffer-auto-tests--moving '((name . "\\`ibuffer-moving"))
          (goto-char (point-min))
          (ibuffer-forward-line 0)
          (let ((top (point)))
            (should-not (ibuffer-current-buffer)) ; Its group's heading.
            (ibuffer-backward-line)
            (should (eq only (ibuffer-current-buffer)))
            (ibuffer-backward-line)
            (should (= top (point)))))))))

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
