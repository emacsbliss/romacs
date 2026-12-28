;;; ibuffer-auto-tests.el --- Independent automatic views  -*- lexical-binding: t -*-

(require 'ert)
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
  "Wherever the column titles are, and with room beside them or without."
  (dolist (ibuffer-use-header-line '(title t nil))
    (dolist (formats '(((mark " " name)) ((mark " " (name 200 200)))))
      (save-window-excursion
        (ibuffer nil "*ibuffer filters*" '((name . "zzz")) nil nil nil formats)
        (unwind-protect
            (let ((shown (let ((noninteractive nil)) ; Batch has no mode line.
                           (concat (format-mode-line mode-line-process) (format-mode-line header-line-format)))))
              (should (= 2 (length (split-string shown "zzz")))))
          (kill-buffer "*ibuffer filters*"))))))

;;; ibuffer-auto-tests.el ends here
