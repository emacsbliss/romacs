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

;;; ibuffer-auto-tests.el ends here
