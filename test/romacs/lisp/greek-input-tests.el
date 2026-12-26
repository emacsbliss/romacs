;;; greek-input-tests.el --- Polytonic Greek input  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)

(ert-deftest greek-polytonic-apostrophes-and-breathings ()
  (with-temp-buffer
    (let ((unread-command-events (append ";r;RQ\"qV:\"qV" '(f12))))
      (activate-input-method "greek-polytonic")
      (unwind-protect
          (should (equal (apply #'string (cl-loop repeat 6 collect (read-char nil t)))
                         "’ρ’Ρᾫᾪ"))
        (deactivate-input-method)))))

;;; greek-input-tests.el ends here
