;;; eglot-edit-preview-tests.el --- The diff of a server's edits -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'eglot)

(ert-deftest eglot-edit-preview-counts-columns-as-the-server-does ()
  "A rename of `old' after a character of two bytes, by a UTF-8 server."
  (let ((file (make-temp-file "eglot-preview-" nil ".py" "\u00e9 = old + 1\n"))
        (edits [(:range (:start (:line 0 :character 5) :end (:line 0 :character 8)) :newText "new")])
        (view nil))
    (unwind-protect
        (cl-letf (((symbol-function 'eglot--server-buffer-name) (lambda (&rest _) "*eglot preview*"))
                  ((symbol-function 'eglot--capabilities) (lambda (_) '(:positionEncoding "utf-8"))))
          (setq view (save-window-excursion
                       (eglot--propose-changes-as-diff 'server `((nil nil nil ,file ,edits nil)))))
          (should (string-match-p "^\\+\u00e9 = new \\+ 1$" (with-current-buffer view (buffer-string)))))
      (when view (kill-buffer view))
      (delete-file file))))
