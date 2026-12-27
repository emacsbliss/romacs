;;; romacs-ui-showcase-tests.el --- The UI kit's showcase  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-ui-showcase)

(defun romacs-ui-showcase-tests--moves (text)
  "The `:motion' of the box at the start of the buffer's first TEXT."
  (goto-char (point-min))
  (search-forward text)
  (plist-get (cdr (get-text-property (match-beginning 0) 'romacs-block)) :motion))

(ert-deftest romacs-ui-showcase-shows-every-component ()
  (unwind-protect
      (with-current-buffer (save-window-excursion (romacs-ui-showcase))
        (let ((text (buffer-string)))
          (dolist (part '("Romacs UI Kit" "Motion" "Rules" "Pills and chips" "Key-value" "Cards"
                          "── Hairline" "━━ Accent" "══ Double" "╌╌ Dashed" "── Inset" "⚠ Warning" "+4 " "● Running"
                          "● hue 7"))
            (should (string-search part text))))
        (should (cl-loop for pos from (point-min) below (point-max)
                         thereis (equal (get-text-property pos 'display) '(space :width text :rule accent))))
        ;; Five labelled rules, no stray plain one; the settled beacons rest.
        (should-not (cl-loop for pos from (point-min) below (point-max)
                             thereis (equal (get-text-property pos 'display) '(space :width text :rule hairline))))
        (should-not (romacs-ui-showcase-tests--moves "● Idle"))
        (should (eq (romacs-ui-showcase-tests--moves "● Running") 'romacs-ui-beacon))
        ;; Folding turns the section's chevron.
        (goto-char (point-min))
        (search-forward "Rules  5 styles")
        (romacs-sections-toggle)
        (should (string-prefix-p "▸" (buffer-substring (line-beginning-position) (line-end-position))))
        (romacs-sections-toggle)
        (should (string-prefix-p "▾" (buffer-substring (line-beginning-position) (line-end-position)))))
    (kill-buffer romacs-ui-showcase-buffer)))

(ert-deftest romacs-ui-showcase-hints-name-no-literal-key ()
  (with-temp-buffer
    (romacs-ui-showcase-mode)
    (let ((hints (romacs-ui-showcase--hints)))
      (should (string-search "flash line" hints))
      (should (string-search "fold" hints))
      (should (eq (get-text-property 0 'face hints) 'help-key-binding)))))

(provide 'romacs-ui-showcase-tests)
;;; romacs-ui-showcase-tests.el ends here
