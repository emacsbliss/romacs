;;; romacs-list-header-tests.el --- Shared sortable column headers  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'tabulated-list)

(ert-deftest romacs-list-header-padding-keeps-the-grid-font ()
  ;; Pointer hit testing measures the text with its faces but without
  ;; stretches.  A different font on the long gap moves every later hit.
  (let* ((columns [("Title" 52 t :pad-right 2) ("Links" 13 t :right-align t)])
         (header (tabulated-list-header-string columns 2 '("Title") tabulated-list-sort-button-map))
         (start (string-search "Links" header))
         (gap (1+ (string-search "▼" header))))
    (should (= (string-width (substring header 1 start)) 64))
    (should (equal (get-text-property gap 'face header) (get-text-property 0 'face header)))))

(ert-deftest romacs-list-header-fits-the-sorted-label-before-the-next-column ()
  (dolist (case '(("Title" 5 "Title") ("Title" 6 "Title") ("Title" 7 "Title ▼")
                  ("Author" 6 "Author") ("日本語" 4 "日…")
                  ("中文标题" 4 "中…") ("中文" 4 "中文") ("中文" 6 "中文 ▼")
                  ("éééé" 4 "éééé") ("ééééé" 4 "ééé…")))
    (pcase-let* ((`(,name ,width ,expected) case)
                 (columns (vector (list name width t) '("Score" 6 t)))
                 (header (tabulated-list-header-string columns 0 (list name) tabulated-list-sort-button-map))
                 (next (string-search "Score" header)))
      (should (= (string-width (substring header 1 next)) (1+ width)))
      (should (equal (string-trim-right (substring header 1 next)) expected))
      (should (eq (get-text-property 1 'face header) 'tabulated-list-header-sort))
      (should (equal (get-text-property 1 'tabulated-list-column-name header) name))
      (should (eq (get-text-property 1 'keymap header) tabulated-list-sort-button-map)))))

(ert-deftest romacs-list-header-narrow-final-label-has-no-backwards-indicator ()
  (let ((header (tabulated-list-header-string [("A" 1 nil) ("Count" 1 t :right-align t)]
                                              0 '("Count") tabulated-list-sort-button-map)))
    (should (string-search "A Count" header))
    (should-not (string-search "▼" header))))

(ert-deftest romacs-list-header-first-cell-reaches-the-sort-button ()
  (let ((header (tabulated-list-header-string [("X" 1 t) ("Title" 8 t)]
                                              0 nil tabulated-list-sort-button-map)))
    (dolist (prop '(keymap help-echo tabulated-list-column-name))
      (should-not (get-text-property 0 prop header)))
    (should (eq (get-text-property 1 'keymap header) tabulated-list-sort-button-map))
    (should (get-text-property 1 'help-echo header))
    (should (equal (get-text-property 1 'tabulated-list-column-name header) "X"))))

(ert-deftest romacs-list-header-percent-labels-keep-all-sort-keys ()
  (with-temp-buffer
    (tabulated-list-mode)
    (setq tabulated-list-format [("Title" 5 t) ("Rate%" 5 t) ("%%CPU" 4 t) ("Topic" 8 t)]
          tabulated-list-padding 0)
    (tabulated-list-init-header)
    ;; The pointer sees one character for each escaped percent.
    (let ((shown " Title Rate% %CPU Topic "))
      (should (equal (nth 2 header-line-format) " Title Rate%% %%CPU Topic "))
      (dolist (hit '((1 . "Title") (11 . "Rate%") (13 . "%%CPU") (18 . "Topic")))
        (should (equal (tabulated-list--clicked-column
                        (list (selected-window) 'header-line '(0 . 0) 0 (cons shown (car hit))))
                       (cdr hit)))))))

(ert-deftest romacs-list-header-clipped-buttons-keep-their-column ()
  (with-temp-buffer
    (tabulated-list-mode)
    (setq tabulated-list-format [("Rate%" 5 t) ("%%CPU" 627 t) ("Topic" 8 t)]
          tabulated-list-padding 0)
    (tabulated-list-init-header)
    (let* ((noninteractive nil)
           (header-line-indent "prefix")
           (shown (substring (format-mode-line header-line-format t nil (current-buffer)) 0 40))
           (rate (string-search "Rate%" shown))
           (cpu (string-search "%CPU" shown)))
      (should (string-prefix-p "prefix Rate% %CPU" shown))
      (should (get-text-property cpu 'keymap shown))
      (should-not (get-text-property cpu 'tabulated-list-column-name shown))
      (cl-flet ((hit (text at)
                  (tabulated-list--clicked-column
                   (list (selected-window) 'header-line '(0 . 0) 0 (cons text at)))))
        (should (equal (hit shown (+ rate 4)) "Rate%"))
        (should (equal (hit shown cpu) "%%CPU"))
        (should-not (hit shown 2))
        (should-not (hit shown (1- cpu)))
        (should-not (hit shown (+ cpu 5)))
        (should-not (hit (concat (substring shown 0 20) "unrelated") cpu))
        (should-not (hit (substring-no-properties shown) cpu))))))

(provide 'romacs-list-header-tests)
;;; romacs-list-header-tests.el ends here
