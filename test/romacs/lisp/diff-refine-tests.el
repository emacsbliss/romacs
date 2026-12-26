;;; diff-refine-tests.el --- Fine changes inside hunks  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'diff-mode)
(require 'smerge-mode)

(ert-deftest diff-refine-words-without-diff-program ()
  (with-temp-buffer
    (let ((diff-command "/no-such-diff"))
      (insert "@@ -1 +1 @@\n-ένα ένα\n+ένα δύο\n")
      (diff--refine-hunk (point-min) (point-max))
      (goto-char (- (point-max) 4))
      (let ((other (get-char-property (point) 'smerge--refine-other)))
        (should (eq (overlay-get other 'face) 'diff-refine-removed))
        (should (equal (buffer-substring (overlay-start other) (overlay-end other)) "ένα"))
        (should (eq (overlay-get (overlay-get other 'smerge--refine-other) 'face)
                    'diff-refine-added))
        (should (= (smerge--refine-other-pos (point)) (overlay-start other)))))))

(ert-deftest diff-refine-keeps-repeated-words-whole ()
  (with-temp-buffer
    (insert "@@ -1 +1 @@\n-q αλφα\n+αλφα longlonglong αλφα αλφα foo foo\n")
    (diff--refine-hunk (point-min) (point-max))
    (goto-char (point-min))
    (while (search-forward "αλφα" nil t)
      (let ((partner (get-char-property (- (point) 4) 'smerge--refine-other)))
        (dotimes (i 3)
          (should (eq partner (get-char-property (- (point) i 1)
                                                 'smerge--refine-other))))))))

(ert-deftest diff-refine-shadow-at-line-end ()
  (dolist (patch '("-foo\n+foo bar\n" "-foo bar\n+foo\n"))
    (with-temp-buffer
      (insert "@@ -1 +1 @@\n" patch)
      (diff--refine-hunk (point-min) (point-max))
      (goto-char (point-min))
      (search-forward "bar")
      (let ((anchor (smerge--refine-other-pos (- (point) 3))))
        (should (eq (char-after anchor) ?\n))
        (should-not (get-char-property anchor 'face))))))

(ert-deftest diff-refine-custom-word-offsets ()
  (with-temp-buffer
    (insert "ένα δύο\nένα  τρία\n")
    (let ((smerge-refine-weight-hack nil)
          (smerge-refine-forward-function
           (lambda (_n)
             (skip-chars-forward " ")
             (skip-chars-forward "^ "))))
      (smerge-refine-regions 1 9 9 (point-max) '((face . changed)))
      (let ((other (get-char-property 14 'smerge--refine-other)))
        (should (equal (buffer-substring (overlay-start other) (overlay-end other))
                       "δύο"))
        (should-not (get-char-property 13 'face))))))

(provide 'diff-refine-tests)
;;; diff-refine-tests.el ends here
