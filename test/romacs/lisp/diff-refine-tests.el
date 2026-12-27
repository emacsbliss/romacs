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

(ert-deftest diff-refine-rounds-the-second-of-two-matching-words ()
  (with-temp-buffer
    (insert "Foo_(_supercalifragilisticFoo12Fooxasupercalifragilisticαλφα\tx_é́")
    (let ((middle (point)))
      (insert "Foo(_supercalifragilisticFooFoo12aFooxa\tx_é́")
      (smerge-refine-regions 1 middle middle (point-max) '((face . changed)))
      (goto-char middle)
      (search-forward "FooFoo")
      (let* ((other (get-char-property (- (point) 3) 'smerge--refine-other))
             (added (overlay-get other 'smerge--refine-other)))
        (should (= (overlay-start added) (- (point) 3)))
        (should (= (overlay-end added) (point)))))))

(ert-deftest diff-refine-skips-expired-pair-and-finishes-hunk ()
  (with-temp-buffer
    (insert "@@ -1,3 +1,3 @@\n-old\n+new\n same\n-red\n+blue\n")
    (let ((compare (symbol-function 'romacs--replace-runs))
          (first t))
      (cl-letf (((symbol-function 'romacs--replace-runs)
                 (lambda (beg end source cost seconds)
                   (funcall compare beg end source cost
                            (if (and seconds (prog1 first (setq first nil)))
                                0.0 seconds)))))
        (diff--refine-hunk (point-min) (point-max) t)))
    (goto-char (point-min))
    (search-forward "new")
    (should-not (overlays-at (1- (point))))
    (search-forward "blue")
    (should (eq (get-char-property (1- (point)) 'face) 'diff-refine-added))))

(ert-deftest diff-refine-idle-continues-after-a-word-mover-error ()
  (with-temp-buffer
    (insert "@@ -1,3 +1,3 @@\n-old\n+new\n same\n-red\n+pink\n")
    (let ((smerge-refine-forward-function
           (lambda (n)
             (when (looking-at "old") (error "Cannot scan this word"))
             (forward-char n))))
      (diff--refine-hunk (point-min) (point-max) 'idle))
    (goto-char (point-min))
    (search-forward "old")
    (should-not (overlays-at (1- (point))))
    (search-forward "pink")
    (should (get-char-property (1- (point)) 'smerge--refine-other))))

(provide 'diff-refine-tests)
;;; diff-refine-tests.el ends here
