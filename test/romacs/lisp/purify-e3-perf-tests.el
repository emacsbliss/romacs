;;; purify-e3-perf-tests.el --- Regression tests for purify-e3 optimizations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Focused ERT regression tests for Evil print/keymap helpers, Comint
;; carriage motion, and Eshell history reading/argument parsing.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'evil)
(require 'comint)
(require 'eshell)
(require 'em-hist)

(ert-deftest purify-e3-evil-print-invisible-and-borderline ()
  "Preserve line numbers across invisible lines, borders, faces, and narrowing."
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive")
    ;; Hide lines 2-3 so `evil-line-move' jumps from line 2 straight to line 5.
    (put-text-property 5 15 'invisible t)
    (let ((out (evil--ex-string-for-print (point-min) (point-max) t 5)))
      (should (equal (substring-no-properties out)
                     "1 one\n2 two\n----\n5 five\n----"))
      (should (eq (get-text-property 0 'face out) 'line-number-current-line))
      (let ((five-pos (string-search "5 five" out)))
        (should five-pos)
        (should (eq (get-text-property five-pos 'face out)
                    'line-number-current-line))))
    ;; Narrowing + EOF without trailing newline.
    (save-restriction
      (narrow-to-region 15 (point-max))
      (let ((out (evil--ex-string-for-print (point-min) (point-max) t nil)))
        (should (equal (substring-no-properties out) "1 four\n2 five"))))))

(ert-deftest purify-e3-evil-print-empty-line-and-eob ()
  "Handle empty lines, trailing newline trimming, and empty-buffer errors."
  (with-temp-buffer
    (insert "alpha\n\nbeta\n")
    (let ((out (evil--ex-string-for-print (point-min) (1- (point-max)) nil nil)))
      (should (equal out "alpha\n\nbeta"))))
  ;; Match base behavior on empty buffer: signal `wrong-type-argument'.
  (with-temp-buffer
    (should-error (evil--ex-string-for-print (point-min) (point-max) nil nil)
                  :type 'wrong-type-argument)
    (should-error (evil--ex-string-for-print (point-min) (point-max) t nil)
                  :type 'wrong-type-argument)))

(ert-deftest purify-e3-evil-global-print-accumulator ()
  "Dispatch :global print through `evil-after-global-hook', preserving faces and reset."
  (let ((printed nil))
    (cl-letf (((symbol-function 'evil--ex-print-to-minibuffer)
               (lambda (s) (push s printed))))
      (with-temp-buffer
        (insert "alpha\nbeta\nalpaca\n")
        (let ((evil--ex-print-accumulator ""))
          (evil-ex-execute "g/alp/p")
          (should (equal evil--ex-print-accumulator ""))
          ;; Second global session with line numbers starts fresh.
          (evil-ex-execute "g/alp/#")
          (should (equal evil--ex-print-accumulator ""))
          ;; Empty print leaves empty accumulator untouched.
          (let ((evil--ex-global-active-p t))
            (evil--ex-print (point-max) (point-max) 1 nil)
            (should (equal evil--ex-print-accumulator ""))))))
    (setq printed (nreverse printed))
    (should (= (length printed) 2))
    (should (equal (nth 0 printed) "alpha\nalpaca"))
    (should (string-prefix-p "1 alpha\n3 alpaca"
                             (substring-no-properties (nth 1 printed))))
    (should (eq (get-text-property 0 'face (nth 1 printed))
                'line-number-current-line))))

(ert-deftest purify-e3-evil-concat-keymap-alists-semantics ()
  "Preserve repeated vars, map identity dedup, and priority for small and large inputs."
  (let* ((m1 (make-sparse-keymap))
         (m2 (make-sparse-keymap))
         (m3 (make-sparse-keymap))
         (small (evil-concat-keymap-alists
                 (list (cons 'shared-var m1) (cons 'shared-var m2))
                 (list (cons 'other-var m1) (cons 'third-var m3)))))
    (should (equal (mapcar #'car small) '(shared-var shared-var third-var)))
    (should (eq (cdar small) m1))
    (should (eq (cdr (nth 1 small)) m2))
    (should (eq (cdr (nth 2 small)) m3)))
  ;; Large path (> 24 total entries) exercises eq hash-table deduplication.
  (let* ((maps (cl-loop for _ below 30 collect (make-sparse-keymap)))
         (seq1 (cl-loop for i below 20
                        collect (cons 'same-var (nth i maps))))
         (seq2 (append (list (cons 'loser-0 (nth 0 maps))
                             (cons 'loser-19 (nth 19 maps)))
                       (cl-loop for i from 20 below 30
                                collect (cons (intern (format "v%d" i))
                                              (nth i maps)))))
         (res (evil-concat-keymap-alists seq1 seq2)))
    (should (= (length res) 30))
    (should (eq (caar res) 'same-var))
    (should (eq (car (nth 19 res)) 'same-var))
    (should (eq (car (nth 20 res)) 'v20))
    (dotimes (i 30)
      (should (eq (cdr (nth i res)) (nth i maps))))))

(ert-deftest purify-e3-evil-mode-for-keymap-direct-lookup ()
  "Find modes across global, local, minor-mode-map-alist, and default."
  (let* ((km-g (make-sparse-keymap))
         (km-l (make-sparse-keymap))
         (km-m (make-sparse-keymap))
         (km-u (make-sparse-keymap))
         (var-g (make-symbol "test-var-g"))
         (var-l (make-symbol "test-var-l"))
         (var-nil (make-symbol "test-var-nil")))
    (set var-g km-g)
    (set var-l km-l)
    (set var-nil km-m)
    (let ((evil-global-keymaps-alist `((g-mode . ,var-g) (nil . ,var-nil)))
          (evil-local-keymaps-alist `((l-shadow . ,var-g)
                                      (l-mode . ,var-l)
                                      (l-after-nil . ,var-nil)))
          (minor-mode-map-alist `((mm-mode . ,km-m))))
      (should (eq (evil-mode-for-keymap var-g) 'g-mode))
      (should (eq (evil-mode-for-keymap km-g) 'g-mode))
      (should (eq (evil-mode-for-keymap km-l) 'l-mode))
      ;; (nil . var-nil) in global stops before local and falls through to minor-mode-map-alist.
      (should (eq (evil-mode-for-keymap km-m) 'mm-mode))
      (should (eq (evil-mode-for-keymap km-u 'fallback) 'fallback)))))

(ert-deftest purify-e3-comint-carriage-motion-clean-and-widen ()
  "Fast-path clean output untouched and preserve final widening."
  (with-temp-buffer
    (insert (propertize "line1\nline2\nline3\n" 'read-only t 'field 'output))
    (narrow-to-region 1 13)
    (goto-char 5)
    (comint-carriage-motion 1 13)
    (should (= (point) 5))
    (should (= (point-min) 1))
    (should (= (point-max) 19))
    (should (equal (buffer-string) "line1\nline2\nline3\n"))))

(ert-deftest purify-e3-comint-carriage-motion-split-and-bs ()
  "Preserve split CR/LF chunks, repeated CR, BS across pending boundary, and props."
  ;; Split CR + LF across chunks preserves line and clears must-overwrite.
  (with-temp-buffer
    (insert (propertize "hello\r" 'read-only t))
    (comint-carriage-motion 1 (point-max))
    (should (equal (buffer-string) "hello"))
    (should (get-text-property 5 'comint-must-overwrite))
    (let ((start (point-max)))
      (goto-char start)
      (let ((inhibit-read-only t))
        (insert "\nnext"))
      (comint-carriage-motion start (point-max))
      (should (equal (buffer-string) "hello\nnext"))
      (should-not (get-text-property 5 'comint-must-overwrite))))
  ;; Split CR + BS across pending boundary + trailing text.
  (with-temp-buffer
    (insert "abcd\r")
    (comint-carriage-motion 1 (point-max))
    (let ((start (point-max)))
      (goto-char start)
      (insert "\b\bX")
      (comint-carriage-motion start (point-max))
      (should (equal (buffer-string) "X"))
      (should-not (get-text-property 1 'comint-must-overwrite))))
  ;; Split CR + BS only: shrinks pending region and keeps must-overwrite.
  (with-temp-buffer
    (insert "abc\r")
    (comint-carriage-motion 1 (point-max))
    (let ((start (point-max)))
      (goto-char start)
      (insert "\b")
      (comint-carriage-motion start (point-max))
      (should (equal (buffer-string) "ab"))
      (should (get-text-property 2 'comint-must-overwrite))))
  ;; Repeated CR + BS at line beginning.
  (with-temp-buffer
    (insert "one\r\rtwo\r\b\b\bthree\n\b\bfour")
    (comint-carriage-motion 1 (point-max))
    (should (equal (buffer-string) "three\nfour"))))

(ert-deftest purify-e3-eshell-read-history-policies-and-del ()
  "Match all three `eshell-hist-ignoredups' policies and DEL-decoded semantics."
  (let ((file (make-temp-file "purify-e3-hist-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "#comment\n"
                    "first\n"
                    "alpha\n"
                    "beta\n"
                    "alpha\n"
                    "alpha\n"
                    "multi\177line\n"
                    "multi\177line\n"))
          (let ((read-ring
                 (lambda (policy size)
                   (with-temp-buffer
                     (let ((eshell-history-size size)
                           (eshell-hist-ignoredups policy)
                           eshell-history-ring
                           eshell-history-index
                           eshell-hist--new-items)
                       (eshell-read-history file t)
                       (ring-elements eshell-history-ring))))))
            ;; Policy nil keeps all entries up to size.
            (should (equal (funcall read-ring nil 10)
                           '("multi\nline" "multi\nline" "alpha" "alpha"
                             "beta" "alpha" "first")))
            ;; Policy t collapses adjacent duplicates; DEL-decoded entries compare
            ;; incoming raw ("\177") against stored decoded ("\n") as before.
            (should (equal (funcall read-ring t 10)
                           '("multi\nline" "multi\nline" "alpha"
                             "beta" "alpha" "first")))
            ;; Policy 'erase deduplicates globally (keeping newest) and fills size
            ;; with accepted entries only.
            (should (equal (funcall read-ring 'erase 5)
                           '("multi\nline" "multi\nline" "alpha"
                             "beta" "first")))))
      (ignore-errors (delete-file file)))))

(ert-deftest purify-e3-eshell-hist-parse-arguments-edge-cases ()
  "Handle adjacent properties, coincident boundaries, final char, and incomplete input."
  ;; Standard command + single-char final arg (coincident arg-begin/arg-end at end).
  (with-temp-buffer
    (insert "echo foo x")
    (let ((res (eshell-hist-parse-arguments (point-min) (point-max))))
      (should (equal (nth 0 res) '("echo" "foo" "x")))
      (should (equal (nth 1 res) '(1 6 10)))
      (should (equal (nth 2 res) '(5 9 11)))))
  ;; Adjacent marked characters whose identical properties coalesce into one run.
  (with-temp-buffer
    (insert "ab")
    (put-text-property 1 3 'arg-begin t)
    (put-text-property 1 3 'arg-end t)
    (should (equal (eshell--hist-property-positions 1 3 'arg-begin) '(1 2)))
    (should (equal (eshell--hist-property-positions 1 3 'arg-end t) '(1 3))))
  ;; Incomplete command returns nil.
  (with-temp-buffer
    (insert "echo \"unterminated")
    (should-not (eshell-hist-parse-arguments (point-min) (point-max))))
  ;; Advancing marker as BEGIN must yield integer positions and expand cleanly.
  (with-temp-buffer
    (insert "!!")
    (let* ((eshell-history-ring (make-ring 4))
           (beg (copy-marker 1 t))
           (parsed (eshell-hist-parse-arguments beg (point-max))))
      (should (cl-every #'integerp (nth 1 parsed)))
      (should (cl-every #'integerp (nth 2 parsed)))
      (ring-insert eshell-history-ring "echo hi")
      (eshell-expand-history-references beg (point-max))
      (should (equal (buffer-string) "echo hi")))))

(ert-deftest purify-e3-comint-carriage-motion-survives-change-hook ()
  "Pending CR marker tracks buffer edits made by `after-change-functions'."
  (require 'compile)
  (require 'ansi-color)
  (with-temp-buffer
    (compilation-mode)
    (let ((p (make-pipe-process :name "pe3-progress" :buffer (current-buffer) :noquery t))
          (hook (lambda (beg _end _len)
                  (when (eq (char-after beg) ?\n)
                    (save-excursion
                      (goto-char beg)
                      (ansi-color-filter-region (line-beginning-position) beg))))))
      (unwind-protect
          (progn
            (set-marker (process-mark p) (point-min))
            (add-hook 'after-change-functions hook nil t)
            (compilation-filter p "\033[31m50%\rDone\r\n")
            (should (equal (buffer-substring-no-properties (point-min) (point-max))
                           "Done\n")))
        (delete-process p))))
  ;; Split-chunk CR with pending user input and change hook firing on property removal.
  (with-temp-buffer
    (comint-mode)
    (let ((p (make-pipe-process :name "pe3-split" :buffer (current-buffer)
                                :noquery t :sentinel #'ignore))
          (comint-output-filter-functions nil)
          (hook (lambda (beg end len)
                  (when (and (= (- end beg) len) (> len 0)
                             (not (get-text-property beg 'comint-must-overwrite)))
                    (save-excursion (ansi-color-filter-region beg end))))))
      (unwind-protect
          (progn
            (set-marker (process-mark p) (point-min))
            (add-hook 'after-change-functions hook nil t)
            (comint-output-filter p "\033[31m50%\r")
            (insert "echo hello")
            (comint-output-filter p "Done\n")
            (should (equal (buffer-substring-no-properties (point-min) (point-max))
                           "Done\necho hello"))
            (should (= (marker-position (process-mark p)) 6)))
        (delete-process p)))))

(provide 'purify-e3-perf-tests)
;;; purify-e3-perf-tests.el ends here
