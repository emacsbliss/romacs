;;; romacs-ui-card-tests.el --- Cards and bubbles -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(require 'cl-lib)
(require 'romacs-ui-card)

(defun romacs-ui-card-tests--blocks (text)
  "The distinct boxes in TEXT, in order."
  (let ((at 0) (blocks nil))
    (while (< at (length text))
      (let ((block (get-text-property at 'romacs-block text)))
        (when (and block (not (memq block blocks))) (push block blocks)))
      (setq at (next-single-property-change at 'romacs-block text (length text))))
    (nreverse blocks)))

(ert-deftest romacs-ui-card-is-one-box-of-plain-words ()
  (let ((card (romacs-ui-card "one\ntwo\nthree\n" :look 'success :head (romacs-ui-card-head "Build" :look 'success)
                              :footer "RET opens")))
    (should (equal (substring-no-properties card) "Build\none\ntwo\nthree\nRET opens\n"))
    ;; One record from its first character to its last, whatever its lines.
    (should (= 1 (length (romacs-ui-card-tests--blocks card))))
    (should (= (length card) (next-single-property-change 0 'romacs-block card (length card))))
    (should (equal (get-text-property 0 'wrap-prefix card) (get-text-property 0 'line-prefix card)))
    (let ((look (cdr (get-text-property 0 'romacs-block card))))
      (should (eq (plist-get look :face) 'romacs-ui-surface-success))
      (should (eq (plist-get look :rail) 'romacs-ui-success)))))

(ert-deftest romacs-ui-card-outline-has-no-rail ()
  (let ((look (cdr (get-text-property 0 'romacs-block (romacs-ui-card "sent" :outline t :look 'accent)))))
    (should (plist-get look :edge))
    (should-not (plist-get look :rail))))

;; Defect: an input opened in place of a field lies beside it, or over text
;; that is there while the field is scrolled away.
(ert-deftest romacs-ui-box-is-where-its-line-shows ()
  (let ((body '(14 43 1014 943))
        (field (romacs-ui-box :left 2 :inset-right '(30) :radius 14 :pad '(16 . 12))))
    (cl-flet ((place (boxes top) (romacs-ui-box--bounds boxes body (cons top 33) 10)))
      (should (equal (place (list field) 71) '(34 59 950 57 14)))
      ;; Beside the room of the boxes it is in, whichever way that is said.
      (should (equal (place (list (romacs-ui-box :pad '(5 16 7 16)) field) 71) '(39 59 938 57 14)))
      (should (equal (place (list (romacs-ui-box :pad 4) field) 71) '(38 59 942 57 14)))
      ;; Parts of a column, as larger text has them, are whole pixels.
      (should (equal (place (list (romacs-ui-box :left 2.87 :inset-right 2.87)) 71) '(42 71 944 33 nil)))
      ;; All of it in view, or no place.
      (should (place (list field) 55))
      (should-not (place (list field) 54))
      (should (place (list field) 898))
      (should-not (place (list field) 899)))))

(ert-deftest romacs-ui-block-keeps-the-boxes-inside ()
  ;; Outermost first, and what is inside stays the same object.
  (let* ((code (romacs-ui-block "code\n" :face 'romacs-ui-surface))
         (inner (get-text-property 0 'romacs-block code))
         (card (romacs-ui-card (concat "words\n" code) :look 'info))
         (nested (get-text-property (length "words\n") 'romacs-block card)))
    (should (eq (car nested) (get-text-property 0 'romacs-block card)))
    (should (eq (cadr nested) inner))
    ;; The text given is not written to.
    (should (eq (get-text-property 0 'romacs-block code) inner))))

(ert-deftest romacs-ui-bubble-fits-its-words ()
  (let ((look (cdr (get-text-property 0 'romacs-block (romacs-ui-bubble "hello" :look 'accent)))))
    (should (eq (plist-get look :extent) 'fit))))

(ert-deftest romacs-ui-surface-faces-exist-for-every-look ()
  (dolist (look (append (list nil) romacs-ui-surface-tones romacs-ui-who-faces nil))
    (should (facep (romacs-ui-surface-face look)))))

(ert-deftest romacs-ui-tag-and-quiet-card ()
  (let* ((tag (romacs-ui-tag "botany" :look 'info))
         (soft (romacs-ui-tag "botany" :edge nil :bleed '(0 . -3)))
         (sblk (get-text-property 0 'romacs-block soft))
         (quiet (romacs-ui-card "body" :look 'accent :quiet t :inset 2))
         (qblk (get-text-property 0 'romacs-block quiet)))
    ;; A tag that asks for nothing stays inside its line.
    (should (equal (get-text-property 0 'romacs-block tag)
                   '(romacs-block :face romacs-ui-surface-info :edge t :radius 9 :extent inline :bleed (0 . -1))))
    (should (equal (plist-get (cdr sblk) :bleed) '(0 . -3)))
    (should-not (plist-get (cdr sblk) :edge))
    (should (eq (plist-get (cdr qblk) :face) 'romacs-ui-surface))
    (should (eq (plist-get (cdr qblk) :rail) 'romacs-ui-accent))
    (should (eql (plist-get (cdr qblk) :left) 2))
    (should (eql (plist-get (cdr qblk) :inset-right) 2))))

;; Red when a field's text is nearer its top on a page with air between lines than in
;; a list, or nearer its edge than what is typed over it: it moves as that opens.
(ert-deftest romacs-ui-field-has-the-same-room-on-all-sides ()
  (cl-letf (((symbol-function 'default-line-height) (lambda () (+ 25 (or line-spacing 0)))))
    (dolist (spacing '(nil 5 8))
      (with-temp-buffer
        (setq-local line-spacing spacing)
        (pcase-let* ((field (romacs-ui-field "text\n" 'field 0)) (over (ceiling (or spacing 0) 2))
                     (`(,left ,top ,right ,bottom) (plist-get (cdar (last (get-text-property 0 'romacs-block field))) :pad)))
          (should (equal (list spacing left (+ top over) right (+ bottom (- (or spacing 0) over))) (list spacing 16 16 16 16))))))))

(provide 'romacs-ui-card-tests)
;;; romacs-ui-card-tests.el ends here
