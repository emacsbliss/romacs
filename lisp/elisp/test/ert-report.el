;;; ert-report.el --- What a failed test leaves to read  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; ERT describes a failure as it happens, while the test's buffers live
;; and its objects are as they were: the form that failed, where its two
;; values first differ, and the text around point.

;;; Code:

(require 'backtrace)
(require 'cl-lib)
(require 'cl-print)
(require 'seq)

(defun ert-report--text (value limit)
  "Print VALUE on one line, in about LIMIT characters at most."
  (let* ((print-escape-newlines t) (print-escape-control-characters t)
         (text (cl-print-to-string-with-limit #'cl-prin1 value limit)))
    (if (<= (length text) (* 2 limit)) text
      (format "%s... (%d characters)" (substring text 0 limit) (length text)))))

(defun ert-report--difference (explanation a b)
  "Follow EXPLANATION, of `ert--explain-equal', into A and B.
Return (PATH KIND A B): the steps to the parts that differ, what kind of
difference it is and the two parts."
  (let ((path nil) (inside t))
    (while inside
      (pcase explanation
        (`(list-elt ,index ,next)
         (push (format "element %d" index) path)
         (setq explanation next a (nth index a) b (nth index b)))
        (`(,(and side (or 'car 'cdr)) ,next)
         (push (symbol-name side) path)
         (setq explanation next a (funcall side a) b (funcall side b)))
        (`(struct-field ,slot ,next)
         (push (format "field %s" slot) path)
         (setq explanation next
               a (cl-struct-slot-value (type-of a) slot a) b (cl-struct-slot-value (type-of b) slot b)))
        ((and `(array-elt ,index ,next) (guard (not (or (stringp a) (symbolp a)))))
         (push (format "element %d" index) path)
         (setq explanation next a (aref a index) b (aref b index)))
        (_ (setq inside nil))))
    ;; `string-equal' compares symbols by their names.
    (when (memq (car-safe explanation) '(array-elt arrays-of-different-length))
      (setq a (if (symbolp a) (symbol-name a) a) b (if (symbolp b) (symbol-name b) b)))
    (list (nreverse path) (car-safe explanation) a b)))

(defun ert-report--excerpt (string from to)
  "Print STRING's characters FROM to TO, with dots for what is left out."
  (concat (and (> from 0) "...")
          (ert-report--text (substring-no-properties string (min from (length string)) (min to (length string)))
                            (* 2 (- to from)))
          (and (< to (length string)) "...")))

(defun ert-report--sides (a b)
  "Return (PLACE A B), the unequal A and B as text from about where they
differ; PLACE says where that is, nil when the values are given whole."
  (let ((mismatch (and (stringp a) (stringp b) (compare-strings a nil nil b nil nil))))
    (cond
     ((integerp mismatch)
      (let* ((at (1- (abs mismatch))) (from (max 0 (- at 40))) (to (+ at 120)))
        (list (format "character %d" at) (ert-report--excerpt a from to) (ert-report--excerpt b from to))))
     ((or (and (consp a) (consp b) (proper-list-p a) (proper-list-p b)) (and (vectorp a) (vectorp b)))
      (let ((at (cl-mismatch a b :test #'equal)))
        (list (format "element %d, lengths %d and %d" at (length a) (length b))
              (ert-report--text (seq-drop a at) 300) (ert-report--text (seq-drop b at) 300))))
     (t (list nil (ert-report--text a 300) (ert-report--text b 300))))))

(defun ert-report--explained (explanation a b)
  "Say how A and B differ, as EXPLANATION, an ERT explainer's, has it."
  (pcase-let* ((`(,path ,kind ,left ,right) (ert-report--difference explanation a b))
               (`(,place ,left ,right) (ert-report--sides left right))
               (steps (string-join (append path (and place (list place))) ", ")))
    (if (not (memq kind '(different-types different-atoms different-symbols-with-the-same-name array-elt
                          proper-lists-of-different-length arrays-of-different-length one-list-proper-one-improper)))
        (format "  explanation: %s\n" (ert-report--text explanation 600))
      (format "  %s%s\n    left:  %s\n    right: %s\n" (if (eq kind 'array-elt) 'different-strings kind) (if (string-empty-p steps) "" (concat " at " steps)) left right))))

(defun ert-report--should (form plist)
  "Describe FORM, a `should' that failed as its PLIST says."
  (let ((evaluated (plist-get plist :form)) (explanation (plist-get plist :explanation)))
    (concat
     (format "  %s\n" (ert-report--text form 600))
     (unless (equal evaluated (cadr form)) (format "  form: %s\n" (ert-report--text evaluated 600)))
     (pcase evaluated
       ((and (guard explanation) `(,_ ,a ,b)) (ert-report--explained explanation a b))
       ((guard explanation) (format "  explanation: %s\n" (ert-report--text explanation 600))))
     (cl-loop for key in '(:value :condition :fail-reason)
              when (plist-get plist key)
              concat (format "  %s: %s\n" (substring (symbol-name key) 1) (ert-report--text (plist-get plist key) 300))))))

(defun ert-report--buffer ()
  "Describe the current buffer and its lines around point, \"\" when empty."
  (if (zerop (buffer-size)) ""
    (let ((before (buffer-substring-no-properties (max (point-min) (- (point) 300) (pos-bol -2)) (point)))
          (after (buffer-substring-no-properties (point) (min (point-max) (+ (point) 300) (pos-eol 4)))))
      (format "  in buffer %s (%s), point %d of %d to %d%s:\n    | %s\n" (buffer-name) major-mode (point) (point-min) (point-max)
              (if (buffer-narrowed-p) (format ", narrowed from 1 to %d" (1+ (buffer-size))) "")
              (string-replace "\n" "\n    | " (concat before "<POINT>" after))))))

(defun ert-report-condition (condition)
  "Describe CONDITION, which a test just signalled, in the buffer it did."
  (concat
   (pcase condition
     (`(ert-test-failed (,(and form `(,(or 'should 'should-not 'should-error) . ,_)) . ,plist))
      (ert-report--should form plist))
     (_ (let ((said (error-message-string condition)))
          (format "  %s\n  %s\n" (if (length> said 1000) (concat (substring said 0 1000) "...") said)
                  (ert-report--text condition 600)))))
   (ert-report--buffer)))

(defun ert-report-frames (frames)
  "FRAMES, a failed test's backtrace, without those of ERT itself and the
test's own body, which has no name to tell."
  (cl-flet ((ert-p (frame)
              (or (memq (backtrace-frame-fun frame) '(signal ert-fail))
                  (and (eq (backtrace-frame-fun frame) 'apply) (eq (car (backtrace-frame-args frame)) 'signal))))
            (body-p (frame) (and (not (symbolp (backtrace-frame-fun frame))) (null (backtrace-frame-args frame)))))
    (let ((inside (seq-take-while (lambda (frame) (not (eq (backtrace-frame-fun frame) 'ert--run-test-internal)))
                                  (seq-drop-while #'ert-p frames))))
      ;; The outermost is ERT's own `handler-bind-1'.
      (nreverse (seq-drop-while #'body-p (cdr (reverse inside)))))))

(provide 'ert-report)
;;; ert-report.el ends here
