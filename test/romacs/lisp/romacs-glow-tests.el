;;; romacs-glow-tests.el --- Glows and the lights that end  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
(require 'ert)
(require 'romacs-glow)

(defmacro romacs-glow-tests--at (now &rest body)
  "Run BODY in a buffer of text where things move, the clock at the value of NOW."
  (declare (indent 1))
  `(let (romacs-glow--live romacs-glow--next)
     (cl-letf (((symbol-function 'romacs-animate-motion-p) #'always)
               ((symbol-function 'romacs-motion-now) (lambda () ,now)))
       (unwind-protect (with-temp-buffer (insert "some text here\n") ,@body)
         (when romacs-glow--next (cancel-timer (cdr romacs-glow--next)))))))

(ert-deftest romacs-glow-a-misdrawn-one-signals-and-leaves-the-old ()
  (let* ((name (make-symbol "glow"))
         (kept (progn (should (eq (define-glow name :ms 500 :keys '((0 1) (1 0.5))) name)) (get name 'romacs-glow))))
    (should (equal kept '(500 (0.0 . 1.0) (1.0 . 0.5))))
    (dolist (keys (list nil '((0 2)) '((0.5 0) (0.2 1)) '((0)) '((0 1 2)) '((0 . 1)) (make-list 65 '(0 0)) (let ((loop (list '(0 0)))) (nconc loop loop))))
      (should-error (define-glow name :keys keys)))
    (dolist (ms '(0 29 60001 -1 0.5 nil))
      (should-error (define-glow name :ms ms :keys '((0 1)))))
    (should (eq (get name 'romacs-glow) kept)))
  ;; As a `:motion' that is a selected row, so it would never light.
  (should-error (define-glow 'selection :keys '((0 1) (1 0))))
  (should-not (get 'selection 'romacs-glow)))

(ert-deftest romacs-ui-glow-lights-nothing-that-would-not-show ()
  "Text drawn again lights again with the START it had: not once it is over."
  (let ((now 1000))
    (romacs-glow-tests--at now
      (should (overlayp (romacs-ui-glow 1 5 'romacs-flash :start 800)))
      (dolist (start '(760 1001)) (should-not (romacs-ui-glow 1 5 'romacs-flash :start start)))
      (should-not (romacs-ui-glow 1 5 'no-glow :ms 300))
      (should-not (romacs-ui-glow 5 5 'romacs-flash))
      (cl-letf (((symbol-function 'romacs-animate-motion-p) #'ignore)) (should-not (romacs-ui-glow 1 5 'romacs-flash)))
      (should (= (length (overlays-in 1 5)) 1)))
    (should-not (with-temp-buffer (insert "text") (romacs-ui-glow 1 5 'romacs-flash)))))

(ert-deftest romacs-ui-glow-one-timer-ends-each-light-when-it-is-over ()
  (let ((now 1000) (timers (length timer-list)))
    (romacs-glow-tests--at now
      (let ((long (romacs-ui-glow 1 5 'romacs-flash :ms 900)) (short (romacs-ui-glow 6 9 'romacs-flash :ms 100)) (gone (romacs-ui-glow 6 9 'romacs-flash :ms 200)))
        (should (= (car romacs-glow--next) 1100))
        (should (= (length timer-list) (1+ timers)))
        (delete-overlay gone)
        (setq now 1101)
        (cancel-timer (cdr romacs-glow--next))
        (romacs-glow--sweep)
        (should (and (overlay-buffer long) (not (overlay-buffer short))))
        (should (equal romacs-glow--live (list long)))
        (should (= (car romacs-glow--next) 1900))
        (setq now 1901)
        (cancel-timer (cdr romacs-glow--next))
        (romacs-glow--sweep)
        (should-not (or (overlay-buffer long) romacs-glow--live romacs-glow--next))
        (should (= (length timer-list) timers))))))

(ert-deftest romacs-ui-glow-a-clone-takes-no-light ()
  "Nothing would end them there, those out of its narrowing too."
  (romacs-glow-tests--at 1000
    (romacs-ui-glow 1 5 'romacs-flash)
    (narrow-to-region 8 12)
    (dolist (clone (list (clone-indirect-buffer " glow-indirect" nil) (clone-buffer " glow-clone")))
      (unwind-protect (should-not (with-current-buffer clone (car (overlay-lists))))
        (kill-buffer clone)))
    (should (= (length (car (overlay-lists))) 1))))

(provide 'romacs-glow-tests)
;;; romacs-glow-tests.el ends here
