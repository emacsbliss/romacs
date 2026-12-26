;;; romacs-agent-log-sides-tests.el --- Places beside a chat -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'ert)
(require 'cl-lib)
(require 'imenu)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (cl-letf (((symbol-function 'ert-set-test) #'ignore))
    (require 'romacs-agent-log-tests)))

;; A streamed answer must neither rebuild the index nor move a click to
;; the wrong ask.  Earlier turns arrive at the other end of the buffer.
(ert-deftest romacs-agent-log-sides-follow-the-asks ()
  (dolist (driver '(codex claude agy))
    (romacs-agent-log-tests--with
      (setf (romacs-agent-harness session) driver)
      (draw :type 'input :text "Αρχή")
      (should-not (cdr (funcall imenu-create-index-function)))
      (draw :type 'delta :text "One")
      (draw :type 'input :text "Δεύτερη\nγραμμή")
      (let ((asks (romacs-agent-log-sides--asks)))
        (draw :type 'delta :text "Two")
        (should (eq asks (romacs-agent-log-sides--asks)))
        (imenu (cadr (funcall imenu-create-index-function)))
        (let ((at (point)))
          (goto-char (point-min))
          (romacs-agent-log-next-prompt 1)
          (should (= at (point)))
          (should (= 1 (romacs-sides-current asks at)))
          (should (= 0 (romacs-sides-current asks (1- at))))))
      (romacs-agent-log--draw-above session nil (lambda () (draw :type 'input :text "Before")))
      (should (equal (mapcar #'car (funcall imenu-create-index-function)) '("Before" "Αρχή" "Δεύτερη γραμμή")))
      (romacs-agent-log--clear)
      (should-not (funcall imenu-create-index-function)))))

(ert-deftest romacs-agent-log-sides-leave-commands-on-the-page ()
  (romacs-agent-log-tests--with
    (draw :type 'input :text "Look into the redraw")
    (draw :type 'tool :state 'started :id "measure" :name "Agent")
    (setf (romacs-agent-crew session)
          (romacs-agent-crew-fill
           (romacs-agent-crew--make)
           '((:id "zoom" :key question :title "Which zoom?" :started 1)
             (:tool "measure" :state "running" :subagent t :title "Measure" :started 2)
             (:tool "build" :state "running" :title "Build" :started 3))))
    (romacs-agent-log--activity-refresh)
    (should-not (cadr (funcall romacs-sides-function (selected-window) 10)))
    (pcase-let ((`(,_ ,text ,start ,end) (funcall romacs-sides-function (selected-window) 40)))
      (should (string-match-p "Asks you" text))
      (should (string-match-p (romacs-agent-glyph 'chip-you) text))
      (should-not (string-match-p "Working" text))
      (let* ((at (text-property-not-all 0 (length text) 'romacs-film nil text))
             (film (get (get-text-property at 'romacs-film text) 'romacs-film)))
        (should (= (length film) 5)))
      (should (string-match-p "Measure" text))
      (should (string-match-p "Measure" (buffer-substring start end)))
      (should (string-match-p "Build" (buffer-substring end romacs-agent-log--input))))
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (imenu (cadr (assoc "Subagents" (funcall imenu-create-index-function))))
      (should (= (point) (romacs-agent-log-call-start (romacs-agent-log--block "measure")))))))

(provide 'romacs-agent-log-sides-tests)
;;; romacs-agent-log-sides-tests.el ends here
