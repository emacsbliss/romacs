;;; romacs-agent-browser-act-tests.el --- Acting on fields in CEF  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-browser-tests)

(defvar romacs-browser-adblock-lists)
(defvar romacs-browser-adblock--sent)

(defmacro romacs-agent-browser-tests--on-form (html &rest body)
  "Open HTML on CEF and run BODY with its page, refs and actions."
  (declare (indent 1))
  `(romacs-agent-browser-tests--on-cef (list (cons "form.html" ,html))
     (let* ((open (romacs-agent-browser-tests--call #'romacs-agent-browser--open
                                                   "url" (funcall url "form.html") "include" "elements"))
            (page (gethash "page" open)))
       (cl-flet ((ref (name) (should (romacs-agent-browser-tests--ref (gethash "elements" open) name)))
                 (act (&rest args) (apply #'romacs-agent-browser-tests--call #'romacs-agent-browser--act
                                          "page" page args)))
         ,@body))))

(ert-deftest romacs-agent-browser-refused-input-stays-out-of-the-focused-field-on-cef ()
  (romacs-agent-browser-tests--on-form
      "<input id=behind name=Background><dialog id=box><input id=a name=Name value=Ada>
<fieldset disabled><input name=Coupon></fieldset><input name=Total readonly value=42></dialog>
<script>box.showModal()</script>"
    (should (eq t (romacs-agent-browser-tests--value page "document.activeElement === a")))
    (should-error (act "action" "type" "ref" (ref "Coupon") "text" "SAVE") :type 'user-error)
    (let ((err (should-error (act "action" "type" "ref" (ref "Background") "text" "X") :type 'user-error)))
      (should (string-match-p "Name" (error-message-string err))))
    (should-error (act "action" "press" "ref" (ref "Background") "text" "x") :type 'user-error)
    (should-error (act "action" "type" "ref" (ref "Total") "text" "") :type 'user-error)
    (should (equal (romacs-agent-browser-tests--value page "a.value") "Ada"))))

(ert-deftest romacs-agent-browser-type-reports-the-search-overlay-on-cef ()
  (romacs-agent-browser-tests--on-form
      "<input name=Search onfocus='overlay.hidden=false; overlay.focus()'><input id=overlay name=Query hidden>"
    (let ((answer (act "action" "type" "ref" (ref "Search") "text" "docs")))
      (should (equal (romacs-agent-browser-tests--value page "overlay.value") "docs"))
      (should (string-match-p "text Query = docs" (gethash "fields" answer))))))

(ert-deftest romacs-agent-browser-press-never-follows-a-gone-ref-on-cef ()
  (romacs-agent-browser-tests--on-form "<input name=Old>"
    (let ((old (ref "Old")))
      (write-region "<input id=newField autofocus>" nil (expand-file-name "new.html" dir))
      (romacs-agent-browser-tests--call #'romacs-agent-browser--navigate "page" page "url" (funcall url "new.html"))
      (should (eq t (romacs-agent-browser-tests--value page "document.activeElement === newField")))
      (should-error (act "action" "press" "ref" old "text" "x") :type 'user-error)
      (should (equal (romacs-agent-browser-tests--value page "newField.value") "")))))

(ert-deftest romacs-agent-browser-invalid-fill-stops-before-send-on-cef ()
  (romacs-agent-browser-tests--on-form
      "<input id=day name=Day type=date value=2026-03-16><input id=qty name=Qty type=number value=4>
<button onclick='sent++'>Send</button><script>let sent=0, events=0; oninput=onchange=()=>events++</script>"
    (dolist (bad '(("Day" "12/31/2026") ("Qty" "four")))
      (should-error (act "fill" (vector (vector (ref (car bad)) (cadr bad))) "action" "click" "ref" (ref "Send"))
                    :type 'user-error))
    (should (equal (romacs-agent-browser-tests--value page "[day.value,qty.value,events,sent].join()")
                   "2026-03-16,4,0,0"))))

(ert-deftest romacs-agent-browser-select-keeps-the-chosen-option-on-cef ()
  (romacs-agent-browser-tests--on-form
      "<select id=size name=Size><option value=b>Beta<option value=b>Gamma<optgroup disabled><option>Sold</select>"
    (act "action" "select" "ref" (ref "Size") "text" "Gamma")
    (should (equal (romacs-agent-browser-tests--value page "size.selectedIndex") 1))
    (should-error (act "action" "select" "ref" (ref "Size") "text" "Sold") :type 'user-error)
    (should (equal (romacs-agent-browser-tests--value page "size.selectedIndex") 1))))

(ert-deftest romacs-agent-browser-click-then-press-types-in-the-clicked-field-on-cef ()
  (romacs-agent-browser-tests--on-form "<input autofocus><input id=nextField name=Next>"
    (act "action" "click" "ref" (ref "Next"))
    (act "action" "press" "text" "a")
    (should (equal (romacs-agent-browser-tests--value page "nextField.value") "a"))))

(ert-deftest romacs-agent-browser-reports-field-changes-without-a-fill-on-cef ()
  (romacs-agent-browser-tests--on-form
      "<input type=checkbox name=Done><input name=Key><input type=file hidden name=File><button>Noop</button>"
    (should (equal (mapcar (lambda (answer) (gethash "changed" answer))
                           (list (act "action" "click" "ref" (ref "Done"))
                                 (act "action" "press" "ref" (ref "Key") "text" "a")
                                 (act "action" "upload" "ref" (ref "File") "files" (vector (expand-file-name "form.html" dir)))
                                 (act "action" "click" "ref" (ref "Noop"))))
                   '("fields" "fields" "fields" "nothing")))))

(provide 'romacs-agent-browser-act-tests)
;;; romacs-agent-browser-act-tests.el ends here
