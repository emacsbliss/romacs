;;; sgml-indent-tests.el --- Indenting markup keeps preformatted text -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'sgml-mode)

(defun sgml-indent-tests--reindent (mode text)
  "Return TEXT with every line indented in MODE."
  (with-temp-buffer
    (insert text)
    (funcall mode)
    (let ((inhibit-message t))
      (indent-region (point-min) (point-max)))
    (buffer-string)))

(ert-deftest sgml-indent-tests-html-keeps-preformatted-text ()
  "Lines inside <pre> or <textarea>, in any case, stay; the others move."
  (should (equal (sgml-indent-tests--reindent
                  'html-mode
                  (concat "<div>\n<PRE>\n     a\n <b>\n   c\n</b>\n</PRE>\n"
                          "<textarea\nrows=2>\n    d\n</textarea>\n<i>\ne\n</i>\n</div>\n"))
                 (concat "<div>\n  <PRE>\n     a\n <b>\n   c\n </b>\n</PRE>\n"
                         "  <textarea\nrows=2>\n    d\n</textarea>\n"
                         "  <i>\n    e\n  </i>\n</div>\n"))))

(ert-deftest sgml-indent-tests-html-ts-keeps-preformatted-text ()
  "Reindent markup without changing even nested lines or closing whitespace."
  (require 'mhtml-ts-mode)
  (let ((body "\n \tα\n   \n <b>\n β\n</b>\n     </PRE>\n")
        (area "\n    界\n  </textarea>\n")
        (open "<div>\n<pre>\n<i>\n x  \n</i>\n"))
    (dolist (mode '(html-ts-mode mhtml-ts-mode))
      (should (equal (sgml-indent-tests--reindent
                      mode (concat "<ul>\n<li>\n<PRE\nclass='x'>" body
                                   "<textarea>" area "<p>x</p>\n</li>\n</ul>\n"))
                     (concat "<ul>\n  <li>\n    <PRE\n      class='x'>" body
                             "    <textarea>" area "    <p>x</p>\n  </li>\n</ul>\n")))
      (should (equal (sgml-indent-tests--reindent mode open) open))
      (dolist (close '("</pre>\n</div>" ""))
        (with-temp-buffer
          (insert open close)
          (funcall mode)
          (goto-char (point-min))
          (search-forward "<pre>\n")
          (narrow-to-region (point) (search-forward "</i>"))
          (goto-char (point-min))
          (search-forward "x  ")
          (newline nil t)
          (should (equal (buffer-string) "<i>\n x  \n\n</i>"))))
      (with-temp-buffer
        (insert open)
        (funcall mode)
        (goto-char (point-min))
        (search-forward "x  ")
        (indent-for-tab-command)
        (should (equal (buffer-string) open))
        (newline nil t)
        (should (equal (buffer-string) "<div>\n<pre>\n<i>\n x  \n\n</i>\n"))))))

(defun sgml-indent-tests--calls (function mode text &optional unfontified)
  "Count calls to FUNCTION, without arguments, to indent TEXT's last line.
MODE is the major mode.  With UNFONTIFIED leave font lock off."
  (with-temp-buffer
    (insert text)
    (funcall mode)
    (unless unfontified
      (font-lock-mode 1)
      (font-lock-fontify-region (point-min) (point-max)))
    (goto-char (point-max))
    (forward-line -1)
    (let ((calls 0) (original (symbol-function function)))
      (cl-letf (((symbol-function function)
                 (lambda (&rest args)
                   (unless args (incf calls))
                   (apply original args))))
        (sgml-indent-line))
      calls)))

(ert-deftest sgml-indent-tests-no-context-without-preformatted-tags ()
  "Only the walk for the column, which passes `empty', asks for context."
  (dolist (mode '(xml-mode html-mode))
    (should (= 0 (sgml-indent-tests--calls
                  'sgml-get-context mode "<div>\n<b>x</b>\n<i>y</i>\n")))))

(ert-deftest sgml-indent-tests-closed-elements-cost-no-parse ()
  "Siblings after a closed or commented <pre> are not parsed one by one."
  (dolist (before '("<pre>old</pre>" "<prefix></prefix>" "<!-- <pre> -->"
                    "<textarea>a</textarea><PRE>\nb</pre>"))
    (dolist (unfontified '(nil t))
      (let ((calls (lambda (n)
                     (sgml-indent-tests--calls
                      'sgml-parse-tag-backward 'html-mode
                      (concat "<div>\n" before "\n"
                              (apply #'concat (make-list n "<p>text</p>\n"))
                              "<b>x</b>\n")
                      unfontified))))
        (should (= (funcall calls 20) (funcall calls 80)))))))

(ert-deftest sgml-indent-tests-nameless-tag-around-line ()
  "A processing instruction after a bare < holds the line but has no name."
  (should (equal (sgml-indent-tests--reindent
                  'html-mode "<pre>\na < b\n<?php $c->d ?>\n")
                 "<pre>\na < b\n    <?php $c->d ?>\n")))

;;; sgml-indent-tests.el ends here
