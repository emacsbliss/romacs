;;; romacs-agent-browser-reading-tests.el --- Rendered text around headings  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-agent-browser-tests)

(defvar romacs-browser-adblock-lists)
(defvar romacs-browser-adblock--sent)

(defun romacs-agent-browser-tests--read-form (html)
  "Read HTML on CEF, collapsing whitespace between words."
  (romacs-agent-browser-tests--on-cef (list (cons "read.html" html))
    (let* ((open (romacs-agent-browser-tests--call #'romacs-agent-browser--open
                                                  "url" (funcall url "read.html") "include" "none"))
           (read (romacs-agent-browser-tests--call #'romacs-agent-browser--snapshot
                                                  "page" (gethash "page" open) "include" "text")))
      (string-join (split-string (gethash "text" read)) " "))))

(ert-deftest romacs-agent-browser-dashboard-shows-rendered-words-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<h1>Revenue</h1><noscript>Fallback</noscript>
<svg><text>Jan</text><text>Feb</text><foreignObject width=80 height=40><div>Sum</div></foreignObject></svg>
where <math><mi>x</mi></math> is sales
<select><option>Oldest</option></select><button>Export</button>
<details><summary><h2>Help</h2></summary>Closed</details>")
                 "# Revenue Jan Feb Sum where x is sales Oldest Export ## Help")))

(ert-deftest romacs-agent-browser-hidden-slot-hides-text-and-headings-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<h1>Shop</h1><x-panel id=panel>Loose<h2>Secret</h2><p>More</p></x-panel>
<div hidden=until-found>Later<h2>Hidden</h2></div><p>End</p>
<script>panel.attachShadow({mode:'open'}).innerHTML='<div hidden><slot></slot></div>'</script>")
                 "# Shop End")))

(ert-deftest romacs-agent-browser-two-code-views-share-a-box-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<h1>Config</h1><div><textarea readonly>server listen 8080\nroot one</textarea>
<textarea readonly>client connect 9090\nroot two</textarea>
<pre>server listen 8080</pre><pre>client connect 9090</pre></div><p>End</p>")
                 "# Config server listen 8080 root one client connect 9090 root two End")))

(ert-deftest romacs-agent-browser-form-field-names-cannot-redirect-the-walk-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<form id=f><h2>New node</h2><select name=nodeType><option>Page</option></select>
<button>Create</button></form><input form=f name=lastChild><p>Below</p>")
                 "## New node Page Create Below")))

(provide 'romacs-agent-browser-reading-tests)
;;; romacs-agent-browser-reading-tests.el ends here
