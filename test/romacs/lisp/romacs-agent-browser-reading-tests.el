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
<div style='text-transform:capitalize'>hello world<h2>Filters</h2></div>
<select><option>Oldest</option></select><button>Export</button>
<details><summary><h2>Help</h2></summary>Closed</details>")
                 "# Revenue Jan Feb Sum where 𝑥 is sales Hello World ## Filters Oldest Export ## Help")))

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
                  "<section><form id=f><h2>New node</h2><select name=childNodes><option>Page</option></select>
<button>Create</button></form></section><input form=f name=parentElement><p>Below</p>")
                 "## New node Page Create Below")))

(ert-deftest romacs-agent-browser-css-table-cells-stay-separate-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<style>.cell{display:table-cell}</style>
<div class=cell><h2>Delivery</h2>It arrived.</div><div class=cell>12:30</div>")
                 "## Delivery It arrived. 12:30")))

(ert-deftest romacs-agent-browser-offscreen-sections-preserve-repeated-title-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<h1>Manual</h1><div style='height:50000px'></div>
<section style='content-visibility:auto'><h2>Part</h2>Details of this part</section>
<p>Usage</p><h2>Usage</h2>First<h2>Usage</h2>Second Usage")
                 "# Manual Usage ## Usage First ## Usage Second Usage")))

(ert-deftest romacs-agent-browser-uppercase-expansion-before-title-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<div style='text-transform:uppercase'>Maße Straße Große Füße Maße<h2>Maße</h2>Ende</div>")
                 "MASSE STRASSE GROSSE FÜSSE MASSE ## MASSE ENDE")))

(ert-deftest romacs-agent-browser-greek-capitals-before-title-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<meta charset=utf-8><div lang=el style='text-transform:uppercase'>
12 Μαΐου 2026<h2>Νέα</h2>Νέα Νέα<h2>Νέα</h2>τέλος</div>")
                 "12 ΜΑΪΟΥ 2026 ## ΝΕΑ ΝΕΑ ΝΕΑ ## ΝΕΑ ΤΕΛΟΣ")))

(ert-deftest romacs-agent-browser-counts-visible-letters-before-title-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<meta charset=utf-8><svg width=90 height=20><text y=15>𝑥𝑥𝑥</text></svg>
<div style='visibility:hidden'>hidden words<h2>No</h2></div>
<x-panel id=panel>slotless words<h2>No</h2></x-panel>
😀<h2>Usage</h2>Usage notes
<script>panel.attachShadow({mode:'open'})</script>")
                 "𝑥𝑥𝑥 😀 ## Usage Usage notes")))

(ert-deftest romacs-agent-browser-nested-code-views-keep-both-sources-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  "<div><div><pre>alpha line one</pre><textarea readonly>alpha line one\nalpha two</textarea></div>
<pre>beta line one</pre><textarea readonly>beta line one\nbeta two</textarea></div><p>End</p>")
                 "alpha line one alpha two beta line one End beta line one beta two")))

(ert-deftest romacs-agent-browser-hidden-main-leaves-sign-in-visible-on-cef ()
  (should (equal (romacs-agent-browser-tests--read-form
                  (concat "<main hidden>" (make-string 210 ?x) "</main><h1>Sign in</h1>"))
                 "# Sign in")))

(provide 'romacs-agent-browser-reading-tests)
;;; romacs-agent-browser-reading-tests.el ends here
