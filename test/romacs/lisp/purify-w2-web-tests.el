;;; purify-w2-web-tests.el --- Tests for W2-E1 HTML/Link/URL purifications  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'url-domsuf)
(require 'url-util)
(require 'url-expand)
(require 'url-cookie)
(require 'textsec)
(require 'shr)
(require 'shr-color)

;;; M4-1: url-domsuf

(defun purify-w2--domsuf-reference (domain rules)
  (let* ((allowedp t)
         (bits (split-string domain "[.]"))
         (len (length bits))
         (upper (mapconcat #'identity (cdr bits) ".")))
    (dolist (elem rules)
      (let ((entry (car elem))
            (mod (cdr elem)))
        (cond
         ((and (null mod) (string= domain entry)) (setq allowedp nil))
         ((and (eq mod t) (string= domain entry)) (setq allowedp t))
         ((and (numberp mod) (= len mod) (string= entry upper))
          (setq allowedp nil)))))
    allowedp))

(ert-deftest purify-w2-url-domsuf-precedence-and-wildcards ()
  (let ((url-domsuf-domains
         '(("com" . nil)
           ("yokohama.jp" . 3)
           ("city.yokohama.jp" . t)
           ("override.test" . t)
           ("test" . 2)
           ("flip.org" . nil)
           ("flip.org" . t)
           ("unflip.org" . t)
           ("unflip.org" . nil))))
    (should-not (url-domsuf-cookie-allowed-p "com"))
    (should (url-domsuf-cookie-allowed-p "example.com"))
    (should-not (url-domsuf-cookie-allowed-p "foo.yokohama.jp"))
    (should (url-domsuf-cookie-allowed-p "city.yokohama.jp"))
    (should (url-domsuf-cookie-allowed-p "sub.foo.yokohama.jp"))
    ;; Later wildcard overrides earlier exception.
    (should-not (url-domsuf-cookie-allowed-p "override.test"))
    ;; Later exact rule overrides earlier exact rule.
    (should (url-domsuf-cookie-allowed-p "flip.org"))
    (should-not (url-domsuf-cookie-allowed-p "unflip.org"))
    (should (url-domsuf-cookie-allowed-p ""))))

(ert-deftest purify-w2-url-domsuf-cache-invalidation ()
  (should-not (url-domsuf-cookie-allowed-p "com"))
  (should (url-domsuf-cookie-allowed-p "example.com"))
  (let ((url-domsuf-domains '(("example.com" . nil))))
    (should-not (url-domsuf-cookie-allowed-p "example.com"))
    (should (url-domsuf-cookie-allowed-p "com"))
    (push '("custom.tld" . nil) url-domsuf-domains)
    (should-not (url-domsuf-cookie-allowed-p "custom.tld")))
  (should (url-domsuf-cookie-allowed-p "example.com"))
  (should-not (url-domsuf-cookie-allowed-p "com")))

(ert-deftest purify-w2-url-domsuf-matches-reference-psl ()
  (unless url-domsuf-domains
    (url-domsuf-parse-file))
  (dolist (domain '("com" "example.com" "co.uk" "example.co.uk"
                    "yokohama.jp" "foo.yokohama.jp" "city.yokohama.jp"
                    "bd" "foo.bd" "sub.foo.bd" "ck" "foo.ck" "www.ck"
                    "localhost" "" ".com" "a..b"))
    (should (eq (url-domsuf-cookie-allowed-p domain)
                (purify-w2--domsuf-reference domain url-domsuf-domains)))))

;;; M4-4: textsec

(ert-deftest purify-w2-textsec-single-script-pairwise-trap ()
  (let ((tbl (make-char-table nil)))
    (set-char-table-range tbl ?a '(alpha beta))
    (set-char-table-range tbl ?b '(beta gamma))
    (set-char-table-range tbl ?c '(alpha gamma))
    (set-char-table-range tbl ?d '(gamma delta))
    (set-char-table-range tbl ?x '(common))
    (set-char-table-range tbl ?y '(inherited))
    (let ((textsec--char-scripts tbl))
      ;; Pairwise intersection is non-empty even though global intersection is empty.
      (should (textsec-single-script-p "abc"))
      (should (textsec-single-script-p "axbyc"))
      ;; {alpha,beta} and {gamma,delta} are disjoint.
      (should-not (textsec-single-script-p "abcd"))
      ;; Unassigned char (nil script list) is disjoint with itself.
      (should-not (textsec-single-script-p "z"))
      (should-not (textsec-single-script-p "xz"))
      (should (textsec-single-script-p ""))
      (should (textsec-single-script-p "xy")))))

(ert-deftest purify-w2-textsec-single-script-real-ucd ()
  (should (textsec-single-script-p "hello123!"))
  (should-not (textsec-single-script-p "helloа"))
  (should (textsec-single-script-p "漢字ひらがなカタカナ"))
  (should (textsec-single-script-p "漢字한글"))
  (should (textsec-single-script-p "漢字ㄅㄆ"))
  (should-not (textsec-single-script-p "ひらがな한글"))
  (should-not (textsec-single-script-p "漢字ひらがな한글"))
  (should (textsec-single-script-p (make-string 2000 ?a))))

(ert-deftest purify-w2-textsec-covering-scripts ()
  (should-not (textsec-covering-scripts ""))
  (should-not (textsec-covering-scripts "123 !?"))
  (should (equal (textsec-covering-scripts "hello 123") '(latin)))
  (should (equal (textsec-covering-scripts "hello 漢字 ひらがな αβγ")
                 '(greek han hiragana latin)))
  ;; Calling covering-scripts must not mutate shared char-table entries.
  (should (equal (aref textsec--char-scripts ?\s) '(common))))

;;; M4-5: shr & shr-color

(ert-deftest purify-w2-shr-insert-order-and-folding ()
  (with-temp-buffer
    (let ((shr-use-fonts nil)
          (shr-folding-mode nil)
          (input "  \u00a0  "))
      (shr-insert input)
      ;; Leading spaces stripped, trailing spaces -> 1 space, then NBSP -> space.
      (should (equal (buffer-string) "  "))
      ;; Caller's input string must not be mutated.
      (should (equal input "  \u00a0  "))))
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-folding-mode nil))
      ;; Spaces separated by soft hyphen are NOT collapsed before stripping \u00ad.
      (shr-insert "a \u00ad b")
      (should (equal (buffer-string) "a  b"))))
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-folding-mode nil))
      (shr-insert "\u00a0  \t\n  \u00a0")
      (should (equal (buffer-string) "   "))))
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-folding-mode 'none))
      (shr-insert "  a\t\nb\u00adc\u00a0d  ")
      (should (equal (buffer-string) "  a\t\nbc d  ")))))

(ert-deftest purify-w2-shr-insert-leading-space-join ()
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-folding-mode nil))
      (shr-insert "   \t\n  ")
      (should (equal (buffer-string) ""))
      (shr-insert "foo")
      (shr-insert "   bar\t\nbaz  ")
      (shr-insert "   qux")
      (should (equal (buffer-string) "foo bar baz qux")))))

(ert-deftest purify-w2-shr-color-visible-cache-and-thresholds ()
  (clrhash shr-color--visible-cache)
  (let* ((res1 (shr-color-visible "#ffffff" "#fefefe" t))
         (res2 (shr-color-visible "#ffffff" "#fefefe" t)))
    (should (equal res1 res2))
    (should (equal (car res1) "#ffffff"))
    (should-not (equal (cadr res1) "#fefefe"))
    ;; Mutating returned list must not poison cached entry.
    (setcar res1 "mutated")
    (should (equal (car (shr-color-visible "#ffffff" "#fefefe" t)) "#ffffff")))
  ;; Threshold changes must not serve stale cached results.
  (let ((strict (let ((shr-color-visible-distance-min 5)
                      (shr-color-visible-luminance-min 40))
                  (shr-color-visible "#ffffff" "#cccccc" t)))
        (loose (let ((shr-color-visible-distance-min 0)
                     (shr-color-visible-luminance-min 0))
                 (shr-color-visible "#ffffff" "#cccccc" t))))
    (should (equal loose '("#ffffff" "#cccccc")))
    (should-not (equal (cadr strict) "#cccccc")))
  ;; Non-string inputs bypass cache safely.
  (should (equal (shr-color-visible nil "#ffffff") '(nil "#ffffff"))))

(ert-deftest purify-w2-shr-color-visible-cache-bounded ()
  (clrhash shr-color--visible-cache)
  (dotimes (i 600)
    (shr-color-visible "#000000" (format "#%02x%02x%02x"
                                         (mod i 256) (mod (* i 3) 256) 128)
                       t))
  (should (<= (hash-table-count shr-color--visible-cache)
              shr-color--visible-cache-limit)))

(ert-deftest purify-w2-shr-color-hexadecimal-table ()
  (dolist (entry shr-color-html-colors-alist)
    (should (equal (shr-color->hexadecimal (car entry)) (cdr entry)))
    (should (equal (shr-color->hexadecimal (downcase (car entry))) (cdr entry)))
    (should (equal (shr-color->hexadecimal (upcase (car entry))) (cdr entry))))
  (should (equal (shr-color->hexadecimal "#abc") "#abc"))
  (should (equal (shr-color->hexadecimal "rgb(255, 0, 128)") "#FF0080"))
  (should-not (shr-color->hexadecimal "not-a-real-color")))

(ert-deftest purify-w2-shr-render-td-window-guard ()
  (let ((dom '(table nil (tr nil (td nil "alpha") (td nil "beta"))))
        (calls 0)
        (orig (symbol-function 'set-window-buffer)))
    (cl-letf (((symbol-function 'set-window-buffer)
               (lambda (&rest args)
                 (setq calls (1+ calls))
                 (apply orig args))))
      (with-temp-buffer
        (let ((shr-use-fonts nil) (shr-width 78) (shr-inhibit-images t))
          (shr-insert-document (copy-tree dom))
          (should (= calls 0))
          (should (string-search "alpha" (buffer-string)))
          (should (string-search "beta" (buffer-string)))))
      (with-temp-buffer
        (let ((shr-use-fonts t) (shr-width 78) (shr-inhibit-images t))
          (shr-insert-document (copy-tree dom))
          (should (> calls 0))
          (should (string-search "alpha" (buffer-string))))))))

(ert-deftest purify-w2-shr-tag-a-expands-url-once ()
  (let ((base (shr-parse-base "https://example.com/dir/index.html"))
        (calls 0)
        (orig (symbol-function 'shr-expand-url)))
    (cl-letf (((symbol-function 'shr-expand-url)
               (lambda (&rest args)
                 (setq calls (1+ calls))
                 (apply orig args))))
      (with-temp-buffer
        (let ((shr-use-fonts nil)
              (shr-base base))
          (shr-tag-a '(a ((href . "page.html")) "Example"))
          (should (= calls 1))
          (should (equal (get-text-property (point-min) 'shr-url)
                         "https://example.com/dir/page.html")))))))

;;; M4-6: url-util, url-expand, url-cookie

(ert-deftest purify-w2-url-hexify-string-cache-and-override ()
  (should (equal (url-hexify-string "a b/c") "a%20b%2Fc"))
  (should (equal (url-hexify-string "Α") "%CE%91"))
  (should (equal (url-hexify-string "a/b" url-path-allowed-chars) "a/b"))
  (should (equal (url-hexify-string "abc" '(?a)) "a%62%63"))
  (let ((url-unreserved-chars '(?a ?/)))
    (should (equal (url-hexify-string "a/b") "a/%62")))
  (let ((url-unreserved-chars nil))
    (should (equal (url-hexify-string "ab") "%61%62")))
  (should (equal (url-hexify-string "a b/c") "a%20b%2Fc")))

(ert-deftest purify-w2-url-expand-file-name-whitespace ()
  (let ((base (url-generic-parse-url "https://example.com/a/b/c.html")))
    (should (equal (url-expand-file-name "../d/e.html" base)
                   "https://example.com/a/d/e.html"))
    (should (equal (url-expand-file-name "https://example.com/x y\nz\rw" base)
                   "https://example.com/xyzw"))
    (should (equal (url-expand-file-name "#frag with space" base)
                   "https://example.com/a/b/c.html#frag with space"))))

(ert-deftest purify-w2-url-cookie-retrieve-matching ()
  (let* ((c-sec (url-cookie-create :name "s" :value "1" :localpart "/app"
                                   :domain ".example.com" :secure t))
         (c-pub (url-cookie-create :name "p" :value "2" :localpart "/"
                                   :domain ".example.com" :secure nil))
         (c-host (url-cookie-create :name "h" :value "3" :localpart "/"
                                    :domain "" :secure nil))
         (c-exp (url-cookie-create :name "e" :value "4" :localpart "/"
                                   :expires "Thu, 01 Jan 1970 00:00:00 GMT"
                                   :domain ".example.com" :secure nil))
         (url-cookie-secure-storage (list (list ".example.com" c-sec)))
         (url-cookie-storage (list (list ".example.com" c-pub c-exp)
                                   (list "example.com" c-host))))
    ;; Case-insensitive suffix host and prefix localpart matching.
    (should (equal (mapcar #'url-cookie-name
                           (url-cookie-retrieve "WWW.EXAMPLE.COM" "/APP/x" t))
                   '("p" "s")))
    ;; Secure cookie excluded when secure=nil.
    (should (equal (mapcar #'url-cookie-name
                           (url-cookie-retrieve "www.example.com" "/app/x" nil))
                   '("p")))
    ;; Host-only cookie matches exact host, not subdomain.
    (should (equal (mapcar #'url-cookie-name
                           (url-cookie-retrieve "example.com" "/" nil))
                   '("h" "p")))))

(ert-deftest purify-w2-url-cookie-header-lines ()
  (let* ((c1 (url-cookie-create :name "short" :value "1" :localpart "/"
                                :domain ".example.com" :secure nil))
         (c2 (url-cookie-create :name "deep" :value "2" :localpart "/a/b/c"
                                :domain ".example.com" :secure nil))
         (c3 (url-cookie-create :name "longname" :value (make-string 70 ?x)
                                :localpart "/a" :domain ".example.com" :secure nil))
         (url-cookie-secure-storage nil)
         (url-cookie-storage (list (list ".example.com" c1 c2 c3))))
    (let ((url-cookie-multiple-line nil))
      (should (equal (url-cookie-generate-header-lines "other.org" "/" nil) ""))
      (should (equal (url-cookie-generate-header-lines "www.example.com" "/a/b/c" nil)
                     (format "Cookie: deep=2; longname=%s; short=1\r\n"
                             (make-string 70 ?x)))))
    (let ((url-cookie-multiple-line t))
      (should (equal (url-cookie-generate-header-lines "www.example.com" "/a/b/c" nil)
                     (format "Cookie: deep=2\r\nCookie: longname=%s\r\nCookie: short=1\r\n"
                             (make-string 70 ?x)))))))

(provide 'purify-w2-web-tests)
;;; purify-w2-web-tests.el ends here
