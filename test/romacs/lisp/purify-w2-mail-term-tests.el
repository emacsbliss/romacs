;;; purify-w2-mail-term-tests.el --- Tests for mail & terminal hot-path fixes -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'rfc2047)
(require 'mail-utils)
(require 'message)
(require 'ansi-osc)
(require 'esh-mode)
(require 'esh-io)

;;; M4-2: rfc2047-encode-1

(ert-deftest purify-w2-rfc2047-long-utf8-iterative ()
  "5,000-char UTF-8 headers encode iteratively without blowing eval depth."
  (let* ((text (apply #'concat (make-list 1000 "あいうえお")))
         (max-lisp-eval-depth 120)
         (enc-q (rfc2047-encode-1 9 text 'utf-8 #'rfc2047-q-encode-string
                                  "=?utf-8?Q?" " " ""))
         (enc-b (rfc2047-encode-1 9 text 'utf-8 #'rfc2047-b-encode-string
                                  "=?utf-8?B?" " " "")))
    (dolist (enc (list enc-q enc-b))
      (let ((lines (split-string enc "\n")))
        (should (<= (+ 9 (length (car lines))) 76))
        (dolist (line (cdr lines))
          (should (<= (length line) 76))))
      (should (equal (rfc2047-decode-string enc) text)))))

(ert-deftest purify-w2-rfc2047-q-trailing-space-dip ()
  "Q-encoding matches original line breaks across trailing-space length dips."
  (let ((rfc2047-encode-max-chars 40))
    (should (equal
             (rfc2047-encode-1
              15 "Hello 世界! mixed ASCII and 日本語"
              'utf-8 #'rfc2047-q-encode-string "=?utf-8?Q?" " " "")
             (concat "=?utf-8?Q?Hello=20?=\n"
                     " =?utf-8?Q?=E4=B8=96=E7=95=8C!_mixed?=\n"
                     " =?utf-8?Q?_ASCII_and_=E6=97=A5?=\n"
                     " =?utf-8?Q?=E6=9C=AC=E8=AA=9E?=")))
    (let ((multi (rfc2047-encode-1
                  15 "a   b   c   d   e   f   g   h"
                  'utf-8 #'rfc2047-q-encode-string "=?utf-8?Q?" " " "")))
      (should (equal (rfc2047-decode-string multi)
                     "a   b   c   d   e   f   g   h")))))

(ert-deftest purify-w2-rfc2047-parens-blank-nil-and-iso2022jp ()
  "Preserve paren breaking, blank-line trim, max-chars=nil, and ISO-2022-JP."
  (let ((rfc2047-encode-max-chars nil))
    (should (equal (rfc2047-encode-1 9 "αβγ" 'utf-8 #'rfc2047-b-encode-string
                                     "=?utf-8?B?" " " ")")
                   "=?utf-8?B?zrHOss6z?=")))
  (should (equal (rfc2047-encode-1 9 "" 'utf-8 #'rfc2047-b-encode-string
                                   "=?utf-8?B?" " " "" "kept")
                 "kept"))
  ;; Tail close-paren break when last chunk + tail exceeds 76.
  (let ((res (rfc2047-encode-1 60 "abc" 'utf-8 #'rfc2047-b-encode-string
                               "=?utf-8?B?" " " "))rest")))
    (should (string-search "))\n rest" res)))
  ;; Open-paren crest transfer and blank-line stripping.
  (should (equal (rfc2047-encode-1 76 "a" 'utf-8 #'rfc2047-b-encode-string
                                   "=?utf-8?B?" " " "" "hdr((")
                 "hdr\n ((=?utf-8?B?YQ==?="))
  (should (equal (rfc2047-encode-1 76 "a" 'utf-8 #'rfc2047-b-encode-string
                                   "=?utf-8?B?" " " "" "hdr\n   ")
                 "hdr\n =?utf-8?B?YQ==?="))
  ;; Stateful ISO-2022-JP charset round-trip.
  (let* ((jp "Hello 日本語 and ASCII あいうえおかきくけこさしすせそ")
         (enc (rfc2047-encode-1 9 jp 'iso-2022-jp #'rfc2047-b-encode-string
                                "=?iso-2022-jp?B?" " " "")))
    (dolist (line (cdr (split-string enc "\n")))
      (should (<= (length line) 76)))
    (should (equal (rfc2047-decode-string enc) jp))))

(ert-deftest purify-w2-rfc2047-space-dip-respects-limit-when-lo-exceeds ()
  "Verify `rfc2047--check-space-dips' never exceeds limit if prefix overflows."
  (let* ((rfc2047-encode-max-chars 45)
         ;; Custom encoder that maps `?X' to a literal space inside Q-encoding
         ;; so prefix before literal spaces can itself overflow.
         (enc (lambda (s)
                (rfc2047-q-encode-string
                 (replace-regexp-in-string "X" "   " s t t))))
         (res (rfc2047-encode-1 10 "XXXXXX a b" nil enc "=?utf-8?Q?" " " ""))
         (lines (split-string res "\n")))
    (should (<= (+ 10 (length (car lines))) 45))
    (dolist (line (cdr lines))
      (should (<= (length line) 45)))))

(ert-deftest purify-w2-rfc2047-impossible-max-chars-signals ()
  "Impossible line limit with open parens signals an error instead of hanging."
  (let ((rfc2047-encode-max-chars 12))
    (should-error
     (rfc2047-encode-1 10 "あ" 'utf-8 #'rfc2047-q-encode-string
                       "=?utf-8?Q?" " (" "" "hdr\n ("))))

;;; M4-3: mail-strip-quoted-names, mail-dont-reply-to, message-get-reply-headers

(ert-deftest purify-w2-mail-strip-quoted-names-traps ()
  "Preserve quoted local-part before @, nested/escaped comments, and rfc822."
  (let ((mail-use-rfc822 nil))
    (should (equal (mail-strip-quoted-names "\"foo bar\"@host")
                   "\"foo bar\"@host"))
    (should (equal (mail-strip-quoted-names "\"Display\" \"foo bar\"@host")
                   "\"foo bar\"@host"))
    (should (equal (mail-strip-quoted-names
                    "\"A \\\"B\\\"\" (outer (inner \\) \\() rest) <a@b.com>, c@d.com (ok \\\\)")
                   "a@b.com, c@d.com"))
    (should (equal (mail-strip-quoted-names
                    "  \"One\" <a@x>, plain@y, \"Two\" <b@z>  ")
                   "a@x, plain@y, b@z"))
    (should (equal (mail-strip-quoted-names "group <a:b>, ok <c@d>")
                   "group <a:b>, c@d")))
  (let ((mail-use-rfc822 t))
    (should (equal (mail-strip-quoted-names "\"Foo Bar\" <foo@example.com>")
                   "foo@example.com"))))

(ert-deftest purify-w2-mail-dont-reply-to-traps ()
  "Prune addresses, recover unclosed quotes, and lazily init default regexp."
  (let ((mail-dont-reply-to-names "\\`me@example\\.com\\'"))
    (should (equal (mail-dont-reply-to
                    "\"Me, Myself\" <ME@EXAMPLE.COM>, \"Doe, Jane\" <jane@x.com>, me@example.com, bob@y.com")
                   "\"Doe, Jane\" <jane@x.com>, bob@y.com"))
    (should (equal (mail-dont-reply-to
                    "alice@x.com, \"unclosed, me@example.com, bob@y.com")
                   "alice@x.com, unclosed, bob@y.com"))
    (should (equal (mail-dont-reply-to "me@example.com") "")))
  (let ((mail-dont-reply-to-names nil)
        (user-mail-address "self@example.org"))
    (should (equal (mail-dont-reply-to "self@example.org, other@example.org")
                   "other@example.org"))
    (should (equal mail-dont-reply-to-names "\\`self@example\\.org\\'"))))

(ert-deftest purify-w2-message-get-reply-headers ()
  "Squeeze whitespace, dedup preserving first order, alter and hierarchy hooks."
  (with-temp-buffer
    (insert "From: Alice   One <alice@example.com>\n"
            "To: Bob   <bob@example.com>, ALICE <ALICE@EXAMPLE.COM>, "
            "Carol <carol@example.com>, Bob2 <bob@example.com>, "
            "Sub <sub@example.com>, Top <top@example.com>\n\nBody\n")
    (let ((message-dont-reply-to-names nil)
          (mail-dont-reply-to-names "\\`nobody@nowhere\\'")
          (message-wide-reply-confirm-recipients nil)
          (message-use-mail-followup-to nil)
          (message-hierarchical-addresses
           '(("top@example.com" "sub@example.com")))
          (message-alter-recipients-function
           (lambda (cell)
             (if (equal (car cell) "carol@example.com")
                 (cons "carol@example.com" "Carol Altered <carol@example.com>")
               cell))))
      (let ((hdrs (message-get-reply-headers t)))
        (should (equal (alist-get 'To hdrs) "Alice One <alice@example.com>"))
        (should (equal (alist-get 'Cc hdrs)
                       (concat "Bob <bob@example.com>, "
                               "Carol Altered <carol@example.com>,  "
                               "Top <top@example.com>")))))))

;;; M4-7: ansi-osc marker leaks, eshell-truncate-buffer, eshell-buffered-print

(defun purify-w2--track-markers (fn)
  "Run FN and return (CREATED-COUNT . STILL-LIVE-COUNT) for markers."
  (let ((orig-copy (symbol-function 'copy-marker))
        (orig-pm (symbol-function 'point-marker))
        markers)
    (cl-letf (((symbol-function 'copy-marker)
               (lambda (&rest args)
                 (let ((m (apply orig-copy args)))
                   (push m markers)
                   m)))
              ((symbol-function 'point-marker)
               (lambda ()
                 (let ((m (funcall orig-pm)))
                   (push m markers)
                   m))))
      (funcall fn))
    (cons (length markers) (cl-count-if #'marker-buffer markers))))

(ert-deftest purify-w2-ansi-osc-zero-leaked-markers ()
  "Clean chunks allocate zero markers; finished/split/error OSCs leak zero."
  (with-temp-buffer
    ;; Clean chunks: 0 created, 0 live.
    (let ((res (purify-w2--track-markers
                (lambda ()
                  (dotimes (_ 50)
                    (let ((beg (point)))
                      (insert "plain output line\n")
                      (ansi-osc-apply-on-region beg (point))
                      (ansi-osc-filter-region beg (point))))))))
      (should (equal res '(0 . 0))))
    ;; Split trailing ESC, split incomplete OSC, and OSC 8 hyperlink.
    (let ((res (purify-w2--track-markers
                (lambda ()
                  (let ((p1 (point)))
                    (insert "pre\e")
                    (ansi-osc-apply-on-region p1 (point)))
                  (let ((p2 (point)))
                    (insert "]2;My Title\a")
                    (ansi-osc-apply-on-region p2 (point)))
                  (let ((p3 (point)))
                    (insert "\e]8;;https://example.com")
                    (ansi-osc-apply-on-region p3 (point)))
                  (let ((p4 (point)))
                    (insert "\e\\link\e]8;;\e\\")
                    (ansi-osc-apply-on-region p4 (point)))))))
      (should (= (cdr res) 0))
      (should (equal ansi-osc-window-title "My Title"))
      (should (null ansi-osc--marker))
      (should (null ansi-osc-hyperlink--state))
      (should (string-search "link" (buffer-string))))
    ;; Filter-region split OSC detaches markers cleanly.
    (let ((res (purify-w2--track-markers
                (lambda ()
                  (let ((p1 (point)))
                    (insert "a\e]2;part")
                    (ansi-osc-filter-region p1 (point)))
                  (let ((p2 (point)))
                    (insert "2\ab")
                    (ansi-osc-filter-region p2 (point)))))))
      (should (= (cdr res) 0))
      (should (null ansi-osc--marker)))))

(ert-deftest purify-w2-ansi-osc-handler-error-detaches-end-marker ()
  "A signaling OSC handler still detaches end-marker via unwind-protect."
  (with-temp-buffer
    (let* ((ansi-osc-handlers '(("99" . (lambda (_ _) (error "boom")))))
           (res (purify-w2--track-markers
                 (lambda ()
                   (let ((beg (point)))
                     (insert "\e]99;x\a")
                     (should-error (ansi-osc-apply-on-region beg (point))))))))
      (should (= (cdr res) 0)))))

(defun purify-w2--osc-feed (fn chunk)
  (let ((beg (point-max)))
    (goto-char beg)
    (insert chunk)
    (funcall fn beg (point))))

(ert-deftest purify-w2-osc-every-split ()
  "Adjacent OSCs survive every cut, including inside the opener and ST."
  (dolist (fn '(ansi-osc-filter-region ansi-osc-apply-on-region))
    (let ((stream "a\e]0;title\a\e]2;next\e\\b\e]7;file:///tmp\a\e]8;;url\e\\c"))
      (dotimes (cut (1+ (length stream)))
        (with-temp-buffer
          (let* (seen
                 (ansi-osc-handlers
                  (mapcar (lambda (code)
                            (cons code (lambda (key text)
                                         (push (list key text (point)) seen))))
                          '("0" "2" "7" "8"))))
            (purify-w2--osc-feed fn (substring stream 0 cut))
            (purify-w2--osc-feed fn (substring stream cut))
            (should (equal (buffer-string) "abc"))
            (should-not ansi-osc--marker)
            (should (equal (reverse seen)
                           (and (eq fn 'ansi-osc-apply-on-region)
                                '(("0" "title" 2) ("2" "next" 2)
                                  ("7" "file:///tmp" 3) ("8" ";url" 3)))))))))))

(ert-deftest purify-w2-osc-filter-impossible-tail ()
  "Restricted payloads allow initial whitespace only, and ST can split."
  (dolist (invalid '("λ" "\n" "\0" "\eX"))
    (with-temp-buffer
      (let ((fn #'ansi-osc-filter-region))
        (purify-w2--osc-feed fn "\e]\t")
        (purify-w2--osc-feed fn "\r2;title\e")
        (purify-w2--osc-feed fn "\\a\e]2;bad")
        (purify-w2--osc-feed fn invalid)
        (should-not ansi-osc--marker)
        (purify-w2--osc-feed fn "\a\e]0;valid\ab")
        (should (equal (buffer-string) (concat "a\e]2;bad" invalid "\ab")))))))

(ert-deftest purify-w2-osc-apply-interruption ()
  "Abandon a superseded partial control without clobbering other properties."
  (with-temp-buffer
    (let ((fn #'ansi-osc-apply-on-region))
      (purify-w2--osc-feed fn (concat "\e]2;" (propertize "x" 'invisible 'other)
                                      (propertize "old" 'face 'bold)))
      (should (get-char-property 1 'invisible))
      (purify-w2--osc-feed fn "\e")
      (purify-w2--osc-feed fn "]0;νέα\n")
      (should-not (get-char-property 1 'invisible))
      (should (eq (get-text-property 5 'invisible) 'other))
      (should (eq (get-text-property 6 'face) 'bold))
      (should-not ansi-osc-window-title)
      (purify-w2--osc-feed fn "γραμμή\a")
      (should (equal ansi-osc-window-title "νέα\nγραμμή"))
      (should (equal (buffer-string) "\e]2;xold"))
      (purify-w2--osc-feed fn "\e]2;inside\e]0;payload\a")
      (should (equal ansi-osc-window-title "inside\e]0;payload")))))

(ert-deftest purify-w2-osc-filter-edited-prefix ()
  "An edit can invalidate a previously checked compilation control."
  (with-temp-buffer
    (compilation-mode)
    (let ((inhibit-read-only t)
          (ansi-osc-for-compilation-buffer 'filter)
          (compilation-filter-start (point)))
      (insert "\e]2;abc")
      (ansi-osc-compilation-filter)
      (goto-char 6)
      (insert "λ")
      (goto-char (point-max))
      (setq compilation-filter-start (point))
      (insert "\a after")
      (ansi-osc-compilation-filter)
      (should (equal (buffer-string) "\e]2;aλbc\a after"))
      (should-not ansi-osc--marker))))

(ert-deftest purify-w2-osc-apply-edited-prefix ()
  "A newly inserted terminator ends the pending title before the next chunk."
  (dolist (silent '(nil t))
    (with-temp-buffer
      (purify-w2--osc-feed #'ansi-osc-apply-on-region "\e]2;abc")
      (goto-char 6)
      (let ((inhibit-modification-hooks silent))
        (insert "\a"))
      (purify-w2--osc-feed #'ansi-osc-apply-on-region " after")
      (should (equal ansi-osc-window-title "a"))
      (should (equal (buffer-string) "bc after"))
      (should-not (overlays-in (point-min) (point-max))))))

(ert-deftest purify-w2-osc-apply-resume-after-edit ()
  "Discard invalidated state and detach pending markers before dispatch."
  (with-temp-buffer
    (let ((fn #'ansi-osc-apply-on-region))
      (purify-w2--osc-feed fn "\e]0;old")
      (delete-region 1 3)
      (purify-w2--osc-feed fn " text")
      (should-not ansi-osc--marker)
      (should-not (get-char-property 1 'invisible))
      (purify-w2--osc-feed fn "\e]2;fresh")
      (remove-overlays)
      (purify-w2--osc-feed fn "\a")
      (should (equal ansi-osc-window-title "fresh"))
      (let ((ansi-osc-handlers '(("9" . (lambda (_ _) (error "failure"))))))
        (purify-w2--osc-feed fn "\e]9;bad")
        (should-error (purify-w2--osc-feed fn "\a"))
        (should-not ansi-osc--marker)
        (should-not (overlays-in (point-min) (point-max))))
      (should (equal (buffer-string) "0;old text")))))

(ert-deftest purify-w2-osc-advanced-boundary ()
  "An insertion moving the pending end must not skip the new input."
  (dolist (fn '(ansi-osc-filter-region ansi-osc-apply-on-region))
    (with-temp-buffer
      (purify-w2--osc-feed fn "\e]2;abc")
      (let ((beg (point-max)))
        (insert-before-markers "\a next")
        (funcall fn beg (point-max)))
      (should (equal (buffer-string) " next"))
      (should-not ansi-osc--marker))))

(ert-deftest purify-w2-osc-incremental-payload ()
  "Bound search ranges on a long unfinished link with no early dispatch."
  (dolist (fn '(ansi-osc-filter-region ansi-osc-apply-on-region))
    (dolist (count '(50 100 200))
      (with-temp-buffer
        (let ((original (symbol-function 're-search-forward))
              (filter (symbol-function 'ansi-osc--filter))
              (chunk (make-string 256 ?x))
              (scanned 0))
          (cl-letf (((symbol-function 're-search-forward)
                     (lambda (regexp &optional bound &rest args)
                       (cl-incf scanned (- (or bound (point-max)) (point)))
                       (apply original regexp bound args)))
                    ;; SMELL(test-stub): Count the real filter's input range
                    ;; because skip-chars-forward is open-coded.
                    ((symbol-function 'ansi-osc--filter)
                     (lambda (start end)
                       (cl-incf scanned (- end (point)))
                       (funcall filter start end))))
            (purify-w2--osc-feed fn "\e]8;;https://x/")
            (dotimes (_ count) (purify-w2--osc-feed fn chunk)))
          (should ansi-osc--marker)
          (should-not ansi-osc-hyperlink--state)
          (should (<= (* count 256) scanned (* 3 (buffer-size))))
          (purify-w2--osc-feed fn "\e\\label\e]8;;\a")
          (should (equal (buffer-string) "label"))
          (should-not ansi-osc--marker)
          (when (eq fn 'ansi-osc-apply-on-region)
            (should (equal (get-text-property 1 'browse-url-data)
                           (concat "https://x/" (make-string (* count 256) ?x))))))))))

(ert-deftest purify-w2-eshell-truncate-buffer-skips-count-lines ()
  "Non-interactive `eshell-truncate-buffer' skips `count-lines'; interactive uses it."
  (with-temp-buffer
    (let ((eshell-buffer-maximum-lines 5)
          (eshell-last-output-end (point-max-marker))
          (count-calls 0)
          (orig-count (symbol-function 'count-lines)))
      (dotimes (i 20) (insert (format "line %d\n" i)))
      (set-marker eshell-last-output-end (point-max))
      (cl-letf (((symbol-function 'count-lines)
                 (lambda (&rest args)
                   (setq count-calls (1+ count-calls))
                   (apply orig-count args))))
        (eshell-truncate-buffer)
        (should (= count-calls 0))
        (should (= (funcall orig-count (point-min) (point-max)) 5))
        (dotimes (i 10) (insert (format "more %d\n" i)))
        (set-marker eshell-last-output-end (point-max))
        (let ((msgs nil)
              (noninteractive nil))
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) msgs))))
            (call-interactively #'eshell-truncate-buffer))
          (should (= count-calls 1))
          (should (string-match-p "Truncated buffer from 15 to 5 lines"
                                  (car msgs)))))
      (set-marker eshell-last-output-end nil))))

(ert-deftest purify-w2-eshell-buffered-print-order-and-error ()
  "10,000 buffered prints preserve FIFO order and reset queue on flush error."
  (let ((eshell-buffered-print-size 1000000)
        (eshell--buffered-print-queue nil)
        (eshell--buffered-print-current-size 0)
        (eshell--buffered-print-next-redisplay nil)
        (flushed nil))
    (cl-letf (((symbol-function 'eshell-output-object)
               (lambda (s &optional _) (push s flushed))))
      (dotimes (i 10000)
        (eshell-buffered-print (number-to-string i) ","))
      (should (= (length eshell--buffered-print-queue) 20000))
      (eshell-flush)
      (should (null eshell--buffered-print-queue))
      (should (= eshell--buffered-print-current-size 0))
      (let ((out (car flushed)))
        (should (string-prefix-p "0,1,2,3,4," out))
        (should (string-suffix-p ",9998,9999," out))))
    ;; Error during `eshell-output-object' still leaves queue cleared.
    (cl-letf (((symbol-function 'eshell-output-object)
               (lambda (_ &optional _) (error "sink failed"))))
      (eshell-buffered-print "abc")
      (should-error (eshell-flush))
      (should (null eshell--buffered-print-queue))
      (should (= eshell--buffered-print-current-size 0)))))

(provide 'purify-w2-mail-term-tests)
;;; purify-w2-mail-term-tests.el ends here
