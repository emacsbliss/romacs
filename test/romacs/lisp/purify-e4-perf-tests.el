;;; purify-e4-perf-tests.el --- Regression tests for purify-e4 optimizations  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-test-state)
(require 'eglot)
(require 'qp)
(require 'rfc2047)
(require 'romacs-agent-client)
(require 'romacs-agent-complete-engine)

(defvar mm-use-ultra-safe-encoding)

;;;; S9-4: eglot UTF-8 / UTF-16 linepos fast path

(defun purify-e4--oracle-utf-8 (bol pt)
  (length (encode-coding-region bol pt 'utf-8-unix t)))

(defun purify-e4--oracle-utf-16 (start end)
  (/ (- (length (encode-coding-region start end 'utf-16 t)) 2) 2))

(ert-deftest purify-e4-eglot-linepos-matches-fallback-multibyte ()
  "UTF-8 and UTF-16 linepos match `encode-coding-region' across Unicode and raw bytes."
  (dolist (line (list ""
                      "plain ascii line\twith tabs 123"
                      "café Δοκιμή mixed"
                      "日本語テスト"
                      "a😀b🚀c"
                      "e\u0301a\u0308z"
                      (concat "ascii" (char-to-string #x3fffff) "tail")))
    (with-temp-buffer
      (insert "prefix\n" line "\nsuffix")
      (goto-char (point-min))
      (forward-line 1)
      (let ((bol (pos-bol))
            (eol (pos-eol)))
        (cl-loop for pos from bol to eol do
                 (goto-char pos)
                 (should (= (eglot-utf-8-linepos) (purify-e4--oracle-utf-8 bol pos)))
                 (should (= (eglot-utf-16-linepos) (purify-e4--oracle-utf-16 bol pos))))))))

(ert-deftest purify-e4-eglot-linepos-unibyte-and-raw-bytes ()
  "Unibyte buffers with raw bytes bypass the multibyte ASCII fast path and match fallback."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "ab")
    (insert-byte #x80 1)
    (insert-byte #xff 1)
    (insert "cd")
    (let ((bol (pos-bol))
          (eol (pos-eol)))
      (cl-loop for pos from bol to eol do
               (goto-char pos)
               (should (= (eglot-utf-8-linepos) (purify-e4--oracle-utf-8 bol pos)))
               (should (= (eglot-utf-16-linepos) (purify-e4--oracle-utf-16 bol pos)))))))

(ert-deftest purify-e4-eglot-linepos-narrowed-and-lbp-edge-cases ()
  "Narrowed buffers, explicit LBP markers, reversed spans, and ASCII fast-path hits work."
  (with-temp-buffer
    (insert "ééé hello world 😀")
    (save-restriction
      ;; Narrow to a pure-ASCII interior slice of a non-ASCII line.
      (narrow-to-region 5 16)
      (goto-char (point-max))
      (let ((encode-calls 0)
            (orig (symbol-function 'encode-coding-region)))
        (cl-letf (((symbol-function 'encode-coding-region)
                   (lambda (&rest args)
                     (cl-incf encode-calls)
                     (apply orig args))))
          (should (= (eglot-utf-8-linepos) 11))
          (should (= (eglot-utf-16-linepos) 11))
          (should (= encode-calls 0)))
        ;; Explicit integer and marker LBP inside narrowed slice.
        (should (= (eglot-utf-16-linepos 7) (purify-e4--oracle-utf-16 7 (point))))
        (let ((m (copy-marker 8)))
          (should (= (eglot-utf-16-linepos m) (purify-e4--oracle-utf-16 m (point)))))
        ;; Reversed LBP (> point) falls back safely to `encode-coding-region'.
        (goto-char 7)
        (should (= (eglot-utf-16-linepos 12) (purify-e4--oracle-utf-16 12 7)))))
    ;; Narrowed slice containing emoji falls back to `encode-coding-region'.
    (save-restriction
      (narrow-to-region 10 (point-max))
      (goto-char (point-max))
      (should (= (eglot-utf-8-linepos) (purify-e4--oracle-utf-8 (pos-bol) (point))))
      (should (= (eglot-utf-16-linepos) (purify-e4--oracle-utf-16 (pos-bol) (point)))))))

;;;; S9-6a: qp.el quoted-printable-encode-region

(defun purify-e4--qp-encode-string (text &optional fold class ultra)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert text)
    (let ((mm-use-ultra-safe-encoding ultra))
      (quoted-printable-encode-region (point-min) (point-max) fold class))
    (buffer-string)))

(ert-deftest purify-e4-qp-encode-boundaries-and-escape-integrity ()
  "QP folding preserves the exact 76-column boundary and never splits `=XX' escapes."
  ;; Exact 76 chars: no fold.
  (let ((s76 (make-string 76 ?a)))
    (should (equal (purify-e4--qp-encode-string s76 t) s76)))
  ;; 77 chars: fold at 75 + "=\n" + 2 chars.
  (let ((s77 (make-string 77 ?a)))
    (should (equal (purify-e4--qp-encode-string s77 t)
                   (concat (make-string 75 ?a) "=\n" "aa"))))
  ;; `=' encoded as `=3D' near column 75 must never be split across soft break.
  (dolist (prefix-len '(72 73 74 75 76))
    (let* ((input (concat (make-string prefix-len ?a) "=tail"))
           (encoded (purify-e4--qp-encode-string input t)))
      (should-not (string-match-p "=[0-9A-F]?=\n" encoded))
      (dolist (line (split-string encoded "\n"))
        (should (<= (length line) 76)))
      (should (equal (quoted-printable-decode-string encoded) input))))
  ;; Long single line round-trips cleanly with every folded line <= 76 chars.
  (let* ((chunk (concat (make-string 73 ?x) "=\t " (unibyte-string #x80 #xff) "end"))
         (input (apply #'concat (make-list 200 chunk)))
         (encoded (purify-e4--qp-encode-string input t)))
    (dolist (line (split-string encoded "\n"))
      (should (<= (length line) 76)))
    (should (equal (quoted-printable-decode-string encoded) input))))

(ert-deftest purify-e4-qp-encode-tabs-trailing-ws-class-and-ultra ()
  "QP folding preserves tabs, trailing whitespace, custom class, and ultra-safe encoding."
  ;; Tabs count as 1 column (tab-width 1); trailing tabs are all encoded as `=09'.
  (should (equal (purify-e4--qp-encode-string (make-string 3 ?\t) t)
                 "=09=09=09"))
  (should (equal (purify-e4--qp-encode-string (concat (make-string 75 ?\t) "a") t)
                 (concat (make-string 75 ?\t) "a")))
  (should (equal (purify-e4--qp-encode-string (concat (make-string 76 ?\t) "a") t)
                 (concat (make-string 75 ?\t) "=\n\ta")))
  ;; Trailing whitespace encoded before folding can push line past 76 chars.
  (let ((encoded (purify-e4--qp-encode-string (concat (make-string 74 ?a) " ") t)))
    (should (equal encoded (concat (make-string 74 ?a) "=\n=20"))))
  ;; Ultra-safe mode folds even when FOLD is nil, encodes leading "From " and "-",
  ;; and does not re-escape "From " or "-" on soft-folded continuation lines.
  (let* ((from-line (concat "From " (make-string 68 ?a) "From x")) ; expands to 81 chars -> folds at 75
         (dash-line (concat "-" (make-string 74 ?b)))              ; expands to 77 chars -> folds at 75
         (encoded (purify-e4--qp-encode-string (concat from-line "\n" dash-line) nil nil t))
         (lines (split-string encoded "\n")))
    (should (equal (car lines) (concat "From=20" (make-string 68 ?a) "=")))
    (should (equal (cadr lines) "From x"))
    (should (equal (nth 2 lines) (concat "=2D" (make-string 72 ?b) "=")))
    (should (equal (nth 3 lines) "bb")))
  ;; Custom class preserving BS (\010) still honors current-column > 76 on short lines.
  (let ((encoded (purify-e4--qp-encode-string (concat (make-string 75 ?a) "\b") t "\010\040-\176")))
    (should (equal encoded (concat (make-string 75 ?a) "=\n\b")))))

(ert-deftest purify-e4-qp-encode-width-reducing-properties-and-overlays ()
  "Invisible/display text properties and overlays fall back to display-column folding."
  ;; 77 chars with 1 invisible char -> 76 display columns -> must stay unbroken.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (make-string 77 ?a))
    (put-text-property 2 3 'invisible t)
    (quoted-printable-encode-region (point-min) (point-max) t)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (make-string 77 ?a))))
  ;; 77 chars with 1 empty display property -> 76 display columns -> must stay unbroken.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (make-string 77 ?a))
    (put-text-property 2 3 'display "")
    (quoted-printable-encode-region (point-min) (point-max) t)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (make-string 77 ?a))))
  ;; 77 chars with an invisible overlay -> 76 display columns -> must stay unbroken.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (make-string 77 ?a))
    (let ((ov (make-overlay 2 3)))
      (overlay-put ov 'invisible t))
    (quoted-printable-encode-region (point-min) (point-max) t)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (make-string 77 ?a))))
  ;; 78 chars with 1 invisible char -> 77 display columns -> folds after char 75.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (make-string 78 ?a))
    (put-text-property 2 3 'invisible t)
    (quoted-printable-encode-region (point-min) (point-max) t)
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (concat (make-string 75 ?a) "=\naaa")))))

;;;; S9-6b: rfc2047.el rfc2047-decode-encoded-words

(ert-deftest purify-e4-rfc2047-decode-incomplete-and-multi-word ()
  "Adjacent same-charset words join raw bytes before decoding when incomplete text is allowed."
  ;; Split 2-byte UTF-8 `é' (C3 A9) across two Q-encoded words.
  (let ((words '(("utf-8" ?Q "=C3" "=?utf-8?Q?=C3?=")
                 ("utf-8" ?Q "=A9" "=?utf-8?Q?=A9?="))))
    (let ((rfc2047-allow-incomplete-encoded-text t))
      (should (equal (rfc2047-decode-encoded-words words) "é")))
    (let ((rfc2047-allow-incomplete-encoded-text nil))
      (should-not (equal (rfc2047-decode-encoded-words words) "é"))))
  ;; Split 4-byte UTF-8 `😀' (F0 9F 98 80) across 4 words.
  (let ((words '(("utf-8" ?Q "=F0" "=?utf-8?Q?=F0?=")
                 ("utf-8" ?Q "=9F" "=?utf-8?Q?=9F?=")
                 ("utf-8" ?Q "=98" "=?utf-8?Q?=98?=")
                 ("utf-8" ?Q "=80" "=?utf-8?Q?=80?=")))
        (rfc2047-allow-incomplete-encoded-text t))
    (should (equal (rfc2047-decode-encoded-words words) "😀")))
  ;; Large same-charset and alternating-charset runs preserve exact order.
  (let* ((w-utf8 '("utf-8" ?B "YWI=" "=?utf-8?B?YWI=?="))
         (w-lat1 '("iso-8859-1" ?Q "cd" "=?iso-8859-1?Q?cd?="))
         (many (make-list 300 w-utf8))
         (mixed (cl-loop for i from 1 to 100
                         collect (if (cl-oddp i) w-utf8 w-lat1))))
    (let ((rfc2047-allow-incomplete-encoded-text t))
      (should (equal (rfc2047-decode-encoded-words many)
                     (apply #'concat (make-list 300 "ab"))))
      (should (equal (rfc2047-decode-encoded-words mixed)
                     (apply #'concat (make-list 50 "abcd")))))))

(ert-deftest purify-e4-rfc2047-decode-malformed-spacing-and-errors ()
  "Malformed words, unknown charsets, empty input, and decode errors preserve exact spacing."
  (should-not (rfc2047-decode-encoded-words nil))
  (let ((good-a '("utf-8" ?Q "a" "=?utf-8?Q?a?="))
        (good-b '("utf-8" ?Q "b" "=?utf-8?Q?b?="))
        (good-sp '("utf-8" ?Q "_bar" "=?utf-8?Q?_bar?="))
        (good-empty '("utf-8" ?Q "" "=?utf-8?Q??="))
        (bad1 '("x-no-such-charset" ?Q "x" "=?x-no-such-charset?Q?x?="))
        (bad2 '("x-no-such-charset" ?Q "y" "=?x-no-such-charset?Q?y?="))
        (bad-enc '("utf-8" ?X "z" "=?utf-8?X?z?=")))
    (should (equal (rfc2047-decode-encoded-words (list good-a bad1 good-b))
                   "a =?x-no-such-charset?Q?x?= b"))
    (should (equal (rfc2047-decode-encoded-words (list bad1 bad2))
                   "=?x-no-such-charset?Q?x?= =?x-no-such-charset?Q?y?="))
    (should (equal (rfc2047-decode-encoded-words (list bad1 good-sp))
                   "=?x-no-such-charset?Q?x?= bar"))
    ;; Empty decoded word followed by space-leading word: no extra space inserted.
    (should (equal (rfc2047-decode-encoded-words (list bad1 good-empty good-sp))
                   "=?x-no-such-charset?Q?x?= bar"))
    ;; Empty decoded word at end still counts as a following string (not starting with space).
    (should (equal (rfc2047-decode-encoded-words (list bad1 good-empty))
                   "=?x-no-such-charset?Q?x?= "))
    ;; Unknown encoding char falls through to undecoded word.
    (should (equal (rfc2047-decode-encoded-words (list good-a bad-enc good-b))
                   "a =?utf-8?X?z?= b")))
  ;; Error inside `decode-coding-string' falls back to joined raw bytes with spacing.
  (let ((messages nil))
    (cl-letf (((symbol-function 'decode-coding-string)
               (lambda (_str _cs) (error "boom")))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (let ((rfc2047-allow-incomplete-encoded-text t))
        (should (equal (rfc2047-decode-encoded-words
                        '(("utf-8" ?Q "ab" "=?utf-8?Q?ab?=")
                          ("utf-8" ?Q "cd" "=?utf-8?Q?cd?=")))
                       "abcd"))
        (should (equal messages '("boom")))))))

;;;; S8-7a: romacs-agent-client history & pages

(ert-deftest purify-e4-agent-client-history-invariants ()
  "History paging preserves order, vector/list immutability, cursor/reset/from, and errors."
  (let* ((client (romacs-agent-client--make))
         (caller-list (list 3 4))
         (caller-copy (copy-sequence caller-list))
         (replies (list (romacs-agent-rpc-object "units" [1 2] "more" "p2")
                        (romacs-agent-rpc-object "units" [] "more" "p3")
                        (romacs-agent-rpc-object "units" caller-list "more" "p4")
                        (romacs-agent-rpc-object
                         "units" [5 6] "from" 10
                         "cursor" (romacs-agent-rpc-object "seq" 6 "epoch" "e1" "adapter" "a1"))))
         (got nil)
         (calls 0))
    (cl-letf (((symbol-function 'romacs-agent-client-request)
               (lambda (_client _method _params cb)
                 (funcall cb (pop replies) nil))))
      (romacs-agent-client-history
       client "s1" (romacs-agent-rpc-object "upto" 6)
       (lambda (res) (cl-incf calls) (setq got res))
       (romacs-agent-rpc-object "epoch" "e1" "adapter" "a1")))
    (should (= calls 1))
    (should (equal (nth 0 got) '(1 2 3 4 5 6)))
    (should (equal (gethash "seq" (nth 1 got)) 6))
    (should-not (nth 2 got))
    (should (equal (nth 3 got) 10))
    (should (equal caller-list caller-copy)))
  ;; Mismatched epoch triggers reset with nil units.
  (let ((client (romacs-agent-client--make))
        (got nil))
    (cl-letf (((symbol-function 'romacs-agent-client-request)
               (lambda (_client _method _params cb)
                 (funcall cb (romacs-agent-rpc-object
                              "units" [1 2]
                              "cursor" (romacs-agent-rpc-object "epoch" "e2" "adapter" "a1"))
                          nil))))
      (romacs-agent-client-history
       client "s1" (romacs-agent-rpc-object "upto" 2)
       (lambda (res) (setq got res))
       (romacs-agent-rpc-object "epoch" "e1" "adapter" "a1")))
    (should-not (nth 0 got))
    (should (nth 2 got)))
  ;; Error on second page calls callback once with (error ERR).
  (let ((client (romacs-agent-client--make))
        (step 0)
        (got nil)
        (calls 0))
    (cl-letf (((symbol-function 'romacs-agent-client-request)
               (lambda (_client _method _params cb)
                 (cl-incf step)
                 (if (= step 1)
                     (funcall cb (romacs-agent-rpc-object "units" [1 2] "more" "p2") nil)
                   (funcall cb nil '(:code -32000))))))
      (romacs-agent-client-history
       client "s1" (romacs-agent-rpc-object "upto" 2)
       (lambda (res) (cl-incf calls) (setq got res))))
    (should (= calls 1))
    (should (equal got '(error (:code -32000))))))

(ert-deftest purify-e4-agent-client-pages-invariants ()
  "Page gathering preserves order, caller-list immutability, partial errors, and cancellation."
  ;; Normal multi-page with caller-owned list items and vector/list pages.
  (let* ((client (romacs-agent-client--make))
         (init-list (list 'a 'b))
         (page-list (list 'e 'f))
         (replies (list (romacs-agent-rpc-object "pending" [c d] "more" "p2")
                        (romacs-agent-rpc-object "pending" page-list)))
         (got nil))
    (cl-letf (((symbol-function 'romacs-agent-client-request)
               (lambda (_client _method _params cb)
                 (funcall cb (pop replies) nil))))
      (romacs-agent-client--pages client init-list "p1" "pending" #'always
                                  (lambda (all err) (setq got (list all err)))))
    (should (equal got '((a b c d e f) nil)))
    ;; Mutating the returned list spine must not alias caller-owned init or final page lists.
    (setcar (car got) 'mutated-head)
    (setcar (last (car got)) 'mutated-tail)
    (should (equal init-list '(a b)))
    (should (equal page-list '(e f))))
  ;; Partial error returns items gathered so far plus error.
  (let ((client (romacs-agent-client--make))
        (step 0)
        (got nil))
    (cl-letf (((symbol-function 'romacs-agent-client-request)
               (lambda (_client _method _params cb)
                 (cl-incf step)
                 (if (= step 1)
                     (funcall cb (romacs-agent-rpc-object "pending" [3 4] "more" "p2") nil)
                   (funcall cb nil 'stale)))))
      (romacs-agent-client--pages client [1 2] "p1" "pending" #'always
                                  (lambda (all err) (setq got (list all err)))))
    (should (equal got '((1 2 3 4) stale))))
  ;; Cancellation suppresses callback.
  (let ((client (romacs-agent-client--make))
        (alive t)
        (called nil))
    (cl-letf (((symbol-function 'romacs-agent-client-request)
               (lambda (_client _method _params cb)
                 (setq alive nil)
                 (funcall cb (romacs-agent-rpc-object "pending" [3 4]) nil))))
      (romacs-agent-client--pages client [1 2] "p1" "pending" (lambda () alive)
                                  (lambda (&rest _) (setq called t))))
    (should-not called)))

;;;; S8-7b: romacs-agent-complete--filter

(ert-deftest purify-e4-agent-complete-filter-invariants ()
  "Completion filter preserves exact prefix/flex/title/fold tiers, duplicates, and trigger rules."
  (let ((rows '(("#alpha" "First" nil)
                ("#beta" "Prefix-free · Δοκιμή" nil)
                ("#gamma" "Direct · δοκιμη" nil)
                ("#x-doc-y" "Flex match on key" nil)
                ("#delta" "Has action" fetch)
                ("#doc-1" "Prefix match 1" nil)
                ("#doc-1" "Duplicate row" nil))))
    ;; Issue trigger `?#': prefix > flex/title-downcase > folded title; duplicates kept in order.
    (should (equal (romacs-agent-complete--filter rows ?# "doc")
                   '(("#doc-1" "Prefix match 1" nil)
                     ("#doc-1" "Duplicate row" nil)
                     ("#x-doc-y" "Flex match on key" nil))))
    ;; Accent folding tier comes after case-insensitive exact title match.
    (should (equal (mapcar #'car (romacs-agent-complete--filter rows ?# "ΔΟΚΙΜΗ"))
                   '("#gamma" "#beta")))
    ;; Row with non-nil 3rd element skips title matching.
    (should-not (romacs-agent-complete--filter '(("#delta" "Has action" fetch)) ?# "action")))
  ;; Non-`#' trigger ignores titles and preserves prefix > flex.
  (let ((rows '(("/clear" "new conversation")
                ("/compact" "compress context")
                ("/context" "Show context usage"))))
    (should (equal (mapcar #'car (romacs-agent-complete--filter rows ?/ "co"))
                   '("/compact" "/context"))))
  ;; `@' trigger, empty query, and nil rows return input unchanged.
  (let ((rows '(("@a" "desc"))))
    (should (eq (romacs-agent-complete--filter rows ?@ "x") rows))
    (should (eq (romacs-agent-complete--filter rows ?# "") rows))
    (should-not (romacs-agent-complete--filter nil ?# "x"))))

(provide 'purify-e4-perf-tests)
;;; purify-e4-perf-tests.el ends here
