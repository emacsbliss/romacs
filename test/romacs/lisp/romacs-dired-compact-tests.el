;;; romacs-dired-compact-tests.el --- Tests of Dired's compact lines  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'dired)
(require 'ert)
(require 'ert-x)
(require 'romacs-icons-surfaces)
(require 'wdired)

(defconst romacs-dired-compact-tests--lines
  '(;; `ls' itself, of today, of this half year and older.
    ("-rw-r--r-- 1 me us     3229 Dec 29 11:06 " "3.2k   11:06")
    ("-rw-r--r-- 1 me us     3000 Dec 28 17:26 " "3.0k  Dec 28")
    ("-rw-r--r-- 1 me us   999999 Dec 28 17:26 " "1.0M  Dec 28")
    ("-rw-r--r-- 1 me us        2 Nov  2 10:00 " "2B  Nov  2")
    ("-rw-rw-rw- 1 me us 48000000 Mar  4  2024 " "rw-rw-rw-    48M    2024")
    ("drwxr-xr-x 1 me us     4096 Dec 28 17:26 " "Dec 28")
    ("-rwxr-xr-x 1 me us      512 Dec 28 17:26 " "x   512B  Dec 28")
    ("lrwxrwxrwx 1 me us        9 Dec 28 17:26 " "Dec 28")
    ("drwxrwxrwt 1 me us       80 Dec 28 17:26 " "rwxrwxrwt         Dec 28")
    ("brw-r----- 1 me us   259, 0 Dec 28 17:26 " "rw-r-----         Dec 28")
    ("-rw-------+ 1 a user with spaces 12 Dec 28 17:26 " "rw-------    12B  Dec 28")
    ;; Its switches: -h, -is, -g, -gG, -n.
    ("-rw-r--r--. 1 me us 1.5K Dec 28 17:26 " "1.5K  Dec 28")
    (" 1234567 4.0K -rw-r--r-- 1 me us 21 Dec 28 17:26 " "21B  Dec 28")
    ("-rw-r--r-- 1 us 21 Dec 28 17:26 " "21B  Dec 28")
    ("-rw-r--r-- 1 21 Dec 28 17:26 " "21B  Dec 28")
    ("-rw-r--r-- 1 1000 1000 21 2026-12-28 17:26 " "21B   12-28")
    ;; Its time styles.
    ("-rw-r--r-- 1 me us 21 2026-12-29 17:26 " "21B   17:26")
    ("-rw-r--r-- 1 me us 21 2026-12-28 17:26:01.123456789 +0200 " "21B   12-28")
    ("-rw-r--r-- 1 me us 21 12-28 17:26 " "21B   12-28")
    ("-rw-r--r-- 1 me us 21 2024-12-28  " "21B    2024")
    ("-rw-r--r-- 1 me us 21 2027-01-01 10:00 " "21B    2027")
    ("-rw-r--r-- 1 me us 21 2026-12-30  " "21B    2026")
    ;; Its other languages: German, Greek, French, Korean, Swedish.
    ("-rw-r--r-- 1 me us 21 28. Dez 17:26 " "21B  28. Dez")
    ("-rw-r--r-- 1 me us 21  4. Mär 2024  " "21B    2024")
    ("-rw-r--r-- 1 me us 21 Δεκ 28 17:26 " "21B  Δεκ 28")
    ("-rw-r--r-- 1 me us 21 28 déc. 17:26 " "21B  28 déc.")
    ("-rw-r--r-- 1 me us 21 12월 28일  17:26 " "21B  12월 28일")
    ("-rw-r--r-- 1 me us 21 2024년  3월  4일 " "21B    2024")
    ("-rw-r--r-- 1 me us 21 28 dec 17.26 " "21B  28 dec")
    ;; None it knows.
    ("-rw-r--r-- 1 me us 21 28.12.2026 " nil)
    ("-????????? ? ? ? ? ? " nil)
    ("total 12 " nil)
    ("" nil))
  "What stands before a name, and what the row says at its right edge.")

(ert-deftest romacs-dired-compact-reads-what-ls-writes ()
  (pcase-dolist (`(,line ,details) romacs-dired-compact-tests--lines)
    (ert-info (line)
      (let ((file (romacs-dired-compact--parse line)))
        (should (equal details
                       (and file (substring-no-properties
                                  (romacs-dired-compact--details
                                   file 85 (romacs-dired-compact--usual #o755) '(2026 12 29 "Dec")))))))))
  (pcase-dolist (`(,month . ,day) '(("Dec" . "Dec 29") ("Dez" . "29. Dez") ("12월" . "12월 29일") ("déc." . "29 déc.")))
    (should (equal (romacs-dired-compact--date day "11:06" nil `(2026 12 29 ,month)) "11:06"))
    (should (equal (romacs-dired-compact--date day "11:06" nil `(2026 12 28 ,month)) day)))
  ;; A month in digits can end in another: neither is of the 12th.
  (pcase-dolist (`(,month . ,day) '(("1月" . "11月  2") ("1월" . "11월  2일") ("2月" . "12月  2")))
    (should (equal (romacs-dired-compact--date day "11:06" nil `(2027 1 12 ,month)) day))))

(ert-deftest romacs-dired-compact-cuts-a-row-to-its-room ()
  "What is left of a row fits, and keeps what tells a name from the next."
  (cl-flet ((shown (name target width)
              (let ((text (if target (concat name " -> " target) name)))
                (pcase-dolist (`(,from ,to ,dots) (nreverse (romacs-dired-compact--cuts text (length name) width)))
                  (setq text (concat (substring text 0 from) dots (substring text to))))
                (should (<= (string-width text) width))
                text)))
    (should (equal (shown "short.txt" nil 9) "short.txt"))
    (should (equal (shown "a-long-name-1.txt" nil 11) "a-l…e-1.txt"))
    (should (equal (shown "link" "/some/where/far/away" 20) "link -> /some/…/away"))
    (should (equal (shown "a-long-link" "/some/where" 16) "a-long-link"))
    (should (equal (shown "a-very-long-link" "/some/where" 11) "a-ver…-link"))
    (dolist (name '("会議のメモと次の予定、本当に.md" "Σημειώσεις για τη συνάντηση.org"))
      (dolist (width '(40 17 8 3)) (shown name nil width) (shown name name width)))))

(defmacro romacs-dired-compact-tests--with (files &rest body)
  "Run BODY in a window with a Dired buffer of a directory with FILES, DIR."
  (declare (indent 1) (debug t))
  `(ert-with-temp-directory dir
     :suffix ""
     (dolist (file ,files) (write-region "abc" nil (expand-file-name file dir) nil 'silent))
     (save-window-excursion
       (delete-other-windows)
       (let ((buffer (dired dir)))
         (unwind-protect (progn (romacs-dired-compact-tests--show) ,@body)
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer))))))

(defun romacs-dired-compact-tests--show ()
  "Draw the whole buffer, as showing it does."
  (when jit-lock-functions (jit-lock-fontify-now)))

(defun romacs-dired-compact-tests--row (name)
  "What the row of file NAME shows after its mark, as one string."
  (save-excursion
    (dired-goto-file (expand-file-name name))
    (let* ((overlays (overlays-in (pos-bol) (pos-eol)))
           (strings (lambda (property at) (cl-loop for overlay in overlays
                                                   when (or (null at) (= at (overlay-start overlay)))
                                                   collect (overlay-get overlay property))))
           (shown (cl-loop for at from (1+ (pos-bol)) below (pos-eol)
                           append (funcall strings 'before-string at)
                           unless (invisible-p at) collect (string (char-after at)))))
      (string-trim (replace-regexp-in-string
                    " +" " " (substring-no-properties
                              (string-join (append shown (funcall strings 'after-string nil)))))))))

(defconst romacs-dired-compact-tests--long (concat "begin" (make-string 200 ?-) "end.txt"))

(ert-deftest romacs-dired-compact-rows-follow-the-buffer ()
  "A row is compact, stays so through a mark, `g' and Wdired, and is whole
where its text is edited or its details asked for.  The text is `ls's."
  (romacs-dired-compact-tests--with (list "one" romacs-dired-compact-tests--long)
    (let ((compact (lambda ()
                     (romacs-dired-compact-tests--show)
                     (should (string-match-p "\\`one 3B [0-9]+:[0-9]+\\'" (romacs-dired-compact-tests--row "one")))
                     (should (string-match-p "\\`begin-+…-+end\\.txt 3B" (romacs-dired-compact-tests--row romacs-dired-compact-tests--long)))
                     ;; One of each row and one of the cut: none is left behind.
                     ;; The heading has its own, if the directory's name and the disk's free space need it.
                     (should (= 3 (cl-count-if (lambda (overlay) (overlay-get overlay 'romacs-dired-compact))
                                               (overlays-in (save-excursion (goto-char (point-min)) (pos-bol 2)) (point-max))))))))
      (funcall compact)
      (dired-goto-file (expand-file-name "one"))
      (dired-mark 1)
      (funcall compact)
      (revert-buffer)
      (funcall compact)
      (should (equal (dired-get-marked-files t 'marked) '("one")))
      (wdired-change-to-wdired-mode)
      (romacs-dired-compact-tests--show)
      (should (string-prefix-p (concat romacs-dired-compact-tests--long " 3B")
                               (romacs-dired-compact-tests--row romacs-dired-compact-tests--long)))
      (wdired-abort-changes)
      (funcall compact)
      (dired-hide-details-mode -1)
      (romacs-dired-compact-tests--show)
      (should (string-match-p "\\`-rw.* 3 .* one\\'" (romacs-dired-compact-tests--row "one")))
      (dired-hide-details-mode 1)
      (funcall compact))))

(ert-deftest romacs-dired-compact-draws-a-changed-line-once ()
  "Not once for each part of it the display comes to: that doubled what a mark costs."
  (romacs-dired-compact-tests--with '("one" "two")
    (romacs-icons-dired--setup)
    (dired-goto-file (expand-file-name "one"))
    (let ((bol (pos-bol)) (next (pos-bol 2)))
      (with-silent-modifications (put-text-property bol (pos-bol 3) 'fontified nil))
      (jit-lock-fontify-now bol (1+ bol))
      (should-not (text-property-not-all bol next 'fontified t))
      (should-not (get-text-property next 'fontified)))))

(ert-deftest romacs-dired-compact-leaves-point-to-a-command-that-waits ()
  "Rows fitted again as a command waits for a process are drawn once it is
done, and leave point where it went."
  (romacs-dired-compact-tests--with '("one" "two")
    (dired-goto-file (expand-file-name "one"))
    (setq romacs-fit--drawn 20)
    (cl-letf (((symbol-function 'romacs--claim-text) (lambda () (dired-goto-file (expand-file-name "two")))))
      (romacs-fit--again))
    (should (equal (dired-get-filename t) "two"))
    (should (= romacs-fit--drawn (romacs-fit-columns)))))

(ert-deftest romacs-dired-compact-fits-nothing-that-a-command-took-away ()
  (romacs-dired-compact-tests--with '("one")
    (setq romacs-fit--drawn 20)
    (cl-letf (((symbol-function 'romacs--claim-text) (lambda () (romacs-fit-watch nil))))
      (romacs-fit--again))))

(ert-deftest romacs-dired-compact-cuts-its-heading-to-its-room ()
  "The space free goes before any of the directory's name."
  (with-temp-buffer
    (let ((start (progn (insert "  /srv/one/two/three:\n") (goto-char (point-min)) (+ (point) 2))))
      (put-text-property (- (point-max) 2) (1- (point-max)) 'display ": (205 GiB available)")
      (pcase-dolist (`(,columns ,free ,cut) '((60 t nil) (41 t nil) (40 nil nil) (22 nil nil) (21 nil nil) (20 nil t)))
        (remove-overlays)
        (should (looking-at dired-subdir-regexp))
        (romacs-dired-compact--draw-heading columns)
        (ert-info ((format "%d" columns))
          (should (eq free (not (equal ":" (get-char-property (- (point-max) 2) 'display)))))
          (should (eq cut (and (seq-find (lambda (overlay) (overlay-get overlay 'invisible)) (overlays-in start (point-max))) t))))))))

(ert-deftest romacs-dired-compact-draws-a-name-of-two-lines ()
  (romacs-dired-compact-tests--with (list (concat (make-string 200 ?a) "\nb") "one")
    (should (string-match-p "\\`one 3B" (romacs-dired-compact-tests--row "one")))
    (goto-char (point-min))
    (search-forward "aaa")
    (should (seq-some (lambda (overlay) (overlay-get overlay 'after-string)) (overlays-in (pos-bol) (pos-eol))))))

(ert-deftest romacs-dired-compact-draws-a-subdirectory-shown-again ()
  (romacs-dired-compact-tests--with nil
    (make-directory "sub")
    (write-region "abc" nil (expand-file-name "sub/one") nil 'silent)
    (dired-maybe-insert-subdir (expand-file-name "sub"))
    (dired-hide-subdir 1)
    (jit-lock-refontify)
    (romacs-dired-compact-tests--show)
    (dired-goto-subdir (expand-file-name "sub"))
    (dired-hide-subdir 1)
    (romacs-dired-compact-tests--show)
    (should (string-match-p "\\`one 3B" (romacs-dired-compact-tests--row "sub/one")))))

(ert-deftest romacs-dired-compact-leaves-nothing-to-another-mode ()
  (romacs-dired-compact-tests--with '("one")
    (narrow-to-region (point-min) (1+ (point-min)))
    (fundamental-mode)
    (widen)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest romacs-dired-compact-shows-a-line-it-does-not-know ()
  (let ((dired-listing-switches "-al --time-style=+%d.%m.%Y"))
    (romacs-dired-compact-tests--with '("one")
      (should (string-match-p "\\`-rw.* 3 [0-9.]+ one\\'" (romacs-dired-compact-tests--row "one"))))))

(ert-deftest romacs-dired-compact-leaves-the-user-in-charge ()
  "The option, a hook, one's own switches and page count over the compact rows."
  (let ((details (lambda ()
                   (should-not dired-hide-details-mode)
                   (should (string-match-p "\\`-rw.* one\\'" (romacs-dired-compact-tests--row "one"))))))
    (let ((romacs-dired-compact nil))
      (romacs-dired-compact-tests--with '("one")
        (funcall details)
        (should (equal dired-actual-switches "-al"))))
    (dolist (hook (list (lambda () (dired-hide-details-mode -1)) (lambda () (setq-local romacs-dired-compact nil))))
      (let ((dired-mode-hook (list hook)))
        (romacs-dired-compact-tests--with '("one") (funcall details))))
    (dolist (hook (list #'dired-hide-details-mode (lambda () (dired-hide-details-mode 1))))
      (let ((dired-mode-hook (list hook)))
        (romacs-dired-compact-tests--with '("one")
          (should (string-match-p "\\`one 3B" (romacs-dired-compact-tests--row "one")))
          (should (= romacs-measure 88)))))
    (ert-with-temp-directory dir
      :suffix ""
      (write-region "((dired-mode (romacs-dired-compact . nil)))" nil (expand-file-name ".dir-locals.el" dir) nil 'silent)
      (with-current-buffer (dired-noselect dir)
        (unwind-protect
            (progn (should-not dired-hide-details-mode)
                   (should (equal dired-actual-switches "-al"))
                   (should (= romacs-measure 120)))
          (kill-buffer))))
    (with-current-buffer (dired-noselect temporary-file-directory "-al")
      (unwind-protect (should (equal dired-actual-switches "-al")) (kill-buffer)))
    (let ((dired-listing-switches "-lA --human-readable")
          (dired-mode-hook (list #'dired-hide-details-mode (lambda () (setq-local romacs-measure 70)))))
      (romacs-dired-compact-tests--with '("one")
        (should (equal dired-actual-switches "-lA --human-readable"))
        (should dired-hide-details-mode)
        (dired-hide-details-mode 'toggle)
        (should (= romacs-measure 70))))))

(ert-deftest romacs-dired-compact-aligns-a-line-added-while-details-hide ()
  "A file made here stood out of line once `ls's lines were shown again."
  (romacs-dired-compact-tests--with '("small")
    (write-region (make-string 123456 ?a) nil (expand-file-name "big") nil 'silent)
    (revert-buffer)
    (write-region "" nil (expand-file-name "new") nil 'silent)
    (dired-add-file (expand-file-name "new"))
    (should (= 1 (length (seq-uniq (mapcar (lambda (name)
                                             (dired-goto-file (expand-file-name name))
                                             (- (point) (pos-bol)))
                                           '("small" "big" "new"))))))))

;;; romacs-dired-compact-tests.el ends here
