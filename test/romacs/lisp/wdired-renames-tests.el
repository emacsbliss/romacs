;;; wdired-renames-tests.el --- WDired rename rounds and carried marks -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'wdired)
;; Loaded first, or its load inside `wdired-do-renames' would replace
;; the stubs below.
(require 'dired-aux)

(defun wdired-renames-tests--run (renames files &optional fails)
  "Run `wdired-do-renames' on RENAMES with only FILES existing.
A source in FAILS fails to rename.  Return (RESULT . EVENTS): EVENTS
are the progress values and attempted (FROM TO) renames in order."
  (let ((existing (copy-sequence files)) (events nil) (temps 0))
    (cl-letf (((symbol-function 'dired-rename-file)
               (lambda (from to _ok)
                 (push (list from to) events)
                 (when (member from fails)
                   (signal 'file-error (list "Cannot rename" from)))
                 (setq existing (cons to (delete from (delete to existing))))))
              ((symbol-function 'file-exists-p)
               (lambda (file) (and (member file existing) t)))
              ((symbol-function 'make-temp-name)
               (lambda (base) (format "%s.tmp%d" base (cl-incf temps))))
              ;; `progress-reporter-update' may be inlined: a reporter
              ;; whose next update is at once makes it call this.
              ((symbol-function 'make-progress-reporter)
               (lambda (&rest _) (list most-negative-fixnum)))
              ((symbol-function 'progress-reporter-do-update)
               (lambda (_reporter value &optional _text) (push value events)))
              ((symbol-function 'progress-reporter-done) #'ignore)
              ((symbol-function 'message) #'ignore)
              ((symbol-function 'dired-log) #'ignore))
      (let ((wdired-create-parent-directories nil)
            (wdired-use-interactive-rename nil))
        (cons (condition-case err (wdired-do-renames renames)
                (error (cadr err)))
              (nreverse events))))))

(ert-deftest wdired-renames-keep-rounds-order-and-progress ()
  "A chain waits a round, a swap breaks its cycle through a temporary name."
  (should
   (equal (wdired-renames-tests--run
           '(("/d/a" . "/d/b") ("/d/b" . "/d/c") ("/d/x" . "/d/y")
             ("/d/s" . "/d/t") ("/d/t" . "/d/s"))
           '("/d/a" "/d/b" "/d/x" "/d/s" "/d/t"))
          '((0 "/d/s" "/d/t" "/d/s.tmp1" "/d/b" "/d/y" "/d/c")
            -1 0 ("/d/b" "/d/c") 1 ("/d/x" "/d/y") 2 3
            1 2 3 ("/d/a" "/d/b")
            2 3 3 ("/d/t" "/d/s.tmp1")
            2 3 ("/d/s" "/d/t")
            3 ("/d/s.tmp1" "/d/s")))))

(ert-deftest wdired-renames-signal-a-clash-after-earlier-renames ()
  (should
   (equal (wdired-renames-tests--run
           '(("/d/a" . "/d/x") ("/d/b" . "/d/y") ("/d/c" . "/d/y") ("/d/d" . "/d/z"))
           '("/d/a" "/d/b" "/d/c" "/d/d"))
          '("Trying to rename 2 files to the same name"
            -1 ("/d/a" "/d/x") 0))))

(ert-deftest wdired-renames-count-a-failure-and-go-on ()
  "A failed rename counts as an error and frees nothing it waited on."
  (should
   (equal (wdired-renames-tests--run
           '(("/d/a" . "/d/b") ("/d/b" . "/d/c")) '("/d/a" "/d/b") '("/d/b"))
          '((1 "/d/b") -1 0 ("/d/b" "/d/c") 0 ("/d/a" "/d/b")))))

(ert-deftest wdired-carried-marks-look-up-as-assoc-did ()
  "Renames carry from the bottom up: an old name finds a mark a lower
rename's new name carried, before its own."
  (let ((marks '(("/d/a" . ?X) ("/d/b" . ?Y)))
        (swap '(("/d/a" . "/d/b") ("/d/b" . "/d/a"))))
    (should (equal (wdired--carried-marks t swap marks)
                   '(("/d/b" . ?Y) ("/d/a" . ?Y))))
    (should (equal (wdired--carried-marks ?K swap marks)
                   '(("/d/b" . ?K) ("/d/a" . ?K))))
    (should-not (wdired--carried-marks nil swap marks))
    (should-not (wdired--carried-marks t '(("/d/c" . "/d/e")) marks))))

(ert-deftest wdired-renamed-marks-keep-order-and-duplicates ()
  (should (equal (wdired--renamed-marks
                  '(("/d/b" . ?Y) ("/d/a" . ?Y) ("/d/a" . ?X) ("/d/c" . ?Z) ("/d/b" . ?Y))
                  '("/d/a" "/d/b" "/d/q"))
                 '(("/d/b" . ?Y) ("/d/a" . ?Y) ("/d/a" . ?X) ("/d/b" . ?Y)))))

(defun wdired-renames-tests--edit (edits)
  "Replace file names in the WDired buffer by EDITS, (OLD . NEW) pairs.
OLD is the name's last component, at the end of its line."
  (goto-char (point-min))
  (while (not (eobp))
    (when-let* ((file (wdired-get-filename nil t))
                (edit (assoc (file-name-nondirectory file) edits)))
      (dired-move-to-filename)
      (re-search-forward (concat (regexp-quote (car edit)) "$") (line-end-position))
      (replace-match (cdr edit) t t))
    (forward-line 1)))

(defun wdired-renames-tests--finish (dir listing marks edits)
  "Edit LISTING of DIR in WDired after MARKS, finish, and return the result.
The result is the sorted marks, the files and the listed names."
  (let ((wdired-confirm-overwrite nil)
        (wdired-create-parent-directories nil)
        (inhibit-message t)
        (buffer (dired-noselect listing)))
    (unwind-protect
        (with-current-buffer buffer
          (pcase-dolist (`(,file . ,char) marks)
            (dired-goto-file (expand-file-name file dir))
            (let ((dired-marker-char char)) (dired-mark 1)))
          (wdired-change-to-wdired-mode)
          (wdired-renames-tests--edit edits)
          (wdired-finish-edit)
          (list (sort (mapcar (lambda (mark) (format "%s=%c" (file-relative-name (car mark) dir) (cdr mark)))
                              (dired-remember-marks (point-min) (point-max)))
                      #'string<)
                (directory-files dir nil "\\`[^.]")
                (and (consp dired-directory)
                     (mapcar (lambda (f) (file-relative-name f dir)) (cdr dired-directory)))))
      (kill-buffer buffer))))

(ert-deftest wdired-finish-edit-carries-marks-and-flags-deletions ()
  "Marks follow renamed files, a failed rename keeps its file, and an
emptied name is flagged."
  (let ((dir (file-name-as-directory (make-temp-file "wdired-renames-" t))))
    (unwind-protect
        (progn
          (dolist (file '("a" "b" "c" "d"))
            (write-region file nil (expand-file-name file dir) nil 'silent))
          (should (equal (wdired-renames-tests--finish
                          dir dir '(("a" . ?X) ("b" . ?Y) ("c" . ?Z))
                          '(("a" . "nodir/a") ("b" . "b2") ("d" . "")))
                         '(("b2=Y" "c=Z" "d=D") ("a" "b2" "c" "d") nil))))
      (delete-directory dir t))))

(ert-deftest wdired-finish-edit-renames-an-explicit-listing ()
  (let* ((dir (file-name-as-directory (make-temp-file "wdired-renames-" t)))
         (default-directory dir))
    (unwind-protect
        (progn
          (dolist (file '("a" "b" "c"))
            (write-region file nil (expand-file-name file dir) nil 'silent))
          (should (equal (wdired-renames-tests--finish
                          dir (list "listing" "a" (expand-file-name "b" dir) "c") nil
                          '(("a" . "a2") ("b" . "b2")))
                         '(nil ("a2" "b2" "c") ("a2" "b2" "c")))))
      (delete-directory dir t))))

(ert-deftest wdired-leaves-as-a-change-of-mode ()
  "What follows the major mode, as a header's icon does, hears of Dired's
return, once the buffer is as it was."
  (let ((dir (file-name-as-directory (make-temp-file "wdired-renames-" t))) heard)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "sub" dir))
          (with-current-buffer (dired-noselect dir)
            (let ((inhibit-message t))
              (dired-insert-subdir (expand-file-name "sub" dir))
              (goto-char (point-min))
              (wdired-change-to-wdired-mode)
              (add-hook 'after-change-major-mode-hook
                        (lambda () (push (list major-mode (dired-current-directory) (buffer-modified-p)) heard)) nil t)
              (wdired-abort-changes))
            (kill-buffer)))
      (delete-directory dir t))
    (should (equal heard `((dired-mode ,dir nil))))))

(defun wdired-renames-tests--type (dir from to)
  "In a WDired of DIR replace the text FROM by TO and finish."
  (with-current-buffer (dired-noselect dir)
    (let ((wdired-allow-to-redirect-links t) (inhibit-message t))
      (wdired-change-to-wdired-mode)
      (goto-char (point-min))
      (search-forward from)
      (replace-match to t t)
      (wdired-finish-edit))
    (kill-buffer)))

(ert-deftest wdired-renames-take-a-name-as-it-is-typed ()
  "A dollar sign is part of a name and of a link's target; an absolute name
moves the file there."
  (let ((dir (file-name-as-directory (make-temp-file "wdired-" t))))
    (unwind-protect
        (progn
          (make-directory (concat dir "sub"))
          (write-region "" nil (concat dir "one") nil 'silent)
          (wdired-renames-tests--type dir "one" "$HOME-$$")
          (should (file-exists-p (concat dir "$HOME-$$")))
          (wdired-renames-tests--type dir "$HOME-$$" (concat dir "sub/two"))
          (should (file-exists-p (concat dir "sub/two")))
          (make-symbolic-link "target" (concat dir "link"))
          (wdired-renames-tests--type dir "target" "$HOME/x")
          (should (equal (file-symlink-p (concat dir "link")) "$HOME/x")))
      (delete-directory dir t))))

(ert-deftest wdired-renames-keep-a-link-that-cannot-be-changed ()
  (let ((dir (file-name-as-directory (make-temp-file "wdired-" t))))
    (unwind-protect
        (progn
          (make-symbolic-link "target" (concat dir "link"))
          ;; Longer than the system takes.
          (wdired-renames-tests--type dir "target" (make-string 5000 ?x))
          (should (equal (directory-files dir nil "link") '("link")))
          (should (equal (file-symlink-p (concat dir "link")) "target")))
      (delete-directory dir t))))

(ert-deftest wdired-renames-ask-before-a-versioned-file-is-replaced ()
  "With `dired-vc-rename-file' the file that had the name was deleted."
  (skip-unless (executable-find "git"))
  (let* ((dir (file-name-as-directory (make-temp-file "wdired-vc-" t))) (default-directory dir)
         (dired-vc-rename-file t) (answer nil) (asked 0))
    (unwind-protect
        (cl-flet ((rename ()
                    (wdired-do-renames (list (cons (concat dir "a") (concat dir "b"))))
                    (list asked (file-exists-p "a") (with-temp-buffer (insert-file-contents "b") (buffer-string)))))
          (call-process "git" nil nil nil "init" "-q")
          (dolist (name '("a" "b")) (write-region name nil name nil 'silent))
          (call-process "git" nil nil nil "add" "a" "b")
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) (cl-incf asked) answer))
                    ((symbol-function 'dired-log) #'ignore))
            (should (equal (rename) '(1 t "b")))
            (setq answer t)
            (should (equal (rename) '(2 nil "a")))))
      (delete-directory dir t))))
