;;; romacs-dired-drop-tests.el --- Files let go on a listing are copied there -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dired)
(require 'dired-aux)
(require 'wdired)
(require 'romacs-drop)
(require 'romacs-layer)

(defun romacs-dired-drop-tests--write (file text)
  (make-directory (file-name-directory file) t)
  (write-region text nil file nil 'silent))

(defun romacs-dired-drop-tests--tree (directory)
  "Every file below DIRECTORY and its text, by name, and links' targets."
  (sort (mapcar (lambda (file) (cons (file-relative-name file directory)
                                     (or (file-symlink-p file) (with-temp-buffer (insert-file-contents file) (buffer-string)))))
                (seq-remove (lambda (file) (and (file-directory-p file) (not (file-symlink-p file))))
                            (directory-files-recursively directory "" nil)))
        (lambda (a b) (string< (car a) (car b)))))

(defmacro romacs-dired-drop-tests--with (&rest body)
  "BODY in the listing of `to', files coming from `from', both fresh."
  `(let* ((root (file-truename (file-name-as-directory (make-temp-file "romacs-dired-drop" t))))
          (from (concat root "from/")) (to (concat root "to/")) (buffers (buffer-list))
          (dired-recursive-copies 'always) (dired-backup-overwrite nil) (dired-copy-preserve-time nil) (inhibit-message t))
     (ignore from)
     (make-directory from) (make-directory to)
     (when (get-buffer dired-log-buffer) (kill-buffer dired-log-buffer))
     (unwind-protect (save-window-excursion (switch-to-buffer (dired-noselect to)) ,@body)
       (dolist (buffer (buffer-list)) (unless (memq buffer buffers) (kill-buffer buffer)))
       (delete-directory root t))))

(defun romacs-dired-drop-tests--drop (answers &rest files)
  "Let FILES go on the selected listing, ANSWERS answering each question.
Return the answers left over."
  (cl-letf (((symbol-function 'read-char-choice)
             (lambda (prompt &rest _) (or (pop answers) (ert-fail (concat "Asked " prompt))))))
    (funcall #'romacs-drop-files `(romacs-drop-files (,(selected-window) nil (0 . 0) 0) ,(current-buffer) ,files nil)))
  answers)

(defun romacs-dired-drop-tests--log ()
  (if (get-buffer dired-log-buffer) (with-current-buffer dired-log-buffer (buffer-string)) ""))

(ert-deftest romacs-dired-drop-copies-to-the-listing-s-own-directory ()
  "Not to the subdirectory point is in; names stay as they are and so do the
files that were let go."
  (romacs-dired-drop-tests--with
   (dolist (name '("a%20b.txt" "α ώ.txt" "folder/in/deep.txt" "folder/top.txt"))
     (romacs-dired-drop-tests--write (concat from name) name))
   (romacs-dired-drop-tests--write (concat to "sub/old.txt") "old")
   (revert-buffer)
   (dired-insert-subdir (concat to "sub/"))
   (dired-goto-file (concat to "sub/old.txt"))
   (let ((before (romacs-dired-drop-tests--tree from))
         (paths (list (concat from "a%20b.txt") (concat from "folder/") (concat from "α ώ.txt"))))
     (should (equal (romacs-drop--says (selected-window) paths 3 0)
                    (list 'copy "Copy 3 files" (abbreviate-file-name (directory-file-name to)))))
     (apply #'romacs-dired-drop-tests--drop nil paths)
     (should (equal (romacs-dired-drop-tests--tree from) before))
     (should (equal (romacs-dired-drop-tests--tree to)
                    (sort (cons '("sub/old.txt" . "old") before) (lambda (a b) (string< (car a) (car b))))))
     ;; In the listing's order, each marked, not as they were let go.
     (should (equal (save-excursion
                      (goto-char (point-min))
                      (let (rows)
                        (while (re-search-forward "^C.*" (save-excursion (dired-goto-subdir (concat to "sub/")) (point)) t)
                          (push (dired-get-filename 'no-dir) rows))
                        (nreverse rows)))
                    (directory-files to nil "\\`[^.s]")))
     ;; Point is where it was.
     (should (equal (dired-get-filename) (concat to "sub/old.txt"))))))

(ert-deftest romacs-dired-drop-confirms-only-success-and-retires-its-label ()
  (romacs-dired-drop-tests--with
   (let ((file (concat from "a")) (pre-command-hook nil) (window-state-change-hook nil)
         (timer-list nil) shown)
     (romacs-dired-drop-tests--write file "new")
     (romacs-dired-drop-tests--write (concat to "old") "old")
     (revert-buffer)
     (dired-goto-file (concat to "old"))
     (cl-letf (((symbol-function 'display-graphic-p) #'always)
               ((symbol-function 'string-pixel-width) (lambda (text &rest _) (string-width text)))
               ((symbol-function 'romacs-layer-show)
                (lambda (buffer &rest args)
                  (setq shown (list (car (plist-get args :position)) (with-current-buffer buffer (buffer-string))))))
               ((symbol-function 'romacs-drop--shown-p) (lambda () shown))
               ((symbol-function 'romacs-layer-hide) (lambda (_) (setq shown nil))))
       (romacs-dired-drop-tests--drop nil file)
       (should (equal (dired-get-filename) (concat to "a")))
       (should (eq (car shown) 'window-bottom-center))
       (should (string-search "Copied 1 file to " (cadr shown)))
       (let ((timer (car romacs-drop--confirmation)))
         (should (memq timer timer-list))
         (romacs--drag-look (list (selected-window) (list file) 1 0))
         (should-not (memq timer timer-list))
         (apply (timer--function timer) (timer--args timer))
         (should (string-search "Copy a to " (cadr shown))))
       (romacs--drag-look nil)
       (romacs-dired-drop-tests--drop '(?n) file)
       (should-not shown)
       (romacs-dired-drop-tests--drop '(?y) file)
       (should shown)
       (run-hooks 'pre-command-hook)
       (should-not (or shown romacs-drop--confirmation))
       (romacs-dired-drop-tests--drop '(?y) file)
       (timer-event-handler (car romacs-drop--confirmation))
       (should-not (or shown romacs-drop--confirmation))
       (romacs-dired-drop-tests--drop '(?y) file)
       (set-window-buffer (selected-window) (get-buffer-create "other"))
       (run-hooks 'window-state-change-hook)
       (should-not (or shown romacs-drop--confirmation pre-command-hook window-state-change-hook))))))

(ert-deftest romacs-dired-drop-asks-before-it-overwrites ()
  "One refused does not keep the later ones, `!' is for all that follow, and
a backup is kept where Dired keeps one."
  (romacs-dired-drop-tests--with
   (let ((names '("a" "b" "c" "d")) (dired-backup-overwrite 'always))
     (dolist (name names)
       (romacs-dired-drop-tests--write (concat from name) (concat "new " name))
       (unless (equal name "d") (romacs-dired-drop-tests--write (concat to name) (concat "old " name))))
     (should-not (apply #'romacs-dired-drop-tests--drop '(?n ?!) (mapcar (lambda (name) (concat from name)) names)))
     (should (equal (romacs-dired-drop-tests--tree to)
                    '(("a" . "old a") ("b" . "new b") ("b~" . "old b") ("c" . "new c") ("c~" . "old c") ("d" . "new d"))))
     (should (= (length (romacs-dired-drop-tests--tree from)) 4))
     ;; Two of one name: the second would overwrite the first.
     (romacs-dired-drop-tests--write (concat root "else/e") "2")
     (romacs-dired-drop-tests--write (concat from "e") "1")
     (should-not (romacs-dired-drop-tests--drop '(?n) (concat from "e") (concat root "else/e")))
     (should (equal (cdr (assoc "e" (romacs-dired-drop-tests--tree to))) "1")))))

(ert-deftest romacs-dired-drop-skips-what-a-copy-would-destroy ()
  "Nothing is asked, what is there stays, the reason is told and the rest is
copied."
  (romacs-dired-drop-tests--with
   (dolist (name '("link" "folder/x" "twin" "file/in" "plain")) (romacs-dired-drop-tests--write (concat from name) "new"))
   (dolist (name '("folder/x" "own" "file" "sub/in")) (romacs-dired-drop-tests--write (concat to name) "old"))
   (romacs-dired-drop-tests--write (concat root "precious") "old")
   (romacs-dired-drop-tests--write (concat from "sub") "new")
   (make-symbolic-link (concat root "precious") (concat to "link"))
   (make-symbolic-link to (concat root "alias"))
   (add-name-to-file (concat from "twin") (concat to "twin"))
   (let ((before (romacs-dired-drop-tests--tree to)))
     (romacs-dired-drop-tests--drop nil (concat from "link") (concat from "folder/") (concat from "twin") (concat from "file")
                                    (concat from "sub") (concat to "own") (concat root "alias/own") root "/" (concat from "plain"))
     (should (equal (romacs-dired-drop-tests--tree to)
                    (sort (cons '("plain" . "new") before) (lambda (a b) (string< (car a) (car b))))))
     (should (equal (with-temp-buffer (insert-file-contents (concat root "precious")) (buffer-string)) "old"))
     (let ((log (romacs-dired-drop-tests--log)))
       (should (= (cl-count-if (lambda (line) (string-prefix-p "Not copied: " line)) (split-string log "\n")) 9))
       (should (string-match-p "9 of 10 files skipped" log))))))

(ert-deftest romacs-dired-drop-keeps-every-file-let-go ()
  "The name of one is not overwritten with another, though the user would
have it, nor what shares its text; of a name twice there, the one replaced
is only that name."
  (romacs-dired-drop-tests--with
   (dolist (name '("a" "b" "c")) (romacs-dired-drop-tests--write (concat from name) (concat "source " name)))
   (add-name-to-file (concat from "b") (concat to "a"))
   (romacs-dired-drop-tests--write (concat to "c") "target c")
   (add-name-to-file (concat to "c") (concat root "other"))
   (should-not (romacs-dired-drop-tests--drop '(?!) (concat from "a") (concat from "b") (concat from "c")))
   (should (equal (romacs-dired-drop-tests--tree from) '(("a" . "source a") ("b" . "source b") ("c" . "source c"))))
   (should (equal (romacs-dired-drop-tests--tree to) '(("a" . "source b") ("b" . "source b") ("c" . "source c"))))
   (should (equal (with-temp-buffer (insert-file-contents (concat root "other")) (buffer-string)) "target c"))
   (should (string-match-p "one of the files let go" (romacs-dired-drop-tests--log)))))

(ert-deftest romacs-dired-drop-writes-into-nothing-that-is-no-file ()
  "A pipe has no reader: opened to be written, it held the program for good.
One that comes while the question waits is left alone too, and so is what
a link put there then leads to."
  (romacs-dired-drop-tests--with
   (dolist (name '("pipe" "a" "b" "c")) (romacs-dired-drop-tests--write (concat from name) "new"))
   (dolist (name '("a" "b" "c")) (romacs-dired-drop-tests--write (concat to name) "old"))
   (romacs-dired-drop-tests--write (concat root "precious") "old")
   (let ((pipe (lambda (name) (delete-file (concat to name)) (call-process "mkfifo" nil nil nil (concat to name)))) asked)
     (funcall pipe "pipe")
     (cl-letf (((symbol-function 'read-char-choice)
                (lambda (&rest _)
                  (pcase (push t asked)
                    ('(t) (funcall pipe "a"))
                    ('(t t) (delete-file (concat to "b")) (make-symbolic-link (concat root "precious") (concat to "b"))))
                  ?y)))
       (funcall #'romacs-drop-files `(romacs-drop-files (,(selected-window) nil (0 . 0) 0) ,(current-buffer)
                                                        ,(mapcar (lambda (name) (concat from name)) '("pipe" "a" "b" "c")) nil)))
     (should (= (length asked) 3)))
   (should (equal (with-temp-buffer (insert-file-contents (concat root "precious")) (buffer-string)) "old"))
   (should (equal (file-symlink-p (concat to "b")) (concat root "precious")))
   (should (equal (with-temp-buffer (insert-file-contents (concat to "c")) (buffer-string)) "new"))
   (dolist (name '("pipe" "a"))
     (should (string-prefix-p "p" (file-attribute-modes (file-attributes (concat to name))))))
   ;; No half of a copy is left there.
   (should (equal (directory-files to) '("." ".." "a" "b" "c" "pipe")))))

(ert-deftest romacs-dired-drop-replaces-the-very-name-it-asked-about ()
  "Defect: a link put there after the last look was followed, and what it
leads to overwritten.  A copy that fails leaves what was there."
  (romacs-dired-drop-tests--with
   (dolist (name '("a" "b")) (romacs-dired-drop-tests--write (concat from name) "new") (romacs-dired-drop-tests--write (concat to name) "old"))
   (romacs-dired-drop-tests--write (concat root "precious") "old")
   (let ((copy (symbol-function 'dired-copy-file-recursive)))
     (cl-letf (((symbol-function 'dired-copy-file-recursive)
                (lambda (source target &rest arguments)
                  (when (string-suffix-p "b" source) (signal 'file-error '("Disk full")))
                  (delete-file (concat to "a"))
                  (make-symbolic-link (concat root "precious") (concat to "a"))
                  (apply copy source target arguments))))
       (should-not (romacs-dired-drop-tests--drop '(?!) (concat from "a") (concat from "b")))))
   (should (equal (with-temp-buffer (insert-file-contents (concat root "precious")) (buffer-string)) "old"))
   (should (equal (romacs-dired-drop-tests--tree to) '(("a" . "new") ("b" . "old"))))))

(ert-deftest romacs-dired-drop-where-no-file-can-go ()
  "The label says so before, and nothing is copied."
  (romacs-dired-drop-tests--with
   (romacs-dired-drop-tests--write (concat from "a") "new")
   ;; However `default-directory' is written, it names a directory.
   (let ((default-directory (directory-file-name to))) (should (equal (romacs-dired-drop--directory) to)))
   (let ((refused (lambda (says)
                    (should (string-match-p says (romacs-drop--says (selected-window) (list (concat from "a")) 1 0)))
                    (should-error (romacs-dired-drop-tests--drop nil (concat from "a")) :type 'user-error))))
     (cl-letf (((symbol-function 'dired-create-files) (lambda (&rest _) (ert-fail "Copied"))))
       (let ((default-directory "/ssh:nowhere:/tmp/")) (funcall refused "not uploaded"))
       (romacs-dired-drop-tests--write (concat to "b") "old")
       (revert-buffer)
       (wdired-change-to-wdired-mode)
       (funcall refused "Finish renaming")
       (wdired-abort-changes)))
   (should-not (file-exists-p (concat to "a")))))

(ert-deftest romacs-dired-drop-leaves-moves-and-links-to-dired ()
  (romacs-dired-drop-tests--with
   (dolist (name '("a" "b" "c")) (romacs-dired-drop-tests--write (concat from name) name))
   (cl-flet ((give (action &rest names)
               (dnd-handle-multiple-urls (selected-window) (mapcar (lambda (name) (concat "file://" from name)) names) action)))
     (should (eq (give 'move "a" "b") 'move))
     (should (eq (give 'link "c") 'link))
     (should (equal (romacs-dired-drop-tests--tree from) '(("c" . "c"))))
     (should (equal (romacs-dired-drop-tests--tree to) `(("a" . "a") ("b" . "b") ("c" . ,(concat from "c"))))))))

;;; romacs-dired-drop-tests.el ends here
