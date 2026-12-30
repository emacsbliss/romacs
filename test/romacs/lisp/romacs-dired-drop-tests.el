;;; romacs-dired-drop-tests.el --- Files let go on a listing are copied there -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dired)
(require 'dired-aux)
(require 'wdired)
(require 'romacs-drop)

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
     (should (equal (romacs-drop--says (selected-window) paths nil)
                    (format "Copy 3 files to %s" (abbreviate-file-name (directory-file-name to)))))
     (apply #'romacs-dired-drop-tests--drop nil paths)
     (should (equal (romacs-dired-drop-tests--tree from) before))
     (should (equal (romacs-dired-drop-tests--tree to)
                    (sort (cons '("sub/old.txt" . "old") before) (lambda (a b) (string< (car a) (car b))))))
     (dolist (name '("a%20b.txt" "α ώ.txt" "folder"))
       (should (save-excursion (dired-goto-file (concat to name))))))))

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

(ert-deftest romacs-dired-drop-where-no-file-can-go ()
  "The label says so before, and nothing is copied."
  (romacs-dired-drop-tests--with
   (romacs-dired-drop-tests--write (concat from "a") "new")
   (let ((refused (lambda (says)
                    (should (string-match-p says (romacs-drop--says (selected-window) (list (concat from "a")) nil)))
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
