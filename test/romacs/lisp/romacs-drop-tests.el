;;; romacs-drop-tests.el --- Files another program lets go on a pane -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dnd)
(require 'romacs-drop)
(require 'romacs-floater)

(defvar romacs-drop-tests--told nil "What the user was told, the latest first.")

(defun romacs-drop-tests--host (base amount &optional busy)
  "The event of the host's BASE with AMOUNT, as read for a command, or while
one is BUSY and reads for itself."
  (let ((romacs--reading-command-keys (not busy)))
    (romacs--pointer-event (list 'romacs-pointer nil base 5 5 amount 0 nil nil 0))))

(defun romacs-drop-tests--read (files)
  "The event of FILES, (WINDOW PATHS REFUSED), let go and then named."
  (romacs-drop-tests--host 'romacs-files-let-go (list 1 (car files)))
  (romacs-drop-tests--host 'romacs-files-named (cons 1 (cdr files))))

(defmacro romacs-drop-tests--with (names &rest body)
  "BODY with files of NAMES in `dir', in a frame of two panes, `here' the
selected one and `there', and with what the user is told kept."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "romacs-drop" t))) (romacs-drop-tests--told nil)
          (buffers (buffer-list)) (file-name-history nil))
     (dolist (name ,names) (write-region name nil (concat dir name) nil 'silent))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (let ((here (selected-window)) (there (split-window)))
             (set-window-buffer here (generate-new-buffer "here"))
             (set-window-buffer there (generate-new-buffer "there"))
             (cl-letf (((symbol-function 'romacs-drop-tell) (lambda (why) (push why romacs-drop-tests--told))))
               (ignore here there)
               ,@body)))
       (dolist (buffer (buffer-list))
         (unless (memq buffer buffers)
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(defun romacs-drop-tests--type (&rest events)
  "Have the command loop read EVENTS and run what they are bound to."
  (execute-kbd-macro (vconcat events)))

(ert-deftest romacs-drop-visits-the-files-in-the-pane-they-are-let-go-on ()
  "Names that look encoded are the files' own, and each is visited once."
  (let ((names '("b.txt" "a%20b#c+d ?.txt" "αρχείο ώ.txt")) (inhibit-message t))
    (romacs-drop-tests--with names
      (let ((paths (mapcar (lambda (name) (concat dir name)) names)))
        (romacs-drop-tests--type (romacs-drop-tests--read (list there paths nil)))
        (should (equal (mapcar (lambda (path) (with-current-buffer (get-file-buffer path) (buffer-string))) paths) names))
        (should (eq (window-buffer there) (get-file-buffer (nth 2 paths))))
        (should (eq (selected-window) there))
        (should (equal (buffer-name (window-buffer here)) "here"))
        (should (equal (mapcar #'expand-file-name file-name-history) (reverse paths)))
        (should-not romacs-drop-tests--told)))))

(ert-deftest romacs-drop-on-a-dedicated-pane-visits-elsewhere ()
  (romacs-drop-tests--with '("a.txt" "b.txt")
    (set-window-dedicated-p there t)
    (let ((inhibit-message t) (paths (list (concat dir "a.txt") (concat dir "b.txt"))))
      (romacs-drop-tests--type (romacs-drop-tests--read (list there paths nil)))
      (should (equal (buffer-name (window-buffer there)) "there"))
      (should (seq-every-p #'get-file-buffer paths))
      (should (get-buffer-window (get-file-buffer (nth 1 paths)))))))

(ert-deftest romacs-drop-takes-only-files-here ()
  "Another host's file, or none, is asked nothing and given to nobody, and
does not keep the others from their pane."
  (romacs-drop-tests--with '("a.txt")
    (let* (given (asked nil) (good (concat dir "a.txt")) (inhibit-message t)
           (dnd-protocol-alist `(("" . ,(lambda (uri _) (push (dnd-get-local-file-name uri) given))))))
      (cl-letf* ((readable (symbol-function 'file-readable-p))
                 ((symbol-function 'file-readable-p) (lambda (path) (push path asked) (funcall readable path)))
                 ((symbol-function 'browse-url-select-handler) (lambda (&rest _) (error "Browsed"))))
        (romacs-drop-tests--type
         (romacs-drop-tests--read
          (list there (list "/ssh:host:/etc/passwd" "/:/etc/passwd" good (concat dir "none")) '("https://example.org/x"))))
        (should (equal given (list good)))
        (should (equal asked (list good)))
        (should (string-match-p "passwd, passwd, none and 1 more\\'" (car romacs-drop-tests--told)))
        (setq given nil)
        (romacs-drop-tests--type (romacs-drop-tests--read (list there nil '("https://example.org/x"))))
        (should-not given)
        (should (equal (list (buffer-name (window-buffer there)) (with-current-buffer "there" (buffer-size))) '("there" 0)))))))

(defvar romacs-drop-tests--asked nil "What `romacs-drop-tests--handler' was asked.")
(defun romacs-drop-tests--handler (&rest call) (push call romacs-drop-tests--asked) nil)

(ert-deftest romacs-drop-takes-local-images-with-auto-image-file-mode ()
  "An image's handler still inserts it but must not hide a remote handler."
  (require 'image-file)
  (romacs-drop-tests--with '("here.png")
    (let* ((local (concat dir "here.png")) (remote "/ssh:host:/there.png")
           (romacs-drop-tests--asked nil) (auto-image-file-mode t)
           (file-name-handler-alist `((,(image-file-name-regexp) . image-file-handler)
                                      ("\\`/ssh:" . romacs-drop-tests--handler))))
      (should (eq (find-file-name-handler local 'insert-file-contents) 'image-file-handler))
      (should (equal (romacs-drop--sorted-out (list local remote)) (cons (list local) (list remote))))
      (should (eq (find-file-name-handler remote 'file-remote-p) 'romacs-drop-tests--handler))
      (should-not romacs-drop-tests--asked))))

(ert-deftest romacs-drop-shows-no-made-up-name-to-a-file-name-handler ()
  "One that is another host's or a quoted one only once its dots are gone
is refused too: asked about it, its handler would connect."
  (romacs-drop-tests--with '("a.txt")
    (let* (given (romacs-drop-tests--asked nil) (good (concat dir "a.txt"))
           (made-up '("/tmp/../rec:host:/x" "//rec:host:/x" "/rec:host:/x/." "/tmp/..//:/etc/passwd"))
           (dnd-protocol-alist `(("" . ,(lambda (uri _) (push (dnd-get-local-file-name uri) given)))))
           (file-name-handler-alist (cons '("\\`/\\(?:rec:\\|:\\)" . romacs-drop-tests--handler) file-name-handler-alist)))
      (romacs-drop-tests--type
       (romacs-drop-tests--read
        (list there `(,@made-up ,(concat dir "none/../a.txt")) nil)))
      ;; Nor is one good where the disk has a file of that very name.
      (cl-letf (((symbol-function 'file-regular-p) #'always) ((symbol-function 'file-readable-p) #'always))
        (should-not (car (romacs-drop--sorted-out made-up))))
      (should-not romacs-drop-tests--asked)
      (should (equal given (list good)))
      (should (string-match-p "x, x, \\. and 1 more\\'" (car romacs-drop-tests--told))))))

(ert-deftest romacs-drop-asks-nothing-of-who-is-answering ()
  "A prompt, a prefix or a command that reads a key gets no event of it, and
the selection, the prompt and what was typed stay.  The files let go then
are nobody's when their names come, though all is answered."
  (romacs-drop-tests--with '("a.txt")
    (let* ((files (list there (list (concat dir "a.txt")) nil)) read
           (drop (lambda () (interactive) (push (romacs-drop-tests--read files) read))))
      ;; Typed in the minibuffer, before the answer is done.
      (should (equal (let ((unread-command-events nil) (minibuffer-local-map (copy-keymap minibuffer-local-map)) (executing-kbd-macro nil))
                       (define-key minibuffer-local-map [f8] drop)
                       (cl-letf (((symbol-function 'active-minibuffer-window)
                                  (lambda () (and (> (minibuffer-depth) 0) (minibuffer-window)))))
                         (let ((answer nil))
                           (define-key global-map [f9] (lambda () (interactive) (setq answer (read-from-minibuffer "Name: "))))
                           (unwind-protect (romacs-drop-tests--type 'f9 ?x 'f8 ?y ?\r)
                             (define-key global-map [f9] nil))
                           answer)))
                     "xy"))
      (let ((let-go (lambda (number &optional busy) (romacs-drop-tests--host 'romacs-files-let-go (list number there) busy)))
            (named (lambda (number &optional busy) (romacs-drop-tests--host 'romacs-files-named (cons number (cdr files)) busy))))
        (cl-letf (((symbol-function 'this-single-command-keys) (lambda () [?\C-x]))) (push (funcall let-go 1) read))
        (push (funcall named 1) read)
        (push (funcall let-go 2 'busy) read)
        (push (funcall named 2) read)
        ;; A question asked since they were let go.
        (push (funcall let-go 3) read)
        (push (funcall named 3 'busy) read)
        (push (funcall named 3) read))
      (should (equal (delete-dups read) '(nil)))
      (should (= (length romacs-drop-tests--told) 4))
      (should (string-match-p "minibuffer" (nth 3 romacs-drop-tests--told)))
      (should (eq (selected-window) here))
      (should-not (get-file-buffer (concat dir "a.txt"))))))

(ert-deftest romacs-drop-each-is-for-its-own-pane ()
  "Two let go before either is named do not take each other's files."
  (romacs-drop-tests--with '("a.txt" "b.txt")
    (romacs-drop-tests--host 'romacs-files-let-go (list 1 there))
    (romacs-drop-tests--host 'romacs-files-let-go (list 2 here))
    (let ((name (lambda (number file) (romacs-drop-tests--host 'romacs-files-named (list number (list file) nil)))))
      (should (equal (list (caadr (funcall name 1 "/a")) (caadr (funcall name 2 "/b")) (funcall name 1 "/a") (funcall name 3 "/c"))
                     (list there here nil nil))))
    (should-not romacs-drop-tests--told)))

(ert-deftest romacs-drop-is-for-the-pane-that-was-there ()
  "No other pane gets the files: not the one that came instead, nor any when
they were let go on none or their names never came."
  (romacs-drop-tests--with '("a.txt")
    (let ((paths (list (concat dir "a.txt"))))
      (dolist (files `((changed ,paths nil) (nil ,paths nil) (,there nil nil)))
        (should-not (romacs-drop-tests--read files)))
      (should (equal (length (delete-dups (copy-sequence romacs-drop-tests--told))) 3))
      ;; Another buffer there as they are named, or once the event is read,
      ;; or no window.
      (let ((event (romacs-drop-tests--read (list there paths nil))))
        (romacs-drop-tests--host 'romacs-files-let-go (list 1 there))
        (set-window-buffer there (window-buffer here))
        (should-not (romacs-drop-tests--host 'romacs-files-named (list 1 paths nil)))
        (should (equal (car romacs-drop-tests--told) romacs-drop--changed))
        (should-error (funcall #'romacs-drop-files event) :type 'user-error)
        (delete-window there)
        (should-error (funcall #'romacs-drop-files event) :type 'user-error))
      (should-not (get-file-buffer (car paths))))))

(ert-deftest romacs-drop-ends-a-menu-and-reaches-the-pane ()
  "A menu that takes every key hides, and the files go where they were let go."
  (romacs-drop-tests--with '("a.txt")
    (let ((menu (generate-new-buffer " *menu*")) (file (concat dir "a.txt")) (inhibit-message t) hidden)
      (cl-letf (((symbol-function 'romacs-floater--keys-window) (lambda () (and (not hidden) here))))
        (romacs-floater-take-keys menu nil (lambda (_) (setq hidden t)))
        (romacs-drop-tests--type (romacs-drop-tests--read (list there (list file) nil))))
      (should hidden)
      (should (eq (window-buffer there) (get-file-buffer file))))))

(defun romacs-drop-tests--all (uris _action) (cons 'took uris))
(put 'romacs-drop-tests--all 'dnd-multiple-handler t)
(put 'romacs-drop-tests--all 'romacs-drop-label (lambda (what) (list 'copy (concat "Keep " what) "α place")))

(ert-deftest romacs-drop-the-label-is-the-handler-s-that-gets-the-files ()
  (romacs-drop-tests--with nil
    (cl-flet ((says (names &optional count refused)
                (let ((says (romacs-drop--says there names (or count (length names)) (or refused 0))))
                  (if (stringp says) says (string-join (cdr says) " > ")))))
      (should (equal (says nil) "Open files"))
      (should (equal (says '("/tmp/α b.txt")) "Open α b.txt"))
      (should (equal (says '("/tmp/dir/" "/b") 700 1) "Open 700 files"))
      (should (equal (says '("/")) "Open /"))
      (should (string-match-p "this computer" (says nil 0 1)))
      (with-current-buffer (window-buffer there)
        (setq-local dnd-protocol-alist '(("\\.png\\'" . romacs-drop-tests--all) ("^file:" . dnd-open-local-file))))
      (should (equal (says '("/a.png")) "Keep a.png > α place"))
      ;; Most of them are not its.
      (should (equal (says '("/a.png" "/b" "/c")) "Open 3 files"))
      (with-current-buffer (window-buffer there) (setq-local dnd-protocol-alist '(("^file:" . ignore))))
      (should (equal (says '("/a")) "Give a > there"))
      (cl-letf (((symbol-function 'active-minibuffer-window) #'always))
        (should (string-match-p "minibuffer" (says '("/a"))))))))

(ert-deftest romacs-drop-the-label-fits-its-pane ()
  "Both ends of a long name and of a long place stay, in any width."
  (let ((says (list 'copy (concat "Copy " (make-string 60 ?n) ".txt") (concat "~/" (make-string 60 ?p) "/end"))))
    (dolist (columns '(1 9 30 80))
      (should (<= (string-width (romacs-drop--text says columns)) (max columns 9))))
    (should (string-match-p "\\` *[^ ]* ?Copy n+.*n+\\.txt to ~/p+.*/end\\'" (romacs-drop--text says 60)))
    (should (string-suffix-p "Open a.txt" (romacs-drop--text '(default "Open a.txt") 60)))))

(ert-deftest romacs-drop-the-label-lets-the-pointer-through ()
  "Files let go on the label are for the pane it is on, which it says."
  (romacs-drop-tests--with nil
    (let (shown)
      (cl-letf (((symbol-function 'romacs-layer-show) (lambda (_ &rest args) (setq shown args)))
                ((symbol-function 'string-pixel-width) (lambda (text &rest _) (string-width text))))
        (romacs--drag-look (list there '("/a.txt") 1 0)))
      (should (eq (cdr (assq 'romacs-layer-pointer-passthrough (plist-get shown :parameters))) t))
      (should (eq (nth 1 (plist-get shown :position)) there)))))

(ert-deftest romacs-drop-hides-the-label-as-files-are-let-go ()
  "Before the user is told why they are not taken, whichever frame is selected."
  (romacs-drop-tests--with nil
    (let (happened)
      (cl-letf (((symbol-function 'romacs-drop--hide) (lambda () (push 'hidden happened)))
                ((symbol-function 'romacs-drop-tell) (lambda (_) (push 'told happened))))
        (should-not (romacs-drop-tests--host 'romacs-files-let-go (list 1 there) 'busy))
        (should (equal happened '(told hidden)))
        (setq happened nil)
        (should-not (romacs-drop-tests--host 'romacs-files-let-go (list 1 there)))
        (should (equal happened '(hidden)))))))

;;; romacs-drop-tests.el ends here
