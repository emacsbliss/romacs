;;; romacs-drop-tests.el --- Files another program lets go on a pane -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'dnd)
(require 'romacs-drop)
(require 'romacs-floater)

(defvar romacs-drop-tests--told nil "What the user was told, the latest first.")

(defun romacs-drop-tests--read (files)
  "The event of FILES, (WINDOW PATHS REFUSED), as the host's is read for a command."
  (let ((romacs--reading-command-keys t))
    (romacs--pointer-event (list 'romacs-pointer nil 'romacs-drop-files 5 5 files 0 nil nil 0))))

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
    (let* (given (asked nil) (good (concat dir "a.txt"))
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

(ert-deftest romacs-drop-asks-nothing-of-who-is-answering ()
  "A prompt, a prefix or a command that reads a key gets no event of it, and
the selection, the prompt and what was typed stay."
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
      (cl-letf (((symbol-function 'this-single-command-keys) (lambda () [?\C-x])))
        (push (romacs-drop-tests--read files) read))
      (let ((romacs--reading-command-keys nil))
        (push (romacs--pointer-event (list 'romacs-pointer nil 'romacs-drop-files 5 5 files 0 nil nil 0)) read))
      (should (equal read '(nil nil nil)))
      (should (= (length romacs-drop-tests--told) 3))
      (should (string-match-p "minibuffer" (nth 2 romacs-drop-tests--told)))
      (should (eq (selected-window) here))
      (should-not (get-file-buffer (concat dir "a.txt"))))))

(ert-deftest romacs-drop-is-for-the-pane-that-was-there ()
  "No other pane gets the files: not the one that came instead, nor any when
they were let go on none or their names never came."
  (romacs-drop-tests--with '("a.txt")
    (let ((paths (list (concat dir "a.txt"))))
      (dolist (files `((changed ,paths nil) (nil ,paths nil) (,there nil nil)))
        (should-not (romacs-drop-tests--read files)))
      (should (equal (length (delete-dups (copy-sequence romacs-drop-tests--told))) 3))
      ;; Another buffer there once the event is read, or no window.
      (let ((event (romacs-drop-tests--read (list there paths nil))))
        (set-window-buffer there (window-buffer here))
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

(ert-deftest romacs-drop-on-a-panel-is-for-the-pane-under-it ()
  (romacs-drop-tests--with '("a.txt")
    (let ((panel (make-symbol "panel")) (rows (generate-new-buffer " *rows*")) (over (split-window there)))
      (set-window-buffer over rows)
      (cl-letf* ((frame (symbol-function 'window-frame))
                 ((symbol-function 'window-frame) (lambda (&optional window) (if (eq window over) panel (funcall frame window))))
                 ((symbol-function 'romacs-chrome-root-frame) (lambda (&rest _) (selected-frame)))
                 ((symbol-function 'frame-parameter) (lambda (_ name) (and (eq name 'romacs-layer-anchor) there))))
        (pcase (romacs-drop-tests--read (list over (list (concat dir "a.txt")) nil))
          (`(romacs-drop-files (,window . ,_) ,buffer . ,_)
           (should (eq window there))
           (should (eq buffer (window-buffer there))))
          (other (ert-fail other)))))))

(defun romacs-drop-tests--all (uris _action) (cons 'took uris))
(put 'romacs-drop-tests--all 'dnd-multiple-handler t)
(put 'romacs-drop-tests--all 'romacs-drop-label (lambda (what) (concat "Keep " what)))

(ert-deftest romacs-drop-the-label-is-the-handler-s-that-gets-the-files ()
  (romacs-drop-tests--with nil
    (cl-flet ((says (paths &optional refused) (romacs-drop--says there paths refused)))
      (should (equal (says nil) "Open files"))
      (should (equal (says '("/tmp/α b.txt")) "Open α b.txt"))
      (should (equal (says '("/tmp/dir/" "/b") '("x")) "Open 2 files"))
      (should (string-match-p "this computer" (says nil '("https://example.org"))))
      (with-current-buffer (window-buffer there)
        (setq-local dnd-protocol-alist '(("\\.png\\'" . romacs-drop-tests--all) ("^file:" . dnd-open-local-file))))
      (should (equal (says '("/a.png")) "Keep a.png"))
      ;; Most of them are not its.
      (should (equal (says '("/a.png" "/b" "/c")) "Open 3 files"))
      (with-current-buffer (window-buffer there) (setq-local dnd-protocol-alist '(("^file:" . ignore))))
      (should (equal (says '("/a")) "Drop a on there"))
      (cl-letf (((symbol-function 'active-minibuffer-window) #'always))
        (should (string-match-p "minibuffer" (says '("/a"))))))))

;;; romacs-drop-tests.el ends here
