;;; library-ui-tests.el --- The Library screen, used by hand  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; What people do on the Library screen, done with their keys in a window over
;; the real core with a database of its own.  A test says what the screen
;; shows and what the Library then knows, not how the screen keeps it.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'library)
(require 'library-ui)
(require 'library-manuals)
(require 'gnosis)
(require 'gnosis-nodes)
(require 'gnosis-links)
(require 'org-id)
(require 'romacs-complete)
(require 'romacs-editing-style)
(require 'romacs-evil-views)

(defvar desktop-buffer-major-mode)
(defvar desktop-buffer-mode-handlers)
(defvar desktop-save-buffer)
(defvar manual-program)
(defvar romacs-complete-position)

;;;; A Library of invented things, on the screen

(defun library-ui-tests--add (items)
  "Put ITEMS, each (PATH TITLE . FIELDS), in the Library.
Of FIELDS, `library-add's, :opened is when it was last opened; :source is
\"Shelf\" by default."
  (pcase-dolist (`(,path ,title . ,fields) items)
    (let ((id (apply #'library-add path title
                     (cl-loop for (key value) on (append fields '(:source "Shelf")) by #'cddr
                              unless (eq key :opened) nconc (list key value)))))
      (when-let* ((opened (plist-get fields :opened)))
        (sqlite-execute (library--database) "UPDATE items SET opened = ? WHERE id = ?"
                        (list opened id))))))

(defun library-ui-tests--books (n &rest fields)
  "N books, `Book 001' and on, each with FIELDS."
  (cl-loop for i from 1 to n
           collect `(,(format "demo:book-%03d" i) ,(format "Book %03d" i) :type book ,@fields)))

(defun library-ui-tests--settle ()
  "Do what the screens would once keys rest, for two seconds at most.
Idle timers run in no batch session by themselves."
  (let ((until (+ (float-time) 2)))
    (while (progn (sit-for 0.02)
                  (and (< (float-time) until)
                       (cl-loop for buffer in (buffer-list)
                                for timer = (buffer-local-value 'romacs-list-rows--timer buffer)
                                when timer
                                do (when (memq timer timer-idle-list) (timer-event-handler timer))
                                and return t))))))

(defun library-ui-tests--painted ()
  "Show what is typed so far, as the screen does once the key is painted."
  (dolist (timer timer-idle-list)
    (when (eq (timer--function timer) 'romacs-ui-field--tell) (timer-event-handler timer))))

(defun library-ui-tests--keys (&rest keys)
  "Type KEYS, as `kbd' has them, in the selected window; then wait."
  (dolist (key keys)
    (with-current-buffer (window-buffer)
      (condition-case nil (execute-kbd-macro (if (stringp key) (kbd key) key)) (quit nil))))
  (library-ui-tests--settle)
  (set-buffer (window-buffer)))

(defmacro library-ui-tests--with (items &rest body)
  "BODY on the screen, in one window, of a Library that has ITEMS."
  (declare (indent 1) (debug t))
  `(let* ((dir (make-temp-file "library-ui-test-" t))
          (library-database (expand-file-name "library.sqlite" dir))
          (library--connection nil) (library-sources nil) (kill-ring nil)
          (minibuffer-setup-hook
           (cons (lambda () (add-hook 'post-command-hook #'library-ui-tests--painted 90 t))
                 minibuffer-setup-hook))
          (buffers (buffer-list)))
     (unwind-protect
         (with-timeout (30 (ert-fail "The screen hung"))
           (library-ui-tests--add ,items)
           (delete-other-windows)
           (set-frame-size nil 120 44)
           (save-current-buffer
             (library-ui)
             (library-ui-tests--settle)
             ,@body))
       (delete-other-windows)
       (dolist (buffer (buffer-list)) (unless (memq buffer buffers) (kill-buffer buffer)))
       (when (sqlitep (cdr library--connection)) (sqlite-close (cdr library--connection)))
       (delete-directory dir t))))

(defun library-ui-tests--id (path)
  (caar (library--select "SELECT id FROM items WHERE path = ?" path)))

(defun library-ui-tests--tags (path)
  (plist-get (library-item path) :tags))

(defun library-ui-tests--selected ()
  "The title of the selected item, as its copied link has it."
  (library-ui-tests--keys "c")
  (with-temp-buffer (org-mode) (yank) (goto-char (point-min)) (and (looking-at org-link-bracket-re) (match-string 2))))

(defun library-ui-tests--result-count ()
  "What the screen says of how many results there are, as (N . MORE)."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "\\([0-9,]+\\)\\(\\+\\)? results?" nil t)
      (cons (string-to-number (string-replace "," "" (match-string 1))) (and (match-string 2) t)))))

(defun library-ui-tests--stop (text)
  "Move from one stop of Home to the next until TEXT is at point."
  (library-ui-tests--keys "M-<")
  (cl-loop repeat 200
           until (save-excursion (skip-chars-forward " ")
                                 (looking-at-p (concat "\\(?:[^[:alnum:]\n]* \\)?"
                                                       (regexp-quote text))))
           do (execute-kbd-macro (kbd "TAB"))
           finally (library-ui-tests--settle)))

(defun library-ui-tests--boxes ()
  "The windows that Home's selection is drawn in, one for each time it is."
  (cl-loop for overlay in (overlays-in (point-min) (1+ (point-max)))
           for box = (overlay-get overlay 'romacs-block)
           unless (or (null box) (eq (car-safe (plist-get (cdr-safe box) :id)) 'library-row))
           collect (overlay-get overlay 'window)))

;;;; Across a restart

(defun library-ui-tests--restart (&optional saved)
  "Save the screen, or have SAVED be what was, kill it, and return it restored
and unseen."
  (let ((name (buffer-name)) (saved (or saved (read (prin1-to-string (funcall desktop-save-buffer nil)))))
        (desktop-buffer-major-mode major-mode))
    (switch-to-buffer "*scratch*")
    (kill-buffer name)
    (funcall (alist-get desktop-buffer-major-mode desktop-buffer-mode-handlers) nil name saved)))

(defun library-ui-tests--show (screen)
  "Show SCREEN in the selected window, as redisplay notices it."
  (switch-to-buffer screen)
  (romacs--run-window-change-functions)
  (library-ui-tests--settle))

(ert-deftest library-ui-restart-comes-back-to-the-item-once-shown ()
  (library-ui-tests--with (append '(("demo:last" "Yarrow" :type film :opened 300.0)
                                    ("demo:zinc" "Zinc" :type film :opened 200.0))
                                  (library-ui-tests--books 99))
    (library-ui-tests--keys "<right>")
    (rename-buffer "*Shelf*")
    (let ((home (library-ui-tests--restart)) (reads 0))
      (library-ui "type:book")
      (library-ui-tests--keys "C-u 6 0 n")
      (should (equal (library-ui-tests--selected) "Book 061"))
      (let* ((search (library-ui-tests--restart)) (count (lambda (&rest _) (cl-incf reads))))
        (advice-add 'library--database :before count)
        (unwind-protect
            (dolist (screen (list home search))
              (with-current-buffer screen
                (library-ui--header)
                (run-hooks 'library-refresh-hook)
                (funcall romacs-list-redraw-function)
                (library-ui-refresh)
                (should (equal (car (funcall desktop-save-buffer nil)) (and (eq screen search) "type:book")))))
          (advice-remove 'library--database count))
        (should (= reads 0))
        (library-ui-tests--show home)
        (should (equal (library-ui-tests--selected) "Zinc"))
        ;; At once, however many rows are before it: they are not all drawn.
        (switch-to-buffer search)
        (romacs--run-window-change-functions)
        (should (equal (plist-get (library-ui-results-item) :title) "Book 061"))
        (library-ui-tests--settle)
        (should (equal (library-ui-tests--selected) "Book 061"))
        (should (equal (library-ui-tests--result-count) '(99)))
        ;; It is there still, but the search does not find it.
        (setq search (library-ui-tests--restart))
        (sqlite-execute (library--database) "UPDATE items SET type = 'film' WHERE path = 'demo:book-061'")
        (switch-to-buffer search)
        (romacs--run-window-change-functions)
        ;; At once: a key, or more rows, take point to the first from off any.
        (should (equal (plist-get (library-ui-results-item) :title) "Book 001"))
        ;; What is no id is none.
        (library-ui-tests--show (library-ui-tests--restart '("type:book" "bogus")))
        (should (equal (library-ui-tests--selected) "Book 001"))))))

;; Defect: of the windows that a restart brings back, one alone is on the card.
(ert-deftest library-ui-restart-has-the-item-in-each-window ()
  (library-ui-tests--with '(("demo:last" "Yarrow" :type film :opened 300.0) ("demo:zinc" "Zinc" :type film :opened 200.0))
    (library-ui-tests--keys "<right>")
    (let* ((name (romacs-page-selected-name)) (home (library-ui-tests--restart)) (other (split-window-right)))
      (set-window-buffer other home)
      (library-ui-tests--show home)
      (should (eq (caadr name) 'card))
      (should (equal (romacs-page-selected-name) name))
      (should (equal (romacs-page-selected-name other) name)))))

(ert-deftest library-ui-restart-keeps-the-last-settled-search ()
  "What was typed at the restart is not, and a quit as it is read loses nothing."
  (library-ui-tests--with (library-ui-tests--books 9 :tags '("tide"))
    (library-ui-tests--keys "/ tag:tide RET" "n n")
    (let ((settled (funcall desktop-save-buffer nil)) (screen (current-buffer)) (typing nil)
          (enable-recursive-minibuffers t))
      (minibuffer-with-setup-hook
          (lambda () (add-hook 'post-command-hook
                               (lambda () (push (with-current-buffer screen (funcall desktop-save-buffer nil)) typing))
                               95 t))
        ;; Another search of the same screen from within one is not the end of that.
        (library-ui-tests--keys "/ x C-x o / RET C-x o y C-g" "/ C-a C-k type:film RET"))
      (should (equal (delete-dups typing) (list settled)))
      (should (equal (funcall desktop-save-buffer nil) '("type:film")))
      (library-ui-tests--keys "/ C-a C-k tag:tide RET" "n n")
      (setq screen (library-ui-tests--restart))
      (cl-letf (((symbol-function 'library-rows) (lambda (_) (signal 'quit nil))))
        (switch-to-buffer screen)
        (condition-case nil (romacs--run-window-change-functions) (quit nil))
        (library-ui-tests--settle))
      (should (equal (funcall desktop-save-buffer nil) settled))
      ;; Searching, or its command, reads it again.
      (library-ui-tests--keys "/ RET")
      (should (equal (library-ui-tests--selected) "Book 003"))
      (setq screen (library-ui-tests--restart))
      (library-ui)
      (library-ui-tests--settle)
      (should (eq (current-buffer) screen))
      (should (equal (library-ui-tests--selected) "Book 003"))
      ;; Where it could not be read, it is kept until something else is drawn.
      (setq screen (library-ui-tests--restart))
      (let* ((down t) (database (symbol-function 'library--database)))
        (cl-letf (((symbol-function 'library--database) (lambda ()
                                                               (when down
                                                                 (when (eq down 'once) (setq down nil))
                                                                 (error "No database"))
                                                               (funcall database))))
          (library-ui-tests--show screen)
          (dolist (keys '("/ C-g" "/ C-a C-k type:film RET" "^"))
            (ignore-errors (library-ui-tests--keys keys))
            (ert-info (keys) (should (equal (funcall desktop-save-buffer nil) settled))))
          ;; It was locked a moment: the search opens, over what is not read.
          (setq screen (library-ui-tests--restart (cons "type:" (cdr settled))))
          (library-ui-tests--show screen)
          (setq down 'once)
          (library-ui-tests--keys "/ C-a C-k x C-g")
          (should (equal (library-ui-tests--selected) "Book 003"))
          (should (string-search "type: ignored" (buffer-string)))
          ;; An item marked elsewhere once it can be read, while there are no rows
          ;; of what is typed.
          (library-ui "tag:tide")
          (rename-buffer "*Shelf*")
          (split-window-below)
          (library-ui)
          (setq down t screen (library-ui-tests--restart (cons "book" (cdr settled))))
          (library-ui-tests--show screen)
          (minibuffer-with-setup-hook
              (lambda () (add-hook 'post-command-hook (lambda () (when (equal (minibuffer-contents) "x") (setq down nil))) 95 t))
            (library-ui-tests--keys "/ C-a C-k x C-x o C-x o d C-x o C-g"))
          (delete-other-windows)
          (should (equal (library-ui-tests--selected) "Book 003"))
          (library-ui-tests--keys "/ C-a C-k tag:tide RET" "n n")
          (setq down t screen (library-ui-tests--restart))
          (library-ui-tests--show screen)
          (setq down 'once)
          (library-ui-tests--keys "/ C-a C-k type:film RET")
          (should (equal (funcall desktop-save-buffer nil) '("type:film")))
          (library-ui-tests--keys "/ C-a C-k tag:tide RET" "n n")))
      ;; What is chosen since is what is kept, and shown.
      (setq screen (library-ui-tests--restart))
      (library-ui "type:film")
      (library-ui-tests--show screen)
      (should (equal (funcall desktop-save-buffer nil) '("type:film"))))))

;;;; What a command acts on

(ert-deftest library-ui-tag-is-the-selected-items ()
  "Also when a scan ends, and draws the screen again, while it asks."
  (library-ui-tests--with '(("demo:one" "First" :type book :tags ("topic") :opened 300.0)
                            ("demo:two" "Second" :type book :tags ("topic") :opened 200.0))
    (library-ui-tests--keys "TAB")
    (should (equal (library-ui-tests--selected) "Second"))
    (let ((minibuffer-setup-hook (cons (lambda ()
                                         (run-hooks 'library-refresh-hook))
                                       minibuffer-setup-hook)))
      (library-ui-tests--keys "t RET topic RET"))
    (should (equal (library-ui-tests--tags "demo:one") '("topic")))
    (should-not (library-ui-tests--tags "demo:two"))
    (should (equal (library-ui-tests--selected) "Second"))))

(ert-deftest library-ui-done-leaves-a-search-for-what-is-not ()
  "Its row goes, the count goes with it, and the next is selected."
  (library-ui-tests--with (library-ui-tests--books 6)
    (library-ui-tests--keys "/ is:new RET" "n n")
    (should (equal (library-ui-tests--result-count) '(6)))
    (should (equal (library-ui-tests--selected) "Book 003"))
    (library-ui-tests--keys "d")
    (should (plist-get (library-item "demo:book-003") :done))
    (should-not (string-search "Book 003" (buffer-string)))
    (should (equal (library-ui-tests--result-count) '(5)))
    (should (equal (library-ui-tests--selected) "Book 004"))
    ;; Where it has room for the place an item was left, its row says so.
    (cl-flet ((row (path) (library-ui-results-line (library-item path)
                                                   (library-ui-results--layout nil 100))))
      (should (string-search (library-ui--icon 'library-done) (row "demo:book-003")))
      (should-not (string-search (library-ui--icon 'library-done) (row "demo:book-004"))))))

(ert-deftest library-ui-one-item-changed-is-one-row-drawn ()
  (library-ui-tests--with (library-ui-tests--books 99)
    (library-ui-tests--keys "/ type:book RET" "n n n")
    (let* ((drawn 0) (count (lambda (&rest _) (cl-incf drawn))))
      (advice-add 'library-place-text :before count)
      (unwind-protect (library-ui-tests--keys "t fresh RET")
        (advice-remove 'library-place-text count))
      (should (< drawn 5)))
    (should (equal (library-ui-tests--tags "demo:book-004") '("fresh")))
    (should (string-match-p "Book 004.*fresh" (buffer-string)))
    (should (equal (library-ui-tests--selected) "Book 004"))
    (should (equal (library-ui-tests--result-count) '(99)))
    ;; With one of its own there is one to take off.
    (library-ui-tests--keys "t RET fresh RET")
    (should-not (library-ui-tests--tags "demo:book-004"))))

(ert-deftest library-ui-acts-on-nothing-while-a-search-looks ()
  "The rows of the search before are no longer what a key means."
  (library-ui-tests--with (library-ui-tests--books 60)
    (library-ui-tests--keys "/ book RET" "n n")
    ;; As among many items: a few are looked at, and the rest in turns.
    (let ((library--few 0) (library--stretch 3) (library--budget 0))
      (dolist (key '("d" "c" "n"))
        (library-ui-tests--keys "/ C-a C-k b o o k RET")
        (condition-case err (execute-kbd-macro (kbd (concat "/ SPC 0 5 5 RET " key)))
          (user-error (should (string-search "Still searching" (cadr err)))))
        (should-not (string-search "library:" (or (car kill-ring) "")))
        (should-not (cl-loop for i from 1 to 60
                             thereis (plist-get (library-item (format "demo:book-%03d" i)) :done)))
        ;; Once the rows are dim the count's place says why, until it is known.
        (with-current-buffer (window-buffer)
          (should-not (string-search "searching…" (buffer-string)))
          (timer-event-handler romacs-list-rows--waiting)
          (should (string-search "searching…" (buffer-string)))))
      (library-ui-tests--settle)
      (set-buffer (window-buffer))
      (should (equal (library-ui-tests--selected) "Book 055"))
      (should (equal (library-ui-tests--result-count) '(1))))))

;;;; The first item

(ert-deftest library-ui-first-item-is-added-by-hand ()
  "Of no source, and of no type; the empty screen's keys are those bound."
  (let ((key (key-description (where-is-internal 'library-ui-add library-ui-mode-map t))))
    (library-ui-tests--with nil
      (should (string-search "Your library is empty" (buffer-string)))
      (unwind-protect
          (progn
            (keymap-set library-ui-mode-map "A" #'library-ui-add)
            (keymap-set library-ui-mode-map key nil)
            (with-current-buffer (window-buffer) (run-hooks 'library-refresh-hook))
            (should (string-match-p "press A to add" (buffer-string)))
            (library-ui-tests--keys "A demo:single RET Solo RET RET"))
        (keymap-set library-ui-mode-map key #'library-ui-add)
        (keymap-set library-ui-mode-map "A" nil))
      (should-not (string-search "Your library is empty" (buffer-string)))
      (library-ui-tests--keys "/ solo RET")
      (should (equal (library-ui-tests--selected) "Solo"))
      (library-ui-tests--keys "DEL" "a demo:other RET Pair RET book RET")
      (should (string-search "Books 1" (buffer-string))))))

(ert-deftest library-ui-first-open-looks-at-the-sources ()
  "By itself once in a session, though they have nothing, and never in batch."
  (library-ui-tests--with nil
    (let* ((library-sources `(("Shelf" :type book :folder ,dir))) (library-ui--looked nil)
           (library--scan nil)
           (open (lambda (batch) (let ((noninteractive batch)) (library-ui)) library--scan)))
      (should-not (funcall open t))
      (should (funcall open nil))
      (should (string-search "Looking at your folders" (buffer-string)))
      (should-not (string-search "refresh" (library-ui--header)))
      (while library--scan (isolate-poll) (accept-process-output nil 0.01))
      (should (string-search "Your library is empty" (buffer-string)))
      (should-not (funcall open nil)))))

(ert-deftest library-ui-manuals-are-there-before-any-item ()
  "While the first scan runs too; what it finds then shows from the start."
  (library-ui-tests--with nil
    (dolist (library--scan '(nil t))
      (library-ui)
      (library-ui-tests--stop "Media")
      (should (equal (romacs-page-selected-name) '(manuals (manual . "Media")))))
    (library-ui-tests--keys "RET")
    (should-not (derived-mode-p 'library-ui-mode))
    (library-ui)
    (library-ui-tests--add (library-ui-tests--books 2))
    (run-hooks 'library-refresh-hook)
    (should (= (window-start) (point-min)))
    (should (equal (romacs-page-selected-name) '(types (type))))))

;;;; Results

(ert-deftest library-ui-results-are-the-items-under-one-search-line ()
  "From the last to the first, and from a refresh deep in them."
  (library-ui-tests--with (library-ui-tests--books 300)
    (library-ui-tests--keys "/ book RET")
    (cl-flet ((check (at)
                (should (= 1 (how-many "[0-9]\\+? results" (point-min) (point-max))))
                (should (equal (library-ui-tests--selected) (format "Book %03d" at)))
                (should (equal (cl-loop for row in (romacs-list-shown-rows)
                                        collect (plist-get row :id))
                               (cl-loop for i from 1 to 300
                                        collect (library-ui-tests--id (format "demo:book-%03d" i)))))
                (should (equal (library-ui-tests--result-count) '(300)))))
      (library-ui-tests--keys "C-u 199 n")
      (check 200)
      (run-hooks 'library-refresh-hook)
      ;; At once, not only once the rest is there again.
      (should (= 1 (how-many "[0-9]\\+? results" (point-min) (point-max))))
      (library-ui-tests--settle)
      (check 200)
      (library-ui-tests--keys "M->")
      (check 300)
      (library-ui-tests--keys "M-<")
      (check 1)
      (should (= (window-start) (point-min))))))

(ert-deftest library-ui-a-search-that-ends-late-tells-of-its-item ()
  "The count and the preview, without another key."
  (library-ui-tests--with (library-ui-tests--books 60)
    (let ((library--few 0) (library--stretch 3) (library--budget 0))
      (library-ui-tests--keys "/ book SPC 001 RET")
      (should (equal (library-ui-tests--result-count) '(1)))
      (should (string-search "· Shelf" (buffer-string))))))

(ert-deftest library-ui-a-search-line-is-made-when-it-changes ()
  "Not for each row of a search whose count is known."
  (library-ui-tests--with (library-ui-tests--books 300)
    (let* ((made 0) (count (lambda (&rest _) (cl-incf made))))
      (advice-add 'library-ui-search-head :before count)
      (unwind-protect
          (progn (library-ui "type:book") (library-ui-tests--settle))
        (advice-remove 'library-ui-search-head count))
      (should (equal (library-ui-tests--result-count) '(300)))
      (should (< made 3)))))

(ert-deftest library-ui-what-was-searched-for-shows-in-a-long-title ()
  "Its middle is cut then, and not its end."
  (library-ui-tests--with
      `(("demo:long" ,(concat "Notes of the northern shore " (make-string 120 ?w) " with zephyr charts")
         :type book))
    (library-ui-tests--keys "/ zephyr RET")
    (goto-char (point-min))
    (should (re-search-forward "^.*Notes of .*zephyr" nil t))
    (should (<= (string-width (buffer-substring (pos-bol) (pos-eol))) (window-body-width)))))

;; A window with a display property in its text is laid out whole for each key,
;; at several times the cost of one without: who types feels one here.  The
;; preview has two, its bar and its rule, and shows under a few rows only.
(ert-deftest library-ui-results-show-the-short-tags-first ()
  "Each group as the item has it; a long one alone is cut, and the rest counted."
  (let ((long "charts-and-sailing-directions-for-coastal-waters"))
    (dolist (case `(((,long "tides" "fieldwork" "reefs")
                     . "[0-9 ] tides +fieldwork +reefs +\\+1 *\\'")
                    (("tides" ,long "reefs") . "[0-9 ] tides +reefs +\\+1 *\\'")
                    ((,long "archives-of-lighthouse-keepers") . "charts-and-[a-z-]*… +\\+1 *\\'")
                    ((,long) . "charts-and-[a-z-]*… *\\'")))
      (let ((line (library-ui-results-line (list :title "Harbours" :tags (car case))
                                           (library-ui-results--layout nil 100))))
        (should (string-match-p (cdr case) line))
        (should (<= (string-width line) 100))))))

(ert-deftest library-ui-results-are-plain-text ()
  "Without a display property, and with titles that all end at one column."
  (let ((library-ui-preview nil))
    (library-ui-tests--with
        (cl-loop for i from 1 to 4
                 collect `(,(format "demo:%d" i) ,(concat "Ways of wood " (make-string 200 ?w))
                           :type book :tags ("joinery") ,@(and (> i 2) '(:year 1990))
                           ,@(and (= i 4) '(:opened 100.0 :place (page 5 pages 9)))))
      (library-ui-tests--keys "/ wood RET")
      (dolist (width '(nil 44))
        (when width (split-window-right width) (library-ui-tests--keys "g"))
        (goto-char (point-min))
        (let ((ends (cl-loop while (re-search-forward "w…" nil t) collect (current-column))))
          (should (= 4 (length ends)))
          (should (= 1 (length (seq-uniq ends)))))
        (should-not (text-property-not-all (point-min) (point-max) 'display nil))))))

;; Defect: the count is in the middle of the wider of two windows, or still there
;; once they are not as wide; or every paint pays for what only those need.
(ert-deftest library-ui-count-is-at-the-right-of-each-window ()
  (library-ui-tests--with (library-ui-tests--books 4)
    (library-ui-tests--keys "/ book RET")
    (cl-flet ((before-count () (goto-char (point-min))
                            (get-text-property (- (search-forward "4 results") 10) 'display)))
      (should-not (before-count))
      (cl-letf (((symbol-function 'library-ui-uneven-p) #'always)) (library-ui--resized (selected-window)))
      (should (equal (before-count) '(space :align-to (- right (9 . 1) (1 . 1) (0)))))
      (library-ui--resized (selected-window))
      (should-not (before-count)))))

(ert-deftest library-ui-count-of-a-part-says-there-are-more ()
  (let ((library-ui-filter-limit 100))
    (library-ui-tests--with (library-ui-tests--books 300)
      (library-ui-tests--keys "/ book RET")
      (should (equal (library-ui-tests--result-count) '(100 . t))))))

;; Defect: past the most results that show, a jump counts items not found, or
;; every row on its way, which takes seconds in a large Library.
(ert-deftest library-ui-a-jump-past-the-results-that-show-is-to-that-one ()
  (let ((library-ui-filter-limit 50))
    (library-ui-tests--with (append (library-ui-tests--books 1200) (cl-loop for i below 200 collect (list (format "demo:a%d" i) (format "Atlas %03d" i))))
      (library-ui-tests--keys "/ book RET")
      (let ((lines 0) (line (symbol-function 'library-ui-results-line)))
        (cl-letf (((symbol-function 'library-ui-results-line) (lambda (&rest args) (cl-incf lines) (apply line args))))
          (let ((titles (sort (mapcar #'cadr (library-ui-tests--books 1200)) #'string<)))
            (dolist (n '(1000 9999 20))
              (romacs-list-rows-goto n)
              (should (string-search (concat (nth (1- (min n 1200)) titles) " ") (concat (buffer-substring-no-properties (pos-bol) (pos-eol)) " "))))))
        (should (< lines 400))))))

;;;; Places

(ert-deftest library-ui-quitting-a-search-goes-back ()
  "To the item and the place in each window; from Home too."
  (library-ui-tests--with (library-ui-tests--books 90 :opened 100.0)
    (library-ui-tests--keys "/ type:book RET" "C-u 40 n")
    (let* ((one (selected-window)) (two (split-window-below))
           (selected (library-ui-tests--selected)))
      (with-selected-window two
        (library-ui-tests--keys "C-u 9 n")
        (recenter 4))
      (recenter 2)
      (let ((places (mapcar (lambda (window)
                              (list (window-point window)
                                    (window-start window))) (list one two))))
        (select-window one)
        (library-ui-tests--keys "/ SPC 0 4 C-g")
        (should (equal places
                       (mapcar (lambda (window)
                                 (list (window-point window)
                                       (window-start window)))
                               (list one two))))
        (should (equal selected (library-ui-tests--selected))))
      (delete-window two))
    (library-ui-tests--keys "DEL" "<right>")
    (let ((selected (library-ui-tests--selected)))
      (library-ui-tests--keys "/ b o o C-g")
      (should (string-search "Continue" (buffer-string)))
      (should (equal selected (library-ui-tests--selected)))
      ;; A window that goes while the query is asked for takes its place with it.
      (let ((gone (split-window-below)))
        (minibuffer-with-setup-hook (lambda () (delete-window gone))
          (library-ui-tests--keys "/ b o o C-g")))
      (should (equal selected (library-ui-tests--selected))))))

;; Defect: the field that is typed in is out of sight, or once it was brought
;; into view the place the window was at is lost.
(ert-deftest library-ui-a-search-from-far-down-goes-back ()
  "Its line is in view while it is typed; quit, or left as it was, it was not."
  (library-ui-tests--with (library-ui-tests--books 90)
    (library-ui-tests--keys "/ type:book RET" "C-u 60 n")
    (let ((one (selected-window)) (two (split-window-below)) (seen nil))
      (select-window two)
      (library-ui-tests--keys "C-u 9 p")
      (dolist (window (list one two)) (with-selected-window window (recenter 2)))
      (cl-flet ((places () (mapcar (lambda (window) (list (window-start window) (window-point window))) (list one two))))
        (let ((before (places)))
          (dolist (end '("C-g" "RET"))
            (minibuffer-with-setup-hook (lambda () (setq seen (places)))
              (library-ui-tests--keys (concat "/ " end)))
            (should (equal (nth 0 seen) (nth 0 before)))
            (should (= (car (nth 1 seen)) 1))
            (should (equal (places) before))))))))

;; Defect: every row before those there is text of is read first, and C-g then
;; leaves the screen where that got to.
(ert-deftest library-ui-a-search-from-far-down-reads-one-page ()
  (library-ui-tests--with (library-ui-tests--books 400)
    (library-ui-tests--keys "/ type:book RET" "C-u 350 n")
    (library-ui--redraw)
    (let ((mark (mark t)) (seen nil) (before nil)
          (places (lambda () (mapcar (lambda (at) (goto-char at) (buffer-substring (pos-bol) (pos-eol)))
                                     (list (window-start) (window-point))))))
      (should (< (car (romacs-list-rows-held)) 200))
      (minibuffer-with-setup-hook
          (lambda () (with-current-buffer "*Library*" (setq seen (list (car (romacs-list-rows-held)) (mark t) (string-search "Book 001" (buffer-string))))))
        (execute-kbd-macro (kbd "/ RET")))
      (should (< (nth 0 seen) 200))
      (should (equal (nth 1 seen) mark))
      (should (nth 2 seen))
      (setq before (funcall places))
      (cl-letf (((symbol-function 'romacs-list-rows-show-first) (lambda () (goto-char (point-min)) (signal 'quit nil))))
        (library-ui-tests--keys "/"))
      (should (equal (funcall places) before)))))

(ert-deftest library-ui-a-search-that-was-quit-stays-so ()
  "Also when its last key was not painted yet, and so not looked for."
  (library-ui-tests--with (library-ui-tests--books 4)
    (let ((home (buffer-string)) (minibuffer-setup-hook nil))
      (library-ui-tests--keys "/ b o o C-g")
      (library-ui-tests--painted)
      (should (equal home (buffer-string)))
      (library-ui-tests--keys "/ b o o RET")
      (should (equal (library-ui-tests--result-count) '(4))))))

(ert-deftest library-ui-quitting-a-search-shows-what-came-meanwhile ()
  "On Home; and a screen that is no more is let be."
  (library-ui-tests--with (library-ui-tests--books 4)
    (minibuffer-with-setup-hook
        (lambda ()
          (library-ui-tests--add '(("demo:film" "Some Film" :type film)))
          (run-hooks 'library-refresh-hook))
      (library-ui-tests--keys "/ b o o C-g"))
    (should (string-search "All 5" (buffer-string)))
    (should (string-search "Films 1" (buffer-string)))
    (dolist (keys '("/ b o o C-g" "/ b o o RET"))
      (library-ui)
      (minibuffer-with-setup-hook (lambda () (kill-buffer "*Library*"))
        (library-ui-tests--keys keys))
      (should-not (get-buffer "*Library*")))))

(ert-deftest library-ui-a-search-suggests-from-what-came-meanwhile ()
  "Without another key: a scan may end while one is typed."
  (library-ui-tests--with (library-ui-tests--books 3)
    (let ((shown nil))
      (cl-letf (((symbol-function 'romacs-complete-refresh)
                 (lambda (minibuffer)
                   (with-current-buffer minibuffer
                     (push (nth 1 (assoc "book" (nth 2 (library-ui-search--ask (minibuffer-contents-no-properties) 6)))) shown)))))
        (minibuffer-with-setup-hook
            (lambda ()
              (local-set-key (kbd "<f5>")
                             (lambda () (interactive)
                               (library-ui-tests--add '(("demo:late" "Late Book" :type book)))
                               (run-hooks 'library-refresh-hook))))
          (library-ui-tests--keys "/ type:b <f5> C-g")))
      (should (equal shown '(4))))))

(ert-deftest library-ui-selection-follows-an-item-that-moved ()
  "To another path and another title, and so another place in the list."
  (library-ui-tests--with '(("demo:a" "Alder" :type book) ("demo:b" "Birch" :type book)
                            ("demo:c" "Cedar" :type book))
    (library-ui-tests--keys "/ type:book RET" "n")
    (let ((id (library-ui-tests--id "demo:b")))
      (library-add "demo:z" "Willow" :type 'book :source "Shelf")
      (sqlite-execute (library--database) "DELETE FROM items WHERE id = ?" (list id))
      (sqlite-execute (library--database) "UPDATE items SET id = ? WHERE path = 'demo:z'" (list id))
      (run-hooks 'library-refresh-hook)
      (library-ui-tests--settle)
      (should (equal (library-ui-tests--selected) "Willow"))
      (library-ui-tests--keys "d")
      (should (plist-get (library-item id) :done)))))

(ert-deftest library-ui-refresh-keeps-every-screen-at-its-item ()
  "Whatever their buffers are called, and the item where it is now."
  (library-ui-tests--with '(("demo:one" "First" :type book :opened 300.0)
                            ("demo:two" "Second" :type book :opened 200.0))
    (library-ui-tests--keys "<right>")
    (rename-buffer "*Shelf*")
    (split-window-below)
    (other-window 1)
    (library-ui "type:book")
    (library-ui-tests--settle)
    (should (equal (buffer-name) "*Library*"))
    (library-ui-tests--add '(("demo:new" "Newest" :type book :opened 400.0)))
    (run-hooks 'library-refresh-hook)
    (library-ui-tests--settle)
    (should (string-search "Newest" (buffer-string)))
    (should (equal (library-ui-tests--result-count) '(3)))
    (other-window 1)
    (set-buffer (window-buffer))
    (should (string-search "Newest" (buffer-string)))
    (should (equal (library-ui-tests--selected) "Second"))))

(defun library-ui-tests--boxed-p (window)
  "Whether WINDOW alone shows its own selection at its point."
  (with-current-buffer (window-buffer window)
    (cl-some (lambda (overlay)
               (and (overlay-get overlay 'romacs-block) (eq (overlay-get overlay 'window) window)))
             (overlays-at (window-point window)))))

(ert-deftest library-ui-each-window-shows-what-it-has-selected ()
  (library-ui-tests--with (library-ui-tests--books 9 :opened 100.0 :tags '("topic"))
    (dolist (keys '(("<right>") ("/ type:book RET" "n n n")))
      (delete-other-windows)
      (let ((one (selected-window)) (two (split-window-below)))
        (apply #'library-ui-tests--keys keys)
        (let ((selected (library-ui-tests--selected)))
          (select-window two)
          (library-ui-tests--keys "<down> <down>")
          (should-not (equal selected (library-ui-tests--selected)))
          (should (library-ui-tests--boxed-p one))
          (should (library-ui-tests--boxed-p two))
          (select-window one)
          (set-buffer (window-buffer))
          (should (equal selected (library-ui-tests--selected))))))))

;;;; The search line

(ert-deftest library-ui-completes-a-value-among-others ()
  "What comes after it stays, and the core is asked once for each input."
  (library-ui-tests--with '(("demo:one" "One" :type book) ("demo:two" "Two" :type film)
                            ("demo:three" "Three" :type course))
    (let* ((asked nil) (note (lambda (text at) (push (cons text at) asked))))
      (advice-add 'library-query-complete :before note)
      (unwind-protect (library-ui-tests--keys "/ type:b,film C-b C-b C-b C-b C-b TAB RET")
        (advice-remove 'library-query-complete note))
      (should (string-search "type:book,film" (buffer-string)))
      (should (equal (library-ui-tests--result-count) '(2)))
      (should asked)
      ;; One after another the same is one input asked for twice.
      (should-not (cl-loop for (one two) on asked thereis (equal one two))))))

;; Defect: a search opened again lists what it already says, or, as other styles
;; are asked where its own has nothing, what completes the word after it.
(ert-deftest library-ui-a-known-value-is-offered-nothing ()
  (library-ui-tests--with '(("demo:one" "One" :type book) ("demo:two" "Two" :type audiobook))
    (let ((completion-styles '(fzf basic)) (seen nil))
      (cl-flet ((offered (text at)
                  (let ((all (completion-all-completions text #'library-ui-search--table nil at '(metadata (category . library-query)))))
                    (when (consp all) (setcdr (last all) nil) (mapcar #'substring-no-properties all)))))
        (minibuffer-with-setup-hook
            (:append (lambda ()
                       (setq seen (list (sort (offered "type:boo" 8)) (offered "type:book" 7)
                                        (offered "type:book" 9) (offered "type:Book y" 9)))))
          (library-ui-tests--keys "/ C-g"))
        (should (equal seen '(("audiobook" "book") nil nil nil)))))))

(defun library-ui-tests--input ()
  "The input as it shows, with the strings drawn round it, and what of it the
cursor is on."
  (let ((shown "") (cursor nil))
    (cl-loop for at from (minibuffer-prompt-end) to (point-max)
             for strings = (append (mapcar (lambda (o) (and (= (overlay-end o) at) (overlay-get o 'after-string))) (overlays-in (1- at) at))
                                   (mapcar (lambda (o) (and (= (overlay-start o) at) (overlay-get o 'before-string))) (overlays-in at (1+ at))))
             do (dolist (string (delq nil strings))
                  (when (and (= at (point)) (not cursor) (get-text-property 0 'cursor string)) (setq cursor (length shown)))
                  (setq shown (concat shown string)))
             (when (and (= at (point)) (not cursor)) (setq cursor (length shown)))
             (setq shown (concat shown (buffer-substring-no-properties at (min (point-max) (1+ at))))))
    (list (substring-no-properties shown) cursor)))

;; Defect: the words move as the field is opened, or the count, which a minibuffer
;; without a display property of its own has beside them; or the cursor is beside
;; the blank that ends a box, and not the letter that was typed; or the example of
;; an empty one reads as typed.
(ert-deftest library-ui-a-search-is-drawn-in-its-input-as-at-rest ()
  (library-ui-tests--with '(("demo:one" "Some One" :type book :tags ("topic")))
    (let ((seen nil) (hint nil) (margin nil))
      (minibuffer-with-setup-hook
          (lambda ()
            (setq hint (overlay-get (car romacs-ui-field--overlays) 'after-string))
            (should (text-property-not-all (point-min) (point) 'display nil))
            (push (library-ui-tests--input) seen)
            (local-set-key [f5] (lambda () (interactive) (push (library-ui-tests--input) seen)
                                  (pcase (get-text-property 1 'display (overlay-get romacs-ui-field--note 'after-string))
                                    (`(space :align-to (- right ,_ ,_ (,columns))) (setq margin columns))))))
        (library-ui-tests--keys "/ some SPC type:book SPC tag:topic <f5> C-a M-f <f5> C-f <f5> M-f M-f <f5> RET"))
      (pcase-let ((`(,after ,start ,before ,end (,empty 0)) seen) (line " some  type:book   tag:topic  · 1 result"))
        (should (string-match-p " some  type:book   tag:topic  +1 result\n" (buffer-string)))
        ;; A column is after the note, for the cursor.
        (goto-char (point-min))
        (should (= (- (pos-eol) (pos-bol)) (- (window-body-width (minibuffer-window)) 1 margin)))
        (should-not (text-property-not-all 0 (length hint) 'face 'library-ui-muted hint))
        (should (equal (list end before start after)
                       (list (list (substring line 1) 27) (list (substring line 1) 4) (list (substring line 1) 6) (list (substring line 1) 15))))
        (should (equal empty "type:book tag:topic …"))))))

;; Defect: the count is an old one, if only until the search is done, or over what
;; is typed, or has that or a message after it wrap, or does not come back after one.
(ert-deftest library-ui-a-search-says-how-many-as-it-is-typed ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (let ((seen nil) (told nil) (before nil) (after nil))
      (minibuffer-with-setup-hook
          (lambda ()
            ;; What is painted before the search looks.
            (add-hook 'post-command-hook (lambda () (push (car (library-ui-tests--input)) before)) 80 t)
            (local-set-key [f7] (lambda () (interactive) (minibuffer--delete-message-overlay)
                                  (dolist (timer timer-list)
                                    (when (eq (timer--function timer) 'romacs-ui-field--draw-note-in) (timer-event-handler timer)))
                                  (setq after (car (library-ui-tests--input)))))
            (local-set-key [f5] (lambda () (interactive) (library-ui-tests--painted)
                                  (push (car (library-ui-tests--input)) seen)))
            (local-set-key [f6] (lambda () (interactive) (minibuffer-message "Told")
                                  (add-hook 'post-command-hook (lambda () (push (car (library-ui-tests--input)) told)) 90 t))))
        (library-ui-tests--keys
         (concat "/ type:book <f5> C-a C-k <f5> type:book <f5> <f6> <f7> C-b C-f SPC 002 <f5> x <f5> "
                 (mapconcat #'char-to-string (make-string 130 ?z) " ") " <f5> C-g")))
      (pcase-let ((`(,long ,none ,one ,all ,empty . ,_) seen))
        (should-not (string-search "result" empty))
        (should (string-suffix-p " 3 results" all))
        (should (string-suffix-p " 1 result" one))
        (should (string-suffix-p " no results" none))
        (should (string-suffix-p " 3 results" after))
        ;; The input emptied: the example alone.
        (should (seq-some (lambda (line) (string-match-p "\\`type:book[^ ]* .*…\\'" line)) before))
        (dolist (line before)
          (should (or (not (string-search " result" line))
                      (string-match-p (rx bos (or (seq "type:book " (+ " ") "· 3 results") (seq "type:book  002 " (* " ") "· 1 result")
                                                  (seq "type:book  002x " (* " ") "· no results")) eos)
                                      line))))
        (should (string-suffix-p "z" long))
        (should (string-search " [Told]" (car (last told))))
        (should-not (string-search "result" (car (last told))))
        (should (string-suffix-p " 3 results" (car (last told 2))))))))

;; Defect: a prompt from a search opens over the Library's field too, and so does
;; every prompt after it, or the header has the search's keys for it.
(ert-deftest library-ui-a-prompt-from-a-search-has-a-place-of-its-own ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (let* ((enable-recursive-minibuffers t) (places nil) (window (selected-window))
           (note (lambda ()
                   (push (functionp (bound-and-true-p romacs-complete-position)) places)
                   (push (and (with-selected-window window (string-search " keep" (library-ui--header))) t) places)))
           (minibuffer-setup-hook (append minibuffer-setup-hook (list note))))
      (minibuffer-with-setup-hook
          (:append (lambda ()
                     (setq places nil)
                     (funcall note)
                     (local-set-key [f5] (lambda () (interactive) (read-string "Another: ") (funcall note)))))
        (library-ui-tests--keys "/ <f5> RET RET"))
      (library-ui-tests--keys "M-: 1 RET")
      (should (equal (nreverse places) '(t t nil nil t t nil nil))))))

;; Defect: the row another window has selected is no more, where it is the one the
;; search's own window had.
(ert-deftest library-ui-a-search-leaves-another-window-its-selection ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (library-ui-tests--keys "/ type:book RET")
    (let ((one (selected-window)) (two (split-window-below)) (seen nil))
      (set-window-point two (window-point one))
      (minibuffer-with-setup-hook
          (:append (lambda ()
                     (cl-flet ((shown () (push (mapcar (lambda (window) (and (library-ui-tests--boxed-p window) t)) (list one two)) seen)))
                       (shown)
                       ;; As it is once the other scrolls.
                       (with-current-buffer (window-buffer two)
                         (run-hook-with-args 'window-scroll-functions two (window-start two)))
                       (shown))))
        (library-ui-tests--keys "/ C-g"))
      (should (equal seen '((nil t) (nil t))))
      (should (library-ui-tests--boxed-p one)))))

;; Defect: a search in a second window ends the first one's: its keys, that it is
;; typed in, or what a restart meanwhile saves.
(ert-deftest library-ui-a-search-within-another-leaves-that-one ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (library-ui-tests--keys "/ type:book RET")
    (let* ((enable-recursive-minibuffers t) (screen (current-buffer)) (one (selected-window)) (two (split-window-below))
           (recipe (romacs-desktop-view-current)) (seen nil))
      (cl-flet ((look () (push (with-current-buffer screen
                                 (list (romacs-ui-field-typed-p one) (romacs-ui-field-typed-p two)
                                       (equal (romacs-desktop-view-current) recipe)
                                       (and (with-selected-window one (romacs-ui-field-keys nil)) t)))
                               seen)))
        (minibuffer-with-setup-hook
            (:append (lambda ()
                       (local-set-key [f5] (lambda () (interactive) (look)))
                       (local-set-key [f6] (lambda () (interactive)
                                             (with-selected-window two (library-ui-tests--keys "/ SPC 0 1 <f5> C-g"))))))
          (library-ui-tests--keys "/ SPC 0 2 <f5> <f6> <f5> C-g"))
        (should (equal (nreverse seen) '((t nil t t) (t t t nil) (t nil t t))))
        (should-not (or (romacs-ui-field-typed-p one) romacs-desktop-view--held))))))

;; Defect: what a search in a second window found stays on the screen while the
;; first one's search line says something else.
(ert-deftest library-ui-a-search-shows-its-own-again-after-another ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (let* ((enable-recursive-minibuffers t) (screen (current-buffer)) (two (split-window-below)) (seen nil))
      (cl-flet ((look () (push (with-current-buffer screen
                                 (list (string-trim (library-ui--screen-text library-ui--now)) (library-ui-tests--result-count)
                                       (and (string-search "Book 002" (buffer-string)) t) (and (string-search "Book 001" (buffer-string)) t)))
                               seen)))
        (dolist (end '("RET" "C-g"))
          (minibuffer-with-setup-hook
              (:append (lambda ()
                         (local-set-key [f5] (lambda () (interactive) (look)))
                         (local-set-key [f6] (lambda () (interactive)
                                               (with-selected-window two
                                                 (library-ui-tests--keys (concat "/ C-a C-k type:book SPC 0 1 <f5> " end)))))))
            (library-ui-tests--keys "/ type:book SPC 0 2 <f6> <f5> C-g"))
          (should (equal (nreverse seen) '(("type:book 01" (1) nil t) ("type:book 02" (1) t nil))))
          (setq seen nil))))))

;; Defect: the header names keys that do nothing, as TAB with nothing to complete;
;; or the page such as are now typed, or no more once the search is closed.
(ert-deftest library-ui-a-search-says-what-can-be-pressed ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (let ((screen (current-buffer)) (seen nil) (text nil))
      (cl-flet ((said () (with-current-buffer screen
                           (cl-loop for at from (point-min) below (point-max)
                                    unless (invisible-p at) concat (string (char-after at))))))
        (minibuffer-with-setup-hook
            (:append (lambda ()
                       (local-set-key [f5] (lambda () (interactive)
                                             (push (mapcar #'cdr (library-ui-search--typed-keys)) seen)
                                             (setq text (said))))))
          (library-ui-tests--keys "/ <f5> type:bo <f5> C-a C-k zzz <f5> RET"))
        (should (equal (nreverse seen) '(("complete" "keep" "cancel" "cancel" "next" "previous")
                                         ("complete" "keep" "cancel" "cancel") ("keep" "cancel" "cancel"))))
        (should (string-search "No matching items.\n" text))
        (should (string-search "No matching items. Press / to edit" (said)))))))

;; Defect: the header says RET opens the row that seems selected, while it ends
;; the search; or neither comes back when that ends as it began.
(ert-deftest library-ui-a-search-has-the-keys-while-it-is-typed ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (let ((window (selected-window)) (seen nil))
      (cl-flet ((shown () (with-selected-window window
                            (list (substring-no-properties (library-ui--header)) (and (library-ui-tests--boxed-p window) t)))))
        (dolist (keys '("M-<" "/ type:book RET"))
          (library-ui-tests--keys keys)
          (dolist (end '("RET" "C-g"))
            (let ((before (shown)))
              (should (nth 1 before))
              (minibuffer-with-setup-hook (:append (lambda () (setq seen (shown))))
                (library-ui-tests--keys (concat "/ " end)))
              (should (string-search " keep · C-g cancel" (car seen)))
              (should-not (cadr seen))
              (should (equal (shown) before)))))))))

;; Defect: the input opens near the top of the frame, or over another window's
;; search line.  Batch draws no box, so where one is has its own test.
(ert-deftest library-ui-a-search-is-typed-where-its-line-is ()
  "On Home and over results, in the window it is typed in."
  (library-ui-tests--with (library-ui-tests--books 3)
    (let ((one (selected-window)) (two (split-window-below)))
      (cl-letf (((symbol-function 'romacs-ui-box-place)
                 (lambda (at window) (list (get-text-property at 'help-echo (window-buffer window)) window))))
        (pcase-dolist (`(,window . ,keys) `((,one . "/ type:book RET") (,two . "/ C-g")))
          (let ((place nil))
            (select-window window)
            (minibuffer-with-setup-hook (lambda () (setq place (funcall romacs-complete-position)))
              (library-ui-tests--keys keys))
            (should (equal (take 2 place) (list "Search the Library" window)))))))))

;; Defect: what is typed is not as large as the search line it is typed over, or
;; the next prompt's text is so too.
(ert-deftest library-ui-a-search-is-typed-as-large-as-its-page ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (let* ((amounts nil)
           (note (lambda () (push (and text-scale-mode (cons text-scale-mode-amount (and (assq 'default face-remapping-alist) t))) amounts)))
           (minibuffer-setup-hook (append minibuffer-setup-hook (list note))))
      (library-ui-tests--keys "/ C-g")
      (text-scale-set 2)
      (library-ui-tests--keys "/ C-g M-: 1 RET")
      (should (equal (nreverse amounts) '(nil (2 . t) nil))))))

(ert-deftest library-ui-click-on-the-search-line-keeps-the-selection ()
  (library-ui-tests--with (library-ui-tests--books 3)
    (library-ui-tests--keys "/ type:book RET" "n n")
    (dolist (button '(mouse-1 mouse-2))
      (let* ((at (save-excursion (goto-char (point-min)) (search-forward "type:") (point)))
             (posn (list (selected-window) at '(90 . 20) 0 nil at '(9 . 1))) (asked nil)
             (down (intern (format "down-%s" button))))
        ;; As the first one a pointer makes is noted.
        (dolist (event (list button down)) (put event 'event-kind 'mouse-click))
        (minibuffer-with-setup-hook (lambda () (setq asked t))
          (library-ui-tests--keys (vconcat (list (list down posn) (list button posn)) (kbd "C-g"))))
        (should asked))
      (should (equal (library-ui-tests--selected) "Book 003")))))

;;;; Home

(ert-deftest library-ui-home-goes-by-stops ()
  "Arrows leave a card at once, and each stop opens what it says."
  (library-ui-tests--with (append (library-ui-tests--books 3 :opened 100.0 :source "Library,One")
                                  '(("demo:film" "Some Film" :type film :source "Library,Two"
                                     :tags ("two words"))))
    (let ((first (library-ui-tests--selected)))
      (library-ui-tests--keys "<right>")
      (should-not (equal first (library-ui-tests--selected)))
      (library-ui-tests--keys "<left>")
      (should (equal first (library-ui-tests--selected))))
    (pcase-dolist (`(,stop . ,count)
                   '(("All" . 4) ("Films" . 1) ("two-words" . 1)
                     ("Library,One" . 3)))
      (library-ui-tests--stop stop)
      (library-ui-tests--keys "RET")
      (should (equal (library-ui-tests--result-count) (list count)))
      (library-ui-tests--keys "DEL"))))

(ert-deftest library-ui-restart-retries-the-saved-card-after-failure ()
  (library-ui-tests--with '(("demo:a" "One" :type book :opened 200.0) ("demo:b" "Two" :type book :opened 100.0))
    (library-ui-tests--keys "C-f")
    (let ((name (romacs-page-selected-name)) (home (library-ui-tests--restart)))
      (cl-letf (((symbol-function 'library-ui-home-read) (lambda () (error "Database unavailable"))))
        (library-ui-tests--show home)
        (should (string-search "Database unavailable" (buffer-string))))
      (library-ui-tests--show "*scratch*")
      (library-ui-tests--show home)
      (should (equal (romacs-page-selected-name) name)))))

(ert-deftest library-ui-home-submit-before-preview-keeps-scrolled-views ()
  (library-ui-tests--with (library-ui-tests--books 1 :tags (cl-loop for i below 39 collect (format "item-%02d" i)))
    ;; Leave the idle preview to the command loop, without the fixture's delivery.
    (let ((minibuffer-setup-hook nil) before after)
      (cl-flet ((stand (tag)
                  (should (romacs-page-goto 'tags (cons 'tag tag)))
                  (set-window-start nil (point)))
                (views ()
                  (mapcar (lambda (w) (list (romacs-page-selected-name w) (window-start w))) (window-list))))
        (dolist (split '(nil t))
          (when split (with-selected-window (split-window-right) (stand "item-23")))
          (stand "item-36")
          (push (views) before)
          (execute-kbd-macro (kbd "/ x RET"))
          (should (library-ui--results-p))
          (execute-kbd-macro (kbd "DEL"))
          (push (views) after)))
      (ert-info ((format "Views before %S, after %S" before after))
        (should (equal after before))))))

(ert-deftest library-ui-home-clearing-a-live-search-keeps-each-place ()
  (library-ui-tests--with (library-ui-tests--books 2 :opened 100.0 :tags '("maps" "zulu"))
    (let ((seen nil))
      (dolist (other (list nil t))
        (when other (with-selected-window (split-window-right) (library-ui-tests--stop "maps")))
        (dolist (keys '("/ x C-a C-k C-g" "/ x C-a C-k RET"))
          (library-ui-tests--stop "zulu")
          (library-ui-tests--keys keys)
          (push (mapcar (lambda (w) (cdr (cadr (romacs-page-selected-name w)))) (window-list)) seen)))
      (should (equal (nreverse seen) '(("zulu") ("zulu") ("zulu" "maps") ("zulu" "maps")))))))

(ert-deftest library-ui-home-a-results-split-inherits-its-own-origin ()
  (library-ui-tests--with (library-ui-tests--books 2 :opened 100.0 :tags '("maps" "zulu"))
    (library-ui-tests--stop "zulu")
    (let (third)
      (with-selected-window (split-window-right)
        (library-ui-tests--stop "maps")
        (library-ui-tests--keys "RET")
        (setq third (split-window-below)))
      (library-ui-tests--keys "DEL")
      (should (equal (romacs-page-selected-name third) '(tags (tag . "maps")))))))

(ert-deftest library-ui-home-a-temporary-switch-does-not-choose-a-subject ()
  (library-ui-tests--with (library-ui-tests--books 2 :opened 100.0 :tags '("maps" "zulu"))
    (library-ui-tests--stop "zulu")
    (romacs--run-window-change-functions)
    (save-window-excursion (switch-to-buffer "*scratch*"))
    (romacs--run-window-change-functions)
    (library-ui-tests--stop "maps")
    (library-ui-tests--keys "RET" "DEL")
    (should (equal (romacs-page-selected-name) '(tags (tag . "maps"))))))

(ert-deftest library-ui-home-clearing-results-sorts-the-subjects-and-sources ()
  (library-ui-tests--with (append (library-ui-tests--books 2 :tags '("maps"))
                                  '(("demo:a" "A" :type book :source "Attic" :tags ("zulu"))))
    (library-ui-tests--add '(("demo:b" "B" :type book :source "Attic" :tags ("zulu"))
                             ("demo:c" "C" :type book :source "Attic" :tags ("zulu"))))
    (run-hooks 'library-refresh-hook)
    (library-ui-tests--stop "maps")
    (library-ui-tests--keys "RET" "/ C-a C-k RET")
    (let ((items (romacs-page-items)))
      (should (equal (library-ui-home--shown 'tags items) '("zulu" "maps")))
      (should (equal (library-ui-home--shown 'sources items) '("Attic" "Shelf"))))))

(ert-deftest library-ui-home-empty-has-no-search-field ()
  (library-ui-tests--with nil
    (should-error (library-ui-tests--keys "/ C-g") :type 'user-error)))

(ert-deftest library-ui-home-explicit-reopen-starts-once ()
  (library-ui-tests--with (library-ui-tests--books 2 :opened 100.0 :tags '("maps"))
    (library-ui-tests--stop "maps")
    (library-ui-tests--show "*scratch*")
    (let ((reads 0) (read (symbol-function 'library-ui-home-read)))
      (cl-letf (((symbol-function 'library-ui-home-read) (lambda () (cl-incf reads) (funcall read))))
        (library-ui)
        (romacs--run-window-change-functions))
      (should (equal (list reads (car (romacs-page-selected-name))) '(1 continue))))))

(ert-deftest library-ui-home-type-targets-follow-library-types ()
  (library-ui-tests--with (append (library-ui-tests--books 1)
                                  '(("demo:a" "A" :type film) ("demo:b" "B" :type film)))
    (should (equal (library-ui-home--shown 'types (romacs-page-items)) '(book film)))
    (library-ui-tests--add '(("demo:c" "C" :type course)))
    (run-hooks 'library-refresh-hook)
    (should (equal (library-ui-home--shown 'types (romacs-page-items)) '(book course film)))))

;; Defects: a count that changes moves the names after it, under the eye; or
;; Home, opened again, is still in the order of before.
(ert-deftest library-ui-home-keeps-its-order-while-shown ()
  (library-ui-tests--with (append (library-ui-tests--books 3 :source "Shelf" :tags '("tides"))
                                  '(("demo:a" "A" :type film :source "Attic" :tags ("shells" "maps"))
                                    ("demo:b" "B" :type film :source "Attic" :tags ("shells"))))
    (romacs--run-window-change-functions)
    (let ((more 0))
      (cl-flet ((names (key) (cl-loop for (section (_ . name)) in (romacs-page-items) when (and name (eq section key)) collect name))
                (add (n &rest tags)
                  (library-ui-tests--add (cl-loop repeat n collect `(,(format "demo:new-%d" (cl-incf more)) "New" :type film :source "Attic" :tags ,tags)))
                  (run-hooks 'library-refresh-hook)
                  (library-ui-tests--settle)))
        (should (equal (names 'tags) '("tides" "shells" "maps")))
        (library--do "DELETE FROM items WHERE path = 'demo:a'")
        (add 4 "shells" "kites")
        (should (equal (names 'types) '(book film)))
        (should (equal (names 'sources) '("Shelf" "Attic")))
        (should (equal (names 'tags) '("tides" "shells" "kites")))
        ;; Another window that opens it leaves it as it is in the first.
        (with-selected-window (split-window-right)
          (library-ui-tests--show "*scratch*")
          (library-ui-tests--show "*Library*")
          (should (equal (names 'tags) '("tides" "shells" "kites"))))
        (delete-other-windows)
        ;; Each way to open it, and `g', has the most used first.
        (cl-loop for open in (list (lambda () (library-ui-tests--keys "g")) (lambda () (library-ui-tests--keys "RET" "DEL"))
                                   #'library-ui (lambda () (library-ui-tests--show "*scratch*") (library-ui-tests--show "*Library*")))
                 for (first . rest) in '(("shells" "kites" "tides") ("tides" "shells" "kites") ("kites" "tides" "shells") ("shells" "kites" "tides"))
                 for before = (names 'tags) for n = 10 then (* 2 n)
                 do (add n first)
                 (should (equal (names 'tags) before))
                 (funcall open)
                 (should (equal (names 'tags) (cons first rest))))))))

;; Defects: the way back from results is always to the first card, for each
;; window or for the one item; or it leads to where an item was that is gone.
(ert-deftest library-ui-home-comes-back-to-what-was-opened ()
  (library-ui-tests--with (append (library-ui-tests--books 9 :opened 100.0 :source "Shelf" :tags '("tides"))
                                  '(("demo:film" "Film" :type film :source "Attic" :tags ("maps"))))
    (cl-flet ((at (&optional window) (cadr (romacs-page-selected-name window))))
      (let ((first (at)))
        (dolist (back '("DEL" "^"))
          (library-ui-tests--stop "tides")
          (library-ui-tests--keys "RET" "n" back)
          (should (equal (at) '(tag . "tides"))))
        ;; Also when a search is typed in between, or given up.
        (library-ui-tests--keys "RET" "/ SPC b o o k RET" "DEL")
        (should (equal (at) '(tag . "tides")))
        (library-ui-tests--keys "/ f i l m C-g")
        (should (equal (at) '(tag . "tides")))
        (library-ui-tests--stop "maps")
        (library-ui-tests--keys "/ f i l m RET" "DEL")
        (should (equal (at) '(tag . "maps")))
        (library-ui-tests--stop "tides")
        ;; Each window as it was.
        (let ((other (split-window-right)))
          (library-ui-tests--stop "maps")
          (library-ui-tests--keys "RET" "DEL")
          (should (equal (at) '(tag . "maps")))
          (should (equal (at other) '(tag . "tides")))
          (delete-window other))
        ;; Also the window that was not there yet.
        (library-ui-tests--keys "RET")
        (with-selected-window (split-window-right)
          (library-ui-tests--keys "DEL")
          (should (equal (at) '(tag . "maps"))))
        (delete-other-windows)
        (library-ui-tests--keys "RET")
        (library--do "DELETE FROM items WHERE path = 'demo:film'")
        (run-hooks 'library-refresh-hook)
        (library-ui-tests--keys "DEL")
        (should (equal (at) first))
        (library-ui-tests--stop "tides")
        (library-ui-tests--keys "DEL")
        (should (equal (at) first))))))

;; Defects: a window that shows another buffer as Home goes, or comes back, has
;; another's item after, or the first card.
(ert-deftest library-ui-home-is-left-by-each-window-in-its-place ()
  (library-ui-tests--with (library-ui-tests--books 3 :opened 100.0 :tags '("tides" "maps" "shells"))
    (let ((other (split-window-right)))
      (cl-flet ((at (window) (cadr (romacs-page-selected-name window)))
                (away () (with-selected-window other (library-ui-tests--show "*scratch*")))
                (back () (with-selected-window other (library-ui-tests--show "*Library*"))))
        (with-selected-window other (library-ui-tests--stop "tides"))
        (library-ui-tests--stop "maps")
        (pcase-dolist (`(,first ,then ,last)
                       `((,(lambda () (library-ui-tests--keys "RET")) ,#'away ,(lambda () (library-ui-tests--keys "DEL")))
                         (,#'away ,(lambda () (library-ui-tests--keys "RET")) ,(lambda () (library-ui-tests--keys "DEL")))
                         (,#'away ,#'ignore ,(lambda () (library-ui-tests--keys "RET" "DEL" "RET" "DEL")))
                         (,#'away ,#'ignore ,(lambda () (library-ui-tests--keys "/ f i l m RET" "DEL")))
                         (,#'away ,#'ignore ,(lambda () (library-ui-tests--keys "/ f i l m C-g")))))
          (mapc #'funcall (list first then last))
          (should (equal (at nil) '(tag . "maps")))
          (back)
          (should (equal (at other) '(tag . "tides")))
          (should (equal (at nil) '(tag . "maps"))))
        ;; Where it goes once it is back counts, not where it was.
        (with-selected-window other (library-ui-tests--stop "shells"))
        (away)
        (back)
        (should (equal (at other) '(tag . "shells")))))))

;; Defect: a search given up on Home leaves a window beside an item that went
;; meanwhile, and not at the start.
(ert-deftest library-ui-home-starts-after-a-search-whose-item-went ()
  (library-ui-tests--with (append (library-ui-tests--books 3 :opened 100.0 :tags '("tides" "shells"))
                                  '(("demo:film" "Film" :type film :tags ("maps"))))
    (let ((first (romacs-page-selected-name)))
      (library-ui-tests--stop "maps")
      (minibuffer-with-setup-hook
          (lambda ()
            (library--do "DELETE FROM items WHERE path = 'demo:film'")
            (run-hooks 'library-refresh-hook))
        (library-ui-tests--keys "/ C-g"))
      (should-not (library-ui--results-p))
      (should-not (string-search "maps" (buffer-string)))
      (should (equal (romacs-page-selected-name) first)))))

;; Defect: Home, shown again in two windows at once, says what it did before.
(ert-deftest library-ui-home-is-read-again-in-two-windows ()
  (library-ui-tests--with (library-ui-tests--books 3 :opened 100.0 :tags '("tides"))
    (split-window-right)
    (romacs--run-window-change-functions)
    (let ((both (current-window-configuration)) (reads 0)
          (id (caar (library--select "SELECT id FROM items LIMIT 1"))))
      (delete-other-windows)
      (library-ui-tests--show "*scratch*")
      (library--do "UPDATE items SET title = 'Book of Tides'")
      (library-ui--heard id)
      (cl-letf* ((read (symbol-function 'library-ui-home-read))
                 ((symbol-function 'library-ui-home-read) (lambda () (cl-incf reads) (funcall read))))
        (set-window-configuration both)
        (romacs--run-window-change-functions))
      (set-buffer "*Library*")
      (should (length= (get-buffer-window-list) 2))
      (should (string-search "Book of Tides" (buffer-string)))
      (should (= reads 1)))))

;; Defect: a subject on Home that others have more items than is gone, as if it
;; had none.
(ert-deftest library-ui-home-keeps-a-subject-others-outgrow ()
  (library-ui-tests--with (library-ui-tests--books 2 :tags '("tides"))
    (romacs--run-window-change-functions)
    (library-ui-tests--stop "tides")
    (let ((many (cl-loop for i from 1 to 410 collect (format "topic-%03d" i))))
      (library-ui-tests--add (cl-loop for i from 1 to 3 collect `(,(format "demo:many-%d" i) "Many" :type film :tags ,many))))
    (run-hooks 'library-refresh-hook)
    (library-ui-tests--settle)
    (should (equal (romacs-page-selected-name) '(tags (tag . "tides"))))
    (library-ui-tests--keys "g")
    (should-not (string-search "tides" (buffer-string)))))

;; Defects: what changes while Home is hidden scrolls the window of another
;; buffer, or takes Home to its first card.
(ert-deftest library-ui-home-hidden-stays-where-it-was ()
  (library-ui-tests--with (library-ui-tests--books 3 :opened 100.0 :tags '("tides"))
    (library-ui-tests--stop "tides")
    (with-temp-buffer
      (dotimes (line 200) (insert (format "%d\n" line)))
      (library-ui-tests--show (current-buffer))
      (set-window-start nil 160)
      (library-ui-tests--add '(("demo:film" "Film" :type film)))
      (run-hooks 'library-refresh-hook)
      (should (= (window-start) 160))
      (library-ui-tests--show "*Library*")
      (should (string-search "Films 1" (buffer-string)))
      (should (equal (romacs-page-selected-name) '(tags (tag . "tides")))))))

;; Defects: Home is laid out for one of its windows, or drawn again as they get
;; other widths, or for a new one, which has it read again too; or one more item
;; has more than its counts drawn and written.
(ert-deftest library-ui-home-is-one-text-for-all-windows ()
  (library-ui-tests--with (append (library-ui-tests--books 12 :opened 100.0 :tags '("shells" "tides"))
                                  '(("demo:film" "Film" :type film :tags ("tides"))))
    (romacs--run-window-change-functions)
    (let* ((whole (buffer-string)) (changes nil) (reads 0) (tiles nil)
           (read (lambda (&rest _) (cl-incf reads))) (tile (lambda (item) (push (romacs-page-item-text item) tiles))))
      (add-hook 'after-change-functions (lambda (beg end _) (push (buffer-substring-no-properties beg end) changes)) nil t)
      (advice-add 'library--database :before read)
      (dolist (draw '(romacs-page--link romacs-page--card)) (advice-add draw :before tile))
      (unwind-protect
          (progn
            (split-window-right 40)
            (romacs--run-window-change-functions)
            (display-line-numbers-mode)
            (library-ui-tests--settle)
            (should (= reads 0))
            (library-ui--redraw)
            (should-not (or changes tiles))
            (library-ui)
            (should (equal-including-properties whole (buffer-string)))
            (setq changes nil)
            (library-ui-tests--add '(("demo:more" "More" :type film :tags ("tides"))))
            (run-hooks 'library-refresh-hook)
            (library-ui-tests--settle)
            ;; All, films, tides and the shelf.
            (should (equal (sort (remove "" changes)) '("2" "4" "4" "4")))
            (should (equal (sort tiles) '("Shelf" "tides"))))
        (advice-remove 'library--database read)
        (dolist (draw '(romacs-page--link romacs-page--card)) (advice-remove draw tile))))))

(ert-deftest library-ui-home-says-how-many-subjects-there-are ()
  "Those there is a place for and those there is none for, however many are read."
  (library-ui-tests--with
      `(("demo:one" "One" :type book :tags ,(cl-loop for i from 1 to 450 collect (format "topic-%03d" i))))
    (goto-char (point-min))
    (should (search-forward "Subjects  450\n" nil t))
    (let ((named (how-many "topic-" (point) (point-max))))
      (should (> named 20))
      (should (re-search-forward "\\+\\([0-9]+\\) more" nil t))
      (should (= 450 (+ (string-to-number (match-string 1)) named))))))

(ert-deftest library-ui-home-searches-what-it-has-no-room-for ()
  "Of subjects and of sources; to quit that is to be back where it was."
  (library-ui-tests--with
      (cl-loop for i from 1 to 60
               collect `(,(format "demo:%d" i) ,(format "Book %d" i) :type book
                         :source ,(format "Shelf %02d" i) :tags (,(format "topic-%02d" i))))
    (should (< (how-many "Shelf [0-9]") 60))
    (pcase-dolist (`(,section . ,search) '((tags . "tag:") (sources . "in:")))
      (let ((stop (car (last (seq-filter (lambda (item) (eq (car item) section)) (romacs-page-items))))) (typed nil))
        (should (string-match-p "\\`\\+[0-9]+ more" (nth 2 stop)))
        (setq stop (take 2 stop))
        (apply #'romacs-page-goto stop)
        (minibuffer-with-setup-hook (lambda () (setq typed (minibuffer-contents-no-properties)))
          (library-ui-tests--keys "RET C-g"))
        (should (equal typed search))
        (should-not (library-ui--results-p))
        (should (equal stop (romacs-page-selected-name)))))))

(ert-deftest library-ui-home-says-a-search-that-is-short ()
  "Of what the Library has, whatever has the most."
  (let ((facts '(:types ((book . 2)) :tags (("charts-and-sailing-directions" . 1200) ("tides" . 3)))))
    (should (equal (library-ui-home--example facts) "type:book tag:tides …"))))

(ert-deftest library-ui-home-leaves-nothing-behind ()
  "Its selection is drawn once a window, whatever they went through, and not
over the results that come after it."
  (library-ui-tests--with (library-ui-tests--books 3)
    (let ((one (selected-window)) (two (split-window-right)))
      (dotimes (_ 3)
        (library-ui-tests--stop "Media")
        ;; As a click on the search line, or a buffer shown there, leaves it.
        (set-window-point two (point-min))
        (library-ui--sync)
        (should (seq-set-equal-p (library-ui-tests--boxes) (list one two)))
        (should (length= (library-ui-tests--boxes) 2))
        (other-window 1)
        (library-ui-tests--stop "Mail")
        (should (seq-set-equal-p (library-ui-tests--boxes) (list one two)))
        (should (length= (library-ui-tests--boxes) 2))
        (other-window 1))
      ;; A window that shows another buffer takes its own away at once.
      (romacs--run-window-change-functions)
      (with-selected-window two (switch-to-buffer (get-buffer-create " *library-other*")))
      (romacs--run-window-change-functions)
      (should (equal (library-ui-tests--boxes) (list one)))
      ;; So does one that is closed, though no window shows the screen then.
      (let ((library (current-buffer)))
        (select-window two)
        (delete-window one)
        (romacs--run-window-change-functions)
        (should-not (with-current-buffer library (library-ui-tests--boxes)))
        (set-window-buffer two library)
        (romacs--run-window-change-functions)
        (set-buffer library)
        (should (equal (library-ui-tests--boxes) (list two))))
      (library-ui-tests--keys "/ type:book RET")
      (should (library-ui--results-p))
      (should-not (library-ui-tests--boxes)))))

(ert-deftest library-ui-a-scrolled-window-says-what-is-searched ()
  "In the header, once the search has scrolled off that window and no sooner."
  (library-ui-tests--with (library-ui-tests--books 90)
    (library-ui-tests--keys "/ type:book RET")
    (let ((one (selected-window)) (two (split-window-below))
          (header (lambda (window)
                    ;; As it is drawn: batch draws none, in windows of 80 columns always.
                    (with-selected-window window
                      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 120)))
                        (substring-no-properties (eval (cadar header-line-format) t)))))))
      (let ((keys (funcall header one)))
        (should (string-prefix-p " RET open" keys))
        (library-ui-tests--keys "C-v")
        (should (string-search "type:book · 90 results" (funcall header one)))
        (should (string-suffix-p (string-trim keys) (funcall header one)))
        (should (equal keys (funcall header two)))
        (library-ui-tests--keys "M-<")
        (should (equal keys (funcall header one)))))))

(ert-deftest library-ui-a-place-with-no-room-loses-whole-pieces ()
  "Of a result; and a card, whose text is one for all windows, has it whole and
ends with what can go."
  (library-ui-tests--with nil
    (let ((item `(:id "x" :title "Drawing" :type course :path "/c/" :opened ,(- (float-time) 18100)
                      :place ((filename . "/c/Part 1/12 Rope.mp4") (time . 600) (duration . 2650) (parts-count . 9)))))
      (should (string-match-p "\\`lesson 12 · 10:00 · 5h ago\\'"
                              (substring-no-properties (romacs-page-item-note (library-ui-home--card item)))))
      (should (equal (substring-no-properties (library-ui-results--place item nil)) "lesson 12 · 10:00")))))

(ert-deftest library-ui-home-with-evil-keys ()
  "`l' goes to the next card, `$' to the last one and `G' to the last stop."
  (unwind-protect
      (progn
        (romacs-set-editing-style 'vim)
        (library-ui-tests--with (library-ui-tests--books 3 :opened 100.0 :source "Shelf")
          (let ((first (library-ui-tests--selected)))
            (library-ui-tests--keys "l")
            (should-not (equal first (library-ui-tests--selected))))
          (library-ui-tests--keys "$")
          (should (equal (romacs-page-selected-name)
                         (take 2 (car (last (seq-filter (lambda (item) (eq (car item) 'continue)) (romacs-page-items)))))))
          (library-ui-tests--keys "G")
          (should (equal (romacs-page-selected-name) (take 2 (car (last (romacs-page-items))))))
          (should (eq (car (romacs-page-selected-name)) 'manuals))))
    (romacs-set-editing-style 'emacs)))

(ert-deftest library-ui-titles-are-links ()
  "On Home, as all of a card is, and among results; what is beside those is not."
  (library-ui-tests--with (library-ui-tests--books 3 :opened 100.0)
    (dolist (keys '("M-<" "/ type:book RET"))
      (library-ui-tests--keys keys)
      (goto-char (point-min))
      (search-forward "Book 002")
      (should (mouse-on-link-p (1- (point))))
      (when (library-ui--results-p) (should-not (mouse-on-link-p (pos-bol)))))))

;;;; The preview

(ert-deftest library-ui-preview-goes-and-comes-back ()
  (library-ui-tests--with (library-ui-tests--books 6)
    (library-ui-tests--keys "/ type:book RET")
    (cl-flet ((shown () (string-search "· Shelf" (buffer-string))))
      (should (shown))
      (library-ui-tests--keys "v")
      (should-not (shown))
      (library-ui-tests--keys "v")
      (should (shown))
      ;; Home has none, asked for or not.
      (library-ui-tests--keys "DEL")
      (should-not library-ui--telling))))

(ert-deftest library-ui-preview-is-text-where-it-is-true-and-has-room ()
  "Each window has its own item, and the text is the same in them all."
  (library-ui-tests--with (library-ui-tests--books 6)
    (library-ui-tests--keys "/ type:book RET")
    (cl-flet ((shown () (string-search "· Shelf" (buffer-string))))
      (should (shown))
      (cl-letf (((symbol-function 'window-default-line-height) (lambda (&rest _) 2)))
        (library-ui--sync)
        (should-not (shown)))
      (library-ui--sync)
      (should (shown))
      (split-window-right)
      (library-ui--sync)
      (should-not (shown)))))

(ert-deftest library-ui-sees-its-windows-resized-from-another ()
  "What results show still fits, though no command runs in them."
  (library-ui-tests--with (library-ui-tests--books 6 :opened 100.0)
    (let* ((screen (current-buffer)) (other (split-window-below))
           (resized (lambda (lines)
                      (with-selected-window other (enlarge-window lines))
                      (romacs--run-window-change-functions)
                      (set-buffer screen)))
           (shown (lambda () (string-search "· Shelf" (buffer-string)))))
      (set-window-buffer other (get-buffer-create "*scratch*"))
      (romacs--run-window-change-functions)
      (cl-letf (((symbol-function 'library-ui--leave-room-p) #'always))
        (library-ui-tests--keys "/ type:book RET")
        (should (funcall shown)))
      (select-window other)
      (cl-letf (((symbol-function 'library-ui--leave-room-p) #'ignore)) (funcall resized 1))
      (should-not (funcall shown)))))

(ert-deftest library-ui-preview-tells-of-its-own-windows-item ()
  "Not of the one selected in the window left last."
  (library-ui-tests--with (library-ui-tests--books 6)
    (library-ui-tests--keys "/ type:book RET")
    (let* ((screen (current-buffer)) (two (split-window-right)) (three (split-window-below nil two)) (told nil))
      (set-window-buffer three (get-buffer-create "*scratch*"))
      (select-window two)
      (library-ui-tests--keys "n" "n")
      (select-window three)
      (set-buffer screen)
      (cl-letf (((symbol-function 'library-ui--tell) (lambda (item) (setq told (plist-get item :title)))))
        (library-ui--sync))
      (should (equal told (plist-get (library-ui--item-in (library-ui--window)) :title)))
      (should-not (equal told (plist-get (library-ui--item-in two) :title))))))

(ert-deftest library-ui-preview-that-moves-point-takes-the-selection-along ()
  "Scrolling may leave point under the layer, from where it is moved."
  (library-ui-tests--with (library-ui-tests--books 9)
    (library-ui-tests--keys "/ type:book RET" "n n n n")
    (let ((moves 1))
      (cl-letf (((symbol-function 'library-ui-preview-keep-clear)
                 (lambda (window) (when (> moves 0) (cl-decf moves) (with-selected-window window (forward-line -2))))))
        (run-hooks 'post-command-hook))
      (should (= moves 0))
      (should (library-ui-tests--boxed-p (selected-window))))))

(ert-deftest library-ui-preview-goes-with-its-window ()
  "It does not stay over what its window shows next, though another shows the screen."
  (library-ui-tests--with (library-ui-tests--books 9)
    (library-ui-tests--keys "/ type:book RET")
    (split-window-below)
    (romacs--run-window-change-functions)
    (let ((layer (generate-new-buffer " *layer*")) (hidden nil) (screen (current-buffer)))
      (with-current-buffer layer (setq library-ui-preview--put-at (list (selected-window) 0 0 0 0 0)))
      (setq library-ui-preview--layer layer)
      (cl-letf (((symbol-function 'romacs-layer-hide) (lambda (buffer) (push buffer hidden))))
        (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
        (romacs--run-window-change-functions)
        (should (get-buffer-window screen t))
        (should (equal hidden (list layer)))))))

(ert-deftest library-ui-type-has-the-icon-it-is-given ()
  "Though a role of the type's own name draws another."
  (cl-letf (((symbol-function 'romacs-icon) (lambda (role &rest _) (format "<%s>" role))))
    (let ((library-icons 'icons))
      (should (equal (library-ui--icon 'web) "<library-web>"))
      ;; What is no type has its own.
      (should (equal (library-ui--icon 'library-done) "<library-done>")))))

(ert-deftest library-ui-preview-over-the-rows-has-one-height ()
  "Whatever there is to tell of an item: the list above it ends at one row."
  (let ((library-backlinks-functions
         (list (lambda (id)
                 (when (equal id "linked")
                   (list :nodes '(1 2 3) :themata '(4)
                         :titles '("Notes of the Shore" "Tides and Sand" "Dunes")))))))
    (dolist (width '(36 60 120))
      (dolist (item (list '(:title "Plain")
                          '(:title "Typed" :type book :year 1990)
                          '(:title "Opened" :type book :opened 100.0)
                          '(:title "Begun" :type book :place ((page . 5) (pages . 9)))
                          '(:title "Somewhere" :type manual :place ((info-node . "Top")))
                          '(:title "Read" :type book :done 100.0)
                          `(:title "Tagged" :type book
                            :tags ,(cl-loop for i to 30 collect (format "topic-%02d" i)))
                          '(:title "Linked" :id "linked" :type book)))
        (let ((lines (library-ui-preview-lines item width '((romacs-link-copy . "cite")) t)))
          (should (equal (cons (plist-get item :title) (length lines))
                         (cons (plist-get item :title) library-ui-preview-whole)))
          (should-not (string-search "\n" (string-join lines)))
          (dolist (line (cdr lines)) (should (<= (string-width line) width))))))
    (should (equal (substring-no-properties
                    (nth 1 (library-ui-preview-lines
                            '(:title "Tagged" :tags ("sailing-directions" "sand" "shore" "tides"))
                            17 nil t)))
                   ;; The short ones first, as in the rows.
                   "sand, shore +2"))))

;;;; What links to an item

(ert-deftest library-ui-preview-tells-what-gnosis-has-of-an-item ()
  "A note and a card that link to it, from a Gnosis of its own."
  (let* ((dir (file-name-as-directory (make-temp-file "library-ui-gnosis-" t)))
         (gnosis-dir dir) (gnosis-nodes-dir dir) (gnosis-testing t) (gnosis-vc-auto-push nil)
         (gnosis-db--failed-integrity (make-hash-table :test 'equal)) (gnosis--id-cache nil)
         (org-id-locations (make-hash-table :test 'equal)) (org-id-files nil)
         (org-id-locations-file (expand-file-name "org-ids" dir))
         (gnosis-db (gnosis-sqlite-open (expand-file-name "gnosis.db" dir))))
    (unwind-protect
        (library-ui-tests--with (library-ui-tests--books 2)
          (gnosis-db-init)
          (let ((note (expand-file-name "field-notes.org" dir))
                (cite (format "[[library:%s::page=118][Book]]"
                              (library-ui-tests--id "demo:book-002"))))
            (with-temp-file note
              (insert ":PROPERTIES:\n:ID: note-1\n:END:\n#+title: Notes of the Shore\n\nSee "
                      cite ".\n"))
            (gnosis-nodes-update-file note)
            (gnosis-add-thema-fields "basic" "What is there?" nil '("Sand") cite nil 0
                                     (gnosis-extract-id-links cite)))
          (library-ui-tests--keys "/ type:book RET")
          (should-not (string-search "1 note" (buffer-string)))
          (library-ui-tests--keys "n")
          (should (string-match-p "1 card.*1 note.*Notes of the Shore" (buffer-string))))
      (gnosis-sqlite-close gnosis-db)
      (delete-directory dir t))))

;;;; Manuals

(defconst library-ui-tests--man
  "#!/bin/sh
case \"$*\" in
  *-k*) echo 'demo (1) - a tool';;
  '1 demo') printf 'DEMO(1)\\n\\nNAME\\n       demo - a tool\\n\\nSEE ALSO\\n       other\\n';;
  *) echo \"No manual entry for $*\" >&2; exit 16;;
esac
" "A `man' that has one page, and takes a name and a section as one does.")

(defun library-ui-tests--await (text)
  "Wait until the selected window shows TEXT, and go to its buffer."
  (cl-loop repeat 100 do (set-buffer (window-buffer))
           until (string-search text (buffer-string)) do (accept-process-output nil 0.05))
  (should (string-search text (buffer-string))))

(ert-deftest library-ui-opens-a-man-page ()
  "In the window the Library was in, and again where it was left."
  (let* ((bin (make-temp-file "library-ui-man-" t)) (program (expand-file-name "man" bin)))
    (unwind-protect
        (progn
          (write-region library-ui-tests--man nil program)
          (set-file-modes program #o755)
          (let* ((process-environment (cons (format "PATH=%s:%s" bin (getenv "PATH"))
                                            process-environment))
                 (exec-path (cons bin exec-path)) (manual-program program)
                 (row (assoc "man:demo(1)"
                             (library-manuals-scan (list :directories nil :program program)))))
            (should row)
            (library-ui-tests--with (list row)
              (library-ui-tests--keys "/ demo RET" "RET")
              (library-ui-tests--await "SEE ALSO")
              (should (derived-mode-p 'Man-mode))
              (goto-char (point-min))
              (search-forward "SEE")
              (kill-buffer)
              (should (plist-get (library-item "man:demo(1)") :opened))
              (library-ui)
              (library-ui-tests--keys "/ demo RET" "RET")
              (library-ui-tests--await "SEE ALSO")
              (should (looking-back "SEE" (pos-bol))))))
      (delete-directory bin t))))

;;;; The page of a show

(defconst library-ui-tests--show-parts
  '("Season 0/A.Show.S00E01.Extra.mkv" "Season 1/A.Show.S01E01.One.mkv" "Season 1/A.Show.S01E02.Two.mkv"
    "Season 2/A.Show.S02E01.Three.mkv" "Season 2/A.Show.S02E02.Four.mkv" "Season 10/A.Show.S10E01.Last.mkv"))

(defun library-ui-tests--left (id part time &optional begun)
  "Have the item ID be left in PART, TIME of 100 seconds into it, or be BEGUN."
  (library--write-place `((filename . ,(concat library-scan-mark part)) (time . ,time) (duration . 100) (part . 1) (parts-count . 6)) (library--now) id begun))

(defmacro library-ui-tests--on-show (parts &rest body)
  "BODY on the results that have a show of PARTS, the id of which is ID.
ASKED is what is to be opened last, WANTED says if it still is, and READ, a
list, calls for its parts that wait if it is not nil at first."
  (declare (indent 1) (debug t))
  `(library-ui-tests--with '(("/demo/show/" "A Show" :type series :year 2004) ("/demo/film/" "Film" :type film) ("/demo/other/" "Other" :type series)
                              ("/demo/book/" "Heard" :type audiobook))
     (let ((id (library-ui-tests--id "/demo/show/")) (asked nil) (wanted nil) (read nil) (library-ui-parts--chosen (make-hash-table :test #'equal)))
       (ignore id wanted)
       (cl-letf (((symbol-function 'library-parts-read)
                  (lambda (_ then) (if read (push then read) (funcall then ,parts nil))))
                 ((symbol-function 'library-open)
                  (lambda (id &optional fields _ still) (setq asked (cons id (and fields (list fields))) wanted still))))
         ,@body))))

(defun library-ui-tests--part-link (part) (concat "filename=" (url-hexify-string (concat "./" part))))

(defun library-ui-tests--section (title)
  "What the page says from TITLE, which a count may follow, to the end, its
spaces, and what parts a note from its text, as one."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (concat "^" title "\\(?:  [0-9]+ [a-z]+\\)?$"))
    (replace-regexp-in-string "[\N{NO-BREAK SPACE} ·]+" " " (buffer-substring-no-properties (point) (point-max)))))

(defun library-ui-tests--played-on (id part time)
  "Have PART of the item ID be played for TIME in this window, then go back."
  (let ((player (generate-new-buffer "player")))
    (switch-to-buffer player)
    (romacs--run-window-change-functions)
    (library-ui-tests--left id part time)
    (quit-window t)
    (romacs--run-window-change-functions)
    (set-buffer (window-buffer))))

(ert-deftest library-ui-show-goes-on-and-comes-back ()
  "RET RET goes on where a show was left, a season has its own episodes, and
quitting is back at the show among the results."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui-tests--left id "Season 1/A.Show.S01E02.Two.mkv" 30)
    (library-ui "type:series,film")
    ;; Whole, where a row has room for it.
    (should (string-match-p "A Show .*S1 E2 · 0:30 " (library-ui-results-line (library-item id) (library-ui-results--layout nil 120))))
    (library-ui-tests--keys "M-<" "RET")
    (should-not (derived-mode-p 'library-ui-mode))
    (should (string-match-p "2004 · 3 seasons · 6 episodes" (buffer-string)))
    (should (string-match-p "^▸ S1 E2 Two 0:30 of 1:40$" (library-ui-tests--section "Continue")))
    (library-ui-tests--keys "RET")
    (should (equal asked (list id)))
    ;; By number, the specials last; and of one season alone.
    (should (string-match-p "S1 .*S2 .*S10 .*Specials" (library-ui-tests--section "Seasons")))
    (should (string-match-p "1 One" (library-ui-tests--section "Season 1")))
    (should-not (string-match-p "Three\\|Last" (buffer-string)))
    (library-ui-tests--keys "]")
    (should (string-match-p "1 Three\n.*2 Four" (library-ui-tests--section "Season 2")))
    (should-not (string-match-p "One" (buffer-string)))
    ;; From an episode to one of the season that then shows, its name in sight.
    (library-ui-tests--keys "M->")
    (set-window-start nil (pos-bol) t)
    (library-ui-tests--keys "]")
    (should (string-match-p "\\`Seasons\n" (buffer-substring-no-properties (window-start) (point-max))))
    (library-ui-tests--keys "RET")
    (should (equal (cadr asked) (library-ui-tests--part-link "Season 10/A.Show.S10E01.Last.mkv")))
    (library-ui-tests--keys "]" "RET")
    (should (equal (cadr asked) (library-ui-tests--part-link "Season 0/A.Show.S00E01.Extra.mkv")))
    (should-error (library-ui-tests--keys "]") :type 'user-error)
    (library-ui-tests--keys "q")
    (should (derived-mode-p 'library-ui-mode))
    (should (equal (library-ui-tests--selected) "A Show"))
    ;; The season chosen is remembered, and what is next is selected again.
    (library-ui-tests--keys "e")
    (should (library-ui-tests--section "Specials"))
    (library-ui-tests--keys "RET")
    (should (equal asked (list id)))))

(ert-deftest library-ui-show-says-what-is-done ()
  "What is done on the page or was played meanwhile shows at once."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui "a show")
    (library-ui-tests--keys "RET")
    (should (string-match-p "S1 E1 One" (library-ui-tests--section "Start")))
    (library-ui-tests--keys "d")
    (should (string-match-p "S1 E2 Two" (library-ui-tests--section "Continue")))
    (should (string-match-p "S1 1/2" (library-ui-tests--section "Seasons")))
    ;; Up to the first of the second season, without the specials.
    (library-ui-tests--keys "]" "M->" "p")
    (should (memq 'romacs-ui-accent (ensure-list (get-text-property (string-search "1/2" (buffer-string)) 'face (buffer-string)))))
    (library-ui-tests--keys "D")
    (should (string-match-p "3 done" (buffer-string)))
    (should-not (car (gethash (car library-ui-tests--show-parts) (library-parts-kept (library-item id)))))
    (should (string-match-p "S2 E2 Four" (library-ui-tests--section "Continue")))
    ;; Played on into another season, that one shows, and the part it is in.
    (library-ui-tests--played-on id "Season 10/A.Show.S10E01.Last.mkv" 9)
    (should (string-match-p "S10 E1 Last 0:09 of 1:40" (library-ui-tests--section "Continue")))
    (should (string-match-p "1 Last 0:09 of 1:40" (library-ui-tests--section "Season 10")))
    (library-ui-tests--keys "RET")
    (should (equal (cadr asked) (library-ui-tests--part-link "Season 10/A.Show.S10E01.Last.mkv")))
    (library-ui-tests--keys "C-u D")
    (should-not (string-match-p "done" (buffer-string)))))

(ert-deftest library-ui-show-plays-before-its-episodes-are-read ()
  "A disk that sleeps loses no RET, and one pressed for a page that was left
plays nothing."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (setq read (list #'ignore))
    (library-ui "a show")
    (library-ui-tests--keys "RET" "RET")
    (should (equal asked (list id)))
    (should (funcall wanted))
    (funcall (pop read) library-ui-tests--show-parts nil)
    (should (funcall wanted))
    (library-ui-tests--keys "q")
    (should-not (funcall wanted))))

(ert-deftest library-ui-only-what-has-many-parts-has-a-page ()
  "What is played through goes on at once, and so does a show from Home's cards."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui-tests--left id "Season 1/A.Show.S01E02.Two.mkv" 30)
    (pcase-dolist (`(,query . ,path) '(("type:film" . "/demo/film/") ("type:audiobook" . "/demo/book/")))
      (library-ui query)
      (library-ui-tests--keys "RET")
      (should (equal asked (list (library-ui-tests--id path)))))
    (library-ui-tests--keys "e")
    (should (equal mode-name "Chapters"))
    (library-ui-tests--keys "q")
    (library-ui-tests--keys "^")
    (should (string-match-p "S1 E2 · 0:30 · " (buffer-string)))
    (library-ui-tests--stop "A Show")
    (library-ui-tests--keys "RET")
    (should (equal asked (list id)))
    (library-ui-tests--keys "e")
    (should (library-ui-tests--section "Continue"))))

(defmacro library-ui-tests--playing (id path part time &rest body)
  "BODY while a player plays PART, a variable, of the item ID at PATH, at TIME.
In it (tells) has the player say so, which is saved, and (closes) ends it."
  (declare (indent 4) (debug t))
  `(with-temp-buffer
     (setq major-mode 'romacs-media-mode library--item (cons ,id ,path))
     (setq-local bookmark-make-record-function
                 (lambda () `("x" (filename . ,(concat ,path ,part)) (time . ,,time) (duration . 1000))))
     (let ((player (current-buffer)))
       (cl-flet ((tells () (with-current-buffer player (library--reported ,time 1000 nil)) (library-save-all))
                 (closes () (with-current-buffer player (library--closed))))
         (ignore #'closes)
         (with-current-buffer (window-buffer) ,@body)))))

;; Defects: the page says a length, or to continue, of what plays; what is saved
;; as it plays on takes back that it was marked.
(ert-deftest library-ui-show-says-what-plays ()
  "And where that is, from the first the player told to when it is closed.  What
is marked done meanwhile stays so until it is started again."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (let ((one "Season 1/A.Show.S01E01.One.mkv") (two "Season 1/A.Show.S01E02.Two.mkv") (time 0))
      (cl-flet ((next (title) (car (string-lines (library-ui-tests--section title) t)))
                (done-p () (library-parts-finished-p (gethash one (library-parts-kept (library-item id))))))
        (library-ui "a show")
        (library-ui-tests--playing id "/demo/show/" one time
          (library-ui-tests--keys "RET")
          (should (equal (next "Start") "▸ S1 E1 One"))
          (tells)
          (should (equal (next "Playing") "▸ S1 E1 One 0:00 of 16:40"))
          (should (string-match-p "1 One 0:00 of 16:40$" (library-ui-tests--section "Season 1")))
          ;; Back at the page, before that is saved.
          (let* ((page (selected-window)) (other (split-window)))
            (cl-flet ((goes (window) (select-window window) (romacs--run-window-change-functions)))
              (goes other)
              (setq time 65)
              (with-current-buffer player (library--reported time 1000 nil))
              (goes page)))
          (delete-other-windows)
          (should (equal (next "Playing") "▸ S1 E1 One 1:05 of 16:40"))
          ;; Beside it, once it says another time than is told by ten seconds.
          (library-ui-tests--keys "M->")
          (pcase-dolist (`(,at . ,told) '((74.9 . "1:05") (75 . "1:15") (84 . "1:15") (20 . "0:20") (65 . "1:05")))
            (setq time at)
            (with-current-buffer player (library--reported time 1000 nil))
            (should (equal (next "Playing") (format "▸ S1 E1 One %s of 16:40" told)))
            (should (string-match-p (format "1 One %s of 16:40$" told) (library-ui-tests--section "Season 1"))))
          (should (equal (romacs-page-selected-name) (list 'parts two)))
          (library-ui-tests--keys "M->" "p" "d")
          (dolist (at '(147 300))
            (setq time at)
            (tells)
            (should (done-p)))
          (should (equal (next "Playing") "▸ S1 E1 One 5:00 of 16:40"))
          (library-ui-tests--keys "g" "M-<" "RET")
          (should (equal (cadr asked) (library-ui-tests--part-link one)))
          (closes)
          (should (equal (next "Continue") "▸ S1 E2 Two"))
          ;; It is started again, and the player goes on by itself.
          (tells)
          (should-not (done-p))
          (library-part-done id (list one))
          (setq one two time 5)
          (tells)
          (should (equal (next "Playing") "▸ S1 E2 Two 0:05 of 16:40"))
          (closes)
          (should (equal (next "Continue") "▸ S1 E2 Two 0:05 of 16:40")))))))

;; Defect: the selection goes to an episode as the player goes on to the next.
(ert-deftest library-ui-what-to-go-on-with-stays-selected ()
  "Whichever episode that is, and in what season."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (let ((part "Season 1/A.Show.S01E01.One.mkv") (time 30))
      (library-ui "a show")
      (library-ui-tests--playing id "/demo/show/" part time
        (tells)
        (library-ui-tests--keys "RET")
        (dolist (next '("Season 1/A.Show.S01E02.Two.mkv" "Season 2/A.Show.S02E01.Three.mkv"))
          (library-part-done id (list part))
          (setq part next time (1+ time))
          (tells)
          (should (equal library-ui-parts--next next))
          (should (equal (romacs-page-selected-name) '(next next))))))))

;; Defect: what is marked as the folder is read is marked later, over what was
;; done meanwhile, or by a list that is not the folder's.
(ert-deftest library-ui-marking-up-to-here-refuses-while-the-folder-is-read ()
  "It marks nothing then or later.  One row alone needs no folder."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (cl-flet ((done () (cl-loop for part being the hash-keys of (library-parts-kept (library-item id)) using (hash-values facts)
                                when (car facts) collect part)))
      (let* ((one "Season 1/A.Show.S01E01.One.mkv") (two "Season 1/A.Show.S01E02.Two.mkv")
             (all (list one two "Season 2/A.Show.S02E01.Three.mkv" "Season 2/A.Show.S02E02.Four.mkv")))
        (library-ui-tests--left id two 30)
        (setq read (list #'ignore))
        (library-ui "a show")
        (library-ui-tests--keys "RET")
        (dolist (key '("D" "C-u D")) (should-error (library-ui-tests--keys key) :type 'user-error))
        (library-ui-tests--keys "d" "q" "RET")
        (should-error (library-ui-tests--keys "D") :type 'user-error)
        (dotimes (_ 2) (funcall (pop read) library-ui-tests--show-parts nil))
        (should (equal (done) (list two)))
        ;; Of the season after it: that and the one before.
        (library-ui-tests--keys "M->" "D")
        (should (equal (sort (done)) all))
        ;; Known from before, it still may be old while it is read again.
        (library-ui-tests--keys "g")
        (should-error (library-ui-tests--keys "C-u D") :type 'user-error)
        (funcall (pop read) nil "The disk is asleep")
        (should-error (library-ui-tests--keys "C-u D") :type 'user-error)
        (should (equal (sort (done)) all))))))

;; Defect: the player opens in a window that was selected meanwhile.
(ert-deftest library-ui-show-plays-in-the-window-it-was-asked-in ()
  "Of two of one page, before the folder is read too, or not at all."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (setq read (list #'ignore))
    (library-ui "a show")
    (library-ui-tests--keys "RET")
    (let* ((first (selected-window)) (second (split-window)))
      (library-ui-tests--keys "RET")
      (select-window second)
      (should (eq (funcall wanted) first))
      (funcall (pop read) library-ui-tests--show-parts nil)
      (should (eq (funcall wanted) first))
      (delete-window first)
      (should-not (funcall wanted)))))

;; Defect: a player that was given up takes the place of what is shown since.
(ert-deftest library-ui-show-left-plays-no-more ()
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui "type:series")
    (library-ui-tests--keys "RET" "RET")
    (should (funcall wanted))
    (library-ui-tests--keys "q")
    (should-not (funcall wanted))
    ;; Come back to it is still given up, and what is asked for then is not.
    (library-ui-tests--keys "RET")
    (should-not (funcall wanted))
    (library-ui-tests--keys "RET")
    (should (funcall wanted))
    (switch-to-buffer "*Library*")
    (should-not (funcall wanted))))

;; Defect: the page says for ever that it reads, or fails in the callback.
(ert-deftest library-ui-show-that-is-removed-says-so ()
  (library-ui-tests--on-show library-ui-tests--show-parts
    (setq read (list #'ignore))
    (library-ui "a show")
    (library-ui-tests--keys "RET")
    (library--do "DELETE FROM items WHERE id = ?" id)
    (funcall (pop read) nil "It is no longer there")
    (should (string-match-p "\\`A Show\n+.*no longer in the Library\n*\\'" (buffer-string)))
    (dolist (key '("RET" "D" "g")) (ignore-errors (library-ui-tests--keys key)))
    (should-not asked)
    (library-ui-tests--keys "q")
    (should (derived-mode-p 'library-ui-mode))))

;; Defect: each paint of the page asks the database.
(ert-deftest library-ui-show-header-reads-nothing ()
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui "a show")
    (library-ui-tests--keys "RET")
    (cl-letf (((symbol-function 'library--database) (lambda () (error "Asked"))))
      (let ((header (library-ui-parts--header)))
        (should (string-match-p "RET play · \\[ \\] season · d done" header))))))

;; Defect: a screen or a card that says a finished episode is where one goes on.
(ert-deftest library-ui-a-finished-part-has-a-mark-and-no-time ()
  (library-ui-tests--on-show library-ui-tests--show-parts
    (cl-flet ((row (id) (library-ui-results-line (library-item id) (library-ui-results--layout nil 120))))
      (let ((part "Season 1/A.Show.S01E02.Two.mkv") (film (library-ui-tests--id "/demo/film/"))
            (mark (library-ui--icon 'library-done)))
        (library-ui-tests--left id part 95)
        (library-part-done id (list part))
        (should (string-match-p (concat "S1 E2 " (regexp-quote mark) " +2004") (row id)))
        (library-ui)
        (should (string-match-p (concat "S1 E2 " (regexp-quote mark) " · ") (buffer-string)))
        (should (equal (substring-no-properties (library-ui-preview--place (library-item id))) "Finished S1 E2"))
        ;; Started again it has a time, and so has the one file of a film, which goes on there.
        (library-ui-tests--left id part 0 'begun)
        (library-ui-tests--left id part 20)
        (should (string-match-p "S1 E2 · 0:20" (row id)))
        ;; That it was done is not forgotten: the page has both.
        (library-ui-parts id)
        (set-buffer (window-buffer))
        (should (string-match-p "· 1 done" (buffer-string)))
        (should (string-match-p (concat "^" (regexp-quote mark) " +2 Two 0:20 of 1:40") (library-ui-tests--section "Season 1")))
        (should (string-match-p "S1 E2 Two 0:20" (library-ui-tests--section "Continue")))
        (library--write-place `((filename . ,(concat library-scan-mark "Film.mkv")) (time . 95) (duration . 100)) (library--now) film)
        (library-part-done film '("Film.mkv"))
        (should (string-match-p "1:35 of 1:40" (row film)))))))

;; Defect: the player of another window is shown twice, and the page is gone.
(ert-deftest library-ui-show-beside-a-player-plays-there ()
  "In the one that has this show, if there are more, and else in its own place."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (cl-flet ((player (id) (with-current-buffer (generate-new-buffer "player")
                             (setq major-mode 'romacs-media-mode library--item (cons id "/demo/"))
                             (current-buffer))))
      (library-ui "a show")
      (library-ui-tests--keys "RET" "RET")
      (should (eq (funcall wanted) (selected-window)))
      (let ((this (split-window-right)) (other (split-window-below)))
        (set-window-buffer other (player "another"))
        (should (eq (funcall wanted) other))
        (set-window-buffer this (player id))
        (should (eq (funcall wanted) this))))))

;; Defect: a long name takes two rows, or hides where the episode was left.
(ert-deftest library-ui-show-has-a-row-for-each-episode ()
  "As long as its narrowest window has room for, at any size of its text."
  (let ((long "Season 1/A.Show.S01E01.The.One.With.A.Name.That.Goes.On.And.On.Until.No.Window.Has.Room.For.All.Of.It.mkv"))
    (library-ui-tests--on-show (list long)
      (library-ui-tests--left id long 30)
      (library-ui "a show")
      (library-ui-tests--keys "RET")
      ;; A column is a pixel here, and the room beside a row is in pixels.
      (cl-letf* ((wide 0) ((symbol-function 'window-body-width) (lambda (&rest _) wide)))
        (pcase-dolist (`(,room . ,row) '((120 . "The One With A Name.*All Of It 0:30 of 1:40") (50 . "The One [^\n]*[^ ]… 0:30 of 1:40")
                                  (46 . "The One [^\n]*[^ ]… 0:30") (43 . "The One [^\n]*[^ ]… 0:30") (40 . "The One [^\n]*[^ ]… 0:30") (120 . "All Of It 0:30")))
          (setq wide (+ 68 room))
          (run-hook-with-args 'window-size-change-functions (selected-window))
          (should (string-match-p row (library-ui-tests--section "Episodes")))
          ;; A show of one season does not tell that.
          (dolist (section '("Episodes" "Continue"))
            (let ((line (car (string-lines (library-ui-tests--section section) t))))
              (should (string-match-p "1 The One .* 0:30 of 1:40\\'" line))
              (should-not (string-search "S1" line))
              (should (<= (string-width line) room)))))))))

;; Defect: a season of few episodes has their names elsewhere than the others.
(ert-deftest library-ui-show-has-names-in-one-column ()
  (library-ui-tests--on-show (cons "Season 0/A.Show.S00E01.Name.mkv" (cl-loop for n from 1 to 10 collect (format "Season 1/A.Show.S01E%02d.Name.mkv" n)))
    (library-ui "a show")
    (library-ui-tests--keys "RET" "M->")
    (cl-flet ((column () (save-excursion (goto-char (point-min)) (re-search-forward "^Season\\|^Specials") (re-search-forward " Name") (current-column))))
      (let ((first (column)))
        (library-ui-tests--keys "]")
        (should (library-ui-tests--section "Specials"))
        (should (= (column) first))))))

;; Defect: beside the player that finished an episode, a screen still says it plays.
(ert-deftest library-ui-screens-in-sight-follow-a-player ()
  "Without what it was, a bar."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (let ((part "Season 1/A.Show.S01E02.Two.mkv"))
      (library-ui-tests--left id part 85)
      (dolist (text '("type:series" nil))
        (library-part-done id (list part) t)
        (library-ui text)
        (should (string-search "S1 E2 · 1:25" (buffer-string)))
        (library-part-done id (list part))
        (library-ui-tests--settle)
        (should-not (string-search "S1 E2 · 1:25" (buffer-string)))
        (should (string-search "S1 E2" (buffer-string))))
      (should-not (library-ui--progress (library-item id))))))

(ert-deftest library-ui-show-has-the-size-of-the-results ()
  "It opens at theirs, and one it was given there is theirs once it is left."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui "type:series")
    (text-scale-set 2)
    (library-ui-tests--keys "RET")
    (should (= (romacs-ui-zoom) 2))
    (text-scale-set 3)
    (library-ui-tests--keys "q")
    (should (derived-mode-p 'library-ui-mode))
    (should (equal (library-ui-tests--selected) "A Show"))
    (should (= (romacs-ui-zoom) 3))
    ;; Changed in the results meanwhile, that stays; and it opens as they are.
    (library-ui-tests--keys "RET")
    (with-current-buffer "*Library*" (text-scale-set 0))
    (library-ui-tests--keys "q")
    (should (= (romacs-ui-zoom) 0))
    (library-ui-tests--keys "RET")
    (should (= (romacs-ui-zoom) 0))))

;; Defect: a window split off the page's shows the player twice once it quits.
(ert-deftest library-ui-show-goes-back-from-any-window ()
  "To what it was opened from, also where that never was."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui "a show")
    (library-ui-tests--keys "RET")
    (let* ((first (selected-window)) (second (split-window)))
      (switch-to-buffer (generate-new-buffer "player"))
      (select-window second)
      (library-ui-tests--keys "q")
      (should (derived-mode-p 'library-ui-mode))
      (should (equal (buffer-name (window-buffer first)) "player")))))

(ert-deftest library-ui-show-comes-back-after-a-restart ()
  "With its season and episode, once they are read, and as it was until then."
  (library-ui-tests--on-show library-ui-tests--show-parts
    (library-ui "a show")
    (library-ui-tests--keys "RET" "]" "M->")
    (let ((saved (read (prin1-to-string (funcall desktop-save-buffer nil)))) (restored nil))
      (clrhash library-ui-parts--chosen)
      (setq read (list #'ignore) restored (library-ui-tests--restart saved))
      (library-ui-tests--show restored)
      (set-buffer restored)
      (should (equal (funcall desktop-save-buffer nil) saved))
      (funcall (pop read) library-ui-tests--show-parts nil)
      (library-ui-tests--keys "RET")
      (should (equal (cadr asked) (library-ui-tests--part-link "Season 2/A.Show.S02E02.Four.mkv")))
      (should (equal (funcall desktop-save-buffer nil) saved))
      ;; One not shown since is the show's page, with its season, and no other is made.
      (clrhash library-ui-parts--chosen)
      (setq read nil restored (library-ui-tests--restart saved))
      (library-ui "a show")
      (library-ui-tests--keys "RET")
      (should (eq (current-buffer) restored))
      (should (library-ui-tests--section "Season 2")))))

;; Defect: after a jump to the end the results are counted from a page's again.
(ert-deftest library-ui-a-count-does-not-go-back ()
  (library-ui-tests--with (library-ui-tests--books 400)
    (let ((romacs-list-rows--walk 50) (counts nil))
      (library-ui-tests--keys "/ book RET")
      (library-ui--redraw)
      (cl-letf* ((drawn (symbol-function 'library-ui-results-count))
                 ((symbol-function 'library-ui-results-count) (lambda (&rest args) (let ((said (apply drawn args))) (when said (push said counts)) said))))
        (romacs-list-rows-last)
        (library-ui-tests--settle)
        (romacs-list-rows-grow))
      (let ((ns (mapcar (lambda (said) (string-to-number said)) (reverse counts))))
        (should (equal ns (sort (copy-sequence ns) #'<)))
        (should (equal (car counts) "400 results"))
        (should-not (seq-find (lambda (said) (and (string-search "400" said) (string-search "+" said))) counts))))))

(defun library-ui-tests--search-snapshot ()
  "Capture current search minibuffer text, offset, candidates, and whether
point lies strictly after every drawn chip overlay."
  (romacs-complete--update)
  (let* ((start (minibuffer-prompt-end))
         (pt (point))
         (outside-chips (cl-every (lambda (ov)
                                    (or (not (overlay-get ov 'after-string))
                                        (> pt (overlay-end ov))))
                                  romacs-ui-field--overlays)))
    (list (minibuffer-contents-no-properties) (- pt start)
          (append romacs-complete--candidates nil) outside-chips)))

(ert-deftest library-ui-search-term-completion-adds-space-naturally ()
  "Library search completion adds trailing spaces for finished values, drills
into field prefixes, respects delimiters and quoting, and matches single-match
`library-ui-search--try'."
  (library-ui-tests--with '(("demo:book" "Book One" :type book :source "My Books")
                            ("demo:series" "Show One" :type series :source "x)Notes:")
                            ("demo:film" "Film One" :type film :source "Shelf"))
    (let ((snaps nil))
      (unwind-protect
          (cl-letf (((symbol-function 'frame-creation-function) #'romacs--create-frame))
            (romacs-complete-mode 1)
            (minibuffer-with-setup-hook
                (:append (lambda ()
                           (local-set-key [f5] (lambda () (interactive)
                                                 (push (library-ui-tests--search-snapshot) snaps)))))
              ;; ty TAB -> "type:" (no space, values offered); se TAB -> "type:series " (outside chip, prefixes offered); RET submits trimmed.
              (library-ui-tests--keys "/ ty TAB <f5> se TAB <f5> RET")
              (should (equal (library-ui--screen-text library-ui--now) "type:series"))
              ;; DEL after "type:series " deletes only the space.
              (library-ui-tests--keys "/ C-a C-k ty TAB se TAB DEL <f5> C-g")
              ;; Comma list: at EOL adds space; before ,film keeps no space and point before comma.
              (library-ui-tests--keys "/ C-a C-k type:book,se TAB <f5> C-g")
              (library-ui-tests--keys "/ C-a C-k type:b,film C-b C-b C-b C-b C-b TAB <f5> C-g")
              ;; Quoted source with spaces -> space outside closing quote; source ending in `:' gets space.
              (library-ui-tests--keys "/ C-a C-k in:\"my TAB <f5> C-g")
              (library-ui-tests--keys "/ C-a C-k in:x) TAB <f5> C-g")
              ;; Prefix attached to quote gets no space; trailing whitespace advances without doubling.
              (library-ui-tests--keys "/ C-a C-k \"hello\"ty TAB <f5> C-g")
              (library-ui-tests--keys "/ C-a C-k type:se SPC C-b TAB <f5> C-g")
              ;; <down> RET on prefix stays open and drills into values.
              (library-ui-tests--keys "/ C-a C-k ty <down> RET <f5> se <down> RET")
              (should (equal (library-ui--screen-text library-ui--now) "type:series"))))
        (romacs-complete-mode -1))
      (pcase-let ((`(,after-ty ,after-se ,after-del ,comma-eol ,comma-mid
                     ,quoted-src ,colon-src ,attached-prefix ,trail-space ,ret-drill)
                   (nreverse snaps)))
        (should (equal (take 2 after-ty) '("type:" 5)))
        (should (member "series" (nth 2 after-ty)))
        (should (equal (take 2 after-se) '("type:series " 12)))
        (should (nth 3 after-se))
        (should (member "tag:" (nth 2 after-se)))
        (should (equal (take 2 after-del) '("type:series" 11)))
        (should (equal (take 2 comma-eol) '("type:book,series " 17)))
        (should (equal (take 2 comma-mid) '("type:book,film" 9)))
        (should (equal (take 2 quoted-src) '("in:\"My Books\" " 14)))
        (should (equal (take 2 colon-src) '("in:x)Notes: " 12)))
        (should (equal (take 2 attached-prefix) '("\"hello\"type:" 12)))
        (should (equal (take 2 trail-space) '("type:series " 12)))
        (should (equal (take 2 ret-drill) '("type:" 5)))
        (should (member "series" (nth 2 ret-drill))))
      ;; Single-match `library-ui-search--try' agrees with `romacs-complete-insert'.
      (pcase-dolist (`(,text ,at ,expected)
                     '(("ty" 2 ("type:" . 5))
                       ("type:se" 7 ("type:series " . 12))
                       ("type:b,film" 6 ("type:book,film" . 9))
                       ("type:se " 7 ("type:series " . 12))
                       ("in:x)" 5 ("in:x)Notes: " . 12))
                       ("\"hello\"ty" 9 ("\"hello\"type:" . 12))))
        (should (equal (library-ui-search--try text #'library-ui-search--table nil at) expected))))))

;; Defect: a nested search overwrites the global `library-ui-search--asked'
;; cache so returning to the outer search misclassifies a field prefix on RET.
(ert-deftest library-ui-search-prefix-drill-survives-nested-search ()
  (library-ui-tests--with '(("demo:book" "Book One" :type book :source "Shelf")
                            ("demo:series" "Show One" :type series :source "Shelf"))
    (let ((enable-recursive-minibuffers t) (two (split-window-below)) (after-drill nil))
      (unwind-protect
          (cl-letf (((symbol-function 'frame-creation-function) #'romacs--create-frame))
            (romacs-complete-mode 1)
            (minibuffer-with-setup-hook
                (:append (lambda ()
                           (local-set-key [f5] (lambda () (interactive) (romacs-complete--update)))
                           (local-set-key [f6] (lambda () (interactive)
                                                 (with-selected-window two
                                                   (library-ui-tests--keys "/ type:b <f5> C-g"))))
                           (local-set-key [f7] (lambda () (interactive)
                                                 (setq after-drill (library-ui-tests--search-snapshot))))))
              (library-ui-tests--keys "/ ty <f5> <f6> <down> RET <f7> se <down> RET C-g")))
        (romacs-complete-mode -1))
      (should (equal (take 2 after-drill) '("type:" 5)))
      (should (member "series" (nth 2 after-drill)))
      (should (equal (library-ui--screen-text library-ui--now) "type:series")))))

;; Defect: completing a value whose spelling matches a field prefix (e.g. a
;; source named `type:') leaves `romacs-complete--lock-candidate' locked on the
;; next field list so RET drills into `type:' instead of submitting the query.
(ert-deftest library-ui-search-value-matching-prefix-clears-selection-lock ()
  (library-ui-tests--with '(("demo:book" "Book One" :type book :source "type:"))
    (let ((after-tab nil))
      (unwind-protect
          (cl-letf (((symbol-function 'frame-creation-function) #'romacs--create-frame))
            (romacs-complete-mode 1)
            (minibuffer-with-setup-hook
                (:append (lambda ()
                           (local-set-key [f5] (lambda () (interactive)
                                                 (romacs-complete--update)
                                                 (setq after-tab (list (minibuffer-contents-no-properties)
                                                                       romacs-complete--index
                                                                       romacs-complete--lock-candidate))))))
              (library-ui-tests--keys "/ in:t <down> TAB <f5> RET C-g")))
        (romacs-complete-mode -1))
      (should (equal after-tab '("in:type: " -1 nil)))
      (should (equal (library-ui--screen-text library-ui--now) "in:type:")))))

(provide 'library-ui-tests)
;;; library-ui-tests.el ends here
