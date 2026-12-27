;;; romacs-page-tests.el --- A screen written as a list of what is on it  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A page of invented items: that its text is the same in any window, what a
;; change writes, where windows are after it, and what is selected.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-page)

(defun romacs-page-tests--rows (&rest items)
  "The section `days' of ITEMS, each (ID . NOTE)."
  (romacs-page-section 'days "Days" 'rows
                       (mapcar (pcase-lambda (`(,id . ,note)) (romacs-page-item id (format "Day %s" id) :note note)) items)))

(defun romacs-page-tests--chips (&rest names)
  "The section `trees' of NAMES, which it says when there are none."
  (romacs-page-section 'trees "Trees" 'chips (mapcar (lambda (name) (romacs-page-item name name :note "7")) names) :empty "No trees"))

(defun romacs-page-tests--tiles (kind &rest items)
  "The section KIND, `cards' or `links', of ITEMS, each (ID NOTE [PROGRESS]).
It has two more."
  (romacs-page-section kind "Tiles" kind
                       (mapcar (pcase-lambda (`(,id ,note . ,far)) (romacs-page-item id (format "Path %s" id) :note note :progress (car far))) items)
                       :count (+ 2 (length items)) :more 'all))

(defun romacs-page-tests--page (&rest sections)
  "A field and a line under it, then SECTIONS."
  (cons (romacs-page-section 'find nil 'field (list (romacs-page-item '(find) "Find a day") (romacs-page-item 'sum "3 days" :action nil)))
        sections))

(defmacro romacs-page-tests--with (sections &rest body)
  "Run BODY in a buffer that shows the page of SECTIONS in the one window."
  (declare (indent 1))
  `(save-window-excursion
     (delete-other-windows)
     (with-temp-buffer
       (special-mode)
       (romacs-page-mode)
       (switch-to-buffer (current-buffer))
       (romacs-page-show ,sections)
       ,@body)))

;; Defect: a box in a box, where one item is all there is.
(ert-deftest romacs-page-outlines-an-only-row-as-its-card ()
  (romacs-page-tests--with (list (romacs-page-tests--rows '(1)) (romacs-page-tests--chips "ash"))
    (cl-flet ((radii () (mapcar (lambda (box) (plist-get (cdr box) :radius)) (let ((box (get-text-property (point) 'romacs-block))) (if (eq (car box) 'romacs-block) (list box) box))))
              (selected () (plist-get (cdr (overlay-get (seq-find (lambda (overlay) (overlay-get overlay 'romacs-block)) (overlays-at (point))) 'romacs-block)) :radius)))
      (should (equal (delq nil (radii)) (list (selected))))
      (romacs-page-replace (romacs-page-tests--rows '(1) '(2)))
      (should (= (length (delq nil (radii))) 2)))))

;; Defect: in a light theme the chosen chip has all but the page's own colour.
(ert-deftest romacs-page-outlines-a-chosen-chip ()
  (romacs-page-tests--with (list (romacs-page-section 'trees "Trees" 'chips (list (romacs-page-item "ash" "ash") (romacs-page-item "elm" "elm" :tone 'accent))))
    (cl-flet ((edge (name)
                (goto-char (point-min)) (search-forward name)
                ;; The chip's own box is the innermost.
                (let ((box (get-text-property (1- (point)) 'romacs-block)))
                  (plist-get (cdr (if (eq (car box) 'romacs-block) box (car (last box)))) :edge))))
      (should-not (edge "ash"))
      (should (edge "elm")))))

(defun romacs-page-tests--boxes ()
  "The selected items as they show: ((WINDOW NAME MARK) ...).
MARK is the bar of a row in a card, or whether another is outlined."
  (cl-loop for overlay in (sort (overlays-in (point-min) (point-max)) :key #'overlay-start)
           for box = (cdr (overlay-get overlay 'romacs-block))
           when (eq (plist-get box :motion) 'selection)
           collect (list (overlay-get overlay 'window) (plist-get box :id) (or (plist-get box :rail) (plist-get box :edge)))))

(ert-deftest romacs-page-explicit-view-wins-on-return ()
  (romacs-page-tests--with (list (romacs-page-tests--chips "ash" "elm"))
    (romacs--run-window-change-functions)
    (romacs-page-goto 'trees "elm")
    (let ((page (current-buffer)) (view (romacs-page-view (selected-window))))
      (romacs-page-first)
      (switch-to-buffer "*scratch*")
      (romacs--run-window-change-functions)
      (switch-to-buffer page)
      (romacs-page-view-back (selected-window) view)
      (romacs--run-window-change-functions)
      (should (equal (romacs-page-selected-name) '(trees "elm"))))))

(ert-deftest romacs-page-return-stays-inside-a-shorter-chip ()
  (cl-flet ((tags (count) (list (romacs-page-section 'tags nil 'chips
                                                       (list (romacs-page-item 'mid "mid" :note count) (romacs-page-item 'work "work"))))))
    (romacs-page-tests--with (tags "1.0k")
      (romacs--run-window-change-functions)
      (goto-char (1- (search-forward "1.0k")))
      (let ((page (current-buffer)))
        (switch-to-buffer "*scratch*")
        (romacs--run-window-change-functions)
        (with-current-buffer page (romacs-page-show (tags "1")))
        (switch-to-buffer page)
        (romacs--run-window-change-functions)
        (should (equal (romacs-page-selected-name) '(tags mid)))))))

(ert-deftest romacs-page-late-item-wins-over-a-pending-return ()
  (romacs-page-tests--with (list (romacs-page-tests--tiles 'cards '(1 "One") '(2 "Two")))
    (romacs--run-window-change-functions)
    (let ((page (current-buffer)))
      (switch-to-buffer "*scratch*")
      (romacs--run-window-change-functions)
      (switch-to-buffer page)
      (romacs-page-goto-from (romacs-page-places) 'cards 2)
      (romacs--run-window-change-functions)
      (should (equal (romacs-page-selected-name) '(cards 2))))))

(ert-deftest romacs-page-cards-truncate-only-fractional-percentages ()
  (romacs-page-tests--with (list (romacs-page-tests--tiles 'cards '(1 "" 0.29) '(2 nil 0.57) '(3 nil 0.58) '(4 nil 0.299)))
    (should (string-search "Path 1 29%\nPath 2 57%\nPath 3 58%\nPath 4 29%" (buffer-string)))))

(ert-deftest romacs-page-link-margin-follows-fractional-zoom ()
  (let ((links (list (romacs-page-tests--tiles 'links '(1 "1")))))
    (romacs-page-tests--with links
      (let ((romacs-ui-spaces (cons '(l . 17) romacs-ui-spaces)))
        (romacs-page-show links)
        (let ((box (get-text-property (romacs-page-goto 'links 1) 'romacs-block)))
          (should (= (car (plist-get (cdr box) :pad)) (romacs-ui-tiles-margin 'link))))))))

(ert-deftest romacs-page-last-tile-ends-the-page ()
  (romacs-page-tests--with (list (romacs-page-section 'links nil 'links (list (romacs-page-item 1 "One") (romacs-page-item 2 "Two"))))
    (romacs-page-last)
    (should (equal (romacs-page-selected-name) '(links 2)))
    (should (eq (char-before (point-max)) ?o))))

;;;; What is written

;; Defect: a layout for one window, the narrowest or the first found.
(ert-deftest romacs-page-is-the-same-text-in-any-window ()
  (let ((page (lambda () (romacs-page-tests--page (romacs-page-tests--rows '(1 . "a long note, of more words than there is room for") '(2))
                                                  (apply #'romacs-page-tests--chips (mapcar (lambda (n) (format "tree %d" n)) (number-sequence 1 30)))
                                                  (apply #'romacs-page-tests--tiles 'links (mapcar (lambda (n) (list n "12")) (number-sequence 1 30)))
                                                  (romacs-page-tests--tiles 'cards '(1 "a long note, of more words than there is room for" 0.4) '(2 "3 h") '(3 nil))))))
    (romacs-page-tests--with (funcall page)
      (let ((whole (buffer-string)))
        (split-window-right 20)
        (let ((inhibit-read-only t)) (erase-buffer))
        (romacs-page-show (funcall page))
        (should (equal-including-properties whole (buffer-string)))))))

;; Defects: a count that comes ends the run of its tiles, which are told apart by
;; `eq', and those after it begin a row; or it has all of the run drawn anew.
(ert-deftest romacs-page-tiles-stay-one-run-as-a-count-comes ()
  (dolist (kind '(links cards))
    (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--tiles kind '(1 "17") '(2 "…") '(3 "3")))
      (let ((changes nil))
        (add-hook 'after-change-functions (lambda (beg end gone) (push (list (buffer-substring-no-properties beg end) gone) changes)) nil t)
        (let ((drawn 0))
          (cl-letf* ((title (symbol-function 'romacs-page--title)) ((symbol-function 'romacs-page--title) (lambda (&rest item) (cl-incf drawn) (apply title item))))
            (romacs-page-replace (romacs-page-tests--tiles kind '(1 "17") '(2 "8") '(3 "3"))))
          (should (= drawn 1)))
        (should (equal (sort changes :key #'cadr) '(("8" 0) ("" 1)))))
      (let* ((beg (text-property-not-all (point-min) (point-max) 'romacs-tiles nil)) (end (next-single-property-change beg 'romacs-tiles nil (point-max))))
        (should (= (how-many "Path" beg end) 3))
        (should (save-excursion (goto-char beg) (search-forward "+2 more" end t)))
        (should-not (text-property-not-all end (point-max) 'romacs-tiles nil))))))

;; Defect: to what more there is, as many keys as there are rows and columns.
(ert-deftest romacs-page-goes-to-the-ends-of-a-section ()
  (romacs-page-tests--with (list (romacs-page-tests--tiles 'links '(1 "17") '(2 "8") '(3 "3")) (romacs-page-tests--chips "ash" "elm"))
    (cl-flet ((go (keys) (execute-kbd-macro (kbd keys)) (romacs-page-selected-name)))
      (should (equal (go "TAB C-e") '(links (more))))
      (should (equal (go "C-e") '(links (more))))
      (should (equal (go "C-a") '(links 1)))
      (should (equal (go "C-a") '(links 1))))))

(ert-deftest romacs-page-card-keeps-its-progress-when-selected ()
  (romacs-page-tests--with (list (romacs-page-tests--tiles 'cards '(1 "Book" 0.42) '(2 "Film")))
    (dolist (id '(1 2))
      (let* ((at (romacs-page-goto 'cards id))
             (resting (car (last (get-text-property at 'romacs-block))))
             (selected (seq-some (lambda (overlay) (overlay-get overlay 'romacs-block)) (overlays-at at))))
        (should (eq (plist-get (cdr selected) :motion) 'selection))
        (dolist (box (list resting selected))
          (if (= id 1)
              (should (equal (plist-get (cdr box) :rule) '(romacs-ui-accent . 0.42)))
            (should-not (plist-member (cdr box) :rule))))))))

;; Defects: a link whose name takes the room of its count; a card that is cut
;; and says nowhere what it is; how far it is, only as a light.
(ert-deftest romacs-page-tiles-say-all-of-what-they-cut ()
  (let ((name "Οδηγίες πλοήγησης για τα παράκτια νερά των βόρειων νησιών"))
    (romacs-page-tests--with (list (romacs-page-section 'links nil 'links (list (romacs-page-item 1 name :note "1,200")))
                                   (romacs-page-section 'cards nil 'cards (list (romacs-page-item 2 name :note "S1 E4" :progress 0.417))))
      (goto-char (point-min))
      (should (looking-at-p "Οδηγίες .*…  1,200$"))
      (should (<= (- (pos-eol) (pos-bol)) (plist-get (alist-get 'link romacs-ui-tile-kinds) :columns)))
      (should (string-search name (get-text-property (point) 'help-echo)))
      (forward-line)
      (should (looking-at-p (concat name " 41% · S1 E4$")))
      (should (string-search name (get-text-property (point) 'help-echo))))))

;; Defect: a line break in what a file or a site calls something makes two items
;; of it, one with no name.
(ert-deftest romacs-page-has-one-line-for-an-item ()
  (dolist (kind '(field chips cards links rows))
    (cl-flet ((page (text note icon) (list (romacs-page-section kind "Kind" kind (list (romacs-page-item 1 text :note note :icon icon :help "What it is"))))))
      (let ((plain (romacs-page-tests--with (page "Two lines" "1 2" "*") (buffer-string))))
        (should (equal-including-properties plain (romacs-page-tests--with (page "Two\r\n\tlines\n" "1\u20282" "*\n") (buffer-string))))))))

;; Defect: a page drawn anew for one number.
(ert-deftest romacs-page-writes-only-what-differs ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1 . "17") '(2 . "3")) (romacs-page-tests--chips "ash" "elm"))
    (let ((changes nil))
      (add-hook 'after-change-functions (lambda (beg end gone) (push (list (buffer-substring-no-properties beg end) gone) changes)) nil t)
      (romacs-page-replace (romacs-page-tests--rows '(1 . "17") '(2 . "3")))
      (should-not changes)
      (romacs-page-replace (romacs-page-tests--rows '(1 . "19") '(2 . "3")))
      (should (equal (sort changes :key #'cadr) '(("9" 0) ("" 1))))
      ;; Items come, go and move in their places, and it is the text of a page drawn so.
      (dolist (names '(("ash" "oak" "elm") ("elm" "ash") nil ("fir") ("oak" "fir" "ash")))
        (romacs-page-replace (apply #'romacs-page-tests--chips names))
        (let ((text (buffer-string)))
          (with-temp-buffer
            (romacs-page-show (romacs-page-tests--page (romacs-page-tests--rows '(1 . "19") '(2 . "3")) (apply #'romacs-page-tests--chips names)))
            (should (equal-including-properties text (buffer-string)))))))))

(ert-deftest romacs-page-reads-as-words-and-refuses-what-it-cannot-name ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1 . "17") '(2)) (romacs-page-tests--chips "wych elm")
                                                    (romacs-page-section 'beds "Beds" 'rows nil))
    (should (string-search "\nDays\nDay 1 · 17\nDay 2\nTrees\n" (buffer-string)))
    ;; What has no items yet has a place for them.
    (should (string-search "\nBeds\nNone\n" (buffer-string)))
    (romacs-page-replace (romacs-page-section 'beds "Beds" 'rows (list (romacs-page-item 'herbs "Herbs"))))
    (should (string-search "\nBeds\nHerbs\n" (buffer-string)))
    (romacs-page-replace (romacs-page-section 'beds nil 'rows nil))
    (should (equal (romacs-page-items) '((find (find) "Find a day" nil) (find sum "3 days" nil) (days 1 "Day 1" "17") (days 2 "Day 2" nil)
                                         (trees "wych elm" "wych elm" "7") (beds (empty) "None" nil))))
    (romacs-page-replace (romacs-page-tests--chips))
    (should (string-search "\nTrees\nNo trees\n" (buffer-string)))
    (romacs-page-replace (romacs-page-section 'trees "Trees" 'chips (list (romacs-page-item "ash" "ash")) :count 41 :more '(all)))
    (let ((opened nil))
      (setq-local romacs-page-open-function (lambda (action) (push action opened)))
      (romacs-page-last)
      (romacs-page-open)
      (romacs-page-open 'days 2)
      (romacs-page-open 'find '(find))
      (should (equal opened '((find) 2 (all))))
      (should (member '(trees (more) "+40 more" nil) (romacs-page-items)))
      (should-error (romacs-page-open 'find 'sum) :type 'user-error))
    (should-error (romacs-page-replace (romacs-page-tests--rows '(1) '(1))))
    (should-error (romacs-page-replace (romacs-page-section 'days "Days" 'wall nil)))
    (should-error (romacs-page-replace (romacs-page-section 'other "Other" 'rows (list (romacs-page-item 1 "One")))))))

;; Defects: half a page after a quit, or after an error in what watches the
;; text; one whose places are lost then; what follows it moved.
(ert-deftest romacs-page-is-whole-after-a-write-that-stops ()
  (let ((page (romacs-page-tests--page (romacs-page-tests--rows '(1 . "17") '(2 . "3") '(3)) (romacs-page-tests--chips "ash" "elm" "oak")))
        (next (list (romacs-page-tests--rows '(3 . "8") '(4) '(1 . "19")) (romacs-page-tests--chips "fir" "oak"))))
    (dolist (stop '(quit error))
      (romacs-page-tests--with page
        (let* ((before (buffer-string)) (there (split-window)) (deleted nil)
               (stops (lambda (beg end gone) (when (and (= beg end) (> gone 0)) (setq deleted t) (signal stop nil)))))
          (romacs-page-goto 'days 3)
          (set-window-point there (romacs-page--find '(trees "elm")))
          (set-window-start there (romacs-page--find '(trees)) t)
          (dolist (write (cons (lambda () (romacs-page-show next)) (mapcar (lambda (section) (lambda () (romacs-page-replace section))) next)))
            (setq deleted nil)
            (add-hook 'after-change-functions stops nil t)
            (should (eq stop (car (condition-case err (funcall write) ((quit error) err)))))
            (remove-hook 'after-change-functions stops t)
            (should deleted)
            (should (equal-including-properties before (buffer-string)))
            (should (equal (list (romacs-page-selected-name) (romacs-page-selected-name there)) '((days 3) (trees "elm"))))
            (should (= (window-start there) (romacs-page--find '(trees)))))
          (mapc #'romacs-page-replace next)
          (should (equal (romacs-page-selected-name) '(days 3))))))))

;; Defect: what was put back put back whole, so that nothing in it is where it was.
(ert-deftest romacs-page-a-write-that-stops-leaves-the-rest-alone ()
  (romacs-page-tests--with (romacs-page-tests--page (apply #'romacs-page-tests--chips (mapcar #'number-to-string (number-sequence 1 9))))
    (let* ((at (lambda (name) (romacs-page--find (list 'trees name)))) (whole (buffer-string)) (writes 0)
           (mark (copy-marker (+ 2 (funcall at "5")))) (over (make-overlay (funcall at "8") (romacs-page--end (funcall at "8"))))
           (stops (lambda (&rest _) (when (= (cl-incf writes) 3) (signal 'quit nil))))
           (places (lambda () (list (marker-position mark) (overlay-start over) (overlay-end over) (point-min) (point-max)))))
      (narrow-to-region (funcall at "4") (romacs-page--end (funcall at "5")))
      (let ((before (funcall places)))
        (add-hook 'after-change-functions stops nil t)
        (should (eq 'quit (condition-case nil (romacs-page-replace (romacs-page-tests--chips "1" "x" "3" "y" "5" "8")) (quit 'quit))))
        (remove-hook 'after-change-functions stops t)
        (should (= writes 3))
        (should (equal (funcall places) before))
        (should (eq buffer-undo-list t))
        (widen)
        (should (equal-including-properties whole (buffer-string)))))))

;; Defects: a page left in pieces for good, and one that keeps an undo list,
;; when repeated quits stop what puts it back; what was right taken from the
;; pieces then.
(ert-deftest romacs-page-is-mended-after-a-quit-as-it-is-put-back ()
  (let* ((trees (apply #'romacs-page-tests--chips (mapcar #'number-to-string (number-sequence 1 9)))) (rows (romacs-page-tests--rows '(1 . "17") '(2)))
         (undo (symbol-function 'primitive-undo)) (writes 0) (last 0)
         (stops (lambda (&rest _) (when (= (cl-incf writes) last) (signal 'quit nil))))
         ;; A forced quit: some of it is undone, whatever `inhibit-quit' says.
         (tear (lambda (section)
                 (setq writes 0)
                 (add-hook 'after-change-functions stops nil t)
                 (cl-letf (((symbol-function 'primitive-undo) (lambda (n list) (funcall undo n (take 2 list)) (signal 'quit nil))))
                   (should (eq 'quit (condition-case nil (romacs-page-replace section) (quit 'quit)))))
                 (remove-hook 'after-change-functions stops t)
                 (should (eq buffer-undo-list t)))))
    (romacs-page-tests--with (romacs-page-tests--page rows trees)
      (let ((whole (buffer-string)))
        (romacs-page-goto 'trees "9")
        ;; The second time as it is mended.
        (dolist (at '(5 2))
          (setq last at)
          (funcall tear (romacs-page-tests--chips "1" "x" "3" "y" "5" "z" "9"))
          (should-not (equal (buffer-string) whole)))
        (romacs-page-replace (romacs-page-tests--rows '(1 . "19") '(2)))
        (should (equal (romacs-page-selected-name) '(trees "9")))
        (let ((text (buffer-string)))
          (with-temp-buffer
            (romacs-page-show (romacs-page-tests--page (romacs-page-tests--rows '(1 . "19") '(2)) trees))
            (should (equal-including-properties text (buffer-string)))))
        (romacs-page-replace rows)
        (should (equal-including-properties whole (buffer-string)))))))

;; Defects: the part in view taken for all of a section, which is then there
;; twice; an item out of view that cannot be written.
(ert-deftest romacs-page-is-written-whole-while-narrowed ()
  (let ((next (romacs-page-tests--page (romacs-page-tests--rows '(1 . "19") '(4) '(3)) (romacs-page-tests--chips "ash" "fir"))))
    (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1 . "17") '(2 . "3") '(3)) (romacs-page-tests--chips "ash" "elm"))
      (dolist (write (list (lambda () (mapc #'romacs-page-replace (cdr next))) (lambda () (romacs-page-show next))))
        (romacs-page-goto 'days 3)
        (narrow-to-region (romacs-page--find '(days 2)) (point-max))
        (narrow-to-region (point-min) (romacs-page--end (romacs-page--find '(days 3))))
        (funcall write)
        (should (buffer-narrowed-p))
        (should (equal (romacs-page-selected-name) '(days 3)))
        (widen)
        (let ((text (buffer-string)))
          (with-temp-buffer
            (romacs-page-show next)
            (should (equal-including-properties text (buffer-string)))))
        (romacs-page-replace (romacs-page-tests--rows '(1 . "17") '(2 . "3") '(3)))))))

;; Defect: keys right after names of different lengths.
(ert-deftest romacs-page-has-the-keys-of-rows-in-one-column ()
  (romacs-page-tests--with
      (list (romacs-page-section 'days "Days" 'rows (list (romacs-page-item 1 "May" :key "j m" :note "3") (romacs-page-item 2 "June")
                                                          (romacs-page-item 3 "September" :key "j s"))))
    (should (equal (buffer-string) "Days\nMay         j m · 3\nJune\nSeptember   j s\n"))))

;; Defects: a key that costs all of a long line, of many chips, or of long
;; ones, or a last row of one chip for each line of as many as people have;
;; and those whose notes, signs and the spaces around them are in it too.
(ert-deftest romacs-page-ends-a-line-of-many-chips ()
  (dolist (long '(0 30 32 34 40))
    (romacs-page-tests--with (list (apply #'romacs-page-tests--chips (mapcar (lambda (n) (format "%05d%s" n (make-string long ?ω))) (number-sequence 1 330))))
      (goto-char (point-min))
      (forward-line 1)
      (let ((most 0))
        (while (not (eobp))
          (setq most (max most (string-bytes (buffer-substring (pos-bol) (1+ (pos-eol))))))
          (should (<= (cl-loop for at = (pos-bol) then (romacs-page--end at) while (< at (pos-eol)) count t) 64))
          (forward-line 1))
        (should (<= (if (> long 0) 3750 500) most 4096)))))
  (romacs-page-tests--with (list (apply #'romacs-page-tests--chips (mapcar #'number-to-string (number-sequence 1000 1300))))
    ;; Its heading and one.
    (should (= (count-lines (point-min) (point-max)) 2))))

;; Defect: a name that is cut and said nowhere.
(ert-deftest romacs-page-says-all-of-a-name-it-cuts ()
  (let ((name (make-string 50 ?a)))
    (pcase-dolist (`(,help . ,said) `((nil . ,name) ("7 leaves" . ,(concat name " · 7 leaves"))))
      (romacs-page-tests--with (list (romacs-page-section 'trees nil 'chips (list (romacs-page-item 1 name :help help))))
        (romacs-page-goto 'trees 1)
        (should (equal (nth 2 (car (romacs-page-items))) (concat (make-string 39 ?a) "…")))
        (should (equal (get-text-property (point) 'help-echo) said))))))

;;;; Places and what is selected

;; Defect: the box of a frame's window left in the page as that frame goes.
(ert-deftest romacs-page-leaves-no-box-of-a-frame-that-went ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1) '(2)))
    (let* ((page (current-buffer)) (frame (romacs--create-frame `((parent-frame . ,(selected-frame)) (width . 40) (height . 10)))) (window (frame-root-window frame)))
      (switch-to-buffer "*scratch*")
      (set-window-buffer window page)
      (romacs--run-window-change-functions)
      (with-current-buffer page (should (equal (romacs-page-tests--boxes) `((,window (days 1) romacs-ui-muted)))))
      (delete-frame frame t)
      (with-current-buffer page (should-not (romacs-page-tests--boxes))))))

;; Defect: the only row of a card has no sign that it is selected elsewhere.
(ert-deftest romacs-page-only-row-keeps-its-box ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1)))
    (let ((page (current-buffer)) (one (selected-window)))
      (romacs-page-goto 'days 1)
      (select-window (split-window))
      (switch-to-buffer "*scratch*")
      (romacs--run-window-change-functions)
      (with-current-buffer page (should (equal (romacs-page-tests--boxes) `((,one (days 1) t))))))))

;; Defects: a window that leaves keeps its box; one is moved by what another's
;; page or an item elsewhere does.
(ert-deftest romacs-page-windows-keep-their-items ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1 . "1") '(2) '(3) '(4)) (romacs-page-tests--chips "ash" "elm" "oak"))
    (let ((page (current-buffer)) (one (selected-window)) (two (split-window)) (top '(days 4)))
      (romacs-page-goto 'days 3)
      (set-window-point two (romacs-page--find '(trees "elm")))
      (set-window-start two (romacs-page--find top) t)
      (romacs--run-window-change-functions)
      (cl-flet ((check (&rest boxes)
                  (romacs--run-window-change-functions)
                  (with-current-buffer page (should (equal (romacs-page-tests--boxes) boxes)))
                  (when (memq two (get-buffer-window-list page))
                    (should (equal (get-text-property (window-start two) 'romacs-page-item page) top))))
                (change (&rest sections)
                  (with-current-buffer page (mapc #'romacs-page-replace sections))))
        (check `(,one (days 3) romacs-ui-accent) `(,two (trees "elm") t))
        (change (romacs-page-tests--rows '(1 . "100") '(4) '(3) '(2)) (romacs-page-tests--chips "yew" "elm" "oak" "ash"))
        (check `(,one (days 3) romacs-ui-accent) `(,two (trees "elm") t))
        ;; The one of a window goes: that is on what is in its place, or the last.
        (change (romacs-page-tests--rows '(1) '(4) '(2)) (romacs-page-tests--chips "ash"))
        (check `(,one (days 2) romacs-ui-accent) `(,two (trees "ash") t))
        ;; Elsewhere has the focus, one window leaves the page, then the other goes.
        (let ((other (split-window nil 4)))
          (set-window-buffer other "*scratch*")
          (select-window other)
          (change (romacs-page-tests--rows '(5) '(1) '(2)))
          (setq top '(days 2))
          (check `(,one (days 2) romacs-ui-muted) `(,two (trees "ash") t))
          (set-window-buffer one "*scratch*")
          (check `(,two (trees "ash") t))
          (delete-window two)
          (check)
          (change (romacs-page-tests--rows '(1) '(2)))
          (check)
          (set-window-buffer other page)
          (check `(,other (days 2) romacs-ui-accent)))))))

;; Red when a window that showed something else comes back on another item.
(ert-deftest romacs-page-a-window-comes-back-to-its-items ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1) '(2) '(3)) (romacs-page-tests--chips "ash" "elm"))
    (let ((page (current-buffer)) (window (selected-window)))
      (cl-flet ((comes-back (chips rows)
                  (let ((view (with-current-buffer page (romacs-page-view window))))
                    (set-window-buffer window "*scratch*")
                    (with-current-buffer page
                      (romacs-page-replace (apply #'romacs-page-tests--rows rows))
                      (romacs-page-replace (apply #'romacs-page-tests--chips chips)))
                    (set-window-buffer window page)
                    (with-current-buffer page (romacs-page-view-back window view))
                    (mapcar (lambda (at) (get-text-property at 'romacs-page-item page)) (list (window-start window) (window-point window))))))
        (romacs-page-goto 'trees "elm")
        (set-window-start window (romacs-page--find '(days 2)) t)
        (should (equal (comes-back '("ash" "yew" "elm") '((1) (4) (2) (3))) '((days 2) (trees "elm"))))
        ;; On a heading, what is under it is selected.
        (romacs-page-goto 'trees "ash")
        (set-window-point window (1- (window-point window)))
        (should-not (get-text-property (window-point window) 'romacs-page-stop))
        (should (equal (cadr (comes-back '("yew" "ash" "elm") '((1) (4) (2) (3)))) '(trees "ash")))
        (romacs-page-goto 'trees "elm")
        ;; Gone, it is the last of its section, as in sight.
        (should (equal (comes-back '("ash" "yew") '((1) (4) (2) (3))) '((days 2) (trees "yew"))))))))

;; Red when a window too short for the field and the first item scrolls to that as
;; one starts to type: the field is gone, and what is typed is nowhere near it.
(ert-deftest romacs-page-field-stays-in-reach-in-a-short-window ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1) '(2) '(3) '(4) '(5) '(6)))
    (let ((window (selected-window)) (first (progn (romacs-page-first) (point))))
      ;; A batch frame is lower than the field alone.
      (pcase-dolist (`(,fits . ,at) `((t . ,first) (nil . ,(point-min))))
        (cl-letf (((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) fits)))
          (romacs-page-goto 'days 6)
          (set-window-start window (point) t)
          (should (romacs-page--reach-field))
          (should (equal (list fits (window-start) (point)) (list fits (point-min) at))))))))

(ert-deftest romacs-page-moves-over-its-items ()
  "By rows as the window has them, and by the text; what is only to read is no stop."
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1) '(2)) (romacs-page-tests--chips "ash" "elm")
                                                    (romacs-page-section 'read "Read" 'rows (list (romacs-page-item 'x "Only this" :action nil))))
    (cl-flet ((go (command &rest arguments) (apply command arguments) (romacs-page-selected-name)))
      (should (equal (romacs-page-selected-name) '(days 1)))
      (should (equal (go #'romacs-page-up 1) '(days 1)))
      (should (equal (go #'romacs-page-down 2) '(trees "ash")))
      (should (equal (go #'romacs-page-down 1) '(trees "ash")))
      (should (equal (go #'romacs-page-right 9) '(trees "elm")))
      (should (equal (go #'romacs-page-up 1) '(days 2)))
      (should (equal (go #'romacs-page-previous) '(days 1)))
      (should (equal (go #'romacs-page-previous) '(trees "elm")))
      (should (equal (go #'romacs-page-next) '(days 1)))
      (should (equal (go #'execute-kbd-macro (kbd "C-u 3 TAB")) '(trees "elm")))
      (should (equal (go #'execute-kbd-macro (kbd "C-u 3 <backtab>")) '(days 1)))
      (should (equal (go #'romacs-page-last) '(trees "elm")))
      (should (equal (go #'romacs-page-left 1) '(trees "ash")))
      ;; Wherever else point is put, the next is selected, else the last.
      (should (equal (go #'goto-char (point-min)) '(days 1)))
      (should (equal (go #'goto-char (point-max)) '(trees "elm"))))
    (let ((start (romacs-page--find '(trees "elm"))))
      (should (equal (take 2 (romacs-page--selection t)) (list start (+ start (length "elm 7"))))))))

;; Defect: a window goes down in the column that another one was in.
(ert-deftest romacs-page-windows-keep-their-columns ()
  (cl-flet ((row (key &rest names) (romacs-page-section key nil 'chips (mapcar (lambda (name) (romacs-page-item name name)) names))))
    (romacs-page-tests--with (list (row 'a "ash" "birch" "cedar") (row 'b "elm"))
      ;; No glyph has a place in a batch session.
      (cl-letf (((symbol-function 'posn-x-y) (lambda (_) (cons (* (current-column) (frame-char-width)) 0))))
        (let ((other (split-window)))
          (romacs-page-goto 'a "cedar")
          (romacs-page-down 1)
          (should (equal (romacs-page-selected-name) '(b "elm")))
          (set-window-point other (point))
          (should (= (with-selected-window other (romacs-page--column)) 0))
          (with-selected-window other (romacs-page-down 1))
          (should (= (romacs-page--column) (length "ash birch "))))))))

;; Defect: a page that no window shows scrolls the one that is selected.
(ert-deftest romacs-page-hidden-leaves-the-windows-alone ()
  (romacs-page-tests--with (list (romacs-page-tests--rows '(1) '(2)))
    (let ((page (current-buffer)))
      (with-temp-buffer
        (dotimes (line 200) (insert (format "%d\n" line)))
        (switch-to-buffer (current-buffer))
        (set-window-start nil 160)
        (with-current-buffer page
          (romacs-page-first)
          (romacs-page-down -1)
          (romacs-page-from-top nil 3))
        (should (= (window-start) 160))
        (should (= (window-vscroll nil t) 0))))))

(ert-deftest romacs-page-mode-leaves-as-it-came ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1)))
    (should (romacs-page-tests--boxes))
    (romacs-page-mode -1)
    (run-hooks 'post-command-hook)
    (should-not (romacs-page-tests--boxes))
    (should-not (local-variable-p 'word-wrap))))

;; Defect: down from the last item takes the first line of a page away that
;; fits, for the empty line after its own.
(ert-deftest romacs-page-stays-at-its-top-where-it-fits ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1) '(2)))
    (let ((shown (point-max)))
      ;; Batch has no pixels: SHOWN is the first place out of sight.
      (cl-letf (((symbol-function 'pos-visible-in-window-p) (lambda (at &rest _) (< at shown))))
        (romacs-page-last)
        (romacs-page-down 1)
        (should (= (window-start) (point-min)))
        (setq shown (point))
        (romacs-page-down 1)
        (should (> (window-start) (point-min)))))))

;; Defect: the start of the page out of sight at its top, for the pixels its
;; window was scrolled by.
(ert-deftest romacs-page-goes-to-its-top-without-a-pixel-over ()
  (romacs-page-tests--with (romacs-page-tests--page (romacs-page-tests--rows '(1) '(2)))
    (dolist (go (list (lambda () (romacs-page-up 1)) #'romacs-page-first))
      (goto-char (romacs-page--stop-after (point-min)))
      (set-window-vscroll nil 3 t)
      (funcall go)
      (should (equal (list (window-start) (window-vscroll nil t)) (list (point-min) 0))))))

(provide 'romacs-page-tests)
;;; romacs-page-tests.el ends here
