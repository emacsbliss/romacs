;;; library-ui-parts.el --- The page of a show, or of a course  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; `library-ui-parts' shows an item that is a folder of things to play as a
;; page (romacs-page.el): what to go on with, its seasons or folders, and the
;; episodes of one of them.  What is done and where each was left is in the
;; database and shows at once.  A worker reads what there is of them
;; (library-parts.el), and the seasons and episodes come with that.

;;; Code:

(require 'cl-lib)
(require 'keymap-popup)
(require 'library)
(require 'library-parts)
(require 'library-ui-look)
(require 'romacs-desktop-view)
(require 'romacs-key-hint)
(require 'romacs-mode-menu)
(require 'romacs-page)
(require 'romacs-quantity)
(require 'romacs-truncate)

(defvar library-ui-parts--chosen (make-hash-table :test #'equal)
  "The group last chosen of each item, by id: else that of what is next shows.")

(defvar-local library-ui-parts--id nil "The id of the item this page is of.")
(defvar-local library-ui-parts--groups nil "Its parts, `library-parts-grouped'', once they are read.")
(defvar-local library-ui-parts--told nil "Why there are none, once that is known.")
(defvar-local library-ui-parts--next nil "The part to go on with, as last drawn, or nil while that is not known.")
(defvar-local library-ui-parts--reading nil "The last read asked for, an object of its own.")
(defvar-local library-ui-parts--waiting nil "Whether to play what is next once that is known.")

(defun library-ui-parts-p (item)
  "Whether ITEM opens on a page of its parts: a folder of a type that has them."
  (and (directory-name-p (plist-get item :path)) (plist-get (alist-get (plist-get item :type) library-types) :parts) t))

(defun library-ui-parts-noun (item)
  "What the parts of ITEM are called, as \"episodes\"."
  (concat (cadr (library-ui-parts--words item)) "s"))

;;;; What is on it

(defun library-ui-parts--words (item)
  "What the folders in ITEM, and what is in those, are called: one of each."
  (or (plist-get (alist-get (plist-get item :type) library-types) :parts) '("folder" "part")))

(defun library-ui-parts--done (names kept)
  "How many of NAMES are done, as KEPT, `library-parts-kept''s, has them."
  (seq-count (lambda (name) (car (gethash (car name) kept))) names))

(defun library-ui-parts--time (kept)
  "Where the part that KEPT, (DONE TIME DURATION), tells of was left, else how
long it is, or nil when it was never played."
  (pcase-let ((`(,_ ,time ,duration) kept))
    (cond ((and time (> time 0)) (library-place-text (list :place `((time . ,time) (duration . ,duration)))))
          (duration (library--clock duration)))))

(defun library-ui-parts--titled (name item)
  "The title of NAME, `library-parts-named'', or its number where it says none."
  (pcase-let ((`(,_ ,number ,title) name))
    (if (equal title "") (format "%s %s" (capitalize (cadr (library-ui-parts--words item))) number) title)))

(defun library-ui-parts--about (item groups kept told)
  "The title of ITEM, and what there is of it: GROUPS, unless TOLD why not."
  (let* ((names (apply #'append (mapcar #'cdr groups))) (words (library-ui-parts--words item))
         (seasons (seq-count (lambda (group) (not (eql (library-parts-season (car group)) 0))) groups))
         (done (library-ui-parts--done names kept)))
    (romacs-page-section
     'about (plist-get item :title) 'chips
     (list (romacs-page-item
            'about
            (library-ui--muted
             (string-join
              (delq nil (list (and (plist-get item :year) (number-to-string (plist-get item :year)))
                              (and (cdr groups) (romacs-counted seasons (car words)))
                              (and groups (romacs-counted (length names) (cadr words)))
                              (and (> done 0) (if (= done (length names)) "all done" (format "%d done" done)))
                              (unless groups (or told "reading the folder…"))))
              " · "))
            :action nil)))))

(defun library-ui-parts--next-name (part item groups)
  "What to call PART of ITEM, which has GROUPS, where no season is told."
  (let* ((group (seq-find (lambda (group) (assoc part (cdr group))) groups))
         (name (or (cdr (assoc part (cdr group))) (library-parts-named part)))
         (label (library-parts-label name (eq (plist-get item :type) 'series)))
         (title (library-ui-parts--titled name item)))
    (cond ((null label) (if (cdr groups) (concat (car group) " · " title) title))
          ((equal (caddr name) "") label)
          (t (concat label "  " title)))))

(defun library-ui-parts--continue (part item groups kept)
  "What to go on with: PART of ITEM, or, while that is nil, what it will be.
GROUPS are the parts there are and KEPT what is known of them."
  (let ((facts (gethash part kept)))
    (romacs-page-section
     'next (if (if part (and (equal part (caadar groups)) (zerop (or (cadr facts) 0))) (hash-table-empty-p kept)) "Start" "Continue") 'rows
     (list (if part (romacs-page-item 'next (library-ui-parts--next-name part item groups) :action (cons 'play part)
                                      :note (library-ui-parts--time facts) :help "Play")
             (romacs-page-item 'next (library-ui--muted "Reading the folder…") :action '(go-on) :help "Play"))))))

(defun library-ui-parts--group (group kept shown)
  "GROUP, (NAME . PARTS), as a chip that says how far it is, marked if SHOWN."
  (pcase-let* ((`(,name . ,parts) group) (season (library-parts-season name))
               (count (length parts)) (done (library-ui-parts--done parts kept)))
    (romacs-page-item name (if (memq season '(nil 0)) name (format "S%d" season))
                      :action (cons 'group name) :tone (and shown 'accent)
                      :note (cond ((= done count) (library-ui--icon 'library-done 'romacs-ui-success))
                                  ((> done 0) (format "%d/%d" done count)))
                      :help (format "Show %s" name))))

(defun library-ui-parts--part (name item kept current digits)
  "NAME, (PART . `library-parts-named''), as a row, marked if done or CURRENT.
Its number takes DIGITS columns."
  (pcase-let* ((`(,part ,_ ,number ,title) name) (facts (gethash part kept)) (done (car facts)))
    (romacs-page-item part
                      (concat (if (or (= digits 0) (equal title "")) ""
                                (library-ui--muted (concat (string-pad (or number "") digits nil t) "  ")))
                              (propertize (library-ui-parts--titled (cdr name) item)
                                          'face (cond (current '(bold romacs-ui-accent)) (done 'library-ui-muted) (t 'default))))
                      :action (cons 'play part) :note (library-ui-parts--time facts) :help "Play"
                      :icon (romacs-truncate (cond (done (library-ui--icon 'library-done 'romacs-ui-success))
                                                   (current (library-ui--icon 'library-current 'romacs-ui-accent)) (t ""))
                                             2 ?\s))))

(defun library-ui-parts--parts (group item kept next told)
  "The parts of ITEM in GROUP, (NAME . PARTS), NEXT the one to go on with.
Without any it is TOLD why, or that they are still to come."
  (let ((digits (seq-max (cons 0 (mapcar (lambda (name) (length (caddr name))) (cdr group))))))
    (romacs-page-section 'parts (or (car group) (capitalize (library-ui-parts-noun item))) 'rows
                         (mapcar (lambda (name) (library-ui-parts--part name item kept (equal (car name) next) digits)) (cdr group))
                         :empty (or told t))))

(defun library-ui-parts--page (item groups kept next shown told)
  "The page of ITEM: GROUPS, `library-parts-grouped'', or nil while they are
still to come or as TOLD why.  KEPT is `library-parts-kept''s, NEXT the part to
go on with and SHOWN the name of the group that shows."
  (let ((group (assoc shown groups)))
    (list (library-ui-parts--about item groups kept told)
          (when (or next (not told)) (library-ui-parts--continue next item groups kept))
          (when (cdr groups)
            (romacs-page-section 'groups (concat (capitalize (car (library-ui-parts--words item))) "s") 'chips
                                 (mapcar (lambda (each) (library-ui-parts--group each kept (eq each group))) groups)))
          (library-ui-parts--parts (if (cdr groups) group (cons nil (cdr group))) item kept next told))))

;;;; Drawing it

(defun library-ui-parts--item () "The item this page is of, or an error." (library--item-or-lose library-ui-parts--id))

(defun library-ui-parts--in (part)
  "The name of the group PART is in."
  (car (seq-find (lambda (group) (assoc part (cdr group))) library-ui-parts--groups)))

(defun library-ui-parts--shown ()
  "The name of the group that shows: the one chosen, else that of what is next."
  (let ((chosen (gethash library-ui-parts--id library-ui-parts--chosen)))
    (if (assoc chosen library-ui-parts--groups) chosen (library-ui-parts--in library-ui-parts--next))))

(defun library-ui-parts--order ()
  "The parts there are, in the order they are shown."
  (mapcar #'car (apply #'append (mapcar #'cdr library-ui-parts--groups))))

(defun library-ui-parts--draw ()
  "Draw the page as the Library now knows its item."
  (let* ((item (library-ui-parts--item)) (kept (library-parts-kept item)) (left (library-part-left item)) (groups library-ui-parts--groups))
    ;; What was left is what is next, also before there is more to choose from.
    (setq library-ui-parts--next (library-parts-next (if groups (library-ui-parts--order) (and left (library-parts-open-p (gethash left kept)) (list left)))
                                                     kept left))
    (romacs-page-show (library-ui-parts--page item groups kept library-ui-parts--next (library-ui-parts--shown) library-ui-parts--told))
    (force-mode-line-update)))

(defun library-ui-parts--went-on (before)
  "Show where the item now is, if that is not the part BEFORE any more.
The group last chosen gives way when one of the two is in it."
  (unless (equal before library-ui-parts--next)
    (let ((name (romacs-page-selected-name)))
      (when (member (library-ui-parts--shown) (mapcar #'library-ui-parts--in (list before library-ui-parts--next)))
        (remhash library-ui-parts--id library-ui-parts--chosen))
      (library-ui-parts--draw)
      (when (eq (car name) 'parts) (romacs-page-goto 'parts library-ui-parts--next)))))

(defun library-ui-parts--seen (window)
  "Draw the page as WINDOW shows it again, with what was played meanwhile."
  (when (and (eq (window-buffer window) (current-buffer)) (not (romacs-desktop-view-recipe)))
    (library-save-all)
    (let ((before library-ui-parts--next))
      (library-ui-parts--draw)
      (when before (library-ui-parts--went-on before)))))

(defun library-ui-parts--read (&optional then)
  "Read what parts there are and show them, then call THEN if that went well."
  (let ((buffer (current-buffer)) (reading (setq library-ui-parts--reading (list library-ui-parts--id))))
    (library-parts-read
     library-ui-parts--id
     (lambda (parts why)
       ;; The buffer may be gone, be another thing now or have asked again.
       (when (and (buffer-live-p buffer) (eq reading (buffer-local-value 'library-ui-parts--reading buffer)))
         (with-current-buffer buffer
           (if why (message "Library: %s" why)
             (setq library-ui-parts--groups (library-parts-grouped (library-parts-all-named parts))))
           (setq library-ui-parts--told (unless library-ui-parts--groups (or why "Nothing here to play")))
           (library-ui-parts--draw)
           (when (and then (null why)) (funcall then))
           (library-ui-parts--play-waiting)))))))

(defun library-ui-parts--play-waiting ()
  "Play what is next if that was asked for before it was known, and the
selected window is still at it."
  (when (and (prog1 library-ui-parts--waiting (setq library-ui-parts--waiting nil)) library-ui-parts--next
             (eq (window-buffer) (current-buffer)) (equal (romacs-page-selected-name (selected-window)) '(next next)))
    (library-ui-parts-play library-ui-parts--next)))

;;;; Acting

(defun library-ui-parts--selected ()
  "The part selected, or an error."
  (pcase (romacs-page-selected-name)
    ((and `(next ,_) (guard library-ui-parts--next)) library-ui-parts--next)
    (`(parts ,(and (pred stringp) part)) part)
    (_ (user-error "No %s here" (cadr (library-ui-parts--words (library-ui-parts--item)))))))

(defun library-ui-parts-play (part)
  "Play PART, the one selected, from where it was left, and those after it."
  (interactive (list (library-ui-parts--selected)) library-ui-parts-mode)
  ;; What plays now is left where it is, not where it was last saved.
  (library-save-all)
  (library-open library-ui-parts--id
                (format "filename=%s&time=%s" (url-hexify-string (concat "./" part))
                        (or (cadr (gethash part (library-parts-kept (library-ui-parts--item)))) 0))))

(defun library-ui-parts--choose (group)
  "Show the parts in GROUP, a name, each selection staying in its section."
  (let ((name (romacs-page-selected-name)))
    (puthash library-ui-parts--id group library-ui-parts--chosen)
    (library-ui-parts--draw)
    (pcase (car name)
      ('groups (romacs-page-goto 'groups group))
      ('parts (let ((parts (mapcar #'car (cdr (assoc group library-ui-parts--groups)))))
                (romacs-page-goto 'parts (or (car (member library-ui-parts--next parts)) (car parts))))))
    (library-ui-parts--reach-groups)))

(defun library-ui-parts--reach-groups ()
  "Have the selected window show which group its parts are of, if it is past that."
  (when-let* ((at (text-property-any (point-min) (point-max) 'romacs-page-section 'groups)))
    (when (and (eq (window-buffer) (current-buffer)) (> (window-start) at)) (set-window-start nil at))))

(defun library-ui-parts--open (action)
  "Do ACTION, an item's of the page."
  (pcase action
    (`(play . ,part) (library-ui-parts-play part))
    (`(group . ,group) (library-ui-parts--choose group))
    ('(go-on) (setq library-ui-parts--waiting t))))

(defun library-ui-parts-next-group (n)
  "Show the season, or folder, N after the one that shows."
  (interactive "p" library-ui-parts-mode)
  (let* ((names (mapcar #'car library-ui-parts--groups)) (at (+ n (or (seq-position names (library-ui-parts--shown)) 0))))
    (unless (and (cdr names) (<= 0 at (1- (length names))))
      (user-error "No %s %s" (if (< n 0) "earlier" "later") (car (library-ui-parts--words (library-ui-parts--item)))))
    (library-ui-parts--choose (nth at names))))

(defun library-ui-parts-previous-group (n)
  "Show the season, or folder, N before the one that shows."
  (interactive "p" library-ui-parts-mode)
  (library-ui-parts-next-group (- n)))

(defun library-ui-parts-done (part)
  "Note that PART, the one selected, is done, or if it is that it is not."
  (interactive (list (library-ui-parts--selected)) library-ui-parts-mode)
  (library-part-done library-ui-parts--id (list part) (car (gethash part (library-parts-kept (library-ui-parts--item)))))
  (library-ui-parts--draw))

(defun library-ui-parts-done-to-here (part &optional undo)
  "Note that all parts up to PART, the one selected, are done or, to UNDO, are not."
  (interactive (list (library-ui-parts--selected) current-prefix-arg) library-ui-parts-mode)
  (let ((parts (library-ui-parts--order)))
    (library-part-done library-ui-parts--id (take (1+ (or (seq-position parts part) -1)) parts) undo))
  (library-ui-parts--draw))

(defun library-ui-parts-refresh ()
  "Look again at what there is."
  (interactive nil library-ui-parts-mode)
  ;; What tells it that a window shows it may have been stopped.
  (when (get-buffer-window nil t) (romacs-desktop-view-claim))
  (unless (romacs-desktop-view-refill)
    (library-ui-parts--draw)
    (library-ui-parts--read)))

;;;; The mode

(defvar-keymap library-ui-parts-mode-map
  :doc "Keys of the page of a show; `romacs-page-mode' has those that move."
  :parent special-mode-map
  "]" #'library-ui-parts-next-group
  "[" #'library-ui-parts-previous-group
  "d" #'library-ui-parts-done
  "D" #'library-ui-parts-done-to-here
  "g" #'library-ui-parts-refresh
  "?" #'romacs-mode-menu)

(keymap-popup-annotate library-ui-parts-mode-map
  :description "Episodes and parts"
  :exit-key "C-g"
  :group "Parts"
  library-ui-parts-next-group "Next season or folder"
  library-ui-parts-previous-group "Previous season or folder"
  library-ui-parts-done "Done or not"
  library-ui-parts-done-to-here "Done up to here"
  library-ui-parts-refresh "Look again"
  quit-window "Back")

(romacs-mode-menu-register 'library-ui-parts-mode 'library-ui-parts-mode-map)

(defun library-ui-parts--header ()
  "The header line: the keys to know."
  (romacs-key-hints-after
   " " `(,@(unless (romacs-desktop-view-recipe) '((romacs-page-open . "play")))
         ,@(and (cdr library-ui-parts--groups)
                (let ((word (car (library-ui-parts--words (library-item library-ui-parts--id)))))
                  `((library-ui-parts-previous-group . "previous") (library-ui-parts-next-group . ,(concat "next " word)))))
         (library-ui-parts-done . "done") (quit-window . "back") (library-ui-parts-done-to-here . "done to here"))
   'library-ui-muted))

(define-derived-mode library-ui-parts-mode special-mode "Parts"
  "The page of an item of the Library that has episodes, lessons or chapters.
\\{library-ui-parts-mode-map}"
  :interactive nil
  (setq-local desktop-save-buffer #'romacs-desktop-view-save
              romacs-measure 96
              romacs-page-open-function #'library-ui-parts--open
              revert-buffer-function (lambda (&rest _) (library-ui-parts-refresh))
              header-line-format '((:eval (library-ui-parts--header))))
  (romacs-page-mode)
  (add-hook 'window-buffer-change-functions #'library-ui-parts--seen nil t))

;;;; Across a restart

(defun library-ui-parts--recipe ()
  "What a restart keeps of the page: (ID GROUP . SELECTED), GROUP the one chosen
or nil and SELECTED what names the item selected."
  (cons library-ui-parts--id (cons (gethash library-ui-parts--id library-ui-parts--chosen) (romacs-page-selected-name))))

(defun library-ui-parts--fill (id how)
  "Show the page of the item ID again as HOW has it, `library-ui-parts--recipe''s."
  (pcase-let ((`(,group . ,name) how))
    (setq library-ui-parts--id id)
    (when group (puthash id group library-ui-parts--chosen))
    (library-ui-parts--draw)
    (let ((places (romacs-page-places)))
      (library-ui-parts--read
       (lambda ()
         (when name (apply #'romacs-page-goto-from places name))
         (romacs-desktop-view-settle))))))

(romacs-desktop-view-define 'library-ui-parts-mode
  :save #'library-ui-parts--recipe :fill #'library-ui-parts--fill :refresh #'library-ui-parts-refresh)

(defun library-ui-parts--buffer (item)
  "The buffer of the page of ITEM, a new one if there is none."
  (or (seq-find (lambda (buffer) (equal (buffer-local-value 'library-ui-parts--id buffer) (plist-get item :id))) (buffer-list))
      (with-current-buffer (generate-new-buffer (format "*Library: %s*" (plist-get item :title)))
        (library-ui-parts-mode)
        (setq library-ui-parts--id (plist-get item :id))
        (current-buffer))))

(defun library-ui-parts (id)
  "Show the page of the item ID, a folder: its episodes, lessons or chapters.
What to go on with is selected."
  (let ((item (library--item-or-lose id)))
    (unless (directory-name-p (plist-get item :path)) (user-error "%s has no parts" (plist-get item :title)))
    (with-current-buffer (library-ui-parts--buffer item)
      (romacs-desktop-view-claim)
      (romacs-desktop-view-settle)
      (setq library-ui-parts--waiting nil)
      (library-ui-parts--draw)
      (pop-to-buffer-same-window (current-buffer))
      (romacs-page-first)
      (library-ui-parts--read))))

(provide 'library-ui-parts)
;;; library-ui-parts.el ends here
