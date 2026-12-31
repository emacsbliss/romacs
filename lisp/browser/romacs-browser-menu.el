;;; romacs-browser-menu.el --- Context menus on web pages  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Chromium identifies the targets.  The shared click menu displays an
;; ordinary context menu keymap in the page buffer, after button up.

;;; Code:

(require 'romacs-browser)
(require 'romacs-browser-kill)
(require 'romacs-browser-menu-items)
(require 'romacs-menu)

(declare-function romacs-browser--live-p "romacs-browser-mode" ())
(declare-function romacs-browser-open-new-buffer "romacs-browser-mode" (&optional url))
(declare-function romacs-floater-keys-buffer "romacs-floater" ())
(declare-function romacs-click-menu-dismiss "romacs-click-menu" (&optional origin))

(defvar romacs-browser--click nil
  "The one pointer press that can still open a browser menu.")

(defun romacs-browser--cancel-click ()
  "Forget any press waiting for a release or Chromium."
  (setq romacs-browser--click nil)
  (remove-hook 'romacs--key-read-functions #'romacs-browser--menu-input))

(defun romacs-browser--release-p (event)
  "Whether EVENT ends the pending click."
  (and (consp event) (not (plist-get romacs-browser--click :released))
       (not (memq 'down (event-modifiers event)))
       (not (memq 'drag (event-modifiers event)))
       (eq (event-basic-type event) (event-basic-type (plist-get romacs-browser--click :event)))))

(defun romacs-browser--menu-input (event)
  "Any EVENT but the matching release cancels a pending menu."
  (unless (romacs-browser--release-p event) (romacs-browser--cancel-click)))

(defun romacs-browser--menu-press-p (event)
  "Whether pointer press EVENT can ask Chromium for a context menu."
  (let ((button (event-basic-type event)))
    (or (eq button 'mouse-3)
        (and (eq system-type 'darwin) (eq button 'mouse-1)
             (memq 'control (event-modifiers event))))))

(defun romacs-browser-menu-press (event xy)
  "Remember a menu-capable press EVENT at CSS pixel XY until the next input.
Any other press cancels a menu still awaited and arms none."
  ;; Replies carry no press ID, so a late reply from an earlier right press
  ;; at the same spot cannot be told apart from a new right press there.
  (if (romacs-browser--menu-press-p event)
      (progn
        (setq romacs-browser--click
              (list :event event :page romacs-browser-page :xy xy
                    :document (romacs-browser--page-document romacs-browser-page)))
        (add-hook 'romacs--key-read-functions #'romacs-browser--menu-input))
    (romacs-browser--cancel-click)))

(defun romacs-browser-menu-release (event)
  "After sending EVENT to Chromium, show a menu if it already replied."
  (if (and romacs-browser--click (romacs-browser--release-p event))
      (romacs-browser--join-click romacs-browser-page 'release)
    (romacs-browser--cancel-click)))

(defun romacs-browser-menu-handle (page targets)
  "Match PAGE's TARGETS to a pending click or the menu already shown."
  (if (eq page (plist-get romacs-browser--click :page))
      (romacs-browser--join-click page targets)
    (when-let* ((owner (romacs-browser-page-buffer page)))
      (with-current-buffer owner
        (when (eq page (plist-get romacs-browser-clicked :page))
          (romacs-browser--refresh-menu targets))))))

(defun romacs-browser--refresh-menu (targets)
  "Renew the open menu's edit token if TARGETS still describe its actions."
  (let ((serial (plist-get targets :serial))
        (old (plist-get romacs-browser-clicked :serial)))
    (when (and old serial (> serial old))
      (let* ((clicked (copy-sequence romacs-browser-clicked))
             (prefix (if (plist-member clicked :document)
                         (list :page romacs-browser-page :document (plist-get clicked :document))
                       (list :page romacs-browser-page))))
        (dolist (field '(:serial :x :y))
          (setq clicked (plist-put clicked field (plist-get targets field))))
        (if (equal clicked (append prefix targets))
            (setq romacs-browser-clicked clicked)
          (romacs-browser--close-menu))))))

(defun romacs-browser--join-click (page input)
  "Record INPUT for PAGE and open at most once, outside event dispatch."
  (let* ((old romacs-browser--click) (click (romacs-browser--menu-step old page input)))
    (setq romacs-browser--click click)
    (cond
     ((null click) (romacs-browser--cancel-click))
     ((and (not (eq old click)) (plist-get click :released) (plist-get click :targets))
      (if (eq input 'release) (romacs-browser--show-menu click)
        (run-at-time 0 nil #'romacs-browser--show-menu click))))))

(defun romacs-browser--menu-here-p (page window)
  "Whether WINDOW still shows live PAGE with no minibuffer or floater active."
  (and (eq (selected-window) window)
       (eq (window-buffer window) (romacs-browser-page-buffer page))
       (eq page romacs-browser-page) (romacs-browser--live-p)
       (not (active-minibuffer-window))
       (not (and (fboundp 'romacs-floater-keys-buffer) (romacs-floater-keys-buffer)))))

(defun romacs-browser--page-document (page)
  "Current document number of PAGE from its live state or buffer state."
  (plist-get (or (romacs-browser-page-state page) romacs-browser-state) :document))

(defun romacs-browser--open-menu (page window position targets document &optional event)
  "Offer a context menu for PAGE's DOCUMENT in WINDOW at POSITION using TARGETS."
  (let ((owner (and (window-live-p window) (window-buffer window))))
    (when (buffer-live-p owner)
      (with-current-buffer owner
        (when (and (romacs-browser--menu-here-p page window)
                   (equal (romacs-browser--page-document page) document))
          (setq romacs-browser-clicked (append (list :page page :document document) targets))
          (unwind-protect
              (let* ((map (context-menu-map event))
                     (choice (and romacs-browser-clicked
                                  (condition-case nil (x-popup-menu position map) (quit nil)))))
                ;; The menu reader and the command can each change buffers.
                (when (and choice (buffer-live-p owner))
                  (with-current-buffer owner
                    (when (and romacs-browser-clicked
                               (romacs-browser--menu-here-p page window)
                               (equal (romacs-browser--page-document page) document))
                      (condition-case-unless-debug err
                          (let ((last-input-event (or event last-input-event)))
                            (call-interactively (lookup-key map (vconcat choice))))
                        (error (message "%s" (error-message-string err))))))))
            (when (buffer-live-p owner)
              (with-current-buffer owner (setq romacs-browser-clicked nil)))))))))

(defun romacs-browser--show-menu (click)
  "Offer CLICK's commands while its window still owns the same document."
  (when (eq click romacs-browser--click)
    (romacs-browser--cancel-click)
    (let ((event (plist-get click :event)))
      (romacs-browser--open-menu (plist-get click :page) (posn-window (event-start event))
                                 event (plist-get click :targets) (plist-get click :document) event))))

(defun romacs-browser-context-menu-open ()
  "Open the page context menu from the keyboard, guarded like a click menu."
  (interactive nil romacs-browser-mode)
  (if (and romacs-browser-page (romacs-browser--live-p))
      (let* ((window (selected-window))
             (posn (posn-at-point))
             (xy (and posn (posn-x-y posn))))
        (romacs-browser--open-menu romacs-browser-page window
                                   (list (list (or (car xy) 0) (or (cdr xy) 0)) window)
                                   '(:kind page) (romacs-browser--page-document romacs-browser-page)))
    (context-menu-open)))

(defun romacs-browser--menu-end (page type plist)
  "Drop the waiting or open menu when PAGE ends or loads a new document."
  (cond
   ((memq type '(closed dead crashed))
    (when (eq page (plist-get romacs-browser--click :page)) (romacs-browser--cancel-click))
    (when (or (eq page (plist-get romacs-browser-clicked :page))
              (eq page romacs-browser-page))
      (romacs-browser--close-menu)))
   ((and (eq type 'state) (plist-member plist :document))
    (let ((doc (plist-get plist :document)))
      (when (and (eq page (plist-get romacs-browser--click :page))
                 (not (equal doc (plist-get romacs-browser--click :document))))
        (romacs-browser--cancel-click))
      (when (and romacs-browser-clicked
                 (eq page (plist-get romacs-browser-clicked :page))
                 (plist-member romacs-browser-clicked :document)
                 (not (equal doc (plist-get romacs-browser-clicked :document))))
        (romacs-browser--close-menu))))))

(defun romacs-browser--close-menu ()
  "Withdraw the menu of this buffer and invalidate any pending choice."
  (setq romacs-browser-clicked nil)
  (when (fboundp 'romacs-click-menu-dismiss)
    (romacs-click-menu-dismiss (current-buffer))))

(defun romacs-browser-menu-setup ()
  "Let the page have first refusal even with `context-menu-mode' on."
  (setq-local context-menu-functions '(romacs-browser-context-menu))
  (setq-local minor-mode-overriding-map-alist (cons '(context-menu-mode) minor-mode-overriding-map-alist))
  (add-hook 'romacs-browser-page-functions #'romacs-browser--menu-end -90 t))

(defun romacs-browser-context-menu (menu _click)
  "Add this page's commands to MENU for the current click or keyboard menu."
  (when romacs-browser-clicked
    (let ((n 0))
      (dolist (group (romacs-browser--menu-items romacs-browser-clicked romacs-browser-state))
        (when (> n 0)
          (define-key-after menu (vector (intern (format "separator-%d" n))) menu-bar-separator))
        (pcase-dolist (`(,command ,label ,enabled) group)
          (setq n (1+ n))
          (let ((key (cond ((null command) (intern (format "note-%d" n)))
                           ((eq command 'romacs-browser-menu-replace) (intern (format "spelling-%d" n)))
                           (t command))))
            (define-key-after menu (vector key)
              (if command
                  `(menu-item ,label ,(if (eq command key) command
                                       (lambda () (interactive) (romacs-browser-menu-replace label)))
                             :enable ,enabled)
                `(menu-item ,label nil))))))))
  menu)

(defun romacs-browser--clicked (field)
  "Get FIELD from the pointer click menu of this buffer's live page."
  (unless (and (romacs-browser-clicked-p)
               (eq (plist-get romacs-browser-clicked :page) romacs-browser-page)
               (romacs-browser--live-p))
    (user-error "This page has no active menu"))
  (plist-get romacs-browser-clicked field))

(defun romacs-browser-menu-edit (action value)
  "Ask Chromium to perform ACTION with VALUE in the clicked frame."
  (let ((serial (romacs-browser--clicked :serial)))
    (romacs-browser-call romacs-browser-page "Romacs.page.menu" (list :serial serial action value))))

(defun romacs-browser-menu-replace (word)
  "Replace the spelling at the click with WORD."
  (romacs-browser-menu-edit :replace word))

(defun romacs-browser-menu-open-link ()
  "Open the clicked link in a new browser buffer."
  (interactive nil romacs-browser-mode)
  (romacs-browser-open-new-buffer (romacs-browser--clicked :link)))

(defun romacs-browser-menu-copy-link ()
  "Copy the original address of the clicked link."
  (interactive nil romacs-browser-mode)
  (romacs-browser--copy-url (romacs-browser--clicked :raw-link)))

(defun romacs-browser-menu-copy-image ()
  "Copy the address of the clicked image."
  (interactive nil romacs-browser-mode)
  (romacs-browser--copy-url (romacs-browser--clicked :image)))

(defun romacs-browser-menu-save-image ()
  "Ask the clicked page to download the image."
  (interactive nil romacs-browser-mode)
  (romacs-browser-call romacs-browser-page "Romacs.page.menu" (list :save (romacs-browser--clicked :image))))

(provide 'romacs-browser-menu)
;;; romacs-browser-menu.el ends here
