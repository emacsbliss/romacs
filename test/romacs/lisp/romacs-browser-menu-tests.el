;;; romacs-browser-menu-tests.el --- Page context menus  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-browser-mode)
(require 'romacs-click-menu)

(ert-deftest romacs-browser-menu-targets ()
  "Keep both targets, protect password text and never run a script URL."
  (let ((groups (romacs-browser--menu-items
                 '(:link "https://example.org/" :raw-link "https://example.org/" :image "data:image/png;base64,abc")
                 nil)))
    (should (equal groups '(((romacs-browser-menu-open-link "Open Link in New Buffer" t)
                             (romacs-browser-menu-copy-link "Copy Link URL" t))
                            ((romacs-browser-menu-save-image "Save Image…" t)
                             (romacs-browser-menu-copy-image "Copy Image URL" t))))))
  (should (equal (romacs-browser--menu-items '(:image "" :omitted ("image")) nil)
                 '(((nil "Image URL Unavailable" nil)))))
  (should (equal (romacs-browser--menu-items '(:link "javascript:x()" :raw-link "javascript:x()") nil)
                 '(((romacs-browser-menu-copy-link "Copy Link URL" t)))))
  (should (equal (romacs-browser--menu-items '(:editable t :selection "••" :edit-flags 16) nil)
                 '(((romacs-browser-kill-region "Cut" nil) (romacs-browser-kill-ring-save "Copy" nil)
                    (romacs-browser-yank "Paste" t)))))
  (should (equal (romacs-browser--menu-items
                  '(:editable t :edit-flags 12 :selection "helo" :misspelling "helo"
                    :suggestions ("--no" "hello" "a\nb" "a\u202eb")) nil)
                 '(((romacs-browser-menu-replace "hello" t))
                   ((romacs-browser-kill-region "Cut" t) (romacs-browser-kill-ring-save "Copy" t)
                    (romacs-browser-yank "Paste" nil))))))

(ert-deftest romacs-browser-menu-paste-from-desktop ()
  "An empty kill ring still lets Paste take text from the desktop on demand."
  (with-temp-buffer
    (romacs-browser-mode)
    (let ((kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-paste-function (lambda () "from desktop"))
          (romacs-browser-page 7) (romacs-browser-clicked '(:page 7 :serial 3 :editable t :edit-flags 16)))
      (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) nil))
                ((symbol-function 'romacs-browser-call) (lambda (_page _method args) args)))
        (let* ((map (romacs-browser-context-menu (make-sparse-keymap) nil))
               (row (car (last (romacs-click-menu--rows map)))))
          (should (romacs-click-menu-row-enabled row))
          (should-not kill-ring)
          (should (equal (funcall (car (romacs-click-menu-row-path row))) '(:serial 3 :paste "from desktop")))
          (let ((kill-ring nil) (kill-ring-yank-pointer nil)
                (interprogram-paste-function (lambda () nil)) called)
            (cl-letf (((symbol-function 'romacs-browser-call) (lambda (&rest _) (setq called t))))
              (should (equal (cadr (should-error (funcall (car (romacs-click-menu-row-path row)))))
                             "Kill ring is empty"))
              (should-not called)))
          ;; When opened from a late-reply timer, a failing command messages plainly.
          (save-window-excursion
            (switch-to-buffer (current-buffer))
            (let* ((romacs-browser--buffers (make-hash-table))
                   (pos (list (selected-window) 1 '(3 . 2) 0 nil 1 '(0 . 0) nil '(0 . 0) '(8 . 16)))
                   (click (list :event (list 'down-mouse-3 pos) :page 7 :released t
                                :targets '(:serial 3 :editable t :edit-flags 16)))
                   (romacs-browser--click click) (romacs-browser-clicked nil)
                   (kill-ring nil) (kill-ring-yank-pointer nil)
                   (interprogram-paste-function (lambda () nil))
                   shown called)
              (puthash 7 (current-buffer) romacs-browser--buffers)
              (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) '(:dead nil)))
                        ((symbol-function 'x-popup-menu) (lambda (_ _) '(romacs-browser-yank)))
                        ((symbol-function 'romacs-browser-call) (lambda (&rest _) (setq called t)))
                        ((symbol-function 'message) (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
                (romacs-browser--show-menu click)
                (should (equal shown "Kill ring is empty"))
                (should-not called)
                (should-not romacs-browser-clicked)))))))))

(ert-deftest romacs-browser-menu-busy-page ()
  "A late record for the previous press cannot steal this click."
  (let* ((click '(:page 7 :xy (24 . 32) :released t))
         (first '(:serial 1 :x 24 :y 32 :selection "old"))
         (new '(:serial 2 :x 24 :y 32 :selection "new"))
         (waiting (romacs-browser--menu-step click 7 first)))
    (should (equal (plist-get (romacs-browser--menu-step waiting 7 new) :targets) new))
    (let ((other (romacs-browser--menu-step click 7 '(:serial 1 :x 160 :y 160))))
      (should (equal (plist-get (romacs-browser--menu-step other 7 new) :targets) new)))
    ;; A second record during the popup can renew the token, but the
    ;; command must never act on text the menu did not describe.
    (with-temp-buffer
      (let ((romacs-browser-page 7) (romacs-browser--buffers (make-hash-table)) (romacs-browser--click nil)
            (romacs-browser-clicked (append '(:page 7) first)))
        (puthash 7 (current-buffer) romacs-browser--buffers)
        (romacs-browser-menu-handle 7 '(:serial 2 :x 25 :y 31 :selection "old"))
        (should (equal (plist-get romacs-browser-clicked :serial) 2))
        (romacs-browser-menu-handle 7 '(:serial 3 :x 25 :y 31 :selection "changed"))
        (should-not romacs-browser-clicked)))))

(ert-deftest romacs-browser-menu-waits-for-up ()
  "One matching click and reply make one menu after up, in either order."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (romacs-browser-mode)
      (let* ((romacs-browser-page 7) (romacs-browser--buffers (make-hash-table))
             (context-menu-mode t) (romacs-browser--click nil) (romacs--key-read-functions nil)
             (pos (list (selected-window) 1 '(3 . 2) 0 nil 1 '(0 . 0) nil '(0 . 0) '(8 . 16)))
             (down (list 'down-mouse-3 pos)) (up (list 'mouse-3 pos))
             (target '(:x 24 :y 32 :link "https://a/" :raw-link "https://a/"))
             actions later)
        (puthash 7 (current-buffer) romacs-browser--buffers)
        (should (eq (key-binding [down-mouse-3]) 'romacs-browser-mouse-down))
        (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_page) '(:dead nil)))
                  ((symbol-function 'romacs-browser--mouse)
                   (lambda (_page action &rest _) (push (or (car-safe action) action) actions)))
                  ((symbol-function 'run-at-time)
                   (lambda (_time _repeat fun arg) (setq later (lambda () (funcall fun arg)))))
                  ((symbol-function 'x-popup-menu)
                   (lambda (event map)
                     (should (eq event down))
                     (should (eq (lookup-key map [romacs-browser-menu-open-link]) 'romacs-browser-menu-open-link))
                     (push 'menu actions) nil)))
          (dolist (order '(early late rounded moved interrupted no-click))
            (setq actions nil later nil)
            (unless (eq order 'no-click) (romacs-browser-mouse-down down))
            (when (eq order 'early) (romacs-browser-menu-handle 7 target))
            (run-hook-with-args 'romacs--key-read-functions up)
            (unless (eq order 'no-click) (romacs-browser-mouse-up up))
            (romacs-browser-menu-handle
             7 (pcase order ('moved '(:x 26 :y 32)) ('rounded '(:x 24 :y 33 :link "https://a/")) (_ target)))
            (when (eq order 'interrupted) (run-hook-with-args 'romacs--key-read-functions ?x))
            (when later (funcall later))
            (should (equal (reverse actions)
                           (pcase order
                             ((or 'early 'late 'rounded) '(move down up menu))
                             ('no-click nil)
                             (_ '(move down up)))))))))))

(ert-deftest romacs-browser-menu-ignores-non-menu-press ()
  "A plain left or middle press cancels a waiting menu; Control-click arms one."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (romacs-browser-mode)
      (let* ((romacs-browser-page 7) (romacs-browser--buffers (make-hash-table))
             (romacs-browser--click nil) (romacs--key-read-functions nil)
             (pos (list (selected-window) 1 '(3 . 2) 0 nil 1 '(0 . 0) nil '(0 . 0) '(8 . 16)))
             (target '(:serial 1 :x 24 :y 32 :editable t :edit-flags 252 :selection "example"))
             opened later)
        (puthash 7 (current-buffer) romacs-browser--buffers)
        (cl-flet ((click (down up)
                    (let ((d (list down pos)) (u (list up pos)))
                      (run-hook-with-args 'romacs--key-read-functions d)
                      (romacs-browser-mouse-down d)
                      (run-hook-with-args 'romacs--key-read-functions u)
                      (romacs-browser-mouse-up u))))
          (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) '(:dead nil)))
                    ((symbol-function 'romacs-browser--mouse) (lambda (&rest _) nil))
                    ((symbol-function 'run-at-time) (lambda (_ _ fun arg) (setq later (lambda () (funcall fun arg)))))
                    ((symbol-function 'x-popup-menu) (lambda (ev _) (push (car ev) opened) nil)))
            (let ((system-type 'gnu/linux))
              (dolist (pair '((down-mouse-1 mouse-1) (down-mouse-2 mouse-2) (C-down-mouse-1 C-mouse-1)))
                (setq opened nil later nil)
                (click 'down-mouse-3 'mouse-3)
                (click (car pair) (cadr pair))
                (romacs-browser-menu-handle 7 target)
                (when later (funcall later))
                (should-not opened)
                (should-not romacs-browser--click)))
            (let ((system-type 'darwin))
              (setq opened nil later nil)
              (click 'C-down-mouse-1 'C-mouse-1)
              (romacs-browser-menu-handle 7 target)
              (when later (funcall later))
              (should (equal opened '(C-down-mouse-1))))))))))

(ert-deftest romacs-browser-menu-end-leaves-unrelated-floater-alone ()
  "Closing a page dismisses only its own click menu, never another floater."
  (save-window-excursion
    (with-temp-buffer
      (let ((page-buf (current-buffer))
            (other-buf (generate-new-buffer " *other-origin*"))
            (floater (generate-new-buffer " *other-floater*"))
            (menu-buf (generate-new-buffer " *page-click-menu*"))
            dismissed)
        (unwind-protect
            (progn
              (switch-to-buffer page-buf)
              (romacs-browser-mode)
              (let ((romacs-browser-page 7) (romacs-browser--buffers (make-hash-table))
                    (romacs-browser-clicked '(:page 7 :serial 1)))
                (puthash 7 page-buf romacs-browser--buffers)
                (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) '(:dead nil)))
                          ((symbol-function 'romacs-popup-dismiss) (lambda (&optional b) (push b dismissed))))
                  ;; Unrelated non-click-menu floater taking keys stays open and blocks new menu.
                  (let ((romacs-floater--keys-buffer floater))
                    (should-not (romacs-browser--menu-here-p 7 (selected-window)))
                    (romacs-browser--menu-end 7 'closed nil)
                    (should-not dismissed))
                  ;; Click menu for another buffer stays open.
                  (with-current-buffer menu-buf
                    (romacs-click-menu-mode)
                    (setq romacs-click-menu--origin (cons (selected-window) other-buf)))
                  (let ((romacs-floater--keys-buffer menu-buf) (romacs-browser-clicked '(:page 7 :serial 1)))
                    (romacs-browser--menu-end 7 'closed nil)
                    (should-not dismissed))
                  ;; Click menu for this page's buffer is dismissed.
                  (with-current-buffer menu-buf
                    (setq romacs-click-menu--origin (cons (selected-window) page-buf)))
                  (let ((romacs-floater--keys-buffer menu-buf) (romacs-browser-clicked '(:page 7 :serial 1)))
                    (romacs-browser--menu-end 7 'crashed nil)
                    (should (equal dismissed (list menu-buf)))))))
          (kill-buffer other-buf) (kill-buffer floater) (kill-buffer menu-buf))))))

(defun romacs-browser-menu-tests--run-guard (popup opener menu-buf case cmd open-fn)
  "Run OPEN-FN for POPUP, apply guard CASE while the menu shows, and pick CMD."
  (let ((url "https://a.example/") (doc 1) (kill-ring nil) (interprogram-cut-function nil) dismissed ran)
    (switch-to-buffer popup)
    (with-current-buffer menu-buf
      (romacs-click-menu-mode)
      (setq romacs-click-menu--origin (cons (selected-window) popup)))
    (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) (list :url url :document doc :dead nil)))
              ((symbol-function 'romacs-popup-dismiss) (lambda (&optional b) (push b dismissed)))
              ((symbol-function 'romacs-browser--go) (lambda (p a) (push (list p a) ran)))
              ((symbol-function 'x-popup-menu)
               (lambda (_ map)
                 (should (eq (lookup-key map (vector cmd)) cmd))
                 (let ((romacs-floater--keys-buffer menu-buf))
                   (pcase case
                     ('popup-closed (romacs-browser--menu-end 9 'closed nil) (switch-to-buffer opener))
                     ('other-buffer (switch-to-buffer opener))
                     ('navigated (setq url "https://b.example/" doc 2)
                                 (romacs-browser--menu-end 9 'state (list :url url :document doc)))
                     ('same-url-reload (setq doc 2)
                                       (romacs-browser--menu-end 9 'state (list :url url :document doc)))
                     ('replace-state (setq url "https://a.example/?time=45")
                                     (romacs-browser--menu-end 9 'state (list :url url :document doc)))))
                 (list cmd))))
      (funcall open-fn))
    (cons (or ran kill-ring) dismissed)))

(ert-deftest romacs-browser-menu-keyboard-guards ()
  "Page menus follow document identity: close on reload/close, survive replaceState."
  (save-window-excursion
    (let ((opener (generate-new-buffer " *opener*")) (popup (generate-new-buffer " *popup*"))
          (menu-buf (generate-new-buffer " *kbd-menu*")) (romacs-browser--buffers (make-hash-table)))
      (unwind-protect
          (progn
            (with-current-buffer opener
              (romacs-browser-mode) (setq romacs-browser-page 1) (puthash 1 opener romacs-browser--buffers))
            (with-current-buffer popup
              (romacs-browser-mode) (setq romacs-browser-page 9) (puthash 9 popup romacs-browser--buffers)
              (setq romacs-browser-state '(:url "https://a.example/" :document 1 :can-go-back t :can-go-forward t)))
            (switch-to-buffer popup)
            (should (eq (key-binding [S-f10]) 'romacs-browser-context-menu-open))
            ;; Normal keyboard choice and same-document replaceState both run on their own page.
            (dolist (case '(same replace-state))
              (let ((res (romacs-browser-menu-tests--run-guard
                          popup opener menu-buf case 'romacs-browser-reload #'romacs-browser-context-menu-open)))
                (should (equal (car res) '((9 reload))))
                (should-not (cdr res))))
            ;; Closed popup, switched buffer, new URL, and same-URL reload all refuse execution.
            (dolist (case '(popup-closed other-buffer navigated same-url-reload))
              (dolist (cmd '(romacs-browser-back romacs-browser-forward romacs-browser-reload romacs-browser-copy-url))
                (let ((res (romacs-browser-menu-tests--run-guard
                            popup opener menu-buf case cmd #'romacs-browser-context-menu-open)))
                  (should-not (car res))
                  (when (memq case '(popup-closed navigated same-url-reload))
                    (should (equal (cdr res) (list menu-buf)))))))
            ;; Click menu whose window shows another buffer before choice runs nothing.
            (let* ((pos (list (selected-window) 1 '(3 . 2) 0 nil 1 '(0 . 0) nil '(0 . 0) '(8 . 16)))
                   (click (list :event (list 'down-mouse-3 pos) :page 9 :document 1 :released t :targets '(:serial 1))))
              (should-not (car (romacs-browser-menu-tests--run-guard
                                popup opener menu-buf 'other-buffer 'romacs-browser-reload
                                (lambda () (let ((romacs-browser--click click)) (romacs-browser--show-menu click))))))))
        (kill-buffer opener) (kill-buffer popup) (kill-buffer menu-buf)))))

(ert-deftest romacs-browser-menu-held-press-across-document ()
  "Holding button 3 while the page loads a new document opens no stale menu."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (romacs-browser-mode)
      (let* ((romacs-browser-page 7) (romacs-browser--buffers (make-hash-table))
             (romacs-browser--click nil) (romacs--key-read-functions nil)
             (pos (list (selected-window) 1 '(3 . 2) 0 nil 1 '(0 . 0) nil '(0 . 0) '(8 . 16)))
             (doc 1) (url "https://a.example/") opened)
        (puthash 7 (current-buffer) romacs-browser--buffers)
        (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) (list :url url :document doc :dead nil)))
                  ((symbol-function 'romacs-browser--mouse) (lambda (&rest _) nil))
                  ((symbol-function 'x-popup-menu) (lambda (_ _) (push 'opened opened) nil)))
          (romacs-browser-mouse-down (list 'down-mouse-3 pos))
          (romacs-browser-menu-handle 7 '(:serial 1 :x 24 :y 32 :link "https://a.example/old" :raw-link "https://a.example/old"))
          ;; Page moves to a new document while button 3 is still held.
          (setq doc 2 url "https://a.example/arrival")
          (romacs-browser--menu-end 7 'state (list :url url :document doc))
          (run-hook-with-args 'romacs--key-read-functions (list 'mouse-3 pos))
          (romacs-browser-mouse-up (list 'mouse-3 pos))
          (should-not opened)
          (should-not romacs-browser--click))))))

(ert-deftest romacs-browser-menu-keyboard-kill-commands ()
  "User Copy, Paste and Cut items work from the S-F10 keyboard menu."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (romacs-browser-mode)
      (add-hook 'context-menu-functions
                (lambda (m _c)
                  (define-key-after m [my-copy] '(menu-item "My copy" romacs-browser-kill-ring-save))
                  (define-key-after m [my-paste] '(menu-item "My paste" romacs-browser-yank))
                  (define-key-after m [my-cut] '(menu-item "My cut" romacs-browser-kill-region))
                  m)
                nil t)
      (let ((romacs-browser-page 7) (romacs-browser--buffers (make-hash-table))
            (romacs-browser-state '(:url "https://a.example/"))
            (interprogram-paste-function nil) (interprogram-cut-function nil)
            (kill-ring '("USERPASTE")) (kill-ring-yank-pointer nil)
            calls pasted)
        (puthash 7 (current-buffer) romacs-browser--buffers)
        (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) '(:url "https://a.example/" :dead nil)))
                  ((symbol-function 'romacs-browser--focus) (lambda (p flag) (push (list 'focus p flag) pasted)))
                  ((symbol-function 'romacs-browser--text) (lambda (p s) (push (list 'text p s) pasted)))
                  ((symbol-function 'romacs-browser-call)
                   (lambda (_p method args &optional _t)
                     (push method calls)
                     (should (equal method "Runtime.evaluate"))
                     (if (string-search "setRangeText" (plist-get args :expression))
                         '(:result (:value (:status "killed" :text "main text")))
                       '(:result (:value "main text"))))))
          (dolist (pair '((my-copy . "main text") (my-paste . paste) (my-cut . "main text")))
            (setq kill-ring '("USERPASTE") kill-ring-yank-pointer nil calls nil pasted nil)
            (cl-letf (((symbol-function 'x-popup-menu) (lambda (_ _) (list (car pair)))))
              (romacs-browser-context-menu-open))
            (if (eq (cdr pair) 'paste)
                (should (equal (reverse pasted) '((focus 7 t) (text 7 "USERPASTE"))))
              (should (equal (car kill-ring) (cdr pair)))
              (should (equal calls '("Runtime.evaluate"))))))))))

(provide 'romacs-browser-menu-tests)
;;; romacs-browser-menu-tests.el ends here
