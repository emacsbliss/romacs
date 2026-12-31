;;; romacs-browser-menu-tests.el --- Page context menus  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-browser-mode)

(ert-deftest romacs-browser-menu-targets ()
  "Keep both targets, protect password text and never run a script URL."
  (let ((groups (romacs-browser--menu-items
                 '(:link "https://example.org/" :raw-link "https://example.org/" :image "data:image/png;base64,abc")
                 nil nil)))
    (should (equal groups '(((romacs-browser-menu-open-link "Open Link in New Buffer" t)
                             (romacs-browser-menu-copy-link "Copy Link URL" t))
                            ((romacs-browser-menu-save-image "Save Image…" t)
                             (romacs-browser-menu-copy-image "Copy Image URL" t))))))
  (should (equal (romacs-browser--menu-items '(:link "javascript:x()" :raw-link "javascript:x()") nil nil)
                 '(((romacs-browser-menu-copy-link "Copy Link URL" t)))))
  (should (equal (romacs-browser--menu-items '(:editable t :selection "••" :edit-flags 16) nil t)
                 '(((romacs-browser-kill-region "Cut" nil) (romacs-browser-kill-ring-save "Copy" nil)
                    (romacs-browser-yank "Paste" t)))))
  (should (equal (romacs-browser--menu-items
                  '(:editable t :edit-flags 28 :selection "helo" :misspelling "helo"
                    :suggestions ("--no" "hello" "a\nb" "a\u202eb")) nil nil)
                 '(((romacs-browser-menu-replace "hello" t))
                   ((romacs-browser-kill-region "Cut" t) (romacs-browser-kill-ring-save "Copy" t)
                    (romacs-browser-yank "Paste" nil))))))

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

(provide 'romacs-browser-menu-tests)
;;; romacs-browser-menu-tests.el ends here
