;;; romacs-browser-private-tests.el --- Private browser policy  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-browser-mode)
(require 'romacs-browser-eww)
(require 'romacs-pane-header)
(require 'savehist)
(require 'browse-url)
(require 'warm-restart-kept-out)

(defmacro romacs-browser-private-tests--pages (&rest body)
  "Run BODY with browser requests recorded in OPENS and no helper."
  (declare (indent 0))
  `(save-window-excursion
     (let ((romacs-browser--buffers (make-hash-table))
           (romacs-browser-opened-functions nil)
           (romacs-browser-restore-pages t)
           (opens nil))
       (cl-letf (((symbol-function 'romacs-browser--open)
                  (lambda (&rest args) (push args opens) (length opens)))
                 ((symbol-function 'romacs-browser--bind-surface) (lambda (_) 0))
                 ((symbol-function 'romacs-browser--unbind-surface) #'ignore)
                 ((symbol-function 'romacs-browser--focus) #'ignore)
                 ((symbol-function 'romacs-browser--close) #'ignore)
                 ((symbol-function 'romacs-browser-page-state)
                  (lambda (_) '(:url "https://private.example/" :title "Secret title")))
                 ((symbol-function 'romacs-browser-status) #'ignore))
         (unwind-protect (progn ,@body)
           (dolist (page (romacs-browser-pages))
             (when-let* ((buffer (romacs-browser-page-buffer page)))
               (kill-buffer buffer))))))))

(ert-deftest romacs-browser-private-opens-and-reopens ()
  "A private page, a link from it and a retry all request the private profile."
  (romacs-browser-private-tests--pages
    (should (eq (lookup-key ctl-x-map "wp") 'romacs-browser-private))
    (should (eq (lookup-key ctl-x-map "ww") 'romacs-browser))
    (let ((romacs-browser-cef-path nil)
          (browse-url-secondary-browser-function (lambda (&rest _) (ert-fail "Fallback"))))
      (romacs-browser-private "https://private.example/")
      (should romacs-browser-private-p)
      (should (string-match-p "Private" (romacs-browser--badge)))
      (cl-letf (((symbol-function 'romacs-browser-page-state)
                 (lambda (_) '(:dead t :url "https://private.example/"))))
        (romacs-browser-reload))
      (cl-letf (((symbol-function 'romacs-browser-hint-select)
                 (lambda (&rest _) '(:href "https://link.example/"))))
        (romacs-browser-follow-hint-new-buffer))
      (should romacs-browser-private-p)
      (romacs-browser-browse-url "https://more.example/")
      (should (equal (mapcar (lambda (args) (nth 6 args)) opens) '(t t t t)))
      (romacs-browser "https://normal.example/")
      (should-not romacs-browser-private-p)
      (should (= (length (car opens)) 6)))))

(ert-deftest romacs-browser-private-records ()
  "State changes and failures must not persist a URL or a page title."
  (romacs-browser-private-tests--pages
    (let* ((dir (make-temp-file "browser-private" t))
           (romacs-browser-history-file (expand-file-name "history" dir))
           (log (expand-file-name "browser.log" dir)))
      (unwind-protect
          (cl-letf (((symbol-function 'romacs-browser-log-file) (lambda () log)))
            (romacs-browser-private "https://private.example/")
            (romacs-browser--deliver romacs-browser-page 'state (romacs-browser-page-state romacs-browser-page))
            (romacs-browser--deliver romacs-browser-page 'load-finished nil)
            (romacs-browser--deliver romacs-browser-page 'load-failed '(:message "Secret title"))
            (should-not (string-match-p "Secret\\|private.example" (buffer-name)))
            (should-not desktop-save-buffer)
            (should (warm-restart-kept-out-reason))
            (should-not (romacs-browser--desktop-save nil))
            (should-not (file-exists-p log))
            (should-not (file-exists-p romacs-browser-history-file)))
        (delete-directory dir t)))))

(ert-deftest romacs-browser-private-popup-without-opener ()
  "Even an orphaned popup is private before attachment and first title."
  (romacs-browser-private-tests--pages
    (let ((attached nil))
      (cl-letf (((symbol-function 'romacs-browser--bind-surface)
                 (lambda (_) (setq attached romacs-browser-private-p) 0)))
        (with-current-buffer
            (romacs-browser-popup-open 99 '(:popup-page 100 :private t :disposition background-tab))
          (should attached)
          (should (warm-restart-kept-out-reason))
          (should-not (string-match-p "Secret" (buffer-name))))))))

(defun romacs-browser-private-tests--answer (_prompt &optional _initial history &rest _)
  "Supply a value and exercise the real HISTORY recording path in batch."
  (romacs--minibuf-record-history (or history 'minibuffer-history) "private-marker" nil)
  "private-marker")

(ert-deftest romacs-browser-private-command-history ()
  "M-x records the call before it runs.  No private answer may be saved."
  (romacs-browser-private-tests--pages
    (let ((command-history nil) (minibuffer-history '("ordinary")) (romacs-browser-url-history nil)
          (savehist-file (make-temp-file "private-savehist"))
          (kill-ring nil) (interprogram-cut-function nil) (file-name-history nil)
          (savehist-additional-variables '(command-history minibuffer-history romacs-browser-url-history kill-ring))
          (savehist-minibuffer-history-variables nil))
      (unwind-protect
          (cl-letf (((symbol-function 'read-string) #'romacs-browser-private-tests--answer)
                    ((symbol-function 'completing-read)
                     (lambda (&rest args) (romacs-browser-private-tests--answer nil nil (nth 5 args))))
                    ((symbol-function 'read-file-name)
                     (lambda (&rest _) (romacs-browser-private-tests--answer nil nil 'file-name-history)))
                    ((symbol-function 'romacs-browser-navigate) #'ignore)
                    ((symbol-function 'romacs-browser--eval) (lambda (&rest _) t)))
            (dolist (command '(romacs-browser-private romacs-browser-open romacs-browser-open-new-buffer
                               romacs-browser-find romacs-browser-find-backward eww eww-open-file))
              (command-execute command 'record))
            (should (equal romacs-browser--find-text "private-marker"))
            (should command-history)
            (should-not (string-search "private-marker" (prin1-to-string command-history)))
            (should-not romacs-browser-url-history)
            (should-not file-name-history)
            (should (equal minibuffer-history '("ordinary")))
            (romacs-browser-copy-url)
            (should (equal (car kill-ring) "https://private.example/"))
            (savehist-save)
            (with-temp-buffer
              (insert-file-contents savehist-file)
              (should (string-search "ordinary" (buffer-string)))
              (should-not (string-search "private.example" (buffer-string)))
              (should-not (string-search "private-marker" (buffer-string)))))
        (delete-file savehist-file)))))

(ert-deftest romacs-browser-private-queued-dialog ()
  "A live private page keeps prompt input and permission choices local."
  (romacs-browser-private-tests--pages
    (let ((romacs-browser-dialogs--queue nil) (romacs-browser-dialogs--asking t)
          (romacs-browser-dialogs--timer nil) (minibuffer-history nil)
          (romacs-browser-permissions '((("https://site" . "camera") . allow)))
          (answers nil))
      (romacs-browser-private "https://private.example/")
      (romacs-browser--deliver romacs-browser-page 'prompt '(:prompt 1 :type prompt :message "Input"))
      (romacs-browser--deliver romacs-browser-page 'prompt
                               '(:prompt 2 :type permission :origin "https://site" :permissions ("camera")))
      (romacs-browser "about:blank")
      (setq romacs-browser-dialogs--asking nil)
      (cl-letf (((symbol-function 'romacs-browser-answer)
                 (lambda (id ok values) (push (list id ok values) answers)))
                ((symbol-function 'read-string) #'romacs-browser-private-tests--answer)
                ((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?n)))
                ((symbol-function 'romacs-browser-dialogs--schedule) #'ignore))
        (let ((noninteractive nil))
          (romacs-browser-dialogs--next)
          (romacs-browser-dialogs--next)))
      (should (equal answers '((2 nil nil) (1 t ("private-marker")))))
      (should-not minibuffer-history))))

(ert-deftest romacs-browser-private-queued-dialog-after-close ()
  "Refuse stale questions before asking, even after the closed event."
  (romacs-browser-private-tests--pages
    (let* ((romacs-browser-dialogs--queue nil) (romacs-browser-dialogs--asking t)
           (romacs-browser-dialogs--timer nil)
           (buffer (romacs-browser-private "about:blank"))
           (page romacs-browser-page)
           asked answers
           (romacs-browser-dialogs-ask-function
            (lambda (id _) (push id asked) (list t))))
      (romacs-browser--deliver page 'prompt '(:prompt 1 :type prompt))
      (romacs-browser--deliver page 'prompt '(:prompt 2 :type permission))
      (romacs-browser--deliver 99 'prompt '(:prompt 3 :type confirm))
      (kill-buffer buffer)
      (setq romacs-browser-dialogs--asking nil)
      (cl-letf (((symbol-function 'romacs-browser-answer)
                 (lambda (id ok &optional _) (push (list id ok) answers)))
                ((symbol-function 'romacs-browser-dialogs--schedule) #'ignore))
        (let ((noninteractive nil))
          (romacs-browser-dialogs--next)
          (romacs-browser--deliver page 'closed nil)
          (romacs-browser-dialogs--next)
          (romacs-browser-dialogs--next)))
      (should (equal asked '(99)))
      (should (equal answers '((3 t) (2 nil) (1 nil)))))))

(ert-deftest romacs-browser-private-download ()
  "A download must not announce or retain a private URL even after its page closes."
  (romacs-browser-private-tests--pages
    (let ((romacs-browser-downloads nil)
          (romacs-browser-downloads--by-id (make-hash-table))
          (romacs-browser-downloads--live (make-hash-table))
          (event '(:download 1 :status progress :url "https://private.example/" :path "" :received 0)))
      (let* ((buffer (romacs-browser-private "https://private.example/"))
             (page romacs-browser-page))
        (romacs-browser--deliver page 'download event)
        (should-not (string-search "private.example" (romacs-browser-downloads--describe (car romacs-browser-downloads))))
        (kill-buffer buffer)
        (romacs-browser--deliver page 'download (plist-put (copy-sequence event) :status 'canceled))
        (should-not (string-search "private.example" (prin1-to-string romacs-browser-downloads)))))))

(ert-deftest romacs-browser-private-first-download-event-after-close ()
  "The helper redacts even the first update after a private page is gone."
  (romacs-browser-private-tests--pages
    (let* ((romacs-browser-downloads nil)
           (romacs-browser-downloads--by-id (make-hash-table))
           (romacs-browser-downloads--live (make-hash-table))
           (buffer (romacs-browser-private "https://private.example/"))
           (page romacs-browser-page))
      (kill-buffer buffer)
      (should-not (romacs-browser-page-buffer page))
      (romacs-browser--deliver page 'download '(:download 1 :status canceled :url "" :path "" :received 0))
      (should (equal (romacs-browser-downloads--describe (car romacs-browser-downloads))
                     "Download canceled")))))

(ert-deftest romacs-browser-private-browse-url ()
  "M-x browse-url keeps the private answer out of both histories."
  (romacs-browser-private-tests--pages
    (let ((command-history nil) (minibuffer-history nil)
          (browse-url-browser-function #'romacs-browser-browse-url)
          (last-nonmenu-event nil))
      (romacs-browser-private "about:blank")
      (cl-letf (((symbol-function 'read-string) #'romacs-browser-private-tests--answer))
        (command-execute 'browse-url 'record)
        (should (equal (caar opens) (romacs-browser-url-from-input "private-marker")))
        (should (nth 6 (car opens)))
        (should-not (string-search "private-marker" (prin1-to-string command-history)))
        (should-not minibuffer-history)
        (romacs-browser "about:blank")
        (let ((browse-url-browser-function #'list)
              (browse-url-new-window-flag t))
          (should (equal (call-interactively #'browse-url) '("private-marker" t)))
          (should (equal minibuffer-history '("private-marker")))
          (should (equal (browse-url "about:blank" nil) '("about:blank" nil))))))))

(ert-deftest romacs-browser-private-browse-url-with-kind ()
  "Default to private browsing and hand off only an explicit external choice."
  (romacs-browser-private-tests--pages
    (let ((command-history nil) (minibuffer-history nil) (last-nonmenu-event nil)
          (browse-url-browser-function #'romacs-browser-browse-url)
          (browse-url-secondary-browser-function #'browse-url-firefox)
          (romacs-browser-cef-path nil)
          (kind "internal") default external)
      (romacs-browser-private "about:blank")
      (cl-letf (((symbol-function 'read-string) #'romacs-browser-private-tests--answer)
                ((symbol-function 'completing-read)
                 (lambda (_prompt _table &rest args) (setq default (nth 4 args)) kind))
                ((symbol-function 'browse-url-firefox) (lambda (url &rest _) (push url external))))
        (command-execute 'browse-url-with-browser-kind 'record)
        (should-not (string-search "private-marker" (prin1-to-string command-history)))
        (should-not minibuffer-history)
        (should (equal default "internal"))
        (should-not external)
        (should (nth 6 (car opens)))
        (should (equal (caar opens) (romacs-browser-url-from-input "private-marker")))
        (setq kind "external")
        (command-execute 'browse-url-with-browser-kind 'record)
        (should (equal external '("private-marker")))
        (should-not (string-search "private-marker" (prin1-to-string command-history)))
        (should-not minibuffer-history)
        (romacs-browser "about:blank")
        (command-execute 'browse-url-with-browser-kind 'record)
        (should (equal default "external"))
        (should (equal external '("private-marker" "private-marker")))
        (should (equal minibuffer-history '("private-marker")))))))

(ert-deftest romacs-browser-private-external-without-launcher ()
  "An unavailable external browser cannot silently open another private pane."
  (romacs-browser-private-tests--pages
    (let ((browse-url-browser-function #'romacs-browser-browse-url)
          (browse-url-secondary-browser-function #'browse-url-default-browser)
          (browse-url--inhibit-pgtk t) (system-type 'gnu/linux)
          (url "https://private.example/"))
      (romacs-browser-private "about:blank")
      (cl-letf (((symbol-function 'browse-url-can-use-xdg-open) #'ignore)
                ((symbol-function 'executable-find) #'ignore)
                ((symbol-function 'romacs-browser-cef-runtime) #'always))
        (let ((err (should-error (browse-url-with-browser-kind 'external url) :type 'user-error)))
          (should (string-match-p "external browser" (error-message-string err))))
        (should (= (length opens) 1))
        (romacs-browser "about:blank")
        (browse-url-default-browser "https://regular.example/")
        (should (equal (caar opens) "https://regular.example/"))
        (should (= (length (car opens)) 6))))))

(ert-deftest romacs-browser-private-site-adblock ()
  "A private page cannot add its host to the shared blocking policy."
  (romacs-browser-private-tests--pages
    (let ((romacs-browser-adblock-disabled-sites '("ordinary.example")))
      (romacs-browser-private "https://private.example/")
      (cl-letf (((symbol-function 'romacs-browser-adblock--sync) #'ignore)
                ((symbol-function 'romacs-browser--go) #'ignore))
        (let ((err (should-error (call-interactively (key-binding (kbd "C-c C-a"))) :type 'user-error)))
          (should-not (string-search "private.example" (error-message-string err))))
        (should (equal romacs-browser-adblock-disabled-sites '("ordinary.example")))))))

(ert-deftest romacs-browser-private-download-needs-a-destination ()
  "A private download always asks, and cannot save unattended."
  (let* ((romacs-browser-downloads--live (make-hash-table))
         (romacs-browser-download-prompt nil)
         (romacs-browser-download-directory (make-temp-file "private-download" t))
         (chosen (expand-file-name "chosen" romacs-browser-download-directory))
         (question '(:private t :prompt 5 :type download :download 1 :name "suggested"))
         answers)
    (unwind-protect
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) chosen))
                  ((symbol-function 'romacs-browser-answer)
                   (lambda (_id ok values) (push (cons ok values) answers))))
          (let ((noninteractive t)) (romacs-browser-dialogs--settle 1 question))
          (let ((noninteractive nil)) (romacs-browser-dialogs--settle 1 question))
          (should (equal answers (list (list t chosen) '(nil)))))
      (delete-directory romacs-browser-download-directory t))))

(ert-deftest romacs-browser-private-programmatic-browse-url ()
  "Private pages must bypass even a matching custom URL handler."
  (romacs-browser-private-tests--pages
    (let* ((url "https://private.example/")
           (browse-url-handlers '(("." . list))))
      (romacs-browser-private "about:blank")
      (browse-url url)
      (should (equal (caar opens) url))
      (should (nth 6 (car opens)))
      (romacs-browser "about:blank")
      (should (equal (browse-url url t) (list url t))))))

(ert-deftest romacs-browser-private-late-prompt ()
  "Reject prompts after retry, release or death, but allow never-owned pages."
  (romacs-browser-private-tests--pages
    (let* ((buffer (romacs-browser-private "about:blank"))
           (page romacs-browser-page)
           (romacs-browser-dialogs--queue nil) (romacs-browser-dialogs--asking t)
           claimed answered
           (romacs-browser-dialogs-claim-functions (list (lambda (id _) (push id claimed) nil))))
      (cl-letf (((symbol-function 'romacs-browser-answer)
                 (lambda (id ok &optional _) (push (list id ok) answered))))
        (cl-letf (((symbol-function 'romacs-browser-page-state)
                   (lambda (_) '(:dead t :url "https://private.example/"))))
          (romacs-browser-reload))
        (romacs-browser--deliver page 'prompt '(:type prompt :prompt 1))
        (romacs-browser--deliver page 'closed nil)
        (should (eq (romacs-browser-page-buffer romacs-browser-page) buffer))
        (kill-buffer buffer)
        (puthash 3 buffer romacs-browser--buffers)
        (dolist (id '(2 3 4))
          (romacs-browser--deliver id 'prompt (list :type 'prompt :prompt id))))
      (should (equal claimed '(4)))
      (should (equal answered '((3 nil) (2 nil) (1 nil))))
      (should (equal (mapcar #'car romacs-browser-dialogs--queue) '(4))))))

(ert-deftest romacs-browser-private-popup-alert-before-closed ()
  "A vanished private popup cannot announce its alert between batches."
  (romacs-browser-private-tests--pages
    (let* ((romacs-browser--events nil)
           (romacs-browser-dialogs--queue nil) (romacs-browser-dialogs--timer nil)
           (batches '(((9 popup :popup-page 10 :private t)
                       (10 prompt :prompt 1 :type alert :message "Secret"))
                      ((10 prompt-gone :prompt 1) (10 closed))))
           claimed asked logged answered
           (romacs-browser-dialogs-claim-functions (list (lambda (id _) (push id claimed) nil)))
           (romacs-browser-dialogs-ask-function
            (lambda (id plist) (push id asked) (romacs-browser-dialogs-ask id plist))))
      (cl-letf (((symbol-function 'romacs-browser-page-state) #'ignore)
                ((symbol-function 'romacs-browser--take-events) (lambda () (pop batches)))
                ((symbol-function 'romacs-browser-answer)
                 (lambda (id ok &optional _) (push (list id ok) answered)))
                ((symbol-function 'message) (lambda (&rest args) (push args logged))))
        (let ((romacs-browser-dialogs--asking t)) (romacs-browser--deliver-batch))
        (let ((noninteractive nil)) (romacs-browser-dialogs--next))
        (romacs-browser--deliver-batch))
      (should (equal (list claimed asked logged) '(nil nil nil)))
      (should (equal answered '((1 nil))))
      (should-not (romacs-browser--released-page-p 10)))))

(ert-deftest romacs-browser-private-synchronous-refusal ()
  "Repeated synchronous refusals leave no orphan browser buffers."
  (romacs-browser-private-tests--pages
    (let (attempts)
      (unwind-protect
          (cl-letf (((symbol-function 'romacs-browser--open)
                     (lambda (&rest _) (push (current-buffer) attempts) (error "Refused"))))
            (dotimes (_ 2) (should-error (romacs-browser-private "about:blank")))
            (should (= (length attempts) 2))
            (should-not (seq-some #'buffer-live-p attempts)))
        (dolist (buffer attempts) (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest romacs-browser-private-header ()
  "Private pages keep a visible label when focused under the default pane policy."
  (romacs-browser-private-tests--pages
    (romacs-browser-private "about:blank")
    (should (eq romacs-pane-header 'embed))
    (should (string-match-p "Private" (buffer-name)))
    (romacs-browser "about:blank")
    (should (eq romacs-pane-header 'auto))))

(ert-deftest romacs-browser-private-normal-caller ()
  "Preserve one-argument wrappers around ordinary page creation."
  (romacs-browser-private-tests--pages
    (let ((make (symbol-function 'romacs-browser-make-buffer)))
      (cl-letf (((symbol-function 'romacs-browser-make-buffer) (lambda (url) (funcall make url))))
        (romacs-browser "about:blank")
        (should (= (length (car opens)) 6))))))

(ert-deftest romacs-browser-downloads-interrupted-before-url ()
  "An ordinary download interrupted before its URL arrives has a neutral label."
  (let ((romacs-browser-downloads nil)
        (romacs-browser-downloads--by-id (make-hash-table))
        (romacs-browser-downloads--live (make-hash-table)))
    (romacs-browser-downloads-update 1 '(:download 1 :status interrupted :url "" :path ""))
    (should (equal (romacs-browser-downloads--describe (car romacs-browser-downloads))
                   "Download interrupted"))))

(provide 'romacs-browser-private-tests)
;;; romacs-browser-private-tests.el ends here
