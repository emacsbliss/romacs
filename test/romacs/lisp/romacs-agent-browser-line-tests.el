;;; romacs-agent-browser-line-tests.el --- Page turns and their effects  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-browser)
(require 'romacs-browser-read)

(defvar browse-url-mailto-function)
(defvar romacs-browser-dialogs-claim-functions)
(defvar romacs-browser-popup-claim-functions)
(defvar romacs-browser-mailto-claim-functions)

(defmacro romacs-agent-browser-line--with-page (&rest body)
  "Give BODY a page and a controlled clock, recording input in SENT."
  (declare (indent 0))
  `(let ((romacs-agent-browser--watches nil) (romacs-agent-browser--opened (make-hash-table))
         (romacs-agent-browser--owners (make-hash-table)) (romacs-agent-browser--downloads (make-hash-table))
         (romacs-agent-browser--last (make-hash-table)) (romacs-agent-browser--late (make-hash-table))
         (romacs-browser-page-functions nil) (romacs-browser-popup-claim-functions nil)
         (romacs-browser-dialogs-claim-functions nil) (romacs-browser-mailto-claim-functions nil)
         (romacs-mcp--deferred nil) (now 10.0) (state '(:url "u" :title "A"))
         (sent nil) (effect nil) (result '(:opens t :line "set")))
     (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
               ((symbol-function 'romacs-browser-page-buffer) (lambda (_) (current-buffer)))
               ((symbol-function 'romacs-browser-page-state) (lambda (_) state))
               ((symbol-function 'romacs-browser-load-ended) #'always)
               ((symbol-function 'romacs-browser-read-head)
                (lambda (&rest _) (append state '(:mutations 0 :quiet 900))))
               ((symbol-function 'romacs-browser-read-act)
                (lambda (page ref _action &rest _)
                  (push (cons page ref) sent)
                  (when effect (funcall effect))
                  result)))
       ,@body)))

(defun romacs-agent-browser-line--click (ref &optional page)
  "Click REF on PAGE or page 1."
  (romacs-agent-browser--act (romacs-mcp--object "page" (or page 1) "action" "click" "ref" ref)))

(ert-deftest romacs-agent-browser-line-owns-events-before-input ()
  (dolist (hidden '(nil t))
    (romacs-agent-browser-line--with-page
      (when hidden (puthash 1 'owner romacs-agent-browser--owners))
      (setq effect (lambda () (romacs-agent-browser--hear 1 'popup '(:popup-page 8 :url "p"))))
      (let ((job (romacs-agent-browser-line--click 4)))
        (should (equal sent '((1 . 4))))
        (setq now 10.3)
        (let ((answer (car (funcall (nth 1 job)))))
          (should (= (gethash "page" (aref (gethash "opened" answer) 0)) 8))
          (should-not (gethash "earlier" answer)))
        (funcall (nth 3 job))
        (should-not romacs-agent-browser--watches)))))

(ert-deftest romacs-agent-browser-line-cancel-middle-and-expire ()
  (romacs-agent-browser-line--with-page
    (let* ((a (romacs-agent-browser-line--click 1))
           (b (romacs-agent-browser-line--click 2))
           (c (romacs-agent-browser-line--click 3))
           (d (romacs-agent-browser-line--click 4 2)))
      (should (equal sent '((2 . 4) (1 . 1))))
      (funcall (nth 3 b))
      (should-not (funcall (nth 1 c)))
      (funcall (nth 3 a))
      (should-not (funcall (nth 1 c)))
      (should (equal sent '((1 . 3) (2 . 4) (1 . 1))))
      (let ((e (romacs-agent-browser-line--click 5)))
        (setq now 40.1)
        (should (string-match-p "Page 1 is busy.*nothing was done"
                                (gethash "note" (car (funcall (nth 1 e))))))
        (funcall (nth 3 e)))
      (mapc (lambda (job) (funcall (nth 3 job))) (list c d))
      (should-not romacs-agent-browser--watches))))

(ert-deftest romacs-agent-browser-line-waiter-never-hears-download ()
  (romacs-agent-browser-line--with-page
    (let* ((a (romacs-agent-browser-line--click 1)) (moves nil))
      (cl-letf (((symbol-function 'romacs-browser-navigate)
                 (lambda (_ url) (push url moves) (setq state '(:url "u" :loading t)))))
        (let ((b (romacs-agent-browser--navigate (romacs-mcp--object "page" 1 "url" "http://127.0.0.1/next" "include" "none"))))
          (romacs-agent-browser--hear 1 'download '(:path "/test" :download 1))
          (romacs-agent-browser--hear 1 'load-finished '(:status 200))
          (should-not moves)
          (funcall (nth 3 a))
          (should-not (funcall (nth 1 b)))
          (should (= (length moves) 1))
          (setq now 13.0)
          (should-not (funcall (nth 1 b)))
          (setq state '(:url "http://127.0.0.1/next" :title "B" :token "new"))
          (romacs-agent-browser--hear 1 'load-finished '(:status 200))
          (let ((answer (car (funcall (nth 1 b)))))
            (should (equal "B" (gethash "title" answer)))
            (should-not (gethash "downloads" answer)))
          (funcall (nth 3 b)))))))

(ert-deftest romacs-agent-browser-line-retire-during-perform ()
  (romacs-agent-browser-line--with-page
    (let* ((a (romacs-agent-browser-line--click 1))
           (b (romacs-agent-browser--act (romacs-mcp--object "page" 1 "fill" [[2 "a"] [3 "b"]]
                                                            "action" "click" "ref" 4)))
           (c (romacs-agent-browser-line--click 5)))
      (funcall (nth 3 a))
      (setq effect (lambda ()
                     (setq effect nil)
                     (funcall (nth 3 b))
                     (should-not (funcall (nth 1 c)))
                     (should (equal sent '((1 . 2) (1 . 1))))))
      (funcall (nth 1 b))
      (should (equal sent '((1 . 2) (1 . 1))))
      (funcall (nth 1 c))
      (should (equal sent '((1 . 5) (1 . 2) (1 . 1))))
      (funcall (nth 3 c))
      (should-not romacs-agent-browser--watches))))

(ert-deftest romacs-agent-browser-line-closed-or-quit ()
  (dolist (why '(closed quit))
    (romacs-agent-browser-line--with-page
      (let* ((a (romacs-agent-browser-line--click 1))
             (b (romacs-agent-browser-line--click 2)))
        (when (eq why 'closed) (setq state nil))
        (funcall (nth 3 a))
        (setq effect (lambda () (signal 'quit nil)))
        (let ((answer (car (funcall (nth 1 b)))))
          (if (eq why 'closed)
              (progn
                (should (eq (gethash "url" answer) :null))
                (should (eq (gethash "title" answer) :null))
                (should (string-match-p "closed.*nothing was done" (gethash "note" answer)))
                (should (equal sent '((1 . 1)))))
            (should (string-match-p "C-g" (gethash "note" answer)))))
        (funcall (nth 3 b))
        (should-not romacs-agent-browser--watches)))))

(ert-deftest romacs-agent-browser-line-quit-boundary ()
  "C-g after returning a watch must not strand it before MCP owns cleanup."
  (romacs-agent-browser-line--with-page
    (let* ((inhibit-quit t)
           (seen nil)
           (romacs-mcp-call-function
            (lambda (_peer _id _name run)
              (prog1 (funcall run) (push inhibit-quit seen))))
           (romacs-mcp-tools
            (list (cons "watch" (list :schema (romacs-mcp--object "type" "object")
                                      :handler (lambda (_)
                                                 (push inhibit-quit seen)
                                                 (romacs-agent-browser-line--click 1))))))
           (job (romacs-mcp--call (romacs-mcp--object "name" "watch") t)))
      (should (equal seen '(t nil)))
      (funcall (nth 4 job))
      (should-not romacs-agent-browser--watches))))

(ert-deftest romacs-agent-browser-line-caller-lost-during-input ()
  "An active peer can disappear before MCP has registered deferred cleanup."
  (romacs-agent-browser-line--with-page
    (let ((alive t))
      (cl-letf (((symbol-function 'romacs-mcp-call-wanted-function) (lambda () (lambda () alive))))
        (setq effect (lambda () (setq alive nil)))
        (romacs-agent-browser--act (romacs-mcp--object "page" 1 "fill" [[2 "a"] [3 "b"]]
                                                       "action" "click" "ref" 4))
        (should (equal sent '((1 . 2))))
        (should-not romacs-agent-browser--watches)))))

(ert-deftest romacs-agent-browser-line-close-during-input ()
  "A close while the first fill is parked stops all remaining input."
  (romacs-agent-browser-line--with-page
    (setq effect (lambda () (setq state nil) (romacs-agent-browser--hear 1 'closed nil)))
    (let ((answer (romacs-agent-browser--act (romacs-mcp--object "page" 1 "fill" [[2 "a"] [3 "b"]]
                                                                 "action" "click" "ref" 4))))
      (should (equal sent '((1 . 2))))
      (should (eq (gethash "url" answer) :null))
      (should-not romacs-agent-browser--watches))))

(ert-deftest romacs-agent-browser-line-quit-while-queued ()
  "Quitting a waiter neither performs it nor releases the first act."
  (romacs-agent-browser-line--with-page
    (let* ((a (romacs-agent-browser-line--click 1))
           (b (romacs-agent-browser-line--click 2))
           (once t))
      (cl-letf (((symbol-function 'romacs-browser-page-state)
                 (lambda (_) (if once (progn (setq once nil) (signal 'quit nil)) state))))
        (let ((answer (car (funcall (nth 1 b)))))
          (should (string-match-p "C-g.*nothing was done" (gethash "note" answer)))))
      (funcall (nth 3 b))
      (should (equal sent '((1 . 1))))
      (should (= (length romacs-agent-browser--watches) 1))
      (funcall (nth 3 a)))))

(ert-deftest romacs-agent-browser-line-history-on-promotion ()
  "Back need not be available until the previous act has navigated."
  (romacs-agent-browser-line--with-page
    (let* ((a (romacs-agent-browser-line--click 1))
           (b (romacs-agent-browser--navigate (romacs-mcp--object "page" 1 "go" "back"))))
      (setq state '(:url "v" :can-go-back t))
      (funcall (nth 3 a))
      (cl-letf (((symbol-function 'romacs-browser--go) (lambda (page go) (push (cons page go) sent))))
        (should-not (funcall (nth 1 b)))
        (should (equal sent '((1 . back) (1 . 1)))))
      (funcall (nth 3 b)))))

(ert-deftest romacs-agent-browser-line-fill-blocks-click ()
  "A question after a fill can block the click. Keep the fill and events."
  (romacs-agent-browser-line--with-page
    (setq effect
          (lambda ()
            (romacs-agent-browser--hear 1 'popup '(:popup-page 8 :url "p"))
            (setq effect (lambda ()
                           (romacs-agent-browser--hear 1 'prompt '(:type confirm :message "Continue?"))
                           (signal 'romacs-browser-asking '(1 not-sent))))))
    (let ((answer (romacs-agent-browser--act (romacs-mcp--object "page" 1 "fill" [[2 "a"]]
                                                                 "action" "click" "ref" 4))))
      (should (string-match-p "Not done: click" (gethash "note" answer)))
      (should (equal (gethash "fields" answer) "set"))
      (should (= (gethash "page" (aref (gethash "opened" answer) 0)) 8))
      (should-not romacs-agent-browser--watches))))

(ert-deftest romacs-agent-browser-line-mail-claim ()
  "The selected page reports its agent link and composes again after release."
  (require 'browse-url)
  (romacs-agent-browser-line--with-page
    (with-current-buffer (window-buffer)
      (let* ((romacs-browser--buffers (make-hash-table))
             (link '(:url "mailto:recipient@example.invalid"))
             (composed nil)
             (browse-url-mailto-function (lambda (url &rest _) (push url composed))))
        (puthash 1 (current-buffer) romacs-browser--buffers)
        (setq effect (lambda () (romacs-browser--deliver 1 'mailto link)))
        (let ((job (romacs-agent-browser-line--click 4)))
          (should-not composed)
          (setq now 10.3)
          (should (equal (gethash "mailto" (car (funcall (nth 1 job)))) (plist-get link :url)))
          (funcall (nth 3 job)))
        (romacs-browser--deliver 1 'mailto link)
        (should (equal composed (list (plist-get link :url))))))))

(defun romacs-agent-browser-line--loading-open ()
  "Start a browser_open on the test page, without launching a helper."
  (let ((romacs-agent-browser--timer nil) buffer)
    (cl-letf (((symbol-function 'romacs-browser-open-page) (lambda (_url b) (setq buffer b) 1))
              ((symbol-function 'romacs-browser-close-page) #'ignore))
      (unwind-protect
          (romacs-agent-browser--open (romacs-mcp--object "url" "http://127.0.0.1/" "include" "none"))
        (when (timerp romacs-agent-browser--timer) (cancel-timer romacs-agent-browser--timer))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest romacs-agent-browser-line-waits-for-the-initial-open ()
  "Opening owns the page until its answer or cancellation, and names itself on expiry."
  (dolist (outcome '(finish cancel expire))
    (romacs-agent-browser-line--with-page
      (setq state '(:url "u" :loading t))
      (let* ((open (romacs-agent-browser-line--loading-open))
             (click (romacs-agent-browser-line--click 3))
             (woke nil))
        (should-not (funcall (nth 1 click)))
        (should-not sent)
        (pcase outcome
          ('finish
           (setq now 11.0 state '(:url "u" :loading nil))
           (romacs-agent-browser--hear 1 'load-finished '(:status 200))
           (should (funcall (nth 1 open)))
           (should-not sent))
          ('expire
           (setq now 40.1)
           (should (string-match-p "busy with browser_open.*nothing was done"
                                   (gethash "note" (car (funcall (nth 1 click))))))
           (should-not sent)))
        (cl-letf (((symbol-function 'romacs-mcp-deferred-wake) (lambda () (setq woke t))))
          (funcall (nth 3 open)))
        (unless (eq outcome 'expire)
          (should woke)
          (funcall (nth 1 click))
          (should (equal sent '((1 . 3)))))
        (funcall (nth 3 click))
        (should-not romacs-agent-browser--watches)))))

(ert-deftest romacs-agent-browser-a-download-is-told-once-while-it-runs ()
  "An interruption after page death ends the download without reporting it twice."
  (let ((romacs-agent-browser--late (make-hash-table))
        (romacs-agent-browser--last (make-hash-table))
        (romacs-agent-browser--owners (make-hash-table))
        (romacs-agent-browser--downloads (make-hash-table))
        (romacs-agent-browser--watches nil))
    (puthash 6 "agent" romacs-agent-browser--owners)
    (romacs-agent-browser--hear 6 'download '(:download 1 :path "/d/a" :status progress))
    (romacs-agent-browser--hear 6 'dead nil)
    (romacs-agent-browser--hear 6 'download '(:download 1 :path "/d/a" :status interrupted))
    (should (equal (gethash 6 romacs-agent-browser--late) '("download: /d/a")))
    (should (hash-table-empty-p romacs-agent-browser--downloads))))

(ert-deftest romacs-agent-browser-line-a-late-download-belongs-to-its-click ()
  "The accepted file keeps its click's budget and never becomes the next act's."
  (romacs-agent-browser-line--with-page
    (puthash 1 (cons (current-buffer) now) romacs-agent-browser--opened)
    (let ((a (romacs-agent-browser-line--click 3)))
      (require 'romacs-browser-downloads)
      (cl-letf (((symbol-function 'romacs-browser-downloads-quietly) #'ignore)
                ((symbol-function 'romacs-browser-downloads-destination) (lambda (_) "/d/a"))
                ((symbol-function 'romacs-browser-answer) #'ignore))
        (romacs-agent-browser--claim-question 1 '(:prompt 3 :type download :download 7)))
      (romacs-agent-browser--hear 1 'download '(:download 7 :status progress :path ""))
      (setq now 10.85)
      (should-not (funcall (nth 1 a)))
      (setq now 12.0)
      (let ((answer (car (funcall (nth 1 a)))))
        (should (string-match-p "Still downloading to /d/a" (gethash "note" answer)))
        (should-not (equal (gethash "changed" answer) "nothing")))
      (funcall (nth 3 a)))
    (let ((b (romacs-agent-browser-line--click 4)))
      (romacs-agent-browser--hear 1 'download '(:download 7 :status progress :path "/d/a"))
      (romacs-agent-browser--hear 1 'download '(:download 7 :status complete :path "/d/a"))
      (setq now 14.1)
      (let ((answer (car (funcall (nth 1 b)))))
        (should-not (gethash "downloads" answer))
        (should (equal (gethash "earlier" answer) "after browser_act click 3: download complete: /d/a")))
      (should (hash-table-empty-p romacs-agent-browser--downloads))
      (funcall (nth 3 b)))))

(ert-deftest romacs-agent-browser-line-a-download-ends-between-calls ()
  "A hidden page without a named caller still owes its late result."
  (romacs-agent-browser-line--with-page
    (puthash 1 (cons (current-buffer) now) romacs-agent-browser--opened)
    (let ((watch (romacs-agent-browser--watch 1 'session nil :label "browser_open" :saving '((8 . "/d/b")))))
      (setq now 41.0)
      (should (gethash "note" (car (romacs-agent-browser--answer watch))))
      (romacs-agent-browser--unwatch watch))
    (romacs-agent-browser--hear 1 'download '(:download 8 :status interrupted :path ""))
    (should (equal (romacs-agent-browser--take-late 1) '("after browser_open: download interrupted: /d/b")))
    (should (hash-table-empty-p romacs-agent-browser--downloads))))

(ert-deftest romacs-agent-browser-line-a-click-can-precede-its-download-prompt ()
  "A click that requested a download must say so before CEF offers the file."
  (romacs-agent-browser-line--with-page
    (let ((romacs-mcp--active '(:peer journey)))
      (setq now 9.0 state '(:url "u" :loading t))
      (let ((open (romacs-agent-browser-line--loading-open)))
        (setq now 10.0 state '(:url "u" :loading nil))
        (should (funcall (nth 1 open)))
        (funcall (nth 3 open)))
      (setq result '(:downloads t))
      (let* ((click (romacs-agent-browser-line--click 3))
             (answer (progn (setq now 12.01) (car (funcall (nth 1 click))))))
        (funcall (nth 3 click))
        (romacs-agent-browser--hear 1 'download '(:download 4 :status complete :path "/d/a"))
        (let ((next (romacs-agent-browser-line--click 4)))
          (setq now 14.1)
          (should (equal (gethash "earlier" (car (funcall (nth 1 next))))
                         "after browser_act click 3: download: /d/a"))
          (funcall (nth 3 next)))
        (should (equal (gethash "note" answer) "Download requested. It has not begun yet"))
        (should-not (gethash "downloads" answer))))))

(provide 'romacs-agent-browser-line-tests)
;;; romacs-agent-browser-line-tests.el ends here
