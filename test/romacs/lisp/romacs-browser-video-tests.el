;;; romacs-browser-video-tests.el --- Video download command tests  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Focused tests for `romacs-browser-video': exact-host and URL rules,
;; player/source correlation, sanitized labels, private refusal, stale
;; async format callbacks, per-buffer timer lifecycle, dedup, and waits.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-browser-mode)
(require 'romacs-browser-video)

(declare-function romacs-browser-page-state "prims/browser.rs" (id))

(defmacro romacs-browser-video-tests--env (&rest body)
  "Run BODY with isolated video state and stubbed browser host primitives."
  (declare (indent 0))
  `(let ((romacs-browser--buffers (make-hash-table))
         (romacs-browser-opened-functions nil)
         (romacs-browser-download-prompt nil)
         (romacs-browser-video-auto-hosts nil)
         (romacs-browser-video-notify-hosts nil)
         (next-page 0))
     (unwind-protect
         (cl-letf (((symbol-function 'romacs-browser--open) (lambda (&rest _) (cl-incf next-page)))
                   ((symbol-function 'romacs-browser--bind-surface) (lambda (_) 0))
                   ((symbol-function 'romacs-browser--unbind-surface) #'ignore)
                   ((symbol-function 'romacs-browser--focus) #'ignore)
                   ((symbol-function 'romacs-browser--hidden) #'ignore)
                   ((symbol-function 'romacs-browser--resize) #'ignore)
                   ((symbol-function 'romacs-browser--close) #'ignore)
                   ((symbol-function 'romacs-browser-history-add) #'ignore)
                   ((symbol-function 'romacs-browser-status) (lambda () '(:running t))))
           ,@body)
       (dolist (p (romacs-browser-pages))
         (when-let* ((b (romacs-browser-page-buffer p))) (kill-buffer b))))))

(defun romacs-browser-video-tests--buf (url &optional private)
  "Create a browser buffer for URL, private when PRIVATE."
  (let ((buf (generate-new-buffer " *video-test*")))
    (with-current-buffer buf
      (romacs-browser-mode)
      (when private (romacs-browser--make-private))
      (romacs-browser-open-page url buf)
      (setq romacs-browser-state (list :url url :title "Demo")))
    buf))

(ert-deftest romacs-browser-video-hosts-and-correlation ()
  "Reject credentials/subdomains; require captured response for direct and unambiguous same-frame manifest for blob."
  (should (equal (romacs-browser-video--host "https://WWW.Example.COM:443/v?x=1") "www.example.com"))
  (should (equal (romacs-browser-video--host "http://[::1]:8080/clip.mp4") "::1"))
  (should-not (romacs-browser-video--host "https://user:pass@example.com/v.mp4"))
  (should-not (romacs-browser-video--host "file:///tmp/v.mp4"))
  (let ((romacs-browser-video-auto-hosts '("example.com")))
    (should (romacs-browser-video--host-enabled-p "example.com"))
    (should-not (romacs-browser-video--host-enabled-p "sub.example.com")))
  (let ((res (romacs-browser-video--resolve-playing
              '(:url "http://127.0.0.1:8000/p" :document 1
                :sources [(:frame "f1" :url "http://127.0.0.1:8000/pre.mp4" :kind "video")
                          (:frame "f1" :url "http://127.0.0.1:8000/play.mp4" :kind "video")]
                :playing [(:frame "f1" :url "http://127.0.0.1:8000/play.mp4")]))))
    (should (eq (plist-get res :status) 'ok))
    (should (equal (plist-get (plist-get res :source) :url) "http://127.0.0.1:8000/play.mp4")))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "http://127.0.0.1:8000/p" :document 1 :sources []
                            :playing [(:frame "f1" :url "http://127.0.0.1:8000/uncaptured.mp4")]))
                         :status)
              'none))
  (let ((res (romacs-browser-video--resolve-playing
              '(:url "http://127.0.0.1:8000/p" :document 2
                :sources [(:frame "f2" :url "http://127.0.0.1:8000/other.m3u8" :kind "hls")
                          (:frame "f1" :url "http://127.0.0.1:8000/clip.mp4" :kind "video")
                          (:frame "f1" :url "http://127.0.0.1:8000/master.m3u8" :kind "hls")]
                :playing [(:frame "f1" :url "blob:http://127.0.0.1:8000/1")]))))
    (should (eq (plist-get res :status) 'ok))
    (should (equal (plist-get (plist-get res :source) :url) "http://127.0.0.1:8000/master.m3u8")))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "http://127.0.0.1:8000/p" :document 2
                            :sources [(:frame "f1" :url "http://127.0.0.1:8000/a.m3u8" :kind "hls")
                                      (:frame "f1" :url "http://127.0.0.1:8000/b.mpd" :kind "dash")]
                            :playing [(:frame "f1" :url "blob:http://127.0.0.1:8000/1")]))
                         :status)
              'ambiguous))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "http://127.0.0.1:8000/p" :document 2
                            :sources [(:frame "f1" :url "http://127.0.0.1:8000/a.m3u8" :kind "hls")]
                            :playing []))
                         :status)
              'none))
  ;; Blob fallback: main page or safe embedded frame only for single playing blob with no manifest.
  (let ((res (romacs-browser-video--resolve-playing
              '(:url "https://www.youtube.com/watch?v=abc" :document 3 :sources []
                :playing [(:frame "f1" :url "blob:https://www.youtube.com/1" :main t
                           :frameUrl "https://www.youtube.com/watch?v=abc")]))))
    (should (equal res '(:status ok :source (:url "https://www.youtube.com/watch?v=abc" :kind "page" :playing t)))))
  (let ((res (romacs-browser-video--resolve-playing
              '(:url "https://blog.example/post" :document 3 :sources []
                :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                           :frameUrl "https://player.example/embed/9")]))))
    (should (equal res '(:status ok :source (:frame "f2" :url "https://player.example/embed/9" :kind "frame" :playing t)))))
  ;; No fallback on :locationChanged, unsafe frameUrl, multiple playing blobs, or uncaptured direct URL (IQ-1).
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "https://www.youtube.com/watch?v=ep2" :document 3 :sources []
                            :playing [(:frame "f1" :url "blob:https://www.youtube.com/1" :main t
                                       :locationChanged t
                                       :frameUrl "https://www.youtube.com/watch?v=ep2")]))
                         :status)
              'none))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "https://blog.example/post" :document 3 :sources []
                            :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                                       :locationChanged t
                                       :frameUrl "https://player.example/embed/9")]))
                         :status)
              'none))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "https://blog.example/post" :document 3 :sources []
                            :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                                       :frameUrl "https://u:secret@player.example/embed/9")]))
                         :status)
              'none))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "https://site.example/p" :document 3 :sources []
                            :playing [(:frame "f1" :url "blob:https://site.example/1" :main t)
                                      (:frame "f2" :url "blob:https://site.example/2" :main nil
                                       :frameUrl "https://player.example/e")]))
                         :status)
              'none))
  (should (eq (plist-get (romacs-browser-video--resolve-playing
                          '(:url "https://site.example/p" :document 3 :sources []
                            :playing [(:frame "f1" :url "https://cdn.example/uncaptured.mp4" :main t)]))
                         :status)
              'none))
  ;; Traffic-first candidates: all network sources before embedded frame and page, even when nothing played.
  (let* ((cands (romacs-browser-video--all-candidates
                 '(:url "https://blog.example/post?tok=TOP" :document 4
                   :sources [(:frame "f1" :url "https://cdn.example/a.m3u8?tok=A" :kind "hls")
                             (:frame "f2" :url "https://cdn.example/b.mp4?tok=B" :kind "video")]
                   :playing [(:frame "f2" :url "https://cdn.example/b.mp4?tok=B" :main nil
                              :frameUrl "https://player.example/embed?tok=E")])))
         (kinds (mapcar (lambda (s) (plist-get s :kind)) cands)))
    (should (equal kinds '("video" "hls" "frame" "page")))
    (should (equal (romacs-browser-video--source-label 3 (nth 2 cands))
                   "3. Playing · Embedded player (player.example)"))
    (should (equal (romacs-browser-video--source-label 4 (nth 3 cands))
                   "4. Page (blog.example)")))
  (let* ((idle-cands (romacs-browser-video--all-candidates
                      '(:url "https://blog.example/post" :document 4
                        :sources [(:frame "f1" :url "https://cdn.example/a.m3u8" :kind "hls")]
                        :playing []))))
    (should (equal (mapcar (lambda (s) (plist-get s :kind)) idle-cands) '("hls" "page"))))
  (let ((label (romacs-browser-video--source-label
                1 '(:url "https://cdn.example/secret/master.m3u8?token=XYZ#f" :kind "hls" :playing t))))
    (should (string-search "master.m3u8" label))
    (should (string-search "cdn.example" label))
    (should-not (string-search "XYZ" label))
    (should-not (string-search "https://" label))))

(ert-deftest romacs-browser-video-manual-network ()
  "A single observed transfer is enough for an explicit download."
  (romacs-browser-video-tests--env
    (let* ((url "https://example.org/episode")
           (buf (romacs-browser-video-tests--buf url))
           (source '(:frame "embed" :kind "dash" :url "https://cdn.example/stream.mpd?q=a"))
           (snap (list :url url :document 2 :sources (vector source) :playing []))
           starts)
      (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) (list :url url :title "Episode")))
                ((symbol-function 'romacs-browser-call) (lambda (&rest _) snap))
                ((symbol-function 'romacs-browser-video-start) (lambda (&rest args) (push args starts))))
        (with-current-buffer buf
          (let ((romacs-browser-video-auto-hosts '("example.org")))
            (romacs-browser-video--maybe-auto-start romacs-browser-page url snap))
          (should-not starts)
          (romacs-browser-video-download)
          (should (equal starts (list (list romacs-browser-page (plist-get source :url) "Episode" nil)))))))))

(ert-deftest romacs-browser-video-manual-watch-page ()
  "Only manual downloads can use the current watch page after its URL changes."
  (romacs-browser-video-tests--env
    (let* ((url "https://example.org/watch?v=2")
           (buf (romacs-browser-video-tests--buf url))
           (snap (list :url url :document 2 :sources []
                       :playing (vector (list :frame "main" :main t :frameUrl url
                                              :url "blob:https://example.org/player" :locationChanged t))))
           starts)
      (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) (list :url url :title "Clip")))
                ((symbol-function 'romacs-browser-call) (lambda (&rest _) snap))
                ((symbol-function 'romacs-browser-video-start) (lambda (&rest args) (push args starts))))
        (with-current-buffer buf
          (let ((romacs-browser-video-auto-hosts '("example.org")))
            (romacs-browser-video--maybe-auto-start romacs-browser-page url snap))
          (should-not starts)
          (romacs-browser-video-download)
          (should (equal starts (list (list romacs-browser-page url "Clip" nil 'page)))))))))

(ert-deftest romacs-browser-video-private-and-commands ()
  "Keybindings and autoloads work, private pages refuse commands, and C-c C-v l drops stale callbacks."
  (should-not (lookup-key romacs-browser-mode-map (kbd "C-c v")))
  (should (eq (lookup-key romacs-browser-mode-map (kbd "C-c C-v d")) 'romacs-browser-video-download))
  (should (eq (lookup-key romacs-browser-mode-map (kbd "C-c C-v l")) 'romacs-browser-video-choose))
  (should (eq (lookup-key romacs-browser-mode-map (kbd "C-c C-v n")) 'romacs-browser-video-toggle-notify))
  (should (eq (lookup-key romacs-browser-mode-map (kbd "C-c C-v a")) 'romacs-browser-video-toggle-auto))
  (should (equal (command-modes 'romacs-browser-video-download) '(romacs-browser-mode)))
  (should (equal (command-modes 'romacs-browser-video-choose) '(romacs-browser-mode)))
  (should (equal (command-modes 'romacs-browser-video-toggle-notify) '(romacs-browser-mode)))
  (should (equal (command-modes 'romacs-browser-video-toggle-auto) '(romacs-browser-mode)))
  (should (or (featurep 'romacs-browser-video-jobs)
              (and (autoloadp (symbol-function 'romacs-browser-video-start))
                   (autoloadp (symbol-function 'romacs-browser-video-formats)))))
  (romacs-browser-video-tests--env
    (let* ((priv-url "https://private.example/watch?tok=secret")
           (priv (romacs-browser-video-tests--buf priv-url t))
           (url1 "http://127.0.0.1:8080/v1")
           (cur-url url1) (cur-doc 1) (cur-snap nil)
           (buf (romacs-browser-video-tests--buf url1))
           (cb nil) (probe-args nil) (starts nil) (hists nil) (minibuffer-history '("kept")))
      (setq cur-snap (lambda ()
                       (list :url cur-url :document cur-doc
                             :sources [(:frame "f1" :url "http://127.0.0.1:8080/a.m3u8?tok=AAA" :kind "hls")
                                       (:frame "f1" :url "http://127.0.0.1:8080/b.mp4?tok=BBB" :kind "video")]
                             :playing [(:frame "f1" :url "http://127.0.0.1:8080/b.mp4?tok=BBB" :main t)])))
      (cl-letf (((symbol-function 'romacs-browser-page-state)
                 (lambda (p) (list :url (if (eq p (buffer-local-value 'romacs-browser-page priv)) priv-url cur-url)
                                   :title "Clip")))
                ((symbol-function 'romacs-browser-call)
                 (lambda (_p method &rest _)
                   (when (equal method "Romacs.video.sources") (funcall cur-snap))))
                ((symbol-function 'romacs-browser-video-formats)
                 (lambda (&rest args) (setq cb (nth 1 args)) (push args probe-args)))
                ((symbol-function 'completing-read)
                 (lambda (_p col &optional _pr _req _init hist &rest _)
                   (push (cons hist history-add-new-input) hists)
                   (or (cl-find-if (lambda (s) (string-search "720p" s)) (mapcar #'car col)) (caar col))))
                ((symbol-function 'romacs-browser-video-start)
                 (lambda (&rest args) (push args starts) 1)))
        (with-current-buffer priv
          (dolist (cmd '(romacs-browser-video-download romacs-browser-video-choose romacs-browser-video-toggle-notify romacs-browser-video-toggle-auto))
            (let ((err (should-error (funcall cmd) :type 'user-error)))
              (should-not (string-search "private.example" (error-message-string err))))))
        (with-current-buffer buf
          (should (eql (romacs-browser-video-download) 1))
          (should (equal (car starts) (list romacs-browser-page "http://127.0.0.1:8080/b.mp4?tok=BBB" "Clip" nil)))
          (romacs-browser-video-choose)
          (should (= (length (car probe-args)) 2))
          (funcall cb '((:id "137" :label "1080p") (:id "136" :label "720p")))
          (should (equal (car starts) (list romacs-browser-page "http://127.0.0.1:8080/b.mp4?tok=BBB" "Clip" "136")))
          (should (equal hists '((t . nil) (t . nil))))
          (should (equal minibuffer-history '("kept")))
          ;; A preload unrelated to the playing frames must go through the picker.
          (setq starts nil probe-args nil hists nil
                cur-snap (lambda ()
                           (list :url cur-url :document cur-doc
                                 :sources [(:frame "ad" :url "https://cdn.example/ad.mp4" :kind "video")]
                                 :playing [(:frame "f1" :url "blob:https://example.org/a" :main t)
                                           (:frame "f2" :url "blob:https://embed.example/b"
                                            :frameUrl "https://embed.example/b")])))
          (romacs-browser-video-download)
          (should-not starts)
          (should hists)
          (funcall cb nil)
          ;; A changed embed still offers a choice between player and outer page.
          (setq hists nil probe-args nil
                cur-snap (lambda ()
                           (list :url cur-url :document cur-doc :sources []
                                 :playing [(:frame "f2" :url "blob:https://embed.example/b"
                                            :frameUrl "https://embed.example/b" :locationChanged t)])))
          (romacs-browser-video-download)
          (should-not starts)
          (should hists)
          (should (equal (caar probe-args) "https://embed.example/b"))
          (funcall cb nil)
          ;; C-c C-v d falls back to main page via 'page for single playing blob without manifest.
          (setq cur-url "https://www.youtube.com/watch?v=abc" starts nil probe-args nil
                cur-snap (lambda ()
                           (list :url cur-url :document cur-doc :sources []
                                 :playing [(:frame "f1" :url "blob:https://www.youtube.com/1" :main t
                                            :frameUrl "https://www.youtube.com/watch?v=abc")])))
          (should (eql (romacs-browser-video-download) 1))
          (should (equal (car starts)
                         (list romacs-browser-page "https://www.youtube.com/watch?v=abc" "Clip" nil 'page)))
          ;; C-c C-v l on page-only site probes and starts via 'page.
          (setq cb nil starts nil)
          (romacs-browser-video-choose)
          (should (equal (nth 2 (car probe-args)) 'page))
          (funcall cb '((:id "136" :label "720p")))
          (should (equal (car starts)
                         (list romacs-browser-page "https://www.youtube.com/watch?v=abc" "Clip" "136" 'page)))
          ;; IQ-2: prompted Save As passes 6th VALIDATE predicate checking doc, URL, and selected frame/traffic.
          (let ((romacs-browser-download-prompt t)
                (frame-snap (list :url url1 :document 1
                                  :sources [(:frame "f2" :url "https://cdn.example/f2.m3u8" :kind "hls")]
                                  :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                                             :frameUrl "https://player.example/embed/1")])))
            (setq cur-url url1 cur-doc 1 cb nil starts nil cur-snap (lambda () frame-snap))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_p col &rest _)
                         (or (cl-find-if (lambda (s) (string-search "Embedded player" s)) (mapcar #'car col))
                             (caar col)))))
              (romacs-browser-video-choose)
              (funcall cb '((:id "720" :label "720p"))))
            (let ((validate (nth 5 (car starts))))
              (should (functionp validate))
              (should (funcall validate frame-snap))
              (should-not (funcall validate (list :url url1 :document 1 :sources []
                                                  :playing [(:frame "f2" :url "blob:https://player.example/2" :main nil
                                                             :frameUrl "https://player.example/embed/2")])))
              (should-not (funcall validate (list :url url1 :document 2 :sources [] :playing (plist-get frame-snap :playing)))))
            ;; Traffic candidate validator rejects snapshot after its frame source disappears.
            (setq cb nil starts nil)
            (romacs-browser-video-choose)
            (funcall cb '((:id "720" :label "720p")))
            (let ((validate (nth 5 (car starts))))
              (should (functionp validate))
              (should (funcall validate frame-snap))
              (should-not (funcall validate (list :url url1 :document 1 :sources [] :playing [])))))
          ;; INQ-2: embedded frame survives paused/ended playback via :players, rejects removal or URL change.
          (let ((frame-snap (list :url url1 :document 1 :sources []
                                  :players [(:frame "f2" :frameUrl "https://player.example/embed/1")]
                                  :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                                             :frameUrl "https://player.example/embed/1")]))
                (msgs nil))
            (setq cur-url url1 cur-doc 1 cb nil starts nil cur-snap (lambda () frame-snap))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_p col &rest _)
                         (or (cl-find-if (lambda (s) (string-search "Embedded player" s)) (mapcar #'car col))
                             (caar col))))
                      ((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
              (romacs-browser-video-choose)
              (should cb)
              ;; Playback pauses (:playing empty) while subframe stays live in :players -> chooser succeeds.
              (setq frame-snap (list :url url1 :document 1 :sources []
                                     :players [(:frame "f2" :frameUrl "https://player.example/embed/1")]
                                     :playing []))
              (funcall cb '((:id "720" :label "720p")))
              (should (= (length starts) 1))
              ;; Subframe removed during async probe -> reports sanitized cancellation message (INQ-3).
              (setq frame-snap (list :url url1 :document 1 :sources []
                                     :players [(:frame "f2" :frameUrl "https://player.example/embed/1")]
                                     :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                                                :frameUrl "https://player.example/embed/1")])
                    cb nil starts nil msgs nil)
              (romacs-browser-video-choose)
              (setq frame-snap (list :url url1 :document 1 :sources [] :players [] :playing []))
              (funcall cb '((:id "720" :label "720p")))
              (should-not starts)
              (should (cl-some (lambda (m) (and (string-search "canceled" m)
                                                (not (string-search "player.example" m))))
                               msgs))))
          ;; B-05: navigating/removing iframe aborts stale embedded frame or traffic target even when top doc unchanged.
          (let ((frame-snap (list :url url1 :document 1
                                  :sources [(:frame "f2" :url "https://cdn.example/f2.m3u8" :kind "hls")]
                                  :playing [(:frame "f2" :url "blob:https://player.example/1" :main nil
                                             :frameUrl "https://player.example/embed/1")])))
            (setq cur-url url1 cur-doc 1 cb nil starts nil cur-snap (lambda () frame-snap))
            ;; Frame navigates while source picker is open -> rejected before probing.
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_p col &rest _)
                         (setq frame-snap (list :url url1 :document 1 :sources []
                                                :playing [(:frame "f2" :url "blob:https://player.example/2" :main nil
                                                           :frameUrl "https://player.example/embed/2")]))
                         (cl-find-if (lambda (s) (string-search "Embedded player" s)) (mapcar #'car col)))))
              (should-error (romacs-browser-video-choose) :type 'user-error)
              (should-not cb))
            ;; Traffic candidate's frame removed during async format probe -> callback aborts without quality prompt.
            (setq frame-snap (list :url url1 :document 1
                                   :sources [(:frame "f2" :url "https://cdn.example/f2.m3u8" :kind "hls")]
                                   :playing [])
                  cb nil starts nil)
            (romacs-browser-video-choose)
            (should cb)
            (setq frame-snap (list :url url1 :document 1 :sources [] :playing []))
            (funcall cb '((:id "720" :label "720p")))
            (should-not starts))
          ;; Restore multi-source network fixture for stale-callback, B-02, LEAD-1, and quit checks.
          (setq cur-url url1
                cur-snap (lambda ()
                           (list :url cur-url :document cur-doc
                                 :sources [(:frame "f1" :url "http://127.0.0.1:8080/a.m3u8?tok=AAA" :kind "hls")
                                           (:frame "f1" :url "http://127.0.0.1:8080/b.mp4?tok=BBB" :kind "video")]
                                 :playing [(:frame "f1" :url "http://127.0.0.1:8080/b.mp4?tok=BBB" :main t)])))
          (setq cb nil starts nil)
          (romacs-browser-video-choose)
          (setq cur-url "http://127.0.0.1:8080/v2")
          (romacs-browser--on-event romacs-browser-page 'state (list :url cur-url))
          (funcall cb '((:id "137" :label "1080p")))
          (should-not starts)
          ;; Same-document progress/load-finished keeps chooser alive (B-02).
          (setq cb nil starts nil cur-url url1 cur-doc 1)
          (romacs-browser-video-choose)
          (romacs-browser--on-event romacs-browser-page 'state (list :url cur-url :loading t))
          (romacs-browser--on-event romacs-browser-page 'load-finished '(:status 200))
          (funcall cb '((:id "137" :label "1080p") (:id "136" :label "720p")))
          (should (= (length starts) 1))
          ;; Same-URL reload (epoch 1 -> 2) while source picker is open rejects stale selection (LEAD-1).
          (setq cb nil starts nil cur-url url1 cur-doc 1)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_p col &rest _)
                       (setq cur-doc 2)
                       (romacs-browser--on-event romacs-browser-page 'load-finished '(:status 200))
                       (caar col))))
            (should-error (romacs-browser-video-choose) :type 'user-error)
            (should-not cb)
            (should-not romacs-browser-video--pending))
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
            (should (eq 'quitted
                        (condition-case nil (progn (romacs-browser-video-choose) nil) (quit 'quitted))))
            (should-not romacs-browser-video--pending)))))))

(ert-deftest romacs-browser-video-auto-timer-dedup-and-revalidation ()
  "Timers skip native lookups when off, run only while eligible, surface failures once, and revalidate waits."
  (romacs-browser-video-tests--env
    (let* ((b1 (romacs-browser-video-tests--buf "https://media.example/1"))
           (b2 (romacs-browser-video-tests--buf "https://media.example/2"))
           (b-sub (romacs-browser-video-tests--buf "https://sub.media.example/1"))
           (b-priv (romacs-browser-video-tests--buf "https://media.example/p" t))
           (p1 (buffer-local-value 'romacs-browser-page b1))
           (p2 (buffer-local-value 'romacs-browser-page b2))
           (cur-url "https://media.example/1")
           (cur-snap nil) (on-rpc nil) (starts nil) (fail nil) (msgs nil))
      ;; Early exit when no auto hosts: avoids page-state lookup on normal events.
      (cl-letf (((symbol-function 'romacs-browser-page-state) (lambda (_) (ert-fail "Unexpected page-state"))))
        (with-current-buffer b1 (should-not (romacs-browser-video--eligible-p))))
      (cl-letf (((symbol-function 'romacs-browser-page-state)
                 (lambda (p) (list :url (cond ((eq p p1) cur-url)
                                              ((eq p p2) "https://media.example/2")
                                              ((eq p (buffer-local-value 'romacs-browser-page b-priv)) "https://media.example/p")
                                              (t "https://sub.media.example/1"))
                                   :title "Watch")))
                ((symbol-function 'romacs-browser-call)
                 (lambda (_p method &rest _)
                   (when (equal method "Romacs.video.sources")
                     (when on-rpc (funcall on-rpc))
                     cur-snap)))
                ((symbol-function 'romacs-browser-video-start)
                 (lambda (&rest args)
                   (push args starts)
                   (when fail (user-error "Missing yt-dlp for https://cdn.example/a.m3u8?k=secret"))
                   1))
                ((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
        ;; A detected manifest can be downloaded even when the embed reports no player.
        (save-window-excursion
          (switch-to-buffer b1)
          (romacs-browser-video-toggle-notify)
          (should romacs-browser-video--timer)
          (should-not (buffer-local-value 'romacs-browser-video--timer b-priv))
          (should-not (buffer-local-value 'romacs-browser-video--timer b-sub))
          (setq msgs nil cur-snap (list :url cur-url :document 1 :sources [] :playing []))
          (romacs-browser-video--poll-buffer b1)
          (should-not msgs)
          (setq cur-snap (plist-put cur-snap :sources
                                    [(:kind "dash" :frame "f" :url "https://cdn.example/v.mpd?secret")]))
          (let ((romacs-browser-download-prompt t))
            (dotimes (_ 2) (romacs-browser-video--poll-buffer b1)))
          (should (= (length msgs) 1))
          (should (eq (get-text-property 0 'face (car msgs)) 'success))
          (should (string-search "C-c C-v d" (car msgs)))
          (should-not (string-search "secret" (car msgs)))
          ;; A changed watch URL still offers an explicit page download.
          (setq cur-snap (list :url cur-url :document 2 :sources []
                               :playing [(:frame "f" :main t :url "blob:https://media.example/1"
                                          :locationChanged t)]))
          (romacs-browser-video--poll-buffer b1)
          (should (= (length msgs) 2))
          ;; A replacement helper can reuse a previous document number.
          (romacs-browser-video--on-event p1 'dead nil)
          (romacs-browser-video--on-event p1 'load-finished nil)
          (romacs-browser-video--poll-buffer b1)
          (should (= (length msgs) 3))
          (setq cur-snap (plist-put cur-snap :document 3)
                on-rpc (lambda () (setq romacs-browser-video-notify-hosts nil)))
          (romacs-browser-video--poll-buffer b1)
          (should (= (length msgs) 3))
          (should-not starts)
          (should-not romacs-browser-video--timer)
          (setq msgs nil on-rpc nil cur-snap nil))
        (with-current-buffer b1 (romacs-browser-video-toggle-auto))
        (should (buffer-local-value 'romacs-browser-video--timer b1))
        (should (buffer-local-value 'romacs-browser-video--timer b2))
        (should-not (buffer-local-value 'romacs-browser-video--timer b-sub))
        (should-not (buffer-local-value 'romacs-browser-video--timer b-priv))
        (let ((t2 (buffer-local-value 'romacs-browser-video--timer b2)))
          (kill-buffer b2)
          (should-not (memq t2 timer-list)))
        ;; download-prompt pauses RPC while keeping opted-in timer alive so clearing it resumes (B-03).
        (setq cur-snap (list :url cur-url :document 1
                             :sources [(:frame "f1" :url "https://cdn.example/a.m3u8" :kind "hls")]
                             :playing [(:frame "f1" :url "blob:https://media.example/1")]))
        (let ((romacs-browser-download-prompt t) (rpc-hits 0))
          (setq on-rpc (lambda () (cl-incf rpc-hits)))
          (romacs-browser-video--poll-buffer b1)
          (should-not starts)
          (should (= rpc-hits 0))
          (should (buffer-local-value 'romacs-browser-video--timer b1)))
        (setq on-rpc nil)
        ;; Pending manual chooser defers auto before, during initial RPC, and after RPC wait (B-01).
        (with-current-buffer b1 (setq romacs-browser-video--pending (list p1 cur-url 1)))
        (romacs-browser-video--poll-buffer b1)
        (should-not starts)
        (with-current-buffer b1 (setq romacs-browser-video--pending nil))
        (setq on-rpc (lambda () (with-current-buffer b1 (setq romacs-browser-video--pending (list p1 cur-url 1)))))
        (romacs-browser-video--poll-buffer b1)
        (should-not starts)
        (with-current-buffer b1 (setq romacs-browser-video--pending nil))
        ;; Poll finishing during choose's initial snapshot RPC sees reserved token; failure/newer token safe.
        (let ((newer (list p1 cur-url 9)))
          (setq on-rpc (lambda ()
                         (with-current-buffer b1
                           (should romacs-browser-video--pending)
                           (romacs-browser-video--maybe-auto-start p1 cur-url cur-snap))
                         (error "RPC failed")))
          (with-current-buffer b1
            (should-error (romacs-browser-video-choose) :type 'user-error)
            (should-not romacs-browser-video--pending)
            (should-not starts))
          (setq on-rpc (lambda ()
                         (with-current-buffer b1 (setq romacs-browser-video--pending newer))
                         (error "RPC failed")))
          (with-current-buffer b1
            (should-error (romacs-browser-video-choose) :type 'user-error)
            (should (eq romacs-browser-video--pending newer))
            (setq romacs-browser-video--pending nil)))
        (setq on-rpc nil)
        ;; Auto blob fallback uses 'site; SPA top-URL change mid-wait is rejected, next tick downloads new URL.
        (setq cur-snap (list :url cur-url :document 1 :sources []
                             :playing [(:frame "f1" :url "blob:https://media.example/1" :main t
                                        :frameUrl cur-url)]))
        (setq on-rpc (lambda () (setq cur-url "https://media.example/2")))
        (romacs-browser-video--poll-buffer b1)
        (should-not starts)
        (setq on-rpc nil
              cur-snap (list :url cur-url :document 1 :sources []
                             :playing [(:frame "f1" :url "blob:https://media.example/2" :main t
                                        :frameUrl cur-url)]))
        (romacs-browser-video--poll-buffer b1)
        (should (equal (car starts) (list p1 "https://media.example/2" "Watch" nil 'site)))
        ;; Manual page choice dedups automatic download of same playback, while choosing preloaded B does NOT suppress playing A (B-04).
        (let ((cb nil))
          (setq cur-url "https://media.example/3"
                cur-snap (list :url cur-url :document 1
                               :sources [(:frame "f1" :url "https://cdn.example/playing-a.m3u8" :kind "hls")
                                         (:frame "f2" :url "https://cdn.example/preload-b.mp4" :kind "video")]
                               :playing [(:frame "f1" :url "blob:https://media.example/3" :main t)]))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_p col &rest _)
                       (or (cl-find-if (lambda (s) (string-search "preload-b.mp4" s)) (mapcar #'car col)) (caar col))))
                    ((symbol-function 'romacs-browser-video-formats) (lambda (_u fn &optional _r) (setq cb fn))))
            (with-current-buffer b1
              (romacs-browser-video-choose)
              (funcall cb '((:id "720" :label "720p")))))
          (should (= (length starts) 2))
          ;; Playing A was NOT marked attempted by choosing preloaded B, so auto still downloads A.
          (romacs-browser-video--poll-buffer b1)
          (should (= (length starts) 3))
          (should (equal (nth 1 (car starts)) "https://cdn.example/playing-a.m3u8"))
          ;; Now test manual Page choice for main-frame playback -> marks active main playback attempted.
          (setq cur-url "https://media.example/4"
                cur-snap (list :url cur-url :document 1
                               :sources [(:frame "f1" :url "https://cdn.example/m4.m3u8" :kind "hls")]
                               :playing [(:frame "f1" :url "blob:https://media.example/4" :main t)]))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_p col &rest _)
                       (or (cl-find-if (lambda (s) (string-search "Page" s)) (mapcar #'car col)) (caar col))))
                    ((symbol-function 'romacs-browser-video-formats) (lambda (_u fn &optional _r) (setq cb fn))))
            (with-current-buffer b1
              (romacs-browser-video-choose)
              (funcall cb '((:id "720" :label "720p")))))
          (should (= (length starts) 4))
          (romacs-browser-video--poll-buffer b1)
          (should (= (length starts) 4))
          ;; Choosing Page while A plays, then playback switches to B during probe, must NOT mark B attempted.
          (setq cur-url "https://media.example/5"
                cur-snap (list :url cur-url :document 1
                               :sources [(:frame "f1" :url "https://cdn.example/a5.m3u8" :kind "hls")]
                               :playing [(:frame "f1" :url "blob:https://media.example/5a" :main t)]))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_p col &rest _)
                       (or (cl-find-if (lambda (s) (string-search "Page" s)) (mapcar #'car col)) (caar col))))
                    ((symbol-function 'romacs-browser-video-formats) (lambda (_u fn &optional _r) (setq cb fn))))
            (with-current-buffer b1
              (romacs-browser-video-choose)
              (setq cur-snap (list :url cur-url :document 1
                                   :sources [(:frame "f1" :url "https://cdn.example/b5.m3u8" :kind "hls")]
                                   :playing [(:frame "f1" :url "blob:https://media.example/5b" :main t)]))
              (funcall cb '((:id "720" :label "720p")))))
          (should (= (length starts) 5))
          (romacs-browser-video--poll-buffer b1)
          (should (= (length starts) 6))
          (should (equal (nth 1 (car starts)) "https://cdn.example/b5.m3u8")))
        (setq cur-url "https://media.example/1"
              cur-snap (list :url cur-url :document 1
                             :sources [(:frame "f1" :url "https://cdn.example/a.m3u8" :kind "hls")]
                             :playing [(:frame "f1" :url "blob:https://media.example/1")])
              starts nil)
        ;; Failure surfaces once (sanitized) and never relaunches for same document.
        (setq fail t msgs nil)
        (romacs-browser-video--poll-buffer b1)
        (should (= (length starts) 1))
        (should (cl-some (lambda (m) (and (string-search "yt-dlp" m) (not (string-search "secret" m)))) msgs))
        (setq fail nil msgs nil)
        (romacs-browser-video--poll-buffer b1)
        (should (= (length starts) 1))
        (should-not msgs)
        (setq cur-snap (plist-put (copy-sequence cur-snap) :document 2))
        (romacs-browser-video--poll-buffer b1)
        (should (= (length starts) 2))
        ;; Revoking consent or replacing page during RPC wait prevents start.
        (setq cur-snap (plist-put (copy-sequence cur-snap) :document 3)
              on-rpc (lambda () (setq romacs-browser-video-auto-hosts nil)))
        (romacs-browser-video--poll-buffer b1)
        (should (= (length starts) 2))
        (should-not (buffer-local-value 'romacs-browser-video--timer b1))
        (setq romacs-browser-video-auto-hosts '("media.example")
              cur-snap (plist-put (copy-sequence cur-snap) :document 4)
              on-rpc (lambda () (with-current-buffer b1 (setq romacs-browser-page (+ p1 99)))))
        (romacs-browser-video--poll-buffer b1)
        (should (= (length starts) 2))
        (setq on-rpc nil)
        (with-current-buffer b1
          (setq romacs-browser-page p1)
          (romacs-browser--on-event p1 'load-finished '(:status 200))
          (should romacs-browser-video--timer)
          (romacs-browser--on-event p1 'dead '(:status 0))
          (should-not romacs-browser-video--timer))))))

(provide 'romacs-browser-video-tests)
;;; romacs-browser-video-tests.el ends here
