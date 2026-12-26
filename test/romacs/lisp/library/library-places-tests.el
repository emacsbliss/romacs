;;; library-places-tests.el --- A part is where its player left it  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Every short order of what a user, a player and a lock do to the two parts
;; of a show, against a few lines that say what is to come of it.  The Library,
;; its database and the player's buffer are the real ones: only the program
;; that plays is ours.
;;
;; A part's time is the last its player told, whatever is opened, linked to or
;; marked.  Only the user, or the end of a part, says that it is done.
;;
;; LIBRARY_PLACES=N has N things happen after each start, by default 2: 3 takes
;; a few minutes.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'library)
(require 'romacs-media)
(require 'romacs-media-client)

(defconst library-places--parts (list (concat "1 " (make-string 210 ?x) ".mp4") "2.mp4")
  "The parts there are, one of a name no link used to hold.")
(defvar library-places--path nil "The folder they are in.")
(defvar library-places--id nil "The id of that item.")

;;;; The program that plays, ours

(defvar library-places--engine nil "What plays: (BUFFER STATUS READY INDEX LOADED SECONDS), or nil.")

(defun library-places--client (source ready status _failed)
  "Play SOURCE for this buffer: STATUS is told of it, and READY of its picture."
  (ignore source)
  (setq library-places--engine (list (current-buffer) status ready 0 nil 0)))

(defun library-places--tell (seconds)
  "Have what plays be SECONDS into its file, and say so."
  (pcase-let ((`(,buffer ,status ,ready ,index ,loaded ,_) library-places--engine))
    (with-current-buffer buffer
      (unless loaded (funcall ready 7))
      (setf (nth 4 library-places--engine) t (nth 5 library-places--engine) seconds)
      (funcall status `((index . ,index) (time . ,seconds) (duration . 100)))
      ;; It may have been sent elsewhere by that.
      (unless (= seconds (nth 5 library-places--engine))
        (funcall status `((index . ,index) (time . ,(nth 5 library-places--engine)) (duration . 100)))))))

(defun library-places--command (command &rest arguments)
  "Do what a player asks with COMMAND and its ARGUMENTS."
  (pcase command
    ("seek" (setf (nth 5 library-places--engine) (string-to-number (car arguments))))
    ("playlist-prev" (library-places--turns -1))))

(defun library-places--turns (step)
  "Have what plays go STEP on in its playlist, and say so."
  (pcase-let ((`(,buffer ,status . ,_) library-places--engine))
    (setf (nth 3 library-places--engine) (+ step (nth 3 library-places--engine)) (nth 4 library-places--engine) nil)
    (with-current-buffer buffer (funcall status `((index . ,(nth 3 library-places--engine)))))))

;;;; What is to come of it

(cl-defstruct (library-places--world (:constructor library-places--world))
  "What should be: of each part its TIME, whether it is DONE and played AGAIN
since, the part LEFT and that done LAST, and what plays: PART from AT seconds,
whether it is LOADED and has TOLD that it ended."
  (time (list 0 0)) (done (list nil nil)) (again (list nil nil)) left last part at loaded told)

(defun library-places--next (world)
  "The part to go on with in WORLD."
  (pcase-let (((cl-struct library-places--world done again left last) world))
    (cond ((and left (or (not (nth left done)) (nth left again))) left)
          ((seq-position done nil))
          (t (- 1 last)))))

(defun library-places--offered (world part)
  "Where PART goes on in WORLD: at its start if it was left in its last tenth."
  (let ((time (nth part (library-places--world-time world)))) (if (< time 90) time 0)))

(defun library-places--saved (world)
  "Have WORLD know where its player is."
  (pcase-let (((cl-struct library-places--world part at loaded) world))
    (when part
      (setf (library-places--world-left world) part)
      (when loaded (setf (nth part (library-places--world-time world)) at)))))

(defun library-places--begun (world part)
  "Have the player of WORLD have begun PART: that is what was left, done or not."
  (setf (library-places--world-told world) nil (library-places--world-left world) part
        (nth part (library-places--world-again world)) (nth part (library-places--world-done world))))

(defun library-places--turned (world part)
  "Have the player of WORLD come to PART from the other, by itself or by its keys."
  (library-places--saved world)
  (setf (library-places--world-part world) part (library-places--world-at world) 0 (library-places--world-loaded world) nil)
  (library-places--begun world part))

(defun library-places--started (world part &optional at)
  "Have the user of WORLD start PART, from AT if a link says so."
  (library-places--saved world)
  (unless (and (not at) (eql part (library-places--world-part world)))
    (unless (eql part (library-places--world-part world)) (setf (library-places--world-loaded world) nil))
    ;; Sent elsewhere before it has loaded it is opened anew.
    (setf (library-places--world-part world) part (library-places--world-at world) (or at (library-places--offered world part))))
  (library-places--begun world part))

(defun library-places--marked (world part done)
  "Have PART of WORLD be DONE, or not."
  (setf (nth part (library-places--world-done world)) done (nth part (library-places--world-again world)) nil)
  (when done (setf (library-places--world-last world) part)))

(defun library-places--plays (world at)
  "Have what plays in WORLD come to be AT seconds.  In its last tenth it is done."
  (setf (library-places--world-at world) at)
  (when (and (>= at 90) (not (library-places--world-told world)))
    (setf (library-places--world-told world) t)
    (library-places--marked world (library-places--world-part world) t)))

;;;; What happens

(defvar library-places--locked nil "The other Romacs, a connection that has the database, or nil.")

(defun library-places--open (fields)
  "Open the show at FIELDS, a link's or nil, as `library-open' once it is read."
  (let ((request (library--request library-places--id fields nil nil)))
    (setq library--awaited request)
    (library--show request (library-parts-in-order library-places--parts))
    (romacs--run-window-change-functions)))

(defun library-places--leave ()
  "Close all players."
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'major-mode buffer) 'romacs-media-mode) (kill-buffer buffer)))
  (setq library-places--engine nil))

(defun library-places--visit (part)
  "Open the file of PART, as from Dired."
  (let ((noninteractive nil))
    (switch-to-buffer (romacs-media-visit (concat library-places--path (nth part library-places--parts))))
    (romacs--run-window-change-functions)))

(defun library-places--part-field (part whole)
  "The field of a link that names PART, by its WHOLE name or as one makes it."
  (concat "filename=" (url-hexify-string (concat (if whole library-places--path "./") (nth part library-places--parts)))))

(defun library-places--lock (lock)
  "Have another Romacs LOCK the database, or let it go."
  (if (not lock) (progn (sqlite-execute library-places--locked "ROLLBACK") (sqlite-close library-places--locked) (setq library-places--locked nil) (library--save-left))
    (setq library-places--locked (sqlite-open library-database))
    (sqlite-execute library-places--locked "BEGIN IMMEDIATE")))

(defconst library-places--events
  '((row 0) (row 1) (link 0 nil) (link 1 40) (gone) (copy) (visit 0) (visit 1) (open) (next) (previous) (play) (end) (save) (lock) (unlock)
    (mark (0) t) (mark (0) nil) (mark (0 1) t) (leave))
  "What may happen, in any order.")

(defun library-places--may-p (world event)
  "Whether EVENT can happen in WORLD.  With a lock nothing is opened or marked."
  (let ((part (library-places--world-part world)))
    (pcase (car event)
      ('next (and (eql part 0) (library-places--world-loaded world)
                  ;; One visited is alone.
                  (buffer-local-value 'romacs-media--playlist (car library-places--engine))))
      ('previous (and (eql part 1) (buffer-local-value 'romacs-media--playlist (car library-places--engine))))
      ((or 'save 'leave 'play) part)
      ('end (and part (library-places--world-loaded world)))
      ('unlock library-places--locked)
      ('copy (and (not library-places--locked) (library-places--world-left world)))
      (_ (not library-places--locked)))))

(defun library-places--do (world event)
  "Do EVENT, and have WORLD be what should come of it."
  (pcase-exhaustive event
    (`(row ,part) (library-places--started world part)
     (library-places--open (library-places--part-field part nil)))
    (`(link ,part ,at) (library-places--started world part at)
     (library-places--open (concat (library-places--part-field part t) (if at (format "&time=%d" at) ""))))
    ('(gone) (library-places--saved world) (library-places--started world (library-places--next world))
     (library-places--open "filename=./3.mp4&time=77"))
    ('(open) (library-places--saved world) (library-places--started world (library-places--next world))
     (library-places--open nil))
    ('(copy)
     (library-save-all) (library-places--saved world)
     (let ((left (library-places--world-left world)))
       (library-places--started world left (library-places--offered world left)))
     (should (string-match "::\\(.*?\\)\\]" (library-link library-places--id)))
     (library-places--open (match-string 1 (library-link library-places--id))))
    (`(visit ,part)
     (library-places--saved world) (setf (library-places--world-part world) nil) (library-places--started world part)
     (library-places--leave) (library-places--visit part))
    ('(next) (library-places--turned world 1) (library-places--turns 1))
    ('(previous) (library-places--turned world 0)
     (with-current-buffer (car library-places--engine) (romacs-media-previous)))
    ('(play)
     (if (not (library-places--world-loaded world)) (setf (library-places--world-loaded world) t)
       (let ((at (library-places--world-at world))) (library-places--plays world (if (>= at 90) (min 97 (1+ at)) (+ at 7)))))
     (library-places--tell (if (nth 4 library-places--engine) (library-places--world-at world) 0)))
    ('(end)
     (library-places--plays world 91)
     (library-places--tell 88) (library-places--tell 91))
    ('(save) (library-places--saved world) (library-save-all))
    ('(lock) (library-places--lock t))
    ('(unlock) (library-places--lock nil))
    (`(mark ,parts ,done)
     (library-places--saved world) (dolist (part parts) (library-places--marked world part done))
     (library-save-all)
     (library-part-done library-places--id (mapcar (lambda (part) (nth part library-places--parts)) parts) (not done)))
    ('(leave) (library-places--saved world) (setf (library-places--world-part world) nil) (library-places--leave))))

(defun library-places--is ()
  "What the Library has of all.
Each part's time, whether it is done and played again; the part left, with the
time told of it; what to go on with; and what plays."
  (let* ((item (library-item library-places--id)) (facts (library--parts-facts item)) (kept (library-parts-kept item)) (left (library-part-left item)))
    (list (mapcar (lambda (part)
                    (pcase-let ((`(,done ,_ ,_ ,again) (gethash part kept)))
                      (list (truncate (or (nth 1 (gethash part facts)) 0)) (and done t) (and again t))))
                  library-places--parts)
          (and left (list (seq-position library-places--parts left) (truncate (alist-get 'time (plist-get item :place)))))
          (seq-position library-places--parts (library-part-to-go-on item (library-parts-in-order library-places--parts) kept left))
          (and library-places--engine
               (with-current-buffer (car library-places--engine)
                 (list (seq-position library-places--parts (file-name-nondirectory romacs-media--source)) (truncate romacs-media--time)))))))

(defun library-places--should-be (world)
  "The same of WORLD."
  (pcase-let (((cl-struct library-places--world time done again left part at) world))
    (list (cl-mapcar #'list time done again) (and left (list left (library-places--offered world left))) (library-places--next world)
          (and part (list part at)))))

(defun library-places--run (events)
  "Do EVENTS from the start, as many as can happen, and check each.
Return whether all did."
  (let ((world (library-places--world)) (done nil))
    (library-places--leave)
    (setq library--left nil library--awaited nil library--stamp 0)
    (dolist (sql '("DELETE FROM parts" "DELETE FROM begun" "UPDATE items SET place = NULL, opened = NULL")) (library--do sql))
    (unwind-protect
        (while (and events (library-places--may-p world (car events)))
          (push (pop events) done)
          (library-places--do world (car done))
          (unless library-places--locked
            (should (equal (cons (reverse done) (library-places--should-be world)) (cons (reverse done) (library-places--is)))))
          ;; One that was replaced plays on where none sees it.
          (should (<= (seq-count (lambda (buffer) (eq (buffer-local-value 'major-mode buffer) 'romacs-media-mode)) (buffer-list)) 1)))
      (when library-places--locked (library-places--lock nil)))
    (null events)))

(defmacro library-places--with (&rest body)
  "BODY with a Library that has the show, and the program that plays, ours."
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "library-places-" t)))) (temporary-file-directory "/nowhere/")
          (library-database (expand-file-name "library.sqlite" root)) (library--connection nil) (library-sources nil) (library--left nil)
          (library-places--path (expand-file-name "Show/" root)) (inhibit-message t) (library-places--engine nil) (library-left-functions nil) (library--stamp 0))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (make-directory library-places--path)
           (dolist (part library-places--parts) (write-region "" nil (concat library-places--path part) nil 'silent))
           (cl-letf (((symbol-function 'romacs-media-client-open) #'library-places--client)
                     ((symbol-function 'romacs-media-client-command) #'library-places--command)
                     ((symbol-function 'display-graphic-p) #'always)
                     ((symbol-function 'library--identify) #'ignore))
             (library--write-entry (library-scan-entry (list library-places--path "Show" :type 'series) (list nil)))
             (let ((library-places--id (library-id library-places--path))) ,@body)))
       (library-places--leave)
       (when library--connection (sqlite-close (cdr library--connection)))
       (delete-directory root t))))

(defun library-places--all (start length)
  "Run START and each order of up to LENGTH events after it that can happen.
Return how many there were."
  (let ((runs 0))
    (cl-labels ((from (events length)
                  (when (library-places--run events)
                    (cl-incf runs)
                    (unless (zerop length) (dolist (event library-places--events) (from (append events (list event)) (1- length)))))))
      (from start length))
    runs))

(defconst library-places--starts
  '(nil ((row 0) (play) (play)) ((row 0) (play) (play) (next) (play) (play)) ((row 0) (play) (end) (leave))
    ((row 0) (play) (end))
    ((row 0) (play) (play) (lock) (play)))
  "What happened first: nothing, one part plays, the second after it, and one
was played to its end, its player closed or not; and one plays while another
Romacs has the database.")

(defun library-places--check (start)
  "Check what may come after START, one of `library-places--starts'."
  (library-places--with
   (should (< 20 (library-places--all start (string-to-number (or (getenv "LIBRARY_PLACES") "2")))))))

(defmacro library-places--at-one-time (&rest body)
  "BODY while the clock stands still."
  `(let ((now (float-time))) (cl-letf (((symbol-function 'float-time) (lambda (&optional time) (if time (time-to-seconds time) now)))) ,@body)))

;; Defects: a file that is visited, or a link without its file, sets the time
;; of an episode that did not play; RET on what plays takes it back; a player
;; that was replaced plays on; one started again at its end is never done again;
;; a done one that a player went on to by itself is not what one goes on with.
(ert-deftest library-places-any-order-from-nothing () (library-places--check (nth 0 library-places--starts)))
(ert-deftest library-places-any-order-as-one-plays () (library-places--check (nth 1 library-places--starts)))
;; Defect: what happens in one tick of the clock counts in no order.
(ert-deftest library-places-any-order-at-one-time ()
  (library-places--at-one-time (library-places--check (nth 2 library-places--starts))))
(ert-deftest library-places-any-order-at-the-end () (library-places--check (nth 4 library-places--starts)))
;; Defect: what could not be saved while another Romacs wrote is lost.
(ert-deftest library-places-any-order-behind-a-lock () (library-places--check (nth 5 library-places--starts)))
(ert-deftest library-places-any-order-after-the-end ()
  (library-places--at-one-time (library-places--check (nth 3 library-places--starts))))

;; Defect: what is written late, by a Romacs that had to wait, undoes what is newer.
(ert-deftest library-part-after-is-the-same-in-any-order ()
  "Of two places, a start and two ends, whenever each comes and is written."
  (cl-labels ((orders (list) (if (null list) (list nil)
                               (cl-loop for one in list append (mapcar (lambda (rest) (cons one rest)) (orders (remq one list)))))))
    (dolist (times (orders '(1 2 3 4 5)))
      (let ((events (cl-mapcar #'cons '((left 5 100) (left 60 100) begin done done) times)) (all nil))
        (dolist (order (orders events))
          (cl-pushnew (let ((facts nil)) (pcase-dolist (`(,event . ,at) order facts) (setq facts (library-part-after facts event at)))) all :test #'equal))
        (pcase-let ((`(,first ,second ,begun . ,ends) times))
          (should (equal all `((,(apply #'max ends) ,(if (< first second) 60 5) 100 ,(max first second) ,begun)))))))
    ;; At one time a start counts after an end, and a mark says no time.
    (should (equal (library-part-told '(4 60 100 3 4) t) '(4 60 100 t)))
    (should (equal (library-part-told '(4 90 100 3 nil) t) '(4 nil 100 nil)))
    (should (equal (library-part-told '(nil 95 100 3 nil) nil) '(nil 95 100 nil)))
    (should (equal (library-part-after '(4 60 100 3 2) 'undone 9) '(nil 60 100 3 2)))))

(provide 'library-places-tests)
;;; library-places-tests.el ends here
