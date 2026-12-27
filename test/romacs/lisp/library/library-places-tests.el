;;; library-places-tests.el --- A part is where its player left it  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Every short order of what a user, two players and a lock do to the two parts
;; of a show, against a few lines that say what is to come of it.  The Library,
;; its database and the players' buffers are the real ones: only the program
;; that plays is ours.
;;
;; What a player tells is all there is to know: that it began a part, and where
;; in it it is, as of when it told it.  Only the user, or the end of a part,
;; says that it is done.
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

(cl-defstruct (library-places--engine (:constructor library-places--engine (status ready failed)))
  "What plays in a buffer: whom it tells its STATUS, that it is READY and that it
FAILED, the INDEX of what it plays and whether that is LOADED, at how many
SECONDS it is and whether it was SENT there."
  status ready failed (index 0) loaded (seconds 0) sent)

(defvar-local library-places--engine nil "What plays in this buffer.")
(defvar library-places--player nil "The buffer of the first player, or nil.")
(defvar library-places--other nil "The buffer of the player beside that, once there was one.")

(defun library-places--client (_source ready status failed)
  "Play for this buffer, telling it by READY, STATUS and FAILED."
  (setq library-places--engine (library-places--engine status ready failed)
        library-places--player (or library-places--player (current-buffer))))

(defun library-places--say (engine seconds)
  "Have ENGINE say that it is SECONDS into its file."
  (funcall (library-places--engine-status engine) `((index . ,(library-places--engine-index engine)) (time . ,seconds) (duration . 100))))

(defun library-places--tell (engine seconds)
  "Have ENGINE, this buffer's, be SECONDS into its file, and say so."
  (setf (library-places--engine-seconds engine) seconds (library-places--engine-sent engine) nil)
  (unless (library-places--engine-loaded engine)
    (setf (library-places--engine-loaded engine) t)
    (funcall (library-places--engine-ready engine) 7))
  (library-places--say engine seconds))

(defun library-places--further (at)
  "Where what is AT seconds is a little later."
  (if (>= at 90) (min 97 (1+ at)) (+ at 7)))

(defun library-places--play (buffer)
  "Have what plays in BUFFER say where it is: at the start of a file, twice if it
was sent elsewhere, then there, and else a little further."
  (with-current-buffer buffer
    (let ((engine library-places--engine))
      (if (or (library-places--engine-sent engine) (not (library-places--engine-loaded engine)))
          (progn (unless (library-places--engine-loaded engine)
                   (library-places--tell engine 0)
                   (when (library-places--engine-sent engine) (library-places--say engine 0)))
                 (when (library-places--engine-sent engine) (library-places--tell engine (library-places--engine-seconds engine))))
        (library-places--tell engine (library-places--further (library-places--engine-seconds engine)))))))

(defun library-places--turns (step)
  "Have what plays in this buffer go STEP on in its playlist, and say so."
  (let ((engine library-places--engine))
    (cl-incf (library-places--engine-index engine) step)
    (setf (library-places--engine-loaded engine) nil (library-places--engine-seconds engine) 0)
    (funcall (library-places--engine-status engine) `((index . ,(library-places--engine-index engine))))))

(defun library-places--command (command &rest arguments)
  "Do what the player here asks with COMMAND and its ARGUMENTS."
  (pcase command
    ("seek" (setf (library-places--engine-seconds library-places--engine) (string-to-number (car arguments))
                  (library-places--engine-sent library-places--engine) t))
    ("playlist-prev" (library-places--turns -1))))

;;;; What is to come of it

(cl-defstruct (library-places--runs (:constructor library-places--runs (part at)))
  "A player that runs PART and is AT so many seconds of it.  It is FRESH till it
told that, its next report will BEGIN the part, and it TOLD that it ended.  What
it SAID last is (PART AT WHEN), and that is UNSAVED or nil."
  part at (fresh t) (begin t) told said unsaved)

(cl-defstruct (library-places--world (:constructor library-places--world))
  "What should be: of each part where it is KEPT, (AT . WHEN), whether it is DONE
and begun AGAIN since; the part LEFT, (PART . WHEN), and that done LAST; the
FIRST player and one ASIDE, or nil; and what time it is NOW."
  (kept (list '(0 . 0) '(0 . 0))) (done (list nil nil)) (again (list nil nil)) left last first aside (now 0))

(defun library-places--players (world)
  "The players in WORLD."
  (delq nil (list (library-places--world-first world) (library-places--world-aside world))))

(defun library-places--next (world)
  "The part to go on with in WORLD."
  (pcase-let (((cl-struct library-places--world done again (left `(,left . ,_)) last) world))
    (cond ((and left (or (not (nth left done)) (nth left again))) left)
          ((seq-position done nil))
          (t (- 1 last)))))

(defun library-places--offered (world part)
  "Where PART goes on in WORLD: at its start if it was left in its last tenth."
  (let ((at (car (nth part (library-places--world-kept world))))) (if (< at 90) at 0)))

(defun library-places--save (world runs)
  "Have WORLD know what the player RUNS said, unless it knows of something newer."
  (pcase (library-places--runs-unsaved runs)
    (`(,part ,at ,when)
     (when (> when (cdr (nth part (library-places--world-kept world)))) (setf (nth part (library-places--world-kept world)) (cons at when)))
     (when (> when (or (cdr (library-places--world-left world)) 0)) (setf (library-places--world-left world) (cons part when)))
     (setf (library-places--runs-unsaved runs) nil))))

(defun library-places--saved (world)
  "Have WORLD know what all its players said."
  (dolist (runs (library-places--players world)) (library-places--save world runs)))

(defun library-places--marked (world part done)
  "Have PART of WORLD be DONE, or not."
  (setf (nth part (library-places--world-done world)) done (nth part (library-places--world-again world)) nil)
  (when done (setf (library-places--world-last world) part)))

(defun library-places--says (world runs at)
  "Have the player RUNS of WORLD say that it is AT so many seconds.
The first time that begins its part, and in the last tenth that is done."
  (pcase-let* (((cl-struct library-places--runs part begin told said) runs) (before (nth 1 said)))
    (when begin (library-places--save world runs))
    (setf (library-places--runs-at runs) at (library-places--runs-fresh runs) nil (library-places--runs-begin runs) nil
          (library-places--runs-said runs) (list part at (cl-incf (library-places--world-now world)))
          (library-places--runs-unsaved runs) (library-places--runs-said runs))
    (cond (begin (setf (library-places--runs-told runs) nil (nth part (library-places--world-again world)) (nth part (library-places--world-done world)))
                 (library-places--save world runs))
          ((and (not told) (>= at 90) (< 0 (- at before) 10))
           (setf (library-places--runs-told runs) t)
           (library-places--marked world part t)))))

(defun library-places--runs-on (world runs)
  "Have the player RUNS of WORLD say where it is next."
  (library-places--says world runs (if (library-places--runs-fresh runs) (library-places--runs-at runs) (library-places--further (library-places--runs-at runs)))))

(defun library-places--started (world part &optional at)
  "Have the user of WORLD start PART, from AT if a link says so.
What plays it goes on, and it is begun again."
  (library-places--saved world)
  (let ((runs (library-places--world-first world)))
    (if (and runs (not at) (eql part (library-places--runs-part runs))) (setf (library-places--runs-begin runs) t)
      (let ((new (library-places--runs part (or at (library-places--offered world part)))))
        ;; Until it says otherwise what the player said last is where it is.
        (when (and runs (library-places--same-player-p)) (setf (library-places--runs-said new) (library-places--runs-said runs)))
        (setf (library-places--world-first world) new)))))

(defun library-places--turned (world part)
  "Have the first player of WORLD come to PART from the other, by itself or by
its keys.  It said nothing yet."
  (let ((runs (library-places--world-first world)))
    (setf (library-places--runs-part runs) part (library-places--runs-at runs) 0 (library-places--runs-fresh runs) t (library-places--runs-begin runs) t)))

(defun library-places--beside (world)
  "Have a second player of WORLD, which has nothing unsaved, play the first part
from where that was left, and a little further."
  (let ((runs (library-places--runs 0 (library-places--offered world 0))))
    (setf (library-places--world-aside world) runs)
    (dotimes (_ 2) (library-places--runs-on world runs))))

;;;; What happens

(defvar library-places--locked nil "The other Romacs, a connection that has the database, or nil.")

(defun library-places--open (fields)
  "Open the show at FIELDS, a link's or nil, as `library-open' once it is read."
  (let ((request (library--request library-places--id fields nil nil)))
    (setq library--awaited request)
    (library--show request (library-parts-in-order library-places--parts))
    (setq library-places--player (current-buffer))
    (romacs--run-window-change-functions)))

(defun library-places--buffers ()
  "The players' buffers."
  (seq-filter (lambda (buffer) (eq (buffer-local-value 'major-mode buffer) 'romacs-media-mode)) (buffer-list)))

(defun library-places--same-player-p ()
  "Whether the first player goes to another place or part in its own buffer: one
of a playlist does."
  (and library-places--player (buffer-local-value 'romacs-media--playlist library-places--player) t))

(defun library-places--leave ()
  "Close all players."
  (mapc #'kill-buffer (library-places--buffers))
  (setq library-places--player nil)
  (delete-other-windows))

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
  '((row 0) (row 1) (link 0 nil) (link 1 40) (gone) (copy) (visit 0) (visit 1) (open) (aside) (next) (previous) (play) (end) (again) (fail)
    (save) (lock) (unlock) (mark (0) t) (mark (0) nil) (mark (0 1) t) (leave))
  "What may happen, in any order.")

(defun library-places--may-p (world event)
  "Whether EVENT can happen in WORLD.  With a lock nothing is opened or marked,
and with two players nothing is opened."
  (pcase-let* (((cl-struct library-places--world first aside left) world)
               (part (and first (library-places--runs-part first))) (runs (and first (not (library-places--runs-fresh first))))
               ;; One visited is alone.
               (list (and first (buffer-local-value 'romacs-media--playlist library-places--player))))
    (pcase (car event)
      ('next (and runs list (eql part 0)))
      ('previous (and list (eql part 1)))
      ((or 'save 'leave 'play 'fail) part)
      ('end runs)
      ('again (and runs (>= (library-places--runs-at first) 90)))
      ('unlock library-places--locked)
      ((or 'lock 'mark) (not library-places--locked))
      ('aside (or aside (and part (not library-places--locked))))
      ('copy (and left (not aside) (not library-places--locked)))
      (_ (not (or aside library-places--locked))))))

(defun library-places--open-aside ()
  "Have the file of the first part play in a window of its own."
  (select-window (split-window))
  (library-places--visit 0)
  (setq library-places--other (current-buffer))
  (dotimes (_ 2) (library-places--play library-places--other)))

(defun library-places--aside (world)
  "Have the player beside the first of WORLD play on, or one come there."
  (pcase (library-places--world-aside world)
    ('nil (library-places--saved world) (library-places--beside world) (library-places--open-aside))
    (runs (library-places--runs-on world runs) (library-places--play library-places--other))))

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
     (let ((left (car (library-places--world-left world))))
       (library-places--started world left (library-places--offered world left)))
     (should (string-match "::\\(.*?\\)\\]" (library-link library-places--id)))
     (library-places--open (match-string 1 (library-link library-places--id))))
    (`(visit ,part)
     (library-places--saved world) (setf (library-places--world-first world) nil)
     (library-places--leave) (library-places--started world part) (library-places--visit part))
    ('(aside) (library-places--aside world))
    ('(next) (library-places--turned world 1) (with-current-buffer library-places--player (library-places--turns 1)))
    ('(previous) (library-places--turned world 0) (with-current-buffer library-places--player (romacs-media-previous)))
    ('(play) (library-places--runs-on world (library-places--world-first world)) (library-places--play library-places--player))
    ('(end)
     (dolist (at '(88 91))
       (library-places--says world (library-places--world-first world) at)
       (with-current-buffer library-places--player (library-places--tell library-places--engine at))))
    ('(again)
     (library-places--says world (library-places--world-first world) 99)
     (setf (library-places--runs-begin (library-places--world-first world)) t)
     (library-places--says world (library-places--world-first world) 8)
     (with-current-buffer library-places--player
       (dolist (at '(99 8)) (library-places--tell library-places--engine at))))
    ('(fail)
     (library-places--save world (library-places--world-first world)) (setf (library-places--world-first world) nil)
     (with-current-buffer library-places--player (funcall (library-places--engine-failed library-places--engine) "No such disk"))
     (setq library-places--player nil))
    ('(save) (library-places--saved world) (library-save-all))
    ('(lock) (library-places--lock t))
    ('(unlock) (library-places--lock nil))
    (`(mark ,parts ,done)
     (library-places--saved world) (dolist (part parts) (library-places--marked world part done))
     (library-save-all)
     (library-part-done library-places--id (mapcar (lambda (part) (nth part library-places--parts)) parts) (not done)))
    ('(leave) (library-places--saved world) (setf (library-places--world-first world) nil (library-places--world-aside world) nil) (library-places--leave))))

(defun library-places--is ()
  "What the Library has of all.
Each part's time, whether it is done and begun again; the part left, with the
time told of it; what to go on with; what the first player has; and what plays,
with the time that was told last."
  (let* ((item (library-item library-places--id)) (facts (library--parts-facts item)) (kept (library-parts-kept item)) (left (library-part-left item)))
    (list (mapcar (lambda (part)
                    (pcase-let ((`(,done ,_ ,_ ,again) (gethash part kept)))
                      (list (truncate (or (nth 1 (gethash part facts)) 0)) (and done t) (and again t))))
                  library-places--parts)
          (and left (list (seq-position library-places--parts left) (truncate (alist-get 'time (plist-get item :place)))))
          (seq-position library-places--parts (library-part-to-go-on item (library-parts-in-order library-places--parts) kept left))
          (and library-places--player
               (seq-position library-places--parts (file-name-nondirectory (buffer-local-value 'romacs-media--source library-places--player))))
          (pcase (library-playing library-places--id)
            (`(,part ,time . ,_) (list (seq-position library-places--parts part) (truncate time)))))))

(defun library-places--should-be (world)
  "The same of WORLD."
  (pcase-let (((cl-struct library-places--world kept done again left first) world))
    (list (cl-mapcar (lambda (kept done again) (list (car kept) done again)) kept done again)
          (and left (list (car left) (library-places--offered world (car left)))) (library-places--next world)
          (and first (library-places--runs-part first))
          (seq-take (car (sort (delq nil (mapcar #'library-places--runs-said (library-places--players world))) (lambda (a b) (> (nth 2 a) (nth 2 b))))) 2))))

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
            (let ((should-be (library-places--should-be world)) (is (library-places--is)))
              (unless (equal should-be is) (ert-fail (format "%S: should be %S, is %S" (reverse done) should-be is)))))
          ;; One that was replaced plays on where none sees it.
          (should (<= (length (library-places--buffers)) (if (library-places--world-aside world) 2 1))))
      (when library-places--locked (library-places--lock nil)))
    (null events)))

(defmacro library-places--with (&rest body)
  "BODY with a Library that has the show, and the program that plays, ours."
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "library-places-" t)))) (temporary-file-directory "/nowhere/")
          (library-database (expand-file-name "library.sqlite" root)) (library--connection nil) (library-sources nil) (library--left nil)
          (library-places--path (expand-file-name "Show/" root)) (inhibit-message t) (library-places--player nil) (library-places--other nil) (library-left-functions nil) (library--stamp 0))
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
    ((row 0) (play) (play) (lock) (play))
    ((row 0) (play) (play) (aside) (play)))
  "What happened first: nothing, one part plays, the second after it, and one
was played to its end, its player closed or not; one plays while another Romacs
has the database; and two players have one, of which the first told more since.")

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
;; a done one that a player went on to by itself, or had again from its end, is
;; not what one goes on with.
(ert-deftest library-places-any-order-from-nothing () (library-places--check (nth 0 library-places--starts)))
(ert-deftest library-places-any-order-as-one-plays () (library-places--check (nth 1 library-places--starts)))
;; Defect: what happens in one tick of the clock counts in no order.
(ert-deftest library-places-any-order-at-one-time ()
  (library-places--at-one-time (library-places--check (nth 2 library-places--starts))))
(ert-deftest library-places-any-order-at-the-end () (library-places--check (nth 4 library-places--starts)))
;; Defect: what could not be saved while another Romacs wrote is lost.
(ert-deftest library-places-any-order-behind-a-lock () (library-places--check (nth 5 library-places--starts)))
;; Defect: what another player of the same told before is saved over what is newer.
(ert-deftest library-places-any-order-beside-another () (library-places--check (nth 6 library-places--starts)))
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
