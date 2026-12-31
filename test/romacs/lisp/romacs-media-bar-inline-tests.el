;;; romacs-media-bar-inline-tests.el --- Inline playback controls  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-media-bar)

(ert-deftest romacs-media-bar-inline-starts-clear-until-interaction ()
  (with-temp-buffer
    (let ((noninteractive nil) (romacs-media-bar-visibility 'auto)
          (overlay (make-overlay 1 1)))
      (cl-letf (((symbol-function 'display-graphic-p) #'always)
                ((symbol-function 'run-at-time) #'ignore))
        (romacs-media-bar-status '((width . 640)) overlay)
        (romacs-media-bar-status '((width . 640) (duration . 3)) overlay)
        (let ((bar romacs-media-bar--current))
          (should (zerop (romacs-media-bar--until bar)))
          (romacs-media-bar-status '((pause . t) (duration . 3)) overlay)
          (should (> (romacs-media-bar--until bar) 0)))))))

;;; romacs-media-bar-inline-tests.el ends here
