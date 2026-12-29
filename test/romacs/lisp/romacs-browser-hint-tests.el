;;; romacs-browser-hint-tests.el --- Colours of a page's hint labels  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The colours the hint overlay is drawn in, read from real faces.  The
;; overlay itself is tested on CEF in romacs-browser-mode-tests.el.

;;; Code:

(require 'ert)
(require 'romacs-browser-hint)

(defconst romacs-browser-hint-tests--unset
  '(:foreground unspecified :background unspecified :inherit unspecified)
  "Attributes that leave a face without colours.")

(defconst romacs-browser-hint-tests--faces
  `((highlight ,@romacs-browser-hint-tests--unset)
    (shadow ,@romacs-browser-hint-tests--unset)
    (romacs-browser-hint :foreground unspecified :background unspecified :inherit highlight)
    (romacs-browser-hint-typed :foreground unspecified :background unspecified :inherit shadow))
  "The faces hint colours come from, as they ship, no theme colouring them.")

(defun romacs-browser-hint-tests--set (specs)
  "Set each (FACE ATTRIBUTE VALUE...) of SPECS."
  (dolist (spec specs) (apply #'set-face-attribute (car spec) nil (cdr spec))))

(defun romacs-browser-hint-tests--saved ()
  "The present attributes of the hint faces, as (FACE ATTRIBUTE VALUE...)."
  (mapcar (lambda (spec)
            (let ((face (car spec)))
              (cons face (mapcan (lambda (attribute) (list attribute (face-attribute face attribute)))
                                 (list :foreground :background :inherit)))))
          romacs-browser-hint-tests--faces))

(defun romacs-browser-hint-tests--colors (&rest specs)
  "The hint colours with SPECS set over the uncoloured faces."
  (let ((saved (romacs-browser-hint-tests--saved)))
    (unwind-protect
        (progn (romacs-browser-hint-tests--set romacs-browser-hint-tests--faces)
               (romacs-browser-hint-tests--set specs)
               (romacs-browser--hint-colors))
      (romacs-browser-hint-tests--set saved))))

(ert-deftest romacs-browser-hint-colors-read-on-any-highlight ()
  "A theme that gives `highlight' only a background gets a label in the
better of black and white, and a typed prefix, `shadow' by default, that
reads on it too."
  (pcase-dolist (`(,background ,label) '(("#51576d" "#ffffff") ("#b4eeb4" "#000000")
                                         ("#777777" "#000000") (unspecified "#000000")))
    (dolist (shadow '("#838ba7" "#7f7f7f" unspecified))
      (ert-info ((format "highlight %s, shadow %s" background shadow))
        (let* ((colors (romacs-browser-hint-tests--colors `(highlight :background ,background)
                                                          `(shadow :foreground ,shadow)))
               (bg (plist-get colors :bg)))
          (should (equal (plist-get colors :fg) label))
          (should (>= (romacs-color-contrast label bg) 4.5))
          (should (>= (romacs-color-contrast (plist-get colors :typed) bg) 4.5)))))))

(ert-deftest romacs-browser-hint-colors-keep-what-faces-choose ()
  "A label foreground, its own or from `highlight', and the typed face's
own foreground are kept as chosen, however they contrast; one the typed
face inherits is made to read."
  (let ((ground '(highlight :background "#51576d")))
    (should (equal (plist-get (romacs-browser-hint-tests--colors '(highlight :background "#51576d" :foreground "#303446")) :fg)
                   "#303446"))
    (should (equal (romacs-browser-hint-tests--colors
                    ground '(romacs-browser-hint :foreground "#111111" :background "#222222")
                    '(romacs-browser-hint-typed :foreground "#333333"))
                   '(:fg "#111111" :bg "#222222" :typed "#333333")))
    (should (equal (plist-get (romacs-browser-hint-tests--colors ground '(shadow :foreground "#f2f2f2")) :typed)
                   "#f2f2f2"))
    (let ((colors (romacs-browser-hint-tests--colors ground '(highlight :foreground "#838ba7")
                                                     '(romacs-browser-hint-typed :inherit highlight))))
      (should (equal (plist-get colors :fg) "#838ba7"))
      (should (>= (romacs-color-contrast (plist-get colors :typed) "#51576d") 4.5)))))

(provide 'romacs-browser-hint-tests)
;;; romacs-browser-hint-tests.el ends here
