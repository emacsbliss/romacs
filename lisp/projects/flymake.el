;;; flymake.el --- A universal on-the-fly syntax checker  -*- lexical-binding: t; -*-

;; Copyright (C) 2003-2026 Free Software Foundation, Inc.

;; Author: Pavel Kobyakov <pk_at_work@yahoo.com>
;; Maintainer: Spencer Baugh <sbaugh@janestreet.com>
;; Version: 1.4.7
;; Keywords: c languages tools
;; Package-Requires: ((emacs "26.1") (eldoc "1.14.0") (project "0.11.1"))

;; This is a GNU ELPA :core package.  Avoid functionality that is not
;; compatible with the version of Emacs recorded above.

;; This file is part of Romacs.

;; Romacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; Romacs is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Romacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Flymake is a minor Emacs mode performing on-the-fly syntax checks.
;;
;; Flymake collects diagnostic information for multiple sources,
;; called backends, and visually annotates the relevant portions in
;; the buffer.
;;
;; This file contains the UI for displaying and interacting with the
;; results produced by these backends, as well as entry points for
;; backends to hook on to.
;;
;; The main interactive entry point is the `flymake-mode' minor mode,
;; which periodically and automatically initiates checks as the user
;; is editing the buffer.  The variables `flymake-no-changes-timeout',
;; `flymake-start-on-flymake-mode' give finer control over the events
;; triggering a check, as does the interactive command  `flymake-start',
;; which immediately starts a check.
;;
;; Shortly after each check, a summary of collected diagnostics should
;; appear in the mode-line.  If it doesn't, there might not be a
;; suitable Flymake backend for the current buffer's major mode, in
;; which case Flymake will indicate this in the mode-line.  The
;; indicator will be `!' (exclamation mark), if all the configured
;; backends errored (or decided to disable themselves) and `?'
;; (question mark) if no backends were even configured.
;;
;; For programmers interested in writing a new Flymake backend, the
;; docstring of `flymake-diagnostic-functions', the Flymake manual, and the
;; code of existing backends are probably good starting points.
;;
;; The user wishing to customize the appearance of error types should
;; set properties on the symbols associated with each diagnostic type.
;; The standard diagnostic symbols are `:error', `:warning' and
;; `:note' (though a specific backend may define and use more).  The
;; following properties can be set:
;;
;; * `flymake-bitmap', an image displayed in the fringe according to
;; `flymake-fringe-indicator-position'.  The value actually follows
;; the syntax of `flymake-error-bitmap' (which see).  It is overridden
;; by any `before-string' overlay property.
;;
;; * `flymake-severity', a non-negative integer specifying the
;; diagnostic's severity.  The higher, the more serious.  If the
;; overlay property `priority' is not specified, `severity' is used to
;; set it and help sort overlapping overlays.
;;
;; * `flymake-overlay-control', an alist ((OVPROP . VALUE) ...) of
;; further properties used to affect the appearance of Flymake
;; annotations.  With the exception of `category' and `evaporate',
;; these properties are applied directly to the created overlay.  See
;; Info Node `(elisp)Overlay Properties'.
;;
;; * `flymake-category', a symbol whose property list is considered a
;; default for missing values of any other properties.  This is useful
;; to backend authors when creating new diagnostic types that differ
;; from an existing type by only a few properties.  The category
;; symbols `flymake-error', `flymake-warning' and `flymake-note' make
;; good candidates for values of this property.
;;
;; For instance, to omit the fringe bitmap displayed for the standard
;; `:note' type, set its `flymake-bitmap' property to nil:
;;
;;   (put :note 'flymake-bitmap nil)
;;
;; To change the face for `:note' type, add a `face' entry to its
;; `flymake-overlay-control' property.
;;
;;   (push '(face . highlight) (get :note 'flymake-overlay-control))
;;
;; If you push another alist entry in front, it overrides the previous
;; one.  So this effectively removes the face from `:note'
;; diagnostics.
;;
;;   (push '(face . nil) (get :note 'flymake-overlay-control))
;;
;; To erase customizations and go back to the original look for
;; `:note' types:
;;
;;   (cl-remf (symbol-plist :note) 'flymake-overlay-control)
;;   (cl-remf (symbol-plist :note) 'flymake-bitmap)
;;
;;; Code:

(require 'cl-lib)
(require 'thingatpt) ; end-of-thing
(require 'warnings) ; warning-numeric-level, display-warning
(require 'compile) ; for some faces
;; We need the next `require' to avoid compiler warnings and run-time
;; errors about mouse-wheel-up/down-event in builds --without-x, where
;; mwheel is not preloaded.
(require 'mwheel)
;; when-let*, if-let*, hash-table-keys, hash-table-values:
(eval-when-compile (require 'subr-x))
(require 'project)
(require 'romacs-problems-check)

(defgroup flymake nil
  "Universal on-the-fly syntax checker."
  :version "23.1"
  :link '(custom-manual "(flymake) Top")
  :group 'tools)

(add-to-list 'customize-package-emacs-version-alist
             '(Flymake ("1.3.4" . "30.1")
                       ("1.3.5" . "30.1")
                       ("1.3.6" . "30.1")
                       ("1.4.6" . "31.1")))

(defcustom flymake-error-bitmap '(flymake-double-exclamation-mark
                                  flymake-error-fringe)
  "Bitmap (a symbol) used in the fringe for indicating errors.
The value may also be a list of two elements where the second
element specifies the face for the bitmap.  For possible bitmap
symbols, see `fringe-bitmaps'.  See also `flymake-warning-bitmap'.

The option `flymake-fringe-indicator-position' controls how and where
this is used."
  :version "31.1"
  :type '(choice (symbol :tag "Bitmap")
                 (list :tag "Bitmap and face"
                       (symbol :tag "Bitmap")
                       (face :tag "Face"))))

(defcustom flymake-warning-bitmap '(exclamation-mark flymake-warning-fringe)
  "Bitmap (a symbol) used in the fringe for indicating warnings.
The value may also be a list of two elements where the second
element specifies the face for the bitmap.  For possible bitmap
symbols, see `fringe-bitmaps'.  See also `flymake-error-bitmap'.

The option `flymake-fringe-indicator-position' controls how and where
this is used."
  :version "31.1"
  :type '(choice (symbol :tag "Bitmap")
                 (list :tag "Bitmap and face"
                       (symbol :tag "Bitmap")
                       (face :tag "Face"))))

(defcustom flymake-note-bitmap '(exclamation-mark flymake-note-fringe)
  "Bitmap (a symbol) used in the fringe for indicating info notes.
The value may also be a list of two elements where the second
element specifies the face for the bitmap.  For possible bitmap
symbols, see `fringe-bitmaps'.  See also `flymake-error-bitmap'.

The option `flymake-fringe-indicator-position' controls how and where
this is used."
  :version "31.1"
  :type '(choice (symbol :tag "Bitmap")
                 (list :tag "Bitmap and face"
                       (symbol :tag "Bitmap")
                       (face :tag "Face"))))

(defcustom flymake-fringe-indicator-position 'left-fringe
  "The position to put Flymake fringe indicator.
The value can be nil (do not use indicators), `left-fringe' or `right-fringe'.
See `flymake-error-bitmap' and `flymake-warning-bitmap'."
  :version "24.3"
  :type '(choice (const left-fringe)
		 (const right-fringe)
		 (const :tag "No fringe indicators" nil)))

(defcustom flymake-indicator-type 'auto
  "Indicate which indicator type to use for display errors.

The value can be nil (don't indicate errors but just highlight them),
the symbol `fringes' (use fringes), the symbol `margins' (use margins),
or the symbol `auto' to automatically guess.

Difference between fringes and margin is that fringes support displaying
bitmaps on graphical displays and margins display text in a blank area
from current buffer that works in both graphical and text displays.
When margins are selected, Flymake may need to resize them for each
buffer.  See `flymake-autoresize-margins'.

See Info node `Fringes' and Info node `(elisp)Display Margins'."
  :version "31.1"
  :type '(choice (const :tag "Use Fringes" fringes)
                 (const :tag "Use Margins" margins)
                 (const :tag "Use fringes if possible, otherwise margins" auto)
                 (const :tag "No indicators" nil)))

(defcustom flymake-margin-indicators-string
  '((error "‼" compilation-error)
    (warning "!" compilation-warning)
    (note "!" compilation-info))
  "Strings used for margins indicators.
The value of each list may be a list of 3 elements where specifies the
error type, the string to use and its face,
or a list of 2 elements specifying only the error type and
the corresponding string.

The option `flymake-margin-indicator-position' controls how and where
this is used.

Note that the default value \"DOUBLE EXCLAMATION MARK\" for the
indicator of the \\+`error' type will be silently replaced by the
ASCII equivalent if that character is not displayable by the terminal."
  :version "30.1"
  :type '(repeat :tag "Error types lists"
                 (list :tag "String and face for error types"
                       (symbol :tag "Error type")
                       (string :tag "String")
                       (face :tag "Face"))))

(defcustom flymake-autoresize-margins t
  "If non-nil, automatically resize margin-width.

Only relevant if `flymake-indicator-type' is set to `margins' or `auto'."
  :version "30.1"
  :type 'boolean)

(defcustom flymake-margin-indicator-position 'left-margin
  "The position to put Flymake margin indicator.
The value can be nil (do not use indicators), `left-margin' or `right-margin'.
See `flymake-margin-indicators-string'."
  :version "30.1"
  :type '(choice (const left-margin)
                 (const right-margin)
                 (const :tag "No margin indicators" nil)))

(make-obsolete-variable 'flymake-start-syntax-check-on-newline
		        "can check on newline in post-self-insert-hook"
                        "27.1")

(defcustom flymake-no-changes-timeout 0.5
  "Time to wait after last change before automatically checking buffer.
If nil, never start checking buffer automatically like this."
  :type '(choice (number :tag "Timeout in seconds")
                 (const :tag "No check on timeout" nil)))

(defcustom flymake-gui-warnings-enabled t
  "Enables/disables GUI warnings."
  :type 'boolean)
(make-obsolete-variable 'flymake-gui-warnings-enabled
			"it no longer has any effect." "26.1")

(define-obsolete-variable-alias 'flymake-start-syntax-check-on-find-file
  'flymake-start-on-flymake-mode "26.1")

(defcustom flymake-start-on-flymake-mode t
  "If non-nil, start syntax check when `flymake-mode' is enabled.
Specifically, start it when the buffer is actually displayed."
  :version "26.1"
  :type 'boolean)

(defcustom flymake-start-on-save-buffer t
  "If non-nil, start syntax check when a buffer is saved.
Specifically, start it when the saved buffer is actually displayed."
  :version "27.1"
  :type 'boolean)

(defcustom flymake-log-level -1
  "Obsolete and ignored variable."
  :type 'integer)
(make-obsolete-variable 'flymake-log-level
			"it is superseded by `warning-minimum-log-level.'"
                        "26.1")

(defcustom flymake-wrap-around t
  "If non-nil, moving to errors wraps around buffer boundaries."
  :version "26.1"
  :type 'boolean)

(defcustom flymake-suppress-zero-counters :warning
  "Control appearance of zero-valued diagnostic counters in mode line.

If set to t, suppress all zero counters.  If set to a severity
symbol like `:warning' (the default) suppress zero counters less
severe than that severity, according to `warning-numeric-level'.
If set to nil, don't suppress any zero counters."
  :type 'symbol)

(define-fringe-bitmap 'flymake-double-exclamation-mark
  (vector #b00000000
          #b00000000
          #b00000000
          #b00000000
          #b01100110
          #b01100110
          #b01100110
          #b01100110
          #b01100110
          #b01100110
          #b01100110
          #b01100110
          #b00000000
          #b01100110
          #b00000000
          #b00000000
          #b00000000))

(defun flymake-switch-to-log-buffer ()
  "Go to the *Flymake log* buffer."
  (interactive)
  (switch-to-buffer "*Flymake log*"))

;;;###autoload
(defmacro flymake-log (level msg &rest args)
  "Log, at level LEVEL, the message MSG formatted with ARGS.
LEVEL is passed to `display-warning', which is used to display
the warning.  If this form is included in a file,
the generated warning contains an indication of the file that
generated it."
  (let* ((file (if (fboundp 'macroexp-file-name)
                   (macroexp-file-name)
                 (and (not load-file-name)
                      (bound-and-true-p byte-compile-current-file))))
         (sublog (if (stringp file)
                     (intern
                      (file-name-nondirectory
                       (file-name-sans-extension file))))))
    `(flymake--log-1 ,level ',sublog ,msg ,@args)))

(defun flymake-error (text &rest args)
  "Format TEXT with ARGS and signal an error for Flymake."
  (let ((msg (apply #'format-message text args)))
    (flymake-log :error "%s" msg)
    (error (concat "[Flymake] " msg))))

;;;###autoload
(defun flymake-make-diagnostic (locus
                                beg
                                end
                                type
                                info
                                &optional data
                                overlay-properties)
  "Make a Flymake diagnostic for LOCUS's region from BEG to END.
LOCUS is a buffer object or a string designating a file name.

TYPE is a diagnostic symbol (see Info Node `(Flymake)Flymake error
types')

INFO is a description of the problem detected.  It may be a string, or
list (ORIGIN CODE MESSAGE) appropriately categorizing and describing the
diagnostic.  ORIGIN may be a string or nil.  CODE maybe be a string, a
number or nil.  MESSAGE must be a string.

DATA is any object that the caller wishes to attach to the created
diagnostic for later retrieval with `flymake-diagnostic-data'.

If LOCUS is a buffer, BEG and END should be buffer positions inside it.
If LOCUS designates a file, BEG and END should be a cons (LINE . COL)
indicating a file position.  In this second case, END may be omitted in
which case the region is computed using `flymake-diag-region' if the
diagnostic is appended to an actual buffer.

OVERLAY-PROPERTIES is an alist of properties attached to the created
diagnostic, overriding the default properties and any properties listed
in the `flymake-overlay-control' property of the diagnostic's type
symbol."
  (romacs-problems-diagnostic locus beg end type info data overlay-properties))

;;;###autoload
(defun flymake-diagnostics (&optional beg end)
  "Get Flymake diagnostics in region determined by BEG and END.

If neither BEG or END is supplied, use whole accessible buffer,
otherwise if BEG is non-nil and END is nil, consider only
diagnostics at BEG."
  (romacs-problems beg end))

(defalias 'flymake-diagnostic-type #'romacs-problem-type)
(defalias 'flymake-diagnostic-backend #'romacs-problem-source)
(defalias 'flymake-diagnostic-origin #'romacs-problem-origin)
(defalias 'flymake-diagnostic-code #'romacs-problem-code)
(defalias 'flymake-diagnostic-message #'romacs-problem-message)
(defalias 'flymake-diagnostic-data #'romacs-problem-data)
(defalias 'flymake-diagnostic-beg #'romacs-problem-beg)
(defalias 'flymake-diagnostic-end #'romacs-problem-end)
(defalias 'flymake-diagnostic-buffer #'romacs-problem-locus)
(defalias 'flymake-diagnostic-text #'romacs-problems-diagnostic-text)

(defcustom flymake-diagnostic-format-alist
  '((:help-echo . (origin code oneliner))
    (:inline-eol . (oneliner code))
    (:inline-short . (oneliner))
    (:inline-fancy . (oneliner code))
    (:eldoc . (origin code message))
    (:eldoc-echo . (origin code oneliner))
    (t . (origin code oneliner)))
  "Specify which parts of diagnostics to use when formatting them.

Value is an alist where each element looks like (DESTINATION . PARTS).
DESTINATION is a symbol designating an outlet.  One of:

- `:help-echo', for the native Flymake echoing of diagnostics in the
   echo area as used by `flymake-goto-next-error' and
   `flymake-goto-prev-error';
- `:inline-eol', `:inline-short' or `:inline-fancy', for use
   `flymake-inline-diagnostics' in non-nil, meaning  the diagnostic text is
   presented in the the buffer itself.  See `flymake-inline-diagnostics'
   for the meaning of `eol', `short' and `fancy'.
- `:eldoc', for use with Flymake's ElDoc backend;
- `:eldoc-echo', like `:eldoc' but specifically when Eldoc has little
   space to spare in the echo area.
- t for all other destinations.

PARTS says which parts of the diagnostic to include.  It is a list of
symbols where the following values are meaningful:

- `origin': include diagnostic origin if it exists;
- `code': include diagnostics code if it exists;
- `message': include the full diagnostic's message text;
- `oneliner': include truncated diagnostic text;"
  :package-version '(Flymake . "1.4.0")
  :type '(alist :key-type (choice (const :help-echo)
                                  (const :inline-eol)
                                  (const :inline-short)
                                  (const :inline-fancy)
                                  (const :eldoc)
                                  (const :eldoc-echo)
                                  (const t))
                :value-type (set (const origin)
                                 (const code)
                                 (const message)
                                 (const oneliner))))

(defun flymake--format-diagnostic (diag destination face-prop)
  (when (eq destination :eol) (setq destination :inline-eol)) ;; backward compat
  (let ((txt (romacs-problems-diagnostic-text
              diag (alist-get destination flymake-diagnostic-format-alist
                              (alist-get t flymake-diagnostic-format-alist
                                         '(origin code message))))))
    (if face-prop
        (propertize txt 'face
                    (romacs-problems--type-property
                     (romacs-problem-type diag) face-prop
                     'flymake-error))
      txt)))

(defun flymake-diagnostic-oneliner (diag &optional nopaintp)
  "Get truncated one-line text string for diagnostic DIAG.
This is useful for displaying the DIAG's text to the user in
confined spaces, such as the echo are.  Unless NOPAINTP is t,
propertize returned text with the `echo-face' property of DIAG's
type."
  (let* ((txt (flymake-diagnostic-text diag '(origin code oneliner))))
    (if nopaintp txt
      (propertize txt 'face
                  (romacs-problems--type-property
                   (flymake-diagnostic-type diag) 'echo-face 'flymake-error)))))
(make-obsolete 'flymake-diagnostic-oneliner
               "use `flymake-diagnostic-text' instead."
               "Flymake package version 1.4.0")

(cl-defun flymake--really-all-overlays ()
  "Get flymake-related overlays.
If BEG is non-nil and END is nil, consider only `overlays-at'
BEG.  Otherwise consider `overlays-in' the region comprised by BEG
and END, defaulting to the whole buffer.  Remove all that do not
verify FILTER, a function, and sort them by COMPARE (using KEY)."
  (save-restriction
    (widen)
    (cl-remove-if-not (lambda (o) (overlay-get o 'flymake-overlay))
                      (overlays-in (point-min) (point-max)))))

(defface flymake-error
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "Red1"))
    (t
     :inherit error))
  "Face used for marking error regions."
  :version "24.4")

(defface flymake-warning
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "DarkOrange"))
    (t
     :inherit warning))
  "Face used for marking warning regions."
  :version "24.4")

(defface flymake-note
  '((((supports :underline (:style wave)))
     :underline (:style wave :color "deep sky blue"))
    (t
     :inherit warning))
  "Face used for marking note regions."
  :version "26.1")

(defface flymake-error-echo
  '((t :inherit compilation-error))
  "Face used for showing summarized descriptions of errors."
  :package-version '(Flymake . "1.3.4"))

(defface flymake-warning-echo
  '((t :inherit compilation-warning))
  "Face used for showing summarized descriptions of warnings."
  :package-version '(Flymake . "1.3.4"))

(defface flymake-note-echo
  '((t :inherit compilation-info))
  "Face used for showing summarized descriptions of notes."
  :package-version '(Flymake . "1.3.4"))

(defface flymake-inline-annotation-face
  '((t :height 0.85))
  "Face used for inline diagnostics text.
See variable `flymake-inline-diagnostics'."
  :package-version '(Flymake . "1.4.5"))

(defface flymake-error-inline
  '((t :inherit (flymake-inline-annotation-face compilation-error)))
  "Face for error annotations in the buffer."
  :package-version '(Flymake . "1.4.5"))

(defface flymake-warning-inline
  '((t :inherit (flymake-inline-annotation-face compilation-warning)))
  "Face for warning annotations in the buffer."
  :package-version '(Flymake . "1.4.5"))

(defface flymake-note-inline
  '((t :inherit (flymake-inline-annotation-face compilation-info)))
  "Face for note annotations in the buffer."
  :package-version '(Flymake . "1.4.5"))

(defface flymake-eol-information-face
  '((t :inherit (flymake-inline-annotation-face)
       :box nil
       :slant italic))
  "Face used for information about end-of-line diagnostics."
  :package-version '(Flymake . "1.3.6"))

(defface flymake-error-fringe '((t :inherit compilation-error))
  "Face used by default in the `flymake-error-bitmap'."
  :version "31.1"
  :package-version '(Flymake . "1.4.4"))

(defface flymake-warning-fringe '((t :inherit compilation-warning))
  "Face used by default in the `flymake-warning-bitmap'."
  :version "31.1"
  :package-version '(Flymake . "1.4.4"))

(defface flymake-note-fringe '((t :inherit compilation-info))
  "Face used by default in the `flymake-note-bitmap'."
  :version "31.1"
  :package-version '(Flymake . "1.4.4"))

(define-obsolete-variable-alias 'flymake-show-diagnostics-at-end-of-line
  'flymake-inline-diagnostics "32.1")

(defcustom flymake-inline-diagnostics nil
  "How Flymake styles diagnostic text in the buffer itself.

The following values designating styles are possible:

- `nil': no diagnostic info is added in the buffer;
- `eol': diagnostic information is shown at the end of line;
- `short': like `eol' but only the most severe diagnostic is considered;
- `fancy': layout diagnostic information below the affected line with
  Unicode graphics.
- An alist ((WHERE . HOW) ...) where WHERE is `current', `current-line'
  or t.  `current' selects the style for diagnostics that point is on;
  `current-line' selects the style used for diagnostic on the same line
  as point; and t selects the style used for every other diagnostic.  If
  both `current' and `current-line' are given, `current' takes
  precedence.  HOW is one of the symbols above.

Regardless of styles, see variable `flymake-diagnostic-format-alist' for
exactly which elements of information are included for each possibility."
  :type
  '(choice
    (const :tag "No inline diagnostics" nil)
    (const :tag "All diagnostics inlined at end of line" eol)
    (const :tag "Most severe diagnostic inlined at end of line" short)
    (const :tag "All diagnostics laid out with Unicode graphics" fancy)
    (alist
     :tag "Different inlining styles depending on situation"
     :key-type (choice (const :tag "Diagnostics near point" current)
                       (const :tag "Diagnostics on current line" current-line)
                       (const :tag "Every other diagnostic" t))
     :value-type (choice (const :tag "No inline diagnostics" nil)
                         (const :tag "All diagnostics" eol)
                         (const :tag "Only the most severe" short)
                         (const :tag "Fancy Unicode graphics" fancy))))
  :package-version '(Flymake . "1.4.5"))

(define-obsolete-face-alias 'flymake-warnline 'flymake-warning "26.1")
(define-obsolete-face-alias 'flymake-errline 'flymake-error "26.1")
(define-obsolete-face-alias 'flymake-end-of-line-diagnostics-face
  'flymake-inline-annotation-face "32.1")
(define-obsolete-face-alias 'flymake-error-echo-at-eol
  'flymake-error-inline "32.1")
(define-obsolete-face-alias 'flymake-warning-echo-at-eol
  'flymake-warning-inline "32.1")
(define-obsolete-face-alias 'flymake-note-echo-at-eol
  'flymake-note-inline "32.1")

;;;###autoload
(defun flymake-diag-region (buffer line &optional col)
  "Compute BUFFER's region (BEG . END) corresponding to LINE and COL.
If COL is nil, return a region just for LINE.  Return nil if the
region is invalid.  This function saves match data."
  (condition-case-unless-debug _err
      (romacs-problems-region buffer line col)
    (error (flymake-log :warning "Invalid region line=%s col=%s" line col)
           nil)))

(put :error 'flymake-category 'flymake-error)
(put :warning 'flymake-category 'flymake-warning)
(put :note 'flymake-category 'flymake-note)

(put 'flymake-error 'face 'flymake-error)
(put 'flymake-error 'flymake-bitmap 'flymake-error-bitmap)
(put 'flymake-error 'flymake-margin-string (alist-get 'error flymake-margin-indicators-string))
(put 'flymake-error 'severity (warning-numeric-level :error))
(put 'flymake-error 'mode-line-face 'flymake-error-echo)
(put 'flymake-error 'echo-face 'flymake-error-echo)
(put 'flymake-error 'eol-face 'flymake-error-echo-at-eol)
(put 'flymake-error 'flymake-type-name "error")

(put 'flymake-warning 'face 'flymake-warning)
(put 'flymake-warning 'flymake-bitmap 'flymake-warning-bitmap)
(put 'flymake-warning 'flymake-margin-string (alist-get 'warning flymake-margin-indicators-string))
(put 'flymake-warning 'severity (warning-numeric-level :warning))
(put 'flymake-warning 'mode-line-face 'flymake-warning-echo)
(put 'flymake-warning 'echo-face 'flymake-warning-echo)
(put 'flymake-warning 'eol-face 'flymake-warning-echo-at-eol)
(put 'flymake-warning 'flymake-type-name "warning")

(put 'flymake-note 'face 'flymake-note)
(put 'flymake-note 'flymake-bitmap 'flymake-note-bitmap)
(put 'flymake-note 'flymake-margin-string (alist-get 'note flymake-margin-indicators-string))
(put 'flymake-note 'severity (warning-numeric-level :debug))
(put 'flymake-note 'mode-line-face 'flymake-note-echo)
(put 'flymake-note 'echo-face 'flymake-note-echo)
(put 'flymake-note 'eol-face 'flymake-note-echo-at-eol)
(put 'flymake-note 'flymake-type-name "note")

(defun flymake--help-echo (window _overlay position)
  "What the diagnostics at POSITION in WINDOW say, for the mouse."
  (with-selected-window window
    (mapconcat (lambda (diag) (flymake--format-diagnostic diag :help-echo 'echo-face))
               (romacs-problems position)
               "\n")))

(defun flymake--indicator (type)
  "The string that shows TYPE's indicator in the fringe or the margin."
  (propertize
   "!" 'display
   (if (eq flymake-indicator-type 'auto)
       `((when (flymake--suitably-fringed-p) . ,(flymake--bs-display type 'fringes))
         (when (not (flymake--suitably-fringed-p)) . ,(flymake--bs-display type 'margins)))
     (flymake--bs-display type flymake-indicator-type))))

(defun flymake--overlay-properties (type own)
  "The overlay properties of a diagnostic of TYPE with its OWN, an alist.
Of two values for one property the last holds, as when each is put."
  (let* ((given (append (reverse own)
                        ;; Of these the first of two holds.
                        (reverse (romacs-problems--type-property type 'flymake-overlay-control))
                        (alist-get type flymake-diagnostic-types-alist)))
         (default (lambda (property value)
                    (unless (assq property given)
                      (list (cons property (romacs-problems--type-property type property value))))))
         (severity (or (cdr (assq 'severity (reverse given)))
                       (romacs-problems--type-property type 'severity (warning-numeric-level :error)))))
    (append `((category . ,(romacs-problems--type-property type 'flymake-category)))
            given
            (funcall default 'face 'flymake-error)
            (unless (assq 'before-string given)
              (list (cons 'before-string
                          (romacs-problems--type-property type 'before-string (flymake--indicator type)))))
            (funcall default 'help-echo #'flymake--help-echo)
            (funcall default 'severity (warning-numeric-level :error))
            ;; (PRIMARY . SECONDARY), not to clash with the `region' face (bug#34022).
            (funcall default 'priority (cons nil (+ 40 severity)))
            '((flymake-overlay . t)))))

(defun romacs-problems--settle-looks (diags)
  "Give each of DIAGS its level and overlay properties, from its type now."
  (let ((looks (make-hash-table :test #'equal)))
    (dolist (diag diags)
      (let* ((type (or (romacs-problem-type diag) :error))
             (own (romacs-problem-overlay-properties diag))
             (look (with-memoization (gethash (if own (cons type own) type) looks)
                     (cons (romacs-problems--level type) (flymake--overlay-properties type own)))))
        (setf (romacs-problem-level diag) (car look)
              (romacs-problem-properties diag) (cdr look))))))

(defvar-local flymake--eol-current-overlay nil
  "Eol overlay, if any, currently styled for the diagnostic at point.")

(defvar-local flymake--annotations nil
  "The overlays that show diagnostics after this buffer's lines.")

(defvar-local flymake--mode-line-counter-cache nil
  "A cache used in `flymake-mode-line-counters'.")

(defun flymake--prepare-display ()
  "Prepare margins for diagnostics in the displaying window."
  (when-let* (((and (eq flymake-indicator-type 'auto) flymake-autoresize-margins))
              (window (romacs-problems--window))
              ((not (flymake--suitably-fringed-p window))))
    (flymake--resize-margins)))

(defun flymake--refresh-display (changed)
  "Refresh listings and lines whose text moved without changing marks.
Buffers in CHANGED already refreshed their lines on the mark change."
  (when (and flymake-mode (not (memq (current-buffer) changed)))
    (flymake--annotate-lines))
  (romacs-problems--refresh-lists (current-buffer) changed))

(defun flymake--problems-changed ()
  "Count and annotate this buffer's diagnostics anew."
  (setq flymake--mode-line-counter-cache nil)
  (when flymake-mode (flymake--annotate-lines)))
(add-hook 'romacs-problems-before-check-hook #'flymake--prepare-display)
(add-hook 'romacs-problems-prepare-functions #'romacs-problems--settle-looks)
(add-hook 'romacs-problems-reported-functions #'flymake--refresh-display)
(add-hook 'romacs-problems-changed-hook #'flymake--problems-changed)

(defalias 'flymake-start #'romacs-problems-start)
(defalias 'flymake-make-report-fn #'romacs-problems-make-report-fn)

(defun flymake-is-running ()
  "Tell if Flymake has running backends in this buffer."
  (romacs-problems-running))

(defalias 'flymake-running-backends #'romacs-problems-running)
(defalias 'flymake-disabled-backends #'romacs-problems-disabled)
(defalias 'flymake-reporting-backends #'romacs-problems-reporting)

(defun flymake--check-clone ()
  "Have this buffer, a clone, ask for checks apart from the one it is of.
The timer it has is that one's.  What was marked stays until a check."
  (setq flymake-timer nil flymake--annotations nil flymake--eol-current-overlay nil)
  (romacs-problems--await-change))

(defvar flymake-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map
                `[,flymake-fringe-indicator-position mouse-1]
                #'flymake-show-buffer-diagnostics)
    map)
  "Keymap for `flymake-mode'")

;;;###autoload
(define-minor-mode flymake-mode
  "Toggle Flymake mode on or off.

Flymake is a minor mode for on-the-fly syntax checking.
Flymake collects diagnostic information from multiple sources,
called backends, and visually annotates the buffer with the
results.

Flymake performs these checks while the user is editing.
The customization variables `flymake-start-on-flymake-mode',
`flymake-no-changes-timeout' determine the exact circumstances
whereupon Flymake decides to initiate a check of the buffer.

The commands `romacs-problems-goto-next-error' and
`romacs-problems-goto-prev-error' can be used to navigate among Flymake
diagnostics annotated in the buffer.

By default, `flymake-mode' doesn't override the \\[next-error] command, but
if you're using Flymake a lot (and don't use the regular compilation
mechanisms that often), it can be useful to put something like
the following in your init file:

  (setq next-error-function \\='romacs-problems-goto-next-error)

The visual appearance of each type of diagnostic can be changed
by setting properties `flymake-overlay-control', `flymake-bitmap'
and `flymake-severity' on the symbols of diagnostic types (like
`:error', `:warning' and `:note').

Activation or deactivation of backends used by Flymake in each
buffer happens via the special hook
`flymake-diagnostic-functions'.

Some backends may take longer than others to respond or complete,
and some may decide to disable themselves if they are not
suitable for the current buffer.  The commands
`flymake-running-backends', `flymake-disabled-backends' and
`flymake-reporting-backends' summarize the situation, as does the
special *Flymake log* buffer."  :group 'flymake :lighter
  flymake-mode-line-format :keymap flymake-mode-map
  (cond
   ;; Turning the mode ON.
   (flymake-mode
    (romacs-problems--await-change)
    (add-hook 'after-save-hook 'flymake-after-save-hook nil t)
    (add-hook 'kill-buffer-hook 'flymake-kill-buffer-hook nil t)
    ;; A new major mode, as after a revert, forgets the marks but leaves them.
    (add-hook 'change-major-mode-hook 'flymake-kill-buffer-hook nil t)
    (add-hook 'clone-indirect-buffer-hook 'flymake--check-clone nil t)
    (add-hook 'clone-buffer-hook 'flymake--check-clone nil t)
    ;; What is wrong at point matters more than the signature there.
    (add-hook 'eldoc-documentation-functions 'flymake-eldoc-function -50 t)

    ;; Maybe auto-resize margins
    (when (and (eq flymake-indicator-type 'margins) flymake-autoresize-margins)
      (flymake--resize-margins))

    (romacs-problems-show)
    (when flymake-start-on-flymake-mode (flymake-start t)))

   ;; Turning the mode OFF.
   (t
    (remove-hook 'after-change-functions 'flymake-after-change-function t)
    (remove-hook 'after-save-hook 'flymake-after-save-hook t)
    (remove-hook 'kill-buffer-hook 'flymake-kill-buffer-hook t)
    (remove-hook 'change-major-mode-hook 'flymake-kill-buffer-hook t)
    (remove-hook 'clone-indirect-buffer-hook 'flymake--check-clone t)
    (remove-hook 'clone-buffer-hook 'flymake--check-clone t)
    ;;+(remove-hook 'find-file-hook (function flymake-find-file-hook) t)
    (remove-hook 'eldoc-documentation-functions 'flymake-eldoc-function t)

    ;; return any resized margin to original size
    (flymake--restore-margins)

    (when flymake-timer
      (cancel-timer flymake-timer)
      (setq flymake-timer nil))
    (romacs-problems-hide)
    (flymake--follow-annotations nil)
    (mapc #'delete-overlay (flymake--really-all-overlays))))
   ;; turning Flymake on or off has consequences for listings
   (romacs-problems--refresh-lists (current-buffer)))

;;;###autoload
(defun flymake-mode-on ()
  "Turn Flymake mode on."
  (flymake-mode 1))

;;;###autoload
(defun flymake-mode-off ()
  "Turn Flymake mode off."
  (flymake-mode -1))

(make-obsolete 'flymake-mode-on 'flymake-mode "26.1")
(make-obsolete 'flymake-mode-off 'flymake-mode "26.1")

(defun flymake-kill-buffer-hook ()
  ;; Explicitly set flymake off, because that does a lot of useful
  ;; cleanup.
  (flymake-mode -1))

(defun flymake-find-file-hook ()
  (unless (or flymake-mode
              (null flymake-diagnostic-functions))
    (flymake-mode)
    (flymake-log :warning "Turned on in `flymake-find-file-hook'")))

(defun flymake--eldoc-texts (diags destination)
  "What DIAGS say at DESTINATION, a line each, after a glyph of its severity."
  (mapconcat
   (lambda (diag)
     (let* ((name (pcase (romacs-problems--severity (romacs-problem-type diag))
                    ((pred (<= (romacs-problems--severity :error))) 'error)
                    ((pred (<= (romacs-problems--severity :warning))) 'warning)
                    (_ 'note)))
            (face (romacs-problems--type-property (romacs-problem-type diag) 'echo-face 'flymake-error-echo))
            (glyph (and (fboundp 'romacs-icon) (romacs-icon name face))))
       (propertize (concat glyph (and glyph " ") (string-trim-left (flymake--format-diagnostic diag destination nil)))
                   'wrap-prefix (and glyph (make-string (1+ (string-width glyph)) ?\s)))))
   diags "\n"))

(defun flymake-eldoc-function (report-doc &rest _)
  "Document diagnostics at point.
Intended for `eldoc-documentation-functions' (which see)."
  (when-let* ((diags (romacs-problems (point))))
    (funcall report-doc
             (flymake--eldoc-texts diags :eldoc)
             :echo (flymake--eldoc-texts diags :eldoc-echo))))

(defvaralias 'flymake-list-only-diagnostics 'romacs-problems-list-only)
(require 'romacs-problems-list)

(defalias 'flymake-goto-next-error #'romacs-problems-goto-next-error)
(defalias 'flymake-goto-prev-error #'romacs-problems-goto-prev-error)
(defalias 'flymake-show-diagnostic #'romacs-problems-show-diagnostic)
(defalias 'flymake-goto-diagnostic #'romacs-problems-goto-diagnostic)
(defalias 'flymake-show-buffer-diagnostics #'romacs-problems-show-buffer-diagnostics)
(defalias 'flymake-show-project-diagnostics #'romacs-problems-show-project-diagnostics)
(define-obsolete-function-alias 'flymake-show-diagnostics-buffer
  'flymake-show-buffer-diagnostics "1.2.1")


;;; Mode-line and menu
;;;
(easy-menu-define flymake-menu flymake-mode-map "Flymake menu."
  '("Flymake"
    [ "Go to next problem"      flymake-goto-next-error t ]
    [ "Go to previous problem"  flymake-goto-prev-error t ]
    [ "Check now"               flymake-start t ]
    [ "List all problems"       flymake-show-buffer-diagnostics t ]
    "--"
    [ "Go to log buffer"        flymake-switch-to-log-buffer t ]
    [ "Turn off Flymake"        flymake-mode t ]))

(defcustom flymake-mode-line-format
  '(" " flymake-mode-line-title flymake-mode-line-exception
    flymake-mode-line-counters)
  "Mode line construct for customizing Flymake information."
  :type '(repeat (choice string symbol)))

(defcustom flymake-mode-line-counter-format
  '("["
    flymake-mode-line-error-counter
    flymake-mode-line-warning-counter
    flymake-mode-line-note-counter "]")
  "Mode-line construct for formatting Flymake diagnostic counters.
This is a suitable place for placing the `flymake-mode-line-error-counter',
`flymake-mode-line-warning-counter' and `flymake-mode-line-note-counter'
constructs.
Separating each of these with space is not necessary."
  :type '(repeat (choice string symbol)))

(defcustom flymake-mode-line-lighter "Flymake"
  "The string to use in the Flymake mode line."
  :type 'string
  :version "29.1")

(defvar flymake-mode-line-title '(:eval (flymake--mode-line-title))
  "Mode-line construct to show Flymake's mode name and menu.")

(defvar flymake-mode-line-exception '(:eval (flymake--mode-line-exception))
  "Mode-line construct to report on exceptional Flymake status.")

(defvar flymake-mode-line-counters '(:eval (flymake--mode-line-counters))
  "Mode-line construct for counting Flymake diagnostics.
The counters are only placed if some Flymake backend initialized
correctly.")

(defvar flymake-mode-line-error-counter
  `(:eval (flymake--mode-line-counter :error)))
(defvar flymake-mode-line-warning-counter
  `(:eval (flymake--mode-line-counter :warning)))
(defvar flymake-mode-line-note-counter
  `(:eval (flymake--mode-line-counter :note)))

(put 'flymake-mode-line-format 'risky-local-variable t)
(put 'flymake-mode-line-title 'risky-local-variable t)
(put 'flymake-mode-line-exception 'risky-local-variable t)
(put 'flymake-mode-line-counters 'risky-local-variable t)
(put 'flymake-mode-line-error-counter 'risky-local-variable t)
(put 'flymake-mode-line-warning-counter 'risky-local-variable t)
(put 'flymake-mode-line-note-counter 'risky-local-variable t)

(defun flymake--mode-line-title ()
  `(:propertize
    ,flymake-mode-line-lighter
    mouse-face mode-line-highlight
    help-echo
    ,(lambda (w &rest _)
       (with-current-buffer (window-buffer w)
         (concat
          (when-let* ((runs (romacs-problems--runs)))
            (concat
             (format "%s known backends\n"  (hash-table-count runs))
             (format "%s running\n" (length (flymake-running-backends)))
             (format "%s disabled\n" (length (flymake-disabled-backends)))))
          "mouse-1: Display minor mode menu\n"
          "mouse-2: Show help for minor mode")))
    keymap
    ,(let ((map (make-sparse-keymap)))
       (define-key map [mode-line down-mouse-1]
         flymake-menu)
       (define-key map [mode-line down-mouse-3]
         flymake-menu)
       (define-key map [mode-line mouse-2]
         (lambda ()
           (interactive)
           (describe-function 'flymake-mode)))
       map)))

(defun flymake--mode-line-exception ()
  "Helper for `flymake-mode-line-exception'."
  (pcase-let* ((runs (romacs-problems--runs)) (running) (reported)
               (`(,ind ,face ,explain)
                (cond ((or (null runs) (zerop (hash-table-count runs)))
                       '("?" nil "No known backends"))
                      ((cl-set-difference
                        (setq running (flymake-running-backends))
                        (setq reported (flymake-reporting-backends)))
                       `("Wait" compilation-mode-line-run
                         ,(format "Waiting for %s running backend(s)"
                                  (length (cl-set-difference running reported)))))
                      ((and (flymake-disabled-backends) (null running))
                       '("!" compilation-mode-line-run
                         "All backends disabled"))
                      (t
                       '(nil nil nil)))))
    (when ind
      `(":"
        (:propertize ,ind face ,face
                     help-echo ,explain
                     keymap ,(let ((map (make-sparse-keymap)))
                               (define-key map [mode-line mouse-1]
                                 'flymake-switch-to-log-buffer)
                               map))))))

(defun flymake--mode-line-counters ()
  (when (flymake-running-backends) flymake-mode-line-counter-format))

(defun flymake--mode-line-counter-scroll-prev (event)
  (interactive "e")
  (let* ((event-start (event-start event))
         (posn-string (posn-string event-start))
         (type (get-text-property
                (cdr posn-string) 'flymake--diagnostic-type (car posn-string))))
    (with-selected-window (posn-window event-start)
      (flymake-goto-prev-error 1 (list type) t))))

(defun flymake--mode-line-counter-scroll-next (event)
  (interactive "e")
  (let* ((event-start (event-start event))
         (posn-string (posn-string event-start))
         (type (get-text-property
                (cdr posn-string) 'flymake--diagnostic-type (car posn-string))))
    (with-selected-window (posn-window event-start)
      (flymake-goto-next-error 1 (list type) t))))

(defvar flymake--mode-line-counter-map
  (let ((map (make-sparse-keymap)))
    ;; BEWARE: `mouse-wheel-UP-event' corresponds to `wheel-DOWN' events
    ;; and vice versa!!
    (with-no-warnings
      (define-key map (vector 'mode-line mouse-wheel-down-event)
                  #'flymake--mode-line-counter-scroll-prev)
      (define-key map [mode-line wheel-down]
                  #'flymake--mode-line-counter-scroll-next)
      (define-key map (vector 'mode-line mouse-wheel-up-event)
                  #'flymake--mode-line-counter-scroll-next)
      (define-key map [mode-line wheel-up]
                  #'flymake--mode-line-counter-scroll-prev))
    (define-key map [mode-line mouse-1]
                  #'flymake-show-buffer-diagnostics)
    map))

(defun flymake--mode-line-counter-1 (type)
  "Helper for `flymake--mode-line-counter'."
  (let ((count 0)
        (face (romacs-problems--type-property type
                                             'mode-line-face
                                             'compilation-error)))
    (dolist (d (flymake-diagnostics))
      (when (= (romacs-problems--severity type)
               (romacs-problems--severity (flymake-diagnostic-type d)))
        (cl-incf count)))
    (when (or (cl-plusp count)
              (cond ((eq flymake-suppress-zero-counters t)
                     nil)
                    (flymake-suppress-zero-counters
                     (>= (romacs-problems--severity type)
                         (warning-numeric-level
                          flymake-suppress-zero-counters)))
                    (t t)))
      `(,(if (eq type :error) "" '(:propertize " "))
        (:propertize
         ,(format "%d" count)
         face ,face
         mouse-face mode-line-highlight
         help-echo ,(format "Number of %s; scroll mouse to view."
                            (cond
                             ((eq type :error) "errors")
                             ((eq type :warning) "warnings")
                             ((eq type :note) "notes")
                             (t (format "%s diagnostics" type))))
         flymake--diagnostic-type ,type
         keymap ,flymake--mode-line-counter-map)))))

(defun flymake--mode-line-counter (type)
  "Compute number of diagnostics in buffer with TYPE's severity.
TYPE is usually keyword `:error', `:warning' or `:note'."
  (let ((probe (alist-get type flymake--mode-line-counter-cache 'none)))
    (if (eq probe 'none)
        (setf (alist-get type flymake--mode-line-counter-cache)
            (flymake--mode-line-counter-1 type))
      probe)))


;;; Eol overlay helpers
;;;
(cl-defun flymake--update-current-eol-overlay
    (&aux style-entry (fid flymake-inline-diagnostics)
          (old-o flymake--eol-current-overlay))
  "Maybe paint nearby eol diagnostics with special `current-*' styles."
  (when (and (consp fid)
             (setq style-entry (or (assoc 'current fid)
                                   (assoc 'current-line fid)))
             ;; JT@2026-08-09: Don't consider current/current-line
             ;; entries if a region is active or a flymake hasn't
             ;; finished.  FIXME: An active in-buffer completion session
             ;; should probably also have the same inhibiting effect,
             ;; but at time of writing there is no easy way to answer
             ;; that question.
             (not (region-active-p))
             (not flymake-timer))
    (cl-loop
     for style = (cdr style-entry)
     for o in (overlays-at (line-end-position))
     for src-ovs = (overlay-get o 'flymake-eol-source-overlays)
     when (and src-ovs
               (or (eq (car style-entry) 'current-line)
                   (cl-some (lambda (o) (<= (overlay-start o) (point)
                                            (overlay-end o)))
                            src-ovs)))
     do
     (unless (eq o old-o)
       (when (and old-o (overlay-buffer old-o))
         (overlay-put old-o 'display (flymake--eol-overlay-summary old-o)))
       (overlay-put o 'display (flymake--eol-overlay-summary o style))
       (setq flymake--eol-current-overlay o))
     (cl-return-from flymake--update-current-eol-overlay))
    (when old-o
      (overlay-put old-o 'display (flymake--eol-overlay-summary old-o))
      (setq flymake--eol-current-overlay nil))))

(defun flymake--annotate-lines ()
  "Show this buffer's diagnostics after their lines anew.
`flymake-inline-diagnostics' says whether and how."
  (mapc #'delete-overlay flymake--annotations)
  (setq flymake--annotations nil flymake--eol-current-overlay nil)
  (flymake--follow-annotations flymake-inline-diagnostics)
  (when flymake-inline-diagnostics
    (save-restriction
      (widen)
      (let ((lines (make-hash-table)))
        (dolist (diag (flymake-diagnostics))
          (let ((mark (romacs-problem-overlay diag)))
            (push mark (gethash (save-excursion (goto-char (overlay-start mark)) (line-end-position)) lines))))
        (maphash #'flymake--annotate-line lines))
      (flymake--update-current-eol-overlay))))

(defun flymake--annotate-line (end marks)
  "Show what MARKS, those of the line that ends at END, say after it."
  (let ((annotation (make-overlay end (min (1+ end) (point-max)) nil t nil)))
    (overlay-put annotation 'flymake-overlay t)
    (overlay-put annotation 'flymake--eol-overlay t)
    (overlay-put annotation 'flymake-eol-source-overlays marks)
    (overlay-put annotation 'evaporate (< end (point-max)))
    (overlay-put annotation 'display (flymake--eol-overlay-summary annotation))
    (push annotation flymake--annotations)))

(defun flymake--follow-annotations (follow)
  "Keep annotations by their lines and point as either moves, if FOLLOW."
  (let ((set (if follow #'add-hook #'remove-hook)))
    (apply set 'after-change-functions 'flymake--keep-annotations (if follow '(nil t) '(t)))
    (apply set 'post-command-hook 'flymake--update-current-eol-overlay (if follow '(nil t) '(t)))))

(defun flymake--keep-annotations (start stop length)
  "Keep annotations after their lines when a line is broken in two.
START, STOP and LENGTH are as in `after-change-functions'."
  (when (zerop length)
    (save-excursion
      (goto-char start)
      (when-let* ((probe (search-forward "\n" stop t))
                  (annotations (cl-remove-if-not
                                (lambda (overlay)
                                  (let ((first (cl-loop for mark in (overlay-get overlay 'flymake-eol-source-overlays)
                                                        minimizing (overlay-start mark))))
                                    (and first (< first (1- probe)))))
                                (overlays-at (line-end-position)))))
        (goto-char start)
        (let ((end (line-end-position)))
          (dolist (overlay annotations) (move-overlay overlay end (1+ end))))))))

(defun flymake--eol-default-style ()
  (cond ((not (consp flymake-inline-diagnostics))
         flymake-inline-diagnostics)
        (t
         (alist-get t flymake-inline-diagnostics))))

(cl-defun flymake--eol-overlay-summary
    (eol-ov &optional (style (flymake--eol-default-style)))
  "Helper function for `flymake--update-eol-overlays-1'."
  (cl-labels ((summarize (d)
                (flymake--format-diagnostic
                 d
                 (cl-case style
                   (short :inline-short)
                   (eol   :inline-eol)
                   (fancy :inline-fancy)
                   (default :inline-eol))
                 'eol-face)))
    (let* ((src-ovs (overlay-get eol-ov 'flymake-eol-source-overlays))
           (diags
            (cl-sort
             (mapcar (lambda (o) (overlay-get o 'flymake-diagnostic)) src-ovs)
             #'>
             :key (lambda (d) (romacs-problems--severity (flymake-diagnostic-type d)))))
           (summary
            (and diags
                 (cl-case style
                   (short
                    (concat
                     (summarize (car diags))
                     (and (cdr diags)
                          (concat
                           " "
                           (propertize (format "(%s more)"
                                               (1- (length diags)))
                                       'face 'flymake-eol-information-face)))))
                   (fancy
                    (flymake--eol-draw-fancy diags #'summarize))
                   (eol
                    (mapconcat #'summarize diags " "))))))
      (when summary
        (setq summary (concat "  " summary "\n"))
        (put-text-property 0 1 'cursor t summary)
        summary))))

(defun flymake--eol-draw-fancy-1 (text boxdraw-face line-beg-col
                                       height-to-clear
                                       text-beg-col
                                       text-end-col)
  (cl-flet ((move (cl)
              (let* ((lep (line-end-position))
                     (target (+ (point) cl))
                     (diff (- target lep)))
                (cond ((> diff 0)
                       (goto-char lep)
                       (insert (make-string diff ? )))
                      (t
                       (goto-char target)))))
            (onward ()
              (let ((rem (forward-line 1)))
                (unless (and (not (eobp)) (zerop rem))
                  (goto-char (point-max))
                  (insert "\n")))))
    (goto-char (point-min))
    (cl-loop
     with fork = (propertize "├" 'face boxdraw-face)
     with pipe = (propertize "│" 'face boxdraw-face)
     with inhibit-field-text-motion = t
     for i from 0
     repeat height-to-clear
     do (move line-beg-col)
     (let ((c (char-before)))
       (delete-char -1)
       (insert
        (propertize
         (cond ;; ((zerop i) "┬")
          ((memq c '(?╰ ?├)) fork)
          (t         pipe))
         'face boxdraw-face)))
     (onward))
    (move line-beg-col)
    (delete-char -1)
    (insert (propertize "╰" 'face boxdraw-face))
    (insert (propertize (make-string (- text-beg-col line-beg-col 1)
                                     ?─)
                        'face boxdraw-face))
    (insert " ")
    (let ((rect (with-temp-buffer
                  (insert text)
                  (let ((fill-column (- text-end-col text-beg-col)))
                    (fill-paragraph)
                    (forward-line 0)
                    (move fill-column)
                    (extract-rectangle (point-min) (point-max))))))
      (insert-rectangle rect)
      (+ height-to-clear (length rect)))))

(cl-defun flymake--eol-draw-fancy (diags summarize-fn &aux (buffer (current-buffer)))
  (with-temp-buffer
    (cl-loop
     with sorted = (cl-sort diags #'> :key #'flymake-diagnostic-beg)
     for diag in sorted
     for text = (funcall summarize-fn diag)
     for beg = (flymake-diagnostic-beg diag)
     for prev-line-beg-col = nil then line-beg-col
     for line-beg-col =
     ;; Where it is marked: one found from another buffer names the file.
     (with-current-buffer buffer
       (save-excursion (goto-char beg) (1+ (current-column))))
     for height-to-clear = 0 then ret
     for i from 0
     for prev-adjust = 0 then adjust
     for adjust = (+ prev-adjust (if (eql line-beg-col prev-line-beg-col) 0 2))
     for face = `(:foreground
                  ,(face-attribute
                    (or (get-text-property 0 'face text)
                        'flymake-error)
                    :foreground nil t))
     for text-beg-col = (max (- (max 25 (+ line-beg-col 3)) adjust) (+ line-beg-col 1))
     for text-end-col = (max 80 (+ text-beg-col 50))
     for ret = (flymake--eol-draw-fancy-1
                text
                face
                line-beg-col
                height-to-clear
                text-beg-col
                text-end-col))
    (concat " \n" (buffer-string))))


;;; Margins and fringes

(defvar-local flymake--original-margin-width nil
  "Store original margin width.
Used by `flymake--resize-margins' for restoring original margin width
when flymake is turned off.")

(defun flymake--suitably-fringed-p (&optional window)
  "Tell if WINDOW is suitably fringed-up fro Flymake."
  (cl-case flymake-fringe-indicator-position
    (left-fringe (< 0 (nth 0 (window-fringes window))))
    (right-fringe (< 0 (nth 1 (window-fringes window))))))

(defun flymake--bs-display (type where)
  "Return a `display' spec for an overlay's `before-string'.
The overlay will represent a diagnostic of type TYPE.  WHERE is the
symbol `fringes' or the symbol `margins'."
  (let* ((indicator (romacs-problems--type-property
                     type
                     (cl-case where
                       (fringes 'flymake-bitmap)
                       (margins 'flymake-margin-string))
                     (alist-get 'bitmap (alist-get type ; backward compat
                                                   flymake-diagnostic-types-alist))))
         (value (if (symbolp indicator)
                    (symbol-value indicator)
                  indicator))
         (valuelist (if (listp value)
                        value
                      (list value)))
         (indicator-car (car valuelist)))
    (cond ((and (symbolp indicator-car)
                flymake-fringe-indicator-position)
           (cons flymake-fringe-indicator-position valuelist))
          ((and (stringp indicator-car)
                flymake-margin-indicator-position)
           `((margin ,flymake-margin-indicator-position)
             ,(propertize
               indicator-car
               'face `(:inherit (,(cdr valuelist)
                                 ,(if (facep 'margin)
                                      'margin
                                    'default)))
               'mouse-face 'highlight
               'help-echo "Open Flymake diagnostics"
               'keymap (let ((map (make-sparse-keymap)))
                         (define-key
                          map `[,flymake-margin-indicator-position mouse-1]
                          #'flymake-show-buffer-diagnostics)
                         map)))))))

(defun flymake--appropriate-margin ()
  (if (eq flymake-margin-indicator-position 'left-margin)
      'left-margin-width 'right-margin-width))

(defun flymake--restore-margins ()
  (when flymake--original-margin-width
    (set (flymake--appropriate-margin) flymake--original-margin-width))
  (flymake--apply-margins))

(defun flymake--suitable-margin-width ()
  (let* ((indicators
          (mapcar (lambda (sym)
                    (let ((ind (get sym 'flymake-margin-string)))
                      (when (and (equal (car ind) "‼")
                                 (not (char-displayable-p ?‼)))
                        (setq ind (cons "!!" (cdr ind)))
                        (put sym 'flymake-margin-string ind))
                      (car ind)))
                  '(flymake-error flymake-warning flymake-note))))
    (apply #'max (mapcar #'string-width indicators))))

(defun flymake--resize-margins ()
  (let* ((sym (flymake--appropriate-margin))
         (width (flymake--suitable-margin-width))
         (curr (symbol-value sym)))
    (unless (eq curr width)
      (setq flymake--original-margin-width (symbol-value sym))
      (set sym width)
      (flymake--apply-margins))))

(defun flymake--apply-margins ()
  ;; FIXME: this destroys any scroll an inactive window showing
  (mapc (lambda (w)
          (set-window-buffer w (window-buffer w)))
        (get-buffer-window-list nil nil 'visible)))

(provide 'flymake)

;;; flymake.el ends here
