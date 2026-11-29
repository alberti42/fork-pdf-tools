;;; pdf-view.el --- View PDF documents. -*- lexical-binding:t -*-

;; Copyright (C) 2013  Andreas Politz

;; Author: Andreas Politz <politza@fh-trier.de>
;; Keywords: files, doc-view, pdf

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;;  Functions related to viewing PDF documents.

;;; Code:

(require 'image-mode)
(require 'pdf-macs)
(require 'pdf-util)
(require 'pdf-info)
(require 'pdf-cache)
(require 'jka-compr)
(require 'bookmark)
(require 'password-cache)
(require 'cl-macs)

(declare-function cua-copy-region "cua-base")
(declare-function pdf-tools-pdf-buffer-p "pdf-tools")

(declare-function pdf-roll-scroll-forward "pdf-roll")
(declare-function pdf-roll-scroll-backward "pdf-roll")
(declare-function pdf-roll-next-page "pdf-roll")
(declare-function pdf-roll-redisplay "pdf-roll")
(declare-function pdf-roll-pre-redisplay "pdf-roll")
(declare-function pdf-roll-page-overlay "pdf-roll")
(declare-function pdf-roll-page-at-current-pos "pdf-roll")
(declare-function pdf-roll-display-image "pdf-roll")
(declare-function pdf-roll-revert-buffer "pdf-roll")
(declare-function pdf-roll-setup "pdf-roll")
(declare-function pdf-roll-scroll-forward "pdf-roll")
(declare-function pdf-roll-scroll-backward "pdf-roll")
(defvar pdf-view-single-page-mode)
(declare-function pdf-roll-scroll-screen-forward "pdf-roll")
(declare-function pdf-roll-scroll-screen-backward "pdf-roll")


(autoload 'pdf-annot--auto-save-check "pdf-annot")

;; * ================================================================== *
;; * Customizations
;; * ================================================================== *

(defgroup pdf-view nil
  "View PDF documents."
  :group 'pdf-tools)

(defcustom pdf-view-display-size 'fit-width
  "The desired size of displayed pages.

This may be one of `fit-height', `fit-width', `fit-page' or a
number as a scale factor applied to the document's size.  Any
other value behaves like `fit-width'."
  :group 'pdf-view
  :type '(choice number
                 (const fit-height)
                 (const fit-width)
                 (const fit-page)))

(make-variable-buffer-local 'pdf-view-display-size)

(defcustom pdf-view-resize-factor 1.25
  "Fractional amount of resizing of one resize command."
  :group 'pdf-view
  :type 'number)

(defcustom pdf-view-page-key-lines 5
  "How many lines PageDown and PageUp scroll in the continuous view.
If nil, they turn the page, as they do in `pdf-view-single-page-mode'.
See `pdf-view-page-down'."
  :type '(choice (const :tag "Turn the page" nil)
                 (integer :tag "Lines"))
  :group 'pdf-view)

(define-obsolete-variable-alias 'pdf-view-continuous
  'pdf-view-turn-page-at-top-and-bottom "2.0.0")
(defcustom pdf-view-turn-page-at-top-and-bottom t
  "Whether scrolling past the top or bottom of a page turns the page.

When non-nil, scrolling down past the bottom of the page shows the next
page from its top, and scrolling up past the top shows the previous page
from its bottom, by lines and with the mouse wheel alike.  When nil,
scrolling stops at the top and bottom of the page, and only SPC and DEL
without a prefix argument, or the commands that turn pages, move to
another page.  It applies when one page is shown at a time."
  :type 'boolean
  :group 'pdf-view)

(defcustom pdf-view-bounding-box-margin 0.05
  "Fractional margin used for slicing with the bounding-box."
  :group 'pdf-view
  :type 'number)

(defcustom pdf-view-use-imagemagick nil
  "Whether imagemagick should be used for rendering.

This variable has no effect, if imagemagick was not compiled into
Emacs or if imagemagick is the only way to display PNG images.
FIXME: Explain dis-/advantages of imagemagick and png."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-use-scaling t
  "Whether images should be allowed to be scaled for rendering.

This variable affects both the reuse of higher-resolution images
as lower-resolution ones by down-scaling the image.  As well as
the rendering of higher-resolution for high-resolution displays,
if available."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-render-asynchronously t
  "Whether pages are rendered without waiting for the server.

If non-nil, a page that is not rendered yet is shown as a blank
placeholder of its size, and replaced by the page when the server has
rendered it, so that redisplay never waits for the server.  If nil,
redisplay waits until the page is rendered."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-close-idle-documents-after 30
  "Minutes after which the server closes the document of a hidden buffer.

The server holds each open document in memory, at the size of its file
(see `pdf-info-documents-in-memory-p').  When a buffer has shown in no window
for this many minutes, its document is closed, and the next request
opens it again.  A buffer with unsaved changes, or whose file changed on
disk since it was opened, keeps its document.  If nil, documents stay
open until their buffer is killed."
  :group 'pdf-view
  :type '(choice (const :tag "Never" nil)
                 (number :tag "Minutes")))

(defface pdf-view-region
  '((((background dark)) (:inherit region))
    (((background light)) (:inherit region)))
  "Face used to determine the colors of the region."
  :group 'pdf-view
  :group 'pdf-tools-faces)

(defface pdf-view-rectangle
  '((((background dark)) (:inherit highlight))
    (((background light)) (:inherit highlight)))
  "Face used to determine the colors of the highlighted rectangle."
  :group 'pdf-view
  :group 'pdf-tools-faces)

(defcustom pdf-view-midnight-colors '("#839496" . "#002b36" )
  "Colors used when command `pdf-view-midnight-minor-mode' is activated.

This should be a cons \(FOREGROUND . BACKGROUND\) of colors."
  :group 'pdf-view
  :type '(cons (color :tag "Foreground")
               (color :tag "Background")))

(defcustom pdf-view-midnight-invert t
  "In midnight mode invert the image color lightness maintaining hue.

This is particularly useful if you are viewing documents with
color coded data in plots.  This will maintain the colors such
that blue and red will remain these colors in the inverted
rendering. This inversion is non-trivial. This makes use of the
OKLab color space which is well calibrated to have equal
perceptual brightness across hue, but not all colors are within
the RGB gamut after inversion, causing some colors to saturate.
Nevertheless, this seems to work well in most cases."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-midnight-gamma 1.0
  "In midnight mode, nonlinearly scale lightness.

Values less than 1 increase lightness, values more than 1 decrease
lightness (unless `pdf-view-midnight-gamma-before-invert' is non-nil, in
which reverses the effect direction)."
  :group 'pdf-view
  :type 'float)

(defcustom pdf-view-midnight-gamma-before-invert nil
  "In midnight mode, whether to scale lightness before inverting.

If non-nil, this inverts the direction of the effect of
`pdf-view-midnight-gamma', i.e. values more than 1 increase lightness
instead of decreasing it. This option is provided because it results in
different behaviors near the ends of the lightness scale. For example,
if this option is nil (the default), then a gamma values less than 1
significantly lighten colors very close to black. One gets a less
extreme effect by setting this option to non-nil and using gamma values
greater than 1."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-change-page-hook nil
  "Hook run after changing to another page, but before displaying it.

See also `pdf-view-before-change-page-hook' and
`pdf-view-after-change-page-hook'."
  :group 'pdf-view
  :type 'hook)

(defcustom pdf-view-before-change-page-hook nil
  "Hook run before changing to another page.

See also `pdf-view-change-page-hook' and
`pdf-view-after-change-page-hook'."
  :group 'pdf-view
  :type 'hook)

(defcustom pdf-view-after-change-page-hook nil
  "Hook run after changing to and displaying another page.

See also `pdf-view-change-page-hook' and
`pdf-view-before-change-page-hook'."
  :group 'pdf-view
  :type 'hook)

(defcustom pdf-view-use-dedicated-register t
  "Whether to use dedicated register for PDF positions.

If this is non-nil, the commands `pdf-view-position-to-register'
and `pdf-view-jump-to-register' use the buffer-local variable
`pdf-view-register-alist' to store resp. retrieve marked
positions.  Otherwise the common variable `register-alist' is
used."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-image-relief 0
  "Add a shadow rectangle around the page's image.

See :relief property in Info node `(elisp) Image Descriptors'."
  :group 'pdf-view
  :type '(integer :tag "Pixel")
  :link '(info-link "(elisp) Image Descriptors"))

(defcustom pdf-view-max-image-width 4800
  "Maximum width of any image displayed in pixel."
  :group 'pdf-view
  :type '(integer :tag "Pixel"))

(defcustom pdf-view-use-unicode-ligther t
  "Decide whether to use unicode symbols in the mode-line.

On some systems finding a font which supports those symbols can
take some time.  If you don't want to spend that time waiting and
don't care for a nicer looking mode-line, set this variable to
nil.

Note, that this option has only an effect when this library is
loaded."
  :group 'pdf-view
  :type 'boolean)

(defcustom pdf-view-incompatible-modes
  '(linum-mode linum-relative-mode helm-linum-relative-mode
	           nlinum-mode nlinum-hl-mode nlinum-relative-mode yalinum-mode
               display-line-numbers-mode)
  "A list of modes incompatible with `pdf-view-mode'.

Issue a warning, if one of them is active in a PDF buffer."
  :group 'pdf-view
  :type '(repeat symbol))

(defcustom pdf-view-selection-style 'word
  "The current default selection style.

Must be one of `glyph', `word', or `line'."
  :group 'pdf-view
  :type '(choice (const glyph)
                 (const word)
                 (const line)))

(defcustom pdf-view-mode-line-position-prefix "P"
  "Prefix for page number shown in the mode line."
  :group 'pdf-view
  :type 'string)

(defcustom pdf-view-mode-line-position-use-labels nil
  "Whether current page should come from page labels."
  :group 'pdf-view
  :type 'boolean)


;; * ================================================================== *
;; * Internal variables and macros
;; * ================================================================== *

(defvar-local pdf-view--mode-line-number-of-pages nil
  "The number of pages the mode line reports, or nil if it is not known.

See `pdf-view-read-mode-line-data'.")

(defvar-local pdf-view--mode-line-pagelabels nil
  "The page labels the mode line reports, or nil if the document has none.

See `pdf-view-read-mode-line-data'.")

(defvar-local pdf-view--document-generation 0
  "How many times the document of the buffer has been closed.

A revert closes the document and opens the file again, which may have
changed.  A request to the server, or an image drawn, records the
generation it was made in, and is out of date when the generation has
moved on since.  See `pdf-view--next-document-generation'.")

(defun pdf-view--next-document-generation ()
  "Count one more closing of the document of the buffer.
It is on `pdf-info-close-document-hook'.

The pages on screen are then stale, and clicks on them do nothing until
they are drawn again (see `pdf-view-page-stale-p'), so every window
showing the buffer draws them again, whatever closed the document: a
revert, or a save."
  (setq pdf-view--document-generation (1+ pdf-view--document-generation))
  (pdf-view-redisplay t))

(defvar-local pdf-view--last-shown nil
  "When the buffer was last seen in a window, or nil.
`pdf-view-close-idle-documents' keeps it.")

(defvar-local pdf-view--idle-closed nil
  "Non-nil if the document was closed since the buffer was last shown.")

(defvar pdf-view--idle-timer nil
  "The timer that runs `pdf-view-close-idle-documents' every minute.")

(defvar-local pdf-view-active-region nil
  "The active region as a cons cell of page and list of edges.

Edge values are relative coordinates.")

(defvar-local pdf-view--have-rectangle-region nil
  "Non-nil if the region is currently rendered as a rectangle.

This variable is set in `pdf-view-mouse-set-region' and used in
`pdf-view-mouse-extend-region' to determine the right choice
regarding display of the region in the later function.")

(defvar-local pdf-view--buffer-file-name nil
  "Local copy of remote file or nil.")

(defvar-local pdf-view--server-file-name nil
  "The servers notion of this buffer's filename.

Every request about the buffer's document names it with this.
`write-file' and a rename in dired change the name of the file the
buffer visits, and this name follows only when the file holds the
whole document: at once if the buffer has no unsaved changes, and
otherwise after the next save or revert.  Until then the changes are
in the document the server has under this name.")

(defvar-local pdf-view--next-page-timer nil
  "Timer used in `pdf-view-next-page-command'.")

(defvar-local pdf-view--hotspot-functions nil
  "Alist of hotspot functions.")

(defvar-local pdf-view--current-rotation nil
  "Rotation of every page of the document, in degrees clockwise.")

(defvar-local pdf-view-register-alist nil
  "Local, dedicated register for PDF positions.")

(defun pdf-view-current-pagelabel (&optional window)
  (nth (1- (pdf-view-current-page window)) (pdf-info-pagelabels)))

(defun pdf-view-active-region-p nil
  "Return t if there are active regions."
  (not (null pdf-view-active-region)))

(defmacro pdf-view-assert-active-region ()
  "Signal an error if there are no active regions."
  `(unless (pdf-view-active-region-p)
     (error "The region is not active")))

(defconst pdf-view-have-image-mode-pixel-vscroll
  (>= emacs-major-version 27)
  "Whether `image-mode' scrolls vertically by pixels.")


;; * ================================================================== *
;; * Windows that cannot display images
;; * ================================================================== *

(defvar pdf-view--window-images-p-function
  (lambda (window) (display-images-p (window-frame window)))
  "Function of a window that returns non-nil if it can display images.
The tests run in batch, where no window can, and set it to a function
that always returns t.")

(defun pdf-view-window-images-p (window)
  "Return non-nil if WINDOW can display the images of the pages.
A window of a text terminal cannot."
  (funcall pdf-view--window-images-p-function window))

(defun pdf-view-assert-images ()
  "Signal a `user-error' if the selected window cannot display the pages.
A window of a text terminal cannot.  The commands that need the pages
call this in their `interactive' form, which runs when the user runs
the command, by a key or by \\[execute-extended-command], and not when
Lisp calls it as a function."
  (unless (pdf-view-window-images-p (selected-window))
    (user-error "PDF preview is not supported in a text terminal")))

(defun pdf-view-interactive (spec)
  "Read the arguments of the `interactive' string SPEC, and return them.
Then call `pdf-view-assert-images'.  The arguments are read first
because \"@\" in SPEC selects the window of the mouse event, and that
is the window to check.  SPEC nil reads no argument."
  (prog1 (advice-eval-interactive-spec spec)
    (pdf-view-assert-images)))


;; * ================================================================== *
;; * Major Mode
;; * ================================================================== *

(defvar pdf-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map image-mode-map)
    (define-key map (kbd "Q")         'kill-current-buffer)
    ;; Navigation in the document
    (define-key map (kbd "n")         'pdf-view-next-page-command)
    (define-key map (kbd "p")         'pdf-view-previous-page-command)
    (define-key map (kbd "<next>")    'pdf-view-page-down)
    (define-key map (kbd "<prior>")   'pdf-view-page-up)
    (define-key map [remap forward-page]  'pdf-view-next-page-command)
    (define-key map [remap backward-page] 'pdf-view-previous-page-command)
    (define-key map (kbd "SPC")       'pdf-roll-scroll-screen-forward)
    (define-key map [remap scroll-up-command] #'pdf-roll-scroll-screen-forward)
    (define-key map [remap scroll-down-command] #'pdf-roll-scroll-screen-backward)
    (define-key map (kbd "S-SPC")     'pdf-roll-scroll-screen-backward)
    (define-key map (kbd "DEL")       'pdf-roll-scroll-screen-backward)
    (define-key map (kbd "C-n")       'pdf-roll-scroll-forward)
    (define-key map (kbd "<down>")    'pdf-roll-scroll-forward)
    (define-key map [remap next-line] 'pdf-roll-scroll-forward)
    (define-key map (kbd "C-p")           'pdf-roll-scroll-backward)
    (define-key map (kbd "<up>")          'pdf-roll-scroll-backward)
    (define-key map [remap previous-line] 'pdf-roll-scroll-backward)
    (define-key map (kbd "M-<")                 'pdf-view-first-page)
    (define-key map [remap beginning-of-buffer] 'pdf-view-first-page)
    (define-key map (kbd "M->")                 'pdf-view-last-page)
    (define-key map [remap end-of-buffer]       'pdf-view-last-page)
    (define-key map [remap goto-line] 'pdf-view-goto-page)
    ;; Scrolling sideways: the parent `image-mode-map' remaps these to
    ;; image commands, which these call after `pdf-view-assert-images'.
    (define-key map [remap forward-char]  #'pdf-view-forward-hscroll)
    (define-key map [remap right-char]    #'pdf-view-forward-hscroll)
    (define-key map [remap backward-char] #'pdf-view-backward-hscroll)
    (define-key map [remap left-char]     #'pdf-view-backward-hscroll)
    (define-key map [remap move-beginning-of-line] #'pdf-view-bol)
    (define-key map [remap move-end-of-line]       #'pdf-view-eol)
    (define-key map [remap scroll-left]   #'pdf-view-scroll-left)
    (define-key map [remap scroll-right]  #'pdf-view-scroll-right)
    (define-key map (kbd "M-g l")     'pdf-view-goto-label)
    ;; Undefined rather than unbound: the parent `image-mode-map' binds it
    ;; to `image-toggle-animation', which does nothing for a PDF.
    (define-key map (kbd "RET")       'undefined)
    (define-key map [remap mouse-set-point] 'ignore)
    (define-key map (kbd "S-<next>")  'pdf-roll-scroll-screen-forward)
    (define-key map (kbd "S-<prior>") 'pdf-roll-scroll-screen-backward)
    ;; Zoom in/out.
    (define-key map "+"               'pdf-view-enlarge)
    (define-key map "="               'pdf-view-enlarge)
    (define-key map "-"               'pdf-view-shrink)
    (define-key map "0"               'pdf-view-scale-reset)
    ;; The image commands of the parent map resize, fit, rotate, flip
    ;; or crop the image of one page, which pdf-view does not know of:
    ;; that page keeps the change until it is drawn again, and the
    ;; document does not record it.  Those that pdf-view has a command
    ;; for run that command, and the others are undefined, as are the
    ;; commands that animate an image and the hex display.  On macOS,
    ;; touching the trackpad with Control held sends C-<wheel-up> or
    ;; C-<wheel-down>.
    (define-key map [remap image-increase-size] 'pdf-view-enlarge)
    (define-key map [remap image-decrease-size] 'pdf-view-shrink)
    (define-key map [remap image-rotate] 'pdf-view-rotate)
    (define-key map [remap image-transform-fit-to-window]
      'pdf-view-fit-page-to-window)
    (define-key map [remap image-transform-fit-to-height]
      'pdf-view-fit-height-to-window)
    (define-key map [remap image-transform-fit-to-width]
      'pdf-view-fit-width-to-window)
    (define-key map [remap image-transform-reset-to-initial]
      'pdf-view-scale-reset)
    (define-key map [remap image-transform-reset-to-original]
      'pdf-view-scale-reset)
    (dolist (key '([C-wheel-up] [C-wheel-down] [C-mouse-4] [C-mouse-5]))
      (define-key map key #'ignore))
    (dolist (command '(image-flip-horizontally
                       image-flip-vertically image-crop image-cut
                       image-transform-set-percent image-transform-set-scale
                       image-mode-fit-frame image-toggle-hex-display
                       image-toggle-animation image-next-frame
                       image-previous-frame image-goto-frame
                       image-increase-speed image-decrease-speed
                       image-reset-speed image-reverse-speed))
      (define-key map (vector 'remap command) #'undefined))
    ;; Fit the image to the window
    (define-key map "W"               'pdf-view-fit-width-to-window)
    (define-key map "H"               'pdf-view-fit-height-to-window)
    (define-key map "P"               'pdf-view-fit-page-to-window)
    ;; Slicing the image
    (define-key map (kbd "s m")       'pdf-view-set-slice-using-mouse)
    (define-key map (kbd "s b")       'pdf-view-set-slice-from-bounding-box)
    (define-key map (kbd "s r")       'pdf-view-reset-slice)
    (define-key map (kbd "s c")       'pdf-view-set-slice-common-bounding-box)
    ;; Rotation.
    (define-key map (kbd "R")              #'pdf-view-rotate)
    ;; The commands of the parent `image-mode-map' leave the mode and show
    ;; the buffer text, a space and a newline per page and per margin.
    (define-key map (kbd "C-c C-c")   #'undefined)
    (define-key map (kbd "C-c C-x")   #'undefined)
    (define-key map (kbd "g")         'revert-buffer)
    ;; Region
    (define-key map [down-mouse-1] 'pdf-view-mouse-set-region)
    (define-key map [M-down-mouse-1] 'pdf-view-mouse-set-region-rectangle)
    (define-key map [C-down-mouse-1] 'pdf-view-mouse-extend-region)
    (define-key map [remap kill-region] 'pdf-view-kill-ring-save)
    (define-key map [remap kill-ring-save] 'pdf-view-kill-ring-save)
    (define-key map [remap mark-whole-buffer] 'pdf-view-mark-whole-page)
    ;; Other
    (define-key map (kbd "C-c C-d") 'pdf-view-dark-minor-mode)
    (define-key map (kbd "m") 'pdf-view-position-to-register)
    (define-key map (kbd "'") 'pdf-view-jump-to-register)

    (define-key map (kbd "C-c C-i") 'pdf-view-extract-region-image)
    ;; Rendering
    (define-key map (kbd "C-c C-r m") 'pdf-view-midnight-minor-mode)
    (define-key map (kbd "C-c C-r t") 'pdf-view-themed-minor-mode)
    (define-key map (kbd "C-c C-r p") 'pdf-view-printer-minor-mode)
    map)
  "Keymap used by `pdf-view-mode' when displaying a doc as a set of images.")

(defvar pdf-tools-enabled-modes)
(define-derived-mode pdf-view-mode special-mode "PDFView"
  "Major mode in PDF buffers.

PDFView Mode is an Emacs PDF viewer.  It displays PDF files as
PNG images in Emacs buffers."
  :group 'pdf-view
  :abbrev-table nil
  :syntax-table nil
  ;; Visiting a PDF asks again whether to restart a server that quit.
  (setq pdf-info--restart-declined nil)
  ;; Setup a local copy for remote files.
  (when (and (or jka-compr-really-do-compress
                 (let ((file-name-handler-alist nil))
                   (not (and buffer-file-name
                             (file-readable-p buffer-file-name)
			     (or (not (boundp 'epa-inhibit))
				 (bound-and-true-p epa-inhibit)
				 (not (string-match epa-file-name-regexp
						    buffer-file-name)))))))
             (pdf-tools-pdf-buffer-p))
    (let ((tempfile (pdf-util-make-temp-file)))
      (write-region nil nil tempfile nil 'no-message)
      (setq-local pdf-view--buffer-file-name tempfile)))
  ;; Decryption needs to be done before any other function calls into
  ;; pdf-info.el (e.g. from the mode-line during redisplay during
  ;; waiting for process output).
  (pdf-view-decrypt-document)
  (pdf-view-read-mode-line-data)
  (pdf-cache-read-pagesizes)

  ;; Setup scroll functions

  (if (boundp 'mwheel-scroll-left-function)
      (setq-local mwheel-scroll-left-function
                  #'image-scroll-left))

  (if (boundp 'mwheel-scroll-right-function)
      (setq-local mwheel-scroll-right-function
                  #'image-scroll-right))

  ;; Disable pixel-scroll-precision-mode locally if enabled
  (if (bound-and-true-p pixel-scroll-precision-mode)
      (set (make-local-variable 'pixel-scroll-precision-mode) nil))
  (if (boundp 'mwheel-coalesce-scroll-events)
      (setq-local mwheel-coalesce-scroll-events t))

  ;; If the Emacs theme is dark, add `pdf-view-dark-minor-mode' to the
  ;; list of `pdf-tools-enabled-modes'. See an interesting discussion
  ;; at: https://github.com/vedang/pdf-tools/issues/166 about how this
  ;; avoids a segfault crash in MacOS Ventura. IF you know why this
  ;; happens, please get in touch via the linked issue.

  (when (eq 'dark (frame-parameter nil 'background-mode))
    (add-to-list 'pdf-tools-enabled-modes 'pdf-view-dark-minor-mode))

  ;; Clearing overlays
  (add-hook 'change-major-mode-hook
            (lambda ()
              (remove-overlays (point-min) (point-max) 'pdf-view t))
            nil t)
  (remove-overlays (point-min) (point-max) 'pdf-view t) ;Just in case.

  ;; Setup other local variables.
  ;; Both `:eval' forms run while Emacs is displaying, so they read what
  ;; `pdf-view-read-mode-line-data' stored rather than ask the server, and
  ;; they answer for every value those variables can hold rather than let
  ;; redisplay report an error and drop the rest of the line.
  (setq-local mode-line-position
              '(" " pdf-view-mode-line-position-prefix
                ;; The page label where the document has one and they are
                ;; wanted, otherwise the page number.
                (:eval
                 (let ((page (pdf-view-current-page)))
                   (cond
                    ((null page) "?")
                    ((and pdf-view-mode-line-position-use-labels
                          (nth (1- page) pdf-view--mode-line-pagelabels)))
                    (t (number-to-string page)))))
                "/" (:eval (if pdf-view--mode-line-number-of-pages
                               (number-to-string
                                pdf-view--mode-line-number-of-pages)
                             "???"))))
  (setq-local auto-hscroll-mode nil)
  (setq-local pdf-view--server-file-name (pdf-view-buffer-file-name))
  ;; High values of scroll-conservatively seem to trigger
  ;; some display bug in xdisp.c:try_scrolling .
  (setq-local scroll-conservatively 0)
  (setq-local cursor-type nil)
  (setq-local buffer-read-only t)
  (setq-local view-read-only nil)
  (setq-local bookmark-make-record-function
              'pdf-view-bookmark-make-record)
  (setq-local revert-buffer-function #'pdf-view-revert-buffer)
  ;; No auto-save at the moment.
  (setq-local buffer-auto-save-file-name nil)
  ;; Disable image rescaling.
  (when (boundp 'image-scaling-factor)
    (setq-local image-scaling-factor 1))
  ;; No undo at the moment.
  (unless buffer-undo-list
    (buffer-disable-undo))
  ;; Enable transient-mark-mode, so region deactivation when quitting
  ;; will work.
  (setq-local transient-mark-mode t)
  ;; The buffer holds a line per page and per margin, nothing to number,
  ;; and the numbers break horizontal scrolling.  Turned off here, during
  ;; the major mode's setup, they stay off when
  ;; `global-display-line-numbers-mode' is on.
  (display-line-numbers-mode -1)

  (add-hook 'deactivate-mark-hook 'pdf-view-deactivate-region nil t)
  (add-hook 'write-contents-functions
            'pdf-view--write-contents-function nil t)
  ;; First, so that no other function of the hook runs when the mode
  ;; change is refused.
  (add-hook 'change-major-mode-hook
            #'pdf-view--refuse-mode-change-when-modified -100 t)
  (add-hook 'change-major-mode-hook
            #'pdf-view--restore-file-contents -90 t)
  (add-hook 'change-major-mode-hook
            #'pdf-view--forget-revert-function nil t)
  (add-hook 'kill-buffer-hook 'pdf-view-close-document nil t)
  (add-hook 'after-set-visited-file-name-hook
            #'pdf-view--follow-visited-file-name nil t)
  ;; Annotations an automatic save kept, e.g. before Emacs crashed.
  (pdf-annot--auto-save-check)
  (setq pdf-view--last-shown (current-time))
  (pdf-view--start-idle-timer)
  (add-hook 'pdf-info-close-document-hook
            #'pdf-view--next-document-generation nil t)
  (add-hook 'pdf-info-close-document-hook #'pdf-view--render-forget nil t)
  (pdf-view-add-hotspot-function
   'pdf-view-text-regions-hotspots-function -9)

  ;; The window properties of image-mode hold the page and the vscroll of
  ;; each window.
  (image-mode-setup-winprops)

  ;; Pages are drawn by pdf-roll: continuously, or one at a time with
  ;; `pdf-view-single-page-mode'.  pdf-roll requires this file, so it is
  ;; loaded here rather than at the top.
  (require 'pdf-roll)
  (pdf-roll-setup)

  ;; Issue a warning in the future about incompatible modes.
  (run-with-timer 1 nil (lambda (buffer)
                          (when (buffer-live-p buffer)
                            (pdf-view-check-incompatible-modes buffer)))
		  (current-buffer)))

(advice-add 'cua-copy-region
	        :before-until
	        #'cua-copy-region--pdf-view-advice)

;; `doc-view-mode' takes the buffer text as the document.
(advice-add 'doc-view-mode :before #'pdf-view--refuse-doc-view-mode)

(defvar pdf-view--allow-doc-view-mode nil
  "Non-nil lets `doc-view-mode' run in a PDF View buffer.
`pdf-tools-uninstall' binds it, to return PDF buffers to the mode
Emacs would choose without PDF Tools.")

(defun pdf-view--refuse-doc-view-mode (&rest _)
  "Signal an error if the buffer is in `pdf-view-mode'.

Advice for `doc-view-mode', which takes the buffer text as the
document.  The text of a PDF View buffer is a space and a newline per
page and per margin, and a save in `doc-view-mode' writes it over the
file."
  (when (and (derived-mode-p 'pdf-view-mode)
             (not pdf-view--allow-doc-view-mode))
    (user-error "doc-view-mode is not supported in PDF View buffers")))

(defun cua-copy-region--pdf-view-advice (&rest _)
  "If the current buffer is in `pdf-view' mode, call `pdf-view-kill-ring-save'."
  (when (eq major-mode 'pdf-view-mode)
    (pdf-view-kill-ring-save)
    t))

(defun pdf-view-check-incompatible-modes (&optional buffer)
  "Check BUFFER for incompatible modes, maybe issue a warning."
  (with-current-buffer (or buffer (current-buffer))
    (let ((modes
	   (cl-remove-if-not
	    (lambda (mode) (and (symbolp mode)
				(boundp mode)
				(symbol-value mode)))
	    pdf-view-incompatible-modes)))
      (when modes
	(display-warning
	 'pdf-view
	 (format "These modes are incompatible with `pdf-view-mode',
	please deactivate them (or customize pdf-view-incompatible-modes): %s"
		 (mapconcat #'symbol-name modes ",")))))))

(defun pdf-view-decrypt-document ()
  "Read a password, if the document is encrypted and open it."
  (interactive)
  (when (pdf-info-encrypted-p)
    (let ((fn (buffer-file-name))
          (prompt "Enter password for pdf document: ")
          (i 3)
          key password)

      (when fn
        (setq prompt (format "Enter password for `%s': "
                             (abbreviate-file-name fn)))
        (setq key (concat "/pdf-tools" fn))
        ;; First, try with a cached password
        (when (setq password (password-read-from-cache key))
          (ignore-errors (pdf-info-open nil password))
          (when (pdf-info-encrypted-p)
            (password-cache-remove key))))

      (while (and (> i 0)
                  (pdf-info-encrypted-p))
        (setq i (1- i))
        ;; Cached password was not present or valid, try reading a new password
        ;; without cache.
        (setq password (password-read prompt))
        (setq prompt "Invalid password, try again: ")
        (ignore-errors (pdf-info-open nil password)))
      (pdf-info-open nil password)
      (when key
        (password-cache-add key password))))
  nil)

(defun pdf-view-read-mode-line-data ()
  "Read what the mode line reports about the document, and store it.

The mode line is evaluated while Emacs is displaying, so it may not ask
the server: a query waits in `accept-process-output', which runs timers
and other processes' filters and sentinels in the middle of a redisplay.
The number of pages and the page labels are read here instead, where
waiting is allowed.

Both are properties of the document the buffer has open, so they are read
whenever it is opened.  An external process writing the file -- pdflatex,
say -- does not change them until the buffer is reverted, which closes the
document and calls this again from `pdf-view-revert-buffer'."
  (setq pdf-view--mode-line-number-of-pages (pdf-info-number-of-pages)
        pdf-view--mode-line-pagelabels
        ;; A virtual document has no page labels of its own, and says so.
        (condition-case nil
            (pdf-info-pagelabels)
          (pdf-virtual-unsupported-operation nil))))

(defun pdf-view-buffer-file-name ()
  "Return the local filename of the PDF in the current buffer.

This may be different from variable `buffer-file-name' when
operating on a local copy of a remote file."
  (or pdf-view--buffer-file-name
      (buffer-file-name)
      (buffer-file-name (buffer-base-buffer))))

(defun pdf-view--archive-member-p ()
  "Return non-nil if this buffer is a member of an archive.

`tar-mode\' and `arc-mode\' write such a buffer back into the archive
themselves, from `write-contents-functions\', and read the document out of
the buffer to do it."
  (or (bound-and-true-p tar-subfile-mode)
      (bound-and-true-p archive-subfile-mode)))

(defun pdf-view--refuse-mode-change-when-modified ()
  "Signal an error if the buffer has unsaved changes.

For `change-major-mode-hook'.  The unsaved changes, e.g. edited
annotations, exist only in the server until the buffer is saved, and
only `pdf-view--write-contents-function' saves them.  Another major
mode would save the buffer text instead, a space and a newline per page
and per margin, over the file.  The error stops the mode change before
`kill-all-local-variables' removes that function."
  (when (buffer-modified-p)
    (user-error "%s has unsaved changes; save or revert it before \
leaving PDF View mode" (buffer-name))))

(defun pdf-view--restore-file-contents ()
  "Put the contents of the visited file back into the buffer.

For `change-major-mode-hook', after
`pdf-view--refuse-mode-change-when-modified', so the buffer has no
unsaved changes.  The buffer text is a space and a newline per page and
per margin; the next major mode gets the document instead.  It matters
for `doc-view-mode', which takes the buffer text as the document, and
for `pdf-tools-install', which looks for %PDF at the start of the
buffer.  A buffer that visits no file keeps its text."
  (when (and buffer-file-name
             (file-readable-p buffer-file-name))
    (let ((inhibit-read-only t))
      (remove-overlays nil nil 'category 'pdf-roll)
      (remove-overlays nil nil 'category 'pdf-roll-margin)
      (insert-file-contents buffer-file-name t nil nil t))))

(defun pdf-view--forget-revert-function ()
  "Remove `pdf-view-revert-buffer' from the buffer.

For `change-major-mode-hook'.  `revert-buffer-function' is a permanent
local variable, so without this `revert-buffer' would go on calling
`pdf-view-revert-buffer', and the server, in the next major mode."
  (when (eq revert-buffer-function #'pdf-view-revert-buffer)
    (kill-local-variable 'revert-buffer-function)))

(defun pdf-view--write-region-atomically (target)
  "Write the current buffer to TARGET, which it replaces once complete.

The buffer is written to a temporary file in TARGET's directory, which
is then renamed to TARGET.  A rename within one file system is atomic,
so TARGET holds either the old version or the new one, also when the
write fails partway, e.g. on a full disk.  As with `file-precious-flag',
the temporary file gets TARGET's modes and extended attributes, but
hard links to TARGET and an owner other than you are not kept.  A
symbolic link is kept: the file it points to is replaced.

The temporary file's name ends with TARGET's name, so the file name
handlers that would write TARGET write it: jka-compr compresses it and
epa encrypts it.  If TARGET's directory is not writable, TARGET is
written in place, as before."
  (let* ((real (file-truename target))
         (dir (file-name-directory real)))
    (if (not (file-writable-p dir))
        (write-region nil nil target nil 'no-message)
      (let ((modes (or (file-modes real)
                       (logand #o666 (default-file-modes))))
            (attributes (and (file-exists-p real)
                             (with-demoted-errors
                                 "Error getting extended attributes: %s"
                               (file-extended-attributes real))))
            (temp (make-temp-file (expand-file-name ".pdf-tools-" dir) nil
                                  (concat "-" (file-name-nondirectory real))))
            (renamed nil))
        (unwind-protect
            (progn
              (write-region nil nil temp nil 'no-message)
              (set-file-modes temp modes)
              (when attributes
                (with-demoted-errors "Error setting extended attributes: %s"
                  (set-file-extended-attributes temp attributes)))
              (rename-file temp real t)
              (setq renamed t))
          (unless renamed
            (ignore-errors (delete-file temp))))))))

(defun pdf-view--write-contents-function ()
  "Function for `write-contents-functions' to save the buffer.

Returns non-nil when it has written the document itself, and nil when it
has put the document in the buffer for Emacs to write."
  (when (pdf-util-pdf-buffer-p)
    (let* ((tempfile (pdf-info-save pdf-view--server-file-name))
           (inhibit-read-only t)
           (target (buffer-file-name))
           (written nil))
      (unwind-protect
          (progn
            (if (or (null target)
                    (pdf-view--archive-member-p))
                ;; Emacs writes the buffer: when there is no file yet it
                ;; asks for a name, and the mode above an archive member
                ;; puts the buffer back into the archive.  Either way the
                ;; document has to be in the buffer.
                ;;
                ;; Order matters here: We need to first read the new
                ;; content (tempfile) into the buffer, and then close the PDF.
                ;; Since while closing the file (and freeing its resources
                ;; in the process), it may be immediately reopened due to
                ;; redisplay happening inside the pdf-info-close function
                ;; (while waiting for a response from the process.).
                (insert-file-contents tempfile nil nil nil t)
              ;; Otherwise write it here.  `write-region\' goes through
              ;; `file-name-handler-alist\', so jka-compr compresses and epa
              ;; encrypts exactly as they would for the buffer, and the
              ;; buffer is left alone -- which matters because the page
              ;; overlays of pdf-roll carry `evaporate\' and go with the
              ;; text they hang on.
              ;; Back the file up before its first save, as Emacs does
              ;; for other files, following `make-backup-files' and
              ;; `backup-inhibited'.  Emacs does it only when no function
              ;; of `write-contents-functions' writes the file, so it is
              ;; done here.  By copying, as with `file-precious-flag':
              ;; renamed away, the file would be gone if the write then
              ;; failed.
              (let ((file-precious-flag t))
                (backup-buffer))
              (let ((encrypt-to (and (boundp 'epa-file-encrypt-to)
                                     epa-file-encrypt-to))
                    (select-keys (and (boundp 'epa-file-select-keys)
                                      epa-file-select-keys))
                    (coding-system-for-write 'binary))
                (with-temp-buffer
                  (set-buffer-multibyte nil)
                  ;; A handler reads what the buffer it writes from says, and
                  ;; `epa-file-encrypt-to' -- whom to encrypt the document to
                  ;; -- is one of the things it says.  A temporary buffer has
                  ;; none of the original's local values, and epa would stop
                  ;; and ask for the recipients.  Handing `write-region' the
                  ;; document as a string from the original buffer would keep
                  ;; them, and is 13 times slower at 0.6 MB, 20 at 37 MB.
                  (when (boundp 'epa-file-encrypt-to)
                    (setq-local epa-file-encrypt-to encrypt-to))
                  (when (boundp 'epa-file-select-keys)
                    (setq-local epa-file-select-keys select-keys))
                  (insert-file-contents-literally tempfile)
                  (pdf-view--write-region-atomically target)))
              (setq written t))
            ;; The server does not read the file for a document Emacs had to
            ;; hand it a copy of -- one that is compressed, encrypted or
            ;; inside an archive.  Without this the copy keeps the document
            ;; as it was before the save, the buffer goes back to that on the
            ;; next command, and the save after this one writes it over the
            ;; file.
            (when pdf-view--buffer-file-name
              (copy-file tempfile pdf-view--buffer-file-name t))
            ;; A server that reads the file as it needs each part of the
            ;; document would read the saved file at the offsets of the
            ;; old one, so the document is closed and opened again.  One
            ;; that holds the document in memory already has what the
            ;; file now holds, and the pages, their images and the names
            ;; of the annotations all stay valid -- unless the save was
            ;; to a new name, after `write-file' or a rename: the
            ;; document under the old name is closed, and the next
            ;; request opens the new file.
            (let ((saved-to (pdf-view-buffer-file-name)))
              (unless (and (pdf-info-documents-in-memory-p)
                           (equal saved-to pdf-view--server-file-name))
                (pdf-info-close pdf-view--server-file-name))
              (setq pdf-view--server-file-name saved-to))
            (when written
              (set-buffer-modified-p nil)
              ;; Record the time of the file just written, as Emacs
              ;; does after writing a buffer.  `basic-save-buffer'
              ;; compares it with the file before the next save, and
              ;; asks before overwriting a file another program wrote
              ;; since.
              (set-visited-file-modtime)))
        (when (file-exists-p tempfile)
          (delete-file tempfile)))
      written)))

(defun pdf-view--follow-visited-file-name ()
  "Give the server the new name of the buffer's file.

For `after-set-visited-file-name-hook', which `write-file' and a rename
in dired run.  The server renames the document it has open: the document
stays as it is, with its unsaved changes and the names of its
annotations.  An older server cannot: there, a buffer with unsaved
changes keeps the old name, since the changes are in the document the
server has under it, and the next save writes that document to the new
file and then moves to its name; the document of a buffer without
changes is closed, and the next request opens the new file."
  (let ((newname (pdf-view-buffer-file-name)))
    (cond
     ((and (pdf-info-running-p) (pdf-info-rename-supported-p))
      (pdf-info-rename newname pdf-view--server-file-name)
      (setq pdf-view--server-file-name newname))
     ((not (buffer-modified-p))
      (when (pdf-info-running-p)
        (pdf-info-close pdf-view--server-file-name))
      (setq pdf-view--server-file-name newname)))))

(defun pdf-view-revert-buffer (&optional ignore-auto noconfirm)
  "Revert buffer while preserving current modes.

Optional parameters IGNORE-AUTO and NOCONFIRM are defined as in
`revert-buffer'.  This is `pdf-roll-revert-buffer'."
  (interactive (list (not current-prefix-arg)))
  (pdf-roll-revert-buffer ignore-auto noconfirm))

;; * ================================================================== *
;; * Closing the documents of hidden buffers
;; * ================================================================== *

(defun pdf-view--start-idle-timer ()
  "Run `pdf-view-close-idle-documents' every minute, unless it already runs."
  (unless (memq pdf-view--idle-timer timer-list)
    (setq pdf-view--idle-timer
          (run-with-timer 60 60 #'pdf-view-close-idle-documents))))

(defun pdf-view-close-idle-documents ()
  "Close the documents of the buffers hidden for long enough.

See `pdf-view-close-idle-documents-after'.  A buffer shown in a window
counts as seen now.  A document is closed only while Emacs waits for
input, so never while a request to the server waits for its answer.
The caches of the buffer are kept, since its file has not changed: when
the buffer shows again, its pages are drawn from the images it has, and
the server is asked only for their hotspots."
  (let ((buffers (cl-remove-if-not
                  (lambda (buffer)
                    (eq 'pdf-view-mode (buffer-local-value 'major-mode buffer)))
                  (buffer-list))))
    (if (null buffers)
        (progn (cancel-timer pdf-view--idle-timer)
               (setq pdf-view--idle-timer nil))
      (dolist (buffer buffers)
        (with-current-buffer buffer
          (cond
           ((get-buffer-window buffer t)
            (setq pdf-view--last-shown (current-time)
                  pdf-view--idle-closed nil))
           ((and pdf-view-close-idle-documents-after
                 (not pdf-view--idle-closed)
                 pdf-view--last-shown
                 (> (float-time (time-subtract nil pdf-view--last-shown))
                    (* 60 pdf-view-close-idle-documents-after))
                 (current-idle-time)
                 (not (buffer-modified-p))
                 (verify-visited-file-modtime)
                 (pdf-info-running-p)
                 (pdf-info-documents-in-memory-p))
            (pdf-cache-keeping
              (pdf-info-close))
            (setq pdf-view--idle-closed t))))))))

(defun pdf-view--document-used-elsewhere-p ()
  "Return non-nil if another live PDF buffer uses this buffer's document.

The indirect buffers of this buffer do not count: Emacs kills them with
it."
  (let ((file (ignore-errors (pdf-info--normalize-file-or-buffer nil)))
        (this (current-buffer)))
    (and file
         (cl-some (lambda (buffer)
                    (and (not (eq buffer this))
                         (not (eq (buffer-base-buffer buffer) this))
                         (with-current-buffer buffer
                           (and (derived-mode-p 'pdf-view-mode)
                                (equal file
                                       (ignore-errors
                                         (pdf-info--normalize-file-or-buffer
                                          nil)))))))
                  (buffer-list)))))

(defun pdf-view-close-document ()
  "Return immediately after closing document.

This function always succeeds.  See also `pdf-info-close', which
does not return immediately.

The document stays open while another buffer uses it: an indirect
buffer shares its base buffer's document, with the annotations not
saved yet."
  (when (and (pdf-info-running-p)
             (not (pdf-view--document-used-elsewhere-p)))
    (let ((pdf-info-asynchronous 'ignore))
      (ignore-errors
        (pdf-info-close)))))


;; * ================================================================== *
;; * Scaling
;; * ================================================================== *

(defun pdf-view-fit-page-to-window ()
  "Fit PDF to window.

Choose the larger of PDF's height and width, and fits that
dimension to window."
  (interactive (pdf-view-interactive nil))
  (setq pdf-view-display-size 'fit-page)
  (image-set-window-vscroll 0)
  (image-set-window-hscroll 0)
  (pdf-view-redisplay t))

(defun pdf-view-fit-height-to-window ()
  "Fit PDF height to window."
  (interactive (pdf-view-interactive nil))
  (setq pdf-view-display-size 'fit-height)
  (image-set-window-vscroll 0)
  (pdf-view-redisplay t))

(defun pdf-view-fit-width-to-window ()
  "Fit PDF size to window."
  (interactive (pdf-view-interactive nil))
  (setq pdf-view-display-size 'fit-width)
  (image-set-window-hscroll 0)
  (pdf-view-redisplay t))

(defun pdf-view-enlarge (factor)
  "Enlarge PDF by FACTOR.

When called interactively, uses the value of
`pdf-view-resize-factor'.

For example, (pdf-view-enlarge 1.25) increases size by 25%."
  (interactive
   (progn (pdf-view-assert-images)
          (list (float pdf-view-resize-factor))))
  (let* ((size (pdf-view-image-size))
         (pagesize (pdf-cache-pagesize
                    (pdf-view-current-page)))
         (scale (/ (float (car size))
                   (float (car pagesize)))))
    (setq pdf-view-display-size
          (* factor scale))
    (pdf-view-redisplay t)))

(defun pdf-view-shrink (factor)
  "Shrink PDF by FACTOR.

When called interactively, uses the value of
`pdf-view-resize-factor'.

For example, (pdf-view-shrink 1.25) decreases size by 20%."
  (interactive
   (progn (pdf-view-assert-images)
          (list (float pdf-view-resize-factor))))
  (pdf-view-enlarge (/ 1.0 factor)))

(defun pdf-view-scale-reset ()
  "Reset PDF to its default set."
  (interactive (pdf-view-interactive nil))
  (setq pdf-view-display-size 1.0)
  (pdf-view-redisplay t))


;; * ================================================================== *
;; * Rotation
;; * ================================================================== *
(defun pdf-view-rotate (angle)
  "Rotate every page of the document by ANGLE degrees clockwise.
When called interactively, angle defaults to 90.  Moreover, if
called interactively with a prefix argument, then rotate
anti-clockwise."
  (interactive (progn (pdf-view-assert-images)
                      (list (if current-prefix-arg -90 90))))
  (setq-local pdf-view--current-rotation
              (mod (+ (or pdf-view--current-rotation 0)
                      angle)
                   360))
  (pdf-view-redisplay t))


;; * ================================================================== *
;; * Moving by pages and scrolling
;; * ================================================================== *

(defvar pdf-view-inhibit-redisplay nil)
(defvar pdf-view-inhibit-hotspots nil)

(defun pdf-view-goto-page (page &optional window)
  "Go to PAGE in PDF.

If optional parameter WINDOW, go to PAGE in all `pdf-view'
windows."
  (interactive
   (progn (pdf-view-assert-images)
          (list (if current-prefix-arg
                    (prefix-numeric-value current-prefix-arg)
                  (read-number "Page: ")))))
  (unless (and (>= page 1)
               (<= page (pdf-cache-number-of-pages)))
    (error "No such page: %d" page))
  (unless window
    (setq window
          (if (pdf-util-pdf-window-p)
              (selected-window)
            t)))
  (save-selected-window
    ;; Select the window for the hooks below.
    (when (window-live-p window)
      (select-window window 'norecord))
    (let ((changing-p
           (not (eq page (pdf-view-current-page window)))))
      (when changing-p
        (run-hooks 'pdf-view-before-change-page-hook)
        (setf (pdf-view-current-page window) page)
        (run-hooks 'pdf-view-change-page-hook))
      (when (window-live-p window)
        (image-set-window-vscroll 0)
        (pdf-roll-pre-redisplay window))
      (when changing-p
        (pdf-view-deactivate-region)
        (force-mode-line-update)
        (run-hooks 'pdf-view-after-change-page-hook))))
  nil)

(defun pdf-view-next-page (&optional n)
  "View the next page in the PDF.

Optional parameter N moves N pages forward."
  (interactive (pdf-view-interactive "p"))
  (pdf-view-goto-page (+ (pdf-view-current-page)
                         (or n 1))))

(defun pdf-view-previous-page (&optional n)
  "View the previous page in the PDF.

Optional parameter N moves N pages backward."
  (interactive (pdf-view-interactive "p"))
  (pdf-view-next-page (- (or n 1))))

(defun pdf-view-page-down (&optional n)
  "Scroll down `pdf-view-page-key-lines' lines, N times.
In `pdf-view-single-page-mode', or if that option is nil, go to the
next page instead, as `pdf-view-next-page-command' does."
  (interactive (pdf-view-interactive "p"))
  (if (or pdf-view-single-page-mode (null pdf-view-page-key-lines))
      (let ((current-prefix-arg n))
        (call-interactively #'pdf-view-next-page-command))
    (pdf-roll-scroll-forward (* (or n 1) pdf-view-page-key-lines))))

(defun pdf-view-page-up (&optional n)
  "Scroll up `pdf-view-page-key-lines' lines, N times.
In `pdf-view-single-page-mode', or if that option is nil, go to the
previous page instead, as `pdf-view-previous-page-command' does."
  (interactive (pdf-view-interactive "p"))
  (if (or pdf-view-single-page-mode (null pdf-view-page-key-lines))
      (let ((current-prefix-arg n))
        (call-interactively #'pdf-view-previous-page-command))
    (pdf-roll-scroll-backward (* (or n 1) pdf-view-page-key-lines))))

(defun pdf-view-next-page-command (&optional n)
  "View the next page in the PDF.

Optional parameter N moves N pages forward.

This command is a wrapper for `pdf-view-next-page' that will
indicate to the user if they are on the last page and more."
  (declare (interactive-only pdf-view-next-page))
  (interactive (pdf-view-interactive "p"))
  (unless n (setq n 1))
  (when (> (+ (pdf-view-current-page) n)
           (pdf-cache-number-of-pages))
    (user-error "Last page"))
  (when (< (+ (pdf-view-current-page) n) 1)
    (user-error "First page"))
  (let ((pdf-view-inhibit-redisplay t))
    (pdf-view-goto-page
     (+ (pdf-view-current-page) n)))
  (force-mode-line-update)
  (sit-for 0)
  (when pdf-view--next-page-timer
    (cancel-timer pdf-view--next-page-timer)
    (setq pdf-view--next-page-timer nil))
  (if (or (not (input-pending-p))
          (and (> n 0)
               (= (pdf-view-current-page)
                  (pdf-cache-number-of-pages)))
          (and (< n 0)
               (= (pdf-view-current-page) 1)))
      (pdf-view-redisplay)
    (setq pdf-view--next-page-timer
          (run-with-idle-timer 0.001 nil 'pdf-view-redisplay (selected-window)))))

(defun pdf-view-previous-page-command (&optional n)
  "View the previous page in the PDF.

Optional parameter N moves N pages backward.

This command is a wrapper for `pdf-view-previous-page'."
  (declare (interactive-only pdf-view-previous-page))
  (interactive (pdf-view-interactive "p"))
  (with-no-warnings
    (pdf-view-next-page-command (- (or n 1)))))

(defun pdf-view-first-page ()
  "View the first page."
  (interactive (pdf-view-interactive nil))
  (pdf-view-goto-page 1))

(defun pdf-view-last-page ()
  "View the last page."
  (interactive (pdf-view-interactive nil))
  (pdf-view-goto-page (pdf-cache-number-of-pages)))

(define-obsolete-function-alias 'pdf-view-scroll-up-or-next-page
  #'pdf-roll-scroll-screen-forward "2.0.0")
(define-obsolete-function-alias 'pdf-view-scroll-down-or-previous-page
  #'pdf-roll-scroll-screen-backward "2.0.0")
(define-obsolete-function-alias 'pdf-view-next-line-or-next-page
  #'pdf-roll-scroll-forward "2.0.0")
(define-obsolete-function-alias 'pdf-view-previous-line-or-previous-page
  #'pdf-roll-scroll-backward "2.0.0")

(defun pdf-view-goto-label (label)
  "Go to the page corresponding to LABEL.

Usually, the label of a document's page is the same as its
displayed page number."
  (interactive
   (progn (pdf-view-assert-images)
          (list (let ((labels (pdf-info-pagelabels)))
                  (completing-read "Goto label: " labels nil t)))))
  (let ((index (cl-position label (pdf-info-pagelabels) :test 'equal)))
    (unless index
      (error "No such label: %s" label))
    (pdf-view-goto-page (1+ index))))

(defun pdf-view-center-in-window ()
  "Center PDF in window horizontally."
  (interactive (pdf-view-interactive nil))
  (image-set-window-hscroll
   (/ (* (- (car (pdf-view-image-size))
            (window-pixel-width))
         (window-width))
      2 (window-pixel-width))) ; convert from pixel to character width
  (pdf-view-redisplay t))

(defun pdf-view-align-left ()
  "Align left edge of pdf with left edge of window."
  (interactive (pdf-view-interactive nil))
  (image-set-window-hscroll 0)
  (pdf-view-redisplay t))

(defun pdf-view-align-right ()
  "Align right edge of pdf with right edge of window."
  (interactive (pdf-view-interactive nil))
  (image-set-window-hscroll
   (/ (* (- (car (pdf-view-image-size))
            (window-pixel-width))
         (window-width))
      (window-pixel-width))) ; convert from pixel to character width
  (pdf-view-redisplay t))

(defun pdf-view-forward-hscroll (&optional n)
  "Scroll the page left by N columns, as `image-forward-hscroll' does."
  (interactive (pdf-view-interactive "p"))
  (image-forward-hscroll n))

(defun pdf-view-backward-hscroll (&optional n)
  "Scroll the page right by N columns, as `image-backward-hscroll' does."
  (interactive (pdf-view-interactive "p"))
  (image-backward-hscroll n))

(defun pdf-view-bol (arg)
  "Scroll to the left edge of the page, as `image-bol' does with ARG."
  (interactive (pdf-view-interactive "p"))
  (image-bol arg))

(defun pdf-view-eol (arg)
  "Scroll to the right edge of the page, as `image-eol' does with ARG."
  (interactive (pdf-view-interactive "p"))
  (image-eol arg))

(defun pdf-view-scroll-left (&optional n)
  "Scroll the page left by N columns, as `image-scroll-left' does."
  (interactive (pdf-view-interactive "P"))
  (image-scroll-left n))

(defun pdf-view-scroll-right (&optional n)
  "Scroll the page right by N columns, as `image-scroll-right' does."
  (interactive (pdf-view-interactive "P"))
  (image-scroll-right n))


;; * ================================================================== *
;; * Slicing
;; * ================================================================== *

(defun pdf-view-set-slice (x y width height &optional window)
  "Set the slice of the pages that should be displayed in WINDOW.

WINDOW defaults to `selected-window' if not provided.
X, Y, WIDTH and HEIGHT should be relative coordinates, i.e. in
\[0;1\].  To reset the slice use `pdf-view-reset-slice'."
  (unless (equal (pdf-view-current-slice window)
                 (list x y width height))
    (setf (pdf-view-current-slice window)
          (mapcar (lambda (v)
                    (max 0 (min 1 v)))
                  (list x y width height)))
    (pdf-view-redisplay window)))

(defun pdf-view-set-slice-using-mouse ()
  "Set the slice of the images that should be displayed.

Set the slice by pressing `mouse-1' at its top-left corner and
dragging it to its bottom-right corner.  See also
`pdf-view-set-slice' and `pdf-view-reset-slice'."
  (interactive (pdf-view-interactive nil))
  (let ((size (pdf-view-image-size))
        x y w h done)
    (while (not done)
      (let ((e (read-event
                (concat "Press mouse-1 at the top-left corner and "
                        "drag it to the bottom-right corner!"))))
        (when (eq (car e) 'drag-mouse-1)
          (setq x (car (posn-object-x-y (event-start e))))
          (setq y (cdr (posn-object-x-y (event-start e))))
          (setq w (- (car (posn-object-x-y (event-end e))) x))
          (setq h (- (cdr (posn-object-x-y (event-end e))) y))
          (setq done t))))
    (apply 'pdf-view-set-slice
           (pdf-util-scale
            (list x y w h)
            (cons (/ 1.0 (float (car size)))
                  (/ 1.0 (float (cdr size))))))))

(defun pdf-view--bounding-box-to-slice (bb)
  "Convert bounding box BB to slice format for `pdf-view-set-slice'.
BB is a list (LEFT TOP RIGHT BOTTOM).
Returns a list (X Y WIDTH HEIGHT)."
  (let* ((margin (max 0 (or pdf-view-bounding-box-margin 0)))
         (halfmargin (/ margin 2)))
    (cl-destructuring-bind (left top right bottom) bb
      (list (- left halfmargin) (- top halfmargin)
            (+ (- right left) margin) (+ (- bottom top) margin)))))

(defun pdf-view-set-slice-from-bounding-box (&optional window)
  "Set the slice from the page's bounding-box.

WINDOW defaults to `selected-window' if not provided.

The result is that the margins are almost completely cropped,
much more accurate than could be done manually using
`pdf-view-set-slice-using-mouse'.

See also `pdf-view-bounding-box-margin'."
  (interactive (pdf-view-interactive nil))
  (let* ((bb (pdf-cache-boundingbox (pdf-view-current-page window)))
         (slice (pdf-view--bounding-box-to-slice bb)))
    (apply 'pdf-view-set-slice
           (append slice (and window (list window))))))

(defun pdf-document-common-bounding-box (&optional file-or-buffer)
  "Return the common bounding box for all pages in FILE-OR-BUFFER.
Returns a list (LEFT TOP RIGHT BOTTOM)."
  (let ((left 1.0)
        (top 1.0)
        (right 0.0)
        (bottom 0.0))
    (dotimes (i (pdf-info-number-of-pages file-or-buffer))
      (cl-destructuring-bind (b-left b-top b-right b-bottom) (pdf-info-boundingbox (1+ i) file-or-buffer)
        (setq left (min left b-left)
              top (min top b-top)
              right (max right b-right)
              bottom (max bottom b-bottom))))
    (list left top right bottom)))

(defun pdf-view-set-slice-common-bounding-box (&optional window)
  "Set the slice from the common bounding box of all pages.

WINDOW specifies which document to use; defaults to `selected-window'.
A margin is added from `pdf-view-bounding-box-margin'."
  (interactive (pdf-view-interactive nil))
  (let* ((bb (pdf-document-common-bounding-box))
         (slice (pdf-view--bounding-box-to-slice bb)))
    (when window
      (push slice window))
    (message (prin1-to-string slice))
    (apply 'pdf-view-set-slice slice)))

(defun pdf-view-reset-slice (&optional window)
  "Reset the current slice and redisplay WINDOW.

WINDOW defaults to `selected-window' if not provided.

After calling this function the whole page will be visible
again."
  (interactive (pdf-view-interactive nil))
  (when (pdf-view-current-slice window)
    (setf (pdf-view-current-slice window) nil)
    (pdf-view-redisplay window))
  nil)

(define-minor-mode pdf-view-auto-slice-minor-mode
  "Automatically slice pages according to their bounding boxes.

See also `pdf-view-set-slice-from-bounding-box'."
  :group 'pdf-view
  (pdf-util-assert-pdf-buffer)
  (cond
   (pdf-view-auto-slice-minor-mode
    (dolist (win (get-buffer-window-list nil nil t))
      (when (pdf-util-pdf-window-p win)
        (pdf-view-set-slice-from-bounding-box win)))
    (add-hook 'pdf-view-change-page-hook
              'pdf-view-set-slice-from-bounding-box nil t))
   (t
    (progn (remove-hook 'pdf-view-change-page-hook
                        'pdf-view-set-slice-from-bounding-box t)
           (pdf-view-reset-slice)))))


;; * ================================================================== *
;; * Display
;; * ================================================================== *

(defun pdf-view-image-type ()
  "Return the image type that should be used.

The return value is either `imagemagick' (if available and wanted
or if png is not available) or `png'.

Signal an error, if neither `imagemagick' nor `png' is available.

See also `pdf-view-use-imagemagick'."
  (cond ((and pdf-view-use-imagemagick
              (fboundp 'imagemagick-types))
         'imagemagick)
        ((image-type-available-p 'image-io)
         'image-io)
        ((image-type-available-p 'png)
         'png)
        ((fboundp 'imagemagick-types)
         'imagemagick)
        (t
         (error "PNG image supported not compiled into Emacs"))))

(defmacro pdf-view-create-image (data &rest props)
  ;; TODO: add DATA and PROPS to docstring.
  "Like `create-image', but with set DATA-P and TYPE arguments."
  (declare (indent 1) (debug t))
  (let ((image-data (make-symbol "data")))
    `(let ((,image-data ,data))
       (apply #'create-image ,image-data (pdf-view-image-type) t ,@props
              (cl-list*
               :relief (or pdf-view-image-relief 0)
               (when (and (eq (framep-on-display) 'mac)
                          (= (pdf-util-frame-scale-factor) 2))
                 (list :data-2x ,image-data)))))))

(defun pdf-view-create-page (page &optional window)
  "Create an image of PAGE for display on WINDOW."
  (let* ((size (pdf-view-desired-image-size page window))
         (data (pdf-cache-renderpage
                page (car size)
                (if pdf-view-use-scaling
                    (* 2 (car size))
                  (car size))))
         (hotspots (pdf-view-apply-hotspot-functions
                    window page size)))
    (pdf-view-create-image data
      :width (car size)
      :height (cdr size)
      :rotation (or pdf-view--current-rotation 0)
      :map hotspots
      :pointer 'arrow)))

;; * ================================================================== *
;; * Rendering without waiting
;; * ================================================================== *

(defvar-local pdf-view--render-queue nil
  "Requests for pages to render, oldest first.
Each is a list (PAGE WINDOW WIDTH GENERATION): PAGE is to be drawn in
WINDOW at WIDTH pixels, for `pdf-view--document-generation' GENERATION.")

(defvar-local pdf-view--render-in-flight nil
  "The request the server is rendering, or nil.
Only one is sent at a time, so that a request for a page that has since
scrolled away can still be withdrawn from `pdf-view--render-queue'.")

(defun pdf-view--render-request (page window)
  "Return the request to render PAGE for WINDOW as it is now."
  (list page window (car (pdf-view-desired-image-size page window))
        pdf-view--document-generation))

(defun pdf-view--render-request-current-p (request)
  "Return non-nil if REQUEST still describes what its window needs."
  (pcase-let ((`(,page ,window ,width ,generation) request))
    (and (window-live-p window)
         (eq (window-buffer window) (current-buffer))
         (eq generation pdf-view--document-generation)
         (<= page (pdf-cache-number-of-pages))
         (eq width (car (pdf-view-desired-image-size page window))))))

(defun pdf-view-request-page (page window)
  "Have PAGE drawn in WINDOW when the server has rendered it.

Return at once.  The page is drawn by `pdf-view--render-finish' from a
timer, where waiting for the server is allowed again: the hotspot
functions may still ask it questions."
  (let ((request (pdf-view--render-request page window)))
    (unless (or (member request pdf-view--render-queue)
                (equal request pdf-view--render-in-flight))
      (setq pdf-view--render-queue
            (append pdf-view--render-queue (list request)))
      (pdf-view--render-next))))

(defun pdf-view-withdraw-page-request (page window)
  "Forget any request to draw PAGE in WINDOW that is not sent yet."
  (setq pdf-view--render-queue
        (cl-remove-if (lambda (request)
                        (and (eq (nth 0 request) page)
                             (eq (nth 1 request) window)))
                      pdf-view--render-queue)))

(defun pdf-view--render-forget ()
  "Forget every request; the document they were made for is closed.
It is on `pdf-info-close-document-hook'."
  (setq pdf-view--render-queue nil
        pdf-view--render-in-flight nil))

(defun pdf-view--render-next ()
  "Send the oldest request that is still current, unless one is in flight."
  (while (and (not pdf-view--render-in-flight)
              pdf-view--render-queue)
    (let ((request (pop pdf-view--render-queue)))
      (when (pdf-view--render-request-current-p request)
        (pcase-let ((`(,page ,_window ,width ,_generation) request))
          (if (pdf-cache-lookup-image
               page width (if pdf-view-use-scaling (* 2 width) width))
              (pdf-view--render-finish-later request)
            (let* ((buffer (current-buffer))
                   (pdf-info-asynchronous
                    (lambda (status data)
                      (when (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (pdf-view--render-arrived request status data))))))
              (setq pdf-view--render-in-flight request)
              (pdf-info-renderpage page width))))))))

(defun pdf-view--render-arrived (request status data)
  "Handle the reply STATUS and DATA to REQUEST, and send the next one.
This runs from the filter of the server process, where the server may
not be asked anything synchronously, so drawing is left to a timer."
  (when (eq request pdf-view--render-in-flight)
    (setq pdf-view--render-in-flight nil))
  (pcase-let ((`(,page ,_window ,width ,generation) request))
    (when (and (null status)
               (eq generation pdf-view--document-generation))
      (pdf-cache-put-image page width data)
      (pdf-view--render-finish-later request)))
  (pdf-view--render-next))

(defun pdf-view--render-finish-later (request)
  "Draw the page of REQUEST from a timer."
  (let ((buffer (current-buffer)))
    (run-at-time 0 nil (lambda ()
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer
                             ;; The buffer may have left the mode,
                             ;; e.g. with `pdf-tools-uninstall'.
                             (when (derived-mode-p 'pdf-view-mode)
                               (pdf-view--render-finish request))))))))

(defun pdf-view--page-up-to-date-p (window page width)
  "Return non-nil if WINDOW shows PAGE drawn WIDTH pixels wide, as it is now.
A page that shows a placeholder, an image of a document since closed, or
an image of another width is not."
  (and (pdf-view-page-displayed-p window page)
       (not (pdf-view-page-stale-p window page))
       (eq width (overlay-get (pdf-roll-page-overlay page window)
                              'pdf-view-width))))

(defun pdf-view--render-finish (request)
  "Draw the page of REQUEST, if its window still waits for it."
  (pcase-let ((`(,page ,window ,width ,_generation) request))
    (when (and (pdf-view--render-request-current-p request)
               (pdf-roll-page-overlay page window)
               (not (pdf-view--page-up-to-date-p window page width)))
      (pdf-view-display-image (pdf-view-create-page page window) page window)
      (force-window-update window))))

(defun pdf-view-page-stale-p (&optional window page)
  "Return non-nil if WINDOW shows PAGE as it was in a document since closed.

A revert closes the document and opens the file again, and a page keeps
showing what it showed until it is drawn anew.  Its hotspots then belong
to the old document, so a click on them must not act.  WINDOW defaults
to the selected one and PAGE to the page it shows.  See
`pdf-view--document-generation'."
  (let* ((window (if (windowp window) window (selected-window)))
         (overlay (pdf-roll-page-overlay
                   (or page (pdf-view-current-page window)) window)))
    (and overlay
         (not (eq (overlay-get overlay 'pdf-view-generation)
                  pdf-view--document-generation)))))

(defun pdf-view-page-displayed-p (&optional window page)
  "Return non-nil if WINDOW already shows an image for PAGE.

WINDOW defaults to the selected one and PAGE to the page WINDOW is on.
Unlike `pdf-view-image-size', this draws nothing and asks the server
nothing, so it may be called while Emacs is displaying."
  (let* ((window (if (windowp window) window (selected-window)))
         (page (or page (pdf-view-current-page window)))
         ;; The overlay is gone while the ones a `revert-buffer'
         ;; collapsed are being rebuilt, although the window still
         ;; counts the page among those it has drawn.
         (overlay (and page (pdf-roll-page-overlay page window)))
         (display-prop (and overlay (overlay-get overlay 'display))))
    ;; A display property may name more than the image, and may also be the
    ;; image specification itself, as it is outside roll mode.  A `space' is
    ;; what roll mode shows for a page it has not drawn.
    (and (or (eq (car-safe display-prop) 'image)
             (and (consp display-prop)
                  (assoc 'image display-prop)))
         t)))

(defun pdf-view-displayed-image (&optional window page)
  "Return the image WINDOW displays for PAGE.

WINDOW defaults to the selected one and PAGE to the page it is showing.
The image is on the overlay holding the page, and the page is drawn
first if WINDOW has not drawn it yet.

A display property may name more than the image, so what is returned is
the image itself, ready for `create-image' or `pdf-util-convert-image'."
  (let ((display-prop (progn (setq window (if (windowp window) window (selected-window)))
                              (setq page (or page (pdf-view-current-page window)))
                              (unless (pdf-view-page-displayed-p window page)
                                (pdf-view-display-page page window))
                              (overlay-get (pdf-roll-page-overlay page window) 'display))))
    (or (and (consp display-prop)
             (assoc 'image display-prop))
        display-prop)))

(defun pdf-view-image-size (&optional displayed-p window page)
  "Return the size in pixel of the current image in WINDOW.

If DISPLAYED-P is non-nil, return the size of the displayed
image.  These values may be different, if slicing is used.

If PAGE is non-nil return its size instead of current page."
  (let ((display-prop (pdf-view-displayed-image window page)))
    (if displayed-p
        (image-display-size display-prop t)
      (image-size display-prop t))))

(defun pdf-view-image-offset (&optional window)
  ;; TODO: add WINDOW to docstring.
  "Return the offset of the current image.

It is equal to \(LEFT . TOP\) of the current slice in pixel."
  (let* ((slice (pdf-view-current-slice window)))
    (cond
     (slice
      (pdf-util-scale-relative-to-pixel
       (cons (nth 0 slice) (nth 1 slice))
       window))
     (t
      (cons 0 0)))))

(defun pdf-view-display-page (page &optional window)
  "Display page PAGE in WINDOW."
  (pdf-view-display-image
   (pdf-view-create-page page window) page window))

(defun pdf-view-display-image (image page &optional window inhibit-slice-p)
  "Display IMAGE for PAGE in WINDOW, as `pdf-roll-display-image' does.
If INHIBIT-SLICE-P is non-nil, disregard `pdf-view-current-slice'."
  (pdf-roll-display-image
   image page (or window (selected-window)) inhibit-slice-p))

(defun pdf-view-redisplay (&optional window)
  "Redisplay the pages WINDOW shows, as `pdf-roll-redisplay' does.
If WINDOW is t, redisplay every window showing the current buffer."
  (pdf-roll-redisplay window))

(defun pdf-view-redisplay-pages (&rest pages)
  "Redisplay PAGES in all windows."
  (pdf-util-assert-pdf-buffer)
  (dolist (window (get-buffer-window-list nil nil t))
    (when (cl-some (lambda (page) (memq page pages))
                   (or (image-mode-window-get 'displayed-pages window)
                       (list (pdf-view-current-page window))))
      (pdf-view-redisplay window))))

(defun pdf-view-desired-image-size (&optional page window)
  ;; TODO: write documentation!
  (let* ((pagesize (pdf-cache-pagesize
                    (or page (pdf-view-current-page window))))
         (slice (pdf-view-current-slice window))
         (width-scale (/ (/ (float (window-body-width window t))
                            (or (nth 2 slice) 1.0))
                         (float (car pagesize))))
         (height (- (nth 3 (window-inside-pixel-edges window))
                    (nth 1 (window-inside-pixel-edges window))
                    1))
         (height-scale (/ (/ (float height)
                             (or (nth 3 slice) 1.0))
                          (float (cdr pagesize))))
         (scale width-scale))
    (if (numberp pdf-view-display-size)
        (setq scale (float pdf-view-display-size))
      (cl-case pdf-view-display-size
        (fit-page
         (setq scale (min height-scale width-scale)))
        (fit-height
         (setq scale height-scale))
        (t
         (setq scale width-scale))))
    (let ((width (max 1 (min (floor (* (car pagesize) scale))
                             (or pdf-view-max-image-width most-positive-fixnum)))))
      ;; The height is computed from the width the way epdfinfo computes
      ;; it, and `pdf-view-create-page' passes both to Emacs.  Emacs
      ;; would otherwise compute the height of a cached image it scales
      ;; from that image's own, already rounded, proportions, and the
      ;; same page would come out one pixel taller or shorter depending
      ;; on what the cache held.
      (cons width
            (max 1 (floor (+ (* (/ (float width) (car pagesize))
                                (cdr pagesize))
                             0.5)))))))

(defun pdf-view-displayed-page-size (&optional page window)
  "Return the size in pixels, (WIDTH . HEIGHT), at which WINDOW shows PAGE.

This is the size of the image `pdf-view-create-page' makes, after
`pdf-view-image-relief', `pdf-view--current-rotation' and the slice of
WINDOW are applied, as `pdf-roll-display-image' displays it.  It is
computed from the size of the page and draws nothing, so it is known
before the image is.  Only rotations by multiples of 90 degrees are
taken into account."
  (let* ((size (pdf-view-desired-image-size page window))
         (relief (* 2 (abs (or pdf-view-image-relief 0))))
         (width (+ (car size) relief))
         (height (+ (cdr size) relief))
         (slice (pdf-view-current-slice window)))
    (when (memq (or pdf-view--current-rotation 0) '(90 270))
      (cl-rotatef width height))
    (if slice
        (let ((edges (pdf-util-scale slice (cons width height) 'round)))
          (cons (nth 2 edges) (nth 3 edges)))
      (cons width height))))

(defun pdf-view-text-regions-hotspots-function (page size)
  "Return a list of hotspots for text regions on PAGE using SIZE.

This will display a text cursor, when hovering over them."
  (local-set-key [pdf-view-text-region t]
                 'pdf-util-image-map-mouse-event-proxy)
  (mapcar (lambda (region)
            (let ((e (pdf-util-scale region size 'round)))
              `((rect . ((,(nth 0 e) . ,(nth 1 e))
                         . (,(nth 2 e) . ,(nth 3 e))))
                pdf-view-text-region
                (pointer text))))
          (pdf-cache-textregions page)))

(define-minor-mode pdf-view-dark-minor-mode
  "Mode for PDF documents with dark background.

This tells the various modes to use their face's dark colors."
  :group 'pdf-view
  (pdf-util-assert-pdf-buffer)
  ;; FIXME: This should really be run in a hook.
  (when (bound-and-true-p pdf-isearch-active-mode)
    (with-no-warnings
      (pdf-isearch-redisplay)
      (pdf-isearch-message
       (if pdf-view-dark-minor-mode "dark mode" "light mode")))))

(defvar pdf-view-printer-minor-mode)
(defvar pdf-view-midnight-minor-mode)
(defvar pdf-view-themed-minor-mode)

(defun pdf-view--render-options ()
  "Return the render options of the minor modes of this buffer.

The modes are `pdf-view-printer-minor-mode',
`pdf-view-midnight-minor-mode' and `pdf-view-themed-minor-mode'.
The colors of the midnight mode take precedence over those of the
themed mode."
  (append
   (list :render/printed pdf-view-printer-minor-mode)
   (cond
    (pdf-view-midnight-minor-mode
     (list :render/foreground (or (car pdf-view-midnight-colors) "black")
           :render/background (or (cdr pdf-view-midnight-colors) "white")
           :render/gamma pdf-view-midnight-gamma
           :render/gammabeforeinvert pdf-view-midnight-gamma-before-invert
           ;; 2 ignores the foreground and background and inverts the
           ;; PDF, preserving hue; 1 uses them.
           :render/usecolors (if pdf-view-midnight-invert 2 1)))
    (pdf-view-themed-minor-mode
     (list :render/foreground (face-foreground 'default nil)
           :render/background (face-background 'default nil)
           :render/usecolors 1))
    (t
     (list :render/usecolors 0)))))

(defun pdf-view--update-render-options ()
  "Set the render options of this buffer from its minor modes.

While one of the modes is on, set them again after a save or a
revert: an epdfinfo older than version 1.1.0 keeps them per
document, and a save or a revert used to close it."
  (pdf-info-set-render-options (pdf-view--render-options))
  (if (or pdf-view-printer-minor-mode
          pdf-view-midnight-minor-mode
          pdf-view-themed-minor-mode)
      (progn
        (add-hook 'after-save-hook #'pdf-view--update-render-options nil t)
        (add-hook 'after-revert-hook #'pdf-view--update-render-options nil t))
    (remove-hook 'after-save-hook #'pdf-view--update-render-options t)
    (remove-hook 'after-revert-hook #'pdf-view--update-render-options t)))

(define-minor-mode pdf-view-printer-minor-mode
  "Display the PDF as it would be printed."
  :group 'pdf-view
  :lighter " Prn"
  (pdf-util-assert-pdf-buffer)
  (pdf-view--update-render-options)
  (pdf-cache-clear-images)
  (pdf-view-redisplay t))

(define-minor-mode pdf-view-midnight-minor-mode
  "Apply a color-filter appropriate for past midnight reading.

The colors are determined by the variable
`pdf-view-midnight-colors', which see. "
  :group 'pdf-view
  :lighter " Mid"
  (pdf-util-assert-pdf-buffer)
  (pdf-view--update-render-options)
  (pdf-cache-clear-images)
  (pdf-view-redisplay t))

(defun pdf-view-set-theme-background ()
  "Set the buffer's color filter to correspond to the current Emacs theme.
The filter applies while `pdf-view-themed-minor-mode' is on."
  (pdf-util-assert-pdf-buffer)
  (pdf-view--update-render-options))

(defun pdf-view-refresh-themed-buffer (&optional get-theme)
  "Refresh the current buffer to activate applied colors.

When GET-THEME is non-nil, also reset the applied colors to the
current theme's colors."
  (pdf-util-assert-pdf-buffer)
  (pdf-cache-clear-images)
  (when get-theme
    (pdf-view-set-theme-background))
  (pdf-view-redisplay t))

(define-minor-mode pdf-view-themed-minor-mode
  "Synchronize color filter with the present Emacs theme.

The colors are determined by the `face-foreground' and
`face-background' of the currently active theme."
  :group 'pdf-view
  :lighter " Thm"
  (pdf-util-assert-pdf-buffer)
  (pdf-view--update-render-options)
  (pdf-view-refresh-themed-buffer))

(when pdf-view-use-unicode-ligther
  ;; This check uses an implementation detail, which hopefully gets the
  ;; right answer.
  (and (fontp (char-displayable-p ?⎙))
       (setcdr (assq 'pdf-view-printer-minor-mode minor-mode-alist)
               (list " ⎙" )))
  (and (fontp (char-displayable-p ?🌙))
       (setcdr (assq 'pdf-view-midnight-minor-mode minor-mode-alist)
               (list  " 🌙" ))))


;; * ================================================================== *
;; * Hotspot handling
;; * ================================================================== *

(defun pdf-view-add-hotspot-function (fn &optional layer)
  "Register FN as a hotspot function in the current buffer, using LAYER.

FN will be called in the PDF buffer with the page-number and the
image size \(WIDTH . HEIGHT\) as arguments.  It should return a
list of hotspots applicable to the the :map image-property.

LAYER determines the order: Functions in a higher LAYER will
supersede hotspots in lower ones."
  (push (cons (or layer 0) fn)
        pdf-view--hotspot-functions))

(defun pdf-view-remove-hotspot-function (fn)
  "Unregister FN as a hotspot function in the current buffer."
  (setq pdf-view--hotspot-functions
        (cl-remove fn pdf-view--hotspot-functions
                   :key 'cdr)))

(defun pdf-view-sorted-hotspot-functions ()
  ;; TODO: write documentation!
  (mapcar 'cdr (cl-sort (copy-sequence pdf-view--hotspot-functions)
                        '> :key 'car)))

(defun pdf-view-apply-hotspot-functions (window page image-size)
  ;; TODO: write documentation!
  (unless pdf-view-inhibit-hotspots
    (save-selected-window
      (when window (select-window window 'norecord))
      (apply 'nconc
             (mapcar (lambda (fn)
                       (funcall fn page image-size))
                     (pdf-view-sorted-hotspot-functions))))))


;; * ================================================================== *
;; * Region
;; * ================================================================== *

(defun pdf-view--push-mark ()
  ;; TODO: write documentation!
  (let (mark-ring)
    (push-mark-command nil))
  (setq deactivate-mark nil))

(defun pdf-view-active-region (&optional deactivate-p)
  "Return the active region, as a cons cell of page number and list of edges.

Deactivate the region if DEACTIVATE-P is non-nil."
  (pdf-view-assert-active-region)
  (prog1
      pdf-view-active-region
    (when deactivate-p
      (pdf-view-deactivate-region))))

(defun pdf-view-deactivate-region ()
  "Deactivate the region."
  (interactive)
  (when pdf-view-active-region
    (setq pdf-view-active-region nil)
    (deactivate-mark)
    (pdf-view-redisplay t)))

(cl-defun pdf-view-mouse-set-region (event &optional allow-extend-p
                                           rectangle-p
                                           selection-style)
  "Select a region of text using the mouse with mouse event EVENT.

Allow for stacking of regions, if ALLOW-EXTEND-P is non-nil.

Create a rectangular region, if RECTANGLE-P is non-nil.

Overwrite `pdf-view-selection-style' with SELECTION-STYLE,
which is one of `glyph', `word', or `line'.

Stores the region in `pdf-view-active-region'.  Nothing is selected on
a page that still shows a document since closed, see
`pdf-view-page-stale-p'."
  (interactive "@e")
  (setq pdf-view--have-rectangle-region rectangle-p)
  (unless (and (eventp event)
               (mouse-event-p event))
    (signal 'wrong-type-argument (list 'mouse-event-p event)))
  (when (pdf-view-page-stale-p
         nil (/ (+ 3 (posn-point (event-start event))) 4))
    (cl-return-from pdf-view-mouse-set-region nil))
  (unless (and allow-extend-p
               (or (null (get this-command 'pdf-view-region-window))
                   (equal (get this-command 'pdf-view-region-window)
                          (selected-window))))
    (pdf-view-deactivate-region))
  (put this-command 'pdf-view-region-window
       (selected-window))
  (let* ((window (selected-window))
         (pos (event-start event))
         (begin-inside-image-p t)
         (begin (if (posn-image pos)
                    (posn-object-x-y pos)
                  (setq begin-inside-image-p nil)
                  (posn-x-y pos)))
         (abs-begin (posn-x-y pos))
         (page (/ (+ 3 (posn-point pos)) 4))
         (margin (frame-char-height))
         (selection-style (or selection-style pdf-view-selection-style))
         pdf-view-turn-page-at-top-and-bottom
         region)
    (setq pdf-view-active-region (list page))
    (when (pdf-util-track-mouse-dragging (event 0.05)
            (let* ((pos (event-start event))
                   (end (posn-object-x-y pos))
                   (end-inside-image-p
                    (and (eq window (posn-window pos))
                         (posn-image pos))))
              (when (or end-inside-image-p
                        begin-inside-image-p)
                (cond
                 ((and end-inside-image-p
                       (not begin-inside-image-p))
                  ;; Started selection outside the image, setup begin.
                  (let* ((xy (posn-x-y pos))
                         (dxy (cons (- (car xy) (car begin))
                                    (- (cdr xy) (cdr begin))))
                         (size (pdf-view-image-size t)))
                    (setq begin (cons (max 0 (min (car size)
                                                  (- (car end) (car dxy))))
                                      (max 0 (min (cdr size)
                                                  (- (cdr end) (cdr dxy)))))
                          ;; Store absolute position for later.
                          abs-begin (cons (- (car xy)
                                             (- (car end)
                                                (car begin)))
                                          (- (cdr xy)
                                             (- (cdr end)
                                                (cdr begin))))
                          begin-inside-image-p t)))
                 ((and begin-inside-image-p
                       (not end-inside-image-p))
                  ;; Moved outside the image, setup end.
                  (let* ((xy (posn-x-y pos))
                         (dxy (cons (- (car xy) (car abs-begin))
                                    (- (cdr xy) (cdr abs-begin))))
                         (size (pdf-view-image-size t)))
                    (setq end (cons (max 0 (min (car size)
                                                (+ (car begin) (car dxy))))
                                    (max 0 (min (cdr size)
                                                (+ (cdr begin) (cdr dxy)))))))))
                (let* ((iregion (if rectangle-p
                                    (list (min (car begin) (car end))
                                          (min (cdr begin) (cdr end))
                                          (max (car begin) (car end))
                                          (max (cdr begin) (cdr end)))
                                  (list (car begin) (cdr begin)
                                        (car end) (cdr end))))
                       (y (cdr (posn-x-y pos)))
                       (dy (- y (cdr abs-begin))))
                  (setq region
                        (pdf-util-scale-pixel-to-relative iregion))
                  (pdf-view-display-region
                   (cons page (cons region (cdr pdf-view-active-region)))
                   rectangle-p
                   selection-style)
                  (cond
                   ((and (> dy 0) (< (- (window-text-height window t) y) margin))
                    (pdf-roll-scroll-forward
                     (min margin
                          (or (nth 3 (pos-visible-in-window-p (posn-point pos) window t)) 0))))
                   ((and (< dy 0) (< (- y (window-header-line-height window)) margin))
                    (pdf-roll-scroll-backward
                     (min margin
                          (or (nth 2 (pos-visible-in-window-p (posn-point pos) window t)) 0)))))))))
      (cl-callf append (cdr pdf-view-active-region) (list region))
      (pdf-view--push-mark))))

(defun pdf-view-mouse-extend-region (event)
  "Extend the currently active region with mouse event EVENT."
  (interactive (pdf-view-interactive "@e"))
  (pdf-view-mouse-set-region
   event t pdf-view--have-rectangle-region))

(defun pdf-view-mouse-set-region-rectangle (event)
  "Like `pdf-view-mouse-set-region' but displays as a rectangle.

EVENT is the mouse event.

This is more useful for commands like
`pdf-view-extract-region-image'."
  (interactive (pdf-view-interactive "@e"))
  (pdf-view-mouse-set-region event nil t))

(defun pdf-view-display-region (&optional region rectangle-p selection-style)
  ;; TODO: write documentation!
  (unless region
    (pdf-view-assert-active-region)
    (setq region pdf-view-active-region))
  (let ((colors (pdf-util-face-colors
                 (if rectangle-p 'pdf-view-rectangle 'pdf-view-region)
                 (bound-and-true-p pdf-view-dark-minor-mode)))
        (page (car region))
        (width (car (pdf-view-image-size))))
    (pdf-view-display-image
     (pdf-view-create-image
         (if rectangle-p
             (pdf-info-renderpage-highlight
              page width nil
              `(,(car colors) ,(cdr colors) 0.35 ,@(cdr region)))
           (pdf-info-renderpage-text-regions
            page width nil selection-style nil
            `(,(car colors) ,(cdr colors) ,@(cdr region))))
       :width width)
     page)))

(defun pdf-view-kill-ring-save ()
  "Copy the region to the `kill-ring'."
  (interactive (pdf-view-interactive nil))
  (pdf-view-assert-active-region)
  (let* ((txt (pdf-view-active-region-text)))
    (pdf-view-deactivate-region)
    (kill-new (mapconcat 'identity txt "\n"))))

(defun pdf-view-mark-whole-page ()
  "Mark the whole page."
  (interactive (pdf-view-interactive nil))
  (pdf-view-deactivate-region)
  (setq pdf-view-active-region
        (cons (pdf-view-current-page) (list (list 0 0 1 1))))
  (pdf-view--push-mark)
  (pdf-view-display-region))

(defun pdf-view-active-region-text ()
  "Return the text of the active region as a list of strings."
  (pdf-view-assert-active-region)
  (mapcar
   (lambda (edges)
     (pdf-info-gettext
      (car pdf-view-active-region)
      edges
      pdf-view-selection-style))
   (cdr pdf-view-active-region)))

(defun pdf-view-extract-region-image (regions &optional page size
                                              output-buffer no-display-p)
  ;; TODO: what is "resp."? Avoid contractions.
  "Create a PNG image of REGIONS.

REGIONS should have the same form as `pdf-view-active-region',
which see.  PAGE and SIZE are the page resp. base-size of the
image from which the image-regions will be created; they default
to `pdf-view-current-page' resp. `pdf-view-image-size'.

Put the image in OUTPUT-BUFFER, defaulting to \"*PDF region
image*\" and display it, unless NO-DISPLAY-P is non-nil.

In case of multiple regions, the resulting image is constructed
by joining them horizontally.  For this operation (and this only)
the `convert' program is used."

  (interactive
   (progn (pdf-view-assert-images)
          (list (if (pdf-view-active-region-p)
                    (pdf-view-active-region t)
                  `(,(pdf-view-current-page) (0 0 1 1))))))
  (unless page
    (setq page (car regions)))
  (unless size
    (setq size (pdf-view-image-size nil nil page)))
  (unless output-buffer
    (setq output-buffer (get-buffer-create "*PDF image*")))
  (let* ((images (mapcar (lambda (edges)
                           (let ((file (make-temp-file "pdf-view"))
                                 (coding-system-for-write 'binary))
                             (write-region
                              (pdf-info-renderpage
                               page (car size)
                               :crop-to edges)
                              nil file nil 'no-message)
                             file))
                         (cdr regions)))
         result)
    (unwind-protect
        (progn
          (if (= (length images) 1)
              (setq result (car images))
            (setq result (make-temp-file "pdf-view"))
            ;; Join the images horizontally with a gap of 10 pixel.
            (pdf-util-convert
             "-noop" ;; workaround limitations of this function
             result
             :commands `("("
                         ,@images
                         "-background" "white"
                         "-splice" "0x10+0+0"
                         ")"
                         "-gravity" "Center"
                         "-append"
                         "+gravity"
                         "-chop" "0x10+0+0")
             :apply '((0 0 0 0))))
          (with-current-buffer output-buffer
            (let ((inhibit-read-only t))
              (erase-buffer))
            (set-buffer-multibyte nil)
            (insert-file-contents-literally result)
            (image-mode)
            (unless no-display-p
              (pop-to-buffer (current-buffer)))))
      (dolist (f (cons result images))
        (when (file-exists-p f)
          (delete-file f))))))

(defun pdf-view-set-selection-style (&optional style)
  "Set `pdf-view-selection-style' to STYLE in the current buffer.

When called interactively or without an argument, cycle between
the selection styles."
  (interactive)
  (unless style
    (setq style (or (cadr (memq pdf-view-selection-style '(glyph word line)))
                    'glyph))
    (message "Setting selection style to `%s'." style))
  (pdf-view-deactivate-region)
  (setq-local pdf-view-selection-style style))


;; * ================================================================== *
;; * Bookmark + Register Integration
;; * ================================================================== *

(defvar pdf-view--bookmark-to-restore nil
  "Used to hold a bookmark that is still to be restored.")
(defun pdf-view-bookmark-make-record  (&optional no-page no-slice no-size no-origin)
  ;; TODO: add NO-PAGE, NO-SLICE, NO-SIZE, NO-ORIGIN to the docstring.
  "Create a bookmark PDF record.

The optional, boolean args exclude certain attributes."
  (or pdf-view--bookmark-to-restore
      (let ((win (car (cl-find-if #'window-live-p image-mode-winprops-alist
                                  :key #'car-safe))))
        (cons (buffer-name)
              (append (bookmark-make-record-default
                       nil t (point))
                      `(,(unless no-page
                           (cons 'page (pdf-view-current-page win)))
                        ,(unless no-slice
                           (cons 'slice (and win (pdf-view-current-slice win))))
                        ,(unless no-size
                           (cons 'size pdf-view-display-size))
                        ,(unless no-origin
                           (cons 'origin
                                 (and win
                                      (let* ((edges (pdf-util-image-displayed-edges
                                                     win (eq (window-buffer win) (current-buffer)))))
                                        (pdf-util-scale-pixel-to-relative
                                         (cons (car edges) (cadr edges)) nil
                                         (eq (current-buffer) (window-buffer)) win)))))
                        (handler . pdf-view-bookmark-jump-handler)))))))

;;;###autoload
(defun pdf-view-bookmark-jump-handler (bmk)
  "The bookmark handler-function interface for bookmark BMK.

See also `pdf-view-bookmark-make-record'."
  (let* ((file (bookmark-prop-get bmk 'filename))
         (buf (or (find-buffer-visiting file)
                  (find-file-noselect file)))
         (buf-chg-fns-p (boundp 'window-buffer-change-functions))
         (buf-win (get-buffer-window buf))
         ;; In a frame that cannot display images, such as the initial
         ;; frame of a daemon restoring a desktop, the page cannot be
         ;; drawn and its size, needed to restore the origin, is not
         ;; known.  Restore once the buffer shows in a window that can
         ;; display images.
         (hook (if (and buf-chg-fns-p
                        (or (not buf-win)
                            (not (display-images-p (window-frame buf-win)))))
                   'window-buffer-change-functions
                 'bookmark-after-jump-hook))
         (show-fn-sym (make-symbol "pdf-show-buffer-function")))
    (fset show-fn-sym
          (lambda (&optional win)
            (when (and (eq buf (current-buffer))
                       (display-images-p
                        (window-frame (or win
                                          (get-buffer-window buf 0)
                                          (selected-window)))))
              (with-selected-window
                  (or win
                      (get-buffer-window buf 0)
                      (selected-window))
                (remove-hook hook show-fn-sym buf-chg-fns-p)
                (unless (derived-mode-p 'pdf-view-mode)
                  (pdf-view-mode))
                (when-let* ((size (bookmark-prop-get
                                  pdf-view--bookmark-to-restore 'size)))
                  (setq-local pdf-view-display-size size))
                (when-let* ((slice (bookmark-prop-get
                                   pdf-view--bookmark-to-restore 'slice)))
                  (apply 'pdf-view-set-slice slice))
                (when-let* ((page (bookmark-prop-get
                                  pdf-view--bookmark-to-restore 'page))
                           ((numberp page)))
                  (pdf-view-goto-page page win))
                (when-let* ((origin (bookmark-prop-get
                                    pdf-view--bookmark-to-restore 'origin))
                           (size (pdf-view-image-size t win)))
                  (image-set-window-hscroll
                   (round (/ (* (car origin) (car size))
                             (frame-char-width))))
                  (image-set-window-vscroll
                   (round (/ (* (cdr origin) (cdr size))
                             (if pdf-view-have-image-mode-pixel-vscroll
                                 1
                               (frame-char-height))))))
                (setq-local pdf-view--bookmark-to-restore nil)))))
    (set-buffer buf)
    (setq-local pdf-view--bookmark-to-restore bmk)
    (add-hook hook show-fn-sym nil buf-chg-fns-p)))

(defun pdf-view-bookmark-jump (bmk)
  "Switch to bookmark BMK.

This function is like `bookmark-jump', but it always uses the
selected window for display and does not run any hooks.  Also, it
works only with bookmarks created by
`pdf-view-bookmark-make-record'."

  (let* ((file (bookmark-prop-get bmk 'filename))
         (buffer (or (find-buffer-visiting file)
                     (find-file-noselect file))))
    (switch-to-buffer buffer)
    (let (bookmark-after-jump-hook)
      (pdf-view-bookmark-jump-handler bmk)
      (run-hooks 'bookmark-after-jump-hook))))

;; Register support using cl-defstruct (replaces obsolete registerv-make)
(cl-defstruct (pdf-view-register
               (:constructor nil)
               (:constructor pdf-view-register--make (bookmark))
               (:copier nil))
  "A PDF position register entry."
  bookmark)

(cl-defmethod register-val-jump-to ((val pdf-view-register) _arg)
  "Jump to the PDF position stored in VAL."
  (pdf-view-bookmark-jump (pdf-view-register-bookmark val)))

(cl-defmethod register-val-describe ((val pdf-view-register) _verbose)
  "Print a description of the PDF position stored in VAL."
  (let* ((bmk (pdf-view-register-bookmark val))
         (file (bookmark-prop-get bmk 'filename))
         (buffer (find-buffer-visiting file))
         (page (bookmark-prop-get bmk 'page))
         (origin (bookmark-prop-get bmk 'origin)))
    (princ (format "PDF position: %s, page %d, %d%%"
                   (if buffer
                       (buffer-name buffer)
                     file)
                   (or page 1)
                   (if origin
                       (round (* 100 (cdr origin)))
                     0)))))

(cl-defmethod register-val-insert ((val pdf-view-register))
  "Insert the PDF bookmark stored in VAL."
  (insert (format "%S" (pdf-view-register-bookmark val))))

(defun pdf-view-registerv-make ()
  "Create a PDF register entry of the current position."
  (pdf-view-register--make
   (pdf-view-bookmark-make-record nil t t)))

(defmacro pdf-view-with-register-alist (&rest body)
  "Setup the proper binding for `register-alist' in BODY.

This macro may not work as desired when it is nested.  See also
`pdf-view-use-dedicated-register'."
  (declare (debug t) (indent 0))
  (let ((dedicated-p (make-symbol "dedicated-p")))
    `(let* ((,dedicated-p pdf-view-use-dedicated-register)
            (register-alist
             (if ,dedicated-p
                 pdf-view-register-alist
               register-alist)))
       (unwind-protect
           (progn ,@body)
         (when ,dedicated-p
           (setq pdf-view-register-alist register-alist))))))

(defun pdf-view-position-to-register (register)
  "Store current PDF position in register REGISTER.

See also `point-to-register'."
  (interactive
   (progn (pdf-view-assert-images)
          (list (pdf-view-with-register-alist
                 (register-read-with-preview "Position to register: ")))))
  (pdf-view-with-register-alist
    (set-register register (pdf-view-registerv-make))))

(defun pdf-view-jump-to-register (register &optional delete return-register)
  ;; TODO: add RETURN-REGISTER to the docstring.
  "Move point to a position stored in a REGISTER.

Optional parameter DELETE is defined as in `jump-to-register'."
  (interactive
   (progn (pdf-view-assert-images)
          (pdf-view-with-register-alist
           (list
            (register-read-with-preview "Jump to register: ")
            current-prefix-arg
            (and (or pdf-view-use-dedicated-register
                     (local-variable-p 'register-alist))
                 (characterp last-command-event)
                 last-command-event)))))
  (pdf-view-with-register-alist
    (let ((return-pos (and return-register
                           (pdf-view-registerv-make))))
      (jump-to-register register delete)
      (when return-register
        (set-register return-register return-pos)))))

(provide 'pdf-view)

;;; pdf-view.el ends here
