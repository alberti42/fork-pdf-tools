;;; pdf-roll.el --- Add continuous scroll. -*- lexical-binding: t -*-

;; Copyright (C) 2013, 2014  Andreas Politz

;; Author: Daniel Nicolai <dalanicolai@gmail.com>
;; Keywords: files, multimedia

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
;;

;;; Code:
(require 'pdf-view)

(put 'pdf-roll 'display '(space :width 25 :height 1000))
(put 'pdf-roll 'evaporate t)
(put 'pdf-roll-margin 'evaporate t)
(put 'pdf-roll-text-terminal 'evaporate t)
(put 'pdf-roll-text-terminal 'display
     "PDF preview is not supported in a text terminal.")

;;; Custom Variables
(defgroup pdf-roll nil
  "Image roll configurations."
  :group 'pdf-view)

(defface pdf-roll-default `((t :font ,(font-spec :family "monospace" :size 1)))
  "Default face for image roll documents.")

(defcustom pdf-roll-vertical-margin 2
  "Vertical margin between images in pixels, i.e. page separation height."
  :type 'integer)

(defcustom pdf-roll-margin-color "gray"
  "Background color of overlay, i.e. page separation color."
  :type 'color
  :set (lambda (sym color)
         (set-default sym color)
         (put 'pdf-roll-margin 'face `(:background ,color))))

;;; Variables
(defvar pdf-roll--state nil
  "Local variable that tracks window, point and vscroll to handle changes.")

(defvar pdf-view-single-page-mode)

(defvar pdf-roll--window-images-p-function
  (lambda (window) (display-images-p (window-frame window)))
  "Function of a window that returns non-nil if it can display images.
The tests run in batch, where no window can, and set it to a function
that always returns t.")

(defun pdf-roll-window-images-p (window)
  "Return non-nil if WINDOW can display the images of the pages.
A window of a text terminal cannot."
  (funcall pdf-roll--window-images-p-function window))

(defvar pdf-roll--delay-revert nil
  "Non-nil while a page render is waiting on the epdfinfo process.
`pdf-roll-initialize' postpones its work while this is set.")

;;; Utility Macros and functions
(defsubst pdf-roll-page-to-pos (page)
  "Get the buffer position displaing PAGE."
  (- (* 4 page) 3))

(defun pdf-roll--own-overlay-p (overlay)
  "Return non-nil if OVERLAY is a page or margin overlay of `pdf-roll'."
  (memq (overlay-get overlay 'category) '(pdf-roll pdf-roll-margin)))

(defun pdf-roll--pos-overlay (pos window category)
  "Return the overlay with CATEGORY for WINDOW at POS.
CATEGORY is one of the categories `pdf-roll-new-window-function' gives the
overlays it creates, and is what tells them apart from other overlays at the
same position.  The `window' property alone does not: Emacs puts it on the
region highlight too (see `redisplay--highlight-overlay-function')."
  (cl-find-if (lambda (ov)
                (and (eq (overlay-get ov 'category) category)
                     (eq (overlay-get ov 'window) window)))
              (overlays-at pos)))

(defun pdf-roll-page-overlay (&optional page window)
  "Return overlay displaying PAGE in WINDOW."
  (pdf-roll--pos-overlay
   (pdf-roll-page-to-pos (or page (pdf-roll-page-at-current-pos)))
   (or window (selected-window)) 'pdf-roll))

(defun pdf-roll-page-at-current-pos ()
  "Page at point."
  (if (cl-oddp (point))
      (/ (+ (point) 3) 4)
    (error "No page is displayed at current position (%s)" (point))))

(defun pdf-roll-window-start (window)
  "Return the position `pdf-roll' puts at the top of WINDOW.
`window-start' answers the same question, but only until the first scroll of
a command.  `pdf-roll-scroll-forward' and `pdf-roll-scroll-backward' record
where they arrived in `pdf-view-current-page' and leave `window-start' to
`pdf-roll-pre-redisplay', which runs once per redisplay.  So a command that
scrolls more than once, such as a key bound to several scrolls, would read a
`window-start' that still names the page it started on, and undo the page
change the scroll before it made."
  (pdf-roll-page-to-pos (pdf-view-current-page window)))

(defun pdf-roll-set-vscroll (vscroll win)
  "Set vscroll to VSCROLL in window WIN."
  (image-mode-winprops win t)
  (image-mode-window-put 'vscroll vscroll win)
  (set-window-vscroll win vscroll t))

;;; Displaying/Undisplaying pages
(defun pdf-roll-maybe-slice-image (image &optional window inhibit-slice-p)
  "Return a sliced IMAGE if `pdf-view-current-slice' in WINDOW is non-nil.
If INHIBIT-SLICE-P is non-nil, disregard `pdf-view-current-slice'."
  (if-let* ((slice (pdf-view-current-slice window))
            ((not inhibit-slice-p)))
      (list (cons 'slice
                  (pdf-util-scale slice (image-size image t) 'round))
            image)
    image))

(defun pdf-roll-display-image (image page &optional window inhibit-slice-p)
  "Display IMAGE for PAGE in WINDOW.
If INHIBIT-SLICE-P is non-nil, disregard `pdf-view-current-slice'."
  (let ((image (pdf-roll-maybe-slice-image image window inhibit-slice-p)))
    (pdf-roll--display page window image (image-display-size image t))))

(defun pdf-roll-display-placeholder (page window)
  "Display a blank placeholder of the size of PAGE in WINDOW.
It stands for the page until `pdf-view-request-page' has it drawn."
  (let ((size (pdf-view-displayed-page-size page window)))
    (pdf-roll--display page window
                       `(space :width (,(car size)) :height (,(cdr size)))
                       size)))

(defun pdf-roll-reshape-image (display page window)
  "Show the image of DISPLAY on PAGE in WINDOW at the size the page is to have.

DISPLAY is what the page shows, the image or a slice of it.  The image
data is given the width, height, rotation and slice the page has now;
Emacs rotates, slices and scales it.  A rotation, and a slice at the
same width, come out as the page will be drawn; a zoom comes out scaled,
and a page whose size changed in a revert stretched, until the page is
drawn anew.  The image has no map: its hotspots were computed for the
old geometry.  Without image data, the page shows a placeholder."
  (let ((data (image-property (if (eq (car-safe display) 'image)
                                  display
                                (assq 'image display))
                              :data))
        (size (pdf-view-desired-image-size page window)))
    (if data
        (pdf-roll-display-image
         (pdf-view-create-image data
           :width (car size)
           :height (cdr size)
           :rotation (or pdf-view--current-rotation 0)
           :pointer 'arrow)
         page window)
      (pdf-roll-display-placeholder page window))))

(defun pdf-roll--display (page window display size)
  "Put DISPLAY, of SIZE in pixels, on the overlay of PAGE in WINDOW.
Center it, and give the margin below it the same width.  Return the
height."
  (let* ((overlay (pdf-roll-page-overlay page window))
         (margin-pos (+ (pdf-roll-page-to-pos page) 2))
         (margin-overlay (pdf-roll--pos-overlay margin-pos window 'pdf-roll-margin))
         (offset (when (> (window-width window t) (car size))
                   `(space :width (,(/ (- (window-width window t) (car size)) 2))))))
    ;; The overlays may be gone.  `revert-buffer' replaces the buffer text
    ;; before `pdf-roll-initialize' is reached, and a page overlay has
    ;; `evaporate' set, so the replacement collapses it -- postponing
    ;; `pdf-roll-initialize' postpones the rebuild, not this.  The revert
    ;; changed the buffer, so a redisplay follows that draws PAGE again; skip
    ;; it here rather than write to an overlay that is no longer there.
    (when overlay
      (overlay-put overlay 'pdf-view-generation pdf-view--document-generation)
      (overlay-put overlay 'pdf-view-width
                   (car (pdf-view-desired-image-size page window)))
      (overlay-put overlay 'display display)
      (overlay-put overlay 'line-prefix offset))
    (when margin-overlay
      (overlay-put margin-overlay 'display `(space :width (,(car size)) :height (,pdf-roll-vertical-margin)))
      (overlay-put margin-overlay 'line-prefix offset))
    (cdr size)))

(defun pdf-roll-display-page (page window &optional force)
  "Display PAGE in WINDOW and return its height in pixels.
With FORCE non-nil display fetch page again even if it is already displayed.
The height is computed by `pdf-view-displayed-page-size', not measured
on the image, so it does not depend on the image being there."
  ;; `pdf-roll-pre-redisplay' binds this as well, over the whole redisplay
  ;; pass.  It is bound here too because `pdf-roll-scroll-forward' and
  ;; `pdf-roll-scroll-backward' render as they walk from page to page, and run
  ;; as commands rather than as part of redisplay.
  (let* ((pdf-roll--delay-revert t)
         (overlay (pdf-roll-page-overlay page window))
         (display (and overlay (overlay-get overlay 'display))))
    (when (or force (not display) (eq (car display) 'space))
      (if pdf-view-render-asynchronously
          (progn
            ;; A page that shows an image keeps it until the new one comes,
            ;; and FORCE says it is out of date, whatever it was drawn for.
            ;; An image of another size would put the window somewhere the
            ;; layout does not expect, so it is shown at the size the page
            ;; is to have, as `pdf-roll-reshape-image' makes it.
            (if (pdf-view-page-displayed-p window page)
                (progn
                  (unless (equal (image-display-size display t)
                                 (pdf-view-displayed-page-size page window))
                    (pdf-roll-reshape-image display page window))
                  (when force (overlay-put overlay 'pdf-view-width nil)))
              (pdf-roll-display-placeholder page window))
            (pdf-view-request-page page window))
        (pdf-roll-display-image (pdf-view-create-page page window) page window)))
    (cdr (pdf-view-displayed-page-size page window))))

(defun pdf-roll-display-pages (page &optional window force)
  "Display pages to fill the WINDOW starting from PAGE.
If FORCE is non-nill redisplay a page even if it is already displayed.
With `pdf-view-single-page-mode', display PAGE alone."
  (if pdf-view-single-page-mode
      (pdf-view-single-page--display page window force)
    (pdf-roll--display-pages page window force)))

(defun pdf-roll--display-pages (page window force)
  "Display pages to fill the WINDOW starting from PAGE.
FORCE is as in `pdf-roll-display-pages'."
  (let (displayed
        (available-height (window-pixel-height window)))
    (let ((vscroll (image-mode-window-get 'vscroll window))
          (im-height (pdf-roll-display-page page window force)))
      (pdf-roll-set-vscroll (min vscroll (1- im-height)) window)
      (cl-callf - available-height (- im-height (window-vscroll window t))))
    (push page displayed)
    (while (and (> available-height 0) (< page (pdf-cache-number-of-pages)))
      (cl-callf - available-height (pdf-roll-display-page (cl-incf page) window force))
      (push page displayed))
    ;; store displayed images for determining which images to update when update
    ;; is triggered
    (cl-callf cl-union (image-mode-window-get 'displayed-pages window) displayed)
    displayed))

(defun pdf-roll-undisplay-pages (pages &optional window)
  "Undisplay PAGES from WINDOW.
Replaces the image of each page with its placeholder."
  (dolist (page pages)
    ;; A page that is on the list but has no overlay is one the document no
    ;; longer has: PAGES comes from the `displayed-pages' of WINDOW, which
    ;; outlives the overlays `pdf-roll-initialize' recreates on a revert.
    (pdf-view-withdraw-page-request page window)
    (let ((overlay (pdf-roll-page-overlay page window)))
      (when overlay
        (pdf-roll-display-placeholder page window)))))

(defun pdf-roll--display-placeholders (window)
  "Put its placeholder on every page of WINDOW, and the margins below.
Then a page not drawn yet takes its size, and a scroll that reaches it
before it is drawn shows no text of the buffer."
  (dotimes (i (pdf-cache-number-of-pages))
    (pdf-roll-display-placeholder (1+ i) window)))

;;; State Management
(defun pdf-roll-new-window-function (&optional win)
  "Set up window WIN to show the pages of the buffer.
If the buffer does not hold the text of `pdf-roll' yet, erase it and
insert a space for each page and for the margin below it, with a
newline after each space but the last.  This text is the same for every
window.  Then give WIN its own overlays on it: if WIN can display
images, an overlay for each page and each margin; if not, as in a text
terminal, one overlay over the whole buffer that says the preview is
not supported.  Delete the overlays of the windows no longer live."
  (setq win (or (and (windowp win) win) (selected-window)))
  (unless (get-text-property 1 'pdf-roll-text)
    (let ((pages (pdf-cache-number-of-pages))
          (inhibit-read-only t))
      (erase-buffer)
      (setq pdf-roll--state (list t))
      (dotimes (_ (* 2 pages))
        (insert (propertize " " 'pdf-roll-text t) "\n"))
      (delete-char -1)
      (set-buffer-modified-p nil)))
  (cond
   ((not (pdf-roll-window-images-p win))
    (unless (pdf-roll--pos-overlay 1 win 'pdf-roll-text-terminal)
      (let ((o (make-overlay (point-min) (point-max))))
        (overlay-put o 'category 'pdf-roll-text-terminal)
        (overlay-put o 'window win))
      ;; An entry in the state, so that the overlay is deleted with the
      ;; window, below.
      (setf (alist-get win pdf-roll--state) nil)
      (pdf-roll--delete-dead-window-overlays)))
   ((not (pdf-roll-page-overlay 1 win))
    (dotimes (i (/ (1+ (buffer-size)) 2))
      (let ((o (make-overlay (1+ (* 2 i)) (+ 2 (* 2 i)))))
        (overlay-put o 'category (if (eq 0 (mod i 2)) 'pdf-roll 'pdf-roll-margin))
        (overlay-put o 'window win)))
    (pdf-roll--delete-dead-window-overlays)
    (pdf-roll--display-placeholders win)))
  ;; initial `pdf-roll-redisplay' needs to know which page(s) to display
  (cl-callf or (pdf-view-current-page win) 1)
  (cl-callf or (image-mode-window-get 'vscroll win) 0))

(defun pdf-roll--delete-dead-window-overlays ()
  "Delete the overlays of the windows in the state that are no longer live.
Remove those windows from the state."
  (dolist (win-st pdf-roll--state)
    (when-let* ((win-old (car-safe win-st))
                ((not (window-live-p win-old))))
      (remove-overlays (point-min) (point-max) 'window win-old)))
  (cl-callf2 cl-delete-if-not #'window-live-p pdf-roll--state :key #'car-safe))

(defun pdf-roll-redisplay (&optional window)
  "Analogue of `pdf-view-redisplay' for WINDOW.
If WINDOW is t, redisplay every window showing the current buffer, and
have every other window that has shown it draw its pages anew when it
shows the buffer again."
  ;; Such a window keeps its state, and would find it unchanged.
  (when (eq window t)
    (dolist (win-st pdf-roll--state)
      (when (consp win-st)
        (setcdr win-st nil))))
  (dolist (win (cond ((eq window t) (get-buffer-window-list nil nil t))
                     ((windowp window) (list window))
                     (t (list (selected-window)))))
    (when (pdf-roll-page-overlay 1 win)
      (setf (alist-get win pdf-roll--state) nil)
      (force-window-update win))))

(defun pdf-roll--limit-hscroll (window pages)
  "Keep the hscroll of WINDOW within the widest of PAGES.
A page that fits the window, after fit-width or a zoom out, is not
scrolled at all."
  (let ((limit (ceiling (max 0 (- (apply #'max 0 (mapcar (lambda (page)
                                                            (car (pdf-view-displayed-page-size
                                                                  page window)))
                                                          pages))
                                  (window-body-width window t)))
                        (frame-char-width (window-frame window)))))
    (when (> (window-hscroll window) limit)
      (image-mode-window-put 'hscroll limit window)
      (set-window-hscroll window limit))))

(defun pdf-roll-pre-redisplay (win)
  "Handle modifications to the state in window WIN.
It should be added to `pre-redisplay-functions' buffer locally.
A window that cannot display images, as in a text terminal, shows the
message of `pdf-roll-new-window-function' at the top, and draws no page."
  (if (pdf-roll-window-images-p win)
      (pdf-roll--pre-redisplay-pages win)
    (with-demoted-errors "Error in image roll pre-redisplay: %S"
      (pdf-roll-new-window-function win)
      (set-window-vscroll win 0 t)
      (set-window-start win (point-min) t)
      (set-window-point win (point-min)))))

(defun pdf-roll--pre-redisplay-pages (win)
  "Draw the pages window WIN shows, for `pdf-roll-pre-redisplay'."
  (with-demoted-errors "Error in image roll pre-redisplay: %S"
    (unless (pdf-roll-page-overlay 1 win)
      (pdf-roll-new-window-function win))
    (let* ((pdf-roll--delay-revert t)
           (state (alist-get win pdf-roll--state))
           (page (pdf-view-current-page win))
           (height (window-pixel-height win))
           (vscroll (image-mode-window-get 'vscroll win))
           (size-changed (not (and (eq height (nth 1 state))
                                   (eq (window-pixel-width win) (nth 2 state)))))
           (page-changed (not (eq page (nth 0 state))))
           (vscroll-changed (not (eq vscroll (nth 3 state))))
           (start (pdf-roll-page-to-pos page)))
      (when pdf-view-single-page-mode
        (pdf-view-single-page--hide win page))
      (set-window-vscroll win vscroll t)
      (set-window-hscroll win (or (image-mode-window-get 'hscroll win) 0))
      (set-window-start win start t)
      ;; With NOFORCE, redisplay picks another start when point is not
      ;; visible from this one, and point is set below only when the
      ;; state has changed.  A window configuration saved before a
      ;; revert brings point back at 1, where its markers collapsed, so
      ;; the window would show the placeholder of page 1.
      (unless (<= start (window-point win) (+ start 3))
        (set-window-point win start))
      (setq disable-point-adjustment t)
      (when (or size-changed page-changed vscroll-changed)
        (let ((old (image-mode-window-get 'displayed-pages win))
              (new (pdf-roll-display-pages page win size-changed)))
          ;; If images/pages are small enough (or after jumps), there
          ;; might be multiple image that need to get updated
          (pdf-roll-undisplay-pages (cl-set-difference old new) win)
          (image-mode-window-put 'displayed-pages new win)
          (pdf-roll--limit-hscroll win new)
          (set-window-point win (+ start
                                   (if (pos-visible-in-window-p (+ 2 start) win) 2 0))))
        ;; Remember the state only if the pages were really drawn.  A revert
        ;; that landed while `pdf-roll-display-pages' waited on the server
        ;; took WIN's overlays away, and the state would then tell the
        ;; redisplay that revert triggers that the pages are up to date,
        ;; leaving the window on an empty buffer.
        (when (pdf-roll-page-overlay 1 win)
          (setf (alist-get win pdf-roll--state)
                `(,page ,height ,(window-pixel-width win) ,vscroll nil)))
        (when page-changed (run-hooks 'pdf-view-after-change-page-hook))))))

;;; Page navigation commands
(defun pdf-roll-goto-page-start ()
  "Go to the start of the first displayed page."
  (interactive)
  (pdf-roll-set-vscroll 0 nil))

(defun pdf-roll-goto-page (page &optional window)
  "Go to PAGE in WINDOW."
  (interactive
   (list (if current-prefix-arg
             (prefix-numeric-value current-prefix-arg)
           (read-number "Page: "))))
  (unless (and (>= page 1)
               (<= page (pdf-cache-number-of-pages)))
    (error "No such page: %d" page))
  (setf (pdf-view-current-page window) page)
  (pdf-roll-set-vscroll 0 window))

(defun pdf-roll-next-page (&optional n)
  "Go to next page or next Nth page."
  (interactive "p")
  (pdf-roll-goto-page (+ (pdf-roll-page-at-current-pos) n)))

(defun pdf-roll-previous-page (&optional n)
  "Go to previous page or previous Nth page."
  (interactive "p")
  (pdf-roll-next-page (- n)))

;;; Scrolling Commands
(defun pdf-roll-scroll-forward (&optional n window pixels)
  "Scroll image N lines forward in WINDOW.
Line height is determined by `frame-char-height'. When N is negative
scroll backward instead. With a prefix arg N is its numeric value.

If PIXELS is non-nil N is number of pixels instead of lines."
  (interactive (list (prefix-numeric-value current-prefix-arg)))
  (setq n (or n 1))
  (setq window (or window (selected-window)))
  (if (> 0 n)
      (pdf-roll-scroll-backward (- n) window pixels)
    (setq n (* n (if pixels 1 (frame-char-height))))
    (let ((pos (goto-char (pdf-roll-window-start window))))
      (while (let* ((data (pos-visible-in-window-p (point) window t))
                    (occupied-pixels (cond ((nth 2 data) (nth 4 data))
                                           (data (line-pixel-height))
                                           (t (pdf-roll-display-page
                                               (pdf-roll-page-at-current-pos) window)))))
               (if (eq (point) (- (point-max) 3))
                   (prog1 nil
                     (setq n (min n (max 0 (- occupied-pixels (/ (window-text-height window t) 2)))))
                     (message "End of buffer"))
                 (when (>= n occupied-pixels)
                   (cl-decf n occupied-pixels))))
        (forward-char 4))
      (setf (pdf-view-current-page window) (pdf-roll-page-at-current-pos))
      (pdf-roll-set-vscroll (+ (if (eq pos (point)) (window-vscroll window t) 0) n)
                            window))))

(defun pdf-roll-scroll-backward (&optional n window pixels)
  "Scroll image N lines backwards in WINDOW.
Line height is determined by `frame-char-height'. When N is negative
scroll forward instead. With a prefix arg N is its numeric value.

If PIXELS is non-nil N is number of pixels instead of lines."
  (interactive (list (prefix-numeric-value current-prefix-arg)))
  (setq n (or n 1))
  (setq window (or window (selected-window)))
  (if (> 0 n)
      (pdf-roll-scroll-forward (- n) window pixels)
    (setq n (* n (if pixels 1 (frame-char-height))))
    (goto-char (pdf-roll-window-start window))
    ;; How much of the page at the top the window already shows past.  That is
    ;; the vscroll; reading it back from `pos-visible-in-window-p' would measure
    ;; it against `window-start', which is not updated yet (see
    ;; `pdf-roll-window-start').
    (let ((pixels-top (window-vscroll window t)))
      (if (< n pixels-top)
          (pdf-roll-set-vscroll (- (window-vscroll window t) n)
                                  window)
        (cl-decf n pixels-top)
        (while (and (if (bobp)
                        (prog1 nil (message "Beginning of buffer."))
                      t)
                    (progn (forward-char -4)
                           (pdf-roll-display-page
                            (pdf-roll-page-at-current-pos) window)
                           (cl-decf n (line-pixel-height)))
                    (> n 0)))
        ;; N is still positive when the loop stopped at the first page, which
        ;; means the scroll asked for more pixels than the document has left.
        ;; The top of page one is the limit.
        (pdf-roll-set-vscroll (max 0 (- n)) window)))
    (setf (pdf-view-current-page window) (pdf-roll-page-at-current-pos))))

(defun pdf-roll-scroll-screen-forward (&optional arg)
  "Scroll forward by (almost) ARG many full screens."
  (interactive "p")
  (pdf-roll-scroll-forward
   (- (* (window-text-height nil t) arg) (* next-screen-context-lines (frame-char-height)))
   nil t))

(defun pdf-roll-scroll-screen-backward (&optional arg)
  "Scroll backward by (almost) ARG many full screens."
  (interactive "p")
  (pdf-roll-scroll-backward
   (- (* (window-text-height nil t) arg) (* next-screen-context-lines (frame-char-height)))
   nil t))

;;; Wheel

(defvar-local pdf-roll--wheel-remainder 0
  "Pixels of wheel motion not scrolled yet, positive downward.
See `pdf-roll-wheel-scroll'.")

(defun pdf-roll--wheel-pixels (event)
  "Return how many pixels EVENT asks to scroll, positive downward.
A trackpad reports a pixel delta; a mouse wheel, only a count of lines."
  (let ((down (eq (event-basic-type event) 'wheel-down))
        (delta (cdr-safe (nth 4 event)))
        (lines (or (nth 3 event) 1)))
    (* (if down 1 -1)
       (if (numberp delta)
           (abs delta)
         (* (max 1 lines) (frame-char-height))))))

(defun pdf-roll-wheel-scroll (event)
  "Scroll the window under the wheel EVENT.

With `pixel-scroll-precision-mode', scroll by the pixels EVENT reports,
so that a trackpad scrolls smoothly, the momentum macOS sends after a
flick included.  Without it, scroll by whole lines: the pixels of
successive events of one gesture add up, and the page moves each time
they make a line, so that a gentle gesture, which macOS reports as no
line at all, still scrolls.  In `pdf-view-single-page-mode' the page
turns at its bottom and top as `pdf-view-turn-page-at-top-and-bottom'
says."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (with-selected-window (if (windowp window) window (selected-window))
      (let* ((pixels (pdf-roll--wheel-pixels event))
             (step
              (if (bound-and-true-p pixel-scroll-precision-mode)
                  (round pixels)
                (let ((line (frame-char-height)))
                  ;; A new gesture, or a change of direction, starts the
                  ;; count anew.
                  (unless (and (eq last-command 'pdf-roll-wheel-scroll)
                               (>= (* pixels pdf-roll--wheel-remainder) 0))
                    (setq pdf-roll--wheel-remainder 0))
                  (cl-incf pdf-roll--wheel-remainder pixels)
                  (let ((whole (* line (truncate pdf-roll--wheel-remainder line))))
                    (cl-decf pdf-roll--wheel-remainder whole)
                    whole)))))
        (cond ((zerop step))
              (pdf-view-single-page-mode
               (pdf-view-single-page--scroll step pdf-view-turn-page-at-top-and-bottom))
              ((> step 0) (pdf-roll-scroll-forward step nil t))
              (t (pdf-roll-scroll-backward (- step) nil t)))))))

(defvar pdf-roll--wheel-keymap
  (let ((map (make-sparse-keymap)))
    (dolist (prefix '(nil mode-line header-line left-margin right-margin
                          left-fringe right-fringe))
      (dolist (event '(wheel-up wheel-down))
        (define-key map (vconcat (and prefix (list prefix)) (list event))
                    #'pdf-roll-wheel-scroll))
      ;; Emacs's simulated momentum, which scrolls through
      ;; `pixel-scroll-precision'; macOS sends its own as wheel events.
      (define-key map (vconcat (and prefix (list prefix)) [touch-end]) #'ignore))
    (define-key map [next] #'pdf-view-page-down)
    (define-key map [prior] #'pdf-view-page-up)
    map)
  "The bindings of PDF buffers that `pixel-scroll-precision-mode' would take.
That mode binds the wheel, also over the mode line, the header line,
the margins and the fringes, `touch-end', and PageDown and PageUp.
`pdf-roll-setup' puts these bindings in
`minor-mode-overriding-map-alist', which outranks the keymaps of minor
modes.")

(defvar pdf-roll--wheel-keymap-active t
  "Always non-nil; it keys `pdf-roll--wheel-keymap'.
An entry in `minor-mode-overriding-map-alist' replaces the whole keymap
of the mode it names, so the entry names this variable instead of
`pixel-scroll-precision-mode', whose other bindings stay.")

;;; Minor mode
(defun pdf-roll--forget-displayed-pages ()
  "Forget which pages each window on this buffer has displayed.
`image-mode-window-put' with no window argument reaches the selected window
only.  That is not necessarily a window showing this buffer -- after a revert
run from a process sentinel or a timer it is whatever happened to be selected
-- and it is never the other windows showing it, which are left naming pages
the buffer may no longer hold an overlay for."
  ;; `image-mode-window-put' can add the `t\' entry, so walk a copy.
  (dolist (winprops (copy-sequence image-mode-winprops-alist))
    (image-mode-window-put 'displayed-pages nil winprops)))

(defun pdf-roll-initialize (&rest _args)
  "Make the page and margin overlays of the buffer anew.
`pdf-roll-revert-buffer' calls it too, when the number of pages changed."
  (if pdf-roll--delay-revert
      ;; The timer has to be given the buffer: it runs with whatever buffer
      ;; happens to be current when it fires, and the work below erases the
      ;; current one.
      (let ((buffer (current-buffer)))
        (run-at-time 0 nil
                     (lambda ()
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (pdf-roll-initialize))))))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (remove-overlays))
    (pdf-roll--forget-displayed-pages)
    (pdf-roll-new-window-function)))

(defun pdf-roll-revert-buffer (&optional _ignore-auto noconfirm)
  "Revert the buffer from its file, leaving the buffer text alone.

NOCONFIRM is as in `revert-buffer'.  The buffer text is a space for
each page and its margin, holding their overlays; inserting the file
there, as `revert-buffer--default' does, would collapse the overlays and
the pages on them.  Instead the document is closed and opened again, and
if it has as many pages as before, every page keeps showing what it
showed until it is drawn anew (see `pdf-view-request-page').  Clicks on
it do nothing until then (see `pdf-view-page-stale-p').  If the number
of pages changed, the overlays are made anew with
`pdf-roll-initialize'.

`revert-buffer' leaves `before-revert-hook' and `after-revert-hook' to
the revert function, so they are run here."
  (let ((file-name (buffer-file-name)))
    (when (or noconfirm
              (and (not (buffer-modified-p))
                   (cl-some (lambda (regexp) (string-match-p regexp file-name))
                            revert-without-query))
              (yes-or-no-p (format "Revert buffer from file %s? " file-name)))
      (run-hooks 'before-revert-hook)
      ;; The server reads a copy of the file, made when the buffer visits it,
      ;; if it cannot read the file itself: a remote, compressed or encrypted
      ;; file.
      (when pdf-view--buffer-file-name
        (let ((copy pdf-view--buffer-file-name))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (let ((coding-system-for-read 'binary))
              (insert-file-contents file-name))
            (write-region nil nil copy nil 'no-message))))
      (pdf-info-close)
      ;; The file the buffer visits holds the document again, and after
      ;; `write-file' or a rename that is a new name.
      (setq pdf-view--server-file-name (pdf-view-buffer-file-name))
      (pdf-view-decrypt-document)
      (pdf-view-read-mode-line-data)
      (pdf-cache-read-pagesizes)
      (set-visited-file-modtime)
      (set-buffer-modified-p nil)
      ;; Two characters, each with an overlay, for every page and its
      ;; margin, and a newline after each but the last.
      (if (eq (pdf-cache-number-of-pages) (/ (1+ (buffer-size)) 4))
          (pdf-roll-redisplay t)
        (pdf-roll-initialize))
      (run-hooks 'after-revert-hook)
      t)))

;;; Setup

(defun pdf-roll-setup ()
  "Set the current buffer up to have its pages drawn by pdf-roll.
`pdf-view-mode' calls this."
  (setq-local face-remapping-alist '((default . pdf-roll-default)))
  (setq-local mwheel-scroll-up-function #'pdf-roll-scroll-forward)
  (setq-local mwheel-scroll-down-function #'pdf-roll-scroll-backward)
  (remove-hook 'window-configuration-change-hook 'image-mode-reapply-winprops t)
  (add-hook 'pre-redisplay-functions 'pdf-roll-pre-redisplay nil t)
  (add-hook 'pdf-roll-after-change-page-hook 'pdf-history-before-change-page-hook nil t)
  (make-local-variable 'pdf-roll--state)
  (setq-local minor-mode-overriding-map-alist
              (cons (cons 'pdf-roll--wheel-keymap-active pdf-roll--wheel-keymap)
                    minor-mode-overriding-map-alist))
  (when (local-variable-p 'pixel-scroll-precision-mode)
    (kill-local-variable 'pixel-scroll-precision-mode)
    (kill-local-variable 'mwheel-coalesce-scroll-events))
  (pdf-roll-initialize))

(defvar pdf-roll--obsolete-mode-warned nil
  "Non-nil once `pdf-view-roll-minor-mode' has warned in this session.")

(defun pdf-view-roll-minor-mode (&optional _arg)
  "Obsolete: continuous scrolling is what `pdf-view-mode' does.
This only warns, once per session.  For one page at a time, use
`pdf-view-single-page-mode'.  _ARG is ignored."
  (interactive)
  (unless pdf-roll--obsolete-mode-warned
    (setq pdf-roll--obsolete-mode-warned t)
    (display-warning
     'pdf-tools
     "`pdf-view-roll-minor-mode' is obsolete and does nothing: `pdf-view-mode' scrolls continuously.  For one page at a time, use `pdf-view-single-page-mode'.")))
(make-obsolete 'pdf-view-roll-minor-mode
               "`pdf-view-mode' scrolls continuously; see `pdf-view-single-page-mode'."
               "2.0.0")

;;; Single page

(defvar-local pdf-view-single-page--overlays nil
  "For each window, the overlays hiding what is before and after its page.
An alist from window to (BEFORE . AFTER).")

(defun pdf-view-single-page--hide (window page)
  "Hide every page but PAGE, and every margin, in WINDOW."
  (let ((pos (pdf-roll-page-to-pos page))
        (pair (alist-get window pdf-view-single-page--overlays)))
    (unless (and pair (overlay-buffer (car pair)) (overlay-buffer (cdr pair)))
      (setq pair (cons (make-overlay 1 1) (make-overlay 1 1)))
      (dolist (overlay (list (car pair) (cdr pair)))
        (overlay-put overlay 'pdf-view-single-page t)
        (overlay-put overlay 'window window)
        (overlay-put overlay 'invisible t))
      (setf (alist-get window pdf-view-single-page--overlays) pair))
    (move-overlay (car pair) (point-min) pos)
    (move-overlay (cdr pair) (min (1+ pos) (point-max)) (point-max))))

(defun pdf-view-single-page--show-all ()
  "Delete the overlays of `pdf-view-single-page--hide'."
  (remove-overlays (point-min) (point-max) 'pdf-view-single-page t)
  (setq pdf-view-single-page--overlays nil))

(defun pdf-view-single-page--bottom (page window)
  "Return the largest vscroll of WINDOW on PAGE: its bottom in view."
  (max 0 (- (cdr (pdf-view-displayed-page-size page window))
            (window-text-height window t))))

(defun pdf-view-single-page--display (page window force)
  "Display PAGE alone in WINDOW, its vscroll kept within the page.
FORCE is as in `pdf-roll-display-pages'.  Return the list of the pages
displayed."
  (pdf-roll-display-page page window force)
  (pdf-roll-set-vscroll (min (or (image-mode-window-get 'vscroll window) 0)
                             (pdf-view-single-page--bottom page window))
                        window)
  (image-mode-window-put 'displayed-pages (list page) window)
  (list page))

(defun pdf-view-single-page--scroll (pixels turn)
  "Scroll the selected window by PIXELS within its page, down if positive.
If TURN is non-nil, scrolling down at the bottom of the page shows the
next page from its top, and scrolling up at the top the previous page
from its bottom, as outside roll mode.  At fit-height and fit-page,
where the whole page is in view, any scroll turns the page."
  (let* ((window (selected-window))
         (page (pdf-view-current-page window))
         (bottom (pdf-view-single-page--bottom page window))
         (vscroll (min bottom (or (image-mode-window-get 'vscroll window) 0)))
         (whole (memq pdf-view-display-size '(fit-height fit-page))))
    (cond
     ((> pixels 0)
      (if (and turn (or whole (>= vscroll bottom)))
          (if (< page (pdf-cache-number-of-pages))
              (pdf-view-goto-page (1+ page) window)
            (message "End of document"))
        (pdf-roll-set-vscroll (min bottom (+ vscroll pixels)) window)))
     ((< pixels 0)
      (if (and turn (or whole (<= vscroll 0)))
          (if (> page 1)
              (progn
                (pdf-view-goto-page (1- page) window)
                (pdf-roll-set-vscroll
                 (pdf-view-single-page--bottom (1- page) window) window))
            (message "Beginning of document"))
        (pdf-roll-set-vscroll (max 0 (+ vscroll pixels)) window))))))

(defun pdf-view-single-page-scroll-up (&optional arg)
  "Scroll a screen down the page, or ARG lines; turn the page at its bottom.
Without ARG the page is turned at its bottom; with ARG only if
`pdf-view-turn-page-at-top-and-bottom' is non-nil."
  (interactive "P")
  (pdf-view-single-page--scroll
   (if arg
       (* (prefix-numeric-value arg) (frame-char-height))
     (- (window-text-height nil t)
        (* next-screen-context-lines (frame-char-height))))
   (or (null arg) pdf-view-turn-page-at-top-and-bottom)))

(defun pdf-view-single-page-scroll-down (&optional arg)
  "Scroll a screen up the page, or ARG lines; turn the page at its top.
Without ARG the page is turned at its top; with ARG only if
`pdf-view-turn-page-at-top-and-bottom' is non-nil."
  (interactive "P")
  (pdf-view-single-page--scroll
   (- (if arg
          (* (prefix-numeric-value arg) (frame-char-height))
        (- (window-text-height nil t)
           (* next-screen-context-lines (frame-char-height)))))
   (or (null arg) pdf-view-turn-page-at-top-and-bottom)))

(defun pdf-view-single-page-next-line (&optional arg)
  "Scroll ARG lines down the page.
At its bottom turn the page if `pdf-view-turn-page-at-top-and-bottom'."
  (interactive "p")
  (pdf-view-single-page--scroll (* (or arg 1) (frame-char-height))
                                pdf-view-turn-page-at-top-and-bottom))

(defun pdf-view-single-page-previous-line (&optional arg)
  "Scroll ARG lines up the page.
At its top turn the page if `pdf-view-turn-page-at-top-and-bottom'."
  (interactive "p")
  (pdf-view-single-page--scroll (- (* (or arg 1) (frame-char-height)))
                                pdf-view-turn-page-at-top-and-bottom))

;;;###autoload
(define-minor-mode pdf-view-single-page-mode
  "Show one page at a time, as `pdf-view-mode' did before it scrolled continuously.

Each window shows its current page alone.  Scrolling stays within the
page; scrolling past its bottom or top turns the page as
`pdf-view-turn-page-at-top-and-bottom' says, and SPC and DEL always
turn it."
  :lighter " Page"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map [remap pdf-roll-scroll-screen-forward] #'pdf-view-single-page-scroll-up)
            (define-key map [remap pdf-roll-scroll-screen-backward] #'pdf-view-single-page-scroll-down)
            (define-key map [remap pdf-roll-scroll-forward] #'pdf-view-single-page-next-line)
            (define-key map [remap pdf-roll-scroll-backward] #'pdf-view-single-page-previous-line)
            map)
  (cond
   (pdf-view-single-page-mode
    (setq-local mwheel-scroll-up-function #'pdf-view-single-page-scroll-up)
    (setq-local mwheel-scroll-down-function #'pdf-view-single-page-scroll-down))
   (t
    (pdf-view-single-page--show-all)
    (setq-local mwheel-scroll-up-function #'pdf-roll-scroll-forward)
    (setq-local mwheel-scroll-down-function #'pdf-roll-scroll-backward)))
  (pdf-roll-redisplay t))

(defun pdf-roll--get-display-property ()
  "`:before-until' advice for `image-get-display-property'.
`image-get-display-property' looks at the `point-min'. This function instead
returns the display property for the current page in a PDF buffer."
  (when (derived-mode-p 'pdf-view-mode)
    (get-char-property (pdf-roll-page-to-pos (pdf-view-current-page))
                       'display
                       (if (eq (window-buffer) (current-buffer))
                           (selected-window)))))

(advice-add 'image-get-display-property :before-until #'pdf-roll--get-display-property)

(provide 'pdf-roll)

;;; pdf-roll.el ends here
