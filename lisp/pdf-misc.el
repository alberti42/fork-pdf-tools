;;; pdf-misc.el --- Miscellaneous commands for PDF buffer.  -*- lexical-binding: t; -*-

;; Copyright (C) 2013, 2014  Andreas Politz

;; Author: Andreas Politz <politza@fh-trier.de>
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


(require 'pdf-view)
(require 'pdf-roll)
(require 'pdf-util)
(require 'imenu)



;;; Code:

(defvar pdf-misc-minor-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "I") 'pdf-misc-display-metadata)
    (define-key map (kbd "C-c C-p") 'pdf-misc-print-document)
    map)
  "Keymap used in `pdf-misc-minor-mode'.")

;;;###autoload
(define-minor-mode pdf-misc-minor-mode
  "FIXME:  Not documented."
  :group 'pdf-misc)

;;;###autoload
(define-minor-mode pdf-misc-size-indication-minor-mode
  "Provide a working size indication in the mode-line."
  :group 'pdf-misc
  (pdf-util-assert-pdf-buffer)
  (cond
   (pdf-misc-size-indication-minor-mode
    (unless (assq 'pdf-misc-size-indication-minor-mode
                  mode-line-position)
      (setq mode-line-position
            `((pdf-misc-size-indication-minor-mode
               (:eval (pdf-misc-size-indication)))
              ,@mode-line-position))))
   (t
    (setq mode-line-position
          (cl-remove 'pdf-misc-size-indication-minor-mode
                     mode-line-position :key 'car-safe)))))

(defun pdf-misc--page-bottoms (window)
  "Return a vector: element P is the height in pixels of pages 1 to P
in WINDOW, each with the margin below it, and element 0 is 0.

Return nil if the size of a page is not known: this runs from the mode
line, and may not ask the server.  The vector is kept in a parameter
of WINDOW until a page changes its size there."
  (let* ((pages pdf-view--mode-line-number-of-pages)
         (key (list (current-buffer) pdf-view--document-generation pages
                    (window-body-width window t) (window-body-height window t)
                    pdf-view-display-size pdf-view--current-rotation
                    pdf-view-image-relief (pdf-view-current-slice window)
                    pdf-roll-vertical-margin))
         (cached (window-parameter window 'pdf-misc--page-bottoms)))
    (if (equal key (car cached))
        (cdr cached)
      (when (and pages
                 (cl-loop for page from 1 to pages
                          always (car (pdf-cache--data-get 'pagesize page))))
        (let ((bottoms (make-vector (1+ pages) 0)))
          (dotimes (i pages)
            (aset bottoms (1+ i)
                  (+ (aref bottoms i)
                     (cdr (pdf-view-displayed-page-size (1+ i) window))
                     pdf-roll-vertical-margin)))
          (set-window-parameter window 'pdf-misc--page-bottoms
                                (cons key bottoms))
          bottoms)))))

(defun pdf-misc--percent99 (n d)
  "Return N as a percentage of D, as the mode line's %p computes it."
  (min 99 (floor (/ (+ d -1 (* 100.0 n)) d))))

(defun pdf-misc--position-spec (spec top bottom total margin)
  "Return the mode line's %SPEC for a document of TOTAL pixels.
SPEC is ?p, ?P or ?q.  TOP and BOTTOM are the pixels of the document
above the top and the bottom of the window; the last MARGIN pixels
need not be visible for the end to be.  The strings are those Emacs
gives for a buffer of text (see `mode-line-percent-position')."
  (let ((start (<= top 0))
        (end (>= bottom (- total margin))))
    (pcase spec
      (?p (cond (end (if start "All" "Bottom"))
                (start "Top")
                (t (format "%2d%%" (pdf-misc--percent99 top total)))))
      (?P (if end
              (if start "All" "Bottom")
            (format "%s%2d%%" (if start "Top" "")
                    (pdf-misc--percent99 bottom total))))
      (?q (if (and start end)
              "All   "
            (let ((top% (if start 0 (pdf-misc--percent99 top total)))
                  (bottom% (if end 100 (pdf-misc--percent99 bottom total))))
              (if (= top% bottom%)
                  (format "%d%%" top%)
                (format "%d-%d%%" top% bottom%))))))))

(defun pdf-misc--percent-position (construct specs)
  "Return the string CONSTRUCT shows, with %p, %P and %q from SPECS.
CONSTRUCT is a value of `mode-line-percent-position': a string, or a
list of them, where a list starting with a number pads the rest to
that width, or truncates it if the number is negative, as the mode
line does.  SPECS maps each of ?p, ?P and ?q to its string."
  (cond
   ((stringp construct)
    (replace-regexp-in-string
     "%[0-9]*\\([pPq%]\\)"
     (lambda (match)
       (let ((spec (aref match (1- (length match)))))
         (if (eq spec ?%) "%" (alist-get spec specs))))
     construct t t))
   ((and (consp construct) (integerp (car construct)))
    (let ((width (car construct))
          (string (pdf-misc--percent-position (cdr construct) specs)))
      (if (< width 0)
          (truncate-string-to-width string (- width))
        ;; `string-pad' came in Emacs 28.
        (format (format "%%-%ds" width) string))))
   ((consp construct)
    (mapconcat (lambda (c) (pdf-misc--percent-position c specs))
               construct ""))
   (t "")))

(defun pdf-misc-size-indication (&optional window)
  "Return the position of WINDOW in the document, for the mode line.

It is what `mode-line-percent-position' shows for a buffer of text,
in pixels of the whole document: the part above the top of the window
for %p, above its bottom for %P, both for %q, and \"Top\", \"Bottom\"
or \"All\" at the ends.  Empty when the size of a page is not known,
and when `mode-line-percent-position' is nil."
  ;; This runs from a mode-line construct, while Emacs is displaying, so it
  ;; may neither signal, draw a page nor wait for the server.  It reads the
  ;; sizes of the pages from the cache, which `pdf-cache-read-pagesizes'
  ;; fills when the document is opened or reverted.
  (let* ((window (or window (selected-window)))
         ;; The window's properties are set up when it first shows the
         ;; buffer; until then `image-mode-winprops-alist' is t.
         (page (and (eq (window-buffer window) (current-buffer))
                    (listp image-mode-winprops-alist)
                    (pdf-view-current-page window)))
         (bottoms (and page (pdf-misc--page-bottoms window))))
    (if (not (and mode-line-percent-position bottoms
                  (<= 1 page (1- (length bottoms)))))
        ""
      (let* ((pages (1- (length bottoms)))
             (total (aref bottoms pages))
             (page-height (- (aref bottoms page) (aref bottoms (1- page))))
             (vscroll (window-vscroll window t))
             (top (+ (aref bottoms (1- page)) vscroll))
             (height (window-body-height window t))
             ;; One page at a time shows no page below the current one.
             (bottom (+ top (if (bound-and-true-p pdf-view-single-page-mode)
                                (min height (- page-height vscroll))
                              height)))
             (specs (mapcar (lambda (spec)
                              (cons spec (pdf-misc--position-spec
                                          spec top bottom total
                                          pdf-roll-vertical-margin)))
                            '(?p ?P ?q))))
        ;; The value of an `:eval' is a mode-line construct too, so its %
        ;; signs are doubled.
        ;; `string-replace' came in Emacs 28.
        (replace-regexp-in-string
         "%" "%%"
         (concat " " (pdf-misc--percent-position mode-line-percent-position
                                                 specs))
         nil t)))))

(defvar pdf-misc-menu-bar-minor-mode-map (make-sparse-keymap)
  "The keymap used in `pdf-misc-menu-bar-minor-mode'.")

(easy-menu-define nil pdf-misc-menu-bar-minor-mode-map
  "Menu for PDF Tools."
  `("PDF Tools"
    ["Go Backward" pdf-history-backward
     :visible (bound-and-true-p pdf-history-minor-mode)
     :active (and (bound-and-true-p pdf-history-minor-mode)
                  (not (pdf-history-end-of-history-p)))]
    ["Go Forward" pdf-history-forward
     :visible (bound-and-true-p pdf-history-minor-mode)
     :active (not (pdf-history-end-of-history-p))]
    ["--" nil
     :visible (derived-mode-p 'pdf-virtual-view-mode)]
    ["Next file" pdf-virtual-buffer-forward-file
     :visible  (derived-mode-p 'pdf-virtual-view-mode)
     :active (pdf-virtual-document-next-file
              (pdf-view-current-page))]
    ["Previous file" pdf-virtual-buffer-backward-file
     :visible (derived-mode-p 'pdf-virtual-view-mode)
     :active (not (eq 1 (pdf-view-current-page)))]
    ["--" nil
     :visible (bound-and-true-p pdf-history-minor-mode)]
    ["Add text annotation" pdf-annot-mouse-add-text-annotation
     :visible (bound-and-true-p pdf-annot-minor-mode)
     :keys "\\[pdf-annot-add-text-annotation]"]
    ("Add markup annotation"
     :active (pdf-view-active-region-p)
     :visible (and (bound-and-true-p pdf-annot-minor-mode)
                   (pdf-info-markup-annotations-p))
     ["highlight" pdf-annot-add-highlight-markup-annotation]
     ["squiggly" pdf-annot-add-squiggly-markup-annotation]
     ["underline" pdf-annot-add-underline-markup-annotation]
     ["strikeout" pdf-annot-add-strikeout-markup-annotation])
    ["--" nil :visible (bound-and-true-p pdf-annot-minor-mode)]
    ["Display Annotations" pdf-annot-list-annotations
     :help "List all annotations"
     :visible (bound-and-true-p pdf-annot-minor-mode)]
    ["Display Attachments" pdf-annot-attachment-dired
     :help "Display attachments in a dired buffer"
     :visible (featurep 'pdf-annot)]
    ["Display Metadata" pdf-misc-display-metadata
     :help "Display information about the document"
     :visible (featurep 'pdf-misc)]
    ["Display Outline" pdf-outline
     :help "Display documents outline"
     :visible (featurep 'pdf-outline)]
    "--"
    ("Render Options"
     ["Printed Mode" (lambda ()
                       (interactive)
                       (pdf-view-printer-minor-mode 'toggle))
      :style toggle
      :selected pdf-view-printer-minor-mode
      :help "Display the PDF as it would be printed."]
     ["Midnight Mode" (lambda ()
                        (interactive)
                        (pdf-view-midnight-minor-mode 'toggle))
      :style toggle
      :selected pdf-view-midnight-minor-mode
      :help "Apply a color-filter appropriate for past midnight reading."])
    "--"
    ["Copy region" pdf-view-kill-ring-save
     :keys "\\[kill-ring-save]"
     :active (pdf-view-active-region-p)]
    ("Selection style"
     ["Glyph" (pdf-view-set-selection-style 'glyph)
      :style radio
      :selected (eq pdf-view-selection-style 'glyph)
      :help "When dragging the mouse, select individual characters."]
     ["Word" (pdf-view-set-selection-style 'word)
      :style radio
      :selected (eq pdf-view-selection-style 'word)
      :help "When dragging the mouse, select entire words."]
     ["Line" (pdf-view-set-selection-style 'line)
      :style radio
      :selected (eq pdf-view-selection-style 'line)
      :help "When dragging the mouse, select entire lines."])
    "--"
    ["Isearch document" isearch-forward
     :visible (bound-and-true-p pdf-isearch-minor-mode)]
    ["Occur document" pdf-occur
     :visible (featurep 'pdf-occur)]
    "--"
    ["Locate TeX source" pdf-sync-backward-search-mouse
     :visible (and (featurep 'pdf-sync)
                   (equal last-command-event
                          last-nonmenu-event))]
    ["--" nil :visible (and (featurep 'pdf-sync)
                            (equal last-command-event
                                   last-nonmenu-event))]
    ["Print" pdf-misc-print-document
     :active (and (pdf-view-buffer-file-name)
                  (file-readable-p (pdf-view-buffer-file-name)))]
    ["Create image" pdf-view-extract-region-image
     :help "Create an image of the page or the selected region(s)."]
    ["Create virtual PDF" pdf-virtual-buffer-create
     :help "Create a PDF containing all documents in this directory."
     :visible (bound-and-true-p pdf-virtual-global-minor-mode)]
    "--"
    ["Revert buffer" pdf-view-revert-buffer
     :visible (pdf-info-writable-annotations-p)]
    "--"
    ["Customize" pdf-tools-customize]))

;;;###autoload
(define-minor-mode pdf-misc-menu-bar-minor-mode
  "Display a PDF Tools menu in the menu-bar."
  :group 'pdf-misc
  (pdf-util-assert-pdf-buffer))

(defvar pdf-misc-context-menu-minor-mode-map
  (let ((kmap (make-sparse-keymap)))
    (define-key kmap [down-mouse-3] 'pdf-misc-popup-context-menu)
    kmap))

;;;###autoload
(define-minor-mode pdf-misc-context-menu-minor-mode
  "Provide a right-click context menu in PDF buffers.

\\{pdf-misc-context-menu-minor-mode-map}"
  :group 'pdf-misc
  (pdf-util-assert-pdf-buffer))

(defun pdf-misc-popup-context-menu (_event)
  "Popup a context menu at position."
  (interactive (pdf-view-interactive "@e"))
  (popup-menu
   (cons 'keymap
         (cddr (or (lookup-key pdf-misc-menu-bar-minor-mode-map
                               [menu-bar PDF\ Tools])
                   (lookup-key pdf-misc-menu-bar-minor-mode-map
                               [menu-bar pdf\ tools]))))))

(define-derived-mode pdf-metadata-buffer-mode special-mode "PDF Metadata"
  "View and traverse the metadata of a PDF file.")

(defun pdf-misc-display-metadata ()
  "Display all available metadata in a separate buffer."
  (interactive)
  (pdf-util-assert-pdf-buffer)
  (let* ((buffer (current-buffer))
         (md (pdf-info-metadata)))
    (with-current-buffer (get-buffer-create "*PDF-Metadata*")
      (unless (derived-mode-p 'pdf-metadata-buffer-mode)
        (pdf-metadata-buffer-mode))
      (let* ((inhibit-read-only t)
             (pad (apply' max (mapcar (lambda (d)
                                        (length (symbol-name (car d))))
                                      md)))
             (fmt (format "%%%ds:%%s\n" pad)))
        (erase-buffer)
        (setq header-line-format (buffer-name buffer)
              buffer-read-only t)
        (font-lock-mode 1)
        (font-lock-add-keywords nil
          '(("^ *\\(\\(?:\\w\\|-\\)+\\):"
             (1 font-lock-keyword-face))))
        (dolist (d md)
          (let ((key (car d))
                (val (cdr d)))
            (cl-case key
              (keywords
               (setq val (mapconcat 'identity val ", "))))
            (let ((beg (+ (length (symbol-name key)) (point) 1))
                  (fill-prefix
                   (make-string (1+ pad) ?\s)))
              (insert (format fmt key val))
              (fill-region beg (point) )))))
      (goto-char 1)
      (display-buffer (current-buffer)))
    md))

(defgroup pdf-misc nil
  "Miscellaneous options for PDF documents."
  :group 'pdf-tools)

(define-obsolete-variable-alias 'pdf-misc-print-programm
  'pdf-misc-print-program-executable "1.0")
(defcustom pdf-misc-print-program-executable nil
  "The program used for printing.

It is called with one argument, the PDF file."
  :group 'pdf-misc
  :type 'file)

(define-obsolete-variable-alias 'pdf-misc-print-programm-args
  'pdf-misc-print-program-args "1.0")
(defcustom pdf-misc-print-program-args nil
  "List of additional arguments passed to `pdf-misc-print-program'."
  :group 'pdf-misc
  :type '(repeat string))

(define-obsolete-function-alias 'pdf-misc-print-programm
  'pdf-misc-print-program "1.0")
(defun pdf-misc-print-program (&optional interactive-p)
  "Return the program used to print PDFs (if the executable is installed).

If INTERACTIVE-P is non-nil, ask the user for which program to
use when printing the PDF. Optionally, save the choice"
  (or (and pdf-misc-print-program-executable
           (executable-find pdf-misc-print-program-executable))
      (when interactive-p
        (let* ((default (car (delq nil (mapcar
                                        'executable-find
                                        '("gtklp" "xpp" "gpr")))))
               buffer-file-name
               (program
                (expand-file-name
                 (read-file-name
                  "Print with: " default nil t nil 'file-executable-p))))
          (when (and program
                     (executable-find program))
            (when (y-or-n-p "Save choice using customize? ")
              (customize-save-variable
               'pdf-misc-print-program-executable program))
            (setq pdf-misc-print-program-executable program))))))

(defun pdf-misc-print-document (filename &optional interactive-p)
  "Print the PDF doc FILENAME.

`pdf-misc-print-program' handles the print program, which see for
definition of INTERACTIVE-P."
  (interactive
   (list (pdf-view-buffer-file-name) t))
  (cl-check-type filename (and string (satisfies file-readable-p)))
  (let ((program (pdf-misc-print-program interactive-p))
        (args (append pdf-misc-print-program-args (list filename))))
    (unless program
      (error "No print program available"))
    (apply #'start-process "printing" nil program args)
    (message "Print job started: %s %s"
             program (mapconcat #'identity args " "))))


(provide 'pdf-misc)

;;; pdf-misc.el ends here
