;;; pdf-annot.el --- Annotation support for PDF files.  -*- lexical-binding: t -*-

;; Copyright (C) 2013, 2014  Andreas Politz

;; Author: Andreas Politz <politza@fh-trier.de>
;; Keywords:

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
(require 'pdf-info)
(require 'pdf-cache)
(require 'pdf-misc)
(require 'pdf-util)
(require 'pdf-links) ;; pdf-annot-read-annot
(require 'facemenu) ;; list-colors-duplicates
(require 'faces) ;; color-values
(require 'org)   ;; org-create-formula-image
(require 'tablist)
(require 'cl-lib)
(require 'seq)
(require 'rmc)    ;; read-multiple-choice

(defvar pdf-history-browsing)

(declare-function pdf-history-before-jump "pdf-history")
(declare-function pdf-history-after-jump "pdf-history")


;; * ================================================================== *
;; * Customizations
;; * ================================================================== *

;;; Code:

(defgroup pdf-annot nil
  "Annotation support for PDF documents."
  :group 'pdf-tools)

(defcustom pdf-annot-activate-handler-functions nil
  "A list of functions to activate a annotation.

The functions on this hook will be called when some annotation is
activated, usually by a mouse-click.  Each one is called with the
annotation as a single argument and it should return a non-nil
value if it has `handled' it.  If no such function exists, the
default handler `pdf-annot-default-activate-handler' will be
called.

This hook is meant to allow for custom annotations.  FIXME:
Implement and describe basic org example."
  :type 'hook)

(defcustom pdf-annot-default-text-annotation-properties nil
  "Alist of initial properties for new text annotations."
  :type '(alist :key-type symbol :value-type sexp))

(defcustom pdf-annot-default-markup-annotation-properties nil
  "Alist of initial properties for new markup annotations."
  :type '(alist :key-type symbol :value-type sexp))

(make-obsolete-variable 'pdf-annot-default-text-annotation-properties
                        'pdf-annot-default-annotation-properties
                        "0.90")

(make-obsolete-variable 'pdf-annot-default-markup-annotation-properties
                        'pdf-annot-default-annotation-properties
                        "0.90")

(defcustom pdf-annot-default-annotation-properties
  `((t (label . ,user-full-name))
    (text (icon . "Note")
          (color . "#ff0000"))
    (highlight (color . "yellow"))
    (squiggly (color . "orange"))
    (strike-out(color . "red"))
    (underline (color . "blue")))
  "An alist of initial properties for new annotations.

The alist contains a sub-alist for each of the currently available
annotation types, i.e. text, highlight, squiggly, strike-out and
underline.  Additionally a sub-alist with a key of t acts as a default
entry.

Each of these sub-alists contain default property-values of newly
added annotations of its respective type.

Some of the most important properties and their types are label
\(a string\), contents \(a string\), color \(a color\) and, for
text-annotations only, icon \(one of the standard icon-types, see
`pdf-annot-standard-text-icons'\).

For example a value of

  \(\(t \(color . \"red\"\)
      \(label . \"Joe\"\)
   \(highlight \(color . \"green\"\)\)

would use a green color for highlight and a red one for other
annotations.  Additionally the label for all annotations is set
to \"Joe\"."

  :type (let* ((label '(cons :tag "Label" (const label) string))
               (contents '(cons :tag "Contents" (const contents) string))
               (color '(cons :tag "Color" (const color) color))
               (icon `(cons :tag "Icon"
                            (const icon)
                            (choice
                             ,@(mapcar (lambda (icon)
                                         `(const ,icon))
                                       '("Note" "Comment" "Key" "Help" "NewParagraph"
                                         "Paragraph" "Insert" "Cross" "Circle")))))
               (other '(repeat
                        :tag "Other properties"
                        (cons :tag "Property"
                              (symbol :tag "Key  ")
                              (sexp :tag "Value"))))
               (text-properties
                `(set ,label ,contents ,color ,icon ,other))
               (markup-properties
                `(set ,label ,contents ,color))
               (all-properties
                `(set ,label ,contents ,color ,icon ,other)))
          `(set
            (cons :tag "All Annotations" (const t) ,all-properties)
            (cons :tag "Text Annotations" (const text) ,text-properties)
            (cons :tag "Highlight Annotations" (const highlight) ,markup-properties)
            (cons :tag "Underline Annotations" (const underline) ,markup-properties)
            (cons :tag "Squiggly Annotations" (const squiggly) ,markup-properties)
            (cons :tag "Strike-out Annotations" (const strike-out) ,markup-properties))))

(defcustom pdf-annot-print-annotation-functions
  '(pdf-annot-print-annotation-latex-maybe)
  "A alist of functions for printing annotations, e.g. for the tooltip.

The functions receive the annotation as single argument and
should return either a string or nil.  The first string returned
will be used.

If all of them return nil, the default function
`pdf-annot-print-annotation-default' is used."
  :type 'hook)

(defcustom pdf-annot-latex-string-predicate
  (lambda (str)
    (and str (string-match "\\`[[:space:]\n]*[$\\]" str)))
  "A predicate for recognizing LaTeX fragments.

It receives a string and should return non-nil, if string is a
LaTeX fragment."
  :type 'function)

(defcustom pdf-annot-latex-header
  (concat org-format-latex-header
          "\n\\setlength{\\textwidth}{12cm}")
  "Header used when latex compiling annotations.
The default value is `org-format-latex-header' +
\"\\n\\\\setlength{\\\\textwidth}{12cm}\"."
  :type 'string)

(defcustom pdf-annot-tweak-tooltips t
  "Whether this package should tweak some settings regarding tooltips.

If this variable has a non-nil value,

`x-gtk-use-system-tooltips' is set to nil if appropriate, in
order to display text properties;

`tooltip-hide-delay' is set to infinity, in order to not being
annoyed while reading the annotations."
  :type 'boolean)

(defcustom pdf-annot-activate-created-annotations nil
  "Whether to activate (i.e. edit) created annotations."
  :type 'boolean)

(defcustom pdf-annot-attachment-display-buffer-action nil
  "The display action used when displaying attachments."
  :type display-buffer--action-custom-type)

(defconst pdf-annot-annotation-types
  '(3d caret circle file
       free-text highlight ink line link movie poly-line polygon popup
       printer-mark screen sound square squiggly stamp strike-out text
       trap-net underline unknown watermark widget)
  "Complete list of annotation types.")

(defcustom pdf-annot-list-listed-types
  (if (pdf-info-markup-annotations-p)
      (list 'text 'file 'squiggly 'highlight 'underline 'strike-out)
    (list 'text 'file))
  "A list of annotation types displayed in the list buffer."
  :type `(set ,@(mapcar (lambda (type)
                          (list 'const type))
                        pdf-annot-annotation-types)))


;; * ================================================================== *
;; * Variables and Macros
;; * ================================================================== *

(defvar pdf-annot-color-history nil
  "A list of recently used colors for annotations.")

(defvar-local pdf-annot-modified-functions nil
  "Functions to call, when an annotation was modified.

A function on this hook should accept one argument: A CLOSURE
containing inserted, changed and deleted annotations.

It may access these annotations by calling CLOSURE with one of
these arguments:

`:inserted' The list of recently added annotations.

`:deleted' The list of recently deleted annotations.

`:changed' The list of recently changed annotations.

t The union of recently added, deleted or changed annotations.

nil Just returns nil.

Any other argument signals an error.")

(defconst pdf-annot-text-annotation-size '(24 . 24)
  "The Size of text and file annotations in PDF points.

These values are hard-coded in poppler.  And while the size of
these annotations may be changed, i.e. the edges property, it has
no effect on the rendering.")

(defconst pdf-annot-markup-annotation-types
  '(text link free-text line square
         circle polygon poly-line highlight underline squiggly
         strike-out stamp caret ink file sound)
  "List of defined markup annotation types.")

(defconst pdf-annot-standard-text-icons
  '("Note" "Comment" "Key" "Help" "NewParagraph"
    "Paragraph" "Insert" "Cross" "Circle")
  "A list of standard icon properties for text annotations.")

(defvar pdf-annot-inhibit-modification-hooks nil
  "Controls the behavior of `pdf-annot-modified-functions'.

If non-nil, `pdf-annot-modified-functions' are not run on any
annotation change.")

(defvar-local pdf-annot-delayed-modified-annotations nil
  "A plist of not yet propagated modifications.

It contains three entries :change, :delete and :insert.  Each one
having a list of annotations as value.")

(defvar-local pdf-annot--attachment-file-alist nil
  "Alist mapping attachment ids to unique relative filenames.")

(defmacro pdf-annot-with-atomic-modifications (&rest body)
  "Execute BODY joining multiple modifications.

The effect is, that `pdf-annot-modified-functions' will be called
only once at the end of BODY.

BODY should not modify annotations in a different then the
current buffer, because that won't run the hooks properly."
  (declare (indent 0) (debug t))
  `(unwind-protect
       (save-current-buffer
         (let ((pdf-annot-inhibit-modification-hooks t))
           (progn ,@body)))
     (pdf-annot-run-modified-hooks)))


;; * ================================================================== *
;; * Minor mode
;; * ================================================================== *

(defcustom pdf-annot-minor-mode-map-prefix (kbd "C-c C-a")
  "The prefix to use for `pdf-annot-minor-mode-map'.

Setting this after the package was loaded has no effect."
  :type 'key-sequence)

(defvar pdf-annot-minor-mode-map
  (let ((kmap (make-sparse-keymap))
        (smap (make-sparse-keymap)))
    (define-key kmap pdf-annot-minor-mode-map-prefix smap)
    (define-key smap "l" #'pdf-annot-list-annotations)
    (define-key smap "a" #'pdf-annot-attachment-dired)
    (when (pdf-info-writable-annotations-p)
      (define-key smap "D" #'pdf-annot-delete)
      (define-key smap "t" #'pdf-annot-add-text-annotation)
      (when (pdf-info-markup-annotations-p)
        (define-key smap "m" #'pdf-annot-add-markup-annotation)
        (define-key smap "s" #'pdf-annot-add-squiggly-markup-annotation)
        (define-key smap "u" #'pdf-annot-add-underline-markup-annotation)
        (define-key smap "o" #'pdf-annot-add-strikeout-markup-annotation)
        (define-key smap "h" #'pdf-annot-add-highlight-markup-annotation)))
    kmap)
  "Keymap used for `pdf-annot-minor-mode'.")

(defvar savehist-minibuffer-history-variables)

;;;###autoload
(define-minor-mode pdf-annot-minor-mode
  "Support for PDF Annotations.

\\{pdf-annot-minor-mode-map}"
  :group 'pdf-annot
  (cond
   (pdf-annot-minor-mode
    (when pdf-annot-tweak-tooltips
      (when (boundp 'x-gtk-use-system-tooltips)
        (setq x-gtk-use-system-tooltips nil))
      (setq tooltip-hide-delay 3600))
    (pdf-view-add-hotspot-function 'pdf-annot-hotspot-function 9)
    (add-hook 'pdf-info-close-document-hook
              #'pdf-annot-attachment-delete-base-directory nil t)
    (when (featurep 'savehist)
      (add-to-list 'savehist-minibuffer-history-variables
                   'pdf-annot-color-history)))
   (t
    (pdf-view-remove-hotspot-function 'pdf-annot-hotspot-function)
    (remove-hook 'pdf-info-close-document-hook
                 #'pdf-annot-attachment-delete-base-directory t)))
  (pdf-view-redisplay t))

(defun pdf-annot-create-context-menu (a)
  "Create a appropriate context menu for annotation A."
  (let ((menu (make-sparse-keymap)))
    ;; (when (and (bound-and-true-p pdf-misc-menu-bar-minor-mode)
    ;;            (bound-and-true-p pdf-misc-install-popup-menu))
    ;;   (set-keymap-parent menu
    ;;                      (lookup-key pdf-misc-menu-bar-minor-mode-map
    ;;                                  [menu-bar pdf-tools]))
    ;;   (define-key menu [sep-99] menu-bar-separator))
    (when (pdf-info-writable-annotations-p)
      (define-key menu [delete-annotation]
        `(menu-item "Delete annotation"
                    ,(lambda ()
                       (interactive)
                       (pdf-annot-delete a)
                       (message "Annotation deleted"))
                    :help
                    "Delete this annotation.")))
    (define-key menu [goto-annotation]
      `(menu-item "List annotation"
                  ,(lambda ()
                     (interactive)
                     (pdf-annot-show-annotation a t)
                     (pdf-annot-list-annotations)
                     (pdf-annot-list-goto-annotation a))
                  :help "Find this annotation in the list buffer."))
    (when (pdf-annot-text-annotation-p a)
      (define-key menu [change-text-icon]
        `(menu-item "Change icon"
                    ,(pdf-annot-create-icon-submenu a)
                    :help "Change the appearance of this annotation.")))
    (define-key menu [change-color]
      `(menu-item "Change color"
                  ,(pdf-annot-create-color-submenu a)
                  :help "Change the appearance of this annotation."))
    (define-key menu [activate-annotation]
      `(menu-item "Activate"
                  ,(lambda ()
                     (interactive)
                     (pdf-annot-activate-annotation a))
                  :help "Activate this annotation."))
    menu))

(defun pdf-annot-create-color-submenu (a)
  "Show the user a color menu for their annotation A."
  (let ((menu (make-sparse-keymap)))
    (define-key menu [color-chooser]
                `(menu-item "Choose ..."
                            ,(lambda ()
                               (interactive)
                               (list-colors-display
                                nil "*Choose annotation color*"
                                ;; list-colors-print does not like closures.
                                (let ((callback (make-symbol "xcallback")))
                                  (fset callback
                                        (lambda (color)
                                          (pdf-annot-put a 'color color)
                                          (setq pdf-annot-color-history
                                                (cons color
                                                      (remove color pdf-annot-color-history)))
                                          (quit-window t)))
                                  (list 'function callback))))))
    (dolist (color (butlast (reverse pdf-annot-color-history)
                            (max 0 (- (length pdf-annot-color-history)
                                      12))))
      (define-key menu (vector (intern (format "color-%s" color)))
                  `(menu-item ,color
                              ,(lambda nil
                                 (interactive)
                                 (pdf-annot-put a 'color color)))))
    menu))

(defun pdf-annot-create-icon-submenu (a)
  "Show the user an icon menu for the annotation A."
  (let ((menu (make-sparse-keymap)))
    (dolist (icon (reverse pdf-annot-standard-text-icons))
      (define-key menu (vector (intern (format "icon-%s" icon)))
                  `(menu-item ,icon
                              ,(lambda nil
                                 (interactive)
                                 (pdf-annot-put a 'icon icon)))))
    menu))

;; * ================================================================== *
;; * The table of the buffer's annotations
;; * ================================================================== *

;; Emacs keeps the annotations of a buffer's document in a table, so
;; reading them asks the server nothing after the first time.  Each
;; annotation has a number, which stays with it while the table lives;
;; the server's name for it, its id, can change when the server opens the
;; document again.  The table is read when the annotations are first
;; asked for, and read again once the server has closed the document or
;; the server process it was read from is gone, since the server then
;; names the annotations anew.  A rename keeps the table: the server
;; renames the open document (see `pdf-info-rename').
;;
;; The table also keeps the version on file of each annotation the
;; file has.  From that follow the changes not saved yet: an annotation
;; with no version on file was added, one that differs from its version
;; on file was edited, and the version on file of each annotation
;; deleted since the save is kept aside.  The buffer is modified exactly when there are such changes.
;; Stage 2 of the design.  Every change goes
;; through `pdf-info-addannot', `pdf-info-delannot' or
;; `pdf-info-editannot', whoever calls them, and they report it with
;; `pdf-info-annotation-change-functions'.  See
;; dev/DESIGN-annotation-journal.org, of which this is stage 1.

(cl-defstruct (pdf-annot--table
               (:constructor pdf-annot--table-make (process))
               (:copier nil))
  "The annotations of a buffer's document, as the server has them.

PROCESS is the server process the table was read from.  COUNTER is the
last number given to an annotation.  ANNOTATIONS maps a number to the
annotation as the server last returned it, NUMBERS an id to its number,
and PAGES a page to the numbers of its annotations, in the order the
server lists them.  SAVED maps a number to the version on file of the
annotation, for the annotations the file has, and DELETED lists the
annotations of the file deleted since the last save, as (NUMBER .
ANNOTATION), ANNOTATION its version on file.  COMPLETE is non-nil if the
table knows every change not saved: it was read while the buffer had
none, or the buffer was saved since."
  (process nil)
  (counter 0)
  (annotations (make-hash-table))
  (numbers (make-hash-table :test #'eq))
  (pages (make-hash-table))
  (saved (make-hash-table))
  (deleted nil)
  (complete nil))

(defvar-local pdf-annot--table nil
  "The `pdf-annot--table' of the buffer's document, or nil.
An indirect buffer uses the table of its base buffer.")

(defun pdf-annot--table-buffer-p (buffer)
  "Return non-nil if the annotations of BUFFER are kept in a table.
A virtual PDF reads them from the server, which reads its documents."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'pdf-view-mode)
              (not (derived-mode-p 'pdf-virtual-view-mode))))))

(defun pdf-annot--table-insert (table a &optional last)
  "Give annotation A a number in TABLE, and return it.
A goes first among the annotations of its page, as the server puts a new
one, or LAST when the table is read."
  (let ((number (cl-incf (pdf-annot--table-counter table)))
        (page (alist-get 'page a)))
    (puthash number (copy-tree a) (pdf-annot--table-annotations table))
    (puthash (alist-get 'id a) number (pdf-annot--table-numbers table))
    (puthash page
             (let ((numbers (gethash page (pdf-annot--table-pages table))))
               (if last
                   (nconc numbers (list number))
                 (cons number numbers)))
             (pdf-annot--table-pages table))
    number))

(defun pdf-annot--table-valid-p (table)
  "Return non-nil if TABLE still holds the names the server uses.
The current buffer is the one TABLE belongs to."
  (and table
       (eq (pdf-annot--table-process table) (pdf-info-process))
       (process-live-p (pdf-annot--table-process table))))

(defvar pdf-annot--resyncing nil
  "The tables `pdf-annot--table-resync' is pushing to the server.
While it asks the user, timers run, and one of them could start a second
resync of the same table, which would push its changes twice.")

(defun pdf-annot--table (buffer)
  "Return the table of the annotations of BUFFER, reading it if needed.
A table whose server process is gone, and that has changes not saved,
pushes them to the running server first: see `pdf-annot--table-resync'."
  (with-current-buffer (or (buffer-base-buffer buffer) buffer)
    (when (and pdf-annot--table
               (not (pdf-annot--table-valid-p pdf-annot--table))
               (pdf-annot--table-pending-p pdf-annot--table))
      (pdf-annot--table-resync pdf-annot--table))
    (unless (or (pdf-annot--table-valid-p pdf-annot--table)
                ;; Asked while the resync waits for the user: the
                ;; table stays until the resync ends.
                (memq pdf-annot--table pdf-annot--resyncing))
      (let ((annotations (let ((pdf-info-asynchronous nil))
                           (pdf-info-getannots)))
            (table (pdf-annot--table-make (pdf-info-process))))
        (dolist (a annotations)
          (puthash (pdf-annot--table-insert table a t) (copy-tree a)
                   (pdf-annot--table-saved table)))
        ;; Read while the buffer has unsaved changes, the table takes
        ;; them for what the file has.
        (setf (pdf-annot--table-complete table) (not (buffer-modified-p)))
        (setq pdf-annot--table table)))
    pdf-annot--table))

(defun pdf-annot--table-unsaved (table)
  "Return the changes of TABLE not saved yet.
Each is a list (STATUS NUMBER ANNOTATION).  STATUS is `added' or
`edited', and ANNOTATION as the server has it, or `deleted', and
ANNOTATION its version on file, ANNOTATION a copy.  The added and edited
ones come in page order, then the deleted ones."
  (let ((saved (pdf-annot--table-saved table))
        (annotations (pdf-annot--table-annotations table))
        pages changes)
    (maphash (lambda (page _) (push page pages))
             (pdf-annot--table-pages table))
    (cl-loop for page in (sort pages #'<)
             do (dolist (number (gethash page (pdf-annot--table-pages table)))
                  (let ((a (gethash number annotations))
                        (file (gethash number saved)))
                    (cond
                     ((null file)
                      (push (list 'added number (copy-tree a)) changes))
                     ((not (equal a file))
                      (push (list 'edited number (copy-tree file)) changes))))))
    (nconc (nreverse changes)
           (mapcar (pcase-lambda (`(,number . ,a))
                     (list 'deleted number (copy-tree a)))
                   (reverse (pdf-annot--table-deleted table))))))

(defun pdf-annot--table-update-modified (table)
  "Set the buffer's modified flag from TABLE's changes not saved.
A TABLE that does not know every such change only sets it.  Then write
the changes to the auto-save file: see `pdf-annot--auto-save'."
  (if (pdf-annot--table-complete table)
      (set-buffer-modified-p (and (pdf-annot--table-unsaved table) t))
    (set-buffer-modified-p t))
  (pdf-annot--auto-save table))

(defun pdf-annot--table-mark-saved ()
  "Take the annotations of the table as what the file has now.
It is on `after-save-hook'."
  (when (pdf-annot--table-buffer-p (current-buffer))
    (with-current-buffer (or (buffer-base-buffer) (current-buffer))
      (let ((table pdf-annot--table))
        (when table
          (let ((saved (pdf-annot--table-saved table)))
            (clrhash saved)
            (maphash (lambda (number a) (puthash number (copy-tree a) saved))
                     (pdf-annot--table-annotations table)))
          (setf (pdf-annot--table-deleted table) nil
                (pdf-annot--table-complete table) t))))))

(defun pdf-annot--table-getannots (table pages)
  "Return the annotations of TABLE on PAGES, in the server's order.
PAGES is as for `pdf-info-getannots'.  The annotations are copies."
  (let* ((range (pdf-info-normalize-page-range pages))
         (first (max 1 (car range)))
         (last (cdr range))
         (annotations (pdf-annot--table-annotations table))
         in-range)
    (maphash (lambda (page _)
               (when (and (>= page first)
                          (or (<= last 0) (<= page last)))
                 (push page in-range)))
             (pdf-annot--table-pages table))
    (cl-loop for page in (sort in-range #'<)
             nconc (mapcar (lambda (number)
                             (copy-tree (gethash number annotations)))
                           (gethash page (pdf-annot--table-pages table))))))

(defun pdf-annot--table-getannot (table id)
  "Return a copy of the annotation of TABLE named ID, or nil."
  (let ((number (gethash id (pdf-annot--table-numbers table))))
    (and number
         (copy-tree (gethash number (pdf-annot--table-annotations table))))))

(defun pdf-annot--table-document-buffer (file-or-buffer)
  "Return the buffer whose document FILE-OR-BUFFER is, or nil.
FILE-OR-BUFFER is as given to the functions of pdf-info."
  (let ((buffer
         (cond
          ((null file-or-buffer) (current-buffer))
          ((bufferp file-or-buffer) file-or-buffer)
          ((stringp file-or-buffer)
           (pdf-info--document-buffer file-or-buffer)))))
    (and (pdf-annot--table-buffer-p buffer) buffer)))

;; * The resync

;; When the server that had the document dies, the changes not saved
;; die with it, but the table keeps them.  Once a server runs again, it
;; reads the document from the file, names the annotations anew, and the
;; table pushes its changes back.  It finds each annotation of the file
;; by its content, since the names changed.  Stage 3 of the design.

(defun pdf-annot--table-pending-p (table)
  "Return non-nil if TABLE has changes not saved it can push again.
A table that does not know every such change cannot."
  (and (pdf-annot--table-complete table)
       (pdf-annot--table-unsaved table)
       t))

(defun pdf-annot--table-key (a)
  "Return the key that finds annotation A again after a reopen.
Page, type, edges, markup edges, text and color.  The edges are rounded
to 4 decimals."
  (cl-flet ((round-edges (edges)
              (mapcar (lambda (x) (round (* x 10000))) edges)))
    (list (alist-get 'page a)
          (alist-get 'type a)
          (round-edges (alist-get 'edges a))
          (mapcar #'round-edges (alist-get 'markup-edges a))
          (alist-get 'contents a)
          (alist-get 'color a))))

(defconst pdf-annot--table-pushed-properties
  '(edges color flags contents label opacity popup-is-open icon is-open)
  "The properties of an annotation the resync sets, where they differ.")

(defun pdf-annot--table-push-properties (a id)
  "Give the server's annotation ID the properties of A, and return it.
Only the properties that differ, that the server can set, and, for a
markup annotation, not its edges, which follow its markup edges."
  (let* ((server (pdf-info-getannot id))
         (edits (cl-loop for property in pdf-annot--table-pushed-properties
                         when (and (pdf-annot-property-modifiable-p a property)
                                   (not (and (eq property 'edges)
                                             (pdf-annot-markup-annotation-p a)))
                                   (not (equal (alist-get property a)
                                               (alist-get property server))))
                         collect (cons property (alist-get property a)))))
    (if edits
        (pdf-info-editannot id edits)
      server)))

(defun pdf-annot--table-push-add (a)
  "Add annotation A to the server's document, and return it as added.
Its markup edges are stored as they are: selecting the text in them
again would give other edges, a line higher or lower."
  (let* ((markup-edges (alist-get 'markup-edges a))
         (new (apply #'pdf-info-addannot
                     (alist-get 'page a)
                     (if markup-edges
                         (apply #'pdf-util-edges-union markup-edges)
                       (alist-get 'edges a))
                     (alist-get 'type a)
                     'exact nil
                     markup-edges)))
    (pdf-annot--table-push-properties a (alist-get 'id new))))

(defun pdf-annot--table-numbers-in-order (table)
  "Return the numbers of TABLE's annotations, in page order."
  (let (pages)
    (maphash (lambda (page _) (push page pages)) (pdf-annot--table-pages table))
    (cl-loop for page in (sort pages #'<)
             append (gethash page (pdf-annot--table-pages table)))))

(defun pdf-annot--table-index (annotations)
  "Return ANNOTATIONS in a hash table by `pdf-annot--table-key'.
Each key holds a list of the annotations alike, in the order given."
  (let ((index (make-hash-table :test #'equal)))
    (dolist (a (reverse annotations))
      (push a (gethash (pdf-annot--table-key a) index)))
    index))

(defun pdf-annot--table-take (index a)
  "Return the first annotation of INDEX alike A, and remove it, or nil."
  (let* ((key (pdf-annot--table-key a))
         (found (gethash key index)))
    (when found
      (puthash key (cdr found) index)
      (car found))))

(defun pdf-annot--table-replay (table onto-new-file)
  "Push TABLE's changes not saved to the document the server opened anew.

Each annotation of the file is found by `pdf-annot--table-key'; two
alike are paired in page order.  The deleted ones are deleted, the
edited ones edited, and the added ones added; then TABLE takes the
server's names and order.  ONTO-NEW-FILE non-nil says the file changed
on disk since the save: an unchanged annotation another program removed
is dropped.  Otherwise an annotation of the file that matches nothing is
a bug: it is added again, and Emacs warns."
  (let ((index (pdf-annot--table-index (pdf-info-getannots)))
        (annotations (pdf-annot--table-annotations table))
        (saved (pdf-annot--table-saved table))
        unmatched)
    (cl-flet ((match (on-file) (pdf-annot--table-take index on-file))
              (with-id (a id)
                (let ((a (copy-tree a)))
                  (setf (alist-get 'id a) id)
                  a)))
      ;; A deleted annotation stays a change not saved: the file still has
      ;; it.  One that matches nothing the file has no longer.
      (setf (pdf-annot--table-deleted table)
            (cl-remove-if-not
             (lambda (deleted)
               (let ((found (match (cdr deleted))))
                 (when found
                   (pdf-info-delannot (alist-get 'id found))
                   t)))
             (reverse (pdf-annot--table-deleted table))))
      (setf (pdf-annot--table-deleted table)
            (nreverse (pdf-annot--table-deleted table)))
      (dolist (number (pdf-annot--table-numbers-in-order table))
        (let* ((current (gethash number annotations))
               (file (gethash number saved))
               (found (and file (match file))))
          (cond
           ((and found (equal current file))
            (puthash number (with-id current (alist-get 'id found))
                     annotations))
           (found
            (puthash number (pdf-annot--table-push-properties
                             current (alist-get 'id found))
                     annotations))
           ((and file onto-new-file (equal current file))
            (remhash number annotations)
            (remhash number saved))
           (t
            ;; Added, or an annotation of the file that matches nothing:
            ;; one another program removed, or a bug.
            (when file
              (unless onto-new-file
                (push current unmatched))
              (remhash number saved))
            (puthash number (pdf-annot--table-push-add current)
                     annotations))))))
    ;; The annotations of the file the table did not know.
    (let (unknown)
      (maphash (lambda (_ found) (setq unknown (append found unknown))) index)
      (dolist (a unknown)
        (let ((number (cl-incf (pdf-annot--table-counter table))))
          (puthash number a annotations)
          (puthash number (copy-tree a) saved)))
      (when (and unknown (not onto-new-file))
        (setq unmatched (append unknown unmatched))))
    ;; The server's names and order.
    (let ((by-id (make-hash-table :test #'eq))
          (numbers (pdf-annot--table-numbers table))
          (pages (pdf-annot--table-pages table)))
      (maphash (lambda (number a) (puthash (alist-get 'id a) number by-id))
               annotations)
      (clrhash numbers)
      (clrhash pages)
      (dolist (a (pdf-info-getannots))
        (let ((number (gethash (alist-get 'id a) by-id))
              (page (alist-get 'page a)))
          (puthash (alist-get 'id a) number numbers)
          (puthash page (nconc (gethash page pages) (list number)) pages))))
    (setf (pdf-annot--table-process table) (pdf-info-process))
    (when unmatched
      (display-warning
       'pdf-tools
       (format "After epdfinfo opened %s again, %d of the annotations \
Emacs keeps for it matched none in the file, and were added again.  \
This is a bug in pdf-tools; please report it at \
https://github.com/alberti42/pdf-tools/issues, with the steps that \
led to it."
               (buffer-name) (length unmatched))
       :error))))

(defun pdf-annot--table-resync (table)
  "Push TABLE's changes not saved to the document the server opened anew.

The current buffer is TABLE's.  The server starts as
`pdf-info-restart-process' says, and signals an error if it does not.
If another program wrote the file since the save, ask the user: put the
changes on that version, or drop them to a file and show that version.
Dropped, the changes are written to an .eld file, which opens, so they
are not lost: `pdf-annot-apply-unsaved' puts them back.  Return non-nil
if the changes were pushed."
  (unless (memq table pdf-annot--resyncing)
    (let ((pdf-annot--resyncing (cons table pdf-annot--resyncing)))
      (pdf-annot--table-resync-1 table))))

(defun pdf-annot--table-resync-1 (table)
  "Do the work of `pdf-annot--table-resync' for TABLE."
  (let ((pdf-info-before-annotation-change-functions nil)
        (pdf-info-annotation-change-functions nil)
        (pdf-info-asynchronous nil))
    (pdf-info-process-assert-running)
    (let ((onto-new-file (not (verify-visited-file-modtime))))
      (if (and onto-new-file
               (eq ?d (car (read-multiple-choice
                            (format "%s changed on disk since it was saved.  \
Unsaved annotations: "
                                    (buffer-name))
                            `((?p "put on that version"
                                  "Add the unsaved annotations to the \
version on disk.")
                              (?d "drop to a file"
                                  ,(format "Show the version on disk; the \
unsaved annotations are written to %s, which opens."
                                           (file-name-nondirectory
                                            (pdf-annot--unsaved-file-name)))))))))
          (progn
            (pdf-annot--table-keep
             "The user dropped them: after the epdfinfo server had died,
another program changed the PDF.")
            (setq pdf-annot--table nil)
            (revert-buffer t t)
            nil)
        (pdf-annot--table-replay table onto-new-file)
        (when onto-new-file
          (set-visited-file-modtime))
        (pdf-annot--table-update-modified table)
        (pdf-view-redisplay t)
        t))))

(defun pdf-annot--table-restore ()
  "Push the changes not saved of the current buffer to the server.
It is on `pdf-info-restore-document-functions'.  Return non-nil if the
table had such changes: they are pushed, or the user chose to drop
them."
  (let ((table (with-current-buffer (or (buffer-base-buffer) (current-buffer))
                 pdf-annot--table)))
    (when (and table (pdf-annot--table-pending-p table))
      ;; A table that is valid had its changes pushed already, e.g. by a
      ;; read of the annotations after the crash.
      (unless (pdf-annot--table-valid-p table)
        (pdf-annot--table-resync table))
      t)))

(defun pdf-annot--table-unrestored-p ()
  "Return non-nil if the current buffer has changes no server holds.
It is on `pdf-info-unrestored-document-functions'."
  (let ((table (with-current-buffer (or (buffer-base-buffer) (current-buffer))
                 pdf-annot--table)))
    (and table
         (not (pdf-annot--table-valid-p table))
         (not (memq table pdf-annot--resyncing))
         (pdf-annot--table-pending-p table))))

;; * The unsaved changes in a file

;; When the server dies and is not started again, the unsaved changes
;; of a buffer are written to an .eld file next to the PDF, and shown:
;; the user sees that the annotations are there.
;; `pdf-annot-apply-unsaved' puts them back in a buffer.

(defconst pdf-annot-unsaved-format 1
  "The version of the format of the files `pdf-annot-write-unsaved' writes.")

(defun pdf-annot--table-changes (table)
  "Return the changes of TABLE not saved, for a file.
Each is (added CURRENT), (edited ON-FILE CURRENT) or (deleted ON-FILE),
ON-FILE the version on file of the annotation and CURRENT its version
with the change, both without the id, which is the server's.  In page
order, the deleted ones last."
  (cl-flet ((strip (a) (assq-delete-all 'id (copy-tree a))))
    (let ((saved (pdf-annot--table-saved table))
          (annotations (pdf-annot--table-annotations table)))
      (nconc
       (cl-loop for number in (pdf-annot--table-numbers-in-order table)
                for current = (gethash number annotations)
                for on-file = (gethash number saved)
                if (null on-file) collect (list 'added (strip current))
                else if (not (equal current on-file))
                collect (list 'edited (strip on-file) (strip current)))
       (mapcar (lambda (deleted) (list 'deleted (strip (cdr deleted))))
               (reverse (pdf-annot--table-deleted table)))))))

(defun pdf-annot-write-unsaved (file &optional buffer origin)
  "Write the unsaved annotation changes of BUFFER to FILE, and return FILE.

BUFFER defaults to the current buffer.  FILE holds Lisp data that
`pdf-annot-apply-unsaved' reads.  ORIGIN, if non-nil, is a sentence for
the comment at the top of FILE, saying why pdf-tools wrote it, as lines
without the comment start.  This needs no server: the changes come from
the table Emacs keeps of the buffer's annotations."
  (interactive
   (list (read-file-name "Write unsaved annotations to: " nil nil nil
                         (pdf-annot--unsaved-file-name))))
  (let* ((buffer (or buffer (current-buffer)))
         (base (or (buffer-base-buffer buffer) buffer))
         (table (buffer-local-value 'pdf-annot--table base))
         (pdf (buffer-file-name base)))
    (unless (and table (pdf-annot--table-unsaved table))
      (user-error "%s has no unsaved annotations" (buffer-name buffer)))
    (with-temp-file file
      (insert (format ";; -*- mode: lisp-data -*-
;; The unsaved annotations of %s,
;; written by pdf-tools on %s.
%s;;
;; It holds only the changes not saved; the annotations saved in the
;; PDF are not in it.  To put the changes back, visit the PDF and run
;; M-x pdf-annot-apply-unsaved.
;; Each change is (added CURRENT), (edited ON-FILE CURRENT) or
;; (deleted ON-FILE): ON-FILE is the version on file of the annotation,
;; CURRENT its version with the change.

"
                      pdf (format-time-string "%F %T")
                      (if origin
                          (mapconcat (lambda (line) (concat ";; " line "\n"))
                                     (split-string origin "\n") "")
                        "")))
      ;; One key per line and one change after the other, so that the
      ;; changes start near the left margin.
      (let ((print-length nil)
            (print-level nil))
        (insert (format "(:pdf-tools-unsaved-annotations %d\n :file %S\n :changes\n ("
                        pdf-annot-unsaved-format pdf))
        (let ((first t))
          (dolist (change (pdf-annot--table-changes table))
            (unless first (insert "\n  "))
            (setq first nil)
            (insert (replace-regexp-in-string
                     "\n" "\n  "
                     (replace-regexp-in-string
                      "\n+\\'" "" (pp-to-string change))))))
        (insert "))\n")))
    file))

(defun pdf-annot--unsaved-file-name ()
  "Return a new file name for the unsaved changes of the current buffer.
Next to its file, or in `temporary-file-directory' if that directory is
not writable.  An existing file is never overwritten."
  (let* ((pdf (buffer-file-name (or (buffer-base-buffer) (current-buffer))))
         (dir (if (file-writable-p (file-name-directory pdf))
                  (file-name-directory pdf)
                temporary-file-directory))
         (base (expand-file-name (concat (file-name-nondirectory pdf)
                                         ".unsaved-annotations")
                                 dir))
         (file (concat base ".eld"))
         (n 1))
    (while (file-exists-p file)
      (setq file (format "%s-%d.eld" base n)
            n (1+ n)))
    file))

(defun pdf-annot-apply-unsaved (file &optional buffer)
  "Apply the annotation changes in FILE to the document of BUFFER.

FILE is written by `pdf-annot-write-unsaved'.  BUFFER defaults to the
current buffer.  Each annotation to edit or delete is found by its
version on file, as the resync finds it.  The changes become unsaved
changes of BUFFER.  Return the changes that found no annotation."
  (interactive
   (list (read-file-name "Apply unsaved annotations from: " nil nil t
                         (let ((pdf (buffer-file-name)))
                           (and pdf (concat pdf ".unsaved-annotations.eld"))))))
  (let* ((buffer (or buffer (current-buffer)))
         (data (with-temp-buffer
                 (insert-file-contents file)
                 (read (current-buffer))))
         (version (plist-get data :pdf-tools-unsaved-annotations))
         unplaced)
    (unless (eq (car data) :pdf-tools-unsaved-annotations)
      (user-error "%s holds no unsaved annotations of pdf-tools" file))
    (unless (and (integerp version) (<= version pdf-annot-unsaved-format))
      (user-error "%s is of format %s; this pdf-tools reads up to %d"
                  file version pdf-annot-unsaved-format))
    (with-current-buffer buffer
      (pdf-util-assert-pdf-buffer)
      (let ((from (plist-get data :file)))
        (unless (or (equal from (buffer-file-name
                                 (or (buffer-base-buffer) (current-buffer))))
                    (y-or-n-p (format "These annotations are of %s; apply \
them to %s? "
                                      from (buffer-name))))
          (user-error "Not applied")))
      (pdf-annot--table (current-buffer))
      ;; The hooks clear the images of the changed pages from the cache
      ;; and draw those pages again; a redisplay alone shows the cached
      ;; images, without the changes.
      (pdf-annot-with-atomic-modifications
        (let ((index (pdf-annot--table-index (pdf-info-getannots))))
          (dolist (change (plist-get data :changes))
            (pcase change
              (`(added ,current)
               (pdf-annot-run-modified-hooks
                :insert (pdf-annot-create
                         (pdf-annot--table-push-add current))))
              (`(edited ,on-file ,current)
               (let ((found (pdf-annot--table-take index on-file)))
                 (if found
                     (pdf-annot-run-modified-hooks
                      :change (pdf-annot-create
                              (pdf-annot--table-push-properties
                               current (alist-get 'id found))))
                   (push change unplaced))))
              (`(deleted ,on-file)
               (let ((found (pdf-annot--table-take index on-file)))
                 (if found
                     (progn (pdf-info-delannot (alist-get 'id found))
                            (pdf-annot-run-modified-hooks
                             :delete (pdf-annot-create found)))
                   (push change unplaced))))))))
      (if unplaced
          (message "%d of the changes found no annotation to change"
                   (length unplaced))
        (message "Applied the changes of %s" (file-name-nondirectory file))))
    (nreverse unplaced)))

(defun pdf-annot--table-keep (&optional origin)
  "Write the unsaved changes of the current buffer to a file, show it,
and return its name.  It is on `pdf-info-keep-unrestored-functions'.
ORIGIN is as for `pdf-annot-write-unsaved', and defaults to the server
not started again after crashes."
  (let ((file (pdf-annot--unsaved-file-name)))
    (pdf-annot-write-unsaved
     file nil
     (or origin
         "The epdfinfo server had died, and was not started again."))
    (display-buffer (find-file-noselect file))
    file))

;; * Auto-save

;; After each change of an annotation, the unsaved changes are written
;; to the auto-save file of the PDF's annotations, in the format of
;; `pdf-annot-write-unsaved'.  Saving the PDF deletes it if the buffer
;; wrote it since it was last saved, as Emacs does for its own auto-save
;; files.  Visiting a PDF whose auto-save file is newer asks whether to
;; recover the changes; `pdf-annot-recover-unsaved' puts them back.
;; Stage 4 of the design.

(defun pdf-annot--auto-save-file-name (&optional buffer)
  "Return the auto-save file of the annotations of BUFFER's PDF, or nil.
It is the auto-save name Emacs gives the file FILE.pdf.annotations.eld,
e.g. #FILE.pdf.annotations.eld#, in the place
`auto-save-file-name-transforms' says."
  (with-current-buffer (or buffer (current-buffer))
    (let ((pdf (buffer-file-name (or (buffer-base-buffer) (current-buffer)))))
      (when pdf
        (let ((buffer-file-name (concat pdf ".annotations.eld")))
          (make-auto-save-file-name))))))

(defvar-local pdf-annot--auto-saved nil
  "Non-nil if the buffer wrote its auto-save file since it was saved.
It is to the auto-save of annotations what `recent-auto-save-p' is to
Emacs's: only then does a save delete the file.  Set in the base
buffer.")

(defun pdf-annot--auto-save (&optional table)
  "Write the unsaved changes of TABLE to the auto-save file, or delete it.
TABLE defaults to the table of the current buffer, which is its own.
Nothing is written if `auto-save-default' is nil, or while TABLE does
not know every change not saved.  An error only shows a message: it
must not stop the change that came first."
  (let ((table (or table pdf-annot--table))
        (file (pdf-annot--auto-save-file-name)))
    (condition-case err
        (cond
         ((null file))
         ((and table (pdf-annot--table-pending-p table))
          (when auto-save-default
            (make-directory (file-name-directory file) t)
            (let ((inhibit-message t))
              (pdf-annot-write-unsaved
               file nil
               "It was written by the automatic save, after a change of an
annotation, and is deleted when the PDF is saved.  In a buffer
visiting the PDF, M-x pdf-annot-recover-unsaved puts the changes back."))
            (with-current-buffer (or (buffer-base-buffer) (current-buffer))
              (setq pdf-annot--auto-saved t))))
         ;; No change left: the file holds this buffer's changes, which
         ;; were undone.
         ((and (buffer-local-value 'pdf-annot--auto-saved
                                   (or (buffer-base-buffer) (current-buffer)))
               (file-exists-p file))
          (delete-file file)))
      (error
       (message "Could not auto-save the annotations of %s: %s"
                (buffer-name) (error-message-string err))))))

(defun pdf-annot--auto-save-delete (&optional force)
  "Delete the auto-save file of the current buffer's annotations, as
`delete-auto-save-file-if-necessary' does Emacs's: only if
`delete-auto-save-files' is non-nil and, unless FORCE is non-nil, the
buffer wrote the file since it was saved.  It is on `after-save-hook'."
  (when (pdf-annot--table-buffer-p (current-buffer))
    (with-current-buffer (or (buffer-base-buffer) (current-buffer))
      (let ((file (pdf-annot--auto-save-file-name)))
        (when (and file delete-auto-save-files
                   (or force pdf-annot--auto-saved)
                   (file-exists-p file))
          (delete-file file))
        (setq pdf-annot--auto-saved nil)))))

(defun pdf-annot--auto-save-forget ()
  "Take the buffer as not auto-saved since it was saved.
It is on `after-revert-hook': a revert keeps the auto-save file, as it
keeps Emacs's, and the next save does not delete it."
  (when (pdf-annot--table-buffer-p (current-buffer))
    (with-current-buffer (or (buffer-base-buffer) (current-buffer))
      (setq pdf-annot--auto-saved nil))))

(defun pdf-annot--auto-save-delete-on-kill ()
  "Offer to delete the auto-save file on killing the buffer, as Emacs
does for its own if `kill-buffer-delete-auto-save-files' is non-nil:
only if the buffer wrote it since it was saved."
  (when (and (bound-and-true-p kill-buffer-delete-auto-save-files)
             delete-auto-save-files
             ;; An indirect buffer leaves its base buffer the changes.
             (not (buffer-base-buffer))
             pdf-annot--auto-saved
             (let ((file (pdf-annot--auto-save-file-name)))
               (and file (file-exists-p file)))
             (yes-or-no-p "Delete auto-save file? "))
    (pdf-annot--auto-save-delete)))

(defun pdf-annot--auto-save-newer ()
  "Return the auto-save file of the current buffer's annotations if it
is newer than the PDF, or nil.  An indirect buffer visits no file, and
so has none."
  (let ((file (pdf-annot--auto-save-file-name))
        (pdf (buffer-file-name)))
    (and file pdf (file-exists-p file) (file-newer-than-file-p file pdf)
         file)))

;;;###autoload
(defun pdf-annot--auto-save-check ()
  "Offer to recover the annotations of a newer auto-save file.
`pdf-view-mode' calls this.  The question waits for a timer, so that
it comes after the buffer is set up and shown, and a program visiting
the PDF does not wait for the answer.  In batch Emacs, which has no one
to answer, it only says that the file is there."
  (when (pdf-annot--auto-save-newer)
    (if noninteractive
        (message "%s has unsaved annotations from an automatic save; \
consider M-x pdf-annot-recover-unsaved"
                 (buffer-name))
      (run-at-time 0 nil #'pdf-annot--auto-save-ask (current-buffer)))))

(defun pdf-annot--auto-save-ask (buffer)
  "Ask whether to recover the annotations of BUFFER's auto-save file.
On yes, `pdf-annot-recover-unsaved' puts them back, and the file stays
until the PDF is saved.  On no, the file stays too, and the next change
of an annotation writes over it, as Emacs's own auto-save does."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((file (and (derived-mode-p 'pdf-view-mode)
                       (pdf-annot--auto-save-newer))))
        (when file
          (if (y-or-n-p
               (format "%s has unsaved annotations from an automatic \
save (%s); recover them? "
                       (buffer-name)
                       (format-time-string
                        "%F %R" (file-attribute-modification-time
                                 (file-attributes file)))))
              (pdf-annot-recover-unsaved)
            (message "M-x pdf-annot-recover-unsaved recovers them until \
the next change of an annotation")))))))

(defun pdf-annot-recover-unsaved ()
  "Put back the unsaved annotations of the automatic save of this PDF.
They become unsaved changes of the buffer, as when they were made."
  (interactive)
  (pdf-util-assert-pdf-buffer)
  (let ((file (pdf-annot--auto-save-file-name)))
    (unless (and file (file-exists-p file))
      (user-error "%s has no automatic save of annotations" (buffer-name)))
    (pdf-annot-apply-unsaved file)))

(defun pdf-annot--table-prepare (file-or-buffer)
  "Read the table of FILE-OR-BUFFER, if it is not read yet.
It is on `pdf-info-before-annotation-change-functions': the table has to
know the document before a change, to tell the change from what the file
has."
  (let ((buffer (pdf-annot--table-document-buffer file-or-buffer)))
    (when buffer
      (pdf-annot--table buffer))))

(defun pdf-annot--table-lost-track (what)
  "Drop the table, which lost track of the server's document, and warn.
WHAT says how.  The buffer stays modified until it is saved: a table
read now could not tell the changes not saved from the file."
  (setq pdf-annot--table nil)
  (set-buffer-modified-p t)
  (display-warning
   'pdf-tools
   (format "The annotations Emacs keeps for %s no longer match the \
document epdfinfo has: %s.  The buffer stays modified until you save \
it.  This is a bug in pdf-tools; please report it at \
https://github.com/alberti42/pdf-tools/issues, with the steps that \
led to it."
           (buffer-name) what)
   :error))

(defun pdf-annot--table-note-change (operation value file-or-buffer)
  "Record in the table a change the server made.
It is on `pdf-info-annotation-change-functions', which see for
OPERATION, VALUE and FILE-OR-BUFFER.  Then set the buffer's modified
flag from the changes not saved.  The table is read before each change,
so a change it cannot place is a bug: see
`pdf-annot--table-lost-track'."
  (let ((buffer (pdf-annot--table-document-buffer file-or-buffer)))
    (when buffer
      (with-current-buffer (or (buffer-base-buffer buffer) buffer)
        (let* ((table pdf-annot--table)
               (number (and table
                            (memq operation '(edit delete))
                            (gethash (if (eq operation 'edit)
                                         (alist-get 'id value)
                                       value)
                                     (pdf-annot--table-numbers table)))))
          (pcase operation
            ((guard (null table))
             (pdf-annot--table-lost-track
              (format "%s of an annotation, with no table" operation)))
            ('add
             (pdf-annot--table-insert table value)
             (pdf-annot--table-update-modified table))
            ((guard (null number))
             (pdf-annot--table-lost-track
              (format "%s of %s, which it does not know"
                      operation
                      (if (eq operation 'edit) (alist-get 'id value) value))))
            ('edit
             (puthash number (copy-tree value)
                      (pdf-annot--table-annotations table))
             (pdf-annot--table-update-modified table))
            ('delete
             (let* ((annotations (pdf-annot--table-annotations table))
                    (page (alist-get 'page (gethash number annotations)))
                    (file (gethash number (pdf-annot--table-saved table))))
               (when file
                 (push (cons number file) (pdf-annot--table-deleted table))
                 (remhash number (pdf-annot--table-saved table)))
               (remhash number annotations)
               (remhash value (pdf-annot--table-numbers table))
               (puthash page (delq number
                                   (gethash page
                                            (pdf-annot--table-pages table)))
                        (pdf-annot--table-pages table)))
             (pdf-annot--table-update-modified table))))))))

(defun pdf-annot--table-forget ()
  "Drop the table of the current buffer's document.
It is on `pdf-info-close-document-hook': the server names the
annotations anew when it opens the document again."
  (with-current-buffer (or (buffer-base-buffer) (current-buffer))
    (setq pdf-annot--table nil)))

(add-hook 'pdf-info-before-annotation-change-functions
          #'pdf-annot--table-prepare)
(add-hook 'pdf-info-annotation-change-functions #'pdf-annot--table-note-change)
(add-hook 'after-save-hook #'pdf-annot--table-mark-saved)
(add-hook 'after-save-hook #'pdf-annot--auto-save-delete)
(add-hook 'after-revert-hook #'pdf-annot--auto-save-forget)
(add-hook 'kill-buffer-hook #'pdf-annot--auto-save-delete-on-kill)
(add-hook 'pdf-info-restore-document-functions #'pdf-annot--table-restore)
(add-hook 'pdf-info-unrestored-document-functions
          #'pdf-annot--table-unrestored-p)
(add-hook 'pdf-info-keep-unrestored-functions #'pdf-annot--table-keep)
(add-hook 'pdf-info-close-document-hook #'pdf-annot--table-forget)

;; * ================================================================== *
;; * Annotation Basics
;; * ================================================================== *

(defun pdf-annot-create (alist &optional buffer)
  "Create a annotation from ALIST in BUFFER.

ALIST should be a property list as returned by
`pdf-cache-getannots'.  BUFFER should be the buffer of the
corresponding PDF document. It defaults to the current buffer."

  (cons `(buffer . ,(or buffer (current-buffer)))
        alist))

(defun pdf-annot-getannots (&optional pages types buffer)
  "Return a list of annotations on PAGES of TYPES in BUFFER.

See `pdf-info-normalize-pages' for valid values of PAGES.  TYPES
may be a symbol or list of symbols denoting annotation types.

PAGES defaults to all pages, TYPES to all types and BUFFER to the
current buffer."

  (pdf-util-assert-pdf-buffer buffer)
  (unless buffer
    (setq buffer (current-buffer)))
  (unless (listp types)
    (setq types (list types)))
  (with-current-buffer buffer
    (let (result)
      (dolist (a (if (pdf-annot--table-buffer-p buffer)
                     (pdf-annot--table-getannots (pdf-annot--table buffer)
                                                 pages)
                   (pdf-info-getannots pages)))
        (when (or (null types)
                  (memq (pdf-annot-get a 'type) types))
          (push (pdf-annot-create a) result)))
      result)))

(defun pdf-annot-getannot (id &optional buffer)
  "Return the annotation object for annotation ID.

Optionally take the BUFFER name of the PDF buffer. When none is
provided, the `current-buffer' is picked up."
  (let ((document (get-buffer (or buffer (current-buffer)))))
    (pdf-annot-create
     (or (and (pdf-annot--table-buffer-p document)
              (pdf-annot--table-getannot (pdf-annot--table document) id))
         (pdf-info-getannot id buffer))
     buffer)))

(defun pdf-annot-get (a property &optional default)
  "Get annotation A's value of PROPERTY.

Return DEFAULT, if value is nil."
  (or (cdr (assq property a)) default))

(defun pdf-annot-put (a property value)
  "Set annotation A's PROPERTY to VALUE.

Unless VALUE is `equal' to the current value, sets A's buffer's
modified flag and runs the hook `pdf-annot-modified-functions'.

Signals an error, if PROPERTY is not modifiable.

Returns the modified annotation."

  (declare (indent 2))
  (setq a (pdf-annot--ensure-fresh a))
  (unless (equal value (pdf-annot-get a property))
    (unless (pdf-annot-property-modifiable-p a property)
      (error "Property `%s' is read-only for this annotation"
             property))
    (with-current-buffer (pdf-annot-get-buffer a)
      (setq a (pdf-annot-create
               (pdf-info-editannot
                (pdf-annot-get-id a)
                `((,property . ,value)))))
      (pdf-annot-run-modified-hooks :change a)))
  a)

(defun pdf-annot-run-modified-hooks (&optional operation &rest annotations)
  "Run `pdf-annot-modified-functions' using OPERATION on ANNOTATIONS.

OPERATION should be one of nil, :change, :insert or :delete.  If
nil, annotations should be empty.

Redisplay modified pages.

If `pdf-annot-inhibit-modification-hooks' in non-nil, this just
saves ANNOTATIONS and does not call the hooks until later, when
the variable is nil and this function is called again."

  (unless (memq operation '(nil :insert :change :delete))
    (error "Invalid operation: %s" operation))
  (when (and (null operation) annotations)
    (error "Missing operation argument"))

  (when operation
    (let ((list (plist-get pdf-annot-delayed-modified-annotations operation)))
      (dolist (a annotations)
        (cl-pushnew a list :test 'pdf-annot-equal))
      (setq pdf-annot-delayed-modified-annotations
            (plist-put pdf-annot-delayed-modified-annotations
                       operation list))))
  (unless pdf-annot-inhibit-modification-hooks
    (let* ((changed (plist-get pdf-annot-delayed-modified-annotations :change))
           (inserted (mapcar (lambda (a)
                               (or (car (cl-member a changed :test 'pdf-annot-equal))
                                   a))
                             (plist-get pdf-annot-delayed-modified-annotations :insert)))
           (deleted (plist-get pdf-annot-delayed-modified-annotations :delete))
           (union (cl-union (cl-union changed inserted :test 'pdf-annot-equal)
                            deleted :test 'pdf-annot-equal))
           (closure (lambda (arg)
                      (when arg
                        (cl-case arg
                          (:inserted (copy-sequence inserted))
                          (:changed (copy-sequence changed))
                          (:deleted (copy-sequence deleted))
                          (t (copy-sequence union))))))
           (pages (mapcar (lambda (a) (pdf-annot-get a 'page)) union)))
      (when union
        (unwind-protect
            (run-hook-with-args
             'pdf-annot-modified-functions closure)
          (setq pdf-annot-delayed-modified-annotations nil)
          (apply #'pdf-view-redisplay-pages pages))))))

(defun pdf-annot-equal (a1 a2)
  "Return non-nil, if annotations A1 and A2 are equal.

Two annotations are equal, if they belong to the same buffer and
have identical id properties."
  (and (eq (pdf-annot-get-buffer a1)
           (pdf-annot-get-buffer a2))
       (eq (pdf-annot-get-id a1)
           (pdf-annot-get-id a2))))

(defun pdf-annot-get-buffer (a)
  "Return annotation A's buffer."
  (pdf-annot-get a 'buffer))

(defun pdf-annot-get-id (a)
  "Return id property of annotation A."
  (pdf-annot-get a 'id))

(defun pdf-annot--ensure-fresh (a)
  "Return a fresh version of annotation A from the server.
If the annotation does not exist anymore, signal an error."
  (let ((id (pdf-annot-get-id a)))
    (or (cl-find id
                 (pdf-annot-getannots (pdf-annot-get a 'page) nil (pdf-annot-get-buffer a))
                 :key #'pdf-annot-get-id)
        (user-error "No such annotation: %s" id))))

(defun pdf-annot-get-type (a)
  "Return type property of annotation A."
  (pdf-annot-get a 'type))

(defun pdf-annot-get-display-edges (a)
  "Return a list of EDGES used for display for annotation A.

This returns a list of \(LEFT TOP RIGHT BOT\) demarking the
rectangles of the page where A is rendered."

  (or (pdf-annot-get a 'markup-edges)
      (list (pdf-annot-get a 'edges))))

(defun pdf-annot-delete (a)
  "Delete annotation A.

Sets A's buffer's modified flag and runs the hook
`pdf-annot-modified-functions'.

This function always returns nil."
  (interactive
   (list (pdf-annot-read-annotation
          "Click on the annotation you wish to delete")))
  (setq a (pdf-annot--ensure-fresh a))
  (with-current-buffer (pdf-annot-get-buffer a)
    (pdf-info-delannot
     (pdf-annot-get-id a))
    (pdf-annot-edit-contents--close-deleted a)
    (pdf-annot-run-modified-hooks :delete a))
  (when (called-interactively-p 'any)
    (message "Annotation deleted"))
  nil)

(defun pdf-annot-text-annotation-p (a)
  "Return non-nil if annotation A is of type text."
  (eq 'text (pdf-annot-get a 'type)))

(defun pdf-annot-markup-annotation-p (a)
  "Return non-nil if annotation A is a known markup type.

Annotation types are defined in `pdf-annot-markup-annotation-types'."
  (not (null
        (memq (pdf-annot-get a 'type)
              pdf-annot-markup-annotation-types))))

(defun pdf-annot-property-modifiable-p (a property)
  "Return non-nil if PROPERTY for annotation A is editable."
  (or (memq property '(edges color flags contents))
      (and (pdf-annot-markup-annotation-p a)
           (memq property '(label opacity popup popup-is-open)))
      (and (pdf-annot-text-annotation-p a)
           (memq property '(icon is-open)))))

(defun pdf-annot-activate-annotation (a)
  "Run handler functions on A to activate the annotation.

Activation functions are defined in `pdf-annot-activate-handler-functions'."
  (or (run-hook-with-args-until-success
       'pdf-annot-activate-handler-functions
       a)
      (pdf-annot-default-activate-handler a)))

(defun pdf-annot-default-activate-handler (a)
  "The default activation function to run on annotation A.

Activation functions are defined in `pdf-annot-activate-handler-functions'."
  (cond
   ((pdf-annot-has-attachment-p a)
    (pdf-annot-pop-to-attachment a))
   (t (pdf-annot-edit-contents a))))


;; * ================================================================== *
;; * Handling attachments
;; * ================================================================== *

(defun pdf-annot-has-attachment-p (a)
  "Return non-nil if annotation A's has data attached."
  (eq 'file (pdf-annot-get a 'type)))

(defun pdf-annot-get-attachment (a &optional do-save)
  "Retrieve annotation A's attachment.

The DO-SAVE argument is given to
`pdf-info-getattachment-from-annot', which see."
  (unless (pdf-annot-has-attachment-p a)
    (error "Annotation has no data attached: %s" a))
  (setq a (pdf-annot--ensure-fresh a))
  (pdf-info-getattachment-from-annot
   (pdf-annot-get-id a)
   do-save
   (pdf-annot-get-buffer a)))

(defun pdf-annot-attachment-base-directory ()
  "Return the base directory for saving attachments."
  (let ((dir (pdf-util-expand-file-name "attachments")))
    (unless (file-exists-p dir)
      (make-directory dir))
    dir))

(defun pdf-annot-attachment-delete-base-directory ()
  "Delete all saved attachment files of the current buffer."
  (setq pdf-annot--attachment-file-alist nil)
  (delete-directory (pdf-annot-attachment-base-directory) t))

(defun pdf-annot-attachment-unique-filename (attachment)
  "Return a unique absolute filename for ATTACHMENT."
  (let* ((filename (or (cdr (assq 'filename attachment))
                       "attachment"))
         (id (cdr (assq 'id attachment)))
         (unique
          (or (cdr (assoc id pdf-annot--attachment-file-alist))
              (let* ((sans-ext
                      (expand-file-name
                       (concat (file-name-as-directory ".")
                               (file-name-sans-extension filename))
                       (pdf-annot-attachment-base-directory)))
                     (ext (file-name-extension filename))
                     (newname (concat sans-ext "." ext))
                     (i 0))
                (while (rassoc newname pdf-annot--attachment-file-alist)
                  (setq newname (format "%s-%d.%s" sans-ext (cl-incf i) ext)))
                (push (cons id newname) pdf-annot--attachment-file-alist)
                newname)))
         (directory (file-name-directory unique)))
    (unless (file-exists-p directory)
      (make-directory directory t))
    unique))


(defun pdf-annot-attachment-save (attachment &optional regenerate-p)
  "Save ATTACHMENT's data to a unique filename and return its name.

If REGENERATE-P is non-nil, copy attachment's file even if the
copy already exists.

Signal an error, if ATTACHMENT has no, or a non-existing, `file'
property, i.e. it was retrieved with an unset do-save argument.
See `pdf-info-getattachments'"

  (let ((datafile (cdr (assq 'file attachment))))
    (unless (and datafile
                 (file-exists-p datafile))
      (error "Attachment's file property is invalid"))
    (let* ((filename
            (pdf-annot-attachment-unique-filename attachment)))
      (when (or regenerate-p
                (not (file-exists-p filename)))
        (copy-file datafile filename nil nil t t))
      filename)))

(defun pdf-annot-find-attachment-noselect (a)
  "Find annotation A's attachment in a buffer, without selecting it.

Signals an error, if A has no data attached."
  (let ((attachment (pdf-annot-get-attachment a t)))
    (unwind-protect
        (find-file-noselect
         (pdf-annot-attachment-save attachment))
      (let ((tmpfile (cdr (assq 'file attachment))))
        (when (and tmpfile
                   (file-exists-p tmpfile))
          (delete-file tmpfile))))))

(defun pdf-annot-attachment-dired (&optional regenerate-p)
  "List all attachments in a Dired buffer.

If REGENERATE-P is non-nil, create attachment's files even if
they already exist.  Interactively REGENERATE-P is non-nil if a
prefix argument was given.

Return the Dired buffer."
  (interactive (list current-prefix-arg))
  (let ((attachments (pdf-info-getattachments t)))
    (unwind-protect
        (progn
          (dolist (a (pdf-annot-getannots nil 'file))
            (push (pdf-annot-get-attachment a t)
                  attachments ))
          (dolist (att attachments)
            (pdf-annot-attachment-save att regenerate-p))
          (unless attachments
            (error "Document has no data attached"))
          (dired (pdf-annot-attachment-base-directory)))
      (dolist (att attachments)
        (let ((tmpfile (cdr (assq 'file att))))
          (when (and tmpfile (file-exists-p tmpfile))
            (delete-file tmpfile)))))))

(defun pdf-annot-display-attachment (a &optional display-action select-window-p)
  "Display file annotation A's data in a buffer.

DISPLAY-ACTION should be a valid `display-buffer' action.  If
nil, `pdf-annot-attachment-display-buffer-action' is used.

Select the window, if SELECT-WINDOW-P is non-nil.

Return the window attachment is displayed in."

  (interactive
   (list (pdf-annot-read-annotation
          "Select a file annotation by clicking on it")))
  (let* ((buffer (pdf-annot-find-attachment-noselect a))
         (window (display-buffer
                  buffer (or display-action
                             pdf-annot-attachment-display-buffer-action))))
    (when select-window-p
      (select-window window))
    window))

(defun pdf-annot-pop-to-attachment (a)
  "Display annotation A's attachment in a window and select it."
  (interactive
   (list (pdf-annot-read-annotation
          "Select a file annotation by clicking on it")))
  (pdf-annot-display-attachment a nil t))


;; * ================================================================== *
;; * Interfacing with the display
;; * ================================================================== *

(defun pdf-annot-image-position (a &optional image-size)
  "Return the position of annotation A in image coordinates.

IMAGE-SIZE should be a cons \(WIDTH . HEIGHT\) and defaults to
the page-image of the selected window."

  (unless image-size
    (pdf-util-assert-pdf-window)
    (setq image-size (pdf-view-image-size)))
  (let ((e (pdf-util-scale
            (pdf-annot-get a 'edges)
            image-size)))
    (pdf-util-with-edges (e)
      `(,e-left . ,e-top))))

(defun pdf-annot-image-set-position (a x y &optional image-size)
  "Set annotation A's position to X,Y in image coordinates.

See `pdf-annot-image-position' for IMAGE-SIZE."

  (unless image-size
    (pdf-util-assert-pdf-window)
    (setq image-size (pdf-view-image-size)))
  (let* ((edges (pdf-annot-get a 'edges))
         (x (/ x (float (car image-size))))
         (y (/ y (float (cdr image-size)))))
    (pdf-util-with-edges (edges)
      (let* ((w edges-width)
             (h edges-height)
             (x (max 0 (min x (- 1 w))))
             (y (max 0 (min y (- 1 h)))))
        (pdf-annot-put a 'edges
          (list x y -1 -1))))))

(defun pdf-annot-image-size (a &optional image-size)
  "Return the size of annotation A in image coordinates.

Returns \(WIDTH . HEIGHT\).

See `pdf-annot-image-position' for IMAGE-SIZE."
  (unless image-size
    (pdf-util-assert-pdf-window)
    (setq image-size (pdf-view-image-size)))
  (let ((edges (pdf-util-scale
                (pdf-annot-get a 'edges) image-size)))
    (pdf-util-with-edges (edges)
      (cons edges-width edges-height))))

(defun pdf-annot-image-set-size (a &optional width height image-size)
  "Set annotation A's size in image to WIDTH and/or HEIGHT.

See `pdf-annot-image-position' for IMAGE-SIZE."
  (unless image-size
    (pdf-util-assert-pdf-window)
    (setq image-size (pdf-view-image-size)))
  (let* ((edges (pdf-annot-get a 'edges))
         (w (and width
                 (/ width (float (car image-size)))))
         (h (and height
                 (/ height (float (cdr image-size))))))
    (pdf-util-with-edges (edges)
      (pdf-annot-put a 'edges
        (list edges-left
              edges-top
              (if w (+ edges-left w) edges-right)
              (if h (+ edges-top h) edges-bot))))))

(defun pdf-annot-at-position (pos)
  "Return annotation at POS in the selected window.

POS should be an absolute image position as a cons \(X . Y\).
Alternatively POS may also be an event position, in which case
`posn-window' and `posn-object-x-y' is used to find the image
position.

Return nil, if no annotation was found."
  (let (window)
    (when (posnp pos)
      (setq window (posn-window pos)
            pos (posn-object-x-y pos)))
    (save-selected-window
      (when window (select-window window 'norecord))
      (let* ((annots (pdf-annot-getannots (pdf-view-current-page)))
             (size (pdf-view-image-size))
             (rx (/ (car pos) (float (car size))))
             (ry (/ (cdr pos) (float (cdr size))))
             (rpos (cons rx ry)))
        (or (cl-some (lambda (a)
                       (and (cl-some
                             (lambda (e)
                               (pdf-util-edges-inside-p e rpos))
                             (pdf-annot-get-display-edges a))
                            a))
                     annots)
            (error "No annotation at this position"))))))

(defun pdf-annot-mouse-move (event &optional annot)
  "Start moving an annotation at EVENT's position.

EVENT should be a mouse event originating the request and is used
as a reference point.

ANNOT is the annotation to operate on and defaults to the
annotation at EVENT's start position.

This function does not return until the operation is completed,
i.e. a non mouse-movement event is read."

  (interactive (pdf-view-interactive "@e"))
  (pdf-util-assert-pdf-window (posn-window (event-start event)))
  (select-window (posn-window (event-start event)))
  (let* ((mpos (posn-object-x-y (event-start event)))
         (a (or annot
                (pdf-annot-at-position mpos))))
    (setq a (pdf-annot--ensure-fresh a))
    (unless a
      (error "No annotation at this position: %s" mpos))
    (let* ((apos (pdf-annot-image-position a))
           (offset (cons (- (car mpos) (car apos))
                         (- (cdr mpos) (cdr apos))))
           (window (selected-window))
           make-pointer-invisible)
      (when (pdf-util-track-mouse-dragging (ev 0.1)
              (when (and (eq window (posn-window (event-start ev)))
                         (eq 'image (car-safe (posn-object (event-start ev)))))
                (let ((pdf-view-inhibit-hotspots t)
                      (pdf-annot-inhibit-modification-hooks t)
                      (pdf-cache-image-inihibit t)
                      (xy (posn-object-x-y (event-start ev))))
                  (pdf-annot-image-set-position
                   a (- (car xy) (car offset))
                   (- (cdr xy) (cdr offset)))
                  (pdf-view-redisplay))))
        (pdf-annot-run-modified-hooks)))
    nil))

(defun pdf-annot-hotspot-function (page size)
  "Create image hotspots for page PAGE of size SIZE."
  (apply #'nconc (mapcar (lambda (a)
                           (unless (eq (pdf-annot-get a 'type)
                                       'link)
                             (pdf-annot-create-hotspots a size)))
                         (pdf-annot-getannots page))))

(defun pdf-annot-create-hotspots (a size)
  "Return a list of image hotspots for annotation A.

SIZE is a cons (SX . SY), by which edges are scaled."
  (let ((id (pdf-annot-get-id a))
        (edges (pdf-util-scale
                (pdf-annot-get-display-edges a)
                size 'round))
        (moveable-p (memq (pdf-annot-get a 'type)
                          '(file text)))
        hotspots)
    (dolist (e edges)
      (pdf-util-with-edges (e)
        (push `((rect . ((,e-left . ,e-top) . (,e-right . ,e-bot)))
                ,id
                (pointer
                 hand
                 help-echo
                 ,(pdf-annot-print-annotation a)))
              hotspots)))
    (pdf-annot-create-hotspot-binding id moveable-p a)
    hotspots))

;; FIXME: Define a keymap as a template for this. Much cleaner.
(defun pdf-annot-create-hotspot-binding (id moveable-p annotation)
  "Create a local keymap for interacting with ANNOTATION using the mouse.

ID is the identifier for the ANNOTATION, as returned
`pdf-annot-get-id'. MOVEABLE-P indicates whether the annotation
is moveable."
  ;; Nothing acts on an annotation of a page that still shows a document
  ;; since closed, see `pdf-view-page-stale-p'.
  ;; Activating
  (local-set-key
   (vector id 'mouse-1)
   (lambda ()
     (interactive "@")
     (unless (pdf-view-page-stale-p nil (pdf-annot-get annotation 'page))
       (pdf-annot-activate-annotation annotation))))
  ;; Move
  (when moveable-p
    (local-set-key
     (vector id 'down-mouse-1)
     (lambda (ev)
       (interactive "@e")
       (unless (pdf-view-page-stale-p nil (pdf-annot-get annotation 'page))
         (pdf-annot-mouse-move ev annotation)))))
  ;; Context Menu
  (local-set-key
   (vector id 'down-mouse-3)
   (lambda ()
     (interactive "@")
     (unless (pdf-view-page-stale-p nil (pdf-annot-get annotation 'page))
       (popup-menu (pdf-annot-create-context-menu annotation)))))
  ;; Everything else
  (local-set-key
   (vector id t)
   'pdf-util-image-map-mouse-event-proxy))

(defun pdf-annot-show-annotation (a &optional highlight-p window)
  "Make annotation A visible.

Turn to A's page in WINDOW, and scroll it if necessary.

If HIGHLIGHT-P is non-nil, visually distinguish annotation A from
other annotations."

  (save-selected-window
    (when window (select-window window 'norecord))
    (pdf-util-assert-pdf-window)
    (let ((page (pdf-annot-get a 'page))
          (size (pdf-view-image-size))
          (record (bound-and-true-p pdf-history-minor-mode)))
      (when record (pdf-history-before-jump))
      (unless (= page (pdf-view-current-page))
        (pdf-view-goto-page page))
      (let ((edges (pdf-annot-get-display-edges a)))
        (when highlight-p
          (pdf-view-display-image
           (pdf-view-create-image
               (pdf-cache-renderpage-highlight
                page (car size)
                `("white" "steel blue" 0.35 ,@edges))
             :map (pdf-view-apply-hotspot-functions
                   window page size)
             :width (car size))
           page))
        (pdf-util-scroll-to-edges
         (pdf-util-scale-relative-to-pixel (car edges))))
      (when record (pdf-history-after-jump)))))

(defun pdf-annot-read-annotation (&optional prompt)
  "Let the user choose a annotation a mouse click using PROMPT."
  (pdf-annot-at-position
   (pdf-util-read-image-position
    (or prompt "Choose a annotation by clicking on it"))))


;; * ================================================================== *
;; * Creating annotations
;; * ================================================================== *

(defun pdf-annot-add-annotation (type edges &optional property-alist page)
  "Create and add a new annotation of type TYPE to the document.

TYPE determines the kind of annotation to add and maybe one of
`text', `squiggly', `underline', `strike-out' or `highlight'.

EDGES determines where the annotation will appear on the page.
If type is `text', this should be a single list of \(LEFT TOP
RIGHT BOT\).  Though, in this case only LEFT and TOP are used,
since the size of text annotations is fixed. Otherwise EDGES may
be a list of such elements.  All values should be image relative
coordinates, i.e. in the range \[0;1\].

PROPERTY-ALIST is a list of annotation properties, which will be
put on the created annotation.

PAGE determines the page of the annotation. It defaults to the
page currently displayed in the selected window.

Signal an error, if PROPERTY-ALIST contains non-modifiable
properties or PAGE is nil and the selected window does not
display a PDF document or creating annotations of type TYPE is
not supported.

Set buffers modified flag and calls
`pdf-annot-activate-annotation' if
`pdf-annot-activate-created-annotations' is non-nil.

Return the new annotation."

  (unless (memq type (pdf-info-creatable-annotation-types))
    (error "Unsupported annotation type: %s" type))
  (unless page
    (pdf-util-assert-pdf-window)
    (setq page (pdf-view-current-page)))
  (unless (consp (car-safe edges))
    (setq edges (list edges)))
  (when (and (eq type 'text)
             (> (length edges) 1))
    (error "Edges argument should be a single edge-list for text annotations"))
  (let* ((selection-style pdf-view-selection-style)
         (non-markup (pcase type
                       ('text t)
                       ('highlight pdf-view--have-rectangle-region)))
         (a (apply #'pdf-info-addannot
                   page
                   (if non-markup
                       (car edges)
                     (apply #'pdf-util-edges-union
                            (apply #'append
                                   (mapcar
                                    (lambda (e)
                                      (pdf-info-getselection page e selection-style))
                                    edges))))
                   type
                   selection-style
                   nil
                   (unless non-markup edges)))
         (id (pdf-annot-get-id a)))
    (when property-alist
      (condition-case err
          (setq a (pdf-info-editannot id property-alist))
        (error
         (pdf-info-delannot id)
         (signal (car err) (cdr err)))))
    (setq a (pdf-annot-create a))
    (pdf-annot-run-modified-hooks :insert a)
    (when pdf-annot-activate-created-annotations
      (pdf-annot-activate-annotation a))
    a))

(defun pdf-annot-add-text-annotation (pos &optional icon property-alist page)
  "Add a new text annotation at POS on PAGE in the selected window.

POS should be a image position object or a cons \(X . Y\), both
being image coordinates.

ICON determines how the annotation is displayed and should be
listed in `pdf-annot-standard-text-icons'.  Any other value is ok
as well, but will render the annotation invisible.

Adjust X and Y accordingly, if the position would render the
annotation off-page.

Merge ICON as a icon property with PROPERTY-ALIST and
`pdf-annot-default-annotation-properties' and apply the
result to the created annotation.

See also `pdf-annot-add-annotation'.

Return the new annotation."

  (interactive
   (progn (pdf-view-assert-images)
          (let* ((posn (pdf-util-read-image-position
                        "Click where a new text annotation should be added ..."))
                 (window (posn-window posn)))
            (select-window window)
            (list posn))))
  (pdf-util-assert-pdf-window)
  (when (posnp pos)
    (setq page (or page (1+ (/ (posn-point pos) 4))))
    (setq pos (posn-object-x-y pos)))
  (let ((isize (pdf-view-image-size))
        (x (car pos))
        (y (cdr pos)))
    (unless (and (>= x 0)
                 (< x (car isize)))
      (signal 'args-out-of-range (list pos)))
    (unless (and (>= y 0)
                 (< y (cdr isize)))
      (signal 'args-out-of-range (list pos)))
    (let ((size (pdf-util-scale-points-to-pixel
                 pdf-annot-text-annotation-size 'round)))
      (setcar size (min (car size) (car isize)))
      (setcdr size (min (cdr size) (cdr isize)))
      (cl-decf x (max 0 (- (+ x (car size)) (car isize))))
      (cl-decf y (max 0 (- (+ y (cdr size)) (cdr isize))))
      (pdf-annot-add-annotation
       'text (pdf-util-scale-pixel-to-relative
              (list x y -1 -1))
       (pdf-annot-merge-alists
        (and icon `((icon . ,icon)))
        property-alist
        (cdr (assq 'text pdf-annot-default-annotation-properties))
        (cdr (assq t pdf-annot-default-annotation-properties))
        `((color . ,(car pdf-annot-color-history))))
       page))))

(defun pdf-annot-mouse-add-text-annotation (ev)
  "Add a text annotation using the mouse.

EV describes the captured mouse event."
  (interactive (pdf-view-interactive "@e"))
  (pdf-annot-add-text-annotation
   (if (eq (car-safe ev)
           'menu-bar)
       (let (echo-keystrokes)
         (message nil)
         (pdf-util-read-image-position
          "Click where a new text annotation should be added ..."))
     (event-start ev))))

(defun pdf-annot-add-markup-annotation (region type &optional color
                                                      property-alist)
  "Add a new markup annotation in the selected window.

REGION determines the marked up area and should be a cons cell
\(PAGE . LIST-OF-EDGES\) where LIST-OF-EDGES should be list
of \(LEFT TOP RIGHT BOT\), each value a relative coordinate.

TYPE should be one of `squiggly', `underline', `strike-out' or
`highlight'.

Merge COLOR as a color property with PROPERTY-ALIST and
`pdf-annot-default-annotation-properties' and apply the
result to the created annotation.

See also `pdf-annot-add-annotation'.

Return the new annotation."
  (interactive
   (progn (pdf-view-assert-images)
          (list (pdf-view-active-region t)
                (let ((type (completing-read "Markup type (default highlight): "
                                             '("squiggly" "highlight" "underline" "strike-out")
                                             nil t)))
                  (if (equal type "") 'highlight (intern type)))
                (pdf-annot-read-color))))
  (pdf-util-assert-pdf-window)
  (pdf-annot-add-annotation
   type
   (cdr region)
   (pdf-annot-merge-alists
    (and color `((color . ,color)))
    property-alist
    (cdr (assq type pdf-annot-default-annotation-properties))
    (cdr (assq t pdf-annot-default-annotation-properties))
    (when pdf-annot-color-history
      `((color . ,(car pdf-annot-color-history))))
    '((color . "#ffff00")))
   (car region)))

(defun pdf-annot-add-squiggly-markup-annotation (list-of-edges
                                                 &optional color property-alist)
  "Add a new squiggly annotation in the selected window.

LIST-OF-EDGES defines the annotation boundary. COLOR defines the
annotation color and PROPERTY-ALIST defines additional annotation
properties. See also `pdf-annot-add-markup-annotation'."
  (interactive (progn (pdf-view-assert-images)
                      (list (pdf-view-active-region t))))
  (pdf-annot-add-markup-annotation list-of-edges 'squiggly color property-alist))

(defun pdf-annot-add-underline-markup-annotation (list-of-edges
                                                  &optional color property-alist)
  "Add a new underline annotation in the selected window.

LIST-OF-EDGES defines the annotation boundary. COLOR defines the
annotation color and PROPERTY-ALIST defines additional annotation
properties. See also `pdf-annot-add-markup-annotation'."
  (interactive (progn (pdf-view-assert-images)
                      (list (pdf-view-active-region t))))
  (pdf-annot-add-markup-annotation list-of-edges 'underline color property-alist))

(defun pdf-annot-add-strikeout-markup-annotation (list-of-edges
                                                  &optional color property-alist)
  "Add a new strike-out annotation in the selected window.

LIST-OF-EDGES defines the annotation boundary. COLOR defines the
annotation color and PROPERTY-ALIST defines additional annotation
properties. See also `pdf-annot-add-markup-annotation'."
  (interactive (progn (pdf-view-assert-images)
                      (list (pdf-view-active-region t))))
  (pdf-annot-add-markup-annotation list-of-edges 'strike-out color property-alist))

(defun pdf-annot-add-highlight-markup-annotation (list-of-edges
                                                  &optional color property-alist)
  "Add a new highlight annotation in the selected window.

LIST-OF-EDGES defines the annotation boundary. COLOR defines the
annotation color and PROPERTY-ALIST defines additional annotation
properties. See also `pdf-annot-add-markup-annotation'."
  (interactive (progn (pdf-view-assert-images)
                      (list (pdf-view-active-region t))))
  (pdf-annot-add-markup-annotation list-of-edges 'highlight color property-alist))

(defun pdf-annot-read-color (&optional prompt)
  "Read and return a color using PROMPT.

Offer `pdf-annot-color-history' as default values."
  (let* ((defaults (append
                    (seq-map #'cdr
                             (seq-filter (lambda (x) (eq 'color (car x)))
                                         (seq-mapcat #'cdr
                                                     pdf-annot-default-annotation-properties)))
                    pdf-annot-color-history))
         (prompt
          (format "%s%s: "
                  (or prompt "Color")
                  (if defaults (format " (default %s)" (car defaults)) "")))
         (current-completing-read-function completing-read-function)
         (completing-read-function
          (lambda (prompt collection &optional predicate require-match
                          initial-input _hist _def inherit-input-method)
            (funcall current-completing-read-function
                     prompt collection predicate require-match
                     initial-input 'pdf-annot-color-history
                     defaults
                     inherit-input-method))))
    (read-color prompt)))

(defun pdf-annot-merge-alists (&rest alists)
  "Merge ALISTS into a single one.

Suppresses successive duplicate entries of keys after the first
occurrence in ALISTS."

  (let (merged)
    (dolist (elt (apply #'append alists))
      (unless (assq (car elt) merged)
        (push elt merged)))
    (nreverse merged)))



;; * ================================================================== *
;; * Displaying annotation contents
;; * ================================================================== *

(defun pdf-annot-print-property (a property)
  "Pretty print annotation A's property PROPERTY."
  (let ((value (pdf-annot-get a property)))
    (cl-case property
      (color
       (propertize (or value "")
                   'face (and value
                              `(:background ,value))))
      ((created modified)
       (let ((date value))
         (if (null date)
             "No date"
           (current-time-string date))))
      ;; print verbatim
      (subject
       (or value "No subject"))
      (opacity
       (let ((opacity (or value 1.0)))
         (format "%d%%" (round (* 100 opacity)))))
      (t (format "%s" (or value ""))))))

(defun pdf-annot-print-annotation (a)
  "Pretty print annotation A."
  (or (run-hook-with-args-until-success
       'pdf-annot-print-annotation-functions a)
      (pdf-annot-print-annotation-default a)))

(defun pdf-annot-print-annotation-default (a)
  "Default pretty printer for annotation A.

The result consists of a header (as printed with
`pdf-annot-print-annotation-header') a newline and A's contents
property."
  (concat
   (pdf-annot-print-annotation-header a)
   "\n"
   (pdf-annot-get a 'contents)))

(defun pdf-annot-print-annotation-header (a)
  "Emit a suitable header string for annotation A."
  (let ((header
         (cond
          ((eq 'file (pdf-annot-get a 'type))
           (let ((att (pdf-annot-get-attachment a)))
             (format "File attachment `%s' of %s"
                     (or (cdr (assq 'filename att)) "unnamed")
                     (if (cdr (assq 'size att))
                         (format "size %s" (file-size-human-readable
                                            (cdr (assq 'size att))))
                       "unknown size"))))
          (t
           (format "%s"
                   (mapconcat
                    #'identity
                    (mapcar
                     (lambda (property)
                       (pdf-annot-print-property
                        a property))
                     `(subject
                       label
                       modified))
                    ";"))))))
    (setq header (propertize header 'face 'header-line
                             'intangible t 'read-only t))
    ;; This `trick' makes the face apply in a tooltip.
    (propertize header 'display header)))

(defun pdf-annot-print-annotation-latex-maybe (a)
  "Maybe print annotation A's content as a LaTeX fragment.

See `pdf-annot-latex-string-predicate'."
  (when (and (functionp pdf-annot-latex-string-predicate)
             (funcall pdf-annot-latex-string-predicate
                      (pdf-annot-get a 'contents)))
    (pdf-annot-print-annotation-latex a)))

(defun pdf-annot-print-annotation-latex (a)
  "Print annotation A's content as a LaTeX fragment.

This compiles A's contents as a LaTeX fragment and puts the
resulting image as a display property on the contents, prefixed
by a header."

  (let (tempfile)
    (unwind-protect
        (with-current-buffer (pdf-annot-get-buffer a)
          (let* ((page (pdf-annot-get a 'page))
                 (header (pdf-annot-print-annotation-header a))
                 (contents (pdf-annot-get a 'contents))
                 (hash (sxhash (format
                                "pdf-annot-print-annotation-latex%s%s%s"
                                page header contents)))
                 (data (pdf-cache-lookup-image page 0 nil hash))
                 ;; pdf-tools can only work with png files, so this
                 ;; binding ensures that pdf-tools can print the
                 ;; latex-preview regardless of the user
                 ;; configuration.
                 (org-preview-latex-default-process 'dvipng)
                 (org-format-latex-header pdf-annot-latex-header)
                 (temporary-file-directory
                  (pdf-util-expand-file-name "pdf-annot-print-annotation-latex")))
            (unless (file-directory-p temporary-file-directory)
              (make-directory temporary-file-directory))
            (unless data
              (setq tempfile (make-temp-file "pdf-annot" nil ".png"))
              ;; FIXME: Why is this with-temp-buffer needed (which it is) ?
              (with-temp-buffer
                (org-create-formula-image
                 contents tempfile org-format-latex-options t))
              (setq data (pdf-util-munch-file tempfile))
              (if (and (> (length data) 3)
                       (equal (substring data 1 4)
                              "PNG"))
                  (pdf-cache-put-image page 0 data hash)
                (setq data nil)))
            (concat
             header
             "\n"
             (if data
                 (propertize
                  contents 'display (pdf-view-create-image data))
               (propertize
                contents
                'display
                (concat
                 (propertize "Failed to compile latex fragment\n"
                             'face 'error)
                 contents))))))
      (when (and tempfile
                 (file-exists-p tempfile))
        (delete-file tempfile)))))


;; * ================================================================== *
;; * Editing annotation contents
;; * ================================================================== *

(defvar-local pdf-annot-edit-contents--annotation nil)
(put 'pdf-annot-edit-contents--annotation 'permanent-local t)
(defvar-local pdf-annot-edit-contents--buffer nil)

(defcustom pdf-annot-edit-contents-setup-function
  (lambda (a)
    (let ((mode (if (funcall pdf-annot-latex-string-predicate
                             (pdf-annot-get a 'contents))
                    'latex-mode
                  'org-mode)))
      (unless (derived-mode-p mode)
        (funcall mode))))
  "A function for setting up, e.g. the major-mode, of the edit buffer.

The function receives one argument, the annotation whose contents
is about to be edited in this buffer.

The default value turns on `latex-mode' if
`pdf-annot-latex-string-predicate' returns non-nil on the
annotation's contents and otherwise `org-mode'."
  :type 'function)

(defcustom pdf-annot-edit-contents-display-buffer-action
  '((display-buffer-reuse-window
     display-buffer-split-below-and-attach)
    (inhibit-same-window . t)
    (window-height . 0.25))
  "Display action when showing the edit buffer."
  :type display-buffer--action-custom-type)

(defvar pdf-annot-edit-contents-minor-mode-map
  (let ((kmap (make-sparse-keymap)))
    (set-keymap-parent kmap text-mode-map)
    (define-key kmap (kbd "C-c C-c") #'pdf-annot-edit-contents-commit)
    (define-key kmap (kbd "C-c C-q") #'pdf-annot-edit-contents-abort)
    (define-key kmap (kbd "C-c C-k") #'pdf-annot-edit-contents-abort)
    (define-key kmap [remap save-buffer] #'pdf-annot-edit-contents-save)
    kmap))

(define-minor-mode pdf-annot-edit-contents-minor-mode
  "Active when editing the contents of annotations."
  :group 'pdf-annot
  (when pdf-annot-edit-contents-minor-mode
    (setq-local header-line-format
                (substitute-command-keys "\
Press \\[pdf-annot-edit-contents-commit] to commit your changes, \\[pdf-annot-edit-contents-save] to commit them and save the PDF, \\[pdf-annot-edit-contents-abort] to abandon them."))))

(put 'pdf-annot-edit-contents-minor-mode 'permanent-local t)

(defun pdf-annot-edit-contents-finalize (do-save &optional do-kill)
  "Finalize edit-operations on an Annotation.

If DO-SAVE is t, save the changes to annotation content without
asking. If DO-SAVE is `ask', check with the user if contents
should be saved.

If DO-KILL is t, kill all windows displaying the annotation
contents. Else just bury the buffers."
  (when (buffer-modified-p)
    (cond
     ((eq do-save 'ask)
      (save-window-excursion
        (display-buffer (current-buffer) nil (selected-frame))
        (when (y-or-n-p "Save changes to this annotation ?")
          (pdf-annot-edit-contents-save-annotation))))
     (do-save
      (pdf-annot-edit-contents-save-annotation)))
    (set-buffer-modified-p nil))
  (dolist (win (get-buffer-window-list))
    (quit-window do-kill win)))

(defun pdf-annot-edit-contents-save-annotation ()
  "Internal function to save the contents of the annotation under editing."
  (when pdf-annot-edit-contents--annotation
    (pdf-annot-put pdf-annot-edit-contents--annotation
        'contents
      (buffer-substring-no-properties (point-min) (point-max)))
    (set-buffer-modified-p nil)))

(defun pdf-annot-edit-contents-commit ()
  "Save the change made to the current annotation."
  (interactive)
  (pdf-annot-edit-contents-finalize t))

(defun pdf-annot-edit-contents-save ()
  "Save the change made to the current annotation, and save the PDF.

The edit buffer stays open.  The PDF is saved also when the contents
were not changed."
  (interactive)
  (when pdf-annot-edit-contents--annotation
    (pdf-annot-edit-contents-save-annotation)
    (with-current-buffer (pdf-annot-get-buffer
                          pdf-annot-edit-contents--annotation)
      (save-buffer))))

(defun pdf-annot-edit-contents-abort ()
  "Abort the change made to the current annotation."
  (interactive)
  (pdf-annot-edit-contents-finalize nil t))

(defun pdf-annot-edit-contents--close-deleted (a)
  "Close the edit buffer if it shows the contents of annotation A.

A was deleted.  Discard the changes not committed, as
`pdf-annot-edit-contents-abort' does, and kill the buffer.
Call this in A's buffer."
  (let ((buffer pdf-annot-edit-contents--buffer))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and pdf-annot-edit-contents--annotation
                   (equal (pdf-annot-get-id a)
                          (pdf-annot-get-id
                           pdf-annot-edit-contents--annotation)))
          (pdf-annot-edit-contents-finalize nil t)
          ;; `quit-window' kills it only if a window showed it.
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(defun pdf-annot-edit-contents-noselect (a)
  "Internal function to setup all prerequisites for editing annotation A.

At any given point of time, only one annotation can be in edit mode."
  (with-current-buffer (pdf-annot-get-buffer a)
    (when (and (buffer-live-p pdf-annot-edit-contents--buffer)
               (not (eq a pdf-annot-edit-contents--annotation)))
      (with-current-buffer pdf-annot-edit-contents--buffer
        (pdf-annot-edit-contents-finalize 'ask)))
    (setq a (pdf-annot--ensure-fresh a))
    (unless (buffer-live-p pdf-annot-edit-contents--buffer)
      (setq pdf-annot-edit-contents--buffer
            (get-buffer-create
             (format "*Edit Annotation %s*" (buffer-name)))))
    (with-current-buffer pdf-annot-edit-contents--buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (save-excursion (insert (pdf-annot-get a 'contents)))
        (set-buffer-modified-p nil))
      (setq pdf-annot-edit-contents--annotation a)
      (funcall pdf-annot-edit-contents-setup-function a)
      (pdf-annot-edit-contents-minor-mode 1)
      (current-buffer))))

(defun pdf-annot-edit-contents (a)
  "Edit the contents of annotation A."
  (select-window
   (display-buffer
    (pdf-annot-edit-contents-noselect a)
    pdf-annot-edit-contents-display-buffer-action)))

(defun pdf-annot-edit-contents-mouse (ev)
  "Edit the contents of the annotation described by mouse event EV."
  (interactive (pdf-view-interactive "@e"))
  (let* ((pos (posn-object-x-y (event-start ev)))
         (a (and pos (pdf-annot-at-position pos))))
    (unless a
      (error "No annotation at this position"))
    (pdf-annot-edit-contents a)))

(defun pdf-annot-edit (annot)
  "Activate ANNOT, for editing.

Interactively, annot is read via `pdf-annot-read-annot'.
This function displays characters around the annots in the current
page and starts reading characters (ignoring case).  After a
sufficient number of characters have been read, the corresponding
annot's annot is invoked.  Additionally, SPC may be used to
scroll the current page."
  (interactive
   (progn (pdf-view-assert-images)
          (list (or (pdf-annot-read-annot "Activate annot (SPC scrolls): ")
                    (error "No annot selected")))))
  (pdf-annot-activate-annotation annot))

;; TODO 'merge' this function with `pdf-links-read-link-action' into a single
;; universal 'read-action' function (in `pdf-util'?)
(defun pdf-annot-read-annot (prompt)
  "Using PROMPT, interactively read an annot-action.

See `pdf-annot-edit' for the interface."
  (pdf-util-assert-pdf-window)
  (let* ((annots (pdf-annot-getannots (pdf-view-current-page) nil nil))
         (keys (pdf-links-read-link-action--create-keys
                (length annots)))
         (key-strings (mapcar (apply-partially 'apply 'string)
                              keys))
         (alist (cl-mapcar 'cons keys annots))
         (size (pdf-view-image-size))
         (colors (pdf-util-face-colors
                  'pdf-links-read-link pdf-view-dark-minor-mode))
         (args (list
                :foreground (car colors)
                :background (cdr colors)
                :formats
                `((?c . ,(lambda (_edges) (pop key-strings)))
                  (?P . ,(number-to-string
                          (max 1 (* (cdr size)
                                    pdf-links-convert-pointsize-scale)))))
                :commands pdf-links-read-link-convert-commands
                :apply (pdf-util-scale-relative-to-pixel
                        (mapcar (lambda (l) (cdr (assq 'edges l)))
                                annots)))))
    ;; (print (plist-get args :apply))
    (unless annots
      (error "No annots on this page"))
    (unwind-protect
        (let ((image-data
               (pdf-cache-get-image
                (pdf-view-current-page)
                (car size) (car size) 'pdf-annot-read-annot)))
          (unless image-data
            (setq image-data (apply 'pdf-util-convert-page args ))
            (pdf-cache-put-image
             (pdf-view-current-page)
             (car size) image-data 'pdf-annot-read-annot))
          (pdf-view-display-image
           (create-image image-data (pdf-view-image-type) t)
           (pdf-view-current-page))
          (pdf-links-read-link-action--read-chars prompt alist))
      (pdf-view-redisplay))))


;; * ================================================================== *
;; * Listing annotations
;; * ================================================================== *

(defcustom pdf-annot-list-display-buffer-action
  '((display-buffer-reuse-window
     display-buffer-pop-up-window)
    (inhibit-same-window . t))
  "Display action used when displaying the list buffer."
  :type display-buffer--action-custom-type)

(defcustom pdf-annot-list-format
  '((page . 3)
    (type . 10)
    (label . 24)
    (date . 24))
  "Annotation properties visible in the annotation list.

It should be a list of \(PROPERTIZE. WIDTH\), where PROPERTY is a
symbol naming one of supported properties to list and WIDTH its
desired column-width.

Currently supported properties are page, type, label, date and contents."
  :type '(alist :key-type (symbol))
  :options '((page (integer :value 3 :tag "Column Width"))
             (type (integer :value 10 :tag "Column Width" ))
             (label (integer :value 24 :tag "Column Width"))
             (date (integer :value 24 :tag "Column Width"))
             (contents (integer :value 56 :tag "Column Width"))))

(defcustom pdf-annot-list-highlight-type t
  "Whether to highlight \"Type\" column annotation list with annotation color."
  :type 'boolean)

(defvar-local pdf-annot-list-buffer nil)

(defvar-local pdf-annot-list-document-buffer nil)

(defvar pdf-annot-list-mode-map
  (let ((km (make-sparse-keymap)))
    (define-key km (kbd "e") 'pdf-annot-edit)
    (define-key km (kbd "C-c C-f") #'pdf-annot-list-follow-minor-mode)
    (define-key km (kbd "SPC") #'pdf-annot-list-display-annotation-from-id)
    km))

(defun pdf-annot-property-completions (property)
  "Return a list of completion candidates for annotation property PROPERTY.

Return nil, if not available."
  (cl-case property
    (color (pdf-util-color-completions))
    (icon (copy-sequence pdf-annot-standard-text-icons))))

(defun pdf-annot-compare-annotations (a1 a2)
  "Compare annotations A1 and A2.

Return non-nil if A1's page is less than A2's one or if they
belong to the same page and A1 is displayed above/left of A2."
  (let ((p1 (pdf-annot-get a1 'page))
        (p2 (pdf-annot-get a2 'page)))
    (or (< p1 p2)
        (and (= p1 p2)
             (let ((e1 (pdf-util-scale
                        (car (pdf-annot-get-display-edges a1))
                        '(1000 . 1000)))
                   (e2 (pdf-util-scale
                        (car (pdf-annot-get-display-edges a2))
                        '(1000 . 1000))))
               (pdf-util-with-edges (e1 e2)
                 (or (< e1-top e2-top)
                     (and (= e1-top e2-top)
                          (<= e1-left e2-left)))))))))

(defun pdf-annot-list-entries ()
  "Return all the annotations of this PDF buffer as a `tabulated-list'."
  (unless (buffer-live-p pdf-annot-list-document-buffer)
    (error "No PDF document associated with this buffer"))
  (mapcar #'pdf-annot-list-create-entry
          (sort (pdf-annot-getannots nil pdf-annot-list-listed-types
                                     pdf-annot-list-document-buffer)
                #'pdf-annot-compare-annotations)))

(defun pdf-annot--make-entry-formatter (a)
  "Return a formatter function for annotation A.

A formatter function takes a format cons-cell and returns
pretty-printed output."
  (lambda (fmt)
    (let ((entry-type (car fmt))
          (entry-width (cdr fmt))
          ;; Taken from css-mode.el
          (contrasty-color
           (lambda (name)
             (if (> (color-distance name "black") 292485)
                 "black" "white")))
          (prune-newlines
           (lambda (str)
             (replace-regexp-in-string "\n" " " str t t))))
      (cl-ecase entry-type
        (date (propertize (pdf-annot-print-property a 'modified)
                          'date
                          (pdf-annot-get a 'modified)))
        (page (pdf-annot-print-property a 'page))
        (label (funcall prune-newlines
                        (pdf-annot-print-property a 'label)))
        (contents
         (truncate-string-to-width
          (funcall prune-newlines
                   (pdf-annot-print-property a 'contents))
          entry-width))
        (type
         (let ((color (pdf-annot-get a 'color))
               (type (pdf-annot-print-property a 'type)))
           (if (and pdf-annot-list-highlight-type color)
               (propertize
                type 'face
                `(:background ,color
                              :foreground ,(funcall contrasty-color color)))
             type)))))))

(defun pdf-annot-list-create-entry (a)
  "Create a `tabulated-list-entries' entry for annotation A."
  (list (pdf-annot-get-id a)
        (vconcat
         (mapcar (pdf-annot--make-entry-formatter a)
                 pdf-annot-list-format))))

(define-derived-mode pdf-annot-list-mode tablist-mode "Annots"
  ;; @TODO: Remove the hard-coded index values here, and figure out a
  ;; way to properly link this to the index values of
  ;; `pdf-annot-list-format'.

  ;; @TODO: Add tests for annotation formatting and display
  (let* ((page-sorter
          (lambda (a b)
            (< (string-to-number (aref (cadr a) 0))
               (string-to-number (aref (cadr b) 0)))))
         (date-sorter
          (lambda (a b)
            (time-less-p (get-text-property 0 'date (aref (cadr a) 3))
                         (get-text-property 0 'date (aref (cadr b) 3)))))
         (format-generator
          (lambda (format)
            (let ((field (car format))
                  (width (cdr format)))
              (cl-case field
                (page `("Pg."
                        ,width
                        ,page-sorter
                        :read-only t
                        :right-align t))
                (date `("Date"
                        ,width
                        ,date-sorter
                        :read-only t))
                (t (list
                    (capitalize (symbol-name field))
                    width
                    t
                    :read-only t)))))))
    (setq tabulated-list-entries 'pdf-annot-list-entries
          tabulated-list-format (vconcat
                                 (mapcar
                                  format-generator
                                  pdf-annot-list-format))
          tabulated-list-padding 2))
  (set-keymap-parent pdf-annot-list-mode-map tablist-mode-map)
  (use-local-map pdf-annot-list-mode-map)
  (when (assq 'type pdf-annot-list-format)
    (setq tablist-current-filter
          `(not (== "Type" "link"))))
  (tabulated-list-init-header))

(defun pdf-annot-list-annotations ()
  "List annotations in a Dired like buffer.

\\{pdf-annot-list-mode-map}"
  (interactive)
  (pdf-util-assert-pdf-buffer)
  (let* ((buffer (current-buffer))
         (name (format "*%s's annots*"
                       (file-name-sans-extension
                        (buffer-name))))
         (annots-existed (and (get-buffer name)
                              pdf-annot-list-buffer)))
    (with-current-buffer (get-buffer-create name)
      (delay-mode-hooks
        (unless (derived-mode-p 'pdf-annot-list-mode)
          (pdf-annot-list-mode))
        (setq pdf-annot-list-document-buffer buffer)
        (unless annots-existed
          (tabulated-list-print))
        (setq tablist-context-window-function
              (lambda (id) (pdf-annot-list-context-function id buffer))
              tablist-operations-function #'pdf-annot-list-operation-function)
        (let ((list-buffer (current-buffer)))
          (with-current-buffer buffer
            (setq pdf-annot-list-buffer list-buffer))))
      (run-mode-hooks)
      (pop-to-buffer
       (current-buffer)
       pdf-annot-list-display-buffer-action)
      (tablist-move-to-major-column)
      (tablist-display-context-window))
    (add-hook 'pdf-info-close-document-hook
              #'pdf-annot-list-update nil t)
    (add-hook 'pdf-annot-modified-functions
              #'pdf-annot-list-update nil t)))

(defun pdf-annot-list-goto-annotation (a)
  "List all the annotations in the current buffer.

Goto the annotation A in the list."
  (with-current-buffer (pdf-annot-get-buffer a)
    (unless (and (buffer-live-p pdf-annot-list-buffer)
                 (get-buffer-window pdf-annot-list-buffer))
      (pdf-annot-list-annotations))
    (with-selected-window (get-buffer-window pdf-annot-list-buffer)
      (goto-char (point-min))
      (let ((id (pdf-annot-get-id a)))
        (while (and (not (eobp))
                    (not (eq id (tabulated-list-get-id))))
          (forward-line))
        (unless (eq id (tabulated-list-get-id))
          (error "Unable to find annotation"))
        (when (invisible-p (point))
          (tablist-suspend-filter t))
        (tablist-move-to-major-column)))))


(defun pdf-annot-list-update (&optional _fn)
  "Update the list of annotations on any change.

This is an internal function which runs as a hook in various situations."
  (when (buffer-live-p pdf-annot-list-buffer)
    (with-current-buffer pdf-annot-list-buffer
      (unless tablist-edit-column-minor-mode
        (tablist-revert))
      (tablist-context-window-update))))

(defun pdf-annot-list-context-function (id buffer)
  "Show the contents of an Annotation.

For an annotation identified by ID, belonging to PDF in BUFFER,
get the contents and display them on demand."
  (with-current-buffer (get-buffer-create "*Contents*")
    (set-window-buffer nil (current-buffer))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (when id
        (save-excursion
          (insert
           (pdf-annot-print-annotation
            (pdf-annot-getannot id buffer)))))
      (read-only-mode 1))))

(defun pdf-annot-list-operation-function (op &rest args)
  "Define bulk operations in Annotation list buffer.

OP is the operation that the user wants to execute. Supported
operations are `delete' and `find-entry'.

ARGS contain the annotation-ids to operate on."
  (cl-ecase op
    (supported-operations '(delete find-entry))
    (delete
     (cl-destructuring-bind (ids)
         args
       (when (buffer-live-p pdf-annot-list-document-buffer)
         (with-current-buffer pdf-annot-list-document-buffer
           (pdf-annot-with-atomic-modifications
             (dolist (a (mapcar #'pdf-annot-getannot ids))
               (pdf-annot-delete a)))))))
    (find-entry
     (cl-destructuring-bind (id)
         args
       (unless (buffer-live-p pdf-annot-list-document-buffer)
         (error "No PDF document associated with this buffer"))
       (let* ((buffer pdf-annot-list-document-buffer)
              (a (pdf-annot-getannot id buffer))
              (pdf-window (save-selected-window
                            (or (get-buffer-window buffer)
                                (display-buffer buffer))))
              window)
         (with-current-buffer buffer
           (pdf-annot-activate-annotation a)
           (setq window (selected-window)))
         ;; Make it so that quitting the edit window returns to the
         ;; list window.
         (unless (memq window (list (selected-window) pdf-window))
           (let* ((quit-restore
                   (window-parameter window 'quit-restore)))
             (when quit-restore
               (setcar (nthcdr 2 quit-restore) (selected-window))))))))))

(defvar pdf-annot-list-display-annotation--timer nil)

(defun pdf-annot-list-display-annotation-from-id (id)
  "Display the Annotation ID in the PDF file.

This allows us to follow the tabulated-list of annotations and
have the PDF buffer automatically move along with us."
  (interactive (list (tabulated-list-get-id)))
  (when id
    (unless (buffer-live-p pdf-annot-list-document-buffer)
      (error "PDF buffer was killed"))
    (when (timerp pdf-annot-list-display-annotation--timer)
      (cancel-timer pdf-annot-list-display-annotation--timer))
    (setq pdf-annot-list-display-annotation--timer
          (run-with-idle-timer 0.1 nil
            (lambda (buffer a)
              (when (buffer-live-p buffer)
                (with-selected-window
                    (or (get-buffer-window buffer)
                        (display-buffer
                         buffer
                         '(nil (inhibit-same-window . t))))
                  ;; The list is showing what the cursor is on, which is
                  ;; not a place the reader asked to go to.
                  (let ((pdf-history-browsing t))
                    (pdf-annot-show-annotation a t)))))
            pdf-annot-list-document-buffer
            (pdf-annot-getannot id pdf-annot-list-document-buffer)))))

(define-minor-mode pdf-annot-list-follow-minor-mode
  "Make the PDF follow the annotations in the list buffer."
  :group 'pdf-annot
  (unless (derived-mode-p 'pdf-annot-list-mode)
    (error "Not in pdf-annot-list-mode"))
  (cond
   (pdf-annot-list-follow-minor-mode
    (add-hook 'tablist-selection-changed-functions
              #'pdf-annot-list-display-annotation-from-id nil t)
    (let ((id (tabulated-list-get-id)))
      (when id
        (pdf-annot-list-display-annotation-from-id id))))
   (t
    (remove-hook 'tablist-selection-changed-functions
                 #'pdf-annot-list-display-annotation-from-id t))))

(provide 'pdf-annot)
;;; pdf-annot.el ends here
