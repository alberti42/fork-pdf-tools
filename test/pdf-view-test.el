;; -*- lexical-binding: t -*-

(require 'pdf-view)
(require 'ert)

;; Tests for pdf-view-register struct and cl-defmethod implementations.
;; These tests use mock bookmark data because the actual pdf-view-registerv-make
;; function requires a window context which isn't available in batch mode.

(ert-deftest pdf-view-register-struct-creation ()
  "Test that pdf-view-register struct can be created."
  (let* ((mock-bookmark '("test.pdf"
                          (filename . "/path/to/test.pdf")
                          (page . 1)
                          (origin . (0.0 . 0.0))
                          (handler . pdf-view-bookmark-jump-handler)))
         (reg (pdf-view-register--make mock-bookmark)))
    ;; Should return non-nil
    (should reg)
    ;; Should be a pdf-view-register struct
    (should (pdf-view-register-p reg))
    ;; Should store the bookmark
    (should (equal (pdf-view-register-bookmark reg) mock-bookmark))))

(ert-deftest pdf-view-register-val-describe ()
  "Test that register-val-describe works for PDF register entries."
  (let* ((mock-bookmark '("test.pdf"
                          (filename . "/path/to/test.pdf")
                          (page . 5)
                          (origin . (0.0 . 0.5))
                          (handler . pdf-view-bookmark-jump-handler)))
         (reg (pdf-view-register--make mock-bookmark)))
    ;; register-val-describe should return a non-empty string
    (should (stringp
             (with-output-to-string
               (register-val-describe reg nil))))
    ;; The description should mention the page number
    (should (string-match-p "page 5"
             (with-output-to-string
               (register-val-describe reg nil))))))

(ert-deftest pdf-view-register-val-insert ()
  "Test that register-val-insert works for PDF register entries."
  (let* ((mock-bookmark '("test.pdf"
                          (filename . "/path/to/test.pdf")
                          (page . 1)
                          (handler . pdf-view-bookmark-jump-handler)))
         (reg (pdf-view-register--make mock-bookmark)))
    ;; register-val-insert should insert text without error
    (with-temp-buffer
      (register-val-insert reg)
      (should (> (buffer-size) 0)))))

(ert-deftest pdf-view-handle-archived-file ()
  :expected-result :failed
  (skip-unless (executable-find "gzip"))
  (let ((tramp-verbose 0)
        (temp
         (make-temp-file "pdf-test")))
    (unwind-protect
        (progn
          (copy-file "test.pdf" temp t)
          (call-process "gzip" nil nil nil temp)
          (setq temp (concat temp ".gz"))
          (should (numberp (pdf-info-number-of-pages temp)))))
    (when (file-exists-p temp)
      (delete-file temp))))

;;; Saving a document the server cannot open by itself

(defmacro pdf-view-test-with-compressed-pdf (var &rest body)
  "Gzip test.pdf, open it, bind VAR to the buffer and run BODY."
  (declare (indent 1) (debug t))
  `(let* ((plain (make-temp-file "pdf-view-test-" nil ".pdf"))
          (gz (concat plain ".gz")))
     (unwind-protect
         (progn
           ;; As `pdf-test-with-pdf' does: another test may have left the
           ;; server dead.
           (pdf-info-quit nil t)
           (pdf-info-process-assert-running t)
           (copy-file (expand-file-name "test.pdf") plain t)
           (unless (eq 0 (call-process "gzip" nil nil nil "-f" plain))
             (error "Could not gzip %s" plain))
           (let ((,var (find-file-noselect gz)))
             (with-current-buffer ,var
               (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode)))
             (unwind-protect (progn ,@body)
               (when (buffer-live-p ,var)
                 (with-current-buffer ,var
                   (set-buffer-modified-p nil)
                   (let (kill-buffer-hook) (kill-buffer)))))))
       (pdf-info-quit nil t)
       (dolist (f (list plain gz))
         (when (file-exists-p f) (delete-file f))))))

(defun pdf-view-test-file-magic (file)
  "Return the first two bytes of FILE as a string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 2)
    (buffer-string)))

(defun pdf-view-test-annotation-count (gz)
  "Return how many annotations the gzipped document GZ has."
  (let ((copy (make-temp-file "pdf-view-test-" nil ".pdf")))
    (unwind-protect
        (progn
          (with-temp-file copy
            (set-buffer-multibyte nil)
            (unless (eq 0 (call-process "gzip" nil t nil "-dc" gz))
              (error "Could not decompress %s" gz)))
          (prog1 (length (pdf-info-getannots nil copy))
            (pdf-info-close copy)))
      (when (file-exists-p copy) (delete-file copy)))))

(ert-deftest pdf-view-save-keeps-a-pdf-compressed ()
  "Saving a .pdf.gz leaves a gzip file, not a plain PDF."
  (skip-unless (executable-find "gzip"))
  (pdf-view-test-with-compressed-pdf buffer
    (with-current-buffer buffer
      (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
      (set-buffer-modified-p t)
      (save-buffer)
      (should (equal (unibyte-string #x1f #x8b)
                     (pdf-view-test-file-magic (buffer-file-name)))))))

(ert-deftest pdf-view-save-leaves-the-buffer-in-step ()
  "After saving a .pdf.gz the buffer shows what the file holds.

The server reads a copy of a document Emacs had to decompress for it, and
that copy has to be given the saved document too."
  (skip-unless (executable-find "gzip"))
  (pdf-view-test-with-compressed-pdf buffer
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots))))
        (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
        ;; `pdf-info-addannot' changes the document the server holds; the
        ;; commands that call it are what mark the buffer.
        (set-buffer-modified-p t)
        (save-buffer)
        (should (= (1+ before) (pdf-view-test-annotation-count (buffer-file-name))))
        (should (= (1+ before) (length (pdf-info-getannots))))))))

(ert-deftest pdf-view-save-twice-keeps-both-annotations ()
  "Two saves in a row keep what each of them added."
  (skip-unless (executable-find "gzip"))
  (pdf-view-test-with-compressed-pdf buffer
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots))))
        (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
        ;; `pdf-info-addannot' changes the document the server holds; the
        ;; commands that call it are what mark the buffer.
        (set-buffer-modified-p t)
        (save-buffer)
        (pdf-info-addannot 1 '(0.1 0.2 0.5 0.25) 'highlight)
        (set-buffer-modified-p t)
        (save-buffer)
        (should (= (+ 2 before) (pdf-view-test-annotation-count (buffer-file-name))))))))

(ert-deftest pdf-view-mode-change-keeps-unsaved-changes ()
  "A modified buffer stays in `pdf-view-mode'; an unmodified one leaves it.

Another major mode would save the buffer text over the file, not the
document the server holds."
  (pdf-test-with-test-pdf
    (unless (derived-mode-p 'pdf-view-mode)
      (pdf-view-mode))
    (set-buffer-modified-p t)
    (should-error (fundamental-mode) :type 'user-error)
    (should (eq major-mode 'pdf-view-mode))
    (should (memq 'pdf-view--write-contents-function write-contents-functions))
    (set-buffer-modified-p nil)
    (fundamental-mode)
    (should (eq major-mode 'fundamental-mode))))

(ert-deftest pdf-view-refuses-doc-view-mode ()
  "`doc-view-mode' does not run in a PDF View buffer, and no key runs it."
  (pdf-test-with-test-pdf
    (unless (derived-mode-p 'pdf-view-mode)
      (pdf-view-mode))
    (should (eq 'undefined (lookup-key pdf-view-mode-map (kbd "C-c C-c"))))
    (should (eq 'undefined (lookup-key pdf-view-mode-map (kbd "C-c C-x"))))
    (should-error (doc-view-mode) :type 'user-error)
    (should (eq major-mode 'pdf-view-mode))
    ;; As in `pdf-tools-uninstall'.  Calling `doc-view-mode' itself in
    ;; batch asks whether to show the extracted text instead.
    (let ((pdf-view--allow-doc-view-mode t))
      (should-not (pdf-view--refuse-doc-view-mode)))))

(ert-deftest pdf-view-leaving-the-mode-restores-the-document ()
  "Another major mode gets the PDF, not the placeholder text, and no revert
function or render of pdf-view."
  (pdf-test-with-test-pdf
    (unless (derived-mode-p 'pdf-view-mode)
      (pdf-view-mode))
    (switch-to-buffer (current-buffer))
    (pdf-roll-new-window-function)
    (goto-char (point-min))
    (should-not (looking-at "%PDF"))
    (let ((rendered nil)
          (request (list 1 (selected-window) 100 pdf-view--document-generation)))
      (cl-letf (((symbol-function 'pdf-view--render-finish)
                 (lambda (&rest _) (setq rendered t))))
        (pdf-view--render-finish-later request)
        (fundamental-mode)
        (goto-char (point-min))
        (should (looking-at "%PDF"))
        (should-not (buffer-modified-p))
        (should-not (cl-some #'pdf-roll--own-overlay-p
                             (overlays-in (point-min) (point-max))))
        (should-not (eq revert-buffer-function #'pdf-view-revert-buffer))
        (should (pdf-tools-pdf-buffer-p))
        ;; Run the timer the render left.
        (sit-for 0.01)
        (should-not rendered)))))

(ert-deftest pdf-view-save-a-pdf-inside-a-tar ()
  "Saving a PDF that lives in a tar puts it back into the archive."
  (skip-unless (executable-find "tar"))
  ;; `tar-extract' displays the buffer, so a page is rendered, which an
  ;; Emacs built without PNG cannot do.
  (skip-unless (image-type-available-p 'png))
  (let* ((dir (make-temp-file "pdf-view-test-" t))
         (tarfile (expand-file-name "archive.tar" dir))
         (out (expand-file-name "out" dir))
         tarbuf member)
    (unwind-protect
        (progn
          (pdf-info-quit nil t)
          (pdf-info-process-assert-running t)
          (copy-file (expand-file-name "test.pdf") (expand-file-name "doc.pdf" dir) t)
          (let ((default-directory dir))
            (unless (eq 0 (call-process "tar" nil nil nil "cf" tarfile "doc.pdf"))
              (error "Could not write %s" tarfile)))
          ;; `tar-extract' runs `normal-mode' and then turns on
          ;; `tar-subfile-mode'; setting the major mode afterwards would
          ;; undo that, so let the mode be chosen the usual way.
          (add-to-list 'auto-mode-alist '("\\.[pP][dD][fF]\\'" . pdf-view-mode))
          (setq tarbuf (find-file-noselect tarfile))
          (with-current-buffer tarbuf
            (goto-char (point-min))
            (should (re-search-forward "doc\\.pdf" nil t))
            (beginning-of-line)
            (tar-extract)
            (setq member (current-buffer)))
          (with-current-buffer member
            (should (derived-mode-p 'pdf-view-mode))
            (should (bound-and-true-p tar-subfile-mode))
            (let ((before (length (pdf-info-getannots))))
              (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
              (set-buffer-modified-p t)
              (save-buffer)
              (with-current-buffer tarbuf (save-buffer))
              (make-directory out t)
              (unless (eq 0 (call-process "tar" nil nil nil "xf" tarfile "-C" out))
                (error "Could not read %s back" tarfile))
              (should (= (1+ before)
                         (length (pdf-info-getannots
                                  nil (expand-file-name "doc.pdf" out))))))))
      (pdf-info-quit nil t)
      (dolist (b (list member tarbuf))
        (when (buffer-live-p b)
          (with-current-buffer b
            (set-buffer-modified-p nil)
            (let (kill-buffer-hook) (kill-buffer)))))
      (when (file-directory-p dir) (delete-directory dir t)))))

(defconst pdf-view-test-gpg-uid "pdf-tools-test@example.invalid"
  "The mock key the encrypted-document test encrypts to.")

(defconst pdf-view-test-gpg-fingerprint
  "E71DBB459C09E936E87ACF5B1DA9F0D26402E784"
  "Fingerprint of the key in test/gpg, so its owner trust can be set.
Without that epa stops to ask whether an untrusted key may be used.")

(defmacro pdf-view-test-with-gnupghome (&rest body)
  "Run BODY with a GNUPGHOME holding only test/gpg's key.
The key has no passphrase, so nothing asks for one."
  (declare (indent 0) (debug t))
  ;; Short, because the gpg-agent socket lives in here and a Unix socket
  ;; path cannot exceed about a hundred characters -- which the temporary
  ;; directory alone uses up on macOS.
  `(let* ((home (make-temp-file (expand-file-name
                                 "pdf-gh" (if (file-directory-p "/tmp")
                                              "/tmp"
                                            temporary-file-directory))
                                t))
          (process-environment (cons (concat "GNUPGHOME=" home)
                                     process-environment)))
     (set-file-modes home #o700)
     (unwind-protect
         (progn
           (unless (eq 0 (call-process "gpg" nil nil nil "--batch" "--quiet"
                                       "--import"
                                       (expand-file-name
                                        "gpg/test-key-no-passphrase.asc")))
             (error "Could not import the test key"))
           ;; Ultimate owner trust, or epa asks whether the key may be used.
           (with-temp-buffer
             (insert pdf-view-test-gpg-fingerprint ":6:\n")
             (unless (eq 0 (call-process-region
                            (point-min) (point-max) "gpg" nil nil nil
                            "--batch" "--quiet" "--import-ownertrust"))
               (error "Could not set the owner trust of the test key")))
           ,@body)
       (ignore-errors
         (call-process "gpgconf" nil nil nil "--homedir" home "--kill" "all"))
       (when (file-directory-p home) (delete-directory home t)))))

(ert-deftest pdf-view-save-keeps-a-pdf-encrypted ()
  "Saving a .pdf.gpg leaves an encrypted file with the annotation in it."
  (skip-unless (and (executable-find "gpg")
                    (file-exists-p (expand-file-name
                                    "gpg/test-key-no-passphrase.asc"))))
  (require 'epa-file)
  (pdf-view-test-with-gnupghome
    (let* ((dir (make-temp-file "pdf-view-test-" t))
           (plain (expand-file-name "doc.pdf" dir))
           (enc (concat plain ".gpg"))
           (out (expand-file-name "out.pdf" dir))
           buffer)
      (unwind-protect
          (progn
            (pdf-info-quit nil t)
            (pdf-info-process-assert-running t)
            (copy-file (expand-file-name "test.pdf") plain t)
            (unless (eq 0 (call-process "gpg" nil nil nil "--batch" "--yes"
                                        "--trust-model" "always" "--quiet"
                                        "--recipient" pdf-view-test-gpg-uid
                                        "--output" enc "--encrypt" plain))
              (error "Could not encrypt %s" plain))
            (epa-file-enable)
            (add-to-list 'auto-mode-alist '("\\.[pP][dD][fF]\\'" . pdf-view-mode))
            (setq buffer (find-file-noselect enc))
            (with-current-buffer buffer
              (should (derived-mode-p 'pdf-view-mode))
              (setq-local epa-file-encrypt-to (list pdf-view-test-gpg-uid))
              (let ((before (length (pdf-info-getannots))))
                (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
                (set-buffer-modified-p t)
                (save-buffer)
                ;; Still OpenPGP: a plain PDF would start with "%PDF".
                (should-not (equal "%PDF"
                                   (with-temp-buffer
                                     (set-buffer-multibyte nil)
                                     (insert-file-contents-literally enc nil 0 4)
                                     (buffer-string))))
                ;; And it decrypts to the document with the annotation.
                (unless (eq 0 (call-process "gpg" nil nil nil "--batch" "--yes"
                                            "--quiet" "--output" out
                                            "--decrypt" enc))
                  (error "Could not decrypt %s" enc))
                (should (= (1+ before) (length (pdf-info-getannots nil out)))))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (set-buffer-modified-p nil)
            (let (kill-buffer-hook) (kill-buffer))))
        (pdf-info-quit nil t)
        (when (file-directory-p dir) (delete-directory dir t))))))

(defun pdf-test-mode-line-position ()
  "Return `mode-line-position' as redisplay would render it.
`format-mode-line' returns the empty string in batch, so the construct is
evaluated here instead."
  (mapconcat (lambda (element)
               (cond
                ((and (consp element) (eq (car element) :eval))
                 (format "%s" (eval (cadr element) t)))
                ((and (symbolp element) (boundp element))
                 (format "%s" (symbol-value element)))
                (t (format "%s" element))))
             mode-line-position ""))

(ert-deftest pdf-view-mode-line-asks-the-server-nothing ()
  "The mode line is evaluated during redisplay, so it may not query.

A query waits in `accept-process-output', which runs timers and other
processes' filters and sentinels in the middle of that redisplay."
  (pdf-test-with-test-pdf
    ;; `find-file-noselect' alone does not enter the mode in batch.
    (pdf-view-mode)
    (should (equal 6 pdf-view--mode-line-number-of-pages))
    (should (equal '("1" "2" "3" "4" "5" "6") pdf-view--mode-line-pagelabels))
    (let (queried)
      (cl-letf (((symbol-function 'pdf-info-query)
                 (lambda (cmd &rest _) (setq queried cmd)))
                ((symbol-function 'image-mode-window-get)
                 (lambda (prop &optional _w) (when (eq prop 'page) 3))))
        (should (equal " P3/6" (pdf-test-mode-line-position)))
        (let ((pdf-view-mode-line-position-use-labels t))
          (should (equal " P3/6" (pdf-test-mode-line-position)))))
      (should-not queried))))

(ert-deftest pdf-view-mode-line-answers-without-the-data ()
  "The construct reports the states it used to signal in."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (cl-letf (((symbol-function 'image-mode-window-get) (lambda (&rest _) nil)))
      ;; No page in the window yet.
      (should (equal " P?/6" (pdf-test-mode-line-position))))
    (let ((pdf-view--mode-line-number-of-pages nil))
      (cl-letf (((symbol-function 'image-mode-window-get)
                 (lambda (prop &optional _w) (when (eq prop 'page) 3))))
        (should (equal " P3/???" (pdf-test-mode-line-position)))))))

(ert-deftest pdf-view-desired-image-size-keeps-the-aspect-under-the-cap ()
  "Capping the width at `pdf-view-max-image-width' reduces the height too."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (cl-letf (((symbol-function 'pdf-cache-pagesize) (lambda (_) '(600 . 800))))
      (let ((pdf-view-display-size 2.0))
        (let ((pdf-view-max-image-width nil))
          (should (equal '(1200 . 1600) (pdf-view-desired-image-size 1))))
        (let ((pdf-view-max-image-width 600))
          (should (equal '(600 . 800) (pdf-view-desired-image-size 1))))))))

(ert-deftest pdf-view-create-page-gives-emacs-the-height ()
  "The image gets the height epdfinfo renders, not one Emacs computes.

At 900 pixels a 612x792 page is 1164.7 rows high, which epdfinfo rounds
to 1165.  `create-image' and `pdf-view-image-type' are replaced because
Emacs on CI lacks PNG support."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (let (props)
      (cl-letf (((symbol-function 'pdf-cache-pagesize) (lambda (_) '(612 . 792)))
                ((symbol-function 'pdf-cache-renderpage) (lambda (&rest _) "data"))
                ((symbol-function 'pdf-view-image-type) (lambda () 'png))
                ((symbol-function 'create-image)
                 (lambda (_data _type _data-p &rest p) (setq props p))))
        (let ((pdf-view-display-size 2.0)
              (pdf-view-max-image-width 900))
          (should (equal '(900 . 1165) (pdf-view-desired-image-size 1)))
          (pdf-view-create-page 1)
          (should (equal 900 (plist-get props :width)))
          (should (equal 1165 (plist-get props :height))))))))

(ert-deftest pdf-view-displayed-page-size-applies-relief-rotation-and-slice ()
  "The displayed size follows the image through relief, rotation and slice.

The sizes are those a graphical Emacs 32.0.50 displayed for the same
settings; `image-display-size' cannot be called in batch."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (cl-letf (((symbol-function 'pdf-cache-pagesize) (lambda (_) '(600 . 800))))
      (let ((pdf-view-display-size 1.0)
            (pdf-view-max-image-width nil)
            (pdf-view-image-relief 0)
            (pdf-view--current-rotation 0))
        (should (equal '(600 . 800) (pdf-view-displayed-page-size 1)))
        (let ((pdf-view-image-relief 3))
          (should (equal '(606 . 806) (pdf-view-displayed-page-size 1)))
          (let ((pdf-view--current-rotation 90))
            (should (equal '(806 . 606) (pdf-view-displayed-page-size 1)))
            (setf (pdf-view-current-slice) '(0.1 0.2 0.5 0.6))
            (unwind-protect
                ;; 0.5 * 806 and 0.6 * 606 = 363.6
                (should (equal '(403 . 364) (pdf-view-displayed-page-size 1)))
              (setf (pdf-view-current-slice) nil))))
        (let ((pdf-view--current-rotation 180))
          (should (equal '(600 . 800) (pdf-view-displayed-page-size 1))))))))

(ert-deftest pdf-view-page-sizes-are-read-at-open-and-revert ()
  "After opening or reverting, no page size has to be asked for.

Redisplay lays pages out from their sizes, and may not wait for the
server."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (cl-flet ((sizes-asked ()
                (let (queried)
                  (cl-letf (((symbol-function 'pdf-info-query)
                             (lambda (cmd &rest _) (push cmd queried) nil)))
                    (dotimes (i (pdf-cache-number-of-pages))
                      (pdf-cache-pagesize (1+ i))))
                  queried)))
      (should (equal 6 (pdf-cache-number-of-pages)))
      (should-not (sizes-asked))
      (pdf-view-revert-buffer nil t)
      (should-not (sizes-asked))
      (should (equal (pdf-info-pagesize 3) (pdf-cache-pagesize 3))))))

(ert-deftest pdf-view-revert-moves-the-document-generation-on ()
  "Each revert closes the document, and starts a new generation."
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (let ((generation pdf-view--document-generation))
      (pdf-view-revert-buffer nil t)
      (should (equal (1+ generation) pdf-view--document-generation))
      (pdf-view-revert-buffer nil t)
      (should (equal (+ 2 generation) pdf-view--document-generation)))))

(ert-deftest pdf-view-page-displayed-p-a-space-is-not-a-page ()
  "A page not drawn yet shows a `space', not an image."
  (with-temp-buffer
    (insert " ")
    (let ((overlay (make-overlay 1 2)))
      (cl-letf (((symbol-function 'pdf-roll-page-overlay) (lambda (&rest _) overlay)))
        (overlay-put overlay 'display '(space :width 25 :height 1000))
        (should-not (pdf-view-page-displayed-p nil 1))
        (overlay-put overlay 'display '(image :type png :width 10 :height 400))
        (should (pdf-view-page-displayed-p nil 1))
        ;; A sliced page.
        (overlay-put overlay 'display '((slice 0 0 5 5) (image :type png :width 10 :height 400)))
        (should (pdf-view-page-displayed-p nil 1))))))

(ert-deftest pdf-view-page-stale-p-after-the-document-is-closed ()
  "A page drawn before the document was closed is stale until drawn again."
  (with-temp-buffer
    (insert " ")
    (let ((overlay (make-overlay 1 2))
          (pdf-view--document-generation 3))
      (cl-letf (((symbol-function 'pdf-roll-page-overlay) (lambda (&rest _) overlay)))
        (overlay-put overlay 'pdf-view-generation 3)
        (should-not (pdf-view-page-stale-p nil 1))
        (pdf-view--next-document-generation)
        (should (pdf-view-page-stale-p nil 1))
        (overlay-put overlay 'pdf-view-generation 4)
        (should-not (pdf-view-page-stale-p nil 1))))))

(ert-deftest pdf-view-no-selection-on-a-stale-page ()
  "Dragging on a page of a document since closed selects nothing."
  (let ((event `(down-mouse-1 (,(selected-window) 1 (10 . 10) 0)))
        tracked)
    (with-temp-buffer
      (cl-letf (((symbol-function 'pdf-util-track-mouse-dragging)
                 (lambda (&rest _) (setq tracked t) nil))
                ((symbol-function 'pdf-view-deactivate-region) #'ignore)
                ((symbol-function 'pdf-view-page-stale-p) (lambda (&rest _) t)))
        (pdf-view-mouse-set-region event)
        (should-not tracked)))))

(ert-deftest pdf-view-continuous-is-an-alias ()
  "The old name of `pdf-view-turn-page-at-top-and-bottom' still works."
  (let ((pdf-view-continuous nil))
    (should-not pdf-view-turn-page-at-top-and-bottom))
  (should (get 'pdf-view-continuous 'byte-obsolete-variable)))

(ert-deftest pdf-view-mode-has-no-line-numbers ()
  "`global-display-line-numbers-mode' leaves PDF buffers alone."
  (let ((global global-display-line-numbers-mode))
    (unwind-protect
        (progn
          (global-display-line-numbers-mode 1)
          (pdf-test-with-test-pdf
            (pdf-view-mode)
            ;; What the command loop does after a major mode change.
            (run-hooks 'post-command-hook)
            (should-not display-line-numbers-mode))
          (with-temp-buffer
            (text-mode)
            (run-hooks 'post-command-hook)
            (should display-line-numbers-mode)))
      (global-display-line-numbers-mode (if global 1 -1)))))

(defmacro pdf-view-test-with-hidden-pdf (&rest body)
  "Run BODY in test.pdf, hidden for an hour while Emacs is idle.
The buffer has a page size and an image in its caches."
  (declare (indent 0) (debug t))
  `(pdf-test-with-test-pdf
     (pdf-view-mode)
     (skip-unless (pdf-info-documents-in-memory-p))
     (pdf-cache-pagesize 1)
     (pdf-cache-put-image 1 100 "png data")
     (setq pdf-view--last-shown (time-subtract nil 3600))
     (cl-letf (((symbol-function 'current-idle-time) (lambda () '(0 1 0 0)))
               ((symbol-function 'get-buffer-window) #'ignore))
       ,@body)))

(ert-deftest pdf-view-close-idle-documents-closes-a-hidden-one ()
  "The document of a buffer hidden for long enough is closed, once.
The caches are kept, as the file has not changed."
  (pdf-view-test-with-hidden-pdf
    (let ((generation pdf-view--document-generation))
      (pdf-view-close-idle-documents)
      (should (= (1+ generation) pdf-view--document-generation))
      (should pdf-view--idle-closed)
      (should (equal "png data" (pdf-cache-lookup-image 1 100)))
      (should (car (pdf-cache--data-get 'pagesize 1)))
      (pdf-view-close-idle-documents)
      (should (= (1+ generation) pdf-view--document-generation)))))

(ert-deftest pdf-view-close-idle-documents-keeps-what-must-stay ()
  "A shown, a modified, or a recently hidden buffer keeps its document,
and so does one whose file changed on disk."
  (pdf-view-test-with-hidden-pdf
    (let ((generation pdf-view--document-generation))
      (set-buffer-modified-p t)
      (pdf-view-close-idle-documents)
      (set-buffer-modified-p nil)
      (cl-letf (((symbol-function 'verify-visited-file-modtime) #'ignore))
        (pdf-view-close-idle-documents))
      (let ((pdf-view-close-idle-documents-after 120))
        (pdf-view-close-idle-documents))
      (let ((pdf-view-close-idle-documents-after nil))
        (pdf-view-close-idle-documents))
      (cl-letf (((symbol-function 'current-idle-time) #'ignore))
        (pdf-view-close-idle-documents))
      (should (= generation pdf-view--document-generation))
      (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t)))
        (pdf-view-close-idle-documents))
      (should (< (float-time (time-subtract nil pdf-view--last-shown)) 60))
      (pdf-view-close-idle-documents)
      (should (= generation pdf-view--document-generation)))))

(ert-deftest pdf-view-mode-map-image-commands ()
  "Test that the image commands of the parent map run pdf-view commands or none."
  (dolist (key '([C-wheel-up] [C-wheel-down] [C-mouse-4] [C-mouse-5]))
    (should (eq (lookup-key pdf-view-mode-map key) #'ignore)))
  (pcase-dolist (`(,command . ,remapped)
                 '((image-increase-size . pdf-view-enlarge)
                   (image-decrease-size . pdf-view-shrink)
                   (image-rotate . pdf-view-rotate)
                   (image-transform-fit-to-window . pdf-view-fit-page-to-window)
                   (image-transform-fit-to-height . pdf-view-fit-height-to-window)
                   (image-transform-fit-to-width . pdf-view-fit-width-to-window)
                   (image-transform-reset-to-initial . pdf-view-scale-reset)
                   (image-transform-reset-to-original . pdf-view-scale-reset)))
    (should (eq (command-remapping command nil pdf-view-mode-map) remapped)))
  (dolist (command '(image-flip-horizontally
                     image-flip-vertically image-crop image-cut
                     image-transform-set-percent image-transform-set-scale
                     image-mode-fit-frame image-toggle-hex-display
                     image-toggle-animation image-next-frame
                     image-previous-frame image-goto-frame
                     image-increase-speed image-decrease-speed
                     image-reset-speed image-reverse-speed))
    (should (eq (command-remapping command nil pdf-view-mode-map)
                'undefined))))

(ert-deftest pdf-view-render-options-from-modes ()
  (with-temp-buffer
    (let ((pdf-view-printer-minor-mode nil)
          (pdf-view-midnight-minor-mode nil)
          (pdf-view-themed-minor-mode nil)
          (pdf-view-midnight-colors '("#aaaaaa" . "#111111"))
          (pdf-view-midnight-invert nil))
      (should (equal (pdf-view--render-options)
                     '(:render/printed nil :render/usecolors 0)))
      (setq pdf-view-themed-minor-mode t
            pdf-view-midnight-minor-mode t
            pdf-view-printer-minor-mode t)
      (let ((options (pdf-view--render-options)))
        (should (eq t (plist-get options :render/printed)))
        (should (equal "#aaaaaa" (plist-get options :render/foreground)))
        (should (equal 1 (plist-get options :render/usecolors))))
      (setq pdf-view-midnight-minor-mode nil)
      (let ((options (pdf-view--render-options)))
        (should (equal (face-foreground 'default nil)
                       (plist-get options :render/foreground)))
        (should (equal 1 (plist-get options :render/usecolors)))))))

(ert-deftest pdf-view-bookmark-jump-without-window-system ()
  "Jump to a bookmark with an origin in a frame that cannot display images.
This happens when an Emacs daemon restores a desktop with a PDF
whose place saveplace-pdf-view saved.  It must not signal, and the
bookmark is kept to be restored once the buffer shows in a window
that can display images."
  (skip-unless (not (display-images-p)))
  (pdf-test-with-test-pdf
    (pdf-view-mode)
    (pdf-view-bookmark-jump
     `("test.pdf"
       (filename . ,(expand-file-name "test.pdf"))
       (page . 2)
       (origin . (0.0 . 0.3))
       (handler . pdf-view-bookmark-jump-handler)))
    (should pdf-view--bookmark-to-restore)
    (should (remq t window-buffer-change-functions))))
;;; Saving after the buffer's file is renamed

;; `write-file' and `dired-rename-file' change the name of the file a
;; buffer visits with `set-visited-file-name', which does not run
;; `pdf-view-mode' again.  The annotations made after the rename have to
;; reach the file the buffer saves to.

(defmacro pdf-view-test-with-renamable-pdf (var dir &rest body)
  "Copy test.pdf to a.pdf in a new directory DIR, visit it as VAR, run BODY."
  (declare (indent 2) (debug t))
  `(let* ((,dir (make-temp-file "pdf-view-test-" t))
          (,var nil))
     (unwind-protect
         (progn
           ;; As `pdf-test-with-pdf' does: another test may have left the
           ;; server dead.
           (pdf-info-quit nil t)
           (pdf-info-process-assert-running t)
           (copy-file (expand-file-name "test.pdf")
                      (expand-file-name "a.pdf" ,dir))
           (setq ,var (find-file-noselect (expand-file-name "a.pdf" ,dir)))
           (with-current-buffer ,var
             (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode)))
           ,@body)
       (when (buffer-live-p ,var)
         (with-current-buffer ,var
           (set-buffer-modified-p nil)
           (let (kill-buffer-hook) (kill-buffer))))
       (pdf-info-quit nil t)
       (delete-directory ,dir t))))

(defun pdf-view-test-saved-annotation-count (file)
  "Return how many annotations FILE holds on disk.

Counts them in a copy, since the server may have FILE itself open with
changes not saved."
  (let ((copy (make-temp-file "pdf-view-test-" nil ".pdf")))
    (unwind-protect
        (progn
          (copy-file file copy t)
          (prog1 (length (pdf-info-getannots nil copy))
            (pdf-info-close copy)))
      (delete-file copy))))

(defun pdf-view-test-annotate (y)
  "Add a highlight at height Y and mark the buffer, as the commands do."
  (pdf-info-addannot 1 (list 0.1 y 0.5 (+ y 0.05)) 'highlight)
  (set-buffer-modified-p t))

(ert-deftest pdf-view-save-after-write-file ()
  "After `write-file', a save writes what was annotated after it."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots)))
            (new (expand-file-name "b.pdf" dir)))
        (pdf-view-test-annotate 0.1)
        (write-file new)
        (pdf-view-test-annotate 0.2)
        (save-buffer)
        (should (= (+ 2 before) (pdf-view-test-saved-annotation-count new)))))))

(ert-deftest pdf-view-save-after-dired-rename-with-changes ()
  "A save after a dired rename writes the changes from before and after it."
  (require 'dired-aux)
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots)))
            (new (expand-file-name "b.pdf" dir)))
        (pdf-view-test-annotate 0.1)
        (dired-rename-file (buffer-file-name) new nil)
        (should (equal new (buffer-file-name)))
        (pdf-view-test-annotate 0.2)
        (save-buffer)
        (should (= (+ 2 before) (pdf-view-test-saved-annotation-count new)))))))

(ert-deftest pdf-view-save-after-dired-rename-without-changes ()
  "A dired rename of a saved buffer moves its document to the new name.

The old file is gone, so the server could not open the document under
the old name again once it has closed it."
  (require 'dired-aux)
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots)))
            (new (expand-file-name "b.pdf" dir)))
        (dired-rename-file (buffer-file-name) new nil)
        (pdf-info-close)
        (should (numberp (pdf-info-number-of-pages)))
        (pdf-view-test-annotate 0.1)
        (save-buffer)
        (should (= (1+ before) (pdf-view-test-saved-annotation-count new)))))))

;; With epdfinfo 1.2.0 the server renames the open document instead.

(ert-deftest pdf-view-rename-keeps-the-document ()
  "A dired rename gives the open document the new name, as it is.

The document is not closed: its annotations keep their names, the
unsaved one included, and the buffer uses the new name at once."
  (require 'dired-aux)
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (skip-unless (pdf-info-rename-supported-p))
      (let ((new (expand-file-name "b.pdf" dir))
            (generation pdf-view--document-generation))
        (pdf-view-test-annotate 0.1)
        (let ((ids (mapcar (lambda (a) (alist-get 'id a)) (pdf-info-getannots))))
          (dired-rename-file (buffer-file-name) new nil)
          (should (equal new pdf-view--server-file-name))
          (should (= generation pdf-view--document-generation))
          (should (equal ids (mapcar (lambda (a) (alist-get 'id a))
                                     (pdf-info-getannots)))))))))

(ert-deftest pdf-view-rename-without-the-rename-command ()
  "With an older server, a rename closes the document, as before.

The saves after a rename still write the changes from before and after
it."
  (require 'dired-aux)
  (cl-letf (((symbol-function 'pdf-info-rename-supported-p) #'ignore))
    (pdf-view-test-with-renamable-pdf buffer dir
      (with-current-buffer buffer
        (let ((before (length (pdf-info-getannots)))
              (old (buffer-file-name))
              (new (expand-file-name "b.pdf" dir)))
          (pdf-view-test-annotate 0.1)
          (dired-rename-file old new nil)
          ;; The changes are in the document under the old name.
          (should (equal old pdf-view--server-file-name))
          (pdf-view-test-annotate 0.2)
          (save-buffer)
          (should (equal new pdf-view--server-file-name))
          (should (= (+ 2 before) (pdf-view-test-saved-annotation-count new))))))))

;;; Saving over a file another program changed

(ert-deftest pdf-view-save-asks-when-the-file-changed-on-disk ()
  "A save after another program wrote the file asks before overwriting it.

The first save must leave Emacs knowing the file's modification time.
Then Emacs warns at the first change after the file changed, and
`basic-save-buffer' asks before writing.  Answering no leaves the other
program's version on disk and the buffer modified."
  ;; userlock.el, loaded now: loading it on the first warning would define
  ;; `ask-user-about-supersession-threat' over the binding below.
  (load "userlock" nil t)
  (pdf-view-test-with-renamable-pdf buffer dir
    (let ((test-pdf (expand-file-name "test.pdf")))
     (with-current-buffer buffer
      (let ((file (buffer-file-name))
            (other (expand-file-name "other.pdf" dir))
            (before (length (pdf-info-getannots)))
            (warned nil)
            (asked nil))
        (pdf-view-test-annotate 0.1)
        (save-buffer)
        (should (verify-visited-file-modtime))
        ;; Another program writes the file: test.pdf with two annotations
        ;; of its own, a second later.
        (copy-file test-pdf other)
        (pdf-info-addannot 1 '(0.1 0.5 0.5 0.55) 'highlight nil other)
        (pdf-info-addannot 1 '(0.1 0.6 0.5 0.65) 'highlight nil other)
        (copy-file (pdf-info-save other) file t)
        (pdf-info-close other)
        (set-file-times file (time-add nil 10))
        ;; Emacs warns at the first change after that, when it locks the
        ;; file; going on edits the buffer.
        (cl-letf (((symbol-function 'ask-user-about-supersession-threat)
                   (lambda (_file) (setq warned t))))
          (pdf-view-test-annotate 0.2))
        (should warned)
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (setq asked prompt) nil)))
          (should-error (save-buffer)))
        (should (string-match-p "has changed since visited or saved" asked))
        (should (= (+ 2 before) (pdf-view-test-saved-annotation-count file)))
        (should (buffer-modified-p)))))))

;;; Killing a buffer that shares its document

(ert-deftest pdf-view-kill-indirect-buffer-keeps-the-document ()
  "Killing an indirect buffer leaves the base buffer's annotations to save.

The two buffers share one document in the server."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots))))
        (pdf-view-test-annotate 0.1)
        (kill-buffer (clone-indirect-buffer nil nil))
        (save-buffer)
        (should (= (1+ before)
                   (pdf-view-test-saved-annotation-count (buffer-file-name))))))))

(ert-deftest pdf-view-kill-base-buffer-closes-the-document ()
  "Killing a base buffer closes the document, though its indirect buffer used it.

Emacs kills the indirect buffer with the base buffer, so no buffer uses
the document after that."
  (pdf-view-test-with-renamable-pdf buffer dir
    (let ((file (with-current-buffer buffer (buffer-file-name))))
      (with-current-buffer buffer
        (clone-indirect-buffer nil nil)
        (let ((pdf-info-asynchronous nil))
          (kill-buffer)))
      ;; `pdf-info-close' returns t only for a document still open.
      (should-not (pdf-info-close file)))))

;;; The server dies while a buffer has unsaved annotations

(defun pdf-view-test-wait-for-recovery ()
  "Let the sentinel of a dead server and the timer it starts run."
  (dotimes (_ 20)
    (accept-process-output nil 0.05)))

(ert-deftest pdf-view-server-crash-reloads-unsaved-buffers ()
  "When the server dies, Emacs warns and reloads the buffers it changed.

Here the changes cannot be restored, as without pdf-annot's table, and
they died with the server.  A save must not report success for them: the
buffer is reloaded from its file and marked unmodified."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((before (length (pdf-info-getannots)))
            (pdf-info-restore-document-functions nil)
            (pdf-info--crash-times nil)
            (pdf-info-restart-process t)
            (warning-minimum-log-level :debug))
        (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
        (pdf-view-test-annotate 0.1)
        (signal-process (pdf-info-process) 'SIGKILL)
        (pdf-view-test-wait-for-recovery)
        (should-not (buffer-modified-p))
        (should (pdf-info-running-p))
        (should (= before (length (pdf-info-getannots))))
        (should (get-buffer "*Warnings*"))
        (should (string-match-p
                 (regexp-quote (buffer-name))
                 (with-current-buffer "*Warnings*" (buffer-string))))))))

(ert-deftest pdf-view-server-crash-without-changes-warns ()
  "A crash warns also when no buffer had unsaved changes."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((warning-minimum-log-level :debug))
        (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
        (pdf-info-number-of-pages)
        (signal-process (pdf-info-process) 'SIGKILL)
        (pdf-view-test-wait-for-recovery)
        (should-not (buffer-modified-p))
        (should (string-match-p "epdfinfo server died"
                                (with-current-buffer "*Warnings*"
                                  (buffer-string))))))))

(ert-deftest pdf-view-server-quit-is-no-crash ()
  "Quitting or killing the server on purpose leaves the buffers alone,
and is not reported as a crash.

The next server gets the unsaved annotation back, and says so."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((pdf-info-restart-process t)
            (warning-minimum-log-level :debug))
        (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
        (pdf-view-test-annotate 0.1)
        (pdf-info-quit nil t)
        (pdf-view-test-wait-for-recovery)
        (should (buffer-modified-p))
        (pdf-info-process-assert-running t)
        (pdf-info-kill t)
        (pdf-view-test-wait-for-recovery)
        (should (buffer-modified-p))
        (should-not (string-match-p "died"
                                    (with-current-buffer
                                        (get-buffer-create "*Warnings*")
                                      (buffer-string))))))))

(ert-deftest pdf-view-server-crash-without-restart ()
  "After the crash limit, the buffer is marked unmodified.

Here the changes cannot be restored, as without pdf-annot's table.  The
server is not started again, so the buffer cannot be reloaded; the
warning says how to reload it."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let ((pdf-info--crash-limit '(1 . 60))
            (pdf-info--crash-times nil)
            (pdf-info--stopped nil)
            (pdf-info-restore-document-functions nil)
            (pdf-info-unrestored-document-functions nil)
            (warning-minimum-log-level :debug))
        (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
        (pdf-view-test-annotate 0.1)
        (signal-process (pdf-info-process) 'SIGKILL)
        (pdf-view-test-wait-for-recovery)
        (should-not (buffer-modified-p))
        (should-not (pdf-info-running-p))
        (should (string-match-p
                 "Could not reload"
                 (with-current-buffer "*Warnings*" (buffer-string))))))))

;;; Writing the file atomically

(defun pdf-view-test-file-bytes (file)
  "Return the bytes of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest pdf-view-save-failing-write-keeps-the-file ()
  "A write that fails partway leaves the file as it was.

The document is written to a temporary file next to the target, which
replaces the target only once it is complete."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (let* ((file (buffer-file-name))
             (old (pdf-view-test-file-bytes file))
             (orig (symbol-function 'write-region)))
        (pdf-view-test-annotate 0.1)
        (cl-letf (((symbol-function 'write-region)
                   (lambda (_start _end filename &rest _)
                     ;; Half a file, then the disk is full.
                     (funcall orig "%PDF-1.4 trunc" nil filename nil 'silent)
                     (signal 'file-error (list "Writing" "No space left"
                                               filename)))))
          (should-error (save-buffer)))
        (should (equal old (pdf-view-test-file-bytes file)))
        (should (buffer-modified-p))
        ;; No temporary file is left behind.
        (should-not (directory-files dir nil "\\`\\.pdf-tools-"))))))

(ert-deftest pdf-view-save-keeps-the-file-modes ()
  "A save keeps the modes of the file it replaces."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (set-file-modes (buffer-file-name) #o640)
      (pdf-view-test-annotate 0.1)
      (save-buffer)
      (should (= #o640 (file-modes (buffer-file-name)))))))

(ert-deftest pdf-view-save-writes-through-a-symlink ()
  "A save through a symbolic link writes the file it points to."
  (pdf-view-test-with-renamable-pdf buffer dir
    (let ((link (expand-file-name "link.pdf" dir))
          (real (with-current-buffer buffer (buffer-file-name)))
          (find-file-visit-truename nil)
          linked)
      (make-symbolic-link real link)
      ;; Else `find-file-noselect' returns this buffer, which visits the
      ;; file the link points to.
      (kill-buffer buffer)
      (unwind-protect
          (progn
            (setq linked (find-file-noselect link))
            (should (equal link (buffer-file-name linked)))
            (with-current-buffer linked
              (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
              (let ((before (length (pdf-info-getannots))))
                (pdf-view-test-annotate 0.1)
                (save-buffer)
                (should (file-symlink-p link))
                (should (= (1+ before)
                           (pdf-view-test-saved-annotation-count real))))))
        (when (buffer-live-p linked)
          (with-current-buffer linked
            (set-buffer-modified-p nil)
            (let (kill-buffer-hook) (kill-buffer))))))))

;;; Backups

;; The tests visit their files in `temporary-file-directory', where Emacs
;; makes no backups: `normal-backup-enable-predicate' sets
;; `backup-inhibited' when the file is visited.  Each test kills that
;; local value first.

(ert-deftest pdf-view-save-makes-no-backup-without-make-backup-files ()
  "With `make-backup-files' nil, a save makes no backup."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (kill-local-variable 'backup-inhibited)
      (let ((make-backup-files nil)
            (backup-directory-alist nil))
        (pdf-view-test-annotate 0.1)
        (save-buffer)
        (should-not (file-exists-p (concat (buffer-file-name) "~")))))))

(ert-deftest pdf-view-save-makes-a-backup-as-for-other-files ()
  "With `make-backup-files', the first save backs up the file, by copying.

The backup holds the file as it was before that save, and the next save
leaves it alone, as for other files."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (kill-local-variable 'backup-inhibited)
      (let* ((make-backup-files t)
             (backup-directory-alist nil)
             (version-control nil)
             (file (buffer-file-name))
             (backup (concat file "~"))
             (old (pdf-view-test-file-bytes file))
             (inode (file-attribute-inode-number (file-attributes file))))
        (pdf-view-test-annotate 0.1)
        (save-buffer)
        (should (equal old (pdf-view-test-file-bytes backup)))
        ;; Copied: the backup is a new file, not the old one renamed.
        (should-not (equal inode (file-attribute-inode-number
                                  (file-attributes backup))))
        (pdf-view-test-annotate 0.2)
        (save-buffer)
        (should (equal old (pdf-view-test-file-bytes backup)))))))

(ert-deftest pdf-view-save-backup-follows-buffer-local-settings ()
  "Buffer-local `make-backup-files' and `backup-inhibited' apply to a PDF.

The README tells how to set them from `pdf-view-mode-hook'."
  (pdf-view-test-with-renamable-pdf buffer dir
    (with-current-buffer buffer
      (kill-local-variable 'backup-inhibited)
      (let ((make-backup-files nil)
            (backup-directory-alist nil)
            (version-control nil))
        (setq-local make-backup-files t)
        (pdf-view-test-annotate 0.1)
        (save-buffer)
        (should (file-exists-p (concat (buffer-file-name) "~")))
        (delete-file (concat (buffer-file-name) "~"))
        (setq buffer-backed-up nil)
        (setq-local backup-inhibited t)
        (pdf-view-test-annotate 0.2)
        (save-buffer)
        (should-not (file-exists-p (concat (buffer-file-name) "~")))
        (kill-local-variable 'backup-inhibited)))))

;;; Windows that cannot display images

(ert-deftest pdf-view-commands-refuse-a-window-without-images ()
  "A command that needs the pages stops with a `user-error' in a text terminal.
It stops before it prompts, and changes nothing.  Called from Lisp, as
other packages do, it runs."
  (require 'pdf-annot)
  (require 'pdf-links)
  (require 'pdf-history)
  (pdf-test-with-test-pdf
    (set-window-buffer (selected-window) (current-buffer))
    (pdf-view-mode)
    (let ((pdf-view--window-images-p-function (lambda (_window) nil)))
      ;; Commands whose `interactive' form reads no mouse event.
      (dolist (command '(pdf-view-fit-page-to-window pdf-view-enlarge
                         pdf-view-rotate pdf-view-goto-page
                         pdf-view-next-page pdf-view-next-page-command
                         pdf-view-goto-label pdf-view-kill-ring-save
                         pdf-view-jump-to-register pdf-roll-goto-page
                         pdf-roll-scroll-forward pdf-roll-scroll-screen-forward
                         pdf-view-single-page-scroll-up
                         pdf-annot-add-text-annotation
                         pdf-annot-add-highlight-markup-annotation
                         pdf-annot-edit pdf-links-action-perform
                         pdf-history-backward))
        (let ((err (should-error (call-interactively command)
                                 :type 'user-error)))
          (should (equal "PDF preview is not supported in a text terminal"
                         (cadr err))))
        (should (equal 1 (pdf-view-current-page))))
      (pdf-view-goto-page 2)
      (should (equal 2 (pdf-view-current-page))))))

(ert-deftest pdf-view-sideways-keys-run-pdf-view-commands ()
  "The keys that scroll sideways run commands that refuse a text terminal.
The parent `image-mode-map' remaps them to image commands."
  (pdf-test-with-test-pdf
    (set-window-buffer (selected-window) (current-buffer))
    (pdf-view-mode)
    (dolist (pair '(("C-f" . pdf-view-forward-hscroll)
                    ("<right>" . pdf-view-forward-hscroll)
                    ("C-b" . pdf-view-backward-hscroll)
                    ("<left>" . pdf-view-backward-hscroll)
                    ("C-a" . pdf-view-bol)
                    ("C-e" . pdf-view-eol)
                    ("C-x <" . pdf-view-scroll-left)
                    ("C-x >" . pdf-view-scroll-right)))
      (should (eq (cdr pair) (key-binding (kbd (car pair)) nil nil))))
    (let ((pdf-view--window-images-p-function (lambda (_window) nil)))
      (should-error (call-interactively #'pdf-view-forward-hscroll)
                    :type 'user-error))))
