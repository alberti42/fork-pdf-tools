;; -*- lexical-binding: t -*-

(require 'ert)
(require 'pdf-annot)

;;; The table of a buffer's annotations

(defun pdf-annot-test-from-table (&optional pages)
  "Return what `pdf-annot-getannots' gives for PAGES, without the buffer."
  (mapcar (lambda (a) (assq-delete-all 'buffer (copy-sequence a)))
          (pdf-annot-getannots pages)))

(defun pdf-annot-test-from-server (&optional pages)
  "Return what the server holds for PAGES, in `pdf-annot-getannots' order."
  (reverse (pdf-info-getannots pages)))

(defmacro pdf-annot-test-with-pdf (&rest body)
  "Run BODY in test.pdf in `pdf-view-mode'."
  (declare (indent 0) (debug t))
  `(pdf-test-with-test-pdf
     (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
     ,@body))

(defun pdf-annot-test-add (page y)
  "Add a highlight on PAGE at height Y, as the commands do."
  (pdf-annot-add-annotation
   'highlight (list 0.1 y 0.5 (+ y 0.05)) nil page))

(ert-deftest pdf-annot-table-matches-the-server ()
  "After adds, edits and deletes, the table holds what the server holds.

Also for a change made with the low-level functions of pdf-info, and in
the server's order, which decides which of two overlapping annotations
a click hits."
  (pdf-annot-test-with-pdf
    (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
    (let ((a (pdf-annot-test-add 1 0.1))
          (b (pdf-annot-test-add 1 0.2)))
      (pdf-annot-test-add 2 0.3)
      (pdf-annot-put a 'color "#ff0000")
      (pdf-annot-delete b)
      (pdf-info-addannot 1 '(0.1 0.4 0.5 0.45) 'highlight)
      (pdf-info-editannot (pdf-annot-get-id a) '((contents . "a note")))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (should (equal (pdf-annot-test-from-server 1)
                     (pdf-annot-test-from-table 1)))
      (should (equal (pdf-annot-test-from-server '(2 . 3))
                     (pdf-annot-test-from-table '(2 . 3))))
      (should (equal "a note"
                     (pdf-annot-get (pdf-annot-getannot (pdf-annot-get-id a))
                                    'contents))))))

(ert-deftest pdf-annot-table-asks-the-server-once ()
  "Reading the annotations asks the server only the first time."
  (pdf-annot-test-with-pdf
    (pdf-annot-getannots)
    (let (queried)
      (cl-letf (((symbol-function 'pdf-info-query)
                 (lambda (cmd &rest _) (push cmd queried) nil)))
        (pdf-annot-getannots)
        (pdf-annot-getannots 1)
        (dolist (a (pdf-annot-getannots))
          (pdf-annot-getannot (pdf-annot-get-id a))))
      (should-not queried))))

(ert-deftest pdf-annot-table-is-read-again-after-a-close ()
  "After the document is closed, or the server restarted, the table is
read again: the server names the annotations anew when it opens the
document."
  (pdf-annot-test-with-pdf
    (pdf-annot-test-add 1 0.1)
    (pdf-annot-getannots)
    ;; Not saved: test.pdf is the repository's.  Closing drops the
    ;; annotation, and the table must no longer list it.
    (set-buffer-modified-p nil)
    (pdf-info-close)
    (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
    (pdf-annot-test-add 1 0.2)
    (pdf-annot-getannots)
    (set-buffer-modified-p nil)
    (pdf-info-quit)
    (pdf-info-process-assert-running t)
    (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))))

(ert-deftest pdf-annot-table-is-shared-with-an-indirect-buffer ()
  "An indirect buffer and its base buffer have one document, and one table."
  (pdf-annot-test-with-pdf
    (pdf-annot-getannots)
    (let ((indirect (clone-indirect-buffer nil nil)))
      (unwind-protect
          (progn
            (with-current-buffer indirect
              (pdf-annot-test-add 1 0.1))
            (should (equal (pdf-annot-test-from-server)
                           (pdf-annot-test-from-table))))
        (with-current-buffer indirect
          (set-buffer-modified-p nil))
        (kill-buffer indirect)))))

(defun pdf-annot-test-rename (supported)
  "Rename a PDF whose annotation names change when it is reopened.
SUPPORTED says whether the server can rename an open document.  Return
non-nil if the table was read again."
  (require 'dired-aux)
  (let* ((dir (make-temp-file "pdf-annot-test-" t))
         (old (expand-file-name "a.pdf" dir))
         (new (expand-file-name "b.pdf" dir))
         buffer read)
    (unwind-protect
        (cl-letf (((symbol-function 'pdf-info-rename-supported-p)
                   (lambda () supported)))
          (pdf-info-quit nil t)
          (pdf-info-process-assert-running t)
          (copy-file (expand-file-name "test.pdf") old)
          (setq buffer (find-file-noselect old))
          (with-current-buffer buffer
            (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
            ;; The server names an annotation by its index on the page
            ;; when it reads the page.  After the first of two is
            ;; deleted, the second keeps its name until the server opens
            ;; the file again, which gives it the index of the first.
            (let ((first (pdf-annot-test-add 1 0.1)))
              (pdf-annot-test-add 1 0.2)
              (save-buffer)
              (pdf-annot-delete first))
            (save-buffer)
            (pdf-annot-getannots)
            (dired-rename-file old new nil)
            (should (equal new (buffer-file-name)))
            (let ((orig (symbol-function 'pdf-info-getannots)))
              (cl-letf (((symbol-function 'pdf-info-getannots)
                         (lambda (&rest args)
                           (setq read t)
                           (apply orig args))))
                (pdf-annot-getannots)))
            (should (equal (pdf-annot-test-from-server)
                           (pdf-annot-test-from-table)))
            read))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil)
          (let (kill-buffer-hook) (kill-buffer))))
      (pdf-info-quit nil t)
      (delete-directory dir t))))

(ert-deftest pdf-annot-table-is-kept-after-a-rename ()
  "The server renames the open document, which keeps the names, and the
table with them."
  (should-not (pdf-annot-test-rename t)))

(ert-deftest pdf-annot-table-is-read-again-after-a-rename-by-reopening ()
  "A server without the rename command closes the document and opens the
new file, which names the annotations anew, so the table is read again.

The document is closed under the old name while the buffer already
visits the new one."
  (should (pdf-annot-test-rename nil)))
