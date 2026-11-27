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

;;; The changes not saved yet

(defmacro pdf-annot-test-with-copy (&rest body)
  "Run BODY in a copy of test.pdf in `pdf-view-mode', which may be saved."
  (declare (indent 0) (debug t))
  `(let* ((dir (make-temp-file "pdf-annot-test-" t))
          (file (expand-file-name "a.pdf" dir))
          buffer)
     (unwind-protect
         (progn
           (pdf-info-quit nil t)
           (pdf-info-process-assert-running t)
           (copy-file (expand-file-name "test.pdf") file)
           (setq buffer (find-file-noselect file))
           (with-current-buffer buffer
             (unless (derived-mode-p 'pdf-view-mode) (pdf-view-mode))
             ,@body))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (set-buffer-modified-p nil)
           (let (kill-buffer-hook) (kill-buffer))))
       (pdf-info-quit nil t)
       (delete-directory dir t))))

(defun pdf-annot-test-unsaved ()
  "Return the unsaved changes of the table as (STATUS PAGE TYPE)."
  (mapcar (pcase-lambda (`(,status ,_number ,a))
            (list status (alist-get 'page a) (alist-get 'type a)))
          (pdf-annot--table-unsaved (pdf-annot--table (current-buffer)))))

(ert-deftest pdf-annot-unsaved-changes-are-recorded ()
  "The table records each annotation added, edited or deleted since the
last save, the deleted ones and the edited ones as the file has them."
  (pdf-annot-test-with-copy
    (let ((a (pdf-annot-test-add 1 0.1))
          (b (pdf-annot-test-add 2 0.2)))
      (save-buffer)
      (should-not (pdf-annot-test-unsaved))
      (pdf-annot-put a 'contents "edited")
      (pdf-annot-delete b)
      (pdf-annot-test-add 3 0.3)
      (should (equal '((edited 1 highlight) (added 3 highlight)
                       (deleted 2 highlight))
                     (pdf-annot-test-unsaved)))
      ;; The edited one as the file has it.
      (should (equal ""
                     (alist-get 'contents
                                (nth 2 (assq 'edited (pdf-annot--table-unsaved
                                                      (pdf-annot--table
                                                       (current-buffer))))))))
      (save-buffer)
      (should-not (pdf-annot-test-unsaved)))))

(ert-deftest pdf-annot-modified-flag-follows-the-table ()
  "The buffer is modified exactly when the table has unsaved changes.

Also after a change made with the functions of pdf-info directly."
  (pdf-annot-test-with-copy
    (should-not (buffer-modified-p))
    (let ((a (pdf-annot-test-add 1 0.1)))
      (should (buffer-modified-p))
      ;; Deleting the one unsaved annotation leaves nothing to save.
      (pdf-annot-delete a))
    (should-not (buffer-modified-p))
    (pdf-info-addannot 1 '(0.1 0.4 0.5 0.45) 'highlight)
    (should (buffer-modified-p))
    (save-buffer)
    (should-not (buffer-modified-p))))

(ert-deftest pdf-annot-first-change-is-recorded-against-the-file ()
  "The table is read before the first change, so that change counts.

Here the first change edits an annotation the file has: without the
table read before it, the edited version would pass for the saved one."
  (pdf-annot-test-with-copy
    (let ((id (alist-get 'id (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15)
                                                'highlight))))
      (save-buffer)
      ;; A new table, as after a reopen, not read yet.
      (setq pdf-annot--table nil)
      (pdf-info-editannot id '((contents . "edited")))
      (should (equal '((edited 1 highlight)) (pdf-annot-test-unsaved)))
      (should (buffer-modified-p)))))

(ert-deftest pdf-annot-modified-flag-kept-by-a-table-read-late ()
  "A table read while the buffer had unsaved changes cannot know them, so
it never marks the buffer unmodified before a save."
  (pdf-annot-test-with-copy
    (let ((pdf-info-annotation-change-functions nil)
          (pdf-info-before-annotation-change-functions nil))
      ;; A change the table did not see, e.g. before pdf-annot was loaded.
      (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
      (set-buffer-modified-p t))
    (setq pdf-annot--table nil)
    (pdf-annot-delete (pdf-annot-test-add 1 0.2))
    (should (buffer-modified-p))))

(ert-deftest pdf-annot-asynchronous-change-is-recorded ()
  "A change asked for asynchronously is made synchronously and recorded.
The caller gets the answer, as for an asynchronous request."
  (pdf-annot-test-with-copy
    (let (got)
      (let ((pdf-info-asynchronous (lambda (status result)
                                     (setq got (list status result)))))
        (should-not (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)))
      (should (null (car got)))
      (should (eq 'highlight (alist-get 'type (cadr got))))
      (should (equal '((added 1 highlight)) (pdf-annot-test-unsaved)))
      (should (buffer-modified-p)))))

(ert-deftest pdf-annot-first-change-loads-the-table ()
  "The first change of an annotation reads the table, also when nothing
has loaded pdf-annot yet.  Run in another Emacs, without pdf-annot."
  (let* ((dir (make-temp-file "pdf-annot-test-" t))
         (file (expand-file-name "a.pdf" dir))
         (emacs (expand-file-name invocation-name invocation-directory))
         (form
          `(progn
             (setq load-path ',load-path
                   pdf-info-epdfinfo-program ,pdf-info-epdfinfo-program)
             ;; pdf-tools loads pdf-view, not pdf-annot.
             (require 'pdf-tools)
             (let ((buffer (find-file-noselect ,file)))
               (with-current-buffer buffer
                 (pdf-view-mode)
                 (princ (format "loaded-before:%s\n" (featurep 'pdf-annot)))
                 (pdf-info-addannot 1 '(0.1 0.1 0.5 0.15) 'highlight)
                 (princ (format "loaded-after:%s\n" (featurep 'pdf-annot)))
                 (princ (format "unsaved:%S\n"
                                (mapcar #'car (pdf-annot--table-unsaved
                                               (pdf-annot--table buffer)))))
                 (set-buffer-modified-p nil)
                 (pdf-info-quit nil t))))))
    (unwind-protect
        (progn
          (copy-file (expand-file-name "test.pdf") file)
          (let ((output (with-temp-buffer
                          (call-process emacs nil t nil "-Q" "--batch"
                                        "--eval" (prin1-to-string form))
                          (buffer-string))))
            (should (string-match-p "loaded-before:nil" output))
            (should (string-match-p "loaded-after:t" output))
            (should (string-match-p "unsaved:(added)" output))))
      (delete-directory dir t))))

(ert-deftest pdf-annot-table-that-lost-track-warns ()
  "A table that does not know the annotation changed is a bug: Emacs
warns, asks for a report, and keeps the buffer modified."
  (pdf-annot-test-with-copy
    (let ((a (pdf-annot-test-add 1 0.1))
          (warning-minimum-log-level :debug))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (save-buffer)
      ;; Lose track of it.
      (remhash (pdf-annot-get-id a)
               (pdf-annot--table-numbers (pdf-annot--table (current-buffer))))
      (pdf-info-editannot (pdf-annot-get-id a) '((contents . "x")))
      (should (buffer-modified-p))
      (should (string-match-p
               "fork-pdf-tools/issues"
               (with-current-buffer "*Warnings*" (buffer-string))))
      ;; The table read again cannot tell the edit from the file, so it
      ;; keeps the buffer modified.
      (pdf-annot-delete (pdf-annot-test-add 2 0.2))
      (should (buffer-modified-p)))))
