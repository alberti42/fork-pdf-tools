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
    ;; Without unsaved changes: with them, the restart pushes them back,
    ;; which the tests of the resync check.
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
          ;; The crashes of earlier tests do not count.
          (pdf-info--crash-times nil)
          (pdf-info--stopped nil)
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
last save, with the version on file of the deleted and edited ones."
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
      ;; The version on file of the edited one.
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

;;; The edit buffer of a deleted annotation

(ert-deftest pdf-annot-delete-closes-its-edit-buffer ()
  "Deleting an annotation closes the buffer that edits its contents.

The changes not committed are discarded without asking.  Deleting
another annotation leaves the buffer open."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (b (pdf-annot-test-add 1 0.2))
           (edit (pdf-annot-edit-contents-noselect a))
           (window (display-buffer edit)))
      (with-current-buffer edit (insert "not committed"))
      (pdf-annot-delete b)
      (should (buffer-live-p edit))
      (should (eq edit (window-buffer window)))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "Asked"))))
        (pdf-annot-delete a))
      (should-not (buffer-live-p edit)))))

(ert-deftest pdf-annot-delete-kills-its-edit-buffer-not-shown ()
  "Deleting an annotation kills its edit buffer also when no window shows it."
  (pdf-annot-test-with-pdf
    (let* ((a (pdf-annot-test-add 1 0.1))
           (edit (pdf-annot-edit-contents-noselect a)))
      (with-current-buffer edit (insert "not committed"))
      (pdf-annot-delete a)
      (should-not (buffer-live-p edit)))))

;;; Saving from the edit buffer

(ert-deftest pdf-annot-edit-contents-save-saves-the-pdf ()
  "C-x C-s in the edit buffer commits the contents and saves the PDF.

The edit buffer stays open.  Without a change to the contents the PDF
is saved too."
  (pdf-annot-test-with-copy
    (let* ((a (pdf-annot-test-add 1 0.1))
           (pdf (current-buffer))
           (edit (pdf-annot-edit-contents-noselect a)))
      (with-current-buffer edit
        (insert "a note")
        (call-interactively (key-binding (kbd "C-x C-s")))
        (should-not (buffer-modified-p)))
      (should (buffer-live-p edit))
      (should-not (buffer-modified-p pdf))
      (should (equal "a note"
                     (pdf-annot-get (pdf-annot-getannot (pdf-annot-get-id a))
                                    'contents)))
      (pdf-annot-test-add 1 0.2)
      (should (buffer-modified-p pdf))
      (with-current-buffer edit
        (call-interactively (key-binding (kbd "C-x C-s"))))
      (should-not (buffer-modified-p pdf)))))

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
  "In a fresh Emacs, the first change of an annotation is recorded.
Nothing but `pdf-view-mode' loads pdf-annot there: it does to look for
an automatic save of the annotations, and pdf-info would load it at the
first change."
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
               "alberti42/pdf-tools/issues"
               (with-current-buffer "*Warnings*" (buffer-string))))
      ;; The table read again cannot tell the edit from the file, so it
      ;; keeps the buffer modified.
      (pdf-annot-delete (pdf-annot-test-add 2 0.2))
      (should (buffer-modified-p)))))

;;; The resync after the server died

(defun pdf-annot-test-crash ()
  "Kill the server, and let its sentinel and the recovery run."
  (signal-process (pdf-info-process) 'SIGKILL)
  (dotimes (_ 20)
    (accept-process-output nil 0.05)))

(defun pdf-annot-test-saved-file (file)
  "Return the annotations FILE has on disk, as (PAGE TYPE CONTENTS)."
  (let ((copy (make-temp-file "pdf-annot-test-" nil ".pdf")))
    (unwind-protect
        (progn
          (copy-file file copy t)
          (prog1 (sort (mapcar (lambda (a)
                                 (list (alist-get 'page a) (alist-get 'type a)
                                       (alist-get 'contents a)))
                               (pdf-info-getannots nil copy))
                       (lambda (x y) (string< (format "%S" x) (format "%S" y))))
            (pdf-info-close copy)))
      (delete-file copy))))

(defun pdf-annot-test-make-changes ()
  "Edit, delete and add an annotation after a save; return what the
file should hold once saved again."
  (let ((a (pdf-annot-test-add 1 0.1)))
    (save-buffer)
    (pdf-annot-put a 'contents "edited")
    ;; One of test.pdf's own annotations.
    (pdf-annot-delete (cl-find 'squiggly (pdf-annot-getannots 2)
                               :key #'pdf-annot-get-type))
    (pdf-annot-test-add 3 0.3)
    (sort (mapcar (lambda (a)
                    (list (alist-get 'page a) (alist-get 'type a)
                          (alist-get 'contents a)))
                  (pdf-info-getannots))
          (lambda (x y) (string< (format "%S" x) (format "%S" y))))))

(ert-deftest pdf-annot-resync-restores-the-changes-after-a-crash ()
  "After the server dies, the changes not saved are pushed to the new one.
The buffer stays modified, and the next save writes them."
  (pdf-annot-test-with-copy
    (let* ((pdf-info-restart-process t)
           (warning-minimum-log-level :debug)
           (expected (pdf-annot-test-make-changes))
           (unsaved (pdf-annot-test-unsaved)))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (pdf-annot-test-crash)
      (should (pdf-info-running-p))
      (should (buffer-modified-p))
      (should (equal unsaved (pdf-annot-test-unsaved)))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (should (string-match-p "restored"
                              (with-current-buffer "*Warnings*" (buffer-string))))
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))))

(ert-deftest pdf-annot-resync-pairs-alike-annotations ()
  "Two annotations alike are paired in page order: deleting one of them
before the crash deletes one after it."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t))
      (pdf-annot-test-add 1 0.1)
      (pdf-annot-test-add 1 0.1)
      (save-buffer)
      (pdf-annot-delete (car (pdf-annot-getannots 1)))
      (pdf-annot-test-crash)
      (should (= 1 (length (pdf-info-getannots 1))))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table))))))

(ert-deftest pdf-annot-resync-restarts-without-asking ()
  "After a crash, the server starts again without asking, whatever
`pdf-info-restart-process' says, and gets the changes."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process nil)
          (unsaved (progn (pdf-annot-test-make-changes)
                          (pdf-annot-test-unsaved))))
      (pdf-annot-test-crash)
      (should (pdf-info-running-p))
      (should (equal unsaved (pdf-annot-test-unsaved)))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table))))))

(defun pdf-annot-test-bytes (file)
  "Return the bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest pdf-annot-resync-stops-after-the-crash-limit ()
  "After `pdf-info--crash-limit' crashes, the server is not started
again, by a save or any other request, until M-x pdf-info-restart-server.
The changes stay in Emacs, and are written to an .eld file, shown."
  (pdf-annot-test-with-copy
    (let* ((warning-minimum-log-level :debug)
           ;; Else a request would start the server: only the stop keeps
           ;; it down.
           (pdf-info-restart-process t)
           (file (buffer-file-name))
           (expected (pdf-annot-test-make-changes))
           (on-disk (pdf-annot-test-bytes file))
           (eld (concat file ".unsaved-annotations.eld")))
      (pdf-annot-test-crash)
      (pdf-annot-test-crash)
      (should (pdf-info-running-p))
      (should-not (file-exists-p eld))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (pdf-annot-test-crash)
      (should-not (pdf-info-running-p))
      (should (buffer-modified-p))
      (should (string-match-p (regexp-quote eld)
                              (with-current-buffer "*Warnings*" (buffer-string))))
      ;; The file is written and shown.
      (should (file-exists-p eld))
      (should (find-buffer-visiting eld))
      ;; No request starts the server, not a save either, which leaves
      ;; the file as it was.
      (should-error (pdf-info-number-of-pages))
      (should-error (save-buffer))
      (should-not (pdf-info-running-p))
      (should (equal on-disk (pdf-annot-test-bytes file)))
      (pdf-info-restart-server)
      (dotimes (_ 10) (accept-process-output nil 0.05))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file file)))
      (kill-buffer (find-buffer-visiting eld)))))

(ert-deftest pdf-annot-unsaved-changes-written-and-applied ()
  "The unsaved changes written to a file put back the same changes."
  (pdf-annot-test-with-copy
    (let* ((expected (pdf-annot-test-make-changes))
           (unsaved (pdf-annot-test-unsaved))
           (eld (make-temp-file "pdf-annot-test-" nil ".eld")))
      (unwind-protect
          (progn
            (pdf-annot-write-unsaved eld)
            (revert-buffer t t)
            (should-not (pdf-annot-test-unsaved))
            (should-not (pdf-annot-apply-unsaved eld))
            (should (equal unsaved (pdf-annot-test-unsaved)))
            (should (buffer-modified-p))
            (save-buffer)
            (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))
        (delete-file eld)))))

(ert-deftest pdf-annot-unsaved-file-has-a-format-version ()
  "A file of a format newer than this pdf-tools reads is refused."
  (pdf-annot-test-with-copy
    (let ((eld (make-temp-file "pdf-annot-test-" nil ".eld")))
      (unwind-protect
          (progn
            (pdf-annot-test-make-changes)
            (pdf-annot-write-unsaved eld)
            (with-temp-buffer
              (insert-file-contents eld)
              (should (search-forward ":pdf-tools-unsaved-annotations 1"
                                      nil t)))
            (with-temp-file eld
              (insert "(:pdf-tools-unsaved-annotations 99 :file \"x\" :changes nil)"))
            (should-error (pdf-annot-apply-unsaved eld) :type 'user-error))
        (delete-file eld)))))

(ert-deftest pdf-annot-resync-before-a-save ()
  "A save right after M-x pdf-info-restart-server, before the timer
that pushes the changes ran, pushes them first."
  (pdf-annot-test-with-copy
    (let ((expected (let ((pdf-info--crash-limit '(1 . 60)))
                      (prog1 (pdf-annot-test-make-changes)
                        (pdf-annot-test-crash)))))
      (when (find-buffer-visiting (concat (buffer-file-name)
                                          ".unsaved-annotations.eld"))
        (kill-buffer (find-buffer-visiting
                      (concat (buffer-file-name) ".unsaved-annotations.eld"))))
      (pdf-info-restart-server)
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))))

(ert-deftest pdf-annot-resync-runs-once-per-crash ()
  "The changes are pushed once, when the buffer reads its annotations
after a crash before the recovery after it runs."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (expected (pdf-annot-test-make-changes))
          (unsaved (pdf-annot-test-unsaved))
          (process (pdf-info-process)))
      (signal-process process 'SIGKILL)
      ;; Its sentinel runs, but not the timer of the recovery.
      (while (process-live-p process)
        (accept-process-output process 0.01 nil 1))
      (pdf-annot-getannots)
      (dotimes (_ 20)
        (accept-process-output nil 0.05))
      (should (equal unsaved (pdf-annot-test-unsaved)))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
      (save-buffer)
      (should (equal expected (pdf-annot-test-saved-file (buffer-file-name)))))))

(defun pdf-annot-test-other-program-writes (file)
  "Write FILE as another program would: FILE with a text note added on
page 5, and without the file attachment test.pdf has on page 4."
  (let ((other (make-temp-file "pdf-annot-test-" nil ".pdf")))
    (unwind-protect
        (progn
          (copy-file file other t)
          (pdf-info-addannot 5 '(0.5 0.5 0.55 0.55) 'text nil other)
          (pdf-info-delannot (alist-get 'id (car (pdf-info-getannots 4 other)))
                             other)
          (copy-file (pdf-info-save other) file t)
          (pdf-info-close other)
          (set-file-times file (time-add nil 10)))
      (delete-file other))))

(ert-deftest pdf-annot-resync-onto-a-file-changed-on-disk ()
  "If another program wrote the file, Emacs asks.  Yes puts the changes
on that version, keeping what the other program did."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (warning-minimum-log-level :debug)
          asked)
      (pdf-annot-test-make-changes)
      (let ((unsaved (pdf-annot-test-unsaved)))
        (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
        (pdf-annot-test-other-program-writes (buffer-file-name))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (prompt _choices) (setq asked prompt) '(?p)))
                  ((symbol-function 'ask-user-about-supersession-threat)
                   #'ignore))
          (pdf-annot-test-crash))
        (should (string-match-p "changed on disk" asked))
        (should (equal unsaved (pdf-annot-test-unsaved)))
        (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table)))
        ;; The other program's note is there, its attachment gone, and
        ;; no bug is reported.
        (should (cl-find 'text (pdf-info-getannots 5) :key (lambda (a) (alist-get 'type a))))
        (should-not (pdf-info-getannots 4))
        (should-not (string-match-p "issues"
                                    (with-current-buffer "*Warnings*"
                                      (buffer-string))))))))

(ert-deftest pdf-annot-resync-asks-once-while-timers-run ()
  "While Emacs asks about the file changed on disk, timers run; none of
them pushes the changes a second time, or asks again."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (asked 0))
      (pdf-annot-test-make-changes)
      (let ((unsaved (pdf-annot-test-unsaved)))
        (pdf-annot-test-other-program-writes (buffer-file-name))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (&rest _)
                     (cl-incf asked)
                     ;; As while the user reads the question.
                     (dotimes (_ 10)
                       (accept-process-output nil 0.05))
                     '(?p)))
                  ((symbol-function 'ask-user-about-supersession-threat)
                   #'ignore))
          (pdf-annot-test-crash))
        (should (= 1 asked))
        (should (equal unsaved (pdf-annot-test-unsaved)))
        (should (equal (pdf-annot-test-from-server)
                       (pdf-annot-test-from-table)))))))

(ert-deftest pdf-annot-resync-drops-to-a-file-on-a-file-changed-on-disk ()
  "Dropping the changes shows the other program's version, and writes the
changes to an .eld file, which opens.  Applying it puts them back."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (eld (concat (buffer-file-name) ".unsaved-annotations.eld"))
          unsaved)
      (pdf-annot-test-make-changes)
      (setq unsaved (pdf-annot-test-unsaved))
      (pdf-annot-test-other-program-writes (buffer-file-name))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (&rest _) '(?d)))
                ((symbol-function 'ask-user-about-supersession-threat)
                 #'ignore))
        (pdf-annot-test-crash))
      (should-not (buffer-modified-p))
      (should-not (pdf-annot-test-unsaved))
      (should (equal (pdf-annot-test-saved-file (buffer-file-name))
                     (sort (mapcar (lambda (a)
                                     (list (alist-get 'page a) (alist-get 'type a)
                                           (alist-get 'contents a)))
                                   (pdf-info-getannots))
                           (lambda (x y) (string< (format "%S" x)
                                                  (format "%S" y))))))
      (should (find-buffer-visiting eld))
      (kill-buffer (find-buffer-visiting eld))
      (should-not (pdf-annot-apply-unsaved eld))
      (should (equal unsaved (pdf-annot-test-unsaved))))))

(ert-deftest pdf-annot-resync-unmatched-annotation-is-a-bug ()
  "An annotation of the file that matches nothing after the reopen,
though no other program wrote the file, is a bug: Emacs warns and adds
it again, and the buffer stays modified."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (warning-minimum-log-level :debug))
      (let ((a (pdf-annot-test-add 1 0.1)))
        (save-buffer)
        (pdf-annot-test-add 3 0.3)
        ;; Make the version on file the table keeps for A differ from the file.
        (let* ((table (pdf-annot--table (current-buffer)))
               (number (gethash (pdf-annot-get-id a)
                                (pdf-annot--table-numbers table))))
          (setf (alist-get 'contents (gethash number (pdf-annot--table-saved table)))
                "not in the file")
          (setf (alist-get 'contents (gethash number (pdf-annot--table-annotations table)))
                "not in the file")))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (pdf-annot-test-crash)
      (should (buffer-modified-p))
      (should (string-match-p "alberti42/pdf-tools/issues"
                              (with-current-buffer "*Warnings*" (buffer-string))))
      (should (equal (pdf-annot-test-from-server) (pdf-annot-test-from-table))))))

(ert-deftest pdf-annot-resync-keeps-an-edit-another-program-removed ()
  "An edited annotation that another program removed from the file is
added again with the edit, and no bug is reported."
  (pdf-annot-test-with-copy
    (let ((pdf-info-restart-process t)
          (warning-minimum-log-level :debug)
          (file (buffer-file-name)))
      (let ((a (pdf-annot-test-add 1 0.1)))
        (save-buffer)
        (pdf-annot-put a 'contents "edited"))
      ;; The other program removes it.
      (let ((other (make-temp-file "pdf-annot-test-" nil ".pdf")))
        (copy-file file other t)
        (pdf-info-delannot (alist-get 'id (car (pdf-info-getannots 1 other)))
                           other)
        (copy-file (pdf-info-save other) file t)
        (pdf-info-close other)
        (delete-file other)
        (set-file-times file (time-add nil 10)))
      (when (get-buffer "*Warnings*") (kill-buffer "*Warnings*"))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (&rest _) '(?p)))
                ((symbol-function 'ask-user-about-supersession-threat)
                 #'ignore))
        (pdf-annot-test-crash))
      (should (equal '((added 1 highlight)) (pdf-annot-test-unsaved)))
      (should (equal "edited"
                     (alist-get 'contents (car (pdf-info-getannots 1)))))
      (should-not (string-match-p "issues"
                                  (with-current-buffer "*Warnings*"
                                    (buffer-string)))))))

;; The table adds an annotation again after a crash and on a recovery.
(ert-deftest pdf-annot-table-adds-again-at-the-same-place ()
  "An annotation added again by the table keeps its markup edges, also
where they do not follow the text: selecting the text in them again
gave other edges, a line higher or lower."
  (pdf-annot-test-with-copy
    (let* ((size (pdf-info-pagesize 1))
           ;; Whole points, which the server keeps as they are, across
           ;; the lines of text.
           (markup-edges
            (mapcar (lambda (e)
                      (list (/ (nth 0 e) (float (car size)))
                            (/ (nth 1 e) (float (cdr size)))
                            (/ (nth 2 e) (float (car size)))
                            (/ (nth 3 e) (float (cdr size)))))
                    '((100 103 300 117) (100 117 200 131))))
           (again (pdf-annot--table-push-add
                   `((page . 1) (type . highlight)
                     (markup-edges . ,markup-edges)))))
      (should (cl-every (lambda (given read)
                          (cl-every (lambda (x y) (< (abs (- x y)) 1e-5))
                                    given read))
                        markup-edges
                        (alist-get 'markup-edges again))))))

;;; Auto-save

;; Emacs 28 added this variable.  Declared here, a `let' of it reaches
;; pdf-annot also in Emacs 27, where nothing else declares it.
(defvar kill-buffer-delete-auto-save-files)

(defun pdf-annot-test-auto-save-file ()
  "Return the auto-save file of the current buffer's annotations."
  (expand-file-name (concat "#" (file-name-nondirectory (buffer-file-name))
                            ".annotations.eld#")
                    (file-name-directory (buffer-file-name))))

(ert-deftest pdf-annot-auto-save-after-each-change ()
  "Each change writes the unsaved changes to #FILE.pdf.annotations.eld#;
a save deletes it, and so does undoing the only change."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file)))
      (should (equal file (pdf-annot--auto-save-file-name)))
      (let ((a (pdf-annot-test-add 1 0.1)))
        (should (file-exists-p file))
        (with-temp-buffer
          (insert-file-contents file)
          (should (search-forward "written by the automatic save" nil t)))
        (pdf-annot-delete a))
      (should-not (file-exists-p file))
      (pdf-annot-test-add 1 0.2)
      (should (file-exists-p file))
      (save-buffer)
      (should-not (file-exists-p file)))))

(ert-deftest pdf-annot-auto-save-follows-auto-save-default ()
  "With `auto-save-default' nil, nothing is written."
  (pdf-annot-test-with-copy
    (let ((auto-save-default nil))
      (pdf-annot-test-add 1 0.1)
      (should-not (file-exists-p (pdf-annot-test-auto-save-file))))))

(ert-deftest pdf-annot-auto-save-follows-a-buffer-local-value ()
  "A buffer-local `auto-save-default', as the README sets it from
`pdf-view-mode-hook', applies to the PDF buffer only."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t))
      (setq-local auto-save-default nil)
      (pdf-annot-test-add 1 0.1)
      (should-not (file-exists-p (pdf-annot-test-auto-save-file)))
      (kill-local-variable 'auto-save-default)))
  (pdf-annot-test-with-copy
    (let ((auto-save-default nil))
      (setq-local auto-save-default t)
      (pdf-annot-test-add 1 0.1)
      (should (file-exists-p (pdf-annot-test-auto-save-file)))
      (kill-local-variable 'auto-save-default))))

(ert-deftest pdf-annot-auto-save-kept-on-revert-and-kill ()
  "A revert drops the changes and keeps the file, as Emacs keeps its own;
the next save does not delete it.  A kill keeps it too, unless
`kill-buffer-delete-auto-save-files' is non-nil and the answer is yes."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file)))
      (pdf-annot-test-add 1 0.1)
      (revert-buffer t t)
      (should (file-exists-p file))
      (set-buffer-modified-p t)
      (save-buffer)
      (should (file-exists-p file))
      (pdf-annot-test-add 1 0.1)
      (set-buffer-modified-p nil)
      (let ((kill-buffer-delete-auto-save-files nil))
        (pdf-annot--auto-save-delete-on-kill))
      (should (file-exists-p file))
      (let ((kill-buffer-delete-auto-save-files t))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
          (pdf-annot--auto-save-delete-on-kill))
        (should (file-exists-p file))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (pdf-annot--auto-save-delete-on-kill)))
      (should-not (file-exists-p file)))))

(ert-deftest pdf-annot-auto-save-of-another-session-kept-on-save ()
  "A save deletes only the auto-save file the buffer wrote since it was
saved, as Emacs does: the file of an earlier session stays."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file)))
      (pdf-annot-test-add 1 0.1)
      ;; Another session's file: this buffer did not write it.
      (setq pdf-annot--auto-saved nil)
      (save-buffer)
      (should (file-exists-p file))
      ;; With `delete-auto-save-files' nil, not even this buffer's.
      (let ((delete-auto-save-files nil))
        (pdf-annot-test-add 1 0.2)
        (save-buffer))
      (should (file-exists-p file))
      (pdf-annot-test-add 1 0.3)
      (save-buffer)
      (should-not (file-exists-p file)))))

(defmacro pdf-annot-test-after-emacs-died (&rest body)
  "Make changes in a copy of test.pdf, let Emacs die, and run BODY in a
buffer visiting the PDF again.  PDF is its file, EXPECTED the
annotations the changes give, UNSAVED the changes, FILE the auto-save
file.  The question `pdf-annot--auto-save-check' asks from a timer is
not asked: BODY calls `pdf-annot--auto-save-ask'."
  (declare (indent 0) (debug t))
  `(pdf-annot-test-with-copy
     (let* ((auto-save-default t)
            (pdf (buffer-file-name))
            (expected (pdf-annot-test-make-changes))
            (unsaved (pdf-annot-test-unsaved))
            (file (pdf-annot-test-auto-save-file))
            (timers nil))
       (should (file-exists-p file))
       ;; Emacs dies: the buffer goes without a save, nothing else runs.
       (set-buffer-modified-p nil)
       (let (kill-buffer-hook) (kill-buffer))
       ;; The next Emacs starts its own server.
       (pdf-info-quit nil t)
       (pdf-info-process-assert-running t)
       (set-file-times file (time-add nil 10))
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (_time _repeat function &rest args)
                    (push (cons function args) timers))))
         (with-current-buffer (let ((noninteractive nil))
                                (find-file-noselect pdf))
           (unless (derived-mode-p 'pdf-view-mode)
             (let ((noninteractive nil)) (pdf-view-mode)))
           (should (member (list 'pdf-annot--auto-save-ask (current-buffer))
                           timers))
           (should-not (buffer-modified-p))
           (unwind-protect
               (progn ,@body)
             (set-buffer-modified-p nil)
             (let (kill-buffer-hook) (kill-buffer))))))))

(ert-deftest pdf-annot-auto-save-recovered-after-emacs-died ()
  "After Emacs died with unsaved annotations, visiting the PDF asks
whether to recover them; yes puts them back, and the file stays until
the PDF is saved."
  (pdf-annot-test-after-emacs-died
    ;; Images of the pages as they were before the recovery.
    (dolist (page '(1 2 3 4))
      (pdf-cache-put-image page 100 "png"))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (pdf-annot--auto-save-ask (current-buffer)))
    (should (equal unsaved (pdf-annot-test-unsaved)))
    ;; The pages with changes are drawn again, not from those images.
    (should-not (pdf-cache-get-image 1 100))
    (should-not (pdf-cache-get-image 2 100))
    (should-not (pdf-cache-get-image 3 100))
    (should (pdf-cache-get-image 4 100))
    (should (buffer-modified-p))
    (should (file-exists-p file))
    (save-buffer)
    (should (equal expected (pdf-annot-test-saved-file pdf)))
    (should-not (file-exists-p file))))

(ert-deftest pdf-annot-auto-save-not-recovered-on-no ()
  "No leaves the buffer as it is and keeps the file, from which
`pdf-annot-recover-unsaved' still puts the changes back."
  (pdf-annot-test-after-emacs-died
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (pdf-annot--auto-save-ask (current-buffer)))
    (should-not (pdf-annot-test-unsaved))
    (should-not (buffer-modified-p))
    (should (file-exists-p file))
    (pdf-annot-recover-unsaved)
    (should (equal unsaved (pdf-annot-test-unsaved)))))

(ert-deftest pdf-annot-auto-save-only-a-message-in-batch ()
  "In batch Emacs, visiting a PDF with a newer auto-save file only says
so: nobody is there to answer."
  (pdf-annot-test-with-copy
    (let ((auto-save-default t)
          (file (pdf-annot-test-auto-save-file))
          (timers nil)
          (messages nil))
      (pdf-annot-test-add 1 0.1)
      (set-file-times file (time-add nil 10))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest args) (push args timers)))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (let ((noninteractive t))
          (pdf-annot--auto-save-check)))
      (should-not timers)
      (should (string-match-p "pdf-annot-recover-unsaved" (car messages))))))
