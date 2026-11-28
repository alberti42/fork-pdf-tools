;; -*- lexical-binding: t; -*-

;; * ================================================================== *
;; * Tests not fitting anywhere else
;; * ================================================================== *

(require 'ert)

(ert-deftest pdf-tools-semantic-workaround ()
  (let (python-mode-hook)
    (require 'tablist)
    (should (null python-mode-hook))))

(ert-deftest pdf-tools-hotspots-do-not-act-on-a-stale-page ()
  "A link or an annotation of a page since closed does nothing when clicked."
  (require 'pdf-links)
  (require 'pdf-annot)
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (let ((stale t)
          acted)
      (cl-letf (((symbol-function 'pdf-view-page-stale-p) (lambda (&rest _) stale))
                ((symbol-function 'pdf-cache-pagelinks)
                 (lambda (_) '(((edges 0.1 0.1 0.2 0.2) (type . goto-dest) (page . 2)))))
                ((symbol-function 'pdf-links-action-to-string) (lambda (_) "link"))
                ((symbol-function 'pdf-links-action-perform)
                 (lambda (_) (push 'link acted)))
                ((symbol-function 'pdf-annot-activate-annotation)
                 (lambda (_) (push 'annotation acted)))
                ((symbol-function 'pdf-annot-get) (lambda (&rest _) 1)))
        (pdf-links-hotspots-function 1 '(100 . 100))
        (pdf-annot-create-hotspot-binding 'annot-1-1 nil '((page . 1)))
        (dolist (id '(link-1-1 annot-1-1))
          (funcall (lookup-key (current-local-map) (vector id 'mouse-1))))
        (should-not acted)
        (setq stale nil)
        (dolist (id '(link-1-1 annot-1-1))
          (funcall (lookup-key (current-local-map) (vector id 'mouse-1))))
        (should (equal '(annotation link) acted))))))

(ert-deftest pdf-tools-offer-restart-after-build ()
  (let (asked restarted (noninteractive nil))
    (cl-letf (((symbol-function 'pdf-info-running-p) (lambda () t))
              ((symbol-function 'y-or-n-p) (lambda (_) (setq asked t) t))
              ((symbol-function 'pdf-info-restart-server)
               (lambda () (setq restarted t))))
      ;; No question with a PDF buffer unsaved.
      (cl-letf (((symbol-function 'pdf-info-check-unsaved-pdf-buffers)
                 #'ignore))
        (pdf-tools--offer-restart "Built" nil)
        (should-not (or asked restarted)))
      (cl-letf (((symbol-function 'pdf-info-check-unsaved-pdf-buffers)
                 (lambda () t)))
        ;; No question when told not to ask.
        (pdf-tools--offer-restart "Built" t)
        (should-not (or asked restarted))
        ;; Otherwise ask, and restart on yes.
        (pdf-tools--offer-restart "Built" nil)
        (should (and asked restarted))))))

;;; Downloading a ready-made epdfinfo

(ert-deftest pdf-tools-version-is-the-version-header ()
  "`pdf-tools-version', which names the release to download from, is the
version the Version: header of pdf-tools.el says."
  (require 'pdf-tools)
  (with-temp-buffer
    (insert-file-contents (locate-library "pdf-tools.el"))
    (should (re-search-forward "^;; Version: \\(.*\\)$" nil t))
    (should (equal (match-string 1) pdf-tools-version))))

(ert-deftest pdf-tools-epdfinfo-asset-per-system ()
  "The release's file for each system, and none where it has no program."
  (require 'pdf-tools)
  (pcase-dolist (`(,type ,configuration ,asset)
                 '((gnu/linux "x86_64-pc-linux-gnu" "epdfinfo-9.9.9-linux-x86_64.tar.gz")
                   (gnu/linux "aarch64-unknown-linux-gnu" "epdfinfo-9.9.9-linux-arm64.tar.gz")
                   (darwin "aarch64-apple-darwin24.1.0" "epdfinfo-9.9.9-macos-universal.zip")
                   (darwin "x86_64-apple-darwin21.6.0" "epdfinfo-9.9.9-macos-universal.zip")
                   (windows-nt "x86_64-w64-mingw32" "epdfinfo-9.9.9-windows-x86_64.zip")
                   (berkeley-unix "x86_64-unknown-freebsd14.1" nil)
                   (gnu/linux "riscv64-unknown-linux-gnu" nil)))
    (let ((system-type type)
          (system-configuration configuration))
      (should (equal asset (pdf-tools--epdfinfo-asset "9.9.9"))))))

(ert-deftest pdf-tools-asset-directory ()
  "Each archive of a release unpacks into a directory named after it."
  (require 'pdf-tools)
  (dolist (name '("epdfinfo-2.0.0-linux-x86_64"
                  "epdfinfo-2.0.0-linux-arm64"
                  "epdfinfo-2.0.0-macos-universal"
                  "epdfinfo-2.0.0-windows-x86_64"))
    (should (equal name (pdf-tools--asset-directory (concat name ".tar.gz"))))
    (should (equal name (pdf-tools--asset-directory (concat name ".zip"))))))

(defmacro pdf-tools-test-with-fake-release (spec &rest body)
  "Run BODY with a release of pdf-tools served from a temporary directory.
SPEC is (DIR ASSET).  The release has ASSET, for Linux on x86_64,
holding an epdfinfo that prints a version, and SHA256SUMS.  DIR is a
directory to install into."
  (declare (indent 1) (debug t))
  (let ((dir (nth 0 spec)) (asset (nth 1 spec)))
    `(let* ((release (make-temp-file "pdf-tools-test-release-" t))
            (,dir (make-temp-file "pdf-tools-test-install-" t))
            (system-type 'gnu/linux)
            (system-configuration "x86_64-pc-linux-gnu")
            (pdf-tools-version "9.9.9")
            (,asset (pdf-tools--epdfinfo-asset))
            (content (expand-file-name "epdfinfo-9.9.9-linux-x86_64" release)))
       (unwind-protect
           (progn
             (make-directory content)
             (with-temp-file (expand-file-name "epdfinfo" content)
               (insert "#!/bin/sh\necho epdfinfo 1.2.1\n"))
             (with-temp-file (expand-file-name "COPYING" content)
               (insert "GPL\n"))
             (call-process "tar" nil nil nil "-czf"
                           (expand-file-name ,asset release)
                           "-C" release "epdfinfo-9.9.9-linux-x86_64")
             (delete-directory content t)
             (with-temp-file (expand-file-name "SHA256SUMS" release)
               (insert (pdf-tools--file-sha256 (expand-file-name ,asset release))
                       "  " ,asset "\n"))
             (cl-letf (((symbol-function 'pdf-tools--download)
                        (lambda (file target)
                          (copy-file (expand-file-name file release) target t)
                          target)))
               ,@body))
         (delete-directory release t)
         (delete-directory ,dir t)))))

(ert-deftest pdf-tools-download-epdfinfo-installs-the-program ()
  "The program of the release, checked against SHA256SUMS, is unpacked
into the directory, with the files that come with it, and runs."
  (require 'pdf-tools)
  (pdf-tools-test-with-fake-release (dir asset)
    (let ((program (pdf-tools-download-epdfinfo dir)))
      (should (equal (expand-file-name "epdfinfo" dir) program))
      (should (file-executable-p program))
      (should (file-exists-p (expand-file-name "COPYING" dir)))
      (should (equal "epdfinfo 1.2.1\n"
                     (with-output-to-string
                       (call-process program nil standard-output)))))))

(ert-deftest pdf-tools-download-epdfinfo-replaces-the-old-program ()
  "The download puts a new file in place of the old program, which it
does not write over: a server running the old one keeps it."
  (require 'pdf-tools)
  (pdf-tools-test-with-fake-release (dir asset)
    (let ((old (expand-file-name "epdfinfo" dir)))
      (with-temp-file old (insert "old\n"))
      (let ((inode (file-attribute-inode-number (file-attributes old))))
        (pdf-tools-download-epdfinfo dir)
        (should-not (equal inode (file-attribute-inode-number
                                  (file-attributes old))))
        (should (equal "epdfinfo 1.2.1\n"
                       (with-output-to-string
                         (call-process old nil standard-output))))
        ;; No temporary file is left.
        (should-not (directory-files dir nil "\\`\\.pdf-tools-"))))))

(ert-deftest pdf-tools-download-epdfinfo-refuses-a-wrong-checksum ()
  "A download that does not match SHA256SUMS is not installed."
  (require 'pdf-tools)
  (pdf-tools-test-with-fake-release (dir asset)
    (with-temp-file (expand-file-name "SHA256SUMS" release)
      (insert (make-string 64 ?0) "  " asset "\n"))
    (should-error (pdf-tools-download-epdfinfo dir))
    (should-not (file-exists-p (expand-file-name "epdfinfo" dir)))))

(ert-deftest pdf-tools-epdfinfo-source-follows-the-option ()
  "Download or build as `pdf-tools-epdfinfo-source' says; build where
the release has no program; ask only with `ask'."
  (require 'pdf-tools)
  (let ((system-type 'gnu/linux)
        (system-configuration "x86_64-pc-linux-gnu")
        asked)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (&rest _) (setq asked t) '(?b))))
      (let ((pdf-tools-epdfinfo-source 'download))
        (should (eq 'download (pdf-tools--epdfinfo-source nil "p"))))
      (let ((pdf-tools-epdfinfo-source 'build))
        (should (eq 'build (pdf-tools--epdfinfo-source nil "p"))))
      (let ((pdf-tools-epdfinfo-source 'ask))
        (should (eq 'download (pdf-tools--epdfinfo-source t "p")))
        (should-not asked)
        (should (eq 'build (pdf-tools--epdfinfo-source nil "p")))
        (should asked))
      (let ((pdf-tools-epdfinfo-source 'download)
            (system-type 'berkeley-unix))
        (should (eq 'build (pdf-tools--epdfinfo-source nil "p")))))))

(ert-deftest pdf-tools-install-builds-when-the-download-fails ()
  "A download that fails, e.g. offline, falls back to building."
  (require 'pdf-tools)
  (let ((pdf-tools-epdfinfo-source 'download)
        (system-type 'gnu/linux)
        (system-configuration "x86_64-pc-linux-gnu")
        built)
    (cl-letf (((symbol-function 'pdf-info-running-p) #'ignore)
              ((symbol-function 'pdf-info-check-epdfinfo)
               (lambda (&rest _) (error "No epdfinfo")))
              ((symbol-function 'pdf-tools-download-epdfinfo)
               (lambda (&rest _) (error "Offline")))
              ((symbol-function 'pdf-tools-build-server)
               (lambda (&rest _) (setq built t))))
      (pdf-tools-install t nil t)
      (should built))))

(ert-deftest pdf-tools-download-refuses-an-http-error ()
  "A file the server does not have, e.g. of a release not published yet,
is an error, not a file holding the server's error page; a file it has
is written as it came, without the headers."
  (require 'pdf-tools)
  ;; Loaded here, url would replace the fake below with the real
  ;; function, and the test would download from GitHub.
  (require 'url)
  (let ((target (make-temp-file "pdf-tools-test-download-"))
        (pdf-tools-version "9.9.9"))
    (delete-file target)
    (unwind-protect
        (cl-flet ((answer (status body)
                    (lambda (&rest _)
                      (let ((buffer (generate-new-buffer " *http*")))
                        (with-current-buffer buffer
                          (set-buffer-multibyte nil)
                          (insert (format "HTTP/1.1 %d X\r\nContent-Type: x\r\n\r\n" status)
                                  body)
                          (setq-local url-http-response-status status))
                        buffer))))
          (cl-letf (((symbol-function 'url-retrieve-synchronously)
                     (answer 404 "Not Found")))
            (should-error (pdf-tools--download "SHA256SUMS" target))
            (should-not (file-exists-p target)))
          (cl-letf (((symbol-function 'url-retrieve-synchronously)
                     (answer 200 "abc\n\n\377binary")))
            (pdf-tools--download "SHA256SUMS" target)
            (should (equal "abc\n\n\377binary"
                           (with-temp-buffer
                             (set-buffer-multibyte nil)
                             (insert-file-contents-literally target)
                             (buffer-string))))))
      (when (file-exists-p target) (delete-file target)))))
