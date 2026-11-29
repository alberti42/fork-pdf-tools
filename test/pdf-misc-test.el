;; -*- lexical-binding: t -*-

(require 'pdf-misc)

(ert-deftest pdf-misc-size-indication-asks-no-server ()
  "The mode-line construct may not ask the server: it runs during
redisplay.  Without the size of a page, it shows nothing."
  (pdf-test-with-test-pdf
    (switch-to-buffer (current-buffer))
    ;; Batch Emacs does not redisplay, which sets up the window.
    (setq image-mode-winprops-alist nil)
    (setq pdf-view--mode-line-number-of-pages (pdf-cache-number-of-pages))
    (pdf-cache-read-pagesizes)
    (image-mode-window-put 'page 1)
    (should (equal " Top" (pdf-misc-size-indication)))
    (pdf-cache--data-clear 'pagesize 2)
    (set-window-parameter nil 'pdf-misc--page-bottoms nil)
    (let (queried)
      (cl-letf (((symbol-function 'pdf-info-query)
                 (lambda (cmd &rest _) (setq queried cmd))))
        (should (equal "" (pdf-misc-size-indication)))
        (should-not queried)))))

(ert-deftest pdf-misc-position-spec-as-emacs ()
  "%p, %P and %q give the strings Emacs gives for a buffer of text."
  ;; A document of 1000 pixels, a window of 200, a margin of 2.
  (cl-flet ((spec (s top) (pdf-misc--position-spec s top (+ top 200) 1000 2)))
    (should (equal "Top" (spec ?p 0)))
    (should (equal "25%" (spec ?p 250)))
    (should (equal "Bottom" (spec ?p 800)))
    (should (equal "Bottom" (spec ?p 798)))
    (should (equal "Top20%" (spec ?P 0)))
    (should (equal "45%" (spec ?P 250)))
    (should (equal "Bottom" (spec ?P 800)))
    (should (equal "0-20%" (spec ?q 0)))
    (should (equal "25-45%" (spec ?q 250)))
    (should (equal "80-100%" (spec ?q 800))))
  (should (equal "All" (pdf-misc--position-spec ?p 0 1000 1000 2)))
  (should (equal "All   " (pdf-misc--position-spec ?q 0 1000 1000 2))))

(ert-deftest pdf-misc-size-indication-follows-mode-line-percent-position ()
  "The position is of the whole document, in the form of
`mode-line-percent-position'."
  (pdf-test-with-test-pdf
    (switch-to-buffer (current-buffer))
    ;; Batch Emacs does not redisplay, which sets up the window.
    (setq image-mode-winprops-alist nil)
    (image-mode-window-put 'page 2)
    ;; Three pages of 400 pixels with their margins, a window of 300,
    ;; scrolled 100 pixels into page 2: 500 pixels above its top.
    (cl-letf (((symbol-function 'pdf-misc--page-bottoms)
               (lambda (_) [0 400 800 1200]))
              ((symbol-function 'window-vscroll) (lambda (&rest _) 100))
              ((symbol-function 'window-body-height) (lambda (&rest _) 300)))
      (let ((mode-line-percent-position '(-3 "%p")))
        (should (equal " 42%%" (pdf-misc-size-indication))))
      (let ((mode-line-percent-position '(-3 "%p")))
        (cl-letf (((symbol-function 'window-vscroll) (lambda (&rest _) 500)))
          (should (equal " Bot" (pdf-misc-size-indication)))))
      (let ((mode-line-percent-position '(-3 "%P")))
        (should (equal " 67%%" (pdf-misc-size-indication))))
      (let ((mode-line-percent-position '(6 "%q")))
        (should (equal " 42-67%%" (pdf-misc-size-indication))))
      (let ((mode-line-percent-position '(8 "%q")))
        (should (equal " 42-67%%  " (pdf-misc-size-indication))))
      (let ((mode-line-percent-position nil))
        (should (equal "" (pdf-misc-size-indication)))))))
