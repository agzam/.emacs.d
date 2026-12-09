;;; tests/pdf/emureader-tests.el --- pdf/autoload/emureader.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; emureader isn't installed in the batch tier.
(defvar save-place-alist nil)
(defvar emureader-current-doc-pagecount nil)
(defvar emureader-directory nil)

(load-module-file "modules/pdf/autoload/emureader.el")

(describe "keep-pdf-viewer"
  (it "drops emureader's PDF entry and keeps the rest"
    (let ((auto-mode-alist '(("\\.pdf\\'" . emureader-mode)
                             ("\\.epub\\'" . emureader-mode)
                             ("\\.pdf\\'" . pdf-view-mode))))
      (keep-pdf-viewer)
      (expect auto-mode-alist
              :to-equal '(("\\.epub\\'" . emureader-mode)
                          ("\\.pdf\\'" . pdf-view-mode))))))

(defun emureader-tests--toggle-from (mode)
  "Run `toggle-emureader' in a buffer in MODE; return what `find-file' saw."
  (let (seen killed)
    (with-temp-buffer
      (setq major-mode mode
            buffer-file-name "/tmp/book.pdf")
      (cl-letf (((symbol-function 'kill-buffer)
                 (lambda (&rest args) (setq killed (cons (current-buffer) args))))
                ((symbol-function 'find-file)
                 (lambda (file)
                   (setq seen (list :file file
                                    :killed (and (eq (car killed) (current-buffer))
                                                 (null (cdr killed)))
                                    :remap major-mode-remap-alist
                                    :magic magic-mode-alist
                                    :auto auto-mode-alist)))))
        (let ((major-mode-remap-alist '((pdf-view-mode . emureader-mode)))
              (magic-mode-alist '(("%PDF" . pdf-view-mode))))
          (toggle-emureader)))
      (setq buffer-file-name nil))
    seen))

(describe "toggle-emureader"
  (it "forces emureader on a document in another viewer"
    (let ((seen (emureader-tests--toggle-from 'pdf-view-mode)))
      (expect (plist-get seen :file) :to-equal "/tmp/book.pdf")
      (expect (plist-get seen :killed) :to-be t)
      (expect (plist-get seen :magic) :to-be nil)
      (expect (plist-get seen :auto) :to-equal '(("" . emureader-mode)))))

  (it "reopens out of emureader without the remap"
    (let ((seen (emureader-tests--toggle-from 'emureader-mode)))
      (expect (plist-get seen :file) :to-equal "/tmp/book.pdf")
      (expect (plist-get seen :killed) :to-be t)
      (expect (plist-get seen :remap) :to-be nil)
      (expect (plist-get seen :magic) :to-equal '(("%PDF" . pdf-view-mode)))))

  (it "refuses a buffer that visits no file"
    (with-temp-buffer
      (expect (toggle-emureader) :to-throw 'user-error))))

(defun emureader-tests--fit (window-width width-after-height-fit)
  "Fits `fit-emureader-page' runs for a page WIDTH-AFTER-HEIGHT-FIT wide."
  (let (fits)
    (cl-letf (((symbol-function 'emureader-fit-to-height)
               (lambda () (push 'height fits)))
              ((symbol-function 'emureader-fit-to-width)
               (lambda () (push 'width fits)))
              ((symbol-function 'emureader--get-current-doc-image-size)
               (lambda (&rest _) (cons width-after-height-fit 1000)))
              ((symbol-function 'window-body-width)
               (lambda (&optional window pixelwise)
                 (cl-assert (null window))
                 ;; a 10-pixel column: without PIXELWISE the window looks tiny
                 (if pixelwise window-width (/ window-width 10)))))
      (fit-emureader-page))
    (nreverse fits)))

(describe "fit-emureader-page"
  (it "keeps the height fit when the page is narrower than the window"
    (expect (emureader-tests--fit 1200 800) :to-equal '(height)))

  (it "keeps the height fit when the page fills the window exactly"
    (expect (emureader-tests--fit 800 800) :to-equal '(height)))

  (it "compares the window with the page's width, not its height"
    (expect (emureader-tests--fit 900 800) :to-equal '(height)))

  (it "falls back to the width fit when the height fit overflows the window"
    (expect (emureader-tests--fit 600 800) :to-equal '(height width))))

(describe "show-emureader-progress"
  (it "reports the page as a percentage of the document"
    (let ((emureader-current-doc-pagecount 10))
      (cl-letf (((symbol-function 'emureader-current-doc-pagenumber)
                 (lambda (&rest _) 5)))
        (expect (show-emureader-progress) :to-equal "at 50.0%")))))

(defun emureader-tests--page-text (output status)
  "Call `current-emureader-page-text' on page 7 while mutool prints OUTPUT.
mutool exits with STATUS; return the text and mutool's arguments."
  (let (args)
    (with-temp-buffer
      (setq buffer-file-name "/tmp/book.epub")
      (unwind-protect
          (cl-letf (((symbol-function 'emureader-current-doc-pagenumber)
                     (lambda (&rest _) 7))
                    ((symbol-function 'call-process)
                     (lambda (program infile destination display &rest process-args)
                       (setq args (append (list program infile destination display)
                                          process-args))
                       (insert output)
                       status)))
            (list :text (current-emureader-page-text) :args args))
        (setq buffer-file-name nil)))))

(describe "current-emureader-page-text"
  (it "reads the shown page dehyphenated, each paragraph on one line"
    (let ((got (emureader-tests--page-text
                (concat "I\n\n"
                        "Llegaron al canal \n  por la brecha\nque sube.\n \n"
                        "Eran cinco.\n\n\f\n")
                0)))
      (expect (plist-get got :args)
              :to-equal '("mutool" nil (t nil) nil
                          "draw" "-q" "-F" "txt" "-O" "dehyphenate"
                          "-o" "-" "/tmp/book.epub" "7"))
      (expect (plist-get got :text)
              :to-equal "I\n\nLlegaron al canal por la brecha que sube.\n\nEran cinco.")))

  (it "signals when mutool cannot read the page"
    (expect (emureader-tests--page-text "" 1) :to-throw 'error)))

(describe "emureader-saveplace-skip-foreign-a"
  (let ((file "/tmp/book.pdf"))
    (it "lets emureader read its own record"
      (with-temp-buffer
        (setq buffer-file-name file)
        (let ((save-place-alist
               `((,file . [("emureader-saveplace" (filename . ,file) (page . 4))]))))
          (expect (emureader-saveplace-skip-foreign-a) :to-be-truthy))
        (setq buffer-file-name nil)))

    (it "skips saveplace-pdf-view's record, which it would read as a bookmark"
      (with-temp-buffer
        (setq buffer-file-name file)
        (let ((save-place-alist
               `((,file . [((pdf-view-bookmark . ("x" (page . 4))))]))))
          (expect (emureader-saveplace-skip-foreign-a) :to-be nil))
        (setq buffer-file-name nil)))

    (it "skips a plain position and a missing record"
      (with-temp-buffer
        (setq buffer-file-name file)
        (let ((save-place-alist `((,file . 1234))))
          (expect (emureader-saveplace-skip-foreign-a) :to-be nil))
        (let ((save-place-alist nil))
          (expect (emureader-saveplace-skip-foreign-a) :to-be nil))
        (setq buffer-file-name nil)))))

(describe "skip-large-file-prompt-for-documents-a"
  (it "asks only about files no document viewer opens"
    (let ((auto-mode-alist '(("\\.pdf\\'" . pdf-view-mode)
                             ("\\.txt\\'" . text-mode))))
      (expect (skip-large-file-prompt-for-documents-a 1 "open" "SCAN.PDF") :to-be nil)
      (expect (skip-large-file-prompt-for-documents-a 1 "open" "notes.txt") :to-be t))))

(describe "installed-mupdf-version"
  (it "reads the version mutool -v reports"
    (let (args)
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name) (and (equal name "mutool") "/usr/bin/mutool")))
                ((symbol-function 'call-process)
                 (lambda (&rest call) (setq args call) (insert "mutool version 1.28.7\n") 0)))
        (expect (installed-mupdf-version) :to-equal "1.28.7"))
      (expect args :to-equal '("/usr/bin/mutool" nil (t t) nil "-v"))))

  (it "answers nil when mutool names no version, or is missing"
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/usr/bin/mutool"))
              ((symbol-function 'call-process)
               (lambda (&rest _) (insert "usage: mutool <command>\n") 1)))
      (expect (installed-mupdf-version) :to-be nil))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (expect (installed-mupdf-version) :to-be nil))))

(defun emureader-tests--drop-module (built-for installed)
  "Run `drop-stale-emureader-module-a' on a module built for MuPDF BUILT-FOR.
mutool reports INSTALLED; return which of the module and its object remain."
  (let* ((dir (make-temp-file "emureader-module" t))
         (module (file-name-concat dir (concat "emureader-dyn" module-file-suffix)))
         (object (file-name-concat dir "render" "render-core.o")))
    (unwind-protect
        (let ((coding-system-for-write 'binary)
              (emureader-directory dir))
          (make-directory (file-name-directory object))
          (write-region (concat "header\0" built-for "\0rest") nil module nil 'silent)
          (write-region "object" nil object nil 'silent)
          (cl-letf (((symbol-function 'installed-mupdf-version) (lambda () installed)))
            (drop-stale-emureader-module-a))
          (list :module (file-exists-p module) :object (file-exists-p object)))
      (delete-directory dir t))))

(describe "drop-stale-emureader-module-a"
  (it "deletes a module built for another MuPDF, with its objects, and says so"
    (spy-on 'message)
    (expect (emureader-tests--drop-module "1.28.6" "1.28.7")
            :to-equal '(:module nil :object nil))
    (expect 'message :to-have-been-called-with
            "emureader: the module was built for another MuPDF than %s" "1.28.7"))

  (it "tells a version from a longer one that starts with it"
    (expect (emureader-tests--drop-module "1.28.70" "1.28.7")
            :to-equal '(:module nil :object nil)))

  (it "keeps a module built for the installed MuPDF"
    (expect (emureader-tests--drop-module "1.28.7" "1.28.7")
            :to-equal '(:module t :object t))))

;;; emureader-tests.el ends here
