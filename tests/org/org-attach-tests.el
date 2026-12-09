;;; tests/org/org-attach-tests.el --- org/autoload/org-attach.el specs -*- lexical-binding: t; -*-
;; yank-from-clipboard needs a GUI clipboard - smoke-only.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'yank-media)

(load-module-file "modules/org/autoload/org-attach.el")

(defmacro org-attach-tests--with-org-download (required &rest body)
  "Run BODY with org-download faked as loaded, pushing required features to REQUIRED."
  (declare (indent 1))
  `(with-fake-feature 'org-download
     (cl-letf* ((fake-require (symbol-function 'require))
                ((symbol-function 'require)
                 (lambda (feature &rest args)
                   (push feature ,required)
                   (apply fake-require feature args))))
       (with-temp-buffer
         (setq major-mode 'org-mode)
         ,@body))))

(describe "yank-media--tiff-as-png-a"
  (it "feeds the raw tiff bytes to magick from a unibyte buffer"
    (let (seen)
      (cl-letf (((symbol-function 'shell-command-on-region)
                 (lambda (beg end cmd &rest _)
                   (setq seen (list cmd (buffer-substring-no-properties beg end)
                                    enable-multibyte-characters))
                   (delete-region beg end)
                   (insert "PNG"))))
        (yank-media--tiff-as-png-a #'ignore "image/tiff" "II*\0\377\330"))
      (expect seen :to-equal (list "magick tiff:- png:-" "II*\0\377\330" nil))))

  (it "converts tiff payloads to png before delegating"
    (let (seen)
      (cl-letf (((symbol-function 'shell-command-on-region)
                 (lambda (beg end _cmd &optional _buf _no-mark)
                   (delete-region beg end)
                   (insert "PNGDATA"))))
        (yank-media--tiff-as-png-a
         (lambda (mimetype data) (setq seen (list mimetype data)))
         "image/tiff" "TIFFDATA"))
      (expect seen :to-equal '("image/png" "PNGDATA"))))
  (it "passes other mimetypes through untouched"
    (let (seen)
      (yank-media--tiff-as-png-a
       (lambda (mimetype data) (setq seen (list mimetype data)))
       "image/png" "RAW")
      (expect seen :to-equal '("image/png" "RAW")))))

(describe "org-attach-file-and-insert-link"
  (it "refuses to run outside org-mode"
    (with-temp-buffer
      (setq major-mode 'fundamental-mode)
      (expect (org-attach-file-and-insert-link "x") :to-throw 'user-error)))

  (it "routes a base64 png data uri to org-download-dnd-base64"
    (let (seen)
      (with-fake-feature 'org-download
        (cl-letf (((symbol-function 'org-download-dnd-base64)
                   (lambda (path _) (setq seen (list 'b64 path)))))
          (with-temp-buffer
            (setq major-mode 'org-mode)
            (org-attach-file-and-insert-link "data:image/png;base64,AAAA"))))
      (expect seen :to-equal '(b64 "data:image/png;base64,AAAA"))))

  (it "routes an image url to org-download-image"
    (let (seen)
      (with-fake-feature 'org-download
        (cl-letf (((symbol-function 'org-download-image)
                   (lambda (uri) (setq seen (list 'img uri)))))
          (with-temp-buffer
            (setq major-mode 'org-mode)
            (org-attach-file-and-insert-link "https://ex.com/pic.png"))))
      (expect seen :to-equal '(img "https://ex.com/pic.png"))))

  (it "downloads a non-image url then inserts a link"
    (let (copied linked)
      (with-fake-feature 'org-download
        (cl-letf (((symbol-function 'org-download--fullname)
                   (lambda (uri) (concat "/tmp/" (file-name-nondirectory uri))))
                  ((symbol-function 'url-copy-file)
                   (lambda (uri new &rest _) (setq copied (list uri new))))
                  ((symbol-function 'org-download-insert-link)
                   (lambda (uri new) (setq linked (list uri new)))))
          (with-temp-buffer
            (setq major-mode 'org-mode)
            (org-attach-file-and-insert-link "https://ex.com/notes.txt"))))
      (expect copied :to-equal '("https://ex.com/notes.txt" "/tmp/notes.txt"))
      (expect linked :to-equal '("https://ex.com/notes.txt" "/tmp/notes.txt"))))

  (it "loads org-download and passes the data uri with no filename"
    (let (required seen)
      (cl-letf (((symbol-function 'org-download-dnd-base64)
                 (lambda (&rest args) (setq seen args))))
        (org-attach-tests--with-org-download required
          (org-attach-file-and-insert-link "data:image/png;base64,AAAA")))
      (expect required :to-contain 'org-download)
      (expect seen :to-equal '("data:image/png;base64,AAAA" nil))))

  (it "copies local files, even ones named like a url scheme"
    ;; only a scheme followed by :/ at the start marks a url
    (dolist (path '("httpd.txt" "/notes/file:/x.txt"))
      (let (copied fetched linked required)
        (cl-letf (((symbol-function 'org-download--fullname)
                   (lambda (uri) (concat "/attach/" (file-name-nondirectory uri))))
                  ((symbol-function 'url-copy-file)
                   (lambda (&rest args) (setq fetched args)))
                  ((symbol-function 'copy-file)
                   (lambda (&rest args) (setq copied args)))
                  ((symbol-function 'org-download-insert-link)
                   (lambda (&rest args) (setq linked args))))
          (org-attach-tests--with-org-download required
            (org-attach-file-and-insert-link path)))
        (expect fetched :to-be nil)
        (expect copied :to-equal (list path (concat "/attach/" (file-name-nondirectory path))))
        (expect (car linked) :to-equal path))))

  (it "fetches file: urls"
    (let (fetched required)
      (cl-letf (((symbol-function 'org-download--fullname) (lambda (_) "/attach/x.txt"))
                ((symbol-function 'url-copy-file) (lambda (&rest args) (setq fetched args)))
                ((symbol-function 'copy-file) (lambda (&rest _) (error "Copied")))
                ((symbol-function 'org-download-insert-link) #'ignore))
        (org-attach-tests--with-org-download required
          (org-attach-file-and-insert-link "file:///tmp/x%20y.txt")))
      (expect fetched :to-equal '("file:///tmp/x y.txt" "/attach/x.txt"))))

  (it "reports a failed attachment as a user error"
    (let (required err)
      (cl-letf (((symbol-function 'org-download-image)
                 (lambda (_) (error "Boom"))))
        (org-attach-tests--with-org-download required
          ;; buttercup turns debug-on-error on, which condition-case-unless-debug obeys
          (setq err (let ((debug-on-error nil))
                      (condition-case e
                          (org-attach-file-and-insert-link "https://ex.com/a.png")
                        (user-error e))))))
      (expect err :to-equal '(user-error "Failed to attach file: Boom")))))

(describe "yank-from-clipboard"
  (defun org-attach-tests--yank (error-message flameshot-exists system)
    "Run `yank-from-clipboard' with yank-media failing with ERROR-MESSAGE."
    (let (calls)
      (cl-letf* ((real-featurep (symbol-function 'featurep))
                 ((symbol-function 'executable-find) (lambda (cmd) (push (list :find cmd) calls) t))
                 ((symbol-function 'featurep)
                  (lambda (f &optional sub)
                    (if (eq f :system) (eq sub system) (funcall real-featurep f sub))))
                 ((symbol-function 'call-interactively)
                  (lambda (cmd &rest _)
                    (push (list :call cmd yank-media-preferred-types) calls)
                    (when error-message (error "%s" error-message))))
                 ((symbol-function 'file-exists-p)
                  (lambda (f) (push (list :exists f) calls) flameshot-exists))
                 ((symbol-function 'shell-command-to-string)
                  (lambda (cmd) (push (list :shell cmd) calls) "")))
        (yank-from-clipboard))
      (nreverse calls)))

  (it "yanks the clipboard image, preferring tiff"
    (expect (org-attach-tests--yank nil t 'macos)
            :to-equal '((:find "magick") (:call yank-media (image/tiff)))))

  (it "opens flameshot when the clipboard holds nothing to yank"
    (let ((msg "No handler in the current buffer for anything on the clipboard"))
      (expect (org-attach-tests--yank msg t 'macos)
              :to-equal
              `((:find "magick") (:call yank-media (image/tiff))
                (:exists "/Applications/flameshot.app/Contents/MacOS/flameshot")
                (:shell "/Applications/flameshot.app/Contents/MacOS/flameshot gui")))
      (expect (last (org-attach-tests--yank msg t 'linux) 2)
              :to-equal '((:exists "flameshot") (:shell "flameshot gui")))
      (expect (last (org-attach-tests--yank msg nil 'linux))
              :to-equal '((:exists "flameshot")))))

  (it "swallows other yank errors"
    (expect (last (org-attach-tests--yank "Other trouble" t 'macos))
            :to-equal '((:call yank-media (image/tiff)))))

  (it "needs imagemagick"
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (expect (yank-from-clipboard) :to-throw 'error '("Imagemagick is not found")))))
