;;; tests/org/org-export-tests.el --- org/autoload/org-export.el specs -*- lexical-binding: t; -*-
;; The shell/clipboard side is smoke-only; here we stub the sinks and assert
;; org-export-to-clipboard-as-rich-text dispatches on major-mode.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/org/autoload/org-export.el")

(describe "org-export-to-clipboard-as-rich-text"
  (it "routes markdown buffers through org--yank-html-buffer"
    (let (yanked)
      (cl-letf (((symbol-function 'markdown) (lambda (&rest _) 'md-buffer))
                ((symbol-function 'org--yank-html-buffer)
                 (lambda (buf) (setq yanked buf)))
                ((symbol-function 'ox-clip-formatted-copy)
                 (lambda (&rest _) (error "ox-clip path should not run"))))
        (with-temp-buffer
          (setq major-mode 'markdown-mode)
          (org-export-to-clipboard-as-rich-text (point-min) (point-max))))
      (expect yanked :to-be 'md-buffer)))

  (it "routes gfm buffers through org--yank-html-buffer"
    (let (yanked)
      (cl-letf (((symbol-function 'markdown) (lambda (&rest _) 'gfm-buffer))
                ((symbol-function 'org--yank-html-buffer)
                 (lambda (buf) (setq yanked buf))))
        (with-temp-buffer
          (setq major-mode 'gfm-mode)
          (org-export-to-clipboard-as-rich-text (point-min) (point-max))))
      (expect yanked :to-be 'gfm-buffer)))

  (it "falls back to ox-clip-formatted-copy for other modes"
    (let (copied)
      (cl-letf (((symbol-function 'ox-clip-formatted-copy)
                 (lambda (beg end) (setq copied (list beg end)))))
        (with-temp-buffer
          (insert "hello")
          (setq major-mode 'text-mode)
          (org-export-to-clipboard-as-rich-text (point-min) (point-max))))
      (expect copied :to-equal '(1 6))))

  (it "omits before/after-string overlays from the htmlized copy"
    (let (text)
      (cl-letf (((symbol-function 'ox-clip-formatted-copy)
                 (lambda (&rest _)
                   (setq text (htmlize-add-before-after-strings 1 2 "plain")))))
        (with-temp-buffer
          (setq major-mode 'text-mode)
          (org-export-to-clipboard-as-rich-text (point-min) (point-max))))
      (expect text :to-equal "plain"))))

;; ox-clip is not installed in the batch tier; these mirror its defaults
(defvar ox-clip-osx-cmd)
(defvar ox-clip-linux-cmd)

(defun org-export-tests--yank (system html)
  "Run `org--yank-html-buffer' on HTML as if on SYSTEM; return the sink calls."
  (let ((calls nil)
        (ox-clip-osx-cmd '(("default" . "textutil -stdin -convert rtf -stdout | pbcopy")
                           ("html" . "osascript -")))
        (ox-clip-linux-cmd "xclip -verbose -i \"%f\" -t text/html -selection clipboard"))
    (with-fake-feature 'ox-clip
          (cl-letf* ((fake-featurep (symbol-function 'featurep))
                     ;; no real files: the temp file is recorded, not written
                     ((symbol-function 'make-temp-file)
                      (lambda (&rest args)
                        (push (cons :temp args) calls)
                        "/fake/ox-clip-md1.html"))
                     (fake-require (symbol-function 'require))
                     ((symbol-function 'require)
                      (lambda (feature &rest args)
                        (push (list :require feature) calls)
                        (apply fake-require feature args)))
                     ((symbol-function 'featurep)
                      (lambda (f &optional sub)
                        (if (eq f :system) (eq sub system) (funcall fake-featurep f sub))))
                     ((symbol-function 'ox-clip-get-command)
                      (lambda (options)
                        (if (stringp options) options (cdr (assoc "default" options)))))
                     ((symbol-function 'shell-command-on-region)
                      (lambda (beg end cmd &rest _)
                        (push (list :shell (buffer-substring-no-properties beg end) cmd)
                              calls)))
                     ((symbol-function 'start-process)
                      (lambda (&rest args) (push (cons :process args) calls) nil)))
            (with-temp-buffer
              (insert html)
              (org--yank-html-buffer (current-buffer)))))
    (nreverse calls)))

(describe "org--yank-html-buffer"
  (it "pipes the HTML through the default macOS command"
    (expect (org-export-tests--yank 'macos "<p>hi</p>")
            :to-equal '((:require ox-clip)
                        (:shell "<p>hi</p>" "textutil -stdin -convert rtf -stdout | pbcopy"))))

  (it "hands xclip a file that holds the HTML on linux"
    (expect (org-export-tests--yank 'linux "<p>hi</p>")
            :to-equal '((:require ox-clip)
                        (:temp "ox-clip-md" nil ".html" "<p>hi</p>")
                        (:process "ox-clip" "*ox-clip*" "xclip" "-verbose" "-i"
                                  "/fake/ox-clip-md1.html" "-t" "text/html"
                                  "-selection" "clipboard"))))

  (it "does nothing on other systems"
    (expect (org-export-tests--yank 'windows "<p>hi</p>") :to-equal '((:require ox-clip)))))
