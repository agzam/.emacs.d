;;; tests/elisp/misc-tests.el --- elisp/autoload/misc.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/elisp/autoload/misc.el")

(describe "elisp-fully-qualified-name"
  (it "derives ns/name from the defining library"
    (with-temp-buffer
      (insert "info-copy-node-url")
      (goto-char (point-min))
      (expect (elisp-fully-qualified-name)
              :to-equal "misc/info-copy-node-url")))

  (it "falls back to the visited file's stem for unknown symbols"
    (let ((file (make-temp-file "myns" nil ".el")))
      (unwind-protect
          (with-current-buffer (find-file-noselect file)
            (insert "totally-undefined-thing-xyz")
            (goto-char (point-min))
            (expect (elisp-fully-qualified-name)
                    :to-match "/totally-undefined-thing-xyz\\'")
            (set-buffer-modified-p nil)
            (kill-buffer))
        (delete-file file))))

  (it "returns nil with no symbol at point"
    (with-temp-buffer
      (expect (elisp-fully-qualified-name) :to-be nil))))

;; git-link declares it special; the command let-binds it around git-link-kill
(defvar git-link-default-branch nil)

(defun misc-tests--gh-link (main-branch?)
  "Run the gh-link command on a known symbol; return (RESULT BRANCH KILLED SHOWN)."
  (let ((kill-ring nil)
        branch shown)
    (with-fake-feature 'git-link
      (cl-letf (((symbol-function 'magit-main-branch) (lambda () "main"))
                ((symbol-function 'git-link-kill)
                 (lambda ()
                   (setq branch git-link-default-branch)
                   "https://github.com/o/r/blob/x/misc.el#L9"))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
        (with-temp-buffer
          (insert "info-copy-node-url")
          (goto-char (point-min))
          (list (elisp-fully-qualified-symbol-with-gh-link main-branch?)
                branch (car kill-ring) shown))))))

(describe "elisp-fully-qualified-symbol-with-gh-link"
  (it "kills, shows and returns a markdown link to the symbol"
    (let ((link "[misc/info-copy-node-url](https://github.com/o/r/blob/x/misc.el#L9)"))
      (expect (misc-tests--gh-link nil) :to-equal (list link nil link link))))

  (it "pins the link to the main branch with a prefix argument"
    (expect (nth 1 (misc-tests--gh-link '(4))) :to-equal "main"))

  (it "loads git-link so its branch variable binds dynamically"
    (let (required)
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _) (push feature required) feature))
                ((symbol-function 'git-link-kill) (lambda () nil)))
        (with-temp-buffer
          (elisp-fully-qualified-symbol-with-gh-link)))
      (expect (memq 'git-link required) :to-be-truthy)))

  (it "returns nil when git-link finds no URL"
    (with-fake-feature 'git-link
      (cl-letf (((symbol-function 'git-link-kill) (lambda () nil)))
        (with-temp-buffer
          (insert "car")
          (goto-char (point-min))
          (expect (elisp-fully-qualified-symbol-with-gh-link) :to-be nil))))))

(describe "info-copy-node-url"
  (it "copies the online manual URL of the current node"
    (require 'info)
    (let ((kill-ring nil))
      (with-temp-buffer
        (setq major-mode 'Info-mode)
        (setq-local Info-current-file "/usr/share/info/emacs/elisp")
        (setq-local Info-current-node "Hooks")
        (cl-letf (((symbol-function 'message) #'format))
          (expect (info-copy-node-url) :to-equal
                  "Copied: https://www.gnu.org/software/emacs/manual/html_node/elisp/Hooks.html"))
        (expect (car kill-ring) :to-equal
                "https://www.gnu.org/software/emacs/manual/html_node/elisp/Hooks.html"))))

  (it "drops the file extension from the manual name"
    (require 'info)
    (let ((kill-ring nil))
      (with-temp-buffer
        (setq major-mode 'Info-mode)
        (setq-local Info-current-file "/usr/share/info/elisp.info")
        (setq-local Info-current-node "Top")
        (cl-letf (((symbol-function 'message) #'ignore))
          (info-copy-node-url))
        (expect (car kill-ring) :to-equal
                "https://www.gnu.org/software/emacs/manual/html_node/elisp/"))))

  (it "signals outside Info"
    (with-temp-buffer
      (expect (info-copy-node-url) :to-throw 'error '("Not in Info mode")))))
