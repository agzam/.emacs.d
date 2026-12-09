;;; tests/elisp/create-package-tests.el --- elisp/autoload/create-package.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/elisp/autoload/create-package.el")

;; special declaration so the let-bindings below are dynamic
(defvar magit-clone-default-directory)

(defconst create-package-tests--now
  (encode-time '(0 0 12 4 3 2031 nil nil t))
  "Fixed clock for the scaffold: March 4, 2031, noon UTC.")

;; Native trampolines for these primitives compile on their first stub, and
;; would write the eln cache through the guarded write-region below.
(dolist (fn '(write-region make-directory format-time-string message call-process))
  (cl-letf (((symbol-function fn) #'ignore))
    nil))

(defun create-package-tests--guard (root fn)
  "Wrap FN so it signals for a path argument outside ROOT."
  (lambda (path &rest args)
    (unless (file-in-directory-p (expand-file-name path) root)
      (error "Write outside the test root: %s" path))
    (apply fn path args)))

(cl-defun create-package-tests--scaffold
    (name &key (clone-dir 'root) (author "Test Author") (email "test@example.com")
          (download (lambda (&rest _) (error "no network in tests"))))
  "Scaffold NAME into a temp root with all externals stubbed.
CLONE-DIR `root' clones into the root, nil leaves the default under a temp HOME."
  (let* ((root (file-name-as-directory (file-truename (make-temp-file "pkg-root" t))))
         (default-directory root)
         (process-environment (cons (concat "HOME=" root) process-environment))
         (magit-clone-default-directory (if (eq clone-dir 'root) root clone-dir))
         (user-full-name author)
         (user-mail-address email)
         (real-format-time-string (symbol-function 'format-time-string))
         (real-write-region (symbol-function 'write-region))
         (real-make-directory (symbol-function 'make-directory))
         messages process-args)
    (cl-letf (((symbol-function 'shell-command-to-string)
               (lambda (cmd)
                 (cond ((string-match-p "github.user" cmd) "testuser\n")
                       ((string-match-p "user.name" cmd) "Shell Name\n")
                       ((string-match-p "user.email" cmd) "shell@example.com\n")
                       (t "unexpected\n"))))
              ((symbol-function 'format-time-string)
               (lambda (fmt &rest _)
                 (funcall real-format-time-string fmt create-package-tests--now t)))
              ((symbol-function 'url-copy-file) download)
              ((symbol-function 'write-region)
               (lambda (start end file &rest args)
                 (unless (file-in-directory-p (expand-file-name file) root)
                   (error "Write outside the test root: %s" file))
                 (apply real-write-region start end file args)))
              ((symbol-function 'make-directory)
               (create-package-tests--guard root real-make-directory))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
              ((symbol-function 'call-process)
               (lambda (&rest args)
                 (push (cons default-directory args) process-args)
                 0)))
      (condition-case err
          (list :dir (create-emacs-package name) :root root
                :messages messages :process-args process-args)
        (error (delete-directory root t)
               (signal (car err) (cdr err)))))))

(defun create-package-tests--read (dir file)
  "Contents of FILE under DIR."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file dir))
    (buffer-string)))

(describe "create-emacs-package"
  (it "scaffolds the full package layout with substituted templates"
    (let* ((result (create-package-tests--scaffold "mypkg"))
           (dir (plist-get result :dir)))
      (unwind-protect
          (progn
            (expect dir :to-equal (expand-file-name "testuser/mypkg.el"
                                                    (plist-get result :root)))
            (dolist (f '("mypkg.el" "Makefile" "README.org" "changelog.org"
                         ".gitignore" ".github/workflows/run-tests.yml"
                         "test/mypkg-tests.el" "LICENSE"))
              (expect (file-exists-p (expand-file-name f dir)) :to-be-truthy))
            (let ((case-fold-search nil)
                  (main (create-package-tests--read dir "mypkg.el")))
              (expect main :not :to-match "{{")
              (expect main :to-match "^;;; mypkg\\.el")
              (expect main :to-match "^;; Copyright (C) 2031 Test Author$")
              (expect main :to-match "^;; Author: Test Author <test@example\\.com>$")
              (expect main :to-match "^;; Created: March 4, 2031$")
              (expect main :to-match "https://github\\.com/testuser/mypkg\\.el"))
            (expect (create-package-tests--read dir "changelog.org")
                    :to-match "^\\* 0\\.1\\.0 (2031-03-04)$")
            (expect (create-package-tests--read dir "LICENSE")
                    :to-match "GPL-3.0-or-later")
            (expect (mapcar #'cdr (plist-get result :process-args))
                    :to-equal '(("git" nil nil nil "init")))
            (expect (file-name-as-directory (car (car (plist-get result :process-args))))
                    :to-equal (file-name-as-directory dir))
            (expect (car (plist-get result :messages))
                    :to-equal (format "Created package scaffold at %s" dir)))
        (delete-directory (plist-get result :root) t))))

  (it "falls back to git config for the author and the email"
    (let* ((result (create-package-tests--scaffold "mypkg" :author nil :email nil))
           (dir (plist-get result :dir)))
      (unwind-protect
          (expect (create-package-tests--read dir "mypkg.el")
                  :to-match "^;; Author: Shell Name <shell@example\\.com>$")
        (delete-directory (plist-get result :root) t))))

  (it "clones into ~/GitHub/ when magit names no clone directory"
    (let* ((result (create-package-tests--scaffold "mypkg" :clone-dir nil)))
      (unwind-protect
          (expect (plist-get result :dir)
                  :to-equal (expand-file-name "GitHub/testuser/mypkg.el"
                                              (plist-get result :root)))
        (delete-directory (plist-get result :root) t))))

  (it "rejects invalid package names"
    (expect (create-package-tests--scaffold "Bad Name")
            :to-throw 'user-error))

  (it "rejects an uppercase letter even under case-fold-search"
    (let ((case-fold-search t))
      (expect (create-package-tests--scaffold "Mypkg") :to-throw 'user-error)))

  (it "strips a trailing .el from the name"
    (let* ((result (create-package-tests--scaffold "trimmed.el"))
           (dir (plist-get result :dir)))
      (unwind-protect
          (expect (file-exists-p (expand-file-name "trimmed.el" dir))
                  :to-be-truthy)
        (delete-directory (plist-get result :root) t)))))

(describe "create-emacs-package--download-license"
  (it "downloads the GPL text into PKG-DIR/LICENSE"
    (let ((dir (file-truename (make-temp-file "pkg-license" t)))
          fetched)
      (unwind-protect
          (cl-letf (((symbol-function 'url-copy-file)
                     (lambda (url file &rest _) (setq fetched (list url file)))))
            (create-emacs-package--download-license dir)
            (expect fetched :to-equal
                    (list "https://www.gnu.org/licenses/gpl-3.0.txt"
                          (expand-file-name "LICENSE" dir))))
        (delete-directory dir t))))

  (it "writes a stub and warns when the download fails"
    (let ((dir (file-truename (make-temp-file "pkg-license" t)))
          warned)
      (unwind-protect
          (cl-letf (((symbol-function 'url-copy-file)
                     (lambda (&rest _) (error "Offline")))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args) (setq warned (apply #'format fmt args)))))
            (create-emacs-package--download-license dir)
            (expect (create-package-tests--read dir "LICENSE")
                    :to-match "\\`GPL-3.0-or-later\n")
            (expect warned :to-equal "Warning: could not download license: Offline"))
        (delete-directory dir t)))))

(defconst create-package-tests--keys '("{{PKG}}" "{{AUTHOR}}" "{{YEAR}}"))

(defconst create-package-tests--value-gen
  (gen/fmap (lambda (cs) (apply #'string cs))
            (gen/list (gen/elements '(?a ?B ?Z ?\\ ?& ?1 ?\s)))))

(defconst create-package-tests--literal-gen
  (gen/fmap (lambda (cs) (apply #'string cs))
            (gen/list (gen/elements '(?x ?P ?K ?G ?\\ ?\s ?\n ?.)))))

(describe "create-emacs-package--substitute"
  (it "puts each value in place of its placeholder, verbatim"
    (tc/checking "substitute" (:num-tests 100 :max-size 20)
        [vals (gen/tuple create-package-tests--value-gen
                         create-package-tests--value-gen
                         create-package-tests--value-gen)
         parts (gen/list (gen/one-of (vector create-package-tests--literal-gen
                                             (gen/elements '(0 1 2)))))]
      (let ((template (mapconcat (lambda (p)
                                   (if (stringp p) p (nth p create-package-tests--keys)))
                                 parts ""))
            (expected (mapconcat (lambda (p) (if (stringp p) p (elt vals p))) parts ""))
            (case-fold-search t))
        (expect (create-emacs-package--substitute
                 template (cl-mapcar #'cons create-package-tests--keys vals))
                :to-equal expected))))

  (it "keeps the case of a value that replaces an all-caps placeholder"
    (let ((case-fold-search t))
      (expect (create-emacs-package--substitute "{{PKG}}" '(("{{PKG}}" . "mypkg")))
              :to-equal "mypkg")))

  (it "inserts a backslash in a value literally"
    (expect (create-emacs-package--substitute "{{PKG}}" '(("{{PKG}}" . "a\\b")))
            :to-equal "a\\b")))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
