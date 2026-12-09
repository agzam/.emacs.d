;;; tests/scripts/check-root-tests.el --- config-root tripwire specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

(load-module-file "scripts/check-root.el")

(defun check-root-tests--repo (&rest tracked)
  "Make a temp git repo whose committed files are TRACKED, and return its path."
  (let* ((dir (file-name-as-directory (make-temp-file "check-root" t)))
         (default-directory dir))
    (dolist (relpath tracked)
      (make-directory (file-name-directory (expand-file-name relpath dir)) t)
      (write-region "" nil (expand-file-name relpath dir) nil 'silent))
    (call-process "git" nil nil nil "init" "-q")
    (call-process "git" nil nil nil "add" "-A")
    dir))

(describe "check-root-strays"
  (it "sees nothing in a repo where every entry is tracked"
    (let ((dir (check-root-tests--repo "init.el" "modules/git/config.el")))
      (unwind-protect
          (expect (check-root-strays dir) :to-equal nil)
        (delete-directory dir t))))

  (it "flags an untracked directory that is not sanctioned"
    (let ((dir (check-root-tests--repo "init.el")))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "eln-cache" dir))
            (expect (check-root-strays dir) :to-equal '("eln-cache")))
        (delete-directory dir t))))

  (it "flags an untracked file at the root"
    (let ((dir (check-root-tests--repo "init.el")))
      (unwind-protect
          (progn
            (write-region "" nil (expand-file-name "recentf" dir) nil 'silent)
            (expect (check-root-strays dir) :to-equal '("recentf")))
        (delete-directory dir t))))

  (it "tolerates the sanctioned untracked entries"
    (let ((dir (check-root-tests--repo "init.el")))
      (unwind-protect
          (progn
            (make-directory (expand-file-name ".local" dir))
            (make-directory (expand-file-name ".clj-kondo" dir))
            (write-region "" nil (expand-file-name "custom.el" dir) nil 'silent)
            (expect (check-root-strays dir) :to-equal nil))
        (delete-directory dir t))))

  (it "reports strays sorted, and only the root level"
    (let ((dir (check-root-tests--repo "init.el" "modules/git/config.el")))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "transient" dir))
            (make-directory (expand-file-name "elpa" dir))
            ;; nested droppings are somebody else's problem: only the root counts
            (write-region "" nil (expand-file-name "modules/git/stray.el" dir) nil 'silent)
            (expect (check-root-strays dir) :to-equal '("elpa" "transient")))
        (delete-directory dir t))))

  (it "counts a tracked entry as allowed even before it is committed"
    (let ((dir (check-root-tests--repo "README.md")))
      (unwind-protect
          (expect (check-root-strays dir) :to-equal nil)
        (delete-directory dir t)))))

(defun check-root-tests--main (dir &optional arg)
  "Run `check-root-main' with ARG from `default-directory' DIR.
Return (EXIT-CODE . MESSAGES), messages in the order they were sent."
  (let ((default-directory dir) messages)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
              ((symbol-function 'kill-emacs)
               (lambda (code) (throw 'check-root-tests--exit code))))
      (let ((code (catch 'check-root-tests--exit (check-root-main arg) 'returned)))
        (cons code (nreverse messages))))))

(describe "check-root-main"
  (it "exits 0 with a clean message when nothing strays"
    (let ((dir (check-root-tests--repo "init.el")))
      (unwind-protect
          (expect (check-root-tests--main "/" dir)
                  :to-equal '(0 "check-root: clean"))
        (delete-directory dir t))))

  (it "scans `default-directory' when given no DIR"
    (let ((dir (check-root-tests--repo "init.el")))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "elpa" dir))
            (expect (car (check-root-tests--main dir)) :to-equal 1))
        (delete-directory dir t))))

  (it "lists every stray and exits 1"
    (let ((dir (check-root-tests--repo "init.el")))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "elpa" dir))
            (write-region "" nil (expand-file-name "recentf" dir) nil 'silent)
            (expect (check-root-tests--main "/" dir)
                    :to-equal
                    '(1 "Stray entries at the config root:" "  elpa" "  recentf"
                        "\nSomething ran Emacs without --init-directory pointing at a sandbox.")))
        (delete-directory dir t)))))
