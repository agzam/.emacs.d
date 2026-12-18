;;; tests/e2e/git-link-keys.el --- SPC g l l and SPC g l m in a real repo -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs.  The specs
;; stub git-link and magit; only a real repository with both loaded shows
;; which link each key copies.

(defun git-link-keys-e2e--git (&rest args)
  "Run git with ARGS in `default-directory'; return its trimmed output."
  (with-temp-buffer
    (unless (zerop (apply #'process-file "git" nil t nil args))
      (error "git %s: %s" (string-join args " ") (buffer-string)))
    (string-trim (buffer-string))))

(defun git-link-keys-e2e--copy (keys)
  "Press KEYS and return the link they copied.
The clipboard stays out of it: only the let-bound `kill-ring' sees the copy."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil))
    (execute-kbd-macro (kbd keys))
    (car kill-ring)))

(defun git-link-keys-e2e--result (label got want)
  "A harness result plist for LABEL comparing GOT with WANT."
  (list :label (format "git link keys: %s" label)
        :ok (equal got want) :got (format "%S" got) :want (format "%S" want)))

(defun git-link-keys-e2e ()
  "Check the links SPC g l l and SPC g l m copy on main and on another branch."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name "git-link-repo" e2e-work-dir)))
        (url "https://github.com/owner/repo/blob/%s/x.el#L1"))
    (make-directory default-directory t)
    (git-link-keys-e2e--git "init" "-q" "-b" "main")
    (git-link-keys-e2e--git "remote" "add" "origin" "git@github.com:owner/repo.git")
    (write-region "(ignore)\n" nil "x.el" nil 'silent)
    (git-link-keys-e2e--git "add" "x.el")
    ;; a global commit.gpgsign would prompt, and CI's git has no identity
    (git-link-keys-e2e--git "-c" "user.name=e2e" "-c" "user.email=e2e@example.com"
                            "-c" "commit.gpgsign=false"
                            "commit" "-q" "--no-verify" "-m" "x")
    (let ((sha (git-link-keys-e2e--git "rev-parse" "HEAD"))
          (buf (find-file-noselect "x.el")))
      (unwind-protect
          (with-current-buffer buf
            (switch-to-buffer buf)
            (delete-other-windows)
            (evil-normal-state)
            (goto-char (point-min))
            (list
             (git-link-keys-e2e--result "SPC g l l on main links the commit"
                                        (git-link-keys-e2e--copy "SPC g l l")
                                        (format url sha))
             (git-link-keys-e2e--result "SPC g l m on main links main"
                                        (git-link-keys-e2e--copy "SPC g l m")
                                        (format url "main"))
             (progn
               (git-link-keys-e2e--git "checkout" "-q" "-b" "feature")
               (git-link-keys-e2e--result "SPC g l l on a feature branch links the branch"
                                          (git-link-keys-e2e--copy "SPC g l l")
                                          (format url "feature")))))
        (kill-buffer buf)))))

(add-to-list 'e2e-scenarios #'git-link-keys-e2e)
