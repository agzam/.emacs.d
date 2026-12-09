;;; tests/git/worktrees-tests.el --- git/autoload/worktrees.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/git/autoload/worktrees.el")

;; --- merge detection ---------------------------------------------------------
;; magit isn't installed in the batch sandbox, so the git plumbing is stubbed.
;; These specs pin the classification the squash detection produces; they mirror
;; what was verified live against a real squash-merged bare+worktrees repo.
(describe "magit-worktree--merge-status"
  (it "reports ancestor when the branch is reachable from target"
    (cl-letf (((symbol-function 'magit-rev-ancestor-p) (lambda (&rest _) t)))
      (expect (magit-worktree--merge-status "b" "origin/main") :to-be 'ancestor)))

  (it "reports squashed when git cherry finds an equivalent patch"
    (cl-letf (((symbol-function 'magit-rev-ancestor-p) (lambda (&rest _) nil))
              ((symbol-function 'magit-git-string)
               (lambda (cmd &rest _)
                 (pcase cmd ("merge-base" "base") ("commit-tree" "synth"))))
              ((symbol-function 'magit-rev-parse) (lambda (&rest _) "tree"))
              ((symbol-function 'magit-git-lines) (lambda (&rest _) '("- abc123"))))
      (expect (magit-worktree--merge-status "b" "origin/main") :to-be 'squashed)))

  (it "returns nil when the branch has a commit not in target"
    ;; a `+' line is a branch commit with no equivalent in target
    (cl-letf (((symbol-function 'magit-rev-ancestor-p) (lambda (&rest _) nil))
              ((symbol-function 'magit-git-string)
               (lambda (cmd &rest _)
                 (pcase cmd ("merge-base" "base") ("commit-tree" "synth"))))
              ((symbol-function 'magit-rev-parse) (lambda (&rest _) "tree"))
              ((symbol-function 'magit-git-lines) (lambda (&rest _) '("+ abc123"))))
      (expect (magit-worktree--merge-status "b" "origin/main") :to-be nil)))

  (it "returns nil when histories share no merge-base"
    (cl-letf (((symbol-function 'magit-rev-ancestor-p) (lambda (&rest _) nil))
              ((symbol-function 'magit-git-string) (lambda (&rest _) nil))
              ((symbol-function 'magit-rev-parse) (lambda (&rest _) "tree"))
              ((symbol-function 'magit-git-lines) (lambda (&rest _) nil)))
      (expect (magit-worktree--merge-status "b" "origin/main") :to-be nil))))

;; --- orchestration -----------------------------------------------------------
;; The command's selection/deletion loop, with `magit-worktree--merge-status'
;; stubbed per branch so each spec drives a specific mix of merge states.
(defvar worktrees-tests--git-calls nil)
(defvar worktrees-tests--worktrees nil)
(defvar worktrees-tests--status nil
  "Alist of branch name -> merge status returned by the stubbed detector.")
(defvar worktrees-tests--dirty nil
  "List of worktree paths that should report uncommitted changes.")

(defmacro worktrees-tests--run (&rest body)
  "Run BODY with all magit worktree dependencies stubbed."
  `(let ((worktrees-tests--git-calls nil)
         (real-file-directory-p (symbol-function 'file-directory-p)))
     (cl-letf (((symbol-function 'magit-toplevel)
                (lambda (&rest _) "/repo/main/"))
               ((symbol-function 'magit-main-branch) (lambda () "main"))
               ((symbol-function 'magit-get-upstream-branch)
                (lambda (&rest _) "origin/main"))
               ((symbol-function 'magit-list-worktrees)
                (lambda () worktrees-tests--worktrees))
               ((symbol-function 'magit-worktree--merge-status)
                (lambda (branch &optional _target)
                  (cdr (assoc branch worktrees-tests--status))))
               ((symbol-function 'magit-anything-modified-p)
                (lambda (&rest _)
                  (and (member (directory-file-name default-directory)
                               (mapcar #'directory-file-name
                                       worktrees-tests--dirty))
                       t)))
               ((symbol-function 'magit-untracked-files) (lambda (&rest _) nil))
               ((symbol-function 'magit-refresh) (lambda (&rest _) nil))
               ;; fake worktree paths don't exist on disk
               ((symbol-function 'file-directory-p)
                (lambda (p) (or (string-prefix-p "/repo/" p)
                                (funcall real-file-directory-p p))))
               ((symbol-function 'magit-call-git)
                (lambda (&rest args)
                  (push args worktrees-tests--git-calls)
                  0)))
       ,@body
       (nreverse worktrees-tests--git-calls))))

(describe "magit-worktree-delete-merged"
  (before-each
    ;; PATH COMMIT BRANCH BARE DETACHED LOCKED PRUNABLE
    (setq worktrees-tests--worktrees
          '(("/repo/.git/"     "c0" nil           t   nil nil nil)
            ("/repo/main/"     "c1" "main"        nil nil nil nil)
            ("/repo/anc/"      "c2" "anc"         nil nil nil nil)
            ("/repo/squash/"   "c3" "squash"      nil nil nil nil)
            ("/repo/open/"     "c4" "open"        nil nil nil nil)
            ("/repo/dirty/"    "c5" "dirty"       nil nil nil nil)
            ("/repo/bare/"     "c6" nil           t   nil nil nil)
            ("/repo/detached/" "c7" nil           nil t   nil nil)
            ("/repo/locked/"   "c8" "locked-br"   nil nil t   nil))
          worktrees-tests--status '(("anc" . ancestor)
                                    ("squash" . squashed)
                                    ("dirty" . squashed)
                                    ("locked-br" . squashed))
          worktrees-tests--dirty '("/repo/dirty/")))

  (it "removes merged clean worktrees, deleting squashed branches with -D"
    (let ((calls (worktrees-tests--run
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                    (magit-worktree-delete-merged)))))
      (expect calls :to-equal
              '(("worktree" "remove" "/repo/anc/")
                ("branch" "-d" "anc")
                ("worktree" "remove" "/repo/squash/")
                ("branch" "-D" "squash")))))

  (it "marks squashed branches in the confirmation prompt"
    (let (prompt)
      (worktrees-tests--run
       (cl-letf (((symbol-function 'yes-or-no-p)
                  (lambda (p) (setq prompt p) nil)))
         (magit-worktree-delete-merged)))
      (expect prompt :to-match "/repo/squash/  (squash, squashed)")
      (expect prompt :to-match "/repo/anc/  (anc)")
      (expect prompt :not :to-match "/repo/open/")
      (expect prompt :not :to-match "/repo/dirty/")))

  (it "does nothing when the confirmation is declined"
    (let ((calls (worktrees-tests--run
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                    (magit-worktree-delete-merged)))))
      (expect calls :to-equal nil)))

  (it "issues no git calls when nothing is merged"
    (setq worktrees-tests--status nil)
    (let (asked
          (calls (worktrees-tests--run
                  (cl-letf (((symbol-function 'yes-or-no-p)
                             (lambda (&rest _) (setq asked t) t)))
                    (magit-worktree-delete-merged)))))
      (expect calls :to-equal nil)
      (expect asked :to-be nil)))

  (it "keeps the branch when git refuses to delete it"
    (let ((calls (worktrees-tests--run
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                            ((symbol-function 'magit-call-git)
                             (lambda (&rest args)
                               (push args worktrees-tests--git-calls)
                               ;; worktree removes ok, branch deletes fail
                               (if (equal (car args) "branch") 1 0))))
                    (magit-worktree-delete-merged)))))
      (expect calls :to-equal
              '(("worktree" "remove" "/repo/anc/")
                ("branch" "-d" "anc")
                ("worktree" "remove" "/repo/squash/")
                ("branch" "-D" "squash")))))

  (it "errors when run outside a repository"
    (cl-letf (((symbol-function 'magit-toplevel) (lambda (&rest _) nil)))
      (expect (magit-worktree-delete-merged) :to-throw 'user-error))))

;; --- merge detection against real git ----------------------------------------
;; The magit plumbing is replaced by thin `git' wrappers over a temp repo, so
;; the exact arguments the detector passes reach git.  No command deletes.

(defvar worktrees-tests--repo nil)

(defun worktrees-tests--git (&rest args)
  "Run git ARGS in `worktrees-tests--repo'; return (EXIT . OUTPUT)."
  (let ((default-directory worktrees-tests--repo))
    (with-temp-buffer
      (cons (apply #'process-file "git" nil '(t nil) nil args)
            (buffer-string)))))

(defun worktrees-tests--git-string (&rest args)
  "First output line of git ARGS, or nil on failure or no output."
  (pcase-let ((`(,exit . ,out) (apply #'worktrees-tests--git args)))
    (and (zerop exit) (car (split-string out "\n" t)))))

(defmacro worktrees-tests--with-git (&rest body)
  "Run BODY with magit's git helpers backed by real git."
  `(cl-letf (((symbol-function 'magit-rev-ancestor-p)
              (lambda (a b)
                (zerop (car (worktrees-tests--git "merge-base" "--is-ancestor" a b)))))
             ((symbol-function 'magit-git-string) #'worktrees-tests--git-string)
             ((symbol-function 'magit-rev-parse)
              (lambda (&rest args)
                (apply #'worktrees-tests--git-string "rev-parse" args)))
             ((symbol-function 'magit-git-lines)
              (lambda (&rest args)
                (split-string (cdr (apply #'worktrees-tests--git args)) "\n" t))))
     ,@body))

(describe "magit-worktree--merge-status on a real repository"
  (before-all
    (setq worktrees-tests--repo
          (file-name-as-directory (file-truename (make-temp-file "wt-merge" t))))
    (dolist (args '(("init" "-q" "-b" "main")
                    ("commit" "-q" "--allow-empty" "-m" "base")
                    ("checkout" "-q" "-b" "feat")))
      (apply #'worktrees-tests--git args))
    (dolist (n '("1" "2"))
      (write-region n nil (expand-file-name (concat "f" n) worktrees-tests--repo))
      (worktrees-tests--git "add" ".")
      (worktrees-tests--git "commit" "-q" "-m" n))
    (dolist (args '(("checkout" "-q" "main")
                    ("merge" "-q" "--squash" "feat")
                    ("commit" "-q" "-m" "squash feat")
                    ("checkout" "-q" "-b" "open")))
      (apply #'worktrees-tests--git args))
    (write-region "open" nil (expand-file-name "f3" worktrees-tests--repo))
    (worktrees-tests--git "add" ".")
    (worktrees-tests--git "commit" "-q" "-m" "open")
    (worktrees-tests--git "checkout" "-q" "main"))

  (after-all
    (when (and worktrees-tests--repo
               (string-prefix-p (file-truename temporary-file-directory)
                                worktrees-tests--repo))
      (delete-directory worktrees-tests--repo t))
    (setq worktrees-tests--repo nil))

  (it "reports a squash-merged branch as squashed"
    (worktrees-tests--with-git
     (expect (magit-worktree--merge-status "feat" "main") :to-be 'squashed)))

  (it "reports a branch with unmerged work as nil"
    (worktrees-tests--with-git
     (expect (magit-worktree--merge-status "open" "main") :to-be nil)))

  (it "reports a branch contained in the target as ancestor"
    (worktrees-tests--with-git
     (expect (magit-worktree--merge-status "main~1" "main") :to-be 'ancestor))))

;; --- progress log and summary ------------------------------------------------
;; Real temp directories stand in for worktrees, so `file-directory-p' and
;; `file-equal-p' run unstubbed; git itself stays stubbed.

(defvar worktrees-tests--root nil)

(defun worktrees-tests--guard-delete (orig path &rest args)
  "Call ORIG on PATH only inside `worktrees-tests--root', else signal."
  (unless (and worktrees-tests--root
               (string-prefix-p worktrees-tests--root
                                (file-name-as-directory (file-truename path)))
               (not (equal (file-name-as-directory (file-truename path))
                           worktrees-tests--root)))
    (error "Test deletion outside the temp root: %s" path))
  (apply orig path args))

(defun worktrees-tests--wt (name)
  "Path of fake worktree NAME under the temp root."
  (file-name-as-directory (expand-file-name name worktrees-tests--root)))

(defun worktrees-tests--log (worktrees &rest opts)
  "Run the command over WORKTREES; return its messages, oldest first.
OPTS: :status alist, :dirty names, :upstream, :answer, :git-fail names."
  (let ((msgs nil)
        (refreshed nil)
        (targets nil)
        (real-delete-directory (symbol-function 'delete-directory))
        (real-delete-file (symbol-function 'delete-file)))
    (cl-letf (((symbol-function 'delete-directory)
               (lambda (p &rest a)
                 (apply #'worktrees-tests--guard-delete real-delete-directory p a)))
              ((symbol-function 'delete-file)
               (lambda (p &rest a)
                 (apply #'worktrees-tests--guard-delete real-delete-file p a)))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) msgs)))
              ((symbol-function 'redisplay) #'ignore)
              ((symbol-function 'magit-toplevel)
               (lambda (&rest _) (worktrees-tests--wt "cur")))
              ((symbol-function 'magit-main-branch) (lambda () "main"))
              ((symbol-function 'magit-get-upstream-branch)
               (lambda (&rest _) (plist-get opts :upstream)))
              ((symbol-function 'magit-list-worktrees) (lambda () worktrees))
              ((symbol-function 'magit-worktree--merge-status)
               (lambda (branch target)
                 (push target targets)
                 (cdr (assoc branch (plist-get opts :status)))))
              ((symbol-function 'magit-anything-modified-p)
               (lambda (&rest _)
                 (member (file-name-nondirectory
                          (directory-file-name default-directory))
                         (plist-get opts :dirty))))
              ((symbol-function 'magit-untracked-files) (lambda (&rest _) nil))
              ((symbol-function 'magit-refresh) (lambda () (setq refreshed t)))
              ((symbol-function 'yes-or-no-p)
               (lambda (prompt) (push prompt msgs) (plist-get opts :answer)))
              ((symbol-function 'magit-call-git)
               (lambda (&rest args)
                 (if (member (car (last args)) (plist-get opts :git-fail)) 1 0))))
      (magit-worktree-delete-merged))
    (list :messages (nreverse msgs) :refreshed refreshed
          :targets (delete-dups targets))))

(describe "magit-worktree-delete-merged progress"
  (before-each
    (setq worktrees-tests--root
          (file-name-as-directory (file-truename (make-temp-file "wt-root" t))))
    (dolist (d '(".git" "main" "anc" "squash" "squash2" "anc2" "open" "dirty"
                 "dirtyanc" "bare" "detached" "locked" "nobranch" "cur"))
      (make-directory (worktrees-tests--wt d))))

  (after-each
    (when (and worktrees-tests--root
               (string-prefix-p (file-truename temporary-file-directory)
                                worktrees-tests--root))
      (delete-directory worktrees-tests--root t))
    (setq worktrees-tests--root nil))

  (it "logs every skip reason, merge verdict, removal and the summary"
    (let* ((w #'worktrees-tests--wt)
           (wts `((,(funcall w ".git") "c0" nil t nil nil nil)
                  (,(funcall w "main") "c" "main" nil nil nil nil)
                  (,(funcall w "anc") "c" "anc" nil nil nil nil)
                  (,(funcall w "squash") "c" "squash" nil nil nil nil)
                  (,(funcall w "anc2") "c" "anc2" nil nil nil nil)
                  (,(funcall w "squash2") "c" "squash2" nil nil nil nil)
                  (,(funcall w "open") "c" "open" nil nil nil nil)
                  (,(funcall w "dirty") "c" "dirty" nil nil nil nil)
                  (,(funcall w "dirtyanc") "c" "dirtyanc" nil nil nil nil)
                  (,(funcall w "bare") "c" "bare-br" t nil nil nil)
                  (,(funcall w "detached") "c" nil nil t nil nil)
                  (,(funcall w "locked") "c" "locked-br" nil nil t nil)
                  (,(funcall w "nobranch") "c" nil nil nil nil nil)
                  (,(funcall w "gone") "c" "gone" nil nil nil nil)
                  (,(funcall w "cur") "c" "cur" nil nil nil nil)))
           (log (worktrees-tests--log
                 wts
                 :upstream "origin/main" :answer t
                 :status '(("anc" . ancestor) ("squash" . squashed)
                           ("anc2" . ancestor) ("squash2" . squashed)
                           ("dirty" . squashed) ("dirtyanc" . ancestor))
                 :dirty '("dirty" "dirtyanc")
                 :git-fail (list "squash" "anc2" (funcall w "squash2"))))
           (p (lambda (n) (abbreviate-file-name (funcall w n)))))
      (expect (plist-get log :targets) :to-equal '("origin/main"))
      (expect (plist-get log :refreshed) :to-be t)
      (expect
       (plist-get log :messages) :to-equal
       (list
        "worktree-delete-merged: examining 14 worktree(s) against origin/main"
        "worktree-delete-merged: [1/14] main - skipped (main branch)"
        "worktree-delete-merged: [2/14] anc - checking merge status..."
        "worktree-delete-merged: [2/14] anc - merged, will delete"
        "worktree-delete-merged: [3/14] squash - checking merge status..."
        "worktree-delete-merged: [3/14] squash - squash-merged, will delete"
        "worktree-delete-merged: [4/14] anc2 - checking merge status..."
        "worktree-delete-merged: [4/14] anc2 - merged, will delete"
        "worktree-delete-merged: [5/14] squash2 - checking merge status..."
        "worktree-delete-merged: [5/14] squash2 - squash-merged, will delete"
        "worktree-delete-merged: [6/14] open - checking merge status..."
        "worktree-delete-merged: [6/14] open - not merged, keeping"
        "worktree-delete-merged: [7/14] dirty - checking merge status..."
        "worktree-delete-merged: [7/14] dirty - squash-merged but dirty, skipping"
        "worktree-delete-merged: [8/14] dirtyanc - checking merge status..."
        "worktree-delete-merged: [8/14] dirtyanc - merged but dirty, skipping"
        "worktree-delete-merged: [9/14] bare-br - skipped (bare)"
        "worktree-delete-merged: [10/14] detached - skipped (detached)"
        "worktree-delete-merged: [11/14] locked-br - skipped (locked)"
        "worktree-delete-merged: [12/14] nobranch - skipped (no branch)"
        "worktree-delete-merged: [13/14] gone - skipped (missing)"
        "worktree-delete-merged: [14/14] cur - skipped (current worktree)"
        (format "Delete 4 merged worktree(s) and their branches?\n%s\n"
                (format "  %s  (anc)\n  %s  (squash, squashed)\n  %s  (anc2)\n  %s  (squash2, squashed)"
                        (funcall p "anc") (funcall p "squash")
                        (funcall p "anc2") (funcall p "squash2")))
        "worktree-delete-merged: removing worktree anc..."
        "worktree-delete-merged: removed anc, deleted branch"
        "worktree-delete-merged: removing worktree squash..."
        "worktree-delete-merged: removed squash, branch kept"
        "worktree-delete-merged: removing worktree anc2..."
        "worktree-delete-merged: removed anc2, branch kept"
        "worktree-delete-merged: removing worktree squash2..."
        "worktree-delete-merged: could not remove squash2"
        "worktree-delete-merged: removed 3 worktree(s); branch kept: squash, anc2; skipped 3"))))

  (it "weighs against the local main branch when it has no upstream"
    (let ((log (worktrees-tests--log
                `((,(worktrees-tests--wt ".git") "c0" nil t nil nil nil)
                  (,(worktrees-tests--wt "anc") "c" "anc" nil nil nil nil))
                :answer t :status '(("anc" . ancestor)))))
      (expect (plist-get log :targets) :to-equal '("main"))
      (expect (plist-get log :messages) :to-equal
              (list
               "worktree-delete-merged: examining 1 worktree(s) against main"
               "worktree-delete-merged: [1/1] anc - checking merge status..."
               "worktree-delete-merged: [1/1] anc - merged, will delete"
               (format "Delete 1 merged worktree(s) and their branches?\n  %s  (anc)\n"
                       (abbreviate-file-name (worktrees-tests--wt "anc")))
               "worktree-delete-merged: removing worktree anc..."
               "worktree-delete-merged: removed anc, deleted branch"
               "worktree-delete-merged: removed 1 worktree(s)"))))

  (it "reports dirty merged worktrees when none can be deleted"
    (let ((log (worktrees-tests--log
                `((,(worktrees-tests--wt ".git") "c0" nil t nil nil nil)
                  (,(worktrees-tests--wt "dirty") "c" "dirty" nil nil nil nil))
                :status '(("dirty" . squashed)) :dirty '("dirty"))))
      (expect (car (last (plist-get log :messages))) :to-equal
              "worktree-delete-merged: no merged worktrees to delete (1 dirty merged worktree(s) skipped)")))

  (it "reports plainly when nothing is merged"
    (let ((log (worktrees-tests--log
                `((,(worktrees-tests--wt ".git") "c0" nil t nil nil nil)
                  (,(worktrees-tests--wt "open") "c" "open" nil nil nil nil)))))
      (expect (car (last (plist-get log :messages))) :to-equal
              "worktree-delete-merged: no merged worktrees to delete")
      (expect (plist-get log :refreshed) :to-be nil))))
