;;; tests/scripts/elpaca-local-tests.el --- changed-local rebuild specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)

(load-module-file "scripts/elpaca-local.el")

;; Elpaca is absent from the buttercup sandbox: give the struct accessor the
;; glue reaches for an inert stub the specs override via `cl-letf', and mark
;; the sources-dir var special so the specs can dynamically bind it.
(unless (fboundp 'elpaca<-source-dir) (defun elpaca<-source-dir (_e) nil))
(unless (fboundp 'elpaca<-id) (defun elpaca<-id (_e) nil))
(unless (fboundp 'elpaca-rebuild) (defun elpaca-rebuild (_id &optional _interactive) nil))
(unless (fboundp 'elpaca-process-queues) (defun elpaca-process-queues (&optional _filter) nil))
(unless (fboundp 'elpaca-get) (defun elpaca-get (_id) nil))
(unless (fboundp 'elpaca-merge) (defun elpaca-merge (_id &optional _fetch _interactive) nil))
(unless (fboundp 'elpaca-update) (defun elpaca-update (_id &optional _interactive) nil))
(unless (fboundp 'elpaca-update-all) (defun elpaca-update-all (&optional _interactive) nil))
(unless (fboundp 'elpaca-pinned-p) (defun elpaca-pinned-p (_e) nil))
(unless (fboundp 'elpaca-fetch) (defun elpaca-fetch (_id &optional _interactive) nil))
(unless (fboundp 'elpaca<-build-dir) (defun elpaca<-build-dir (_e) nil))
(unless (fboundp 'elpaca--files) (defun elpaca--files (_e &optional _files _nocons) nil))
;; `elpaca--queued' gets no such stub: the report suite asserts elpaca is
;; absent from this sandbox, so it may only exist inside a spec that needs it.
(defmacro elpaca-local-tests--with-queue (queue &rest body)
  "Run BODY with `elpaca--queued' answering QUEUE, leaving it unbound after."
  (declare (indent 1))
  `(let ((bound (fboundp 'elpaca--queued)))
     (unwind-protect
         (cl-letf (((symbol-function 'elpaca--queued) (lambda () ,queue)))
           ,@body)
       (unless bound (fmakunbound 'elpaca--queued)))))
(defvar elpaca-sources-directory)

(defun elpaca-local-tests--git-repo (dir branch)
  "Initialize a git repo in DIR holding one empty commit on BRANCH."
  (let ((default-directory (file-name-as-directory dir)))
    (call-process "git" nil nil nil "init" "-q" "-b" branch ".")
    (call-process "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@example"
                  "commit" "-q" "--allow-empty" "-m" "seed")))

(defun elpaca-local-tests--touch (path secs)
  "Create PATH (making parent dirs) and set its mtime to SECS epoch seconds."
  (make-directory (file-name-directory path) t)
  (write-region "" nil path nil 'silent)
  (set-file-times path (time-convert secs 'list)))

(describe "elpaca-local--autoloads-mtime"
  (it "returns nil for a directory with no autoloads file"
    (let ((dir (make-temp-file "elpaca-local" t)))
      (unwind-protect
          (expect (elpaca-local--autoloads-mtime dir) :to-be nil)
        (delete-directory dir t))))
  (it "returns the mtime of PKG-autoloads.el"
    (let ((dir (make-temp-file "elpaca-local" t)))
      (unwind-protect
          (progn
            (elpaca-local-tests--touch (expand-file-name "pkg-autoloads.el" dir) 2000)
            (expect (time-convert (elpaca-local--autoloads-mtime dir) 'integer)
                    :to-equal 2000))
        (delete-directory dir t)))))

(describe "elpaca-local--generated-p"
  (it "flags elpaca's regenerated autoloads and pkg files"
    (expect (elpaca-local--generated-p "/x/foo-autoloads.el") :to-be-truthy)
    (expect (elpaca-local--generated-p "/x/foo-pkg.el") :to-be-truthy))
  (it "leaves real sources alone, including -md/-core suffixes"
    (expect (elpaca-local--generated-p "/x/foo.el") :to-be nil)
    (expect (elpaca-local--generated-p "/x/foo-md.el") :to-be nil)
    (expect (elpaca-local--generated-p "/x/foo-core.el") :to-be nil)))

(describe "elpaca-local--dirty-p"
  (let (root src build)
    (before-each
      (setq root (make-temp-file "elpaca-local" t)
            src (expand-file-name "src/" root)
            build (expand-file-name "build/" root))
      (make-directory src)
      (make-directory build)
      ;; the build's autoloads is the "last built at t=2000" marker
      (elpaca-local-tests--touch (expand-file-name "pkg-autoloads.el" build) 2000))
    (after-each (delete-directory root t))

    (it "is nil when every linked source predates the build"
      (let ((s (expand-file-name "a.el" src))
            (tgt (expand-file-name "a.el" build)))
        (elpaca-local-tests--touch s 1000)
        (elpaca-local-tests--touch tgt 2000)
        (expect (elpaca-local--dirty-p (list (cons s tgt)) build) :to-be nil)))

    (it "is non-nil when a linked source is newer than the build"
      (let ((s (expand-file-name "a.el" src))
            (tgt (expand-file-name "a.el" build)))
        (elpaca-local-tests--touch s 3000)
        (elpaca-local-tests--touch tgt 2000)
        (expect (elpaca-local--dirty-p (list (cons s tgt)) build) :to-be-truthy)))

    (it "ignores a regenerated autoloads artifact newer than the build"
      ;; Elpaca rewrites PKG-autoloads.el back into a build-in-place source
      ;; tree every build, so it always postdates the marker; comparing it
      ;; would flag an otherwise-clean package dirty forever (the prisma bug).
      (let ((s (expand-file-name "a.el" src))
            (tgt (expand-file-name "a.el" build))
            (al-src (expand-file-name "pkg-autoloads.el" src))
            (al-tgt (expand-file-name "pkg-autoloads.el" build)))
        (elpaca-local-tests--touch s 1000)
        (elpaca-local-tests--touch tgt 2000)
        (elpaca-local-tests--touch al-src 3000) ; newer than the t=2000 build
        (elpaca-local-tests--touch al-tgt 2000)
        (expect (elpaca-local--dirty-p
                 (list (cons s tgt) (cons al-src al-tgt)) build)
                :to-be nil)))

    (it "is non-nil for a new source file never linked into the build"
      (let ((s (expand-file-name "new.el" src))
            (tgt (expand-file-name "new.el" build)))
        (elpaca-local-tests--touch s 1000)     ; old mtime still counts as new
        (expect (file-exists-p tgt) :to-be nil)
        (expect (elpaca-local--dirty-p (list (cons s tgt)) build) :to-be-truthy)))

    (it "is non-nil when one source of several is newer than the build"
      (let ((old (expand-file-name "a.el" src))
            (new (expand-file-name "b.el" src)))
        (elpaca-local-tests--touch old 1000)
        (elpaca-local-tests--touch new 3000)
        (elpaca-local-tests--touch (expand-file-name "a.el" build) 2000)
        (elpaca-local-tests--touch (expand-file-name "b.el" build) 2000)
        (expect (elpaca-local--dirty-p
                 (list (cons old (expand-file-name "a.el" build))
                       (cons new (expand-file-name "b.el" build)))
                 build)
                :to-be-truthy)))

    (it "treats a build missing its autoloads as dirty"
      (let ((s (expand-file-name "a.el" src))
            (tgt (expand-file-name "a.el" build))
            (fresh (expand-file-name "empty/" root)))
        (make-directory fresh)
        (elpaca-local-tests--touch s 1000)
        (elpaca-local-tests--touch tgt 1000)
        (expect (elpaca-local--dirty-p (list (cons s tgt)) fresh) :to-be-truthy)))))

(describe "elpaca-local-package-p"
  (it "is nil for a source under the elpaca sources (clone) directory"
    (let* ((sources (file-name-as-directory (make-temp-file "sources" t)))
           (elpaca-sources-directory sources))
      (cl-letf (((symbol-function 'elpaca<-source-dir)
                 (lambda (_e) (expand-file-name "gptel/" sources))))
        (expect (elpaca-local-package-p 'fake) :to-be nil))))
  (it "is non-nil for a source outside the sources directory (build-in-place)"
    (let* ((sources (file-name-as-directory (make-temp-file "sources" t)))
           (elpaca-sources-directory sources)
           (local (make-temp-file "local-checkout" t)))
      (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) local)))
        (expect (elpaca-local-package-p 'fake) :to-be-truthy)))))

(describe "elpaca-local--branch"
  (it "names the checked-out branch"
    (let ((dir (make-temp-file "branch-test" t)))
      (unwind-protect
          (progn (elpaca-local-tests--git-repo dir "test-branch")
                 (expect (elpaca-local--branch dir) :to-equal "test-branch"))
        (delete-directory dir t))))

  (it "names a detached HEAD by its short sha"
    (let ((dir (make-temp-file "branch-test" t)))
      (unwind-protect
          (let ((default-directory (file-name-as-directory dir)))
            (elpaca-local-tests--git-repo dir "test-branch")
            (call-process "git" nil nil nil "checkout" "-q" "--detach")
            (expect (elpaca-local--branch dir)
                    :to-equal (car (process-lines "git" "rev-parse" "--short" "HEAD"))))
        (delete-directory dir t))))

  (it "is nil where there is no git worktree"
    (let ((dir (make-temp-file "no-git" t)))
      (unwind-protect
          (expect (elpaca-local--branch dir) :to-be nil)
        (delete-directory dir t)))))

(describe "elpaca-local--skip-lines"
  (it "pads the names to the widest of the set"
    (cl-letf (((symbol-function 'elpaca-local--branch) (lambda (_d) "main")))
      (expect (elpaca-local--skip-lines
               '((gptel-anthropic-oauth . "/x/modules/ai/gptel-anthropic-oauth/")
                 (occult . "/x/occult.el/")))
              :to-equal
              (list "gptel-anthropic-oauth - /x/modules/ai/gptel-anthropic-oauth"
                    (concat "occult" (make-string 16 ?\s) "- /x/occult.el")))))

  (it "lines the branches up behind the widest branch-carrying path"
    (cl-letf (((symbol-function 'elpaca-local--branch)
               (lambda (dir) (if (string-match-p "hammerspoon" dir) "fix/ready" "topic"))))
      (expect (elpaca-local--skip-lines
               '((spacehammer . "/x/.hammerspoon/") (pdf-text . "/x/GitHub/pdf-text/")))
              :to-equal
              '("spacehammer - /x/.hammerspoon    -- fix/ready"
                "pdf-text    - /x/GitHub/pdf-text -- topic"))))

  (it "keeps main, master and a source without git free of a branch column"
    (cl-letf (((symbol-function 'elpaca-local--branch)
               (lambda (dir) (cond ((string-match-p "prisma" dir) "main")
                                   ((string-match-p "reddigg" dir) "master")))))
      (expect (elpaca-local--skip-lines
               '((prisma . "/x/prisma.el/") (reddigg . "/x/emacs-reddigg/")
                 (gptel-tools . "/x/modules/ai/gptel-tools/")))
              :to-equal
              '("prisma      - /x/prisma.el"
                "reddigg     - /x/emacs-reddigg"
                "gptel-tools - /x/modules/ai/gptel-tools"))))

  (it "has nothing to say about an empty set"
    (expect (elpaca-local--skip-lines nil) :to-be nil))

  (it "pads nothing when every name is empty"
    (cl-letf (((symbol-function 'elpaca-local--branch) (lambda (_d) nil)))
      (expect (elpaca-local--skip-lines (list (cons (intern "") "/x/a/")))
              :to-equal '(" - /x/a"))))

  (it "aligns the dash after the widest name and the branch after the widest branch path"
    (tc/checking "skip-line columns" (:num-tests 100 :max-size 10)
        [cells (gen/list (gen/tuple gen/string-alphanumeric gen/string-alphanumeric
                                    (gen/elements '(nil "main" "master" "topic" "fix/x"))))]
      (let* ((packages (seq-map-indexed
                        (lambda (cell i)
                          (list (intern (aref cell 0)) (format "/x/%d%s/" i (aref cell 1))
                                (aref cell 2)))
                        cells))
             (lines (cl-letf (((symbol-function 'elpaca-local--branch)
                               (lambda (dir) (nth 2 (seq-find (lambda (p) (equal (nth 1 p) dir))
                                                              packages)))))
                      (elpaca-local--skip-lines
                       (mapcar (lambda (p) (cons (car p) (nth 1 p))) packages))))
             (id-width (apply #'max 0 (mapcar (lambda (p) (length (symbol-name (car p)))) packages)))
             (shown (lambda (p) (not (member (nth 2 p) '(nil "main" "master")))))
             (path-end (+ id-width 3 (apply #'max 0 (mapcar (lambda (p)
                                                              (if (funcall shown p)
                                                                  (1- (length (nth 1 p)))
                                                                0))
                                                            packages)))))
        (expect (length lines) :to-equal (length packages))
        (cl-loop for line in lines for p in packages
                 for path = (directory-file-name (nth 1 p))
                 do (expect (string-trim-right (substring line 0 id-width))
                            :to-equal (symbol-name (car p)))
                 do (expect (substring line id-width (+ id-width 3)) :to-equal " - ")
                 do (expect (string-prefix-p path (substring line (+ id-width 3))) :to-be t)
                 do (if (funcall shown p)
                        (expect (substring line path-end) :to-equal (concat " -- " (nth 2 p)))
                      (expect (substring line (+ id-width 3)) :to-equal path)))))))

(describe "elpaca-local--skip-merge-a"
  (it "leaves a build-in-place source alone"
    (let (merged)
      (cl-letf (((symbol-function 'elpaca-get) (lambda (id) id))
                ((symbol-function 'elpaca-local-package-p) (lambda (_e) t)))
        (expect (elpaca-local--skip-merge-a
                 (lambda (&rest args) (push args merged)) 'pdf-text 'fetch nil)
                :to-be nil))
      (expect merged :to-be nil)))

  (it "passes a package elpaca clones straight through, arguments intact"
    (let (merged)
      (cl-letf (((symbol-function 'elpaca-get) (lambda (id) id))
                ((symbol-function 'elpaca-local-package-p) (lambda (_e) nil)))
        (elpaca-local--skip-merge-a
         (lambda (&rest args) (push args merged)) 'gptel 'fetch t))
      (expect merged :to-equal '((gptel fetch t)))))

  (it "merges an id elpaca does not know, leaving the error to elpaca"
    (let (merged)
      (cl-letf (((symbol-function 'elpaca-get) (lambda (_id) nil)))
        (elpaca-local--skip-merge-a
         (lambda (&rest args) (push args merged)) 'unknown))
      (expect merged :to-equal '((unknown nil nil)))))

  ;; the merge would run git log ..@{u} on the detached HEAD the pin left
  ;; and fail with "HEAD does not point to a branch"
  (it "sends a pinned package to elpaca-fetch, which only notes the pin"
    (let (merged fetched)
      (cl-letf (((symbol-function 'elpaca-get) (lambda (id) id))
                ((symbol-function 'elpaca-local-package-p) (lambda (_e) nil))
                ((symbol-function 'elpaca-pinned-p)
                 (lambda (e) (list e :ref "e6c3d53")))
                ((symbol-function 'elpaca-fetch)
                 (lambda (&rest args) (push args fetched))))
        (elpaca-local--skip-merge-a
         (lambda (&rest args) (push args merged)) 'org-pomodoro 'fetch t))
      (expect merged :to-be nil)
      (expect fetched :to-equal '((org-pomodoro t))))))

(describe "elpaca-local-update-remotes"
  ;; The advice rides elpaca's own merge-all loop rather than reimplementing
  ;; it, so it must be gone again the moment the loop returns.
  (it "advises the merge for the run and removes it afterwards"
    (let (advised-during)
      (elpaca-local-tests--with-queue nil
        (cl-letf (((symbol-function 'elpaca-update-all)
                   (lambda (&optional _i)
                     (setq advised-during
                           (advice-member-p #'elpaca-local--skip-merge-a 'elpaca-merge)))))
          (elpaca-local-update-remotes)))
      (expect advised-during :to-be-truthy)
      (expect (advice-member-p #'elpaca-local--skip-merge-a 'elpaca-merge) :to-be nil)))

  (it "removes the advice even when the update signals"
    (elpaca-local-tests--with-queue nil
      (cl-letf (((symbol-function 'elpaca-update-all)
                 (lambda (&optional _i) (error "boom"))))
        (expect (elpaca-local-update-remotes) :to-throw 'error)))
    (expect (advice-member-p #'elpaca-local--skip-merge-a 'elpaca-merge) :to-be nil))

  (it "updates only the named packages when given a list"
    (let (updated)
      (elpaca-local-tests--with-queue nil
        (cl-letf (((symbol-function 'elpaca-update)
                   (lambda (id &optional i) (push (cons id i) updated)))
                  ((symbol-function 'elpaca-update-all)
                   (lambda (&optional _i) (error "should not update everything"))))
          (elpaca-local-update-remotes '(gptel magit) t)))
      (expect (nreverse updated) :to-equal '((gptel . t) (magit . t)))))

  ;; The block is printed from the queue before anything runs, so it arrives in
  ;; one aligned piece instead of trickling in among the fetch lines.
  (it "prints the aligned block up front and returns the ids it skipped"
    (let (lines skipped)
      (elpaca-local-tests--with-queue '((prisma . prisma-e) (gptel . gptel-e)
                                        (pdf-text . pdf-text-e))
        (cl-letf (((symbol-function 'elpaca-local-package-p)
                   (lambda (e) (memq e '(prisma-e pdf-text-e))))
                  ((symbol-function 'elpaca<-source-dir)
                   (lambda (e) (if (eq e 'prisma-e) "/x/prisma.el/" "/x/pdf-text/")))
                  ((symbol-function 'elpaca-local--branch)
                   (lambda (dir) (if (string-match-p "pdf-text" dir) "mupdf-backend" "main")))
                  ((symbol-function 'elpaca-update-all)
                   (lambda (&optional _i) (push "update ran" lines))))
          (setq skipped (elpaca-local-update-remotes
                         nil nil (lambda (fmt &rest args)
                                   (push (apply #'format fmt args) lines))))))
      (expect skipped :to-equal '(prisma pdf-text))
      (expect (nreverse lines)
              :to-equal '("prisma   - /x/prisma.el"
                          "pdf-text - /x/pdf-text -- mupdf-backend"
                          "update ran"))))

  (it "names each pinned package after the skip block, within the package filter"
    (dolist (case '((nil "prisma - /x/prisma.el" "pinned: org-pomodoro :ref e6c3d53")
                    ((gptel))))
      (let (lines)
        (elpaca-local-tests--with-queue '((prisma . prisma-e) (org-pomodoro . pomodoro-e)
                                          (gptel . gptel-e))
          (cl-letf (((symbol-function 'elpaca-local-package-p) (lambda (e) (eq e 'prisma-e)))
                    ((symbol-function 'elpaca-pinned-p)
                     (lambda (e) (when (eq e 'pomodoro-e) '(org-pomodoro :ref "e6c3d53"))))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) "/x/prisma.el/"))
                    ((symbol-function 'elpaca-local--branch) (lambda (_dir) "main"))
                    ((symbol-function 'elpaca-update) (lambda (&rest _) nil))
                    ((symbol-function 'elpaca-update-all) (lambda (&optional _i) nil)))
            (elpaca-local-update-remotes
             (car case) nil (lambda (fmt &rest args) (push (apply #'format fmt args) lines)))))
        (expect (nreverse lines) :to-equal (cdr case))))))

(describe "elpaca-local-rebuild-changed"
  ;; Regression: `elpaca-rebuild' only kicks the queue when called
  ;; interactively, so queueing rebuilds here without a following
  ;; `elpaca-process-queues' left the package stuck at `queued' forever - the
  ;; live update never settling on go-jira.
  (it "queues each changed local, then processes the queue exactly once"
    (let (rebuilt (processed 0))
      (cl-letf (((symbol-function 'elpaca-local-changed) (lambda () '(a b)))
                ((symbol-function 'elpaca<-id) (lambda (e) e))
                ((symbol-function 'elpaca-rebuild)
                 (lambda (id &optional _i) (push id rebuilt)))
                ((symbol-function 'elpaca-process-queues)
                 (lambda (&optional _f) (cl-incf processed))))
        (let ((ids (elpaca-local-rebuild-changed)))
          (expect (nreverse rebuilt) :to-equal '(a b))
          (expect processed :to-equal 1)
          (expect ids :to-equal '(a b))))))

  (it "does not touch the queue when nothing changed"
    (let ((processed 0))
      (cl-letf (((symbol-function 'elpaca-local-changed) (lambda () nil))
                ((symbol-function 'elpaca<-id) (lambda (e) e))
                ((symbol-function 'elpaca-rebuild)
                 (lambda (&rest _) (error "should not rebuild")))
                ((symbol-function 'elpaca-process-queues)
                 (lambda (&optional _f) (cl-incf processed))))
        (expect (elpaca-local-rebuild-changed) :to-be nil)
        (expect processed :to-equal 0))))

  (it "reports each rebuild through the EMIT callback"
    (let (lines)
      (cl-letf (((symbol-function 'elpaca-local-changed) (lambda () '(go-jira)))
                ((symbol-function 'elpaca<-id) (lambda (e) e))
                ((symbol-function 'elpaca-rebuild) (lambda (&rest _) nil))
                ((symbol-function 'elpaca-process-queues) (lambda (&optional _f) nil)))
        (elpaca-local-rebuild-changed
         (lambda (fmt &rest args) (push (apply #'format fmt args) lines)))
        (expect lines :to-equal '("rebuild (local change): go-jira"))))))

(describe "elpaca-local--generated-p property"
  (it "flags exactly the names ending in -autoloads.el or -pkg.el"
    (tc/checking "generated names" (:num-tests 100 :max-size 12)
        [base gen/string-alphanumeric
         suffix (gen/elements '("-autoloads.el" "-pkg.el" ".el" "-core.el" "-autoloads.elc"
                                "autoloads.el" "-pkg.el~"))]
      (expect (and (elpaca-local--generated-p (concat "/x/" base suffix)) t)
              :to-equal (and (member suffix '("-autoloads.el" "-pkg.el")) t)))))

(describe "elpaca-local-build-dirty-p"
  (it "compares the package's files against its build dir"
    (let (seen)
      (cl-letf (((symbol-function 'elpaca<-build-dir) (lambda (_e) "/b/pkg/"))
                ((symbol-function 'elpaca--files) (lambda (_e &rest _) '(("/s/a.el" . "/b/pkg/a.el"))))
                ((symbol-function 'elpaca-local--dirty-p)
                 (lambda (files build) (setq seen (list files build)) 'dirty)))
        (expect (elpaca-local-build-dirty-p 'e) :to-be 'dirty)
        (expect seen :to-equal '((("/s/a.el" . "/b/pkg/a.el")) "/b/pkg/")))))

  (it "is nil when elpaca knows no build dir or no files"
    (cl-letf (((symbol-function 'elpaca-local--dirty-p) (lambda (&rest _) 'dirty))
              ((symbol-function 'elpaca<-build-dir) (lambda (_e) (error "No build")))
              ((symbol-function 'elpaca--files) (lambda (_e &rest _) '(("/s/a.el" . "/b/a.el")))))
      (expect (elpaca-local-build-dirty-p 'e) :to-be nil))
    (cl-letf (((symbol-function 'elpaca-local--dirty-p) (lambda (&rest _) 'dirty))
              ((symbol-function 'elpaca<-build-dir) (lambda (_e) "/b/"))
              ((symbol-function 'elpaca--files) (lambda (_e &rest _) nil)))
      (expect (elpaca-local-build-dirty-p 'e) :to-be nil))))

(describe "elpaca-local-changed"
  (it "returns the queued packages that build in place and changed, in queue order"
    (elpaca-local-tests--with-queue '((a . a-e) (b . b-e) (c . c-e) (d . d-e))
      (cl-letf (((symbol-function 'elpaca-local-package-p) (lambda (e) (memq e '(a-e b-e d-e))))
                ((symbol-function 'elpaca-local-build-dirty-p) (lambda (e) (memq e '(b-e c-e d-e)))))
        (expect (elpaca-local-changed) :to-equal '(b-e d-e))))))

;;; tests/scripts/elpaca-local-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
