;;; tests/scripts/elpaca-remote-tests.el --- clone-vs-recipe heal specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

(load-module-file "scripts/elpaca-remote.el")

;; Elpaca is absent from the buttercup sandbox: the struct accessors and
;; queue entry points the heals reach for get inert stubs the specs override
;; via `cl-letf'.  `elpaca--queued' gets none - the report suite asserts on
;; its absence - so each spec that needs it binds it and unbinds it after.
(unless (fboundp 'elpaca<-source-dir) (defun elpaca<-source-dir (_e) nil))
(unless (fboundp 'elpaca<-recipe) (defun elpaca<-recipe (_e) nil))
(unless (fboundp 'elpaca<-status) (defun elpaca<-status (_e) nil))
(unless (fboundp 'elpaca<-current-step) (defun elpaca<-current-step (_e) nil))
(unless (fboundp 'elpaca-merge) (defun elpaca-merge (_id &optional _fetch _interactive) nil))
(unless (fboundp 'elpaca-process-queues) (defun elpaca-process-queues (&optional _filter) nil))
(unless (fboundp 'elpaca-pinned-p) (defun elpaca-pinned-p (_e) nil))
(defvar elpaca-sources-directory)

(defmacro elpaca-remote-tests--with-queue (queue &rest body)
  "Run BODY with `elpaca--queued' answering QUEUE, leaving it unbound after."
  (declare (indent 1))
  `(let ((bound (fboundp 'elpaca--queued)))
     (unwind-protect
         (cl-letf (((symbol-function 'elpaca--queued) (lambda () ,queue)))
           ,@body)
       (unless bound (fmakunbound 'elpaca--queued)))))

(defun elpaca-remote-tests--git (dir &rest args)
  "Run git ARGS in DIR with a fixed identity; return trimmed output."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory dir)))
      (apply #'call-process "git" nil t nil
             "-c" "user.name=t" "-c" "user.email=t@example"
             "-c" "commit.gpgsign=false" args)
      (string-trim (buffer-string)))))

(defun elpaca-remote-tests--commit (dir subject)
  "Commit a change to file f in DIR under SUBJECT; return the short sha."
  (write-region (concat subject "\n") nil (expand-file-name "f" dir) t 'silent)
  (elpaca-remote-tests--git dir "add" "-A")
  (elpaca-remote-tests--git dir "commit" "-q" "-m" subject)
  (elpaca-remote-tests--git dir "rev-parse" "--short" "HEAD"))

(defun elpaca-remote-tests--upstream-and-clone (root)
  "Under ROOT, an upstream repo with two commits and a clone of it.
Return (UPSTREAM CLONE)."
  (let ((upstream (expand-file-name "upstream" root))
        (clone (expand-file-name "sources/pkg" root)))
    (make-directory upstream t)
    (make-directory (file-name-directory clone) t)
    (elpaca-remote-tests--git upstream "init" "-q" "-b" "master")
    (elpaca-remote-tests--commit upstream "one")
    (elpaca-remote-tests--commit upstream "two")
    (elpaca-remote-tests--git root "clone" "-q" upstream clone)
    (list upstream clone)))

(defun elpaca-remote-tests--rewrite-upstream (upstream)
  "Drop UPSTREAM's last commit and add another - a force-pushed history."
  (elpaca-remote-tests--git upstream "reset" "-q" "--hard" "HEAD~1")
  (elpaca-remote-tests--commit upstream "two-rewritten"))

(defun elpaca-remote-tests--rename-upstream (upstream clone)
  "Rename UPSTREAM's master to main, commit on it, and fetch CLONE with prune."
  (elpaca-remote-tests--git upstream "branch" "-m" "master" "main")
  (elpaca-remote-tests--commit upstream "three")
  (elpaca-remote-tests--git clone "fetch" "-q" "--prune"))

(defconst elpaca-remote-tests--section-gen
  (gen/fmap (lambda (v) (format "[%s]\n\t%s = %s\n" (aref v 0) (aref v 1) (aref v 2)))
            (gen/tuple (gen/elements '("core" "remote \"fork\"" "branch \"master\""))
                       (gen/elements '("url" "bare" "remote"))
                       gen/string-alphanumeric))
  "A git config section that is not origin's, often with a url of its own.")

(defconst elpaca-remote-tests--config-gen
  (gen/fmap (lambda (v)
              (let ((url (concat "https://h/" (aref v 2))))
                (list (concat (apply #'concat (aref v 0))
                              "[remote \"origin\"]\n\tfetch = +refs/heads/*\n"
                              (format (aref v 3) url)
                              (apply #'concat (aref v 1)))
                      url)))
            (gen/tuple (gen/list elpaca-remote-tests--section-gen)
                       (gen/list elpaca-remote-tests--section-gen)
                       (gen/not-empty gen/string-alphanumeric)
                       (gen/elements '("\turl = %s\n" "url=%s\n" "  url =  %s \t\n"))))
  "A git config TEXT whose origin url is URL, as (TEXT URL).")

(describe "elpaca-remote--config-origin-url"
  (it "reads origin's url among other remotes"
    (expect (elpaca-remote--config-origin-url
             "[core]\n\tbare = false\n[remote \"fork\"]\n\turl = https://f/x.git\n[remote \"origin\"]\n\turl = https://o/x.git\n\tfetch = +refs/heads/*:refs/remotes/origin/*\n[branch \"master\"]\n\tremote = origin\n")
            :to-equal "https://o/x.git"))
  (it "does not read past origin's section"
    (expect (elpaca-remote--config-origin-url
             "[remote \"origin\"]\n\tfetch = +refs/heads/*:refs/remotes/origin/*\n[remote \"fork\"]\n\turl = https://f/x.git\n")
            :to-be nil))
  (it "is nil without an origin"
    (expect (elpaca-remote--config-origin-url "[core]\n\tbare = false\n") :to-be nil))
  (it "reads origin's url when origin is the last section"
    (expect (elpaca-remote--config-origin-url "[core]\n[remote \"origin\"]\n\turl = https://o/x.git\n")
            :to-equal "https://o/x.git"))
  (it "reads back origin's url from any config around it"
    (tc/checking "origin url round trip" (:num-tests 100 :max-size 10)
        [[text url] elpaca-remote-tests--config-gen]
      (expect (elpaca-remote--config-origin-url text) :to-equal url))))

(describe "elpaca-remote-origin-url"
  (it "reads a real clone's origin without spawning git"
    (let ((root (make-temp-file "elpaca-remote" t)))
      (unwind-protect
          (pcase-let ((`(,upstream ,clone) (elpaca-remote-tests--upstream-and-clone root)))
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest _) (error "no process allowed here"))))
              (expect (elpaca-remote-origin-url clone) :to-equal upstream)))
        (delete-directory root t))))
  (it "is nil for a directory that is no clone"
    (let ((root (make-temp-file "elpaca-remote" t)))
      (unwind-protect
          (expect (elpaca-remote-origin-url root) :to-be nil)
        (delete-directory root t)))))

(s/def :elpaca-recipe/package (s/and stringp (lambda (s) (< 0 (length s)))))
(s/def :elpaca-recipe/host '(github gitlab codeberg sourcehut))
(s/def :elpaca-recipe/repo stringp)
(s/def :elpaca-recipe/type '(git file))
(s/def :elpaca-recipe/branch stringp)
(s/def :elpaca-recipe/tag stringp)
(s/def :elpaca-recipe/ref stringp)
(s/def :elpaca-recipe/pin '(t))
(s/def :elpaca-recipe/remotes (s/coll-of stringp :kind listp :min-count 1))
(s/def :elpaca/recipe
  (s/keys :req-un [:elpaca-recipe/package]
          :opt-un [:elpaca-recipe/host :elpaca-recipe/repo :elpaca-recipe/type
                   :elpaca-recipe/branch :elpaca-recipe/tag :elpaca-recipe/ref
                   :elpaca-recipe/pin :elpaca-recipe/remotes]))

(describe "elpaca-remote--pinned-p"
  (it "is non-nil exactly when the recipe names a branch, tag, ref, pin or remotes"
    (tc/checking "pin keys" (:num-tests 100 :max-size 10) [recipe (s/gen :elpaca/recipe)]
      (let ((keys (cl-loop for (k v) on recipe by #'cddr when v collect k)))
        (expect (and (elpaca-remote--pinned-p recipe) t)
                :to-equal (and (cl-intersection keys '(:branch :tag :ref :pin :remotes)) t)))))
  (it "conforms the recipes the suite uses"
    (expect '(:package "pkg" :host github :repo "mirror/pkg") :to-conform-to :elpaca/recipe)
    (expect '(:package "pkg" :remotes ("fork")) :to-conform-to :elpaca/recipe)))

(describe "elpaca-remote--recipe-url"
  (it "is nil without elpaca's git backend"
    (expect (fboundp 'elpaca-git--repo-uri) :to-be nil)
    (expect (elpaca-remote--recipe-url 'e) :to-be nil))
  (it "asks elpaca only for plain git recipes"
    (tc/checking "recipe url" (:num-tests 100 :max-size 10) [recipe (s/gen :elpaca/recipe)]
      (cl-letf (((symbol-function 'elpaca<-recipe) (lambda (e) (and (eq e 'e) recipe)))
                ((symbol-function 'elpaca-git--repo-uri) (lambda (_r) "https://h/x.git")))
        (expect (elpaca-remote--recipe-url 'e)
                :to-equal (and (not (eq (plist-get recipe :type) 'file))
                               (not (plist-get recipe :remotes))
                               "https://h/x.git")))))
  (it "is nil when elpaca cannot resolve the recipe"
    (cl-letf (((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg")))
              ((symbol-function 'elpaca-git--repo-uri) (lambda (_r) (error "No repo"))))
      (expect (elpaca-remote--recipe-url 'e) :to-be nil))))

(describe "elpaca-remote-sync-origins"
  (let (root clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t)
            clone (cadr (elpaca-remote-tests--upstream-and-clone root))))
    (after-each (delete-directory root t))

    (it "re-points origin to the recipe's url, reports it and returns the id"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            out)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (e) (and (eq e 'e) clone)))
                    ((symbol-function 'elpaca<-recipe)
                     (lambda (_e) '(:package "pkg" :host github :repo "mirror/pkg")))
                    ((symbol-function 'elpaca-git--repo-uri)
                     (lambda (_recipe) "https://github.com/mirror/pkg.git")))
            (expect (elpaca-remote-sync-origins
                     nil (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-equal '(pkg))))
        (expect (elpaca-remote-tests--git clone "remote" "get-url" "origin")
                :to-equal "https://github.com/mirror/pkg.git")
        (expect (car out) :to-match "^remote: pkg origin .* -> https://github.com/mirror/pkg.git$")))

    (it "leaves a clone alone whose origin already matches"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (upstream (elpaca-remote-tests--git clone "remote" "get-url" "origin")))
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg")))
                    ((symbol-function 'elpaca-git--repo-uri) (lambda (_recipe) upstream)))
            (expect (elpaca-remote-sync-origins) :to-be nil)))
        (expect (elpaca-remote-tests--git clone "remote" "get-url" "origin")
                :to-equal upstream)))

    (it "skips recipes that manage their own remotes, and build-in-place sources"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root)))
        (elpaca-remote-tests--with-queue '((pkg . e) (local . l))
          (cl-letf (((symbol-function 'elpaca<-source-dir)
                     (lambda (e) (if (eq e 'e) clone (expand-file-name "upstream/" root))))
                    ((symbol-function 'elpaca<-recipe)
                     (lambda (e) (if (eq e 'e)
                                     '(:package "pkg" :remotes ("fork" :repo "me/pkg"))
                                   '(:package "local"))))
                    ((symbol-function 'elpaca-git--repo-uri) (lambda (_recipe) "https://elsewhere/x.git")))
            (expect (elpaca-remote-sync-origins) :to-be nil)))))

    (it "reports an origin git refuses to re-point and returns no id"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (before (elpaca-remote-tests--git clone "remote" "get-url" "origin"))
            out)
        ;; a held config lock makes `git remote set-url' fail
        (write-region "" nil (expand-file-name ".git/config.lock" clone) nil 'silent)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg")))
                    ((symbol-function 'elpaca-git--repo-uri) (lambda (_recipe) "https://elsewhere/x.git")))
            (expect (elpaca-remote-sync-origins
                     nil (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-be nil)))
        (expect (length out) :to-equal 1)
        (expect (car out) :to-match
                (concat "^remote: pkg origin " (regexp-quote before)
                        " -> https://elsewhere/x.git failed: .*lock"))))

    (it "honors the package filter"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root)))
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg")))
                    ((symbol-function 'elpaca-git--repo-uri) (lambda (_recipe) "https://elsewhere/x.git")))
            (expect (elpaca-remote-sync-origins '(other)) :to-be nil)))))))

(describe "elpaca-remote--detached-p"
  (let (root clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t)
            clone (cadr (elpaca-remote-tests--upstream-and-clone root))))
    (after-each (delete-directory root t))

    (it "reads a detached HEAD without spawning git"
      (elpaca-remote-tests--git clone "checkout" "-q" "--detach")
      (cl-letf (((symbol-function 'call-process)
                 (lambda (&rest _) (error "no process allowed here"))))
        (expect (elpaca-remote--detached-p clone) :to-be-truthy)))

    (it "is nil on a branch, and for a directory that is no clone"
      (expect (elpaca-remote--detached-p clone) :to-be nil)
      (expect (elpaca-remote--detached-p root) :to-be nil))))

(describe "elpaca-remote-reattach-unpinned"
  (let (root upstream clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t))
      (pcase-let ((`(,u ,c) (elpaca-remote-tests--upstream-and-clone root)))
        (setq upstream u clone c))
      ;; what a pin at the first commit leaves behind
      (elpaca-remote-tests--git clone "checkout" "-q" "--detach" "HEAD~1"))
    (after-each (delete-directory root t))

    (it "puts a clone left detached by a dropped pin on the tip of its default branch"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (tip (elpaca-remote-tests--commit upstream "three"))
            out)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg"))))
            (expect (elpaca-remote-reattach-unpinned
                     nil (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-equal '(pkg))))
        (expect (elpaca-remote-tests--git clone "symbolic-ref" "--short" "HEAD") :to-equal "master")
        (expect (elpaca-remote-tests--git clone "rev-parse" "--abbrev-ref" "@{u}") :to-equal "origin/master")
        (expect (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD") :to-equal tip)
        (expect out :to-equal '("reattach (unpinned): pkg detached HEAD -> origin/master"))))

    (it "leaves a clone detached while its recipe or a package sharing it pins it"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root)))
        (dolist (case '(((:package "pkg" :ref "abc1234") . nil)
                        ((:package "pkg") . (sibling :ref "abc1234"))))
          (elpaca-remote-tests--with-queue '((pkg . e))
            (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                      ((symbol-function 'elpaca<-recipe) (lambda (_e) (car case)))
                      ((symbol-function 'elpaca-pinned-p) (lambda (_e) (cdr case))))
              (expect (elpaca-remote-reattach-unpinned) :to-be nil)))))
      (expect (elpaca-remote-tests--git clone "rev-parse" "--abbrev-ref" "HEAD") :to-equal "HEAD"))

    (it "leaves build-in-place sources, filtered-out ids and attached clones alone"
      (elpaca-remote-tests--with-queue '((pkg . e))
        (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                  ((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg"))))
          (let ((elpaca-sources-directory (expand-file-name "elsewhere/" root)))
            (expect (elpaca-remote-reattach-unpinned) :to-be nil))
          (let ((elpaca-sources-directory (expand-file-name "sources/" root)))
            (expect (elpaca-remote-reattach-unpinned '(other)) :to-be nil)
            (expect (elpaca-remote-tests--git clone "rev-parse" "--abbrev-ref" "HEAD")
                    :to-equal "HEAD")
            (elpaca-remote-tests--git clone "checkout" "-q" "master")
            (expect (elpaca-remote-reattach-unpinned) :to-be nil)))))

    (it "reports a clone whose remote it cannot reach and moves nothing"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            out)
        (elpaca-remote-tests--git clone "remote" "set-url" "origin"
                                  (expand-file-name "gone" root))
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca<-recipe) (lambda (_e) '(:package "pkg"))))
            (expect (elpaca-remote-reattach-unpinned
                     nil (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-be nil)))
        (expect out :to-equal '("reattach (unpinned): pkg failed: no default branch on origin"))
        (expect (elpaca-remote-tests--git clone "rev-parse" "--abbrev-ref" "HEAD") :to-equal "HEAD")))))

(describe "elpaca-remote-gone-upstream"
  (let (root upstream clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t))
      (pcase-let ((`(,u ,c) (elpaca-remote-tests--upstream-and-clone root)))
        (setq upstream u clone c)))
    (after-each (delete-directory root t))

    (it "describes a branch whose upstream the remote renamed away"
      (elpaca-remote-tests--rename-upstream upstream clone)
      (expect (elpaca-remote-gone-upstream clone)
              :to-equal '(:branch "master" :remote "origin" :upstream "origin/master")))

    (it "describes a single-branch clone, whose fetch fails before any ref goes stale"
      (let ((single (expand-file-name "sources/single" root)))
        (elpaca-remote-tests--git root "clone" "-q" "--single-branch" upstream single)
        (elpaca-remote-tests--rename-upstream upstream single)
        (expect (elpaca-remote-gone-upstream single)
                :to-equal '(:branch "master" :remote "origin" :upstream "origin/master"))))

    (it "is nil while the upstream branch exists"
      (expect (elpaca-remote-gone-upstream clone) :to-be nil))

    (it "is nil for a branch that tracks nothing"
      (elpaca-remote-tests--git clone "branch" "--unset-upstream")
      (expect (elpaca-remote-gone-upstream clone) :to-be nil))

    (it "is nil on a detached HEAD"
      (elpaca-remote-tests--rename-upstream upstream clone)
      (elpaca-remote-tests--git clone "checkout" "-q" "--detach")
      (expect (elpaca-remote-gone-upstream clone) :to-be nil))))

(describe "elpaca-remote-retarget-renamed"
  (let (root upstream clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t))
      (pcase-let ((`(,u ,c) (elpaca-remote-tests--upstream-and-clone root)))
        (setq upstream u clone c)))
    (after-each (delete-directory root t))

    (it "moves a failed clone onto the renamed default branch and re-merges it"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (old (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD"))
            merged processed out)
        (elpaca-remote-tests--rename-upstream upstream clone)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-source-dir) (lambda (e) (and (eq e 'e) clone)))
                    ((symbol-function 'elpaca-merge) (lambda (id &rest _) (push id merged)))
                    ((symbol-function 'elpaca-process-queues) (lambda (&rest _) (setq processed t))))
            (expect (elpaca-remote-retarget-renamed
                     (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-equal '(pkg))))
        (expect (elpaca-remote-tests--git clone "symbolic-ref" "--short" "HEAD") :to-equal "main")
        (expect (elpaca-remote-tests--git clone "rev-parse" "--abbrev-ref" "@{u}") :to-equal "origin/main")
        (expect (elpaca-remote-tests--git clone "symbolic-ref" "--short" "refs/remotes/origin/HEAD")
                :to-equal "origin/main")
        (expect (elpaca-remote-tests--git clone "config" "--get-all" "remote.origin.fetch")
                :to-equal "+refs/heads/main:refs/remotes/origin/main")
        ;; moving HEAD is the merge's job, so the rebuild still follows it
        (expect (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD") :to-equal old)
        (expect merged :to-equal '(pkg))
        (expect processed :to-be t)
        (expect out :to-equal
                '("retarget (renamed): pkg master -> origin/main, upstream origin/master is gone"))))

    (it "moves a single-branch clone, whose next fetch then succeeds"
      (let* ((single (expand-file-name "sources/single" root))
             (elpaca-sources-directory (expand-file-name "sources/" root)))
        (elpaca-remote-tests--git root "clone" "-q" "--single-branch" upstream single)
        (elpaca-remote-tests--rename-upstream upstream single)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) single)))
            (expect (elpaca-remote-retarget-renamed) :to-equal '(pkg))))
        (expect (elpaca-remote-tests--git single "rev-parse" "--abbrev-ref" "@{u}") :to-equal "origin/main")
        (expect (car (elpaca-remote--git single "fetch" "-q")) :to-equal 0)))

    (it "leaves a failure alone while the remote still has its upstream"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root)))
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone)))
            (expect (elpaca-remote-retarget-renamed) :to-be nil)))
        (expect (elpaca-remote-tests--git clone "config" "--get-all" "remote.origin.fetch")
                :to-equal "+refs/heads/*:refs/remotes/origin/*")))

    (it "re-tracks a branch that already carries the default's name"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root)))
        (elpaca-remote-tests--rename-upstream upstream clone)
        (elpaca-remote-tests--git clone "branch" "-m" "master" "main")
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone)))
            (expect (elpaca-remote-retarget-renamed) :to-equal '(pkg))))
        (expect (elpaca-remote-tests--git clone "rev-parse" "--abbrev-ref" "@{u}") :to-equal "origin/main")))

    (it "reports a rename git refuses and re-merges nothing"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            merged processed out)
        (elpaca-remote-tests--rename-upstream upstream clone)
        (elpaca-remote-tests--git clone "branch" "main" "origin/main")
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca-merge) (lambda (id &rest _) (push id merged)))
                    ((symbol-function 'elpaca-process-queues) (lambda (&rest _) (setq processed t))))
            (expect (elpaca-remote-retarget-renamed
                     (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-be nil)))
        (expect (elpaca-remote-tests--git clone "symbolic-ref" "--short" "HEAD") :to-equal "master")
        (expect merged :to-be nil)
        (expect processed :to-be nil)
        (expect (car out) :to-match "^retarget (renamed): pkg failed: .*main.* already exists")))

    (it "reports a remote that names no default branch"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            merged out)
        (elpaca-remote-tests--rename-upstream upstream clone)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca-remote--default-branch) (lambda (&rest _) nil))
                    ((symbol-function 'elpaca-merge) (lambda (id &rest _) (push id merged))))
            (expect (elpaca-remote-retarget-renamed
                     (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-be nil)))
        (expect merged :to-be nil)
        (expect out :to-equal '("retarget (renamed): pkg failed: no default branch on origin"))))

    (it "leaves pinned recipes, unfailed packages and build-in-place sources alone"
      (elpaca-remote-tests--rename-upstream upstream clone)
      (dolist (case '((failed (:package "pkg" :branch "master") "sources/")
                      (failed (:package "pkg" :remotes ("fork" :repo "me/pkg")) "sources/")
                      (finished nil "sources/")
                      (failed nil "elsewhere/")))
        (let ((elpaca-sources-directory (expand-file-name (nth 2 case) root)))
          (elpaca-remote-tests--with-queue '((pkg . e))
            (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) (nth 0 case)))
                      ((symbol-function 'elpaca<-recipe) (lambda (_e) (nth 1 case)))
                      ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone)))
              (expect (elpaca-remote-retarget-renamed) :to-be nil)))))
      (expect (elpaca-remote-tests--git clone "symbolic-ref" "--short" "HEAD") :to-equal "master"))))

(describe "elpaca-remote-divergence"
  (let (root upstream clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t))
      (pcase-let ((`(,u ,c) (elpaca-remote-tests--upstream-and-clone root)))
        (setq upstream u clone c)))
    (after-each (delete-directory root t))

    (it "describes a clone left behind by a rewritten upstream"
      (let ((old (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD"))
            (new (elpaca-remote-tests--rewrite-upstream upstream)))
        (elpaca-remote-tests--git clone "fetch" "-q")
        (let ((div (elpaca-remote-divergence clone)))
          (expect (plist-get div :branch) :to-equal "master")
          (expect (plist-get div :upstream) :to-equal "origin/master")
          (expect (plist-get div :old) :to-equal old)
          (expect (plist-get div :new) :to-equal new)
          (expect (plist-get div :dropped) :to-equal 1))))

    (it "is nil when upstream merely moved ahead (a fast-forward exists)"
      (elpaca-remote-tests--commit upstream "three")
      (elpaca-remote-tests--git clone "fetch" "-q")
      (expect (elpaca-remote-divergence clone) :to-be nil))

    (it "is nil when the clone is in step with upstream"
      (expect (elpaca-remote-divergence clone) :to-be nil))

    (it "is nil when a tracked file is modified - a reset would destroy the edit"
      (elpaca-remote-tests--rewrite-upstream upstream)
      (elpaca-remote-tests--git clone "fetch" "-q")
      (write-region "edit\n" nil (expand-file-name "f" clone) t 'silent)
      (expect (elpaca-remote-divergence clone) :to-be nil))

    (it "ignores untracked files, which a reset leaves alone"
      (elpaca-remote-tests--rewrite-upstream upstream)
      (elpaca-remote-tests--git clone "fetch" "-q")
      (write-region "" nil (expand-file-name "stray" clone) nil 'silent)
      (expect (elpaca-remote-divergence clone) :not :to-be nil))

    (it "is nil on a detached HEAD"
      (elpaca-remote-tests--rewrite-upstream upstream)
      (elpaca-remote-tests--git clone "fetch" "-q")
      (elpaca-remote-tests--git clone "checkout" "-q" "--detach")
      (expect (elpaca-remote-divergence clone) :to-be nil))))

(describe "elpaca-remote-reset-diverged"
  (let (root upstream clone)
    (before-each
      (setq root (make-temp-file "elpaca-remote" t))
      (pcase-let ((`(,u ,c) (elpaca-remote-tests--upstream-and-clone root)))
        (setq upstream u clone c)))
    (after-each (delete-directory root t))

    (it "resets a merge-failed diverged clone onto upstream and re-merges it"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (new (elpaca-remote-tests--rewrite-upstream upstream))
            merged processed out)
        (elpaca-remote-tests--git clone "fetch" "-q")
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-current-step) (lambda (_e) 'elpaca-git--merge))
                    ((symbol-function 'elpaca<-source-dir) (lambda (e) (and (eq e 'e) clone)))
                    ((symbol-function 'elpaca-merge) (lambda (id &rest _) (push id merged)))
                    ((symbol-function 'elpaca-process-queues) (lambda (&rest _) (setq processed t))))
            (expect (elpaca-remote-reset-diverged
                     (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-equal '(pkg))))
        (expect (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD") :to-equal new)
        (expect merged :to-equal '(pkg))
        (expect processed :to-be t)
        (expect (car out)
                :to-match "^reset (diverged): pkg master [0-9a-f]+ -> origin/master [0-9a-f]+, 1 dropped commit(s) stay in the reflog$")))

    (it "reports a reset git refuses and re-merges nothing"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (old (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD"))
            merged out)
        (elpaca-remote-tests--rewrite-upstream upstream)
        (elpaca-remote-tests--git clone "fetch" "-q")
        ;; a held index lock makes `git reset --hard' fail
        (write-region "" nil (expand-file-name ".git/index.lock" clone) nil 'silent)
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-current-step) (lambda (_e) 'elpaca-git--merge))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca-merge) (lambda (id &rest _) (push id merged))))
            (expect (elpaca-remote-reset-diverged
                     (lambda (fmt &rest args) (push (apply #'format fmt args) out)))
                    :to-be nil)))
        (expect (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD") :to-equal old)
        (expect merged :to-be nil)
        (expect (length out) :to-equal 1)
        (expect (car out) :to-match "^reset (diverged): pkg failed: .*index\\.lock")))

    (it "leaves a package that failed in another step alone"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (old (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD"))
            processed)
        (elpaca-remote-tests--rewrite-upstream upstream)
        (elpaca-remote-tests--git clone "fetch" "-q")
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-current-step) (lambda (_e) 'elpaca-git--fetch))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone))
                    ((symbol-function 'elpaca-process-queues) (lambda (&rest _) (setq processed t))))
            (expect (elpaca-remote-reset-diverged) :to-be nil)))
        (expect (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD") :to-equal old)
        (expect processed :to-be nil)))

    (it "leaves a merge failure that is no divergence alone"
      (let ((elpaca-sources-directory (expand-file-name "sources/" root))
            (old (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD")))
        (elpaca-remote-tests--with-queue '((pkg . e))
          (cl-letf (((symbol-function 'elpaca<-status) (lambda (_e) 'failed))
                    ((symbol-function 'elpaca<-current-step) (lambda (_e) 'elpaca-git--merge))
                    ((symbol-function 'elpaca<-source-dir) (lambda (_e) clone)))
            (expect (elpaca-remote-reset-diverged) :to-be nil)))
        (expect (elpaca-remote-tests--git clone "rev-parse" "--short" "HEAD") :to-equal old)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
