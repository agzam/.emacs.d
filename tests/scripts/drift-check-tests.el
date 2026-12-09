;;; tests/scripts/drift-check-tests.el --- config-against-packages drift specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

(load-module-file "scripts/drift-check.el")

(defun drift-check-tests--forget (dir)
  "Undo the definitions and features that files loaded from under DIR made."
  (let ((loaded (seq-filter (lambda (entry)
                              (and (stringp (car entry))
                                   (file-in-directory-p (car entry) dir)))
                            load-history)))
    (mapc (lambda (entry)
            (mapc (lambda (item)
                    (pcase item
                      ((pred symbolp) (makunbound item))
                      (`(,(or 'defun 't 'autoload) . ,fn)
                       (fmakunbound fn)
                       (put fn 'cl--generic nil))
                      (`(provide . ,feature) (setq features (delq feature features)))))
                  (cdr entry)))
          loaded)
    (setq load-history (seq-difference load-history loaded))))

(defmacro drift-check-tests--with-feature (feature &rest body)
  "Run BODY with FEATURE on `features', without stubbing the `featurep' primitive."
  (declare (indent 1))
  `(progn
     (push ,feature features)
     (unwind-protect (progn ,@body)
       (setq features (delq ,feature features)))))

(defmacro drift-check-tests--with-builds (files &rest body)
  "Run BODY with `builds', a temp tree of FILES, its subdirectories on `load-path'.
FILES is an alist of (RELPATH . TEXT).  Afterwards forget what got loaded."
  (declare (indent 1))
  `(let* ((builds (drift-check-tests--tree ,files))
          (load-path (append (seq-filter #'file-directory-p
                                         (directory-files
                                          builds t directory-files-no-dot-files-regexp))
                             load-path))
          (drift-check--packages nil)
          (drift-check--loaded (make-hash-table :test #'equal)))
     (unwind-protect (progn ,@body)
       (drift-check-tests--forget builds)
       (delete-directory builds t))))

(defun drift-check-tests--tree (files)
  "Make a temp directory holding FILES, an alist of (RELPATH . TEXT)."
  (let ((dir (file-name-as-directory (make-temp-file "drift-check" t))))
    (pcase-dolist (`(,relpath . ,text) files)
      (make-directory (file-name-directory (expand-file-name relpath dir)) t)
      (write-region text nil (expand-file-name relpath dir) nil 'silent))
    dir))

(defun drift-check-tests--scan (text)
  "Records `drift-check-scan-file' makes of TEXT."
  (let ((dir (drift-check-tests--tree `(("x.el" . ,text)))))
    (unwind-protect (drift-check-scan-file dir "x.el")
      (delete-directory dir t))))

(defun drift-check-tests--of-kind (kind keys text)
  "The values of KEYS in each record of KIND that TEXT yields."
  (thread-last (drift-check-tests--scan text)
               (seq-filter (lambda (record) (eq (plist-get record :kind) kind)))
               (mapcar (lambda (record)
                         (mapcar (lambda (key) (plist-get record key)) keys)))))

(defun drift-check-tests--calls (text)
  "(SYM NARGS LINE) of each internal call in TEXT."
  (drift-check-tests--of-kind 'call '(:sym :nargs :line) text))

(cl-defgeneric drift-check-tests--generic (x y))
(cl-defmethod drift-check-tests--generic ((x integer) y) (list x y))
(cl-defmethod drift-check-tests--generic ((x string) y &optional z) (list x y z))
(cl-defmethod drift-check-tests--generic ((x (eql 1)) y) (cl-call-next-method x y))

(describe "drift-check-arglist-arity"
  (it "counts required and optional arguments"
    (expect (drift-check-arglist-arity '(a b)) :to-equal '(2 . 2))
    (expect (drift-check-arglist-arity '(a &optional b c)) :to-equal '(1 . 3))
    (expect (drift-check-arglist-arity '()) :to-equal '(0 . 0)))
  (it "takes &rest, &body and &key as any number"
    (expect (drift-check-arglist-arity '(a &rest r)) :to-equal '(1 . many))
    (expect (drift-check-arglist-arity '(&key x)) :to-equal '(0 . many))
    (expect (drift-check-arglist-arity '(a . rest)) :to-equal '(1 . many)))
  (it "ignores &aux and counts a destructured argument once"
    (expect (drift-check-arglist-arity '(a &aux b)) :to-equal '(1 . 1))
    (expect (drift-check-arglist-arity '((a b) c)) :to-equal '(2 . 2))))

(describe "drift-check-advice-needs"
  (it "hands an :around advice the original function first"
    (expect (drift-check-advice-needs :around '(2 . 2)) :to-equal '(3 . 3))
    (expect (drift-check-advice-needs :around '(1 . many)) :to-equal '(2 . many)))
  (it "hands the filters one argument"
    (expect (drift-check-advice-needs :filter-args '(3 . 3)) :to-equal '(1 . 1))
    (expect (drift-check-advice-needs :filter-return '(0 . many)) :to-equal '(1 . 1)))
  (it "hands the other advices the arguments themselves"
    (expect (drift-check-advice-needs :before '(1 . 2)) :to-equal '(1 . 2))))

(describe "drift-check-accepts-p"
  (it "needs every count in the range"
    (expect (drift-check-accepts-p '(2 . many) 2 'many) :to-be-truthy)
    (expect (drift-check-accepts-p '(2 . 2) 2 2) :to-be-truthy)
    (expect (drift-check-accepts-p '(2 . 2) 0 2) :not :to-be-truthy)
    (expect (drift-check-accepts-p '(2 . 3) 2 'many) :not :to-be-truthy)))

(describe "drift-check-scan"
  (it "records an internal call with its argument count and line"
    (expect (drift-check-tests--calls
             "(defun f (repo data)\n  (forge--update-issue repo data nil))")
            :to-equal '((forge--update-issue 3 2))))

  (it "records calls of dashed names only, leaving scope to the judging"
    (expect (drift-check-tests--calls "(car (forge-get-topic repo 1))")
            :to-equal '((forge-get-topic 2 1))))

  (it "skips quoted data and backquote templates"
    (expect (drift-check-tests--calls
             "(setq x '(forge--a 1 2))\n(defmacro m () `(forge--b ,x))")
            :to-equal nil))

  (it "reads let bindings as bindings"
    (expect (drift-check-tests--calls
             "(let ((pkg--var (pkg--make 1))) pkg--var)")
            :to-equal '((pkg--make 1 1))))

  (it "reads each part of a cond clause as a form"
    (expect (drift-check-tests--calls
             "(cond (pkg--flag (pkg--run 1))\n      ((pkg--ready-p) 2))")
            :to-equal '((pkg--run 1 1) (pkg--ready-p 0 2))))

  (it "skips pcase patterns"
    (expect (drift-check-tests--calls "(pcase x (pkg--pat (pkg--body 1)))")
            :to-equal '((pkg--body 1 1))))

  (it "skips lambda arglists"
    (expect (drift-check-tests--calls "(lambda (pkg--arg) (pkg--use pkg--arg))")
            :to-equal '((pkg--use 1 1))))

  (it "takes a funcall of #'fn as a call of fn"
    (expect (drift-check-tests--calls "(funcall #'pkg--fn 1 2)")
            :to-equal '((pkg--fn 2 1))))

  (it "records #'fn as a reference"
    (expect (drift-check-tests--of-kind 'ref '(:sym :line)
                                        "(add-hook 'h #'pkg--hook)")
            :to-equal '((pkg--hook 1))))

  (it "records what the config defines, cl-defstruct functions too"
    (let ((defs (drift-check-tests--of-kind
                 'def '(:sym)
                 (concat "(defun pkg--mine (a) a)\n"
                         "(defvar pkg--state nil)\n"
                         "(cl-defstruct (thing (:constructor pkg--make-thing)"
                         " (:conc-name thing--)) slot)"))))
      (expect defs :to-contain '(pkg--mine))
      (expect defs :to-contain '(pkg--state))
      (expect defs :to-contain '(pkg--make-thing))
      (expect defs :to-contain '(thing--slot)))))

(describe "advice records"
  (it "takes every place of a defadvice!, past its docstring"
    (expect (drift-check-tests--of-kind
             'advice '(:fn :arity :how :target :line)
             (concat "(defadvice! foo-a (fn &rest args)\n"
                     "  \"Doc.\"\n"
                     "  :around #'pkg-one\n"
                     "  :before '(pkg-two pkg-three)\n"
                     "  (apply fn args))"))
            :to-equal '((foo-a (1 . many) :around pkg-one 1)
                        (foo-a (1 . many) :before pkg-two 1)
                        (foo-a (1 . many) :before pkg-three 1))))

  (it "takes the arity of an advice-add lambda from its arglist"
    (expect (drift-check-tests--of-kind
             'advice '(:fn :arity :how :target)
             "(advice-add 'pkg-target :around (lambda (fn x) (funcall fn x)))")
            :to-equal '((nil (2 . 2) :around pkg-target))))

  (it "names the function of an advice-add"
    (expect (drift-check-tests--of-kind
             'advice '(:fn :arity :how :target)
             "(advice-add #'pkg-target :override #'ignore)")
            :to-equal '((ignore nil :override pkg-target))))

  (it "reads a define-advice"
    (expect (drift-check-tests--of-kind
             'advice '(:fn :arity :how :target)
             "(define-advice command-line-1 (:around (fn args-left) restore) (funcall fn args-left))")
            :to-equal '((command-line-1@restore (2 . 2) :around command-line-1)))))

(describe "drift-check-method-arities"
  (it "gives each method its own arity"
    (let ((arities (drift-check-method-arities 'drift-check-tests--generic)))
      (expect arities :to-contain '(2 . 2))
      (expect arities :to-contain '(2 . 3))
      (expect (seq-every-p (lambda (arity) (= 2 (car arity))) arities) :to-be-truthy)))
  (it "is nil for a plain function"
    (expect (drift-check-method-arities 'car) :to-be nil)))

(defconst drift-check-tests--package
  (concat "(require 'cl-lib)\n"
          "(defun drift-fake-handle (a b) (list a b))\n"
          "(defun drift-fake--two (a b) (list a b))\n"
          "(cl-defgeneric drift-fake--update (repo data))\n"
          "(cl-defmethod drift-fake--update ((repo symbol) data) (list repo data))\n"
          "(defun drift-fake-opt (a &optional b) (list a b))\n"
          "(provide 'drift-fake)\n")
  "A fake package whose update methods take (REPO DATA), as forge's do.")

(defconst drift-check-tests--stale-config
  (concat "(defun use-fake (repo data)\n"
          "  (drift-fake--update repo data nil)\n"
          "  (drift-fake--two 1 2)\n"
          "  (drift-fake--gone)\n"
          "  (add-hook 'some-hook #'drift-fake--also-gone))\n"
          "(defadvice! drift-fake-narrow-a (fn a)\n"
          "  :around #'drift-fake-handle\n"
          "  (funcall fn a))\n"
          "(defadvice! drift-fake-fine-a (fn &rest args)\n"
          "  :around #'drift-fake-handle\n"
          "  (apply fn args))\n"
          "(advice-add 'drift-fake-removed :before #'ignore)\n"
          "(drift-mine--helper)\n"
          "(defun drift-mine--helper () nil)\n")
  "A config gone stale against `drift-check-tests--package'.")

(defun drift-check-tests--run (config &rest packages)
  "Findings of `drift-check-run' for CONFIG text against PACKAGES.
PACKAGES are (NAME . TEXT); each becomes a build directory with NAME.el."
  (let* ((builds (drift-check-tests--tree
                  (mapcar (pcase-lambda (`(,name . ,text))
                            (cons (format "%s/%s.el" name name) text))
                          packages)))
         (root (drift-check-tests--tree `(("modules/x/config.el" . ,config))))
         (lisp-directory (drift-check-tests--tree nil))
         (load-path load-path)
         (drift-check--packages nil)
         (drift-check--loaded (make-hash-table :test #'equal)))
    (unwind-protect
        (nth 1 (drift-check-run root builds '("modules/x/config.el")))
      (drift-check-tests--forget builds)
      (delete-directory builds t)
      (delete-directory root t)
      (delete-directory lisp-directory t))))

(describe "drift-check-run"
  ;; the forge breakage: its update methods dropped to (repo data) while the
  ;; config kept passing a third argument, and nothing noticed until runtime
  (it "flags each kind of drift, and only drift"
    (expect (drift-check-tests--run drift-check-tests--stale-config
                                    (cons "drift-fake" drift-check-tests--package))
            :to-equal
            '("modules/x/config.el:2: drift-fake--update gets 3 args, takes 2"
              "modules/x/config.el:4: nothing defines drift-fake--gone anymore (drift-fake loads without it)"
              "modules/x/config.el:5: nothing defines drift-fake--also-gone anymore (drift-fake loads without it)"
              "modules/x/config.el:6: advice drift-fake-narrow-a takes 2 args, gets 3 from :around drift-fake-handle"
              "modules/x/config.el:12: ignore advises drift-fake-removed, which nothing defines anymore (drift-fake loads without it)")))

  (it "finds nothing in a config that matches its packages"
    (expect (drift-check-tests--run
             (concat "(defun use-fake (repo data)\n"
                     "  (drift-fake--update repo data)\n"
                     "  (drift-fake--two 1 2))\n"
                     "(defadvice! drift-fake-fine-a (fn &rest args)\n"
                     "  :around #'drift-fake-handle\n"
                     "  (apply fn args))\n")
             (cons "drift-fake" drift-check-tests--package))
            :to-equal nil))

  (it "skips names no installed library matches"
    (expect (drift-check-tests--run "(nowhere--to-be-found 1 2 3)\n")
            :to-equal nil))

  (it "loads a library that needs another one it never required"
    (expect (drift-check-tests--run
             "(drift-needy--fn)\n"
             (cons "drift-dep" "(defvar drift-dep-value 42)\n(provide 'drift-dep)\n")
             (cons "drift-needy" (concat "(defvar drift-needy-copy drift-dep-value)\n"
                                         "(defun drift-needy--fn () drift-needy-copy)\n"
                                         "(provide 'drift-needy)\n")))
            :to-equal nil)))

(defconst drift-check-tests--public
  (concat "(defun drift-pub-one (a) a)\n"
          "(defun drift-pub-mode (&optional _arg) nil)\n"
          "(provide 'drift-pub)\n")
  "A fake package whose functions are all public.")

(describe "drift-check-run on public functions"
  (it "checks a call into an installed package named after it"
    (expect (drift-check-tests--run "(drift-pub-one 1 2)\n(drift-pub-gone)\n"
                                    (cons "drift-pub" drift-check-tests--public))
            :to-equal
            '("modules/x/config.el:1: drift-pub-one gets 2 args, takes 1"
              "modules/x/config.el:2: nothing defines drift-pub-gone anymore (drift-pub loads without it)")))

  (it "counts the argument a threading form adds to each step"
    (expect (drift-check-tests--run
             "(thread-last 1 (drift-pub-one))\n(thread-last 1 (drift-pub-one 2))\n"
             (cons "drift-pub" drift-check-tests--public))
            :to-equal '("modules/x/config.el:2: drift-pub-one gets 2 args, takes 1")))

  (it "trusts an fboundp test about a function that may be absent"
    (expect (drift-check-tests--run "(when (fboundp 'drift-pub-maybe) (drift-pub-maybe))\n"
                                    (cons "drift-pub" drift-check-tests--public))
            :to-equal nil))

  (it "reads the code of a use-package, and the commands it declares"
    (expect (drift-check-tests--run
             (concat "(use-package drift-pub\n"
                     "  :ensure (drift-pub-recipe :host github)\n"
                     "  :hook (drift-pub-mode . drift-pub-mode)\n"
                     "  :commands (drift-pub-one drift-pub-gone)\n"
                     "  :config (drift-pub-one 1))\n")
             (cons "drift-pub" drift-check-tests--public))
            :to-equal
            '("modules/x/config.el:4: nothing defines drift-pub-gone anymore (drift-pub loads without it)")))

  (it "skips the hook spec of add-hook!, and an after! on a missing package"
    (expect (drift-check-tests--run
             (concat "(add-hook! (drift-pub-gone-mode) #'ignore)\n"
                     "(after! (drift-pub drift-nowhere) (drift-pub-gone))\n"
                     "(after! drift-pub (drift-pub-gone-too))\n")
             (cons "drift-pub" drift-check-tests--public))
            :to-equal
            '("modules/x/config.el:3: nothing defines drift-pub-gone-too anymore (drift-pub loads without it)")))

  (it "finds a function that another package defines"
    (assume (executable-find "rg") "the search across packages needs rg")
    (expect (drift-check-tests--run
             "(drift-pub-guest)\n"
             (cons "drift-pub" drift-check-tests--public)
             (cons "drift-host" "(defun drift-pub-guest () nil)\n(provide 'drift-host)\n"))
            :to-equal nil)))

(describe "drift-check-run on key bindings"
  (it "skips map! groups a modulep! test rules out"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check-tests--run
               (concat "(map! (:when (modulep! :ui popup) \"x\" #'drift-pub-gone)\n"
                       "      (:when (modulep! :custom org) \"y\" #'drift-pub-gone-too))\n")
               (cons "drift-pub" drift-check-tests--public))
              :to-equal
              '("modules/x/config.el:2: nothing defines drift-pub-gone-too anymore (drift-pub loads without it)"))))

  (it "skips map! groups that wait on a package not installed"
    (expect (drift-check-tests--run
             "(map! (:after (drift-pub drift-nowhere) :map drift-pub-map \"x\" #'drift-pub-gone))\n"
             (cons "drift-pub" drift-check-tests--public))
            :to-equal nil))

  (it "drops the cond clauses a modulep! test rules out"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check-tests--run
               "(cond ((modulep! :ui popup) #'drift-pub-gone) (t #'drift-pub-one))\n"
               (cons "drift-pub" drift-check-tests--public))
              :to-equal nil))))

(describe "drift-check--in-scope-p"
  (it "takes internal names, and names of installed packages and a dash"
    (let ((drift-check--packages '("forge-extra" "forge")))
      (expect (drift-check--in-scope-p 'forge-get-topic) :to-be-truthy)
      (expect (drift-check--in-scope-p 'other--internal) :to-be-truthy)
      (expect (drift-check--in-scope-p 'forge) :not :to-be-truthy)
      (expect (drift-check--in-scope-p 'magit-status) :not :to-be-truthy))))

(describe "drift-check--condition"
  (it "answers modulep! from the enabled modules"
    (let ((drift-check--modules '((:custom org) (:lang org +roam))))
      (expect (drift-check--condition '(modulep! :custom org)) :to-be 'true)
      (expect (drift-check--condition '(modulep! :ui popup)) :to-be 'false)
      (expect (drift-check--condition '(modulep! :lang org +roam)) :to-be 'true)
      (expect (drift-check--condition '(modulep! :lang org +journal)) :to-be 'false)
      (expect (drift-check--condition '(modulep! :lang org -journal)) :to-be 'true)
      (expect (drift-check--condition '(not (modulep! :ui popup))) :to-be 'true)))
  (it "has no answer for other tests, or without the module list"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check--condition '(featurep 'org)) :to-be nil))
    (let ((drift-check--modules nil))
      (expect (drift-check--condition '(modulep! :custom org)) :to-be nil))))

(describe "drift-check-modules"
  (it "takes the module list init.el sets"
    (let ((root (drift-check-tests--tree
                 '(("init.el" . "(setq doom-modules-enabled (append '((:custom org)) (when nil '((:os macos)))))\n")))))
      (unwind-protect
          (expect (drift-check-modules root) :to-equal '((:custom org)))
        (delete-directory root t)))))

(describe "drift-check--hull"
  ;; a method calling `cl-call-next-method' may hide its maximum
  (it "trusts exact methods over curried ones"
    (expect (drift-check--hull '((5 . 5) (5 . unknown))) :to-equal '(5 . 5))
    (expect (drift-check--hull '((2 . unknown))) :to-equal '(2 . 2))
    (expect (drift-check--hull '((1 . 2) (1 . many))) :to-equal '(1 . many)))
  (it "lets a call through a curried method past its required count"
    (expect (drift-check-accepts-p '(2 . unknown) 3 3) :to-be-truthy)
    (expect (drift-check-accepts-p '(2 . unknown) 1 1) :not :to-be-truthy)))

(describe "drift-check-report"
  (it "ends with DRIFT: none when nothing drifted"
    (expect (with-output-to-string
              (drift-check-report nil nil (make-hash-table :test #'eq)))
            :to-match "^DRIFT: none$"))
  (it "lists each finding"
    (expect (with-output-to-string
              (drift-check-report nil '("a.el:1: x gets 3 args, takes 2")
                                  (make-hash-table :test #'eq)))
            :to-match "^DRIFT: 1 finding(s)\n  a\\.el:1: x gets 3 args, takes 2$"))
  (it "counts what it checked, and prints the notes, the unchecked and the failed loads"
    (let ((drift-check--packages nil)
          (drift-check--loaded (make-hash-table :test #'equal))
          (cache (make-hash-table :test #'eq)))
      (puthash "lib-ok" t drift-check--loaded)
      (puthash "lib-b" '(error "beta") drift-check--loaded)
      (puthash "lib-a" '(error "alpha") drift-check--loaded)
      (puthash 'pkg--z 'unloadable cache)
      (puthash 'pkg--x 'unknown cache)
      (puthash 'pkg--w 'defined cache)
      (puthash 'pkg--y 'unloadable cache)
      (expect (with-output-to-string
                (drift-check-report '((:kind call :sym pkg--x)
                                      (:kind ref :sym pkg--y)
                                      (:kind advice :fn pkg--a :target pkg--b)
                                      (:kind note :text "x.el is unreadable: boom")
                                      (:kind call :sym magit-status)
                                      (:kind def :sym pkg--mine)
                                      (:kind call :sym pkg--mine))
                                    '("a.el:1: f")
                                    cache))
              :to-equal
              (concat "drift: 1 calls, 1 references, 1 advices checked; 1 names match no installed library, 2 sit in libraries that fail to load\n"
                      "note: x.el is unreadable: boom\n"
                      "note: unchecked: pkg--x pkg--y pkg--z\n"
                      "note: lib-a fails to load: alpha\n"
                      "note: lib-b fails to load: beta\n"
                      "DRIFT: 1 finding(s)\n"
                      "  a.el:1: f\n")))))

(describe "drift-check-main"
  (it "checks the builds under ROOT by default, prints the report and exits 1 on findings"
    (let ((load-prefer-newer nil)
          (native-comp-jit-compilation t)
          (cache (make-hash-table :test #'eq))
          (exits nil))
      (spy-on 'drift-check-run :and-return-value (list '(r) '("f") cache))
      (spy-on 'drift-check-report)
      (cl-letf (((symbol-function 'kill-emacs)
                 (lambda (&optional code) (push code exits))))
        (drift-check-main "/root/"))
      (expect 'drift-check-run :to-have-been-called-with "/root/" "/root/.local/elpaca/builds/")
      (expect 'drift-check-report :to-have-been-called-with '(r) '("f") cache)
      (expect exits :to-equal '(1))
      (expect load-prefer-newer :to-be t)
      (expect native-comp-jit-compilation :to-be nil)))
  (it "takes the builds it is given, and exits 0 without findings"
    (let ((load-prefer-newer nil)
          (native-comp-jit-compilation t)
          (exits nil))
      (spy-on 'drift-check-run :and-return-value (list nil nil (make-hash-table)))
      (spy-on 'drift-check-report)
      (cl-letf (((symbol-function 'kill-emacs)
                 (lambda (&optional code) (push code exits))))
        (drift-check-main "/root/" "/b/"))
      (expect 'drift-check-run :to-have-been-called-with "/root/" "/b/")
      (expect exits :to-equal '(0)))))

;;; Reading forms

(describe "drift-check--named"
  (it "takes the symbols of a quoted list, and of a list of #'f"
    (expect (drift-check--named '(quote (pkg-a nil "s" 1 pkg-b))) :to-equal '(pkg-a pkg-b))
    (expect (drift-check--named '(list #'pkg-a 'pkg-b)) :to-equal '(pkg-a pkg-b))
    (expect (drift-check--named '(function pkg-a)) :to-equal '(pkg-a)))
  (it "takes nothing from #' around a list"
    (expect (drift-check--named '(function (pkg-a pkg-b))) :to-be nil))
  (it "gives back the symbols a list of #'f and a quoted list name"
    (tc/checking "named round trip" (:num-tests 50 :max-size 10)
        [syms (gen/list (gen/elements '(pkg-a pkg--b foo-c d)))]
      (expect (drift-check--named `(list ,@(mapcar (lambda (sym) `(function ,sym)) syms)))
              :to-equal syms)
      (expect (drift-check--named `(quote ,syms)) :to-equal syms))))

(describe "drift-check--lambda"
  (it "unwraps #'(lambda ...) and rejects #'f"
    (expect (drift-check--lambda '(function (lambda (x) x))) :to-equal '(lambda (x) x))
    (expect (drift-check--lambda '(lambda (x) x)) :to-equal '(lambda (x) x))
    (expect (drift-check--lambda '(function pkg-a)) :to-be nil)))

(describe "drift-check--definer-name"
  (it "takes the symbol after a def or define- head"
    (expect (drift-check--definer-name 'def-thing '(pkg-name 1)) :to-be 'pkg-name)
    (expect (drift-check--definer-name 'pkg-define-key '((function pkg-fn))) :to-be 'pkg-fn))
  (it "takes no keyword, and nothing after other heads"
    (expect (drift-check--definer-name 'def-thing '(:key 1)) :to-be nil)
    (expect (drift-check--definer-name 'pkg-thing '(pkg-name)) :to-be nil)))

(describe "drift-check--read-all"
  (it "reads from the start of the buffer, wherever point is"
    (with-temp-buffer
      (insert "(a)\n(b c)")
      (expect (mapcar #'drift-check--strip (drift-check--read-all)) :to-equal '((a) (b c))))))

(describe "drift-check-scan-file"
  (it "notes a file it cannot read"
    (let ((records (drift-check-tests--scan "(pkg--a)\n)")))
      (expect (mapcar (lambda (record) (plist-get record :kind)) records) :to-equal '(note))
      (expect (plist-get (car records) :text) :to-match "\\`x\\.el is unreadable: ."))))

(describe "drift-check-scan forms"
  (it "counts each argument of a call on its line"
    (tc/checking "call records" (:num-tests 50 :max-size 10)
        [calls (gen/list (gen/tuple (gen/choose 0 4) (gen/choose 0 2)))]
      (pcase-let ((`(,text ,_line ,expected)
                   (seq-reduce
                    (pcase-lambda (`(,text ,line ,expected) `[,nargs ,blanks])
                      (let ((sym (intern (format "pkg--f%d" (length expected))))
                            (line (+ line blanks 1)))
                        (list (concat text (make-string blanks ?\n)
                                      (format "(%s%s)\n" sym (apply #'concat (make-list nargs " x"))))
                              line
                              (cons (list sym nargs line) expected))))
                    calls (list "" 0 nil))))
        (expect (drift-check-tests--calls text) :to-equal (reverse expected)))))

  (it "reads the forms inside #'(lambda ...)"
    (expect (drift-check-tests--calls "#'(lambda () (pkg--x 1))") :to-equal '((pkg--x 1 1))))

  (it "reads the value of a defvar"
    (expect (drift-check-tests--calls "(defvar pkg-x (pkg--make 1))") :to-equal '((pkg--make 1 1))))

  (it "skips the branches a modulep! test rules out"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check-tests--calls
               (concat "(when (modulep! :ui popup) (pkg--a 1))\n"
                       "(unless (modulep! :custom org) (pkg--b 1))\n"
                       "(if (modulep! :custom org) (pkg--c 1) (pkg--d 1))\n"
                       "(if (modulep! :ui popup) (pkg--e 1) (pkg--f 1) (pkg--g 1))\n"
                       "(when (pkg--h 1) (pkg--i 1))"))
              :to-equal '((pkg--c 1 3) (pkg--f 1 4) (pkg--g 1 4) (pkg--h 1 5) (pkg--i 1 5)))))

  (it "records a mode with the arity of its command, and reads its body"
    (let ((text "(define-minor-mode pkg-mode \"Doc.\" :global t (pkg--setup 1))"))
      (expect (drift-check-tests--of-kind 'def '(:sym :arity) text)
              :to-equal '((pkg-mode (0 . 1))))
      (expect (drift-check-tests--calls text) :to-equal '((pkg--setup 1 1)))))

  (it "records the name an fset defines and the function it refers to"
    (let ((text "(fset 'pkg-alias #'pkg--real)"))
      (expect (drift-check-tests--of-kind 'def '(:sym) text) :to-equal '((pkg-alias)))
      (expect (drift-check-tests--of-kind 'ref '(:sym) text) :to-equal '((pkg--real)))))

  (it "reads the body of a cl-defmethod and defines nothing"
    (let ((text "(cl-defmethod pkg-gen :around ((pkg-x integer) y) (pkg--a pkg-x))"))
      (expect (drift-check-tests--of-kind 'def '(:sym) text) :to-equal nil)
      (expect (drift-check-tests--calls text) :to-equal '((pkg--a 1 1))))
    (expect (drift-check-tests--calls "(cl-defmethod f ((pkg-x integer)) (pkg--a pkg-x))")
            :to-equal '((pkg--a 1 1))))

  (it "skips the arglist of a cl-defmethod"
    (expect (drift-check-tests--calls "(cl-defmethod f ((pkg-x integer)))") :to-equal nil))

  (it "reads the single binding of an old-style when-let"
    (expect (drift-check-tests--calls "(when-let (pkg-x (pkg--a 1)) (pkg--b pkg-x))")
            :to-equal '((pkg--a 1 1) (pkg--b 1 1))))

  (it "skips a bare variable in a let, and reads a boolean binding"
    (expect (drift-check-tests--calls "(let (pkg-x (y (pkg--a 1))) y)")
            :to-equal '((pkg--a 1 1)))
    (expect (drift-check-tests--calls "(when-let* (((pkg--ready-p 1))) t)")
            :to-equal '((pkg--ready-p 1 1))))

  (it "records a cl-flet function and reads its body, not its arglist"
    (let ((text "(cl-flet ((pkg--loc (pkg-arg) (pkg--a pkg-arg))) (pkg--loc 1))"))
      (expect (drift-check-tests--of-kind 'def '(:sym) text) :to-equal '((pkg--loc)))
      (expect (drift-check-tests--calls text) :to-equal '((pkg--a 1 1) (pkg--loc 1 1)))))

  (it "reads the expression of a (FUNC EXP) cl-flet binding"
    (expect (drift-check-tests--of-kind 'ref '(:sym) "(cl-flet ((f #'pkg--x)) nil)")
            :to-equal '((pkg--x))))

  (it "reads the list and result of a dolist, not its variable"
    (expect (drift-check-tests--calls
             "(dolist (pkg-var (pkg--items 1) (pkg--result 2)) (pkg--each pkg-var))")
            :to-equal '((pkg--items 1 1) (pkg--result 1 1) (pkg--each 1 1))))

  (it "reads the body and handlers of a condition-case"
    (expect (drift-check-tests--calls
             "(condition-case pkg-err (pkg--try 1) (error (pkg--handle pkg-err)))")
            :to-equal '((pkg--try 1 1) (pkg--handle 1 1))))

  (it "skips the map! bindings a test rules out, and the values of data keywords"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check-tests--of-kind
               'ref '(:sym :line)
               (concat "(map! :when (modulep! :ui popup) \"x\" #'pkg--gone)\n"
                       "(map! :map pkg-mode-map \"y\" #'pkg--cmd)\n"
                       "(map! :after drift-nowhere \"z\" #'pkg--late)"))
              :to-equal '((pkg--cmd 2)))))

  (it "reads the code after the hook spec of add-hook!"
    (expect (drift-check-tests--of-kind 'ref '(:sym) "(add-hook! 'pkg-hook #'pkg--fn)")
            :to-equal '((pkg--fn))))

  (it "counts the arguments of a funcall of #'fn"
    (expect (drift-check-tests--calls "(funcall #'pkg--fn 1 2 3)") :to-equal '((pkg--fn 3 1))))

  (it "records what a def-like form defines and reads the rest"
    (let ((text "(def-thing pkg-name (pkg--run 1))"))
      (expect (drift-check-tests--of-kind 'def '(:sym) text) :to-equal '((pkg-name)))
      (expect (drift-check-tests--calls text) :to-equal '((pkg--run 1 1)))))

  (it "reads a form whose head is a form"
    (expect (drift-check-tests--calls "((pkg--maker) (pkg--b 1))")
            :to-equal '((pkg--maker 0 1) (pkg--b 1 1))))

  (it "records the functions a cl-defstruct defines"
    (expect (drift-check-tests--of-kind 'def '(:sym) "(cl-defstruct pkg-thing \"Doc.\" a (b 1))")
            :to-equal '((make-pkg-thing) (pkg-thing-p) (copy-pkg-thing)
                        (pkg-thing-a) (pkg-thing-b)))
    (expect (drift-check-tests--of-kind
             'def '(:sym)
             "(cl-defstruct (pkg-rec (:conc-name nil) (:constructor pkg-rec-new)) slot)")
            :to-equal '((make-pkg-rec) (pkg-rec-p) (copy-pkg-rec) (pkg-rec-new) (slot))))

  (it "defines a named define-advice, and only that"
    (expect (drift-check-tests--of-kind
             'def '(:sym :arity)
             "(define-advice pkg-fn (:around (fn x) pkg-label) (funcall fn x))")
            :to-equal '((pkg-fn@pkg-label (2 . 2))))
    (expect (drift-check-tests--of-kind
             'def '(:sym) "(define-advice pkg-fn (:around (fn x)) (funcall fn x))")
            :to-equal nil))

  (it "records no advice-add without a keyword or a function"
    (expect (drift-check-tests--of-kind 'advice '(:fn) "(advice-add 'pkg-t how #'pkg-fn)")
            :to-equal nil)
    (expect (drift-check-tests--of-kind 'advice '(:fn) "(advice-add 'pkg-t :around fn-var)")
            :to-equal nil)))

(describe "drift-check--condition on flags"
  (it "takes a -flag as false when the module has the +flag"
    (let ((drift-check--modules '((:lang org +journal))))
      (expect (drift-check--condition '(modulep! :lang org -journal)) :to-be 'false)))
  (it "negates a true modulep!"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check--condition '(not (modulep! :custom org))) :to-be 'false))))

(describe "drift-check--installed-p"
  (it "takes a feature or a library on load-path as installed"
    (drift-check-tests--with-builds '(("drift-loc/drift-loc.el" . ""))
      (expect (drift-check--installed-p 'drift-loc) :to-be-truthy)
      (expect (drift-check--installed-p ''drift-loc) :to-be-truthy))
    (drift-check-tests--with-feature 'drift-fake-only
      (expect (drift-check--installed-p 'drift-fake-only) :to-be-truthy))
    (expect (drift-check--installed-p 'drift-nowhere) :to-be nil)
    (expect (drift-check--installed-p ''drift-nowhere) :to-be nil))
  (it "reads :or, :and and lists of specs"
    (expect (drift-check--installed-p '(:or drift-nowhere seq)) :to-be-truthy)
    (expect (drift-check--installed-p '(:or drift-nowhere)) :to-be nil)
    (expect (drift-check--installed-p '(:and seq subr-x)) :to-be-truthy)
    (expect (drift-check--installed-p '(:and seq drift-nowhere)) :to-be nil)
    (expect (drift-check--installed-p '(seq drift-nowhere)) :to-be nil))
  (it "takes nil and other specs as installed"
    (expect (drift-check--installed-p nil) :to-be t)
    (expect (drift-check--installed-p "drift-nowhere") :to-be t)))

(describe "drift-check--live-p"
  (it "judges :when, :unless and :after groups"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check--live-p :when '(modulep! :ui popup)) :to-be nil)
      (expect (drift-check--live-p :when '(pkg-x)) :to-be t)
      (expect (drift-check--live-p :unless '(modulep! :custom org)) :to-be nil)
      (expect (drift-check--live-p :unless '(modulep! :ui popup)) :to-be t)
      (expect (drift-check--live-p :after 'drift-nowhere) :to-be nil)
      (expect (drift-check--live-p :after 'seq) :to-be-truthy))))

(describe "drift-check--map-items"
  (it "drops keywords and the data after :map and :desc"
    (expect (drift-check--map-items '(:map pkg-map "x" (pkg-a) :desc "d" "y" (pkg-b) :leader "z"))
            :to-equal '("x" (pkg-a) "y" (pkg-b) "z")))
  (it "drops everything after a dead test"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check--map-items '("a" :when (modulep! :ui popup) "b" (pkg-b)))
              :to-equal '("a")))))

(describe "drift-check--live-clauses"
  (it "stops after the first clause a modulep! test makes true"
    (let ((drift-check--modules '((:custom org))))
      (expect (drift-check--live-clauses '((a 1) ((modulep! :custom org) 2) (t 3)))
              :to-equal '((a 1) ((modulep! :custom org) 2)))
      (expect (drift-check--live-clauses '(((modulep! :ui popup) 0) (b 1)))
              :to-equal '((b 1))))))

;;; Arities

(defun drift-check-tests--arity-p (x)
  "Non-nil when X is an arity (MIN . MAX)."
  (and (consp x) (natnump (car x))
       (or (memq (cdr x) '(many unknown))
           (and (natnump (cdr x)) (<= (car x) (cdr x))))))

(defconst drift-check-tests--arity-gen
  (gen/let [low (gen/choose 0 4)
            span (gen/one-of [(gen/choose 0 3) (gen/return 'many)])]
    (cons low (if (eq span 'many) 'many (+ low span))))
  "Arities with a number or `many' as maximum.")

(s/def :drift/arity drift-check-tests--arity-p)
(s/fdef drift-check-arglist-arity
  :args (s/cat :arglist (s/coll-of symbolp))
  :ret :drift/arity)

(describe "drift-check-arglist-arity properties"
  (it "counts the required and optional arguments of any arglist"
    (tc/checking "arglist arity" (:num-tests 100 :max-size 10)
        [req (gen/choose 0 3) opt (gen/choose 0 3) rest gen/boolean aux gen/boolean]
      (let ((arglist (append (mapcar (lambda (n) (intern (format "r%d" n))) (number-sequence 1 req))
                             (when (< 0 opt) '(&optional))
                             (mapcar (lambda (n) (intern (format "o%d" n))) (number-sequence 1 opt))
                             (when rest '(&rest more))
                             (when aux '(&aux z)))))
        (expect (drift-check-arglist-arity arglist)
                :to-equal (cons req (if rest 'many (+ req opt)))))))
  (it "returns an arity for any list of symbols"
    (stest/checking 'drift-check-arglist-arity '(:spec-test-check/opts (:num-tests 100)))))

(describe "drift-check-accepts-p properties"
  (it "agrees with checking each count in the range"
    (tc/checking "accepts" (:num-tests 100)
        [arity drift-check-tests--arity-gen
         [low span] (gen/tuple (gen/choose 0 5) (gen/one-of [(gen/choose 0 3) (gen/return 'many)]))]
      (let* ((high (if (eq span 'many) 'many (+ low span)))
             (fits (lambda (n) (and (<= (car arity) n)
                                    (or (eq (cdr arity) 'many) (<= n (cdr arity)))))))
        (expect (and (drift-check-accepts-p arity low high) t)
                :to-be (if (eq high 'many)
                           (and (eq (cdr arity) 'many) (<= (car arity) low))
                         (seq-every-p fits (number-sequence low high)))))))
  (it "checks the maximum against the count"
    (expect (drift-check-accepts-p '(1 . 3) 2 2) :to-be-truthy)))

(describe "drift-check-advice-needs maximum"
  (it "adds the original function to the maximum of an :around advice"
    (expect (drift-check-advice-needs :around '(1 . 2)) :to-equal '(2 . 3))))

(describe "drift-check--hull properties"
  (it "takes the widest maximum"
    (expect (drift-check--hull '((1 . 3) (2 . 2))) :to-equal '(1 . 3)))
  (it "accepts every count each arity accepts, and no wider"
    (tc/checking "hull" (:num-tests 100 :max-size 6)
        [arities (gen/not-empty (gen/list drift-check-tests--arity-gen))]
      (let ((hull (drift-check--hull arities)))
        (expect (seq-every-p
                 (lambda (arity)
                   (seq-every-p (lambda (n) (drift-check-accepts-p hull n n))
                                (number-sequence (car arity)
                                                 (if (numberp (cdr arity))
                                                     (cdr arity)
                                                   (+ 3 (car arity))))))
                 arities)
                :to-be-truthy)
        (expect (memq (car hull) (mapcar #'car arities)) :to-be-truthy)
        (expect (memq (cdr hull) (mapcar #'cdr arities)) :to-be-truthy)))))

(defun drift-check-tests--parse-arity (text)
  "The arity TEXT, as `drift-check--arity-string' writes it, stands for."
  (when (string-match "\\`\\([0-9]+\\)\\(?:\\(\\+\\)\\|-\\([0-9]+\\)\\)?\\'" text)
    (let ((low (string-to-number (match-string 1 text))))
      (cons low (cond ((match-string 2 text) 'many)
                      ((match-string 3 text) (string-to-number (match-string 3 text)))
                      (t low))))))

(describe "drift-check--arity-string"
  (it "writes N, N-M and N+"
    (expect (drift-check--arity-string '(2 . 2)) :to-equal "2")
    (expect (drift-check--arity-string '(1 . 3)) :to-equal "1-3")
    (expect (drift-check--arity-string '(2 . many)) :to-equal "2+")
    (expect (drift-check--arity-string '(2 . unknown)) :to-equal "2+"))
  (it "writes text that reads back as the arity"
    (tc/checking "arity text round trip" 100 [arity drift-check-tests--arity-gen]
      (expect (drift-check-tests--parse-arity (drift-check--arity-string arity))
              :to-equal arity))))

(cl-defgeneric drift-check-tests--generic-t (x y))
(cl-generic-define-method 'drift-check-tests--generic-t nil '(x y) t
                          (lambda (_cnm x y &optional z) (list x y z)))
(cl-generic-define-method 'drift-check-tests--generic-t nil '((x integer) y) t
                          (lambda (_cnm x &rest more) (cons x more)))

(cl-defgeneric drift-check-tests--two (x y))
(cl-defmethod drift-check-tests--two ((x integer) y) (list x y))
(cl-defmethod drift-check-tests--two ((x string) y z) (list x y z))

(defmacro drift-check-tests--macro (a &optional _b) a)

(describe "drift-check-method-arities on methods that take the next method"
  (it "leaves the next-method argument out"
    (expect (drift-check-method-arities 'drift-check-tests--generic-t)
            :to-have-same-items-as '((2 . 3) (1 . many)))))

(describe "drift-check-arities"
  (it "takes the arity of a macro's expander"
    (expect (drift-check-arities 'drift-check-tests--macro) :to-equal '((1 . 2)))))

(describe "drift-check--where and drift-check--own-arity"
  (it "writes ? for an unknown line"
    (expect (drift-check--where '(:file "x.el")) :to-equal "x.el:?"))
  (it "takes a known arity from the config's definitions"
    (expect (drift-check--own-arity 'a '((a 1 . 2) (b . t))) :to-equal '(1 . 2))
    (expect (drift-check--own-arity 'b '((a 1 . 2) (b . t))) :to-be nil)))

(describe "drift-check--defs and drift-check--checked"
  (it "maps each definition to its arity, t when unknown"
    (expect (drift-check--defs '((:kind def :sym a :arity (1 . 2)) (:kind def :sym b)
                                 (:kind def) (:kind call :sym c)))
            :to-equal '((a 1 . 2) (b . t))))
  (it "keeps advices, and calls into packages the config does not define"
    (let ((drift-check--packages nil))
      (expect (drift-check--checked '((:kind advice :fn x) (:kind call :sym magit-status)
                                      (:kind call :sym pkg--mine) (:kind ref :sym pkg--other)
                                      (:kind def :sym pkg--d))
                                    '((pkg--mine . t)))
              :to-equal '((:kind advice :fn x) (:kind ref :sym pkg--other))))))

(describe "drift-check--judge-call"
  (it "lets a call through when one method takes it, else names every arity"
    (let ((cache (make-hash-table :test #'eq)))
      (puthash 'drift-check-tests--two 'defined cache)
      (expect (drift-check--judge-call '(:sym drift-check-tests--two :nargs 3 :file "a.el" :line 1)
                                       "/nonexistent/" cache nil)
              :to-be nil)
      (expect (drift-check--judge-call '(:sym drift-check-tests--two :nargs 1 :file "a.el" :line 1)
                                       "/nonexistent/" cache nil)
              :to-match "\\`a\\.el:1: drift-check-tests--two gets 1 args, takes \\(2 or 3\\|3 or 2\\)\\'"))))

(describe "drift-check-run on advices"
  (it "names a lambda that advises a function gone from its package"
    (expect (drift-check-tests--run
             "(advice-add 'drift-fake-removed :before (lambda (&rest _) nil))\n"
             (cons "drift-fake" drift-check-tests--package))
            :to-equal
            '("modules/x/config.el:1: a lambda advises drift-fake-removed, which nothing defines anymore (drift-fake loads without it)")))
  (it "flags an advice function gone from its package"
    (expect (drift-check-tests--run
             "(advice-add 'drift-fake-handle :around #'drift-fake--gone-a)\n"
             (cons "drift-fake" drift-check-tests--package))
            :to-equal
            '("modules/x/config.el:1: nothing defines advice drift-fake--gone-a anymore (drift-fake loads without it)")))
  (it "takes the arity of an advice function from its package"
    (expect (drift-check-tests--run
             (concat "(advice-add 'drift-fake-handle :around #'ignore)\n"
                     "(advice-add 'drift-fake-handle :around #'drift-fake--two)\n")
             (cons "drift-fake" drift-check-tests--package))
            :to-equal
            '("modules/x/config.el:2: advice drift-fake--two takes 2 args, gets 3 from :around drift-fake-handle")))
  (it "needs an advice to take every count its target can get"
    (expect (drift-check-tests--run
             (concat "(defadvice! drift-fake-one-a (a) :before #'drift-fake-opt a)\n"
                     "(defadvice! drift-fake-two-a (a b) :before #'drift-fake-opt a)\n")
             (cons "drift-fake" drift-check-tests--package))
            :to-equal
            '("modules/x/config.el:1: advice drift-fake-one-a takes 1 args, gets 1-2 from :before drift-fake-opt"
              "modules/x/config.el:2: advice drift-fake-two-a takes 2 args, gets 1-2 from :before drift-fake-opt"))))

(describe "drift-check-modules on other setq forms"
  (it "takes the setq of doom-modules-enabled, evaluated lexically"
    (let ((root (drift-check-tests--tree
                 `(("init.el" . ,(concat "(setq other-var '((:ui popup)))\n"
                                         "(setq doom-modules-enabled\n"
                                         "      (let ((m '((:custom org))))\n"
                                         "        (funcall (let ((n m)) (lambda () n)))))\n"))))))
      (unwind-protect
          (expect (drift-check-modules root) :to-equal '((:custom org)))
        (delete-directory root t)))))

(describe "drift-check-config-files"
  (it "lists the tracked and untracked elisp files, without tests and deleted files"
    (assume (executable-find "git") "needs git")
    (let ((root (drift-check-tests--tree '(("a.el" . "") ("sub/c.el" . "")
                                           ("tests/b-tests.el" . "") ("d.txt" . "")
                                           ("ignored.el" . "") (".gitignore" . "ignored.el\n")
                                           ("gone.el" . "")))))
      (unwind-protect
          (let ((default-directory root))
            (process-lines "git" "init" "-q")
            (process-lines "git" "add" "gone.el" "a.el")
            (delete-file (expand-file-name "gone.el" root))
            (expect (drift-check-config-files root) :to-have-same-items-as '("a.el" "sub/c.el")))
        (delete-directory root t)))))

;;; Loading

(describe "drift-check-use-builds"
  (it "orders the packages longest first and loads their autoloads"
    (drift-check-tests--with-builds '(("drift-ub/drift-ub.el" . "")
                                      ("drift-ub-extra/drift-ub-extra.el" . "")
                                      ("drift-ub-extra/drift-ub-extra-autoloads.el"
                                       . "(defvar drift-ub-autoloaded t)\n"))
      (let ((autoloads (expand-file-name "drift-ub-extra/drift-ub-extra-autoloads.el" builds)))
        (drift-check-use-builds builds)
        (expect drift-check--packages :to-equal '("drift-ub-extra" "drift-ub"))
        (expect (drift-check--package-of 'drift-ub-extra-fn) :to-equal "drift-ub-extra")
        (expect (hash-table-keys drift-check--loaded) :to-equal (list autoloads))
        (expect (gethash autoloads drift-check--loaded) :to-be t)
        (expect (bound-and-true-p drift-ub-autoloaded) :to-be t)))))

(defun drift-check-tests--needy (name deps)
  "Files of a library NAME that reads the variable of each of DEPS, and of DEPS."
  (cons (cons (format "%s/%s.el" name name)
              (concat (mapconcat (lambda (dep) (format "(ignore %s-value)\n" dep)) deps "")
                      (format "(provide '%s)\n" name)))
        (mapcar (lambda (dep)
                  (cons (format "%s/%s.el" dep dep)
                        (format "(defvar %s-value 1)\n(provide '%s)\n" dep dep)))
                deps)))

(describe "drift-check--try-load"
  (it "loads a library, or returns the error"
    (drift-check-tests--with-builds '(("drift-tl/drift-tl.el" . "(provide 'drift-tl)\n"))
      (expect (drift-check--try-load "drift-tl" 0) :to-be t)
      (expect (car (drift-check--try-load "drift-tl-missing" 0)) :to-be 'file-missing)))
  (it "skips a library whose feature is present"
    (drift-check-tests--with-builds '(("drift-tf/drift-tf.el" . "(error \"loaded\")\n"))
      (drift-check-tests--with-feature 'drift-tf
        (expect (drift-check--try-load "drift-tf" 0) :to-be t))))
  (it "loads what a void symbol points at, up to TRIES times"
    (drift-check-tests--with-builds (drift-check-tests--needy "drift-n1" '("drift-da"))
      (expect (drift-check--try-load "drift-n1" 0) :to-equal '(void-variable drift-da-value))
      (expect (drift-check--try-load "drift-n1" 1) :to-be t))
    (drift-check-tests--with-builds (drift-check-tests--needy "drift-n2" '("drift-db" "drift-dc"))
      (expect (drift-check--try-load "drift-n2" 1) :to-equal '(void-variable drift-dc-value)))))

(defvar drift-check-tests--self-loads 0
  "How many times the library that needs itself got loaded.")

(describe "drift-check--load"
  (it "gives a library three more tries"
    (drift-check-tests--with-builds
        (drift-check-tests--needy "drift-n4" '("drift-e1" "drift-e2" "drift-e3" "drift-e4"))
      (drift-check--load "drift-n4")
      (expect (gethash "drift-n4" drift-check--loaded) :to-equal '(void-variable drift-e4-value)))
    (drift-check-tests--with-builds
        (drift-check-tests--needy "drift-n3" '("drift-f1" "drift-f2" "drift-f3"))
      (drift-check--load "drift-n3")
      (expect (gethash "drift-n3" drift-check--loaded) :to-be t)))
  (it "loads a library that needs itself once"
    (drift-check-tests--with-builds
        '(("drift-self/drift-self.el"
           . "(setq drift-check-tests--self-loads (1+ drift-check-tests--self-loads))\n(ignore drift-self-value)\n(defvar drift-self-value 1)\n"))
      (let ((drift-check-tests--self-loads 0))
        (drift-check--load "drift-self")
        (expect (gethash "drift-self" drift-check--loaded) :to-equal '(void-variable drift-self-value))
        (expect drift-check-tests--self-loads :to-be 1)))))

(describe "drift-check--provide"
  (it "returns the library that binds the symbol"
    (drift-check-tests--with-builds '(("drift-pv/drift-pv.el" . "(defvar drift-pv-value 1)\n")
                                      ("drift-pf/drift-pf.el" . "(defun drift-pf-fn () 1)\n"))
      (expect (drift-check--provide 'drift-pv-nothing) :to-be nil)
      (expect (drift-check--provide 'drift-pv-value) :to-equal "drift-pv")
      (expect (drift-check--provide 'drift-pf-fn) :to-equal "drift-pf"))))

(describe "drift-check--defined-p"
  (it "loads an autoload and records the error when it defines nothing"
    (drift-check-tests--with-builds '(("drift-au/drift-au.el" . "(defun drift-au-fn () 1)\n"))
      (unwind-protect
          (progn
            (autoload 'drift-au-fn "drift-au")
            (autoload 'drift-au-liar "drift-au")
            (expect (drift-check--defined-p 'drift-au-fn) :to-be t)
            (expect (drift-check--defined-p 'drift-au-liar) :to-be nil)
            (expect (car (gethash "drift-au" drift-check--loaded)) :to-be 'error))
        (fmakunbound 'drift-au-fn)
        (fmakunbound 'drift-au-liar))))
  (it "is nil for an unbound name"
    (expect (drift-check--defined-p 'drift-check-tests--unbound) :to-be nil)))

(describe "drift-check--libraries"
  (it "takes the libraries each leading part of the name matches, longest first"
    (drift-check-tests--with-builds '(("d/drift-lib.el" . "") ("d/drift-lib-a.el" . "")
                                      ("d/drift-odd-.el" . "") ("d/drift-odd.el" . ""))
      (expect (drift-check--libraries 'drift-lib-a-b) :to-equal '("drift-lib-a" "drift-lib"))
      (expect (drift-check--libraries 'drift-odd--x) :to-equal '("drift-odd"))))
  (it "skips the empty name a leading dash makes"
    (expect (drift-check--libraries '-drift-nothing) :to-be nil)))

(describe "drift-check--package-dir and drift-check--package-files"
  (it "finds the build directory of a library under BUILDS only"
    (drift-check-tests--with-builds '(("drift-pd/drift-pd.el" . ""))
      (expect (drift-check--package-dir "drift-pd" builds)
              :to-equal (file-name-as-directory (expand-file-name "drift-pd" builds)))
      (expect (drift-check--package-dir "seq" builds) :to-be nil)))
  (it "lists the libraries of a directory, without autoloads and pkg files"
    (let ((dir (drift-check-tests--tree '(("a.el" . "") ("a.elc" . "") ("b.el" . "")
                                          ("x-autoloads.el" . "") ("x-pkg.el" . "")
                                          ("c.txt" . "")))))
      (unwind-protect
          (expect (drift-check--package-files dir)
                  :to-equal (list (expand-file-name "a" dir) (expand-file-name "b" dir)))
        (delete-directory dir t)))))

(describe "drift-check--mentions"
  (it "finds the elisp files, compressed too, that mention the symbol as a word"
    (assume (and (executable-find "rg") (executable-find "gzip")) "needs rg and gzip")
    (let ((dir (drift-check-tests--tree '(("a.el" . "(drift-ment-sym)")
                                          ("b.el" . "(drift-ment-symbol)")
                                          ("c.txt" . "(drift-ment-sym)")
                                          ("sub/d.el" . "(drift-ment-sym)")))))
      (unwind-protect
          (progn
            (call-process "gzip" nil nil nil (expand-file-name "sub/d.el" dir))
            (expect (sort (drift-check--mentions 'drift-ment-sym (list dir)) #'string<)
                    :to-equal (list (expand-file-name "a" dir) (expand-file-name "sub/d" dir))))
        (delete-directory dir t))))
  (it "is nil without rg"
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (expect (drift-check--mentions 'drift-ment-sym (list temporary-file-directory)) :to-be nil))))

(defconst drift-check-tests--candidate-files
  '(("pkgs/drift-cand/drift-cand.el" . "(provide 'drift-cand)\n")
    ("pkgs/drift-cand/drift-cand-util.el" . "(defvar drift-cand-util-ref 'drift-cand-thing)\n")
    ("pkgs/drift-cand/drift-cand-other.el" . ";; drift-zz-orphan\n")
    ("pkgs/drift-bad/drift-bad.el" . "(error \"broken\")\n")
    ("pkgs/drift-host/drift-host.el" . "(defun drift-cand-guest () nil)\n")
    ("emacs/emacs-mention.el" . "drift-zz-orphan drift-ext-thing\n")
    ("ext/drift-ext.el" . "(provide 'drift-ext)\n"))
  "Packages for the lookups: the builds are pkgs/, drift-ext lies outside them.")

(defmacro drift-check-tests--with-candidates (&rest body)
  "Run BODY over `drift-check-tests--candidate-files', `lisp-directory' at emacs/."
  `(drift-check-tests--with-builds drift-check-tests--candidate-files
     (let* ((lisp-directory (expand-file-name "emacs/" builds))
            (builds (expand-file-name "pkgs/" builds))
            (load-path (append (directory-files builds t directory-files-no-dot-files-regexp)
                               load-path)))
       ,@body)))

(defun drift-check-tests--no-rg ()
  "An `executable-find' that finds everything but rg."
  (let ((real (symbol-function 'executable-find)))
    (lambda (command &rest args)
      (unless (equal command "rg") (apply real command args)))))

(describe "drift-check--candidates"
  (it "takes the libraries the name points at, then the package files that mention it"
    (assume (executable-find "rg") "needs rg")
    (drift-check-tests--with-candidates
     (expect (drift-check--candidates 'drift-cand-thing builds)
             :to-equal (list "drift-cand" (expand-file-name "drift-cand/drift-cand-util" builds)))))
  (it "takes every file of the package without rg"
    (drift-check-tests--with-candidates
     (cl-letf (((symbol-function 'executable-find) (drift-check-tests--no-rg)))
       (expect (drift-check--candidates 'drift-cand-thing builds)
               :to-equal (cons "drift-cand"
                               (mapcar (lambda (name) (expand-file-name name (expand-file-name "drift-cand" builds)))
                                       '("drift-cand-other" "drift-cand-util" "drift-cand")))))))
  (it "searches the builds and Emacs for a name no library matches"
    (assume (executable-find "rg") "needs rg")
    (drift-check-tests--with-candidates
     (expect (drift-check--candidates 'drift-zz-orphan builds)
             :to-have-same-items-as
             (list (expand-file-name "drift-cand/drift-cand-other" builds)
                   (expand-file-name "emacs-mention" lisp-directory)))))
  (it "searches Emacs for a library outside the builds"
    (assume (executable-find "rg") "needs rg")
    (drift-check-tests--with-candidates
     (expect (drift-check--candidates 'drift-ext-thing builds)
             :to-equal (list "drift-ext" (expand-file-name "emacs-mention" lisp-directory))))))

(describe "drift-check-resolve"
  (it "tells defined, missing, unloadable and unknown apart"
    (assume (executable-find "rg") "needs rg")
    (drift-check-tests--with-candidates
     (expect (drift-check-resolve 'drift-cand-guest builds) :to-be 'defined)
     (expect (drift-check-resolve 'drift-cand-gone builds) :to-be 'missing)
     (expect (drift-check-resolve 'drift-bad-fn builds) :to-be 'unloadable)
     (expect (drift-check-resolve 'drift-qq-none builds) :to-be 'unknown)
     (expect (drift-check-resolve 'drift-ext-gone builds) :to-be 'missing)))
  (it "without rg, trusts only a search of the package's own files"
    (drift-check-tests--with-candidates
     (cl-letf (((symbol-function 'executable-find) (drift-check-tests--no-rg)))
       (expect (drift-check-resolve 'drift-cand-gone builds) :to-be 'missing)
       (expect (drift-check-resolve 'drift-ext-gone builds) :to-be 'unknown)))))

;;; Records

(s/def :drift/kind '(call ref def advice guard note))
(s/def :drift/file stringp)
(s/def :drift/line (s/nilable natnump))
(s/def :drift/pos (s/nilable natnump))
(s/def :drift/sym symbolp)
(s/def :drift/fn symbolp)
(s/def :drift/target symbolp)
(s/def :drift/how keywordp)
(s/def :drift/nargs natnump)
(s/def :drift/text stringp)
(s/def :drift/record-arity (s/nilable :drift/arity))
(s/def :drift/record
  (s/keys :req-un [:drift/kind :drift/file]
          :opt-un [:drift/line :drift/pos :drift/sym :drift/fn :drift/target :drift/how
                   :drift/nargs :drift/text]))

(describe "drift-check-scan-file records"
  (it "conform to the record spec"
    (mapc (lambda (record)
            (expect record :to-conform-to :drift/record)
            (expect (plist-get record :arity) :to-conform-to :drift/record-arity))
          (append (drift-check-tests--scan drift-check-tests--stale-config)
                  (drift-check-tests--scan "(pkg--a))")
                  (drift-check-tests--scan "(cl-defstruct pkg-s a)\n(fset 'x #'pkg--y)")))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
