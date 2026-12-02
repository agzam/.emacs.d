;;; tests/scripts/drift-check-tests.el --- config-against-packages drift specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "scripts/drift-check.el")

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
         (load-path load-path)
         (drift-check--packages nil)
         (drift-check--loaded (make-hash-table :test #'equal)))
    (unwind-protect
        (nth 1 (drift-check-run root builds '("modules/x/config.el")))
      (delete-directory builds t)
      (delete-directory root t))))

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
            :to-match "^DRIFT: 1 finding(s)\n  a\\.el:1: x gets 3 args, takes 2$")))
