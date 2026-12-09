;;; tests/lisp/doom-compat-tests.el --- doom-compat layer specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(describe "the sandbox (helper self-check)"
  (it "keeps every doom dir inside the test sandbox"
    (dolist (dir (list doom-local-dir doom-data-dir doom-state-dir doom-cache-dir))
      (expect (file-in-directory-p dir test-sandbox-dir) :to-be-truthy))))

(describe "file quarantine"
  (it "keeps state files under doom-local-dir (the git-ignored .local/)"
    (dolist (var '(savehist-file save-place-file recentf-save-file
                   bookmark-default-file project-list-file
                   multisession-directory
                   transient-history-file auto-save-list-file-prefix
                   url-cache-directory eshell-directory-name
                   request-storage-directory hintsight-word-file))
      (expect (file-in-directory-p (symbol-value var) doom-local-dir)
              :to-be-truthy)))
  (it "points state files at the quarantine dirs"
    (expect (file-in-directory-p savehist-file doom-state-dir) :to-be-truthy)
    (expect (file-in-directory-p save-place-file doom-state-dir) :to-be-truthy)
    (expect (file-in-directory-p multisession-directory doom-state-dir)
            :to-be-truthy)
    (expect (file-in-directory-p tramp-persistency-file-name doom-cache-dir)
            :to-be-truthy)
    (expect (file-in-directory-p url-configuration-directory doom-data-dir)
            :to-be-truthy)
    (expect (file-in-directory-p hintsight-word-file doom-data-dir) :to-be-truthy))
  (it "redirects package build artifacts (request jar, tree-sitter grammars)"
    ;; request derives its curl cookie jar from request-storage-directory;
    ;; treesit installs .dylib grammars into treesit-extra-load-path's first
    ;; writable entry.  Both defaulted inside user-emacs-directory.
    (expect (file-in-directory-p request-storage-directory doom-cache-dir)
            :to-be-truthy)
    (expect (car treesit-extra-load-path) :to-be-truthy)
    (expect (file-in-directory-p (car treesit-extra-load-path) doom-cache-dir)
            :to-be-truthy)
    ;; raw treesit-install-language-grammar ignores treesit-extra-load-path;
    ;; its non-interactive default out-dir is the car of this history list.
    (expect (car treesit--install-language-grammar-out-dir-history)
            :to-equal (car treesit-extra-load-path)))
  (it "keeps slacko's workspace emoji images in the cache dir"
    (expect (file-in-directory-p slacko-emoji-cache-directory doom-cache-dir)
            :to-be-truthy))
  ;; its default, user-emacs-directory, put agent/ at the config root
  (it "keeps shell-maker's prompt histories in the state dir"
    (expect (file-in-directory-p shell-maker-root-path doom-state-dir)
            :to-be-truthy)))

(describe "switch-frame hook machinery"
  (it "defines the debounced trigger and its hook"
    (expect (boundp 'doom-switch-frame-hook) :to-be-truthy)
    (expect (numberp doom-switch-frame-hook-debounce-delay) :to-be-truthy)
    (expect (fboundp 'doom-run-switch-frame-hooks-fn) :to-be-truthy)
    (expect (fboundp 'doom--run-switch-frame-hooks-fn) :to-be-truthy)))

(describe "modulep!"
  (it "matches an enabled module"
    (let ((doom-modules-enabled '((:custom general))))
      (expect (modulep! :custom general) :to-be-truthy)))
  (it "is nil for absent modules"
    (let ((doom-modules-enabled '((:custom general))))
      (expect (modulep! :custom completion) :to-be nil)))
  (it "checks flags against the registry entry"
    (let ((doom-modules-enabled '((:editor evil +everywhere))))
      (expect (modulep! :editor evil +everywhere) :to-be-truthy)
      (expect (modulep! :editor evil +nonexistent) :to-be nil))))

(describe "after!"
  (it "defers the body until the feature is provided"
    (put 'after-defer-probe 'ran nil)
    (after! after-defer-probe-feature
      (put 'after-defer-probe 'ran t))
    (expect (get 'after-defer-probe 'ran) :to-be nil)
    (provide 'after-defer-probe-feature)
    (expect (get 'after-defer-probe 'ran) :to-be-truthy))
  (it "runs the body immediately for already-loaded features"
    (put 'after-now-probe 'ran nil)
    (after! cl-lib
      (put 'after-now-probe 'ran t))
    (expect (get 'after-now-probe 'ran) :to-be-truthy)))

(defvar probe-hook-log nil)
(defvar probe-hook-a nil)
(defvar probe-hook-b nil)
(defvar probe-transient-hook nil)
(defvar probe-transient-count 0)
(defvar probe-setq-hook nil)
(defvar probe-local-var 'global)

(describe "add-hook! / remove-hook!"
  (before-each
    (setq probe-hook-log nil
          probe-hook-a nil
          probe-hook-b nil))
  (it "adds a named function to multiple hooks"
    (add-hook! '(probe-hook-a probe-hook-b)
      (defun probe-hook-fn ()
        (push 'ran probe-hook-log)))
    (expect (memq 'probe-hook-fn probe-hook-a) :to-be-truthy)
    (expect (memq 'probe-hook-fn probe-hook-b) :to-be-truthy)
    (run-hooks 'probe-hook-a 'probe-hook-b)
    (expect probe-hook-log :to-equal '(ran ran)))
  (it "appends with :append"
    (add-hook 'probe-hook-a #'ignore)
    (add-hook! 'probe-hook-a :append
      (defun probe-hook-last-fn () nil))
    (expect (car (last probe-hook-a)) :to-be 'probe-hook-last-fn))
  (it "remove-hook! removes what add-hook! added"
    (add-hook! 'probe-hook-a #'probe-hook-fn)
    (remove-hook! 'probe-hook-a #'probe-hook-fn)
    (expect (memq 'probe-hook-fn probe-hook-a) :to-be nil)))

(describe "add-transient-hook!"
  (it "runs once, then removes itself"
    (setq probe-transient-count 0
          probe-transient-hook nil)
    (add-transient-hook! 'probe-transient-hook
      (cl-incf probe-transient-count))
    (run-hooks 'probe-transient-hook)
    (expect probe-transient-count :to-equal 1)
    (expect probe-transient-hook :to-equal nil)
    (run-hooks 'probe-transient-hook)
    (expect probe-transient-count :to-equal 1)))

(describe "setq-hook!"
  (it "sets buffer-local values when the hook fires, leaving globals alone"
    (setq-hook! 'probe-setq-hook probe-local-var 'hooked)
    (with-temp-buffer
      (run-hooks 'probe-setq-hook)
      (expect probe-local-var :to-be 'hooked)
      (expect (local-variable-p 'probe-local-var) :to-be-truthy))
    (expect (default-value 'probe-local-var) :to-be 'global))
  (it "unsetq-hook! detaches the setter"
    (setq-hook! 'probe-setq-hook probe-local-var 'hooked)
    (unsetq-hook! 'probe-setq-hook probe-local-var)
    (with-temp-buffer
      (run-hooks 'probe-setq-hook)
      (expect (local-variable-p 'probe-local-var) :to-be nil))))

(describe "defadvice! / undefadvice!"
  (it "defines the advice function and installs it"
    (defun probe-advice-target () 'original)
    (defadvice! probe-advice-a (&rest _)
      :override #'probe-advice-target
      'advised)
    (expect (probe-advice-target) :to-be 'advised)
    (undefadvice! probe-advice-a (&rest _)
      :override #'probe-advice-target)
    (expect (probe-advice-target) :to-be 'original)))

(describe "doom-glob"
  (it "expands globs and returns nil for no matches"
    (let ((dir (expand-file-name "glob-probe/" test-sandbox-dir)))
      (make-directory dir t)
      (dolist (f '("a.el" "b.el" "c.txt"))
        (with-temp-file (expand-file-name f dir)))
      (expect (length (doom-glob dir "*.el")) :to-equal 2)
      (expect (doom-glob dir "*.nothing") :to-be nil)))
  (it "returns only directories for trailing-slash globs"
    (let ((dir (expand-file-name "glob-dirs-probe/" test-sandbox-dir)))
      (make-directory (expand-file-name "sub" dir) t)
      (with-temp-file (expand-file-name "file.el" dir))
      (expect (mapcar #'file-name-nondirectory (doom-glob dir "*/"))
              :to-equal '("sub")))))

(describe "letf!"
  (it "temporarily shadows a function, restoring it afterwards"
    (defun letf-probe () 'original)
    (expect (letf! ((defun letf-probe () 'shadowed))
              (letf-probe))
            :to-be 'shadowed)
    (expect (letf-probe) :to-be 'original)))

(describe "quiet!"
  (it "neuters message but passes the body value through"
    (expect (quiet! (message "must not escape") 'passed-through)
            :to-be 'passed-through)
    (expect (quiet! (message "returns nil under quiet")) :to-be nil)))

(defconst doom-compat-tests--quotable
  (gen/one-of (list gen/small-integer gen/string-alphanumeric
                    (gen/elements '(foo :key nil t (a b) [1 2] (car x)))))
  "Forms that are not themselves quoted.")

(describe "doom-unquote"
  (it "strips any stack of quote and function wrappers"
    (tc/checking "unquote" (:num-tests 100 :max-size 20)
        [x doom-compat-tests--quotable
         layers (gen/list (gen/elements '(quote function)))]
      (expect (doom-unquote (seq-reduce (lambda (form q) (list q form)) layers x))
              :to-equal x)))
  (it "leaves a form whose cdr starts with quote alone"
    (expect (doom-unquote '(foo quote bar)) :to-equal '(foo quote bar))))

(describe "doom-keyword-intern / doom-keyword-name"
  (it "round-trips a string through a keyword"
    (tc/checking "keyword round trip" (:num-tests 100 :max-size 20)
        [str gen/string-alphanumeric]
      (let ((kw (doom-keyword-intern str)))
        (expect (keywordp kw) :to-be-truthy)
        (expect (symbol-name kw) :to-equal (concat ":" str))
        (expect (doom-keyword-name kw) :to-equal str))))
  (it "rejects the wrong argument types"
    (expect (doom-keyword-intern 'foo) :to-throw 'wrong-type-argument)
    (expect (doom-keyword-name 'foo) :to-throw 'wrong-type-argument)
    (expect (doom-keyword-name "foo") :to-throw 'wrong-type-argument)))

(describe "doom-rpartial"
  (it "appends the fixed arguments after the call's own"
    (tc/checking "rpartial" (:num-tests 100 :max-size 20)
        [pre (gen/list gen/small-integer)
         post (gen/list gen/small-integer)]
      (expect (apply (apply #'doom-rpartial #'list post) pre)
              :to-equal (append pre post)))))

(describe "doom--resolve-hook-forms"
  (it "turns every unquoted mode into its hook"
    (tc/checking "mode hooks" (:num-tests 100 :max-size 20)
        [names (gen/list (gen/not-empty gen/string-alphanumeric))]
      (let ((hooks (doom--resolve-hook-forms (mapcar #'intern names))))
        (expect (length hooks) :to-equal (length names))
        (expect (mapcar (lambda (h) (string-remove-suffix "-hook" (symbol-name h))) hooks)
                :to-equal names)
        (expect (seq-every-p (lambda (h) (string-suffix-p "-hook" (symbol-name h))) hooks)
                :to-be-truthy))))
  (it "keeps quoted hooks and a quoted list as written"
    (expect (doom--resolve-hook-forms 'text-mode) :to-equal '(text-mode-hook))
    (expect (doom--resolve-hook-forms '(text-mode 'after-save-hook))
            :to-equal '(text-mode-hook after-save-hook))
    (expect (doom--resolve-hook-forms ''(a-hook b-hook)) :to-equal '(a-hook b-hook))
    (expect (doom--resolve-hook-forms ''a-hook) :to-equal '(a-hook))))

(describe "doom--setq-hook-fns"
  (it "pairs each var and value with each hook and names a setter"
    (expect (doom--setq-hook-fns '(a-mode b-mode) '(x 1 y 2))
            :to-equal '((x 1 a-mode-hook doom--setq-x-for-a-mode-h)
                        (y 2 a-mode-hook doom--setq-y-for-a-mode-h)
                        (x 1 b-mode-hook doom--setq-x-for-b-mode-h)
                        (y 2 b-mode-hook doom--setq-y-for-b-mode-h))))
  (it "takes bare vars with SINGLES, even an odd number"
    (expect (doom--setq-hook-fns ''some-hook '(x y z) t)
            :to-equal '((x nil some-hook doom--setq-x-for-some-h)
                        (y nil some-hook doom--setq-y-for-some-h)
                        (z nil some-hook doom--setq-z-for-some-h))))
  (it "rejects an odd var/value list"
    (expect (doom--setq-hook-fns 'a-mode '(x 1 y)) :to-throw 'wrong-number-of-arguments))
  (it "is what setq-hook! expands into"
    (let ((form (macroexpand-1 '(setq-hook! 'probe-setq-hook probe-local-var 'hooked))))
      (expect (format "%S" form) :to-match "doom--setq-probe-local-var-for-probe-setq-h"))))

(describe "doom--fn-crawl"
  (it "records each placeholder at its position, through lists and vectors"
    (let ((argv (make-vector 10 nil)))
      (doom--fn-crawl '(a %2 [b (%9)] %* (fn! %5)) argv)
      (expect argv :to-equal [%* nil %2 nil nil nil nil nil nil %9])))
  (it "accepts % and %1 alone, not together"
    (let ((argv (make-vector 10 nil)))
      (doom--fn-crawl '(% %) argv)
      (expect (aref argv 1) :to-be '%))
    (expect (doom--fn-crawl '(% %1) (make-vector 10 nil)) :to-throw 'error))
  (it "gives fn! one argument per placeholder up to the highest"
    (tc/checking "fn! arglist" (:num-tests 100 :max-size 20)
        [used (gen/set (gen/choose 1 9))
         rest gen/boolean]
      (let* ((used (sort used #'<))
             (syms (mapcar (lambda (i) (intern (format "%%%d" i))) used))
             (form (macroexpand-1 `(fn! (list ,@syms ,@(and rest '(%*))))))
             (top (if used (car (last used)) 0))
             (fixed (mapcar (lambda (i) (if (memq i used)
                                            (intern (format "%%%d" i))
                                          (intern (format "_%%%d" i))))
                            (number-sequence 1 top))))
        (expect (car form) :to-be 'lambda)
        (expect (cadr form) :to-equal (append fixed (and rest '(&rest %*))))
        (expect (apply (eval form t) (append (number-sequence 1 top) (and rest '(x y))))
                :to-equal (append used (and rest '((x y)))))))))

(defvar doom-compat-tests--emulation-alist nil)

(describe "doom-lookup-key"
  (it "returns the first binding among explicit keymaps"
    (let ((a (make-sparse-keymap))
          (b (make-sparse-keymap)))
      (define-key b "z" #'forward-char)
      (define-key a "y" #'backward-char)
      (expect (doom-lookup-key "z" a b) :to-be 'forward-char)
      (expect (doom-lookup-key "q" a b) :to-be nil)))
  (it "skips a map that lacks the prefix of a longer key"
    (let ((emulation-mode-map-alists nil)
          (minor-mode-overriding-map-alist nil)
          (minor-mode-map-alist nil))
      (with-temp-buffer
        (use-local-map (make-sparse-keymap))
        (expect (doom-lookup-key (kbd "C-x C-f")) :to-be 'find-file)))
    (expect (doom-lookup-key (kbd "C-x C-f") (make-sparse-keymap) global-map)
            :to-be 'find-file))

  (it "searches the active maps, emulation maps first"
    (let* ((emul (make-sparse-keymap))
           (local (make-sparse-keymap))
           (doom-compat-tests--emulation-alist `((t . ,emul)))
           (emulation-mode-map-alists '(doom-compat-tests--emulation-alist
                                        unbound-emulation-alist-probe)))
      (define-key emul (kbd "C-c q") #'forward-char)
      (define-key local (kbd "C-c q") #'backward-char)
      (define-key local (kbd "C-c w") #'backward-word)
      (with-temp-buffer
        (use-local-map local)
        (expect (doom-lookup-key (kbd "C-c q")) :to-be 'forward-char)
        (expect (doom-lookup-key (kbd "C-c w")) :to-be 'backward-word)
        (expect (doom-lookup-key (kbd "C-x C-f")) :to-be 'find-file))))
  (it "reads an emulation alist given directly, and the minor mode maps"
    (let* ((emul (make-sparse-keymap))
           (over (make-sparse-keymap))
           (minor (make-sparse-keymap))
           (emulation-mode-map-alists `(((t . ,emul))))
           (minor-mode-overriding-map-alist `((t . ,over)))
           (minor-mode-map-alist `((t . ,minor))))
      (define-key emul (kbd "C-c e") #'forward-char)
      (define-key over (kbd "C-c o") #'backward-char)
      (define-key minor (kbd "C-c m") #'forward-word)
      (with-temp-buffer
        (expect (doom-lookup-key (kbd "C-c e")) :to-be 'forward-char)
        (expect (doom-lookup-key (kbd "C-c o")) :to-be 'backward-char)
        (expect (doom-lookup-key (kbd "C-c m")) :to-be 'forward-word)))))

(defvar doom-compat-tests--hook nil)
(defvar doom-compat-tests--target nil)
(defvar doom-compat-tests--trigger nil)
(defvar elpaca-after-init-time)
(defvar server-after-make-frame-hook)

(describe "doom-run-hooks"
  (it "warns about a failing hook and goes on to the next"
    (let* ((warnings nil)
           (debug-on-error nil)
           (ran nil)
           (doom-compat-tests--hook (list (lambda () (error "boom"))))
           (doom-compat-tests--target (list (lambda () (setq ran t)))))
      (cl-letf (((symbol-function 'lwarn)
                 (lambda (type level fmt &rest args)
                   (push (list type level (apply #'format fmt args)) warnings))))
        (doom-run-hooks 'doom-compat-tests--hook 'doom-compat-tests--target))
      (expect ran :to-be t)
      (expect warnings
              :to-equal '((doom-compat-tests--hook
                           :error
                           "Error running hook doom-compat-tests--hook because: (error boom)"))))))

(describe "doom-run-hook-on"
  (it "runs the target once, after init, then empties it"
    (let* ((runs 0)
           (doom-compat-tests--trigger nil)
           (doom-compat-tests--target (list (lambda () (setq runs (1+ runs)))))
           (elpaca-after-init-time nil))
      (cl-letf (((symbol-function 'daemonp) #'ignore))
        (doom-run-hook-on 'doom-compat-tests--target '(doom-compat-tests--trigger))
        (expect (length doom-compat-tests--trigger) :to-equal 1)
        (run-hooks 'doom-compat-tests--trigger)
        (expect runs :to-equal 0)
        (setq elpaca-after-init-time (current-time))
        (run-hooks 'doom-compat-tests--trigger)
        (expect runs :to-equal 1)
        (expect doom-compat-tests--target :to-be nil)
        (setq doom-compat-tests--target (list (lambda () (setq runs (1+ runs)))))
        (run-hooks 'doom-compat-tests--trigger)
        (expect runs :to-equal 1))))
  (it "hooks a named trigger function at depth -101"
    (let* ((first (lambda () nil))
           (doom-compat-tests--trigger nil)
           (doom-compat-tests--target nil))
      (put 'doom-compat-tests--trigger 'hook--depth-alist nil)
      (add-hook 'doom-compat-tests--trigger first -101)
      (cl-letf (((symbol-function 'daemonp) #'ignore))
        (doom-run-hook-on 'doom-compat-tests--target '(doom-compat-tests--trigger)))
      (expect (length doom-compat-tests--trigger) :to-equal 2)
      (expect (cadr doom-compat-tests--trigger) :to-be first)
      (expect (symbol-name (car doom-compat-tests--trigger))
              :to-equal "chain-doom-compat-tests--target-to-doom-compat-tests--trigger-h")
      (put 'doom-compat-tests--trigger 'hook--depth-alist nil)))

  (it "waits for the predicate"
    (let* ((runs 0)
           (ok nil)
           (doom-compat-tests--trigger nil)
           (doom-compat-tests--target (list (lambda () (setq runs (1+ runs)))))
           (elpaca-after-init-time (current-time)))
      (cl-letf (((symbol-function 'daemonp) #'ignore))
        (doom-run-hook-on 'doom-compat-tests--target '(doom-compat-tests--trigger)
                          (lambda () ok))
        (run-hooks 'doom-compat-tests--trigger)
        (expect runs :to-equal 0)
        (setq ok t)
        (run-hooks 'doom-compat-tests--trigger)
        (expect runs :to-equal 1))))
  (it "outside a daemon, skips a call while the trigger hook is empty"
    (let* ((runs 0)
           (doom-compat-tests--trigger nil)
           (doom-compat-tests--target (list (lambda () (setq runs (1+ runs)))))
           (elpaca-after-init-time (current-time)))
      (cl-letf (((symbol-function 'daemonp) #'ignore))
        (doom-run-hook-on 'doom-compat-tests--target '(doom-compat-tests--trigger))
        (let ((fn (car doom-compat-tests--trigger)))
          (setq doom-compat-tests--trigger nil)
          (funcall fn)
          (expect runs :to-equal 0)))))
  (it "in a daemon, also triggers on new frames and on an empty trigger hook"
    (let* ((runs 0)
           (doom-compat-tests--trigger nil)
           (server-after-make-frame-hook nil)
           (doom-compat-tests--target (list (lambda () (setq runs (1+ runs)))))
           (elpaca-after-init-time (current-time)))
      (cl-letf (((symbol-function 'daemonp) (lambda () t)))
        (doom-run-hook-on 'doom-compat-tests--target '(doom-compat-tests--trigger))
        (let ((fn (car doom-compat-tests--trigger)))
          (expect server-after-make-frame-hook :to-equal (list fn))
          (setq doom-compat-tests--trigger nil)
          (funcall fn)
          (expect runs :to-equal 1)))))
  (it "advises after-find-file instead of hooking find-file-hook"
    (let ((find-file-hook nil)
          (doom-compat-tests--target nil)
          (added nil))
      (cl-letf (((symbol-function 'daemonp) #'ignore)
                ((symbol-function 'advice-add)
                 (lambda (&rest args) (push args added))))
        (doom-run-hook-on 'doom-compat-tests--target '(find-file-hook)))
      (expect find-file-hook :to-be nil)
      (expect (length added) :to-equal 1)
      (expect (seq-take (car added) 2) :to-equal '(after-find-file :before))
      (expect (nth 3 (car added)) :to-equal '((depth . -101))))))

(describe "doom-call-process"
  (it "returns the exit status and the trimmed output, dropping nil args"
    (expect (doom-call-process "printf" nil "  hi\n") :to-equal '(0 . "hi"))
    (expect (doom-call-process "sh" "-c" "echo out; exit 3") :to-equal '(3 . "out"))))

(describe "doom-project-root"
  (it "returns the root of a git project, nil elsewhere"
    (let* ((root (file-name-as-directory (file-truename (make-temp-file "dc-proj" t))))
           (sub (expand-file-name "a/b/" root))
           (plain (file-name-as-directory (file-truename (make-temp-file "dc-plain" t)))))
      (unwind-protect
          (progn
            (call-process "git" nil nil nil "init" "-q" root)
            (make-directory sub t)
            (expect (file-truename (doom-project-root sub)) :to-equal root)
            (let ((default-directory sub))
              (expect (file-truename (doom-project-root)) :to-equal root))
            (expect (doom-project-root plain) :to-be nil))
        (delete-directory root t)
        (delete-directory plain t)))))

(defvar evil-local-mode)
(defvar evil-visual-beginning)
(defvar evil-visual-end)

(describe "doom-region-* without evil"
  (it "reads the active region"
    (with-temp-buffer
      (insert "hello world")
      (let ((transient-mark-mode t))
        (expect (doom-region-active-p) :to-be nil)
        (push-mark 3 t t)
        (goto-char 8)
        (expect (doom-region-active-p) :to-be-truthy)
        (expect (doom-region-beginning) :to-equal 3)
        (expect (doom-region-end) :to-equal 8)
        (expect (doom-thing-at-point-or-region) :to-equal "llo w")))))

(describe "doom-region-* in evil visual state"
  (it "reads evil's visual markers"
    (with-temp-buffer
      (insert "hello world")
      (let ((transient-mark-mode nil)
            (evil-local-mode t)
            (evil-visual-beginning (copy-marker 2))
            (evil-visual-end (copy-marker 6)))
        (cl-letf (((symbol-function 'evil-visual-state-p) (lambda (&rest _) t)))
          (expect (doom-region-active-p) :to-be-truthy)
          (expect (doom-region-beginning) :to-equal 2)
          (expect (doom-region-end) :to-equal 6)
          (expect (doom-thing-at-point-or-region) :to-equal "ello")))))
  (it "falls back to the region outside visual state"
    (with-temp-buffer
      (insert "hello world")
      (set-mark 4)
      (goto-char 9)
      (let ((transient-mark-mode nil)
            (evil-local-mode t)
            (evil-visual-beginning (copy-marker 2))
            (evil-visual-end (copy-marker 6)))
        (cl-letf (((symbol-function 'evil-visual-state-p) #'ignore))
          (expect (doom-region-active-p) :to-be nil)
          (expect (doom-region-beginning) :to-equal 4)
          (expect (doom-region-end) :to-equal 9))))))

(describe "doom-thing-at-point-or-region"
  (it "returns a string THING as is"
    (expect (doom-thing-at-point-or-region "given") :to-equal "given"))
  (it "takes THING at point, without text properties"
    (with-temp-buffer
      (insert (propertize "alpha beta" 'face 'bold))
      (goto-char 8)
      (expect (doom-thing-at-point-or-region 'line) :to-equal "alpha beta")
      (expect (text-properties-at 0 (doom-thing-at-point-or-region 'line)) :to-be nil)))
  (it "falls back to the xref identifier at point"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(foo-bar baz)")
      (goto-char 3)
      (expect (doom-thing-at-point-or-region) :to-equal "foo-bar")))
  (it "takes the plain symbol for backends whose identifier lies"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert (propertize "(foo-bar baz)" 'face 'bold))
      (goto-char 3)
      (cl-letf (((symbol-function 'xref-find-backend) (lambda () 'eglot))
                ((symbol-function 'xref-backend-identifier-at-point)
                 (lambda (&rest _) "hardcoded")))
        (expect (doom-thing-at-point-or-region) :to-equal "foo-bar")
        (expect (text-properties-at 0 (doom-thing-at-point-or-region)) :to-be nil)))))

(describe "doom-recenter-a"
  (it "recenters whatever it advises"
    (let ((called nil))
      (cl-letf (((symbol-function 'recenter) (lambda (&rest args) (setq called (or args t)))))
        (doom-recenter-a 1 2))
      (expect called :to-be t))))

(describe "doom-compat--after-init-h"
  (it "runs Doom's init hooks in order"
    (let* ((order nil)
           (doom-init-ui-hook (list (lambda () (push 'ui order))))
           (doom-init-modules-hook (list (lambda () (push 'modules order))))
           (doom-after-init-hook (list (lambda () (push 'after order)))))
      (doom-compat--after-init-h)
      (expect (nreverse order) :to-equal '(ui modules after)))))

(defmacro doom-compat-tests--incremental (idle &rest body)
  "Run BODY with idle time IDLE (seconds or nil), recording requires and timers."
  (declare (indent 1))
  `(let ((required nil)
         (timers nil)
         (messages nil)
         (doom-incremental-first-idle-timer 2.0)
         (doom-incremental-idle-timer 0.75))
     (cl-letf (((symbol-function 'current-idle-time)
                (lambda () (and ,idle (seconds-to-time ,idle))))
               ((symbol-function 'require)
                (lambda (feature &rest args)
                  (push (list feature args default-directory inhibit-message) required)
                  feature))
               ((symbol-function 'run-at-time)
                (lambda (&rest args) (push args timers)))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
       ,@body)))

(describe "doom-load-packages-incrementally"
  (it "queues packages when not told to load now"
    (let ((doom-incremental-packages '(t a)))
      (doom-load-packages-incrementally '(b c))
      (expect doom-incremental-packages :to-equal '(t a b c))))
  (it "loads one package once idle long enough, then schedules the rest"
    (doom-compat-tests--incremental 10
      (doom-load-packages-incrementally '(probe-pkg-a probe-pkg-b) t)
      (expect required :to-equal `((probe-pkg-a (nil t) ,doom-emacs-dir t)))
      (expect timers :to-equal
              '((0.75 nil doom-load-packages-incrementally (probe-pkg-b) t)))))
  (it "loads nothing and retries after the first idle delay when Emacs is busy"
    (doom-compat-tests--incremental nil
      (doom-load-packages-incrementally '(probe-pkg-a probe-pkg-b) t)
      (expect required :to-be nil)
      (expect timers :to-equal
              '((2.0 nil doom-load-packages-incrementally (probe-pkg-a probe-pkg-b) t)))))
  (it "loads once idle for exactly the first delay"
    (doom-compat-tests--incremental 2.0
      (doom-load-packages-incrementally '(probe-pkg-a) t)
      (expect (mapcar #'car required) :to-equal '(probe-pkg-a))
      (expect timers :to-be nil)))
  (it "counts a package whose file is missing as done"
    (doom-compat-tests--incremental 10
      (cl-letf (((symbol-function 'require) (lambda (&rest _) nil)))
        (doom-load-packages-incrementally '(probe-pkg-a probe-pkg-b) t))
      (expect timers :to-equal
              '((0.75 nil doom-load-packages-incrementally (probe-pkg-b) t)))))
  (it "retries on the short delay when idle, but not yet long enough"
    (doom-compat-tests--incremental 1
      (doom-load-packages-incrementally '(probe-pkg-a) t)
      (expect required :to-be nil)
      (expect timers :to-equal
              '((0.75 nil doom-load-packages-incrementally (probe-pkg-a) t)))))
  (it "uses the short delay as the first one when that is unset"
    (doom-compat-tests--incremental 1
      (let ((doom-incremental-first-idle-timer nil))
        (doom-load-packages-incrementally '(probe-pkg-a) t))
      (expect (length required) :to-equal 1)
      (expect timers :to-be nil)))
  (it "skips features that are already loaded"
    (doom-compat-tests--incremental 10
      (doom-load-packages-incrementally '(cl-lib probe-pkg-b) t)
      (expect (mapcar #'car required) :to-equal '(probe-pkg-b))
      (expect timers :to-be nil)))
  (it "reports a package that fails to load and stops"
    (doom-compat-tests--incremental 10
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _) (error "Broken %s" feature))))
        (let ((debug-on-error nil))
          (doom-load-packages-incrementally '(probe-pkg-a probe-pkg-b) t)))
      (expect messages :to-equal
              '("Error: failed to incrementally load probe-pkg-a because: (error Broken probe-pkg-a)"))
      (expect timers :to-be nil))))

(describe "doom-load-packages-incrementally-h"
  (it "requires everything at once when the first delay is zero"
    (let ((required nil)
          (doom-incremental-packages '(t probe-a probe-b))
          (doom-incremental-first-idle-timer 0))
      (cl-letf (((symbol-function 'require) (lambda (f &rest _) (push f required))))
        (doom-load-packages-incrementally-h))
      (expect (nreverse required) :to-equal '(probe-a probe-b))))
  (it "starts loading on an idle timer otherwise"
    (let ((timers nil)
          (doom-incremental-packages '(t probe-a))
          (doom-incremental-first-idle-timer 2.0))
      (cl-letf (((symbol-function 'run-with-idle-timer) (lambda (&rest args) (push args timers))))
        (doom-load-packages-incrementally-h))
      (expect timers :to-equal '((2.0 nil doom-load-packages-incrementally (probe-a) t)))))
  (it "does nothing when incremental loading is off"
    (let ((timers nil)
          (doom-incremental-first-idle-timer nil))
      (cl-letf (((symbol-function 'run-with-idle-timer) (lambda (&rest args) (push args timers)))
                ((symbol-function 'require) (lambda (&rest args) (push args timers))))
        (doom-load-packages-incrementally-h))
      (expect timers :to-be nil))))

(describe "doom--run-switch-frame-hooks-fn"
  (it "runs the hook for a focused frame, debounced, and unhooks itself"
    (let* ((frame (selected-frame))
           (old (frame-parameter frame 'doom--last-focus))
           (runs 0)
           (state t)
           (inhibited nil)
           (doom-switch-frame-hook (list (lambda ()
                                           (setq inhibited inhibit-redisplay)
                                           (setq runs (1+ runs)))))
           (pre-redisplay-functions (list #'doom--run-switch-frame-hooks-fn)))
      (unwind-protect
          (cl-letf (((symbol-function 'visible-frame-list) (lambda () (list frame)))
                    ((symbol-function 'frame-focus-state) (lambda (&rest _) state)))
            (set-frame-parameter frame 'doom--last-focus nil)
            (doom--run-switch-frame-hooks-fn nil)
            (expect runs :to-equal 1)
            (expect inhibited :to-be t)
            (expect pre-redisplay-functions :to-be nil)
            (expect (frame-parameter frame 'doom--last-focus) :to-be-truthy)
            (doom--run-switch-frame-hooks-fn nil)
            (expect runs :to-equal 1)
            (set-frame-parameter frame 'doom--last-focus
                                 (time-subtract (current-time) 5))
            (doom--run-switch-frame-hooks-fn nil)
            (expect runs :to-equal 2)
            (let* ((t0 (current-time))
                   (later (time-add t0 (seconds-to-time
                                        doom-switch-frame-hook-debounce-delay))))
              (set-frame-parameter frame 'doom--last-focus t0)
              (cl-letf (((symbol-function 'current-time) (lambda () later)))
                (doom--run-switch-frame-hooks-fn nil)))
            (expect runs :to-equal 2)
            (set-frame-parameter frame 'doom--last-focus nil)
            (setq state 'unknown)
            (doom--run-switch-frame-hooks-fn nil)
            (setq state nil)
            (doom--run-switch-frame-hooks-fn nil)
            (expect runs :to-equal 2))
        (set-frame-parameter frame 'doom--last-focus old)))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
