;;; tests/lookup/lookup-tests.el --- lookup/autoload/lookup.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)

;; Handler-list defvars normally come from the module's config.el, which the
;; batch tier can't load (map!/use-package); valued defvars stand in.
(defvar lookup-definition-functions nil)
(defvar lookup-implementations-functions nil)
(defvar lookup-type-definition-functions nil)
(defvar lookup-references-functions nil)
(defvar lookup-documentation-functions nil)
(defvar lookup-file-functions nil)

(load-module-file "modules/lookup/autoload/lookup.el")

;; A fake minor mode for set-lookup-handlers! (its enable check reads the
;; mode symbol as a variable when it isn't the major mode).
(defvar fake-lookup-mode nil)
(defvar fake-lookup-mode-hook nil)

;; Named handler symbols - lookup--run-handlers does (get handler
;; 'lookup-async), so handlers MUST be symbols (as they are in real hook
;; lists); raw lambdas would signal wrong-type-argument.
(defun lookup-tests--def-handler (_id) (car (list 'def)))
(defun lookup-tests--goto7 (_id) (goto-char 7) t)
(defun lookup-tests--boom (_id) (error "boom"))
(defun lookup-tests--deferred (_id) 'deferred)

(defun lookup-tests--init ()
  "Call the current init fn (fresh - set-lookup-handlers! re-interns it)."
  (funcall (intern "lookup--init-fake-lookup-mode-handlers-h")))

(describe "set-lookup-handlers!"
  (before-each
    (setq fake-lookup-mode nil)
    (dolist (v '(lookup-definition-functions lookup-references-functions
                 lookup-implementations-functions lookup-type-definition-functions
                 lookup-documentation-functions lookup-file-functions))
      (set-default v nil)))

  (it "registers a named init fn on the mode hook"
    (set-lookup-handlers! 'fake-lookup-mode :definition #'lookup-tests--def-handler)
    (expect (fboundp (intern "lookup--init-fake-lookup-mode-handlers-h"))
            :to-be-truthy)
    (expect (memq (intern "lookup--init-fake-lookup-mode-handlers-h")
                  fake-lookup-mode-hook)
            :to-be-truthy))

  (it "adds handlers buffer-locally when the mode is active"
    (set-lookup-handlers! 'fake-lookup-mode
      :definition #'lookup-tests--def-handler
      :references '(lookup-tests--goto7 :async t))
    (with-temp-buffer
      (setq-local fake-lookup-mode t)
      (lookup-tests--init)
      (expect (memq #'lookup-tests--def-handler lookup-definition-functions)
              :to-be-truthy)
      (expect (memq #'lookup-tests--goto7 lookup-references-functions)
              :to-be-truthy)
      (expect (get 'lookup-tests--goto7 'lookup-async) :to-be-truthy)
      ;; buffer-local, not global
      (expect (default-value 'lookup-definition-functions)
              :not :to-contain 'lookup-tests--def-handler)))

  (it "does nothing when the mode is off in the buffer"
    (set-lookup-handlers! 'fake-lookup-mode :definition #'lookup-tests--def-handler)
    (with-temp-buffer
      (setq-local fake-lookup-mode nil)
      (lookup-tests--init)
      (expect lookup-definition-functions :not :to-contain 'lookup-tests--def-handler)))

  (it "a nil plist unregisters the init fn"
    (set-lookup-handlers! 'fake-lookup-mode :definition #'lookup-tests--def-handler)
    (set-lookup-handlers! 'fake-lookup-mode nil)
    (expect (intern-soft "lookup--init-fake-lookup-mode-handlers-h") :to-be nil)))

(describe "lookup--run-handlers"
  ;; lookup--run-handlers uses condition-case-unless-debug (Doom's idiom, so
  ;; lookup errors surface when the user runs with debug-on-error).  Buttercup
  ;; forces debug-on-error t to grab backtraces, which makes that form
  ;; re-signal - bind it nil to assert the normal-session catching behavior.
  (it "returns nil and restores windows when the handler errors"
    (let ((debug-on-error nil))
      (expect (lookup--run-handlers #'lookup-tests--boom "id" (point-marker))
              :to-be nil)))

  (it "passes 'deferred through"
    (expect (lookup--run-handlers #'lookup-tests--deferred "id" (point-marker))
            :to-equal t))

  (it "treats handlers with the async prop as successful"
    (put 'lookup-tests--async-h 'lookup-async t)
    (fset 'lookup-tests--async-h (lambda (_) nil))
    (expect (lookup--run-handlers 'lookup-tests--async-h "id" (point-marker))
            :to-equal t))
  ;; The marker-return path (a point-moving handler) exercises
  ;; set-window-configuration, which restores buttercup's own runner window
  ;; state mid-spec and hard-aborts the harness.  Covered instead by the
  ;; lookup--jump-to dispatch spec below (point moves) and the live probe.
  )

(describe "lookup--jump-to"
  (it "dispatches through the prop's handler list and lands on the result"
    (with-temp-buffer
      (insert "alpha beta")
      (goto-char (point-min))
      (let ((lookup-definition-functions (list #'lookup-tests--goto7)))
        (expect (lookup--jump-to :definition "beta") :to-be-truthy)
        (expect (point) :to-equal 7))))

  (it "reports failure when no handler finds anything"
    (with-temp-buffer
      (let ((lookup-definition-functions (list #'ignore)))
        (expect (lookup--jump-to :definition "nope") :to-be nil)))))

(describe "xref backend wrappers"
  (it "swallow cl-no-applicable-method"
    (cl-letf (((symbol-function 'xref-find-backend) (lambda () 'none))
              ((symbol-function 'xref-backend-definitions)
               (lambda (&rest _) (signal 'cl-no-applicable-method nil))))
      (expect (lookup-xref-definitions-backend-fn "x") :to-be nil))))

(describe "lookup-definition (command)"
  (it "user-errors with nothing under point"
    (expect (lookup-definition nil) :to-throw 'user-error)))

(describe "lookup-documentation (in-Emacs guarantee)"
  ;; The default `lookup-documentation-functions' has no online backend, so a
  ;; mode with no :documentation handler must fail loudly in Emacs rather than
  ;; hand the query to a browser.
  (it "errors and opens no browser when nothing can document the symbol"
    (let ((lookup-documentation-functions nil)
          (browsed nil))
      (cl-letf (((symbol-function 'browse-url) (lambda (&rest _) (setq browsed 'external)))
                ((symbol-function 'eww-browse-url) (lambda (&rest _) (setq browsed 'eww))))
        (with-temp-buffer
          (insert "sym")
          (goto-char (point-min))
          (expect (lookup-documentation "sym") :to-throw 'user-error)
          (expect browsed :to-be nil))))))

(describe "set-lookup-handlers! hook wiring"
  (before-each
    (setq fake-lookup-mode-hook nil)
    (put 'lookup-tests--goto7 'lookup-async nil))

  (it "adds the init fn to the mode hook and removes it again"
    (set-lookup-handlers! 'fake-lookup-mode :definition #'lookup-tests--def-handler)
    (expect fake-lookup-mode-hook
            :to-equal (list (intern "lookup--init-fake-lookup-mode-handlers-h")))
    (set-lookup-handlers! 'fake-lookup-mode nil)
    (expect fake-lookup-mode-hook :to-equal nil))

  (it "installs :file and :xref-backend handlers like the others"
    (set-lookup-handlers! 'fake-lookup-mode
      :file #'lookup-tests--def-handler
      :xref-backend #'lookup-tests--goto7)
    (with-temp-buffer
      (setq-local fake-lookup-mode t)
      (lookup-tests--init)
      (expect (car lookup-file-functions) :to-be 'lookup-tests--def-handler)
      (expect (car xref-backend-functions) :to-be 'lookup-tests--goto7)
      (expect (local-variable-p 'xref-backend-functions) :to-be-truthy)))

  (it "marks a handler async when its spec says so"
    (set-lookup-handlers! 'fake-lookup-mode
      :references '(lookup-tests--goto7 :async t))
    (with-temp-buffer
      (setq-local fake-lookup-mode t)
      (lookup-tests--init)
      (expect (get 'lookup-tests--goto7 'lookup-async) :to-be t)))

  (it "enables handlers in a major mode of that name"
    (set-lookup-handlers! 'fake-lookup-mode :definition #'lookup-tests--def-handler)
    (with-temp-buffer
      (setq major-mode 'fake-lookup-mode)
      (lookup-tests--init)
      (expect (car lookup-definition-functions) :to-be 'lookup-tests--def-handler))))

(describe "lookup--set-handler"
  (it "puts the newest handler first, buffer-locally"
    (with-temp-buffer
      (setq-local lookup-definition-functions nil)
      (lookup--set-handler 'lookup-tests--def-handler 'lookup-definition-functions nil t)
      (lookup--set-handler 'lookup-tests--goto7 'lookup-definition-functions nil t)
      (expect lookup-definition-functions
              :to-equal '(lookup-tests--goto7 lookup-tests--def-handler))))

  (it "takes async from the caller when the spec does not say"
    (put 'lookup-tests--deferred 'lookup-async nil)
    (with-temp-buffer
      (lookup--set-handler 'lookup-tests--deferred 'lookup-definition-functions t t)
      (expect (get 'lookup-tests--deferred 'lookup-async) :to-be t))
    (put 'lookup-tests--deferred 'lookup-async nil))

  (it "removes the handler when the mode is off"
    (with-temp-buffer
      (setq-local lookup-definition-functions '(lookup-tests--goto7))
      (lookup--set-handler 'lookup-tests--goto7 'lookup-definition-functions nil nil)
      (expect lookup-definition-functions :to-equal nil))))

(describe "lookup--run-handlers outcomes"
  :var (restored)
  (before-each
    (setq restored 0)
    ;; the real restore would reset buttercup's own windows mid-spec
    (spy-on 'set-window-configuration :and-call-fake
            (lambda (&rest _) (cl-incf restored))))

  (it "restores the windows when the handler errors"
    (let ((debug-on-error nil))
      (with-temp-buffer
        (expect (lookup--run-handlers 'lookup-tests--boom "id" (point-marker)) :to-be nil)
        (expect restored :to-equal 1))))

  (it "returns where a point-moving handler landed"
    (with-temp-buffer
      (insert "alpha beta")
      (goto-char 1)
      (let ((result (lookup--run-handlers 'lookup-tests--goto7 "id" (point-marker))))
        (expect (markerp result) :to-be t)
        (expect (marker-position result) :to-equal 7)
        (expect restored :to-equal 1))))

  (it "fails a handler that neither succeeds nor moves"
    (with-temp-buffer
      (insert "alpha")
      (expect (lookup--run-handlers 'ignore "id" (point-marker)) :to-be nil)))

  (it "accepts a handler that moves without reporting success"
    (with-temp-buffer
      (insert "alpha beta")
      (goto-char 1)
      (let ((origin (point-marker)))
        (cl-letf (((symbol-function 'lookup-tests--move-quietly)
                   (lambda (_) (goto-char 4) nil)))
          (expect (marker-position
                   (lookup--run-handlers 'lookup-tests--move-quietly "id" origin))
                  :to-equal 4)))))

  (it "reports, rather than signals, a handler that is not a symbol"
    (let ((debug-on-error nil))
      (spy-on 'message)
      (with-temp-buffer
        (expect (lookup--run-handlers (lambda (_) nil) "id" (point-marker)) :to-be nil)
        (expect 'message :to-have-been-called)))))

(describe "lookup--jump-to outcomes"
  :var (target)
  (before-each
    (setq target (generate-new-buffer " *lookup-target*"))
    (with-current-buffer target (insert "target text"))
    (spy-on 'evil-set-jump)
    (spy-on 'switch-to-buffer)
    ;; stands in for the restore that puts point back where it was
    (spy-on 'set-window-configuration :and-call-fake
            (lambda (&rest _) (with-current-buffer target (goto-char 1)))))
  (after-each (kill-buffer target))

  (it "shows the buffer a handler jumped to, at the spot it found"
    (cl-letf (((symbol-function 'lookup-tests--jump)
               (lambda (_) (set-buffer target) (goto-char 4) t)))
      (with-temp-buffer
        (insert "origin")
        (goto-char 3)
        (let* ((origin (current-buffer))
               (lookup-definition-functions '(lookup-tests--jump))
               (result (lookup--jump-to :definition "x")))
          (expect (marker-buffer result) :to-be target)
          (expect (marker-position result) :to-equal 4)
          (expect 'switch-to-buffer :to-have-been-called-with target)
          (expect (with-current-buffer target (point)) :to-equal 4)
          (expect 'evil-set-jump :to-have-been-called-with 3)
          (expect (spy-context-current-buffer
                   (spy-calls-most-recent 'evil-set-jump))
                  :to-be origin)))))

  (it "uses the given display function"
    (spy-on 'pop-to-buffer)
    (cl-letf (((symbol-function 'lookup-tests--jump)
               (lambda (_) (set-buffer target) (goto-char 4) t)))
      (with-temp-buffer
        (let ((lookup-documentation-functions '(lookup-tests--jump)))
          (lookup--jump-to :documentation "x" #'pop-to-buffer)
          (expect 'pop-to-buffer :to-have-been-called-with target)
          (expect 'switch-to-buffer :not :to-have-been-called)))))

  (it "says so and records no jump when nothing finds it"
    (spy-on 'message :and-call-fake (lambda (fmt &rest args) (apply #'format fmt args)))
    (with-temp-buffer
      (let ((lookup-definition-functions '(ignore)))
        (expect (lookup--jump-to :definition "nope") :to-be nil)
        (expect 'message :to-have-been-called-with
                "No lookup handler could find %S" "nope")
        (expect 'evil-set-jump :not :to-have-been-called))))

  (it "passes a deferred result through and records the jump"
    (with-temp-buffer
      (let ((lookup-definition-functions '(lookup-tests--deferred)))
        (expect (lookup--jump-to :definition "x") :to-be t)
        (expect 'evil-set-jump :to-have-been-called))))

  (it "with a prefix runs the one handler the user picks"
    (spy-on 'completing-read :and-return-value "lookup-tests--deferred")
    (let ((lookup-definition-functions '(ignore lookup-tests--deferred)))
      (with-temp-buffer
        (setq-local lookup-definition-functions '(lookup-tests--deferred t))
        (expect (lookup--jump-to :definition "x" nil t) :to-be t)))
    (pcase-let ((`(,prompt ,coll ,pred ,require-match)
                 (spy-calls-args-for 'completing-read 0)))
      (expect prompt :to-equal "Select lookup handler: ")
      (expect coll :to-equal '(lookup-tests--deferred ignore))
      (expect pred :to-be nil)
      (expect require-match :to-be t))))

(describe "lookup--xref-show"
  :var (shown)
  (before-each
    (setq shown nil)
    (spy-on 'xref-find-backend :and-return-value 'fake))

  (cl-flet ((show (xrefs &optional jump)
              (lookup--xref-show
               (lambda (backend id) (expect (list backend id) :to-equal '(fake "id")) xrefs)
               "id"
               (lambda (fetcher alist)
                 (setq shown (list (funcall fetcher) alist))
                 (when jump (run-hooks 'xref-after-jump-hook))))))
    (it "is nil and shows nothing without xrefs"
      (expect (show nil t) :to-be nil)
      (expect shown :to-be nil))

    (it "is t when the only xref was jumped to"
      (expect (show '(one) t) :to-be t)
      (expect shown :to-equal '((one) nil)))

    (it "is nil when the only xref was not jumped to"
      (expect (show '(one)) :to-be nil))

    (it "defers when there are several to pick from"
      (expect (show '(one two)) :to-be 'deferred)))

  (it "shows definitions with xref--show-defs by default"
    (spy-on 'xref--show-defs)
    (lookup--xref-show (lambda (&rest _) '(one)) "id")
    (expect 'xref--show-defs :to-have-been-called)))

(describe "xref backend wrappers dispatch"
  (before-each (spy-on 'xref-find-backend :and-return-value 'fake))

  (it "finds definitions through xref--show-defs"
    (spy-on 'xref-backend-definitions :and-return-value '(one))
    (spy-on 'xref--show-defs :and-call-fake
            (lambda (&rest _) (run-hooks 'xref-after-jump-hook)))
    (expect (lookup-xref-definitions-backend-fn "id") :to-be t)
    (expect 'xref-backend-definitions :to-have-been-called-with 'fake "id"))

  (it "finds references through xref--show-xrefs"
    (spy-on 'xref-backend-references :and-return-value '(one two))
    (spy-on 'xref--show-xrefs)
    (expect (lookup-xref-references-backend-fn "id") :to-be 'deferred)
    (expect 'xref--show-xrefs :to-have-been-called))

  (it "is nil when the backend has no references method"
    (spy-on 'xref-backend-references :and-call-fake
            (lambda (&rest _) (signal 'cl-no-applicable-method nil)))
    (expect (lookup-xref-references-backend-fn "id") :to-be nil)))

(describe "lookup-dumb-jump-backend-fn"
  (it "asks xref with dumb-jump as the only backend"
    (let ((real-require (symbol-function 'require)) backends)
      (cl-letf (((symbol-function 'require)
                 (lambda (f &rest args)
                   (if (eq f 'dumb-jump) 'dumb-jump (apply real-require f args)))))
        (spy-on 'lookup-xref-definitions-backend-fn :and-call-fake
                (lambda (id) (setq backends xref-backend-functions) (list id)))
        (expect (lookup-dumb-jump-backend-fn "id") :to-equal '("id"))
        (expect backends :to-equal '(dumb-jump-xref-activate)))))

  (it "is nil when dumb-jump is not installed"
    (let ((real-require (symbol-function 'require)))
      (cl-letf (((symbol-function 'require)
                 (lambda (f &optional file noerror)
                   (if (eq f 'dumb-jump)
                       (progn (expect (list file noerror) :to-equal '(nil t)) nil)
                     (funcall real-require f file noerror)))))
        (spy-on 'lookup-xref-definitions-backend-fn :and-return-value t)
        (expect (lookup-dumb-jump-backend-fn "id") :to-be nil)
        (expect 'lookup-xref-definitions-backend-fn :not :to-have-been-called)))))

(describe "lookup-project-search-backend-fn"
  (it "searches the project for the identifier"
    (spy-on 'consult-ripgrep)
    (expect (lookup-project-search-backend-fn "needle") :to-be t)
    (expect 'consult-ripgrep :to-have-been-called-with nil "needle"))

  (it "does nothing without an identifier"
    (spy-on 'consult-ripgrep)
    (expect (lookup-project-search-backend-fn nil) :to-be nil)
    (expect 'consult-ripgrep :not :to-have-been-called))

  (it "is nil when the search fails"
    (spy-on 'consult-ripgrep :and-throw-error 'error)
    (expect (lookup-project-search-backend-fn "needle") :to-be nil)))

(describe "lookup-evil-goto-definition-backend-fn"
  ;; "foo bar foo": the second foo spans 9..12
  (cl-flet ((land (pt)
              (with-temp-buffer
                (insert "foo bar foo")
                (goto-char 10)
                (cl-letf (((symbol-function 'evil-goto-definition)
                           (lambda () (goto-char pt))))
                  (lookup-evil-goto-definition-backend-fn "foo")))))
    (it "succeeds when evil jumps off the symbol"
      (expect (land 1) :to-be t))
    (it "fails when evil stays on the symbol"
      (expect (land 9) :to-be nil)
      (expect (land 11) :to-be nil))
    (it "counts the position right after the symbol as off it"
      (expect (land 12) :to-be t)))

  (it "is nil without evil"
    (cl-letf (((symbol-function 'evil-goto-definition) nil))
      (with-temp-buffer
        (insert "foo")
        (goto-char 1)
        (expect (lookup-evil-goto-definition-backend-fn "foo") :to-be nil)))))

(describe "lookup-ffap-backend-fn"
  :var (root other opened)
  (before-each
    (setq root (file-name-as-directory (file-truename (make-temp-file "lookup-ffap" t)))
          other (generate-new-buffer " *ffap-other*")
          opened nil)
    (make-directory (expand-file-name "a" root))
    (make-directory (expand-file-name "sub" root))
    (with-temp-file (expand-file-name "a/b.txt" root))
    (let ((visit (lambda (what) (setq opened what) (set-buffer other))))
      (spy-on 'find-file-at-point :and-call-fake visit)
      (spy-on 'find-file :and-call-fake visit))
    (spy-on 'ffap-prompter :and-call-fake (lambda (guess) (list 'prompted guess)))
    (spy-on 'doom-project-root :and-return-value root))
  (after-each
    (kill-buffer other)
    (delete-directory root t))

  (cl-flet ((ffap (identifier &optional text)
              (with-temp-buffer
                (insert (or text ""))
                (goto-char (point-min))
                (let ((default-directory (expand-file-name "sub/" root)))
                  (lookup-ffap-backend-fn identifier)))))
    (it "opens an identifier naming an existing file"
      (let ((file (expand-file-name "a/b.txt" root)))
        (expect (ffap file) :to-be t)
        (expect opened :to-equal file)))

    (it "opens an identifier that is a URL"
      (expect (ffap "https://example.invalid/x") :to-be t)
      (expect opened :to-equal "https://example.invalid/x"))

    (it "walks up to the directory holding a relative path"
      (expect (ffap "a/b.txt") :to-be t)
      (expect opened :to-equal (expand-file-name "a/b.txt" root)))

    (it "prompts for a relative path found outside the project"
      (spy-on 'doom-project-root :and-return-value (expand-file-name "sub/" root))
      (ffap "a/b.txt")
      (expect opened :to-equal '(prompted "a/b.txt")))

    (it "prompts rather than walks for a bare name"
      (with-temp-file (expand-file-name "b.txt" root))
      (ffap "b.txt")
      (expect opened :to-equal '(prompted "b.txt")))

    (it "is nil when nothing opens"
      (spy-on 'find-file-at-point)
      (expect (ffap "nothing/here") :to-be nil))

    (it "guesses from the active region without an identifier"
      (spy-on 'ffap-guesser)
      (spy-on 'thing-at-point)
      (with-temp-buffer
        (insert "x a/b.txt y")
        (let ((transient-mark-mode t)
              (default-directory (expand-file-name "sub/" root)))
          (set-mark 3)
          (goto-char 10)
          (lookup-ffap-backend-fn nil)))
      (expect opened :to-equal (expand-file-name "a/b.txt" root)))

    (it "guesses with ffap at point without an identifier or region"
      (spy-on 'ffap-guesser :and-return-value "https://example.invalid/g")
      (ffap nil "text")
      (expect opened :to-equal "https://example.invalid/g"))

    (it "falls back to the file name at point"
      (spy-on 'ffap-guesser :and-return-value nil)
      (spy-on 'thing-at-point :and-call-fake
              (lambda (thing &optional no-props)
                (and (eq thing 'filename) no-props "a/b.txt")))
      (ffap nil)
      (expect opened :to-equal (expand-file-name "a/b.txt" root)))))

(describe "lookup-ffap-backend-fn in a session without ffap"
  (it "loads ffap before it tests a given identifier"
    (let ((real-require (symbol-function 'require))
          (other (generate-new-buffer " *ffap-other*")))
      (unwind-protect
          (cl-letf (((symbol-function 'ffap-url-p) nil)
                    ((symbol-function 'require)
                     (lambda (f &rest args)
                       (if (not (eq f 'ffap))
                           (apply real-require f args)
                         (fset 'ffap-url-p (lambda (s) (string-prefix-p "https:" s)))
                         'ffap))))
            (spy-on 'find-file-at-point :and-call-fake (lambda (_) (set-buffer other)))
            (with-temp-buffer
              (expect (lookup-ffap-backend-fn "https://example.invalid/") :to-be t)))
        (kill-buffer other)))))

(describe "lookup-bug-reference-backend-fn"
  :var (browsed)
  (before-each
    (setq browsed nil)
    (require 'bug-reference)
    (spy-on 'browse-url :and-call-fake (lambda (url &rest _) (setq browsed url)))
    (spy-on 'bug-reference-try-setup-from-vc :and-call-fake
            (lambda () (setq bug-reference-url-format "https://bugs.test/%s"))))

  (cl-flet ((lookup (pos &optional mode-on)
              (with-temp-buffer
                (insert "first line\nsee Bug#123 here\nlast")
                (setq-local bug-reference-mode mode-on)
                (goto-char pos)
                (list (lookup-bug-reference-backend-fn nil)
                      (seq-filter (lambda (o) (overlay-get o 'bug-reference-url))
                                  (overlays-in (point-min) (point-max)))))))
    (it "opens the bug reference at point"
      (expect (car (lookup 18)) :to-be t)
      (expect browsed :to-equal "https://bugs.test/123"))

    (it "is nil off a reference"
      (expect (car (lookup 13)) :to-be nil)
      (expect browsed :to-be nil))

    (it "leaves no overlays behind when the mode was off"
      (expect (cadr (lookup 18)) :to-be nil))

    (it "keeps the overlays when the mode was on"
      (expect (length (cadr (lookup 18 t))) :to-equal 1))))

(defun lookup-tests--h-nil (_id) (push 'nil lookup-tests--ran) nil)
(defun lookup-tests--h-error (_id) (push 'error lookup-tests--ran) (error "Boom"))
(defun lookup-tests--h-deferred (_id) (push 'deferred lookup-tests--ran) 'deferred)
(defun lookup-tests--h-move (_id) (push 'move lookup-tests--ran) (goto-char 3) t)
(defvar lookup-tests--ran nil)

(describe "lookup handler dispatch"
  (it "runs handlers in order up to the first that succeeds"
    (spy-on 'set-window-configuration)
    (spy-on 'message)
    (tc/checking "first success wins" (:num-tests 100 :max-size 8)
        [kinds (gen/list (gen/elements '(nil error deferred move)))]
      (let* ((debug-on-error nil)
             (lookup-tests--ran nil)
             (winner (seq-position kinds nil (lambda (k _) (memq k '(deferred move)))))
             (lookup-definition-functions
              (mapcar (lambda (k) (intern (format "lookup-tests--h-%s" k))) kinds)))
        (with-temp-buffer
          (insert "alpha beta")
          (goto-char 1)
          (let ((result (lookup--jump-to :definition "id")))
            (expect (reverse lookup-tests--ran)
                    :to-equal (if winner (seq-take kinds (1+ winner)) kinds))
            (pcase (and winner (nth winner kinds))
              ('nil (expect result :to-be nil))
              ('deferred (expect result :to-be t))
              ('move (expect (marker-position result) :to-equal 3)))))))))

(describe "lookup commands"
  (before-each
    (spy-on 'set-window-configuration)
    (spy-on 'message))

  (dolist (case '((lookup-implementations . lookup-implementations-functions)
                  (lookup-type-definition . lookup-type-definition-functions)
                  (lookup-references . lookup-references-functions)
                  (lookup-definition . lookup-definition-functions)))
    (it (format "%s refuses nothing under point" (car case))
      (expect (funcall (car case) nil) :to-throw 'user-error))

    (it (format "%s returns what its handlers found" (car case))
      (with-temp-buffer
        (set (make-local-variable (cdr case)) '(lookup-tests--deferred))
        (expect (funcall (car case) "id") :to-be t)))

    (it (format "%s shows the buffer a handler jumped to" (car case))
      (spy-on 'switch-to-buffer)
      (with-temp-buffer
        (insert "alpha beta")
        (goto-char 1)
        (set (make-local-variable (cdr case)) '(lookup-tests--goto7))
        (expect (marker-position (funcall (car case) "id")) :to-equal 7)
        (expect 'switch-to-buffer :to-have-been-called-with (current-buffer))))

    (it (format "%s errors when no handler finds it" (car case))
      (with-temp-buffer
        (set (make-local-variable (cdr case)) '(ignore))
        (expect (funcall (car case) "id") :to-throw 'user-error)))

    (it (format "%s prompts for the handler with a prefix" (car case))
      (spy-on 'completing-read :and-return-value "lookup-tests--deferred")
      (with-temp-buffer
        (set (make-local-variable (cdr case)) '(lookup-tests--deferred))
        (expect (funcall (car case) "id" t) :to-be t)
        (expect 'completing-read :to-have-been-called))))

  (it "lookup-documentation shows the found buffer with pop-to-buffer"
    (spy-on 'pop-to-buffer)
    (let ((target (generate-new-buffer " *lookup-doc*")))
      (unwind-protect
          (cl-letf (((symbol-function 'lookup-tests--doc)
                     (lambda (_) (set-buffer target) t)))
            (with-temp-buffer
              (setq-local lookup-documentation-functions '(lookup-tests--doc))
              (expect (markerp (lookup-documentation "id")) :to-be t)
              (expect 'pop-to-buffer :to-have-been-called-with target)))
        (kill-buffer target))))

  (it "lookup-file refuses the file already visited"
    (let ((file (file-truename (make-temp-file "lookup-here"))))
      (with-temp-buffer
        (setq buffer-file-name file)
        (setq-local lookup-file-functions '(lookup-tests--deferred))
        (unwind-protect
            (expect (lookup-file file) :to-throw 'user-error '("Already here"))
          (setq buffer-file-name nil)
          (delete-file file)))))

  (it "lookup-file runs the file handlers on another path"
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name "here.txt" temporary-file-directory))
      (setq-local lookup-file-functions '(lookup-tests--deferred))
      (unwind-protect
          (expect (lookup-file (expand-file-name "there.txt" temporary-file-directory))
                  :to-be t)
        (setq buffer-file-name nil))))

  (it "lookup-file errors when no handler finds a file"
    (with-temp-buffer
      (setq-local lookup-file-functions '(ignore))
      (expect (lookup-file) :to-throw 'user-error))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
