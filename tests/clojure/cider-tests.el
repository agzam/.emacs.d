;;; tests/clojure/cider-tests.el --- clojure/autoload/cider.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'spec-test)
(require 'test-check)

;; Special before the source loads, as evil makes it in a real session.
(defvar evil-move-beyond-eol nil)

(load-module-file "modules/clojure/autoload/cider.el")

(defvar nrepl-server-buffer-name-template)
(defvar lsp-mode)

;; An nREPL response as cider hands it over: (dict KEY VAL ...).
(s/def :nrepl/dict (s/cat :tag '(dict)
                          :entries (s/* (s/cat :key stringp :val (lambda (_) t)))))

;; One element of clojure-lsp's clojure/cursorInfo/raw response.
(s/def :cursor-info/name stringp)
(s/def :cursor-info/to stringp)
(s/def :cursor-info/ns stringp)
(s/def :cursor-info/class stringp)
(s/def :cursor-info/method-name stringp)
(s/def :cursor-info/element
       (s/keys :opt-un [:cursor-info/name :cursor-info/to :cursor-info/ns
                        :cursor-info/class :cursor-info/method-name]))

(defun cider-tests--dict-get (dict key)
  "Look KEY up in DICT after checking DICT is an nREPL response."
  (expect dict :to-conform-to :nrepl/dict)
  (plist-get (cdr dict) key #'equal))

(defmacro cider-tests--with-nrepl-names (&rest body)
  "Run BODY with the hidden nREPL server buffer named \" nrepl-buf\"."
  `(let ((nrepl-server-buffer-name-template "*nrepl-server %s*")
         (nrepl-name-args nil))
     (cl-letf (((symbol-function 'nrepl--make-hidden-name)
                (lambda (name) (concat " " name)))
               ((symbol-function 'nrepl-make-buffer-name)
                (lambda (&rest args) (setq nrepl-name-args args) " nrepl-buf")))
       ,@body)))

(describe "clojure-open-repl"
  (defun cider-tests--open-repl (thunk repls &optional live)
    "Run THUNK while `cider-current-repl' answers REPLS in turn.
The jacked-in process stays live while LIVE is non-nil (default t)."
    (let (asked jacked msgs sits)
      (cl-letf (((symbol-function 'cider-current-repl)
                 (lambda (type &rest _) (push type asked) (pop repls)))
                ((symbol-function 'pop-to-buffer) (lambda (b &rest _) (list 'popped b)))
                ((symbol-function 'cider-jack-in-clj)
                 (lambda (arg) (push (list 'clj arg) jacked) 'proc))
                ((symbol-function 'cider-jack-in-cljs)
                 (lambda (arg) (push (list 'cljs arg) jacked) 'proc))
                ((symbol-function 'process-live-p)
                 (lambda (p) (and live (eq p 'proc))))
                ((symbol-function 'sit-for) (lambda (&rest args) (push args sits)))
                ((symbol-function 'message) (lambda (&rest args) (push args msgs))))
        (list :ret (funcall thunk) :asked (delete-dups asked) :jacked jacked
              :sits sits :msgs (reverse msgs)))))

  (it "pops to the running clj REPL without jacking in"
    (let ((res (cider-tests--open-repl #'clojure-open-repl '(buf))))
      (expect (plist-get res :ret) :to-equal '(popped buf))
      (expect (plist-get res :asked) :to-equal '(clj))
      (expect (plist-get res :jacked) :to-be nil)))

  (it "jacks in and waits for the REPL to appear"
    (let ((res (cider-tests--open-repl (lambda () (clojure-open-repl 4))
                                       '(nil nil nil buf buf) t)))
      (expect (plist-get res :ret) :to-equal '(popped buf))
      (expect (plist-get res :jacked) :to-equal '((clj 4)))
      (expect (plist-get res :sits) :to-equal '((1) (1)))
      (expect (plist-get res :msgs)
              :to-equal '(("Starting CIDER server for the first time...")
                          ("Starting CIDER server for the first time...done")))))

  (it "stops waiting when the server process dies"
    (cl-letf (((symbol-function 'process-live-p) #'ignore))
      (let (popped)
        (cl-letf (((symbol-function 'cider-current-repl) #'ignore)
                  ((symbol-function 'cider-jack-in-clj) (lambda (_) 'proc))
                  ((symbol-function 'sit-for) (lambda (&rest _) (error "Waited")))
                  ((symbol-function 'message) #'ignore)
                  ((symbol-function 'pop-to-buffer) (lambda (b &rest _) (setq popped (list b)))))
          (clojure-open-repl)
          (expect popped :to-equal '(nil))))))

  (it "jacks in a cljs REPL for clojure-open-cljs-repl"
    (let ((res (cider-tests--open-repl (lambda () (clojure-open-cljs-repl 4))
                                       '(nil buf buf) t)))
      (expect (plist-get res :asked) :to-equal '(cljs))
      (expect (plist-get res :jacked) :to-equal '((cljs 4))))))

(describe "cider-switch-to-repl-and-switch-ns"
  (it "asks cider to switch the REPL's ns"
    (let (args)
      (cl-letf (((symbol-function 'cider-switch-to-repl-buffer)
                 (lambda (&rest a) (setq args a))))
        (cider-switch-to-repl-and-switch-ns))
      (expect args :to-equal '(t)))))

(describe "cider-switch-to-nrepl-buffer"
  (it "shows the hidden nREPL server buffer in another window"
    (let (shown)
      (cider-tests--with-nrepl-names
       (cl-letf (((symbol-function 'switch-to-buffer-other-window)
                  (lambda (b &rest _) (setq shown b))))
         (cider-switch-to-nrepl-buffer))
       (expect nrepl-name-args :to-equal '(" *nrepl-server %s*" nil :no-dup)))
      (expect shown :to-equal " nrepl-buf"))))

(describe "cider-clear-repl-buffers"
  (defun cider-tests--clear (origin-is-repl)
    (let* ((repl (generate-new-buffer " *cider-tests repl*"))
           (nrepl (get-buffer-create " nrepl-buf"))
           (origin (if origin-is-repl repl (generate-new-buffer " *cider-tests origin*")))
           repl-args cleared selected)
      (unwind-protect
          (cider-tests--with-nrepl-names
           (cl-letf (((symbol-function 'cider-current-repl)
                      (lambda (&rest args) (setq repl-args args) repl))
                     ((symbol-function 'switch-to-buffer) (lambda (b &rest _) (set-buffer b)))
                     ((symbol-function 'cider-repl-clear-buffer)
                      (lambda () (push (current-buffer) cleared)))
                     ((symbol-function 'comint-clear-buffer)
                      (lambda () (push (current-buffer) cleared)))
                     ((symbol-function 'get-buffer-window) (lambda (b &rest _) (list 'win b)))
                     ((symbol-function 'select-window) (lambda (w &rest _) (setq selected w))))
             (with-current-buffer origin
               (save-current-buffer (cider-clear-repl-buffers))))
           (list :repl-args repl-args
                 :name-args nrepl-name-args
                 :cleared (equal (reverse cleared) (list repl nrepl))
                 :selected (equal selected (list 'win origin))
                 :none-selected (null selected)))
        (mapc #'kill-buffer (delete-dups (list repl nrepl origin))))))

  (it "clears the REPL and the nREPL server output, then returns to the origin"
    (let ((res (cider-tests--clear nil)))
      (expect (plist-get res :repl-args) :to-equal '(nil ensure))
      (expect (plist-get res :name-args) :to-equal '(" *nrepl-server %s*" nil :no-dup))
      (expect (plist-get res :cleared) :to-be t)
      (expect (plist-get res :selected) :to-be t)))

  (it "stays put when called from the REPL itself"
    (expect (plist-get (cider-tests--clear t) :none-selected) :to-be t)))

(describe "cider-fqn-symbol-at-point"
  (defun cider-tests--fqn (value)
    (let (evals sym-args)
      (cl-letf (((symbol-function 'cider-connected-p) (lambda () t))
                ((symbol-function 'cider-current-ns) (lambda () "foo.core"))
                ((symbol-function 'cider-symbol-at-point)
                 (lambda (&rest args) (setq sym-args args) "my-fn"))
                ((symbol-function 'cider-sync-tooling-eval)
                 (lambda (form &optional ns)
                   (push (list form ns) evals)
                   (when (and value (string-prefix-p "`" form))
                     `(dict "value" ,value "status" ("done")))))
                ((symbol-function 'nrepl-dict-get) #'cider-tests--dict-get))
        (list :ret (cider-fqn-symbol-at-point) :evals (reverse evals)
              :sym-args sym-args))))

  (it "requires the ns, then resolves the syntax-quoted symbol in it"
    (let ((res (cider-tests--fqn "(foo.core/my-fn)")))
      (expect (plist-get res :ret) :to-equal "foo.core/my-fn")
      (expect (plist-get res :evals)
              :to-equal '(("(require 'foo.core)" nil) ("`(my-fn)" "foo.core")))
      (expect (plist-get res :sym-args) :to-equal '(t))))

  (it "signals when the session cannot resolve it"
    (expect (cider-tests--fqn nil) :to-throw 'error))

  (it "returns nil when disconnected"
    (cl-letf (((symbol-function 'cider-connected-p) #'ignore))
      (expect (cider-fqn-symbol-at-point) :to-be nil))))

(defmacro cider-tests--with-lsp-stubs (hover &rest body)
  "Run BODY with lsp stubbed; the hover request answers HOVER contents."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'lsp--make-request)
              (lambda (method &rest _) (setq hover-method method) 'req))
             ((symbol-function 'lsp--send-request) (lambda (_) 'resp))
             ((symbol-function 'lsp--text-document-position-params) (lambda () nil))
             ((symbol-function 'lsp:hover-contents) (lambda (_) ,hover)))
     ,@body))

(describe "lsp-clojure-fqn-at-point (cursorInfo)"
  (defun cider-tests--cursor (element)
    "Ask for the fqn while cursorInfo/raw answers ELEMENT, then another one."
    (let (req hover-method)
      (with-temp-buffer
        (insert "line one\n  abc")
        (goto-char (+ 3 (line-beginning-position)))
        (cider-tests--with-lsp-stubs nil
          (cl-letf (((symbol-function 'lsp-request)
                     (lambda (method params)
                       (setq req (list method params))
                       (list :elements (vector (list :element element)
                                               (list :element '(:name "other"))))))
                    ((symbol-function 'lsp-make-clojure-cursor-info-params) #'list)
                    ((symbol-function 'lsp-make-text-document-identifier) #'list)
                    ((symbol-function 'lsp-make-position) #'list)
                    ((symbol-function 'lsp--buffer-uri) (lambda () "file:///x.clj"))
                    ((symbol-function 'lsp-get) #'plist-get))
            (list :ret (lsp-clojure-fqn-at-point) :req req))))))

  (it "asks clojure/cursorInfo/raw at the zero-based line and column"
    (expect (plist-get (cider-tests--cursor '(:name "f")) :req)
            :to-equal '("clojure/cursorInfo/raw"
                        (:textDocument (:uri "file:///x.clj")
                         :position (:line 1 :character 3)))))

  (it "qualifies a var with :to before :ns"
    (expect (plist-get (cider-tests--cursor '(:name "f" :to "a.b" :ns "c.d")) :ret)
            :to-equal "a.b/f")
    (expect (plist-get (cider-tests--cursor '(:name "f" :ns "c.d")) :ret)
            :to-equal "c.d/f"))

  (it "leaves a var bare without a namespace"
    (expect (plist-get (cider-tests--cursor '(:name "f")) :ret) :to-equal "f")
    (expect (plist-get (cider-tests--cursor '(:name "f" :to "")) :ret) :to-equal "f"))

  (it "qualifies a Java method with its class"
    (expect (plist-get (cider-tests--cursor '(:class "java.lang.String" :method-name "trim")) :ret)
            :to-equal "java.lang.String/trim")
    (expect (plist-get (cider-tests--cursor '(:class "java.lang.String")) :ret)
            :to-equal "java.lang.String"))

  (it "ends with the var or method name of any element"
    (tc/checking "element names" (:num-tests 100 :max-size 10)
        [el (s/gen :cursor-info/element)]
      (let ((ret (plist-get (cider-tests--cursor el) :ret))
            (name (plist-get el :name))
            (class (plist-get el :class)))
        (cond (name (expect (string-suffix-p name ret) :to-be t)
                    (let ((qualifier (string-remove-suffix name ret)))
                      (expect (or (string-empty-p qualifier)
                                  (and (< 1 (length qualifier))
                                       (string-suffix-p "/" qualifier)))
                              :to-be t)))
              (class (expect (string-prefix-p class ret) :to-be t)
                     (when-let* ((m (plist-get el :method-name)))
                       (expect (string-suffix-p (concat "/" m) ret) :to-be t)))
              (t (expect ret :to-be nil)))))))

(describe "lsp-clojure-fqn-at-point (hover fallback)"
  ;; The cursorInfo/raw primary path errors here; the hover regexes are pinned.
  (defun cider-tests--hover (value &optional table)
    (let (hover-method)
      (cider-tests--with-lsp-stubs
          (if table
              (let ((h (make-hash-table :test #'equal)))
                (puthash "value" value h)
                h)
            (list :value value))
        (cl-letf (((symbol-function 'lsp-request) (lambda (&rest _) (error "No cursorInfo"))))
          (prog1 (lsp-clojure-fqn-at-point)
            (expect hover-method :to-equal "textDocument/hover"))))))

  (it "extracts a namespaced var from the hover code fence"
    (expect (cider-tests--hover "```clojure\nfoo.core/my-fn [x]\n```")
            :to-equal "foo.core/my-fn"))

  (it "reads the value of a hash-table hover"
    (expect (cider-tests--hover "```clojure\nfoo.core/my-fn [x]\n```" t)
            :to-equal "foo.core/my-fn"))

  (it "keeps the division function whole"
    (expect (cider-tests--hover "```clojure\nclojure.core// [x]\n```")
            :to-equal "clojure.core//"))

  (it "finds any namespaced Clojure symbol in the code line"
    (let* ((alpha (gen/elements (string-to-list "abcxyzABC")))
           (seg (gen/fmap (lambda (p) (apply #'string (elt p 0) (elt p 1)))
                          (gen/tuple alpha (gen/list (gen/elements (string-to-list "az09-_"))))))
           (name (gen/one-of
                  [(gen/return "/")
                   (gen/fmap (lambda (cs) (apply #'string cs))
                             (gen/not-empty
                              (gen/list (gen/elements (string-to-list "az09.*+!?<>=&-_'")))))])))
      (tc/checking "hover fqn" (:num-tests 100 :max-size 8)
          [segs (gen/not-empty (gen/list seg)) n name]
        (let ((fqn (concat (string-join segs ".") "/" n)))
          (expect (cider-tests--hover (format "```clojure\n%s [x]\n```" fqn))
                  :to-equal fqn)))))

  (it "falls back to a bare symbol"
    (expect (cider-tests--hover "```clojure\nmy-local\n```")
            :to-equal "my-local"))

  (it "returns nil without a clojure code fence"
    (expect (cider-tests--hover "plain text") :to-be nil)))

(describe "clj-fully-qualified-symbol-at-point"
  (defun cider-tests--fq (sym &rest opts)
    "Call the command with cider answering SYM.
OPTS: :for-req, :callback, :grep output, :lsp workspaces, :none connected,
:lsp-off for `lsp-mode' off while workspaces exist."
    (let* ((none (plist-get opts :none))
           (lsp-off (plist-get opts :lsp-off))
           (workspaces (if none (and lsp-off '(ws)) (plist-get opts :lsp)))
           msgs kills shelled delays)
      (cl-letf (((symbol-function 'cider-connected-p)
                 (lambda () (not (or none (plist-get opts :lsp)))))
                ((symbol-function 'cider-fqn-symbol-at-point) (lambda () sym))
                ((symbol-function 'lsp-workspaces) (lambda () workspaces))
                ((symbol-function 'lsp-clojure-fqn-at-point) (lambda () (concat "lsp:" sym)))
                ((symbol-function 'doom-project-root) (lambda (&rest _) "/proj/"))
                ((symbol-function 'shell-command-to-string)
                 (lambda (cmd) (setq shelled cmd) (or (plist-get opts :grep) "")))
                ((symbol-function 'run-with-timer)
                 (lambda (secs rep fn &rest args) (push (list secs rep) delays) (apply fn args)))
                ((symbol-function 'message) (lambda (&rest args) (push args msgs) (car args)))
                ((symbol-function 'kill-new) (lambda (s &rest _) (push s kills))))
        (let ((lsp-mode (and (or none (plist-get opts :lsp)) (not lsp-off))))
          (list :ret (clj-fully-qualified-symbol-at-point
                      (plist-get opts :for-req) (plist-get opts :callback))
                :msgs (reverse msgs) :kills kills :shelled shelled :delays delays)))))

  (it "shows, copies and returns the cider symbol"
    (let ((res (cider-tests--fq "foo.core/bar")))
      (expect (plist-get res :ret) :to-equal "foo.core/bar")
      (expect (plist-get res :msgs) :to-equal '(("foo.core/bar")))
      (expect (plist-get res :kills) :to-equal '("foo.core/bar"))))

  (it "hands the symbol to CALLBACK instead"
    (let ((res (cider-tests--fq "foo.core/bar" :callback (lambda (s) (list 'cb s)))))
      (expect (plist-get res :ret) :to-equal '(cb "foo.core/bar"))
      (expect (plist-get res :kills) :to-be nil)))

  (it "asks lsp when cider is not connected"
    (expect (plist-get (cider-tests--fq "a/b" :lsp '(ws) :callback #'identity) :ret)
            :to-equal "lsp:a/b"))

  (it "says so when neither is connected"
    (let ((res (cider-tests--fq "a/b" :none t :callback #'identity)))
      (expect (plist-get res :msgs) :to-equal '(("Neither lsp nor cider are connected")))
      (expect (plist-get res :ret) :to-equal "Neither lsp nor cider are connected")))

  (it "does not ask lsp when its mode is off"
    (let ((res (cider-tests--fq "a/b" :none t :lsp-off t :callback #'identity)))
      (expect (plist-get res :ret) :to-equal "Neither lsp nor cider are connected")))

  (it "copies the project's :require vector for the symbol's ns"
    (let ((res (cider-tests--fq "foo.core/bar" :for-req t :callback #'identity
                                :grep "  [foo.core :as fc]\n")))
      (expect (plist-get res :ret) :to-equal "[foo.core :as fc]")
      (expect (plist-get res :delays) :to-equal '((0.04 nil)))
      (expect (plist-get res :shelled)
              :to-equal "rg --glob '*.clj' --max-count 1 --no-filename '\\[foo.core :as' /proj/")))

  (it "offers an empty alias when the project has none"
    (let ((res (cider-tests--fq "foo.core/bar" :for-req t :callback #'identity)))
      (expect (plist-get res :ret) :to-equal "[foo.core :as ]")
      (expect (plist-get res :delays) :to-equal '((0.04 nil)))))

  (it "returns an unqualified symbol as is for a :require"
    (expect (plist-get (cider-tests--fq "bar" :for-req t :callback #'identity) :ret)
            :to-equal "bar"))

  (it "takes the ns of the division function for a :require"
    (expect (plist-get (cider-tests--fq "clojure.core//" :for-req t :callback #'identity) :ret)
            :to-equal "[clojure.core :as ]"))

  (it "requires the ns part of any qualified symbol"
    (tc/checking "require ns" (:num-tests 100 :max-size 10)
        [segs (gen/not-empty (gen/list (gen/not-empty gen/string-alphanumeric)))
         n (gen/one-of [(gen/return "/") (gen/not-empty gen/string-alphanumeric)])]
      (let ((ns (string-join segs ".")))
        (expect (plist-get (cider-tests--fq (concat ns "/" n) :for-req t :callback #'identity) :ret)
                :to-equal (format "[%s :as ]" ns))))))

(describe "cider-hide-repl-buffers"
  (it "quits the windows of the REPL and the nREPL server"
    (let (quits)
      (cider-tests--with-nrepl-names
       (cl-letf (((symbol-function 'cider-current-repl) (lambda (&rest _) 'repl))
                 ((symbol-function 'get-buffer-window)
                  (lambda (b &rest _) (pcase b ('repl 'w1) (" nrepl-buf" 'w2))))
                 ((symbol-function 'quit-window)
                  (lambda (&rest args) (push args quits))))
         (cider-hide-repl-buffers))
       (expect nrepl-name-args :to-equal '(" *nrepl-server %s*" nil :no-dup)))
      (expect (reverse quits) :to-equal '((nil w1) (nil w2))))))

(describe "cider-test-run-focused-test"
  (it "loads the buffer, then runs the test at point"
    (let (calls)
      (cl-letf (((symbol-function 'cider-load-buffer) (lambda (&rest _) (push 'load calls)))
                ((symbol-function 'cider-test-run-test) (lambda (&rest _) (push 'run calls))))
        (cider-test-run-focused-test))
      (expect (reverse calls) :to-equal '(load run)))))

(describe "cider-test-result-buffer-quit"
  (it "quits the selected window, then switches to the REPL"
    (let (calls)
      (cl-letf (((symbol-function 'quit-restore-window)
                 (lambda (&rest args) (push (cons 'quit args) calls)))
                ((symbol-function 'cider-switch-to-repl-buffer)
                 (lambda (&rest args) (push (cons 'repl args) calls))))
        (cider-test-result-buffer-quit))
      (expect (reverse calls) :to-equal (list (list 'quit (selected-window)) '(repl))))))

(describe "cider-pprint-eval-sexp-at-point"
  (defun cider-tests--pprint (pos enclosing)
    "Run the command at POS of \"x {a} y\"; ENCLOSING says whether a sexp encloses."
    (let (called)
      (with-temp-buffer
        (insert "x {a} y")
        (goto-char pos)
        (cl-letf (((symbol-function 'sp-get-enclosing-sexp)
                   (lambda (&rest _) (when enclosing (list :end (1+ (point))))))
                  ((symbol-function 'call-interactively)
                   (lambda (cmd &rest _) (setq called (list cmd (point) evil-move-beyond-eol)))))
          (let ((evil-move-beyond-eol nil))
            (cider-pprint-eval-sexp-at-point))
          (expect (point) :to-be pos)))
      called))

  (it "steps inside an opening bracket and evaluates up to the enclosing end"
    (expect (cider-tests--pprint 3 t) :to-equal '(cider-pprint-eval-last-sexp 5 t)))

  (it "evaluates up to the enclosing end from inside"
    (expect (cider-tests--pprint 1 t) :to-equal '(cider-pprint-eval-last-sexp 2 t)))

  (it "stays inside the bracket at top level"
    (expect (cider-tests--pprint 3 nil) :to-equal '(cider-pprint-eval-last-sexp 4 t))))

(describe "kill-cider-buffers"
  (defun cider-tests--kill (arg repls)
    "Run the command with ARG over throwaway buffers; REPLS says cider has one."
    (let* ((repl (generate-new-buffer "*cider-repl kc*"))
           (nrepl (generate-new-buffer "*nrepl-server kc*"))
           (other (generate-new-buffer "kc-bystander"))
           (refuse (lambda () nil))
           quits msgs)
      (unwind-protect
          (cider-tests--with-nrepl-names
           (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (list repl other nrepl)))
                     ((symbol-function 'cider-repls) (lambda (&rest _) (when repls (list repl))))
                     ((symbol-function 'cider-current-dir) (lambda () "/proj/"))
                     ((symbol-function 'nrepl-make-buffer-name)
                      (lambda (&rest args)
                        (when (equal args '(" *nrepl-server %s*" nil :no-dup))
                          (buffer-name nrepl))))
                     ((symbol-function 'get-buffer-window)
                      (lambda (b &rest _) (when (eq b repl) 'win)))
                     ((symbol-function 'quit-window) (lambda (&rest args) (push args quits)))
                     ((symbol-function 'message) (lambda (&rest args) (push args msgs))))
             (let ((kill-buffer-query-functions (list refuse)))
               (kill-cider-buffers arg)))
           (list :live (mapcar #'buffer-live-p (list repl nrepl other))
                 :quits quits :msgs msgs))
        (dolist (b (list repl nrepl other))
          (when (buffer-live-p b) (kill-buffer b))))))

  (it "kills every *cider*/*nrepl* buffer with ARG, no questions asked"
    (expect (cider-tests--kill 'all nil)
            :to-equal '(:live (nil nil t) :quits ((:kill win))
                        :msgs (("killing all CIDER REPLs")))))

  (it "kills the project's REPLs and their nREPL server without ARG"
    (expect (cider-tests--kill nil t)
            :to-equal '(:live (nil nil t) :quits ((:kill win))
                        :msgs (("killing REPLs for %s" "/proj/")))))

  (it "kills nothing when the project has no REPL"
    (expect (plist-get (cider-tests--kill nil nil) :live) :to-equal '(t t t))))

(describe "clojure-set-completion-at-point-h"
  (it "builds the combined capf, replaces the singles, keeps it local"
    (let (hooked)
      (fmakunbound 'cape-cider-lsp-yas)
      (unwind-protect
          (cl-letf (((symbol-function 'cape-capf-super)
                     (lambda (&rest fns) (lambda () (list 'super fns))))
                    ((symbol-function 'cape-completion-at-point-functions-h)
                     (lambda () (setq hooked t))))
            (with-temp-buffer
              (setq-local completion-at-point-functions
                          '(lsp-completion-at-point cider-complete-at-point
                                                    yasnippet-capf t))
              (clojure-set-completion-at-point-h)
              (expect completion-at-point-functions :to-equal '(cape-cider-lsp-yas t))
              (expect (funcall 'cape-cider-lsp-yas)
                      :to-equal '(super (cider-complete-at-point-maybe
                                         lsp-completion-at-point-maybe yasnippet-capf)))
              (expect hooked :to-be t)
              (expect completion-styles :to-equal '(orderless partial-completion cider))
              (expect (local-variable-p 'completion-styles) :to-be t)))
        (fmakunbound 'cape-cider-lsp-yas)))))

(describe "cider-complete-at-point-maybe"
  (it "nil when disconnected, delegates when connected"
    (cl-letf (((symbol-function 'cider-connected-p) #'ignore))
      (expect (cider-complete-at-point-maybe) :to-be nil))
    (cl-letf (((symbol-function 'cider-connected-p) (lambda () t))
              ((symbol-function 'cider-complete-at-point) (lambda () 'capf)))
      (expect (cider-complete-at-point-maybe) :to-equal 'capf))))

(describe "cider-eval-sexp-at-point*"
  (defun cider-tests--eval-at (text pos)
    (let (called)
      (with-temp-buffer
        (lisp-mode)
        (insert text)
        (goto-char pos)
        (cl-letf (((symbol-function 'cider-eval-last-sexp)
                   (lambda (&rest _) (setq called (list 'last (point)))))
                  ((symbol-function 'cider-eval-sexp-at-point)
                   (lambda (&rest _) (setq called (list 'at (point)))))
                  ((symbol-function 'sp-beginning-of-sexp)
                   (lambda (&rest _) (goto-char (1+ (nth 1 (syntax-ppss)))))))
          (cider-eval-sexp-at-point*)))
      called))

  (it "evaluates the sexp a closing bracket ends"
    (expect (cider-tests--eval-at "(a (b c))" 8) :to-equal '(last 9))
    (expect (cider-tests--eval-at "[x]" 3) :to-equal '(last 4)))

  (it "evaluates the sexp an opening bracket starts"
    (expect (cider-tests--eval-at "(a (b c))" 4) :to-equal '(at 4))
    (expect (cider-tests--eval-at "[x]" 1) :to-equal '(at 1)))

  (it "evaluates the sexp around a symbol"
    (expect (cider-tests--eval-at "(a (b c))" 7) :to-equal '(at 4))))

(describe "clojure-project-root-path-poly"
  (it "prefers the Polylith workspace root when present"
    (let (asked)
      (cl-letf (((symbol-function 'locate-dominating-file)
                 (lambda (file name) (setq asked (list file name))
                   (when (equal name "workspace.edn") "/ws/")))
                ((symbol-function 'clojure-project-root-path)
                 (lambda (&optional dir) (list 'root dir))))
        (expect (clojure-project-root-path-poly "/elsewhere/")
                :to-equal '(root "/ws/"))
        (expect asked :to-equal '("." "workspace.edn")))))

  (it "falls back to the vanilla resolution"
    (cl-letf (((symbol-function 'locate-dominating-file) #'ignore)
              ((symbol-function 'clojure-project-root-path)
               (lambda (&optional dir) (list 'root dir))))
      (expect (clojure-project-root-path-poly "/proj/")
              :to-equal '(root "/proj/")))))

(describe "org-edit-special-for-clojure-a"
  (defun cider-tests--org-edit (type lang nrepl sessions)
    "Advise an edit of a TYPE block in LANG with :nrepl-host NREPL among SESSIONS."
    (let (calls)
      (cl-letf (((symbol-function 'org-element-at-point) (lambda (&rest _) 'el))
                ((symbol-function 'org-element-context)
                 (lambda (&optional e) (when (eq e 'el) 'ctx)))
                ((symbol-function 'org-element-type) (lambda (x) (when (eq x 'ctx) type)))
                ((symbol-function 'org-element-property)
                 (lambda (p e) (when (and (eq p :language) (eq e 'el)) lang)))
                ((symbol-function 'org-babel-get-src-block-info)
                 (lambda (&rest _)
                   (list lang "body" (when nrepl (list (cons :nrepl-host nrepl))))))
                ((symbol-function 'sesman-sessions)
                 (lambda (sys) (when (eq sys 'CIDER) sessions)))
                ((symbol-function 'sesman-link-session)
                 (lambda (sys ses) (push (list 'link sys ses) calls)))
                ((symbol-function 'cider-connect-clj)
                 (lambda (params) (push (list 'connect params) calls))))
        (org-edit-special-for-clojure-a (lambda (arg) (push (list 'edit arg) calls)) 'arg)
        (reverse calls))))

  (it "only edits blocks that are not clojure with an :nrepl-host"
    (expect (cider-tests--org-edit 'src-block "python" "localhost:7888" nil)
            :to-equal '((edit arg)))
    (expect (cider-tests--org-edit 'example-block "clojure" "localhost:7888" nil)
            :to-equal '((edit arg)))
    (expect (cider-tests--org-edit 'src-block "clojure" nil nil)
            :to-equal '((edit arg)))
    (expect (cider-tests--org-edit 'src-block "clojure" 7888 nil)
            :to-equal '((edit arg))))

  (it "links the session of the block's host and port"
    (expect (cider-tests--org-edit 'src-block "clojure" "localhost:7888"
                                   '(("other:localhost:9999") ("proj:localhost:7888" . s)))
            :to-equal '((edit arg) (link CIDER ("proj:localhost:7888" . s)))))

  (it "connects when no session serves the block's host and port"
    (expect (cider-tests--org-edit 'src-block "clojure" "localhost:7888"
                                   '(("other:localhost:9999")))
            :to-equal '((edit arg) (connect (:host "localhost" :port 7888)))))

  (it "does not take a longer port for the block's port"
    (expect (cider-tests--org-edit 'src-block "clojure" "localhost:788"
                                   '(("proj:localhost:7888")))
            :to-equal '((edit arg) (connect (:host "localhost" :port 788))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
