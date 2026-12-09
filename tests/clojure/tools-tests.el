;;; tests/clojure/tools-tests.el --- clojure/autoload/tools.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/clojure/autoload/tools.el")

(require 'test-check)

(defun tools-tests--load-alias (out)
  "Run `cider-load-alias' with the tooling session answering OUT.
Return a plist of what it evaluated, prompted, shelled out and printed."
  (let (evaled prompted shelled printed)
    (cl-letf (((symbol-function 'cider-connected-p) (lambda () t))
              ((symbol-function 'cider-current-dir) (lambda () "/proj/"))
              ((symbol-function 'nrepl-dict-get)
               (lambda (_dict key)
                 (pcase key
                   ("out" out)
                   ("value" "synced"))))
              ((symbol-function 'cider-sync-tooling-eval)
               (lambda (form &rest _) (push form evaled) 'dict))
              ((symbol-function 'shell-command-to-string)
               (lambda (cmd) (setq shelled cmd) ":cli (from cli)\n"))
              ((symbol-function 'completing-read)
               (lambda (prompt coll pred require-match &rest _)
                 (setq prompted (list prompt coll pred require-match))
                 (car coll)))
              ((symbol-function 'print) (lambda (x &rest _) (setq printed x))))
      (cider-load-alias)
      (list :evaled (reverse evaled) :prompted prompted
            :shelled shelled :printed printed))))

(describe "cider-load-alias"
  (it "offers only :alias lines and syncs the choice"
    (let ((res (tools-tests--load-alias
                ":dev (dev tools)\n:test (tests)\nnoise line\n")))
      (expect (plist-get res :evaled)
              :to-equal
              '("(do (require '[clojure.tools.deps.cli.api :as deps.api]) (deps.api/aliases nil))"
                "(sync-deps :aliases [:dev])"))
      (expect (plist-get res :prompted)
              :to-equal
              '("Load alias in /proj/ " (":dev (dev tools)" ":test (tests)") nil t))
      (expect (plist-get res :shelled) :to-be nil)
      (expect (plist-get res :printed) :to-equal "loaded:\nsynced")))

  (it "asks the clojure CLI when the session prints no aliases"
    (let ((res (tools-tests--load-alias nil)))
      (expect (plist-get res :shelled) :to-equal "clojure -X:deps aliases")
      (expect (cadr (plist-get res :evaled)) :to-equal "(sync-deps :aliases [:cli])")))

  (it "demands a connection"
    (cl-letf (((symbol-function 'cider-connected-p) #'ignore))
      (expect (cider-load-alias) :to-throw 'user-error))))

(describe "lsp-clojure-project-tree-toggle"
  (it "pops to the tree buffer when visible"
    (let (switched)
      (defvar lsp-clojure--project-tree-buffer-name)
      (let ((lsp-clojure--project-tree-buffer-name "*Clojure Project Tree*"))
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (&rest args)
                     (when (equal args '("*Clojure Project Tree*" t)) 'win)))
                  ((symbol-function 'switch-to-buffer-other-window)
                   (lambda (buf) (setq switched buf))))
          (lsp-clojure-project-tree-toggle)
          (expect switched :to-equal "*Clojure Project Tree*")))))

  (it "invokes the package command otherwise"
    (let (called)
      (defvar lsp-clojure--project-tree-buffer-name)
      (let ((lsp-clojure--project-tree-buffer-name "*Clojure Project Tree*"))
        (cl-letf (((symbol-function 'get-buffer-window) #'ignore)
                  ((symbol-function 'call-interactively)
                   (lambda (cmd) (setq called cmd))))
          (lsp-clojure-project-tree-toggle)
          (expect called :to-be #'lsp-clojure-show-project-tree))))))

(describe "cider-storm-start-gui-styled"
  (it "sends local-connect with the configured theme and styles"
    (let (sent)
      (defvar cider-storm-flow-storm-theme)
      (defvar cider-storm-styles-path)
      (let ((cider-storm-flow-storm-theme 'light)
            (cider-storm-styles-path "/tmp/styles.css"))
        ;; the package macro isn't loaded in batch; a function stub in its
        ;; cell makes the interpreted body evaluate the eval-form eagerly
        (cl-letf (((symbol-function 'cider-storm--ensure-connected)
                   (lambda (&rest _) nil))
                  ((symbol-function 'cider-interactive-eval)
                   (lambda (form &rest _) (setq sent form))))
          (cider-storm-start-gui-styled)
          (expect sent :to-match "flow-storm.api/local-connect")
          (expect sent :to-match ":theme :light")
          (expect sent :to-match "/tmp/styles.css"))))))

(defun tools-tests--profile (mtimes)
  "Run `clj-dev-tool-profile' with result files of MTIMES (name . seconds).
Return a plist of the eval call, the timer delay and the shell command."
  (let (evaled delay opened)
    (with-temp-buffer
      (insert "(+ 1 2)")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'cider-connected-p) (lambda () t))
                ((symbol-function 'cider-current-ns) (lambda () "my.ns"))
                ((symbol-function 'cider-last-sexp)
                 (lambda (&rest _) (format "(form-at %d)" (point))))
                ((symbol-function 'cider-interactive-eval)
                 (lambda (&rest args) (setq evaled args)))
                ((symbol-function 'run-with-timer)
                 (lambda (secs repeat fn) (setq delay (list secs repeat)) (funcall fn)))
                ((symbol-function 'directory-files)
                 (lambda (dir full match &rest _)
                   (when (equal (list dir full match)
                                '("/tmp/clj-async-profiler/results/" t "\\.html\\'"))
                     (mapcar #'car mtimes))))
                ((symbol-function 'file-attributes)
                 (lambda (f &rest _)
                   (list nil nil nil nil nil (seconds-to-time (cdr (assoc f mtimes))))))
                ((symbol-function 'shell-command) (lambda (cmd &rest _) (setq opened cmd))))
        (clj-dev-tool-profile)
        (list :evaled evaled :delay delay :opened opened :point (point))))))

(describe "clj-dev-tool-profile"
  (it "profiles the sexp after point in the buffer's ns, then opens the flamegraph"
    (let ((res (tools-tests--profile '(("/r/a.html" . 10)))))
      (expect (plist-get res :evaled)
              :to-equal
              '("(do (require 'clj-async-profiler.core)(clj-async-profiler.core/profile (form-at 2)))"
                nil nil (("ns" "my.ns"))))
      (expect (plist-get res :delay) :to-equal '(0.5 nil))
      (expect (plist-get res :point) :to-be 1)
      (expect (plist-get res :opened) :to-equal "open \"file:////r/a.html\"")))

  (it "opens the newest of the result files"
    (tc/checking "newest" (:num-tests 50 :max-size 20)
        [secs (gen/not-empty (gen/set gen/nat))]
      (let* ((mtimes (mapcar (lambda (n) (cons (format "/r/%d.html" n) n)) secs))
             (newest (format "/r/%d.html" (seq-max secs))))
        (expect (plist-get (tools-tests--profile mtimes) :opened)
                :to-equal (format "open \"file:///%s\"" newest)))))

  (it "demands a connection"
    (cl-letf (((symbol-function 'cider-connected-p) #'ignore))
      (expect (clj-dev-tool-profile) :to-throw 'user-error))))

(describe "clj-dev-tool-bench"
  (it "quick-benches the sexp after point in the buffer's ns"
    (let (evaled)
      (with-temp-buffer
        (insert "(+ 1 2)")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'cider-current-ns) (lambda () "my.ns"))
                  ((symbol-function 'cider-last-sexp)
                   (lambda (&rest _) (format "(form-at %d)" (point))))
                  ((symbol-function 'cider-interactive-eval)
                   (lambda (&rest args) (setq evaled args))))
          (clj-dev-tool-bench)
          (expect (point) :to-be 1)))
      (expect evaled
              :to-equal
              '("(do (require 'criterium.core) (criterium.core/quick-bench (form-at 2)))"
                nil nil (("ns" "my.ns")))))))

(describe "cider-storm-switch-to-gui"
  (it "focuses FlowStorm through Hammerspoon without showing the output buffer"
    (let (cmd alist)
      (cl-letf (((symbol-function 'async-shell-command)
                 (lambda (c &rest _) (setq cmd c alist display-buffer-alist))))
        (cider-storm-switch-to-gui))
      (expect cmd :to-equal "hs -c 'hs.application.find(\"Flowstorm debugger\"):focus()'")
      (expect (length alist) :to-be 1)
      (expect (string-match-p (caar alist) "*Async Shell Command*<2>") :to-be 0)
      (expect (string-match-p (caar alist) "*cider-repl foo*") :to-be nil)
      (expect (cdar alist) :to-equal '(display-buffer-no-window)))))

(describe "cider-load-clojure-lib"
  (defun tools-tests--load-lib (coords picked)
    (let (evaled printed)
      (cl-letf (((symbol-function 'cider-connected-p) (lambda () t))
                ((symbol-function 'call-interactively)
                 (lambda (cmd &rest _)
                   (when (eq cmd 'neil-find-clojure-package) picked)))
                ((symbol-function 'cider-sync-tooling-eval)
                 (lambda (form &rest _) (setq evaled form) 'dict))
                ((symbol-function 'nrepl-dict-get)
                 (lambda (_d key) (when (equal key "value") "ok")))
                ((symbol-function 'print)
                 (lambda (&rest args) (setq printed args))))
        (cider-load-clojure-lib coords)
        (list evaled printed))))

  (it "adds the given coordinates and prints the result"
    (expect (tools-tests--load-lib "hiccup/hiccup {:mvn/version \"2.0\"}" nil)
            :to-equal '("(add-libs '{hiccup/hiccup {:mvn/version \"2.0\"}})"
                        ("loaded: ok" nil))))

  (it "asks neil when no coordinates are given"
    (expect (car (tools-tests--load-lib nil "a/b {:mvn/version \"1\"}"))
            :to-equal "(add-libs '{a/b {:mvn/version \"1\"}})"))

  (it "does nothing when neil picks nothing"
    (expect (tools-tests--load-lib nil nil) :to-equal '(nil nil)))

  (it "demands a connection"
    (cl-letf (((symbol-function 'cider-connected-p) #'ignore))
      (expect (cider-load-clojure-lib "a/b {}") :to-throw 'user-error))))

(describe "portal.api commands"
  (it "send their forms to the REPL"
    (let (sent)
      (cl-letf (((symbol-function 'cider-nrepl-sync-request:eval)
                 (lambda (form &rest _) (push form sent))))
        (portal.api/open)
        (portal.api/clear)
        (portal.api/close))
      (expect (reverse sent)
              :to-equal
              '("(do (ns dev) (def portal ((requiring-resolve 'portal.api/open))) (add-tap (requiring-resolve 'portal.api/submit)))"
                "(portal.api/clear)"
                "(portal.api/close)")))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
