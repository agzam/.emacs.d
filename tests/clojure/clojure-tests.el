;;; tests/clojure/clojure-tests.el --- clojure/autoload/clojure.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

;; Special before the source loads, as their packages make them in a real session.
(defvar clojure-align-forms-automatically nil)
(defvar edit-indirect-guess-mode-function nil)
(defvar edit-indirect-before-commit-hook nil)
(defvar git-link-default-branch nil)
(defvar cider-mode-map (make-sparse-keymap))
(defvar lsp-mode)

;; set-lookup-handlers! comes from the lookup module in real boots.
(load-module-file "modules/lookup/autoload/lookup.el")
(load-module-file "modules/clojure/autoload/clojure.el")

(describe "clj-str delimiters (separedit glue)"
  (it "remove strips the per-line quotes of a (str ...) block body"
    (with-temp-buffer
      (insert "\"line one \"\n  \"line two\"")
      (clj-str-remove-delimiters nil)
      (expect (buffer-string) :to-equal "line one \nline two")))

  (it "restore round-trips a plain block back to quoted lines"
    (with-temp-buffer
      (insert "line one\nline two")
      (clj-str-restore-delimiters)
      (expect (buffer-string) :to-equal "\"line one \"\n\"line two\"")))

  (it "restore turns whitespace-only lines into literal newlines"
    (with-temp-buffer
      (insert "top\n   \nbottom")
      (clj-str-restore-delimiters)
      (expect (buffer-string) :to-equal "\"top \"\n\"\\n \"\n\"bottom\"")))

  (it "restore drops the indentation edit-indirect adds, wherever point is"
    (with-temp-buffer
      (insert "  foo\n  bar")
      (goto-char (point-min))
      (clj-str-restore-delimiters)
      (expect (buffer-string) :to-equal "\"foo \"\n\"bar\"")))

  (it "remove after restore gives the lines back, spaced for str"
    (tc/checking "str round trip" (:num-tests 100 :max-size 10)
        [lines (gen/not-empty (gen/list (gen/not-empty gen/string-alphanumeric)))]
      (with-temp-buffer
        (insert (string-join lines "\n"))
        (clj-str-restore-delimiters)
        (clj-str-remove-delimiters nil)
        (expect (split-string (buffer-string) "\n")
                :to-equal (append (mapcar (lambda (l) (concat l " ")) (butlast lines))
                                  (last lines)))))))

(describe "edn-string->json"
  (defun clojure-tests--edn->json-via-cat (edn)
    "Run `edn-string->json' on EDN through a real sh, with cat in place of jet."
    (cl-letf (((symbol-function 'shell-command-to-string)
               (lambda (cmd)
                 (expect (string-suffix-p " | jet --from edn --to json" cmd) :to-be t)
                 (with-temp-buffer
                   (call-process "/bin/sh" nil t nil "-c"
                                 (string-replace "jet --from edn --to json" "cat" cmd))
                   (buffer-string)))))
      (string-remove-suffix "\n" (edn-string->json edn))))

  (it "hands jet an EDN string with a quote unchanged"
    (expect (clojure-tests--edn->json-via-cat "'") :to-equal "'"))

  (it "hands jet any EDN text unchanged"
    (tc/checking "shell pipe" (:num-tests 50 :max-size 12)
        [parts (gen/list (gen/elements '("a" "{:k 1}" " " "'" "\"" "\\n" "\\" "$x" "`" "%s")))]
      (let ((edn (apply #'concat parts)))
        (expect (clojure-tests--edn->json-via-cat edn) :to-equal edn)))))

(describe "clojure-unalign"
  ;; NB \s- matches whitespace syntax only; in lisp/clojure newline is
  ;; comment-end syntax (>), so alignment runs collapse but line structure
  ;; is preserved.  Single-line input keeps the assertion unambiguous.
  (it "collapses in-line alignment whitespace and re-indents without lsp"
    (with-temp-buffer
      (lisp-mode)                       ; sexp-aware indent, no clojure-mode dep
      (insert "(:a    1    :bb   22)")
      (clojure-unalign (point-min) (point-max))
      (expect (buffer-string) :to-equal "(:a 1 :bb 22)")))

  (it "leaves text outside the region alone"
    (with-temp-buffer
      (lisp-mode)
      (insert "(x    y)\n(a    b)")
      (clojure-unalign 1 9)
      (expect (buffer-string) :to-equal "(x y)\n(a    b)")))

  (it "indents with automatic alignment off"
    (let ((clojure-align-forms-automatically t) seen)
      (cl-letf (((symbol-function 'indent-region)
                 (lambda (&rest _) (setq seen (list clojure-align-forms-automatically)))))
        (with-temp-buffer
          (insert "(:a    1)")
          (clojure-unalign (point-min) (point-max))))
      (expect seen :to-equal '(nil))))

  (it "keeps the tokens of a line and single-spaces them"
    (tc/checking "unalign tokens" (:num-tests 100 :max-size 10)
        [tokens (gen/not-empty (gen/list (gen/elements '("a" ":bb" "12" "\"s\"" "x-y"))))
         gaps (gen/list (gen/elements '(" " "  " "    " "\t" " \t ")))]
      (let ((text (concat "("
                          (car tokens)
                          (apply #'concat
                                 (seq-map-indexed
                                  (lambda (tok i) (concat (or (nth i gaps) " ") tok))
                                  (cdr tokens)))
                          ")")))
        (with-temp-buffer
          (lisp-mode)
          (insert text)
          (clojure-unalign (point-min) (point-max))
          (expect (split-string (buffer-substring 2 (1- (point-max))))
                  :to-equal tokens)
          (expect (string-match-p "  \\|\t" (buffer-string)) :to-be nil)))))

  (it "prefers lsp indentation in lsp buffers"
    (let (lsp-ranged)
      (cl-letf (((symbol-function 'lsp--indent-lines)
                 (lambda (beg end) (setq lsp-ranged (list beg end)))))
        (with-temp-buffer
          (setq-local lsp-mode t)
          (insert "(:a    1)")
          (clojure-unalign (point-min) (point-max))
          (expect lsp-ranged :to-be-truthy))))))

(describe "add-edn-imenu-regexp-h"
  (it "adds the keyword pattern in .edn buffers only"
    (with-temp-buffer
      (setq-local imenu-generic-expression nil)
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/tmp/deps.edn")))
        (add-edn-imenu-regexp-h))
      (expect imenu-generic-expression :to-be-truthy))
    (with-temp-buffer
      (setq-local imenu-generic-expression '((nil "^(def \\(\\S-+\\)" 1)))
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/tmp/deps.edn")))
        (add-edn-imenu-regexp-h))
      (expect (length imenu-generic-expression) :to-be 2)
      (expect (car imenu-generic-expression) :to-equal '(nil "^(def \\(\\S-+\\)" 1)))
    (with-temp-buffer
      (setq-local imenu-generic-expression nil)
      (cl-letf (((symbol-function 'buffer-file-name)
                 (lambda (&optional _) "/tmp/core.clj")))
        (add-edn-imenu-regexp-h))
      (expect imenu-generic-expression :to-be nil))))

(describe "clojure-lookup-handlers-h"
  (it "registers init fns for every clojure mode incl. the ts variants"
    (clojure-lookup-handlers-h)
    (unwind-protect
        (dolist (mode '(clojure-mode clojure-ts-mode cider-repl-mode
                        clojure-ts-clojurescript-mode))
          (expect (fboundp (intern (format "lookup--init-%s-handlers-h" mode)))
                  :to-be-truthy))
      (set-lookup-handlers! '(clojure-mode
                              clojurec-mode
                              clojurescript-mode
                              cider-clojure-interaction-mode
                              cider-repl-mode
                              clojure-ts-mode
                              clojure-ts-clojurec-mode
                              clojure-ts-clojurescript-mode)
        nil))))

(describe "clojure-wrap-rich-comment"
  ;; sp fns stubbed with elisp equivalents; lisp-mode gives the syntax.
  (defun clojure-tests--wrap-stubs (thunk)
    (cl-letf (((symbol-function 'sp-backward-up-sexp)
               (lambda (&rest _) (ignore-errors (backward-up-list) t)))
              ((symbol-function 'sp-mark-sexp)
               (lambda (&rest _)
                 (set-mark (point))
                 (forward-sexp)
                 (activate-mark)
                 (exchange-point-and-mark))))
      (funcall thunk)))

  (it "wraps the sexp at point in (comment ...)"
    (clojure-tests--wrap-stubs
     (lambda ()
       (with-temp-buffer
         (lisp-mode)
         (insert "(def x 1)")
         (goto-char 5)
         (clojure-wrap-rich-comment)
         (expect (buffer-string) :to-match "\\`(comment \n(def x 1))\\'")))))

  (it "unwraps when already inside a (comment ...) block"
    (clojure-tests--wrap-stubs
     (lambda ()
       (with-temp-buffer
         (lisp-mode)
         (insert "(comment (def x 1))")
         (goto-char 12)
         (clojure-wrap-rich-comment)
         (expect (string-trim (buffer-string)) :to-equal "(def x 1)")))))

  (it "unwraps the nearest (comment ...) inside another form"
    (clojure-tests--wrap-stubs
     (lambda ()
       (with-temp-buffer
         (lisp-mode)
         (insert "(do (comment (def x 1)))")
         (goto-char 16)
         (clojure-wrap-rich-comment)
         (expect (buffer-string) :to-equal "(do (def x 1))")))))

  (it "keeps the closing parens of inner lines when unwrapping"
    (clojure-tests--wrap-stubs
     (lambda ()
       (with-temp-buffer
         (lisp-mode)
         (insert "(comment\n(a)\n(b))")
         (goto-char 11)
         (clojure-wrap-rich-comment)
         (expect (buffer-string) :to-equal "(a)\n(b)")))))

  (it "formats the result in lsp buffers"
    (let (formatted)
      (clojure-tests--wrap-stubs
       (lambda ()
         (cl-letf (((symbol-function 'call-interactively)
                    (lambda (cmd &rest _) (setq formatted cmd))))
           (with-temp-buffer
             (lisp-mode)
             (setq-local lsp-mode t)
             (insert "(def x 1)")
             (goto-char 5)
             (clojure-wrap-rich-comment)))))
      (expect formatted :to-be 'lsp-format-region)))

  (it "unwraps what it wrapped"
    (let ((sexp (gen/fmap
                 (lambda (s) (concat "(" s ")"))
                 (gen/recursive-gen
                  (lambda (inner)
                    (gen/fmap
                     (lambda (parts)
                       (concat "("
                               (mapconcat (lambda (p) (concat (elt p 0) (elt p 1))) parts "")
                               "x)"))
                     (gen/list (gen/tuple inner (gen/elements '(" " "\n" "\n  "))))))
                  (gen/elements '("a" ":k" "12" "\"s\""))))))
      (tc/checking "wrap round trip" (:num-tests 100 :max-size 8)
          [text sexp]
        (clojure-tests--wrap-stubs
         (lambda ()
           (with-temp-buffer
             (lisp-mode)
             (insert text)
             (goto-char (point-min))
             (let ((transient-mark-mode nil))
               (clojure-wrap-rich-comment)
               (expect (buffer-string) :to-equal (concat "(comment \n" text ")"))
               (goto-char (point-min))
               (clojure-wrap-rich-comment))
             (expect (buffer-string) :to-equal text))))))))

(describe "clojure-edn-json-transform"
  (defun clojure-tests--jet (text pos &rest opts)
    "Run the command at POS of TEXT; OPTS: :json-mode, :from-json, :region, :no-jet."
    (let (args)
      (with-temp-buffer
        (lisp-mode)
        (set-syntax-table (copy-syntax-table))
        (modify-syntax-entry ?{ "(}")
        (modify-syntax-entry ?} "){")
        (insert text)
        (goto-char pos)
        (when (plist-get opts :json-mode) (setq major-mode 'json-mode))
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (p &rest _) (when (and (equal p "jet") (not (plist-get opts :no-jet)))
                                         "/bin/jet")))
                  ((symbol-function 'call-process-region)
                   (lambda (&rest a) (setq args a)))
                  ((symbol-function 'sp-end-of-sexp)
                   (lambda (&rest _) (up-list) (backward-char)))
                  ((symbol-function 'sp-beginning-of-sexp)
                   (lambda (&rest _) (backward-up-list) (forward-char))))
          (let ((transient-mark-mode t))
            (when-let* ((region (plist-get opts :region)))
              (set-mark (car region))
              (goto-char (cdr region))
              (activate-mark))
            (clojure-edn-json-transform (plist-get opts :from-json)))
          (list :args args :point (point))))))

  (it "pipes the map at point from EDN to JSON"
    (let ((res (clojure-tests--jet "x {:a [1]} y" 3)))
      (expect (plist-get res :args)
              :to-equal '(3 11 "/bin/jet" :delete (t nil) :display
                            "--from" "edn" "--to" "json" "--pretty"))
      (expect (plist-get res :point) :to-be 3)))

  (it "finds the enclosing vector from inside it"
    (expect (seq-take (plist-get (clojure-tests--jet "x [1 [2] 3] y" 4) :args) 2)
            :to-equal '(3 12)))

  (it "stays in the vector a closing bracket ends"
    (expect (seq-take (plist-get (clojure-tests--jet "[[2] a]" 4) :args) 2)
            :to-equal '(2 5)))

  (it "converts the active region"
    (expect (seq-take (plist-get (clojure-tests--jet "abcdef" 1 :region '(2 . 5)) :args) 2)
            :to-equal '(2 5)))

  (it "goes from JSON to EDN in json-mode or with a prefix argument"
    (let ((json-params '("--from" "json" "--to" "edn" "--keywordize"
                         "#(cond-> % (not (clojure.string/starts-with? % \"@\")) (keyword))"
                         "--pretty")))
      (expect (nthcdr 6 (plist-get (clojure-tests--jet "{}" 1 :json-mode t) :args))
              :to-equal json-params)
      (expect (nthcdr 6 (plist-get (clojure-tests--jet "{}" 1 :from-json t) :args))
              :to-equal json-params)))

  (it "demands the jet CLI"
    (expect (clojure-tests--jet "{}" 1 :no-jet t) :to-throw 'error '("jet cli not found"))))

(describe "clj-edit-ns-header"
  (defun clojure-tests--edit-ns (typed &optional commit-mode)
    "Edit the ns header, type TYPED, commit in COMMIT-MODE; return texts and calls."
    (let ((src (generate-new-buffer " *clojure-tests src*"))
          (edit (generate-new-buffer " *clojure-tests ns edit*"))
          (edit-indirect-before-commit-hook nil)
          (cider-mode-map (define-keymap "C-c C-e" #'eval-last-sexp))
          mapped indirect insert-state sorted reindented)
      (unwind-protect
          (with-current-buffer src
            (lisp-mode)
            (insert "(ns foo.core\n  (:require [a.b :as ab]))\n\n(defn f [])")
            (goto-char (point-max))
            (cl-letf (((symbol-function 'cljr--goto-ns) (lambda () (goto-char (point-min))))
                      ((symbol-function 'sp-select-next-thing)
                       (lambda (&rest _) (set-mark (point)) (forward-sexp)))
                      ((symbol-function 'map!)
                       (lambda (&rest args)
                         (setq mapped (list (car args) (eq (cadr args) cider-mode-map)
                                            (cddr args)))))
                      ((symbol-function 'edit-indirect-region)
                       (lambda (beg end display)
                         (setq indirect (list beg end display display-buffer-overriding-action
                                              (with-temp-buffer
                                                (funcall edit-indirect-guess-mode-function src 1 2)
                                                major-mode)))
                         (with-current-buffer edit
                           (lisp-mode)
                           (insert (with-current-buffer src (buffer-substring beg end))))
                         edit))
                      ((symbol-function 'sp-end-of-sexp)
                       (lambda (&rest _) (up-list) (backward-char)))
                      ((symbol-function 'evil-insert-state) (lambda (&rest _) (setq insert-state t)))
                      ((symbol-function 'sp-reindent) (lambda (&rest _) (setq reindented t)))
                      ((symbol-function 'clojure-sort-ns) (lambda () (setq sorted t))))
              (clj-edit-ns-header)
              (list :point (point) :mapped mapped :indirect indirect :insert insert-state
                    :local-cc (with-current-buffer edit (key-binding (kbd "C-c C-c")))
                    :local-ck (with-current-buffer edit (key-binding (kbd "C-c C-k")))
                    :local-ce (with-current-buffer edit (key-binding (kbd "C-c C-e")))
                    :global-cc (keymap-lookup cider-mode-map "C-c C-c")
                    :commit (with-current-buffer edit
                              (insert typed)
                              (setq major-mode (or commit-mode 'clojure-mode))
                              (goto-char (point-min))
                              (run-hooks 'edit-indirect-before-commit-hook)
                              (list (buffer-string) sorted edit-indirect-before-commit-hook
                                    reindented)))))
        (kill-buffer src)
        (kill-buffer edit))))

  (it "opens the ns form in a popped-up indirect buffer in its mode"
    (let ((res (clojure-tests--edit-ns "")))
      (expect (plist-get res :indirect)
              :to-equal '(1 40 :display-buffer (display-buffer-pop-up-window) lisp-mode))
      (expect (plist-get res :point) :to-be 53)
      (expect (plist-get res :insert) :to-be t)
      (expect (plist-get res :mapped) :to-equal '(:map t ("C-c C-k" nil)))))

  (it "binds commit and abort in the edit buffer only"
    (let ((res (clojure-tests--edit-ns "")))
      (expect (plist-get res :local-cc) :to-be 'edit-indirect-commit)
      (expect (plist-get res :local-ck) :to-be 'edit-indirect-abort)
      (expect (plist-get res :local-ce) :to-be 'eval-last-sexp)
      (expect (plist-get res :global-cc) :to-be nil)))

  (it "joins the dangling paren and sorts the ns on commit, once"
    (pcase-let ((`(,text ,sorted ,hook ,reindented)
                 (plist-get (clojure-tests--edit-ns "[c.d :as cd]\n  ") :commit)))
      (expect text :to-match
              "\\`(ns foo.core\n  (:require \\[a.b :as ab\\]\n[ \t]+\\[c.d :as cd\\]))\\'")
      (expect sorted :to-be t)
      (expect reindented :to-be t)
      (expect hook :to-be nil)))

  (it "leaves a commit outside clojure modes alone"
    (pcase-let ((`(,text ,sorted)
                 (plist-get (clojure-tests--edit-ns "[c.d :as cd]\n  " 'text-mode) :commit)))
      (expect text :to-match "cd\\]\n  ))\\'")
      (expect sorted :to-be nil))))

(describe "clj-fully-qualified-symbol-with-gh-link"
  (defun clojure-tests--gh-link (arg)
    (let ((real-require (symbol-function 'require))
          branch inhibited for-req kills msgs required)
      (cl-letf (((symbol-function 'require)
                   (lambda (f &rest args)
                     (if (eq f 'git-link) (push f required) (apply real-require f args))))
                  ((symbol-function 'magit-main-branch) (lambda () "main"))
                  ((symbol-function 'git-link-kill)
                   (lambda () (setq branch git-link-default-branch)
                     "https://gh/o/r/blob/x%20y.clj#L1"))
                  ((symbol-function 'clj-fully-qualified-symbol-at-point)
                   (lambda (req cb) (setq for-req (list req) inhibited inhibit-message)
                     (funcall cb "foo/bar")))
                  ((symbol-function 'message) (lambda (&rest args) (push args msgs)))
                  ((symbol-function 'kill-new) (lambda (s &rest _) (push s kills))))
          (list :ret (clj-fully-qualified-symbol-with-gh-link arg)
                :branch branch :inhibited inhibited :for-req for-req :kills kills
                :msgs msgs :required required))))

  (it "copies a markdown link from the symbol to its line on GitHub"
    (expect (clojure-tests--gh-link nil)
            :to-equal '(:ret "[foo/bar](https://gh/o/r/blob/x y.clj#L1)" :branch nil
                        :inhibited t :for-req (nil)
                        :kills ("[foo/bar](https://gh/o/r/blob/x y.clj#L1)")
                        :msgs (("[foo/bar](https://gh/o/r/blob/x y.clj#L1)"))
                        :required (git-link))))

  (it "links the main branch with a prefix argument"
    (expect (plist-get (clojure-tests--gh-link t) :branch) :to-equal "main")))

(describe "clj-zprint-region"
  (it "replaces the region with zprint's output"
    (let (args)
      (cl-letf (((symbol-function 'shell-command-on-region)
                 (lambda (&rest a) (setq args a))))
        (clj-zprint-region 3 9))
      (expect args
              :to-equal
              '(3 9 "clj -Sdeps '{:deps {zprint/zprint {:mvn/version \"1.3.0\"}}}' -M -m zprint.main 2>/dev/null"
                  nil t)))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
