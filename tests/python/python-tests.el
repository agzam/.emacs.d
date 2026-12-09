;;; tests/python/python-tests.el --- python/autoload/python.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)
(require 'python)
(require 'treesit)

(load-module-file "modules/python/autoload/python.el")

;; The sandboxed `doom-cache-dir' holds no grammars; read the config's own
;; build of the python grammar, and skip the treesit specs without it.
(defvar python-tests-grammar-dir
  (expand-file-name ".local/.cache/tree-sitter" test-config-root))

(defun python-tests-assume-grammar ()
  "Skip the running spec when no python grammar loads.
A property calls this before `tc/checking', which counts a skip as a failure."
  (let ((treesit-extra-load-path (cons python-tests-grammar-dir
                                       treesit-extra-load-path)))
    (assume (treesit-language-available-p 'python) "no python grammar")))

(defmacro python-tests-with-ts (text &rest body)
  "Run BODY in a temp buffer holding TEXT with a python treesit parser."
  (declare (indent 1))
  `(progn
     (python-tests-assume-grammar)
     (let ((treesit-extra-load-path (cons python-tests-grammar-dir
                                          treesit-extra-load-path)))
       (with-temp-buffer
         (insert ,text)
         (treesit-parser-create 'python)
         (goto-char (point-min))
         ,@body))))

(defun python-tests-tree (files)
  "Make a temp dir holding empty FILES (relative paths) and return it."
  (let ((root (file-name-as-directory (file-truename (make-temp-file "pyt" t)))))
    (dolist (f files)
      (make-directory (file-name-directory (expand-file-name f root)) t)
      (write-region "" nil (expand-file-name f root)))
    root))

(defmacro python-tests-visiting (file &rest body)
  "Run BODY in a temp buffer whose `buffer-file-name' is FILE."
  (declare (indent 1))
  `(with-temp-buffer
     (setq buffer-file-name ,file)
     (unwind-protect (progn ,@body)
       (set-buffer-modified-p nil)
       (setq buffer-file-name nil))))

(defconst python-tests-ident-gen
  (gen/fmap (lambda (s) (concat "n_" s)) gen/string-alphanumeric)
  "Python identifiers that are never keywords nor __init__.")

(defconst python-tests-dotted-gen
  (gen/fmap (lambda (parts) (string-join parts "."))
            (gen/not-empty (gen/list python-tests-ident-gen)))
  "Absolute dotted module names.")

(describe "python-lookup-handlers-h"
  (it "registers the lsp handlers for both python modes"
    (let (captured)
      (cl-letf (((symbol-function 'set-lookup-handlers!)
                 (lambda (&rest args) (setq captured args))))
        (python-lookup-handlers-h))
      (expect (car captured) :to-equal '(python-ts-mode python-mode))
      (expect (plist-get (cdr captured) :definition)
              :to-be #'lsp-lookup-definition-handler)
      (expect (plist-get (cdr captured) :documentation)
              :to-be #'consult-dash-doc))))

(defun python-tests-indent (n)
  "N levels of four-space indentation."
  (make-string (* 4 n) ?\s))

(describe "python-insert-ipdb"
  (it "inserts the breakpoint and a pass line at the block's indentation"
    (tc/checking "ipdb indent" (:num-tests 30)
        [depth (gen/choose 0 3)
         follow gen/boolean]
      (with-temp-buffer
        (let ((python-indent-guess-indent-offset nil)
              (python-indent-offset 4))
          (python-mode)
          (dotimes (i depth)
            (insert (python-tests-indent i) "if x:\n"))
          (insert (python-tests-indent depth) "y = 1\n")
          (let ((before (buffer-string)))
            (when follow
              (save-excursion (insert (python-tests-indent depth) "z = 2\n")))
            (python-insert-ipdb)
            (expect (buffer-string)
                    :to-equal
                    (concat before
                            (python-tests-indent depth)
                            "import ipdb; ipdb.set_trace()\n"
                            (python-tests-indent depth)
                            "pass  # debugger\n"
                            (python-tests-indent depth)
                            (if follow "z = 2\n" ""))))))))
  (it "keeps the line it inserts before in its block"
    (with-temp-buffer
      (let ((python-indent-guess-indent-offset nil)
            (python-indent-offset 4))
        (python-mode)
        (insert "if x:\n    z = 2\n")
        (goto-char (point-min))
        (forward-line 1)
        (python-insert-ipdb)
        (expect (buffer-string)
                :to-equal (concat "if x:\n    import ipdb; ipdb.set_trace()\n"
                                  "    pass  # debugger\n    z = 2\n"))))))

(defun python-tests-edit-imports (text &optional pos)
  "Run `python-edit-imports' on TEXT with point at POS.
Return (REGION-TEXT POINT-AFTER INDIRECT-STATE), with edit-indirect stubbed."
  (let* ((indirect (generate-new-buffer " *python-tests-indirect*"))
         (python-mode-map (copy-keymap python-mode-map))
         region insert-called)
    (unwind-protect
        (with-temp-buffer
          (insert text)
          (goto-char (or pos (point-min)))
          (cl-letf (((symbol-function 'edit-indirect-region)
                     (lambda (beg end display)
                       (setq region (list (buffer-substring beg end) display))
                       (with-current-buffer indirect
                         (insert (car region))
                         (goto-char (point-min)))
                       indirect))
                    ((symbol-function 'evil-insert-state)
                     (lambda (&rest _) (setq insert-called t))))
            (python-edit-imports))
          (list (car region)
                (point)
                (with-current-buffer indirect
                  (list :mode major-mode
                        :display (cadr region)
                        :at-end (eobp)
                        :insert insert-called
                        :abort (local-key-binding (kbd "C-c C-k"))
                        :commit (local-key-binding (kbd "C-c C-c"))
                        :mode-map-commit (keymap-lookup python-mode-map
                                                        "C-c C-c")))))
      (kill-buffer indirect))))

(defconst python-tests-header-gen
  (gen/list (gen/elements '("#!/usr/bin/env python" "# -*- coding: utf-8 -*-"
                            "\"\"\"One line doc.\"\"\""
                            "\"\"\"Doc.\n\nMore doc.\n\"\"\""
                            "'''Doc\nin quotes.'''")))
  "Lines that may precede the imports of a module.")

(defconst python-tests-import-gen
  (gen/fmap (lambda (m) (format "import %s" m)) python-tests-dotted-gen))

(defconst python-tests-from-gen
  (gen/fmap (lambda (pair) (format "from %s import %s" (aref pair 0) (aref pair 1)))
            (gen/tuple python-tests-dotted-gen python-tests-ident-gen)))

(defconst python-tests-import-block-gen
  (gen/fmap (lambda (parts)
              (string-join (cons (aref parts 0) (aref parts 1)) "\n"))
            (gen/tuple
             (gen/one-of [python-tests-import-gen python-tests-from-gen])
             (gen/list (gen/fmap
                        (lambda (pair) (concat (aref pair 0) (aref pair 1)))
                        (gen/tuple
                         (gen/elements '("" "\n" "# note\n"))
                         (gen/one-of [python-tests-import-gen
                                      python-tests-from-gen]))))))
  "Imports, maybe split by blank and comment lines, first and last an import.")

(describe "python-edit-imports"
  (it "hands exactly the import block to edit-indirect"
    (tc/checking "import block" (:num-tests 60 :max-size 8)
        [header python-tests-header-gen
         block python-tests-import-block-gen
         body (gen/elements '(:none :newline :code))]
      (let* ((text (concat (mapconcat (lambda (l) (concat l "\n")) header "")
                           block
                           (pcase body
                             (:none "")
                             (:newline "\n")
                             (:code "\nx = 1\n")))))
        (expect (car (python-tests-edit-imports text))
                :to-equal (if (eq body :none) block (concat block "\n"))))))
  (it "takes a single import line whole"
    (expect (car (python-tests-edit-imports "import os\nx = 1\n"))
            :to-equal "import os\n"))
  (it "finds the imports after a multi-line module docstring"
    (expect (car (python-tests-edit-imports "\"\"\"a\nb\n\"\"\"\nimport os\n"))
            :to-equal "import os\n"))
  (it "handles a last import without a trailing newline"
    (expect (car (python-tests-edit-imports "import a\nimport b"))
            :to-equal "import a\nimport b"))
  (it "handles an empty buffer"
    (expect (car (python-tests-edit-imports "")) :to-equal ""))
  (it "skips header comments without jumping to a later comment"
    (expect (car (python-tests-edit-imports "# a\nimport os\n# b\nx = 1\n"))
            :to-equal "import os\n"))
  (it "survives an unterminated docstring"
    (expect (car (python-tests-edit-imports "\"\"\"open\nimport os\n"))
            :to-equal "import os\n"))
  (it "stops at the first code line and leaves trailing blanks out"
    (expect (car (python-tests-edit-imports "import a\n\n# c\nx = 1\nimport b\n"))
            :to-equal "import a\n"))
  (it "binds commit and abort in the indirect buffer, not in python-mode-map"
    (expect (plist-get (nth 2 (python-tests-edit-imports "import a\n"))
                       :mode-map-commit)
            :to-be 'python-shell-send-buffer))
  (it "keeps point and sets up the indirect buffer for editing"
    (pcase-let ((`(,_ ,pt ,state)
                 (python-tests-edit-imports "import a\nimport b\nx = 1\n" 20)))
      (expect pt :to-equal 20)
      (expect (plist-get state :mode) :to-be 'python-mode)
      (expect (plist-get state :display) :to-be :display-buffer)
      (expect (plist-get state :at-end) :to-be t)
      (expect (plist-get state :insert) :to-be t)
      (expect (plist-get state :abort) :to-be #'edit-indirect-abort)
      (expect (plist-get state :commit) :to-be #'edit-indirect-commit))))

(defun python-tests-shell-capture (fn text &optional region)
  "Call FN on TEXT with REGION (BEG . END) active; return its shell call args."
  (let (captured)
    (with-temp-buffer
      (insert text)
      (let ((transient-mark-mode t))
        (if region
            (progn (goto-char (cdr region)) (set-mark (car region)))
          (deactivate-mark))
        (cl-letf (((symbol-function 'shell-command-on-region)
                   (lambda (&rest args) (setq captured args)))
                  ((symbol-function 'executable-find)
                   (lambda (cmd &rest _) (when (equal cmd "jet") "/bin/jet"))))
          (funcall fn))))
    captured))

(describe "python-to-json"
  (it "pipes the whole buffer through a python json dump, in place"
    (expect (python-tests-shell-capture #'python-to-json "{'a': 1}")
            :to-equal
            '(1 9 "python -c \"import sys, json, ast; print(json.dumps(ast.literal_eval(sys.stdin.read()), indent=2))\"" t t)))
  (it "pipes only the active region"
    (expect (seq-take (python-tests-shell-capture
                       #'python-to-json "x = {'a': 1}" '(5 . 13))
                      2)
            :to-equal '(5 13))))

(describe "python-to-edn"
  (it "pipes the whole buffer through python and jet, in place"
    (expect (python-tests-shell-capture #'python-to-edn "{'a': 1}")
            :to-equal
            '(1 9 "python -c \"import sys, json, ast; print(json.dumps(ast.literal_eval(sys.stdin.read())))\" | jet --from json --to edn --keywordize :kebab-case --no-commas" t t)))
  (it "pipes only the active region"
    (expect (seq-take (python-tests-shell-capture
                       #'python-to-edn "x = {'a': 1}" '(5 . 13))
                      2)
            :to-equal '(5 13)))
  (it "refuses to run without jet"
    (cl-letf (((symbol-function 'executable-find) #'ignore)
              ((symbol-function 'shell-command-on-region)
               (lambda (&rest _) (error "Ran without jet"))))
      (with-temp-buffer
        (expect (python-to-edn) :to-throw 'user-error '("jet not found"))))))

(defvar python-tests-ruff-cmd nil)

(defun python-tests-ruff-upcase (beg end cmd out replace)
  "Stand in for ruff: upcase BEG..END in place, record CMD, exit 0.
Signal unless OUT and REPLACE ask for the output in place of the input."
  (unless (and (null out) replace) (error "Not an in-place call"))
  (setq python-tests-ruff-cmd cmd)
  (let ((txt (buffer-substring beg end)))
    (delete-region beg end)
    (goto-char beg)
    (insert (upcase txt)))
  0)

(defun python-tests-format-lsp (features region)
  "Run `python-format' with lsp FEATURES and REGION; return what ran."
  (let (ran)
    (with-temp-buffer
      (insert "x = 1\ny = 2\n")
      (setq-local lsp-mode t)
      (let ((transient-mark-mode t))
        (if region (progn (goto-char 4) (set-mark 1)) (deactivate-mark))
        (cl-letf (((symbol-function 'lsp-feature?)
                   (lambda (f) (member f features)))
                  ((symbol-function 'lsp-format-region)
                   (lambda (&rest _) (setq ran 'region)))
                  ((symbol-function 'lsp-format-buffer)
                   (lambda (&rest _) (setq ran 'buffer)))
                  ((symbol-function 'shell-command-on-region)
                   (lambda (&rest _) (setq ran 'ruff) 0)))
          (python-format))))
    ran))

(describe "python-format"
  (it "formats only the active region through ruff"
    (tc/checking "region format" (:num-tests 60 :max-size 15)
        [pre gen/string-alphanumeric
         mid (gen/not-empty gen/string-alphanumeric)
         post gen/string-alphanumeric]
      (with-temp-buffer
        (insert pre mid post)
        (let ((transient-mark-mode t))
          (goto-char (+ 1 (length pre) (length mid)))
          (set-mark (1+ (length pre)))
          (cl-letf (((symbol-function 'shell-command-on-region)
                     #'python-tests-ruff-upcase))
            (python-format)))
        (expect (buffer-string) :to-equal (concat pre (upcase mid) post)))))
  (it "formats the whole buffer with the default ruff command"
    (let (python-tests-ruff-cmd)
      (with-temp-buffer
        (insert "x=1\ny=2\n")
        (let ((transient-mark-mode t))
          (deactivate-mark)
          (cl-letf (((symbol-function 'shell-command-on-region)
                     #'python-tests-ruff-upcase))
            (python-format)))
        (expect (buffer-string) :to-equal "X=1\nY=2\n")
        (expect python-tests-ruff-cmd :to-equal "uvx ruff format -"))))
  (it "uses the ruff command it is given"
    (let (python-tests-ruff-cmd)
      (with-temp-buffer
        (insert "x")
        (cl-letf (((symbol-function 'shell-command-on-region)
                   #'python-tests-ruff-upcase))
          (python-format "ruff format -"))
        (expect python-tests-ruff-cmd :to-equal "ruff format -"))))
  (it "signals ruff's output and keeps the buffer when ruff fails"
    (with-temp-buffer
      (insert "x=(")
      (cl-letf (((symbol-function 'shell-command-on-region)
                 (lambda (beg end &rest _)
                   (delete-region beg end)
                   (insert "boom")
                   2)))
        (expect (condition-case err (python-format)
                  (error (error-message-string err)))
                :to-match "\\`Can.t format: boom\\'"))
      (expect (buffer-string) :to-equal "x=(")))
  (it "falls back to ruff when lsp-mode was never loaded"
    (assume (not (boundp 'lsp-mode)) "another suite bound lsp-mode")
    (with-temp-buffer
      (insert "x")
      (cl-letf (((symbol-function 'shell-command-on-region)
                 #'python-tests-ruff-upcase))
        (python-format))
      (expect (buffer-string) :to-equal "X")))
  (describe "with lsp-mode on"
    (it "formats the region through lsp when the server can"
      (expect (python-tests-format-lsp '("textDocument/rangeFormatting"
                                         "textDocument/formatting")
                                       t)
              :to-be 'region))
    (it "formats the buffer through lsp without a region"
      (expect (python-tests-format-lsp '("textDocument/rangeFormatting"
                                         "textDocument/formatting")
                                       nil)
              :to-be 'buffer))
    (it "formats the buffer when the server lacks range formatting"
      (expect (python-tests-format-lsp '("textDocument/formatting") t)
              :to-be 'buffer))
    (it "uses ruff when the server cannot format"
      (expect (python-tests-format-lsp nil nil) :to-be 'ruff))))

(describe "python--path-to-dotted"
  (it "converts a slashed path to dotted notation"
    (expect (python--path-to-dotted "foo/bar/baz") :to-equal "foo.bar.baz"))
  (it "strips a trailing __init__"
    (expect (python--path-to-dotted "foo/bar/__init__") :to-equal "foo.bar"))
  (it "maps any module path, with or without __init__, to its dotted name"
    (tc/checking "dotted" (:num-tests 100 :max-size 10)
        [parts (gen/not-empty (gen/list python-tests-ident-gen))
         init gen/boolean]
      (expect (python--path-to-dotted
               (concat (string-join parts "/") (if init "/__init__" "")))
              :to-equal (string-join parts ".")))))

(describe "python--resolve-project-module"
  (it "walks the __init__.py chain to a dotted module"
    (let* ((root (python-tests-tree '("pkg/__init__.py" "pkg/sub/__init__.py"
                                      "pkg/sub/mod.py")))
           (sub (expand-file-name "pkg/sub" root)))
      (unwind-protect
          (progn
            (expect (python--resolve-project-module (expand-file-name "mod.py" sub))
                    :to-equal "pkg.sub.mod")
            (expect (python--resolve-project-module
                     (expand-file-name "__init__.py" sub))
                    :to-equal "pkg.sub"))
        (delete-directory root t)))))

(describe "python--uri-to-module"
  ;; lsp--uri-to-path strips the file:// scheme; identity is enough here.
  (it "maps stdlib, site-packages and typestub paths"
    (cl-letf (((symbol-function 'lsp--uri-to-path) #'identity))
      (expect (python--uri-to-module "/x/site-packages/foo/bar.py")
              :to-equal "foo.bar")
      (expect (python--uri-to-module "/usr/lib/python3.11/os.py")
              :to-equal "os")
      (expect (python--uri-to-module "/x/typestubs-abc/stdlib/typing.pyi")
              :to-equal "typing")))
  (it "maps any installed module path to its dotted name"
    (cl-letf (((symbol-function 'lsp--uri-to-path) #'identity))
      (tc/checking "installed module" (:num-tests 100 :max-size 8)
          [prefix (gen/elements '("/usr/lib/python3.12/"
                                  "/x/site-packages/"
                                  "/opt/lib/python3.9/site-packages/"
                                  "/p/.venv/lib/python3.11/site-packages/"
                                  "/h/typestubs-basedpyright/stdlib/"))
           parts (gen/not-empty (gen/list python-tests-ident-gen))
           init gen/boolean
           ext (gen/elements '(".py" ".pyi"))]
        (expect (python--uri-to-module
                 (concat prefix (string-join parts "/")
                         (if init "/__init__" "") ext))
                :to-equal (string-join parts ".")))))
  (it "maps a module in a virtualenv's site-packages without the site-packages part"
    (cl-letf (((symbol-function 'lsp--uri-to-path) #'identity))
      (expect (python--uri-to-module "/v/lib/python3.11/site-packages/foo.py")
              :to-equal "foo")))
  (it "maps nested stdlib and typestub modules"
    (cl-letf (((symbol-function 'lsp--uri-to-path) #'identity))
      (expect (python--uri-to-module "/usr/lib/python3.11/json/decoder.py")
              :to-equal "json.decoder")
      (expect (python--uri-to-module "/t/typestubs/stdlib/os/path.pyi")
              :to-equal "os.path")))
  (it "resolves a project file through its __init__.py chain"
    (let ((root (python-tests-tree '("app/__init__.py" "app/core.py"))))
      (unwind-protect
          (cl-letf (((symbol-function 'lsp--uri-to-path) #'identity))
            (expect (python--uri-to-module (expand-file-name "app/core.py" root))
                    :to-equal "app.core"))
        (delete-directory root t))))
  (it "returns nil for a non-python path or no path"
    (cl-letf (((symbol-function 'lsp--uri-to-path) #'identity))
      (expect (python--uri-to-module "/x/README.md") :to-be nil)
      (expect (python--uri-to-module nil) :to-be nil))))

(describe "python--current-module and python--current-package"
  :var (root)
  (before-all
    (setq root (python-tests-tree '("pkg/__init__.py" "pkg/sub/__init__.py"
                                    "pkg/sub/mod.py" "top.py"))))
  (after-all (delete-directory root t))
  (it "names a nested module and its package"
    (python-tests-visiting (expand-file-name "pkg/sub/mod.py" root)
      (expect (python--current-module) :to-equal "pkg.sub.mod")
      (expect (python--current-package) :to-equal "pkg.sub")))
  (it "takes a package's __init__.py as the package itself"
    (python-tests-visiting (expand-file-name "pkg/sub/__init__.py" root)
      (expect (python--current-module) :to-equal "pkg.sub")
      (expect (python--current-package) :to-equal "pkg.sub")))
  (it "gives a top-level module the empty package"
    (python-tests-visiting (expand-file-name "top.py" root)
      (expect (python--current-module) :to-equal "top")
      (expect (python--current-package) :to-equal "")))
  (it "returns nil in a buffer without a file"
    (with-temp-buffer
      (expect (python--current-module) :to-be nil)
      (expect (python--current-package) :to-be nil))))

(defun python-tests-parent-package (pkg)
  "The package one level above PKG, \"\" at the top."
  (if-let* ((dot (string-match "\\.[^.]*\\'" pkg)))
      (substring pkg 0 dot)
    ""))

(describe "python--resolve-module-ref"
  (it "resolves relative imports against the current package"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "a.b.c")))
      ;; single dot -> same package
      (expect (python--resolve-module-ref ".config") :to-equal "a.b.c.config")
      ;; double dot -> parent package
      (expect (python--resolve-module-ref "..config") :to-equal "a.b.config")))
  (it "passes absolute imports through untouched"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "a.b.c")))
      (expect (python--resolve-module-ref "os") :to-equal "os")))
  (it "resolves bare dots to the package itself"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "a.b.c")))
      (expect (python--resolve-module-ref ".") :to-equal "a.b.c")
      (expect (python--resolve-module-ref "..") :to-equal "a.b")))
  (it "keeps a one-letter suffix"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "a.b")))
      (expect (python--resolve-module-ref ".c") :to-equal "a.b.c")))
  (it "resolves against the empty top-level package"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "")))
      (expect (python--resolve-module-ref ".mod") :to-equal "mod")))
  (it "adds a dot by going one package up"
    (tc/checking "one more dot" (:num-tests 100 :max-size 8)
        [pkg python-tests-dotted-gen
         dots (gen/choose 1 3)
         suffix (gen/one-of [(gen/return "") python-tests-dotted-gen])]
      (let ((ref (concat (make-string dots ?.) suffix)))
        (expect (cl-letf (((symbol-function 'python--current-package)
                           (lambda () pkg)))
                  (python--resolve-module-ref (concat "." ref)))
                :to-equal
                (cl-letf (((symbol-function 'python--current-package)
                           (lambda () (python-tests-parent-package pkg))))
                  (python--resolve-module-ref ref))))))
  (it "appends a one-dot suffix to the package and keeps absolute refs"
    (tc/checking "one dot" (:num-tests 100 :max-size 8)
        [pkg python-tests-dotted-gen
         name python-tests-dotted-gen]
      (cl-letf (((symbol-function 'python--current-package) (lambda () pkg)))
        (expect (python--resolve-module-ref (concat "." name))
                :to-equal (concat pkg "." name))
        (expect (python--resolve-module-ref name) :to-equal name)))))

(defun python-tests-propertize-buffer ()
  "Give the whole buffer a face, as font-lock would."
  (put-text-property (point-min) (point-max) 'face 'bold))

(describe "python--treesit-enclosing-scope"
  (it "lists the enclosing class and function names, outermost first"
    (python-tests-assume-grammar)
    (tc/checking "scope chain" (:num-tests 40 :max-size 6)
        [levels (gen/not-empty
                 (gen/list (gen/tuple (gen/elements '("class %s:" "def %s():"))
                                      python-tests-ident-gen)))]
      (python-tests-with-ts
          (concat (string-join
                   (seq-map-indexed
                    (lambda (lv i)
                      (concat (python-tests-indent i)
                              (format (aref lv 0) (aref lv 1))))
                    levels)
                   "\n")
                  "\n" (python-tests-indent (length levels)) "zz_mark = 1\n")
        (search-forward "zz_mark")
        (expect (python--treesit-enclosing-scope)
                :to-equal (mapcar (lambda (lv) (aref lv 1)) levels)))))
  (it "returns nil at module level"
    (python-tests-with-ts "x = 1\n"
      (expect (python--treesit-enclosing-scope) :to-be nil)))
  (it "returns names without the buffer's text properties"
    (python-tests-with-ts "class A:\n    def f():\n        zz = 1\n"
      (python-tests-propertize-buffer)
      (search-forward "zz")
      (expect (equal-including-properties (python--treesit-enclosing-scope)
                                          '("A" "f"))
              :to-be t))))

(describe "python--treesit-resolve-import"
  (it "resolves a name through any form of import"
    (python-tests-assume-grammar)
    (tc/checking "imports" (:num-tests 60 :max-size 6)
        [mod python-tests-dotted-gen
         name python-tests-ident-gen
         alias python-tests-ident-gen
         form (gen/elements '(:from :from-as :import :import-as))]
      (let ((alias (concat "a_" alias)))
        (pcase-let ((`(,line ,sym ,want)
                     (pcase form
                       (:from (list (format "from %s import %s" mod name)
                                    name (concat mod "." name)))
                       (:from-as (list (format "from %s import %s as %s"
                                               mod name alias)
                                       alias (concat mod "." name)))
                       (:import (list (format "import %s" name) name name))
                       (:import-as (list (format "import %s as %s" mod alias)
                                         alias mod)))))
          (python-tests-with-ts (concat "import zz_other\n" line "\n")
            (expect (python--treesit-resolve-import sym) :to-equal want))))))
  (it "resolves a relative from-import against the current package"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "p.q")))
      (python-tests-with-ts "from .cfg import k\nfrom .. import j as jj\n"
        (expect (python--treesit-resolve-import "k") :to-equal "p.q.cfg.k")
        (expect (python--treesit-resolve-import "jj") :to-equal "p.j"))))
  (it "picks the matching name among several"
    (python-tests-with-ts "from m import a, b as c\nimport x, y as z\n"
      (expect (python--treesit-resolve-import "a") :to-equal "m.a")
      (expect (python--treesit-resolve-import "c") :to-equal "m.b")
      (expect (python--treesit-resolve-import "b") :to-be nil)
      (expect (python--treesit-resolve-import "x") :to-equal "x")
      (expect (python--treesit-resolve-import "z") :to-equal "y")
      (expect (python--treesit-resolve-import "y") :to-be nil)))
  (it "returns names without the buffer's text properties"
    (python-tests-with-ts "from m import a, b as c\nimport x as z\n"
      (python-tests-propertize-buffer)
      (dolist (case '(("a" . "m.a") ("c" . "m.b") ("z" . "x")))
        (expect (equal-including-properties
                 (python--treesit-resolve-import (car case)) (cdr case))
                :to-be t))))
  (it "returns nil for a name nothing imports"
    (python-tests-with-ts "import os\nfrom a import b\n"
      (expect (python--treesit-resolve-import "zz_absent") :to-be nil)))
  (it "returns nil without a parser"
    (with-temp-buffer
      (insert "import os\n")
      (expect (python--treesit-resolve-import "os") :to-be nil))))

;; Recorded shapes of the lsp responses python--fqn-via-lsp reads.
(s/def :lsp/uri stringp)
(s/def :lsp/location (s/keys :req-un [:lsp/uri]))
(s/def :lsp/definition-response (s/coll-of :lsp/location :kind listp))
(s/def :lsp/value stringp)
(s/def :lsp/kind stringp)
(s/def :lsp/hover-contents (s/keys :req-un [:lsp/value] :opt-un [:lsp/kind]))

(defconst python-tests-definition-fixture
  '((:uri "file:///x/site-packages/pkg/mod.py"
     :range (:start (:line 3 :character 4) :end (:line 3 :character 7)))))

(defconst python-tests-hover-fixture
  '(:kind "markdown" :value "(method) def run(self: Self@Runner) -> None"))

(defun python-tests-fqn-via-lsp (defs contents)
  "Run `python--fqn-via-lsp' on symbol run with DEFS and hover CONTENTS."
  (with-temp-buffer
    (insert "obj.run()")
    (python-tests-propertize-buffer)
    (goto-char 5)
    (cl-letf (((symbol-function 'lsp--text-document-position-params)
               (lambda () '(:pos 1)))
              ((symbol-function 'lsp-request)
               (lambda (method _params)
                 (if (equal method "textDocument/definition") defs
                   (error "Unexpected request %s" method))))
              ((symbol-function 'lsp-get) #'plist-get)
              ((symbol-function 'lsp--uri-to-path)
               (lambda (uri) (string-remove-prefix "file://" uri)))
              ((symbol-function 'lsp--make-request)
               (lambda (method _params)
                 (if (equal method "textDocument/hover") 'req
                   (error "Unexpected request %s" method))))
              ((symbol-function 'lsp--send-request)
               (lambda (req) (when (eq req 'req) 'resp)))
              ((symbol-function 'lsp:hover-contents)
               (lambda (resp) (when (eq resp 'resp) contents))))
      (python--fqn-via-lsp))))

(describe "python--fqn-via-lsp"
  (it "reads lsp responses of the recorded shapes"
    (expect python-tests-definition-fixture :to-conform-to :lsp/definition-response)
    (expect python-tests-hover-fixture :to-conform-to :lsp/hover-contents))
  (it "joins the definition module, the hover class and the symbol"
    (expect (equal-including-properties
             (python-tests-fqn-via-lsp python-tests-definition-fixture
                                       python-tests-hover-fixture)
             "pkg.mod.Runner.run")
            :to-be t))
  (it "reads hover contents from a hash table"
    (let ((cnt (make-hash-table :test #'equal)))
      (puthash "value" "def run(self: Self@Job)" cnt)
      (expect (python-tests-fqn-via-lsp python-tests-definition-fixture cnt)
              :to-equal "pkg.mod.Job.run")))
  (it "reads hover contents given as a string, and keeps the rest without a value"
    (expect (python-tests-fqn-via-lsp python-tests-definition-fixture
                                      "def run(self: Self@Job)")
            :to-equal "pkg.mod.Job.run")
    (expect (python-tests-fqn-via-lsp python-tests-definition-fixture '(:kind "markdown"))
            :to-equal "pkg.mod.run"))
  (it "leaves out the class when hover names none"
    (expect (python-tests-fqn-via-lsp python-tests-definition-fixture
                                      '(:value "def run() -> None"))
            :to-equal "pkg.mod.run"))
  (it "leaves out the module without a definition"
    (expect (python-tests-fqn-via-lsp nil python-tests-hover-fixture)
            :to-equal "Runner.run"))
  (it "returns nil when lsp signals"
    (with-temp-buffer
      (insert "run")
      (cl-letf (((symbol-function 'lsp--text-document-position-params)
                 (lambda () (error "No server"))))
        (expect (python--fqn-via-lsp) :to-be nil)))))

(defvar python-tests-fqn-root nil)

(defmacro python-tests-fqn-buffer (text &rest body)
  "Run BODY on TEXT parsed as pkg/mod.py under `python-tests-fqn-root'."
  (declare (indent 1))
  `(python-tests-with-ts ""
     (python-tests-visiting (expand-file-name "pkg/mod.py" python-tests-fqn-root)
       (insert ,text)
       (treesit-parser-create 'python)
       (goto-char (point-min))
       (let ((kill-ring nil) (kill-ring-yank-pointer nil)
             (interprogram-cut-function nil))
         ,@body))))

(describe "python-fully-qualified-symbol-at-point"
  (before-all
    (setq python-tests-fqn-root
          (python-tests-tree '("pkg/__init__.py" "pkg/mod.py"))))
  (after-all (delete-directory python-tests-fqn-root t))
  (it "names a definition by module and enclosing scope, and copies it"
    (python-tests-fqn-buffer "class A:\n    def run(self):\n        pass\n"
      (search-forward "def ")
      (spy-on 'message)
      (expect (python-fully-qualified-symbol-at-point) :to-equal "pkg.mod.A.run")
      (expect 'message :to-have-been-called-with "pkg.mod.A.run")
      (expect (car kill-ring) :to-equal "pkg.mod.A.run")))
  (it "hands the name to a callback instead of copying it"
    (python-tests-fqn-buffer "def go():\n    pass\n"
      (search-forward "def ")
      (let (got)
        (python-fully-qualified-symbol-at-point (lambda (fqn) (setq got fqn)))
        (expect got :to-equal "pkg.mod.go")
        (expect kill-ring :to-be nil))))
  (it "does not take a def keyword for a definition name"
    (python-tests-fqn-buffer "def go():\n    pass\n"
      (expect (python-fully-qualified-symbol-at-point) :to-be nil)))
  (it "resolves a used name through its import"
    (python-tests-fqn-buffer "from a.b import c\nc()\n"
      (python-tests-propertize-buffer)
      (forward-line 1)
      (expect (equal-including-properties
               (python-fully-qualified-symbol-at-point) "a.b.c")
              :to-be t)))
  (it "falls back to lsp without a parser"
    (with-temp-buffer
      (insert "run")
      (goto-char 1)
      (setq-local lsp-mode t)
      (let ((kill-ring nil) (kill-ring-yank-pointer nil)
            (interprogram-cut-function nil))
        (cl-letf (((symbol-function 'lsp-workspaces) (lambda () '(ws)))
                  ((symbol-function 'python--fqn-via-lsp) (lambda () "x.run")))
          (expect (python-fully-qualified-symbol-at-point) :to-equal "x.run")))))
  (it "skips lsp when no workspace serves the buffer"
    (with-temp-buffer
      (insert "run")
      (goto-char 1)
      (setq-local lsp-mode t)
      (cl-letf (((symbol-function 'lsp-workspaces) #'ignore)
                ((symbol-function 'python--fqn-via-lsp) (lambda () "x.run")))
        (expect (python-fully-qualified-symbol-at-point) :to-be nil))))
  (it "reports failure and returns nil"
    (with-temp-buffer
      (insert "run")
      (goto-char 1)
      (spy-on 'message)
      (expect (python-fully-qualified-symbol-at-point) :to-be nil)
      (expect 'message :to-have-been-called-with "Could not resolve FQN"))))

(describe "python-fix-all"
  (it "saves, runs ruff F401 against the buffer file, and reverts"
    (let (captured)
      (cl-letf (((symbol-function 'save-buffer)
                 (lambda (&rest _) (push 'save captured)))
                ((symbol-function 'revert-buffer)
                 (lambda (&rest args) (push (cons 'revert args) captured)))
                ((symbol-function 'shell-command)
                 (lambda (cmd &rest _) (push cmd captured))))
        (with-temp-buffer
          (setq buffer-file-name "/tmp/foo.py")
          (python-fix-all)
          (setq buffer-file-name nil)
          (expect (reverse captured)
                  :to-equal '(save
                              "ruff check --select F401 --fix /tmp/foo.py"
                              (revert t t t))))))))

(describe "python path specs"
  (s/fdef python--path-to-dotted
    :args (s/cat :rel-path stringp)
    :ret stringp
    :fn (lambda (%) (not (string-search "/" (plist-get % :ret)))))
  (s/fdef python--resolve-module-ref
    :args (s/cat :ref stringp)
    :ret stringp)
  (it "python--path-to-dotted returns a slash-free string for any string"
    (stest/checking 'python--path-to-dotted
                    '(:spec-test-check/opts (:num-tests 100))))
  (it "python--resolve-module-ref returns a string for any ref"
    (cl-letf (((symbol-function 'python--current-package) (lambda () "a.b")))
      (stest/checking 'python--resolve-module-ref
                      '(:spec-test-check/opts (:num-tests 100))))))

(describe "plus-free renames"
  (it "exposes the renamed commands"
    (expect (fboundp 'python-lookup-handlers-h) :to-be-truthy)
    (expect (fboundp 'python-fully-qualified-symbol-at-point) :to-be-truthy))
  (it "drops the doom.d +/py- names"
    (expect (fboundp '+python-mode-lookup-handlers) :to-be nil)
    (expect (fboundp 'py-fully-qualified-symbol-at-point) :to-be nil)))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
