;;; scripts/drift-check.el --- the config against the packages it runs on -*- lexical-binding: t; -*-
;; Usage: emacs -Q --batch --init-directory SANDBOX -l scripts/drift-check.el \
;;          --eval '(drift-check-main "ROOT")'
;; Reads the config without running it and checks every advice, and every call
;; into an elpaca package or to an internal pkg--name function, against the
;; installed code.  Exit 1 on drift.

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst drift-check-defuns
  '(defun defmacro defsubst define-inline cl-defun cl-defmacro cl-defsubst
    cl-defgeneric defadvice! transient-define-prefix transient-define-suffix
    transient-define-infix transient-define-argument)
  "Definers shaped (DEFINER NAME ARGLIST . BODY).")

(defconst drift-check-modes
  '((define-minor-mode 0 . 1)
    (define-globalized-minor-mode 0 . 1)
    (define-derived-mode 0 . 0))
  "Mode definers, with the arity of the command each defines.")

(defconst drift-check-binders
  '(let let* when-let* if-let* and-let* when-let if-let while-let dlet letrec
    cl-letf cl-letf* pcase-let pcase-let*)
  "Forms whose second element is a list of let-style bindings.")

(defconst drift-check-local-definers '(cl-flet cl-flet* cl-labels cl-macrolet)
  "Forms whose second element binds local functions.")

(defconst drift-check-iterators
  '(dolist dotimes cl-dolist cl-dotimes pcase-dolist)
  "Forms shaped (ITERATOR (VAR LIST [RESULT]) . BODY).")

(defconst drift-check-spec-first
  '(add-hook! remove-hook! setq-hook! unsetq-hook! add-transient-hook! elpaca)
  "Forms whose first argument names packages or hooks rather than code.")

(defconst drift-check-use-package-code '(:preface :init :config :if :when :unless)
  "The `use-package' keywords whose values are code.")

(defconst drift-check-map-forms
  '(map! define-key! define-leader-key! define-localleader-key!)
  "Key binding forms read like a `map!' argument list.")

(defconst drift-check-map-valued '(:desc :map :mode :prefix :prefix-map)
  "`map!' keywords followed by data rather than code.")

(defconst drift-check-threads '(thread-first thread-last -> ->>)
  "Threading forms: each step gets one more argument than it shows.")

(defvar drift-check--loaded (make-hash-table :test #'equal)
  "Load outcome per library: t, or the error loading it signaled.")

(defvar drift-check--packages nil
  "Names of the packages in the builds directory, longest first.")

(defvar drift-check--modules nil
  "The config's `doom-modules-enabled', or nil when unknown.")

;;; Reading the config

(defun drift-check--bare (x)
  "X without the position the reader gave it."
  (if (symbol-with-pos-p x) (bare-symbol x) x))

(defun drift-check--pos (x)
  "Buffer position of symbol X, or nil."
  (and (symbol-with-pos-p x) (symbol-with-pos-pos x)))

(defun drift-check--elements (x)
  "Elements of list X, without a dotted tail."
  (take (safe-length x) x))

(defun drift-check--internal-p (sym)
  "Non-nil when SYM is named like an internal function, pkg--name."
  (and (symbolp sym) (string-match-p "[^-]--[^-]" (symbol-name sym))))

(defun drift-check--package-of (sym)
  "The installed package whose name, and a dash, start the name of SYM."
  (let ((name (symbol-name sym)))
    (seq-find (lambda (package) (string-prefix-p (concat package "-") name))
              drift-check--packages)))

(defun drift-check--in-scope-p (sym)
  "Non-nil when uses of SYM get checked: internal, or named after a package."
  (or (drift-check--internal-p sym) (drift-check--package-of sym)))

(defun drift-check--recorded-p (sym)
  "Non-nil when SYM could be in scope: a symbol whose name has a dash."
  (and (symbolp sym) (not (keywordp sym)) (string-search "-" (symbol-name sym))))

(defun drift-check-arglist-arity (arglist)
  "Arity (MIN . MAX) of ARGLIST; MAX is `many' past &rest, &body or &key."
  (let* ((args (seq-take-while (lambda (arg) (not (eq arg '&aux)))
                               (mapcar #'drift-check--bare
                                       (drift-check--elements arglist))))
         (required (seq-take-while
                    (lambda (arg) (not (memq arg '(&optional &rest &body &key))))
                    args))
         (optional (seq-take-while
                    (lambda (arg) (not (memq arg '(&rest &body &key))))
                    (cdr (memq '&optional args)))))
    (cons (length required)
          (if (or (seq-intersection args '(&rest &body &key))
                  (and (consp arglist) (cdr (last arglist))))
              'many
            (+ (length required) (length optional))))))

(defun drift-check--named (form)
  "Function symbols FORM names: #\\='f, \\='f, \\='(f g) or (list #\\='f ...)."
  (pcase (drift-check--bare (car-safe form))
    ((and (or 'quote 'function) quoter)
     (let ((x (drift-check--bare (cadr form))))
       (cond ((and x (symbolp x)) (list x))
             ((and (consp x) (eq quoter 'quote))
              (seq-filter (lambda (sym) (and sym (symbolp sym)))
                          (mapcar #'drift-check--bare
                                  (drift-check--elements x)))))))
    ('list (seq-mapcat #'drift-check--named (cdr (drift-check--elements form))))))

(defun drift-check--lambda (form)
  "The lambda FORM is, or quotes with #\\=', or nil."
  (pcase (drift-check--bare (car-safe form))
    ('lambda form)
    ('function (and (eq (drift-check--bare (car-safe (cadr form))) 'lambda)
                    (cadr form)))))

(defun drift-check--keyword-pairs (rest)
  "Split REST into its leading (KEYWORD . VALUE) pairs and what follows them."
  (if (keywordp (drift-check--bare (car-safe rest)))
      (pcase-let ((`(,pairs . ,tail) (drift-check--keyword-pairs (cddr rest))))
        (cons (cons (cons (drift-check--bare (car rest)) (cadr rest)) pairs)
              tail))
    (cons nil rest)))

(defun drift-check--scan-all (forms)
  "Records for each form in FORMS."
  (seq-mapcat #'drift-check-scan (drift-check--elements forms)))

(defun drift-check--scan-call (sym symbol-form args)
  "Records for a call to SYM, read as SYMBOL-FORM, passing ARGS."
  (append (when (drift-check--recorded-p sym)
            (list (list :kind 'call :sym sym :nargs (length args)
                        :pos (drift-check--pos symbol-form))))
          (drift-check--scan-all args)))

(defun drift-check--scan-function (x)
  "Records for X, the argument of a `function' form."
  (cond ((consp x) (drift-check-scan x))
        ((drift-check--recorded-p (drift-check--bare x))
         (list (list :kind 'ref :sym (drift-check--bare x)
                     :pos (drift-check--pos x))))))

(defun drift-check--module-p (category module flags)
  "Non-nil when `modulep!' holds for CATEGORY, MODULE and FLAGS."
  (when-let* ((entry (seq-find (lambda (entry) (and (eq (car entry) category)
                                                    (eq (cadr entry) module)))
                               drift-check--modules)))
    (seq-every-p (lambda (flag)
                   (let ((name (symbol-name flag)))
                     (if (string-prefix-p "-" name)
                         (not (memq (intern (concat "+" (substring name 1))) (cddr entry)))
                       (memq flag (cddr entry)))))
                 flags)))

(defun drift-check--condition (form)
  "`true' or `false' when FORM is a `modulep!' test or its negation, else nil."
  (pcase (drift-check--bare (car-safe form))
    ((and 'modulep! (guard drift-check--modules))
     (pcase-let ((`(,category ,module . ,flags)
                  (mapcar #'drift-check--bare (cdr (drift-check--elements form)))))
       (if (drift-check--module-p category module flags) 'true 'false)))
    ('not (pcase (drift-check--condition (cadr form)) ('true 'false) ('false 'true)))))

(defun drift-check--installed-p (spec)
  "Non-nil unless SPEC, an `after!' package spec, needs a package not installed."
  (pcase (drift-check--bare spec)
    ('nil t)
    ((and (pred symbolp) name) (or (featurep name) (locate-library (symbol-name name))))
    (`(quote ,inner) (drift-check--installed-p inner))
    (`(:or . ,specs) (seq-some #'drift-check--installed-p specs))
    (`(:and . ,specs) (seq-every-p #'drift-check--installed-p specs))
    ((and (pred proper-list-p) specs) (seq-every-p #'drift-check--installed-p specs))
    (_ t)))

(defun drift-check--live-p (keyword value)
  "Non-nil when a `map!' group led by KEYWORD and VALUE can bind anything."
  (pcase keyword
    (:when (not (eq (drift-check--condition value) 'false)))
    (:unless (not (eq (drift-check--condition value) 'true)))
    (:after (drift-check--installed-p value))))

(defun drift-check--map-step (acc item)
  "Fold ITEM into ACC, (LIVE-ITEMS . STATE), for `drift-check--map-items'."
  (pcase-let ((`(,live . ,state) acc)
              (bare (drift-check--bare item)))
    (pcase state
      (:dead acc)
      (:skip (cons live nil))
      ((and (pred keywordp) keyword)
       (cons live (unless (drift-check--live-p keyword item) :dead)))
      (_ (cond ((memq bare '(:when :unless :after)) (cons live bare))
               ((memq bare drift-check-map-valued) (cons live :skip))
               ((keywordp bare) (cons live nil))
               (t (cons (cons item live) nil)))))))

(defun drift-check--map-items (items)
  "The ITEMS of a `map!' argument list that live bindings evaluate."
  (reverse (car (seq-reduce #'drift-check--map-step items (cons nil nil)))))

(defun drift-check--live-clauses (clauses)
  "The CLAUSES of a `cond' that can run, judged by their `modulep!' tests."
  (let* ((kept (seq-remove (lambda (clause)
                             (eq (drift-check--condition (car-safe clause)) 'false))
                           clauses))
         (stop (seq-position (mapcar (lambda (clause)
                                       (drift-check--condition (car-safe clause)))
                                     kept)
                             'true)))
    (if stop (seq-take kept (1+ stop)) kept)))

(defun drift-check--scan-conditional (head args)
  "Records for a HEAD form (`when', `unless' or `if') with ARGS.
Branches a `modulep!' test rules out are dead code and give none."
  (pcase (list head (drift-check--condition (car args)))
    ((or `(when false) `(unless true)) nil)
    (`(if true) (drift-check-scan (cadr args)))
    (`(if false) (drift-check--scan-all (cddr args)))
    (_ (drift-check--scan-all args))))

(defun drift-check--scan-threaded (args)
  "Records for the ARGS of a threading form, its steps one argument short."
  (append (drift-check-scan (car args))
          (seq-mapcat (lambda (step)
                        (drift-check-scan (if (consp step)
                                              (append step '(drift-check--threaded))
                                            (list step 'drift-check--threaded))))
                      (cdr args))))

(defun drift-check--use-package-section (items keywords)
  "The ITEMS of a `use-package' argument list that sit under one of KEYWORDS."
  (when-let* ((rest (seq-drop-while (lambda (item) (not (keywordp (drift-check--bare item))))
                                    items)))
    (let ((values (seq-take-while (lambda (item) (not (keywordp (drift-check--bare item))))
                                  (cdr rest))))
      (append (and (memq (drift-check--bare (car rest)) keywords) values)
              (drift-check--use-package-section (nthcdr (length values) (cdr rest))
                                                keywords)))))

(defun drift-check--command-refs (value)
  "Reference records for the commands VALUE, a `:commands' entry, names."
  (seq-keep (lambda (x)
              (when (drift-check--recorded-p (drift-check--bare x))
                (list :kind 'ref :sym (drift-check--bare x) :pos (drift-check--pos x))))
            (if (consp value) (drift-check--elements value) (list value))))

(defun drift-check--definer-name (head args)
  "Name a form with HEAD and ARGS defines, by the def/define- naming habit."
  (when (string-match-p "\\`def\\|-def\\|\\`define-" (symbol-name head))
    (let ((first (drift-check--bare (car args))))
      (if (and first (symbolp first) (not (keywordp first)))
          first
        (car (drift-check--named (car args)))))))

(defun drift-check--scan-binding (binding)
  "Records for the forms a let-style BINDING evaluates."
  (cond ((not (consp binding)) nil)
        ((consp (car binding)) (drift-check--scan-all binding))
        (t (drift-check--scan-all (cdr (drift-check--elements binding))))))

(defun drift-check--scan-local-function (binding)
  "Records for BINDING of a local function: its name and its body.
A (FUNC EXP) binding gives the records of EXP, as `cl-flet' reads it."
  (when (consp binding)
    (pcase-let ((`(,name . ,rest) (drift-check--elements binding)))
      (cons (list :kind 'def :sym (drift-check--bare name))
            (drift-check--scan-all (or (cdr rest) rest))))))

(defun drift-check--scan-defadvice (name pos arity rest)
  "Records for the places and body of a defadvice! of NAME, read at POS.
ARITY is the advice's arity, REST what follows its arglist."
  (pcase-let ((`(,places . ,body)
               (drift-check--keyword-pairs (if (stringp (car rest)) (cdr rest) rest))))
    (append (seq-mapcat
             (pcase-lambda (`(,how . ,place-form))
               (mapcar (lambda (target)
                         (list :kind 'advice :fn name :arity arity :how how
                               :target target :pos pos))
                       (drift-check--named place-form)))
             places)
            (drift-check--scan-all body))))

(defun drift-check--scan-defun (definer args)
  "Records for a DEFINER form with ARGS: the definition and its body."
  (pcase-let* ((`(,name-form ,arglist . ,rest) args)
               (name (drift-check--bare name-form))
               (arity (drift-check-arglist-arity arglist)))
    (cons (list :kind 'def :sym name :arity arity)
          (if (eq definer 'defadvice!)
              (drift-check--scan-defadvice name (drift-check--pos name-form) arity rest)
            (drift-check--scan-all rest)))))

(defun drift-check--scan-define-advice (args)
  "Records for a `define-advice' form with ARGS."
  (pcase-let* ((`(,target-form (,how ,arglist ,label . ,_) . ,body) args)
               (target (drift-check--bare target-form))
               (name (and label (intern (format "%s@%s" target
                                                (drift-check--bare label)))))
               (arity (drift-check-arglist-arity arglist)))
    (append (when name (list (list :kind 'def :sym name :arity arity)))
            (list (list :kind 'advice :fn name :arity arity
                        :how (drift-check--bare how) :target target
                        :pos (drift-check--pos target-form)))
            (drift-check--scan-all body))))

(defun drift-check--scan-defstruct (args)
  "Definition records for what a `cl-defstruct' with ARGS defines."
  (pcase-let* ((`(,spec . ,slots) args)
               (`(,name . ,options)
                (mapcar (lambda (x)
                          (if (consp x)
                              (mapcar #'drift-check--bare (drift-check--elements x))
                            (drift-check--bare x)))
                        (if (consp spec) (drift-check--elements spec) (list spec))))
               (conc (if-let* ((option (assq :conc-name (seq-filter #'consp options))))
                         (format "%s" (or (cadr option) ""))
                       (format "%s-" name))))
    (mapcar (lambda (sym) (list :kind 'def :sym sym))
            (append (list (intern (format "make-%s" name))
                          (intern (format "%s-p" name))
                          (intern (format "copy-%s" name)))
                    (seq-keep (lambda (option)
                                (and (consp option)
                                     (memq (car option) '(:constructor :predicate :copier))
                                     (cadr option)))
                              options)
                    (mapcar (lambda (slot)
                              (intern (format "%s%s" conc (drift-check--bare
                                                           (if (consp slot) (car slot) slot)))))
                            (seq-remove #'stringp (drift-check--elements slots)))))))

(defun drift-check--scan-advice-add (head-form args)
  "Records for an `advice-add' call read as HEAD-FORM, passing ARGS."
  (pcase-let* ((`(,target-form ,how-form ,fn-form . ,_) args)
               (how (drift-check--bare how-form))
               (lambda-form (drift-check--lambda fn-form))
               (fn (unless lambda-form (car (drift-check--named fn-form))))
               (arity (when lambda-form
                        (drift-check-arglist-arity (cadr lambda-form)))))
    (append (when (and (keywordp how) (or fn arity))
              (mapcar (lambda (target)
                        (list :kind 'advice :fn fn :arity arity :how how
                              :target target :pos (drift-check--pos head-form)))
                      (drift-check--named target-form)))
            (drift-check--scan-all (cddr (drift-check--elements lambda-form))))))

(defun drift-check-scan (form)
  "Records for the calls, references, definitions and advices inside FORM."
  (when (consp form)
    (let ((head (drift-check--bare (car form)))
          (args (cdr (drift-check--elements form))))
      (cond
       ((memq head '(quote \` undefadvice!)) nil)
       ((eq head 'function) (drift-check--scan-function (car args)))
       ((memq head '(lambda closure pcase-lambda)) (drift-check--scan-all (cdr args)))
       ((memq head '(defvar defvar-local defconst defcustom defvar-keymap))
        (cons (list :kind 'def :sym (drift-check--bare (car args)))
              (drift-check--scan-all (cdr args))))
       ((memq head '(fboundp functionp commandp))
        (mapcar (lambda (sym) (list :kind 'guard :sym sym))
                (drift-check--named (car args))))
       ((memq head '(when unless if)) (drift-check--scan-conditional head args))
       ((eq head 'cond)
        (seq-mapcat #'drift-check--scan-all (drift-check--live-clauses args)))
       ((memq head '(pcase pcase-exhaustive cl-case cl-ecase cl-typecase cl-etypecase))
        (append (drift-check-scan (car args))
                (seq-mapcat (lambda (clause)
                              (drift-check--scan-all (cdr (drift-check--elements clause))))
                            (cdr args))))
       ((memq head drift-check-defuns) (drift-check--scan-defun head args))
       ((assq head drift-check-modes)
        (cons (list :kind 'def :sym (drift-check--bare (car args))
                    :arity (cdr (assq head drift-check-modes)))
              (drift-check--scan-all (cdr args))))
       ((memq head '(defalias fset))
        (append (mapcar (lambda (sym) (list :kind 'def :sym sym))
                        (drift-check--named (car args)))
                (drift-check--scan-all (cdr args))))
       ((eq head 'cl-defmethod)
        (thread-last (cdr args)
                     (seq-drop-while (lambda (x) (not (listp (drift-check--bare x)))))
                     (cdr)
                     (drift-check--scan-all)))
       ((eq head 'cl-defstruct) (drift-check--scan-defstruct args))
       ((eq head 'define-advice) (drift-check--scan-define-advice args))
       ((and (memq head '(if-let when-let))
             (symbolp (drift-check--bare (car-safe (car args)))))
        (append (drift-check--scan-binding (car args))
                (drift-check--scan-all (cdr args))))
       ((memq head drift-check-binders)
        (append (seq-mapcat #'drift-check--scan-binding
                            (drift-check--elements (car args)))
                (drift-check--scan-all (cdr args))))
       ((memq head drift-check-local-definers)
        (append (seq-mapcat #'drift-check--scan-local-function
                            (drift-check--elements (car args)))
                (drift-check--scan-all (cdr args))))
       ((memq head drift-check-iterators)
        (append (drift-check--scan-all (cdr (drift-check--elements (car args))))
                (drift-check--scan-all (cdr args))))
       ((eq head 'condition-case)
        (append (drift-check-scan (nth 1 args))
                (seq-mapcat (lambda (handler)
                              (drift-check--scan-all
                               (cdr (drift-check--elements handler))))
                            (nthcdr 2 args))))
       ((eq head 'advice-add) (drift-check--scan-advice-add (car form) args))
       ((eq head 'use-package)
        (when (drift-check--installed-p (car args))
          (append (seq-mapcat #'drift-check--command-refs
                              (drift-check--use-package-section (cdr args) '(:commands)))
                  (drift-check--scan-all (drift-check--use-package-section
                                          (cdr args) drift-check-use-package-code)))))
       ((memq head '(after! with-eval-after-load))
        (when (drift-check--installed-p (car args))
          (drift-check--scan-all (cdr args))))
       ((memq head drift-check-spec-first) (drift-check--scan-all (cdr args)))
       ((memq head drift-check-map-forms)
        (drift-check--scan-all (drift-check--map-items args)))
       ((keywordp head)
        (drift-check--scan-all (drift-check--map-items (drift-check--elements form))))
       ((memq head drift-check-threads) (drift-check--scan-threaded args))
       ((and (eq head 'funcall)
             (eq (drift-check--bare (car-safe (car args))) 'function)
             (symbolp (drift-check--bare (cadr (car args)))))
        (drift-check--scan-call (drift-check--bare (cadr (car args)))
                                (cadr (car args)) (cdr args)))
       ((and (symbolp head) (drift-check--definer-name head args))
        (cons (list :kind 'def :sym (drift-check--definer-name head args))
              (drift-check--scan-all (cdr args))))
       ((symbolp head) (drift-check--scan-call head (car form) args))
       (t (drift-check--scan-all (drift-check--elements form)))))))

(defun drift-check--read-all ()
  "Every top-level form in the current buffer, its symbols carrying positions."
  (goto-char (point-min))
  (let ((forms nil))
    ;; a buffer read form by form until its end offers no sequence to map over
    (condition-case nil
        (while t (push (read-positioning-symbols (current-buffer)) forms))
      (end-of-file nil))
    (nreverse forms)))

(defun drift-check-scan-file (root file)
  "Records for FILE under ROOT, each with its :file and, when known, its :line."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file root))
    (pcase (condition-case err (cons 'forms (drift-check--read-all))
             (error (cons 'error err)))
      (`(forms . ,forms)
       (mapcar (lambda (record)
                 (append (list :file file
                               :line (when-let* ((pos (plist-get record :pos)))
                                       (line-number-at-pos pos)))
                         record))
               (drift-check--scan-all forms)))
      (`(error . ,err)
       (list (list :kind 'note :file file
                   :text (format "%s is unreadable: %s" file
                                 (error-message-string err))))))))

(defun drift-check-config-files (root)
  "The config's elisp files under ROOT, leaving tests out."
  (let ((default-directory (file-name-as-directory root)))
    (thread-last (process-lines "git" "ls-files" "-co" "--exclude-standard" "--" "*.el")
                 (seq-remove (lambda (file) (string-prefix-p "tests/" file)))
                 (seq-filter #'file-exists-p))))

;;; Loading what the packages define

(defun drift-check-use-builds (builds)
  "Put every package in BUILDS on `load-path' and load its autoloads."
  (let ((dirs (seq-filter #'file-directory-p
                          (directory-files builds t directory-files-no-dot-files-regexp))))
    (setq load-path (append dirs load-path)
          drift-check--packages (sort (mapcar #'file-name-nondirectory dirs)
                                      (lambda (a b) (< (length b) (length a)))))
    (mapc #'drift-check--load
          (seq-mapcat (lambda (dir) (directory-files dir t "-autoloads\\.el\\'")) dirs))))

(defun drift-check--load (library)
  "Load LIBRARY once, recording t or the error in `drift-check--loaded'."
  (unless (gethash library drift-check--loaded)
    ;; the placeholder stops a library that needs itself from looping
    (puthash library 'loading drift-check--loaded)
    (puthash library (drift-check--try-load library 3) drift-check--loaded)))

(defun drift-check--try-load (library tries)
  "Load LIBRARY, returning t or the error it signals.
A library that dies on a variable or function it never required gets that
symbol's library loaded and another try, up to TRIES more."
  (pcase (condition-case err
             (or (featurep (intern (file-name-base library)))
                 (let ((inhibit-message t)) (load library nil t)))
           (error err))
    ((and `(,(or 'void-variable 'void-function) ,sym . ,_) err)
     (if (and (< 0 tries) (drift-check--provide sym))
         (drift-check--try-load library (1- tries))
       err))
    (outcome outcome)))

(defun drift-check--provide (sym)
  "Load the libraries the name of SYM points at until SYM is bound."
  (seq-find (lambda (library)
              (drift-check--load library)
              (or (boundp sym) (fboundp sym)))
            (drift-check--libraries sym)))

(defun drift-check--defined-p (sym)
  "Non-nil when SYM has a definition, loaded from its autoload if need be."
  (when (fboundp sym)
    (when-let* ((def (symbol-function sym))
                ((autoloadp def)))
      (condition-case err (let ((inhibit-message t)) (autoload-do-load def sym))
        (error (puthash (nth 1 def) err drift-check--loaded))))
    (not (autoloadp (symbol-function sym)))))

(defun drift-check--libraries (sym)
  "Libraries on `load-path' the name of SYM could belong to, longest first."
  (let ((parts (split-string (symbol-name sym) "-")))
    (thread-last (number-sequence (length parts) 1 -1)
                 (mapcar (lambda (n) (string-join (take n parts) "-")))
                 (seq-remove (lambda (name) (or (string-empty-p name)
                                                (string-suffix-p "-" name)
                                                (string-search "--" name))))
                 (seq-filter #'locate-library))))

(defun drift-check--package-dir (library builds)
  "Build directory of LIBRARY, when it lies under BUILDS."
  (when-let* ((dir (file-name-directory (locate-library library)))
              ((file-in-directory-p dir builds)))
    dir))

(defun drift-check--package-files (dir)
  "Libraries in the package build directory DIR."
  (thread-last (directory-files dir t "\\.elc?\\'")
               (mapcar #'file-name-sans-extension)
               (seq-uniq)
               (seq-remove (lambda (file)
                             (string-match-p "-\\(?:autoloads\\|pkg\\)\\'" file)))))

(defun drift-check--mentions (sym dirs)
  "Files under DIRS whose sources mention SYM, without extension; nil without rg.
Full paths, so files in a package's subdirectories load too."
  (when-let* ((rg (executable-find "rg")))
    (thread-last (apply #'process-lines-ignore-status
                        rg "-L" "-l" "-z" "-F" "-w" "-g" "*.el" "-g" "*.el.gz"
                        "--" (symbol-name sym) dirs)
                 (mapcar (lambda (file)
                           (file-name-sans-extension (string-remove-suffix ".gz" file))))
                 (seq-uniq))))

(defun drift-check--candidates (sym builds)
  "Libraries that could define SYM: those its name points at, then the rest.
The rest is the files of its package in BUILDS, or of Emacs, that mention
SYM, or without rg all of the package's files.  A name matching no library
leaves the sources of both."
  (let* ((libraries (drift-check--libraries sym))
         (dir (and libraries (drift-check--package-dir (car libraries) builds))))
    (append libraries
            (cond ((null libraries) (drift-check--mentions sym (list builds lisp-directory)))
                  ((and dir (executable-find "rg")) (drift-check--mentions sym (list dir)))
                  (dir (drift-check--package-files dir))
                  (t (drift-check--mentions sym (list lisp-directory)))))))

(defun drift-check-resolve (sym builds)
  "Load what defines SYM from BUILDS and return the outcome.
`defined'; `missing': every library that could define SYM loads, yet none
does; `unloadable': one of them fails to load; `unknown': there is none."
  (if (drift-check--defined-p sym)
      'defined
    (let ((candidates (drift-check--candidates sym builds))
          (defines-p (lambda (library)
                       (drift-check--load library)
                       (drift-check--defined-p sym))))
      (cond ((null candidates) 'unknown)
            ((seq-find defines-p candidates) 'defined)
            ;; another package may define it: clj-refactor's hydras, say
            ((seq-find defines-p (seq-difference
                                  (drift-check--mentions sym (list builds lisp-directory))
                                  candidates))
             'defined)
            ((seq-find (lambda (library)
                         (not (eq t (gethash library drift-check--loaded))))
                       candidates)
             'unloadable)
            ;; without rg only a package's own files were searched
            ((not (or (executable-find "rg")
                      (when-let* ((library (car (drift-check--libraries sym))))
                        (drift-check--package-dir library builds))))
             'unknown)
            (t 'missing)))))

;;; Judging

(defun drift-check-method-arities (sym)
  "Arity of each method of generic function SYM, or nil."
  (when-let* ((generic (cl--generic sym)))
    (mapcar (lambda (method)
              (let ((arity (func-arity (cl--generic-method-function method))))
                (pcase (cl--generic-method-call-con method)
                  ('nil arity)
                  ;; a curried method hides its arglist behind (&rest args)
                  ('curried (cons (length (cl--generic-method-specializers method))
                                  'unknown))
                  (_ (cons (1- (car arity))
                           (if (numberp (cdr arity)) (1- (cdr arity)) 'many))))))
            (cl--generic-method-table generic))))

(defun drift-check-arities (sym)
  "Arities the definition of SYM accepts, one per method of a generic function."
  (or (drift-check-method-arities sym)
      (pcase (indirect-function sym)
        (`(macro . ,expander) (list (func-arity expander)))
        ((and def (guard (not (special-form-p def))))
         (list (func-arity (advice--cd*r def)))))))

(defun drift-check-accepts-p (arity min max)
  "Non-nil when a function of ARITY accepts every count from MIN to MAX.
An `unknown' maximum, a curried method's, is given the benefit of the doubt."
  (and (<= (car arity) min)
       (or (memq (cdr arity) '(many unknown))
           (and (numberp max) (<= max (cdr arity))))))

(defun drift-check-advice-needs (how arity)
  "Counts (MIN . MAX) an advice added with HOW gets from a function of ARITY."
  (pcase how
    ((or :filter-args :filter-return) '(1 . 1))
    (:around (cons (1+ (car arity))
                   (if (numberp (cdr arity)) (1+ (cdr arity)) 'many)))
    (_ arity)))

(defun drift-check--hull (arities)
  "The narrowest arity covering every arity in ARITIES.
Unknown maximums count only when no arity knows its own."
  (when arities
    (cons (apply #'min (mapcar #'car arities))
          (let ((maxes (seq-remove (lambda (max) (eq max 'unknown))
                                   (mapcar #'cdr arities))))
            (cond ((memq 'many maxes) 'many)
                  (maxes (apply #'max maxes))
                  (t (apply #'max (mapcar #'car arities))))))))

(defun drift-check--arity-string (arity)
  "ARITY as text: 2, 1-3 or 2+."
  (pcase arity
    (`(,n . ,(or 'many 'unknown)) (format "%d+" n))
    (`(,n . ,n) (number-to-string n))
    (`(,low . ,high) (format "%d-%d" low high))))

(defun drift-check--status (sym builds cache)
  "Resolution of SYM from BUILDS, memoized in CACHE."
  (or (gethash sym cache)
      (puthash sym (drift-check-resolve sym builds) cache)))

(defun drift-check--gone (sym builds cache)
  "Library from BUILDS that loads without defining SYM, or nil.
CACHE memoizes lookups."
  (and (eq (drift-check--status sym builds cache) 'missing)
       (not (boundp sym))
       (car (drift-check--candidates sym builds))))

(defun drift-check--where (record)
  "FILE:LINE of RECORD."
  (format "%s:%s" (plist-get record :file) (or (plist-get record :line) "?")))

(defun drift-check--own-arity (sym defs)
  "Arity of SYM as the config defines it in DEFS, when known."
  (when-let* ((arity (cdr (assq sym defs)))
              ((consp arity)))
    arity))

(defun drift-check--judge-call (record builds cache guarded)
  "A finding for the call RECORD against BUILDS, or nil.
CACHE memoizes lookups; GUARDED functions may be absent."
  (let* ((sym (plist-get record :sym))
         (nargs (plist-get record :nargs))
         (gone (and (not (memq sym guarded)) (drift-check--gone sym builds cache))))
    (if gone
        (format "%s: nothing defines %s anymore (%s loads without it)"
                (drift-check--where record) sym gone)
      (when-let* (((eq (drift-check--status sym builds cache) 'defined))
                  (arities (drift-check-arities sym))
                  ((not (seq-some (lambda (arity)
                                    (drift-check-accepts-p arity nargs nargs))
                                  arities))))
        (format "%s: %s gets %d args, takes %s" (drift-check--where record) sym nargs
                (mapconcat #'drift-check--arity-string (seq-uniq arities) " or "))))))

(defun drift-check--judge-advice (record defs builds cache)
  "A finding for the advice RECORD against BUILDS, or nil.
DEFS are the config's own functions; CACHE memoizes lookups."
  (let* ((fn (plist-get record :fn))
         (target (plist-get record :target))
         (name (or fn "a lambda"))
         (fn-gone (and fn (not (assq fn defs)) (drift-check--gone fn builds cache)))
         (target-gone (and (not (assq target defs))
                           (drift-check--gone target builds cache))))
    (cond
     (fn-gone (format "%s: nothing defines advice %s anymore (%s loads without it)"
                      (drift-check--where record) fn fn-gone))
     (target-gone (format "%s: %s advises %s, which nothing defines anymore (%s loads without it)"
                          (drift-check--where record) name target target-gone))
     (t
      (when-let* ((advice (or (plist-get record :arity)
                              (drift-check--own-arity fn defs)
                              (and fn (eq (drift-check--status fn builds cache) 'defined)
                                   (car (drift-check-arities fn)))))
                  (target-arity (or (drift-check--own-arity target defs)
                                    (and (not (assq target defs))
                                         (eq (drift-check--status target builds cache)
                                             'defined)
                                         (drift-check--hull (drift-check-arities target)))))
                  (needs (drift-check-advice-needs (plist-get record :how) target-arity))
                  ((not (drift-check-accepts-p advice (car needs) (cdr needs)))))
        (format "%s: advice %s takes %s args, gets %s from %s %s"
                (drift-check--where record) name (drift-check--arity-string advice)
                (drift-check--arity-string needs) (plist-get record :how) target))))))

(defun drift-check--defs (records)
  "The config's own definitions in RECORDS: (SYM . ARITY), ARITY t if unknown."
  (seq-keep (lambda (record)
              (when (and (eq (plist-get record :kind) 'def) (plist-get record :sym))
                (cons (plist-get record :sym) (or (plist-get record :arity) t))))
            records))

(defun drift-check--checked (records defs)
  "The RECORDS judged against the packages; DEFS are the config's own functions."
  (seq-filter (lambda (record)
                (pcase (plist-get record :kind)
                  ('advice t)
                  ((or 'call 'ref)
                   (let ((sym (plist-get record :sym)))
                     (and (not (assq sym defs)) (drift-check--in-scope-p sym))))))
              records))

(defun drift-check-findings (records builds cache)
  "Findings, as text, for RECORDS checked against BUILDS; CACHE memoizes lookups.
A function the config tests with `fboundp' and the like may be absent."
  (let ((defs (drift-check--defs records))
        (guarded (seq-keep (lambda (record)
                             (and (eq (plist-get record :kind) 'guard)
                                  (plist-get record :sym)))
                           records)))
    (seq-keep (lambda (record)
                (pcase (plist-get record :kind)
                  ('call (drift-check--judge-call record builds cache guarded))
                  ('ref (when-let* (((not (memq (plist-get record :sym) guarded)))
                                    (gone (drift-check--gone (plist-get record :sym)
                                                             builds cache)))
                          (format "%s: nothing defines %s anymore (%s loads without it)"
                                  (drift-check--where record) (plist-get record :sym) gone)))
                  ('advice (drift-check--judge-advice record defs builds cache))))
              (drift-check--checked records defs))))

(defun drift-check-modules (root)
  "The `doom-modules-enabled' that ROOT's init.el sets, or nil."
  (let ((init (expand-file-name "init.el" root)))
    (when (file-exists-p init)
      (with-temp-buffer
        (insert-file-contents init)
        (when-let* ((form (seq-find (lambda (form)
                                      (and (eq (car-safe form) 'setq)
                                           (eq (cadr form) 'doom-modules-enabled)))
                                    (thread-last (drift-check--read-all)
                                                 (mapcar #'drift-check--strip)))))
          (eval (nth 2 form) t))))))

(defun drift-check--strip (x)
  "X with the reader positions of all its symbols removed."
  (cond ((symbol-with-pos-p x) (bare-symbol x))
        ((consp x) (cons (drift-check--strip (car x)) (drift-check--strip (cdr x))))
        (t x)))

(defun drift-check-run (root builds &optional files)
  "Check FILES of the config at ROOT against BUILDS: (RECORDS FINDINGS CACHE).
FILES defaults to every elisp file the config tracks outside tests/."
  (drift-check-use-builds builds)
  (let* ((drift-check--modules (or drift-check--modules (drift-check-modules root)))
         (records (seq-mapcat (lambda (file) (drift-check-scan-file root file))
                              (or files (drift-check-config-files root))))
         (cache (make-hash-table :test #'eq)))
    (list records (drift-check-findings records builds cache) cache)))

(defun drift-check-report (records findings cache)
  "Print what RECORDS covered, the notes, and FINDINGS; CACHE holds lookups."
  (let* ((checked (drift-check--checked records (drift-check--defs records)))
         (count (lambda (kind)
                  (seq-count (lambda (record) (eq (plist-get record :kind) kind))
                             checked)))
         (failed (seq-remove (lambda (library)
                               (eq t (gethash library drift-check--loaded)))
                             (hash-table-keys drift-check--loaded))))
    (princ (format "drift: %d calls, %d references, %d advices checked; %d names match no installed library, %d sit in libraries that fail to load\n"
                   (funcall count 'call) (funcall count 'ref) (funcall count 'advice)
                   (seq-count (lambda (status) (eq status 'unknown))
                              (hash-table-values cache))
                   (seq-count (lambda (status) (eq status 'unloadable))
                              (hash-table-values cache))))
    (mapc (lambda (record) (princ (format "note: %s\n" (plist-get record :text))))
          (seq-filter (lambda (record) (eq (plist-get record :kind) 'note)) records))
    (when-let* ((unchecked (seq-filter (lambda (sym) (memq (gethash sym cache) '(unknown unloadable)))
                                       (hash-table-keys cache))))
      (princ (format "note: unchecked: %s\n"
                     (mapconcat #'symbol-name (sort unchecked #'string<) " "))))
    (mapc (lambda (library)
            (princ (format "note: %s fails to load: %s\n" library
                           (error-message-string (gethash library drift-check--loaded)))))
          (sort failed #'string<))
    (if findings
        (progn (princ (format "DRIFT: %d finding(s)\n" (length findings)))
               (mapc (lambda (finding) (princ (format "  %s\n" finding))) findings))
      (princ "DRIFT: none\n"))))

(defun drift-check-main (root &optional builds)
  "Check the config at ROOT against BUILDS, print the report and exit."
  (when (boundp 'native-comp-jit-compilation)
    (setq native-comp-jit-compilation nil))
  (setq load-prefer-newer t)
  (pcase-let ((`(,records ,findings ,cache)
               (drift-check-run root (or builds (expand-file-name ".local/elpaca/builds/"
                                                                  root)))))
    (drift-check-report records findings cache)
    (kill-emacs (if findings 1 0))))

;;; drift-check.el ends here
