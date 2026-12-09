;;; tests/helper.el --- shared buttercup bootstrap -*- lexical-binding: t; -*-

;; Point user-emacs-directory at a temp dir BEFORE doom-compat derives its
;; paths from it: tests must never touch the real ~/.emacs.d/.local.
(defvar test-sandbox-dir
  (file-name-as-directory (make-temp-file "emacs-lab-tests" t)))

(setq user-emacs-directory test-sandbox-dir)

;; Batch runs skip early-init.el, so its eln redirect never fires - and specs
;; that cl-letf primitives make Emacs synthesize trampoline .eln files, which
;; would land in the real ~/.emacs.d/eln-cache.  Point them at the sandbox.
(when (and (featurep 'native-compile)
           (fboundp 'startup-redirect-eln-cache))
  (startup-redirect-eln-cache (expand-file-name "eln-cache/" test-sandbox-dir)))

(defvar test-config-root
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))
  "Root of the config being tested, derived from this file's location.")

(add-to-list 'load-path (expand-file-name "lisp/" test-config-root))
(require 'doom-compat)

(defun load-module-file (relpath)
  "Load RELPATH relative to the config root, without load-path pollution."
  (load (expand-file-name relpath test-config-root) nil 'nomessage))

;; On Emacs 31 `featurep' no longer reads a let-bindable `features', so
;; faking a loaded feature takes a function stub.
(defmacro with-fake-feature (feature &rest body)
  "Run BODY with `featurep' (and thus `require') treating FEATURE as loaded."
  (declare (indent 1))
  `(cl-letf* ((real-featurep (symbol-function 'featurep))
              (real-require (symbol-function 'require))
              ((symbol-function 'featurep)
               (lambda (f &optional subfeature)
                 (or (eq f ,feature) (funcall real-featurep f subfeature))))
              ((symbol-function 'require)
               (lambda (f &optional filename noerror)
                 (unless (eq f ,feature)
                   (funcall real-require f filename noerror)))))
     ,@body))

(defun accept-process-output-until (predicate &optional seconds)
  "Accept process output until PREDICATE returns non-nil or SECONDS (5) pass.
Return PREDICATE's last value.  A fixed short wait misses output under load."
  (let ((deadline (+ (float-time) (or seconds 5))))
    ;; polls processes: there is no sequence to map over
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun transient-layout-commands (node)
  "Collect suffix command symbols from a parsed transient layout NODE.
Walks both layout dialects: suffixes as (CLASS :command CMD ...) with a
flat plist in the cdr (transient >= 0.8, Emacs 31) and as (LEVEL CLASS
(PLIST)) with a nested plist (0.7.x, Emacs 30's bundled copy - what CI
runs)."
  (cond
   ((vectorp node)
    (mapcan #'transient-layout-commands (append node nil)))
   ((proper-list-p node)
    (if-let* ((cmd (if (keywordp (car node))
                       (plist-get node :command)
                     (plist-get (cdr node) :command))))
        (list cmd)
      ;; keyword car = a plist without :command; don't descend into values
      (unless (keywordp (car node))
        (mapcan #'transient-layout-commands node))))))

(defun transient-layout-suffix-alist (node)
  "Collect (COMMAND . DESCRIPTION) suffix pairs from a transient layout NODE.
Same traversal and dialect handling as `transient-layout-commands', but keeps
each suffix's description alongside its command."
  (cond
   ((vectorp node)
    (mapcan #'transient-layout-suffix-alist (append node nil)))
   ((proper-list-p node)
    (let ((pl (if (keywordp (car node)) node (cdr node))))
      (if-let* ((cmd (plist-get pl :command)))
          (list (cons cmd (plist-get pl :description)))
        (unless (keywordp (car node))
          (mapcan #'transient-layout-suffix-alist node)))))))

(defun use-package-body-forms (args &rest keywords)
  "Collect forms under each of KEYWORDS in a `use-package' arglist ARGS.
Lets a stubbed `use-package' run just the :init/:config side effects in tests."
  (mapcan
   (lambda (kw)
     (let ((tail (cdr (memq kw args)))
           forms)
       (while (and tail (not (keywordp (car tail))))
         (push (car tail) forms)
         (setq tail (cdr tail)))
       (nreverse forms)))
   keywords))

(defconst map-form-valued-keywords
  '(:after :desc :map :mode :prefix :prefix-map :when :unless)
  "`map!' keywords that consume the element after them.
The state keywords (`:n', `:i', ...) and `:leader'/`:localleader'
consume nothing, so they must not swallow the key that follows.")

(defun map-form-key-pairs (body)
  "Collect (KEY . DEFINITION) pairs bound at one level of a `map!' BODY.
Drops the keyword arguments and the nested groups, so only the keys
bound right here come back."
  (let (pairs)
    (while body
      (let ((item (pop body)))
        (cond ((memq item map-form-valued-keywords) (pop body))
              ((keywordp item))
              ((stringp item) (push (cons item (pop body)) pairs)))))
    (nreverse pairs)))

(defun map-form-groups (form map)
  "Bodies of every `map!' group in FORM that binds keys on MAP.
Covers both shapes: a nested (:map MAP ...) group and the flat
`:map MAP ...' argument list of a `map!' form."
  (let (bodies)
    (letrec ((walk
              (lambda (f)
                (when (proper-list-p f)
                  (when-let* ((tail (memq :map f))
                              ((memq map (ensure-list (cadr tail)))))
                    (push (cddr tail) bodies))
                  (mapc walk f)))))
      (funcall walk form))
    (nreverse bodies)))

(defun map-form-prefix-pairs (form map prefix)
  "Collect (KEY . DEFINITION) pairs bound under PREFIX for MAP in a `map!' FORM."
  (let (pairs)
    (dolist (body (map-form-groups form map))
      (dolist (sub body)
        (when (and (eq (car-safe sub) :prefix)
                   (equal (car-safe (cadr sub)) prefix))
          (setq pairs (append pairs (map-form-key-pairs (cddr sub)))))))
    pairs))

(defun map-form-prefix-keys (form map prefix)
  "Keys bound under PREFIX for MAP in a `map!' FORM.
The car of the result is the definition of a bare PREFIX binding, which
shadows the prefix; the cdr is the list of keys bound under it."
  (let (direct)
    (dolist (body (map-form-groups form map))
      (setq direct (or direct (cdr (assoc prefix (map-form-key-pairs body))))))
    (cons direct (mapcar #'car (map-form-prefix-pairs form map prefix)))))

(provide 'test-helper)
