;;; tests/general/sexp-transient-tests.el --- general/autoload/sexp-transient.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

;; sexp-transient.el defines a transient prefix at top level.  It requires
;; only transient + the shared bypass lib (smartparens/avy/edit-indirect stay
;; lazy), so it loads in the bare -Q batch env; the sp-*/cider-*/lsp-clojure-*
;; commands it references are just symbols in the layout, never resolved here.
(require 'transient)
(require 'transient-bypass)
(require 'test-check)
(load-module-file "modules/general/autoload/sexp-transient.el")

;; derives from a stand-in `clojure-mode', so `derived-mode-p' sees clojure
(unless (fboundp 'clojure-mode)
  (define-derived-mode clojure-mode prog-mode "Clojure"))
(define-derived-mode sexp-transient-test-clojure-mode clojure-mode "ClojureProbe")

(describe "sexp-transient"
  (it "is defined as a transient prefix"
    (expect (fboundp 'sexp-transient) :to-be-truthy)
    (expect (get 'sexp-transient 'transient--prefix) :to-be-truthy))
  ;; rot net for the layout; bypass suffixes are built at setup time, not
  ;; part of the static layout, so they are absent here by design
  (it "ships exactly the expected static commands"
    (expect (seq-uniq
             (seq-remove
              (lambda (s) (string-prefix-p "transient:" (symbol-name s)))
              (seq-filter #'symbolp
                          (transient-layout-commands
                           (get 'sexp-transient 'transient--layout)))))
            :to-have-same-items-as
            '(sp-evil-sexp-go-back sp-evil-sexp-go-forward
              sp-backward-parallel-sexp sp-forward-parallel-sexp
              evil-next-visual-line evil-previous-visual-line
              evil-backward-char evil-forward-char
              avy-goto-beg-sexp avy-goto-end-sexp
              sp-wrap-sexp sp-unwrap-sexp sp-reindent
              raise-sexp sp-convolute-sexp sp-transpose-sexp
              sp-split-sexp sp-join-sexp
              sp-narrow-to-current-sexp widen sp-edit-indirect-current-sexp
              sp-forward-slurp-sexp sp-forward-barf-sexp
              sp-backward-slurp-sexp sp-backward-barf-sexp
              sp-kill-sexp sp-copy-sexp evil-undo
              sp-eval-current-in-mode sp-pp-eval-current-in-mode
              cider-pprint-eval-last-sexp-to-comment clojure-toggle-ignore
              lsp-clojure-thread-first lsp-clojure-thread-last
              lsp-clojure-unwind-thread clojure-wrap-rich-comment))))

;; avy is not installed in the bare -Q test env: `with-fake-feature' turns the
;; commands' (require 'avy) into a no-op and `avy-jump' is stubbed to capture
;; the dynamic bindings the command establishes.  A plain function, not a
;; describe-local macro (which would be undefined when the `it' bodies expand).
(defun sexp-transient-test--capture-avy-jump (thunk)
  "Run THUNK with avy faked-loaded and `avy-jump' stubbed to capture bindings.
Return a plist of the regex, avy-jump keywords and the dynamic avy vars seen."
  (with-fake-feature 'avy
    (let (cap)
      (cl-letf (((symbol-function 'avy-jump)
                 (lambda (regex &rest kw)
                   (setq cap (list :regex regex
                                   :window-flip (plist-get kw :window-flip)
                                   :action (plist-get kw :action)
                                   :avy-all-windows avy-all-windows
                                   :avy-action avy-action)))))
        (funcall thunk))
      cap)))

(describe "avy sexp jumps"
  ;; These specs pin the three fixes: current-window scope (avy-all-windows
  ;; nil), no leaked end-action bleeding into a beginning-jump (avy-action
  ;; nil), and - because avy stays unloaded here - that the forward `defvar's
  ;; keep those let bindings dynamic rather than silently lexical (a lexical
  ;; bind would leave avy-all-windows/avy-action unbound and error the stub).
  (it "avy-goto-beg-sexp scopes to the current window, ignoring a leaked action"
    ;; a stale end-jump action left in the global must not turn the
    ;; beginning-jump into an end-jump
    (let* ((avy-all-windows t)               ; global default is all-windows
           (avy-action (lambda (_pt) 'leaked-end-action))
           (cap (sexp-transient-test--capture-avy-jump
                 (lambda ()
                   (let ((this-command 'avy-goto-beg-sexp))
                     (avy-goto-beg-sexp))))))
      (expect (plist-get cap :regex) :to-equal "(+\\|\\[+\\|{+")
      (expect (plist-get cap :window-flip) :to-be nil)
      (expect (plist-get cap :action) :to-be nil)
      (expect (plist-get cap :avy-all-windows) :to-be nil)
      (expect (plist-get cap :avy-action) :to-be nil)))

  (it "avy-goto-end-sexp scopes to the current window and passes a goto-end action"
    (let* ((avy-all-windows t)
           (avy-action nil)
           (cap (sexp-transient-test--capture-avy-jump
                 (lambda ()
                   (let ((this-command 'avy-goto-end-sexp))
                     (avy-goto-end-sexp))))))
      (expect (plist-get cap :regex) :to-equal "\\([^])}>]+\\)[])}]+")
      (expect (plist-get cap :window-flip) :to-be nil)
      (expect (plist-get cap :avy-all-windows) :to-be nil)
      (expect (functionp (plist-get cap :action)) :to-be-truthy)))

  (it "labels the two avy suffixes with their delimiter"
    (let ((alist (transient-layout-suffix-alist
                  (get 'sexp-transient 'transient--layout))))
      (expect (cdr (assq 'avy-goto-beg-sexp alist)) :to-equal "avy (")
      (expect (cdr (assq 'avy-goto-end-sexp alist)) :to-equal "avy )"))))

(defconst sexp-transient-test--text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("(" ")" "[" "]" "{" "}" "a" " " "\n"))))
  "Text of brackets, words and whitespace.")

(defun sexp-transient-test--brackets (text)
  "Buffer positions of the brackets in TEXT."
  (seq-keep (lambda (i) (when (memq (aref text i) '(?\( ?\) ?\[ ?\] ?{ ?}))
                          (1+ i)))
            (number-sequence 0 (1- (length text)))))

(describe "sp-evil-sexp-go-forward"
  (it "moves onto the first bracket after the one under point"
    (tc/checking "go forward" (:num-tests 100 :max-size 20)
        [text sexp-transient-test--text-gen
         pick gen/nat]
      (with-temp-buffer
        (insert text)
        (let* ((start (1+ (mod pick (1+ (length text)))))
               (target (seq-find (lambda (q) (< start q))
                                 (sexp-transient-test--brackets text))))
          (goto-char start)
          (if target
              (progn (sp-evil-sexp-go-forward)
                     (expect (point) :to-equal target))
            (expect (sp-evil-sexp-go-forward) :to-throw)))))))

(describe "sp-evil-sexp-go-back"
  (it "moves onto the last bracket before the one under point"
    (tc/checking "go back" (:num-tests 100 :max-size 20)
        [text sexp-transient-test--text-gen
         pick gen/nat]
      (with-temp-buffer
        (insert text)
        (let* ((start (1+ (mod pick (1+ (length text)))))
               (target (car (last (seq-filter (lambda (q) (< q start))
                                              (sexp-transient-test--brackets text))))))
          (goto-char start)
          (if target
              (progn (sp-evil-sexp-go-back)
                     (expect (point) :to-equal target))
            (expect (sp-evil-sexp-go-back) :to-throw))))))
  (it "steps onto the bracket right before point"
    (with-temp-buffer
      (insert "((")
      (goto-char 2)
      (sp-evil-sexp-go-back)
      (expect (point) :to-equal 1)))
  (it "undoes a step forward"
    (with-temp-buffer
      (insert "(foo (bar))")
      (goto-char 6)
      (sp-evil-sexp-go-forward)
      (expect (point) :to-equal 10)
      (sp-evil-sexp-go-back)
      (expect (point) :to-equal 6))))

(defmacro with-sexp-transient-sp-stubs (&rest body)
  "Run BODY with the two smartparens motions the sexp commands use stubbed."
  `(cl-letf (((symbol-function 'sp-beginning-of-sexp)
              (lambda (&rest _) (backward-up-list) (forward-char)))
             ((symbol-function 'sp-mark-sexp)
              (lambda (&rest _) (push-mark (scan-sexps (point) 1) t t))))
     ,@body))

(describe "sp-narrow-to-current-sexp"
  (it "narrows to the sexp around point and leaves point and mark alone"
    (with-temp-buffer
      (insert "(a (b c) d)")
      (goto-char 7)
      (let ((transient-mark-mode t))
        (with-sexp-transient-sp-stubs
         (sp-narrow-to-current-sexp))
        (expect (buffer-string) :to-equal "(b c)")
        (expect (point) :to-equal 7)
        (expect mark-active :to-be nil)))))

(describe "sp-edit-indirect-current-sexp"
  (it "edits the sexp around point in the parent buffer's mode"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(a (b c) d)")
      (goto-char 7)
      (let ((parent (current-buffer))
            (seen nil))
        (cl-letf (((symbol-function 'edit-indirect-region)
                   (lambda (&rest args)
                     (interactive)
                     (setq seen (list args (bound-and-true-p edit-indirect-guess-mode-function))))))
          (with-sexp-transient-sp-stubs
           (sp-edit-indirect-current-sexp)))
        (expect (car seen) :to-equal '(4 9 t))
        (with-temp-buffer
          (funcall (cadr seen) parent 4 9)
          (expect major-mode :to-be 'emacs-lisp-mode))))))

(describe "sp-pp-eval-current-in-mode"
  (it "pretty-prints with cider in clojure buffers and with pp elsewhere"
    (let ((called nil))
      (cl-letf (((symbol-function 'cider-pprint-eval-sexp-at-point)
                 (lambda () (interactive) (push 'cider called)))
                ((symbol-function 'pp-eval-current)
                 (lambda () (interactive) (push 'pp called))))
        (with-temp-buffer
          (sexp-transient-test-clojure-mode)
          (sp-pp-eval-current-in-mode))
        (with-temp-buffer
          (sp-pp-eval-current-in-mode)))
      (expect called :to-equal '(pp cider)))))

(describe "sp-eval-current-in-mode"
  (it "routes clojure eval to cider"
    (let (called)
      (cl-letf (((symbol-function 'cider-eval-sexp-at-point*)
                 (lambda () (interactive) (setq called 'cider))))
        (with-temp-buffer
          (sexp-transient-test-clojure-mode)
          (sp-eval-current-in-mode)))
      (expect called :to-be 'cider)))
  ;; guards the doom.d rename: sp-eval-current-sexp -> eval-current-sexp.
  ;; If the reference reverted, call-interactively would hit the void old
  ;; name and error instead of reaching this stub.
  (it "routes non-clojure eval to eval-current-sexp"
    (let (called)
      (cl-letf (((symbol-function 'eval-current-sexp)
                 (lambda () (interactive) (setq called 'eval-current-sexp))))
        (with-temp-buffer
          (fundamental-mode)
          (call-interactively #'sp-eval-current-in-mode)))
      (expect called :to-be 'eval-current-sexp))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
