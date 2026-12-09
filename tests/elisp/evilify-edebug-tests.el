;;; tests/elisp/evilify-edebug-tests.el --- elisp/autoload/evilify-edebug.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; evil-collection isn't installed in the batch tier - stub the feature;
;; edebug is built-in and loads for real. Live keybinding behavior is
;; probe/live territory.
(provide 'evil-collection)

;; evil declares it special; without evil the command's let would bind it lexically
(defvar evil-move-beyond-eol nil)

(load-module-file "modules/elisp/autoload/evilify-edebug.el")

(defconst evilify-edebug-tests--normal-bindings
  `(("v" . nil) ("s" . edebug-step-mode) ("\C-n" . edebug-next-mode)
    ("go" . edebug-go-mode) ("gO" . edebug-Go-nonstop-mode)
    ("t" . edebug-trace-mode) ("T" . edebug-Trace-fast-mode)
    ("c" . edebug-continue-mode) ("C" . edebug-Continue-fast-mode)
    ("f" . edebug-forward-sexp) ("H" . edebug-goto-here)
    ("I" . edebug-instrument-callee) ("\C-i" . edebug-step-in)
    ("o" . edebug-step-out)
    ("q" . top-level) ("Q" . edebug-top-level-nonstop)
    ("a" . abort-recursive-edit) ("S" . edebug-stop)
    ("b" . edebug-set-breakpoint) ("u" . edebug-unset-breakpoint)
    ("B" . edebug-next-breakpoint) ("x" . edebug-set-conditional-breakpoint)
    ("X" . edebug-set-global-break-condition)
    ("r" . edebug-previous-result) ("e" . edebug-eval-expression)
    (,(kbd "C-x C-e") . edebug-eval-last-sexp) ("EL" . edebug-visit-eval-list)
    ("WW" . edebug-where) ("p" . edebug-bounce-point)
    ("P" . edebug-view-outside) ("WS" . edebug-toggle-save-windows)
    ("g?" . edebug-help) ("d" . edebug-backtrace)
    ("-" . negative-argument) ("=" . edebug-temp-display-freq-count)
    (,(kbd "C-c C-s") . edebug-step-mode) (,(kbd "C-c C-n") . edebug-next-mode)
    (,(kbd "C-c C-c") . edebug-go-mode) (,(kbd "C-x SPC") . edebug-set-breakpoint)
    (,(kbd "C-c C-d") . edebug-unset-breakpoint)
    (,(kbd "C-c C-t") . conditional-breakpoint-command)
    (,(kbd "C-c C-l") . edebug-where))
  "Normal-state edebug bindings; the C-c C-t command is checked separately.")

(defun evilify-edebug-tests--pairs (keys)
  "Turn the flat KEYS list of a define-key call into (KEY . DEF) pairs."
  (when keys
    (cons (cons (car keys) (cadr keys))
          (evilify-edebug-tests--pairs (cddr keys)))))

(defun evilify-edebug-tests--setup ()
  "Run the setup with stubs; return (INITIAL-STATE HOOK CALLS)."
  (let (initial-state calls)
    (cl-letf (((symbol-function 'evil-set-initial-state)
               (lambda (mode state) (setq initial-state (cons mode state))))
              ((symbol-function 'evil-collection-define-key)
               (lambda (state map &rest keys)
                 (push (list state map (evilify-edebug-tests--pairs keys)) calls))))
      (let ((edebug-mode-hook nil))
        (evilify-edebug-setup)
        (list initial-state edebug-mode-hook (nreverse calls))))))

(describe "evilify-edebug-setup"
  (it "sets the initial state and normalizes keymaps on entry"
    (pcase-let ((`(,state ,hook ,_) (evilify-edebug-tests--setup)))
      (expect state :to-equal '(edebug-mode . normal))
      (expect hook :to-equal '(evil-normalize-keymaps))))

  (it "unbinds g, G, h and v in every state"
    (expect (car (nth 2 (evilify-edebug-tests--setup)))
            :to-equal '(nil edebug-mode-map
                            (("g" . nil) ("G" . nil) ("h" . nil) ("v" . nil)))))

  (it "lays down the full normal-state table"
    (pcase-let ((`(,state ,map ,pairs) (cadr (nth 2 (evilify-edebug-tests--setup)))))
      (expect (list state map) :to-equal '(normal edebug-mode-map))
      (expect (mapcar (lambda (pair)
                        (if (functionp (cdr pair))
                            (cons (car pair) (if (symbolp (cdr pair)) (cdr pair)
                                               'conditional-breakpoint-command))
                          pair))
                      pairs)
              :to-equal evilify-edebug-tests--normal-bindings)))

  (it "binds C-c C-t to a conditional-breakpoint command"
    (let* ((pairs (nth 2 (cadr (nth 2 (evilify-edebug-tests--setup)))))
           (command (cdr (assoc (kbd "C-c C-t") pairs)))
           called-with)
      (expect (commandp command) :to-be-truthy)
      (cl-letf (((symbol-function 'edebug-set-breakpoint)
                 (lambda (arg) (setq called-with (list arg)))))
        (funcall command))
      (expect called-with :to-equal '(t)))))

(describe "edebug-eval-current-sexp"
  (it "evals from the end of the enclosing sexp, keeping point"
    (let (evaled-at moved-beyond)
      (cl-letf (((symbol-function 'sp-get-enclosing-sexp) (lambda () '(:beg 1 :end 8)))
                ((symbol-function 'sp-get-expression) (lambda () '(:beg 1 :end 3)))
                ((symbol-function 'edebug-eval-last-sexp)
                 (lambda (&optional _arg) (interactive "P")
                   (setq evaled-at (point) moved-beyond evil-move-beyond-eol))))
        (with-temp-buffer
          (insert "(+ 1 2) more")
          (goto-char 4)
          (edebug-eval-current-sexp)
          (expect (point) :to-be 4)))
      (expect evaled-at :to-be 8)
      (expect moved-beyond :to-be t)))

  (it "falls back to the expression at point outside any sexp"
    (let (evaled-at)
      (cl-letf (((symbol-function 'sp-get-enclosing-sexp) (lambda () nil))
                ((symbol-function 'sp-get-expression) (lambda () '(:beg 1 :end 4)))
                ((symbol-function 'edebug-eval-last-sexp)
                 (lambda (&optional _arg) (interactive "P") (setq evaled-at (point)))))
        (with-temp-buffer
          (insert "foo bar")
          (goto-char 2)
          (edebug-eval-current-sexp)))
      (expect evaled-at :to-be 4))))
