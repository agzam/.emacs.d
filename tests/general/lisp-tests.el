;;; tests/general/lisp-tests.el --- general/autoload/lisp.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/general/autoload/lisp.el")

;; smartparens, evil and lsp-mode are no test dependencies: sp-mark-sexp
;; marks the sexp at point the way smartparens does, the rest record calls.
(defvar lsp-mode)

(defun lisp-tests--reindent (text pos &optional lsp)
  "Run `sp-reindent' at POS over TEXT; LSP non-nil turns lsp-mode on.
Return (FORMATTER BEG END POINT MARK) - the region the formatter got."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert text)
    (goto-char pos)
    (set-mark 1)
    (let ((lsp-mode lsp)
          called)
      (cl-letf (((symbol-function 'sp-mark-sexp)
                 (lambda () (set-mark (save-excursion (forward-sexp) (point)))))
                ((symbol-function 'evil-indent)
                 (lambda (beg end) (setq called (list 'evil-indent beg end))))
                ((symbol-function 'lsp-format-region)
                 (lambda (beg end) (setq called (list 'lsp beg end)))))
        (sp-reindent)
        (append called (list (point) (mark t)))))))

(describe "sp-reindent"
  (it "indents the list around point and puts point and mark back"
    (expect (lisp-tests--reindent "(a (b c) d)" 6)
            :to-equal '(evil-indent 4 9 6 1)))

  (it "indents the list that starts at point"
    (expect (lisp-tests--reindent "(a (b c) d)" 4)
            :to-equal '(evil-indent 4 9 4 1)))

  (it "treats a vector opening at point as the sexp"
    (expect (lisp-tests--reindent "(a [b c] d)" 4)
            :to-equal '(evil-indent 4 9 4 1)))

  (it "leaves the formatting to lsp when lsp-mode is on"
    (expect (lisp-tests--reindent "(a (b c) d)" 6 t)
            :to-equal '(lsp 4 9 6 1))))

(describe "sp-wrap-sexp"
  (it "wraps the sexp in parentheses"
    (let (pair)
      (cl-letf (((symbol-function 'sp-wrap-with-pair)
                 (lambda (p) (setq pair p))))
        (sp-wrap-sexp))
      (expect pair :to-equal "("))))
