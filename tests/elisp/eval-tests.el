;;; tests/elisp/eval-tests.el --- elisp/autoload/eval.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; smartparens/eros aren't installed in the batch tier; the sexp-motion
;; eval pair is exercised through stubs here, for real in the probe.

;; evil declares it special; without evil the commands' let would bind it lexically
(defvar evil-move-beyond-eol nil)

(load-module-file "modules/elisp/autoload/eval.el")

(describe "sharp-quote"
  (it "expands # to #' in code"
    (with-temp-buffer
      (emacs-lisp-mode)
      (let ((last-command-event ?#))
        (sharp-quote))
      (expect (buffer-string) :to-equal "#'")))

  (it "stays a plain # inside strings"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "\"str\"")
      (backward-char 1)
      (let ((last-command-event ?#))
        (sharp-quote))
      (expect (buffer-string) :to-equal "\"str#\"")))

  (it "stays a plain # inside comments"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert ";; see ")
      (let ((last-command-event ?#))
        (sharp-quote))
      (expect (buffer-string) :to-equal ";; see #")))

  (it "does not double up before an existing quote"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "'sym")
      (goto-char (point-min))
      (let ((last-command-event ?#))
        (sharp-quote))
      (expect (buffer-string) :to-equal "#'sym"))))

(defun eval-tests--sexp-run (text pos)
  "Run `eval-current-sexp' at POS in TEXT; return what the stubs saw."
  (let (climbed-from evaled-with)
    (cl-letf (((symbol-function 'sp-up-sexp)
               (lambda (&rest _) (setq climbed-from (point))))
              ((symbol-function 'eros-eval-last-sexp)
               (lambda () (interactive) (setq evaled-with evil-move-beyond-eol))))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert text)
        (goto-char pos)
        (eval-current-sexp)
        (list :climbed-from climbed-from :evaled-with evaled-with :point (point))))))

(describe "eval-current-sexp"
  (it "climbs out of the enclosing sexp and evals through eros"
    (expect (eval-tests--sexp-run "(+ 1 2)" 3)
            :to-equal '(:climbed-from 3 :evaled-with t :point 3)))

  (it "steps inside a sexp whose opening bracket is at point"
    (dolist (text '("(+ 1 2)" "[1 2]" "{a}"))
      (expect (plist-get (eval-tests--sexp-run text 1) :climbed-from) :to-be 2))))

(describe "pp-eval-current"
  (it "pp-evals from the end of the enclosing sexp, keeping point"
    (let (evaled-at moved-beyond)
      (cl-letf (((symbol-function 'sp-get-enclosing-sexp) (lambda () '(:beg 1 :end 8)))
                ((symbol-function 'sp-get-expression) (lambda () '(:beg 1 :end 3)))
                ((symbol-function 'pp-eval-last-sexp)
                 (lambda (_arg) (interactive "P")
                   (setq evaled-at (point) moved-beyond evil-move-beyond-eol))))
        (with-temp-buffer
          (insert "(+ 1 2) more")
          (goto-char 4)
          (pp-eval-current)
          (expect (point) :to-be 4)))
      (expect evaled-at :to-be 8)
      (expect moved-beyond :to-be t)))

  (it "falls back to the expression at point outside any sexp"
    (let (evaled-at)
      (cl-letf (((symbol-function 'sp-get-enclosing-sexp) (lambda () nil))
                ((symbol-function 'sp-get-expression) (lambda () '(:beg 1 :end 4)))
                ((symbol-function 'pp-eval-last-sexp)
                 (lambda (_arg) (interactive "P") (setq evaled-at (point)))))
        (with-temp-buffer
          (insert "foo bar")
          (goto-char 2)
          (pp-eval-current)))
      (expect evaled-at :to-be 4))))

(describe "eval-current-with-log"
  (it "pops only the *Messages* delta into a fresh *eval* buffer"
    (let (shown)
      (with-current-buffer (messages-buffer)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert "older-line\n")))
      (with-current-buffer (get-buffer-create "*eval*")
        (insert "stale eval text\n"))
      (cl-letf (((symbol-function 'eval-current-sexp)
                 (lambda ()
                   (with-current-buffer (messages-buffer)
                     (let ((inhibit-read-only t))
                       (goto-char (point-max))
                       (insert "hello-log-42\n")))))
                ((symbol-function 'switch-to-buffer-other-window)
                 (lambda (buf) (setq shown buf))))
        (unwind-protect
            (progn
              (eval-current-with-log)
              (expect (buffer-name shown) :to-equal "*eval*")
              (expect (with-current-buffer "*eval*" (buffer-string))
                      :to-equal "hello-log-42\n"))
          (when (get-buffer "*eval*") (kill-buffer "*eval*")))))))

(describe "edebug-instrument-defun-on/off"
  (it "evals the defun with and without edebug instrumentation"
    (let (args)
      (cl-letf (((symbol-function 'eval-defun) (lambda (arg) (push arg args))))
        (edebug-instrument-defun-on)
        (edebug-instrument-defun-off))
      (expect (nreverse args) :to-equal '(edebugit nil)))))
