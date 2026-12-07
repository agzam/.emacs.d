;;; tests/modeline/config-tests.el --- modules/modeline/config.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

(defun modeline-config-tests--advice-form (name)
  "Return the `defadvice!' form NAME from the config's doom-modeline block."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/modeline/config.el" test-config-root))
    (goto-char (point-min))
    (let (block)
      (condition-case nil
          (while (not block)
            (let ((f (read (current-buffer))))
              (when (and (eq (car-safe f) 'use-package)
                         (eq (cadr f) 'doom-modeline))
                (setq block f))))
        (end-of-file nil))
      (cl-find-if (lambda (f) (and (eq (car-safe f) 'defadvice!)
                                   (eq (cadr f) name)))
                  (use-package-body-forms (cddr block) :config)))))

(load-module-file "modules/writing/autoload/input-method.el")

;; doom-modeline is absent from the batch tier; the advice replaces its
;; input-method segment whole, so stand-ins for it and its spacer do.
(defun doom-modeline-segment--input-method ()
  "Stand-in for doom-modeline's input-method segment."
  "stock")
(defun doom-modeline-spc ()
  "Stand-in for doom-modeline's spacer."
  " ")

(eval (modeline-config-tests--advice-form 'doom-modeline-input-method-badge-a) t)

(describe "doom-modeline input-method segment"
  (it "shows the buffer's input method as a badge"
    (with-temp-buffer
      (activate-input-method "spanish-postfix")
      (expect (doom-modeline-segment--input-method) :to-equal "  ES  ")))

  (it "shows nothing without an input method"
    (with-temp-buffer
      (expect (doom-modeline-segment--input-method) :to-be nil))))
