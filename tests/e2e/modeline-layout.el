;;; tests/e2e/modeline-layout.el --- the custom modeline layout applies -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs.  The batch
;; suite stubs doom-modeline, and only the real package rejects a segment
;; name it does not define.

(defun modeline-layout-e2e ()
  "Apply the custom `main' layout against the installed doom-modeline."
  (require 'doom-modeline)
  (let ((err (condition-case e
                 (progn (apply-custom-modeline) nil)
               (error e))))
    (list (list :label "modeline: doom-modeline defines every segment of the custom layout"
                :ok (null err) :err err))))

(add-to-list 'e2e-scenarios #'modeline-layout-e2e)
