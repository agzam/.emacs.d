;;; modules/completion/autoload/completion-preview.el -*- lexical-binding: t; -*-

;; Commands around the built-in completion-preview-mode; the candidate bar
;; comes from hintsight.  Wiring (hooks/advice/keys) lives in ../config.el.

(require 'completion-preview)

;;;###autoload
(defun completion-preview-accept-or-slurp ()
  "Accept the completion preview if one is shown, else `sp-forward-slurp-sexp'.
Lets one key accept a preview without losing its slurp binding."
  (interactive)
  (if (bound-and-true-p completion-preview-active-mode)
      (completion-preview-insert)
    (call-interactively #'sp-forward-slurp-sexp)))

;;;###autoload
(defun completion-preview-next-candidate-guard-a (orig &rest args)
  "Call ORIG with ARGS, hiding the preview if cycling hits a stale overlay.
Overlay positions go stale in buffers rewritten under it (eca-chat streaming)."
  (condition-case nil
      (apply orig args)
    (args-out-of-range
     (when (bound-and-true-p completion-preview-active-mode)
       (completion-preview-active-mode -1)))))

;;;###autoload
(defun after-org-heading-stars-p ()
  "Non-nil in Org when only a heading's stars and spaces precede point."
  (and (derived-mode-p 'org-mode)
       (looking-back "^\\*+ *" (pos-bol))))
