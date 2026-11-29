;;; tests/completion/completion-preview-tests.el --- completion-preview command specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'completion-preview)

(load-module-file "modules/completion/autoload/completion-preview.el")

(describe "completion-preview-accept-or-slurp"
  (it "accepts the preview when one is active"
    (spy-on 'completion-preview-insert)
    (with-temp-buffer
      (setq-local completion-preview-active-mode t)
      (completion-preview-accept-or-slurp))
    (expect 'completion-preview-insert :to-have-been-called))
  (it "falls back to slurp when no preview is active"
    (let (called)
      (cl-letf (((symbol-function 'sp-forward-slurp-sexp)
                 (lambda () (interactive) (setq called t))))
        (with-temp-buffer
          (completion-preview-accept-or-slurp)))
      (expect called :to-be-truthy))))

(describe "completion-preview-next-candidate-guard-a"
  (it "returns what cycling returns"
    (expect (completion-preview-next-candidate-guard-a (lambda (n) (* 2 n)) 3)
            :to-equal 6))
  (it "hides the preview when cycling hits a stale overlay"
    (with-temp-buffer
      (setq-local completion-preview-active-mode t)
      (spy-on 'completion-preview-active-mode)
      (completion-preview-next-candidate-guard-a
       (lambda (&rest _) (signal 'args-out-of-range '(1 2))) 1)
      (expect 'completion-preview-active-mode :to-have-been-called-with -1))))
