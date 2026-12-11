;;; tests/completion/completion-preview-tests.el --- completion-preview command specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'completion-preview)
(require 'org)
(require 'test-check)

(load-module-file "modules/completion/autoload/completion-preview.el")

(defconst completion-preview-tests--line-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("*" "**" " " "\t" "a" "2026" "-"))))
  "Text of an Org line: heading stars, spaces and the words of a title.")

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

(describe "after-org-heading-stars-p"
  (it "holds in Org where only stars, then spaces, precede point on the line"
    (with-temp-buffer
      (org-mode)
      (tc/checking "heading stars" 100
          [above completion-preview-tests--line-gen
           before completion-preview-tests--line-gen
           after completion-preview-tests--line-gen]
        (erase-buffer)
        (insert above "\n" before)
        (save-excursion (insert after "\n* next"))
        (let ((stars (- (length before) (length (string-trim-left before "\\*+")))))
          (expect (and (after-org-heading-stars-p) t)
                  :to-be (and (< 0 stars)
                              (seq-every-p (lambda (c) (eq c ?\s))
                                           (substring before stars))))))))
  (it "holds after a new heading's stars, and not once its title starts"
    (with-temp-buffer
      (org-mode)
      (insert "* 2026-12-09 Wednesday\n* ")
      (expect (after-org-heading-stars-p) :to-be-truthy)
      (insert "2")
      (expect (after-org-heading-stars-p) :to-be nil)))
  (it "never holds outside Org"
    (with-temp-buffer
      (text-mode)
      (insert "* ")
      (expect (after-org-heading-stars-p) :to-be nil))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
