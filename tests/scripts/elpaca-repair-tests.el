;;; tests/scripts/elpaca-repair-tests.el --- repair verdict specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; Loading the script is safe here: the driver is gated on (featurep 'elpaca),
;; which the sandbox never has - only the report function gets defined.
(load-module-file "scripts/elpaca-repair.el")

(describe "elpaca-repair-report"
  (it "passes a clean run with nothing to repair"
    (pcase-let ((`(,ok . ,text)
                 (elpaca-repair-report '((evil . finished) (magit . finished))
                                       nil nil)))
      (expect ok :to-be-truthy)
      (expect text :to-match "\\`REPAIR-OK\n")
      (expect text :to-match "packages: 2 processed, 0 failed/blocked, 0 rebuilt\n")
      (expect text :to-match "nothing to repair\n")))

  (it "passes and lists what it rebuilt"
    (pcase-let ((`(,ok . ,text)
                 (elpaca-repair-report '((vulpea . finished))
                                       '((vulpea . half-built)) nil)))
      (expect ok :to-be-truthy)
      (expect text :to-match "\\`REPAIR-OK\n")
      (expect text :to-match "packages: 1 processed, 0 failed/blocked, 1 rebuilt\n")
      (expect text :to-match "  rebuilt vulpea (half-built)\n")
      (expect text :not :to-match "nothing to repair")))

  (it "fails on a failed/blocked status"
    (pcase-let ((`(,ok . ,text)
                 (elpaca-repair-report '((evil . finished) (ghostel . failed))
                                       nil nil)))
      (expect ok :to-be nil)
      (expect text :to-match "\\`REPAIR-FAILED\n")
      (expect text :to-match "  ghostel: failed\n")))

  (it "fails when a rebuild did not actually heal the package"
    (pcase-let ((`(,ok . ,text)
                 (elpaca-repair-report '((vulpea . finished))
                                       '((vulpea . half-built))
                                       '((vulpea . half-built)))))
      (expect ok :to-be nil)
      (expect text :to-match "\\`REPAIR-FAILED\n")
      (expect text :to-match "  STILL BROKEN vulpea (half-built)\n")))

  (it "puts every entry of each list on its own line, in order"
    (expect (elpaca-repair-report '((a . failed) (b . blocked) (c . finished))
                                  '((d . stale) (e . half-built))
                                  '((f . stale) (g . half-built)))
            :to-equal
            (cons nil (concat "REPAIR-FAILED\n"
                              "packages: 3 processed, 2 failed/blocked, 2 rebuilt\n"
                              "  a: failed\n  b: blocked\n"
                              "  rebuilt d (stale)\n  rebuilt e (half-built)\n"
                              "  STILL BROKEN f (stale)\n  STILL BROKEN g (half-built)\n"))))

  (it "follows its contract on generated runs"
    (stest/checking 'elpaca-repair-report '(:spec-test-check/opts (:num-tests 100)))))

(defun elpaca-repair-tests--pair (cdrs)
  "Spec of a (SYMBOL . X) cons whose X is one of CDRS."
  (s/with-gen
   (lambda (x) (and (consp x) (symbolp (car x)) (memq (cdr x) cdrs)))
   (lambda ()
     (gen/fmap (lambda (pair) (cons (intern (aref pair 0)) (aref pair 1)))
               (gen/tuple (gen/not-empty gen/string-alphanumeric)
                          (gen/elements cdrs))))))

(s/def :elpaca/status-entry
  (elpaca-repair-tests--pair '(finished failed blocked queued building)))
(s/def :elpaca/broken-entry (elpaca-repair-tests--pair '(half-built stale dirty)))
(s/def :elpaca/statuses (s/coll-of :elpaca/status-entry :kind listp))
(s/def :elpaca/broken (s/coll-of :elpaca/broken-entry :kind listp))

(s/fdef elpaca-repair-report
  :args (s/cat :statuses :elpaca/statuses :rebuilt :elpaca/broken :remaining :elpaca/broken)
  :ret (lambda (r) (and (consp r) (booleanp (car r)) (stringp (cdr r))))
  ;; the verdict holds exactly when nothing failed and nothing stayed broken,
  ;; and the text has a line per failed, rebuilt and still-broken entry
  :fn (lambda (%)
        (let* ((args (plist-get % :args))
               (bad (seq-count (lambda (s) (memq (cdr s) '(failed blocked)))
                               (plist-get args :statuses)))
               (rebuilt (length (plist-get args :rebuilt)))
               (remaining (length (plist-get args :remaining)))
               (ok (and (zerop bad) (zerop remaining)))
               (lines (split-string (cdr (plist-get % :ret)) "\n" t)))
          (and (eq ok (car (plist-get % :ret)))
               (= (length lines)
                  (+ 2 bad rebuilt remaining (if (and ok (zerop rebuilt)) 1 0)))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
