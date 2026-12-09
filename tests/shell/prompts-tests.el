;;; tests/shell/prompts-tests.el --- shell/autoload/prompts.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)

;; eshell is not started here: the prompt reads only these two.
(defvar eshell-last-command-status 0)
(unless (fboundp 'eshell/pwd)
  (defun eshell/pwd (&rest _) default-directory))

(load-module-file "modules/shell/autoload/prompts.el")

(defun prompts-tests--git (symbolic describe)
  "Stub `doom-call-process' so git answers SYMBOLIC and DESCRIBE.
Each is a (STATUS . OUTPUT) pair for its git subcommand."
  (spy-on 'doom-call-process :and-call-fake
          (lambda (&rest args)
            (pcase args
              ('("git" "symbolic-ref" "-q" "--short" "HEAD") symbolic)
              ('("git" "describe" "--all" "--always" "HEAD") describe)
              (_ (error "Unexpected command %S" args))))))

(defconst prompts-tests--regexp
  (with-temp-buffer
    (insert-file-contents (expand-file-name "modules/shell/config.el" test-config-root))
    (search-forward "eshell-prompt-regexp ")
    (read (current-buffer)))
  "The `eshell-prompt-regexp' the shell config sets.")

(describe "current-git-branch"
  (it "names the checked-out branch"
    (prompts-tests--git '(0 . "main") '(0 . "heads/main"))
    (expect (current-git-branch) :to-equal " [main]"))

  (it "falls back to git describe on a detached HEAD"
    (prompts-tests--git '(1 . "") '(0 . "tags/v1.0"))
    (expect (current-git-branch) :to-equal " [tags/v1.0]"))

  (it "is empty outside a repository"
    (prompts-tests--git '(128 . "fatal") '(128 . "fatal"))
    (expect (current-git-branch) :to-equal "")))

(describe "eshell-default-prompt-fn"
  (before-each
    (spy-on 'eshell/pwd :and-call-fake (lambda (&rest _) default-directory)))

  (it "shows the abbreviated directory, the branch and a success lambda"
    (prompts-tests--git '(0 . "main") nil)
    (with-temp-buffer
      (let* ((default-directory (expand-file-name "~/src/"))
             (eshell-last-command-status 0)
             (prompt (eshell-default-prompt-fn)))
        (expect (substring-no-properties prompt) :to-equal "~/src/ [main] λ ")
        (expect (get-text-property 0 'face prompt) :to-be 'eshell-prompt-pwd)
        (expect (get-text-property 7 'face prompt) :to-be 'eshell-prompt-git-branch)
        (expect (get-text-property 14 'face prompt) :to-be 'success)
        (expect (get-text-property 15 'face prompt) :to-be nil))))

  (it "marks a failed command and starts on a fresh line after output"
    (prompts-tests--git '(128 . "") '(128 . ""))
    (with-temp-buffer
      (insert "output")
      (let* ((default-directory "/tmp/")
             (eshell-last-command-status 1)
             (prompt (eshell-default-prompt-fn)))
        (expect (substring-no-properties prompt) :to-equal "\n/tmp/ λ ")
        (expect (get-text-property 7 'face prompt) :to-be 'error))))

  (it "always ends in what the config's eshell-prompt-regexp recognizes"
    (tc/checking "prompt matches eshell-prompt-regexp to its end" (:num-tests 100 :max-size 15)
        [dir (gen/fmap (lambda (parts) (apply #'concat "/" parts))
                       (gen/list (gen/elements '("a" "B" "1" " " "-" "/" "λ" "é"))))
         branch (gen/one-of [(gen/return nil)
                             (gen/not-empty gen/string-alphanumeric)])
         status (gen/elements '(0 1 127))
         output gen/boolean]
      (prompts-tests--git (if branch (cons 0 branch) '(1 . ""))
                          (if branch (cons 0 branch) '(128 . "")))
      (with-temp-buffer
        (when output (insert "out"))
        (let* ((default-directory dir)
               (eshell-last-command-status status)
               (prompt (substring-no-properties (eshell-default-prompt-fn)))
               (line-start (if output 1 0)))
          (expect (string-match prompts-tests--regexp prompt line-start)
                  :to-equal line-start)
          (expect (match-end 0) :to-equal (length prompt)))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
