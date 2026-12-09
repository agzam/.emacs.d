;;; tests/snippets/rjsx-mode-yas-setup-tests.el --- snippets/rjsx-mode/.yas-setup.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(with-fake-feature 'yasnippet
  (load-module-file "snippets/rjsx-mode/.yas-setup.el"))

(describe "yas-jsx-get-class-name-by-file-name"
  (it "is empty in a buffer without a file"
    (with-temp-buffer
      (expect (yas-jsx-get-class-name-by-file-name) :to-equal "")))
  (it "takes the file's base name"
    (with-temp-buffer
      (setq buffer-file-name "/src/components/Button.jsx")
      (expect (yas-jsx-get-class-name-by-file-name) :to-equal "Button")))
  (it "takes the directory name for an index file"
    (with-temp-buffer
      (setq buffer-file-name "/src/components/Modal/index.js")
      (expect (yas-jsx-get-class-name-by-file-name) :to-equal "Modal"))))

(describe "yas-snake-case"
  (it "joins the upcased words with single underscores"
    (tc/checking "snake case" (:num-tests 100 :max-size 20)
        [parts (gen/list (gen/elements '("ab" "Cd" "x1" "9" " " "-" "." "__")))]
      (let* ((s (apply #'concat parts))
             (out (yas-snake-case s)))
        (expect out :to-match "\\`\\(?:[A-Z0-9]+\\(?:_[A-Z0-9]+\\)*\\)?\\'")
        (expect (string-replace "_" "" out)
                :to-equal (upcase (replace-regexp-in-string "[^[:alnum:]]" "" s))))))
  (it "splits on every run of separators"
    (expect (yas-snake-case "fooBar baz-qux.1") :to-equal "FOOBAR_BAZ_QUX_1")))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
