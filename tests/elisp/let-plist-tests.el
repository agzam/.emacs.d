;;; tests/elisp/let-plist-tests.el --- elisp/autoload/let-plist.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

;; must load before the `it' bodies are read - they expand the macro
(load-module-file "modules/elisp/autoload/let-plist.el")

(describe "let-plist"
  (it "binds dotted symbols to plist values"
    (expect (let-plist '(:a 1 :b 2) (+ .a .b)) :to-equal 3))

  (it "reaches into nested plists"
    (expect (let-plist '(:user (:name "rob" :id 7)) (list .user.name .user.id))
            :to-equal '("rob" 7)))

  (it "leaves plain dots alone"
    (expect (let-plist '(:a 5) (let ((\.raw 1)) (+ .a \.raw)))
            :to-equal 6))

  (it "returns nil for absent keys"
    (expect (let-plist '(:a 1) .missing) :to-be nil)))

(defconst let-plist-tests--key-gen
  (gen/fmap #'concat
            (gen/vector (gen/elements '(?a ?b ?c ?- ?1)) 1 3))
  "Plist key names; never \"noise\", the decoy key at every level.")

(defun let-plist-tests--nest (names value)
  "Plist holding VALUE under the key path NAMES, with a decoy key per level."
  (if names
      (list :noise 'decoy
            (intern (concat ":" (car names)))
            (let-plist-tests--nest (cdr names) value))
    value))

(describe "let-plist--access-sexp"
  (it "reads the value at any dotted key path"
    (tc/checking "access" (:num-tests 100 :max-size 20)
        [names (gen/not-empty (gen/list let-plist-tests--key-gen))
         value gen/small-integer]
      (let ((plist (let-plist-tests--nest names value))
            (sym (intern (concat "." (string-join names ".")))))
        (expect (eval (let-plist--access-sexp sym 'v) `((v . ,plist)))
                :to-equal value)
        (expect (eval `(let-plist ',plist ,sym) t) :to-equal value))))

  (it "builds nested plist-get calls, innermost key first"
    (expect (let-plist--access-sexp '.user.name 'v)
            :to-equal '(plist-get (plist-get v ':user) ':name)))

  (it "turns a double-dotted symbol into its single-dotted self"
    (expect (let-plist--access-sexp '..raw 'v) :to-be '.raw)))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
