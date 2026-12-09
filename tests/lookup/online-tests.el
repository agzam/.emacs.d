;;; tests/lookup/online-tests.el --- lookup/autoload/online.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'url-parse)
(require 'test-check)
(require 'spec-test)

(defvar lookup-provider-url-alist
  '(("Fake" "https://fake.test/?q=%s")))
(defvar lookup-open-url-fn #'browse-url)

(load-module-file "modules/lookup/autoload/online.el")

(describe "lookup--online-provider"
  (before-each (setq lookup--last-provider nil))

  (it "prompts once, then reuses the answer per major-mode"
    (let ((asked 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (cl-incf asked) "Fake")))
        (expect (lookup--online-provider) :to-equal "Fake")
        (expect (lookup--online-provider) :to-equal "Fake")
        (expect asked :to-equal 1))))

  (it "force-p re-prompts"
    (setf (alist-get major-mode lookup--last-provider) "Fake")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Other")))
      (expect (lookup--online-provider 'force) :to-equal "Other"))))

(describe "lookup-online"
  (it "formats the query into the provider url"
    (let (opened)
      (let ((lookup-open-url-fn (lambda (url) (setq opened url))))
        (lookup-online "two words" "Fake")
        (expect opened :to-equal "https://fake.test/?q=two%20words"))))

  (it "user-errors on an unknown provider"
    (expect (lookup-online "q" "Nope") :to-throw 'user-error)))

(defun online-tests--query (url)
  "The decoded q parameter of URL."
  (thread-last (url-generic-parse-url url)
               url-filename
               (string-remove-prefix "/?")
               url-parse-query-string
               (assoc "q")
               cadr
               (funcall (lambda (s) (decode-coding-string s 'utf-8)))))

(describe "lookup--online-provider details"
  (before-each (setq lookup--last-provider nil))

  (it "remembers the provider under the namespace it is given"
    (spy-on 'completing-read :and-return-value "Fake")
    (lookup--online-provider nil 'docs)
    (expect lookup--last-provider :to-equal '((docs . "Fake")))
    (expect 'completing-read :to-have-been-called-with "Search on: " '("Fake") nil t)))

(describe "lookup-online-backend-fn"
  (before-each (setq lookup--last-provider nil))

  (it "reuses the remembered provider without a prefix"
    (setf (alist-get major-mode lookup--last-provider) "Fake")
    (spy-on 'completing-read :and-return-value "Other")
    (spy-on 'lookup-online)
    (let ((current-prefix-arg nil))
      (lookup-online-backend-fn "id"))
    (expect 'lookup-online :to-have-been-called-with "id" "Fake"))

  (it "prompts for the provider with a prefix"
    (setf (alist-get major-mode lookup--last-provider) "Fake")
    (spy-on 'completing-read :and-return-value "Other")
    (spy-on 'lookup-online)
    (let ((current-prefix-arg '(4)))
      (lookup-online-backend-fn "id"))
    (expect 'lookup-online :to-have-been-called-with "id" "Other")))

(describe "lookup-online backends"
  :var (opened)
  (before-each
    (setq opened nil lookup--last-provider nil))

  (cl-flet ((online (backends &optional query)
              (let ((lookup-provider-url-alist (list (cons "P" backends)))
                    (lookup-open-url-fn (lambda (url) (setq opened url))))
                (lookup-online query "P"))))
    (it "keeps a reserved character of the query inside the query"
      (online '("https://fake.test/?q=%s") "a&b")
      (expect (online-tests--query opened) :to-equal "a&b"))

    (it "round-trips any query through the search url"
      (tc/checking "q parameter decodes to the query" (:num-tests 100 :max-size 20)
          [query (gen/fmap (lambda (parts) (apply #'concat "x" parts))
                           (gen/list (gen/elements '("a" " " "&" "+" "#" "%" "=" "?" "/" "é" "λ" "'"))))]
        (online '("https://fake.test/?q=%s") query)
        (expect (online-tests--query opened) :to-equal query)))

    (it "asks for the query when none is given"
      (spy-on 'read-string :and-return-value "typed")
      (with-temp-buffer
        (insert (propertize "sym" 'face 'bold))
        (goto-char 1)
        (online '("https://fake.test/?q=%s")))
      (expect 'read-string :to-have-been-called-with "Search for (on P): " "sym")
      (expect (text-properties-at 0 (nth 1 (spy-calls-args-for 'read-string 0))) :to-be nil)
      (expect opened :to-equal "https://fake.test/?q=typed"))

    (it "stops at a function backend that handles the query"
      (cl-letf (((symbol-function 'online-tests--handler) (lambda (q) (equal q "id"))))
        (expect (online '(online-tests--handler "https://fake.test/?q=%s") "id") :to-be t)
        (expect opened :to-be nil)))

    (it "falls through a function backend that declines"
      (cl-letf (((symbol-function 'online-tests--handler) #'ignore))
        (online '(online-tests--handler "https://fake.test/?q=%s") "id")
        (expect opened :to-equal "https://fake.test/?q=id")))

    (it "forgets the provider and re-signals when a backend fails"
      (setf (alist-get major-mode lookup--last-provider) "P")
      (cl-letf (((symbol-function 'online-tests--handler)
                 (lambda (_) (signal 'file-error '("gone" "x")))))
        (let ((debug-on-error nil))
          (expect (online '(online-tests--handler) "id")
                  :to-throw 'file-error '("gone" "x"))))
      (expect (assq major-mode lookup--last-provider) :to-be nil))

    (it "rejects a backend that is neither a url nor a function"
      (expect (online '(42) "id") :to-throw 'wrong-type-argument))))

(describe "lookup-online-select"
  (it "prompts for the provider even when one is remembered"
    (let (opened)
      (spy-on 'completing-read :and-return-value "Fake")
      (spy-on 'read-string :and-return-value "q")
      (let ((lookup-open-url-fn (lambda (url) (setq opened url))))
        (with-temp-buffer
          (setq lookup--last-provider (list (cons major-mode "Other")))
          (lookup-online-select)))
      (expect opened :to-equal "https://fake.test/?q=q"))))

(s/def :lookup/provider-url-alist
  (s/map-of stringp (s/coll-of (s/or :url stringp :fn symbolp) :min-count 1)))

(describe "provider alist hygiene"
  (it "module defaults carry only string backends (no ivy/helm fn rot)"
    ;; Read the config's defvar without loading it (map!/use-package there).
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "modules/lookup/config.el" test-config-root))
      (goto-char (point-min))
      (search-forward "(defvar lookup-provider-url-alist")
      (goto-char (match-beginning 0))
      (let ((form (read (current-buffer))))
        (expect (eval (nth 2 form) t) :to-conform-to :lookup/provider-url-alist)
        (dolist (entry (eval (nth 2 form) t))
          (dolist (backend (cdr entry))
            (expect (stringp backend) :to-be-truthy)))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
