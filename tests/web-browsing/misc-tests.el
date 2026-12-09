;;; tests/web-browsing/misc-tests.el --- web-browsing/autoload/misc.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'browse-url)
(require 'test-check)

(load-module-file "modules/web-browsing/autoload/misc.el")

;; valued defvars: mark the embark vars special globally so the suite's
;; let-binds are dynamic for the module fn (the embark-tests lesson)
(defvar embark-url-patterns nil)
(defvar embark-url-config nil)

(describe "process-external-url"
  :var (calls)

  (before-each (setq calls nil))

  (it "dispatches to the matching url-type's RET action"
    (with-fake-feature 'embark
      (let ((embark-url-patterns '((yt-video "youtube\\.com/watch")))
            (embark-url-config
             `((nil :actions (("RET" . ,(lambda (url) (push (list 'shared url) calls)))))
               (yt-video :pattern "youtube\\.com/watch"
                         :actions (("RET" . ,(lambda (url) (push (list 'mpv url) calls))))))))
        (process-external-url "https://www.youtube.com/watch?v=abc")))
    (expect calls :to-equal '((mpv "https://www.youtube.com/watch?v=abc"))))

  (it "supports function patterns"
    (with-fake-feature 'embark
      (let ((embark-url-patterns
             `((gh-pr ,(lambda (url) (string-match-p "/pull/[0-9]+" url)))))
            (embark-url-config
             `((nil :actions (("RET" . ignore)))
               (gh-pr :actions (("RET" . ,(lambda (url) (push (list 'forge url) calls))))))))
        (process-external-url "https://github.com/org/repo/pull/1")))
    (expect calls :to-equal '((forge "https://github.com/org/repo/pull/1"))))

  (it "falls back to the shared RET when the matched type has none"
    ;; github-commit/compare rows declare empty :actions on purpose
    (with-fake-feature 'embark
      (let ((embark-url-patterns '((gh-commit "github\\.com/.+/commit/")))
            (embark-url-config
             `((nil :actions (("RET" . ,(lambda (url) (push (list 'eww url) calls)))))
               (gh-commit :actions ()))))
        (process-external-url "https://github.com/org/repo/commit/abc123")))
    (expect calls :to-equal '((eww "https://github.com/org/repo/commit/abc123"))))

  (it "falls back to the shared RET when no pattern matches"
    (with-fake-feature 'embark
      (let ((embark-url-patterns '((yt-video "youtube\\.com/watch")))
            (embark-url-config
             `((nil :actions (("RET" . ,(lambda (url) (push (list 'eww url) calls))))))))
        (process-external-url "https://example.com/article")))
    (expect calls :to-equal '((eww "https://example.com/article"))))

  (it "loads embark, which builds the url patterns"
    (let (required)
      (with-fake-feature 'embark
        (cl-letf* ((fake-require (symbol-function 'require))
                   ((symbol-function 'require)
                    (lambda (f &rest args) (push f required) (apply fake-require f args))))
          (let ((embark-url-patterns nil)
                (embark-url-config '((nil :actions (("RET" . ignore))))))
            (process-external-url "https://example.com/"))))
      (expect required :to-contain 'embark)))

  (it "runs the RET of the first row that matches, else the shared RET"
    (tc/checking "url table" (:num-tests 100 :max-size 20)
        [has-ret (gen/vector gen/boolean 1 5)
         picks (gen/list (gen/choose 0 6))]
      (let* ((rows (number-sequence 0 (1- (length has-ret))))
             (url (apply #'concat "https://x.example/"
                         (mapcar (lambda (i) (format "tok%d/" i)) picks)))
             (hit (seq-find (lambda (i) (memq i picks)) rows))
             (seen nil)
             (record (lambda (tag) (lambda (u) (setq seen (list tag u))))))
        (with-fake-feature 'embark
          (let ((embark-url-patterns
                 (mapcar (lambda (i) (list i (format "/tok%d/" i))) rows))
                (embark-url-config
                 (cons `(nil :actions (("RET" . ,(funcall record 'shared))))
                       (mapcar (lambda (i)
                                 `(,i :actions ,(when (aref has-ret i)
                                                  `(("RET" . ,(funcall record i))))))
                               rows))))
            (process-external-url url)))
        (expect seen :to-equal
                (list (if (and hit (aref has-ret hit)) hit 'shared) url)))))

  (it "routes bug-reference-style strings to the forge action"
    ;; pin the regexp: the lab installs an org/repo#N one at runtime
    (with-fake-feature 'embark
      (let ((bug-reference-bug-regexp
             "\\(\\b[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+#\\([0-9]+\\)\\)"))
        (cl-letf (((symbol-function 'bug-reference-visit-topic)
                   (lambda (ref) (push (list 'forge ref) calls))))
          (process-external-url "agzam/foo#12"))))
    (expect calls :to-equal '((forge "agzam/foo#12")))))

(describe "browse-url-externally"
  (it "forces the default external browser regardless of handler setup"
    (let (seen-fn)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (&rest _) (setq seen-fn browse-url-browser-function))))
        (let ((browse-url-browser-function #'eww))
          (browse-url-externally "https://example.com")))
      (expect seen-fn :to-equal 'browse-url-default-browser)))

  (it "outranks a handler that claims the url"
    ;; real `browse-url': it picks a handler over
    ;; `browse-url-browser-function', and forge registers one for the
    ;; topic urls of repos it tracks
    (let (seen)
      (cl-letf (((symbol-function 'browse-url-default-browser)
                 (lambda (url &rest _) (push (cons 'external url) seen))))
        (let ((browse-url-handlers nil)
              (browse-url-default-handlers
               `(("\\`https?://github\\.com/[^/?#]+/[^/?#]+/pull/[0-9]+"
                  . ,(lambda (url &rest _) (push (cons 'handler url) seen))))))
          (browse-url-externally "https://github.com/org/repo/pull/436")))
      (expect seen :to-equal
              '((external . "https://github.com/org/repo/pull/436"))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
