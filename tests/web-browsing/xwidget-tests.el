;;; tests/web-browsing/xwidget-tests.el --- web-browsing/autoload/xwidget.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'xwidget)

;; C-level in xwidget builds; batch Emacs here has no xwidgets
(defvar xwidget-list nil)

(load-module-file "modules/web-browsing/autoload/xwidget.el")

(defmacro xwidget-tests-with-xwidgets (xwidgets &rest body)
  "Run BODY with XWIDGETS, plists of :uri and :buffer, as the live xwidgets."
  (declare (indent 1))
  `(let ((xwidget-list ,xwidgets))
     (cl-letf (((symbol-function 'xwidget-webkit-uri) (lambda (x) (plist-get x :uri)))
               ((symbol-function 'xwidget-buffer) (lambda (x) (plist-get x :buffer))))
       ,@body)))

(defconst xwidget-tests-url-gen
  (gen/let [scheme (gen/elements '("http://" "https://"))
            host (gen/not-empty gen/string-alphanumeric)
            path (gen/list (gen/not-empty gen/string-alphanumeric))]
    (list scheme (concat host ".example") path))
  "Parts of a url: scheme, host and path segments.")

(describe "xwidget-webkit-get-url-buffer"
  (it "finds the session webkit shows with a trailing slash"
    (xwidget-tests-with-xwidgets '((:uri "https://example.com/" :buffer b1))
      (expect (xwidget-webkit-get-url-buffer "https://example.com") :to-be 'b1)
      (expect (xwidget-webkit-get-url-buffer "http://example.com") :to-be 'b1)))

  (it "finds the session of a url typed without a scheme"
    (xwidget-tests-with-xwidgets '((:uri "https://example.com/" :buffer b1))
      (expect (xwidget-webkit-get-url-buffer "example.com") :to-be 'b1)))

  (it "finds the session showing a url with a path"
    (xwidget-tests-with-xwidgets '((:uri "https://a.b/c" :buffer b1))
      (expect (xwidget-webkit-get-url-buffer "https://a.b/c") :to-be 'b1)))

  (it "returns nil when no session shows the url"
    (xwidget-tests-with-xwidgets '((:uri nil :buffer b0)
                                   (:uri "https://other.com/" :buffer b1))
      (expect (xwidget-webkit-get-url-buffer "https://example.com") :to-be nil)))

  (it "finds the session of any url, whatever the scheme and trailing slash"
    (tc/checking "same page" (:num-tests 100 :max-size 10)
        [[scheme host path] xwidget-tests-url-gen
         other-scheme (gen/elements '("http://" "https://"))
         slash gen/boolean]
      (let ((url (concat scheme host (mapconcat (lambda (p) (concat "/" p)) path))))
        (xwidget-tests-with-xwidgets
            (list (list :uri (concat "https://not-" host "/") :buffer 'other)
                  (list :uri (concat (string-replace scheme other-scheme url)
                                     (if slash "/" ""))
                        :buffer 'mine))
          (expect (xwidget-webkit-get-url-buffer url) :to-be 'mine))))))

(describe "xwidget-webkit-url-get-create"
  (it "returns the session that already shows the url"
    (let (browsed)
      (cl-letf (((symbol-function 'xwidget-webkit-get-url-buffer) (lambda (_) 'existing))
                ((symbol-function 'xwidget-webkit-browse-url)
                 (lambda (&rest args) (setq browsed args))))
        (expect (xwidget-webkit-url-get-create "https://a.b") :to-be 'existing)
        (expect browsed :to-be nil))))

  (dolist (case '((nil "*xwidget https://a.b*") ("my name" "my name")))
    (it (format "opens a new session and renames its buffer to %s" (cadr case))
      (let ((buf (generate-new-buffer " *xwidget-spec*"))
            browsed timer)
        (unwind-protect
            (cl-letf (((symbol-function 'xwidget-webkit-get-url-buffer) #'ignore)
                      ((symbol-function 'xwidget-webkit-browse-url)
                       (lambda (&rest args)
                         (setq browsed args xwidget-webkit-last-session-buffer buf)))
                      ((symbol-function 'run-with-timer)
                       (lambda (&rest args) (setq timer args))))
              (let ((xwidget-webkit-last-session-buffer nil))
                (expect (xwidget-webkit-url-get-create "https://a.b" (car case)) :to-be buf))
              (expect browsed :to-equal '("https://a.b" :new-session))
              (expect (seq-take timer 2) :to-equal '(1 nil))
              (apply (nth 2 timer) (nthcdr 3 timer))
              (expect (buffer-name buf) :to-equal (cadr case)))
          (kill-buffer buf))))))

(describe "xwidget-webkit-url-get-create loading"
  (it "loads xwidget first"
    (let (required)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (f &rest args) (push f required) (apply real-require f args)))
                 ((symbol-function 'xwidget-webkit-get-url-buffer) (lambda (_) 'existing)))
        (xwidget-webkit-url-get-create "https://a.b"))
      (expect required :to-contain 'xwidget))))

(describe "kill-all-xwidget-buffers"
  (it "quits the windows showing xwidget buffers"
    (let ((shown (generate-new-buffer " *xwidget-shown*"))
          (hidden (generate-new-buffer " *xwidget-hidden*"))
          quit)
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) shown)
            (cl-letf (((symbol-function 'quit-window)
                       (lambda (&rest args) (setq quit (cons args quit)))))
              (xwidget-tests-with-xwidgets (list (list :buffer shown) (list :buffer hidden))
                (kill-all-xwidget-buffers)))
            (expect quit :to-equal (list (list :kill (selected-window)))))
        (dolist (b (list shown hidden))
          (when (buffer-live-p b) (kill-buffer b))))))

  (it "kills every xwidget buffer, the displayed ones included"
    (let ((shown (generate-new-buffer " *xwidget-shown*"))
          (hidden (generate-new-buffer " *xwidget-hidden*")))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) shown)
            (let ((kill-buffer-query-functions (list #'ignore)))
              (xwidget-tests-with-xwidgets (list (list :buffer shown) (list :buffer hidden))
                (kill-all-xwidget-buffers)))
            (expect (buffer-live-p shown) :to-be nil)
            (expect (buffer-live-p hidden) :to-be nil))
        (dolist (b (list shown hidden))
          (when (buffer-live-p b) (kill-buffer b)))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
