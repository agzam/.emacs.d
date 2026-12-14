;;; tests/embark/embark-tests.el --- embark/autoload/embark.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'org)
(require 'org-element)
(require 'ring)
(require 'test-check)

(load-module-file "modules/embark/autoload/embark.el")

;; embark isn't installed in the test env; the defvars below stand in for
;; its own (and the module config.el's embark-url-config).  They carry
;; values on purpose: a value-less defvar marks the symbol special only
;; file-locally, so functions from the module file would LET-bind these
;; lexically (embark-hide-which-key-indicator does) - invisible to the
;; specs.  Valued defvars mark them special globally, matching real embark.
(defvar embark-url-config nil)
(defvar embark-url-map nil)
(defvar embark-target-finders nil)
(defvar embark-keymap-alist nil)
(defvar embark-indicators nil)
(defvar embark-post-action-hooks nil)
(defvar embark-quit-after-action t)
(defvar avy-ring nil)

;; with-fake-feature lives in tests/helper.el (shared with web-browsing).

(defvar test-url-config
  '((nil :actions (("RET" . shared-open)
                   ("b o" . shared-browse)))
    (test-gh-repo
     :pattern "github\\.com/[^/]+/[^/]+/?$"
     :actions (("g c" . repo-clone)
               ("RET" . repo-open)))
    (test-video
     :pattern "youtu"
     :actions ()))
  "Miniature `embark-url-config' fixture with a shared (nil) entry.")

(defmacro with-url-type-fixture (&rest body)
  "Run BODY with sandboxed embark vars and `test-url-config' installed."
  `(let ((embark-url-config test-url-config)
         (embark-url-map (make-sparse-keymap))
         (embark-target-finders '(preexisting-finder))
         (embark-keymap-alist nil)
         (embark-url-patterns nil))
     ,@body))

(describe "embark-setup-url-types"
  (it "builds a keymap per type, merging shared and specific actions"
    (with-url-type-fixture
     (embark-setup-url-types)
     (let ((km (symbol-value 'test-gh-repo-map)))
       (expect (lookup-key km (kbd "g c")) :to-be 'repo-clone)
       (expect (lookup-key km (kbd "b o")) :to-be 'shared-browse)
       ;; the type-specific RET wins over the shared one
       (expect (lookup-key km (kbd "RET")) :to-be 'repo-open)
       (expect (keymap-parent km) :to-be embark-url-map))))

  (it "registers a pattern and a keymap-alist entry per typed entry"
    (with-url-type-fixture
     (embark-setup-url-types)
     (expect (length embark-url-patterns) :to-equal 2)
     (expect (car (assq 'test-video embark-url-patterns)) :to-be 'test-video)
     (expect (cdr (assq 'test-gh-repo embark-keymap-alist))
             :to-be 'test-gh-repo-map)
     (expect (cdr (assq 'test-video embark-keymap-alist))
             :to-be 'test-video-map)))

  (it "builds each keymap afresh on a rerun, dropping removed actions"
    (with-url-type-fixture
     (embark-setup-url-types)
     (let ((embark-url-config '((test-gh-repo :pattern "github" :actions ()))))
       (embark-setup-url-types))
     (expect (lookup-key (symbol-value 'test-gh-repo-map) (kbd "g")) :to-be nil)))

  (it "registers the universal finder exactly once across reruns"
    (with-url-type-fixture
     (embark-setup-url-types)
     (embark-setup-url-types)
     (expect (cl-count 'embark-target-url-at-point embark-target-finders)
             :to-equal 1)
     ;; foreign finders survive the rerun cleanup
     (expect (memq 'preexisting-finder embark-target-finders)
             :to-be-truthy)))

  (it "keeps the universal finder after specialized finders, before the file finder"
    ;; The greedy url catch-all (`thing-at-point' matches bug-reference / shr
    ;; buttons too) must lose to the specialized finders that prepend to the
    ;; front, yet beat embark's generic file finder - and stay put on rerun.
    (let ((embark-url-config test-url-config)
          (embark-url-map (make-sparse-keymap))
          (embark-keymap-alist nil)
          (embark-url-patterns nil)
          (embark-target-finders
           '(specialized-finder embark-target-file-at-point)))
      (embark-setup-url-types)
      (embark-setup-url-types)          ; rerun must not reshuffle the slot
      (let ((url-idx (cl-position 'embark-target-url-at-point embark-target-finders))
            (spec-idx (cl-position 'specialized-finder embark-target-finders))
            (file-idx (cl-position 'embark-target-file-at-point embark-target-finders)))
        (expect (cl-count 'embark-target-url-at-point embark-target-finders)
                :to-equal 1)
        (expect (< spec-idx url-idx) :to-be-truthy)
        (expect (< url-idx file-idx) :to-be-truthy)))))

(describe "embark-target-url-at-point"
  (it "classifies a url via the pattern table"
    (let ((embark-url-patterns '((test-gh-repo "github\\.com/[^/]+/[^/]+/?$"))))
      (with-temp-buffer
        (insert "see https://github.com/agzam/foo pls")
        (search-backward "github")
        (pcase-let ((`(,type ,url . ,bounds) (embark-target-url-at-point)))
          (expect type :to-be 'test-gh-repo)
          (expect url :to-equal "https://github.com/agzam/foo")
          (expect (buffer-substring-no-properties (car bounds) (cdr bounds))
                  :to-equal url)))))

  (it "supports predicate-function patterns"
    (let ((embark-url-patterns
           (list (list 'test-video (lambda (u) (string-match-p "youtu" u))))))
      (with-temp-buffer
        (insert "https://youtu.be/xyz")
        (goto-char (+ (point-min) 5))
        (expect (car (embark-target-url-at-point)) :to-be 'test-video))))

  (it "falls back to the generic url type"
    (let ((embark-url-patterns '((test-gh-repo "github\\.com/[^/]+/[^/]+/?$"))))
      (with-temp-buffer
        (insert "https://example.com/page")
        (goto-char (+ (point-min) 5))
        (pcase-let ((`(,type ,url . ,_) (embark-target-url-at-point)))
          (expect type :to-be 'url)
          (expect url :to-equal "https://example.com/page")))))

  (it "returns nil off-url"
    (let ((embark-url-patterns nil))
      (with-temp-buffer
        (insert "no links here")
        (goto-char (point-min))
        (expect (embark-target-url-at-point) :to-be nil)))))

(describe "embark-target-url-at-point in org buffers"
  ;; `bounds-of-thing-at-point' spans the whole [[..][..]] construct, so a
  ;; spec in fundamental-mode cannot see any of this.  hnreader-mode derives
  ;; from org-mode, which is where the HN links live.
  (let ((hn "https://news.ycombinator.com/item?id=49299605"))

    (cl-defmacro with-org-link ((link &optional (search "ycombinator")) &rest body)
      (declare (indent 1))
      `(with-temp-buffer
         (delay-mode-hooks (org-mode))
         (insert ,link "\n")
         (font-lock-ensure)
         (goto-char (point-min))
         (search-forward ,search)
         ,@body))

    (it "unwraps an elisp: link around the url"
      (let ((embark-url-patterns '((hackernews-link "news\\.ycombinator\\.com/"))))
        (with-org-link ((format "[[elisp:(hnreader-comment \"%s\")][Reload]]" hn))
          (pcase-let ((`(,type ,url . ,_) (embark-target-url-at-point)))
            (expect type :to-be 'hackernews-link)
            (expect url :to-equal hn)))))

    (it "unwraps an eww: link around the url"
      (let ((embark-url-patterns nil))
        (with-org-link ("[[eww:https://example.com/story][view story in eww]]" "example")
          (expect (nth 1 (embark-target-url-at-point))
                  :to-equal "https://example.com/story"))))

    (it "keeps a plain org link target intact"
      (let ((embark-url-patterns nil))
        (with-org-link ((format "[[%s][a story]]" hn))
          (expect (nth 1 (embark-target-url-at-point)) :to-equal hn))))

    (it "leaves a bare url in org prose alone"
      (let ((embark-url-patterns nil))
        (with-org-link ((concat "see " hn " for details"))
          (expect (nth 1 (embark-target-url-at-point)) :to-equal hn))))

    (it "reports bounds spanning the whole link, not the url"
      ;; embark highlights and replaces over these, so they stay on the markup
      (let ((embark-url-patterns nil)
            (link (format "[[elisp:(hnreader-comment \"%s\")][Reload]]" hn)))
        (with-org-link (link)
          (pcase-let ((`(,_ ,_ . ,bounds) (embark-target-url-at-point)))
            (expect (buffer-substring-no-properties (car bounds) (cdr bounds))
                    :to-equal link)))))))

(describe "embark-url-at-point"
  (it "keeps a url that embeds another url whole"
    (with-temp-buffer
      (insert "https://web.archive.org/web/2020/https://example.com/x")
      (goto-char (+ (point-min) 5))
      (expect (embark-url-at-point)
              :to-equal "https://web.archive.org/web/2020/https://example.com/x")))

  (it "keeps a url with an apostrophe or brackets whole"
    (dolist (url '("https://example.com/it's" "https://example.com/a[1]b"))
      (with-temp-buffer
        (insert "see " url " ok")
        (goto-char 8)
        (expect (embark-url-at-point) :to-equal url))))

  (it "returns the url without the buffer's text properties"
    (with-temp-buffer
      (insert (propertize "https://example.com/x" 'face 'link))
      (goto-char 5)
      (expect (text-properties-at 0 (embark-url-at-point)) :to-be nil)))

  (it "finds the url written among words from any point inside it"
    (tc/checking "url at point" (:num-tests 100 :max-size 10)
        [scheme (gen/elements '("http" "https"))
         host (gen/elements '("example.com" "news.ycombinator.com" "a.b.example.org"))
         path (gen/list (gen/elements '("x" "it's" "a[1]b" "(paren)" "p_2" "%20" "~u")))
         query (gen/elements '("" "?id=42" "?a=1&b=2"))
         step gen/nat]
      (let ((url (concat scheme "://" host "/" (string-join path "/") query)))
        (with-temp-buffer
          (insert "see " url " for details")
          (goto-char (+ 5 (mod step (length url))))
          (expect (embark-url-at-point) :to-equal url)
          (let ((embark-url-patterns '((hackernews-link "news\\.ycombinator\\.com/"))))
            (expect (embark-target-url-at-point)
                    :to-equal `(,(if (string-search "ycombinator" url) 'hackernews-link 'url)
                                ,url 5 . ,(+ 5 (length url)))))))))

  (it "passes through a scheme it cannot unwrap"
    (with-temp-buffer
      (insert "mailto:someone@example.com")
      (goto-char (+ (point-min) 10))
      (expect (embark-url-at-point) :to-equal "mailto:someone@example.com")))

  (it "returns nil off-url"
    (with-temp-buffer
      (insert "no links here")
      (goto-char (point-min))
      (expect (embark-url-at-point) :to-be nil))))

(describe "embark-target-org-block"
  (it "targets the enclosing block with its type"
    (with-temp-buffer
      (org-mode)
      (insert "before\n#+begin_src elisp\n(foo)\n#+end_src\nafter\n")
      (search-backward "(foo)")
      (pcase-let ((`(org-block ,type ,beg . ,end) (embark-target-org-block)))
        (expect type :to-equal "src")
        (goto-char beg)
        (expect (looking-at "#\\+begin_src") :to-be-truthy)
        (expect (buffer-substring-no-properties beg end)
                :to-match "#\\+end_src$"))))

  (it "returns nil when point is above the block"
    (with-temp-buffer
      (org-mode)
      (insert "before\n#+begin_quote\nwords\n#+end_quote\n")
      (goto-char (point-min))
      (expect (embark-target-org-block) :to-be nil)))

  (it "returns nil outside org-mode"
    (with-temp-buffer
      (insert "#+begin_src elisp\n(foo)\n#+end_src\n")
      (goto-char (+ (point-min) 20))
      (expect (embark-target-org-block) :to-be nil)))

  (it "targets the block from its first and its last character"
    (with-temp-buffer
      (org-mode)
      (insert "#+BEGIN_QUOTE\nwords\n#+END_QUOTE\nafter\n")
      (let ((target '(org-block "QUOTE" 1 . 32)))
        (goto-char (point-min))
        (expect (embark-target-org-block) :to-equal target)
        (goto-char 32)
        (expect (embark-target-org-block) :to-equal target)
        (goto-char 33)
        (expect (embark-target-org-block) :to-be nil))))

  (it "returns nil without a block, or past an end with no beginning"
    (with-temp-buffer
      (org-mode)
      (insert "plain\n")
      (expect (embark-target-org-block) :to-be nil)
      (insert "#+end_src\n")
      (goto-char (point-min))
      (expect (embark-target-org-block) :to-be nil)))

  (it "agrees with org-element on which block point is in"
    (tc/checking "org blocks" (:num-tests 100 :max-size 10)
        [chunks (gen/list (gen/elements
                           '("text\n" "#+begin_src elisp\n(foo)\n#+end_src\n"
                             "#+BEGIN_QUOTE\nwords\n#+END_QUOTE\n"
                             "#+begin_example\nx\n\n#+end_example\n")))
         step gen/nat]
      (with-temp-buffer
        (org-mode)
        (insert (apply #'concat chunks))
        (goto-char (1+ (mod step (1+ (buffer-size)))))
        (let* ((block (org-element-lineage (org-element-at-point)
                                           '(src-block quote-block example-block) t))
               (expected
                (when block
                  (let ((begin (org-element-property :begin block))
                        (end (save-excursion
                               (goto-char (org-element-property :end block))
                               (skip-chars-backward " \t\n")
                               (line-end-position))))
                    (when (<= begin (point) end)
                      `(org-block ,(save-excursion
                                     (goto-char begin)
                                     (downcase (nth 1 (split-string
                                                       (thing-at-point 'line t)
                                                       "[_\n ]"))))
                                  ,begin . ,end))))))
          (expect (when-let* ((found (embark-target-org-block)))
                    `(,(car found) ,(downcase (cadr found)) ,@(cddr found)))
                  :to-equal expected))))))

(describe "embark-org-block-convert"
  (cl-flet ((convert-fixture (text to)
              (with-temp-buffer
                (org-mode)
                (insert text)
                (goto-char (point-min))
                (search-forward "body")
                (pcase-let ((`(org-block ,type ,beg . ,end)
                             (embark-target-org-block)))
                  (cl-letf (((symbol-function 'embark--targets)
                             (lambda ()
                               `((:type org-block
                                  :target ,type
                                  :bounds ,(cons beg end))))))
                    (embark-org-block-convert to)))
                (buffer-string))))

    (it "converts src to example, dropping the src params"
      (expect (convert-fixture
               "#+begin_src elisp :results none\nbody\n#+end_src\n" "example")
              :to-equal "#+begin_example\nbody\n#+end_example\n"))

    (it "keeps header params when converting to src"
      (expect (convert-fixture
               "#+begin_example elisp\nbody\n#+end_example\n" "src")
              :to-equal "#+begin_src elisp\nbody\n#+end_src\n"))

    (it "converts to quote"
      (expect (convert-fixture
               "#+begin_example\nbody\n#+end_example\n" "quote")
              :to-equal "#+begin_quote\nbody\n#+end_quote\n"))

    (it "writes the new markers in lowercase, whatever case the old ones had"
      (expect (convert-fixture "#+BEGIN_EXAMPLE\nbody\n#+END_EXAMPLE\n" "src")
              :to-equal "#+begin_src\nbody\n#+end_src\n"))

    (it "keeps a backslash in the header params as written"
      (expect (convert-fixture "#+begin_example sh :var re=\"\\d\"\nbody\n#+end_example\n"
                               "src")
              :to-equal "#+begin_src sh :var re=\"\\d\"\nbody\n#+end_src\n")))

  (it "converts both markers with point at the end of the block"
    (with-temp-buffer
      (org-mode)
      (insert "#+begin_quote\nbody\n#+end_quote")
      (cl-letf (((symbol-function 'embark--targets)
                 (lambda () '((:type org-block :target "quote" :bounds (1 . 31))))))
        (embark-org-block-convert "example"))
      (expect (buffer-string) :to-equal "#+begin_example\nbody\n#+end_example"))))

(describe "embark-org-block-convert-to-* wrappers"
  (it "dispatch to their target types"
    (let (seen)
      (cl-letf (((symbol-function 'embark-org-block-convert)
                 (lambda (type) (push type seen))))
        (embark-org-block-convert-to-src)
        (embark-org-block-convert-to-example)
        (embark-org-block-convert-to-quote))
      (expect (nreverse seen) :to-equal '("src" "example" "quote")))))

(describe "browse-rfc-number-at-point"
  (it "opens the rfc-mode document buffer when rfc-mode is loaded"
    (let (doc-arg switched)
      (with-fake-feature 'rfc-mode
        (cl-letf (((symbol-function 'rfc-mode--document-buffer)
                   (lambda (n) (setq doc-arg n) 'fake-buffer))
                  ((symbol-function 'switch-to-buffer-other-window)
                   (lambda (b) (setq switched b))))
          (with-temp-buffer
            (insert "see RFC 1234 here")
            (search-backward "1234")
            (browse-rfc-number-at-point))))
      (expect doc-arg :to-equal 1234)
      (expect switched :to-be 'fake-buffer)))

  (it "searches online when rfc-mode is absent"
    (expect (featurep 'rfc-mode) :to-be nil)
    (let (searched)
      (cl-letf (((symbol-function 'search-rfc-number-online)
                 (lambda (&optional n) (setq searched n))))
        (with-temp-buffer
          (insert "rfc-822 style")
          (search-backward "822")
          (browse-rfc-number-at-point)))
      (expect searched :to-equal 822)))

  (it "falls back to rfc-mode-browse off-number when rfc-mode is loaded"
    (let (browsed)
      (with-fake-feature 'rfc-mode
        (cl-letf (((symbol-function 'rfc-mode-browse)
                   (lambda () (setq browsed t))))
          (with-temp-buffer
            (insert "nothing here")
            (goto-char (point-min))
            (browse-rfc-number-at-point))))
      (expect browsed :to-be t)))

  (it "searches online without a number off-number sans rfc-mode"
    (let ((searched 'untouched))
      (cl-letf (((symbol-function 'search-rfc-number-online)
                 (lambda (&optional n) (setq searched n))))
        (with-temp-buffer
          (insert "nothing here")
          (goto-char (point-min))
          (browse-rfc-number-at-point)))
      (expect searched :to-be nil))))

(describe "search-rfc-number-online"
  ;; the embark action runs from the reference it was invoked on, and "b o"
  ;; means the external browser everywhere
  (it "opens the number at point in the external browser"
    (let (browsed)
      (cl-letf (((symbol-function 'browse-url-externally)
                 (lambda (url &rest _) (setq browsed url))))
        (with-temp-buffer
          (insert "see rfc-822 now")
          (search-backward "822")
          (call-interactively #'search-rfc-number-online)))
      (expect browsed
              :to-equal
              (concat "https://www.rfc-editor.org/search/"
                      "rfc_search_detail.php?rfc=822"))))

  (it "searches without a number when there is none at point"
    (let (browsed)
      (cl-letf (((symbol-function 'browse-url-externally)
                 (lambda (url &rest _) (setq browsed url))))
        (with-temp-buffer
          (insert "nothing here")
          (goto-char (point-min))
          (call-interactively #'search-rfc-number-online)))
      (expect browsed
              :to-equal
              (concat "https://www.rfc-editor.org/search/"
                      "rfc_search_detail.php?rfc=")))))

(describe "embark-project-search"
  (it "hands the target to consult-ripgrep as the initial query"
    (let (args)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (&optional dir initial) (setq args (list dir initial)))))
        (embark-project-search "needle"))
      (expect args :to-equal '(nil "needle")))))

(describe "embark-hide-which-key-indicator"
  (it "strips the which-key indicator while prompting"
    (let ((embark-indicators (list #'embark-which-key-indicator 'other-indicator))
          seen)
      (cl-letf (((symbol-function 'which-key--hide-popup-ignore-command)
                 (lambda () (push 'hidden seen))))
        (embark-hide-which-key-indicator
         (lambda (&rest _) (push embark-indicators seen))))
      (expect seen :to-equal '((other-indicator) hidden)))))

(describe "embark-which-key-indicator"
  :var* ((map (let ((km (make-sparse-keymap))
                    (sub (make-sparse-keymap)))
                (define-key sub "x" 'sub-action)
                (define-key km "b" sub)
                (define-key km "c" 'plain-action)
                km)))

  (cl-flet ((show (keymap targets &optional prefix)
              (let (shown hidden)
                (cl-letf (((symbol-function 'which-key--show-keymap)
                           (lambda (&rest args) (setq shown args)))
                          ((symbol-function 'which-key--hide-popup-ignore-command)
                           (lambda () (setq hidden t)))
                          ((symbol-function 'embark--truncate-target)
                           (lambda (target) (concat "<" target ">")))
                          ((symbol-function 'key-binding)
                           (lambda (key &rest _) (list 'global key))))
                  (funcall (embark-which-key-indicator) keymap targets prefix))
                (list shown hidden))))

    (it "hides the popup when embark passes no keymap"
      (expect (show nil nil) :to-equal '(nil t)))

    (it "titles the popup with the first target, an ellipsis for more"
      (expect (car (car (show map '((:type url :target "u") (:type file :target "f")))))
              :to-equal "Act on url '<u>'…")
      (expect (car (car (show map '((:type url :target "u")))))
              :to-equal "Act on url '<u>'"))

    (it "titles become as Become"
      (expect (car (car (show map '((:type embark-become :target "x")))))
              :to-equal "Become"))

    (it "shows the keymap, the prefix's submap, or the prefix's global command"
      (pcase-let ((`(,_ ,km ,a ,b ,c ,_) (car (show map '((:type url :target "u"))))))
        (expect km :to-be map)
        (expect (list a b c) :to-equal '(nil nil t)))
      (expect (nth 1 (car (show map '((:type url :target "u")) "b")))
              :to-be (lookup-key map "b"))
      (expect (nth 1 (car (show map '((:type url :target "u")) "c")))
              :to-equal '(global "c")))

    (it "leaves the -argument commands out of the popup"
      (let ((keep (nth 5 (car (show map '((:type url :target "u")))))))
        (expect (funcall keep '("u" . "universal-argument")) :to-be nil)
        (expect (funcall keep '("a" . "argument-free")) :to-be t)))))

(describe "embark-cycle-backward"
  (it "refuses a direct call"
    (expect (embark-cycle-backward) :to-throw 'user-error)))

(describe "avy-action-embark"
  (it "acts at the avy target, then returns to the window avy started in"
    (with-temp-buffer
      (insert "some text here")
      (let ((avy-ring (make-ring 2))
            acted-at selected)
        (ring-insert avy-ring (cons 9 'older-window))
        (ring-insert avy-ring (cons 3 'origin-window))
        (cl-letf (((symbol-function 'embark-act) (lambda () (setq acted-at (point))))
                  ((symbol-function 'select-window) (lambda (w) (setq selected w))))
          (goto-char 1)
          (expect (avy-action-embark 6) :to-be t)
          (expect acted-at :to-equal 6)
          (expect (point) :to-equal 1)
          (expect selected :to-be 'origin-window))))))

(describe "edebug-instrument-symbol"
  (it "instruments the function the name reads as"
    (let (instrumented)
      (cl-letf (((symbol-function 'edebug-instrument-function)
                 (lambda (fn) (setq instrumented fn))))
        (edebug-instrument-symbol "car")
        (expect instrumented :to-be 'car)))))

(describe "embark-collect-outline-cycle"
  (it "cycles the heading, the buffer with an argument, then goes to bol"
    (let (calls)
      (cl-letf (((symbol-function 'outline-cycle) (lambda (&rest _) (push 'heading calls)))
                ((symbol-function 'outline-cycle-buffer)
                 (lambda (&rest _) (push 'buffer calls)))
                ((symbol-function 'evil-beginning-of-line)
                 (lambda (&rest _) (push 'bol calls))))
        (embark-collect-outline-cycle)
        (embark-collect-outline-cycle '(4))
        (expect (nreverse calls) :to-equal '(heading bol buffer bol))))))

(describe "embark-cycle-backward-a"
  ;; `embark-act' only rotates its target list when the prompter answers
  ;; `embark-cycle', and rotates by `prefix-arg' - a negative one walks the
  ;; targets back.
  (it "answers embark-cycle with a prefix argument of -1"
    (let ((prefix-arg nil)
          (embark--cycle-backward-prefix nil))
      (expect (embark-cycle-backward-a (lambda (&rest _) 'embark-cycle-backward))
              :to-be 'embark-cycle)
      (expect prefix-arg :to-be -1)))

  (it "passes every other answer through untouched"
    (let ((prefix-arg nil)
          (embark--cycle-backward-prefix nil))
      (expect (embark-cycle-backward-a (lambda (&rest _) 'embark-insert))
              :to-be 'embark-insert)
      (expect prefix-arg :to-be nil)))

  ;; embark consumes nothing after rotating, so the leftover would reach the
  ;; next action as its prefix argument
  (it "clears its own leftover argument at the next prompt"
    (let ((prefix-arg nil)
          (embark--cycle-backward-prefix nil))
      (embark-cycle-backward-a (lambda (&rest _) 'embark-cycle-backward))
      (expect (embark-cycle-backward-a (lambda (&rest _) 'embark-insert))
              :to-be 'embark-insert)
      (expect prefix-arg :to-be nil)
      (expect embark--cycle-backward-prefix :to-be nil)
      ;; the argument a user gives next is theirs
      (setq prefix-arg 3)
      (embark-cycle-backward-a (lambda (&rest _) 'embark-insert))
      (expect prefix-arg :to-be 3)))

  (it "leaves an argument it did not set alone"
    (let ((prefix-arg 3)
          (embark--cycle-backward-prefix nil))
      (embark-cycle-backward-a (lambda (&rest _) 'embark-cycle))
      (expect prefix-arg :to-be 3))))

(defun embark-tests--command-name (def)
  "Name DEF the way `embark--command-name' does for the shapes keymaps hold."
  (cond ((stringp (car-safe def)) (car def))
        ((eq (car-safe def) 'menu-item) (cadr def))
        ((symbolp def) (symbol-name def))
        (t "<unnamed>")))

(defun embark-tests--advised-name (def)
  "Name `embark-command-names-a' gives DEF over the stand-in naming."
  (cl-letf (((symbol-function 'embark--command-name) #'embark-tests--command-name))
    (embark-command-names-a #'embark--command-name def)))

(defconst embark-tests--command-gen
  (gen/fmap (lambda (s) (intern (concat "cmd-" s))) gen/string-alphanumeric)
  "Command symbols, never nil.")

(describe "embark-command-names-a"
  (it "names a command wrapped in a which-key description by the command"
    (tc/checking "described command" 100
        [desc gen/string-alphanumeric
         cmd embark-tests--command-gen
         menu-item gen/boolean]
      (expect (embark-tests--advised-name
               (if menu-item (list 'menu-item desc cmd) (cons desc cmd)))
              :to-equal (symbol-name cmd))))

  ;; a cmd! lambda has no name to show
  (it "keeps the description of a command that has no name"
    (tc/checking "described lambda" 100
        [desc gen/string-alphanumeric
         menu-item gen/boolean]
      (let ((cmd (lambda () (interactive))))
        (expect (embark-tests--advised-name
                 (if menu-item (list 'menu-item desc cmd) (cons desc cmd)))
                :to-equal desc))))

  (it "names a binding without a description the way embark does"
    (tc/checking "bare binding" 100
        [def (gen/one-of [embark-tests--command-gen
                          (gen/return (lambda () (interactive)))
                          gen/string-alphanumeric])]
      (expect (embark-tests--advised-name def)
              :to-equal (embark-tests--command-name def))))

  (it "hands FN its arguments and returns its value"
    (expect (embark-command-names-a #'list 1 2) :to-equal '(1 2)))

  ;; the prompter it wraps exits with a quit on C-g
  (it "restores embark's naming after FN returns or quits"
    (cl-letf (((symbol-function 'embark--command-name) #'embark-tests--command-name))
      (embark-command-names-a #'ignore)
      (expect (symbol-function 'embark--command-name)
              :to-be 'embark-tests--command-name)
      (condition-case nil
          (embark-command-names-a (lambda () (signal 'quit nil)))
        (quit nil))
      (expect (symbol-function 'embark--command-name)
              :to-be 'embark-tests--command-name))))

;; with-fake-feature keeps embark-preview's (require 'embark) inert; every
;; internal it touches is stubbed per spec
(describe "embark-preview"
  (it "routes github topic urls through forge"
    (let (acted visited)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'embark--targets)
                   (lambda () '((:type url :target "https://github.com/agzam/foo/pull/12"))))
                  ((symbol-function 'embark--act)
                   (lambda (fn target &optional quit) (setq acted (list fn target quit))))
                  ((symbol-function 'forge-visit-topic-via-url)
                   (lambda (u &rest _) (setq visited u))))
          (embark-preview)
          (expect acted :to-be-truthy)
          (funcall (nth 0 acted) (plist-get (nth 1 acted) :target))))
      (expect visited :to-equal "https://github.com/agzam/foo/pull/12")
      (expect (nth 2 acted) :to-be nil)))

  (it "previews non-github urls in eww"
    (let (acted browsed)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'embark--targets)
                   (lambda () '((:type url :target "https://example.com"))))
                  ((symbol-function 'embark--act)
                   (lambda (fn target &optional quit) (setq acted (list fn target quit))))
                  ((symbol-function 'eww-browse-url)
                   (lambda (u &rest _) (setq browsed u))))
          (embark-preview)
          (funcall (nth 0 acted) (plist-get (nth 1 acted) :target))))
      (expect browsed :to-equal "https://example.com")
      (expect (nth 2 acted) :to-be nil)))

  (it "no-ops on a target without a candidate string"
    (let (acted)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'embark--targets) (lambda () '((:type url))))
                  ((symbol-function 'embark--act) (lambda (&rest _) (setq acted t)))
                  ((symbol-function 'embark-dwim) (lambda () (setq acted t))))
          (embark-preview)))
      (expect acted :to-be nil)))

  (it "keeps the minibuffer open around embark-dwim"
    (let (quit)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'embark--targets)
                   (lambda () '((:type buffer :target "some-buf"))))
                  ((symbol-function 'embark-dwim)
                   (lambda () (setq quit (list embark-quit-after-action)))))
          (embark-preview)))
      (expect quit :to-equal '(nil))))

  (it "falls back to embark-dwim for non-url targets"
    (let (dwim)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'embark--targets)
                   (lambda () '((:type buffer :target "some-buf"))))
                  ((symbol-function 'embark--act)
                   (lambda (&rest _) (error "should not act directly")))
                  ((symbol-function 'embark-dwim)
                   (lambda () (setq dwim t))))
          (embark-preview)))
      (expect dwim :to-be t)))

  (it "no-ops without targets"
    (let (acted)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'embark--targets) #'ignore)
                  ((symbol-function 'embark--act)
                   (lambda (&rest _) (setq acted t))))
          (embark-preview)))
      (expect acted :to-be nil)))

  ;; consult previews these itself.  Dwim-ing one runs its default action,
  ;; and for a HN result that is a full page fetch - preview them by moving
  ;; through candidates and Hacker News gets concurrent requests, which it
  ;; answers with HTTP 429 for minutes afterwards.
  (dolist (type '(consult-hn-result github-topics-pr slacko-message mail-thread))
    (it (format "does not act or dwim on a %s target" type)
      (let (acted dwim)
        (with-fake-feature 'embark
          (cl-letf (((symbol-function 'embark--targets)
                     (lambda () `((:type ,type :target "some candidate"))))
                    ((symbol-function 'embark--act)
                     (lambda (&rest _) (setq acted t)))
                    ((symbol-function 'embark-dwim)
                     (lambda () (setq dwim t))))
            (embark-preview)))
        (expect acted :to-be nil)
        (expect dwim :to-be nil)))))

;; `embark-url-config's default lives in modules/embark/config.el, which
;; can't load in batch (real embark keymaps at map! time) - read it as
;; data instead, the chat-tests pattern.
(defvar embark-tests--config-forms
  (with-temp-buffer
    (insert-file-contents (expand-file-name "modules/embark/config.el"
                                            test-config-root))
    (goto-char (point-min))
    (let (forms form)
      (while (setq form (ignore-errors (read (current-buffer))))
        (push form forms))
      (nreverse forms)))
  "Every top-level form of the embark module config.")

(defun embark-tests--find-subform (pred form)
  "Depth-first search FORM for a subform satisfying PRED."
  (cond
   ((funcall pred form) form)
   ((proper-list-p form)
    (cl-some (lambda (f) (embark-tests--find-subform pred f)) form))))

(describe "embark-url-config default value"
  :var* ((value
          (cadr  ; strip the quote
           (nth 2 (embark-tests--find-subform
                   (lambda (f)
                     (and (eq (car-safe f) 'defcustom)
                          (eq (cadr f) 'embark-url-config)))
                   (cons 'progn embark-tests--config-forms)))))
         (yt-actions (plist-get (cdr (assq 'yt-video value)) :actions)))

  (it "routes yt-video urls through media-open (backend dispatch)"
    (expect (cdr (assoc "b b" yt-actions)) :to-be 'media-open)
    (expect (cdr (assoc "RET" yt-actions)) :to-be 'media-open)
    (expect (cdr (assoc "b t" yt-actions))
            :to-be 'transcripto-embark-transcribe))

  (it "binds mpv-open directly nowhere (media-open owns the dispatch)"
    (expect (cl-some (lambda (entry)
                       (cl-some (lambda (a) (eq (cdr a) 'mpv-open))
                                (plist-get (cdr entry) :actions)))
                     value)
            :to-be nil))

  (it "keys every browse action under b, with b b mirroring the default action"
    (dolist (entry value)
      (let ((actions (plist-get (cdr entry) :actions)))
        (dolist (action actions)
          (when (string-prefix-p "b" (car action))
            (expect (car action) :to-match "\\`b [a-z]\\'")))
        (when-let* ((emacs-side (cdr (assoc "b b" actions))))
          (expect emacs-side :to-be (cdr (assoc "RET" actions)))))))

  (it "opens a Slack message of any workspace as a slacko thread"
    (with-url-type-fixture
     (let ((embark-url-config value))
       (embark-setup-url-types)
       (dolist (url '("https://example.slack.com/archives/C0123456789/p1700000000000100"
                      "https://other.slack.com/archives/C0123456789/p1700000000000100"))
         (with-temp-buffer
           (insert url)
           (goto-char (point-min))
           (expect (car (embark-target-url-at-point)) :to-be 'slack-message)))
       (expect (lookup-key (symbol-value 'slack-message-map) (kbd "b b"))
               :to-be 'slacko-thread-capture)))))

(describe "browse actions in the module keymaps"
  :var* ((map-form (embark-tests--find-subform
                    (lambda (f)
                      (and (eq (car-safe f) 'map!)
                           (memq 'embark-url-map (flatten-tree f))))
                    (cons 'progn embark-tests--config-forms))))

  (it "keeps b b, b o, b e and b h on the url map every url type inherits"
    (let ((layout (map-form-prefix-keys map-form 'embark-url-map "b")))
      (expect (car layout) :to-be nil)
      (expect (cdr layout) :to-have-same-items-as '("b" "o" "e" "h"))))

  (it "searches HN for the url's threads on b h"
    (expect (cdr (assoc "h" (map-form-prefix-pairs map-form 'embark-url-map "b")))
            :to-equal '(function hn-discussion)))

  (dolist (map '(embark-markdown-link-map
                 embark-bug-reference-link-map
                 embark-rfc-number-map
                 embark-region-map))
    (it (format "opens %s in Emacs on b b and in the browser on b o" map)
      (let ((layout (map-form-prefix-keys map-form map "b")))
        (expect (car layout) :to-be nil)
        (expect (cdr layout) :to-contain "b")
        (expect (cdr layout) :to-contain "o"))))

  ;; org url links compose this map with `embark-url-map', so a bare "b"
  ;; here would shadow that map's whole browse prefix
  (it "leaves the org link map's b a prefix, carrying b b alone"
    (let ((layout (map-form-prefix-keys map-form 'embark-org-link-map "b")))
      (expect (car layout) :to-be nil)
      (expect (cdr layout) :to-equal '("b")))))

(describe "backward cycling on the general map"
  :var* ((pairs (mapcan #'map-form-key-pairs
                        (map-form-groups (cons 'progn embark-tests--config-forms)
                                         'embark-general-map)))
         (bound (lambda (key) (cadr (cdr (assoc key pairs))))))

  ;; every action map inherits this one, so DEL walks targets back whatever
  ;; the target type is
  (it "takes DEL for the backward step"
    (expect (funcall bound "DEL") :to-be 'embark-cycle-backward))

  (it "keeps embark's own DEL action reachable on another key"
    (expect (funcall bound "C-d") :to-be 'delete-region)))

(describe "embark--ephemeral-cleanup"
  (it "unhooks itself and schedules a single minibuffer exit"
    (let ((embark-post-action-hooks
           (list (list t 'embark--ephemeral-cleanup) '(t other-fn)))
          timers)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (&rest args) (push args timers))))
        (embark--ephemeral-cleanup))
      (expect embark-post-action-hooks :to-equal '((t other-fn)))
      (expect (length timers) :to-equal 1)))

  ;; the inner timer reselects the window the action picked, after the exit
  (it "exits the minibuffer, then reselects the window the action left selected"
    (let ((embark-post-action-hooks nil)
          timers exited selected)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (&rest args) (setq timers (append timers (list args)))))
                ((symbol-function 'exit-minibuffer) (lambda () (setq exited t)))
                ((symbol-function 'selected-window) (lambda () 'action-window))
                ((symbol-function 'select-window) (lambda (w) (setq selected w))))
        (embark--ephemeral-cleanup)
        (pcase-let ((`(,secs ,repeat ,fn) (car timers)))
          (expect (list secs repeat) :to-equal '(0.1 nil))
          (funcall fn))
        (expect exited :to-be t)
        (pcase-let ((`(,secs ,repeat ,fn ,window) (cadr timers)))
          (expect (list secs repeat window) :to-equal '(0.1 nil action-window))
          (funcall fn window))
        (expect selected :to-be 'action-window)))))

(describe "embark-ephemeral-act"
  (it "reads TEXT with embark-act scheduled, quitting kept off, cleanup hooked"
    (let ((embark-post-action-hooks nil)
          (embark-quit-after-action t)
          (minibuffer-exit-hook '(some-hook))
          (read-minibuffer-restore-windows t)
          timer seen)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'run-with-timer)
                   (lambda (&rest args) (setq timer args)))
                  ((symbol-function 'embark--raw-action-keymap)
                   (lambda (_) (let ((km (make-sparse-keymap)))
                                 (define-key km "\r" 'ret-action)
                                 km)))
                  ((symbol-function 'read-string)
                   (lambda (&rest args)
                     (setq seen (list args embark-quit-after-action
                                      minibuffer-exit-hook read-minibuffer-restore-windows
                                      embark-post-action-hooks
                                      (embark--default-action 'some-type)))
                     "done")))
          (expect (embark-ephemeral-act "the text") :to-equal "done")))
      (expect timer :to-equal '(0.1 nil embark-act))
      (expect seen :to-equal '(("Act on: " "the text") nil nil nil
                               ((t embark--ephemeral-cleanup)) ret-action))))

  (it "loads embark first, whose options it binds"
    (let ((embark-post-action-hooks nil) required)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &rest args)
                    (if (eq feature 'embark)
                        (push feature required)
                      (apply real-require feature args))))
                 ((symbol-function 'run-with-timer) #'ignore)
                 ((symbol-function 'read-string) (lambda (&rest _) "typed")))
        (embark-ephemeral-act "x"))
      (expect required :to-equal '(embark))))

  (it "runs as a command, reading the text from an empty minibuffer"
    (let ((embark-post-action-hooks nil) seen)
      (with-fake-feature 'embark
        (cl-letf (((symbol-function 'run-with-timer) #'ignore)
                  ((symbol-function 'read-string)
                   (lambda (&rest args) (setq seen args) "typed")))
          (expect (call-interactively #'embark-ephemeral-act) :to-equal "typed")))
      (expect seen :to-equal '("Act on: " nil)))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
