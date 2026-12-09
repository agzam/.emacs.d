;;; tests/completion/dash-docs-tests.el --- completion/autoload/dash-docs.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; dash-docs, eww and cider are not installed here: these stand in for the
;; entry points the file reaches for.  No docset is ever downloaded.
(defvar dash-docs-docsets-url "https://feeds.example.invalid")
(defvar-local eww-data nil)
(unless (fboundp 'dash-docs-with-emacs-bug-workaround)
  (defmacro dash-docs-with-emacs-bug-workaround (&rest body)
    `(progn ,@body)))

(load-module-file "modules/completion/autoload/dash-docs.el")

(defmacro dash-docs-tests--with-dir (&rest body)
  "Run BODY with the docsets path at a fresh temp dir bound to DIR."
  (declare (indent 0))
  `(let ((dir (file-name-as-directory (file-truename (make-temp-file "dash-docs" t)))))
     (unwind-protect
         (cl-letf (((symbol-function 'dash-docs-docsets-path) (lambda () dir)))
           ,@body)
       (delete-directory dir t))))

(s/def :dash/registry (s/map-of stringp (s/nilable stringp)))
(s/def :dash/versioned-docsets
  (s/coll-of (s/cat :name stringp :slug symbolp :archive stringp :version (s/nilable stringp))))

(describe "browse-dash-doc"
  :var (timer)
  (before-each
    (setq timer nil)
    (spy-on 'eww-open-in-other-window)
    (spy-on 'pop-to-buffer)
    (spy-on 'clojure-mode)
    (spy-on 'run-with-timer :and-call-fake (lambda (&rest args) (setq timer args))))

  (cl-flet ((page (url)
              (let ((buf (generate-new-buffer " *dash-eww*")))
                (with-current-buffer buf
                  (setq major-mode 'eww-mode
                        eww-data (list :url url)))
                buf)))
    (it "opens the url in eww, then shows its buffer"
      (let ((other (page "https://elsewhere.test/"))
            (buf (page "https://docs.test/a.html")))
        (unwind-protect
            (progn
              (browse-dash-doc "https://docs.test/a.html")
              (expect 'eww-open-in-other-window :to-have-been-called-with "https://docs.test/a.html")
              (expect (seq-take timer 2) :to-equal '(0.2 nil))
              (apply (nth 2 timer) (nthcdr 3 timer))
              (expect 'pop-to-buffer :to-have-been-called-with buf)
              (expect 'clojure-mode :not :to-have-been-called))
          (kill-buffer other)
          (kill-buffer buf))))

    (it "fontifies a ClojureDocs page as Clojure"
      (let ((buf (page "https://ClojureDocs.test/x")))
        (unwind-protect
            (progn
              (browse-dash-doc "https://ClojureDocs.test/x")
              (apply (nth 2 timer) (nthcdr 3 timer))
              (expect 'clojure-mode :to-have-been-called)
              (expect (spy-context-current-buffer (spy-calls-most-recent 'clojure-mode))
                      :to-be buf))
          (kill-buffer buf))))

    (it "does nothing when the page never opened"
      (browse-dash-doc "https://missing.test/")
      (apply (nth 2 timer) (nthcdr 3 timer))
      (expect 'pop-to-buffer :not :to-have-been-called))))

(describe "consult-dash-doc"
  (before-each
    (spy-on 'consult-dash)
    (spy-on 'lsp-signature-toggle-full-docs))

  (it "searches the docsets without cider"
    (consult-dash-doc "term")
    (expect 'consult-dash :to-have-been-called-with "term"))

  (it "asks ClojureDocs through a connected cider"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-fqn-symbol-at-point :and-return-value "clojure.core/map")
    (spy-on 'cider-clojuredocs-lookup)
    (with-fake-feature 'cider
      (consult-dash-doc "term"))
    (expect 'cider-clojuredocs-lookup :to-have-been-called-with "clojure.core/map")
    (expect 'consult-dash :not :to-have-been-called))

  (it "falls back to the docsets when ClojureDocs has nothing"
    (spy-on 'cider-connected-p :and-return-value t)
    (spy-on 'cider-fqn-symbol-at-point)
    (spy-on 'cider-clojuredocs-lookup :and-call-fake (lambda (&rest _) (user-error "No docs")))
    (with-fake-feature 'cider
      (consult-dash-doc "term"))
    (expect 'consult-dash :to-have-been-called-with "term"))

  (it "searches the docsets when cider is loaded but not connected"
    (spy-on 'cider-connected-p :and-return-value nil)
    (with-fake-feature 'cider
      (consult-dash-doc "term"))
    (expect 'consult-dash :to-have-been-called-with "term"))

  (it "shows the lsp signature docs on a wrong-type error"
    (spy-on 'consult-dash :and-call-fake (lambda (_) (signal 'wrong-type-argument '(stringp nil))))
    (consult-dash-doc "term")
    (expect 'lsp-signature-toggle-full-docs :to-have-been-called))

  (it "swallows any other error"
    (spy-on 'consult-dash :and-call-fake (lambda (_) (error "Other")))
    (expect (consult-dash-doc "term") :to-be nil)
    (expect 'lsp-signature-toggle-full-docs :not :to-have-been-called)))

(describe "dash-docs-activate-docset-a"
  :var (orig)
  (before-each
    (setq orig (lambda (&optional docset) (list 'activated docset)))
    (spy-on 'dash-docs-installed-docsets :and-return-value '("Python_3"))
    (spy-on 'dash-docs-unofficial-docsets :and-return-value '(("Clojure" Clojure "c.tgz" "1")))
    (spy-on 'dash-docs-official-docsets :and-return-value '("Rust"))
    (spy-on 'dash-docs-install-user-docset)
    (spy-on 'dash-docs-install-docset))

  (it "activates an installed docset without installing, whatever its case"
    (expect (dash-docs-activate-docset-a orig "python_3") :to-equal '(activated "python_3"))
    (expect 'dash-docs-install-docset :not :to-have-been-called)
    (expect 'dash-docs-install-user-docset :not :to-have-been-called))

  (it "installs a missing user docset first"
    (dash-docs-activate-docset-a orig "clojure")
    (expect 'dash-docs-install-user-docset :to-have-been-called-with "clojure")
    (expect 'dash-docs-install-docset :not :to-have-been-called))

  (it "installs a missing official docset first"
    (expect (dash-docs-activate-docset-a orig "rust") :to-equal '(activated "rust"))
    (expect 'dash-docs-install-docset :to-have-been-called-with "rust"))

  (it "installs nothing for an unknown docset or none"
    (dash-docs-activate-docset-a orig "Cobol")
    (expect (dash-docs-activate-docset-a orig) :to-equal '(activated nil))
    (expect 'dash-docs-install-docset :not :to-have-been-called)
    (expect 'dash-docs-install-user-docset :not :to-have-been-called)))

(describe "docset version registry"
  (it "is empty without a registry file"
    (dash-docs-tests--with-dir
      (expect (dash-docs--read-versions) :to-be nil)
      (expect (dash-docs--version-file) :to-equal (expand-file-name ".dash-versions.eld" dir))))

  (it "is empty when the registry file does not read"
    (dash-docs-tests--with-dir
      (with-temp-file (dash-docs--version-file) (insert "(unbalanced"))
      (expect (dash-docs--read-versions) :to-be nil)))

  (it "replaces a docset's entry whatever the case of its name"
    (dash-docs-tests--with-dir
      (dash-docs--record-version "Python" "1")
      (dash-docs--record-version "Rust" "9")
      (dash-docs--record-version "PYTHON" "2")
      (expect (dash-docs--read-versions) :to-equal '(("PYTHON" . "2") ("Rust" . "9")))
      (expect (dash-docs--installed-version "python") :to-equal "2")))

  (it "answers the last version recorded for each name"
    (tc/checking "registry agrees with a case-folding model" (:num-tests 50 :max-size 10)
        [records (gen/list (gen/tuple (gen/elements '("Go" "go" "GO" "Lua" "lua" "Elm"))
                                      (gen/one-of [(gen/return nil) gen/string-alphanumeric])))]
      (dash-docs-tests--with-dir
        (let ((model (make-hash-table :test #'equal)))
          (dolist (r records)
            (dash-docs--record-version (aref r 0) (aref r 1))
            (puthash (downcase (aref r 0)) (aref r 1) model))
          (expect (dash-docs--read-versions) :to-conform-to :dash/registry)
          (expect (length (dash-docs--read-versions)) :to-equal (hash-table-count model))
          (maphash (lambda (name version)
                     (expect (dash-docs--installed-version (upcase name)) :to-equal version))
                   model))))))

(describe "dash-docs--up-to-date-p"
  (before-each
    (spy-on 'dash-docs--installed-version :and-call-fake
            (lambda (name) (and (string-equal-ignore-case name "Go") "3")))
    (spy-on 'dash-docs-installed-docsets :and-return-value '("Go")))

  (it "holds for an installed docset at the recorded version"
    (expect (dash-docs--up-to-date-p "go" "3") :to-be-truthy))

  (it "fails on another version, an unknown version or a missing bundle"
    (expect (dash-docs--up-to-date-p "Go" "4") :to-be nil)
    (expect (dash-docs--up-to-date-p "Go" nil) :to-be nil)
    (spy-on 'dash-docs-installed-docsets :and-return-value nil)
    (expect (dash-docs--up-to-date-p "Go" "3") :to-be nil)))

(defun dash-docs-tests--feed (file version)
  "Write a docset feed with VERSION, or none when nil, to FILE."
  (with-temp-file file
    (insert "<entry>" (if version (format "<version>%s</version>" version) "")
            "<url>https://dl.example.invalid/Go.tgz</url></entry>")))

(describe "dash-docs--feed-version"
  (it "reads the version from a feed and nil when it has none"
    (dash-docs-tests--with-dir
      (let ((feed (expand-file-name "feed.xml" dir)))
        (dash-docs-tests--feed feed "1.2/3")
        (expect (dash-docs--feed-version feed) :to-equal "1.2/3")
        (dash-docs-tests--feed feed nil)
        (expect (dash-docs--feed-version feed) :to-be nil)))))

(describe "dash-docs-ensure-user-docset"
  (before-each
    (spy-on 'dash-docs-unofficial-docsets :and-return-value
            '(("Clojure" Clojure "Clojure.tgz" "7")))
    (spy-on 'dash-docs--install-docset)
    (spy-on 'dash-docs--ensure-created-docsets-path :and-call-fake #'file-directory-p)
    (spy-on 'message))

  (it "installs and records a docset that changed"
    (dash-docs-tests--with-dir
      (spy-on 'dash-docs-installed-docsets :and-return-value nil)
      (dash-docs-ensure-user-docset "Clojure")
      (expect 'dash-docs--install-docset :to-have-been-called-with
              "https://kapeli.com/feeds/zzz/user_contributed/build/Clojure/Clojure.tgz" 'Clojure)
      (expect (dash-docs--installed-version "Clojure") :to-equal "7")))

  (it "skips a docset already at the feed's version"
    (dash-docs-tests--with-dir
      (dash-docs--record-version "Clojure" "7")
      (spy-on 'dash-docs-installed-docsets :and-return-value '("Clojure"))
      (dash-docs-ensure-user-docset "Clojure")
      (expect 'dash-docs--install-docset :not :to-have-been-called)
      (expect 'message :to-have-been-called-with
              "dash-docs: %s up to date (%s), skipping" "Clojure" "7")))

  (it "prompts for the docset when none is given"
    (dash-docs-tests--with-dir
      (spy-on 'dash-docs-installed-docsets :and-return-value nil)
      (spy-on 'dash-docs-read-docset :and-return-value "Clojure")
      (dash-docs-ensure-user-docset)
      (expect 'dash-docs-read-docset :to-have-been-called-with "Install docset" '("Clojure"))
      (expect 'dash-docs--install-docset :to-have-been-called)))

  (it "does nothing without a docsets directory"
    (cl-letf (((symbol-function 'dash-docs-docsets-path) (lambda () "/nonexistent/docsets/")))
      (spy-on 'dash-docs--ensure-created-docsets-path :and-return-value nil)
      (dash-docs-ensure-user-docset "Clojure")
      (expect 'dash-docs--ensure-created-docsets-path
              :to-have-been-called-with "/nonexistent/docsets/")
      (expect 'dash-docs--install-docset :not :to-have-been-called))))

(describe "dash-docs-ensure-docset"
  :var (fetched)
  (before-each
    (setq fetched nil)
    (spy-on 'dash-docs--install-docset)
    (spy-on 'dash-docs--ensure-created-docsets-path :and-call-fake #'file-directory-p)
    (spy-on 'message)
    (spy-on 'dash-docs-get-docset-url :and-call-fake
            (lambda (feed) (expect (file-exists-p feed) :to-be t) "https://dl.example.invalid/Go.tgz")))

  (cl-flet ((ensure (dir version installed)
              (let ((temporary-file-directory dir))
                (spy-on 'dash-docs-installed-docsets :and-return-value installed)
                (spy-on 'url-copy-file :and-call-fake
                        (lambda (url file &rest _)
                          (setq fetched (list url file))
                          (dash-docs-tests--feed file version)))
                (dash-docs-ensure-docset "Go"))))
    (it "fetches the feed, installs a changed docset and records its version"
      (dash-docs-tests--with-dir
        (ensure dir "3" nil)
        (expect fetched :to-equal (list "https://feeds.example.invalid/Go.xml"
                                        (concat dir "Go-feed.xml")))
        (expect 'dash-docs--install-docset :to-have-been-called-with
                "https://dl.example.invalid/Go.tgz" "Go")
        (expect (dash-docs--installed-version "Go") :to-equal "3")))

    (it "overwrites a feed left over from an earlier run"
      (dash-docs-tests--with-dir
        (dash-docs-tests--feed (concat dir "Go-feed.xml") "1")
        (let ((temporary-file-directory dir))
          (spy-on 'dash-docs-installed-docsets :and-return-value nil)
          (spy-on 'url-copy-file :and-call-fake
                  (lambda (_url file &optional ok-if-exists &rest _)
                    (when (and (file-exists-p file) (not ok-if-exists))
                      (signal 'file-already-exists (list file)))
                    (dash-docs-tests--feed file "2")))
          (dash-docs-ensure-docset "Go"))
        (expect (dash-docs--installed-version "Go") :to-equal "2")))

    (it "skips the download when the feed version is installed"
      (dash-docs-tests--with-dir
        (dash-docs--record-version "Go" "3")
        (ensure dir "3" '("Go"))
        (expect 'dash-docs--install-docset :not :to-have-been-called)
        (expect 'message :to-have-been-called-with
                "dash-docs: %s up to date (%s), skipping" "Go" "3")))

    (it "does nothing without a docsets directory"
      (spy-on 'dash-docs--ensure-created-docsets-path :and-return-value nil)
      (spy-on 'url-copy-file)
      (cl-letf (((symbol-function 'dash-docs-docsets-path) (lambda () "/nonexistent/")))
        (dash-docs-ensure-docset "Go"))
      (expect 'url-copy-file :not :to-have-been-called))))

(describe "dash-docs-unofficial-docsets-versioned"
  (it "turns the user-contributed feed index into versioned entries"
    (spy-on 'dash-docs-read-json-from-url :and-return-value
            ;; json-read's shape of kapeli's index.json, trimmed to two docsets
            '((docsets
               (Clojure (name . "Clojure") (archive . "Clojure.tgz") (version . "1.10/3")
                        (author (name . "someone")))
               (Bash (name . "Bash") (archive . "Bash.tgz")))))
    (let ((docsets (dash-docs-unofficial-docsets-versioned)))
      (expect 'dash-docs-read-json-from-url :to-have-been-called-with
              "https://kapeli.com/feeds/zzz/user_contributed/build/index.json")
      (expect docsets :to-equal '(("Clojure" Clojure "Clojure.tgz" "1.10/3")
                                  ("Bash" Bash "Bash.tgz" nil)))
      (expect docsets :to-conform-to :dash/versioned-docsets))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
