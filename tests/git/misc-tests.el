;;; tests/git/misc-tests.el --- git/autoload/misc.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)
(require 'org-element)

(load-module-file "modules/git/autoload/misc.el")

(defvar magit-clone-default-directory)
(defvar transient--buffer-name)
(defvar transient-current-command)

(defmacro misc-tests--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temp directory around BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (file-truename (make-temp-file "misc-tests" t)))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro misc-tests--recording-require (feature &rest body)
  "Run BODY with FEATURE faked as loaded; BODY sees `required', features asked."
  (declare (indent 1))
  `(let ((required nil))
     (cl-letf* ((real-require (symbol-function 'require))
                ((symbol-function 'require)
                 (lambda (f &optional filename noerror)
                   (push f required)
                   (unless (eq f ,feature)
                     (funcall real-require f filename noerror)))))
       ,@body)))

(defun misc-tests--file-buffer (file text)
  "Visit FILE after writing TEXT to it; return the buffer."
  (write-region text nil file)
  (find-file-noselect file))

(describe "reload-dir-locals"
  (it "refuses without a project"
    (expect (reload-dir-locals nil) :to-throw 'user-error))

  (it "re-applies changed dir-locals in the project's file buffers"
    (misc-tests--with-temp-dir root
      (misc-tests--with-temp-dir elsewhere
        (let* ((dir-locals-directory-cache nil)
               (enable-local-variables t)
               (locals (expand-file-name ".dir-locals.el" root))
               (_ (write-region "((nil . ((fill-column . 42))))" nil locals))
               (a (misc-tests--file-buffer (expand-file-name "a.txt" root) "a"))
               (b (misc-tests--file-buffer (expand-file-name "b.txt" root) "b"))
               (other (misc-tests--file-buffer (expand-file-name "c.txt" elsewhere) "c"))
               (dir-buf (generate-new-buffer " *misc-tests-dir*")))
          (unwind-protect
              (cl-letf (((symbol-function 'project-current)
                         (lambda (&rest _)
                           (if (string-prefix-p root default-directory) 'proj 'other))))
                (with-current-buffer dir-buf (setq default-directory root))
                (expect (buffer-local-value 'fill-column b) :to-be 42)
                (write-region "((nil . ((fill-column . 33))))" nil locals)
                (set-file-times locals (time-add (current-time) 10))
                (with-current-buffer a (reload-dir-locals 'proj))
                (expect (buffer-local-value 'fill-column a) :to-be 33)
                (expect (buffer-local-value 'fill-column b) :to-be 33)
                (expect (buffer-local-value 'fill-column other)
                        :to-be (default-value 'fill-column))
                (expect (local-variable-p 'fill-column dir-buf) :to-be nil))
            (mapc #'kill-buffer (list a b other dir-buf))))))))

(describe "parse-git-url"
  (it "parses ssh urls, stripping the .git suffix"
    (expect (parse-git-url "git@github.com:agzam/remoto.el.git")
            :to-equal '(:host "github.com" :org "agzam" :repo "remoto.el")))
  (it "parses https urls"
    (expect (parse-git-url "https://github.com/foo/bar")
            :to-equal '(:host "github.com" :org "foo" :repo "bar")))
  (it "strips www"
    (expect (parse-git-url "https://www.github.com/foo/bar.git")
            :to-equal '(:host "github.com" :org "foo" :repo "bar")))
  (it "returns nil for non-urls"
    (expect (parse-git-url "plainstring") :to-be nil)))

(describe "bisect-github-url"
  (it "recognizes a bare repo url"
    (let ((parts (bisect-github-url "https://github.com/fniessen/refcard-org-mode")))
      (expect (plist-get parts :forge) :to-equal "https://github.com")
      (expect (plist-get parts :org) :to-equal "fniessen")
      (expect (plist-get parts :repo) :to-equal "refcard-org-mode")
      (expect (plist-get parts :issue) :to-be nil)
      (expect (plist-get parts :pull) :to-be nil)))
  (it "extracts the issue number"
    (expect (plist-get (bisect-github-url
                        "https://github.com/fniessen/refcard-org-mode/issues/7")
                       :issue)
            :to-equal "7"))
  (it "extracts the PR number"
    (expect (plist-get (bisect-github-url
                        "https://github.com/fniessen/refcard-org-mode/pull/5")
                       :pull)
            :to-equal "5"))
  (it "extracts ref, path and extension from file urls"
    (let ((parts (bisect-github-url
                  "https://github.com/f/r/blob/master/images/org-mode-unicorn.png")))
      (expect (plist-get parts :ref) :to-equal "master")
      (expect (plist-get parts :path) :to-equal "images/org-mode-unicorn.png")
      (expect (plist-get parts :ext) :to-equal "png")))
  (it "extracts the line number from #L links"
    (let ((parts (bisect-github-url
                  "https://github.com/f/r/blob/main/src/code.py#L42")))
      (expect (plist-get parts :line) :to-equal "42")
      (expect (plist-get parts :ext) :to-equal "py")))
  (it "keeps a path without extension as :ext, which marks it a file to fetch"
    (expect (plist-get (bisect-github-url "https://github.com/f/r/blob/main/Makefile#L3")
                       :ext)
            :to-equal "Makefile"))
  (it "errors on non-github urls"
    (expect (bisect-github-url "https://example.com/not/github")
            :to-throw 'error))
  ;; a caller whose url-at-point lookup came back nil used to get
  ;; `wrong-type-argument stringp nil' out of the regexp instead
  (it "errors on a missing url"
    (expect (bisect-github-url nil) :to-throw 'error))
  (it "handles dots, dashes and underscores in org and repo"
    (let ((parts (bisect-github-url "https://github.com/foo-bar.baz/qu_ux-1.2")))
      (expect (plist-get parts :org) :to-equal "foo-bar.baz")
      (expect (plist-get parts :repo) :to-equal "qu_ux-1.2"))))

(describe "github-url->bug-reference"
  (it "formats a pull url as org/repo#N"
    (expect (github-url->bug-reference "https://github.com/agzam/foo/pull/4")
            :to-equal "agzam/foo#4"))
  (it "formats an issue url as org/repo#N"
    (expect (github-url->bug-reference "https://github.com/agzam/foo/issues/12")
            :to-equal "agzam/foo#12"))
  (it "returns nil for a bare repo url"
    (expect (github-url->bug-reference "https://github.com/agzam/foo")
            :to-be nil))
  (it "errors on non-github urls"
    (expect (github-url->bug-reference "https://example.com/x/y")
            :to-throw 'error)))

(describe "make-path"
  (it "joins and expands parts"
    (expect (make-path "/tmp" "a" "b") :to-equal "/tmp/a/b")))

(describe "forge-visit-topic-via-url"
  ;; forge accepts only :tracked :tracked? :known? :insert! :valid? :stub
  ;; :stub? as DEMAND and errors on anything else, so the keyword is the
  ;; whole contract with it here
  (it "asks forge for the repo with a DEMAND it accepts"
    (defvar magit-display-buffer-function)
    (let (demand set-up)
      (with-fake-feature 'forge
        (cl-letf (((symbol-function 'forge-get-repository)
                   (lambda (_url _remote d) (setq demand d) 'repo))
                  ((symbol-function 'forge-get-topic)
                   (lambda (_repo num) (list 'topic num)))
                  ((symbol-function 'magit-toplevel) #'ignore)
                  ((symbol-function 'forge-topic-setup-buffer)
                   (lambda (topic) (setq set-up topic)))
                  (magit-display-buffer-function #'ignore))
          (forge-visit-topic-via-url
           "https://github.com/stitchdata/orchestrator/pull/436")))
      (expect demand :to-equal :insert!)
      (expect set-up :to-equal '(topic 436))))

  (it "fetches a topic the forge db does not have yet"
    (defvar magit-display-buffer-function)
    (let (fetched set-up)
      (with-fake-feature 'forge
        (cl-letf (((symbol-function 'forge-get-repository)
                   (lambda (&rest _) 'repo))
                  ((symbol-function 'forge-get-topic) #'ignore)
                  ((symbol-function 'fetch-github-topic)
                   (lambda (&rest args) (setq fetched args) '(topic 436)))
                  ((symbol-function 'magit-toplevel) #'ignore)
                  ((symbol-function 'forge-topic-setup-buffer)
                   (lambda (topic) (setq set-up topic)))
                  (magit-display-buffer-function #'ignore))
          (forge-visit-topic-via-url
           "https://github.com/stitchdata/orchestrator/pull/436")))
      (expect fetched :to-equal '(repo "stitchdata" "orchestrator" 436))
      (expect set-up :to-equal '(topic 436)))))

(defun misc-tests--ghub-answer (answer)
  "Stand-in for `ghub-fetch-issue' or `ghub-fetch-pullreq' replying ANSWER.
ANSWER is (:data DATA) for the callback or (:error ERR) for the
errorback; a timer delivers it, as ghub's process filter would."
  (lambda (_owner _name _number callback &optional _until &rest keys)
    (run-at-time 0 nil
                 (lambda ()
                   (pcase answer
                     (`(:data ,data) (funcall callback data))
                     (`(:error ,err)
                      (funcall (plist-get keys :errorback) err nil nil nil)))))))

(defmacro misc-tests--with-ghub (issue pullreq &rest body)
  "Run BODY with ghub answering ISSUE and PULLREQ, forge stubbed.
BODY sees `updates', the forge update calls made, newest first."
  (declare (indent 2))
  `(let ((updates nil))
     (cl-letf (((symbol-function 'ghub-fetch-issue) (misc-tests--ghub-answer ,issue))
               ((symbol-function 'ghub-fetch-pullreq) (misc-tests--ghub-answer ,pullreq))
               ((symbol-function 'forge--update-issue)
                (lambda (&rest args) (push (cons 'issue args) updates)))
               ((symbol-function 'forge--update-pullreq)
                (lambda (&rest args) (push (cons 'pullreq args) updates)))
               ((symbol-function 'forge-get-topic)
                (lambda (_repo number) (list 'topic number))))
       ,@body)))

(describe "fetch-github-topic"
  ;; forge's update methods take exactly (REPO DATA); a third argument
  ;; failed inside ghub's process filter and left the command hanging
  (it "stores an issue with the two arguments forge's update takes"
    (misc-tests--with-ghub '(:data ((number . 7))) '(:error nil)
      (expect (fetch-github-topic 'repo "agzam" "foo" 7) :to-equal '(topic 7))
      (expect updates :to-equal '((issue repo ((number . 7)))))))

  (it "falls back to the pull request when GitHub has no such issue"
    (misc-tests--with-ghub
        '(:error (errors ((message . "Could not resolve to an Issue with the number of 7."))))
        '(:data ((number . 7)))
      (expect (fetch-github-topic 'repo "agzam" "foo" 7) :to-equal '(topic 7))
      (expect updates :to-equal '((pullreq repo ((number . 7)))))))

  (it "gives GitHub's reason when neither exists"
    (misc-tests--with-ghub
        '(:error (errors ((message . "Could not resolve to an Issue with the number of 7."))))
        '(:error (errors ((message . "Could not resolve to a PullRequest with the number of 7."))))
      (expect (fetch-github-topic 'repo "agzam" "foo" 7)
              :to-throw 'user-error
              '("Cannot fetch agzam/foo#7 from GitHub: Could not resolve to a PullRequest with the number of 7."))
      (expect updates :to-be nil)))

  (it "shows a transport error as is"
    (misc-tests--with-ghub '(:error (error http 503)) '(:error (error http 503))
      (expect (fetch-github-topic 'repo "agzam" "foo" 7)
              :to-throw 'user-error
              '("Cannot fetch agzam/foo#7 from GitHub: (error http 503)"))))

  ;; `forge-graphql-tolerate-http-errors-a' answers an HTTP failure by
  ;; calling the callback with nil instead of calling the errorback
  (it "refuses to store an empty response"
    (misc-tests--with-ghub '(:data nil) '(:error nil)
      (expect (fetch-github-topic 'repo "agzam" "foo" 7)
              :to-throw 'user-error
              '("Cannot fetch agzam/foo#7 from GitHub: empty response, see *Messages*"))
      (expect updates :to-be nil)))

  (it "raises a failing update from the caller, not from ghub's callback"
    (misc-tests--with-ghub '(:data ((number . 7))) '(:error nil)
      (cl-letf (((symbol-function 'forge--update-issue)
                 (lambda (_repo _data) (error "Update failed"))))
        (expect (fetch-github-topic 'repo "agzam" "foo" 7)
                :to-throw 'error '("Update failed"))))))

(describe "fetch-github-topic ghub calls"
  (it "loads ghub-legacy and asks for the whole topic history"
    (let (seen)
      (misc-tests--recording-require 'ghub-legacy
        (cl-letf (((symbol-function 'ghub-fetch-issue)
                   (lambda (_o _n _num _cb &optional until &rest keys)
                     (push (list 'issue until) seen)
                     (run-at-time 0 nil (lambda () (funcall (plist-get keys :errorback)
                                                            nil nil nil nil)))))
                  ((symbol-function 'ghub-fetch-pullreq)
                   (lambda (_o _n _num cb &optional until &rest _)
                     (push (list 'pullreq until) seen)
                     (run-at-time 0 nil (lambda () (funcall cb '((number . 7)))))))
                  ((symbol-function 'forge--update-pullreq) #'ignore)
                  ((symbol-function 'forge-get-topic) (lambda (_r n) n)))
          (expect (fetch-github-topic 'repo "agzam" "foo" 7) :to-be 7))
        (expect (memq 'ghub-legacy required) :to-be-truthy))
      (expect seen :to-equal '((pullreq nil) (issue nil)))))

  (it "joins several GitHub error messages with spaces"
    (misc-tests--with-ghub
        '(:error nil)
        '(:error (errors ((message . "First.")) ((message . "Second."))))
      (expect (fetch-github-topic 'repo "agzam" "foo" 7)
              :to-throw 'user-error
              '("Cannot fetch agzam/foo#7 from GitHub: First. Second.")))))

(defmacro misc-tests--with-visit (&rest body)
  "Run BODY with forge and the raw-file fetchers stubbed.
BODY sees `seen', a plist of what the stubs got, and `required'."
  `(let ((seen nil))
     (defvar magit-display-buffer-function)
     (misc-tests--recording-require 'forge
       (cl-letf (((symbol-function 'forge-get-repository)
                  (lambda (&rest args) (setq seen (plist-put seen :repo args)) 'repo))
                 ((symbol-function 'forge-get-topic) (lambda (_repo num) (list 'topic num)))
                 ((symbol-function 'forge-topic-setup-buffer)
                  (lambda (topic) (setq seen (plist-put seen :topic topic))))
                 ((symbol-function 'fetch-github-raw-file)
                  (lambda (url) (setq seen (plist-put seen :raw url))))
                 ((symbol-function 'github-get-readme-url)
                  (lambda (url) (setq seen (plist-put seen :readme-of url))
                    "https://github.com/o/r/blob/main/README.md"))
                 ((symbol-function 'markdown-link-at-pos) #'ignore))
         ,@body))))

(defmacro misc-tests--in-org (text &rest body)
  "Run BODY in an `org-mode' buffer holding TEXT, point at its start."
  (declare (indent 1))
  `(with-temp-buffer
     (let ((org-mode-hook nil))
       (org-mode))
     (insert ,text)
     (goto-char (point-min))
     ,@body))

(describe "forge-visit-topic-via-url dispatch"
  (it "loads forge and asks it for the repo by its url"
    (misc-tests--with-visit
     (forge-visit-topic-via-url "https://github.com/stitchdata/orchestrator/pull/436")
     (expect (memq 'forge required) :to-be-truthy)
     (expect (plist-get seen :repo)
             :to-equal '("https://github.com/stitchdata/orchestrator" nil :insert!))
     (expect (plist-get seen :topic) :to-equal '(topic 436))))
  (it "opens a file url as a raw file"
    (misc-tests--with-visit
     (forge-visit-topic-via-url "https://github.com/o/r/blob/main/a.el")
     (expect (plist-get seen :raw) :to-equal "https://github.com/o/r/blob/main/a.el")
     (expect (plist-get seen :topic) :to-be nil)))
  (it "opens the README of a bare repo url"
    (misc-tests--with-visit
     (forge-visit-topic-via-url "https://github.com/o/r")
     (expect (plist-get seen :readme-of) :to-equal "https://github.com/o/r")
     (expect (plist-get seen :raw)
             :to-equal "https://github.com/o/r/blob/main/README.md"))))

(describe "forge-visit-topic-via-url at point"
  (it "takes the url under point"
    (misc-tests--with-visit
     (misc-tests--in-org "https://github.com/o/r/blob/main/a.el"
       (forge-visit-topic-via-url))
     (expect (plist-get seen :raw) :to-equal "https://github.com/o/r/blob/main/a.el")))
  (it "takes the target of an org link whose description is under point"
    (misc-tests--with-visit
     (misc-tests--in-org "[[https://github.com/o/r/blob/main/a.el][the file]]"
       (search-forward "the")
       (forward-char -1)
       (forge-visit-topic-via-url))
     (expect (plist-get seen :raw) :to-equal "https://github.com/o/r/blob/main/a.el")))
  (it "takes the url of a markdown link"
    (misc-tests--with-visit
     (cl-letf (((symbol-function 'markdown-link-at-pos)
                (lambda (_pos) '(1 20 "text" "https://github.com/o/r/blob/main/m.el"))))
       (misc-tests--in-org "plain words"
         (forge-visit-topic-via-url)))
     (expect (plist-get seen :raw) :to-equal "https://github.com/o/r/blob/main/m.el")))
  (it "takes the url of a bug-reference overlay"
    (misc-tests--with-visit
     (misc-tests--in-org "agzam/foo#3"
       (overlay-put (make-overlay 1 12) 'bug-reference-url "https://github.com/agzam/foo/issues/3")
       (forge-visit-topic-via-url))
     (expect (plist-get seen :topic) :to-equal '(topic 3)))))

(describe "github-get-readme-url"
  (it "asks GitHub's readme API and returns the html url"
    (let (asked buf)
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (url silent)
                   (setq asked (list url silent))
                   (setq buf (generate-new-buffer " *misc-tests-http*"))
                   (with-current-buffer buf
                     (insert "HTTP/1.1 200 OK\nContent-Type: application/json\n\n"
                             misc-tests--readme-json)
                     (goto-char (point-max)))
                   buf)))
        (expect (github-get-readme-url "https://github.com/agzam/foo")
                :to-equal "https://github.com/agzam/foo/blob/main/README.md"))
      (expect asked :to-equal '("https://api.github.com/repos/agzam/foo/readme" t))
      (expect (buffer-live-p buf) :to-be nil)))
  (it "gets an answer that matches GitHub's readme schema"
    (expect (json-parse-string misc-tests--readme-json :object-type 'plist)
            :to-conform-to :gh.readme/answer)))

(defconst misc-tests--readme-json
  "{\"name\":\"README.md\",\"path\":\"README.md\",\"sha\":\"3d21ec5\",\"size\":512,
\"url\":\"https://api.github.com/repos/agzam/foo/contents/README.md?ref=main\",
\"html_url\":\"https://github.com/agzam/foo/blob/main/README.md\",
\"download_url\":\"https://raw.githubusercontent.com/agzam/foo/main/README.md\",
\"type\":\"file\",\"content\":\"IyBmb28K\\n\",\"encoding\":\"base64\",
\"_links\":{\"self\":\"https://api.github.com/repos/agzam/foo/contents/README.md?ref=main\",
\"html\":\"https://github.com/agzam/foo/blob/main/README.md\"}}"
  "A recorded answer of GitHub's GET /repos/OWNER/REPO/readme.")

(s/def :gh.readme/name stringp)
(s/def :gh.readme/path stringp)
(s/def :gh.readme/size natnump)
(s/def :gh.readme/html_url (lambda (%) (and (stringp %) (string-prefix-p "https://github.com/" %))))
(s/def :gh.readme/download_url stringp)
(s/def :gh.readme/type '("file"))
(s/def :gh.readme/encoding '("base64"))
(s/def :gh.readme/content stringp)
(s/def :gh.readme/answer
       (s/keys :req-un [:gh.readme/name :gh.readme/path :gh.readme/html_url :gh.readme/type]
               :opt-un [:gh.readme/size :gh.readme/download_url
                        :gh.readme/encoding :gh.readme/content]))

(defmacro misc-tests--with-request (data &rest body)
  "Run BODY with `request' answering DATA; BODY sees `seen' and `timer'."
  (declare (indent 1))
  `(let ((seen nil) (timer nil))
     (require 'auth-source)
     (cl-letf (((symbol-function 'auth-host->pass)
                (lambda (host)
                  (setq seen (plist-put seen :host host))
                  (setq seen (plist-put seen :debug auth-source-debug))
                  "tok"))
               ((symbol-function 'request)
                (lambda (url &rest args)
                  (setq seen (plist-put seen :url url))
                  (setq seen (plist-put seen :args args))
                  (funcall (plist-get args :complete) :data ,data)))
               ((symbol-function 'run-with-timer)
                (lambda (&rest args) (setq timer args))))
       ,@body)))

(describe "fetch-github-raw-file"
  (it "requests the raw url with the GitHub token"
    (misc-tests--with-request nil
      (let ((auth-source-debug t))
        (fetch-github-raw-file "https://github.com/f/r/blob/main/dir/x.el"))
      (expect (plist-get seen :url)
              :to-equal "https://raw.githubusercontent.com/f/r/main/dir/x.el")
      (expect (plist-get seen :host) :to-equal "api.github.com")
      (expect (plist-get seen :debug) :to-be nil)
      (let ((args (plist-get seen :args)))
        (expect (plist-get args :sync) :to-be t)
        (expect (plist-get args :headers) :to-equal '(("Authorization" . "Token tok")))
        (expect (plist-get args :parser) :to-be 'buffer-string))))
  (it "requests nothing for a url without a file path"
    (misc-tests--with-request nil
      (fetch-github-raw-file "https://github.com/f/r")
      (expect (plist-get seen :url) :to-be nil)))
  (it "creates no buffer for an empty answer"
    (misc-tests--with-request nil
      (fetch-github-raw-file "https://github.com/f/r/blob/main/dir/x.el")
      (expect (get-buffer "f/r/main | dir/x.el") :to-be nil)))
  (it "shows the file in a fresh buffer in its major mode"
    (let ((old (get-buffer-create "f/r/main | dir/x.el")))
      (with-current-buffer old (insert "stale"))
      (unwind-protect
          (misc-tests--with-request "(foo)\n(bar)\n"
            (fetch-github-raw-file "https://github.com/f/r/blob/main/dir/x.el")
            (with-current-buffer old
              (expect (buffer-string) :to-equal "(foo)\n(bar)\n")
              (expect major-mode :to-be 'emacs-lisp-mode)
              (expect (point) :to-be 1))
            (expect (seq-take timer 2) :to-equal '(0.1 nil))
            (expect (nth 3 timer) :to-be old))
        (kill-buffer old))))
  (it "puts point on the line of a #L link"
    (unwind-protect
        (misc-tests--with-request "one\ntwo\nthree\n"
          (fetch-github-raw-file "https://github.com/f/r/blob/main/x.txt#L2")
          (with-current-buffer "f/r/main | x.txt#L2"
            (expect (line-number-at-pos) :to-be 2)))
      (kill-buffer "f/r/main | x.txt#L2")))
  (it "takes the url under point"
    (misc-tests--with-request nil
      (misc-tests--in-org "https://github.com/f/r/blob/main/a.el"
        (fetch-github-raw-file))
      (expect (plist-get seen :url) :to-equal "https://raw.githubusercontent.com/f/r/main/a.el")))
  (it "takes the target of an org link whose description is under point"
    (misc-tests--with-request nil
      (misc-tests--in-org "[[https://github.com/f/r/blob/main/a.el][the file]]"
        (search-forward "the")
        (cl-letf (((symbol-function 'markdown-link-at-pos) #'ignore))
          (fetch-github-raw-file)))
      (expect (plist-get seen :url) :to-equal "https://raw.githubusercontent.com/f/r/main/a.el")))
  (it "takes the url of a markdown link"
    (misc-tests--with-request nil
      (cl-letf (((symbol-function 'markdown-link-at-pos)
                 (lambda (_pos) '(1 20 "text" "https://github.com/f/r/blob/main/m.el"))))
        (misc-tests--in-org "plain words"
          (fetch-github-raw-file)))
      (expect (plist-get seen :url) :to-equal "https://raw.githubusercontent.com/f/r/main/m.el"))))

(defun misc-tests--browse (root url &optional has-repo)
  "Run `forge-browse-topics' on URL with clones under ROOT; return the calls."
  (let ((calls nil)
        (magit-clone-default-directory root))
    (misc-tests--recording-require 'forge
      (cl-letf (((symbol-function 'magit-status-setup-buffer)
                 (lambda () (push (cons 'status default-directory) calls)))
                ((symbol-function 'forge-get-repository)
                 (lambda (demand) (push (list 'repo demand) calls) has-repo))
                ((symbol-function 'forge-add-repository)
                 (lambda () (interactive) (push 'add calls)))
                ((symbol-function 'forge-pull) (lambda () (push 'pull calls)))
                ((symbol-function 'forge-list-pullreqs) (lambda () (push 'pulls calls)))
                ((symbol-function 'forge-list-issues) (lambda () (push 'issues calls))))
        (forge-browse-topics url))
      (unless (memq 'forge required) (push 'forge-not-required calls)))
    (reverse calls)))

(describe "forge-browse-topics"
  (it "lists the pull requests of a clone at org/repo"
    (misc-tests--with-temp-dir root
      (make-directory (expand-file-name "o/r" root) t)
      (expect (misc-tests--browse root "https://github.com/o/r/pulls")
              :to-equal (list (cons 'status (expand-file-name "o/r" root))
                              '(repo nil) 'add 'pull 'pulls))))
  (it "lists the issues of a clone named after the repo"
    (misc-tests--with-temp-dir root
      (make-directory (expand-file-name "r" root) t)
      (expect (misc-tests--browse root "https://github.com/o/r/issues" t)
              :to-equal (list (cons 'status (expand-file-name "r" root))
                              '(repo nil) 'pull 'issues))))
  (it "finds a clone named org-repo"
    (misc-tests--with-temp-dir root
      (make-directory (expand-file-name "o-r" root) t)
      (expect (car (misc-tests--browse root "https://github.com/o/r/issues" t))
              :to-equal (cons 'status (expand-file-name "o-r" root)))))
  (it "names the expected path when there is no clone"
    (misc-tests--with-temp-dir root
      (expect (misc-tests--browse root "https://github.com/o/r/pulls")
              :to-throw 'error
              (list (format "Repository not found locally. Expected at: %s"
                            (expand-file-name "o/r" root))))))
  (it "looks under ~/GitHub/ without a clone directory"
    (misc-tests--with-temp-dir home
      (let ((process-environment (cons (concat "HOME=" home) process-environment)))
        (expect (misc-tests--browse nil "https://github.com/o/r/pulls")
                :to-throw 'error
                (list (format "Repository not found locally. Expected at: %s"
                              (expand-file-name "GitHub/o/r" home))))))))

(describe "github-topics-visit-pr"
  (it "hands the candidate's url to forge"
    (let (asked visited)
      (misc-tests--recording-require 'github-topics
        (cl-letf (((symbol-function 'github-topics--candidate-url)
                   (lambda (cand)
                     (setq asked cand)
                     "https://github.com/agzam/foo/pull/12"))
                  ((symbol-function 'forge-visit-topic-via-url)
                   (lambda (url) (setq visited url))))
          (github-topics-visit-pr "agzam/foo#12"))
        (expect (memq 'github-topics required) :to-be-truthy))
      (expect asked :to-equal "agzam/foo#12")
      (expect visited :to-equal "https://github.com/agzam/foo/pull/12"))))

(describe "transient-export-content"
  (it "copies the transient's text, without properties, to a new buffer"
    (let* ((trans (generate-new-buffer " *misc-tests-transient*"))
           (transient--buffer-name (buffer-name trans))
           (transient-current-command 'magit-dispatch)
           (shown nil))
      (with-current-buffer trans (insert (propertize "a Apply" 'face 'bold)))
      (unwind-protect
          (cl-letf (((symbol-function 'switch-to-buffer-other-window)
                     (lambda (b) (setq shown b))))
            (transient-export-content)
            (expect (buffer-name shown) :to-equal "magit-dispatch transient")
            (with-current-buffer shown
              (expect (buffer-string) :to-equal "a Apply")
              (expect (text-properties-at 1) :to-be nil)))
        (kill-buffer trans)
        (when (buffer-live-p shown) (kill-buffer shown)))))
  (it "does nothing without a transient buffer"
    (let ((transient--buffer-name " *misc-tests-no-transient*"))
      (expect (transient-export-content) :to-be nil))))

(defun misc-tests--git-clone (default)
  "Run `git-clone' with clone directory DEFAULT; return what the stubs saw."
  (let ((magit-clone-default-directory default)
        seen)
    (cl-letf (((symbol-function 'magit-clone-read-args) (lambda () '(original)))
              ((symbol-function 'magit-clone-read-repository)
               (lambda () "git@github.com:agzam/foo.git"))
              ((symbol-function 'read-directory-name)
               (lambda (prompt dir)
                 (setq seen (plist-put seen :prompt prompt))
                 (setq seen (plist-put seen :dir dir))
                 "/picked/"))
              ((symbol-function 'transient-args)
               (lambda (prefix) (when (eq prefix 'magit-clone) '("--depth=1"))))
              ((symbol-function 'magit-clone)
               (lambda (arg)
                 (interactive)
                 (setq seen (plist-put seen :arg arg))
                 (setq seen (plist-put seen :args (magit-clone-read-args))))))
      (git-clone)
      (plist-put seen :after (magit-clone-read-args)))))

(describe "git-clone"
  (it "offers org/repo under the clone directory, once"
    (let ((seen (misc-tests--git-clone "/gh/")))
      (expect (plist-get seen :prompt) :to-equal "Clone to: ")
      (expect (plist-get seen :dir) :to-equal "/gh/agzam/foo")
      (expect (plist-get seen :arg) :to-be :transient)
      (expect (plist-get seen :args)
              :to-equal '("git@github.com:agzam/foo.git" "/picked/" ("--depth=1")))
      (expect (plist-get seen :after) :to-equal '(original))))
  (it "falls back to ~/GitHub/"
    (expect (plist-get (misc-tests--git-clone nil) :dir)
            :to-equal (expand-file-name "~/GitHub/agzam/foo"))))

(defun misc-tests--ssh-sock (graphic connection socks)
  "Run `update-ssh-auth-sock-h'; GRAPHIC, CONNECTION and SOCKS feed the stubs.
Return SSH_AUTH_SOCK after it and the wildcard asked."
  (let ((process-environment
         (append (when connection (list (concat "SSH_CONNECTION=" connection)))
                 (list "SSH_AUTH_SOCK=/old")
                 (seq-remove (lambda (e) (string-match-p "\\`SSH_\\(CONNECTION\\|AUTH_SOCK\\)=" e))
                             process-environment)))
        asked)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) graphic))
              ((symbol-function 'file-expand-wildcards)
               (lambda (&rest args) (setq asked args) socks)))
      (update-ssh-auth-sock-h)
      (list (getenv "SSH_AUTH_SOCK") asked))))

(describe "update-ssh-auth-sock-h"
  (it "points SSH_AUTH_SOCK at the first agent socket in a terminal over ssh"
    (expect (misc-tests--ssh-sock nil "1.2.3.4 5 6.7.8.9 22" '("/tmp/ssh-a/agent.1" "/tmp/ssh-b/agent.2"))
            :to-equal '("/tmp/ssh-a/agent.1" ("/tmp/ssh-*/agent.*" t))))
  (it "keeps it without an agent socket"
    (expect (car (misc-tests--ssh-sock nil "1.2.3.4 5 6.7.8.9 22" nil)) :to-equal "/old"))
  (it "keeps it in a graphic frame"
    (expect (car (misc-tests--ssh-sock t "1.2.3.4 5 6.7.8.9 22" '("/tmp/ssh-a/agent.1")))
            :to-equal "/old"))
  (it "keeps it outside ssh"
    (expect (car (misc-tests--ssh-sock nil nil '("/tmp/ssh-a/agent.1"))) :to-equal "/old")))

;;; Properties and specs

(defconst misc-tests--name-gen
  (gen/fmap (lambda (cs) (apply #'string cs))
            (gen/not-empty (gen/list (gen/elements '(?a ?Z ?0 ?- ?_ ?.)))))
  "Org and repo names: letters, digits, dashes, underscores and dots.")

(defconst misc-tests--seg-gen
  (gen/fmap (lambda (cs) (apply #'string cs))
            (gen/not-empty (gen/list (gen/elements (string-to-list "aZ09._~!$&'()*+,;=:@%-")))))
  "Path segments of the characters `bisect-github-url' accepts.")

(describe "parse-git-url properties"
  (it "reads back host, org and repo from ssh and https urls"
    (tc/checking "round trip" (:num-tests 100 :max-size 15)
        [host misc-tests--name-gen org misc-tests--name-gen repo misc-tests--name-gen
         form (gen/elements '(ssh https https-git http))]
      (let ((host (concat "h" host ".com")))
        (expect (parse-git-url
                 (pcase form
                   ('ssh (format "git@%s:%s/%s.git" host org repo))
                   ('https (format "https://%s/%s/%s" host org repo))
                   ('https-git (format "https://%s/%s/%s.git" host org repo))
                   ('http (format "http://www.%s/%s/%s" host org repo))))
                :to-equal (list :host host :org org :repo repo)))))
  (it "returns nil or parts found in the url for any string"
    (stest/checking 'parse-git-url '(:spec-test-check/opts (:num-tests 100)))))

(s/def :git-url/host stringp)
(s/def :git-url/org stringp)
(s/def :git-url/repo stringp)
(s/def :git-url/parts (s/keys :req-un [:git-url/host :git-url/org :git-url/repo]))
(s/fdef parse-git-url
  :args (s/cat :url stringp)
  :ret (s/nilable :git-url/parts)
  :fn (lambda (%)
        (let ((ret (plist-get % :ret))
              (url (map-nested-elt % '(:args :url))))
          (seq-every-p (lambda (k) (string-search (plist-get ret k) url))
                       (and ret '(:host :org :repo))))))

(describe "bisect-github-url properties"
  (it "reads back the parts of every kind of GitHub url"
    (tc/checking "round trip" (:num-tests 100 :max-size 10)
        [org misc-tests--seg-gen repo misc-tests--seg-gen n gen/nat
         ref misc-tests--seg-gen path (gen/not-empty (gen/list misc-tests--seg-gen))
         kind (gen/elements '(bare issue pull file))]
      (let* ((base (format "https://github.com/%s/%s" org repo))
             (path (string-join path "/"))
             (parts (bisect-github-url
                     (pcase kind
                       ('bare base)
                       ('issue (format "%s/issues/%d" base n))
                       ('pull (format "%s/pull/%d" base n))
                       ('file (format "%s/blob/%s/%s" base ref path))))))
        (expect (list (plist-get parts :forge) (plist-get parts :org) (plist-get parts :repo))
                :to-equal (list "https://github.com" org repo))
        (expect (list (plist-get parts :issue) (plist-get parts :pull)
                      (plist-get parts :ref) (plist-get parts :path))
                :to-equal (pcase kind
                            ('bare '(nil nil nil nil))
                            ('issue (list (number-to-string n) nil nil nil))
                            ('pull (list nil (number-to-string n) nil nil))
                            ('file (list nil nil ref path))))))))

(describe "github-url->bug-reference properties"
  (it "renders every issue and pull url as org/repo#N"
    (tc/checking "reference" (:num-tests 100 :max-size 10)
        [org misc-tests--seg-gen repo misc-tests--seg-gen n gen/nat
         kind (gen/elements '("issues" "pull"))]
      (expect (github-url->bug-reference (format "https://github.com/%s/%s/%s/%d" org repo kind n))
              :to-equal (format "%s/%s#%d" org repo n)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
