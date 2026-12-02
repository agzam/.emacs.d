;;; tests/git/misc-tests.el --- git/autoload/misc.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/git/autoload/misc.el")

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
      ;; known quirk (parity with doom.d): the ext regexp can't see past
      ;; the #L anchor, so :ext degrades to the whole path
      (expect (plist-get parts :ext) :to-equal "src/code.py#L42")))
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

(describe "github-topics-visit-pr"
  (it "hands the candidate's url to forge"
    (let (asked visited)
      (with-fake-feature 'github-topics
        (cl-letf (((symbol-function 'github-topics--candidate-url)
                   (lambda (cand)
                     (setq asked cand)
                     "https://github.com/agzam/foo/pull/12"))
                  ((symbol-function 'forge-visit-topic-via-url)
                   (lambda (url) (setq visited url))))
          (github-topics-visit-pr "agzam/foo#12")))
      (expect asked :to-equal "agzam/foo#12")
      (expect visited :to-equal "https://github.com/agzam/foo/pull/12"))))
