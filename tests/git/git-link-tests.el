;;; tests/git/git-link-tests.el --- git/autoload/git-link.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'url-parse)

(load-module-file "modules/git/autoload/git-link.el")

(defvar git-link-default-branch nil)
(defvar git-link-open-in-browser nil)
(defvar git-link-use-commit nil)

(defmacro git-link-tests--capture (&rest body)
  "Run BODY with an empty kill ring; return (:value V :messages M :required R)."
  `(let ((kill-ring nil)
         (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil)
         (msgs nil)
         (required nil)
         (real-require (symbol-function 'require)))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (car (push (and fmt (apply #'format fmt args)) msgs))))
               ((symbol-function 'require)
                (lambda (f &rest args)
                  (if (memq f '(git-link browse-at-remote magit))
                      (progn (push f required) f)
                    (apply real-require f args)))))
       (let ((value (progn ,@body)))
         (list :value value :messages (nreverse msgs) :required required
               :kills kill-ring)))))

(defconst git-link-tests--segment-gen
  (gen/fmap (lambda (cs) (apply #'string cs))
            (gen/not-empty
             (gen/list (gen/elements (string-to-list "abz019-_.%~"))))))

(describe "git-https-url->ssh round trip"
  (it "carries host, owner and repo (minus one .git) into the ssh url"
    (tc/checking "https->ssh" (:num-tests 100 :max-size 12)
        [host (gen/fmap (lambda (s) (concat "h" (downcase s) ".com"))
                        gen/string-alphanumeric)
         owner git-link-tests--segment-gen
         repo git-link-tests--segment-gen
         git-suffix gen/boolean
         tail (gen/elements '("" "/" "/tree/main/x.el" "#readme" "?tab=1"))]
      (let* ((https (format "https://%s/%s/%s%s%s" host owner repo
                            (if git-suffix ".git" "") tail))
             (parsed (url-generic-parse-url https))
             (path (split-string (car (url-path-and-query parsed)) "/" t))
             (ssh (car (last (plist-get (git-link-tests--capture
                                         (git-https-url->ssh https))
                                        :kills)))))
        (expect (url-host parsed) :to-equal host)
        (expect (car path) :to-equal owner)
        (expect ssh :to-equal
                (format "git@%s:%s/%s.git" (url-host parsed) (car path) repo))))))

(describe "git-https-url->ssh"
  (it "reports a url holding a percent sign without treating it as a format"
    (let ((res (git-link-tests--capture (git-https-url->ssh "https://h/u/%"))))
      (expect (plist-get res :value) :to-equal "git@h:u/%.git")
      (expect (plist-get res :messages) :to-equal '("git@h:u/%.git"))
      (expect (plist-get res :kills) :to-equal '("git@h:u/%.git"))))
  (it "converts a plain https url"
    (expect (git-https-url->ssh "https://github.com/foo/bar")
            :to-equal "git@github.com:foo/bar.git"))
  (it "keeps a single .git suffix"
    (expect (git-https-url->ssh "https://github.com/foo/bar.git")
            :to-equal "git@github.com:foo/bar.git"))
  (it "handles trailing slashes and other hosts"
    (expect (git-https-url->ssh "https://gitlab.com/a/b/")
            :to-equal "git@gitlab.com:a/b.git"))
  (it "rejects non-https input"
    (expect (git-https-url->ssh "git@github.com:foo/bar.git")
            :to-throw 'error)))

;; browse-at-remote isn't installed in the test sandbox; the wrappers'
;; own glue (ref -> plist :url extraction) is what's under test.
(provide 'browse-at-remote)
(defvar git-link-tests--remote-ref nil)
(defvar git-link-tests--url-plist nil)
(defun browse-at-remote--remote-ref (&optional _file) git-link-tests--remote-ref)
(defvar git-link-tests--remote-seen nil)
(defun browse-at-remote--get-url-from-remote (remote)
  (setq git-link-tests--remote-seen remote)
  git-link-tests--url-plist)

(describe "vc-git-link--homepage-url"
  (it "resolves the homepage from the remote ref"
    (let ((git-link-tests--remote-ref '("git@github.com:foo/bar.git" . "main"))
          (git-link-tests--url-plist '(:url "https://github.com/foo/bar"))
          (git-link-tests--remote-seen nil))
      (let ((res (git-link-tests--capture (vc-git-link--homepage-url))))
        (expect (plist-get res :value) :to-equal "https://github.com/foo/bar")
        (expect (plist-get res :required) :to-equal '(browse-at-remote)))
      (expect git-link-tests--remote-seen :to-equal "git@github.com:foo/bar.git")))
  (it "signals when no remote can be determined"
    (let ((git-link-tests--remote-ref nil))
      (expect (vc-git-link--homepage-url) :to-throw))))

(describe "vc-git-link-kill-homepage"
  (it "puts the homepage url on the kill ring and reports it"
    (let* ((git-link-tests--remote-ref '("git@github.com:foo/bar.git" . "main"))
           (git-link-tests--url-plist '(:url "https://github.com/foo/bar"))
           (res (git-link-tests--capture (vc-git-link-kill-homepage))))
      (expect (plist-get res :kills) :to-equal '("https://github.com/foo/bar"))
      (expect (plist-get res :messages)
              :to-equal '("Copied: https://github.com/foo/bar")))))

(describe "vc-git-link"
  (it "browses the file at remote without a prefix argument"
    (let (browsed)
      (cl-letf (((symbol-function 'browse-at-remote)
                 (lambda () (setq browsed 'file))))
        (expect (plist-get (git-link-tests--capture (vc-git-link)) :required)
                :to-equal '(browse-at-remote))
        (expect browsed :to-be 'file))))
  (it "browses the homepage with a prefix argument"
    (let ((git-link-tests--remote-ref '("git@github.com:foo/bar.git" . "main"))
          (git-link-tests--url-plist '(:url "https://github.com/foo/bar"))
          browsed)
      (cl-letf (((symbol-function 'browse-at-remote) #'ignore)
                ((symbol-function 'browse-url) (lambda (u &rest _) (setq browsed u))))
        (vc-git-link '(4))
        (expect browsed :to-equal "https://github.com/foo/bar")))))

(describe "vc-git-link-kill"
  (it "loads browse-at-remote and copies the remote url"
    (let (killed)
      (cl-letf (((symbol-function 'browse-at-remote-kill)
                 (lambda () (setq killed t))))
        (expect (plist-get (git-link-tests--capture (vc-git-link-kill)) :required)
                :to-equal '(browse-at-remote))
        (expect killed :to-be t)))))

(describe "git-link-main-branch"
  (it "runs git-link-kill with the default branch bound to the main branch"
    (let (seen)
      (cl-letf (((symbol-function 'magit-main-branch) (lambda () "trunk"))
                ((symbol-function 'git-link-kill)
                 (lambda (&optional _) (interactive)
                   (setq seen git-link-default-branch))))
        (expect (plist-get (git-link-tests--capture (git-link-main-branch))
                           :required)
                :to-equal '(git-link))
        (expect seen :to-equal "trunk")))))

(describe "git-link-blame"
  (it "turns the blob link into a blame link and hands it to git-link--new"
    (let (news)
      (cl-letf (((symbol-function 'git-link--new)
                 (lambda (link) (push link news) link))
                ((symbol-function 'git-link)
                 (lambda () (interactive)
                   (git-link--new "https://h/u/r/blob/main/f.el#L3"))))
        (git-link-blame)
        (expect news :to-equal '("https://h/u/r/blame/main/f.el#L3"))
        (expect (advice--p (symbol-function 'git-link--new)) :to-be nil)))))

(describe "git-link-kill"
  (it "copies the git-link url with the prefix argument cleared"
    (let ((seen nil) (major-mode 'emacs-lisp-mode) (current-prefix-arg '(4))
          (standard-output #'ignore))
      (cl-letf (((symbol-function 'git-link--new) (lambda (_) 'not-identity))
                ((symbol-function 'git-link)
                 (lambda () (interactive)
                   (setq seen (list current-prefix-arg git-link-open-in-browser))
                   (git-link--new "https://h/u/r/blob/main/f.el"))))
        (let ((res (git-link-tests--capture (git-link-kill))))
          (expect (plist-get res :value) :to-equal "https://h/u/r/blob/main/f.el")
          (expect (plist-get res :kills) :to-equal '("https://h/u/r/blob/main/f.el"))
          (expect (plist-get res :required) :to-equal '(git-link)))
        (expect seen :to-equal '(nil nil)))))
  (it "browses the url with BROWSE?"
    (let ((seen nil) (browsed nil) (major-mode 'emacs-lisp-mode)
          (standard-output #'ignore))
      (cl-letf (((symbol-function 'git-link)
                 (lambda () (interactive)
                   (setq seen git-link-open-in-browser)
                   (git-link--new "https://h/u/r")))
                ((symbol-function 'browse-url) (lambda (u &rest _) (setq browsed u))))
        (git-link-tests--capture (git-link-kill :browse))
        (expect seen :to-be :browse)
        (expect browsed :to-equal "https://h/u/r"))))
  (it "copies the forge topic url in forge topic buffers"
    (let ((major-mode 'forge-topic-mode))
      (cl-letf (((symbol-function 'forge-current-topic) (lambda () 'topic))
                ((symbol-function 'forge-get-url)
                 (lambda (topic) (and (eq topic 'topic) "https://h/u/r/pull/1"))))
        (let ((res (git-link-tests--capture (git-link-kill))))
          (expect (plist-get res :kills) :to-equal '("https://h/u/r/pull/1"))
          (expect (plist-get res :messages) :to-equal '("https://h/u/r/pull/1"))))))
  (it "copies through browse-at-remote in magit buffers"
    ;; like the real one, which returns what kill-new returns
    (let ((major-mode 'magit-status-mode))
      (cl-letf (((symbol-function 'browse-at-remote-kill) (lambda () (kill-new "u") nil)))
        (let ((res (git-link-tests--capture (git-link-kill))))
          (expect (plist-get res :value) :to-equal "u")
          (expect (plist-get res :kills) :to-equal '("u"))
          (expect (plist-get res :messages) :to-equal '("u"))))))
  (it "browses the url with BROWSE? in magit and forge topic buffers"
    (let (browsed)
      (cl-letf (((symbol-function 'browse-url) (lambda (u &rest _) (push u browsed)))
                ((symbol-function 'browse-at-remote-kill) (lambda () (kill-new "u") nil))
                ((symbol-function 'forge-current-topic) (lambda () 'topic))
                ((symbol-function 'forge-get-url) (lambda (_) "https://h/u/r/pull/1?q=%20")))
        (let ((major-mode 'magit-status-mode))
          (git-link-tests--capture (git-link-kill :browse)))
        (let ((major-mode 'forge-topic-mode))
          (git-link-tests--capture (git-link-kill :browse))))
      (expect browsed :to-equal '("https://h/u/r/pull/1?q=%20" "u")))))

(defun git-link-tests--on-branch (branch call)
  "Run CALL in a file on BRANCH of a repo whose main branch is \"main\".
Return the plist of `git-link-tests--capture' with :use-commit added:
the `git-link-use-commit' that git-link saw."
  (let ((seen 'unset) (major-mode 'emacs-lisp-mode) (standard-output #'ignore))
    (cl-letf (((symbol-function 'magit-get-current-branch) (lambda () branch))
              ((symbol-function 'magit-main-branch) (lambda (&optional _) "main"))
              ((symbol-function 'git-link)
               (lambda () (interactive)
                 (setq seen git-link-use-commit)
                 (git-link--new "https://h/u/r/blob/x/f.el"))))
      (let ((res (git-link-tests--capture (funcall call))))
        (append (list :use-commit seen) res)))))

(describe "git-link-kill on the main branch"
  (it "links by commit when called interactively"
    (let ((res (git-link-tests--on-branch
                "main" (lambda () (call-interactively #'git-link-kill)))))
      (expect (plist-get res :use-commit) :to-be t)
      (expect (plist-get res :required) :to-equal '(magit git-link))
      (expect (plist-get res :kills) :to-equal '("https://h/u/r/blob/x/f.el"))))
  (it "links by commit and browses with a prefix argument"
    (let (browsed)
      (cl-letf (((symbol-function 'browse-url) (lambda (u &rest _) (setq browsed u))))
        (expect (plist-get (git-link-tests--on-branch
                            "main" (lambda ()
                                     (let ((current-prefix-arg '(4)))
                                       (call-interactively #'git-link-kill))))
                           :use-commit)
                :to-be t))
      (expect browsed :to-equal "https://h/u/r/blob/x/f.el")))
  (it "links by branch when called from code, as C-c C-o and the symbol links do"
    (cl-letf (((symbol-function 'browse-url) #'ignore))
      (expect (plist-get (git-link-tests--on-branch "main" #'git-link-kill)
                         :use-commit)
              :to-be nil)
      (expect (plist-get (git-link-tests--on-branch
                          "main" (lambda () (git-link-kill :browse)))
                         :use-commit)
              :to-be nil)))
  (it "keeps a git-link-use-commit set by the user"
    (let ((git-link-use-commit t))
      (expect (plist-get (git-link-tests--on-branch
                          "feature" (lambda () (call-interactively #'git-link-kill)))
                         :use-commit)
              :to-be t))))

(defconst git-link-tests--branch-gen
  (gen/fmap (lambda (cs) (apply #'string cs))
            (gen/not-empty (gen/list (gen/elements (string-to-list "main-/.1"))))))

(defun git-link-tests--key-link (main branch command)
  "The link COMMAND copies in a file on BRANCH of a repo whose main is MAIN.
The fake git-link keeps the real one's choice: the commit when
`git-link-use-commit' is set, else the default branch, else BRANCH."
  (let ((major-mode 'emacs-lisp-mode) (standard-output #'ignore))
    (cl-letf (((symbol-function 'magit-get-current-branch) (lambda () branch))
              ((symbol-function 'magit-main-branch) (lambda (&optional _) main))
              ((symbol-function 'git-link)
               (lambda () (interactive)
                 (git-link--new (format "https://h/u/r/blob/%s/f.el"
                                        (if git-link-use-commit
                                            "SHA"
                                          (or git-link-default-branch branch)))))))
      (plist-get (git-link-tests--capture (call-interactively command)) :value))))

(describe "SPC g l l and SPC g l m"
  (it "never copy the same link, and off main SPC g l l links the branch"
    (tc/checking "two keys, two links" 100
        [[main branch] (gen/let [main git-link-tests--branch-gen
                                 branch (gen/one-of [(gen/return main)
                                                     git-link-tests--branch-gen])]
                         (list main branch))]
      (let ((copied (git-link-tests--key-link main branch #'git-link-kill)))
        (expect copied :not :to-equal
                (git-link-tests--key-link main branch #'git-link-main-branch))
        (unless (equal branch main)
          (expect copied :to-equal
                  (format "https://h/u/r/blob/%s/f.el" branch)))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
