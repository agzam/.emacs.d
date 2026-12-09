;;; tests/jira/jira-tests.el --- jira/autoload/jira.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; The module autoloads lean on go-jira internals plus the web-browsing/git
;; module fns, none loadable in the batch tier; each spec stubs only what its
;; branch touches.  `with-fake-feature' neutralises the functions' own
;; (require 'go-jira).
(load-module-file "modules/jira/autoload/jira.el")

(defun jira-tests--no-prompt (&rest _)
  "Fail a command that prompts although a ticket is at point."
  (error "Must not prompt"))

(describe "go-jira-browse-ticket-url"
  (it "activates an already-open browser tab instead of shelling out"
    (with-fake-feature 'go-jira
      (let ((system-type 'darwin)
            activated shelled)
        (cl-letf (((symbol-function 'go-jira--find-exe) (lambda (&rest _) "jira"))
                  ((symbol-function 'go-jira-ticket->url)
                   (lambda (_) "https://jira/browse/SAC-1"))
                  ((symbol-function 'browser-get-tabs)
                   (lambda ()
                     '((:url "https://other"             :windowIndex 1 :tabIndex 1)
                       (:url "https://jira/browse/SAC-1" :windowIndex 2 :tabIndex 3))))
                  ((symbol-function 'browser-activate-tab)
                   (lambda (win tab) (setq activated (list win tab))))
                  ((symbol-function 'shell-command-to-string)
                   (lambda (&rest _) (setq shelled t) "")))
          (go-jira-browse-ticket-url "SAC-1")
          (expect activated :to-equal '(2 3))
          (expect shelled :to-be nil)))))

  (it "shells out to `jira browse' when no tab matches"
    (with-fake-feature 'go-jira
      (let ((system-type 'darwin)
            activated cmd)
        (cl-letf (((symbol-function 'go-jira--find-exe) (lambda (&rest _) "jira"))
                  ((symbol-function 'go-jira-ticket->url)
                   (lambda (_) "https://jira/browse/SAC-9"))
                  ((symbol-function 'browser-get-tabs) (lambda () nil))
                  ((symbol-function 'browser-activate-tab)
                   (lambda (&rest _) (setq activated t)))
                  ((symbol-function 'shell-command-to-string)
                   (lambda (c) (setq cmd c) "")))
          (go-jira-browse-ticket-url "SAC-9")
          (expect activated :to-be nil)
          (expect cmd :to-equal "jira browse SAC-9")))))

  (it "shells out on non-darwin without scraping browser tabs"
    (with-fake-feature 'go-jira
      (let ((system-type 'gnu/linux)
            cmd)
        (cl-letf (((symbol-function 'go-jira--find-exe) (lambda (&rest _) "jira"))
                  ((symbol-function 'go-jira-ticket->url)
                   (lambda (_) "https://jira/browse/SAC-2"))
                  ((symbol-function 'browser-get-tabs)
                   (lambda () (error "must not scrape tabs off-darwin")))
                  ((symbol-function 'shell-command-to-string)
                   (lambda (c) (setq cmd c) "")))
          (go-jira-browse-ticket-url "SAC-2")
          (expect cmd :to-equal "jira browse SAC-2")))))

  (it "requires go-jira before touching its private helpers"
    ;; the private go-jira--find-exe carries no autoload cookie; a cold M-x
    ;; must pull the package in first (the doom.d version void-errored here).
    (let ((required nil))
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (f &optional fn noerr)
                    (when (eq f 'go-jira) (setq required t))
                    (unless (eq f 'go-jira) (funcall real-require f fn noerr))))
                 ((symbol-function 'go-jira--find-exe) (lambda (&rest _) "jira"))
                 ((symbol-function 'go-jira-ticket->url) (lambda (_) "u"))
                 ((symbol-function 'browser-get-tabs) (lambda () nil))
                 ((symbol-function 'shell-command-to-string) (lambda (&rest _) "")))
        (let ((system-type 'darwin))
          (go-jira-browse-ticket-url "SAC-3"))
        (expect required :to-be t)))))

(describe "go-jira-find-pull-requests-on-github"
  (it "searches GitHub for the ticket at point"
    (with-fake-feature 'go-jira
      (let (searched)
        (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                   (lambda (arg) (or arg "SAC-42")))
                  ((symbol-function 'read-string) #'jira-tests--no-prompt)
                  ((symbol-function 'github-topics-find-prs)
                   (lambda (tkt) (setq searched tkt))))
          (go-jira-find-pull-requests-on-github)
          (expect searched :to-equal "SAC-42")))))

  (it "prompts when no ticket is resolvable"
    (with-fake-feature 'go-jira
      (let (searched)
        (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                   (lambda (_) nil))
                  ((symbol-function 'read-string) (lambda (&rest _) "SAC-7"))
                  ((symbol-function 'github-topics-find-prs)
                   (lambda (tkt) (setq searched tkt))))
          (go-jira-find-pull-requests-on-github)
          (expect searched :to-equal "SAC-7"))))))

(describe "go-jira-search-slack-threads"
  (it "searches Slack for the ticket at point"
    (with-fake-feature 'go-jira
      (let (searched)
        (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                   (lambda (arg) (or arg "SAC-42")))
                  ((symbol-function 'read-string) #'jira-tests--no-prompt)
                  ((symbol-function 'slacko-search)
                   (lambda (tkt &optional _host) (setq searched tkt))))
          (go-jira-search-slack-threads)
          (expect searched :to-equal "SAC-42")))))

  (it "prompts when no ticket is resolvable"
    (with-fake-feature 'go-jira
      (let (searched)
        (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                   (lambda (_) nil))
                  ((symbol-function 'read-string) (lambda (&rest _) "SAC-7"))
                  ((symbol-function 'slacko-search)
                   (lambda (tkt &optional _host) (setq searched tkt))))
          (go-jira-search-slack-threads)
          (expect searched :to-equal "SAC-7"))))))

(describe "go-jira--autopilot-command"
  (it "queues the ticket with the script, marked as sent from emacs"
    (let ((go-jira-autopilot-script "/x/autopilot.bb"))
      (expect (go-jira--autopilot-command "SAC-1" nil nil)
              :to-equal '("bb" "/x/autopilot.bb" "submit" "SAC-1" "--by" "emacs"))))

  (it "adds the repo and the force flag when given"
    (let ((go-jira-autopilot-script "/x/autopilot.bb"))
      (expect (go-jira--autopilot-command "SAC-1" "qlik-trial/repo-a" t)
              :to-equal '("bb" "/x/autopilot.bb" "submit" "SAC-1" "--by" "emacs"
                          "--repo" "qlik-trial/repo-a" "--force")))))

(describe "go-jira--autopilot-repos"
  (it "lists the directories of each root as org/name and skips plain files"
    (let* ((root (make-temp-file "autopilot-org" t))
           (go-jira-autopilot-repo-roots (list root)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "repo-a" root))
            (write-region "" nil (expand-file-name "notes.md" root))
            (expect (go-jira--autopilot-repos)
                    :to-equal (list (concat (file-name-nondirectory root) "/repo-a"))))
        (delete-directory root t)))))

(describe "go-jira-autopilot-submit"
  (it "starts the submit command with the chosen repo"
    (with-fake-feature 'go-jira
      (let (started)
        (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                   (lambda (_) "SAC-1"))
                  ((symbol-function 'read-string) #'jira-tests--no-prompt)
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) "qlik-trial/repo-a"))
                  ((symbol-function 'make-process)
                   (lambda (&rest args) (setq started (plist-get args :command)))))
          (go-jira-autopilot-submit)
          (expect (last started 2) :to-equal '("--repo" "qlik-trial/repo-a"))))))

  (it "leaves the repo out when the choice is to guess"
    (with-fake-feature 'go-jira
      (let (started)
        (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                   (lambda (_) "SAC-1"))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) go-jira--autopilot-guess))
                  ((symbol-function 'make-process)
                   (lambda (&rest args) (setq started (plist-get args :command)))))
          (go-jira-autopilot-submit)
          (expect (member "--repo" started) :to-be nil))))))

(defun jira-tests--requires-go-jira (fn)
  "Call FN with `require' spied on; return non-nil when it required go-jira."
  (let ((required nil))
    (cl-letf* ((real-require (symbol-function 'require))
               ((symbol-function 'require)
                (lambda (f &optional file noerr)
                  (if (eq f 'go-jira)
                      (setq required t)
                    (funcall real-require f file noerr)))))
      (funcall fn))
    required))

(describe "jira ticket commands"
  (it "require go-jira and prompt with their own question"
    (dolist (case '((go-jira-find-pull-requests-on-github github-topics-find-prs
                     "Gimme the JIRA ticket to search: ")
                    (go-jira-search-slack-threads slacko-search
                     "Gimme the JIRA ticket to search: ")))
      (pcase-let ((`(,command ,target ,question) case))
        (let (prompt searched)
          (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
                     (lambda (_) nil))
                    ((symbol-function 'read-string)
                     (lambda (p &rest _) (setq prompt p) "SAC-5"))
                    ((symbol-function target)
                     (lambda (tkt &rest _) (setq searched tkt))))
            (expect (jira-tests--requires-go-jira command) :to-be t)
            (expect prompt :to-equal question)
            (expect searched :to-equal "SAC-5")))))))

(defun jira-tests--submit (&optional live)
  "Run `go-jira-autopilot-submit' on stubs; return a plist of what it did.
LIVE is what the stubbed `process-live-p' answers when the sentinel runs."
  (let (prompt read-args process-args messages)
    (cl-letf (((symbol-function 'go-jira--ticket-arg-or-ticket-at-point)
               (lambda (_) nil))
              ((symbol-function 'read-string)
               (lambda (p &rest _) (setq prompt p) "SAC-1"))
              ((symbol-function 'go-jira--autopilot-repos)
               (lambda () '("org/repo-a")))
              ((symbol-function 'completing-read)
               (lambda (&rest args) (setq read-args args) "org/repo-a"))
              ((symbol-function 'make-process)
               (lambda (&rest args) (setq process-args args) 'proc))
              ((symbol-function 'process-live-p) (lambda (_) live))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (let* ((required (jira-tests--requires-go-jira #'go-jira-autopilot-submit))
             (buffer (plist-get process-args :buffer))
             (buffer-name (buffer-name buffer)))
        (with-current-buffer buffer (insert "  queued SAC-1\n"))
        (funcall (plist-get process-args :sentinel) 'proc "finished\n")
        (prog1 (list :required required :prompt prompt :read-args read-args
                     :process process-args :messages messages
                     :buffer-name buffer-name
                     :buffer-live (buffer-live-p buffer))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(describe "go-jira-autopilot-submit process"
  (it "requires go-jira and prompts for the ticket and the repo"
    (let ((run (jira-tests--submit)))
      (expect (plist-get run :required) :to-be t)
      (expect (plist-get run :prompt) :to-equal "Gimme the JIRA ticket to analyze: ")
      (expect (plist-get run :read-args) :to-equal
              (list "Repo for SAC-1: " (list go-jira--autopilot-guess "org/repo-a")
                    nil t nil nil go-jira--autopilot-guess))))

  (it "names the process after the ticket and keeps it out of exit queries"
    (let* ((run (jira-tests--submit))
           (process (plist-get run :process)))
      (expect (plist-get process :name) :to-equal "autopilot-submit-SAC-1")
      (expect (plist-get process :noquery) :to-be t)
      (expect (plist-get run :buffer-name) :to-match "\\` \\*autopilot-submit\\*")))

  (it "reports the trimmed output and kills its buffer once the process ends"
    (let ((run (jira-tests--submit nil)))
      (expect (plist-get run :messages) :to-equal '("autopilot SAC-1: queued SAC-1"))
      (expect (plist-get run :buffer-live) :to-be nil)))

  (it "stays quiet while the process lives"
    (let ((run (jira-tests--submit t)))
      (expect (plist-get run :messages) :to-be nil)
      (expect (plist-get run :buffer-live) :to-be t))))

(provide 'jira-tests)
;;; tests/jira/jira-tests.el ends here
