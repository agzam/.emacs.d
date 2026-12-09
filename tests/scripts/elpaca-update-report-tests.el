;;; tests/scripts/elpaca-update-report-tests.el --- update audit-trail specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

(load-module-file "scripts/elpaca-update-report.el")

;; In the buttercup sandbox Elpaca itself is not installed, so the struct
;; accessors the block helper reaches for are void.  Give them inert stubs the
;; specs override via `cl-letf' (whose getter would otherwise choke on a void
;; function cell).
(unless (fboundp 'elpaca<-source-dir) (defun elpaca<-source-dir (_e) nil))
(unless (fboundp 'elpaca--url) (defun elpaca--url (_e) nil))
(unless (fboundp 'elpaca<-id) (defun elpaca<-id (_e) nil))
(unless (fboundp 'elpaca<-current-step) (defun elpaca<-current-step (_e) nil))
(unless (fboundp 'elpaca<-status) (defun elpaca<-status (_e) nil))

(defmacro elpaca-update-report-tests--with-queue (queue &rest body)
  "Run BODY with `elpaca--queued' answering QUEUE, leaving it unbound after."
  (declare (indent 1))
  `(let ((bound (fboundp 'elpaca--queued)))
     (unwind-protect
         (cl-letf (((symbol-function 'elpaca--queued) (lambda () ,queue)))
           ,@body)
       (unless bound (fmakunbound 'elpaca--queued)))))

(defun elpaca-update-report-tests--fake-clone (head &optional files)
  "Make a temp dir whose .git/HEAD holds HEAD, plus FILES, an alist (NAME . TEXT)."
  (let ((dir (file-name-as-directory (file-truename (make-temp-file "eur-fake" t)))))
    (make-directory (expand-file-name ".git" dir))
    (write-region head nil (expand-file-name ".git/HEAD" dir) nil 'silent)
    (pcase-dolist (`(,name . ,text) files)
      (write-region text nil (expand-file-name name (expand-file-name ".git" dir)) nil 'silent))
    dir))

(defun elpaca-update-report-tests--slurp (file)
  "FILE's contents."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun elpaca-update-report-tests--session (name char n)
  "A persistent-log session NAME with a body of N CHARs: 29 + N bytes for a two-char NAME."
  (concat "===== update session " name " [x]\n" (make-string n char) "\n"))

(defun elpaca-update-report-tests--git (dir &rest args)
  "Run git ARGS in DIR, discarding output."
  (let ((default-directory (file-name-as-directory dir)))
    (apply #'call-process "git" nil nil nil args)))

(defun elpaca-update-report-tests--repo (subjects)
  "Create a temp git repo with one commit per string in SUBJECTS.
Return a plist (:dir DIR :revs (SHA...)) with revs oldest-first."
  (let ((dir (make-temp-file "eur-spec" t))
        (n 0))
    (elpaca-update-report-tests--git dir "init" "-q")
    (elpaca-update-report-tests--git dir "config" "user.email" "t@example.com")
    (elpaca-update-report-tests--git dir "config" "user.name" "Tester")
    (elpaca-update-report-tests--git dir "config" "commit.gpgsign" "false")
    (dolist (s subjects)
      (write-region (format "%d\n" (cl-incf n)) nil (expand-file-name "f" dir))
      (elpaca-update-report-tests--git dir "add" "-A")
      (elpaca-update-report-tests--git dir "commit" "-q" "-m" s))
    (list :dir dir
          :revs (with-temp-buffer
                  (let ((default-directory (file-name-as-directory dir)))
                    (call-process "git" nil t nil "--no-pager" "log"
                                  "--pretty=%H" "--reverse"))
                  (split-string (buffer-string) "\n" t)))))

(describe "elpaca-update-report--compare-url"
  (it "uses the GitHub/Gitea compare form"
    (expect (elpaca-update-report--compare-url "https://github.com/a/b" "o" "n")
            :to-equal "https://github.com/a/b/compare/o...n")
    (expect (elpaca-update-report--compare-url "https://codeberg.org/a/b" "o" "n")
            :to-equal "https://codeberg.org/a/b/compare/o...n"))
  (it "nests GitLab compares under /-/"
    (expect (elpaca-update-report--compare-url "https://gitlab.com/a/b" "o" "n")
            :to-equal "https://gitlab.com/a/b/-/compare/o...n"))
  (it "falls back to the bare repo URL for an unknown forge"
    (expect (elpaca-update-report--compare-url "https://git.sr.ht/~a/b" "o" "n")
            :to-equal "https://git.sr.ht/~a/b"))
  (it "returns nil without a URL"
    (expect (elpaca-update-report--compare-url nil "o" "n") :to-be nil)))

(describe "elpaca-update-report-log-limit"
  (it "defaults to 20 when unset"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT" process-environment)))
      (expect (elpaca-update-report-log-limit) :to-equal 20)))
  (it "honors the env override"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=5" process-environment)))
      (expect (elpaca-update-report-log-limit) :to-equal 5)))
  (it "clamps a negative limit to 0 (unlimited)"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=-3" process-environment)))
      (expect (elpaca-update-report-log-limit) :to-equal 0))))

(describe "elpaca-update-report--git"
  (it "returns nil for a non-existent directory"
    (expect (elpaca-update-report--git "/no/such/dir" "rev-parse" "HEAD") :to-be nil))
  (it "runs git in a real repo"
    (let* ((repo (elpaca-update-report-tests--repo '("only")))
           (dir (plist-get repo :dir)))
      (unwind-protect
          (expect (elpaca-update-report--git dir "rev-parse" "HEAD")
                  :to-equal (car (last (plist-get repo :revs))))
        (delete-directory dir t)))))

(describe "elpaca-update-report--paint"
  (it "wraps in an SGR pair when color is on"
    (let ((elpaca-update-report-color t))
      (expect (elpaca-update-report--paint "33" "abc")
              :to-equal (concat (string 27) "[33mabc" (string 27) "[0m"))))
  (it "returns the string unchanged when color is off"
    (let ((elpaca-update-report-color nil))
      (expect (elpaca-update-report--paint "33" "abc") :to-equal "abc")))
  (it "leaves an empty string alone even with color on"
    (let ((elpaca-update-report-color t))
      (expect (elpaca-update-report--paint "33" "") :to-equal ""))))

(describe "elpaca-update-report--head"
  (it "matches git rev-parse for a plain clone"
    (let* ((repo (elpaca-update-report-tests--repo '("a" "b")))
           (dir (plist-get repo :dir)))
      (unwind-protect
          (expect (elpaca-update-report--head dir)
                  :to-equal (elpaca-update-report--git dir "rev-parse" "HEAD"))
        (delete-directory dir t))))
  (it "reads a detached HEAD"
    (let* ((repo (elpaca-update-report-tests--repo '("a" "b")))
           (dir (plist-get repo :dir))
           (first (car (plist-get repo :revs))))
      (unwind-protect
          (progn
            (elpaca-update-report-tests--git dir "checkout" "-q" first)
            (expect (elpaca-update-report--head dir) :to-equal first))
        (delete-directory dir t))))
  (it "resolves a packed ref with the loose copy gone"
    (let* ((repo (elpaca-update-report-tests--repo '("a")))
           (dir (plist-get repo :dir))
           (sha (car (plist-get repo :revs))))
      (unwind-protect
          (progn
            (elpaca-update-report-tests--git dir "pack-refs" "--all")
            (let ((heads (expand-file-name ".git/refs/heads" dir)))
              (when (file-directory-p heads) (delete-directory heads t)))
            (expect (elpaca-update-report--head dir) :to-equal sha))
        (delete-directory dir t))))
  (it "returns nil outside a git repo root (e.g. an in-tree local package)"
    (let ((dir (make-temp-file "eur-bare" t)))
      (unwind-protect
          (expect (elpaca-update-report--head dir) :to-be nil)
        (delete-directory dir t)))))

(describe "elpaca-update-report--render"
  (let (dir revs)
    (before-each
      (let ((repo (elpaca-update-report-tests--repo
                   '("add one" "add two" "add three" "add four"))))
        (setq dir (plist-get repo :dir) revs (plist-get repo :revs))))
    (after-each (delete-directory dir t))

    (it "lists commits newest-first with a compare link"
      (let ((out (elpaca-update-report--render
                  dir "https://github.com/a/b" (nth 0 revs) (nth 3 revs))))
        (expect out :to-match "3 commits")
        (expect out :to-match "github.com/a/b/compare/")
        (expect out :to-match "add four")
        (expect out :to-match "add two")
        (expect (< (string-match-p "add four" out) (string-match-p "add two" out))
                :to-be-truthy)))

    (it "caps the list and notes the remainder"
      (let* ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=2" process-environment))
             (out (elpaca-update-report--render
                   dir "https://github.com/a/b" (nth 0 revs) (nth 3 revs))))
        (expect out :to-match "add four")
        (expect out :to-match "1 more")
        (expect out :not :to-match "add two")))

    (it "labels a pinned rollback"
      (let ((out (elpaca-update-report--render
                  dir "https://github.com/a/b" (nth 3 revs) (nth 0 revs))))
        (expect out :to-match "rolled back 3 commits")))

    (it "returns nil when HEAD did not move"
      (expect (elpaca-update-report--render
               dir "https://github.com/a/b" (nth 0 revs) (nth 0 revs))
              :to-be nil))

    (it "omits the compare line without a URL"
      (let ((out (elpaca-update-report--render dir nil (nth 0 revs) (nth 3 revs))))
        (expect out :not :to-match "compare/")
        (expect out :to-match "add four")))

    (it "wraps shas in SGR escapes when color is on"
      (let* ((elpaca-update-report-color t)
             (out (elpaca-update-report--render
                   dir "https://github.com/a/b" (nth 0 revs) (nth 3 revs))))
        (expect out :to-match (concat (string 27) "\\[33m")) ; yellow sha
        (expect out :to-match "add four")))                  ; subject stays literal

    (it "emits no escapes when color is off"
      (let ((elpaca-update-report-color nil))
        (expect (elpaca-update-report--render
                 dir "https://github.com/a/b" (nth 0 revs) (nth 3 revs))
                :not :to-match (string 27))))))

(describe "elpaca-update-report-block"
  (let (dir revs)
    (before-each
      (let ((repo (elpaca-update-report-tests--repo '("first" "second"))))
        (setq dir (plist-get repo :dir) revs (plist-get repo :revs))))
    (after-each (delete-directory dir t))

    (it "renders the block for a package whose HEAD moved"
      (let ((snapshot (make-hash-table :test 'equal)))
        (puthash dir (nth 0 revs) snapshot)
        (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) dir))
                  ((symbol-function 'elpaca--url) (lambda (_e) "https://github.com/a/b")))
          (let ((out (elpaca-update-report-block 'fake snapshot)))
            (expect out :to-match "1 commit")
            (expect out :to-match "github.com/a/b/compare/")
            (expect out :to-match "second")))))

    (it "returns nil when the repo is absent from the snapshot"
      (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) dir)))
        (expect (elpaca-update-report-block 'fake (make-hash-table :test 'equal))
                :to-be nil)))))

(describe "elpaca-update-report-block-once"
  (let (dir revs)
    (before-each
      (let ((repo (elpaca-update-report-tests--repo '("first" "second"))))
        (setq dir (plist-get repo :dir) revs (plist-get repo :revs))))
    (after-each (delete-directory dir t))

    (it "renders a moved package once, then dedups its source dir"
      (let ((snapshot (make-hash-table :test 'equal))
            (seen (make-hash-table :test 'equal)))
        (puthash dir (nth 0 revs) snapshot)
        (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) dir))
                  ((symbol-function 'elpaca--url) (lambda (_e) nil)))
          (expect (elpaca-update-report-block-once 'pkg snapshot seen)
                  :to-match "1 commit")
          ;; second package from the same repo: the extension case
          (expect (elpaca-update-report-block-once 'pkg-extras snapshot seen)
                  :to-be nil))))

    (it "does not mark a dir seen when its HEAD did not move"
      (let ((snapshot (make-hash-table :test 'equal))
            (seen (make-hash-table :test 'equal)))
        (puthash dir (nth 1 revs) snapshot)
        (cl-letf (((symbol-function 'elpaca<-source-dir) (lambda (_e) dir))
                  ((symbol-function 'elpaca--url) (lambda (_e) nil)))
          (expect (elpaca-update-report-block-once 'pkg snapshot seen) :to-be nil)
          (expect (gethash dir seen) :to-be nil))))

    (it "tolerates a nil snapshot (update aborted before its baseline)"
      (expect (elpaca-update-report-block-once
               'pkg nil (make-hash-table :test 'equal))
              :to-be nil))))

(describe "elpaca-update-report pulled-line batcher"
  (it "collects names into a single pulled: line on flush"
    (let ((b (elpaca-update-report-batcher 72)) out)
      (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
        (elpaca-update-report-note b emit "aa")
        (elpaca-update-report-note b emit "bb")
        (expect out :to-be nil)               ; buffered, nothing emitted yet
        (elpaca-update-report-flush b emit)
        (expect out :to-equal '("pulled: aa, bb")))))

  (it "auto-flushes once a line would overflow the width"
    (let ((b (elpaca-update-report-batcher 12)) out)
      (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
        (elpaca-update-report-note b emit "aaaa")
        (elpaca-update-report-note b emit "bbbb") ; overflow: flush aaaa, buffer bbbb
        (elpaca-update-report-flush b emit)
        (expect (nreverse out) :to-equal '("pulled: aaaa" "pulled: bbbb")))))

  (it "flushing an empty batcher emits nothing"
    (let ((b (elpaca-update-report-batcher)) (n 0))
      (elpaca-update-report-flush b (lambda (&rest _) (cl-incf n)))
      (expect n :to-equal 0))))

(describe "elpaca-update-report-flush-stale"
  (it "flushes pending names once the silence passes the interval"
    (let ((b (elpaca-update-report-batcher)) out)
      (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
        (elpaca-update-report-note b emit "aa")
        (elpaca-update-report-flush-stale b emit 100.0 2 103.0)
        (expect out :to-equal '("pulled: aa")))))

  (it "stays quiet while output is still fresh"
    (let ((b (elpaca-update-report-batcher)) out)
      (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
        (elpaca-update-report-note b emit "aa")
        (elpaca-update-report-flush-stale b emit 100.0 2 101.0)
        (expect out :to-be nil)
        (expect (car b) :to-equal '("aa")))))

  (it "does nothing for an empty batcher however long the silence"
    (let ((b (elpaca-update-report-batcher)) (n 0))
      (elpaca-update-report-flush-stale b (lambda (&rest _) (cl-incf n)) 100.0 2 999.0)
      (expect n :to-equal 0))))

(describe "elpaca-update-report-format-pending"
  (it "renders id=status pairs joined by commas"
    (expect (elpaca-update-report-format-pending '((a . queued) (b . building)))
            :to-equal "a=queued, b=building"))
  (it "caps the list and counts the remainder"
    (expect (elpaca-update-report-format-pending '((a . x) (b . x) (c . x)) 2)
            :to-equal "a=x, b=x, … +1 more"))
  (it "is empty for no pending work"
    (expect (elpaca-update-report-format-pending nil) :to-equal "")))

(describe "elpaca-update-report-log-file"
  (it "defaults to /tmp/elpaca-update.log when unset"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_FILE" process-environment)))
      (expect (elpaca-update-report-log-file) :to-equal "/tmp/elpaca-update.log")))
  (it "treats an empty value as disabled"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_FILE=" process-environment)))
      (expect (elpaca-update-report-log-file) :to-be nil)))
  (it "honors an explicit path"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_FILE=/x/y.log" process-environment)))
      (expect (elpaca-update-report-log-file) :to-equal "/x/y.log"))))

(describe "elpaca-update-report-log-max-bytes"
  (it "defaults to 2 MiB when unset"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_MAX_BYTES" process-environment)))
      (expect (elpaca-update-report-log-max-bytes) :to-equal (* 2 1024 1024))))
  (it "honors the env override"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_MAX_BYTES=4096" process-environment)))
      (expect (elpaca-update-report-log-max-bytes) :to-equal 4096)))
  (it "clamps a negative cap to 0 (grow forever)"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_MAX_BYTES=-1" process-environment)))
      (expect (elpaca-update-report-log-max-bytes) :to-equal 0))))

(describe "elpaca-update-report-heartbeat-line"
  (it "stays quiet while still within the silence interval"
    (expect (elpaca-update-report-heartbeat-line '((a . building)) 100.0 10 105.0)
            :to-be nil))
  (it "reports pending work once silent past the interval"
    (expect (elpaca-update-report-heartbeat-line
             '((a . building) (b . cloning)) 100.0 10 112.0)
            :to-equal "still working (12s, 2 pending): a=building, b=cloning"))
  (it "returns nil when nothing is pending, however long the silence"
    (expect (elpaca-update-report-heartbeat-line nil 100.0 10 9999.0) :to-be nil)))

(describe "elpaca-update-report-failure-reason"
  ;; Events arrive newest first, the way elpaca keeps its log.
  (it "prefers git's fatal line over the notes that only point at it"
    (expect (elpaca-update-report-failure-reason
             '((info . "Subprocess error (see previous log entries)")
               (output . "fatal: unable to access 'https://x/': Could not resolve host: x")
               (info . "$git fetch --all -v")
               (info . "Fetching remotes")))
            :to-equal "fatal: unable to access 'https://x/': Could not resolve host: x"))
  (it "skips the hint lines that follow a fatal one"
    (expect (elpaca-update-report-failure-reason
             '((info . "Merge failed")
               (output . "fatal: Not possible to fast-forward, aborting.")
               (output . "hint: git rebase")
               (output . "hint: Diverging branches can't be fast-forwarded")))
            :to-equal "fatal: Not possible to fast-forward, aborting."))
  (it "matches a byte-compiler error line, whatever its case and prefix"
    (expect (elpaca-update-report-failure-reason
             '((info . "Subprocess error (see previous log entries)")
               (output . "Done compiling")
               (output . "foo.el:12:3: Error: Symbol's value as variable is void: bar")
               (output . "Compiling foo.el")))
            :to-equal "foo.el:12:3: Error: Symbol's value as variable is void: bar"))
  (it "falls back to the newest subprocess line without a flagged one"
    (expect (elpaca-update-report-failure-reason
             '((info . "Subprocess error (see previous log entries)")
               (output . "Permission denied (publickey).")
               (output . "Cloning into 'x'...")))
            :to-equal "Permission denied (publickey)."))
  (it "falls back to the newest note when nothing was output"
    (expect (elpaca-update-report-failure-reason
             '((info . "failed dependency: cider") (info . "Queued")))
            :to-equal "failed dependency: cider"))
  (it "is nil for an empty log"
    (expect (elpaca-update-report-failure-reason nil) :to-be nil)))

(describe "elpaca-update-report-failed-line"
  (it "names the package, its failing step and the reason"
    (cl-letf (((symbol-function 'elpaca<-id) (lambda (_e) 'paredit))
              ((symbol-function 'elpaca<-current-step) (lambda (_e) 'elpaca-git--fetch))
              ((symbol-function 'elpaca-update-report-package-events)
               (lambda (_id) '((output . "fatal: Could not resolve host: paredit.org")))))
      (let ((elpaca-update-report-color nil))
        (expect (elpaca-update-report-failed-line 'e)
                :to-equal "failed: paredit at elpaca-git--fetch: fatal: Could not resolve host: paredit.org"))))
  (it "omits the step and reason it does not have"
    ;; a step that is a closure (elpaca's initial-fetch lambdas) has no name
    (cl-letf (((symbol-function 'elpaca<-id) (lambda (_e) 'foo))
              ((symbol-function 'elpaca<-current-step) (lambda (_e) (lambda (_e) nil)))
              ((symbol-function 'elpaca-update-report-package-events) (lambda (_id) nil)))
      (let ((elpaca-update-report-color nil))
        (expect (elpaca-update-report-failed-line 'e) :to-equal "failed: foo"))))
  (it "paints the whole line red when color is on"
    (cl-letf (((symbol-function 'elpaca<-id) (lambda (_e) 'foo))
              ((symbol-function 'elpaca<-current-step) (lambda (_e) nil))
              ((symbol-function 'elpaca-update-report-package-events) (lambda (_id) nil)))
      (let ((elpaca-update-report-color t))
        (expect (elpaca-update-report-failed-line 'e)
                :to-equal (concat (string 27) "[31mfailed: foo" (string 27) "[0m"))))))

(describe "elpaca-update-report-package-events"
  (it "is nil when elpaca's event log is not around"
    (expect (fboundp 'elpaca-event-log) :to-be nil)
    (expect (elpaca-update-report-package-events 'foo) :to-be nil))
  (it "reads output and info payloads newest first, trimmed"
    (cl-letf (((symbol-function 'elpaca-event-log)
               (lambda (_id) '((:output "  fatal: boom") (:info "Merging updates") (:tick t))))
              ((symbol-function 'elpaca-event<-payload) #'identity))
      (expect (elpaca-update-report-package-events 'foo)
              :to-equal '((output . "fatal: boom") (info . "Merging updates"))))))

(describe "elpaca-update-report-progress"
  (it "streams to stderr, bypassing the block-buffered stdout"
    ;; --batch buffers stdout unless it's a TTY, so progress must go to the
    ;; unbuffered stderr stream instead - and never leak onto stdout.
    (let ((captured "")
          (stdout (generate-new-buffer " *stdout*")))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'external-debugging-output)
                       (lambda (ch) (setq captured (concat captured (char-to-string ch))))))
              (let ((standard-output stdout))
                (elpaca-update-report-progress "still working: foo")))
            (expect captured :to-equal "still working: foo\n")
            (expect (with-current-buffer stdout (buffer-string)) :to-equal ""))
        (kill-buffer stdout)))))

(describe "elpaca-update-report-tee"
  (it "appends a line, stripping ANSI color"
    (let ((f (make-temp-file "eur-tee")))
      (unwind-protect
          (progn
            (elpaca-update-report-tee f (concat (string 27) "[33mabc" (string 27) "[0m"))
            (elpaca-update-report-tee f "plain")
            (expect (with-temp-buffer (insert-file-contents f) (buffer-string))
                    :to-equal "abc\nplain\n"))
        (delete-file f))))
  (it "is a no-op for a nil file"
    (expect (elpaca-update-report-tee nil "x") :to-be nil))
  (it "never signals when the target is unwritable"
    (expect (elpaca-update-report-tee "/no/such/dir/x.log" "x") :to-be nil)))

(describe "elpaca-update-report-open-session"
  (it "appends a labelled session header and returns the file"
    (let* ((f (make-temp-file "eur-session"))
           (process-environment
            (append (list (concat "ELPACA_UPDATE_LOG_FILE=" f)
                          "ELPACA_UPDATE_LOG_MAX_BYTES=0")
                    process-environment)))
      (unwind-protect
          (progn
            (expect (elpaca-update-report-open-session "live") :to-equal f)
            (expect (with-temp-buffer (insert-file-contents f) (buffer-string))
                    :to-match "^===== update session .* \\[live\\]$"))
        (delete-file f))))
  (it "returns nil when persistence is disabled"
    (let ((process-environment (cons "ELPACA_UPDATE_LOG_FILE=" process-environment)))
      (expect (elpaca-update-report-open-session "live") :to-be nil))))

(describe "elpaca-update-report--trim-log"
  (it "drops whole oldest sessions to fit under max, keeping the newest"
    (let ((f (make-temp-file "eur-trim")))
      (unwind-protect
          (progn
            (with-temp-buffer
              (insert "===== update session S1 [x]\n" (make-string 200 ?a) "\n")
              (insert "===== update session S2 [x]\n" (make-string 200 ?b) "\n")
              (insert "===== update session S3 [x]\n" (make-string 200 ?c) "\n")
              (write-region (point-min) (point-max) f nil 'silent))
            (elpaca-update-report--trim-log f 300)
            (let ((out (with-temp-buffer (insert-file-contents f) (buffer-string))))
              (expect out :to-match "\\`===== \\[older sessions trimmed")
              (expect out :to-match "S3")
              (expect out :not :to-match "S1")
              (expect out :not :to-match "S2")
              (expect out :to-match "^===== update session S")))
        (delete-file f))))
  (it "leaves a single oversized session intact (a session is atomic)"
    (let ((f (make-temp-file "eur-trim1")))
      (unwind-protect
          (progn
            (with-temp-buffer
              (insert "===== update session S1 [x]\n" (make-string 500 ?a) "\n")
              (write-region (point-min) (point-max) f nil 'silent))
            (elpaca-update-report--trim-log f 100)
            (expect (with-temp-buffer (insert-file-contents f) (buffer-string))
                    :to-match "S1"))
        (delete-file f))))
  (it "is a no-op when max is 0 (grow forever)"
    (let ((f (make-temp-file "eur-trim0")))
      (unwind-protect
          (progn
            (write-region "big\n" nil f nil 'silent)
            (elpaca-update-report--trim-log f 0)
            (expect (with-temp-buffer (insert-file-contents f) (buffer-string))
                    :to-equal "big\n"))
        (delete-file f)))))

(describe "elpaca-update-report--head on hand-made .git dirs"
  (it "matches the whole ref name in packed-refs"
    (let ((dir (elpaca-update-report-tests--fake-clone
                "ref: refs/heads/main\n"
                '(("packed-refs" . "# pack-refs\naaaa refs/heads/main-old\nbbbb refs/heads/main\n")))))
      (unwind-protect
          (expect (elpaca-update-report--head dir) :to-equal "bbbb")
        (delete-directory dir t))))
  (it "is nil for a ref neither loose nor packed"
    (let ((dir (elpaca-update-report-tests--fake-clone
                "ref: refs/heads/none\n" '(("packed-refs" . "aaaa refs/heads/main\n")))))
      (unwind-protect
          (expect (elpaca-update-report--head dir) :to-be nil)
        (delete-directory dir t)))))

(describe "elpaca-update-report-snapshot"
  (it "maps each queued package's source dir to its HEAD, once per dir"
    (let ((one (elpaca-update-report-tests--fake-clone "1111\n"))
          (two (elpaca-update-report-tests--fake-clone "2222\n"))
          (bare (file-truename (make-temp-file "eur-bare" t))))
      (unwind-protect
          (elpaca-update-report-tests--with-queue
              '((a . ea) (a-extras . eb) (b . ec) (local . ed) (odd . ee))
            (cl-letf (((symbol-function 'elpaca<-source-dir)
                       (lambda (e)
                         (pcase e
                           ((or 'ea 'eb) one) ('ec two) ('ed bare)
                           (_ (error "No source dir"))))))
              (let ((snapshot (elpaca-update-report-snapshot)))
                (expect (hash-table-count snapshot) :to-equal 2)
                (expect (gethash one snapshot) :to-equal "1111")
                (expect (gethash two snapshot) :to-equal "2222"))))
        (dolist (dir (list one two bare)) (delete-directory dir t))))))

(describe "elpaca-update-report--url"
  (it "returns elpaca's URL for the package"
    (cl-letf (((symbol-function 'elpaca--url) (lambda (e) (and (eq e 'e) "https://x/y"))))
      (expect (elpaca-update-report--url 'e) :to-equal "https://x/y")))
  (it "is nil for a recipe elpaca has no URL for"
    (cl-letf (((symbol-function 'elpaca--url) (lambda (_e) (error "Not a git recipe"))))
      (expect (elpaca-update-report--url 'e) :to-be nil))))

(describe "elpaca-update-report--render exact output"
  (let (dir revs)
    (before-each
      (let ((repo (elpaca-update-report-tests--repo
                   '("add one" "add two" "add three" "add four"))))
        (setq dir (plist-get repo :dir) revs (plist-get repo :revs))))
    (after-each (delete-directory dir t))

    (it "prints the range, the commits and the remainder, one per line"
      (let* ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=2" process-environment))
             (elpaca-update-report-color nil)
             (old (nth 0 revs)) (new (nth 3 revs)))
        (expect (elpaca-update-report--render dir "https://github.com/a/b" old new)
                :to-match
                (concat "\\`    " (substring old 0 8) "\\.\\." (substring new 0 8)
                        "  3 commits  https://github\\.com/a/b/compare/" old "\\.\\.\\." new "\n"
                        "      [0-9a-f]+ add four ([^)\n]+)\n"
                        "      [0-9a-f]+ add three ([^)\n]+)\n"
                        "      … 1 more\\'"))))

    (it "lists every commit when the limit is 0, with no URL and no remainder"
      (let* ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=0" process-environment))
             (elpaca-update-report-color nil)
             (old (nth 0 revs)) (new (nth 3 revs)))
        (expect (elpaca-update-report--render dir nil old new)
                :to-match
                (concat "\\`    " (substring old 0 8) "\\.\\." (substring new 0 8) "  3 commits\n"
                        "      [0-9a-f]+ add four ([^)\n]+)\n"
                        "      [0-9a-f]+ add three ([^)\n]+)\n"
                        "      [0-9a-f]+ add two ([^)\n]+)\\'"))))

    (it "shows one commit under a limit of 1"
      (let* ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=1" process-environment))
             (elpaca-update-report-color nil)
             (old (nth 0 revs)) (new (nth 3 revs)))
        (expect (elpaca-update-report--render dir nil old new)
                :to-match
                (concat "\\`    " (substring old 0 8) "\\.\\." (substring new 0 8) "  3 commits\n"
                        "      [0-9a-f]+ add four ([^)\n]+)\n"
                        "      … 2 more\\'"))))

    (it "says 1 commit, without a remainder line, when all of one commit shows"
      (let* ((process-environment (cons "ELPACA_UPDATE_LOG_LIMIT=1" process-environment))
             (elpaca-update-report-color nil)
             (old (nth 2 revs)) (new (nth 3 revs)))
        (expect (elpaca-update-report--render dir nil old new "")
                :to-match
                (concat "\\`" (substring old 0 8) "\\.\\." (substring new 0 8) "  1 commit\n"
                        "  [0-9a-f]+ add four ([^)\n]+)\\'"))))

    (it "paints the range and lets git paint each commit when color is on"
      (let* ((elpaca-update-report-color t)
             (old (nth 0 revs)) (new (nth 3 revs))
             (lines (split-string (elpaca-update-report--render dir nil old new) "\n")))
        (expect (car lines)
                :to-equal (concat "    " (string 27) "[33m" (substring old 0 8) ".."
                                  (substring new 0 8) (string 27) "[0m  3 commits"))
        (expect (cadr lines) :to-match (concat "\\`      " (string 27) "\\[33m[0-9a-f]+"))))

    (it "follows the count and limit rules for any pair of revisions"
      (tc/checking "render rules" (:num-tests 30)
          [i (gen/choose 0 3) j (gen/choose 0 3) limit (gen/choose 0 5)]
        (let* ((process-environment
                (cons (format "ELPACA_UPDATE_LOG_LIMIT=%d" limit) process-environment))
               (elpaca-update-report-color nil)
               (out (elpaca-update-report--render dir nil (nth i revs) (nth j revs)))
               (n (abs (- j i)))
               (shown (if (zerop limit) n (min limit n))))
          (if (= i j)
              (expect out :to-be nil)
            (let ((lines (split-string out "\n")))
              (expect (length lines) :to-equal (+ 1 shown (if (< shown n) 1 0)))
              (expect (car lines)
                      :to-match (concat "  " (if (< j i) "rolled back " "")
                                        (number-to-string n)
                                        (if (= n 1) " commit\\'" " commits\\'")))
              ;; newest commit of the range comes first; subjects are "add one".."add four"
              (expect (cadr lines)
                      :to-match (nth (max i j) '("one" "two" "three" "four")))
              (expect (car (last lines))
                      :to-match (if (< shown n)
                                    (format "\\`      … %d more\\'" (- n shown))
                                  "\\`      [0-9a-f]+ add ")))))))))

(describe "elpaca-update-report-batcher width"
  (it "defaults to 72 columns"
    (expect (cdr (elpaca-update-report-batcher)) :to-equal 72))
  (it "keeps a line that fills the width exactly"
    (let ((b (elpaca-update-report-batcher 14)) out)
      (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
        (elpaca-update-report-note b emit "aa")
        (elpaca-update-report-note b emit "bb")
        (elpaca-update-report-flush b emit)
        (expect out :to-equal '("pulled: aa, bb")))))
  (it "counts the separator toward the width"
    (let ((b (elpaca-update-report-batcher 13)) out)
      (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
        (elpaca-update-report-note b emit "aa")
        (elpaca-update-report-note b emit "bb")
        (elpaca-update-report-flush b emit)
        (expect (nreverse out) :to-equal '("pulled: aa" "pulled: bb")))))
  (it "packs names in order into lines that fit, each as full as it can be"
    (tc/checking "batcher packing" (:num-tests 100 :max-size 15)
        [names (gen/list (gen/not-empty gen/string-alphanumeric))
         width (gen/choose 10 40)]
      (let ((b (elpaca-update-report-batcher width)) out)
        (let ((emit (lambda (fmt &rest args) (push (apply #'format fmt args) out))))
          (dolist (name names) (elpaca-update-report-note b emit name))
          (elpaca-update-report-flush b emit))
        (let* ((lines (nreverse out))
               (groups (mapcar (lambda (l) (split-string (string-remove-prefix "pulled: " l) ", "))
                               lines)))
          (expect (apply #'append groups) :to-equal names)
          (dolist (l lines) (expect (string-prefix-p "pulled: " l) :to-be t))
          (cl-loop for l in lines for g in groups
                   do (expect (or (<= (length l) width) (= 1 (length g))) :to-be t))
          ;; the next line's first name would not have fit on this one
          (cl-loop for (l next) on lines while next
                   do (expect (< width (+ (length l) 2 (length (car (split-string (string-remove-prefix "pulled: " next) ", ")))))
                              :to-be t)))))))

(describe "elpaca-update-report-flush-stale boundaries"
  (it "flushes once the silence equals the interval"
    (let ((b (elpaca-update-report-batcher)) out)
      (elpaca-update-report-note b #'ignore "aa")
      (elpaca-update-report-flush-stale b (lambda (fmt &rest args) (push (apply #'format fmt args) out))
                                        100.0 5 105.0)
      (expect out :to-equal '("pulled: aa"))))
  (it "honors an interval longer than the default"
    (let ((b (elpaca-update-report-batcher)) out)
      (elpaca-update-report-note b #'ignore "aa")
      (elpaca-update-report-flush-stale b (lambda (&rest _) (push t out)) 100.0 5 103.0)
      (expect out :to-be nil)))
  (it "defaults the interval to 2 seconds"
    (let ((b (elpaca-update-report-batcher)) out)
      (elpaca-update-report-note b #'ignore "aa")
      (elpaca-update-report-flush-stale b (lambda (&rest _) (push t out)) 100.0 nil 102.0)
      (expect out :to-equal '(t)))))

(describe "elpaca-update-report-pending"
  (it "lists queued packages not yet finished or failed, in queue order"
    (elpaca-update-report-tests--with-queue '((a . ea) (b . eb) (c . ec) (d . ed))
      (cl-letf (((symbol-function 'elpaca<-status)
                 (lambda (e) (alist-get e '((ea . finished) (eb . building)
                                            (ec . failed) (ed . queued))))))
        (expect (elpaca-update-report-pending) :to-equal '((b . building) (d . queued))))))
  (it "is nil without elpaca"
    (expect (fboundp 'elpaca--queued) :to-be nil)
    (expect (elpaca-update-report-pending) :to-be nil)))

(s/def :elpaca/pending-entry
  (s/with-gen
   (lambda (x) (and (consp x) (symbolp (car x)) (symbolp (cdr x))))
   (lambda ()
     (gen/fmap (lambda (v) (cons (intern (aref v 0)) (aref v 1)))
               (gen/tuple (gen/not-empty gen/string-alphanumeric)
                          (gen/elements '(queued cloning building blocked)))))))
(s/def :elpaca/pending (s/coll-of :elpaca/pending-entry :kind listp))

(s/fdef elpaca-update-report-format-pending
  :args (s/cat :pending :elpaca/pending :limit (s/? (s/int-in 1 9)))
  :ret stringp
  ;; shows min(n, limit) entries and counts the rest
  :fn (lambda (%)
        (let* ((args (plist-get % :args))
               (n (length (plist-get args :pending)))
               (limit (or (plist-get args :limit) 6))
               (ret (plist-get % :ret)))
          (and (= (min n limit) (cl-count ?= ret))
               (if (< limit n)
                   (string-suffix-p (format ", … +%d more" (- n limit)) ret)
                 (not (string-search "more" ret)))))))

(describe "elpaca-update-report-format-pending limits"
  (it "shows 6 entries by default"
    (expect (elpaca-update-report-format-pending
             '((a . x) (b . x) (c . x) (d . x) (e . x) (f . x) (g . x)))
            :to-equal "a=x, b=x, c=x, d=x, e=x, f=x, … +1 more"))
  (it "counts nothing more when the list fills the limit exactly"
    (expect (elpaca-update-report-format-pending '((a . x) (b . x)) 2) :to-equal "a=x, b=x"))
  (it "follows its contract on generated queues"
    (stest/checking 'elpaca-update-report-format-pending
                    '(:spec-test-check/opts (:num-tests 100)))))

(describe "elpaca-update-report-heartbeat-line boundary"
  (it "speaks once the silence equals the interval"
    (expect (elpaca-update-report-heartbeat-line '((a . building)) 100.0 10 110.0)
            :to-equal "still working (10s, 1 pending): a=building")))

(describe "elpaca-update-report-package-events half-loaded"
  (it "is nil while elpaca's event accessors are missing"
    (cl-letf (((symbol-function 'elpaca-event-log) (lambda (_id) '((:output "x")))))
      (expect (fboundp 'elpaca-event<-payload) :to-be nil)
      (expect (elpaca-update-report-package-events 'foo) :to-be nil))))

(s/def :elpaca/event
  (s/with-gen
   (lambda (x) (and (consp x) (memq (car x) '(output info)) (stringp (cdr x))))
   (lambda ()
     (gen/fmap (lambda (v) (cons (aref v 0) (aref v 1)))
               (gen/tuple (gen/elements '(output info))
                          (gen/elements '("fatal: boom" "error: x" "hint: y" "Merge failed"
                                          "Cloning" "terror" "")))))))

(s/fdef elpaca-update-report-failure-reason
  :args (s/cat :events (s/coll-of :elpaca/event :kind listp))
  :ret (lambda (r) (or (null r) (stringp r)))
  ;; the reason is one of the event texts, and nil only for no events
  :fn (lambda (%)
        (let ((events (plist-get (plist-get % :args) :events))
              (ret (plist-get % :ret)))
          (if events
              (member ret (mapcar #'cdr events))
            (null ret)))))

(describe "elpaca-update-report-failure-reason contract"
  (it "picks one of the event texts"
    (stest/checking 'elpaca-update-report-failure-reason
                    '(:spec-test-check/opts (:num-tests 100)))))

(describe "elpaca-update-report--trim-log edges"
  (let (dir)
    (before-each (setq dir (file-name-as-directory (file-truename (make-temp-file "eur-trim" t)))))
    (after-each (delete-directory dir t))

    (it "does nothing for a nil or missing file"
      (expect (elpaca-update-report--trim-log nil 10) :to-be nil)
      (expect (elpaca-update-report--trim-log (expand-file-name "none.log" dir) 10) :to-be nil)
      (expect (directory-files dir nil directory-files-no-dot-files-regexp) :to-be nil))

    (it "leaves a file that is exactly MAX bytes alone"
      (let ((f (expand-file-name "log" dir))
            (text (concat (elpaca-update-report-tests--session "S1" ?a 71)
                          (elpaca-update-report-tests--session "S2" ?b 71))))
        (write-region text nil f nil 'silent)
        (elpaca-update-report--trim-log f 200)
        (expect (elpaca-update-report-tests--slurp f) :to-equal text)))

    (it "cuts at a session whose remainder is one byte under MAX"
      (let ((f (expand-file-name "log" dir))
            (s2 (elpaca-update-report-tests--session "S2" ?b 71)))
        (write-region (concat (elpaca-update-report-tests--session "S1" ?a 71) s2) nil f nil 'silent)
        (elpaca-update-report--trim-log f 101)
        (expect (elpaca-update-report-tests--slurp f)
                :to-equal (concat "===== [older sessions trimmed to keep under 101 bytes] =====\n" s2))))

    (it "keeps a session whose remainder equals MAX"
      (let ((f (expand-file-name "log" dir))
            (text (concat (elpaca-update-report-tests--session "S1" ?a 71)
                          (elpaca-update-report-tests--session "S2" ?b 71))))
        (write-region text nil f nil 'silent)
        (elpaca-update-report--trim-log f 100)
        (expect (elpaca-update-report-tests--slurp f) :to-equal text)))

    (it "cuts only at a header that starts a line"
      (let ((f (expand-file-name "log" dir))
            (s2 (elpaca-update-report-tests--session "S2" ?b 71)))
        (write-region (concat (elpaca-update-report-tests--session "S1" ?a 60)
                              "x ===== update session F\n" s2)
                      nil f nil 'silent)
        (elpaca-update-report--trim-log f 150)
        (expect (elpaca-update-report-tests--slurp f)
                :to-equal (concat "===== [older sessions trimmed to keep under 150 bytes] =====\n" s2))))

    (it "leaves an oversized file without session headers alone"
      (let ((f (expand-file-name "log" dir)))
        (write-region "plain\nlines\n" nil f nil 'silent)
        (elpaca-update-report--trim-log f 5)
        (expect (elpaca-update-report-tests--slurp f) :to-equal "plain\nlines\n")))))

(describe "elpaca-update-report-open-session trimming and stamps"
  (let (dir)
    (before-each (setq dir (file-name-as-directory (file-truename (make-temp-file "eur-open" t)))))
    (after-each (delete-directory dir t))

    (it "trims the log to the cap before it appends a timestamped header"
      (let* ((f (expand-file-name "log" dir))
             (s2 (elpaca-update-report-tests--session "S2" ?b 71))
             (process-environment
              (append (list (concat "ELPACA_UPDATE_LOG_FILE=" f) "ELPACA_UPDATE_LOG_MAX_BYTES=101")
                      process-environment)))
        (write-region (concat (elpaca-update-report-tests--session "S1" ?a 71) s2) nil f nil 'silent)
        (expect (elpaca-update-report-open-session "live") :to-equal f)
        (expect (elpaca-update-report-tests--slurp f)
                :to-match
                (concat "\\`===== \\[older sessions trimmed to keep under 101 bytes\\] =====\n"
                        (regexp-quote s2)
                        "===== update session [0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} "
                        "[0-9]\\{2\\}:[0-9]\\{2\\}:[0-9]\\{2\\} \\[live\\]\n\\'"))))

    (it "returns nil when the header cannot be written"
      (let ((process-environment
             (cons (concat "ELPACA_UPDATE_LOG_FILE=" dir "missing/x.log") process-environment)))
        (expect (elpaca-update-report-open-session "live") :to-be nil)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
