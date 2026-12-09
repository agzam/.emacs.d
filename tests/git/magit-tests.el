;;; tests/git/magit-tests.el --- git/autoload/magit.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'eieio)

(load-module-file "modules/git/autoload/misc.el")
(load-module-file "modules/git/autoload/magit.el")

(defvar magit-bury-buffer-function)
(defvar magit-clone-default-directory)
(defvar magit--default-directory nil)

(defvar magit-tests--roots nil
  "Temp dirs of the running spec; confined helpers may write only there.")

(defmacro magit-tests--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temp directory around BODY, then delete it."
  (declare (indent 1))
  `(let* ((,var (file-name-as-directory (make-temp-file "magit-tests" t)))
          (magit-tests--roots (cons ,var magit-tests--roots)))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

;;; Quit

(put 'magit-tests-status-mode 'derived-mode-parent 'magit-mode)

(defun magit-tests--quit-in (mode dir)
  "Run `magit-quit' with the only window showing a MODE buffer of DIR.
Return (BURY-ARGS . QUIT-ALL-CALLED)."
  (let ((buf (generate-new-buffer " *magit-tests-status*"))
        (bury-args 'unset)
        (quit-all nil))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer buf
            (setq major-mode mode)
            (setq-local magit--default-directory dir))
          (set-window-buffer (selected-window) buf)
          (cl-letf (((symbol-function 'magit-toplevel) (lambda () "/repo/"))
                    ((symbol-function 'magit-quit-all) (lambda () (setq quit-all t)))
                    (magit-bury-buffer-function
                     (lambda (kill) (setq bury-args kill))))
            (magit-quit 'kill))
          (cons bury-args quit-all))
      (kill-buffer buf))))

(describe "magit-quit"
  (it "passes KILL-BUFFER to the bury function"
    (expect (car (magit-tests--quit-in 'magit-tests-status-mode "/repo/"))
            :to-be 'kill))
  (it "keeps the other buffers while a magit window shows the same repo"
    (expect (cdr (magit-tests--quit-in 'magit-tests-status-mode "/repo/"))
            :to-be nil))
  (it "kills all magit buffers when the visible magit buffer is another repo's"
    (expect (cdr (magit-tests--quit-in 'magit-tests-status-mode "/other/"))
            :to-be t))
  (it "kills all magit buffers when no window shows a magit buffer"
    (expect (cdr (magit-tests--quit-in 'fundamental-mode "/repo/"))
            :to-be t)))

(describe "magit-quit-all"
  (it "kills every magit buffer, then reverts visible file buffers"
    (let ((a (generate-new-buffer " *mt-a*"))
          (b (generate-new-buffer " *mt-b*"))
          (reverted nil))
      (cl-letf (((symbol-function 'magit-mode-get-buffers) (lambda () (list a b)))
                ((symbol-function 'doom-auto-revert-buffers-h)
                 (lambda () (setq reverted t))))
        (magit-quit-all))
      (expect (buffer-live-p a) :to-be nil)
      (expect (buffer-live-p b) :to-be nil)
      (expect reverted :to-be t)))
  (it "skips the revert when doom's revert hook is not defined"
    (cl-letf (((symbol-function 'magit-mode-get-buffers) #'ignore)
              ((symbol-function 'doom-auto-revert-buffers-h) nil))
      (expect (magit-quit-all) :not :to-throw))))

(describe "magit-quit--kill-buffer"
  (it "ignores what is not a buffer"
    (let ((buf (generate-new-buffer "magit-tests-named")))
      (unwind-protect
          (progn (magit-quit--kill-buffer (buffer-name buf))
                 (expect (buffer-live-p buf) :to-be t))
        (kill-buffer buf))))
  (it "ignores a dead buffer"
    (let ((buf (generate-new-buffer " *mt*")))
      (kill-buffer buf)
      (expect (magit-quit--kill-buffer buf) :not :to-throw)))
  (it "kills a buffer without a process"
    (let ((buf (generate-new-buffer " *mt*")))
      (magit-quit--kill-buffer buf)
      (expect (buffer-live-p buf) :to-be nil)))
  (it "retries in five seconds while the buffer's process runs"
    (let* ((buf (generate-new-buffer " *mt*"))
           (proc (make-pipe-process :name "mt" :buffer buf :noquery t))
           (timer nil))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'run-with-timer)
                       (lambda (&rest args) (setq timer args))))
              (magit-quit--kill-buffer buf))
            (expect (buffer-live-p buf) :to-be t)
            (expect timer :to-equal (list 5 nil #'magit-quit--kill-buffer buf)))
        (delete-process proc)
        (kill-buffer buf))))
  (it "kills a finished process, then its buffer"
    (let* ((buf (generate-new-buffer " *mt*"))
           (proc (make-pipe-process :name "mt" :buffer buf :noquery t))
           (killed nil))
      (unwind-protect
          (cl-letf (((symbol-function 'process-live-p) #'ignore)
                    ((symbol-function 'kill-process)
                     (lambda (p) (setq killed p))))
            (magit-quit--kill-buffer buf)
            (expect killed :to-be proc)
            (expect (buffer-live-p buf) :to-be nil))
        (when (process-live-p proc) (delete-process proc))
        (when (buffer-live-p buf) (kill-buffer buf))))))

;;; Log/diff/rebase extensions

(defmacro magit-tests--with-git (&rest body)
  "Run BODY with magit's log, diff and branch functions stubbed.
BODY sees `calls', the stubbed calls made, oldest first."
  `(let ((calls nil))
     (cl-letf (((symbol-function 'magit-log-arguments)
                (lambda () '(("--graph") ("file.el"))))
               ((symbol-function 'magit-get-current-branch) (lambda () "feature"))
               ((symbol-function 'magit-main-branch) (lambda () "trunk"))
               ((symbol-function 'magit-get-remote) (lambda (b) (concat "up-" b)))
               ((symbol-function 'magit-log-other)
                (lambda (&rest args) (setq calls (append calls (list (cons 'log args))))))
               ((symbol-function 'magit-diff-range)
                (lambda (&rest args) (setq calls (append calls (list (cons 'diff args))))))
               ((symbol-function 'magit-fetch-branch)
                (lambda (&rest args) (setq calls (append calls (list (cons 'fetch args))))))
               ((symbol-function 'magit-rebase-branch)
                (lambda (&rest args) (setq calls (append calls (list (cons 'rebase args)))))))
       ,@body)))

(describe "magit log and diff ranges"
  (it "logs ORIG_HEAD..HEAD with the log arguments and FILES"
    (magit-tests--with-git
     (magit-log-orig_head--head '("ignored") '("a.el"))
     (expect calls :to-equal '((log ("ORIG_HEAD..HEAD") ("--graph") ("a.el"))))))
  (it "logs REVISION..current-branch"
    (magit-tests--with-git
     (magit-log-other--current "v1")
     (expect calls :to-equal '((log ("v1..feature") ("--graph") nil)))))
  (it "logs origin's main branch against the current branch"
    (magit-tests--with-git
     (magit-log--origin-main)
     (expect calls :to-equal '((log ("origin/trunk..feature") ("--graph") nil)))))
  (it "diffs base..current, passing ARGS and FILES on"
    (magit-tests--with-git
     (magit-diff-range-reversed "v1" '("-w") '("a.el"))
     (expect calls :to-equal '((diff "v1..feature" ("-w") ("a.el"))))))
  (it "diffs origin's main branch against the current branch"
    (magit-tests--with-git
     (magit-diff--origin-main)
     (expect calls :to-equal '((diff "origin/trunk..feature")))))
  (it "fetches main from its remote, then rebases on it"
    (magit-tests--with-git
     (magit-rebase-origin-main)
     (expect calls :to-equal '((fetch "up-trunk" "trunk" nil)
                               (rebase "up-trunk/trunk" nil))))))

;;; Worktrees

;; Expected values below were captured from doom.d's dash/s-based original
;; running in the live session - the rewrite must not drift from it.
(describe "magit-create-branch-friendly-string"
  (it "flattens punctuation, drops the ticket number"
    (expect (magit-create-branch-friendly-string
             "Fix parser: crash {on} empty [input] #123")
            :to-equal "fix_parser_crash_on_empty_input"))
  (it "converts apostrophes like the original"
    (expect (magit-create-branch-friendly-string "Don't break CamelCase")
            :to-equal "don_t_break_camelcase"))
  (it "turns path separators into word joints"
    (expect (magit-create-branch-friendly-string "Add support for foo/bar paths")
            :to-equal "add_support_for_foo_bar_paths"))
  (it "drops punctuation-only words"
    (expect (magit-create-branch-friendly-string "[Bug] name -- weird -- #99")
            :to-equal "bug_name_weird"))
  (it "keeps at most eight words"
    (expect (magit-create-branch-friendly-string
             "one two three four five six seven eight nine ten")
            :to-equal "one_two_three_four_five_six_seven_eight"))
  (it "replaces special chars with separators"
    (expect (magit-create-branch-friendly-string
             "Weird ~chars~ ^here^ ?maybe? @sure@")
            :to-equal "weird_chars_here_maybe_sure"))
  (it "keeps ticket-prefix style titles usable"
    (expect (magit-create-branch-friendly-string
             "[QCB-1234]: some { special } thing #42")
            :to-equal "qcb_1234_some_special_thing"))

  (it "drops a dot git refuses at the end of a branch name"
    (expect (magit-create-branch-friendly-string ".") :to-equal ""))
  (it "drops a star git refuses in a branch name"
    (expect (magit-create-branch-friendly-string "*") :to-equal ""))
  (it "turns dots and dashes into one word joint"
    (expect (magit-create-branch-friendly-string "Fix crash. Remove yarn.lock, glob *.el v1..2")
            :to-equal "fix_crash_remove_yarn_lock,_glob_el_v1_2"))

  (it "joins up to eight plain words with underscores"
    (tc/checking "plain words" (:num-tests 100 :max-size 20)
        [words (gen/list (gen/not-empty gen/string-alphanumeric))]
      (expect (magit-create-branch-friendly-string (string-join words " "))
              :to-equal (downcase (string-join (seq-take words 8) "_")))))

  (it "derives a valid git branch name from any title"
    (tc/checking "valid ref" (:num-tests 100 :max-size 20)
        [title magit-tests--title-gen]
      (expect (magit-tests--ref-problem
               (concat "12__" (magit-create-branch-friendly-string title)))
              :to-be nil))))

(defconst magit-tests--title-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements
                       '("Fix" "bug" "a" "7" " " "." ".." "*" "?" "@" "@{"
                         "{" "}" "[" "]" ":" "~" "^" "/" "\\" "'" "#12" "-"
                         "_" "lock" ".lock" "é"))))
  "Issue titles built from words and the characters git refs restrict.")

(defun magit-tests--ref-problem (name)
  "The git-check-ref-format(1) rule one-level branch NAME breaks, or nil."
  (cond ((string-match-p "[[:cntrl:] ~^:?*[\\]" name) "forbidden character")
        ((string-search ".." name) "..")
        ((string-search "@{" name) "@{")
        ((string-prefix-p "." name) "leading dot")
        ((string-suffix-p "." name) "trailing dot")
        ((string-suffix-p ".lock" name) ".lock suffix")
        ((string-search "/" name) "slash")))

(defclass magit-tests-issue ()
  ((title :initarg :title)
   (number :initarg :number)))

(describe "forge-select-issue"
  (it "returns the chosen issue's title and number"
    (let (asked required)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (f &rest args)
                    (push f required)
                    (unless (eq f 'forge) (apply real-require f args))))
                 ((symbol-function 'forge-read-issue)
                  (lambda (prompt) (setq asked prompt) 'id-7))
                 ((symbol-function 'forge-get-issue)
                  (lambda (id)
                    (when (eq id 'id-7)
                      (magit-tests-issue :title "Fix it" :number 7)))))
        (expect (forge-select-issue) :to-equal '("Fix it" "7")))
      (expect (memq 'forge required) :to-be-truthy)
      (expect asked :to-equal "Choose an issue: "))))

(defun magit-tests--branch-from-issue (git-dir branch-exists)
  "Run `magit-worktree-branch-from-issue' from /home/u/repo/main/.
GIT-DIR is what git reports, BRANCH-EXISTS whether the branch exists.
Return a plist of what the stubs saw."
  (let ((default-directory "/home/u/repo/main/")
        seen)
    (cl-letf (((symbol-function 'forge-select-issue) (lambda () '("Fix the bug" "12")))
              ((symbol-function 'magit-rev-parse)
               (lambda (&rest args) (when (equal args '("--git-dir")) git-dir)))
              ((symbol-function 'read-directory-name)
               (lambda (prompt dir default mustmatch initial)
                 (setq seen (plist-put seen :dir-args (list prompt default mustmatch)))
                 (setq seen (plist-put seen :dir dir))
                 (setq seen (plist-put seen :initial initial))
                 (concat dir initial)))
              ((symbol-function 'magit-read-string-ns)
               (lambda (prompt initial)
                 (setq seen (plist-put seen :branch-prompt prompt))
                 (setq seen (plist-put seen :branch-initial initial))
                 "my-branch"))
              ((symbol-function 'magit-local-branch-p)
               (lambda (ref)
                 (setq seen (plist-put seen :ref ref))
                 branch-exists))
              ((symbol-function 'magit--expand-worktree) (lambda (p) (concat "x:" p)))
              ((symbol-function 'magit-main-branch) (lambda () "trunk"))
              ((symbol-function 'magit-run-git)
               (lambda (&rest args) (setq seen (plist-put seen :git args))))
              ((symbol-function 'magit-diff-visit-directory)
               (lambda (p) (setq seen (plist-put seen :visit p)))))
      (magit-worktree-branch-from-issue))
    seen))

(describe "magit-worktree-branch-from-issue"
  (it "offers the issue's number and title as the worktree name"
    (let ((seen (magit-tests--branch-from-issue "/home/u/repo/.git" nil)))
      (expect (plist-get seen :initial) :to-equal "12__fix_the_bug")
      (expect (plist-get seen :dir-args) :to-equal '("Create new worktree at:" nil nil))
      (expect (plist-get seen :branch-prompt) :to-equal "With branch: ")
      (expect (plist-get seen :branch-initial) :to-equal '("12__fix_the_bug"))))
  (it "offers the parent directory when inside a worktree"
    (expect (plist-get (magit-tests--branch-from-issue "/home/u/repo/.git" nil) :dir)
            :to-equal "/home/u/repo/"))
  (it "offers the current directory in a .bare layout"
    (expect (plist-get (magit-tests--branch-from-issue "/home/u/repo/.bare" nil) :dir)
            :to-equal "/home/u/repo/main/"))
  (it "creates the branch off main when it does not exist"
    (let ((seen (magit-tests--branch-from-issue "/home/u/repo/.git" nil)))
      (expect (plist-get seen :ref) :to-equal "refs/heads/my-branch")
      (expect (plist-get seen :git)
              :to-equal '("worktree" "add" "-b" "my-branch"
                          "x:/home/u/repo/12__fix_the_bug" "trunk"))
      (expect (plist-get seen :visit) :to-equal "/home/u/repo/12__fix_the_bug")))
  (it "checks out an existing branch"
    (expect (plist-get (magit-tests--branch-from-issue "/home/u/repo/.git" t) :git)
            :to-equal '("worktree" "add" "x:/home/u/repo/12__fix_the_bug" "my-branch"))))

(defun magit-tests--move-file (root status-visible)
  "Move ROOT/a/sub/f.txt to worktree ROOT/b; STATUS-VISIBLE shows its status.
Return a plist of what the stubs saw."
  (let* ((top (expand-file-name "a/" root))
         (wt (expand-file-name "b" root))
         (status (get-buffer-create "magit: b"))
         (seen nil))
    (make-directory (expand-file-name "sub" top) t)
    (make-directory wt t)
    (write-region "x" nil (expand-file-name "sub/f.txt" top))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-toplevel) (lambda () top))
                  ((symbol-function 'magit-refresh)
                   (lambda () (setq seen (plist-put seen :refresh
                                                    (1+ (or (plist-get seen :refresh) 0))))))
                  ((symbol-function 'get-buffer-window)
                   (lambda (b &rest _) (and status-visible (eq b status) 'win)))
                  ((symbol-function 'switch-to-buffer-other-window)
                   (lambda (b) (setq seen (plist-put seen :switch b))))
                  ((symbol-function 'split-window-right)
                   (lambda () (setq seen (plist-put seen :split t))))
                  ((symbol-function 'other-window)
                   (lambda (n) (setq seen (plist-put seen :other-window n))))
                  ((symbol-function 'magit-worktree-status)
                   (lambda (w) (setq seen (plist-put seen :status w)))))
          (magit-tests--confined magit-tests--roots
            (magit-worktree-move-file (expand-file-name "sub/f.txt" top) wt))
          (plist-put seen :status-buf status))
      (kill-buffer status))))

(describe "magit-worktree-move-file"
  (it "moves the file to the same relative path in the other worktree"
    (magit-tests--with-temp-dir root
      (magit-tests--move-file root nil)
      (expect (file-exists-p (expand-file-name "a/sub/f.txt" root)) :to-be nil)
      (expect (file-exists-p (expand-file-name "b/sub/f.txt" root)) :to-be t)))
  (it "opens the other worktree's status in a new window"
    (magit-tests--with-temp-dir root
      (let ((seen (magit-tests--move-file root nil)))
        (expect (plist-get seen :split) :to-be t)
        (expect (plist-get seen :other-window) :to-be 1)
        (expect (plist-get seen :status) :to-equal (expand-file-name "b" root))
        (expect (plist-get seen :switch) :to-be nil)
        (expect (plist-get seen :refresh) :to-be 2))))
  (it "switches to the other worktree's status when it is visible"
    (magit-tests--with-temp-dir root
      (let ((seen (magit-tests--move-file root t)))
        (expect (plist-get seen :switch) :to-be (plist-get seen :status-buf))
        (expect (plist-get seen :split) :to-be nil))))
  (it "refuses to overwrite a file in the other worktree"
    (magit-tests--with-temp-dir root
      (make-directory (expand-file-name "b/sub" root) t)
      (write-region "y" nil (expand-file-name "b/sub/f.txt" root))
      (expect (magit-tests--move-file root nil)
              :to-throw 'user-error
              (list (format "Already exists: %s" (expand-file-name "b/sub/f.txt" root))))
      (expect (file-exists-p (expand-file-name "a/sub/f.txt" root)) :to-be t))))

;;; Cloning

(defun magit-tests--clone (repository &optional directory)
  "Run `magit-clone-simple' on REPOSITORY and DIRECTORY with stubs.
Return a plist of what the stubs saw."
  (let (seen)
    (cl-letf (((symbol-function 'magit-read-string-ns)
               (lambda (prompt initial)
                 (setq seen (plist-put seen :repo-prompt prompt))
                 initial))
              ((symbol-function 'message)
               (lambda (&rest args) (setq seen (plist-put seen :message args))))
              ((symbol-function 'git-https-url->ssh)
               (lambda (url)
                 (setq seen (plist-put seen :converted url))
                 "git@github.com:agzam/foo.git"))
              ((symbol-function 'magit-clone--url-to-name) (lambda (_url) "foo"))
              ((symbol-function 'read-directory-name)
               (lambda (prompt dir default mustmatch initial)
                 (setq seen (plist-put seen :dir-args (list prompt default mustmatch)))
                 (setq seen (plist-put seen :cwd dir))
                 (concat dir initial)))
              ((symbol-function 'run-with-timer)
               (lambda (&rest args)
                 (setq seen (plist-put seen :cwd-existed
                                       (file-directory-p (plist-get seen :cwd))))
                 (setq seen (plist-put seen :timer args))))
              ((symbol-function 'dired)
               (lambda (dir) (setq seen (plist-put seen :dired dir)))))
      (magit-tests--confined magit-tests--roots
        (magit-clone-simple repository directory)))
    seen))

(describe "magit-clone-simple"
  (it "clones an ssh url into the org's directory"
    (magit-tests--with-temp-dir root
      (let* ((magit-clone-default-directory root)
             (seen (magit-tests--clone "git@github.com:agzam/foo.git"))
             (cwd (expand-file-name "agzam/" root)))
        (expect (plist-get seen :converted) :to-be nil)
        (expect (plist-get seen :repo-prompt) :to-equal "Clone from url or name")
        (expect (plist-get seen :dir-args) :to-equal '("Clone to: " nil nil))
        (expect (plist-get seen :cwd) :to-equal cwd)
        (expect (plist-get seen :cwd-existed) :to-be t)
        (expect (plist-get seen :timer)
                :to-equal (list 0.1 nil #'magit-clone-internal
                                "git@github.com:agzam/foo.git"
                                (concat cwd "foo/") nil)))))
  (it "removes the org directory it created while it is still empty"
    (magit-tests--with-temp-dir root
      (let ((magit-clone-default-directory root))
        (magit-tests--clone "git@github.com:agzam/foo.git")
        (expect (file-exists-p (expand-file-name "agzam" root)) :to-be nil))))
  (it "keeps an org directory that holds other clones"
    (magit-tests--with-temp-dir root
      (let ((magit-clone-default-directory root))
        (make-directory (expand-file-name "agzam/bar" root) t)
        (magit-tests--clone "git@github.com:agzam/foo.git")
        (expect (file-directory-p (expand-file-name "agzam/bar" root)) :to-be t))))
  (it "converts an https url to ssh"
    (magit-tests--with-temp-dir root
      (let* ((magit-clone-default-directory root)
             (seen (magit-tests--clone "https://github.com/agzam/foo")))
        (expect (plist-get seen :converted) :to-equal "https://github.com/agzam/foo")
        (expect (nth 3 (plist-get seen :timer))
                :to-equal "git@github.com:agzam/foo.git"))))
  (it "uses DIRECTORY as the parent when given"
    (magit-tests--with-temp-dir root
      (let ((magit-clone-default-directory "/nonexistent/"))
        (expect (plist-get (magit-tests--clone "git@github.com:agzam/foo.git"
                                               (expand-file-name "here" root))
                           :cwd)
                :to-equal (expand-file-name "here/" root)))))
  (it "asks a function default directory for the parent"
    (magit-tests--with-temp-dir root
      (let ((magit-clone-default-directory
             (lambda (repo) (expand-file-name (if (string-search "foo" repo) "fn" "no") root))))
        (expect (plist-get (magit-tests--clone "git@github.com:agzam/foo.git") :cwd)
                :to-equal (expand-file-name "fn/" root)))))
  (it "opens an existing target in dired instead of cloning"
    (magit-tests--with-temp-dir root
      (let ((magit-clone-default-directory root)
            (target (expand-file-name "agzam/foo/" root)))
        (make-directory target t)
        (let ((seen (magit-tests--clone "git@github.com:agzam/foo.git")))
          (expect (plist-get seen :dired) :to-equal target)
          (expect (plist-get seen :message) :to-equal (list "%s exists already" target))
          (expect (plist-get seen :timer) :to-be nil))))))

(defun magit-tests--above-p (dir file)
  "Non-nil when DIR is a directory above FILE."
  (let ((dir (file-name-as-directory (file-truename dir)))
        (file (file-name-as-directory (file-truename file))))
    (and (not (equal dir file)) (string-prefix-p dir file))))

(defun magit-tests--inside-p (path roots)
  "Non-nil when PATH lies strictly inside one of ROOTS."
  (let ((path (directory-file-name (file-truename path))))
    (seq-some (lambda (root)
                (string-prefix-p (file-name-as-directory (file-truename root)) path))
              roots)))

;; Rebinding a primitive native-compiles a trampoline, and the compiler deletes
;; its temp files: build them now, before a guard would refuse that.
(dolist (fn '(rename-file delete-file make-directory delete-directory))
  (let ((real (symbol-function fn)))
    (cl-letf (((symbol-function fn) (lambda (&rest args) (apply real args))))
      nil)))

(defmacro magit-tests--confined (roots &rest body)
  "Run BODY with file deletions, moves and mkdirs outside ROOTS signaling."
  (declare (indent 1))
  `(let ((roots ,roots))
     (cl-letf* ((check (lambda (op path)
                         ;; a mutant can aim these at ".." of a temp dir: the user's TMPDIR
                         (unless (magit-tests--inside-p path roots)
                           (error "Refusing to %s %s outside %S" op path roots))))
                (real-delete-directory (symbol-function 'delete-directory))
                (real-delete-file (symbol-function 'delete-file))
                (real-rename-file (symbol-function 'rename-file))
                (real-make-directory (symbol-function 'make-directory))
                ((symbol-function 'delete-directory)
                 (lambda (dir &rest args)
                   (funcall check "delete" dir)
                   (when (seq-some (lambda (r) (magit-tests--above-p dir r)) roots)
                     (error "Refusing to delete %s, which holds a test root" dir))
                   (apply real-delete-directory dir args)))
                ((symbol-function 'delete-file)
                 (lambda (file &rest args)
                   (funcall check "delete" file)
                   (apply real-delete-file file args)))
                ((symbol-function 'rename-file)
                 (lambda (from to &rest args)
                   (funcall check "move" from)
                   (funcall check "move to" to)
                   (apply real-rename-file from to args)))
                ((symbol-function 'make-directory)
                 (lambda (dir &rest args)
                   (funcall check "create" dir)
                   (apply real-make-directory dir args))))
       ,@body)))

(defun magit-tests--convert (top &rest overrides)
  "Run `magit-convert-to-bare' in TOP; OVERRIDES is a plist of stub answers.
Return a plist of what the stubs saw; :tmp-left lists the temp dir's leftovers."
  (let* ((answers (append overrides
                          (list :toplevel top :bare nil :modified nil
                                :worktrees '(("x")) :branch "main" :yes t)))
         (tmp (make-temp-file "magit-tests-tmp" t))
         (temporary-file-directory (file-name-as-directory tmp))
         (seen nil))
    (unwind-protect
        (magit-tests--confined (delq nil (list top tmp))
          (cl-letf (((symbol-function 'magit-toplevel) (lambda () (plist-get answers :toplevel)))
              ((symbol-function 'magit-bare-repo-p) (lambda () (plist-get answers :bare)))
              ((symbol-function 'magit-anything-modified-p)
               (lambda () (plist-get answers :modified)))
              ((symbol-function 'magit-list-worktrees)
               (lambda () (plist-get answers :worktrees)))
              ((symbol-function 'magit-get-current-branch)
               (lambda () (plist-get answers :branch)))
              ((symbol-function 'yes-or-no-p)
               (lambda (prompt)
                 (setq seen (plist-put seen :prompt prompt))
                 (plist-get answers :yes)))
              ((symbol-function 'magit-git)
               (lambda (&rest args)
                 (setq seen (plist-put seen :git (append (plist-get seen :git)
                                                         (list (cons default-directory args)))))))
              ((symbol-function 'magit-diff-visit-directory)
               (lambda (p) (setq seen (plist-put seen :visit p))))
              ((symbol-function 'message)
               (lambda (&rest args) (setq seen (plist-put seen :message args)))))
            (magit-convert-to-bare))
          (plist-put seen :tmp-left (directory-files tmp nil "\\`[^.]")))
      (delete-directory tmp t))))

(defmacro magit-tests--with-repo (var &rest body)
  "Bind VAR to a temp repo dir holding .git/HEAD, a.txt and sub/b.txt; run BODY."
  (declare (indent 1))
  `(magit-tests--with-temp-dir ,var
     (make-directory (expand-file-name ".git" ,var))
     (write-region "ref: refs/heads/main" nil (expand-file-name ".git/HEAD" ,var))
     (write-region "a" nil (expand-file-name "a.txt" ,var))
     (make-directory (expand-file-name "sub" ,var))
     (write-region "b" nil (expand-file-name "sub/b.txt" ,var))
     ,@body))

(describe "magit-convert-to-bare"
  (it "refuses outside a repository"
    (expect (magit-tests--convert nil :toplevel nil)
            :to-throw 'user-error '("Not inside a Git repository")))
  (it "refuses a bare repository"
    (magit-tests--with-repo top
      (expect (magit-tests--convert top :bare t)
              :to-throw 'user-error '("Already a bare repository"))))
  (it "refuses a dirty tree"
    (magit-tests--with-repo top
      (expect (magit-tests--convert top :modified t)
              :to-throw 'user-error '("Working tree has uncommitted changes"))))
  (it "refuses a repository with a second worktree"
    (magit-tests--with-repo top
      (expect (magit-tests--convert top :worktrees '(("x") ("y")))
              :to-throw 'user-error
              '("Repository already has worktrees - convert manually"))))
  (it "refuses when .git is a file"
    (magit-tests--with-temp-dir top
      (write-region "gitdir: /x" nil (expand-file-name ".git" top))
      (expect (magit-tests--convert top)
              :to-throw 'user-error '(".git is not a directory (already a worktree?)"))))
  (it "refuses a detached HEAD"
    (magit-tests--with-repo top
      (expect (magit-tests--convert top :branch nil)
              :to-throw 'user-error '("HEAD is detached - check out a branch first"))))
  (it "stops when the user declines"
    (magit-tests--with-repo top
      (expect (magit-tests--convert top :yes nil)
              :to-throw 'user-error '("Aborted"))
      (expect (file-exists-p (expand-file-name "a.txt" top)) :to-be t)))
  (it "names the repo and branch in the prompt"
    (magit-tests--with-repo top
      (expect (plist-get (magit-tests--convert top) :prompt)
              :to-equal (format "Convert %s to bare repo with worktree for 'main'? "
                                (abbreviate-file-name top)))))
  (it "keeps only .git, configures it bare and adds the branch's worktree"
    (magit-tests--with-repo top
      (progn
        (let* ((seen (magit-tests--convert top))
               (worktree (expand-file-name "main" top)))
          (expect (directory-files top nil "\\`[^.]\\|\\`\\.[^.]") :to-equal '(".git"))
          (expect (file-exists-p (expand-file-name ".git/HEAD" top)) :to-be t)
          (expect (plist-get seen :tmp-left) :to-be nil)
          (expect (plist-get seen :message)
                  :to-equal (list "Converted. Worktree at: %s" worktree))
          (expect (plist-get seen :git)
                  :to-equal
                  (list (list top "config" "--bool" "core.bare" "true")
                        (list top "config" "remote.origin.fetch"
                              "+refs/heads/*:refs/remotes/origin/*")
                        (list top "worktree" "add" worktree "main")))
          (expect (plist-get seen :visit) :to-equal worktree))))))

;; batch stub: magit isn't installed in the test sandbox
(defvar magit-tests--which-function nil)
(defun magit-which-function () magit-tests--which-function)

(describe "magit-python-which-function"
  (it "strips the class prefix from dotted names"
    (let ((magit-tests--which-function "MyClass.method"))
      (expect (magit-python-which-function) :to-equal "method")))
  (it "leaves plain function names alone"
    (let ((magit-tests--which-function "top_level_fn"))
      (expect (magit-python-which-function) :to-equal "top_level_fn")))
  (it "returns nil when there is no function at point"
    (let ((magit-tests--which-function nil))
      (expect (magit-python-which-function) :to-be nil))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
