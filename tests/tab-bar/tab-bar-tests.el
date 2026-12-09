;;; tests/tab-bar/tab-bar-tests.el --- tab-bar/autoload/tab-bar.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'desktop)

;; tab-bar and transient are built-in; the module file requires them for
;; real.  window-undo/window-redo (general module) are tab-bar-transient
;; suffixes - load their file so the layout walk can assert fboundp.
(load-module-file "modules/general/autoload/windows.el")
(load-module-file "modules/tab-bar/autoload/tab-bar.el")

(defun tab-bar-tests--tabs (&rest names)
  "Fixture tab list in `tab-bar-tabs' shape, one tab per name in NAMES.
Real tabs always carry the explicit-name key (`tab-bar--tab' emits it);
rename-dups' in-place setf relies on the cons being there."
  (mapcar (lambda (n) (list 'tab (cons 'name n) (cons 'explicit-name nil)))
          names))

(defun tab-bar-tests--names (tabs)
  (mapcar (lambda (tab) (alist-get 'name tab)) tabs))

(defun tab-bar-tests--name (&rest opts)
  "Answer of `tab-bar-name-fn' for a buffer OPTS describe, then project calls.
A project is its root directory; :rev-parse maps git options to answers."
  (let ((calls nil))
    (with-fake-feature 'magit
      (with-temp-buffer
        (setq major-mode (or (plist-get opts :mode) 'fundamental-mode))
        (cl-letf (((symbol-function 'buffer-file-name)
                   (lambda (&optional _) (plist-get opts :file)))
                  ((symbol-function 'buffer-name)
                   (lambda (&optional _) (or (plist-get opts :name) "*fixture*")))
                  ((symbol-function 'magit-get-current-branch)
                   (lambda () (plist-get opts :branch)))
                  ((symbol-function 'magit-rev-parse)
                   (lambda (opt) (cdr (assoc opt (plist-get opts :rev-parse)))))
                  ((symbol-function 'project-current)
                   (lambda (&rest args)
                     (push args calls)
                     (plist-get opts (if (cadr args) :file-project :project))))
                  ((symbol-function 'project-root) #'identity))
          (cons (tab-bar-name-fn) (reverse calls)))))))

(defun tab-bar-tests--layout-symbols (prefix)
  "Symbol suffix commands of PREFIX's layout.
Drops closures and the transient:PREFIX::N symbols modern transient
interns for lambda suffixes."
  (seq-remove (lambda (cmd) (string-prefix-p "transient:" (symbol-name cmd)))
              (seq-filter #'symbolp
                          (transient-layout-commands
                           (get prefix 'transient--layout)))))

(describe "tab-bar-rename-dups"
  (it "suffixes duplicate names, first occurrence stays bare"
    (let ((tabs (tab-bar-tests--tabs "foo" "foo" "foo")))
      (tab-bar-rename-dups tabs)
      (expect (tab-bar-tests--names tabs) :to-equal '("foo" "foo 2" "foo 3"))))

  (it "processes every duplicate group (doom.d only renamed the first)"
    (let ((tabs (tab-bar-tests--tabs "foo" "bar" "foo" "bar")))
      (tab-bar-rename-dups tabs)
      (expect (tab-bar-tests--names tabs) :to-equal '("foo" "bar" "foo 2" "bar 2"))))

  (it "ignores existing numeric suffixes when grouping"
    (let ((tabs (tab-bar-tests--tabs "foo 2" "foo")))
      (tab-bar-rename-dups tabs)
      (expect (tab-bar-tests--names tabs) :to-equal '("foo" "foo 2"))))

  (it "marks renamed tabs explicit, leaves singles untouched"
    (let ((tabs (tab-bar-tests--tabs "dup" "alone" "dup")))
      (tab-bar-rename-dups tabs)
      (expect (alist-get 'explicit-name (nth 0 tabs)) :to-be t)
      (expect (alist-get 'explicit-name (nth 2 tabs)) :to-be t)
      (expect (alist-get 'explicit-name (nth 1 tabs)) :to-be nil)
      (expect (alist-get 'name (nth 1 tabs)) :to-equal "alone")))

  (it "tolerates tabs without a name"
    (let ((tabs (list (list 'tab) (list 'tab (cons 'name "x")))))
      (expect (tab-bar-rename-dups tabs) :not :to-throw)
      (expect (alist-get 'name (car tabs)) :to-be nil))))

(describe "tab movers"
  (it "move left/right translate to tab-bar-move-tab -1/+1"
    (let (moves)
      (cl-letf (((symbol-function 'tab-bar-move-tab)
                 (lambda (n) (push n moves))))
        (tab-move-left)
        (tab-move-right)
        (expect (nreverse moves) :to-equal '(-1 1))))))

(describe "tab-bar-fmt-show-index-fn"
  (it "prefixes a styled index when hints are on"
    (let ((tab-bar-tab-hints t))
      (let ((res (tab-bar-fmt-show-index-fn "name" nil 3)))
        (expect res :to-equal "3name")
        (expect (get-text-property 0 'display res) :to-equal '(raise -0.5))
        (expect (plist-get (get-text-property 0 'face res) :foreground)
                :to-equal "orange"))))

  (it "passes the name through when hints are off"
    (let ((tab-bar-tab-hints nil))
      (expect (tab-bar-fmt-show-index-fn "name" nil 3) :to-equal "name"))))

(describe "tab-bar-kill-tab"
  (it "closes the tab and schedules a dedup pass"
    (let (closed timer)
      (cl-letf (((symbol-function 'tab-bar-close-tab)
                 (lambda (&rest _) (setq closed t)))
                ((symbol-function 'run-with-timer)
                 (lambda (secs repeat fn) (setq timer (list secs repeat fn)))))
        (tab-bar-kill-tab)
        (expect closed :to-be t)
        (expect timer :to-equal (list 0.3 nil #'tab-bar-rename-dups))))))

(describe "tab-bar-add-new-tab"
  (it "opens the tab rightmost on scratch, then offers the templates"
    (let (calls)
      (cl-letf (((symbol-function 'tab-bar-new-tab)
                 (lambda (&rest _) (push (list 'new-tab tab-bar-new-tab-to) calls)))
                ((symbol-function 'switch-to-scratch-buffer)
                 (lambda (&rest _) (push 'scratch calls)))
                ((symbol-function 'tab-bar-new-tab-transient)
                 (lambda (&rest _) (push 'transient calls))))
        (tab-bar-add-new-tab)
        (expect (nreverse calls)
                :to-equal '((new-tab rightmost) scratch transient))))))

(describe "desktop commands"
  (it "quicksave writes the desktop into the first desktop-path dir"
    (let ((desktop-path '("/state/" "/other/"))
          saved)
      (cl-letf (((symbol-function 'desktop-save)
                 (lambda (dir &rest _) (setq saved dir))))
        (quicksave-session)
        (expect saved :to-equal "/state/"))))

  (it "restore loads magit, turns tab-bar-mode on, reads the state dir"
    (with-fake-feature 'magit
      (let (calls)
        (cl-letf (((symbol-function 'tab-bar-mode)
                   (lambda (&rest args) (push (cons 'tab-bar-mode args) calls)))
                  ((symbol-function 'desktop-read)
                   (lambda (&rest args) (push (cons 'desktop-read args) calls))))
          (restore-desktop-and-tabs)
          (expect (nreverse calls)
                  :to-equal `((tab-bar-mode 1) (desktop-read ,doom-state-dir))))))))

(describe "tab-bar-duplicate / tab-bar-rename"
  (it "duplicate wraps the built-in then dedups"
    (let (calls)
      (cl-letf (((symbol-function 'tab-bar-duplicate-tab)
                 (lambda (&rest _) (push 'duplicate calls)))
                ((symbol-function 'tab-bar-rename-dups)
                 (lambda (&rest _) (push 'dedup calls))))
        (tab-bar-duplicate)
        (expect (nreverse calls) :to-equal '(duplicate dedup)))))

  (it "rename wraps the built-in interactively then dedups"
    (let (calls)
      (cl-letf (((symbol-function 'call-interactively)
                 (lambda (fn &rest _) (push fn calls)))
                ((symbol-function 'tab-bar-rename-dups)
                 (lambda (&rest _) (push 'dedup calls))))
        (tab-bar-rename)
        (expect (nreverse calls)
                :to-equal (list #'tab-bar-rename-tab 'dedup))))))

(describe "tab-bar-move-buffer-to-tab"
  ;; the doom.d original tested (length (window-list)) - always truthy -
  ;; so delete-window was dead code; the port fixes the branch
  (it "buries instead of deleting when the window is the only one"
    (let (buried deleted)
      (cl-letf (((symbol-function 'window-list) (lambda (&rest _) '(w1)))
                ((symbol-function 'bury-buffer) (lambda (&rest _) (setq buried t)))
                ((symbol-function 'delete-window) (lambda (&rest _) (setq deleted t)))
                ((symbol-function 'call-interactively) #'ignore)
                ((symbol-function 'split-window-sensibly) #'ignore)
                ((symbol-function 'switch-to-buffer) #'ignore)
                ((symbol-function 'goto-char) #'ignore))
        (tab-bar-move-buffer-to-tab)
        (expect buried :to-be t)
        (expect deleted :to-be nil))))

  (it "deletes the window when others remain"
    (let (buried deleted)
      (cl-letf (((symbol-function 'window-list) (lambda (&rest _) '(w1 w2)))
                ((symbol-function 'bury-buffer) (lambda (&rest _) (setq buried t)))
                ((symbol-function 'delete-window) (lambda (&rest _) (setq deleted t)))
                ((symbol-function 'call-interactively) #'ignore)
                ((symbol-function 'split-window-sensibly) #'ignore)
                ((symbol-function 'switch-to-buffer) #'ignore)
                ((symbol-function 'goto-char) #'ignore))
        (tab-bar-move-buffer-to-tab)
        (expect deleted :to-be t)
        (expect buried :to-be nil))))

  (it "picks the tab, splits there, shows the buffer at its old point"
    (with-temp-buffer
      (insert "some text")
      (goto-char 3)
      (let ((buf (current-buffer))
            calls)
        (cl-letf (((symbol-function 'window-list) (lambda (&rest _) '(w1)))
                  ((symbol-function 'bury-buffer) #'ignore)
                  ((symbol-function 'call-interactively)
                   (lambda (fn &rest _) (push (list 'pick fn) calls)))
                  ((symbol-function 'split-window-sensibly)
                   (lambda (&rest _) (push 'split calls)))
                  ((symbol-function 'switch-to-buffer)
                   (lambda (b &rest _) (push (list 'show b) calls)))
                  ((symbol-function 'goto-char)
                   (lambda (pos) (push (list 'goto pos) calls))))
          (tab-bar-move-buffer-to-tab)
          (expect (nreverse calls)
                  :to-equal `((pick tab-bar-select-tab-by-name) split
                              (show ,buf) (goto 3))))))))

(describe "tab-bar-kill-project-buffers"
  (it "kills project buffers, then the tab"
    (let (calls)
      (cl-letf (((symbol-function 'project-kill-buffers)
                 (lambda (&rest _) (push 'project-kill calls)))
                ((symbol-function 'tab-bar-kill-tab)
                 (lambda () (push 'tab-kill calls))))
        (tab-bar-kill-project-buffers)
        (expect (nreverse calls) :to-equal '(project-kill tab-kill))))))

(describe "tab-bar-find-buffer-in-tabs"
  ;; consult isn't installed in the batch tier; the fake feature keeps the
  ;; fn's (require 'consult) inert while cl-letf provides the pieces
  (it "switches to the owning tab by name"
    (with-fake-feature 'consult
      (let ((buf (generate-new-buffer " *fixture*"))
            asked switched)
        (unwind-protect
            (cl-letf (((symbol-function 'consult-buffer)
                       (lambda () (funcall (symbol-function 'consult--buffer-action) buf)))
                      ((symbol-function 'tab-bar-get-buffer-tab)
                       (lambda (b) (setq asked b) '(tab (name . "T2"))))
                      ((symbol-function 'tab-bar-switch-to-tab)
                       (lambda (name) (setq switched name))))
              (tab-bar-find-buffer-in-tabs)
              (expect asked :to-be buf)
              (expect switched :to-equal "T2"))
          (kill-buffer buf)))))

  ;; a recent file or a bookmark opens through another consult action
  (it "asks about no buffer when consult picked none"
    (with-fake-feature 'consult
      (let ((asked 'untouched))
        (cl-letf (((symbol-function 'consult-buffer) #'ignore)
                  ((symbol-function 'tab-bar-get-buffer-tab)
                   (lambda (b) (setq asked b) nil)))
          (tab-bar-find-buffer-in-tabs)
          (expect asked :to-be nil)))))

  (it "selects the buffer's window when the current tab owns it"
    (with-fake-feature 'consult
      (let ((buf (generate-new-buffer " *fixture*"))
            selected switched)
        (unwind-protect
            (cl-letf (((symbol-function 'consult-buffer)
                       (lambda () (funcall (symbol-function 'consult--buffer-action) buf)))
                      ((symbol-function 'tab-bar-get-buffer-tab)
                       (lambda (_) '(current-tab (name . "T1"))))
                      ((symbol-function 'get-buffer-window) (lambda (_) 'win))
                      ((symbol-function 'select-window)
                       (lambda (w) (setq selected w)))
                      ((symbol-function 'tab-bar-switch-to-tab)
                       (lambda (name) (setq switched name))))
              (tab-bar-find-buffer-in-tabs)
              (expect selected :to-be 'win)
              (expect switched :to-be nil))
          (kill-buffer buf)))))

  (it "does nothing when no tab owns the selection"
    (with-fake-feature 'consult
      (let ((buf (generate-new-buffer " *fixture*"))
            acted)
        (unwind-protect
            (cl-letf (((symbol-function 'consult-buffer)
                       (lambda () (funcall (symbol-function 'consult--buffer-action) buf)))
                      ((symbol-function 'tab-bar-get-buffer-tab) #'ignore)
                      ((symbol-function 'select-window)
                       (lambda (&rest _) (setq acted t)))
                      ((symbol-function 'tab-bar-switch-to-tab)
                       (lambda (&rest _) (setq acted t))))
              (tab-bar-find-buffer-in-tabs)
              (expect acted :to-be nil))
          (kill-buffer buf))))))

(describe "tab-bar-name-fn"
  ;; magit isn't installed in the batch tier
  (it "names gh-notify buffers after the buffer"
    (with-fake-feature 'magit
      (with-temp-buffer
        (setq major-mode 'gh-notify-mode)
        (cl-letf (((symbol-function 'magit-get-current-branch) #'ignore)
                  ((symbol-function 'project-current) #'ignore))
          (expect (tab-bar-name-fn) :to-equal (buffer-name))))))

  (it "names project file buffers root ▸ branch"
    (with-fake-feature 'magit
      (with-temp-buffer
        (cl-letf (((symbol-function 'buffer-file-name)
                   (lambda (&optional _) "/repo/src/file.el"))
                  ((symbol-function 'magit-get-current-branch) (lambda () "main"))
                  ((symbol-function 'magit-rev-parse) (lambda (_) "."))
                  ((symbol-function 'project-current) (lambda (&rest _) 'proj))
                  ((symbol-function 'project-root) (lambda (_) "/repo/")))
          (expect (tab-bar-name-fn)
                  :to-equal (concat "repo" (string #xE0020) " ▸ main"))))))

  (it "names worktree checkouts after the container directory"
    (with-fake-feature 'magit
      (with-temp-buffer
        (cl-letf (((symbol-function 'buffer-file-name)
                   (lambda (&optional _) "/wt/feature-co/src/file.el"))
                  ((symbol-function 'magit-get-current-branch) (lambda () "feature"))
                  ;; rev-parse pointing outside .git = linked worktree
                  ((symbol-function 'magit-rev-parse)
                   (lambda (_) "/repo/.git/worktrees/feature-co"))
                  ((symbol-function 'project-current) (lambda (&rest _) 'proj))
                  ((symbol-function 'project-root) (lambda (_) "/wt/feature-co/")))
          (expect (tab-bar-name-fn)
                  :to-equal (concat "wt" (string #xE0020) " ▸ feature"))))))

  (it "loads magit before it asks for the branch"
    ;; magit-get-current-branch has no autoload
    (let (loaded)
      (with-temp-buffer
        (cl-letf* ((real-require (symbol-function 'require))
                   ((symbol-function 'require)
                    (lambda (feature &rest args)
                      (if (eq feature 'magit)
                          (setq loaded t)
                        (apply real-require feature args))))
                   ((symbol-function 'buffer-file-name)
                    (lambda (&optional _) "/tmp/notes.txt"))
                   ((symbol-function 'magit-get-current-branch)
                    (lambda () (unless loaded (error "Magit is not loaded"))))
                   ((symbol-function 'project-current) #'ignore))
          (expect (tab-bar-name-fn) :to-equal "/tmp/")))))

  (it "falls back to the file directory outside projects"
    (with-fake-feature 'magit
      (with-temp-buffer
        (cl-letf (((symbol-function 'buffer-file-name)
                   (lambda (&optional _) "/tmp/notes.txt"))
                  ((symbol-function 'magit-get-current-branch) #'ignore)
                  ((symbol-function 'project-current) #'ignore))
          (expect (tab-bar-name-fn) :to-equal "/tmp/")))))

  (it "renders minibuffers as empty"
    (with-fake-feature 'magit
      (with-temp-buffer
        (cl-letf (((symbol-function 'buffer-name)
                   (lambda (&optional _) " *Minibuf-1*"))
                  ((symbol-function 'magit-get-current-branch) #'ignore)
                  ((symbol-function 'project-current) #'ignore))
          (expect (tab-bar-name-fn) :to-equal "")))))

  (cl-flet ((branch (name label) (concat name (string #xE0020) " ▸ " label)))
    (it "names a file in a repo subdirectory after the repo"
      ;; below the repo root, git answers an absolute path ending in .git
      (expect (tab-bar-tests--name
               :file "/repo/src/file.el" :branch "main"
               :rev-parse '(("--git-dir" . "/repo/.git")
                            ("--git-common-dir" . "/repo/.git"))
               :project "/repo/" :file-project "/repo/")
              :to-equal (list (branch "repo" "main") '(nil) '(nil "/repo/src/"))))

    (it "tells a linked worktree by its git dir outside the common one"
      (expect (car (tab-bar-tests--name
                    :file "/wt/co/src/file.el" :branch "feature"
                    :rev-parse '(("--git-dir" . "/repo/.git/worktrees/co")
                                 ("--git-common-dir" . "/repo/.git"))
                    :project "/wt/co/" :file-project "/wt/co/"))
              :to-equal (branch "wt" "feature")))

    (it "names a dired buffer in a repo after the repo"
      (expect (car (tab-bar-tests--name
                    :mode 'dired-mode :branch "main"
                    :rev-parse '(("--git-dir" . ".") ("--git-common-dir" . "."))
                    :project "/repo/"))
              :to-equal (branch "repo" "main")))

    (it "names a file in a project without git after the project"
      (expect (car (tab-bar-tests--name :file "/proj/src/a.el"
                                        :project "/proj/" :file-project "/proj/"))
              :to-equal "proj"))

    (it "names a buffer without a file after itself, inside a project too"
      (expect (car (tab-bar-tests--name :name "*Messages*" :project "/repo/"))
              :to-equal "*Messages*"))

    (it "names the tab when git answers nothing about its dirs"
      (expect (car (tab-bar-tests--name
                    :file "/repo/src/file.el" :branch "main"
                    :project "/repo/" :file-project "/repo/"))
              :to-match " ▸ main\\'"))))

(describe "tab-bar-hints-off-h"
  (it "turns hints off and unhooks itself"
    (let ((tab-bar-tab-hints t)
          (transient-exit-hook nil))
      (add-hook 'transient-exit-hook #'tab-bar-hints-off-h)
      (tab-bar-hints-off-h)
      (expect tab-bar-tab-hints :to-be nil)
      (expect (memq #'tab-bar-hints-off-h transient-exit-hook) :to-be nil))))

(describe "tab-bar-transient layout"
  (it "references only defined commands (lambda suffixes aside)"
    (let ((cmds (seq-filter #'symbolp
                            (transient-layout-commands
                             (get 'tab-bar-transient 'transient--layout)))))
      (expect cmds :not :to-be nil)
      (expect (seq-remove #'fboundp cmds) :to-equal nil)))

  (it "covers exactly the expected command set"
    (expect (seq-uniq (tab-bar-tests--layout-symbols 'tab-bar-transient))
            :to-have-same-items-as
            '(tab-bar-switch-to-recent-tab
              tab-bar-switch-to-prev-tab tab-bar-switch-to-next-tab
              tab-move-left tab-move-right tab-bar-move-window-to-tab
              tab-bar-add-new-tab tab-bar-duplicate tab-bar-rename
              tab-bar-select-tab-by-name tab-bar-move-buffer-to-tab
              tab-bar-find-buffer-in-tabs tab-bar-kill-project-buffers
              window-undo window-redo tab-bar-kill-tab tab-undo
              tab-bar-new-tab-transient restore-desktop-and-tabs
              quicksave-session))))

(describe "tab-bar-new-tab-transient layout"
  ;; consult/vulpea/gptel suffixes aren't loadable in batch; the exact
  ;; key/command set is the rot net, fboundp coverage is probe territory
  (it "covers exactly the expected command set"
    ;; go-jira-browse-default-board rides the darwin-only [:if ...] column;
    ;; the layout walk ignores :if predicates, so it's always in the set.
    (expect (seq-uniq (tab-bar-tests--layout-symbols 'tab-bar-new-tab-transient))
            :to-have-same-items-as
            '(vulpea-find vulpea-backlinks open-gptel gh-notify telega
              gnus find-in-config-dir go-jira-browse-default-board
              consult-zoxide consult-buffer consult-recent-file tab-bar-kill-tab)))

  (it "opens today's work journal and asks for the personal journal date"
    (let ((suffixes (transient-layout-suffix-alist
                     (get 'tab-bar-new-tab-transient 'transient--layout)))
          calls)
      (cl-letf (((symbol-function 'open-journal)
                 (lambda (&rest args) (push (cons 'open-journal args) calls)))
                ((symbol-function 'open-journal-date)
                 (lambda (&rest args) (push (cons 'open-journal-date args) calls))))
        (funcall (car (rassoc "work note" suffixes)))
        (funcall (car (rassoc "personal note" suffixes))))
      (expect (nreverse calls)
              :to-equal '((open-journal work) (open-journal-date personal))))))

(describe "desktop quarantine"
  (it "desktop-path points into the (sandboxed) state dir"
    (expect desktop-path :to-equal (list doom-state-dir))))
