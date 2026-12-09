;;; tests/bindings/autoload-tests.el --- bindings/autoload.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(defvar org-directory)

(load-module-file "modules/bindings/autoload.el")

;; The wrappers (require 'consult) before calling consult commands; consult
;; is not installed in the batch tier. Satisfy the require and stub the
;; commands per spec.
(provide 'consult)

(describe "delete-backward-word"
  (it "deletes a word without touching the kill-ring"
    (let ((kill-ring '("preexisting"))
          (kill-ring-yank-pointer nil))
      (with-temp-buffer
        (insert "foo bar")
        (delete-backward-word 1)
        (expect (buffer-string) :to-equal "foo "))
      (expect kill-ring :to-equal '("preexisting"))))
  (it "deletes through kill-region, which records itself as the command"
    (let ((kill-ring nil)
          (this-command nil))
      (with-temp-buffer
        (insert "foo bar")
        (delete-backward-word 1))
      (expect this-command :to-be 'kill-region))))

(defun bindings-tests--required (fn &rest args)
  "Features required while FN runs on ARGS, with every require a no-op."
  (let ((required nil))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _) (push feature required) feature)))
      (apply fn args))
    required))

(describe "requires before the package call"
  (it "search-in-dir loads consult"
    (cl-letf (((symbol-function 'consult-ripgrep) #'ignore))
      (expect (bindings-tests--required #'search-in-dir "/tmp/") :to-contain 'consult)))
  (it "search-buffer loads consult"
    (cl-letf (((symbol-function 'consult-line) #'ignore))
      (with-temp-buffer
        (expect (bindings-tests--required #'search-buffer) :to-contain 'consult))))
  (it "find-file-under-here loads consult"
    (cl-letf (((symbol-function 'consult-find) #'ignore))
      (expect (bindings-tests--required #'find-file-under-here) :to-contain 'consult)))
  (it "search-notes-for-symbol-at-point loads org"
    (cl-letf (((symbol-function 'consult-ripgrep) #'ignore)
              (org-directory "/tmp/notes/"))
      (expect (bindings-tests--required #'search-notes-for-symbol-at-point "x")
              :to-contain 'org))))

(describe "project and directory commands"
  (it "search-other-cwd searches the prompted directory"
    (let (got prompts)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial))))
                ((symbol-function 'read-directory-name)
                 (lambda (prompt &rest _) (push prompt prompts) "/tmp/picked/")))
        (search-other-cwd))
      (expect got :to-equal '("/tmp/picked/" nil))
      (expect prompts :to-equal '("Search directory: "))))
  (it "search-project-for-symbol-at-point searches the project root for the symbol"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial))))
                ((symbol-function 'doom-project-root) (lambda (&rest _) "/tmp/proj/")))
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert "needle-two")
          (goto-char (point-min))
          (call-interactively #'search-project-for-symbol-at-point)))
      (expect got :to-equal '("/tmp/proj/" "needle-two"))))
  (it "search-project-for-symbol-at-point passes an empty string off a symbol"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial))))
                ((symbol-function 'doom-project-root) #'ignore))
        (with-temp-buffer
          (let ((default-directory "/tmp/cwd/"))
            (call-interactively #'search-project-for-symbol-at-point))))
      (expect got :to-equal '("/tmp/cwd/" ""))))
  (it "find-file-under-here finds under default-directory"
    (let (got)
      (cl-letf (((symbol-function 'consult-find) (lambda (dir) (setq got dir))))
        (let ((default-directory "/tmp/here/"))
          (find-file-under-here)))
      (expect got :to-equal "/tmp/here/")))
  (it "dired-prompt opens dired in the prompted directory"
    (let (got)
      (cl-letf (((symbol-function 'dired) (lambda (dir) (setq got dir)))
                ((symbol-function 'read-directory-name) (lambda (&rest _) "/tmp/d/")))
        (call-interactively #'dired-prompt))
      (expect got :to-equal "/tmp/d/")))
  (it "browse-project runs find-file from the project root"
    (let (got)
      (cl-letf (((symbol-function 'doom-project-root) (lambda (&rest _) "/tmp/proj/"))
                ((symbol-function 'call-interactively)
                 (lambda (cmd &rest _) (setq got (list cmd default-directory)))))
        (browse-project))
      (expect got :to-equal '(find-file "/tmp/proj/"))))
  (it "browse-project falls back to default-directory outside projects"
    (let (got)
      (cl-letf (((symbol-function 'doom-project-root) #'ignore)
                ((symbol-function 'call-interactively)
                 (lambda (cmd &rest _) (setq got (list cmd default-directory)))))
        (let ((default-directory "/tmp/cwd/"))
          (browse-project)))
      (expect got :to-equal '(find-file "/tmp/cwd/"))))
  (it "browse-in-other-project runs find-file from the prompted project"
    (let (got)
      (cl-letf (((symbol-function 'project-prompt-project-dir) (lambda () "/tmp/other/"))
                ((symbol-function 'call-interactively)
                 (lambda (cmd &rest _) (setq got (list cmd default-directory)))))
        (browse-in-other-project))
      (expect got :to-equal '(find-file "/tmp/other/"))))
  (it "find-file-in-other-project runs project-find-file in the prompted project"
    (let (got)
      (cl-letf (((symbol-function 'project-prompt-project-dir) (lambda () "/tmp/other/"))
                ((symbol-function 'call-interactively)
                 (lambda (cmd &rest _) (setq got (list cmd default-directory)))))
        (find-file-in-other-project))
      (expect got :to-equal '(project-find-file "/tmp/other/")))))

(describe "restart-server"
  (it "deletes the server, waits until it stops, then starts it"
    (require 'server)
    (let ((calls nil)
          (running '(t t nil)))
      ;; every server function stubbed: the real ones would touch the user's socket
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _) (push (list 'require feature) calls)))
                ((symbol-function 'server-force-delete)
                 (lambda (&rest _) (push 'delete calls)))
                ((symbol-function 'server-running-p)
                 (lambda (&rest _) (push 'running-p calls) (pop running)))
                ((symbol-function 'sleep-for)
                 (lambda (secs &rest _) (push (list 'sleep secs) calls)))
                ((symbol-function 'server-start)
                 (lambda (&rest _) (push 'start calls))))
        (restart-server))
      (expect (nreverse calls)
              :to-equal '((require server) delete running-p (sleep 1)
                          running-p (sleep 1) running-p start)))))

(describe "yank-buffer-path-relative-to-project"
  (it "yanks the path relative to the project root"
    (let (got)
      (cl-letf (((symbol-function 'doom-project-root) (lambda (&rest _) "/tmp/proj/"))
                ((symbol-function 'yank-buffer-path) (lambda (&rest args) (setq got args))))
        (yank-buffer-path-relative-to-project))
      (expect got :to-equal '("/tmp/proj/")))))

(describe "delete-trailing-newlines"
  (it "trims trailing blank lines down to the final newline"
    (with-temp-buffer
      (insert "a\nb\n\n\n\n")
      (goto-char (point-min))
      (delete-trailing-newlines)
      (expect (buffer-string) :to-equal "a\nb\n")
      (expect (point) :to-equal (point-min))))
  (it "leaves a buffer without trailing blank lines alone"
    (with-temp-buffer
      (insert "a\nb\n")
      (delete-trailing-newlines)
      (expect (buffer-string) :to-equal "a\nb\n"))))

(describe "search wrappers"
  (it "search-cwd searches default-directory"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial)))))
        (let ((default-directory test-sandbox-dir))
          (search-cwd))
        (expect got :to-equal (list test-sandbox-dir nil)))))
  (it "search-emacsd searches user-emacs-directory"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial)))))
        (search-emacsd)
        (expect got :to-equal (list user-emacs-directory nil)))))
  (it "search-project falls back to default-directory outside projects"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial)))))
        (let ((default-directory test-sandbox-dir))
          (search-project))
        (expect got :to-equal (list test-sandbox-dir nil)))))
  (it "search-other-project searches the prompted project"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial))))
                ((symbol-function 'project-prompt-project-dir)
                 (lambda () "/tmp/other-project/")))
        (search-other-project)
        (expect got :to-equal '("/tmp/other-project/" nil)))))
  (it "search-notes-for-symbol-at-point searches org-directory for the symbol"
    (let (got)
      (cl-letf (((symbol-function 'consult-ripgrep)
                 (lambda (dir &optional initial) (setq got (list dir initial)))))
        (with-temp-buffer
          (insert "needle")
          (goto-char (point-min))
          (call-interactively #'search-notes-for-symbol-at-point))
        (expect got :to-equal (list org-directory "needle")))))
  (it "search-buffer prefills the active region"
    (let (got)
      (cl-letf (((symbol-function 'consult-line)
                 (lambda (&rest args) (setq got args))))
        (with-temp-buffer
          (setq-local transient-mark-mode t)
          (insert "needle in a haystack")
          (goto-char (point-min))
          (push-mark (point) t t)
          (goto-char (+ (point-min) 6))
          (search-buffer))
        (expect got :to-equal '("needle")))))
  (it "search-buffer passes nothing without a region"
    (let ((got 'untouched))
      (cl-letf (((symbol-function 'consult-line)
                 (lambda (&rest args) (setq got args))))
        (with-temp-buffer
          (insert "nothing marked")
          (search-buffer))
        (expect got :to-equal nil)))))

(describe "yank-buffer-path"
  ;; general/yank-path-tests.el loads yank-path.el in this same process,
  ;; installing its :override advice; lift it to test the underlying command.
  (before-each
    (advice-remove 'yank-buffer-path 'yank-path--buffer-path-a))
  (after-each
    (when (fboundp 'yank-path--buffer-path-a)
      (advice-add 'yank-buffer-path :override #'yank-path--buffer-path-a)))
  ;; file-truename on the fixtures: doom-defaults sets
  ;; find-file-visit-truename, and macOS temp dirs are symlinks
  ;; (/var -> /private/var).
  (it "kills the abbreviated file path"
    (let ((f (file-truename (make-temp-file "yank-probe")))
          (kill-ring nil)
          (kill-ring-yank-pointer nil))
      (unwind-protect
          (with-current-buffer (find-file-noselect f)
            (let ((messages nil))
              (cl-letf (((symbol-function 'message)
                         (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
                (yank-buffer-path))
              (expect messages :to-equal
                      (list (format "Copied path: %s" (abbreviate-file-name f)))))
            (expect (car kill-ring) :to-equal (abbreviate-file-name f)))
        (when-let* ((buf (get-file-buffer f))) (kill-buffer buf))
        (delete-file f))))
  (it "resolves relative to ROOT when given"
    (let ((f (file-truename (make-temp-file "yank-probe")))
          (kill-ring nil)
          (kill-ring-yank-pointer nil))
      (unwind-protect
          (with-current-buffer (find-file-noselect f)
            (yank-buffer-path (file-name-directory f))
            (expect (car kill-ring)
                    :to-equal (file-name-nondirectory f)))
        (when-let* ((buf (get-file-buffer f))) (kill-buffer buf))
        (delete-file f))))
  (it "signals a user-error in non-file buffers"
    (with-temp-buffer
      (expect (yank-buffer-path) :to-throw 'user-error))))

(describe "bol-bot-eot-eol"
  (it "ends text at a comment opener that follows it with no space"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "a;")
      (expect (nth 2 (bol-bot-eot-eol 1)) :to-equal 2)))

  (it "ends text before a two-character comment opener"
    (with-temp-buffer
      (c-mode)
      (insert "a// x")
      (expect (nth 2 (bol-bot-eot-eol 1)) :to-equal 2)))

  (it "measures the line at POS, not the line at point"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "x\n  ab  ;; c")
      (goto-char (point-min))
      (expect (bol-bot-eot-eol 6) :to-equal '(3 5 7 13))
      (expect (point) :to-equal (point-min))))

  (it "keeps a line inside a comment that opened on an earlier line at bol"
    (with-temp-buffer
      (c-mode)
      (insert "/* a\nbbb\n*/")
      (expect (bol-bot-eot-eol 7) :to-equal '(6 6 6 9))))

  (it "keeps a line that is all comment at bol"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert ";; abc")
      (expect (bol-bot-eot-eol 3) :to-equal '(1 1 1 7))))

  (it "finds the comment by regexp when comment-use-syntax is off"
    (with-temp-buffer
      (setq-local comment-use-syntax nil
                  comment-start "#"
                  comment-start-skip "#+ *")
      (insert "foo  # bar")
      (expect (bol-bot-eot-eol (point-max)) :to-equal '(1 1 6 11))
      (erase-buffer)
      (insert "foo bar")
      (expect (bol-bot-eot-eol (point-max)) :to-equal '(1 1 8 8))))

  (it "ends a comment regexp match at its first group when it has one"
    (with-temp-buffer
      (setq-local comment-use-syntax nil
                  comment-start "#"
                  comment-start-skip "\\(foo\\) *#+ *")
      (insert "foo  # bar")
      (expect (nth 2 (bol-bot-eot-eol 1)) :to-equal 4)))

  (it "measures visual lines under visual-line-mode"
    ;; batch Emacs moves by visual lines oddly, so check only what holds in a GUI too
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (insert (string-join (make-list 40 "word") " "))
      (let* ((pos (+ (point-min) 102))
             (logical (bol-bot-eot-eol pos))
             (boundary-p (lambda (p)
                           (and (integerp p)
                                (<= (point-min) p (point-max))
                                (or (memq (char-after p) '(?\s nil))
                                    (memq (char-before p) '(?\s nil)))))))
        (visual-line-mode 1)
        (pcase-let ((`(,bol ,_bot ,_eot ,eol) (bol-bot-eot-eol pos)))
          (expect logical :to-equal (list 1 1 (point-max) (point-max)))
          (expect (funcall boundary-p bol) :to-be-truthy)
          (expect (funcall boundary-p eol) :to-be-truthy)
          (expect (< 1 bol pos) :to-be-truthy)
          (expect (< eol (point-max)) :to-be-truthy)))))

  (it "puts eot after the last non-blank char before any comment"
    (tc/checking "eot" (:num-tests 100 :max-size 20)
        [indent (gen/elements '("" " " "   "))
         code (gen/fmap (lambda (parts) (apply #'concat parts))
                        (gen/list (gen/elements '("a" "(" ")" " " "x"))))
         comment (gen/elements '("" ";" "; c" ";; x y"))]
      (with-temp-buffer
        (emacs-lisp-mode)
        (let ((line (concat indent code comment)))
          (insert "x\n" line "\nx")
          (pcase-let ((`(,bol ,bot ,eot ,eol) (bol-bot-eot-eol 3)))
            (expect bol :to-equal 3)
            (expect eol :to-equal (+ 3 (length line)))
            (expect bot :to-equal
                    (+ 3 (- (length line) (length (string-trim-left line "[ \t]+")))))
            (expect eot :to-equal
                    (+ 3 (length (string-trim-right (concat indent code) " +"))))))))))

(describe "backward-to-bol-or-indent"
  (it "cycles mid-line -> indentation -> bol -> back to indentation"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "  foo")
      (let ((backward-to-bol--last-pt nil))
        (goto-char (point-max))                 ; after "foo"
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 3)            ; bot: before "f"
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 1)            ; bol
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 3)))))        ; bounce back to stored pt

(describe "backward-to-bol-or-indent from inside the indentation"
  (it "bounces back to the stored column, then forgets it"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "    foo")
      (let ((backward-to-bol--last-pt nil))
        (goto-char 2)
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 1)
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 2)
        (expect backward-to-bol--last-pt :to-be nil)
        (goto-char 1)
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 5))))

  (it "ignores a column stored on another line"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "    foo\n  bar")
      (let ((backward-to-bol--last-pt nil))
        (goto-char 2)
        (backward-to-bol-or-indent)
        (goto-char (line-beginning-position 2))
        (backward-to-bol-or-indent)
        (expect (point) :to-equal 11)
        (expect backward-to-bol--last-pt :to-be nil)))))

(describe "forward-to-last-non-comment-or-eol"
  (it "jumps mid-line to the last non-comment char, then eol"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(foo) ;; bar")
      (let ((forward-to-eol--last-pt nil))
        (goto-char 2)
        (forward-to-last-non-comment-or-eol)
        (expect (point) :to-equal 6)            ; eot: after ")"
        (forward-to-last-non-comment-or-eol)
        (expect (point) :to-equal (line-end-position)))))

  (it "bounces back from eol to the stored position (doom rot fix)"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(foo) ;; bar")
      (let ((forward-to-eol--last-pt nil)
            (inside-comment 10))                ; on "b" of bar
        (goto-char inside-comment)
        (forward-to-last-non-comment-or-eol)
        (expect (point) :to-equal (line-end-position))
        ;; the doom.d original stored this in the backward mover's
        ;; variable, so this bounce always landed on eot instead
        (forward-to-last-non-comment-or-eol)
        (expect (point) :to-equal inside-comment)
        (expect forward-to-eol--last-pt :to-be nil)
        (goto-char (line-end-position))
        (forward-to-last-non-comment-or-eol)
        (expect (point) :to-equal 6)))))

(describe "backward-kill-to-bol-and-indent"
  (it "kills to bol (delete-region path without evil)"
    (with-temp-buffer
      (fundamental-mode)
      (insert "first\nsecond line")
      (goto-char (point-max))
      (backward-kill-to-bol-and-indent)
      (expect (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))
              :to-match "^[ \t]*$")))

  (it "reindents what is left of a line with text"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(progn\nfoo bar")
      (goto-char (- (point-max) 4))
      (backward-kill-to-bol-and-indent)
      (expect (buffer-substring-no-properties (line-beginning-position) (point-max))
              :to-equal "  bar")))

  (it "reindents a line whose text all lies before point"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(progn\nfoo")
      (backward-kill-to-bol-and-indent)
      (expect (buffer-substring-no-properties (line-beginning-position) (point-max))
              :to-equal "  ")))

  (it "leaves a blank line empty"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(progn\n    ")
      (backward-kill-to-bol-and-indent)
      (expect (buffer-substring-no-properties (line-beginning-position) (point-max))
              :to-equal ""))))

(describe "newline-below / newline-above"
  (it "newline-below opens an indented line after the current one"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(a)\n(b)")
      (goto-char 2)
      (newline-below)
      (expect (count-lines (point-min) (point-max)) :to-equal 3)
      (expect (line-number-at-pos) :to-equal 2)
      (expect (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))
              :to-equal "")))

  (it "newline-above opens an indented line before the current one"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(a)")
      (goto-char 2)
      (newline-above)
      (expect (count-lines (point-min) (point-max)) :to-equal 2)
      (expect (line-number-at-pos) :to-equal 1)
      (expect (buffer-substring-no-properties
               (point-min) (line-end-position))
              :to-equal "")))

  (it "newline-above indents the new line"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(progn\n  foo)")
      (newline-above)
      (expect (line-number-at-pos) :to-equal 2)
      (expect (buffer-substring-no-properties (line-beginning-position) (line-end-position))
              :to-equal "  "))))

(describe "comment-current-line"
  (it "comments and uncomments in place, point stays on the line"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(foo)\n(bar)")
      (goto-char 3)
      (comment-current-line)
      (expect (line-number-at-pos) :to-equal 1)
      (expect (buffer-substring-no-properties 1 (line-end-position))
              :to-match "^;+ ?(foo)")
      (comment-current-line)
      (expect (buffer-substring-no-properties 1 (line-end-position))
              :to-equal "(foo)"))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
