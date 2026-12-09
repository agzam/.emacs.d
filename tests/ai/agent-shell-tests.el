;;; tests/ai/agent-shell-tests.el --- ai/autoload/agent-shell.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/ai/autoload/agent-shell.el")

(defvar agent-shell-ui--fold-toggle-state nil)

(defun agent-shell-tests--subdir (cwd subdir)
  "What `agent-shell-data-subdir' returns for SUBDIR in a shell started in CWD."
  ;; agent-shell is absent here
  (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () cwd)))
    (agent-shell-data-subdir subdir)))

(defun agent-shell-tests--toggle-state (command)
  "The fold state that the toggle finds when COMMAND calls it, and the call count."
  (let ((agent-shell-ui--fold-toggle-state nil)
        (seen nil))
    (cl-letf (((symbol-function 'agent-shell-ui-toggle-all-fragments)
               (lambda () (push agent-shell-ui--fold-toggle-state seen))))
      (funcall command))
    seen))

(describe "agent-shell-data-subdir"
  (it "puts a shell's data under the data dir, in a directory named after the project"
    (expect (agent-shell-tests--subdir "/Users/me/work/repo/" "transcripts")
            :to-equal (file-name-concat doom-data-dir "agent-shell"
                                        "Users-me-work-repo" "transcripts")))

  (it "gives each project its own directory, trailing slash or not"
    (expect (agent-shell-tests--subdir "/w/a/" "transcripts")
            :not :to-equal (agent-shell-tests--subdir "/w/b/" "transcripts"))
    (expect (agent-shell-tests--subdir "/w/a" "transcripts")
            :to-equal (agent-shell-tests--subdir "/w/a/" "transcripts")))

  (it "names the project directory after every component of the cwd, in order"
    (tc/checking "one component per project" (:num-tests 100 :max-size 10)
        [parts (gen/not-empty (gen/list (gen/not-empty gen/string-alphanumeric)))
         slash gen/boolean]
      (let* ((cwd (concat "/" (string-join parts "/") (if slash "/" "")))
             (dir (agent-shell-tests--subdir cwd "x"))
             (project (directory-file-name (file-name-directory dir))))
        (expect (file-name-nondirectory dir) :to-equal "x")
        (expect (file-name-directory project)
                :to-equal (file-name-as-directory
                           (file-name-concat doom-data-dir "agent-shell")))
        (expect (split-string (file-name-nondirectory project) "-")
                :to-equal parts)))))

(describe "agent-shell-fold-all"
  (it "toggles from the expanded state, so every section collapses"
    (expect (agent-shell-tests--toggle-state #'agent-shell-fold-all)
            :to-equal '(expanded))))

(describe "agent-shell-reveal-all"
  (it "toggles from the collapsed state, so every section expands"
    (expect (agent-shell-tests--toggle-state #'agent-shell-reveal-all)
            :to-equal '(collapsed))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
