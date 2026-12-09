;;; tests/general/misc-tests.el --- general/autoload/misc.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; misc.el's `open-circleci-log' expands the elisp module's `let-plist'.
(load-module-file "modules/elisp/autoload/let-plist.el")
(load-module-file "modules/general/autoload/misc.el")

(defmacro with-captured-messages (var &rest body)
  "Run BODY with `message' collecting its formatted strings into VAR, oldest first."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (setq ,var (append ,var (list (apply #'format fmt args)))))))
       ,@body)))

(defconst misc-tests-paragraph-gen
  (gen/fmap (lambda (lines) (string-join lines "\n"))
            (gen/vector (gen/fmap (lambda (words) (string-join words " "))
                                  (gen/vector (gen/elements '("a" "bc" "def")) 1 3))
                        1 3))
  "Paragraphs of one to three lines of words.")

(s/def :circleci/org stringp)
(s/def :circleci/repo stringp)
(s/def :circleci/build (s/and stringp (lambda (%) (string-match-p "\\`[0-9]+\\'" %))))
(s/def :circleci/job (s/nilable (s/and stringp (lambda (%) (string-match-p "\\`[0-9]+\\'" %)))))
(s/def :circleci/info (s/keys :req-un [:circleci/org :circleci/repo :circleci/build :circleci/job]))

(describe "parse-circleci-url"
  (it "extracts org, repo and build number"
    (expect (parse-circleci-url
             "https://app.circleci.com/pipelines/project/github/acme/widget/1234")
            :to-equal '(:org "acme" :repo "widget" :build "1234" :job nil)))
  (it "extracts the job number from output URLs"
    (expect (parse-circleci-url
             "https://circleci.com/api/v1.1/project/github/acme/widget/1234/output/567/0")
            :to-equal '(:org "acme" :repo "widget" :build "1234" :job "567")))
  (it "returns nil for non-CircleCI URLs"
    (expect (parse-circleci-url "https://example.com/foo/bar") :to-be nil))
  (it "reads back the parts any CircleCI url is built from"
    (tc/checking "circleci url round trip" (:num-tests 100 :max-size 20)
        [org (gen/not-empty gen/string-alphanumeric)
         repo (gen/not-empty gen/string-alphanumeric)
         build gen/nat
         job (gen/one-of [(gen/return nil) gen/nat])]
      (let* ((url (format "https://circleci.com/api/v1.1/project/github/%s/%s/%d%s"
                          org repo build (if job (format "/output/%d/0" job) "")))
             (info (parse-circleci-url url)))
        (expect info :to-conform-to :circleci/info)
        (expect info :to-equal (list :org org :repo repo
                                     :build (number-to-string build)
                                     :job (and job (number-to-string job))))))))

(describe "org-wrap-in-block"
  (it "wraps the region in begin/end markers"
    (with-temp-buffer
      (insert "hello world")
      (let ((transient-mark-mode t))
        (set-mark (point-min))
        (goto-char (point-max))
        (activate-mark)
        (org-wrap-in-block 'quote))
      (expect (buffer-string)
              :to-equal "#+begin_quote\nhello world\n#+end_quote")))
  (it "leaves point ready for the src language, in insert state"
    (with-temp-buffer
      (insert "x")
      (let ((transient-mark-mode t)
            (inserted nil))
        (set-mark (point-min))
        (goto-char (point-max))
        (activate-mark)
        (cl-letf (((symbol-function 'evil-insert-state)
                   (lambda (&rest _) (setq inserted t))))
          (org-wrap-in-block 'src))
        (expect inserted :to-be t)
        (expect (buffer-string) :to-equal "#+begin_src \nx\n#+end_src"))))
  (it "wraps a lone paragraph that starts the buffer"
    (with-temp-buffer
      (insert "a")
      (goto-char (point-min))
      (let ((transient-mark-mode nil))
        (org-wrap-in-block "quote"))
      (expect (buffer-string) :to-equal "#+begin_quote\na\n#+end_quote")))
  (it "wraps the paragraph between blank lines and leaves point alone"
    (with-temp-buffer
      (insert "x\n\nab\ncd\n\ny")
      (goto-char 5)
      (let ((transient-mark-mode nil))
        (org-wrap-in-block "quote"))
      (expect (buffer-string)
              :to-equal "x\n\n#+begin_quote\nab\ncd\n#+end_quote\n\ny")
      (expect (point) :to-equal (+ 5 (length "#+begin_quote\n")))))
  (it "wraps exactly the paragraph at point, wherever point sits in it"
    (tc/checking "paragraph wrap" (:num-tests 100 :max-size 20)
        [paragraphs (gen/vector misc-tests-paragraph-gen 1 3)
         pick gen/nat
         offset gen/nat
         trailing gen/boolean]
      (let* ((paragraphs (append paragraphs nil))
             (i (mod pick (length paragraphs)))
             (target (nth i paragraphs))
             (start (thread-last (seq-take paragraphs i)
                                 (mapcar (lambda (p) (+ 2 (length p))))
                                 (apply #'+)
                                 (1+)))
             (expected (concat (string-join
                                (append (seq-take paragraphs i)
                                        (list (concat "#+begin_example\n" target
                                                      "\n#+end_example"))
                                        (nthcdr (1+ i) paragraphs))
                                "\n\n")
                               (if trailing "\n" ""))))
        (with-temp-buffer
          (insert (string-join paragraphs "\n\n") (if trailing "\n" ""))
          (goto-char (+ start (mod offset (1+ (length target)))))
          (let ((transient-mark-mode nil))
            (org-wrap-in-block "example"))
          (expect (buffer-string) :to-equal expected))))))

(describe "toggle-indent-style"
  (it "flips indent-tabs-mode in the current buffer"
    (with-temp-buffer
      (setq indent-tabs-mode nil)
      (toggle-indent-style)
      (expect indent-tabs-mode :to-be t)
      (toggle-indent-style)
      (expect indent-tabs-mode :to-be nil)))
  (it "never touches the global default"
    (let ((default (default-value 'indent-tabs-mode)))
      (with-temp-buffer
        (toggle-indent-style)
        (expect (default-value 'indent-tabs-mode) :to-equal default))))
  (it "names the new style"
    (with-temp-buffer
      (setq indent-tabs-mode nil)
      (with-captured-messages messages
        (toggle-indent-style)
        (toggle-indent-style)
        (expect messages :to-equal '("Indent style: tabs" "Indent style: spaces"))))))

(describe "clone-indirect-buffer-de-activate-mark"
  (it "clones with the region off and turns it back on after"
    (with-temp-buffer
      (insert "some text")
      (let ((transient-mark-mode t)
            (seen 'never))
        (set-mark (point-min))
        (activate-mark)
        (cl-letf (((symbol-function 'clone-indirect-buffer)
                   (lambda () (interactive) (setq seen mark-active))))
          (clone-indirect-buffer-de-activate-mark))
        (expect seen :to-be nil)
        (expect mark-active :to-be t))))
  (it "leaves an inactive region inactive"
    (with-temp-buffer
      (insert "some text")
      (let ((transient-mark-mode t)
            (cloned nil))
        (set-mark (point-min))
        (deactivate-mark)
        (cl-letf (((symbol-function 'clone-indirect-buffer)
                   (lambda () (interactive) (setq cloned t))))
          (clone-indirect-buffer-de-activate-mark))
        (expect cloned :to-be t)
        (expect mark-active :to-be nil)))))

(defun misc-tests-narrower ()
  "Stand in for a narrowing command."
  (interactive))

(defun misc-tests-run-narrow (state selection highlights)
  "Narrow with evil in STATE, SELECTION and HIGHLIGHTS; return the calls made."
  (let ((calls nil))
    (dlet ((evil-state state)
           (evil-visual-selection selection)
           (evil-ex-active-highlights-alist highlights))
      (cl-letf (((symbol-function 'evil-ex-nohighlight)
                 (lambda () (push 'nohighlight calls)))
                ((symbol-function 'clone-indirect-buffer-de-activate-mark)
                 (lambda () (push 'clone calls)))
                ((symbol-function 'misc-tests-narrower)
                 (lambda () (interactive) (push 'narrow calls))))
        (with-captured-messages messages
          (narrow-to-indirect-buffer 'misc-tests-narrower "Thing")
          (list (reverse calls) messages))))))

(describe "narrow-to-indirect-buffer"
  (it "clones, then narrows the clone, and says what it narrowed to"
    (expect (misc-tests-run-narrow 'normal nil nil)
            :to-equal '((clone narrow) ("Thing narrowed to an indirect buffer"))))
  (it "clears search highlights first"
    (expect (car (misc-tests-run-narrow 'normal nil '((x))))
            :to-equal '(nohighlight clone narrow)))
  (it "narrows from a visual line selection"
    (expect (car (misc-tests-run-narrow 'visual 'line nil))
            :to-equal '(clone narrow)))
  (it "narrows a block selection under any other state"
    (expect (car (misc-tests-run-narrow 'normal 'block nil))
            :to-equal '(clone narrow)))
  (it "refuses a visual block selection"
    (expect (misc-tests-run-narrow 'visual 'block nil)
            :to-equal '(nil ("Cannot narrow to indirect buffer from visual block mode."))))
  (it "has a defun and a region flavor"
    (spy-on 'narrow-to-indirect-buffer)
    (narrow-to-defun-indirect-buffer)
    (narrow-to-region-indirect-buffer)
    (expect (spy-calls-all-args 'narrow-to-indirect-buffer)
            :to-equal '((narrow-to-defun "Function") (narrow-to-region "Region")))))

(describe "init-visual-line-keys"
  (it "moves by visual lines in visual-line-mode"
    (let ((bindings nil))
      (cl-letf (((symbol-function 'evil-define-minor-mode-key)
                 (lambda (&rest args) (push args bindings))))
        (init-visual-line-keys))
      (expect (reverse bindings)
              :to-equal
              `((motion visual-line-mode "j" evil-next-visual-line)
                (motion visual-line-mode "k" evil-previous-visual-line)
                (motion visual-line-mode ,(kbd "<down>") evil-next-visual-line)
                (motion visual-line-mode ,(kbd "<up>") evil-previous-visual-line))))))

(describe "toggle-visual-line-navigation"
  (it "toggles visual lines against truncation, rebinding the keys each time"
    (with-temp-buffer
      (let ((keys 0) (normalized 0))
        (cl-letf (((symbol-function 'init-visual-line-keys) (lambda () (cl-incf keys)))
                  ((symbol-function 'evil-normalize-keymaps) (lambda () (cl-incf normalized))))
          (with-captured-messages _
            (setq truncate-lines nil)
            (toggle-visual-line-navigation)
            (expect visual-line-mode :to-be-truthy)
            (expect truncate-lines :to-be nil)
            (toggle-visual-line-navigation)
            (expect visual-line-mode :to-be nil)
            (expect truncate-lines :to-be t)))
        (expect (list keys normalized) :to-equal '(2 2)))))
  (it "turns visual lines on for a positive argument, however often"
    (with-temp-buffer
      (cl-letf (((symbol-function 'init-visual-line-keys) #'ignore)
                ((symbol-function 'evil-normalize-keymaps) #'ignore))
        (with-captured-messages _
          (toggle-visual-line-navigation 1)
          (toggle-visual-line-navigation 1)))
      (expect visual-line-mode :to-be-truthy)
      (expect truncate-lines :to-be nil))))

(describe "shruggie"
  (it "inserts the shrug escaped for markup by default"
    (with-temp-buffer
      (shruggie)
      (expect (buffer-string) :to-equal "¯\\\\\\_(ツ)_/¯")))
  (it "inserts it verbatim with a prefix argument"
    (with-temp-buffer
      (shruggie t)
      (expect (buffer-string) :to-equal "¯\\_(ツ)_/¯"))))

(defun misc-tests-diff-kills (ediff)
  "Run `diff-last-two-kills' with EDIFF over a fixed kill ring; return what it did."
  (let* ((kill-ring (list "new kill" "old kill" "older kill"))
         (kill-ring-yank-pointer kill-ring)
         (interprogram-paste-function nil)
         (seen nil))
    (cl-flet ((record (name)
                (lambda (old new &rest args)
                  (setq seen (list name
                                   (with-current-buffer old (buffer-string))
                                   (with-current-buffer new (buffer-string))
                                   args))
                  (kill-buffer old)
                  (kill-buffer new))))
      (cl-letf (((symbol-function 'diff) (record 'diff))
                ((symbol-function 'ediff-buffers) (record 'ediff)))
        (diff-last-two-kills ediff))
      (list seen (eq kill-ring-yank-pointer kill-ring)))))

(describe "diff-last-two-kills"
  (it "diffs the previous kill against the last one, synchronously"
    (expect (misc-tests-diff-kills nil)
            :to-equal '((diff "old kill" "new kill" (nil t)) t)))
  (it "opens ediff instead with a prefix argument"
    (expect (misc-tests-diff-kills t)
            :to-equal '((ediff "old kill" "new kill" nil) t))))

(describe "find-in-config-dir"
  (it "finds files from the config dir, starting at the prompt"
    (let ((user-emacs-directory "/tmp/config-probe/")
          (seen nil))
      (cl-letf (((symbol-function 'project-find-file)
                 (lambda (&rest _)
                   (setq seen (list default-directory
                                    (bound-and-true-p vertico-preselect))))))
        (find-in-config-dir))
      (expect seen :to-equal '("/tmp/config-probe/" prompt)))))

(describe "yas-completing-prompt"
  (it "hands back the choice behind the picked display string"
    (tc/checking "display pick" (:num-tests 100 :max-size 20)
        [choices (gen/list-distinct (gen/not-empty gen/string-alphanumeric)
                                    '(:min-elements 1 :max-elements 5))
         pick gen/nat]
      (let* ((i (mod pick (length choices)))
             (chosen (yas-completing-prompt
                      "Pick: " choices
                      (lambda (c) (concat "<" c ">"))
                      (lambda (_prompt formatted &rest _) (nth i formatted)))))
        (expect chosen :to-be (nth i choices)))))
  (it "hands back the picked display string's choice past the first"
    (expect (yas-completing-prompt "Pick: " '("a" "b") #'upcase
                                   (lambda (&rest _) "B"))
            :to-equal "b"))
  (it "falls back to the first choice for text that is no choice"
    (expect (yas-completing-prompt "Pick: " '("a" "b") #'upcase
                                   (lambda (&rest _) "Z"))
            :to-equal "a"))
  (it "accepts any text without a display function"
    (let ((seen nil))
      (expect (yas-completing-prompt "Pick: " '("a" "b") nil
                                     (lambda (&rest args) (setq seen args) "typed"))
              :to-equal "typed")
      (expect seen :to-equal '("Pick: " ("a" "b") nil nil nil nil))))
  (it "reads with completing-read when no completion function is given"
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "read")))
      (expect (yas-completing-prompt "Pick: " '("a")) :to-equal "read"))))

(describe "auth-host->pass"
  (it "asks auth-source for the host's first password"
    (spy-on 'auth-source-pick-first-password :and-return-value "secret")
    (expect (auth-host->pass "example.com") :to-equal "secret")
    (expect (spy-calls-all-args 'auth-source-pick-first-password)
            :to-equal '((:host "example.com")))))

(defun misc-tests-open-log (url)
  "Open the CircleCI log of URL with curl stubbed; return name, text, point and command."
  (let ((command nil) (shown nil))
    (cl-letf (((symbol-function 'shell-command)
               (lambda (cmd buffer &rest _)
                 (setq command cmd)
                 (with-current-buffer buffer (insert "one\r\ntwo\r\n"))))
              ((symbol-function 'switch-to-buffer)
               (lambda (buffer &rest _) (setq shown buffer))))
      (open-circleci-log url))
    (prog1 (with-current-buffer shown
             (list (buffer-name) (buffer-string) (point) command))
      (kill-buffer shown))))

(describe "open-circleci-log"
  (it "names the buffer after the build and job, without carriage returns"
    (let ((url "https://circleci.com/api/v1.1/project/github/acme/widget/12/output/3/0"))
      (expect (misc-tests-open-log url)
              :to-equal (list "*CircleCI: acme/widget #12 job:3*" "one\ntwo\n" 1
                              (format "curl -s '%s' | ansifilter" url)))))
  (it "leaves the job out when the url has none"
    (expect (car (misc-tests-open-log
                  "https://app.circleci.com/project/github/acme/widget/12"))
            :to-equal "*CircleCI: acme/widget #12*"))
  (it "falls back to a generic name and replaces what an earlier log left"
    (with-current-buffer (get-buffer-create "*CircleCI Log*")
      (insert "stale"))
    (expect (seq-take (misc-tests-open-log "https://example.com/raw") 2)
            :to-equal '("*CircleCI Log*" "one\ntwo\n"))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
