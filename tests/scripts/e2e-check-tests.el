;;; tests/scripts/e2e-check-tests.el --- e2e verdict specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'completion-preview)
(require 'spec-test)
(require 'test-check)

(defvar hintsight-llm-log-file)
(defvar jinx-autocorrect-log-file)

;; Loading the probe is safe here: elpaca is absent from the sandbox, so the
;; result-writing path only installs a hook that never fires, and the batch
;; process exits long before the watchdog timer could.
(load-module-file "scripts/e2e-check.el")

(defun e2e-tests--scenario-dir (&rest files)
  "A throwaway tests/e2e/ holding FILES, each a (NAME . CONTENTS) pair."
  (let* ((root (file-name-as-directory (make-temp-file "e2e-root" t)))
         (dir (expand-file-name "tests/e2e/" root)))
    (make-directory dir t)
    (dolist (file files)
      (with-temp-file (expand-file-name (car file) dir)
        (insert (cdr file))))
    root))

;; jinx is absent from the sandbox.  `with-fake-feature' cannot stand in
;; here: its `require' answers nil for the faked feature, which is the very
;; thing `e2e-prewarm' branches on.
(defun global-jinx-mode (&optional _arg) nil)

(defun jinx-mode (&optional _arg) nil)

(defun with-jinx-present (mode-fn body)
  "Call BODY with jinx requirable, `jinx-mode' bound to MODE-FN, the mode spied."
  (cl-letf* ((real-require (symbol-function 'require))
             ((symbol-function 'require)
              (lambda (feature &rest args)
                (if (eq feature 'jinx) 'jinx (apply real-require feature args))))
             ((symbol-function 'jinx-mode) mode-fn))
    (spy-on 'global-jinx-mode)
    (unwind-protect (funcall body)
      (advice-remove 'jinx-mode #'ignore))))

(describe "e2e-prewarm"
  ;; the sandbox has no jinx on the load-path: the require must fail
  ;; softly and the run proceed, same as a config without the package
  (it "tolerates an environment without jinx"
    (expect (e2e-prewarm) :not :to-throw))

  ;; a machine without enchant cannot build jinx-mod.so, and then
  ;; global-jinx-mode signals in every buffer a scenario opens
  (it "turns global-jinx-mode off when the module will not build"
    (with-jinx-present
     (lambda (&rest _) (error "Jinx: Compilation of jinx-mod.so failed"))
     (lambda ()
       (expect (e2e-prewarm) :not :to-throw)
       (expect 'global-jinx-mode :to-have-been-called-with -1)
       ;; doom-first-buffer switches the global mode back on later, so the
       ;; mode itself has to stop signalling
       (expect (jinx-mode 1) :not :to-throw))))

  (it "leaves jinx alone once the module compiles"
    (with-jinx-present
     #'ignore
     (lambda ()
       (e2e-prewarm)
       (expect 'global-jinx-mode :not :to-have-been-called)
       (expect (advice-member-p #'ignore 'jinx-mode) :to-be nil))))

  ;; the pty boot shares the state dir of the daily Emacs, and every flow
  ;; that types in a text buffer would append to the model's log there
  (it "turns hintsight-llm-mode's log off once completion-preview has loaded"
    (let ((hintsight-llm-log-file "state/hintsight-llm.log"))
      (e2e-prewarm)
      (expect hintsight-llm-log-file :to-be nil))))

(describe "e2e-report"
  ;; the whole point of the tier is that nothing passes quietly; a run that
  ;; loaded no scenario, or whose only scenario died, must not read as green
  (it "fails a run that produced no results at all"
    (pcase-let ((`(,ok . ,text) (e2e-report nil)))
      (expect ok :to-be nil)
      (expect text :to-match "\\`E2E-FAILED\n")
      (expect text :to-match "0 cases, 0 failed\n")))

  (it "passes when every case passed"
    (pcase-let ((`(,ok . ,text)
                 (e2e-report '((:label "a" :ok t) (:label "b" :ok t)))))
      (expect ok :to-be-truthy)
      (expect text :to-match "\\`E2E-OK\n")
      (expect text :to-match "2 cases, 0 failed\n")
      (expect text :to-match "PASS a\n")))

  (it "fails on a single failed case and names it"
    (pcase-let ((`(,ok . ,text)
                 (e2e-report '((:label "a" :ok t)
                               (:label "b" :ok nil :got "x" :want "y")))))
      (expect ok :to-be nil)
      (expect text :to-match "\\`E2E-FAILED\n")
      (expect text :to-match "2 cases, 1 failed\n")
      (expect text :to-match "FAIL b\n")))

  (it "appends the *Warnings* text" ; a boot that warns is worth reading
    (let ((buf (get-buffer-create "*Warnings*")))
      (unwind-protect
          (progn
            (with-current-buffer buf (insert "boom happened\n"))
            (pcase-let ((`(,_ . ,text) (e2e-report '((:label "a" :ok t)))))
              (expect text :to-match "\\*Warnings\\*:\nboom happened\n")))
        (kill-buffer buf)))))

(describe "e2e-format-result"
  (it "reports the target, the command the keys resolved to and the probe"
    (expect (e2e-format-result
             '(:label "a ref -> markdown (c m)" :ok t :mode markdown-mode
               :type bug-reference-link :want-type bug-reference-link
               :keys "c m" :cmd link-bug-reference->link-markdown :probe t
               :got "x" :want "x"))
            :to-match
            "target=bug-reference-link (want bug-reference-link) keys=\"c m\" -> link-bug-reference->link-markdown probe=t"))

  (it "shows the wanted text only when it differs from what happened"
    (expect (e2e-format-result '(:label "a" :ok t :got "x" :want "x"))
            :not :to-match "want:")
    (expect (e2e-format-result '(:label "a" :ok nil :got "x" :want "y"))
            :to-match "     want: \"y\"\n"))

  (it "carries the error of a case that signalled"
    (expect (e2e-format-result '(:label "a" :ok nil :err (error "boom")))
            :to-match "error: (error \"boom\")")))

(describe "e2e-run-scenarios"
  (it "runs every registered scenario, oldest registration first"
    (let ((e2e-scenarios (list (lambda () '((:label "second" :ok t)))
                               (lambda () '((:label "first" :ok t))))))
      (expect (mapcar (lambda (r) (plist-get r :label)) (e2e-run-scenarios))
              :to-equal '("first" "second"))))

  (it "turns a scenario that signalled into a failure without losing the others"
    (let* ((e2e-scenarios (list (lambda () '((:label "kept" :ok t)))
                                (lambda () (error "boom"))))
           (results (e2e-run-scenarios)))
      (expect (length results) :to-equal 2)
      (expect (cl-remove-if-not (lambda (r) (plist-get r :ok)) results) :to-have-same-items-as
              '((:label "kept" :ok t)))
      (expect (plist-get (car results) :label) :to-match "signalled"))))

(describe "e2e-load-scenarios"
  (it "loads every scenario file in tests/e2e/"
    (let* ((e2e-scenarios nil)
           (e2e-root (e2e-tests--scenario-dir
                      '("one.el" . "(add-to-list 'e2e-scenarios #'ignore)"))))
      (expect (e2e-load-scenarios) :to-be nil)
      (expect e2e-scenarios :to-equal (list #'ignore))))

  ;; a scenario file that cannot load must fail the run by name: running
  ;; fewer cases than the tree holds is the silence this tier exists to end
  (it "reports a file that died on load, and loads the rest anyway"
    (let* ((e2e-scenarios nil)
           (e2e-root (e2e-tests--scenario-dir
                      '("broken.el" . "(error \"boom\")")
                      '("fine.el" . "(add-to-list 'e2e-scenarios #'ignore)")))
           (failures (e2e-load-scenarios)))
      (expect (length failures) :to-equal 1)
      (expect (plist-get (car failures) :label) :to-equal "loading broken.el")
      (expect (plist-get (car failures) :ok) :to-be nil)
      (expect e2e-scenarios :to-equal (list #'ignore)))))

(s/def :e2e/label '("a" "b c" "ref -> link"))
(s/def :e2e/ok '(t nil))
(s/def :e2e/type '(nil word bug-reference-link))
(s/def :e2e/mode '(text-mode markdown-mode))
(s/def :e2e/keys '("x" "c m"))
(s/def :e2e/cmd '(nil upcase-word))
(s/def :e2e/probe '(nil t "seen"))
(s/def :e2e/got '(nil "" "x" "y z"))
(s/def :e2e/want '(nil "" "x" "y z"))
(s/def :e2e/err '(nil (error "boom") (quit)))
(s/def :e2e/result
       (s/keys :req-un [:e2e/label :e2e/ok]
               :opt-un [:e2e/type :e2e/mode :e2e/keys :e2e/cmd :e2e/probe :e2e/got
                        :e2e/want :e2e/err]))
(s/fdef e2e-format-result :args (s/cat :r :e2e/result) :ret stringp)

(describe "e2e-format-result property"
  (it "returns a string for every result plist"
    (stest/checking 'e2e-format-result '(:spec-test-check/opts (:num-tests 100))))

  (it "prints one line per fact the result holds, each in its own shape"
    (tc/checking "transcript lines" (:num-tests 100)
        [r (s/gen :e2e/result)]
      (let* ((text (e2e-format-result r))
             (lines (split-string text "\n"))
             (get (lambda (k) (plist-get r k)))
             (want-line (not (equal (funcall get :got) (funcall get :want)))))
        (expect (string-suffix-p "\n" text) :to-be t)
        (expect (car lines)
                :to-equal (format "%s %s" (if (funcall get :ok) "PASS" "FAIL") (funcall get :label)))
        (expect (length lines)
                :to-equal (+ 2 (if (funcall get :type) 1 0) (if (funcall get :got) 1 0)
                             (if want-line 1 0) (if (funcall get :err) 1 0)))
        (let ((rest (cdr lines)))
          (when (funcall get :type)
            (expect (pop rest) :to-equal
                    (concat (format "     mode=%s target=%s (want %s) keys=%S -> %s"
                                    (funcall get :mode) (funcall get :type) (funcall get :want-type)
                                    (funcall get :keys) (funcall get :cmd))
                            (if (funcall get :probe) (format " probe=%s" (funcall get :probe)) ""))))
          (when (funcall get :got)
            (expect (pop rest) :to-equal (format "     got:  %S" (funcall get :got))))
          (when want-line
            (expect (pop rest) :to-equal (format "     want: %S" (funcall get :want))))
          (when (funcall get :err)
            (expect (pop rest) :to-equal (format "     error: %S" (funcall get :err))))
          (expect rest :to-equal '(""))))))

  (it "leaves the got line out when nothing was read back"
    (expect (e2e-format-result '(:label "a" :ok nil :want "y"))
            :to-equal "FAIL a\n     want: \"y\"\n"))

  (it "ends the target line at the command when there is no probe"
    (expect (e2e-format-result '(:label "a" :ok t :type word :want-type word :mode text-mode
                                 :keys "x" :cmd upcase-word :got "x" :want "x"))
            :to-equal (concat "PASS a\n     mode=text-mode target=word (want word) keys=\"x\""
                              " -> upcase-word\n     got:  \"x\"\n"))))

(describe "e2e-report text"
  (it "lists every result right after the counts, with nothing between them"
    (expect (string-prefix-p "E2E-OK\n2 cases, 0 failed\n\nPASS a\nPASS b\n"
                             (cdr (e2e-report '((:label "a" :ok t) (:label "b" :ok t)))))
            :to-be t)))

(describe "e2e-write-result"
  (it "writes the marker and exits 0 on a pass, 1 on a failure"
    (let ((e2e-result-file (file-truename (make-temp-file "e2e-marker")))
          exits)
      (unwind-protect
          (cl-letf (((symbol-function 'kill-emacs) (lambda (&optional code) (push code exits))))
            (e2e-write-result '((:label "a" :ok t)))
            (expect (with-temp-buffer (insert-file-contents e2e-result-file) (buffer-string))
                    :to-match "\\`E2E-OK\n1 cases, 0 failed\n")
            (e2e-write-result '((:label "a" :ok nil)))
            (expect (with-temp-buffer (insert-file-contents e2e-result-file) (buffer-string))
                    :to-match "\\`E2E-FAILED\n1 cases, 1 failed\n")
            (expect exits :to-equal '(1 0)))
        (delete-file e2e-result-file)))))

(describe "e2e-prewarm probe"
  (it "turns jinx-mode on and off once in a text-mode buffer"
    (let (calls)
      (with-jinx-present
       (lambda (arg) (push (list major-mode arg) calls))
       (lambda () (e2e-prewarm)))
      (expect (nreverse calls) :to-equal '((text-mode 1) (text-mode -1)))))

  (it "turns jinx's autocorrect log off and drops queued input"
    (let ((jinx-autocorrect-log-file "state/jinx.log"))
      (spy-on 'discard-input)
      (e2e-prewarm)
      (expect jinx-autocorrect-log-file :to-be nil)
      (expect 'discard-input :to-have-been-called))))

(defun e2e-tests--act (case &rest stubs)
  "Run CASE through `e2e-act-case' with embark stubbed; STUBS is a plist.
:act is the embark-act body, :stale text the case file holds already.
Returns (RESULT . SEEN), SEEN a plist of what the stubs saw."
  (let* ((e2e-work-dir (file-name-as-directory (file-truename (make-temp-file "e2e-work" t))))
         (seen nil)
         (keymap (let ((map (make-sparse-keymap))) (define-key map (kbd "x") 'upcase-word) map)))
    (when-let* ((stale (plist-get stubs :stale)))
      (write-region stale nil (expand-file-name (format "case.%s" (plist-get case :ext)) e2e-work-dir)
                    nil 'silent))
    (unwind-protect
        (save-window-excursion
          (split-window)
          (cl-letf (((symbol-function 'embark--targets)
                   (lambda ()
                     (setq seen (plist-put seen :point (point)))
                     '((:type word :target "hello") (:type other :target "x"))))
                  ((symbol-function 'embark--action-keymap)
                   (lambda (&rest args) (setq seen (plist-put seen :keymap-args args)) keymap))
                  ((symbol-function 'embark-act)
                   (lambda (&rest _)
                     (setq seen (plist-put seen :events unread-command-events))
                     (setq seen (plist-put seen :shown (eq (window-buffer) (current-buffer))))
                     (setq seen (plist-put seen :one-window (one-window-p)))
                     (funcall (plist-get stubs :act))
                     ;; embark leaves another buffer current
                     (set-buffer (get-buffer-create " *e2e-tests-other*"))))
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "Asked to save")))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) (error "Asked to save"))))
          (let ((result (e2e-act-case case)))
            (setq seen (plist-put seen :left (get-file-buffer
                                              (expand-file-name
                                               (format "case.%s" (plist-get case :ext))
                                               e2e-work-dir))))
            (cons result seen))))
      (when-let* ((other (get-buffer " *e2e-tests-other*"))) (kill-buffer other))
      (delete-directory e2e-work-dir t))))

(defconst e2e-tests--case
  (list :label "upcase" :ext "txt" :text "hello world" :search "hello" :keys "x"
        :type 'word :want "HELLO world" :probe (lambda () 'probed)))

(describe "e2e-act-case"
  (it "acts at the searched text in a real buffer and reports what happened"
    (spy-on 'font-lock-ensure :and-call-through)
    (pcase-let ((`(,result . ,seen)
                 (e2e-tests--act e2e-tests--case
                                 :act (lambda () (upcase-region 1 6))
                                 :stale "stale text from an earlier case\n")))
      (expect 'font-lock-ensure :to-have-been-called)
      (expect (plist-get seen :shown) :to-be t)
      (expect (plist-get seen :one-window) :to-be t)
      (expect (plist-get seen :point) :to-equal 6)
      (expect (plist-get seen :keymap-args) :to-equal '(word nil))
      (expect (plist-get seen :events) :to-equal (list ?x))
      (expect (plist-get seen :left) :to-be nil)
      (expect result :to-equal
              '(:label "upcase" :mode text-mode :keys "x" :probe probed :cmd upcase-word
                :type word :want-type word :got "HELLO world" :want "HELLO world" :err nil
                :ok t))))

  (it "fails a case whose action signalled, keeping the error"
    (let ((result (car (e2e-tests--act e2e-tests--case
                                       :act (lambda () (upcase-region 1 6) (error "boom"))))))
      (expect (plist-get result :err) :to-equal '(error "boom"))
      (expect (plist-get result :ok) :to-be nil)))

  (it "fails a case whose text or target differs from the wanted one"
    (expect (plist-get (car (e2e-tests--act e2e-tests--case :act #'ignore)) :ok) :to-be nil)
    (expect (plist-get (car (e2e-tests--act (plist-put (copy-sequence e2e-tests--case)
                                                       :type 'other)
                                            :act (lambda () (upcase-region 1 6))))
                       :ok)
            :to-be nil)))

(defun e2e-tests--guarded-delete (parent)
  "A `delete-directory' that signals for any directory not under PARENT."
  (let ((real (symbol-function 'delete-directory)))
    (lambda (dir &rest args)
      ;; a mutant can aim the deletion above the work dir
      (unless (and (stringp dir) (string-prefix-p parent (directory-file-name dir)))
        (error "Refusing to delete %s" dir))
      (apply real dir args))))

(describe "e2e-run"
  (let (parent)
    (before-each
      (setq parent (file-name-as-directory (file-truename (make-temp-file "e2e-run" t)))))
    (after-each (delete-directory parent t))

    (it "runs the scenarios in a fresh work dir, deletes it, and writes every result"
      (let ((temporary-file-directory parent)
            (e2e-work-dir nil)
            work written)
        (cl-letf (((symbol-function 'e2e-prewarm) (lambda () (push 'prewarm written)))
                  ((symbol-function 'e2e-load-scenarios) (lambda () '((:label "load" :ok nil))))
                  ((symbol-function 'e2e-run-scenarios)
                   (lambda ()
                     (setq work e2e-work-dir)
                     (expect (file-directory-p work) :to-be t)
                     (write-region "" nil (expand-file-name "case.txt" work) nil 'silent)
                     '((:label "s" :ok t))))
                  ((symbol-function 'e2e-write-result) (lambda (results) (push results written)))
                  ((symbol-function 'delete-directory) (e2e-tests--guarded-delete parent)))
          (e2e-run))
        (expect (string-prefix-p (concat parent "emacs-lab-e2e") work) :to-be t)
        (expect (file-exists-p work) :to-be nil)
        (expect written :to-equal '(((:label "load" :ok nil) (:label "s" :ok t)) prewarm))))

    (it "still writes the marker when a scenario took the work dir with it and signalled"
      (let ((temporary-file-directory parent)
            (e2e-work-dir nil)
            written)
        (cl-letf (((symbol-function 'e2e-prewarm) #'ignore)
                  ((symbol-function 'e2e-load-scenarios) (lambda () nil))
                  ((symbol-function 'e2e-run-scenarios)
                   (lambda ()
                     (delete-directory e2e-work-dir t)
                     (error "boom")))
                  ((symbol-function 'e2e-write-result) (lambda (results) (push results written)))
                  ((symbol-function 'delete-directory) (e2e-tests--guarded-delete parent)))
          (expect (e2e-run) :to-throw 'error))
        (expect written :to-equal '(nil))))

    (it "writes the marker when not even the work dir could be made"
      (let ((e2e-work-dir nil)
            written)
        (cl-letf (((symbol-function 'make-temp-file) (lambda (&rest _) (error "Disk full")))
                  ((symbol-function 'e2e-prewarm) #'ignore)
                  ((symbol-function 'e2e-write-result) (lambda (results) (push results written)))
                  ((symbol-function 'delete-directory) (e2e-tests--guarded-delete parent)))
          (expect (e2e-run) :to-throw 'error))
        (expect written :to-equal '(nil))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
