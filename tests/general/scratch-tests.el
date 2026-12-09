;;; tests/general/scratch-tests.el --- general/autoload/scratch.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'project)

(load-module-file "modules/general/autoload/scratch.el")

;; scratch-dir derives from the sandboxed doom-data-dir (helper.el), so
;; persistence specs never touch real state.

(defun scratch-tests-cleanup ()
  "Kill scratch buffers (silencing the persist hook) and wipe scratch-dir.
Also removes any untracked *scratch* - the persistent scratch shares the
built-in name now, and a leftover would flip create-fresh specs into the
adoption path."
  (dolist (buf scratch-buffers)
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (remove-hook 'kill-buffer-hook #'persist-scratch-buffer-h t))
      (kill-buffer buf)))
  (setq scratch-buffers nil)
  (when-let* ((stray (get-buffer "*scratch*")))
    (kill-buffer stray))
  (when (file-directory-p scratch-dir)
    (delete-directory scratch-dir t)))

(defun scratch-tests-restore-batch-scratch ()
  "Re-create the pristine *scratch* the batch session started in.
Later suites run with it as the current buffer, like before this file."
  (set-buffer (get-buffer-create "*scratch*")))

(describe "scratch buffers"
  (before-each (scratch-tests-cleanup))
  (after-each (scratch-tests-cleanup))
  (after-all (scratch-tests-restore-batch-scratch))

  (it "applies MODE to a fresh scratch"
    (let ((buf (scratch-buffer-create nil #'text-mode default-directory nil)))
      (expect (buffer-name buf) :to-equal "*scratch*")
      (expect (buffer-local-value 'major-mode buf) :to-be 'text-mode)))

  (it "namespaces project scratches by name"
    (expect (buffer-name (scratch-buffer-create t nil default-directory "proj"))
            :to-equal "*scratch (proj)*"))

  (it "persists and restores content, point and mode"
    (with-current-buffer (scratch-buffer-create nil #'text-mode
                                                default-directory nil)
      (insert "hello world")
      (goto-char 3)
      (persist-scratch-buffer-h))
    ;; plain kill: the persisted file must survive for the restore leg
    (kill-buffer "*scratch*")
    (with-current-buffer (scratch-buffer-create nil nil default-directory nil)
      (expect (buffer-string) :to-equal "hello world")
      (expect (point) :to-be 3)
      (expect major-mode :to-be 'text-mode)))

  (it "switch-to-scratch-buffer takes the current window"
    (let ((before (current-buffer)))
      (unwind-protect
          (progn
            (switch-to-scratch-buffer)
            (expect (buffer-name) :to-equal "*scratch*"))
        (switch-to-buffer before))))

  (it "toggle closes the window when the scratch is visible"
    (let ((before (current-buffer))
          closed)
      (unwind-protect
          (progn
            (switch-to-scratch-buffer)
            (cl-letf (((symbol-function 'delete-window)
                       (lambda (&optional win) (setq closed (or win t)))))
              (toggle-scratch-buffer))
            (expect closed :to-be-truthy))
        (switch-to-buffer before)))))

(describe "startup-scratch-buffer"
  (before-each (scratch-tests-cleanup))
  (after-each (scratch-tests-cleanup))
  (after-all (scratch-tests-restore-batch-scratch))

  (it "buries a pristine *scratch* and takes its name"
    (with-current-buffer (get-buffer-create "*scratch*")
      (erase-buffer)
      (set-buffer-modified-p nil))
    (let ((buf (startup-scratch-buffer)))
      (expect (buffer-name buf) :to-equal "*scratch*")
      ;; the persistent machinery owns it now
      (expect (memq buf scratch-buffers) :to-be-truthy)))

  (it "adopts a modified *scratch* instead of killing it"
    (let ((existing (get-buffer-create "*scratch*")))
      (with-current-buffer existing
        (insert "precious"))
      (let ((buf (startup-scratch-buffer)))
        (expect buf :to-be existing)
        (expect (with-current-buffer buf (buffer-string))
                :to-equal "precious")
        (expect (memq buf scratch-buffers) :to-be-truthy)))))

(describe "scratch--initial-mode"
  (defun scratch-tests--initial-mode (setting name &optional mode read-only)
    "Initial mode for SETTING from a buffer NAME in MODE, READ-ONLY or not."
    (let ((buf (generate-new-buffer name)))
      (unwind-protect
          (with-current-buffer buf
            (funcall (or mode #'emacs-lisp-mode))
            (setq buffer-read-only read-only)
            (let ((scratch-initial-major-mode setting))
              (scratch--initial-mode)))
        (kill-buffer buf))))

  (it "means fundamental-mode for nil"
    (expect (scratch-tests--initial-mode nil "notes.el") :to-be nil))

  (it "names the mode for any other symbol"
    (expect (scratch-tests--initial-mode 'text-mode "notes.el") :to-be 'text-mode))

  (it "inherits the mode of a writable file buffer for t"
    (expect (scratch-tests--initial-mode t "notes.el") :to-be 'emacs-lisp-mode))

  (it "inherits nothing from a read-only buffer"
    (expect (scratch-tests--initial-mode t "notes.el" nil t) :to-be nil))

  (it "inherits nothing from a special-mode buffer"
    (expect (scratch-tests--initial-mode t "listing" #'special-mode) :to-be nil))

  (it "inherits the mode only from buffers whose name has no leading star"
    (tc/checking "star names" (:num-tests 60 :max-size 6)
        [name (gen/not-empty
               (gen/fmap (lambda (v) (apply #'concat (append v nil)))
                         (gen/vector (gen/elements '("*" " " "a" "b")) 1 4)))]
      (expect (scratch-tests--initial-mode t name)
              :to-be (unless (or (string-prefix-p "*" name)
                                 (string-prefix-p " *" name))
                       'emacs-lisp-mode)))))

(describe "scratch--project-name"
  (it "names the project the directory belongs to"
    (let ((project-find-functions
           (list (lambda (dir) (cons 'transient dir))))
          (default-directory (file-name-as-directory
                              (expand-file-name "my-proj" test-sandbox-dir))))
      (expect (scratch--project-name) :to-equal "my-proj")))

  (it "is nil outside a project"
    (let ((project-find-functions nil))
      (expect (scratch--project-name) :to-be nil))))

(describe "scratch persistence details"
  (before-each (scratch-tests-cleanup))
  (after-each (scratch-tests-cleanup))
  (after-all (scratch-tests-restore-batch-scratch))

  (defun scratch-tests--file (name)
    "Persisted file of scratch NAME."
    (expand-file-name (concat name ".el") scratch-dir))

  (it "creates the scratch dir even with nothing to restore"
    (scratch-buffer-create nil nil default-directory nil)
    (expect (file-directory-p scratch-dir) :to-be t))

  (it "replaces the buffer text with the persisted one"
    (make-directory scratch-dir t)
    (with-temp-file (scratch-tests--file "__default")
      (prin1 (list "saved" 2 'text-mode) (current-buffer)))
    (with-temp-buffer
      (insert "stale")
      (scratch--load-persisted nil)
      (expect (buffer-string) :to-equal "saved")
      (expect (point) :to-equal 2)))

  (it "sets up the buffer for its directory, without so-long"
    (let* ((dir (file-name-as-directory test-sandbox-dir))
           (buf (scratch-buffer-create t nil dir nil)))
      (expect (buffer-local-value 'default-directory buf) :to-equal dir)
      (expect (buffer-local-value 'so-long--inhibited buf) :to-be t)))

  (it "persists all scratches on the next buffer or window switch"
    (let ((doom-switch-buffer-hook nil)
          (doom-switch-window-hook nil))
      (with-current-buffer (scratch-buffer-create t nil default-directory nil)
        (insert "on switch"))
      (run-hooks 'doom-switch-buffer-hook)
      (expect (file-exists-p (scratch-tests--file "__default")) :to-be t)
      (delete-file (scratch-tests--file "__default"))
      (run-hooks 'doom-switch-window-hook)
      (expect (file-exists-p (scratch-tests--file "__default")) :to-be t)))

  (it "persists a scratch when it is killed"
    (let ((buf (scratch-buffer-create t nil default-directory nil)))
      (with-current-buffer buf (insert "on kill"))
      (kill-buffer buf)
      (expect (with-temp-buffer
                (insert-file-contents (scratch-tests--file "__default"))
                (car (read (current-buffer))))
              :to-equal "on kill")))

  (it "runs the created hook in the new scratch"
    (let* ((seen nil)
           (scratch-buffer-created-hook
            (list (lambda () (setq seen (current-buffer)))))
           (buf (scratch-buffer-create t nil default-directory nil)))
      (expect seen :to-be buf)))

  (it "saves a project-less scratch under the default name"
    (with-temp-buffer
      (insert "plain")
      (persist-scratch-buffer-h))
    (expect (file-exists-p (scratch-tests--file "__default")) :to-be t))

  (it "saves a project with a slash in its name under a subdirectory"
    (with-temp-buffer
      (setq-local scratch-current-project "owner/repo@main")
      (insert "nested")
      (persist-scratch-buffer-h))
    (expect (file-exists-p (scratch-tests--file "owner/repo@main")) :to-be t))

  (it "saves a fresh project scratch made without restoring under its project"
    (with-current-buffer (scratch-buffer-create t nil default-directory "pa")
      (persist-scratch-buffer-h))
    (expect (file-exists-p (scratch-tests--file "pa")) :to-be t)
    (expect (file-exists-p (scratch-tests--file "__default")) :to-be nil))

  (it "persists every live scratch and forgets dead ones"
    (let ((a (scratch-buffer-create t nil default-directory "pa"))
          (b (scratch-buffer-create t nil default-directory "pb"))
          (dead (generate-new-buffer "dead-scratch")))
      (kill-buffer dead)
      (push dead scratch-buffers)
      (persist-scratch-buffers-h)
      (expect (file-exists-p (scratch-tests--file "pa")) :to-be t)
      (expect (file-exists-p (scratch-tests--file "pb")) :to-be t)
      (expect scratch-buffers :to-have-same-items-as (list a b)))))

(describe "scratch window choice"
  (before-each (scratch-tests-cleanup))
  (after-each (scratch-tests-cleanup))
  (after-all (scratch-tests-restore-batch-scratch))

  (defmacro scratch-tests--recording-windows (&rest body)
    "Run BODY, returning the (FUNCTION BUFFER-NAME) display calls it made."
    `(let (calls)
       (cl-letf (((symbol-function 'switch-to-buffer)
                  (lambda (b &rest _) (push (list 'switch (buffer-name b)) calls)))
                 ((symbol-function 'pop-to-buffer)
                  (lambda (b &rest _) (push (list 'pop (buffer-name b)) calls)))
                 ((symbol-function 'scratch--project-name) (lambda () "proj")))
         ,@body)
       (nreverse calls)))

  (it "pops the scratch up by default and switches in the same window"
    (expect (scratch-tests--recording-windows
             (open-scratch-buffer)
             (open-scratch-buffer nil nil t))
            :to-equal '((pop "*scratch*") (switch "*scratch*"))))

  (it "toggles a hidden scratch open the same two ways"
    (expect (scratch-tests--recording-windows
             (toggle-scratch-buffer)
             (toggle-scratch-buffer nil nil t))
            :to-equal '((pop "*scratch*") (switch "*scratch*"))))

  (it "switches to the project's scratch"
    (expect (scratch-tests--recording-windows (switch-to-project-scratch-buffer))
            :to-equal '((switch "*scratch (proj)*"))))

  (it "toggles the project's scratch"
    (expect (scratch-tests--recording-windows (toggle-project-scratch-buffer))
            :to-equal '((pop "*scratch (proj)*")))))

(describe "startup-scratch-buffer stillborn"
  (before-each (scratch-tests-cleanup))
  (after-each (scratch-tests-cleanup))
  (after-all (scratch-tests-restore-batch-scratch))

  (it "kills the pristine built-in *scratch* rather than adopting it"
    (let ((stillborn (get-buffer-create "*scratch*")))
      (with-current-buffer stillborn (set-buffer-modified-p nil))
      (let ((buf (startup-scratch-buffer)))
        (expect (buffer-live-p stillborn) :to-be nil)
        (expect buf :not :to-be stillborn))))

  (it "adopts an empty *scratch* that was modified"
    (let ((existing (get-buffer-create "*scratch*")))
      (with-current-buffer existing (set-buffer-modified-p t))
      (expect (startup-scratch-buffer) :to-be existing))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
