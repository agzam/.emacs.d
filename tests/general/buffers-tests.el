;;; tests/general/buffers-tests.el --- general/autoload/buffers.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/general/autoload/buffers.el")

(describe "rudekill-matching-buffers"
  (it "kills matching buffers without asking and returns the count"
    (let ((a (generate-new-buffer "rudekill-probe-a"))
          (b (generate-new-buffer "rudekill-probe-b"))
          (keep (generate-new-buffer "rudekill-spare-me")))
      (unwind-protect
          (progn
            (expect (rudekill-matching-buffers "^rudekill-probe-") :to-equal 2)
            (expect (buffer-live-p a) :to-be nil)
            (expect (buffer-live-p b) :to-be nil)
            (expect (buffer-live-p keep) :to-be-truthy))
        (dolist (buf (list a b keep))
          (when (buffer-live-p buf) (kill-buffer buf))))))
  (it "spares internal (space-prefixed) buffers by default"
    (let ((internal (generate-new-buffer " rudekill-internal-probe")))
      (unwind-protect
          (expect (rudekill-matching-buffers "rudekill-internal-probe")
                  :to-equal 0)
        (when (buffer-live-p internal) (kill-buffer internal))))))

(describe "yank-buffer-name"
  (it "copies the bare buffer name, usable by get-buffer"
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil))
      (with-temp-buffer
        (rename-buffer "yank-name-spec" t)
        (yank-buffer-name)
        (expect (car kill-ring) :to-equal (buffer-name))
        (expect (get-buffer (car kill-ring)) :to-be (current-buffer))))))

(describe "rudekill-matching-buffers property"
  (it "kills exactly the matching buffers, internal ones only when asked"
    (tc/checking "kills matches" (:num-tests 30 :max-size 8)
        [names (gen/list (gen/fmap (lambda (parts) (apply #'concat (append parts nil)))
                                   (gen/vector (gen/elements '("a" "b" " " "*")) 1 4)))
         internal (gen/list gen/boolean)
         internal-too gen/boolean]
      (let* ((bufs (seq-map-indexed
                    (lambda (n i)
                      (generate-new-buffer
                       (concat (if (nth i internal) " " "") "rk-" n)))
                    names))
             (spared (seq-remove
                      (lambda (b)
                        (let ((name (buffer-name b)))
                          (and (string-search "rk-a" name)
                               (or internal-too (not (string-prefix-p " " name))))))
                      bufs)))
        (unwind-protect
            (progn
              (expect (rudekill-matching-buffers "rk-a" internal-too)
                      :to-equal (- (length bufs) (length spared)))
              (expect (seq-filter #'buffer-live-p bufs) :to-equal spared))
          (mapc #'kill-buffer (seq-filter #'buffer-live-p bufs)))))))

(describe "kill-matching-buffers-rudely"
  (it "reports how many buffers it killed"
    (let ((a (generate-new-buffer "rudely-probe-a"))
          (b (generate-new-buffer "rudely-probe-b")))
      (unwind-protect
          (expect (kill-matching-buffers-rudely "^rudely-probe-")
                  :to-equal "2 buffer(s) killed.")
        (mapc #'kill-buffer (seq-filter #'buffer-live-p (list a b)))))))

(describe "alternate-buffer"
  (it "switches to the buffer evil remembers for the window"
    (let ((before (current-buffer))
          (other (generate-new-buffer "alt-probe")))
      (unwind-protect
          (cl-letf (((symbol-function 'evil-alternate-buffer)
                     (lambda (&optional _win) (list other 1 1))))
            (alternate-buffer)
            (expect (window-buffer) :to-be other))
        (switch-to-buffer before)
        (kill-buffer other)))))

(describe "toggle-maximize-buffer"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "keeps the layout in register _ and leaves one window"
    (let ((register-alist nil))
      (split-window)
      (toggle-maximize-buffer)
      (expect (length (window-list)) :to-equal 1)
      (expect (window-configuration-p (car (cdr (assoc ?_ register-alist))))
              :to-be-truthy)))

  (it "puts the layout back on the second toggle"
    (let ((register-alist nil))
      (split-window)
      (toggle-maximize-buffer)
      (toggle-maximize-buffer)
      (expect (length (window-list)) :to-equal 2)))

  (it "saves a sole window with no layout stored"
    (let ((register-alist nil))
      (toggle-maximize-buffer)
      (expect (length (window-list)) :to-equal 1)
      (expect (assoc ?_ register-alist) :to-be-truthy)))

  (it "maximizes again over a stale register"
    (let ((register-alist nil))
      (window-configuration-to-register ?_)
      (split-window)
      (toggle-maximize-buffer)
      (expect (length (window-list)) :to-equal 1))))

(describe "switch-to-messages-buffer"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "shows *Messages* at its end in the current window, in normal state"
    (let ((before (current-buffer))
          state-in)
      (unwind-protect
          (cl-letf (((symbol-function 'evil-normal-state)
                     (lambda (&rest _) (setq state-in (current-buffer)))))
            (message "messages-probe")
            (with-current-buffer (messages-buffer) (goto-char (point-min)))
            (switch-to-messages-buffer)
            (expect (window-buffer) :to-be (messages-buffer))
            (expect (length (window-list)) :to-equal 1)
            (expect state-in :to-be (messages-buffer))
            (expect (with-current-buffer (messages-buffer) (point))
                    :to-equal (with-current-buffer (messages-buffer) (point-max))))
        (switch-to-buffer before))))

  (it "uses another window with a prefix argument"
    (let ((before (current-buffer)))
      (unwind-protect
          (cl-letf (((symbol-function 'evil-normal-state) #'ignore))
            (switch-to-messages-buffer '(4))
            (expect (length (window-list)) :to-equal 2)
            (expect (window-buffer) :to-be (messages-buffer)))
        (delete-other-windows)
        (switch-to-buffer before)))))

(describe "kill-this-buffer"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "kills the buffer and keeps the window"
    (let ((before (current-buffer))
          (buf (generate-new-buffer "kill-this-probe")))
      (switch-to-buffer buf)
      (kill-this-buffer)
      (expect (buffer-live-p buf) :to-be nil)
      (expect (length (window-list)) :to-equal 1)
      (switch-to-buffer before)))

  (it "kills the window too with a universal argument"
    (let ((buf (generate-new-buffer "kill-this-probe")))
      (select-window (split-window))
      (switch-to-buffer buf)
      (kill-this-buffer '(4))
      (expect (buffer-live-p buf) :to-be nil)
      (expect (length (window-list)) :to-equal 1)))

  (it "aborts the minibuffer instead of killing"
    (let ((buf (generate-new-buffer "kill-this-probe"))
          aborted)
      (unwind-protect
          (cl-letf (((symbol-function 'window-minibuffer-p) (lambda (&rest _) t))
                    ((symbol-function 'abort-recursive-edit)
                     (lambda () (setq aborted t))))
            (with-current-buffer buf (kill-this-buffer))
            (expect aborted :to-be t)
            (expect (buffer-live-p buf) :to-be-truthy))
        (kill-buffer buf)))))

(describe "yank-buffer-name message"
  (it "echoes the copied name"
    (let ((kill-ring nil) (kill-ring-yank-pointer nil))
      (spy-on 'message)
      (with-temp-buffer
        (rename-buffer "yank-name-echo" t)
        (yank-buffer-name)
        (expect (spy-calls-args-for 'message 0)
                :to-equal (list "Copied buffer name: %s" (buffer-name)))))))

(describe "diff-current-buffer-with-file"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows)
              (when (get-buffer "*Diff*") (kill-buffer "*Diff*")))

  (defun buffers-tests--fake-diff (log)
    "A diff command that records its buffer in LOG's car and shows *Diff*."
    (lambda (buf)
      (interactive)
      (setcar log buf)
      (display-buffer-pop-up-window (get-buffer-create "*Diff*") nil)))

  (it "diffs the buffer against its file and selects the diff"
    (let ((log (list nil)))
      (cl-letf (((symbol-function 'diff-buffer-with-file)
                 (buffers-tests--fake-diff log)))
        (with-temp-buffer
          (setq buffer-file-name "/tmp/diff-probe.txt")
          (diff-current-buffer-with-file)
          (expect (car log) :to-be (current-buffer))
          (expect (buffer-name (window-buffer)) :to-equal "*Diff*")
          (setq buffer-file-name nil)))))

  (it "runs the command a buffer remaps diff-buffer-with-file to"
    (let ((plain (list nil)) (remote (list nil))
          (map (make-sparse-keymap)))
      (fset 'buffers-tests--remote-diff (buffers-tests--fake-diff remote))
      (define-key map [remap diff-buffer-with-file] #'buffers-tests--remote-diff)
      (cl-letf (((symbol-function 'diff-buffer-with-file)
                 (buffers-tests--fake-diff plain)))
        (with-temp-buffer
          (use-local-map map)
          (setq buffer-file-name "/tmp/diff-probe.txt")
          (diff-current-buffer-with-file)
          (expect (car remote) :to-be (current-buffer))
          (expect (car plain) :to-be nil)
          (setq buffer-file-name nil)))))

  (it "says so when the buffer has no file"
    (spy-on 'message)
    (spy-on 'diff-buffer-with-file)
    (with-temp-buffer (diff-current-buffer-with-file))
    (expect 'diff-buffer-with-file :not :to-have-been-called)
    (expect 'message :to-have-been-called-with "Buffer has no file!")))

(describe "ibuffer-sidebar-jump"
  (defmacro buffers-tests--with-sidebar (showing &rest body)
    "Run BODY with ibuffer-sidebar stubbed, its sidebar SHOWING or not."
    (declare (indent 1))
    `(let (calls)
       (cl-letf (((symbol-function 'ibuffer-sidebar-showing-sidebar-p)
                  (lambda () ,showing))
                 ((symbol-function 'ibuffer-sidebar-get-or-create-buffer)
                  (lambda () 'sidebar-buffer))
                 ((symbol-function 'pop-to-buffer)
                  (lambda (b &rest _) (push (list 'pop b) calls)))
                 ((symbol-function 'ibuffer-sidebar-toggle-sidebar)
                  (lambda ()
                    (push (list 'toggle
                                (bound-and-true-p ibuffer-jump-offer-only-visible-buffers)
                                (bound-and-true-p ibuffer-sidebar-pop-to-sidebar-on-toggle-open))
                          calls)))
                 ((symbol-function 'ibuffer-filter-disable)
                  (lambda () (push '(filter-off) calls)))
                 ((symbol-function 'ibuffer-jump-to-buffer)
                  (lambda (name) (push (list 'jump name) calls)))
                 ((symbol-function 'ibuffer-visit-buffer)
                  (lambda () (interactive) (push '(visit) calls))))
         ,@body
         (reverse calls))))

  (it "opens the sidebar on top, unfiltered, and jumps to the buffer"
    (with-temp-buffer
      (rename-buffer "sidebar-probe" t)
      (expect (buffers-tests--with-sidebar nil (ibuffer-sidebar-jump))
              :to-equal `((toggle nil t) (jump ,(buffer-name))))))

  (it "pops to a sidebar already showing"
    (with-temp-buffer
      (rename-buffer "sidebar-probe" t)
      (expect (buffers-tests--with-sidebar t (ibuffer-sidebar-jump))
              :to-equal `((pop sidebar-buffer) (jump ,(buffer-name))))))

  (it "drops the filter for a starred buffer"
    (with-temp-buffer
      (rename-buffer "*sidebar-probe*" t)
      (expect (buffers-tests--with-sidebar t (ibuffer-sidebar-jump))
              :to-equal `((pop sidebar-buffer) (filter-off) (jump ,(buffer-name))))))

  (it "visits the buffer on the line when already in ibuffer"
    (with-temp-buffer
      (setq major-mode 'ibuffer-mode)
      (expect (buffers-tests--with-sidebar nil (ibuffer-sidebar-jump))
              :to-equal '((visit))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
