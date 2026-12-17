;;; tests/lisp/doom-defaults-tests.el --- doom-defaults specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'doom-defaults)

(defun doom-defaults-tests--trust-form ()
  "Return the top-level form of lisp/doom-defaults.el that trusts the config dir."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "lisp/doom-defaults.el" test-config-root))
    (let ((forms nil))
      ;; reads forms from a buffer: no sequence to map over
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (seq-find (lambda (form) (and (eq (car-safe form) 'when)
                                    (memq 'trusted-content (flatten-tree form))))
                forms))))

(describe "trusted content"
  (it "adds the config dir to a list, and leaves :all, which trusts everything, alone"
    (let ((form (doom-defaults-tests--trust-form))
          (user-emacs-directory "/tmp/cfg/"))
      (let ((trusted-content :all))
        (eval form t)
        (expect trusted-content :to-be :all))
      (let ((trusted-content nil))
        (eval form t)
        (expect trusted-content :to-equal (list (file-truename "/tmp/cfg/"))))))

  (it "keeps :all, and keeps every entry of a list while it gains the config dir"
    (tc/checking "trust" 100
        [value (gen/one-of (list (gen/return :all)
                                 (gen/list (gen/elements (list "/a/" "/b/" (file-truename "/tmp/cfg/"))))))]
      (let ((form (doom-defaults-tests--trust-form))
            (dir (file-truename "/tmp/cfg/"))
            (user-emacs-directory "/tmp/cfg/")
            (trusted-content value))
        (eval form t)
        (if (eq value :all)
            (expect trusted-content :to-be :all)
          (expect (member dir trusted-content) :to-be-truthy)
          (expect (remove dir trusted-content) :to-equal (remove dir value)))))))

(describe "backup & autosave quarantine"
  (it "keeps backups inside the cache dir"
    (expect (file-in-directory-p (cdr (assoc "." backup-directory-alist))
                                 doom-cache-dir)
            :to-be-truthy)
    (expect tramp-backup-directory-alist :to-be backup-directory-alist))
  (it "hashes auto-save names into the quarantined prefix"
    (dolist (transform auto-save-file-name-transforms)
      (expect (string-prefix-p auto-save-list-file-prefix (nth 1 transform))
              :to-be-truthy)
      (expect (nth 2 transform) :to-be 'sha1))
    (expect auto-save-default :to-be-truthy)
    (expect make-backup-files :to-be nil)
    (expect create-lockfiles :to-be nil)))

(describe "quiet-UX defaults"
  (it "silences the bell and shortens prompts"
    (expect ring-bell-function :to-be #'ignore)
    (expect visible-bell :to-be nil)
    (expect use-short-answers :to-be-truthy)
    (expect confirm-nonexistent-file-or-buffer :to-be nil)
    (expect kill-do-not-save-duplicates :to-be-truthy)
    (expect uniquify-buffer-name-style :to-be 'forward))
  (it "unbinds SPC as an accidental yes in y-or-n-p"
    (expect (lookup-key y-or-n-p-map " ") :to-be nil)))

(describe "formatting defaults"
  (it "prefers spaces, final newlines and single sentence spacing"
    (expect (default-value 'indent-tabs-mode) :to-be nil)
    (expect (default-value 'tab-always-indent) :to-be nil)
    (expect (default-value 'require-final-newline) :to-be-truthy)
    (expect sentence-end-double-space :to-be nil))
  (it "wraps at word boundaries but truncates by default"
    (expect (default-value 'word-wrap) :to-be-truthy)
    (expect (default-value 'truncate-lines) :to-be-truthy)
    (expect (memq #'visual-line-mode text-mode-hook) :to-be-truthy)))

(describe "runtime optimizations"
  (it "keeps font caches uncompacted"
    ;; the only setter: modeline icon glyphs stutter redisplay when GC
    ;; compacts the cache
    (expect inhibit-compacting-font-caches :to-be t)))

(describe "doom/escape"
  (it "remaps keyboard-quit globally"
    (expect (lookup-key global-map [remap keyboard-quit]) :to-be #'doom/escape))
  (it "stops at the first escape hook that returns non-nil"
    (let* ((ran 0)
           (doom-escape-hook (list (lambda () (cl-incf ran) t)
                                   (lambda () (cl-incf ran) t))))
      (doom/escape)
      (expect ran :to-equal 1)))
  (it "falls back to keyboard-quit when no hook handles it"
    ;; not :to-throw - buttercup only catches `error'-derived conditions,
    ;; a raw quit would abort the whole batch run
    (let ((doom-escape-hook nil))
      (expect (condition-case nil
                  (progn (doom/escape) nil)
                (quit 'quit))
              :to-be 'quit)))
  (it "does not abort macro recording"
    (let ((doom-escape-hook nil)
          (defining-kbd-macro t))
      (expect (doom/escape) :to-be nil)))
  (it "runs the escape hooks with quitting inhibited"
    (let* ((seen 'unset)
           (doom-escape-hook (list (lambda () (setq seen inhibit-quit) t))))
      (doom/escape)
      (expect seen :to-be t)))
  (it "aborts an active minibuffer before any hook, naming the command when interactive"
    (dolist (interactive '(nil interactive))
      (let* ((aborted 0)
             (ran nil)
             (this-command 'probe)
             (doom-escape-hook (list (lambda () (setq ran t) t))))
        (cl-letf (((symbol-function 'minibuffer-window-active-p) (lambda (&rest _) t))
                  ((symbol-function 'abort-recursive-edit)
                   (lambda () (setq aborted (1+ aborted)))))
          (doom/escape interactive))
        (expect aborted :to-equal 1)
        (expect ran :to-be nil)
        (expect this-command :to-be (if interactive 'abort-recursive-edit 'probe)))))
  (it "names keyboard-quit as the command only when called interactively"
    (dolist (interactive '(nil interactive))
      (let ((doom-escape-hook nil)
            (quits 0)
            (this-command 'probe))
        (cl-letf (((symbol-function 'keyboard-quit) (lambda () (setq quits (1+ quits)))))
          (doom/escape interactive))
        (expect quits :to-equal 1)
        (expect this-command :to-be (if interactive 'keyboard-quit 'probe))))))

(describe "file-handling hooks"
  (it "registers the missing-directory creator"
    (expect (memq 'doom-create-missing-directories-h
                  find-file-not-found-functions)
            :to-be-truthy))
  (it "resolves symlinks and truenames"
    (expect find-file-visit-truename :to-be-truthy)
    (expect vc-follow-symlinks :to-be-truthy)))

(defvar text-mode-local-vars-hook)

(describe "MODE-local-vars-hook"
  (it "fires the mode's local-vars hook once per buffer"
    (let ((buf (get-buffer-create "doom-defaults-local-vars-probe"))
          (ran 0))
      (unwind-protect
          (with-current-buffer buf
            (let ((text-mode-local-vars-hook (list (lambda () (cl-incf ran)))))
              (text-mode)
              (doom-run-local-var-hooks-h)
              (expect ran :to-equal 1)
              ;; second run inhibited by the buffer-local flag
              (doom-run-local-var-hooks-h)
              (expect ran :to-equal 1)))
        (kill-buffer buf))))
  (it "skips temporary (space-prefixed) buffers"
    (with-temp-buffer
      (let ((ran 0))
        (let ((text-mode-local-vars-hook (list (lambda () (cl-incf ran)))))
          (text-mode)
          (doom-run-local-var-hooks-h)
          (expect ran :to-equal 0)))))
  (it "skips an indirect buffer of a temporary buffer"
    (let* ((base (get-buffer-create " doom-defaults-probe-base"))
           (indirect (make-indirect-buffer base "doom-defaults-probe-indirect"))
           (ran 0))
      (unwind-protect
          (with-current-buffer indirect
            (let ((text-mode-local-vars-hook (list (lambda () (cl-incf ran)))))
              (text-mode)
              (doom-run-local-var-hooks-h)
              (expect ran :to-equal 0)))
        (kill-buffer indirect)
        (kill-buffer base))))
  (it "defines and documents a mode's hook on first use"
    (let ((hook 'doom-defaults-probe-mode-local-vars-hook)
          (buf (get-buffer-create "doom-defaults-local-vars-doc-probe")))
      (unwind-protect
          (with-current-buffer buf
            (setq major-mode 'doom-defaults-probe-mode)
            (doom-run-local-var-hooks-h)
            (expect (boundp hook) :to-be t)
            (expect (symbol-value hook) :to-be nil)
            (expect (get hook 'variable-documentation)
                    :to-equal
                    (concat "Hooks to run after file/dir local variables are set in "
                            "`doom-defaults-probe-mode', well after "
                            "`doom-defaults-probe-mode-hook'.\n\n"
                            "These hooks are defined and executed by "
                            "`doom-run-local-var-hooks-h'.")))
        (kill-buffer buf)
        (makunbound hook)
        (put hook 'variable-documentation nil))))
  (it "keeps a hook's own documentation"
    (let ((hook 'doom-defaults-probe-mode-local-vars-hook)
          (buf (get-buffer-create "doom-defaults-local-vars-doc-probe")))
      (unwind-protect
          (with-current-buffer buf
            (put hook 'variable-documentation "Own doc.")
            (setq major-mode 'doom-defaults-probe-mode)
            (doom-run-local-var-hooks-h)
            (expect (get hook 'variable-documentation) :to-equal "Own doc."))
        (kill-buffer buf)
        (makunbound hook)
        (put hook 'variable-documentation nil)))))

(describe "doom-run-local-var-hooks-maybe-h"
  (it "runs the local-vars hooks only when local variables are disabled"
    (dolist (case '((nil . 1) (t . 0) (:safe . 0)))
      (let ((enable-local-variables (car case))
            (runs 0))
        (cl-letf (((symbol-function 'doom-run-local-var-hooks-h)
                   (lambda () (setq runs (1+ runs)))))
          (doom-run-local-var-hooks-maybe-h))
        (expect runs :to-equal (cdr case))))))

(describe "C-i / C-m translation hack"
  (it "installs key-translation dispatchers for the GUI-only events"
    (expect (functionp (lookup-key key-translation-map [?\C-i])) :to-be-truthy)
    (expect (functionp (lookup-key key-translation-map [?\C-m])) :to-be-truthy)))

(describe "built-in package staging"
  (it "hooks the built-ins onto the doom lifecycle"
    (expect (memq 'recentf-mode doom-first-file-hook) :to-be-truthy)
    (expect (memq 'doom-auto-revert-mode doom-first-file-hook) :to-be-truthy)
    (expect (memq 'global-so-long-mode doom-first-file-hook) :to-be-truthy)
    (expect (memq 'save-place-mode doom-first-input-hook) :to-be-truthy)
    (expect (memq 'show-paren-mode doom-first-buffer-hook) :to-be-truthy))
  (it "keeps winner-mode and global-hl-line-mode out (deliberate deviations)"
    (dolist (hook (list doom-first-input-hook doom-first-buffer-hook
                        doom-first-file-hook))
      (expect (memq 'winner-mode hook) :to-be nil)
      (expect (memq 'global-hl-line-mode hook) :to-be nil))))

(describe "doom-auto-revert-mode"
  (it "wires and unwires the lazy revert hooks"
    (require 'autorevert)
    (unwind-protect
        (progn
          (doom-auto-revert-mode +1)
          (expect (memq 'doom-auto-revert-buffer-h doom-switch-buffer-hook)
                  :to-be-truthy)
          (expect (memq 'doom-auto-revert-buffer-h doom-switch-window-hook)
                  :to-be-truthy)
          (expect (memq 'doom-auto-revert-buffers-h doom-switch-frame-hook)
                  :to-be-truthy)
          (expect (memq 'doom-auto-revert-buffers-h after-save-hook)
                  :to-be-truthy))
      (doom-auto-revert-mode -1))
    (expect (memq 'doom-auto-revert-buffer-h doom-switch-buffer-hook) :to-be nil)
    (expect (memq 'doom-auto-revert-buffers-h after-save-hook) :to-be nil)))

(describe "doom-so-long-p"
  (before-all (require 'so-long))
  (it "is installed as the so-long predicate"
    (expect so-long-predicate :to-be #'doom-so-long-p))
  (it "acts through so-long-minor-mode, so the major mode survives"
    ;; so-long-function is buffer-local: only so-long-action reaches every buffer
    (expect so-long-action :to-be 'so-long-minor-mode)
    (expect (default-value 'so-long-function) :to-be nil))
  (it "flags files over their line threshold and exempts nil-threshold entries"
    (let ((doom-file-lines-threshold-alist '(("\\.srt\\'") ("." . 5)))
          (buf (get-buffer-create "doom-defaults-so-long-lines-probe")))
      (unwind-protect
          (with-current-buffer buf
            (insert (make-string 10 ?\n))
            (setq buffer-file-name "/tmp/probe.txt")
            (expect (doom-so-long-p) :to-be-truthy)
            (setq buffer-file-name "/tmp/probe.srt")
            (expect (doom-so-long-p) :to-be nil))
        (with-current-buffer buf (setq buffer-file-name nil))
        (kill-buffer buf))))
  (it "flags buffers with overlong lines, leaves short ones alone"
    (let ((buf (get-buffer-create "doom-defaults-so-long-probe.js")))
      (unwind-protect
          (with-current-buffer buf
            (insert (make-string (* so-long-threshold 2) ?x))
            (expect (doom-so-long-p) :to-be-truthy)
            (erase-buffer)
            (insert "short line\n")
            (expect (doom-so-long-p) :to-be nil))
        (kill-buffer buf))))
  (it "exempts special buffers"
    (let ((buf (get-buffer-create "*doom-defaults-so-long-probe*")))
      (unwind-protect
          (with-current-buffer buf
            (insert (make-string (* so-long-threshold 2) ?x))
            (expect (doom-so-long-p) :to-be nil))
        (kill-buffer buf)))))

(describe "savehist settings"
  (it "persists kill-ring and registers once savehist loads"
    (require 'savehist)
    (expect (memq 'kill-ring savehist-additional-variables) :to-be-truthy)
    (expect (memq 'register-alist savehist-additional-variables) :to-be-truthy)
    (expect (memq 'doom-savehist-unpropertize-variables-h savehist-save-hook)
            :to-be-truthy)))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
