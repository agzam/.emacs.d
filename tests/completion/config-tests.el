;;; tests/completion/config-tests.el --- modules/completion/config.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'thingatpt)

(defun completion-config-tests--top-level-forms ()
  "Read every top-level form out of the completion module's config, in file order."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/completion/config.el" test-config-root))
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun completion-config-tests--settings (package)
  "Plist of everything PACKAGE's `use-package' form sets under `:config'."
  (let ((block (cl-find-if (lambda (f)
                             (and (eq (car-safe f) 'use-package)
                                  (eq (cadr f) package)))
                           (completion-config-tests--top-level-forms)))
        settings)
    (dolist (form (use-package-body-forms (cddr block) :config) settings)
      (when (eq (car-safe form) 'setopt)
        (setq settings (append settings (cdr form)))))))

(defun completion-config-tests--consult-settings ()
  "Plist of everything the consult `use-package' form sets under `:config'."
  (completion-config-tests--settings 'consult))

(defun completion-config-tests--has-form (form tree)
  "Non-nil when FORM occurs anywhere in TREE, dotted pairs included."
  (or (equal form tree)
      (and (consp tree)
           (or (completion-config-tests--has-form form (car tree))
               (completion-config-tests--has-form form (cdr tree))))))

(describe "consult async delays"
  ;; The delays gate how soon rg/fd spawn and how often results reach the UI.
  ;; Consult ships 0.2/0.5/0.2, which idles far longer than the search costs.
  :var* ((settings (completion-config-tests--consult-settings))
         (delay (lambda (var) (plist-get settings var))))

  (dolist (var '(consult-async-input-debounce
                 consult-async-input-throttle
                 consult-async-refresh-delay))
    (it (format "sets %s under the shipped default, and above zero" var)
      (let ((value (funcall delay var)))
        (expect value :to-be-truthy)
        (expect (numberp value) :to-be t)
        ;; zero refresh delay redisplays on every arriving chunk
        (expect value :to-be-greater-than 0)
        (expect value :to-be-less-than 0.2))))

  (it "debounces no longer than it throttles, so the throttle still caps spawns"
    (expect (funcall delay 'consult-async-input-debounce)
            :to-be-less-than (funcall delay 'consult-async-input-throttle))))

(describe "vertico-buffer display"
  ;; the configured action runs against real windows, so a wrong direction
  ;; or a reused window fails here, not only in a booted config
  (it "opens a new full-height window at the frame's left edge"
    (save-window-excursion
      (delete-other-windows)
      (let* ((right (split-window-right))
             (action (eval (plist-get (completion-config-tests--settings 'vertico-buffer)
                                      'vertico-buffer-display-action)
                           t))
             (buffer (get-buffer-create " *vertico-buffer-probe*"))
             (window (with-selected-window right (display-buffer buffer action))))
        (unwind-protect
            (progn
              (expect (window-left-column window) :to-equal 0)
              (expect (window-full-height-p window) :to-be t)
              (expect (length (window-list nil 'no)) :to-equal 3))
          (kill-buffer buffer))))))

(describe "vertico and *Completions*"
  ;; since Emacs 31 tmm asks for eager display, which pops *Completions* over
  ;; vertico; the Emacs 30 hook for it, `tmm-add-prompt', is gone
  (it "turns eager *Completions* display off"
    (let ((settings (completion-config-tests--settings 'vertico)))
      (expect (plist-member settings 'completion-eager-display) :to-be-truthy)
      (expect (plist-get settings 'completion-eager-display) :to-be nil))))

(describe "hintsight wiring"
  :var* ((forms (completion-config-tests--top-level-forms))
         (block (cl-find-if (lambda (f)
                              (and (eq (car-safe f) 'use-package)
                                   (eq (cadr f) 'hintsight)))
                            forms)))

  (it "turns hintsight-mode on once completion-preview loads"
    (expect (plist-get (cddr block) :after) :to-be 'completion-preview)
    (expect (use-package-body-forms (cddr block) :config) :to-contain '(hintsight-mode)))

  (it "turns hintsight-llm-mode on in text buffers, those open already included"
    (let ((config (use-package-body-forms (cddr block) :config)))
      (expect config :to-contain '(add-hook 'text-mode-hook #'hintsight-llm-mode))
      (expect (completion-config-tests--has-form '(hintsight-llm-mode) config)
              :to-be-truthy)))

  (it "draws the bar's words in medium weight"
    (expect (use-package-body-forms (cddr block) :config)
            :to-contain '(set-face-attribute 'hintsight-bar nil :weight 'medium)))

  (it "logs the model's suggestions under the state dir, outside the tracked tree"
    (expect (plist-get (completion-config-tests--settings 'hintsight)
                       'hintsight-llm-log-file)
            :to-equal '(file-name-concat doom-state-dir "hintsight-llm.log")))

  (it "offers the word list of the input method's language first"
    (expect (plist-get (completion-config-tests--settings 'hintsight)
                       'hintsight-input-method-languages)
            :to-equal 'input-method-languages))

  (it "leaves the bar to the package: no bar advice or M-digit keys here"
    (let ((symbols (flatten-tree forms)))
      (expect (memq 'completion-preview-refresh-bar symbols) :to-be nil)
      (expect (memq 'completion-preview-insert-indexed symbols) :to-be nil))))

(describe "completion prediction wiring"
  :var* ((forms (completion-config-tests--top-level-forms))
         (has (lambda (form) (completion-config-tests--has-form form forms))))

  (it "refreshes the preview after the DEL of org and of evil's insert state"
    (let ((config (use-package-body-forms
                   (cddr (cl-find-if (lambda (f)
                                       (and (eq (car-safe f) 'use-package)
                                            (eq (cadr f) 'completion-preview)))
                                     forms))
                   :config)))
      (expect (completion-config-tests--has-form
               '(add-to-list 'completion-preview-commands cmd) config)
              :to-be-truthy)
      (dolist (command '(org-self-insert-command org-delete-backward-char
                         evil-delete-backward-char-and-join))
        (expect (completion-config-tests--has-form command config) :to-be-truthy))))

  (it "shows no preview right after a heading's stars, where M-l demotes"
    (let ((config (use-package-body-forms
                   (cddr (cl-find-if (lambda (f)
                                       (and (eq (car-safe f) 'use-package)
                                            (eq (cadr f) 'completion-preview)))
                                     forms))
                   :config)))
      (expect config :to-contain
              '(add-hook 'completion-preview-inhibit-functions
                         #'after-org-heading-stars-p))))

  (it "ranks the preview's candidates with hintsight-sort"
    (expect (plist-get (completion-config-tests--settings 'completion-preview)
                       'completion-preview-sort-function)
            :to-equal '#'hintsight-sort))

  (it "completes words from hintsight's capf for buffer words and its word list"
    (expect (funcall has ''(cape-file yasnippet-capf hintsight-completion-at-point
                            cape-keyword))
            :to-be-truthy)
    (expect (funcall has ''cape-dict) :to-be nil))

  (it "leaves lsp and cape-super lists in the order their tables declare"
    (let ((overrides (eval (plist-get (completion-config-tests--settings 'orderless)
                                      'completion-category-overrides)
                           t)))
      (dolist (category '(lsp-capf cape-super))
        (expect (alist-get category overrides) :to-be nil))))

  (it "turns savehist on at the first input, for the minibuffer histories"
    (let ((block (cl-find-if (lambda (f)
                               (and (eq (car-safe f) 'use-package)
                                    (eq (cadr f) 'savehist)))
                             forms)))
      (expect (plist-get (cddr block) :hook)
              :to-equal '(doom-first-input . savehist-mode)))))

(describe "yasnippet-capf search distance"
  ;; completion-preview calls the capf on every keystroke; unbounded, its
  ;; symbol lookup scans from point-min, so deep in a big file typing lags.
  :var* ((distance (plist-get (completion-config-tests--settings 'yasnippet-capf)
                              'yasnippet-capf-max-search-distance)))

  (it "is bounded"
    (expect (natnump distance) :to-be t)
    (expect distance :to-be-greater-than 0))

  (it "still finds the whole symbol at point deep in a big buffer"
    (with-temp-buffer
      (emacs-lisp-mode)
      (dotimes (_ 20000) (insert "filler-word "))
      (insert "(some-snippet-key")
      (expect (thing-at-point-looking-at "\\(?:\\sw\\|\\s_\\)+" distance)
              :to-be-truthy)
      (expect (match-string 0) :to-equal "some-snippet-key"))))

;;; config-tests.el ends here
