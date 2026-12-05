;;; tests/git/config-tests.el --- modules/git/config.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(defun git-config-tests--top-level-forms ()
  "Read every top-level form out of the git module's config, in file order."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/git/config.el" test-config-root))
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(describe "forge bindings"
  ;; evil-collection-forge installs forge's magit bindings on evil-friendly
  ;; keys and resets this flag, with a message, whenever it finds it set.
  ;; Forge's autoloads define the flag t and consult it as soon as magit-mode
  ;; loads, and with :ensure heading `use-package-keywords' every keyword of
  ;; the use-package form (:preface included) runs inside elpaca's activation
  ;; callback, after those autoloads.  Only a top-level form ahead of the
  ;; use-package binds it early enough.
  (it "binds forge-add-default-bindings nil at top level, before use-package forge"
    (let* ((forms (git-config-tests--top-level-forms))
           (declaration (cl-position '(defvar forge-add-default-bindings nil)
                                     forms :test #'equal))
           (package (cl-position-if (lambda (f)
                                      (and (eq (car-safe f) 'use-package)
                                           (eq (cadr f) 'forge)))
                                    forms)))
      (expect declaration :not :to-be nil)
      (expect package :not :to-be nil)
      (expect declaration :to-be-less-than package))))

(describe "forge topic keys"
  ;; evil dropped evil-digit-argument-or-evil-beginning-of-line; its motion
  ;; state binds 0 to evil-beginning-of-line
  (it "moves to the line start on 0, as evil's motion state does"
    (let ((pairs (seq-mapcat #'map-form-key-pairs
                             (map-form-groups (git-config-tests--top-level-forms)
                                              'forge-topic-mode-map))))
      (expect (cdr (assoc "0" pairs)) :to-equal '(function evil-beginning-of-line)))))

(describe "embark browse keys"
  ;; both packages browse on a bare "b"; the config's convention is "b b"
  ;; for the Emacs view and "b o" for the external browser
  :var* ((forms (git-config-tests--top-level-forms))
         (package-form
          (lambda (name)
            (cl-find-if (lambda (f)
                          (and (eq (car-safe f) 'use-package)
                               (eq (cadr f) name)))
                        forms))))

  (it "opens a github-topics PR in forge on b b, in the browser on b o"
    (let ((layout (map-form-prefix-keys (funcall package-form 'github-topics)
                                        'github-topics-pr-map "b")))
      (expect (car layout) :to-be nil)
      (expect (cdr layout) :to-have-same-items-as '("b" "o"))))

  (dolist (map '(remoto-embark-repo-map
                 remoto-embark-dir-map
                 remoto-embark-file-map
                 remoto-embark-branch-map
                 remoto-embark-issue-map))
    (it (format "opens %s in Emacs on b b, in the browser on b o" map)
      (let ((layout (map-form-prefix-keys (funcall package-form 'remoto) map "b")))
        (expect (car layout) :to-be nil)
        (expect (cdr layout) :to-have-same-items-as '("b" "o")))))

  ;; an owner page is a forge page only - remoto has no Emacs view for it
  (it "gives a remoto owner the browser half alone"
    (let ((layout (map-form-prefix-keys (funcall package-form 'remoto)
                                        'remoto-embark-owner-map "b")))
      (expect (car layout) :to-be nil)
      (expect (cdr layout) :to-equal '("o")))))

(defvar magit-status-mode-hook)
(defvar magit-credential-hook)

(describe "magit status buffer"
  ;; a quoted mode name in add-hook! names a variable, not the mode's hook
  (it "wraps long lines through magit-status-mode-hook"
    (let ((magit-status-mode-hook nil)
          (magit-credential-hook nil)
          (magit (cl-find-if (lambda (f)
                               (and (eq (car-safe f) 'use-package)
                                    (eq (cadr f) 'magit)))
                             (git-config-tests--top-level-forms))))
      (dolist (f (use-package-body-forms (cddr magit) :config))
        (when (eq (car-safe f) 'add-hook!) (eval f t)))
      (expect magit-status-mode-hook :to-contain #'visual-line-mode))))

(describe "code-review recipe"
  ;; upstream no longer works with forge; the fork loads at its HEAD again
  (it "follows the HEAD of ag91's fork"
    (let* ((form (cl-find-if (lambda (f)
                               (and (eq (car-safe f) 'use-package)
                                    (eq (cadr f) 'code-review)))
                             (git-config-tests--top-level-forms)))
           (recipe (cadr (memq :ensure form))))
      (expect (car-safe recipe) :to-be 'code-review)
      (expect (plist-get (cdr recipe) :repo) :to-equal "ag91/code-review")
      (expect (plist-member (cdr recipe) :ref) :to-be nil))))

(describe "code-review browse-url handler"
  ;; the package autoloads register it at boot and on every live package
  ;; update; :init and :config wait for magit and forge
  :var* ((form (cl-find-if (lambda (f)
                             (and (eq (car-safe f) 'use-package)
                                  (eq (cadr f) 'code-review)))
                           (git-config-tests--top-level-forms)))
         (preface (use-package-body-forms (cddr form) :preface))
         (pr-url "https://github.com/agzam/foo/pull/12")
         (pr-handler '("\\`https?://github\\.com/[^/?#]+/[^/?#]+/pull/[0-9]+"
                       . code-review-browse-url))
         (mail-handler '("\\`mailto:" . browse-url--mailto)))

  (before-all (require 'browse-url))

  (after-each
    (advice-remove 'browse-url-select-handler
                   'browse-url-select-handler-no-code-review-a))

  (it "keeps the handler registered at boot out of browse-url"
    (let ((browse-url-default-handlers (list pr-handler mail-handler)))
      (dolist (f preface) (eval f t))
      (expect (browse-url-select-handler pr-url) :to-be nil)))

  (it "keeps it out when a package update registers it again"
    (let ((browse-url-default-handlers (list mail-handler)))
      (dolist (f preface) (eval f t))
      ;; what the package autoloads run once browse-url is loaded
      (add-to-list 'browse-url-default-handlers pr-handler)
      (expect (browse-url-select-handler pr-url) :to-be nil)))

  (it "leaves the other handlers in place"
    (let ((browse-url-default-handlers (list pr-handler mail-handler)))
      (dolist (f preface) (eval f t))
      (expect (browse-url-select-handler "mailto:someone@example.com")
              :to-be 'browse-url--mailto))))

;;; tests/git/config-tests.el ends here
