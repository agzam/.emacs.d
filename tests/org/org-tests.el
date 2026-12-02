;;; tests/org/org-tests.el --- org/autoload/org.el specs -*- lexical-binding: t; -*-
;; Runs against BUILT-IN org (test-elpa carries only buttercup); the module
;; targets the elpaca-menu org build, but these helpers stick to stable API.
;; Smoke-only siblings: org-dwim-at-point past its heading branch,
;; org-cycle-only-current-subtree-h and the fold-level pair (window-bound).

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'org)

(load-module-file "modules/org/autoload/org.el")

(defmacro with-org-buffer (content &rest body)
  "Run BODY in a fundamentally quiet org-mode temp buffer over CONTENT.
Point starts at the position of the ^ marker (removed), else point-min."
  (declare (indent 1))
  `(with-temp-buffer
     (delay-mode-hooks (org-mode))
     (insert ,content)
     (goto-char (point-min))
     (if (search-forward "^" nil t)
         (delete-char -1)
       (goto-char (point-min)))
     ,@body))

;; NOTE buttercup's :var is no use here: for special variables the binding
;; is live while the suite BUILDS, not when specs run - bind inside `it'.
(describe "org-get-todo-keywords-for"
  (it "returns the whole sequence a keyword belongs to, markers stripped"
    (let ((org-todo-keywords '((sequence "TODO(t)" "ONGOING(o)" "|" "DONE(d)"))))
      ;; the "|" separator survives - doom.d parity
      (expect (org-get-todo-keywords-for "ONGOING")
              :to-equal '("TODO" "ONGOING" "|" "DONE"))))
  (it "returns nil for a foreign keyword"
    (let ((org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)"))))
      (expect (org-get-todo-keywords-for "NOPE") :to-be nil)))
  (it "returns nil without a keyword"
    (expect (org-get-todo-keywords-for) :to-be nil)))

(describe "org--insert-item"
  (it "inserts a heading below, after the current subtree"
    (with-org-buffer "* one^\nbody\n* two\n"
      (org--insert-item 'below)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "* one\nbody\n* \n* two\n")
      (expect (org-at-heading-p) :to-be-truthy)))
  (it "inserts a heading above the current one"
    (with-org-buffer "* one^\nbody\n"
      (org--insert-item 'above)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "* \n* one\nbody\n")))
  (it "carries the todo keyword over"
    (with-org-buffer "* TODO task^\n"
      (org--insert-item 'below)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "\\* TODO \n")))
  (it "inserts a list item below"
    (with-org-buffer "- one^\n- two\n"
      (org--insert-item 'below)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "- one\n- \n- two\n"))))

(describe "org-insert-item-below/above"
  (it "repeat COUNT times"
    (with-org-buffer "* one^\n"
      (org-insert-item-below 2)
      (expect (count-lines (point-min) (point-max)) :to-equal 3))))

;; NOTE no buttercup spies on org edit commands: every `org-mode' call runs
;; `org-fold--advice-edit-commands', whose advice-add rewrites the advised
;; symbol's function cell and orphans the spy bookkeeping.  cl-letf instead.
(describe "org-shift-return"
  (it "falls through to org-return outside tables"
    (let (called)
      (cl-letf (((symbol-function 'org-return)
                 (lambda (&rest args) (setq called args))))
        (with-org-buffer "text^"
          (org-shift-return 1)))
      (expect called :to-equal '(nil 1))))
  (it "copies down inside a table"
    (let (called)
      (cl-letf (((symbol-function 'org-table-copy-down)
                 (lambda (&rest args) (setq called args))))
        (with-org-buffer "| a |\n|^ b |\n"
          (org-shift-return 1)))
      (expect called :to-equal '(1)))))

(describe "org-table-previous-row"
  (it "moves to the same column one row up"
    (with-org-buffer "| a | b |\n| 1 | 2 |\n| 3 | ^4 |\n"
      (expect (org-table-current-column) :to-equal 2)
      (org-table-previous-row)
      (expect (org-table-current-column) :to-equal 2)
      (expect (line-number-at-pos) :to-equal 2))))

(describe "fold commands"
  (it "org-close-all-folds hides body text, org-open-all-folds reveals it"
    (with-org-buffer "* one\nbody one\n** sub\nbody sub\n"
      (org-close-all-folds)
      (expect (org-fold-folded-p (save-excursion
                                   (goto-char (point-min))
                                   (search-forward "body one")
                                   (match-beginning 0)))
              :to-be-truthy)
      (org-open-all-folds)
      (expect (org-fold-folded-p (save-excursion
                                   (goto-char (point-min))
                                   (search-forward "body one")
                                   (match-beginning 0)))
              :to-be nil)))
  (it "aliases resolve to real functions"
    (expect (fboundp 'org-toggle-fold) :to-be-truthy)
    (expect (indirect-function 'org-close-fold)
            :to-equal (indirect-function 'outline-hide-subtree))))

(defun org-tests--subtree-end ()
  "End of the subtree of the first heading."
  (save-excursion (goto-char (point-min)) (org-end-of-subtree) (point)))

(describe "org-dwim-at-point on a heading"
  ;; previews live in org-latex-preview.el, without the old
  ;; org--latex-preview-region; the built-in org here has no such file
  (it "previews the LaTeX of a subtree that shows none"
    (defvar org-latex-preview-process-default)
    (let ((org-latex-preview-process-default 'dvisvgm) previewed)
      (with-fake-feature 'org-latex-preview
        (cl-letf (((symbol-function 'org-latex-preview--preview-region)
                   (lambda (&rest args) (setq previewed args)))
                  ((symbol-function 'org-latex-preview-clear-overlays) #'ignore)
                  ((symbol-function 'org--toggle-inline-images-in-subtree) #'ignore))
          (with-org-buffer "* Hea^ding\nSee $x^2$.\n* Next\n"
            (org-dwim-at-point)
            (expect previewed :to-equal (list 'dvisvgm 1 (org-tests--subtree-end))))))))

  (it "clears the LaTeX previews of a subtree that shows some"
    (let (cleared)
      (with-fake-feature 'org-latex-preview
        (cl-letf (((symbol-function 'org-latex-preview--preview-region) #'ignore)
                  ((symbol-function 'org-latex-preview-clear-overlays)
                   (lambda (&rest args) (setq cleared args)))
                  ((symbol-function 'org--toggle-inline-images-in-subtree) #'ignore))
          (with-org-buffer "* Hea^ding\nSee $x^2$.\n"
            (overlay-put (make-overlay 15 20) 'org-overlay-type 'org-latex-overlay)
            (org-dwim-at-point)
            (expect cleared :to-equal (list 1 (org-tests--subtree-end)))))))))

(describe "org-clear-babel-results-h"
  (it "removes the RESULTS block under the src block at point"
    (with-org-buffer
        "#+begin_src emacs-lisp\n^(+ 1 2)\n#+end_src\n\n#+RESULTS:\n: 3\n"
      (expect (org-clear-babel-results-h) :to-be t)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :not :to-match "RESULTS")))
  (it "returns nil when there is nothing to clear"
    (with-org-buffer "#+begin_src emacs-lisp\n^(+ 1 2)\n#+end_src\n"
      (expect (org-clear-babel-results-h) :to-be nil))
    (with-org-buffer "plain ^text\n"
      (expect (org-clear-babel-results-h) :to-be nil))))

;; NOTE cl-letf, not spy-on: media-open may be unloaded in this process
;; (web-browsing suites own it); a nil function cell exercises the
;; module-off branch deterministically either way.
(describe "org-follow-yt-link"
  (it "routes through media-open, https-normalized"
    (let (opened)
      (cl-letf (((symbol-function 'media-open)
                 (lambda (url) (setq opened url))))
        (org-follow-yt-link "//www.youtube.com/watch?v=q"))
      (expect opened :to-equal "https://www.youtube.com/watch?v=q")))
  (it "falls back to browse-url when the web-browsing module is off"
    (let (browsed)
      (cl-letf (((symbol-function 'media-open) nil)
                ((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq browsed url))))
        (org-follow-yt-link "//youtu.be/xyz"))
      (expect browsed :to-equal "https://youtu.be/xyz"))))
