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
(require 'org-goto)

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

(defun org-tests--insert (content direction)
  "Text and point after `org--insert-item' in DIRECTION over CONTENT."
  (with-org-buffer content
    (org--insert-item direction)
    (list (buffer-substring-no-properties (point-min) (point-max)) (point))))

(describe "org--insert-item cases"
  (it "keeps the item text whole wherever point is in it"
    (expect (org-tests--insert "- o^ne\n- two\n" 'below) :to-equal '("- one\n- \n- two\n" 9))
    (expect (org-tests--insert "- one\n- t^wo\n" 'above) :to-equal '("- one\n- \n- two\n" 9)))

  (it "carries an unchecked checkbox over"
    (expect (org-tests--insert "- [ ] one^\n" 'below) :to-equal '("- [ ] one\n- [ ] \n" 17))
    (expect (org-tests--insert "- [X] one^\n" 'above) :to-equal '("- [ ] \n- [X] one\n" 7)))

  (it "lands on the new item after an empty last item"
    (expect (org-tests--insert "* H\n- a\n- ^\n* I\n" 'below)
            :to-equal '("* H\n- a\n- \n- \n* I\n" 14)))

  (it "adds table rows below and above"
    (expect (org-tests--insert "| a |\n| ^1 |\n| 2 |\n" 'below)
            :to-equal '("| a |\n| 1 |\n|   |\n| 2 |\n" 15))
    (expect (org-tests--insert "| a |\n| ^1 |\n| 2 |\n" 'above)
            :to-equal '("| a |\n|   |\n| 1 |\n| 2 |\n" 9)))

  (it "keeps the heading level"
    (expect (org-tests--insert "* a\n** b^\nbody\n" 'below) :to-equal '("* a\n** b\nbody\n** \n" 18))
    (expect (org-tests--insert "* a\n** b^\nbody\n" 'above) :to-equal '("* a\n** \n** b\nbody\n" 8)))

  (it "starts a top-level heading after text before the first heading"
    (expect (org-tests--insert "text^\n" 'below) :to-equal '("text\n* \n" 8))
    (expect (car (org-tests--insert "te^xt\n" 'below)) :to-equal "text\n* \n"))

  (it "carries a keyword that is not the first of its sequence"
    (let ((org-todo-keywords '((sequence "TODO" "NEXT" "|" "DONE"))))
      (expect (car (org-tests--insert "* NEXT x^\n" 'below)) :to-equal "* NEXT x\n* NEXT \n")))

  (it "reopens a done heading with the first keyword"
    (let ((org-todo-keywords '((sequence "TODO" "DONE"))))
      (expect (car (org-tests--insert "* DONE x^\n" 'below)) :to-equal "* DONE x\n* TODO \n"))
    ;; handed anything but a keyword, org-todo cycles to the first sequence's
    (let ((org-todo-keywords '((sequence "TODO" "|" "DONE")
                               (sequence "WAIT" "|" "CANCELLED"))))
      (expect (car (org-tests--insert "* CANCELLED x^\n" 'below))
              :to-equal "* CANCELLED x\n* WAIT \n")))

  (it "shows a heading inserted under a folded one"
    (with-org-buffer "* one\n** sub^\nbody\n* two\n"
      (org-overview)
      (org--insert-item 'below)
      (expect (org-invisible-p) :to-be nil)))

  (it "enters insert state under evil, but not in emacs state"
    (dolist (emacs-state '(nil t))
      (let ((evil-local-mode t) inserted)
        (cl-letf (((symbol-function 'evil-emacs-state-p) (lambda () emacs-state))
                  ((symbol-function 'evil-insert-state) (lambda () (setq inserted t))))
          (with-org-buffer "* one^\n" (org--insert-item 'below)))
        (expect inserted :to-be (not emacs-state))))))

(describe "org-insert-item-below/above"
  (it "repeat COUNT times"
    (with-org-buffer "* one^\n"
      (org-insert-item-below 2)
      (expect (count-lines (point-min) (point-max)) :to-equal 3))
    (with-org-buffer "* one^\n"
      (org-insert-item-above 2)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "* \n* \n* one\n"))))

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
      (expect (line-number-at-pos) :to-equal 2)
      (expect (point) :to-equal 17)))

  (it "lands on the cell text of an unpadded cell"
    (with-org-buffer "| a |b|\n| 1 |^2|\n"
      (org-table-previous-row)
      (expect (point) :to-equal 7)
      (expect (looking-at "b |") :to-be-truthy)))

  (it "lands on the text of an unpadded cell it does not realign"
    (with-org-buffer "| a |b|\n| 1 |^2|\n"
      (let ((org-table-may-need-update nil))
        (org-table-previous-row))
      (expect (looking-at "b|") :to-be-truthy)))

  (it "stays in the first row"
    (with-org-buffer "| a^ |\n| b |\n"
      (org-table-previous-row)
      (expect (point) :to-equal 3)))

  (it "realigns a table that needs it, when realigning is on"
    (with-org-buffer "| a | b |\n| 1 | 22222 |\n| 3 | ^4 |\n"
      (let ((org-table-may-need-update t))
        (org-table-previous-row))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "| a |     b |\n| 1 | 22222 |\n| 3 |     4 |\n")
      (expect (point) :to-equal 21))
    (dolist (settings '((t nil) (nil t)))
      (with-org-buffer "| a | b |\n| 1 | 22222 |\n| 3 | ^4 |\n"
        (let ((org-table-automatic-realign (car settings))
              (org-table-may-need-update (cadr settings)))
          (org-table-previous-row))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "| a | b |\n| 1 | 22222 |\n| 3 | 4 |\n"))))

  (it "evaluates a formula typed into the cell"
    (with-org-buffer "| a |\n| =1+2^ |\n"
      (org-table-previous-row)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "| a |\n| 3 |\n#+TBLFM: $1=1+2\n")))

  (it "recalculates a row marked for it"
    (with-org-buffer "|   | a | b |\n| # | 2 | ^  |\n#+TBLFM: $3=$2*2\n"
      (let ((org-table-may-need-update t))
        (org-table-previous-row))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal "|   | a | b |\n| # | 2 | 4 |\n#+TBLFM: $3=$2*2\n"))))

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

(defun org-tests--visible-levels ()
  "Levels of the visible headings, in order."
  (save-excursion
    (goto-char (point-min))
    (seq-keep (lambda (line)
                (forward-line (if (= line 0) 0 1))
                (and (org-at-heading-p) (not (org-invisible-p)) (org-outline-level)))
              (number-sequence 0 (1- (count-lines (point-min) (point-max)))))))

(defmacro org-tests--in-window (&rest body)
  "Run BODY with the window showing the whole buffer, messages captured in `echoed'."
  `(let (echoed)
     (cl-letf (((symbol-function 'window-start) (lambda (&rest _) (point-min)))
               ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (setq echoed (apply #'format fmt args)))))
       ,@body)
     echoed))

(describe "org's own folds"
  (it "org--get-foldlevel sees a folded heading"
    (with-org-buffer "* a\n** b\n*** c\n"
      (outline-hide-sublevels 2)
      (expect (org-tests--in-window (expect (org--get-foldlevel) :to-equal 2)) :to-be nil)))

  (it "org-open-fold opens a folded heading"
    (with-org-buffer "* a\n** b\n"
      (org-overview)
      (org-open-fold)
      (expect (org-tests--visible-levels) :to-equal '(1 2)))))

(describe "fold levels"
  (defconst org-tests--deep "* a\n** b\n*** c\n**** d\n* e\n** f\n")

  (it "unfolds one more level per call"
    (with-org-buffer org-tests--deep
      (org-overview)
      (expect (org-tests--in-window (org-show-next-fold-level)) :to-equal "Folded to level 2")
      (expect (org-tests--visible-levels) :to-equal '(1 2 1 2))
      (expect (org-tests--in-window (org-show-next-fold-level 2)) :to-equal "Folded to level 4")
      (expect (org-tests--visible-levels) :to-equal '(1 2 3 4 1 2))))

  (it "folds one level back per call, never past the top"
    (with-org-buffer org-tests--deep
      (outline-hide-sublevels 3)
      (expect (org-tests--in-window (org-hide-next-fold-level)) :to-equal "Folded to level 2")
      (expect (org-tests--visible-levels) :to-equal '(1 2 1 2))
      (expect (org-tests--in-window (org-hide-next-fold-level 5)) :to-equal "Folded to level 1")
      (expect (org-tests--visible-levels) :to-equal '(1 1))))

  (it "counts a fully open buffer as level 1"
    (with-org-buffer org-tests--deep
      (outline-show-all)
      (expect (org-tests--in-window (org-show-next-fold-level)) :to-equal "Folded to level 2")
      (outline-show-all)
      (expect (org-tests--in-window (org--get-foldlevel)) :to-be nil)
      (expect (org-tests--in-window (org-hide-next-fold-level)) :to-equal "Folded to level 1")))

  (it "reads the fold level of the visible area only"
    (with-org-buffer org-tests--deep
      (outline-hide-sublevels 3)
      (let ((level nil))
        (cl-letf (((symbol-function 'window-start) (lambda (&rest _) (point-min)))
                  ((symbol-function 'window-end) (lambda (&rest _) 9)))
          (setq level (org--get-foldlevel)))
        (expect level :to-equal 1))
      (let ((level nil))
        (cl-letf (((symbol-function 'window-start) (lambda (&rest _) (point-min)))
                  ((symbol-function 'window-end) (lambda (&rest _) (point-max))))
          (goto-char (point-max))
          (setq level (org--get-foldlevel)))
        (expect level :to-equal 3)
        (expect (point) :to-equal (point-max))))))

(describe "org-cycle-only-current-subtree-h"
  (defconst org-tests--tree "* a^\n** b\nbody\n* c\n")

  (it "opens a folded heading one level"
    (with-org-buffer org-tests--tree
      (org-overview)
      (let ((this-command 'x) (last-command 'y))
        (expect (org-cycle-only-current-subtree-h) :to-be t))
      (expect (org-tests--visible-levels) :to-equal '(1 2 1))
      (expect (save-excursion (forward-line 2) (org-invisible-p)) :to-be-truthy)))

  (it "closes it again when repeated"
    (with-org-buffer org-tests--tree
      (org-overview)
      (let ((this-command 'x) (last-command 'x))
        (org-cycle-only-current-subtree-h)
        (expect (org-cycle-only-current-subtree-h) :to-be t))
      (expect (org-tests--visible-levels) :to-equal '(1 1))))

  (it "works from anywhere on the heading line"
    (with-org-buffer org-tests--tree
      (org-overview)
      (goto-char 3)
      (let ((this-command 'x) (last-command 'y))
        (org-cycle-only-current-subtree-h))
      (expect (point) :to-equal 3)
      (expect (org-tests--visible-levels) :to-equal '(1 2 1))))

  (it "with ARG only opens a folded heading"
    (with-org-buffer org-tests--tree
      (let ((this-command 'x) (last-command 'x))
        (expect (org-cycle-only-current-subtree-h t) :to-be nil))
      (expect (org-tests--visible-levels) :to-equal '(1 2 1)))
    (with-org-buffer org-tests--tree
      (org-overview)
      (org-open-fold)
      (expect (org-tests--visible-levels) :to-equal '(1 2 1)))
    (with-org-buffer org-tests--tree
      (let ((this-command 'x) (last-command 'x))
        (org-open-fold))
      (expect (org-tests--visible-levels) :to-equal '(1 2 1))))

  (it "leaves archived trees, shift-tab and non-headings alone"
    (with-org-buffer "* a :ARCHIVE:^\n** b\n"
      (org-overview)
      (let ((org-cycle-open-archived-trees nil))
        (expect (org-cycle-only-current-subtree-h) :to-be nil))
      (expect (org-tests--visible-levels) :to-equal '(1))
      (let ((org-cycle-open-archived-trees t) (this-command 'x) (last-command 'y))
        (expect (org-cycle-only-current-subtree-h) :to-be t))
      (expect (org-tests--visible-levels) :to-equal '(1 2)))
    (with-org-buffer "* a^\n** b\n"
      (org-overview)
      (let ((this-command 'org-shifttab))
        (expect (org-cycle-only-current-subtree-h) :to-be nil))
      (expect (org-tests--visible-levels) :to-equal '(1)))
    (with-org-buffer "te^xt\n* a\n"
      (expect (org-cycle-only-current-subtree-h) :to-be nil)))

  (it "leaves LaTeX to cdlatex"
    (defvar org-cdlatex-mode)
    (dolist (spot '((t nil) (nil t)))
      (with-org-buffer "* a^\n** b\n"
        (org-overview)
        (let ((org-cdlatex-mode t) (this-command 'x) (last-command 'y))
          (cl-letf (((symbol-function 'org-inside-LaTeX-fragment-p) (lambda () (car spot)))
                    ((symbol-function 'org-inside-latex-macro-p) (lambda () (cadr spot))))
            (expect (org-cycle-only-current-subtree-h) :to-be nil))))
      (with-org-buffer "* a^\n** b\n"
        (org-overview)
        (let ((org-cdlatex-mode nil) (this-command 'x) (last-command 'y))
          (cl-letf (((symbol-function 'org-inside-LaTeX-fragment-p) (lambda () t)))
            (expect (org-cycle-only-current-subtree-h) :to-be t)))))))

(defvar org-inline-image-overlays)

(defun org-tests--toggle-images (content &rest args)
  "Run `org--toggle-inline-images-in-subtree' with ARGS over CONTENT.
Image overlays sit on each \"IMG\"; return result, display calls, overlays left."
  (let (displayed result)
    (with-org-buffer content
      (let ((org-inline-image-overlays nil))
        (save-excursion
          (goto-char (point-min))
          (while (search-forward "IMG" nil t)
            (let ((ov (make-overlay (match-beginning 0) (match-end 0))))
              (overlay-put ov 'org-image-overlay t)
              (push ov org-inline-image-overlays))))
        (overlay-put (make-overlay 1 2) 'face 'bold)
        (cl-letf (((symbol-function 'org-display-inline-images)
                   (lambda (&rest a) (push a displayed))))
          (setq result (apply #'org--toggle-inline-images-in-subtree args)))
        (list result (nreverse displayed)
              (length org-inline-image-overlays)
              (length (overlays-in (point-min) (point-max))))))))

(describe "org--toggle-inline-images-in-subtree"
  (it "displays the images of the subtree that shows none"
    (expect (org-tests--toggle-images "* H^\nbody\n* I\n")
            :to-equal '(t ((t t 1 9)) 0 1)))

  (it "covers the text before the first heading"
    (expect (org-tests--toggle-images "te^xt\n* H\n")
            :to-equal '(t ((t t 1 6)) 0 1)))

  (it "takes an explicit region"
    (expect (org-tests--toggle-images "* H^\nbody\n" 2 4)
            :to-equal '(t ((t t 2 4)) 0 1)))

  (it "hides the images the subtree shows, and only those"
    (expect (org-tests--toggle-images "* H^\nIMG\n* I\nIMG\n")
            :to-equal '(nil nil 1 2)))

  (it "redisplays them with REFRESH"
    (expect (org-tests--toggle-images "* H^\nIMG\n" nil nil t)
            :to-equal '(t ((t t 1 8)) 0 1))))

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

(defconst org-tests--dwim-targets
  '(push-button org-cite-follow org-goto-ret toc-org-insert-toc org-force-cycle-archived
    org-todo org-update-checkbox-count org-update-parent-todo-statistics
    org--toggle-inline-images-in-subtree org-latex-preview-clear-overlays
    org-latex-preview--preview-region org-clock-update-time-maybe
    org-footnote-goto-definition org-footnote-goto-previous-reference
    org-follow-timestamp-link org-table-calc-current-TBLFM org-table-recalculate
    org-table-blank-field evil-change-state org-babel-lob-execute-maybe
    org-update-statistics-cookies org-babel-execute-src-block org-latex-preview
    org-open-at-point org-toggle-checkbox)
  "Commands `org-dwim-at-point' dispatches to, stubbed to record their calls.")

(defvar org-latex-preview-process-default)
(defvar evil-local-mode nil)

(defun org-tests--dwim-arg (arg)
  "ARG as recorded: an org element becomes its type."
  (if (and (consp arg) (memq (org-element-type arg)
                             (append org-element-all-elements org-element-all-objects)))
      (org-element-type arg)
    arg))

(defun org-tests--dwim (content &rest opts)
  "Run `org-dwim-at-point' over CONTENT with dispatch targets stubbed; return calls.
OPTS: :arg prefix arg, :no-toc leaves toc-org undefined, :setup a function
run in the buffer first."
  (let ((calls nil)
        (org-latex-preview-process-default 'dvisvgm)
        (org-todo-keywords (or (plist-get opts :keywords) '((sequence "TODO" "DONE"))))
        (evil-local-mode (plist-get opts :evil))
        (saved (mapcar (lambda (name) (cons name (symbol-function name)))
                       org-tests--dwim-targets)))
    (with-org-buffer content
      (when-let* ((setup (plist-get opts :setup))) (funcall setup))
      (unwind-protect
          (with-fake-feature 'org-latex-preview
            (cl-letf* ((fake-require (symbol-function 'require))
                       ((symbol-function 'require)
                        (lambda (feature &rest args)
                          (when (eq feature 'org-latex-preview) (push '(require) calls))
                          (apply fake-require feature args)))
                       ((symbol-function 'message)
                        (lambda (fmt &rest args)
                          (push (list 'message (apply #'format fmt args)) calls))))
              ;; stubs go in after org-mode, whose fold advice would wrap them
              (dolist (name org-tests--dwim-targets)
                (fset name (lambda (&rest args)
                             (interactive)
                             (push (append (list name)
                                           (mapcar #'org-tests--dwim-arg args)
                                           (when (eq name 'org-table-recalculate)
                                             (list :prefix current-prefix-arg :at (point))))
                                   calls))))
              (when (plist-get opts :no-toc) (fset 'toc-org-insert-toc nil))
              (org-dwim-at-point (plist-get opts :arg))))
        (dolist (pair saved) (fset (car pair) (cdr pair)))))
    (nreverse calls)))

(describe "org-dwim-at-point dispatch"
  (it "follows a citation"
    (expect (org-tests--dwim "[cite:@k^ey]" :arg 4)
            :to-equal '((org-cite-follow citation-reference 4))))

  (it "follows a citation from inside bold markup"
    (expect (org-tests--dwim "*[cite:@k^ey]*")
            :to-equal '((org-cite-follow citation-reference nil))))

  (it "presses a button at point"
    (expect (org-tests--dwim "a ^button"
                             :setup (lambda () (make-text-button 3 9)))
            :to-equal '((push-button))))

  (it "follows footnotes both ways"
    (expect (org-tests--dwim "x[fn:1^] y\n\n[fn:1] def\n")
            :to-equal '((org-footnote-goto-definition "1")))
    (expect (org-tests--dwim "[fn:^1] def\n\nx[fn:1]\n")
            :to-equal '((org-footnote-goto-previous-reference "1"))))

  (it "updates a clock line and follows timestamps"
    (expect (org-tests--dwim "* H\nCLOCK: [2026-01-01 Thu 10:00]--[2026-01-0^1 Thu 11:00] =>  1:00\n")
            :to-equal '((org-clock-update-time-maybe)))
    (expect (org-tests--dwim "<2026-01-01 Th^u>")
            :to-equal '((org-follow-timestamp-link)))
    (expect (org-tests--dwim "* H\nSCHEDULED: <2026-01-0^1 Thu>\n")
            :to-equal '((org-follow-timestamp-link))))

  (it "recalculates a table from its first row"
    (expect (org-tests--dwim "| a |\n| 1 |^\n")
            :to-equal '((org-table-recalculate :prefix t :at 8)))
    (expect (org-tests--dwim "^| a |\n" :arg '(4))
            :to-equal '((org-table-recalculate :prefix (4) :at 1))))

  (it "applies the TBLFM line at point"
    (expect (org-tests--dwim "| a |\n| 1 |\n#+TBLFM: $1=^2\n")
            :to-equal '((org-table-calc-current-TBLFM))))

  (it "blanks a cell and recalculates"
    (expect (org-tests--dwim "| ^a |\n" :arg 2)
            :to-equal '((org-table-blank-field) (org-table-recalculate 2 :prefix nil :at 3))))

  (it "enters insert state in an empty cell under evil"
    (expect (org-tests--dwim "| ^ |\n" :evil t)
            :to-equal '((org-table-blank-field) (org-table-recalculate nil :prefix nil :at 3)
                        (evil-change-state insert)))
    (expect (org-tests--dwim "| ^ |\n")
            :to-equal '((org-table-blank-field) (org-table-recalculate nil :prefix nil :at 3)))
    (expect (org-tests--dwim "| ^a |\n" :evil t)
            :to-equal '((org-table-blank-field) (org-table-recalculate nil :prefix nil :at 3))))

  (it "runs babel calls, statistics cookies, source blocks and latex"
    (expect (org-tests--dwim "#+call: fo^o()\n") :to-equal '((org-babel-lob-execute-maybe)))
    (expect (org-tests--dwim "* H [1^/2]\n" :arg 3)
            :to-equal '((org-update-statistics-cookies 3)))
    (expect (org-tests--dwim "#+begin_src emacs-lisp\n(+ 1^ 2)\n#+end_src\n" :arg 5)
            :to-equal '((org-babel-execute-src-block 5)))
    (expect (org-tests--dwim "src_emacs-lisp{(+ ^1 2)}")
            :to-equal '((org-babel-execute-src-block nil)))
    (expect (org-tests--dwim "$x^^2$" :arg 6) :to-equal '((org-latex-preview 6)))
    (expect (org-tests--dwim "\\begin{equation}\nx^\n\\end{equation}\n")
            :to-equal '((org-latex-preview nil))))

  (it "opens links, and toggles image links in place"
    (expect (org-tests--dwim "[[https://e^x.com]]" :arg 7)
            :to-equal '((org-open-at-point 7)))
    (expect (org-tests--dwim "see [[file:a.p^ng]] here")
            :to-equal '((org--toggle-inline-images-in-subtree 5 20))))

  (it "refreshes the images of a paragraph"
    (expect (org-tests--dwim "pla^in text\n")
            :to-equal '((org--toggle-inline-images-in-subtree))))

  (it "treats markup as the paragraph around it"
    (expect (org-tests--dwim "*bo^ld* text\n")
            :to-equal '((org--toggle-inline-images-in-subtree))))

  (it "toggles a checkbox from the item's bullet"
    (expect (org-tests--dwim "- [ ]^ item\n") :to-equal '((org-toggle-checkbox (16))))
    (expect (org-tests--dwim "- [X]^ item\n") :to-equal '((org-toggle-checkbox nil))))

  (it "toggles a checkbox from the item's text, as the docstring says"
    (expect (org-tests--dwim "- [ ] it^em\n") :to-equal '((org-toggle-checkbox (16))))
    (expect (org-tests--dwim "- [X] it^em\n") :to-equal '((org-toggle-checkbox nil))))

  (it "opens a timestamp or link the parser does not see"
    (expect (org-tests--dwim "* H\n:PROPERTIES:\n:A: <2026-01-0^1 Thu>\n:END:\n")
            :to-equal '((org-open-at-point)))
    (expect (org-tests--dwim "* H\n:PROPERTIES:\n:A: <2026-01-01 Thu>--<2026-01-0^2 Fri>\n:END:\n")
            :to-equal '((org-open-at-point)))
    (expect (org-tests--dwim "* H\n:PROPERTIES:\n:A: https://ex^.com\n:END:\n")
            :to-equal '((org-open-at-point))))

  (it "refreshes the images of anything else"
    (expect (org-tests--dwim "* H\n:PROPERTIES:\n:A: ^1\n:END:\n")
            :to-equal '((org--toggle-inline-images-in-subtree 18 24)))))

(describe "org-dwim-at-point on headings"
  (defun org-tests--heading-tail (beg end)
    "The calls every heading ends with, for a subtree from BEG to END."
    `((org-update-checkbox-count) (org-update-parent-todo-statistics)
      (org--toggle-inline-images-in-subtree ,beg ,end) (require)
      (org-latex-preview--preview-region dvisvgm ,beg ,end)))

  (it "only refreshes a plain heading"
    (expect (org-tests--dwim "* Pla^in\nbody\n* Next\n")
            :to-equal (org-tests--heading-tail 1 13)))

  (it "marks a todo or scheduled heading done"
    (expect (org-tests--dwim "* TODO ta^sk\n")
            :to-equal (cons '(org-todo done) (org-tests--heading-tail 1 12)))
    (expect (org-tests--dwim "* ta^sk\nSCHEDULED: <2026-01-01 Thu>\n")
            :to-equal (cons '(org-todo done) (org-tests--heading-tail 1 35))))

  (it "reopens a done heading with the first keyword of its sequence"
    (expect (car (org-tests--dwim "* DONE ta^sk\n"
                                  :keywords '((sequence "NEXT" "TODO" "|" "DONE"))))
            :to-equal '(org-todo "NEXT"))
    (expect (car (org-tests--dwim "* DONE ta^sk\n" :keywords '((type "NEXT" "|" "DONE"))))
            :to-equal '(org-todo todo)))

  (it "cycles an archived heading"
    (expect (car (org-tests--dwim "* Old ^:ARCHIVE:\n"))
            :to-equal '(org-force-cycle-archived)))

  (it "updates a table of contents when toc-org is around"
    (expect (seq-take (org-tests--dwim "* Contents ^:TOC:\n") 6)
            :to-equal '((toc-org-insert-toc) (message "Updating table of contents")
                        (org-update-checkbox-count) (org-update-parent-todo-statistics)
                        (toc-org-insert-toc) (message "Updating table of contents")))
    (expect (seq-take (org-tests--dwim "* Contents ^:TOC:\n" :no-toc t) 3)
            :to-equal '((org-update-checkbox-count) (org-update-parent-todo-statistics)
                        (org--toggle-inline-images-in-subtree 1 17))))

  (it "returns from org-goto on a heading"
    (let ((org-goto-map (make-sparse-keymap)))
      (expect (car (org-tests--dwim "* Hea^d\n"
                                    :setup (lambda () (use-local-map org-goto-map))))
              :to-equal '(org-goto-ret))))

  (it "clears image previews as well as LaTeX ones"
    (expect (last (org-tests--dwim "* Hea^d\n[[file:a.png]]\n"
                                   :setup (lambda ()
                                            (overlay-put (make-overlay 9 23) 'org-image-overlay t))))
            :to-equal '((org-latex-preview-clear-overlays 1 22)))))

(describe "org-clear-babel-results-h"
  (it "removes the RESULTS block under the src block at point"
    (with-org-buffer
        "#+begin_src emacs-lisp\n^(+ 1 2)\n#+end_src\n\n#+RESULTS:\n: 3\n"
      (expect (org-clear-babel-results-h) :to-be t)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :not :to-match "RESULTS")))
  (it "keeps the results when point is on the block's begin line"
    (with-org-buffer
        "#+begin_src emacs-lisp^\n(+ 1 2)\n#+end_src\n\n#+RESULTS:\n: 3\n"
      (expect (org-clear-babel-results-h) :to-be nil)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "RESULTS")))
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
