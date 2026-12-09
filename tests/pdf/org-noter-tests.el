;;; tests/pdf/org-noter-tests.el --- pdf/autoload/org-noter.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
;; org-noter-transient is a transient-define-prefix; the parser needs transient.
(require 'transient)

;; org-noter is absent from the batch tier: a stand-in for its session macro
;; must exist before the helpers that expand it load.
(defvar org-noter--session nil)
(defvar org-noter-property-note-location "NOTER_PAGE")
(defvar pdf-view-continuous t)
(unless (fboundp 'org-noter--with-valid-session)
  (defmacro org-noter--with-valid-session (&rest body)
    `(let ((session org-noter--session))
       (when session ,@body))))

(load-module-file "modules/pdf/autoload/org-noter.el")

(defmacro org-noter-tests--from-notes (&rest body)
  "Run BODY in an org notes buffer of a session; return the calls it made."
  `(let (calls
         (doc (generate-new-buffer " org-noter-tests-doc")))
     (unwind-protect
         (with-temp-buffer
           (setq major-mode 'org-mode)
           (let ((org-noter--session 'session)
                 (notes (current-buffer)))
             (cl-letf (((symbol-function 'org-noter--session-doc-buffer)
                        (lambda (s) (and (eq s 'session) doc)))
                       ((symbol-function 'switch-to-buffer-other-window)
                        (lambda (b) (push (list 'switch (if (eq b notes) 'notes 'doc)) calls)
                          (set-buffer b)))
                       ((symbol-function 'pdf-view-next-line-or-next-page)
                        (lambda (n) (push (list 'next-line n (current-buffer)) calls)))
                       ((symbol-function 'pdf-view-previous-line-or-previous-page)
                        (lambda (n) (push (list 'prev-line n (current-buffer)) calls)))
                       ((symbol-function 'pdf-view-next-page)
                        (lambda () (push (list 'next-page (current-buffer)) calls)))
                       ((symbol-function 'pdf-view-previous-page)
                        (lambda () (push (list 'prev-page (current-buffer)) calls)))
                       ((symbol-function 'image-scroll-down)
                        (lambda () (push (list 'top pdf-view-continuous (current-buffer)) calls)))
                       ((symbol-function 'image-scroll-up)
                        (lambda () (push (list 'bottom pdf-view-continuous (current-buffer)) calls))))
               ,@body)))
       (kill-buffer doc))
     (mapcar (lambda (call) (mapcar (lambda (x) (if (bufferp x) 'doc x)) call))
             (reverse calls))))

(describe "org-noter-sync"
  (it "syncs the page/chapter in a pdf-view buffer"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'org-noter-sync-current-page-or-chapter)
                   (lambda () (setq called 'pdf)))
                  ((symbol-function 'org-noter-sync-current-note)
                   (lambda () (setq called 'org))))
          (org-noter-sync)
          (expect called :to-be 'pdf)))))

  (it "syncs the note in an org buffer"
    (with-temp-buffer
      (setq major-mode 'org-mode)
      (let (called)
        (cl-letf (((symbol-function 'org-noter-sync-current-page-or-chapter)
                   (lambda () (setq called 'pdf)))
                  ((symbol-function 'org-noter-sync-current-note)
                   (lambda () (setq called 'org))))
          (org-noter-sync)
          (expect called :to-be 'org))))))

;; In a pdf-view buffer the scroll/page helpers act on the document directly
;; (no session); the org-buffer branch rides org-noter--with-valid-session and
;; is exercised in the live probe with a real session.
(describe "pdf-view-mode scroll/page helpers"
  (it "scroll-down advances the pdf"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'pdf-view-scroll-up-or-next-page)
                   (lambda (&rest _) (setq called t))))
          (org-noter-pdf-scroll-down)
          (expect called :to-be t)))))

  (it "scroll-up rewinds the pdf"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'pdf-view-scroll-down-or-previous-page)
                   (lambda (&rest _) (setq called t))))
          (org-noter-pdf-scroll-up)
          (expect called :to-be t)))))

  (it "next-page turns the page forward"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'pdf-view-next-page)
                   (lambda (&rest _) (setq called t))))
          (org-noter-pdf-next-page)
          (expect called :to-be t)))))

  (it "prev-page turns the page back"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'pdf-view-previous-page)
                   (lambda (&rest _) (setq called t))))
          (org-noter-pdf-prev-page)
          (expect called :to-be t)))))

  (it "top-of-the-page delegates to pdf-evil-goto-first-line"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'pdf-evil-goto-first-line)
                   (lambda () (setq called t))))
          (org-noter-top-of-the-page)
          (expect called :to-be t)))))

  (it "bottom-of-the-page delegates to pdf-evil-goto-last-line"
    (with-temp-buffer
      (setq major-mode 'pdf-view-mode)
      (let (called)
        (cl-letf (((symbol-function 'pdf-evil-goto-last-line)
                   (lambda () (setq called t))))
          (org-noter-bottom-of-the-page)
          (expect called :to-be t))))))

(describe "scroll/page helpers in the notes buffer"
  (it "scroll the document a line down and up, then come back"
    (expect (org-noter-tests--from-notes (org-noter-pdf-scroll-down))
            :to-equal '((switch doc) (next-line 1 doc) (switch notes)))
    (expect (org-noter-tests--from-notes (org-noter-pdf-scroll-up))
            :to-equal '((switch doc) (prev-line 1 doc) (switch notes))))

  (it "turn the document's page, then come back"
    (expect (org-noter-tests--from-notes (org-noter-pdf-next-page))
            :to-equal '((switch doc) (next-page doc) (switch notes)))
    (expect (org-noter-tests--from-notes (org-noter-pdf-prev-page))
            :to-equal '((switch doc) (prev-page doc) (switch notes))))

  (it "go to the top and bottom of the page, never the next page"
    (expect (org-noter-tests--from-notes (org-noter-top-of-the-page))
            :to-equal '((switch doc) (top nil doc) (switch notes)))
    (expect (org-noter-tests--from-notes (org-noter-bottom-of-the-page))
            :to-equal '((switch doc) (bottom nil doc) (switch notes))))

  (it "do nothing outside a session"
    (expect (org-noter-tests--from-notes
             (let ((org-noter--session nil)) (org-noter-pdf-next-page)))
            :to-be nil)))

(describe "org-noter-anchor-to-current-page"
  :var (calls)
  (before-each (setq calls nil))

  (defun org-noter-tests--anchor (mode)
    "Anchor in a buffer in MODE on page 5 of a session; return the calls."
    (with-temp-buffer
      (setq major-mode mode)
      (let ((org-noter--session 'session))
        (cl-letf (((symbol-function 'org-noter--doc-approx-location)
                   (lambda (&rest _) '(5 . 0.25)))
                  ((symbol-function 'org-set-property)
                   (lambda (&rest args) (push (cons 'set args) calls)))
                  ((symbol-function 'org-fold-hide-drawer-toggle)
                   (lambda (&rest args) (push (cons 'fold args) calls))))
          (org-noter-anchor-to-current-page))))
    (reverse calls))

  (it "writes the page into the heading and folds the drawer"
    (expect (org-noter-tests--anchor 'org-mode)
            :to-equal '((set "NOTER_PAGE" "5") (fold off :no-error))))

  (it "does nothing outside the notes"
    (expect (org-noter-tests--anchor 'pdf-view-mode) :to-be nil)))

(describe "org-noter-transient layout"
  (it "wires the documented suffixes; module-owned ones are defined"
    (let ((cmds (transient-layout-commands
                 (get 'org-noter-transient 'transient--layout))))
      ;; every named suffix appears (org-noter/-insert-note are the package's)
      (dolist (sym '(org-noter org-noter-insert-note org-noter-sync
                     org-noter-anchor-to-current-page
                     org-noter-pdf-scroll-down org-noter-pdf-scroll-up
                     org-noter-pdf-prev-page org-noter-pdf-next-page
                     org-noter-top-of-the-page org-noter-bottom-of-the-page))
        (expect (memq sym cmds) :to-be-truthy))
      ;; the module owns these, so they must resolve
      (dolist (sym '(org-noter-sync org-noter-anchor-to-current-page
                     org-noter-pdf-scroll-down org-noter-pdf-scroll-up
                     org-noter-pdf-prev-page org-noter-pdf-next-page
                     org-noter-top-of-the-page org-noter-bottom-of-the-page))
        (expect (fboundp sym) :to-be-truthy)))))

;;; org-noter-tests.el ends here
