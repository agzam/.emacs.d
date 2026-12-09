;;; tests/dired/project-tests.el --- dired/autoload/project.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; treemacs isn't installed in the batch tier; the toggle requires it at
;; call time - stub the feature and the entry points it dispatches on.
;; Real treemacs window/workspace behavior is probe territory.
(provide 'treemacs)

(load-module-file "modules/dired/autoload/project.el")

(describe "treemacs-project-toggle"
  (it "deletes the local treemacs window when one is visible"
    (let (deleted)
      (cl-letf (((symbol-function 'treemacs-current-visibility)
                 (lambda () 'visible))
                ((symbol-function 'treemacs-get-local-window)
                 (lambda () 'window-sentinel))
                ((symbol-function 'delete-window)
                 (lambda (win) (setq deleted win))))
        (treemacs-project-toggle)
        (expect deleted :to-be 'window-sentinel))))

  (it "loads treemacs before calling into it"
    (let (required)
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest _) (push feature required) feature))
                ((symbol-function 'treemacs-current-visibility) (lambda () 'none))
                ((symbol-function 'treemacs-add-and-display-current-project-exclusively)
                 #'ignore))
        (treemacs-project-toggle))
      (expect required :to-equal '(treemacs))))

  (it "adds and displays the current project exclusively otherwise"
    (let (displayed)
      (cl-letf (((symbol-function 'treemacs-current-visibility)
                 (lambda () 'none))
                ((symbol-function 'treemacs-add-and-display-current-project-exclusively)
                 (lambda () (setq displayed t))))
        (treemacs-project-toggle)
        (expect displayed :to-be-truthy)))))

(describe "dired-jump-find-in-project"
  ;; subtree descent to the visited file needs real dired-subtree overlays -
  ;; probe territory; the root resolution branches are covered here.
  (it "opens dired at the project.el root"
    (let (opened)
      (with-temp-buffer
        (cl-letf (((symbol-function 'project-current)
                   (lambda (&rest _) 'project-sentinel))
                  ((symbol-function 'project-root)
                   (lambda (project)
                     (expect project :to-be 'project-sentinel)
                     "/fake/root/"))
                  ((symbol-function 'dired)
                   (lambda (dir) (setq opened dir)))
                  ((symbol-function 'recenter)
                   (lambda (&rest _))))
          (dired-jump-find-in-project)
          (expect opened :to-equal "/fake/root/")))))

  (it "falls back to default-directory outside projects"
    (let (opened)
      (with-temp-buffer
        (setq default-directory "/tmp/nowhere/")
        (cl-letf (((symbol-function 'project-current)
                   (lambda (&rest _) nil))
                  ((symbol-function 'dired)
                   (lambda (dir) (setq opened dir)))
                  ((symbol-function 'recenter)
                   (lambda (&rest _))))
          (dired-jump-find-in-project)
          (expect opened :to-equal "/tmp/nowhere/"))))))

(defvar dired-subtree-overlays)

(defun project-tests--descend (overlay-ends)
  "Descend to /r/a/b/c.el in a canned listing; return the stubs' record.
OVERLAY-ENDS are the ends of `dired-subtree-overlays', newest first."
  (let ((listing (generate-new-buffer " *project-listing*"))
        gone-to inserted-at recentered)
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name "/r/a/b/c.el")
          (with-current-buffer listing
            (insert "hdr\n  a\n  b\n  c.el\n"))
          (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
                    ((symbol-function 'dired) (lambda (_dir) (set-buffer listing)))
                    ((symbol-function 'dired-goto-file)
                     (lambda (file)
                       (setq gone-to file)
                       (goto-char (point-min))
                       (search-forward "  a")
                       (backward-char 1)))
                    ((symbol-function 'dired-subtree-insert)
                     (lambda () (push (point) inserted-at)))
                    ((symbol-function 'recenter) (lambda (&rest _) (setq recentered t))))
            (let ((default-directory "/r/")
                  (dired-subtree-overlays
                   (with-current-buffer listing
                     (mapcar (lambda (end) (make-overlay 1 end)) overlay-ends))))
              (dired-jump-find-in-project)
              (list :gone-to gone-to :inserted-at (nreverse inserted-at)
                    :recentered recentered))))
      (with-current-buffer listing (set-buffer-modified-p nil))
      (kill-buffer listing))))

(describe "dired-jump-find-in-project descent"
  ;; hdr\n is 1-4; "a" ends at 8, "b" at 12, "c.el" at 19
  (it "goes to the first path part, then expands a subtree after each part"
    (expect (project-tests--descend nil)
            :to-equal '(:gone-to "/r/a" :inserted-at (8 12 19) :recentered t)))

  (it "searches no further than the third newest subtree overlay"
    (expect (plist-get (project-tests--descend '(30 30 10)) :inserted-at)
            :to-equal '(8 10 10))))
