;;; tests/dired/config-tests.el --- modules/dired/config.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; dired-transit and evil are absent from the batch tier, so the config's
;; forms are read and walked as data.
(defvar dired-config-tests--forms
  (with-temp-buffer
    (insert-file-contents (expand-file-name "modules/dired/config.el" test-config-root))
    (goto-char (point-min))
    (let (forms form)
      (while (setq form (ignore-errors (read (current-buffer))))
        (push form forms))
      (nreverse forms)))
  "Every top-level form of the dired module config.")

(defun dired-config-tests--unquote (form)
  "FORM without the quote around it."
  (if (eq (car-safe form) 'quote) (cadr form) form))

(defun dired-config-tests--mentions-p (form symbol)
  "Non-nil when SYMBOL occurs anywhere in FORM."
  (cond ((eq form symbol) t)
        ((consp form) (or (dired-config-tests--mentions-p (car form) symbol)
                          (dired-config-tests--mentions-p (cdr form) symbol)))))

(describe "dired-transit in dired/config.el"
  :var (form)
  (before-each
    (setq form (seq-find (lambda (f)
                           (and (eq (car-safe f) 'use-package)
                                (eq (cadr f) 'dired-transit)))
                         dired-config-tests--forms)))

  (it "comes from its GitHub repo and loads with dired"
    (expect (plist-get (cddr form) :ensure)
            :to-equal '(dired-transit :host github :repo "agzam/dired-transit.el"))
    (expect (plist-get (cddr form) :after) :to-be 'dired))

  (it "builds from the local checkout that init.el names"
    (let ((packages (with-temp-buffer
                      (insert-file-contents (expand-file-name "init.el" test-config-root))
                      (goto-char (point-min))
                      (search-forward "(defvar local-dev-packages")
                      (goto-char (match-beginning 0))
                      (dired-config-tests--unquote (nth 2 (read (current-buffer)))))))
      (expect (alist-get 'dired-transit packages)
              :to-equal "~/GitHub/agzam/dired-transit.el")))

  (it "turns the mode on, so C and R go through the queue"
    (expect (member '(dired-transit-mode) (use-package-body-forms (cddr form) :config))
            :to-be-truthy))

  (it "gives the queue buffer keys that normal state leaves alone"
    (expect (map-form-key-pairs (car (map-form-groups form 'dired-transit-list-mode-map)))
            :to-equal '(("P" . #'dired-transit-pause)
                        ("x" . #'dired-transit-cancel)
                        ("r" . #'dired-transit-retry)
                        ("d" . #'dired-transit-remove)
                        ("c" . #'dired-transit-clear)
                        ("o" . #'dired-transit-show-log)
                        ("M-k" . #'dired-transit-move-up)
                        ("M-j" . #'dired-transit-move-down)
                        ("RET" . #'dired-transit-visit)
                        ("gr" . #'revert-buffer)
                        ("q" . #'quit-window))))

  (it "opens the queue from dired's localleader t"
    (let ((localleader (seq-some (lambda (body)
                                   (seq-some (lambda (sub)
                                               (and (eq (car-safe sub) :localleader) (cdr sub)))
                                             body))
                                 (map-form-groups dired-config-tests--forms 'dired-mode-map))))
      (expect (cdr (assoc "t" (map-form-key-pairs localleader)))
              :to-equal '#'dired-transit-list)))

  (it "leaves dired-do-rename unadvised: the queue handles big moves"
    (expect (seq-some (lambda (f) (dired-config-tests--mentions-p f 'dired-do-rename-wrapper-a))
                      dired-config-tests--forms)
            :to-be nil)
    (expect (file-exists-p (expand-file-name "modules/dired/autoload/rsync.el" test-config-root))
            :to-be nil)))

;;; config-tests.el ends here
