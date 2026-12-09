;;; tests/elisp/lookup-tests.el --- elisp/autoload/lookup.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/elisp/autoload/lookup.el")

(describe "elisp-lookup-documentation"
  (it "opens a named symbol in helpful"
    (let ((looked nil))
      (cl-letf (((symbol-function 'helpful-symbol) (lambda (s) (setq looked s)))
                ((symbol-function 'cl-find-class) (lambda (_) nil)))
        (elisp-lookup-documentation "car")
        (expect looked :to-be 'car))))

  (it "opens a class in describe-symbol and pops its help buffer"
    (let (helped described popped)
      (cl-letf (((symbol-function 'helpful-symbol) (lambda (s) (setq helped s)))
                ((symbol-function 'cl-find-class) (lambda (_) 'a-class))
                ((symbol-function 'describe-symbol) (lambda (s) (setq described s)))
                ((symbol-function 'help-buffer) (lambda () 'help-sentinel))
                ((symbol-function 'pop-to-buffer) (lambda (b) (setq popped b))))
        (elisp-lookup-documentation "my-class")
        (expect (list helped described popped)
                :to-equal '(nil my-class help-sentinel)))))

  (it "uses describe-symbol when helpful is missing"
    (let (described)
      (cl-letf (((symbol-function 'helpful-symbol) nil)
                ((symbol-function 'cl-find-class) (lambda (_) nil))
                ((symbol-function 'describe-symbol) (lambda (s) (setq described s)))
                ((symbol-function 'help-buffer) (lambda () 'help-sentinel))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (elisp-lookup-documentation "car")
        (expect described :to-be 'car))))

  (it "falls back to an interactive describe-symbol without helpful"
    (let (called)
      (cl-letf (((symbol-function 'helpful-at-point) nil)
                ((symbol-function 'describe-symbol)
                 (lambda () (interactive) (setq called 'describe) t)))
        (elisp-lookup-documentation nil)
        (expect called :to-be 'describe))))

  (it "falls back to helpful-at-point when nothing is named"
    (let ((called nil))
      (cl-letf (((symbol-function 'helpful-at-point)
                 (lambda () (interactive) (setq called t) t)))
        (elisp-lookup-documentation nil)
        (expect called :to-be-truthy)))))
