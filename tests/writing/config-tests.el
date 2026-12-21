;;; tests/writing/config-tests.el --- modules/writing/config.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

(load-module-file "modules/writing/autoload/input-method.el")

;; set by the dictionary advice; special here so a `let' contains it
(defvar ispell-alternate-dictionary)

(defun writing-config-tests--forms ()
  "Read every top-level form of the writing module's config, in file order."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/writing/config.el" test-config-root))
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun writing-config-tests--find (pred)
  "Return the first top-level config form PRED accepts."
  (cl-find-if pred (writing-config-tests--forms)))

(describe "jinx dictionaries"
  ;; macOS AppleSpell, the fallback for ru_RU and es_MX, passes most typos
  (it "take Russian and Spanish from aspell on macOS, by hunspell's tags elsewhere"
    (let* ((block (writing-config-tests--find
                   (lambda (f) (and (eq (car-safe f) 'use-package) (eq (cadr f) 'jinx)))))
           (form (cl-find-if (lambda (f) (and (eq (car-safe f) 'setopt)
                                              (eq (cadr f) 'jinx-languages)))
                             (use-package-body-forms (cddr block) :config)))
           (languages (lambda (system)
                        (cl-letf (((symbol-function 'featurep)
                                   (lambda (feature &optional sub)
                                     (and (eq feature :system) (eq sub system)))))
                          (eval (nth 2 form) t)))))
      (expect (funcall languages 'macos) :to-equal "en_US ru es")
      (expect (funcall languages 'linux) :to-equal "en_US ru_RU es_MX")))
  (it "reads the word counts for jinx-autocorrect-last once Emacs idles"
    (let ((block (writing-config-tests--find
                  (lambda (f) (and (eq (car-safe f) 'use-package) (eq (cadr f) 'jinx))))))
      (expect (use-package-body-forms (cddr block) :config)
              :to-contain '(run-with-idle-timer 5 nil #'word-counts-read-all))))
  (it "order jinx's dialog as ,, cycles"
    (let ((block (writing-config-tests--find
                  (lambda (f) (and (eq (car-safe f) 'use-package) (eq (cadr f) 'jinx))))))
      (expect (use-package-body-forms (cddr block) :config)
              :to-contain '(advice-add 'jinx--correct-suggestions :around
                                       #'jinx-rank-suggestions-a)))))

(describe "spacehammer"
  (it "autoloads every function Hammerspoon calls, for a session that has not loaded it"
    (let ((block (writing-config-tests--find
                  (lambda (f) (and (eq (car-safe f) 'use-package) (eq (cadr f) 'spacehammer))))))
      (expect (car (use-package-body-forms (cddr block) :commands))
              :to-have-same-items-as
              '(spacehammer-edit-with-emacs spacehammer-activate-capture-frame)))))

(describe "spelling dictionary advice"
  (it "follows the input method `cycle-input-method' switches to"
    (let* ((block (writing-config-tests--find
                   (lambda (f) (and (eq (car-safe f) 'after!)
                                    (eq (cadr f) 'ispell)))))
           (advice (cl-find-if (lambda (f) (and (eq (car-safe f) 'defadvice!)
                                                (eq (cadr f) 'change-dict-after-toggle-input)))
                               block))
           (input-method-recent nil)
           (cycle-input-method--walk nil)
           (ispell-alternate-dictionary nil)
           dicts)
      (eval advice t)
      (unwind-protect
          (cl-letf (((symbol-function 'ispell-change-dictionary)
                     (lambda (dict &rest _) (push dict dicts))))
            (with-temp-buffer
              (let ((last-command nil))
                (cycle-input-method))
              (expect current-input-method :to-equal "russian-computer")
              (expect dicts :to-equal '("ru_RU"))))
        (dolist (fn '(toggle-input-method set-input-method cycle-input-method))
          (advice-remove fn #'change-dict-after-toggle-input))))))
