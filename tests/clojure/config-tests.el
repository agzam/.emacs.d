;;; tests/clojure/config-tests.el --- modules/clojure/config.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

(defun clojure-config-tests--forms ()
  "Read every top-level form out of the clojure module's config, in file order."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/clojure/config.el" test-config-root))
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun clojure-config-tests--keys (map)
  "The (KEY . DEFINITION) pairs bound after `:map MAP' anywhere in the config.
A group may switch maps midway, so every `:map' counts, not only its first."
  (let (pairs)
    (letrec ((walk (lambda (form)
                     (when (proper-list-p form)
                       (cl-loop for tail on form
                                when (and (eq (car tail) :map)
                                          (memq map (ensure-list (cadr tail))))
                                do (setq pairs (append pairs (map-form-key-pairs (cddr tail)))))
                       (mapc walk form)))))
      (funcall walk (clojure-config-tests--forms))
      pairs)))

(describe "clojure keys"
  ;; cider 2.0 renamed the REPL history buffer's commands and map
  (it "drive the REPL history buffer with cider-history commands"
    (let ((keys (clojure-config-tests--keys 'cider-history-mode-map)))
      (expect (cdr (assoc "q" keys)) :to-equal '(function cider-history-quit))
      (expect (cdr (assoc "s" keys)) :to-equal '(function cider-history-search-forward))
      (expect (cdr (assoc "U" keys)) :to-equal '(function cider-history-undo-other-window))))

  ;; clj-refactor traded its hydras for one transient menu
  (it "open clj-refactor's menu on R"
    (expect (cdr (assoc "R" (clojure-config-tests--keys 'clojure-mode-map)))
            :to-equal '(function clj-refactor-menu))))

;;; config-tests.el ends here
