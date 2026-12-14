;;; tests/e2e/embark-help-names.el --- command names in embark's M-h list -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;; The rows come from the keymap of the target under point and reach the
;; screen through embark-act's own prompter: only a real act shows them.

(require 'cl-lib)

(defvar embark-help-names-e2e-cases
  '(("a bare url" "md" "see https://example.com now" "example"
     (("b b" . "process-external-url")
      ("b o" . "browse-url-externally")
      ("c m" . "link-plain->link-markdown")))
    ;; b b runs a cmd! lambda, which has no name of its own
    ("a markdown link" "md" "see [Fix it](https://github.com/agzam/foo/pull/4) now" "Fix"
     (("b b" . "default")
      ("c p" . "link-markdown->link-plain"))))
  "(LABEL EXT TEXT SEARCH ((KEYS . NAME) ...)) per target M-h lists.")

(defun embark-help-names-e2e--rows (thunk)
  "Call THUNK and return the rows vertico lists once its minibuffer is up."
  (let ((capture (lambda ()
                   (when (minibufferp)
                     (throw 'rows (mapcar (lambda (row)
                                            (string-clean-whitespace
                                             (substring-no-properties row)))
                                          vertico--candidates)))))
        ;; a read that never ends would eat the next scenarios' keys
        (guard (run-with-timer 10 nil (lambda ()
                                        (when (active-minibuffer-window)
                                          (abort-recursive-edit))))))
    (add-hook 'post-command-hook capture)
    (unwind-protect
        (condition-case err
            (catch 'rows (funcall thunk) nil)
          (quit (list 'aborted))
          (error (list 'signalled err)))
      (remove-hook 'post-command-hook capture)
      (cancel-timer guard))))

(defun embark-help-names-e2e--act-rows (ext text search)
  "Rows M-h lists for the target after SEARCH in TEXT, in a file of EXT."
  (let ((buf (find-file-noselect
              (expand-file-name (format "help-names.%s" ext) e2e-work-dir))))
    (unwind-protect
        (with-current-buffer buf
          (switch-to-buffer buf)
          (delete-other-windows)
          (erase-buffer)
          (insert text)
          (font-lock-ensure)
          (goto-char (point-min))
          (search-forward search)
          (embark-help-names-e2e--rows
           (lambda ()
             (let ((unread-command-events (listify-key-sequence (kbd "M-h"))))
               (embark-act)))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf))))

(defun embark-help-names-e2e--names (rows keys)
  "What ROWS show after each of KEYS, in KEYS order."
  (mapcar (lambda (key)
            (when-let* ((row (seq-find (lambda (row)
                                         (string-prefix-p (concat key " ") row))
                                       rows)))
              (string-remove-prefix (concat key " ") row)))
          keys))

(defun embark-help-names-e2e--result (label rows want)
  "A harness result for LABEL: the names ROWS show for the keys of WANT."
  (let ((got (embark-help-names-e2e--names rows (mapcar #'car want)))
        (names (mapcar #'cdr want)))
    (list :label label :ok (equal got names)
          :got (format "%S" got) :want (format "%S" names))))

(defun embark-help-names-e2e ()
  "Check what M-h lists, pick from it by command name, check `embark-bindings'."
  (require 'embark)
  (require 'which-key)
  (append
   (mapcar (pcase-lambda (`(,label ,ext ,text ,search ,want))
             (embark-help-names-e2e--result
              (format "M-h on %s lists command names" label)
              (embark-help-names-e2e--act-rows ext text search)
              want))
           embark-help-names-e2e-cases)
   (list
    (e2e-act-case
     (list :label "M-h picks an action by part of its command name"
           :ext "md"
           :text "see [Fix it](https://github.com/agzam/foo/pull/4) now"
           :search "Fix"
           :type 'markdown-link
           :keys "M-h markdown->link-pl RET"
           :want "see https://github.com/agzam/foo/pull/4 now"))
    (embark-help-names-e2e--result
     "embark-bindings keeps the which-key descriptions"
     (embark-help-names-e2e--rows
      (lambda () (embark-bindings-in-keymap embark-url-map)))
     '(("b b" . "default") ("c m" . "markdown link"))))))

(add-to-list 'e2e-scenarios #'embark-help-names-e2e)

;;; embark-help-names.el ends here
