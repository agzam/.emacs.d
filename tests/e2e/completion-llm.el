;;; tests/e2e/completion-llm.el --- hintsight-llm-mode in the booted config -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; A .txt file gets the mode from text-mode-hook; a stub stands in for the
;; model, so a space typed in insert state shows one word and TAB takes it.

(require 'cl-lib)

(defvar hintsight-llm-backend)
(defvar hintsight-llm-log-file)

(defun completion-llm-e2e--after-string ()
  "The text the preview shows after point, or nil."
  (when-let* (((bound-and-true-p completion-preview-active-mode))
              (overlay (bound-and-true-p completion-preview--overlay)))
    (substring-no-properties (overlay-get overlay 'after-string))))

(defun completion-llm-e2e ()
  "A space in a text buffer shows the model's next word, and TAB takes it."
  (let* ((buf (find-file-noselect (expand-file-name "llm.txt" e2e-work-dir)))
         (log (expand-file-name "hintsight-llm.log" e2e-work-dir))
         (asked '())
         (results '()))
    (cl-labels
        ((record (label ok got)
           (push (list :label (format "llm suggestions: %s" label) :ok ok
                       :got (format "%S" got))
                 results)))
      (unwind-protect
          (condition-case err
              (let ((hintsight-llm-backend (lambda (prefix _suffix callback)
                                             (push prefix asked)
                                             (funcall callback " jumps over")
                                             #'ignore))
                    (hintsight-llm-log-file log)
                    (shown nil))
                (switch-to-buffer buf)
                (delete-other-windows)
                (erase-buffer)
                (insert "The quick brown")
                (evil-force-normal-state)
                (discard-input)
                (record "text-mode-hook turns the mode on in a .txt buffer"
                        (and (bound-and-true-p hintsight-llm-mode)
                             (eq (car completion-at-point-functions) 'hintsight-llm--capf))
                        (list :mode (bound-and-true-p hintsight-llm-mode)
                              :capfs completion-at-point-functions))
                ;; KEYS in one macro: the next macro's first command hides the preview.
                (let ((note (lambda ()
                              (when (and (eq this-command 'self-insert-command) (not shown))
                                (setq shown (completion-llm-e2e--after-string))))))
                  (add-hook 'post-command-hook note 95 t)
                  (unwind-protect
                      (execute-kbd-macro (kbd "A SPC <tab>"))
                    (with-current-buffer buf
                      (remove-hook 'post-command-hook note t))))
                (record "a space typed in insert state asks with the text before it"
                        (equal (car (last asked)) "The quick brown")
                        (reverse asked))
                (record "the preview shows the first word of the answer after the space"
                        (equal shown "jumps")
                        shown)
                (record "TAB takes the shown word and nothing after it"
                        (equal (buffer-string) "The quick brown jumps")
                        (buffer-string))
                (let ((line (and (file-exists-p log)
                                 (with-temp-buffer
                                   (insert-file-contents log)
                                   (read (current-buffer))))))
                  (record "the log holds the suggestion and what TAB took from it"
                          (and (eq (plist-get line :source) 'hintsight-llm)
                               (equal (plist-get line :text) "jumps")
                               (equal (plist-get line :taken) "jumps")
                               (equal (plist-get line :commands)
                                      '(completion-preview-insert)))
                          line)))
            (error (record "flow signalled" nil err)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (fboundp 'evil-force-normal-state)
              (evil-force-normal-state))
            (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p log) (delete-file log))
        (discard-input)))
    (nreverse results)))

(add-to-list 'e2e-scenarios #'completion-llm-e2e)

(defun completion-llm-org-heading-e2e ()
  "M-l in Org takes a shown preview, and demotes a new heading, which shows none."
  (let* ((buf (find-file-noselect (expand-file-name "heading.org" e2e-work-dir)))
         (before "* 2026-12-09 Wednesday\nnotes\n")
         (asked '())
         (results '()))
    (cl-labels
        ((record (label ok got)
           (push (list :label (format "completion in org: %s" label) :ok ok
                       :got (format "%S" got))
                 results))
         (type (keys)
           ;; (COMMAND . PREVIEW) after each command of KEYS, in order.
           (let* ((steps '())
                  (note (lambda ()
                          (push (cons this-command (completion-llm-e2e--after-string))
                                steps))))
             (erase-buffer)
             (insert before)
             (evil-force-normal-state)
             (discard-input)
             (setq asked '())
             (add-hook 'post-command-hook note 95 t)
             (unwind-protect
                 (execute-kbd-macro (kbd keys))
               (with-current-buffer buf
                 (remove-hook 'post-command-hook note t)))
             (reverse steps)))
         (shown (steps) (seq-keep #'cdr steps))
         (shown-before-last (steps) (cdr (nth (- (length steps) 2) steps))))
      (unwind-protect
          (condition-case err
              (let ((hintsight-llm-backend (lambda (prefix _suffix callback)
                                             (push prefix asked)
                                             (funcall callback " 2026-12-11 Friday")
                                             #'ignore))
                    (hintsight-llm-log-file nil))
                (switch-to-buffer buf)
                (delete-other-windows)
                (let ((steps (type "A * SPC M-l")))
                  (record "the model is asked after a new heading's stars and a space"
                          (and (= 1 (length asked))
                               (string-suffix-p "notes\n*" (car asked)))
                          asked)
                  (record "its guess does not show after the stars"
                          (null (shown steps))
                          steps)
                  (record "M-l demotes the new heading"
                          (equal (buffer-string) (concat before "** "))
                          (buffer-string)))
                (let ((steps (type "A * SPC 2 <tab>")))
                  (record "the guess shows once the title's first character is typed"
                          (equal (car (shown steps)) "026")
                          steps)
                  (record "TAB takes the guess"
                          (equal (buffer-string) (concat before "* 2026"))
                          (buffer-string)))
                (let ((steps (type "A * SPC 2 M-l")))
                  (record "M-l takes the guess in a heading's title"
                          (equal (buffer-string) (concat before "* 2026"))
                          (list :buffer (buffer-string) :steps steps)))
                (let* ((steps (type "A n o t M-l"))
                       (preview (shown-before-last steps)))
                  (record "M-l takes a word's preview in a paragraph"
                          (and preview
                               (equal (buffer-string) (concat before "not" preview)))
                          (list :buffer (buffer-string) :steps steps))))
            (error (record "flow signalled" nil err)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (fboundp 'evil-force-normal-state)
              (evil-force-normal-state))
            (set-buffer-modified-p nil))
          (kill-buffer buf))
        (discard-input)))
    (nreverse results)))

(add-to-list 'e2e-scenarios #'completion-llm-org-heading-e2e)
