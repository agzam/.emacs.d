;;; tests/e2e/completion-llm.el --- hintsight-llm-mode in the booted config -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; A .txt file gets the mode from text-mode-hook; a stub stands in for the
;; model, so a space typed in insert state shows its answer and M-f takes a word.

(require 'cl-lib)

(defvar hintsight-llm-backend)
(defvar hintsight-llm-log-file)

(defun completion-llm-e2e--after-string ()
  "The text the preview shows after point, or nil."
  (when-let* (((bound-and-true-p completion-preview-active-mode))
              (overlay (bound-and-true-p completion-preview--overlay)))
    (substring-no-properties (overlay-get overlay 'after-string))))

(defun completion-llm-e2e ()
  "A space in a text buffer shows the model's guess, and M-f takes one word."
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
                      (execute-kbd-macro (kbd "A SPC M-f x"))
                    (with-current-buffer buf
                      (remove-hook 'post-command-hook note t))))
                (record "a space typed in insert state asks with the text before it"
                        (equal (car (last asked)) "The quick brown")
                        (reverse asked))
                (record "the preview shows the answer after the space"
                        (equal shown "jumps over")
                        shown)
                (record "M-f takes one word of the shown suggestion"
                        (string-prefix-p "The quick brown jumps" (buffer-string))
                        (buffer-string))
                (let ((line (and (file-exists-p log)
                                 (with-temp-buffer
                                   (insert-file-contents log)
                                   (read (current-buffer))))))
                  (record "the log holds the suggestion and what M-f took from it"
                          (and (eq (plist-get line :source) 'hintsight-llm)
                               (equal (plist-get line :text) "jumps over")
                               (equal (plist-get line :taken) "jumps")
                               (equal (plist-get line :commands)
                                      '(completion-preview-insert-word)))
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
