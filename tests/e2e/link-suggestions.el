;;; tests/e2e/link-suggestions.el --- M-RET links a note name -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs.  The org hook
;; turns the mode on for a file under the note directories and Flymake runs
;; for real; only the note names are stubbed, the real ones live in vulpea.

(defvar vulpea-db-sync-directories)
(defvar link-suggestions--notes)
(defvar link-suggestions--trie)
(defvar link-suggestions--titles)
(defvar link-suggestions--run)

(defconst link-suggestions-e2e--notes
  '(("/notes/people.org" "lee-rosalyn" "Rosalyn" "Rosalyn Lee"))
  "Note names the scenario stubs in.")

(defun link-suggestions-e2e--case (label got want)
  "A harness result for LABEL comparing GOT with WANT."
  (list :label (concat "link suggestions: " label) :ok (equal got want)
        :got (format "%S" got) :want (format "%S" want)))

(defun link-suggestions-e2e--reset (text)
  "Make TEXT the buffer's contents and wait for its check to end."
  (erase-buffer)
  (insert text)
  (flymake-start)
  (let ((deadline (+ (float-time) 5)))
    ;; waits on timers: there is no sequence to map over
    (while (and link-suggestions--run (< (float-time) deadline))
      (accept-process-output nil 0.02))))

(defun link-suggestions-e2e--press (state text search keys)
  "In evil STATE, with TEXT shown and point after SEARCH, press KEYS.
Return the buffer contents after."
  (link-suggestions-e2e--reset text)
  (goto-char (point-min))
  (search-forward search)
  (if (eq state 'insert) (evil-insert-state) (evil-normal-state))
  (discard-input)
  (execute-kbd-macro keys)
  (evil-force-normal-state)
  (buffer-substring-no-properties (point-min) (point-max)))

(defun link-suggestions-e2e--marked ()
  "Return the text and face of each link suggestion in the buffer."
  (seq-keep (lambda (ov)
              (when-let* ((diag (overlay-get ov 'flymake-diagnostic))
                          ((eq (flymake-diagnostic-type diag) 'link-suggestion-mention)))
                (list (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))
                      (overlay-get ov 'face))))
            (overlays-in (point-min) (point-max))))

(defun link-suggestions-e2e--read ()
  "Stand in for the prompt `vulpea-find' opens, which needs the note database."
  (completing-read "Note: " '("Rosalyn" "Rosalyn Lee" "Other")))

(defun link-suggestions-e2e--prompt-text ()
  "Return what a real prompt opened with point where it is starts with.
The prompt goes through `link-suggestions-prefill-a', as `vulpea-find' does."
  (let* ((seen 'never-captured)
         (capture (lambda ()
                    (when (minibufferp)
                      (setq seen (minibuffer-contents-no-properties))
                      (abort-minibuffers))))
         (guard (run-with-timer 10 nil (lambda ()
                                         (when (active-minibuffer-window)
                                           (abort-recursive-edit))))))
    (advice-add 'link-suggestions-e2e--read :around #'link-suggestions-prefill-a)
    (add-hook 'post-command-hook capture)
    (unwind-protect
        (condition-case nil
            (let ((unread-command-events (listify-key-sequence (kbd "C-e"))))
              (link-suggestions-e2e--read)
              seen)
          (quit seen))
      (remove-hook 'post-command-hook capture)
      (advice-remove 'link-suggestions-e2e--read #'link-suggestions-prefill-a)
      (cancel-timer guard))))

(defun link-suggestions-e2e ()
  "M-RET on a note name links it in either evil state; elsewhere Org keeps it."
  (let* ((dir (file-name-as-directory (expand-file-name "notes" e2e-work-dir)))
         (file (expand-file-name "day.org" dir))
         (vulpea-db-sync-directories (list dir))
         (link "- met [[id:lee-rosalyn][Rosalyn]] today\n")
         (buf nil))
    (make-directory dir t)
    ;; load the autoloaded file first, or its defuns replace the stub below
    (with-temp-buffer (link-suggestions-in-notes-h))
    (let ((link-suggestions--notes nil)
          (link-suggestions--trie nil)
          (link-suggestions--titles nil))
      (cl-letf (((symbol-function 'link-suggestions--read-notes)
                 (lambda (&optional _file) link-suggestions-e2e--notes)))
        (unwind-protect
            (condition-case err
                (progn
                  (setq buf (find-file-noselect file))
                  (switch-to-buffer buf)
                  (delete-other-windows)
                  (link-suggestions-e2e--reset "- met Rosalyn today\n")
                  (list
                   (link-suggestions-e2e--case
                    "the org hook turns the mode and Flymake on under the note directories"
                    (list major-mode link-suggestions-mode (and flymake-mode t))
                    '(org-mode t t))
                   (link-suggestions-e2e--case
                    "a note name gets the suggestion face"
                    (link-suggestions-e2e--marked)
                    '(("Rosalyn" link-suggestion)))
                   (link-suggestions-e2e--case
                    "M-RET on a note name runs the link command in normal state"
                    (progn (goto-char (point-min)) (search-forward "Rosa")
                           (evil-normal-state) (key-binding (kbd "M-RET")))
                    'accept-link-suggestion)
                   (link-suggestions-e2e--case
                    "M-RET in normal state links the name"
                    (link-suggestions-e2e--press 'normal "- met Rosalyn today\n" "Rosa"
                                                 (kbd "M-RET"))
                    link)
                   (link-suggestions-e2e--case
                    "<M-return>, the GUI's M-RET, in normal state links the name"
                    (link-suggestions-e2e--press 'normal "- met Rosalyn today\n" "Rosa"
                                                 [M-return])
                    link)
                   (link-suggestions-e2e--case
                    "M-RET in insert state links the name"
                    (link-suggestions-e2e--press 'insert "- met Rosalyn today\n" "Rosa"
                                                 (kbd "M-RET"))
                    link)
                   (link-suggestions-e2e--case
                    "<M-return> in insert state links the name"
                    (link-suggestions-e2e--press 'insert "- met Rosalyn today\n" "Rosa"
                                                 [M-return])
                    link)
                   (link-suggestions-e2e--case
                    "M-RET right after a name stays Org's: a new item"
                    (link-suggestions-e2e--press 'insert "- met Rosalyn\n" "Rosalyn"
                                                 (kbd "M-RET"))
                    "- met Rosalyn\n- \n")
                   (link-suggestions-e2e--case
                    "SPC o r r runs vulpea-find, which starts from a suggestion"
                    (progn (evil-normal-state)
                           (list (key-binding (kbd "SPC o r r"))
                                 (and (advice-member-p #'link-suggestions-prefill-a
                                                       'vulpea-find)
                                      t)))
                    '(vulpea-find t))
                   (link-suggestions-e2e--case
                    "a prompt opened on a suggestion starts with its text"
                    (progn (link-suggestions-e2e--reset "- met Rosalyn today\n")
                           (goto-char (point-min))
                           (search-forward "Rosa")
                           (link-suggestions-e2e--prompt-text))
                    "Rosalyn")
                   (link-suggestions-e2e--case
                    "a prompt opened off a suggestion starts empty"
                    (progn (goto-char (point-min))
                           (search-forward "me")
                           (link-suggestions-e2e--prompt-text))
                    "")))
              (error (list (link-suggestions-e2e--case "flow signalled" err nil))))
          (when (buffer-live-p buf)
            (with-current-buffer buf
              (evil-force-normal-state)
              (set-buffer-modified-p nil))
            (kill-buffer buf))
          (discard-input))))))

(add-to-list 'e2e-scenarios #'link-suggestions-e2e)
