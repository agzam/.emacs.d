;;; tests/e2e/eca-chat-embark.el --- embark-act in an eca chat -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs.  A cut
;; tool-call label leaves brackets that never close; only a real chat buffer
;; with citar-embark loaded shows embark-act still acting past them, and only
;; a real markdown file shows its citations still resolving.

(defvar eca-chat-embark-e2e-text
  "$ bb -e '(let [n (atom 0) out (proxy ... 0s\n\nzanzibar [@doe2020]\n"
  "A chat holding a cut tool-call label, then a word and a citation.")

(defun eca-chat-embark-e2e--result (label got want)
  "A harness result plist for LABEL comparing GOT with WANT."
  (list :label (format "eca chat embark: %s" label)
        :ok (equal got want) :got (format "%S" got) :want (format "%S" want)))

(defun eca-chat-embark-e2e--citar-types (search)
  "The citar target types embark finds after SEARCH."
  (goto-char (point-min))
  (search-forward search)
  (seq-filter (lambda (type) (memq type '(citar-key citar-citation)))
              (mapcar (lambda (target) (plist-get target :type)) (embark--targets))))

(defun eca-chat-embark-e2e--copy (search)
  "Press w under `embark-act' after SEARCH; return the error and the copied text.
The clipboard stays out of it: only the let-bound `kill-ring' sees the copy."
  (goto-char (point-min))
  (search-forward search)
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil))
    (list :error (condition-case e
                     (let ((unread-command-events (listify-key-sequence (kbd "w"))))
                       (embark-act)
                       nil)
                   (error e))
          :copied (and kill-ring (substring-no-properties (car kill-ring))))))

(defun eca-chat-embark-e2e--chat ()
  "Results from a real chat buffer holding `eca-chat-embark-e2e-text'."
  (let ((chat (generate-new-buffer "eca-chat - e2e embark")))
    (unwind-protect
        (progn
          (switch-to-buffer chat)
          (delete-other-windows)
          ;; a chat that holds text skips the welcome screen, which needs a session
          (insert eca-chat-embark-e2e-text)
          (eca-chat-mode)
          ;; the mode finishes its setup, mode hook included, from a timer
          (accept-process-output nil 0.2)
          (font-lock-ensure)
          (list (eca-chat-embark-e2e--result
                 "w past an unclosed bracket copies the word"
                 (eca-chat-embark-e2e--copy "zanzi")
                 '(:error nil :copied "zanzibar"))
                (eca-chat-embark-e2e--result
                 "a citation in a chat is no citar target"
                 (eca-chat-embark-e2e--citar-types "doe")
                 nil)))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer chat)))))

(defun eca-chat-embark-e2e--markdown-file ()
  "Result for the same text in a real markdown file, which citar still serves."
  (let ((buf (find-file-noselect (expand-file-name "case.md" e2e-work-dir))))
    (unwind-protect
        (with-current-buffer buf
          (switch-to-buffer buf)
          (delete-other-windows)
          (erase-buffer)
          (insert eca-chat-embark-e2e-text)
          (font-lock-ensure)
          (eca-chat-embark-e2e--result
           "a citation in a markdown file is a citar target"
           (list major-mode (eca-chat-embark-e2e--citar-types "doe"))
           '(markdown-mode (citar-key citar-citation))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf))))

(defun eca-chat-embark-e2e ()
  "Check embark-act in an eca chat whose text leaves a bracket open."
  (require 'embark)
  (require 'which-key)
  (require 'eca)
  (require 'eca-chat)
  ;; citar loads lazily; requiring it runs its :config and, embark being
  ;; loaded already, the :after-gated citar-embark block
  (require 'citar)
  (cons (eca-chat-embark-e2e--result "citar-embark is on once citar loads"
                                     (bound-and-true-p citar-embark-mode) t)
        (append (eca-chat-embark-e2e--chat)
                (list (eca-chat-embark-e2e--markdown-file)))))

(add-to-list 'e2e-scenarios #'eca-chat-embark-e2e)
