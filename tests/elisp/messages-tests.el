;;; tests/elisp/messages-tests.el --- elisp/autoload/messages.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/elisp/autoload/messages.el")

(describe "erase-messages-buffer"
  (it "empties *Messages* despite read-only"
    (with-current-buffer (messages-buffer)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert "leftover line\n")))
    (erase-messages-buffer)
    (expect (with-current-buffer (messages-buffer) (buffer-string))
            :to-equal "")))

(describe "switch-to-messages-buffer-other-window"
  (it "remembers the buffer and selects an existing *Messages* window"
    (let ((last-known-elisp-buffer nil)
          selected split)
      (with-temp-buffer
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (buf &rest _)
                     (when (eq buf (messages-buffer)) 'messages-window)))
                  ((symbol-function 'select-window) (lambda (w &rest _) (setq selected w)))
                  ((symbol-function 'window-vsplit-and-follow) (lambda () (setq split t))))
          (switch-to-messages-buffer-other-window)
          (expect last-known-elisp-buffer :to-be (current-buffer))
          (expect selected :to-be 'messages-window)
          (expect split :to-be nil)))))

  (it "splits and shows *Messages* when no window has it"
    (let ((last-known-elisp-buffer nil)
          calls)
      (with-temp-buffer
        (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) nil))
                  ((symbol-function 'window-vsplit-and-follow)
                   (lambda () (push 'split calls)))
                  ((symbol-function 'switch-to-messages-buffer)
                   (lambda () (push 'show calls))))
          (switch-to-messages-buffer-other-window)
          (expect last-known-elisp-buffer :to-be (current-buffer))
          (expect (nreverse calls) :to-equal '(split show)))))))

(describe "switch-to-last-elisp-buffer"
  (it "selects the window of the remembered buffer"
    (let ((last-known-elisp-buffer (generate-new-buffer " *remembered*"))
          selected)
      (unwind-protect
          (cl-letf (((symbol-function 'get-buffer-window)
                     (lambda (buf &rest _)
                       (when (eq buf last-known-elisp-buffer) 'its-window)))
                    ((symbol-function 'select-window) (lambda (w &rest _) (setq selected w))))
            (switch-to-last-elisp-buffer)
            (expect selected :to-be 'its-window))
        (kill-buffer last-known-elisp-buffer))))

  (it "is a no-op when the remembered buffer has no window"
    (let ((last-known-elisp-buffer (generate-new-buffer " *orphan*")))
      (unwind-protect
          (expect (switch-to-last-elisp-buffer) :not :to-throw)
        (kill-buffer last-known-elisp-buffer))))

  (it "is a no-op when nothing was remembered"
    (let ((last-known-elisp-buffer nil))
      (expect (switch-to-last-elisp-buffer) :not :to-throw))))

(describe "hide-messages-window"
  (it "deletes the window showing *Messages*"
    (let (deleted)
      (cl-letf (((symbol-function 'get-buffer-window)
                 (lambda (buf &rest _)
                   (when (eq buf (messages-buffer)) 'messages-window)))
                ((symbol-function 'delete-window) (lambda (w) (setq deleted w))))
        (hide-messages-window)
        (expect deleted :to-be 'messages-window))))

  (it "is a no-op without a *Messages* window"
    (expect (hide-messages-window) :not :to-throw)))
