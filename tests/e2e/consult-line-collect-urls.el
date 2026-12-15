;;; tests/e2e/consult-line-collect-urls.el --- url picker previews in the buffer -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; The batch suite stubs consult.  What only shows up here: every move in
;; the read moving point in the window that shows the buffer, and C-SPC,
;; bound to `embark-preview' in vertico's map, never reaching eww.

(require 'cl-lib)

(defconst collect-urls-e2e-text
  "* Story\nsee https://one.example/a for details\n** reply\nplain reply\nand [[https://two.example/b][two]] here\n"
  "An org thread: a bare url, a reply without one, an org link.")

(defun collect-urls-e2e--result (label got want)
  "A harness result plist for LABEL comparing GOT with WANT."
  (list :label (format "url picker: %s" label)
        :ok (equal got want) :got (format "%S" got) :want (format "%S" want)))

(defun collect-urls-e2e--rest-of-line (window)
  "Text from WINDOW's point to the end of that line."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char (window-point window))
      (buffer-substring-no-properties (point) (pos-eol)))))

(defun collect-urls-e2e--in-fixture (fn)
  "Call FN with the window showing the fixture, point on the reply line.
A read that never exits is aborted by a timer, not left to eat the next
scenarios' keys."
  (let ((buf (find-file-noselect (expand-file-name "urls.org" e2e-work-dir)))
        (guard (run-with-timer 10 nil
                               (lambda ()
                                 (when (active-minibuffer-window)
                                   (abort-recursive-edit))))))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (delete-other-windows)
          (erase-buffer)
          (insert collect-urls-e2e-text)
          (font-lock-ensure)
          (evil-force-normal-state)
          (goto-char (point-min))
          (search-forward "plain reply")
          (beginning-of-line)
          ;; vertico turns on at the first command (doom-first-input); 0
          ;; leaves point where it is
          (execute-kbd-macro "0")
          (discard-input)
          (funcall fn (selected-window)))
      (cancel-timer guard)
      (when (buffer-live-p buf)
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (discard-input))))

(defun collect-urls-e2e--snapshot (keys)
  "What the read did once its last KEYS ran, the read still open.
Captured from `post-command-hook', after consult's preview hook, then
the read is aborted.  `eww-browse-url' only records the urls it gets."
  (collect-urls-e2e--in-fixture
   (lambda (window)
     (let* ((seen 'never-captured)
            (eww-urls nil)
            (capture (lambda ()
                       (when (and (minibufferp) (null unread-command-events))
                         (setq seen (list :bound this-original-command
                                          :command this-command
                                          :at (collect-urls-e2e--rest-of-line window)
                                          :eww eww-urls))
                         (abort-minibuffers)))))
       (add-hook 'post-command-hook capture)
       (unwind-protect
           (condition-case err
               (cl-letf (((symbol-function 'eww-browse-url)
                          (lambda (url &rest _) (push url eww-urls))))
                 (let ((unread-command-events (listify-key-sequence (kbd keys))))
                   (consult-line-collect-urls))
                 seen)
             (quit seen)
             (error (list 'signalled err)))
         (remove-hook 'post-command-hook capture))))))

(defun collect-urls-e2e--drive (keys)
  "Rest of the line at point once KEYS have ended the read."
  (collect-urls-e2e--in-fixture
   (lambda (window)
     (condition-case err
         (progn
           (let ((unread-command-events (listify-key-sequence (kbd keys))))
             (consult-line-collect-urls))
           (collect-urls-e2e--rest-of-line window))
       (quit (collect-urls-e2e--rest-of-line window))
       (error (list 'signalled err))))))

(defun collect-urls-e2e ()
  "Check `consult-line-collect-urls' against a real vertico read."
  (list
   (collect-urls-e2e--result
    "M-j moves point to the next url, in the buffer's own window"
    (collect-urls-e2e--snapshot "M-j")
    '(:bound vertico-next :command vertico-next
      :at "https://two.example/b][two]] here" :eww nil))
   (collect-urls-e2e--result
    "M-k moves it back up to the first url"
    (collect-urls-e2e--snapshot "M-j M-k")
    '(:bound vertico-previous :command vertico-previous
      :at "https://one.example/a for details" :eww nil))
   (collect-urls-e2e--result
    "C-SPC runs nothing, so no eww, and point stays on the url"
    (collect-urls-e2e--snapshot "M-j C-SPC")
    '(:bound embark-preview :command ignore
      :at "https://two.example/b][two]] here" :eww nil))
   (collect-urls-e2e--result
    "C-g puts point back where the read started"
    (collect-urls-e2e--drive "M-j C-g")
    "plain reply")
   (collect-urls-e2e--result
    "RET leaves point on the url"
    (collect-urls-e2e--drive "M-j RET")
    "https://two.example/b][two]] here")))

(add-to-list 'e2e-scenarios #'collect-urls-e2e)
