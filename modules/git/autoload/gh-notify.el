;;; modules/git/autoload/gh-notify.el -*- lexical-binding: t; -*-

;;;###autoload
(defun gh-notify-mark-read-and-move-next (&optional arg)
  "Mark notification read and move to the next (or prev if ARG)."
  (interactive)
  (let* ((notification (gh-notify-current-notification))
         (gh-notify-redraw-on-visit nil)
         (_ (gh-notify-set-notification-status notification 'done)))
    (setf (cl-struct-slot-value
           'gh-notify-notification
           'unread notification) nil)
    (with-current-buffer (current-buffer)
      (read-only-mode -1)
      (kill-whole-line)
      (insert (funcall 'gh-notify-render-notification notification))
      (insert "\n")
      (read-only-mode +1)))
  (forward-line (if arg -2 0)))

;;;###autoload
(defun gh-notify-mark-read-and-move-prev ()
  "Mark notification read and move to the previous one."
  (interactive)
  (funcall-interactively #'gh-notify-mark-read-and-move-next :prev))

;;;###autoload
(defun gh-notify-code-review-forge-pr-at-point ()
  "Jump to PR review straight from the notifications list."
  (interactive)
  (unwind-protect
      (progn
        (add-hook 'magit-post-display-buffer-hook #'code-review-forge-pr-at-point)
        (forge-visit-topic
         (gh-notify-notification-forge-obj
          (gh-notify-current-notification))))
    (remove-hook 'magit-post-display-buffer-hook #'code-review-forge-pr-at-point)))

(defun gh-notify-html-url (url)
  "Turn GitHub API URL of a notification subject into its github.com page."
  (thread-last
    url
    (replace-regexp-in-string "\\`https://api\\.github\\.com/repos/"
                              "https://github.com/")
    (replace-regexp-in-string "/pulls/\\([0-9]+\\)\\'" "/pull/\\1")))

;;;###autoload
(defun gh-notify-forge-browse-topic-at-point ()
  "Browse topic straight from the notifications list."
  (interactive)
  (browse-url
   (gh-notify-html-url
    (gh-notify-notification-url (gh-notify-current-notification)))))
