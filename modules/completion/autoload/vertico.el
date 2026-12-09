;;; custom/completion/autoload/vertico.el -*- lexical-binding: t; -*-

(defvar vertico-posframe-global nil)

(defvar vertico-posframe-tall-mode nil
  "Track if vertico-posframe is in tall mode.")

(defun vertico-posframe-height-restore-h ()
  (setq vertico-posframe-height nil
        vertico-count 15
        vertico-posframe-tall-mode nil))

;;;###autoload
(defun vertico-posframe-briefly-tall ()
  (interactive)
  (if vertico-posframe-tall-mode
      (vertico-posframe-height-restore-h)
    (let* ((parent (or (frame-parent) (selected-frame)))
           (char-h (frame-char-height parent))
           (ls (default-value 'line-spacing))
           (effective-lh (+ char-h (cond ((floatp ls) (ceiling (* char-h ls)))
                                         ((integerp ls) ls)
                                         (t 0))))
           (max-height (+ (/ (frame-text-height parent) effective-lh) 2))
           (vertico-height (min 75 (- max-height 2)))
           (count (max 0 (- vertico-height 2))))
      (setq vertico-posframe-height vertico-height
            vertico-count count
            vertico-posframe-tall-mode t)
      (add-hook! 'minibuffer-exit-hook #'vertico-posframe-height-restore-h))))

;;;###autoload
(defun vertico-jump-to-home-dir-on~  ()
  "In file completion, jump to the home dir; otherwise self-insert ~.
Outside file category ~ must reach `orderless-flex' as an affix dispatcher."
  (interactive)
  (if (eq 'file (vertico--metadata-get 'category))
      (progn
        (vertico-directory-up 1000)
        (unless (string-match-p "^~.*" (minibuffer-contents))
          (beginning-of-line)
          (insert "~")
          (end-of-line)))
    (insert "~")))

;;;###autoload
(defun vertico-jump-root  ()
  "Puts you in root dir initial location in find-file"
  (interactive)
  (when (eq 'file (vertico--metadata-get 'category))
    (vertico-directory-up 1000)
    (vertico-directory-up 1000)))

;;;###autoload
(defun vertico-jump-sudo  ()
  "Puts you in /sudo::/ initial location in find-file"
  (interactive)
  (when (eq 'file (vertico--metadata-get 'category))
    (vertico-directory-up 1000)
    (vertico-directory-up 1000)
    (insert "sudo::/")
    (end-of-line)))

;;;###autoload
(defun vertico-orderless-dispatch (pattern _index _total)
  "Like `orderless-affix-dispatch', but allows affixes to be escaped."
  (let ((len (length pattern))
        (alist orderless-affix-dispatch-alist))
    (when (> len 0)
      (cond
       ;; Ignore single dispatcher character
       ((and (= len 1) (alist-get (aref pattern 0) alist)) #'ignore)
       ;; Prefix
       ((when-let* ((style (alist-get (aref pattern 0) alist))
                   ((not (char-equal (aref pattern (max (1- len) 1)) ?\\))))
          (cons style (substring pattern 1))))
       ;; Suffix
       ((when-let* ((style (alist-get (aref pattern (1- len)) alist))
                   ((not (char-equal (aref pattern (max 0 (- len 2))) ?\\))))
          (cons style (substring pattern 0 -1))))))))

;;;###autoload
(defun vertico-orderless-disambiguation-dispatch (pattern _index _total)
  "Ensure $ works with Consult commands, which add disambiguation suffixes."
  (let ((len (length pattern)))
    (when (and (> len 0)
               (char-equal (aref pattern (1- len)) ?$))
      `(orderless-regexp . ,(concat (substring pattern 0 -1) "[\x200000-\x300000]*$")))))

;;;###autoload
(defun vertico-completion-in-region (start end table pred)
  "Complete the text from START to END from TABLE with PRED.
Under `vertico-mode' go through `consult-completion-in-region', where the
annotation of a capf that only names its source becomes the group title."
  (cond
   ((not (bound-and-true-p vertico-mode))
    (completion--in-region start end table pred))
   ((not (memq (plist-get completion-extra-properties :category)
               '(cape-dabbrev cape-dict cape-keyword hintsight-words)))
    (consult-completion-in-region start end table pred))
   (t
    (let* ((label (plist-get completion-extra-properties :annotation-function))
           (title (lambda (cand transform)
                    (if transform cand (string-trim (funcall label cand)))))
           (completion-extra-properties
            (append '(:annotation-function nil) completion-extra-properties)))
      (consult-completion-in-region
       start end
       (lambda (string predicate action)
         (if (eq action 'metadata)
             `(metadata (group-function . ,title))
           (complete-with-action action table string predicate)))
       pred)))))


;;;###autoload
(defun vertico-embark-export-write ()
  "Export the current vertico results to a writable buffer if possible.

Supports exporting consult-grep to wgrep, file to wdeired, and consult-location to occur-edit"
  (interactive)
  (require 'embark)
  (require 'wgrep)
  (let* ((edit-command
          (pcase-let ((`(,type . ,candidates)
                       (run-hook-with-args-until-success 'embark-candidate-collectors)))
            (pcase type
              ('consult-grep #'wgrep-change-to-wgrep-mode)
              ('file #'wdired-change-to-wdired-mode)
              ('consult-location #'occur-edit-mode)
              (x (user-error "embark category %S doesn't support writable export" x)))))
         (embark-after-export-hook `(,@embark-after-export-hook ,edit-command)))
    (embark-export)))

;;;###autoload
(defun vertico-repeat-or-unsuspend ()
  "Resume a suspended Vertico session if one exists, otherwise repeat the last one."
  (interactive)
  (if-let* ((win (active-minibuffer-window))
            (buf (window-buffer win))
            ((buffer-local-value 'vertico-suspend--ov buf)))
      (vertico-suspend)
    (vertico-repeat)))

;;;###autoload
(defun vertico-detour ()
  "Toggle focus between an active vertico session and its calling window.

From inside the minibuffer, jump to the window the session was started
from for a quick exploration, keeping the session alive.  From outside,
jump back into the pending session.  A posframe-displayed session is
switched to the plain minibuffer display first, because a posframe hides
itself whenever focus leaves the minibuffer; the multiform toggle stack
restores the posframe display once the session ends."
  (interactive)
  (if-let* ((win (active-minibuffer-window))
            ((buffer-local-value 'vertico--input (window-buffer win))))
      (if (minibufferp)
          (progn
            (when (and (bound-and-true-p vertico-posframe-mode)
                       (posframe-workable-p))
              (when vertico-posframe-tall-mode
                (vertico-posframe-height-restore-h))
              (vertico-multiform-posframe)
              ;; Redraw while the minibuffer is still selected: its local
              ;; post-command-hook won't run after the window switch, and
              ;; without it the minibuffer window stays one line tall.
              (vertico--exhibit))
            (select-window (or (minibuffer-selected-window) (get-mru-window))))
        (select-window win))
    (user-error "No active vertico session")))
