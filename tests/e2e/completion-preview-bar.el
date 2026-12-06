;;; tests/e2e/completion-preview-bar.el --- hintsight's bar in the booted config -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; Where the bar lands is hintsight.el's own concern, tested there under
;; tmux.  These flows check the config's wiring: hintsight-mode on, its bar
;; drawn while evil's insert state types, M-3 reaching hintsight-insert, and
;; DEL taking an insertion back or updating the preview.

(require 'cl-lib)

(defvar hintsight--overlay)
(defvar hintsight--timer)

(defconst completion-preview-bar-e2e-words
  '("barrel" "baroque" "barnacle" "barometer" "barracuda" "barricade" "bartender")
  "What the fixture completes \"bar\" to, in the order the bar lists them.")

(defconst completion-preview-bar-e2e-page
  "¹barrel  ²baroque  ³barnacle  ⁴barometer  ⁵barracuda →"
  "The first bar page for `completion-preview-bar-e2e-words'.")

(defun completion-preview-bar-e2e--capf ()
  "Complete the symbol at point from `completion-preview-bar-e2e-words', unsorted."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (list (car bounds) (cdr bounds)
          (lambda (string pred action)
            (if (eq action 'metadata)
                '(metadata (cycle-sort-function . identity))
              (complete-with-action action completion-preview-bar-e2e-words
                                    string pred))))))

(defun completion-preview-bar-e2e--bar ()
  "The bar's text from its first candidate on, or nil when no bar shows."
  (when-let* ((bar (bound-and-true-p hintsight--overlay))
              ((overlay-buffer bar))
              (string (overlay-get bar 'before-string))
              (first (string-match "[←¹]" string)))
    (substring-no-properties string first)))

(defun completion-preview-bar-e2e ()
  "Typing in insert state draws hintsight's bar, and M-3 inserts from it."
  ;; extension-less fixture: fundamental-mode, clear of jinx and of every
  ;; mode-specific capf
  (let* ((file (expand-file-name "candidate-bar" e2e-work-dir))
         (buf (find-file-noselect file))
         (results '()))
    (cl-labels
        ((record (label ok got)
           (push (list :label (format "candidate bar: %s" label) :ok ok
                       :got (format "%S" got))
                 results)))
      (unwind-protect
          (condition-case err
              (let ((shown nil))
                (switch-to-buffer buf)
                (delete-other-windows)
                (erase-buffer)
                (insert "word \nsome text on the row below the word\nlast\n")
                (setq-local completion-at-point-functions
                            (list #'completion-preview-bar-e2e--capf)
                            truncate-lines t)
                (evil-force-normal-state)
                (goto-char (point-min))
                (search-forward "word ")
                (set-window-start (selected-window) (point-min))
                (discard-input)
                ;; KEYS in one macro: the next macro's first command hides the
                ;; preview.  An idle timer draws the bar, and a macro never idles.
                (let ((note (lambda ()
                              (when-let* ((timer (bound-and-true-p hintsight--timer)))
                                (timer-event-handler timer))
                              (when (eq this-command 'self-insert-command)
                                (setq shown (completion-preview-bar-e2e--bar))))))
                  (add-hook 'post-command-hook note 90 t)
                  (unwind-protect
                      (execute-kbd-macro (kbd "A b a r M-3"))
                    (with-current-buffer buf
                      (remove-hook 'post-command-hook note t))))
                (let ((line (buffer-substring-no-properties
                             (point-min) (progn (goto-char (point-min))
                                                (line-end-position)))))
                  (record "hintsight-mode draws the bar while insert state types a word"
                          (and (bound-and-true-p hintsight-mode)
                               (equal shown completion-preview-bar-e2e-page))
                          (list :mode (bound-and-true-p hintsight-mode) :shown shown))
                  (record "M-3 inserts the third candidate and the bar goes"
                          (and (equal line "word barnacle")
                               (null (completion-preview-bar-e2e--bar)))
                          (list :line line :bar (completion-preview-bar-e2e--bar)))))
            (error (record "flow signalled" nil err)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (fboundp 'evil-force-normal-state)
              (evil-force-normal-state))
            (set-buffer-modified-p nil))
          (kill-buffer buf))
        (deactivate-mark)
        (discard-input)))
    (nreverse results)))

(add-to-list 'e2e-scenarios #'completion-preview-bar-e2e)

(defun completion-preview-bar-e2e--type (buf keys)
  "Type KEYS into BUF in insert state after \"word \"; return (LINE BAR PREVIEW).
LINE is the first line, BAR the bar's text and PREVIEW the shown candidate."
  (with-current-buffer buf
    (erase-buffer)
    (insert "word \nsome text on the row below the word\nlast\n")
    (evil-force-normal-state)
    (goto-char (point-min))
    (search-forward "word ")
    (set-window-start (selected-window) (point-min))
    (discard-input)
    ;; KEYS in one macro: the next macro's first command hides the preview.
    (execute-kbd-macro (kbd keys))
    ;; An idle timer draws the bar, and a macro never idles.
    (when-let* ((timer (bound-and-true-p hintsight--timer)))
      (timer-event-handler timer))
    (list (buffer-substring-no-properties (point-min) (save-excursion
                                                        (goto-char (point-min))
                                                        (line-end-position)))
          (completion-preview-bar-e2e--bar)
          (when-let* ((preview (hintsight--preview)))
            (pcase-let ((`(,_ ,index ,common ,suffixes . ,_) preview))
              (concat common (nth index suffixes)))))))

(defun completion-preview-undo-e2e ()
  "DEL right after an insertion takes it back; a plain DEL updates the preview."
  (let* ((file (expand-file-name "candidate-undo" e2e-work-dir))
         (buf (find-file-noselect file))
         (results '()))
    (cl-labels
        ((record (label ok got)
           (push (list :label (format "candidate bar: %s" label) :ok ok
                       :got (format "%S" got))
                 results)))
      (unwind-protect
          (condition-case err
              (progn
                (switch-to-buffer buf)
                (delete-other-windows)
                (setq-local completion-at-point-functions
                            (list #'completion-preview-bar-e2e--capf)
                            truncate-lines t)
                (let ((got (completion-preview-bar-e2e--type buf "A b a r M-l DEL")))
                  (record "DEL right after M-l takes the word back, the bar and preview again"
                          (equal got (list "word bar" completion-preview-bar-e2e-page "barrel"))
                          got))
                (let ((got (completion-preview-bar-e2e--type buf "A b a r M-3 DEL")))
                  (record "DEL right after M-3 brings the bar back with the third word current"
                          (equal got (list "word bar" completion-preview-bar-e2e-page "barnacle"))
                          got))
                (let ((got (completion-preview-bar-e2e--type buf "A b a r M-l SPC DEL")))
                  (record "DEL after M-l and a space deletes the space only"
                          (equal got (list "word barrel" nil nil))
                          got))
                (let ((got (completion-preview-bar-e2e--type buf "A b a r r DEL")))
                  (record "a plain DEL in insert state shows the preview of the shorter word"
                          (equal got (list "word bar" completion-preview-bar-e2e-page "barrel"))
                          got)))
            (error (record "undo flow signalled" nil err)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (fboundp 'evil-force-normal-state)
              (evil-force-normal-state))
            (set-buffer-modified-p nil))
          (kill-buffer buf))
        (deactivate-mark)
        (discard-input)))
    (nreverse results)))

(add-to-list 'e2e-scenarios #'completion-preview-undo-e2e)
