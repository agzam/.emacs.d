;;; tests/e2e/completion-predictions.el --- preview ranking in the booted config -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; A .txt file runs text-mode's real capf chain and the preview's real sort,
;; with keys typed in insert state and M-5 accepting through hintsight.  The
;; dictionary is a fixture, and dabbrev reads this buffer.

(require 'cl-lib)

(defvar completion-preview--overlay)
(defvar cape-dabbrev-buffer-function)
(defvar hintsight-word-file)
(defvar hintsight--word-cache)

(defun completion-predictions-e2e--candidates ()
  "Every candidate of the preview in this buffer, in its order, or nil."
  (when-let* ((overlay completion-preview--overlay)
              ((overlay-buffer overlay))
              (common (overlay-get overlay 'completion-preview-common)))
    (mapcar (lambda (suffix) (substring-no-properties (concat common suffix)))
            (overlay-get overlay 'completion-preview-suffixes))))

(defun completion-predictions-e2e ()
  "The preview ranks near words first, the dictionary last, ignoring past accepts."
  ;; Bound only once loaded: a let around the first load would leave them void.
  (require 'hintsight)
  (let* ((dict (expand-file-name "predictions-words.txt" e2e-work-dir))
         (buf (find-file-noselect (expand-file-name "predictions.txt" e2e-work-dir)))
         (hintsight-word-file dict)
         (hintsight--word-cache nil)
         (cape-dabbrev-buffer-function (lambda () (current-buffer)))
         (seen '())
         (results '()))
    (cl-labels
        ((record (label ok got)
           (push (list :label (format "completion predictions: %s" label) :ok ok
                       :got (format "%S" got))
                 results)))
      (unwind-protect
          (condition-case err
              (progn
                (with-temp-file dict (insert "alpine\nalphabet\nalpaca\n"))
                ;; No idle time passes inside the macro to read the list.
                (hintsight--word-index dict)
                (switch-to-buffer buf)
                (delete-other-windows)
                (erase-buffer)
                (insert "alpha1 alpha22 alpha333\n\nalpha4444 alpha55555\n")
                (font-lock-ensure)
                (evil-force-normal-state)
                (goto-char (point-min))
                (forward-line 1)
                (discard-input)
                ;; KEYS in one macro: the next macro's first command hides the preview.
                (let ((note (lambda ()
                              (when (eq this-command 'self-insert-command)
                                (push (completion-predictions-e2e--candidates) seen)))))
                  (add-hook 'post-command-hook note 90 t)
                  (unwind-protect
                      (execute-kbd-macro (kbd "i a l p M-5 <escape> g g O a l p"))
                    (with-current-buffer buf
                      (remove-hook 'post-command-hook note t))))
                (let ((between (nth 3 seen))
                      (above-all (nth 0 seen)))
                  (record "between the lines the nearest word above leads, the dictionary trails"
                          (equal between '("alpha333" "alpha22" "alpha1" "alpha4444"
                                           "alpha55555" "alpine" "alphabet" "alpaca"))
                          between)
                  ;; alpha55555 before alpha4444 is M-5's word on the line between
                  (record "M-5's word gets no lift the next time: nearest first, the dictionary trails"
                          (equal above-all '("alpha1" "alpha22" "alpha333" "alpha55555"
                                             "alpha4444" "alpine" "alphabet" "alpaca"))
                          above-all)))
            (error (record "flow signalled" nil err)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (evil-force-normal-state)
            (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p dict) (delete-file dict))
        (discard-input)))
    (nreverse results)))

(add-to-list 'e2e-scenarios #'completion-predictions-e2e)
