;;; tests/e2e/completion-picker.el --- source titles in the C-/ picker -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; The batch suite stubs consult.  What only shows up here: C-/ in insert
;; state reaching `vertico-completion-in-region' with cape's properties,
;; the title reaching vertico's grouping through consult, and RET still
;; inserting the candidate through the wrapped table.

(require 'cl-lib)
(require 'subr-x)

(defvar vertico--groups)
(defvar vertico--candidates)
(defvar vertico--input)
(defvar frequent-words-file)
(defvar frequent-words--cache)
(defvar accepted-completions)

(defconst completion-picker-e2e-words '("zebra" "zebrafish" "zebrawood")
  "What dabbrev completes \"zebr\" to in the fixture, sorted.")

(defun completion-picker-e2e--result (label got want)
  "A harness result plist for LABEL comparing GOT with WANT."
  (list :label (format "completion picker: %s" label)
        :ok (equal got want) :got (format "%S" got) :want (format "%S" want)))

(defun completion-picker-e2e--snapshot ()
  "Group titles, sorted candidates and distinct annotations of the live picker."
  (list :groups (mapcar #'substring-no-properties vertico--groups)
        :candidates (sort (mapcar #'substring-no-properties vertico--candidates) #'string<)
        :annotations (seq-uniq
                      (mapcar (lambda (row) (substring-no-properties (nth 2 row)))
                              (vertico--affixate vertico--candidates)))))

(defun completion-picker-e2e--type (ext text keys &optional observe)
  "Press KEYS at the end of TEXT in a fresh file with extension EXT.
With OBSERVE, return what the picker shows once it opens, and abort it;
else return the last line of the buffer.  A picker that never opens is
aborted by a timer, not left to eat the next scenarios' keys."
  (let* ((buf (find-file-noselect (expand-file-name (concat "picker." ext) e2e-work-dir)))
         (seen 'never-shown)
         (capture (lambda ()
                    (when (and (minibufferp) (consp vertico--input))
                      (setq seen (completion-picker-e2e--snapshot))
                      (abort-minibuffers))))
         (guard (run-with-timer 10 nil
                                (lambda ()
                                  (when (active-minibuffer-window)
                                    (abort-recursive-edit))))))
    (unwind-protect
        (condition-case err
            (progn
              (switch-to-buffer buf)
              (delete-other-windows)
              (erase-buffer)
              (insert text)
              (font-lock-ensure)
              (evil-force-normal-state)
              (goto-char (point-max))
              (discard-input)
              (when observe
                (add-hook 'post-command-hook capture))
              ;; the picks stay out of the history a later read sorts by
              (let ((history-add-new-input nil))
                (execute-kbd-macro (kbd keys)))
              (if observe
                  seen
                (with-current-buffer buf
                  (goto-char (point-max))
                  (buffer-substring-no-properties (pos-bol) (pos-eol)))))
          (quit seen)
          (error (list 'signalled err)))
      (remove-hook 'post-command-hook capture)
      (cancel-timer guard)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (evil-force-normal-state)
          (set-buffer-modified-p nil))
        (kill-buffer buf))
      (discard-input))))

(defun completion-picker-e2e ()
  "C-/ shows a capf's source label as the group title, and RET still inserts."
  ;; Bound only once loaded: a let around the first load would leave them void.
  (autoload-do-load (symbol-function 'rank-completions) 'rank-completions)
  (let* ((words (concat (string-join completion-picker-e2e-words " ") "\n"))
         (dict (expand-file-name "picker-words.txt" e2e-work-dir))
         (frequent-words-file dict)
         (frequent-words--cache nil)
         (accepted-completions nil))
    (with-temp-file dict (insert "zebras\n"))
    (list
     (completion-picker-e2e--result
      "buffer and dictionary words sit under their source titles, with no annotation"
      (completion-picker-e2e--type "txt" words "A z e b r C-/" t)
      (list :groups '("Dabbrev" "Dict")
            :candidates '("zebra" "zebrafish" "zebras" "zebrawood")
            :annotations '("")))
     (completion-picker-e2e--result
      "RET puts the first word in place of the typed prefix"
      (completion-picker-e2e--type "txt" (concat words "zebr") "A C-/ RET")
      "zebra")
     (completion-picker-e2e--result
      "a capf outside cape's three keeps its annotations and gets no title"
      (pcase (completion-picker-e2e--type "el" "(with-temp-" "A C-/" t)
        (`(:groups ,groups :candidates ,_ :annotations ,annotations)
         (list :groups groups
               :annotated (and (seq-some (lambda (a) (not (string-blank-p a))) annotations)
                               t)))
        (other other))
      '(:groups nil :annotated t)))))

(add-to-list 'e2e-scenarios #'completion-picker-e2e)
