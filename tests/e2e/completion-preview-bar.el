;;; tests/e2e/completion-preview-bar.el --- candidate bar next to point -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; The bar is an overlay the display engine places: which screen row is
;; next to the word, where that row wraps, what text the bar covers.  None
;; of that exists without a window showing the buffer, and the advice that
;; asks for the bar only runs from completion-preview's post-command hook.
;; So the cases type real keys into a displayed file and ask the display
;; engine what each screen cell shows.

(require 'cl-lib)

(defvar completion-preview--overlay)
(defvar completion-preview--bar)
(defvar completion-preview--bar-timer)

(defconst completion-preview-bar-e2e-words
  '("barrel" "baroque" "barnacle" "barometer" "barracuda" "barricade" "bartender")
  "What the fixture completes \"bar\" to, in the order the bar lists them.")

(defconst completion-preview-bar-e2e-page
  "¹barrel  ²baroque  ³barnacle  ⁴barometer  ⁵barracuda →"
  "The first bar page for `completion-preview-bar-e2e-words'.")

(defconst completion-preview-bar-e2e-filler
  (concat "one two three four five six seven eight nine ten eleven twelve "
          "thirteen fourteen fifteen sixteen seventeen eighteen nineteen "
          "twenty thirty forty fifty sixty seventy eighty ninety hundred")
  "A line longer than two rows of the 80-column e2e frame.")

(defun completion-preview-bar-e2e--capf ()
  "Complete the symbol at point from `completion-preview-bar-e2e-words', unsorted."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (list (car bounds) (cdr bounds)
          (lambda (string pred action)
            (if (eq action 'metadata)
                '(metadata (cycle-sort-function . identity))
              (complete-with-action action completion-preview-bar-e2e-words
                                    string pred))))))

(defun completion-preview-bar-e2e--row-starts ()
  "Buffer positions the selected window shows in the first column of each row."
  (mapcar (lambda (row) (posn-point (posn-at-x-y 0 row)))
          (number-sequence 0 (1- (window-body-height)))))

(defun completion-preview-bar-e2e--current (string)
  "The candidate that the bar STRING marks as current."
  (when-let* ((marked (seq-filter
                       (lambda (i)
                         (memq 'completion-preview-bar-current
                               (ensure-list (get-text-property i 'face string))))
                       (number-sequence 0 (1- (length string))))))
    (substring-no-properties string (car marked) (1+ (car (last marked))))))

(defun completion-preview-bar-e2e--facts ()
  "Describe where the display engine draws the bar, or nil when none shows.
:side is the bar's row minus the word's row, :shift its first column
minus the word's, :whole whether its last character is on that row too.
:kept says no row start moved; :tail is how far the text after it moved."
  (when-let* ((bar (bound-and-true-p completion-preview--bar))
              ((overlay-buffer bar))
              (string (overlay-get bar 'before-string))
              (first (string-match "[←¹]" string))
              (word (pos-visible-in-window-p
                     (overlay-get completion-preview--overlay 'completion-preview-beg)
                     nil t)))
    (let* ((row (- (cadr word) (window-header-line-height) (window-tab-line-height)))
           (start (overlay-start bar))
           (end (overlay-end bar))
           (cols (number-sequence 0 (1- (window-body-width))))
           (shows (lambda (index col row)
                    (let ((at (posn-string (posn-at-x-y col row))))
                      (and (eq (car at) string) (eql (cdr at) index)))))
           (cell (seq-some
                  (lambda (row)
                    (when-let* ((col (seq-find (lambda (col) (funcall shows first col row))
                                               cols)))
                      (cons col row)))
                  (seq-filter (lambda (row) (< -1 row (window-body-height)))
                              (list (1- row) (1+ row)))))
           (with (list (completion-preview-bar-e2e--row-starts)
                       (car (pos-visible-in-window-p end nil t))))
           (without (progn
                      (delete-overlay bar)
                      (prog1 (list (completion-preview-bar-e2e--row-starts)
                                   (car (pos-visible-in-window-p end nil t)))
                        (move-overlay bar start end)))))
      (list :side (and cell (- (cdr cell) row))
            :shift (and cell (- (car cell) (car word)))
            :whole (and cell
                        (seq-some (lambda (col)
                                    (funcall shows (1- (length string)) col (cdr cell)))
                                  cols)
                        t)
            :text (substring-no-properties string first)
            :covers (- end start)
            :kept (equal (car with) (car without))
            :tail (and (< start end)
                       (not (eq (char-after end) ?\n))
                       (- (cadr with) (cadr without)))
            :current (completion-preview-bar-e2e--current string)))))

(defun completion-preview-bar-e2e ()
  "The candidate bar shows on the screen row next to the word being typed."
  ;; extension-less fixture: fundamental-mode, clear of jinx and of every
  ;; mode-specific capf
  (let* ((file (expand-file-name "candidate-bar" e2e-work-dir))
         (buf (find-file-noselect file))
         (page completion-preview-bar-e2e-page)
         (filler completion-preview-bar-e2e-filler)
         (results '()))
    (cl-labels
        ((record (label ok got)
           (push (list :label (format "candidate bar: %s" label) :ok ok
                       :got (format "%S" got))
                 results))
         ;; TEXT with point after AFTER, shown from the top of the window
         (reset (text after)
           (switch-to-buffer buf)
           (delete-other-windows)
           (erase-buffer)
           (insert text)
           (setq-local completion-at-point-functions
                       (list #'completion-preview-bar-e2e--capf)
                       truncate-lines t)
           (evil-force-normal-state)
           (goto-char (point-min))
           (search-forward after)
           (set-window-start (selected-window) (point-min))
           (discard-input))
         ;; KEYS in one macro: the next macro's first command hides the
         ;; preview.  Returns (COMMAND . FACTS) after each command
         (press (keys)
           (let* ((states nil)
                  (note (lambda ()
                          ;; an idle timer draws the bar, and a macro never idles
                          (when-let* ((timer (bound-and-true-p
                                              completion-preview--bar-timer)))
                            (timer-event-handler timer))
                          (push (cons this-command
                                      (condition-case err
                                          (completion-preview-bar-e2e--facts)
                                        (error (list :err err))))
                                states))))
             (add-hook 'post-command-hook note 90 t)
             (unwind-protect
                 (condition-case err
                     (execute-kbd-macro (kbd keys))
                   (error (push (cons 'execute-kbd-macro (list :err err)) states)))
               (with-current-buffer buf
                 (remove-hook 'post-command-hook note t)))
             (nreverse states)))
         ;; what the bar looked like right after the last COMMAND
         (after (states command)
           (cdr (seq-find (lambda (state) (eq (car state) command))
                          (reverse states))))
         (typed (states) (after states 'self-insert-command))
         ;; the bar showed while the word was typed and the last command hid it
         (gone (states)
           (and (seq-some #'cdr states)
                (null (cdar (last states)))
                (null (overlay-buffer completion-preview--bar))))
         (placed (facts side covers)
           (and (equal (plist-get facts :side) side)
                (equal (plist-get facts :shift) 0)
                (equal (plist-get facts :covers) covers)
                (equal (plist-get facts :text) page)
                (plist-get facts :whole)
                (plist-get facts :kept)
                (memq (plist-get facts :tail) '(nil 0)))))
      (unwind-protect
          (condition-case err
              (progn
                (reset "word \n" "word ")
                (record "the fixture buffer runs completion-preview with the bar wired in"
                        (and (bound-and-true-p completion-preview-mode)
                             (seq-every-p
                              (lambda (fn)
                                (advice-member-p #'completion-preview-refresh-bar fn))
                              '(completion-preview--update
                                completion-preview-next-candidate
                                completion-preview-hide)))
                        (list (bound-and-true-p completion-preview-mode)
                              (bound-and-true-p evil-local-mode)))

                (reset (concat "word \n" (substring filler 0 70) "\nlast\n") "word ")
                (let ((facts (typed (press "A b a r"))))
                  (record "three letters draw the bar over the row below, under the word"
                          (and (placed facts 1 (length page))
                               (equal (plist-get facts :tail) 0)
                               (equal (plist-get facts :current) "barrel"))
                          facts))

                ;; the word sits over the middle of a tab: the bar starts where
                ;; the tab starts, and a stretch after it fills the difference
                (reset (concat "word \n\t" (substring filler 0 60) "\nlast\n") "word ")
                (setq-local tab-width 8)
                (let ((facts (typed (press "A b a r"))))
                  (record "a bar narrower than the text it covers keeps the rest of the row in place"
                          (and (equal (plist-get facts :side) 1)
                               (equal (plist-get facts :shift) -5)
                               (equal (plist-get facts :covers) 52)
                               (plist-get facts :kept)
                               (equal (plist-get facts :tail) 0))
                          facts))

                (reset (concat (make-string 20 ?x) " \nshort\nlast\n") "x ")
                (let ((facts (typed (press "A b a r"))))
                  (record "a short row below gets the bar after its text, still under the word"
                          (placed facts 1 0)
                          facts))

                (reset "tail word " "word ")
                (let ((facts (typed (press "A b a r"))))
                  (record "on the last line of the buffer the bar opens a row below it"
                          (placed facts 1 0)
                          facts))

                (reset (concat (make-string 50 ?x) " ") "x ")
                (let ((facts (typed (press "A b a r"))))
                  (record "near the right edge the bar moves left to fit the window"
                          (and (equal (plist-get facts :side) 1)
                               (equal (plist-get facts :shift)
                                      (- (window-body-width) 1 (length page) 51))
                               (plist-get facts :whole)
                               (plist-get facts :kept))
                          facts))

                (reset (concat (mapconcat (lambda (n) (format "line %d of plenty" n))
                                          (number-sequence 1 60) "\n")
                               "\n")
                       "line 30 of plenty")
                (set-window-start (selected-window)
                                  (save-excursion
                                    (forward-line (- 1 (window-body-height)))
                                    (point)))
                (let ((facts (typed (press "A SPC b a r"))))
                  (record "on the last row of the window the bar goes to the row above"
                          (placed facts -1 0)
                          facts))

                ;; a second space, so the typed word does not run into "five"
                (reset (concat (string-replace "four five" "four  five" filler)
                               "\n\nlast\n")
                       "three four ")
                (setq-local truncate-lines nil
                            word-wrap t)
                (let ((facts (typed (press "i b a r"))))
                  (record "inside a wrapped paragraph the bar rewraps nothing"
                          (and (placed facts 1 (length page))
                               (equal (plist-get facts :tail) 0))
                          facts))

                ;; under "eleven" the bar would run past the end of the next
                ;; row, which wraps a column short of the bar's last one
                (reset (concat (string-replace "eleven twelve" "eleven  twelve" filler)
                               "\n\nlast\n")
                       "ten eleven ")
                (setq-local truncate-lines nil
                            word-wrap t)
                (let ((facts (typed (press "i b a r"))))
                  (record "a bar wider than the rest of a wrapped row moves left, whole"
                          (and (equal (plist-get facts :side) 1)
                               (< (plist-get facts :shift) 0)
                               (equal (plist-get facts :text) page)
                               (equal (plist-get facts :covers) (length page))
                               (plist-get facts :kept)
                               (equal (plist-get facts :tail) 0))
                          facts))

                (reset (concat "word \n" (substring filler 0 70) "\nlast\n") "word ")
                (let ((facts (after (press "A b a r M-/")
                                    'completion-preview-next-candidate)))
                  (record "cycling moves the highlight to the next candidate"
                          (and (placed facts 1 (length page))
                               (equal (plist-get facts :current) "baroque"))
                          facts))

                (reset (concat "word \n" (substring filler 0 70) "\nlast\n") "word ")
                (let* ((states (press "A b a r M-3"))
                       (line (buffer-substring-no-properties
                              (point-min) (progn (goto-char (point-min))
                                                 (line-end-position)))))
                  (record "M-3 inserts the third candidate and the bar goes"
                          (and (gone states)
                               (equal line "word barnacle"))
                          (list line (last states))))

                (reset (concat "word \n" (substring filler 0 70) "\nlast\n") "word ")
                (let ((states (press "A b a r SPC")))
                  (record "a space ends the word and the bar goes"
                          (gone states)
                          (last states)))

                (reset (concat "word \n" (substring filler 0 70) "\nlast\n") "word ")
                (let ((states (press "A b a r <escape>")))
                  (record "leaving insert state removes the bar"
                          (gone states)
                          (last states))))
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
