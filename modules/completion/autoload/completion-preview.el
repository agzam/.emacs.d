;;; modules/completion/autoload/completion-preview.el -*- lexical-binding: t; -*-

;; Candidate bar for the built-in completion-preview-mode: shows the current
;; page of candidates over the screen row next to point, supports M+number
;; insertion.  Wiring (hooks/advice/keys) lives in ../config.el.

(require 'completion-preview)

(defvar completion-preview-bar-max 5
  "Maximum number of completion-preview candidates shown per bar page.")

(defface completion-preview-bar '((t :inherit tooltip))
  "Face for the candidate bar."
  :group 'completion-preview)

(defface completion-preview-bar-current '((t :inverse-video t))
  "Face for the current candidate in the bar."
  :group 'completion-preview)

(defface completion-preview-bar-number '((t :foreground "orange"))
  "Face for the index number shown before each candidate in the bar."
  :group 'completion-preview)

(defvar completion-preview-bar-height 0.75
  "Height multiplier applied to the whole bar, numbers included.
Composes multiplicatively with `completion-preview-bar-number-height'.
A product above 1.0 makes the row under the bar taller, so the text
below it jumps.")

(defvar completion-preview-bar-number-height 1.2
  "Height of the superscript index numbers relative to the candidate text.
Values above 1.0 make the numbers larger than the text.")

(defconst completion-preview--superscripts ["⁰" "¹" "²" "³" "⁴" "⁵" "⁶" "⁷" "⁸" "⁹"]
  "Superscript glyphs for digits 0-9.")

(defvar completion-preview--bar nil
  "Overlay that shows the candidate bar, moved to wherever a preview shows.")

(defvar completion-preview--bar-anchor nil
  "Cached (KEY X ROWS); see the function `completion-preview--bar-anchor'.")

(defvar completion-preview--bar-timer nil
  "Idle timer that draws the candidate bar, or nil when none is pending.")

;;;###autoload
(defun completion-preview-accept-or-slurp ()
  "Accept the completion preview if one is shown, else `sp-forward-slurp-sexp'.
Lets one key accept a preview without losing its slurp binding."
  (interactive)
  (if (bound-and-true-p completion-preview-active-mode)
      (completion-preview-insert)
    (call-interactively #'sp-forward-slurp-sexp)))

(defun completion-preview--superscript (n)
  "Return the natural number N rendered with superscript digits."
  (mapconcat (lambda (c) (aref completion-preview--superscripts (- c ?0)))
             (number-to-string n) ""))

(defun completion-preview--bar-string ()
  "Return the bar string for the current preview page, or nil when inactive.
The page holds up to `completion-preview-bar-max' candidates, each after
its 1-based index on the page, with the current candidate highlighted."
  (when (bound-and-true-p completion-preview--overlay)
    (let* ((ov completion-preview--overlay)
           (common (or (overlay-get ov 'completion-preview-common) ""))
           (sufs (overlay-get ov 'completion-preview-suffixes))
           (idx (or (overlay-get ov 'completion-preview-index) 0))
           (total (length sufs))
           (size completion-preview-bar-max)
           (start (* (/ idx size) size))
           (end (min total (+ start size)))
           (cands (cl-loop for i from start below end
                           for num = (propertize
                                      (completion-preview--superscript (1+ (- i start)))
                                      'face `((:height ,completion-preview-bar-number-height)
                                              completion-preview-bar-number))
                           for cand = (substring-no-properties
                                       (concat common (nth i sufs)))
                           collect (concat num (if (= i idx)
                                                   (propertize cand 'face 'completion-preview-bar-current)
                                                 cand))))
           (str (concat (and (< 0 start) "← ")
                        (mapconcat #'identity cands "  ")
                        (and (< end total) " →"))))
      (add-face-text-property 0 (length str)
                              `(:height ,completion-preview-bar-height) nil str)
      ;; `default' last: an overlay string takes the face of the text under it.
      (add-face-text-property 0 (length str) 'completion-preview-bar t str)
      (add-face-text-property 0 (length str) 'default t str)
      str)))

(defun completion-preview--bar-anchor (beg)
  "Return (X ROWS) for a bar next to BEG, or nil when BEG is off-window.
X is the pixel x of BEG past the line numbers.  ROWS is 1 for the screen
row below BEG, or -1 for the row above when no full row fits below."
  ;; Cached: `pos-visible-in-window-p' formats the mode line on every call.
  (let ((key (list (selected-window) (current-buffer) beg
                   (window-start) (window-hscroll)
                   (save-excursion (goto-char beg) (vertical-motion 0) (point)))))
    (unless (equal key (car completion-preview--bar-anchor))
      (setq completion-preview--bar-anchor
            (cons key
                  (pcase (pos-visible-in-window-p beg nil t)
                    (`(,x ,y . ,_)
                     (list (- x (line-number-display-width t))
                           (if (< (+ (window-header-line-height)
                                     (window-tab-line-height)
                                     (window-body-height nil t))
                                  (+ y (* 2 (default-line-height))))
                               -1
                             1)))))))
    (cdr completion-preview--bar-anchor)))

(defun completion-preview--bar-width (str)
  "Return the pixel width of STR as the faces of this buffer draw it."
  ;; Emacs 30's `string-pixel-width' ignores this buffer's face remappings.
  (let ((remap face-remapping-alist))
    (with-temp-buffer
      (setq-local face-remapping-alist remap)
      (insert str)
      (car (buffer-text-pixel-size nil nil t)))))

(defun completion-preview--bar-fit (str max)
  "Return (STR . PIXELS), with STR cut at its end to fit MAX pixels."
  (let ((width (completion-preview--bar-width str)))
    (if (<= width max)
        (cons str width)
      (let ((cut (truncate-string-to-width
                  str (max 0 (floor (* (string-width str) max) width)))))
        (cons cut (completion-preview--bar-width cut))))))

(defun completion-preview--bar-gap (spec &optional face)
  "Return a space in FACE that displays as the stretch SPEC."
  (propertize " " 'display (cons 'space spec) 'face face))

(defun completion-preview--bar-indent (x &optional fresh)
  "Return the space that moves a bar after the end of this row to pixel X.
FRESH non-nil means the bar starts a row of its own."
  (let ((row (save-excursion (vertical-motion 0) (point))))
    (completion-preview--bar-gap
     ;; `:align-to' counts from the start of the line, not of a wrapped row.
     (if (or fresh (= row (pos-bol)))
         `(:align-to (,(+ x (* (frame-char-width) (window-hscroll)))))
       `(:width (,(max 0 (- x (car (window-text-pixel-size nil row (point)))))))))))

(defun completion-preview--bar-span (x width rows)
  "Return (START END PIXELS) for the text WIDTH pixels on from pixel X.
The text is on the screen row ROWS rows from point; nil without such a
row.  PIXELS is the width of that text.  Leaves point at END."
  (let ((cw (frame-char-width)))
    (when (= rows (vertical-motion (cons (/ (float x) cw) rows)))
      (let ((start (point))
            ;; Rounded up to the next column, so END is never short of WIDTH.
            (end (progn (vertical-motion (cons (/ (float (+ x width cw -1)) cw) 0))
                        (point))))
        (list start end (if (< start end)
                            (car (window-text-pixel-size nil start end t))
                          0))))))

(defun completion-preview--bar-spot (beg str)
  "Return (START END STRING) that shows STR on the row next to BEG, or nil.
STRING replaces the text from START to END and is as wide as that text,
so the rest of the row stays put.  When START equals END, STRING goes
before START."
  (pcase-let* ((`(,at ,rows) (completion-preview--bar-anchor beg))
               (room (- (window-body-width nil t) (line-number-display-width t)
                        (frame-char-width)))
               (`(,str . ,width) (completion-preview--bar-fit str room))
               (pad (lambda (pixels)
                      (if (< 0 pixels)
                          (completion-preview--bar-gap `(:width (,pixels))
                                                       'completion-preview-bar)
                        ""))))
    (when at
      (save-excursion
        (goto-char beg)
        (pcase-let* ((x (max 0 (min at (- room width))))
                     (`(,start ,end ,over) (completion-preview--bar-span x width rows)))
          (cond
           ;; No row below BEG: open one after the end of the buffer.
           ((null start)
            (when (= rows 1)
              (list (point-max) (point-max)
                    (concat "\n" (completion-preview--bar-indent x t) str))))
           ((and (eolp) (= start end))
            (list end end (concat (completion-preview--bar-indent x) str)))
           ((or (eolp) (<= width over))
            (list start end (concat str (funcall pad (- over width)))))
           ;; The row wraps before the bar ends: a wider STRING would
           ;; rewrap the paragraph, so move the bar left and cut what is over.
           (t
            (pcase-let* ((`(,start ,end ,over)
                          (completion-preview--bar-span
                           (max 0 (- x (- width over))) width 0))
                         (`(,str . ,width) (completion-preview--bar-fit str over)))
              (when (< start end)
                (list start end (concat str (funcall pad (- over width)))))))))))))

(defun completion-preview--bar-draw ()
  "Draw the candidate bar for the selected window, or remove it.
Gives up when input arrives and leaves the bar as it was."
  (setq completion-preview--bar-timer nil)
  (with-current-buffer (window-buffer)
    (let* ((bar (or completion-preview--bar
                    (setq completion-preview--bar (make-overlay 1 1 nil t t))))
           (old (and (overlay-buffer bar)
                     (list (overlay-start bar) (overlay-end bar) (overlay-buffer bar)))))
      ;; Detached first: a bar left in place skews the rows measured below.
      (delete-overlay bar)
      (pcase (while-no-input
               (when-let* ((str (completion-preview--bar-string)))
                 (completion-preview--bar-spot
                  (overlay-get completion-preview--overlay 'completion-preview-beg)
                  str)))
        ('t
         (when old (apply #'move-overlay bar old))
         (completion-preview-refresh-bar))
        (`(,start ,end ,string)
         (move-overlay bar start end (current-buffer))
         (overlay-put bar 'window (selected-window))
         ;; STRING is not the `display' value: stretches inside one do not render.
         (overlay-put bar 'display (and (< start end) ""))
         (overlay-put bar 'before-string string))
        (_ (setq completion-preview--bar-anchor nil))))))

;;;###autoload
(defun completion-preview-refresh-bar (&rest _)
  "Draw the candidate bar anew once Emacs is idle, or remove it.
Idle, because finding the bar's row walks the whole line, slow in a long
wrapped one: this way a key shows on screen before its bar is drawn."
  (unless completion-preview--bar-timer
    (setq completion-preview--bar-timer
          (run-with-idle-timer 0 nil #'completion-preview--bar-draw))))

;;;###autoload
(defun completion-preview-insert-indexed (n)
  "Complete with the Nth (1-based) candidate of the visible bar page.
Company-style M+number insertion: one press inserts."
  (when (bound-and-true-p completion-preview--overlay)
    (let* ((ov completion-preview--overlay)
           (base (or (overlay-get ov 'completion-preview-base) ""))
           (beg (overlay-get ov 'completion-preview-beg))
           (end (overlay-get ov 'completion-preview-end))
           (sufs (overlay-get ov 'completion-preview-suffixes))
           (common (or (overlay-get ov 'completion-preview-common) ""))
           (idx (or (overlay-get ov 'completion-preview-index) 0))
           (efn (plist-get (overlay-get ov 'completion-preview-props) :exit-function))
           (size completion-preview-bar-max)
           (target (+ (* (/ idx size) size) (1- n))))
      (when (< target (length sufs))
        (let* ((cand (concat common (nth target sufs)))
               (skip (- end beg))
               (visible (if (<= 0 skip (length cand)) (substring cand skip) "")))
          (completion-preview-active-mode -1)
          (goto-char end)
          (insert-and-inherit visible)
          (when (functionp efn)
            (funcall efn (concat base cand) 'finished)))))))

;;;###autoload
(defun completion-preview-next-candidate-guard-a (orig &rest args)
  "Call ORIG with ARGS, hiding the preview if cycling hits a stale overlay.
Overlay positions go stale in buffers rewritten under it (eca-chat streaming)."
  (condition-case nil
      (apply orig args)
    (args-out-of-range
     (when (bound-and-true-p completion-preview-active-mode)
       (completion-preview-active-mode -1)))))
