;;; tests/completion/completion-preview-tests.el --- candidate bar specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'completion-preview)

(load-module-file "modules/completion/autoload/completion-preview.el")

(defun set-preview-overlay (beg end &rest props)
  "Install a completion-preview-shaped overlay with PROPS in this buffer."
  (let ((ov (make-overlay beg end)))
    (while props
      (overlay-put ov (pop props) (pop props)))
    (setq-local completion-preview--overlay ov)
    ov))

(defun face-heights (face)
  "Return the list of :height values present in FACE, a face spec.
Handles a bare attribute plist, a single face symbol, or a list of faces."
  (let ((faces (if (keywordp (car-safe face)) (list face) (ensure-list face))))
    (delq nil (mapcar (lambda (f) (and (consp f) (plist-get f :height))) faces))))

(defmacro with-shown-temp-buffer (&rest body)
  "Run BODY in a temp buffer that the selected window displays."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (set-window-buffer (selected-window) (current-buffer))
       ,@body)))

(defun reset-bar-state ()
  "Forget the bar overlay, its anchor and its pending draw."
  (when (timerp completion-preview--bar-timer)
    (cancel-timer completion-preview--bar-timer))
  (when completion-preview--bar
    (delete-overlay completion-preview--bar))
  (setq completion-preview--bar nil
        completion-preview--bar-anchor nil
        completion-preview--bar-timer nil))

(describe "completion-preview--superscript"
  (it "renders multi-digit numbers with superscript glyphs"
    (expect (completion-preview--superscript 42) :to-equal "⁴²")
    (expect (completion-preview--superscript 105) :to-equal "¹⁰⁵")))

(describe "completion-preview--bar-string"
  (it "is nil when no preview overlay exists"
    (with-temp-buffer
      (expect (completion-preview--bar-string) :to-be nil)))
  (it "shows the current page, highlighting the active candidate"
    (with-temp-buffer
      (insert "pre")
      (set-preview-overlay
       1 4
       'completion-preview-common "pre"
       'completion-preview-suffixes '("fix" "amble" "sume" "tend" "cision"
                                      "view" "fer")
       'completion-preview-index 1)
      (let* ((str (completion-preview--bar-string))
             (hl-pos (string-match "preamble" str)))
        (expect str :to-match "prefix")
        (expect str :to-match "presume")
        (expect (memq 'completion-preview-bar-current
                      (ensure-list (get-text-property hl-pos 'face str)))
                :to-be-truthy)
        (expect (memq 'completion-preview-bar-current
                      (ensure-list (get-text-property (string-match "prefix" str)
                                                      'face str)))
                :to-be nil)
        ;; 7 candidates, page size 5, on page 1: only a right arrow.
        (expect str :to-match " →")
        (expect (string-match-p "← " str) :to-be nil))))
  (it "wraps the whole line, numbers included, in the outer bar height"
    ;; The outer height must compose onto the numbers too: the inner ratio and
    ;; the outer scale are both float :heights on the number, so shrinking the
    ;; line shrinks the numbers with it.
    (with-temp-buffer
      (insert "pre")
      (set-preview-overlay
       1 4
       'completion-preview-common "pre"
       'completion-preview-suffixes '("fix" "sume")
       'completion-preview-index 0)
      (let* ((completion-preview-bar-height 0.5)
             (completion-preview-bar-number-height 2.0)
             (str (completion-preview--bar-string))
             (num-heights (face-heights (get-text-property 0 'face str)))
             (body-pos (string-match "prefix" str))
             (body-heights (face-heights (get-text-property body-pos 'face str))))
        (expect (member completion-preview-bar-height num-heights) :to-be-truthy)
        (expect (member completion-preview-bar-number-height num-heights) :to-be-truthy)
        (expect body-heights :to-equal (list completion-preview-bar-height)))))
  (it "ends every face list with its own face over default"
    ;; An overlay string takes the face of the buffer text under it; with
    ;; `default' last the bar looks the same over a comment or a heading.
    (with-temp-buffer
      (insert "pre")
      (set-preview-overlay
       1 4
       'completion-preview-common "pre"
       'completion-preview-suffixes '("fix" "amble" "sume" "tend" "cision" "view")
       'completion-preview-index 1)
      (let ((str (completion-preview--bar-string)))
        (expect (seq-every-p
                 (lambda (i)
                   (equal (last (get-text-property i 'face str) 2)
                          '(completion-preview-bar default)))
                 (number-sequence 0 (1- (length str))))
                :to-be t))))
  (it "pages past the fold with a left arrow"
    (with-temp-buffer
      (insert "pre")
      (set-preview-overlay
       1 4
       'completion-preview-common "pre"
       'completion-preview-suffixes '("fix" "amble" "sume" "tend" "cision"
                                      "view" "fer")
       'completion-preview-index 5)
      (let ((str (completion-preview--bar-string)))
        (expect str :to-match "preview")
        (expect str :to-match "prefer")
        (expect str :to-match "← ")
        (expect (string-match-p " →" str) :to-be nil)))))

(describe "completion-preview--bar-width"
  (it "measures with the face remappings of the buffer the bar shows in"
    ;; text-scale and variable-pitch remap `default', which the bar ends on
    (let (seen)
      (spy-on 'buffer-text-pixel-size
              :and-call-fake (lambda (&rest _)
                               (setq seen face-remapping-alist)
                               '(7 . 1)))
      (with-temp-buffer
        (setq-local face-remapping-alist '((default (:height 1.5) default)))
        (expect (completion-preview--bar-width "¹prefix") :to-equal 7)
        (expect seen :to-equal '((default (:height 1.5) default)))))))

(describe "completion-preview--bar-fit"
  ;; batch has no fonts: a pixel is a column
  (it "keeps a string that fits, with its width"
    (with-temp-buffer
      (expect (completion-preview--bar-fit "¹prefix" 7) :to-equal '("¹prefix" . 7))))
  (it "cuts a string that is wider than the room, keeping its faces"
    (with-temp-buffer
      (pcase-let ((`(,str . ,width)
                   (completion-preview--bar-fit
                    (propertize "¹prefix  ²presume" 'face 'completion-preview-bar) 9)))
        (expect (substring-no-properties str) :to-equal "¹prefix  ")
        (expect width :to-equal 9)
        (expect (get-text-property 8 'face str) :to-be 'completion-preview-bar))))
  (it "cuts to nothing when there is no room"
    (with-temp-buffer
      (expect (completion-preview--bar-fit "¹prefix" 0) :to-equal '("" . 0)))))

(describe "completion-preview--bar-anchor"
  ;; `pos-visible-in-window-p' answers nil on a batch frame, so its answer
  ;; is stubbed; the bar's real geometry is covered in tests/e2e/.
  (before-each (reset-bar-state))
  (after-each (reset-bar-state))

  (it "puts the bar below while a full row fits under the completion start"
    (spy-on 'pos-visible-in-window-p :and-return-value '(4 0))
    (with-temp-buffer
      (insert "one\ntwo")
      (expect (completion-preview--bar-anchor 5) :to-equal '(4 1))))
  (it "puts the bar above on the last row of the window"
    (spy-on 'pos-visible-in-window-p
            :and-return-value (list 4 (1- (window-body-height nil t))))
    (with-temp-buffer
      (insert "one\ntwo")
      (expect (completion-preview--bar-anchor 5) :to-equal '(4 -1))))
  (it "is nil for a completion start the window does not show"
    (spy-on 'pos-visible-in-window-p :and-return-value nil)
    (with-temp-buffer
      (insert "one\ntwo")
      (expect (completion-preview--bar-anchor 5) :to-be nil)))
  (it "asks the display engine once per completion start"
    ;; it formats the mode line on every call
    (spy-on 'pos-visible-in-window-p :and-return-value '(4 0))
    (with-temp-buffer
      (insert "one\ntwo three")
      (completion-preview--bar-anchor 5)
      (completion-preview--bar-anchor 5)
      (expect 'pos-visible-in-window-p :to-have-been-called-times 1)
      (completion-preview--bar-anchor 9)
      (expect 'pos-visible-in-window-p :to-have-been-called-times 2)))
  (it "asks again for the same position of another buffer"
    (spy-on 'pos-visible-in-window-p :and-return-value '(4 0))
    (with-temp-buffer
      (insert "one\ntwo")
      (completion-preview--bar-anchor 5))
    (with-temp-buffer
      (insert "one\ntwo")
      (completion-preview--bar-anchor 5))
    (expect 'pos-visible-in-window-p :to-have-been-called-times 2)))

(describe "completion-preview--bar-indent"
  (it "aligns from the line start on a row that starts a line"
    (with-shown-temp-buffer
      (insert "one\ntwo")
      (expect (get-text-property 0 'display (completion-preview--bar-indent 12))
              :to-equal '(space :align-to (12)))))
  (it "aligns from the line start on a row of its own"
    (with-shown-temp-buffer
      (insert "one\ntwo")
      (expect (get-text-property 0 'display (completion-preview--bar-indent 5 t))
              :to-equal '(space :align-to (5))))))

(describe "completion-preview--bar-draw"
  :var (spot)
  (before-each
    (reset-bar-state)
    (spy-on 'completion-preview--bar-string :and-return-value "BAR")
    (spy-on 'completion-preview--bar-spot :and-call-fake (lambda (&rest _) spot)))
  (after-each (reset-bar-state))

  (it "hides the text its spot covers and shows the bar before it"
    (with-shown-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(5 9 "BAR"))
      (completion-preview--bar-draw)
      (let ((bar completion-preview--bar))
        (expect 'completion-preview--bar-spot :to-have-been-called-with 1 "BAR")
        (expect (overlay-buffer bar) :to-be (current-buffer))
        (expect (list (overlay-start bar) (overlay-end bar)) :to-equal '(5 9))
        (expect (overlay-get bar 'display) :to-equal "")
        (expect (overlay-get bar 'before-string) :to-equal "BAR")
        (expect (overlay-get bar 'window) :to-be (selected-window)))))
  (it "shows the bar before an empty spot and hides nothing"
    (with-shown-temp-buffer
      (insert "pre\n")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(5 5 " BAR"))
      (completion-preview--bar-draw)
      (let ((bar completion-preview--bar))
        (expect (list (overlay-start bar) (overlay-end bar)) :to-equal '(5 5))
        (expect (overlay-get bar 'display) :to-be nil)
        (expect (overlay-get bar 'before-string) :to-equal " BAR"))))
  (it "moves its one overlay instead of leaving old bars behind"
    (with-shown-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(5 9 "BAR"))
      (completion-preview--bar-draw)
      (setq spot '(6 8 "BAR"))
      (completion-preview--bar-draw)
      (expect (seq-filter (lambda (ov) (overlay-get ov 'before-string))
                          (overlays-in (point-min) (point-max)))
              :to-equal (list completion-preview--bar))
      (expect (overlay-start completion-preview--bar) :to-equal 6)))
  (it "takes the bar out of the buffer that showed it before"
    (with-shown-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(5 9 "BAR"))
      (completion-preview--bar-draw)
      (let ((first (current-buffer)))
        (with-shown-temp-buffer
          (insert "pre\nnext row")
          (set-preview-overlay 4 4 'completion-preview-beg 1)
          (completion-preview--bar-draw)
          (expect (overlay-buffer completion-preview--bar) :to-be (current-buffer))
          (expect (with-current-buffer first
                    (overlays-in (point-min) (point-max)))
                  :not :to-contain completion-preview--bar)))))
  (it "stays at the end of the buffer when text is typed there"
    ;; the bar after the last line must not end up before the next character
    (with-shown-temp-buffer
      (insert "pre")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(4 4 "\nBAR"))
      (completion-preview--bar-draw)
      (goto-char (point-max))
      (insert "f")
      (expect (overlay-start completion-preview--bar) :to-equal (point-max))))
  (it "removes the bar when no spot is found, and forgets the anchor"
    (with-shown-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(5 9 "BAR"))
      (completion-preview--bar-draw)
      (setq spot nil
            completion-preview--bar-anchor '(key 4 1))
      (completion-preview--bar-draw)
      (expect (overlay-buffer completion-preview--bar) :to-be nil)
      (expect completion-preview--bar-anchor :to-be nil)))
  (it "leaves the old bar alone when input arrives, and asks for another draw"
    (with-shown-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1)
      (setq spot '(5 9 "BAR"))
      (completion-preview--bar-draw)
      (setq spot '(6 8 "NEW"))
      (spy-on 'input-pending-p :and-return-value t)
      (completion-preview--bar-draw)
      (let ((bar completion-preview--bar))
        (expect (list (overlay-start bar) (overlay-end bar)) :to-equal '(5 9))
        (expect (overlay-get bar 'before-string) :to-equal "BAR")
        (expect (timerp completion-preview--bar-timer) :to-be t)))))

(describe "completion-preview--bar-draw without a preview"
  (before-each (reset-bar-state))
  (after-each (reset-bar-state))

  (it "removes the bar once the preview is gone"
    (spy-on 'completion-preview--bar-spot :and-return-value '(5 9 "BAR"))
    (with-shown-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1
                           'completion-preview-common "pre"
                           'completion-preview-suffixes '("fix"))
      (completion-preview--bar-draw)
      (expect (overlay-buffer completion-preview--bar) :to-be (current-buffer))
      (setq-local completion-preview--overlay nil)
      (completion-preview--bar-draw)
      (expect (overlay-buffer completion-preview--bar) :to-be nil)))
  (it "draws for the buffer of the selected window only"
    ;; a preview in a buffer nobody looks at gets no bar
    (spy-on 'completion-preview--bar-spot :and-return-value '(5 9 "BAR"))
    (with-temp-buffer
      (insert "pre\nnext row")
      (set-preview-overlay 4 4 'completion-preview-beg 1
                           'completion-preview-common "pre"
                           'completion-preview-suffixes '("fix"))
      (completion-preview--bar-draw)
      (expect 'completion-preview--bar-spot :not :to-have-been-called)
      (expect (overlay-buffer completion-preview--bar) :to-be nil))))

(describe "completion-preview-refresh-bar"
  (before-each (reset-bar-state))
  (after-each (reset-bar-state))

  (it "leaves the drawing to one idle timer, however often it is asked"
    ;; a key must show on screen before its bar is worked out
    (spy-on 'completion-preview--bar-draw)
    (completion-preview-refresh-bar)
    (completion-preview-refresh-bar 'any 'advice 'arguments)
    (expect 'completion-preview--bar-draw :not :to-have-been-called)
    (expect (seq-filter (lambda (timer)
                          (eq (timer--function timer) 'completion-preview--bar-draw))
                        timer-idle-list)
            :to-equal (list completion-preview--bar-timer)))
  (it "asks for a new draw once the pending one ran"
    (with-shown-temp-buffer
      (completion-preview-refresh-bar)
      (let ((first completion-preview--bar-timer))
        (timer-event-handler first)
        (expect completion-preview--bar-timer :to-be nil)
        (completion-preview-refresh-bar)
        (expect (timerp completion-preview--bar-timer) :to-be t)
        (expect completion-preview--bar-timer :not :to-be first)))))

(describe "completion-preview-insert-indexed"
  (it "inserts the visible remainder of the Nth candidate and finishes"
    (with-temp-buffer
      (insert "pre")
      (let (exit-args)
        (set-preview-overlay
         1 4
         'completion-preview-base ""
         'completion-preview-beg 1
         'completion-preview-end 4
         'completion-preview-common "pre"
         'completion-preview-suffixes '("fix" "sume")
         'completion-preview-index 0
         'completion-preview-props
         (list :exit-function (lambda (&rest args) (setq exit-args args))))
        (completion-preview-insert-indexed 2)
        (expect (buffer-string) :to-equal "presume")
        (expect exit-args :to-equal '("presume" finished)))))
  (it "does nothing when the index is off the page"
    (with-temp-buffer
      (insert "pre")
      (set-preview-overlay
       1 4
       'completion-preview-base ""
       'completion-preview-beg 1
       'completion-preview-end 4
       'completion-preview-common "pre"
       'completion-preview-suffixes '("fix")
       'completion-preview-index 0
       'completion-preview-props nil)
      (completion-preview-insert-indexed 4)
      (expect (buffer-string) :to-equal "pre"))))

(describe "completion-preview-accept-or-slurp"
  (it "accepts the preview when one is active"
    (spy-on 'completion-preview-insert)
    (with-temp-buffer
      (setq-local completion-preview-active-mode t)
      (completion-preview-accept-or-slurp))
    (expect 'completion-preview-insert :to-have-been-called))
  (it "falls back to slurp when no preview is active"
    (let (called)
      (cl-letf (((symbol-function 'sp-forward-slurp-sexp)
                 (lambda () (interactive) (setq called t))))
        (with-temp-buffer
          (completion-preview-accept-or-slurp)))
      (expect called :to-be-truthy))))
