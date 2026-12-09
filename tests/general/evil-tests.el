;;; tests/general/evil-tests.el --- general/autoload/evil.el specs -*- lexical-binding: t; -*-

;; evil-ex-visual-star-search-a is evil-bound and stays smoke-covered;
;; the window movers are testable with stubs for the evil edge cases.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/general/autoload/evil.el")

;; window-move-* is the Doom +evil--window-swap port: swap when a window
;; exists in the direction, throw far when only perpendicular neighbors
;; exist, wrap from a full-span edge window, split-and-follow when sole.
(describe "window-move-right"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "swaps with the right window and follows"
    (let ((buf-a (get-buffer-create "*wm-a*"))
          (buf-b (get-buffer-create "*wm-b*"))
          (left (selected-window))
          (right (split-window nil nil 'right)))
      (set-window-buffer left buf-a)
      (set-window-buffer right buf-b)
      (window-move-right)
      (expect (selected-window) :to-be right)
      (expect (window-buffer right) :to-be buf-a)
      (expect (window-buffer left) :to-be buf-b)))

  (it "throws far right when the only neighbors are above/below"
    ;; the reported SPC w L bug: a top/bottom stack errored
    ;; "No window right from selected window" under the windmove version
    (let (called)
      (split-window nil nil 'below)
      (cl-letf (((symbol-function 'evil-window-move-far-right)
                 (lambda () (setq called t))))
        (window-move-right))
      (expect called :to-be-truthy)))

  (it "wraps a full-span right-edge window to the far left"
    (let (called)
      (select-window (split-window nil nil 'right))
      (cl-letf (((symbol-function 'evil-window-move-far-left)
                 (lambda () (setq called t))))
        (window-move-right))
      (expect called :to-be-truthy)))

  (it "splits and follows when the window is the only one"
    (let ((buf-a (get-buffer-create "*wm-a*")))
      (set-window-buffer (selected-window) buf-a)
      (window-move-right)
      (expect (length (window-list)) :to-equal 2)
      (expect (current-buffer) :to-be buf-a)
      ;; the followed window sits on the right of the vacated one
      (expect (window-in-direction 'left) :not :to-be nil)))

  (it "refuses to move a dedicated window"
    (set-window-dedicated-p (selected-window) t)
    (unwind-protect
        (expect (window-move-right) :to-throw 'user-error)
      (set-window-dedicated-p (selected-window) nil))))

(describe "window-move-left"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "swaps with the left window and follows"
    (let ((buf-a (get-buffer-create "*wm-a*"))
          (buf-b (get-buffer-create "*wm-b*"))
          (left (selected-window))
          (right (split-window nil nil 'right)))
      (set-window-buffer left buf-a)
      (set-window-buffer right buf-b)
      (select-window right)
      (window-move-left)
      (expect (selected-window) :to-be left)
      (expect (window-buffer left) :to-be buf-b)
      (expect (window-buffer right) :to-be buf-a)))

  (it "wraps a full-span left-edge window to the far right"
    (let (called)
      (split-window nil nil 'right)
      (cl-letf (((symbol-function 'evil-window-move-far-right)
                 (lambda () (setq called t))))
        (window-move-left))
      (expect called :to-be-truthy))))

(describe "window-move-down"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "throws to the very bottom when the only neighbors are left/right"
    (let (called)
      (split-window nil nil 'right)
      (cl-letf (((symbol-function 'evil-window-move-very-bottom)
                 (lambda () (setq called t))))
        (window-move-down))
      (expect called :to-be-truthy)))

  (it "wraps a full-span bottom-edge window to the very top"
    (let (called)
      (select-window (split-window nil nil 'below))
      (cl-letf (((symbol-function 'evil-window-move-very-top)
                 (lambda () (setq called t))))
        (window-move-down))
      (expect called :to-be-truthy)))

  (it "swaps with the window below and follows"
    (let ((bottom (split-window nil nil 'below)))
      (window-move-down)
      (expect (selected-window) :to-be bottom))))

(describe "window-move-up"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "wraps a full-span top-edge window to the very bottom"
    (let (called)
      (split-window nil nil 'below)
      (cl-letf (((symbol-function 'evil-window-move-very-bottom)
                 (lambda () (setq called t))))
        (window-move-up))
      (expect called :to-be-truthy))))

;; evil isn't loaded in the batch tier: without these bare defvars, `let'
;; would bind the two options lexically.
(defvar evil-split-window-below)
(defvar evil-vsplit-window-right)

(describe "window-split-and-follow"
  (it "inverts evil-split-window-below for the call"
    (let ((evil-split-window-below nil)
          seen)
      (cl-letf (((symbol-function 'evil-window-split)
                 (lambda () (interactive) (setq seen evil-split-window-below))))
        (window-split-and-follow))
      (expect seen :to-be t))))

(describe "window-vsplit-and-follow"
  (it "inverts evil-vsplit-window-right for the call"
    (let ((evil-vsplit-window-right t)
          (seen (quote unset)))
      (cl-letf (((symbol-function 'evil-window-vsplit)
                 (lambda () (interactive) (setq seen evil-vsplit-window-right))))
        (window-vsplit-and-follow))
      (expect seen :to-be nil))))

(describe "window-move-in-direction edge cases"
  (before-each (delete-other-windows))
  (after-each (delete-other-windows))

  (it "throws past a dedicated neighbor instead of swapping with it"
    (let ((right (split-window nil nil 'right))
          called)
      (set-window-buffer right (get-buffer-create "*wm-b*"))
      (set-window-buffer (selected-window) (get-buffer-create "*wm-a*"))
      (set-window-dedicated-p right t)
      (unwind-protect
          (cl-letf (((symbol-function 'evil-window-move-far-right)
                     (lambda () (setq called 'far-right)))
                    ((symbol-function 'evil-window-move-far-left)
                     (lambda () (setq called 'far-left))))
            (window-move-right)
            (expect called :to-be 'far-right)
            (expect (window-buffer right) :not :to-be (window-buffer)))
        (set-window-dedicated-p right nil))))

  (it "throws far left when the only neighbors are above/below"
    (let (called)
      (split-window nil nil 'below)
      (cl-letf (((symbol-function 'evil-window-move-far-left)
                 (lambda () (setq called t))))
        (window-move-left))
      (expect called :to-be-truthy)))

  (it "throws to the very top when the only neighbors are left/right"
    (let (called)
      (split-window nil nil 'right)
      (cl-letf (((symbol-function 'evil-window-move-very-top)
                 (lambda () (setq called t))))
        (window-move-up))
      (expect called :to-be-truthy)))

  (it "leaves a fresh scratch behind when a sole window splits"
    (let ((buf-a (get-buffer-create "*wm-a*"))
          (before (selected-window)))
      (set-window-buffer before buf-a)
      (cl-letf (((symbol-function 'get-scratch-buffer-create)
                 (lambda () (get-buffer-create "*wm-scratch*"))))
        (window-move-right))
      (expect (selected-window) :not :to-be before)
      (expect (buffer-name (window-buffer before)) :to-equal "*wm-scratch*")
      (expect (window-buffer) :to-be buf-a))))

;; evil declares these globally; the advice binds them only once evil is loaded
(defvar evil-ex-search-pattern nil)
(defvar evil-ex-search-offset nil)

(defun evil-tests--star (text mark point direction &optional found)
  "Run the visual-star advice over TEXT with the region MARK..POINT.
Return (POINT MARK MARK-ACTIVE SEARCHED), SEARCHED the string the stubbed
search got with the pattern and offset it saw.  FOUND nil fakes a miss."
  (with-temp-buffer
    (insert text)
    (let ((transient-mark-mode t)
          searched)
      (set-mark mark)
      (goto-char point)
      (activate-mark)
      (cl-letf (((symbol-function 'evil-ex-search-full-pattern)
                 (lambda (s count dir)
                   (setq searched (list s evil-ex-search-pattern
                                        evil-ex-search-offset count dir))
                   (and (not (eq found 'miss))
                        (if (eq dir 'forward)
                            (search-forward s nil t count)
                          (search-backward s nil t count))))))
        (evil-ex-visual-star-search-a #'ignore nil direction 1)
        (list (point) (mark t) mark-active searched)))))

(describe "evil-ex-visual-star-search-a"
  (it "selects the next match of the region forward"
    ;; the region covers "fo"; evil's inclusive end adds the last "o"
    (expect (evil-tests--star "foo bar foo bar" 1 3 'forward)
            :to-equal '(9 11 t ("foo" "foo" 0 1 forward))))

  (it "selects the previous match of the region backward"
    (expect (evil-tests--star "foo bar foo bar" 9 11 'backward)
            :to-equal '(3 1 t ("foo" "foo" 0 1 backward))))

  (it "drops the region and stays past it when nothing matches"
    (expect (seq-take (evil-tests--star "foo bar" 1 3 'forward 'miss) 3)
            :to-equal '(4 1 nil)))

  (it "stays at the region start on a backward miss"
    (expect (car (evil-tests--star "xx foo bar" 4 6 'backward 'miss))
            :to-equal 4))

  (it "hands over to evil's own search without a region"
    (let (args)
      (with-temp-buffer
        (let ((transient-mark-mode t))
          (evil-ex-visual-star-search-a
           (lambda (&rest a) (setq args a)) 'unbounded 'forward 2 'sym)))
      (expect args :to-equal '(unbounded forward 2 sym)))))
