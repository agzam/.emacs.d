;;; tests/general/windows-tests.el --- window-layout engine specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)

(require 'test-check)

(load-module-file "modules/general/autoload/windows.el")

(defmacro with-captured-window-messages (var &rest body)
  "Run BODY with `message' collecting its formatted strings into VAR, oldest first."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (setq ,var (append ,var (list (apply #'format fmt args)))))))
       ,@body)))

(defun reset-layout-history ()
  "Start each spec with clean rings and a single window."
  (delete-other-windows)
  (clrhash tab-bar-history-back)
  (clrhash tab-bar-history-forward)
  (setq window-layout--pending nil
        window-layout--last-cmd nil))

(defun windows-tests-show-popup ()
  "Split off a window showing a transient popup buffer; return the window."
  (let ((w (split-window nil nil 'below)))
    (set-window-buffer w (get-buffer-create " *transient*-probe"))
    w))

(defun windows-tests-grid ()
  "Lay the frame out as two columns of two windows; return the windows."
  (let* ((tl (selected-window))
         (tr (split-window-right))
         (bl (split-window tl nil 'below))
         (br (split-window tr nil 'below)))
    (list tl bl tr br)))

(defun windows-tests-edges-sorted-p (norm)
  "Non-nil when NORM's entries run by left edge, then by top edge."
  (seq-every-p (lambda (pair)
                 (pcase-let ((`((,_ ,la ,ta . ,_) (,_ ,lb ,tb . ,_)) pair))
                   (or (< la lb) (and (= la lb) (< ta tb)))))
               (seq-mapn #'list norm (cdr norm))))

(describe "delete-other-windows-horizontally"
  (after-each (delete-other-windows))
  (it "keeps the current column whole and deletes the columns beside it"
    (delete-other-windows)
    (let* ((mid (split-window-right))
           (right (split-window mid nil 'right))
           (mid-low (split-window mid nil 'below)))
      (ignore right)
      (select-window mid)
      (delete-other-windows-horizontally)
      (expect (window-list nil 'nomini) :to-have-same-items-as (list mid mid-low)))))

(describe "toggle-window-divider"
  (it "draws thin dividers while turning the mode off and wide ones while turning it on"
    (let ((toggled nil))
      (cl-letf (((symbol-function 'window-divider-mode)
                 (lambda (arg) (push arg toggled))))
        (expect (let ((window-divider-mode t)
                      (window-divider-default-right-width 0)
                      (window-divider-default-bottom-width 0))
                  (toggle-window-divider)
                  (list window-divider-default-right-width
                        window-divider-default-bottom-width))
                :to-equal '(1 1))
        (expect (let ((window-divider-mode nil)
                      (window-divider-default-right-width 0)
                      (window-divider-default-bottom-width 0))
                  (toggle-window-divider)
                  (list window-divider-default-right-width
                        window-divider-default-bottom-width))
                :to-equal '(6 6)))
      (expect toggled :to-equal '(toggle toggle)))))

(describe "scroll-line-down-other-window / scroll-line-up-other-window"
  (after-each (delete-other-windows))
  (it "runs the line scroll key's command in the other window, with the count"
    (delete-other-windows)
    (let ((other (split-window))
          (calls nil))
      (cl-letf (((symbol-function 'doom-lookup-key)
                 (lambda (key)
                   (lambda (count) (push (list key (selected-window) count) calls)))))
        (scroll-line-down-other-window 3)
        (scroll-line-up-other-window))
      (expect (reverse calls)
              :to-equal `((,(kbd "C-e") ,other 3) (,(kbd "C-y") ,other nil))))))

(describe "window-layout--transient-buffer-p"
  (it "spots transient popup buffers by name"
    (with-current-buffer (get-buffer-create " *transient*-probe")
      (expect (window-layout--transient-buffer-p (current-buffer))
              :to-be-truthy)
      (kill-buffer))
    (with-temp-buffer
      (expect (window-layout--transient-buffer-p (current-buffer))
              :to-be nil))))

(describe "window-layout--norm"
  (before-each (reset-layout-history))
  (after-each (delete-other-windows))
  (it "gives equal fingerprints for unchanged layouts"
    (expect (window-layout--norm) :to-equal (window-layout--norm)))
  (it "changes the fingerprint when the layout changes"
    (let ((before (window-layout--norm)))
      (split-window)
      (expect (window-layout--norm) :not :to-equal before)))
  (it "leaves transient's popup out"
    (windows-tests-show-popup)
    (expect (mapcar #'car (window-layout--norm)) :to-equal (list (window-buffer))))
  (it "lists the windows by column, then top to bottom"
    (let ((grid (windows-tests-grid)))
      (expect (mapcar #'cdr (window-layout--norm))
              :to-equal (pcase-let ((`(,dx ,dy . ,_) (window-edges (frame-root-window))))
                          (mapcar (lambda (w) (cl-mapcar #'- (window-edges w) (list dx dy dx dy)))
                                  grid)))
      (expect (windows-tests-edges-sorted-p (window-layout--norm)) :to-be t)))
  (it "does not depend on the order windows are listed in"
    (windows-tests-grid)
    (split-window-right)
    (let* ((real (window-layout--norm))
           (windows (window-list nil 'nomini))
           (orig-window-list (symbol-function 'window-list)))
      (expect (windows-tests-edges-sorted-p real) :to-be t)
      (tc/checking "norm ignores window order" (:num-tests 50 :max-size 20)
          [keys (gen/vector (gen/choose 0 1000) (length windows))]
        (let ((shuffled (mapcar #'cdr (sort (cl-mapcar #'cons (append keys nil) windows)
                                            (lambda (a b) (< (car a) (car b)))))))
          (cl-letf (((symbol-function 'window-list)
                     (lambda (&rest args)
                       (if (equal args '(nil nomini)) shuffled
                         (apply orig-window-list args)))))
            (expect (window-layout--norm) :to-equal real))))))
  (it "measures edges from the root window, wherever the frame puts it"
    (windows-tests-grid)
    (let ((real (window-layout--norm))
          (orig-edges (symbol-function 'window-edges)))
      (tc/checking "norm ignores frame chrome" (:num-tests 50 :max-size 20)
          [dx (gen/choose 1 40)
           dy (gen/choose 1 40)]
        (cl-letf (((symbol-function 'window-edges)
                   (lambda (&rest args)
                     (cl-mapcar #'+ (apply orig-edges args) (list dx dy dx dy)))))
          (expect (window-layout--norm) :to-equal real))))))

(describe "window-layout--transient-live-p"
  (before-each (reset-layout-history))
  (after-each (delete-other-windows))
  (it "answers t while a popup window is live among others"
    (windows-tests-show-popup)
    (expect (window-layout--transient-live-p) :to-be t))
  (it "answers nil without one"
    (split-window)
    (expect (window-layout--transient-live-p) :to-be nil)))

(describe "window-layout--entry"
  (it "snapshots a stock-compatible entry with a fingerprint"
    (let ((entry (window-layout--entry)))
      (expect (window-configuration-p (alist-get 'wc entry)) :to-be-truthy)
      (expect (alist-get 'norm entry) :to-equal (window-layout--norm)))))

(describe "window-undo / window-redo"
  (before-each (reset-layout-history))
  (after-each (delete-other-windows))
  (it "round-trips one recorded layout step"
    ;; bracket a layout-changing command manually, as the hooks would
    (window-layout--pre-change)
    (split-window)
    (let ((this-command 'probe-split))
      (window-layout--record))
    (expect (length (gethash (selected-frame) tab-bar-history-back))
            :to-equal 1)
    (window-undo)
    (expect (length (window-list nil 'nomini)) :to-equal 1)
    (window-redo)
    (expect (length (window-list nil 'nomini)) :to-equal 2))
  (it "collapses consecutive changes by the same command into one step"
    (window-layout--pre-change)
    (split-window)
    (let ((this-command 'probe-split))
      (window-layout--record))
    (window-layout--pre-change)
    (split-window)
    (let ((this-command 'probe-split))
      (window-layout--record))
    (expect (length (gethash (selected-frame) tab-bar-history-back))
            :to-equal 1))
  (it "does nothing at the ring boundary"
    (window-undo)
    (expect (length (window-list nil 'nomini)) :to-equal 1)
    (expect (gethash (selected-frame) tab-bar-history-back) :to-be nil)))

(defun windows-tests-record (command)
  "Close the bracket as `post-command-hook' would after COMMAND."
  (let ((this-command command))
    (window-layout--record)))

(defun windows-tests-back ()
  "This frame's undo ring."
  (gethash (selected-frame) tab-bar-history-back))

(defun windows-tests-forward ()
  "This frame's redo ring."
  (gethash (selected-frame) tab-bar-history-forward))

(describe "window-layout--record"
  (before-each (reset-layout-history))
  (after-each (delete-other-windows))
  (it "records nothing and keeps the collapse chain without a bracket"
    (setq window-layout--last-cmd 'old)
    (split-window)
    (windows-tests-record 'probe)
    (expect (windows-tests-back) :to-be nil)
    (expect window-layout--last-cmd :to-be 'old))
  (it "never records across tabs, and breaks the collapse chain"
    (setq window-layout--last-cmd 'old)
    (window-layout--pre-change)
    (setf (nth 1 window-layout--pending) 99)
    (split-window)
    (windows-tests-record 'probe)
    (expect (windows-tests-back) :to-be nil)
    (expect window-layout--last-cmd :to-be nil)
    (expect window-layout--pending :to-be nil))
  (it "never records the resize a transient popup causes"
    (setq window-layout--last-cmd 'old)
    (window-layout--pre-change)
    (windows-tests-show-popup)
    (windows-tests-record 'probe)
    (expect (windows-tests-back) :to-be nil)
    (expect window-layout--last-cmd :to-be nil))
  (it "records nothing when the layout stayed the same"
    (setq window-layout--last-cmd 'old)
    (window-layout--pre-change)
    (windows-tests-record 'probe)
    (expect (windows-tests-back) :to-be nil)
    (expect window-layout--last-cmd :to-be 'old)
    (expect window-layout--pending :to-be nil))
  (it "skips a step equal to the newest one, yet clears the redo ring"
    (puthash (selected-frame) (list (window-layout--entry)) tab-bar-history-back)
    (puthash (selected-frame) (list (window-layout--entry)) tab-bar-history-forward)
    (window-layout--pre-change)
    (split-window)
    (windows-tests-record 'probe)
    (expect (length (windows-tests-back)) :to-equal 1)
    (expect (windows-tests-forward) :to-be nil)
    (expect window-layout--last-cmd :to-be 'probe)))

(describe "window-layout--apply"
  (before-each (reset-layout-history))
  (after-each (delete-other-windows))
  (it "keeps each buffer's current point and moves every window to it"
    (let ((main (generate-new-buffer "apply-probe-main"))
          (side (generate-new-buffer "apply-probe-side")))
      (unwind-protect
          (let ((side-window (split-window)))
            (dolist (b (list main side))
              (with-current-buffer b (insert (make-string 100 ?x))))
            (set-window-buffer (selected-window) main)
            (set-window-buffer side-window side)
            (set-buffer main)
            (set-window-point (selected-window) 10)
            (goto-char 10)
            (set-window-point side-window 5)
            (let ((entry (window-layout--entry)))
              (set-window-point (selected-window) 50)
              (goto-char 50)
              (set-window-point side-window 40)
              (with-current-buffer side (goto-char 40))
              (delete-other-windows)
              ;; another current buffer makes the restore rewind main's point
              (set-buffer side)
              (window-layout--apply entry))
            (expect (with-current-buffer main (point)) :to-equal 50)
            (expect (window-point (get-buffer-window main)) :to-equal 50)
            (expect (window-point (get-buffer-window side)) :to-equal 40))
        (delete-other-windows)
        (kill-buffer main)
        (kill-buffer side))))
  (it "drops a popup the snapshot holds unless a transient is active"
    (windows-tests-show-popup)
    (let ((entry (window-layout--entry)))
      (delete-other-windows)
      (dlet ((transient--prefix nil))
        (window-layout--apply entry))
      (expect (window-layout--transient-live-p) :to-be nil)
      (delete-other-windows)
      (dlet ((transient--prefix 'active))
        (window-layout--apply entry))
      (expect (window-layout--transient-live-p) :to-be t))))

(describe "window-layout--jump"
  (before-each (reset-layout-history))
  (after-each (delete-other-windows))
  (it "skips entries that look like the current layout"
    (split-window)
    (let ((split (window-layout--entry)))
      (delete-other-windows)
      (puthash (selected-frame) (list (window-layout--entry) split) tab-bar-history-back)
      (let ((tab-bar-history-omit nil))
        (with-captured-window-messages messages
          (window-undo)
          (expect messages :to-equal '("Window layout: 0 back, 1 forward")))
        (expect tab-bar-history-omit :to-be t))
      (expect (length (window-list nil 'nomini)) :to-equal 2)
      (expect (windows-tests-back) :to-be nil)
      (expect (length (windows-tests-forward)) :to-equal 1)))
  (it "says so and empties a ring that only holds the current layout"
    (puthash (selected-frame) (list (window-layout--entry)) tab-bar-history-back)
    (with-captured-window-messages messages
      (window-undo)
      (window-redo)
      (expect messages :to-equal '("No earlier window layout" "No further window layout")))
    (expect (windows-tests-back) :to-be nil)
    (expect (length (window-list nil 'nomini)) :to-equal 1)))

(describe "window-cleanup"
  (after-each (delete-other-windows))
  (it "leaves one window per buffer"
    (delete-other-windows)
    (let ((b1 (generate-new-buffer "cleanup-probe-1"))
          (b2 (generate-new-buffer "cleanup-probe-2")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) b1)
            (set-window-buffer (split-window) b1)
            (set-window-buffer (split-window) b2)
            (window-cleanup)
            (let ((showing-b1
                   (seq-count (lambda (w) (eq (window-buffer w) b1))
                              (window-list nil 'nomini))))
              (expect showing-b1 :to-equal 1)
              (expect (length (window-list nil 'nomini)) :to-equal 2)))
        (delete-other-windows)
        (kill-buffer b1)
        (kill-buffer b2))))
  (it "rebalances only after deleting something"
    (delete-other-windows)
    (spy-on 'balance-windows-area)
    (let ((b1 (generate-new-buffer "cleanup-probe-1"))
          (b2 (generate-new-buffer "cleanup-probe-2")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) b1)
            (set-window-buffer (split-window) b2)
            (window-cleanup)
            (expect 'balance-windows-area :not :to-have-been-called)
            (set-window-buffer (split-window) b2)
            (window-cleanup)
            (expect 'balance-windows-area :to-have-been-called-times 1))
        (delete-other-windows)
        (kill-buffer b1)
        (kill-buffer b2)))))

(describe "keymap-selects-windows-p"
  (it "accepts a keymap binding a winum selector directly"
    (let ((map (make-sparse-keymap)))
      (define-key map "1" 'winum-select-window-1)
      (expect (keymap-selects-windows-p map) :to-be-truthy)))
  (it "accepts a selector bound with a which-key label"
    (let ((map (make-sparse-keymap)))
      (define-key map "2" '("two" . winum-select-window-2))
      (expect (keymap-selects-windows-p map) :to-be-truthy)))
  (it "accepts the composed keymap a leader key resolves to"
    ;; `key-binding' of SPC returns (keymap doom/leader doom/leader)
    (let ((map (make-sparse-keymap)))
      (define-key map "1" 'winum-select-window-1)
      (fset 'window-numbers-probe-map map)
      (unwind-protect
          (expect (keymap-selects-windows-p
                   (make-composed-keymap '(window-numbers-probe-map
                                           window-numbers-probe-map)))
                  :to-be-truthy)
        (fmakunbound 'window-numbers-probe-map))))
  (it "rejects a selector that sits under a nested prefix only"
    (let ((map (make-sparse-keymap))
          (sub (make-sparse-keymap)))
      (define-key sub "1" 'winum-select-window-1)
      (define-key map "w" sub)
      (define-key map "f" 'find-file)
      (expect (keymap-selects-windows-p map) :to-be nil)))
  (it "rejects anything that is not a keymap"
    (expect (keymap-selects-windows-p nil) :to-be nil)
    (expect (keymap-selects-windows-p 'find-file) :to-be nil)))

(defvar window-numbers-tests--shown nil
  "Calls to the stubbed `posframe-show', newest first.")

(defvar window-numbers-tests--hidden nil
  "Buffers passed to the stubbed `posframe-hide', newest first.")

(defun window-numbers-tests--run (numbers workable fn)
  "Call FN with winum reporting NUMBERS and posframe stubbed.
NUMBERS is an alist of (WINDOW . N); WORKABLE is what
`posframe-workable-p' answers."
  (setq window-numbers-tests--shown nil
        window-numbers-tests--hidden nil)
  (with-fake-feature 'ace-window
    (cl-letf (((symbol-function 'winum-get-number)
               (lambda (&optional w) (alist-get (or w (selected-window)) numbers)))
              ((symbol-function 'posframe-workable-p) (lambda () workable))
              ((symbol-function 'posframe-show)
               (lambda (buf &rest args)
                 (push (list buf (selected-window) (plist-get args :string)
                             (plist-get args :poshandler))
                       window-numbers-tests--shown)))
              ((symbol-function 'posframe-hide)
               (lambda (buf) (push buf window-numbers-tests--hidden))))
      (funcall fn))))

(defun reset-window-numbers ()
  "Start and end each spec with one window and no labels."
  (delete-other-windows)
  (setq window-number-labels nil)
  (remove-hook 'pre-command-hook #'hide-window-numbers))

(describe "show-window-numbers"
  (before-all (make-face 'aw-leading-char-face))
  (before-each (reset-window-numbers))
  (after-each (reset-window-numbers))

  (it "puts each window's number over that window, top left"
    (let* ((w1 (selected-window))
           (w2 (split-window-right)))
      (window-numbers-tests--run `((,w1 . 1) (,w2 . 2)) t #'show-window-numbers)
      (expect (reverse window-numbers-tests--shown)
              :to-equal
              `((" *window-number-1*" ,w1 "1" posframe-poshandler-window-top-left-corner)
                (" *window-number-2*" ,w2 "2" posframe-poshandler-window-top-left-corner)))
      ;; global: the next command may run in any buffer
      (expect (memq #'hide-window-numbers (default-value 'pre-command-hook))
              :to-be-truthy)))

  (it "leaves the windows winum does not number alone"
    (let* ((w1 (selected-window))
           (w2 (split-window-right)))
      (split-window w2 nil 'below)
      (window-numbers-tests--run `((,w1 . 1) (,w2 . 2)) t #'show-window-numbers)
      (expect (mapcar #'caddr window-numbers-tests--shown)
              :to-have-same-items-as '("1" "2"))))

  (it "draws nothing for a lone window"
    (window-numbers-tests--run `((,(selected-window) . 1)) t #'show-window-numbers)
    (expect window-numbers-tests--shown :to-be nil)
    (expect (memq #'hide-window-numbers (default-value 'pre-command-hook))
            :to-be nil))

  (it "draws nothing where posframe cannot"
    (let* ((w1 (selected-window))
           (w2 (split-window-right)))
      (window-numbers-tests--run `((,w1 . 1) (,w2 . 2)) nil #'show-window-numbers)
      (expect window-numbers-tests--shown :to-be nil)))

  (it "loads ace-window for its label face and draws in the face's color"
    (let* ((dir (make-temp-file "ace-window-probe" t))
           (load-path (cons dir load-path))
           (parent (make-face 'window-numbers-tests-parent))
           (colors nil)
           (w1 (selected-window))
           (w2 (split-window-right)))
      (with-temp-file (expand-file-name "ace-window.el" dir)
        (insert "(set-face-attribute 'aw-leading-char-face (selected-frame)"
                " :inherit 'window-numbers-tests-parent)\n(provide 'ace-window)\n"))
      (set-face-attribute parent (selected-frame) :foreground "red")
      (unwind-protect
          (cl-letf (((symbol-function 'winum-get-number)
                     (lambda (&optional w) (alist-get w `((,w1 . 1) (,w2 . 2)))))
                    ((symbol-function 'posframe-workable-p) (lambda () t))
                    ((symbol-function 'posframe-show)
                     (lambda (_buf &rest args)
                       (push (plist-get args :foreground-color) colors))))
            (show-window-numbers)
            (expect colors :to-equal '("red" "red")))
        (setq features (delq 'ace-window features))
        (set-face-attribute 'aw-leading-char-face (selected-frame) :inherit 'unspecified)
        (delete-directory dir t))))

  (it "leaves labels already on display alone"
    (let* ((w1 (selected-window))
           (w2 (split-window-right)))
      (window-numbers-tests--run `((,w1 . 1) (,w2 . 2)) t
                                 (lambda () (show-window-numbers) (show-window-numbers)))
      (expect (length window-numbers-tests--shown) :to-equal 2))))

(describe "hide-window-numbers"
  (before-all (make-face 'aw-leading-char-face))
  (before-each (reset-window-numbers))
  (after-each (reset-window-numbers))

  (it "takes the labels down at the next command, once"
    ;; a buffer without a local `pre-command-hook', so the let binds the global
    (with-temp-buffer
      (let* ((w1 (selected-window))
             (w2 (split-window-right))
             (pre-command-hook nil))
        (window-numbers-tests--run `((,w1 . 1) (,w2 . 2)) t
                                   (lambda ()
                                     (show-window-numbers)
                                     (run-hooks 'pre-command-hook)))
        (expect window-numbers-tests--hidden
                :to-have-same-items-as '(" *window-number-1*" " *window-number-2*"))
        (expect window-number-labels :to-be nil)
        (expect pre-command-hook :to-be nil)))))

(describe "which-key-window-numbers-a"
  :var (calls)
  (before-each
    (setq calls nil)
    (spy-on 'show-window-numbers :and-call-fake (lambda () (push 'show calls)))
    (spy-on 'hide-window-numbers :and-call-fake (lambda () (push 'hide calls))))

  (it "numbers the windows only under a prefix that binds winum selectors"
    (with-temp-buffer
      (let ((map (make-sparse-keymap))
            (windows (make-sparse-keymap))
            (files (make-sparse-keymap)))
        (define-key windows "1" 'winum-select-window-1)
        (define-key files "f" 'find-file)
        (define-key map (kbd "C-c w") windows)
        (define-key map (kbd "C-c f") files)
        (use-local-map map)
        (which-key-window-numbers-a (kbd "C-c w"))
        (which-key-window-numbers-a (kbd "C-c f"))
        ;; which-key's own keymap views pass no prefix
        (which-key-window-numbers-a nil windows)
        (expect (reverse calls) :to-equal '(show hide hide))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
