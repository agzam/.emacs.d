;;; tests/writing/spacehammer-tests.el --- writing/autoload/spacehammer.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/writing/autoload/spacehammer.el")

(describe "spacehammer-edit-with-emacs-h"
  (it "gives the buffer a file name, markdown, the caller's pid and insert state"
    (let ((buf (generate-new-buffer " *spacehammer-edit*"))
          visited calls)
      (unwind-protect
          (cl-letf (((symbol-function 'set-visited-file-name)
                     (lambda (name &rest _) (setq visited name)))
                    ((symbol-function 'markdown-mode)
                     (lambda ()
                       (push 'markdown calls)
                       (kill-local-variable 'spacehammer--caller-pid)))
                    ((symbol-function 'evil-insert-state)
                     (lambda (&rest _) (push (cons 'insert (point)) calls))))
            (with-current-buffer buf
              (insert "hello")
              (goto-char (point-min)))
            (spacehammer-edit-with-emacs-h (buffer-name buf) 42 "Slack")
            (with-current-buffer buf
              (expect visited
                      :to-equal (format "/tmp/%s_42_Slack" (buffer-name buf)))
              (expect (buffer-modified-p) :to-be nil)
              (expect (buffer-local-value 'spacehammer--caller-pid buf) :to-equal 42)
              (expect (point) :to-equal (point-max))
              (expect (reverse calls) :to-equal `(markdown (insert . ,(point-max))))))
        (kill-buffer buf)))))

(describe "spacehammer-before-finish-edit-with-emacs-h"
  (it "marks the buffer unmodified"
    (with-temp-buffer
      (insert "edited")
      (spacehammer-before-finish-edit-with-emacs-h (current-buffer) 42)
      (expect (buffer-modified-p) :to-be nil))))

(defmacro with-fake-screen (frame-x frame-width screen-width &rest body)
  "Stub frame/display geometry around BODY."
  (declare (indent 3))
  `(cl-letf (((symbol-function 'frame-position) (lambda () (cons ,frame-x 0)))
             ((symbol-function 'frame-pixel-width) (lambda () ,frame-width))
             ((symbol-function 'display-pixel-width) (lambda () ,screen-width)))
     ,@body))

(describe "frame-facing-direction"
  (it "faces right when the frame sits on the left half"
    (with-fake-screen 0 800 2000
      (expect (frame-facing-direction) :to-be 'right)))

  (it "faces left when the frame sits on the right half"
    (with-fake-screen 1400 800 2000
      (expect (frame-facing-direction) :to-be 'left)))

  (it "faces right when the frame is centered"
    (with-fake-screen 600 800 2000
      (expect (frame-facing-direction) :to-be 'right)))

  (it "faces away from the half that holds the frame's center"
    ;; a center a pixel or more off the screen's middle is unambiguous
    (tc/checking "facing" (:num-tests 100)
        [x (gen/choose 0 3000) w (gen/choose 1 3000) s (gen/choose 2 6000)]
      (let ((offset (- (+ x (/ w 2.0)) (/ s 2.0))))
        (with-fake-screen x w s
          (cond ((<= 1 offset) (expect (frame-facing-direction) :to-be 'left))
                ((<= offset -1) (expect (frame-facing-direction) :to-be 'right))))))))

(describe "spacehammer-display-edit-buffer"
  (it "injects the facing direction ahead of the caller's alist"
    (let (seen)
      (cl-letf (((symbol-function 'display-buffer-in-quadrant)
                 (lambda (_buf alist) (setq seen alist))))
        (with-fake-screen 1400 800 2000
          (spacehammer-display-edit-buffer (current-buffer) '((window . root))))
        (expect (alist-get 'direction seen) :to-be 'left)
        (expect (alist-get 'window seen) :to-be 'root)))))
;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
