;;; tests/dired/subtree-tests.el --- dired/autoload/subtree.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'dired)

;; dired-subtree isn't installed in the batch tier; the fns under test call
;; it at runtime - stub per spec via cl-letf.  Real subtree expand/collapse
;; round-trips (and the treemacs icons advice) are probe territory.

;; treemacs isn't installed either; its macro, as treemacs defines it
(unless (fboundp 'treemacs-with-writable-buffer)
  (defmacro treemacs-with-writable-buffer (&rest body)
    "Run BODY with the buffer writable."
    `(let (buffer-read-only) ,@body)))

(defvar treemacs-icon-dir-closed)
(defvar aw-dispatch-always nil)

(load-module-file "modules/dired/autoload/subtree.el")

(describe "dired-remove-subtree"
  (it "steps into the subtree before removing when point is on its root"
    (let (calls)
      (cl-letf (((symbol-function 'dired-subtree--is-expanded-p)
                 (lambda () t))
                ((symbol-function 'dired-next-line)
                 (lambda (n) (push (cons 'next-line n) calls)))
                ((symbol-function 'dired-subtree-remove)
                 (lambda () (push 'remove calls))))
        (dired-remove-subtree)
        (expect (nreverse calls) :to-equal '((next-line . 1) remove)))))

  (it "removes in place when point is already inside the subtree"
    (let (calls)
      (cl-letf (((symbol-function 'dired-subtree--is-expanded-p)
                 (lambda () nil))
                ((symbol-function 'dired-next-line)
                 (lambda (n) (push (cons 'next-line n) calls)))
                ((symbol-function 'dired-subtree-remove)
                 (lambda () (push 'remove calls))))
        (dired-remove-subtree)
        (expect calls :to-equal '(remove))))))

(describe "buffer-with-dired-item"
  (it "returns nil outside dired buffers"
    (with-temp-buffer
      (expect (buffer-with-dired-item) :to-be nil)))

  (it "returns the buffer visiting the item at point in dired"
    (let ((sentinel (generate-new-buffer " *subtree-item*")))
      (unwind-protect
          (with-temp-buffer
            (setq major-mode 'dired-mode)
            (cl-letf (((symbol-function 'dired-get-file-for-visit)
                       (lambda () "/tmp/some-item"))
                      ((symbol-function 'find-file-noselect)
                       (lambda (file)
                         (expect file :to-equal "/tmp/some-item")
                         sentinel)))
              (expect (buffer-with-dired-item) :to-be sentinel)))
        (kill-buffer sentinel)))))

(describe "dired-open-item-in-split"
  (it "splits via the given fn and shows the item buffer"
    (let ((sentinel (generate-new-buffer " *split-item*"))
          split-called)
      (unwind-protect
          (save-window-excursion
            (cl-letf (((symbol-function 'buffer-with-dired-item)
                       (lambda () sentinel)))
              (dired-open-item-in-split (lambda () (setq split-called t)))
              (expect split-called :to-be-truthy)
              (expect (current-buffer) :to-be sentinel)))
        (kill-buffer sentinel)))))

(defun subtree-tests--down (expanded end-pos)
  "Run `dired-subtree-down-n-open' at 1; subtree ends at END-POS (nil: at point)."
  (let (inserted moved)
    (cl-letf (((symbol-function 'dired-subtree-insert)
               (lambda () (setq inserted t) (goto-char (point-max))))
              ((symbol-function 'dired-subtree--is-expanded-p) (lambda () expanded))
              ((symbol-function 'dired-subtree-end)
               (lambda () (when end-pos (goto-char end-pos)) nil))
              ((symbol-function 'dired-next-line) (lambda (n) (setq moved n))))
      (with-temp-buffer
        (insert "line one\nline two\n")
        (goto-char 1)
        (dired-subtree-down-n-open)
        (list :inserted inserted :point (point) :moved moved)))))

(describe "dired-subtree-down-n-open"
  (it "inserts the subtree, keeping point, and steps into an expanded one"
    (expect (subtree-tests--down t nil)
            :to-equal '(:inserted t :point 1 :moved 1)))

  (it "steps down when a subtree ends below point"
    (expect (plist-get (subtree-tests--down nil 10) :moved) :to-be 1))

  (it "stays put when nothing opened below point"
    (expect (plist-get (subtree-tests--down nil nil) :moved) :to-be nil)))

(describe "dired-ace-action"
  (it "shows the item in the window ace-window picks, always dispatching"
    (let (selected switched-to shown)
      (with-fake-feature 'ace-window
        (cl-letf (((symbol-function 'buffer-with-dired-item) (lambda () 'item-buffer))
                  ((symbol-function 'aw-select)
                   (lambda (arg) (setq selected (list arg aw-dispatch-always)) 'win))
                  ((symbol-function 'aw-switch-to-window)
                   (lambda (w) (setq switched-to w)))
                  ((symbol-function 'switch-to-buffer) (lambda (b) (setq shown b))))
          (dired-ace-action)))
      (expect (list selected switched-to shown)
              :to-equal '((nil t) win item-buffer))))

  (it "demotes an error to a message"
    (let ((debug-on-error nil)
          shown)
      (with-fake-feature 'ace-window
        (cl-letf (((symbol-function 'buffer-with-dired-item) (lambda () 'item-buffer))
                  ((symbol-function 'aw-select) (lambda (_) (error "Boom")))
                  ((symbol-function 'aw-switch-to-window) #'ignore)
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
          (expect (dired-ace-action) :not :to-throw)))
      (expect shown :to-equal "(error Boom)"))))

(defconst subtree-tests--file-gen
  (gen/tuple (gen/elements '("a" "b c" ".h" "v1." "z.txt" "x-y" "two  spaces"))
             gen/boolean)
  "A (NAME DIRP) pair for a file in a generated directory.")

(defun subtree-tests--icon-before (name)
  "Display property of the two characters before NAME at the end of its line."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (concat " " (regexp-quote name) "$") nil t)
      (let ((icon-start (- (match-beginning 0) 1)))
        (list (buffer-substring-no-properties icon-start (1+ (match-beginning 0)))
              (get-text-property icon-start 'display))))))

(defun subtree-tests--icons-twice (name)
  "Texts of a listing holding NAME after one and after two icon runs."
  (let ((dir (file-name-as-directory (file-truename (make-temp-file "subtree-icons" t))))
        (dired-listing-switches "-al")
        (treemacs-icon-dir-closed (propertize "  " 'display "D"))
        buf)
    (unwind-protect
        (progn
          (write-region "x" nil (expand-file-name name dir) nil 'silent)
          (setq buf (dired-noselect dir))
          (with-current-buffer buf
            (let ((ov (make-overlay (point-min) (point-max))))
              (cl-letf (((symbol-function 'dired-subtree--get-ov) (lambda () ov))
                        ((symbol-function 'treemacs-icon-for-file)
                         (lambda (_) (propertize "  " 'display "F"))))
                (goto-char (point-min))
                (treemacs-icons-after-subtree-insert-a)
                (let ((once (buffer-string)))
                  (treemacs-icons-after-subtree-insert-a)
                  (list once (buffer-string)))))))
      (when buf (kill-buffer buf))
      (delete-directory dir t))))

(describe "treemacs-icons-after-subtree-insert-a"
  (it "skips an iconed line whose name holds two spaces"
    (pcase-let ((`(,once ,twice) (subtree-tests--icons-twice "a  b")))
      (expect twice :to-equal once))))

(describe "treemacs-icons-after-subtree-insert-a on generated directories"
  (it "gives each entry under the subtree one icon of its kind"
    (tc/checking "icons" (:num-tests 25 :max-size 8)
        [files (gen/list-distinct subtree-tests--file-gen)]
      (let* ((dir (file-name-as-directory
                   (file-truename (make-temp-file "subtree-icons" t))))
             (files (seq-uniq (mapcar (lambda (f) (append f nil)) files)
                              (lambda (a b) (equal (car a) (car b)))))
             (dired-listing-switches "-al")
             (treemacs-icon-dir-closed (propertize "  " 'display "D"))
             buf)
        (unwind-protect
            (progn
              (dolist (file files)
                (if (cadr file)
                    (make-directory (expand-file-name (car file) dir))
                  (write-region "x" nil (expand-file-name (car file) dir) nil 'silent)))
              (setq buf (dired-noselect dir))
              (with-current-buffer buf
                (let ((ov (make-overlay (point-min) (point-max))))
                  (cl-letf (((symbol-function 'dired-subtree--get-ov) (lambda () ov))
                            ((symbol-function 'treemacs-icon-for-file)
                             (lambda (_) (propertize "  " 'display "F"))))
                    (goto-char (point-min))
                    (treemacs-icons-after-subtree-insert-a)
                    (let ((once (buffer-string)))
                      (dolist (file files)
                        (expect (subtree-tests--icon-before (car file))
                                :to-equal (list "  " (if (cadr file) "D" "F"))))
                      (expect (buffer-modified-p) :to-be nil)
                      (expect buffer-read-only :to-be t)
                      (treemacs-icons-after-subtree-insert-a)
                      (expect (buffer-string) :to-equal once))))))
          (when buf (kill-buffer buf))
          (delete-directory dir t))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
