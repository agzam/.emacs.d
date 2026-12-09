;;; tests/general/yank-path-tests.el --- general/autoload/yank-path.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'dired)
(require 'test-check)

(load-module-file "modules/general/autoload/yank-path.el")

(defmacro with-yank-path-messages (var &rest body)
  "Run BODY with `message' collecting its formatted strings into VAR, oldest first."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (when fmt
                    (setq ,var (append ,var (list (apply #'format fmt args))))))))
       ,@body)))

(defmacro with-yank-path-file (var &rest body)
  "Run BODY with VAR naming a ten-line temp file, deleted after."
  (declare (indent 1))
  ;; truename: doom-defaults, loaded by other suites, sets
  ;; `find-file-visit-truename', and macOS temp dirs sit behind symlinks
  `(let ((vc-handled-backends nil)
         (,var (file-truename
                (make-temp-file "yank-path-probe" nil nil
                                (mapconcat (lambda (n) (format "line%d\n" n))
                                           (number-sequence 1 10) "")))))
     (unwind-protect (progn ,@body)
       (when-let* ((buffer (get-file-buffer ,var))) (kill-buffer buffer))
       (delete-file ,var))))

(describe "yank-path--position-suffix"
  (it "returns :LINE outside a region"
    (with-temp-buffer
      (insert "one\ntwo\nthree")
      (goto-char (point-min))
      (forward-line 1)
      (expect (yank-path--position-suffix) :to-equal ":2")))
  (it "returns :START-END for an active region"
    (with-temp-buffer
      (let ((transient-mark-mode t))
        (insert "one\ntwo\nthree\nfour")
        (goto-char (point-min))
        (push-mark (point) t t)
        (goto-char (point-max))
        (expect (yank-path--position-suffix) :to-equal ":1-4"))))
  (it "names the lines point and the region sit on"
    (tc/checking "position suffix" (:num-tests 100 :max-size 20)
        [lines (gen/choose 1 20)
         a gen/nat
         b gen/nat
         region gen/boolean]
      (with-temp-buffer
        (let ((transient-mark-mode t))
          (dotimes (_ lines) (insert "text\n"))
          (let ((p (1+ (mod a (point-max))))
                (q (1+ (mod b (point-max)))))
            (cl-flet ((line (pos) (1+ (seq-count (lambda (c) (eq c ?\n))
                                                 (buffer-substring 1 pos)))))
              (goto-char p)
              (if (and region (/= p q))
                  (progn (push-mark q t t)
                         (expect (yank-path--position-suffix)
                                 :to-equal (format ":%d-%d" (line (min p q)) (line (max p q)))))
                (deactivate-mark)
                (expect (yank-path--position-suffix)
                        :to-equal (format ":%d" (line p)))))))))))

(describe "yank-path--path-at-point"
  (it "resolves a PATH:LINE-LINE spec under point"
    (let ((f (make-temp-file "yank-path-probe")))
      (unwind-protect
          (with-temp-buffer
            (insert (format "see %s:12-15 here" f))
            (goto-char (+ (point-min) 6))
            (expect (yank-path--path-at-point) :to-equal (list f 12 15)))
        (delete-file f))))
  (it "returns nil instead of guessing when the path does not resolve"
    (with-temp-buffer
      (insert "see /definitely/not/a/real/file:12 here")
      (goto-char (+ (point-min) 6))
      (expect (yank-path--path-at-point) :to-be nil)))
  (it "resolves the spec from anywhere in it, edges included"
    (let ((f (make-temp-file "yank-path-probe")))
      (unwind-protect
          (cl-letf (((symbol-function 'ffap-file-at-point) #'ignore))
            (tc/checking "spec under point" (:num-tests 100 :max-size 20)
                [before (gen/not-empty gen/string-alphanumeric)
                 after (gen/not-empty gen/string-alphanumeric)
                 start (gen/choose 1 999)
                 end (gen/one-of [(gen/return nil) (gen/choose 1 999)])
                 offset gen/nat]
              (let ((spec (format "%s:%d%s" f start (if end (format "-%d" end) ""))))
                (with-temp-buffer
                  (insert before " " spec " " after)
                  (goto-char (+ 2 (length before) (mod offset (1+ (length spec)))))
                  (expect (yank-path--path-at-point) :to-equal (list f start end))
                  (goto-char (point-min))
                  (expect (yank-path--path-at-point) :to-be nil)))))
        (delete-file f))))
  (it "resolves the spec with point on its first char, on its line number, and right after it"
    (let ((f (make-temp-file "yank-path-probe")))
      (unwind-protect
          (with-temp-buffer
            (insert (format "see %s:12 here" f))
            (dolist (pos (list 5 (+ 6 (length f)) (+ 8 (length f))))
              (goto-char pos)
              (expect (yank-path--path-at-point) :to-equal (list f 12 nil))))
        (delete-file f))))
  (it "does not fall back to ffap when a spec covers point but its path is gone"
    (let ((f (make-temp-file "yank-path-probe")))
      (unwind-protect
          (cl-letf (((symbol-function 'ffap-file-at-point) (lambda () f)))
            (with-temp-buffer
              (insert "see /definitely/not/a/real/file:12 here")
              (goto-char 6)
              (expect (yank-path--path-at-point) :to-be nil)))
        (delete-file f))))
  (it "falls back to the ffap file, without lines, when no spec covers point"
    (let ((f (make-temp-file "yank-path-probe")))
      (unwind-protect
          (cl-letf (((symbol-function 'ffap-file-at-point) (lambda () f)))
            (with-temp-buffer
              (insert "see some file")
              (goto-char 6)
              (expect (yank-path--path-at-point) :to-equal (list f nil nil))))
        (delete-file f)))))

(describe "yank-path--open-other-window"
  (after-each (delete-other-windows))
  (it "selects the line range as the region"
    (with-yank-path-file f
      (let ((transient-mark-mode t))
        (with-yank-path-messages messages
          (yank-path--open-other-window (list f 3 5))
          (expect messages :to-equal (list "Mark set" (format "Opened: %s:3-5" f))))
        (expect (buffer-file-name) :to-equal f)
        (expect (length (window-list nil 'nomini)) :to-equal 2)
        (expect (point) :to-equal (save-excursion (goto-char (point-min))
                                                  (forward-line 2) (point)))
        (expect (buffer-substring (point) (mark)) :to-equal "line3\nline4\nline5")
        (expect mark-active :to-be t))))
  (it "jumps to a single line without a region"
    (with-yank-path-file f
      (let ((transient-mark-mode t))
        (with-yank-path-messages messages
          (yank-path--open-other-window (list f 4 nil))
          (expect messages :to-equal (list (format "Opened: %s:4" f))))
        (expect (line-number-at-pos) :to-equal 4)
        (expect (bolp) :to-be t)
        (expect mark-active :to-be nil))))
  (it "counts lines from the top in a buffer already open elsewhere"
    (with-yank-path-file f
      (with-current-buffer (find-file-noselect f)
        (goto-char (point-max)))
      (with-yank-path-messages _
        (yank-path--open-other-window (list f 3 nil)))
      (expect (line-number-at-pos) :to-equal 3)))
  (it "opens a bare path where the buffer was"
    (with-yank-path-file f
      (with-yank-path-messages messages
        (yank-path--open-other-window (list f nil nil))
        (expect messages :to-equal (list (format "Opened: %s" f))))
      (expect (buffer-file-name) :to-equal f))))

(describe "yank-path--do-yank"
  (it "yanks the file path with the line, relative to the root when given"
    (with-temp-buffer
      (insert "one\ntwo\n")
      (setq buffer-file-name "/tmp/proj/sub/file.el")
      (goto-char 5)
      (let ((kill-ring nil))
        (with-yank-path-messages messages
          (yank-path--do-yank "/tmp/proj/")
          (yank-path--do-yank nil)
          (expect messages :to-equal '("Copied path: sub/file.el:2"
                                       "Copied path: /tmp/proj/sub/file.el:2")))
        (expect kill-ring :to-equal '("/tmp/proj/sub/file.el:2" "sub/file.el:2")))
      (setq buffer-file-name nil)))
  (it "falls back to the buffer's directory listing"
    (with-temp-buffer
      (setq-local list-buffers-directory "/tmp/proj/dir/")
      (let ((kill-ring nil))
        (with-yank-path-messages _
          (yank-path--do-yank "/tmp/proj/"))
        (expect kill-ring :to-equal '("dir/:1")))))
  (it "refuses a buffer with no file behind it"
    (with-temp-buffer
      (expect (yank-path--do-yank nil) :to-throw 'error)))
  (it "yanks the dired item at point, or the directory off an item"
    (let* ((dir (file-name-as-directory (file-truename (make-temp-file "yank-path-dir" t))))
           (file (expand-file-name "item.txt" dir)))
      (write-region "" nil file)
      (unwind-protect
          (with-current-buffer (dired-noselect dir)
            (let ((kill-ring nil))
              (with-yank-path-messages messages
                (dired-goto-file file)
                (yank-path--do-yank nil)
                (yank-path--do-yank dir)
                (goto-char (point-min))
                (yank-path--do-yank nil)
                (expect messages :to-equal
                        (list (concat "Copied path: " (abbreviate-file-name file))
                              "Copied path: item.txt"
                              (concat "Copied path: " (abbreviate-file-name dir)))))
              (expect (length kill-ring) :to-equal 3))
            (kill-buffer))
        (delete-directory dir t)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
