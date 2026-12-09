;;; tests/general/files-tests.el --- general/autoload/files.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/general/autoload/files.el")

(describe "insert-file-path"
  (it "inserts the abbreviated absolute path by default"
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (&rest _) (expand-file-name "some/file.txt" "~"))))
      (with-temp-buffer
        (insert-file-path nil)
        (expect (buffer-string) :to-equal "~/some/file.txt"))))
  (it "inserts a path relative to default-directory with a prefix arg"
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (&rest _)
                 (expand-file-name "sub/file.txt" test-sandbox-dir))))
      (with-temp-buffer
        (setq default-directory test-sandbox-dir)
        (insert-file-path '(4))
        (expect (buffer-string) :to-equal "sub/file.txt")))))

(describe "sudo-file-path"
  (it "wraps a local path in a root TRAMP hop"
    (expect (sudo-file-path "/etc/hosts")
            :to-equal "/sudo:root@localhost:/etc/hosts"))
  (it "chains onto an existing remote hop instead of replacing it"
    (expect (sudo-file-path "/ssh:me@box:/etc/hosts")
            :to-equal "/ssh:me@box|sudo:root@box:/etc/hosts")))

(describe "sudo-find-file"
  (it "opens the named file through the root TRAMP path"
    (let (opened)
      (cl-letf (((symbol-function 'find-file)
                 (lambda (f) (setq opened f))))
        (sudo-find-file "/etc/hosts")
        (expect opened :to-equal "/sudo:root@localhost:/etc/hosts")))))

(describe "sudo-this-file"
  (it "reopens the current file as root"
    (let (opened)
      (cl-letf (((symbol-function 'find-file)
                 (lambda (f) (setq opened f))))
        (with-temp-buffer
          (setq buffer-file-name "/etc/hosts")
          (sudo-this-file))
        (expect opened :to-equal "/sudo:root@localhost:/etc/hosts"))))
  (it "errors when the buffer visits no file"
    (with-temp-buffer
      (expect (sudo-this-file) :to-throw 'user-error))))

(describe "sudo-save-buffer"
  (it "writes to the root TRAMP path and clears the modified flag"
    (let (target)
      (cl-letf (((symbol-function 'write-region)
                 (lambda (_start _end file &rest _) (setq target file)))
                ((symbol-function 'clear-visited-file-modtime) #'ignore))
        (with-temp-buffer
          (setq buffer-file-name "/etc/hosts")
          (insert "edited")
          (sudo-save-buffer)
          (expect target :to-equal "/sudo:root@localhost:/etc/hosts")
          (expect (buffer-modified-p) :to-be nil)))))
  (it "errors when the buffer visits no file"
    (with-temp-buffer
      (expect (sudo-save-buffer) :to-throw 'user-error))))

(describe "insert-file-path prompt"
  (it "asks for the path to insert"
    (let (prompt)
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (p &rest _) (setq prompt p) "/tmp/x")))
        (with-temp-buffer (insert-file-path nil)))
      (expect prompt :to-equal "Insert path: "))))

(describe "sudo-save-buffer on a real file"
  ;; the root TRAMP path is swapped for a temp file, so the real
  ;; write-region runs with the arguments the command gives it
  (it "writes the whole buffer, forgets the old modtime and says so"
    (let* ((dir (file-truename (make-temp-file "sudo-save" t)))
           (file (expand-file-name "visited.txt" dir))
           (target (expand-file-name "as-root.txt" dir))
           (real-write-region (symbol-function 'write-region)))
      (unwind-protect
          (progn
            (with-temp-file file (insert "old"))
            (spy-on 'message)
            (cl-letf (((symbol-function 'write-region)
                       (lambda (start end path &rest rest)
                         (expect path :to-equal (sudo-file-path file))
                         (apply real-write-region start end target rest))))
              (with-temp-buffer
                (setq buffer-file-name file)
                (set-visited-file-modtime)
                (insert "edited text")
                (sudo-save-buffer)
                (expect (visited-file-modtime) :to-equal 0)
                (expect (buffer-modified-p) :to-be nil)
                (setq buffer-file-name nil)))
            (expect (with-temp-buffer (insert-file-contents target) (buffer-string))
                    :to-equal "edited text")
            (expect 'message :to-have-been-called-with
                    "Saved as root: %s" (abbreviate-file-name file)))
        (delete-directory dir t)))))
