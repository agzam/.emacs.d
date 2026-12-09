;;; tests/shell/eshell-tests.el --- shell/autoload/eshell.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'esh-mode)
(require 'cl-lib)
(require 'test-check)

(load-module-file "modules/shell/autoload/eshell.el")

(describe "eshell/b"
  :var (buf)
  (before-each
    (setq buf (generate-new-buffer "eshell-b-target"))
    (with-current-buffer buf (insert "buffer payload")))
  (after-each
    (kill-buffer buf))

  (it "returns contents of the buffer matching a regexp"
    (expect (eshell/b "eshell-b-target") :to-equal "buffer payload"))

  (it "accepts a buffer object"
    (expect (eshell/b buf) :to-equal "buffer payload"))

  (it "returns nil when nothing matches"
    (expect (eshell/b "no-such-buffer-anywhere") :to-be nil)))

(describe "fontify helpers"
  (it "eshell-buffer-contents returns the buffer text"
    (with-temp-buffer
      (insert "text here")
      (expect (substring-no-properties
               (eshell-buffer-contents (current-buffer)))
              :to-equal "text here")))

  (it "eshell-file-contents reads a file and cleans up its buffer"
    ;; file-truename: the vendored Doom defaults set find-file-visit-truename,
    ;; and macOS $TMPDIR sits behind the /var -> /private/var symlink.
    (let ((f (file-truename
              (make-temp-file "eshell-contents" nil ".txt" "file payload"))))
      (unwind-protect
          (progn
            (expect (substring-no-properties (eshell-file-contents f))
                    :to-equal "file payload")
            (expect (get-file-buffer f) :to-be nil))
        (delete-file f))))

  (it "eshell-file-contents leaves pre-existing buffers alive"
    (let* ((f (file-truename
               (make-temp-file "eshell-contents" nil ".txt" "file payload")))
           (buf (find-file-noselect f)))
      (unwind-protect
          (progn
            (expect (substring-no-properties (eshell-file-contents f))
                    :to-equal "file payload")
            (expect (buffer-live-p buf) :to-be-truthy))
        (kill-buffer buf)
        (delete-file f)))))

(describe "eshell-clear-buffer"
  (it "clears scrollback then resends input"
    (spy-on 'eshell/clear-scrollback)
    (spy-on 'eshell-send-input)
    (eshell-clear-buffer)
    (expect 'eshell/clear-scrollback :to-have-been-called)
    (expect 'eshell-send-input :to-have-been-called)))

(describe "eshell-buffer-contents fontification"
  (it "fontifies every line of the buffer"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun foo () nil)\n;; tail")
      (let ((text (eshell-buffer-contents (current-buffer))))
        (expect (get-text-property 8 'face text) :to-be 'font-lock-function-name-face)
        (expect (get-text-property (1- (length text)) 'face text)
                :to-be 'font-lock-comment-face)))))

(describe "eshell-file-contents visiting"
  :var (file seen)
  (before-each
    (setq file (file-truename (make-temp-file "eshell-contents" nil ".txt" "x"))
          seen nil)
    (let ((real (symbol-function 'find-file-noselect)))
      (spy-on 'find-file-noselect :and-call-fake
              (lambda (&rest args)
                (setq seen (list inhibit-message non-essential
                                 enable-dir-local-variables enable-local-variables))
                (apply real args)))))
  (after-each (delete-file file))

  (it "visits quietly, without dir-locals and with only safe local variables"
    (let ((enable-local-variables t))
      (eshell-file-contents file))
    (expect seen :to-equal '(t t nil :safe)))

  (it "keeps local variables off when they are off"
    (let ((enable-local-variables nil))
      (eshell-file-contents file))
    (expect (nth 3 seen) :to-be nil)))

(describe "eshell/hat"
  (it "prints each file's contents in order"
    (let (printed)
      (spy-on 'eshell-file-contents :and-call-fake (lambda (f) (concat "<" f ">")))
      (spy-on 'eshell-print :and-call-fake (lambda (s) (push s printed)))
      (eshell/hat "a" "b")
      (expect (reverse printed) :to-equal '("<a>" "<b>")))))

(describe "eshell/z"
  (it "cds into the directory zoxide picks for the regexp"
    (spy-on 'consult-zoxide-read :and-return-value "/picked/")
    (spy-on 'eshell/cd)
    (eshell/z "proj")
    (expect 'consult-zoxide-read :to-have-been-called-with "proj")
    (expect 'eshell/cd :to-have-been-called-with "/picked/")))

(describe "eshell-here"
  (it "opens a new eshell at the project root in the current window"
    (let ((buf (generate-new-buffer " *eshell-here*")) dir)
      (unwind-protect
          (progn
            (spy-on 'project-current :and-return-value '(transient . "/proj/"))
            (spy-on 'project-root :and-return-value "/proj/")
            (spy-on 'eshell :and-call-fake
                    (lambda (&optional _arg) (setq dir default-directory) buf))
            (spy-on 'switch-to-buffer)
            (eshell-here)
            (expect 'eshell :to-have-been-called-with t)
            (expect dir :to-equal "/proj/")
            (expect 'switch-to-buffer :to-have-been-called-with buf))
        (kill-buffer buf)))))

(describe "eshell-export-output"
  :var (export font-locked)
  (before-each
    (setq export nil font-locked nil)
    ;; batch Emacs refuses to turn font-lock-mode on, so record the call
    (spy-on 'font-lock-mode :and-call-fake
            (lambda (&rest _) (setq font-locked (current-buffer))))
    (spy-on 'pop-to-buffer :and-call-fake (lambda (b &rest _) (setq export b))))
  (after-each
    (when (buffer-live-p export) (kill-buffer export)))

  (cl-flet ((run (arg)
              (with-temp-buffer
                ;; prompt "~ λ ", input "ls" at 5, output from 8 to 20
                (insert "~ λ ls\nfile1\nfile2\n~ λ ")
                (let ((end (copy-marker 20)))
                  (cl-letf (((symbol-function 'eshell-beginning-of-input) (lambda () 5))
                            ((symbol-function 'eshell-beginning-of-output) (lambda () 8))
                            ((symbol-function 'eshell-end-of-output)
                             (lambda () (marker-position end))))
                    (eshell-export-output arg)))
                (list (buffer-string) (point) (point-max)))))
    (it "moves the last output into a buffer named after the input"
      (pcase-let ((`(,text ,pt ,max) (run nil)))
        (expect (buffer-name export) :to-equal "*eshell export: ls*")
        (expect (with-current-buffer export (buffer-string)) :to-equal "file1\nfile2\n")
        (expect (with-current-buffer export (point)) :to-equal 1)
        (expect font-locked :to-be export)
        (expect text :to-equal
                (format "~ λ ls\nExported to %S\n~ λ " export))
        (expect pt :to-equal max)))

    (it "copies the prompt input too with a prefix argument"
      (run t)
      (expect (with-current-buffer export (buffer-string))
              :to-equal "ls\nfile1\nfile2\n"))))

(describe "eshell-send-detached-input"
  :var (comp-buf seen)
  (before-each
    (setq comp-buf (generate-new-buffer " *detached-spec*") seen nil)
    (spy-on 'eshell-add-input-to-history)
    (spy-on 'eshell-reset)
    (spy-on 'switch-to-prev-buffer)
    (spy-on 'system-name :and-return-value "box.example.com")
    (spy-on 'compile :and-call-fake
            (lambda (cmd &rest _)
              (setq seen (list cmd compile-command
                               (funcall compilation-buffer-name-function 'compilation-mode)))
              comp-buf)))
  (after-each (kill-buffer comp-buf))

  (cl-flet ((send (arg &optional dir)
              (with-temp-buffer
                (insert "~ λ make test")
                (let ((eshell-last-output-end (copy-marker 5))
                      (default-directory (or dir default-directory)))
                  (eshell-send-detached-input arg)))))
    (it "compiles the input in a buffer named after it and the short host"
      (send 1)
      (expect seen :to-equal '("make test" nil "D# make test (box)"))
      (expect 'eshell-add-input-to-history :to-have-been-called-with "make test")
      (expect 'eshell-reset :to-have-been-called)
      (expect 'switch-to-prev-buffer :not :to-have-been-called)
      (expect (local-variable-p 'compilation-finish-functions comp-buf) :to-be nil))

    (it "names the remote host for a remote directory"
      (send 1 "/ssh:far.lan:/tmp/")
      (expect (nth 2 seen) :to-equal "D# make test (far)"))

    (it "buries the buffer and notifies on finish with C-u"
      (let (note)
        (spy-on 'notifications-notify :and-call-fake (lambda (&rest args) (setq note args)))
        (send 4)
        (expect 'switch-to-prev-buffer :to-have-been-called)
        (with-current-buffer comp-buf
          (funcall (car compilation-finish-functions) comp-buf "finished\n"))
        (expect (plist-get note :body) :to-equal "make test")
        (expect (plist-get note :title) :to-equal "Process running in 'box' finished!")
        (expect (plist-get note :urgency) :to-be 'normal)))))

(defun eshell-tests--kitty (cmd arg)
  "Run `eshell-send-detached-input-to-kitty' on CMD with ARG; return its spies.
The result is (SHELL-COMMAND TMPF DISPLAYED-BUFFER EVENTS)."
  (let ((tmp (file-truename (make-temp-file "kitty-spec" t)))
        (log-buf (generate-new-buffer " *kitty-log*"))
        shell-cmd tmpf shown events)
    (unwind-protect
        (cl-letf (((symbol-function 'file-expand-wildcards)
                   (lambda (pat &rest _)
                     (and (equal pat "/tmp/kitty_sock-[0-9]*") '("/tmp/kitty_sock-42"))))
                  ((symbol-function 'make-temp-file)
                   (lambda (&rest args) (push (cons 'temp args) events) tmp))
                  ((symbol-function 'eshell/pwd) (lambda () "/work/dir"))
                  ((symbol-function 'start-process-shell-command)
                   (lambda (name buffer command)
                     (when (equal (list name buffer) '("detach-kitty" "*detached-kitty*"))
                       (setq shell-cmd command))))
                  ((symbol-function 'eshell-add-input-to-history)
                   (lambda (input) (push (list 'history input) events)))
                  ((symbol-function 'eshell-reset) (lambda () (push '(reset) events)))
                  ((symbol-function 'find-file-noselect)
                   (lambda (f &rest _) (setq tmpf f) log-buf))
                  ((symbol-function 'auto-revert-mode)
                   (lambda (&rest _) (push (list 'auto-revert (current-buffer)) events)))
                  ((symbol-function 'display-buffer)
                   (lambda (b &rest _)
                     (setq shown (list b (buffer-local-value 'major-mode b))))))
          (with-temp-buffer
            (insert "~ λ " cmd)
            (let ((eshell-last-output-end (copy-marker 5)))
              (eshell-send-detached-input-to-kitty arg)))
          (list shell-cmd tmpf shown (reverse events)))
      (kill-buffer log-buf)
      (delete-directory tmp t))))

(defun eshell-tests--kitty-words (shell-cmd)
  "SHELL-CMD split into words by POSIX quoting: blanks, quotes and backslashes.
`split-string-shell-command' drops the words around | and &&, so it cannot
serve as the reference here."
  (pcase-let
      ((`(,words ,cur ,_)
        (seq-reduce
         (lambda (acc c)
           (pcase-let ((`(,words ,cur ,mode) acc)
                       (add (lambda (cur str) (concat cur str))))
             (pcase mode
               ('single (if (eq c ?') (list words cur nil)
                          (list words (funcall add cur (string c)) 'single)))
               ('double (pcase c
                          (?\" (list words cur nil))
                          (?\\ (list words cur 'double-escape))
                          (_ (list words (funcall add cur (string c)) 'double))))
               ('double-escape
                (list words (funcall add cur (concat (unless (memq c '(?$ ?` ?\" ?\\ ?\n)) "\\")
                                                     (string c)))
                      'double))
               ('escape (list words (funcall add cur (string c)) nil))
               (_ (pcase c
                    ((or ?\s ?\t) (list (if cur (cons cur words) words) nil nil))
                    (?' (list words (or cur "") 'single))
                    (?\" (list words (or cur "") 'double))
                    (?\\ (list words (or cur "") 'escape))
                    (_ (list words (funcall add cur (string c)) nil)))))))
         shell-cmd (list nil nil nil))))
    (reverse (if cur (cons cur words) words))))

(describe "eshell-tests--kitty-words"
  (it "reads quotes and backslashes the way sh does"
    (expect (eshell-tests--kitty-words "a 'b c' \"d \\\" e\" f\\ g '' && h")
            :to-equal '("a" "b c" "d \" e" "f g" "" "&&" "h"))))

(describe "eshell-send-detached-input-to-kitty"
  (it "runs the input in a kitty tab at the eshell directory and tees it to a log"
    (pcase-let* ((`(,cmd ,tmpf ,shown ,events) (eshell-tests--kitty "make test" 1))
                 (words (eshell-tests--kitty-words cmd)))
      (expect events :to-equal `((temp nil t) (history "make test") (reset)
                                 (auto-revert ,(car shown))))
      (expect (seq-take words 11)
              :to-equal '("kitten" "@" "--to" "unix:/tmp/kitty_sock-42" "launch"
                          "--type=tab" "--cwd" "/work/dir" "/bin/zsh" "-i" "-c"))
      (expect (nth 11 words) :to-match "\\`make test +2>&1 | tee ")
      (expect (string-suffix-p tmpf (nth 11 words)) :to-be t)
      (expect (file-name-nondirectory tmpf)
              :to-match "\\`kitty-run-[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]-[0-9]\\{6\\}\\'")
      (expect (seq-drop words 12)
              :to-equal '("&&" "kitten" "@" "--to" "unix:/tmp/kitty_sock-42" "focus-window"))
      (expect shown :to-equal (list (car shown) 'compilation-mode))))

  (it "keeps the tab open and skips the log with C-u"
    (pcase-let* ((`(,cmd ,tmpf ,shown . ,_) (eshell-tests--kitty "make test" 4))
                 (words (eshell-tests--kitty-words cmd)))
      (expect (member "--hold" words) :to-be-truthy)
      (expect (nth 12 words) :to-equal "make test ; exec zsh")
      (expect (car (last words)) :to-equal "focus-window")
      (expect tmpf :to-be nil)
      (expect shown :to-be nil)))

  (it "leaves focus in Emacs with C-u C-u"
    (pcase-let* ((`(,cmd ,_ ,shown . ,_) (eshell-tests--kitty "make test" 16))
                 (words (eshell-tests--kitty-words cmd)))
      (expect (member "--hold" words) :to-be nil)
      (expect (member "focus-window" words) :to-be nil)
      (expect (nth 11 words) :to-match " | tee ")
      (expect shown :to-be-truthy)))

  (it "passes an unbalanced single quote through to zsh"
    (pcase-let ((`(,cmd . ,_) (eshell-tests--kitty "x'" 4)))
      (expect (nth 12 (eshell-tests--kitty-words cmd)) :to-equal "x' ; exec zsh")))

  (it "passes a single-quoted argument through to zsh intact"
    (pcase-let ((`(,cmd . ,_) (eshell-tests--kitty "echo 'a b'" 4)))
      (expect (nth 12 (eshell-tests--kitty-words cmd))
              :to-equal "echo 'a b' ; exec zsh")))

  (it "hands zsh the input as one word, whatever it holds"
    (tc/checking "zsh -c gets the input verbatim" (:num-tests 50 :max-size 15)
        [input (gen/fmap (lambda (parts) (string-trim (apply #'concat "x" parts)))
                         (gen/list (gen/elements '("a" " " "'" "\"" "$HOME" ";" "|" "\\"))))]
      (pcase-let ((`(,cmd . ,_) (eshell-tests--kitty input 4)))
        (expect (nth 12 (eshell-tests--kitty-words cmd))
                :to-equal (concat input " ; exec zsh"))))))

(describe "plus-free renames"
  (it "defines the renamed commands"
    (expect (fboundp 'eshell-clear-buffer) :to-be-truthy)
    (expect (fboundp 'eshell-export-output) :to-be-truthy)
    (expect (fboundp 'eshell-here) :to-be-truthy))

  (it "leaves no plus-affixed residue"
    (expect (fboundp 'eshell-clear+) :to-be nil)
    (expect (fboundp 'eshell-export-output+) :to-be nil)))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
