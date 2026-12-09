;;; tests/lsp/autoload-tests.el --- lsp/autoload.el (booster) specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

;; Loading the eager file registers the json advice - undo it after; the
;; batch process must not keep a live advice on json-parse-buffer.
(load-module-file "modules/lsp/autoload.el")
(advice-remove (if (fboundp 'json-parse-buffer) 'json-parse-buffer 'json-read)
               #'lsp-booster--advice-json-parse)

(defvar lsp-use-plists)

(describe "lsp-booster--advice-json-parse"
  (it "evaluates bytecode payloads instead of calling the json parser"
    (with-temp-buffer
      (insert (prin1-to-string (byte-compile (lambda () '(:result 42)))))
      (goto-char (point-min))
      (expect (lsp-booster--advice-json-parse
               (lambda (&rest _) (error "json parser must not run")))
              :to-equal '(:result 42))))

  (it "falls through to the json parser for plain json"
    (with-temp-buffer
      (insert "{\"a\": 1}")
      (goto-char (point-min))
      (expect (lsp-booster--advice-json-parse
               (lambda (&rest _) 'parsed-by-json))
              :to-equal 'parsed-by-json))))

(defun autoload-tests--final (cmd test? bins &optional plists)
  "Run the final-command advice on CMD; BINS maps names to found paths.
Return (RESULT MESSAGES)."
  (let ((lsp-use-plists (if (eq plists :off) nil t))
        (default-directory "/tmp/")
        (msgs nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (bin &rest _) (cdr (assoc bin bins))))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
      (list (lsp-booster--advice-final-command
             (lambda (c _) (copy-sequence c)) cmd test?)
            msgs))))

(describe "lsp-booster--advice-final-command"
  (it "wraps the command when the booster binary exists"
    ;; json-rpc-connection (native jsonrpc) is undefined on 30.1 and this
    ;; 31 build - if a future Emacs defines it, the wrap branch dies by
    ;; design and this spec should fail loudly.
    (assume (not (functionp 'json-rpc-connection)))
    (expect (autoload-tests--final
             '("clojure-lsp" "--stdio") nil
             '(("emacs-lsp-booster" . "/bin/emacs-lsp-booster")
               ("clojure-lsp" . "/opt/bin/clojure-lsp")))
            :to-equal
            '(("emacs-lsp-booster" "/opt/bin/clojure-lsp" "--stdio")
              ("Using emacs-lsp-booster for (/opt/bin/clojure-lsp --stdio)!"))))

  (it "keeps the command name when exec-path does not resolve it"
    (assume (not (functionp 'json-rpc-connection)))
    (expect (car (autoload-tests--final
                  '("clojure-lsp") nil
                  '(("emacs-lsp-booster" . "/bin/emacs-lsp-booster"))))
            :to-equal '("emacs-lsp-booster" "clojure-lsp")))

  (it "passes through under test? (server presence checks)"
    (expect (car (autoload-tests--final
                  '("clojure-lsp") t
                  '(("emacs-lsp-booster" . "/bin/emacs-lsp-booster"))))
            :to-equal '("clojure-lsp")))

  (it "passes through without the booster binary"
    (expect (autoload-tests--final '("clojure-lsp") nil
                                   '(("clojure-lsp" . "/opt/bin/clojure-lsp")))
            :to-equal '(("clojure-lsp") nil)))

  (it "passes through when plists are off (mismatch would break parsing)"
    (expect (car (autoload-tests--final
                  '("clojure-lsp") nil
                  '(("emacs-lsp-booster" . "/bin/emacs-lsp-booster"))
                  :off))
            :to-equal '("clojure-lsp"))))
