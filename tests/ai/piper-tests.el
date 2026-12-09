;;; tests/ai/piper-tests.el --- ai/autoload/piper.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)

(load-module-file "modules/ai/autoload/piper.el")

(defmacro piper-tests--with-tmp (&rest body)
  "Run BODY with `temporary-file-directory' at a fresh dir, bound to `tmp'."
  (declare (indent 0))
  `(let* ((tmp (file-name-as-directory (file-truename (make-temp-file "piper-tests" t))))
          (temporary-file-directory tmp))
     (unwind-protect (progn ,@body)
       (delete-directory tmp t))))

(defun piper-tests--segments (command)
  "The argument lists of the pipeline COMMAND, as sh would split them.
`split-string-shell-command' keeps only the last segment of a pipeline;
quoted text never holds a bare \" | \", so splitting there first is safe."
  (mapcar #'split-string-shell-command (split-string command " | ")))

(defun piper-tests--run (text &optional model piper)
  "Run `buffer->piper-tts' on TEXT, MODEL and PIPER, process and timer stubbed.
Return (COMMAND FILE-TEXT TIMER-ARGS): the shell command, what the input
file held when the process started, and what went to `run-with-timer'."
  (let (command file-text timer-args)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name) (and (equal name "piper-tts") (or piper "/opt/my bin/piper-tts"))))
              ((symbol-function 'get-process) #'ignore)
              ((symbol-function 'start-process)
               (lambda (&rest args)
                 (setq command args
                       file-text (with-temp-buffer
                                   (insert-file-contents (cadr (car (piper-tests--segments (car (last args))))))
                                   (buffer-string)))
                 'proc))
              ((symbol-function 'run-with-timer)
               (lambda (&rest args) (setq timer-args args))))
      (with-temp-buffer
        (insert text)
        (buffer->piper-tts (current-buffer) model)))
    (list command file-text timer-args)))

(describe "buffer->piper-tts"
  (it "pipes the buffer text through piper into the player"
    (piper-tests--with-tmp
      (let ((piper-voice-model "voice.onnx")
            (piper-player-command "play -"))
        (pcase-let* ((`(,command ,file-text ,_) (piper-tests--run "Hello there"))
                     (args (apply #'append (piper-tests--segments (car (last command))))))
          (expect (seq-take command 4) :to-equal '("tts" nil "sh" "-c"))
          (expect file-text :to-equal "Hello there")
          (expect (seq-take args 1) :to-equal '("cat"))
          (expect (seq-drop args 2)
                  :to-equal '("/opt/my bin/piper-tts" "--model" "voice.onnx"
                              "--length_scale" "0.7" "--sentence_silence" "0.1"
                              "--output_raw" "play" "-"))))))

  (it "keeps a model path with a space one argument"
    (piper-tests--with-tmp
      (pcase-let* ((`(,command ,_ ,_) (piper-tests--run "x" "/voices/my voice.onnx"))
                   (args (apply #'append (piper-tests--segments (car (last command))))))
        (expect (cadr (member "--model" args)) :to-equal "/voices/my voice.onnx"))))

  (it "hands piper any model path as one argument, as sh runs it"
    (tc/checking "model quoting" (:num-tests 50 :max-size 20)
      [model (gen/not-empty gen/string-ascii)]
      (piper-tests--with-tmp
        (let ((stub (expand-file-name "my bin/piper-tts" tmp))
              (piper-player-command "cat"))
          (make-directory (file-name-directory stub))
          (write-region "#!/bin/sh\nprintf '%s\\n' \"$@\"\n" nil stub nil 'silent)
          (set-file-modes stub #o755)
          (pcase-let ((`(,command ,_ ,_) (piper-tests--run "x" model stub)))
            (let ((args (with-temp-buffer
                          (call-process "sh" nil t nil "-c" (car (last command)))
                          (split-string (buffer-string) "\n" t))))
              (expect (cadr (member "--model" args)) :to-equal model)))))))

  (it "deletes the input file two seconds later"
    (piper-tests--with-tmp
      (pcase-let ((`(,_ ,_ (,delay ,repeat ,fn ,file)) (piper-tests--run "x")))
        (expect delay :to-be 2)
        (expect repeat :to-be nil)
        (expect (file-exists-p file) :to-be t)
        (expect (file-in-directory-p file tmp) :to-be t)
        (expect (file-name-nondirectory file) :to-match "\\`tts-input-")
        (funcall fn file)
        (expect (file-exists-p file) :to-be nil))))

  (it "stops the speech already playing"
    (piper-tests--with-tmp
      (spy-on 'kill-process)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) "piper-tts"))
                ((symbol-function 'get-process)
                 (lambda (name) (and (equal name "tts") 'old-proc)))
                ((symbol-function 'start-process) #'ignore)
                ((symbol-function 'run-with-timer) #'ignore))
        (with-temp-buffer (buffer->piper-tts (current-buffer))))
      (expect 'kill-process :to-have-been-called-with 'old-proc)))

  (it "refuses without piper and leaves no input file behind"
    (piper-tests--with-tmp
      (spy-on 'start-process)
      (cl-letf (((symbol-function 'executable-find) #'ignore))
        (with-temp-buffer
          (insert "x")
          (expect (buffer->piper-tts (current-buffer))
                  :to-throw 'user-error '("piper-tts executable not found."))))
      (expect 'start-process :not :to-have-been-called)
      (expect (directory-files tmp nil "\\`tts-input-") :to-be nil))))

(describe "text->tts"
  (it "speaks the active region only"
    (tc/checking "region text" (:num-tests 50 :max-size 20)
      [text (gen/not-empty gen/string-ascii) a gen/nat b gen/nat]
      (let* ((size (length text))
             (start (1+ (mod a (1+ size))))
             (end (1+ (mod b (1+ size))))
             heard)
        (with-temp-buffer
          (insert text)
          (let ((transient-mark-mode t))
            (set-mark start)
            (goto-char end)
            (activate-mark)
            (text->tts (lambda (buffer)
                         (setq heard (with-current-buffer buffer (buffer-string)))))
            (expect heard
                    :to-equal (if (= start end)
                                  text
                                (buffer-substring (min start end) (max start end)))))))))

  (it "speaks the whole buffer without a region, without text properties"
    (let (heard)
      (with-temp-buffer
        (insert (propertize "all of it" 'face 'bold))
        (text->tts (lambda (buffer)
                     (setq heard (with-current-buffer buffer (buffer-string))))))
      (expect heard :to-equal "all of it")
      (expect (text-properties-at 0 heard) :to-be nil)))

  (it "speaks with piper by default"
    (spy-on 'buffer->piper-tts)
    (with-temp-buffer
      (insert "x")
      (text->tts))
    (expect 'buffer->piper-tts :to-have-been-called)))

(describe "clipboard->tts"
  (it "speaks what xsel prints"
    (let (heard)
      (spy-on 'shell-command-to-string :and-return-value "from the clipboard")
      (spy-on 'buffer->piper-tts :and-call-fake
              (lambda (buffer) (setq heard (with-current-buffer buffer (buffer-string)))))
      (clipboard->tts)
      (expect 'shell-command-to-string :to-have-been-called-with "xsel")
      (expect heard :to-equal "from the clipboard"))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
