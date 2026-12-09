;;; tests/writing/input-method-tests.el --- writing/autoload/input-method.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

(load-module-file "modules/writing/autoload/input-method.el")

;; evil is absent from the batch tier; these stand in for its locals.
(defvar evil-local-mode nil)
(defvar-local evil-state nil)
(defvar-local evil-input-method nil)

(defconst input-method-tests--method-gen
  (gen/elements '("russian-computer" "spanish-postfix" "latin-postfix"))
  "A remembered input method, one of them outside the cycle.")

(defun input-method-tests--presses (n)
  "Press `cycle-input-method' N times in a row; return the method after each."
  (let (seen (last-command nil))
    (dotimes (_ n)
      (cycle-input-method)
      (push (input-method-in-effect) seen)
      (setq last-command 'cycle-input-method))
    (nreverse seen)))

(defmacro input-method-tests--with-state (recent &rest body)
  "Run BODY in a fresh buffer with RECENT as `input-method-recent'."
  (declare (indent 1))
  `(let ((input-method-cycle '("russian-computer" "spanish-postfix"))
         (input-method-recent ,recent)
         (cycle-input-method--walk nil)
         (input-method-activate-hook (list #'input-method-note-h))
         (default-input-method "russian-computer"))
     (with-temp-buffer
       ,@body)))

(describe "input-method-indicator"
  (it "is nil without an input method"
    (with-temp-buffer
      (expect (input-method-indicator) :to-be nil)))

  (it "names the method by the letters of its title, as a badge"
    (with-temp-buffer
      (activate-input-method "spanish-postfix")
      (let ((badge (input-method-indicator)))
        (expect (nth 3 (assoc "spanish-postfix" input-method-alist)) :to-equal "ES<")
        (expect badge :to-equal " ES ")
        (expect (get-text-property 1 'face badge) :to-be 'input-method-indicator)
        (expect (get-text-property 1 'help-echo badge)
                :to-equal "Input method: spanish-postfix")))
    (with-temp-buffer
      (activate-input-method "russian-computer")
      (expect (input-method-indicator) :to-equal " RU ")))

  (it "names the method evil holds back in normal state"
    (cl-letf (((symbol-function 'evil-state-property)
               (lambda (state prop &optional _)
                 (and (eq prop :input-method) (memq state '(insert emacs))))))
      (with-temp-buffer
        (setq-local evil-local-mode t
                    evil-state 'normal
                    evil-input-method "russian-computer")
        (expect (input-method-indicator) :to-equal " RU "))))

  (it "keeps a title that has no letters"
    (let ((input-method-alist (cons '("test-emoji" "UTF-8" ignore "😎" "") input-method-alist)))
      (cl-letf (((symbol-function 'input-method-in-effect) (lambda () "test-emoji")))
        (expect (input-method-indicator) :to-equal " 😎 ")))))

(describe "input-method-language"
  (it "is English without an input method, and the method's language with one"
    (with-temp-buffer
      (expect (input-method-language) :to-equal "en")
      (activate-input-method "russian-computer")
      (expect (input-method-language) :to-equal "ru")))

  (it "is nil for a method of no known language"
    (with-temp-buffer
      (activate-input-method "latin-postfix")
      (expect (input-method-language) :to-be nil))))

(describe "input-method-translate"
  (it "gives what russian-computer types for a key"
    (with-temp-buffer
      (activate-input-method "russian-computer")
      (expect (input-method-translate ??) :to-equal ?,)
      (expect (input-method-translate ?/) :to-equal ?.)
      (expect (input-method-translate ?y) :to-equal ?н)))

  (it "leaves a key without a translation, or a non-character, as it is"
    (with-temp-buffer
      (expect (input-method-translate ??) :to-equal ??)
      (activate-input-method "spanish-postfix")
      (expect (input-method-translate ??) :to-equal ??)
      (expect (input-method-translate 'escape) :to-be 'escape))))

(describe "cycle-input-method--ring"
  (it "puts no input method right after a method, the rest by recency"
    (let ((input-method-cycle '("russian-computer" "spanish-postfix"))
          (input-method-recent '("spanish-postfix")))
      (expect (cycle-input-method--ring "russian-computer")
              :to-equal '("russian-computer" nil "spanish-postfix"))
      (expect (cycle-input-method--ring nil)
              :to-equal '(nil "spanish-postfix" "russian-computer"))))

  (it "ignores remembered methods that left `input-method-cycle'"
    (let ((input-method-cycle '("russian-computer" "spanish-postfix"))
          (input-method-recent '("latin-postfix" "spanish-postfix")))
      (expect (cycle-input-method--ring nil)
              :to-equal '(nil "spanish-postfix" "russian-computer")))))

(describe "cycle-input-method"
  (it "turns on the most recently used method from none"
    (input-method-tests--with-state '("spanish-postfix" "russian-computer")
      (expect (input-method-tests--presses 1) :to-equal '("spanish-postfix"))
      (expect current-input-method :to-equal "spanish-postfix")))

  (it "turns a method off with one press"
    (input-method-tests--with-state nil
      (activate-input-method "russian-computer")
      (expect (input-method-tests--presses 1) :to-equal '(nil))))

  (it "walks on through the methods while presses repeat"
    (input-method-tests--with-state nil
      (activate-input-method "russian-computer")
      (expect (input-method-tests--presses 3)
              :to-equal '(nil "spanish-postfix" "russian-computer"))))

  (it "starts over from the buffer's method after another command"
    (input-method-tests--with-state '("russian-computer" "spanish-postfix")
      (input-method-tests--presses 2)
      (expect current-input-method :to-equal "spanish-postfix")
      (let ((last-command 'self-insert-command))
        (cycle-input-method))
      (expect current-input-method :to-be nil)))

  (it "remembers the method a walk ends on as the most recent"
    (input-method-tests--with-state '("russian-computer" "spanish-postfix")
      (input-method-tests--presses 2)
      (expect input-method-recent
              :to-equal '("spanish-postfix" "russian-computer"))
      (let ((last-command 'self-insert-command))
        (cycle-input-method)
        (cycle-input-method))
      (expect current-input-method :to-equal "spanish-postfix")))

  (it "counts activations by other commands as use"
    (input-method-tests--with-state '("russian-computer" "spanish-postfix")
      (activate-input-method "spanish-postfix")
      (expect (car input-method-recent) :to-equal "spanish-postfix")))

  (it "leaves `default-input-method' alone"
    (input-method-tests--with-state '("spanish-postfix")
      (input-method-tests--presses 1)
      (expect default-input-method :to-equal "russian-computer")))

  (it "switches the method evil holds back in normal state"
    (input-method-tests--with-state '("spanish-postfix" "russian-computer")
      (cl-letf (((symbol-function 'evil-state-property)
                 (lambda (state prop &optional _)
                   (and (eq prop :input-method) (memq state '(insert emacs))))))
        (setq-local evil-local-mode t
                    evil-state 'normal)
        (expect (input-method-tests--presses 1) :to-equal '("spanish-postfix"))
        (expect evil-input-method :to-equal "spanish-postfix")
        (expect current-input-method :to-be nil)
        (expect (car input-method-recent) :to-equal "spanish-postfix")
        (let ((last-command 'evil-insert))
          (cycle-input-method))
        (expect evil-input-method :to-be nil))))

  (it "records the method evil holds back as used, and redraws the mode line"
    (input-method-tests--with-state '("russian-computer" "spanish-postfix")
      (cl-letf (((symbol-function 'evil-state-property)
                 (lambda (state prop &optional _)
                   (and (eq prop :input-method) (memq state '(insert emacs))))))
        (setq-local evil-local-mode t
                    evil-state 'normal)
        (spy-on 'force-mode-line-update)
        (expect (input-method-tests--presses 2)
                :to-equal '("russian-computer" "spanish-postfix"))
        (expect input-method-recent
                :to-equal '("spanish-postfix" "russian-computer"))
        (expect 'force-mode-line-update :to-have-been-called-times 2))))

  (it "goes back to where it started after two presses apart"
    (tc/checking "alt-tab" (:num-tests 50 :max-size 10)
        [recent (gen/list input-method-tests--method-gen)
         start (gen/elements '(nil "russian-computer" "spanish-postfix"))]
      (input-method-tests--with-state recent
        (when start (activate-input-method start))
        (let ((last-command 'self-insert-command))
          (cycle-input-method)
          (expect (input-method-in-effect) :not :to-equal start)
          (cycle-input-method))
        (expect (input-method-in-effect) :to-equal start))))

  (it "visits every method and none once in a run of presses, then wraps"
    (tc/checking "full walk" (:num-tests 50 :max-size 10)
        [recent (gen/list input-method-tests--method-gen)
         start (gen/elements '(nil "russian-computer" "spanish-postfix"))]
      (input-method-tests--with-state recent
        (when start (activate-input-method start))
        (let ((seen (input-method-tests--presses 3)))
          (expect (car (last seen)) :to-equal start)
          (expect (sort (mapcar (lambda (m) (or m "")) seen) #'string<)
                  :to-equal '("" "russian-computer" "spanish-postfix"))))))

  (it "reads any method under a prefix argument, like `toggle-input-method'"
    (let (got)
      (cl-letf (((symbol-function 'toggle-input-method)
                 (lambda (&rest args) (setq got args))))
        (cycle-input-method '(4))
        (expect got :to-equal '((4) t))))))

(s/def :input-method/language-pair
       (lambda (%) (and (consp %) (stringp (car %)) (stringp (cdr %)))))
(s/def :input-method/languages (s/coll-of :input-method/language-pair :kind listp))
(s/def :input-method/cycle (s/coll-of stringp :kind listp :min-count 1))

(describe "input method configuration"
  (it "pairs each method with a language code"
    (expect input-method-languages :to-conform-to :input-method/languages))

  (it "cycles through registered methods that each type a known language"
    (expect input-method-cycle :to-conform-to :input-method/cycle)
    (dolist (method input-method-cycle)
      (expect (assoc method input-method-alist) :to-be-truthy)
      (expect (assoc method input-method-languages) :to-be-truthy))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
