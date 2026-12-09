;;; tests/writing/google-translate-tests.el --- writing/autoload/google-translate.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

;; The autoload file requires the (absent) package; fake the feature and
;; the defcustoms/fns it reaches for.  Valued defvars - module fns let-bind
;; and setq them, so they must be special (the embark-indicators lesson).
(provide 'google-translate)
;; translate-at-point-smart requires this (deferred) fork file at call time.
(provide 'google-translate-posframe)
(defvar google-translate-default-source-language "auto")
(defvar google-translate-default-target-language "en")

(load-module-file "modules/writing/autoload/google-translate.el")
;; the field reads the input method in effect through this module file
(load-module-file "modules/writing/autoload/input-method.el")

(defun google-translate-tests--config-value (var)
  "Return the value the writing module's google-translate block sets VAR to."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/writing/config.el" test-config-root))
    (goto-char (point-min))
    (let (form)
      (condition-case nil
          (while (not form)
            (let ((f (read (current-buffer))))
              (when (and (eq (car-safe f) 'use-package)
                         (eq (cadr f) 'google-translate))
                (setq form f))))
        (end-of-file nil))
      (when-let* ((setq-form
                   (cl-find-if (lambda (f)
                                 (and (eq (car-safe f) 'setq) (memq var f)))
                               form)))
        (eval (plist-get (cdr setq-form) var) t)))))

(defun google-translate-tests--listen-args ()
  "Return the listen program args the writing module's config sets."
  (google-translate-tests--config-value 'google-translate-listen-program-args))

(defvar google-translate-preferable-input-methods-alist
  (google-translate-tests--config-value
   'google-translate-preferable-input-methods-alist))

(describe "google-translate listen program args"
  (it "keeps ffplay's http connection open so -autoexit plays the whole clip"
    (let ((args (google-translate-tests--listen-args)))
      (expect (member "-autoexit" args) :to-be-truthy)
      (expect (cadr (member "-multiple_requests" args)) :to-equal "1")))

  (it "speeds speech up 30% without changing pitch"
    (expect (cadr (member "-af" (google-translate-tests--listen-args)))
            :to-equal "atempo=1.3")))

(describe "number-to-words"
  (it "runs node from the quarantined cache workdir"
    (let (install-attempted seen-dir)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (prog &rest _)
                   (when (equal prog "npm") (setq install-attempted t))
                   0))
                ((symbol-function 'shell-command-to-string)
                 (lambda (_cmd)
                   (setq seen-dir default-directory)
                   "twenty\n")))
        (expect (number-to-words 20) :to-equal "twenty")
        (expect install-attempted :to-be nil)
        (expect seen-dir :to-equal number-to-words-workdir)
        (expect (file-in-directory-p number-to-words-workdir doom-cache-dir)
                :to-be-truthy)
        (expect (file-directory-p number-to-words-workdir) :to-be-truthy))))

  (it "installs the npm package on first miss"
    (let (installed)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (prog &rest args)
                   (pcase prog
                     ("node" (if installed 0 1))
                     ("npm" (setq installed t) 0))))
                ((symbol-function 'shell-command-to-string)
                 (lambda (_cmd) "five\n")))
        (expect (number-to-words 5) :to-equal "five")
        (expect installed :to-be t))))

  (it "errors out when the install fails"
    (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 1)))
      (expect (number-to-words 5) :to-throw 'user-error))))

(describe "google-translate-years-to-words-a"
  :var (received recorder real-ntw)

  (before-each
    (setq received nil
          recorder (lambda (src tgt text &optional dest)
                     (setq received (list src tgt text dest)))
          real-ntw (symbol-function 'number-to-words))
    (setf (symbol-function 'number-to-words)
          (lambda (n)
            (pcase n
              (2023 "two thousand, twenty-three")
              (2021 "two thousand, twenty-one")
              (_ (number-to-string n))))))

  (after-each
    (setf (symbol-function 'number-to-words) real-ntw))

  (it "spells out year-looking numbers for English sources"
    (google-translate-years-to-words-a
     recorder "en" "es" "2023 was better than 2021")
    (expect (nth 2 received)
            :to-equal
            "two thousand and twenty-three was better than two thousand and twenty-one"))

  (it "leaves non-English sources alone"
    (google-translate-years-to-words-a
     recorder "ru" "en" "2023 rocks")
    (expect (nth 2 received) :to-equal "2023 rocks")))

(describe "translate--select-source"
  (it "pairs a source language with its habitual target"
    (dolist (case '(("en" . "es") ("ru" . "en") ("es" . "en")))
      (let ((google-translate-default-source-language "auto")
            (google-translate-default-target-language "ru"))
        (translate--select-source (car case))
        (expect google-translate-default-source-language
                :to-equal (car case))
        (expect google-translate-default-target-language
                :to-equal (cdr case)))))

  (it "keeps the current target for an auto source"
    (let ((google-translate-default-source-language "ru")
          (google-translate-default-target-language "es"))
      (translate--select-source "auto")
      (expect google-translate-default-target-language :to-equal "es")))

  (it "leaves a target language other than the source, whatever the target was"
    (dolist (source translate--langs-src)
      (dolist (target '(nil "auto" "xx" "en" "es" "ru"))
        (let ((google-translate-default-source-language "auto")
              (google-translate-default-target-language target))
          (translate--select-source source)
          (expect (remove source translate--langs-target)
                  :to-contain google-translate-default-target-language)))))

  (it "takes the given target over the habitual one, unless it is no target"
    (let ((google-translate-default-source-language "ru")
          (google-translate-default-target-language "en"))
      (translate--select-source "en" "ru")
      (expect google-translate-default-target-language :to-equal "ru")
      (translate--select-source "ru" "auto")
      (expect google-translate-default-target-language :to-equal "en"))))

(describe "translate--next"
  (it "steps through the languages, wrapping, and starts over from a stray one"
    (expect (translate--next "en" translate--langs-target) :to-equal "es")
    (expect (translate--next "ru" translate--langs-target) :to-equal "en")
    (expect (translate--next nil translate--langs-target) :to-equal "en")))

(describe "translate-transient layout"
  (it "wires the documented suffixes; module-owned ones are defined"
    (let ((cmds (transient-layout-commands
                 (get 'translate-transient 'transient--layout))))
      (dolist (sym '(translate--set-source translate--set-target
                     translate--field translate--translate
                     ;; loads with the posframe file in live sessions
                     google-translate-posframe-mode))
        (expect (memq sym cmds) :to-be-truthy))
      (dolist (sym '(translate--set-source translate--set-target
                     translate--field translate--translate))
        (expect (fboundp sym) :to-be-truthy)))))

(describe "input methods and translation languages"
  (it "maps each input method to the language it types, and back"
    (expect (translate--input-method-language nil) :to-equal "en")
    (expect (translate--input-method-language "russian-computer") :to-equal "ru")
    (expect (translate--input-method-language "spanish-postfix") :to-equal "es")
    (expect (translate--input-method-language "Emoji") :to-be nil)
    (expect (translate--language-input-method "ru") :to-be 'russian-computer)
    (expect (translate--language-input-method "es") :to-be 'spanish-postfix)
    (expect (translate--language-input-method "en") :to-be nil)
    (expect (translate--language-input-method "auto") :to-be nil)))

;; evil is absent from the batch tier; these stand in for its locals.
(defvar evil-local-mode nil)
(defvar-local evil-state nil)
(defvar-local evil-input-method nil)

(defmacro google-translate-tests--in-field (source target &rest body)
  "Run BODY in a buffer prepared as the field, translating SOURCE to TARGET."
  (declare (indent 2))
  `(let ((google-translate-default-source-language ,source)
         (google-translate-default-target-language ,target)
         (input-method-activate-hook nil)
         (input-method-deactivate-hook nil)
         (redrawn 0))
     (ignore redrawn)
     (cl-letf (((symbol-function 'translate--refresh-menu)
                (lambda () (setq redrawn (1+ redrawn)))))
       (with-temp-buffer
         (translate-field--prepare)
         ,@body))))

(describe "translate field buffer"
  (it "completes the whole text from earlier translations"
    (google-translate-tests--in-field "auto" "en"
      (insert "hol")
      (let ((translate-history '("hola mundo")))
        (expect (translate-field-history-capf)
                :to-equal '(1 4 ("hola mundo") :exclusive no)))
      (let ((translate-history nil))
        (expect (translate-field-history-capf) :to-be nil))))

  (it "turns on the source's method at open without re-pairing the target"
    (google-translate-tests--in-field "ru" "es"
      (expect current-input-method :to-equal "russian-computer")
      (expect google-translate-default-target-language :to-equal "es")
      (translate-field-follow-h)
      (expect redrawn :to-equal 0)))

  (it "makes the language of a newly chosen method the source, pairing the target"
    (google-translate-tests--in-field "auto" "en"
      (activate-input-method "russian-computer")
      (translate-field-follow-h)
      (expect google-translate-default-source-language :to-equal "ru")
      (expect google-translate-default-target-language :to-equal "en")
      (expect (substring-no-properties line-prefix) :to-equal "ru → en: ")
      (expect redrawn :to-equal 1)
      (deactivate-input-method)
      (translate-field-follow-h)
      (expect google-translate-default-source-language :to-equal "en")
      (expect google-translate-default-target-language :to-equal "es")))

  (it "leaves an auto source alone until the method changes"
    (google-translate-tests--in-field "auto" "en"
      (translate-field-follow-h)
      (expect google-translate-default-source-language :to-equal "auto")))

  (it "leaves the languages alone for a method without one"
    (google-translate-tests--in-field "auto" "en"
      (activate-input-method "latin-postfix")
      (translate-field-follow-h)
      (expect google-translate-default-source-language :to-equal "auto")))

  (it "follows the method evil holds back in normal state"
    (google-translate-tests--in-field "auto" "en"
      (cl-letf (((symbol-function 'evil-state-property)
                 (lambda (state prop &optional _)
                   (and (eq prop :input-method) (memq state '(insert emacs))))))
        (setq-local evil-local-mode t
                    evil-state 'normal
                    evil-input-method "spanish-postfix")
        (translate-field-follow-h)
        (expect google-translate-default-source-language :to-equal "es")))))

(describe "translate-field-edit"
  :var (seen)
  (before-each (setq seen nil))

  (cl-flet ((edit-with (typing)
              ;; TYPING runs where the user would, inside the recursive edit
              (save-window-excursion
                (delete-other-windows)
                (let ((origin (selected-window))
                      (google-translate-default-source-language "auto")
                      (google-translate-default-target-language "en"))
                  (cl-letf (((symbol-function 'exit-recursive-edit) #'ignore)
                            ((symbol-function 'recursive-edit)
                             (lambda ()
                               (setq seen (list :buffer (current-buffer)
                                                :mode major-mode
                                                :above (window-in-direction 'above)
                                                :height (window-body-height)))
                               (funcall typing))))
                    (list :result (translate-field-edit)
                          :origin-selected (eq (selected-window) origin)
                          :windows (length (window-list))))))))

    (it "edits in a one-line window below the origin, then cleans up"
      (let ((got (edit-with (lambda () (insert " hola \n") (translate-field-submit)))))
        (expect (plist-get got :result) :to-equal "hola")
        (expect (plist-get seen :mode) :to-be 'translate-field-mode)
        (expect (plist-get seen :above) :to-be-truthy)
        (expect (plist-get seen :height) :to-equal 1)
        (expect (buffer-live-p (plist-get seen :buffer)) :to-be nil)
        (expect (plist-get got :origin-selected) :to-be t)
        (expect (plist-get got :windows) :to-equal 1)))

    (it "hands back nothing when cancelled or left empty"
      (expect (plist-get (edit-with (lambda () (insert "x") (translate-field-cancel)))
                         :result)
              :to-be nil)
      (expect (plist-get (edit-with (lambda () (translate-field-submit))) :result)
              :to-be nil))

    (it "hands back nothing when the edit ends some other way"
      (expect (plist-get (edit-with #'ignore) :result) :to-be nil))

    (it "enters insert state in the field and watches selection only while open"
      (let (state hooked)
        (cl-letf (((symbol-function 'evil-insert-state)
                   (lambda (&rest _) (setq state (current-buffer)))))
          (edit-with (lambda ()
                       (setq hooked (memq 'translate-field-leave-h
                                          window-selection-change-functions)))))
        (expect state :to-be (plist-get seen :buffer))
        (expect hooked :to-be-truthy)
        (expect (memq 'translate-field-leave-h window-selection-change-functions)
                :to-be nil)))

    (it "remembers the depth of its own recursive edit"
      (let (depth)
        (edit-with (lambda () (setq depth translate-field--depth)))
        (expect depth :to-equal (1+ (recursion-depth)))))

    (it "closes no window when the field fails before it opens"
      (save-window-excursion
        (delete-other-windows)
        (split-window)
        (let ((windows (window-list))
              (buffers (buffer-list)))
          (cl-letf (((symbol-function 'translate-field--prepare)
                     (lambda () (error "No field"))))
            (expect (translate-field-edit) :to-throw 'error))
          (expect (window-list) :to-equal windows)
          (expect (buffer-list) :to-equal buffers))))

    (it "selects the origin again when the user left the field"
      (save-window-excursion
        (delete-other-windows)
        (let* ((origin (selected-window))
               (other (split-window origin nil 'right))
               ;; batch Emacs 32 aborts on this narrow field window when
               ;; doom-defaults has put line numbers on text modes
               (text-mode-hook nil)
               (google-translate-default-source-language "auto")
               (google-translate-default-target-language "en"))
          (cl-letf (((symbol-function 'exit-recursive-edit) #'ignore)
                    ((symbol-function 'recursive-edit)
                     (lambda ()
                       (translate-field-cancel)
                       (select-window other))))
            (translate-field-edit)
            (expect (selected-window) :to-be origin)))))))

(describe "translate-field-leave-h"
  (it "cancels once a window other than the field or the minibuffer is selected"
    (let (scheduled)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat fn &rest args) (push (cons fn args) scheduled))))
        (with-temp-buffer
          (let ((translate-field--buffer (current-buffer))
                (translate-field--depth 1))
            (cl-letf (((symbol-function 'window-buffer) (lambda (&rest _) (current-buffer))))
              (translate-field-leave-h nil))
            (expect scheduled :to-be nil)
            (translate-field-leave-h nil)
            (expect scheduled :to-equal '((translate-field--abandon 1)))))))))

(describe "translate--translate"
  :var (sent)
  (before-each (setq sent nil))

  (it "prefers typed text over the region"
    (cl-letf (((symbol-function 'google-translate-buffer)
               (lambda (&rest _) (setq sent (buffer-string)))))
      (with-temp-buffer
        (insert "region text")
        (let ((transient-mark-mode t)
              (translate--field-text "typed"))
          (set-mark (point-min))
          (goto-char (point-max))
          (activate-mark)
          (translate--translate)
          (expect sent :to-equal "typed")))))

  (it "falls back to the region when nothing was typed"
    (cl-letf (((symbol-function 'google-translate-buffer)
               (lambda (&rest _) (setq sent (buffer-string)))))
      (with-temp-buffer
        (insert "region text")
        (let ((transient-mark-mode t)
              (translate--field-text nil))
          (set-mark (point-min))
          (goto-char (point-max))
          (activate-mark)
          (translate--translate)
          (expect sent :to-equal "region text")))))

  (it "translates the whole page in emureader, unless text was typed"
    (cl-letf (((symbol-function 'google-translate-buffer)
               (lambda (&rest _) (setq sent (buffer-string))))
              ((symbol-function 'current-emureader-page-text)
               (lambda () "Eran cinco.\n\nY su líder.")))
      (with-temp-buffer
        (setq major-mode 'emureader-mode)
        (let ((translate--field-text nil))
          (translate--translate)
          (expect sent :to-equal "Eran cinco.\n\nY su líder."))
        (let ((translate--field-text "typed"))
          (translate--translate)
          (expect sent :to-equal "typed"))))))

(describe "translate-at-point-smart"
  (it "translates the grabbed text via the posframe helper"
    (let (received)
      (cl-letf (((symbol-function 'google-translate-posframe--get-text-to-translate)
                 (lambda () "hola"))
                ((symbol-function 'google-translate-translate)
                 (lambda (src tgt text &optional _)
                   (setq received (list src tgt text)))))
        (translate-at-point-smart)
        (expect received
                :to-equal (list google-translate-default-source-language
                                google-translate-default-target-language
                                "hola")))))

  (it "does nothing when there is no text to translate"
    (let (called)
      (cl-letf (((symbol-function 'google-translate-posframe--get-text-to-translate)
                 (lambda () nil))
                ((symbol-function 'google-translate-translate)
                 (lambda (&rest _) (setq called t))))
        (translate-at-point-smart)
        (expect called :to-be nil)))))

(describe "set-google-translate-languages"
  (it "takes source and target from the prompt and reports them"
    (let ((google-translate-default-source-language "auto")
          (google-translate-default-target-language "en")
          asked said)
      (cl-letf (((symbol-function 'google-translate-read-args)
                 (lambda (&rest args) (setq asked args) '("es" "ru")))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (set-google-translate-languages '(4))
        (expect asked :to-equal '((4) nil))
        (expect google-translate-default-source-language :to-equal "es")
        (expect google-translate-default-target-language :to-equal "ru")
        (expect said :to-equal
                "Set google translate source language to es and target to ru")
        (set-google-translate-target-language)
        (expect asked :to-equal '(nil nil))))))

(describe "fixed-direction translation commands"
  (it "query with the languages their names give"
    (let (seen)
      (cl-letf (((symbol-function 'google-translate-query-translate)
                 (lambda ()
                   (push (list google-translate-default-source-language
                               google-translate-default-target-language)
                         seen))))
        (google-translate-es->en)
        (google-translate-en->es)
        (expect seen :to-equal '(("en" "es") ("es" "en")))))))

(describe "number-to-words commands"
  (it "probes node for the package, installs it with npm, then asks node"
    (let* ((number-to-words-workdir
            (file-name-as-directory
             (expand-file-name "ntw/" (file-truename (make-temp-file "ntw" t)))))
           calls command)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (&rest args) (push args calls) (if (equal (car args) "node") 1 0)))
                ((symbol-function 'shell-command-to-string)
                 (lambda (cmd) (setq command cmd) "twenty\n")))
        (expect (number-to-words 20) :to-equal "twenty")
        (expect (file-directory-p number-to-words-workdir) :to-be-truthy)
        (expect (reverse calls)
                :to-equal '(("node" nil nil nil "-e" "require('number-to-words')")
                            ("npm" nil nil nil "install" "number-to-words")))
        (expect command :to-equal
                "node -e \"var toWords = require('number-to-words'); console.log(toWords.toWords(20));\"")))))

(describe "translate--select-source pairs"
  (it "pairs Russian with English whatever the current target"
    (let ((google-translate-default-source-language "auto")
          (google-translate-default-target-language "es"))
      (translate--select-source "ru")
      (expect google-translate-default-target-language :to-equal "en")))

  (it "keeps source and target apart, preferring a valid given target"
    (tc/checking "select source" (:num-tests 100)
        [lang (gen/elements translate--langs-src)
         target (gen/elements '(nil "auto" "xx" "en" "es" "ru"))
         current (gen/elements '(nil "auto" "xx" "en" "es" "ru"))]
      (let ((google-translate-default-source-language "auto")
            (google-translate-default-target-language current))
        (translate--select-source lang target)
        (expect google-translate-default-source-language :to-equal lang)
        (expect (remove lang translate--langs-target)
                :to-contain google-translate-default-target-language)
        (when (member target (remove lang translate--langs-target))
          (expect google-translate-default-target-language :to-equal target))))))

(describe "translate--next walk"
  (it "comes back to its start after one step per language, seeing each once"
    (tc/checking "next" (:num-tests 100 :max-size 10)
        [langs (gen/not-empty (gen/set gen/string-alphanumeric))
         at gen/nat]
      (let* ((start (nth (mod at (length langs)) langs))
             (walk (seq-reduce (lambda (acc _) (cons (translate--next (car acc) langs) acc))
                               langs (list start))))
        (expect (car walk) :to-equal start)
        (expect (sort (copy-sequence (cdr walk)) #'string<)
                :to-equal (sort (copy-sequence langs) #'string<))))))

(s/def :translate/input-method (s/nilable symbolp))
(s/def :translate/language stringp)
(s/def :translate/method-entry
       (s/cat :method :translate/input-method :languages (s/+ :translate/language)))
(s/def :translate/method-alist (s/coll-of :translate/method-entry :kind listp))

(describe "google-translate-preferable-input-methods-alist"
  (it "is a list of (METHOD LANGUAGE...) entries in the config"
    (expect google-translate-preferable-input-methods-alist
            :to-conform-to :translate/method-alist))

  (it "maps a language to a method that maps back to it, for any such list"
    (tc/checking "method round trip" (:num-tests 100 :max-size 10)
        [pairs (gen/fmap (lambda (langs)
                           (seq-map-indexed
                            (lambda (lang i) (list (intern (format "method-%d" i)) lang))
                            langs))
                         (gen/set (gen/not-empty gen/string-alphanumeric)))]
      (let ((google-translate-preferable-input-methods-alist pairs))
        (expect pairs :to-conform-to :translate/method-alist)
        (dolist (pair pairs)
          (expect (translate--input-method-language
                   (symbol-name (translate--language-input-method (cadr pair))))
                  :to-equal (cadr pair)))))))

(describe "translate--refresh-menu"
  (cl-flet ((refresh (prefix window origin)
              (let ((transient--prefix prefix)
                    (transient--window window)
                    (transient--suffixes '(a b))
                    (translate-field--origin origin)
                    inits shown)
                (cl-letf (((symbol-function 'transient-init-value)
                           (lambda (obj) (push obj inits)))
                          ((symbol-function 'transient--show)
                           (lambda () (push (selected-window) shown))))
                  (translate--refresh-menu))
                (list (reverse inits) shown))))

    (it "redraws the open menu with the origin window selected"
      (let ((dead (split-window)))
        (delete-window dead)
        (expect (refresh 'menu (selected-window) (selected-window))
                :to-equal (list '(a b) (list (selected-window))))
        (expect (refresh 'menu (selected-window) dead)
                :to-equal (list '(a b) (list (selected-window))))))

    (it "leaves a closed menu alone"
      (expect (refresh nil (selected-window) nil) :to-equal '(nil nil))
      (let ((dead (split-window)))
        (delete-window dead)
        (expect (refresh 'menu dead nil) :to-equal '(nil nil))))))

(describe "translate-field window"
  (it "fits the field window to one to six lines, holding the menu's size"
    (save-window-excursion
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (let ((transient--window (selected-window)) fitted held)
          (cl-letf (((symbol-function 'fit-window-to-buffer)
                     (lambda (&rest args) (setq fitted (cons window-min-height args))))
                    ((symbol-function 'window-preserve-size)
                     (lambda (&rest args) (setq held args))))
            (translate-field-fit-h)
            (expect fitted :to-equal (list 1 (selected-window) 6 1))
            (expect held :to-equal (list (selected-window) nil t)))))))

  (it "does not fit a field buffer no window shows"
    (with-temp-buffer
      (let (fitted)
        (cl-letf (((symbol-function 'fit-window-to-buffer)
                   (lambda (&rest _) (setq fitted t))))
          (translate-field-fit-h)
          (expect fitted :to-be nil)))))

  (it "opens a dedicated two-line window below the origin"
    (save-window-excursion
      (delete-other-windows)
      (let* ((origin (selected-window))
             (transient--window origin)
             (real-split (symbol-function 'split-window))
             split held fitted win)
        (with-temp-buffer
          (cl-letf (((symbol-function 'split-window)
                     (lambda (&rest args)
                       (setq split (cons window-min-height args))
                       (apply real-split args)))
                    ((symbol-function 'window-preserve-size)
                     (lambda (&rest args) (setq held args)))
                    ((symbol-function 'fit-window-to-buffer)
                     (lambda (&rest args) (setq fitted args))))
            (setq win (translate-field--open origin (current-buffer)))
            (expect split :to-equal (list 1 origin -2 'below))
            (expect (window-buffer win) :to-be (current-buffer))
            (expect (window-dedicated-p win) :to-be t)
            (expect held :to-equal (list origin nil t))
            (expect fitted :to-equal (list win 6 1))))))))

(describe "translate-field closing"
  (it "abandons only the innermost field"
    (let ((translate-field--text "typed") (exits 0))
      (cl-letf (((symbol-function 'recursion-depth) (lambda () 2))
                ((symbol-function 'exit-recursive-edit)
                 (lambda () (setq exits (1+ exits)))))
        (translate-field--abandon 1)
        (expect (list translate-field--text exits) :to-equal '("typed" 0))
        (translate-field--abandon 2)
        (expect (list translate-field--text exits) :to-equal '(nil 1)))))

  (it "submits the trimmed text and cancels with none, each leaving the edit"
    (let ((translate-field--text "old") (exits 0))
      (cl-letf (((symbol-function 'exit-recursive-edit)
                 (lambda () (setq exits (1+ exits)))))
        (with-temp-buffer
          (insert "  hola \n")
          (translate-field-submit)
          (expect (list translate-field--text exits) :to-equal '("hola" 1))
          (translate-field-cancel)
          (expect (list translate-field--text exits) :to-equal '(nil 2))))))

  (it "schedules the abandon right away, once"
    (let (scheduled)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest args) (setq scheduled args))))
        (let ((translate-field--buffer nil) (translate-field--depth 3))
          (translate-field-leave-h nil))
        (expect scheduled :to-equal '(0 nil translate-field--abandon 3))))))

(describe "translate-field--prepare"
  (it "sets the field up with no mode line, history first, and its hooks"
    (google-translate-tests--in-field "ru" "en"
      (expect mode-line-format :to-be nil)
      (expect (car completion-at-point-functions) :to-be 'translate-field-history-capf)
      (expect cape-dabbrev-buffer-function :to-be 'cape-text-buffers)
      (expect translate-field--method :to-equal "russian-computer")
      (expect (substring-no-properties line-prefix) :to-equal "ru → en: ")
      (expect (memq 'translate-field-follow-h post-command-hook) :to-be-truthy)
      (expect (memq 'translate-field-fit-h post-command-hook) :to-be-truthy)
      (expect (local-variable-p 'post-command-hook) :to-be t))))

(describe "translate--translate sources"
  (it "falls back to the word at point and remembers what it sent"
    (let ((translate--field-text nil) (translate--last-context nil) sent)
      (cl-letf (((symbol-function 'google-translate-buffer)
                 (lambda (&rest _) (setq sent (buffer-string)))))
        (with-temp-buffer
          (insert "hola mundo")
          (goto-char 2)
          (translate--translate)))
      (expect sent :to-equal "hola")
      (expect translate--last-context :to-equal "hola"))))

(describe "translation buffer listen commands"
  (cl-flet ((pushed (command)
              (let (got)
                (with-temp-buffer
                  (insert "Source: ")
                  (insert-text-button "listen" 'action (lambda (_) (push 'source got)))
                  (insert "\nTranslation: ")
                  (insert-text-button "listen" 'action (lambda (_) (push 'translation got)))
                  (goto-char (1- (point-max)))
                  (funcall command))
                got)))
    (it "plays the source and the translation"
      (expect (pushed #'google-translate-buffer-listen-source) :to-equal '(source))
      (expect (pushed #'google-translate-buffer-listen-translation)
              :to-equal '(translation)))))

(describe "translate-at-point-smart loading"
  (it "loads the posframe helper first"
    (let (required)
      (cl-letf* ((real-require (symbol-function 'require))
                 ((symbol-function 'require)
                  (lambda (feature &rest rest)
                    (push feature required)
                    (apply real-require feature rest)))
                 ((symbol-function 'google-translate-posframe--get-text-to-translate)
                  #'ignore))
        (translate-at-point-smart)
        (expect required :to-equal '(google-translate-posframe))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
