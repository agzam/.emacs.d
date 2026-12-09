;;; tests/general/fonts-tests.el --- font picker specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/general/autoload/fonts.el")

(defvar fonts-tests-lookups 0
  "How often the stubbed backend was asked for a font entity.")

(defmacro fonts-tests-with-fonts (spacings &rest body)
  "Run BODY with the font backend answering SPACINGS, (FAMILY . SPACING) pairs.
Batch Emacs opens no fonts at all, so the entity a family resolves to is
its own name here, and the real `font-get' still serves the font-spec
the code hands to `find-font'."
  (declare (indent 1))
  `(let ((real-font-get (symbol-function 'font-get)))
     (clrhash font-family-spacing-cache)
     (setq fonts-tests-lookups 0)
     (cl-letf (((symbol-function 'font-family-list)
                (lambda () (mapcar #'car ,spacings)))
               ((symbol-function 'find-font)
                (lambda (spec)
                  (cl-incf fonts-tests-lookups)
                  (car (assoc (symbol-name (funcall real-font-get spec :family))
                              ,spacings))))
               ((symbol-function 'font-get)
                (lambda (entity prop)
                  (if (stringp entity)
                      (alist-get entity ,spacings nil nil #'equal)
                    (funcall real-font-get entity prop)))))
       ,@body)))

(describe "font-family-monospaced-p"
  (it "reads a fixed advance off the spacing property"
    (fonts-tests-with-fonts '(("Mono" . 100) ("Charcell" . 110) ("Dual" . 90))
      (expect (font-family-monospaced-p "Mono") :to-be-truthy)
      (expect (font-family-monospaced-p "Charcell") :to-be-truthy)
      (expect (font-family-monospaced-p "Dual") :to-be-truthy)))

  (it "calls a proportional font proportional"
    (fonts-tests-with-fonts '(("Sans" . 0))
      (expect (font-family-monospaced-p "Sans") :to-be nil)))

  (it "treats a font that names no spacing as proportional"
    (fonts-tests-with-fonts '(("Quiet" . nil))
      (expect (font-family-monospaced-p "Quiet") :to-be nil)))

  (it "asks the backend once per family"
    (fonts-tests-with-fonts '(("Sans" . 0))
      (font-family-monospaced-p "Sans")
      (font-family-monospaced-p "Sans")
      (expect fonts-tests-lookups :to-equal 1))))

(describe "font-families-by-spacing"
  (it "lists proportional families first, each run alphabetical"
    (fonts-tests-with-fonts '(("Zeta" . 0) ("Mono B" . 100)
                              ("Alpha" . 0) ("Mono A" . 100))
      (expect (font-families-by-spacing)
              :to-equal '("Alpha" "Zeta" "Mono A" "Mono B"))))

  (it "tags each family with the class consult narrows and groups on"
    (fonts-tests-with-fonts '(("Alpha" . 0) ("Mono A" . 100))
      (expect (mapcar (lambda (cand) (get-text-property 0 'consult--type cand))
                      (font-families-by-spacing))
              :to-equal '(?p ?m)))))

(describe "font-family-face"
  (it "drops the tag the completion hung on the family"
    (expect (font-family-face (propertize "Alpha" 'consult--type ?p))
            :to-equal '(:family "Alpha"))
    (expect (get-text-property 0 'consult--type
                               (plist-get (font-family-face
                                           (propertize "Alpha" 'consult--type ?p))
                                          :family))
            :to-be nil)))

(describe "buffer-font-family"
  (it "reads the family out of a buffer face"
    (with-temp-buffer
      (buffer-face-set '(:family "Alpha"))
      (expect (buffer-font-family (current-buffer)) :to-equal "Alpha")))

  (it "ignores a buffer face that is switched off"
    (with-temp-buffer
      (setq-local buffer-face-mode-face '(:family "Alpha"))
      (expect (buffer-font-family (current-buffer)) :not :to-equal "Alpha"))))

(defun fonts-tests--config-forms ()
  "Every top-level form in the root config.el."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "config.el" test-config-root))
    (let (forms form)
      (while (setq form (ignore-errors (read (current-buffer))))
        (push form forms))
      (nreverse forms))))

(describe "the toggle leader"
  (it "opens the font picker on f"
    (expect (cl-search '("f" function set-buffer-font)
                       (flatten-tree (fonts-tests--config-forms))
                       :test #'equal)
            :to-be-truthy)))

(defvar fonts-tests-read-options nil
  "Options the stubbed `consult--read' last received.")

(defun fonts-tests--read (choice &optional during)
  "A `consult--read' stub answering CHOICE, running DURING on the state fn."
  (lambda (_candidates &rest options)
    (setq fonts-tests-read-options options)
    (when during
      (funcall during (plist-get options :state)))
    choice))

(defmacro fonts-tests-with-consult (read &rest body)
  "Run BODY with consult faked out and `consult--read' answering through READ.
The type helpers hand their alist straight back, so a spec can see which
one the command handed over."
  (declare (indent 1))
  `(with-fake-feature 'consult
     (cl-letf (((symbol-function 'consult--read) ,read)
               ((symbol-function 'consult--type-group)
                (lambda (types) (cons 'group types)))
               ((symbol-function 'consult--type-narrow)
                (lambda (types) (cons 'narrow types))))
       ,@body)))

(describe "set-buffer-font"
  (it "sets the family the read returns"
    (with-temp-buffer
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult (fonts-tests--read "Alpha")
          (set-buffer-font (current-buffer))))
      (expect buffer-face-mode :to-be-truthy)
      (expect buffer-face-mode-face :to-equal '(:family "Alpha"))))

  (it "gives the read one header and one narrowing key per class"
    (with-temp-buffer
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult (fonts-tests--read "Alpha")
          (set-buffer-font (current-buffer))))
      (expect (plist-get fonts-tests-read-options :group)
              :to-equal (cons 'group font-family-types))
      (expect (plist-get fonts-tests-read-options :narrow)
              :to-equal (cons 'narrow font-family-types))))

  (it "previews a candidate in the buffer being read for"
    (with-temp-buffer
      (let (previewed)
        (fonts-tests-with-fonts '(("Alpha" . 0))
          (fonts-tests-with-consult
              (fonts-tests--read
               nil
               (lambda (state)
                 (funcall state 'preview "Alpha")
                 (setq previewed (list buffer-face-mode buffer-face-mode-face))))
            (set-buffer-font (current-buffer))))
        (expect previewed :to-equal '(t (:family "Alpha"))))))

  (it "leaves an unfonted buffer unfonted when the read is abandoned"
    (with-temp-buffer
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult
            (fonts-tests--read
             nil
             (lambda (state)
               (funcall state 'preview "Alpha")
               (funcall state 'preview nil)))
          (set-buffer-font (current-buffer))))
      (expect buffer-face-mode :to-be nil)
      ;; the global default is `variable-pitch'; a buffer that never had a
      ;; face of its own must not be left holding a copy of it
      (expect (local-variable-p 'buffer-face-mode-face) :to-be nil)))

  (it "puts back the face the buffer had before the preview"
    (with-temp-buffer
      (buffer-face-set 'variable-pitch)
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult
            (fonts-tests--read
             nil
             (lambda (state)
               (funcall state 'preview "Alpha")
               (funcall state 'preview nil)))
          (set-buffer-font (current-buffer))))
      (expect buffer-face-mode :to-be-truthy)
      (expect buffer-face-mode-face :to-equal 'variable-pitch))))

(describe "font-family-sample"
  (it "sets the specimen in the family, after an unstyled indent"
    (let ((sample (font-family-sample (propertize "Alpha" 'consult--type ?p))))
      (expect (substring-no-properties sample) :to-equal "  Handgloves 0Oo1Il")
      (expect (get-text-property 0 'face sample) :to-be nil)
      (expect (get-text-property 2 'face sample) :to-equal '(:family "Alpha")))))

(defface fonts-tests-family-face '((t :family "Beta")) "A face with a family.")
(defface fonts-tests-inheriting-face '((t :inherit fonts-tests-family-face))
  "A face that takes its family from another.")
(defface fonts-tests-bare-face '((t)) "A face without a family.")

(describe "buffer-font-family with a named face"
  (it "reads the family of the face"
    (with-temp-buffer
      (buffer-face-set 'fonts-tests-family-face)
      (expect (buffer-font-family (current-buffer)) :to-equal "Beta")))

  (it "follows the face's inheritance"
    (with-temp-buffer
      (buffer-face-set 'fonts-tests-inheriting-face)
      (expect (buffer-font-family (current-buffer)) :to-equal "Beta")))

  (it "reads the family the face has on the selected frame"
    (let ((face (make-symbol "fonts-tests-frame-face")))
      (make-face face)
      (set-face-attribute face (selected-frame) :family "Gamma")
      (with-temp-buffer
        (buffer-face-set face)
        (expect (buffer-font-family (current-buffer)) :to-equal "Gamma"))))

  (it "falls back to the frame's family for a face without one"
    (with-temp-buffer
      (buffer-face-set 'fonts-tests-bare-face)
      (expect (buffer-font-family (current-buffer))
              :to-equal (face-attribute 'default :family)))))

(describe "set-buffer-font read"
  (it "requires consult before reading"
    (let (required)
      (with-temp-buffer
        (fonts-tests-with-fonts '(("Alpha" . 0))
          (fonts-tests-with-consult (fonts-tests--read "Alpha")
            (let ((fake-require (symbol-function 'require)))
              (cl-letf (((symbol-function 'require)
                         (lambda (f &rest r)
                           (push f required)
                           (apply fake-require f r))))
                (set-buffer-font (current-buffer)))))))
      (expect (memq 'consult required) :to-be-truthy)))

  (it "works on the current buffer by default"
    (with-temp-buffer
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult (fonts-tests--read "Alpha")
          (set-buffer-font)))
      (expect buffer-face-mode-face :to-equal '(:family "Alpha"))))

  (it "asks for a listed family by the buffer's name, in class order"
    (with-temp-buffer
      (rename-buffer "font-probe" t)
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult (fonts-tests--read "Alpha")
          (set-buffer-font (current-buffer))))
      (expect (plist-get fonts-tests-read-options :prompt)
              :to-equal (format "Font for %s: " (buffer-name)))
      (expect (plist-get fonts-tests-read-options :require-match) :to-be t)
      (expect (plist-member fonts-tests-read-options :sort) :to-be-truthy)
      (expect (plist-get fonts-tests-read-options :sort) :to-be nil)))

  (it "previews only on preview actions"
    (with-temp-buffer
      (fonts-tests-with-fonts '(("Alpha" . 0))
        (fonts-tests-with-consult
            (fonts-tests--read nil (lambda (state) (funcall state 'return "Alpha")))
          (set-buffer-font (current-buffer))))
      (expect buffer-face-mode :to-be nil))))
