;;; tests/completion/vertico-tests.el --- orderless dispatcher and vertico command specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)

(load-module-file "modules/completion/autoload/vertico.el")

;; orderless isn't loaded here; declare its var special so the let-bindings
;; below are dynamic, not lexical.
(defvar orderless-affix-dispatch-alist)

;; Mirrors the alist set in modules/completion/config.el; the dispatchers
;; read it at call time, so orderless itself isn't needed.
(defvar test-affix-alist
  '((?! . orderless-without-literal)
    (?& . orderless-annotation)
    (?% . char-fold-to-regexp)
    (?` . orderless-initialism)
    (?= . orderless-literal)
    (?^ . orderless-literal-prefix)
    (?~ . orderless-flex)))

(describe "vertico-orderless-dispatch"
  (it "dispatches on a prefix affix"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "=exact" 0 1)
              :to-equal '(orderless-literal . "exact"))))
  (it "dispatches on a suffix affix"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "fuzzy~" 0 1)
              :to-equal '(orderless-flex . "fuzzy"))))
  (it "ignores a lone dispatcher character"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "=" 0 1) :to-be #'ignore)))
  (it "leaves escaped affixes alone"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "literal\\~" 0 1) :to-be nil)))
  (it "does not dispatch plain patterns"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "plain" 0 1) :to-be nil))))

(describe "vertico-orderless-disambiguation-dispatch"
  (it "rewrites $ to skip consult disambiguation suffixes"
    (let ((result (vertico-orderless-disambiguation-dispatch "end$" 0 1)))
      (expect (car result) :to-be 'orderless-regexp)
      (expect (cdr result) :to-match "^end")
      (expect (cdr result) :to-match "\\$$")))
  (it "stays out of the way without a $ suffix"
    (expect (vertico-orderless-disambiguation-dispatch "end" 0 1) :to-be nil)))

;; vertico/posframe aren't loaded here; declare their vars special so the
;; let-bindings below are dynamic.  vertico--input gets a nil default like
;; vertico's own defvar-local, so `buffer-local-value' works on any buffer.
(defvar vertico--input nil)
(defvar vertico-posframe-mode)
(defvar vertico-posframe-height)
(defvar vertico-count)

(describe "vertico-detour"
  :var (log fake-mb)

  ;; The frame's real (inactive) minibuffer buffer satisfies `minibufferp',
  ;; which checks the internal minibuffer list, not the buffer name; window
  ;; functions are mocked since batch Emacs has no live minibuffer sessions.
  (before-each
    (setq log nil
          fake-mb (window-buffer (minibuffer-window)))
    (with-current-buffer fake-mb (setq-local vertico--input t)))

  (after-each
    (with-current-buffer fake-mb (kill-local-variable 'vertico--input)))

  (it "errors when no minibuffer is active"
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () nil)))
      (expect (vertico-detour) :to-throw 'user-error)))

  (it "errors when the active minibuffer is not a vertico session"
    (with-current-buffer fake-mb (kill-local-variable 'vertico--input))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'mb-win))
              ((symbol-function 'window-buffer) (lambda (&optional _) fake-mb)))
      (expect (vertico-detour) :to-throw 'user-error)))

  (it "jumps to the calling window from a plain minibuffer session"
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'mb-win))
              ((symbol-function 'window-buffer) (lambda (&optional _) fake-mb))
              ((symbol-function 'minibuffer-selected-window) (lambda () 'main-win))
              ((symbol-function 'select-window)
               (lambda (w &optional _) (push (cons 'select w) log))))
      (with-current-buffer fake-mb (vertico-detour)))
    (expect (reverse log) :to-equal '((select . main-win))))

  (it "switches a posframe session to the minibuffer display before leaving"
    (let ((vertico-posframe-mode t))
      (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'mb-win))
                ((symbol-function 'window-buffer) (lambda (&optional _) fake-mb))
                ((symbol-function 'posframe-workable-p) (lambda () t))
                ((symbol-function 'vertico-multiform-posframe)
                 (lambda () (push 'multiform-toggle log)))
                ((symbol-function 'vertico--exhibit)
                 (lambda () (push 'exhibit log)))
                ((symbol-function 'minibuffer-selected-window) (lambda () 'main-win))
                ((symbol-function 'select-window)
                 (lambda (w &optional _) (push (cons 'select w) log))))
        (with-current-buffer fake-mb (vertico-detour))))
    (expect (reverse log) :to-equal '(multiform-toggle exhibit (select . main-win))))

  (it "leaves the posframe display alone when it is not workable"
    (let ((vertico-posframe-mode t))
      (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'mb-win))
                ((symbol-function 'window-buffer) (lambda (&optional _) fake-mb))
                ((symbol-function 'posframe-workable-p) (lambda () nil))
                ((symbol-function 'vertico-multiform-posframe)
                 (lambda () (push 'multiform-toggle log)))
                ((symbol-function 'minibuffer-selected-window) (lambda () 'main-win))
                ((symbol-function 'select-window)
                 (lambda (w &optional _) (push (cons 'select w) log))))
        (with-current-buffer fake-mb (vertico-detour))))
    (expect (reverse log) :to-equal '((select . main-win))))

  (it "drops briefly-tall before leaving a posframe session"
    (let ((vertico-posframe-mode t)
          (vertico-posframe-tall-mode t)
          (vertico-posframe-height 40)
          (vertico-count 75))
      (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'mb-win))
                ((symbol-function 'window-buffer) (lambda (&optional _) fake-mb))
                ((symbol-function 'posframe-workable-p) (lambda () t))
                ((symbol-function 'vertico-multiform-posframe)
                 (lambda () (push 'multiform-toggle log)))
                ((symbol-function 'vertico--exhibit)
                 (lambda () (push 'exhibit log)))
                ((symbol-function 'minibuffer-selected-window) (lambda () 'main-win))
                ((symbol-function 'select-window)
                 (lambda (w &optional _) (push (cons 'select w) log))))
        (with-current-buffer fake-mb (vertico-detour))
        (expect vertico-posframe-tall-mode :to-be nil)
        (expect vertico-posframe-height :to-be nil)
        (expect vertico-count :to-equal 15))))

  (it "jumps back into the pending session from outside the minibuffer"
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'mb-win))
              ((symbol-function 'window-buffer) (lambda (&optional _) fake-mb))
              ((symbol-function 'select-window)
               (lambda (w &optional _) (push (cons 'select w) log))))
      (with-temp-buffer (vertico-detour)))
    (expect (reverse log) :to-equal '((select . mb-win)))))

(defvar vertico-mode)

(defun vertico-completion-in-region-tests--call (vertico props table)
  "Complete TABLE as a capf returning PROPS would, `vertico-mode' set to VERTICO.
Return (UI TABLE PROPS): the completion UI called, the table and the
`completion-extra-properties' it got.  Both UIs are stubs."
  (let ((vertico-mode vertico)
        (completion-extra-properties props)
        (seen nil))
    (cl-letf (((symbol-function 'consult-completion-in-region)
               (lambda (_start _end tbl _pred)
                 (setq seen (list 'consult tbl completion-extra-properties))))
              ((symbol-function 'completion--in-region)
               (lambda (_start _end tbl _pred)
                 (setq seen (list 'default tbl completion-extra-properties)))))
      (vertico-completion-in-region 1 1 table nil))
    seen))

(describe "vertico-completion-in-region"
  ;; cape's own label for each capf whose annotation only names the source
  (dolist (source '((cape-dabbrev . " Dabbrev")
                    (cape-dict . " Dict")
                    (cape-keyword . " Keyword")))
    (it (format "turns the label of %s into the group title" (car source))
      (pcase-let* ((props (list :annotation-function (lambda (_) (cdr source))
                                :exclusive 'no :category (car source)))
                   (`(,ui ,table ,seen)
                    (vertico-completion-in-region-tests--call
                     t props '("zebra" "zebrafish" "zebrawood")))
                   (group (completion-metadata-get (completion-metadata "zebr" table nil)
                                                   'group-function)))
        (expect ui :to-be 'consult)
        (expect (plist-get seen :annotation-function) :to-be nil)
        (expect (plist-get seen :exclusive) :to-be 'no)
        (expect (funcall group "zebra" nil) :to-equal (string-trim (cdr source)))
        (expect (funcall group "zebra" t) :to-equal "zebra")
        (expect (all-completions "zebraf" table) :to-equal '("zebrafish"))
        (expect (try-completion "zebraw" table) :to-equal "zebrawood"))))

  (it "titles each candidate of hintsight's buffer and word-list capf by its source"
    (pcase-let* ((props (list :annotation-function
                              (lambda (cand) (if (equal cand "zebra") " Dabbrev" " Dict"))
                              :exclusive 'no :category 'hintsight-words))
                 (`(,ui ,table ,_)
                  (vertico-completion-in-region-tests--call t props '("zebra" "zebras")))
                 (group (completion-metadata-get (completion-metadata "zebr" table nil)
                                                 'group-function)))
      (expect ui :to-be 'consult)
      (expect (mapcar (lambda (cand) (funcall group cand nil)) '("zebra" "zebras"))
              :to-equal '("Dabbrev" "Dict"))))

  ;; yasnippet-capf annotates with the snippet name, cape-file with Dir or File
  (dolist (props (list (list :annotation-function (lambda (_) "  snippet name ")
                             :exclusive 'no)
                       (list :annotation-function (lambda (_) " File")
                             :category 'file)))
    (it (format "leaves the annotation of %s alone"
                (or (plist-get props :category) "a capf without a category"))
      (let ((table '("zebra" "zebrafish")))
        (pcase-let ((`(,ui ,tbl ,seen)
                     (vertico-completion-in-region-tests--call t props table)))
          (expect ui :to-be 'consult)
          (expect tbl :to-be table)
          (expect seen :to-be props)))))

  (it "completes the default way without vertico"
    (let ((table '("zebra" "zebrafish"))
          (props (list :annotation-function (lambda (_) " Dabbrev")
                       :category 'cape-dabbrev)))
      (pcase-let ((`(,ui ,tbl ,seen)
                   (vertico-completion-in-region-tests--call nil props table)))
        (expect ui :to-be 'default)
        (expect tbl :to-be table)
        (expect seen :to-be props)))))

(describe "vertico-orderless-dispatch edges"
  (it "leaves an empty pattern alone"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "" 0 1) :to-be nil)))

  (it "reads a trailing backslash as escaping a prefix affix"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "=foo\\" 0 1) :to-be nil)))

  (it "reads a backslash before a two-character suffix affix as an escape"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (expect (vertico-orderless-dispatch "\\~" 0 1) :to-be nil)))

  (it "dispatches by the affix alist at either end of any word"
    (let ((orderless-affix-dispatch-alist test-affix-alist))
      (tc/checking "affix dispatch" (:num-tests 100 :max-size 10)
          [word (gen/not-empty gen/string-alphanumeric)
           affix (gen/elements (mapcar #'car test-affix-alist))]
        (let ((style (alist-get affix test-affix-alist)))
          (expect (vertico-orderless-dispatch (concat (string affix) word) 0 1)
                  :to-equal (cons style word))
          (expect (vertico-orderless-dispatch (concat word (string affix)) 0 1)
                  :to-equal (cons style word))
          (expect (vertico-orderless-dispatch (concat word "\\" (string affix)) 0 1)
                  :to-be nil)
          (expect (vertico-orderless-dispatch word 0 1) :to-be nil))))))

(describe "vertico-orderless-disambiguation-dispatch edges"
  (it "leaves an empty pattern alone"
    (expect (vertico-orderless-disambiguation-dispatch "" 0 1) :to-be nil))

  (it "anchors a lone $ at the end"
    (expect (car (vertico-orderless-disambiguation-dispatch "$" 0 1))
            :to-be 'orderless-regexp))

  (it "matches the word followed by any consult disambiguation suffix, at the end"
    (tc/checking "$ skips the suffix" (:num-tests 100 :max-size 10)
        [word (gen/fmap #'concat (gen/not-empty (gen/list (gen/elements '(?a ?b ?Z)))))
         suffix (gen/fmap #'concat (gen/list (gen/choose #x200000 #x300000)))
         tail (gen/fmap #'concat (gen/not-empty (gen/list (gen/elements '(?0 ?1 ?.)))))]
      (let ((regexp (cdr (vertico-orderless-disambiguation-dispatch (concat word "$") 0 1))))
        (expect (string-match-p regexp (concat "pre" word suffix)) :to-be-truthy)
        (expect (string-match-p regexp (concat word suffix tail)) :to-be nil)))))

(defvar vertico-suspend--ov nil)

(describe "vertico-posframe-briefly-tall"
  (cl-flet ((tall (text-height &optional spacing)
              (with-temp-buffer
                (let ((vertico-posframe-tall-mode nil)
                      (vertico-posframe-height nil)
                      (vertico-count 15)
                      (minibuffer-exit-hook nil)
                      (line-spacing spacing))
                  (expect (default-value 'line-spacing) :to-equal spacing)
                  (cl-letf (((symbol-function 'frame-parent) (lambda (&rest _) 'parent))
                            ((symbol-function 'frame-char-height)
                             (lambda (f) (if (eq f 'parent) 20 99)))
                            ((symbol-function 'frame-text-height)
                             (lambda (f) (if (eq f 'parent) text-height 1))))
                    (vertico-posframe-briefly-tall))
                  (list vertico-posframe-height vertico-count vertico-posframe-tall-mode
                        (memq #'vertico-posframe-height-restore-h minibuffer-exit-hook))))))
    (it "fills the parent frame's height without line spacing"
      (expect (tall 1000) :to-equal (list 50 48 t (list #'vertico-posframe-height-restore-h))))
    (it "counts a fractional line spacing in every line"
      (expect (seq-take (tall 1000 0.5) 2) :to-equal '(33 31)))
    (it "counts a pixel line spacing in every line"
      (expect (seq-take (tall 1000 4) 2) :to-equal '(41 39)))
    (it "caps the height at 75 lines"
      (expect (seq-take (tall 2000) 2) :to-equal '(75 73)))
    (it "never counts fewer than zero candidates"
      (expect (seq-take (tall 20) 2) :to-equal '(1 0))))

  (it "measures the selected frame when there is no parent"
    (let ((vertico-posframe-tall-mode nil) vertico-posframe-height (vertico-count 15)
          (minibuffer-exit-hook nil) (frame (selected-frame)))
      (cl-letf (((symbol-function 'frame-parent) #'ignore)
                ((symbol-function 'frame-char-height) (lambda (f) (if (eq f frame) 20 99)))
                ((symbol-function 'frame-text-height) (lambda (f) (if (eq f frame) 1000 1))))
        (with-temp-buffer (vertico-posframe-briefly-tall)))
      (expect vertico-posframe-height :to-equal 50)))

  (it "restores the normal height on a second call"
    (let ((vertico-posframe-tall-mode t) (vertico-posframe-height 50) (vertico-count 48))
      (vertico-posframe-briefly-tall)
      (expect (list vertico-posframe-height vertico-count vertico-posframe-tall-mode)
              :to-equal '(nil 15 nil)))))

(describe "vertico directory jumps"
  :var (ups)
  (before-each
    (setq ups nil)
    (spy-on 'minibuffer-contents :and-call-fake #'buffer-string)
    (spy-on 'vertico-directory-up :and-call-fake
            (lambda (n) (push n ups) (erase-buffer) (insert "/"))))

  (cl-flet ((in-category (category text fn)
              (spy-on 'vertico--metadata-get :and-call-fake
                      (lambda (key) (and (eq key 'category) category)))
              (with-temp-buffer
                (insert text)
                (funcall fn)
                (list (buffer-string) (point)))))
    (it "~ goes to the home directory in file completion"
      (expect (in-category 'file "/usr/local/" #'vertico-jump-to-home-dir-on~)
              :to-equal '("~/" 3))
      (expect ups :to-equal '(1000)))

    (it "~ keeps a path that already starts at home"
      (spy-on 'vertico-directory-up :and-call-fake
              (lambda (_) (erase-buffer) (insert "~/")))
      (expect (in-category 'file "~/src/" #'vertico-jump-to-home-dir-on~)
              :to-equal '("~/" 3)))

    (it "~ self-inserts outside file completion"
      (expect (in-category 'buffer "ab" #'vertico-jump-to-home-dir-on~)
              :to-equal '("ab~" 4))
      (expect ups :to-be nil))

    (it "jumps to the root in file completion"
      (expect (car (in-category 'file "/usr/" #'vertico-jump-root)) :to-equal "/")
      (expect ups :to-equal '(1000 1000)))

    (it "does nothing for the root jump outside file completion"
      (expect (car (in-category 'buffer "ab" #'vertico-jump-root)) :to-equal "ab")
      (expect ups :to-be nil))

    (it "jumps to sudo in file completion"
      (expect (in-category 'file "/usr/" #'vertico-jump-sudo) :to-equal '("/sudo::/" 9))
      (expect ups :to-equal '(1000 1000)))

    (it "lands at the end of the line after the sudo prefix"
      (spy-on 'vertico-directory-up :and-call-fake
              (lambda (_) (erase-buffer) (insert "/x") (goto-char 2)))
      (expect (in-category 'file "/usr/" #'vertico-jump-sudo) :to-equal '("/sudo::/x" 10)))

    (it "does nothing for the sudo jump outside file completion"
      (expect (car (in-category 'buffer "ab" #'vertico-jump-sudo)) :to-equal "ab"))))

(defvar embark-after-export-hook nil)
(defvar embark-candidate-collectors nil)

(describe "vertico-embark-export-write"
  :var (required hooks)
  (before-each
    (setq required nil hooks nil)
    (let ((real-require (symbol-function 'require)))
      (spy-on 'require :and-call-fake
              (lambda (f &rest args)
                (if (memq f '(embark wgrep)) (progn (push f required) f)
                  (apply real-require f args)))))
    (spy-on 'embark-export :and-call-fake (lambda () (setq hooks embark-after-export-hook))))

  (dolist (case '((consult-grep . wgrep-change-to-wgrep-mode)
                  (file . wdired-change-to-wdired-mode)
                  (consult-location . occur-edit-mode)))
    (it (format "exports %s candidates into %s" (car case) (cdr case))
      (let ((embark-candidate-collectors (list (lambda () (list (car case) "a"))))
            (embark-after-export-hook '(existing)))
        (vertico-embark-export-write)
        (expect hooks :to-equal (list 'existing (cdr case)))
        (expect (sort required #'string<) :to-equal '(embark wgrep)))))

  (it "refuses a category with no writable export"
    (let ((embark-candidate-collectors (list (lambda () (list 'buffer "a")))))
      (expect (vertico-embark-export-write) :to-throw 'user-error)
      (expect 'embark-export :not :to-have-been-called))))

(describe "vertico-repeat-or-unsuspend"
  (before-each
    (spy-on 'vertico-suspend)
    (spy-on 'vertico-repeat))

  (it "resumes a suspended session"
    (with-temp-buffer
      (setq-local vertico-suspend--ov 'overlay)
      (let ((buf (current-buffer)))
        (spy-on 'active-minibuffer-window :and-return-value 'win)
        (spy-on 'window-buffer :and-call-fake (lambda (w) (and (eq w 'win) buf)))
        (vertico-repeat-or-unsuspend)))
    (expect 'vertico-suspend :to-have-been-called)
    (expect 'vertico-repeat :not :to-have-been-called))

  (it "repeats the last session when none is suspended"
    (spy-on 'active-minibuffer-window :and-return-value nil)
    (vertico-repeat-or-unsuspend)
    (expect 'vertico-repeat :to-have-been-called)
    (expect 'vertico-suspend :not :to-have-been-called)))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
