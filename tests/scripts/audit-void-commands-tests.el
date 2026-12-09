;;; tests/scripts/audit-void-commands-tests.el --- void-command audit specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'transient)
(require 'test-check)

;; The script runs its audit at load time on a full boot.  Here elpaca is a
;; fake feature, no file is globbed, and the closing `kill-emacs' is inert,
;; so loading it only defines the helpers.
(with-fake-feature 'elpaca
  (cl-letf (((symbol-function 'elpaca-wait) #'ignore)
            ((symbol-function 'doom-glob) (lambda (&rest _) nil))
            ((symbol-function 'kill-emacs) #'ignore)
            ((symbol-function 'princ) #'ignore))
    (load-module-file "scripts/audit-void-commands.el")))

(describe "audit-scan-prefix-names"
  (it "finds every prefix definition in file order, named relative to the root"
    (let* ((audit-root (file-name-as-directory (file-truename (make-temp-file "avc" t))))
           (a (expand-file-name "a.el" audit-root))
           (b (expand-file-name "b.el" audit-root)))
      (unwind-protect
          (progn
            (write-region "(transient-define-prefix one-menu ()\n  [])\n  (transient-define-prefix two-menu () [])\n;; x (transient-define-prefix not-me ()\n"
                          nil a nil 'silent)
            (write-region "(transient-define-prefix three-menu ()\n" nil b nil 'silent)
            (expect (audit-scan-prefix-names (list a b))
                    :to-equal '((one-menu . "a.el") (two-menu . "a.el") (three-menu . "b.el"))))
        (delete-directory audit-root t)))))

(describe "audit-plist-shaped-p"
  (it "accepts a list that starts with a keyword and nothing else"
    (expect (audit-plist-shaped-p '(:if foo)) :to-be t)
    (expect (audit-plist-shaped-p '(transient-suffix :key "a")) :to-be nil)
    (expect (audit-plist-shaped-p nil) :to-be nil)
    (expect (audit-plist-shaped-p [:if foo]) :to-be nil)))

(defconst audit-void-commands-tests--plist-gen
  (gen/fmap (lambda (pairs) (apply #'append (mapcar (lambda (p) (append p nil)) pairs)))
            (gen/list (gen/tuple (gen/elements '(:key :description :command :if :if-not
                                                 :if-mode :inapt-if :level))
                                 (gen/elements '("a" :if nil foo)))))
  "A suffix plist whose values are sometimes `:if' keywords themselves.")

(describe "audit-plist-guarded-p"
  (it "is non-nil exactly when a key, never a value, starts with :if"
    (tc/checking "guard keys" (:num-tests 100 :max-size 10)
        [plist audit-void-commands-tests--plist-gen]
      (expect (and (audit-plist-guarded-p plist) t)
              :to-equal (and (seq-some (lambda (pair) (string-prefix-p ":if" (symbol-name (car pair))))
                                       (seq-partition plist 2))
                             t))))
  (it "skips an :if value that sits under another key"
    (expect (audit-plist-guarded-p '(:description :if :key "a")) :to-be nil)
    (expect (audit-plist-guarded-p '(:key "a" :if-not foo)) :to-be t)))

(defconst audit-void-commands-tests--group-gen
  (gen/tuple gen/boolean
             (gen/list (gen/tuple (gen/elements '(cmd-a cmd-b cmd-c)) gen/boolean)))
  "A group as [GUARDED SUFFIXES], each suffix [COMMAND GUARDED].")

(defun audit-void-commands-tests--layout (groups)
  "The parsed transient layout of GROUPS, as `transient-define-prefix' stores it."
  (vector 2 nil
          (mapcar (lambda (group)
                    (vector 'transient-column
                            (if (aref group 0) '(:if ignore) '(:description "G"))
                            (mapcar (lambda (suffix)
                                      (append (list 'transient-suffix :key "k"
                                                    :command (aref suffix 0))
                                              (and (aref suffix 1) '(:if-not ignore))))
                                    (aref group 1))))
                  groups)))

(describe "audit-layout-commands"
  (it "collects each suffix command with its own or its group's guard"
    (tc/checking "layout walk" (:num-tests 100 :max-size 8)
        [groups (gen/list audit-void-commands-tests--group-gen)]
      (expect (audit-layout-commands (audit-void-commands-tests--layout groups))
              :to-equal
              (cl-loop for group in groups
                       append (cl-loop for suffix across (vconcat (aref group 1))
                                       collect (cons (aref suffix 0)
                                                     (or (aref group 0) (aref suffix 1))))))))
  (it "reads the layout of a real prefix"
    (transient-define-prefix audit-void-commands-tests--menu ()
      ["G" ("a" "A" audit-void-commands-tests--void)
       ("b" "B" forward-char :if ignore)]
      [:if ignore ("c" "C" audit-void-commands-tests--void2)])
    (expect (audit-layout-commands (get 'audit-void-commands-tests--menu 'transient--layout))
            :to-equal '((audit-void-commands-tests--void . nil)
                        (forward-char . t)
                        (audit-void-commands-tests--void2 . t)))))

(describe "audit-command-problem"
  (it "names a void and a non-interactive command, and passes a live one"
    (expect (audit-command-problem 'audit-void-commands-tests--nothing) :to-be 'void)
    (expect (audit-command-problem 'car) :to-be 'non-interactive)
    (expect (audit-command-problem 'forward-char) :to-be nil)))

(describe "audit-walk-keymap"
  (it "names a key right under the leader without a leading space"
    (let ((map (make-sparse-keymap))
          (audit-findings nil))
      (define-key map "a" 'audit-void-commands-tests--void)
      (audit-walk-keymap map "")
      (expect audit-findings
              :to-equal '("leader \"a\": audit-void-commands-tests--void is void"))))
  (it "reports void and non-interactive bindings by their key path"
    (let ((map (make-sparse-keymap))
          (sub (make-sparse-keymap))
          (audit-findings nil))
      (define-key map "a" 'audit-void-commands-tests--void)
      (define-key map "b" 'car)
      (define-key map "c" 'forward-char)
      (define-key map "d" '(menu-item "D" audit-void-commands-tests--void-menu))
      (define-key map "e" '("E" . audit-void-commands-tests--void-desc))
      (define-key map "h" 'ignore)
      (define-key map [override-state] 'audit-void-commands-tests--void-override)
      (define-key sub "g" 'audit-void-commands-tests--void-nested)
      (define-key map "f" sub)
      (audit-walk-keymap map "")
      (expect audit-findings
              :to-have-same-items-as
              '("leader \"a\": audit-void-commands-tests--void is void"
                "leader \"b\": car is non-interactive"
                "leader \"d\": audit-void-commands-tests--void-menu is void"
                "leader \"e\": audit-void-commands-tests--void-desc is void"
                "leader \"f g\": audit-void-commands-tests--void-nested is void"))))
  (it "separates every key of a deep path with a space"
    (let ((map (make-sparse-keymap))
          (audit-findings nil))
      (define-key map "fgh" 'audit-void-commands-tests--void)
      (audit-walk-keymap map "")
      (expect audit-findings
              :to-equal '("leader \"f g h\": audit-void-commands-tests--void is void"))))
  (it "passes bindings that are no symbol, such as a lambda or a keyboard macro"
    (let ((map (make-sparse-keymap))
          (audit-findings nil))
      (define-key map "i" (lambda () (interactive)))
      (define-key map "j" "abc")
      (audit-walk-keymap map "")
      (expect audit-findings :to-be nil)))
  (it "descends into a prefix command's keymap"
    (let ((map (make-sparse-keymap))
          (audit-findings nil))
      (define-prefix-command 'audit-void-commands-tests--prefix)
      (define-key audit-void-commands-tests--prefix "x" 'audit-void-commands-tests--void)
      (define-key map "p" 'audit-void-commands-tests--prefix)
      (audit-walk-keymap map "")
      (expect audit-findings
              :to-equal '("leader \"p x\": audit-void-commands-tests--void is void")))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
