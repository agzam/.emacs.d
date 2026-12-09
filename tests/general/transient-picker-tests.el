;;; tests/general/transient-picker-tests.el --- general/autoload/transient-picker.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'transient)
(load-module-file "modules/general/autoload/transient-picker.el")

(defun transient-picker-tests-record ()
  "Stand in for the suffixes of the test menu."
  (interactive))

(transient-define-prefix transient-picker-tests-menu ()
  "A menu with one suffix of each kind the picker handles."
  ["Arguments"
   ("-v" "Verbose" "--verbose")]
  [["Stay"
    ("s" "Stay put" transient-picker-tests-record :transient t)]
   ["Leave"
    ("l" "Leave menu" transient-picker-tests-record)
    (:info "An aside")
    ("i" "Inapt one" transient-picker-tests-record :inapt-if always)
    ("h" "Hidden one" transient-picker-tests-record :if ignore)]]
  [("a" "Anonymous" (lambda () (interactive)))])

(defun transient-picker-tests-in-menu (fn)
  "Call FN with the test menu's objects set up as an active menu has them."
  (let ((transient--prefix nil)
        (transient--layout nil)
        (transient--suffixes nil)
        (transient--refreshp nil))
    (transient--init-objects 'transient-picker-tests-menu nil nil)
    (let ((transient--predicate-map (transient--make-predicate-map)))
      (funcall fn))))

(defun transient-picker-tests-candidate (candidates key)
  "The (CANDIDATE . SUFFIX) pair of CANDIDATES whose suffix is bound to KEY."
  (seq-find (lambda (candidate) (equal (oref (cdr candidate) key) key))
            candidates))

(defun transient-picker-tests-metadata (candidates)
  "The metadata alist of the completion table over CANDIDATES."
  (cdr (funcall (transient-suffix-table candidates) "" nil 'metadata)))

(describe "transient-suffix-candidates"
  (it "lists the usable suffixes in menu order, the common commands with them"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((keys (mapcar (lambda (candidate) (oref (cdr candidate) key))
                           (transient-suffix-candidates))))
         (expect (seq-take keys 4) :to-equal '("-v" "s" "l" "a"))
         (expect keys :to-contain "C-g")
         (expect keys :not :to-contain "i")
         (expect keys :not :to-contain "h")))))

  (it "skips the menu's information lines"
    (transient-picker-tests-in-menu
     (lambda ()
       (expect (seq-find (lambda (candidate) (string-search "An aside" (car candidate)))
                         (transient-suffix-candidates))
               :to-be nil))))

  (it "draws plain text, not the menu's navigation buttons"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((transient-enable-menu-navigation 'verbose))
         (expect (seq-filter (lambda (candidate)
                               (text-property-not-all 0 (length (car candidate))
                                                      'button nil (car candidate)))
                             (transient-suffix-candidates))
                 :to-be nil)))))

  (it "draws an infix with its argument"
    (transient-picker-tests-in-menu
     (lambda ()
       (expect (substring-no-properties
                (car (transient-picker-tests-candidate (transient-suffix-candidates) "-v")))
               :to-match "\\`-v +Verbose (--verbose)\\'"))))

  (it "lines the descriptions up after the widest key"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((candidates (transient-suffix-candidates)))
         (expect (seq-uniq
                  (cl-mapcar (lambda (key description)
                               (string-search
                                description
                                (car (transient-picker-tests-candidate candidates key))))
                             '("-v" "s" "l" "a" "C-g")
                             '("Verbose" "Stay put" "Leave menu" "Anonymous" "Quit prefix")))
                 :to-equal
                 (list (1+ (seq-max (mapcar (lambda (candidate)
                                              (length (oref (cdr candidate) key)))
                                            candidates))))))))))

(describe "transient-suffix-table"
  (it "keeps the menu's order"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((metadata (transient-picker-tests-metadata (transient-suffix-candidates))))
         (expect (alist-get 'display-sort-function metadata) :to-be #'identity)
         (expect (alist-get 'cycle-sort-function metadata) :to-be #'identity)))))

  (it "files each candidate under the nearest group heading"
    (transient-picker-tests-in-menu
     (lambda ()
       (let* ((candidates (transient-suffix-candidates))
              (group (alist-get 'group-function
                                (transient-picker-tests-metadata candidates))))
         (expect (mapcar (lambda (key)
                           (substring-no-properties
                            (funcall group
                                     (car (transient-picker-tests-candidate candidates key))
                                     nil)))
                         '("-v" "s" "l" "a"))
                 :to-equal '("Arguments" "Stay" "Leave" ""))))))

  (it "names the command of a suffix, but not of an infix or an anonymous suffix"
    (transient-picker-tests-in-menu
     (lambda ()
       (let* ((candidates (transient-suffix-candidates))
              (annotate (alist-get 'annotation-function
                                   (transient-picker-tests-metadata candidates))))
         (expect (string-trim
                  (funcall annotate (car (transient-picker-tests-candidate candidates "s"))))
                 :to-equal "transient-picker-tests-record")
         (expect (funcall annotate (car (transient-picker-tests-candidate candidates "-v"))) :to-be nil)
         (expect (funcall annotate (car (transient-picker-tests-candidate candidates "a"))) :to-be nil)))))

  (it "completes the descriptions"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((candidates (transient-suffix-candidates)))
         (expect (all-completions "s " (transient-suffix-table candidates))
                 :to-equal
                 (list (car (transient-picker-tests-candidate candidates "s")))))))))

(describe "transient-pick-suffix"
  (it "hands the picked suffix back as an event, with the prefix argument"
    (transient-picker-tests-in-menu
     (lambda ()
       (let* ((picked (transient-picker-tests-candidate (transient-suffix-candidates) "l"))
              (unread-command-events nil)
              (prefix-arg nil)
              (current-prefix-arg '(4)))
         (cl-letf (((symbol-function 'completing-read)
                    (lambda (&rest _) (substring-no-properties (car picked)))))
           (transient-pick-suffix))
         (expect (length unread-command-events) :to-equal 1)
         (expect (car (car unread-command-events)) :to-be 'transient-picked-suffix)
         (expect (cadr (car unread-command-events)) :to-be (cdr picked))
         (expect prefix-arg :to-equal '(4))))))

  (it "prompts with the menu's name and requires a match"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((unread-command-events nil)
             (seen nil))
         (cl-letf (((symbol-function 'completing-read)
                    (lambda (prompt _table predicate require-match &rest _)
                      (setq seen (list prompt predicate require-match))
                      "")))
           (transient-pick-suffix))
         (expect seen :to-equal '("transient-picker-tests-menu: " nil t))))))

  (it "hands nothing back when the read comes back empty"
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((unread-command-events nil))
         (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
           (transient-pick-suffix))
         (expect unread-command-events :to-be nil)))))

  (it "refuses to run without an active transient"
    (let ((transient--prefix nil))
      (expect (transient-pick-suffix) :to-throw 'user-error))))

(describe "transient-pick-suffix-pre-command"
  (it "stays transient while the picker reads"
    (let ((last-command-event ?\M-h)
          (transient--pre-command nil))
      (expect (transient-pick-suffix-pre-command) :to-be transient--stay)
      (expect transient--pre-command :to-be 'transient--do-stay)))

  (it "turns the picked event into the picked suffix's command"
    (transient-picker-tests-in-menu
     (lambda ()
       (let* ((suffix (cdr (transient-picker-tests-candidate (transient-suffix-candidates) "-v")))
              (last-command-event (list 'transient-picked-suffix suffix))
              (this-command 'transient-pick-suffix)
              (this-original-command 'transient-pick-suffix)
              (transient--current-suffix nil)
              (transient--pre-command nil))
         (expect (transient-pick-suffix-pre-command) :to-be transient--stay)
         (expect this-command :to-be (oref suffix command))
         (expect this-original-command :to-be (oref suffix command))
         (expect transient--current-suffix :to-be suffix)
         (expect transient--pre-command :to-be 'transient--do-stay)))))

  (it "gives each binding of a shared command the behavior of its own key"
    (spy-on 'transient--do-call :and-return-value 'called)
    (spy-on 'transient--do-exit :and-return-value 'exited)
    (transient-picker-tests-in-menu
     (lambda ()
       (let ((candidates (transient-suffix-candidates))
             (this-command nil)
             (this-original-command nil)
             (transient--current-suffix nil)
             (transient--pre-command nil))
         (expect (mapcar (lambda (key)
                           (let ((last-command-event
                                  (list 'transient-picked-suffix
                                        (cdr (transient-picker-tests-candidate candidates key)))))
                             (transient-pick-suffix-pre-command)))
                         '("s" "l"))
                 :to-equal '(called exited)))))))

;;; transient-picker-tests.el ends here
