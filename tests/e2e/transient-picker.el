;;; tests/e2e/transient-picker.el --- picking transient suffixes by description -*- lexical-binding: t; -*-
;; Loaded by scripts/e2e-check.el inside a fully booted Emacs, not by
;; buttercup (the name stays clear of *-tests.el so discovery skips it).
;;
;; The picker reads in the minibuffer and hands its pick back through the
;; command loop.  Only real keys show vertico drawing the menu's headings
;; in the menu's order, and a pick getting what its own key would get.

(require 'cl-lib)
(require 'transient)

(defvar transient-picker-e2e-log nil
  "Keys and menu arguments of the suffixes the scenario ran, newest first.")

(defun transient-picker-e2e-record ()
  "Log the key of the suffix that ran and the arguments of its menu."
  (interactive)
  (push (list (oref (transient-suffix-object) key)
              (transient-args 'transient-picker-e2e-menu))
        transient-picker-e2e-log))

(transient-define-prefix transient-picker-e2e-menu ()
  "A throwaway menu: one command bound to keys that stay and one that leaves."
  ["Arguments"
   ("-v" "Verbose" "--verbose")]
  ["Stay"
   ("s" "Stay put" transient-picker-e2e-record :transient t)
   ("x y" "Deep key" transient-picker-e2e-record :transient t)]
  ["Leave"
   ("l" "Leave menu" transient-picker-e2e-record)
   ("i" "Inapt one" transient-picker-e2e-record :inapt-if always)])

(defun transient-picker-e2e--result (label got want)
  "A harness result plist for LABEL comparing GOT with WANT."
  (list :label (format "transient picker: %s" label)
        :ok (equal got want) :got (format "%S" got) :want (format "%S" want)))

(defun transient-picker-e2e--menu ()
  "The command of the menu that is up, or nil."
  (and transient--prefix (oref transient--prefix command)))

(defun transient-picker-e2e--press (keys &optional capture)
  "Press KEYS; once a minibuffer is up, return what CAPTURE sees and abort.
Without CAPTURE return nil, or the signal KEYS raised.  A read that never
ends is aborted by a timer, not left to eat the next scenarios' keys."
  (let* ((seen nil)
         (hook (lambda ()
                 (when (and capture (minibufferp))
                   (setq seen (funcall capture))
                   (abort-minibuffers))))
         (guard (run-with-timer 10 nil
                                (lambda ()
                                  (when (active-minibuffer-window)
                                    (abort-recursive-edit))))))
    (add-hook 'post-command-hook hook)
    (unwind-protect
        (condition-case err
            (progn (execute-kbd-macro keys) seen)
          (quit seen)
          (error (list 'signalled err)))
      (remove-hook 'post-command-hook hook)
      (cancel-timer guard))))

(defun transient-picker-e2e--pick (description)
  "Pick DESCRIPTION off M-h; return the menu that is up and the newest log."
  (list (transient-picker-e2e--press (vconcat (kbd "M-h") description (kbd "RET")))
        (transient-picker-e2e--menu)
        (car transient-picker-e2e-log)))

(defun transient-picker-e2e ()
  "Open a menu, pick its suffixes off M-h by description, check what ran."
  (let ((buf (get-buffer-create "*transient-picker-e2e*"))
        (transient-picker-e2e-log nil))
    (unwind-protect
        (progn
          (switch-to-buffer buf)
          (delete-other-windows)
          (discard-input)
          (transient-picker-e2e-menu)
          (let* ((shown (transient-picker-e2e--press
                         (kbd "M-h")
                         (lambda ()
                           (let ((candidates (mapcar (lambda (candidate)
                                                       (string-clean-whitespace
                                                        (substring-no-properties candidate)))
                                                     vertico--candidates)))
                             (list :menu (transient-picker-e2e--menu)
                                   :groups (mapcar #'substring-no-properties vertico--groups)
                                   :first (seq-take candidates 4)
                                   :inapt (seq-find (lambda (candidate)
                                                      (string-search "Inapt" candidate))
                                                    candidates))))))
                 (after-abort (transient-picker-e2e--menu))
                 (verbose (append (transient-picker-e2e--pick "Verbose")
                                  (list (transient-get-value))))
                 (stay (transient-picker-e2e--pick "Stay put"))
                 (deep (transient-picker-e2e--pick "Deep key"))
                 (leave (transient-picker-e2e--pick "Leave menu")))
            (list
             (transient-picker-e2e--result
              "M-h lists the usable suffixes under the menu's headings, in its order"
              shown
              '(:menu transient-picker-e2e-menu
                :groups ("Arguments" "Stay" "Leave"
                         "Value commands" "Sticky commands" "Customize")
                :first ("-v Verbose (--verbose)" "s Stay put" "x y Deep key" "l Leave menu")
                :inapt nil))
             (transient-picker-e2e--result
              "aborting the read leaves the menu up"
              after-abort 'transient-picker-e2e-menu)
             (transient-picker-e2e--result
              "picking an infix sets it and keeps the menu up"
              verbose '(nil transient-picker-e2e-menu nil ("--verbose")))
             (transient-picker-e2e--result
              "picking a staying suffix runs it with the menu's arguments"
              stay '(nil transient-picker-e2e-menu ("s" ("--verbose"))))
             (transient-picker-e2e--result
              "picking a two-key suffix runs it"
              deep '(nil transient-picker-e2e-menu ("x y" ("--verbose"))))
             (transient-picker-e2e--result
              "picking the leaving binding of a staying command leaves"
              leave '(nil nil ("l" ("--verbose")))))))
      (discard-input)
      (when (bound-and-true-p transient--prefix)
        (ignore-errors (transient--emergency-exit)))
      (when (buffer-live-p buf)
        (kill-buffer buf))
      (delete-other-windows))))

(add-to-list 'e2e-scenarios #'transient-picker-e2e)

;;; transient-picker.el ends here
