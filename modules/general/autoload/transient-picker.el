;;; modules/general/autoload/transient-picker.el -*- lexical-binding: t; -*-
;;; Commentary:
;; Pick a suffix of the active transient by its description, the way
;; `embark-help-key' picks an embark action.
;;; Code:

(require 'transient)

(defun transient-suffix-heading (child)
  "Return the description of the closest group above CHILD, or \"\"."
  (if-let* ((group (oref child parent)))
      (or (transient-format-description group)
          (transient-suffix-heading group))
    ""))

(defun transient-menu-suffixes (children)
  "Return the suffixes among CHILDREN of a transient layout, in menu order."
  (seq-mapcat (lambda (child)
                (cl-typecase child
                  (transient-information nil)
                  (transient-suffix (list child))
                  (transient-group (transient-menu-suffixes (oref child suffixes)))))
              children))

(defun transient-suffix-candidates ()
  "Return (CANDIDATE . SUFFIX) for each usable suffix of the active transient."
  (let* ((suffixes (seq-remove (lambda (suffix)
                                 (or (oref suffix inactive) (oref suffix inapt)))
                               (transient-menu-suffixes transient--layout)))
         (width (seq-reduce (lambda (width suffix)
                              (max width (string-width (oref suffix key))))
                            suffixes 0))
         (transient--pending-group (transient-column :pad-keys width))
         (transient-enable-menu-navigation nil))
    (mapcar (lambda (suffix)
              (cons (string-trim (transient-format suffix)) suffix))
            suffixes)))

(defun transient-suffix-table (candidates)
  "Return a completion table over CANDIDATES that keeps the menu's order."
  (let ((headings (mapcar (pcase-lambda (`(,candidate . ,suffix))
                            (cons candidate (transient-suffix-heading suffix)))
                          candidates))
        (width (seq-reduce (lambda (width candidate)
                             (max width (string-width (car candidate))))
                           candidates 0)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata
            (display-sort-function . identity)
            (cycle-sort-function . identity)
            (group-function
             . ,(lambda (candidate transform)
                  (if transform candidate (cdr (assoc candidate headings)))))
            (annotation-function
             . ,(lambda (candidate)
                  ;; infixes and anonymous suffixes have generated names
                  (when-let* ((suffix (cdr (assoc candidate candidates)))
                              ((not (cl-typep suffix 'transient-infix)))
                              (name (symbol-name (oref suffix command)))
                              ((not (string-prefix-p "transient:" name))))
                    (concat (make-string (- (+ width 2) (string-width candidate)) ?\s)
                            (propertize name 'face 'completions-annotations))))))
        (complete-with-action action candidates string predicate)))))

;;;###autoload
(defun transient-pick-suffix ()
  "Read a suffix of the active transient by its description and invoke it."
  (interactive)
  (unless transient--prefix
    (user-error "No active transient"))
  (let* ((arg current-prefix-arg)
         (candidates (transient-suffix-candidates))
         (choice (transient--with-suspended-override
                  (completing-read (format "%s: " (oref transient--prefix command))
                                   (transient-suffix-table candidates) nil t))))
    (when-let* ((suffix (cdr (assoc choice candidates))))
      (setq prefix-arg arg)
      (push (list 'transient-picked-suffix suffix) unread-command-events))))

;;;###autoload
(defun transient-pick-suffix-pre-command ()
  "Stay transient while picking, then act as the picked suffix's key would."
  (pcase last-command-event
    (`(transient-picked-suffix ,suffix)
     ;; the key picks between bindings of one command with different behaviors
     (let ((pre (transient--get-pre-command (oref suffix command) (oref suffix key))))
       (setq this-command (oref suffix command)
             this-original-command this-command
             transient--current-suffix suffix
             transient--pre-command pre)
       (funcall pre)))
    (_ (transient--do-stay))))

;;; transient-picker.el ends here
