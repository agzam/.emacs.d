;;; modules/email/autoload/groups.el -*- lexical-binding: t; -*-

(require 'gnus)
(require 'gnus-group)
(require 'gnus-topic)

(defvar mail-topics)
(defvar mail-label-topic)
(defvar mail-bulk-groups)
(defvar mail-remote-backends)
(defvar gnus-tmp-group)

;;; Lines

(defun mail-group-description (group)
  "Description `mail-topics' gives GROUP, or nil."
  (seq-some (lambda (topic) (cdr (assoc group (cdr topic)))) mail-topics))

;;;###autoload
(defun gnus-user-format-function-C (_header)
  "Description of the group whose line the group buffer draws."
  (or (mail-group-description gnus-tmp-group) ""))

;;; Topics

(defun mail-topic-groups ()
  "Every group `mail-topics' names."
  (mapcan (lambda (topic) (mapcar #'car (cdr topic))) mail-topics))

(defun mail-topics-regexp ()
  "Regexp matching exactly the groups `mail-topics' names."
  (concat "\\`" (regexp-opt (mail-topic-groups)) "\\'"))

(defun topic-subtree (name topology)
  "The subtree of topic NAME in TOPOLOGY, shaped like `gnus-topic-topology'."
  (if (equal (caar topology) name)
      topology
    (seq-some (lambda (child) (topic-subtree name child)) (cdr topology))))

(defun prune-topics (names topology)
  "TOPOLOGY without the subtopics NAMES, at any depth."
  (cons (car topology)
        (mapcar (lambda (child) (prune-topics names child))
                (seq-remove (lambda (child) (member (caar child) names))
                            (cdr topology)))))

(defun arrange-mail-topics (topology alist topics known)
  "Gnus's TOPOLOGY and ALIST rearranged by TOPICS, as (TOPOLOGY . ALIST).
TOPICS is shaped like `mail-topics', and KNOWN tells the groups Gnus knows.
Its topics come first under the root, each holding its groups in order
ahead of any other; every other topic loses only the groups TOPICS names."
  (let ((names (mapcar #'car topics))
        (named (mapcan (lambda (topic) (mapcar #'car (cdr topic))) topics)))
    (cons (cons (car topology)
                (append (mapcar (lambda (name)
                                  (prune-topics names (or (topic-subtree name topology)
                                                          (list (list name 'visible)))))
                                names)
                        (cdr (prune-topics names topology))))
          (append (mapcar (lambda (topic)
                            (cons (car topic)
                                  (append (seq-filter known (mapcar #'car (cdr topic)))
                                          (seq-difference (cdr (assoc (car topic) alist))
                                                          named))))
                          topics)
                  (mapcar (lambda (entry)
                            (cons (car entry) (seq-difference (cdr entry) named)))
                          (seq-remove (lambda (entry) (member (car entry) names))
                                      alist))))))

;;;###autoload
(defun apply-mail-topics ()
  "Put the groups `mail-topics' names into its topics, list them always, redraw.
A Gmail label Gnus subscribed sits in the root topic or in none, which
hides it, and moves under `mail-label-topic'."
  (interactive nil gnus-group-mode)
  (pcase-let ((`(,topology . ,alist)
               (arrange-mail-topics gnus-topic-topology gnus-topic-alist mail-topics
                                    (lambda (group) (gnus-group-entry group)))))
    (setq gnus-topic-topology topology
          gnus-topic-alist alist))
  (when (assoc mail-label-topic gnus-topic-alist)
    (let ((root (cdr (assoc (caar gnus-topic-topology) gnus-topic-alist)))
          (filed (apply #'append (mapcar #'cdr gnus-topic-alist))))
      (dolist (group gnus-group-list)
        (when (and (string-prefix-p "nnmaildir+gmail:" group)
                   (or (member group root) (not (member group filed))))
          (put-group-in-topic group mail-label-topic)))))
  (setq gnus-permanently-visible-groups (mail-topics-regexp))
  (when (gnus-buffer-live-p gnus-group-buffer)
    (with-current-buffer gnus-group-buffer
      (gnus-group-list-groups))))

;;;###autoload
(defun put-group-in-topic (group topic)
  "Move GROUP out of every topic and into TOPIC, last."
  (dolist (entry gnus-topic-alist)
    (setcdr entry (delete group (cdr entry))))
  (nconc (assoc topic gnus-topic-alist) (list group)))

;;; Finding groups

(defun unsubscribed-p (group)
  "Non-nil when GROUP is not subscribed."
  (< gnus-level-subscribed (gnus-group-level group)))

(defun groups-to-add ()
  "Unsubscribed labels and news groups as (GROUP . ARTICLES), a label's nil."
  (seq-filter (lambda (candidate) (unsubscribed-p (car candidate)))
              (append (mapcar #'list (maildir-groups)) (news-active-groups))))

(defun read-group-to-add ()
  "Read an unsubscribed label or news group.
The news groups are the server's list as the last news fetch saved it."
  (let* ((candidates (groups-to-add))
         (articles (make-hash-table :test #'equal :size (length candidates)))
         (completion-extra-properties
          (list :annotation-function
                (lambda (group)
                  (if-let* ((count (gethash group articles)))
                      (format "  %d articles" count)
                    "  label")))))
    (unless candidates
      (user-error "No group to add"))
    (pcase-dolist (`(,group . ,count) candidates)
      (when count
        (puthash group count articles)))
    (completing-read (if (news-active-groups)
                         "Add group: "
                       "Add label (news groups arrive with the next news fetch): ")
                     candidates nil t)))

;;; Commands

;;;###autoload
(defun add-mail-group (group)
  "Subscribe to GROUP, a label or a news group, into the topic at point.
A news group or a bulk label sits above the routine scan, and a news
group gets its folder, which a news fetch starts filling right away."
  (interactive (list (read-group-to-add)) gnus-group-mode)
  (let* ((topic (gnus-current-topic))
         (news (news-group-p group))
         (routine (and (not news)
                       (eq (car (gnus-find-method-for-group group)) 'nnmaildir)
                       (not (member group mail-bulk-groups)))))
    (when news
      (make-news-folder group))
    (gnus-group-change-level group
                             (if routine gnus-level-default-subscribed
                               (1+ gnus-activate-level))
                             (gnus-group-level group))
    (when topic
      (put-group-in-topic group topic))
    (when (maildir-group-p group)
      (load-mail-groups (list group) t))
    (apply-mail-topics)
    ;; shows the line even when the group would not be listed
    (gnus-group-jump-to-group group)
    (when news
      (fetch-news))))

;;;###autoload
(defun defer-news-group-h (group)
  "Put GROUP, subscribed just now, above `gnus-activate-level' if it is remote.
Every start would read a year of a news group or fetch a web feed."
  (when (or (news-group-p group)
            (memq (car (gnus-find-method-for-group group)) mail-remote-backends))
    (gnus-group-change-level group (1+ gnus-activate-level) (gnus-group-level group))))

;;; groups.el ends here
